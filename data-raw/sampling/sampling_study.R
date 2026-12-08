# Sampling study (Phase 3, WP S): compares sampling designs against exact
# values on product multiverses small enough to enumerate.
#
#   Rscript data-raw/sampling/sampling_study.R            # from the repo root
#   REPS=500 CORES=16 OUT_DIR=data-raw/sampling Rscript ...
#
# Exact values come from the Phase 2 R engine (profile_models, compatibility,
# find_crux). Sampling is then simulated by drawing (block, code) pairs with
# `.sample_codes()`, looking the model up, and feeding its precomputed class
# ids to the estimators of R/mv_sample.R. Outputs: sampling_results.csv (one
# row per replication-averaged cell), sampling_summary.csv, sampling_study.log.

suppressMessages(devtools::load_all(".", quiet = TRUE))
suppressMessages(library(parallel))
REPS <- as.integer(Sys.getenv("REPS", "500"))
CORES <- as.integer(Sys.getenv("CORES", "16"))
OUT_DIR <- Sys.getenv("OUT_DIR", "data-raw/sampling")
ONLY <- Sys.getenv("ONLY", "")
RNGkind("L'Ecuyer-CMRG")
set.seed(20261203)
t0 <- Sys.time()
cat("sampling study, REPS =", REPS, " started", format(Sys.time()), "\n")
say <- function(...) cat(sprintf("[%6.1fs] ", as.numeric(difftime(Sys.time(), t0, units = "secs"))), ..., "\n", sep = "")

# ---- registries -------------------------------------------------------------

mk_reg <- function(nodes, edges, exposure, outcome, tim, optional = character()) {
  ne <- nrow(edges)
  reg <- data.frame(
    comp_id = sprintf("C%04d", seq_len(length(nodes) + ne)),
    type = c(rep("node", length(nodes)), rep("edge", ne)),
    source = c(nodes, edges$source), target = c(rep(NA, length(nodes)), edges$target),
    direction = c(rep(NA, length(nodes)), edges$dir),
    fixed_status = c(rep(NA, length(nodes)), ifelse(edges$fixed, "causal", NA)),
    stringsAsFactors = FALSE)
  attr(reg, "exposure") <- exposure
  attr(reg, "outcome") <- outcome
  attr(reg, "timing_options") <- lapply(tim, as.integer)
  one <- vapply(tim, length, 1L) == 1L
  attr(reg, "node_timing") <- unlist(lapply(tim[one], as.integer))
  attr(reg, "optional_nodes") <- optional
  reg
}
E <- function(s, t, dir = "->", fixed = FALSE) data.frame(source = s, target = t, dir = dir, fixed = fixed)

make_mvs <- function() {
  out <- list()
  # A: fixed timing, 6 unknown edges (+ one time-ineligible edge)
  out$A_fixed6 <- build_multiverse(mk_reg(
    c("X", "Y", "Z1", "Z2", "M"),
    rbind(E("X", "Y", fixed = TRUE), E("Z1", "X"), E("Z1", "Y"), E("Z2", "X"),
          E("Z2", "Y"), E("X", "M"), E("M", "Y"), E("Z1", "Z2")),
    "X", "Y", list(X = 2, Y = 4, Z1 = 1, Z2 = 1, M = 3)), max_models = 2e4)
  # B: optional node, timing options, a bidirected edge (mixed block sizes)
  out$B_opt_time_bidir <- build_multiverse(mk_reg(
    c("X", "Y", "Z", "M", "W"),
    rbind(E("X", "Y", fixed = TRUE), E("Z", "X"), E("Z", "Y"), E("X", "M"),
          E("M", "Y"), E("W", "X"), E("W", "Y"), E("W", "M"),
          E("X", "Y", "<->")),
    "X", "Y", list(X = 3, Y = 5, Z = 1, M = 4, W = c(2, 4)), optional = "W"),
    max_models = 2e4)
  # C: Simulation 2 (parity fixture)
  fx <- jsonlite::fromJSON(file.path("tests", "testthat", "fixtures", "parity", "sim2.json"),
                           simplifyVector = TRUE)
  reg <- as.data.frame(fx$registry); rec <- as.data.frame(fx$records)
  out$C_sim2 <- new_multiverse(reg, rec, fx$exposure, fx$outcome)
  # D: 8 unknown edges, fixed timing, causal measures only (no N x N matrices)
  out$D_fixed8 <- build_multiverse(mk_reg(
    c("X", "Y", "Z1", "Z2", "Z3", "M"),
    rbind(E("X", "Y", fixed = TRUE), E("Z1", "X"), E("Z1", "Y"), E("Z2", "X"),
          E("Z2", "Y"), E("Z3", "X"), E("Z3", "Y"), E("X", "M"), E("M", "Y")),
    "X", "Y", list(X = 2, Y = 4, Z1 = 1, Z2 = 1, Z3 = 1, M = 3)), max_models = 2e4)
  # E: 6 unknown edges, optional node and bidirected edge on top of fixed timing
  out$E_bidir <- build_multiverse(mk_reg(
    c("X", "Y", "Z", "M", "W"),
    rbind(E("X", "Y", fixed = TRUE), E("Z", "X"), E("Z", "Y"), E("X", "M"),
          E("M", "Y"), E("W", "X"), E("W", "Y"), E("Z", "W", "<->")),
    "X", "Y", list(X = 3, Y = 5, Z = 1, M = 4, W = 2), optional = "W"),
    max_models = 2e4)
  out
}

# ---- structure: blocks, radices, digits, lookup -----------------------------

mv_structure <- function(mv) {
  N <- length(mv$model_ids)
  free <- which(!mv$edges$fixed)
  bkey <- apply(cbind(mv$present, mv$timing), 1, paste, collapse = ",")
  bkey <- paste(bkey, apply(!is.na(mv$status[, free, drop = FALSE]), 1, paste, collapse = ""))
  ub <- unique(bkey)
  bid <- match(bkey, ub)
  radices <- vector("list", length(ub)); edge_ids <- radices
  code <- numeric(N)
  for (b in seq_along(ub)) {
    rows <- which(bid == b)
    cols <- free[!is.na(mv$status[rows[1], free])]
    r <- integer(length(cols)); dg <- matrix(0L, length(rows), length(cols))
    for (j in seq_along(cols)) {
      v <- mv$status[rows, cols[j]]
      lv <- sort(unique(v)); r[j] <- length(lv); dg[, j] <- match(v, lv) - 1L
    }
    stopifnot(prod(r) == length(rows))                 # product property
    radices[[b]] <- r; edge_ids[[b]] <- cols
    code[rows] <- .encode_digits(dg, r)
    stopifnot(!anyDuplicated(code[rows]))
  }
  sizes <- .block_sizes(radices)
  off <- c(0, cumsum(sizes))[seq_along(sizes)]
  lookup <- integer(N)
  lookup[off[bid] + code + 1] <- seq_len(N)
  fp <- function(k) vapply(edge_ids, function(e) match(k, e), 1L)
  list(N = N, radices = radices, edge_ids = edge_ids, sizes = sizes, off = off,
       lookup = lookup, bid = bid, code = code, fiber_pos = fp, free = free)
}

# ---- exact classes, compatibility and crux arrays ---------------------------

class_env <- function() {
  e <- new.env(); e$key <- character(); e$mas <- character(); e$id <- logical(); e$z <- character(); e
}
class_of <- function(ce, mas_key, id, z) {
  k <- paste(mas_key, id, z, sep = "\r")
  new <- !k %in% ce$key
  if (any(new)) {
    u <- !duplicated(k) & new
    ce$key <- c(ce$key, k[u]); ce$mas <- c(ce$mas, mas_key[u])
    ce$id <- c(ce$id, id[u]); ce$z <- c(ce$z, z[u])
  }
  match(k, ce$key)
}
class_F <- function(ce) {
  K <- length(ce$key)
  sets <- lapply(ce$mas, .split_mas_key)
  Fm <- matrix(0, K, K)
  for (a in seq_len(K)) for (b in seq_len(K)) Fm[a, b] <- as.numeric(length(intersect(sets[[a]], sets[[b]])) > 0)
  Fi <- outer(ce$id, ce$id, "&") * outer(ce$z, ce$z, "==")
  list(mas = Fm, identified = Fi + 0)
}

exact_arrays <- function(mv, st) {
  prof <- profile_models(mv); cache <- new_profile_cache()
  pm <- prof$models; ce <- class_env()
  pre <- class_of(ce, pm$mas_key, pm$identified, pm$z_key)
  X <- mv$exposure; Y <- mv$outcome
  cells <- list()
  for (mode in c("marginal", "global")) {
    cand <- .crux_candidates(mv, mode)
    for (k in cand) for (t in 1:2) {
      rm <- .crux_remap(mv, k, t, mode, FALSE)
      keep <- !rm$pruned
      post <- pre
      for (i in which(rm$aff & keep)) {
        sp <- .mv_spec(mv, i)
        sp$st[match(k, which(!is.na(mv$status[i, ])))] <- t
        r <- .profile_spec(sp, X, Y, cache)
        post[i] <- class_of(ce, r$mas_key, r$identified, pm$z_key[i])
      }
      cells[[length(cells) + 1L]] <- list(mode = mode, edge = k, dir = t,
                                          post = post, kept = keep)
    }
  }
  list(pre = pre, cells = cells, ce = ce, F = class_F(ce), prof = prof)
}

# ---- one study ---------------------------------------------------------------

DESIGNS <- c("unif_wr", "unif_wor", "bal1", "bal10", "fiber", "pairs")

run_study <- function(name, mv) {
  say("== ", name)
  st <- mv_structure(mv); N <- st$N
  say("N = ", N, ", blocks = ", length(st$radices), ", free edge columns = ", length(st$free))
  ex <- exact_arrays(mv, st)
  say("classes: ", length(ex$ce$key), "; crux branches: ", length(ex$cells))
  N1 <- N * (N - 1)
  # similarity matrix (N x N) only when affordable
  Sfull <- NULL; sim_truth <- NA_real_
  if (N <= 7000) { Sfull <- similarity_matrix(mv); sim_truth <- (sum(Sfull) - sum(diag(Sfull))) / N1 }
  # cell table
  cells <- data.frame(measure = c("mas_rate", "ident_rate", "sim_mean"),
                      mode = NA_character_, metric = NA_character_, edge = NA_integer_, dir = NA_integer_,
                      truth = NA_real_, stringsAsFactors = FALSE)
  Fm <- ex$F
  cells$truth[1] <- .u_stat_rate(ex$pre, Fm$mas)$est
  cells$truth[2] <- .u_stat_rate(ex$pre, Fm$identified)$est
  cells$truth[3] <- sim_truth
  # checks against the Phase 2 engine
  cp <- compatibility(mv, ex$prof, metrics = c("mas", "identified"))
  stopifnot(abs(cp$rate[1] - cells$truth[1]) < 1e-12, abs(cp$rate[2] - cells$truth[2]) < 1e-12)
  if (!is.na(sim_truth)) stopifnot(abs(compatibility(mv, ex$prof, metrics = "similarity")$rate - sim_truth) < 1e-12)
  crow <- list()
  for (m in c("mas", "identified")) for (ci in seq_along(ex$cells)) {
    c1 <- ex$cells[[ci]]
    e <- .paired_delta_u(ex$pre, c1$post, c1$kept, Fm[[m]])
    crow[[length(crow) + 1L]] <- data.frame(measure = "dU", mode = c1$mode, metric = m,
                                           edge = c1$edge, dir = c1$dir, truth = e$est, ci = ci,
                                           stringsAsFactors = FALSE)
  }
  crow <- do.call(rbind, crow); crow$ci <- crow$ci
  cells$ci <- NA_integer_
  cells <- rbind(cells, crow)
  # cross-check exact crux against find_crux (small N only: it builds N x N matrices)
  if (N <= 3000) {
    for (m in c("mas", "identified")) for (mode in c("marginal", "global")) {
      fc <- find_crux(mv, mode = mode, metric = m, profiles = ex$prof)
      un <- attr(fc, "unrounded")
      for (r in seq_len(nrow(fc))) {
        k <- match(fc$component_id[r], mv$edges$comp_id)
        for (t in 1:2) {
          mine <- cells$truth[cells$measure == "dU" & cells$mode == mode & cells$metric == m &
                              cells$edge == k & cells$dir == t]
          th <- (if (t == 1) un$post_causal[r] else un$post_non_causal[r]) - un$baseline[r]
          if (is.finite(th) && length(mine)) stopifnot(abs(mine - th) < 1e-9)
          if (!is.finite(th) && length(mine)) stopifnot(is.na(mine))
        }
      }
    }
    say("exact crux equals find_crux (unrounded) on all branches")
  }
  # top-ranked edge: one cell per (mode, metric)
  tops <- unique(crow[, c("mode", "metric")])
  score_by <- function(vals, d) {   # vals: dU for rows of d (edge, dir)
    e <- sort(unique(d$edge))
    vapply(e, function(k) max(c(vals[d$edge == k], 0), na.rm = TRUE), 0)
  }
  exact_top <- lapply(seq_len(nrow(tops)), function(i) {
    d <- crow[crow$mode == tops$mode[i] & crow$metric == tops$metric[i], ]
    sc <- score_by(d$truth, d); sort(unique(d$edge))[sc >= max(sc) - 1e-9]
  })
  # sample sizes
  ngrid <- if (N >= 2000) c(50, 200, 1000) else if (N >= 500) c(50, 200, 350) else c(10, 20, 40)
  cdU <- which(cells$measure == "dU")
  cand_edges <- sort(unique(cells$edge[cdU]))
  mean_fib <- sapply(cand_edges, function(k) {
    fp <- st$fiber_pos(k); w <- st$sizes / ifelse(is.na(fp), 1, mapply(function(r, p) if (is.na(p)) 1 else r[p], st$radices, fp))
    N / sum(w)
  })
  names(mean_fib) <- cand_edges
  pre <- ex$pre

  est_cells <- function(idx, grp, mod, fpc, rows, measures = TRUE) {
    est <- se <- rep(NA_real_, nrow(cells))
    if (measures) {
      a <- .u_stat_rate(pre[idx], Fm$mas, grp, mod, fpc); est[1] <- a$est; se[1] <- a$se
      a <- .u_stat_rate(pre[idx], Fm$identified, grp, mod, fpc); est[2] <- a$est; se[2] <- a$se
      if (!is.null(Sfull) && length(idx) <= 2500) {
        a <- .u_stat_similarity(Sfull[idx, idx, drop = FALSE], group = grp, model = mod, fpc = fpc)
        est[3] <- a$est; se[3] <- a$se
      }
    }
    for (r in rows) {
      c1 <- ex$cells[[cells$ci[r]]]
      a <- .paired_delta_u(pre[idx], c1$post[idx], c1$kept[idx], Fm[[cells$metric[r]]], group = grp, model = mod, fpc = fpc)
      est[r] <- a$est; se[r] <- a$se
    }
    list(est = est, se = se)
  }
  exact_score <- lapply(seq_len(nrow(tops)), function(i) {
    d <- crow[crow$mode == tops$mode[i] & crow$metric == tops$metric[i], ]
    score_by(d$truth, d)
  })
  # for each (mode, metric): hit (the estimated top edge is an exact top edge)
  # and regret (exact dU of the best edge minus exact dU of the picked edge)
  hits <- function(est) {
    out <- vapply(seq_len(nrow(tops)), function(i) {
      rr <- which(cells$measure == "dU" & cells$mode == tops$mode[i] & cells$metric == tops$metric[i])
      d <- cells[rr, ]
      sc <- score_by(est[rr], d); ed <- sort(unique(d$edge))
      j <- which.max(sc)
      c(as.numeric(ed[j] %in% exact_top[[i]]), max(exact_score[[i]]) - exact_score[[i]][j])
    }, c(0, 0))
    c(out[1, ], out[2, ])
  }

  one_rep <- function(design, n) {
    if (design %in% c("unif_wr", "unif_wor", "bal1", "bal10")) {
      s <- switch(design,
        unif_wr = .sample_codes(st$radices, n, "uniform"),
        unif_wor = .sample_codes(st$radices, n, "uniform_wor"),
        bal1 = .sample_codes(st$radices, n, "balanced", 1L),
        bal10 = .sample_codes(st$radices, n, "balanced", 10L))
      idx <- st$lookup[st$off[s$block] + s$code + 1]
      fpc <- if (design == "unif_wor") n / N else 0
      r <- est_cells(idx, s$group, s$model, fpc, cdU)
      return(c(r$est, r$se, hits(r$est), length(unique(idx))))
    }
    if (design == "fiber") {
      est <- se <- rep(NA_real_, nrow(cells)); nm <- 0
      for (k in cand_edges) {
        s <- .sample_codes(st$radices, max(3L, round(n / mean_fib[[as.character(k)]])), "fiber",
                           fiber_pos = st$fiber_pos(k))
        idx <- st$lookup[st$off[s$block] + s$code + 1]
        nm <- nm + length(idx)
        rows <- cdU[cells$edge[cdU] == k]
        r <- est_cells(idx, s$group, s$model, 0, rows, measures = FALSE)
        est[rows] <- r$est[rows]; se[rows] <- r$se[rows]
      }
      return(c(est, se, hits(est), nm / length(cand_edges)))
    }
    # pairs: n/2 independent pairs of distinct models (similarity only)
    est <- se <- rep(NA_real_, nrow(cells))
    if (!is.null(Sfull)) {
      m <- n %/% 2L
      s <- .sample_codes(st$radices, 2L * m, "uniform")
      idx <- st$lookup[st$off[s$block] + s$code + 1]
      i <- idx[seq_len(m)]; j <- idx[m + seq_len(m)]
      ok <- i != j
      a <- .pair_sample_mean(Sfull[cbind(i[ok], j[ok])])
      est[3] <- a$est; se[3] <- a$se
    }
    c(est, se, rep(NA_real_, 2 * nrow(tops)), 2L * (n %/% 2L))
  }

  res <- list()
  for (n in ngrid) for (design in DESIGNS) {
    if (design == "unif_wor" && n > N) next
    if (design == "pairs" && is.null(Sfull)) next
    runs <- mclapply(seq_len(REPS), function(r) one_rep(design, n), mc.cores = CORES, mc.set.seed = TRUE)
    bad <- vapply(runs, inherits, NA, "try-error")
    if (any(bad)) stop("replication error: ", runs[[which(bad)[1]]])
    M <- do.call(rbind, runs)
    nc <- nrow(cells)
    est <- M[, seq_len(nc), drop = FALSE]; se <- M[, nc + seq_len(nc), drop = FALSE]
    hit <- M[, 2 * nc + seq_len(nrow(tops)), drop = FALSE]
    reg <- M[, 2 * nc + nrow(tops) + seq_len(nrow(tops)), drop = FALSE]
    nmod <- M[, ncol(M)]
    z <- qnorm(0.975)
    for (c in seq_len(nc)) {
      if (all(is.na(est[, c]))) next
      e <- est[, c]; s <- se[, c]; ok <- is.finite(e)
      cover <- if (all(is.na(s))) NA_real_ else mean(abs(e[ok] - cells$truth[c]) <= z * s[ok] + 1e-12, na.rm = TRUE)
      res[[length(res) + 1L]] <- data.frame(
        mv = name, N = N, n = n, design = design, measure = cells$measure[c], mode = cells$mode[c],
        metric = cells$metric[c], edge = cells$edge[c], dir = cells$dir[c], truth = cells$truth[c],
        bias = mean(e[ok]) - cells$truth[c], sd = sd(e[ok]), rmse = sqrt(mean((e[ok] - cells$truth[c])^2)),
        mean_se = mean(s[ok], na.rm = TRUE), coverage = cover, frac_na = mean(!ok),
        n_models = mean(nmod), stringsAsFactors = FALSE)
    }
    for (i in seq_len(nrow(tops))) {
      if (all(is.na(hit[, i]))) next
      res[[length(res) + 1L]] <- data.frame(
        mv = name, N = N, n = n, design = design, measure = "top1", mode = tops$mode[i],
        metric = tops$metric[i], edge = NA_integer_, dir = NA_integer_,
        truth = length(exact_top[[i]]) / length(cand_edges),   # chance level of a random pick
        bias = NA_real_, sd = NA_real_, rmse = NA_real_, mean_se = NA_real_,
        coverage = mean(hit[, i]), frac_na = 0, n_models = mean(nmod), stringsAsFactors = FALSE)
      res[[length(res) + 1L]] <- data.frame(
        mv = name, N = N, n = n, design = design, measure = "regret", mode = tops$mode[i],
        metric = tops$metric[i], edge = NA_integer_, dir = NA_integer_,
        truth = max(exact_score[[i]]), bias = mean(reg[, i]), sd = sd(reg[, i]), rmse = NA_real_,
        mean_se = NA_real_, coverage = NA_real_, frac_na = 0, n_models = mean(nmod),
        stringsAsFactors = FALSE)
    }
    say(name, " n=", n, " ", design, " done")
  }
  do.call(rbind, res)
}

mvs <- make_mvs()
if (nzchar(ONLY)) mvs <- mvs[strsplit(ONLY, ",")[[1]]]
for (nm in names(mvs)) cat(sprintf("%s: %d models, %d free edge columns\n", nm, length(mvs[[nm]]$model_ids),
                                   sum(!mvs[[nm]]$edges$fixed)))
all_res <- list()
for (nm in names(mvs)) all_res[[nm]] <- run_study(nm, mvs[[nm]])
R <- do.call(rbind, all_res)
write.csv(R, file.path(OUT_DIR, "sampling_results.csv"), row.names = FALSE)

# ---- summary tables -----------------------------------------------------------

R$group <- ifelse(R$measure %in% c("dU", "top1", "regret"), paste0(R$measure, "/", R$mode), R$measure)
R$informative <- ifelse(R$measure == "dU", abs(R$truth) >= 0.005,
                       ifelse(R$measure %in% c("top1", "regret"), TRUE, R$sd > 0))
sm <- do.call(rbind, lapply(split(R, list(R$mv, R$n, R$design, R$group, ifelse(R$measure %in% c("dU", "top1", "regret"), R$metric, "")), drop = TRUE), function(d) {
  d1 <- d[d$informative, ]
  if (!nrow(d1)) return(NULL)
  data.frame(mv = d$mv[1], N = d$N[1], n = d$n[1], design = d$design[1], group = d$group[1],
             metric = if (d$measure[1] %in% c("dU", "top1", "regret")) d$metric[1] else NA,
             chance = if (d$measure[1] == "top1") mean(d1$truth) else NA_real_,
             cells = nrow(d1), mean_abs_bias = mean(abs(d1$bias)), mean_rmse = mean(d1$rmse),
             mean_cover = mean(d1$coverage), min_cover = min(d1$coverage),
             frac_cells_93_97 = mean(d1$coverage >= 0.93 & d1$coverage <= 0.97),
             se_over_sd = mean(d1$mean_se / d1$sd), models = d$n_models[1])
}))
rownames(sm) <- NULL
write.csv(sm, file.path(OUT_DIR, "sampling_summary.csv"), row.names = FALSE)
options(width = 200, digits = 3)
print(sm, row.names = FALSE)
say("finished")
print(sessionInfo())
