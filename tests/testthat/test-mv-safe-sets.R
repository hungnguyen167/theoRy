# Safe sets (MAS zones, part C): the validity routine of src/mv_graph.cpp against
# dagitty::isAdjustmentSet (black-box oracle), and .coverage_valid() (exact, sampled,
# symbolic) against a brute-force pure-R reference that enumerates the completions of every
# model and asks dagitty. THEORY_LONG_TESTS=true runs the exhaustive versions.

skip_if_not_installed("dagitty")

.LONG <- identical(Sys.getenv("THEORY_LONG_TESTS"), "true")
.NOT_CRAN <- identical(Sys.getenv("NOT_CRAN"), "true")

# ---- random graphs -----------------------------------------------------------------

.zc_graph <- function(n_max = 12L) {
  n <- sample(2:n_max, 1L)
  nodes <- paste0("V", seq_len(n))
  ord <- sample(nodes)
  p <- runif(1, 0.05, 0.6)
  pb <- if (runif(1) < 0.5) 0 else runif(1, 0, 0.3)    # half of the graphs are DAGs
  ij <- which(upper.tri(matrix(0, n, n)), arr.ind = TRUE)
  kd <- runif(nrow(ij)) < p
  kb <- runif(nrow(ij)) < pb
  from <- c(ord[ij[kd, 1]], ord[ij[kb, 1]])
  to <- c(ord[ij[kd, 2]], ord[ij[kb, 2]])
  dir <- c(rep("->", sum(kd)), rep("<->", sum(kb)))
  xy <- sample(nodes, 2L)
  list(nodes = nodes, from = from, to = to, dir = dir, X = xy[1], Y = xy[2])
}

.zc_dag_string <- function(nodes, from, to, dir) {
  paste0("dag {", paste(nodes, collapse = " "), ";",
         paste(from, ifelse(dir == "->", "->", "<->"), to, collapse = ";"), "}")
}

# number of mismatches over `n_graphs` random graphs with `per` random sets each
.zc_compare <- function(n_graphs, per, seed) {
  set.seed(seed)
  bad <- 0L; tot <- 0L; ntrue <- 0L
  for (i in seq_len(n_graphs)) {
    g <- .zc_graph()
    dg <- dagitty::dagitty(.zc_dag_string(g$nodes, g$from, g$to, g$dir))
    for (k in seq_len(per)) {
      Z <- if (k == 1L) character(0) else g$nodes[runif(length(g$nodes)) < runif(1, 0, 0.8)]
      r1 <- dagitty::isAdjustmentSet(dg, Z, g$X, g$Y)
      r2 <- .native_valid_set(g$nodes, g$from, g$to, g$dir, g$X, g$Y, Z)
      tot <- tot + 1L; ntrue <- ntrue + r1
      if (!identical(r1, r2)) bad <- bad + 1L
    }
  }
  c(total = tot, valid = ntrue, mismatches = bad)
}

test_that("valid_adjustment_set equals dagitty::isAdjustmentSet on random DAGs and ADMGs", {
  skip_if_not(.NOT_CRAN)
  r <- .zc_compare(120L, 5L, 2024L)
  expect_equal(unname(r["mismatches"]), 0)
  expect_gt(r[["valid"]], 50)                  # both outcomes occur
  expect_gt(r[["total"]] - r[["valid"]], 50)
})

test_that("valid_adjustment_set equals dagitty on 20,000 random graphs (long)", {
  skip_on_cran()
  skip_if_not(.LONG)
  r <- .zc_compare(20000L, 3L, 7L)
  message(sprintf("VALID-SET graphs=20000 sets=%d valid=%d mismatches=%d", r[["total"]], r[["valid"]], r[["mismatches"]]))
  expect_equal(unname(r["mismatches"]), 0)
})

test_that("conventions: X in Z separates, Y in Z is a target; forbidden nodes; no causal path", {
  nodes <- c("X", "Y", "C", "M", "D", "W")
  from <- c("X", "X", "M", "C", "C", "X", "Y"); to <- c("Y", "M", "Y", "X", "Y", "D", "W")
  dir <- rep("->", 7)
  dg <- dagitty::dagitty(.zc_dag_string(nodes, from, to, dir))
  for (Z in list(character(0), "C", "M", "D", "W", "X", "Y", c("C", "D"), c("C", "M"), c("C", "X"), c("C", "Y"))) {
    expect_identical(.native_valid_set(nodes, from, to, dir, "X", "Y", Z),
                     dagitty::isAdjustmentSet(dg, Z, "X", "Y"), info = paste(Z, collapse = ","))
  }
  # outcome not downstream of the exposure
  from2 <- c("C", "C"); to2 <- c("X", "Y")
  dg2 <- dagitty::dagitty(.zc_dag_string(c("X", "Y", "C"), from2, to2, c("->", "->")))
  for (Z in list(character(0), "C", "Y", c("C", "Y"), "X"))
    expect_identical(.native_valid_set(c("X", "Y", "C"), from2, to2, c("->", "->"), "X", "Y", Z),
                     dagitty::isAdjustmentSet(dg2, Z, "X", "Y"))
  expect_error(.native_valid_set(nodes, from, to, dir, "X", "X", "C"), "distinct")
})

# every graph of the parity fixtures (the datasets are built from them), random Z
test_that("valid_adjustment_set equals dagitty on the graphs of the parity fixtures", {
  skip_if_not(.NOT_CRAN)
  set.seed(5)
  n_graphs <- 0L; bad <- 0L; tot <- 0L
  for (nm in c("asta_table1", "sim1a", "sim1b", "sim2", "sim3")) {
    mv <- get(nm)
    nodes <- mv$nodes
    ed <- mv$edges
    keys <- character(); G <- list()
    for (i in seq_len(nrow(mv$status))) {
      on <- which(!is.na(mv$status[i, ]) & mv$status[i, ] == 1L)   # unknown edges are absent here
      pres <- nodes[mv$present[i, ]]
      k <- paste(paste(pres, collapse = ","), paste(on, collapse = ","))
      if (k %in% keys) next
      keys <- c(keys, k)
      G[[length(G) + 1L]] <- list(pres = pres, on = on)
    }
    for (g in G) {
      dg <- dagitty::dagitty(.zc_dag_string(g$pres, ed$source[g$on], ed$target[g$on], ed$direction[g$on]))
      n_graphs <- n_graphs + 1L
      for (k in 1:3) {
        Z <- if (k == 1L) character(0) else g$pres[runif(length(g$pres)) < runif(1, 0.1, 0.8)]
        r1 <- dagitty::isAdjustmentSet(dg, Z, mv$exposure, mv$outcome)
        r2 <- .native_valid_set(g$pres, ed$source[g$on], ed$target[g$on], ed$direction[g$on],
                                mv$exposure, mv$outcome, Z)
        tot <- tot + 1L
        if (!identical(r1, r2)) bad <- bad + 1L
      }
    }
  }
  message(sprintf("VALID-SET fixtures graphs=%d sets=%d mismatches=%d", n_graphs, tot, bad))
  expect_gt(n_graphs, 100L)
  expect_equal(bad, 0L)
})

# Validity depends only on the subgraph induced by An(X u Y u S): validity of Z in G equals validity
# in the induced subgraph (the basis of the cache key).
test_that("validity depends only on the ancestral subgraph of X, Y and S", {
  set.seed(11)
  nrep <- if (.NOT_CRAN) 400L else 60L
  bad <- 0L
  for (i in seq_len(nrep)) {
    g <- .zc_graph()
    for (k in 1:4) {
      Z <- g$nodes[runif(length(g$nodes)) < runif(1, 0, 0.7)]
      full <- .native_valid_set(g$nodes, g$from, g$to, g$dir, g$X, g$Y, Z)
      anc <- .native_ancestors(g$nodes, g$from, g$to, g$dir, unique(c(g$X, g$Y, Z)))
      keep <- g$nodes %in% anc
      ek <- g$from %in% anc & g$to %in% anc
      sub <- .native_valid_set(g$nodes[keep], g$from[ek], g$to[ek], g$dir[ek], g$X, g$Y, Z)
      if (!identical(full, sub)) bad <- bad + 1L
    }
  }
  expect_equal(bad, 0L)
})

# ---- brute-force reference for the coverage table ----------------------------------

.zc_status_label <- function(bi, s) {
  if (is.na(s)) "not applicable" else if (bi) c("present", "absent")[s] else c("unknown", "causal", "non-causal")[s + 1L]
}

# valid[i, j]: set j valid for row i (rows of `present` / `status`): every completion, dagitty
.zc_ref <- function(nodes, ed, X, Y, present, status, sets, obs) {
  cache <- new.env(parent = emptyenv())
  N <- nrow(present)
  out <- matrix(FALSE, N, length(sets))
  for (i in seq_len(N)) {
    pres <- nodes[present[i, ]]
    st <- status[i, ]
    app <- which(!is.na(st))
    unk <- app[st[app] == 0L]
    comp <- if (length(unk)) expand.grid(rep(list(1:2), length(unk))) else data.frame(row.names = 1L)
    ok <- vapply(sets, function(s) all(s %in% pres) && all(obs[s]), NA)
    for (r in seq_len(nrow(comp))) {
      s2 <- st
      if (length(unk)) s2[unk] <- unlist(comp[r, ], use.names = FALSE)
      on <- app[s2[app] == 1L]
      gk <- paste(paste(pres, collapse = ","), paste(on, collapse = ","))
      for (j in which(ok)) {
        ck <- paste(gk, paste(sets[[j]], collapse = ","), sep = "|")
        v <- cache[[ck]]
        if (is.null(v)) {
          dg <- dagitty::dagitty(.zc_dag_string(pres, ed$source[on], ed$target[on], ed$direction[on]))
          v <- dagitty::isAdjustmentSet(dg, sets[[j]], X, Y)
          cache[[ck]] <- v
        }
        if (!v) ok[j] <- FALSE
      }
      if (!any(ok)) break
    }
    out[i, ] <- ok
  }
  out
}

# per-group status counts of the reference
.zc_ref_status <- function(ed, status, grp) {
  rows <- list()
  for (k in seq_len(nrow(ed))) {
    bi <- ed$direction[k] == "<->"
    tb <- table(group = grp, s = ifelse(is.na(status[, k]), -1L, status[, k]))
    for (a in seq_len(nrow(tb))) for (b in seq_len(ncol(tb))) {
      if (tb[a, b] == 0) next
      s <- as.integer(colnames(tb)[b])
      rows[[length(rows) + 1L]] <- data.table(component_id = ed$comp_id[k], group = as.integer(rownames(tb)[a]),
                                              status = if (s < 0) "not applicable" else .zc_status_label(bi, s),
                                              n = as.numeric(tb[a, b]))
    }
  }
  rbindlist(rows)
}

.zc_registry <- function(seed, max_models = 120, extra_bi = FALSE, unobserved = FALSE) {
  r <- random_registry(seed, max_models = max_models)
  reg <- r$registry
  if (extra_bi) {
    nodes <- reg$source[reg$type == "node"]
    have <- paste(reg$source, reg$target)[reg$type == "edge" & reg$direction == "<->"]
    set.seed(seed)
    cb <- t(utils::combn(nodes, 2))
    cb <- cb[!(paste(cb[, 1], cb[, 2]) %in% have), , drop = FALSE]
    add <- cb[sample.int(nrow(cb), min(nrow(cb), sample(1:3, 1))), , drop = FALSE]
    nn <- nrow(reg)
    new <- data.frame(comp_id = sprintf("C%04d", nn + seq_len(nrow(add))), type = "edge", source = add[, 1],
                      target = add[, 2], direction = "<->", fixed_status = NA_character_, stringsAsFactors = FALSE)
    reg2 <- rbind(reg, new)
    for (a in c("exposure", "outcome", "timing_options", "node_timing", "optional_nodes")) attr(reg2, a) <- attr(reg, a)
    reg <- reg2
  }
  reg$observed <- TRUE
  if (unobserved) {
    cand <- which(reg$type == "node" & !(reg$source %in% c("X", "Y")))
    if (length(cand)) reg$observed[cand[(seed %% length(cand)) + 1L]] <- FALSE
  }
  r$registry <- reg
  r
}

.zc_build <- function(r, ...) {
  tryCatch(build_multiverse(r$registry, r$edge_statuses, r$bidirected_statuses, ...), error = function(e) NULL)
}

# user candidates: random subsets of the nodes other than X and Y (plus the empty set)
.zc_cands <- function(mv, k = 7L, seed = 1L) {
  set.seed(seed)
  pool <- setdiff(mv$nodes, c(mv$exposure, mv$outcome))
  c(list(character(0)), lapply(seq_len(k), function(i) pool[runif(length(pool)) < 0.5]))
}

.zc_check_exact <- function(mv, cands, info) {
  cv <- .coverage_valid(mv, candidates = cands, per_model = TRUE)
  obs <- .mv_observed(mv)
  ref <- .zc_ref(mv$nodes, mv$edges, mv$exposure, mv$outcome, mv$present, mv$status, cv$sets, obs)
  got <- cv$covers[cv$group_of, , drop = FALSE]
  expect_identical(unname(got), unname(ref), info = info)
  expect_equal(sum(cv$groups$n), nrow(mv$present), info = info)
  expect_equal(cv$total, nrow(mv$present), info = info)
  expect_equal(cv$groups$n, as.numeric(tabulate(cv$group_of, nrow(cv$groups))), info = info)
  expect_equal(cv$none_n, sum(rowSums(ref) == 0), info = info)
  # groups = distinct patterns, each exactly once
  expect_identical(anyDuplicated(apply(cv$covers, 1L, paste, collapse = "")), 0L, info = info)
  # status counts
  rs <- .zc_ref_status(mv$edges, mv$status, cv$group_of)
  sc <- copy(cv$status_counts)
  setkey(rs, component_id, group, status); setkey(sc, component_id, group, status)
  expect_identical(sc[, .(component_id, group, status, n)], rs[, .(component_id, group, status, n)], info = info)
  invisible(cv)
}

test_that(".coverage_valid equals the brute-force reference (exact; partial models, absent and unobserved nodes, bidirected edges, timing)", {
  skip_if_not(.NOT_CRAN)
  nseed <- if (.LONG) 120L else 22L
  used <- 0L
  for (sd in seq_len(nseed)) {
    r <- .zc_registry(sd, max_models = if (.LONG) 150 else 80, extra_bi = sd %% 3L == 0L, unobserved = sd %% 4L == 0L)
    mv <- .zc_build(r)
    if (is.null(mv) || is.null(mv$present)) next
    used <- used + 1L
    .zc_check_exact(mv, .zc_cands(mv, 6L, sd), info = paste("registry", sd))
  }
  expect_gt(used, if (.LONG) 80L else 15L)
})

test_that(".coverage_valid default candidates, explicit collections with exclusions, product = explicit", {
  skip_if_not(.NOT_CRAN)
  for (sd in 1:(if (.LONG) 40L else 10L)) {
    mvx <- random_multiverse(sd, max_models = 60L, exclude = TRUE)
    cv <- .coverage_valid(mvx, max_candidates = 4096L, per_model = TRUE)
    nonxy <- setdiff(mvx$nodes, c(mvx$exposure, mvx$outcome))
    expect_equal(length(cv$sets), 2^length(nonxy))
    ref <- .zc_ref(mvx$nodes, mvx$edges, mvx$exposure, mvx$outcome, mvx$present, mvx$status, cv$sets,
                   .mv_observed(mvx))
    expect_identical(unname(cv$covers[cv$group_of, , drop = FALSE]), unname(ref), info = paste("seed", sd))
  }
  # a product collection with exclusions and the explicit collection agree
  r <- .zc_registry(5, 100)
  mv <- .zc_build(r, representation = "product", materialize_limit = 1e6)
  mve <- .zc_build(r, representation = "explicit", max_models = 1e4)
  skip_if(is.null(mv) || is.null(mve))
  a <- .coverage_valid(mv, per_model = TRUE); b <- .coverage_valid(mve, per_model = TRUE)
  expect_identical(a$covers[a$group_of, ], b$covers[b$group_of, ])
  ex <- c(2, 5, 7)
  mv2 <- .mv_exclude(mv, ex); mve2 <- .mv_exclude(mve, ex)
  a <- .coverage_valid(mv2, per_model = TRUE); b <- .coverage_valid(mve2, per_model = TRUE)
  expect_identical(a$covers[a$group_of, ], b$covers[b$group_of, ])
  expect_equal(sum(a$groups$n), .mv_n(mv) - 3)
})

test_that("every minimal adjustment set of a model is valid for it (sanity property)", {
  skip_if_not(.NOT_CRAN)
  chk <- function(mv, info) {
    pm <- .profile_models(mv)
    mk <- pm$models$mas_key
    sets <- unique(unlist(lapply(unique(mk), function(k) lapply(.split_mas_key(k), .parse_set_key)), recursive = FALSE))
    sets <- Filter(function(s) !any(s %in% c(mv$exposure, mv$outcome)), sets)
    if (!length(sets)) return(invisible(0L))
    cv <- .coverage_valid(mv, candidates = sets, per_model = TRUE)
    keys <- vapply(cv$sets, .set_key, "")
    n <- 0L
    for (i in seq_along(mk)) {
      for (k in .split_mas_key(mk[i])) {
        n <- n + 1L
        expect_true(cv$covers[cv$group_of[i], match(k, keys)], info = paste(info, i, k))
      }
    }
    n
  }
  tot <- chk(asta_table1, "asta_table1") + chk(sim2, "sim2") + chk(sim3, "sim3")
  for (sd in 1:(if (.LONG) 60L else 15L)) {
    r <- .zc_registry(sd, 120, extra_bi = sd %% 2L == 0L)
    mv <- .zc_build(r)
    if (is.null(mv) || is.null(mv$present)) next
    tot <- tot + chk(mv, paste("registry", sd))
  }
  expect_gt(tot, 100L)
})

# ---- sampled -----------------------------------------------------------------------

test_that(".coverage_valid sampled: a full sample equals the exact table; partial samples equal the reference", {
  skip_if_not(.NOT_CRAN)
  skip_if_not_installed("dagitty")
  done <- 0L
  for (sd in c(2, 3, 4, 6, 7, 9, 11, 12)) {
    r <- .zc_registry(sd, 150, extra_bi = sd %% 2L == 0L, unobserved = sd %% 3L == 0L)
    mve <- .zc_build(r)
    if (is.null(mve)) next
    N <- .mv_n(mve)
    if (N < 6) next
    cands <- .zc_cands(mve, 6L, sd)
    ex <- .coverage_valid(mve, candidates = cands)
    # whole population as the sample
    mvs <- .zc_build(r, mode = "sampled", n_sample = N, seed = sd)
    expect_message(.zc_build(r, mode = "sampled", n_sample = N + 50, seed = sd), "using all")
    sm <- .coverage_valid(mvs, candidates = cands)
    sig <- function(cv) { s <- apply(cv$covers, 1L, paste, collapse = ""); stats::setNames(cv$groups$n, s)[order(s)] }
    expect_equal(sig(sm), sig(ex))
    expect_equal(sm$weight, 1)
    # a partial sample: per-draw patterns equal the reference on the drawn models
    n_s <- max(4L, floor(N / 3))
    mvp <- .zc_build(r, mode = "sampled", n_sample = n_s, seed = sd + 100L)
    cvp <- .coverage_valid(mvp, candidates = cands, per_model = TRUE)
    st <- .mv_sample_status(mvp)
    blk <- attr(st, "block")
    pres <- mvp$blocks$present[blk, , drop = FALSE] != 0
    ref <- .zc_ref(mvp$nodes, mvp$edges, mvp$exposure, mvp$outcome, pres, unname(st), cvp$sets, .mv_observed(mvp))
    expect_identical(unname(cvp$covers[cvp$group_of, , drop = FALSE]), unname(ref))
    expect_equal(cvp$weight, N / n_s)
    expect_equal(sum(cvp$groups$n), N)                       # weights add up to the population
    expect_equal(cvp$groups$n, cvp$groups$n_draws * N / n_s)
    expect_equal(cvp$none_n, sum(rowSums(ref) == 0) * N / n_s)
    # status counts are weighted draws counts
    expect_equal(sum(cvp$status_counts[component_id == mvp$edges$comp_id[1], n]), N)
    done <- done + 1L
  }
  expect_gt(done, 4L)
})

# ---- symbolic ----------------------------------------------------------------------

.zc_sig <- function(cv) {
  s <- apply(cv$covers, 1L, paste, collapse = "")
  ord <- order(s)
  sc <- copy(cv$status_counts)
  sc[, sig := s[group]]
  setorder(sc, sig, component_id, status)
  list(n = stats::setNames(cv$groups$n, s)[ord], sc = sc[, .(sig, component_id, status, n)])
}

test_that(".coverage_valid symbolic equals exact (counts, joint patterns, status counts) on random multiverses", {
  skip_if_not(.NOT_CRAN)
  nseed <- if (.LONG) 400L else 50L
  used <- 0L; collapsed <- 0L
  for (sd in seq_len(nseed)) {
    r <- .zc_registry(sd + 500L, max_models = if (.LONG) 2500 else 600, extra_bi = sd %% 2L == 0L,
                      unobserved = sd %% 5L == 0L)
    mvx <- .zc_build(r, representation = "product", materialize_limit = 0)
    mvs <- .zc_build(r, mode = "symbolic")
    if (is.null(mvx) || is.null(mvs)) next
    # a few small candidate lists (the lemma is applied with the union of the candidates) and the default
    pool <- setdiff(mvx$nodes, c("X", "Y"))
    set.seed(sd)
    lists <- list(NULL, .zc_cands(mvx, 3L, sd), list(character(0)),
                  list(sample(pool, min(2L, length(pool)))), .zc_cands(mvx, 8L, sd + 1L))
    for (cands in lists) {
      if (is.null(cands) && 2^length(setdiff(pool, mvx$nodes[!.mv_observed(mvx)])) > 64) next
      a <- .coverage_valid(mvx, candidates = cands)
      b <- .coverage_valid(mvs, candidates = cands, symbolic_limit = 1e7)
      sa <- .zc_sig(a); sb <- .zc_sig(b)
      expect_identical(b$sets, a$sets, info = sd)
      expect_equal(sb$n, sa$n, tolerance = 0, info = sd)
      expect_identical(sb$sc, sa$sc, info = sd)
      expect_equal(b$none_n, a$none_n, info = sd)
      expect_equal(b$total, a$total, info = sd)
      expect_identical(sum(as.numeric(b$groups$n_exact)), a$total)
      if (b$stats$terminals < a$total) collapsed <- collapsed + 1L
      used <- used + 1L
    }
  }
  expect_gt(used, if (.LONG) 800L else 100L)
  expect_gt(collapsed, 0L)                 # the relevance lemma actually collapses models
})

test_that("symbolic: terminal limit gives a clear error; a small candidate list is cheap on a large multiverse", {
  skip_if_not(.NOT_CRAN)
  r <- .zc_registry(3, 2000)
  mvs <- .zc_build(r, mode = "symbolic")
  skip_if(is.null(mvs))
  expect_error(.coverage_valid(mvs, symbolic_limit = 1), "sampled")
  # exact 128-bit counts
  cv <- .coverage_valid(mvs, candidates = list(character(0)))
  expect_equal(sum(cv$groups$n), as.numeric(mvs$n_models))
})

# ---- arguments ---------------------------------------------------------------------

test_that(".coverage_valid argument checks and semantics of candidates", {
  mv <- sim2
  expect_error(.coverage_valid(1), "theory_multiverse")
  expect_error(.coverage_valid(mv, candidates = "X2"), "list")
  expect_error(.coverage_valid(mv, candidates = list()), "non-empty")
  expect_error(.coverage_valid(mv, candidates = list(1)), "character")
  expect_error(.coverage_valid(mv, candidates = list("nope")), "unknown node")
  expect_error(.coverage_valid(mv, candidates = list(c("X2", mv$exposure))), "exposure or the outcome")
  expect_error(.coverage_valid(mv, candidates = list(mv$outcome)), "exposure or the outcome")
  expect_error(.coverage_valid(mv, max_candidates = 2), "candidates")
  expect_error(.coverage_valid(mv, max_candidates = 0), "positive")
  expect_error(.coverage_valid(mv, max_candidates = c(1, 2)), "positive")
  expect_error(.coverage_valid(mv, candidates = list("X2", "X3", "X4"), max_candidates = 2), "max_candidates")
  # duplicates collapse, sets are sorted, empty set allowed, canonical order (size, key)
  cv <- .coverage_valid(mv, candidates = list(c("X4", "X2"), c("X2", "X4"), character(0), "X3"))
  expect_identical(cv$sets, list(character(0), "X3", c("X2", "X4")))
  # default candidates: all subsets of the observed non-X, non-Y nodes
  d <- .coverage_valid(mv)
  expect_equal(length(d$sets), 2^3)
  expect_identical(d$sets[[1]], character(0))
  expect_equal(dim(d$covers), c(nrow(d$groups), 8L))
  expect_identical(attr(d$groups, "covers"), d$covers)
  expect_equal(sum(d$groups$n), length(mv))
})

test_that("unobserved nodes and absent nodes make a set invalid", {
  skip_if_not(.NOT_CRAN)
  # asta_table1: an unobserved X2 removes every set containing it
  mv <- asta_table1
  mv2 <- mv
  mv2$components$observed <- TRUE
  mv2$components$observed[mv2$components$source == "X2" & mv2$components$type == "node"] <- FALSE
  d <- .coverage_valid(mv2)
  expect_false(any(vapply(d$sets, function(s) "X2" %in% s, NA)))      # default excludes it
  u <- .coverage_valid(mv2, candidates = list("X2", c("X2", "X3"), "X3", character(0)))
  expect_identical(u$sets, list(character(0), "X2", "X3", c("X2", "X3")))
  expect_identical(u$usable, c(TRUE, FALSE, TRUE, FALSE))
  expect_false(any(u$covers[, which(!u$usable)]))
  # a set with a node absent from some model is invalid for that model
  r <- .zc_registry(8, 150)
  mvo <- .zc_build(r)
  skip_if(is.null(mvo) || is.null(mvo$present))
  opt <- which(colSums(!mvo$present) > 0 & !(mvo$nodes %in% c("X", "Y")))
  skip_if(!length(opt))
  v <- mvo$nodes[opt[1]]
  cv <- .coverage_valid(mvo, candidates = list(v), per_model = TRUE)
  absent <- !mvo$present[, v]
  expect_false(any(cv$covers[cv$group_of[absent], 1]))
})
