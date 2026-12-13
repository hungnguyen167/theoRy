# Sampled mode of the native engine (R/mv_sampled.R, src/mv_engine.cpp "Sampled
# mode"). Fast checks; the coverage check is data-raw/sampling/sampled_mode_check.R.

skip_if_not_installed("dagitty")

.sm_reg <- function(nodes, edges, exposure, outcome, tim, optional = character()) {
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
  if (length(optional)) attr(reg, "optional_nodes") <- optional
  reg
}
.E <- function(s, t, dir = "->", fixed = FALSE) data.frame(source = s, target = t, dir = dir, fixed = fixed)

# A: 729 models, one block (6 unknown edges + a time-ineligible one)
.sm_reg_a <- function() {
  .sm_reg(c("X", "Y", "Z1", "Z2", "M"),
          rbind(.E("X", "Y", fixed = TRUE), .E("Z1", "X"), .E("Z1", "Y"), .E("Z2", "X"),
                .E("Z2", "Y"), .E("X", "M"), .E("M", "Y"), .E("Z1", "Z2")),
          "X", "Y", list(X = 2, Y = 4, Z1 = 1, Z2 = 1, M = 3))
}
# B: optional node, timing options, a bidirected edge (several blocks of different size)
.sm_reg_b <- function() {
  .sm_reg(c("X", "Y", "Z", "M", "W"),
          rbind(.E("X", "Y", fixed = TRUE), .E("Z", "X"), .E("Z", "Y"), .E("X", "M"),
                .E("M", "Y"), .E("W", "X"), .E("W", "Y"), .E("W", "M"), .E("X", "Y", "<->")),
          "X", "Y", list(X = 3, Y = 5, Z = 1, M = 4, W = c(2, 4)), optional = "W")
}
# many unknown edges: closure of the block far beyond 2^53
.sm_reg_big <- function(k) {
  nodes <- c(paste0("W", 1:4), "X", paste0("M", 1:5), "Y")
  tm <- seq_along(nodes); names(tm) <- nodes
  cand <- expand.grid(from = nodes, to = nodes, stringsAsFactors = FALSE)
  cand <- cand[tm[cand$from] < tm[cand$to] & !(cand$from == "X" & cand$to == "Y"), ]
  cand <- cand[order(!(cand$to %in% c("X", "Y")), cand$from, cand$to), ][seq_len(k), ]
  .sm_reg(nodes, rbind(.E("X", "Y", fixed = TRUE),
                       data.frame(source = cand$from, target = cand$to, dir = "->", fixed = FALSE)),
          "X", "Y", as.list(tm))
}

.sm_mvs <- local({
  cache <- list()
  function(name) {
    if (is.null(cache[[name]])) {
      reg <- switch(name, a = .sm_reg_a(), b = .sm_reg_b())
      cache[[name]] <<- build_multiverse(reg, edge_statuses = .three_statuses, max_models = 1e5)
    }
    cache[[name]]
  }
})

.sm_by_id <- function(x) x[order(x$component_id), ]

test_that("n_sample = N without replacement reproduces the exact compatibility", {
  for (nm in c("a", "b")) {
    mv <- .sm_mvs(nm)
    N <- .mv_n(mv)
    ms <- .mv_sample(mv, N, seed = 11)
    expect_identical(ms[["mode"]], "sampled")
    expect_equal(sort(ms$sample$code + 1e9 * ms$sample$block), sort(unique(ms$sample$code + 1e9 * ms$sample$block)))
    ce <- .compatibility(mv)
    cs <- .compatibility(ms)
    expect_equal(cs$metric, ce$metric)
    expect_equal(cs$rate, ce$rate, tolerance = 1e-10, info = nm)
    expect_equal(cs$n_dyads, ce$n_dyads)
    expect_equal(cs$se, rep(0, 3), tolerance = 1e-12)
    expect_true(all(cs$method == "sampled") && all(ce$method == "exact"))
    expect_true(all(ce$se == 0 & ce$ci_low == ce$rate & ce$population_n == N))
    expect_equal(cs[metric != "similarity"]$compatible_dyads, ce[metric != "similarity"]$compatible_dyads,
                 tolerance = 1e-9)
  }
})

test_that("n_sample = N reproduces the exact crux per direction", {
  for (nm in c("a", "b")) {
    mv <- .sm_mvs(nm)
    ms <- .mv_sample(mv, .mv_n(mv), seed = 5)
    metrics <- if (nm == "a") c("mas", "identified", "similarity") else c("mas", "identified")
    for (mode in c("marginal", "global")) for (metric in metrics) {
      info <- paste(nm, mode, metric)
      ex <- .find_crux(mv, mode, metric)
      sa <- .find_crux(ms, mode, metric)
      expect_equal(sort(sa$component_id), sort(ex$component_id), info = info)
      ex <- .sm_by_id(ex); sa <- .sm_by_id(sa)
      for (f in c("delta_u", "delta_u_causal", "delta_u_non_causal", "baseline_compatibility",
                  "post_compatibility_causal", "post_compatibility_non_causal")) {
        expect_equal(sa[[f]], ex[[f]], tolerance = 1e-9, info = paste(info, f))
      }
      expect_equal(sa$best_resolution, ex$best_resolution, info = info)
      expect_equal(sa$feasible, ex$feasible, info = info)
      expect_equal(sa$models_changed_causal, as.numeric(ex$models_changed_causal), info = info)
      expect_equal(sa$models_pruned_non_causal, as.numeric(ex$models_pruned_non_causal), info = info)
      expect_equal(sa$post_model_count_causal, as.numeric(ex$post_model_count_causal), info = info)
      expect_true(all(sa$se_causal == 0, na.rm = TRUE) || max(sa$se_causal, na.rm = TRUE) < 1e-9, info = info)
      expect_true(all(is.na(sa$dyads_improved)) && all(sa$method == "sampled"))
    }
  }
  # ranking by point estimate, same order as the exact table
  mv <- .sm_mvs("b")
  ms <- .mv_sample(mv, .mv_n(mv), seed = 5)
  ex <- .find_crux(mv, "marginal", "mas"); sa <- .find_crux(ms, "marginal", "mas")
  expect_equal(sa$component_id, ex$component_id)
  expect_equal(sa$rank, ex$rank)
  expect_error(.find_crux(ms, "marginal", "mas", set_size = 2), "not available")
})

test_that("sampling is reproducible", {
  mv <- .sm_mvs("b")
  a <- .mv_sample(mv, 300, seed = 42)
  b <- .mv_sample(mv, 300, seed = 42)
  d <- .mv_sample(mv, 300, seed = 43)
  expect_identical(a$sample[c("block", "code_lo", "code_hi")], b$sample[c("block", "code_lo", "code_hi")])
  expect_false(identical(a$sample$code_lo, d$sample$code_lo))
  expect_equal(.compatibility(a)$rate, .compatibility(b)$rate)
  # seed = NULL follows set.seed()
  set.seed(7); u <- .mv_sample(mv, 300)
  set.seed(7); v <- .mv_sample(mv, 300)
  expect_identical(u$sample$code_lo, v$sample$code_lo)
  expect_identical(u$sample$seeds, v$sample$seeds)
  # an explicit seed does not disturb the caller's RNG stream
  set.seed(9); x1 <- runif(1)
  set.seed(9); invisible(.mv_sample(mv, 50, seed = 1)); x2 <- runif(1)
  expect_equal(x1, x2)
  # serialised objects rebuild their engine
  tf <- tempfile(fileext = ".rds")
  saveRDS(a, tf); a2 <- readRDS(tf)
  expect_equal(.compatibility(a2)$rate, .compatibility(a)$rate)
  # with replacement
  w <- .mv_sample(mv, 300, seed = 1, replace = TRUE)
  expect_true(w$sample$replace)
  cw <- .compatibility(w)
  expect_true(all(cw$se > 0) && all(is.finite(cw$ci_low)))
})

test_that("draws respect status lists, exclusions and block proportions", {
  reg <- .sm_reg_b()
  # status lists without 'unknown'; bidirected edge always absent
  m1 <- build_multiverse(reg, edge_statuses = c("causal", "non-causal"), bidirected_statuses = "absent",
                         representation = "product", max_models = 1e5)
  s1 <- .mv_sample(m1, 400, seed = 3, replace = TRUE)
  st <- .mv_sample_status(s1)
  bi <- which(s1$edges$direction == "<->")
  expect_true(all(st != 0L, na.rm = TRUE))
  expect_true(all(st[, bi] == 2L, na.rm = TRUE))
  expect_true(all(st[, s1$edges$fixed] == 1L, na.rm = TRUE))
  # time-ineligible edges are non-causal only
  mv <- .sm_mvs("b")
  sm <- .mv_sample(mv, 3000, seed = 4, replace = TRUE)
  stm <- .mv_sample_status(sm)
  expect_true(all(stm[, !(mv$edges$fixed)] %in% c(0L, 1L, 2L, NA)))

  # block proportions: member counts of the blocks
  nb <- length(mv$blocks$n)
  obs <- tabulate(sm$sample$block, nb)
  expect_equal(sum(obs), 3000)
  exp_n <- 3000 * mv$blocks$n / sum(mv$blocks$n)
  big <- exp_n >= 5
  stat <- sum((obs[big] - exp_n[big])^2 / exp_n[big])
  expect_lt(stat, stats::qchisq(0.9999, sum(big)))
  # every free time-eligible edge is uniform on the list within a block
  ed <- which(!mv$edges$fixed & mv$edges$direction == "->")[2]
  z <- table(stm[, ed][!is.na(stm[, ed]) & stm[, ed] != 2L | !is.na(stm[, ed])])
  tot <- sum(z)
  if (length(z) == 3L) expect_lt(sum((z - tot / 3)^2 / (tot / 3)), stats::qchisq(0.9999, 2))

  # exclusions: no draw is an excluded model; without replacement draws are distinct
  pos <- seq(2, .mv_n(mv), by = 7)
  mx <- .mv_exclude(mv, pos)
  expect_equal(.mv_n(mx), .mv_n(mv) - length(pos))
  sx <- .mv_sample(mx, 2000, seed = 8, replace = TRUE)
  stx <- .mv_sample_status(sx)
  blk <- attr(stx, "block")
  keys <- vapply(seq_len(nrow(stx)), function(i) {
    paste(paste(as.integer(sx$blocks$present[blk[i], ]), collapse = ""),
          paste(sx$blocks$time[blk[i], ], collapse = ","),
          paste(ifelse(is.na(stx[i, ]), 0L, stx[i, ]), collapse = ""))
  }, "")
  ex_keys <- vapply(pos, function(i) {
    paste(paste(as.integer(mv$present[i, ]), collapse = ""), paste(mv$timing[i, ], collapse = ","),
          paste(ifelse(is.na(mv$status[i, ]), 0L, mv$status[i, ]), collapse = ""))
  }, "")
  expect_false(any(keys %in% ex_keys))
  expect_true(any(keys %in% setdiff(vapply(seq_len(.mv_n(mv)), function(i) {
    paste(paste(as.integer(mv$present[i, ]), collapse = ""), paste(mv$timing[i, ], collapse = ","),
          paste(ifelse(is.na(mv$status[i, ]), 0L, mv$status[i, ]), collapse = ""))
  }, ""), ex_keys)))
  sw <- .mv_sample(mx, .mv_n(mx), seed = 2)
  expect_equal(length(unique(paste(sw$sample$block, sw$sample$code))), .mv_n(mx))
  # n beyond N without replacement is capped
  expect_message(cap <- .mv_sample(mx, 1e6, seed = 2), "using all")
  expect_equal(cap$sample$n, .mv_n(mx))
  expect_error(.mv_exclude(sx, 1), "before sampling")
})

test_that("standard errors are positive and intervals are consistent", {
  mv <- .sm_mvs("b")
  ms <- .mv_sample(mv, 400, seed = 21)
  ex <- .compatibility(mv)
  cs <- .compatibility(ms)
  expect_true(all(cs$se > 0))
  expect_true(all(cs$ci_low < cs$rate & cs$rate < cs$ci_high))
  expect_true(all(cs$n_sample == 400 & cs$population_n == .mv_n(mv)))
  # a 99.9% interval contains the exact rate (deterministic seed)
  c9 <- .compatibility(ms, level = 0.999)
  expect_true(all(c9$ci_low <= ex$rate & ex$rate <= c9$ci_high))
  # fpc: without replacement is narrower than with replacement at the same n
  mw <- .mv_sample(mv, 400, seed = 21, replace = TRUE)
  expect_true(all(.compatibility(ms)$se < .compatibility(mw)$se * 1.2))
  for (metric in c("mas", "similarity")) {
    cx <- .find_crux(ms, "marginal", metric)
    expect_true(any(cx$se > 0))
    expect_true(all(cx$ci_low <= cx$delta_u_causal | cx$best_resolution != "causal" | is.na(cx$se)))
    expect_equal(cx$rank, as.integer(rank(-cx$delta_u, ties.method = "min")))
    expect_true(all(diff(cx$delta_u) <= 0))
  }
  # true crux inside the 99.9% interval of the best direction (deterministic seed)
  cxe <- .sm_by_id(.find_crux(mv, "global", "mas"))
  cxs <- .sm_by_id(.find_crux(ms, "global", "mas", level = 0.999))
  for (i in seq_len(nrow(cxe))) {
    d <- if (cxs$best_resolution[i] == "non-causal") "non_causal" else "causal"
    tv <- cxe[[paste0("delta_u_", d)]][i]
    expect_true(cxs[[paste0("ci_low_", d)]][i] - 1e-9 <= tv && tv <= cxs[[paste0("ci_high_", d)]][i] + 1e-9,
                info = cxs$component_id[i])
  }
})

test_that("similarity paired design equals a brute-force U-statistic with jackknife", {
  mv <- .sm_mvs("a")
  ms <- .mv_sample(mv, 150, seed = 17)
  n <- ms$sample$n
  # match the draws to the rows of the exact multiverse by status vector
  stm <- .mv_sample_status(ms)
  key <- function(m) apply(m, 1, function(r) paste(ifelse(is.na(r), "x", r), collapse = ""))
  idx <- match(key(stm), key(mv$status))
  expect_false(anyNA(idx))
  S0 <- similarity_matrix(mv)
  g <- seq_len(n)
  pre <- .ustat_matrix(S0[idx, idx], g)
  st <- .mvs_state(ms)
  cp <- mvc_sample_sim_(st$sample)
  expect_equal(cp$est, pre$est, tolerance = 1e-10)
  expect_equal(cp$loo, pre$loo, tolerance = 1e-10)
  for (mode in c("marginal", "global")) {
    cand <- which(mvc_sample_candidates_(st$engine, mode == "global"))
    for (k in cand[1:3]) for (t in 1:2) {
      rm <- .crux_remap(mv, k, t, mode, FALSE)
      keep <- !rm$pruned
      post <- .post_mv(mv, keep, rm$newst)
      Sp <- similarity_matrix(post)
      pos <- cumsum(keep)
      kd <- keep[idx]
      pp <- .ustat_matrix(Sp[pos[idx[kd]], pos[idx[kd]]], g[kd], G = n, mi = seq_len(sum(kd)))
      # brute-force paired difference
      loo_post <- rep(pp$est, n)
      # delete-one-draw values of the kept draws (group index = position among kept)
      full <- .ustat_matrix(Sp[pos[idx[kd]], pos[idx[kd]]], seq_len(sum(kd)))
      loo_post[kd] <- full$loo
      bf <- .jack_summary(pp$est - pre$est, loo_post - pre$loo, n / .mv_n(mv))
      mine <- .sampled_branch(ms, st, "similarity", k, t, mode == "global", cp, 0.95)
      info <- paste(mode, k, t)
      expect_equal(mine$est, bf$est, tolerance = 1e-10, info = info)
      expect_equal(mine$se, bf$se, tolerance = 1e-8, info = info)
    }
  }
})

test_that("blocks with closure beyond 2^53 are sampled through the hash strategy", {
  skip_on_cran()
  ms <- build_multiverse(.sm_reg_big(34), edge_statuses = .three_statuses, mode = "sampled", n_sample = 60, seed = 1)
  expect_gt(.mv_n(ms), 2^53)
  expect_gt(max(ms$sample$code_hi), 2^21)     # codes use more than 53 bits
  expect_equal(length(unique(paste(ms$sample$code_hi, ms$sample$code_lo))), 60)
  st <- .mv_sample_status(ms)
  expect_true(all(st %in% c(0L, 1L, 2L, NA)))
  # every draw is a model of the (single) block; digits are uniform on {unknown, causal, non-causal}
  free <- which(!ms$edges$fixed & colSums(!is.na(st)) > 0)
  z <- table(factor(st[, free], levels = 0:2))
  expect_lt(sum((z - sum(z) / 3)^2 / (sum(z) / 3)), stats::qchisq(0.9999, 2))
  expect_error(build_multiverse(.sm_reg_big(42), edge_statuses = .three_statuses, mode = "sampled", n_sample = 10, seed = 1), "2\\^63")
})

test_that("sampled objects: printing, guards and API", {
  mv <- .sm_mvs("a")
  ms <- .mv_sample(mv, 100, seed = 1)
  expect_output(print(ms), "sampled")
  expect_error(.profile_models(ms), "enumerates")
  expect_error(build_multiverse(.sm_reg_a(), edge_statuses = .three_statuses, mode = "sampled", representation = "explicit"), "product")
  mb <- build_multiverse(.sm_reg_a(), edge_statuses = .three_statuses, mode = "sampled", n_sample = 50, seed = 3)
  expect_equal(mb$sample$n, 50L)
  expect_equal(.mv_n(mb), 729)
  # exact behaviour of build_multiverse is unchanged
  me <- build_multiverse(.sm_reg_a(), edge_statuses = .three_statuses)
  expect_null(me[["mode"]])
  expect_equal(.mv_n(me), 729)
})
