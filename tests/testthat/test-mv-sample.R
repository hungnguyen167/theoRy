# Sampling estimators and designs (R/mv_sample.R). Fast checks only; the
# coverage study is data-raw/sampling/sampling_study.R.

.bf_ustat <- function(cls, F, group = seq_along(cls), model = seq_along(cls)) {
  n <- length(cls); s <- 0; m <- 0
  for (i in seq_len(n)) for (j in seq_len(n)) {
    if (group[i] != group[j] && model[i] != model[j]) { s <- s + F[cls[i], cls[j]]; m <- m + 1 }
  }
  s / m
}
.bf_jack <- function(cls, F, group = seq_along(cls), model = seq_along(cls), fpc = 0) {
  ug <- unique(group)
  loo <- vapply(ug, function(g) {
    k <- group != g
    .bf_ustat(cls[k], F, group[k], model[k])
  }, 0)
  G <- length(ug)
  sqrt((1 - fpc) * (G - 1) / G * sum((loo - mean(loo))^2))
}
.rand_F <- function(K, sym = FALSE) {
  F <- matrix(rbinom(K * K, 1, 0.5), K, K)
  if (sym) F[lower.tri(F)] <- t(F)[lower.tri(F)]
  F
}

test_that("mixed-radix codes round-trip", {
  r <- c(3L, 2L, 3L)
  dg <- as.matrix(expand.grid(0:2, 0:1, 0:2))
  storage.mode(dg) <- "integer"
  code <- .encode_digits(dg, r)
  expect_equal(sort(code), 0:17)
  expect_equal(.decode_code(code, r), unname(dg))
  expect_equal(.block_sizes(list(r, integer(0))), c(18, 1))
})

test_that("designs return valid draws", {
  set.seed(1)
  rad <- list(c(3L, 3L), c(3L, 2L, 3L), integer(0))
  sz <- .block_sizes(rad)
  for (d in c("uniform", "uniform_wor", "balanced")) {
    s <- .sample_codes(rad, 20, d)
    expect_equal(nrow(s), 20)
    expect_true(all(s$code >= 0 & s$code < sz[s$block]))
  }
  s <- .sample_codes(rad, 28, "uniform_wor")
  expect_equal(anyDuplicated(paste(s$block, s$code)), 0)
  # without replacement, n = N: the whole multiverse
  s <- .sample_codes(rad, sum(sz), "uniform_wor")
  expect_equal(sort(paste(s$block, s$code)),
               sort(unlist(lapply(seq_along(sz), function(b) paste(b, seq_len(sz[b]) - 1)))))
  expect_error(.sample_codes(rad, 100, "uniform_wor"), "exceeds")
})

test_that("uniform design draws blocks in proportion to size", {
  set.seed(2)
  rad <- list(c(3L, 3L, 3L), c(2L), integer(0))   # sizes 27, 2, 1
  s <- .sample_codes(rad, 30000, "uniform")
  expect_equal(unname(table(factor(s$block, 1:3)) / 30000), sz <- c(27, 2, 1) / 30,
               tolerance = 0.01, ignore_attr = TRUE)
})

test_that("balanced design is exactly balanced", {
  set.seed(3)
  r <- c(3L, 2L, 4L)
  rad <- list(r)
  for (n in c(12, 24, 25, 50)) {
    s <- .sample_codes(rad, n, "balanced")
    dg <- .decode_code(s$code, r)
    for (j in seq_along(r)) {
      tb <- tabulate(dg[, j] + 1L, r[j])
      expect_lte(max(tb) - min(tb), 1)
      expect_true(all(tb %in% c(n %/% r[j], ceiling(n / r[j]))))
    }
  }
  # blocks proportional to size, to within 1
  rad2 <- list(c(3L, 3L), c(3L, 3L, 3L), c(2L))      # 9, 27, 2
  s <- .sample_codes(rad2, 100, "balanced")
  tb <- tabulate(s$block, 3)
  w <- c(9, 27, 2) / 38 * 100
  expect_true(all(abs(tb - w) < 1))
  # edge margins balanced inside every block
  dg <- .decode_code(s$code[s$block == 2], c(3L, 3L, 3L))
  expect_lte(diff(range(tabulate(dg[, 2] + 1L, 3))), 1)
  # batches: groups are batches
  s <- .sample_codes(rad2, 100, "balanced", batches = 5)
  expect_equal(unname(table(s$group)), rep(20L, 5), ignore_attr = TRUE)
  expect_equal(s$batch, s$group)
})

test_that("systematic block counts are unbiased", {
  set.seed(4)
  w <- c(0.2, 0.5, 0.3)
  m <- rowMeans(replicate(4000, .systematic_counts(w, 7)))
  expect_equal(m, 7 * w, tolerance = 0.02)
})

test_that("fibre design returns complete fibres", {
  set.seed(5)
  rad <- list(c(3L, 2L, 3L), c(3L, 3L), integer(0))
  fp <- c(3L, 1L, NA)
  s <- .sample_codes(rad, 40, "fiber", fiber_pos = fp)
  expect_lte(length(unique(s$group)), 40)
  expect_gt(length(unique(s$group)), 5)
  for (g in unique(s$group)) {
    x <- s[s$group == g, ]
    x <- x[!duplicated(x$code), ]     # a fibre drawn twice is one group
    expect_equal(length(unique(x$block)), 1)
    r <- rad[[x$block[1]]]
    expect_equal(nrow(x), if (is.na(fp[x$block[1]])) 1 else r[fp[x$block[1]]])
    if (nrow(x) > 1) {
      dg <- .decode_code(x$code, r)
      p <- fp[x$block[1]]
      expect_equal(sort(dg[, p]), 0:(r[p] - 1))
      expect_equal(nrow(unique(dg[, -p, drop = FALSE])), 1)
    }
  }
  # every model equally likely: block share proportional to size
  s <- .sample_codes(rad, 20000, "fiber", fiber_pos = fp)
  expect_equal(unname(table(factor(s$block, 1:3)) / nrow(s)), c(18, 9, 1) / 28,
               tolerance = 0.02, ignore_attr = TRUE)
})

test_that("rate estimator is exact on the whole multiverse and matches brute force", {
  set.seed(6)
  K <- 5; N <- 40
  cls <- sample.int(K, N, TRUE)
  F <- .rand_F(K)
  e <- .u_stat_rate(cls, F)
  expect_equal(e$est, .bf_ustat(cls, F))
  # class-count identity of spec 6.2
  n <- tabulate(cls, K)
  expect_equal(e$est, (sum(outer(n, n) * F) - sum(n * diag(F))) / (N * (N - 1)))
  # jackknife SE equals brute-force delete-one
  expect_equal(e$se, .bf_jack(cls, F))
  # with fpc
  expect_equal(.u_stat_rate(cls, F, fpc = 0.3)$se, .bf_jack(cls, F, fpc = 0.3))
  # grouped (delete-group)
  grp <- rep(1:10, each = 4)
  eg <- .u_stat_rate(cls, F, group = grp)
  expect_equal(eg$est, .bf_ustat(cls, F, grp))
  expect_equal(eg$se, .bf_jack(cls, F, grp))
  # repeated models share a group
  g2 <- c(1, 1, 2, 3, 3, 3, 4, 5, 6, 7, 8, 9)
  c2 <- sample.int(K, 12, TRUE)
  c2[g2 == 1] <- c2[1]; c2[g2 == 3] <- c2[4]
  expect_equal(.u_stat_rate(c2, F, model = g2)$est, .bf_ustat(c2, F, model = g2))
  expect_equal(.u_stat_rate(c2, F, model = g2)$se, .bf_jack(c2, F, model = g2))
  # groups and models together (batches with duplicate models across batches)
  c3 <- sample.int(K, 24, TRUE)
  m3 <- sample.int(15, 24, TRUE); c3 <- c(sample.int(K, 15, TRUE))[m3]
  b3 <- rep(1:4, each = 6)
  e3 <- .u_stat_rate(c3, F, group = b3, model = m3)
  expect_equal(e3$est, .bf_ustat(c3, F, b3, m3))
  expect_equal(e3$se, .bf_jack(c3, F, b3, m3))
  e4 <- .u_stat_rate(c3, F, model = m3)
  expect_equal(c(e4$est, e4$se), c(.bf_ustat(c3, F, model = m3), .bf_jack(c3, F, model = m3)))
})

test_that("matrix (similarity) estimator agrees with the class estimator", {
  set.seed(7)
  cls <- sample.int(4, 25, TRUE)
  F <- .rand_F(4, sym = TRUE) * 0.7
  S <- F[cls, cls]
  grp <- rep(1:5, 5)
  a <- .u_stat_rate(cls, F, grp)
  b <- .u_stat_similarity(S, group = grp)
  expect_equal(unlist(a[c("est", "se", "lo", "hi")]), unlist(b[c("est", "se", "lo", "hi")]))
  m <- c(1:20, 1:5)
  cls2 <- c(cls[1:20], cls[1:5])
  a <- .u_stat_rate(cls2, F, grp, m)
  b <- .u_stat_similarity(F[cls2, cls2], group = grp, model = m)
  expect_equal(unlist(a[c("est", "se")]), unlist(b[c("est", "se")]))
  a <- .u_stat_rate(cls, F)
  b <- .u_stat_similarity(S)
  expect_equal(a$se, b$se)
})

test_that("claim-based similarity matrix equals similarity_matrix()", {
  reg <- data.frame(
    comp_id = c(sprintf("C%d", 1:4), sprintf("E%d", 1:5)),
    type = c(rep("node", 4), rep("edge", 5)),
    source = c("X", "Y", "Z", "W", "X", "Z", "Z", "W", "W"),
    target = c(NA, NA, NA, NA, "Y", "X", "Y", "X", "Y"),
    direction = c(rep(NA, 4), rep("->", 5)),
    fixed_status = c(rep(NA, 4), "causal", rep(NA, 4)), stringsAsFactors = FALSE)
  attr(reg, "exposure") <- "X"; attr(reg, "outcome") <- "Y"
  attr(reg, "node_timing") <- c(X = 2L, Y = 3L, Z = 1L)
  attr(reg, "timing_options") <- list(X = 2L, Y = 3L, Z = 1L, W = c(1L, 2L))
  attr(reg, "optional_nodes") <- "W"
  mv <- build_multiverse(reg)
  S <- similarity_matrix(mv)
  K <- .claim_matrix(mv)
  A <- (!is.na(mv$status)) + 0
  U <- (!is.na(mv$status) & mv$status == 0L) + 0
  expect_equal(unname(.sim_matrix(K, A, U)), unname(S))
  # whole multiverse: estimate is the exact mean over distinct pairs
  e <- .u_stat_similarity(K, A, U)
  expect_equal(e$est, (sum(S) - sum(diag(S))) / (nrow(S) * (nrow(S) - 1)))
})

test_that("paired Delta U is exact on the whole collection and jackknife matches brute force", {
  set.seed(8)
  K <- 6; N <- 36
  pre <- sample.int(K, N, TRUE)
  post <- pmin(K, pre + sample(0:1, N, TRUE))
  kept <- runif(N) > 0.2
  F <- .rand_F(K)
  e <- .paired_delta_u(pre, post, kept, F)
  expect_equal(e$est, .bf_ustat(post[kept], F) - .bf_ustat(pre, F))
  # brute-force delete-one jackknife of the difference
  loo <- vapply(seq_len(N), function(i) {
    k2 <- kept[-i]
    .bf_ustat(post[-i][k2], F) - .bf_ustat(pre[-i], F)
  }, 0)
  se <- sqrt((N - 1) / N * sum((loo - mean(loo))^2))
  expect_equal(e$se, se)
  # separate pre and post matrices
  F2 <- .rand_F(K)
  e2 <- .paired_delta_u(pre, post, kept, F, F2)
  expect_equal(e2$est, .bf_ustat(post[kept], F2) - .bf_ustat(pre, F))
  # identity map: Delta = 0 with SE 0
  e3 <- .paired_delta_u(pre, pre, rep(TRUE, N), F)
  expect_equal(c(e3$est, e3$se), c(0, 0))
  # fewer than two kept: unavailable
  expect_true(is.na(.paired_delta_u(pre, post, c(TRUE, rep(FALSE, N - 1)), F)$est))
  # grouped
  grp <- rep(1:9, each = 4)
  eg <- .paired_delta_u(pre, post, kept, F, group = grp)
  loo <- vapply(1:9, function(g) {
    m <- grp != g
    .bf_ustat(post[m & kept], F, grp[m & kept]) - .bf_ustat(pre[m], F, grp[m])
  }, 0)
  expect_equal(eg$est, .bf_ustat(post[kept], F, grp[kept]) - .bf_ustat(pre, F, grp))
  expect_equal(eg$se, sqrt(8 / 9 * sum((loo - mean(loo))^2)))
})

test_that("paired Delta U with groups and repeated models matches brute force", {
  set.seed(9)
  K <- 5; n <- 30
  m <- sample.int(18, n, TRUE); base <- sample.int(K, 18, TRUE); pb <- pmin(K, base + sample(0:1, 18, TRUE))
  pre <- base[m]; post <- pb[m]
  kept <- (m %% 4) != 0
  grp <- rep(1:6, each = 5)
  F <- .rand_F(K)
  e <- .paired_delta_u(pre, post, kept, F, group = grp, model = m)
  expect_equal(e$est, .bf_ustat(post[kept], F, grp[kept], m[kept]) - .bf_ustat(pre, F, grp, m))
  loo <- vapply(1:6, function(g) {
    k <- grp != g
    .bf_ustat(post[k & kept], F, grp[k & kept], m[k & kept]) - .bf_ustat(pre[k], F, grp[k], m[k])
  }, 0)
  expect_equal(e$se, sqrt(5 / 6 * sum((loo - mean(loo))^2)))
})

test_that("pair-sample mean", {
  e <- .pair_sample_mean(c(0, 1, 1, 0, 1))
  expect_equal(c(e$est, e$se), c(0.6, sd(c(0, 1, 1, 0, 1)) / sqrt(5)))
})
