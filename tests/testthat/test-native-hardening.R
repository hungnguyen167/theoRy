# Input validation and robustness of the native layer (src/*.cpp): registry checks,
# typed external pointers, NA handling, symbolic engines rejecting enumeration.

.hg_reg <- function(...) {
  base <- list(V = 3L, names = c("X", "Y", "Z"), src = c(1L, 3L, 3L), tgt = c(2L, 1L, 2L),
               directed = c(1L, 1L, 1L), fixed = c(1L, 0L, 0L), x = 1L, y = 2L)
  utils::modifyList(base, list(...))
}
.hg_blocks <- function() {
  list(present = matrix(1L, 1, 3), time = matrix(c(2L, 3L, 1L), 1, 3))
}
.hg_product <- function(reg = .hg_reg()) {
  b <- .hg_blocks()
  mvc_new_product_(reg, b$present, b$time, 1L, 0:2, 0:1, numeric(), 1e6, "auto")
}
.hg_symbolic <- function() {
  b <- .hg_blocks()
  mvs_new_(.hg_reg(), b$present, b$time, 1L, 0:2, 0:1)
}

test_that("a well-formed registry builds an engine", {
  e <- .hg_product()
  expect_equal(mvc_n_models_(e), 9)
})

test_that("registry input is validated before any bit operation", {
  b <- .hg_blocks()
  mk <- function(reg) mvc_new_product_(reg, b$present, b$time, 1L, 0:2, 0:1, numeric(), 1e6, "auto")
  expect_error(mk(.hg_reg(V = 1L)), "2 to 64")
  expect_error(mk(.hg_reg(V = 65L)), "2 to 64")
  expect_error(mk(.hg_reg(V = NA_integer_)), "2 to 64")
  expect_error(mk(.hg_reg(names = c("X", "Y"))), "one name per node")
  expect_error(mk(.hg_reg(tgt = c(2L, 1L))), "equal length")
  expect_error(mk(.hg_reg(fixed = c(1L, 0L))), "equal length")
  expect_error(mk(.hg_reg(src = c(1L, 3L, 9L))), "out of range")
  expect_error(mk(.hg_reg(src = c(1L, 3L, 0L))), "out of range")
  expect_error(mk(.hg_reg(src = c(1L, 3L, NA))), "NA")
  expect_error(mk(.hg_reg(src = c(1L, 3L, 2L), tgt = c(2L, 1L, 2L))), "different nodes")
  expect_error(mk(.hg_reg(x = 0L)), "exposure and outcome")
  expect_error(mk(.hg_reg(y = 4L)), "exposure and outcome")
  expect_error(mk(.hg_reg(x = NA_integer_)), "exposure and outcome")
  expect_error(mk(.hg_reg(y = 1L)), "different nodes")
  expect_error(mvc_new_product_(.hg_reg(), b$present, b$time, 0L, 0:2, 0:1, numeric(), 1e6, "auto"),
               "at least one block")
})

test_that("external pointers are type-checked", {
  e <- .hg_product()
  cl <- cl_pack_(matrix(1L, 2, 2), matrix(1L, 2, 2), matrix(1L, 2, 1), 2L, 2L, 1L)
  expect_error(mvc_n_models_(cl), "not a engine object")
  expect_error(cl_sim_row_(e, 1L), "not a claim table")
  expect_error(mvc_n_models_(NULL), "not a engine object")
  expect_error(mvc_n_models_(1L), "not a engine object")
  expect_error(mvc_sample_classes_(e), "not a sample object")
  expect_equal(cl_sim_row_(cl, 1L), c(1, cl_sim_row_(cl, 1L)[2]))
})

test_that("symbolic engines refuse the entry points that enumerate models", {
  s <- .hg_symbolic()
  expect_error(mvc_run_(s), "symbolic")
  expect_error(mvc_class_of_(s), "symbolic")
  expect_error(mvc_member_codes_(s), "symbolic")
  expect_error(mvc_compat_(s), "symbolic")
  expect_error(mvc_sim_exact_(s), "symbolic")
  expect_error(mvc_sim_row_(s, 1L, 0), "symbolic")
  expect_error(mvc_sim_subset_(s, 1L), "symbolic")
  expect_error(mvc_profile_(s, 1L, 0), "symbolic")
  expect_error(mvc_sample_draw_(s, 3, 1L, 2L, TRUE), "symbolic")
  expect_error(mvc_crux_(s, list(1L), list(1L), 1L, 1L, FALSE, FALSE, "mas", FALSE, FALSE, NA_real_,
                         "auto", 1e6, 1e6), "symbolic")
  expect_equal(mvs_run_(s)$n_models, 9)
})

test_that("NA and fractional numbers are rejected before they are cast", {
  e <- .hg_product()
  expect_error(mvc_profile_(e, NA_integer_, 0), "out of range")
  expect_error(mvc_profile_(e, 1L, NA_real_), "code")
  expect_error(mvc_profile_(e, 1L, 1.5), "code")
  expect_error(mvc_profile_(e, 1L, Inf), "code")
  expect_error(mvc_profile_(e, 1L, -1), "code")
  expect_error(mvc_decode_(e, NA_integer_, 0), "out of range")
  expect_error(mvc_decode_(e, 1L, NaN), "code")
  expect_error(mvc_encode_(e, NA_integer_, c(1L, 0L, 0L)), "out of range")
  expect_error(mvc_encode_(e, 1L, c(1L, 0L, NA)), "missing status")
  expect_error(mvc_sample_draw_(e, 2.5, 1L, 1L, TRUE), "whole number")
  d <- mvc_sample_draw_(e, 3, 1L, 1L, TRUE)
  expect_error(mvc_sample_new_(e, d$block, c(0.5, 0, 0), d$code_hi), "code_lo")
  expect_error(mvc_sample_new_(e, d$block, d$code_lo, c(NA, 0, 0)), "code_hi")
  expect_error(mvc_sample_new_(e, d$block, d$code_lo, c(2^32, 0, 0)), "code_hi")
  expect_error(mvc_sample_new_(e, c(NA, 1L, 1L), d$code_lo, d$code_hi), "out of range")
  s <- mvs_new_(.hg_reg(), .hg_blocks()$present, .hg_blocks()$time, 1L, 0:2, 0:1)
  expect_error(mvs_canon_codes_(s, 1L, 0.5), "code")
  expect_error(mvs_canon_codes_(s, NA_integer_, 0), "out of range")
  expect_error(mvs_class_codes_(s, 1L, NaN), "code")
  expect_error(mv_native_mas_(3L, 1L, 2L, integer(), integer(), NA_integer_, 2L), "out of range")
  expect_error(mv_native_identified_(3L, 1L, 2L, integer(), integer(), 1L, NA_integer_), "out of range")
  expect_error(mv_native_mas_(3L, c(1L, NA), c(2L, 3L), integer(), integer(), 1L, 2L), "out of range")
})

test_that("cl_pack_ rejects status codes outside NA / 0 / 1 / 2", {
  ok <- function(st) cl_pack_(matrix(1L, 2, 2), matrix(1L, 2, 2), matrix(st, 2, 1), 2L, 2L, 1L)
  expect_silent(ok(c(0L, 2L)))
  expect_silent(ok(c(NA, 1L)))
  expect_error(ok(c(3L, 1L)), "status must be")
  expect_error(ok(c(-1L, 1L)), "status must be")
})

test_that("closed form refuses NaN weights", {
  e <- .hg_product()
  nb <- length(mvc_blocks_(e)$size)
  m <- mvc_blocks_(e)$n_edges
  w <- lapply(seq_len(nb), function(b) matrix(1, m[b], 3))
  expect_true(all(is.finite(mvc_sim_closed_(e, w))))
  w[[1]][1, 2] <- NaN
  expect_error(mvc_sim_closed_(e, w), "NaN")
  w[[1]][1, 2] <- Inf
  expect_error(mvc_sim_closed_(e, w), "finite")
})

test_that("exact counts: dyad sums are integers and agree with the symbolic mode", {
  e <- .hg_product()
  s <- .hg_symbolic()
  ce <- mvc_compat_(e)
  cs <- mvs_compat_(s)
  expect_equal(ce$mas, cs$mas)
  expect_equal(ce$identified, cs$identified)
  expect_equal(ce$mas, round(ce$mas))
})

test_that("symbolic crux cache lives in the engine (second metric reuses it, no global state)", {
  s <- .hg_symbolic()
  args <- function(metric) list(s, list(2L), list(1L), 1L, 1L, FALSE, FALSE, metric, FALSE, FALSE, NA_real_,
                                "closed", 1e6, 1e6)
  r1 <- do.call(mvs_crux_, args("mas"))
  r2 <- do.call(mvs_crux_, args("identified"))
  expect_true(r1$feasible && r2$feasible)
  s2 <- .hg_symbolic()
  a2 <- args("mas"); a2[[1]] <- s2
  expect_equal(do.call(mvs_crux_, a2)$post_stat, r1$post_stat)
})

test_that("crux accumulators of a group must be consecutive when auxiliary models are counted", {
  e <- .hg_product()
  expect_error(mvc_crux_(e, list(2L, 3L, 2L), list(1L, 1L, 2L), c(1L, 2L, 1L), 2L, TRUE, FALSE, "mas",
                         FALSE, TRUE, NA_real_, "auto", 1e6, 1e6), "consecutive")
})
