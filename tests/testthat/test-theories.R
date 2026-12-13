# theory_models() and theory_adjustment_sets() (R/theories.R)

.th_theories <- list(
  common_cause = c("Z -> X", "Z -> Y"),
  mediation    = c("X -> M", "M -> Y", "Z -> Y")
)
.th_reg <- function(silent = "non-causal", th = .th_theories) {
  registry_from_theories(th, nodes = c("Z", "X", "M", "Y"), timing = 1:4,
                         exposure = "X", outcome = "Y", silent = silent)
}
.th_ed <- function(mv, i) {  # causal edges of model i as "S T" strings
  e <- mv$edges
  paste(e$source, e$target)[which(mv$status[i, ] == 1L)]
}

test_that("silent = 'non-causal' makes the region one complete DAG", {
  reg <- .th_reg()
  mv <- build_multiverse(reg, edge_statuses = c("causal", "non-causal"))
  expect_equal(length(mv), 8L)
  cc <- theory_models(mv, "common_cause", registry = reg)
  expect_length(cc, 1L)
  expect_setequal(.th_ed(mv, match(cc, mv$model_ids)), c("Z X", "Z Y", "X Y"))
  me <- theory_models(mv, "mediation", registry = reg)
  expect_length(me, 1L)
  expect_setequal(.th_ed(mv, match(me, mv$model_ids)), c("X M", "M Y", "Z Y", "X Y"))
  expect_identical(attr(me, "theory"), "mediation")
  expect_identical(as.vector(theory_models(mv, c("Z -> X", "Z -> Y"))), as.vector(cc))
})

test_that("silent = 'open' leaves unmentioned edges free", {
  reg <- .th_reg()
  mv <- build_multiverse(reg, edge_statuses = c("causal", "non-causal"))
  open <- theory_models(mv, c("Z -> X", "Z -> Y"), silent = "open")
  expect_length(open, 4L)                      # X -> M and M -> Y free
  zx <- which(paste(mv$edges$source, mv$edges$target) == "Z X")
  expect_true(all(mv$status[open, zx] == 1L))
  expect_true(all(as.vector(theory_models(mv, "common_cause", registry = reg)) %in% open))
  # an explicit denial holds in both modes
  den <- data.frame(source = c("Z", "X"), target = c("Y", "M"), status = c("causal", "non-causal"))
  expect_length(theory_models(mv, den, silent = "open"), 4L)
  expect_length(theory_models(mv, den, silent = "non-causal"), 1L)

  # a registry built with silent = "open" carries the setting
  th <- list(a = c("Z -> X", "Z -> Y"),
             b = data.frame(source = c("X", "M", "Z"), target = c("M", "Y", "X"),
                            status = c("causal", "causal", "non-causal")))
  reg2 <- .th_reg("open", th)
  mv2 <- build_multiverse(reg2, edge_statuses = c("causal", "non-causal"))
  # four open edges: Z -> X (disputed), and Z -> Y, X -> M, M -> Y (each
  # asserted by one theory, not mentioned by the other)
  expect_equal(mv2$n_models, 16)
  a <- theory_models(mv2, "a")
  b <- theory_models(mv2, "b")
  expect_length(a, 4L)   # Z -> X, Z -> Y fixed; X -> M, M -> Y free
  expect_length(b, 2L)   # X -> M, M -> Y causal, Z -> X absent; Z -> Y free
  expect_length(intersect(as.vector(a), as.vector(b)), 0L)
})

test_that("theory timing restricts the region", {
  th <- list(early = list(edges = c("Z -> X", "Z -> Y"), timing = c(M = 1)),
             late  = list(edges = c("Z -> X", "Z -> Y"), timing = c(M = 5)))
  reg <- registry_from_theories(th, nodes = c("Z", "X", "M", "Y"), timing = c(1, 2, NA, 4),
                                exposure = "X", outcome = "Y")
  mv <- build_multiverse(reg, edge_statuses = c("causal", "non-causal"))
  tm <- theory_models(mv, th$early)
  expect_true(length(tm) > 0)
  expect_true(all(mv$timing[tm, "M"] == 1L))
  expect_true(all(mv$timing[theory_models(mv, th$late), "M"] == 5L))
  expect_gt(length(theory_models(mv, th$early$edges)), length(tm))
})

test_that("unknown statuses are not held against a model", {
  reg <- .th_reg()
  mv <- build_multiverse(reg, edge_statuses = c("causal", "unknown", "non-causal"))
  open <- theory_models(mv, c("Z -> X", "Z -> Y"), silent = "open")
  zx <- which(paste(mv$edges$source, mv$edges$target) == "Z X")
  expect_true(all(mv$status[open, zx] %in% c(0L, 1L)))
  expect_true(any(mv$status[open, zx] == 0L))
  rest <- setdiff(mv$model_ids, open)
  expect_true(all(mv$status[rest, zx] == 2L |
                    mv$status[rest, which(paste(mv$edges$source, mv$edges$target) == "Z Y")] == 2L))
})

test_that("errors are clear", {
  reg <- .th_reg()
  mv <- build_multiverse(reg, edge_statuses = c("causal", "non-causal"))
  expect_error(theory_models(mv, "nope", registry = reg), "unknown theory 'nope'")
  # the multiverse keeps the registry of registry_from_theories()
  expect_identical(as.character(theory_models(mv, "common_cause")),
                   as.character(theory_models(mv, "common_cause", registry = reg)))
  expect_error(theory_models(mv, c("Z -> Q")), "unknown node")
  expect_error(theory_models(mv, "A -> B", silent = "x"), "silent")
  expect_error(theory_models(list(), "common_cause"), "theory_multiverse")
  sm <- build_multiverse(reg, edge_statuses = c("causal", "non-causal"), mode = "sampled",
                         n_sample = 4, seed = 1)
  expect_error(theory_models(sm, "common_cause", registry = reg), "sampled")
  sy <- build_multiverse(reg, edge_statuses = c("causal", "non-causal"), mode = "symbolic")
  expect_error(theory_models(sy, "common_cause", registry = reg), "symbolic")
  # asserting the reverse of the fixed focal edge leaves an empty region
  expect_error(theory_adjustment_sets(mv, c("X -> Y"), silent = "open",
                                      candidates = list("Z")), NA)
  den <- data.frame(source = "X", target = "Y", status = "non-causal")
  expect_length(theory_models(mv, den), 0L)
  expect_error(theory_adjustment_sets(mv, den), "No model")
})

test_that("theory_adjustment_sets matches a brute-force check", {
  reg <- .th_reg()
  mv <- build_multiverse(reg, edge_statuses = c("causal", "non-causal"))
  region <- theory_models(mv, c("Z -> X", "Z -> Y"), silent = "open")
  res <- theory_adjustment_sets(mv, c("Z -> X", "Z -> Y"), silent = "open")
  expect_s3_class(res, "theory_adjustment_sets")
  expect_equal(attr(res, "n_models"), 4L)
  cands <- list(character(0), "Z", "M", c("M", "Z"))
  brute <- vapply(cands, function(s) {
    all(vapply(region, function(id) {
      cv <- .coverage_valid(exclude_models(mv, setdiff(mv$model_ids, id)), list(s))
      isTRUE(cv$covers[1, 1])
    }, NA))
  }, NA)
  got <- vapply(cands, function(s) {
    any(vapply(res$set, identical, NA, y = sort(s, method = "radix")))
  }, NA)
  expect_identical(got, brute)
  expect_identical(res$minimal, vapply(res$set, function(s) {
    !any(vapply(res$set, function(o) length(o) < length(s) && all(o %in% s), NA))
  }, NA))
  expect_output(print(res), "valid in all")

  skip_if_not_installed("dagitty")
  dg <- vapply(cands, function(s) {
    all(vapply(region, function(id) {
      i <- match(id, mv$model_ids)
      e <- mv$edges[mv$status[i, ] == 1L, ]
      g <- dagitty::dagitty(paste0("dag {", paste(mv$nodes, collapse = " "), " ",
                                   paste(e$source, "->", e$target, collapse = " "), "}"))
      dagitty::isAdjustmentSet(g, s, "X", "Y")
    }, NA))
  }, NA)
  expect_identical(got, dg)

  # the one-DAG region of common_cause: {} is not valid (Z confounds), {Z} is minimal
  cc <- theory_adjustment_sets(mv, "common_cause", registry = reg)
  expect_equal(attr(cc, "n_models"), 1L)
  expect_false(any(lengths(cc$set) == 0L))
  expect_identical(cc$set[cc$minimal], list("Z"))
})

test_that("broken_windows regions", {
  bw <- broken_windows
  reg <- registry_from_theories(bw$theories, nodes = bw$nodes,
                                exposure = "Disorder", outcome = "Crime")
  mv <- build_multiverse(reg, edge_statuses = c("causal", "non-causal"))
  expect_equal(length(mv), 1280L)
  for (nm in names(bw$theories)) {
    ids <- theory_models(mv, bw$theories[[nm]])
    expect_gte(length(ids), 1L)
    expect_true(all(ids %in% mv$model_ids))
  }
  expect_equal(length(theory_models(mv, bw$theories$broken_windows)), 1L)
  # a theory's own CollEff time is respected; without it the region is no smaller
  th <- bw$theories$policing
  expect_true(all(mv$timing[theory_models(mv, th), "CollEff"] == 5L))
  expect_gte(length(theory_models(mv, th$edges)), length(theory_models(mv, th)))
  res <- theory_adjustment_sets(mv, bw$theories$broken_windows, max_candidates = 1e5)
  expect_gte(nrow(res), 1L)
  expect_true(any(res$minimal))
  expect_equal(attr(res, "n_models"), 1L)
})
