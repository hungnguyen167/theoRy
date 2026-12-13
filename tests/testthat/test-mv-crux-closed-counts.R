# Global / marginal similarity crux on product collections: the closed form (mean and
# improved / worsened counts, no pair loop) equals the exact pair method.

.cc_registry_mv <- function(seed, max_models) {
  r <- random_registry(seed, max_models = max_models)
  build_multiverse(r$registry, r$edge_statuses, r$bidirected_statuses)
}

.cc_equal <- function(mv, mode, set_size, label) {
  a <- suppressWarnings(.find_crux(mv, mode, "similarity", set_size = set_size, sim_method = "closed"))
  b <- suppressWarnings(.find_crux(mv, mode, "similarity", set_size = set_size, sim_method = "exact"))
  expect_equal(nrow(a), nrow(b), info = label)
  ua <- attr(a, "unrounded"); ub <- attr(b, "unrounded")
  num <- setdiff(names(ua), c("component_id", "components"))
  for (cn in num) expect_equal(ua[[cn]], ub[[cn]], tolerance = 1e-9, info = paste(label, cn))
  if (set_size == 1L) {
    for (cn in c("dyads_improved", "dyads_worsened", "dyads_improved_causal", "dyads_improved_non_causal",
                 "dyads_worsened_causal", "dyads_worsened_non_causal", "post_model_count_causal",
                 "post_model_count_non_causal", "models_pruned_causal", "models_pruned_non_causal"))
      expect_equal(a[[cn]], b[[cn]], info = paste(label, cn))
    expect_false(anyNA(a$dyads_improved_causal))
  }
  expect_equal(a$delta_u %||% a$delta_u_joint, b$delta_u %||% b$delta_u_joint, info = label)
  invisible(nrow(a))
}

test_that("closed-form similarity crux equals the exact method (small random registries)", {
  for (sd in 1:6) {
    mv <- .cc_registry_mv(sd, 120)
    if (.mv_n(mv) < 3L) next
    .cc_equal(mv, "global", 1L, paste("global seed", sd))
    .cc_equal(mv, "marginal", 1L, paste("marginal seed", sd))
  }
})

test_that("closed-form similarity crux equals the exact method (many registries, joint)", {
  skip_on_cran()
  n <- 0L
  for (sd in seq_len(if (identical(Sys.getenv("THEORY_LONG_TESTS"), "true")) 150L else 40L)) {
    mv <- .cc_registry_mv(1000L + sd, 300)
    if (.mv_n(mv) < 3L) next
    n <- n + 1L
    .cc_equal(mv, "global", 1L, paste("global seed", sd))
    .cc_equal(mv, "marginal", 1L, paste("marginal seed", sd))
    if (sd <= 15L) {
      .cc_equal(mv, "global", 2L, paste("global joint seed", sd))
      .cc_equal(mv, "marginal", 2L, paste("marginal joint seed", sd))
    }
  }
  expect_gt(n, 25L)
})

test_that("closed-form counts are used for complete DAGs and match exact", {
  reg <- build_component_registry(nodes = paste0("V", 1:4), timing = 1:4, exposure = "V2", outcome = "V4")
  mv <- build_multiverse(reg)
  .cc_equal(mv, "global", 1L, "complete DAG global")
  .cc_equal(mv, "marginal", 1L, "complete DAG marginal")
})
