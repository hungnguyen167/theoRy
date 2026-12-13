reg4 <- build_component_registry(c("X", "M", "Y", "Z"), timing = c(1, 2, 3, 1),
                                 exposure = "X", outcome = "Y")

test_that("analyze_theory chains the pipeline in exact mode", {
  res <- analyze_theory(reg4, edge_statuses = .three_statuses)
  expect_s3_class(res, "theory_analysis")
  expect_named(res, c("registry", "multiverse", "profiles", "compatibility", "crux", "disagreement", "zones",
                      "clusters", "summary", "plots", "settings"))
  expect_s3_class(res$multiverse, "theory_multiverse")
  expect_s3_class(res$profiles, "theory_profiles")
  expect_s3_class(res$compatibility, "theory_compatibility")
  expect_s3_class(res$crux, "theory_crux")
  expect_null(res$clusters)
  expect_null(res$plots)
  # the pieces equal the individual calls
  mv <- build_multiverse(reg4, edge_statuses = .three_statuses)
  expect_equal(as.data.frame(res$compatibility), as.data.frame(compatibility(mv)))
  expect_equal(as.data.frame(res$crux), as.data.frame(find_crux(mv)))
  expect_equal(as.data.frame(res$disagreement), as.data.frame(component_disagreement(mv)))
  expect_match(res$summary[1], "81 models \\(exact mode\\)")
  expect_true(any(grepl("^Compatibility:", res$summary)))
  expect_true(any(grepl("^Most common MAS:", res$summary)))
  expect_true(any(grepl("^Crux \\(global, similarity\\)", res$summary)))
  expect_output(print(res), "<theory_analysis>")
  expect_output(print(summary(res)), "Edge disagreement")
})

test_that("analyze_theory passes metric, crux mode and set size on", {
  res <- analyze_theory(reg4, metric = "mas", crux_mode = "global", set_size = 2)
  expect_true("delta_u_joint" %in% names(res$crux))
  expect_identical(res$settings$metric, "mas")
  expect_match(res$summary[length(res$summary) - 1L], "Crux \\(global, mas\\)")
})

test_that("analyze_theory in symbolic and sampled mode", {
  ex <- analyze_theory(reg4, edge_statuses = .three_statuses)
  sy <- analyze_theory(reg4, edge_statuses = .three_statuses, mode = "symbolic")
  expect_equal(as.data.frame(sy$compatibility)[, 1:5], as.data.frame(ex$compatibility)[, 1:5])
  expect_equal(sy$crux$delta_u, ex$crux$delta_u)
  expect_equal(as.data.frame(sy$profiles$most_common_mas), as.data.frame(ex$profiles$most_common_mas))
  sa <- analyze_theory(reg4, edge_statuses = .three_statuses, mode = "sampled", n_sample = 40, seed = 1)
  expect_null(sa$profiles)
  expect_true(all(sa$compatibility$se >= 0))
  expect_match(sa$summary[1], "Sample of 40 from 81 models")
  expect_identical(analyze_theory(reg4, edge_statuses = .three_statuses, mode = "sampled", n_sample = 40, seed = 1)$crux$delta_u,
                   sa$crux$delta_u)
})

test_that("analyze_theory accepts a multiverse and returns plots on request", {
  mv <- build_multiverse(reg4, edge_statuses = .three_statuses)
  res <- analyze_theory(mv, plot = TRUE)
  expect_identical(res$multiverse, mv)
  expect_true(all(c("crux_ranking", "component_status", "dyad_heatmap") %in% names(res$plots)))
  expect_true(all(vapply(res$plots, inherits, NA, "ggplot")))
})

test_that("analyze_theory looks for ghost clusters when asked", {
  skip_if_not_installed("uwot")
  skip_if_not_installed("dbscan")
  res <- analyze_theory(reg4, prior_model = "M0001", min_samples = 3, plot = TRUE)
  expect_s3_class(res$clusters, "theory_clusters")
  expect_true("cluster_embedding" %in% names(res$plots))
  expect_true(any(grepl("^Clusters:", res$summary)))
  expect_output(print(summary(res)), "theory_clusters")
  expect_message(analyze_theory(reg4, edge_statuses = .three_statuses, mode = "symbolic", prior_model = "M0001"), "symbolic")
})

test_that("analyze_theory checks its arguments", {
  expect_error(analyze_theory("a"), "registry")
  expect_error(analyze_theory(reg4, edge_statuses = .three_statuses, mode = "bogus"))
  expect_error(analyze_theory(reg4, metric = "bogus"))
  expect_error(analyze_theory(reg4, top_k = 0), "top_k")
  expect_error(analyze_theory(reg4, prior_model = 1), "prior_model")
  expect_error(analyze_theory(reg4, plot = NA), "plot")
  one <- exclude_models(build_multiverse(reg4, edge_statuses = .three_statuses), 2:81)
  expect_error(analyze_theory(one), "fewer than two")
})
