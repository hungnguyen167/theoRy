# Plot functions on the new engine objects. Fast: tiny multiverses.

skip_if_not_installed("ggplot2")
skip_if_not_installed("dagitty")

viz_mv <- function() {
  p <- .rmv_assemble(
    nodes = c("X1", "W", "Y"), time = c(X1 = 2L, W = 1L, Y = 3L),
    directed = data.frame(from = c("X1", "W", "W"), to = c("Y", "X1", "Y"),
                          fixed = c(TRUE, FALSE, FALSE)),
    bidirected = data.frame(from = "W", to = "Y"))
  new_multiverse(p$registry, p$records, "X1", "Y")
}

viz_clusters <- function(ids) {
  n <- length(ids)
  structure(list(
    cluster_assignments = data.frame(model_id = ids, cluster_id = c(rep(1L, n %/% 2), rep(2L, n - n %/% 2 - 1L), NA)),
    cluster_summaries = data.frame(cluster_id = 1:2, model_count = c(n %/% 2, n - n %/% 2 - 1L),
                                   internal_compatibility = c(0.9, 0.7), n_classes = 1:2,
                                   top_class_share = c(1, 0.5)),
    ghost_clusters = data.frame(cluster_id = 2L, model_count = 5L, internal_compatibility = 0.7,
                                prior_compatibility = 0.2, prior_distance = 0.8, label = "ghost",
                                representative_models = I(list(ids[1]))),
    embedding_2d = data.frame(model_id = ids, x = seq_len(n) %% 5, y = seq_len(n) %/% 5),
    cluster_by_class = data.frame(cluster_id = 1L, class_id = 1L, n = 3L),
    diagnostics = list(prior_model_id = ids[1])),
    class = "theory_clusters")
}

built <- function(p) ggplot2::ggplot_build(p)

test_that("plot_dag_models returns one ggplot per model", {
  mv <- viz_mv()
  pl <- suppressMessages(plot_dag_models(mv, max_models = 3))
  expect_length(pl, 3L)
  expect_named(pl, mv$model_ids[1:3])
  for (p in pl) { expect_s3_class(p, "ggplot"); expect_no_error(built(p)) }
  expect_match(pl[[1]]$labels$subtitle, "^MAS:")
  sel <- plot_dag_models(mv, model_ids = mv$model_ids[c(2, 5)], show_mas = FALSE)
  expect_named(sel, mv$model_ids[c(2, 5)])
  expect_null(sel[[1]]$labels$subtitle)
  prof <- profile_models(mv)
  expect_no_error(plot_dag_models(mv, model_ids = mv$model_ids[1], profiles = prof))
  expect_error(plot_dag_models(mv, model_ids = "nope"), "not found")
  expect_error(plot_dag_models(list()), "theory_multiverse")
})

test_that("plot_component_status_heatmap builds and caps size", {
  mv <- viz_mv()
  p <- plot_component_status_heatmap(mv)
  expect_s3_class(p, "ggplot")
  d <- built(p)$data[[1]]
  expect_equal(nrow(d), length(mv$model_ids) * nrow(mv$edges))
  p2 <- plot_component_status_heatmap(mv, "all", max_models = 5, max_components = 4)
  d2 <- built(p2)$data[[1]]
  expect_equal(nrow(d2), 5L * 4L)
  p3 <- plot_component_status_heatmap(mv, "node")
  expect_equal(nrow(built(p3)$data[[1]]), length(mv$model_ids) * 3L)
  # deterministic
  expect_equal(built(p2)$data[[1]]$fill, built(plot_component_status_heatmap(
    mv, "all", max_models = 5, max_components = 4))$data[[1]]$fill)
})

test_that("plot_crux_ranking handles single, joint and sampled results", {
  mv <- viz_mv()
  cr <- find_crux(mv)
  p <- plot_crux_ranking(cr)
  expect_s3_class(p, "ggplot"); expect_no_error(built(p))
  expect_equal(nrow(p$data), nrow(cr))
  expect_match(as.character(p$data$label[1]), "->")
  expect_equal(nrow(plot_crux_ranking(cr, top_n = 1)$data), 1L)
  expect_error(plot_crux_ranking(cr, top_n = 0), "top_n")
  expect_error(plot_crux_ranking(data.frame(a = 1)), "lacks")
  cj <- find_crux(mv, set_size = 2L)
  pj <- plot_crux_ranking(cj)
  expect_no_error(built(pj))
  # error bars when intervals are present
  cs <- as.data.frame(cr); cs$ci_low <- cs$delta_u - 0.01; cs$ci_high <- cs$delta_u + 0.01
  pe <- plot_crux_ranking(cs)
  expect_true(any(vapply(pe$layers, function(l) inherits(l$geom, "GeomErrorbar"), NA)))
  expect_no_error(built(pe))
})

test_that("cluster plots work on a theory_clusters object", {
  mv <- viz_mv()
  cl <- viz_clusters(mv$model_ids)
  p <- plot_cluster_embedding(cl, show_labels = TRUE, highlight_prior = TRUE)
  expect_s3_class(p, "ggplot"); expect_no_error(built(p))
  expect_equal(nrow(p$data), length(mv$model_ids))
  expect_setequal(unique(p$data$type), c("other", "ghost", "noise"))
  expect_gte(length(p$layers), 3L)
  expect_error(plot_cluster_embedding(list()), "detect_ghost_clusters")

  g <- plot_ghost_contrast(cl, internal_threshold = 0.6, prior_threshold = 0.4)
  expect_s3_class(g, "ggplot"); expect_no_error(built(g))
  expect_equal(nrow(g$data), 1L)
  cl0 <- cl; cl0$ghost_clusters <- cl0$ghost_clusters[0, ]
  expect_error(plot_ghost_contrast(cl0), "no ghost")
})

test_that("dyad heatmaps build for every metric", {
  mv <- viz_mv()
  N <- length(mv$model_ids)
  for (m in c("similarity", "mas", "identified")) {
    p <- plot_dyad_heatmap(mv, m)
    expect_no_error(built(p))
    expect_equal(nrow(p$data), N * N)
    expect_equal(sum(is.na(p$data$value)), N)
  }
  p <- plot_dyad_heatmap(mv, "mas", max_models = 10)
  expect_equal(nrow(p$data), 100L)
  # matrix agrees with the brute-force dyad table
  idx <- seq_len(N)
  M <- .dyad_matrix(mv, idx, "similarity")
  dt <- dyad_table(mv)
  v <- M[cbind(match(dt$ego, mv$model_ids), match(dt$alter, mv$model_ids))]
  expect_equal(v, dt$similarity)
  Mm <- .dyad_matrix(mv, idx, "mas")
  expect_equal(as.logical(Mm[cbind(match(dt$ego, mv$model_ids), match(dt$alter, mv$model_ids))]),
               dt$mas_compatible)
  Mi <- .dyad_matrix(mv, idx, "identified")
  expect_equal(as.logical(Mi[cbind(match(dt$ego, mv$model_ids), match(dt$alter, mv$model_ids))]),
               dt$identified_compatible)

  cl <- viz_clusters(mv$model_ids)
  pc <- plot_clustered_dyad_heatmap(mv, cl, "similarity")
  expect_no_error(built(pc))
  expect_equal(nrow(pc$data), (N - 0L)^2)
  pc2 <- plot_clustered_dyad_heatmap(mv, cl, "identified", max_models = 6)
  expect_equal(nrow(pc2$data), 36L)
  expect_error(plot_clustered_dyad_heatmap(mv, list()), "detect_ghost_clusters")
})

test_that("cluster plots colour every cluster by its label (real clusters)", {
  skip_if_not_installed("uwot")
  skip_if_not_installed("dbscan")
  skip_on_cran()
  cl <- suppressMessages(detect_ghost_clusters(sim3, prior_model = "M0001", eps = 0.35, min_samples = 4))
  expect_gt(nrow(cl$cluster_contrast), 0L)
  p <- plot_cluster_embedding(cl, show_labels = TRUE, highlight_prior = TRUE)
  expect_no_error(built(p))
  labs <- unique(cl$cluster_contrast$label)
  expect_true(all(labs %in% p$data$type))
  expect_true("mainstream" %in% p$data$type)
  expect_output(print(cl), "theory_clusters")
  pc <- plot_clustered_dyad_heatmap(sim3, cl, "similarity", max_models = 50)
  expect_no_error(built(pc))
})
