#' Heatmap of pairwise model compatibility, grouped by cluster
#'
#' Like [plot_dyad_heatmap()] but models are ordered by cluster (noise last)
#' and cluster boundaries are drawn; axis ticks show the cluster ids.
#' Models that have no cluster assignment are dropped.
#'
#' @param mv A `theory_multiverse` with model matrices. `clusters` must have
#'   been computed on this same exact multiverse (cluster assignments are
#'   matched by model id; clusters of a sampled multiverse, with ids
#'   `"S0001"`, ..., cannot be drawn).
#' @param clusters A `theory_clusters` object from `detect_ghost_clusters()`.
#' @param metric `"similarity"`, `"mas"` or `"identified"`.
#' @param max_models Maximum number of models drawn (even, deterministic
#'   subsample of the clustered models).
#' @param profiles Optional result of `profile_models(mv)`.
#'
#' @return A `ggplot` object.
#'
#' @examples
#' reg <- build_component_registry(c("X", "M", "Y"), timing = c(1, 2, 3),
#'                                 exposure = "X", outcome = "Y")
#' mv <- build_multiverse(reg)
#' cl <- list(cluster_assignments = data.frame(model_id = mv$model_ids,
#'   cluster_id = rep_len(c(1, 2), length(mv$model_ids))))
#' plot_clustered_dyad_heatmap(mv, cl)
#'
#' @export
plot_clustered_dyad_heatmap <- function(mv, clusters,
                                        metric = c("similarity", "mas", "identified"),
                                        max_models = 200, profiles = NULL) {
  metric <- match.arg(metric)
  .plot_check_mv(mv)
  .check_clusters(clusters)
  max_models <- .dyad_check(max_models)
  asg <- as.data.table(as.data.frame(clusters$cluster_assignments))
  asg <- asg[, .(model_id = as.character(model_id), cluster_id)]
  n_asg <- nrow(asg)
  asg <- asg[model_id %in% mv$model_ids]
  if (nrow(asg) < 2L) {
    if (n_asg >= 2L) {
      stop("Fewer than two clustered models are models of `mv`: the clusters must be computed on the ",
           "same exact multiverse (clusters of a sampled multiverse carry draw ids \"S...\" and cannot ",
           "be drawn here).", call. = FALSE)
    }
    stop("At least two clustered models are required.", call. = FALSE)
  }
  lv <- sort(unique(asg$cluster_id[!is.na(asg$cluster_id)]))
  asg[, ord := fifelse(is.na(cluster_id), Inf, as.numeric(match(cluster_id, lv)))]
  asg <- asg[order(ord, match(model_id, mv$model_ids))]
  n0 <- nrow(asg)
  asg <- asg[.plot_idx(n0, max_models)]
  idx <- match(asg$model_id, mv$model_ids)
  M <- .dyad_matrix(mv, idx, metric, profiles)
  n <- length(idx)
  d <- .dyad_prepare(.dyad_long(M, seq_len(n)), metric)
  grp <- ifelse(is.na(asg$cluster_id), "noise", ifelse(grepl("^[0-9.]+$", asg$cluster_id), paste0("C", asg$cluster_id), as.character(asg$cluster_id)))
  grp <- factor(grp, levels = unique(grp))
  rl <- rle(as.character(grp))
  ends <- cumsum(rl$lengths)
  centres <- ends - (rl$lengths - 1) / 2
  p <- ggplot2::ggplot(d, ggplot2::aes(x = x, y = y, fill = value)) + ggplot2::geom_raster()
  p <- .dyad_scale(p, metric, d)
  bnd <- ends[-length(ends)] + 0.5
  if (length(bnd)) {
    p <- p + ggplot2::geom_vline(xintercept = bnd, colour = "black", linewidth = 0.3) +
      ggplot2::geom_hline(yintercept = bnd, colour = "black", linewidth = 0.3)
  }
  p + ggplot2::scale_x_continuous(breaks = centres, labels = rl$values, expand = c(0, 0)) +
    ggplot2::scale_y_reverse(breaks = centres, labels = rl$values, expand = c(0, 0)) +
    ggplot2::coord_fixed() + ggplot2::theme_minimal() +
    ggplot2::theme(panel.grid = ggplot2::element_blank()) +
    ggplot2::labs(x = "Alter model (cluster)", y = "Ego model (cluster)", fill = metric,
                  subtitle = if (n < n0) paste("Showing", n, "of", n0, "models") else NULL)
}
