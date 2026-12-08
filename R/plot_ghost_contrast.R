#' Plot the ghost-cluster contrast
#'
#' Scatter of ghost clusters: prior compatibility (x) against internal
#' compatibility (y), sized by the number of models.
#'
#' @param clusters A `theory_clusters` object from `detect_ghost_clusters()`
#'   (uses `ghost_clusters`).
#' @param internal_threshold,prior_threshold Optional thresholds drawn as
#'   dashed lines.
#' @param label_clusters Logical; label points with the cluster id.
#'
#' @return A `ggplot` object.
#'
#' @examples
#' cl <- structure(list(
#'   cluster_assignments = data.frame(model_id = "M1", cluster_id = 1),
#'   ghost_clusters = data.frame(cluster_id = c(1, 2), model_count = c(10, 25),
#'     internal_compatibility = c(0.8, 0.7), prior_compatibility = c(0.2, 0.5),
#'     label = "ghost")),
#'   class = "theory_clusters")
#' plot_ghost_contrast(cl, internal_threshold = 0.6, prior_threshold = 0.4)
#'
#' @export
plot_ghost_contrast <- function(clusters, internal_threshold = NULL, prior_threshold = NULL,
                                label_clusters = TRUE) {
  .check_clusters(clusters)
  g <- clusters$ghost_clusters
  need <- c("cluster_id", "model_count", "internal_compatibility", "prior_compatibility")
  if (!is.data.frame(g) || nrow(g) == 0L) {
    stop("clusters has no ghost clusters to plot.", call. = FALSE)
  }
  miss <- setdiff(need, names(g))
  if (length(miss)) stop("ghost_clusters lacks column(s): ", paste(miss, collapse = ", "), call. = FALSE)
  d <- as.data.table(as.data.frame(g))
  d[, label := if ("label" %in% names(d)) as.character(label) else "ghost"]
  d[is.na(label), label := "ghost"]
  cols <- c(ghost = "#d6604d", mainstream = "#4393c3", fragmented = "#f4a582", noise = "grey75")
  extra <- setdiff(unique(d$label), names(cols))
  if (length(extra)) cols[extra] <- "grey50"
  p <- ggplot2::ggplot(d, ggplot2::aes(x = prior_compatibility, y = internal_compatibility,
                                       size = model_count, colour = label)) +
    ggplot2::geom_point(alpha = 0.85) +
    ggplot2::scale_colour_manual(values = cols, drop = TRUE) +
    ggplot2::scale_size_continuous(range = c(3, 12)) +
    ggplot2::theme_minimal() +
    ggplot2::labs(x = "Prior compatibility", y = "Internal compatibility",
                  size = "Model count", colour = "Cluster type")
  if (is.numeric(internal_threshold)) {
    p <- p + ggplot2::geom_hline(yintercept = internal_threshold, linetype = "dashed", colour = "grey50")
  }
  if (is.numeric(prior_threshold)) {
    p <- p + ggplot2::geom_vline(xintercept = prior_threshold, linetype = "dashed", colour = "grey50")
  }
  if (isTRUE(label_clusters)) {
    p <- p + ggplot2::geom_text(ggplot2::aes(label = cluster_id), size = 3, vjust = -1.2,
                                show.legend = FALSE)
  }
  p
}
