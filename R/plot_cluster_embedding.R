#' Plot the 2-D embedding of model clusters
#'
#' Scatter of the embedding returned by `detect_ghost_clusters()`, coloured by
#' cluster label (`ghost`, `mainstream`, `fragmented`, from `cluster_contrast`,
#' which has every cluster when a prior model was given). Clusters without a
#' label (no prior model) are `other`; models in no cluster are `noise`.
#'
#' @param clusters A `theory_clusters` object from `detect_ghost_clusters()`.
#' @param show_labels Logical; label cluster centroids.
#' @param highlight_prior Logical; mark the prior model.
#' @param prior_model_id Id of the prior model; defaults to the one stored in
#'   `clusters`.
#'
#' @return A `ggplot` object.
#'
#' @examples
#' cl <- structure(list(
#'   cluster_assignments = data.frame(model_id = paste0("M", 1:6), cluster_id = c(1, 1, 1, 2, 2, NA)),
#'   cluster_contrast = data.frame(cluster_id = c(1, 2), label = c("mainstream", "ghost")),
#'   embedding_2d = data.frame(model_id = paste0("M", 1:6), x = c(0, 0.1, 0.2, 3, 3.1, 1.5),
#'                             y = c(0, 0.2, 0.1, 3, 3.2, 1.5))),
#'   class = "theory_clusters")
#' plot_cluster_embedding(cl, show_labels = TRUE)
#'
#' @export
plot_cluster_embedding <- function(clusters, show_labels = FALSE, highlight_prior = FALSE,
                                   prior_model_id = NULL) {
  .check_clusters(clusters)
  emb <- as.data.table(as.data.frame(clusters$embedding_2d))
  asg <- as.data.table(as.data.frame(clusters$cluster_assignments))
  if (is.null(emb$model_id) || !nrow(emb)) {
    stop("clusters has no embedding_2d; run detect_ghost_clusters() first.", call. = FALSE)
  }
  df <- merge(emb[, .(model_id = as.character(model_id), x, y)],
              asg[, .(model_id = as.character(model_id), cluster_id)],
              by = "model_id", all.x = TRUE, sort = FALSE)
  gc <- clusters$cluster_contrast
  if (!is.data.frame(gc) || !nrow(gc)) gc <- clusters$ghost_clusters
  df[, type := fifelse(is.na(cluster_id), "noise", "other")]
  if (is.data.frame(gc) && nrow(gc) && "cluster_id" %in% names(gc)) {
    gl <- if ("label" %in% names(gc)) as.character(gc$label) else rep("ghost", nrow(gc))
    gl[is.na(gl)] <- "ghost"
    m <- match(df$cluster_id, gc$cluster_id)
    df[!is.na(m), type := gl[m[!is.na(m)]]]
  }
  cols <- c(ghost = "#d6604d", mainstream = "#4393c3", fragmented = "#f4a582",
            other = "#4393c3", noise = "grey75")
  extra <- setdiff(unique(df$type), names(cols))
  if (length(extra)) cols[extra] <- "grey50"
  p <- ggplot2::ggplot(df, ggplot2::aes(x = x, y = y, colour = type)) +
    ggplot2::geom_point(size = 2, na.rm = TRUE) +
    ggplot2::scale_colour_manual(values = cols, drop = TRUE) +
    ggplot2::coord_fixed() + ggplot2::theme_minimal() +
    ggplot2::labs(x = "Embedding 1", y = "Embedding 2", colour = "Cluster type")
  prior_id <- prior_model_id
  if (is.null(prior_id)) prior_id <- clusters$prior_model_id %||% clusters$diagnostics$prior_model_id
  if (isTRUE(highlight_prior) && !is.null(prior_id)) {
    pd <- df[model_id == prior_id]
    if (nrow(pd)) {
      p <- p + ggplot2::geom_point(data = pd, ggplot2::aes(x = x, y = y), shape = 18, size = 5,
                                   colour = "black", inherit.aes = FALSE)
    }
  }
  if (isTRUE(show_labels)) {
    cen <- df[!is.na(cluster_id), .(x = mean(x), y = mean(y)), by = cluster_id]
    if (nrow(cen)) {
      cen[, lab := ifelse(grepl("^[0-9.]+$", cluster_id), paste0("C", cluster_id), as.character(cluster_id))]
      p <- p + ggplot2::geom_text(data = cen, ggplot2::aes(x = x, y = y, label = lab),
                                  inherit.aes = FALSE, size = 3.5, fontface = "bold", vjust = -1.2)
    }
  }
  p
}

.check_clusters <- function(clusters) {
  if (!is.list(clusters) || is.null(clusters$cluster_assignments)) {
    stop("clusters must be a detect_ghost_clusters() result.", call. = FALSE)
  }
  invisible(clusters)
}
