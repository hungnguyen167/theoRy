# Pairwise compatibility matrix of the models `idx` (diagonal NA). Uses
# similarity_matrix() on the sub-collection and the profile classes for
# "mas" / "identified"; no dagitty calls beyond profile_models().
.dyad_matrix <- function(mv, idx, metric, profiles = NULL) {
  ids <- mv$model_ids[idx]
  if (metric == "similarity") {
    sub <- list(model_ids = ids, nodes = mv$nodes, present = mv$present[idx, , drop = FALSE],
                timing = mv$timing[idx, , drop = FALSE], status = mv$status[idx, , drop = FALSE])
    M <- similarity_matrix(sub)
  } else {
    if (is.null(profiles)) profiles <- profile_models(mv)
    if (!is.null(profiles$classes) && !is.null(profiles$class_of)) {
      cls <- profiles$class_of[idx]
      mk <- profiles$classes$mas_key[cls]; idf <- profiles$classes$identified[cls]
      zk <- profiles$classes$z_key[cls]
    } else {
      if (is.null(profiles$models)) {
        stop("the profiles carry neither the per-model table nor the class assignment; ",
             "recompute them with profile_models().", call. = FALSE)
      }
      j <- match(ids, profiles$models$model_id)
      mk <- profiles$models$mas_key[j]; idf <- profiles$models$identified[j]
      zk <- profiles$models$z_key[j]
    }
    if (metric == "mas") {
      sets <- lapply(mk, .split_mas_key)
      u <- unique(unlist(sets))
      B <- matrix(0, length(ids), length(u))
      for (i in seq_along(sets)) B[i, match(sets[[i]], u)] <- 1
      M <- (tcrossprod(B) > 0) * 1
    } else {
      M <- outer(idf, idf, "&") * outer(zk, zk, "==")
    }
    dimnames(M) <- list(ids, ids)
  }
  diag(M) <- NA_real_
  M
}

.dyad_long <- function(M, pos, levels_id) {
  n <- nrow(M)
  data.table(x = rep(pos, each = n), y = rep(pos, times = n), value = as.vector(M))
}

.dyad_scale <- function(p, metric, d) {
  if (metric == "similarity") {
    p + ggplot2::scale_fill_gradient(low = "#d6604d", high = "#4393c3", na.value = "grey90",
                                     limits = c(0, 1))
  } else {
    p + ggplot2::scale_fill_manual(values = c(`TRUE` = "#4393c3", `FALSE` = "#d6604d"),
                                   na.value = "grey90", drop = FALSE)
  }
}

.dyad_prepare <- function(d, metric) {
  if (metric != "similarity") d[, value := factor(as.logical(value), levels = c(TRUE, FALSE))]
  d
}

.dyad_check <- function(max_models) {
  if (!is.numeric(max_models) || length(max_models) != 1L || is.na(max_models) || max_models < 2) {
    stop("max_models must be a number >= 2.", call. = FALSE)
  }
  as.integer(max_models)
}

#' Heatmap of pairwise model compatibility
#'
#' Ego-by-alter heatmap of a compatibility metric. Multiverses with more than
#' `max_models` models are subsampled evenly (deterministic). `"similarity"` is
#' the structural similarity, `"mas"` whether two models share a minimal
#' adjustment set, `"identified"` whether both are identified with the same
#' adjustment variables. The diagonal is grey.
#'
#' @param mv A `theory_multiverse` with model matrices.
#' @param metric `"similarity"`, `"mas"` or `"identified"`.
#' @param max_models Maximum number of models drawn.
#' @param profiles Optional result of `profile_models(mv)` (for `"mas"` and
#'   `"identified"`).
#'
#' @return A `ggplot` object.
#'
#' @examples
#' reg <- build_component_registry(c("X", "M", "Y"), timing = c(1, 2, 3),
#'                                 exposure = "X", outcome = "Y")
#' mv <- build_multiverse(reg)
#' plot_dyad_heatmap(mv, "similarity")
#'
#' @export
plot_dyad_heatmap <- function(mv, metric = c("similarity", "mas", "identified"),
                              max_models = 200, profiles = NULL) {
  metric <- match.arg(metric)
  .plot_check_mv(mv)
  max_models <- .dyad_check(max_models)
  N <- length(mv$model_ids)
  if (N < 2L) stop("At least two models are required.", call. = FALSE)
  idx <- .plot_idx(N, max_models)
  M <- .dyad_matrix(mv, idx, metric, profiles)
  d <- .dyad_prepare(.dyad_long(M, seq_along(idx)), metric)
  p <- ggplot2::ggplot(d, ggplot2::aes(x = x, y = y, fill = value)) +
    ggplot2::geom_raster()
  p <- .dyad_scale(p, metric, d) +
    ggplot2::scale_y_reverse(expand = c(0, 0)) + ggplot2::scale_x_continuous(expand = c(0, 0)) +
    ggplot2::coord_fixed() + ggplot2::theme_minimal() +
    ggplot2::theme(axis.text = ggplot2::element_blank(), axis.ticks = ggplot2::element_blank(),
                   panel.grid = ggplot2::element_blank()) +
    ggplot2::labs(x = "Alter model", y = "Ego model", fill = metric,
                  subtitle = if (length(idx) < N) paste("Showing", length(idx), "of", N, "models") else NULL)
  p
}
