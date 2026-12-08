# deterministic, evenly spaced subsample of 1..n down to at most `max`
.plot_idx <- function(n, max) {
  if (n <= max) return(seq_len(n))
  unique(as.integer(round(seq(1, n, length.out = max))))
}

#' Heatmap of component status across models
#'
#' Models (rows) by components (columns), filled by status: causal /
#' non-causal / unknown for edges, present / absent for nodes, and `n/a` for
#' edges that do not apply in a model (an endpoint is absent). Models above
#' `max_models` are subsampled evenly (deterministic); components above
#' `max_components` keep those whose status varies most across models.
#'
#' @param mv A `theory_multiverse` with model matrices.
#' @param component_type `"edge"` (default), `"node"` or `"all"`.
#' @param max_models Maximum number of models drawn.
#' @param max_components Maximum number of components drawn.
#'
#' @return A `ggplot` object.
#'
#' @examples
#' reg <- build_component_registry(c("X", "M", "Y"), timing = c(1, 2, 3),
#'                                 exposure = "X", outcome = "Y")
#' mv <- build_multiverse(reg)
#' plot_component_status_heatmap(mv)
#'
#' @export
plot_component_status_heatmap <- function(mv, component_type = c("edge", "all", "node"),
                                          max_models = 100, max_components = 80) {
  component_type <- match.arg(component_type)
  .plot_check_mv(mv)
  for (a in list(max_models, max_components)) {
    if (!is.numeric(a) || length(a) != 1L || is.na(a) || a < 1) {
      stop("max_models and max_components must be positive numbers.", call. = FALSE)
    }
  }
  N <- length(mv$model_ids)
  rows <- .plot_idx(N, as.integer(max_models))
  lab <- c(`0` = "unknown", `1` = "causal", `2` = "non-causal")
  cols <- list()
  if (component_type != "edge") {
    for (j in seq_along(mv$nodes)) {
      cols[[length(cols) + 1L]] <- list(
        label = mv$nodes[j],
        status = ifelse(mv$present[rows, j], "present", "absent"))
    }
  }
  if (component_type != "node") {
    ed <- mv$edges
    for (k in seq_len(nrow(ed))) {
      s <- mv$status[rows, k]
      v <- ifelse(is.na(s), "n/a", lab[as.character(s)])
      if (ed$direction[k] == "<->") v[v == "causal"] <- "present"
      if (ed$direction[k] == "<->") v[v == "non-causal"] <- "absent"
      cols[[length(cols) + 1L]] <- list(
        label = paste(ed$source[k], ed$direction[k], ed$target[k]), status = unname(v))
    }
  }
  if (!length(cols)) stop("No components to plot.", call. = FALSE)
  nvar <- vapply(cols, function(cl) length(unique(cl$status)), 1L)
  keep <- sort(order(-nvar, seq_along(nvar))[seq_len(min(length(cols), as.integer(max_components)))])
  cols <- cols[keep]
  labs <- make.unique(vapply(cols, `[[`, "", "label"))
  d <- data.table(
    model_id = rep(mv$model_ids[rows], times = length(cols)),
    component = rep(labs, each = length(rows)),
    status = unlist(lapply(cols, `[[`, "status"), use.names = FALSE))
  lv <- c("causal", "present", "unknown", "non-causal", "absent", "n/a")
  d[, status := factor(status, levels = lv)]
  d[, model_id := factor(model_id, levels = rev(mv$model_ids[rows]))]
  d[, component := factor(component, levels = labs)]
  ggplot2::ggplot(d, ggplot2::aes(x = component, y = model_id, fill = status)) +
    ggplot2::geom_tile(colour = "white", linewidth = 0.2) +
    ggplot2::scale_fill_manual(
      values = c(causal = "#4393c3", present = "#92c5de", unknown = "#fee090",
                 `non-causal` = "#d6604d", absent = "#f4a582", `n/a` = "grey90"),
      drop = TRUE) +
    ggplot2::theme_minimal() +
    ggplot2::theme(axis.text.x = ggplot2::element_text(angle = 90, vjust = 0.5, hjust = 1),
                   axis.text.y = if (length(rows) > 40L) ggplot2::element_blank() else ggplot2::element_text(),
                   panel.grid = ggplot2::element_blank()) +
    ggplot2::labs(x = "Component", y = "Model", fill = "Status")
}
