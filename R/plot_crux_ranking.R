#' Plot the crux ranking
#'
#' Bar chart of the crux (Delta U) from `find_crux()`. For single components
#' (`set_size = 1`) bars are labelled `source -> target` and filled by the best
#' resolution (`causal`, `non-causal`, `none`). For sets of two or more
#' components the joint Delta U of each set is drawn. Rows with equal Delta U
#' are tied: the subtitle says so, and their order within a tie is arbitrary. When the result has
#' `ci_low` / `ci_high` columns (sampled multiverse), error bars are added.
#'
#' @param crux A `find_crux()` result.
#' @param top_n Number of rows shown (largest Delta U first). `NULL` shows all
#'   rows up to 20 and says so.
#'
#' @return A `ggplot` object.
#'
#' @examples
#' reg <- build_component_registry(c("X", "M", "Y"), timing = c(1, 2, 3),
#'                                 exposure = "X", outcome = "Y")
#' mv <- build_multiverse(reg)
#' plot_crux_ranking(find_crux(mv))
#'
#' @export
plot_crux_ranking <- function(crux, top_n = NULL) {
  if (!is.data.frame(crux)) stop("crux must be a find_crux() result.", call. = FALSE)
  d <- as.data.table(as.data.frame(crux, stringsAsFactors = FALSE))
  joint <- "delta_u_joint" %in% names(d)
  need <- if (joint) c("components", "delta_u_joint") else c("component_id", "delta_u", "best_resolution")
  miss <- setdiff(need, names(d))
  if (length(miss)) stop("crux lacks column(s): ", paste(miss, collapse = ", "), call. = FALSE)
  n_total <- nrow(d)
  if (n_total == 0L) stop("crux has no rows to plot.", call. = FALSE)
  if (is.null(top_n)) {
    top_n <- min(n_total, 20L)
    if (n_total > 20L) message("crux has ", n_total, " rows; showing the top 20. Pass top_n to override.")
  } else if (!is.numeric(top_n) || length(top_n) != 1L || is.na(top_n) || top_n < 1) {
    stop("top_n must be a positive integer or NULL.", call. = FALSE)
  }
  if (joint) setnames(d, "delta_u_joint", "value") else setnames(d, "delta_u", "value")
  d <- d[order(-value)][seq_len(min(as.integer(top_n), .N))]
  if (joint) {
    d[, label := as.character(components)]
    d[, fill := "joint"]
  } else {
    dir <- if ("direction" %in% names(d)) d$direction else rep("->", nrow(d))
    dir[is.na(dir) | !nzchar(dir)] <- "->"
    has_t <- "target" %in% names(d) & !is.na(if ("target" %in% names(d)) d$target else NA)
    d[, label := if ("source" %in% names(d)) {
      ifelse(has_t, paste(source, dir, target), ifelse(is.na(source), component_id, source))
    } else component_id]
    br <- as.character(d$best_resolution); br[is.na(br)] <- "none"
    d[, fill := factor(br, levels = c("causal", "non-causal", "none"))]
  }
  n_tied <- if ("tied" %in% names(d)) sum(d$tied %in% TRUE) else 0L
  d[, label := factor(make.unique(label), levels = rev(make.unique(label)))]
  subt <- c(if (nrow(d) < n_total) paste("Showing top", nrow(d), "of", n_total),
           if (n_tied > 0L) "Rows with equal Delta U are tied; their order is arbitrary")
  subt <- if (length(subt)) paste(subt, collapse = ". ") else NULL
  p <- ggplot2::ggplot(d, ggplot2::aes(x = label, y = value, fill = fill)) +
    ggplot2::geom_col()
  if (all(c("ci_low", "ci_high") %in% names(d))) {
    p <- p + ggplot2::geom_errorbar(ggplot2::aes(ymin = ci_low, ymax = ci_high), width = 0.3)
  }
  p <- p + ggplot2::coord_flip() +
    ggplot2::scale_fill_manual(values = c(causal = "#4393c3", `non-causal` = "#d6604d",
                                          none = "grey70", joint = "#9970ab"), drop = FALSE,
                               guide = if (joint) "none" else "legend") +
    ggplot2::theme_minimal() +
    ggplot2::labs(x = NULL, y = if (joint) "Joint Delta U" else "Delta U (compatibility gain)",
                  fill = "Resolution",
                  subtitle = subt)
  p
}
