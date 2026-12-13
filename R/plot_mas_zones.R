#' Plot MAS zones
#'
#' Bars of the share of models in each zone of [mas_zones()], with the
#' cumulative share as a line. Models in no chosen zone are added as grey bars
#' (`uncovered`: covered only by sets beyond `max_zones`; `none`: no common
#' minimal adjustment set). In sampled mode the shares carry standard-error bars.
#'
#' @param zones A `theory_zones` object from [mas_zones()].
#'
#' @return A `ggplot` object.
#'
#' @examples
#' plot_mas_zones(mas_zones(asta_table1))
#'
#' @export
plot_mas_zones <- function(zones) {
  if (!inherits(zones, "theory_zones")) stop("zones must be a result of mas_zones().", call. = FALSE)
  z <- zones$zones
  sampled <- "se" %in% names(z)
  has_u <- zones$uncovered$n > 0
  has_n <- zones$none$n > 0
  lab <- c(if (nrow(z)) paste0(z$zone, ": ", z$set), if (has_u) "uncovered", if (has_n) "none")
  if (!length(lab)) stop("there are no zones to plot.", call. = FALSE)
  d <- data.table(label = lab,
                  share = c(z$share, if (has_u) zones$uncovered$share, if (has_n) zones$none$share),
                  kind = c(rep("zone", nrow(z)), if (has_u) "uncovered", if (has_n) "none"),
                  cum = c(z$cum_share, rep(NA_real_, length(lab) - nrow(z))),
                  se = c(if (sampled) z$se else rep(NA_real_, nrow(z)),
                         if (has_u) zones$uncovered$se %||% NA_real_,
                         if (has_n) zones$none$se %||% NA_real_))
  d[, label := factor(label, levels = label)]
  d[, x := as.numeric(label)]
  p <- ggplot2::ggplot(d, ggplot2::aes(x = label, y = share, fill = kind)) +
    ggplot2::geom_col(width = 0.7) +
    ggplot2::scale_fill_manual(values = c(zone = "#4393c3", uncovered = "grey60", none = "grey85"),
                               guide = "none")
  if (sampled && any(!is.na(d$se))) {
    p <- p + ggplot2::geom_errorbar(ggplot2::aes(ymin = pmax(0, share - 1.96 * se),
                                                 ymax = pmin(1, share + 1.96 * se)), width = 0.25,
                                    na.rm = TRUE)
  }
  dc <- d[!is.na(cum)]
  if (nrow(dc)) {
    p <- p + ggplot2::geom_line(data = dc, ggplot2::aes(x = x, y = cum, group = 1), inherit.aes = FALSE,
                                colour = "#d6604d") +
      ggplot2::geom_point(data = dc, ggplot2::aes(x = x, y = cum), inherit.aes = FALSE, colour = "#d6604d")
  }
  p + ggplot2::scale_y_continuous(limits = c(0, 1), labels = function(v) paste0(round(100 * v), "%")) +
    ggplot2::theme_minimal() +
    ggplot2::theme(axis.text.x = ggplot2::element_text(angle = 30, hjust = 1)) +
    ggplot2::labs(x = NULL, y = "Share of models (bars), cumulative share (line)",
                  subtitle = paste0(zones$type, " adjustment sets, ", zones$mode, " mode"))
}
