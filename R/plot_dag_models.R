#' Plot the DAGs of selected models of a multiverse
#'
#' Draws one DAG per model: causal edges are solid arrows, unknown-status
#' edges are dashed grey arrows, and present bidirected edges (`<->`) are
#' curved dotted two-headed arrows. Non-causal edges and absent nodes are not
#' drawn. Nodes are laid out left to right by their timing in the model.
#' Drawing uses `ggplot2` only.
#'
#' @param mv A `theory_multiverse` with model matrices (product multiverses
#'   above the materialisation limit and sampled multiverses are not supported).
#'   A registry plus long records can be turned into one with the internal
#'   constructor `new_multiverse()`.
#' @param model_ids Character vector of model ids to draw. `NULL` draws the
#'   first `max_models` models.
#' @param max_models Maximum number of models drawn when `model_ids` is `NULL`.
#' @param show_mas Logical; annotate each plot with the minimal adjustment
#'   set(s) of the exposure-outcome effect (from `profile_models()`).
#' @param profiles Optional result of `profile_models(mv)` (avoids
#'   recomputation).
#'
#' @return A named list of `ggplot` objects (names are model ids).
#'
#' @examples
#' reg <- build_component_registry(c("X", "M", "Y"), timing = c(1, 2, 3),
#'                                 exposure = "X", outcome = "Y")
#' mv <- build_multiverse(reg)
#' plots <- plot_dag_models(mv, max_models = 2)
#' plots[[1]]
#'
#' @export
plot_dag_models <- function(mv, model_ids = NULL, max_models = 12,
                            show_mas = TRUE, profiles = NULL) {
  .plot_check_mv(mv)
  all_ids <- mv$model_ids
  if (is.null(model_ids)) {
    if (!is.numeric(max_models) || length(max_models) != 1L || is.na(max_models) || max_models < 1) {
      stop("max_models must be a positive number.", call. = FALSE)
    }
    model_ids <- all_ids[seq_len(min(length(all_ids), as.integer(max_models)))]
    if (length(all_ids) > length(model_ids)) {
      message("Plotting the first ", length(model_ids), " of ", length(all_ids),
              " models. Pass model_ids to select others.")
    }
  } else {
    model_ids <- as.character(model_ids)
    bad <- setdiff(model_ids, all_ids)
    if (length(bad)) {
      stop("Model(s) not found: ", paste(bad, collapse = ", "), call. = FALSE)
    }
  }
  mas_label <- NULL
  if (isTRUE(show_mas)) {
    if (is.null(profiles)) profiles <- profile_models(mv)
    idx <- match(model_ids, all_ids)
    keys <- if (!is.null(profiles$classes) && !is.null(profiles$class_of)) {
      profiles$classes$mas_key[profiles$class_of[idx]]
    } else {
      profiles$models$mas_key[match(model_ids, profiles$models$model_id)]
    }
    mas_label <- vapply(keys, .mas_label, "", USE.NAMES = FALSE)
  }
  out <- lapply(seq_along(model_ids), function(i) {
    .dag_single(mv, match(model_ids[i], all_ids), model_ids[i],
                if (!is.null(mas_label)) mas_label[i] else NULL)
  })
  names(out) <- model_ids
  out
}

.plot_check_mv <- function(mv) {
  if (!inherits(mv, "theory_multiverse")) {
    stop("mv must be a theory_multiverse.", call. = FALSE)
  }
  if (is.null(mv$present) || is.null(mv$status)) {
    stop("This plot needs the model matrices; the multiverse is not materialised.", call. = FALSE)
  }
  invisible(mv)
}

.mas_label <- function(key) {
  sets <- .split_mas_key(key)
  if (!length(sets)) return("MAS: none")
  paste0("MAS: ", paste(sets, collapse = " | "))
}

.dag_coords <- function(nodes, timing, exposure, outcome) {
  tm <- stats::setNames(as.integer(timing), nodes)
  .compute_node_coords(nodes, tm, exposure, outcome)
}

.compute_node_coords <- function(node_names, node_timing, exposure = NULL, outcome = NULL) {
  timings <- node_timing[node_names]
  unique_timings <- sort(unique(timings), decreasing = TRUE)
  n_t <- length(unique_timings)
  x_positions <- if (n_t == 1L) 0 else seq(1, -1, length.out = n_t)
  x_map <- stats::setNames(x_positions, as.character(unique_timings))
  x <- x_map[as.character(timings)]
  names(x) <- node_names
  y <- stats::setNames(numeric(length(node_names)), node_names)
  offset_seq <- c(0.75, -0.75, 1.25, -1.25, 1.75, -1.75, 2.25, -2.25)
  offsets <- c(1, -1, 2, -2, 3, -3, 4, -4, 5, -5)
  offset_idx <- 1L
  for (t in sort(unique(timings))) {
    at_t <- node_names[timings == t]
    special <- intersect(at_t, c(exposure, outcome))
    others <- setdiff(at_t, c(exposure, outcome))
    y[special] <- 0
    n <- length(others)
    if (n > 0L) {
      if (length(special) > 0L) {
        y[others] <- rep_len(c(offsets, seq(6, by = 1, length.out = 20)), n)
      } else {
        base_y <- offset_seq[(offset_idx - 1L) %% length(offset_seq) + 1L]
        offset_idx <- offset_idx + 1L
        y[others] <- if (n == 1L) base_y else base_y + seq(-(n - 1) / 2, (n - 1) / 2, length.out = n)
      }
    }
  }
  list(x = x, y = y)
}

# shorten a segment at both ends so arrows stay visible next to node discs
.shrink <- function(d, r = 0.14) {
  dx <- d$xend - d$x; dy <- d$yend - d$y
  len <- sqrt(dx^2 + dy^2)
  f <- ifelse(len > 2 * r, r / len, 0)
  d$x <- d$x + dx * f; d$y <- d$y + dy * f
  d$xend <- d$xend - dx * f; d$yend <- d$yend - dy * f
  d
}

.dag_single <- function(mv, i, model_id, mas_text = NULL) {
  nodes <- mv$nodes[mv$present[i, ]]
  coords <- .dag_coords(nodes, mv$timing[i, nodes], mv$exposure, mv$outcome)
  ed <- mv$edges
  st <- mv$status[i, ]
  seg <- function(sel) {
    data.frame(x = unname(coords$x[ed$source[sel]]), y = unname(coords$y[ed$source[sel]]),
               xend = unname(coords$x[ed$target[sel]]), yend = unname(coords$y[ed$target[sel]]))
  }
  ok <- !is.na(st)
  directed <- ed$direction == "->"
  causal <- seg(which(ok & st == 1L & directed))
  unknown <- seg(which(ok & st == 0L & directed))
  bidir <- seg(which(ok & st == 1L & !directed))
  nd <- data.frame(x = unname(coords$x), y = unname(coords$y), label = nodes,
                   role = ifelse(nodes == mv$exposure, "exposure",
                                 ifelse(nodes == mv$outcome, "outcome", "other")))
  ar <- function(ends = "last") grid::arrow(length = grid::unit(0.08, "inches"), type = "closed", ends = ends)
  p <- ggplot2::ggplot(nd, ggplot2::aes(x = x, y = y))
  if (nrow(causal)) {
    p <- p + ggplot2::geom_segment(data = .shrink(causal),
      ggplot2::aes(x = x, y = y, xend = xend, yend = yend), arrow = ar(), inherit.aes = FALSE)
  }
  if (nrow(unknown)) {
    p <- p + ggplot2::geom_segment(data = .shrink(unknown),
      ggplot2::aes(x = x, y = y, xend = xend, yend = yend), arrow = ar(),
      colour = "grey60", linetype = "dashed", inherit.aes = FALSE)
  }
  if (nrow(bidir)) {
    p <- p + ggplot2::geom_curve(data = .shrink(bidir),
      ggplot2::aes(x = x, y = y, xend = xend, yend = yend), arrow = ar("both"),
      curvature = -0.3, linetype = "dotted", inherit.aes = FALSE)
  }
  p <- p +
    ggplot2::geom_point(ggplot2::aes(fill = role), shape = 21, size = 9, colour = "grey30") +
    ggplot2::geom_text(ggplot2::aes(label = label), size = 3.6) +
    ggplot2::scale_fill_manual(values = c(exposure = "#92c5de", outcome = "#f4a582", other = "white"),
                               guide = "none") +
    ggplot2::scale_x_continuous(expand = ggplot2::expansion(mult = 0.25)) +
    ggplot2::scale_y_continuous(expand = ggplot2::expansion(mult = 0.25)) +
    ggplot2::theme_void() +
    ggplot2::labs(title = paste("Model", model_id), subtitle = mas_text)
  p
}
