#' Analyse a theory in one call
#'
#' Runs the whole metatheoretical multiverse analysis for a registry: builds the
#' multiverse ([build_multiverse()]), profiles the models
#' ([profile_models()]), measures compatibility ([compatibility()]), finds the
#' crux ([find_crux()]), tabulates per-edge disagreement
#' ([component_disagreement()]) and, if a prior model is given and the `uwot`
#' and `dbscan` packages are installed, looks for ghost clusters
#' ([detect_ghost_clusters()]).
#'
#' @param registry A registry from [build_component_registry()], or an
#'   existing `theory_multiverse` (then `mode`, `n_sample`, `seed`,
#'   `edge_statuses`, `bidirected_statuses` and `max_models` are ignored).
#' @param mode `"exact"` (default), `"sampled"` or `"symbolic"`; see
#'   [build_multiverse()]. In sampled mode no profiles are computed and
#'   compatibility and crux are estimates with standard errors.
#' @param prior_model Optional model id for the ghost-cluster contrast
#'   (`"M0001"`, ...; `"S0001"`, ... in sampled mode). It is validated before
#'   the analysis starts, and it is always part of the clustered models, even
#'   when the multiverse has more than 20000 models and is subsampled for
#'   clustering (see `max_models` of [detect_ghost_clusters()]). `NULL` skips
#'   clustering.
#' @param metric,crux_mode,set_size Passed to [find_crux()]. `crux_mode` is
#'   `"global"` by default; `"marginal"` needs a multiverse with `"unknown"`
#'   edge statuses and is an error otherwise.
#' @param top_k Number of crux rows shown by `print()` and `summary()`.
#' @param edge_statuses,bidirected_statuses,max_models Passed to
#'   [build_multiverse()].
#' @param n_sample,seed Sampled mode: number of draws and seed.
#' @param eps,min_samples Clustering parameters, see [detect_ghost_clusters()].
#' @param plot If `TRUE`, also return a list of standard plots (crux ranking,
#'   component status heatmap, dyad heatmap and, with clusters, the cluster
#'   embedding); heatmaps need a materialised multiverse.
#'
#' @return An object of class `"theory_analysis"`, a list with
#'   \describe{
#'   \item{`multiverse`}{The `theory_multiverse`.}
#'   \item{`profiles`}{A `theory_profiles` object, or `NULL` (sampled).}
#'   \item{`compatibility`}{A `theory_compatibility` table.}
#'   \item{`crux`}{A `theory_crux` table.}
#'   \item{`disagreement`}{The [component_disagreement()] table.}
#'   \item{`zones`}{A `theory_zones` object ([mas_zones()], minimal sets), or
#'   `NULL` if it could not be computed.}
#'   \item{`clusters`}{A `theory_clusters` object, or `NULL`.}
#'   \item{`summary`}{A character vector of key findings.}
#'   \item{`plots`}{A named list of `ggplot` objects, or `NULL`.}
#'   \item{`settings`}{The arguments used.}
#'   }
#'
#' @examples
#' reg <- build_component_registry(c("X", "M", "Y", "Z"), timing = c(1, 2, 3, 1),
#'                                 exposure = "X", outcome = "Y")
#' res <- analyze_theory(reg)
#' res
#' res$crux
#'
#' @export
analyze_theory <- function(registry,
                           mode = c("exact", "sampled", "symbolic"),
                           prior_model = NULL,
                           metric = c("similarity", "mas", "identified"),
                           crux_mode = c("global", "marginal"),
                           set_size = 1L,
                           top_k = 10L,
                           edge_statuses = c("causal", "non-causal"),
                           bidirected_statuses = c("present", "absent"),
                           max_models = NULL,
                           n_sample = 1000L,
                           seed = NULL,
                           eps = 0.5,
                           min_samples = 5L,
                           plot = FALSE) {
  mode <- match.arg(mode)
  metric <- match.arg(metric)
  crux_mode <- match.arg(crux_mode)
  .check_flag(plot, "plot")
  if (!is.numeric(top_k) || length(top_k) != 1L || is.na(top_k) || top_k < 1) {
    stop("top_k must be a positive integer.", call. = FALSE)
  }
  if (!is.null(prior_model) && (!is.character(prior_model) || length(prior_model) != 1L || is.na(prior_model))) {
    stop("prior_model must be a single model id or NULL.", call. = FALSE)
  }
  if (inherits(registry, "theory_multiverse")) {
    mv <- registry
    reg <- mv$components
    mode <- if (is.null(mv[["mode"]])) "exact" else mv[["mode"]]
  } else {
    if (!is.data.frame(registry)) {
      stop("registry must be a registry from build_component_registry() or a theory_multiverse.", call. = FALSE)
    }
    reg <- registry
    mv <- build_multiverse(registry, edge_statuses = edge_statuses,
                           bidirected_statuses = bidirected_statuses, max_models = max_models,
                           mode = mode, n_sample = n_sample, seed = seed)
  }
  if (!identical(mode, "symbolic")) .gc_check_prior(mv, prior_model)
  N <- if (identical(mode, "symbolic")) mv$n_models else .mv_n(mv)
  if (N < 2) stop("the multiverse has fewer than two models; there is nothing to compare.", call. = FALSE)

  profiles <- if (mode == "sampled") NULL else profile_models(mv)
  compat <- compatibility(mv, profiles = profiles)
  crux <- find_crux(mv, mode = crux_mode, metric = metric, set_size = set_size, profiles = profiles)
  dis <- component_disagreement(mv)
  zones <- tryCatch(mas_zones(mv, type = "minimal", profiles = profiles), error = function(e) {
    warning("MAS zones skipped: ", conditionMessage(e), call. = FALSE)
    NULL
  })

  clusters <- NULL
  if (!is.null(prior_model)) {
    if (mode == "symbolic") {
      message("Ghost clusters need individual models; skipped in symbolic mode.")
    } else if (!requireNamespace("uwot", quietly = TRUE) || !requireNamespace("dbscan", quietly = TRUE)) {
      message("Ghost clusters need the 'uwot' and 'dbscan' packages; skipped.")
    } else {
      clusters <- detect_ghost_clusters(mv, prior_model = prior_model, eps = eps, min_samples = min_samples)
    }
  }

  out <- list(registry = reg, multiverse = mv, profiles = profiles, compatibility = compat,
              crux = crux, disagreement = dis, zones = zones, clusters = clusters, summary = character(),
              plots = NULL,
              settings = list(mode = mode, metric = metric, crux_mode = crux_mode, set_size = set_size,
                              top_k = as.integer(top_k), prior_model = prior_model))
  out$summary <- .analysis_summary(out)
  if (plot) out$plots <- .analysis_plots(out)
  class(out) <- c("theory_analysis", "list")
  out
}

.fmt_pct <- function(x) paste0(format(round(100 * x, 1), nsmall = 1), "%")

.analysis_summary <- function(a) {
  mv <- a$multiverse
  mode <- a$settings$mode
  N <- format(if (mode == "symbolic") mv$n_models_exact else length(mv), big.mark = ",", scientific = FALSE)
  s <- if (mode == "sampled") {
    sprintf("Sample of %s from %s models (sampled mode), %d nodes, %d edges.",
            format(mv$sample$n, big.mark = ","), N, length(mv$nodes), nrow(mv$edges))
  } else {
    sprintf("%s models (%s mode), %d nodes, %d edges.", N, mode, length(mv$nodes), nrow(mv$edges))
  }
  cp <- a$compatibility
  rate <- function(m) cp$rate[cp$metric == m]
  s <- c(s, sprintf("Compatibility: similarity %.3f; MAS %s; identified %s%s.", rate("similarity"),
                    .fmt_pct(rate("mas")), .fmt_pct(rate("identified")),
                    if (mode == "sampled") " (sample estimates)" else ""))
  mc <- a$profiles$most_common_mas
  if (!is.null(a$profiles)) {
    s <- c(s, if (nrow(mc)) {
      sprintf("Most common MAS: %s (%s of models).", paste(mc$mas, collapse = "; "), .fmt_pct(mc$share[1]))
    } else "Most common MAS: none (no model has a common minimal adjustment set).")
  }
  zn <- a$zones
  if (!is.null(zn) && nrow(zn$zones)) {
    k <- nrow(zn$zones)
    s <- c(s, sprintf("MAS zones: %d zone%s cover %s of models; largest %s (%s)%s.", k, if (k != 1L) "s" else "",
                      .fmt_pct(zn$zones$cum_share[k]), zn$zones$set[1], .fmt_pct(zn$zones$share[1]),
                      if (identical(zn$mode, "sampled")) ", sample estimates" else ""))
  }
  cx <- a$crux
  if (nrow(cx)) {
    k <- min(3L, nrow(cx))
    txt <- if ("delta_u_joint" %in% names(cx)) {
      sprintf("%s (delta U %.4f)", cx$components[seq_len(k)], cx$delta_u_joint[seq_len(k)])
    } else {
      sprintf("%s %s %s: %s (delta U %.4f)", cx$source[seq_len(k)], cx$direction[seq_len(k)],
              cx$target[seq_len(k)], cx$best_resolution[seq_len(k)], cx$delta_u[seq_len(k)])
    }
    s <- c(s, paste0("Crux (", a$settings$crux_mode, ", ", a$settings$metric, "): ", paste(txt, collapse = "; "), "."))
  } else {
    s <- c(s, "Crux: no candidate edges.")
  }
  d <- a$disagreement
  d <- d[!is.na(disagreement) & disagreement > 0]
  if (nrow(d)) {
    d <- d[order(-disagreement)]
    s <- c(s, sprintf("Largest disagreement: %s %s %s (index %.2f).", d$source[1], d$direction[1], d$target[1],
                      d$disagreement[1]))
  }
  if (!is.null(a$clusters)) {
    ct <- a$clusters$cluster_contrast
    ng <- if (is.data.frame(ct)) sum(ct$label == "ghost") else 0L
    s <- c(s, sprintf("Clusters: %d found, %d ghost.", a$clusters$diagnostics$cluster_count, ng))
  }
  s
}

.analysis_plots <- function(a) {
  mv <- a$multiverse
  pl <- list()
  if (!"delta_u_joint" %in% names(a$crux) && nrow(a$crux)) pl$crux_ranking <- plot_crux_ranking(a$crux)
  if (!is.null(mv$status)) {
    pl$component_status <- plot_component_status_heatmap(mv)
    if (length(mv) >= 2L) pl$dyad_heatmap <- plot_dyad_heatmap(mv, profiles = a$profiles)
  }
  if (!is.null(a$clusters) && nrow(a$clusters$embedding_2d) > 0L) {
    pl$cluster_embedding <- plot_cluster_embedding(a$clusters)
  }
  pl
}

#' @export
print.theory_analysis <- function(x, ...) {
  cat("<theory_analysis>\n")
  cat(paste0("  ", x$summary), sep = "\n")
  cat("Use summary() for tables, $crux, $compatibility, $disagreement for the results.\n")
  invisible(x)
}

#' @export
summary.theory_analysis <- function(object, ...) {
  structure(list(summary = object$summary, compatibility = object$compatibility,
                 crux = object$crux, top_k = object$settings$top_k,
                 disagreement = object$disagreement, profiles = object$profiles,
                 clusters = object$clusters, multiverse = object$multiverse),
            class = "summary.theory_analysis")
}

#' @export
print.summary.theory_analysis <- function(x, ...) {
  cat("<theory_analysis> summary\n")
  cat(paste0("  ", x$summary), sep = "\n")
  cat("\nCompatibility\n")
  print(x$compatibility)
  cat("\nCrux\n")
  print(x$crux, n = x$top_k)
  cat("\nEdge disagreement (largest first)\n")
  d <- as.data.frame(x$disagreement)
  d <- d[order(-d$disagreement, d$component_id), c("component_id", "source", "direction", "target",
                                                    "n_models", "disagreement", "minority_share")]
  d$disagreement <- round(d$disagreement, 3)
  d$minority_share <- round(d$minority_share, 3)
  print(utils::head(d, x$top_k), row.names = FALSE)
  if (!is.null(x$profiles)) {
    cat("\n")
    print(x$profiles)
  }
  if (!is.null(x$clusters)) {
    cat("\n")
    print(x$clusters)
  }
  invisible(x)
}
