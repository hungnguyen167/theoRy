# Exported wrappers of the engine: profiles, compatibility, crux.

# Format a count: exact (with thousands separators) below 2^53, else 15-digit
# scientific notation (doubles are no longer exact there). Character input
# (exact decimal strings) is returned unchanged.
.fmt_n <- function(x) {
  if (is.character(x)) return(x)
  vapply(x, function(v) {
    if (is.na(v)) "NA"
    else if (abs(v) < 2^53) format(v, big.mark = ",", scientific = FALSE, trim = TRUE)
    else format(v, digits = 15, scientific = TRUE, trim = TRUE)
  }, "", USE.NAMES = FALSE)
}

# Most common MAS (spec 6.3): the minimal adjustment set contained in the
# collections of the largest number of models (a model counts a set once); all
# tied sets are listed, ordered in the C locale.
.most_common_mas <- function(prof) {
  if (!is.null(prof$classes)) {
    keys <- prof$classes$mas_key
    n <- as.numeric(prof$classes$n)
  } else {
    tab <- table(prof$models$mas_key)
    keys <- names(tab)
    n <- as.numeric(tab)
  }
  total <- sum(n)
  sets <- lapply(keys, .split_mas_key)
  all <- unique(unlist(sets))
  if (!length(all)) {
    return(data.table(mas = character(), n_models = numeric(), share = numeric()))
  }
  cnt <- vapply(all, function(s) sum(n[vapply(sets, function(z) s %in% z, NA)]), 0)
  top <- sort(all[cnt == max(cnt)], method = "radix")
  data.table(mas = top, n_models = max(cnt), share = max(cnt) / total)
}

#' Profile every model: adjustment sets, identification and classes
#'
#' A model's *profile* has three parts: its collection of minimal adjustment
#' sets (MAS) for the effect of the exposure on the outcome, whether the
#' effect is identified, and the set of variables available as adjustment
#' variables. A model with unknown edges is profiled through its valid
#' completions: its MAS are those common to all completions, and it is
#' identified only if every completion is. Models with the same profile fall in
#' one *class*; the compatibility measures and the crux are computed from class
#' counts, never from pairs of models.
#'
#' @param mv A `theory_multiverse` in `"exact"` or `"symbolic"` mode. (A
#'   sampled multiverse is analysed through [compatibility()] and
#'   [find_crux()] directly.)
#' @param materialize_limit Largest number of models for which the per-model
#'   table `models` is returned.
#'
#' @return An object of class `"theory_profiles"`, a list with
#'   \describe{
#'   \item{`models`}{A data.table with one row per model: `model_id`,
#'     `mas_key` (the MAS collection as text, sets joined by `|`; `<none>` when the
#'     model has no common minimal set), `identified`, `z_key` (adjustment variables),
#'     `profile_id` (class). `NULL` in symbolic mode or above
#'     `materialize_limit`.}
#'   \item{`classes`}{A data.table with one row per class: `class_id`, `n`
#'     (models in the class), `mas_key`, `identified`, `z_key`. Use it for
#'     the class table of large multiverses. (The internal engine indices are
#'     kept in `attr(, "classes_internal")`.)}
#'   \item{`most_common_mas`}{A data.table with the set contained in the MAS
#'     collections of the largest number of models (`n_models`, `share` of all
#'     models); tied sets get one row each. Empty if no model has a valid
#'     set.}
#'   \item{`mas`}{The distinct MAS collections as lists of node names.}
#'   }
#'   The remaining elements are engine state used by [compatibility()] and
#'   [find_crux()].
#'
#' @examples
#' reg <- build_component_registry(c("X", "M", "Y"), timing = c(1, 2, 3),
#'                                 exposure = "X", outcome = "Y")
#' prof <- profile_models(build_multiverse(reg))
#' prof
#' prof$most_common_mas
#' prof$classes
#'
#' @export
profile_models <- function(mv, materialize_limit = 1e5) {
  .check_mv(mv)
  if (!is.numeric(materialize_limit) || length(materialize_limit) != 1L || is.na(materialize_limit)) {
    stop("materialize_limit must be a number.", call. = FALSE)
  }
  res <- .profile_models(mv, backend = .mv_backend(), materialize_limit = materialize_limit)
  res$most_common_mas <- .most_common_mas(res)
  internal <- res$classes
  if (!is.null(res$classes)) {
    res$classes <- copy(res$classes)[, intersect(c("engine_class", "mas_id"), names(res$classes)) := NULL][]
    attr(res, "classes_internal") <- internal   # with engine_class, mas_id
  }
  res$n_models <- if (identical(mv[["mode"]], "symbolic")) mv$n_models else .mv_n(mv)
  class(res) <- c("theory_profiles", "list")
  res
}

#' @export
print.theory_profiles <- function(x, ...) {
  cl <- x$classes
  nm <- if (!is.null(x$models)) nrow(x$models) else x$n_models
  nc <- if (!is.null(cl)) sum(cl$n > 0) else length(unique(x$models$profile_id))
  cat("<theory_profiles> ", .fmt_n(nm), " models in ", nc, " class",
      if (nc != 1) "es", "\n", sep = "")
  if (!is.null(cl)) {
    nn <- sum(as.numeric(cl$n))
    cat("  identified: ", format(100 * sum(as.numeric(cl$n)[cl$identified]) / nn, digits = 3), "% of models\n", sep = "")
    cat("  models with no common minimal adjustment set: ",
        .fmt_n(sum(as.numeric(cl$n)[cl$mas_key == "<none>"])), "\n", sep = "")
  }
  mc <- x$most_common_mas
  if (nrow(mc)) {
    cat("  most common MAS: ", paste(mc$mas, collapse = "; "), " (", .fmt_n(mc$n_models[1]),
        " models, ", format(100 * mc$share[1], digits = 3), "%)\n", sep = "")
  } else cat("  most common MAS: none\n")
  if (!is.null(cl)) {
    cat("\nLargest classes:\n")
    top <- cl[order(-as.numeric(n))][seq_len(min(5L, .N)), .(class_id, n, mas_key, identified, z_key)]
    print(as.data.frame(top), row.names = FALSE)
  }
  invisible(x)
}

#' Compatibility of a multiverse
#'
#' Three measures of how much the models of a multiverse agree, each over all
#' ordered pairs of distinct models:
#' \describe{
#'   \item{`similarity`}{mean structural similarity: the Jaccard similarity of
#'     the two models' claims (nodes and their timing; edges causal or
#'     non-causal).}
#'   \item{`mas`}{share of pairs that have at least one minimal adjustment set
#'     in common.}
#'   \item{`identified`}{share of the N (N - 1) ordered pairs of distinct
#'     models in which both models are identified and have the same set of
#'     adjustment variables (the present nodes other than the exposure and
#'     the outcome).}
#' }
#' Counts are exact in exact and symbolic mode. In sampled mode the rates are
#' estimates from the drawn models with jackknife standard errors and
#' confidence intervals, clipped to the parameter range ([0, 1] for all three
#' measures).
#'
#' @param mv A `theory_multiverse`.
#' @param profiles Optional result of [profile_models()] for the same
#'   multiverse (saves recomputation).
#' @param metrics Subset of `"similarity"`, `"mas"`, `"identified"`.
#' @param level Confidence level of the intervals (sampled mode).
#'
#' @return An object of class `"theory_compatibility"`, a data.table with one
#'   row per metric: `metric`, `compatible_dyads` (count of compatible ordered
#'   pairs; `NA` for similarity), `similarity_sum` (sum of the similarities;
#'   `NA` for the other measures), `n_dyads`, `rate`, `se`, `ci_low`,
#'   `ci_high`, `n_sample`, `population_n` and `method` (`"exact"`,
#'   `"symbolic"` or the sampling method).
#'
#' @examples
#' reg <- build_component_registry(c("X", "M", "Y"), timing = c(1, 2, 3),
#'                                 exposure = "X", outcome = "Y")
#' compatibility(build_multiverse(reg))
#'
#' @export
compatibility <- function(mv, profiles = NULL, metrics = c("similarity", "mas", "identified"),
                          level = 0.95) {
  .check_mv(mv)
  metrics <- match.arg(metrics, c("similarity", "mas", "identified"), several.ok = TRUE)
  if (!is.numeric(level) || length(level) != 1L || is.na(level) || level <= 0 || level >= 1) {
    stop("level must be a number in (0, 1).", call. = FALSE)
  }
  if (!is.null(profiles) && !inherits(profiles, "theory_profiles") && !is.list(profiles)) {
    stop("profiles must be a result of profile_models().", call. = FALSE)
  }
  res <- .compatibility(mv, profiles = profiles, metrics = metrics, backend = .mv_backend(), level = level)
  class(res) <- c("theory_compatibility", class(res))
  res
}

#' @export
print.theory_compatibility <- function(x, ...) {
  need <- c("metric", "rate", "se", "n_dyads", "compatible_dyads", "population_n")
  if (!all(need %in% names(x))) return(NextMethod())   # column-subsetted table
  d <- as.data.frame(x)
  meth <- if ("method" %in% names(d)) unique(d$method) else NA
  big <- .fmt_n
  cat("<theory_compatibility> ", paste(meth, collapse = "/"), "; ",
      if (identical(meth, "exact") || identical(meth, "symbolic")) paste0(big(d$population_n[1]), " models")
      else paste0(big(d$n_sample[1]), " of ", big(d$population_n[1]), " models"), "\n", sep = "")
  out <- data.frame(metric = d$metric, rate = format(round(d$rate, 4), nsmall = 4), stringsAsFactors = FALSE)
  if (any(d$se > 0, na.rm = TRUE)) {
    out$se <- format(round(d$se, 4), nsmall = 4)
    out$ci <- sprintf("[%.4f, %.4f]", d$ci_low, d$ci_high)
  }
  out$compatible_dyads <- ifelse(is.na(d$compatible_dyads), "", .fmt_n(d$compatible_dyads))
  out$n_dyads <- .fmt_n(d$n_dyads)
  print(out, row.names = FALSE, right = FALSE)
  invisible(x)
}

#' Find the crux of a multiverse
#'
#' The crux is the set of uncertain edges whose resolution would most raise
#' the compatibility of the multiverse. In the default `"global"` mode, for each
#' free edge and each status (causal, non-causal) the function forces that
#' status in every model where the edge applies, drops the models this makes
#' invalid (for example a causal edge against the time order), recomputes the
#' compatibility of the remaining models and reports the gain, the "delta U"
#' (reduction of theoretical uncertainty); the larger of the two gains, floored
#' at 0, is the edge's `delta_u`. Everything is computed from class counts.
#'
#' @param mv A `theory_multiverse`.
#' @param mode `"global"` (default) considers every free edge and forces each
#'   status in all models where the edge applies (also overriding models that
#'   held the opposite status). `"marginal"` is for multiverses that contain
#'   edges with status `"unknown"` (the 0.2.0 / AStA representation): it
#'   considers edges that are unknown in at least one model and resolves only
#'   those models' unknown state. It is an error on a multiverse in which no
#'   model has an unknown edge; use `"global"` there.
#' @param metric The compatibility measure: `"similarity"`, `"mas"` or
#'   `"identified"`.
#' @param set_size 1 ranks single edges. For 2 or more, the joint delta U of
#'   every set of that many edges (best of the \eqn{2^k} resolutions) is
#'   returned.
#' @param profiles Optional result of [profile_models()] for the same
#'   multiverse.
#' @param max_assignments Joint mode: error if `choose(n_candidates, set_size)
#'   * 2^set_size` exceeds this.
#' @param level Confidence level of the intervals (sampled mode).
#' @param exact_limit,pair_budget Similarity only: the number of improved and
#'   worsened pairs (`dyads_improved`, `dyads_worsened`) is `NA` above
#'   `exact_limit` models. For collections with excluded models, which need
#'   pair-by-pair counting, it is also `NA` above `pair_budget` pair
#'   evaluations. The compatibility itself is unaffected.
#'
#' @return An object of class `"theory_crux"` (a data.table with a `rank`
#'   column first). The ranking column depends on `set_size`.
#'   \itemize{
#'   \item `set_size = 1` (single edges, ranked by `delta_u`): `component_id`,
#'   `source`, `target`, `direction`, `delta_u` (the larger of the two
#'   resolutions, at least 0), `delta_u_causal`, `delta_u_non_causal`,
#'   `best_resolution` (`"causal"`, `"non-causal"` or `"none"`),
#'   `baseline_compatibility`, the post-resolution compatibilities, the numbers
#'   of pairs improved and worsened, and counts of models changed, pruned and
#'   forced.
#'   \item `set_size >= 2` (edge sets, ranked by `delta_u_joint`, then by
#'   `synergy`): `components`,
#'   `assignment`, `delta_u_joint` (best of the \eqn{2^k} joint resolutions; the
#'   set analogue of `delta_u`), `individual_delta_u` (the members' single-edge
#'   `delta_u`, as text), `synergy` and counts of assignments. There is no
#'   `delta_u` column in this table.
#'   `synergy` is `delta_u_joint` minus the sum of the members' single-edge
#'   `delta_u` (each floored at 0, same mode and metric), computed from the
#'   6-digit rounded values so it can be checked from the printed columns.
#'   Positive: the edges are complementary (resolving them together gains more
#'   than the sum of resolving each alone); 0: additive; negative: overlapping
#'   (their gains partly coincide). It lies in \[-k, 1]. Not available for
#'   sampled multiverses, which have no joint crux.
#'   }
#'   Every table has `rank` and `tied`: rows with equal `delta_u` (edge sets:
#'   equal `delta_u_joint` and `synergy`), after rounding to 6 digits, share
#'   the lowest rank (1, 1, 1, 4) and have `tied = TRUE`; they are ordered by
#'   component id, which carries no meaning. In a sampled multiverse ties are on the point estimates.
#'   A sampled multiverse adds standard errors and confidence intervals
#'   (`se`, `ci_low`, `ci_high`, and per resolution), clipped to the range of
#'   the parameter: Delta U lies in \[-1, 1], rates and similarity in \[0, 1]
#'   (see [compatibility()]). `best_resolution` is `"causal"` or `"non-causal"`
#'   whenever the unrounded Delta U exceeds 1e-12, even if the rounded
#'   `delta_u` is 0 (this follows the Python reference implementation).
#'
#' @seealso [plot_crux_ranking()], [component_disagreement()]
#'
#' @examples
#' reg <- build_component_registry(c("X", "M", "Y", "Z"), timing = c(1, 2, 3, 1),
#'                                 exposure = "X", outcome = "Y")
#' mv <- build_multiverse(reg)
#' find_crux(mv)
#' find_crux(mv, metric = "mas", set_size = 2)
#'
#' @export
find_crux <- function(mv, mode = c("global", "marginal"),
                      metric = c("similarity", "mas", "identified"),
                      set_size = 1L, profiles = NULL, max_assignments = 1e5,
                      level = 0.95, exact_limit = 2e5, pair_budget = 1e9) {
  .check_mv(mv)
  mode <- match.arg(mode)
  metric <- match.arg(metric)
  if (!is.numeric(level) || length(level) != 1L || is.na(level) || level <= 0 || level >= 1) {
    stop("level must be a number in (0, 1).", call. = FALSE)
  }
  if (mode == "marginal" && .mv_lacks_unknown(mv)) .crux_unknown_error()
  res <- .find_crux(mv, mode = mode, metric = metric, set_size = set_size, profiles = profiles,
                    max_assignments = max_assignments, backend = .mv_backend(),
                    exact_limit = exact_limit, pair_budget = pair_budget, level = level)
  if (mode == "marginal" && !nrow(res) && as.integer(set_size) == 1L) .crux_unknown_error()
  if ("rank" %in% names(res)) setcolorder(res, intersect(c("rank", "tied"), names(res)))
  attr(res, "crux_mode") <- mode
  attr(res, "metric") <- metric
  class(res) <- c("theory_crux", class(res))
  res
}

#' @export
print.theory_crux <- function(x, n = 10L, ...) {
  d <- as.data.frame(x)
  joint <- "delta_u_joint" %in% names(d)
  need <- c("crux_mode", "metric", "baseline_compatibility", "rank",
            if (joint) c("components", "assignment")
            else c("component_id", "source", "target", "direction", "delta_u", "best_resolution"))
  if (nrow(d) && !all(need %in% names(d))) return(NextMethod())   # column-subsetted table
  cmode <- attr(x, "crux_mode") %||% (if (nrow(d)) d$crux_mode[1] else NA_character_)
  cmetric <- attr(x, "metric") %||% (if (nrow(d)) d$metric[1] else NA_character_)
  if (!nrow(d)) {
    cat("<theory_crux> no candidate edges",
        if (!is.na(cmode) && cmode == "marginal") " (no unknown edges for marginal mode)" else "",
        if (!is.na(cmode)) paste0(" [", cmode, " mode, metric ", cmetric, "]"), "\n", sep = "")
    return(invisible(x))
  }
  cat("<theory_crux> ", if (joint) "joint, " else "", d$crux_mode[1], " crux, metric ", d$metric[1],
      "; baseline compatibility ", format(round(d$baseline_compatibility[1], 4), nsmall = 4), "\n", sep = "")
  top <- d[seq_len(min(n, nrow(d))), , drop = FALSE]
  tied <- if ("tied" %in% names(top)) top$tied else rep(FALSE, nrow(top))
  rk <- ifelse(tied, paste0(top$rank, "="), as.character(top$rank))   # "1=": tied rank
  if (joint) {
    out <- data.frame(rank = rk, components = top$components,
                      delta_u_joint = format(round(top$delta_u_joint, 4), nsmall = 4),
                      assignment = top$assignment, stringsAsFactors = FALSE)
    if ("synergy" %in% names(top)) out$synergy <- format(round(top$synergy, 4), nsmall = 4)
  } else {
    out <- data.frame(rank = rk, component = top$component_id,
                      edge = paste(top$source, top$direction, top$target),
                      delta_u = format(round(top$delta_u, 4), nsmall = 4),
                      best = top$best_resolution, stringsAsFactors = FALSE)
    if (all(c("ci_low", "ci_high") %in% names(top))) {
      out$ci <- sprintf("[%.4f, %.4f]", top$ci_low, top$ci_high)
    }
  }
  print(out, row.names = FALSE, right = FALSE)
  if (any(tied)) cat("  '=' marks tied ranks (equal delta U", if (joint) " and synergy" else "",
                     "; row order within a tie is arbitrary)\n", sep = "")
  if (nrow(d) > nrow(top)) cat("  ... ", nrow(d) - nrow(top), " more row(s)\n", sep = "")
  invisible(x)
}
