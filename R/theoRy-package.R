#' @details
#' The workflow is: build a registry of components with
#' [build_component_registry()], expand it into a multiverse of causal models
#' with [build_multiverse()] (modes `"exact"`, `"sampled"` and `"symbolic"`),
#' profile the models with [profile_models()], measure agreement with
#' [compatibility()], and find the edges whose resolution would most increase
#' it with [find_crux()]. [analyze_theory()] runs the whole sequence in one
#' call. Further tools: [component_disagreement()], [structural_similarity()],
#' [compare_models()], [dyad_table()], [detect_ghost_clusters()] and the
#' `plot_*()` functions.
#'
#' @keywords internal
"_PACKAGE"

## usethis namespace: start
#' @import data.table
#' @importFrom stats setNames runif
#' @importFrom utils combn
#' @useDynLib theoRy, .registration = TRUE
## usethis namespace: end
NULL

# data.table is imported as a whole, but code outside the namespace may call
# the methods of the returned tables.
.datatable.aware <- TRUE

utils::globalVariables(c(
  ":=", ".N", ".", "tied", "cid", "cluster_id", "component_id", "label", "mid", "model_id",
  "n_not_applicable", "ord", "type", "value", "x", "y", "lab",
  "ci_high", "ci_low", "class_id", "comp_id", "component", "components", "direction",
  "disagreement", "engine_class", "fill", "fixed", "fixed_status", "identified",
  "internal_compatibility", "mas_key", "method", "model_count", "n", "n_exact",
  "prior_compatibility", "rate", "role", "status", "target", "xend", "yend", "z_key",
  "code", "cum", "cum_se", "group", "kind", "n_draws", "se", "share", "zone"
))
