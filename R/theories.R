#' Models that agree with a theory (the region of a theory)
#'
#' A theory is the region of the multiverse formed by the models that agree
#' with its claims. \code{theory_models()} returns that region.
#'
#' A model agrees with a theory when
#' \itemize{
#'   \item every edge the theory asserts is causal in the model;
#'   \item every edge the theory denies (lists with status \code{"non-causal"})
#'     is non-causal in the model, or absent because a node is absent;
#'   \item with \code{silent = "non-causal"}, every directed edge the theory
#'     does not mention is non-causal too (except the focal exposure to outcome
#'     edge, which is causal in every model of a multiverse), so the region is the models whose
#'     graph is exactly the theory's DAG (within the multiverse's other
#'     choices, such as timing and optional nodes); with \code{silent = "open"}
#'     unmentioned edges are free;
#'   \item the nodes to which the theory gives a time have that time in the
#'     model (models with other timings do not agree).
#' }
#' Edges with status \code{"unknown"} (a multiverse built with
#' \code{edge_statuses} including \code{"unknown"}) are not held against a
#' model: agreement is judged on known statuses only, so a model with an
#' unknown edge agrees if no known status contradicts the theory. Bidirected
#' edges are ignored.
#'
#' \code{multiverse} objects do not store the claims a registry was built
#' from, so a theory given by name needs the registry returned by
#' \code{\link{registry_from_theories}()} in \code{registry}. A theory can also
#' be given directly (ad hoc), in which case no registry is needed.
#'
#' @param mv A \code{theory_multiverse} in exact mode with model matrices.
#'   Sampled and symbolic multiverses are refused.
#' @param theory Either the name of a theory in the claims stored on
#'   \code{registry} by \code{registry_from_theories()}; or an ad hoc theory in
#'   any form accepted there: a character vector of edges
#'   (\code{c("A -> B", "B -> C")}), a data frame with columns \code{source},
#'   \code{target} and optionally \code{status}, or a list with \code{edges}
#'   and optionally \code{timing} (a named vector of the times the theory gives
#'   to some nodes).
#' @param registry A registry from \code{registry_from_theories()}, needed
#'   when \code{theory} is a name (unless \code{mv} carries it as attribute
#'   \code{"registry"}). Theory times are only known for a named theory when
#'   the registry carries them (attribute \code{"theory_timing"}); pass
#'   \code{list(edges = , timing = )} to state them.
#' @param silent How to read edges the theory does not mention:
#'   \code{"non-causal"} or \code{"open"}. \code{NULL} (default) takes the
#'   registry's setting, and \code{"non-causal"} when there is none.
#'
#' @return A character vector of model ids (possibly empty), with attributes
#'   \code{theory} (the name or \code{"<ad hoc>"}) and \code{silent}.
#'
#' @examples
#' reg <- registry_from_theories(
#'   list(common_cause = c("Z -> X", "Z -> Y"),
#'        mediation    = c("X -> M", "M -> Y", "Z -> Y")),
#'   nodes = c("Z", "X", "M", "Y"), timing = 1:4,
#'   exposure = "X", outcome = "Y")
#' mv <- build_multiverse(reg, edge_statuses = c("causal", "non-causal"))
#' theory_models(mv, "mediation", registry = reg)
#' theory_models(mv, c("Z -> X", "Z -> Y"), silent = "open")
#'
#' @seealso \code{\link{theory_adjustment_sets}()},
#'   \code{\link{registry_from_theories}()}, \code{\link{exclude_models}()}
#' @export
theory_models <- function(mv, theory, registry = NULL, silent = NULL) {
  .check_mv(mv)
  .th_check_mv(mv)
  spec <- .th_resolve(mv, theory, registry, silent)
  ed <- mv$edges
  st <- mv$status
  N <- nrow(st)
  agree <- rep(TRUE, N)
  directed <- ed$direction == "->"
  key <- paste(ed$source, ed$target, sep = "\r")
  claim_key <- paste(spec$claims$source, spec$claims$target, sep = "\r")

  # A model-by-edge table of what each model says about the edge:
  # asserted needs code 1; denied needs 2 or NA; unknown (0) is not held against.
  for (i in seq_len(nrow(spec$claims))) {
    j <- match(claim_key[[i]], key[directed])
    if (is.na(j)) {
      if (spec$claims$status[[i]] == "causal") {
        warning("The theory asserts ", spec$claims$source[[i]], " -> ", spec$claims$target[[i]],
                ", which is not an edge of the multiverse; no model agrees.", call. = FALSE)
        agree[] <- FALSE
      }
      next
    }
    s <- st[, which(directed)[j]]
    ok <- if (spec$claims$status[[i]] == "causal") {
      !is.na(s) & s %in% c(0L, 1L)
    } else {
      is.na(s) | s %in% c(0L, 2L)
    }
    agree <- agree & ok
  }
  if (identical(spec$silent, "non-causal")) {
    focal <- paste(mv$exposure, mv$outcome, sep = "\r")
    free <- which(directed & !key %in% c(claim_key, focal))
    for (k in free) {
      s <- st[, k]
      agree <- agree & (is.na(s) | s %in% c(0L, 2L))
    }
  }
  if (length(spec$timing)) {
    for (nm in names(spec$timing)) {
      if (!nm %in% colnames(mv$timing)) {
        stop("theory timing names node '", nm, "', which is not in the multiverse.",
             call. = FALSE)
      }
      tm <- mv$timing[, nm]
      agree <- agree & (is.na(tm) | tm == spec$timing[[nm]])
    }
  }
  out <- mv$model_ids[agree]
  attr(out, "theory") <- spec$name
  attr(out, "silent") <- spec$silent
  out
}

#' Adjustment sets valid across a whole theory
#'
#' The sets that are valid adjustment sets for the total effect of the exposure
#' on the outcome in every model of a theory's region (see
#' \code{\link{theory_models}()}), and, among them, the minimal ones: those
#' with no proper subset that is also valid in every model of the region.
#' Validity is the generalised adjustment criterion of the rest of the
#' package, evaluated in every completion of a model (an unknown edge is
#' resolved both ways); a set with a node that is absent from a model or
#' unobserved is not valid there.
#'
#' Minimality is judged among the candidates: with the default candidates
#' (all subsets of the observed nodes other than the exposure and outcome)
#' that is minimality in the usual sense.
#'
#' @inheritParams theory_models
#' @param candidates \code{NULL} (all subsets of the observed non-focal nodes,
#'   if at most \code{max_candidates}) or a list of character vectors.
#' @param max_candidates Largest number of candidate sets.
#'
#' @return An object of class \code{"theory_adjustment_sets"}, a data.table with
#'   one row per set valid in the whole region: \code{set} (list column of
#'   node names), \code{size} and \code{minimal} (logical), ordered by size.
#'   Attributes: \code{n_models} (models in the region), \code{theory},
#'   \code{n_candidates}.
#'
#' @examples
#' reg <- registry_from_theories(
#'   list(common_cause = c("Z -> X", "Z -> Y"),
#'        mediation    = c("X -> M", "M -> Y", "Z -> Y")),
#'   nodes = c("Z", "X", "M", "Y"), timing = 1:4,
#'   exposure = "X", outcome = "Y")
#' mv <- build_multiverse(reg, edge_statuses = c("causal", "non-causal"))
#' theory_adjustment_sets(mv, "common_cause", registry = reg)
#'
#' @seealso \code{\link{theory_models}()}
#' @export
theory_adjustment_sets <- function(mv, theory, candidates = NULL, max_candidates = 4096L,
                                   registry = NULL, silent = NULL) {
  ids <- theory_models(mv, theory, registry = registry, silent = silent)
  if (!length(ids)) {
    stop("No model of the multiverse agrees with the theory, so it has no region.", call. = FALSE)
  }
  region <- if (length(ids) < .mv_n(mv)) {
    exclude_models(mv, setdiff(mv$model_ids, ids))
  } else mv
  cv <- .coverage_valid(region, candidates, max_candidates)
  everywhere <- if (nrow(cv$covers)) colSums(!cv$covers) == 0L else rep(TRUE, length(cv$sets))
  everywhere <- unname(everywhere) & cv$usable
  sets <- cv$sets[everywhere]
  minimal <- vapply(seq_along(sets), function(i) {
    s <- sets[[i]]
    !any(vapply(sets[-i], function(o) length(o) < length(s) && all(o %in% s), NA))
  }, NA)
  out <- data.table(set = sets, size = lengths(sets), minimal = minimal)
  setattr(out, "n_models", length(ids))
  setattr(out, "theory", attr(ids, "theory"))
  setattr(out, "n_candidates", length(cv$sets))
  setattr(out, "class", c("theory_adjustment_sets", class(out)))
  out
}

#' @export
print.theory_adjustment_sets <- function(x, ...) {
  n <- attr(x, "n_models")
  cat("<theory_adjustment_sets> theory '", attr(x, "theory"), "': ", format(n, big.mark = ","),
      " model", if (n != 1) "s", " in the region; ", nrow(x), " set", if (nrow(x) != 1) "s",
      " valid in all (", sum(x$minimal), " minimal), of ", attr(x, "n_candidates"),
      " candidate", if (attr(x, "n_candidates") != 1) "s", "\n", sep = "")
  if (nrow(x)) {
    lab <- vapply(x$set, function(s) paste0("{", paste(s, collapse = ", "), "}"), "")
    show <- utils::head(seq_along(lab), 20L)
    cat(paste0("  ", lab[show], ifelse(x$minimal[show], "  (minimal)", "")),
        sep = "\n")
    if (length(lab) > length(show)) cat("  ... ", length(lab) - length(show), " more\n", sep = "")
  } else {
    cat("  no candidate set is valid in every model of the region\n")
  }
  invisible(x)
}

# Internals ----------------------------------------------------------------------------

.th_check_mv <- function(mv) {
  mode <- mv[["mode"]]
  if (identical(mode, "symbolic")) {
    stop("theory_models() needs an exact multiverse; a symbolic multiverse has no model list.",
         call. = FALSE)
  }
  if (identical(mode, "sampled")) {
    stop("theory_models() needs an exact multiverse; a sampled multiverse is not supported.",
         call. = FALSE)
  }
  .mv_need_matrices(mv, "theory_models()")
}

# list(name, claims (source, target, status), timing (named list), silent)
.th_resolve <- function(mv, theory, registry, silent) {
  reg <- registry
  if (is.null(reg)) reg <- attr(mv, "registry", exact = TRUE)
  if (!is.null(silent)) {
    if (!is.character(silent) || length(silent) != 1L || !silent %in% c("non-causal", "open")) {
      stop("silent must be \"non-causal\" or \"open\".", call. = FALSE)
    }
  }
  reg_silent <- if (is.null(reg)) NULL else attr(reg, "theory_silent", exact = TRUE)
  if (is.null(silent)) silent <- if (is.null(reg_silent)) "non-causal" else reg_silent

  if (is.character(theory) && length(theory) == 1L && !grepl("->", theory, fixed = TRUE)) {
    claims <- if (is.null(reg)) NULL else attr(reg, "theories", exact = TRUE)
    if (is.null(claims)) {
      stop("'", theory, "' is a theory name, but no registry from registry_from_theories() was given; ",
           "pass it as `registry`, or state the theory as edges (\"A -> B\").", call. = FALSE)
    }
    known <- unique(claims$theory)
    if (!theory %in% known) {
      stop("unknown theory '", theory, "'; the registry has: ", paste(known, collapse = ", "), ".",
           call. = FALSE)
    }
    tm <- attr(reg, "theory_timing", exact = TRUE)[[theory]]
    return(list(name = theory,
                claims = claims[claims$theory == theory, c("source", "target", "status"), drop = FALSE],
                timing = if (is.null(tm)) list() else as.list(tm), silent = silent))
  }
  p <- .rft_parse_theory(theory, "<ad hoc>", mv$nodes)
  list(name = "<ad hoc>", claims = p$claims[, c("source", "target", "status"), drop = FALSE],
       timing = if (is.null(p$timing)) list() else p$timing, silent = silent)
}
