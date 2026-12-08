# Safe sets (valid adjustment sets): MAS zones, part C. Internal.

# Validity of the node set `Z` as an adjustment set for the total effect of X on Y
# (native routine, generalised adjustment criterion; equals dagitty::isAdjustmentSet).
.native_valid_set <- function(nodes, from, to, dir, X, Y, Z) {
  e <- .native_edges(nodes, from, to, dir)
  mv_native_valid_set_(e$n, e$from, e$to, e$bfrom, e$bto, match(X, nodes), match(Y, nodes),
                       match(Z, nodes))
}

# Candidate sets -----------------------------------------------------------------

# Observed flag of every node (the registry column `observed`; TRUE when absent).
.mv_observed <- function(mv) {
  nd <- mv$components[mv$components$type == "node", , drop = FALSE]
  obs <- if ("observed" %in% names(nd)) as.logical(nd$observed) else rep(TRUE, nrow(nd))
  obs[is.na(obs)] <- TRUE
  stats::setNames(obs[match(mv$nodes, nd$source)], mv$nodes)
}

# Candidates in canonical order: by size, then by the radix-sorted key; every set is sorted
# in the C locale. Returns list(sets, usable).
.valid_candidates <- function(mv, candidates, max_candidates) {
  if (!is.numeric(max_candidates) || length(max_candidates) != 1L || is.na(max_candidates) ||
      max_candidates < 1 || max_candidates != round(max_candidates)) {
    stop("max_candidates must be a positive whole number.", call. = FALSE)
  }
  obs <- .mv_observed(mv)
  excl <- c(mv$exposure, mv$outcome)
  if (is.null(candidates)) {
    pool <- sort(setdiff(mv$nodes[obs], excl), method = "radix")
    k <- length(pool)
    if (k > 30 || 2^k > max_candidates) {
      stop("the default candidates are all 2^", k, " subsets of the ", k, " observed nodes other than the ",
           "exposure and the outcome, more than max_candidates = ", format(max_candidates, scientific = FALSE),
           ". Pass `candidates` (a list of character vectors) or raise max_candidates.", call. = FALSE)
    }
    sets <- unlist(lapply(0:k, function(s) {
      if (s == 0L) list(character(0)) else utils::combn(pool, s, simplify = FALSE)
    }), recursive = FALSE)
  } else {
    if (!is.list(candidates) || !length(candidates)) {
      stop("candidates must be a non-empty list of character vectors (node names).", call. = FALSE)
    }
    ok <- vapply(candidates, function(s) is.character(s) && !anyNA(s), NA)
    if (!all(ok)) stop("every candidate must be a character vector of node names.", call. = FALSE)
    bad <- setdiff(unlist(candidates), mv$nodes)
    if (length(bad)) {
      stop("candidates refer to unknown node(s): ", paste(unique(bad), collapse = ", "), ".", call. = FALSE)
    }
    if (any(unlist(candidates) %in% excl)) {
      stop("a candidate must not contain the exposure or the outcome.", call. = FALSE)
    }
    sets <- lapply(candidates, function(s) sort(unique(s), method = "radix"))
    keys <- vapply(sets, .set_key, "")
    sets <- sets[!duplicated(keys)]
    if (length(sets) > max_candidates) {
      stop(length(sets), " candidates exceed max_candidates = ", format(max_candidates, scientific = FALSE),
           "; raise max_candidates.", call. = FALSE)
    }
  }
  keys <- vapply(sets, .set_key, "")
  ord <- order(lengths(sets), keys, method = "radix")
  sets <- sets[ord]
  list(sets = sets, usable = vapply(sets, function(s) all(obs[s]), NA))
}

# Coverage table of valid sets ---------------------------------------------------

#' Coverage table of the valid (safe) adjustment sets
#'
#' For every candidate set S, the models for which S is *valid*: a valid adjustment
#' set for the total effect of the exposure on the outcome (generalised adjustment
#' criterion, equal to `dagitty::isAdjustmentSet`; bidirected edges are latent common
#' causes) in every completion of the model (an unknown edge is resolved both ways);
#' a set with a node that is absent from the model, or unobserved, is not valid.
#'
#' Models are grouped by their validity pattern over the candidates.
#'
#' @param mv A `theory_multiverse` (exact, sampled or symbolic).
#' @param candidates `NULL` (all subsets of the observed nodes other than the exposure and
#'   the outcome, if there are at most `max_candidates`) or a list of character vectors.
#' @param max_candidates Largest number of candidates.
#' @param per_model Also return the group of every model (exact mode) or draw (sampled).
#' @param symbolic_limit Symbolic mode: largest number of canonical models to enumerate (their
#'   memoised completions are capped at 8 times this).
#' @return A list: `sets` (candidate sets, sorted by size then key), `groups` (data.table
#'   `group`, `n`, plus `n_draws` in sampled mode and `n_exact` in symbolic mode), `covers`
#'   (logical matrix groups x sets; also `attr(groups, "covers")`), `none_n` (models for
#'   which no candidate is valid), `status_counts` (data.table `component_id`, `status`,
#'   `group`, `n`; statuses as in `component_disagreement()`, with "not applicable"),
#'   `total` (number of models), `mode`, `weight` (model weight of one draw; 1 otherwise),
#'   and `group_of` when `per_model`.
#' @noRd
.coverage_valid <- function(mv, candidates = NULL, max_candidates = 4096L, per_model = FALSE,
                            symbolic_limit = 2e6) {
  .check_mv(mv)
  cd <- .valid_candidates(mv, candidates, max_candidates)
  sets <- cd$sets
  nodes <- mv$nodes
  cidx <- lapply(sets, function(s) match(s, nodes))
  mode <- if (is.null(mv[["mode"]])) "exact" else mv[["mode"]]
  ed <- mv$edges
  E <- nrow(ed)
  weight <- 1
  group_of <- NULL
  want_member <- isTRUE(per_model) || identical(mode, "sampled") ||
    (!identical(mode, "symbolic") && .mv_n(mv) <= 1e5)
  if (identical(mode, "symbolic")) {
    st <- .sym_state(mv)
    res <- mv_valid_sym_(st$engine, cidx, cd$usable, as.numeric(symbolic_limit))
    total <- as.numeric(mv$n_models)
    n_exact <- res$n_exact
    stats <- list(terminals = res$terminals)
  } else if (identical(mode, "sampled")) {
    st <- .mvs_state(mv)
    res <- mv_valid_run_(st$engine, cidx, cd$usable, TRUE, as.integer(mv$sample$block),
                         as.numeric(mv$sample$code_lo), as.numeric(mv$sample$code_hi), want_member)
    total <- as.numeric(mv$sample$population_n)
    weight <- total / mv$sample$n
    n_exact <- NULL
    stats <- res[c("n_graphs", "n_eval", "n_hits", "n_patterns")]
  } else {
    engine <- .mvc_new(mv)
    res <- mv_valid_run_(engine, cidx, cd$usable, FALSE, integer(), numeric(), numeric(), want_member)
    total <- as.numeric(.mvc_n(engine))
    n_exact <- NULL
    stats <- res[c("n_graphs", "n_eval", "n_hits", "n_patterns")]
  }
  G <- res$n_groups
  covers <- matrix(res$covers, nrow = G, ncol = length(sets))
  groups <- data.table(group = seq_len(G), n = res$n * weight)
  if (identical(mode, "sampled")) groups[, n_draws := res$n]
  if (!is.null(n_exact)) groups[, n_exact := n_exact]
  none <- if (G) which(rowSums(covers) == 0) else integer()
  none_n <- if (length(none)) sum(groups$n[none]) else 0
  arr <- array(res$status, dim = c(G, E, 4L))
  idx <- which(arr > 0, arr.ind = TRUE)
  bi <- ed$direction == "<->"
  lab <- function(e, s) {
    ifelse(s == 4L, "not applicable",
           ifelse(bi[e], c("present", "absent")[pmax(s - 1L, 1L)], c("unknown", "causal", "non-causal")[s]))
  }
  # a status that cannot occur for the edge type (bidirected "unknown") has count 0 and is not listed
  sc <- data.table(component_id = ed$comp_id[idx[, 2L]], status = lab(idx[, 2L], idx[, 3L]),
                   group = idx[, 1L], n = arr[idx] * weight)
  setorder(sc, group, component_id, status)
  comps <- data.table(component_id = ed$comp_id, source = ed$source, target = ed$target,
                      direction = ed$direction)
  keys <- vapply(sets, .set_key, "")
  colnames(covers) <- keys
  attr(groups, "covers") <- covers
  out <- list(sets = sets, set_keys = keys, groups = groups, covers = covers, none_n = none_n,
              status_counts = sc, components = comps, total = total, mode = mode, type = "valid",
              weight = weight, n_candidates = length(sets), usable = cd$usable, stats = stats)
  if (identical(mode, "exact") && want_member) {
    out$model_ids <- mv$model_ids
    out$model_group <- res$member_group
  }
  if (identical(mode, "sampled")) {
    out$draw_group <- res$member_group
    out$population_n <- total
    out$n_sample <- as.numeric(mv$sample$n)
    out$fpc <- .sample_fpc(mv)
  }
  if (isTRUE(per_model)) out$group_of <- res$member_group
  out
}
