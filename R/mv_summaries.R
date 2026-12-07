# Per-edge status counts, structural similarity summaries, single-pair comparison.

# Status counts of every edge: numeric matrix E x 4 (columns: unknown, causal /
# present, non-causal / absent, not applicable) and the number of models they
# are counted over.
.edge_status_counts <- function(mv) {
  ed <- mv$edges
  E <- nrow(ed)
  out <- matrix(0, E, 4L, dimnames = list(ed$comp_id, c("unknown", "one", "two", "na")))
  st <- NULL
  if (identical(mv[["mode"]], "sampled")) st <- .mv_sample_status(mv)
  else if (!is.null(mv$status)) st <- mv$status
  if (!is.null(st)) {
    for (k in seq_len(E)) {
      s <- st[, k]
      out[k, ] <- c(sum(s == 0L, na.rm = TRUE), sum(s == 1L, na.rm = TRUE),
                    sum(s == 2L, na.rm = TRUE), sum(is.na(s)))
    }
    return(list(counts = out, n = nrow(st), method = if (identical(mv[["mode"]], "sampled")) "sample" else "exact"))
  }
  if (length(mv$excluded)) {
    stop("per-edge counts of a multiverse with exclusions need its model matrices ",
         "(build with representation = \"explicit\" or raise materialize_limit).", call. = FALSE)
  }
  Pm <- mv$blocks$present; Tm <- mv$blocks$time; n <- as.numeric(mv$blocks$n)
  nodes <- mv$nodes
  code <- c(causal = 1L, present = 1L, unknown = 0L, `non-causal` = 2L, absent = 2L)
  el <- unname(code[mv$edge_statuses]); bl <- unname(code[mv$bidirected_statuses])
  s <- match(ed$source, nodes); t <- match(ed$target, nodes)
  for (k in seq_len(E)) {
    app <- Pm[, s[k]] & Pm[, t[k]]
    out[k, 4L] <- sum(n[!app])
    if (ed$fixed[k]) { out[k, 2L] <- sum(n[app]); next }
    if (ed$direction[k] == "<->") {
      for (cd in bl) out[k, cd + 1L] <- out[k, cd + 1L] + sum(n[app]) / length(bl)
    } else {
      elig <- app & Tm[, s[k]] < Tm[, t[k]]
      elig[is.na(elig)] <- FALSE
      for (cd in el) out[k, cd + 1L] <- out[k, cd + 1L] + sum(n[elig]) / length(el)
      out[k, 3L] <- out[k, 3L] + sum(n[app & !elig])
    }
  }
  list(counts = out, n = sum(n), method = "exact")
}

#' Where the models disagree: per-edge status counts
#'
#' For every edge of the registry, counts the models by the status they give
#' it: `causal`, `unknown` or `non-causal` for directed edges, `present` or
#' `absent` for bidirected edges, and `not applicable` when an end point is
#' absent from the model. Two summaries of the split among the models for which
#' the edge applies are added.
#'
#' * `disagreement` is the normalised Shannon entropy of the status
#'   distribution, \eqn{H / \log K} with \eqn{H = -\sum_s p_s \log p_s} and
#'   \eqn{K} the number of possible statuses (3 for directed, 2 for bidirected
#'   edges). It is 0 when all applicable models agree, and 1 when they split
#'   evenly over all statuses.
#' * `minority_share` is \eqn{1 - \max_s p_s}, the share of applicable models
#'   that do not hold the most common status.
#'
#' The entropy is normalised by the logarithm of the number of statuses the
#' multiverse allows for the edge: the length of `edge_statuses` for a directed
#' edge that is time-eligible in some model, the length of `bidirected_statuses`
#' for a bidirected edge, and 1 (disagreement 0) for a fixed edge or a directed
#' edge that goes against time in every model. For a multiverse without status
#' lists, 3 (directed) and 2 (bidirected) are used. Hence a multiverse built
#' with `edge_statuses = c("causal", "non-causal")` reaches a disagreement of 1
#' at an even split.
#'
#' Counts are exact for exact and symbolic multiverses (they are computed from
#' the block structure, without listing models); for a sampled multiverse they
#' are counts among the drawn models and `method` is `"sample"`.
#'
#' @param mv A `theory_multiverse`.
#'
#' @return A [data.table::data.table] with one row per edge: `component_id`,
#'   `source`, `target`, `direction`, `fixed`, `n_causal`, `n_unknown`,
#'   `n_non_causal`, `n_present`, `n_absent`, `n_not_applicable` (counts that do
#'   not apply to the edge type are `NA`), `n_models`, `disagreement`,
#'   `minority_share` and `method`.
#'
#' @seealso [find_crux()], which ranks the edges by what resolving them would
#'   do for compatibility.
#'
#' @examples
#' reg <- build_component_registry(c("X", "M", "Y"), timing = c(1, 2, 3),
#'                                 exposure = "X", outcome = "Y")
#' component_disagreement(build_multiverse(reg))
#'
#' @export
component_disagreement <- function(mv) {
  .check_mv(mv)
  ed <- mv$edges
  r <- .edge_status_counts(mv)
  cn <- r$counts
  bi <- ed$direction == "<->"
  app <- r$n - cn[, "na"]
  p <- cbind(cn[, "unknown"], cn[, "one"], cn[, "two"]) / ifelse(app > 0, app, NA_real_)
  ent <- function(pr) -sum(ifelse(pr > 0, pr * log(pr), 0))
  H <- apply(p, 1L, ent)
  K <- .edge_status_k(mv)
  dis <- ifelse(K <= 1, ifelse(app > 0, 0, NA_real_), H / log(K))
  dis[!is.finite(dis)] <- NA_real_
  dis <- pmin(1, pmax(0, round(dis, 12)))
  out <- data.table(
    component_id = ed$comp_id, source = ed$source, target = ed$target, direction = ed$direction,
    fixed = ed$fixed,
    n_causal = ifelse(bi, NA_real_, cn[, "one"]),
    n_unknown = ifelse(bi, NA_real_, cn[, "unknown"]),
    n_non_causal = ifelse(bi, NA_real_, cn[, "two"]),
    n_present = ifelse(bi, cn[, "one"], NA_real_),
    n_absent = ifelse(bi, cn[, "two"], NA_real_),
    n_not_applicable = cn[, "na"], n_models = r$n,
    disagreement = dis, minority_share = 1 - apply(p, 1L, max), method = r$method)
  out[]
}

# Number of statuses each edge can take in the multiverse (normaliser of the
# disagreement entropy).
.edge_status_k <- function(mv) {
  ed <- mv$edges
  bi <- ed$direction == "<->"
  kd <- if (is.null(mv$edge_statuses)) 3 else length(mv$edge_statuses)
  kb <- if (is.null(mv$bidirected_statuses)) 2 else length(mv$bidirected_statuses)
  P <- if (!is.null(mv$blocks)) mv$blocks$present else mv$present
  Tm <- if (!is.null(mv$blocks)) mv$blocks$time else mv$timing
  s <- match(ed$source, mv$nodes); t <- match(ed$target, mv$nodes)
  elig <- vapply(seq_len(nrow(ed)), function(k) {
    if (is.null(P) || is.null(Tm)) return(TRUE)
    any(P[, s[k]] & P[, t[k]] & Tm[, s[k]] < Tm[, t[k]], na.rm = TRUE)
  }, NA)
  K <- ifelse(bi, kb, ifelse(elig, kd, 1))
  K[as.logical(ed$fixed)] <- 1
  K
}

# claim inputs of the models of an exact (materialised) or sampled multiverse
.claim_inputs <- function(mv, what) {
  if (identical(mv[["mode"]], "symbolic")) {
    stop(what, " is not available in symbolic mode.", call. = FALSE)
  }
  if (identical(mv[["mode"]], "sampled")) {
    n <- mv$sample$n
    blk <- mv$sample$block
    return(list(ids = sprintf("S%0*d", max(4L, nchar(n)), seq_len(n)),
                present = matrix(as.integer(mv$blocks$present[blk, , drop = FALSE]), n),
                timing = matrix(as.integer(mv$blocks$time[blk, , drop = FALSE]), n),
                status = matrix(as.integer(.mv_sample_status(mv)), n)))
  }
  .mv_need_matrices(mv, what)
  list(ids = mv$model_ids, present = matrix(as.integer(mv$present), nrow(mv$present)),
       timing = matrix(as.integer(mv$timing), nrow(mv$timing)),
       status = matrix(as.integer(mv$status), nrow(mv$status)))
}

#' Structural similarity of models
#'
#' Summaries of the structural similarity (the Jaccard similarity of two
#' models' claims: which nodes exist and when, and which edges are causal or
#' non-causal; unknown edges make no claim) in three forms.
#'
#' * With no `reference` and no `groups`: the mean similarity over all ordered
#'   pairs of distinct models (the structural-similarity compatibility of
#'   [compatibility()]; estimated, with a standard error, for a sampled
#'   multiverse).
#' * With `groups`: the mean similarity within each group, over ordered pairs of
#'   distinct members (`NA` for a group of one model).
#' * With `reference`: the similarity of every other model to the reference
#'   model, one row per model; with `groups` also, the mean of those
#'   similarities per group.
#'
#' Pairwise values are computed in C++ from a packed claim table, without an
#' \eqn{N \times N} matrix.
#'
#' @param mv A `theory_multiverse`. `reference` and `groups` need the model
#'   matrices (exact mode) or a sample (sampled mode, where models are the draws
#'   with ids `S0001`, `S0002`, ...).
#' @param reference A model id or position, or `NULL`.
#' @param groups A vector (factor, character or numeric) with one entry per
#'   model, in the order of the collection, or `NULL`. `NA` entries are
#'   ignored.
#'
#' @return A [data.table::data.table]:
#'   without `reference`, columns `group` (`"all"` when `groups` is `NULL`),
#'   `n_models`, `mean_similarity` (and `se`, `ci_low`, `ci_high` for the
#'   overall mean); with `reference` and no `groups`, columns `model_id` and
#'   `similarity` (attribute `reference`); with both, columns `group`,
#'   `n_models` (the number of models averaged over: the reference is not
#'   among them) and `mean_similarity`. A numeric `reference` must be an
#'   integer position.
#'
#' @examples
#' reg <- build_component_registry(c("X", "M", "Y"), timing = c(1, 2, 3),
#'                                 exposure = "X", outcome = "Y")
#' mv <- build_multiverse(reg)
#' structural_similarity(mv)
#' head(structural_similarity(mv, reference = "M0001"))
#' g <- rep(c("a", "b", "c"), length.out = length(mv))
#' structural_similarity(mv, groups = g)
#'
#' @export
structural_similarity <- function(mv, reference = NULL, groups = NULL) {
  .check_mv(mv)
  if (is.null(reference) && is.null(groups)) {
    r <- compatibility(mv, metrics = "similarity")
    return(data.table(group = "all", n_models = r$population_n, mean_similarity = r$rate,
                      se = r$se, ci_low = r$ci_low, ci_high = r$ci_high))
  }
  d <- .claim_inputs(mv, "structural_similarity() with reference or groups")
  n <- length(d$ids)
  if (n < 2L) stop("at least two models are needed.", call. = FALSE)
  pk <- cl_pack_(d$present, d$timing, d$status, n, ncol(d$present), ncol(d$status))
  g <- NULL
  if (!is.null(groups)) {
    if (length(groups) != n) {
      stop("groups must have one entry per model (", n, "), not ", length(groups), ".", call. = FALSE)
    }
    g <- if (is.factor(groups)) droplevels(groups) else factor(groups, levels = sort(unique(groups)))
  }
  grp_means <- function(vals_fun) {
    rows <- lapply(levels(g), function(l) {
      idx <- which(g == l)
      data.table(group = l, n_models = length(idx), mean_similarity = vals_fun(idx))
    })
    rbindlist(rows)
  }
  if (is.null(reference)) {
    return(grp_means(function(idx) {
      m <- length(idx)
      if (m < 2L) NA_real_ else cl_sim_subset_(pk, as.integer(idx))$sum / (m * (m - 1))
    }))
  }
  if (length(reference) != 1L || is.na(reference)) stop("reference must be a single model id or position.", call. = FALSE)
  if (is.numeric(reference) && reference != round(reference)) stop("reference must be an integer position.", call. = FALSE)
  ri <- if (is.character(reference)) match(reference, d$ids) else as.integer(reference)
  if (is.na(ri) || ri < 1L || ri > n) stop("unknown reference model: ", reference, ".", call. = FALSE)
  sims <- cl_sim_row_(pk, ri)
  if (!is.null(g)) {
    res <- grp_means(function(idx) {
      idx <- setdiff(idx, ri)
      if (!length(idx)) NA_real_ else mean(sims[idx])
    })
    res$n_models <- vapply(levels(g), function(l) length(setdiff(which(g == l), ri)), 0L)
    attr(res, "reference") <- d$ids[ri]
    return(res)
  }
  res <- data.table(model_id = d$ids[-ri], similarity = sims[-ri])
  attr(res, "reference") <- d$ids[ri]
  res[]
}

# explicit sub-multiverse of the given rows (no engine state)
.mv_subset <- function(mv, rows) {
  sub <- mv[c("components", "nodes", "node_ids", "edges", "exposure", "outcome")]
  sub$kind <- "explicit"
  sub$model_ids <- mv$model_ids[rows]
  sub$present <- mv$present[rows, , drop = FALSE]
  sub$timing <- mv$timing[rows, , drop = FALSE]
  sub$status <- mv$status[rows, , drop = FALSE]
  sub$n_models <- length(rows)
  class(sub) <- "theory_multiverse"
  attr(sub, "n_normalised") <- 0L
  sub
}

#' Compare two models
#'
#' Structural similarity, MAS compatibility and identified compatibility of one
#' pair of models, with the profile of each: the claim counts behind the
#' similarity, the models' minimal adjustment sets (MAS), whether each is
#' identified and its adjustment variables. See [profile_models()] for how a
#' model's profile is defined when some of its edges are unknown.
#'
#' @param mv A `theory_multiverse` with model matrices (exact mode).
#' @param a,b Model ids or positions of two different models.
#'
#' @return A one-row [data.table::data.table] with `model_a`, `model_b`,
#'   `similarity`, `shared` and `union` (claims shared and in the union),
#'   `mas_compatible`, `identified_compatible`, and per model `mas_a`,
#'   `mas_b` (collections of minimal adjustment sets as text),
#'   `identified_a`, `identified_b`, `adjustment_nodes_a`,
#'   `adjustment_nodes_b` (the variables other than exposure and outcome).
#'
#' @seealso [dyad_table()] for all pairs.
#'
#' @examples
#' reg <- build_component_registry(c("X", "M", "Y"), timing = c(1, 2, 3),
#'                                 exposure = "X", outcome = "Y")
#' mv <- build_multiverse(reg)
#' compare_models(mv, "M0001", "M0009")
#'
#' @export
compare_models <- function(mv, a, b) {
  .check_mv(mv)
  if (identical(mv[["mode"]], "sampled") || identical(mv[["mode"]], "symbolic")) {
    stop("compare_models() needs a multiverse in \"exact\" mode.", call. = FALSE)
  }
  .mv_need_matrices(mv, "compare_models()")
  N <- nrow(mv$present)
  pos <- function(x, nm) {
    if (length(x) != 1L || is.na(x)) stop(nm, " must be a single model id or position.", call. = FALSE)
    if (is.numeric(x) && x != round(x)) stop(nm, " must be an integer position or a model id.", call. = FALSE)
    i <- if (is.character(x)) match(x, mv$model_ids) else as.integer(x)
    if (is.na(i) || i < 1L || i > N) stop("unknown model for ", nm, ": ", x, ".", call. = FALSE)
    i
  }
  i <- pos(a, "a"); j <- pos(b, "b")
  if (i == j) stop("a and b must be two different models.", call. = FALSE)
  cn <- .bf_pair(mv, i, j)
  sub <- .mv_subset(mv, c(i, j))
  pr <- .profile_models(sub, backend = .mv_backend())$models
  data.table(
    model_a = mv$model_ids[i], model_b = mv$model_ids[j],
    similarity = if (cn[["union"]] == 0L) 1 else cn[["shared"]] / cn[["union"]],
    shared = cn[["shared"]], union = cn[["union"]],
    mas_compatible = length(intersect(.split_mas_key(pr$mas_key[1]), .split_mas_key(pr$mas_key[2]))) > 0L,
    identified_compatible = pr$identified[1] && pr$identified[2] && identical(pr$z_key[1], pr$z_key[2]),
    mas_a = pr$mas_key[1], mas_b = pr$mas_key[2],
    identified_a = pr$identified[1], identified_b = pr$identified[2],
    adjustment_nodes_a = pr$z_key[1], adjustment_nodes_b = pr$z_key[2])
}
