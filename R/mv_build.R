# Multiverse generation from a component registry (pure R).
#
# Implements spec section 2 (docs/internal/0212-formal-spec.md) with rule 4:
# a free directed edge whose source time is not before its target time has
# the status list {non-causal} only. Scope: every node has a time (the R
# registry guarantees it).

.mv_valid_edge_statuses <- c("causal", "unknown", "non-causal")
.mv_valid_bidirected_statuses <- c("present", "absent")

# Integer index matrix of a Cartesian product, last factor varying fastest.
# Returns an n x k matrix (n = prod(lens); one row, zero columns if k = 0).
.mv_product <- function(lens) {
  k <- length(lens)
  n <- prod(lens)
  out <- matrix(0L, nrow = n, ncol = k)
  if (k == 0L) return(out)
  for (j in seq_len(k)) {
    after <- if (j < k) prod(lens[(j + 1L):k]) else 1
    before <- if (j > 1L) prod(lens[seq_len(j - 1L)]) else 1
    out[, j] <- rep(rep(seq_len(lens[[j]]), each = after), times = before)
  }
  out
}

.mv_check_statuses <- function(x, valid, label) {
  if (!is.character(x) || !length(x) || anyNA(x)) {
    stop(label, " must be a non-empty character vector.", call. = FALSE)
  }
  bad <- setdiff(x, valid)
  if (length(bad)) {
    stop("Invalid ", label, ": ", paste(bad, collapse = ", "),
         ". Choose from ", paste(valid, collapse = ", "), ".", call. = FALSE)
  }
  if (anyDuplicated(x)) {
    stop("Duplicate values in ", label, " are not allowed.", call. = FALSE)
  }
  x
}

#' Generate model-state records from a registry (exhaustive, pure R)
#'
#' @param registry Registry from `build_component_registry()`.
#' @param edge_statuses Status list of time-eligible free directed edges.
#' @param bidirected_statuses Status list of free bidirected edges.
#' @param max_models Error if the number of models exceeds this.
#' @return Long data.frame `model_id, comp_id, status, timing`; per model the
#'   present nodes, then free edges, then fixed edges (comp_id order).
#' @noRd
.mv_expand_records <- function(registry,
                               edge_statuses = c("causal", "non-causal"),
                               bidirected_statuses = c("present", "absent"),
                               max_models = 1e4) {
  if (!is.data.frame(registry)) {
    stop("registry must be a data frame.", call. = FALSE)
  }
  edge_statuses <- .mv_check_statuses(edge_statuses,
                                      .mv_valid_edge_statuses,
                                      "edge_statuses")
  bidirected_statuses <- .mv_check_statuses(bidirected_statuses,
                                            .mv_valid_bidirected_statuses,
                                            "bidirected_statuses")
  if (!is.numeric(max_models) || length(max_models) != 1L ||
      is.na(max_models) || max_models < 1) {
    stop("max_models must be a positive number.", call. = FALSE)
  }
  debug <- isTRUE(getOption("theoRy.debug"))

  exposure <- attr(registry, "exposure")
  outcome <- attr(registry, "outcome")
  if (is.null(exposure) || is.null(outcome)) {
    stop("registry must carry exposure and outcome attributes.",
         call. = FALSE)
  }

  nodes <- registry[registry$type == "node", , drop = FALSE]
  edges <- registry[registry$type == "edge", , drop = FALSE]
  node_cid <- stats::setNames(nodes$comp_id, nodes$source)
  if (!exposure %in% names(node_cid) || !outcome %in% names(node_cid)) {
    stop("exposure and outcome must be registry nodes.", call. = FALSE)
  }

  # timing options per node comp_id
  opts <- attr(registry, "timing_options")
  fixed_t <- attr(registry, "node_timing")
  node_opts <- lapply(nodes$source, function(nm) {
    v <- if (!is.null(opts)) opts[[nm]] else NULL
    if (is.null(v) && !is.null(fixed_t) && nm %in% names(fixed_t) &&
        !is.na(fixed_t[[nm]])) {
      v <- fixed_t[[nm]]
    }
    if (is.null(v) || !length(v) || anyNA(v)) {
      stop("Node '", nm, "' has no time; every node needs a time.",
           call. = FALSE)
    }
    as.integer(v)
  })
  names(node_opts) <- nodes$comp_id

  e_id <- edges$comp_id
  e_src <- unname(node_cid[edges$source])
  e_tgt <- unname(node_cid[edges$target])
  e_dir <- edges$direction
  e_fixed <- if ("fixed_status" %in% names(edges)) {
    !is.na(edges$fixed_status) & edges$fixed_status == "causal"
  } else {
    rep(FALSE, nrow(edges))
  }
  if (any(e_fixed) && !"causal" %in% edge_statuses) {
    stop("Registry contains fixed causal edge(s) but 'causal' is not in ",
         "edge_statuses.", call. = FALSE)
  }

  sort_c <- function(x) sort(x, method = "radix")
  required <- unique(c(node_cid[[exposure]], node_cid[[outcome]],
                       e_src[e_fixed], e_tgt[e_fixed]))

  # node subsets: size, then lexicographic comp_id
  all_cids <- sort_c(nodes$comp_id)
  optional <- attr(registry, "optional_nodes")
  if (is.null(optional)) {
    subsets <- list(all_cids)
  } else {
    unknown <- setdiff(optional, names(node_cid))
    if (length(unknown)) {
      stop("optional_nodes references unknown node(s): ",
           paste(unknown, collapse = ", "), call. = FALSE)
    }
    opt_cids <- sort_c(setdiff(unname(node_cid[optional]), required))
    base <- setdiff(all_cids, opt_cids)
    subsets <- list()
    for (size in 0:length(opt_cids)) {
      if (size == 0L) {
        subsets[[length(subsets) + 1L]] <- sort_c(base)
      } else {
        cmb <- utils::combn(length(opt_cids), size)
        for (j in seq_len(ncol(cmb))) {
          subsets[[length(subsets) + 1L]] <-
            sort_c(c(base, opt_cids[cmb[, j]]))
        }
      }
    }
  }

  # blocks
  blocks <- list()
  total <- 0
  for (subset in subsets) {
    idx <- which(e_src %in% subset & e_tgt %in% subset)
    asg <- .mv_product(lengths(node_opts[subset]))
    for (r in seq_len(nrow(asg))) {
      tm <- vapply(seq_along(subset), function(j) {
        node_opts[[subset[[j]]]][[asg[r, j]]]
      }, integer(1))
      names(tm) <- subset
      free <- list()
      fixed <- character()
      ok <- TRUE
      for (i in idx) {
        directed <- e_dir[[i]] == "->"
        eligible <- !directed || tm[[e_src[[i]]]] < tm[[e_tgt[[i]]]]
        if (e_fixed[[i]]) {
          if (!eligible) {
            ok <- FALSE
            break
          }
          fixed <- c(fixed, e_id[[i]])
        } else if (directed) {
          free[[e_id[[i]]]] <- if (eligible) edge_statuses else "non-causal"
        } else {
          free[[e_id[[i]]]] <- bidirected_statuses
        }
      }
      if (!ok) next
      n <- prod(lengths(free))
      total <- total + n
      if (total > max_models) {
        stop("Exhaustive expansion projected more than ", format(max_models),
             " models, exceeding max_models=", format(max_models),
             ". Raise max_models.", call. = FALSE)
      }
      blocks[[length(blocks) + 1L]] <- list(
        subset = subset, time = tm, free = free, fixed = sort_c(fixed), n = n
      )
    }
  }

  if (!length(blocks)) .mv_no_feasible_timing(edges, e_fixed, e_dir == "->")

  width <- max(4L, nchar(format(total, scientific = FALSE)))
  comp_l <- vector("list", length(blocks))
  stat_l <- vector("list", length(blocks))
  time_l <- vector("list", length(blocks))
  per_model <- integer(length(blocks))
  nmod <- integer(length(blocks))
  for (b in seq_along(blocks)) {
    bl <- blocks[[b]]
    nn <- length(bl$subset)
    nf <- length(bl$free)
    nx <- length(bl$fixed)
    k <- nn + nf + nx
    sm <- matrix("present", nrow = bl$n, ncol = k)
    if (nf) {
      pr <- .mv_product(lengths(bl$free))
      for (j in seq_len(nf)) sm[, nn + j] <- bl$free[[j]][pr[, j]]
    }
    if (nx) sm[, nn + nf + seq_len(nx)] <- "causal"
    if (debug) {
      causal <- c(
        names(bl$free)[vapply(seq_len(nf), function(j) {
          any(sm[, nn + j] == "causal")
        }, logical(1))],
        bl$fixed
      )
      for (cid in causal) {
        i <- match(cid, e_id)
        if (e_dir[[i]] == "->" &&
            !(bl$time[[e_src[[i]]]] < bl$time[[e_tgt[[i]]]])) {
          stop("Internal error: causal edge ", cid,
               " against time (cycle possible).", call. = FALSE)
        }
      }
    }
    comp_l[[b]] <- rep(c(bl$subset, names(bl$free), bl$fixed), bl$n)
    stat_l[[b]] <- as.vector(t(sm))
    time_l[[b]] <- rep(c(unname(bl$time), rep(NA_integer_, nf + nx)), bl$n)
    per_model[[b]] <- k
    nmod[[b]] <- bl$n
  }

  rows_per_model <- rep(per_model, nmod)
  ids <- sprintf("M%0*d", width, seq_len(total))
  out <- data.frame(
    model_id = rep(ids, times = rows_per_model),
    comp_id = as.character(unlist(comp_l, use.names = FALSE)),
    status = as.character(unlist(stat_l, use.names = FALSE)),
    timing = as.integer(unlist(time_l, use.names = FALSE)),
    stringsAsFactors = FALSE
  )
  rownames(out) <- NULL
  out
}

# Error raised when no (node subset, timing) assignment satisfies the required
# directed edges (each needs source time < target time).
.mv_no_feasible_timing <- function(edges, e_fixed, e_dir) {
  req <- edges[e_fixed & e_dir, , drop = FALSE]
  stop("No feasible assignment of node timing: the required directed edges ",
       "cannot all point forward in time",
       if (nrow(req)) paste0(" (required: ",
                             paste(req$source, "->", req$target, collapse = ", "),
                             ")"),
       ". Check the timing of their endpoints and the required constraints.",
       call. = FALSE)
}

# Blocks of the generated collection (spec section 2) without models.
# Returns list(present = lgl B x V, time = int B x V (NA absent), n = models
# per block, total) in the order of `.mv_expand_records()`.
.mv_block_plan <- function(registry, edge_statuses, bidirected_statuses) {
  exposure <- attr(registry, "exposure")
  outcome <- attr(registry, "outcome")
  if (is.null(exposure) || is.null(outcome)) {
    stop("registry must carry exposure and outcome attributes.", call. = FALSE)
  }
  nodes <- registry[registry$type == "node", , drop = FALSE]
  edges <- registry[registry$type == "edge", , drop = FALSE]
  node_cid <- stats::setNames(nodes$comp_id, nodes$source)
  if (!exposure %in% names(node_cid) || !outcome %in% names(node_cid)) {
    stop("exposure and outcome must be registry nodes.", call. = FALSE)
  }
  opts <- attr(registry, "timing_options")
  fixed_t <- attr(registry, "node_timing")
  node_opts <- lapply(nodes$source, function(nm) {
    v <- if (!is.null(opts)) opts[[nm]] else NULL
    if (is.null(v) && !is.null(fixed_t) && nm %in% names(fixed_t) && !is.na(fixed_t[[nm]])) {
      v <- fixed_t[[nm]]
    }
    if (is.null(v) || !length(v) || anyNA(v)) {
      stop("Node '", nm, "' has no time; every node needs a time.", call. = FALSE)
    }
    as.integer(v)
  })
  names(node_opts) <- nodes$comp_id
  e_src <- match(edges$source, nodes$source)
  e_tgt <- match(edges$target, nodes$source)
  e_dir <- edges$direction == "->"
  e_fixed <- if ("fixed_status" %in% names(edges)) {
    !is.na(edges$fixed_status) & edges$fixed_status == "causal"
  } else rep(FALSE, nrow(edges))
  if (any(e_fixed) && !"causal" %in% edge_statuses) {
    stop("Registry contains fixed causal edge(s) but 'causal' is not in edge_statuses.", call. = FALSE)
  }
  sort_c <- function(x) sort(x, method = "radix")
  required <- unique(c(node_cid[[exposure]], node_cid[[outcome]],
                       nodes$comp_id[match(edges$source[e_fixed], nodes$source)],
                       nodes$comp_id[match(edges$target[e_fixed], nodes$source)]))
  all_cids <- sort_c(nodes$comp_id)
  optional <- attr(registry, "optional_nodes")
  if (is.null(optional)) {
    subsets <- list(all_cids)
  } else {
    unknown <- setdiff(optional, names(node_cid))
    if (length(unknown)) {
      stop("optional_nodes references unknown node(s): ", paste(unknown, collapse = ", "), call. = FALSE)
    }
    opt_cids <- sort_c(setdiff(unname(node_cid[optional]), required))
    base <- setdiff(all_cids, opt_cids)
    subsets <- list(sort_c(base))
    for (size in seq_len(length(opt_cids))) {
      cmb <- utils::combn(length(opt_cids), size)
      for (j in seq_len(ncol(cmb))) subsets[[length(subsets) + 1L]] <- sort_c(c(base, opt_cids[cmb[, j]]))
    }
  }
  V <- nrow(nodes)
  pres_l <- list(); time_l <- list()
  for (subset in subsets) {
    vi <- match(subset, nodes$comp_id)
    asg <- .mv_product(lengths(node_opts[subset]))
    TM <- matrix(NA_integer_, nrow(asg), V)
    for (j in seq_along(subset)) TM[, vi[j]] <- node_opts[[subset[[j]]]][asg[, j]]
    ok <- rep(TRUE, nrow(asg))
    for (k in which(e_fixed & e_dir & e_src %in% vi & e_tgt %in% vi)) {
      ok <- ok & TM[, e_src[k]] < TM[, e_tgt[k]]
    }
    if (!any(ok)) next
    TM <- TM[ok, , drop = FALSE]
    PM <- matrix(FALSE, nrow(TM), V); PM[, vi] <- TRUE
    pres_l[[length(pres_l) + 1L]] <- PM
    time_l[[length(time_l) + 1L]] <- TM
  }
  if (!length(pres_l)) .mv_no_feasible_timing(edges, e_fixed, e_dir)
  present <- do.call(rbind, pres_l)
  time <- do.call(rbind, time_l)
  B <- nrow(present)
  n <- rep(1, B)
  for (k in which(!e_fixed)) {
    app <- present[, e_src[k]] & present[, e_tgt[k]]
    len <- if (e_dir[k]) {
      ifelse(time[, e_src[k]] < time[, e_tgt[k]], length(edge_statuses), 1L)
    } else rep(length(bidirected_statuses), B)
    n <- n * ifelse(app, len, 1)
  }
  list(present = present, time = time, n = n, total = sum(n))
}

#' Build a multiverse of causal models from a component registry
#'
#' Expands a registry (see [build_component_registry()]) into the collection
#' of causal models it admits: every combination of node presence and timing
#' allowed by the registry, and for each free edge one status from
#' `edge_statuses` (directed edges) or `bidirected_statuses` (bidirected
#' edges). A directed edge whose source is not strictly earlier than its target
#' can only be `"non-causal"`.
#'
#' Three modes trade completeness for scale. `"exact"` keeps the whole
#' collection (and, up to `materialize_limit` models, the model matrices).
#' `"sampled"` never enumerates the collection: `n_sample` models are drawn
#' and [compatibility()] and [find_crux()] return estimates with standard
#' errors and confidence intervals. `"symbolic"` also never enumerates, but
#' counts the models exactly from canonical representatives, so
#' [profile_models()], [compatibility()] and [find_crux()] return exact results
#' for collections of up to \eqn{2^{127}} models (exclusions are not supported
#' and per-model output is not available).
#'
#' @param registry A registry from [build_component_registry()].
#' @param edge_statuses Statuses admitted for free directed edges: any subset
#'   of `"causal"`, `"non-causal"` and `"unknown"`. The default,
#'   `c("causal", "non-causal")`, makes every model a complete DAG;
#'   `"non-causal"` means no direct causal effect (the edge is absent).
#'   `"unknown"` is the 0.2.0 / AStA representation, in which a model with an
#'   unknown edge stands for its completions (the models obtained by settling
#'   each unknown edge as causal or non-causal). It is kept to reproduce those
#'   numbers; use `c("causal", "unknown", "non-causal")` for that.
#' @param bidirected_statuses Statuses admitted for free bidirected edges: any
#'   subset of `"present"`, `"absent"`.
#' @param max_models Error if the collection has more models than this.
#'   `NULL` (default) means `1e4` for `representation = "explicit"` and `1e9`
#'   otherwise (unlimited in the sampled and symbolic modes). The count is
#'   computed before anything is materialised.
#' @param representation `"auto"` (default) keeps only the block description
#'   of the collection and materialises the model matrices when there are at
#'   most `materialize_limit` models; `"product"` never materialises;
#'   `"explicit"` always does.
#' @param materialize_limit Largest number of models materialised under
#'   `representation = "auto"`.
#' @param mode `"exact"` (default), `"sampled"` or `"symbolic"`; see Details.
#' @param n_sample,seed,replace Sampled mode: number of draws, a seed (`NULL`
#'   draws seeds from R's random number generator, so [set.seed()] makes the
#'   sample reproducible), and whether to sample with replacement. Without
#'   replacement `n_sample` is capped at the number of models.
#'
#' @return An object of class `"theory_multiverse"`: a list with the registry
#'   components, the nodes and edges, the exposure and outcome, and, for a
#'   materialised collection, the matrices `present`, `timing` and `status`
#'   (models in rows; edge status 0 unknown, 1 causal or present, 2 non-causal
#'   or absent, `NA` not applicable). Use [length()], [print()] and
#'   [summary()] to inspect it, and [multiverse_models()] for a long table.
#'
#' @seealso [as_multiverse()] for user-edited collections,
#'   [exclude_models()], [profile_models()], [compatibility()], [find_crux()].
#'
#' @examples
#' reg <- build_component_registry(c("X", "M", "Y"), timing = c(1, 2, 3),
#'                                 exposure = "X", outcome = "Y")
#' mv <- build_multiverse(reg)
#' mv
#' length(mv)
#'
#' # draw 5 of the models of a larger registry instead of listing them all
#' reg4 <- build_component_registry(c("Z", "X", "M", "Y"), timing = 1:4,
#'                                  exposure = "X", outcome = "Y")
#' set.seed(1)
#' build_multiverse(reg4, mode = "sampled", n_sample = 5)
#'
#' @export
build_multiverse <- function(registry, edge_statuses = c("causal", "non-causal"),
                             bidirected_statuses = c("present", "absent"), max_models = NULL,
                             representation = c("auto", "product", "explicit"),
                             materialize_limit = 1e5, mode = c("exact", "sampled", "symbolic"),
                             n_sample = 1000, seed = NULL, replace = FALSE) {
  representation <- match.arg(representation)
  mode <- match.arg(mode)
  if (mode == "sampled" || mode == "symbolic") {
    if (representation == "explicit") stop("mode = \"", mode, "\" needs a product multiverse.", call. = FALSE)
    representation <- "product"
    materialize_limit <- 0
    if (is.null(max_models)) max_models <- Inf
  }
  if (!is.data.frame(registry)) stop("registry must be a data frame (see build_component_registry()).", call. = FALSE)
  if (is.null(attr(registry, "exposure")) || is.null(attr(registry, "outcome"))) {
    stop("registry lacks the 'exposure' and 'outcome' attributes; build it with ",
         "build_component_registry().", call. = FALSE)
  }
  edge_statuses <- .mv_check_statuses(edge_statuses, .mv_valid_edge_statuses, "edge_statuses")
  bidirected_statuses <- .mv_check_statuses(bidirected_statuses, .mv_valid_bidirected_statuses,
                                            "bidirected_statuses")
  if (is.null(max_models)) max_models <- if (representation == "explicit") 1e4 else 1e9
  if (!is.numeric(max_models) || length(max_models) != 1L || is.na(max_models) || max_models < 1) {
    stop("max_models must be a positive number.", call. = FALSE)
  }
  plan <- .mv_block_plan(registry, edge_statuses, bidirected_statuses)
  if (plan$total > max_models) {
    stop("Exhaustive expansion projects ", format(plan$total, digits = 3, big.mark = ","),
         " models, exceeding max_models = ", format(max_models, big.mark = ",", scientific = FALSE),
         ". Raise max_models, or use mode = \"sampled\" or \"symbolic\".", call. = FALSE)
  }
  exposure <- attr(registry, "exposure"); outcome <- attr(registry, "outcome")
  pr <- .mv_parse_registry(registry, exposure, outcome)
  materialise <- representation == "explicit" ||
    (representation == "auto" && plan$total <= materialize_limit)
  out <- list(components = pr$reg, nodes = pr$nodes, node_ids = pr$nd$comp_id, edges = pr$ed,
              exposure = exposure, outcome = outcome,
              kind = if (representation == "explicit") "explicit" else "product",
              blocks = list(present = plan$present, time = plan$time, n = plan$n,
                            offset = cumsum(c(0, plan$n))[seq_along(plan$n)]),
              edge_statuses = edge_statuses, bidirected_statuses = bidirected_statuses,
              excluded = numeric(0), n_models = plan$total)
  if (materialise) {
    m <- .mv_materialise(out)
    out[names(m)] <- m
  }
  class(out) <- "theory_multiverse"
  attr(out, "n_normalised") <- 0L
  # Keep the theories of a registry_from_theories() registry, for theory_models().
  if (!is.null(attr(registry, "theories", exact = TRUE))) attr(out, "registry") <- registry
  if (mode == "sampled") out <- .mv_sample(out, n_sample, seed, replace)
  if (mode == "symbolic") out <- .mv_symbolic(out)
  out
}

# Phase 2 matrices of a product object (global order: blocks, then statuses
# with the first free edge slowest, in the user's status lists).
.mv_materialise <- function(mv) {
  ed <- mv$edges; nodes <- mv$nodes
  s <- match(ed$source, nodes); t <- match(ed$target, nodes)
  dir <- ed$direction == "->"
  Pm <- mv$blocks$present; Tm <- mv$blocks$time; n <- mv$blocks$n
  N <- sum(n); E <- nrow(ed); V <- length(nodes)
  code <- c(causal = 1L, present = 1L, unknown = 0L, `non-causal` = 2L, absent = 2L)
  el <- unname(code[mv$edge_statuses]); bl <- unname(code[mv$bidirected_statuses])
  present <- matrix(FALSE, N, V); timing <- matrix(NA_integer_, N, V)
  status <- matrix(NA_integer_, N, E)
  r0 <- 0
  for (b in seq_along(n)) {
    nb <- n[b]; rows <- r0 + seq_len(nb); r0 <- r0 + nb
    present[rows, ] <- rep(Pm[b, ], each = nb)
    timing[rows, ] <- rep(Tm[b, ], each = nb)
    lists <- list(); idx <- integer()
    for (k in seq_len(E)) {
      if (!(Pm[b, s[k]] && Pm[b, t[k]])) next
      if (ed$fixed[k]) { status[rows, k] <- 1L; next }
      lst <- if (!dir[k]) bl else if (Tm[b, s[k]] < Tm[b, t[k]]) el else 2L
      lists[[length(lists) + 1L]] <- lst; idx <- c(idx, k)
    }
    if (length(idx)) {
      pr <- .mv_product(lengths(lists))
      for (j in seq_along(idx)) status[rows, idx[j]] <- lists[[j]][pr[, j]]
    }
  }
  width <- max(4L, nchar(format(N, scientific = FALSE)))
  ids <- sprintf("M%0*d", width, seq_len(N))
  dimnames(present) <- dimnames(timing) <- list(ids, nodes)
  dimnames(status) <- list(ids, ed$comp_id)
  list(model_ids = ids, present = present, timing = timing, status = status)
}
