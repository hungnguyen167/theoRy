#' Build a component registry from a list of theories
#'
#' Takes several theories, each stated as the causal edges it claims, and
#' returns the registry of their union: edges on which the theories agree are
#' fixed, edges on which they disagree are left open, and edges that no theory
#' claims are left out. The multiverse built from this registry therefore
#' contains every published theory and every combination of their disputed
#' claims, and nothing else.
#'
#' An edge is classified from the theories' claims about it:
#' \itemize{
#'   \item claimed causal by at least one theory and denied by none:
#'     \code{"require"} (causal in every model);
#'   \item claimed causal by at least one theory and denied by at least one:
#'     \code{"allow"} (disputed; causal in some models, absent in others);
#'   \item claimed causal by no theory: \code{"forbid"} (absent in every
#'     model).
#' }
#' What counts as a denial depends on \code{silent}. With
#' \code{silent = "non-causal"} (the default) a theory that does not list an
#' edge denies it, so each theory is read as one complete DAG. With
#' \code{silent = "open"} a theory denies an edge only when it lists it with
#' status \code{"non-causal"} or when it claims the reverse edge (a theory
#' that claims B -> A denies A -> B); any other edge a theory does not mention
#' is not a claim of that theory. The second reading treats a theory as the set of all
#' models that agree with its claims, which matters when theories were written
#' without reference to each other.
#'
#' The focal \code{exposure -> outcome} edge is fixed as causal in every model
#' by \code{build_component_registry()}, whatever the theories claim about it.
#' A warning names every theory that denies it (by listing it as
#' \code{"non-causal"}, by omitting it under \code{silent = "non-causal"}, or
#' by claiming the reverse edge under \code{silent = "open"}), because such a
#' theory's own region then lies outside the multiverse.
#'
#' @param theories A named list with one element per theory. Each element is
#'   either a character vector of edges written \code{"A -> B"}, a data frame
#'   with columns \code{source} and \code{target} (and optionally
#'   \code{status}, \code{"causal"} or \code{"non-causal"}; default
#'   \code{"causal"}), or a list with element \code{edges} (either form) and
#'   optionally \code{timing}, a named vector of the times the theory gives to
#'   some nodes.
#' @param nodes,timing Variables and their default times, as in
#'   \code{\link{build_component_registry}()}.
#' @param exposure,outcome The focal exposure and outcome.
#' @param silent How to read an edge a theory does not mention:
#'   \code{"non-causal"} (default; the theory denies it) or \code{"open"} (the
#'   theory makes no claim about it). Under \code{"open"} an edge is fixed only
#'   if every theory asserts it; an edge some theories assert and others do not
#'   mention stays open, and a theory that claims the reverse edge denies it.
#' @param timing_options Optional named list of allowed times. When
#'   \code{NULL}, a node gets the union of its default time and the times the
#'   theories give it.
#' @param ... Further arguments passed to
#'   \code{\link{build_component_registry}()}, such as \code{descriptions} or
#'   \code{optional_nodes}. \code{constraints} cannot be passed. With
#'   \code{include_bidirectional = TRUE} every pair gets a free \code{<->}:
#'   theories state only directed edges, so they never fix or forbid one.
#'
#' @return A registry as returned by \code{build_component_registry()}, with
#'   two more attributes: \code{theories}, a data frame of every claim
#'   (\code{theory}, \code{source}, \code{target}, \code{status}), and
#'   \code{edge_support}, a data frame with one row per claimed edge giving
#'   the theories that assert and deny it and the resulting \code{rule}.
#'
#' @examples
#' theories <- list(
#'   common_cause = c("Z -> X", "Z -> Y", "X -> Y"),
#'   mediation    = c("X -> M", "M -> Y", "X -> Y", "Z -> Y")
#' )
#' reg <- registry_from_theories(
#'   theories,
#'   nodes = c("Z", "X", "M", "Y"), timing = 1:4,
#'   exposure = "X", outcome = "Y"
#' )
#' attr(reg, "edge_support")
#' build_multiverse(reg)
#'
#' @seealso \code{\link{build_component_registry}()}
#' @export
registry_from_theories <- function(theories,
                                   nodes,
                                   timing = NULL,
                                   exposure,
                                   outcome,
                                   silent = c("non-causal", "open"),
                                   timing_options = NULL,
                                   ...) {
  silent <- match.arg(silent)
  dots <- list(...)
  if ("constraints" %in% names(dots)) {
    stop("constraints cannot be passed to registry_from_theories(); ",
         "the constraints are derived from the theories.", call. = FALSE)
  }
  if (!is.list(theories) || is.data.frame(theories) || !length(theories)) {
    stop("theories must be a non-empty list with one element per theory.",
         call. = FALSE)
  }
  theory_names <- names(theories)
  if (is.null(theory_names)) {
    theory_names <- paste0("T", seq_along(theories))
  }
  if (anyNA(theory_names) || any(!nzchar(theory_names)) ||
      anyDuplicated(theory_names)) {
    stop("theories must have unique, non-empty names.", call. = FALSE)
  }

  node_names <- if (is.data.frame(nodes)) as.character(nodes$name) else
    as.character(nodes)

  parsed <- lapply(seq_along(theories), function(i) {
    .rft_parse_theory(theories[[i]], theory_names[[i]], node_names)
  })
  claims <- do.call(rbind, lapply(parsed, `[[`, "claims"))
  rownames(claims) <- NULL

  # Timing: the union of the default time and each theory's times.
  if (is.null(timing_options)) {
    base_time <- if (is.data.frame(nodes)) {
      stats::setNames(as.integer(nodes$timing), node_names)
    } else if (!is.null(timing)) {
      stats::setNames(as.integer(timing), node_names)
    } else {
      stats::setNames(rep(NA_integer_, length(node_names)), node_names)
    }
    extra <- list()
    for (p in parsed) {
      for (nm in names(p$timing)) {
        extra[[nm]] <- c(extra[[nm]], p$timing[[nm]])
      }
    }
    opts <- list()
    for (nm in names(extra)) {
      vals <- sort(unique(stats::na.omit(c(base_time[[nm]], extra[[nm]]))))
      if (length(vals) > 1L || is.na(base_time[[nm]])) {
        opts[[nm]] <- vals
      } else if (!identical(as.integer(vals), base_time[[nm]])) {
        opts[[nm]] <- vals
      }
    }
    timing_options <- if (length(opts)) opts else NULL
  }

  support <- .rft_edge_support(claims, theory_names, silent, exposure, outcome)
  .rft_check_timing(support, nodes, timing, timing_options, node_names,
                    respect_timing = !isFALSE(dots[["respect_timing"]]))
  .rft_warn_focal(claims, theory_names, silent, exposure, outcome)

  # Forbid every directed pair that no theory claims as causal, so that the
  # registry contains exactly the claimed edges, also when nothing is disputed.
  claimed <- paste(support$source, support$target, sep = "\r")
  pairs <- expand.grid(source = node_names, target = node_names,
                       stringsAsFactors = FALSE)
  pairs <- pairs[pairs$source != pairs$target, , drop = FALSE]
  pair_key <- paste(pairs$source, pairs$target, sep = "\r")
  focal_key <- paste(exposure, outcome, sep = "\r")
  unclaimed <- pairs[!pair_key %in% c(claimed, focal_key), , drop = FALSE]

  constraints <- rbind(
    data.frame(source = support$source, target = support$target,
               direction = "->", rule = support$rule,
               stringsAsFactors = FALSE),
    data.frame(source = unclaimed$source, target = unclaimed$target,
               direction = rep("->", nrow(unclaimed)),
               rule = rep("forbid", nrow(unclaimed)),
               stringsAsFactors = FALSE)
  )
  constraints <- constraints[!(constraints$source == exposure &
                                 constraints$target == outcome), ,
                             drop = FALSE]

  registry <- do.call(build_component_registry, c(
    list(nodes = nodes, timing = timing, constraints = constraints,
         exposure = exposure, outcome = outcome,
         timing_options = timing_options),
    dots
  ))
  attr(registry, "theories") <- claims
  attr(registry, "edge_support") <- support
  attr(registry, "theory_silent") <- silent
  attr(registry, "theory_timing") <- stats::setNames(
    lapply(parsed, function(p) p$timing), theory_names)
  registry
}


.rft_parse_theory <- function(x, name, node_names) {
  timing <- NULL
  edges <- x
  if (is.list(x) && !is.data.frame(x)) {
    if (!"edges" %in% names(x)) {
      stop("Theory '", name, "': a list must have an element 'edges'.",
           call. = FALSE)
    }
    edges <- x$edges
    timing <- x$timing
  }
  if (is.character(edges)) {
    parts <- strsplit(edges, "->", fixed = TRUE)
    bad <- vapply(parts, length, integer(1)) != 2L | grepl("<->", edges,
                                                          fixed = TRUE)
    if (any(bad)) {
      stop("Theory '", name, "': edges must be written 'A -> B'; got: ",
           paste(edges[bad], collapse = ", "), call. = FALSE)
    }
    edges <- data.frame(
      source = trimws(vapply(parts, `[`, character(1), 1L)),
      target = trimws(vapply(parts, `[`, character(1), 2L)),
      stringsAsFactors = FALSE
    )
  }
  if (!is.data.frame(edges) || !all(c("source", "target") %in% names(edges))) {
    stop("Theory '", name, "': edges must be a character vector 'A -> B' ",
         "or a data frame with columns source and target.", call. = FALSE)
  }
  status <- if ("status" %in% names(edges)) as.character(edges$status) else
    rep("causal", nrow(edges))
  if (any(!status %in% c("causal", "non-causal"))) {
    stop("Theory '", name, "': status must be 'causal' or 'non-causal'.",
         call. = FALSE)
  }
  claims <- data.frame(
    theory = rep(name, nrow(edges)),
    source = as.character(edges$source),
    target = as.character(edges$target),
    status = status,
    stringsAsFactors = FALSE
  )
  unknown <- setdiff(c(claims$source, claims$target), node_names)
  if (length(unknown)) {
    stop("Theory '", name, "' uses unknown node(s): ",
         paste(unique(unknown), collapse = ", "), call. = FALSE)
  }
  if (any(claims$source == claims$target)) {
    stop("Theory '", name, "' has a self-loop.", call. = FALSE)
  }
  key <- paste(claims$source, claims$target, sep = "\r")
  if (anyDuplicated(key)) {
    stop("Theory '", name, "' lists an edge more than once.", call. = FALSE)
  }
  if (!is.null(timing)) {
    if (is.null(names(timing)) || !all(names(timing) %in% node_names)) {
      stop("Theory '", name, "': timing must be named by node.", call. = FALSE)
    }
    timing <- as.list(stats::setNames(as.integer(timing), names(timing)))
  }
  list(claims = claims, timing = timing)
}


.rft_edge_support <- function(claims, theory_names, silent, exposure,
                              outcome) {
  key <- paste(claims$source, claims$target, sep = "\r")
  edges <- unique(claims[, c("source", "target")])
  edges_key <- paste(edges$source, edges$target, sep = "\r")
  asserted <- character(nrow(edges))
  denied <- character(nrow(edges))
  rule <- character(nrow(edges))
  for (i in seq_len(nrow(edges))) {
    on_edge <- claims[key == edges_key[[i]], , drop = FALSE]
    yes <- on_edge$theory[on_edge$status == "causal"]
    no <- on_edge$theory[on_edge$status == "non-causal"]
    if (identical(silent, "non-causal")) {
      no <- union(no, setdiff(theory_names, on_edge$theory))
    }
    if (identical(silent, "open")) {
      # a theory that claims the reverse edge B -> A denies A -> B
      rev_key <- paste(edges$target[[i]], edges$source[[i]], sep = "\r")
      rev <- claims[key == rev_key & claims$status == "causal", , drop = FALSE]
      no <- union(no, setdiff(rev$theory, on_edge$theory))
    }
    no <- intersect(theory_names, no)
    yes <- intersect(theory_names, yes)
    asserted[[i]] <- paste(yes, collapse = ", ")
    denied[[i]] <- paste(no, collapse = ", ")
    # Under silent = "open" a theory that does not mention the edge makes no
    # claim, so the edge is fixed only if every theory asserts it.
    silent_on <- if (identical(silent, "open"))
      setdiff(theory_names, c(yes, no)) else character(0)
    rule[[i]] <- if (!length(yes)) "forbid" else
      if (length(no) || length(silent_on)) "allow" else "require"
  }
  out <- data.frame(source = edges$source, target = edges$target,
                    asserted_by = asserted, denied_by = denied, rule = rule,
                    stringsAsFactors = FALSE)
  focal <- out$source == exposure & out$target == outcome
  out$rule[focal] <- "require"
  out <- out[order(match(out$rule, c("require", "allow", "forbid")),
                   out$source, out$target), , drop = FALSE]
  rownames(out) <- NULL
  out
}


# The focal exposure -> outcome edge is forced to "require"; warn about the
# theories that deny it (explicitly as "non-causal",
# or by claiming the reverse edge under silent = "open").
.rft_warn_focal <- function(claims, theory_names, silent, exposure, outcome) {
  denied <- vapply(theory_names, function(th) {
    cl <- claims[claims$theory == th, , drop = FALSE]
    on <- cl$source == exposure & cl$target == outcome
    if (any(on)) return(any(cl$status[on] == "non-causal"))
    any(cl$source == outcome & cl$target == exposure & cl$status == "causal")
  }, logical(1))
  if (any(denied)) {
    warning("Theory ", paste0("'", theory_names[denied], "'", collapse = ", "),
            " denies the focal edge ", exposure, " -> ", outcome,
            ", which is fixed as causal in every model; the theory's own ",
            "region is not in the multiverse.", call. = FALSE)
  }
  invisible(NULL)
}


# A claimed edge whose source can never come before its target cannot be in
# any model. For a required edge that empties the multiverse, so stop with a
# message naming the edge; for a disputed edge, warn.
.rft_check_timing <- function(support, nodes, timing, timing_options,
                              node_names, respect_timing) {
  if (!respect_timing) return(invisible(NULL))
  base <- if (is.data.frame(nodes)) as.integer(nodes$timing) else
    if (is.null(timing)) rep(NA_integer_, length(node_names)) else
      as.integer(timing)
  opts <- stats::setNames(as.list(base), node_names)
  for (nm in names(timing_options)) opts[[nm]] <- as.integer(timing_options[[nm]])
  possible <- vapply(seq_len(nrow(support)), function(i) {
    s <- opts[[support$source[[i]]]]
    t <- opts[[support$target[[i]]]]
    if (anyNA(s) || anyNA(t)) return(TRUE)
    any(outer(s, t, "<"))
  }, logical(1))
  label <- paste(support$source, "->", support$target)
  bad_req <- !possible & support$rule == "require"
  if (any(bad_req)) {
    stop("Required edge(s) cannot be ordered in time (the source never ",
         "comes before the target): ", paste(label[bad_req], collapse = ", "),
         ". Change the timing or the theories.", call. = FALSE)
  }
  bad_allow <- !possible & support$rule == "allow"
  if (any(bad_allow)) {
    warning("Disputed edge(s) are impossible under the timing and are left ",
            "out: ", paste(label[bad_allow], collapse = ", "), call. = FALSE)
  }
  invisible(NULL)
}
