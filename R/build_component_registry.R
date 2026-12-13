#' Build a component registry from a causal theory specification
#'
#' Builds a registry (in pure R, no backend required) programmatically from named variables and their positive
#' temporal positions (integer values >= 1). An exposure and outcome are always
#' required; their directed path is fixed as causal in every generated model. Use
#' \code{build_component_registry_interactive()} for a guided alternative.
#'
#' @param nodes A character vector of variable names, or a data frame with
#'   columns \code{name}, \code{timing} (integer >= 1), and optionally
#'   \code{description}.
#' @param timing Integer vector of fixed chronological positions (all values
#'   >= 1) parallel to \code{nodes}. Use \code{NA} for a non-focal node whose
#'   possible positions are supplied by \code{time_points}. Ignored when
#'   \code{nodes} is a data frame.
#' @param descriptions Optional character vector of descriptions parallel to
#'   \code{nodes}. Ignored when \code{nodes} is a data frame.
#' @param respect_timing When \code{TRUE} (default), directed candidates must
#'   be temporally possible.
#' @param include_bidirectional When \code{TRUE}, every unordered pair of
#'   nodes gets a candidate bidirected edge \code{<->} (a possible unobserved
#'   common cause), whatever the nodes' timing, so each model either has it or
#'   not. A bidirected edge is independent of the directed edge between the
#'   same nodes: \code{X -> Y} with \code{X <-> Y} is a causal effect that is
#'   also confounded. Each free pair doubles the number of models (\eqn{n}
#'   nodes give \eqn{n(n-1)/2} pairs). \code{"forbid"} constraints remove
#'   pairs; when \code{FALSE} (default), only explicit \code{<->} constraints
#'   create bidirected edges.
#' @param constraints Optional data frame or list with \code{source},
#'   \code{target}, \code{direction}, and \code{rule}. Directed
#'   and bidirected \code{"require"} edges are fixed causal paths or
#'   confounding pairs, \code{"forbid"} removes a path or pair, and
#'   \code{"allow"} permits a selected candidate. Bidirected edges (possible
#'   unobserved common causes) are generated from explicit \code{<->}
#'   constraints (or for every pair with \code{include_bidirectional = TRUE}), for any pair of nodes and whatever their timing (there is no
#'   timing rule for \code{<->}); \code{"allow"} makes the pair free
#'   (present or absent in each model), \code{"require"} fixes it present.
#'   See also \code{include_bidirectional}.
#'   Alternatively, model an unobserved common cause as an explicit latent node.
#' @param exposure Name of the focal exposure. Must be a node with exactly one
#'   allowed time.
#' @param outcome Name of the focal outcome. Must be a node with exactly one
#'   allowed time later than \code{exposure}.
#' @param time_points Finite integer vector of positions >= 1 available to
#'   non-focal nodes whose \code{timing} is \code{NA}. Required whenever timing
#'   is unspecified.
#' @param timing_options Optional named list of allowed integer positions (all
#'   values >= 1). It overrides \code{timing} for named nodes. Each model
#'   chooses one position from each present node's options.
#' @param optional_nodes Node names that may be absent in subset models.
#'   Exposure, outcome, and endpoints of required paths cannot be optional.
#'
#' @return A registry data frame. It retains \code{exposure}, \code{outcome},
#'   \code{node_timing}, \code{timing_options}, \code{optional_nodes}, and
#'   \code{constraints} attributes for downstream expansion.
#'
#' @examples
#' registry <- build_component_registry(
#'   nodes = c("Education", "Income", "Health"),
#'   timing = c(1, 2, 3),
#'   exposure = "Education",
#'   outcome = "Health"
#' )
#'
#' @export
build_component_registry <- function(nodes,
                                     timing = NULL,
                                     descriptions = NULL,
                                     respect_timing = TRUE,
                                     include_bidirectional = FALSE,
                                     constraints = NULL,
                                     exposure = NULL,
                                     outcome = NULL,
                                     time_points = NULL,
                                     timing_options = NULL,
                                     optional_nodes = character()) {
  spec <- .registry_node_spec(nodes, timing, descriptions)
  node_names <- spec$names

  if (is.null(exposure) || is.null(outcome)) {
    stop("exposure and outcome must both be supplied.", call. = FALSE)
  }
  if (!is.character(exposure) || length(exposure) != 1L ||
      !is.character(outcome) || length(outcome) != 1L ||
      !nzchar(exposure) || !nzchar(outcome)) {
    stop("exposure and outcome must each be one non-empty node name.",
         call. = FALSE)
  }
  if (identical(exposure, outcome)) {
    stop("Exposure and outcome must be distinct nodes.", call. = FALSE)
  }
  if (!exposure %in% node_names || !outcome %in% node_names) {
    stop("Exposure and outcome must be names in nodes.", call. = FALSE)
  }

  option_map <- .registry_timing_options(
    node_names, spec$timing, time_points, timing_options
  )
  if (length(option_map[[exposure]]) != 1L ||
      length(option_map[[outcome]]) != 1L) {
    stop("exposure and outcome must each have exactly one allowed time.",
         call. = FALSE)
  }
  if (option_map[[exposure]][[1]] >= option_map[[outcome]][[1]]) {
    stop("exposure must occur before outcome.", call. = FALSE)
  }

  constraint_list <- .registry_constraints(constraints, node_names)
  focal <- list(
    source = exposure,
    target = outcome,
    direction = "->",
    rule = "require"
  )
  focal_forbidden <- vapply(constraint_list, function(x) {
    identical(x$source, exposure) && identical(x$target, outcome) &&
      identical(x$direction, "->") && identical(x$rule, "forbid")
  }, logical(1))
  if (any(focal_forbidden)) {
    stop("The focal exposure -> outcome path cannot be forbidden.",
         call. = FALSE)
  }
  focal_required <- vapply(constraint_list, function(x) {
    identical(x$source, exposure) && identical(x$target, outcome) &&
      identical(x$direction, "->") && identical(x$rule, "require")
  }, logical(1))
  if (!any(focal_required)) {
    constraint_list <- c(constraint_list, list(focal))
  }

  optional_nodes <- as.character(optional_nodes)
  if (anyNA(optional_nodes) || any(!nzchar(optional_nodes)) ||
      anyDuplicated(optional_nodes)) {
    stop("optional_nodes must contain unique non-empty node names.",
         call. = FALSE)
  }
  unknown_optional <- setdiff(optional_nodes, node_names)
  if (length(unknown_optional)) {
    stop("optional_nodes contains unknown node(s): ",
         paste(unknown_optional, collapse = ", "), call. = FALSE)
  }
  required_endpoints <- unique(unlist(lapply(constraint_list, function(x) {
    if (identical(x$rule, "require")) {
      c(x$source, x$target)
    } else {
      character()
    }
  })))
  blocked_optional <- intersect(optional_nodes, required_endpoints)
  if (length(blocked_optional)) {
    stop("optional_nodes cannot contain exposure, outcome, or endpoints of ",
         "required paths: ", paste(blocked_optional, collapse = ", "),
         call. = FALSE)
  }

  registry <- .registry_generate(
    node_names = node_names,
    descriptions = spec$descriptions,
    option_map = option_map,
    respect_timing = isTRUE(respect_timing),
    include_bidirectional = isTRUE(include_bidirectional),
    constraints = constraint_list,
    exposure = exposure,
    outcome = outcome
  )

  fixed_timing <- vapply(option_map, function(x) {
    if (length(x) == 1L) x[[1]] else NA_integer_
  }, integer(1))
  attr(registry, "node_timing") <- fixed_timing[!is.na(fixed_timing)]
  attr(registry, "timing_options") <- option_map
  attr(registry, "time_points") <- sort(unique(unlist(option_map)))
  attr(registry, "optional_nodes") <- optional_nodes
  attr(registry, "constraints") <- constraint_list
  attr(registry, "exposure") <- exposure
  attr(registry, "outcome") <- outcome
  rownames(registry) <- NULL
  registry
}


#' Build a component registry through a guided questionnaire
#'
#' Collects named variables, a required exposure/outcome pair, positive
#' chronological positions (integers >= 1), theory constraints, required or
#' possible latent confounding, and optional nodes. The answers are validated and
#' delegated to
#' \code{build_component_registry()}, so interactive and programmatic results
#' share the same contract.
#'
#' @param input Function used to collect one answer. Defaults to
#'   \code{readline()} and can be replaced for automated use.
#'
#' @return A component registry data frame.
#'
#' @export
build_component_registry_interactive <- function(input = readline) {
  if (!is.function(input)) {
    stop("input must be a function accepting one prompt string.", call. = FALSE)
  }
  ask <- function(prompt) trimws(as.character(input(prompt)))

  raw_nodes <- ask("Variable names (comma-separated): ")
  nodes <- trimws(strsplit(raw_nodes, ",", fixed = TRUE)[[1]])
  if (!length(nodes) || any(!nzchar(nodes)) || anyDuplicated(nodes)) {
    stop("Enter unique, non-empty comma-separated variable names.", call. = FALSE)
  }
  exposure <- ask("Exposure variable: ")
  outcome <- ask("Outcome variable: ")
  if (!exposure %in% nodes || !outcome %in% nodes || identical(exposure, outcome)) {
    stop("Exposure and outcome must be distinct variables from the node list.",
         call. = FALSE)
  }

  timing_options <- stats::setNames(vector("list", length(nodes)), nodes)
  multi_time_nodes <- character()
  for (name in nodes) {
    values <- .registry_parse_times(ask(paste0("Time for ", name,
                                              " (one integer >= 1; up to two for non-focal nodes): ")))
    if (name %in% c(exposure, outcome) && length(values) != 1L) {
      stop("Exposure and outcome must each have exactly one time.", call. = FALSE)
    }
    if (length(values) > 2L) {
      stop("A variable may have at most two allowed times.", call. = FALSE)
    }
    if (length(values) == 2L) {
      multi_time_nodes <- c(multi_time_nodes, name)
    }
    timing_options[[name]] <- values
  }
  if (length(multi_time_nodes) > 2L) {
    stop("Interactive mode permits two variables with two allowed times.",
         call. = FALSE)
  }

  required_pairs <- .registry_parse_pairs(
    ask("Required directed paths, e.g. (A,B),(B,C), or Enter: "), nodes
  )
  forbidden_pairs <- .registry_parse_pairs(
    ask("Forbidden directed paths, e.g. (A,B), or Enter: "), nodes
  )
  required_confounded_pairs <- .registry_parse_pairs(
    ask("Required unmeasured-confounding pairs, e.g. (A,B),(C,D), or Enter: "),
    nodes
  )
  confounded_pairs <- .registry_parse_pairs(
    ask("Possible unmeasured-confounding pairs, e.g. (A,B), or Enter: "), nodes
  )
  optional_raw <- ask("Variables allowed to be absent, comma-separated, or Enter: ")
  optional_nodes <- if (nzchar(optional_raw)) {
    trimws(strsplit(optional_raw, ",", fixed = TRUE)[[1]])
  } else {
    character()
  }

  constraints <- c(
    lapply(required_pairs, function(pair) {
      list(source = pair[[1]], target = pair[[2]], direction = "->", rule = "require")
    }),
    lapply(forbidden_pairs, function(pair) {
      list(source = pair[[1]], target = pair[[2]], direction = "->", rule = "forbid")
    }),
    lapply(required_confounded_pairs, function(pair) {
      list(source = pair[[1]], target = pair[[2]], direction = "<->", rule = "require")
    }),
    lapply(confounded_pairs, function(pair) {
      list(source = pair[[1]], target = pair[[2]], direction = "<->", rule = "allow")
    })
  )

  cat("\n--- theoRy parameters ---\n")
  cat("Exposure:", exposure, "\nOutcome:", outcome, "\n")
  for (name in nodes) {
    cat(name, ":", paste(timing_options[[name]], collapse = ", "), "\n")
  }
  cat("Required paths:", .registry_format_pairs(required_pairs, " -> "), "\n")
  cat("Forbidden paths:", .registry_format_pairs(forbidden_pairs, " !-> "), "\n")
  cat("Required confounding:",
      .registry_format_pairs(required_confounded_pairs, " <-> "), "\n")
  cat("Possible confounding:", .registry_format_pairs(confounded_pairs, " <-> "), "\n")
  cat("Optional nodes:", if (length(optional_nodes)) {
    paste(optional_nodes, collapse = ", ")
  } else "none", "\n")
  cat("The focal path", exposure, "->", outcome, "will be fixed as causal.\n")
  confirmation <- tolower(ask("Build this registry? [y/N]: "))
  if (!confirmation %in% c("y", "yes")) {
    stop("Registry creation cancelled.", call. = FALSE)
  }

  timing <- vapply(timing_options, function(x) {
    if (length(x) == 1L) x[[1]] else NA_integer_
  }, integer(1))
  build_component_registry(
    nodes = nodes,
    timing = timing,
    timing_options = timing_options,
    constraints = constraints,
    exposure = exposure,
    outcome = outcome,
    optional_nodes = optional_nodes
  )
}


.registry_node_spec <- function(nodes, timing, descriptions) {
  if (is.data.frame(nodes)) {
    if (!"name" %in% names(nodes)) {
      stop("nodes data frame must contain a name column.", call. = FALSE)
    }
    names <- as.character(nodes$name)
    timing <- if ("timing" %in% names(nodes)) nodes$timing else NULL
    descriptions <- if ("description" %in% names(nodes)) nodes$description else NULL
  } else {
    names <- as.character(nodes)
  }
  if (!length(names)) {
    stop("At least one node is required.", call. = FALSE)
  }
  if (anyNA(names) || any(!nzchar(names)) || anyDuplicated(names)) {
    stop("nodes must contain unique, non-empty names.", call. = FALSE)
  }
  if (is.null(timing)) {
    timing <- rep(NA_integer_, length(names))
  }
  all_logical_na <- is.logical(timing) && length(timing) > 0L &&
    all(is.na(timing))
  if (((!is.numeric(timing) || is.complex(timing)) && !all_logical_na) ||
      length(timing) != length(names)) {
    stop("timing must be an integer vector parallel to nodes, with values >= 1; ",
         "NA is allowed for unspecified nodes.",
         call. = FALSE)
  }
  .registry_validate_timing_values(
    timing, "timing", allow_na = TRUE
  )
  if (is.null(descriptions)) {
    descriptions <- rep(NA_character_, length(names))
  }
  if (length(descriptions) != length(names)) {
    stop("descriptions must be parallel to nodes.", call. = FALSE)
  }
  list(
    names = names,
    timing = as.integer(timing),
    descriptions = stats::setNames(as.character(descriptions), names)
  )
}


.registry_timing_options <- function(node_names, timing, time_points, timing_options) {
  if (!is.null(time_points)) {
    if (!is.numeric(time_points) || is.complex(time_points) ||
        !length(time_points)) {
      stop("time_points must be a non-empty integer vector with values >= 1.",
           call. = FALSE)
    }
    .registry_validate_timing_values(time_points, "time_points")
    time_points <- sort(unique(as.integer(time_points)))
  }
  supplied <- stats::setNames(vector("list", length(node_names)), node_names)
  if (!is.null(timing_options)) {
    if (!is.list(timing_options) || is.null(names(timing_options))) {
      stop("timing_options must be a named list.", call. = FALSE)
    }
    unknown <- setdiff(names(timing_options), node_names)
    if (length(unknown)) {
      stop("timing_options contains unknown node(s): ",
           paste(unknown, collapse = ", "), call. = FALSE)
    }
    for (name in names(timing_options)) {
      values <- timing_options[[name]]
      if (!is.numeric(values) || is.complex(values) || !length(values)) {
        stop("timing_options for ", name,
             " must be non-empty integers with values >= 1.", call. = FALSE)
      }
      .registry_validate_timing_values(
        values, paste0("timing_options for ", name)
      )
      supplied[[name]] <- sort(unique(as.integer(values)))
    }
  }
  for (i in seq_along(node_names)) {
    name <- node_names[[i]]
    if (!is.null(supplied[[name]])) {
      next
    }
    if (!is.na(timing[[i]])) {
      supplied[[name]] <- as.integer(timing[[i]])
    } else {
      if (is.null(time_points)) {
        stop("time_points is required when timing is unspecified for ", name,
             ".", call. = FALSE)
      }
      supplied[[name]] <- time_points
    }
  }
  supplied
}


.registry_constraints <- function(constraints, node_names) {
  if (is.null(constraints)) {
    return(list())
  }
  rows <- if (is.data.frame(constraints)) {
    required <- c("source", "target", "direction", "rule")
    missing <- setdiff(required, names(constraints))
    if (length(missing)) {
      stop("constraints is missing column(s): ", paste(missing, collapse = ", "),
           call. = FALSE)
    }
    lapply(seq_len(nrow(constraints)), function(i) as.list(constraints[i, required]))
  } else if (is.list(constraints) && all(c("source", "target") %in% names(constraints))) {
    list(constraints)
  } else if (is.list(constraints)) {
    constraints
  } else {
    stop("constraints must be a data frame or list.", call. = FALSE)
  }
  lapply(rows, function(row) {
    if (!is.list(row) || !all(c("source", "target", "rule") %in% names(row))) {
      stop("Each constraint needs source, target, and rule.", call. = FALSE)
    }
    source <- as.character(row$source)
    target <- as.character(row$target)
    direction <- if (is.null(row$direction)) "->" else as.character(row$direction)
    rule <- as.character(row$rule)
    if (length(source) != 1L || length(target) != 1L ||
        !source %in% node_names || !target %in% node_names || identical(source, target)) {
      stop("Constraints must reference distinct known nodes.", call. = FALSE)
    }
    if (!direction %in% c("->", "<->") || !rule %in% c("allow", "forbid", "require")) {
      stop("Constraint direction must be -> or <-> and rule must be allow, ",
           "forbid, or require.", call. = FALSE)
    }
    if (identical(direction, "<->")) {
      pair <- sort(c(source, target))
      source <- pair[[1]]
      target <- pair[[2]]
    }
    list(source = source, target = target, direction = direction, rule = rule)
  })
}


.registry_validate_timing_values <- function(values, label, allow_na = FALSE) {
  ordinary_na <- is.na(values) & !is.nan(values)
  all_logical_na <- is.logical(values) && length(values) > 0L &&
    all(ordinary_na)
  if ((!is.numeric(values) || is.complex(values)) &&
      !(isTRUE(allow_na) && all_logical_na)) {
    stop(label, " must contain integer values >= 1.", call. = FALSE)
  }

  valid <- ordinary_na & isTRUE(allow_na)
  non_na <- !ordinary_na
  if (any(non_na)) {
    integer_values <- suppressWarnings(as.integer(values[non_na]))
    valid[non_na] <- is.finite(values[non_na]) &
      values[non_na] == floor(values[non_na]) &
      values[non_na] >= 1L &
      !is.na(integer_values) &
      as.numeric(integer_values) == values[non_na]
  }

  if (any(!valid)) {
    stop(label, " must contain integer values >= 1.", call. = FALSE)
  }
  invisible(values)
}


.registry_parse_times <- function(value) {
  pieces <- trimws(strsplit(value, ",", fixed = TRUE)[[1]])
  if (!length(pieces) || any(!grepl("^-?[0-9]+$", pieces))) {
    stop("Times must be one or two comma-separated integers >= 1.",
         call. = FALSE)
  }
  values <- suppressWarnings(as.integer(pieces))
  if (anyNA(values) || any(values < 1L)) {
    stop("Times must be one or two comma-separated integers >= 1.",
         call. = FALSE)
  }
  sort(unique(values))
}


.registry_parse_pairs <- function(value, node_names) {
  if (!nzchar(value)) {
    return(list())
  }
  matches <- regmatches(value, gregexpr("\\([^()]+\\)", value))[[1]]
  if (!length(matches)) {
    stop("Pairs must use the form (A,B),(C,D).", call. = FALSE)
  }
  lapply(matches, function(match) {
    parts <- trimws(strsplit(substr(match, 2L, nchar(match) - 1L), ",", fixed = TRUE)[[1]])
    if (length(parts) != 2L || any(!parts %in% node_names) || identical(parts[[1]], parts[[2]])) {
      stop("Each pair must contain two distinct listed variables.", call. = FALSE)
    }
    parts
  })
}


.registry_format_pairs <- function(pairs, separator) {
  if (!length(pairs)) {
    return("none")
  }
  paste(vapply(pairs, function(pair) paste(pair, collapse = separator), character(1)),
        collapse = ", ")
}


# Code-point (C-locale) ordering, matching Python's str comparison.
.registry_cmp_lt <- function(a, b) {
  identical(order(c(a, b), method = "radix")[[1]], 1L) && !identical(a, b)
}

.registry_cmin <- function(a, b) if (.registry_cmp_lt(b, a)) b else a
.registry_cmax <- function(a, b) if (.registry_cmp_lt(b, a)) a else b

# Pure-R port of ComponentRegistryBuilder.from_nodes (every node carries
# explicit timing options, as the R front end always supplies them).
.registry_generate <- function(node_names, descriptions, option_map,
                               respect_timing, include_bidirectional,
                               constraints, exposure, outcome) {
  key <- function(s, t, d) paste(s, t, d, sep = "\r")
  forbidden <- character()
  required <- list()
  required_keys <- character()
  allowed_dir <- character()
  allowed_bi <- character()

  for (cn in constraints) {
    src <- cn$source
    tgt <- cn$target
    direction <- cn$direction
    if (identical(direction, "<->")) {
      lo <- .registry_cmin(src, tgt)
      tgt <- .registry_cmax(src, tgt)
      src <- lo
    }
    k <- key(src, tgt, direction)
    if (identical(cn$rule, "forbid")) {
      if (k %in% required_keys) {
        stop("Contradictory constraint: ", src, " ", direction, " ", tgt,
             " is both required and forbidden", call. = FALSE)
      }
      forbidden <- union(forbidden, k)
    } else if (identical(cn$rule, "require")) {
      if (k %in% forbidden) {
        stop("Contradictory constraint: ", src, " ", direction, " ", tgt,
             " is both required and forbidden", call. = FALSE)
      }
      if (!k %in% required_keys) {
        required_keys <- c(required_keys, k)
        required[[length(required) + 1L]] <- c(src, tgt, direction)
      }
    } else if (identical(cn$rule, "allow")) {
      if (identical(direction, "->")) {
        allowed_dir <- union(allowed_dir, k)
      } else {
        allowed_bi <- union(allowed_bi, k)
      }
    }
  }
  if (key(exposure, outcome, "->") %in% forbidden) {
    stop("Cannot forbid ", exposure, " -> ", outcome,
         ": exposure -> outcome is fixed as causal", call. = FALSE)
  }

  n <- length(node_names)
  comp <- list(type = character(), source = character(),
               target = character(), direction = character(),
               description = character(), fixed = character())
  add <- function(type, source, target, direction, description, fixed) {
    comp$type[[length(comp$type) + 1L]] <<- type
    comp$source[[length(comp$source) + 1L]] <<- source
    comp$target[[length(comp$target) + 1L]] <<- target
    comp$direction[[length(comp$direction) + 1L]] <<- direction
    comp$description[[length(comp$description) + 1L]] <<- description
    comp$fixed[[length(comp$fixed) + 1L]] <<- fixed
  }

  for (nm in node_names) {
    d <- descriptions[[nm]]
    if (is.na(d) || !nzchar(d)) d <- nm
    add("node", nm, NA_character_, NA_character_, d, NA_character_)
  }

  has_allowed_dir <- length(allowed_dir) > 0L
  for (s in node_names) {
    for (t in node_names) {
      if (identical(s, t)) next
      is_eo <- identical(s, exposure) && identical(t, outcome)
      if (respect_timing &&
          !any(outer(option_map[[s]], option_map[[t]], "<")) && !is_eo) {
        next
      }
      k <- key(s, t, "->")
      if (k %in% forbidden) next
      if (has_allowed_dir && !k %in% allowed_dir && !is_eo) next
      fixed <- if (is_eo || k %in% required_keys) "causal" else NA_character_
      add("edge", s, t, "->", paste(s, "->", t), fixed)
    }
  }

  if (include_bidirectional || length(allowed_bi)) {
    seen <- character()
    for (s in node_names) {
      for (t in node_names) {
        if (identical(s, t)) next
        lo <- .registry_cmin(s, t)
        hi <- .registry_cmax(s, t)
        pk <- paste(lo, hi, sep = "\r")
        if (pk %in% seen) next
        seen <- c(seen, pk)
        k <- key(lo, hi, "<->")
        if (!include_bidirectional && !k %in% allowed_bi) next
        if (k %in% forbidden) next
        fixed <- if (k %in% required_keys) "causal" else NA_character_
        add("edge", lo, hi, "<->", paste(lo, "<->", hi), fixed)
      }
    }
  }

  if (length(required)) {
    ord <- order(vapply(required, `[[`, "", 1L), vapply(required, `[[`, "", 2L),
                 vapply(required, `[[`, "", 3L), method = "radix")
    existing <- paste(comp$source, comp$target, comp$direction, sep = "\r")
    for (req in required[ord]) {
      if (paste(req, collapse = "\r") %in% existing) next
      add("edge", req[[1]], req[[2]], req[[3]],
          paste0(req[[1]], " ", req[[3]], " ", req[[2]], " (required)"),
          "causal")
    }
  }

  data.frame(
    comp_id = sprintf("C%04d", seq_along(comp$type)),
    type = comp$type,
    source = comp$source,
    target = comp$target,
    direction = comp$direction,
    description = comp$description,
    fixed_status = comp$fixed,
    observed = rep(TRUE, length(comp$type)),
    stringsAsFactors = FALSE
  )
}
