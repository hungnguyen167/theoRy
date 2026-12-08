# Public constructors, accessors and S3 methods of the "theory_multiverse" class.

# Backend of the exported functions. "native" (C++ engine) is the only backend
# users see; "r" is the pure-R reference implementation (needs dagitty), kept for
# the test suite: options(theoRy.backend = "r").
.mv_backend <- function() {
  b <- getOption("theoRy.backend", "native")
  if (!is.character(b) || length(b) != 1L || !b %in% c("native", "r")) {
    stop("option theoRy.backend must be \"native\" or \"r\".", call. = FALSE)
  }
  if (b == "r" && !requireNamespace("dagitty", quietly = TRUE)) {
    stop("the reference backend needs the 'dagitty' package.", call. = FALSE)
  }
  b
}

.check_mv <- function(mv, arg = "mv") {
  if (!inherits(mv, "theory_multiverse")) {
    stop(arg, " must be a theory_multiverse (see build_multiverse() and as_multiverse()).",
         call. = FALSE)
  }
  invisible(mv)
}

.check_flag <- function(x, nm) {
  if (!is.logical(x) || length(x) != 1L || is.na(x)) stop(nm, " must be TRUE or FALSE.", call. = FALSE)
  x
}

#' Build a multiverse from model records
#'
#' Turns a registry and a table of model records into a multiverse, for
#' collections that were written or edited by hand (for example the models of
#' [multiverse_models()] with some rows changed or removed). The collection is
#' validated against the registry: the fixed edges must be causal in every
#' model, exposure and outcome must be present, exposure must precede outcome,
#' a causal edge cannot run against time, and every applicable edge needs a
#' status. A directed edge marked `"unknown"` that cannot be causal because of
#' timing is changed to `"non-causal"`; the number of such changes is stored in
#' the attribute `n_normalised`.
#'
#' @param registry A registry from [build_component_registry()].
#' @param records A data frame in long form with one row per model and
#'   component: `model_id`, `comp_id` (a registry component), `status` and
#'   `timing`. Nodes have status `"present"` (with a `timing`) or `"absent"`
#'   (absent nodes may be left out); directed edges `"causal"`, `"unknown"` or
#'   `"non-causal"`; bidirected edges `"present"` or `"absent"`. Edges whose
#'   endpoints are not both present may be left out. Further columns are
#'   ignored; `timing` may be missing for edge rows (or entirely, if no node
#'   is present).
#' @param exposure,outcome Names of the exposure and outcome nodes. Default:
#'   the ones stored in the registry.
#'
#' @return An object of class `"theory_multiverse"` (see [build_multiverse()]).
#'
#' @seealso [multiverse_models()], [exclude_models()].
#'
#' @examples
#' reg <- build_component_registry(c("X", "M", "Y"), timing = c(1, 2, 3),
#'                                 exposure = "X", outcome = "Y")
#' mv <- build_multiverse(reg)
#' recs <- multiverse_models(mv)
#' # keep the first five models
#' keep <- unique(recs$model_id)[1:5]
#' mv5 <- as_multiverse(reg, recs[recs$model_id %in% keep, ])
#' length(mv5)
#'
#' @export
as_multiverse <- function(registry, records, exposure = attr(registry, "exposure"),
                          outcome = attr(registry, "outcome")) {
  if (!is.data.frame(registry)) stop("registry must be a data frame (see build_component_registry()).", call. = FALSE)
  if (!is.data.frame(records)) stop("records must be a data frame.", call. = FALSE)
  if (is.null(exposure) || is.null(outcome)) {
    stop("exposure and outcome must be given (the registry has no such attributes).", call. = FALSE)
  }
  records <- as.data.frame(records, stringsAsFactors = FALSE)
  if (!"timing" %in% names(records)) records$timing <- NA_integer_
  miss <- setdiff(c("model_id", "comp_id", "status"), names(records))
  if (length(miss)) {
    stop("records lack column(s): ", paste(miss, collapse = ", "), ".", call. = FALSE)
  }
  new_multiverse(registry, records[, c("model_id", "comp_id", "status", "timing")],
                 exposure, outcome)
}

#' Remove models from a multiverse
#'
#' Drops models by id or by position. The ids of the remaining models do not
#' change. Excluded models are not counted by [compatibility()] or
#' [find_crux()]. A multiverse with matrices can be pruned by id or position;
#' one that was not materialised (see `representation` in
#' [build_multiverse()]) only by position, counted in the order of the
#' collection. Exclusions must be applied before sampling and are not
#' available in symbolic mode.
#'
#' @param mv A `theory_multiverse` in `"exact"` mode.
#' @param models Model ids (character) or positions (numeric) among the
#'   current models.
#'
#' @return The multiverse without those models.
#'
#' @examples
#' reg <- build_component_registry(c("X", "M", "Y"), timing = c(1, 2, 3),
#'                                 exposure = "X", outcome = "Y")
#' mv <- build_multiverse(reg)
#' length(exclude_models(mv, c("M0001", "M0002")))
#' length(exclude_models(mv, 1:5))
#'
#' @export
exclude_models <- function(mv, models) {
  .check_mv(mv)
  if (!(is.character(models) || is.numeric(models)) || !length(models) || anyNA(models)) {
    stop("models must be a non-empty character vector of model ids or a numeric vector of positions.",
         call. = FALSE)
  }
  out <- .mv_exclude(mv, models)
  if (.mv_n(out) < 1) stop("at least one model must remain.", call. = FALSE)
  out
}

#' Models of a multiverse as a table
#'
#' Lists every model with its components in long form: one row per model and
#' component that applies in the model (present nodes and edges whose end points
#' are both present). The result can be edited and passed back to
#' [as_multiverse()].
#'
#' @param mv A `theory_multiverse` with model matrices (not sampled or
#'   symbolic).
#' @param max_models Error if the multiverse has more models than this (the
#'   table has one row per model and component).
#'
#' @return A [data.table::data.table] with columns `model_id`, `comp_id`,
#'   `type` (`"node"` or `"edge"`), `source`, `target`, `direction`, `status`
#'   (nodes: `"present"`; directed edges: `"causal"`, `"unknown"`,
#'   `"non-causal"`; bidirected edges: `"present"`, `"absent"`) and `timing`
#'   (nodes only).
#'
#' @examples
#' reg <- build_component_registry(c("X", "M", "Y"), timing = c(1, 2, 3),
#'                                 exposure = "X", outcome = "Y")
#' mv <- build_multiverse(reg)
#' head(multiverse_models(mv))
#'
#' @export
multiverse_models <- function(mv, max_models = 1e4) {
  .check_mv(mv)
  if (!is.numeric(max_models) || length(max_models) != 1L || is.na(max_models) || max_models < 1) {
    stop("max_models must be a positive number.", call. = FALSE)
  }
  if (identical(mv[["mode"]], "sampled") || identical(mv[["mode"]], "symbolic")) {
    stop("multiverse_models() needs a multiverse in \"exact\" mode.", call. = FALSE)
  }
  .mv_need_matrices(mv, "multiverse_models()")
  N <- nrow(mv$present)
  if (N > max_models) {
    stop("the multiverse has ", format(N, scientific = FALSE), " models, more than max_models = ",
         format(max_models, scientific = FALSE), "; raise max_models.", call. = FALSE)
  }
  nodes <- mv$nodes; ed <- mv$edges
  V <- length(nodes); E <- nrow(ed)
  ids <- mv$model_ids
  nr <- which(mv$present, arr.ind = TRUE)               # row, col; column-major
  nr <- nr[order(nr[, 1L], nr[, 2L]), , drop = FALSE]
  nd <- data.table(model_id = ids[nr[, 1L]], comp_id = mv$node_ids[nr[, 2L]], type = "node",
                   source = nodes[nr[, 2L]], target = NA_character_, direction = NA_character_,
                   status = "present", timing = mv$timing[nr])
  er <- which(!is.na(mv$status), arr.ind = TRUE)
  er <- er[order(er[, 1L], er[, 2L]), , drop = FALSE]
  code <- mv$status[er]
  dirc <- ed$direction[er[, 2L]]
  lab <- ifelse(dirc == "->", c("unknown", "causal", "non-causal")[code + 1L],
                c("unknown", "present", "absent")[code + 1L])
  edt <- data.table(model_id = ids[er[, 1L]], comp_id = ed$comp_id[er[, 2L]], type = "edge",
                    source = ed$source[er[, 2L]], target = ed$target[er[, 2L]], direction = dirc,
                    status = lab, timing = NA_integer_)
  out <- rbindlist(list(nd, edt))
  out[, mid := match(model_id, ids)]
  out[, cid := match(comp_id, mv$components$comp_id)]
  setorder(out, mid, cid)
  out[, c("mid", "cid") := NULL]
  out[]
}

# S3 methods -------------------------------------------------------------

#' Methods for theory_multiverse objects
#'
#' `length()` is the number of models. `print()` gives a one-screen
#' description, `summary()` adds the nodes, the edges and, per edge, how many
#' models assign each status (see [component_disagreement()]); `format()`
#' returns the one-line description.
#'
#' @param x,object A `theory_multiverse`.
#' @param ... Not used.
#'
#' @return `length()`: the number of models (a number, also for symbolic
#'   multiverses with more than \eqn{2^{53}} models, where it is approximate).
#'   `print()` returns `x` invisibly; `summary()` an object of class
#'   `"summary.theory_multiverse"`; `format()` a string.
#'
#' @examples
#' reg <- build_component_registry(c("X", "M", "Y"), timing = c(1, 2, 3),
#'                                 exposure = "X", outcome = "Y")
#' mv <- build_multiverse(reg)
#' length(mv)
#' format(mv)
#' mv
#' summary(mv)
#'
#' @name theory_multiverse-methods
NULL

#' @rdname theory_multiverse-methods
#' @export
length.theory_multiverse <- function(x) {
  n <- .mv_n(x)
  if (is.null(n)) 0L else if (n <= .Machine$integer.max) as.integer(n) else as.numeric(n)
}

#' @rdname theory_multiverse-methods
#' @export
format.theory_multiverse <- function(x, ...) {
  mode <- x[["mode"]]
  n <- if (identical(mode, "symbolic")) x$n_models_exact else .mv_n(x)
  nn <- .fmt_n(n)
  kind <- if (identical(mode, "sampled")) paste0("sampled: ", format(x$sample$n, big.mark = ","),
                                                  " of ", nn, " models")
          else if (identical(mode, "symbolic")) paste0("symbolic: ", nn, " models")
          else paste0(nn, " models")
  paste0("<theory_multiverse> ", kind, ", ", length(x$nodes), " nodes, ", nrow(x$edges), " edges")
}

#' @rdname theory_multiverse-methods
#' @export
print.theory_multiverse <- function(x, ...) {
  mode <- x[["mode"]]
  cat(format(x), "\n", sep = "")
  cat("  exposure: ", x$exposure, "  outcome: ", x$outcome, "\n", sep = "")
  if (identical(mode, "sampled")) {
    cat("  sample: ", x$sample$n, " draws (", if (x$sample$replace) "with" else "without",
        " replacement), ", length(x$blocks$n), " blocks\n", sep = "")
  } else if (identical(mode, "symbolic")) {
    cat("  counted symbolically (", length(x$blocks$n), " blocks)\n", sep = "")
  } else if (!is.null(x$status)) {
    cat("  partial models: ", sum(rowSums(x$status == 0L, na.rm = TRUE) > 0),
        "  normalised edge states: ", attr(x, "n_normalised") %||% 0L, "\n", sep = "")
  } else {
    cat("  not materialised (", length(x$blocks$n), " blocks)\n", sep = "")
  }
  invisible(x)
}

`%||%` <- function(x, y) if (is.null(x)) y else x

#' @rdname theory_multiverse-methods
#' @export
summary.theory_multiverse <- function(object, ...) {
  ed <- object$edges
  tab <- tryCatch(component_disagreement(object), error = function(e) NULL)
  structure(list(description = format(object), exposure = object$exposure, outcome = object$outcome,
                 nodes = object$nodes, n_edges = nrow(ed), n_fixed_edges = sum(ed$fixed),
                 n_bidirected = sum(ed$direction == "<->"), edge_status = tab),
            class = "summary.theory_multiverse")
}

#' @rdname theory_multiverse-methods
#' @export
print.summary.theory_multiverse <- function(x, ...) {
  cat(x$description, "\n", sep = "")
  cat("Exposure ", x$exposure, ", outcome ", x$outcome, "\n", sep = "")
  cat("Nodes (", length(x$nodes), "): ", paste(x$nodes, collapse = ", "), "\n", sep = "")
  cat("Edges: ", x$n_edges, " (", x$n_fixed_edges, " fixed, ", x$n_bidirected, " bidirected)\n", sep = "")
  if (!is.null(x$edge_status)) {
    cat("\nModels per edge status (share of applicable models):\n")
    d <- as.data.frame(x$edge_status)
    cols <- c("n_causal", "n_unknown", "n_non_causal", "n_present", "n_absent", "n_not_applicable")
    out <- data.frame(edge = paste(d$source, d$direction, d$target), stringsAsFactors = FALSE)
    for (cc in cols) {
      if (!all(is.na(d[[cc]]))) out[[sub("^n_", "", cc)]] <- format(d[[cc]], big.mark = ",", scientific = FALSE, trim = TRUE)
    }
    out$disagreement <- format(round(d$disagreement, 3), nsmall = 3)
    print(out, row.names = FALSE, right = FALSE)
  }
  invisible(x)
}
