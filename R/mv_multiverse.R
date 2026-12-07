# Multiverse object (S3 class "theory_multiverse"); see docs/internal/0312-phase2-plan.md
# and spec section 1. Internal in Phase 2: nothing here is exported.

# Validate a registry; returns list(reg, nd, ed, nodes).
.mv_parse_registry <- function(registry, exposure, outcome) {
  reg <- as.data.table(as.data.frame(registry, stringsAsFactors = FALSE))
  need <- c("comp_id", "type", "source", "target", "direction", "fixed_status")
  miss <- setdiff(need, names(reg))
  if (length(miss)) stop("registry lacks column(s): ", paste(miss, collapse = ", "), call. = FALSE)
  reg[, `:=`(comp_id = as.character(comp_id), type = as.character(type),
             source = as.character(source), target = as.character(target),
             direction = as.character(direction),
             fixed_status = as.character(fixed_status))]
  if (anyDuplicated(reg$comp_id)) stop("registry comp_id values must be unique.", call. = FALSE)
  reg[, fixed := !is.na(fixed_status) & nzchar(fixed_status)]
  if (!all(reg$type %in% c("node", "edge"))) stop("registry type must be 'node' or 'edge'.", call. = FALSE)

  nd <- reg[type == "node"]
  nodes <- nd$source
  if (anyNA(nodes) || anyDuplicated(nodes)) stop("node names must be unique and non-missing.", call. = FALSE)
  badn <- nodes[!grepl("^[A-Za-z][A-Za-z0-9_.]*$", nodes)]
  if (length(badn)) {
    stop("node names must match ^[A-Za-z][A-Za-z0-9_.]*$; invalid: ",
         paste0("'", badn, "'", collapse = ", "), ".", call. = FALSE)
  }
  if (!is.character(exposure) || length(exposure) != 1L || !exposure %in% nodes ||
      !is.character(outcome) || length(outcome) != 1L || !outcome %in% nodes ||
      identical(exposure, outcome)) {
    stop("exposure and outcome must be two distinct node names.", call. = FALSE)
  }
  ed <- reg[type == "edge", .(comp_id, source, target, direction, fixed)]
  if (!all(ed$direction %in% c("->", "<->"))) stop("edge direction must be '->' or '<->'.", call. = FALSE)
  if (!all(ed$source %in% nodes & ed$target %in% nodes)) stop("edge endpoints must be registry nodes.", call. = FALSE)
  ekey <- ifelse(ed$direction == "->", paste(ed$source, ed$target, sep = "\r"),
                 paste(pmin(ed$source, ed$target), pmax(ed$source, ed$target), sep = "\r"))
  dupe <- anyDuplicated(paste(ed$direction, ekey, sep = "\n"))
  if (dupe) {
    stop("duplicate edge in registry: ", ed$source[dupe], " ", ed$direction[dupe], " ",
         ed$target[dupe], ".", call. = FALSE)
  }
  if (!any(ed$direction == "->" & ed$source == exposure & ed$target == outcome & ed$fixed)) {
    stop("registry must contain the fixed directed edge exposure -> outcome (", exposure,
         " -> ", outcome, ", spec 1.1).", call. = FALSE)
  }

  list(reg = reg, nd = nd, ed = ed, nodes = nodes)
}

#' Build a multiverse object from a registry and long model records
#'
#' Validates the collection (spec 1.2 rules 1-3 are errors, rule 4 is
#' normalised and counted in attribute `n_normalised`).
#'
#' @param registry data.frame with `comp_id, type, source, target, direction,
#'   fixed_status`.
#' @param records data.frame `model_id, comp_id, status, timing`.
#' @param exposure,outcome node names.
#' @return An object of class `theory_multiverse`.
#' @noRd
new_multiverse <- function(registry, records, exposure, outcome) {
  pr <- .mv_parse_registry(registry, exposure, outcome)
  reg <- pr$reg; nd <- pr$nd; ed <- pr$ed; nodes <- pr$nodes
  rec <- as.data.table(as.data.frame(records, stringsAsFactors = FALSE))
  miss <- setdiff(c("model_id", "comp_id", "status", "timing"), names(rec))
  if (length(miss)) stop("records lack column(s): ", paste(miss, collapse = ", "), call. = FALSE)
  rec[, `:=`(model_id = as.character(model_id), comp_id = as.character(comp_id),
             status = as.character(status), timing = suppressWarnings(as.integer(timing)))]
  if (anyNA(rec$model_id)) stop("records contain a missing model_id.", call. = FALSE)
  if (!all(rec$comp_id %in% reg$comp_id)) stop("records refer to unknown comp_id.", call. = FALSE)
  if (anyDuplicated(rec[, .(model_id, comp_id)])) stop("duplicate (model_id, comp_id) records.", call. = FALSE)
  model_ids <- unique(rec$model_id)
  N <- length(model_ids)
  V <- length(nodes)
  E <- nrow(ed)

  present <- matrix(FALSE, N, V, dimnames = list(model_ids, nodes))
  timing <- matrix(NA_integer_, N, V, dimnames = list(model_ids, nodes))
  nr <- rec[comp_id %in% nd$comp_id]
  if (nrow(nr)) {
    ri <- match(nr$model_id, model_ids)
    ci <- match(nr$comp_id, nd$comp_id)
    st <- nr$status
    if (!all(st %in% c("present", "absent"))) stop("node status must be 'present' or 'absent'.", call. = FALSE)
    on <- st == "present"
    if (any(on & is.na(nr$timing))) stop("every present node needs a timing.", call. = FALSE)
    present[cbind(ri[on], ci[on])] <- TRUE
    timing[cbind(ri[on], ci[on])] <- nr$timing[on]
  }
  if (!all(present[, exposure]) || !all(present[, outcome])) {
    stop("exposure and outcome must be present in every model.", call. = FALSE)
  }

  if (any(timing[, exposure] >= timing[, outcome])) {
    stop("exposure time must be before outcome time in every model (model ",
         model_ids[which(timing[, exposure] >= timing[, outcome])[1]], ").", call. = FALSE)
  }

  code <- c(causal = 1L, present = 1L, unknown = 0L, `non-causal` = 2L, absent = 2L)
  status <- matrix(NA_integer_, N, E, dimnames = list(model_ids, ed$comp_id))
  er <- rec[comp_id %in% ed$comp_id]
  if (nrow(er)) {
    ri <- match(er$model_id, model_ids)
    ci <- match(er$comp_id, ed$comp_id)
    cd <- unname(code[er$status])
    if (anyNA(cd)) stop("unknown edge status value: ", paste(unique(er$status[is.na(cd)]), collapse = ", "), call. = FALSE)
    if (any(cd == 0L & ed$direction[ci] == "<->")) stop("bidirected edges cannot be unknown.", call. = FALSE)
    status[cbind(ri, ci)] <- cd
    applicable0 <- present[cbind(ri, match(ed$source[ci], nodes))] &
      present[cbind(ri, match(ed$target[ci], nodes))]
    status[cbind(ri, ci)[!applicable0, , drop = FALSE]] <- NA_integer_
  }
  n_norm <- 0L
  for (k in seq_len(E)) {
    s <- match(ed$source[k], nodes)
    t <- match(ed$target[k], nodes)
    app <- present[, s] & present[, t]
    sk <- status[, k]
    if (any(app & is.na(sk))) {
      stop("missing status for applicable edge ", ed$comp_id[k], " in model ",
           model_ids[which(app & is.na(sk))[1]], ".", call. = FALSE)
    }
    if (ed$fixed[k]) {   # rule 1
      bad <- which(!app | (!is.na(sk) & sk != 1L))
      if (length(bad)) stop("fixed edge ", ed$comp_id[k], " is not applicable and causal in model ",
                            model_ids[bad[1]], " (rule 1).", call. = FALSE)
    }
    if (ed$direction[k] == "->") {
      back <- app & timing[, s] >= timing[, t]
      back[is.na(back)] <- FALSE
      bad <- which(back & sk == 1L)   # rule 2 (implies 3)
      if (length(bad)) stop("causal edge ", ed$comp_id[k], " runs against time in model ",
                            model_ids[bad[1]], " (rule 2).", call. = FALSE)
      fix <- which(back & sk == 0L)   # rule 4
      if (length(fix)) {
        status[fix, k] <- 2L
        n_norm <- n_norm + length(fix)
      }
    }
  }
  out <- list(components = reg, nodes = nodes, node_ids = nd$comp_id, edges = ed,
              model_ids = model_ids, present = present, timing = timing,
              status = status, exposure = exposure, outcome = outcome)
  out$kind <- "explicit"
  out$n_models <- N
  class(out) <- "theory_multiverse"
  attr(out, "n_normalised") <- n_norm
  out
}

# Number of models (works for objects without matrices).
.mv_n <- function(mv) if (!is.null(mv$present)) nrow(mv$present) else mv$n_models

# The matrices are needed by the R backend and by materialised accessors.
.mv_need_matrices <- function(mv, what = "this operation") {
  if (is.null(mv$present)) {
    stop(what, " needs the model matrices; the multiverse was not materialised ",
         "(build with representation = \"explicit\" or raise materialize_limit).", call. = FALSE)
  }
  invisible(mv)
}

#' Remove models from a collection (user exclusions)
#'
#' Excluded models stay computable as auxiliary completions / siblings but are
#' not counted. `ids_or_index`: character model ids or numeric positions among
#' the current members. Model ids of the remaining models do not change.
#' @noRd
.mv_exclude <- function(mv, ids_or_index) {
  if (identical(mv[["mode"]], "sampled")) {
    stop("exclusions must be applied before sampling (.mv_sample() on the excluded product).", call. = FALSE)
  }
  if (identical(mv[["mode"]], "symbolic")) {
    stop("exclusions are not supported in symbolic mode.", call. = FALSE)
  }
  N <- .mv_n(mv)
  if (is.character(ids_or_index)) {
    .mv_need_matrices(mv, "Excluding by model id")
    pos <- match(ids_or_index, mv$model_ids)
    if (anyNA(pos)) stop("unknown model id: ", ids_or_index[which(is.na(pos))[1]], call. = FALSE)
  } else {
    pos <- as.numeric(ids_or_index)
    if (anyNA(pos) || any(pos < 1 | pos > N | pos != round(pos))) {
      stop("model positions must be integers in 1..", N, call. = FALSE)
    }
  }
  pos <- sort(unique(pos))
  if (!length(pos)) return(mv)
  if (identical(mv$kind, "product")) {
    g <- pos - 1                       # 0-based member position -> 0-based global position
    for (e in sort(mv$excluded)) g <- g + as.numeric(e - 1 <= g)
    mv$excluded <- sort(c(mv$excluded, g + 1))
  }
  if (!is.null(mv$present)) {
    keep <- rep(TRUE, nrow(mv$present)); keep[pos] <- FALSE
    mv$model_ids <- mv$model_ids[keep]
    mv$present <- mv$present[keep, , drop = FALSE]
    mv$timing <- mv$timing[keep, , drop = FALSE]
    mv$status <- mv$status[keep, , drop = FALSE]
  }
  mv$n_models <- N - length(pos)
  mv
}
