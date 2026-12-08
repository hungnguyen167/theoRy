# R side of the C++ multiverse engine (src/mv_engine.cpp; design note in
# docs/internal/0312-phase3-engine.md). All internal.

.mvc_registry <- function(mv) {
  nodes <- mv$nodes
  ed <- mv$edges
  list(V = length(nodes), names = nodes,
       src = match(ed$source, nodes), tgt = match(ed$target, nodes),
       directed = as.integer(ed$direction == "->"), fixed = as.integer(ed$fixed),
       x = match(mv$exposure, nodes), y = match(mv$outcome, nodes))
}

#' Create an engine for a multiverse.
#' @param strategy "auto" (dense for product collections with total closure
#'   size <= dense_limit, otherwise hash), "dense" or "hash".
#' @return external pointer.
#' @noRd
.mvc_new <- function(mv, strategy = c("auto", "dense", "hash"), dense_limit = 5e7) {
  strategy <- match.arg(strategy)
  reg <- .mvc_registry(mv)
  if (reg$V > 64) stop("at most 64 nodes are supported.", call. = FALSE)
  if (identical(mv$kind, "product")) {
    dg <- c(unknown = 0L, causal = 1L, `non-causal` = 2L)
    bd <- c(present = 0L, absent = 1L)
    mvc_new_product_(reg, as.integer(mv$blocks$present), as.integer(mv$blocks$time),
                     nrow(mv$blocks$present), unname(dg[mv$edge_statuses]),
                     unname(bd[mv$bidirected_statuses]), as.numeric(mv$excluded),
                     dense_limit, strategy)
  } else {
    .mv_need_matrices(mv, "The explicit engine")
    mvc_new_explicit_(reg, as.integer(mv$present), as.integer(mv$timing), as.integer(mv$status),
                      nrow(mv$present), dense_limit, strategy)
  }
}

.mvc_n <- function(engine) mvc_n_models_(engine)
.mvc_run <- function(engine) mvc_run_(engine)
.mvc_stats <- function(engine) mvc_stats_(engine)
.mvc_blocks <- function(engine) mvc_blocks_(engine)

#' Class of (block, code) pairs; engine class ids are 0-based. Vectorised.
#' @noRd
.mvc_profile <- function(engine, block, code) mvc_profile_(engine, as.integer(block), as.numeric(code))

#' Class table: one row per engine class (including auxiliary classes, n = 0).
#' @noRd
.mvc_classes <- function(engine, nodes) {
  cl <- mvc_classes_(engine)
  mas_ids <- sort(unique(cl$mas))
  sets <- mvc_mas_(engine, mas_ids)
  keys <- vapply(sets, function(ss) .mas_key(lapply(ss, function(s) nodes[s])), "")
  data.table(class = seq_along(cl$mas) - 1L, mas_id = cl$mas, identified = cl$identified,
             z_key = cl$z, n = cl$n, mas_key = keys[match(cl$mas, mas_ids)])
}

#' MAS collections of the given (0-based) ids as lists of 1-based node index vectors
#' @noRd
.mvc_mas <- function(engine, ids) mvc_mas_(engine, as.integer(ids))

.mvc_sim_sum <- function(mv, engine, method = c("auto", "closed", "exact"), exact_limit = 2e5) {
  method <- match.arg(method)
  N <- mvc_n_models_(engine)
  closed_ok <- identical(mv$kind, "product") && !length(mv$excluded)
  if (method == "auto") method <- if (closed_ok) "closed" else "exact"
  if (method == "closed") {
    if (!closed_ok) stop("the closed form needs a product collection without exclusions.", call. = FALSE)
    return(structure(mvc_sim_closed_(engine, list())[1], method = "closed"))
  }
  if (N > exact_limit) {
    stop("exact similarity over ", format(N, scientific = FALSE), " models exceeds the limit (",
         format(exact_limit, scientific = FALSE), "); sampling is not available yet.", call. = FALSE)
  }
  structure(mvc_sim_exact_(engine), method = "exact")
}

# profile_models, native backend ---------------------------------------------

.profile_models_native <- function(mv, strategy = "auto", dense_limit = 5e7,
                                   materialize_limit = 1e5) {
  engine <- .mvc_new(mv, strategy, dense_limit)
  rn <- .mvc_run(engine)
  class_of0 <- mvc_class_of_(engine)
  ct <- .mvc_classes(engine, mv$nodes)
  first <- unique(class_of0)                      # first-occurrence order
  cl <- ct[match(first, class), ]
  cl[, engine_class := first]
  cl[, class_id := seq_len(.N)]
  class_of <- match(class_of0, first)
  setcolorder(cl, c("class_id", "engine_class", "n", "mas_id", "mas_key", "identified", "z_key"))
  cl[, class := NULL]
  N <- length(class_of)
  models <- NULL
  if (!is.null(mv$model_ids) && N <= materialize_limit) {
    models <- data.table(model_id = mv$model_ids, mas_key = cl$mas_key[class_of],
                         identified = cl$identified[class_of], z_key = cl$z_key[class_of],
                         profile_id = class_of)
  }
  ukeys <- unique(cl$mas_key)
  mid <- cl$mas_id[match(ukeys, cl$mas_key)]
  sets <- .mvc_mas(engine, mid)
  mas <- lapply(sets, function(ss) lapply(ss, function(s) mv$nodes[s]))
  names(mas) <- ukeys
  st <- .mvc_stats(engine)
  list(models = models, mas = mas, classes = cl, class_of = class_of,
       n_auxiliary = as.integer(rn$n_auxiliary),
       n_dagitty_calls = as.integer(st$n_mas_computations),
       n_cache_hits = as.integer(st$n_mas_cache_hits),
       engine = engine, stats = st)
}

.compatibility_native <- function(mv, profiles, metrics) {
  engine <- if (!is.null(profiles$engine)) profiles$engine else .mvc_new(mv)
  N <- .mvc_n(engine)
  if (N != .mv_n(mv)) stop("profiles were computed for a different multiverse.", call. = FALSE)
  nd <- N * (N - 1)
  cc <- if (any(metrics != "similarity")) mvc_compat_(engine) else NULL
  rows <- lapply(metrics, function(m) {
    if (m == "similarity") {
      sm <- .mvc_sim_sum(mv, engine)
      s <- as.numeric(sm)
      return(data.table(metric = m, compatible_dyads = NA_real_, similarity_sum = s,
                        n_dyads = nd, rate = if (nd > 0) s / nd else NA_real_))
    }
    d <- if (m == "mas") cc$mas else cc$identified
    data.table(metric = m, compatible_dyads = d, similarity_sum = NA_real_,
               n_dyads = nd, rate = if (nd > 0) d / nd else NA_real_)
  })
  rbindlist(rows)
}
