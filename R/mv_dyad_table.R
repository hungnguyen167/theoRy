# Brute-force inspection of model pairs, independent of the class route:
# profiles by explicit completion enumeration (no recursion, no ancestral
# cache), the adjustment-set routine of dagitty when it is installed (otherwise
# the native one), similarity by a plain loop over the components (spec 4.2).

.bf_graph_string <- function(nodes, from, to, dir) .dagitty_string(nodes, from, to, dir)

# valid completions of a model as a list of status vectors (1/2 only)
.bf_completions <- function(info) {
  u <- which(info$st == 0L)
  if (!length(u)) return(list(info$st))
  grid <- as.matrix(expand.grid(rep(list(c(1L, 2L)), length(u))))
  out <- list()
  for (r in seq_len(nrow(grid))) {
    st <- info$st
    st[u] <- grid[r, ]
    ok <- TRUE
    for (e in which(st == 1L & info$dir == "->")) {
      if (!(info$time[[info$from[e]]] < info$time[[info$to[e]]])) ok <- FALSE
    }
    if (ok) out[[length(out) + 1L]] <- st
  }
  out
}

.bf_resolved <- function(info, st, X, Y, memo, use_dagitty) {
  keep <- st == 1L
  from <- info$from[keep]; to <- info$to[keep]; dir <- info$dir[keep]
  gs <- paste(info$nodes, collapse = ",")
  gs <- paste(gs, paste(from, dir, to, collapse = ";"), sep = "#")
  if (exists(gs, envir = memo, inherits = FALSE)) return(get(gs, envir = memo, inherits = FALSE))
  if (use_dagitty) {
    g <- dagitty::dagitty(.bf_graph_string(info$nodes, from, to, dir))
    sets <- dagitty::adjustmentSets(g, X, Y, type = "minimal", effect = "total")
    mas <- unique(vapply(unclass(sets), function(z) {
      paste(sort(as.character(unlist(z)), method = "radix"), collapse = ",")
    }, ""))
    direct <- dir == "->" & from == X & to == Y
    ident <- FALSE
    if (any(direct)) {
      g2 <- dagitty::dagitty(.bf_graph_string(info$nodes, from[!direct], to[!direct], dir[!direct]))
      ident <- isTRUE(dagitty::dseparated(g2, X, Y, setdiff(info$nodes, c(X, Y))))
    }
  } else {
    mas <- .split_mas_key(.native_mas_key(info$nodes, from, to, dir, X, Y))
    ident <- isTRUE(.native_identified(info$nodes, from, to, dir, X, Y))
  }
  r <- list(mas = mas, ident = ident)
  assign(gs, r, envir = memo)
  r
}

# profile of every model listed in `rows` (explicit multiverse): MAS meet over
# the completions, identified in all of them, node set Z
.bf_profiles <- function(mv, rows, use_dagitty) {
  X <- mv$exposure; Y <- mv$outcome
  memo <- new.env(parent = emptyenv())
  lapply(rows, function(i) {
    nd <- mv$nodes[mv$present[i, ]]
    ap <- which(!is.na(mv$status[i, ]))
    info <- list(nodes = nd, time = setNames(as.integer(mv$timing[i, nd]), nd),
                 from = mv$edges$source[ap], to = mv$edges$target[ap],
                 dir = mv$edges$direction[ap], st = as.integer(mv$status[i, ap]))
    rs <- lapply(.bf_completions(info), function(st) .bf_resolved(info, st, X, Y, memo, use_dagitty))
    list(mas = Reduce(intersect, lapply(rs, `[[`, "mas")),
         ident = all(vapply(rs, `[[`, NA, "ident")),
         z = paste(sort(setdiff(nd, c(X, Y)), method = "radix"), collapse = ","))
  })
}

# shared and union claim counts of two models (rows i, j of the matrices)
.bf_pair <- function(mv, i, j) {
  shared <- 0L; uni <- 0L
  for (v in seq_along(mv$nodes)) {
    pa <- mv$present[i, v]; pb <- mv$present[j, v]
    if (pa && pb) {
      if (mv$timing[i, v] == mv$timing[j, v]) { shared <- shared + 1L; uni <- uni + 1L } else uni <- uni + 2L
    } else if (pa || pb) uni <- uni + 1L
  }
  for (e in seq_len(nrow(mv$edges))) {
    sa <- mv$status[i, e]; sb <- mv$status[j, e]
    if (is.na(sa) && is.na(sb)) next
    if (is.na(sa) || is.na(sb)) { uni <- uni + 1L; next }
    if (sa == 0L && sb == 0L) next
    if (sa == 0L || sb == 0L) { uni <- uni + 1L; next }
    if (sa == sb) { shared <- shared + 1L; uni <- uni + 1L } else uni <- uni + 2L
  }
  c(shared = shared, union = uni)
}

#' Every ordered pair of models, for inspection
#'
#' Brute-force table of all ordered pairs of distinct models with their
#' structural similarity and the two causal compatibility indicators. It is
#' meant for inspecting small multiverses and for checking the class-based
#' computations of [compatibility()] against a plain enumeration; it has
#' \eqn{N (N - 1)} rows, so `max_models` guards against large inputs.
#'
#' Each model's profile is computed by enumerating its valid completions (every
#' unknown edge set to causal, where timing allows, or non-causal): the model's
#' minimal adjustment sets (MAS) are those common to all completions, and the
#' model is identified if all completions are. Adjustment sets come from
#' `dagitty` when that package is installed and from the package's own routine
#' otherwise.
#'
#' @param mv A `theory_multiverse` with model matrices (exact mode).
#' @param max_models Error if the multiverse has more models than this.
#'
#' @return A [data.table::data.table] with one row per ordered pair: `ego`,
#'   `alter` (model ids), `similarity`, `shared` and `union` (number of claims
#'   shared and in the union; the similarity is their ratio), `mas_compatible`
#'   (the two models share a minimal adjustment set) and `identified_compatible`
#'   (both are identified and use the same set of adjustment variables).
#'
#' @seealso [compare_models()] for one pair, [compatibility()] for the
#'   aggregate rates.
#'
#' @examples
#' reg <- build_component_registry(c("X", "M", "Y"), timing = c(1, 2, 3),
#'                                 exposure = "X", outcome = "Y")
#' mv <- exclude_models(build_multiverse(reg), 5:9)
#' dyad_table(mv)
#'
#' @export
dyad_table <- function(mv, max_models = 300) {
  .check_mv(mv)
  if (!is.numeric(max_models) || length(max_models) != 1L || is.na(max_models) || max_models < 2) {
    stop("max_models must be a number >= 2.", call. = FALSE)
  }
  if (identical(mv[["mode"]], "sampled") || identical(mv[["mode"]], "symbolic")) {
    stop("dyad_table() needs a multiverse in \"exact\" mode.", call. = FALSE)
  }
  .mv_need_matrices(mv, "dyad_table()")
  N <- nrow(mv$present)
  if (N > max_models) {
    stop("dyad_table() lists all ", format(N * (N - 1), scientific = FALSE), " ordered pairs of ",
         format(N, scientific = FALSE), " models; raise max_models (now ", format(max_models),
         ") to proceed, or use compatibility().", call. = FALSE)
  }
  prof <- .bf_profiles(mv, seq_len(N), requireNamespace("dagitty", quietly = TRUE))
  out <- vector("list", N * (N - 1L))
  n <- 0L
  for (i in seq_len(N)) for (j in seq_len(N)) {
    if (i == j) next
    cn <- .bf_pair(mv, i, j)
    n <- n + 1L
    out[[n]] <- data.table(
      ego = mv$model_ids[i], alter = mv$model_ids[j],
      similarity = if (cn[["union"]] == 0L) 1 else cn[["shared"]] / cn[["union"]],
      shared = cn[["shared"]], union = cn[["union"]],
      mas_compatible = length(intersect(prof[[i]]$mas, prof[[j]]$mas)) > 0L,
      identified_compatible = prof[[i]]$ident && prof[[j]]$ident && identical(prof[[i]]$z, prof[[j]]$z))
  }
  if (!n) {
    return(data.table(ego = character(), alter = character(), similarity = numeric(),
                      shared = integer(), union = integer(), mas_compatible = logical(),
                      identified_compatible = logical()))
  }
  rbindlist(out)
}
