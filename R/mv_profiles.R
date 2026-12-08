# Causal profiles: MAS (dagitty, cached by ancestral subgraph, spec Prop. 5),
# identified flag (collider-path condition, spec Prop. 2), partial models by
# the recursion of spec 5.3. All internal.

# C-locale sort (radix) and canonical keys -------------------------------

.csort <- function(x) sort(unique(as.character(x)), method = "radix")

# Elementwise "a > b" in the C locale (radix order), locale independent.
.c_gt <- function(a, b) {
  vapply(seq_along(a), function(i) {
    identical(sort(c(a[i], b[i]), method = "radix")[1L], b[i]) && a[i] != b[i]
  }, NA)
}

.set_key <- function(s) paste0("{", paste(sort(as.character(s), method = "radix"), collapse = ","), "}")

# `sets`: list of character vectors. Empty collection -> "<none>".
.mas_key <- function(sets) {
  if (!length(sets)) return("<none>")
  paste(.csort(vapply(sets, .set_key, "")), collapse = "|")
}

.split_mas_key <- function(key) {
  if (is.na(key) || identical(key, "<none>")) return(character(0))
  strsplit(key, "|", fixed = TRUE)[[1]]
}

.parse_set_key <- function(k) {
  inner <- substr(k, 2L, nchar(k) - 1L)
  if (!nzchar(inner)) character(0) else strsplit(inner, ",", fixed = TRUE)[[1]]
}

.meet_mas <- function(keys) {
  sets <- lapply(keys, .split_mas_key)
  common <- Reduce(intersect, sets)
  if (!length(common)) "<none>" else paste(common, collapse = "|")
}

# dagitty helpers --------------------------------------------------------

.dg_name <- function(x) ifelse(grepl("^[A-Za-z0-9_.]+$", x), x, paste0('"', x, '"'))

.dagitty_string <- function(nodes, from, to, dir) {
  e <- if (length(from)) paste(.dg_name(from), ifelse(dir == "->", "->", "<->"), .dg_name(to)) else character(0)
  paste0("dag { ", paste(c(.dg_name(nodes), e), collapse = " "), " }")
}

# MAS of a resolved graph, straight from dagitty (no cache). Returns mas_key.
.dagitty_mas_key <- function(nodes, from, to, dir, X, Y) {
  g <- dagitty::dagitty(.dagitty_string(nodes, from, to, dir))
  s <- dagitty::adjustmentSets(g, X, Y, type = "minimal", effect = "total")
  .mas_key(lapply(unclass(s), function(z) as.character(unlist(z))))
}

# Ancestral subgraph of {X, Y}: ancestors along directed edges; keeps directed
# and bidirected edges among the ancestral nodes.
.ancestral_subgraph <- function(nodes, from, to, dir, X, Y) {
  anc <- c(X, Y)
  d <- dir == "->"
  repeat {
    add <- setdiff(from[d & to %in% anc], anc)
    if (!length(add)) break
    anc <- c(anc, add)
  }
  keep <- from %in% anc & to %in% anc
  list(nodes = nodes[nodes %in% anc], from = from[keep], to = to[keep], dir = dir[keep])
}

.subgraph_key <- function(sg, X, Y) {
  d <- sg$dir == "->"
  bi <- !d
  sw <- .c_gt(sg$from, sg$to)
  a <- ifelse(sw, sg$to, sg$from)
  b <- ifelse(sw, sg$from, sg$to)
  paste(X, Y, paste(.csort(sg$nodes), collapse = ","),
        paste(sort(paste0(sg$from[d], ">", sg$to[d]), method = "radix"), collapse = ","),
        paste(sort(paste0(a[bi], "~", b[bi]), method = "radix"), collapse = ","), sep = "#")
}

# Identified flag by the collider-path condition (spec Prop. 2) ------------

.collider_identified <- function(nodes, from, to, dir, X, Y) {
  d <- dir == "->"
  b <- !d
  if (!any(d & from == X & to == Y)) return(FALSE)
  if (any(b & ((from == X & to == Y) | (from == Y & to == X)))) return(FALSE)
  others <- setdiff(nodes, c(X, Y))
  if (!length(others)) return(TRUE)
  comp <- seq_along(others)
  names(comp) <- others
  bi <- which(b & from %in% others & to %in% others)
  for (k in bi) {
    a <- comp[[from[k]]]
    c2 <- comp[[to[k]]]
    if (a != c2) comp[comp == max(a, c2)] <- min(a, c2)
  }
  heads <- function(v) {
    h <- c(to[from == v & (d | b)], from[b & to == v])
    comp[intersect(h, others)]
  }
  !any(heads(X) %in% heads(Y))
}

# Model specs ------------------------------------------------------------
# spec: list(nodes, time (int, aligned with nodes), from, to, dir, st) with
# st in 0 (unknown), 1 (causal / present), 2 (non-causal / absent); only
# applicable edges are listed.

.spec <- function(nodes, time, edges = NULL) {
  if (is.null(edges) || !nrow(edges)) {
    edges <- data.frame(from = character(), to = character(), dir = character(),
                        st = character(), stringsAsFactors = FALSE)
  }
  code <- c(causal = 1L, present = 1L, unknown = 0L, `non-causal` = 2L, absent = 2L)
  list(nodes = nodes, time = as.integer(time), from = as.character(edges$from),
       to = as.character(edges$to), dir = as.character(edges$dir),
       st = unname(code[as.character(edges$st)]))
}

.mv_spec <- function(mv, i) {
  nd <- which(mv$present[i, ])
  ap <- which(!is.na(mv$status[i, ]))
  list(nodes = mv$nodes[nd], time = unname(mv$timing[i, nd]),
       from = mv$edges$source[ap], to = mv$edges$target[ap],
       dir = mv$edges$direction[ap], st = unname(mv$status[i, ap]))
}

.spec_sig <- function(spec) {
  sw <- spec$dir != "->" & .c_gt(spec$from, spec$to)
  lo <- ifelse(sw, spec$to, spec$from)
  hi <- ifelse(sw, spec$from, spec$to)
  e <- paste0(lo, ifelse(spec$dir == "->", ">", "~"), hi, "=", spec$st)
  paste(c(sort(paste0(spec$nodes, "@", spec$time), method = "radix"), "|",
          sort(e, method = "radix")), collapse = ";")
}

# Profiles ---------------------------------------------------------------

new_profile_cache <- function() {
  env <- new.env(parent = emptyenv())
  env$mas <- new.env(parent = emptyenv())    # ancestral subgraph key -> mas_key
  env$memo <- new.env(parent = emptyenv())   # signature -> profile
  env$n_dagitty_calls <- 0L
  env$n_cache_hits <- 0L
  env
}

.resolved_profile <- function(spec, X, Y, cache) {
  keep <- spec$st == 1L
  from <- spec$from[keep]; to <- spec$to[keep]; dir <- spec$dir[keep]
  sg <- .ancestral_subgraph(spec$nodes, from, to, dir, X, Y)
  key <- .subgraph_key(sg, X, Y)
  if (exists(key, envir = cache$mas, inherits = FALSE)) {
    cache$n_cache_hits <- cache$n_cache_hits + 1L
    mk <- get(key, envir = cache$mas, inherits = FALSE)
  } else {
    mk <- .dagitty_mas_key(sg$nodes, sg$from, sg$to, sg$dir, X, Y)
    cache$n_dagitty_calls <- cache$n_dagitty_calls + 1L
    assign(key, mk, envir = cache$mas)
  }
  list(mas_key = mk, identified = .collider_identified(spec$nodes, from, to, dir, X, Y))
}

# Profile of any valid model by the recursion of spec 5.3. Returns
# list(mas_key, identified, leaves) where `leaves` are the signatures of the
# resolved completions used.
.profile_spec <- function(spec, X, Y, cache) {
  sig <- .spec_sig(spec)
  full <- paste0(X, "/", Y, "/", sig)
  if (exists(full, envir = cache$memo, inherits = FALSE)) {
    return(get(full, envir = cache$memo, inherits = FALSE))
  }
  u <- which(spec$st == 0L)
  if (!length(u)) {
    r <- .resolved_profile(spec, X, Y, cache)
    r$leaves <- sig
  } else {
    e <- u[1L]
    if (spec$dir[e] != "->") stop("bidirected edges cannot be unknown.", call. = FALSE)
    branches <- list()
    if (spec$time[match(spec$from[e], spec$nodes)] < spec$time[match(spec$to[e], spec$nodes)]) {
      s1 <- spec; s1$st[e] <- 1L
      branches[[length(branches) + 1L]] <- .profile_spec(s1, X, Y, cache)
    }
    s2 <- spec; s2$st[e] <- 2L
    branches[[length(branches) + 1L]] <- .profile_spec(s2, X, Y, cache)
    r <- list(mas_key = if (length(branches) == 1L) branches[[1]]$mas_key
                        else .meet_mas(lapply(branches, `[[`, "mas_key")),
              identified = all(vapply(branches, `[[`, NA, "identified")),
              leaves = unique(unlist(lapply(branches, `[[`, "leaves"))))
  }
  assign(full, r, envir = cache$memo)
  r
}

#' Profiles (MAS, identified flag, Z) of every model of a multiverse
#'
#' `backend = "native"` (default) uses the C++ engine and returns, besides the
#' Phase 2 fields, `classes`, `class_of`, `engine` and `stats`; `"r"` is the
#' Phase 2 implementation (dagitty; needs the model matrices).
#' @noRd
.profile_models <- function(mv, cache = new_profile_cache(), backend = c("native", "r"),
                           strategy = "auto", dense_limit = 5e7, materialize_limit = 1e5) {
  backend <- match.arg(backend)
  if (identical(mv[["mode"]], "symbolic")) return(.profile_models_symbolic(mv))
  if (identical(mv[["mode"]], "sampled")) {
    stop("profile_models() enumerates the collection; use compatibility() / find_crux() on a sampled multiverse.",
         call. = FALSE)
  }
  if (backend == "native") {
    return(.profile_models_native(mv, strategy, dense_limit, materialize_limit))
  }
  .mv_need_matrices(mv, "The R backend")
  X <- mv$exposure; Y <- mv$outcome
  N <- length(mv$model_ids)
  c0 <- cache$n_dagitty_calls; h0 <- cache$n_cache_hits
  mas_key <- character(N); ident <- logical(N); z_key <- character(N)
  coll_sig <- character(N)
  leaves <- character(0)
  for (i in seq_len(N)) {
    sp <- .mv_spec(mv, i)
    coll_sig[i] <- .spec_sig(sp)
    r <- .profile_spec(sp, X, Y, cache)
    mas_key[i] <- r$mas_key
    ident[i] <- r$identified
    z_key[i] <- paste(.csort(setdiff(sp$nodes, c(X, Y))), collapse = ",")
    leaves <- union(leaves, r$leaves)
  }
  pk <- paste(mas_key, ident, z_key, sep = "\r")
  models <- data.table(model_id = mv$model_ids, mas_key = mas_key, identified = ident,
                       z_key = z_key, profile_id = match(pk, unique(pk)))
  ukeys <- unique(mas_key)
  mas <- lapply(ukeys, function(k) lapply(.split_mas_key(k), .parse_set_key))
  names(mas) <- ukeys
  list(models = models, mas = mas,
       n_auxiliary = length(setdiff(leaves, coll_sig)),
       n_dagitty_calls = cache$n_dagitty_calls - c0,
       n_cache_hits = cache$n_cache_hits - h0)
}
