# Native (C++) graph routines: minimal adjustment sets, identified flag,
# ancestral closure. Same interface as the dagitty / collider-path reference
# helpers in R/mv_profiles.R. All internal.

.native_edges <- function(nodes, from, to, dir) {
  d <- dir == "->"
  list(n = length(nodes),
       from = match(from[d], nodes), to = match(to[d], nodes),
       bfrom = match(from[!d], nodes), bto = match(to[!d], nodes))
}

# Canonical MAS key (as .dagitty_mas_key).
.native_mas_key <- function(nodes, from, to, dir, X, Y) {
  e <- .native_edges(nodes, from, to, dir)
  sets <- mv_native_mas_(e$n, e$from, e$to, e$bfrom, e$bto, match(X, nodes), match(Y, nodes))
  .mas_key(lapply(sets, function(s) nodes[s]))
}

# Identified flag (as .collider_identified).
.native_identified <- function(nodes, from, to, dir, X, Y) {
  e <- .native_edges(nodes, from, to, dir)
  mv_native_identified_(e$n, e$from, e$to, e$bfrom, e$bto, match(X, nodes), match(Y, nodes))
}

# Ancestral closure of `of` along directed edges; returns node names in the
# order of `nodes`.
.native_ancestors <- function(nodes, from, to, dir, of) {
  e <- .native_edges(nodes, from, to, dir)
  nodes[mv_native_ancestors_(e$n, e$from, e$to, match(of, nodes))]
}
