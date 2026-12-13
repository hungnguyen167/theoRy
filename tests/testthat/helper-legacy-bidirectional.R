# The 0.2.0 builder had `include_bidirectional`; 0.3.0 only generates
# bidirected edges from explicit `<->` constraints. The stored Python fixtures
# that used the flag are reproduced by spelling out its pairs as `allow`
# constraints: every unordered pair that can share a time point (every pair
# when `respect_timing = FALSE`).
.with_legacy_bidirectional <- function(args, flag) {
  if (!isTRUE(flag)) return(args)
  base <- tryCatch(do.call(build_component_registry, args),
                   error = function(e) NULL)
  if (is.null(base)) return(args)
  opts <- attr(base, "timing_options")
  nodes <- base$source[base$type == "node"]
  respect <- if (is.null(args$respect_timing)) TRUE else isTRUE(args$respect_timing)
  extra <- list()
  for (i in seq_along(nodes)) for (j in seq_along(nodes)) {
    if (i >= j) next
    if (respect && !length(intersect(opts[[nodes[i]]], opts[[nodes[j]]]))) next
    extra[[length(extra) + 1L]] <- list(source = nodes[i], target = nodes[j],
                                        direction = "<->", rule = "allow")
  }
  cons <- args$constraints
  if (is.data.frame(cons)) cons <- lapply(seq_len(nrow(cons)), function(k) as.list(cons[k, ]))
  args$constraints <- c(cons, extra)
  args
}
