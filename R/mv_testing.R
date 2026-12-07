# Random small multiverses for tests (generated directly as records).

# Assemble registry + records for a full-product multiverse.
# directed: data.frame(from, to, fixed); bidirected: data.frame(from, to).
# Statuses: first edge varies slowest; node subsets by size, then registry order.
.rmv_assemble <- function(nodes, time, optional = character(), directed, bidirected = NULL,
                          exposure = "X1", outcome = "Y",
                          directed_status = c("causal", "unknown", "non-causal"),
                          bidirected_status = c("present", "absent")) {
  if (is.null(bidirected)) bidirected <- data.frame(from = character(), to = character())
  nn <- length(nodes); nd <- nrow(directed); nb <- nrow(bidirected)
  registry <- data.frame(
    comp_id = sprintf("C%04d", seq_len(nn + nd + nb)),
    type = c(rep("node", nn), rep("edge", nd + nb)),
    source = c(nodes, directed$from, bidirected$from),
    target = c(rep(NA_character_, nn), directed$to, bidirected$to),
    direction = c(rep(NA_character_, nn), rep("->", nd), rep("<->", nb)),
    fixed_status = c(rep(NA_character_, nn), ifelse(directed$fixed, "causal", NA_character_),
                     rep(NA_character_, nb)),
    stringsAsFactors = FALSE)
  nid <- registry$comp_id[seq_len(nn)]
  eid <- registry$comp_id[nn + seq_len(nd + nb)]
  ed_from <- c(directed$from, bidirected$from); ed_to <- c(directed$to, bidirected$to)
  ed_fixed <- c(directed$fixed, rep(FALSE, nb))
  req <- setdiff(nodes, optional)
  subsets <- list(character(0))
  for (k in seq_along(optional)) {
    if (length(optional) >= k) subsets <- c(subsets, combn(optional, k, simplify = FALSE))
  }
  rec <- list(); m <- 0L
  for (s in subsets) {
    pres <- nodes[nodes %in% c(req, s)]
    app <- which(ed_from %in% pres & ed_to %in% pres)
    vecs <- lapply(app, function(e) {
      if (ed_fixed[e]) "causal" else if (e <= nd) directed_status else bidirected_status
    })
    grid <- if (length(app)) {
      g <- expand.grid(rev(vecs), stringsAsFactors = FALSE, KEEP.OUT.ATTRS = FALSE)
      g[, rev(seq_along(vecs)), drop = FALSE]
    } else data.frame(row.names = 1L)
    for (r in seq_len(nrow(grid))) {
      m <- m + 1L
      mid <- sprintf("M%04d", m)
      rec[[m]] <- data.frame(
        model_id = mid,
        comp_id = c(nid[match(pres, nodes)], eid[app]),
        status = c(rep("present", length(pres)), unlist(grid[r, ], use.names = FALSE)),
        timing = c(as.integer(time[pres]), rep(NA_integer_, length(app))),
        stringsAsFactors = FALSE)
    }
  }
  list(registry = registry, records = do.call(rbind, rec), exposure = exposure, outcome = outcome)
}

.rmv_count <- function(nodes, optional, directed, bidirected) {
  req <- setdiff(nodes, optional)
  subsets <- list(character(0))
  for (k in seq_along(optional)) subsets <- c(subsets, combn(optional, k, simplify = FALSE))
  total <- 0
  for (s in subsets) {
    pres <- c(req, s)
    nd <- sum(!directed$fixed & directed$from %in% pres & directed$to %in% pres)
    nb <- sum(bidirected$from %in% pres & bidirected$to %in% pres)
    total <- total + 3^nd * 2^nb
  }
  total
}

#' Random small valid multiverse
#'
#' @param seed integer seed (the global RNG state is restored on exit).
#' @param max_models upper bound on the generated product size.
#' @param exclude NULL (random), TRUE or FALSE: drop a random subset of models.
#' @param as_multiverse return a `theory_multiverse` (default) or the list
#'   `registry, records, exposure, outcome`.
#' @noRd
random_multiverse <- function(seed = NULL, max_models = 60L, exclude = NULL,
                              as_multiverse = TRUE) {
  if (!is.null(seed)) {
    had <- exists(".Random.seed", envir = globalenv(), inherits = FALSE)
    old <- if (had) get(".Random.seed", envir = globalenv())
    on.exit(if (had) assign(".Random.seed", old, envir = globalenv())
            else if (exists(".Random.seed", envir = globalenv(), inherits = FALSE))
              rm(".Random.seed", envir = globalenv()), add = TRUE)
    set.seed(seed)
  }
  pick <- function(x) x[sample.int(length(x), 1L)]
  V <- pick(3:6)
  nodes <- c("X1", if (V > 2L) paste0("X", 2:(V - 1L)), "Y")
  others <- setdiff(nodes, c("X1", "Y"))
  tx <- pick(1:3); ty <- pick((tx + 1L):4L)
  time <- c(X1 = tx, Y = ty)
  time[others] <- sample.int(4L, length(others), replace = TRUE)
  time <- time[nodes]
  optional <- others[runif(length(others)) < 0.4]
  cand <- expand.grid(from = nodes, to = nodes, stringsAsFactors = FALSE)
  cand <- cand[cand$from != cand$to & time[cand$from] < time[cand$to] &
                 !(cand$from == "X1" & cand$to == "Y"), , drop = FALSE]
  keep <- runif(nrow(cand)) < 0.55
  if (!any(keep) && nrow(cand)) keep[sample.int(nrow(cand), 1L)] <- TRUE
  cand <- cand[keep, , drop = FALSE]
  directed <- rbind(data.frame(from = "X1", to = "Y", fixed = TRUE),
                    if (nrow(cand)) data.frame(from = cand$from, to = cand$to, fixed = FALSE))
  bidirected <- NULL
  if (runif(1) < 0.4) {
    pr <- sort(sample(nodes, 2L))
    pr <- nodes[sort(match(pr, nodes))]
    bidirected <- data.frame(from = pr[1], to = pr[2], stringsAsFactors = FALSE)
  }
  if (is.null(bidirected)) bidirected <- data.frame(from = character(), to = character())
  repeat {
    if (.rmv_count(nodes, optional, directed, bidirected) <= max_models) break
    free <- which(!directed$fixed)
    if (length(free)) {
      directed <- directed[-free[sample.int(length(free), 1L)], , drop = FALSE]
    } else bidirected <- bidirected[0, , drop = FALSE]
  }
  out <- .rmv_assemble(nodes, time, optional, directed, bidirected)
  if (is.null(exclude)) exclude <- runif(1) < 0.5
  ids <- unique(out$records$model_id)
  if (isTRUE(exclude) && length(ids) > 4L) {
    n_drop <- max(1L, floor(length(ids) * runif(1, 0.1, 0.5)))
    n_drop <- min(n_drop, length(ids) - 3L)
    drop <- ids[sample.int(length(ids), n_drop)]
    out$records <- out$records[!out$records$model_id %in% drop, , drop = FALSE]
  }
  if (as_multiverse) new_multiverse(out$registry, out$records, out$exposure, out$outcome) else out
}

#' Random small registry for product multiverses (Phase 4 tests)
#'
#' Optional nodes, timing options, time-ineligible edges, bidirected edges, a
#' fixed covariate edge now and then, and user status lists. Use with
#' `build_multiverse(r$registry, r$edge_statuses, r$bidirected_statuses, ...)`.
#' @param seed integer seed (the global RNG state is restored on exit).
#' @param max_models upper bound on the size of the product (free edges are dropped until it holds).
#' @noRd
random_registry <- function(seed, max_models = 2500) {
  had <- exists(".Random.seed", envir = globalenv(), inherits = FALSE)
  old <- if (had) get(".Random.seed", envir = globalenv())
  on.exit(if (had) assign(".Random.seed", old, envir = globalenv())
          else if (exists(".Random.seed", envir = globalenv(), inherits = FALSE))
            rm(".Random.seed", envir = globalenv()), add = TRUE)
  set.seed(seed)
  pick <- function(x) if (is.list(x)) x[[sample.int(length(x), 1L)]] else x[sample.int(length(x), 1L)]
  nc <- pick(1:5)
  covs <- paste0("W", seq_len(nc))
  nodes <- c("X", "Y", covs)
  tx <- pick(1:3); ty <- pick((tx + 1L):6L)
  tim <- lapply(nodes, function(n) {
    if (n == "X") return(tx)
    if (n == "Y") return(ty)
    t1 <- pick(1:6)
    if (runif(1) < 0.3) sort(unique(c(t1, pick(1:6)))) else t1
  })
  names(tim) <- nodes
  optional <- covs[runif(nc) < 0.3]
  pairs <- expand.grid(from = nodes, to = nodes, stringsAsFactors = FALSE)
  pairs <- pairs[pairs$from != pairs$to & !(pairs$from == "X" & pairs$to == "Y"), , drop = FALSE]
  elig <- vapply(seq_len(nrow(pairs)), function(i) min(tim[[pairs$from[i]]]) < max(tim[[pairs$to[i]]]), NA)
  keep <- ifelse(elig, runif(nrow(pairs)) < 0.5, runif(nrow(pairs)) < 0.05)
  if (!any(keep)) keep[which(elig)[1]] <- TRUE
  de <- pairs[keep, , drop = FALSE]
  fixed <- rep(FALSE, nrow(de))
  # a fixed covariate edge that is eligible at every timing (keeps all blocks)
  fe <- which(vapply(seq_len(nrow(de)), function(i) max(tim[[de$from[i]]]) < min(tim[[de$to[i]]]), NA))
  if (length(fe) && runif(1) < 0.2) fixed[pick(fe)] <- TRUE
  nbi <- pick(0:2)
  bi <- NULL
  if (nbi > 0) {
    cb <- t(utils::combn(nodes, 2))
    bi <- cb[sample.int(nrow(cb), min(nbi, nrow(cb))), , drop = FALSE]
  }
  el <- pick(list(c("causal", "unknown", "non-causal"), c("causal", "unknown", "non-causal"),
                  c("causal", "unknown"), c("causal", "non-causal"), c("unknown", "causal"), "causal"))
  bl <- pick(list(c("present", "absent"), c("present", "absent"), "present", c("absent", "present")))
  mk <- function(de, fixed, bi) {
    ne <- nrow(de) + 1L + (if (is.null(bi)) 0L else nrow(bi))
    reg <- data.frame(
      comp_id = sprintf("C%04d", seq_len(length(nodes) + ne)),
      type = c(rep("node", length(nodes)), rep("edge", ne)),
      source = c(nodes, "X", de$from, if (!is.null(bi)) bi[, 1]),
      target = c(rep(NA_character_, length(nodes)), "Y", de$to, if (!is.null(bi)) bi[, 2]),
      direction = c(rep(NA_character_, length(nodes)), rep("->", nrow(de) + 1L),
                    if (!is.null(bi)) rep("<->", nrow(bi))),
      fixed_status = c(rep(NA_character_, length(nodes)), "causal", ifelse(fixed, "causal", NA_character_),
                       if (!is.null(bi)) rep(NA_character_, nrow(bi))),
      stringsAsFactors = FALSE)
    attr(reg, "exposure") <- "X"; attr(reg, "outcome") <- "Y"
    attr(reg, "timing_options") <- lapply(tim, as.integer)
    one <- vapply(tim, length, 1L) == 1L
    attr(reg, "node_timing") <- unlist(lapply(tim[one], as.integer))
    if (length(optional)) attr(reg, "optional_nodes") <- optional
    reg
  }
  repeat {
    reg <- mk(de, fixed, bi)
    tot <- .mv_block_plan(reg, el, bl)$total
    if (tot <= max_models) break
    free <- which(!fixed)
    if (length(free) && (is.null(bi) || runif(1) < 0.7)) {
      i <- pick(free); de <- de[-i, , drop = FALSE]; fixed <- fixed[-i]
    } else if (!is.null(bi) && nrow(bi) > 0) {
      bi <- bi[-1, , drop = FALSE]; if (!nrow(bi)) bi <- NULL
    } else break
  }
  list(registry = reg, edge_statuses = el, bidirected_statuses = bl, n_models = tot)
}
