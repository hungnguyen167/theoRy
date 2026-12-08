# Sampled estimation for multiverses too large to enumerate (Phase 3, WP S).
#
# Backend agnostic: everything here works on drawn (block, code) pairs and on
# the class ids / claim matrices of the drawn models, plus the class-pair
# function `fpair` (a K x K matrix, f(k, l) = measure between a member of
# class k and a member of class l, spec 6.2). The engine (R or C++) supplies
# the classes; nothing here calls dagitty. See
# docs/internal/0312-phase3-sampling-study.md for the study behind the defaults.
#
# Pair estimators. Draw i has a class c_i, a group g_i and a model id m_i. The
# estimator of the mean of f over ordered pairs of distinct models is
#
#   U = sum f(c_i, c_j) / #pairs, over pairs with g_i != g_j and m_i != m_j.
#
# Pairs of the same model are not pairs of distinct models (repeated draws);
# pairs inside a group are not independent draws (batches of the balanced
# design, fibres of block sampling). Groups are the jackknife units: draws
# (uniform designs), batches (balanced, several batches) or fibres. The
# standard error is the delete-one-group jackknife; for singleton groups this
# is the standard jackknife of a degree-2 U-statistic (equal to the Hoeffding
# first-order variance 4 var(h1) / n up to O(1/n^2)). `fpc` = n / N multiplies
# the variance by (1 - fpc) for sampling without replacement. Residual bias:
# cross-group pairs inside a fibre-sampled sample exclude the within-fibre
# pairs, a fraction of about (r - 1) / N of all pairs (r = fibre size);
# negligible for the multiverses where sampling is needed.

# ---- mixed-radix helpers ---------------------------------------------------

#' Number of models of each block: the product of its edge radices.
#' @param radices list; element b is the integer vector of status counts of the
#'   free applicable edges of block b (first edge varies slowest); an empty
#'   vector is a block with one model.
#' @noRd
.block_sizes <- function(radices) {
  vapply(radices, function(r) prod(as.numeric(r)), 0)
}

#' Mixed-radix code (0-based, first digit slowest) of 0-based digit rows.
#' Exact while the block size is below 2^53.
#' @param digits n x k integer matrix, digit j in 0..radix[j]-1.
#' @noRd
.encode_digits <- function(digits, radix) {
  digits <- as.matrix(digits)
  code <- numeric(nrow(digits))
  for (j in seq_along(radix)) code <- code * radix[j] + digits[, j]
  code
}

#' Inverse of `.encode_digits()`: n x k matrix of 0-based digits.
#' @noRd
.decode_code <- function(code, radix) {
  k <- length(radix)
  out <- matrix(0L, nrow = length(code), ncol = k)
  for (j in rev(seq_len(k))) {
    out[, j] <- as.integer(code %% radix[j])
    code <- code %/% radix[j]
  }
  out
}

# ---- designs ---------------------------------------------------------------

# n x k matrix of independent uniform digits.
.uniform_digits <- function(m, radix) {
  out <- matrix(0L, nrow = m, ncol = length(radix))
  for (j in seq_along(radix)) out[, j] <- sample.int(radix[j], m, TRUE) - 1L
  out
}

# Balanced column: a random permutation of a multiset in which every digit
# occurs floor(m / r) or ceiling(m / r) times.
.balanced_column <- function(m, r) {
  full <- m %/% r
  rest <- m %% r
  v <- c(rep(seq_len(r) - 1L, full), if (rest) sample.int(r, rest) - 1L)
  v[sample.int(m)]
}

# Block counts for m draws, proportional to block weights, by systematic
# sampling with a random start: each count is floor or ceiling of m w_b and
# E[count_b] = m w_b exactly.
.systematic_counts <- function(w, m) {
  p <- (seq_len(m) - 1 + stats::runif(1)) / m
  edges <- cumsum(w / sum(w))
  tabulate(findInterval(p, edges[-length(edges)]) + 1L, length(w))
}

#' Draw models (block, code) of a product multiverse
#'
#' A model is a pair (block, code): block index and the 0-based mixed-radix
#' code of its free edge statuses (spec 2). Blocks are drawn with probability
#' proportional to their size, so that every model is equally likely.
#'
#' @param radices list of integer vectors (see `.block_sizes()`).
#' @param n number of draws (number of fibres for `design = "fiber"`).
#' @param design
#'   * `"uniform"`: independent uniform models (with replacement).
#'   * `"uniform_wor"`: uniform without replacement (n distinct models).
#'   * `"balanced"`: `batches` independent batches; in each, the number of
#'     draws per block is proportional to block size (systematic rounding) and
#'     within a block every status of every edge occurs floor or ceiling of
#'     m / radix times (independently permuted columns, Latin-hypercube
#'     style), so all edge-status margins are exactly balanced (to within 1).
#'   * `"fiber"`: block sampling for the crux of one edge. Draw `n` fibres
#'     uniformly over fibres (so every model is equally likely) and return each
#'     fibre in full: the sampled model with all of its siblings in the edge
#'     `fiber_pos`.
#' @param batches number of balanced batches (design `"balanced"`). Pairs
#'   inside one exactly balanced batch are slightly biased (O(1/m)), so the
#'   estimators below use group = batch and pair draws across batches only.
#' @param fiber_pos integer vector, one entry per block: position of the edge
#'   in the block's radix vector, `NA` if the edge is not applicable there
#'   (the fibre is then the model alone).
#' @return data.frame `block`, `code` (double, exact below 2^53), `group`
#'   and `model` (the grouping and model id to pass to the estimators), `batch`.
#' @noRd
.sample_codes <- function(radices, n, design = c("uniform", "uniform_wor",
                                                 "balanced", "fiber"),
                          batches = 1L, fiber_pos = NULL) {
  design <- match.arg(design)
  nb <- length(radices)
  sizes <- .block_sizes(radices)
  tot <- sum(sizes)
  n <- as.integer(n)
  if (is.na(n) || n < 1L) stop("n must be a positive integer.", call. = FALSE)
  out_df <- function(block, code, group, batch = 1L) {
    data.frame(block = as.integer(block), code = code, group = as.integer(group),
               model = key_group(block, code), batch = as.integer(batch))
  }
  key_group <- function(block, code) {
    match(paste(block, code), unique(paste(block, code)))
  }

  if (design == "uniform") {
    block <- sample.int(nb, n, TRUE, prob = sizes / tot)
    code <- numeric(n)
    for (b in unique(block)) {
      ix <- which(block == b)
      code[ix] <- .encode_digits(.uniform_digits(length(ix), radices[[b]]),
                                 radices[[b]])
    }
    return(out_df(block, code, seq_len(n)))
  }

  if (design == "uniform_wor") {
    if (tot < n) stop("n exceeds the number of models.", call. = FALSE)
    if (tot > 4.5e15) stop("too many models for sampling without replacement.",
                           call. = FALSE)
    g <- sample.int(tot, n) - 1
    off <- c(0, cumsum(sizes))
    block <- findInterval(g, off, left.open = FALSE)
    return(out_df(block, g - off[block], seq_len(n)))
  }

  if (design == "balanced") {
    batches <- as.integer(batches)
    if (batches < 1L || batches > n) stop("batches must be in 1..n.", call. = FALSE)
    msz <- rep(n %/% batches, batches)
    if (n %% batches) msz[seq_len(n %% batches)] <- msz[seq_len(n %% batches)] + 1L
    res <- vector("list", batches)
    for (h in seq_len(batches)) {
      cnt <- .systematic_counts(sizes, msz[h])
      blk <- rep(seq_len(nb), cnt)
      code <- numeric(length(blk))
      for (b in which(cnt > 0L)) {
        r <- radices[[b]]
        dg <- matrix(0L, nrow = cnt[b], ncol = length(r))
        for (j in seq_along(r)) dg[, j] <- .balanced_column(cnt[b], r[j])
        code[blk == b] <- .encode_digits(dg, r)
      }
      res[[h]] <- data.frame(block = blk, code = code, batch = h)
    }
    d <- do.call(rbind, res)
    group <- if (batches > 1L) d$batch else seq_len(nrow(d))
    return(out_df(d$block, d$code, group, d$batch))
  }

  # fiber
  if (is.null(fiber_pos) || length(fiber_pos) != nb) {
    stop("fiber_pos must have one entry per block.", call. = FALSE)
  }
  rad_e <- vapply(seq_len(nb), function(b) {
    if (is.na(fiber_pos[b])) 1 else as.numeric(radices[[b]][fiber_pos[b]])
  }, 0)
  wf <- sizes / rad_e                       # number of fibres per block
  block <- sample.int(nb, n, TRUE, prob = wf / sum(wf))
  blk <- list(); cod <- list(); fkey <- list()
  for (b in unique(block)) {
    ix <- which(block == b)
    r <- radices[[b]]
    dg <- .uniform_digits(length(ix), r)
    if (is.na(fiber_pos[b])) {
      blk[[length(blk) + 1L]] <- rep(b, length(ix))
      cod[[length(cod) + 1L]] <- .encode_digits(dg, r)
      fkey[[length(fkey) + 1L]] <- paste(b, cod[[length(cod)]])
    } else {
      p <- fiber_pos[b]
      rp <- r[p]
      dg <- dg[rep(seq_along(ix), each = rp), , drop = FALSE]
      dg[, p] <- rep(seq_len(rp) - 1L, times = length(ix))
      blk[[length(blk) + 1L]] <- rep(b, nrow(dg))
      cod[[length(cod) + 1L]] <- .encode_digits(dg, r)
      d0 <- dg; d0[, p] <- 0L
      fkey[[length(fkey) + 1L]] <- paste(b, .encode_digits(d0, r))
    }
  }
  fk <- unlist(fkey)
  out_df(unlist(blk), unlist(cod), match(fk, unique(fk)))
}

# ---- U-statistic core -------------------------------------------------------

# Class-count version. cls: integer class per draw (1..K); gi: group per draw
# (1..G); mi: model id per draw (1..M); F: K x K pair matrix. Returns the
# estimate and the delete-one-group estimates (length G). Pairs with equal
# group or equal model are invalid. All sums by inclusion-exclusion over the
# groups, models and (group, model) cells, from class-count matrices.
.ustat_core <- function(cls, gi, F, G = max(gi), mi = NULL, M = NULL) {
  n <- length(cls)
  K <- nrow(F)
  if (is.null(mi)) { mi <- seq_len(n); M <- n }
  Fs <- F + t(F)
  cnt <- tabulate(cls, K)
  Fc <- as.vector(.mm(F, as.matrix(cnt)))
  r <- as.vector(.mm(Fs, as.matrix(cnt)))
  tot <- sum(cnt * Fc)
  cc <- match(gi * (M + 1) + mi, unique(gi * (M + 1) + mi))
  nc <- max(cc)
  tab <- function(idx, R) matrix(tabulate((cls - 1L) * R + idx, R * K), R, K)
  Cg <- tab(gi, G); Cm <- tab(mi, M); Cc <- tab(cc, nc)
  within <- function(C) rowSums(.mm(C, F) * C)
  sg <- tabulate(gi, G); sm <- tabulate(mi, M); sc <- tabulate(cc, nc)
  w_inv <- sum(within(Cg)) + sum(within(Cm)) - sum(within(Cc))
  d_inv <- sum(sg^2) + sum(sm^2) - sum(sc^2)
  rowq <- function(C, idx) as.vector((.mm(C, Fs))[cbind(idx, cls)])
  q <- rowq(Cg, gi) + rowq(Cm, mi) - rowq(Cc, cc)
  a <- sg[gi] + sm[mi] - sc[cc]
  num <- tot - w_inv
  den <- n^2 - d_inv
  Rg <- as.vector(.mm(Cg, as.matrix(r)))
  Qg <- as.vector(rowsum(q, gi, reorder = FALSE)[match(seq_len(G), unique(gi)), ])
  Ag <- as.vector(rowsum(a, gi, reorder = FALSE)[match(seq_len(G), unique(gi)), ])
  absent <- sg == 0L
  Qg[absent] <- 0; Ag[absent] <- 0
  dg <- (n - sg)^2 - (d_inv - 2 * Ag + sg^2)
  list(est = if (den > 0) num / den else NA_real_,
       loo = ifelse(dg > 0, (num - Rg + Qg) / dg, NA_real_),
       n = n, n_pairs = den)
}

# Jackknife standard error and normal interval from delete-one-group values.
.jack_summary <- function(est, loo, fpc = 0, level = 0.95, bounds = c(-Inf, Inf)) {
  ok <- is.finite(loo)
  G <- sum(ok)
  se <- NA_real_
  if (is.finite(est) && G >= 3L) {
    l <- loo[ok]
    se <- sqrt((1 - fpc) * (G - 1) / G * sum((l - mean(l))^2))
  }
  z <- stats::qnorm(1 - (1 - level) / 2)
  # interval clipped to the parameter range (rates in [0, 1], Delta U in [-1, 1])
  list(est = est, se = se, lo = pmax(est - z * se, bounds[1]), hi = pmin(est + z * se, bounds[2]))
}

# Group and model ids as consecutive integers; NULL means "every draw its own".
.as_groups <- function(group, model, n) {
  gi <- if (is.null(group)) seq_len(n) else match(group, unique(group))
  mi <- if (is.null(model)) seq_len(n) else match(model, unique(model))
  list(gi = gi, G = max(gi), mi = mi, M = max(mi))
}

#' U-statistic estimate of a causal compatibility rate
#'
#' Estimates the mean of the 0/1 class-pair function over ordered pairs of
#' distinct models (spec 6.1: MAS or identified compatibility rate), from
#' the classes of the sampled models, in O(n + K^2) per group.
#'
#' @param class_ids integer class id (1..K) of every draw.
#' @param fpair K x K class-pair matrix, `fpair[k, l] = f(k, l)` (need not be
#'   symmetric).
#' @param group group id per draw (jackknife unit; pairs inside a group are
#'   not used). `NULL`: every draw its own group. Use the `group` column of
#'   `.sample_codes()`.
#' @param model model id per draw (pairs of the same model are not used).
#'   `NULL`: every draw is a different model. Use the `model` column of
#'   `.sample_codes()`.
#' @param fpc n / N for sampling without replacement (variance factor 1 - fpc).
#' @return list `est, se, lo, hi` (95% normal interval), `n`, `n_pairs`.
#' @noRd
.u_stat_rate <- function(class_ids, fpair, group = NULL, model = NULL, fpc = 0,
                         level = 0.95) {
  g <- .as_groups(group, model, length(class_ids))
  core <- .ustat_core(as.integer(class_ids), g$gi, fpair, g$G, g$mi, g$M)
  c(.jack_summary(core$est, core$loo, fpc, level, bounds = c(0, 1)),
    list(n = core$n, n_pairs = core$n_pairs))
}

#' Pairwise similarity matrix of sampled models from their claims
#'
#' Same formula as `similarity_matrix()` (spec 4.2): shared claims over the
#' union of claims plus the unknown-vs-not-applicable correction.
#' @param K n x m 0/1 claim matrix (presence at a time, causal, non-causal).
#' @param A n x e 0/1 applicable-edge matrix; `Unk` n x e 0/1 unknown-edge
#'   matrix (a subset of `A`).
#' @noRd
.sim_matrix <- function(K, A, Unk) {
  K <- as.matrix(K) + 0
  shared <- tcrossprod(K)
  sz <- rowSums(K)
  uni <- outer(sz, sz, "+") - shared
  dm <- tcrossprod(as.matrix(Unk) + 0, 1 - as.matrix(A))
  den <- uni + dm + t(dm)
  ifelse(den == 0, 1, shared / den)
}

# Matrix version of the core: S is n x n, valid pairs differ in group and model.
.ustat_matrix <- function(S, gi, G = max(gi), mi = seq_len(nrow(S))) {
  n <- nrow(S)
  V <- (outer(gi, gi, "!=") & outer(mi, mi, "!=")) + 0
  SV <- S * V
  num <- sum(SV)
  den <- sum(V)
  nn <- numeric(G); dd <- numeric(G)
  rs <- rowSums(SV) + colSums(SV)
  rv <- rowSums(V) + colSums(V)
  ng <- rowsum(rs, gi, reorder = TRUE); dg <- rowsum(rv, gi, reorder = TRUE)
  ug <- sort(unique(gi))
  nn[ug] <- ng; dd[ug] <- dg
  list(est = if (den > 0) num / den else NA_real_,
       loo = ifelse(den - dd > 0, (num - nn) / (den - dd), NA_real_),
       n = n, n_pairs = den)
}

#' U-statistic estimate of mean structural similarity
#'
#' Mean similarity over ordered pairs of distinct sampled models (spec 4.2).
#' O(n^2 m): use n up to a few thousand. (For product multiverses the exact
#' mean has a closed form, spec 4.3; this is for collections without one.)
#' @param K,A,Unk claim, applicable and unknown matrices of the draws, see
#'   `.sim_matrix()`; or pass a precomputed n x n matrix as `K` with
#'   `A = NULL`.
#' @inheritParams .u_stat_rate
#' @noRd
.u_stat_similarity <- function(K, A = NULL, Unk = NULL, group = NULL,
                               model = NULL, fpc = 0, level = 0.95) {
  S <- if (is.null(A)) as.matrix(K) else .sim_matrix(K, A, Unk)
  g <- .as_groups(group, model, nrow(S))
  core <- .ustat_matrix(S, g$gi, g$G, g$mi)
  c(.jack_summary(core$est, core$loo, fpc, level, bounds = c(0, 1)),
    list(n = core$n, n_pairs = core$n_pairs))
}

#' Mean over independent random pairs
#'
#' @param values the pair measure for m independent pairs of distinct models.
#' @return list `est, se, lo, hi`.
#' @noRd
.pair_sample_mean <- function(values, level = 0.95) {
  m <- length(values)
  se <- if (m > 1L) stats::sd(values) / sqrt(m) else NA_real_
  z <- stats::qnorm(1 - (1 - level) / 2)
  est <- mean(values)
  list(est = est, se = se, lo = est - z * se, hi = est + z * se)
}

#' Paired estimate of the uncertainty reduction of one resolution
#'
#' Same sampled models before and after the resolution map (spec 7.2): models
#' with `kept = FALSE` are pruned and dropped from the post collection only.
#' Estimates DeltaU = C(M') - C(M) by U(post classes of kept draws) -
#' U(pre classes of all draws); the standard error is the delete-one-group
#' jackknife of the difference (pre and post deleted together), which captures
#' the strong pre-post correlation. Pass fibre groups for block sampling.
#'
#' @param pre_class,post_class integer class ids of every draw before and after
#'   the map (post is ignored where `kept` is FALSE).
#' @param kept logical, survives the map.
#' @param fpair_pre,fpair_post class-pair matrices (post classes may index the
#'   same table; then pass one matrix for both).
#' @param group,model,fpc,level as in `.u_stat_rate()`.
#' @return list `est, se, lo, hi, pre, post, n_kept`.
#' @noRd
.paired_delta_u <- function(pre_class, post_class, kept, fpair_pre,
                            fpair_post = fpair_pre, group = NULL, model = NULL,
                            fpc = 0, level = 0.95) {
  n <- length(pre_class)
  g <- .as_groups(group, model, n)
  pre <- .ustat_core(as.integer(pre_class), g$gi, fpair_pre, g$G, g$mi, g$M)
  kept <- as.logical(kept)
  na <- list(est = NA_real_, se = NA_real_, lo = NA_real_, hi = NA_real_,
             pre = pre$est, post = NA_real_, n_kept = sum(kept))
  if (sum(kept) < 2L) return(na)
  post <- .ustat_core(as.integer(post_class[kept]), g$gi[kept], fpair_post, g$G,
                      g$mi[kept], g$M)
  if (!is.finite(post$est)) return(na)
  js <- .jack_summary(post$est - pre$est, post$loo - pre$loo, fpc, level, bounds = c(-1, 1))
  c(js, list(pre = pre$est, post = post$est, n_kept = sum(kept)))
}

# Single-threaded matrix product (no BLAS threads; see mvc_matmul_).
.mm <- function(A, B) {
  storage.mode(A) <- "double"; storage.mode(B) <- "double"
  mvc_matmul_(A, B)
}
