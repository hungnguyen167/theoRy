# Sampled mode of the native engine (Phase 3, WP E). Internal.
#
# A sampled multiverse is a product multiverse (blocks + status lists, never
# enumerated) plus `sample`: n uniformly drawn members, each stored as
# (block, code) with the code split into two 32-bit halves (exact for blocks
# whose closure is up to 2^63; `code` is their double sum, exact below 2^53).
# Draws, sibling lookups, classes and the similarity U-statistics run in C++
# (src/mv_engine.cpp, "Sampled mode"); the class-count estimators (rates, paired
# Delta U) are the R functions of R/mv_sample.R (study:
# docs/internal/0312-phase3-sampling-study.md; engine note:
# docs/internal/0312-phase3-engine.md, "Sampled mode").
#
# Reproducibility: seeds are two integers drawn from R's RNG with sample.int()
# (so set.seed() fixes the sample) or derived from `seed` without touching the
# caller's RNG state; the C++ generator is mt19937_64 with its own bounded
# integer routine, so a seed gives the same draws on every platform.

# Run `expr` under set.seed(seed) and restore the caller's RNG state.
.with_seed <- function(seed, expr) {
  had <- exists(".Random.seed", envir = globalenv(), inherits = FALSE)
  old <- if (had) get(".Random.seed", envir = globalenv()) else NULL
  on.exit({
    if (had) assign(".Random.seed", old, envir = globalenv())
    else if (exists(".Random.seed", envir = globalenv(), inherits = FALSE)) {
      rm(".Random.seed", envir = globalenv())
    }
  })
  set.seed(seed)
  expr
}

.sample_seed_ints <- function(seed) {
  draw <- function() sample.int(.Machine$integer.max, 2L)
  if (is.null(seed)) return(draw())
  if (!is.numeric(seed) || length(seed) != 1L || is.na(seed)) stop("seed must be a single number.", call. = FALSE)
  .with_seed(seed, draw())
}

#' Draw a sample of members of a product multiverse
#'
#' Uniform over the members (exclusions respected), with or without
#' replacement. Blocks are hit proportionally to their member count and the
#' digits of every free edge are uniform on the user's status list, because the
#' member index is uniform on `[0, N)` and decoded through the status lists.
#' @param mv product multiverse (`kind = "product"`).
#' @return `mv` with `mode = "sampled"` and the elements `sample` and `cache`.
#' @noRd
.mv_sample <- function(mv, n_sample = 1000, seed = NULL, replace = FALSE) {
  if (!identical(mv$kind, "product")) stop("sampling needs a product multiverse.", call. = FALSE)
  if (identical(mv[["mode"]], "sampled")) stop("the multiverse is already sampled.", call. = FALSE)
  if (identical(mv[["mode"]], "symbolic")) stop("a symbolic multiverse cannot be sampled.", call. = FALSE)
  if (!is.numeric(n_sample) || length(n_sample) != 1L || is.na(n_sample) || n_sample < 2) {
    stop("n_sample must be a number >= 2.", call. = FALSE)
  }
  N <- .mv_n(mv)
  if (!replace && n_sample > N) {
    message("n_sample (", format(n_sample, scientific = FALSE), ") exceeds the number of models; using all ",
            format(N, scientific = FALSE), ".")
    n_sample <- N
  }
  seeds <- .sample_seed_ints(seed)
  engine <- .mvc_new(mv)
  d <- mvc_sample_draw_(engine, n_sample, seeds[1], seeds[2], isTRUE(replace))
  sp <- mvc_sample_new_(engine, d$block, d$code_lo, d$code_hi)
  mv$sample <- list(n = length(d$block), replace = isTRUE(replace), block = d$block,
                    code_lo = d$code_lo, code_hi = d$code_hi,
                    code = d$code_hi * 4294967296 + d$code_lo,
                    model = mvc_sample_model_ids_(sp), seeds = seeds,
                    population_n = N)
  mv[["mode"]] <- "sampled"
  mv$cache <- list2env(list(engine = engine, sample = sp), parent = emptyenv())
  mv
}

# Engine and sample pointers (rebuilt when the object was serialised).
.mvs_state <- function(mv) {
  st <- mv$cache
  ok <- is.environment(st) && !is.null(st$engine) && !is.null(st$sample) &&
    tryCatch({ mvc_n_models_(st$engine); mvc_sample_model_ids_(st$sample); TRUE },
             error = function(e) FALSE)
  if (!ok) {
    st <- new.env(parent = emptyenv())
    st$engine <- .mvc_new(mv)
    st$sample <- mvc_sample_new_(st$engine, mv$sample$block, mv$sample$code_lo, mv$sample$code_hi)
  }
  st
}

#' Statuses of the sampled models
#' @return integer matrix n x edges (0 unknown, 1 causal / present, 2 non-causal
#'   / absent, `NA` not applicable), columns named by edge `comp_id`; attribute
#'   `block`.
#' @noRd
.mv_sample_status <- function(mv) {
  st <- .mvs_state(mv)
  m <- matrix(mvc_sample_decode_(st$sample), nrow = mv$sample$n, dimnames = list(NULL, mv$edges$comp_id))
  attr(m, "block") <- mv$sample$block
  m
}

# 0/1 class-pair matrix for engine class ids `ids` (0-based): MAS compatible
# (share a set) or identified with equal node set.
.class_fpair <- function(engine, ids, metric) {
  cl <- mvc_classes_(engine)
  if (metric == "identified") {
    id <- cl$identified[ids + 1L]
    z <- cl$z[ids + 1L]
    return((outer(id, id, "&") & outer(z, z, "==")) * 1)
  }
  mas <- cl$mas[ids + 1L]
  um <- unique(mas)
  keys <- lapply(mvc_mas_(engine, um), function(ss) vapply(ss, paste, "", collapse = ","))
  allk <- unique(unlist(keys))
  M <- matrix(0, length(um), length(allk))
  for (i in seq_along(um)) M[i, match(keys[[i]], allk)] <- 1
  S <- .mm(M, t(M)) > 0
  ix <- match(mas, um)
  S[ix, ix, drop = FALSE] * 1
}

.sample_fpc <- function(mv) if (mv$sample$replace) 0 else mv$sample$n / mv$sample$population_n

# estimate, se and interval of a pre rate / similarity
.sampled_value <- function(mv, st, metric, level) {
  fpc <- .sample_fpc(mv)
  if (metric == "similarity") {
    s <- mvc_sample_sim_(st$sample)
    return(.jack_summary(s$est, s$loo, fpc, level, bounds = c(0, 1)))
  }
  cls <- mvc_sample_classes_(st$sample)
  u <- sort(unique(cls))
  F <- .class_fpair(st$engine, u, metric)
  r <- .u_stat_rate(match(cls, u), F, model = mv$sample$model, fpc = fpc, level = level)
  r[c("est", "se", "lo", "hi")]
}

.compatibility_sampled <- function(mv, metrics, level = 0.95) {
  st <- .mvs_state(mv)
  N <- mv$sample$population_n
  nd <- N * (N - 1)
  rows <- lapply(metrics, function(m) {
    v <- .sampled_value(mv, st, m, level)
    data.table(metric = m,
               compatible_dyads = if (m == "similarity") NA_real_ else v$est * nd,
               similarity_sum = if (m == "similarity") v$est * nd else NA_real_,
               n_dyads = nd, rate = v$est, se = v$se, ci_low = v$lo, ci_high = v$hi,
               n_sample = as.numeric(mv$sample$n), population_n = as.numeric(N),
               method = "sampled")
  })
  rbindlist(rows)
}

# Paired Delta U of one resolution (ks, ts) on the drawn models.
.sampled_branch <- function(mv, st, metric, ks, ts, global, pre_sim, level) {
  fpc <- .sample_fpc(mv)
  br <- mvc_sample_branch_(st$sample, as.integer(ks), as.integer(ts), global)
  kept <- br$kept
  nk <- sum(kept)
  if (metric == "similarity") {
    if (nk < 2L) {
      r <- list(est = NA_real_, se = NA_real_, lo = NA_real_, hi = NA_real_, pre = pre_sim$est,
                post = NA_real_, n_kept = nk)
    } else {
      po <- mvc_sample_sim_post_(st$sample, as.integer(ks), as.integer(ts), global)
      js <- .jack_summary(po$est - pre_sim$est, po$loo - pre_sim$loo, fpc, level,
                          bounds = c(-1, 1))
      r <- c(js, list(pre = pre_sim$est, post = po$est, n_kept = nk))
    }
  } else {
    pre <- mvc_sample_classes_(st$sample)
    u <- sort(unique(c(pre, br$post[kept])))
    F <- .class_fpair(st$engine, u, metric)
    r <- .paired_delta_u(match(pre, u), match(pmax(br$post, 0L), u), kept, F, model = mv$sample$model,
                         fpc = fpc, level = level)
  }
  r$forced <- mean(br$forced)
  r$changed <- mean(br$changed)
  r$pruned <- mean(!kept)
  r
}

#' Crux (Delta U) of a sampled multiverse
#'
#' Paired design on the same draws (spec 7.2, sampling study): the pre class of
#' a drawn model and the class of its sibling under the resolution (from the
#' engine; pruned models dropped from the post sample). Delta U of a direction =
#' U(post kept draws) - U(pre all draws), standard error by the delete-one-draw
#' jackknife of the difference, normal interval. Similarity uses the same
#' design with the similarity U-statistic (O(n^2) popcounts in C++).
#'
#' Columns as the exact result, with `delta_u_*` the point estimates (rounded
#' to 6 digits), plus `se`, `ci_low`, `ci_high` (the best direction's raw
#' estimate, not truncated at 0; intervals are clipped to [-1, 1]) and `se_*`, `ci_low_*`, `ci_high_*` per
#' direction, `n_sample`, `population_n`, `method = "sampled"`. Counts that
#' cannot be estimated (`dyads_*`, `post_dyad_count_*`, `n_auxiliary`) are
#' `NA`; `models_changed_*`, `instances_forced_*`, `models_pruned_*` and
#' `post_model_count_*` are estimated population counts (sample fraction times
#' N). Candidate edges come from the status lists (exclusions ignored). Joint
#' sets (`set_size >= 2`) are not available. Rank = rank of the point estimate.
#' @noRd
.find_crux_sampled <- function(mv, mode, metric, set_size, level = 0.95) {
  if (set_size > 1L) stop("joint Delta U (set_size >= 2) is not available for sampled multiverses.", call. = FALSE)
  st <- .mvs_state(mv)
  N <- mv$sample$population_n
  global <- mode == "global"
  fpc <- .sample_fpc(mv)
  ed <- mv$edges
  cand <- which(mvc_sample_candidates_(st$engine, global))
  base <- .sampled_value(mv, st, metric, level)
  pre_sim <- if (metric == "similarity") mvc_sample_sim_(st$sample) else NULL
  nc <- length(cand)
  if (!nc) {
    res <- .crux_empty_single(mode, metric)
    for (nm in c("se", "ci_low", "ci_high")) res[[nm]] <- numeric()
    for (nm in c("se_causal", "se_non_causal", "ci_low_causal", "ci_low_non_causal",
                 "ci_high_causal", "ci_high_non_causal", "n_sample", "population_n")) res[[nm]] <- numeric()
    res[["method"]] <- character()
    return(res)
  }
  br <- lapply(cand, function(k) list(
    causal = .sampled_branch(mv, st, metric, k, 1L, global, pre_sim, level),
    non_causal = .sampled_branch(mv, st, metric, k, 2L, global, pre_sim, level)))
  g <- function(f, d) vapply(br, function(b) b[[d]][[f]], 0)
  # same rounding as the exact crux: round(round(post) - round(baseline))
  rd <- function(d) round(round(g("post", d), 6) - round(base$est, 6), 6)
  dc <- rd("causal")
  dn <- rd("non_causal")
  best <- vapply(seq_len(nc), function(i) .pick_best(dc[i], dn[i]), "")
  use_c <- is.na(dn) | (!is.na(dc) & dc >= dn)           # direction of the best point estimate
  pick <- function(f) ifelse(use_c, g(f, "causal"), g(f, "non_causal"))
  raw <- pick("est")
  frac <- function(f, d) g(f, d) * N
  nk <- function(d) g("n_kept", d)
  feas_c <- nk("causal") >= 2; feas_n <- nk("non_causal") >= 2
  res <- data.table(
    component_id = ed$comp_id[cand], type = "edge", source = ed$source[cand],
    target = ed$target[cand], direction = ed$direction[cand],
    delta_u = round(pmax(0, dc, dn, na.rm = TRUE), 6),
    delta_u_causal = dc, delta_u_non_causal = dn, best_resolution = best,
    dyads_improved = NA_real_, dyads_worsened = NA_real_,
    feasible = feas_c | feas_n, feasible_causal = feas_c, feasible_non_causal = feas_n,
    baseline_compatibility = round(base$est, 6),
    post_compatibility_causal = round(g("post", "causal"), 6),
    post_compatibility_non_causal = round(g("post", "non_causal"), 6),
    compatibility_change_causal = dc, compatibility_change_non_causal = dn,
    models_changed_causal = frac("changed", "causal"), models_changed_non_causal = frac("changed", "non_causal"),
    instances_forced_causal = frac("forced", "causal"), instances_forced_non_causal = frac("forced", "non_causal"),
    mapping_coverage_causal = 1, mapping_coverage_non_causal = 1,
    models_pruned_causal = frac("pruned", "causal"), models_pruned_non_causal = frac("pruned", "non_causal"),
    model_count = N, dyad_count = N * (N - 1),
    post_model_count_causal = N - frac("pruned", "causal"),
    post_model_count_non_causal = N - frac("pruned", "non_causal"),
    post_dyad_count_causal = NA_real_, post_dyad_count_non_causal = NA_real_,
    insufficient_post_models_causal = !feas_c, insufficient_post_models_non_causal = !feas_n,
    dyads_improved_causal = NA_real_, dyads_improved_non_causal = NA_real_,
    dyads_worsened_causal = NA_real_, dyads_worsened_non_causal = NA_real_,
    crux_mode = mode, metric = metric, n_auxiliary = NA_integer_,
    se = pick("se"), ci_low = pick("lo"), ci_high = pick("hi"),
    se_causal = g("se", "causal"), se_non_causal = g("se", "non_causal"),
    ci_low_causal = g("lo", "causal"), ci_low_non_causal = g("lo", "non_causal"),
    ci_high_causal = g("hi", "causal"), ci_high_non_causal = g("hi", "non_causal"),
    n_sample = as.numeric(mv$sample$n), population_n = as.numeric(N), method = "sampled")
  unr <- data.table(component_id = res$component_id, baseline = base$est,
                    post_causal = g("post", "causal"), post_non_causal = g("post", "non_causal"))
  ord <- order(-res$delta_u, res$component_id, method = "radix")
  res <- res[ord]
  .crux_rank_ties(res, "delta_u")   # tie on the point estimates
  attr(res, "unrounded") <- unr[ord]
  res
}
