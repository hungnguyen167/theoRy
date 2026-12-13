# Crux (Delta U) by exact recount of the post collection (spec 7.2-7.6).
# Internal. For every candidate edge and direction the post multiverse is
# built by editing the status matrix and dropping pruned rows (original model
# ids are kept so that pairs stay aligned); post compatibility is
# `compatibility()` on it. Only the profiles of changed rows are recomputed
# (shared cache, memo by signature), all other rows reuse the baseline profile.

.CRUX_TOL <- 1e-12

# value of the pairwise measure for every ordered pair, as an N x N 0/1 matrix
# (diagonal meaningless)
.pair_matrix <- function(models, metric) {
  if (metric == "mas") {
    uk <- unique(models$mas_key)
    sets <- lapply(uk, .split_mas_key)
    f <- matrix(0, length(uk), length(uk))
    for (a in seq_along(uk)) for (b in seq_along(uk)) {
      f[a, b] <- as.numeric(length(intersect(sets[[a]], sets[[b]])) > 0)
    }
    ix <- match(models$mas_key, uk)
    f[ix, ix, drop = FALSE]
  } else {
    id <- models$identified
    z <- models$z_key
    (outer(id, id, "&") & outer(z, z, "==")) * 1
  }
}

.crux_context <- function(mv, metric, profiles, cache) {
  N <- length(mv$model_ids)
  if (N < 2L) stop("find_crux needs at least two models.", call. = FALSE)
  if (is.null(cache)) cache <- new_profile_cache()
  ctx <- list(mv = mv, metric = metric, cache = cache, N = N)
  if (metric == "similarity") {
    ctx$S <- similarity_matrix(mv)
    ctx$base_unr <- .compatibility(mv, metrics = "similarity", backend = "r")$rate
  } else {
    if (is.null(profiles)) profiles <- .profile_models(mv, cache, backend = "r")
    ctx$prof <- profiles
    ctx$F <- .pair_matrix(profiles$models, metric)
    ctx$base_unr <- .compatibility(mv, profiles = profiles, metrics = metric, backend = "r")$rate
  }
  ctx$base <- round(ctx$base_unr, 6)
  ctx$sig <- NULL
  ctx
}

# Remap of the models for a set of (edge column, target code) pairs.
# Returns the post status matrix and the row sets. `joint`: in marginal mode a
# time-blocked causal resolution makes the assignment infeasible instead of
# pruning the model (Python synergy behaviour).
.crux_remap <- function(mv, ks, tg, mode, joint) {
  st <- mv$status
  N <- nrow(st)
  aff_any <- logical(N)
  pruned <- logical(N)
  newst <- st
  for (j in seq_along(ks)) {
    k <- ks[j]; t <- tg[j]
    sk <- st[, k]
    app <- !is.na(sk)
    aff <- if (mode == "marginal") app & sk == 0L else app & sk != t
    if (t == 1L && mv$edges$direction[k] == "->") {
      s <- match(mv$edges$source[k], mv$nodes)
      d <- match(mv$edges$target[k], mv$nodes)
      ts <- mv$timing[, s]; td <- mv$timing[, d]
      blk <- is.na(ts) | is.na(td) | ts >= td
      scope <- if (mode == "marginal") aff else app
      pruned <- pruned | (scope & blk)
    }
    aff_any <- aff_any | aff
    newst[aff, k] <- t
  }
  list(newst = newst, aff = aff_any, pruned = pruned,
       infeasible = joint && mode == "marginal" && any(pruned))
}

.post_mv <- function(mv, keep, newst) {
  post <- mv
  post$kind <- "explicit"   # the matrices are modified: not a product any more
  post$model_ids <- mv$model_ids[keep]
  post$present <- mv$present[keep, , drop = FALSE]
  post$timing <- mv$timing[keep, , drop = FALSE]
  post$status <- newst[keep, , drop = FALSE]
  post
}

.crux_sigs <- function(mv, rows) {
  vapply(rows, function(i) .spec_sig(.mv_spec(mv, i)), "")
}

# One branch: ks, tg define the resolution.
.crux_branch <- function(ctx, ks, tg, mode, joint = FALSE, want_counts = TRUE) {
  mv <- ctx$mv
  N <- ctx$N
  rm <- .crux_remap(mv, ks, tg, mode, joint)
  keep <- !rm$pruned
  Np <- sum(keep)
  out <- list(feasible = FALSE, delta = NA_real_, post = NA_real_, post_unr = NA_real_,
              models_changed = 0L, instances_forced = sum(rm$aff),
              coverage = 1, pruned = sum(rm$pruned), post_models = Np,
              post_dyads = Np * (Np - 1), insufficient = FALSE,
              improved = 0L, worsened = 0L, aux = character(0))
  if (rm$infeasible) return(out)
  if (Np < 2L) {
    out$insufficient <- TRUE
    return(out)
  }
  changed <- keep & rm$aff
  post <- .post_mv(mv, keep, rm$newst)
  loc <- which(changed[keep])
  out$models_changed <- length(loc)
  if (length(loc)) {
    if (is.null(ctx$sig)) stop("internal: baseline signatures missing")
    out$aux <- setdiff(.crux_sigs(post, loc), ctx$sig)
  }
  if (ctx$metric == "similarity") {
    Sp <- similarity_matrix(post)
    post_unr <- (sum(Sp) - sum(diag(Sp))) / (Np * (Np - 1))
    if (want_counts) {
      Sb <- ctx$S[keep, keep, drop = FALSE]
      off <- !diag(Np)
      out$improved <- sum((Sp > Sb + .CRUX_TOL) & off)
      out$worsened <- sum((Sp < Sb - .CRUX_TOL) & off)
    }
  } else {
    pm <- ctx$prof$models[keep]
    X <- mv$exposure; Y <- mv$outcome
    for (i in loc) {
      r <- .profile_spec(.mv_spec(post, i), X, Y, ctx$cache)
      pm$mas_key[i] <- r$mas_key
      pm$identified[i] <- r$identified
    }
    pp <- list(models = pm)
    post_unr <- .compatibility(post, profiles = pp, metrics = ctx$metric, backend = "r")$rate
    if (want_counts) {
      Fp <- .pair_matrix(pm, ctx$metric)
      Fb <- ctx$F[keep, keep, drop = FALSE]
      off <- !diag(Np)
      out$improved <- sum((Fp > Fb + .CRUX_TOL) & off)
      out$worsened <- sum((Fp < Fb - .CRUX_TOL) & off)
    }
  }
  out$feasible <- TRUE
  out$post_unr <- post_unr
  out$post <- round(post_unr, 6)
  out$delta <- round(out$post - ctx$base, 6)
  out
}

# Typed empty results (same columns and types as a non-empty result).
.crux_empty_single <- function(mode, metric) {
  ch <- character(); nu <- numeric(); it <- integer(); lg <- logical()
  res <- data.table(
    component_id = ch, type = ch, source = ch, target = ch, direction = ch,
    delta_u = nu, delta_u_causal = nu, delta_u_non_causal = nu,
    best_resolution = ch, dyads_improved = nu, dyads_worsened = nu,
    feasible = lg, feasible_causal = lg, feasible_non_causal = lg,
    baseline_compatibility = nu,
    post_compatibility_causal = nu, post_compatibility_non_causal = nu,
    compatibility_change_causal = nu, compatibility_change_non_causal = nu,
    models_changed_causal = it, models_changed_non_causal = it,
    instances_forced_causal = it, instances_forced_non_causal = it,
    mapping_coverage_causal = nu, mapping_coverage_non_causal = nu,
    models_pruned_causal = it, models_pruned_non_causal = it,
    model_count = it, dyad_count = nu,
    post_model_count_causal = it, post_model_count_non_causal = it,
    post_dyad_count_causal = nu, post_dyad_count_non_causal = nu,
    insufficient_post_models_causal = lg, insufficient_post_models_non_causal = lg,
    dyads_improved_causal = nu, dyads_improved_non_causal = nu,
    dyads_worsened_causal = nu, dyads_worsened_non_causal = nu,
    crux_mode = ch, metric = ch, n_auxiliary = it, rank = it, tied = lg)
  attr(res, "unrounded") <- data.table(component_id = ch, baseline = nu,
                                       post_causal = nu, post_non_causal = nu)
  res
}

.crux_empty_joint <- function(ctx, mode, metric) {
  ch <- character(); nu <- numeric(); it <- integer()
  res <- data.table(components = ch, assignment = ch, delta_u_joint = nu,
                    delta_u_joint_raw = nu, individual_delta_u = ch, synergy = nu,
                    n_feasible_assignments = it, n_assignments = it,
                    baseline_compatibility = nu, crux_mode = ch, metric = ch, rank = it,
                    tied = logical())
  attr(res, "unrounded") <- data.table(components = ch, baseline = nu, post_best = nu)
  res
}

# Ranks with ties: rows with equal (rounded) values in all of `cols` share
# the minimum rank (1, 1, 1, 4) and `tied` marks rows whose values equal
# another row's. `res` must already be ordered by `cols` (descending); joint
# results rank by delta_u_joint, then synergy.
.crux_rank_ties <- function(res, cols) {
  key <- do.call(paste, lapply(cols, function(cl) sprintf("%.6f", round(res[[cl]], 6))))
  res[, rank := match(key, key)]
  res[, tied := duplicated(key) | duplicated(key, fromLast = TRUE)]
  res
}

# Marginal mode resolves unknown edges only: error if the multiverse has none.
# Called by find_crux() (the internal .find_crux() keeps returning 0 rows).
.crux_unknown_error <- function() {
  stop("mode = \"marginal\" resolves edges whose status is \"unknown\", and no model in ",
       "this multiverse has an unknown edge. Use mode = \"global\", or build the ",
       "multiverse with \"unknown\" in edge_statuses.", call. = FALSE)
}

# FALSE only if the status lists / matrix are known to contain no "unknown".
.mv_lacks_unknown <- function(mv) {
  if (!is.null(mv$edge_statuses)) return(!"unknown" %in% mv$edge_statuses)
  if (!is.null(mv$status)) return(!any(mv$status == 0L, na.rm = TRUE))
  FALSE
}

# Rounded synergy of a joint result: joint delta U minus the sum of the
# members' (floored, rounded) single-edge delta U.
.crux_synergy <- function(joint, indiv_sum) round(joint - indiv_sum, 6)

.pick_best <- function(pd, nd) {
  if (is.na(pd) && is.na(nd)) return("none")
  if (is.na(pd)) return(if (nd > .CRUX_TOL) "non-causal" else "none")
  if (is.na(nd)) return(if (pd > .CRUX_TOL) "causal" else "none")
  if (pd > nd) return(if (pd > .CRUX_TOL) "causal" else "none")
  if (nd > pd) return(if (nd > .CRUX_TOL) "non-causal" else "none")
  if (pd > .CRUX_TOL) "causal" else "none"
}

.crux_candidates <- function(mv, mode) {
  st <- mv$status
  ok <- vapply(seq_len(ncol(st)), function(k) {
    if (mode == "marginal") any(st[, k] == 0L, na.rm = TRUE)
    else !mv$edges$fixed[k] && any(!is.na(st[, k]))
  }, NA)
  which(ok)
}

#' Crux (Delta U) of a multiverse
#'
#' @param mv a `theory_multiverse`.
#' @param mode "marginal" (spec 7.3) or "global" (spec 7.4).
#' @param metric "similarity", "mas" or "identified".
#' @param set_size 1: one row per candidate edge; >= 2: joint Delta U of every
#'   set of that many candidates (spec 7.5').
#' @param profiles,cache baseline profiles and a shared profile cache.
#' @param max_assignments joint mode only: error if the number of
#'   (set, assignment) pairs, `choose(n_candidates, set_size) * 2^set_size`,
#'   exceeds this.
#' @param backend `"native"` (default): C++ engine, crux by class counts (no
#'   N x N matrices; works on product multiverses without matrices); `"r"`:
#'   the Phase 2 reference (needs the model matrices and `dagitty`).
#' @param exact_limit native similarity only: largest N for which exact pair
#'   counts are computed (`dyads_improved` / `dyads_worsened` are `NA` above it).
#' @param pair_budget native similarity only: currently inert. Product collections
#'   without exclusions get exact `dyads_improved` / `dyads_worsened` from a closed
#'   form (no pair loop, cost independent of N); other collections always use the
#'   exact pair method.
#' @param sim_method native similarity only: `"auto"` (closed form for product
#'   collections without exclusions, otherwise exact), `"closed"` or `"exact"`.
#' @param level confidence level of the intervals of a sampled multiverse
#'   (`mode = "sampled"` in `build_multiverse()`; see `.find_crux_sampled()`).
#' @return data.table (`rank` ties share the minimum rank; `tied` flags them;
#'   joint tables have `synergy`); attribute `unrounded` holds the unrounded baseline and
#'   post compatibilities (set_size 1) or the unrounded post value of the best
#'   assignment (set_size >= 2).
#' @noRd
.find_crux <- function(mv, mode = c("global", "marginal"),
                      metric = c("similarity", "mas", "identified"),
                      set_size = 1L, profiles = NULL, cache = NULL,
                      max_assignments = 1e5, backend = c("native", "r"),
                      exact_limit = 2e5, sim_method = c("auto", "closed", "exact"),
                      pair_budget = 1e9, level = 0.95) {
  mode <- match.arg(mode)
  metric <- match.arg(metric)
  backend <- match.arg(backend)
  sim_method <- match.arg(sim_method)
  set_size <- as.integer(set_size)
  if (length(set_size) != 1L || is.na(set_size) || set_size < 1L) {
    stop("set_size must be a positive integer.", call. = FALSE)
  }
  if (identical(mv[["mode"]], "sampled")) return(.find_crux_sampled(mv, mode, metric, set_size, level))
  if (identical(mv[["mode"]], "symbolic") && backend != "native") {
    stop("symbolic mode needs backend = \"native\".", call. = FALSE)
  }
  if (backend == "native") {
    return(.find_crux_native(mv, mode, metric, set_size, profiles, max_assignments,
                             exact_limit, sim_method, pair_budget))
  }
  .mv_need_matrices(mv, "The R backend")
  ctx <- .crux_context(mv, metric, profiles, cache)
  ctx$sig <- .crux_sigs(mv, seq_len(ctx$N))
  cand <- .crux_candidates(mv, mode)
  ed <- mv$edges
  reg <- mv$components
  if (set_size > 1L) {
    if (!is.numeric(max_assignments) || length(max_assignments) != 1L ||
        is.na(max_assignments) || max_assignments < 1) {
      stop("max_assignments must be a positive number.", call. = FALSE)
    }
    if (length(cand) < set_size) {
      warning("set_size (", set_size, ") exceeds the number of candidate edges (",
              length(cand), "); returning an empty result.", call. = FALSE)
      return(.crux_empty_joint(ctx, mode, metric))
    }
    n_assign <- choose(length(cand), set_size) * 2^set_size
    if (set_size > 30L || n_assign > max_assignments) {
      stop("Joint mode would evaluate choose(", length(cand), ", ", set_size, ") * 2^",
           set_size, " = ", format(n_assign, digits = 3), " assignments, exceeding ",
           "max_assignments = ", format(max_assignments), ". Reduce set_size or raise ",
           "max_assignments.", call. = FALSE)
    }
  }

  single <- vector("list", length(cand))
  for (n in seq_along(cand)) {
    k <- cand[n]
    br <- list(causal = .crux_branch(ctx, k, 1L, mode),
               non_causal = .crux_branch(ctx, k, 2L, mode))
    cz <- br$causal; nc <- br$non_causal
    fd <- c(cz$delta, nc$delta)
    fd <- fd[!is.na(fd)]
    best <- .pick_best(cz$delta, nc$delta)
    bb <- switch(best, causal = cz, `non-causal` = nc, none = list(improved = 0L, worsened = 0L))
    row <- data.table(
      component_id = ed$comp_id[k], type = "edge", source = ed$source[k],
      target = ed$target[k], direction = ed$direction[k],
      delta_u = round(max(c(fd, 0)), 6),
      delta_u_causal = cz$delta, delta_u_non_causal = nc$delta,
      best_resolution = best,
      dyads_improved = as.numeric(bb$improved), dyads_worsened = as.numeric(bb$worsened),
      feasible = cz$feasible || nc$feasible,
      feasible_causal = cz$feasible, feasible_non_causal = nc$feasible,
      baseline_compatibility = ctx$base,
      post_compatibility_causal = cz$post, post_compatibility_non_causal = nc$post,
      compatibility_change_causal = cz$delta, compatibility_change_non_causal = nc$delta,
      models_changed_causal = as.integer(cz$models_changed),
      models_changed_non_causal = as.integer(nc$models_changed),
      instances_forced_causal = as.integer(cz$instances_forced),
      instances_forced_non_causal = as.integer(nc$instances_forced),
      mapping_coverage_causal = cz$coverage, mapping_coverage_non_causal = nc$coverage,
      models_pruned_causal = as.integer(cz$pruned), models_pruned_non_causal = as.integer(nc$pruned),
      model_count = ctx$N, dyad_count = ctx$N * (ctx$N - 1),
      post_model_count_causal = as.integer(cz$post_models),
      post_model_count_non_causal = as.integer(nc$post_models),
      post_dyad_count_causal = cz$post_dyads, post_dyad_count_non_causal = nc$post_dyads,
      insufficient_post_models_causal = cz$insufficient,
      insufficient_post_models_non_causal = nc$insufficient,
      dyads_improved_causal = as.numeric(cz$improved), dyads_improved_non_causal = as.numeric(nc$improved),
      dyads_worsened_causal = as.numeric(cz$worsened), dyads_worsened_non_causal = as.numeric(nc$worsened),
      crux_mode = mode, metric = metric,
      n_auxiliary = length(unique(c(cz$aux, nc$aux))))
    attr(row, "unr") <- c(base = ctx$base_unr, causal = cz$post_unr, non_causal = nc$post_unr)
    single[[n]] <- row
  }

  if (set_size == 1L) {
    if (!length(single)) {
      return(.crux_empty_single(mode, metric))
    }
    unr <- do.call(rbind, lapply(single, attr, "unr"))
    res <- rbindlist(single)
    ord <- order(-res$delta_u, res$component_id, method = "radix")
    res <- res[ord]
    unr <- unr[ord, , drop = FALSE]
    .crux_rank_ties(res, "delta_u")
    attr(res, "unrounded") <- data.table(component_id = res$component_id,
                                         baseline = unr[, "base"],
                                         post_causal = unr[, "causal"],
                                         post_non_causal = unr[, "non_causal"])
    return(res)
  }

  # joint Delta U (spec 7.5')
  ids <- ed$comp_id[cand]
  indiv <- vapply(single, function(r) r$delta_u, 0)
  names(indiv) <- ids
  combos <- utils::combn(length(cand), set_size, simplify = FALSE)
  k <- set_size
  na <- 2^k
  rows <- vector("list", length(combos))
  unr <- numeric(length(combos))
  for (n in seq_along(combos)) {
    ci <- combos[[n]]
    best <- NA_real_; best_t <- NULL; best_unr <- NA_real_; nfeas <- 0L; aux <- character(0)
    deltas <- rep(NA_real_, na)
    for (a in seq_len(na) - 1L) {
      t <- 1L + (a %/% 2^(k - seq_len(k))) %% 2
      br <- .crux_branch(ctx, cand[ci], as.integer(t), mode, joint = TRUE, want_counts = FALSE)
      if (!br$feasible) next
      nfeas <- nfeas + 1L
      deltas[a + 1L] <- br$delta
      if (is.na(best) || br$delta > best) {
        best <- br$delta; best_t <- t; best_unr <- br$post_unr
      }
    }
    cid <- ids[ci]
    rows[[n]] <- data.table(
      components = paste(cid, collapse = ";"),
      assignment = if (is.null(best_t)) NA_character_
                   else paste0(cid, "=", ifelse(best_t == 1L, "causal", "non-causal"), collapse = ";"),
      delta_u_joint = round(max(c(best, 0), na.rm = TRUE), 6),
      delta_u_joint_raw = best,
      individual_delta_u = paste0(cid, "=", formatC(indiv[cid], format = "f", digits = 6), collapse = ";"),
      synergy = .crux_synergy(round(max(c(best, 0), na.rm = TRUE), 6), sum(indiv[cid])),
      n_feasible_assignments = as.integer(nfeas), n_assignments = as.integer(na),
      baseline_compatibility = ctx$base, crux_mode = mode, metric = metric)
    unr[n] <- best_unr
  }
  res <- rbindlist(rows)
  ord <- order(-res$delta_u_joint, -res$synergy, res$components, method = "radix")
  res <- res[ord]
  .crux_rank_ties(res, c("delta_u_joint", "synergy"))
  attr(res, "unrounded") <- data.table(components = res$components, baseline = ctx$base_unr,
                                       post_best = unr[ord])
  res
}
