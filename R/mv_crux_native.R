# Crux (Delta U) by class counts, native backend (spec 7.6; C++ in
# src/mv_engine.cpp, `mvc_crux_`; design note docs/internal/0312-phase3-engine.md,
# section "Crux"). Same output contract as the Phase 2 reference in R/mv_crux.R
# (`backend = "r"`). Internal.

# count column type: integer while it fits, double beyond
.crux_cnt <- function(x, N) if (N < .Machine$integer.max) as.integer(x) else as.numeric(x)

# Evaluate accumulators (one per (edge set, target set)) through the engine.
.crux_native_eval <- function(engine, ks, ts, group, n_groups, global, joint, metric,
                              want_counts, want_aux, base_sum, sim_method, exact_limit, pair_budget,
                              symbolic = FALSE) {
  (if (symbolic) mvs_crux_ else mvc_crux_)(engine, ks, ts, as.integer(group), as.integer(n_groups), global, joint, metric,
            want_counts, want_aux, base_sum, sim_method, exact_limit, pair_budget)
}

# post unrounded value, delta (rounded as in the R reference) of accumulators
.crux_native_post <- function(ev, base) {
  Np <- ev$post_n
  unr <- ifelse(ev$feasible, ev$post_stat / (Np * (Np - 1)), NA_real_)
  post <- round(unr, 6)
  list(unr = unr, post = post, delta = round(post - base, 6))
}

.find_crux_native <- function(mv, mode, metric, set_size, profiles, max_assignments,
                              exact_limit, sim_method, pair_budget) {
  N <- .mv_n(mv)
  if (N < 2L) stop("find_crux needs at least two models.", call. = FALSE)
  sym <- identical(mv[["mode"]], "symbolic")   # Phase 4: counts from src/mv_symbolic.cpp
  engine <- if (sym) .sym_state(mv)$engine
            else if (!is.null(profiles$engine)) profiles$engine else .mvc_new(mv)
  if (!sym && .mvc_n(engine) != N) stop("profiles were computed for a different multiverse.", call. = FALSE)
  global <- mode == "global"
  nd <- N * (N - 1)
  base_sum <- NA_real_
  if (metric == "similarity") {
    sm <- .mvc_sim_sum(mv, engine, method = if (sym) "closed" else sim_method, exact_limit = exact_limit)
    base_sum <- as.numeric(sm)
    base_unr <- base_sum / nd
  } else {
    cc <- if (sym) mvs_compat_(engine) else mvc_compat_(engine)
    base_unr <- (if (metric == "mas") cc$mas else cc$identified) / nd
  }
  base <- round(base_unr, 6)
  cand <- which(mvc_crux_candidates_(engine, global))
  ed <- mv$edges

  if (set_size > 1L) {
    if (!is.numeric(max_assignments) || length(max_assignments) != 1L ||
        is.na(max_assignments) || max_assignments < 1) {
      stop("max_assignments must be a positive number.", call. = FALSE)
    }
    if (length(cand) < set_size) {
      warning("set_size (", set_size, ") exceeds the number of candidate edges (",
              length(cand), "); returning an empty result.", call. = FALSE)
      return(.crux_empty_joint(NULL, mode, metric))
    }
    n_assign <- choose(length(cand), set_size) * 2^set_size
    if (set_size > 30L || n_assign > max_assignments) {
      stop("Joint mode would evaluate choose(", length(cand), ", ", set_size, ") * 2^",
           set_size, " = ", format(n_assign, digits = 3), " assignments, exceeding ",
           "max_assignments = ", format(max_assignments), ". Reduce set_size or raise ",
           "max_assignments.", call. = FALSE)
    }
  }
  nc <- length(cand)

  # single-edge branches (also the individual deltas of the joint table)
  single <- NULL
  if (nc) {
    counts <- set_size == 1L
    ks <- rep(as.list(as.integer(cand)), each = 2L)
    ts <- rep(list(1L, 2L), times = nc)
    ev <- .crux_native_eval(engine, ks, ts, rep(seq_len(nc), each = 2L), nc, global, FALSE, metric,
                            counts, counts, base_sum, sim_method, exact_limit, pair_budget, sym)
    pp <- .crux_native_post(ev, base)
    ic <- seq(1L, 2L * nc, by = 2L)
    inc <- ic + 1L
    dc <- pp$delta[ic]; dn <- pp$delta[inc]
    single <- list(ev = ev, pp = pp, ic = ic, inc = inc, dc = dc, dn = dn,
                   delta_u = round(pmax(0, dc, dn, na.rm = TRUE), 6))
  }

  if (set_size == 1L) {
    if (!nc) return(.crux_empty_single(mode, metric))
    ev <- single$ev; pp <- single$pp; ic <- single$ic; inc <- single$inc
    dc <- single$dc; dn <- single$dn
    best <- vapply(seq_len(nc), function(i) .pick_best(dc[i], dn[i]), "")
    imp <- ifelse(best == "causal", ev$improved[ic], ifelse(best == "non-causal", ev$improved[inc], 0))
    wor <- ifelse(best == "causal", ev$worsened[ic], ifelse(best == "non-causal", ev$worsened[inc], 0))
    cn <- function(x) .crux_cnt(x, N)
    npc <- ev$post_n[ic]; npn <- ev$post_n[inc]
    res <- data.table(
      component_id = ed$comp_id[cand], type = "edge", source = ed$source[cand],
      target = ed$target[cand], direction = ed$direction[cand],
      delta_u = single$delta_u, delta_u_causal = dc, delta_u_non_causal = dn,
      best_resolution = best, dyads_improved = as.numeric(imp), dyads_worsened = as.numeric(wor),
      feasible = ev$feasible[ic] | ev$feasible[inc],
      feasible_causal = ev$feasible[ic], feasible_non_causal = ev$feasible[inc],
      baseline_compatibility = base,
      post_compatibility_causal = pp$post[ic], post_compatibility_non_causal = pp$post[inc],
      compatibility_change_causal = dc, compatibility_change_non_causal = dn,
      models_changed_causal = cn(ev$changed[ic]), models_changed_non_causal = cn(ev$changed[inc]),
      instances_forced_causal = cn(ev$forced[ic]), instances_forced_non_causal = cn(ev$forced[inc]),
      mapping_coverage_causal = 1, mapping_coverage_non_causal = 1,
      models_pruned_causal = cn(ev$pruned[ic]), models_pruned_non_causal = cn(ev$pruned[inc]),
      model_count = .crux_cnt(N, N), dyad_count = nd,
      post_model_count_causal = cn(npc), post_model_count_non_causal = cn(npn),
      post_dyad_count_causal = npc * (npc - 1), post_dyad_count_non_causal = npn * (npn - 1),
      insufficient_post_models_causal = ev$insufficient[ic],
      insufficient_post_models_non_causal = ev$insufficient[inc],
      dyads_improved_causal = as.numeric(ev$improved[ic]),
      dyads_improved_non_causal = as.numeric(ev$improved[inc]),
      dyads_worsened_causal = as.numeric(ev$worsened[ic]),
      dyads_worsened_non_causal = as.numeric(ev$worsened[inc]),
      crux_mode = mode, metric = metric, n_auxiliary = as.integer(ev$aux))
    unr <- data.table(component_id = res$component_id, baseline = base_unr,
                      post_causal = pp$unr[ic], post_non_causal = pp$unr[inc])
    ord <- order(-res$delta_u, res$component_id, method = "radix")
    res <- res[ord]
    .crux_rank_ties(res, "delta_u")
    attr(res, "unrounded") <- unr[ord]
    return(res)
  }

  # joint Delta U (spec 7.5')
  ids <- ed$comp_id[cand]
  indiv <- single$delta_u
  names(indiv) <- ids
  k <- set_size
  na <- 2^k
  combos <- utils::combn(nc, k, simplify = FALSE)
  nco <- length(combos)
  tmat <- vapply(seq_len(na) - 1, function(a) 1L + as.integer((a %/% 2^(k - seq_len(k))) %% 2),
                 integer(k))
  tmat <- matrix(tmat, nrow = k)
  ks <- vector("list", nco * na)
  ts <- vector("list", nco * na)
  for (n in seq_len(nco)) {
    ke <- as.integer(cand[combos[[n]]])
    for (a in seq_len(na)) {
      i <- (n - 1L) * na + a
      ks[[i]] <- ke
      ts[[i]] <- tmat[, a]
    }
  }
  ev <- .crux_native_eval(engine, ks, ts, seq_along(ks), 0L, global, TRUE, metric,
                          FALSE, FALSE, base_sum, sim_method, exact_limit, pair_budget, sym)
  pp <- .crux_native_post(ev, base)
  D <- matrix(pp$delta, nrow = na)
  U <- matrix(pp$unr, nrow = na)
  Fm <- matrix(ev$feasible, nrow = na)
  rows <- vector("list", nco)
  unr <- numeric(nco)
  for (n in seq_len(nco)) {
    d <- D[, n]
    nfeas <- sum(Fm[, n])
    if (nfeas) {
      bi <- which.max(replace(d, is.na(d), -Inf))
      best <- d[bi]; best_t <- tmat[, bi]; best_unr <- U[bi, n]
    } else {
      best <- NA_real_; best_t <- NULL; best_unr <- NA_real_
    }
    cid <- ids[combos[[n]]]
    rows[[n]] <- data.table(
      components = paste(cid, collapse = ";"),
      assignment = if (is.null(best_t)) NA_character_
                   else paste0(cid, "=", ifelse(best_t == 1L, "causal", "non-causal"), collapse = ";"),
      delta_u_joint = round(max(c(best, 0), na.rm = TRUE), 6),
      delta_u_joint_raw = best,
      individual_delta_u = paste0(cid, "=", formatC(indiv[cid], format = "f", digits = 6), collapse = ";"),
      synergy = .crux_synergy(round(max(c(best, 0), na.rm = TRUE), 6), sum(indiv[cid])),
      n_feasible_assignments = as.integer(nfeas), n_assignments = as.integer(na),
      baseline_compatibility = base, crux_mode = mode, metric = metric)
    unr[n] <- best_unr
  }
  res <- rbindlist(rows)
  ord <- order(-res$delta_u_joint, -res$synergy, res$components, method = "radix")
  res <- res[ord]
  .crux_rank_ties(res, c("delta_u_joint", "synergy"))
  attr(res, "unrounded") <- data.table(components = res$components, baseline = base_unr,
                                       post_best = unr[ord])
  res
}
