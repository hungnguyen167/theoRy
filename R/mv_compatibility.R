# Compatibility of a multiverse under the three measures (spec 6.2).
# Counts are doubles: exact up to 2^53, so N(N-1) never overflows as an integer would beyond N ~ 46,000.

#' @noRd
.compatibility <- function(mv, profiles = NULL,
                          metrics = c("similarity", "mas", "identified"),
                          backend = c("native", "r"), level = 0.95) {
  backend <- match.arg(backend)
  metrics <- match.arg(metrics, c("similarity", "mas", "identified"), several.ok = TRUE)
  if (identical(mv[["mode"]], "sampled")) return(.compatibility_sampled(mv, metrics, level))
  if (identical(mv[["mode"]], "symbolic")) return(.compatibility_symbolic(mv, metrics))
  if (backend == "native") {
    if (!is.null(profiles) && is.null(profiles$engine)) {
      stop("profiles lack an engine; use .profile_models(backend = \"native\") or backend = \"r\".",
           call. = FALSE)
    }
    return(.compat_exact_cols(.compatibility_native(mv, profiles, metrics), .mv_n(mv)))
  }
  .mv_need_matrices(mv, "The R backend")
  if (is.null(profiles)) profiles <- .profile_models(mv, backend = "r")
  N <- length(mv$model_ids)
  nd <- N * (N - 1)
  rows <- lapply(metrics, function(m) {
    if (m == "similarity") {
      s <- similarity_sum(mv)
      return(data.table(metric = m, compatible_dyads = NA_real_, similarity_sum = s,
                        n_dyads = nd, rate = if (nd > 0) s / nd else NA_real_))
    }
    d <- if (m == "mas") .count_mas_dyads(profiles) else .count_identified_dyads(profiles)
    data.table(metric = m, compatible_dyads = as.numeric(d), similarity_sum = NA_real_,
               n_dyads = nd, rate = if (nd > 0) d / nd else NA_real_)
  })
  .compat_exact_cols(rbindlist(rows), N)
}

# Interval columns of an exact result: no sampling error.
.compat_exact_cols <- function(dt, N) {
  dt[, `:=`(se = 0, ci_low = rate, ci_high = rate, n_sample = as.numeric(N),
            population_n = as.numeric(N), method = "exact")]
  dt
}

# D = sum_{k,l} n_k n_l f(k,l) - sum_k n_k f(k,k), f = share at least one set.
.count_mas_dyads <- function(profiles) {
  keys <- profiles$models$mas_key
  tab <- table(keys)
  k <- names(tab)
  n <- as.numeric(tab)
  sets <- lapply(k, .split_mas_key)
  f <- matrix(0, length(k), length(k))
  for (a in seq_along(k)) for (b in seq_along(k)) {
    f[a, b] <- as.numeric(length(intersect(sets[[a]], sets[[b]])) > 0)
  }
  sum(outer(n, n) * f) - sum(n * diag(f))
}

# D = sum over node sets Z of n_Z (n_Z - 1), identified models only.
.count_identified_dyads <- function(profiles) {
  m <- profiles$models
  z <- m$z_key[m$identified]
  n <- as.numeric(table(z))
  sum(n * (n - 1))
}
