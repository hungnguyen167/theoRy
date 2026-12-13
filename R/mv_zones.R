# MAS zones: adjustment zones (greedy cover of the models by minimal adjustment
# sets) and the zone crux (which edges' statuses go with the zone). Plan:
# docs/internal/0412-mas-zones-plan.md.
#
# Everything works on a *coverage table*, produced per mode by .coverage_minimal()
# (here) or .coverage_valid() (R/mv_safe_sets.R):
#   sets          list of character vectors (candidate sets)
#   groups        data.table(group, n): models (or weight) with the same coverage pattern;
#                 the groups partition all models, groups covered by no set included
#   covers        logical matrix, groups x sets
#   none_n        models covered by no set (the total n of the all-FALSE groups)
#   status_counts data.table(component_id, status, group, n)
#   components    data.table(component_id, source, target, direction) of the edges
#   total, mode, type
#   optional (exact mode)   model_ids, model_group (group of every model)
#   optional (sampled mode) draw_group (group of every draw), fpc, population_n, n_sample;
#                           n is then in units of models (draws x population_n / n_sample)

# status labels of an edge component: 0 unknown, 1 causal / present, 2 non-causal / absent, NA not applicable
.zone_status_label <- function(code, bidirected) {
  lab <- if (bidirected) c("absent", "present", "absent")[code + 1L]
         else c("unknown", "causal", "non-causal")[code + 1L]
  lab[is.na(code)] <- "not applicable"
  lab
}

.zone_components <- function(mv) {
  ed <- mv$edges
  data.table(component_id = ed$comp_id, source = ed$source, target = ed$target, direction = ed$direction)
}

# sorted candidate sets of a vector of MAS collection keys (size, then key, C locale)
.cov_candidates <- function(ukeys) {
  sk <- unique(unlist(lapply(ukeys, .split_mas_key), use.names = FALSE))
  if (!length(sk)) return(list(keys = character(0), sets = list()))
  sets <- lapply(sk, .parse_set_key)
  o <- order(lengths(sets), match(sk, sort(sk, method = "radix")))
  list(keys = sk[o], sets = sets[o])
}

# groups, covers, candidate sets from the MAS collection key of every group
.cov_structure <- function(ukeys) {
  cand <- .cov_candidates(ukeys)
  covers <- matrix(FALSE, length(ukeys), length(cand$keys),
                   dimnames = list(NULL, cand$keys))
  for (g in seq_along(ukeys)) covers[g, ] <- cand$keys %in% .split_mas_key(ukeys[g])
  list(sets = cand$sets, keys = cand$keys, covers = covers)
}

.cov_assemble <- function(ukeys, gn, sc, comps, total, mode, extra = list()) {
  st <- .cov_structure(ukeys)
  out <- list(sets = st$sets, set_keys = st$keys,
              groups = data.table(group = seq_along(ukeys), n = gn, mas_key = ukeys),
              covers = st$covers, none_n = sum(gn[rowSums(st$covers) == 0L]),
              status_counts = sc, components = comps, total = total, mode = mode, type = "minimal")
  # the statuses of every edge add up to the total
  chk <- sc[, .(n = sum(n)), by = component_id]
  if (nrow(chk) && any(abs(chk$n - total) > 1e-9 * max(1, total) + 1e-6)) {
    stop("internal: edge status counts do not add up to the number of models.", call. = FALSE)
  }
  c(out, extra)
}

# status counts of per-model (or per-draw) data: keys -> group, status matrix, weight per row
.cov_from_rows <- function(keys, status, comps, weight, mode, extra = list()) {
  ukeys <- sort(unique(keys), method = "radix")
  gi <- match(keys, ukeys)
  gn <- as.numeric(tabulate(gi, length(ukeys))) * weight
  bi <- comps$direction == "<->"
  sc <- rbindlist(lapply(seq_len(ncol(status)), function(k) {
    d <- data.table(group = gi, code = status[, k])[, .(n = .N * weight), by = .(group, code)]
    d[, `:=`(component_id = comps$component_id[k], status = .zone_status_label(code, bi[k]))]
    d[, code := NULL]
    d
  }))
  setcolorder(sc, c("component_id", "status", "group", "n"))
  if (!nrow(sc)) sc <- data.table(component_id = character(), status = character(), group = integer(), n = numeric())
  sc <- sc[order(match(component_id, comps$component_id), status, group)]
  .cov_assemble(ukeys, gn, sc, comps, length(keys) * weight, mode, extra = c(list(row_group = gi), extra))
}

# class counts with every edge pinned to each status, from the symbolic engine
.cov_symbolic <- function(mv, profiles) {
  profiles <- profiles %||% profile_models(mv)
  ci <- attr(profiles, "classes_internal")
  if (is.null(ci)) ci <- profiles$classes
  ci <- ci[n > 0]
  engine <- .sym_state(mv)$engine
  comps <- .zone_components(mv)
  ukeys <- sort(unique(ci$mas_key), method = "radix")
  gi <- match(ci$mas_key, ukeys)
  gn <- as.numeric(rowsum(as.numeric(ci$n), gi, reorder = TRUE)[, 1])
  bi <- comps$direction == "<->"
  sc <- rbindlist(lapply(seq_len(nrow(comps)), function(k) {
    r <- mvs_pin_counts_(engine, k)$n
    rbindlist(lapply(0:3, function(b) {
      v <- r[[b + 1L]][ci$engine_class + 1L]
      if (!any(v > 0)) return(NULL)
      s <- rowsum(v, gi, reorder = TRUE)
      keep <- s[, 1] > 0
      data.table(component_id = comps$component_id[k],
                 status = .zone_status_label(if (b == 3L) NA_integer_ else b, bi[k]),
                 group = as.integer(rownames(s))[keep], n = s[keep, 1])
    }))
  }))
  sc <- sc[order(match(component_id, comps$component_id), status, group)]
  .cov_assemble(ukeys, gn, sc, comps, sum(gn), "symbolic")
}

# Coverage table of the minimal adjustment sets (type "minimal"); see the header of this file.
.coverage_minimal <- function(mv, profiles = NULL) {
  mode <- mv[["mode"]] %||% "exact"
  comps <- .zone_components(mv)
  if (identical(mode, "symbolic")) return(.cov_symbolic(mv, profiles))
  if (identical(mode, "sampled")) {
    st <- .mvs_state(mv)
    cls <- mvc_sample_classes_(st$sample)
    ct <- .mvc_classes(st$engine, mv$nodes)
    keys <- ct$mas_key[cls + 1L]
    n <- mv$sample$n
    N <- mv$sample$population_n
    cov <- .cov_from_rows(keys, .mv_sample_status(mv), comps, weight = N / n, mode = "sampled",
                          extra = list(population_n = as.numeric(N), n_sample = as.numeric(n),
                                       fpc = .sample_fpc(mv)))
    cov$draw_group <- cov$row_group
    cov$row_group <- NULL
    return(cov)
  }
  if (is.null(mv$status)) {   # a product multiverse that was not materialised: count it symbolically
    if (identical(mv$kind, "product") && !length(mv$excluded)) {
      return(.cov_symbolic(.mv_symbolic(mv), NULL))
    }
    stop("MAS zones need the model matrices or a product multiverse without exclusions ",
         "(build with representation = \"explicit\" or raise materialize_limit).", call. = FALSE)
  }
  profiles <- profiles %||% .profile_models(mv, backend = .mv_backend())
  keys <- if (!is.null(profiles$models)) profiles$models$mas_key
          else if (!is.null(profiles$class_of)) profiles$classes$mas_key[profiles$class_of]
          else stop("profiles do not hold the per-model profiles.", call. = FALSE)
  if (length(keys) != nrow(mv$status)) stop("profiles were computed for a different multiverse.", call. = FALSE)
  cov <- .cov_from_rows(keys, mv$status, comps, weight = 1, mode = "exact")
  cov$model_ids <- mv$model_ids
  cov$model_group <- cov$row_group
  cov$row_group <- NULL
  cov
}

# Greedy cover ----------------------------------------------------------------

# Greedy cover of a coverage table. Returns, per group, the zone index (NA: none or uncovered),
# its role ("zone", "uncovered", "none") and the chosen candidate set indices.
.zones_greedy <- function(cov, max_zones) {
  covers <- cov$covers
  G <- nrow(covers)
  n <- cov$groups$n
  # tie rule: largest coverage, then fewer variables, then the set key (C locale)
  keys <- cov$set_keys %||% vapply(cov$sets, .set_key, "")
  ord <- if (length(cov$sets)) order(lengths(cov$sets), match(keys, sort(keys, method = "radix"))) else integer(0)
  has_cover <- if (ncol(covers)) rowSums(covers) > 0L else rep(FALSE, G)
  remaining <- has_cover
  zone_of <- rep(NA_integer_, G)
  chosen <- integer(0)
  while (length(chosen) < max_zones && any(remaining) && length(ord)) {
    cnt <- as.numeric(crossprod(n * remaining, covers[, ord, drop = FALSE]))
    if (!any(cnt > 0)) break
    # exact and symbolic counts are whole numbers: ties within 0.5; sampled counts are weights
    tol <- if (identical(cov$mode, "sampled")) max(cnt) * 1e-12 else 0.5
    pick <- which(cnt >= max(cnt) - tol)[1L]
    s <- ord[pick]
    new <- remaining & covers[, s]
    chosen <- c(chosen, s)
    zone_of[new] <- length(chosen)
    remaining[new] <- FALSE
  }
  role <- ifelse(!is.na(zone_of), "zone", ifelse(has_cover, "uncovered", "none"))
  list(zone_of = zone_of, role = role, chosen = chosen)
}

.zone_levels <- function(K) c(as.character(seq_len(K)), "uncovered", "none")

.group_zone_label <- function(gr) ifelse(gr$role == "zone", as.character(gr$zone_of), gr$role)

# share, with a standard error in sampled mode (finite-population corrected, as the jackknife
# of a mean of draw indicators); `ind` is the 0/1 indicator per draw
.share_se <- function(ind, fpc) {
  m <- length(ind)
  if (m < 2L) return(NA_real_)
  sqrt((1 - fpc) * stats::var(ind) / m)
}

.zones_table <- function(cov, gr) {
  n <- cov$groups$n
  tot <- cov$total
  K <- length(gr$chosen)
  sampled <- identical(cov$mode, "sampled")
  nz <- vapply(seq_len(K), function(k) sum(n[!is.na(gr$zone_of) & gr$zone_of == k]), 0)
  zt <- data.table(zone = seq_len(K),
                   set = vapply(gr$chosen, function(s) .set_key(cov$sets[[s]]), ""),
                   n_new = nz, share = nz / tot, cum_share = cumsum(nz) / tot)
  if (K == 0L) zt <- data.table(zone = integer(), set = character(), n_new = numeric(),
                                share = numeric(), cum_share = numeric())
  part <- function(sel) {
    nn <- sum(n[sel])
    out <- list(n = nn, share = nn / tot)
    if (sampled) {
      ind <- sel[cov$draw_group]
      out$se <- .share_se(as.numeric(ind), cov$fpc)
    }
    out
  }
  none <- part(gr$role == "none")
  unc <- part(gr$role == "uncovered")
  if (sampled) {
    dz <- gr$zone_of[cov$draw_group]
    zt[, se := vapply(seq_len(K), function(k) .share_se(as.numeric(!is.na(dz) & dz == k), cov$fpc), 0)]
    zt[, cum_se := vapply(seq_len(K), function(k) .share_se(as.numeric(!is.na(dz) & dz <= k), cov$fpc), 0)]
  }
  list(zones = zt, none = none, uncovered = unc)
}

# Contingency tables and association measures --------------------------------------------

.assoc_measures <- function(tab) {
  tab <- tab[rowSums(tab) > 0, colSums(tab) > 0, drop = FALSE]
  r <- nrow(tab); cc <- ncol(tab)
  n <- sum(tab)
  if (r < 2L || cc < 2L || n <= 0) return(c(v = 0, nmi = 0))
  rs <- rowSums(tab); cs <- colSums(tab)
  ex <- outer(rs, cs) / n
  chi2 <- sum((tab - ex)^2 / ex)
  v <- sqrt(chi2 / (n * min(r - 1L, cc - 1L)))
  p <- tab / n
  pr <- rs / n; pc <- cs / n
  nz <- p > 0
  mi <- sum(p[nz] * log(p[nz] / outer(pr, pc)[nz]))
  hs <- -sum(pr * log(pr)); hz <- -sum(pc * log(pc))
  nmi <- mi / min(hs, hz)
  c(v = min(1, max(0, v)), nmi = min(1, max(0, nmi)))
}

.zone_crux_tables <- function(cov, gr, K) {
  lev <- .zone_levels(K)
  zl <- .group_zone_label(gr)
  sc <- copy(cov$status_counts)
  sc[, zone := zl[group]]
  agg <- sc[, .(n = sum(n)), by = .(component_id, status, zone)]
  tabs <- lapply(cov$components$component_id, function(id) {
    a <- agg[component_id == id]
    st <- sort(unique(a$status), method = "radix")
    m <- matrix(0, length(st), length(lev), dimnames = list(status = st, zone = lev))
    if (nrow(a)) m[cbind(match(a$status, st), match(a$zone, lev))] <- a$n
    m
  })
  names(tabs) <- cov$components$component_id
  tabs
}

.zone_crux_table <- function(cov, gr, K) {
  tabs <- .zone_crux_tables(cov, gr, K)
  comps <- cov$components
  ms <- t(vapply(tabs, .assoc_measures, c(v = 0, nmi = 0)))
  if (!nrow(comps)) ms <- matrix(0, 0, 2, dimnames = list(NULL, c("v", "nmi")))
  res <- data.table(component = comps$component_id,
                    edge = paste(comps$source, comps$direction, comps$target),
                    cramers_v = unname(ms[, "v"]), nmi = unname(ms[, "nmi"]),
                    method = cov$mode)
  o <- order(-round(res$cramers_v, 12), -round(res$nmi, 12), res$component, method = "radix")
  res <- res[o]
  key <- paste(round(res$cramers_v, 12), round(res$nmi, 12))
  res[, rank := match(key, key)]
  res[, tied := duplicated(key) | duplicated(key, fromLast = TRUE)]
  setcolorder(res, c("rank", "tied"))
  attr(res, "tables") <- tabs[res$component]
  attr(res, "type") <- cov$type
  attr(res, "estimated") <- identical(cov$mode, "sampled")
  class(res) <- c("theory_zone_crux", class(res))
  res
}

# Public API ------------------------------------------------------------------------------

#' Adjustment zones: which sets cover the models
#'
#' Models of a multiverse differ in which sets of variables allow an unbiased
#' estimate of the effect of the exposure on the outcome. `mas_zones()` asks
#' for the few sets that serve most models. A *zone* is an adjustment set; the
#' zones are chosen greedily: the first is the set that is valid for the most
#' models, the second the set that is valid for the most of the remaining
#' models, and so on, until no set covers a remaining model or `max_zones` is
#' reached. Every model belongs to the first zone that covers it.
#'
#' With `type = "minimal"` a set covers a model if it is one of the model's
#' minimal adjustment sets (see [profile_models()]); the candidate sets are
#' all sets that occur in the minimal-set collection of some model. With
#' `type = "valid"` a set covers a model if it is a valid adjustment set in
#' every completion of the model (candidates: `candidates`, or all subsets of
#' the observed variables).
#'
#' Ties between sets that cover equally many remaining models are broken by
#' fewer variables, then by the set's text key (C locale). Models for which
#' no candidate set is valid (`<none>`) are reported as `none`; models that
#' some set covers but no chosen zone does (the cover stopped at `max_zones`)
#' as `uncovered`.
#'
#' Exact and symbolic counts are exact (symbolic: from class counts, without
#' listing models). In sampled mode the cover is computed on the drawn models;
#' `n_new` is the estimated number of models, and `share` comes with a
#' standard error `se` (and `cum_se` for the cumulative share), the same
#' finite-population-corrected standard error as for a proportion of the
#' draws.
#'
#' @param mv A `theory_multiverse` (exact, sampled or symbolic).
#' @param type `"minimal"` (zones of minimal adjustment sets) or `"valid"`
#'   (zones of valid adjustment sets).
#' @param candidates `type = "valid"` only: a list of character vectors, the
#'   candidate sets. Default: every subset of the observed variables other
#'   than exposure and outcome, if there are at most `max_candidates`.
#' @param max_zones Maximum number of zones (a whole number; `Inf` for no limit).
#' @param max_candidates `type = "valid"` only: error if the default candidate
#'   list would be longer than this.
#' @param profiles Optional result of [profile_models()] for the same
#'   multiverse (exact and symbolic mode; saves recomputation).
#'
#' @return An object of class `"theory_zones"`, a list with
#'   \describe{
#'   \item{`zones`}{A data.table: `zone`, `set` (a set key such as "M,Z" in braces), `n_new` (models
#'     newly covered), `share`, `cum_share`; sampled mode adds `se` and
#'     `cum_se`.}
#'   \item{`none`, `uncovered`}{Lists with `n` and `share` (and `se` when
#'     sampled): models without any valid set, and models covered by a
#'     candidate set that is not a zone.}
#'   \item{`assignment`}{Exact mode, up to 100,000 models: a data.table with
#'     `model_id`, `zone` (`NA` for none and uncovered) and `where` (`"zone"`,
#'     `"uncovered"` or `"none"`); otherwise `NULL`.}
#'   \item{`sets`}{The zone sets as a list of character vectors.}
#'   \item{`type`, `mode`, `n_models`, `settings`}{What was computed.}
#'   }
#'   The coverage table used by [zone_crux()] is kept in `coverage`.
#'
#' @seealso [zone_crux()], [plot_mas_zones()], [profile_models()]
#'
#' @examples
#' z <- mas_zones(asta_table1)
#' z
#' z$zones
#'
#' @export
mas_zones <- function(mv, type = c("minimal", "valid"), candidates = NULL, max_zones = 10L,
                      max_candidates = 4096L, profiles = NULL) {
  .check_mv(mv)
  type <- match.arg(type)
  if (!is.numeric(max_zones) || length(max_zones) != 1L || is.na(max_zones) || max_zones < 1 ||
      (is.finite(max_zones) && max_zones != round(max_zones))) {
    stop("max_zones must be a positive whole number (or Inf for no limit).", call. = FALSE)
  }
  max_zones <- if (is.finite(max_zones) && max_zones < .Machine$integer.max) as.integer(max_zones)
               else .Machine$integer.max
  if (!is.numeric(max_candidates) || length(max_candidates) != 1L || is.na(max_candidates) || max_candidates < 1) {
    stop("max_candidates must be a positive integer.", call. = FALSE)
  }
  if (!is.null(profiles) && !is.list(profiles)) stop("profiles must be a result of profile_models().", call. = FALSE)
  if (!is.null(profiles) && (type == "valid" || identical(mv[["mode"]], "sampled"))) {
    warning("profiles are not used ", if (type == "valid") "with type = \"valid\"" else "in sampled mode",
            "; ignored.", call. = FALSE)
    profiles <- NULL
  }
  if (type == "minimal") {
    if (!is.null(candidates)) warning("candidates are only used with type = \"valid\".", call. = FALSE)
    cov <- .coverage_minimal(mv, profiles)
  } else {
    if (!exists(".coverage_valid", mode = "function")) {
      stop("type = \"valid\" is not available yet (.coverage_valid() is missing).", call. = FALSE)
    }
    cov <- .coverage_valid(mv, candidates, max_candidates)
    cov$type <- "valid"
  }
  gr <- .zones_greedy(cov, max_zones)
  tb <- .zones_table(cov, gr)
  assignment <- NULL
  if (!is.null(cov$model_group) && length(cov$model_group) <= 1e5) {
    g <- cov$model_group
    assignment <- data.table(model_id = cov$model_ids, zone = gr$zone_of[g], where = gr$role[g])
  }
  K <- length(gr$chosen)
  out <- list(zones = tb$zones, none = tb$none, uncovered = tb$uncovered, assignment = assignment,
              sets = lapply(gr$chosen, function(s) cov$sets[[s]]),
              type = type, mode = cov$mode, n_models = cov$total,
              settings = list(max_zones = as.integer(max_zones), max_candidates = as.integer(max_candidates),
                              n_candidates = length(cov$sets), n_groups = nrow(cov$groups),
                              candidates = candidates),
              coverage = cov, group_zone = gr)
  class(out) <- c("theory_zones", "list")
  out
}

.zones_fmt_share <- function(x, se = NULL) {
  s <- paste0(format(round(100 * x, 1), nsmall = 1, trim = TRUE), "%")
  if (!is.null(se)) s <- paste0(s, ifelse(is.na(se), "", paste0(" (se ", format(round(100 * se, 1), nsmall = 1, trim = TRUE), ")")))
  s
}

#' @export
format.theory_zones <- function(x, ...) {
  K <- nrow(x$zones)
  paste0("<theory_zones> ", x$type, " sets, ", x$mode, " mode, ", .fmt_n(x$n_models), " models: ",
         K, if (K == 1L) " zone covers " else " zones cover ",
         .zones_fmt_share(if (K) x$zones$cum_share[K] else 0))
}

#' @export
print.theory_zones <- function(x, ...) {
  cat(format(x), "\n", sep = "")
  se <- if ("se" %in% names(x$zones)) x$zones$se
  if (nrow(x$zones)) {
    d <- data.frame(zone = x$zones$zone, set = x$zones$set,
                    n_new = .fmt_n(if (identical(x$mode, "sampled")) round(x$zones$n_new, 1) else x$zones$n_new),
                    share = .zones_fmt_share(x$zones$share, se),
                    cum_share = .zones_fmt_share(x$zones$cum_share), stringsAsFactors = FALSE)
    if (identical(x$mode, "sampled")) d$n_new <- paste0("~", d$n_new)
    print(d, row.names = FALSE, right = FALSE)
  } else cat("  no zones (no model has a covering set)\n")
  for (w in c("uncovered", "none")) {
    v <- x[[w]]
    if (w == "uncovered" && v$n <= 0) next
    if (identical(x$mode, "sampled")) v$n <- round(v$n, 1)
    cat("  ", w, ": ", .fmt_n(v$n), " models (", .zones_fmt_share(v$share, v$se), ")",
        if (w != "none") " (covered only by sets beyond max_zones)"
        else if (identical(x$type, "valid")) " (no candidate set is valid)"
        else " (no common minimal adjustment set)", "\n", sep = "")
  }
  if (identical(x$mode, "sampled")) cat("  sampled mode: counts and shares are estimates\n")
  invisible(x)
}

#' Zone crux: which edges go with the adjustment zone
#'
#' For every edge, cross-tabulates the models' status of the edge (causal,
#' unknown, non-causal, or present / absent for bidirected edges, and
#' `not applicable` when an end point is absent) with the model's zone (the
#' zones of [mas_zones()], plus `uncovered` and `none`). Edges are ranked by
#' Cramer's V of the table, ties by the normalised mutual information, then by
#' component id. An edge that every model gives the same status (for example
#' a fixed edge) has V = 0.
#'
#' The normalised mutual information is MI / min(H(status), H(zone)), natural
#' logarithms; 0 if either entropy is 0. In symbolic mode the tables are exact
#' (class counts with the edge pinned to each status, one counting run per
#' edge). In sampled mode V and NMI are plug-in estimates from the weighted
#' sample (no standard errors).
#'
#' @param x A `theory_zones` object from [mas_zones()], or a
#'   `theory_multiverse`, in which case `...` are passed to [mas_zones()].
#' @param ... Arguments of [mas_zones()] when `x` is a multiverse.
#'
#' @return An object of class `"theory_zone_crux"`, a data.table with `rank`,
#'   `component`, `edge`, `cramers_v`, `nmi` and `method`. The contingency
#'   tables (status by zone, one matrix per edge, in rank order) are in
#'   `attr(, "tables")`.
#'
#' @seealso [mas_zones()], [find_crux()]
#'
#' @examples
#' zc <- zone_crux(asta_table1)
#' zc
#' attr(zc, "tables")[[1]]
#'
#' @export
zone_crux <- function(x, ...) {
  if (inherits(x, "theory_multiverse")) x <- mas_zones(x, ...)
  else if (length(list(...))) warning("... is only used when x is a multiverse.", call. = FALSE)
  if (!inherits(x, "theory_zones")) stop("x must be a theory_zones object or a theory_multiverse.", call. = FALSE)
  .zone_crux_table(x$coverage, x$group_zone, length(x$group_zone$chosen))
}

#' @export
format.theory_zone_crux <- function(x, ...) {
  paste0("<theory_zone_crux> ", nrow(x), " edge", if (nrow(x) != 1L) "s", ", ",
         attr(x, "type") %||% "minimal", " zones", if (isTRUE(attr(x, "estimated"))) " (sample estimates)")
}

#' @export
print.theory_zone_crux <- function(x, n = 10L, ...) {
  need <- c("rank", "component", "edge", "cramers_v", "nmi")
  if (!all(need %in% names(x))) return(NextMethod())
  cat(format(x), "\n", sep = "")
  top <- as.data.frame(x)[seq_len(min(n, nrow(x))), , drop = FALSE]
  if (nrow(top)) {
    rk <- if ("tied" %in% names(top)) paste0(top$rank, ifelse(top$tied, "=", "")) else top$rank
    out <- data.frame(rank = rk, component = top$component, edge = top$edge,
                      cramers_v = format(round(top$cramers_v, 4), nsmall = 4),
                      nmi = format(round(top$nmi, 4), nsmall = 4), stringsAsFactors = FALSE)
    print(out, row.names = FALSE, right = FALSE)
  }
  if (nrow(x) > nrow(top)) cat("  ... ", nrow(x) - nrow(top), " more row(s)\n", sep = "")
  invisible(x)
}
