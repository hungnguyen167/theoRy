# MAS zones (R/mv_zones.R, R/plot_mas_zones.R): a brute-force pure-R reference on small random
# multiverses (enumerate the models, read the MAS collections, greedy cover by hand,
# contingency tables with base R), exact = reference, symbolic = exact, sampled shares and
# standard errors, edge cases, the tie rule.

.LONG <- identical(Sys.getenv("THEORY_LONG_TESTS"), "true")

# ---- brute-force reference ----------------------------------------------------------------
.zlab <- function(code, bi) {
  if (is.na(code)) return("not applicable")
  if (bi) c("absent", "present", "absent")[code + 1L] else c("unknown", "causal", "non-causal")[code + 1L]
}

.ref_assoc <- function(tab) {
  tab <- tab[rowSums(tab) > 0, colSums(tab) > 0, drop = FALSE]
  if (nrow(tab) < 2L || ncol(tab) < 2L) return(c(v = 0, nmi = 0))
  n <- sum(tab)
  x2 <- suppressWarnings(stats::chisq.test(tab, correct = FALSE)$statistic)
  v <- sqrt(unname(x2) / (n * min(nrow(tab) - 1L, ncol(tab) - 1L)))
  H <- function(m) { p <- m / sum(m); -sum(p[p > 0] * log(p[p > 0])) }
  mi <- H(rowSums(tab)) + H(colSums(tab)) - H(as.vector(tab))
  c(v = v, nmi = max(0, mi) / min(H(rowSums(tab)), H(colSums(tab))))
}

ref_zones <- function(mv, max_zones = 10L) {
  prof <- profile_models(mv)$models
  N <- nrow(prof)
  msets <- lapply(prof$mas_key, function(k) if (identical(k, "<none>")) character(0) else strsplit(k, "|", fixed = TRUE)[[1]])
  cand <- unique(unlist(msets))
  nv <- function(s) if (identical(s, "{}")) 0L else lengths(regmatches(s, gregexpr(",", s))) + 1L
  remaining <- which(lengths(msets) > 0)
  zone <- rep(NA_integer_, N)
  chosen <- character(0)
  while (length(chosen) < max_zones && length(remaining)) {
    cov <- vapply(cand, function(s) sum(vapply(msets[remaining], function(m) s %in% m, NA)), 0)
    ok <- cov > 0
    if (!any(ok)) break
    best <- cand[ok & cov == max(cov)]
    vars <- vapply(best, nv, 0L)
    best <- best[vars == min(vars)]
    best <- sort(best, method = "radix")[1]
    chosen <- c(chosen, best)
    hit <- remaining[vapply(msets[remaining], function(m) best %in% m, NA)]
    zone[hit] <- length(chosen)
    remaining <- setdiff(remaining, hit)
  }
  where <- ifelse(!is.na(zone), "zone", ifelse(lengths(msets) > 0, "uncovered", "none"))
  K <- length(chosen)
  lev <- c(as.character(seq_len(K)), "uncovered", "none")
  zl <- ifelse(!is.na(zone), as.character(zone), where)
  ed <- mv$edges
  tabs <- lapply(seq_len(nrow(ed)), function(k) {
    lab <- vapply(mv$status[, k], .zlab, "", bi = ed$direction[k] == "<->")
    st <- sort(unique(lab), method = "radix")
    m <- matrix(0, length(st), length(lev), dimnames = list(status = st, zone = lev))
    for (i in seq_len(N)) m[lab[i], zl[i]] <- m[lab[i], zl[i]] + 1
    m
  })
  names(tabs) <- ed$comp_id
  ms <- t(vapply(tabs, .ref_assoc, c(v = 0, nmi = 0)))
  list(sets = chosen, n_new = vapply(seq_len(K), function(k) sum(zone == k, na.rm = TRUE), 0),
       none = sum(where == "none"), uncovered = sum(where == "uncovered"), model_ids = prof$model_id,
       zone = zone, where = where, tables = tabs, v = ms[, "v"], nmi = ms[, "nmi"])
}

expect_zones_equal_ref <- function(mv, max_zones = 10L, info = "") {
  z <- mas_zones(mv, max_zones = max_zones)
  r <- ref_zones(mv, max_zones)
  N <- length(mv)
  expect_identical(z$zones$set, r$sets, info = info)
  expect_equal(z$zones$n_new, r$n_new, info = info)
  expect_equal(z$zones$share, r$n_new / N, info = info)
  expect_equal(z$zones$cum_share, cumsum(r$n_new) / N, info = info)
  expect_equal(z$none$n, r$none, info = info)
  expect_equal(z$uncovered$n, r$uncovered, info = info)
  expect_equal(sum(z$zones$n_new) + z$none$n + z$uncovered$n, N, info = info)
  expect_identical(z$assignment$model_id, r$model_ids, info = info)
  expect_identical(z$assignment$zone, r$zone, info = info)
  expect_identical(z$assignment$where, r$where, info = info)
  zc <- zone_crux(z)
  tb <- attr(zc, "tables")
  expect_setequal(names(tb), names(r$tables))
  for (id in names(r$tables)) {
    expect_equal(unclass(tb[[id]]), unclass(r$tables[[id]]), ignore_attr = TRUE, info = paste(info, id))
    expect_identical(dimnames(tb[[id]])$status, dimnames(r$tables[[id]])$status, info = paste(info, id))
  }
  expect_equal(zc$cramers_v[match(names(r$v), zc$component)], unname(r$v), tolerance = 1e-9, info = info)
  expect_equal(zc$nmi[match(names(r$nmi), zc$component)], unname(r$nmi), tolerance = 1e-9, info = info)
  expect_false(is.unsorted(rev(round(zc$cramers_v, 12))), info = info)
  key <- paste(round(zc$cramers_v, 12), round(zc$nmi, 12))
  expect_identical(zc$rank, match(key, key))
  expect_identical(zc$tied, duplicated(key) | duplicated(key, fromLast = TRUE))
  invisible(z)
}

test_that("exact mode equals the brute-force reference on random multiverses", {
  nseed <- if (.LONG) 120L else 25L
  nz <- 0L
  for (sd in seq_len(nseed)) {
    mv <- random_multiverse(sd, max_models = 60)
    z <- expect_zones_equal_ref(mv, 10L, info = paste("seed", sd))
    if (sd %% 3 == 0) expect_zones_equal_ref(mv, 1L, info = paste("seed", sd, "max_zones 1"))
    if (sd %% 5 == 0) expect_zones_equal_ref(mv, 2L, info = paste("seed", sd, "max_zones 2"))
    nz <- nz + nrow(z$zones)
  }
  expect_gt(nz, nseed)
})

test_that("asta_table1 and a four-node registry equal the reference", {
  expect_zones_equal_ref(asta_table1)
  reg <- build_component_registry(c("Z", "X", "M", "Y"), timing = c(1, 2, 3, 4), exposure = "X", outcome = "Y")
  mv <- build_multiverse(reg, edge_statuses = .three_statuses)
  z <- expect_zones_equal_ref(mv)
  expect_identical(z$zones$set, c("{}", "{Z}"))
  expect_equal(z$none$n, 99)
})

# ---- symbolic = exact -----------------------------------------------------------------------
test_that("symbolic mode gives the exact zones and contingency tables", {
  nseed <- if (.LONG) 80L else 15L
  used <- 0L
  for (sd in seq_len(nseed)) {
    r <- random_registry(500L + sd, max_models = if (.LONG) 600 else 250)
    mv <- build_multiverse(r$registry, r$edge_statuses, r$bidirected_statuses, representation = "explicit")
    sy <- build_multiverse(r$registry, r$edge_statuses, r$bidirected_statuses, mode = "symbolic")
    expect_identical(as.numeric(length(sy)), as.numeric(length(mv)))
    ze <- mas_zones(mv); zs <- mas_zones(sy)
    info <- paste("seed", sd)
    expect_identical(zs$zones$set, ze$zones$set, info = info)
    expect_equal(zs$zones$n_new, ze$zones$n_new, info = info)
    expect_equal(zs$zones$cum_share, ze$zones$cum_share, info = info)
    expect_equal(zs$none$n, ze$none$n, info = info)
    expect_equal(zs$uncovered$n, ze$uncovered$n, info = info)
    expect_null(zs$assignment)
    ce <- zone_crux(ze); cs <- zone_crux(zs)
    expect_identical(cs$component, ce$component, info = info)
    expect_equal(cs$cramers_v, ce$cramers_v, info = info)
    expect_equal(cs$nmi, ce$nmi, info = info)
    expect_identical(attr(cs, "tables"), attr(ce, "tables"), info = info)
    z2 <- mas_zones(mv, max_zones = 2L); s2 <- mas_zones(sy, max_zones = 2L)
    expect_identical(attr(zone_crux(s2), "tables"), attr(zone_crux(z2), "tables"), info = info)
    used <- used + 1L
  }
  expect_equal(used, nseed)
})

test_that("an exact product multiverse that is not materialised is counted symbolically", {
  reg <- build_component_registry(c("Z", "X", "M", "Y"), timing = c(1, 2, 3, 4), exposure = "X", outcome = "Y")
  big <- build_multiverse(reg, edge_statuses = .three_statuses, materialize_limit = 10)
  expect_null(big$status)
  z <- mas_zones(big)
  ze <- mas_zones(build_multiverse(reg, edge_statuses = .three_statuses))
  expect_identical(z$zones$set, ze$zones$set)
  expect_equal(z$zones$n_new, ze$zones$n_new)
  expect_identical(attr(zone_crux(z), "tables"), attr(zone_crux(ze), "tables"))
})

test_that("symbolic counts with an edge pinned add up and equal the listed counts (exact 128-bit)", {
  reg <- build_component_registry(c("Z", "X", "M", "Y"), timing = c(1, 2, 3, 4), exposure = "X", outcome = "Y")
  sy <- build_multiverse(reg, edge_statuses = .three_statuses, mode = "symbolic")
  eng <- theoRy:::.sym_state(sy)$engine
  ci <- attr(profile_models(sy), "classes_internal")
  for (k in seq_len(nrow(sy$edges))) {
    r <- theoRy:::mvs_pin_counts_(eng, k)
    tot <- Reduce(`+`, lapply(r$n, function(v) v[ci$engine_class + 1L]))
    expect_equal(tot, as.numeric(ci$n))
  }
})

# ---- sampled mode ---------------------------------------------------------------------------
test_that("a full sample reproduces the exact shares with zero standard error", {
  reg <- build_component_registry(c("Z", "X", "M", "Y"), timing = c(1, 2, 3, 4), exposure = "X", outcome = "Y")
  mv <- build_multiverse(reg, edge_statuses = .three_statuses)
  sm <- build_multiverse(reg, edge_statuses = .three_statuses, mode = "sampled", n_sample = 243L, seed = 3)
  ze <- mas_zones(mv); zs <- mas_zones(sm)
  expect_identical(zs$mode, "sampled")
  expect_identical(zs$zones$set, ze$zones$set)
  expect_equal(zs$zones$share, ze$zones$share)
  expect_equal(zs$zones$se, rep(0, nrow(zs$zones)))
  expect_equal(zs$none$share, ze$none$share)
  ce <- zone_crux(ze); cs <- zone_crux(zs)
  expect_identical(cs$component, ce$component)
  expect_equal(cs$cramers_v, ce$cramers_v)
  expect_true(attr(cs, "estimated"))
  expect_output(print(zs), "sampled mode")
})

test_that("sampled shares are weighted estimates with standard errors", {
  reg <- build_component_registry(c("Z", "X", "M", "Y"), timing = c(1, 2, 3, 4), exposure = "X", outcome = "Y")
  sm <- build_multiverse(reg, edge_statuses = .three_statuses, mode = "sampled", n_sample = 60L, seed = 11)
  z <- mas_zones(sm)
  expect_true(all(c("se", "cum_se") %in% names(z$zones)))
  expect_equal(sum(z$zones$n_new) + z$none$n + z$uncovered$n, 243)
  expect_equal(z$zones$share, z$zones$n_new / 243)
  p <- z$zones$share[1]
  expect_equal(z$zones$se[1], sqrt((1 - 60 / 243) * (p * (1 - p)) * 60 / 59 / 60))
  expect_true(is.finite(z$none$se))
})

test_that("sampled intervals cover the exact zone-1 and none shares at about the nominal rate", {
  skip_on_cran()
  reg <- build_component_registry(c("Z", "X", "M", "Y"), timing = c(1, 2, 3, 4), exposure = "X", outcome = "Y")
  mv <- build_multiverse(reg, edge_statuses = .three_statuses)
  ex <- profile_models(mv)$models$mas_key
  has <- function(s) vapply(ex, function(k) s %in% strsplit(k, "|", fixed = TRUE)[[1]], NA)
  true_none <- mean(ex == "<none>")
  nrep <- if (.LONG) 300L else 120L
  hit1 <- hitn <- logical(nrep)
  for (i in seq_len(nrep)) {
    z <- mas_zones(build_multiverse(reg, edge_statuses = .three_statuses, mode = "sampled", n_sample = 80L, seed = 100L + i))
    t1 <- mean(has(z$zones$set[1]))
    hit1[i] <- abs(z$zones$share[1] - t1) <= 1.96 * z$zones$se[1]
    hitn[i] <- abs(z$none$share - true_none) <= 1.96 * z$none$se
  }
  expect_gt(mean(hit1), 0.88)
  expect_gt(mean(hitn), 0.88)
})

# ---- edge cases -----------------------------------------------------------------------------
test_that("all models without a valid set", {
  a <- .rmv_assemble(c("X1", "Y"), c(X1 = 1L, Y = 2L), directed = data.frame(from = "X1", to = "Y", fixed = TRUE),
                     bidirected = data.frame(from = "X1", to = "Y"), bidirected_status = "present")
  mv <- new_multiverse(a$registry, a$records, a$exposure, a$outcome)
  expect_identical(profile_models(mv)$models$mas_key, "<none>")
  z <- mas_zones(mv)
  expect_equal(nrow(z$zones), 0L)
  expect_equal(z$none$share, 1)
  expect_equal(z$uncovered$n, 0)
  expect_identical(z$assignment$where, "none")
  expect_output(print(z), "none: 1 models")
  zc <- zone_crux(z)
  expect_equal(zc$cramers_v, rep(0, nrow(zc)))
  expect_error(plot_mas_zones(z), NA)   # a single "none" bar
})

test_that("a single model and fixed edges", {
  a <- .rmv_assemble(c("X1", "Y"), c(X1 = 1L, Y = 2L), directed = data.frame(from = "X1", to = "Y", fixed = TRUE))
  mv <- new_multiverse(a$registry, a$records, a$exposure, a$outcome)
  z <- mas_zones(mv)
  expect_identical(z$zones$set, "{}")
  expect_equal(z$zones$share, 1)
  expect_equal(z$none$n, 0)
  zc <- zone_crux(z)
  expect_equal(zc$cramers_v, 0)
  expect_equal(zc$nmi, 0)
  expect_equal(unname(attr(zc, "tables")[[1]]["causal", "1"]), 1)
  # the fixed exposure -> outcome edge has V = 0 in a larger multiverse as well
  z2 <- mas_zones(asta_table1)
  zc2 <- zone_crux(z2)
  expect_equal(zc2$cramers_v[zc2$edge == "X1 -> Y"], 0)
})

test_that("max_zones leaves models uncovered", {
  z <- mas_zones(asta_table1, max_zones = 2L)
  expect_equal(nrow(z$zones), 2L)
  expect_gt(z$uncovered$n, 0)
  expect_equal(sum(z$zones$n_new) + z$uncovered$n + z$none$n, 18)
  expect_true(all(z$assignment$where %in% c("zone", "uncovered", "none")))
  zc <- zone_crux(z)
  tb <- attr(zc, "tables")[[1]]
  expect_equal(sum(tb[, "uncovered"]), z$uncovered$n)
  expect_equal(sum(tb[, "none"]), z$none$n)
  expect_error(mas_zones(asta_table1, max_zones = 0), "max_zones")
  expect_error(mas_zones(asta_table1, max_zones = 2.5), "whole number")
  zi <- mas_zones(asta_table1, max_zones = Inf)
  expect_equal(zi$zones, mas_zones(asta_table1)$zones)
  expect_warning(mas_zones(asta_table1, type = "valid", profiles = profile_models(asta_table1)), "not used")
  expect_match(format(mas_zones(asta_table1, type = "valid")), "1 zone covers")
  expect_warning(mas_zones(asta_table1, candidates = list("A")), "candidates")
})

test_that("tie rule: largest coverage, then fewer variables, then key", {
  mk <- function(sets, covers, n) {
    cv <- matrix(covers, nrow = length(n), dimnames = list(NULL, vapply(sets, theoRy:::.set_key, "")))
    list(sets = sets, set_keys = colnames(cv), groups = data.table::data.table(group = seq_along(n), n = n),
         covers = cv, total = sum(n), mode = "exact")
  }
  # {B} and {A} and {A,B} cover the same models: {A} wins (fewer variables, then key)
  g <- theoRy:::.zones_greedy(mk(list(c("B"), c("A", "B"), c("A")), c(TRUE, TRUE, TRUE), 5), 10L)
  expect_identical(g$chosen, 3L)
  # more coverage beats fewer variables
  g <- theoRy:::.zones_greedy(mk(list("A", c("A", "B")), c(TRUE, TRUE, FALSE, FALSE, TRUE, TRUE), c(1, 1, 3)), 10L)
  expect_identical(g$chosen[1], 2L)
  # equal coverage, different groups: set keys decide among equal-size sets
  g <- theoRy:::.zones_greedy(mk(list("B", "A", "C"), c(TRUE, FALSE, FALSE, FALSE, TRUE, FALSE, FALSE, FALSE, TRUE), c(2, 2, 2)), 10L)
  expect_identical(g$chosen, c(2L, 1L, 3L))
  expect_identical(g$zone_of, c(2L, 1L, 3L))
  # the empty set sorts first
  g <- theoRy:::.zones_greedy(mk(list("A", character(0)), c(TRUE, TRUE), 4), 10L)
  expect_identical(g$chosen, 2L)
})

test_that("tied sets in a real multiverse follow the rule", {
  for (sd in seq_len(30)) {
    mv <- random_multiverse(900 + sd, max_models = 40)
    z <- mas_zones(mv)
    r <- ref_zones(mv)
    expect_identical(z$zones$set, r$sets)
  }
})

# ---- methods, plot, analyze_theory ----------------------------------------------------------
test_that("print, format, plot and zone_crux dispatch", {
  z <- mas_zones(asta_table1)
  expect_output(print(z), "theory_zones")
  expect_match(format(z), "zones cover")
  expect_output(print(zone_crux(z)), "theory_zone_crux")
  expect_match(format(zone_crux(z)), "6 edges")
  expect_s3_class(plot_mas_zones(z), "ggplot")
  expect_s3_class(plot_mas_zones(mas_zones(asta_table1, max_zones = 2L)), "ggplot")
  zm <- zone_crux(asta_table1, max_zones = 2L)
  expect_equal(ncol(attr(zm, "tables")[[1]]), 4L)
  expect_error(zone_crux("a"), "theory_zones")
  expect_error(plot_mas_zones(1), "mas_zones")
  expect_error(mas_zones(1), "theory_multiverse")
  sm <- build_multiverse(build_component_registry(c("X", "M", "Y"), timing = 1:3, exposure = "X", outcome = "Y"), edge_statuses = .three_statuses,
                         mode = "sampled", n_sample = 6L, seed = 1)
  expect_s3_class(plot_mas_zones(mas_zones(sm)), "ggplot")
})

test_that("type = 'valid' goes through .coverage_valid()", {
  skip_if_not(exists(".coverage_valid", mode = "function", envir = asNamespace("theoRy")))
  z <- mas_zones(asta_table1, type = "valid")
  expect_s3_class(z, "theory_zones")
  expect_identical(z$type, "valid")
  expect_equal(sum(z$zones$n_new) + z$none$n + z$uncovered$n, 18)
})

test_that("models without a minimal set are labelled 'no common minimal adjustment set'", {
  out <- capture.output(print(mas_zones(asta_table1)))
  expect_true(any(grepl("none: 6 models.*\\(no common minimal adjustment set\\)", out)))
  expect_false(any(grepl("no valid adjustment set", out)))
})

test_that("analyze_theory() has a zones element", {
  reg <- build_component_registry(c("Z", "X", "M", "Y"), timing = c(1, 2, 3, 4), exposure = "X", outcome = "Y")
  a <- analyze_theory(reg)
  expect_s3_class(a$zones, "theory_zones")
  expect_true(any(grepl("MAS zones", a$summary)))
  a2 <- analyze_theory(reg, mode = "symbolic")
  expect_identical(a2$zones$zones$set, a$zones$zones$set)
  a3 <- analyze_theory(reg, mode = "sampled", n_sample = 40L, seed = 1)
  expect_identical(a3$zones$mode, "sampled")
})
