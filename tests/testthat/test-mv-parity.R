# Parity of the R multiverse engine against fixtures exported from the Python
# engine (data-raw/parity/export_parity_fixtures.py). Rules: docs/internal/0312-phase2-plan.md.

skip_if_not_installed("jsonlite")

.fx_dir <- testthat::test_path("fixtures", "parity")
.fx_load <- function(name) {
  jsonlite::fromJSON(file.path(.fx_dir, paste0(name, ".json")), simplifyVector = FALSE)
}
.nz <- function(v) if (is.null(v)) NA else v
.fx_df <- function(lst) {
  rbindlist(lapply(lst, function(r) lapply(r, .nz)), fill = TRUE)
}
# (multiverse, mode, metric) entries not compared against Python because Python
# errored or returned no rows / sets; asserted at the end of the file.
.skipped <- new.env(parent = emptyenv())
.skipped$entries <- character()
.skip_note <- function(name, mode, metric, why) {
  message(sprintf("SKIP %s %s %s: %s", name, mode, metric, why))
  .skipped$entries <- c(.skipped$entries, paste(name, mode, metric))
}
.MIN_FIELDS_PER_ROW <- 20L

.gate <- function(name, n, bad, detail = NULL) {
  message(sprintf("GATE %-46s compared=%-7d mismatches=%d", name, n, bad))
  if (bad > 0 && !is.null(detail)) message("   ", paste(utils::head(detail, as.integer(Sys.getenv("PARITY_SHOW", "5"))), collapse = "\n   "))
}

# numeric equality: exact after 6-decimal rounding, or within 2e-6 for similarity
.num_ok <- function(r, p, similarity) {
  p <- .nz(p)
  if (is.na(r) || is.na(p)) return(is.na(r) && is.na(p))
  if (similarity) abs(r - p) <= 2e-6 else abs(round(r, 6) - p) < 1e-9
}
.eq_ok <- function(r, p) {
  p <- .nz(p)
  if (is.na(r) || is.na(p)) return(is.na(r) && is.na(p))
  identical(as.numeric(r), as.numeric(p))
}

.fx_mv <- function(fx, ids = NULL) {
  rec <- .fx_df(fx$records)
  reg <- .fx_df(fx$registry)
  if (!is.null(ids)) rec <- rec[model_id %in% ids]
  new_multiverse(reg, rec, fx$exposure, fx$outcome)
}

.mas_key_fx <- function(mas) {
  if (is.null(mas)) return(NA_character_)
  .mas_key(lapply(mas, function(s) unlist(s)))
}

.num_fields <- c("delta_u", "delta_u_causal", "delta_u_non_causal", "baseline_compatibility",
                 "post_compatibility_causal", "post_compatibility_non_causal")
.cnt_fields <- c("dyads_improved", "dyads_worsened", "dyads_improved_causal", "dyads_improved_non_causal",
                 "dyads_worsened_causal", "dyads_worsened_non_causal",
                 "models_changed_causal", "models_changed_non_causal",
                 "models_pruned_causal", "models_pruned_non_causal",
                 "post_model_count_causal", "post_model_count_non_causal",
                 "instances_forced_causal", "instances_forced_non_causal",
                 "feasible", "feasible_causal", "feasible_non_causal",
                 "insufficient_post_models_causal", "insufficient_post_models_non_causal")

check_compat <- function(cm, ex, tag) {
  sim <- cm[metric == "similarity"]
  expect_lt(abs(sim$rate - ex$similarity$mean_exact), 1e-12, label = paste(tag, "sim vs exact"))
  expect_lt(abs(sim$rate - ex$similarity$mean_python), 2e-6, label = paste(tag, "sim vs python"))
  expect_equal(sim$n_dyads, ex$similarity$n_dyads)
  for (m in c("mas", "identified")) {
    expect_equal(cm[metric == m]$compatible_dyads, ex[[m]]$compatible, info = paste(tag, m))
    expect_equal(cm[metric == m]$n_dyads, ex[[m]]$n_dyads)
  }
  .gate(paste(tag, "compat"), 3L,
        sum(abs(sim$rate - ex$similarity$mean_exact) >= 1e-12,
            abs(sim$rate - ex$similarity$mean_python) >= 2e-6,
            cm[metric == "mas"]$compatible_dyads != ex$mas$compatible,
            cm[metric == "identified"]$compatible_dyads != ex$identified$compatible),
        sprintf("sim R=%.15f exact=%.15f py=%.15f", sim$rate, ex$similarity$mean_exact, ex$similarity$mean_python))
}

# `skip_causal`: compare only fields of the non-causal branch (diagnostic switch; unused by the gate).
check_crux <- function(mv, fxrows, mode, metric, tag, cache, profiles, skip_causal = FALSE) {
  tainted <- function(f) skip_causal && (grepl("(^|_)causal$", f) && !grepl("non_causal$", f) ||
    f %in% c("delta_u", "best_resolution", "dyads_improved", "dyads_worsened", "feasible"))
  sim <- metric == "similarity"
  res <- .find_crux(mv, mode, metric, profiles = profiles, cache = cache)
  fr <- data.table(component_id = vapply(fxrows, function(r) r$component_id, ""),
                   rank = vapply(fxrows, function(r) as.integer(r$rank), 0L),
                   delta_u = vapply(fxrows, function(r) as.numeric(r$delta_u), 0))
  expect_equal(nrow(res), nrow(fr), info = paste(tag, "row count"))
  expect_setequal(res$component_id, fr$component_id)
  # ranking order
  fo <- fr$component_id[order(fr$rank)]
  if (!skip_causal) {
    expect_equal(res$component_id, fo, info = paste(tag, "ranking"))
    rk <- fr$component_id[order(-fr$delta_u, fr$component_id, method = "radix")]
    expect_equal(res$component_id, rk, info = paste(tag, "ranking by delta_u/id"))
  }
  bad <- 0L; nn <- 0L; det <- character()
  for (i in seq_len(nrow(res))) {
    r <- res[i]
    p <- fxrows[[match(r$component_id, fr$component_id)]]
    for (f in setdiff(.num_fields, Filter(tainted, .num_fields))) {
      nn <- nn + 1L
      if (!.num_ok(r[[f]], p[[f]], sim)) {
        bad <- bad + 1L
        det <- c(det, sprintf("%s %s: R=%s py=%s", r$component_id, f, format(r[[f]], digits = 10), format(.nz(p[[f]]))))
      }
    }
    if (!tainted("best_resolution")) nn <- nn + 1L
    if (!tainted("best_resolution") && !identical(r$best_resolution, p$best_resolution)) {
      bad <- bad + 1L
      det <- c(det, sprintf("%s best_resolution: R=%s py=%s", r$component_id, r$best_resolution, p$best_resolution))
    }
    for (f in .cnt_fields) {
      if (!f %in% names(p) || tainted(f)) next
      nn <- nn + 1L
      if (!.eq_ok(r[[f]], p[[f]])) {
        bad <- bad + 1L
        det <- c(det, sprintf("%s %s: R=%s py=%s", r$component_id, f, format(r[[f]]), format(.nz(p[[f]]))))
      }
    }
  }
  .gate(tag, nn, bad, det)
  expect_equal(bad, 0L, info = paste(tag, paste(utils::head(det, 5), collapse = " | ")))
  # a schema change must not silently skip fields
  if (!skip_causal) {
    expect_gte(nn, .MIN_FIELDS_PER_ROW * nrow(res))
  }
  invisible(res)
}

check_joint <- function(mv, fxsets, metric, tag, cache, profiles) {
  sim <- metric == "similarity"
  res <- .find_crux(mv, "marginal", metric, set_size = 2L, profiles = profiles, cache = cache)
  keyr <- vapply(strsplit(res$components, ";", fixed = TRUE), function(x) paste(sort(x), collapse = ";"), "")
  bad <- 0L; badassign <- 0L; det <- character(); n_found <- 0L
  for (s in fxsets) {
    k <- paste(sort(unlist(s$components)), collapse = ";")
    j <- match(k, keyr)
    if (is.na(j)) { bad <- bad + 1L; det <- c(det, paste("missing pair", k)); next }
    n_found <- n_found + 1L
    if (!.num_ok(res$delta_u_joint_raw[j], s$delta_u_combined, sim)) {
      bad <- bad + 1L
      det <- c(det, sprintf("%s combined: R=%s py=%s", k, format(res$delta_u_joint_raw[j], digits = 10), format(.nz(s$delta_u_combined))))
    }
    br <- s$best_resolutions
    pa <- if (is.null(br)) NA_character_ else
      paste(sort(paste0(names(br), "=", unlist(br))), collapse = ";")
    ra <- if (is.na(res$assignment[j])) NA_character_ else
      paste(sort(strsplit(res$assignment[j], ";", fixed = TRUE)[[1]]), collapse = ";")
    if (!identical(pa, ra)) {
      badassign <- badassign + 1L
      det <- c(det, sprintf("%s assignment: R=%s py=%s (R raw=%s, py=%s)", k, ra, pa,
                            format(res$delta_u_joint_raw[j], digits = 10), format(.nz(s$delta_u_combined))))
    }
  }
  .gate(paste(tag, "joint delta"), length(fxsets), bad, det)
  .gate(paste(tag, "joint assignment"), length(fxsets), badassign, det)
  message(sprintf("JOINT %s: R has %d pairs, Python reported %d", tag, nrow(res), length(fxsets)))
  expect_equal(n_found, length(fxsets), info = paste(tag, "every Python set found in R"))
  expect_equal(bad, 0L, info = paste(tag, "joint delta"))
  expect_equal(badassign, 0L, info = paste(tag, "joint assignment"))
}

run_parity <- function(name, do_global = TRUE) {
  fx <- .fx_load(name)
  ex <- fx$expected
  t0 <- Sys.time()
  mv <- .fx_mv(fx)
  cache <- new_profile_cache()
  profiles <- .profile_models(mv, cache)
  # 1. profiles
  pm <- profiles$models
  expect_setequal(pm$model_id, unlist(fx$model_ids))
  nb <- 0L; det <- character()
  for (i in seq_len(nrow(pm))) {
    p <- ex$profiles[[pm$model_id[i]]]
    okm <- identical(pm$mas_key[i], .mas_key_fx(p$mas))
    zr <- if (nzchar(pm$z_key[i])) strsplit(pm$z_key[i], ",", fixed = TRUE)[[1]] else character(0)
    zp <- if (is.null(p$z)) NA else sort(unlist(p$z), method = "radix")
    okz <- if (anyNA(zp)) FALSE else identical(sort(zr, method = "radix"), as.character(zp)) ||
      (length(zr) == 0L && length(zp) == 0L)
    oki <- identical(pm$identified[i], .nz(p$identified))
    if (!(okm && okz && oki)) {
      nb <- nb + 1L
      det <- c(det, sprintf("%s mas %s/%s ident %s/%s z %s/%s", pm$model_id[i], pm$mas_key[i], .mas_key_fx(p$mas),
                            pm$identified[i], format(.nz(p$identified)), pm$z_key[i], paste(zp, collapse = ",")))
    }
  }
  .gate(paste(name, "profiles"), nrow(pm), nb, det)
  expect_equal(nb, 0L, info = paste(name, "profiles", paste(utils::head(det, 3), collapse = " | ")))
  # 2. compatibility
  check_compat(.compatibility(mv, profiles), ex$compatibility, name)
  for (s in names(fx$subsets)) {
    ids <- unlist(fx$subsets[[s]])
    sub <- .fx_mv(fx, ids)
    check_compat(.compatibility(sub, .profile_models(sub, cache)), ex$subset_compatibility[[s]],
                 paste(name, s))
  }
  t_pc <- as.numeric(difftime(Sys.time(), t0, units = "secs"))
  # 3-4. crux and joint
  t1 <- Sys.time()
  for (mode in c("marginal", "global")) {
    if (mode == "global" && !do_global) next
    for (metric in c("similarity", "mas", "identified")) {
      rows <- ex$crux[[mode]][[metric]]
      tag <- paste(name, mode, metric)
      if (!is.null(rows$error)) {
        message("PYTHON ERROR ", tag, ": ", substr(rows$error, 1, 80))
        .skip_note(name, mode, metric, "python error")
        next
      }
      if (length(rows) == 0L) {
        res <- .find_crux(mv, mode, metric, profiles = profiles, cache = cache)
        .gate(tag, 0L, nrow(res))
        expect_equal(nrow(res), 0L, info = tag)
        .skip_note(name, mode, metric, "python has 0 rows (R also 0)")
        next
      }
      check_crux(mv, rows, mode, metric, tag, cache, profiles)
    }
  }
  for (metric in c("similarity", "mas", "identified")) {
    sets <- ex$joint$marginal[[metric]]
    if (!is.null(sets$error) || length(sets) == 0L) {
      .skip_note(name, "joint", metric, if (is.null(sets$error)) "python has 0 sets" else "python error")
      next
    }
    check_joint(mv, sets, metric, paste(name, metric), cache, profiles)
  }
  t_cr <- as.numeric(difftime(Sys.time(), t1, units = "secs"))
  message(sprintf("RUNTIME %s: profiles+compat %.1fs, crux+joint %.1fs", name, t_pc, t_cr))
  invisible(mv)
}

test_that("parity: Table 1", run_parity("table1"))
test_that("parity: Sim 2", run_parity("sim2"))
test_that("parity: Sim 1a", { skip_on_cran(); run_parity("sim1a") })
test_that("parity: Sim 1b", { skip_on_cran(); run_parity("sim1b") })
test_that("parity: Sim 3 (Python global errored: recorded as skipped)", {
  skip_on_cran()
  run_parity("sim3")
})

test_that("parity: Sim 3 global runs in R (no Python reference)", {
  skip_on_cran()
  fx <- .fx_load("sim3")
  mv <- .fx_mv(fx)
  cache <- new_profile_cache()
  profiles <- .profile_models(mv, cache)
  for (metric in c("similarity", "mas", "identified")) {
    t0 <- Sys.time()
    res <- .find_crux(mv, "global", metric, profiles = profiles, cache = cache)
    message(sprintf("SIM3 GLOBAL %s: %d rows, n_auxiliary=%s, %.1fs", metric, nrow(res),
                    paste(unique(res$n_auxiliary), collapse = "/"),
                    as.numeric(difftime(Sys.time(), t0, units = "secs"))))
    show <- utils::head(res[, .(component_id, source, target, direction, delta_u, delta_u_causal,
                                delta_u_non_causal, best_resolution, feasible, n_auxiliary)], 5)
    message(paste(utils::capture.output(print(show)), collapse = "\n"))
    expect_gt(nrow(res), 0L)
  }
})

test_that("parity: skipped entries are exactly the expected ones", {
  skip_on_cran()
  expected <- c(
    paste("sim3 global", c("similarity", "mas", "identified")),      # Python errored
    paste("sim3 marginal", c("similarity", "mas", "identified")),    # 0 rows
    paste("sim1a joint", c("similarity", "mas", "identified")),      # 0 sets
    paste("sim1b joint", c("similarity", "mas", "identified")),
    paste("sim3 joint", c("similarity", "mas", "identified")))
  expect_setequal(.skipped$entries, expected)
  expect_false(anyDuplicated(.skipped$entries) > 0)
})
