#!/usr/bin/env Rscript
# AStA reference numbers recomputed with the new engine (exact mode, native backend).
# Rscript data-raw/benchmarks/asta_numbers.R   -> data-raw/benchmarks/results/asta_numbers.csv (long format)
# Inputs: tests/testthat/fixtures/parity/{table1,sim1a,sim1b,sim2,sim3}.json (explicit multiverses).
lib <- Sys.getenv("THEORY_LIB", .libPaths()[1])
suppressMessages({ library(theoRy, lib.loc = lib); library(data.table) })
ns <- asNamespace("theoRy")
out_csv <- Sys.getenv("ASTA_OUT", "data-raw/benchmarks/results/asta_numbers.csv")
nz <- function(v) if (is.null(v)) NA else v
df <- function(l) rbindlist(lapply(l, function(r) lapply(r, nz)), fill = TRUE)
metrics <- c("similarity", "mas", "identified")
rows <- list()
add <- function(dataset, section, mode = NA, metric = NA, set_size = NA, rank = NA, item = NA, label = NA,
                field, value = NA_real_, text = NA_character_) {
  rows[[length(rows) + 1L]] <<- data.frame(dataset = dataset, section = section, mode = mode, metric = metric,
    set_size = set_size, rank = rank, item = item, label = label, field = field, value = as.numeric(value),
    text = as.character(text), stringsAsFactors = FALSE)
}
tm <- function(expr) { t0 <- proc.time()[["elapsed"]]; v <- force(expr); list(v = v, s = proc.time()[["elapsed"]] - t0) }
cap_set3 <- as.numeric(Sys.getenv("ASTA_MAX_SET3_WORK", "3e9"))  # N x resolutions

for (ds in c("table1", "sim1a", "sim1b", "sim2", "sim3")) {
  fx <- jsonlite::fromJSON(file.path("tests/testthat/fixtures/parity", paste0(ds, ".json")), simplifyVector = FALSE)
  reg <- df(fx$registry); mv <- ns$new_multiverse(reg, df(fx$records), fx$exposure, fx$outcome)
  lab <- setNames(sprintf("%s %s %s", reg$source, ifelse(is.na(reg$direction), "", reg$direction), ifelse(is.na(reg$target), "", reg$target)), reg$comp_id)
  N <- ns$.mv_n(mv)
  add(ds, "meta", field = "n_models", value = N)
  add(ds, "meta", field = "n_edges", value = sum(reg$type == "edge"))
  # 1. profiles + baseline
  p <- tm(ns$profile_models(mv)); pr <- p$v
  add(ds, "time", field = "profiles_s", value = p$s)
  add(ds, "meta", field = "n_classes", value = nrow(pr$classes))
  cm <- tm(ns$compatibility(mv, pr))
  add(ds, "time", field = "compat_s", value = cm$s)
  for (i in seq_len(nrow(cm$v))) {
    m <- cm$v$metric[i]
    add(ds, "baseline", metric = m, field = "rate", value = cm$v$rate[i])
    add(ds, "baseline", metric = m, field = "n_dyads", value = cm$v$n_dyads[i])
    if (m != "similarity") add(ds, "baseline", metric = m, field = "compatible_dyads", value = cm$v$compatible_dyads[i])
  }
  # neighbourhoods (subsets of the multiverse)
  cache <- ns$new_profile_cache()
  for (s in names(fx$subsets)) {
    ids <- unlist(fx$subsets[[s]])
    sub <- ns$new_multiverse(reg, df(fx$records)[model_id %in% ids], fx$exposure, fx$outcome)
    sc <- ns$compatibility(sub, ns$profile_models(sub))
    add(ds, "neighbourhood", item = s, field = "n_models", value = ns$.mv_n(sub))
    for (i in seq_len(nrow(sc))) {
      add(ds, "neighbourhood", metric = sc$metric[i], item = s, field = "rate", value = sc$rate[i])
      if (sc$metric[i] != "similarity") add(ds, "neighbourhood", metric = sc$metric[i], item = s, field = "compatible_dyads", value = sc$compatible_dyads[i])
    }
  }
  # 2. crux tables
  keep <- c("delta_u", "delta_u_causal", "delta_u_non_causal", "best_resolution", "dyads_improved", "dyads_worsened", "feasible", "n_auxiliary")
  for (mode in c("marginal", "global")) for (metric in metrics) {
    r <- tm(ns$find_crux(mv, mode, metric, profiles = pr))
    add(ds, "time", mode, metric, field = "crux_s", value = r$s)
    add(ds, "crux_summary", mode, metric, field = "n_rows", value = nrow(r$v))
    for (i in seq_len(nrow(r$v))) for (f in intersect(keep, names(r$v))) {
      v <- r$v[[f]][i]
      add(ds, "crux", mode, metric, 1L, r$v$rank[i], r$v$component_id[i], lab[[r$v$component_id[i]]], f,
          if (is.numeric(v) || is.logical(v)) as.numeric(v) else NA_real_, if (is.character(v)) v else NA_character_)
    }
  }
  # 3. joint marginal sets
  ncand <- nrow(ns$find_crux(mv, "marginal", "mas", profiles = pr))
  add(ds, "meta", field = "marginal_candidates", value = ncand)
  for (ss in 2:3) {
    nres <- choose(ncand, ss) * 2^ss
    if (ncand < ss) next
    if (N * nres > cap_set3 || nres > 1e5) { add(ds, "joint_summary", set_size = ss, field = "skipped_work", value = N * nres); next }
    for (metric in metrics) {
      r <- tm(ns$find_crux(mv, "marginal", metric, set_size = ss, profiles = pr))
      add(ds, "time", "marginal", metric, ss, field = "joint_s", value = r$s)
      add(ds, "joint_summary", "marginal", metric, ss, field = "n_sets", value = nrow(r$v))
      for (i in seq_len(nrow(r$v))) {
        set <- strsplit(r$v$components[i], ";")[[1]]
        add(ds, "joint", "marginal", metric, ss, r$v$rank[i], r$v$components[i], paste(lab[set], collapse = "; "), "delta_u_joint", r$v$delta_u_joint[i])
        add(ds, "joint", "marginal", metric, ss, r$v$rank[i], r$v$components[i], paste(lab[set], collapse = "; "), "delta_u_joint_raw", r$v$delta_u_joint_raw[i])
        add(ds, "joint", "marginal", metric, ss, r$v$rank[i], r$v$components[i], paste(lab[set], collapse = "; "), "assignment", text = r$v$assignment[i])
      }
    }
  }
  message("done ", ds)
}
res <- do.call(rbind, rows)
dir.create(dirname(out_csv), showWarnings = FALSE, recursive = TRUE)
write.csv(res, out_csv, row.names = FALSE, na = "")
cat("wrote", out_csv, nrow(res), "rows\n")
