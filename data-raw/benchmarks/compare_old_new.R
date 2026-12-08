#!/usr/bin/env Rscript
# Compare the new engine with the old Python pipeline where both ran (k <= 5):
#  (1) baseline similarity / MAS / identified rates against old_pipeline.csv (all families; mixed differs in N by rule 4),
#  (2) crux delta_u per component against old_oracle_crux.json (old_oracle_crux.py; sparse/dense).
# Output: data-raw/benchmarks/results/old_new_comparison.csv
lib <- Sys.getenv("THEORY_LIB", .libPaths()[1])
suppressMessages({ library(theoRy, lib.loc = lib); library(data.table) })
ns <- asNamespace("theoRy"); rd <- "data-raw/benchmarks/registries"
load_mv <- function(name) {
  d <- jsonlite::fromJSON(file.path(rd, paste0(name, ".json")), simplifyVector = FALSE)
  reg <- as.data.frame(rbindlist(lapply(d$registry, function(r) lapply(r, function(x) if (is.null(x)) NA else x)), fill = TRUE))
  attr(reg, "timing_options") <- lapply(d$timing, unlist)
  if (length(d$optional_nodes)) attr(reg, "optional_nodes") <- unlist(d$optional_nodes)
  attr(reg, "exposure") <- d$exposure; attr(reg, "outcome") <- d$outcome
  ns$build_multiverse(reg, representation = "product")
}
old <- fread("data-raw/benchmarks/results/old_pipeline.csv")[stage == "compat" & status == "ok"]
res <- list()
for (i in seq_len(nrow(old))) {
  nm <- sprintf("%s_k%02d", old$family[i], old$k[i]); mv <- load_mv(nm)
  cm <- ns$compatibility(mv); o <- jsonlite::fromJSON(gsub("\"\"", "\"", old$detail[i], fixed = TRUE))
  r <- setNames(cm$rate, cm$metric)
  for (m in names(r)) res[[length(res) + 1L]] <- data.frame(check = "baseline_rate", registry = nm, item = m,
    old = o[[m]], new = r[[m]], abs_diff = abs(o[[m]] - r[[m]]), n_models_new = ns$.mv_n(mv), n_models_old = old$n_models[i],
    tol = if (m == "similarity") 2e-6 else 1e-12)
}
f <- "data-raw/benchmarks/results/old_oracle_crux.json"
if (file.exists(f)) {
  orc <- jsonlite::fromJSON(f, simplifyVector = FALSE)
  for (nm in names(orc)) {
    mv <- load_mv(nm); pr <- ns$profile_models(mv); cm <- ns$compatibility(mv, pr)
    res[[length(res) + 1L]] <- data.frame(check = "baseline_count", registry = nm, item = "mas_compatible_dyads",
      old = orc[[nm]]$mas_compatible, new = cm[metric == "mas"]$compatible_dyads, abs_diff = abs(orc[[nm]]$mas_compatible - cm[metric == "mas"]$compatible_dyads),
      n_models_new = ns$.mv_n(mv), n_models_old = orc[[nm]]$n_models, tol = 0)
    res[[length(res) + 1L]] <- data.frame(check = "baseline_count", registry = nm, item = "identified_compatible_dyads",
      old = orc[[nm]]$identified_compatible, new = cm[metric == "identified"]$compatible_dyads,
      abs_diff = abs(orc[[nm]]$identified_compatible - cm[metric == "identified"]$compatible_dyads),
      n_models_new = ns$.mv_n(mv), n_models_old = orc[[nm]]$n_models, tol = 0)
    for (key in names(orc[[nm]]$crux)) {
      mode <- sub("/.*", "", key); metric <- sub(".*/", "", key)
      ro <- rbindlist(lapply(orc[[nm]]$crux[[key]], function(x) data.table(component_id = x$component_id, old = x$delta_u)))
      rn <- ns$find_crux(mv, mode, metric, profiles = pr)[, .(component_id, new = delta_u)]
      mm <- merge(ro, rn, by = "component_id", all = TRUE)
      mm[, d := abs(round(old, 6) - round(new, 6))]
      res[[length(res) + 1L]] <- data.frame(check = "crux_delta_u", registry = nm, item = key, old = sum(!is.na(mm$old)),
        new = sum(!is.na(mm$new)), abs_diff = if (anyNA(mm$d)) Inf else max(mm$d, 0), n_models_new = ns$.mv_n(mv),
        n_models_old = orc[[nm]]$n_models, tol = if (metric == "similarity") 2e-6 else 1e-9)
    }
  }
}
out <- do.call(rbind, res); out$match <- out$abs_diff <= out$tol
write.csv(out, "data-raw/benchmarks/results/old_new_comparison.csv", row.names = FALSE)
print(out[, c("check", "registry", "item", "old", "new", "abs_diff", "match")], digits = 10, row.names = FALSE)
cat(sprintf("\n%d comparisons, %d match (mixed baseline rows differ by rule 4: %d)\n", nrow(out), sum(out$match),
            sum(!out$match & grepl("^mixed", out$registry))))
