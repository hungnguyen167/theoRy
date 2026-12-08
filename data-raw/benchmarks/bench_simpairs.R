#!/usr/bin/env Rscript
# Cost of the exact similarity improved/worsened pair counts in the crux (default pair_budget = 1e9) versus
# the mean only (pair_budget = 0: counts NA, mean exact by the closed form). Marginal and global, similarity.
lib <- Sys.getenv("THEORY_LIB", .libPaths()[1])
suppressMessages({ library(theoRy, lib.loc = lib); library(data.table) })
ns <- asNamespace("theoRy"); rd <- "data-raw/benchmarks/registries"
res <- list()
for (fam in c("sparse", "dense", "mixed")) for (k in 6:10) {
  d <- jsonlite::fromJSON(file.path(rd, sprintf("%s_k%02d.json", fam, k)), simplifyVector = FALSE)
  reg <- as.data.frame(rbindlist(lapply(d$registry, function(r) lapply(r, function(x) if (is.null(x)) NA else x)), fill = TRUE))
  attr(reg, "timing_options") <- lapply(d$timing, unlist)
  if (length(d$optional_nodes)) attr(reg, "optional_nodes") <- unlist(d$optional_nodes)
  attr(reg, "exposure") <- d$exposure; attr(reg, "outcome") <- d$outcome
  mv <- ns$build_multiverse(reg, representation = "product"); pr <- ns$profile_models(mv)
  for (mode in c("marginal", "global")) for (pb in c(1e9, 0)) {
    t0 <- proc.time()[["elapsed"]]; r <- ns$find_crux(mv, mode, "similarity", profiles = pr, pair_budget = pb)
    res[[length(res) + 1L]] <- data.frame(family = fam, k = k, n_models = ns$.mv_n(mv), mode = mode,
      variant = if (pb == 0) "mean_only" else "with_pair_counts", seconds = proc.time()[["elapsed"]] - t0,
      pair_counts_na = all(is.na(r$dyads_improved)), top_delta_u = r$delta_u[1])
  }
}
out <- do.call(rbind, res); write.csv(out, "data-raw/benchmarks/results/new_engine_simpairs.csv", row.names = FALSE)
print(out, digits = 4)
