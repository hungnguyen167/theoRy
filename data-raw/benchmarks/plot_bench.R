#!/usr/bin/env Rscript
# Figures: time and peak memory vs k, old (Python) vs new (C++ engine), per stage group, faceted by family.
# Rscript data-raw/benchmarks/plot_bench.R  -> docs/internal/figures/phase3_bench_{time,memory}.png
suppressMessages({ library(ggplot2); library(data.table) })
old <- fread("data-raw/benchmarks/results/old_pipeline.csv"); new <- fread("data-raw/benchmarks/results/new_engine.csv")
old[, engine := "old (Python)"]; new[, engine := "new (C++ engine)"]
# stage groups: prep = generation + profiling (+ baseline compatibility), marginal, global, total = prep + marginal crux
grp <- list(
  `generation + profiles + compat` = list(old = c("expansion", "tensor", "dyads", "compat"), new = c("build", "profiles", "compat")),
  `marginal crux (3 measures)` = list(old = "crux_marginal", new = "crux_marginal"),
  `global crux (3 measures)` = list(old = "crux_global", new = "crux_global"),
  `total pipeline (through marginal crux)` = list(old = c("expansion", "tensor", "dyads", "compat", "crux_marginal"),
                                                  new = c("build", "profiles", "compat", "crux_marginal")))
agg <- function(d, stages, g, eng) {
  d <- d[stage %in% stages]
  d[, .(seconds = if (all(status == "ok") && .N == length(stages)) sum(seconds) else NA_real_,
        peak = if (all(status == "ok") && .N == length(stages)) as.numeric(max(peak_rss_mb)) else NA_real_,
        limit = any(status %in% c("timeout", "oom")),
        n_ok = sum(status == "ok")), by = .(family, k)][, `:=`(group = g, engine = eng)]
}
res <- rbindlist(lapply(names(grp), function(g) rbind(agg(old, grp[[g]]$old, g, "old (Python)"), agg(new, grp[[g]]$new, g, "new (C++ engine)"))))
res[, group := factor(group, levels = names(grp))]
res[, family := factor(family, levels = c("sparse", "dense", "mixed"))]
# a group that hit the limit: plot an x at the limit (600 s / 32 GB) at the first such k
lim <- res[limit == TRUE & is.na(seconds), .SD[which.min(k)], by = .(family, group, engine)]
lim[, `:=`(seconds = 600, peak = 32768)]
res <- res[!is.na(seconds)]
cols <- c("old (Python)" = "#d95f02", "new (C++ engine)" = "#1b9e77")
base <- function(y, ylab, limline) {
  ggplot(res, aes(k, get(y), colour = engine)) +
    geom_hline(yintercept = limline, linetype = "dashed", colour = "grey55", linewidth = 0.3) +
    geom_line(linewidth = 0.6) + geom_point(size = 1.4) +
    geom_point(data = lim, aes(k, get(y)), shape = 4, size = 2.6, stroke = 1.1, show.legend = FALSE) +
    scale_y_log10(labels = scales::label_number(drop0trailing = TRUE, big.mark = "")) +
    scale_x_continuous(breaks = seq(0, 20, 4)) + scale_colour_manual(values = cols, name = NULL) +
    facet_grid(group ~ family, scales = "free_y", labeller = labeller(group = label_wrap_gen(22))) +
    labs(x = "k (free edges; N = 3^k models for sparse/dense)", y = ylab,
         caption = "x = first k where the group exceeded a limit (600 s per stage or 32 GB), drawn on the limit; larger k not run.\nOld-pipeline memory includes about 0.8 GB torch + R baseline. The new crux peak at k = 9 is the exact similarity pair-count\nstage (O(N^2), switched off above pair_budget); the mean-only crux is far cheaper (see report).") +
    theme_minimal(base_size = 10) + theme(legend.position = "top", panel.grid.minor = element_blank(),
                                           strip.text.y = element_text(size = 8))
}
dir.create("docs/internal/figures", showWarnings = FALSE, recursive = TRUE)
ggsave("docs/internal/figures/phase3_bench_time.png", base("seconds", "wall-clock seconds (log scale)", 600) , width = 9, height = 8, dpi = 150, bg = "white")
ggsave("docs/internal/figures/phase3_bench_memory.png", base("peak", "peak resident memory, MB (log scale)", 32768), width = 9, height = 8, dpi = 150, bg = "white")
