# Coverage check of the sampled mode of the native engine (Phase 3, WP E).
#
#   Rscript data-raw/sampling/sampled_mode_check.R           # from the repo root
#   REPS=300 CORES=16 NS=200,1000 Rscript ...                 # defaults shown
#
# Three product multiverses small enough to enumerate (data-raw/benchmarks/
# registries: sparse_k08, dense_k08, mixed_k08; N = 6561, 6561, 7776). Exact
# values: compatibility() and find_crux() on the exact multiverse (native
# engine). Each replication draws a sample of n models without replacement
# (`.mv_sample()`, seed = replication number) and compares the 95% intervals of
# `compatibility()` / `find_crux()` on the sampled object with the exact values:
# MAS rate, identified rate, mean similarity, and the Delta U of the best
# direction of the three top-ranked edges (exact ranking), marginal and global,
# for the MAS and the similarity metric. Outputs: sampled_mode_check.log,
# sampled_mode_results.csv (one row per multiverse, n and measure).

suppressMessages({devtools::load_all(".", quiet = TRUE); library(data.table); library(parallel)})
REPS <- as.integer(Sys.getenv("REPS", "300"))
CORES <- as.integer(Sys.getenv("CORES", "16"))
NS <- as.integer(strsplit(Sys.getenv("NS", "200,1000"), ",")[[1]])
FAMS <- strsplit(Sys.getenv("FAMS", "sparse,dense,mixed"), ",")[[1]]
K <- as.integer(Sys.getenv("K", "8"))
OUT_DIR <- Sys.getenv("OUT_DIR", "data-raw/sampling")
RNGkind("L'Ecuyer-CMRG")
t0 <- Sys.time()
say <- function(...) cat(sprintf("[%7.1fs] ", as.numeric(difftime(Sys.time(), t0, units = "secs"))), ..., "\n", sep = "")
say("sampled mode check, REPS = ", REPS, ", n = ", paste(NS, collapse = "/"), ", cores = ", CORES,
    ", started ", format(Sys.time()))

load_reg <- function(fam, k) {
  d <- jsonlite::fromJSON(sprintf("data-raw/benchmarks/registries/%s_k%02d.json", fam, k), simplifyVector = FALSE)
  reg <- as.data.frame(rbindlist(lapply(d$registry, function(r) lapply(r, function(x) if (is.null(x)) NA else x)),
                                 fill = TRUE))
  attr(reg, "timing_options") <- lapply(d$timing, unlist)
  if (length(d$optional_nodes)) attr(reg, "optional_nodes") <- unlist(d$optional_nodes)
  attr(reg, "exposure") <- d$exposure; attr(reg, "outcome") <- d$outcome
  reg
}

# measures of one replication: named list measure -> c(est, se, lo, hi)
measures <- function(ms, tops) {
  out <- list()
  cs <- compatibility(ms)
  for (m in c("mas", "identified", "similarity")) {
    r <- cs[metric == m]
    out[[paste0("rate_", m)]] <- c(r$rate, r$se, r$ci_low, r$ci_high)
  }
  for (mode in c("marginal", "global")) for (metric in c("mas", "similarity")) {
    cx <- find_crux(ms, mode, metric)
    tp <- tops[[paste(mode, metric)]]
    for (i in seq_len(nrow(tp))) {
      r <- cx[component_id == tp$component_id[i]]
      d <- tp$dir[i]
      sfx <- if (d == "causal") "causal" else "non_causal"
      out[[sprintf("dU_%s_%s_top%d", mode, metric, i)]] <-
        c(r[[paste0("delta_u_", sfx)]], r[[paste0("se_", sfx)]], r[[paste0("ci_low_", sfx)]], r[[paste0("ci_high_", sfx)]])
    }
  }
  out
}

all_rows <- list()
for (fam in FAMS) {
  nm <- sprintf("%s_k%02d", fam, K)
  mv <- build_multiverse(load_reg(fam, K), representation = "product")
  N <- .mv_n(mv)
  say("== ", nm, ": N = ", N, ", blocks = ", length(mv$blocks$n))
  # exact truth
  ce <- compatibility(mv)
  truth <- list()
  for (m in c("mas", "identified", "similarity")) truth[[paste0("rate_", m)]] <- ce[metric == m]$rate
  tops <- list()
  for (mode in c("marginal", "global")) for (metric in c("mas", "similarity")) {
    cx <- find_crux(mv, mode, metric)
    tp <- head(cx[, .(component_id, dir = ifelse(best_resolution == "non-causal", "non_causal", "causal"),
                      dc = delta_u_causal, dn = delta_u_non_causal)], 3)
    tp[, dir := ifelse(is.na(dn) | (!is.na(dc) & dc >= dn), "causal", "non_causal")]
    tops[[paste(mode, metric)]] <- tp
    for (i in seq_len(nrow(tp))) {
      truth[[sprintf("dU_%s_%s_top%d", mode, metric, i)]] <- if (tp$dir[i] == "causal") tp$dc[i] else tp$dn[i]
    }
  }
  say("exact values done; top edges (marginal mas): ", paste(tops[["marginal mas"]]$component_id, collapse = ","))
  for (n in NS) {
    ts <- Sys.time()
    reps <- mclapply(seq_len(REPS), function(r) {
      ms <- .mv_sample(mv, n, seed = 1000L * n + r, replace = FALSE)
      measures(ms, tops)
    }, mc.cores = CORES, mc.preschedule = TRUE)
    bad <- vapply(reps, inherits, NA, "try-error")
    if (any(bad)) stop("replication failed: ", reps[[which(bad)[1]]])
    for (ms_name in names(truth)) {
      M <- do.call(rbind, lapply(reps, `[[`, ms_name))
      tv <- truth[[ms_name]]
      cover <- M[, 3] <= tv + 1e-12 & tv - 1e-12 <= M[, 4]
      all_rows[[length(all_rows) + 1L]] <- data.table(
        multiverse = nm, N = N, n = n, measure = ms_name, truth = tv, mean_est = mean(M[, 1]),
        bias = mean(M[, 1]) - tv, sd_est = sd(M[, 1]), mean_se = mean(M[, 2]),
        se_over_sd = mean(M[, 2]) / sd(M[, 1]), coverage = mean(cover),
        n_degenerate_se0 = sum(M[, 2] == 0), reps = REPS)
    }
    say(nm, " n = ", n, " done in ", round(as.numeric(difftime(Sys.time(), ts, units = "secs"))), " s")
  }
}
res <- rbindlist(all_rows)
dir.create(OUT_DIR, showWarnings = FALSE, recursive = TRUE)
fwrite(res, file.path(OUT_DIR, "sampled_mode_results.csv"))

# summary: coverage by group of measures
res[, group := fcase(grepl("^rate_mas", measure), "MAS rate",
                     grepl("^rate_identified", measure), "identified rate",
                     grepl("^rate_similarity", measure), "similarity",
                     grepl("^dU_marginal_mas", measure), "dU marginal MAS",
                     grepl("^dU_global_mas", measure), "dU global MAS",
                     grepl("^dU_marginal_similarity", measure), "dU marginal similarity",
                     default = "dU global similarity")]
options(width = 200, datatable.print.nrows = 200)
say("coverage of the nominal 95% intervals (mean over cells; cells = ", REPS, " replications each)")
tab <- res[, .(cells = .N, coverage = round(mean(coverage), 3), min_cov = round(min(coverage), 3),
               max_cov = round(max(coverage), 3), se_over_sd = round(mean(se_over_sd, na.rm = TRUE), 2)),
           by = .(group, n)]
setorder(tab, group, n)
print(tab)
say("by multiverse")
print(res[, .(coverage = round(mean(coverage), 3), cells = .N), by = .(multiverse, group, n)][order(group, n, multiverse)])
say("cells with coverage outside 0.93-0.97 (cell = one measure in one multiverse)")
print(res[coverage < 0.93 | coverage > 0.97, .(multiverse, n, measure, truth = round(truth, 5), coverage = round(coverage, 3),
                                             se_over_sd = round(se_over_sd, 2), n_degenerate_se0)])
say("done")
