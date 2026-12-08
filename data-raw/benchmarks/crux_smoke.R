# Scale smoke test of the native crux (not a testthat test).
# Run from the package root: Rscript data-raw/benchmarks/crux_smoke.R [k ...]
# 'confounded' sparse registry of scale_smoke.R: W1, W2 before X, W3, W4 between
# X and Y, X -> Y fixed, k uncertain directed edges (3 statuses each), N = 3^k
# models, never materialised. Marginal and global crux, single edges, for MAS,
# identified and similarity (closed form for the mean; pair counts NA above 2e5).
suppressMessages(devtools::load_all(quiet = TRUE))
options(width = 200)

peak_mb <- function() {
  l <- readLines("/proc/self/status"); h <- grep("^VmHWM", l, value = TRUE)
  as.numeric(gsub("[^0-9]", "", h)) / 1024
}

smoke_registry <- function(k) {
  m <- 4L
  nodes <- c("W1", "W2", "X", "W3", "W4", "Y")
  tm <- 1:6
  names(tm) <- nodes
  cand <- expand.grid(from = nodes, to = nodes, stringsAsFactors = FALSE)
  cand <- cand[tm[cand$from] < tm[cand$to] & !(cand$from == "X" & cand$to == "Y"), ]
  stopifnot(nrow(cand) >= k)
  cand <- cand[order(!(cand$to %in% c("X", "Y") | cand$from == "X")), ]
  cand <- cand[seq_len(k), ]
  reg <- data.frame(
    comp_id = sprintf("C%04d", seq_len(length(nodes) + 1L + k)),
    type = c(rep("node", length(nodes)), rep("edge", 1L + k)),
    source = c(nodes, "X", cand$from), target = c(rep(NA, length(nodes)), "Y", cand$to),
    direction = c(rep(NA, length(nodes)), rep("->", 1L + k)),
    fixed_status = c(rep(NA, length(nodes)), "causal", rep(NA, k)), stringsAsFactors = FALSE)
  attr(reg, "node_timing") <- tm; attr(reg, "timing_options") <- as.list(tm)
  attr(reg, "exposure") <- "X"; attr(reg, "outcome") <- "Y"
  reg
}

args <- commandArgs(TRUE)
ks <- if (length(args)) as.integer(args) else c(10L, 12L, 14L)
out <- list()
for (k in ks) {
  mv <- build_multiverse(smoke_registry(k), representation = "product")
  t0 <- proc.time()[["elapsed"]]
  pr <- profile_models(mv)
  t_prof <- proc.time()[["elapsed"]] - t0
  for (metric in c("mas", "identified", "similarity")) {
    for (mode in c("marginal", "global")) {
      t1 <- proc.time()[["elapsed"]]
      cr <- find_crux(mv, mode, metric, profiles = pr)
      el <- proc.time()[["elapsed"]] - t1
      out[[length(out) + 1L]] <- data.frame(k = k, N = .mv_n(mv), metric = metric, mode = mode,
        rows = nrow(cr), seconds = round(el, 2), baseline_profiles_s = round(t_prof, 2),
        peak_mb = round(peak_mb()), top = cr$component_id[1], top_delta_u = cr$delta_u[1])
      print(out[[length(out)]], row.names = FALSE)
    }
  }
}
