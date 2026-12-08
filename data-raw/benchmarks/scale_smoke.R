# Scale smoke test of the C++ engine (not a testthat test).
# Run from the package root: Rscript data-raw/benchmarks/scale_smoke.R [k ...]
# Sparse registry: X, W1..Wm, Y in time order, X -> Y fixed, k uncertain directed
# edges (3 statuses each), no optional nodes; N = 3^k models, never materialised.
suppressMessages(devtools::load_all(quiet = TRUE))

peak_mb <- function() {
  l <- readLines("/proc/self/status"); h <- grep("^VmHWM", l, value = TRUE)
  as.numeric(gsub("[^0-9]", "", h)) / 1024
}

# variant "literal": X, W1..W4, Y in time order (no confounding is possible, one
# class); "confounded": W1, W2 before X, W3, W4 between X and Y (many classes).
smoke_registry <- function(k, variant = "literal") {
  m <- 4L
  if (variant == "literal") {
    nodes <- c("X", paste0("W", seq_len(m)), "Y")
    tm <- c(1L, 2:(m + 1L), m + 2L)
  } else {
    nodes <- c("W1", "W2", "X", "W3", "W4", "Y")
    tm <- 1:6
  }
  names(tm) <- nodes
  cand <- expand.grid(from = nodes, to = nodes, stringsAsFactors = FALSE)
  cand <- cand[tm[cand$from] < tm[cand$to] & !(cand$from == "X" & cand$to == "Y"), ]
  stopifnot(nrow(cand) >= k)
  set.seed(1)
  # prefer edges into Y and out of X so that many graphs differ in MAS
  if (variant != "literal") cand <- cand[order(!(cand$to %in% c("X", "Y") | cand$from == "X")), ]
  cand <- if (variant == "literal") cand[sample(nrow(cand), k), ] else cand[seq_len(k), ]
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
variant <- if (length(args) && args[1] %in% c("literal", "confounded")) args[1] else "literal"
ks <- as.integer(setdiff(args, c("literal", "confounded"))); if (!length(ks)) ks <- c(8L, 10L, 12L, 14L)
res <- list()
for (k in ks) {
  reg <- smoke_registry(k, variant)
  t0 <- proc.time()[["elapsed"]]
  mv <- build_multiverse(reg, representation = "product")
  t1 <- proc.time()[["elapsed"]]
  pr <- profile_models(mv)
  t2 <- proc.time()[["elapsed"]]
  cm <- compatibility(mv, pr)
  t3 <- proc.time()[["elapsed"]]
  res[[length(res) + 1L]] <- data.frame(
    variant = variant, k = k, N = .mv_n(mv), build_s = t1 - t0, profiles_s = t2 - t1, compat_s = t3 - t2,
    total_s = t3 - t0, peak_mb = peak_mb(), classes = nrow(pr$classes),
    mas_computations = pr$n_dagitty_calls, n_auxiliary = pr$n_auxiliary,
    mas_rate = cm$rate[cm$metric == "mas"], ident_rate = cm$rate[cm$metric == "identified"],
    sim_rate = cm$rate[cm$metric == "similarity"])
  print(res[[length(res)]], digits = 4)
}
