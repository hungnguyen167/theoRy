#!/usr/bin/env Rscript
# Benchmark of the symbolic mode (Phase 4) against the exact native engine on the synthetic registries
# (data-raw/benchmarks/registries_large/, made by make_registries.py: families sparse, dense, mixed; k =
# number of free edges; replicates r0 (the Phase 3 registry), r1, r2 re-draw the random time order and edges
# with the same rule).
#
#   Rscript data-raw/benchmarks/bench_symbolic.R all [families]   # everything, 6 chains in parallel, then combine
#   Rscript data-raw/benchmarks/bench_symbolic.R chain <engine> <family> <rep>   # one chain (k ascending)
#   Rscript data-raw/benchmarks/bench_symbolic.R case <engine> <registry.json>   # one fresh process (internal)
#   Rscript data-raw/benchmarks/bench_symbolic.R combine
# engine: symbolic | exact. Env: THEORY_LIB (installed snapshot of the package), BENCH_TIMEOUT (s per stage, 600),
#   BENCH_MEM_GB (32), BENCH_PAR (parallel chains, 6; at most 8), BENCH_STOP (consecutive failures that end a
#   chain, 2), BENCH_KMAX_SYMBOLIC / BENCH_KMAX_EXACT, BENCH_KMIN (first k of a chain), BENCH_TAG (label of a run: results go
#   to symbolic_parts_<tag>/ and symbolic_<tag>.csv), BENCH_ENGINES (default symbolic,exact).
# Stages (one process per registry and engine, each stage timed by the driver; a stage that gives no result for
#   BENCH_TIMEOUT seconds kills the process):
#   counts  : build_multiverse + profile_models (class counts n_k; symbolic: terminal canonical states)
#   compat  : compatibility() (mas, identified, similarity)
#   crux    : find_crux(mode = "marginal") for metric mas and identified (all candidate edges), summed
# Output: data-raw/benchmarks/results/symbolic_parts/<engine>_<family>_r<rep>.csv, combined into
#   data-raw/benchmarks/results/symbolic.csv. Peak RSS: VmHWM of the process at the end of the stage; the case's
#   overall maximum resident set from /usr/bin/time -v is in `case_rss_mb`.
args <- commandArgs(TRUE)
lib <- Sys.getenv("THEORY_LIB", .libPaths()[1])
reg_dir <- "data-raw/benchmarks/registries_large"
res_dir <- "data-raw/benchmarks/results"
STAGES <- c("counts", "compat", "crux")

# ------------------------------------------------------------------------------------------------ case
if (length(args) && args[1] == "case") {
  suppressMessages({ library(theoRy, lib.loc = lib); library(data.table) })
  ns <- asNamespace("theoRy")
  engine <- args[2]; file <- args[3]
  rss <- function() {
    l <- readLines("/proc/self/status"); as.numeric(gsub("[^0-9]", "", grep("^VmHWM", l, value = TRUE))) / 1024
  }
  d <- jsonlite::fromJSON(file, simplifyVector = FALSE)
  reg <- as.data.frame(rbindlist(lapply(d$registry, function(r) lapply(r, function(x) if (is.null(x)) NA else x)), fill = TRUE))
  attr(reg, "timing_options") <- lapply(d$timing, unlist)
  if (length(d$optional_nodes)) attr(reg, "optional_nodes") <- unlist(d$optional_nodes)
  attr(reg, "exposure") <- d$exposure; attr(reg, "outcome") <- d$outcome
  emit <- function(stage, secs, N = NA, classes = NA, terminals = NA, detail = "") {
    cat(sprintf("RES\t%s\t%.4f\t%.1f\t%s\t%s\t%s\t%s\n", stage, secs, rss(), format(N, digits = 20),
                format(classes), format(terminals), gsub("[\t\n]", " ", detail)))
    flush(stdout())
  }
  tm <- function(expr) { t0 <- proc.time()[["elapsed"]]; v <- force(expr); list(v = v, s = proc.time()[["elapsed"]] - t0) }
  sym <- engine == "symbolic"
  cat("START counts\n"); flush(stdout())
  b <- tm({
    mv <- if (sym) ns$build_multiverse(reg, mode = "symbolic") else ns$build_multiverse(reg, representation = "product", max_models = Inf)
    pr <- ns$profile_models(mv)
    list(mv = mv, pr = pr)
  })
  mv <- b$v$mv; pr <- b$v$pr
  N <- if (sym) mv$n_models_exact else format(ns$.mv_n(mv), digits = 20)
  cl <- pr$classes
  ckey <- if (sym) paste(cl$mas_key, cl$identified, cl$z_key, cl$n_exact, sep = "|") else
    paste(cl$mas_key, cl$identified, cl$z_key, sprintf("%.0f", cl$n), sep = "|")
  cdig <- digest::digest(sort(ckey))
  emit("counts", b$s, N, nrow(cl), if (sym) pr$stats$terminals else NA,
       sprintf("sym_memo=%s class_digest=%s n_dagitty=%s", if (sym) pr$stats$n_memo else NA, cdig, pr$n_dagitty_calls))
  cat("START compat\n"); flush(stdout())
  cc <- tm(if (sym) ns$compatibility(mv) else ns$compatibility(mv, pr)); cm <- cc$v
  rate <- setNames(cm$rate, cm$metric)
  emit("compat", cc$s, N, nrow(cl), NA,
       sprintf("mas_dyads=%.17g ident_dyads=%.17g sim_rate=%.12g", cm[metric == "mas"]$compatible_dyads,
               cm[metric == "identified"]$compatible_dyads, rate[["similarity"]]))
  cat("START crux\n"); flush(stdout())
  t0 <- proc.time()[["elapsed"]]; det <- character(); dig <- character(); nrows <- 0L
  for (metric in c("mas", "identified")) {
    r <- tm(if (sym) ns$find_crux(mv, "marginal", metric) else ns$find_crux(mv, "marginal", metric, profiles = pr))
    nrows <- nrow(r$v)
    det <- c(det, sprintf("%s_s=%.3f", metric, r$s))
    if (nrows) det <- c(det, sprintf("%s_top=%s:%.6f", metric, r$v$component_id[1], r$v$delta_u[1]))
    flds <- c("component_id", "delta_u", "delta_u_causal", "delta_u_non_causal", "dyads_improved", "dyads_worsened",
              "models_changed_causal", "models_changed_non_causal", "post_model_count_causal",
              "post_model_count_non_causal", "post_compatibility_causal", "post_compatibility_non_causal", "n_auxiliary")
    dig <- c(dig, digest::digest(lapply(flds, function(f) format(r$v[[f]], digits = 15))))
  }
  ct <- if (sym) ns$mvs_stats_(mv$cache$engine)$crux_terminals else NA
  emit("crux", proc.time()[["elapsed"]] - t0, N, nrow(cl), ct,
       paste(c(sprintf("candidates=%d", nrows), det, sprintf("crux_digest=%s", digest::digest(dig))), collapse = " "))
  cat("DONE\n"); flush(stdout())
  quit(save = "no")
}

suppressMessages(library(processx))
timeout <- as.numeric(Sys.getenv("BENCH_TIMEOUT", "600"))
mem_cap_mb <- as.numeric(Sys.getenv("BENCH_MEM_GB", "32")) * 1024
script <- normalizePath(sub("^--file=", "", grep("^--file=", commandArgs(FALSE), value = TRUE)[1]))
tag <- Sys.getenv("BENCH_TAG", "")   # label of a run (e.g. "old", "new"): own part directory and combined csv
tag_ <- if (nzchar(tag)) paste0("_", tag) else ""
part_dir <- file.path(res_dir, paste0("symbolic_parts", tag_))

rss_of <- function(pid) {
  v <- suppressWarnings(as.numeric(system2("ps", c("-o", "rss=", "--ppid", pid, "-p", pid), stdout = TRUE)))
  if (!length(v) || all(is.na(v))) 0 else sum(v, na.rm = TRUE) / 1024
}

# one fresh process for one registry; returns data.frame of stage rows
run_case <- function(engine, file, fam, k, rep) {
  p <- process$new("/usr/bin/time", c("-v", "Rscript", script, "case", engine, file),
                   stdout = "|", stderr = "|", env = c("current", THEORY_LIB = lib))
  rows <- list(); cur <- "counts"; t_last <- Sys.time(); peak <- 0; err <- character(); outcome <- "ok"
  mk <- function(stage, secs = NA, rssmb = NA, N = NA, classes = NA, terminals = NA, status = "ok", detail = "") {
    data.frame(engine = engine, family = fam, k = k, rep = rep, n_models = as.character(N), stage = stage,
               seconds = secs, peak_rss_mb = rssmb, status = status, n_classes = suppressWarnings(as.numeric(classes)),
               terminals = suppressWarnings(as.numeric(terminals)), detail = detail, case_rss_mb = NA_real_,
               stringsAsFactors = FALSE)
  }
  take <- function(l) for (x in l) {
    t_last <<- Sys.time()
    if (startsWith(x, "START")) cur <<- trimws(sub("START", "", x))
    if (startsWith(x, "RES\t")) {
      f <- strsplit(x, "\t", fixed = TRUE)[[1]]
      rows[[length(rows) + 1L]] <<- mk(f[2], as.numeric(f[3]), as.numeric(f[4]), f[5], f[6], f[7], "ok", if (length(f) >= 8) f[8] else "")
      cur <<- NA
    }
  }
  repeat {
    p$poll_io(1000)
    take(p$read_output_lines()); err <- c(err, p$read_error_lines())
    if (!p$is_alive()) break
    peak <- max(peak, rss_of(p$get_pid()))
    if (peak > mem_cap_mb) { p$kill_tree(); outcome <- "oom"; break }
    if (as.numeric(difftime(Sys.time(), t_last, units = "secs")) > timeout) { p$kill_tree(); outcome <- "timeout"; break }
  }
  try({ take(p$read_output_lines()); err <- c(err, p$read_error_lines()) }, silent = TRUE)
  if (outcome == "ok" && p$get_exit_status() != 0) {
    outcome <- if (grepl("Killed|Cannot allocate|std::bad_alloc", paste(err, collapse = " "))) "oom" else "error"
  }
  m <- grep("Maximum resident set size", err, value = TRUE)
  tm_rss <- if (length(m)) as.numeric(gsub("[^0-9]", "", m)) / 1024 else NA
  msg <- substr(paste(utils::tail(grep("Error|error", err, value = TRUE), 2), collapse = " | "), 1, 300)
  out <- if (length(rows)) do.call(rbind, rows) else NULL
  done <- if (is.null(out)) character() else out$stage
  if (outcome != "ok") {
    failing <- if (is.na(cur)) setdiff(STAGES, done)[1] else cur
    if (!is.na(failing)) {
      out <- rbind(out, mk(failing, secs = if (outcome == "timeout") timeout else NA,
                           rssmb = if (outcome == "oom") peak else NA, status = outcome,
                           detail = if (outcome == "error") msg else paste0("limit ", if (outcome == "timeout") paste0(timeout, " s") else paste0(mem_cap_mb / 1024, " GB"))))
    }
    for (s in setdiff(STAGES, c(done, failing))) out <- rbind(out, mk(s, status = "skipped", detail = "earlier stage failed"))
  }
  out$case_rss_mb <- tm_rss
  out
}

# -------------------------------------------------------------------------------------------- chain
if (length(args) && args[1] == "chain") {
  engine <- args[2]; fam <- args[3]; rep <- as.integer(args[4])
  stop_after <- as.integer(Sys.getenv("BENCH_STOP", "2"))
  kmax <- as.integer(Sys.getenv(if (engine == "symbolic") "BENCH_KMAX_SYMBOLIC" else "BENCH_KMAX_EXACT", "40"))
  man <- jsonlite::fromJSON(file.path(reg_dir, "manifest.json"))
  kmin <- as.integer(Sys.getenv("BENCH_KMIN", "0"))   # skip small k (known to pass)
  ks <- sort(man$k[man$family == fam & man$rep == rep]); ks <- ks[ks <= kmax & ks >= kmin]
  dir.create(part_dir, showWarnings = FALSE, recursive = TRUE)
  out_csv <- file.path(part_dir, sprintf("%s_%s_r%d.csv", engine, fam, rep))
  all <- list(); fails <- 0L
  if (file.exists(out_csv) && Sys.getenv("BENCH_RESUME", "0") == "1") {   # keep finished k, redo the others
    old <- read.csv(out_csv, stringsAsFactors = FALSE)
    for (k in sort(unique(old$k))) {
      o <- old[old$k == k, ]
      if (!any(o$status == "error")) {
        all[[length(all) + 1L]] <- o; fails <- if (all(o$status == "ok")) 0L else fails + 1L
      }
    }
    if (length(all)) ks <- setdiff(ks, unique(do.call(rbind, all)$k))
    if (fails >= stop_after) ks <- integer()
  }
  for (k in ks) {
    nm <- sprintf("%s_k%02d%s", fam, k, if (rep == 0) "" else paste0("_r", rep))
    r <- run_case(engine, file.path(reg_dir, paste0(nm, ".json")), fam, k, rep)
    all[[length(all) + 1L]] <- r
    ok <- all(r$status == "ok")
    cat(sprintf("%s %s k=%d: %s (%s)\n", engine, nm, k, if (ok) "ok" else paste(unique(r$status[r$status != "ok"]), collapse = ","),
                paste(sprintf("%s %.1fs", r$stage[r$status == "ok"], r$seconds[r$status == "ok"]), collapse = ", ")))
    flush(stdout())
    write.csv(do.call(rbind, all), out_csv, row.names = FALSE)
    fails <- if (ok) 0L else fails + 1L
    if (fails >= stop_after) break
  }
  quit(save = "no")
}

if (length(args) && args[1] == "all") {
  fams <- if (length(args) > 1) args[-1] else c("sparse", "dense", "mixed", "realistic")
  engines <- strsplit(Sys.getenv("BENCH_ENGINES", "symbolic,exact"), ",")[[1]]
  par <- min(8L, as.integer(Sys.getenv("BENCH_PAR", "6")))
  jobs <- expand.grid(engine = engines, family = fams, rep = 0:2, stringsAsFactors = FALSE)
  procs <- list(); queue <- seq_len(nrow(jobs))
  repeat {
    procs <- procs[vapply(procs, function(p) p$is_alive(), NA)]
    while (length(procs) < par && length(queue)) {
      j <- jobs[queue[1], ]; queue <- queue[-1]
      procs[[length(procs) + 1L]] <- process$new("Rscript", c(script, "chain", j$engine, j$family, j$rep),
                                                 stdout = file.path(res_dir, sprintf("log_symbolic%s_%s_%s_r%d.txt", tag_, j$engine, j$family, j$rep)),
                                                 stderr = "2>&1", env = c("current", THEORY_LIB = lib))
    }
    if (!length(procs) && !length(queue)) break
    Sys.sleep(5)
  }
  args <- "combine"
}

if (length(args) && args[1] == "combine") {
  fs <- list.files(part_dir, pattern = "\\.csv$", full.names = TRUE)
  d <- do.call(rbind, lapply(fs, read.csv, stringsAsFactors = FALSE))
  d <- d[order(d$family, d$rep, d$engine, d$k, match(d$stage, STAGES)), ]
  write.csv(d, file.path(res_dir, paste0("symbolic", tag_, ".csv")), row.names = FALSE)
  cat("wrote", file.path(res_dir, paste0("symbolic", tag_, ".csv")), nrow(d), "rows\n")
}
