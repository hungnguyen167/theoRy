#!/usr/bin/env Rscript
# Benchmark of the NEW engine (exact mode) on the synthetic registries.
# Driver:  Rscript data-raw/benchmarks/bench_new.R [family ...]   (families: sparse dense mixed)
# Case:    Rscript data-raw/benchmarks/bench_new.R case <family> <k> <stages>   (internal; one fresh process per case)
# Env: THEORY_LIB = library holding the installed theoRy snapshot (default: the first library in .libPaths()),
#      BENCH_TIMEOUT (s per stage, 600), BENCH_MEM_GB (32), BENCH_MAXK (20).
# Stages: build (build_multiverse, product), profiles (profile_models native), compat (mas, identified,
# similarity), crux_marginal, crux_global (three metrics each), joint2 (set_size 2 marginal MAS).
# A stage times out when it produces no result for BENCH_TIMEOUT seconds; the process is then killed and the
# remaining stages of the case are rerun in a new process (build and profiles are recomputed, not recorded).
# After the first timeout/oom/error of a stage in a family, that stage is not run for larger k.
args <- commandArgs(TRUE)
lib <- Sys.getenv("THEORY_LIB", .libPaths()[1])
reg_dir <- "data-raw/benchmarks/registries"
ALL_STAGES <- c("build", "profiles", "compat", "crux_marginal", "crux_global", "joint2")
STAGES <- if (nzchar(Sys.getenv("BENCH_STAGES"))) strsplit(Sys.getenv("BENCH_STAGES"), ",")[[1]] else ALL_STAGES  # driver: subset to run

# ------------------------------------------------------------------------------------------ case
if (length(args) && args[1] == "case") {
  suppressMessages({ library(theoRy, lib.loc = lib); library(data.table) })
  ns <- asNamespace("theoRy")
  fam <- args[2]; k <- as.integer(args[3]); want <- strsplit(args[4], ",")[[1]]
  rss <- function() {
    l <- readLines("/proc/self/status"); as.numeric(gsub("[^0-9]", "", grep("^VmHWM", l, value = TRUE))) / 1024
  }
  d <- jsonlite::fromJSON(file.path(reg_dir, sprintf("%s_k%02d.json", fam, k)), simplifyVector = FALSE)
  reg <- as.data.frame(rbindlist(lapply(d$registry, function(r) lapply(r, function(x) if (is.null(x)) NA else x)), fill = TRUE))
  attr(reg, "timing_options") <- lapply(d$timing, unlist)
  if (length(d$optional_nodes)) attr(reg, "optional_nodes") <- unlist(d$optional_nodes)
  attr(reg, "exposure") <- d$exposure; attr(reg, "outcome") <- d$outcome
  emit <- function(stage, secs, N = NA, classes = NA, mas = NA, detail = "") {
    if (!stage %in% want) return(invisible())
    cat(sprintf("RES\t%s\t%.4f\t%.1f\t%s\t%s\t%s\t%s\n", stage, secs, rss(), format(N, digits = 15),
                format(classes), format(mas), gsub("[\t\n]", " ", detail)))
    flush(stdout())
  }
  tm <- function(expr) { t0 <- proc.time()[["elapsed"]]; v <- force(expr); list(v = v, s = proc.time()[["elapsed"]] - t0) }
  cat("START build\n"); flush(stdout())
  b <- tm(ns$build_multiverse(reg, representation = "product", max_models = 1e11)); mv <- b$v
  N <- ns$.mv_n(mv)
  emit("build", b$s, N, detail = sprintf("kind=%s blocks=%d", mv$kind, length(mv$blocks$n)))
  if (!length(setdiff(want, "build"))) { cat("DONE\n"); quit(save = "no") }
  cat("START profiles\n"); flush(stdout())
  p <- tm(ns$profile_models(mv)); pr <- p$v
  ncl <- nrow(pr$classes)
  emit("profiles", p$s, N, ncl, pr$n_dagitty_calls,
       sprintf("n_auxiliary=%s mas_cache_hits=%s dense=%s", pr$n_auxiliary, pr$n_cache_hits, pr$stats$dense))
  if ("compat" %in% want) {
    cat("START compat\n"); flush(stdout())
    cc <- tm(ns$compatibility(mv, pr)); cm <- cc$v
    rate <- setNames(cm$rate, cm$metric)
    # similarity method: closed form for product collections without exclusions (exact streamed sum otherwise)
    emit("compat", cc$s, N, ncl, pr$n_dagitty_calls,
         sprintf("sim_method=closed similarity=%.12g mas=%.12g identified=%.12g mas_compat=%.17g ident_compat=%.17g",
                 rate[["similarity"]], rate[["mas"]], rate[["identified"]],
                 cm[metric == "mas"]$compatible_dyads, cm[metric == "identified"]$compatible_dyads))
  }
  for (mode in c("marginal", "global")) {
    st <- paste0("crux_", mode)
    if (!st %in% want) next
    cat("START", st, "\n"); flush(stdout())
    t0 <- proc.time()[["elapsed"]]; det <- character(); nrows <- 0L; top <- character()
    for (metric in c("similarity", "mas", "identified")) {
      r <- tm(ns$find_crux(mv, mode, metric, profiles = pr))
      nrows <- nrow(r$v)
      det <- c(det, sprintf("%s_s=%.3f", metric, r$s))
      if (nrows) top <- c(top, sprintf("%s_top=%s:%.6f", metric, r$v$component_id[1], r$v$delta_u[1]))
      if (nrows) det <- c(det, sprintf("%s_simpairs_na=%s", metric, any(is.na(r$v$dyads_improved))))
    }
    emit(st, proc.time()[["elapsed"]] - t0, N, ncl, pr$n_dagitty_calls,
         paste(c(sprintf("candidates=%d sim_method=auto(closed)", nrows), det, top), collapse = " "))
  }
  if ("joint2" %in% want) {
    cand <- tryCatch(nrow(ns$find_crux(mv, "marginal", "mas", profiles = pr)), error = function(e) NA)
    nres <- choose(cand, 2) * 4
    if (is.na(cand) || cand < 2 || nres > 1e5) {
      emit("joint2", 0, N, ncl, pr$n_dagitty_calls, sprintf("SKIPPED candidates=%s resolutions=%s", cand, nres))
    } else {
      cat("START joint2\n"); flush(stdout())
      r <- tm(ns$find_crux(mv, "marginal", "mas", set_size = 2L, profiles = pr))
      emit("joint2", r$s, N, ncl, pr$n_dagitty_calls,
           sprintf("candidates=%d pairs=%d resolutions=%d top=%s:%.6f", cand, nrow(r$v), nres, r$v$components[1], r$v$delta_u_joint[1]))
    }
  }
  cat("DONE\n"); flush(stdout())
  quit(save = "no")
}

# ---------------------------------------------------------------------------------------- driver
suppressMessages(library(processx))
timeout <- as.numeric(Sys.getenv("BENCH_TIMEOUT", "600"))
mem_cap_mb <- as.numeric(Sys.getenv("BENCH_MEM_GB", "32")) * 1024
maxk <- as.integer(Sys.getenv("BENCH_MAXK", "20"))
mink <- as.integer(Sys.getenv("BENCH_MINK", "1"))  # with BENCH_APPEND=1: rerun from this k, keep earlier rows of BENCH_OUT
script <- normalizePath(sub("^--file=", "", grep("^--file=", commandArgs(FALSE), value = TRUE)[1]))
out_csv <- Sys.getenv("BENCH_OUT", "data-raw/benchmarks/results/new_engine.csv")
families <- if (length(args)) args else c("sparse", "dense", "mixed")
man <- jsonlite::fromJSON(file.path(reg_dir, "manifest.json"))

row <- function(fam, k, stage, secs = NA, rss = NA, N = NA, classes = NA, mas = NA, status, detail = "", wall = NA, tmax = NA) {
  data.frame(family = fam, k = k, n_models = N, stage = stage, seconds = secs, peak_rss_mb = rss, status = status,
             n_models_spec = man$n_models_spec[man$family == fam & man$k == k], n_classes = classes,
             mas_computations = mas, detail = detail, stringsAsFactors = FALSE)
}
rss_of <- function(pid) {
  v <- suppressWarnings(as.numeric(system2("ps", c("-o", "rss=", "--ppid", pid, "-p", pid), stdout = TRUE)))
  if (!length(v) || all(is.na(v))) 0 else sum(v, na.rm = TRUE) / 1024
}

# runs one process; returns list(rows, last_stage_started, outcome)
run_case <- function(fam, k, record) {
  p <- process$new("/usr/bin/time", c("-v", "Rscript", script, "case", fam, k, paste(record, collapse = ",")),
                   stdout = "|", stderr = "|", env = c("current", THEORY_LIB = lib))
  rows <- list(); cur <- "build"; t_last <- Sys.time(); peak <- 0; buf <- character(); err <- character()
  outcome <- "ok"
  repeat {
    p$poll_io(1000)
    l <- tryCatch(p$read_output_lines(), error = function(e) character()); err <- c(err, tryCatch(p$read_error_lines(), error = function(e) character()))
    for (x in l) {
      t_last <- Sys.time()
      if (startsWith(x, "START")) cur <- trimws(sub("START", "", x))
      if (startsWith(x, "RES\t")) {
        f <- strsplit(x, "\t", fixed = TRUE)[[1]]
        num <- function(s) suppressWarnings(as.numeric(s))
        st <- f[2]; det <- if (length(f) >= 8) f[8] else ""
        rows[[length(rows) + 1L]] <- row(fam, k, st, num(f[3]), num(f[4]), num(f[5]), num(f[6]), num(f[7]),
                                         if (grepl("^SKIPPED", det)) "skipped" else "ok", det)
        cur <- NA
      }
    }
    if (!p$is_alive()) break
    peak <- max(peak, rss_of(p$get_pid()))
    if (peak > mem_cap_mb) { p$kill_tree(); outcome <- "oom"; break }
    if (as.numeric(difftime(Sys.time(), t_last, units = "secs")) > timeout) { p$kill_tree(); outcome <- "timeout"; break }
  }
  l <- tryCatch(p$read_output_lines(), error = function(e) character()); err <- c(err, tryCatch(p$read_error_lines(), error = function(e) character()))
  for (x in l) if (startsWith(x, "RES\t")) {
    f <- strsplit(x, "\t", fixed = TRUE)[[1]]; num <- function(s) suppressWarnings(as.numeric(s))
    rows[[length(rows) + 1L]] <- row(fam, k, f[2], num(f[3]), num(f[4]), num(f[5]), num(f[6]), num(f[7]), "ok", if (length(f) >= 8) f[8] else "")
  }
  if (outcome == "ok" && p$get_exit_status() != 0 && !any(grepl("Maximum resident", err) & FALSE)) {
    killed <- grepl("Killed|Cannot allocate|std::bad_alloc", paste(err, collapse = " "))
    outcome <- if (killed) "oom" else "error"
  }
  m <- grep("Maximum resident set size", err, value = TRUE)
  tm_rss <- if (length(m)) as.numeric(gsub("[^0-9]", "", m)) / 1024 else NA
  msg <- paste(utils::tail(grep("Error|error", err, value = TRUE), 2), collapse = " | ")
  list(rows = do.call(rbind, rows), cur = cur, outcome = outcome, tm_rss = tm_rss, sampled_peak = peak, msg = substr(msg, 1, 300))
}

dir.create(dirname(out_csv), showWarnings = FALSE, recursive = TRUE)
all_rows <- list()
save_all <- function() {
  d <- do.call(rbind, all_rows)
  if (file.exists(out_csv) && Sys.getenv("BENCH_APPEND", "0") == "1") {
    old <- read.csv(out_csv, stringsAsFactors = FALSE); old <- old[!(old$family %in% d$family & old$k >= mink), ]; d <- rbind(old, d)
  }
  write.csv(d, out_csv, row.names = FALSE)
}
for (fam in families) {
  blocked <- strsplit(Sys.getenv("BENCH_BLOCK"), ",")[[1]]  # stages known to have failed at smaller k (resume)
  ks <- sort(man$k[man$family == fam]); ks <- ks[ks <= maxk & ks >= mink]
  for (k in ks) {
    todo <- setdiff(STAGES, blocked)
    if (!"build" %in% todo || (!"profiles" %in% todo && length(intersect(todo, ALL_STAGES[-1])))) {
      for (s in todo) all_rows[[length(all_rows) + 1L]] <- row(fam, k, s, status = "skipped", detail = "prerequisite failed at smaller k")
      next
    }
    for (s in setdiff(STAGES, todo)) all_rows[[length(all_rows) + 1L]] <- row(fam, k, s, status = "skipped", detail = "stage failed at smaller k")
    record <- todo
    repeat {
      r <- run_case(fam, k, record)
      if (!is.null(r$rows)) {
        r$rows$peak_rss_mb <- ifelse(r$rows$status == "ok", r$rows$peak_rss_mb, NA)
        all_rows[[length(all_rows) + 1L]] <- r$rows
      }
      done <- if (is.null(r$rows)) character() else r$rows$stage
      left <- setdiff(record, done)
      cat(sprintf("%s k=%d outcome=%s done=%s rss(time -v)=%s\n", fam, k, r$outcome, paste(done, collapse = ","), format(r$tm_rss)))
      if (r$outcome == "ok" || !length(left)) break
      failing <- left[1]
      all_rows[[length(all_rows) + 1L]] <- row(fam, k, failing, secs = if (r$outcome == "timeout") timeout else NA,
        rss = if (r$outcome == "oom") r$sampled_peak else NA, status = r$outcome,
        detail = if (r$outcome == "error") r$msg else paste0("limit ", if (r$outcome == "timeout") paste0(timeout, " s") else paste0(mem_cap_mb / 1024, " GB")))
      blocked <- c(blocked, failing)
      # dependents of a failed build/profiles cannot run
      if (failing %in% c("build", "profiles")) {
        for (s in setdiff(left, failing)) all_rows[[length(all_rows) + 1L]] <- row(fam, k, s, status = "skipped", detail = "prerequisite failed")
        blocked <- c(blocked, STAGES); break
      }
      record <- setdiff(left, failing)
      if (!length(record)) break
    }
    save_all()
  }
}
save_all()
cat("wrote", out_csv, "\n")
