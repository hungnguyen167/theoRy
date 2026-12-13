#!/usr/bin/env Rscript
# Robustness analyses for the methods-paper revision (reviewer R1, comments 5 and 6).
#
#   Rscript simulations/run_robustness.R [--quick] [--cores=N] [--only=A,B,...]
#
# Reuses the Simulation 3 definitions of simulations/run_simulations.R (everything before
# its "# ---- main" line is sourced), so the generators, the strict ghost qualification
# (classify_clusters) and the thresholds are identical to the paper's.
#
#   A  specificity: false-positive rate of ghost detection on null designs
#   B  sensitivity: ghost family size x flip probability
#   C  UMAP / DBSCAN settings and UMAP random seed (one factor at a time)
#   D  alternative clustering: hclust, HDBSCAN, representation = "knn"
#   E  stability of crux rankings under perturbed multiverses
#   F  scaling (time, memory) and sampled-mode accuracy
#
# Seeds. Replicate r (r = 1..100) of A-D uses data seed 1000 + r (1001-1100, as in
# run_simulations.R) and UMAP random_state 1000 + r unless C varies it (C-seeds uses
# random_state 101..120 with data seeds 1001-1050). A1 draws its random prior model with
# set.seed(700000 + data seed). E uses set.seed(31000 + i) for registry i and
# set.seed(32000 + i) for its perturbations; F sampled mode uses sample seeds 5001-5050.
# Outputs: simulations/results/v0.3.0/robustness_*.csv, robustness_summary.json,
# simulations/figures/v0.3.0/robustness_*.png.

args <- commandArgs(trailingOnly = TRUE)
QUICK <- "--quick" %in% args
ONLY_R <- {
  a <- grep("^--only=", args, value = TRUE)
  if (length(a)) strsplit(toupper(sub("^--only=", "", a[1])), ",")[[1]] else c("A", "B", "C", "D", "E", "F")
}
script_path <- sub("^--file=", "", grep("^--file=", commandArgs(FALSE), value = TRUE)[1])
SCRIPT <- if (is.na(script_path)) "simulations/run_robustness.R" else normalizePath(script_path)
ROOT0 <- if (is.na(script_path)) getwd() else normalizePath(file.path(dirname(script_path), ".."))
setwd(ROOT0)

# ---- F worker: one (family, k) scaling case in a fresh process ------------------------
wk <- grep("^--scaling-worker=", args, value = TRUE)
load_reg <- function(fam, k) {
  d <- jsonlite::fromJSON(sprintf("data-raw/benchmarks/registries/%s_k%02d.json", fam, k), simplifyVector = FALSE)
  reg <- as.data.frame(data.table::rbindlist(lapply(d$registry, function(r) lapply(r, function(x) if (is.null(x)) NA else x)),
                                             fill = TRUE))
  attr(reg, "timing_options") <- lapply(d$timing, unlist)
  if (length(d$optional_nodes)) attr(reg, "optional_nodes") <- unlist(d$optional_nodes)
  attr(reg, "exposure") <- d$exposure; attr(reg, "outcome") <- d$outcome
  reg
}
vmhwm_mb <- function() {
  l <- readLines("/proc/self/status")
  as.numeric(gsub("[^0-9]", "", grep("^VmHWM", l, value = TRUE))) / 1024
}
if (length(wk)) {
  suppressMessages(devtools::load_all(ROOT0, quiet = TRUE))
  fk <- strsplit(sub("^--scaling-worker=", "", wk[1]), ":")[[1]]
  fam <- fk[1]; k <- as.integer(fk[2])
  tm <- function(expr) { t0 <- proc.time()[["elapsed"]]; v <- force(expr); list(v = v, s = proc.time()[["elapsed"]] - t0) }
  reg <- load_reg(fam, k)
  b <- tm(build_multiverse(reg, max_models = 1e11)); mv <- b$v
  p <- tm(profile_models(mv))
  cp <- tm(compatibility(mv, profiles = p$v))
  cr <- tm(find_crux(mv, mode = "global", metric = "mas", profiles = p$v))
  rate <- setNames(cp$v$rate, cp$v$metric)
  top <- as.data.frame(cr$v)
  cat(sprintf("RES,%s,%d,%.0f,%d,%.4f,%.4f,%.4f,%.4f,%.1f,%.6f,%.6f,%.6f,%d,%s\n", fam, k, length(mv), nrow(p$v$classes),
              b$s, p$s, cp$s, cr$s, vmhwm_mb(), rate[["similarity"]], rate[["mas"]], rate[["identified"]],
              nrow(top), if (nrow(top)) sprintf("%.6f", top$delta_u[1]) else "NA"))
  quit(save = "no")
}

# ---- source the definitions of run_simulations.R ---------------------------------------
src <- readLines(file.path(ROOT0, "simulations", "run_simulations.R"))
src <- sub("^ROOT <- .*", "ROOT <- getwd()", src)
stop_at <- grep("^# ---- main", src)[1] - 1L
for (e in parse(text = src[seq_len(stop_at)])) eval(e, globalenv())   # sets QUICK, CORES, loads the package

NREP <- if (QUICK) 5L else 100L
SEEDS_UMAP <- if (QUICK) 101:103 else 101:120
NREP_SEEDS <- if (QUICK) 5L else 50L
DATA_SEED <- function(rep) 1000L + rep
EPS_NULL <- c("knee", "0.3", "0.5", "0.8")
eps_value <- function(lbl) if (identical(lbl, "knee")) NULL else as.numeric(lbl)

PRE <- function(x) file.path(RES_DIR, x)
wcsv <- function(df, name) utils::write.csv(df, PRE(name), row.names = FALSE, na = "")
png_fig <- function(name, w, h, draw) {
  png(file.path(FIG_DIR, paste0("robustness_", name, ".png")), width = w, height = h, units = "in", res = 200, type = "cairo")
  draw(); dev.off()
}
wilson <- function(x, n, z = 1.96) {
  if (n == 0) return(c(NA_real_, NA_real_))
  p <- x / n; d <- 1 + z^2 / n
  pmin(1, pmax(0, c((p + z^2 / (2 * n) - z * sqrt(p * (1 - p) / n + z^2 / (4 * n^2))) / d,
                    (p + z^2 / (2 * n) + z * sqrt(p * (1 - p) / n + z^2 / (4 * n^2))) / d)))
}
rate_ci <- function(x) { ci <- wilson(sum(x), length(x)); c(rate = mean(x), lo = ci[1], hi = ci[2]) }
mclapply_checked <- function(X, FUN, ...) {
  out <- parallel::mclapply(X, function(i) tryCatch(FUN(i), error = function(e) structure(conditionMessage(e), class = "rob_error")),
                            mc.cores = CORES, mc.preschedule = FALSE, ...)
  bad <- vapply(out, function(z) inherits(z, "rob_error") || is.null(z) || inherits(z, "try-error"), NA)
  if (any(bad)) {
    msg <- unique(vapply(out[bad], function(z) as.character(z)[1], ""))
    say("  WARNING: ", sum(bad), " of ", length(out), " tasks failed: ", paste(utils::head(msg, 3), collapse = " | "))
  }
  list(ok = out[!bad], n_failed = sum(bad), errors = if (any(bad)) msg else character())
}
set_design <- function(fam, flip = 0.02) {   # globals read by ghost_generate / classify_clusters
  assign("G_FAMILY", fam, envir = globalenv())
  assign("FLIP_PROBABILITY", flip, envir = globalenv())
}
DEFAULT_FAMILY <- c(mainstream = 30L, ghost = 12L, heterogeneous = 158L)
SUMMARY <- list()
TIMES <- list()
timed2 <- function(name, expr) {
  say("== ", name)
  t0 <- Sys.time(); out <- force(expr)
  TIMES[[name]] <<- as.numeric(difftime(Sys.time(), t0, units = "secs"))
  say("== ", name, " done in ", round(TIMES[[name]], 1), " s")
  out
}

# ---- shared evaluation ----------------------------------------------------------------------
# Strict + package labelling and recovery of the planted ghost family for one clustering
# `cl` (a detect_ghost_clusters() result or one built by make_cl()).
eval_cl <- function(cl, pc, gen, ref) {
  assign("G_REFERENCE", ref, envir = globalenv())
  asg <- cl$cluster_assignments; fam <- gen$family; ids <- pc$ids
  ncl <- nrow(cl$cluster_contrast)
  cls <- if (ncl) classify_clusters(cl, pc, fam) else NULL
  planted <- names(fam)[fam == "ghost"]
  strict_gh <- if (ncl) cls[cls$label == "ghost", , drop = FALSE] else NULL
  out <- list(clusters = ncl, noise = sum(is.na(asg$cluster_id)),
              pkg_ghost_clusters = if (ncl) sum(cl$cluster_contrast$label == "ghost") else 0L,
              strict_ghost_clusters = if (ncl) nrow(strict_gh) else 0L)
  out$pkg_found <- out$pkg_ghost_clusters > 0L
  out$strict_found <- out$strict_ghost_clusters > 0L
  out$n_planted <- length(planted)
  na <- NA_real_
  out[c("primary_precision", "primary_recall", "primary_exact", "best_size", "best_precision", "best_recall",
        "best_pkg_ghost", "best_strict_ghost")] <- list(na, na, NA, NA_integer_, na, na, NA, NA)
  if (length(planted)) {
    prim_p <- 0; prim_r <- 0; prim_e <- FALSE
    if (out$strict_found) {
      g1 <- strict_gh[order(-strict_gh$internal_similarity, strict_gh$cluster_id), ][1, ]
      pred <- asg$model_id[!is.na(asg$cluster_id) & asg$cluster_id == g1$cluster_id]
      hit <- length(intersect(pred, planted))
      prim_p <- hit / length(pred); prim_r <- hit / length(planted); prim_e <- setequal(pred, planted)
    }
    out$primary_precision <- prim_p; out$primary_recall <- prim_r; out$primary_exact <- prim_e
    inpl <- asg$model_id %in% planted & !is.na(asg$cluster_id)
    if (any(inpl)) {
      tab <- table(asg$cluster_id[inpl]); cid <- names(tab)[which.max(tab)]
      pred <- asg$model_id[!is.na(asg$cluster_id) & asg$cluster_id == cid]
      hit <- length(intersect(pred, planted))
      out$best_size <- length(pred); out$best_precision <- hit / length(pred); out$best_recall <- hit / length(planted)
      out$best_pkg_ghost <- cl$cluster_contrast$label[cl$cluster_contrast$cluster_id == cid] == "ghost"
      out$best_strict_ghost <- cls$label[cls$cluster_id == cid] == "ghost"
    } else {
      out$best_size <- 0L; out$best_precision <- 0; out$best_recall <- 0
      out$best_pkg_ghost <- FALSE; out$best_strict_ghost <- FALSE
    }
  }
  as.data.frame(out, stringsAsFactors = FALSE)
}

detect <- function(mv, ref, eps, ms, rs, nn = 15L, md = 0.1, representation = "auto") {
  suppressMessages(detect_ghost_clusters(mv, prior_model = ref, representation = representation, n_neighbors = nn, eps = eps,
                                         min_samples = ms, umap_min_dist = md, random_state = rs))
}

# similarity profile matrix (row i = similarities of model i to all models), as used by the
# "profiles" representation of detect_ghost_clusters()
sim_matrix <- function(mv) {
  d <- .gc_data(mv, 20000L, 1L, NULL)
  n <- length(d$ids)
  pk <- cl_pack_(d$present, d$timing, d$status, n, ncol(d$present), ncol(d$status))
  S <- matrix(0, n, n, dimnames = list(d$ids, d$ids))
  for (i in seq_len(n)) S[i, ] <- cl_sim_row_(pk, i)
  (S + t(S)) / 2
}

# detect_ghost_clusters()-like object for an arbitrary labelling (0 / NA = noise)
make_cl <- function(lab, S, ref) {
  ids <- rownames(S); lab[lab == 0] <- NA
  cids <- sort(unique(lab[!is.na(lab)]))
  asg <- data.frame(model_id = ids, cluster_id = ifelse(is.na(lab), NA_character_, sprintf("Cluster_%03d", lab)),
                    stringsAsFactors = FALSE)
  ri <- match(ref, ids)
  rows <- lapply(cids, function(l) {
    r <- which(!is.na(lab) & lab == l); m <- length(r)
    internal <- round(if (m > 1) (sum(S[r, r]) - m) / (m * (m - 1)) else 0, 6)
    oth <- r[r != ri]
    pcv <- round(if (length(oth)) mean(S[ri, oth]) else 0, 6)
    data.frame(cluster_id = sprintf("Cluster_%03d", l), model_count = m, internal_compatibility = internal,
               prior_compatibility = pcv,
               label = if (internal < 0.6) "fragmented" else if (pcv < 0.4) "ghost" else "mainstream",
               stringsAsFactors = FALSE)
  })
  ct <- if (length(rows)) do.call(rbind, rows) else
    data.frame(cluster_id = character(), model_count = integer(), internal_compatibility = numeric(),
               prior_compatibility = numeric(), label = character())
  list(cluster_assignments = asg, cluster_contrast = ct, ghost_clusters = ct[ct$label == "ghost", , drop = FALSE])
}

# ============================================================================================
# A. Specificity
# ============================================================================================
run_A <- function() {
  designs <- list(A1_heterogeneous_only = c(mainstream = 0L, ghost = 0L, heterogeneous = 200L),
                  A2_mainstream_plus_heterogeneous = c(mainstream = 30L, ghost = 0L, heterogeneous = 170L))
  one <- function(rep) {
    s <- DATA_SEED(rep); rows <- list()
    for (dn in names(designs)) {
      set_design(designs[[dn]])
      gen <- ghost_generate(s); mv <- ghost_multiverse(gen); pc <- pair_compat(mv)
      ref <- if (dn == "A1_heterogeneous_only") { set.seed(700000L + s); gen$ids[sample.int(200L, 1L)] } else "M0001"
      for (e in EPS_NULL) {
        cl <- detect(mv, ref, eps_value(e), 4L, s)
        r <- eval_cl(cl, pc, gen, ref)
        rows[[length(rows) + 1L]] <- cbind(data.frame(design = dn, replicate = rep, seed = s, eps = e, reference = ref,
                                                      eps_used = cl$diagnostics$eps, stringsAsFactors = FALSE), r)
      }
    }
    do.call(rbind, rows)
  }
  res <- mclapply_checked(seq_len(NREP), one)
  df <- do.call(rbind, res$ok)
  wcsv(df, "robustness_specificity.csv")
  summ <- do.call(rbind, lapply(split(df, list(df$design, df$eps), drop = TRUE), function(d) {
    pk <- rate_ci(d$pkg_found); st <- rate_ci(d$strict_found)
    data.frame(design = d$design[1], eps = d$eps[1], replicates = nrow(d),
               fp_rate_package = pk[["rate"]], fp_package_lo = pk[["lo"]], fp_package_hi = pk[["hi"]],
               fp_rate_strict = st[["rate"]], fp_strict_lo = st[["lo"]], fp_strict_hi = st[["hi"]],
               mean_clusters = mean(d$clusters), mean_noise = mean(d$noise), mean_eps_used = mean(d$eps_used))
  }))
  rownames(summ) <- NULL
  summ <- summ[order(summ$design, match(summ$eps, EPS_NULL)), ]
  wcsv(summ, "robustness_specificity_summary.csv")
  png_fig("specificity", 8, 4.2, function() {
    op <- par(mfrow = c(1, 2), mar = c(4.5, 4.5, 3, 1)); on.exit(par(op))
    for (dn in names(designs)) {
      s <- summ[summ$design == dn, ]
      bp <- barplot(rbind(s$fp_rate_package, s$fp_rate_strict), beside = TRUE, names.arg = s$eps, ylim = c(0, 1),
                    col = c(PAL[["mas"]], PAL[["similarity"]]), xlab = "eps", ylab = "share of replicates with >= 1 ghost cluster",
                    main = sub("_", ": ", dn))
      if (dn == names(designs)[1]) legend("topleft", c("package label", "strict (paper)"), fill = c(PAL[["mas"]], PAL[["similarity"]]), bty = "n", cex = 0.8)
    }
  })
  SUMMARY$A <<- list(replicates = NREP, failed = res$n_failed, table = summ)
  invisible(df)
}

# ============================================================================================
# B. Sensitivity under harder conditions
# ============================================================================================
run_B <- function() {
  grid <- expand.grid(ghost_size = c(6L, 12L, 24L), flip = c(0.02, 0.05, 0.10))
  epss <- c("knee", "0.5")
  one <- function(rep) {
    s <- DATA_SEED(rep); rows <- list()
    for (g in seq_len(nrow(grid))) {
      gs <- grid$ghost_size[g]; fl <- grid$flip[g]
      set_design(c(mainstream = 30L, ghost = gs, heterogeneous = 170L - gs), fl)
      gen <- ghost_generate(s); mv <- ghost_multiverse(gen); pc <- pair_compat(mv)
      for (e in epss) {
        cl <- detect(mv, "M0001", eps_value(e), 4L, s)
        rows[[length(rows) + 1L]] <- cbind(data.frame(ghost_size = gs, flip = fl, replicate = rep, seed = s, eps = e,
                                                      eps_used = cl$diagnostics$eps, stringsAsFactors = FALSE),
                                           eval_cl(cl, pc, gen, "M0001"))
      }
    }
    do.call(rbind, rows)
  }
  res <- mclapply_checked(seq_len(NREP), one)
  df <- do.call(rbind, res$ok)
  wcsv(df, "robustness_sensitivity.csv")
  summ <- do.call(rbind, lapply(split(df, list(df$ghost_size, df$flip, df$eps), drop = TRUE), function(d) {
    ci <- rate_ci(d$strict_found)
    data.frame(ghost_size = d$ghost_size[1], flip = d$flip[1], eps = d$eps[1], replicates = nrow(d),
               detection_rate = ci[["rate"]], detection_lo = ci[["lo"]], detection_hi = ci[["hi"]],
               package_label_rate = mean(d$pkg_found),
               mean_recall = mean(d$primary_recall), mean_precision = mean(d$primary_precision),
               mean_best_recall = mean(d$best_recall), mean_best_precision = mean(d$best_precision),
               exact_recovery_rate = mean(d$primary_exact), mean_clusters = mean(d$clusters), mean_noise = mean(d$noise))
  }))
  rownames(summ) <- NULL
  summ <- summ[order(summ$eps, summ$flip, summ$ghost_size), ]
  wcsv(summ, "robustness_sensitivity_summary.csv")
  png_fig("sensitivity", 9, 4.5, function() {
    op <- par(mfrow = c(1, 2), mar = c(4.5, 4.5, 3, 1)); on.exit(par(op))
    for (e in epss) {
      s <- summ[summ$eps == e, ]
      cols <- c(PAL[["similarity"]], PAL[["mas"]], PAL[["identified"]])
      plot(NA, xlim = c(1, 3), ylim = c(0, 1), xaxt = "n", xlab = "planted ghost family size", ylab = "detection rate (strict)",
           main = sprintf("eps = %s", if (e == "knee") "knee" else e))
      axis(1, 1:3, c(6, 12, 24))
      for (j in seq_along(unique(s$flip))) {
        fl <- sort(unique(s$flip))[j]; ss <- s[s$flip == fl, ]
        lines(1:3, ss$detection_rate, type = "b", pch = 16, col = cols[j], lwd = 2)
        lines(1:3, ss$mean_recall, type = "b", pch = 1, lty = 2, col = cols[j])
      }
      legend("bottomright", c(sprintf("flip %.2f", sort(unique(s$flip))), "dashed: mean recall"), col = c(cols, NA), lwd = c(2, 2, 2, NA),
             pch = c(16, 16, 16, NA), bty = "n", cex = 0.75)
    }
  })
  SUMMARY$B <<- list(replicates = NREP, failed = res$n_failed, table = summ)
  invisible(df)
}

# ============================================================================================
# C. UMAP / DBSCAN settings and UMAP seed
# ============================================================================================
run_C <- function() {
  set_design(DEFAULT_FAMILY)
  epss <- c("knee", "0.5")
  cfg <- unique(rbind(
    data.frame(nn = c(5, 10, 15, 30, 50), md = 0.1, ms = 4),
    data.frame(nn = 15, md = c(0, 0.1, 0.5), ms = 4),
    data.frame(nn = 15, md = 0.1, ms = c(3, 4, 5, 10))))   # default (15, 0.1, 4) evaluated once
  one <- function(rep) {
    s <- DATA_SEED(rep); set_design(DEFAULT_FAMILY)
    gen <- ghost_generate(s); mv <- ghost_multiverse(gen); pc <- pair_compat(mv)
    rows <- list()
    for (i in seq_len(nrow(cfg))) for (e in epss) {
      cl <- detect(mv, "M0001", eps_value(e), cfg$ms[i], s, nn = cfg$nn[i], md = cfg$md[i])
      rows[[length(rows) + 1L]] <- cbind(data.frame(n_neighbors = cfg$nn[i], umap_min_dist = cfg$md[i], min_samples = cfg$ms[i],
                                                    umap_seed = s, replicate = rep, eps = e, eps_used = cl$diagnostics$eps,
                                                    stringsAsFactors = FALSE),
                                         eval_cl(cl, pc, gen, "M0001"))
    }
    do.call(rbind, rows)
  }
  res <- mclapply_checked(seq_len(NREP), one)
  raw <- do.call(rbind, res$ok)
  def <- list(n_neighbors = 15, umap_min_dist = 0.1, min_samples = 4)
  df <- do.call(rbind, lapply(names(def), function(p) {
    d <- raw[Reduce(`&`, lapply(setdiff(names(def), p), function(q) raw[[q]] == def[[q]])), ]
    cbind(data.frame(sweep = p, value = d[[p]]), d)
  }))
  seed_one <- function(rep) {
    s <- DATA_SEED(rep); set_design(DEFAULT_FAMILY)
    gen <- ghost_generate(s); mv <- ghost_multiverse(gen); pc <- pair_compat(mv)
    rows <- list()
    for (rs in SEEDS_UMAP) for (e in epss) {
      cl <- detect(mv, "M0001", eps_value(e), 4L, rs)
      rows[[length(rows) + 1L]] <- cbind(data.frame(sweep = "umap_seed", value = rs, n_neighbors = 15, umap_min_dist = 0.1,
                                                    min_samples = 4, umap_seed = rs, replicate = rep, eps = e,
                                                    eps_used = cl$diagnostics$eps, stringsAsFactors = FALSE),
                                         eval_cl(cl, pc, gen, "M0001"))
    }
    do.call(rbind, rows)
  }
  res2 <- mclapply_checked(seq_len(NREP_SEEDS), seed_one)
  df <- rbind(df, do.call(rbind, res2$ok))
  wcsv(df, "robustness_umap_dbscan.csv")
  summ <- do.call(rbind, lapply(split(df, list(df$sweep, df$value, df$eps), drop = TRUE), function(d) {
    ci <- rate_ci(d$strict_found)
    data.frame(sweep = d$sweep[1], value = d$value[1], eps = d$eps[1], runs = nrow(d),
               detection_rate = ci[["rate"]], detection_lo = ci[["lo"]], detection_hi = ci[["hi"]],
               mean_precision = mean(d$primary_precision), mean_recall = mean(d$primary_recall),
               exact_recovery_rate = mean(d$primary_exact), package_label_rate = mean(d$pkg_found),
               mean_clusters = mean(d$clusters), mean_noise = mean(d$noise), median_eps_used = median(d$eps_used))
  }))
  rownames(summ) <- NULL
  summ <- summ[order(match(summ$sweep, c("n_neighbors", "umap_min_dist", "min_samples", "umap_seed")), summ$eps, summ$value), ]
  wcsv(summ, "robustness_umap_dbscan_summary.csv")
  # across-seed spread (per replicate: share of the UMAP seeds that detect the ghost)
  sd <- df[df$sweep == "umap_seed", ]
  seedspread <- do.call(rbind, lapply(split(sd, sd$eps), function(d) {
    per_rep <- tapply(d$strict_found, d$replicate, mean)
    per_seed <- tapply(d$strict_found, d$umap_seed, mean)
    data.frame(eps = d$eps[1], replicates = length(per_rep), seeds = length(per_seed),
               replicates_detected_under_all_seeds = mean(per_rep == 1), replicates_detected_under_no_seed = mean(per_rep == 0),
               min_rate_over_seeds = min(per_seed), max_rate_over_seeds = max(per_seed))
  }))
  wcsv(seedspread, "robustness_umap_seed_spread.csv")
  png_fig("umap_dbscan", 10, 7, function() {
    op <- par(mfrow = c(2, 2), mar = c(4.5, 4.5, 3, 1)); on.exit(par(op))
    for (sw in c("n_neighbors", "umap_min_dist", "min_samples")) {
      s <- summ[summ$sweep == sw, ]; vs <- sort(unique(s$value))
      plot(NA, xlim = c(1, length(vs)), ylim = c(0, 1), xaxt = "n", xlab = sw, ylab = "detection rate / precision", main = sw)
      axis(1, seq_along(vs), vs)
      for (e in epss) {
        ss <- s[s$eps == e, ]; col <- if (e == "knee") PAL[["similarity"]] else PAL[["mas"]]
        lines(seq_along(vs), ss$detection_rate, type = "b", pch = 16, col = col, lwd = 2)
        lines(seq_along(vs), ss$mean_precision, type = "b", pch = 1, lty = 2, col = col)
      }
      legend("bottomright", c("eps knee", "eps 0.5", "dashed: precision"), col = c(PAL[["similarity"]], PAL[["mas"]], NA), lwd = c(2, 2, NA), bty = "n", cex = 0.75)
    }
    s <- summ[summ$sweep == "umap_seed", ]
    plot(NA, xlim = range(s$value), ylim = c(0, 1), xlab = "UMAP random_state", ylab = "detection rate", main = "UMAP seed")
    for (e in epss) {
      ss <- s[s$eps == e, ]; lines(ss$value, ss$detection_rate, type = "b", pch = 16, lwd = 2, col = if (e == "knee") PAL[["similarity"]] else PAL[["mas"]])
    }
  })
  SUMMARY$C <<- list(replicates = NREP, seed_sweep_replicates = NREP_SEEDS, umap_seeds = length(SEEDS_UMAP),
                     failed = res$n_failed + res2$n_failed, table = summ, seed_spread = seedspread)
  invisible(df)
}

# ============================================================================================
# D. Alternative clustering
# ============================================================================================
run_D <- function() {
  set_design(DEFAULT_FAMILY)
  one <- function(rep) {
    s <- DATA_SEED(rep); set_design(DEFAULT_FAMILY)
    gen <- ghost_generate(s); mv <- ghost_multiverse(gen); pc <- pair_compat(mv)
    S <- sim_matrix(mv); ids <- rownames(S)
    hc <- hclust(as.dist(pmax(1 - S, 0)), method = "average")
    hc$height <- cummax(hc$height)   # guard against floating-point inversions (cutree needs sorted heights)
    cl05 <- detect(mv, "M0001", 0.5, 4L, s)
    clk <- detect(mv, "M0001", NULL, 4L, s)
    K <- cl05$diagnostics$cluster_count
    emb <- as.matrix(cl05$embedding_2d[, c("x", "y")])
    hd <- dbscan::hdbscan(emb, minPts = 4L)
    ck05 <- detect(mv, "M0001", 0.5, 4L, s, representation = "knn")
    ckk <- detect(mv, "M0001", NULL, 4L, s, representation = "knn")
    runs <- list(
      dbscan_profiles_eps0.5 = cl05, dbscan_profiles_knee = clk,
      hclust_average_K_as_dbscan = make_cl(cutree(hc, k = max(K, 2L)), S, "M0001"),
      hclust_average_h0.3 = make_cl(cutree(hc, h = 0.3), S, "M0001"),
      hclust_average_h0.4 = make_cl(cutree(hc, h = 0.4), S, "M0001"),
      hclust_average_h0.5 = make_cl(cutree(hc, h = 0.5), S, "M0001"),
      hclust_average_h0.6 = make_cl(cutree(hc, h = 0.6), S, "M0001"),
      hdbscan_minPts4_on_umap = make_cl(hd$cluster, S, "M0001"),
      dbscan_knn_eps0.5 = ck05, dbscan_knn_knee = ckk)
    # one-off consistency check of make_cl() against the package on the DBSCAN labelling
    chk <- NA
    if (rep == 1L) {
      lab <- setNames(as.integer(sub("Cluster_", "", cl05$cluster_assignments$cluster_id)), cl05$cluster_assignments$model_id)[ids]
      mc <- make_cl(lab, S, "M0001")$cluster_contrast; pk <- cl05$cluster_contrast
      chk <- isTRUE(all.equal(sort(mc$internal_compatibility), sort(pk$internal_compatibility), tolerance = 1e-5)) &&
        isTRUE(all.equal(sort(mc$prior_compatibility), sort(pk$prior_compatibility), tolerance = 1e-5))
    }
    do.call(rbind, lapply(names(runs), function(nm)
      cbind(data.frame(method = nm, replicate = rep, seed = s, make_cl_check = chk, stringsAsFactors = FALSE),
            eval_cl(runs[[nm]], pc, gen, "M0001"))))
  }
  res <- mclapply_checked(seq_len(NREP), one)
  df <- do.call(rbind, res$ok)
  wcsv(df, "robustness_alt_clustering.csv")
  mc_check <- unique(stats::na.omit(df$make_cl_check))
  summ <- do.call(rbind, lapply(split(df, df$method), function(d) {
    ci <- rate_ci(d$best_strict_ghost)
    data.frame(method = d$method[1], replicates = nrow(d),
               mean_clusters = mean(d$clusters), mean_noise = mean(d$noise),
               mean_best_size = mean(d$best_size), mean_best_recall = mean(d$best_recall), mean_best_precision = mean(d$best_precision),
               share_best_cluster_package_ghost = mean(d$best_pkg_ghost), share_best_cluster_strict_ghost = ci[["rate"]],
               strict_lo = ci[["lo"]], strict_hi = ci[["hi"]],
               share_any_strict_ghost = mean(d$strict_found), exact_recovery_rate = mean(d$primary_exact))
  }))
  rownames(summ) <- NULL
  summ <- summ[match(unique(df$method), summ$method), ]
  wcsv(summ, "robustness_alt_clustering_summary.csv")
  png_fig("alt_clustering", 9, 5, function() {
    op <- par(mar = c(10, 4.5, 3, 1)); on.exit(par(op))
    m <- rbind(recall = summ$mean_best_recall, precision = summ$mean_best_precision, `strict ghost` = summ$share_best_cluster_strict_ghost)
    barplot(m, beside = TRUE, names.arg = summ$method, las = 2, ylim = c(0, 1.3), cex.names = 0.7,
            col = c(PAL[["similarity"]], PAL[["mas"]], PAL[["identified"]]), ylab = "", main = "Cluster holding most planted ghost models")
    legend("topright", c("mean recall", "mean precision", "share qualifying as ghost (strict)"), fill = c(PAL[["similarity"]], PAL[["mas"]], PAL[["identified"]]), bty = "n", cex = 0.75)
  })
  SUMMARY$D <<- list(replicates = NREP, failed = res$n_failed, make_cl_matches_package = mc_check, table = summ)
  invisible(df)
}

# ============================================================================================
# E. Crux stability
# ============================================================================================
crux_vec <- function(mv) {
  cr <- as.data.frame(find_crux(mv, mode = "global", metric = "mas"))
  setNames(cr$delta_u, cr$component_id)
}
compare_crux <- function(base, pert) {
  common <- intersect(names(base), names(pert))
  if (length(common) < 2L) return(c(n_common = length(common), spearman = NA, top_overlap = NA, top_exact = NA, n_top_base = NA,
                                    base_informative = NA, pert_informative = NA))
  b <- base[common]; p <- pert[common]
  tb <- names(b)[b >= max(b) - 1e-9]; tp <- names(p)[p >= max(p) - 1e-9]
  sp <- if (sd(b) == 0 || sd(p) == 0) NA_real_ else suppressWarnings(cor(b, p, method = "spearman"))
  c(n_common = length(common), spearman = sp, top_overlap = as.numeric(length(intersect(tb, tp)) > 0),
    top_exact = as.numeric(identical(names(base)[1], names(pert)[1])), n_top_base = length(tb),
    base_informative = as.numeric(max(b) > 1e-9), pert_informative = as.numeric(max(p) > 1e-9))
}
fix_edge <- function(mv, comp, code) {   # keep the models whose edge `comp` has status code (1 causal, 2 non-causal)
  keep <- which(mv$status[, comp] == code)
  if (length(keep) == 0L || length(keep) == nrow(mv$status)) return(NULL)
  exclude_models(mv, setdiff(seq_len(nrow(mv$status)), keep))
}
random_registry <- function(i) {
  set.seed(31000L + i)
  nn <- sample(8:10, 1L); k <- sample(4:8, 1L)
  nm <- c(LETTERS[seq_len(nn - 1L)], "Y")
  ed <- do.call(rbind, lapply(seq_len(nn - 1L), function(a) data.frame(source = nm[a], target = nm[(a + 1L):nn])))
  ed$direction <- "->"; ed$rule <- sample(c("require", "forbid"), nrow(ed), TRUE)
  expo <- sample(2:(nn - 2L), 1L)
  xy <- which(ed$source == nm[expo] & ed$target == "Y"); ed$rule[xy] <- "require"
  ed$rule[sample(setdiff(seq_len(nrow(ed)), xy), k)] <- "allow"
  build_component_registry(data.frame(name = nm, timing = seq_len(nn)), constraints = ed, exposure = nm[expo], outcome = "Y")
}
run_E <- function() {
  NPERT <- if (QUICK) 3L else 10L        # perturbation draws per random registry
  NREG <- if (QUICK) 10L else 100L
  NSUB_SIM2 <- if (QUICK) 10L else 100L
  free_ids <- function(mv) mv$edges$comp_id[!mv$edges$fixed]
  perturb <- function(mv, base, label, id, seed, draws, exhaustive = FALSE) {
    set.seed(seed); rows <- list()
    fr <- free_ids(mv)
    add <- function(kind, pert, detail) {
      if (is.null(pert)) return()
      cmp <- compare_crux(base, crux_vec(pert))
      rows[[length(rows) + 1L]] <<- data.frame(registry = label, registry_id = id, n_models_full = nrow(mv$status), n_free_edges = length(fr),
                                              perturbation = kind, detail = detail, n_models_pert = length(pert), t(cmp),
                                              stringsAsFactors = FALSE)
    }
    if (exhaustive) {
      for (cmp_id in fr) for (code in 1:2) add("fix_extra_edge", fix_edge(mv, cmp_id, code), sprintf("%s=%d", cmp_id, code))
    } else {
      for (d in seq_len(draws)) {
        e <- sample(fr, 1L); code <- sample(1:2, 1L)
        add("fix_extra_edge", fix_edge(mv, e, code), sprintf("%s=%d", e, code))
      }
    }
    nsub <- if (exhaustive) NSUB_SIM2 else draws
    for (d in seq_len(nsub)) {
      keep <- sort(sample.int(nrow(mv$status), max(2L, round(nrow(mv$status) / 2))))
      add("subsample_50pct", exclude_models(mv, setdiff(seq_len(nrow(mv$status)), keep)), sprintf("draw %d", d))
    }
    do.call(rbind, rows)
  }
  # E1: Simulation 2 registry
  mv2 <- build_multiverse(sim2_registry())
  base2 <- crux_vec(mv2)
  e1 <- perturb(mv2, base2, "sim2", 0L, 32000L, 0L, exhaustive = TRUE)
  # E2: random registries
  one <- function(i) {
    mv <- build_multiverse(random_registry(i)); base <- crux_vec(mv)
    cp <- compatibility(mv, metrics = "mas")
    r <- perturb(mv, base, "random", i, 32000L + i, NPERT)
    r$baseline_mas <- cp$rate[1]; r$base_max_delta_u <- max(base)
    r
  }
  res <- mclapply_checked(seq_len(NREG), one)
  e2 <- do.call(rbind, res$ok)
  e1$baseline_mas <- compatibility(mv2, metrics = "mas")$rate[1]; e1$base_max_delta_u <- max(base2)
  df <- rbind(e1, e2)
  wcsv(df, "robustness_crux_stability.csv")
  agg1 <- function(d) {
    data.frame(runs = nrow(d), informative_baseline = mean(d$base_informative == 1),
               mean_spearman = mean(d$spearman, na.rm = TRUE), median_spearman = median(d$spearman, na.rm = TRUE),
               share_spearman_defined = mean(!is.na(d$spearman)), share_spearman_ge_0.8 = mean(d$spearman >= 0.8, na.rm = TRUE),
               top_overlap_rate = mean(d$top_overlap, na.rm = TRUE), top_exact_rate = mean(d$top_exact, na.rm = TRUE),
               top_overlap_rate_informative = mean(d$top_overlap[d$base_informative == 1], na.rm = TRUE),
               mean_tied_top_size = mean(d$n_top_base, na.rm = TRUE))
  }
  summ <- do.call(rbind, lapply(split(df, list(df$registry, df$perturbation), drop = TRUE), function(d)
    cbind(data.frame(registry = d$registry[1], perturbation = d$perturbation[1]), agg1(d))))
  rownames(summ) <- NULL
  wcsv(summ, "robustness_crux_stability_summary.csv")
  png_fig("crux_stability", 8, 4.5, function() {
    op <- par(mfrow = c(1, 2), mar = c(7, 4.5, 3, 1)); on.exit(par(op))
    grp <- paste(df$registry, df$perturbation, sep = "\n")
    boxplot(spearman ~ grp, data = df, las = 2, ylab = "Spearman rho of single-edge delta U", main = "Ranking correlation", col = "#CCCCCC", cex.axis = 0.7)
    barplot(summ$top_overlap_rate, names.arg = paste(summ$registry, summ$perturbation, sep = "\n"), las = 2, ylim = c(0, 1),
            ylab = "top edge kept (overlaps original top set)", main = "Top-ranked edge", col = PAL[["similarity"]], cex.names = 0.7)
  })
  SUMMARY$E <<- list(random_registries = NREG, draws_per_registry = NPERT, sim2_subsamples = NSUB_SIM2, failed = res$n_failed, table = summ)
  invisible(df)
}

# ============================================================================================
# F. Scaling and sampled-mode accuracy
# ============================================================================================
run_F <- function() {
  ks <- if (QUICK) c(8, 10, 12) else c(8, 10, 12, 14, 16, 18, 20)
  fams <- c("sparse", "dense")
  rows <- list()
  for (fam in fams) for (k in ks) {
    say("  scaling ", fam, " k=", k)
    cmd <- sprintf("ulimit -v 60000000; timeout 900 Rscript %s --scaling-worker=%s:%d 2>/dev/null", shQuote(SCRIPT), fam, k)
    t0 <- Sys.time()
    out <- suppressWarnings(system2("bash", c("-c", shQuote(cmd)), stdout = TRUE))
    st <- attr(out, "status"); wall <- as.numeric(difftime(Sys.time(), t0, units = "secs"))
    ln <- grep("^RES,", out, value = TRUE)
    if (length(ln)) {
      p <- strsplit(ln[1], ",")[[1]][-1]
      rows[[length(rows) + 1L]] <- data.frame(family = p[1], k = as.integer(p[2]), n_models = as.numeric(p[3]), n_classes = as.integer(p[4]),
                                              t_build = as.numeric(p[5]), t_profiles = as.numeric(p[6]), t_compat = as.numeric(p[7]),
                                              t_crux_mas = as.numeric(p[8]), t_total = sum(as.numeric(p[5:8])),
                                              peak_rss_mb = as.numeric(p[9]), similarity = as.numeric(p[10]), mas = as.numeric(p[11]),
                                              identified = as.numeric(p[12]), crux_rows = as.integer(p[13]), top_delta_u = as.numeric(p[14]),
                                              status = "ok", wall_incl_startup = wall, stringsAsFactors = FALSE)
    } else {
      rows[[length(rows) + 1L]] <- data.frame(family = fam, k = k, n_models = 2^k, n_classes = NA, t_build = NA, t_profiles = NA, t_compat = NA,
                                              t_crux_mas = NA, t_total = NA, peak_rss_mb = NA, similarity = NA, mas = NA, identified = NA,
                                              crux_rows = NA, top_delta_u = NA,
                                              status = if (identical(st, 124L)) "timeout" else paste0("failed (exit ", st %||% "?", ")"),
                                              wall_incl_startup = wall, stringsAsFactors = FALSE)
    }
  }
  sc <- do.call(rbind, rows)
  wcsv(sc, "robustness_scaling.csv")
  print(sc[, c("family", "k", "n_models", "n_classes", "t_total", "peak_rss_mb", "status")])

  # sampled-mode accuracy at k = 16
  k16 <- if (QUICK) 12L else 16L
  SEEDS_S <- if (QUICK) 5001:5005 else 5001:5050
  sam <- list()
  for (fam in fams) {
    reg <- load_reg(fam, k16)
    mv <- build_multiverse(reg, max_models = 1e11)
    ex <- compatibility(mv); exr <- setNames(ex$rate, ex$metric)
    for (n in c(1000L, 5000L)) {
      one <- function(sd) {
        ms <- build_multiverse(reg, mode = "sampled", n_sample = n, seed = sd)
        cc <- as.data.frame(compatibility(ms, level = 0.95))
        cbind(data.frame(family = fam, k = k16, n_sample = n, sample_seed = sd, stringsAsFactors = FALSE),
              cc[, c("metric", "rate", "se", "ci_low", "ci_high")])
      }
      r <- mclapply_checked(SEEDS_S, one)
      d <- do.call(rbind, r$ok)
      d$exact <- exr[d$metric]; d$covered <- d$ci_low <= d$exact + 1e-12 & d$exact - 1e-12 <= d$ci_high
      d$abs_error <- abs(d$rate - d$exact)
      sam[[length(sam) + 1L]] <- d
    }
  }
  sd_df <- do.call(rbind, sam)
  wcsv(sd_df, "robustness_sampled.csv")
  ssum <- do.call(rbind, lapply(split(sd_df, list(sd_df$family, sd_df$n_sample, sd_df$metric), drop = TRUE), function(d) {
    ci <- rate_ci(d$covered)
    data.frame(family = d$family[1], k = d$k[1], n_sample = d$n_sample[1], metric = d$metric[1], exact = d$exact[1],
               mean_estimate = mean(d$rate), mean_abs_error = mean(d$abs_error), max_abs_error = max(d$abs_error),
               mean_se = mean(d$se), sd_of_estimates = sd(d$rate), coverage_95 = ci[["rate"]], coverage_lo = ci[["lo"]], coverage_hi = ci[["hi"]],
               mean_ci_width = mean(d$ci_high - d$ci_low), seeds = nrow(d))
  }))
  rownames(ssum) <- NULL
  wcsv(ssum, "robustness_sampled_summary.csv")
  png_fig("scaling", 9, 4.5, function() {
    op <- par(mfrow = c(1, 2), mar = c(4.5, 4.5, 3, 1)); on.exit(par(op))
    okd <- sc[sc$status == "ok", ]
    plot(NA, xlim = range(ks), ylim = range(pmax(okd$t_total, 1e-3)), log = "y", xlab = "k (free edges; 2^k models)",
         ylab = "seconds (build + profiles + compat + crux MAS)", main = "Wall time")
    for (j in seq_along(fams)) { d <- okd[okd$family == fams[j], ]; lines(d$k, pmax(d$t_total, 1e-3), type = "b", pch = 16, lwd = 2, col = c(PAL[["similarity"]], PAL[["mas"]])[j]) }
    legend("topleft", fams, col = c(PAL[["similarity"]], PAL[["mas"]]), lwd = 2, pch = 16, bty = "n")
    plot(NA, xlim = range(ks), ylim = range(okd$peak_rss_mb), log = "y", xlab = "k", ylab = "peak RSS (MB, VmHWM)", main = "Memory")
    for (j in seq_along(fams)) { d <- okd[okd$family == fams[j], ]; lines(d$k, d$peak_rss_mb, type = "b", pch = 16, lwd = 2, col = c(PAL[["similarity"]], PAL[["mas"]])[j]) }
  })
  SUMMARY$F <<- list(scaling = sc, sampled_k = k16, sample_seeds = length(SEEDS_S), sampled = ssum)
  invisible(NULL)
}

# ---- main -------------------------------------------------------------------------------------
started <- Sys.time()
say("robustness analyses; quick = ", QUICK, ", cores = ", CORES, ", replicates = ", NREP, ", parts = ", paste(ONLY_R, collapse = ","))
if ("F" %in% ONLY_R) timed2("F scaling and sampled accuracy", run_F())   # first, while the machine is quiet
if ("A" %in% ONLY_R) timed2("A specificity", run_A())
if ("B" %in% ONLY_R) timed2("B sensitivity", run_B())
if ("C" %in% ONLY_R) timed2("C UMAP / DBSCAN settings", run_C())
if ("D" %in% ONLY_R) timed2("D alternative clustering", run_D())
if ("E" %in% ONLY_R) timed2("E crux stability", run_E())

git <- function(a) tryCatch(suppressWarnings(system2("git", a, stdout = TRUE, stderr = FALSE)), error = function(e) NA_character_)
meta <- list(script = "simulations/run_robustness.R", quick = QUICK, cores = CORES, replicates = NREP,
             seeds = "data seeds 1001-1100 (rep r -> 1000 + r); see script header",
             package_version = as.character(utils::packageVersion("theoRy")),
             git_commit = git(c("rev-parse", "HEAD"))[1], git_dirty = length(git(c("status", "--porcelain"))) > 0L,
             started = format(started, "%Y-%m-%d %H:%M:%S %Z"), finished = format(Sys.time(), "%Y-%m-%d %H:%M:%S %Z"),
             wall_time_seconds = c(TIMES, total = as.numeric(difftime(Sys.time(), started, units = "secs"))),
             r_version = R.version.string,
             packages = vapply(c("data.table", "uwot", "dbscan", "jsonlite", "dagitty"), function(p)
               if (requireNamespace(p, quietly = TRUE)) as.character(utils::packageVersion(p)) else NA_character_, ""))
partial <- length(setdiff(c("A", "B", "C", "D", "E", "F"), ONLY_R)) > 0L
if (partial && file.exists(PRE("robustness_summary.json"))) {   # --only=...: update the parts that were rerun
  old <- jsonlite::fromJSON(PRE("robustness_summary.json"), simplifyVector = FALSE)
  for (nm in names(SUMMARY)) old[[nm]] <- SUMMARY[[nm]]
  meta$wall_time_seconds <- utils::modifyList(old$metadata$wall_time_seconds, as.list(TIMES))
  meta$partial_rerun_of <- paste(ONLY_R, collapse = ",")
  old$metadata <- meta
  write_json(old, "robustness_summary.json")
} else write_json(c(list(metadata = meta), SUMMARY), "robustness_summary.json")
say("finished in ", round(as.numeric(difftime(Sys.time(), started, units = "mins")), 1), " min; results in ", RES_DIR)
