#!/usr/bin/env Rscript
# Regenerates the simulations of the AStA paper with theoRy 0.3.0.
#
#   Rscript simulations/run_simulations.R              # full run (REPLICATES = 100)
#   Rscript simulations/run_simulations.R --quick      # smoke run (5 replicates)
#   Rscript simulations/run_simulations.R --legacy     # also run the 0.2.0 representation
#   Rscript simulations/run_simulations.R --only=1,3   # a subset of the simulations
#
# This is the R port of simulations/scripts/run_simulations.py (tag v0.2.0-asta).
# The designs (nodes, timing, constraints, seeds, family sizes, probabilities,
# neighbourhoods, replicate counts, eps sweep, thresholds, gates) follow the
# Python script; the models are complete DAGs (see simulations/README.md for
# every translation decision). R's random number generator differs from
# numpy's, so numbers agree with the 0.2.0 outputs in design, not bit for bit.
# Outputs: simulations/results/v0.3.0/ and simulations/figures/v0.3.0/.

# ---- setup --------------------------------------------------------------------
args <- commandArgs(trailingOnly = TRUE)
QUICK <- "--quick" %in% args
LEGACY <- "--legacy" %in% args
ONLY <- {
  a <- grep("^--only=", args, value = TRUE)
  if (length(a)) as.integer(strsplit(sub("^--only=", "", a[1]), ",")[[1]]) else 1:3
}
CORES <- {
  a <- grep("^--cores=", args, value = TRUE)
  if (length(a)) as.integer(sub("^--cores=", "", a[1])) else max(1L, min(8L, parallel::detectCores() - 1L))
}
script_path <- sub("^--file=", "", grep("^--file=", commandArgs(FALSE), value = TRUE)[1])
ROOT <- if (is.na(script_path)) getwd() else normalizePath(file.path(dirname(script_path), ".."))
setwd(ROOT)
stopifnot("run from the theoRy repository" = file.exists("DESCRIPTION"))
if (requireNamespace("devtools", quietly = TRUE)) {
  suppressMessages(devtools::load_all(ROOT, quiet = TRUE))
} else {
  suppressMessages(library(theoRy))
}
for (p in c("jsonlite", "uwot", "dbscan")) {
  if (!requireNamespace(p, quietly = TRUE)) stop("package '", p, "' is needed; install.packages('", p, "')")
}

SEED <- 42L
REPLICATES <- if (QUICK) 5L else 100L
SAMPLE_BLOCKS <- 20L
RELIABILITY_GATE_REQUIRED <- 75     # of 100 (scaled in --quick runs)
RELIABILITY_JOINT_GATE_REQUIRED <- 70
NEIGHBORHOODS <- list(Focused = 1L, Moderate = 2L, Broad = 3L, Full = 6L)
GHOST_PRIMARY_EPS <- 0.50
GHOST_PRIMARY_MIN_SAMPLES <- 4L
GHOST_EPS_SWEEP <- c(strict = 0.20, figure = 0.35, reference = 0.50)   # Python values
GHOST_EPS_EXTENDED <- c(0.25, 0.30, 0.40, 0.60, 0.70, 0.80)            # added for the R scale
GHOST_SECONDARY_MIN_SAMPLES <- 10L
GHOST_INTERNAL_THRESHOLD <- 0.60
GHOST_WITHIN_MAS_THRESHOLD <- 0.60
GHOST_WITHIN_IDENTIFIED_THRESHOLD <- 0.60
GHOST_REFERENCE_SIMILARITY_THRESHOLD <- 0.50
GHOST_REFERENCE_MAS_THRESHOLD <- 0.50
FLIP_PROBABILITY <- 0.02
HETEROGENEOUS_CAUSAL_PROBABILITY <- 0.50

RES_DIR <- file.path("simulations", "results", "v0.3.0")
FIG_DIR <- file.path("simulations", "figures", "v0.3.0")
dir.create(RES_DIR, recursive = TRUE, showWarnings = FALSE)
dir.create(FIG_DIR, recursive = TRUE, showWarnings = FALSE)

CHECKS <- list()
check <- function(name, ok, detail = "") {
  ok <- isTRUE(ok)
  CHECKS[[length(CHECKS) + 1L]] <<- list(check = name, passed = ok, detail = as.character(detail))
  if (!ok) message("  CHECK FAILED: ", name, if (nzchar(detail)) paste0(" (", detail, ")"))
  invisible(ok)
}
say <- function(...) message(format(Sys.time(), "%H:%M:%S "), ...)
r6 <- function(x) round(x, 6)

write_csv <- function(df, name) {
  utils::write.csv(df, file.path(RES_DIR, name), row.names = FALSE, na = "")
}
write_json <- function(x, name) {
  jsonlite::write_json(x, file.path(RES_DIR, name), auto_unbox = TRUE, pretty = TRUE,
                       digits = NA, na = "null", null = "null")
}
to_json <- function(x) as.character(jsonlite::toJSON(x, auto_unbox = TRUE))

save_fig <- function(name, width, height, draw) {
  png(file.path(FIG_DIR, paste0(name, ".png")), width = width, height = height, units = "in",
      res = 300, type = "cairo")
  draw(); dev.off()
  svg(file.path(FIG_DIR, paste0(name, ".svg")), width = width, height = height)
  draw(); dev.off()
}

# Palette (Okabe-Ito based, colour-blind safe)
PAL <- c(similarity = "#0072B2", mas = "#D55E00", identified = "#009E73", baseline = "#999999",
         post = "#CC79A7", noise = "#7F7F7F")

edge_labels <- function(mv) setNames(paste(mv$edges$source, mv$edges$direction, mv$edges$target), mv$edges$comp_id)

# Crux table (single edges or sets) in a flat, CSV-friendly form.
crux_table <- function(mv, mode, metric, set_size = 1L, top = Inf) {
  cr <- as.data.frame(find_crux(mv, mode = mode, metric = metric, set_size = set_size))
  lab <- edge_labels(mv)
  if (!nrow(cr)) return(NULL)
  cr <- cr[seq_len(min(top, nrow(cr))), , drop = FALSE]
  if (set_size == 1L) {
    data.frame(mode = mode, metric = metric, set_size = 1L, rank = cr$rank, tied = cr$tied,
               component_id = cr$component_id, claim = unname(lab[cr$component_id]),
               delta_u = cr$delta_u, delta_u_causal = cr$delta_u_causal,
               delta_u_non_causal = cr$delta_u_non_causal, best_resolution = cr$best_resolution,
               baseline = cr$baseline_compatibility,
               post_resolution = pmax(cr$post_compatibility_causal, cr$post_compatibility_non_causal),
               n_models = cr$model_count, n_dyads = cr$dyad_count, stringsAsFactors = FALSE)
  } else {
    data.frame(mode = mode, metric = metric, set_size = set_size, rank = cr$rank, tied = cr$tied,
               components = vapply(strsplit(cr$components, ";"), function(i) paste(lab[i], collapse = " + "), ""),
               assignment = cr$assignment, delta_u_joint = cr$delta_u_joint,
               individual_delta_u = cr$individual_delta_u, synergy = cr$synergy,
               baseline = cr$baseline_compatibility, stringsAsFactors = FALSE)
  }
}

pair_list <- function(...) lapply(list(...), function(p) p)
E <- function(...) { x <- c(...); split(x, ceiling(seq_along(x) / 2)) }   # E("A","B","C","D") -> pairs

# ---- Simulation 1: consensus illusion ---------------------------------------------
# 1A (MAS design): the confounder set; 1B (identified design): forced conditioning
# on a collider. 7 variable edges: the first is the focal edge, the other six are the
# "context" edges; the models of a context form a completion block.
SIM1 <- list(
  "1A" = list(
    design = "mas_adjustment_sets",
    nodes = data.frame(name = c("X1", paste0("X", 2:6), "X7", "X8", "Y"),
                       timing = c(2, rep(1, 5), 3, 4, 5), stringsAsFactors = FALSE),
    fixed = E("X1", "X7", "X7", "X8", "X8", "Y", "X1", "Y", "X2", "Y", "X3", "Y", "X4", "Y", "X5", "Y", "X6", "Y"),
    variable = E("X6", "X1", "X2", "X1", "X3", "X1", "X4", "X1", "X5", "X1", "X2", "X7", "X3", "X7")),
  "1B" = list(
    design = "forced_conditioning_collider",
    nodes = data.frame(name = c("X2", "X1", "X3", "X4", "X5", "Y", "X6"),
                       timing = c(1, 2, 3, 4, 5, 6, 7), stringsAsFactors = FALSE),
    fixed = E("X2", "X1", "X2", "Y", "X1", "Y", "Y", "X6"),
    variable = E("X1", "X6", "X3", "X4", "X3", "X5", "X4", "X5", "X3", "Y", "X4", "Y", "X5", "Y")))

sim1_build <- function(label, legacy = FALSE) {
  d <- SIM1[[label]]
  both <- c(d$fixed, d$variable)
  cons <- data.frame(source = vapply(both, `[`, "", 1), target = vapply(both, `[`, "", 2),
                     direction = "->", rule = c(rep("require", length(d$fixed)), rep("allow", length(d$variable))),
                     stringsAsFactors = FALSE)
  reg <- build_component_registry(d$nodes, constraints = cons, exposure = "X1", outcome = "Y")
  mv <- build_multiverse(reg)
  stopifnot(length(mv) == 128L)
  key <- paste(mv$edges$source, mv$edges$target)
  vk <- vapply(d$variable, paste, "", collapse = " ")
  fcol <- match(vk[1], key); ccols <- match(vk[-1], key)
  ctx <- mv$status[, ccols, drop = FALSE] == 1L
  pattern <- apply(ctx * 1L, 1L, paste, collapse = "")
  tab <- data.frame(model_id = mv$model_ids, block = match(pattern, sort(unique(pattern))),
                    distance = rowSums(ctx), stringsAsFactors = FALSE)
  out <- list(label = label, design = d$design, registry = reg, mv = mv, tab = tab, nodes = d$nodes,
              fixed = d$fixed, variable = d$variable, focal_comp = mv$edges$comp_id[fcol])
  # block members: the completions of the focal edge (2 complete models per context)
  out$members <- split(tab$model_id, tab$block)
  out$block_distance <- tapply(tab$distance, tab$block, unique)
  if (legacy) {
    # the 0.2.0 partial theory of a block: same context, focal edge "unknown"
    rec <- as.data.frame(multiverse_models(mv))
    firsts <- tab$model_id[!duplicated(tab$block)]
    part <- do.call(rbind, lapply(seq_along(firsts), function(b) {
      r <- rec[rec$model_id == firsts[b], ]
      r$model_id <- sprintf("P%04d", tab$block[match(firsts[b], tab$model_id)])
      r$status[r$comp_id == out$focal_comp] <- "unknown"
      r
    }))
    out$mv <- as_multiverse(reg, rbind(rec, part))
    out$members <- lapply(names(out$members), function(b)
      c(out$members[[b]], sprintf("P%04d", as.integer(b))))
    names(out$members) <- sort(unique(tab$block))
    stopifnot(length(out$mv) == 192L)
  }
  out
}

subset_rates <- function(mv, ids) {
  drop <- setdiff(mv$model_ids, ids)
  sub <- if (length(drop)) exclude_models(mv, drop) else mv
  cp <- compatibility(sub)
  s <- cp$rate[cp$metric == "similarity"]; m <- cp$rate[cp$metric == "mas"]
  i <- cp$rate[cp$metric == "identified"]
  data.frame(n_models = length(ids), n_dyads = cp$n_dyads[1], mean_similarity_rate = r6(s),
             mas_compatibility_rate = r6(m), identified_compatibility_rate = r6(i),
             similarity_minus_mas = r6(s - m), similarity_minus_identified = r6(s - i))
}

ids_of_blocks <- function(des, blocks) unlist(des$members[as.character(blocks)], use.names = FALSE)

run_sim1_design <- function(label, legacy = FALSE) {
  des <- sim1_build(label, legacy)
  mv <- des$mv
  per_block <- if (legacy) 3L else 2L
  nb <- length(des$members)
  census <- subset_rates(mv, mv$model_ids)
  rows <- do.call(rbind, lapply(names(NEIGHBORHOODS), function(nm) {
    blocks <- which(des$block_distance <= NEIGHBORHOODS[[nm]])
    ids <- ids_of_blocks(des, blocks)
    cbind(data.frame(design_label = label, design = des$design, neighborhood = nm,
                     max_context_departures = NEIGHBORHOODS[[nm]], completion_blocks = length(blocks),
                     models = length(ids), ordered_dyads = length(ids) * (length(ids) - 1L)),
          subset_rates(mv, ids))
  }))
  check(paste(label, if (legacy) "legacy", "dyads = n (n - 1)"), all(rows$n_dyads == rows$ordered_dyads))
  check(paste(label, if (legacy) "legacy", "full neighbourhood = census"),
        isTRUE(all.equal(rows$mean_similarity_rate[4], census$mean_similarity_rate)))
  if (legacy) {
    check("1A/1B legacy model counts 21/66/126/192", identical(as.integer(rows$models), c(21L, 66L, 126L, 192L)))
  } else {
    check(paste(label, "model counts 14/44/84/128"), identical(as.integer(rows$models), c(14L, 44L, 84L, 128L)))
  }
  sample_ids <- function(seed) { set.seed(seed); ids_of_blocks(des, sort(sample.int(nb, SAMPLE_BLOCKS))) }
  displayed <- subset_rates(mv, sample_ids(SEED))
  samp <- rbind(cbind(data.frame(design_label = label, analysis = "full census", sample_blocks = nb), census),
                cbind(data.frame(design_label = label, analysis = "sample (seed 42)", sample_blocks = SAMPLE_BLOCKS), displayed))
  rel <- do.call(rbind, lapply(seq_len(REPLICATES), function(rep) {
    s <- 1000L + rep
    m <- subset_rates(mv, sample_ids(s))
    cbind(data.frame(design_label = label, replicate = rep, sample_seed = s), m,
          similarity_error = r6(m$mean_similarity_rate - census$mean_similarity_rate),
          mas_error = r6(m$mas_compatibility_rate - census$mas_compatibility_rate),
          identified_error = r6(m$identified_compatibility_rate - census$identified_compatibility_rate),
          similarity_minus_mas_error = r6(m$similarity_minus_mas - census$similarity_minus_mas),
          similarity_minus_identified_error = r6(m$similarity_minus_identified - census$similarity_minus_identified))
  }))
  stat <- function(x) list(mean = r6(mean(x)), sd = r6(stats::sd(x)), min = r6(min(x)), max = r6(max(x)))
  crux <- do.call(rbind, lapply(c("similarity", "mas", "identified"), function(me) {
    mode <- if (legacy) "marginal" else "global"
    cbind(design_label = label, crux_table(mv, mode, me, 1L, top = 3L))
  }))
  list(label = label, des = des, summary = rows, sampling = samp, reliability = rel, crux = crux,
       census = census, displayed = displayed, per_block = per_block,
       reliability_summary = list(replicates = REPLICATES, sample_blocks = SAMPLE_BLOCKS,
                                  models_per_sample = SAMPLE_BLOCKS * per_block,
                                  similarity = stat(rel$mean_similarity_rate), mas = stat(rel$mas_compatibility_rate),
                                  identified = stat(rel$identified_compatibility_rate),
                                  similarity_error = stat(rel$similarity_error), mas_error = stat(rel$mas_error),
                                  identified_error = stat(rel$identified_error)))
}

run_sim1 <- function(legacy = FALSE) {
  sfx <- if (legacy) "_legacy" else ""
  res <- list(A = run_sim1_design("1A", legacy), B = run_sim1_design("1B", legacy))
  for (k in c("A", "B")) {
    r <- res[[k]]; lb <- tolower(r$label)
    write_csv(r$summary, sprintf("simulation_%s_consensus_summary%s.csv", lb, sfx))
    write_csv(r$sampling, sprintf("simulation_%s_consensus_sampling_summary%s.csv", lb, sfx))
    write_csv(r$reliability, sprintf("simulation_%s_consensus_sampling_reliability%s.csv", lb, sfx))
  }
  a <- res$A$summary; b <- res$B$summary
  combined <- data.frame(neighborhood = a$neighborhood, models = a$models,
                         `1A_mean_similarity` = a$mean_similarity_rate, `1A_mas_compatibility` = a$mas_compatibility_rate,
                         `1A_identified_compatibility` = a$identified_compatibility_rate,
                         `1B_mean_similarity` = b$mean_similarity_rate, `1B_mas_compatibility` = b$mas_compatibility_rate,
                         `1B_identified_compatibility` = b$identified_compatibility_rate, check.names = FALSE)
  write_csv(combined, sprintf("simulation_1_consensus_summary%s.csv", sfx))
  write_csv(rbind(res$A$crux, res$B$crux), sprintf("simulation_1_consensus_crux%s.csv", sfx))
  write_json(lapply(res, function(r) list(
    design_label = r$label, design = r$design, representation = if (legacy) "legacy (unknown focal edge, 192 models)" else "complete DAGs (128 models)",
    nodes = r$des$nodes, fixed_edges = vapply(r$des$fixed, paste, "", collapse = "->"),
    variable_edges = vapply(r$des$variable, paste, "", collapse = "->"), focal_edge = paste(r$des$variable[[1]], collapse = "->"),
    completion_blocks = length(r$des$members), neighborhoods = r$summary, census = r$census,
    displayed_sample = r$displayed, reliability = r$reliability_summary,
    crux_top3 = r$crux)), sprintf("simulation_1_consensus_results%s.json", sfx))
  if (!legacy) {
    save_fig("figure_1_consensus_neighborhoods", 9, 3.8, function() {
      op <- par(mfrow = c(1, 2), mar = c(4, 4, 3, 1)); on.exit(par(op))
      for (k in c("A", "B")) {
        s <- res[[k]]$summary
        plot(NA, xlim = c(1, 4), ylim = c(0, 1), xaxt = "n", xlab = "Neighbourhood of the prior model",
             ylab = "Compatibility", main = paste0("Simulation ", res[[k]]$label))
        axis(1, 1:4, s$neighborhood)
        for (m in c("similarity", "mas", "identified")) {
          y <- s[[c(similarity = "mean_similarity_rate", mas = "mas_compatibility_rate",
                    identified = "identified_compatibility_rate")[[m]]]]
          lines(1:4, y, type = "b", pch = 19, col = PAL[[m]], lwd = 2)
        }
        if (k == "A") legend("right", c("Similarity", "MAS", "Identified"), col = PAL[c("similarity", "mas", "identified")],
                             pch = 19, lwd = 2, bty = "n", cex = 0.8)
      }
    })
  }
  res
}

# ---- Simulation 2: crux of an 81 / 16 model multiverse -------------------------------
SIM2_TIMING <- c(X2 = 1, X1 = 2, X4 = 3, X3 = 4, Y = 5)
SIM2_UNCERTAIN <- E("X2", "X1", "X2", "X3", "X1", "X4", "X4", "X3")

sim2_registry <- function() {
  nm <- names(SIM2_TIMING)
  fwd <- do.call(rbind, lapply(nm, function(s) do.call(rbind, lapply(nm, function(t)
    if (SIM2_TIMING[[s]] < SIM2_TIMING[[t]]) data.frame(source = s, target = t) else NULL))))
  unc <- vapply(SIM2_UNCERTAIN, paste, "", collapse = " ")
  fwd$rule <- ifelse(paste(fwd$source, fwd$target) %in% unc, "allow", "require")
  fwd$direction <- "->"
  stopifnot(nrow(fwd) == 10L, sum(fwd$rule == "allow") == 4L)
  build_component_registry(data.frame(name = nm, timing = unname(SIM2_TIMING), stringsAsFactors = FALSE),
                           constraints = fwd, exposure = "X1", outcome = "Y")
}

run_sim2 <- function(legacy = FALSE) {
  sfx <- if (legacy) "_legacy" else ""
  reg <- sim2_registry()
  mv <- if (legacy) build_multiverse(reg, edge_statuses = c("causal", "unknown", "non-causal"))
        else build_multiverse(reg)
  mode <- if (legacy) "marginal" else "global"
  expected <- if (legacy) 81L else 16L
  check(paste("Sim 2", if (legacy) "legacy", "model count"), length(mv) == expected, length(mv))
  singles <- do.call(rbind, lapply(c("similarity", "mas", "identified"), function(me) crux_table(mv, mode, me, 1L)))
  joint <- do.call(rbind, lapply(c("similarity", "mas", "identified"), function(me)
    do.call(rbind, lapply(2:3, function(k) crux_table(mv, mode, me, k)))))
  write_csv(singles, sprintf("simulation_2_crux_summary%s.csv", sfx))
  write_csv(joint, sprintf("simulation_2_crux_joint%s.csv", sfx))
  cp <- compatibility(mv)
  mas_top <- singles[singles$metric == "mas" & singles$rank == 1L, ][1, ]
  check("Sim 2 MAS delta U = post - baseline",
        abs((mas_top$post_resolution - mas_top$baseline) - mas_top$delta_u) < 1e-6)
  write_json(list(representation = if (legacy) "legacy: 3 statuses, 81 models, marginal crux" else "complete DAGs: 16 models, global crux",
                  n_models = length(mv), n_dyads = cp$n_dyads[1],
                  uncertain_edges = vapply(SIM2_UNCERTAIN, paste, "", collapse = "->"),
                  fixed_edges = setdiff(paste(reg$source, reg$target)[reg$type == "edge"],
                                        vapply(SIM2_UNCERTAIN, paste, "", collapse = " ")),
                  baseline = as.data.frame(cp)[, c("metric", "rate")],
                  single_edge_crux = singles, joint_crux = joint),
             sprintf("simulation_2_crux_results%s.json", sfx))
  if (!legacy) {
    save_fig("figure_2_phase_transition", 10, 4.2, function() {
      op <- par(mfrow = c(1, 2), mar = c(6.5, 4.5, 3, 1)); on.exit(par(op))
      s <- singles[singles$metric %in% c("similarity", "mas"), ]
      claims <- unique(s$claim[s$metric == "similarity"])
      m <- rbind(similarity = s$delta_u[s$metric == "similarity"][match(claims, s$claim[s$metric == "similarity"])],
                 mas = s$delta_u[s$metric == "mas"][match(claims, s$claim[s$metric == "mas"])])
      colnames(m) <- claims
      barplot(m, beside = TRUE, col = PAL[c("similarity", "mas")], las = 2, ylab = "Delta U",
              main = "Return from resolving one claim", ylim = c(0, max(m) * 1.15))
      legend("topright", c("Structural similarity", "MAS compatibility"), fill = PAL[c("similarity", "mas")], bty = "n", cex = 0.8)
      top <- s[s$rank == 1L, ]
      top <- top[!duplicated(top$metric), ]
      m2 <- rbind(baseline = top$baseline, post = top$post_resolution)
      colnames(m2) <- c("Structural similarity", "MAS compatibility")[match(top$metric, c("similarity", "mas"))]
      barplot(m2, beside = TRUE, col = PAL[c("baseline", "post")], ylim = c(0, 1.02), ylab = "Mean pairwise score",
              main = "Compatibility before and after resolution")
      legend("topleft", c("Full multiverse", "Best post-resolution value"), fill = PAL[c("baseline", "post")], bty = "n", cex = 0.8)
    })
  }
  list(mv = mv, singles = singles, joint = joint, compat = cp)
}

# ---- Simulation 3: ghost clusters ------------------------------------------------------
G_ORDER <- c("X2", "X3", "X1", "X4", "X5", "X6", "X7", "Y")
G_TIMING <- setNames(seq_along(G_ORDER), G_ORDER)
G_FAMILY <- c(mainstream = 30L, ghost = 12L, heterogeneous = 158L)
G_REFERENCE <- "M0001"
G_EXPOSURE <- "X1"; G_OUTCOME <- "Y"
G_FIXED <- "X1>Y"
G_PROTECTED <- list(
  "X2>X3" = c(mainstream = "causal", ghost = "non-causal"),
  "X2>X1" = c(mainstream = "non-causal", ghost = "causal"),
  "X3>X1" = c(mainstream = "causal", ghost = "causal"),
  "X2>Y" = c(mainstream = "causal", ghost = "causal"),
  "X3>Y" = c(mainstream = "causal", ghost = "causal"),
  "X1>Y" = c(mainstream = "causal", ghost = "causal"))
G_EDGES <- do.call(rbind, lapply(1:7, function(i)
  data.frame(source = G_ORDER[i], target = G_ORDER[(i + 1):8], stringsAsFactors = FALSE)))
G_EDGES$key <- paste0(G_EDGES$source, ">", G_EDGES$target)
G_SEQUENTIAL <- c("X2>X3", "X3>X1", "X1>X4", "X4>X5", "X5>X6", "X6>X7", "X7>Y")

ghost_prototype <- function(mainstream) {
  causal <- logical(nrow(G_EDGES))
  for (k in seq_len(nrow(G_EDGES))) {
    key <- G_EDGES$key[k]; s <- G_EDGES$source[k]; t <- G_EDGES$target[k]
    if (key %in% names(G_PROTECTED)) {
      causal[k] <- G_PROTECTED[[key]][[if (mainstream) "mainstream" else "ghost"]] == "causal"
    } else if (mainstream) {
      causal[k] <- key %in% G_SEQUENTIAL || t == "Y"
    } else {
      causal[k] <- (s %in% c("X2", "X3") && t %in% c("X1", "X4", "X5", "X6", "X7", "Y")) || key == "X1>Y"
    }
  }
  causal
}
G_PROTO <- list(mainstream = ghost_prototype(TRUE), ghost = ghost_prototype(FALSE))
local({
  pm <- G_PROTO$mainstream; pg <- G_PROTO$ghost
  stopifnot(nrow(G_EDGES) == 28L, sum(pm) == 13L, sum(pg) == 13L, sum(pm & pg) == 4L,
            sum(pm != pg) == 18L, sum(!pm & !pg) == 6L)
  num <- 8 + sum(pm & pg) + sum(!pm & !pg); den <- num + 2 * sum(pm != pg)
  stopifnot(num == 18, den == 54)
})

ghost_registry <- function() {
  cons <- data.frame(source = G_EDGES$source, target = G_EDGES$target, direction = "->", rule = "allow",
                     stringsAsFactors = FALSE)
  build_component_registry(data.frame(name = G_ORDER, timing = unname(G_TIMING), stringsAsFactors = FALSE),
                           constraints = cons, exposure = G_EXPOSURE, outcome = G_OUTCOME)
}
G_REG <- ghost_registry()
local({
  e <- G_REG[G_REG$type == "edge", ]
  stopifnot(nrow(e) == 28L)
})

# 200 complete DAGs: families in order mainstream, ghost, heterogeneous; duplicates are
# rejected and redrawn from the same random stream (as in the Python design).
ghost_generate <- function(seed) {
  set.seed(seed)
  n <- sum(G_FAMILY)
  mat <- matrix(FALSE, n, nrow(G_EDGES))
  family <- character(n); sigs <- character(n); i <- 0L
  for (fam in names(G_FAMILY)) {
    for (j in seq_len(G_FAMILY[[fam]])) {
      repeat {
        v <- logical(nrow(G_EDGES))
        for (k in seq_len(nrow(G_EDGES))) {
          key <- G_EDGES$key[k]
          if (key %in% G_FIXED) v[k] <- TRUE
          else if (fam == "heterogeneous") v[k] <- stats::runif(1) < HETEROGENEOUS_CAUSAL_PROBABILITY
          else {
            causal <- G_PROTO[[fam]][k]
            if (key %in% names(G_PROTECTED)) causal <- G_PROTECTED[[key]][[fam]] == "causal"
            else if (stats::runif(1) < FLIP_PROBABILITY) causal <- !causal
            v[k] <- causal
          }
        }
        sig <- paste(as.integer(v), collapse = "")
        if (!sig %in% sigs[seq_len(i)]) break
      }
      i <- i + 1L
      mat[i, ] <- v; sigs[i] <- sig; family[i] <- fam
    }
  }
  ids <- sprintf("M%04d", seq_len(n))
  names(family) <- ids
  list(mat = mat, family = family, ids = ids, signatures = sigs)
}

ghost_multiverse <- function(gen) {
  nodes <- G_REG[G_REG$type == "node", ]; edges <- G_REG[G_REG$type == "edge", ]
  ecomp <- edges$comp_id[match(G_EDGES$key, paste0(edges$source, ">", edges$target))]
  n <- length(gen$ids)
  nd <- data.frame(model_id = rep(gen$ids, each = nrow(nodes)), comp_id = rep(nodes$comp_id, n),
                   status = "present", timing = rep(unname(G_TIMING[nodes$source]), n), stringsAsFactors = FALSE)
  ed <- data.frame(model_id = rep(gen$ids, each = length(ecomp)), comp_id = rep(ecomp, n),
                   status = ifelse(as.vector(t(gen$mat)), "causal", "non-causal"), timing = NA_integer_,
                   stringsAsFactors = FALSE)
  mv <- as_multiverse(G_REG, rbind(nd, ed))
  stopifnot(identical(mv$model_ids, gen$ids))
  mv
}

# MAS and identified compatibility of every ordered pair, via the class table.
pair_compat <- function(mv) {
  prof <- profile_models(mv)
  m <- prof$models; cl <- prof$classes
  cls <- match(m$profile_id[match(mv$model_ids, m$model_id)], cl$class_id)
  sets <- lapply(cl$mas_key, function(k) if (identical(k, "<none>")) character() else strsplit(k, "|", fixed = TRUE)[[1]])
  K <- nrow(cl)
  kmas <- matrix(FALSE, K, K)
  for (a in seq_len(K)) for (b in seq_len(K)) kmas[a, b] <- length(intersect(sets[[a]], sets[[b]])) > 0L
  kid <- outer(cl$identified, cl$identified, `&`) & outer(cl$z_key, cl$z_key, `==`)
  list(mas = kmas[cls, cls, drop = FALSE], ident = kid[cls, cls, drop = FALSE], ids = mv$model_ids)
}

agg <- function(M, ego, alter) {
  if (!length(ego) || !length(alter)) return(list(n = 0L, sum = 0, rate = NA_real_))
  sub <- M[ego, alter, drop = FALSE]
  keep <- !outer(ego, alter, `==`)
  n <- sum(keep)
  list(n = n, sum = sum(sub[keep]), rate = if (n) sum(sub[keep]) / n else NA_real_)
}
pool <- function(a, b) {
  n <- a$n + b$n
  list(n = n, sum = a$sum + b$sum, rate = if (n) (a$sum + b$sum) / n else NA_real_)
}

composition <- function(ids, family) {
  f <- factor(family[ids], levels = names(G_FAMILY))
  as.list(table(f))
}

# Strict Simulation 3 classification of every cluster (Python
# _simulation_3_cluster_classification): common gate (within similarity, MAS and
# identified all > 0.60), then mainstream (similarity to the reference > 0.50) or
# ghost (< 0.50 and pooled MAS compatibility with the reference group < 0.50);
# everything else is "fragmented". All 39,800 dyads of a complete-DAG
# multiverse are comparable, so no dyad is ever unavailable.
classify_clusters <- function(cl, pc, family) {
  ids <- pc$ids
  asg <- cl$cluster_assignments
  ref_cluster <- asg$cluster_id[match(G_REFERENCE, asg$model_id)]
  members <- split(match(asg$model_id[!is.na(asg$cluster_id)], ids), asg$cluster_id[!is.na(asg$cluster_id)])
  refm <- if (!is.na(ref_cluster)) members[[ref_cluster]] else integer()
  ct <- cl$cluster_contrast
  out <- do.call(rbind, lapply(sort(ct$cluster_id), function(cid) {
    row <- ct[ct$cluster_id == cid, ]
    m <- members[[cid]]
    wm <- agg(pc$mas, m, m); wi <- agg(pc$ident, m, m)
    toref <- agg(pc$mas, m, refm); fromref <- agg(pc$mas, refm, m)
    refmas <- pool(toref, fromref)
    internal <- row$internal_compatibility; refsim <- row$prior_compatibility
    common <- isTRUE(internal > GHOST_INTERNAL_THRESHOLD) && isTRUE(wm$rate > GHOST_WITHIN_MAS_THRESHOLD) &&
      isTRUE(wi$rate > GHOST_WITHIN_IDENTIFIED_THRESHOLD)
    label <- if (!common || !length(refm)) "fragmented"
    else if (isTRUE(refsim > GHOST_REFERENCE_SIMILARITY_THRESHOLD)) "mainstream"
    else if (isTRUE(refsim < GHOST_REFERENCE_SIMILARITY_THRESHOLD) && isTRUE(refmas$rate < GHOST_REFERENCE_MAS_THRESHOLD)) "ghost"
    else "fragmented"
    comp <- composition(ids[m], family)
    data.frame(cluster_id = cid, label = label, package_label = row$label, model_count = length(m),
               mainstream_count = comp$mainstream, ghost_count = comp$ghost, heterogeneous_count = comp$heterogeneous,
               family_composition = to_json(comp), internal_similarity = internal, reference_similarity = refsim,
               internal_coherent = isTRUE(internal > GHOST_INTERNAL_THRESHOLD),
               reference_distinct = isTRUE(refsim < GHOST_REFERENCE_SIMILARITY_THRESHOLD),
               reference_group_cluster_id = ref_cluster, reference_group_size = length(refm),
               within_mas_rate = r6(wm$rate), within_identified_rate = r6(wi$rate),
               to_reference_mas_rate = r6(toref$rate), from_reference_mas_rate = r6(fromref$rate),
               reference_group_mas_rate = r6(refmas$rate),
               high_mas = isTRUE(wm$rate > GHOST_WITHIN_MAS_THRESHOLD),
               high_identified = isTRUE(wi$rate > GHOST_WITHIN_IDENTIFIED_THRESHOLD),
               common_gate_passed = common, required_unavailable_dyads = 0L,
               qualifies_as_mainstream = label == "mainstream", qualifies_as_ghost = label == "ghost",
               stringsAsFactors = FALSE)
  }))
  rownames(out) <- NULL
  out
}

# One detection run plus the validation of Python _validate_ghost_clusters.
ghost_run <- function(mv, gen, pc, eps, min_samples, random_state) {
  cl <- suppressMessages(detect_ghost_clusters(mv, prior_model = G_REFERENCE, eps = eps, min_samples = min_samples,
                                               random_state = random_state))
  fam <- gen$family; ids <- pc$ids
  cls <- classify_clusters(cl, pc, fam)
  asg <- cl$cluster_assignments
  gh <- cls[cls$label == "ghost", , drop = FALSE]
  primary <- if (nrow(gh)) gh[order(-gh$internal_similarity, gh$cluster_id), ][1, ] else NULL
  pid <- if (is.null(primary)) NA_character_ else primary$cluster_id
  pred <- asg$model_id[!is.na(asg$cluster_id) & asg$cluster_id %in% pid]
  planted <- names(fam)[fam == "ghost"]
  rec <- intersect(pred, planted)
  recovery <- list(expected_ghost_models = length(planted), predicted_ghost_models = length(pred),
                   recovered_ghost_models = length(rec),
                   ghost_precision = r6(if (length(pred)) length(rec) / length(pred) else 0),
                   ghost_recall = r6(length(rec) / length(planted)), exact_recovery = setequal(pred, planted))
  noise <- asg$model_id[is.na(asg$cluster_id)]
  ref_cluster <- asg$cluster_id[match(G_REFERENCE, asg$model_id)]
  mainstream_ids <- if (is.na(ref_cluster)) character() else asg$model_id[!is.na(asg$cluster_id) & asg$cluster_id == ref_cluster]
  gi <- match(pred, ids); mi <- match(mainstream_ids, ids)
  mv_stats <- NULL; checks <- NULL; passed <- FALSE
  if (!is.null(primary)) {
    mv_stats <- list(within_ghost = agg(pc$mas, gi, gi), ghost_to_reference = agg(pc$mas, gi, mi),
                     reference_to_ghost = agg(pc$mas, mi, gi), ghost_to_mainstream = agg(pc$mas, gi, mi),
                     mainstream_to_ghost = agg(pc$mas, mi, gi), within_mainstream = agg(pc$mas, mi, mi),
                     within_ghost_identified = agg(pc$ident, gi, gi))
    prim_label <- cls$label[cls$cluster_id == ref_cluster]
    checks <- list(structural_ghost_found = TRUE,
                   mainstream_cluster_contains_reference = !is.na(ref_cluster) && length(prim_label) == 1L && prim_label == "mainstream",
                   ghost_cluster_at_least_two_models = length(pred) >= 2L,
                   within_ghost_mas_gt_0_60 = isTRUE(mv_stats$within_ghost$rate > GHOST_WITHIN_MAS_THRESHOLD),
                   within_ghost_identified_gt_0_60 = isTRUE(mv_stats$within_ghost_identified$rate > GHOST_WITHIN_IDENTIFIED_THRESHOLD),
                   ghost_to_reference_mas_lt_0_50 = isTRUE(mv_stats$ghost_to_reference$rate < GHOST_REFERENCE_MAS_THRESHOLD))
    passed <- all(unlist(checks))
  }
  audit <- list(family_counts = as.list(table(factor(fam, levels = names(G_FAMILY)))),
                selected_primary_cluster_id = if (is.na(pid)) NULL else pid,
                selected_primary_cluster_family_composition = composition(pred, fam),
                selected_primary_cluster_size = length(pred),
                selected_primary_cluster_false_positive_count = length(pred) - length(rec),
                dbscan_unassigned_noise_count = length(noise),
                dbscan_unassigned_noise_family_composition = composition(noise, fam))
  list(cl = cl, classified = cls, primary = primary, recovery = recovery, audit = audit,
       mas_validation = mv_stats, checks = checks, passed = passed,
       mainstream_contains_reference = isTRUE(checks$mainstream_cluster_contains_reference),
       mainstream_cluster_size = length(mainstream_ids), eps_used = cl$diagnostics$eps)
}

ghost_row <- function(run, config, eps_label, min_samples, role, eps_source) {
  d <- run$cl$diagnostics; p <- run$primary; mvs <- run$mas_validation
  gh <- run$classified[run$classified$label == "ghost", , drop = FALSE]
  r <- run$recovery; a <- run$audit
  data.frame(configuration = config, eps = eps_label, eps_used = run$eps_used, eps_source = eps_source,
             min_samples = min_samples, analysis_role = role, metric = "similarity_rate",
             clusters = d$cluster_count, noise_models = d$noise_count, ghost_found = nrow(gh) > 0L,
             ghost_models = sum(gh$model_count),
             top_internal_similarity = if (is.null(p)) NA else p$internal_similarity,
             top_reference_similarity = if (is.null(p)) NA else p$reference_similarity,
             top_internal_mas_compatibility = if (is.null(mvs)) NA else r6(mvs$within_ghost$rate),
             top_reference_mas_compatibility = if (is.null(mvs)) NA else r6(mvs$ghost_to_reference$rate),
             top_internal_identified_compatibility = if (is.null(mvs)) NA else r6(mvs$within_ghost_identified$rate),
             top_ghost_to_mainstream_mas_compatibility = if (is.null(mvs)) NA else r6(mvs$ghost_to_mainstream$rate),
             r[c("expected_ghost_models", "predicted_ghost_models", "recovered_ghost_models", "ghost_precision",
                 "ghost_recall", "exact_recovery")],
             selected_primary_cluster_id = if (is.null(p)) NA else p$cluster_id,
             selected_primary_cluster_size = a$selected_primary_cluster_size,
             selected_primary_cluster_family_composition = to_json(a$selected_primary_cluster_family_composition),
             selected_primary_cluster_false_positive_count = a$selected_primary_cluster_false_positive_count,
             dbscan_unassigned_noise_family_composition = to_json(a$dbscan_unassigned_noise_family_composition),
             gate_passed = run$passed, mainstream_cluster_contains_reference = run$mainstream_contains_reference,
             mainstream_cluster_size = run$mainstream_cluster_size, stringsAsFactors = FALSE)
}

ghost_reliability_row <- function(run, rep, seed, setting) {
  mvs <- run$mas_validation
  data.frame(replicate = rep, sample_seed = seed, setting = setting, eps = run$eps_used,
             min_samples = GHOST_PRIMARY_MIN_SAMPLES,
             ghost_found = any(run$classified$label == "ghost"),
             clusters = run$cl$diagnostics$cluster_count, noise_models = run$cl$diagnostics$noise_count,
             ghost_precision = run$recovery$ghost_precision, ghost_recall = run$recovery$ghost_recall,
             exact_recovery = run$recovery$exact_recovery,
             within_ghost_mas = if (is.null(mvs)) NA else r6(mvs$within_ghost$rate),
             ghost_to_reference_mas = if (is.null(mvs)) NA else r6(mvs$ghost_to_reference$rate),
             ghost_to_mainstream_mas = if (is.null(mvs)) NA else r6(mvs$ghost_to_mainstream$rate),
             within_mainstream_mas = if (is.null(mvs)) NA else r6(mvs$within_mainstream$rate),
             within_ghost_identified = if (is.null(mvs)) NA else r6(mvs$within_ghost_identified$rate),
             selected_primary_cluster_size = run$audit$selected_primary_cluster_size,
             selected_primary_cluster_family_composition = to_json(run$audit$selected_primary_cluster_family_composition),
             primary_cluster_false_positive_count = run$audit$selected_primary_cluster_false_positive_count,
             gate_passed = run$passed, mainstream_cluster_contains_reference = run$mainstream_contains_reference,
             mainstream_cluster_size = run$mainstream_cluster_size, stringsAsFactors = FALSE)
}

reliability_summary <- function(df, setting) {
  df <- df[df$setting == setting, ]
  n <- nrow(df); scale <- n / 100
  det <- df[df$ghost_found, ]
  mean_or_null <- function(x) if (length(stats::na.omit(x))) r6(mean(stats::na.omit(x))) else NULL
  list(setting = setting, replicates = n, eps = if (setting == "knee") "knee (per replicate)" else GHOST_PRIMARY_EPS,
       min_samples = GHOST_PRIMARY_MIN_SAMPLES,
       eps_used_median = stats::median(df$eps), eps_used_range = range(df$eps),
       structural_ghost_detections = sum(df$ghost_found), structural_detection_rate = r6(mean(df$ghost_found)),
       structural_detection_gate = list(required = RELIABILITY_GATE_REQUIRED * scale,
                                        passed = sum(df$ghost_found) >= RELIABILITY_GATE_REQUIRED * scale),
       joint_gate_passes = sum(df$gate_passed), joint_gate_pass_rate = r6(mean(df$gate_passed)),
       joint_gate = list(required = RELIABILITY_JOINT_GATE_REQUIRED * scale,
                         passed = sum(df$gate_passed) >= RELIABILITY_JOINT_GATE_REQUIRED * scale),
       mean_precision = r6(mean(df$ghost_precision)), mean_recall = r6(mean(df$ghost_recall)),
       exact_recovery_rate = r6(mean(df$exact_recovery)),
       mean_clusters = r6(mean(df$clusters)), mean_noise_models = r6(mean(df$noise_models)),
       conditional_mean_within_ghost_mas = mean_or_null(det$within_ghost_mas),
       conditional_mean_within_ghost_identified = mean_or_null(det$within_ghost_identified),
       conditional_mean_ghost_to_reference_mas = mean_or_null(det$ghost_to_reference_mas),
       conditional_mean_ghost_to_mainstream_mas = mean_or_null(det$ghost_to_mainstream_mas),
       fraction_detected_ghosts_identified_above_0_60 = if (nrow(det)) r6(mean(det$within_ghost_identified > GHOST_WITHIN_IDENTIFIED_THRESHOLD, na.rm = TRUE)) else NULL,
       fraction_detected_ghosts_mas_above_0_60 = if (nrow(det)) r6(mean(det$within_ghost_mas > GHOST_WITHIN_MAS_THRESHOLD, na.rm = TRUE)) else NULL)
}

plot_embedding <- function(run, eps_label, main = NULL) {
  cl <- run$cl; emb <- cl$embedding_2d
  lab <- setNames(run$classified$label, run$classified$cluster_id)
  cid <- cl$cluster_assignments$cluster_id[match(emb$model_id, cl$cluster_assignments$model_id)]
  clusters <- sort(unique(stats::na.omit(cid)))
  cols <- setNames(grDevices::hcl.colors(max(length(clusters), 3L), "Dark 3")[seq_along(clusters)], clusters)
  pch_of <- c(mainstream = 21, ghost = 23, fragmented = 24)
  plot(emb$x, emb$y, type = "n", xlab = "UMAP dimension 1", ylab = "UMAP dimension 2",
       main = main %||% sprintf("Structural clustering at eps = %.2f (%d clusters)", eps_label, length(clusters)))
  nz <- is.na(cid)
  points(emb$x[nz], emb$y[nz], pch = 4, col = PAL[["noise"]], lwd = 1.2)
  for (k in clusters) {
    i <- which(cid == k)
    points(emb$x[i], emb$y[i], pch = pch_of[[lab[[k]]]], bg = adjustcolor(cols[[k]], 0.85), col = "#2B2B2B", cex = 1.1, lwd = 0.5)
  }
  r <- match(G_REFERENCE, emb$model_id)
  points(emb$x[r], emb$y[r], pch = 8, cex = 1.8, lwd = 2)
  legend("topright", c("mainstream", "ghost", "fragmented", "noise", "reference theory"),
         pch = c(21, 23, 24, 4, 8), pt.bg = "#2B2B2B", col = "#2B2B2B", bty = "n", cex = 0.75)
}
`%||%` <- function(a, b) if (is.null(a)) b else a

run_sim3 <- function() {
  say("  generating seed-", SEED, " multiverse")
  gen <- ghost_generate(SEED)
  check("Sim 3 unique signatures", length(unique(gen$signatures)) == 200L)
  check("Sim 3 family counts", identical(as.integer(table(factor(gen$family, names(G_FAMILY)))), as.integer(G_FAMILY)))
  check("Sim 3 reference is mainstream", gen$family[[G_REFERENCE]] == "mainstream")
  check("Sim 3 fixed edge X1>Y causal in all models", all(gen$mat[, match(G_FIXED, G_EDGES$key)]))
  mv <- ghost_multiverse(gen)
  # prototype contract: MAS {X3} (mainstream) and {X2,X3} (ghost)
  proto_gen <- list(mat = rbind(G_PROTO$mainstream, G_PROTO$ghost), ids = c("M0001", "M0002"),
                    family = c(M0001 = "mainstream", M0002 = "ghost"))
  pp <- profile_models(ghost_multiverse(proto_gen))$models
  check("Sim 3 prototype MAS: mainstream {X3}, ghost {X2,X3}", identical(pp$mas_key, c("{X3}", "{X2,X3}")), paste(pp$mas_key, collapse = " / "))
  pc <- pair_compat(mv)
  cp <- compatibility(mv)
  n <- length(pc$ids)
  check("Sim 3 pair table reproduces compatibility() (MAS)",
        abs((sum(pc$mas) - sum(diag(pc$mas))) / (n * (n - 1)) - cp$rate[cp$metric == "mas"]) < 1e-9)
  check("Sim 3 pair table reproduces compatibility() (identified)",
        abs((sum(pc$ident) - sum(diag(pc$ident))) / (n * (n - 1)) - cp$rate[cp$metric == "identified"]) < 1e-9)

  # seed-42 configurations ---------------------------------------------------------
  configs <- c(
    lapply(names(GHOST_EPS_SWEEP), function(nm) list(config = nm, eps = GHOST_EPS_SWEEP[[nm]], ms = GHOST_PRIMARY_MIN_SAMPLES,
                                                      role = "primary_eps_sensitivity")),
    list(list(config = "knee", eps = NULL, ms = GHOST_PRIMARY_MIN_SAMPLES, role = "knee_default")),
    lapply(GHOST_EPS_EXTENDED, function(e) list(config = sprintf("extended_%.2f", e), eps = e, ms = GHOST_PRIMARY_MIN_SAMPLES,
                                                role = "extended_eps_sweep")),
    list(list(config = "min_samples_10", eps = GHOST_PRIMARY_EPS, ms = GHOST_SECONDARY_MIN_SAMPLES,
              role = "secondary_min_samples_sensitivity")))
  runs <- list(); rows <- list()
  for (cf in configs) {
    say("  seed 42: ", cf$config)
    run <- ghost_run(mv, gen, pc, cf$eps, cf$ms, SEED)
    runs[[cf$config]] <- run
    rows[[length(rows) + 1L]] <- ghost_row(run, cf$config, if (is.null(cf$eps)) NA_real_ else cf$eps, cf$ms, cf$role,
                                           if (is.null(cf$eps)) "knee" else "fixed")
  }
  summary_df <- do.call(rbind, rows)
  write_csv(summary_df, "simulation_3_ghost_summary.csv")
  ref_run <- runs[["reference"]]
  check("Sim 3 seed-42 acceptance gate at eps = 0.50", ref_run$passed)
  strict <- runs[["strict"]]
  strict_showcase <- list(eps = GHOST_EPS_SWEEP[["strict"]], recovered = strict$recovery$recovered_ghost_models,
                          recall = strict$recovery$ghost_recall,
                          under_recovers = strict$recovery$recovered_ghost_models < G_FAMILY[["ghost"]] && strict$recovery$ghost_recall < 1)
  # 0.2.0 under-recovered at eps 0.20 (11 of 12); with similarity profiles 0.3.0 recovers the family
  check("Sim 3 strict eps = 0.20 still finds most of the planted ghost family",
        isTRUE(strict_showcase$recovered >= 0.75 * G_FAMILY[["ghost"]]))

  # per-cluster qualification audit for every seed-42 configuration
  qual <- do.call(rbind, lapply(names(runs), function(nm) {
    r <- runs[[nm]]
    cbind(configuration = nm, eps = r$eps_used, min_samples = configs[[match(nm, vapply(configs, `[[`, "", "config"))]]$ms,
          r$classified)
  }))
  write_csv(qual, "simulation_3_ghost_cluster_qualification.csv")

  # reliability replicates: every eps of the sweep (0.50 is the Python primary setting)
  # and the knee default; replicates are independent, so they run in parallel
  rel_eps <- c(GHOST_EPS_SWEEP[["strict"]], 0.25, 0.30, GHOST_EPS_SWEEP[["figure"]], 0.40, GHOST_EPS_SWEEP[["reference"]])
  rel_settings <- c(sprintf("eps_%.2f", rel_eps), "knee")
  say("  reliability: ", REPLICATES, " replicates x ", length(rel_settings), " settings on ", CORES, " core(s)")
  one_rep <- function(rep) {
    s <- 1000L + rep
    g <- ghost_generate(s); m <- ghost_multiverse(g); p <- pair_compat(m)
    do.call(rbind, lapply(rel_settings, function(setting) {
      e <- if (setting == "knee") NULL else as.numeric(sub("eps_", "", setting))
      ghost_reliability_row(ghost_run(m, g, p, e, GHOST_PRIMARY_MIN_SAMPLES, s), rep, s, setting)
    }))
  }
  rel_list <- if (CORES > 1L) parallel::mclapply(seq_len(REPLICATES), one_rep, mc.cores = CORES, mc.preschedule = FALSE)
              else lapply(seq_len(REPLICATES), one_rep)
  bad <- vapply(rel_list, function(x) is.null(x) || inherits(x, "try-error"), NA)
  if (any(bad)) stop("reliability replicate failed: ", as.character(rel_list[[which(bad)[1]]]))
  rel_df <- do.call(rbind, rel_list)
  write_csv(rel_df, "simulation_3_ghost_reliability.csv")
  rs <- setNames(lapply(rel_settings, function(z) reliability_summary(rel_df, z)), rel_settings)
  check("Sim 3 reliability gates at the Python primary eps = 0.50 (structural >= 75/100, joint >= 70/100)",
        rs$eps_0.50$structural_detection_gate$passed && rs$eps_0.50$joint_gate$passed,
        sprintf("%d/%d detected, %d/%d joint", rs$eps_0.50$structural_ghost_detections, REPLICATES,
                rs$eps_0.50$joint_gate_passes, REPLICATES))
  check("Sim 3 reliability gates at the knee eps (structural >= 75/100, joint >= 70/100)",
        rs$knee$structural_detection_gate$passed && rs$knee$joint_gate$passed,
        sprintf("%d/%d detected, %d/%d joint", rs$knee$structural_ghost_detections, REPLICATES,
                rs$knee$joint_gate_passes, REPLICATES))
  best <- rel_settings[which.max(vapply(rs, function(z) z$structural_detection_rate, 0))]
  check(paste0("Sim 3 reliability gates at the best swept eps (", best, ")"),
        rs[[best]]$structural_detection_gate$passed && rs[[best]]$joint_gate$passed,
        sprintf("%d/%d detected, %d/%d joint", rs[[best]]$structural_ghost_detections, REPLICATES,
                rs[[best]]$joint_gate_passes, REPLICATES))

  seed42 <- function(r) list(primary_ghost = r$primary, recovery = r$recovery, audit = r$audit,
                             mas_validation = lapply(r$mas_validation, function(z) z[c("n", "rate")]),
                             acceptance_checks = r$checks, passed = r$passed, classified_clusters = r$classified)
  write_json(list(
    design = list(seed = SEED, node_order = G_ORDER, timing = as.list(G_TIMING), exposure = G_EXPOSURE, outcome = G_OUTCOME,
                  timing_admissible_edges = nrow(G_EDGES), total_models = sum(G_FAMILY), family_sizes = as.list(G_FAMILY),
                  reference_model_id = G_REFERENCE, within_family_flip_probability = FLIP_PROBABILITY,
                  heterogeneous_causal_probability = HETEROGENEOUS_CAUSAL_PROBABILITY,
                  fixed_causal_edges = sub(">", "->", G_FIXED), protected_edges = G_PROTECTED,
                  prototype_edges = lapply(G_PROTO, function(v) paste0(G_EDGES$source[v], "->", G_EDGES$target[v])),
                  duplicate_policy = "reject and redraw from same family RNG stream",
                  primary_eps = GHOST_PRIMARY_EPS, primary_min_samples = GHOST_PRIMARY_MIN_SAMPLES,
                  eps_sweep_python = as.list(GHOST_EPS_SWEEP), eps_sweep_extended = GHOST_EPS_EXTENDED,
                  knee_eps_seed42 = runs$knee$eps_used,
                  thresholds = list(internal = GHOST_INTERNAL_THRESHOLD, within_mas = GHOST_WITHIN_MAS_THRESHOLD,
                                    within_identified = GHOST_WITHIN_IDENTIFIED_THRESHOLD,
                                    reference_similarity = GHOST_REFERENCE_SIMILARITY_THRESHOLD,
                                    reference_mas = GHOST_REFERENCE_MAS_THRESHOLD)),
    compatibility_seed42 = as.data.frame(cp)[, c("metric", "rate")],
    seed42_reference = seed42(ref_run), seed42_figure = seed42(runs$figure), seed42_knee = seed42(runs$knee),
    strict_showcase = strict_showcase, secondary_min_samples_10 = seed42(runs$min_samples_10),
    reliability_summary = rs), "simulation_3_ghost_results.json")

  # figure 3 -------------------------------------------------------------------------
  sw <- summary_df[summary_df$min_samples == GHOST_PRIMARY_MIN_SAMPLES & summary_df$configuration != "knee", ]
  sw <- sw[order(sw$eps), ]
  knee_eps <- runs$knee$eps_used
  save_fig("figure_3_ghost_discovery", 11.5, 4.8, function() {
    op <- par(mfrow = c(1, 2), mar = c(4.5, 4.5, 3, 1)); on.exit(par(op))
    yl <- c(0, max(sw$clusters, sw$noise_models, sw$selected_primary_cluster_size) * 1.1)
    plot(sw$eps, sw$clusters, type = "b", pch = 19, lwd = 2, col = PAL[["similarity"]], ylim = yl,
         xlab = "Neighbourhood radius (epsilon)", ylab = "Number of models", main = "Sensitivity to the neighbourhood radius")
    lines(sw$eps, sw$noise_models, type = "b", pch = 15, lwd = 2, col = PAL[["baseline"]])
    lines(sw$eps, sw$selected_primary_cluster_size, type = "b", pch = 18, lwd = 2, col = PAL[["mas"]])
    text(sw$eps, sw$selected_primary_cluster_size, sw$selected_primary_cluster_size, pos = 3, cex = 0.6)
    abline(v = knee_eps, lty = 2, col = "#555555")
    mtext(sprintf("knee = %.2f", knee_eps), side = 3, at = knee_eps, line = -1.2, cex = 0.7, adj = 0)
    legend("topright", c("Clusters", "Unassigned models", "Models in ghost cluster"),
           col = PAL[c("similarity", "baseline", "mas")], pch = c(19, 15, 18), lwd = 2, bty = "n", cex = 0.8)
    plot_embedding(runs$figure, GHOST_EPS_SWEEP[["figure"]])
  })
  save_fig("figure_3b_ghost_embedding_knee", 5.8, 4.8, function() {
    par(mar = c(4.5, 4.5, 3, 1))
    plot_embedding(runs$knee, knee_eps, main = sprintf("Structural clustering at knee eps = %.2f (%d clusters)", knee_eps, runs$knee$cl$diagnostics$cluster_count))
  })
  save_fig("figure_3c_ghost_reliability_by_eps", 6.5, 4.6, function() {
    par(mar = c(4.5, 4.5, 3, 1))
    num <- rel_settings[rel_settings != "knee"]
    ex <- as.numeric(sub("eps_", "", num))
    sm <- function(f) vapply(rs[num], f, 0)
    plot(ex, sm(function(z) z$structural_detection_rate), type = "b", pch = 19, lwd = 2, col = PAL[["similarity"]],
         ylim = c(0, 1), xlab = "Neighbourhood radius (epsilon)", ylab = "Share of replicates / mean",
         main = sprintf("Reliability over %d replicates", REPLICATES))
    lines(ex, sm(function(z) z$mean_precision), type = "b", pch = 15, lwd = 2, col = PAL[["mas"]])
    lines(ex, sm(function(z) z$mean_recall), type = "b", pch = 17, lwd = 2, col = PAL[["identified"]])
    abline(h = RELIABILITY_GATE_REQUIRED / 100, lty = 3, col = "#555555")
    ke <- rs$knee$eps_used_median
    abline(v = ke, lty = 2, col = "#555555")
    mtext(sprintf("median knee = %.2f", ke), side = 3, at = ke, line = -1.2, cex = 0.7, adj = 0)
    legend("bottomleft", c("Ghost detected", "Mean precision", "Mean recall"), col = PAL[c("similarity", "mas", "identified")],
           pch = c(19, 15, 17), lwd = 2, bty = "n", cex = 0.8)
  })
  list(summary = summary_df, reliability = rel_df, reliability_summary = rs, runs = runs, qualification = qual,
       compat = cp, strict_showcase = strict_showcase)
}

# ---- main ----------------------------------------------------------------------------
timings <- list()
timed <- function(name, expr) {
  say(name, " ...")
  t0 <- Sys.time()
  out <- force(expr)
  timings[[name]] <<- as.numeric(difftime(Sys.time(), t0, units = "secs"))
  say(name, " done in ", round(timings[[name]], 1), " s")
  out
}
started <- Sys.time()
R <- list()
if (1 %in% ONLY) R$sim1 <- timed("simulation 1 (consensus)", run_sim1(FALSE))
if (2 %in% ONLY) R$sim2 <- timed("simulation 2 (crux)", run_sim2(FALSE))
if (3 %in% ONLY) R$sim3 <- timed("simulation 3 (ghost clusters)", run_sim3())
if (LEGACY) {
  if (1 %in% ONLY) R$sim1_legacy <- timed("simulation 1 legacy", run_sim1(TRUE))
  if (2 %in% ONLY) R$sim2_legacy <- timed("simulation 2 legacy", run_sim2(TRUE))
}

# headline numbers for the metadata ---------------------------------------------------
headline <- list()
if (!is.null(R$sim1)) headline$sim1 <- list(
  `1A_full` = R$sim1$A$summary[4, c("mean_similarity_rate", "mas_compatibility_rate", "identified_compatibility_rate")],
  `1B_full` = R$sim1$B$summary[4, c("mean_similarity_rate", "mas_compatibility_rate", "identified_compatibility_rate")])
if (!is.null(R$sim2)) headline$sim2 <- R$sim2$singles[R$sim2$singles$rank == 1L & !duplicated(R$sim2$singles$metric),
                                                      c("metric", "claim", "delta_u", "baseline", "post_resolution")]
if (!is.null(R$sim3)) headline$sim3 <- list(
  reliability = R$sim3$reliability_summary,
  knee_eps_seed42 = R$sim3$runs$knee$eps_used)

git <- function(a) tryCatch(suppressWarnings(system2("git", a, stdout = TRUE, stderr = FALSE)), error = function(e) NA_character_)
si <- utils::sessionInfo()
metadata <- list(
  workflow = "theoRy 0.3.0 R port of the AStA simulations", package = "theoRy",
  package_version = as.character(utils::packageVersion("theoRy")),
  git_commit = git(c("rev-parse", "HEAD"))[1], git_branch = git(c("rev-parse", "--abbrev-ref", "HEAD"))[1],
  git_dirty = length(git(c("status", "--porcelain"))) > 0L,
  seed = SEED, quick = QUICK, legacy = LEGACY, replicates = REPLICATES, simulations = ONLY,
  started = format(started, "%Y-%m-%d %H:%M:%S %Z"), finished = format(Sys.time(), "%Y-%m-%d %H:%M:%S %Z"),
  wall_time_seconds = c(timings, total = as.numeric(difftime(Sys.time(), started, units = "secs"))),
  r_version = R.version.string, platform = R.version$platform,
  packages = vapply(c("data.table", "uwot", "dbscan", "jsonlite", "dagitty"), function(p)
    if (requireNamespace(p, quietly = TRUE)) as.character(utils::packageVersion(p)) else NA_character_, ""),
  session_info = utils::capture.output(print(si)),
  checks = CHECKS, headline = headline)
write_json(metadata, "simulation_metadata.json")
failed <- Filter(function(z) !z$passed, CHECKS)
say("finished; ", length(CHECKS), " checks, ", length(failed), " failed; results in ", RES_DIR)
