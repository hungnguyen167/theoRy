# Exported API layer: constructors, accessors, summaries, S3 methods, datasets.

reg3 <- build_component_registry(c("X", "M", "Y"), timing = c(1, 2, 3),
                                 exposure = "X", outcome = "Y")
mv3 <- build_multiverse(reg3, edge_statuses = .three_statuses)
reg4 <- build_component_registry(c("X", "M", "Y", "Z"), timing = c(1, 2, 3, 1),
                                 exposure = "X", outcome = "Y")

test_that("datasets load with the expected sizes", {
  expect_s3_class(asta_table1, "theory_multiverse")
  expect_identical(c(length(asta_table1), length(sim1a), length(sim1b), length(sim2), length(sim3)),
                   c(18L, 192L, 192L, 81L, 200L))
  expect_named(attr(sim1a, "subsets"), c("focused", "moderate", "broad"))
  expect_true(all(attr(sim1b, "subsets")$focused %in% sim1b$model_ids))
  expect_identical(attr(sim3, "prior_model"), "M0001")
  expect_true(all(c("exposure", "outcome") %in% names(attributes(attr(sim2, "registry")))))
})

test_that("multiverse_models and as_multiverse round-trip", {
  rec <- multiverse_models(mv3)
  expect_s3_class(rec, "data.table")
  expect_named(rec, c("model_id", "comp_id", "type", "source", "target", "direction", "status", "timing"))
  expect_identical(length(unique(rec$model_id)), length(mv3))
  expect_false(anyNA(rec$timing[rec$type == "node"]))
  back <- as_multiverse(reg3, rec)
  expect_identical(back$present, mv3$present)
  expect_identical(back$status, mv3$status)
  expect_identical(back$timing, mv3$timing)
  # edited collection: only partial models
  part <- unique(rec$model_id[rec$status == "unknown"])
  sub <- as_multiverse(reg3, rec[rec$model_id %in% part, ])
  expect_identical(length(sub), length(part))
  # timing may be missing altogether when it is given in a different form
  r2 <- as.data.frame(rec)[, c("model_id", "comp_id", "status")]
  expect_error(as_multiverse(reg3, r2), "timing")
})

test_that("as_multiverse and multiverse_models validate their input", {
  rec <- multiverse_models(mv3)
  expect_error(as_multiverse(1, rec), "registry")
  expect_error(as_multiverse(reg3, "a"), "records")
  expect_error(as_multiverse(reg3, rec[, c("model_id", "comp_id")]), "status")
  bad <- rec; bad$comp_id[1] <- "C9999"
  expect_error(as_multiverse(reg3, bad), "unknown comp_id")
  bad <- rec[!(rec$model_id == "M0001" & rec$comp_id == "C0004"), ]
  expect_error(as_multiverse(reg3, bad), "missing status")
  noattr <- as.data.frame(reg3); attr(noattr, "exposure") <- NULL; attr(noattr, "outcome") <- NULL
  expect_error(as_multiverse(noattr, rec), "exposure and outcome")
  expect_no_error(as_multiverse(noattr, rec, exposure = "X", outcome = "Y"))
  expect_error(multiverse_models(mv3, max_models = 5), "max_models")
  expect_error(multiverse_models(1), "theory_multiverse")
  ms <- build_multiverse(reg3, edge_statuses = .three_statuses, mode = "sampled", n_sample = 5, seed = 1)
  expect_error(multiverse_models(ms), "exact")
})

test_that("exclude_models drops models by id or position", {
  a <- exclude_models(mv3, c("M0001", "M0003"))
  expect_identical(length(a), length(mv3) - 2L)
  expect_false(any(c("M0001", "M0003") %in% a$model_ids))
  expect_identical(a$model_ids[1], "M0002")
  b <- exclude_models(mv3, 1:5)
  expect_identical(length(b), length(mv3) - 5L)
  expect_identical(b$model_ids, mv3$model_ids[-(1:5)])
  expect_error(exclude_models(mv3, "nope"), "unknown model id")
  expect_error(exclude_models(mv3, 1000), "positions")
  expect_error(exclude_models(mv3, TRUE), "models must be")
  expect_error(exclude_models(mv3, seq_len(length(mv3))), "at least one")
  expect_error(exclude_models(reg3, 1), "theory_multiverse")
  # counts follow the exclusion
  expect_identical(compatibility(a)$population_n[1], as.numeric(length(a)))
  # unmaterialised multiverse: by position
  mp <- build_multiverse(reg3, edge_statuses = .three_statuses, representation = "product")
  expect_identical(length(exclude_models(mp, 1:4)), length(mv3) - 4L)
  expect_error(exclude_models(mp, "M0001"), "model matrices")
})

test_that("profile_models adds the most common MAS", {
  p <- profile_models(asta_table1)
  expect_s3_class(p, "theory_profiles")
  mc <- p$most_common_mas
  expect_named(mc, c("mas", "n_models", "share"))
  # brute force from the per-model keys
  sets <- lapply(p$models$mas_key, .split_mas_key)
  cnt <- table(unlist(lapply(sets, unique)))
  top <- sort(names(cnt)[cnt == max(cnt)], method = "radix")
  expect_identical(mc$mas, top)
  expect_identical(mc$n_models, rep(as.numeric(max(cnt)), length(top)))
  expect_equal(mc$share, rep(max(cnt) / length(asta_table1), length(top)))
  # a model counts a set once, models with no valid set count for nothing
  p3 <- profile_models(sim3)
  sets3 <- lapply(p3$models$mas_key, .split_mas_key)
  cnt3 <- table(unlist(lapply(sets3, unique)))
  expect_identical(p3$most_common_mas$n_models[1], as.numeric(max(cnt3)))
  # same answer from the symbolic mode (counts from blocks)
  ex <- profile_models(build_multiverse(reg4, edge_statuses = .three_statuses))
  sy <- profile_models(build_multiverse(reg4, edge_statuses = .three_statuses, mode = "symbolic"))
  expect_equal(as.data.frame(sy$most_common_mas), as.data.frame(ex$most_common_mas))
  expect_error(profile_models(build_multiverse(reg3, edge_statuses = .three_statuses, mode = "sampled", n_sample = 5, seed = 1)),
               "sampled")
  expect_error(profile_models("a"), "theory_multiverse")
  expect_error(profile_models(mv3, materialize_limit = "a"), "materialize_limit")
})

test_that("compatibility and find_crux wrap the engine", {
  cp <- compatibility(sim2)
  expect_s3_class(cp, "theory_compatibility")
  expect_s3_class(cp, "data.table")
  expect_equal(as.data.frame(cp)[, 1:5],
               as.data.frame(.compatibility(sim2))[, 1:5])
  expect_equal(compatibility(sim2, metrics = "mas")$metric, "mas")
  expect_error(compatibility(sim2, metrics = "bogus"))
  expect_error(compatibility(sim2, level = 2), "level")
  expect_error(compatibility(sim2, profiles = 1), "profiles")
  cx <- find_crux(sim2)
  expect_s3_class(cx, "theory_crux")
  expect_identical(names(cx)[1], "rank")
  expect_equal(as.data.frame(cx)[, -1], as.data.frame(.find_crux(sim2))[, names(cx)[-1]])
  expect_error(find_crux(sim2, mode = "x"))
  expect_error(find_crux(sim2, set_size = 0), "set_size")
  cj <- find_crux(sim2, set_size = 2)
  expect_true("delta_u_joint" %in% names(cj))
  # a profiles object is reused
  pr <- profile_models(sim2)
  expect_equal(as.data.frame(compatibility(sim2, profiles = pr))[, 1:5], as.data.frame(cp)[, 1:5])
  expect_equal(as.data.frame(find_crux(sim2, metric = "mas", profiles = pr))$delta_u,
               as.data.frame(find_crux(sim2, metric = "mas"))$delta_u)
})

test_that("the reference backend is reachable through the option only", {
  skip_if_not_installed("dagitty")
  expect_false("backend" %in% names(formals(profile_models)))
  expect_false("backend" %in% names(formals(compatibility)))
  expect_false("backend" %in% names(formals(find_crux)))
  old <- options(theoRy.backend = "r")
  on.exit(options(old))
  r <- compatibility(sim2)
  options(theoRy.backend = "native")
  expect_equal(as.data.frame(r)[, 1:5], as.data.frame(compatibility(sim2))[, 1:5])
  options(theoRy.backend = "zzz")
  expect_error(compatibility(sim2), "theoRy.backend")
})

test_that("component_disagreement counts statuses exactly", {
  d <- component_disagreement(mv3)
  expect_s3_class(d, "data.table")
  expect_identical(nrow(d), nrow(mv3$edges))
  N <- length(mv3)
  tot <- rowSums(cbind(d$n_causal, d$n_unknown, d$n_non_causal), na.rm = TRUE) + d$n_not_applicable
  expect_equal(tot, rep(N, nrow(d)))
  for (k in seq_len(nrow(d))) {
    s <- mv3$status[, k]
    expect_equal(d$n_unknown[k], sum(s == 0L))
    expect_equal(d$n_causal[k], sum(s == 1L))
    expect_equal(d$n_non_causal[k], sum(s == 2L))
  }
  expect_true(all(d$disagreement >= 0 & d$disagreement <= 1))
  expect_equal(d$disagreement[d$fixed], 0)
  expect_equal(d$minority_share[d$fixed], 0)
  # an even three-way split has index 1
  expect_equal(d$disagreement[d$source == "X" & d$target == "M"], 1)
  # block route equals the matrix route; symbolic equals both
  dp <- component_disagreement(build_multiverse(reg4, edge_statuses = .three_statuses, representation = "product"))
  de <- component_disagreement(build_multiverse(reg4, edge_statuses = .three_statuses, representation = "explicit"))
  ds <- component_disagreement(build_multiverse(reg4, edge_statuses = .three_statuses, mode = "symbolic"))
  expect_equal(as.data.frame(dp), as.data.frame(de))
  expect_equal(as.data.frame(ds), as.data.frame(de))
  # sampled: counts among the draws
  ms <- build_multiverse(reg4, edge_statuses = .three_statuses, mode = "sampled", n_sample = 30, seed = 3)
  dm <- component_disagreement(ms)
  expect_identical(unique(dm$method), "sample")
  expect_equal(unique(dm$n_models), 30)
  expect_error(component_disagreement(1), "theory_multiverse")
  # exclusions without matrices cannot be counted from blocks
  mp <- exclude_models(build_multiverse(reg4, edge_statuses = .three_statuses, representation = "product"), 1:3)
  expect_error(component_disagreement(mp), "model matrices")
})

test_that("component_disagreement handles bidirected edges and absent nodes", {
  reg <- build_component_registry(c("X", "M", "Y", "Z"), timing = c(1, 2, 3, 1), exposure = "X",
                                  outcome = "Y", optional_nodes = "Z",
                                  constraints = data.frame(source = c("X", "M"), target = c("M", "Z"),
                                                           direction = "<->", rule = "allow"))
  mv <- build_multiverse(reg, edge_statuses = c("causal", "non-causal"))
  d <- component_disagreement(mv)
  bi <- d$direction == "<->"
  expect_true(any(bi))
  expect_true(all(is.na(d$n_causal[bi])) && !anyNA(d$n_present[bi]))
  expect_true(any(d$n_not_applicable > 0))
  mp <- component_disagreement(build_multiverse(reg, edge_statuses = c("causal", "non-causal"),
                                                representation = "product"))
  expect_equal(as.data.frame(mp), as.data.frame(d))
})

test_that("structural_similarity agrees with the similarity matrix", {
  S <- similarity_matrix(sim2)
  N <- nrow(S)
  ov <- structural_similarity(sim2)
  expect_equal(ov$mean_similarity, (sum(S) - N) / (N * (N - 1)))
  expect_identical(ov$group, "all")
  g <- rep(c("a", "b", "c"), length.out = N)
  sg <- structural_similarity(sim2, groups = g)
  expect_identical(sg$group, c("a", "b", "c"))
  for (l in sg$group) {
    i <- which(g == l); m <- length(i)
    expect_equal(sg$mean_similarity[sg$group == l], (sum(S[i, i]) - m) / (m * (m - 1)))
    expect_equal(sg$n_models[sg$group == l], m)
  }
  sr <- structural_similarity(sim2, reference = "M0003")
  expect_identical(attr(sr, "reference"), "M0003")
  expect_identical(nrow(sr), N - 1L)
  expect_equal(sr$similarity, unname(S["M0003", -3]))
  expect_equal(structural_similarity(sim2, reference = 3)$similarity, sr$similarity)
  srg <- structural_similarity(sim2, reference = 3, groups = g)
  expect_equal(srg$mean_similarity[srg$group == "a"], mean(S[3, setdiff(which(g == "a"), 3)]))
  # a group of one model has no within-group mean
  expect_true(is.na(structural_similarity(sim2, groups = c("solo", rep("rest", N - 1)))$mean_similarity[2]))
  expect_error(structural_similarity(sim2, groups = g[-1]), "one entry per model")
  expect_error(structural_similarity(sim2, reference = "zzz"), "unknown reference")
  expect_error(structural_similarity(sim2, reference = c("a", "b")), "single")
  # sampled: draws; symbolic: overall only
  ms <- build_multiverse(reg4, edge_statuses = .three_statuses, mode = "sampled", n_sample = 20, seed = 2)
  expect_gt(structural_similarity(ms)$se, 0)
  expect_identical(nrow(structural_similarity(ms, reference = "S0001")), 19L)
  sy <- build_multiverse(reg4, edge_statuses = .three_statuses, mode = "symbolic")
  expect_equal(structural_similarity(sy)$mean_similarity,
               structural_similarity(build_multiverse(reg4, edge_statuses = .three_statuses))$mean_similarity)
  expect_error(structural_similarity(sy, reference = 1), "symbolic")
})

test_that("dyad_table, compare_models and the class counts agree", {
  skip_on_cran()   # adjustment sets by dagitty
  mv <- exclude_models(asta_table1, 1:14)   # 4 models
  dt <- dyad_table(mv)
  expect_identical(nrow(dt), 12L)
  cp <- compatibility(mv)
  expect_equal(sum(dt$similarity), cp$similarity_sum[cp$metric == "similarity"])
  expect_equal(sum(dt$mas_compatible), cp$compatible_dyads[cp$metric == "mas"])
  expect_equal(sum(dt$identified_compatible), cp$compatible_dyads[cp$metric == "identified"])
  cm <- compare_models(asta_table1, "M0001", "M0007")
  full <- dyad_table(exclude_models(asta_table1, setdiff(seq_len(18), c(1, 7))))
  row <- full[ego == "M0001" & alter == "M0007"]
  expect_equal(cm$similarity, row$similarity)
  expect_identical(cm$shared, row$shared)
  expect_identical(cm$union, row$union)
  expect_identical(cm$mas_compatible, row$mas_compatible)
  expect_identical(cm$identified_compatible, row$identified_compatible)
  expect_equal(compare_models(asta_table1, 7, 1)$similarity, cm$similarity)
  expect_true(all(c("mas_a", "mas_b", "identified_a", "identified_b", "adjustment_nodes_a") %in% names(cm)))
  expect_error(compare_models(asta_table1, 1, 1), "different")
  expect_error(compare_models(asta_table1, "M0001", "nope"), "unknown model")
  expect_error(compare_models(asta_table1, 1, 100), "unknown model")
  expect_error(compare_models(build_multiverse(reg3, edge_statuses = .three_statuses, mode = "sampled", n_sample = 5, seed = 1), 1, 2), "exact")
  expect_error(dyad_table(sim3, max_models = 100), "max_models")
  expect_error(dyad_table(asta_table1, max_models = 1), "max_models")
  expect_error(dyad_table(build_multiverse(reg3, edge_statuses = .three_statuses, mode = "symbolic")), "exact")
})

test_that("S3 methods print and format", {
  expect_identical(length(mv3), 9L)
  expect_match(format(mv3), "9 models")
  expect_output(print(mv3), "<theory_multiverse> 9 models")
  expect_output(print(summary(mv3)), "Models per edge status")
  capture.output(v <- withVisible(print(mv3)))
  expect_false(v$visible)
  sy <- build_multiverse(reg4, edge_statuses = .three_statuses, mode = "symbolic")
  expect_match(format(sy), "symbolic")
  expect_identical(length(sy), 81L)
  expect_output(print(profile_models(mv3)), "theory_profiles")
  expect_output(print(profile_models(mv3)), "most common MAS")
  expect_output(print(compatibility(mv3)), "similarity")
  ms <- build_multiverse(reg4, edge_statuses = .three_statuses, mode = "sampled", n_sample = 20, seed = 1)
  expect_output(print(compatibility(ms)), "ci")
  expect_output(print(find_crux(mv3)), "theory_crux")
  expect_output(print(find_crux(mv3, set_size = 2)), "assignment")
  expect_output(print(find_crux(ms)), "ci")
  expect_output(print(find_crux(mv3, metric = "mas", mode = "global")), "global")
  # marginal mode needs unknown edges
  mf <- build_multiverse(reg4, edge_statuses = c("causal", "non-causal"))
  expect_error(find_crux(mf, mode = "marginal"), "unknown")
})

test_that("dyad_table without dagitty and compare_models run on the native routine", {
  mv <- exclude_models(asta_table1, 1:14)
  b <- .bf_profiles(mv, seq_len(length(mv)))
  expect_length(b, 4L)
  # the native profile of each model equals the class-route profile
  pr <- profile_models(mv)$models
  expect_identical(vapply(b, `[[`, NA, "ident"), pr$identified)
  expect_identical(vapply(b, `[[`, "", "z"), pr$z_key)
  expect_true(all(vapply(seq_along(b), function(i) {
    setequal(b[[i]]$mas, .split_mas_key(pr$mas_key[i]))
  }, NA)))
  cm <- compare_models(mv, 1, 2)
  expect_identical(cm$mas_a, pr$mas_key[1])
  expect_identical(cm$identified_b, pr$identified[2])
  expect_equal(cm$similarity, cm$shared / cm$union)
})

test_that("the prior model is always clustered, also when the multiverse is subsampled", {
  skip_if_not_installed("uwot")
  skip_if_not_installed("dbscan")
  mvp <- build_multiverse(reg4, edge_statuses = .three_statuses)                              # materialised, 81 models
  mvu <- build_multiverse(reg4, edge_statuses = .three_statuses, materialize_limit = 0)       # block description only
  for (mv in list(mvp, mvu)) {
    for (pm in c("M0001", "M0050", "M0081")) {
      d <- .gc_data(mv, 20, 1L, pm)
      expect_true(pm %in% d$ids)
      expect_lte(length(d$ids), 21L)
      expect_true(all(grepl("^M[0-9]{4}$", d$ids)))
      # the row of each id is that model's status row
      pos <- match(d$ids, mvp$model_ids)
      expect_equal(unname(d$status), unname(matrix(as.integer(mvp$status[pos, ]), length(pos))))
    }
    r <- suppressMessages(detect_ghost_clusters(mv, prior_model = "M0050", max_models = 20,
                                                eps = 0.5, min_samples = 3))
    expect_identical(r$prior_model_id, "M0050")
    expect_true("M0050" %in% r$embedding_2d$model_id)
  }
  # a sampled multiverse keeps its S ids and the prior
  ms <- build_multiverse(reg4, edge_statuses = .three_statuses, mode = "sampled", n_sample = 40, seed = 1)
  d <- .gc_data(ms, 10, 1L, "S0033")
  expect_true("S0033" %in% d$ids)
  expect_length(d$ids, 10L)
  # analyze_theory validates the prior before the heavy work
  expect_error(analyze_theory(reg4, prior_model = "M9999"), "not among")
  res <- suppressMessages(analyze_theory(mvu, prior_model = "M0050", min_samples = 3))
  expect_false(is.null(res$clusters))
  expect_identical(res$clusters$prior_model_id, "M0050")
})

test_that("detect_ghost_clusters refuses a symbolic multiverse early", {
  sy <- build_multiverse(reg4, edge_statuses = .three_statuses, mode = "symbolic")
  expect_error(detect_ghost_clusters(sy), "exact or sampled")
})

test_that("print methods survive column subsetting", {
  expect_output(print(find_crux(mv3)[, .(source, delta_u)]), "delta_u")
  expect_output(print(compatibility(mv3)[, 1:3]), "metric")
  expect_output(print(find_crux(mv3, set_size = 2)[, .(rank)]), "rank")
  expect_error(capture.output(print(compatibility(mv3)[, .(rate)])), NA)
})

test_that("component_disagreement normalises by the statuses the multiverse allows", {
  m2 <- build_multiverse(reg3, edge_statuses = c("causal", "non-causal"))
  d2 <- component_disagreement(m2)
  d3 <- component_disagreement(mv3)
  # an even two-way split is maximal disagreement with two statuses
  expect_equal(max(d2$disagreement[!d2$fixed & d2$direction == "->"]), 1)
  expect_true(all(d2$disagreement <= 1 & d2$disagreement >= 0, na.rm = TRUE))
  expect_true(all(d3$disagreement <= 1 & d3$disagreement >= 0, na.rm = TRUE))
  # an edge against time has one possible status: no disagreement
  against <- d3[source == "Y" & target == "X"]
  if (nrow(against)) expect_true(all(against$disagreement == 0))
  expect_equal(.edge_status_k(m2)[mv3$edges$direction == "->" & !mv3$edges$fixed][1], 2)
})

test_that("structural_similarity and compare_models validate positions", {
  expect_error(structural_similarity(mv3, reference = 1.7), "integer")
  expect_error(compare_models(mv3, 1.7, 2), "integer")
  g <- rep(c("a", "b"), length.out = length(mv3))
  r <- structural_similarity(mv3, reference = 1, groups = g)
  expect_identical(sum(r$n_models), length(mv3) - 1L)
})

test_that("dyad heatmaps work from class assignments alone", {
  skip_if_not_installed("ggplot2")
  pr <- profile_models(mv3, materialize_limit = 2)
  expect_null(pr$models)
  expect_s3_class(plot_dyad_heatmap(mv3, metric = "mas", profiles = pr), "ggplot")
  expect_s3_class(plot_dyad_heatmap(mv3, metric = "identified", profiles = pr), "ggplot")
})

test_that("clustered heatmap says when the clusters come from another multiverse", {
  skip_if_not_installed("ggplot2")
  cl <- list(cluster_assignments = data.frame(model_id = sprintf("S%04d", 1:6), cluster_id = rep(1:2, 3)))
  class(cl) <- "theory_clusters"
  expect_error(plot_clustered_dyad_heatmap(mv3, cl), "same exact multiverse")
})
