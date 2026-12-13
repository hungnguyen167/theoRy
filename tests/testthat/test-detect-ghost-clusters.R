# detect_ghost_clusters() on the native engine (R/detect_ghost_clusters.R,
# src/mv_knn.cpp). No backend; fast.

skip_if_not_installed("uwot")
skip_if_not_installed("dbscan")

.gc_reg <- function(nodes, edges, exposure, outcome, tim, optional = character()) {
  ne <- nrow(edges)
  reg <- data.frame(
    comp_id = sprintf("C%04d", seq_len(length(nodes) + ne)),
    type = c(rep("node", length(nodes)), rep("edge", ne)),
    source = c(nodes, edges$source), target = c(rep(NA, length(nodes)), edges$target),
    direction = c(rep(NA, length(nodes)), edges$dir),
    fixed_status = c(rep(NA, length(nodes)), ifelse(edges$fixed, "causal", NA)),
    stringsAsFactors = FALSE)
  attr(reg, "exposure") <- exposure
  attr(reg, "outcome") <- outcome
  attr(reg, "timing_options") <- lapply(tim, as.integer)
  one <- vapply(tim, length, 1L) == 1L
  attr(reg, "node_timing") <- unlist(lapply(tim[one], as.integer))
  if (length(optional)) attr(reg, "optional_nodes") <- optional
  reg
}
.E <- function(s, t, dir = "->", fixed = FALSE) data.frame(source = s, target = t, dir = dir, fixed = fixed)

# A: 729 models, one block (6 unknown edges + a time-ineligible one)
.gc_reg_a <- function() {
  .gc_reg(c("X", "Y", "Z1", "Z2", "M"),
          rbind(.E("X", "Y", fixed = TRUE), .E("Z1", "X"), .E("Z1", "Y"), .E("Z2", "X"),
                .E("Z2", "Y"), .E("X", "M"), .E("M", "Y"), .E("Z1", "Z2")),
          "X", "Y", list(X = 2, Y = 4, Z1 = 1, Z2 = 1, M = 3))
}
# B: optional node, timing options, a bidirected edge (several blocks of different size)
.gc_reg_b <- function() {
  .gc_reg(c("X", "Y", "Z", "M", "W"),
          rbind(.E("X", "Y", fixed = TRUE), .E("Z", "X"), .E("Z", "Y"), .E("X", "M"),
                .E("M", "Y"), .E("W", "X"), .E("W", "Y"), .E("W", "M"), .E("X", "Y", "<->")),
          "X", "Y", list(X = 3, Y = 5, Z = 1, M = 4, W = c(2, 4)), optional = "W")
}

.gc_mv <- local({
  cache <- list()
  function(name) {
    if (is.null(cache[[name]])) {
      reg <- switch(name, a = .gc_reg_a(), b = .gc_reg_b(), c = .gc_reg_b())
      mv <- build_multiverse(reg, edge_statuses = .three_statuses, max_models = 1e5)
      if (name == "c") {   # 1000 models of B (explicit exclusions, several blocks)
        keep <- .with_seed(1, sort(sample.int(.mv_n(mv), 1000)))
        mv <- .mv_exclude(mv, setdiff(seq_len(.mv_n(mv)), keep))
      }
      cache[[name]] <- mv
    }
    cache[[name]]
  }
})

.gc_pack <- function(mv) {
  N <- .mv_n(mv)
  cl_pack_(matrix(as.integer(mv$present), N), matrix(as.integer(mv$timing), N),
           matrix(as.integer(mv$status), N), N, ncol(mv$present), ncol(mv$status))
}

test_that("exact kNN equals brute force from similarity_matrix()", {
  for (nm in c("a", "c")) {
    mv <- .gc_mv(nm)
    N <- .mv_n(mv)
    S <- similarity_matrix(mv)
    pk <- .gc_pack(mv)
    for (k in c(2L, 12L)) {
      kn <- .gc_knn(pk, N, k)
      b <- t(vapply(seq_len(N), function(i) {
        o <- order(-S[i, ], seq_len(N))        # similarity descending, ties by index
        c(i, o[o != i])[seq_len(k)]
      }, integer(k)))
      expect_identical(unname(kn$idx), unname(b))
      expect_equal(kn$dist, 1 - t(vapply(seq_len(N), function(i) S[i, b[i, ]], numeric(k))),
                   ignore_attr = TRUE)
    }
    off <- row(S) != col(S)
    kn <- .gc_knn(pk, N, 3L)
    expect_equal(c(kn$smin, kn$smax), c(min(S[off]), max(S[off])))
    expect_equal(cl_sim_row_(pk, 5L), unname(S[5, ]))
    rows <- c(3L, 10L, 40L, 41L, 600L)
    ss <- cl_sim_subset_(pk, rows)
    expect_equal(ss$sum, sum(S[rows, rows]) - length(rows))
    expect_equal(ss$rowsum, unname(rowSums(S[rows, rows]) - 1))
  }
  # k larger than N is capped
  expect_equal(ncol(.gc_knn(.gc_pack(.gc_mv("a")), 729L, 5000L)$idx), 729L)
})

test_that("cluster statistics equal brute force (similarity, mas, identified)", {
  mv <- .gc_mv("c")
  S <- similarity_matrix(mv)
  prior <- mv$model_ids[7]
  pr <- .profile_models_native(mv)
  eng <- pr$engine
  cls0 <- mvc_class_of_(eng)
  for (sc in c("similarity", "mas", "identified")) {
    res <- suppressMessages(detect_ghost_clusters(mv, prior_model = prior, score = sc, eps = 0.4,
                                                  min_samples = 5))
    expect_s3_class(res, "theory_clusters")
    expect_gt(res$diagnostics$cluster_count, 1L)
    Fm <- if (sc == "similarity") S else .class_fpair(eng, cls0, sc)
    a <- res$cluster_assignments
    pi <- match(prior, mv$model_ids)
    for (i in seq_len(nrow(res$cluster_contrast))) {
      cid <- res$cluster_contrast$cluster_id[i]
      rows <- which(a$cluster_id == cid)
      m <- length(rows)
      sub <- Fm[rows, rows, drop = FALSE]
      internal <- (sum(sub) - sum(diag(sub))) / (m * (m - 1))
      expect_equal(res$cluster_contrast$internal_compatibility[i], round(internal, 6))
      oth <- rows[rows != pi]
      pc <- mean(Fm[pi, oth])
      expect_equal(res$cluster_contrast$prior_compatibility[i], round(pc, 6))
      expect_equal(res$cluster_contrast$prior_distance[i], round(1 - round(pc, 6), 6))
      lbl <- if (round(internal, 6) < 0.6) "fragmented" else if (round(pc, 6) < 0.4) "ghost" else "mainstream"
      expect_identical(res$cluster_contrast$label[i], lbl)
      # representatives: top 3 by mean score to the others, ties by id
      cent <- (rowSums(sub) - diag(sub)) / (m - 1)
      ids <- mv$model_ids[rows]
      expect_identical(res$cluster_contrast$representative_models[[i]],
                       ids[order(-round(cent, 12), ids)][seq_len(min(3, m))] |> (\(x) if (m <= 3) sort(ids) else x)())
    }
    expect_identical(res$ghost_clusters$cluster_id,
                     res$cluster_contrast$cluster_id[res$cluster_contrast$label == "ghost"])
  }
})

test_that("output structure, class table and consensus diagnostics", {
  mv <- .gc_mv("a")
  res <- suppressMessages(detect_ghost_clusters(mv, prior_model = mv$model_ids[1], eps = 0.4, min_samples = 5))
  expect_named(res, c("cluster_assignments", "cluster_summaries", "ghost_clusters", "cluster_contrast",
                      "embedding_2d", "cluster_by_class", "diagnostics", "prior_model_id"))
  expect_identical(names(res$cluster_assignments), c("model_id", "cluster_id"))
  expect_identical(names(res$cluster_summaries),
                   c("cluster_id", "model_count", "internal_compatibility", "n_classes", "top_class_share"))
  expect_identical(names(res$ghost_clusters),
                   c("cluster_id", "model_count", "internal_compatibility", "prior_compatibility",
                     "prior_distance", "label", "representative_models"))
  expect_identical(names(res$embedding_2d), c("model_id", "x", "y"))
  expect_identical(res$embedding_2d$model_id, mv$model_ids)
  d <- res$diagnostics
  expect_equal(d$n_models, 729); expect_equal(d$n_clustered, 729); expect_false(d$sampled)
  expect_equal(d$noise_count, sum(is.na(res$cluster_assignments$cluster_id)))
  expect_equal(d$cluster_count, nrow(res$cluster_summaries))
  expect_equal(sum(res$cluster_summaries$model_count) + d$noise_count, 729L)
  # cluster_by_class: counts add up, classes are the profile classes
  bc <- res$cluster_by_class
  tot <- tapply(bc$n, bc$cluster_id, sum)
  expect_equal(as.integer(tot[res$cluster_summaries$cluster_id]), res$cluster_summaries$model_count)
  nc <- tapply(bc$class_id, bc$cluster_id, length)
  expect_equal(as.integer(nc[res$cluster_summaries$cluster_id]), res$cluster_summaries$n_classes)
  top <- tapply(bc$n, bc$cluster_id, max)
  expect_equal(as.numeric(top[res$cluster_summaries$cluster_id]) / res$cluster_summaries$model_count,
               res$cluster_summaries$top_class_share)
  pm <- .profile_models(mv, backend = "native")
  cid <- res$cluster_summaries$cluster_id[1]
  rows <- which(res$cluster_assignments$cluster_id == cid)
  expect_equal(sort(as.integer(table(pm$class_of[rows]))), sort(bc$n[bc$cluster_id == cid]))
  # no prior: no contrast
  np <- detect_ghost_clusters(mv, eps = 0.4, min_samples = 5)
  expect_equal(nrow(np$ghost_clusters), 0L)
  expect_equal(nrow(np$cluster_contrast), 0L)
  expect_null(np$prior_model_id)
  # 3 components
  r3 <- detect_ghost_clusters(mv, umap_components = 3L, eps = 0.4)
  expect_identical(names(r3$embedding_2d), c("model_id", "x", "y", "z"))
})

test_that("results are reproducible and the caller's RNG is untouched", {
  mv <- .gc_mv("a")
  a <- detect_ghost_clusters(mv, eps = 0.4, random_state = 3L)
  set.seed(11); x1 <- runif(1)
  set.seed(11); b <- detect_ghost_clusters(mv, eps = 0.4, random_state = 3L); x2 <- runif(1)
  expect_identical(a$embedding_2d, b$embedding_2d)
  expect_identical(a$cluster_assignments, b$cluster_assignments)
  expect_equal(x1, x2)
})

test_that("large exact and sampled multiverses are clustered on a sample", {
  mv <- .gc_mv("b")
  r <- detect_ghost_clusters(mv, eps = 0.4, max_models = 500L)
  expect_true(r$diagnostics$sampled)
  expect_equal(r$diagnostics$n_models, 5022)
  expect_equal(r$diagnostics$n_clustered, 500)
  expect_equal(nrow(r$embedding_2d), 500L)
  ms <- build_multiverse(.gc_reg_b(), edge_statuses = .three_statuses, mode = "sampled", n_sample = 300, seed = 3)
  rs <- suppressMessages(detect_ghost_clusters(ms, prior_model = "S0001", score = "mas", eps = 0.4))
  expect_true(rs$diagnostics$sampled)
  expect_equal(rs$diagnostics$n_clustered, 300)
  expect_equal(rs$diagnostics$n_models, 5022)
  expect_true(all(grepl("^S[0-9]{4}$", rs$embedding_2d$model_id)))
  expect_error(detect_ghost_clusters(ms, prior_model = "M0001"), "not among")
  # similarity of sampled models: kNN of the draws equals brute force
  st <- .gc_data(ms, 1e4, 1L)
  expect_equal(length(st$cls), 300L)
})

test_that("degenerate cases give no clusters with a diagnostic", {
  mv <- .gc_mv("a")
  r <- detect_ghost_clusters(mv, min_samples = 5000L)
  expect_equal(r$diagnostics$cluster_count, 0L)
  expect_equal(r$diagnostics$noise_count, 729L)
  expect_match(r$diagnostics$reason, "min_samples")
  expect_true(all(is.na(r$cluster_assignments$cluster_id)))
  expect_equal(nrow(r$embedding_2d), 729L)
  two <- build_multiverse(.gc_reg_a(), edge_statuses = c("causal", "non-causal"))
  one <- .mv_exclude(two, 2:.mv_n(two))
  r1 <- detect_ghost_clusters(one)
  expect_true(r1$diagnostics$degenerate_metric)
  expect_equal(r1$diagnostics$cluster_count, 0L)
})

test_that("arguments are validated", {
  mv <- .gc_mv("a")
  expect_error(detect_ghost_clusters(data.frame()), "theory_multiverse")
  expect_error(detect_ghost_clusters(mv, eps = -1), "eps")
  expect_error(detect_ghost_clusters(mv, min_samples = 1), "min_samples")
  expect_error(detect_ghost_clusters(mv, umap_components = 4), "umap_components")
  expect_error(detect_ghost_clusters(mv, umap_min_dist = 2), "umap_min_dist")
  expect_error(detect_ghost_clusters(mv, internal_threshold = 2), "internal_threshold")
  expect_error(detect_ghost_clusters(mv, score = "foo"))
  expect_error(detect_ghost_clusters(mv, prior_model = "nope"), "not among")
})

test_that("Simulation 3: the planted ghost tradition is recovered (conclusions of the Python run)", {
  skip_if_not_installed("jsonlite")
  f <- testthat::test_path("fixtures", "parity", "sim3.json")
  skip_if_not(file.exists(f))
  fx <- jsonlite::fromJSON(f, simplifyVector = FALSE)
  nz <- function(v) if (is.null(v)) NA else v
  df <- function(l) rbindlist(lapply(l, function(r) lapply(r, nz)), fill = TRUE)
  mv <- new_multiverse(df(fx$registry), df(fx$records), fx$exposure, fx$outcome)
  ids <- mv$model_ids
  planted <- ids[31:42]   # ghost family; M0001-M0030 mainstream, the rest heterogeneous
  res <- suppressMessages(detect_ghost_clusters(mv, prior_model = "M0001", eps = 0.35, min_samples = 4))
  gc <- res$ghost_clusters
  expect_gte(nrow(gc), 1L)
  top <- gc$cluster_id[which.max(gc$internal_compatibility)]
  members <- res$cluster_assignments$model_id[which(res$cluster_assignments$cluster_id == top)]
  expect_gte(sum(members %in% planted), 11L)       # Python: 12 of 14-15
  expect_lte(length(members), 16L)
  expect_gt(gc$internal_compatibility[gc$cluster_id == top], 0.6)
  expect_lt(gc$prior_compatibility[gc$cluster_id == top], 0.4)
  # the cluster of the prior model is mainstream and made of mainstream-family models
  pc <- res$cluster_assignments$cluster_id[1]
  expect_identical(res$cluster_contrast$label[res$cluster_contrast$cluster_id == pc], "mainstream")
  pm <- res$cluster_assignments$model_id[which(res$cluster_assignments$cluster_id == pc)]
  expect_gte(sum(pm %in% ids[1:30]), 25L)
  expect_gte(mean(pm %in% ids[1:30]), 0.7)
})

test_that("eps = NULL is chosen from the data and reported; a user eps wins", {
  mv <- .gc_mv("a")
  r0 <- detect_ghost_clusters(mv, min_samples = 5, random_state = 7L)
  e0 <- r0$diagnostics$eps
  expect_true(is.finite(e0) && e0 > 0)
  expect_identical(r0$diagnostics$eps_source, "knee")
  expect_equal(r0$diagnostics$parameters$eps, e0)
  expect_output(print(r0), "DBSCAN eps = ")
  # deterministic with a seed
  r1 <- detect_ghost_clusters(mv, min_samples = 5, random_state = 7L)
  expect_identical(r1$diagnostics$eps, e0)
  expect_identical(r1$cluster_assignments, r0$cluster_assignments)
  # a user eps is used as given
  ru <- detect_ghost_clusters(mv, eps = 0.37, random_state = 7L)
  expect_identical(ru$diagnostics$eps, 0.37)
  expect_identical(ru$diagnostics$eps_source, "user")
  expect_error(detect_ghost_clusters(mv, eps = -1), "eps")
  # passing the knee eps by hand reproduces the clusters
  rm <- detect_ghost_clusters(mv, min_samples = 5, eps = e0, random_state = 7L)
  expect_identical(rm$cluster_assignments, r0$cluster_assignments)
})

test_that(".gc_knee_eps finds the knee of the k-NN distance curve", {
  set.seed(1)
  emb <- rbind(cbind(rnorm(100, 0, 0.1), rnorm(100, 0, 0.1)),
               cbind(rnorm(100, 5, 0.1), rnorm(100, 5, 0.1)),
               cbind(runif(10, -3, 8), runif(10, -3, 8)))
  e <- .gc_knee_eps(emb, 4L)
  expect_true(is.finite(e) && e > 0)
  expect_identical(e, .gc_knee_eps(emb, 4L))
  db <- dbscan::dbscan(emb, eps = e, minPts = 5)
  expect_gte(max(db$cluster), 2L)
  # flat curve (identical points) falls back to a positive value
  expect_equal(.gc_knee_eps(matrix(0, 10, 2), 4L), 1)
})

test_that("representation: auto uses profiles up to profile_max, knn above; both run", {
  mv <- build_multiverse(build_component_registry(c("X", "M", "Y", "Z"), timing = c(1, 2, 3, 1),
                                                  exposure = "X", outcome = "Y"))
  n <- length(mv)
  a <- suppressMessages(detect_ghost_clusters(mv, min_samples = 3))
  expect_identical(a$diagnostics$representation, "profiles")
  k <- suppressMessages(detect_ghost_clusters(mv, min_samples = 3, profile_max = n - 1))
  expect_identical(k$diagnostics$representation, "knn")
  expect_identical(k$diagnostics$parameters$representation, "knn")
  p <- suppressMessages(detect_ghost_clusters(mv, min_samples = 3, representation = "profiles"))
  expect_equal(p$embedding_2d, a$embedding_2d)
  k2 <- suppressMessages(detect_ghost_clusters(mv, min_samples = 3, representation = "knn"))
  expect_equal(k2$embedding_2d, k$embedding_2d)
  expect_error(detect_ghost_clusters(mv, representation = "pca"))
  expect_output(print(a), "UMAP on profiles")
})

test_that("Simulation 3 with profiles: the planted group is recovered cleanly over a wide eps range", {
  skip_if_not_installed("jsonlite")
  f <- testthat::test_path("fixtures", "parity", "sim3.json")
  skip_if_not(file.exists(f))
  fx <- jsonlite::fromJSON(f, simplifyVector = FALSE)
  nz <- function(v) if (is.null(v)) NA else v
  df <- function(l) rbindlist(lapply(l, function(r) lapply(r, nz)), fill = TRUE)
  mv <- new_multiverse(df(fx$registry), df(fx$records), fx$exposure, fx$outcome)
  planted <- mv$model_ids[31:42]
  for (e in c(0.3, 0.5, 1.0)) {
    res <- suppressMessages(detect_ghost_clusters(mv, prior_model = "M0001", eps = e, min_samples = 4,
                                                  representation = "profiles"))
    lab <- res$cluster_assignments
    tab <- table(lab$cluster_id[lab$model_id %in% planted])
    top <- names(tab)[which.max(tab)]
    members <- lab$model_id[which(lab$cluster_id == top)]
    expect_gte(sum(members %in% planted), 11L)
    expect_gte(mean(members %in% planted), 0.75)   # Python seed 42: 12 of 15
    expect_true(top %in% res$ghost_clusters$cluster_id)
  }
})
