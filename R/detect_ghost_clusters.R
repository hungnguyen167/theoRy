#' Detect ghost clusters in a multiverse
#'
#' Finds internally consistent but "invisible" theoretical traditions: groups of
#' models that are structurally alike and far from a prior model. The models
#' are embedded with \code{uwot::umap()} (see \code{representation}) and the
#' embedding is clustered with \code{dbscan::dbscan()}. Clusters are then qualified by their internal
#' compatibility and their compatibility with the prior model.
#'
#' @param mv A \code{theory_multiverse} (exact or sampled; a symbolic
#'   multiverse is refused, build one with \code{mode = "sampled"}).
#' @param prior_model Optional model id for the ghost contrast. For a sampled
#'   multiverse the ids are \code{"S0001"}, \code{"S0002"}, ... (draw order).
#'   When \code{NULL}, clusters are found but not labelled.
#' @param score Compatibility score for the cluster statistics: \code{"similarity"}
#'   (structural similarity), \code{"mas"} or \code{"identified"} (class counts
#'   within the cluster, spec 6.2). The neighbour graph always uses similarity.
#' @param representation What UMAP embeds. \code{"profiles"}: each model's
#'   similarity profile, its row of structural similarities (spec 4.2) to all
#'   clustered models, with Euclidean distance between rows (the 0.2.0
#'   method). Two models are close when they relate alike to every other
#'   model, which smooths small differences; needs an N x N matrix.
#'   \code{"knn"}: the exact k-nearest-neighbour graph under the Jaccard
#'   distance \eqn{1 - s}, built without an N x N matrix (O(N k) memory).
#'   \code{"auto"} (default) uses profiles up to \code{profile_max} clustered
#'   models and knn above. See Details.
#' @param profile_max Largest number of clustered models for which
#'   \code{"auto"} uses profiles (default 5000: the matrix alone is 200 MB,
#'   and UMAP's neighbour search needs a few times that). Above 4096 models the
#'   neighbour search of the profiles is approximate (Annoy, seeded by
#'   \code{random_state}) instead of exact.
#' @param n_neighbors UMAP neighbourhood size (including the model itself).
#' @param eps DBSCAN radius in the embedding, or \code{NULL} (default) to
#'   choose it from the data: the knee of the sorted k-nearest-neighbour
#'   distance curve of the embedding (see Details). A value you give always
#'   wins. The embedding has an arbitrary scale, so treat \code{eps} as a
#'   sensitivity parameter and sweep it. The value used is returned in
#'   \code{diagnostics$eps} and shown by \code{print()}.
#' @param min_samples DBSCAN \code{minPts}; at least 2.
#' @param umap_components 2 or 3.
#' @param umap_min_dist UMAP \code{min_dist}, in [0, 1].
#' @param random_state Seed (\code{set.seed()}, restored afterwards) for UMAP
#'   and for subsampling; \code{NULL} for no seeding.
#' @param internal_threshold,prior_threshold Label rules: a cluster is
#'   \code{"fragmented"} if its internal compatibility is below
#'   \code{internal_threshold}, else \code{"ghost"} if its prior compatibility
#'   is below \code{prior_threshold}, else \code{"mainstream"}.
#' @param max_models Largest number of models clustered. A larger exact
#'   multiverse is subsampled uniformly without replacement (and said so in
#'   \code{diagnostics}); a sampled multiverse is clustered on its draws. The
#'   prior model is always part of the clustered set (it replaces one random
#'   draw when the multiverse is subsampled), and models of an exact multiverse
#'   keep their \code{"M..."} ids.
#' @param verbose If `TRUE`, print a one-line message about the ghost clusters
#'   found (default `FALSE`).
#'
#' @return An object of class \code{"theory_clusters"} (a list):
#'   \item{cluster_assignments}{\code{model_id}, \code{cluster_id} (\code{NA} = noise).}
#'   \item{cluster_summaries}{\code{cluster_id}, \code{model_count},
#'     \code{internal_compatibility}, \code{n_classes}, \code{top_class_share}
#'     (share of the largest causal-equivalence class: close to 1 means one
#'     class, small means a tight cluster spread over many classes).}
#'   \item{ghost_clusters}{Clusters labelled \code{"ghost"}:
#'     \code{cluster_id}, \code{model_count}, \code{internal_compatibility},
#'     \code{prior_compatibility}, \code{prior_distance}, \code{label},
#'     \code{representative_models} (list column). Empty without a prior.}
#'   \item{cluster_contrast}{The same columns for every cluster (all labels).}
#'   \item{embedding_2d}{\code{model_id}, \code{x}, \code{y} (and \code{z}).}
#'   \item{cluster_by_class}{\code{cluster_id}, \code{class_id}, \code{n}.}
#'   \item{diagnostics}{\code{n_models}, \code{n_clustered}, \code{sampled},
#'     \code{cluster_count}, \code{noise_count}, \code{degenerate_metric},
#'     \code{reason} (why no clusters, or \code{NA}), \code{parameters}.}
#'   \item{prior_model_id}{The prior model id, or \code{NULL}.}
#'
#' @details
#' \strong{Representation.} Profiles are a second-order similarity and give
#' clearer clusters: in the ghost simulation of the AStA paper (12 planted
#' models among 200, 2\% random edge flips) profiles recovered the planted group
#' with precision about 0.95 for every eps from 0.2 to 1.0, while the kNN graph
#' gave precision 0.82 at eps 0.3 and 0.34 at eps 0.5, absorbing nearby
#' models. The kNN graph scales to large multiverses (memory O(N k)) and is
#' used when profiles do not fit. The value used is in
#' \code{diagnostics$representation}.
#'
#' \strong{Choice of eps.} With \code{eps = NULL} the radius is read off the
#' k-nearest-neighbour distance plot, the standard heuristic of Ester et al.
#' (1996) and of the \pkg{dbscan} package (\code{dbscan::kNNdistplot()}). The
#' distance of every point of the UMAP embedding to its k-th nearest neighbour
#' is computed with \code{dbscan::kNNdist()} and sorted. Points inside a
#' cluster have small k-distances, noise points large ones, so the sorted curve
#' bends upward where clusters end. The knee is the point of the curve
#' furthest from the straight line joining its first and last points (both axes
#' rescaled to [0, 1], as in the kneedle algorithm); it is deterministic. The
#' neighbourhood size is \code{k = min_samples - 1}: \pkg{dbscan} counts the
#' point itself in \code{minPts}, whereas \code{kNNdist()} does not. If the
#' curve is flat (for example many identical embedded points) the smallest
#' positive k-distance is used, and 1 if there is none. This is a heuristic,
#' not a test: sweep \code{eps} to check that the clusters are stable.
#'
#' Cost: O(N^2) similarity evaluations in C++ (bit operations); memory
#'   O(N^2) for profiles, O(N k) for the kNN graph. A model's class (spec 5) is its MAS / identified / adjustment-set
#'   profile; \code{cluster_by_class} shows how many classes a cluster spans.
#'
#' @seealso [plot_cluster_embedding()], [plot_ghost_contrast()]
#'
#' @examples
#' \donttest{
#' if (requireNamespace("uwot", quietly = TRUE) && requireNamespace("dbscan", quietly = TRUE)) {
#'   reg <- build_component_registry(c("X", "M", "Y", "Z"), timing = c(1, 2, 3, 1),
#'                                   exposure = "X", outcome = "Y")
#'   mv <- build_multiverse(reg)
#'   cl <- detect_ghost_clusters(mv, prior_model = "M0001", min_samples = 3)
#'   cl
#'   cl$cluster_contrast
#' }
#' }
#' @export
detect_ghost_clusters <- function(mv,
                                  prior_model = NULL,
                                  score = c("similarity", "mas", "identified"),
                                  representation = c("auto", "profiles", "knn"),
                                  profile_max = 5000L,
                                  n_neighbors = 15L,
                                  eps = NULL,
                                  min_samples = 5L,
                                  umap_components = 2L,
                                  umap_min_dist = 0.1,
                                  random_state = 42L,
                                  internal_threshold = 0.6,
                                  prior_threshold = 0.4,
                                  max_models = 20000L,
                                  verbose = FALSE) {
  if (!inherits(mv, "theory_multiverse")) {
    stop("mv must be a theory_multiverse (see build_multiverse()).", call. = FALSE)
  }
  score <- match.arg(score)
  representation <- match.arg(representation)
  .gc_num <- function(x, nm, lo = -Inf, hi = Inf) {
    if (!is.numeric(x) || length(x) != 1L || is.na(x) || x < lo || x > hi) {
      stop(nm, " must be a single number in [", lo, ", ", hi, "].", call. = FALSE)
    }
  }
  if (!is.null(eps)) .gc_num(eps, "eps", 1e-300)
  .gc_num(min_samples, "min_samples", 2)
  .gc_num(profile_max, "profile_max", 2)
  .gc_num(n_neighbors, "n_neighbors", 2)
  .gc_num(umap_min_dist, "umap_min_dist", 0, 1)
  .gc_num(internal_threshold, "internal_threshold", 0, 1)
  .gc_num(prior_threshold, "prior_threshold", 0, 1)
  .gc_num(max_models, "max_models", 2)
  if (!umap_components %in% c(2L, 3L)) stop("umap_components must be 2 or 3.", call. = FALSE)
  if (!is.null(prior_model) && (!is.character(prior_model) || length(prior_model) != 1L || is.na(prior_model))) {
    stop("prior_model must be a single model id or NULL.", call. = FALSE)
  }
  if (!is.null(random_state)) .gc_num(random_state, "random_state")
  if (identical(mv[["mode"]], "symbolic")) {
    stop("detect_ghost_clusters() needs an exact or sampled multiverse; build one with mode = 'sampled'.",
         call. = FALSE)
  }
  for (pkg in c("uwot", "dbscan")) {
    if (!requireNamespace(pkg, quietly = TRUE)) {
      stop("detect_ghost_clusters() needs the '", pkg, "' package; install it with install.packages(\"",
           pkg, "\").", call. = FALSE)
    }
  }
  min_samples <- as.integer(min_samples)
  n_neighbors <- as.integer(n_neighbors)
  umap_components <- as.integer(umap_components)

  .gc_check_prior(mv, prior_model)
  d <- .gc_data(mv, max_models, random_state, prior_model)
  n <- length(d$ids)
  prior_row <- NULL
  if (!is.null(prior_model)) {
    prior_row <- match(prior_model, d$ids)
    if (is.na(prior_row)) {
      stop("prior_model '", prior_model, "' is not among the ", format(n, scientific = FALSE),
           " clustered models", if (d$sampled) " (sampled)", ".", call. = FALSE)
    }
  }
  eps_given <- !is.null(eps)
  if (representation == "auto") representation <- if (n <= profile_max) "profiles" else "knn"
  params <- list(score = score, representation = representation, n_neighbors = n_neighbors, eps = eps, min_samples = min_samples,
                 umap_components = umap_components, umap_min_dist = umap_min_dist,
                 random_state = random_state, internal_threshold = internal_threshold,
                 prior_threshold = prior_threshold, max_models = max_models)
  diag <- list(n_models = d$population, n_clustered = n, sampled = d$sampled, cluster_count = 0L,
               noise_count = n, degenerate_metric = FALSE, reason = NA_character_,
               representation = representation, parameters = params,
               eps = if (eps_given) eps else NA_real_, eps_source = if (eps_given) "user" else "knee")

  pk <- cl_pack_(d$present, d$timing, d$status, n, ncol(d$present), ncol(d$status))
  knn <- .gc_knn(pk, n, n_neighbors)
  nz <- function(z) {
    cn <- c("x", "y", "z")[seq_len(umap_components)]
    out <- data.frame(model_id = d$ids, z, stringsAsFactors = FALSE)
    names(out) <- c("model_id", cn)
    out
  }
  empty <- function(reason, emb) {
    diag$reason <- reason
    .gc_result(d, rep(NA_integer_, n), emb, NULL, NULL, diag, prior_model, nz)
  }

  degenerate <- if (n >= 2L) {
    if (score == "similarity") isTRUE(knn$smin == knn$smax) else .gc_degenerate_class(d, score)
  } else TRUE
  diag$degenerate_metric <- degenerate
  if (degenerate) {
    return(empty("degenerate metric (all pairwise scores equal)", matrix(0, n, umap_components)))
  }
  if (n < min_samples) {
    return(empty("fewer models than min_samples", matrix(0, n, umap_components)))
  }

  emb <- if (representation == "profiles") {
    .gc_embed_profiles(pk, n, n_neighbors, umap_components, umap_min_dist, random_state)
  } else {
    .gc_embed(knn, n, n_neighbors, umap_components, umap_min_dist, random_state)
  }
  if (!eps_given) {
    eps <- .gc_knee_eps(emb, min_samples - 1L)
    diag$eps <- eps
    diag$parameters$eps <- eps
  }
  db <- dbscan::dbscan(emb, eps = eps, minPts = min_samples)
  lab <- ifelse(db$cluster == 0L, NA_integer_, db$cluster)
  res <- .gc_result(d, lab, emb, pk, prior_row, diag, prior_model, nz,
                    score = score, internal_threshold = internal_threshold,
                    prior_threshold = prior_threshold)
  gc <- res$ghost_clusters
  if (verbose && !is.null(prior_model) && nrow(gc) > 0L) {
    top <- gc[which.max(gc$internal_compatibility), ]
    message("Found ", nrow(gc), " ghost cluster(s) with ", sum(gc$model_count), " models; top: ",
            top$cluster_id, " (", top$model_count, " models, internal compatibility ",
            top$internal_compatibility, ")")
  }
  res
}

# Knee of the sorted k-NN distance curve (kneedle-style, deterministic) --------------

.gc_knee_eps <- function(emb, k) {
  emb <- as.matrix(emb)
  k <- max(1L, min(as.integer(k), nrow(emb) - 1L))
  y <- sort(as.numeric(dbscan::kNNdist(emb, k = k)))
  pos <- y[is.finite(y) & y > 0]
  fallback <- if (length(pos)) min(pos) else 1
  n <- length(y)
  if (n < 3L || y[n] <= y[1L]) return(fallback)
  xn <- (seq_len(n) - 1) / (n - 1)
  yn <- (y - y[1L]) / (y[n] - y[1L])
  knee <- y[which.max(xn - yn)]
  if (!is.finite(knee) || knee <= 0) fallback else knee
}

# Data of the clustered models: claim matrices, ids, engine and class ids ------

.gc_data <- function(mv, max_models, seed, prior_model = NULL) {
  N <- .mv_n(mv)
  seeds <- function() if (is.null(seed)) NULL else seed
  sampled_input <- identical(mv[["mode"]], "sampled")
  internal <- FALSE   # sample drawn here: keep the M... model ids
  if (!sampled_input && !is.null(mv$present) && N > max_models) {
    # materialised: subsample the rows, always keeping the prior model
    pri <- if (is.null(prior_model)) NA_integer_ else match(prior_model, mv$model_ids)
    sel <- .gc_with_seed(seed, {
      pool <- if (is.na(pri)) seq_len(N) else seq_len(N)[-pri]
      k <- if (is.na(pri)) max_models else max_models - 1
      pool[sample.int(length(pool), k)]
    })
    sel <- sort(c(sel, pri[!is.na(pri)]))
    mv <- .mv_exclude(mv, setdiff(seq_len(N), sel))
    return(.gc_exact(mv, population = N, sampled = TRUE))
  }
  if (!sampled_input && is.null(mv$present)) {
    mv <- suppressMessages(.mv_sample(mv, min(N, max_models), seed = seeds()))
    mv <- .gc_add_prior(mv, prior_model)
    sampled_input <- TRUE
    internal <- TRUE
  }
  if (!sampled_input) return(.gc_exact(mv, population = N, sampled = FALSE))

  # sampled multiverse (user's or ours)
  st <- .mvs_state(mv)
  n <- mv$sample$n
  rows <- seq_len(n)
  blk <- mv$sample$block
  ids_all <- if (internal) {
    .gc_member_ids(mv, blk, .mv_sample_status(mv))
  } else {
    sprintf("S%0*d", max(4L, nchar(n)), rows)
  }
  if (n > max_models && !internal) {
    pri <- if (is.null(prior_model)) NA_integer_ else match(prior_model, ids_all)
    rows <- .gc_with_seed(seed, {
      pool <- if (is.na(pri)) rows else rows[-pri]
      k <- if (is.na(pri)) max_models else max_models - 1
      pool[sample.int(length(pool), k)]
    })
    rows <- sort(c(rows, pri[!is.na(pri)]))
  }
  blk <- blk[rows]
  status <- .mv_sample_status(mv)[rows, , drop = FALSE]
  present <- mv$blocks$present[blk, , drop = FALSE]
  timing <- mv$blocks$time[blk, , drop = FALSE]
  cls <- mvc_sample_classes_(st$sample)[rows]
  list(ids = ids_all[rows],
       present = matrix(as.integer(present), nrow(present)),
       timing = matrix(as.integer(timing), nrow(timing)),
       status = matrix(as.integer(status), nrow(status)),
       engine = st$engine, cls = cls, sampled = TRUE, population = N)
}

# Early check that a prior model id exists in the multiverse (before any heavy work).
.gc_check_prior <- function(mv, prior_model) {
  if (is.null(prior_model)) return(invisible(TRUE))
  ok <- if (identical(mv[["mode"]], "sampled")) {
    grepl("^S[0-9]+$", prior_model) && as.numeric(substring(prior_model, 2L)) %in% seq_len(mv$sample$n)
  } else if (!is.null(mv$model_ids)) {
    prior_model %in% mv$model_ids
  } else {
    g <- if (grepl("^M[0-9]+$", prior_model)) as.numeric(substring(prior_model, 2L)) - 1 else NA_real_
    !is.na(g) && g >= 0 && g < sum(mv$blocks$n) && !(g + 1) %in% mv$excluded
  }
  if (!ok) stop("prior_model '", prior_model, "' is not among the models of the multiverse.", call. = FALSE)
  invisible(TRUE)
}

# Layout of the applicable edges of a block: kind (fixed / directed eligible /
# directed time-ineligible / bidirected), the user's status list and the
# closure radix of the engine code (spec 2; engine digits unknown 0, causal 1,
# non-causal 2, present 0, absent 1).
.gc_block_layout <- function(mv, b) {
  ed <- mv$edges
  s <- match(ed$source, mv$nodes); t <- match(ed$target, mv$nodes)
  P <- mv$blocks$present[b, ]; Tm <- mv$blocks$time[b, ]
  app <- which(P[s] & P[t])
  bi <- ed$direction[app] == "<->"
  fx <- as.logical(ed$fixed[app])
  elig <- !bi & Tm[s[app]] < Tm[t[app]]
  elig[is.na(elig)] <- FALSE
  list(edge = app, bi = bi, fixed = fx, elig = elig,
       list = lapply(seq_along(app), function(i) {
         if (fx[i]) "causal" else if (bi[i]) mv$bidirected_statuses
         else if (elig[i]) mv$edge_statuses else "non-causal"
       }),
       radix = ifelse(fx, 1, ifelse(bi, 2, ifelse(elig, 3, 1))))
}

.gc_scode <- c(unknown = 0L, causal = 1L, "non-causal" = 2L, present = 1L, absent = 2L)

# "M..." ids (global position in the product order) of drawn (block, status) rows.
.gc_member_ids <- function(mv, blk, status) {
  total <- sum(mv$blocks$n)
  pos <- numeric(length(blk))
  for (b in unique(blk)) {
    rows <- which(blk == b)
    L <- .gc_block_layout(mv, b)
    j <- numeric(length(rows))
    for (i in seq_along(L$edge)) {
      lst <- L$list[[i]]
      if (length(lst) == 1L) next
      r <- match(status[rows, L$edge[i]], .gc_scode[lst]) - 1
      j <- j * length(lst) + r
    }
    pos[rows] <- mv$blocks$offset[b] + j
  }
  sprintf("M%0*.0f", max(4L, nchar(format(total, scientific = FALSE))), pos + 1)
}

# Engine closure code of member j (0-based) of block b.
.gc_member_code <- function(mv, b, j) {
  L <- .gc_block_layout(mv, b)
  k <- length(L$edge)
  dig <- numeric(k)
  for (i in rev(seq_len(k))) {
    lst <- L$list[[i]]
    if (length(lst) == 1L) next
    r <- j %% length(lst); j <- j %/% length(lst)
    st <- lst[r + 1L]
    dig[i] <- if (L$bi[i]) .gc_scode[[st]] - 1L else .gc_scode[[st]]
  }
  code <- 0
  for (i in seq_len(k)) code <- code * L$radix[i] + dig[i]
  code
}

# Append the prior model ("M...", global product position) to an internally drawn
# sample when the draw missed it.
.gc_add_prior <- function(mv, prior_model) {
  if (is.null(prior_model) || !grepl("^M[0-9]+$", prior_model)) return(mv)
  g <- as.numeric(substring(prior_model, 2L)) - 1
  total <- sum(mv$blocks$n)
  if (g < 0 || g >= total || (g + 1) %in% mv$excluded) return(mv)
  blk <- findInterval(g, mv$blocks$offset)
  code <- .gc_member_code(mv, blk, g - mv$blocks$offset[blk])
  if (any(mv$sample$block == blk & mv$sample$code == code)) return(mv)
  sm <- mv$sample
  sm$block <- c(sm$block, as.integer(blk))
  sm$code <- c(sm$code, code)
  sm$code_lo <- sm$code %% 4294967296
  sm$code_hi <- sm$code %/% 4294967296
  sm$n <- length(sm$block)
  st <- .mvs_state(mv)
  sp <- mvc_sample_new_(st$engine, sm$block, sm$code_lo, sm$code_hi)
  sm$model <- mvc_sample_model_ids_(sp)
  mv$sample <- sm
  mv$cache <- list2env(list(engine = st$engine, sample = sp), parent = emptyenv())
  mv
}

.gc_exact <- function(mv, population, sampled) {
  engine <- .mvc_new(mv)
  .mvc_run(engine)
  list(ids = mv$model_ids,
       present = matrix(as.integer(mv$present), nrow(mv$present)),
       timing = matrix(as.integer(mv$timing), nrow(mv$timing)),
       status = matrix(as.integer(mv$status), nrow(mv$status)),
       engine = engine, cls = mvc_class_of_(engine), sampled = sampled, population = population)
}

.gc_with_seed <- function(seed, expr) {
  if (is.null(seed)) expr else .with_seed(seed, expr)
}

# Exact kNN graph as N x k matrices (column 1 = the model itself).
.gc_knn <- function(pk, n, n_neighbors) {
  r <- cl_knn_(pk, as.integer(min(n_neighbors, n)))
  k <- length(r$idx) %/% n
  r$idx <- matrix(r$idx, n, k)
  r$dist <- matrix(r$dist, n, k)
  r
}

# Embedding --------------------------------------------------------------------

.gc_embed <- function(knn, n, n_neighbors, p, min_dist, seed) {
  if (n <= p + 1L) {   # too few models for a spectral embedding
    return(cbind(matrix(0, n, p)))
  }
  k <- ncol(knn$idx)
  run <- function(init) {
    .gc_with_seed(seed, uwot::umap(X = NULL, nn_method = list(idx = knn$idx, dist = knn$dist),
                                   n_neighbors = k, n_components = p, min_dist = min_dist,
                                   init = init, n_threads = 1, n_sgd_threads = 0,
                                   verbose = FALSE, ret_model = FALSE))
  }
  emb <- tryCatch(suppressWarnings(run("spectral")), error = function(e) NULL)
  if (is.null(emb)) emb <- run("random")
  emb
}

# Similarity profiles (0.2.0 method): row i holds s(i, j) for every clustered
# model j (s(i, i) = 1); UMAP embeds the rows with Euclidean distance.
.gc_embed_profiles <- function(pk, n, n_neighbors, p, min_dist, seed) {
  if (n <= p + 1L) return(matrix(0, n, p))
  S <- matrix(0, n, n)
  for (i in seq_len(n)) S[i, ] <- cl_sim_row_(pk, i)
  run <- function(init) {
    .gc_with_seed(seed, uwot::umap(S, metric = "euclidean", n_neighbors = min(n_neighbors, n - 1L),
                                   n_components = p, min_dist = min_dist, init = init,
                                   nn_method = if (n <= 4096L) "fnn" else "annoy",
                                   n_threads = 1, n_sgd_threads = 0,
                                   verbose = FALSE, ret_model = FALSE))
  }
  emb <- tryCatch(suppressWarnings(run("spectral")), error = function(e) NULL)
  if (is.null(emb)) emb <- run("random")
  emb
}

# Class-based scores ---------------------------------------------------------------

# 0/1 class-pair matrix (rows ids_r, columns ids_c; engine class ids, 0-based):
# MAS compatible (share a set) or identified with equal node set.
.gc_fpair <- function(engine, ids_r, ids_c, metric) {
  cl <- mvc_classes_(engine)
  if (metric == "identified") {
    ir <- cl$identified[ids_r + 1L]; ic <- cl$identified[ids_c + 1L]
    zr <- cl$z[ids_r + 1L]; zc <- cl$z[ids_c + 1L]
    return((outer(ir, ic, "&") & outer(zr, zc, "==")) * 1)
  }
  um <- unique(c(ids_r, ids_c))
  mas <- cl$mas[um + 1L]
  um_mas <- unique(mas)
  keys <- lapply(mvc_mas_(engine, um_mas), function(ss) vapply(ss, paste, "", collapse = ","))
  allk <- unique(unlist(keys))
  M <- matrix(0, length(um_mas), length(allk))
  for (i in seq_along(um_mas)) M[i, match(keys[[i]], allk)] <- 1
  Mr <- M[match(cl$mas[ids_r + 1L], um_mas), , drop = FALSE]
  Mc <- M[match(cl$mas[ids_c + 1L], um_mas), , drop = FALSE]
  (tcrossprod(Mr, Mc) > 0) * 1
}

.gc_degenerate_class <- function(d, score) {
  tab <- table(d$cls)
  u <- as.integer(names(tab)); cnt <- as.numeric(tab)
  n <- sum(cnt)
  tot <- 0; diagsum <- 0
  for (s in split(seq_along(u), ceiling(seq_along(u) / 1000))) {
    F <- .gc_fpair(d$engine, u[s], u, score)
    tot <- tot + sum(cnt[s] * (F %*% cnt))
    diagsum <- diagsum + sum(cnt[s] * F[cbind(seq_along(s), s)])
  }
  comp <- tot - diagsum
  comp == 0 || comp == n * (n - 1)
}

# Result assembly ---------------------------------------------------------------------

.gc_result <- function(d, lab, emb, pk, prior_row, diag, prior_model, nz,
                       score = "similarity", internal_threshold = 0.6, prior_threshold = 0.4) {
  n <- length(d$ids)
  cids <- sort(unique(lab[!is.na(lab)]))
  cname <- function(l) sprintf("Cluster_%02d", l)
  assignments <- data.frame(model_id = d$ids, cluster_id = ifelse(is.na(lab), NA_character_, cname(lab)),
                            stringsAsFactors = FALSE)
  class_id <- match(d$cls, unique(d$cls))
  smry <- data.frame(cluster_id = character(), model_count = integer(), internal_compatibility = numeric(),
                     n_classes = integer(), top_class_share = numeric(), stringsAsFactors = FALSE)
  crow <- list(); brow <- list(); srow <- list()
  contrast <- data.frame(cluster_id = character(), model_count = integer(), internal_compatibility = numeric(),
                         prior_compatibility = numeric(), prior_distance = numeric(), label = character(),
                         stringsAsFactors = FALSE)
  contrast$representative_models <- I(list())
  by_class <- data.frame(cluster_id = character(), class_id = integer(), n = integer(),
                         stringsAsFactors = FALSE)
  prior_srow <- NULL
  if (!is.null(prior_row) && score == "similarity" && length(cids)) prior_srow <- cl_sim_row_(pk, prior_row)

  for (l in cids) {
    rows <- which(!is.na(lab) & lab == l)
    m <- length(rows)
    cls <- d$cls[rows]
    tab <- table(class_id[rows])
    # within-cluster scores and per-model centrality
    if (score == "similarity") {
      ss <- cl_sim_subset_(pk, rows)
      internal <- if (m > 1L) ss$sum / (m * (m - 1)) else 0
      cent <- if (m > 1L) ss$rowsum / (m - 1) else rep(0, m)
    } else {
      u <- unique(cls); cnt <- as.numeric(table(factor(cls, levels = u)))
      F <- .gc_fpair(d$engine, u, u, score)
      Fn <- as.numeric(F %*% cnt)
      internal <- if (m > 1L) (sum(cnt * Fn) - sum(cnt * diag(F))) / (m * (m - 1)) else 0
      ci <- match(cls, u)
      cent <- if (m > 1L) (Fn[ci] - diag(F)[ci]) / (m - 1) else rep(0, m)
    }
    internal <- round(internal, 6)
    srow[[length(srow) + 1L]] <- data.frame(cluster_id = cname(l), model_count = m,
                                            internal_compatibility = internal, n_classes = length(tab),
                                            top_class_share = max(tab) / m, stringsAsFactors = FALSE)
    brow[[length(brow) + 1L]] <- data.frame(cluster_id = cname(l), class_id = as.integer(names(tab)),
                                            n = as.integer(tab), stringsAsFactors = FALSE)
    if (!is.null(prior_row)) {
      others <- rows[rows != prior_row]
      if (length(others)) {
        if (score == "similarity") {
          pc <- mean(prior_srow[others])
        } else {
          pcl <- d$cls[prior_row]
          u2 <- unique(c(cls, pcl)); F2 <- .gc_fpair(d$engine, pcl, u2, score)
          pc <- mean(F2[1L, match(d$cls[others], u2)])
        }
      } else pc <- 0
      pc <- round(pc, 6)
      lbl <- if (internal < internal_threshold) "fragmented" else if (pc < prior_threshold) "ghost" else "mainstream"
      rep3 <- if (m <= 3L) sort(d$ids[rows]) else {
        o <- order(-round(cent, 12), d$ids[rows])
        d$ids[rows][o[1:3]]
      }
      cr <- data.frame(cluster_id = cname(l), model_count = m, internal_compatibility = internal,
                       prior_compatibility = pc, prior_distance = round(1 - pc, 6), label = lbl,
                       stringsAsFactors = FALSE)
      cr$representative_models <- I(list(rep3))
      crow[[length(crow) + 1L]] <- cr
    }
  }
  if (length(srow)) smry <- do.call(rbind, srow)
  if (length(brow)) by_class <- do.call(rbind, brow)
  if (length(crow)) contrast <- do.call(rbind, crow)
  smry$model_count <- as.integer(smry$model_count)
  smry$n_classes <- as.integer(smry$n_classes)
  contrast$model_count <- as.integer(contrast$model_count)
  ghosts <- contrast[contrast$label == "ghost", , drop = FALSE]
  rownames(ghosts) <- NULL
  diag$cluster_count <- length(cids)
  diag$noise_count <- sum(is.na(lab))
  structure(list(cluster_assignments = assignments, cluster_summaries = smry, ghost_clusters = ghosts,
                 cluster_contrast = contrast, embedding_2d = nz(emb), cluster_by_class = by_class,
                 diagnostics = diag, prior_model_id = prior_model),
            class = c("theory_clusters", "list"))
}

#' @export
print.theory_clusters <- function(x, ...) {
  dg <- x$diagnostics
  cat("<theory_clusters> ", dg$cluster_count, " cluster", if (dg$cluster_count != 1) "s", ", ",
      dg$noise_count, " noise model", if (dg$noise_count != 1) "s", " (",
      format(dg$n_clustered, big.mark = ",", scientific = FALSE), " clustered of ",
      format(dg$n_models, big.mark = ",", scientific = FALSE), " models)\n", sep = "")
  if (!is.null(dg$eps) && is.finite(dg$eps)) {
    cat("  DBSCAN eps = ", format(signif(dg$eps, 4)),
        if (identical(dg$eps_source, "knee")) " (data-driven: knee of the k-NN distance curve)" else " (user)",
        ", minPts = ", dg$parameters$min_samples,
        if (!is.null(dg$representation)) paste0("; UMAP on ", dg$representation), "\n", sep = "")
  }
  if (!is.na(dg$reason)) cat("  no clusters: ", dg$reason, "\n", sep = "")
  ct <- x$cluster_contrast
  if (is.data.frame(ct) && nrow(ct)) {
    cat("  prior model: ", x$prior_model_id, "\n", sep = "")
    lab <- table(ct$label)
    cat("  labels: ", paste(names(lab), as.integer(lab), sep = " = ", collapse = ", "), "\n", sep = "")
    out <- ct[order(-ct$model_count), c("cluster_id", "model_count", "internal_compatibility",
                                         "prior_compatibility", "label")]
    print(utils::head(out, 10L), row.names = FALSE)
  } else if (is.data.frame(x$cluster_summaries) && nrow(x$cluster_summaries)) {
    print(utils::head(x$cluster_summaries, 10L), row.names = FALSE)
  }
  invisible(x)
}
