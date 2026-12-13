# Native crux (class counts, C++) against the Phase 2 reference (backend = "r"),
# column by column. The R backend is itself checked against brute force
# (test-mv-crux.R) and Python (test-mv-parity.R, which now runs the native
# default; this file adds native == r on the same fixtures).

skip_if_not_installed("dagitty")
.LONG <- identical(Sys.getenv("THEORY_LONG_TESTS"), "true")

.SIM_APPROX <- c("delta_u", "delta_u_causal", "delta_u_non_causal", "baseline_compatibility",
                 "post_compatibility_causal", "post_compatibility_non_causal",
                 "compatibility_change_causal", "compatibility_change_non_causal",
                 "delta_u_joint", "delta_u_joint_raw")

# Same rows, same columns; counts equal exactly; for similarity the compatibility
# columns only up to float noise (the native sums are summed in another order).
.expect_same_crux <- function(nat, ref, metric, info = "") {
  expect_identical(names(nat), names(ref), info = info)
  expect_equal(nrow(nat), nrow(ref), info = info)
  if (!nrow(ref)) return(invisible())
  for (f in names(ref)) {
    tol <- if (metric == "similarity" && f %in% .SIM_APPROX) 1e-9 else 0
    expect_equal(nat[[f]], ref[[f]], tolerance = tol, info = paste(info, f))
    expect_identical(is.na(nat[[f]]), is.na(ref[[f]]), info = paste(info, f, "NA"))
  }
  un <- attr(nat, "unrounded"); ur <- attr(ref, "unrounded")
  expect_identical(names(un), names(ur))
  for (f in names(ur)) {
    expect_equal(un[[f]], ur[[f]], tolerance = if (metric == "similarity") 1e-9 else 0,
                 info = paste(info, "unrounded", f))
  }
  invisible()
}

.cx_compare <- function(mv, tag, sets = 1L, metrics = c("mas", "identified", "similarity"),
                        profiles = NULL, ...) {
  n <- 0L
  for (mode in c("marginal", "global")) for (metric in metrics) for (k in sets) {
    inf <- paste(tag, mode, metric, "k =", k)
    args <- list(mv, mode, metric, set_size = k, ...)
    ref <- suppressWarnings(do.call(.find_crux, c(args, backend = "r")))
    nat <- suppressWarnings(do.call(.find_crux, c(args, backend = "native", list(profiles = profiles))))
    .expect_same_crux(nat, ref, metric, inf)
    n <- n + nrow(ref)
  }
  n
}

# --- product multiverses with optional nodes, timing options, bidirected edges ---
.cx_registry <- function(seed) {
  set.seed(seed)
  pick <- function(x) x[sample.int(length(x), 1L)]
  nw <- pick(1:2)
  nodes <- c("X1", paste0("W", seq_len(nw)), "Y")
  opts <- list(X1 = 2L, Y = if (runif(1) < 0.5) 3L else c(3L, 4L))
  for (w in setdiff(nodes, c("X1", "Y"))) opts[[w]] <- if (runif(1) < 0.7) sort(sample(1:4, 2L)) else pick(1:4)
  opts <- opts[nodes]
  others <- setdiff(nodes, c("X1", "Y"))
  optional <- others[runif(length(others)) < 0.5]
  pairs <- expand.grid(from = nodes, to = nodes, stringsAsFactors = FALSE)
  pairs <- pairs[pairs$from != pairs$to & !(pairs$from == "X1" & pairs$to == "Y") & pairs$from != "Y", ,
                 drop = FALSE]
  pairs <- pairs[sample.int(nrow(pairs), min(nrow(pairs), pick(3:5))), , drop = FALSE]
  directed <- rbind(data.frame(from = "X1", to = "Y", fixed = TRUE),
                    data.frame(from = pairs$from, to = pairs$to, fixed = FALSE))
  nb <- pick(0:2)
  bidirected <- if (nb) {
    cb <- t(utils::combn(nodes, 2L))
    cb <- cb[sample.int(nrow(cb), min(nb, nrow(cb))), , drop = FALSE]
    data.frame(from = cb[, 1], to = cb[, 2], stringsAsFactors = FALSE)
  } else data.frame(from = character(), to = character())
  nn <- length(nodes); nd <- nrow(directed); nbd <- nrow(bidirected)
  reg <- data.frame(
    comp_id = sprintf("C%04d", seq_len(nn + nd + nbd)),
    type = c(rep("node", nn), rep("edge", nd + nbd)),
    source = c(nodes, directed$from, bidirected$from),
    target = c(rep(NA_character_, nn), directed$to, bidirected$to),
    direction = c(rep(NA_character_, nn), rep("->", nd), rep("<->", nbd)),
    fixed_status = c(rep(NA_character_, nn), ifelse(directed$fixed, "causal", NA_character_),
                     rep(NA_character_, nbd)),
    stringsAsFactors = FALSE)
  attr(reg, "node_timing") <- unlist(opts[lengths(opts) == 1L])
  attr(reg, "timing_options") <- opts
  if (length(optional)) attr(reg, "optional_nodes") <- optional
  attr(reg, "exposure") <- "X1"
  attr(reg, "outcome") <- "Y"
  reg
}

.cx_product <- function(seed, max_models = 400) {
  reg <- .cx_registry(seed)
  lists <- list(c("causal", "unknown", "non-causal"), c("causal", "unknown"),
                c("unknown", "causal"), c("causal", "non-causal"), c("non-causal", "unknown", "causal"),
                "causal")
  set.seed(1000 + seed)
  es <- lists[[sample.int(length(lists), 1L)]]
  if (seed %% 5 == 0) es <- lists[[1]]
  bs <- if (seed %% 4 == 0) "present" else c("present", "absent")
  for (i in 1:20) {
    mv <- tryCatch(build_multiverse(reg, edge_statuses = es, bidirected_statuses = bs,
                                    representation = "auto", max_models = 1e6), error = function(e) NULL)
    if (!is.null(mv) && .mv_n(mv) <= max_models) break
    # too many models: drop a free directed edge
    free <- which(reg$type == "edge" & reg$direction == "->" & is.na(reg$fixed_status))
    if (!length(free)) break
    reg <- reg[-free[length(free)], ]
    reg$comp_id <- sprintf("C%04d", seq_len(nrow(reg)))
    mv <- NULL
  }
  if (is.null(mv) || .mv_n(mv) > max_models) return(NULL)
  if (seed %% 3 == 0 && .mv_n(mv) > 6) {
    N <- .mv_n(mv)
    mv <- .mv_exclude(mv, sample.int(N, max(1L, floor(N * runif(1, 0.05, 0.4)))))
  }
  mv
}

test_that("native crux equals the R reference on the parity fixtures", {
  skip_if_not_installed("jsonlite")
  fxdir <- testthat::test_path("fixtures", "parity")
  nz <- function(v) if (is.null(v)) NA else v
  load_fx <- function(name) {
    fx <- jsonlite::fromJSON(file.path(fxdir, paste0(name, ".json")), simplifyVector = FALSE)
    df <- function(l) rbindlist(lapply(l, function(r) lapply(r, nz)), fill = TRUE)
    new_multiverse(df(fx$registry), df(fx$records), fx$exposure, fx$outcome)
  }
  total <- 0L
  for (name in c("table1", if (identical(Sys.getenv("NOT_CRAN"), "true")) "sim2", if (.LONG) c("sim1a", "sim1b", "sim3"))) {
    mv <- load_fx(name)
    pr <- .profile_models(mv)
    ks <- if (name %in% c("table1", "sim2")) 1:2 else 1L
    total <- total + .cx_compare(mv, name, sets = ks, profiles = pr)
  }
  expect_gt(total, if (identical(Sys.getenv("NOT_CRAN"), "true")) 50L else 15L)
})

test_that("native crux equals the R reference on random multiverses (with exclusions)", {
  skip_on_cran()
  total <- 0L; n_mv <- 0L
  for (seed in seq_len(if (.LONG) 110L else 25L)) {
    mv <- random_multiverse(seed, max_models = 36L)
    if (.mv_n(mv) < 3L) next
    n_mv <- n_mv + 1L
    total <- total + .cx_compare(mv, paste("random", seed), sets = if (seed <= 14) 1:2 else 1L)
  }
  expect_gte(n_mv, if (.LONG) 100L else 20L)
  expect_gt(total, if (.LONG) 500L else 80L)
})

test_that("native crux equals the R reference on product multiverses", {
  skip_on_cran()
  total <- 0L; n_mv <- 0L; n_pruned <- 0L; n_aux <- 0L; n_bi <- 0L
  for (seed in seq_len(if (.LONG) 60L else 30L)) {
    mv <- .cx_product(seed)
    if (is.null(mv) || .mv_n(mv) < 3L) next
    n_mv <- n_mv + 1L
    n_bi <- n_bi + any(mv$edges$direction == "<->")
    total <- total + .cx_compare(mv, paste("product", seed), sets = if (seed <= 10) 1:2 else 1L)
    g <- .find_crux(mv, "global", "mas")
    n_pruned <- n_pruned + sum(g$models_pruned_causal > 0)
    n_aux <- n_aux + sum(g$n_auxiliary > 0)
  }
  message(sprintf("product generator: %d multiverses, %d rows, %d pruning rows, %d auxiliary rows, %d with bidirected edges",
                  n_mv, total, n_pruned, n_aux, n_bi))
  expect_gte(n_mv, if (.LONG) 40L else 15L)
  expect_gt(n_pruned, 0L)
  expect_gt(n_aux, 0L)
  expect_gt(n_bi, 0L)
})

test_that("similarity: closed form and exact pair sums agree; limits give NA counts", {
  checked <- 0L
  for (seed in 1:25) {
    mv <- .cx_product(seed, 200)
    if (is.null(mv) || length(mv$excluded) || .mv_n(mv) < 3L) next
    for (mode in c("marginal", "global")) {
      a <- .find_crux(mv, mode, "similarity", sim_method = "closed")
      b <- .find_crux(mv, mode, "similarity", sim_method = "exact")
      .expect_same_crux(a, b, "similarity", paste(seed, mode))
      # above the exact limit: closed-form mean, NA pair counts
      lim <- .find_crux(mv, mode, "similarity", sim_method = "closed", exact_limit = 1)
      expect_equal(lim$delta_u_causal, a$delta_u_causal, tolerance = 1e-12)
      expect_true(all(is.na(lim$dyads_improved_causal[lim$feasible_causal])))
      expect_true(all(is.na(lim$dyads_worsened_non_causal[lim$feasible_non_causal])))
      checked <- checked + nrow(a)
    }
  }
  expect_gt(checked, 50L)
  mv <- random_multiverse(3, max_models = 30L, exclude = TRUE)
  expect_error(.find_crux(mv, "global", "similarity", exact_limit = 2), "exceeds the limit")
})

test_that("dyad counts are doubles in both backends, also in the typed empty result", {
  mv <- random_multiverse(5, max_models = 30L, exclude = FALSE)
  nat <- .find_crux(mv, "global", "mas")
  ref <- .find_crux(mv, "global", "mas", backend = "r")
  cols <- c("dyads_improved", "dyads_worsened", "dyads_improved_causal", "dyads_improved_non_causal",
            "dyads_worsened_causal", "dyads_worsened_non_causal")
  for (f in cols) {
    expect_type(nat[[f]], "double")
    expect_type(ref[[f]], "double")
  }
  p <- .rmv_assemble(nodes = c("X1", "W", "Y"), time = c(X1 = 1L, W = 1L, Y = 2L), optional = "W",
                     directed = data.frame(from = "X1", to = "Y", fixed = TRUE))
  none <- new_multiverse(p$registry, p$records, "X1", "Y")
  for (b in c("native", "r")) {
    e <- .find_crux(none, "marginal", "mas", backend = b)
    expect_equal(nrow(e), 0L)
    for (f in cols) expect_type(e[[f]], "double")
  }
  expect_identical(vapply(.find_crux(none, "marginal", "mas"), class, ""),
                   vapply(.find_crux(none, "marginal", "mas", backend = "r"), class, ""))
})

test_that("native crux works on unmaterialised product multiverses", {
  reg <- .cx_registry(7)
  mv <- build_multiverse(reg, edge_statuses = .three_statuses, representation = "product", max_models = 1e6)
  expect_null(mv$present)
  cr <- .find_crux(mv, "global", "mas")
  expect_gt(nrow(cr), 0L)
  full <- build_multiverse(reg, edge_statuses = .three_statuses, representation = "explicit", max_models = 1e6)
  expect_equal(cr, .find_crux(full, "global", "mas"), tolerance = 0)
  expect_error(.find_crux(mv, "global", "mas", backend = "r"), "model matrices")
})

test_that("pair_budget does not affect product collections (counts come from the closed form)", {
  mv <- .cx_product(2, 200)
  skip_if(is.null(mv))
  a <- .find_crux(mv, "global", "similarity")
  b <- .find_crux(mv, "global", "similarity", pair_budget = 0)
  expect_equal(b$delta_u_causal, a$delta_u_causal, tolerance = 1e-12)
  expect_equal(b$dyads_improved_causal, a$dyads_improved_causal)
  expect_false(anyNA(b$dyads_improved_causal[b$feasible_causal]))
})

test_that("native crux equals the R reference on a sparse confounded registry (k = 5)", {
  skip_on_cran()
  nodes <- c("W1", "W2", "X", "W3", "W4", "Y")
  tm <- stats::setNames(1:6, nodes)
  cand <- expand.grid(from = nodes, to = nodes, stringsAsFactors = FALSE)
  cand <- cand[tm[cand$from] < tm[cand$to] & !(cand$from == "X" & cand$to == "Y"), ]
  cand <- cand[order(!(cand$to %in% c("X", "Y") | cand$from == "X")), ][1:5, ]
  reg <- data.frame(
    comp_id = sprintf("C%04d", 1:12), type = c(rep("node", 6), rep("edge", 6)),
    source = c(nodes, "X", cand$from), target = c(rep(NA, 6), "Y", cand$to),
    direction = c(rep(NA, 6), rep("->", 6)),
    fixed_status = c(rep(NA, 6), "causal", rep(NA, 5)), stringsAsFactors = FALSE)
  attr(reg, "node_timing") <- tm; attr(reg, "timing_options") <- as.list(tm)
  attr(reg, "exposure") <- "X"; attr(reg, "outcome") <- "Y"
  mv <- build_multiverse(reg, edge_statuses = .three_statuses, representation = "auto")
  expect_equal(.mv_n(mv), 243)
  expect_gt(.cx_compare(mv, "confounded k5", sets = 1:2), 20L)
})
