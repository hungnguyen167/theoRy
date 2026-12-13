# Symbolic mode (Phase 4; src/mv_symbolic.cpp, R/mv_symbolic.R, docs/internal/0312-phase4-report.md):
# exact class counts and exact crux without listing the models, against the exact native engine
# on everything small enough to enumerate. THEORY_LONG_TESTS=true runs the long version (300 lemma
# multiverses, 150 random multiverses, benchmark registries up to k = 10, statistical checks at scale).

skip_if_not_installed("dagitty")

.LONG <- identical(Sys.getenv("THEORY_LONG_TESTS"), "true")

.SY_PAIRS <- c("dyads_improved", "dyads_worsened", "dyads_improved_causal", "dyads_improved_non_causal",
               "dyads_worsened_causal", "dyads_worsened_non_causal")
.SY_SIM <- c("delta_u", "delta_u_causal", "delta_u_non_causal", "baseline_compatibility",
             "post_compatibility_causal", "post_compatibility_non_causal",
             "compatibility_change_causal", "compatibility_change_non_causal",
             "delta_u_joint", "delta_u_joint_raw")

# same rows and columns; every field equal (causal metrics exactly, similarity up to float noise);
# similarity pair counts are NA in symbolic mode (0 where nothing changes)
.sy_same_crux <- function(sym, ex, metric, info = "") {
  expect_identical(names(sym), names(ex), info = info)
  expect_equal(nrow(sym), nrow(ex), info = info)
  if (!nrow(ex)) return(invisible())
  for (f in names(ex)) {
    if (metric == "similarity" && f %in% .SY_PAIRS) {
      # NA where the pairs would have to be counted (feasible, changed models); equal (0) elsewhere
      expect_true(all(is.na(sym[[f]]) | sym[[f]] == ex[[f]]), info = paste(info, f, "NA"))
      next
    }
    tol <- if (metric == "similarity" && f %in% .SY_SIM) 1e-9 else 0
    expect_equal(sym[[f]], ex[[f]], tolerance = tol, info = paste(info, f))
    expect_identical(is.na(sym[[f]]), is.na(ex[[f]]), info = paste(info, f, "NA"))
  }
  us <- attr(sym, "unrounded"); ue <- attr(ex, "unrounded")
  expect_identical(names(us), names(ue))
  for (f in names(ue)) {
    expect_equal(us[[f]], ue[[f]], tolerance = if (metric == "similarity") 1e-9 else 0,
                 info = paste(info, "unrounded", f))
  }
  invisible()
}

# class table sorted by profile key
.sy_classes <- function(p) {
  cl <- p$classes[, .(mas_key, identified, z_key, n)]
  cl[order(mas_key, identified, z_key)]
}

# Everything: class counts, compatibility, crux (both modes, three metrics), joint Delta U.
.sy_compare <- function(mvx, mvs, tag, joint = 2L, crux = TRUE) {
  px <- .profile_models(mvx); ps <- .profile_models(mvs)
  cx <- .sy_classes(px); cs <- .sy_classes(ps)
  expect_identical(cs$mas_key, cx$mas_key, info = tag)
  expect_identical(cs$identified, cx$identified, info = tag)
  expect_identical(cs$z_key, cx$z_key, info = tag)
  expect_equal(cs$n, cx$n, tolerance = 0, info = tag)
  expect_identical(sum(as.numeric(ps$classes$n_exact)), as.numeric(.mv_n(mvx)), info = tag)
  ce <- .compatibility(mvx, px); cy <- .compatibility(mvs)
  expect_equal(cy$compatible_dyads, ce$compatible_dyads, tolerance = 0, info = tag)
  expect_equal(cy$rate, ce$rate, tolerance = if (.mv_n(mvx) > 1e5) 1e-12 else 1e-12, info = tag)
  expect_equal(cy$n_dyads, ce$n_dyads, info = tag)
  expect_identical(cy$method, rep("symbolic", nrow(cy)))
  n <- 0L
  if (crux) {
    for (mode in c("marginal", "global")) for (metric in c("mas", "identified", "similarity")) {
      for (k in seq_len(joint)) {
        inf <- paste(tag, mode, metric, "set", k)
        ex <- suppressWarnings(.find_crux(mvx, mode, metric, set_size = k, profiles = px))
        sy <- suppressWarnings(.find_crux(mvs, mode, metric, set_size = k))
        .sy_same_crux(sy, ex, metric, inf)
        n <- n + 1L
      }
    }
  }
  invisible(n)
}

.sy_json_registry <- function(f) {
  d <- jsonlite::fromJSON(f, simplifyVector = FALSE)
  reg <- as.data.frame(rbindlist(lapply(d$registry, function(r) lapply(r, function(x) if (is.null(x)) NA else x)),
                                 fill = TRUE))
  attr(reg, "timing_options") <- lapply(d$timing, unlist)
  if (length(d$optional_nodes)) attr(reg, "optional_nodes") <- unlist(d$optional_nodes)
  attr(reg, "exposure") <- d$exposure; attr(reg, "outcome") <- d$outcome
  reg
}

.sy_pair <- function(reg, el = c("causal", "unknown", "non-causal"), bl = c("present", "absent")) {
  list(x = build_multiverse(reg, el, bl, representation = "product", max_models = 1e8),
       s = build_multiverse(reg, el, bl, mode = "symbolic"))
}

# ---------------------------------------------------------------------------------------------
test_that("relevance lemma: class(m) == class(canon(m)) for every closure code (enumeration)", {
  nseed <- if (.LONG) 300L else 12L
  tot <- c(n_codes = 0, n_class_mismatch = 0, n_canon_mismatch = 0, n_sym_mismatch = 0, n_ref = 0,
           n_not_idempotent = 0, n_changed = 0)
  for (sd in seq_len(nseed)) {
    r <- random_registry(sd, max_models = if (.LONG) 800 else 300)
    mv <- build_multiverse(r$registry, r$edge_statuses, r$bidirected_statuses, representation = "product")
    res <- .sym_check_lemma(mv, n_ref = 100L)
    tot <- tot + unlist(res)[names(tot)]
  }
  message(sprintf("LEMMA seeds=%d codes=%d changed-by-canon=%d class mismatches=%d canon mismatches=%d (ref %d) sym mismatches=%d",
                  nseed, tot[["n_codes"]], tot[["n_changed"]], tot[["n_class_mismatch"]],
                  tot[["n_canon_mismatch"]], tot[["n_ref"]], tot[["n_sym_mismatch"]]))
  expect_gt(tot[["n_codes"]], if (.LONG) 1e5 else 5000)
  expect_gt(tot[["n_changed"]], 0)
  expect_equal(tot[["n_class_mismatch"]], 0)
  expect_equal(tot[["n_canon_mismatch"]], 0)
  expect_equal(tot[["n_sym_mismatch"]], 0)
  expect_equal(tot[["n_not_idempotent"]], 0)
})

# The refined relevance rule is about bidirected edges and edges out of X and Y: a stress variant of the lemma
# with 3-5 extra bidirected edges (also incident to X and Y) on top of random_registry().
test_that("relevance lemma with many bidirected edges (X, Y arrows, live and dead components)", {
  nseed <- if (.LONG) 300L else 15L
  tot <- c(n_codes = 0, n_class_mismatch = 0, n_canon_mismatch = 0, n_sym_mismatch = 0, n_ref = 0,
           n_not_idempotent = 0, n_changed = 0)
  nused <- 0L
  for (sd in seq_len(nseed)) {
    r <- random_registry(1000L + sd, max_models = 150)
    reg <- r$registry
    nodes <- reg$source[reg$type == "node"]
    have <- paste(reg$source, reg$target)[reg$type == "edge" & reg$direction == "<->"]
    set.seed(sd)
    cb <- t(utils::combn(nodes, 2))
    cb <- cb[!(paste(cb[, 1], cb[, 2]) %in% have), , drop = FALSE]
    add <- cb[sample.int(nrow(cb), min(nrow(cb), sample(3:5, 1))), , drop = FALSE]
    nn <- nrow(reg)
    new <- data.frame(comp_id = sprintf("C%04d", nn + seq_len(nrow(add))), type = "edge",
                      source = add[, 1], target = add[, 2], direction = "<->", fixed_status = NA_character_,
                      stringsAsFactors = FALSE)
    reg2 <- rbind(reg, new)
    for (a in c("exposure", "outcome", "timing_options", "node_timing", "optional_nodes")) attr(reg2, a) <- attr(reg, a)
    mv <- tryCatch(build_multiverse(reg2, r$edge_statuses, r$bidirected_statuses, representation = "product"),
                   error = function(e) NULL)
    if (is.null(mv)) next
    res <- .sym_check_lemma(mv, n_ref = 100L, max_closure = 2e5)
    tot <- tot + unlist(res)[names(tot)]
    nused <- nused + 1L
  }
  message(sprintf("LEMMA-BI multiverses=%d codes=%d changed=%d class mismatches=%d canon mismatches=%d sym mismatches=%d",
                  nused, tot[["n_codes"]], tot[["n_changed"]], tot[["n_class_mismatch"]],
                  tot[["n_canon_mismatch"]], tot[["n_sym_mismatch"]]))
  expect_gt(tot[["n_codes"]], if (.LONG) 1e5 else 1000)
  expect_equal(tot[["n_class_mismatch"]], 0)
  expect_equal(tot[["n_canon_mismatch"]], 0)
  expect_equal(tot[["n_sym_mismatch"]], 0)
  expect_equal(tot[["n_not_idempotent"]], 0)
})

# Hand-made registry: X (t1), Y (t3), late covariates W1..W4 (t5, after Y), directed edges `de` (from, to) and
# bidirected edges `bi`; X -> Y fixed causal.
.sy_late_registry <- function(de, bi = NULL) {
  nodes <- c("X", "Y", paste0("W", 1:4))
  ne <- nrow(de) + 1L + (if (is.null(bi)) 0L else nrow(bi))
  reg <- data.frame(
    comp_id = sprintf("C%04d", seq_len(length(nodes) + ne)), type = c(rep("node", length(nodes)), rep("edge", ne)),
    source = c(nodes, "X", de$from, if (!is.null(bi)) bi[, 1]),
    target = c(rep(NA_character_, length(nodes)), "Y", de$to, if (!is.null(bi)) bi[, 2]),
    direction = c(rep(NA_character_, length(nodes)), rep("->", nrow(de) + 1L), if (!is.null(bi)) rep("<->", nrow(bi))),
    fixed_status = c(rep(NA_character_, length(nodes)), "causal", rep(NA_character_, ne - 1L)),
    stringsAsFactors = FALSE)
  attr(reg, "exposure") <- "X"; attr(reg, "outcome") <- "Y"
  attr(reg, "node_timing") <- c(X = 1L, Y = 3L, W1 = 5L, W2 = 5L, W3 = 5L, W4 = 5L)
  reg
}

test_that("refined relevance: edges out of X / bidirected edges collapse unless a collider path can form", {
  # X -> Wi and W1 <-> W2: nobody sends an arrowhead from Y, no component is live: everything collapses
  de <- data.frame(from = rep("X", 4), to = paste0("W", 1:4), stringsAsFactors = FALSE)
  bi <- rbind(c("W1", "W2"), c("W3", "W4"))
  p1 <- .sy_pair(.sy_late_registry(de, bi))
  expect_equal(p1$s$cache$run$terminals, 1)
  .sy_compare(p1$x, p1$s, "late covariates, X arrows only", joint = 1L)
  # add Y -> W1: component {W1, W2} is live (X -> W2, Y -> W1), {W3, W4} is not
  de2 <- rbind(de, data.frame(from = "Y", to = "W1", stringsAsFactors = FALSE))
  p2 <- .sy_pair(.sy_late_registry(de2, bi))
  expect_gt(p2$s$cache$run$terminals, 1)
  expect_lt(p2$s$cache$run$terminals, 3^6 * 2^2)   # {W3, W4} edges (X -> W3, X -> W4, W3 <-> W4) still collapse
  .sy_compare(p2$x, p2$s, "late covariates, live component", joint = 1L)
})

test_that("symbolic == exact native on the product parity fixtures (Simulation 2, Table 1)", {
  skip_if_not_installed("jsonlite")
  fxdir <- testthat::test_path("fixtures", "parity")
  nz <- function(v) if (is.null(v)) NA else v
  dfx <- function(lst) rbindlist(lapply(lst, function(r) lapply(r, nz)), fill = TRUE)
  for (nm in c("sim2", "table1")) {
    fx <- jsonlite::fromJSON(file.path(fxdir, paste0(nm, ".json")), simplifyVector = FALSE)
    rec <- dfx(fx$records); reg <- as.data.frame(dfx(fx$registry))
    nodes <- reg[reg$type == "node", ]
    tim <- lapply(nodes$comp_id, function(cid) sort(unique(na.omit(rec$timing[rec$comp_id == cid & rec$status == "present"]))))
    names(tim) <- nodes$source
    attr(reg, "exposure") <- fx$exposure; attr(reg, "outcome") <- fx$outcome
    attr(reg, "timing_options") <- tim
    attr(reg, "node_timing") <- unlist(tim[lengths(tim) == 1])
    # the fixture is the full product of the registry: same model set
    mv0 <- new_multiverse(as.data.frame(dfx(fx$registry)), rec, fx$exposure, fx$outcome)
    pr <- .sy_pair(reg)
    mvx <- build_multiverse(reg, edge_statuses = .three_statuses, representation = "explicit")
    sig <- function(mv) sort(vapply(seq_len(.mv_n(mv)), function(i) .spec_sig(.mv_spec(mv, i)), ""))
    expect_identical(sig(mvx), sig(mv0), info = nm)
    .sy_compare(pr$x, pr$s, nm, joint = 3L)
  }
})

test_that("symbolic == exact native on benchmark registries (sparse, dense, mixed)", {
  skip_on_cran()
  dir <- testthat::test_path("..", "..", "data-raw", "benchmarks", "registries")
  skip_if_not(dir.exists(dir))
  skip_if_not_installed("jsonlite")
  ks <- if (.LONG) 1:10 else c(1, 3, 5, 7)
  for (fam in c("sparse", "dense", "mixed")) for (k in ks) {
    reg <- .sy_json_registry(file.path(dir, sprintf("%s_k%02d.json", fam, k)))
    pr <- .sy_pair(reg)
    .sy_compare(pr$x, pr$s, sprintf("%s_k%02d", fam, k), joint = if (k <= 5) 2L else 1L)
  }
})

test_that("symbolic == exact native on random product multiverses", {
  skip_on_cran()
  nseed <- if (.LONG) 150L else 25L
  n_cmp <- 0L; n_mv <- 0L
  for (sd in seq_len(nseed)) {
    r <- random_registry(1000L + sd)
    pr <- .sy_pair(r$registry, r$edge_statuses, r$bidirected_statuses)
    if (.mv_n(pr$x) < 2) next
    n_mv <- n_mv + 1L
    n_cmp <- n_cmp + .sy_compare(pr$x, pr$s, paste("seed", 1000L + sd), joint = 2L)
  }
  message(sprintf("RANDOM product multiverses compared: %d (crux tables: %d)", n_mv, n_cmp))
  expect_gte(n_mv, if (.LONG) 100L else 18L)
})

test_that("exact 128-bit counts, user status lists, errors", {
  # k free edges among nodes after Y (irrelevant: they cannot reach X or Y) plus three relevant ones
  big <- function(k) {
    nodes <- c("W1", "W2", "X", "Y", paste0("M", 1:12))
    tm <- c(1L, 2L, 3L, 4L, 5:16); names(tm) <- nodes
    mm <- t(utils::combn(paste0("M", 1:12), 2))[seq_len(k), , drop = FALSE]
    e <- rbind(data.frame(source = "X", target = "Y", dir = "->", fixed = TRUE),
               data.frame(source = c("W1", "W2", "W1"), target = c("X", "Y", "W2"), dir = "->", fixed = FALSE),
               data.frame(source = mm[, 1], target = mm[, 2], dir = "->", fixed = FALSE))
    reg <- data.frame(
      comp_id = sprintf("C%04d", seq_len(length(nodes) + nrow(e))),
      type = c(rep("node", length(nodes)), rep("edge", nrow(e))),
      source = c(nodes, e$source), target = c(rep(NA, length(nodes)), e$target),
      direction = c(rep(NA, length(nodes)), e$dir),
      fixed_status = c(rep(NA, length(nodes)), ifelse(e$fixed, "causal", NA)), stringsAsFactors = FALSE)
    attr(reg, "exposure") <- "X"; attr(reg, "outcome") <- "Y"
    attr(reg, "timing_options") <- lapply(tm, as.integer)
    attr(reg, "node_timing") <- tm
    reg
  }
  mv <- build_multiverse(big(47), edge_statuses = .three_statuses, mode = "symbolic")   # 3^50 > 2^64 models (47 + 3 free edges)
  expect_identical(mv$n_models_exact, "717897987691852588770249")
  ps <- .profile_models(mv)
  # the exact class counts add up to N, as decimal strings (no floating-point addition)
  tot <- Reduce(function(a, b) {
    a <- rev(as.integer(strsplit(a, "")[[1]])); b <- rev(as.integer(strsplit(b, "")[[1]]))
    n <- max(length(a), length(b)); a <- c(a, rep(0L, n - length(a))); b <- c(b, rep(0L, n - length(b)))
    s <- a + b; carry <- 0L
    for (i in seq_len(n)) { s[i] <- s[i] + carry; carry <- s[i] %/% 10L; s[i] <- s[i] %% 10L }
    if (carry) s <- c(s, carry)
    paste(rev(s), collapse = "")
  }, ps$classes$n_exact)
  expect_identical(tot, mv$n_models_exact)
  cp <- .compatibility(mv)
  expect_true(all(cp$rate >= 0 & cp$rate <= 1))
  expect_error(.mv_exclude(mv, 1), "symbolic")
  expect_error(.mv_sample(mv, 10), "symbolic")
  expect_error(.find_crux(mv, "marginal", "mas", backend = "r"), "native")
  # user status lists are weights of 0 / 1
  f6 <- testthat::test_path("..", "..", "data-raw", "benchmarks", "registries", "mixed_k06.json")
  skip_if_not(file.exists(f6))
  reg <- .sy_json_registry(f6)
  for (el in list(c("causal", "unknown"), c("causal", "non-causal"), "causal", c("unknown", "causal", "non-causal"))) {
    pr <- .sy_pair(reg, el, c("present", "absent"))
    .sy_compare(pr$x, pr$s, paste(el, collapse = "/"), joint = 2L)
  }
})

test_that("bidirected-only and degenerate multiverses", {
  # one free edge only: X -> Y fixed, W -> Y free
  reg <- data.frame(comp_id = sprintf("C%04d", 1:5), type = c("node", "node", "node", "edge", "edge"),
                    source = c("X", "Y", "W", "X", "W"), target = c(NA, NA, NA, "Y", "Y"),
                    direction = c(NA, NA, NA, "->", "->"), fixed_status = c(NA, NA, NA, "causal", NA),
                    stringsAsFactors = FALSE)
  attr(reg, "exposure") <- "X"; attr(reg, "outcome") <- "Y"
  attr(reg, "timing_options") <- list(X = 2L, Y = 4L, W = 1L)
  attr(reg, "node_timing") <- c(X = 2L, Y = 4L, W = 1L)
  pr <- .sy_pair(reg)
  .sy_compare(pr$x, pr$s, "tiny", joint = 1L)
  expect_identical(pr$s$n_models_exact, "3")
})

test_that("statistical check at scale: sampled estimates cover the symbolic exact values", {
  skip_if_not(.LONG)
  dir <- testthat::test_path("..", "..", "data-raw", "benchmarks", "registries_large")
  skip_if_not(dir.exists(dir))
  skip_if_not_installed("jsonlite")
  for (nm in c("sparse_k19_r1", "sparse_k21_r1", "mixed_k20_r1")) {
    f <- file.path(dir, paste0(nm, ".json"))
    if (!file.exists(f)) next
    reg <- .sy_json_registry(f)
    mvs <- build_multiverse(reg, edge_statuses = .three_statuses, mode = "symbolic")
    mvp <- build_multiverse(reg, edge_statuses = .three_statuses, mode = "sampled", n_sample = 3000, seed = 7)
    cs <- .compatibility(mvs, metrics = c("mas", "identified", "similarity")); cp <- .compatibility(mvp, metrics = c("mas", "identified", "similarity"))
    for (m in cs$metric) {
      a <- cs[metric == m]; b <- cp[metric == m]
      expect_true(abs(a$rate - b$rate) <= 4 * max(b$se, 1e-4), info = paste(nm, m, a$rate, b$rate, b$se))
    }
  }
})
