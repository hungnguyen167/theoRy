# C++ engine (src/mv_engine.cpp) against the Phase 2 R backend.

skip_if_not_installed("dagitty")

.eng_fx <- function(name) {
  jsonlite::fromJSON(testthat::test_path("fixtures", "parity", paste0(name, ".json")),
                     simplifyVector = FALSE)
}
.eng_df <- function(lst) {
  rbindlist(lapply(lst, function(r) lapply(r, function(v) if (is.null(v)) NA else v)), fill = TRUE)
}

# Random registry with optional nodes, timing options, bidirected edges.
.eng_registry <- function(seed, max_models = 700) {
  set.seed(seed)
  m <- sample(1:3, 1)
  nodes <- c("X", paste0("W", seq_len(m)), "Y")
  tx <- sample(1:2, 1); ty <- sample(3:4, 1)
  opts <- list(X = tx, Y = ty)
  for (w in nodes[2:(m + 1)]) opts[[w]] <- sort(sample(1:4, sample(1:2, 1)))
  opts <- opts[nodes]
  opt <- nodes[2:(m + 1)][runif(m) < 0.4]
  pairs <- expand.grid(from = nodes, to = nodes, stringsAsFactors = FALSE)
  pairs <- pairs[pairs$from != pairs$to & !(pairs$from == "X" & pairs$to == "Y") &
                   !(pairs$from == "Y") & !(pairs$to == "X"), ]
  dir <- pairs[runif(nrow(pairs)) < 0.5, ]
  bipairs <- t(combn(nodes, 2))
  bi <- bipairs[runif(nrow(bipairs)) < 0.25, , drop = FALSE]
  repeat {
    reg <- data.frame(
      comp_id = sprintf("C%04d", seq_len(length(nodes) + 1L + nrow(dir) + nrow(bi))),
      type = c(rep("node", length(nodes)), rep("edge", 1L + nrow(dir) + nrow(bi))),
      source = c(nodes, "X", dir$from, bi[, 1]),
      target = c(rep(NA, length(nodes)), "Y", dir$to, bi[, 2]),
      direction = c(rep(NA, length(nodes)), rep("->", 1L + nrow(dir)), rep("<->", nrow(bi))),
      fixed_status = c(rep(NA, length(nodes)), "causal", rep(NA, nrow(dir) + nrow(bi))),
      stringsAsFactors = FALSE)
    attr(reg, "timing_options") <- opts
    attr(reg, "node_timing") <- unlist(opts[lengths(opts) == 1L])
    attr(reg, "optional_nodes") <- opt
    attr(reg, "exposure") <- "X"; attr(reg, "outcome") <- "Y"
    tot <- .mv_block_plan(reg, c("causal", "unknown", "non-causal"), c("present", "absent"))$total
    if (tot <= max_models) return(reg)
    if (nrow(bi) > 0 && runif(1) < 0.5) bi <- bi[-1, , drop = FALSE]
    else if (nrow(dir) > 0) dir <- dir[-sample(nrow(dir), 1), , drop = FALSE]
    else return(reg)
  }
}

.eng_compare <- function(mv, tag = "") {
  pn <- .profile_models(mv)
  pr <- .profile_models(mv, backend = "r")
  expect_equal(pn$models$model_id, pr$models$model_id, info = tag)
  expect_equal(pn$models$mas_key, pr$models$mas_key, info = tag)
  expect_equal(pn$models$identified, pr$models$identified, info = tag)
  expect_equal(pn$models$z_key, pr$models$z_key, info = tag)
  expect_equal(pn$models$profile_id, pr$models$profile_id, info = tag)
  expect_equal(pn$n_auxiliary, pr$n_auxiliary, info = tag)
  expect_equal(sum(pn$classes$n), length(mv$model_ids), info = tag)
  cn <- .compatibility(mv, pn)
  cr <- .compatibility(mv, pr, backend = "r")
  expect_equal(cn$compatible_dyads, cr$compatible_dyads, info = tag)
  expect_equal(cn$n_dyads, cr$n_dyads, info = tag)
  expect_lt(abs(cn$similarity_sum[1] - cr$similarity_sum[1]), 1e-9, label = tag)
  invisible(abs(cn$similarity_sum[1] - cr$similarity_sum[1]))
}

test_that("native == r on the parity fixtures", {
  skip_if_not_installed("jsonlite")
  for (nm in c("table1", "sim1a", "sim1b", "sim2", "sim3")) {
    fx <- .eng_fx(nm)
    mv <- new_multiverse(.eng_df(fx$registry), .eng_df(fx$records), fx$exposure, fx$outcome)
    .eng_compare(mv, nm)
  }
})

test_that("native == r on 200 random multiverses (with exclusions)", {
  skip_on_cran()
  for (seed in 1:200) .eng_compare(random_multiverse(seed), paste("seed", seed))
})

test_that("native == r on generated product multiverses (timing, optional nodes, bidirected, status lists)", {
  skip_on_cran()
  lists <- list(c("causal", "unknown", "non-causal"), c("causal", "unknown"), c("causal", "non-causal"),
                c("non-causal", "causal", "unknown"))
  mx <- 0
  for (seed in 1:60) {
    reg <- .eng_registry(seed)
    es <- lists[[1 + seed %% 4]]
    bs <- if (seed %% 5 == 0) "present" else c("present", "absent")
    mv <- build_multiverse(reg, edge_statuses = es, bidirected_statuses = bs)
    expect_identical(mv$kind, "product")
    mx <- max(mx, .eng_compare(mv, paste("seed", seed)))
    if (.mv_n(mv) > 6) {
      set.seed(seed)
      mv2 <- .mv_exclude(mv, sample(.mv_n(mv), max(1L, .mv_n(mv) %/% 4)))
      mx <- max(mx, .eng_compare(mv2, paste("excl seed", seed)))
      # as an explicit collection: same numbers
      mv3 <- mv2; mv3$kind <- "explicit"
      expect_equal(.profile_models(mv3)$models, .profile_models(mv2)$models)
      expect_equal(.compatibility(mv3, metrics = c("mas", "identified"))$compatible_dyads,
                   .compatibility(mv2, metrics = c("mas", "identified"))$compatible_dyads)
    }
  }
  message("max |native - r| similarity sum: ", format(mx))
})

test_that("build_multiverse keeps the Phase 2 model order and ids", {
  for (seed in 1:30) {
    reg <- .eng_registry(seed, 300)
    old <- new_multiverse(reg, .mv_expand_records(reg, edge_statuses = .three_statuses, max_models = 1e5), "X", "Y")
    for (rep in c("explicit", "auto", "product")) {
      mv <- build_multiverse(reg, edge_statuses = .three_statuses, representation = rep, max_models = 1e5,
                             materialize_limit = if (rep == "product") 0 else 1e5)
      if (rep == "product") {
        expect_null(mv$status)
        mv <- .mv_materialise(utils::modifyList(mv, list(edge_statuses = mv$edge_statuses)))
      }
      expect_identical(mv$model_ids, old$model_ids)
      expect_identical(unname(mv$present), unname(old$present))
      expect_identical(unname(mv$timing), unname(old$timing))
      expect_identical(unname(mv$status), unname(old$status))
    }
  }
  reg <- .eng_registry(3)
  expect_error(build_multiverse(reg, edge_statuses = .three_statuses, representation = "explicit", max_models = 2), "max_models")
  expect_equal(.mv_n(.mv_exclude(build_multiverse(reg, edge_statuses = .three_statuses), 1:2)), build_multiverse(reg, edge_statuses = .three_statuses)$n_models - 2)
})

test_that("closed form equals the exact streamed sum on random product multiverses", {
  mx <- 0
  lists <- list(c("causal", "unknown", "non-causal"), c("causal", "unknown"), c("causal", "non-causal"))
  for (seed in 101:160) {
    reg <- .eng_registry(seed, 500)
    mv <- build_multiverse(reg, edge_statuses = lists[[1 + seed %% 3]], materialize_limit = 0)
    e <- .mvc_new(mv)
    cl <- .mvc_sim_sum(mv, e, "closed"); ex <- .mvc_sim_sum(mv, e, "exact")
    mx <- max(mx, abs(cl - ex))
    expect_lt(abs(cl - ex), 1e-8 * max(1, as.numeric(ex)), label = paste("seed", seed))
    # and against the Phase 2 R similarity on the materialised object
    if (.mv_n(mv) <= 400) {
      mvm <- build_multiverse(reg, edge_statuses = lists[[1 + seed %% 3]])
      expect_lt(abs(similarity_sum(mvm) - cl), 1e-8 * max(1, cl))
    }
  }
  message("closed form vs exact: max abs diff ", format(mx))
  expect_lt(mx, 1e-6)
})

test_that("dense and hash strategies give identical classes; sim helpers agree", {
  for (seed in c(2, 5, 8, 13, 21, 34)) {
    reg <- .eng_registry(seed)
    mv <- build_multiverse(reg, edge_statuses = .three_statuses)
    pd <- .profile_models(mv, strategy = "dense")
    ph <- .profile_models(mv, strategy = "hash")
    expect_true(pd$stats$dense); expect_false(ph$stats$dense)
    expect_equal(pd$models, ph$models)
    expect_equal(pd$classes[, .(n, mas_key, identified, z_key)], ph$classes[, .(n, mas_key, identified, z_key)])
    expect_equal(pd$n_auxiliary, ph$n_auxiliary)
    # sibling lookup: class of a member via (block, code)
    mc <- mvc_member_codes_(pd$engine)
    k <- min(5L, length(mc$code))
    cc <- .mvc_profile(pd$engine, mc$block[seq_len(k)], mc$code[seq_len(k)])
    expect_equal(cc, mvc_class_of_(pd$engine)[seq_len(k)])
    # row sums and subset sums
    N <- .mv_n(mv)
    S <- similarity_matrix(mv)
    expect_lt(abs(mvc_sim_row_(pd$engine, mc$block[1], mc$code[1]) - sum(S[1, ])), 1e-9)
    rows <- sort(sample(N, min(N, 10L)))
    expect_lt(abs(mvc_sim_subset_(pd$engine, rows) - (sum(S[rows, rows]) - length(rows))), 1e-9)
    # decode / encode round trip
    st <- mvc_decode_(pd$engine, mc$block[1], mc$code[1])
    expect_equal(unname(st), unname(mv$status[1, ]))
    expect_equal(mvc_encode_(pd$engine, mc$block[1], st), mc$code[1])
  }
})
