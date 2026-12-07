# Core of the Phase 2 engine: multiverse object, profiles, compatibility,
# similarity, brute-force dyad table. Internal functions only.

skip_if_not_installed("dagitty")

small_mv_parts <- function() {
  .rmv_assemble(
    nodes = c("X1", "W", "Y"), time = c(X1 = 2L, W = 1L, Y = 3L),
    directed = data.frame(from = c("X1", "W", "W"), to = c("Y", "X1", "Y"),
                          fixed = c(TRUE, FALSE, FALSE)))
}

test_that("new_multiverse builds matrices and validates (spec 1.2)", {
  p <- small_mv_parts()
  mv <- new_multiverse(p$registry, p$records, "X1", "Y")
  expect_s3_class(mv, "theory_multiverse")
  expect_equal(length(mv$model_ids), 9L)
  expect_equal(dim(mv$status), c(9L, 3L))
  expect_equal(unname(mv$status[1, ]), c(1L, 1L, 1L))
  expect_equal(unname(mv$status[9, ]), c(1L, 2L, 2L))
  expect_equal(attr(mv, "n_normalised"), 0L)
  expect_output(print(mv), "theory_multiverse")

  # missing edge row for an applicable edge
  r <- p$records[!(p$records$model_id == "M0001" & p$records$comp_id == "C0005"), ]
  expect_error(new_multiverse(p$registry, r, "X1", "Y"), "missing status")
  # rule 1: fixed edge must be causal
  r <- p$records
  r$status[r$model_id == "M0002" & r$comp_id == "C0004"] <- "non-causal"
  expect_error(new_multiverse(p$registry, r, "X1", "Y"), "rule 1")
  # rule 2: causal edge against time (X1 at 2, W at 1: X1 -> W backwards)
  reg <- p$registry
  reg$source[reg$comp_id == "C0005"] <- "X1"; reg$target[reg$comp_id == "C0005"] <- "W"
  expect_error(new_multiverse(reg, p$records, "X1", "Y"), "rule 2")
  # rule 4: unknown edge against time is normalised to non-causal and counted
  r <- p$records
  r$status[r$comp_id == "C0005" & r$status == "causal"] <- "non-causal"
  mv2 <- new_multiverse(reg, r, "X1", "Y")
  expect_equal(attr(mv2, "n_normalised"), 3L)
  expect_false(any(mv2$status[, "C0005"] == 0L))
  # duplicates and bad exposure/outcome
  expect_error(new_multiverse(p$registry, rbind(p$records, p$records[1, ]), "X1", "Y"), "duplicate")
  expect_error(new_multiverse(p$registry, p$records, "X1", "X1"), "distinct")
})

test_that("new_multiverse validates names, exposure edge, times and duplicate edges", {
  p <- small_mv_parts()
  nm <- function(reg, from, to) { reg$source[reg$source == from] <- to; reg$target[reg$target %in% from] <- to; reg }
  for (bad in c("a b", "a,b", "a|b", "a{b", "a\"b", "1a", "_a", "a-b", "")) {
    expect_error(new_multiverse(nm(p$registry, "W", bad), p$records, "X1", "Y"),
                 "node names must match", info = bad)
  }
  expect_error(new_multiverse(nm(p$registry, "W", "a b"), p$records, "X1", "Y"), "'a b'", fixed = TRUE)
  expect_s3_class(new_multiverse(nm(p$registry, "W", "w_1.a"), p$records, "X1", "Y"), "theory_multiverse")
  # no fixed exposure -> outcome edge: absent, free, or wrong direction
  reg <- p$registry
  reg$fixed_status[reg$comp_id == "C0004"] <- NA
  expect_error(new_multiverse(reg, p$records, "X1", "Y"), "fixed directed edge exposure")
  reg <- p$registry[p$registry$comp_id != "C0004", ]
  rec <- p$records[p$records$comp_id != "C0004", ]
  expect_error(new_multiverse(reg, rec, "X1", "Y"), "fixed directed edge exposure")
  reg <- p$registry
  reg$source[reg$comp_id == "C0004"] <- "Y"; reg$target[reg$comp_id == "C0004"] <- "X1"
  expect_error(new_multiverse(reg, p$records, "X1", "Y"), "fixed directed edge exposure")
  # exposure time not before outcome time
  rec <- p$records
  rec$timing[rec$comp_id == "C0003"] <- 2L          # Y at the time of X1
  expect_error(new_multiverse(p$registry, rec, "X1", "Y"), "exposure time must be before outcome")
  rec$timing[rec$comp_id == "C0003"] <- 1L
  expect_error(new_multiverse(p$registry, rec, "X1", "Y"), "exposure time must be before outcome")
  # duplicate edges (directed, and bidirected in either order)
  reg <- rbind(p$registry, transform(p$registry[p$registry$comp_id == "C0005", ], comp_id = "C0099"))
  expect_error(new_multiverse(reg, p$records, "X1", "Y"), "duplicate edge")
  b1 <- data.frame(comp_id = c("B1", "B2"), type = "edge", source = c("W", "Y"), target = c("Y", "W"),
                   direction = "<->", fixed_status = NA_character_, stringsAsFactors = FALSE)
  reg <- rbind(p$registry, b1)
  rec <- rbind(p$records, data.frame(model_id = rep(unique(p$records$model_id), each = 2),
                                     comp_id = c("B1", "B2"), status = "present", timing = NA_integer_))
  expect_error(new_multiverse(reg, rec, "X1", "Y"), "duplicate edge")
  # a directed and a bidirected edge on the same pair are not duplicates
  reg <- rbind(p$registry, b1[1, ])
  rec <- rbind(p$records, data.frame(model_id = unique(p$records$model_id), comp_id = "B1",
                                     status = "present", timing = NA_integer_))
  expect_s3_class(new_multiverse(reg, rec, "X1", "Y"), "theory_multiverse")
})

test_that("cache keys are locale independent and collision free", {
  sg <- list(nodes = c("a", "B", "Y", "X"), from = c("B", "a"), to = c("a", "B"), dir = c("<->", "<->"))
  expect_equal(.c_gt(c("a", "B", "x", "x"), c("B", "a", "x", "y")), c(TRUE, FALSE, FALSE, FALSE))
  k <- .subgraph_key(sg, "X", "Y")
  expect_match(k, "B~a", fixed = TRUE)
  sp <- list(nodes = c("a", "B"), time = c(1L, 2L), from = "a", to = "B", dir = "<->", st = 1L)
  expect_match(.spec_sig(sp), "B~a=1", fixed = TRUE)
})

test_that("canonical MAS keys", {
  expect_equal(.set_key(c("b", "a")), "{a,b}")
  expect_equal(.set_key(character(0)), "{}")
  expect_equal(.mas_key(list()), "<none>")
  expect_equal(.mas_key(list(character(0))), "{}")
  expect_equal(.mas_key(list(c("b", "a"), "C", character(0))), "{C}|{a,b}|{}")
  expect_equal(.split_mas_key("{a,b}|{}"), c("{a,b}", "{}"))
  expect_equal(.split_mas_key("<none>"), character(0))
  expect_equal(.meet_mas(c("{a}|{b}", "{b}|{c}")), "{b}")
  expect_equal(.meet_mas(c("{a}", "{b}")), "<none>")
  expect_equal(.meet_mas(c("{a}|{}", "{}")), "{}")
})

test_that("identified flag follows the collider-path rule", {
  idf <- function(nodes, edges) {
    e <- if (length(edges)) do.call(rbind, lapply(edges, function(z) data.frame(from = z[1], to = z[2], dir = z[3])))
         else data.frame(from = character(), to = character(), dir = character())
    .collider_identified(nodes, e$from, e$to, e$dir, "X", "Y")
  }
  expect_true(idf(c("X", "Y"), list(c("X", "Y", "->"))))
  expect_false(idf(c("X", "Y"), list(c("X", "Y", "<->"))))          # no direct edge
  expect_false(idf(c("X", "Y"), list(c("X", "Y", "->"), c("X", "Y", "<->"))))
  expect_true(idf(c("X", "Y", "W"), list(c("X", "Y", "->"), c("W", "X", "->"), c("W", "Y", "->"))))
  expect_false(idf(c("X", "Y", "W"), list(c("X", "Y", "->"), c("X", "W", "->"), c("Y", "W", "->"))))  # X -> W <- Y
  expect_false(idf(c("X", "Y", "W"), list(c("X", "Y", "->"), c("X", "W", "->"), c("W", "Y", "<->"))))  # X -> W <-> Y
  expect_true(idf(c("X", "Y", "W"), list(c("X", "Y", "->"), c("W", "X", "->"), c("W", "Y", "<->"))))
  expect_false(idf(c("X", "Y", "W", "V"), list(c("X", "Y", "->"), c("X", "W", "->"),
                                               c("W", "V", "<->"), c("Y", "V", "->"))))  # X -> W <-> V <- Y
  expect_false(idf(c("X", "Y"), list()))
  # agrees with dseparated on X -> W <-> Y
  g <- dagitty::dagitty("dag { X Y W X -> W W <-> Y }")
  expect_false(dagitty::dseparated(g, "X", "Y", "W"))
})

test_that("MAS from dagitty and the profile of a resolved model", {
  cache <- new_profile_cache()
  sp <- .spec(c("X", "Y", "W"), c(2, 3, 1), data.frame(
    from = c("X", "W", "W"), to = c("Y", "X", "Y"), dir = "->", st = "causal"))
  r <- .profile_spec(sp, "X", "Y", cache)
  expect_equal(r$mas_key, "{W}")
  expect_true(r$identified)
  # same ancestral graph plus a descendant of Y: cache hit
  sp2 <- .spec(c("X", "Y", "W", "D"), c(2, 3, 1, 4), data.frame(
    from = c("X", "W", "W", "Y"), to = c("Y", "X", "Y", "D"), dir = "->", st = "causal"))
  r2 <- .profile_spec(sp2, "X", "Y", cache)
  expect_equal(r2$mas_key, "{W}")
  expect_equal(cache$n_dagitty_calls, 1L)
  expect_equal(cache$n_cache_hits, 1L)
})

test_that("partial-model recursion, including a time-blocked completion", {
  cache <- new_profile_cache()
  # W -> X unknown: {W} when causal, {} when not -> empty meet
  sp <- .spec(c("X", "Y", "W"), c(2, 3, 1), data.frame(
    from = c("X", "W", "W"), to = c("Y", "X", "Y"), dir = "->",
    st = c("causal", "unknown", "causal")))
  r <- .profile_spec(sp, "X", "Y", cache)
  expect_equal(r$mas_key, "<none>")
  expect_true(r$identified)
  expect_equal(length(r$leaves), 2L)
  # Y -> W unknown but tau(Y) = 3 > tau(W) = 1: causal branch invalid, so the
  # profile equals the one with Y -> W non-causal.
  spb <- .spec(c("X", "Y", "W"), c(2, 3, 1), data.frame(
    from = c("X", "W", "Y"), to = c("Y", "Y", "W"), dir = "->",
    st = c("causal", "causal", "unknown")))
  spn <- spb; spn$st[3] <- 2L
  rb <- .profile_spec(spb, "X", "Y", cache)
  rn <- .profile_spec(spn, "X", "Y", cache)
  expect_equal(rb$mas_key, rn$mas_key)
  expect_equal(rb$identified, rn$identified)
  expect_equal(length(rb$leaves), 1L)
  # X -> W unknown, Y -> W causal: the causal completion is not identified
  spc <- .spec(c("X", "Y", "W"), c(1, 2, 3), data.frame(
    from = c("X", "X", "Y"), to = c("Y", "W", "W"), dir = "->",
    st = c("causal", "unknown", "causal")))
  expect_false(.profile_spec(spc, "X", "Y", cache)$identified)
})

test_that("Table 1: 18 models, 30 / 306 MAS-compatible, 306 / 306 identified", {
  p <- .rmv_assemble(
    nodes = c("X1", "X2", "X3", "Y"), time = c(X1 = 2L, X2 = 2L, X3 = 1L, Y = 3L),
    directed = data.frame(from = c("X1", "X2", "X3", "X3", "X3"),
                          to = c("Y", "Y", "X2", "X1", "Y"),
                          fixed = c(TRUE, TRUE, TRUE, FALSE, FALSE)),
    bidirected = data.frame(from = "X1", to = "X2"))
  mv <- new_multiverse(p$registry, p$records, "X1", "Y")
  expect_equal(length(mv$model_ids), 18L)
  cm <- .compatibility(mv)
  expect_equal(cm$n_dyads, rep(306, 3))
  expect_equal(cm[metric == "mas"]$compatible_dyads, 30L)
  expect_equal(cm[metric == "identified"]$compatible_dyads, 306L)
  dt <- dyad_table(mv)
  expect_equal(sum(dt$mas_compatible), 30L)
  expect_equal(sum(dt$identified_compatible), 306L)
  expect_equal(cm[metric == "similarity"]$similarity_sum, sum(dt$similarity), tolerance = 1e-9)
  expect_equal(.profile_models(mv)$n_auxiliary, 0L)
})

test_that("similarity: timing claim, d term", {
  reg <- data.frame(comp_id = c("C1", "C2", "C3", "C4", "C5"),
                    type = c("node", "node", "node", "edge", "edge"),
                    source = c("X", "Y", "W", "W", "X"), target = c(NA, NA, NA, "Y", "Y"),
                    direction = c(NA, NA, NA, "->", "->"),
                    fixed_status = c(NA, NA, NA, NA, "causal"),
                    stringsAsFactors = FALSE)
  rec <- data.frame(model_id = c("A", "A", "A", "A", "A", "B", "B", "B"),
                    comp_id = c("C1", "C2", "C3", "C4", "C5", "C1", "C2", "C5"),
                    status = c("present", "present", "present", "unknown", "causal",
                               "present", "present", "causal"),
                    timing = c(2L, 3L, 1L, NA, NA, 2L, 3L, NA), stringsAsFactors = FALSE)
  mv <- new_multiverse(reg, rec, "X", "Y")
  S <- similarity_matrix(mv)
  # claims A: X@2, Y@3, W@1, X->Y (4); B: X@2, Y@3, X->Y (3); shared 3; union 4; d = 1
  expect_equal(S["A", "B"], 3 / 5)
  expect_equal(S["A", "A"], 1)
  # W present in B at a different time: two different claims (shared 3, same denominator as before)
  rec2 <- rbind(rec, data.frame(model_id = c("B", "B"), comp_id = c("C3", "C4"),
                                status = c("present", "unknown"), timing = c(2L, NA)))
  S2 <- similarity_matrix(new_multiverse(reg, rec2, "X", "Y"))
  expect_equal(S2["A", "B"], 3 / 5)
  # edge unknown in A, non-causal in B: resolved / unknown adds 1 to the union
  rec2$status[rec2$model_id == "B" & rec2$comp_id == "C4"] <- "non-causal"
  S3 <- similarity_matrix(new_multiverse(reg, rec2, "X", "Y"))
  expect_equal(S3["A", "B"], 3 / 6)
})

test_that("class route equals brute force on random multiverses", {
  skip_on_cran()
  n_ok <- 0L
  for (seed in 1:70) {
    mv <- random_multiverse(seed, exclude = seed %% 2 == 0)
    N <- length(mv$model_ids)
    if (N < 3L) next
    n_ok <- n_ok + 1L
    pr <- .profile_models(mv)
    cm <- .compatibility(mv, pr)
    dt <- dyad_table(mv)
    expect_equal(nrow(dt), N * (N - 1L), info = seed)
    expect_equal(cm[metric == "mas"]$compatible_dyads, sum(dt$mas_compatible), info = seed)
    expect_equal(cm[metric == "identified"]$compatible_dyads, sum(dt$identified_compatible), info = seed)
    expect_equal(cm[metric == "similarity"]$similarity_sum, sum(dt$similarity), tolerance = 1e-9, info = seed)
    if (seed %% 2 == 1) expect_equal(pr$n_auxiliary, 0L, info = seed)  # closed collections
    expect_true(all(dt$union >= dt$shared))
  }
  expect_gte(n_ok, 50L)
})

test_that("Prop. 5: dagitty on the full graph equals dagitty on the ancestral subgraph", {
  n_graphs <- 0L
  for (seed in 101:112) {
    mv <- random_multiverse(seed, exclude = FALSE)
    for (i in seq_along(mv$model_ids)) {
      sp <- .mv_spec(mv, i)
      sp$st[sp$st == 0L] <- 1L                       # maximal completion
      keep <- sp$st == 1L
      f <- sp$from[keep]; t <- sp$to[keep]; d <- sp$dir[keep]
      full <- .dagitty_mas_key(sp$nodes, f, t, d, "X1", "Y")
      sg <- .ancestral_subgraph(sp$nodes, f, t, d, "X1", "Y")
      expect_equal(.dagitty_mas_key(sg$nodes, sg$from, sg$to, sg$dir, "X1", "Y"), full,
                   info = paste(seed, i))
      n_graphs <- n_graphs + 1L
    }
  }
  expect_gt(n_graphs, 100L)
})
