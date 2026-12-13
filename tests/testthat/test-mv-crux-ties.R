# Crux: default mode, marginal-needs-unknown error, tied ranks, synergy.
# All multiverses state edge_statuses explicitly.

st3 <- c("causal", "unknown", "non-causal")
st2 <- c("causal", "non-causal")
reg4 <- build_component_registry(nodes = c("Z", "X", "M", "Y"), timing = 1:4,
                                 exposure = "X", outcome = "Y")

test_that("find_crux defaults to global mode", {
  mv <- build_multiverse(reg4, edge_statuses = st3)
  expect_identical(find_crux(mv, metric = "mas")$crux_mode[1], "global")
  expect_identical(find_crux(mv, metric = "mas", mode = "marginal")$crux_mode[1], "marginal")
})

test_that("marginal mode errors without unknown edges (all modes)", {
  mv <- build_multiverse(reg4, edge_statuses = st2)
  expect_error(find_crux(mv, mode = "marginal"), "mode = \"global\"")
  expect_error(find_crux(mv, mode = "marginal", set_size = 2), "unknown")
  expect_s3_class(find_crux(mv, mode = "global"), "theory_crux")
  ms <- build_multiverse(reg4, edge_statuses = st2, mode = "sampled", n_sample = 20, seed = 1)
  expect_error(find_crux(ms, mode = "marginal"), "unknown")
  msy <- build_multiverse(reg4, edge_statuses = st2, mode = "symbolic")
  expect_error(find_crux(msy, mode = "marginal"), "unknown")
  expect_error(analyze_theory(reg4, edge_statuses = st2, crux_mode = "marginal"), "unknown")
  expect_s3_class(analyze_theory(reg4, edge_statuses = st2)$crux, "theory_crux")
})

test_that("joint crux ranks by joint gain, then synergy; ties share the minimum rank", {
  r <- find_crux(asta_table1, metric = "mas", set_size = 2, mode = "global")
  expect_equal(nrow(r), 3L)
  expect_equal(r$delta_u_joint, rep(0.901961, 3), tolerance = 1e-6)
  # equal joint gain: ranked by synergy instead, so no tie remains
  expect_identical(r$components, c("C0007;C0010", "C0009;C0010", "C0007;C0009"))
  expect_equal(r$synergy, c(0.568628, 0.450981, 0.313726), tolerance = 1e-6)
  expect_identical(r$rank, 1:3)
  expect_false(any(r$tied))
  # identified: every pair has joint gain 0 and synergy 0, a true three-way tie
  i <- find_crux(asta_table1, metric = "identified", set_size = 2)
  expect_identical(i$rank, c(1L, 1L, 1L))
  expect_true(all(i$tied))
  expect_identical(i$components, sort(i$components))   # deterministic order in ties

  mv <- build_multiverse(reg4, edge_statuses = st3)
  m <- find_crux(mv, metric = "mas", mode = "marginal")
  tp <- m[round(delta_u, 4) == 0.0475]
  expect_equal(nrow(tp), 2L)
  expect_setequal(paste(tp$source, tp$target), c("Z M", "M Y"))
  expect_true(all(tp$tied))
  expect_identical(tp$rank, rep(tp$rank[1], 2L))
  expect_identical(m$rank, as.integer(rank(-m$delta_u, ties.method = "min")))
  expect_identical(m$tied, duplicated(m$delta_u) | duplicated(m$delta_u, fromLast = TRUE))
  expect_output(print(m), "=")
  expect_s3_class(plot_crux_ranking(m), "ggplot")
})

test_that("ties in sampled and symbolic mode", {
  for (m in c("sampled", "symbolic")) {
    mv <- build_multiverse(reg4, edge_statuses = st3, mode = m, n_sample = 30, seed = 2)
    r <- find_crux(mv, metric = "mas", mode = "global")
    expect_true(all(c("rank", "tied") %in% names(r)))
    expect_identical(r$rank, as.integer(rank(-r$delta_u, ties.method = "min")))
  }
})

test_that("synergy is joint minus the sum of the single-edge delta U", {
  chk <- function(mv, metric, mode, k = 2L) {
    s <- find_crux(mv, metric = metric, mode = mode)
    j <- find_crux(mv, metric = metric, mode = mode, set_size = k)
    expect_true("synergy" %in% names(j))
    for (i in seq_len(nrow(j))) {
      ids <- strsplit(j$components[i], ";")[[1]]
      expect_equal(j$synergy[i], round(j$delta_u_joint[i] - sum(s[match(ids, component_id), delta_u]), 6))
      # the printed individual_delta_u column gives the same numbers
      ind <- strsplit(strsplit(j$individual_delta_u[i], ";")[[1]], "=")
      expect_equal(sum(as.numeric(vapply(ind, `[`, "", 2))), sum(s[match(ids, component_id), delta_u]))
    }
    expect_true(all(j$synergy >= -k - 1e-9 & j$synergy <= 1 + 1e-9))
    j
  }
  j <- chk(asta_table1, "mas", "global")
  expect_equal(j$synergy[j$components == "C0007;C0009"], round(0.901961 - 0.352941 - 0.235294, 6),
               tolerance = 1e-5)
  mv3 <- build_multiverse(reg4, edge_statuses = st3)
  chk(mv3, "similarity", "global")
  chk(mv3, "mas", "marginal")
  chk(build_multiverse(reg4, edge_statuses = st3, mode = "symbolic"), "mas", "global")
  chk(build_multiverse(reg4, edge_statuses = st2), "identified", "global", k = 3L)
})

test_that("synergy: hand-checked 3-node case", {
  # X -> M -> Y, no confounders. Edge X->Y is the only edge on which models can
  # differ in the MAS/identification; with two statuses the joint gain over two
  # edges equals the sum of what each achieves when they act on disjoint pairs.
  reg <- build_component_registry(c("X", "M", "Y"), timing = 1:3, exposure = "X", outcome = "Y")
  mv <- build_multiverse(reg, edge_statuses = st2)
  s <- find_crux(mv, metric = "similarity", mode = "global")
  j <- find_crux(mv, metric = "similarity", mode = "global", set_size = 2)
  ids <- strsplit(j$components[1], ";")[[1]]
  expect_equal(j$synergy[1], round(j$delta_u_joint[1] - sum(s[match(ids, component_id), delta_u]), 6))
  # fixing all free edges makes every model equal: joint gain = 1 - baseline
  jall <- find_crux(mv, metric = "similarity", mode = "global", set_size = nrow(s))
  expect_equal(jall$delta_u_joint[1], round(1 - jall$baseline_compatibility[1], 6), tolerance = 1e-5)
})
