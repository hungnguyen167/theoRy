test_that("broken_windows builds the documented multiverse", {
  bw <- broken_windows
  expect_named(bw$theories, c("broken_windows", "collective_efficacy",
                              "crime_first", "lead", "policing", "demography"))
  reg <- registry_from_theories(bw$theories, nodes = bw$nodes,
                                exposure = "Disorder", outcome = "Crime")
  sup <- attr(reg, "edge_support")
  expect_equal(sum(sup$rule == "require"), 12L)
  expect_equal(sum(sup$rule == "allow"), 11L)
  mv <- build_multiverse(reg, edge_statuses = c("causal", "non-causal"))
  expect_equal(length(mv), 1280L)
  expect_equal(as.vector(table(mv$timing[, "CollEff"])), c(256L, 1024L))
  pr <- profile_models(mv)
  expect_equal(nrow(pr$classes), 16L)
  base <- c("Disadv", "PriorCrime", "YouthShare")
  z <- mas_zones(mv, type = "valid", candidates = list(base), max_zones = 1)
  expect_equal(z$zones$n_new, 1152L)
})

test_that("measuring collective efficacy before disorder gives a set valid everywhere", {
  bw <- broken_windows
  dreg <- registry_from_theories(bw$design$theories, nodes = bw$design$nodes,
                                 exposure = "Disorder", outcome = "Crime")
  dmv <- build_multiverse(dreg, edge_statuses = c("causal", "non-causal"))
  expect_equal(length(dmv), 8192L)
  z <- mas_zones(dmv, type = "valid", max_zones = 1L,
                 candidates = list(c("Disadv", "PriorCrime", "YouthShare", "CollEff_pre")))
  expect_equal(z$zones$n_new, 8192L)
})
