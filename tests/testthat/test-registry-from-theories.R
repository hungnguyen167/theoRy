test_that("agreed edges are required, disputed allowed, unclaimed absent", {
  th <- list(
    common_cause = c("Z -> X", "Z -> Y"),
    mediation    = c("X -> M", "M -> Y", "Z -> Y")
  )
  expect_no_warning(
    reg <- registry_from_theories(th, nodes = c("Z", "X", "M", "Y"),
                                  timing = 1:4, exposure = "X", outcome = "Y"))
  sup <- attr(reg, "edge_support")
  rule <- stats::setNames(sup$rule, paste(sup$source, sup$target))
  expect_equal(unname(rule[c("Z Y", "Z X", "X M", "M Y")]),
               c("require", "allow", "allow", "allow"))

  edges <- reg[reg$type == "edge", ]
  expect_setequal(paste(edges$source, edges$target),
                  c("Z X", "X M", "X Y", "M Y", "Z Y"))
  fixed <- stats::setNames(edges$fixed_status, paste(edges$source, edges$target))
  expect_equal(unname(fixed[c("X Y", "Z Y")]), c("causal", "causal"))

  mv <- build_multiverse(reg, edge_statuses = c("causal", "non-causal"))
  expect_equal(mv$n_models, 2^3)
  expect_equal(nrow(attr(reg, "theories")), 5L)
})

test_that("silent = 'open' treats unmentioned edges as no claim", {
  th <- list(
    a = c("Z -> X", "Z -> Y"),
    b = data.frame(source = c("X", "M", "Z"), target = c("M", "Y", "X"),
                   status = c("causal", "causal", "non-causal"))
  )
  reg <- registry_from_theories(th, nodes = c("Z", "X", "M", "Y"),
                                timing = 1:4, exposure = "X", outcome = "Y",
                                silent = "open")
  sup <- attr(reg, "edge_support")
  rule <- stats::setNames(sup$rule, paste(sup$source, sup$target))
  # Z -> X is asserted by a and explicitly denied by b: disputed.
  expect_equal(rule[["Z X"]], "allow")
  # Z -> Y, X -> M and M -> Y are asserted by one theory and not mentioned by
  # the other, which makes no claim under "open": they stay open.
  expect_equal(unname(rule[c("Z Y", "X M", "M Y")]), rep("allow", 3))
  # an edge every theory asserts is fixed
  reg2 <- registry_from_theories(list(a = c("Z -> Y"), b = c("Z -> Y", "X -> M")),
                                 nodes = c("Z", "X", "M", "Y"), timing = 1:4,
                                 exposure = "X", outcome = "Y", silent = "open")
  sup2 <- attr(reg2, "edge_support")
  rule2 <- stats::setNames(sup2$rule, paste(sup2$source, sup2$target))
  expect_equal(unname(rule2[c("Z Y", "X M")]), c("require", "allow"))
})

test_that("silent = 'open': a reverse claim denies the edge", {
  th <- list(a = c("A -> B", "B -> C"), b = c("B -> A", "B -> C"))
  reg <- registry_from_theories(th, nodes = c("A", "B", "C"), timing = 1:3,
                                exposure = "A", outcome = "C",
                                silent = "open", respect_timing = FALSE)
  sup <- attr(reg, "edge_support")
  rule <- stats::setNames(sup$rule, paste(sup$source, sup$target))
  expect_equal(rule[["A B"]], "allow")
  expect_equal(rule[["B A"]], "allow")
  expect_equal(rule[["B C"]], "require")
  # the default reading has the same result here
  expect_no_warning(
    registry_from_theories(th, nodes = c("A", "B", "C"), timing = 1:3,
                           exposure = "A", outcome = "C", silent = "open",
                           respect_timing = FALSE))
})

test_that("a theory that denies the focal edge triggers a warning naming it", {
  th <- list(direct = c("X -> Y", "Z -> X"),
             explicit = data.frame(source = c("X", "Z"), target = c("Y", "X"),
                                   status = c("non-causal", "causal")))
  expect_warning(
    reg <- registry_from_theories(th, nodes = c("Z", "X", "Y"), timing = 1:3,
                                  exposure = "X", outcome = "Y"),
    "'explicit' denies the focal edge X -> Y")
  expect_no_warning(
    registry_from_theories(th[1], nodes = c("Z", "X", "Y"), timing = 1:3,
                           exposure = "X", outcome = "Y"))
  expect_equal(reg$fixed_status[reg$type == "edge" & reg$source == "X" & reg$target == "Y"], "causal")
  # a reverse claim under silent = "open" is a denial of the focal edge
  th2 <- list(rev = c("Y -> X"), other = c("X -> Y"))
  expect_warning(
    registry_from_theories(th2, nodes = c("X", "Y"), timing = 1:2,
                           exposure = "X", outcome = "Y", silent = "open",
                           respect_timing = FALSE),
    "'rev' denies the focal edge")
})

test_that("nothing disputed gives one model, not every time-valid edge", {
  th <- list(only = c("Z -> X", "Z -> Y"))
  expect_no_warning(
    reg <- registry_from_theories(th, nodes = c("Z", "X", "M", "Y"),
                                  timing = 1:4, exposure = "X", outcome = "Y"))
  mv <- build_multiverse(reg)
  expect_equal(mv$n_models, 1)
  expect_equal(sum(reg$type == "edge"), 3L)
})

test_that("theory timing becomes timing options", {
  th <- list(
    early = list(edges = c("C -> X", "C -> Y"), timing = c(C = 1)),
    late  = list(edges = c("X -> C", "C -> Y"), timing = c(C = 3))
  )
  expect_no_warning(
    reg <- registry_from_theories(th, nodes = c("C", "X", "Y"),
                                  timing = c(3, 2, 4),
                                  exposure = "X", outcome = "Y"))
  expect_equal(attr(reg, "timing_options")$C, c(1L, 3L))
  mv <- build_multiverse(reg, edge_statuses = c("causal", "non-causal"))
  # C at 1: C -> X free (2 models); C at 3: X -> C free (2 models).
  expect_equal(mv$n_models, 4)
})

test_that("a required edge that cannot be ordered in time is an error", {
  th <- list(a = c("A -> B", "B -> Y"), b = c("A -> B"))
  expect_error(
    registry_from_theories(th, nodes = c("A", "B", "X", "Y"),
                           timing = c(1, 1, 2, 3),
                           exposure = "X", outcome = "Y"),
    "cannot be ordered in time.*A -> B"
  )
})

test_that("bad input is rejected", {
  nodes <- c("Z", "X", "Y")
  expect_error(registry_from_theories(list(), nodes = nodes, timing = 1:3,
                                      exposure = "X", outcome = "Y"),
               "non-empty list")
  expect_error(registry_from_theories(list(a = "Z => X"), nodes = nodes,
                                      timing = 1:3, exposure = "X",
                                      outcome = "Y"),
               "A -> B")
  expect_error(registry_from_theories(list(a = "Q -> X"), nodes = nodes,
                                      timing = 1:3, exposure = "X",
                                      outcome = "Y"),
               "unknown node")
  expect_error(registry_from_theories(list(a = c("Z -> X", "Z -> X")),
                                      nodes = nodes, timing = 1:3,
                                      exposure = "X", outcome = "Y"),
               "more than once")
  expect_error(registry_from_theories(list(a = "Z -> X"), nodes = nodes,
                                      timing = 1:3, exposure = "X",
                                      outcome = "Y",
                                      constraints = data.frame()),
               "cannot be passed")
  expect_error(registry_from_theories(list(a = "Z -> X", a = "Z -> Y"),
                                      nodes = nodes, timing = 1:3,
                                      exposure = "X", outcome = "Y"),
               "unique")
})
