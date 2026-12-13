# Pure-R build_component_registry(): no backend required.

test_that("build_component_registry returns the expected structure", {
  result <- build_component_registry(
    nodes = c("X", "Y"), timing = c(1, 2), exposure = "X", outcome = "Y"
  )
  expect_s3_class(result, "data.frame")
  expect_named(result, c("comp_id", "type", "source", "target", "direction",
                         "description", "fixed_status", "observed"))
  expect_equal(nrow(result), 3)
  expect_equal(result$comp_id, c("C0001", "C0002", "C0003"))
  expect_equal(result$description, c("X", "Y", "X -> Y"))
  expect_type(result$observed, "logical")
})

test_that("build_component_registry accepts data frame nodes input", {
  nodes_df <- data.frame(name = c("A", "B"), timing = c(1L, 2L),
                         stringsAsFactors = FALSE)
  result <- build_component_registry(nodes = nodes_df, exposure = "A",
                                     outcome = "B")
  expect_s3_class(result, "data.frame")
  expect_equal(result$comp_id, c("C0001", "C0002", "C0003"))
})

test_that("build_component_registry validates empty nodes locally", {
  expect_error(build_component_registry(nodes = character(0)),
               "At least one node is required")
})

test_that("build_component_registry rejects non-positive timing locally", {
  expect_error(
    build_component_registry(nodes = c("X", "Y"), timing = c(0, 2),
                             exposure = "X", outcome = "Y"),
    "values >= 1"
  )
  expect_error(
    build_component_registry(
      nodes = data.frame(name = c("X", "Y"), timing = c(-1, 2)),
      exposure = "X", outcome = "Y"),
    "values >= 1"
  )
  expect_error(
    build_component_registry(
      nodes = c("X", "Mediator", "Y"), timing = c(1, NA, 3),
      time_points = c(0, 1), exposure = "X", outcome = "Y"),
    "time_points.*values >= 1"
  )
  expect_error(
    build_component_registry(
      nodes = c("X", "Y"), timing = c(1, 2),
      timing_options = list(X = c(0, 1)), exposure = "X", outcome = "Y"),
    "timing_options.*values >= 1"
  )
})

test_that("build_component_registry rejects non-finite, fractional, and overflow timing", {
  for (bad in list(NaN, Inf, -Inf, 1.5, 2147483648)) {
    expect_error(
      build_component_registry(nodes = c("X", "Y"), timing = c(bad, 2),
                               exposure = "X", outcome = "Y"),
      "timing.*values >= 1"
    )
  }
  expect_error(
    build_component_registry(
      nodes = c("X", "Y"), timing = c(1, 2),
      time_points = c(1, 2147483648), exposure = "X", outcome = "Y"),
    "time_points.*values >= 1"
  )
  expect_error(
    build_component_registry(
      nodes = c("X", "Y"), timing = c(1, 2),
      timing_options = list(X = c(1, 2147483648)),
      exposure = "X", outcome = "Y"),
    "timing_options.*values >= 1"
  )
})

test_that("interactive registry input rejects non-positive timing", {
  answers <- c("X,Y", "X", "Y", "0")
  input <- function(prompt) {
    value <- answers[[1]]
    answers <<- answers[-1]
    value
  }
  expect_error(build_component_registry_interactive(input = input),
               "integers >= 1")
})

test_that("build_component_registry has no backend arguments", {
  expect_false("url" %in% names(formals(build_component_registry)))
  expect_false("url" %in% names(formals(build_component_registry_interactive)))
  expect_error(
    build_component_registry(nodes = c("X", "Y"), timing = c(1, 2),
                             exposure = "X", outcome = "Y",
                             url = "http://localhost:8000"),
    "unused argument"
  )
})

test_that("build_component_registry fixes and returns the focal path", {
  result <- build_component_registry(
    nodes = c("X", "Y"), timing = c(1, 2), exposure = "X", outcome = "Y"
  )
  expect_equal(result$fixed_status, c(NA_character_, NA_character_, "causal"))
  expect_equal(attr(result, "exposure"), "X")
  expect_equal(attr(result, "outcome"), "Y")
  expect_equal(attr(result, "node_timing"), c(X = 1L, Y = 2L))
  expect_equal(attr(result, "timing_options"), list(X = 1L, Y = 2L))
  expect_equal(attr(result, "time_points"), 1:2)
  expect_equal(attr(result, "optional_nodes"), character())
  expect_equal(attr(result, "constraints"),
               list(list(source = "X", target = "Y", direction = "->",
                         rule = "require")))
  expect_identical(rownames(result), c("1", "2", "3"))
})

test_that("build_component_registry rejects invalid focal specifications", {
  nodes <- c("X", "M", "Y")
  expect_error(build_component_registry(nodes, c(1, 2, 3)),
               "exposure and outcome must both be supplied")
  expect_error(build_component_registry(nodes, c(1, 2, 3), exposure = "X",
                                        outcome = "X"), "distinct")
  expect_error(build_component_registry(nodes, c(1, 2, 3), exposure = "X",
                                        outcome = "Z"), "names in nodes")
  expect_error(build_component_registry(nodes, c(3, 2, 1), exposure = "X",
                                        outcome = "Y"),
               "exposure must occur before outcome")
  expect_error(
    build_component_registry(nodes, c(1, 2, 3), exposure = "X", outcome = "Y",
                             constraints = list(list(source = "X", target = "Y",
                                                     direction = "->",
                                                     rule = "forbid"))),
    "cannot be forbidden"
  )
  expect_error(
    build_component_registry(c("X", "M", "Y"), c(1, NA, 3), exposure = "X",
                             outcome = "Y"),
    "time_points is required"
  )
  expect_error(
    build_component_registry(c("X", "X", "Y"), c(1, 2, 3), exposure = "X",
                             outcome = "Y"),
    "unique, non-empty"
  )
})

test_that("build_component_registry validates optional nodes and constraints", {
  args <- list(nodes = c("X", "M", "Y"), timing = c(1, 2, 3), exposure = "X",
               outcome = "Y")
  expect_error(do.call(build_component_registry,
                       c(args, list(optional_nodes = "Z"))), "unknown node")
  expect_error(do.call(build_component_registry,
                       c(args, list(optional_nodes = "X"))),
               "cannot contain exposure")
  expect_error(do.call(build_component_registry,
                       c(args, list(constraints = list(list(
                         source = "M", target = "M", rule = "allow"))))),
               "distinct known nodes")
  expect_error(do.call(build_component_registry,
                       c(args, list(constraints = list(
                         list(source = "X", target = "M", rule = "require"),
                         list(source = "X", target = "M", rule = "forbid"))))),
               "both required and forbidden")
  expect_error(do.call(build_component_registry,
                       c(args, list(constraints = list(
                         list(source = "M", target = "X", direction = "<->",
                              rule = "forbid"),
                         list(source = "X", target = "M", direction = "<->",
                              rule = "require"))))),
               "both required and forbidden")
})

test_that("interactive registry input delegates to the programmatic contract", {
  answers <- c(
    "X, Mediator, Y", "X", "Y", "1", "2,3", "4", "", "", "", "(Mediator,Y)",
    "Mediator", "yes"
  )
  input <- function(prompt) {
    value <- answers[[1]]
    answers <<- answers[-1]
    value
  }
  result <- suppressMessages(utils::capture.output(
    reg <- build_component_registry_interactive(input = input)
  ))
  expect_equal(attr(reg, "exposure"), "X")
  expect_equal(attr(reg, "outcome"), "Y")
  expect_equal(attr(reg, "timing_options")$Mediator, c(2L, 3L))
  expect_equal(attr(reg, "optional_nodes"), "Mediator")
  expect_equal(attr(reg, "constraints")[[1]]$direction, "<->")
  expect_equal(attr(reg, "constraints")[[1]]$rule, "allow")
  expect_true(any(reg$direction == "<->", na.rm = TRUE))
})

# --- parity with stored Python outputs --------------------------------------

registry_fixture_args <- function(inputs) {
  args <- list(exposure = inputs$exposure, outcome = inputs$outcome)
  nums <- function(x) vapply(x, function(v) if (is.null(v)) NA_real_ else v,
                             numeric(1))
  strs <- function(x) vapply(x, function(v) if (is.null(v)) NA_character_ else v,
                             character(1))
  if (is.list(inputs$nodes) && !is.null(inputs$nodes$name)) {
    args$nodes <- data.frame(
      name = unlist(inputs$nodes$name), timing = nums(inputs$nodes$timing),
      description = strs(inputs$nodes$description), stringsAsFactors = FALSE
    )
  } else {
    args$nodes <- unlist(inputs$nodes)
    if (!is.null(inputs$timing)) args$timing <- nums(inputs$timing)
    if (!is.null(inputs$descriptions)) args$descriptions <- strs(inputs$descriptions)
  }
  if (!is.null(inputs$respect_timing)) args$respect_timing <- inputs$respect_timing
  if (!is.null(inputs$time_points)) args$time_points <- nums(inputs$time_points)
  if (!is.null(inputs$optional_nodes)) args$optional_nodes <- unlist(inputs$optional_nodes)
  if (!is.null(inputs$timing_options)) {
    args$timing_options <- lapply(inputs$timing_options, nums)
  }
  if (!is.null(inputs$constraints)) args$constraints <- inputs$constraints
  # 0.2.0 `include_bidirectional` meant same-time pairs only; 0.3.0 means all
  # pairs, so the stored fixtures spell the old pairs out
  .with_legacy_bidirectional(args, inputs$include_bidirectional)
}

test_that("build_component_registry matches stored Python registries", {
  skip_if_not_installed("jsonlite")
  dir <- testthat::test_path("fixtures", "registry")
  files <- list.files(dir, pattern = "\\.json$", full.names = TRUE)
  expect_gte(length(files), 15L)
  for (f in files) {
    fx <- jsonlite::fromJSON(f, simplifyVector = FALSE)
    args <- registry_fixture_args(fx$inputs)
    if (!is.null(fx$expected$error)) {
      expect_error(do.call(build_component_registry, args),
                   info = fx$name)
      next
    }
    got <- do.call(build_component_registry, args)
    exp <- fx$expected
    col <- function(name, type) {
      vapply(exp, function(r) {
        v <- r[[name]]
        if (is.null(v)) as(NA, type) else v
      }, FUN.VALUE = vector(type, 1L))
    }
    expect_equal(nrow(got), length(exp), info = fx$name)
    expect_named(got, c("comp_id", "type", "source", "target", "direction",
                        "description", "fixed_status", "observed"),
                 info = fx$name)
    for (cn in c("comp_id", "type", "source", "target", "direction",
                 "description", "fixed_status")) {
      expect_identical(got[[cn]], col(cn, "character"), info = paste(fx$name, cn))
    }
    expect_identical(got$observed, col("observed", "logical"), info = fx$name)
    expect_identical(attr(got, "exposure"), fx$inputs$exposure)
    expect_identical(attr(got, "outcome"), fx$inputs$outcome)
  }
})

test_that("build_component_registry output feeds build_multiverse()", {
  reg <- build_component_registry(
    nodes = c("X", "M", "Y"), timing = c(1, 2, 3), exposure = "X", outcome = "Y"
  )
  mv <- theoRy:::build_multiverse(reg)
  expect_false(is.null(mv))
})
