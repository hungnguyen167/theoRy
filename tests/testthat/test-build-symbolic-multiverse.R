test_that("build_symbolic_multiverse rejects non-positive timing before HTTP", {
  expect_error(
    build_symbolic_multiverse(
      timing = c(X = 0, Y = 2), exposure = "X", outcome = "Y"
    ),
    "timing.*values >= 1"
  )

  expect_error(
    build_symbolic_multiverse(
      nodes = data.frame(
        name = c("X", "Y"), timing = c(1L, -1L),
        stringsAsFactors = FALSE
      ),
      exposure = "X", outcome = "Y"
    ),
    "nodes timing.*values >= 1"
  )

  expect_error(
    build_symbolic_multiverse(
      nodes = list(
        list(name = "X", timing = 1L),
        list(name = "Y", timing = 0L)
      ),
      exposure = "X", outcome = "Y"
    ),
    "nodes.*timing.*values >= 1"
  )
})

test_that("build_symbolic_multiverse rejects non-finite, fractional, and overflow timing", {
  bad_values <- list(NaN, Inf, -Inf, 1.5, 2147483648)
  for (bad in bad_values) {
    expect_error(
      build_symbolic_multiverse(
        timing = c(X = bad, Y = 2), exposure = "X", outcome = "Y"
      ),
      "timing.*values >= 1"
    )
  }
})

test_that("build_symbolic_multiverse forwards the request and returns the class", {
  captured <- NULL
  mock_body <- paste0(
    '{"status":"success","data":{',
    '"nodes":["X","Y","A"],',
    '"exposure":"X","outcome":"Y",',
    '"edge_count":2,',
    '"edge_variables":[',
    '{"source":"X","target":"Y","name":"e__X__Y"},',
    '{"source":"A","target":"Y","name":"e__A__Y"}]}}'
  )

  result <- httr2::with_mocked_responses(
    function(req) {
      captured <<- req
      httr2::response(
        status_code = 200L,
        headers = list("content-type" = "application/json"),
        body = charToRaw(mock_body)
      )
    },
    build_symbolic_multiverse(
      nodes = data.frame(
        name = c("X", "Y", "A"),
        timing = c(1L, 2L, 3L),
        stringsAsFactors = FALSE
      ),
      exposure = "X", outcome = "Y",
      url = "http://localhost:8000"
    )
  )

  body <- captured$body$data
  expect_match(captured$url, "symbolic/universe$")
  expect_identical(body$exposure, "X")
  expect_identical(body$outcome, "Y")
  expect_identical(body$mode, "full")
  expect_equal(vapply(body$nodes, `[[`, character(1), "name"), c("X", "Y", "A"))
  expect_equal(vapply(body$nodes, `[[`, numeric(1), "timing"), c(1, 2, 3))
  expect_s3_class(result, "theory_symbolic_multiverse")
  expect_equal(result$edge_count, 2)
  expect_length(result$edge_variables, 2)
})
