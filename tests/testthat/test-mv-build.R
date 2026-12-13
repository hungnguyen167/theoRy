# Parity of R/mv_build.R with the Python expander (fixtures written by
# docs/internal/phase2/expand_reference.py) plus rule-4 and limit checks.

.mvb_cases <- c("table1", "fixed_chain", "fixed_optional",
                "fixed_status_args", "timing_options",
                "timing_options_bidir", "timing_options_optional",
                "timing_options_required", "timing_options_unknown_args")
.mvb_fixed_cases <- c("table1", "fixed_chain", "fixed_optional",
                      "fixed_status_args")
# The large fixtures are not shipped in the source package (.Rbuildignore).
.mvb_three <- c("causal", "unknown", "non-causal")
.mvb_has <- function(case) {
  file.exists(testthat::test_path("fixtures", "expand", paste0(case, ".json")))
}
.mvb_cases <- Filter(.mvb_has, .mvb_cases)
.mvb_fixed_cases <- Filter(.mvb_has, .mvb_fixed_cases)

.mvb_fixture <- function(case) {
  path <- testthat::test_path("fixtures", "expand", paste0(case, ".json"))
  jsonlite::fromJSON(path, simplifyVector = FALSE)
}

.mvb_rows <- function(x, cols, int = character()) {
  out <- lapply(cols, function(col) {
    v <- lapply(x, function(r) if (is.null(r[[col]])) NA else r[[col]])
    if (col %in% int) as.integer(unlist(v)) else as.character(unlist(v))
  })
  names(out) <- cols
  as.data.frame(out, stringsAsFactors = FALSE)
}

.mvb_py_registry <- function(fx) {
  reg <- .mvb_rows(fx$registry,
                   c("comp_id", "type", "source", "target", "direction",
                     "fixed_status"))
  oo <- fx$inputs$optional_nodes
  opts <- lapply(fx$option_map, function(v) as.integer(unlist(v)))
  nt <- vapply(opts, function(v) if (length(v) == 1L) v else NA_integer_,
               integer(1))
  attr(reg, "node_timing") <- nt[!is.na(nt)]
  attr(reg, "timing_options") <- opts
  attr(reg, "optional_nodes") <-
    if (is.null(oo)) character() else as.character(unlist(oo))
  attr(reg, "exposure") <- fx$inputs$exposure
  attr(reg, "outcome") <- fx$inputs$outcome
  reg
}

.mvb_args <- function(fx) {
  # the Python oracle's default is three statuses
  a <- list(edge_statuses = .mvb_three)
  if (!is.null(fx$inputs$edge_statuses)) {
    a$edge_statuses <- as.character(unlist(fx$inputs$edge_statuses))
  }
  if (!is.null(fx$inputs$bidirected_statuses)) {
    a$bidirected_statuses <- as.character(unlist(fx$inputs$bidirected_statuses))
  }
  a
}

.mvb_py_records <- function(fx) {
  .mvb_rows(fx$records, c("model_id", "comp_id", "status", "timing"),
            int = "timing")
}

.mvb_signature <- function(rec) {
  tapply(paste(rec$comp_id, rec$status, rec$timing, sep = ":"),
         factor(rec$model_id, levels = unique(rec$model_id)),
         paste, collapse = "|")
}

# Remove models with an unknown time-ineligible free directed edge.
.mvb_drop_unknown_ineligible <- function(rec, reg) {
  edges <- reg[reg$type == "edge" & reg$direction == "->" &
                 is.na(reg$fixed_status), ]
  nodes <- reg[reg$type == "node", ]
  src <- nodes$comp_id[match(edges$source, nodes$source)]
  tgt <- nodes$comp_id[match(edges$target, nodes$source)]
  bad <- character()
  tm <- rec[!is.na(rec$timing), ]
  key <- paste(tm$model_id, tm$comp_id)
  for (i in seq_len(nrow(edges))) {
    e <- rec[rec$comp_id == edges$comp_id[i] & rec$status == "unknown", ]
    if (!nrow(e)) next
    ts <- tm$timing[match(paste(e$model_id, src[i]), key)]
    tt <- tm$timing[match(paste(e$model_id, tgt[i]), key)]
    bad <- c(bad, e$model_id[ts >= tt])
  }
  rec[!rec$model_id %in% bad, ]
}

test_that("fixed timings: records equal the Python expander exactly", {
  skip_if_not_installed("jsonlite")
  for (case in .mvb_fixed_cases) {
    fx <- .mvb_fixture(case)
    reg <- .mvb_py_registry(fx)
    got <- do.call(.mv_expand_records, c(list(reg), .mvb_args(fx)))
    exp <- .mvb_py_records(fx)
    expect_equal(got, exp, info = case)
  }
})

test_that("timing options: Python output minus unknown ineligible edges", {
  skip_if_not_installed("jsonlite")
  for (case in .mvb_cases) {
    fx <- .mvb_fixture(case)
    reg <- .mvb_py_registry(fx)
    got <- do.call(.mv_expand_records, c(list(reg), .mvb_args(fx)))
    exp <- .mvb_drop_unknown_ineligible(.mvb_py_records(fx), reg)
    expect_identical(unname(.mvb_signature(got)),
                     unname(.mvb_signature(exp)), info = case)
    expect_identical(unique(got$model_id),
                     sprintf("M%0*d", max(4L, nchar(length(unique(got$model_id)))),
                             seq_along(unique(got$model_id))), info = case)
  }
})

test_that("R registry equals the stored Python registry", {
  skip_if_not_installed("jsonlite")
  for (case in .mvb_cases) {
    fx <- .mvb_fixture(case)
    inp <- fx$inputs
    nodes <- as.character(unlist(inp$nodes))
    timing <- if (is.null(inp$timing)) NULL else
      vapply(inp$timing, function(v) if (is.null(v)) NA_integer_ else
        as.integer(v), integer(1))
    cons <- lapply(inp$constraints, function(x) x)
    args <- list(
      nodes = nodes, timing = timing, exposure = inp$exposure,
      outcome = inp$outcome,
      constraints = if (length(cons)) cons else NULL,
      time_points = if (is.null(inp$time_points)) NULL else
        as.integer(unlist(inp$time_points)),
      timing_options = if (is.null(inp$timing_options)) NULL else
        lapply(inp$timing_options, function(v) as.integer(unlist(v))),
      optional_nodes = if (is.null(inp$optional_nodes)) character() else
        as.character(unlist(inp$optional_nodes)))
    args <- .with_legacy_bidirectional(args, inp$include_bidirectional)
    rr <- do.call(build_component_registry, args)
    cols <- c("comp_id", "type", "source", "target", "direction",
              "fixed_status")
    py <- .mvb_py_registry(fx)
    rr_df <- as.data.frame(rr)[, cols]
    rr_df[] <- lapply(rr_df, as.character)
    py_df <- as.data.frame(py)[, cols]
    rownames(rr_df) <- rownames(py_df) <- NULL
    expect_equal(rr_df, py_df, info = case)
    expect_equal(attr(rr, "timing_options"), attr(py, "timing_options"),
                 info = case)
    # and the generator agrees on the R-built registry
    expect_equal(do.call(.mv_expand_records, c(list(rr), .mvb_args(fx))),
                 do.call(.mv_expand_records, c(list(py), .mvb_args(fx))),
                 info = case)
  }
})

test_that("Table 1 has 18 models and components C0001-C0010", {
  skip_if_not_installed("jsonlite")
  fx <- .mvb_fixture("table1")
  reg <- .mvb_py_registry(fx)
  expect_equal(reg$comp_id, sprintf("C%04d", 1:10))
  expect_equal(reg$source[5:10], c("X1", "X2", "X3", "X3", "X3", "X1"))
  expect_equal(reg$target[5:10], c("Y", "Y", "X1", "X2", "Y", "X2"))
  expect_equal(reg$fixed_status[5:10],
               c("causal", "causal", NA, "causal", NA, NA))
  rec <- .mv_expand_records(reg, edge_statuses = .mvb_three)
  expect_equal(length(unique(rec$model_id)), 18L)
  expect_equal(nrow(rec), 18L * 10L)
  first <- rec[rec$model_id == "M0001", ]
  expect_equal(first$comp_id[5:10], c("C0007", "C0009", "C0010", "C0005",
                                      "C0006", "C0008"))
  expect_equal(first$status[5:7], c("causal", "causal", "present"))
  last <- rec[rec$model_id == "M0018", ]
  expect_equal(last$status[5:7], c("non-causal", "non-causal", "absent"))
})

.mvb_small_reg <- function() {
  reg <- data.frame(
    comp_id = sprintf("C%04d", 1:6),
    type = c("node", "node", "node", "edge", "edge", "edge"),
    source = c("X", "M", "Y", "X", "M", "M"),
    target = c(NA, NA, NA, "Y", "X", "Y"),
    direction = c(NA, NA, NA, "->", "->", "->"),
    fixed_status = c(NA, NA, NA, "causal", NA, NA),
    stringsAsFactors = FALSE)
  attr(reg, "timing_options") <- list(X = 2L, M = 1:3, Y = 4L)
  attr(reg, "node_timing") <- c(X = 2L, Y = 4L)
  attr(reg, "optional_nodes") <- character()
  attr(reg, "exposure") <- "X"
  attr(reg, "outcome") <- "Y"
  reg
}

test_that("rule 4: ineligible free edges are non-causal only", {
  reg <- .mvb_small_reg()
  rec <- .mv_expand_records(reg, edge_statuses = .mvb_three)
  # M=1: M->X eligible (3 statuses), M->Y eligible (3): 9
  # M=2: M->X ineligible (1), M->Y eligible (3): 3
  # M=3: M->X ineligible (1), M->Y eligible (3): 3
  expect_equal(length(unique(rec$model_id)), 15L)
  m2 <- rec[rec$comp_id == "C0002" & rec$timing == 2L, "model_id"]
  expect_equal(unique(rec$status[rec$model_id %in% m2 &
                                   rec$comp_id == "C0005"]), "non-causal")
  # a restricted status list does not change ineligible edges
  rec2 <- .mv_expand_records(reg, edge_statuses = "causal")
  expect_equal(length(unique(rec2$model_id)), 3L)
  # fixed ineligible edge drops the time assignment
  reg$fixed_status[5] <- "causal"
  rec3 <- .mv_expand_records(reg, edge_statuses = .mvb_three)
  expect_equal(sort(unique(rec3$timing[rec3$comp_id == "C0002"])), 1L)
})

test_that("argument checks and the default statuses (no fixture needed)", {
  reg <- .mvb_small_reg()
  expect_error(.mv_expand_records(reg, max_models = 3), "max_models")
  expect_error(.mv_expand_records(reg, edge_statuses = "bogus"),
               "edge_statuses")
  expect_error(.mv_expand_records(reg, edge_statuses = "unknown"),
               "fixed causal")
  expect_error(.mv_expand_records(reg, bidirected_statuses = "bogus"),
               "bidirected_statuses")
  expect_error(.mv_expand_records(reg, max_models = 0), "max_models")
  expect_error(.mv_expand_records(1), "data frame")
  # models are complete DAGs by default: two statuses, no "unknown"
  expect_identical(eval(formals(build_multiverse)$edge_statuses),
                   c("causal", "non-causal"))
  rec <- .mv_expand_records(reg)
  expect_false("unknown" %in% rec$status)
  # M=1: M->X and M->Y eligible (2 each): 4; M=2,3: M->Y only (2 each)
  expect_equal(length(unique(rec$model_id)), 8L)
  mv <- build_multiverse(reg)
  expect_identical(mv$edge_statuses, c("causal", "non-causal"))
  expect_equal(length(mv), 8L)
  expect_false(any(mv$status == 0L, na.rm = TRUE))
  expect_error(build_multiverse(reg, max_models = 3, representation = "explicit"),
               "max_models")
  expect_error(build_multiverse(reg, edge_statuses = "bogus"), "edge_statuses")
})

test_that("an infeasible timing is an informative error", {
  reg <- build_component_registry(
    nodes = c("X", "M", "Y"), timing = c(1, NA, 3), exposure = "X",
    outcome = "Y", time_points = 3,
    constraints = data.frame(source = "M", target = "X", direction = "->",
                             rule = "require"))
  expect_error(build_multiverse(reg), "No feasible assignment.*M -> X")
  expect_error(build_multiverse(reg, mode = "symbolic"), "No feasible")
  expect_error(build_multiverse(reg, mode = "sampled"), "No feasible")
  expect_error(.mv_expand_records(reg), "No feasible assignment.*M -> X")
  # with a time that works, the same registry builds
  ok <- build_component_registry(
    nodes = c("X", "M", "Y"), timing = c(2, NA, 3), exposure = "X",
    outcome = "Y", time_points = 1,
    constraints = data.frame(source = "M", target = "X", direction = "->",
                             rule = "require"))
  expect_equal(length(build_multiverse(ok)), 2L)
  expect_equal(length(unique(.mv_expand_records(ok)$model_id)), 2L)
})

test_that("max_models and debug checks on Table 1 and the bidirected fixture", {
  skip_if_not_installed("jsonlite")
  skip_if_not(.mvb_has("table1"))
  reg <- .mvb_py_registry(.mvb_fixture("table1"))
  expect_error(.mv_expand_records(reg, edge_statuses = .mvb_three,
                                  max_models = 10), "max_models")
  expect_equal(length(unique(.mv_expand_records(reg, edge_statuses = .mvb_three)$model_id)), 18L)
  op <- options(theoRy.debug = TRUE)
  on.exit(options(op))
  skip_if_not(.mvb_has("timing_options_bidir"))
  fx <- .mvb_fixture("timing_options_bidir")
  expect_no_error(.mv_expand_records(.mvb_py_registry(fx)))
})

test_that("build_multiverse wraps new_multiverse", {
  skip_if_not(exists("new_multiverse", mode = "function"))
  skip_if_not_installed("jsonlite")
  mv <- build_multiverse(.mvb_py_registry(.mvb_fixture("table1")),
                         edge_statuses = .mvb_three)
  expect_equal(length(mv$model_ids), 18L)
})

test_that("asta_table1 is reproduced with an explicit <-> constraint", {
  cs <- rbind(
    data.frame(source = c("X2", "X3"), target = c("Y", "X2"),
               direction = "->", rule = "require"),
    data.frame(source = c("X1", "X2"), target = c("X2", "X1"),
               direction = "->", rule = "forbid"),
    data.frame(source = "X1", target = "X2", direction = "<->", rule = "allow"))
  reg <- build_component_registry(nodes = c("X1", "X2", "X3", "Y"),
                                  timing = c(2, 2, 1, 3), exposure = "X1",
                                  outcome = "Y", constraints = cs)
  mv <- build_multiverse(reg, edge_statuses = .mvb_three)
  expect_equal(length(mv), 18L)
  rows <- function(m) {
    lab <- paste(m$edges$source, m$edges$direction, m$edges$target)
    sort(apply(m$status, 1, function(r) paste(lab, r, sep = "=", collapse = ";")),
         method = "radix")
  }
  expect_identical(unname(rows(mv)), unname(rows(asta_table1)))
  expect_equal(as.data.frame(compatibility(mv)),
               as.data.frame(compatibility(asta_table1)))
  # an explicit <-> constraint needs no timing rule: A (time 1), B (time 3)
  far <- build_component_registry(nodes = c("A", "B", "X", "Y"),
                                  timing = c(1, 3, 2, 4), exposure = "X",
                                  outcome = "Y",
                                  constraints = data.frame(source = "A", target = "B",
                                                           direction = "<->",
                                                           rule = "allow"))
  expect_equal(sum(far$direction == "<->", na.rm = TRUE), 1L)
})

test_that("include_bidirectional adds <-> for every pair, whatever the timing", {
  reg <- build_component_registry(c("X", "Z", "Y"), timing = c(2, 1, 3),
                                  exposure = "X", outcome = "Y",
                                  include_bidirectional = TRUE)
  bi <- reg[reg$type == "edge" & reg$direction == "<->", ]
  expect_equal(nrow(bi), 3L)                 # X-Z, X-Y, Z-Y: no timing rule
  expect_true(all(is.na(bi$fixed_status)))   # each free
  mv <- build_multiverse(reg)
  expect_equal(length(mv), 2^2 * 2^3)        # Z->X, Z->Y free; 3 bidirected pairs
  # a bow (X -> Y with X <-> Y) leaves the effect unidentified
  p <- profile_models(mv)
  bow <- mv$status[, which(mv$edges$source == "X" & mv$edges$target == "Y" &
                           mv$edges$direction == "<->")] == 1L
  expect_true(any(bow))
  expect_false(any(p$models$identified[match(mv$model_ids, p$models$model_id)][bow]))
  reg2 <- build_component_registry(c("X", "Z", "Y"), timing = c(2, 1, 3),
                                   exposure = "X", outcome = "Y",
                                   include_bidirectional = TRUE,
                                   constraints = data.frame(source = "Z", target = "Y",
                                     direction = "<->", rule = "forbid"))
  expect_equal(sum(reg2$direction == "<->", na.rm = TRUE), 2L)
})
