# Native (C++) minimal adjustment sets, identified flag and ancestral closure
# against the dagitty / collider-path / R references. dagitty is a black-box
# oracle only. THEORY_LONG_TESTS=true runs the 20,000-graph comparison.

skip_if_not_installed("dagitty")

.rand_graph <- function(max_n = 12L) {
  n <- sample(2:max_n, 1L)
  nodes <- paste0("V", seq_len(n))
  ord <- sample(nodes)
  dens <- runif(1, 0.05, 0.8)
  fr <- character(); to <- character(); dir <- character()
  for (i in seq_len(n - 1L)) for (j in (i + 1L):n) {
    if (runif(1) < dens) { fr <- c(fr, ord[i]); to <- c(to, ord[j]); dir <- c(dir, "->") }
  }
  nb <- if (runif(1) < 0.6) sample(0:max(1L, n %/% 2L), 1L) else 0L
  for (k in seq_len(nb)) {
    p <- sample(nodes, 2L)
    dup <- any((fr == p[1] & to == p[2] | fr == p[2] & to == p[1]) & dir == "<->")
    if (!dup) { fr <- c(fr, p[1]); to <- c(to, p[2]); dir <- c(dir, "<->") }
  }
  pr <- if (runif(1) < 0.8) ord[sort(sample(n, 2L))] else sample(nodes, 2L)
  X <- pr[1]; Y <- pr[2]
  if (runif(1) < 0.7) {
    drop <- dir == "->" & fr == X & to == Y
    # add X -> Y when X precedes Y in the order, else leave as generated
    if (match(X, ord) < match(Y, ord) && !any(drop)) { fr <- c(fr, X); to <- c(to, Y); dir <- c(dir, "->") }
  } else {
    keep <- !(dir == "->" & fr == X & to == Y)
    fr <- fr[keep]; to <- to[keep]; dir <- dir[keep]
  }
  list(nodes = nodes, from = fr, to = to, dir = dir, X = X, Y = Y)
}

.compare_graph <- function(g) {
  a <- .native_mas_key(g$nodes, g$from, g$to, g$dir, g$X, g$Y)
  b <- .dagitty_mas_key(g$nodes, g$from, g$to, g$dir, g$X, g$Y)
  ia <- .native_identified(g$nodes, g$from, g$to, g$dir, g$X, g$Y)
  ib <- .collider_identified(g$nodes, g$from, g$to, g$dir, g$X, g$Y)
  c(mas = identical(a, b), ident = identical(ia, ib))
}

.n_random <- if (identical(Sys.getenv("THEORY_LONG_TESTS"), "true")) 20000L else 300L

test_that("native MAS and identified flag equal references on random graphs", {
  set.seed(20260312)
  bad <- 0L; badi <- 0L; first <- NULL
  for (k in seq_len(.n_random)) {
    g <- .rand_graph()
    r <- .compare_graph(g)
    if (!r[["mas"]] || !r[["ident"]]) {
      if (is.null(first)) first <- g
      bad <- bad + !r[["mas"]]; badi <- badi + !r[["ident"]]
    }
  }
  if (!is.null(first)) print(first)
  message(sprintf("random graphs compared: %d, MAS mismatches: %d, identified mismatches: %d",
                  .n_random, bad, badi))
  expect_equal(bad, 0L)
  expect_equal(badi, 0L)
})

test_that("identified flag equals the dseparated definition", {
  set.seed(7)
  for (k in seq_len(if (.n_random > 300L) 2000L else 100L)) {
    g <- .rand_graph()
    direct <- g$dir == "->" & g$from == g$X & g$to == g$Y
    ref <- FALSE
    if (any(direct)) {
      g2 <- dagitty::dagitty(.dagitty_string(g$nodes, g$from[!direct], g$to[!direct], g$dir[!direct]))
      ref <- isTRUE(dagitty::dseparated(g2, g$X, g$Y, setdiff(g$nodes, c(g$X, g$Y))))
    }
    expect_identical(.native_identified(g$nodes, g$from, g$to, g$dir, g$X, g$Y), ref)
  }
})

test_that("ancestral closure equals .ancestral_subgraph", {
  set.seed(11)
  for (k in seq_len(300L)) {
    g <- .rand_graph()
    sg <- .ancestral_subgraph(g$nodes, g$from, g$to, g$dir, g$X, g$Y)
    expect_setequal(.native_ancestors(g$nodes, g$from, g$to, g$dir, c(g$X, g$Y)), sg$nodes)
  }
})

test_that("edge cases", {
  mk <- function(from, to, dir, nodes = c("X", "Y", "A", "B"), X = "X", Y = "Y") {
    list(nodes = nodes, from = from, to = to, dir = dir, X = X, Y = Y)
  }
  chk <- function(g, key) {
    expect_identical(.native_mas_key(g$nodes, g$from, g$to, g$dir, g$X, g$Y), key)
    expect_identical(.dagitty_mas_key(g$nodes, g$from, g$to, g$dir, g$X, g$Y), key)
  }
  chk(mk("X", "Y", "<->"), "<none>")                            # X <-> Y
  chk(mk(c("X", "X"), c("Y", "Y"), c("->", "<->")), "<none>")   # X -> Y and X <-> Y
  chk(mk("X", "Y", "->"), "{}")                                 # no back-door path
  chk(mk(character(), character(), character()), "{}")          # no edges
  chk(mk(c("A", "A", "X"), c("X", "Y", "Y"), c("->", "->", "->")), "{A}")
  chk(mk(c("A", "A", "X"), c("X", "Y", "Y"), c("<->", "<->", "->")), "{}")   # X <-> A <-> Y: A is a collider
  chk(mk(c("A", "X", "A", "X"), c("X", "B", "Y", "Y"), c("->", "->", "->", "->")), "{A}")
  chk(mk(c("X", "B"), c("A", "A"), c("->", "->")), "{}")        # collider, X not ancestor of Y
  chk(mk(c("A", "A"), c("X", "B"), c("->", "<->")), "{}")       # X does not reach Y: already separated
  chk(mk("Y", "X", "->"), "<none>")                             # Y -> X: dagitty returns no set
  chk(mk(c("X", "A", "A"), c("A", "A", "Y"), c("->", "<->", "->"), nodes = c("X", "Y", "A")), "{}")
  # X <-> A -> Y with X -> Y: A is a back-door node
  chk(mk(c("X", "X", "A"), c("Y", "A", "Y"), c("->", "<->", "->")), "{A}")
  # mediator is never adjusted for; descendant non-mediator is allowed but not minimal
  chk(mk(c("X", "M", "X", "C", "A", "A"), c("M", "Y", "Y", "X", "C", "Y"),
         c("->", "->", "->", "->", "->", "->"), nodes = c("X", "Y", "M", "C", "A")), "{A}|{C}")
  # node outside An(X u Y) never appears
  chk(mk(c("X", "X", "A"), c("Y", "B", "B"), c("->", "->", "->")), "{}")
  expect_error(mv_native_mas_(70L, integer(), integer(), integer(), integer(), 1L, 2L))
  expect_error(mv_native_mas_(3L, integer(), integer(), integer(), integer(), 1L, 1L))
})

.check_spec_graphs <- function(mv, max_comp = 4L) {
  X <- mv$exposure; Y <- mv$outcome
  bad <- 0L; cnt <- 0L
  for (i in seq_len(nrow(mv$present))) {
    sp <- .mv_spec(mv, i)
    info <- c(sp, list())
    info$time <- stats::setNames(sp$time, sp$nodes)
    comps <- .bf_completions(info)
    comps <- utils::head(comps, max_comp)
    for (st in comps) {
      keep <- st == 1L
      g <- list(nodes = sp$nodes, from = sp$from[keep], to = sp$to[keep], dir = sp$dir[keep], X = X, Y = Y)
      r <- .compare_graph(g)
      cnt <- cnt + 1L; bad <- bad + !all(r)
    }
  }
  c(n = cnt, bad = bad)
}

test_that("native equals dagitty on parity fixtures", {
  skip_on_cran()
  skip_if_not_installed("jsonlite")
  dir <- testthat::test_path("fixtures", "parity")
  load1 <- function(f) jsonlite::fromJSON(file.path(dir, f), simplifyVector = FALSE)
  nz <- function(v) if (is.null(v)) NA else v
  tot <- 0L; bad <- 0L
  for (f in list.files(dir, pattern = "\\.json$")) {
    fx <- load1(f)
    if (is.null(fx$records) || is.null(fx$registry)) next
    df <- function(lst) rbindlist(lapply(lst, function(r) lapply(r, nz)), fill = TRUE)
    mv <- new_multiverse(df(fx$registry), df(fx$records), fx$exposure, fx$outcome)
    r <- .check_spec_graphs(mv, 6L)
    tot <- tot + r[["n"]]; bad <- bad + r[["bad"]]
  }
  message(sprintf("fixture graphs compared: %d, mismatches: %d", tot, bad))
  expect_gt(tot, 0L)
  expect_equal(bad, 0L)
})

test_that("native equals dagitty on random_multiverse() models", {
  skip_on_cran()
  tot <- 0L; bad <- 0L
  for (s in seq_len(if (.n_random > 300L) 300L else 25L)) {
    mv <- random_multiverse(seed = s, exclude = FALSE)
    r <- .check_spec_graphs(mv, 4L)
    tot <- tot + r[["n"]]; bad <- bad + r[["bad"]]
  }
  message(sprintf("random_multiverse graphs compared: %d, mismatches: %d", tot, bad))
  expect_gt(tot, 0L)
  expect_equal(bad, 0L)
})
