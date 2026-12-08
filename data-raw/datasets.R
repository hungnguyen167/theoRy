# Builds the datasets of the package (data/*.rda) from the parity fixtures
# tests/testthat/fixtures/parity/*.json, which were exported from the Python
# engine of tag v0.2.0-asta (see data-raw/parity/export_parity_fixtures.py).
#
# Run from the package root:  Rscript data-raw/datasets.R
#
# Each dataset is a theory_multiverse (explicit collection of models) with the
# registry it was built from stored in attribute "registry". Extras:
#   sim1a, sim1b: attribute "subsets", the model ids of the focused / moderate /
#                 broad neighbourhoods;
#   sim3:         attribute "prior_model", the id of the prior model.

stopifnot(file.exists("DESCRIPTION"), requireNamespace("jsonlite", quietly = TRUE))
suppressMessages(devtools::load_all(quiet = TRUE))

nz <- function(v) if (is.null(v)) NA else v
as_df <- function(lst) {
  as.data.frame(data.table::rbindlist(lapply(lst, function(r) lapply(r, nz)), fill = TRUE),
                stringsAsFactors = FALSE)
}

load_fixture <- function(name) {
  fx <- jsonlite::fromJSON(file.path("tests", "testthat", "fixtures", "parity", paste0(name, ".json")),
                           simplifyVector = FALSE)
  reg <- as_df(fx$registry)
  attr(reg, "exposure") <- fx$exposure
  attr(reg, "outcome") <- fx$outcome
  mv <- as_multiverse(reg, as_df(fx$records))
  attr(mv, "registry") <- reg
  list(fx = fx, mv = mv)
}

asta_table1 <- load_fixture("table1")$mv

s <- load_fixture("sim1a")
sim1a <- s$mv
attr(sim1a, "subsets") <- lapply(s$fx$subsets, function(v) unlist(v, use.names = FALSE))

s <- load_fixture("sim1b")
sim1b <- s$mv
attr(sim1b, "subsets") <- lapply(s$fx$subsets, function(v) unlist(v, use.names = FALSE))

sim2 <- load_fixture("sim2")$mv

sim3 <- load_fixture("sim3")$mv
attr(sim3, "prior_model") <- "M0001"

dir.create("data", showWarnings = FALSE)
for (nm in c("asta_table1", "sim1a", "sim1b", "sim2", "sim3")) {
  save(list = nm, file = file.path("data", paste0(nm, ".rda")), compress = "xz", compression_level = 9)
}
print(file.info(list.files("data", full.names = TRUE))[, "size", drop = FALSE])
