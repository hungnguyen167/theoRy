#' Multiverses of the AStA paper
#'
#' The multiverses of the paper, stored as `theory_multiverse` objects with
#' explicit models. They were generated with the Python engine of version
#' 0.2.0 of the package and are the reference for the multiverse engine
#' (`data-raw/datasets.R` rebuilds them from the stored fixtures). Each object
#' carries the registry it was built from in `attr(x, "registry")`.
#'
#' * `asta_table1`: the 18 models of Table 1 (nodes `X1`, `Y` and further
#'   variables; exposure `X1`, outcome `Y`).
#' * `sim1a`, `sim1b`: the 192-model multiverses of Simulation 1 (consensus
#'   under MAS compatibility and under identified compatibility).
#'   `attr(x, "subsets")` is a named list of model ids of the `focused`,
#'   `moderate` and `broad` neighbourhoods used in the simulation.
#' * `sim2`: the 81-model multiverse of Simulation 2 (crux).
#' * `sim3`: the 200-model multiverse of Simulation 3 (ghost clusters).
#'   `attr(x, "prior_model")` is the id of the prior model (`"M0001"`);
#'   models `M0031`-`M0042` are the planted ghost tradition.
#'
#' @format Objects of class `"theory_multiverse"`; see [build_multiverse()].
#'
#' @source The paper's replication material; `data-raw/datasets.R`.
#'
#' @examples
#' asta_table1
#' compatibility(asta_table1)
#' find_crux(sim2)
#' attr(sim3, "prior_model")
#'
#' @name asta_table1
#' @aliases sim1a sim1b sim2 sim3
#' @docType data
#' @keywords datasets
NULL

#' @rdname asta_table1
"sim1a"

#' @rdname asta_table1
"sim1b"

#' @rdname asta_table1
"sim2"

#' @rdname asta_table1
"sim3"

#' @rdname asta_table1
"asta_table1"
