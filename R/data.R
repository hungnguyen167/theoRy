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

#' Broken Windows: six theories of neighbourhood disorder and crime
#'
#' The worked example of the R Journal paper and of
#' `vignette("broken-windows")`. Six published theories of how neighbourhood
#' disorder relates to crime, each stated as the edges it asserts, over ten
#' variables. Collective efficacy has no fixed time: theories that treat it as
#' a mediator put it after disorder (time 5), the collective efficacy theory
#' puts it before (time 2), and two theories are silent on it. Pass the
#' theories to [registry_from_theories()] to build the multiverse (1,280
#' models).
#'
#' @format A list with elements
#' \describe{
#'   \item{`nodes`}{A data frame with `name`, `timing` (`NA` for
#'     `CollEff`, whose time the theories give) and `description`.}
#'   \item{`theories`}{A named list of six theories, each a list with `edges`
#'     (character, `"A -> B"`) and, where the theory gives one, `timing`
#'     (the time of `CollEff`). Edges a theory does not list are edges it is
#'     silent on.}
#'   \item{`sources`}{A data frame with `theory`, `label` and `sources`.}
#'   \item{`exposure`, `outcome`}{`"Disorder"` and `"Crime"`.}
#'   \item{`design`}{The same theories when collective efficacy is measured
#'     twice, before (`CollEff_pre`, time 2) and after (`CollEff_post`, time
#'     5) disorder, as in a two-wave panel: a list with `nodes` and
#'     `theories`.}
#' }
#'
#' @source Wilson and Kelling (1982); Skogan (1990); Sampson, Raudenbush and
#'   Earls (1997); Sampson and Raudenbush (1999, 2004); Taylor (2001);
#'   Harcourt (2001); Markowitz et al. (2001); Nevin (2000); Reyes (2007);
#'   Sampson and Winter (2016); Kelling and Coles (1996); Braga, Welsh and
#'   Schnell (2015); Kirk and Papachristos (2011); Blumstein and Wallman
#'   (2006); Oberwittler and Svensson (2025). `data-raw/broken_windows.R`.
#'
#' @examples
#' broken_windows$sources
#' reg <- registry_from_theories(broken_windows$theories,
#'                               nodes = broken_windows$nodes,
#'                               exposure = "Disorder", outcome = "Crime")
#' attr(reg, "edge_support")
#' mv <- build_multiverse(reg, edge_statuses = c("causal", "non-causal"))
#' mv
#'
#' @docType data
#' @keywords datasets
"broken_windows"
