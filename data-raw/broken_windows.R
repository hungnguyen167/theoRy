# Broken Windows example: six theories of neighbourhood disorder and crime.
#
# Builds the `broken_windows` dataset: the variables with their times, the
# six theories as lists of the edges they assert (with the time each gives to
# collective efficacy, where it gives one), their sources, and a second
# "design" version in which collective efficacy is measured twice (before and
# after disorder), as in a two-wave panel.
#
# Run from the package root: source("data-raw/broken_windows.R")

nodes <- data.frame(
  name = c("Disadv", "PriorCrime", "YouthShare", "Lead", "CollEff",
           "Disorder", "Fear", "Policing", "DrugMkt", "Crime"),
  timing = c(1L, 1L, 1L, 2L, NA, 3L, 4L, 4L, 4L, 6L),
  description = c(
    "Concentrated disadvantage (poverty, residential instability)",
    "Crime at baseline",
    "Share of young residents",
    "Childhood lead exposure (old housing stock)",
    "Collective efficacy / informal social control (time 2 or 5)",
    "Physical and social disorder (exposure)",
    "Fear of crime and withdrawal",
    "Order-maintenance policing",
    "Open-air drug markets",
    "Serious crime (outcome)"
  ),
  stringsAsFactors = FALSE
)

# Edges every theory accepts (each theory lists them, so they are fixed).
shared <- c(
  "Disorder -> Crime", "Disorder -> Fear",
  "Disadv -> CollEff", "CollEff -> Crime", "Disadv -> Crime",
  "Disadv -> Lead", "Disadv -> DrugMkt", "DrugMkt -> Crime",
  "PriorCrime -> Crime", "PriorCrime -> Fear", "PriorCrime -> Policing",
  "YouthShare -> Crime"
)

theories <- list(
  broken_windows = list(
    edges = c(shared, "Disorder -> CollEff", "Fear -> CollEff",
              "Disorder -> DrugMkt"),
    timing = c(CollEff = 5L)),
  collective_efficacy = list(
    edges = c(shared, "CollEff -> Disorder", "Disadv -> Disorder"),
    timing = c(CollEff = 2L)),
  crime_first = list(
    edges = c(shared, "PriorCrime -> Disorder", "Disorder -> CollEff",
              "Fear -> CollEff"),
    timing = c(CollEff = 5L)),
  lead = list(
    edges = c(shared, "Lead -> Crime", "Disadv -> Disorder")),
  policing = list(
    edges = c(shared, "Disorder -> Policing", "Policing -> Crime",
              "Policing -> CollEff", "Disorder -> CollEff"),
    timing = c(CollEff = 5L)),
  demography = list(
    edges = c(shared, "YouthShare -> Disorder", "Disorder -> DrugMkt"))
)

sources <- data.frame(
  theory = names(theories),
  label = c("T1 Broken windows", "T2 Collective efficacy",
            "T3 Crime first", "T4 Lead", "T5 Order-maintenance policing",
            "T6 Demography and drug markets"),
  sources = c(
    "Wilson & Kelling 1982; Skogan 1990; Keizer, Lindenberg & Steg 2008",
    "Sampson, Raudenbush & Earls 1997; Sampson & Raudenbush 1999, 2004",
    "Taylor 2001; Harcourt 2001; Markowitz et al. 2001",
    "Nevin 2000; Reyes 2007; Sampson & Winter 2016",
    "Kelling & Coles 1996; Braga, Welsh & Schnell 2015; Kirk & Papachristos 2011",
    "Blumstein & Wallman 2006; Oberwittler & Svensson 2025"
  ),
  stringsAsFactors = FALSE
)

# Design version: collective efficacy measured before (t2) and after (t5).
design_nodes <- rbind(
  nodes[nodes$name != "CollEff", ],
  data.frame(name = c("CollEff_pre", "CollEff_post"), timing = c(2L, 5L),
             description = c("Collective efficacy measured before disorder",
                             "Collective efficacy measured after disorder"),
             stringsAsFactors = FALSE)
)
rownames(design_nodes) <- NULL
design_shared <- c(
  setdiff(shared, c("Disadv -> CollEff", "CollEff -> Crime")),
  "Disadv -> CollEff_pre", "CollEff_pre -> CollEff_post"
)
design_theories <- list(
  broken_windows = c(design_shared, "Disorder -> CollEff_post",
                     "Fear -> CollEff_post", "CollEff_post -> Crime",
                     "Disorder -> DrugMkt"),
  collective_efficacy = c(design_shared, "CollEff_pre -> Disorder",
                          "CollEff_pre -> Crime", "Disadv -> Disorder"),
  crime_first = c(design_shared, "PriorCrime -> Disorder",
                  "Disorder -> CollEff_post", "Fear -> CollEff_post",
                  "CollEff_post -> Crime"),
  lead = c(design_shared, "Lead -> Crime", "Disadv -> Disorder"),
  policing = c(design_shared, "Disorder -> Policing", "Policing -> Crime",
               "Policing -> CollEff_post", "Disorder -> CollEff_post",
               "CollEff_post -> Crime"),
  demography = c(design_shared, "YouthShare -> Disorder",
                 "Disorder -> DrugMkt")
)

broken_windows <- list(
  nodes = nodes,
  theories = theories,
  sources = sources,
  exposure = "Disorder",
  outcome = "Crime",
  design = list(nodes = design_nodes, theories = design_theories)
)

if (requireNamespace("usethis", quietly = TRUE)) {
  usethis::use_data(broken_windows, overwrite = TRUE)
} else {
  save(broken_windows, file = "data/broken_windows.rda", compress = "xz")
}
