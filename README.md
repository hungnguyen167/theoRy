# theoRy

Metatheoretical multiverse analysis of causal theories, in R.

[Hung H.V. Nguyen](https://orcid.org/0000-0001-9496-6217)<br>
[Nate Breznau](https://sites.google.com/site/nbreznau/)

## Overview

A researcher's theory rarely fixes one causal graph. Which variables matter,
when they occur and which edges exist are often left open, and each way of
closing them is a different directed acyclic graph. theoRy builds the
*multiverse* of graphs that a set of theoretical commitments leaves open and
asks how much the graphs agree:

* **structural similarity** between two graphs (Jaccard similarity of their
  claims);
* **MAS compatibility**: share of pairs of graphs with a minimal adjustment
  set in common for the effect of the exposure on the outcome;
* **identified compatibility**: share of pairs of identified graphs that
  adjust for the same variables.

It then finds the **crux**, the uncertain edges whose resolution would raise
agreement the most, divides the graphs into **adjustment zones** (which
control sets work for how many theories), tabulates per-edge disagreement, and
looks for **ghost clusters**: internally consistent groups of graphs far from a prior model.

Everything runs in R with a compiled C++ engine (cpp11). There is no server
and no Python. Models are not compared pair by pair: they are grouped into
classes of equal causal profile and all measures are computed from class
counts.

## Installation

theoRy needs R 4.2.0 or later and a C++17 compiler.

```r
# install.packages("remotes")
remotes::install_github("hungnguyen167/theoRy")
```

`uwot` and `dbscan` (ghost clusters) and `dagitty` (cross-checks) are
suggested, not required.

## Quick start

### 1. Describe the theory

List the variables, when each occurs, and the exposure and outcome. Every edge
that the time order allows becomes an open component: some models have it,
some do not. The exposure → outcome edge is fixed as causal.

```r
library(theoRy)

reg <- build_component_registry(
  nodes  = c("Z", "X", "M", "Y"),   # confounder, exposure, mediator, outcome
  timing = c(1, 2, 3, 4),
  exposure = "X", outcome = "Y"
)
```

Edges can also be fixed or forbidden (`constraints`), nodes made optional
(`optional_nodes`) and timing left open (`timing_options`). A possible
unobserved common cause is a bidirected edge, allowed between any two
variables through `constraints` (or modelled as an explicit latent variable):

```r
reg_u <- build_component_registry(
  nodes = c("Z", "X", "M", "Y"), timing = c(1, 2, 3, 4),
  exposure = "X", outcome = "Y",
  constraints = data.frame(source = "X", target = "Y", direction = "<->", rule = "allow")
)
```

`build_component_registry_interactive()` asks for all of this at the console.

### 2. Build the multiverse

```r
mv <- build_multiverse(reg)
mv
#> <theory_multiverse> 32 models, 4 nodes, 6 edges
#>   exposure: X  outcome: Y
```

Five open edges, each present (causal) or absent (non-causal), give 2^5 = 32
causal graphs. Every model is a complete directed acyclic graph: what is
uncertain is which graphs the theory allows, not the edges inside one graph.

### 3. How much do the graphs agree?

```r
compatibility(mv)
#>  metric     rate   compatible_dyads n_dyads
#>  similarity 0.6006                  992
#>  mas        0.5565 552              992
#>  identified 1.0000 992              992
```

Graphs look alike (similarity 0.60), but only 56% of pairs share a minimal
adjustment set: they would often recommend different control variables.

### 4. Which edge should be settled first?

```r
find_crux(mv, metric = "mas")
#>  rank component edge   delta_u best
#>  1    C0005     Z -> X 0.4435  non-causal
#>  2    C0007     Z -> Y 0.2177  non-causal
#>  3=   C0006     Z -> M 0.0565  non-causal
#>  3=   C0010     M -> Y 0.0565  non-causal
#>  5    C0008     X -> M 0.0000  none

find_crux(mv, metric = "mas", set_size = 2)   # best pairs, with their synergy
```

For each open edge, the crux fixes it to each status in every graph and
recomputes agreement. Settling whether Z causes X would raise MAS agreement by
0.44, more than any other edge. Tied edges share a rank (`3=`). For pairs of
edges, `synergy` is the joint gain minus the two single gains: positive when
the edges are worth more together, negative when they overlap.

### 5. Start from published theories

Instead of a registry, write down what each theory claims. Edges that every
theory asserts are fixed, edges that theories dispute are left open, and edges
no theory asserts are left out:

```r
reg_t <- registry_from_theories(
  list(confounding = c("Z -> X", "Z -> Y", "X -> Y"),
       mediation   = c("X -> M", "M -> Y", "Z -> Y", "X -> Y")),
  nodes = c("Z", "X", "M", "Y"), timing = 1:4, exposure = "X", outcome = "Y"
)
mv_t <- build_multiverse(reg_t)        # 8 graphs: 3 disputed edges

theory_adjustment_sets(mv_t, "confounding")
#>   {Z}  (minimal)
#>   {M, Z}
theory_adjustment_sets(mv_t, "mediation")
#>   {}  (minimal)
#>   {Z}
```

A theory is the set of graphs that agree with its claims (`theory_models()`).
Its adjustment sets are the sets valid in every one of them. Here adjusting
for Z works under both theories.

### 6. Which controls work across theories?

```r
mas_zones(mv)                     # greedy cover by minimal adjustment sets
#>  zone set n_new share cum_share
#>  1    {}  22    68.8% 68.8%
#>  2    {Z} 10    31.2% 100.0%

zone_crux(mas_zones(mv))          # which edge decides the zone (Cramér's V, NMI)
#>  1  Z -> X  0.6742  0.4674

mas_zones(mv, type = "valid")     # zones of valid (not only minimal) sets
#>  1    {Z} 32    100.0% 100.0%
```

Two control strategies cover every graph, and adjusting for Z is valid in all
32.

### 7. More analyses

```r
component_disagreement(mv)        # per edge: how many graphs give each status
structural_similarity(mv, reference = 1)    # similarity of every graph to graph 1
compare_models(mv, 1, 2)          # two graphs side by side
profile_models(mv)                # classes of graphs with the same adjustment sets
detect_ghost_clusters(mv)         # clusters far from a prior model (needs uwot, dbscan)
plot_dag_models(mv, model_ids = mv$model_ids[1:4])
plot_mas_zones(mas_zones(mv))
```

Or run everything at once:

```r
res <- analyze_theory(reg)
res$compatibility
plot_crux_ranking(res$crux)
```

Your own hand-picked set of graphs can be analysed with `as_multiverse()`, and
models dropped with `exclude_models()`.

### 8. Theories too large to list

Exact mode stops before it runs out of memory and points to the other modes:

```r
build_multiverse(big_registry)
#> Error: Exhaustive expansion projects ... models, exceeding
#> max_models = 1,000,000,000. Raise max_models, or use mode = "sampled" or "symbolic".

sym <- build_multiverse(big_registry, mode = "symbolic")      # exact counts
compatibility(sym, metrics = c("mas", "identified"))

sm <- build_multiverse(big_registry, mode = "sampled", n_sample = 1000, seed = 1)
compatibility(sm)                                              # estimates with SE and CI
```

### Reproducing version 0.2.0 and the AStA paper

Version 0.2.0 also let an edge be "unknown" inside a model, so a model could
stand for several graphs. This is still available for reproducing those
numbers: `build_multiverse(reg, edge_statuses = c("causal", "unknown",
"non-causal"))`, with `find_crux(mode = "marginal")` resolving the unknown
edges.

## Three modes

`build_multiverse(registry, mode = )` chooses how the collection is handled.

| Mode | What it does | Use it when |
|---|---|---|
| `"exact"` | Keeps every model (matrices up to `materialize_limit`); all results are exact. | Up to some 10^5 to 10^7 models. |
| `"symbolic"` | Never lists models; counts classes exactly from canonical representatives. Results are exact. | Billions of models and beyond (up to 2^127), when per-model output is not needed. Fast when many edges cannot affect adjustment (for example, edges among later variables); for dense theories where every variable may confound, use `"sampled"`. |
| `"sampled"` | Draws `n_sample` models; results are estimates with standard errors and intervals. | The collection is too large to count and you want model-level output (clusters, similarities). |

## Learn more

* `vignette("theoRy")`: getting started.
* `vignette("large-theories")`: exact, sampled and symbolic modes, with timings.
* `vignette("broken-windows")`: six published theories of crime, from claims to adjustment sets.
* `vignette("paper-simulations")`: reproducing the numbers of the AStA paper.

## Data

`asta_table1`, `sim1a`, `sim1b`, `sim2` and `sim3` are the multiverses of the
paper (Table 1 and Simulations 1 to 3). `broken_windows` holds the theories of
the Broken Windows example.

## Previous versions

Version 0.2.0 used a Python backend reached over HTTP. It remains on the
`main` branch and the `v0.2.0-asta` tag, where it serves as the test oracle of
the new engine.

## Funding

This package was developed within the project
"[The Role of Theory in Understanding (and Resolving) the Reproducibility Crisis](https://gepris.dfg.de/project/464546557)".
Nate Breznau, Principal Investigator. Deutsche Forschungsgemeinschaft (German
Research Foundation), Project Number 464546557.
