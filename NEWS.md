# theoRy 0.3.0

A rewrite of the package around a native engine. The Python backend and all
functions that called it are gone; theoRy is now R plus compiled C++ (cpp11)
and needs no server.

## Models are complete graphs

* `build_multiverse()` now defaults to `edge_statuses = c("causal",
  "non-causal")`: every model is a complete directed acyclic graph.
  Uncertainty lives in the registry (open edges) and in theories (the set of
  models that agree with a theory's claims), not in a third edge state.
  `"unknown"` is still accepted to reproduce version 0.2.0 and the AStA
  paper. `"non-causal"` means no direct causal effect (the edge is absent).
* `find_crux()` and `analyze_theory()` default to `mode = "global"`.
  `mode = "marginal"` resolves "unknown" edges and now gives an informative
  error on a multiverse without them, instead of returning no rows.
* Crux and zone-crux rows with equal values share a rank (printed `3=`) and
  are flagged in a new `tied` column; `plot_crux_ranking()` notes ties.
* Joint crux output (`set_size >= 2`) gains `synergy`: the joint gain minus
  the sum of the members' single-edge gains (positive: the edges are worth
  more together; zero: additive; negative: they overlap). Sets are ranked by
  joint gain, then by synergy.
* `build_component_registry(include_bidirectional = TRUE)` now adds a free
  `<->` (possible unobserved common cause) for every pair of nodes, with no
  timing rule (0.2.0: only pairs that could share a time point). A `<->` is
  independent of the directed edge between the same nodes, so `X -> Y` with
  `X <-> Y` (a confounded effect) is a model. Single pairs are stated as
  `<->` constraints; `"forbid"` removes pairs.
* Models with no minimal adjustment set are reported as having "no common
  minimal adjustment set" (in `mas_zones()`, `profile_models()` and
  `analyze_theory()`).

## New

* `registry_from_theories()` builds a registry from a list of theories,
  each given as the causal edges it claims: edges all theories agree on are
  fixed, disputed edges are left open, and edges no theory claims are left
  out. `silent = "open"` reads an edge a theory does not mention as no
  claim rather than a denial: an edge is then fixed only if every theory
  asserts it, and a theory that claims the reverse edge denies it. Theory-specific times become timing options. A
  warning names any theory that explicitly denies the exposure -> outcome
  edge, which is always causal.
* `theory_models()` returns the models that agree with a theory's claims (its
  region); `theory_adjustment_sets()` the adjustment sets valid in every one
  of them, with the minimal ones flagged. A multiverse built from a
  `registry_from_theories()` registry keeps the theories.
* `detect_ghost_clusters()` chooses DBSCAN's `eps` from the data by default
  (`eps = NULL`: the knee of the k-nearest-neighbour distance curve of the
  embedding); the value used is in `diagnostics$eps` and printed.
* Dataset `broken_windows` (six theories of neighbourhood disorder and
  crime, with a panel-design variant) and the vignette
  `vignette("broken-windows")`, which builds their multiverse, maps each
  theory to its region of models, and derives safe adjustment sets and
  discriminating tests.

* `build_multiverse()` expands a registry into the multiverse of causal
  models, in `"exact"`, `"sampled"` (estimates with standard errors) or
  `"symbolic"` (exact counting without listing models, up to 2^127 models)
  mode. `as_multiverse()` builds one from edited model records,
  `exclude_models()` removes models, `multiverse_models()` lists them.
* `profile_models()`, `compatibility()` and `find_crux()` compute classes,
  the three compatibility measures and the crux (marginal or global, single
  edges or joint sets) from class counts, without an N x N dyad matrix.
  `profile_models()` also reports the most common minimal adjustment set.
* `component_disagreement()` (per-edge status counts and a disagreement
  index), `structural_similarity()` (to a reference model, within groups,
  overall), `compare_models()` and `dyad_table()` (brute-force inspection of
  pairs).
* `mas_zones()` divides the multiverse by adjustment sets (greedy cover by
  minimal sets, or with `type = "valid"` by every valid adjustment set, valid
  in all completions of a partial model); `zone_crux()` ranks the edges that
  decide the zone (Cramér's V, normalised mutual information);
  `plot_mas_zones()`. All three modes.
* `analyze_theory()` is rewritten as a wrapper of the above and returns a
  `theory_analysis` object.
* S3 classes `theory_multiverse`, `theory_profiles`, `theory_compatibility`,
  `theory_crux`, `theory_clusters`, `theory_zones`, `theory_zone_crux`,
  `theory_analysis` with `print()`,
  `summary()`, `format()` and `length()` methods.
* `plot_crux_ranking()` (was `plot_lynchpin_ranking()`).
* Datasets `asta_table1`, `sim1a`, `sim1b`, `sim2`, `sim3`.
* `build_component_registry()` is pure R.
* `detect_ghost_clusters()` runs in R and C++ with UMAP (`uwot`) and DBSCAN
  (`dbscan`). By default (`representation = "auto"`) it embeds each model's
  similarity profile, as 0.2.0 did, up to `profile_max` (5000) models. Above
  that it embeds an exact C++ nearest-neighbour graph of the claim table, which
  needs no N x N matrix but is more sensitive to `eps`.
  `plot_cluster_embedding()` now colours every cluster by its label.

## Removed

* The Python engine, `start_theory_engine()` and `stop_theory_engine()`.
* `build_dyad_matrix()`, `expand_model_states()`, `compute_delta_u()`
  (use `build_multiverse()`, `dyad_table()`, `find_crux()`).
* `build_symbolic_multiverse()`, `compare_symbolic_theory()`,
  `compute_symbolic_delta_u()` (use `build_multiverse(mode = "symbolic")`).
* The `run_simulation*()` family and the plots that displayed its results:
  `plot_simulation()`, `plot_simulation_showcase()`,
  `plot_consensus_contrast()`, `plot_compatibility_timeline()`,
  `plot_compatibility_shift()`. The simulations of the paper are available as
  datasets.
* Dependencies on `arrow`, `digest`, `dplyr`, `ggdag`, `httr2`, `magrittr`,
  `processx`, `ragg`, `stringr`, `tibble`, `tidyr`.

## Changed

* `analyze_theory()` takes a registry (or a multiverse) instead of node
  names, no longer needs a running engine, and its `mode` values are
  `"exact"`, `"sampled"` and `"symbolic"`.
* "MAS enabling most compatibility" is no longer reported; only the most
  common MAS is.
* `plot_dyad_heatmap()` and `plot_clustered_dyad_heatmap()` cap the number of
  models drawn.

Version 0.2.0 (Python backend) remains available as tag `v0.2.0-asta`.
