# simulations/

Simulations of the AStA paper.

* `run_simulations.R` is the current pipeline (theoRy 0.3.0, complete DAGs). It is
  the R port of `scripts/run_simulations.py`.
* `scripts/run_simulations.py` and the files directly in `results/` and `figures/`
  are the 0.2.0 run (Python engine, tag `v0.2.0-asta`). They are kept for
  comparison and no longer run on this branch.

## Running

From the repository root:

```bash
Rscript simulations/run_simulations.R             # full run, 100 replicates (about 100 s on 8 cores)
Rscript simulations/run_simulations.R --quick     # smoke run, 5 replicates (about 30 s)
Rscript simulations/run_simulations.R --legacy    # also run the 0.2.0 representation (unknown edges)
Rscript simulations/run_simulations.R --only=1,3  # subset of simulations
Rscript simulations/run_simulations.R --cores=1   # no parallelism (sim 3 replicates take about 10 min)
```

Needs `devtools` (or an installed theoRy), `jsonlite`, `uwot`, `dbscan`. Seed 42; the
replicate seeds are 1001 to 1100 as before. Results are reproducible run to run
(checked with `cmp` on the reliability file). R's RNG differs from numpy's, so the
numbers agree with the 0.2.0 outputs in design, not bit for bit. Wall time of the
full run with `--legacy` on 8 cores: simulation 1 about 1 s, simulation 2 under 1 s,
simulation 3 about 99 s; the legacy runs add under 1 s.

## Outputs (`results/v0.3.0/`, `figures/v0.3.0/`)

Same file names as in 0.2.0; `_legacy` marks the `--legacy` versions.

| File | Content |
|---|---|
| `simulation_1{a,b}_consensus_summary.csv` | similarity, MAS and identified compatibility per neighbourhood |
| `simulation_1{a,b}_consensus_sampling_summary.csv` | census and the seed-42 sample of 20 completion blocks |
| `simulation_1{a,b}_consensus_sampling_reliability.csv` | 100 samples of 20 blocks, with errors against the census |
| `simulation_1_consensus_summary.csv` | 1A and 1B side by side |
| `simulation_1_consensus_crux.csv` | top 3 single-edge crux rows per measure (extra, not in the 0.2.0 script) |
| `simulation_1_consensus_results.json` | design, tables, reliability summary |
| `simulation_2_crux_summary.csv` | single-edge crux, three measures, with `rank` and `tied` |
| `simulation_2_crux_joint.csv` | sets of 2 and 3 edges: `delta_u_joint`, `synergy`, assignment |
| `simulation_2_crux_results.json` | the same plus baselines |
| `simulation_3_ghost_summary.csv` | seed-42 runs: Python sweep (0.20, 0.35, 0.50), knee eps, extended sweep, min_samples 10 |
| `simulation_3_ghost_cluster_qualification.csv` | per-cluster audit (strict labels, within and reference MAS and identified) for every seed-42 configuration |
| `simulation_3_ghost_reliability.csv` | 100 replicates for each of eps 0.20, 0.25, 0.30, 0.35, 0.40, 0.50 and the knee |
| `simulation_3_ghost_results.json` | design, seed-42 validation, gates, reliability summary per setting |
| `simulation_metadata.json` | package version, git commit, seed, session info, run time, every design check, headline numbers |
| `figure_1_consensus_neighborhoods`, `figure_2_phase_transition`, `figure_3_ghost_discovery`, `figure_3b_ghost_embedding_knee`, `figure_3c_ghost_reliability_by_eps` (png, svg) | figures (base R); 1, 3b and 3c are new |

Checks that the Python script enforced with exceptions (gates, counts) are recorded
in `simulation_metadata.json` under `checks` and printed as `CHECK FAILED`; the run
does not stop when a check fails.

## Translation to complete DAGs

All models are complete DAGs (`edge_statuses = c("causal", "non-causal")`). Decisions:

1. **Simulation 1, partial theories dropped.** The 0.2.0 multiverse had 128 resolved
   models plus 64 partial theories (the focal edge `unknown`), one per context,
   grouped in completion blocks of 3 (focal off, focal on, partial). An `unknown`
   edge is now the edge free across models, which is what the two resolved models of
   a block already express. The partial theory has no complete-DAG meaning and is
   dropped: 128 models, blocks of 2. Neighbourhoods (same context departures 1, 2,
   3, 6; blocks 7, 22, 42, 64) have 14, 44, 84, 128 models and 182, 1,892, 6,972,
   16,256 ordered pairs (0.2.0: 21, 66, 126, 192). Sampling draws 20 of 64 blocks
   without replacement, giving 40 models (0.2.0: 60). The registry and the multiverse
   come from `build_component_registry()` (`require` for the fixed edges, `allow`
   for the 7 variable ones) and `build_multiverse()`; the context of a model is
   read from its status matrix. `--legacy` rebuilds the 192-model multiverse with
   `as_multiverse()` and reproduces the 0.2.0 neighbourhood numbers exactly.
2. **Simulation 2.** The seeded theory (`seed_theory`) with four `unknown` edges
   (X2->X1, X2->X3, X1->X4, X4->X3) and six fixed causal edges becomes the registry
   with those four edges free: 2^4 = 16 complete models instead of 3^4 = 81, and
   the global crux instead of the marginal one. Pairs and triples are added with
   synergy. `--legacy` gives the 81-model marginal version and reproduces the
   0.2.0 numbers exactly.
3. **Simulation 3 needed no translation**: the Python design already used complete
   DAGs (causal / non-causal for every timing-forward edge). Models are generated
   with the same algorithm (families mainstream 30, ghost 12, heterogeneous 158;
   2 % flips; protected edges; fixed X1->Y; duplicates redrawn). The prototype
   contract (13/13 causal edges, MAS {X3} versus {X2,X3}) is checked.
4. **Bidirected edges** are never used (as in the Python registries).
5. **Crux**: `mode = "global"`; `rank` and `tied` kept; ties are reported, not
   broken. The 1A/1B/2 crux tables are new for 1A/1B.
6. **Ghost clusters**: `detect_ghost_clusters()` with its default
   `representation = "auto"`, which for 200 models embeds the similarity profiles
   (each model's similarities to all models, Euclidean UMAP, DBSCAN): the 0.2.0
   method. On the same matrices, R (uwot) and Python (umap-learn) agree within
   sampling error. The Python strict
   qualification (within similarity, MAS and identified all > 0.60; mainstream if
   similarity to M0001 > 0.50; ghost if < 0.50 and pooled MAS compatibility with
   the reference cluster < 0.50; otherwise fragmented) is re-implemented on top of
   `cluster_contrast` plus a pair table built from `profile_models()` classes (checked
   against `compatibility()`). The package's own labels (0.6 / 0.4) are kept in the
   column `package_label`. No dyad is ever "unavailable" (all models are complete), so
   the unavailable-dyad conditions are trivially met.
7. **Eps**: the Python values 0.20, 0.35, 0.50 (min_samples 4; secondary
   min_samples 10 at eps 0.50) are kept, and the knee eps (`eps = NULL`, 0.387 for
   seed 42) plus an extended sweep (0.25 to 0.80) are added. Figure 3 keeps the 0.35 embedding; 3b shows the knee. Reliability is
   reported for every eps of the sweep and for the knee.
8. **Not ported**: sha256 manifest, staging and rollback, source hashes, the
   `verify_outputs.py` contract, the historical baseline JSON, per-model embeddings in
   JSON, Python figure styling (matplotlib), hard failure on a failed gate.

## Known differences to remember when comparing with 0.2.0

* 1A MAS rate and 1B identified rate differ in level because of the 128-model design
  (see item 1), not only because of the engine.
* Simulation 3 at seed 42: the strict eps = 0.20 now recovers all 12 planted
  models (0.2.0: 10 of 12), so the "strict eps under-recovers" showcase check fails.
  Over 100 replicates, eps = 0.20 still under-recovers (90/100 detected, mean recall
  0.88); eps 0.25 to 0.50 and the knee detect 100/100 (precision 0.95 to 0.97,
  exact recovery 0.58 to 0.67; 0.2.0 at eps 0.50: 100/100, 0.964, 0.62).
  `simulation_3_ghost_results.json` (`reliability_summary`) has the numbers.
