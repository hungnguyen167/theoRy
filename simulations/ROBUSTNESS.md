# Robustness analyses (reviewer R1, comments 5 and 6)

Script: `simulations/run_robustness.R`. It sources the Simulation 3 definitions from
`simulations/run_simulations.R` (generators, `pair_compat`, the strict qualification
`classify_clusters`), so thresholds and generators are the paper's.

```bash
Rscript simulations/run_robustness.R --cores=8          # full run
Rscript simulations/run_robustness.R --quick --cores=8  # smoke run (5 replicates, ~1 min)
Rscript simulations/run_robustness.R --only=D --cores=8 # rerun a part; updates robustness_summary.json in place
```

Runtime of the full run: 14.5 min on 8 cores (F 0.7 min, A 1.6, B 3.5, C 7.8, D 0.9, E 0.04).
Part D was rerun once with `--only=D` (0.9 min) after a bug in my own `cutree` call (see D); the
committed D files come from that rerun. Output: `simulations/results/v0.3.0/robustness_*.csv`,
`robustness_summary.json`, `simulations/figures/v0.3.0/robustness_*.png`. The CSVs without
`_summary` are per-replicate; the `_summary` CSVs are the tables below (with Wilson 95 % intervals).

Seeds: replicate r = 1..100 uses data seed 1000 + r (1001-1100, as in `run_simulations.R`) and
UMAP `random_state` = the same number, except in C-seeds (random_state 101-120, data seeds 1001-1050).
A1's random prior model: `set.seed(700000 + data seed)`. E: `set.seed(31000 + i)` for registry i,
`32000 + i` for its perturbations. F sampled: sample seeds 5001-5050. The runs use the working tree
as of this session (git dirty; `development`).

Definitions. "Package ghost" = a cluster with `label == "ghost"` from `detect_ghost_clusters(prior_model = )`
(internal compatibility >= 0.6, prior compatibility < 0.4). "Strict" = the paper's qualification
(`classify_clusters`: common gate on within similarity, MAS and identified > 0.60, then reference similarity
< 0.50 and pooled MAS compatibility with the reference group < 0.50). Detection rate = share of replicates
with a strict ghost cluster; precision and recall are those of the strict primary ghost cluster (0 if none).
All runs use min_samples = 4 unless stated; "knee" is `eps = NULL`.

## A. Specificity (false positives on null designs, 100 replicates each)

Share of replicates with at least one ghost cluster. A1: 200 heterogeneous models, prior a random model.
A2: 30 mainstream + 170 heterogeneous, prior = M0001 (mainstream reference).

| design | eps | package label [95 % CI] | strict [95 % CI] | mean clusters | mean noise models |
|---|---|---|---|---|---|
| A1 | knee | 0.12 [0.07, 0.20] | 0.05 [0.02, 0.11] | 3.4 | 3.8 |
| A1 | 0.3 | 0.72 [0.63, 0.80] | 0.39 [0.30, 0.49] | 20.3 | 69.0 |
| A1 | 0.5 | 0.02 [0.01, 0.07] | 0.00 [0, 0.04] | 1.1 | 0.2 |
| A1 | 0.8 | 0.00 [0, 0.04] | 0.00 [0, 0.04] | 1.0 | 0 |
| A2 | knee | 0.08 [0.04, 0.15] | 0.04 [0.02, 0.10] | 4.1 | 3.6 |
| A2 | 0.3 | 0.56 [0.46, 0.65] | 0.35 [0.26, 0.45] | 18.4 | 50.4 |
| A2 | 0.5 | 0.01 [0.00, 0.05] | 0.00 [0, 0.04] | 2.0 | 0.2 |
| A2 | 0.8 | 0.00 [0, 0.04] | 0.00 [0, 0.04] | 2.0 | 0 |

At the paper's eps = 0.5 and at 0.8 the false-positive rate is 0 to 2 % (strict: 0/100 in both designs), and the
knee choice gives 4-5 % strict (8-12 % by the package label alone). The strict qualification removes
roughly half to all of the package-label false positives. At a small fixed eps (0.3) DBSCAN breaks the random
cloud into about 20 small tight clusters and the false-positive rate is large (35-39 % strict, 56-72 % package label);
this is a failure mode of too small an eps, not of the labelling rule, and it is the reason to report the
knee or eps >= 0.5 rather than a small fixed value.

## B. Sensitivity under harder conditions (100 replicates each)

Strict detection rate (mean recall of the primary ghost cluster in parentheses; mean precision at the foot).
Planted ghost size x flip probability; 30 mainstream, the rest heterogeneous (total 200).

| ghost size | flip | detection, eps 0.5 | detection, knee | precision 0.5 / knee |
|---|---|---|---|---|
| 6 | 0.02 | 0.67 (0.67) | 0.84 (0.81) | 0.62 / 0.75 |
| 12 | 0.02 (default) | 1.00 (1.00) | 1.00 (1.00) | 0.95 / 0.96 |
| 24 | 0.02 | 1.00 (1.00) | 1.00 (1.00) | 0.99 / 0.99 |
| 6 | 0.05 | 0.44 (0.44) | 0.71 (0.71) | 0.39 / 0.64 |
| 12 | 0.05 | 1.00 (1.00) | 1.00 (1.00) | 0.94 / 0.95 |
| 24 | 0.05 | 1.00 (1.00) | 1.00 (0.99) | 0.98 / 0.98 |
| 6 | 0.10 | 0.25 (0.25) | 0.41 (0.41) | 0.22 / 0.36 |
| 12 | 0.10 | 0.94 (0.94) | 0.98 (0.98) | 0.86 / 0.91 |
| 24 | 0.10 | 0.99 (0.99) | 1.00 (0.99) | 0.94 / 0.96 |

With 12 or 24 planted models detection is 94-100 % up to a flip probability of 0.10. With 6 models it
degrades with the flip probability (25-67 % at eps 0.5, 41-84 % at the knee). In those failures the planted models
are still clustered together (recall of the cluster holding most of them is about 1.0, see
`robustness_sensitivity_summary.csv`), but the cluster is merged with unrelated heterogeneous models
(best-cluster precision 0.3-0.7 at eps 0.5), so it fails the coherence gate. The knee is
more sensitive than eps = 0.5 for small families. The package-label rate is lower than the strict rate
for large flip probabilities (e.g. 0.66 vs 0.94 for size 12, flip 0.10, eps 0.5): the package's
prior-compatibility < 0.4 cut is stricter than the paper's 0.5 there.

## C. UMAP and DBSCAN settings (default design, one factor at a time)

Detection rate (strict) and mean precision; default = n_neighbors 15, min_dist 0.1, min_samples 4.
100 replicates each, except UMAP seeds (50 replicates x 20 random_state values, scaled down for runtime).

| setting | value | detection, eps 0.5 | precision, eps 0.5 | detection, knee | precision, knee |
|---|---|---|---|---|---|
| n_neighbors | 5 / 10 / 15 / 30 / 50 | 1.00 / 1.00 / 1.00 / 1.00 / 0.99 | 0.95 / 0.95 / 0.95 / 0.96 / 0.95 | 1.00 for all | 0.95 / 0.95 / 0.96 / 0.97 / 0.97 |
| umap_min_dist | 0 / 0.1 / 0.5 | 1.00 / 1.00 / 1.00 | 0.95 / 0.95 / 0.98 | 1.00 / 1.00 / 0.99 | 0.95 / 0.96 / 0.96 |
| min_samples | 3 / 4 / 5 / 10 | 1.00 for all | 0.95 for all | 1.00 for all | 0.96 / 0.96 / 0.95 / 0.95 |
| UMAP seed (20 values) | 101-120 | 1.00 for every seed | 0.953-0.963 | 1.00 for every seed | 0.958-0.967 |

Detection is 99-100 % in every setting. What does change is the cluster structure around it: with
n_neighbors 5 at eps 0.5 there are 8.2 clusters instead of 3.0, with min_dist 0.5 at eps 0.5 18 noise models instead of
0.3, with min_samples 10 at eps 0.5 48 noise models instead of 0.3, and the knee eps moves between 0.33 and 0.67
across min_samples. The 20 UMAP seeds all detect the ghost in all 50 replicates (`robustness_umap_seed_spread.csv`), so
UMAP's random initialisation does not drive the result for this design. The eps = 0.5 sweep is not independent of
min_dist (eps is in embedding units); the knee adapts to it.

## D. Alternative clustering (100 replicates, default design)

Cluster holding most planted ghost models (always contains all or nearly all of them: recall about 1).
"Strict" = share of replicates in which that cluster passes the paper's ghost qualification (hclust and
HDBSCAN labellings are evaluated with the same rule, using similarity profiles for internal and reference
similarity; this was checked against the package's own numbers for the DBSCAN labelling).

| method | clusters | mean size of that cluster | precision | recall | package ghost | strict ghost |
|---|---|---|---|---|---|---|
| DBSCAN on UMAP, eps 0.5 (package) | 3.1 | 12.7 | 0.95 | 1.00 | 0.99 | 1.00 |
| DBSCAN on UMAP, knee (package) | 5.1 | 12.6 | 0.96 | 1.00 | 0.99 | 1.00 |
| hclust average, K = number of DBSCAN clusters | 3.1 | 69.4 | 0.19 | 1.00 | 0.00 | 0.00 |
| hclust average, cut h = 0.3 (similarity 0.7) | 134.2 | 12.2 | 0.98 | 1.00 | 0.99 | 1.00 |
| hclust average, cut h = 0.4 | 64.5 | 13.8 | 0.88 | 1.00 | 0.99 | 0.99 |
| hclust average, cut h = 0.5 | 17.8 | 24.0 | 0.52 | 1.00 | 0.69 | 0.22 |
| hclust average, cut h = 0.6 | 1.0 | 200 | 0.06 | 1.00 | 0.00 | 0.00 |
| HDBSCAN (minPts 4) on the UMAP embedding | 3.0 | 14.3 | 0.94 | 1.00 | 0.98 | 0.99 |
| DBSCAN on UMAP of the kNN graph (`representation = "knn"`), eps 0.5 | 2.4 | 104.7 | 0.34 | 1.00 | 0.36 | 0.33 |
| same, knee | 4.3 | 55.4 | 0.52 | 1.00 | 0.65 | 0.50 |

HDBSCAN on the same embedding gives results close to DBSCAN (0.94 vs 0.95 precision, 99 % vs 100 % strict) without
choosing eps. Average-linkage hclust recovers the family only when the cut height is chosen well (0.3-0.4); cut to the same
number of clusters as DBSCAN it fails completely (the ghost family is merged with most of the heterogeneous models),
and at h = 0.3 it needs 134 clusters, i.e. it works by isolating many singletons. The `representation = "knn"` option (the
default only above 5000 models; used here at N = 200 only for comparison) is clearly worse in this design: with eps = 0.5
and with the knee the ghost cluster absorbs many heterogeneous models, so this option's eps would need re-tuning
and its results at N <= 5000 should not be read as equivalent to the default.
My own first full run lost 3 of the 100 replicates in D because `cutree(h = )` rejected an unsorted
height vector (floating point inversions in the average-linkage tree); the script now applies `cummax` to the heights.

## E. Crux stability (global MAS crux, single edges)

Compared with the full multiverse: (i) fixing one additional free edge to a random status (done by
excluding the models with the other status; the fixed edge stays in the perturbed ranking, with Delta U = 0); (ii) a random 50 % subsample of models via `exclude_models`. Sim 2 registry (16 models, 4 free
edges): all 8 single-edge fixings and 100 subsamples. 100 random registries (8-10 nodes, 4-8 free edges, other
edges randomly required/forbidden, exposure-outcome edge required), 10 perturbations each (1000 per type).
"Top edge kept" = the perturbed top-ranked set intersects the original top-ranked set; Spearman is over single-edge
Delta U and is undefined when either ranking is constant (all Delta U equal, mostly zero).

| registry | perturbation | runs | baseline has a non-zero crux | Spearman defined | mean Spearman | share rho >= 0.8 | top edge kept | identical first row |
|---|---|---|---|---|---|---|---|---|
| Sim 2 | fix one extra edge | 8 | 100 % | 75 % | 1.00 | 100 % | 100 % | 100 % |
| Sim 2 | 50 % subsample | 100 | 100 % | 100 % | 1.00 | 100 % | 100 % | 100 % |
| random | fix one extra edge | 1000 | 61 % | 54 % | 0.90 | 82 % | 96.4 % | 88.8 % |
| random | 50 % subsample | 1000 | 61 % | 61 % | 0.98 | 97 % | 98.8 % | 96.6 % |

(Shares of rho >= 0.8 are over the defined cases.)

**Correction after code review (2026-12-11).** "Top edge kept" counts a perturbed ranking in which every Delta U is 0
as agreement, because all edges then tie at the top, and "identical first row" depends on the tie-break by component
id. Counting only runs where both rankings are informative (some Delta U > 0): Sim 2 fixings 6 of 8 (fixing X2 -> X1
itself removes all disagreement), top kept 100 %, Spearman 1.00; random registries, fixings 536 of 1000, top kept
93.3 %, mean Spearman 0.90; subsamples 610 of 1000, top kept 98.0 %, mean Spearman 0.98. These conditional rates
are the ones the paper reports.

In Sim 2 the top crux edge (X2 -> X1) is unchanged by every perturbation that leaves a ranking. In random registries the ranking is largely preserved, but 39 % of them have no informative MAS
crux at all (all Delta U = 0), so this analysis is only informative for the other 61 %; among those the top edge is kept in
94 % (93 % when the perturbed ranking must also be informative) of single-edge fixings and 98 % of subsamples. Three of the 1000 + 1000 comparisons had a negative Spearman correlation.
This tests perturbations of the model set, not of other modelling choices (timing options, bidirected edges, the
3-status representation), which were not run.

## F. Scaling and sampled-mode accuracy

Complete-DAG multiverses (2^k models) from the benchmark registries in `data-raw/benchmarks/registries/`
(`sparse_kXX`, `dense_kXX`, default `edge_statuses`, 8 nodes or more), one fresh R process per case, 60 GB address-space
limit, 15 minute timeout. Times are seconds, one run each, machine otherwise idle; `peak RSS` = `VmHWM` of the
process (including package load, ~150 MB).

| k | models | sparse: classes | sparse: build+profiles+compat+crux (s) | sparse: peak RSS (MB) | dense: classes | dense: total (s) | dense: peak RSS (MB) |
|---|---|---|---|---|---|---|---|
| 8 | 256 | 7 | 0.02 | 152 | 6 | 0.02 | 152 |
| 10 | 1,024 | 4 | 0.02 | 153 | 8 | 0.02 | 153 |
| 12 | 4,096 | 5 | 0.03 | 157 | 1 | 0.03 | 156 |
| 14 | 16,384 | 1 | 0.08 | 182 | 95 | 0.20 | 194 |
| 16 | 65,536 | 2 | 0.34 | 350 | 4 | 0.33 | 350 |
| 18 | 262,144 | 1 | 1.31 | 164 | 471 | 4.41 | 232 |
| 20 | 1,048,576 | 3 | 6.12 | 215 | 10 | 5.59 | 215 |

Total time grows roughly linearly in the number of models (k = 16 to 20: 0.3 s to 6 s), and no
case failed or hit a limit up to 2^20 models. These registries have very few profile classes (1-471), which is
what makes them cheap; the 0312 benchmark's slow cases (about 900 classes at k = 17, 3-status models) are a harder test and were not
rerun, so these numbers are a best case for complete-DAG multiverses, not a worst case. Peak RSS at k = 16 (350 MB) is higher than at
k = 18 and 20 because multiverses up to 1e5 models are materialised (`materialize_limit`) while larger ones stay in product form.
Not tested: more than 8 variables in the detection analyses (the ghost design stays at 8 nodes / 28 edges; the scaling cases
only test the engine).

Sampled mode at k = 16 (exact reference from the full 65,536-model multiverse; 50 sample seeds, 95 % intervals,
sampling without replacement):

| family | n | metric | exact | mean abs error | CI coverage | mean CI width |
|---|---|---|---|---|---|---|
| dense | 1000 | similarity | 0.5059 | 0.00013 | 0.98 | 0.0008 |
| dense | 5000 | similarity | 0.5059 | 0.00003 | 0.96 | 0.0001 |
| dense | 1000 | MAS | 0.7812 | 0.0117 | 0.94 | 0.061 |
| dense | 5000 | MAS | 0.7812 | 0.0055 | 1.00 | 0.026 |
| dense | 1000 | identified | 0.3164 | 0.0153 | 0.92 | 0.069 |
| dense | 5000 | identified | 0.3164 | 0.0066 | 0.92 | 0.030 |
| sparse | 1000 | similarity | 0.5479 | 0.00012 | 0.98 | 0.0007 |
| sparse | 5000 | similarity | 0.5479 | 0.00002 | 0.96 | 0.0001 |
| sparse | 1000 | identified | 0.5625 | 0.0148 | 1.00 | 0.080 |
| sparse | 5000 | identified | 0.5625 | 0.0069 | 0.96 | 0.035 |
| sparse | 1000 / 5000 | MAS | 1.0000 | 0 | 1.00 (trivial) | 0 |

Similarity is estimated to better than 1e-3 at n = 1000, and the error shrinks roughly as 1/sqrt(n)
for MAS and identified. Coverage of the 95 % intervals is 92-100 % in every cell (with 50 seeds the binomial
standard error is about 3 points); the lowest value, 0.92 for the identified rate in the dense family (both sample
sizes), is in the range expected for a 95 % interval but is slightly on the low side, and I would not claim more
than "close to nominal". The sparse MAS rate is exactly 1 in this registry, so its coverage is uninformative.
