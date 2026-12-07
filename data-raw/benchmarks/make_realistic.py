"""Family "realistic" for bench_symbolic.R (Phase 4, relevance refinement): the realistic social-science case.
Order in time: c confounders C1..Cc (distinct times, all before X), X, nm mediators M1..Mnm (between X and Y), Y.
Every time-eligible pair except X -> Y is an uncertain directed edge (statuses causal / unknown / non-causal),
X -> Y is fixed causal. Replicate rep: nm = 2 (rep 0), 1 (rep 1), 3 (rep 2). k = C(c + nm + 2, 2) - 1.

Usage: python make_realistic.py [cmax]   (appends to registries_large/ and its manifest.json)
"""
import json
import sys
from pathlib import Path

from make_registries import SEED, count_models, rows_from

OUT = Path(__file__).resolve().parent / "registries_large"
NM = {0: 2, 1: 1, 2: 3}


def build(c, rep):
    nm = NM[rep]
    order = [f"C{i}" for i in range(1, c + 1)] + ["X"] + [f"M{i}" for i in range(1, nm + 1)] + ["Y"]
    time1 = {n: 2 * (i + 1) for i, n in enumerate(order)}
    timing = {n: [t] for n, t in time1.items()}
    pairs = [(order[i], order[j]) for i in range(len(order)) for j in range(i + 1, len(order)) if (order[i], order[j]) != ("X", "Y")]
    nodes = ["X", "Y"] + [n for n in order if n not in ("X", "Y")]
    dedges = [("X", "Y")] + sorted(pairs, key=lambda e: (nodes.index(e[0]), nodes.index(e[1])))
    rows = rows_from(nodes, dedges, {("X", "Y")}, [])
    n_spec, n_py = count_models(nodes, timing, [], dedges, {("X", "Y")}, [])
    k = len(pairs)
    name = f"realistic_k{k:02d}" if rep == 0 else f"realistic_k{k:02d}_r{rep}"
    return dict(name=name, family="realistic", k=k, rep=rep, seed=SEED, exposure="X", outcome="Y", registry=rows,
                timing=timing, optional_nodes=[], n_nodes=len(nodes), n_free_directed=k, n_free_bidirected=0,
                n_eligible_pairs=k, n_models_spec=n_spec, n_models_python=n_py)


if __name__ == "__main__":
    cmax = int(sys.argv[1]) if len(sys.argv) > 1 else 7
    man = json.load(open(OUT / "manifest.json"))
    man = [m for m in man if m["family"] != "realistic"]
    for rep in NM:
        for c in range(1, cmax + 1):
            d = build(c, rep)
            json.dump(d, open(OUT / f"{d['name']}.json", "w"), indent=1)
            man.append({x: d[x] for x in ("name", "family", "k", "rep", "n_nodes", "n_free_directed", "n_free_bidirected",
                                           "n_models_spec", "n_models_python")})
            print(man[-1])
    json.dump(man, open(OUT / "manifest.json", "w"), indent=1)
