"""Deterministic generator of synthetic benchmark registries (Phase 3, WP B).

Usage: python data-raw/benchmarks/make_registries.py
Writes data-raw/benchmarks/registries/<family>_k<kk>.json and manifest.json.
Pure standard library (no engine needed). Seed: SEED below, plus (family, k).

Construction rules
------------------
Exposure X and outcome Y; fixed edge X -> Y (fixed_status "causal").
A directed edge u -> v is only created if tau(u) < tau(v) for some choice of
times (spec 1.1); it is "free" (statuses causal/unknown/non-causal) unless
fixed. Time order of the nodes is a seeded random permutation with X before Y.
Node times are even integers 2,4,6,... (position * 2).

sparse(k):  p = ceil(k/2) covariates W1..Wp, k free directed edges among
            time-eligible pairs (excluding X -> Y). Every covariate gets at
            least one edge (coverage first, then random fill). 3^k models.
dense(k):   p = smallest p >= 1 with C(p+2,2) - 1 >= k (pairs excluding X->Y);
            k free directed edges drawn from all eligible pairs, so the
            density k / #pairs is high (1 when k fills the pairs).  3^k models.
mixed(k):   k = total number of free edges (directed + bidirected). Two
            bidirected free edges if k >= 6, one if k >= 2, else none.
            Optional nodes: O1 if k >= 3, O2 if k >= 6 (each with one free
            directed edge to/from a core node). One covariate (W1, if
            present) has two timing options (own time, and a time just after
            another node). The remaining directed free edges are sparse-style
            on the core covariates, p = ceil(k_core/2).
"""
from __future__ import annotations

import itertools
import json
import math
import random
from pathlib import Path

SEED = 20261203
OUT = Path(__file__).resolve().parent / "registries"

KS = {"sparse": range(1, 21), "dense": range(1, 21), "mixed": range(1, 13)}


def rows_from(nodes, dedges, fixed, bedges, desc="synthetic"):
    """nodes: ordered names; dedges: (u,v) directed; fixed: set of (u,v);
    bedges: (u,v) bidirected. Returns registry records (spec 1.1 order)."""
    rows, cid = [], 0
    cmap = {}

    def add(**kw):
        nonlocal cid
        cid += 1
        r = dict(comp_id=f"C{cid:04d}", type=kw["type"], source=kw["source"],
                 target=kw.get("target"), direction=kw.get("direction"),
                 description=kw["description"], fixed_status=kw.get("fixed_status"),
                 observed=True)
        rows.append(r)
        return r["comp_id"]

    for n in nodes:
        cmap[n] = add(type="node", source=n, description=n)
    for u, v in dedges:
        add(type="edge", source=u, target=v, direction="->",
            description=f"{u} -> {v}", fixed_status="causal" if (u, v) in fixed else None)
    for u, v in bedges:
        a, b = sorted((u, v))
        add(type="edge", source=a, target=b, direction="<->",
            description=f"{a} <-> {b}")
    return rows


def count_models(nodes, timing, optional, dedges, fixed, bedges):
    """Model count of the generated multiverse per spec section 2
    (python_ineligible=False) and per the Python engine (True: a free
    time-ineligible edge has statuses {unknown, non-causal})."""
    req = [n for n in nodes if n not in optional]
    totals = {}
    for py in (False, True):
        tot = 0
        for r in range(len(optional) + 1):
            for sub in itertools.combinations(optional, r):
                P = set(req) | set(sub)
                pl = [n for n in nodes if n in P]
                for tv in itertools.product(*[timing[n] for n in pl]):
                    t = dict(zip(pl, tv))
                    c, ok = 1, True
                    for (u, v) in dedges:
                        if u in P and v in P:
                            if t[u] < t[v]:
                                c *= 1 if (u, v) in fixed else 3
                            elif (u, v) in fixed:
                                ok = False
                            else:
                                c *= 2 if py else 1
                    if not ok:
                        continue
                    for (u, v) in bedges:
                        if u in P and v in P:
                            c *= 2
                    tot += c
        totals[py] = tot
    return totals[False], totals[True]


def eligible_pairs(order, skip=(("X", "Y"),)):
    return [(order[i], order[j]) for i in range(len(order))
            for j in range(i + 1, len(order)) if (order[i], order[j]) not in skip]


def pick_edges(rng, pairs, k, cover):
    """k distinct pairs; first make every node in `cover` appear in an edge."""
    chosen, pool = [], list(pairs)
    for w in cover:
        if len(chosen) >= k:
            break
        if any(w in e for e in chosen):
            continue
        cand = [e for e in pool if w in e and e not in chosen]
        chosen.append(rng.choice(cand))
    rest = [e for e in pool if e not in chosen]
    rng.shuffle(rest)
    chosen += rest[: k - len(chosen)]
    assert len(chosen) == k, (k, len(chosen), len(pairs))
    return chosen


def time_order(rng, covs):
    """Random order with X before Y."""
    names = ["X", "Y"] + covs
    while True:
        o = names[:]
        rng.shuffle(o)
        if o.index("X") < o.index("Y"):
            return o


def build(family, k, rep=0):
    """family may carry the suffix `_conf` (Phase 4): the random order is replaced by "all covariates (and
    optional nodes) first in random order, then X, then Y", so that every covariate can be an ancestor of
    X and Y (the case where the relevance rule saves little)."""
    conf = family.endswith("_conf")
    base = family[:-5] if conf else family
    """rep = 0 is the original registry of Phase 3 (unchanged); rep >= 1 re-draws the random
    time order and the random edges with the same rule (Phase 4: replicates of larger k)."""
    rng = random.Random(f"{SEED}-{family}-{k}" if rep == 0 else f"{SEED}-{family}-{k}-r{rep}")
    optional, bedges, extra = [], [], {}
    family_full, family = family, base
    if family == "sparse":
        p = math.ceil(k / 2)
    elif family == "dense":
        p = 1
        while math.comb(p + 2, 2) - 1 < k:
            p += 1
    else:
        nb = 2 if k >= 6 else (1 if k >= 2 else 0)
        no = 2 if k >= 6 else (1 if k >= 3 else 0)
        kcore = k - nb - no
        p = max(1, math.ceil(kcore / 2))
    covs = [f"W{i}" for i in range(1, p + 1)]
    if family == "mixed":
        optional = [f"O{i}" for i in range(1, no + 1)]
        order = time_order(rng, covs + optional)
    else:
        order = time_order(rng, covs)
    if conf:
        rest = [n for n in order if n not in ("X", "Y")]
        order = rest + ["X", "Y"]
    time1 = {n: 2 * (i + 1) for i, n in enumerate(order)}
    timing = {n: [t] for n, t in time1.items()}
    pairs = eligible_pairs(order)
    if family == "mixed":
        # optional node edges first (one each), then core edges
        d = []
        for o in optional:
            cand = [e for e in pairs if o in e and not any(
                x in optional and x != o for x in e)]
            d.append(rng.choice(cand))
        core_pairs = [e for e in pairs if not any(x in optional for x in e)]
        d += pick_edges(rng, core_pairs, kcore, covs)
        # bidirected among core nodes (distinct from nothing in particular)
        core_nodes = [n for n in order if n not in optional]
        allb = [tuple(sorted(e)) for e in itertools.combinations(core_nodes, 2)
                if set(e) != {"X", "Y"}]
        rng.shuffle(allb)
        bedges = allb[:nb]
        # one covariate with two timing options: own time, or just after another
        # node's slot (odd time) so the relative order flips
        flex = covs[0]
        others = [n for n in order if n != flex]
        j = rng.choice(others)
        alt = time1[j] + 1
        if alt != time1[flex]:
            timing[flex] = sorted({time1[flex], alt})
        extra["flex_node"] = flex
        dedges = d
        nodes_all = order
    else:
        dedges = pick_edges(rng, pairs, k, covs if family == "sparse" else [])
        nodes_all = order
    # with flex timing, an edge u->v is in the registry if eligible for some times
    # (all dedges chosen above are eligible at the base times, so they are).
    # canonical order: nodes sorted input order (X, Y, covariates, optionals)
    nodes = ["X", "Y"] + covs + optional
    dedges_sorted = [("X", "Y")] + sorted(dedges, key=lambda e: (nodes.index(e[0]), nodes.index(e[1])))
    bed_sorted = sorted(bedges)
    rows = rows_from(nodes, dedges_sorted, {("X", "Y")}, bed_sorted)
    n_spec, n_py = count_models(nodes, timing, optional, dedges_sorted, {("X", "Y")}, bed_sorted)
    n_free = len(dedges) + len(bedges)
    assert n_free == k, (family, k, n_free)
    return dict(
        name=f"{family_full}_k{k:02d}" if rep == 0 else f"{family_full}_k{k:02d}_r{rep}", family=family_full, k=k, rep=rep,
        seed=SEED,
        exposure="X", outcome="Y", registry=rows, timing=timing,
        optional_nodes=optional, n_nodes=len(nodes), n_free_directed=len(dedges),
        n_free_bidirected=len(bedges), n_eligible_pairs=len(pairs),
        n_models_spec=n_spec, n_models_python=n_py, **extra)


def main():
    """No arguments: the Phase 3 registries (registries/). Phase 4 (larger k, replicates):
    python make_registries.py --out registries_large --ks sparse:21-40 dense:21-24 mixed:13-24 --reps 0-2
    (rep 0 is the generator's own draw for (family, k); reps >= 1 are further draws with the same rule.)"""
    import argparse
    ap = argparse.ArgumentParser()
    ap.add_argument("--out", default=None)
    ap.add_argument("--ks", nargs="*", default=None, help="family:lo-hi")
    ap.add_argument("--reps", default="0-0")
    a = ap.parse_args()
    out = Path(a.out) if a.out else OUT
    if not out.is_absolute():
        out = Path(__file__).resolve().parent / out
    out.mkdir(parents=True, exist_ok=True)
    ks_map = KS
    if a.ks:
        ks_map = {}
        for item in a.ks:
            fam, rng_ = item.split(":")
            lo, hi = rng_.split("-")
            ks_map[fam] = range(int(lo), int(hi) + 1)
    r0, r1 = (int(x) for x in a.reps.split("-"))
    man = []
    for fam, ks in ks_map.items():
        for k in ks:
            for rep in range(r0, r1 + 1):
                d = build(fam, k, rep)
                json.dump(d, open(out / f"{d['name']}.json", "w"), indent=1)
                man.append({x: d[x] for x in ("name", "family", "k", "rep", "n_nodes", "n_free_directed",
                                               "n_free_bidirected", "n_models_spec", "n_models_python")})
                print(man[-1])
    json.dump(man, open(out / "manifest.json", "w"), indent=1)


if __name__ == "__main__":
    main()
