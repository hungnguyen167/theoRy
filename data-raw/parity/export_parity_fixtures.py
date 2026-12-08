"""Export parity fixtures from the Python engine (the oracle) for the R port.

Usage (from anywhere):
    LD_PRELOAD=/usr/lib/x86_64-linux-gnu/libstdc++.so.6 \
      python data-raw/parity/export_parity_fixtures.py [name ...]
Writes tests/testthat/fixtures/parity/<name>.json for table1, sim1a, sim1b,
sim2, sim3 (schema: docs/internal/0312-phase2-plan.md). Backend: dagitty.
Sim 1 multiverses come from simulations/scripts/run_simulations.py
(imported; its private helpers are used directly).
"""
# NOTE (theoRy 1.0.0): inst/python was removed from the package. This script needs the
# Python oracle of tag v0.2.0-asta. Check it out as a worktree, e.g.
#     git worktree add ../theoRy-asta v0.2.0-asta
# and point THEORY_PY_ORACLE at its inst/python (default: ../theoRy-asta/inst/python).
from __future__ import annotations

import json
import math
import sys
import time
import traceback
from pathlib import Path

import numpy as np

REPO = Path(__file__).resolve().parents[2]

import os as _os

ORACLE = Path(_os.environ.get("THEORY_PY_ORACLE", str(REPO.parent / "theoRy-asta" / "inst" / "python")))
sys.path.insert(0, str(ORACLE))
sys.path.insert(0, str(REPO / "simulations" / "scripts"))
OUT = REPO / "tests" / "testthat" / "fixtures" / "parity"
RES = REPO / "simulations" / "results"

from dyadic.causal import CausalWrapper  # noqa: E402
from dyadic.engine import DyadicEngine  # noqa: E402
from registry.builder import ComponentRegistryBuilder  # noqa: E402
from registry.loader import RegistryLoader  # noqa: E402
from simulation.delta_u import DeltaUEngine  # noqa: E402
from state.expander import ModelStateExpander  # noqa: E402
from state.semantics import compare_structural_claims  # noqa: E402
from state.tensor import StateTensor  # noqa: E402

METRICS = {"similarity": "similarity_rate", "mas": "mas_compatible",
           "identified": "identified_compatible"}
X, Y = "X1", "Y"


def jsonable(v):
    if isinstance(v, dict):
        return {str(k): jsonable(x) for k, x in v.items()}
    if isinstance(v, (list, tuple)):
        return [jsonable(x) for x in v]
    if isinstance(v, (set, frozenset)):
        return sorted(jsonable(x) for x in v)
    if isinstance(v, np.generic):
        v = v.item()
    if isinstance(v, float) and (math.isnan(v) or math.isinf(v)):
        return None
    return v


def registry_records(reg):
    return jsonable(reg.data.astype(object).where(reg.data.notna(), None).to_dict("records"))


def fmt_sets(s):
    return None if s is None else sorted(sorted(x) for x in s)


# ---------------------------------------------------------------- sources
def src_table1():
    nodes = [dict(name="X1", timing=2), dict(name="X2", timing=2),
             dict(name="X3", timing=1), dict(name="Y", timing=3)]
    cons = [dict(source="X3", target="X2", direction="->", rule="require"),
            dict(source="X2", target="Y", direction="->", rule="require")]
    reg = ComponentRegistryBuilder.from_nodes(nodes, include_bidirectional=True,
                                              constraints=cons, exposure=X, outcome=Y)
    recs = list(ModelStateExpander.expand(
        reg, mode="exhaustive", exposure=X, outcome=Y,
        node_timing={n["name"]: n["timing"] for n in nodes},
        edge_statuses=["causal", "unknown", "non-causal"]))
    st = StateTensor.from_records(reg, recs)
    return reg, recs, st, {}, "Table 1: ComponentRegistryBuilder.from_nodes + ModelStateExpander.expand (exhaustive)"


def src_sim1(metric):
    import run_simulations as rs
    reg, states, _blocks, bd, _gen = rs._build_consensus_multiverse(metric)
    ids = sorted({str(r["model_id"]) for r in states})
    st = StateTensor.from_records(reg, states, model_ids=ids)
    subsets = {name.lower(): rs._consensus_neighborhood_model_ids(bd, d)
               for name, d in rs.NEIGHBORHOODS}
    subsets.pop("full", None)
    return reg, states, st, subsets, f"run_simulations._build_consensus_multiverse('{metric}'), seed 42, dagitty"


def src_sim2():
    d = json.load(open(RES / "simulation_2_crux_results.json"))
    d = d[0] if isinstance(d, list) else d
    a = d["run"]["artifacts"]
    reg = RegistryLoader.from_records(a["registry_data"])
    return reg, a["state_data"], StateTensor.from_records(reg, a["state_data"], a["model_ids"]), {}, \
        "simulation_2_crux_results.json run.artifacts"


def src_sim3():
    d = json.load(open(RES / "simulation_3_ghost_results.json"))
    a = d["runs"][0]["run"]["artifacts"]
    reg = RegistryLoader.from_records(a["registry_data"])
    return reg, a["state_data"], StateTensor.from_records(reg, a["state_data"], a["model_ids"]), {}, \
        "simulation_3_ghost_results.json runs[0].run.artifacts"


SOURCES = {"table1": src_table1, "sim1a": lambda: src_sim1("mas_compatible"),
           "sim1b": lambda: src_sim1("identified_compatible"),
           "sim2": src_sim2, "sim3": src_sim3}


# ---------------------------------------------------------------- compute
def profiles_block(eng, st, reg, cw):
    prof = eng._build_causal_profiles(st, reg, mode="full", causal_wrapper=cw,
                                      identification_wrapper=None, exposure=X, outcome=Y)
    out = {}
    for m in st.model_ids:
        p = prof[m]
        z = p.identification_nodes
        out[m] = {"mas": fmt_sets(p.robust_mas), "identified": p.identified,
                  "z": None if z is None else sorted(z)}
    return out


def exact_pairs(st, reg):
    """shared/union ratio per ordered pair (1.0 when union is 0)."""
    ids = st.model_ids
    r = {}
    for a in ids:
        for b in ids:
            if a != b:
                c = compare_structural_claims(st, reg, a, b)
                r[(a, b)] = c.shared_claims / c.union_claims if c.union_claims else 1.0
    return r


def compat(dyads, exact, ids):
    s = set(ids)
    ds = [d for d in dyads if d["ego_id"] in s and d["alter_id"] in s]
    n = len(ds)
    return {
        "similarity": {"mean_python": float(np.mean([d["similarity_rate"] for d in ds])),
                       "mean_exact": float(np.mean([exact[(d["ego_id"], d["alter_id"])] for d in ds])),
                       "n_dyads": n},
        "mas": {"compatible": sum(1 for d in ds if d["mas_compatible"] is True), "n_dyads": n},
        "identified": {"compatible": sum(1 for d in ds if d["identified_compatible"] is True), "n_dyads": n},
    }


def delta_engine(eng, st, cw, metric, mode):
    return DeltaUEngine(dyadic_engine=eng, causal_wrapper=cw, compatibility_metric=metric,
                        device="cpu", exposure=X, outcome=Y, identification_wrapper=None,
                        model_ids=list(st.model_ids), crux_mode=mode)


def run_crux(eng, st, reg, dyads, cw, log):
    crux = {}
    for mode in ("marginal", "global"):
        crux[mode] = {}
        for mk, metric in METRICS.items():
            t = time.time()
            try:
                de = delta_engine(eng, st, cw, metric, mode)
                rows = de.rank_lynchpins(st, dyads, reg, top_k=10**9, mode="exhaustive")
                crux[mode][mk] = jsonable(rows)
                log(f"  crux {mode}/{mk}: {len(rows)} rows ({time.time()-t:.0f}s)")
            except Exception as e:  # noqa: BLE001
                crux[mode][mk] = {"error": f"{type(e).__name__}: {e}"}
                log(f"  crux {mode}/{mk}: ERROR {e}")
    return crux


def run_joint(eng, st, reg, dyads, cw, crux, log):
    joint = {"marginal": {}}
    for mk, metric in METRICS.items():
        t = time.time()
        rows = crux["marginal"][mk]
        if isinstance(rows, dict):
            joint["marginal"][mk] = {"error": "marginal crux failed: " + rows["error"]}
            continue
        n = len(rows)
        try:
            if n < 2:
                joint["marginal"][mk] = []
                continue
            de = delta_engine(eng, st, cw, metric, "marginal")
            sets = de.compute_synergistic_sets(st, dyads, reg, set_size=2, top_n=n,
                                               search_strategy="greedy")
            joint["marginal"][mk] = [
                {"components": jsonable(s["components"]),
                 "best_resolutions": jsonable(s.get("best_resolutions")),
                 "delta_u_combined": jsonable(s.get("delta_u_combined"))} for s in sets]
            log(f"  joint {mk}: {len(sets)} sets ({time.time()-t:.0f}s)")
        except Exception as e:  # noqa: BLE001
            joint["marginal"][mk] = {"error": f"{type(e).__name__}: {e}"}
            log(f"  joint {mk}: ERROR {e}")
    return joint


def export(name):
    t0 = time.time()
    log = lambda s: print(f"[{name}] {s}", flush=True)  # noqa: E731
    reg, recs, st, subsets, source = SOURCES[name]()
    eng, cw = DyadicEngine(), CausalWrapper()
    ids = list(st.model_ids)
    log(f"{len(ids)} models")
    dyads = eng.compare_all(st, reg, mode="full", causal_wrapper=cw, exposure=X, outcome=Y)
    exact = exact_pairs(st, reg)
    expected = {
        "profiles": profiles_block(eng, st, reg, cw),
        "compatibility": compat(dyads, exact, ids),
        "subset_compatibility": {k: compat(dyads, exact, v) for k, v in subsets.items()},
    }
    log(f"compat: {json.dumps(expected['compatibility'])}")
    crux = run_crux(eng, st, reg, dyads, cw, log)
    expected["crux"] = crux
    expected["joint"] = run_joint(eng, st, reg, dyads, cw, crux, log)
    fx = {"name": name, "exposure": X, "outcome": Y, "source": source,
          "registry": registry_records(reg),
          "records": jsonable([{k: r.get(k) for k in ("model_id", "comp_id", "status", "timing")}
                               for r in recs]),
          "model_ids": ids,
          "subsets": jsonable(subsets), "expected": expected}
    OUT.mkdir(parents=True, exist_ok=True)
    path = OUT / f"{name}.json"
    json.dump(jsonable(fx), open(path, "w"), allow_nan=False)
    log(f"wrote {path} ({path.stat().st_size/1e6:.2f} MB) in {time.time()-t0:.0f}s")


if __name__ == "__main__":
    for n in (sys.argv[1:] or list(SOURCES)):
        try:
            export(n)
        except Exception:  # noqa: BLE001
            traceback.print_exc()
