"""Rerun the OLD (Python) pipeline on small benchmark registries and dump baseline rates and crux rows
(component_id, delta_u) so that the new engine can be compared value by value.
Usage: LD_PRELOAD=/usr/lib/x86_64-linux-gnu/libstdc++.so.6 python \
         data-raw/benchmarks/old_oracle_crux.py sparse_k03 dense_k04 ...
Output: data-raw/benchmarks/results/old_oracle_crux.json"""
# NOTE (theoRy 1.0.0): inst/python was removed from the package. This script needs the
# Python oracle of tag v0.2.0-asta. Check it out as a worktree, e.g.
#     git worktree add ../theoRy-asta v0.2.0-asta
# and point THEORY_PY_ORACLE at its inst/python (default: ../theoRy-asta/inst/python).
import json, sys
from pathlib import Path
REPO = Path(__file__).resolve().parents[2]
import os as _os
ORACLE = Path(_os.environ.get("THEORY_PY_ORACLE", str(REPO.parent / "theoRy-asta" / "inst" / "python")))
sys.path.insert(0, str(ORACLE))
import torch
torch.set_num_threads(2)
from dyadic.causal import CausalWrapper
from dyadic.engine import DyadicEngine
from registry.loader import RegistryLoader
from simulation.delta_u import DeltaUEngine
from state.expander import ModelStateExpander
from state.tensor import StateTensor

METRICS = {"similarity": "similarity_rate", "mas": "mas_compatible", "identified": "identified_compatible"}
out = {}
for name in sys.argv[1:]:
    spec = json.load(open(REPO / "data-raw/benchmarks/registries" / f"{name}.json"))
    reg = RegistryLoader.from_records(spec["registry"])
    X, Y = spec["exposure"], spec["outcome"]
    recs = ModelStateExpander.expand(reg, mode="exhaustive", exposure=X, outcome=Y, timing_options=spec["timing"],
                                     optional_nodes=spec["optional_nodes"], max_models=10**9, allow_large=True,
                                     edge_statuses=["causal", "unknown", "non-causal"])
    st = StateTensor.from_records(reg, recs)
    eng, cw = DyadicEngine(), CausalWrapper()
    dy = eng.compare_all(st, reg, mode="full", causal_wrapper=cw, exposure=X, outcome=Y)
    n = len(dy)
    res = {"n_models": len({r["model_id"] for r in recs}), "n_dyads": n,
           "similarity": sum(d["similarity_rate"] for d in dy) / n,
           "mas_compatible": sum(1 for d in dy if d["mas_compatible"] is True),
           "identified_compatible": sum(1 for d in dy if d["identified_compatible"] is True), "crux": {}}
    for mode in ("marginal", "global"):
        for mk, metric in METRICS.items():
            de = DeltaUEngine(dyadic_engine=eng, causal_wrapper=cw, compatibility_metric=metric, device="cpu",
                              exposure=X, outcome=Y, identification_wrapper=None,
                              model_ids=list(st.model_ids), crux_mode=mode)
            rows = de.rank_lynchpins(st, dy, reg, top_k=10**9, mode="exhaustive")
            res["crux"][f"{mode}/{mk}"] = [{"component_id": r["component_id"], "delta_u": r["delta_u"],
                                            "dyads_improved": r.get("dyads_improved"), "dyads_worsened": r.get("dyads_worsened")}
                                           for r in rows]
    out[name] = res
    print(name, "done", flush=True)
json.dump(out, open(REPO / "data-raw/benchmarks/results/old_oracle_crux.json", "w"), indent=1, default=float)
