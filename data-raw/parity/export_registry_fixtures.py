"""Export build_component_registry() fixtures from the Python engine (oracle).

Usage (from anywhere):
    python data-raw/parity/export_registry_fixtures.py
Writes tests/testthat/fixtures/registry/<name>.json. Each file holds the R
arguments ("inputs") and the Python ComponentRegistryBuilder output
("expected": list of records, or {"error": message} when the builder raises).
The R front end always sends explicit timing options for every node (the fixed
timing as a single option, or time_points for unspecified timing); this script
mirrors that normalisation so the oracle sees the same payload.
"""
# NOTE (theoRy 1.0.0): inst/python was removed from the package. This script needs the
# Python oracle of tag v0.2.0-asta. Check it out as a worktree, e.g.
#     git worktree add ../theoRy-asta v0.2.0-asta
# and point THEORY_PY_ORACLE at its inst/python (default: ../theoRy-asta/inst/python).
from __future__ import annotations

import json
import sys
from pathlib import Path

REPO = Path(__file__).resolve().parents[2]

import os as _os

ORACLE = Path(_os.environ.get("THEORY_PY_ORACLE", str(REPO.parent / "theoRy-asta" / "inst" / "python")))
sys.path.insert(0, str(ORACLE))
OUT = REPO / "tests" / "testthat" / "fixtures" / "registry"

from registry.builder import ComponentRegistryBuilder  # noqa: E402
from registry.schema import RegistryError  # noqa: E402

C = lambda s, t, d, r: {"source": s, "target": t, "direction": d, "rule": r}  # noqa: E731

CASES = {
    "chain": dict(nodes=["X", "M", "Y"], timing=[1, 2, 3], exposure="X", outcome="Y"),
    "no_respect_timing": dict(
        nodes=["X", "M", "Y"], timing=[1, 2, 3], exposure="X", outcome="Y",
        respect_timing=False),
    "bidir_same_time": dict(
        nodes=["X", "A", "B", "Y"], timing=[1, 2, 2, 3], exposure="X", outcome="Y",
        include_bidirectional=True),
    "bidir_no_respect": dict(
        nodes=["X", "A", "Y"], timing=[1, 2, 3], exposure="X", outcome="Y",
        include_bidirectional=True, respect_timing=False),
    "time_points_unknown": dict(
        nodes=["X", "M", "N", "Y"], timing=[1, None, None, 4], exposure="X",
        outcome="Y", time_points=[2, 3]),
    "timing_options_bidir": dict(
        nodes=["X", "A", "B", "Y"], timing=[1, 2, 3, 4], exposure="X", outcome="Y",
        timing_options={"A": [2, 3], "B": [3, 4]}, include_bidirectional=True),
    "optional_nodes": dict(
        nodes=["X", "M", "C", "Y"], timing=[1, 2, 2, 3], exposure="X", outcome="Y",
        optional_nodes=["C"]),
    "directed_constraints": dict(
        nodes=["A", "B", "C", "D", "Y"], timing=[1, 2, 3, 3, 4], exposure="A",
        outcome="Y",
        constraints=[C("A", "C", "->", "forbid"), C("B", "D", "->", "require"),
                     C("C", "Y", "->", "allow")]),
    "allow_directed_restricts": dict(
        nodes=["X", "A", "B", "Y"], timing=[1, 2, 3, 4], exposure="X", outcome="Y",
        constraints=[C("A", "B", "->", "allow")]),
    "allow_bidir_cross_time": dict(
        nodes=["X", "A", "Y"], timing=[1, 2, 3], exposure="X", outcome="Y",
        constraints=[C("Y", "A", "<->", "allow")]),
    "require_bidir_without_flag": dict(
        nodes=["X", "A", "B", "Y"], timing=[1, 2, 3, 4], exposure="X", outcome="Y",
        constraints=[C("B", "A", "<->", "require")]),
    "require_bidir_with_flag_forbid": dict(
        nodes=["X", "A", "B", "Y"], timing=[1, 2, 2, 3], exposure="X", outcome="Y",
        include_bidirectional=True,
        constraints=[C("B", "A", "<->", "require"), C("X", "A", "<->", "forbid")]),
    "required_violating_timing": dict(
        nodes=["X", "A", "B", "Y"], timing=[1, 2, 3, 4], exposure="X", outcome="Y",
        constraints=[C("B", "A", "->", "require"), C("Y", "X", "->", "require")]),
    "descriptions": dict(
        nodes=["X", "M", "Y"], timing=[1, 2, 3], exposure="X", outcome="Y",
        descriptions=["Exposure var", None, ""]),
    "outcome_listed_first": dict(
        nodes=["Y", "M", "X"], timing=[3, 2, 1], exposure="X", outcome="Y",
        include_bidirectional=True),
    "case_sorting": dict(
        nodes=["X", "b", "B", "a", "Y"], timing=[1, 2, 2, 2, 3], exposure="X",
        outcome="Y", include_bidirectional=True,
        constraints=[C("b", "B", "<->", "require"), C("a", "B", "->", "require")]),
    "frame_nodes": dict(
        nodes={"name": ["A", "B", "C"], "timing": [1, 2, 3],
               "description": ["alpha", "beta", "gamma"]},
        exposure="A", outcome="C"),
    "focal_required_explicit": dict(
        nodes=["X", "M", "Y"], timing=[1, 2, 3], exposure="X", outcome="Y",
        constraints=[C("X", "Y", "->", "require")]),
    "error_contradiction": dict(
        nodes=["X", "A", "B", "Y"], timing=[1, 2, 3, 4], exposure="X", outcome="Y",
        constraints=[C("A", "B", "->", "require"), C("A", "B", "->", "forbid")]),
    "error_contradiction_bidir": dict(
        nodes=["X", "A", "B", "Y"], timing=[1, 2, 3, 4], exposure="X", outcome="Y",
        constraints=[C("A", "B", "<->", "forbid"), C("B", "A", "<->", "require")]),
}


def payload(a: dict) -> dict:
    nodes = a["nodes"]
    if isinstance(nodes, dict):
        names, timing = nodes["name"], nodes.get("timing")
        descs = nodes.get("description")
    else:
        names, timing, descs = nodes, a.get("timing"), a.get("descriptions")
    timing = timing or [None] * len(names)
    descs = descs or [None] * len(names)
    tp = sorted(set(a.get("time_points") or []))
    opts = a.get("timing_options") or {}
    specs = []
    for n, t, d in zip(names, timing, descs):
        o = sorted(set(opts[n])) if n in opts else ([t] if t is not None else tp)
        specs.append({"name": n, "timing": o[0] if len(o) == 1 else None,
                      "timing_options": o, "description": d})
    cons = list(a.get("constraints") or [])
    if not any(c == C(a["exposure"], a["outcome"], "->", "require") for c in cons):
        cons.append(C(a["exposure"], a["outcome"], "->", "require"))
    return dict(nodes=specs, respect_timing=a.get("respect_timing", True),
                include_bidirectional=a.get("include_bidirectional", False),
                constraints=cons, exposure=a["exposure"], outcome=a["outcome"])


def run(a: dict):
    try:
        reg = ComponentRegistryBuilder.from_nodes(**payload(a))
    except RegistryError as e:
        return {"error": str(e)}
    recs = []
    for r in reg.data.to_dict(orient="records"):
        r = {k: (None if v is None or (isinstance(v, float) and v != v) else v)
             for k, v in r.items()}
        if not r.get("description"):  # API route fills blanks
            r["description"] = r.get("source", "")
        r["observed"] = bool(r["observed"])
        recs.append(r)
    return recs


def main():
    OUT.mkdir(parents=True, exist_ok=True)
    for name, args in CASES.items():
        doc = {"name": name, "inputs": args, "expected": run(args)}
        (OUT / f"{name}.json").write_text(json.dumps(doc, indent=1) + "\n")
        print(name, "error" if isinstance(doc["expected"], dict) else len(doc["expected"]))


if __name__ == "__main__":
    main()
