"""Benchmark the OLD (Python) pipeline on the synthetic registries.

Usage (from anywhere):
  LD_PRELOAD=/usr/lib/x86_64-linux-gnu/libstdc++.so.6 \
    python data-raw/benchmarks/bench_old.py [family ...]
Each registry runs in a fresh subprocess (`--case <name>`), which runs the
stages in order and prints one JSON line per finished stage. The parent
enforces a per-stage wall limit (TIMEOUT_S) and an OOM limit (RSS_LIMIT_MB,
watched by a sampler thread in the child; kernel kills are also detected).
peak_rss_mb is the sampled peak resident set of the child process during that
stage (it includes memory carried over from earlier stages). Max 8 threads.
Stages: expansion, tensor, dyads, compat, crux_marginal, crux_global.
"""
# NOTE (theoRy 1.0.0): inst/python was removed from the package. This script needs the
# Python oracle of tag v0.2.0-asta. Check it out as a worktree, e.g.
#     git worktree add ../theoRy-asta v0.2.0-asta
# and point THEORY_PY_ORACLE at its inst/python (default: ../theoRy-asta/inst/python).
from __future__ import annotations

import csv
import json
import os
import subprocess
import sys
import threading
import time
from pathlib import Path

os.environ.setdefault("OMP_NUM_THREADS", "8")
os.environ.setdefault("MKL_NUM_THREADS", "8")
HERE = Path(__file__).resolve().parent
REPO = HERE.parents[1]
import os as _os
ORACLE = Path(_os.environ.get("THEORY_PY_ORACLE", str(REPO.parent / "theoRy-asta" / "inst" / "python")))
REGS = HERE / "registries"
OUTCSV = HERE / "results" / "old_pipeline.csv"
TIMEOUT_S = 600
RSS_LIMIT_MB = 32 * 1024
STAGES = ["expansion", "tensor", "dyads", "compat", "crux_marginal", "crux_global"]
METRICS = {"similarity": "similarity_rate", "mas": "mas_compatible",
           "identified": "identified_compatible"}


# ------------------------------------------------------------------ child
def rss_mb():
    with open("/proc/self/statm") as f:
        return int(f.read().split()[1]) * os.sysconf("SC_PAGE_SIZE") / 2**20


class Sampler(threading.Thread):
    def __init__(self):
        super().__init__(daemon=True)
        self.peak = rss_mb()
        self.stop = False

    def reset(self):
        self.peak = rss_mb()

    def run(self):
        while not self.stop:
            r = rss_mb()
            self.peak = max(self.peak, r)
            if r > RSS_LIMIT_MB:
                print(json.dumps({"stage": "__oom__", "peak": r}), flush=True)
                os._exit(3)
            time.sleep(0.02)


def child(name):
    import torch
    torch.set_num_threads(int(os.environ.get("BENCH_THREADS", "8")))
    sys.path.insert(0, str(ORACLE))
    from dyadic.causal import CausalWrapper
    from dyadic.engine import DyadicEngine
    from registry.loader import RegistryLoader
    from simulation.delta_u import DeltaUEngine
    from state.expander import ModelStateExpander
    from state.tensor import StateTensor

    spec = json.load(open(REGS / f"{name}.json"))
    reg = RegistryLoader.from_records(spec["registry"])
    X, Y = spec["exposure"], spec["outcome"]
    skip = set(os.environ.get("BENCH_SKIP", "").split(",")) - {""}
    smp = Sampler()
    smp.start()
    ctx = {}

    def run(stage, fn):
        if stage in skip:
            print(json.dumps({"stage": stage, "status": "skipped"}), flush=True)
            return False
        smp.reset()
        t = time.perf_counter()
        extra = fn() or {}
        dt = time.perf_counter() - t
        print(json.dumps({"stage": stage, "status": "ok", "seconds": dt,
                          "peak_rss_mb": smp.peak, **extra}), flush=True)
        return True

    def expansion():
        ctx["recs"] = ModelStateExpander.expand(
            reg, mode="exhaustive", exposure=X, outcome=Y,
            timing_options=spec["timing"], optional_nodes=spec["optional_nodes"],
            max_models=10**9, allow_large=True,
            edge_statuses=["causal", "unknown", "non-causal"])
        n = len({r["model_id"] for r in ctx["recs"]})
        return {"n_models": n}

    def tensor():
        ctx["st"] = StateTensor.from_records(reg, ctx["recs"])

    def dyads():
        ctx["eng"], ctx["cw"] = DyadicEngine(), CausalWrapper()
        ctx["dy"] = ctx["eng"].compare_all(ctx["st"], reg, mode="full",
                                           causal_wrapper=ctx["cw"], exposure=X, outcome=Y)
        return {"n_dyads": len(ctx["dy"])}

    def compat():
        dy = ctx["dy"]
        n = len(dy)
        sim = sum(d["similarity_rate"] for d in dy) / n if n else float("nan")
        mas = sum(1 for d in dy if d["mas_compatible"] is True) / n if n else float("nan")
        idf = sum(1 for d in dy if d["identified_compatible"] is True) / n if n else float("nan")
        return {"detail": {"similarity": sim, "mas": mas, "identified": idf}}

    def crux(mode):
        def f():
            nrows = {}
            for mk, metric in METRICS.items():
                de = DeltaUEngine(dyadic_engine=ctx["eng"], causal_wrapper=ctx["cw"],
                                  compatibility_metric=metric, device="cpu",
                                  exposure=X, outcome=Y, identification_wrapper=None,
                                  model_ids=list(ctx["st"].model_ids), crux_mode=mode)
                nrows[mk] = len(de.rank_lynchpins(ctx["st"], ctx["dy"], reg,
                                                  top_k=10**9, mode="exhaustive"))
            return {"detail": nrows}
        return f

    ok = run("expansion", expansion)
    if ok:
        run("tensor", tensor)
        if run("dyads", dyads):
            run("compat", compat)
            run("crux_marginal", crux("marginal"))
            run("crux_global", crux("global"))
    smp.stop = True


# ----------------------------------------------------------------- parent
def run_case(name, skip):
    env = dict(os.environ, BENCH_SKIP=",".join(skip), OMP_NUM_THREADS=os.environ.get("BENCH_THREADS", "8"), MKL_NUM_THREADS=os.environ.get("BENCH_THREADS", "8"))
    env.setdefault("LD_PRELOAD", "/usr/lib/x86_64-linux-gnu/libstdc++.so.6")
    p = subprocess.Popen([sys.executable, __file__, "--case", name], env=env,
                         stdout=subprocess.PIPE, stderr=subprocess.DEVNULL, text=True)
    lines, done = [], []
    box = {"last": time.time(), "dead": False}

    def reader():
        for ln in p.stdout:
            try:
                lines.append(json.loads(ln))
            except ValueError:
                continue
            box["last"] = time.time()
        box["dead"] = True

    th = threading.Thread(target=reader, daemon=True)
    th.start()
    status = None
    while not box["dead"]:
        time.sleep(0.5)
        if time.time() - box["last"] > TIMEOUT_S:
            p.kill()
            status = "timeout"
            break
    p.wait()
    th.join(5)
    res = {}
    for r in lines:
        if r["stage"] == "__oom__":
            status = "oom"
        else:
            res[r["stage"]] = r
    if status is None and p.returncode not in (0, None):
        status = "oom" if p.returncode in (-9, 137) else "error"
    return res, status


def main():
    fams = sys.argv[1:] or ["sparse", "dense", "mixed"]
    OUTCSV.parent.mkdir(exist_ok=True)
    new = not OUTCSV.exists()
    fh = open(OUTCSV, "a", newline="")
    w = csv.writer(fh)
    if new:
        w.writerow(["family", "k", "n_models", "n_dyads", "stage", "seconds",
                    "peak_rss_mb", "status", "n_models_spec", "detail"])
    manifest = json.load(open(REGS / "manifest.json"))
    for fam in fams:
        failed = set()  # stages that failed at a smaller k
        for m in [x for x in manifest if x["family"] == fam]:
            k = m["k"]
            skip = set(failed)
            # later stages need earlier ones
            for s in STAGES:
                if any(STAGES.index(f) < STAGES.index(s) and f in ("dyads",) for f in failed) \
                        and s in ("compat", "crux_marginal", "crux_global"):
                    skip.add(s)
            if {"expansion"} & failed:
                break
            if skip >= set(STAGES) - {"expansion", "tensor"} and k > 1 and \
                    "expansion" in skip:
                break
            t0 = time.time()
            res, status = run_case(m["name"], skip)
            n_models = res.get("expansion", {}).get("n_models", m["n_models_python"])
            n_d = res.get("dyads", {}).get("n_dyads", "")
            seen_fail = False
            for s in STAGES:
                if s in skip:
                    st = "skipped"
                    row = [fam, k, n_models, n_d, s, "", "", st]
                elif s in res and res[s].get("status") == "ok":
                    r = res[s]
                    row = [fam, k, n_models, n_d, s, f"{r['seconds']:.3f}",
                           f"{r['peak_rss_mb']:.0f}", "ok"]
                elif not seen_fail and status:
                    seen_fail = True
                    failed.add(s)
                    row = [fam, k, n_models, n_d, s, "", "", status]
                else:
                    row = [fam, k, n_models, n_d, s, "", "", "skipped"]
                    if seen_fail or status:
                        pass
                row += [m["n_models_spec"], json.dumps(res.get(s, {}).get("detail", ""))]
                w.writerow(row)
            fh.flush()
            # a failed stage also blocks its dependents
            if "dyads" in failed:
                failed |= {"compat", "crux_marginal", "crux_global"}
            if "crux_marginal" in failed:
                pass
            print(f"{m['name']}: {time.time()-t0:.0f}s status={status} "
                  f"{ {s: res[s].get('seconds') for s in res} }", flush=True)
            if len(failed) >= 4 and k >= 1:
                # only expansion/tensor still running; stop once they too stop being cheap
                if "expansion" in failed or "tensor" in failed:
                    break
            # expansion-only region: stop after expansion exceeds 60 s
            if "dyads" in failed and res.get("expansion", {}).get("seconds", 0) > 60:
                break
    fh.close()


if __name__ == "__main__":
    if len(sys.argv) > 2 and sys.argv[1] == "--case":
        child(sys.argv[2])
    else:
        main()
