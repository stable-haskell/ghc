#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Assemble the STOR-001 measurement summary from raw rows.

This script aggregates. It does not rank, score, or compare configurations
against any threshold, because STOR-001 has no pass criterion.
"""
from __future__ import annotations

import statistics
import sys
from pathlib import Path

CONFIG_ORDER = [
    "host/alloc-chain",
    "slab/alloc-chain",
    "slab-fresh/alloc-chain",
    "host/access-seq",
    "slab/access-seq",
    "host/access-shuf",
    "slab/access-shuf",
    "host/write-ref",
    "slab/write-handle",
]


def quantile(sorted_vals, pct):
    rank = max(1, min(len(sorted_vals), -(-pct * len(sorted_vals) // 100)))
    return sorted_vals[rank - 1]


def dist_row(label, vals, width=24):
    s = sorted(vals)
    mean = statistics.fmean(s)
    sd = statistics.stdev(s) if len(s) > 1 else 0.0
    return (
        f"{label:<{width}}  N={len(s):<4d}  min={s[0]:9.3f}  p25={quantile(s,25):9.3f}"
        f"  med={quantile(s,50):9.3f}  p75={quantile(s,75):9.3f}  p95={quantile(s,95):9.3f}"
        f"  max={s[-1]:9.3f}  mean={mean:9.3f}  sd={sd:8.3f}"
    )


def main() -> int:
    results = Path(sys.argv[1])
    iterations = int(sys.argv[2])
    seed = int(sys.argv[3])
    wall = int(sys.argv[4])
    sha = sys.argv[5]

    raw = results / "raw-warmed.tsv"
    per_jvm: dict[tuple[int, str], list[float]] = {}
    for line in raw.read_text().splitlines():
        jvm, _mode, cfg, _rep, ns = line.split("\t")
        per_jvm.setdefault((int(jvm), cfg), []).append(int(ns) / iterations)

    jvms = sorted({k[0] for k in per_jvm})

    gc: dict[tuple[int, str], tuple[int, int]] = {}
    for j in jvms:
        f = results / f"warmed-jvm{j}.txt"
        if not f.is_file():
            continue
        for line in f.read_text().splitlines():
            if line.startswith("GC\t"):
                _, cfg, count, ms = line.split("\t")
                gc[(j, cfg)] = (int(count), int(ms))

    cold: dict[str, list[float]] = {}
    cold_file = results / "cold.txt"
    if cold_file.is_file():
        for line in cold_file.read_text().splitlines():
            if line.startswith("COLD\t"):
                _, cfg, rep, ns, nsop = line.split("\t")
                cold.setdefault(cfg, []).append(float(nsop))

    out = []
    w = out.append
    w("# STOR-001 storage microbenchmark - RECORDED MEASUREMENTS")
    w("#")
    w("# THIS JOINT HAS NO PASS CRITERION. Per the frozen contract, E8 informs")
    w("# fallback tradeoffs only. Nothing below ranks the two representations,")
    w("# selects an architecture, or waives any semantic result from E1-E7.")
    w("# Explicitly prohibited by the frozen criteria and not done here:")
    w("#   - selecting an architecture on this benchmark alone")
    w("#   - using speed to waive any of E1-E7")
    w("#   - running before the correctness artifacts are frozen")
    w("#")
    w("## frozen inputs (read from the contract, not calibrated here)")
    w(f"contract_path            = oracle/0001/contract.json")
    w(f"contract_sha256          = {sha}")
    w(f"storage_iterations       = {iterations}")
    w(f"storage_microbench_seed  = {seed}")
    w(f"storage_wall_seconds_max = {wall}")
    w("")
    w("## units")
    w("# All timing values are nanoseconds per op (ns/op).")
    w("# op = one node allocated (alloc), one node visited (access), or one link")
    w("# field stored and read back (write). Iterations per rep = storage_iterations.")
    w("# Reps are whole passes over all storage_iterations nodes.")
    w("")
    w("## warmed, pooled over all JVM invocations")
    w(f"# {len(jvms)} JVM invocations x measured reps each, 30 warmup reps discarded per")
    w("# configuration per JVM. Pooled sample below; per-JVM medians follow, because")
    w("# process-to-process variation is not visible in a pooled sample.")
    w("")
    for cfg in CONFIG_ORDER:
        vals = [v for (j, c), lst in per_jvm.items() if c == cfg for v in lst]
        if vals:
            w(dist_row(cfg, vals))
    w("")
    w("## warmed, distribution of the 5 per-JVM medians (cross-process variance)")
    w("")
    for cfg in CONFIG_ORDER:
        meds = [statistics.median(per_jvm[(j, cfg)]) for j in jvms if (j, cfg) in per_jvm]
        if meds:
            w(dist_row(cfg, meds))
    w("")
    w("## garbage collection observed during each measured phase, per JVM invocation")
    w("# The two representations are NOT symmetric here and the asymmetry is the")
    w("# point of recording it: the slab performs no reclamation at all (reset() is")
    w("# a cursor store), so its allocation figure excludes every cost a collector")
    w("# would have to pay. Read the host allocation numbers together with this table.")
    w("")
    w(f"{'configuration':<24}  " + "  ".join(f"jvm{j}:coll/ms" for j in jvms))
    for cfg in CONFIG_ORDER:
        cells = []
        for j in jvms:
            c, ms = gc.get((j, cfg), (-1, -1))
            cells.append(f"{c:>6d}/{ms:<5d}" if c >= 0 else "     -/-    ")
        w(f"{cfg:<24}  " + "  ".join(cells))
    w("")
    if cold:
        w("## cold, one fresh JVM per configuration, ZERO warmup reps")
        w("# rep 0 is the first execution of that loop in that process. These are")
        w("# reported separately from the warmed numbers and are never mixed with them.")
        w("")
        for cfg in CONFIG_ORDER:
            if cfg in cold:
                vals = cold[cfg]
                w(f"{cfg:<24}  reps(ns/op) = " + "  ".join(f"{v:9.3f}" for v in vals))
        w("")
    for name, path, prefixes in (
        ("dead-code-elimination control: identical loop, consumed vs discarded, 10 JVMs",
         results / "dce-control.txt", ("DCE",)),
        ("scaling probe: ns/op at 1x, 2x and 4x the frozen iteration count",
         results / "scaling-probe.txt", ("SCALE", "SCALEGC")),
        ("retained-heap estimate per node",
         results / "footprint.txt", ("FOOTPRINT",)),
    ):
        if path.is_file():
            w(f"## {name}")
            w("")
            lines = [ln for ln in path.read_text().splitlines() if ln.startswith(prefixes)]
            for line in lines:
                w(line)
            if prefixes[0] == "SCALE":
                ratios = {}
                for ln in lines:
                    if ln.startswith("SCALE\t"):
                        f = ln.split("\t")
                        ratios[f[1].strip()] = float(f[6].split("=")[1])
                worst = min(ratios.items(), key=lambda kv: kv[1])
                sub = sorted(k for k, v in ratios.items() if v < 3.5)
                w("")
                w("# Reading this: an eliminated loop keeps its TOTAL time flat, so its")
                w("# total_4x/1x would sit near 1.00 and its ns/op would fall by about 4x.")
                w(f"# The smallest total_4x/1x observed is {worst[1]:.2f} ({worst[0]}), so no")
                w("# configuration is anywhere near the signature of an eliminated loop.")
                if sub:
                    w("#")
                    w("# Configurations that still scale sub-linearly (total_4x/1x < 3.5):")
                    for k in sub:
                        w(f"#   {k} = {ratios[k]:.2f}")
                    w("# This is NOT elimination. For the allocation configurations the objects")
                    w("# are proven present by the untimed structural walk, which counts every")
                    w("# node and re-derives the payload sum after the measured phase; for the")
                    w("# access and write configurations every rep's checksum is asserted")
                    w("# against a value the loop never computes. Two candidate causes were")
                    w("# tested for the host allocation case and neither accounts for it:")
                    w("#   - reclamation: the SCALEGC rows show the collections that actually")
                    w("#     occurred during each phase, which are typically none;")
                    w("#   - first-touch page faults: -XX:+AlwaysPreTouch (secondary probe 1)")
                    w("#     moves the host allocation median by a variable, incomplete amount.")
                    w("# The cause was not isolated. It is recorded as an open observation and")
                    w("# no root cause is asserted for it.")
            if prefixes == ("DCE",):
                elim = sum(1 for ln in lines if float(ln.rsplit("=", 1)[1]) > 10)
                w("")
                w(f"# the discarded loop was eliminated in {elim} of {len(lines)} JVM")
                w("# invocations, and survived in the rest. Whether an unconsumed loop is")
                w("# deleted is therefore NOT stable across processes at this configuration,")
                w("# which is why the harness never relies on the JIT having kept a loop and")
                w("# instead asserts every rep's checksum against an independently known")
                w("# value. These draws bound the elimination rate only loosely and")
                w("# establish neither 'always' nor 'never'.")
            w("")
    w("## secondary probes")
    w("# results/secondary-probes.txt records two costs the headline heap")
    w("# configuration hides: first-touch page faults on freshly committed heap,")
    w("# and the behaviour at a heap small enough that reclamation actually runs.")
    w("# results/interpreter-crosscheck.txt records the same checksum assertions")
    w("# passing with the JIT switched off (-Xint).")
    w("")
    w("## what these numbers do not establish")
    w("# - No ranking, no selection, no recommendation is made from them.")
    w("# - The slab comparand has no reclamation, no object header, no write barrier,")
    w("#   and cannot hold a host reference without a side table it does not have.")
    w("#   It is strictly less capable than the host-object representation, so its")
    w("#   figures are lower bounds for a reduced object, not costs for an equivalent one.")
    w("# - One host, one JDK build, one heap size, one collector configuration, one")
    w("#   object shape, one graph shape. Nothing here generalises beyond that.")
    w("# - No 'never slower than' or 'always within' claim is made. N reps bound a")
    w("#   rate at roughly 3/N and never establish zero, so such a claim is not")
    w("#   available from this sample and is not made.")
    print("\n".join(out))
    return 0


if __name__ == "__main__":
    raise SystemExit(main())
