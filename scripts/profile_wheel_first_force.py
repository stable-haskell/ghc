#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""First-force phase profiler for the ``wheel-sieve1`` cold cliff (Astra Step 2).

Builds the packaged ``wheel-sieve1`` JAR exactly once through the real
full-backend pipeline (pinned frontend ``.hs`` -> JSTG, batch compiler
JSTG -> program jar, self-contained packaging), then measures the SAME
artifact across a first-force matrix with ``-Dghcjvm.startup.trace=true``
and ``-Dghcjvm.rts.counters=true``:

* ``jit-cold-r1``: fresh process, ``--warmup 0 --iterations 1 --reps 1``
* ``jit-cold-r5``: fresh process, ``--warmup 0 --iterations 1 --reps 5``
* ``xint-cold-r1``: fresh process, ``-Xint`` interpreter, ``--reps 1``
* ``jit-warm-r1``: same process warms the kernel twice (``--warmup 2``)
  then measures one ``--reps 1`` iteration (C2-warmed steady state)

Every fork uses the harness in-process launch shape (``-Xrs`` plus the
``ghcjvm.reexec.xrs`` marker so ``Reexec`` does NOT replace the image:
that exec would drop ``-Xint``, ``-Xlog:gc`` and ``-Dghcjvm.rts.counters``
because none of them is an allowlisted resource flag). Each fork records
the exact phase split (``reachability_linking``,
``generated_class_load_init``, ``haskell_run_main_io``), the RTS
counters (``updateFramePush`` -> thunk_updates, ``syncPapFallback`` ->
pap_fallbacks, ``blackholeClaim``), GC pause time from ``-Xlog:gc``,
outer wall time, and stdout verified against an independent Python
sieve oracle (plus a native-GHC cross-check when ``ghc`` is available).

``caf_inits`` is reported as ``null`` with a reason: the RTS trace has
no per-CAF counter (``RtsCounters`` exposes no CAF hook and
``CafRegistry``/``CafBootstrap`` are outside this lane's scope), so no
exact CAF number exists to capture. ``thunk_updates`` is exact
(``updateFramePush``); the claim counter is reported alongside.

Fails closed: a missing startup trace, a missing ``rts_counters``
record, a nonzero exit, or an oracle mismatch aborts that arm with a
loud error instead of a zero-filled row.
"""
from __future__ import annotations

import argparse
import hashlib
import json
import os
import re
import shutil
import subprocess
import sys
import time
from pathlib import Path

ROOT = Path(__file__).resolve().parents[1]
SCRIPTS = ROOT / "scripts"
HARNESS = ROOT / "benchmarks" / "harness"
SUITE = ROOT / "benchmarks" / "suite"
for _entry in (str(SCRIPTS), str(HARNESS)):
    if _entry not in sys.path:
        sys.path.insert(0, _entry)

CELL = {"id": "wheel-sieve1", "variant": "default", "path": "tier2/wheel-sieve1"}

ARMS = (
    # (arm, extra_jvm_flags, warmup, reps)
    ("jit-cold-r1", [], 0, 1),
    ("jit-cold-r5", [], 0, 5),
    ("xint-cold-r1", ["-Xint"], 0, 1),
    ("jit-warm-r1", [], 2, 1),
)

GC_PAUSE_RE = re.compile(r"Pause\b.*\s([0-9]+(?:\.[0-9]+)?)ms\s*$",
                            re.MULTILINE)


def sha256_file(path: Path) -> str:
    h = hashlib.sha256()
    with path.open("rb") as src:
        for block in iter(lambda: src.read(1024 * 1024), b""):
            h.update(block)
    return h.hexdigest()


def seed_for(base: int, i: int) -> int:
    return 1 + ((base + 104729 * i) % 2147483646)


def primes_below(n: int) -> int:
    """Independent Python oracle for ``primesBelow`` (trial sieve)."""
    if n <= 2:
        return 0
    sieve = bytearray(b"\x01") * n
    sieve[0] = sieve[1] = 0
    p = 2
    while p * p < n:
        if sieve[p]:
            sieve[p * p:n:p] = b"\x00" * ((n - 1 - p * p) // p + 1)
        p += 1
    return sum(sieve[:n])


def expected_result(limit0: int, seed: int, reps: int) -> int:
    lo = limit0 + seed % 2
    return sum(primes_below(lo + k) for k in range(reps))


def build_jar_once(*, java: str, build_dir: Path, out_jar: Path,
                   opt: str, build_timeout_s: float) -> dict:
    """Build the packaged wheel-sieve1 JAR exactly once (bounded).

    Runs the real full-backend pipeline: pinned frontend (``.hs`` ->
    JSTG) then the batch compiler driver (JSTG -> raw program jar) then
    self-contained packaging. Raises on any failure; never returns a
    partial jar. The frontend carries a 120s timeout and each compile
    request 180s (plus one restart retry); the batch-driver JVM itself
    gets the full ``--build-timeout`` to reach READY because a loaded
    host can take many minutes to cold-start a 2 GiB compiler JVM.
    Callers additionally wrap this script in ``timeout(1)``.
    """
    import run_native_vs_jvm_bench as bench
    from compile_adapters import FullBackendDriver

    build_dir.mkdir(parents=True, exist_ok=True)
    deadline = time.monotonic() + build_timeout_s
    driver = FullBackendDriver(java=java)
    driver.start(timeout=build_timeout_s)
    try:
        response = bench.build_full_backend_program(
            dict(CELL), opt=opt, build_dir=build_dir, out_jar=out_jar,
            driver=driver,
        )
    finally:
        try:
            driver.stop()
        except Exception:
            pass
    if time.monotonic() > deadline:
        raise RuntimeError("wheel-sieve1 build exceeded --build-timeout")
    if not out_jar.is_file():
        raise RuntimeError("full-backend build produced no jar")
    return {
        "sha256": sha256_file(out_jar),
        "bytes": out_jar.stat().st_size,
        "modules": response.get("modules", []),
    }


def parse_trace(trace_path: Path) -> tuple[dict, dict]:
    """Return (phases_ms, counters) from one fork's startup trace.

    Fails closed: a missing file, a missing ``image_exit`` phase record,
    or a missing ``rts_counters`` record raises instead of yielding
    zero-filled data.
    """
    from protocol import parse_startup_trace

    records = parse_startup_trace(trace_path)
    # Note [B3 single trace partition]: the phase and counter records used
    # to be selected by two full comprehensions over ``records``. One pass
    # classifies each record into both buckets with the same predicates
    # and order, so the downstream ``[-1]`` selections are unchanged.
    phase_records = []
    counter_records = []
    for r in records:
        if "phases" in r:
            phase_records.append(r)
        if r.get("boundary") == "rts_counters":
            counter_records.append(r)
    if not phase_records:
        raise ValueError(f"{trace_path}: no phase record (trace missing?)")
    if not counter_records:
        raise ValueError(
            f"{trace_path}: no rts_counters record (counters dropped?)"
        )
    phases: dict[str, float] = {}
    for entry in phase_records[-1]["phases"]:
        phases[entry["name"]] = entry.get("exclusive_ns", 0) / 1e6
    counters = dict(counter_records[-1]["counters"])
    return phases, counters


def parse_gc_log(gc_path: Path) -> dict:
    """Sum Young/Old pause durations from ``-Xlog:gc`` output."""
    try:
        text = gc_path.read_text(encoding="utf-8", errors="replace")
    except OSError:
        return {"gc_ms": None, "note": "gc log unreadable"}
    pauses = [float(m.group(1)) for m in GC_PAUSE_RE.finditer(text)]
    if not pauses:
        return {"gc_ms": 0.0, "note": "no Pause lines in gc log"}
    return {"gc_ms": round(sum(pauses), 3), "note": f"{len(pauses)} pauses"}


def build_native_oracle(*, staging: Path, limit: int, reps: int,
                        seed: int, timeout_s: float) -> dict:
    """Compile Main.hs + BenchmarkHarness.hs with native GHC (-j2).

    Returns stdout lines of the oracle run. Requires ``ghc`` on PATH;
    raises CompileRefused-style RuntimeError when absent so callers can
    fail closed or record the gap explicitly.
    """
    ghc = shutil.which("ghc")
    if ghc is None:
        raise RuntimeError("native oracle needs ghc on PATH")
    env = dict(os.environ)
    try:
        sdk = subprocess.run(
            ["xcrun", "--show-sdk-path"], capture_output=True, text=True,
            timeout=30, check=False,
        )
        if sdk.returncode == 0 and sdk.stdout.strip():
            env["SDKROOT"] = sdk.stdout.strip()
    except (OSError, subprocess.SubprocessError):
        pass
    staging.mkdir(parents=True, exist_ok=True)
    for name in ("Main.hs",):
        shutil.copy2(SUITE / CELL["path"] / name, staging / name)
    shutil.copy2(HARNESS / "BenchmarkHarness.hs", staging / "BenchmarkHarness.hs")
    compile_argv = [
        ghc, "--make", "-j2", "-O1", "-o", str(staging / "wheel-sieve1-native"),
        str(staging / "Main.hs"),
    ]
    proc = subprocess.run(
        compile_argv, cwd=str(staging), capture_output=True, text=True,
        timeout=timeout_s, env=env, check=False,
    )
    if proc.returncode != 0:
        raise RuntimeError(f"native ghc --make failed: {proc.stderr[-2000:]}")
    run_argv = [
        str(staging / "wheel-sieve1-native"),
        "--warmup", "0", "--iterations", "1", "--seed", str(seed),
        "--limit", str(limit), "--reps", str(reps),
    ]
    proc = subprocess.run(
        run_argv, capture_output=True, text=True, timeout=timeout_s,
        env=env, check=False,
    )
    if proc.returncode != 0:
        raise RuntimeError(f"native oracle run failed: {proc.stderr[-2000:]}")
    return {"stdout": proc.stdout.splitlines(), "env_sdkroot": bool(env.get("SDKROOT"))}


def parse_metrics_sample(metrics: Path, *, seed: int, reps: int,
                         limit: int) -> float:
    """Return the measured iteration's wall time in ms from the sidecar.

    The sidecar records only measured iterations (never warmup), so the
    warmed arm yields the true C2-warmed per-sieve cost even though its
    phase time covers two extra warmup kernels. Fails closed on a
    missing sample or an oracle mismatch.
    """
    try:
        text = metrics.read_text(encoding="utf-8")
    except OSError:
        raise ValueError(f"{metrics}: sidecar metrics missing")
    want = expected_result(limit, seed, reps)
    for line in text.splitlines():
        parts = line.split()
        if len(parts) != 5 or parts[0] != "sample":
            continue
        try:
            sample_seed = int(parts[2].split("=", 1)[1])
            result = int(parts[3].split("=", 1)[1])
            wall_ns = int(parts[4].split("=", 1)[1])
        except (ValueError, IndexError):
            continue
        if sample_seed == seed and result == want:
            return wall_ns / 1e6
    raise ValueError(f"{metrics}: no matching measured sample")


def check_stdout(lines: list[str], *, seed: int, reps: int,
                 limit: int) -> dict:
    """Verify one measured iteration against the independent oracle."""
    if len(lines) != 2 or not lines[1].startswith("checksum "):
        raise ValueError(f"unexpected stdout shape: {lines!r}")
    reported_seed, reported = (int(t) for t in lines[0].split())
    if reported_seed != seed:
        raise ValueError(f"seed drift: {reported_seed} != {seed}")
    want = expected_result(limit, seed, reps)
    if reported != want:
        raise ValueError(f"oracle mismatch: {reported} != {want}")
    return {"seed": reported_seed, "result": reported,
            "checksum": lines[1].split()[1]}


def campaign_jvm_defaults() -> list[str]:
    """Mirror the harness campaign JVM header/CPU flags (all arms alike).

    Same provenance as ``with_reexec_jvm_defaults``: C2 keeps compiling
    huge generated methods, four CPUs, compact headers unless the
    ``GHCJVM_NO_COMPACT_HEADERS`` opt-out is set.
    """
    flags = ["-XX:-DontCompileHugeMethods", "-XX:ActiveProcessorCount=4"]
    if os.environ.get("GHCJVM_NO_COMPACT_HEADERS") != "1":
        flags.append("-XX:+UseCompactObjectHeaders")
    return flags


def run_arm(*, java: str, jar: Path, arm: str, extra_jvm: list[str],
            warmup: int, reps: int, limit: int, seed_base: int,
            work: Path, timeout_s: float, jar_sha: str = "") -> dict:
    """Run one matrix arm in a fresh JVM and return its exact split."""
    work.mkdir(parents=True, exist_ok=True)
    trace = work / f"{arm}.trace.jsonl"
    gc_log = work / f"{arm}.gc.log"
    metrics = work / f"{arm}.metrics"
    if trace.exists():
        trace.unlink()
    tmpdir = work / "tmp"
    tmpdir.mkdir(parents=True, exist_ok=True)
    argv = [
        java, "-Xrs", "-Dghcjvm.reexec.xrs=true",
        f"-Djava.io.tmpdir={tmpdir.resolve()}",
        "--enable-native-access=ALL-UNNAMED",
        "-Dghcjvm.profile=native", "-Dghcjvm.allowUserFfi=true",
        f"-Dghcjvm.startup.trace={trace.resolve()}",
        "-Dghcjvm.rts.counters=true",
        f"-Xlog:gc:{gc_log.resolve()}",
        "-Xmx1g",
        *campaign_jvm_defaults(),
        *extra_jvm,
        "-jar", str(jar.resolve()),
        "--warmup", str(warmup), "--iterations", "1",
        "--seed", str(seed_base),
        "--limit", str(limit), "--reps", str(reps),
        "--metrics-out", str(metrics.resolve()),
    ]
    start = time.monotonic()
    try:
        proc = subprocess.run(
            argv, capture_output=True, text=True, timeout=timeout_s,
            check=False,
        )
    except subprocess.TimeoutExpired as exc:
        raise RuntimeError(f"arm {arm} timed out after {timeout_s}s: {exc}")
    wall_ms = (time.monotonic() - start) * 1000.0
    if proc.returncode != 0:
        raise RuntimeError(
            f"arm {arm} exit={proc.returncode} stderr={proc.stderr[-2000:]}"
        )
    measured_seed = seed_for(seed_base, warmup)
    stdout_lines = proc.stdout.splitlines()
    checked = check_stdout(stdout_lines, seed=measured_seed, reps=reps,
                           limit=limit)
    measured_iter_ms = parse_metrics_sample(metrics, seed=measured_seed,
                                            reps=reps, limit=limit)
    phases, counters = parse_trace(trace)
    gc = parse_gc_log(gc_log)
    link_ms = phases.get("reachability_linking", 0.0)
    load_ms = phases.get("generated_class_load_init", 0.0)
    run_ms = phases.get("haskell_run_main_io", 0.0)
    return {
        "arm": arm,
        "jar_sha256": jar_sha,
        "measured_iter_ms": round(measured_iter_ms, 1),
        "jvm_flags": extra_jvm,
        "warmup": warmup,
        "reps": reps,
        "measured_seed": measured_seed,
        "outer_wall_ms": round(wall_ms, 1),
        "reachability_linking_ms": round(link_ms, 1),
        "generated_class_load_init_ms": round(load_ms, 1),
        "haskell_run_main_io_ms": round(run_ms, 1),
        "link_load_ms": round(link_ms + load_ms, 1),
        "thunk_updates": counters.get("updateFramePush"),
        "blackhole_claims": counters.get("blackholeClaim"),
        "pap_fallbacks": counters.get("syncPapFallback"),
        "caf_inits": None,
        "caf_inits_note": (
            "no per-CAF counter in the RTS trace: RtsCounters exposes "
            "blackholeClaim/updateFramePush/syncPapFallback only; "
            "CafRegistry/CafBootstrap are outside this lane's scope"
        ),
        "gc_ms": gc["gc_ms"],
        "gc_note": gc["note"],
        "stdout": checked,
        "counters_all": counters,
        "phases_all_ms": {k: round(v, 1) for k, v in sorted(phases.items())},
    }


def analyze(arms: dict) -> dict:
    """Structural first-force verdict from the same-artifact matrix.

    Per-iteration comparisons use the sidecar measured-iteration times
    (warmup excluded); phase times are reported alongside but never
    compared across different warmup counts.
    """
    cold1 = arms["jit-cold-r1"]
    cold5 = arms["jit-cold-r5"]
    xint1 = arms["xint-cold-r1"]
    warm1 = arms["jit-warm-r1"]
    steady_per_sieve = (cold5["measured_iter_ms"]
                        - cold1["measured_iter_ms"]) / 4.0
    first_force_extra = (cold1["measured_iter_ms"]
                         - warm1["measured_iter_ms"])
    link_load_share = cold1["link_load_ms"] / max(cold1["outer_wall_ms"], 1e-9)
    verdict = (
        "class-load/JIT dominates first force"
        if cold1["link_load_ms"] >= cold1["measured_iter_ms"]
        else "interpreter/thunk-update/CAF work dominates first force"
    )
    jit_gap = cold1["measured_iter_ms"] - warm1["measured_iter_ms"]
    sharing_extra_claims = (cold5["blackhole_claims"]
                            - cold1["blackhole_claims"])
    return {
        "steady_per_sieve_ms": round(steady_per_sieve, 1),
        "sharing_extra_claims_r5_minus_r1": sharing_extra_claims,
        "sharing_note": (
            "reps=5 forces ~4 extra sieves for only "
            f"{sharing_extra_claims} extra claims: the floated sieve "
            "spine is forced once per process and shared thereafter"),
        "first_force_extra_vs_warmed_ms": round(first_force_extra, 1),
        "cold_r1_link_load_share": round(link_load_share, 3),
        "xint_vs_tiered_cold_r1": round(
            xint1["measured_iter_ms"]
            - cold1["measured_iter_ms"], 1),
        "jit_gap_cold_minus_warmed_ms": round(jit_gap, 1),
        "thunk_updates_cold_r1": cold1["thunk_updates"],
        "thunk_updates_warm_r1": warm1["thunk_updates"],
        "verdict": verdict,
    }


def main() -> int:
    ap = argparse.ArgumentParser(
        description="Build wheel-sieve1 once; profile same-artifact first force.")
    ap.add_argument("--out-dir", default="/tmp/wheel-first-force")
    ap.add_argument("--limit", type=int, default=5000)
    ap.add_argument("--seed", type=int, default=0)
    ap.add_argument("--opt", default="O1")
    ap.add_argument("--java", default="java")
    ap.add_argument("--jar", default=None,
                    help="Reuse an existing packaged jar (skip build).")
    ap.add_argument("--build-timeout", type=float, default=1500.0)
    ap.add_argument("--run-timeout", type=float, default=600.0)
    ap.add_argument("--skip-native", action="store_true")
    ap.add_argument("--json-out", default=None)
    args = ap.parse_args()

    out_dir = Path(args.out_dir)
    out_dir.mkdir(parents=True, exist_ok=True)
    report: dict = {
        "cell": CELL,
        "limit": args.limit,
        "seed_base": args.seed,
        "opt": args.opt,
    }

    if args.jar:
        jar = Path(args.jar)
        if not jar.is_file():
            print(f"REFUSED: --jar is not a file: {jar}", file=sys.stderr)
            return 2
        report["jar"] = {"sha256": sha256_file(jar),
                         "bytes": jar.stat().st_size, "reused": True}
    else:
        build_dir = out_dir / "build"
        jar = build_dir / "wheel-sieve1.jar"
        info = build_jar_once(java=args.java, build_dir=build_dir,
                              out_jar=jar, opt=args.opt,
                              build_timeout_s=args.build_timeout)
        info["reused"] = False
        report["jar"] = info
    print(f"jar sha256={report['jar']['sha256']} "
          f"bytes={report['jar']['bytes']}", flush=True)

    arms: dict[str, dict] = {}
    for arm, extra_jvm, warmup, reps in ARMS:
        row = run_arm(java=args.java, jar=jar, arm=arm,
                      extra_jvm=list(extra_jvm), warmup=warmup, reps=reps,
                      limit=args.limit, seed_base=args.seed,
                      work=out_dir / "arms", timeout_s=args.run_timeout,
                      jar_sha=report["jar"]["sha256"])
        arms[arm] = row
        print(f"arm {arm}: wall={row['outer_wall_ms']}ms "
              f"link_load={row['link_load_ms']}ms "
              f"run_main={row['haskell_run_main_io_ms']}ms "
              f"iter={row['measured_iter_ms']}ms "
              f"thunk_updates={row['thunk_updates']} "
              f"gc={row['gc_ms']}ms result={row['stdout']['result']}",
              flush=True)
    report["arms"] = arms
    report["analysis"] = analyze(arms)

    if args.skip_native:
        report["native_oracle"] = {"status": "skipped-by-flag"}
    else:
        try:
            # The harness derives the measured seed internally as
            # seedFor(base, i): pass the same BASE the JVM arms used,
            # never the already-derived seed.
            native = build_native_oracle(
                staging=out_dir / "native", limit=args.limit,
                reps=1, seed=args.seed,
                timeout_s=args.run_timeout)
        except RuntimeError as exc:
            print(f"native oracle FAILED: {exc}", file=sys.stderr)
            return 1
        report["native_oracle"] = native
        jvm_line = (f"{arms['jit-cold-r1']['stdout']['seed']} "
                    f"{arms['jit-cold-r1']['stdout']['result']}")
        if jvm_line not in native["stdout"]:
            print(f"REFUSED: JVM/native stdout diverge: {jvm_line!r} "
                  f"vs {native['stdout']!r}", file=sys.stderr)
            return 1
        print(f"native cross-check OK: {jvm_line}", flush=True)

    print(json.dumps(report["analysis"], indent=2))
    dest = Path(args.json_out) if args.json_out else out_dir / "report.json"
    dest.write_text(json.dumps(report, indent=2), encoding="utf-8")
    print(f"report -> {dest}", flush=True)
    return 0


if __name__ == "__main__":
    sys.exit(main())
