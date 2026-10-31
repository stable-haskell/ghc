#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Bounded entropy-seeding control for Hello startup attribution (experimental).

Runs the compiled EntropyProbe under the existing deny-default sandbox in two
variants sharing one profile shape: (A) the original grants, (B) the original
grants plus read literals for /dev/urandom and /dev/random. All network/fork
denials, write confinement, CPU/timeout caps, and the fixed child environment
come from scripts/jvm_sandbox.launch unchanged. The global/default sandbox
profile and every protected assertion are untouched; these experimental
profiles exist only inside this script's launches.

Each completed rep prints one flushed progress line; nothing prints while a
child runs. Records variant descriptors (not full per-run profiles, whose
owned work paths differ per launch) alongside every rep's stdout JSON.
"""
from __future__ import annotations

import argparse
import hashlib
import json
import sys
import shutil
import time
from pathlib import Path

sys.path.insert(0, str(Path(__file__).resolve().parents[4] / "scripts"))
import jvm_sandbox

PROBE = "EntropyProbe"
DEV_URANDOM = Path("/dev/urandom")
DEV_RANDOM = Path("/dev/random")


def digest(path: Path) -> str:
    h = hashlib.sha256()
    with path.open("rb") as src:
        for block in iter(lambda: src.read(1024 * 1024), b""):
            h.update(block)
    return h.hexdigest()


def run_variant(java: Path, classes: Path, jdk: Path, variant: str,
                entropy_reads: list[Path], reps: int, timeout: float,
                cpu_seconds: int, outdir: Path) -> list[dict[str, object]]:
    results: list[dict[str, object]] = []
    for rep in range(1, reps + 1):
        retained = outdir / f"{variant}-{rep:02d}"
        retained.mkdir()
        def retain_profile(proc, work):
            shutil.copy2(work.parent / "profile.sb", retained / "profile.sb")
        start = time.perf_counter_ns()
        record = jvm_sandbox.launch(
            [str(java), "-Xmx128m", "-XX:ActiveProcessorCount=4", "-cp", str(classes), PROBE],
            readable=[classes, *entropy_reads],
            timeout=timeout, cpu_seconds=cpu_seconds, jdk=jdk,
            cap=64 * 1024, started=retain_profile, env_extra={"HOME": str(outdir)})
        (retained / "stdout.bin").write_bytes(record.stdout)
        (retained / "stderr.bin").write_bytes(record.stderr)
        wall_ns = time.perf_counter_ns() - start
        try:
            probe = json.loads(record.stdout.decode("utf-8"))
            probe_error = None
        except (UnicodeError, ValueError) as exc:
            probe, probe_error = None, str(exc)
        results.append({
            "variant": variant, "rep": rep,
            "status": record.status, "ended": record.ended,
            "wall_ns": wall_ns, "probe": probe, "probe_error": probe_error,
            "stderr_bytes": len(record.stderr),
            "hs_err": record.fatal_error_report is not None,
        })
        print(f"entropy_control: variant {variant} rep {rep}/{reps} complete "
              f"status={record.status} ended={record.ended}", flush=True)
    return results


def main(argv: list[str] | None = None) -> int:
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--java", required=True, type=Path)
    parser.add_argument("--jdk", required=True, type=Path)
    parser.add_argument("--classes", required=True, type=Path)
    parser.add_argument("--output", required=True, type=Path)
    parser.add_argument("--reps", type=int, default=5)
    parser.add_argument("--timeout", type=float, default=60.0)
    args = parser.parse_args(argv)
    java = args.java.resolve()
    jdk = args.jdk.resolve()
    classes = args.classes.resolve()
    outdir = args.output.resolve()
    if not (java.is_file() and classes.is_dir() and (classes / (PROBE + ".class")).is_file()):
        parser.error("need an executable --java and a compiled probe --classes dir")
    if not 1 <= args.reps <= 20 or args.timeout <= 0:
        parser.error("reps must be 1..20 and timeout positive")
    outdir.mkdir(parents=True, exist_ok=True)
    cpu_seconds = min(60, max(1, int(args.timeout)))
    variants = [
        ("A-original-grants", []),
        ("B-entropy-read-literals", [DEV_URANDOM, DEV_RANDOM]),
    ]
    summary: dict[str, object] = {
        "schema": 1,
        "probe_class_sha256": digest(classes / (PROBE + ".class")),
        "profile_shape": "jvm_sandbox.launch deny-default; variant B adds "
                         "literals /dev/urandom + /dev/random as readable inputs only",
        "restrictions": "network/fork denied, writes confined to owned work, "
                        "fixed child env, CPU/timeout caps; global profile untouched",
        "reps": args.reps, "timeout_s": args.timeout, "cpu_seconds": cpu_seconds,
        "runs": [],
    }
    runs: list[dict[str, object]] = []
    for variant, entropy_reads in variants:
        runs.extend(run_variant(java, classes, jdk, variant, entropy_reads,
                                args.reps, args.timeout, cpu_seconds, outdir))
    summary["runs"] = runs
    (outdir / "results.json").write_text(json.dumps(summary, indent=2, sort_keys=True) + "\n")
    print(f"entropy_control: {len(runs)} reps recorded; evidence={outdir}")
    return 0 if all(r["status"] == 0 and r["ended"] is None
                    and r["probe"] is not None and r["stderr_bytes"] == 0
                    and not r["hs_err"] for r in runs) else 1


if __name__ == "__main__":
    sys.exit(main())
