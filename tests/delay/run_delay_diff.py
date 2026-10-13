#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Goal 0024 D1 delay# native-differential runner (PROOF ONLY).

Builds ``DelaySlice.hs`` with an operator-provided GHC, takes the JVM
``us -> ms`` mapping from ``ghcjvm.rts.DelayCheck matrix`` (VIRTUAL
timers, exact), and prints the differential matrix with verdicts:

- JVM mapping equals the ceiling policy exactly (computed here by an
  independent implementation), including the overflow input;
- native elapsed is never-early modulo 3ms timer granularity for
  millisecond-scale inputs;
- native zero/negative inputs return promptly (no hang);
- the native overflow input is still parked at the runner timeout
  (no early return, no crash).

A contradiction fails loudly (INV-TEST-003); nothing here qualifies
native behavior beyond the printed matrix. Not auto-discovered by
unittest (manual evidence runner)::

    python3 tests/delay/run_delay_diff.py --ghc ghc \
        --rts-classes /tmp/ka5-e1-delay/classes
"""

from __future__ import annotations

import argparse
import os
import re
import shutil
import subprocess
import sys
import tempfile
from pathlib import Path

HERE = Path(__file__).resolve().parent
SOURCE = HERE / "DelaySlice.hs"

SMALL_INPUTS = [-1000000, -1, 0, 1, 999, 1000, 1001, 2000, 20000, 100000]
OVERFLOW_INPUT = 2**63 - 1
GRANULARITY_SLACK_US = 3000
PROMPT_CAP_US = 2_000_000
OVERFLOW_TIMEOUT_S = 8


def expected_ms(us: int) -> int:
    """Independent ceiling-policy implementation (the oracle)."""
    if us <= 0:
        return 0
    return (us - 1) // 1000 + 1


def run(cmd: list[str], timeout: float) -> subprocess.CompletedProcess[str]:
    return subprocess.run(
        cmd, capture_output=True, text=True, timeout=timeout)


def main() -> int:
    ap = argparse.ArgumentParser()
    ap.add_argument("--ghc", default=os.environ.get("GHC", "ghc"))
    ap.add_argument("--java", default="java")
    ap.add_argument("--rts-classes", required=True)
    ap.add_argument("--workdir", default=None)
    ap.add_argument("--keep", action="store_true")
    args = ap.parse_args()

    failures: list[str] = []
    work = Path(args.workdir) if args.workdir else Path(
        tempfile.mkdtemp(prefix="delay-diff-"))
    work.mkdir(parents=True, exist_ok=True)
    try:
        ghc = shutil.which(args.ghc)
        if ghc is None:
            print(f"ghc not found: {args.ghc}", file=sys.stderr)
            return 2
        print(f"ghc: {ghc}")
        print(run([ghc, "--version"], 60).stdout.strip())
        print(f"java: {args.java}")
        print(run([args.java, "-version"], 60).stderr.strip().splitlines()[0])

        probe = work / "DelaySlice"
        ghc_out = work / "ghc-out"
        ghc_out.mkdir(parents=True, exist_ok=True)
        built = run([ghc, "-O2", "-outputdir", str(ghc_out),
                     "-o", str(probe), str(SOURCE)], 300)
        if built.returncode != 0 or not probe.is_file():
            print(f"DelaySlice.hs build failed:\n{built.stderr[-4000:]}")
            return 2

        jvm = run([args.java, "-Xmx1g", "-cp", args.rts_classes,
                   "ghcjvm.rts.DelayCheck", "matrix"], 120)
        if jvm.returncode != 0:
            print(f"DelayCheck matrix failed:\n{jvm.stdout}\n{jvm.stderr[-2000:]}")
            return 2
        jvm_ms: dict[int, int] = {}
        for line in jvm.stdout.splitlines():
            m = re.fullmatch(r"MATRIX us=(-?\d+) ms=(\d+)", line.strip())
            if m:
                jvm_ms[int(m.group(1))] = int(m.group(2))

        rows: list[tuple[str, str, str, str, str]] = []
        for us in SMALL_INPUTS + [OVERFLOW_INPUT]:
            want = expected_ms(us)
            got = jvm_ms.get(us)
            jvm_cell = "MISSING" if got is None else str(got)
            jvm_ok = got == want
            if not jvm_ok:
                failures.append(f"jvm map us={us}: got {jvm_cell} want {want}")
            if us == OVERFLOW_INPUT:
                try:
                    done = run([str(probe), str(us)], OVERFLOW_TIMEOUT_S)
                    native_cell = f"exit={done.returncode} out={done.stdout.strip()}"
                    verdict = "DIVERGENCE (returned, expected still parked)"
                    failures.append(f"native overflow us={us}: {native_cell}")
                except subprocess.TimeoutExpired:
                    native_cell = f"parked>{OVERFLOW_TIMEOUT_S}s"
                    verdict = "parked (no wrap-to-instant)"
                ok = "ok" if jvm_ok and not native_cell.startswith("exit=") else "FAIL"
                rows.append((str(us), jvm_cell, str(want), native_cell,
                             f"{ok} {verdict}"))
                continue
            try:
                done = run([str(probe), str(us)], 30)
            except subprocess.TimeoutExpired:
                failures.append(f"native us={us}: hung past 30s")
                rows.append((str(us), jvm_cell, str(want), "HUNG", "FAIL hung"))
                continue
            if done.returncode != 0:
                failures.append(f"native us={us}: exit {done.returncode}: "
                                f"{done.stderr.strip()[-200:]}")
                rows.append((str(us), jvm_cell, str(want),
                             f"exit={done.returncode}", "FAIL exit"))
                continue
            m = re.fullmatch(r"input=(-?\d+) elapsed_us=(\d+)", done.stdout.strip())
            if m is None or int(m.group(1)) != us:
                failures.append(f"native us={us}: unparseable {done.stdout.strip()!r}")
                rows.append((str(us), jvm_cell, str(want), done.stdout.strip(),
                             "FAIL parse"))
                continue
            elapsed = int(m.group(2))
            if us >= 1000:
                early_ok = elapsed >= us - GRANULARITY_SLACK_US
                verdict = ("never-early" if early_ok
                           else f"EARLY by {us - elapsed}us")
                if not early_ok:
                    failures.append(f"native us={us}: elapsed {elapsed}us")
            elif us <= 0:
                prompt_ok = elapsed < PROMPT_CAP_US
                verdict = "prompt" if prompt_ok else "SLOW"
                if not prompt_ok:
                    failures.append(f"native us={us}: elapsed {elapsed}us")
            else:
                verdict = "recorded (sub-ms granularity)"
            ok = "ok" if jvm_ok and not verdict.startswith(
                ("EARLY", "SLOW")) else "FAIL"
            rows.append((str(us), jvm_cell, str(want), f"{elapsed}us",
                         f"{ok} {verdict}"))

        print(f"\n{'input':>22} {'jvm_ms':>20} {'want_ms':>20} "
              f"{'native_elapsed':>16} verdict")
        for us_s, jvm_c, want_c, nat_c, verdict in rows:
            print(f"{us_s:>22} {jvm_c:>20} {want_c:>20} {nat_c:>16} {verdict}")
        if failures:
            print(f"\n{len(failures)} divergence(s):")
            for f in failures:
                print(f"  - {f}")
            return 1
        print("\nmatrix green: no divergence")
        return 0
    finally:
        if not args.keep and args.workdir is None:
            shutil.rmtree(work, ignore_errors=True)


if __name__ == "__main__":
    sys.exit(main())
