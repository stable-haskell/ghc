#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""AC8 re-run: the adapter hook fires, and its output is post-unarise.

2026-09-06 fourth AC10 review, finding 4. The AC8 evidence was produced by hand
in a scratch directory and recorded scratch paths, so it could not be
reproduced from the repository. This does it from the repo.

Exit codes are DISTINCT so an unavailable compiler cannot read as a pass:

    0  demonstrated
    2  the compiler exists and the demonstration FAILED
    3  the overlay compiler is not built -- NOT a pass, nothing was measured

The build is not attempted here. Building GHC is hours of work and belongs in
an explicit step, not inside a check.
"""
from __future__ import annotations

import shutil
import subprocess
import sys
import tempfile
from pathlib import Path

REPO = Path(__file__).resolve().parents[2]
GHC = REPO / ".worktrees/0002-overlay/.cache/ghc-overlay/src/_build/dist/bin/ghc"
OBSERVE = REPO / "patches/ghc/sentinel/observe.py"
CORPUS = REPO / "oracle/0002/corpus"
MODULE = "C5Unar"
WITNESS = "C5Unar.swapTup"


def main() -> int:
    if not GHC.is_file():
        # Overlay build removed 2026-09-29; see notes/overlay-ghc-loss-2026-09-29.md.
        print(f"overlay GHC missing: no overlay compiler at {GHC.relative_to(REPO)}")
        print("AC8: NOTHING MEASURED (exit 3 is not a pass)")
        return 3
    ver = subprocess.run([str(GHC), "--version"], capture_output=True, text=True)
    print(f"compiler: {ver.stdout.strip()}")

    with tempfile.TemporaryDirectory() as td:
        work = Path(td)
        shutil.copy2(CORPUS / f"{MODULE}.hs", work / f"{MODULE}.hs")
        outs = {}
        for label, flag in (("pre", "-ddump-stg-from-core"),
                            ("adapter", "-ddump-adapter-stg")):
            dest = work / f"{label}.txt"
            odir = work / f"out-{label}"
            proc = subprocess.run(
                [str(GHC), "-O0", "-fforce-recomp", flag, "-i" + str(work),
                 "-c", str(work / f"{MODULE}.hs"), "-outputdir", str(odir)],
                capture_output=True, text=True)
            dest.write_text(proc.stdout + proc.stderr, encoding="utf-8")
            print(f"{label}: exit={proc.returncode} bytes={dest.stat().st_size}")
            if proc.returncode != 0:
                print(f"AC8 FAILED: {label} compile exit {proc.returncode}")
                return 2
            outs[label] = dest

        cmp_proc = subprocess.run(
            [sys.executable, str(OBSERVE), "--compare",
             str(outs["pre"]), str(outs["adapter"]),
             "--witness", WITNESS,
             "--pre-header", "Initial STG:",
             "--post-header", "GHC-JVM-ADAPTER-STG:"],
            capture_output=True, text=True)
        # Paths are stripped so the recorded artifact is checkout-independent;
        # the earlier hand-made evidence embedded scratch paths.
        for line in cmp_proc.stdout.splitlines():
            if line.startswith(("pre=", "post=")):
                print(line.split("=", 1)[0] + "=<tmp>/" + Path(line.split("=", 1)[1]).name)
            else:
                print(line)
        if cmp_proc.returncode != 0:
            print(cmp_proc.stderr, file=sys.stderr)
            print("AC8 FAILED: comparison did not pass")
            return 2

    print("AC8: hook fires and its output is post-unarise")
    return 0


if __name__ == "__main__":
    raise SystemExit(main())
