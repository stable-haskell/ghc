#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Re-run every Goal 0002 criterion that has a checkable artifact.

2026-09-06. Written after the AC10 review refuted seven criteria. Each arm
records its exit code DIRECTLY from subprocess.returncode: the shell form
`cmd | tail; echo $?` reports tail's status, which has produced false greens
in this repository before.

AC1, AC4 and AC7 carry explicit CONTROL arms here. AC2, AC3, AC5 and AC6 do
NOT: their controls are the F1-F10 regression tests in the unit suites, each
observed failing before its fix. Saying "every criterion is paired with a
control" in this file was itself an overstatement (second AC10 review, M4) and
is corrected rather than repeated.
"""
from __future__ import annotations

import subprocess
import sys
from pathlib import Path

REPO = Path(__file__).resolve().parents[2]
PY = sys.executable
OBS = REPO / "patches/ghc/sentinel/observe.py"
BND = REPO / "patches/ghc/adapter/bundle.py"
RFS = REPO / "patches/ghc/adapter/refuse.py"
IDT = REPO / "patches/ghc/identity/identity.py"
BDY = REPO / "patches/ghc/identity/boundary.py"
SOBS = REPO / "patches/ghc/sentinel/observed"
CORPUS = REPO / "oracle/0002/corpus"
DUMPS = REPO / "patches/ghc/corpus/observed"
EMIT = REPO / "patches/ghc/adapter/emit"

#: (criterion, label, argv, expected_exit)
ARMS = [
    ("AC1", "compare pre vs immediate post-unarise",
     [PY, str(OBS), "--compare", str(SOBS / "pre.txt"), str(SOBS / "post.txt"),
      "--witness", "Sentinel.swapTup",
      "--pre-header", "Initial STG:", "--post-header", "Unarised STG:"], 0),
    ("AC1", "CONTROL selftest: inverted and empty arms fail closed",
     [PY, str(OBS), "--selftest", str(SOBS / "pre.txt"), str(SOBS / "post.txt")], 0),
    # AC8 from COMMITTED artifacts. ac8_rerun.py needs the built compiler and
    # returns 3 when it is absent, so without this the phase relationship is
    # unverifiable from a plain checkout. The pre-unarise dumps are kept as
    # *-stg-initial.txt precisely so this comparison exists.
    # 2026-09-06 ninth review, finding 4. These were labelled AC8. AC8 is
    # about PLUGIN transformations; this is the post-unarise phase property,
    # which is AC1's. Labelling it AC8 is the same mistake the eighth review
    # caught in AC-STATUS, left uncorrected in the harness that the document
    # tells the reader to run.
    ("AC1", "committed dumps: adapter phase is post-unarise",
     [PY, str(OBS), "--compare",
      str(DUMPS / "C5Unar-stg-initial.txt"), str(DUMPS / "C5Unar-stg.txt"),
      "--witness", "C5Unar.swapTup",
      "--pre-header", "Initial STG:",
      "--post-header", "GHC-JVM-ADAPTER-STG:"], 0),
    ("AC1", "CONTROL comparing the initial dump with ITSELF must fail",
     [PY, str(OBS), "--compare",
      str(DUMPS / "C5Unar-stg-initial.txt"), str(DUMPS / "C5Unar-stg-initial.txt"),
      "--witness", "C5Unar.swapTup",
      "--pre-header", "Initial STG:",
      "--post-header", "Initial STG:"], 2),
    # 2026-09-06 ninth AC10 review, finding 2. The committed bundle.txt was
    # two fixes stale: 0 stg lines (the F2 defect) and an embedded path that
    # today's bundle.py refuses to emit (the F8 defect). Nothing regenerated or
    # CHECKED it, so the artifact of record demonstrated both closed defects.
    ("AC4", "committed bundle.txt matches what bundle.py builds",
     [PY, "-c",
      "import sys,pathlib;"
      "sys.path.insert(0,'patches/ghc/adapter');"
      "import bundle;"
      "c=pathlib.Path('patches/ghc/corpus/observed/bundle.txt').read_text();"
      "b=bundle.build_text(pathlib.Path('oracle/0002/corpus'),"
      "pathlib.Path('patches/ghc/corpus/observed'));"
      "sys.exit(0 if c.strip()==b.strip() else 2)"], 0),
    # AC8. Needs the overlay compiler; ac8_plugin_rerun.py returns 3 when it
    # is absent, and 3 is NOT a pass. It carries its own control internally:
    # the token must be absent without -fplugin.
    ("AC8", "Core plugin rewrite visible in exported STG",
     [PY, str(REPO / "patches/ghc/ac8_plugin_rerun.py")], 0),
    ("AC8", "typechecker plugin rewrite visible in exported STG",
     [PY, str(REPO / "patches/ghc/ac8_more_plugins_rerun.py")], 0),
    ("AC2", "no GHC-internal import under backend/",
     [PY, str(BDY), "--repo", str(REPO)], 0),
    ("AC3", "no Cmm-level token in emitted output",
     [PY, str(BDY), "--repo", str(REPO), "--cmm-root", "patches/ghc/adapter/emit"], 0),
    ("AC5", "deterministic, referentially complete symbols",
     [PY, str(IDT), "extract", "--corpus", str(CORPUS), "--dumps", str(DUMPS)], 0),
    ("AC6", "six accepted, C7Reject refused",
     [PY, str(RFS), "classify", "--corpus", str(CORPUS), "--dumps", str(DUMPS)], 0),
    ("AC7", "disabled compile emitted no STG dump header, and a compile ran",
     [PY, str(OBS), "--disabled", str(SOBS / "disabled.txt"),
      "--disabled-exit", str(SOBS / "disabled.exit"),
      "--disabled-product", str(REPO / "patches/ghc/sentinel/build/Sentinel.o"),
      "--disabled-product", str(REPO / "patches/ghc/sentinel/build/Sentinel.hi"),
      "--disabled-source", str(REPO / "patches/ghc/sentinel/Sentinel.hs")], 0),
    ("AC7", "CONTROL disabled check fails closed with no compile evidence",
     [PY, str(OBS), "--disabled", str(SOBS / "disabled.txt")], 2),
    ("AC7", "CONTROL disabled check fails closed on a missing build product",
     [PY, str(OBS), "--disabled", str(SOBS / "disabled.txt"),
      "--disabled-exit", str(SOBS / "disabled.exit"),
      "--disabled-product", str(REPO / "patches/ghc/sentinel/build/NoSuch.o")], 2),
    ("AC7", "CONTROL disabled bundle fails closed on a bad corpus",
     [PY, str(BND), "build", "--disabled",
      "--corpus", "/no/such/dir", "--dumps", "/no/such/dir"], 2),
]


#: Arms that read only committed dumps / sources — no overlay compiler,
#: no gitignored sentinel/build products. These are what `make check`
#: can run on a tree that has the fixtures and nothing else.
#:
#: The whole harness still exists for a machine that has the overlay and
#: the sentinel products. Wiring THAT into `make check` would re-introduce
#: H8 (sentinel/build) and an overlay-compiler dependency. The control
#: this task exists to exercise is the AC1 self-compare of
#: C5Unar-stg-initial.txt, which is in this subset.
GATE_COMMITTED_LABELS = frozenset({
    "committed dumps: adapter phase is post-unarise",
    "CONTROL comparing the initial dump with ITSELF must fail",
    "committed bundle.txt matches what bundle.py builds",
    "no GHC-internal import under backend/",
    "no Cmm-level token in emitted output",
    "deterministic, referentially complete symbols",
    "six accepted, C7Reject refused",
})


def main(argv: list[str] | None = None) -> int:
    args = sys.argv[1:] if argv is None else argv
    if args not in ([], ["--gate-committed"]):
        print("usage: rerun_criteria.py [--gate-committed]", file=sys.stderr)
        return 2
    selected = ARMS
    if args == ["--gate-committed"]:
        selected = [a for a in ARMS if a[1] in GATE_COMMITTED_LABELS]
        if len(selected) != len(GATE_COMMITTED_LABELS):
            print("GATE_COMMITTED_LABELS drifted from ARMS", file=sys.stderr)
            return 2
    bad = 0
    for ac, label, argv_arm, want in selected:
        p = subprocess.run(argv_arm, capture_output=True, text=True, cwd=str(REPO))
        got = p.returncode
        ok = got == want
        bad += 0 if ok else 1
        print(f"{ac}\t{'ok ' if ok else 'BAD'}\texit={got}\twant={want}\t{label}")
    print(f"arms={len(selected)} failed={bad}")
    return 0 if bad == 0 else 2


if __name__ == "__main__":
    raise SystemExit(main())
