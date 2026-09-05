#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""R7 mutation harness for the reachability tracer.

FREEZE-CRITERIA R7 asks for one thing per assertion: that it has been OBSERVED
to fail. `HrpMain --reintroduce-admin-roots` discharges that for the defects the
tracer declares. This harness asks the complementary question, which the defect
switches cannot answer about themselves: if someone edited the shipped source,
would anything notice?

Each entry in mutants.json is a textual edit of src/. The harness copies the
tree, applies the edit, compiles, runs the suite and the R7 gate, and reports
KILLED (some gate exited non-zero) or SURVIVED.

A SURVIVED row is either a hole in the suite or an EQUIVALENT MUTANT -- an edit
that provably changes no behaviour and therefore cannot be killed by any test.
mutants.json marks the ones known to be equivalent, with the argument. Do not
"fix" an equivalent mutant by weakening the code it duplicates.

    make -C spikes/reachability mutants
"""
import json
import os
import shutil
import subprocess
import sys
from pathlib import Path

HERE = Path(__file__).resolve().parent
SRC = HERE / "src"
WORK = HERE / ".r7"
_art = os.environ.get("SPIKE_ARTIFACT_DIR")
REPORT = (Path(_art) if _art else HERE / "out") / "r7-mutation-report.txt"


def build_and_run(work):
    srcs = [str(p) for p in sorted((work / "src").rglob("*.java"))]
    out = work / "classes"
    out.mkdir(parents=True, exist_ok=True)
    env = os.environ.copy()
    # Mutant JVMs must not clobber the root-gate artifact directory.
    env.pop("SPIKE_ARTIFACT_DIR", None)
    c = subprocess.run(["javac", "--release", "25", "-d", str(out)] + srcs,
                       cwd=work, capture_output=True, text=True, env=env)
    if c.returncode != 0:
        return None, None
    cp = ["java", "-Xverify:all", "-cp", str(out), "ghcjvm.reachability.HrpMain"]
    suite = subprocess.run(cp, cwd=work, capture_output=True, text=True, env=env)
    gate = subprocess.run(cp + ["--reintroduce-admin-roots"], cwd=work,
                          capture_output=True, text=True, env=env)
    return suite.returncode, gate.returncode


def apply_mutation(work, mut):
    for edit in mut["edits"]:
        p = work / "src" / edit["file"]
        text = p.read_text()
        if text.count(edit["old"]) != 1:
            raise SystemExit(
                "mutant %s: pattern is not unique in %s; the source moved under "
                "the harness and the mutant must be rewritten" % (mut["id"], edit["file"]))
        p.write_text(text.replace(edit["old"], edit["new"], 1))


def main():
    muts = json.loads((HERE / "mutants.json").read_text())
    if WORK.exists():
        shutil.rmtree(WORK)
    WORK.mkdir(parents=True)
    lines = []
    try:
        base = WORK / "baseline"
        shutil.copytree(SRC, base / "src")
        s, g = build_and_run(base)
        if (s, g) != (0, 0):
            print("BASELINE is not green (suite=%s gate=%s); fix that first" % (s, g))
            return 1
        lines.append("BASELINE   suite=0 gate=0 green")

        survived = []
        unexpected = []
        for mut in muts:
            w = WORK / mut["id"]
            shutil.copytree(SRC, w / "src")
            apply_mutation(w, mut)
            s, g = build_and_run(w)
            if s is None:
                lines.append("%-6s COMPILE-FAIL %s" % (mut["id"], mut["desc"]))
                unexpected.append(mut["id"])
                continue
            by = ",".join(x for x, r in (("suite", s), ("gate", g)) if r != 0) or "-"
            killed = by != "-"
            equiv = mut.get("equivalent", False)
            lines.append("%-6s suite=%d gate=%d %-8s by=%-12s %s%s"
                         % (mut["id"], s, g, "KILLED" if killed else "SURVIVED",
                            by, mut["desc"],
                            "  [EQUIVALENT MUTANT: %s]" % mut["equivalent_argument"]
                            if equiv else ""))
            if not killed:
                survived.append(mut["id"])
                if not equiv:
                    unexpected.append(mut["id"])
            elif equiv:
                unexpected.append(mut["id"])  # claimed equivalent but died: the claim is wrong
        lines.append("")
        lines.append("mutants=%d killed=%d survived=%d %s"
                     % (len(muts), len(muts) - len(survived), len(survived), survived))
        lines.append("unexpected=%d %s" % (len(unexpected), unexpected))
    finally:
        shutil.rmtree(WORK, ignore_errors=True)

    REPORT.parent.mkdir(parents=True, exist_ok=True)
    REPORT.write_text("\n".join(lines) + "\n")
    print("\n".join(lines))
    print("artifact " + str(REPORT))
    return 0 if not unexpected else 1


sys.exit(main())
