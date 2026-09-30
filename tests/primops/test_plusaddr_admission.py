# SPDX-License-Identifier: Apache-2.0
"""HELLO-PLUSADDR-RECUT admission: plusAddr# admits good shapes, refuses bad ones.

Runs ``ghcjvm.compiler.Main`` on real frontend-emitted JSTG fixtures (kept
under ``tests/primops/fixtures/``; source ``PlusAddrExec.hs``) plus JSON
mutations. Positive: the row admits at -O0 and -O1 (exit 0, no refusal).
Negative (adjacent): wrong arity, void argument lane, wrong result count,
wrong result lane, a word-lane argument refused by caller/callee
consistency, and a consistent int-lane argument refused by the lowering's
Spec check each refuse with their diagnostic; nothing is silently
miscompiled.

Failing-first: on base d23eb09f both fixtures refuse with
``primop plusAddr# is not supported`` (proven in scratch; see the READY).
"""

from __future__ import annotations

import copy
import json
import os
import subprocess
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
FIXTURES = Path(__file__).resolve().parent / "fixtures"
RTS_JAR = ROOT / ".build" / "jvm" / "ghc-jvm-rts.jar"
COMPILER_JAR = ROOT / ".build" / "jvm" / "ghc-jvm-compiler.jar"


def _java() -> str:
    home = os.environ.get("JAVA_HOME")
    return str(Path(home) / "bin" / "java") if home else "java"


def _ensure_jars() -> None:
    if RTS_JAR.is_file() and COMPILER_JAR.is_file():
        return
    r = subprocess.run(
        ["make", "--no-print-directory", "jvm"],
        cwd=ROOT,
        capture_output=True,
        text=True,
        timeout=600,
    )
    if r.returncode != 0:
        raise AssertionError(f"make jvm failed:\n{r.stderr[-4000:]}\n{r.stdout[-2000:]}")


def _load(name: str) -> dict:
    return json.loads((FIXTURES / name).read_text(encoding="utf-8"))


def _bump_binding(doc: dict) -> dict:
    for b in doc["bindings"]:
        if b.get("kind") != "bind":
            continue
        for x in b["binds"]:
            if x["binder"]["id"]["name"] == "bump":
                return x
    raise AssertionError("fixture has no bump binding")


def _entry_binding(doc: dict) -> dict:
    for b in doc["bindings"]:
        if b.get("kind") != "bind":
            continue
        for x in b["binds"]:
            if x["binder"]["id"]["name"] == "entry":
                return x
    raise AssertionError("fixture has no entry binding")


def _run(doc: dict) -> subprocess.CompletedProcess[str]:
    with tempfile.TemporaryDirectory(prefix="plusaddr-adm-") as td:
        path = Path(td) / "doc.jstg.json"
        # Compact separators: the Java reader rejects insignificant whitespace.
        path.write_text(json.dumps(doc, separators=(",", ":")), encoding="utf-8")
        out = Path(td) / "out.jar"
        return subprocess.run(
            [_java(), "-Xmx1g", "-cp",
             os.pathsep.join((str(COMPILER_JAR), str(RTS_JAR))),
             "ghcjvm.compiler.Main", "--jar", str(out), str(path)],
            cwd=ROOT,
            capture_output=True,
            text=True,
            timeout=300,
        )


class PlusAddrAdmission(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        _ensure_jars()

    def test_O0_row_admitted(self) -> None:
        proc = _run(_load("plusaddr-O0.jstg.json"))
        self.assertEqual(proc.returncode, 0, proc.stderr[-2000:])
        self.assertNotIn("plusAddr#", proc.stderr)
        self.assertNotIn("refused PlusAddrExec", proc.stderr)

    def test_O1_row_admitted(self) -> None:
        proc = _run(_load("plusaddr-O1.jstg.json"))
        self.assertEqual(proc.returncode, 0, proc.stderr[-2000:])
        self.assertNotIn("plusAddr#", proc.stderr)
        self.assertNotIn("refused PlusAddrExec", proc.stderr)

    def test_arity_three_refused(self) -> None:
        doc = _load("plusaddr-O0.jstg.json")
        bump = _bump_binding(doc)
        bump["rhs"]["body"]["args"].append(copy.deepcopy(bump["rhs"]["body"]["args"][0]))
        proc = _run(doc)
        self.assertIn(
            "plusAddr# with 3 arguments, arity 2", proc.stderr)

    def test_void_arg_refused(self) -> None:
        # Zero-width binder reps (the document encoding of State#; the
        # Reader has no "void" token) refuse at the lane check.
        doc = _load("plusaddr-O0.jstg.json")
        bump = _bump_binding(doc)
        bump["rhs"]["args"][0]["reps"] = []
        proc = _run(doc)
        self.assertIn(
            "plusAddr# argument 0 is zero-width", proc.stderr)

    def test_two_results_refused(self) -> None:
        doc = _load("plusaddr-O0.jstg.json")
        bump = _bump_binding(doc)
        bump["rhs"]["body"]["result_reps"] = ["addr", "addr"]
        proc = _run(doc)
        self.assertIn(
            "plusAddr# with 2 results, expected 1 non-void", proc.stderr)

    def test_result_lane_refused(self) -> None:
        # Concrete result lane: an int result is refused, never bit-cast.
        doc = _load("plusaddr-O0.jstg.json")
        bump = _bump_binding(doc)
        bump["rhs"]["body"]["result_reps"] = ["int"]
        proc = _run(doc)
        self.assertIn(
            "plusAddr# result 0 expects ADDR, got INT", proc.stderr)

    def test_word_lane_arg_refused_not_miscompiled(self) -> None:
        # A word lane can never arrive silently: caller/callee consistency
        # refuses the document first (exit 3), and the lowering enforces the
        # reference lane as defence in depth (proven by
        # test_int_lane_arg_reaches_lowering_refusal). Nothing adds an
        # offset to a word.
        doc = _load("plusaddr-O0.jstg.json")
        bump = _bump_binding(doc)
        bump["rhs"]["args"][0]["reps"] = ["int"]
        proc = _run(doc)
        self.assertEqual(proc.returncode, 3, proc.stderr[-2000:])
        self.assertIn(
            "passes representations [addr], and the binding takes [int]",
            proc.stderr,
        )

    def test_int_lane_arg_reaches_lowering_refusal(self) -> None:
        # The call site passes an int lane while the binder stays
        # consistent ([int] vs [int]), so caller/callee consistency lets
        # the document through and the lowering's Spec check refuses it.
        doc = _load("plusaddr-O0.jstg.json")
        bump = _bump_binding(doc)
        entry = _entry_binding(doc)
        bump["rhs"]["args"][0]["reps"] = ["int"]
        body = entry["rhs"]["body"]
        body["scrut"] = {"e": "lit", "lit": {"l": "number", "type": "int", "value": "0"}}
        body["binder"]["reps"] = ["int"]
        body["alt_type"] = {"rep": "int", "t": "prim"}
        proc = _run(doc)
        self.assertIn(
            "plusAddr# argument 0 expects ADDR, got [INT]", proc.stderr)


if __name__ == "__main__":
    unittest.main()
