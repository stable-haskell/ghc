# SPDX-License-Identifier: Apache-2.0
"""PRIMOP-FAM-TOUCH admission: touch# admits good shapes, refuses bad ones.

Runs ``ghcjvm.compiler.Main`` on real frontend-emitted JSTG fixtures (kept
under ``tests/primops/fixtures/``; source ``TouchExec.hs``) plus JSON
mutations. Positive: the row admits at -O0 and -O1 (exit 0, no refusal).
Negative (adjacent): wrong arity, a zero-width object argument, a word
literal / word variable in the state position (literal and variable), a
non-void result count, and a void-to-word binding-lane swap each refuse
with their diagnostic (exit 3 caller/callee consistency for the lane swap);
nothing is silently miscompiled.

Failing-first: on base 78041f1f both fixtures refuse with
``primop touch# is not supported``.
"""

from __future__ import annotations

import copy
import hashlib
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


def _jar_inputs_digest() -> str | None:
    """sha256 over the sorted jar-input paths and contents (B5A-3).

    Covers exactly the derivation inputs of the two jars (``jvm/rts/src``
    and ``jvm/compiler/src``). Returns None on any read error so the
    caller fails closed to a rebuild.
    """
    try:
        digest = hashlib.sha256()
        for root in ("jvm/rts/src", "jvm/compiler/src"):
            src_root = ROOT / root
            if not src_root.is_dir():
                return None
            entries = sorted(
                (path.relative_to(ROOT).as_posix(), path)
                for path in src_root.rglob("*")
                if not path.is_dir()
            )
            for rel, path in entries:
                digest.update(rel.encode("utf-8"))
                digest.update(b"\0")
                digest.update(path.read_bytes())
                digest.update(b"\0")
    except OSError:
        return None
    return digest.hexdigest()


def _jars_fresh() -> bool:
    """True only if both jars exist and match the recorded input digest.

    Existence alone is not enough: a source edit (or mutant) made after
    the jar build must force a rebuild, otherwise tests pass on stale
    bytecode (B5A-3). Fail-closed: missing jars, a missing/corrupt
    stamp, a digest mismatch, or any read error reports stale.
    """
    if not (RTS_JAR.is_file() and COMPILER_JAR.is_file()):
        return False
    try:
        recorded = (
            (ROOT / ".build" / "jvm" / ".jar-inputs.sha256").read_text(encoding="utf-8").split()
        )
    except OSError:
        return False
    if not recorded:
        return False
    current = _jar_inputs_digest()
    return current is not None and recorded[0] == current


def _ensure_jars() -> None:
    if _jars_fresh():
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
    digest = _jar_inputs_digest()
    if digest is None:
        return
    stamp = ROOT / ".build" / "jvm" / ".jar-inputs.sha256"
    stamp.parent.mkdir(parents=True, exist_ok=True)
    tmp = stamp.with_name(".jar-inputs.sha256.tmp")
    tmp.write_text(digest + "\n", encoding="utf-8")
    os.replace(tmp, stamp)


def _load(name: str) -> dict:
    return json.loads((FIXTURES / name).read_text(encoding="utf-8"))


def _barrier_binding(doc: dict) -> dict:
    for b in doc["bindings"]:
        if b.get("kind") != "bind":
            continue
        for x in b["binds"]:
            if x["binder"]["id"]["name"] == "barrier":
                return x
    raise AssertionError("fixture has no barrier binding")


def _scrut(barrier: dict) -> dict:
    # barrier rhs body is a let (barrier_sat = I# n); the case on touch#
    # is the inner body.
    return barrier["rhs"]["body"]["body"]["scrut"]


def _run(doc: dict) -> subprocess.CompletedProcess[str]:
    with tempfile.TemporaryDirectory(prefix="touch-adm-") as td:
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


class TouchAdmission(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        _ensure_jars()

    def test_O0_row_admitted(self) -> None:
        proc = _run(_load("touch-O0.jstg.json"))
        self.assertEqual(proc.returncode, 0, proc.stderr[-2000:])
        self.assertNotIn("touch#", proc.stderr)
        self.assertNotIn("refused TouchExec", proc.stderr)

    def test_O1_row_admitted(self) -> None:
        proc = _run(_load("touch-O1.jstg.json"))
        self.assertEqual(proc.returncode, 0, proc.stderr[-2000:])
        self.assertNotIn("touch#", proc.stderr)
        self.assertNotIn("refused TouchExec", proc.stderr)

    def test_arity_three_refused(self) -> None:
        doc = _load("touch-O0.jstg.json")
        scrut = _scrut(_barrier_binding(doc))
        scrut["args"].append(copy.deepcopy(scrut["args"][0]))
        proc = _run(doc)
        self.assertIn(
            "touch# with 3 arguments, arity 2", proc.stderr)

    def test_zero_width_object_refused(self) -> None:
        # The object position is rep-poly but never zero-width: threading
        # the void token as the touched object refuses loudly.
        doc = _load("touch-O0.jstg.json")
        scrut = _scrut(_barrier_binding(doc))
        scrut["args"][0] = copy.deepcopy(scrut["args"][1])
        proc = _run(doc)
        self.assertIn(
            "touch# argument 0 is zero-width", proc.stderr)

    def test_word_literal_state_refused(self) -> None:
        # The state position is zero-width: a word literal is refused at the
        # lane check, never threaded as a token.
        doc = _load("touch-O0.jstg.json")
        scrut = _scrut(_barrier_binding(doc))
        scrut["args"][1] = {
            "lit": {"l": "number", "type": "int", "value": "7"}}
        proc = _run(doc)
        self.assertIn(
            "touch# argument 1 expects void (State#), got [INT]",
            proc.stderr)

    def test_word_var_state_refused(self) -> None:
        # Same refusal when the word arrives via a variable (the entry Int#).
        doc = _load("touch-O0.jstg.json")
        scrut = _scrut(_barrier_binding(doc))
        scrut["args"][1] = {
            "var": {"entity": "binding", "name": "n", "ns": "v", "ord": 0}}
        proc = _run(doc)
        self.assertIn(
            "touch# argument 1 expects void (State#), got [INT]",
            proc.stderr)

    def test_one_result_refused(self) -> None:
        doc = _load("touch-O0.jstg.json")
        scrut = _scrut(_barrier_binding(doc))
        scrut["result_reps"] = ["int"]
        proc = _run(doc)
        self.assertIn(
            "touch# with 1 results, expected 0 non-void", proc.stderr)

    def test_binding_lane_swap_refused_not_miscompiled(self) -> None:
        # A word lane can never arrive silently: caller/callee consistency
        # refuses the document first (exit 3). Nothing threads a word as
        # the state token.
        doc = _load("touch-O0.jstg.json")
        barrier = _barrier_binding(doc)
        barrier["rhs"]["args"][0]["reps"] = ["int"]
        proc = _run(doc)
        self.assertEqual(proc.returncode, 3, proc.stderr[-2000:])
        self.assertIn(
            "passes representations [], and the binding takes [int]",
            proc.stderr,
        )


if __name__ == "__main__":
    unittest.main()
