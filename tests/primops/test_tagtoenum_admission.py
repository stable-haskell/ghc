# SPDX-License-Identifier: Apache-2.0
"""TAGTOENUM-CODE TC-3 admission: tagToEnum# admits good shapes, refuses bad ones.

Runs ``ghcjvm.compiler.Main`` on real frontend-emitted JSTG fixtures (kept
under ``tests/primops/fixtures/``) plus JSON mutations. Positive: the Bool
(-O0) and Ordering (-O1) rows admit (no tagToEnum# refusal, exit 0).
Negative (adjacent): wrong arity, zero-width and reference-lane arguments,
wrong result count, a non-lifted declared result (the Spec result position
is rep-polymorphic for the table's bare ``a``, so admission checks non-void
only and the lowering re-checks), an unknown result tycon (M1), a missing
field (M4) and a field on another primop (M3) each refuse with their
diagnostic; nothing is silently miscompiled.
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


def _entry_binding(doc: dict) -> dict:
    for b in doc["bindings"]:
        if b.get("kind") != "bind":
            continue
        for x in b["binds"]:
            if x["binder"]["id"]["name"] == "entry":
                return x
    raise AssertionError("fixture has no entry binding")


def _find_op(node):
    if isinstance(node, dict):
        if node.get("e") == "op":
            return node
        for v in node.values():
            found = _find_op(v)
            if found is not None:
                return found
    elif isinstance(node, list):
        for v in node:
            found = _find_op(v)
            if found is not None:
                return found
    return None


def _run(doc: dict) -> subprocess.CompletedProcess[str]:
    with tempfile.TemporaryDirectory(prefix="tagtoenum-adm-") as td:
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


class TagToEnumAdmission(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        _ensure_jars()

    def test_bool_row_admitted(self) -> None:
        proc = _run(_load("tagtoenum-bool-O0.jstg.json"))
        self.assertEqual(proc.returncode, 0, proc.stderr[-2000:])
        self.assertNotIn("tagToEnum#", proc.stderr)
        self.assertNotIn("refused TagEnumBool.entry", proc.stderr)

    def test_ordering_row_admitted(self) -> None:
        proc = _run(_load("tagtoenum-ordering-O1.jstg.json"))
        self.assertEqual(proc.returncode, 0, proc.stderr[-2000:])
        self.assertNotIn("tagToEnum#", proc.stderr)
        self.assertNotIn("refused TagEnumOrdering.entry", proc.stderr)

    def test_arity_two_refused(self) -> None:
        doc = _load("tagtoenum-bool-O0.jstg.json")
        op = _find_op(_entry_binding(doc)["rhs"]["body"])
        op["args"].append(copy.deepcopy(op["args"][0]))
        proc = _run(doc)
        self.assertIn(
            "tagToEnum# with 2 arguments, arity 1", proc.stderr)

    def test_void_arg_refused(self) -> None:
        # Zero-width binder reps (the document encoding of State#; the
        # Reader has no "void" token) refuse at the lane check.
        doc = _load("tagtoenum-bool-O0.jstg.json")
        _entry_binding(doc)["rhs"]["args"][0]["reps"] = []
        proc = _run(doc)
        self.assertIn(
            "tagToEnum# argument 0 is zero-width", proc.stderr)

    def test_ref_lane_arg_refused(self) -> None:
        # The tag argument is monomorphic Int# (no argRepPoly position).
        doc = _load("tagtoenum-bool-O0.jstg.json")
        _entry_binding(doc)["rhs"]["args"][0]["reps"] = ["lifted"]
        proc = _run(doc)
        self.assertIn(
            "tagToEnum# argument 0 expects INT, got [LIFTED]", proc.stderr)

    def test_two_results_refused(self) -> None:
        doc = _load("tagtoenum-bool-O0.jstg.json")
        _find_op(_entry_binding(doc)["rhs"]["body"])["result_reps"] = ["lifted", "lifted"]
        proc = _run(doc)
        self.assertIn(
            "tagToEnum# with 2 results, expected 1 non-void", proc.stderr)

    def test_int_result_refused_not_miscompiled(self) -> None:
        # The Spec result position is rep-polymorphic for the table's bare
        # `a`, so admission checks non-void only; the lowering always
        # delivers the lifted constructor and refuses anything else itself
        # (the validator refuses it first on the merged tree).
        doc = _load("tagtoenum-bool-O0.jstg.json")
        _find_op(_entry_binding(doc)["rhs"]["body"])["result_reps"] = ["int"]
        proc = _run(doc)
        self.assertIn(
            "tagToEnum# declares a non-lifted result", proc.stderr)

    def test_unknown_tycon_refused(self) -> None:
        # M1: the validator's finding (V9.2); Codegen fails closed.
        doc = _load("tagtoenum-bool-O0.jstg.json")
        _find_op(_entry_binding(doc)["rhs"]["body"])["result_tycon"]["name"] = "Nope"
        proc = _run(doc)
        self.assertIn("tagToEnum# names unknown tycon", proc.stderr)

    def test_missing_field_refused(self) -> None:
        # M4: a missing field is never defaulted (reader V6.6).
        doc = _load("tagtoenum-bool-O0.jstg.json")
        del _find_op(_entry_binding(doc)["rhs"]["body"])["result_tycon"]
        proc = _run(doc)
        self.assertEqual(proc.returncode, 3, proc.stderr[-2000:])
        self.assertIn("V6.6: a tagToEnum# op expression carries result_tycon", proc.stderr)

    def test_field_on_other_op_refused(self) -> None:
        # M3: the field is present exactly on tagToEnum# sites (reader V6.6).
        doc = _load("tagtoenum-bool-O0.jstg.json")
        _find_op(_entry_binding(doc)["rhs"]["body"])["op"]["name"] = "+#"
        proc = _run(doc)
        self.assertEqual(proc.returncode, 3, proc.stderr[-2000:])
        self.assertIn("V6.6: result_tycon is present exactly on tagToEnum#", proc.stderr)


if __name__ == "__main__":
    unittest.main()
