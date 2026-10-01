# SPDX-License-Identifier: Apache-2.0
"""HELLO-EQADDR-RECUT admission: eqAddr# admits good shapes, refuses bad ones.

Runs ``ghcjvm.compiler.Main`` on real frontend-emitted JSTG fixtures (kept
under ``tests/primops/fixtures/``; source ``EqAddrExec.hs``) plus JSON
mutations. Positive: the row admits at -O0 and -O1 (exit 0, no refusal).
Negative (adjacent, both operand positions covered): wrong arity, a word
literal in either address position, a zero-width token in either address
position (declared, so the lane check fires rather than the unknown-name
check), a wrong result count, and a wrong result lane (word, addr) each
refuse with their diagnostic; nothing is silently miscompiled.

Failing-first: on base d23eb09f both fixtures refuse with
``primop eqAddr# is not supported`` (proven in scratch; see the READY).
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

PRIMOP = "eqAddr#"

VOID_EXTERNAL = {
    "arity": 0,
    "details": "other",
    "id": {
        "entity": "binding",
        "module": "GHC.Internal.Prim",
        "name": "void#",
        "ns": "v",
        "unit": "ghc-internal",
    },
    "lf": "absent",
    "reps": [],
}
VOID_VAR = {
    "var": {
        "entity": "binding",
        "module": "GHC.Internal.Prim",
        "name": "void#",
        "ns": "v",
        "unit": "ghc-internal",
    }
}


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


def _primop_nodes(doc: dict) -> list[dict]:
    """Both eqAddr# op nodes (eqSelf body, then eqPair body)."""
    found: list[dict] = []

    def walk(o: object) -> None:
        if isinstance(o, dict):
            if (
                o.get("e") == "op"
                and isinstance(o.get("op"), dict)
                and o["op"].get("name") == PRIMOP
            ):
                found.append(o)
            for v in o.values():
                walk(v)
        elif isinstance(o, list):
            for v in o:
                walk(v)

    walk(doc)
    if len(found) != 2:
        raise AssertionError(f"fixture has {len(found)} {PRIMOP} nodes, want 2")
    return found


def _run(doc: dict) -> subprocess.CompletedProcess[str]:
    with tempfile.TemporaryDirectory(prefix="eqaddr-adm-") as td:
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


class EqAddrAdmission(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        _ensure_jars()

    def test_O0_row_admitted(self) -> None:
        proc = _run(_load("eqaddr-O0.jstg.json"))
        self.assertEqual(proc.returncode, 0, proc.stderr[-2000:])
        self.assertNotIn(PRIMOP, proc.stderr)
        self.assertNotIn("refused EqAddrExec", proc.stderr)

    def test_O1_row_admitted(self) -> None:
        proc = _run(_load("eqaddr-O1.jstg.json"))
        self.assertEqual(proc.returncode, 0, proc.stderr[-2000:])
        self.assertNotIn(PRIMOP, proc.stderr)
        self.assertNotIn("refused EqAddrExec", proc.stderr)

    def test_arity_three_refused(self) -> None:
        doc = _load("eqaddr-O0.jstg.json")
        scrut = _primop_nodes(doc)[1]
        scrut["args"].append(copy.deepcopy(scrut["args"][0]))
        proc = _run(doc)
        self.assertIn("eqAddr# with 3 arguments, arity 2", proc.stderr)

    def test_word_literal_addr0_refused(self) -> None:
        # A machine-word literal is not an address: refused, never compared.
        doc = _load("eqaddr-O0.jstg.json")
        scrut = _primop_nodes(doc)[1]
        scrut["args"][0] = {
            "lit": {"l": "number", "type": "int", "value": "7"}}
        proc = _run(doc)
        self.assertIn("eqAddr# argument 0 expects ADDR, got [INT]", proc.stderr)

    def test_word_literal_addr1_refused(self) -> None:
        # The second operand gets its own lane check, not the first's.
        doc = _load("eqaddr-O0.jstg.json")
        scrut = _primop_nodes(doc)[1]
        scrut["args"][1] = {
            "lit": {"l": "number", "type": "int", "value": "7"}}
        proc = _run(doc)
        self.assertIn("eqAddr# argument 1 expects ADDR, got [INT]", proc.stderr)

    def test_zero_width_addr0_refused(self) -> None:
        # A zero-width (state-token) variable in the address position is
        # refused at the lane check, never dereferenced. The external is
        # declared so the lane check fires rather than the unknown-name one.
        doc = _load("eqaddr-O0.jstg.json")
        doc["externals"].append(copy.deepcopy(VOID_EXTERNAL))
        scrut = _primop_nodes(doc)[1]
        scrut["args"][0] = copy.deepcopy(VOID_VAR)
        proc = _run(doc)
        self.assertIn("eqAddr# argument 0 is zero-width", proc.stderr)

    def test_zero_width_addr1_refused(self) -> None:
        doc = _load("eqaddr-O0.jstg.json")
        doc["externals"].append(copy.deepcopy(VOID_EXTERNAL))
        scrut = _primop_nodes(doc)[1]
        scrut["args"][1] = copy.deepcopy(VOID_VAR)
        proc = _run(doc)
        self.assertIn("eqAddr# argument 1 is zero-width", proc.stderr)

    def test_two_results_refused(self) -> None:
        doc = _load("eqaddr-O0.jstg.json")
        scrut = _primop_nodes(doc)[1]
        scrut["result_reps"] = ["int", "int"]
        proc = _run(doc)
        self.assertIn("eqAddr# with 2 results, expected 1 non-void", proc.stderr)

    def test_word_result_refused(self) -> None:
        # The Int# result rides the int lane: a word result is refused,
        # never bit-cast.
        doc = _load("eqaddr-O0.jstg.json")
        scrut = _primop_nodes(doc)[1]
        scrut["result_reps"] = ["word"]
        proc = _run(doc)
        self.assertIn("eqAddr# result 0 expects INT, got WORD", proc.stderr)

    def test_addr_result_refused(self) -> None:
        # A reference-lane result is refused, never materialized.
        doc = _load("eqaddr-O0.jstg.json")
        scrut = _primop_nodes(doc)[1]
        scrut["result_reps"] = ["addr"]
        proc = _run(doc)
        self.assertIn("eqAddr# result 0 expects INT, got ADDR", proc.stderr)


if __name__ == "__main__":
    unittest.main()
