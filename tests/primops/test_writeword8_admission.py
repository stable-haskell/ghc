# SPDX-License-Identifier: Apache-2.0
"""WRITEWORD8 admission: writeWord8OffAddr# admits good shapes, refuses bad ones.

Runs ``ghcjvm.compiler.Main`` on real frontend-emitted JSTG fixtures (kept
under ``tests/primops/fixtures/``; source ``WriteWord8Exec.hs``) plus JSON
mutations. Positive: the row admits at -O0 and -O1 (exit 0, no refusal).
Negative (adjacent): wrong arity, a word literal in the state position, a
word literal in the address position, an address variable in the index
position, an address variable in the value position, a wrong result
count, and a zero-width address argument each refuse with their
diagnostic; nothing is silently miscompiled.

Failing-first: on base 78041f1f both fixtures refuse with
``primop writeWord8OffAddr# is not supported`` (proven in scratch; see
the READY).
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

PRIMOP = "writeWord8OffAddr#"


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


def _primop_scrut(doc: dict) -> dict:
    """The single writeWord8OffAddr# op node (-O0 nests it under the outer
    string-literal case; -O1 floats the literal, so the path differs)."""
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
    if len(found) != 1:
        raise AssertionError(f"fixture has {len(found)} {PRIMOP} nodes, want 1")
    return found[0]


def _run(doc: dict) -> subprocess.CompletedProcess[str]:
    with tempfile.TemporaryDirectory(prefix="writeword8-adm-") as td:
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


class WriteWord8Admission(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        _ensure_jars()

    def test_O0_row_admitted(self) -> None:
        proc = _run(_load("writeword8-O0.jstg.json"))
        self.assertEqual(proc.returncode, 0, proc.stderr[-2000:])
        self.assertNotIn(PRIMOP, proc.stderr)
        self.assertNotIn("refused WriteWord8Exec", proc.stderr)

    def test_O1_row_admitted(self) -> None:
        proc = _run(_load("writeword8-O1.jstg.json"))
        self.assertEqual(proc.returncode, 0, proc.stderr[-2000:])
        self.assertNotIn(PRIMOP, proc.stderr)
        self.assertNotIn("refused WriteWord8Exec", proc.stderr)

    def test_arity_five_refused(self) -> None:
        doc = _load("writeword8-O0.jstg.json")
        scrut = _primop_scrut(doc)
        scrut["args"].append(copy.deepcopy(scrut["args"][0]))
        proc = _run(doc)
        self.assertIn(
            "writeWord8OffAddr# with 5 arguments, arity 4", proc.stderr)

    def test_word_literal_state_arg_refused(self) -> None:
        # The state position is zero-width: a word literal is refused at the
        # lane check, never threaded as a token.
        doc = _load("writeword8-O0.jstg.json")
        scrut = _primop_scrut(doc)
        scrut["args"][3] = {
            "lit": {"l": "number", "type": "int", "value": "7"}}
        proc = _run(doc)
        self.assertIn(
            "writeWord8OffAddr# argument 3 expects void (State#), got [INT]",
            proc.stderr)

    def test_word_literal_addr_arg_refused(self) -> None:
        # A machine-word literal is not an address: refused, never written.
        doc = _load("writeword8-O0.jstg.json")
        scrut = _primop_scrut(doc)
        scrut["args"][0] = {
            "lit": {"l": "number", "type": "int", "value": "7"}}
        proc = _run(doc)
        self.assertIn(
            "writeWord8OffAddr# argument 0 expects ADDR, got [INT]",
            proc.stderr)

    def test_addr_var_index_arg_refused(self) -> None:
        # The byte offset is a word lane: an address variable there is
        # refused, never added.
        doc = _load("writeword8-O0.jstg.json")
        scrut = _primop_scrut(doc)
        scrut["args"][1] = copy.deepcopy(scrut["args"][0])
        proc = _run(doc)
        self.assertIn(
            "writeWord8OffAddr# argument 1 expects INT, got [ADDR]",
            proc.stderr)

    def test_addr_var_value_arg_refused(self) -> None:
        # The stored byte is a word lane: an address variable there is
        # refused, never truncated.
        doc = _load("writeword8-O0.jstg.json")
        scrut = _primop_scrut(doc)
        scrut["args"][2] = copy.deepcopy(scrut["args"][0])
        proc = _run(doc)
        self.assertIn(
            "writeWord8OffAddr# argument 2 expects WORD8, got [ADDR]",
            proc.stderr)

    def test_one_result_refused(self) -> None:
        # The write returns only State#: any non-void result is refused.
        doc = _load("writeword8-O0.jstg.json")
        scrut = _primop_scrut(doc)
        scrut["result_reps"] = ["word"]
        proc = _run(doc)
        self.assertIn(
            "writeWord8OffAddr# with 1 results, expected 0 non-void",
            proc.stderr)

    def test_zero_width_addr_arg_refused(self) -> None:
        # A zero-width (state-token) variable in the address position is
        # refused at the lane check, never dereferenced (realWorld# is the
        # in-program zero-width token; void# is not declared here).
        doc = _load("writeword8-O0.jstg.json")
        scrut = _primop_scrut(doc)
        scrut["args"][0] = copy.deepcopy(scrut["args"][3])
        proc = _run(doc)
        self.assertIn(
            "writeWord8OffAddr# argument 0 is zero-width",
            proc.stderr)


if __name__ == "__main__":
    unittest.main()
