# SPDX-License-Identifier: Apache-2.0
"""HELLO-NULLADDR admission: nullAddr# admits in code, refuses in statics.

Runs ``ghcjvm.compiler.Main`` on real frontend-emitted JSTG fixtures (kept
under ``tests/primops/fixtures/``; sources ``nulladdr/Main.hs`` and
``NullPtrStatic.hs``) plus JSON mutations. Positive: the H1 write fed
with nullAddr# admits at -O0 and -O1 (exit 0, the worker has no
refusal; the runMainIO wrapper keeps its standing refusal, as on the H1
fixture). Negative (adjacent, every lane covered): null-addr in the int
fd position, null-addr in the word count position, a word literal in
the addr position, a dropped argument, and an addr result each refuse
with the foreign-operation diagnostic (the H1 lane gate fires, nothing
is silently miscompiled); static-position nullAddr# (the census nullPtr
shape) keeps refusing with the census diagnostic verbatim, since the
linker cannot materialize a PURE address.

Failing-first: on base d23eb09f both workers refuse with
``foreign operation ghczuwrapperZC0ZCmainZCMainZCwrite`` (proven in
scratch; see the READY).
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

LABEL = "ghczuwrapperZC0ZCmainZCMainZCwrite"
FOREIGN_DIAGNOSTIC = f"foreign operation {LABEL}"
NULL_ADDR = {"l": "null-addr"}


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
        ["make", "--no-print-directory", "jvm-fast"],
        cwd=ROOT,
        capture_output=True,
        text=True,
        timeout=600,
    )
    if r.returncode != 0:
        raise AssertionError(f"make jvm-fast failed:\n{r.stderr[-4000:]}\n{r.stdout[-2000:]}")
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


def _write_node(doc: dict) -> dict:
    """The H1 write op node fed with the nullAddr# literal (exactly one)."""
    found: list[dict] = []

    def walk(o: object) -> None:
        if isinstance(o, dict):
            if (
                o.get("e") == "op"
                and isinstance(o.get("op"), dict)
                and o["op"].get("k") == "foreign"
                and o["op"].get("label") == LABEL
                and len(o.get("args", [])) > 1
                and o["args"][1].get("lit") == NULL_ADDR
            ):
                found.append(o)
            for v in o.values():
                walk(v)
        elif isinstance(o, list):
            for v in o:
                walk(v)

    walk(doc)
    if len(found) != 1:
        raise AssertionError(f"fixture has {len(found)} nullAddr# write nodes, want 1")
    return found[0]


def _run(doc: dict) -> subprocess.CompletedProcess[str]:
    with tempfile.TemporaryDirectory(prefix="nulladdr-adm-") as td:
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


class NullAddrAdmission(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        _ensure_jars()

    def test_O0_worker_admitted(self) -> None:
        proc = _run(_load("nulladdr-O0.jstg.json"))
        self.assertEqual(proc.returncode, 0, proc.stderr[-2000:])
        self.assertNotIn("refused Main.main1", proc.stderr)

    def test_O1_worker_admitted(self) -> None:
        proc = _run(_load("nulladdr-O1.jstg.json"))
        self.assertEqual(proc.returncode, 0, proc.stderr[-2000:])
        self.assertNotIn("refused Main.main1", proc.stderr)

    def test_nulladdr_in_fd_position_refused(self) -> None:
        # An address is not an int fd: refused, never truncated to a word.
        doc = _load("nulladdr-O0.jstg.json")
        node = _write_node(doc)
        node["args"][0] = {"lit": copy.deepcopy(NULL_ADDR)}
        proc = _run(doc)
        self.assertIn(FOREIGN_DIAGNOSTIC, proc.stderr)

    def test_nulladdr_in_count_position_refused(self) -> None:
        # An address is not a word count: refused, never read as a length.
        doc = _load("nulladdr-O0.jstg.json")
        node = _write_node(doc)
        node["args"][2] = {"lit": copy.deepcopy(NULL_ADDR)}
        proc = _run(doc)
        self.assertIn(FOREIGN_DIAGNOSTIC, proc.stderr)

    def test_word_literal_in_addr_position_refused(self) -> None:
        # A machine-word literal is not an address: refused, never compared.
        doc = _load("nulladdr-O0.jstg.json")
        node = _write_node(doc)
        node["args"][1] = {"lit": {"l": "number", "type": "int", "value": "7"}}
        proc = _run(doc)
        self.assertIn(FOREIGN_DIAGNOSTIC, proc.stderr)

    def test_three_args_refused(self) -> None:
        doc = _load("nulladdr-O0.jstg.json")
        node = _write_node(doc)
        del node["args"][2]
        proc = _run(doc)
        self.assertIn(FOREIGN_DIAGNOSTIC, proc.stderr)

    def test_addr_result_refused(self) -> None:
        # The write returns Int#: an addr result is refused, never delivered.
        doc = _load("nulladdr-O0.jstg.json")
        node = _write_node(doc)
        node["result_reps"] = ["addr"]
        proc = _run(doc)
        self.assertIn(FOREIGN_DIAGNOSTIC, proc.stderr)

    def test_static_nulladdr_refused(self) -> None:
        # Static-position nullAddr# (the census nullPtr shape) keeps the
        # census diagnostic verbatim: the linker cannot materialize it.
        proc = _run(_load("nullptrstatic-O0.jstg.json"))
        self.assertIn(
            "refused NullPtrStatic.x: literal null-addr is not supported",
            proc.stderr,
        )


if __name__ == "__main__":
    unittest.main()
