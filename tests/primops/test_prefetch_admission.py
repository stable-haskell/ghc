# SPDX-License-Identifier: Apache-2.0
"""PREFETCH admission: the 16 prefetch primops admit good shapes, refuse bad ones.

Runs ``ghcjvm.compiler.Main`` on the hand-authored JSTG fixtures under
``tests/primops/fixtures/prefetch/`` (source ``PrefetchExec.hs``; the
coordinator regenerates frontend-emitted JSTG from it post-wiring) plus JSON
mutations. Positive: all 16 ops admit in one threaded entry at -O0, and the
edge shapes (extreme literal offsets, unlifted/addr dummies at the
value position) admit too. Negative (adjacent): wrong arity, a
non-void result count, a word literal at the UNLIFTED carrier position, an
address at the INT offset position, a zero-width dummy at the poly position,
a word lane at the poly value position (plain-``a`` is lifted-only per the
pinned vendor decl; lowering needs a reference lane), and a multi-binder
count mismatch each refuse with their diagnostic; nothing is silently
miscompiled. Runtime edges (OOB/negative/huge offsets, null Addr,
thunk/bottom values must no-op without fault or force) are pinned by
``PrefetchCheck`` (direct stubs pre-wiring, pipeline exec post-wiring).

Failing-first: pre-wiring both fixtures refuse with
``primop prefetchByteArray0# is not supported`` (first op; the remaining 15
refuse identically once reached).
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
FIXTURES = Path(__file__).resolve().parent / "fixtures" / "prefetch"
RTS_JAR = ROOT / ".build" / "jvm" / "ghc-jvm-rts.jar"
COMPILER_JAR = ROOT / ".build" / "jvm" / "ghc-jvm-compiler.jar"

POSITIVE = "prefetch-positive-O0.jstg.json"
EDGE = "prefetch-edge-O0.jstg.json"

ALL_16 = (
    [f"prefetchByteArray{n}#" for n in range(4)]
    + [f"prefetchMutableByteArray{n}#" for n in range(4)]
    + [f"prefetchAddr{n}#" for n in range(4)]
    + [f"prefetchValue{n}#" for n in range(4)]
)


def _java() -> str:
    home = os.environ.get("JAVA_HOME")
    return str(Path(home) / "bin" / "java") if home else "java"


def _jar_inputs_digest() -> str | None:
    """sha256 over the sorted jar-input paths and contents (B5A-3)."""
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
    """True only if both jars exist and match the recorded input digest."""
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


def _level(doc: dict, depth: int) -> dict:
    """The depth-th nested case (0 is outermost) of the entry body."""
    e = _entry_binding(doc)["rhs"]["body"]
    for _ in range(depth):
        if e.get("e") != "case":
            raise AssertionError(f"level {depth} is not a case")
        e = e["alts"][0]["rhs"]
    if e.get("e") != "case":
        raise AssertionError(f"level {depth} is not a case")
    return e


def _op_names(doc: dict) -> list[str]:
    names = []
    e = _entry_binding(doc)["rhs"]["body"]
    while e.get("e") == "case":
        names.append(e["scrut"]["op"]["name"])
        e = e["alts"][0]["rhs"]
    return names


def _run(doc: dict) -> subprocess.CompletedProcess[str]:
    with tempfile.TemporaryDirectory(prefix="prefetch-adm-") as td:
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


class PrefetchAdmission(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        _ensure_jars()

    def test_positive_covers_all_16(self) -> None:
        names = _op_names(_load(POSITIVE))
        self.assertEqual(names, ALL_16)

    def test_positive_O0_admitted(self) -> None:
        proc = _run(_load(POSITIVE))
        self.assertEqual(proc.returncode, 0, proc.stderr[-2000:])
        self.assertNotIn("prefetch", proc.stderr)
        self.assertNotIn("refused PrefetchExec", proc.stderr)

    def test_edge_O0_admitted(self) -> None:
        proc = _run(_load(EDGE))
        self.assertEqual(proc.returncode, 0, proc.stderr[-2000:])
        self.assertNotIn("prefetch", proc.stderr)
        self.assertNotIn("refused PrefetchEdge", proc.stderr)

    def test_arity_four_refused(self) -> None:
        doc = _load(POSITIVE)
        scrut = _level(doc, 0)["scrut"]
        scrut["args"].append(copy.deepcopy(scrut["args"][0]))
        proc = _run(doc)
        self.assertIn(
            "prefetchByteArray0# with 4 arguments, arity 3", proc.stderr)

    def test_result_count_refused(self) -> None:
        doc = _load(POSITIVE)
        _level(doc, 0)["scrut"]["result_reps"] = ["int"]
        proc = _run(doc)
        self.assertIn(
            "prefetchByteArray0# with 1 results, expected 0 non-void",
            proc.stderr)

    def test_carrier_lane_refused(self) -> None:
        # A word literal can never arrive silently at the UNLIFTED carrier.
        doc = _load(POSITIVE)
        _level(doc, 0)["scrut"]["args"][0] = {
            "lit": {"l": "number", "type": "int", "value": "7"}}
        proc = _run(doc)
        self.assertIn(
            "prefetchByteArray0# argument 0 expects UNLIFTED, got [INT]",
            proc.stderr)

    def test_offset_lane_refused(self) -> None:
        # Level 8 is prefetchAddr0#: an address at the INT offset refuses.
        doc = _load(POSITIVE)
        level = _level(doc, 8)
        self.assertEqual(level["scrut"]["op"]["name"], "prefetchAddr0#")
        level["scrut"]["args"][1] = {
            "var": {"entity": "binding", "name": "addr", "ns": "v", "ord": 0}}
        proc = _run(doc)
        self.assertIn(
            "prefetchAddr0# argument 1 expects INT, got [ADDR]",
            proc.stderr)

    def test_poly_void_dummy_refused(self) -> None:
        # Level 12 is prefetchValue0#: a zero-width dummy refuses even at
        # the rep-poly position (admitted lanes are non-void only).
        doc = _load(POSITIVE)
        level = _level(doc, 12)
        self.assertEqual(level["scrut"]["op"]["name"], "prefetchValue0#")
        level["scrut"]["args"][0] = {
            "var": {"entity": "binding", "name": "state", "ns": "v", "ord": 0}}
        proc = _run(doc)
        self.assertIn(
            "prefetchValue0# argument 0 is zero-width",
            proc.stderr)

    def test_poly_word_lane_refused(self) -> None:
        # Level 12 is prefetchValue0#: a word lane at the value position
        # refuses. The pinned decl is plain-``a`` (lifted-only, not
        # a_levpoly), and lowering requires a reference lane for the
        # representative slot even though the empty emitter never reads
        # it. UNLIFTED/ADDR reference lanes still admit (edge fixture).
        doc = _load(POSITIVE)
        level = _level(doc, 12)
        self.assertEqual(level["scrut"]["op"]["name"], "prefetchValue0#")
        level["scrut"]["args"][0] = {
            "lit": {"l": "number", "type": "int", "value": "7"}}
        proc = _run(doc)
        self.assertIn(
            "prefetchValue0# argument 0 expects reference lane",
            proc.stderr)

    def test_multi_binder_refused(self) -> None:
        # Level 4 is prefetchMutableByteArray0#: the multi alternative must
        # bind exactly the 0 non-void results.
        doc = _load(POSITIVE)
        level = _level(doc, 4)
        self.assertEqual(
            level["scrut"]["op"]["name"], "prefetchMutableByteArray0#")
        level["alts"][0]["binders"].append(
            {"id": {"entity": "binding", "name": "x", "ns": "v", "ord": 0},
             "reps": ["int"]})
        proc = _run(doc)
        self.assertIn(
            "prefetchMutableByteArray0# multi alternative has 1 binders, "
            "expected 0 results",
            proc.stderr)


if __name__ == "__main__":
    unittest.main()
