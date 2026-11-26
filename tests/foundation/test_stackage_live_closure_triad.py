#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Live multi-module closure triad: regression + positive (+) + negative (-).

Exercises the real ``ghc-jvm-frontend --jstg-out`` ``-c`` (``-no-link``)
batch from ``scripts/run_stackage_live_closure.py`` and the pinned
native oracle ``ghc`` over a diamond fixture (``ClosureBase`` strict
data + typeclass <- ``ClosureLeft``/``ClosureRight`` <- ``ClosureTop``
GADT <- ``Main``):

- regression: re-running the frontend batch emits byte-identical
  ``.jstg.json`` documents (deterministic emission; stale docs never
  mask a failed rebuild);
- positive (+): every valid boundary module emits a parseable doc and
  the native oracle stdout carries the exact expected total line
  (byte-identical runtime behavior);
- negative (-): a corrupt module and a two-module import cycle are both
  refused fail-closed (nonzero exit, no usable document).

Real tools only; a missing frontend or oracle skips (never fakes).
"""

from __future__ import annotations

import hashlib
import json
import sys
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
sys.path.insert(0, str(ROOT / "scripts"))

import run_stackage_live_closure as probe


def _toolchain() -> tuple[Path | None, Path | None]:
    return (probe.resolve_frontend(None), probe.resolve_ghc(None))


FRONTEND, GHC = _toolchain()
HAVE_TOOLS = FRONTEND is not None and GHC is not None


@unittest.skipUnless(HAVE_TOOLS, "needs ghc-jvm-frontend + oracle ghc")
class LiveClosureTriad(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        cls._tmp = tempfile.TemporaryDirectory(
            prefix="stackage-live-closure-")
        cls.workdir = Path(cls._tmp.name)
        rec = probe.run_live_closure(cls.workdir, FRONTEND, GHC)
        assert FRONTEND is not None and GHC is not None
        # Second frontend batch: byte-identity check input.
        src = cls.workdir / "src"
        mods = sorted(src.glob("*.hs"))
        out2, obj2 = cls.workdir / "jstg2", cls.workdir / "obj2"
        rc2, _ = probe.compile_frontend_batch(FRONTEND, src, out2,
                                              obj2, mods)
        cls.record: dict = rec
        cls.rc2 = rc2
        cls.out2 = out2

    @classmethod
    def tearDownClass(cls) -> None:
        cls._tmp.cleanup()

    def _sha(self, path: Path) -> str:
        return hashlib.sha256(path.read_bytes()).hexdigest()

    # -- regression leg: deterministic re-emission -------------------------
    def test_regression_frontend_batch_is_deterministic(self) -> None:
        """Regression: two identical frontend batches agree byte-for-byte."""
        self.assertEqual(self.record["status"], "pass")
        self.assertEqual(self.record["frontend_rc"], 0)
        self.assertEqual(self.rc2, 0)
        first = self.workdir / "jstg"
        for doc in sorted(first.glob("*.jstg.json")):
            twin = self.out2 / doc.name
            self.assertTrue(twin.is_file(), f"missing re-emit {doc.name}")
            self.assertEqual(self._sha(doc), self._sha(twin),
                             f"nondeterministic doc {doc.name}")

    # -- positive (+) leg: valid boundary/corpus inputs --------------------
    def test_positive_closure_emits_and_matches_oracle(self) -> None:
        """Positive (+): all fixture docs valid; oracle output exact."""
        self.assertEqual(self.record["frontend_missing"], [])
        self.assertEqual(len(self.record["frontend_emitted"]), 5)
        self.assertTrue(self.record["native_ok"],
                        self.record.get("native_detail"))
        self.assertTrue(self.record["byte_identical_expected"],
                        self.record.get("native_stdout"))
        self.assertIn("left=7 right=11 total=18",
                      str(self.record.get("native_stdout")))

    def test_positive_docs_are_wellformed_json(self) -> None:
        """Positive (+): every emitted doc parses as JSON."""
        for stem in self.record["frontend_emitted"]:
            doc = self.workdir / "jstg" / f"{stem}.jstg.json"
            json.loads(doc.read_text(encoding="utf-8"))

    # -- negative (-) leg: corrupt/cycle inputs refused --------------------
    def test_negative_corrupt_module_refused(self) -> None:
        """Negative (-): corrupt source fails closed, no usable doc."""
        neg = self.record["negatives"]["corrupt"]
        self.assertTrue(neg["refused"], neg)
        self.assertNotEqual(neg["rc"], 0)

    def test_negative_import_cycle_refused(self) -> None:
        """Negative (-): import cycle fails closed, no usable docs."""
        neg = self.record["negatives"]["cycle"]
        self.assertTrue(neg["refused"], neg)
        self.assertNotEqual(neg["rc"], 0)


class FixtureShape(unittest.TestCase):
    def test_diamond_graph_and_features(self) -> None:
        src = probe.fixture_sources()
        self.assertEqual(
            set(src), {"ClosureBase.hs", "ClosureLeft.hs",
                       "ClosureRight.hs", "ClosureTop.hs", "Main.hs"})
        self.assertIn("class Summable", src["ClosureBase.hs"])
        self.assertIn("!String", src["ClosureBase.hs"])
        self.assertIn("GADTs", src["ClosureTop.hs"])
        self.assertIn("ClosureLeft", src["ClosureTop.hs"])
        self.assertIn("ClosureRight", src["ClosureTop.hs"])

    def test_validate_docs_marks_corrupt(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            d = Path(tmp)
            (d / "A.jstg.json").write_text('{"ok": true}',
                                           encoding="utf-8")
            (d / "B.jstg.json").write_text("{not json",
                                           encoding="utf-8")
            ok, bad = probe.validate_docs(d, ["A", "B", "Missing"])
            self.assertEqual(ok, ["A"])
            self.assertEqual(sorted(bad), ["B", "Missing"])


if __name__ == "__main__":
    unittest.main()
