#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Live flagship-closure triad (slice 5): regression + positive (+) + negative (-).

Exercises the slice-5 flagship closure from
``scripts/run_stackage_live_closure.py`` (``FIXTURE_SLICE5``): the deep
typeclass/newtype/STM-queue/MVar patterns real simplex-chat /
cardano-node module graphs need beyond slice 4 — a multi-parameter
typeclass with functional dependencies, an associated type family, an
existential peer wrapper and a RankNTypes runner (``typed-protocols``
shape), a GND newtype over IO (``unliftio`` stack shape), standalone
deriving, pattern synonyms with a view-pattern use site, STM ``TQueue``
traffic (``readTQueue``'s ``$w`` worker survives ``-O1``/``-O2`` out of
line, so the link needs the genuine unit-``stm`` closure document from
``tests/ecosystem-closure/``), ``TChan`` round-trip,
``orElse``/``check`` coordination across ``forkIO``, and
``modifyMVar``/``withMVar`` counters — as ONE real
``ghc-jvm-frontend --jstg-out`` ``-c`` (``-no-link``) batch, linked
through the real ``UpstreamTestsuiteBatchDriver`` (with the slice-5
closure set) into a program JAR, run under the real
``ghcjvm.rts.Main`` on Temurin 25, and compared byte-for-byte against
the pinned native oracle ``ghc`` run
(``INV-QUAL-001``/``INV-QUAL-002`` differential oracle).

- regression: re-running the frontend batch emits byte-identical
  ``.jstg.json`` documents (deterministic emission; stale docs never
  mask a failed rebuild), and the committed unit-``stm`` closure
  document matches its pinned sha256;
- positive (+): every valid boundary module emits a parseable doc,
  the JVM stdout is byte-identical to the native oracle stdout
  carrying every exact expected flagship line;
- negative (-): a corrupt module and a two-module import cycle
  without ``.hs-boot`` are both refused fail-closed (nonzero exit,
  no usable document), and a non-allowlisted ``foreign import ccall``
  (valid Haskell, accepted by the frontend) fails closed at link/run
  time (nonzero RTS exit, explicit REFUSED diagnostics, empty stdout).

Real tools only; a missing frontend, oracle, or JVM build root skips
(never fakes).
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

#: Pinned sha256 of the committed unit-``stm`` closure document (see
#: ``tests/ecosystem-closure/PROVENANCE.md`` for the mint recipe; the
#: value changes only when the frontend or the pinned ``stm`` sources
#: change, never to force a pass).
TQUEUE_DOC_SHA256 = (
    "5d7468107e02fd9ed7ae331129ba7336e1ba24c0480add018faa91294bf3d7a4"
)
TQUEUE_DOC = ROOT / "tests/ecosystem-closure" / \
    "Control.Concurrent.STM.TQueue.jstg.json"


def _toolchain() -> tuple[Path | None, Path | None,
                          Path | None, str | None]:
    frontend = probe.resolve_frontend(None)
    ghc = probe.resolve_ghc(None)
    build_root = probe.resolve_build_root(None)
    java_bin = probe.resolve_java()
    return (frontend, ghc, build_root, java_bin)


FRONTEND, GHC, BUILD_ROOT, JAVA_BIN = _toolchain()
HAVE_TOOLS = (FRONTEND is not None and GHC is not None
              and BUILD_ROOT is not None and JAVA_BIN is not None)

EXPECTED_STEMS = sorted(["Main", "Proto", "Queue", "Store"])

CLOSURE_NAMES = [Path(d).name for d in probe.SLICE5_CLOSURE_DOCS]


@unittest.skipUnless(
    HAVE_TOOLS, "needs ghc-jvm-frontend + oracle ghc + JVM build root")
class Slice5LiveTriad(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        cls._tmp = tempfile.TemporaryDirectory(
            prefix="stackage-ecosystem-slice5-")
        cls.workdir = Path(cls._tmp.name)
        assert FRONTEND is not None and GHC is not None
        closure_docs = probe.closure_doc_paths(probe.SLICE5_CLOSURE_DOCS)
        assert closure_docs, "slice-5 closure docs missing"
        cls.closure_docs = closure_docs
        rec = probe.run_live_closure(
            cls.workdir, FRONTEND, GHC,
            fixture=probe.fixture_slice5_sources(),
            expected_lines=probe.EXPECTED_SLICE5_LINES,
            closure_docs=closure_docs)
        # Second frontend batch: byte-identity check input.
        src = cls.workdir / "src"
        mods = sorted(src.glob("*.hs"))
        out2, obj2 = cls.workdir / "jstg2", cls.workdir / "obj2"
        rc2, _ = probe.compile_frontend_batch(FRONTEND, src, out2,
                                              obj2, mods)
        # Slice-5 FFM-boundary negative probe (fail-closed refusal).
        assert BUILD_ROOT is not None and JAVA_BIN is not None
        ffm = probe.run_ffm_refusal_probe(
            cls.workdir, FRONTEND, BUILD_ROOT, JAVA_BIN,
            closure_docs=closure_docs)
        cls.record: dict = rec
        cls.rc2 = rc2
        cls.out2 = out2
        cls.ffm: dict = ffm

    @classmethod
    def tearDownClass(cls) -> None:
        cls._tmp.cleanup()

    def _sha(self, path: Path) -> str:
        return hashlib.sha256(path.read_bytes()).hexdigest()

    # -- regression leg: deterministic re-emission + pinned inputs -------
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

    def test_regression_closure_doc_pinned(self) -> None:
        """Regression: committed unit-stm doc matches its pinned sha256."""
        self.assertTrue(TQUEUE_DOC.is_file(), f"missing {TQUEUE_DOC}")
        self.assertEqual(self._sha(TQUEUE_DOC), TQUEUE_DOC_SHA256)
        doc = json.loads(TQUEUE_DOC.read_text(encoding="utf-8"))
        self.assertEqual(doc["module"]["name"],
                         "Control.Concurrent.STM.TQueue")
        self.assertEqual(doc["module"]["unit"], "stm-2.5.3.1")

    def test_regression_closure_set_recorded(self) -> None:
        """Regression: the lane records the exact closure set it linked."""
        self.assertEqual(sorted(self.record["closure_docs"]),
                         sorted(CLOSURE_NAMES))
        self.assertIn("Control.Concurrent.STM.TQueue.jstg.json",
                      self.record["closure_docs"])

    # -- positive (+) leg: valid boundary/corpus inputs --------------------
    def test_positive_closure_emits_all_modules(self) -> None:
        """Positive (+): all flagship docs emitted, no gaps."""
        self.assertEqual(self.record["frontend_missing"], [])
        self.assertEqual(sorted(self.record["frontend_emitted"]),
                         EXPECTED_STEMS)

    def test_positive_oracle_carries_every_flagship_line(self) -> None:
        """Positive (+): native oracle output carries every exact line."""
        self.assertTrue(self.record["native_ok"],
                        self.record.get("native_detail"))
        self.assertTrue(self.record["byte_identical_expected"],
                        self.record.get("native_stdout"))
        for line in probe.EXPECTED_SLICE5_LINES:
            self.assertIn(line, str(self.record.get("native_stdout")))

    def test_positive_jvm_byte_identical_to_native(self) -> None:
        """Positive (+): linked JVM run matches the native oracle bytes."""
        jvm = self.record["jvm"]
        self.assertTrue(jvm.get("ok"), jvm)
        self.assertEqual(jvm.get("link_status"), "ok", jvm)
        self.assertEqual(jvm.get("link_refused"), [], jvm)
        self.assertTrue(self.record["jvm_byte_identical_native"],
                        (self.record.get("native_stdout"),
                         jvm.get("jvm_stdout")))
        for line in probe.EXPECTED_SLICE5_LINES:
            self.assertIn(line, str(jvm.get("jvm_stdout")))

    def test_positive_queue_surface_live(self) -> None:
        """Positive (+): full TQueue op surface runs on the JVM."""
        jvm = self.record["jvm"]
        out = str(jvm.get("jvm_stdout"))
        self.assertIn("queue=42", out)
        self.assertIn("qextra=True/False/Just 5/7/[6]/True/Nothing", out)

    def test_positive_docs_are_wellformed_json(self) -> None:
        """Positive (+): every emitted doc parses as JSON."""
        for stem in self.record["frontend_emitted"]:
            doc = self.workdir / "jstg" / f"{stem}.jstg.json"
            json.loads(doc.read_text(encoding="utf-8"))

    # -- negative (-) leg: corrupt/cycle/FFM inputs refused ----------------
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

    def test_negative_ffm_import_fails_closed(self) -> None:
        """Negative (-): non-allowlisted FFI fails closed at link/run."""
        self.assertEqual(self.ffm["frontend_rc"], 0,
                         self.ffm.get("frontend_stderr_tail"))
        self.assertEqual(self.ffm["frontend_missing"], [])
        self.assertTrue(self.ffm["refused"], self.ffm)
        jvm = self.ffm["jvm"]
        self.assertIsNot(jvm.get("ok"), True)
        self.assertNotEqual(jvm.get("jvm_rc"), 0)
        self.assertIn("REFUSED", str(jvm.get("detail")))
        self.assertEqual(jvm.get("jvm_stdout"), "")


class Slice5FixtureShape(unittest.TestCase):
    def test_flagship_graph_and_features(self) -> None:
        src = probe.fixture_slice5_sources()
        self.assertEqual(
            {p for p in src if p.endswith(".hs")},
            {f"{stem}.hs" for stem in EXPECTED_STEMS})
        # Deep typeclass graph: MPTC + fundeps + associated type +
        # existential wrapper + RankNTypes runner + GADT constraint.
        self.assertIn("MultiParamTypeClasses", src["Proto.hs"])
        self.assertIn("FunctionalDependencies", src["Proto.hs"])
        self.assertIn("type Failure", src["Proto.hs"])
        self.assertIn("forall ps pr st", src["Proto.hs"])
        self.assertIn("forall a. m a -> IO a", src["Proto.hs"])
        self.assertIn("MkMsg", src["Proto.hs"])
        self.assertIn("AllowAmbiguousTypes", src["Proto.hs"])
        # Newtype layer: GND over IO, standalone deriving.
        self.assertIn("GeneralizedNewtypeDeriving", src["Store.hs"])
        self.assertIn("deriving newtype", src["Store.hs"])
        self.assertIn("MonadIO", src["Store.hs"])
        self.assertIn("deriving instance Show Tag", src["Store.hs"])
        # Pattern synonyms with a view-pattern use site.
        self.assertIn("pattern Single", src["Store.hs"])
        self.assertIn("pattern Pair", src["Store.hs"])
        self.assertIn("ViewPatterns", src["Store.hs"])
        self.assertIn("stripHead -> Just", src["Store.hs"])
        # STM queues: the slice-5 link gap plus coordination surface.
        self.assertIn("Control.Concurrent.STM.TQueue", src["Queue.hs"])
        self.assertIn("readTQueue", src["Queue.hs"])
        self.assertIn("newTQueueIO", src["Queue.hs"])
        self.assertIn("tryReadTQueue", src["Queue.hs"])
        self.assertIn("flushTQueue", src["Queue.hs"])
        self.assertIn("unGetTQueue", src["Queue.hs"])
        self.assertIn("isEmptyTQueue", src["Queue.hs"])
        self.assertIn("TChan", src["Queue.hs"])
        self.assertIn("orElse", src["Queue.hs"])
        # MVar layer over the newtype stack.
        self.assertIn("modifyMVar", src["Store.hs"])
        self.assertIn("withMVar", src["Store.hs"])
        self.assertIn("AppM (bumpCounter", src["Main.hs"])
        # FFM-boundary negative probe shape.
        self.assertIn("ForeignFunctionInterface",
                      probe.NEGATIVE_FFM["FfmBad.hs"])
        self.assertIn("foreign import ccall", probe.NEGATIVE_FFM["FfmBad.hs"])
        self.assertIn("totally_bogus_symbol_xyz",
                      probe.NEGATIVE_FFM["FfmBad.hs"])
        # Every expected oracle line is pinned by the runner contract.
        self.assertEqual(len(probe.EXPECTED_SLICE5_LINES), 11)

    def test_closure_set_shape(self) -> None:
        self.assertEqual(len(probe.SLICE5_CLOSURE_DOCS), 4)
        self.assertEqual(list(probe.SLICE5_CLOSURE_DOCS[:3]),
                         list(probe.DEFAULT_CLOSURE_DOCS))
        self.assertTrue(probe.SLICE5_CLOSURE_DOCS[3].endswith(
            "Control.Concurrent.STM.TQueue.jstg.json"))
        self.assertTrue(all(Path(d).suffix == ".json"
                            for d in probe.SLICE5_CLOSURE_DOCS))


class Slice5ClosureDoc(unittest.TestCase):
    def test_committed_doc_identity(self) -> None:
        self.assertTrue(TQUEUE_DOC.is_file(), f"missing {TQUEUE_DOC}")
        self.assertEqual(
            hashlib.sha256(TQUEUE_DOC.read_bytes()).hexdigest(),
            TQUEUE_DOC_SHA256)
        doc = json.loads(TQUEUE_DOC.read_text(encoding="utf-8"))
        self.assertEqual(doc["module"]["name"],
                         "Control.Concurrent.STM.TQueue")
        self.assertEqual(doc["module"]["unit"], "stm-2.5.3.1")


if __name__ == "__main__":
    unittest.main()
