#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Live flagship-closure triad (slice 6): regression + positive (+) + negative (-).

Exercises the slice-6 flagship closure from
``scripts/run_stackage_live_closure.py`` (``FIXTURE_SLICE6``): the
bracketed-exception + masked-async STM-queue-worker + strict
binary-frame + pure-SHA-256 patterns real simplex-chat / cardano-node
module graphs need beyond slice 5 — a ``bracket`` acquire/release log
with an in-body exception caught deterministically, a masked STM
``TQueue`` worker (``mask``/``throwTo``/``finally`` lifecycle with
``takeMVar``-observed cleanup) digesting length-prefixed big-endian
binary frames (strict fields, explicit ``Left`` refusal on truncated
header/payload) with a from-scratch pure SHA-256 (NIST vectors as the
allowlist) — as ONE real ``ghc-jvm-frontend --jstg-out`` ``-c``
(``-no-link``) batch, linked through the real
``UpstreamTestsuiteBatchDriver`` (with the slice-5 closure set — the
masked worker uses the covered ``readTQueue``/``writeTQueue`` surface,
so no new mint is needed) into a program JAR, run under the real
``ghcjvm.rts.Main`` on Temurin 25, and compared byte-for-byte against
the pinned native oracle ``ghc`` run
(``INV-QUAL-001``/``INV-QUAL-002`` differential oracle).

- regression: re-running the frontend batch emits byte-identical
  ``.jstg.json`` documents (deterministic emission; stale docs never
  mask a failed rebuild), and the committed unit-``stm`` closure
  document matches its pinned sha256;
- positive (+): every valid boundary module emits a parseable doc,
  the JVM stdout is byte-identical to the native oracle stdout
  carrying every exact expected flagship line (bracket order,
  masking state, masked-worker digests, NIST SHA-256 vectors,
  frame round-trip, truncated-input refusal);
- negative (-): a corrupt module and a two-module import cycle
  without ``.hs-boot`` are both refused fail-closed (nonzero exit,
  no usable document), a non-allowlisted ``foreign import ccall``
  (valid Haskell, accepted by the frontend) fails closed at link/run
  time (nonzero RTS exit, explicit REFUSED diagnostics, empty stdout),
  and the deliberately unmasked async worker observably leaks its
  ``MVar`` lock byte-identically on both runtimes (``leaked=True``:
  the bug stays observable, so the masked/``bracket`` worker pattern
  is load-bearing, never incidental).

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
#: change, never to force a pass). Slice 6 reuses the slice-5 closure
#: set: its masked worker uses the covered read/write surface.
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

EXPECTED_STEMS = sorted(["Bracket", "Frame", "Main", "QueueWorker", "Sha256"])

CLOSURE_NAMES = [Path(d).name for d in probe.SLICE6_CLOSURE_DOCS]


@unittest.skipUnless(
    HAVE_TOOLS, "needs ghc-jvm-frontend + oracle ghc + JVM build root")
class Slice6LiveTriad(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        cls._tmp = tempfile.TemporaryDirectory(
            prefix="stackage-ecosystem-slice6-")
        # Canonicalize once: Bracket.hs calls ioError (HasCallStack),
        # so GHC bakes the absolute source path into a SrcLoc CAF in
        # Bracket.jstg.json (faithful upstream behavior, as in .hi
        # files). Both frontend batches must spell the path identically
        # (macOS /var vs /private/var) for the byte-identity leg.
        cls.workdir = Path(cls._tmp.name).resolve()
        assert FRONTEND is not None and GHC is not None
        closure_docs = probe.closure_doc_paths(probe.SLICE6_CLOSURE_DOCS)
        assert closure_docs, "slice-6 closure docs missing"
        cls.closure_docs = closure_docs
        rec = probe.run_live_closure(
            cls.workdir, FRONTEND, GHC,
            fixture=probe.fixture_slice6_sources(),
            expected_lines=probe.EXPECTED_SLICE6_LINES,
            closure_docs=closure_docs)
        # Second frontend batch: byte-identity check input.
        src = cls.workdir / "src"
        mods = sorted(src.glob("*.hs"))
        out2, obj2 = cls.workdir / "jstg2", cls.workdir / "obj2"
        rc2, _ = probe.compile_frontend_batch(FRONTEND, src, out2,
                                              obj2, mods)
        # Slice-6 negative probes: FFM-boundary refusal + unmasked-leak
        # observability (both fail-closed differential legs).
        assert BUILD_ROOT is not None and JAVA_BIN is not None
        ffm = probe.run_ffm_refusal_probe(
            cls.workdir, FRONTEND, BUILD_ROOT, JAVA_BIN,
            closure_docs=closure_docs)
        leak = probe.run_unmasked_leak_probe(
            cls.workdir, FRONTEND, GHC, BUILD_ROOT, JAVA_BIN,
            closure_docs=closure_docs)
        cls.record: dict = rec
        cls.rc2 = rc2
        cls.out2 = out2
        cls.ffm: dict = ffm
        cls.leak: dict = leak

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
        for line in probe.EXPECTED_SLICE6_LINES:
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
        for line in probe.EXPECTED_SLICE6_LINES:
            self.assertIn(line, str(jvm.get("jvm_stdout")))

    def test_positive_bracket_mask_worker_lines_live(self) -> None:
        """Positive (+): bracket/mask/worker lines run on the JVM."""
        jvm = self.record["jvm"]
        out = str(jvm.get("jvm_stdout"))
        self.assertIn("bracket=acq,body,rel/caught", out)
        self.assertIn("mask=MaskedInterruptible", out)
        self.assertIn("worker=processed=3/cleanup=True/d0=028bcceb", out)

    def test_positive_sha_vectors_and_frames_live(self) -> None:
        """Positive (+): NIST digests + frame codec lines run on the JVM."""
        jvm = self.record["jvm"]
        out = str(jvm.get("jvm_stdout"))
        self.assertIn(
            "sha-abc=ba7816bf8f01cfea414140de5dae2223b00361a396177a9cb410"
            "ff61f20015ad", out)
        self.assertIn(
            "sha-empty=e3b0c44298fc1c149afbf4c8996fb92427ae41e4649b934"
            "ca495991b7852b855", out)
        self.assertIn("frames=3/ok", out)
        self.assertIn("corrupt=truncated-header/truncated-payload", out)

    def test_positive_docs_are_wellformed_json(self) -> None:
        """Positive (+): every emitted doc parses as JSON."""
        for stem in self.record["frontend_emitted"]:
            doc = self.workdir / "jstg" / f"{stem}.jstg.json"
            json.loads(doc.read_text(encoding="utf-8"))

    # -- negative (-) leg: corrupt/cycle/FFM/unmasked-leak -----------------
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

    def test_negative_unmasked_leak_stays_observable(self) -> None:
        """Negative (-): unmasked-async lock leak is byte-identical."""
        self.assertEqual(self.leak["frontend_rc"], 0,
                         self.leak.get("frontend_stderr_tail"))
        self.assertEqual(self.leak["frontend_missing"], [])
        self.assertTrue(self.leak["native_ok"],
                        self.leak.get("native_detail"))
        self.assertIn("leaked=True", str(self.leak.get("native_stdout")))
        self.assertTrue(self.leak["byte_identical_native"], self.leak)
        self.assertTrue(self.leak["holds"], self.leak)
        jvm = self.leak["jvm"]
        self.assertTrue(jvm.get("ok"), jvm)
        self.assertIn("leaked=True", str(jvm.get("jvm_stdout")))


class Slice6FixtureShape(unittest.TestCase):
    def test_flagship_graph_and_features(self) -> None:
        src = probe.fixture_slice6_sources()
        self.assertEqual(
            {p for p in src if p.endswith(".hs")},
            {f"{stem}.hs" for stem in EXPECTED_STEMS})
        # Bracketed-exception pattern: acquire/release log + in-body
        # throw caught deterministically, masking-state observation.
        self.assertIn("bracket", src["Bracket.hs"])
        self.assertIn("mask_", src["Bracket.hs"])
        self.assertIn("getMaskingState", src["Bracket.hs"])
        self.assertIn("acq", src["Bracket.hs"])
        # Masked STM queue worker: TQueue jobs/results, mask/throwTo/
        # finally lifecycle with takeMVar-observed cleanup.
        self.assertIn("Control.Concurrent.STM.TQueue", src["QueueWorker.hs"])
        self.assertIn("readTQueue", src["QueueWorker.hs"])
        self.assertIn("writeTQueue", src["QueueWorker.hs"])
        self.assertIn("throwTo", src["QueueWorker.hs"])
        self.assertIn("finally", src["QueueWorker.hs"])
        self.assertIn("ThreadKilled", src["QueueWorker.hs"])
        # Strict binary frames: strict fields, big-endian
        # length-prefix, explicit Left refusal on truncation.
        self.assertIn("StrictData", src["Frame.hs"])
        self.assertIn("!Word8", src["Frame.hs"])
        self.assertIn("encodeFrame", src["Frame.hs"])
        self.assertIn("decodeFrame", src["Frame.hs"])
        self.assertIn("truncated-payload", src["Frame.hs"])
        self.assertIn("truncated-header", src["Frame.hs"])
        # Pure SHA-256: schedule/rounds, NIST-vector entry point.
        self.assertIn("sha256Hex", src["Sha256.hs"])
        self.assertIn("rotateR", src["Sha256.hs"])
        self.assertIn("0x428a2f98", src["Sha256.hs"])
        self.assertIn("0x5be0cd19", src["Sha256.hs"])
        # Unmasked-leak negative probe shape.
        self.assertIn("takeMVar lock", probe.NEGATIVE_UNMASKED["LeakDemo.hs"])
        self.assertIn("throwTo", probe.NEGATIVE_UNMASKED["LeakDemo.hs"])
        self.assertIn("leaked=", probe.NEGATIVE_UNMASKED["LeakDemo.hs"])
        # FFM-boundary negative probe shape (shared with slice 5).
        self.assertIn("ForeignFunctionInterface",
                      probe.NEGATIVE_FFM["FfmBad.hs"])
        self.assertIn("foreign import ccall", probe.NEGATIVE_FFM["FfmBad.hs"])
        self.assertIn("totally_bogus_symbol_xyz",
                      probe.NEGATIVE_FFM["FfmBad.hs"])
        # Every expected oracle line is pinned by the runner contract.
        self.assertEqual(len(probe.EXPECTED_SLICE6_LINES), 8)

    def test_cli_fixture_mapping_carries_closure_docs(self) -> None:
        """Regression: --fixture slice6 maps to its closure-doc set.

        Guards the lane wiring (a slice-6 CLI run without the
        unit-stm TQueue document links refused): the mapping must
        hand the CLI the exact sources, expected lines, and closure
        tuple, and the tuple must resolve to real files.
        """
        fixture, expected, closure_names = probe.fixture_for("slice6")
        self.assertEqual(set(fixture or {}),
                         set(probe.fixture_slice6_sources()))
        self.assertEqual(tuple(expected or ()), probe.EXPECTED_SLICE6_LINES)
        self.assertEqual(list(closure_names or ()),
                         list(probe.SLICE6_CLOSURE_DOCS))
        self.assertTrue(probe.closure_doc_paths(closure_names or ()))
        fx4, _, cl4 = probe.fixture_for("slice4")
        self.assertTrue(fx4)
        self.assertIsNone(cl4)
        fx5, _, cl5 = probe.fixture_for("slice5")
        self.assertTrue(fx5)
        self.assertEqual(list(cl5 or ()), list(probe.SLICE5_CLOSURE_DOCS))
        fx0, _, cl0 = probe.fixture_for("closure")
        self.assertTrue(fx0)
        self.assertIsNone(cl0)
        self.assertEqual(probe.fixture_for("nope"), (None, None, None))

    def test_closure_set_shape(self) -> None:
        self.assertEqual(list(probe.SLICE6_CLOSURE_DOCS),
                         list(probe.SLICE5_CLOSURE_DOCS))
        self.assertEqual(len(probe.SLICE6_CLOSURE_DOCS), 4)
        self.assertTrue(probe.SLICE6_CLOSURE_DOCS[3].endswith(
            "Control.Concurrent.STM.TQueue.jstg.json"))
        self.assertTrue(all(Path(d).suffix == ".json"
                            for d in probe.SLICE6_CLOSURE_DOCS))


class Slice6ClosureDoc(unittest.TestCase):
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
