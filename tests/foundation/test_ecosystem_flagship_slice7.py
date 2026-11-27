#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Live flagship-closure triad (slice 7): regression + positive (+) + negative (-).

Exercises the slice-7 flagship closure from
``scripts/run_stackage_live_closure.py`` (``FIXTURE_SLICE7``): the
strict-State/CPS parser-combinator + IORef/MVar worker-pool +
``mask``/``bracketOnError`` structured-cleanup + deterministic
JSON/wire-framing patterns real simplex-chat / cardano-node module
graphs need beyond slice 6 — a CPS parser with strict offset/depth
state (peek-committed JSON dispatch, explicit ``unclosed-*`` refusal),
an ``IORef``/``MVar`` worker pool with masked
``bracketOnError``-guarded spawning digesting framed payloads,
``bracketOnError`` acquire/release logs (failing and clean paths), an
uninterruptible-masking-state observation, a masked
``throwTo``/``finally`` cleanup kill, and a seeded multi-input corpus
(three seeds in one run) with length-prefixed big-endian wire
framing — as ONE real ``ghc-jvm-frontend --jstg-out`` ``-c``
(``-no-link``) batch, linked through the real
``UpstreamTestsuiteBatchDriver`` (with the slice-5 closure set — the
pool uses only ``MVar``/``IORef``/``forkIO``, so no new mint is
needed) into a program JAR, run under the real ``ghcjvm.rts.Main``
on Temurin 25, and compared byte-for-byte against the pinned native
oracle ``ghc`` run (``INV-QUAL-001``/``INV-QUAL-002`` differential
oracle).

- regression: re-running the frontend batch emits byte-identical
  ``.jstg.json`` documents (deterministic emission; stale docs never
  mask a failed rebuild), and the committed unit-``stm`` closure
  document matches its pinned sha256;
- positive (+): every valid boundary module emits a parseable doc,
  the JVM stdout is byte-identical to the native oracle stdout
  carrying every exact expected flagship line (cleanup logs,
  uninterruptible masking state, per-seed pool digests, wire
  round-trip/reparse verdicts, delimiter/truncation refusals);
- negative (-): a corrupt module and a two-module import cycle
  without ``.hs-boot`` are both refused fail-closed (nonzero exit,
  no usable document), a corrupted slice-7 dependency (truncated
  ``JsonWire``) is refused fail-closed, the unclosed-delimiter
  refusal-only program agrees byte-for-byte with the oracle on every
  refusal line, and the deliberately unmasked async worker observably
  leaks its ``MVar`` lock byte-identically on both runtimes
  (``leaked=True``: the bug stays observable, so the masked/
  ``bracketOnError`` worker-pool pattern is load-bearing, never
  incidental).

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
#: change, never to force a pass). Slice 7 reuses the slice-5 closure
#: set: its pool uses only MVar/IORef/forkIO.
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

EXPECTED_STEMS = sorted(["App", "Cleanup", "JsonWire", "Main",
                         "StrictParse", "WorkPool"])

CLOSURE_NAMES = [Path(d).name for d in probe.SLICE7_CLOSURE_DOCS]


@unittest.skipUnless(
    HAVE_TOOLS, "needs ghc-jvm-frontend + oracle ghc + JVM build root")
class Slice7LiveTriad(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        cls._tmp = tempfile.TemporaryDirectory(
            prefix="stackage-ecosystem-slice7-")
        # Canonicalize once: Cleanup.hs calls ioError (HasCallStack),
        # so GHC bakes the absolute source path into a SrcLoc CAF in
        # Cleanup.jstg.json (faithful upstream behavior, as in .hi
        # files). Both frontend batches must spell the path identically
        # (macOS /var vs /private/var) for the byte-identity leg.
        cls.workdir = Path(cls._tmp.name).resolve()
        assert FRONTEND is not None and GHC is not None
        closure_docs = probe.closure_doc_paths(probe.SLICE7_CLOSURE_DOCS)
        assert closure_docs, "slice-7 closure docs missing"
        cls.closure_docs = closure_docs
        rec = probe.run_live_closure(
            cls.workdir, FRONTEND, GHC,
            fixture=probe.fixture_slice7_sources(),
            expected_lines=probe.EXPECTED_SLICE7_LINES,
            closure_docs=closure_docs)
        # Second frontend batch: byte-identity check input.
        src = cls.workdir / "src"
        mods = sorted(src.glob("*.hs"))
        out2, obj2 = cls.workdir / "jstg2", cls.workdir / "obj2"
        rc2, _ = probe.compile_frontend_batch(FRONTEND, src, out2,
                                              obj2, mods)
        # Slice-7 negative probes: unclosed-delimiter differential,
        # corrupted-dependency refusal, and unmasked-leak observability
        # (all fail-closed differential legs).
        assert BUILD_ROOT is not None and JAVA_BIN is not None
        unclosed = probe.run_unclosed_delim_probe(
            cls.workdir, FRONTEND, GHC, BUILD_ROOT, JAVA_BIN,
            closure_docs=closure_docs)
        corrupt_dep = probe.run_corrupt_dep_probe(cls.workdir, FRONTEND)
        leak = probe.run_unmasked_leak_probe(
            cls.workdir, FRONTEND, GHC, BUILD_ROOT, JAVA_BIN,
            closure_docs=closure_docs)
        cls.record: dict = rec
        cls.rc2 = rc2
        cls.out2 = out2
        cls.unclosed: dict = unclosed
        cls.corrupt_dep: dict = corrupt_dep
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
        for line in probe.EXPECTED_SLICE7_LINES:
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
        for line in probe.EXPECTED_SLICE7_LINES:
            self.assertIn(line, str(jvm.get("jvm_stdout")))

    def test_positive_cleanup_and_mask_lines_live(self) -> None:
        """Positive (+): bracketOnError/mask-state/kill lines run on JVM."""
        jvm = self.record["jvm"]
        out = str(jvm.get("jvm_stdout"))
        self.assertIn("onerror=acq,body,rel/caught", out)
        self.assertIn("cleanpath=a,b/42", out)
        self.assertIn("maskstate=MaskedUninterruptible", out)
        self.assertIn("maskedkill=cleaned", out)

    def test_positive_seeded_pool_lines_live(self) -> None:
        """Positive (+): every seed's pool digest runs on the JVM."""
        jvm = self.record["jvm"]
        out = str(jvm.get("jvm_stdout"))
        self.assertIn(
            "seed=7/jobs=4/depth=2/roundtrip=ok/reparse=ok/pool=4/"
            "digest=cca4c6f3", out)
        self.assertIn(
            "seed=13/jobs=4/depth=2/roundtrip=ok/reparse=ok/pool=4/"
            "digest=715060f4", out)
        self.assertIn(
            "seed=42/jobs=4/depth=2/roundtrip=ok/reparse=ok/pool=4/"
            "digest=6624ec2a", out)

    def test_positive_refusal_lines_live(self) -> None:
        """Positive (+): delimiter/truncation refusals run on the JVM."""
        jvm = self.record["jvm"]
        out = str(jvm.get("jvm_stdout"))
        self.assertIn(
            "unclosed=unclosed-quote/unclosed-brace/unclosed-bracket", out)
        self.assertIn("truncated=truncated-header/truncated-payload", out)

    def test_positive_docs_are_wellformed_json(self) -> None:
        """Positive (+): every emitted doc parses as JSON."""
        for stem in self.record["frontend_emitted"]:
            doc = self.workdir / "jstg" / f"{stem}.jstg.json"
            json.loads(doc.read_text(encoding="utf-8"))

    # -- negative (-) leg: corrupt/cycle/dep/unclosed/unmasked -----------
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

    def test_negative_corrupt_dep_refused(self) -> None:
        """Negative (-): corrupted JsonWire dep fails closed."""
        self.assertTrue(self.corrupt_dep["refused"], self.corrupt_dep)
        self.assertNotEqual(self.corrupt_dep["rc"], 0)

    def test_negative_unclosed_delims_agree(self) -> None:
        """Negative (-): refusal-only run is byte-identical to oracle."""
        self.assertEqual(self.unclosed["frontend_rc"], 0,
                         self.unclosed.get("frontend_stderr_tail"))
        self.assertEqual(self.unclosed["frontend_missing"], [])
        self.assertTrue(self.unclosed["native_ok"],
                        self.unclosed.get("native_detail"))
        for marker in probe.NEGATIVE7_MARKERS:
            self.assertIn(marker, str(self.unclosed.get("native_stdout")))
        self.assertTrue(self.unclosed["byte_identical_native"], self.unclosed)
        self.assertTrue(self.unclosed["holds"], self.unclosed)
        jvm = self.unclosed["jvm"]
        self.assertTrue(jvm.get("ok"), jvm)
        for marker in probe.NEGATIVE7_MARKERS:
            self.assertIn(marker, str(jvm.get("jvm_stdout")))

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


class Slice7FixtureShape(unittest.TestCase):
    def test_flagship_graph_and_features(self) -> None:
        src = probe.fixture_slice7_sources()
        self.assertEqual(
            {p for p in src if p.endswith(".hs")},
            {f"{stem}.hs" for stem in EXPECTED_STEMS})
        # Strict-State/CPS parser: strict state fields, CPS newtype
        # with success/failure continuations, peek-committed dispatch,
        # explicit unclosed-delimiter refusals.
        self.assertIn("!Int", src["StrictParse.hs"])
        self.assertIn("pOff", src["StrictParse.hs"])
        self.assertIn("pDepth", src["StrictParse.hs"])
        self.assertIn("newtype Parser", src["StrictParse.hs"])
        self.assertIn("pPeek", src["StrictParse.hs"])
        self.assertIn("parseJValFull", src["StrictParse.hs"])
        self.assertIn("unclosed-quote", src["StrictParse.hs"])
        self.assertIn("unclosed-brace", src["StrictParse.hs"])
        self.assertIn("unclosed-bracket", src["StrictParse.hs"])
        # Deterministic JSON/wire framing: canonical encoder,
        # big-endian length prefix, truncated-input refusal.
        self.assertIn("encodeJVal", src["JsonWire.hs"])
        self.assertIn("encodeMsg", src["JsonWire.hs"])
        self.assertIn("decodeMsg", src["JsonWire.hs"])
        self.assertIn("truncated-payload", src["JsonWire.hs"])
        self.assertIn("truncated-header", src["JsonWire.hs"])
        # IORef/MVar worker pool: masked bracketOnError-guarded spawn,
        # strict counter, schedule-independent sorted results.
        self.assertIn("newIORef", src["WorkPool.hs"])
        self.assertIn("atomicModifyIORef'", src["WorkPool.hs"])
        self.assertIn("bracketOnError", src["WorkPool.hs"])
        self.assertIn("sortBy", src["WorkPool.hs"])
        # Structured exception cleanup: failing + clean bracketOnError
        # paths, uninterruptible masking state, masked kill cleanup.
        self.assertIn("bracketOnError", src["Cleanup.hs"])
        self.assertIn("uninterruptibleMask", src["Cleanup.hs"])
        self.assertIn("getMaskingState", src["Cleanup.hs"])
        self.assertIn("maskedkill", src["Cleanup.hs"])
        # Seeded multi-input corpus ties the stages together.
        self.assertIn("seedDocs", src["App.hs"])
        self.assertIn("reportFor", src["App.hs"])
        self.assertIn("[7, 13, 42]", src["Main.hs"])
        # Refusal-only negative Main shape.
        self.assertIn("parseMsgText", probe.NEGATIVE7_BADMAIN)
        self.assertIn("bad-quote", probe.NEGATIVE7_BADMAIN)
        self.assertIn("bad-trunc", probe.NEGATIVE7_BADMAIN)
        # Every expected oracle line is pinned by the runner contract.
        self.assertEqual(len(probe.EXPECTED_SLICE7_LINES), 9)

    def test_cli_fixture_mapping_carries_closure_docs(self) -> None:
        """Regression: --fixture slice7 maps to its closure-doc set.

        Guards the lane wiring (a slice-7 CLI run without the
        unit-stm TQueue document links refused): the mapping must
        hand the CLI the exact sources, expected lines, and closure
        tuple, and the tuple must resolve to real files.
        """
        fixture, expected, closure_names = probe.fixture_for("slice7")
        self.assertEqual(set(fixture or {}),
                         set(probe.fixture_slice7_sources()))
        self.assertEqual(tuple(expected or ()), probe.EXPECTED_SLICE7_LINES)
        self.assertEqual(list(closure_names or ()),
                         list(probe.SLICE7_CLOSURE_DOCS))
        self.assertTrue(probe.closure_doc_paths(closure_names or ()))
        fx4, _, cl4 = probe.fixture_for("closure")
        self.assertTrue(fx4)
        self.assertIsNone(cl4)
        fx5, _, cl5 = probe.fixture_for("slice5")
        self.assertTrue(fx5)
        self.assertEqual(list(cl5 or ()), list(probe.SLICE5_CLOSURE_DOCS))
        fx6, _, cl6 = probe.fixture_for("slice6")
        self.assertTrue(fx6)
        self.assertEqual(list(cl6 or ()), list(probe.SLICE6_CLOSURE_DOCS))
        self.assertEqual(probe.fixture_for("nope"), (None, None, None))

    def test_closure_set_shape(self) -> None:
        self.assertEqual(list(probe.SLICE7_CLOSURE_DOCS),
                         list(probe.SLICE6_CLOSURE_DOCS))
        self.assertEqual(len(probe.SLICE7_CLOSURE_DOCS), 4)
        self.assertTrue(probe.SLICE7_CLOSURE_DOCS[3].endswith(
            "Control.Concurrent.STM.TQueue.jstg.json"))
        self.assertTrue(all(Path(d).suffix == ".json"
                            for d in probe.SLICE7_CLOSURE_DOCS))


class Slice7ClosureDoc(unittest.TestCase):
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
