#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Live flagship-closure triad (slice 4): regression + positive (+) + negative (-).

Exercises the slice-4 flagship closure from
``scripts/run_stackage_live_closure.py`` (``FIXTURE_SLICE4``): the
diamond/typeclass/GADT/strict-data/``.hs-boot`` shape extended with
the multi-module language features the simplex-chat / cardano-node
admission models classify as admitted — STM transactions (ledger +
``retry`` coordination across ``forkIO``), ``MVar`` + ``mask``/
async ``throwTo`` interruption, ``DerivingVia``/``Generic``
dictionaries, ``ByteArray#`` primops (new/write/freeze/index/sizeof/
copy, ``Word8#`` spelling), unboxed tuples/sums, and a
``TypeFamilies``/``DataKinds``/``PolyKinds`` GADT module — as ONE
real ``ghc-jvm-frontend --jstg-out`` ``-c`` (``-no-link``) batch,
linked through the real ``UpstreamTestsuiteBatchDriver`` into a
program JAR, run under the real ``ghcjvm.rts.Main`` on Temurin 25,
and compared byte-for-byte against the pinned native oracle ``ghc``
run (``INV-QUAL-001``/``INV-QUAL-002`` differential oracle).

- regression: re-running the frontend batch emits byte-identical
  ``.jstg.json`` documents (deterministic emission; stale docs never
  mask a failed rebuild);
- positive (+): every valid boundary module emits a parseable doc,
  the mutual ``SlicePing``/``SlicePong`` ``.hs-boot`` pair links and
  runs, and the JVM stdout is byte-identical to the native oracle
  stdout carrying every exact expected flagship line;
- negative (-): a corrupt module and a two-module import cycle
  without ``.hs-boot`` are both refused fail-closed (nonzero exit,
  no usable document).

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

EXPECTED_STEMS = sorted([
    "Main", "SliceBase", "SliceBuf", "SliceFam", "SliceLedger",
    "SlicePing", "SlicePong", "SliceTop", "SliceUnboxed", "SliceWorker",
])


@unittest.skipUnless(
    HAVE_TOOLS, "needs ghc-jvm-frontend + oracle ghc + JVM build root")
class Slice4LiveTriad(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        cls._tmp = tempfile.TemporaryDirectory(
            prefix="stackage-ecosystem-slice4-")
        cls.workdir = Path(cls._tmp.name)
        assert FRONTEND is not None and GHC is not None
        rec = probe.run_live_closure(
            cls.workdir, FRONTEND, GHC,
            fixture=probe.fixture_slice4_sources(),
            expected_lines=probe.EXPECTED_SLICE4_LINES)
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
    def test_positive_closure_emits_all_modules(self) -> None:
        """Positive (+): all flagship docs emitted; boot pair present."""
        self.assertEqual(self.record["frontend_missing"], [])
        self.assertEqual(sorted(self.record["frontend_emitted"]),
                         EXPECTED_STEMS)
        self.assertEqual(self.record["boot_interface"],
                         "SlicePing.hs-boot")
        self.assertTrue(self.record["boot_present"])
        for stem in ("SlicePing", "SlicePong"):
            self.assertIn(stem, self.record["frontend_emitted"])

    def test_positive_oracle_carries_every_flagship_line(self) -> None:
        """Positive (+): native oracle output carries every exact line."""
        self.assertTrue(self.record["native_ok"],
                        self.record.get("native_detail"))
        self.assertTrue(self.record["byte_identical_expected"],
                        self.record.get("native_stdout"))
        for line in probe.EXPECTED_SLICE4_LINES:
            self.assertIn(line, str(self.record.get("native_stdout")))

    def test_positive_jvm_byte_identical_to_native(self) -> None:
        """Positive (+): linked JVM run matches the native oracle bytes."""
        jvm = self.record["jvm"]
        self.assertTrue(jvm.get("ok"), jvm)
        self.assertEqual(jvm.get("link_status"), "ok", jvm)
        self.assertTrue(self.record["jvm_byte_identical_native"],
                        (self.record.get("native_stdout"),
                         jvm.get("jvm_stdout")))
        for line in probe.EXPECTED_SLICE4_LINES:
            self.assertIn(line, str(jvm.get("jvm_stdout")))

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


class Slice4FixtureShape(unittest.TestCase):
    def test_flagship_graph_and_features(self) -> None:
        src = probe.fixture_slice4_sources()
        self.assertEqual(
            {p for p in src if p.endswith(".hs")},
            {f"{stem}.hs" for stem in EXPECTED_STEMS})
        self.assertIn("SlicePing.hs-boot", src)
        # Diamond base: strict data + typeclass dictionary.
        self.assertIn("class Summable", src["SliceBase.hs"])
        self.assertIn("!String", src["SliceBase.hs"])
        # Flagship admission features, each in its own module.
        self.assertIn("DerivingVia", src["SliceBase.hs"])
        self.assertIn("Generic", src["SliceBase.hs"])
        self.assertIn("Control.Concurrent.STM", src["SliceLedger.hs"])
        self.assertIn("retry", src["SliceLedger.hs"])
        self.assertIn("throwTo", src["SliceWorker.hs"])
        self.assertIn("mask_", src["SliceWorker.hs"])
        self.assertIn("newByteArray#", src["SliceBuf.hs"])
        self.assertIn("copyMutableByteArray#", src["SliceBuf.hs"])
        self.assertIn("UnboxedTuples", src["SliceUnboxed.hs"])
        self.assertIn("UnboxedSums", src["SliceUnboxed.hs"])
        self.assertIn("TypeFamilies", src["SliceFam.hs"])
        self.assertIn("DataKinds", src["SliceFam.hs"])
        self.assertIn("GADTs", src["SliceFam.hs"])
        # Mutual/boot-style interface: SOURCE import + .hs-boot file.
        self.assertIn("{-# SOURCE #-}", src["SlicePong.hs"])
        self.assertIn("pingVal", src["SlicePing.hs-boot"])
        self.assertIn("SlicePong", src["SlicePing.hs"])
        self.assertIn("pingPlusPong", src["SliceTop.hs"])
        # Every expected oracle line is pinned by the runner contract.
        self.assertEqual(len(probe.EXPECTED_SLICE4_LINES), 8)


if __name__ == "__main__":
    unittest.main()
