# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 triad for w260 L0 live receipt ingestion.

Both live drivers gained end-to-end ``--ingest-into <summary>`` wiring
into the ``docs/reports/stackage-matrix-runs.json`` schema: the
receipt a driver just produced is re-verified fail-closed by the real
``ingest_stackage_results`` gates plus an exact ``INV-COMP-008``
``.pkg-cas`` epoch check (document epoch, fingerprint, and sha256 pin
must equal the current epoch exactly; drifted cells or targets
refuse), then merged additively into the summary. The Linux-9 native
GHC at ``/build/linux9-native-ghc/bin/ghc`` is a first-class toolchain
candidate on ``x86_64-linux-9`` (and only there).

Regression: neither driver accepted ``--ingest-into`` (``argparse``
exited 2), ``build_w258_receipt`` carried no ``epoch_sha256`` pin, and
no Linux-9 candidate named the native GHC path.

Positive (+): a matrix ``--all-layer`` run and a conformance
``linux9-l0`` plan both ingest into a fresh temp summary with the
exact current epoch stamps and canonical host provenance; a second
ingest merges additively; the Linux-9 GHC candidate resolves on both
drivers while Darwin/local lookups stay unchanged.

Negative (-): a drifted receipt epoch, a drifted ``--epoch`` pin, a
non-matrix existing summary, a synthetic-corpus marker, and
``--ingest-into`` combined with ``--dry-run`` on the matrix driver all
refuse fail-closed (exit 2 / ``ValueError``) with targets untouched.

Hermetic: every write lands in a temp directory; the repo
``docs/reports/stackage-matrix-runs.json`` (absent or present) is
byte-compared before/after and must never change. No builds, no
network, no remote hosts.
"""

from __future__ import annotations

import hashlib
import io
import json
import sys
import tempfile
import unittest
from contextlib import redirect_stderr, redirect_stdout
from pathlib import Path
from unittest import mock

ROOT = Path(__file__).resolve().parents[2]
SCRIPTS = ROOT / "scripts"
if str(SCRIPTS) not in sys.path:
    sys.path.insert(0, str(SCRIPTS))

import run_stackage_matrix as matrix  # noqa: E402
import run_stackage_conformance as conformance  # noqa: E402
import ingest_stackage_results as ingest  # noqa: E402

LINUX = "x86_64-linux-9"
LINUX9_GHC = "/build/linux9-native-ghc/bin/ghc"
SUMMARY_REL = ROOT / "docs" / "reports" / "stackage-matrix-runs.json"

FAKE_SMOKE = [
    {"name": "zeta", "version": "1.0", "profile": "pure", "wave": 1,
     "buildStatus": "built", "layer": "L0", "suites": []},
    {"name": "alpha", "version": "2.1", "profile": "pure", "wave": 1,
     "buildStatus": "built", "layer": "L0", "suites": []},
    {"name": "base", "version": "4.18", "profile": "pure", "wave": 0,
     "buildStatus": "built", "layer": "L0", "suites": []},
    {"name": "webby", "version": "0.3", "profile": "pure", "wave": 2,
     "buildStatus": "built", "layer": "L1", "suites": []},
]


def _summary_bytes() -> bytes | None:
    return SUMMARY_REL.read_bytes() if SUMMARY_REL.is_file() else None


def _matrix_main(argv: list[str]) -> tuple[int, str]:
    buf = io.StringIO()
    with redirect_stdout(buf), redirect_stderr(buf):
        return matrix.main(argv), buf.getvalue()


def _conformance_main(argv: list[str]) -> tuple[int, str]:
    buf = io.StringIO()
    with redirect_stdout(buf), redirect_stderr(buf):
        return conformance.main(argv), buf.getvalue()


def _patched_smoke():
    return mock.patch.object(matrix, "load_smoke_set",
                             return_value=[dict(p) for p in FAKE_SMOKE])


class _Base(unittest.TestCase):
    def setUp(self):
        self._tmp = tempfile.TemporaryDirectory(prefix="w260-ingest-")
        self.addCleanup(self._tmp.cleanup)
        self.tmp = Path(self._tmp.name)
        self._summary_before = _summary_bytes()
        self.addCleanup(self._assert_summary_untouched)

    def _assert_summary_untouched(self):
        self.assertEqual(_summary_bytes(), self._summary_before)


class RegressionIngestSurface(_Base):
    def test_regression_matrix_ingest_into_flag_accepted(self):
        """Matrix driver ingests end-to-end instead of exiting 2."""
        out = self.tmp / "receipt.json"
        summary = self.tmp / "stackage-matrix-runs.json"
        with _patched_smoke():
            code, _ = _matrix_main(
                ["--layer", "L0", "--all-layer", "--variant", "stock",
                 "--out", str(out), "--ingest-into", str(summary)])
        self.assertEqual(code, 0)
        self.assertTrue(out.is_file())
        self.assertTrue(summary.is_file())

    def test_regression_conformance_ingest_into_flag_accepted(self):
        """Conformance linux9-l0 plan ingests instead of exiting 2."""
        receipt = self.tmp / "planned.json"
        summary = self.tmp / "summary.json"
        code, _ = _conformance_main(
            ["linux9-l0", "--linux9", "--package", "text==2.1",
             "--target-variant", "stock",
             "--emit-receipt", str(receipt),
             "--ingest-into", str(summary)])
        self.assertEqual(code, 0)
        self.assertTrue(summary.is_file())

    def test_regression_w258_receipt_carries_epoch_sha256(self):
        """Planned conformance receipts pin the exact epoch sha256."""
        epoch = conformance.compute_pkg_cas_epoch()
        doc = conformance.build_w258_receipt(
            packages=[("text", "2.1")], variants=["stock"],
            host=LINUX, layer="L0", epoch=epoch)
        self.assertEqual(doc["epoch_sha256"], matrix.epoch_sha256(epoch))
        self.assertEqual(doc["pkg_cas_epoch"], epoch)

    def test_regression_linux9_native_ghc_candidate(self):
        """The Linux-9 native GHC path is offered on linux-9 only."""
        self.assertEqual(matrix.LINUX9_NATIVE_GHC_BIN, LINUX9_GHC)
        self.assertEqual(conformance.LINUX9_NATIVE_GHC_BIN, LINUX9_GHC)
        self.assertEqual(matrix.linux9_native_ghc_bin(LINUX), LINUX9_GHC)
        self.assertEqual(matrix.linux9_native_ghc_bin("linux-9"), LINUX9_GHC)
        self.assertIsNone(matrix.linux9_native_ghc_bin(None))
        self.assertIsNone(matrix.linux9_native_ghc_bin("aarch64-darwin-3.lan"))
        self.assertIn(LINUX9_GHC,
                      matrix.remote_toolchain_candidates(LINUX, "ghc"))
        self.assertIn(LINUX9_GHC,
                      conformance.remote_toolchain_candidates(LINUX, "ghc"))


class PositiveLiveIngest(_Base):
    def test_positive_matrix_ingest_exact_epoch_and_schema(self):
        out = self.tmp / "receipt.json"
        summary = self.tmp / "stackage-matrix-runs.json"
        with _patched_smoke():
            code, text = _matrix_main(
                ["--layer", "L0", "--all-layer", "--variant", "stock",
                 "--out", str(out), "--ingest-into", str(summary)])
        self.assertEqual(code, 0, text)
        doc = json.loads(summary.read_text(encoding="utf-8"))
        current = matrix.compute_matrix_epoch()
        self.assertEqual(doc["schema"], matrix.SCHEMA)
        self.assertEqual(doc["tool"], matrix.TOOL)
        self.assertEqual(doc["tool_version"], matrix.TOOL_VERSION)
        self.assertEqual(doc["pkg_cas_epoch"], current)
        self.assertEqual(doc["pkg_cas_epoch_fingerprint"],
                         matrix.epoch_fingerprint(current))
        self.assertEqual(doc["epoch_sha256"], matrix.epoch_sha256(current))
        self.assertEqual(doc["summary"]["cells_total"], 3)
        self.assertEqual(ingest.check_receipt(doc), [])

    def test_positive_conformance_ingest_linux9_provenance(self):
        receipt = self.tmp / "planned.json"
        summary = self.tmp / "summary.json"
        code, text = _conformance_main(
            ["linux9-l0", "--linux9", "--package", "text==2.1",
             "--package", "base==4.18",
             "--target-variant", "stock,temurin-jar",
             "--emit-receipt", str(receipt),
             "--ingest-into", str(summary)])
        self.assertEqual(code, 0, text)
        doc = json.loads(summary.read_text(encoding="utf-8"))
        current = matrix.compute_matrix_epoch()
        self.assertEqual(doc["remote_host"], LINUX)
        self.assertEqual(doc["remote_arch"], "x86_64-linux")
        self.assertEqual(doc["pkg_cas_epoch"], current)
        self.assertEqual(doc["epoch_sha256"], matrix.epoch_sha256(current))
        self.assertEqual(doc["summary"]["cells_total"], 4)
        self.assertEqual(
            ingest.check_receipt(doc, expected_host=LINUX,
                                 expected_layer="L0"), [])

    def test_positive_second_ingest_merges_additively(self):
        summary = self.tmp / "summary.json"
        for name in ("alpha", "base"):
            code, text = _conformance_main(
                ["linux9-l0", "--linux9", "--package", "%s==1.0" % name,
                 "--target-variant", "stock",
                 "--ingest-into", str(summary)])
            self.assertEqual(code, 0, text)
        doc = json.loads(summary.read_text(encoding="utf-8"))
        self.assertEqual(doc["summary"]["cells_total"], 2)
        self.assertEqual(sorted(doc["packages"]), ["alpha", "base"])

    def test_positive_linux9_ghc_only_on_linux(self):
        """Darwin/local candidate lists stay exactly as before."""
        self.assertEqual(
            matrix.remote_toolchain_candidates(None, "ghc"), ["ghc"])
        self.assertEqual(
            conformance.remote_toolchain_candidates(
                "aarch64-darwin-3.lan", "ghc"), ["ghc"])
        self.assertNotIn(
            LINUX9_GHC,
            matrix.remote_toolchain_candidates(LINUX, "cabal"))


class NegativeFailClosed(_Base):
    def test_negative_drifted_receipt_epoch_refuses_untouched(self):
        """A receipt whose doc epoch drifted never reaches the summary."""
        epoch = conformance.compute_pkg_cas_epoch()
        doc = conformance.build_w258_receipt(
            packages=[("text", "2.1")], variants=["stock"],
            host=LINUX, layer="L0", epoch=epoch)
        doc["pkg_cas_epoch"] = {k: "f" * 12 for k in epoch}
        doc["pkg_cas_epoch_fingerprint"] = conformance.epoch_fingerprint(
            doc["pkg_cas_epoch"])
        summary = self.tmp / "summary.json"
        with self.assertRaises(ValueError) as ctx:
            matrix.ingest_docs_into_summary(
                [doc], summary, expected_host=LINUX, expected_layer="L0")
        self.assertIn("stale-pkg-cas-epoch", str(ctx.exception))
        self.assertFalse(summary.exists())

    def test_negative_drifted_target_epoch_refuses_untouched(self):
        """An existing summary at a stale epoch is never merged over."""
        epoch = matrix.compute_matrix_epoch()
        doc = matrix.run_shard(
            [dict(p) for p in FAKE_SMOKE if p["layer"] == "L0"],
            ["stock"], timeout=60.0, jobs=1, shard_label=None,
            epoch=epoch)
        doc["remote_host"] = None
        doc["remote_arch"] = matrix.host_os_arch(None)
        summary = self.tmp / "summary.json"
        matrix.ingest_docs_into_summary([doc], summary)
        before = summary.read_bytes()
        again = json.loads(json.dumps(doc))
        again["cells"]["alpha\0stock"]["status"] = "FAIL"
        with self.assertRaises(ValueError):
            matrix.ingest_docs_into_summary(
                [again], summary,
                expected_epoch={k: "e" * 12 for k in epoch})
        self.assertEqual(summary.read_bytes(), before)

    def test_negative_wrong_epoch_pin_conformance(self):
        summary = self.tmp / "summary.json"
        code, _ = _conformance_main(
            ["linux9-l0", "--linux9", "--package", "text==2.1",
             "--target-variant", "stock", "--epoch", "0" * 64,
             "--ingest-into", str(summary)])
        self.assertEqual(code, 2)
        self.assertFalse(summary.exists())

    def test_negative_wrong_epoch_pin_matrix(self):
        out = self.tmp / "receipt.json"
        summary = self.tmp / "summary.json"
        with _patched_smoke():
            code, _ = _matrix_main(
                ["--layer", "L0", "--all-layer", "--variant", "stock",
                 "--epoch", "0" * 64, "--out", str(out),
                 "--ingest-into", str(summary)])
        self.assertEqual(code, 2)
        self.assertFalse(summary.exists())

    def test_negative_non_matrix_target_refused_untouched(self):
        epoch = conformance.compute_pkg_cas_epoch()
        doc = conformance.build_w258_receipt(
            packages=[("text", "2.1")], variants=["stock"],
            host=LINUX, layer="L0", epoch=epoch)
        summary = self.tmp / "summary.json"
        summary.write_text('{"legacy": true}\n', encoding="utf-8")
        with self.assertRaises(ValueError):
            matrix.ingest_docs_into_summary(
                [doc], summary, expected_host=LINUX, expected_layer="L0")
        self.assertEqual(summary.read_text(encoding="utf-8"),
                         '{"legacy": true}\n')

    def test_negative_synthetic_marker_refused_untouched(self):
        epoch = conformance.compute_pkg_cas_epoch()
        doc = conformance.build_w258_receipt(
            packages=[("text", "2.1")], variants=["stock"],
            host=LINUX, layer="L0", epoch=epoch)
        first = sorted(doc["cells"])[0]
        doc["cells"][first]["note"] = "emitted by WasmGcLiveWasiEmitter"
        summary = self.tmp / "summary.json"
        with self.assertRaises(ValueError):
            matrix.ingest_docs_into_summary(
                [doc], summary, expected_host=LINUX, expected_layer="L0")
        self.assertFalse(summary.exists())

    def test_negative_matrix_ingest_into_with_dry_run_refused(self):
        summary = self.tmp / "summary.json"
        with _patched_smoke():
            code, _ = _matrix_main(
                ["--layer", "L0", "--all-layer", "--variant", "stock",
                 "--dry-run", "--ingest-into", str(summary)])
        self.assertEqual(code, 2)
        self.assertFalse(summary.exists())


if __name__ == "__main__":
    unittest.main()
