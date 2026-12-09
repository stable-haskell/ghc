# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 triad for the Stackage L0..L3 receipt auto-ingestor.

Owned scope (exactly these two files, nothing else):

    scripts/ingest_stackage_results.py
    tests/foundation/test_stackage_w257_ingest_triad.py (this file)

Contract: ``ingest_stackage_results.py`` consumes matrix-schema receipt
documents written by ``scripts/run_stackage_matrix.py`` (L0 shards,
``--merge-shards`` output, single-run ``--out`` files) and by the
sharded offload drivers ``scripts/run_stackage_l1_driver.py`` /
``scripts/run_stackage_l2_l3_driver.py``, enforcing canonical variant
keys (``scripts/compiler_variants.py`` ``VARIANT_ORDER``), canonical
``L0..L3`` layer tags, platform/host provenance
(``remote_host``/``remote_arch`` parity, optional ``--expected-host``),
and fail-closed refusal (exit 2, ``--out`` untouched) on stale/foreign
receipts, synthetic-corpus fingerprints, and synthetic/unverified cells
(tampered suite-stdout digests, ``PASS`` cells missing the seeded
probe-kernel bytes, executed cells with no fresh suites claiming a
differential verdict, fabricated ``diff_vs_stock`` claims) before
merging verified cells additively into a Stackage summary JSON.

Triad layout (INV-QUAL-007):

* regression: a tampered suite-stdout digest, and a fabricated
  ``MATCH`` on an executed cell that ran no fresh suites, both refuse
  failing-first with ``--out`` untouched.
* positive (+): a valid L0 receipt (stock oracle + ``temurin-jar``
  ``PASS`` pair plus one honest ``PENDING`` cell) ingests to a fresh
  ``--out`` with correct summary counts and byte-identical output on
  repeat; an all-``PENDING`` receipt ingests honestly; a second receipt
  merges additively without clobbering executed cells; ``--dry-run``
  verifies without writing.
* negative (-): stale ``tool_version``, unknown variant, non-canonical
  layer, ``--expected-host`` mismatch, synthetic-corpus markers, zero
  cells, a ``PASS`` cell missing seeded probe bytes, a missing digest
  on an executed cell, a non-matrix existing ``--out``, and a bad
  ``--expected-host`` all refuse fail-closed (exit 2).
"""

from __future__ import annotations

import copy
import hashlib
import json
import subprocess
import sys
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
SCRIPTS = ROOT / "scripts"
if str(SCRIPTS) not in sys.path:
    sys.path.insert(0, str(SCRIPTS))

import run_stackage_matrix as matrix  # noqa: E402
import ingest_stackage_results as ingestor  # noqa: E402

INGEST = SCRIPTS / "ingest_stackage_results.py"

LOCAL_ARCH = matrix.host_os_arch(None)


def _probe_stdout(name: str, version: str) -> str:
    return matrix.probe_kernel_source(name, version)[1]


def _fresh_suite(stdout: str, status: str = "PASS") -> dict:
    return {
        "name": "probe",
        "origin": "matrix-probe",
        "legacy": False,
        "status": status,
        "exit_code": 0 if status == "PASS" else 1,
        "wall_seconds": 0.5,
        "stdout": stdout,
        "stderr": "",
    }


def _pending_cell(package: str, version: str, variant: str, layer: str = "L0") -> dict:
    cell = {
        "package": package,
        "version": version,
        "variant": variant,
        "wave": 0,
        "profile": "unknown",
        "layer": layer,
        "status": "PENDING",
        "exit_code": None,
        "timed_out": False,
        "build": {"command": [], "exit_code": None, "timed_out": False,
                  "stdout": "", "stderr": ""},
        "suites": [],
        "telemetry": matrix.empty_telemetry(),
        "test_telemetry": matrix.empty_telemetry(),
        "compile_wall_s": None,
        "compile_cpu_s": None,
        "compile_peak_rss_mb": None,
        "test_suite_rc": None,
        "test_suite_passed": 0,
        "test_suite_failed": 0,
        "test_suite_stdout_sha256": None,
        "diff_vs_stock": "UNRUN",
        "compiler_bin": None,
        "compiler_version": None,
        "commit": None,
        "host": None,
        "products": [],
        "artifact_bytes": 0,
        "meta": {},
        "note": "",
    }
    return cell


def _executed_cell(
    package: str,
    version: str,
    variant: str,
    status: str = "PASS",
    layer: str = "L0",
    stdout: str | None = None,
) -> dict:
    blob = _probe_stdout(package, version) if stdout is None else stdout
    cell = _pending_cell(package, version, variant, layer)
    cell["status"] = status
    cell["suites"] = [_fresh_suite(blob, "PASS" if status == "PASS" else "FAIL")]
    cell["test_suite_stdout_sha256"] = hashlib.sha256(blob.encode()).hexdigest()
    return cell


def _receipt(
    cells: dict,
    variants: list[str],
    *,
    remote_host: str | None = None,
    layer: str | None = None,
) -> dict:
    doc = {
        "schema": matrix.SCHEMA,
        "tool": matrix.TOOL,
        "tool_version": matrix.TOOL_VERSION,
        "shard": "shard 1/1",
        "packages": sorted({k.split("\0")[0] for k in cells}),
        "variants": list(variants),
        "cells": copy.deepcopy(cells),
        "summary": {"cells_total": len(cells)},
        "remote_host": remote_host,
        "remote_arch": matrix.host_os_arch(remote_host),
    }
    if layer is not None:
        doc["layer"] = layer
    matrix.annotate_diff_vs_stock(doc["cells"])
    return doc


def _valid_pair_cells(layer: str = "L0") -> dict:
    cells = {
        "text\0stock": _executed_cell("text", "2.1", "stock", "PASS", layer),
        "text\0temurin-jar": _executed_cell(
            "text", "2.1", "temurin-jar", "PASS", layer
        ),
        "bytestring\0stock": _pending_cell("bytestring", "0.12", "stock", layer),
    }
    return cells


def _write(path: Path, doc: dict) -> Path:
    path.write_text(json.dumps(doc, indent=2, sort_keys=True) + "\n",
                    encoding="utf-8")
    return path


def _run_cli(*argv: str) -> subprocess.CompletedProcess:
    return subprocess.run([sys.executable, str(INGEST), *argv],
                          capture_output=True, text=True, timeout=120,
                          cwd=str(ROOT))


class RegressionIngest(unittest.TestCase):
    """Failing-first reproducers: tampered and fabricated cells refuse."""

    def test_tampered_suite_stdout_digest_refuses(self):
        cells = _valid_pair_cells()
        with tempfile.TemporaryDirectory() as tmp:
            receipt = _write(Path(tmp) / "shard.json",
                             _receipt(cells, ["stock", "temurin-jar"]))
            # Tamper after honest annotation: claim a digest that does
            # not match the suite stdout (the matrix annotator
            # self-heals digests, so post-generation tampering is the
            # honest failing-first shape).
            doc = json.loads(receipt.read_text(encoding="utf-8"))
            doc["cells"]["text\0temurin-jar"]["test_suite_stdout_sha256"] = (
                "0" * 64
            )
            receipt.write_text(json.dumps(doc, indent=2, sort_keys=True) + "\n",
                               encoding="utf-8")
            out = Path(tmp) / "summary.json"
            proc = _run_cli("--receipt", str(receipt), "--out", str(out))
            self.assertEqual(proc.returncode, 2)
            self.assertIn("digest mismatch", proc.stderr)
            self.assertFalse(out.exists())

    def test_fabricated_match_without_fresh_suites_refuses(self):
        cells = _valid_pair_cells()
        # Fabricate: executed cell ran no fresh suites yet claims MATCH.
        pending = cells["bytestring\0stock"]
        pending["status"] = "FAIL"
        pending["diff_vs_stock"] = "MATCH"
        with tempfile.TemporaryDirectory() as tmp:
            receipt = _write(Path(tmp) / "shard.json",
                             _receipt(cells, ["stock", "temurin-jar"]))
            # Re-stamp the fabricated claim after honest annotation.
            doc = json.loads(receipt.read_text(encoding="utf-8"))
            doc["cells"]["bytestring\0stock"]["status"] = "FAIL"
            doc["cells"]["bytestring\0stock"]["diff_vs_stock"] = "MATCH"
            receipt.write_text(json.dumps(doc, indent=2, sort_keys=True) + "\n",
                               encoding="utf-8")
            out = Path(tmp) / "summary.json"
            proc = _run_cli("--receipt", str(receipt), "--out", str(out))
            self.assertEqual(proc.returncode, 2)
            self.assertIn("unverified differential claim", proc.stderr)
            self.assertFalse(out.exists())


class PositiveIngest(unittest.TestCase):
    """Valid receipts merge cleanly and deterministically."""

    def test_valid_l0_receipt_ingests_with_correct_counts(self):
        cells = _valid_pair_cells()
        with tempfile.TemporaryDirectory() as tmp:
            receipt = _write(Path(tmp) / "shard.json",
                             _receipt(cells, ["stock", "temurin-jar"]))
            out = Path(tmp) / "summary.json"
            proc = _run_cli("--receipt", str(receipt), "--out", str(out))
            self.assertEqual(proc.returncode, 0, proc.stderr)
            doc = json.loads(out.read_text(encoding="utf-8"))
            self.assertEqual(doc["summary"]["cells_total"], 3)
            self.assertEqual(doc["summary"]["status_counts"]["PASS"], 2)
            self.assertEqual(doc["summary"]["status_counts"]["PENDING"], 1)
            self.assertEqual(
                doc["cells"]["text\0temurin-jar"]["diff_vs_stock"], "MATCH"
            )
            self.assertEqual(doc["ingest_provenance"]["layer"], "all")

    def test_ingest_is_deterministic_across_runs(self):
        cells = _valid_pair_cells()
        with tempfile.TemporaryDirectory() as tmp:
            receipt = _write(Path(tmp) / "shard.json",
                             _receipt(cells, ["stock", "temurin-jar"]))
            first = Path(tmp) / "first.json"
            second = Path(tmp) / "second.json"
            self.assertEqual(
                _run_cli("--receipt", str(receipt),
                         "--out", str(first)).returncode, 0)
            self.assertEqual(
                _run_cli("--receipt", str(receipt),
                         "--out", str(second)).returncode, 0)
            self.assertEqual(first.read_bytes(), second.read_bytes())

    def test_all_pending_receipt_ingests_honestly(self):
        cells = {"text\0stock": _pending_cell("text", "2.1", "stock")}
        with tempfile.TemporaryDirectory() as tmp:
            receipt = _write(Path(tmp) / "shard.json",
                             _receipt(cells, ["stock"]))
            out = Path(tmp) / "summary.json"
            proc = _run_cli("--receipt", str(receipt), "--out", str(out))
            self.assertEqual(proc.returncode, 0, proc.stderr)
            doc = json.loads(out.read_text(encoding="utf-8"))
            self.assertEqual(doc["summary"]["status_counts"]["PENDING"], 1)

    def test_second_receipt_merges_additively(self):
        first_cells = {
            "text\0stock": _executed_cell("text", "2.1", "stock", "PASS"),
        }
        second_cells = {
            # Same key, but only PENDING: must not clobber the PASS.
            "text\0stock": _pending_cell("text", "2.1", "stock"),
            "bytestring\0stock": _executed_cell(
                "bytestring", "0.12", "stock", "PASS"
            ),
        }
        with tempfile.TemporaryDirectory() as tmp:
            first = _write(Path(tmp) / "first.json",
                           _receipt(first_cells, ["stock"]))
            second = _write(Path(tmp) / "second.json",
                            _receipt(second_cells, ["stock"]))
            out = Path(tmp) / "summary.json"
            self.assertEqual(
                _run_cli("--receipt", str(first),
                         "--out", str(out)).returncode, 0)
            before = json.loads(out.read_text(encoding="utf-8"))
            self.assertEqual(before["cells"]["text\0stock"]["status"], "PASS")
            self.assertEqual(
                _run_cli("--receipt", str(second),
                         "--out", str(out)).returncode, 0)
            after = json.loads(out.read_text(encoding="utf-8"))
            # Executed PASS survives the PENDING re-ingest (executed-rank).
            self.assertEqual(after["cells"]["text\0stock"]["status"], "PASS")
            self.assertIn("bytestring\0stock", after["cells"])

    def test_dry_run_verifies_without_writing(self):
        cells = _valid_pair_cells()
        with tempfile.TemporaryDirectory() as tmp:
            receipt = _write(Path(tmp) / "shard.json",
                             _receipt(cells, ["stock", "temurin-jar"]))
            out = Path(tmp) / "summary.json"
            proc = _run_cli("--receipt", str(receipt), "--out", str(out),
                            "--dry-run")
            self.assertEqual(proc.returncode, 0, proc.stderr)
            self.assertIn("dry-run", proc.stdout)
            self.assertFalse(out.exists())


class NegativeIngest(unittest.TestCase):
    """Malformed, foreign, synthetic, and unverified inputs refuse."""

    def _refuses(self, doc: dict, *extra: str) -> subprocess.CompletedProcess:
        with tempfile.TemporaryDirectory() as tmp:
            receipt = _write(Path(tmp) / "shard.json", doc)
            out = Path(tmp) / "summary.json"
            proc = _run_cli("--receipt", str(receipt), "--out", str(out),
                            *extra)
            self.assertEqual(proc.returncode, 2)
            self.assertFalse(out.exists())
            return proc

    def test_stale_tool_version_refuses(self):
        doc = _receipt(_valid_pair_cells(), ["stock", "temurin-jar"])
        doc["tool_version"] = "0.0"
        self._refuses(doc)

    def test_unknown_variant_refuses(self):
        cells = _valid_pair_cells()
        cells["text\0bogus"] = _executed_cell("text", "2.1", "bogus")
        doc = _receipt(cells, ["stock", "temurin-jar", "bogus"])
        self._refuses(doc)

    def test_non_canonical_layer_refuses(self):
        cells = _valid_pair_cells()
        cells["text\0stock"]["layer"] = "L9"
        doc = _receipt(cells, ["stock", "temurin-jar"])
        proc = self._refuses(doc)
        self.assertIn("non-canonical cell layer", proc.stderr)

    def test_layer_filter_mismatch_refuses(self):
        doc = _receipt(_valid_pair_cells(), ["stock", "temurin-jar"])
        proc = self._refuses(doc, "--layer", "L1")
        self.assertIn("foreign cell layer", proc.stderr)

    def test_expected_host_mismatch_refuses(self):
        doc = _receipt(_valid_pair_cells(), ["stock", "temurin-jar"])
        proc = self._refuses(doc, "--expected-host", "x86_64-linux-9")
        self.assertIn("foreign receipt host", proc.stderr)

    def test_expected_host_match_accepts(self):
        cells = {
            "text\0stock": _executed_cell("text", "2.1", "stock", "PASS"),
            "text\0temurin-jar": _executed_cell(
                "text", "2.1", "temurin-jar", "PASS"
            ),
        }
        doc = _receipt(cells, ["stock", "temurin-jar"],
                       remote_host="x86_64-linux-9")
        with tempfile.TemporaryDirectory() as tmp:
            receipt = _write(Path(tmp) / "shard.json", doc)
            out = Path(tmp) / "summary.json"
            proc = _run_cli("--receipt", str(receipt), "--out", str(out),
                            "--expected-host", "x86_64-linux-9")
            self.assertEqual(proc.returncode, 0, proc.stderr)
            written = json.loads(out.read_text(encoding="utf-8"))
            self.assertEqual(written["remote_host"], "x86_64-linux-9")
            self.assertEqual(written["remote_arch"], "x86_64-linux")
            self.assertEqual(written["summary"]["cells_total"], 2)

    def test_synthetic_fingerprint_refuses(self):
        cells = _valid_pair_cells()
        cells["text\0stock"]["note"] = "emitted by WasmGcLiveWasiEmitter"
        doc = _receipt(cells, ["stock", "temurin-jar"])
        proc = self._refuses(doc)
        self.assertIn("synthetic-corpus fingerprints", proc.stderr)

    def test_zero_cells_refuses(self):
        doc = _receipt(_valid_pair_cells(), ["stock", "temurin-jar"])
        doc["cells"] = {}
        self._refuses(doc)

    def test_pass_missing_probe_bytes_refuses(self):
        cells = _valid_pair_cells()
        blob = "probe: BogusConstant\n"
        cells["text\0temurin-jar"]["suites"] = [_fresh_suite(blob)]
        cells["text\0temurin-jar"]["test_suite_stdout_sha256"] = (
            hashlib.sha256(blob.encode()).hexdigest()
        )
        # Hand-assemble (no honest annotator pre-pass) so the PASS cell
        # keeps self-consistent digests but non-oracle stdout.
        raw = {
            "schema": matrix.SCHEMA,
            "tool": matrix.TOOL,
            "tool_version": matrix.TOOL_VERSION,
            "shard": "shard 1/1",
            "packages": ["text"],
            "variants": ["stock", "temurin-jar"],
            "cells": cells,
            "summary": {"cells_total": len(cells)},
            "remote_host": None,
            "remote_arch": LOCAL_ARCH,
        }
        matrix.annotate_diff_vs_stock(raw["cells"])
        proc = self._refuses(raw)
        self.assertIn("seeded probe bytes absent", proc.stderr)

    def test_missing_digest_on_executed_cell_refuses(self):
        cells = _valid_pair_cells()
        cells["text\0temurin-jar"]["test_suite_stdout_sha256"] = None
        with tempfile.TemporaryDirectory() as tmp:
            receipt = _write(Path(tmp) / "shard.json", {
                "schema": matrix.SCHEMA,
                "tool": matrix.TOOL,
                "tool_version": matrix.TOOL_VERSION,
                "shard": "shard 1/1",
                "packages": ["bytestring", "text"],
                "variants": ["stock", "temurin-jar"],
                "cells": cells,
                "summary": {"cells_total": len(cells)},
                "remote_host": None,
                "remote_arch": LOCAL_ARCH,
            })
            out = Path(tmp) / "summary.json"
            proc = _run_cli("--receipt", str(receipt), "--out", str(out))
            self.assertEqual(proc.returncode, 2)
            self.assertIn("digest mismatch", proc.stderr)
            self.assertFalse(out.exists())

    def test_non_matrix_existing_out_refuses_and_survives(self):
        cells = _valid_pair_cells()
        with tempfile.TemporaryDirectory() as tmp:
            receipt = _write(Path(tmp) / "shard.json",
                             _receipt(cells, ["stock", "temurin-jar"]))
            out = Path(tmp) / "summary.json"
            out.write_text('{"legacy": true}\n', encoding="utf-8")
            proc = _run_cli("--receipt", str(receipt), "--out", str(out))
            self.assertEqual(proc.returncode, 2)
            self.assertIn("no cells mapping", proc.stderr)
            self.assertEqual(out.read_text(encoding="utf-8"),
                             '{"legacy": true}\n')

    def test_bad_expected_host_refuses(self):
        cells = _valid_pair_cells()
        with tempfile.TemporaryDirectory() as tmp:
            receipt = _write(Path(tmp) / "shard.json",
                             _receipt(cells, ["stock", "temurin-jar"]))
            out = Path(tmp) / "summary.json"
            proc = _run_cli("--receipt", str(receipt), "--out", str(out),
                            "--expected-host", "not-a-host")
            self.assertEqual(proc.returncode, 2)
            self.assertFalse(out.exists())


if __name__ == "__main__":
    unittest.main()
