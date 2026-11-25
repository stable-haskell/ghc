# SPDX-License-Identifier: Apache-2.0
"""Tests for scripts/audit_perf_dashboard.py.

Positive (+): 100-commit cadence gate (FRESH/DUE), all six anomaly
detectors on synthetic ledgers, deterministic receipts, advisory
--check exit codes.
Negative (-): corrupt/missing ledgers, unreachable SHAs, never-run
slots, empty histories, threshold boundaries (no off-by-one flags).
"""
from __future__ import annotations

import io
import json
import sys
import tempfile
import unittest
from contextlib import redirect_stdout
from pathlib import Path
from unittest import mock

ROOT = Path(__file__).resolve().parents[2]
SCRIPTS = ROOT / "scripts"
if str(SCRIPTS) not in sys.path:
    sys.path.insert(0, str(SCRIPTS))

import audit_perf_dashboard as audit


def _cell(**overrides: object) -> dict:
    entry: dict = {
        "native_warm_ms": 10.0,
        "jvm_warm_ms": 20.0,
        "warm_ratio": 2.0,
        "native_cold_ms": 100.0,
        "jvm_cold_ms": 200.0,
        "cold_ratio": 2.0,
    }
    entry.update(overrides)
    return entry


def _snap(snap_id: str, commit: str, cells: dict) -> dict:
    return {
        "id": snap_id,
        "timestamp": "2026-11-24T00:00:00Z",
        "commit": commit,
        "label": snap_id,
        "suite_summary": {},
        "cells": cells,
    }


def _two_snap_history() -> dict:
    old_cells = {
        "fib:default": _cell(),
        "tak:default": _cell(warm_ratio=3.0, jvm_warm_ms=30.0),
    }
    new_cells = {
        "fib:default": _cell(),
        "tak:default": _cell(warm_ratio=3.0, jvm_warm_ms=30.0),
    }
    return {
        "schema_version": 1,
        "scale": "log10",
        "snapshots": [
            _snap("2026-11-23-post-wave36", "aaa111", old_cells),
            _snap("2026-11-24-post-wave37", "bbb222", new_cells),
        ],
    }


class LoadHistoryTests(unittest.TestCase):
    def _write(self, tmp: Path, payload: object) -> Path:
        path = tmp / "perf-history.json"
        path.write_text(json.dumps(payload), encoding="utf-8")
        return path

    def test_valid_history_loads_without_errors(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            path = self._write(Path(tmp), _two_snap_history())
            history, errors = audit.load_history(path)
            self.assertEqual(errors, [])
            self.assertEqual(len(history["snapshots"]), 2)

    def test_missing_file_reports_error(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            history, errors = audit.load_history(
                Path(tmp) / "nope.json")
            self.assertEqual(history, {})
            self.assertEqual(len(errors), 1)

    def test_corrupt_json_reports_error(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            path = Path(tmp) / "perf-history.json"
            path.write_text("{not json", encoding="utf-8")
            _, errors = audit.load_history(path)
            self.assertEqual(len(errors), 1)

    def test_missing_snapshot_keys_reported(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            path = self._write(Path(tmp), {"snapshots": [{"id": "x"}]})
            _, errors = audit.load_history(path)
            self.assertTrue(any("commit" in e for e in errors))
            self.assertTrue(any("cells" in e for e in errors))

    def test_non_list_snapshots_reported(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            path = self._write(Path(tmp), {"snapshots": {}})
            _, errors = audit.load_history(path)
            self.assertTrue(errors)


class CadenceTests(unittest.TestCase):
    def test_status_boundaries(self) -> None:
        self.assertEqual(audit.cadence_status(0, 100), "FRESH")
        self.assertEqual(audit.cadence_status(99, 100), "FRESH")
        self.assertEqual(audit.cadence_status(100, 100), "DUE")
        self.assertEqual(audit.cadence_status(250, 100), "DUE")
        self.assertEqual(audit.cadence_status(None, 100), "UNKNOWN")

    def test_same_commit_is_zero(self) -> None:
        history = _two_snap_history()
        with mock.patch.object(
                audit, "_git_rev_list_count") as rev_list:
            cadence = audit.compute_cadence(
                history, {"audited_head_commit": "bbb222"},
                "bbb222", cadence=100)
            rev_list.assert_not_called()
            self.assertEqual(cadence["commits_since_snapshot"], 0)
            self.assertEqual(cadence["commits_since_audit"], 0)
            self.assertEqual(cadence["snapshot_status"], "FRESH")
            self.assertEqual(cadence["audit_status"], "FRESH")

    def test_due_when_counts_exceed_cadence(self) -> None:
        history = _two_snap_history()
        with mock.patch.object(
                audit, "_git_rev_list_count", return_value=142):
            cadence = audit.compute_cadence(
                history, {"audited_head_commit": "old000"},
                "ccc333", cadence=100)
            self.assertEqual(cadence["commits_since_snapshot"], 142)
            self.assertEqual(cadence["commits_since_audit"], 142)
            self.assertEqual(cadence["snapshot_status"], "DUE")
            self.assertEqual(cadence["audit_status"], "DUE")

    def test_unreachable_sha_is_unknown_snapshot_but_due_audit(self) -> None:
        history = _two_snap_history()
        with mock.patch.object(
                audit, "_git_rev_list_count", return_value=None):
            cadence = audit.compute_cadence(
                history, {"audited_head_commit": "deadbeef"},
                "ccc333", cadence=100)
            self.assertIsNone(cadence["commits_since_snapshot"])
            self.assertEqual(cadence["snapshot_status"], "UNKNOWN")
            # Unknown audit history must not read FRESH: force a re-audit.
            self.assertEqual(cadence["audit_status"], "DUE")

    def test_missing_receipt_is_due(self) -> None:
        history = _two_snap_history()
        cadence = audit.compute_cadence(history, None, "bbb222")
        self.assertEqual(cadence["audit_status"], "DUE")


class A1TinyRatioTests(unittest.TestCase):
    def test_flags_sub_threshold_ratios(self) -> None:
        snap = _snap("s", "c", {
            "bytestring-builder-binary:default": _cell(
                wasmgc_wasmtime47_warm_ratio=0.000074,
                wasmgc_wasmtime47_warm_native_ms=1032.0,
                native_warm_ms=7.7),
        })
        findings = audit.detect_a1_tiny_ratios(snap)
        self.assertEqual(len(findings), 1)
        finding = findings[0]
        self.assertEqual(finding["detector"], "A1")
        self.assertEqual(finding["severity"], "CRITICAL")
        self.assertIn("0.000074", finding["message"])

    def test_boundary_is_exclusive(self) -> None:
        snap = _snap("s", "c", {"fib:default": _cell(warm_ratio=0.05)})
        self.assertEqual(audit.detect_a1_tiny_ratios(snap), [])

    def test_cold_mode_flagged(self) -> None:
        snap = _snap("s", "c", {"fib:default": _cell(cold_ratio=0.01)})
        findings = audit.detect_a1_tiny_ratios(snap)
        self.assertEqual(len(findings), 1)
        self.assertEqual(findings[0]["mode"], "cold")


class A2NativeDriftTests(unittest.TestCase):
    def test_flags_large_drift(self) -> None:
        snap = _snap("s", "c", {
            "cell:default": _cell(
                native_warm_ms=7.7,
                wasmgc_wasmtime47_warm_native_ms=1032.66,
                wasmgc_wasmtime47_warm_ratio=1.0,
                graalvm_warm_native_ms=7.7,
                graalvm_warm_ratio=2.0),
        })
        findings = audit.detect_a2_native_drift(snap)
        wasmgc = [f for f in findings
                  if f["backend"] == "wasmgc_wasmtime47"]
        self.assertEqual(len(wasmgc), 1)
        self.assertEqual(wasmgc[0]["severity"], "CRITICAL")
        self.assertAlmostEqual(wasmgc[0]["drift"], 1032.66 / 7.7, places=2)
        # Graal paired native matches canon: no finding.
        self.assertFalse(
            [f for f in findings if f["backend"] == "graalvm"])

    def test_flags_constant_folded_native(self) -> None:
        snap = _snap("s", "c", {
            "cell:default": _cell(
                native_warm_ms=5.64,
                llvm_phaseb_warm_native_ms=0.001,
                llvm_phaseb_warm_ratio=1.0),
        })
        findings = audit.detect_a2_native_drift(snap)
        self.assertEqual(len(findings), 1)
        self.assertEqual(findings[0]["severity"], "CRITICAL")

    def test_boundary_is_exclusive(self) -> None:
        snap = _snap("s", "c", {
            "cell:default": _cell(
                native_warm_ms=10.0,
                graalvm_warm_native_ms=40.0,
                graalvm_warm_ratio=1.0),
        })
        self.assertEqual(audit.detect_a2_native_drift(snap), [])

    def test_moderate_drift_is_warning(self) -> None:
        snap = _snap("s", "c", {
            "cell:default": _cell(
                native_warm_ms=10.0,
                clr_net10_warm_native_ms=50.0,
                clr_net10_warm_ratio=1.0),
        })
        findings = audit.detect_a2_native_drift(snap)
        self.assertEqual(len(findings), 1)
        self.assertEqual(findings[0]["severity"], "WARNING")


class A3LaggardTests(unittest.TestCase):
    def test_flags_warm_laggard_with_leverage(self) -> None:
        cells = {
            f"cell-{i}:default": _cell(
                graalvm_warm_ratio=2.0, graalvm_warm_native_ms=10.0)
            for i in range(4)
        }
        cells["bignum-arith-show:show"] = _cell(
            graalvm_warm_ratio=19.36, graalvm_warm_native_ms=0.01)
        snap = _snap("s", "c", cells)
        findings = [f for f in audit.detect_a3_laggards(snap)
                    if f["cell"] == "bignum-arith-show:show"
                    and f["backend"] == "graalvm"]
        self.assertEqual(len(findings), 1)
        finding = findings[0]
        self.assertEqual(finding["severity"], "WARNING")
        self.assertEqual(finding["mode"], "warm")
        geos = [2.0] * 4 + [19.36]
        import math
        geo = math.exp(sum(math.log(v) for v in geos) / len(geos))
        self.assertAlmostEqual(
            finding["backend_warm_geomean"], geo, places=9)
        self.assertAlmostEqual(
            finding["leverage"]["geomean_at_2.0x"],
            geo * (2.0 / 19.36) ** (1.0 / 5), places=9)
        self.assertAlmostEqual(
            finding["leverage"]["geomean_at_1.0x"],
            geo * (1.0 / 19.36) ** (1.0 / 5), places=9)

    def test_boundary_is_exclusive(self) -> None:
        snap = _snap("s", "c", {"fib:default": _cell(
            warm_ratio=10.0, cold_ratio=25.0)})
        self.assertEqual(audit.detect_a3_laggards(snap), [])

    def test_cold_laggard_has_no_leverage(self) -> None:
        snap = _snap("s", "c", {"fib:default": _cell(
            warm_ratio=2.0, cold_ratio=30.0)})
        findings = audit.detect_a3_laggards(snap)
        self.assertEqual(len(findings), 1)
        self.assertEqual(findings[0]["mode"], "cold")
        self.assertEqual(findings[0]["leverage"], {})


class A4DivergenceTests(unittest.TestCase):
    def test_flags_sharp_divergence_as_warning(self) -> None:
        snap = _snap("s", "c", {"bignum-arith-show:show": _cell(
            warm_ratio=8.48, graalvm_warm_ratio=19.36,
            graalvm_warm_native_ms=10.0)})
        findings = audit.detect_a4_jvm_divergence(snap)
        self.assertEqual(len(findings), 1)
        self.assertEqual(findings[0]["severity"], "WARNING")
        self.assertAlmostEqual(
            findings[0]["divergence"], 19.36 / 8.48, places=4)

    def test_mild_divergence_is_info(self) -> None:
        snap = _snap("s", "c", {"fib:default": _cell(
            warm_ratio=2.0, graalvm_warm_ratio=3.6,
            graalvm_warm_native_ms=10.0)})
        findings = audit.detect_a4_jvm_divergence(snap)
        self.assertEqual(len(findings), 1)
        self.assertEqual(findings[0]["severity"], "INFO")

    def test_boundary_is_exclusive(self) -> None:
        snap = _snap("s", "c", {"fib:default": _cell(
            warm_ratio=2.0, graalvm_warm_ratio=3.5,
            graalvm_warm_native_ms=10.0)})
        self.assertEqual(audit.detect_a4_jvm_divergence(snap), [])


class A5WaveJumpTests(unittest.TestCase):
    def test_flags_regression(self) -> None:
        old = _snap("old", "a", {"fib:default": _cell(warm_ratio=4.0)})
        new = _snap("new", "b", {"fib:default": _cell(warm_ratio=5.2)})
        findings = audit.detect_a5_wave_jumps(new, old)
        self.assertEqual(len(findings), 1)
        self.assertEqual(findings[0]["severity"], "WARNING")
        self.assertAlmostEqual(findings[0]["pct_change"], 30.0)

    def test_boundary_regression_is_exclusive(self) -> None:
        old = _snap("old", "a", {"fib:default": _cell(warm_ratio=4.0)})
        new = _snap("new", "b", {"fib:default": _cell(warm_ratio=4.99)})
        self.assertEqual(audit.detect_a5_wave_jumps(new, old), [])

    def test_flags_accidental_drop_as_info(self) -> None:
        old = _snap("old", "a", {"fib:default": _cell(warm_ratio=8.0)})
        new = _snap("new", "b", {"fib:default": _cell(warm_ratio=3.0)})
        findings = audit.detect_a5_wave_jumps(new, old)
        self.assertEqual(len(findings), 1)
        self.assertEqual(findings[0]["severity"], "INFO")
        self.assertIn("simplification", findings[0]["message"])

    def test_no_previous_snapshot_is_clean(self) -> None:
        new = _snap("new", "b", {"fib:default": _cell()})
        self.assertEqual(audit.detect_a5_wave_jumps(new, None), [])


class A6CoverageTests(unittest.TestCase):
    def test_reports_last_seen_slow_slot(self) -> None:
        old = _snap("2026-11-23-post-wave36", "a", {"fib:default": _cell()})
        old["nofib_summary"] = {"geomean_ratio": 5.86}
        old["nofib_slow_summary"] = {"geomean_ratio": 7.204}
        new = _snap("2026-11-24-post-wave37", "b", {"fib:default": _cell()})
        new["nofib_summary"] = {"geomean_ratio": 5.47}
        new["nofib_slow_summary"] = None
        findings = audit.detect_a6_coverage([old, new])
        slow = [f for f in findings
                if f.get("slot") == "nofib_slow_summary"]
        self.assertEqual(len(slow), 1)
        self.assertEqual(slow[0]["severity"], "WARNING")
        self.assertEqual(
            slow[0]["last_snapshot_id"], "2026-11-23-post-wave36")
        self.assertAlmostEqual(slow[0]["last_geomean_ratio"], 7.204)
        self.assertIn("7.204x", slow[0]["message"])

    def test_never_run_slot_is_info(self) -> None:
        history = _two_snap_history()
        findings = audit.detect_a6_coverage(history["snapshots"])
        graal_slow = [f for f in findings
                      if f.get("slot") == "graal_nofib_slow_summary"]
        self.assertEqual(len(graal_slow), 1)
        self.assertEqual(graal_slow[0]["severity"], "INFO")
        self.assertIn("was never populated", graal_slow[0]["message"])

    def test_missing_backend_cell_is_warning(self) -> None:
        old = _snap("old", "a", {
            "fib:default": _cell(graalvm_warm_ratio=2.0,
                                 graalvm_warm_native_ms=10.0),
        })
        new = _snap("new", "b", {"fib:default": _cell()})
        findings = audit.detect_a6_coverage([old, new])
        missing = [f for f in findings
                   if f.get("cell") == "fib:default"
                   and f.get("backend") == "graalvm"]
        self.assertEqual(len(missing), 1)
        self.assertEqual(missing[0]["severity"], "WARNING")


class RunAuditTests(unittest.TestCase):
    def test_counts_and_sort_order(self) -> None:
        history = _two_snap_history()
        first = audit.run_audit(history, None, "bbb222",
                                now="2026-11-24T00:00:00Z")
        second = audit.run_audit(history, None, "bbb222",
                                 now="2026-11-24T00:00:00Z")
        self.assertEqual(first, second)
        counts = first["anomaly_counts"]
        self.assertEqual(
            counts["total"],
            sum(counts["by_detector"].values()))
        self.assertEqual(
            counts["total"],
            sum(counts["by_severity"].values()))
        severities = [f["severity"] for f in first["findings"]]
        order = {"CRITICAL": 0, "WARNING": 1, "INFO": 2}
        self.assertEqual(
            severities, sorted(severities, key=order.__getitem__))
        self.assertEqual(first["audited_head_commit"], "bbb222")
        self.assertEqual(first["snapshot_count"], 2)

    def test_report_renders_all_sections(self) -> None:
        history = _two_snap_history()
        receipt = audit.run_audit(history, None, "bbb222",
                                  now="2026-11-24T00:00:00Z")
        md = audit.render_markdown_report(receipt, history)
        for section in ("## Cadence", "## Anomaly counts", "## Findings",
                        "## Method", "`A1`", "`A6`"):
            self.assertIn(section, md)


class CliTests(unittest.TestCase):
    def _history_path(self, tmp: str) -> Path:
        path = Path(tmp) / "perf-history.json"
        path.write_text(json.dumps(_two_snap_history()), encoding="utf-8")
        return path

    def _run(self, argv: list[str]) -> tuple[int, str]:
        buf = io.StringIO()
        with redirect_stdout(buf):
            rc = audit.main(argv)
        return rc, buf.getvalue()

    def _single_critical_history(self) -> dict:
        """One snapshot whose CRITICALs are a WasmGC tiny ratio (A1) plus
        its missing canonical provenance (A7 retroactive quarantine).

        The paired WasmGC native matches canonical Temurin native (no A2),
        the ratio is no laggard (no A3), GraalVM is absent (no A4), a single
        snapshot means no wave jumps (no A5), and every NoFib slot is
        never-run INFO (no cell-coverage WARNINGs).
        """
        return {
            "schema_version": 1,
            "scale": "log10",
            "snapshots": [
                _snap("2026-11-24-post-wave37", "bbb222", {
                    "solo:default": _cell(
                        wasmgc_wasmtime47_warm_ratio=0.001,
                        wasmgc_wasmtime47_warm_native_ms=10.0),
                }),
            ],
        }

    def test_check_is_advisory_despite_criticals(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            history = Path(tmp) / "perf-history.json"
            history.write_text(
                json.dumps(self._single_critical_history()),
                encoding="utf-8")
            rc, out = self._run([
                "--history", str(history),
                "--audit-json", str(Path(tmp) / "receipt.json"),
                "--dashboard-md", str(Path(tmp) / "missing-dash.md"),
                "--check",
            ])
            self.assertEqual(rc, 0)
            # A1 tiny ratio + A7 missing canonical provenance.
            self.assertIn("critical=2", out)

    def test_fail_on_critical_exits_one(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            history = Path(tmp) / "perf-history.json"
            history.write_text(
                json.dumps(self._single_critical_history()),
                encoding="utf-8")
            rc, _ = self._run([
                "--history", str(history),
                "--audit-json", str(Path(tmp) / "receipt.json"),
                "--dashboard-md", str(Path(tmp) / "missing-dash.md"),
                "--check", "--fail-on-critical",
            ])
            self.assertEqual(rc, 1)

    def test_enforce_cadence_exits_two_when_due(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            history = self._history_path(tmp)
            with mock.patch.object(
                    audit, "_git_head", return_value="bbb222"), \
                mock.patch.object(
                    audit, "_git_rev_list_count", return_value=150):
                rc, out = self._run([
                    "--history", str(history),
                    "--audit-json", str(Path(tmp) / "receipt.json"),
                    "--enforce-cadence",
                ])
            self.assertEqual(rc, 2)
            self.assertIn("DUE", out)

    def test_enforce_cadence_passes_when_fresh(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            history = self._history_path(tmp)
            receipt = Path(tmp) / "receipt.json"
            receipt.write_text(
                json.dumps({"audited_head_commit": "bbb222"}),
                encoding="utf-8")
            with mock.patch.object(
                    audit, "_git_head", return_value="bbb222"):
                rc, _ = self._run([
                    "--history", str(history),
                    "--audit-json", str(receipt),
                    "--enforce-cadence",
                ])
            self.assertEqual(rc, 0)

    def test_write_report_creates_receipt_and_markdown(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            history = self._history_path(tmp)
            receipt = Path(tmp) / "receipt.json"
            report = Path(tmp) / "report.md"
            with mock.patch.object(
                    audit, "_git_head", return_value="bbb222"), \
                mock.patch.object(
                    audit, "_git_rev_list_count", return_value=3):
                rc, _ = self._run([
                    "--history", str(history),
                    "--audit-json", str(receipt),
                    "--report-md", str(report),
                    "--write-report",
                ])
            self.assertEqual(rc, 0)
            data = json.loads(receipt.read_text(encoding="utf-8"))
            self.assertEqual(data["audited_head_commit"], "bbb222")
            self.assertEqual(data["snapshot_count"], 2)
            md = report.read_text(encoding="utf-8")
            self.assertIn("## Cadence", md)
            self.assertIn("## Findings", md)

    def test_corrupt_history_exits_one(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            bad = Path(tmp) / "perf-history.json"
            bad.write_text("{oops", encoding="utf-8")
            rc, _ = self._run(["--history", str(bad), "--check"])
            self.assertEqual(rc, 1)


if __name__ == "__main__":
    unittest.main()
