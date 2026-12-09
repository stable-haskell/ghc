# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 triad for the w258-16 perf-pipeline hardening (Goal 0005).

Owned scope (exactly these two files, nothing else):

    scripts/render_perf_dashboard.py
    tests/foundation/test_perf_w258_provenance_and_freshness_triad.py (this file)

Contract: ``render_perf_dashboard.py`` is the second INV-TEST-004
mechanical refusal point after ``ingest_wave_results.py``. Every ledger
snapshot classifies as ``verified`` (canonical ``accept`` provenance:
same-source ``.hs`` SHA-256 + identical argv + byte-identical stdout +
passing 2-seed canary), ``legacy`` (JVM-only historical data, never a
canonical claim), ``quarantined`` (live hand-emitted kernel markers:
excluded from the canonical matrix, never head-to-head), or
``refused`` (missing canonical ``.hs`` SHA-256 / unverified canary
digest / unprovenanced live non-JVM data: fail-closed, exit 2, no
output files). The compiler-variant matrix covers exactly the eight
``COMPILER-VARIANTS.md`` variants in registry order with honest
``gap`` cells, and the ledger-freshness advisory mirrors
``check_all_dashboards.py`` (warning over 24h, fail-closed only under
``--strict-freshness``).

Triad layout (INV-QUAL-007):

* regression: a snapshot carrying live ``ClrLiveKernels`` markers
  (hand-coded kernel) classifies ``quarantined`` and contributes no
  measured matrix cells; a snapshot with live non-JVM ratios but no
  canonical ``accept`` provenance classifies ``refused`` and makes
  ``main`` fail closed (exit 2, no output files written). Before the
  fix the renderer had no provenance signal at all: both fixtures
  rendered as ordinary head-to-head data.
* positive (+): verified / legacy snapshots classify correctly; the
  matrix renders all eight canonical variants in registry order with
  honest gaps; fresh ledgers are not stale; the real
  ``perf-history.json`` ledger audits to zero refused/quarantined and
  the full section renders (Markdown, HTML, payload) within the
  cross-dashboard hygiene gate.
* negative (-): a provenance claim missing its canonical ``.hs``
  SHA-256, a one-sided or mismatched stdout digest, and an explicit
  ``seeded_canary_passed is False`` each classify ``refused``; a stale
  ledger warns by default and fails closed under
  ``--strict-freshness``.
"""

from __future__ import annotations

import json
import os
import sys
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
SCRIPTS = ROOT / "scripts"
if str(SCRIPTS) not in sys.path:
    sys.path.insert(0, str(SCRIPTS))

import render_perf_dashboard as render  # noqa: E402

RENDER = SCRIPTS / "render_perf_dashboard.py"
HISTORY = ROOT / "docs" / "reports" / "perf-history.json"

_CANON_SHA = "a" * 64
_OTHER_SHA = "b" * 64


def _legacy_snap(snap_id: str, host: str = "aarch64-darwin-3",
                 geo: float = 1.42) -> dict:
    """JVM-only historical snapshot: no claim, no markers (legacy)."""
    return {
        "id": snap_id,
        "timestamp": "2026-12-01T00:00:00Z",
        "commit": "abc123",
        "label": snap_id,
        "host": host,
        "suite_summary": {"geomean_warm_ratio": geo, "paired_cells": 36},
        "cells": {
            "tiny:default": {"native_warm_ms": 14.8, "jvm_warm_ms": 4.1,
                             "warm_ratio": 0.28},
        },
    }


def _accepted_snap(snap_id: str) -> dict:
    """Snapshot with live non-JVM data covered by accept provenance."""
    snap = _legacy_snap(snap_id)
    snap["cells"]["tiny:default"]["clr_net10_warm_ratio"] = 1.7
    snap["clr_net10_warm"] = {"geomean_ratio": 1.7,
                              "benchmarks": {"tiny:default": 1.7}}
    snap["backend_provenance"] = {
        "clr_net10": [{"source": "receipt.json", "verdict": "accept",
                       "reason": "INV-TEST-004: canonical-hs-pipeline "
                                 "provenance verified for 1 cell(s)"}],
    }
    return snap


def _write_history(snaps: list[dict], tmp: Path) -> Path:
    path = tmp / "perf-history.json"
    path.write_text(json.dumps({"schema_version": 1, "scale": "log10",
                                "snapshots": snaps}), encoding="utf-8")
    return path


class RegressionRefusalTests(unittest.TestCase):
    """regression leg: hand-coded kernels + missing provenance refused."""

    def test_hand_emitted_kernel_snapshot_is_quarantined(self) -> None:
        snap = _legacy_snap("2026-12-09-handkernel")
        snap["cells"]["tiny:default"]["note"] = (
            "emitted by ClrLiveKernelsTier2 for staging")
        verdict = render.snapshot_provenance_verdict(snap)
        self.assertEqual(verdict["verdict"], "quarantined")
        self.assertIn("ClrLiveKernels", verdict["reason"])
        # Quarantined snapshots contribute no measured matrix cells.
        matrix = render.variant_matrix({"snapshots": [snap]})
        plat = render.snapshot_platform(snap)
        for variant, cell in matrix[plat].items():
            self.assertEqual(cell["status"], "gap", variant)

    def test_unprovenanced_nonjvm_snapshot_is_refused(self) -> None:
        snap = _legacy_snap("2026-12-09-noprovenance")
        snap["cells"]["tiny:default"]["llvm_phaseb_warm_ratio"] = 0.79
        snap["llvm_phaseb_warm"] = {"geomean_ratio": 0.79,
                                    "benchmarks": {"tiny:default": 0.79}}
        verdict = render.snapshot_provenance_verdict(snap)
        self.assertEqual(verdict["verdict"], "refused")
        self.assertIn("llvm_phaseb", verdict["reason"])
        audit = render.audit_history_provenance({"snapshots": [snap]})
        self.assertEqual(audit["counts"]["refused"], 1)
        self.assertIn("2026-12-09-noprovenance", audit["refused_ids"])

    def test_refused_history_fails_closed_with_no_outputs(self) -> None:
        snap = _legacy_snap("2026-12-09-noprovenance")
        snap["cells"]["tiny:default"]["llvm_phaseb_warm_ratio"] = 0.79
        snap["llvm_phaseb_warm"] = {"geomean_ratio": 0.79,
                                    "benchmarks": {"tiny:default": 0.79}}
        with tempfile.TemporaryDirectory(
                prefix="perf-w258-neg-") as tmpdir:
            tmp = Path(tmpdir)
            history = _write_history([snap], tmp)
            md_out = tmp / "PERF-DASHBOARD.md"
            html_out = tmp / "perf-dashboard.html"
            json_out = tmp / "perf-dashboard.json"
            rc = render.main(["--history", str(history),
                              "--md-out", str(md_out),
                              "--html-out", str(html_out),
                              "--json-out", str(json_out),
                              "--render"])
            self.assertEqual(rc, 2)
            self.assertFalse(md_out.exists())
            self.assertFalse(html_out.exists())
            self.assertFalse(json_out.exists())


class PositiveProvenanceTests(unittest.TestCase):
    """positive (+) leg: verified/legacy, matrix, freshness, real ledger."""

    def test_verified_and_legacy_verdicts(self) -> None:
        verified = render.snapshot_provenance_verdict(
            _accepted_snap("2026-12-09-ok"))
        self.assertEqual(verified["verdict"], "verified")
        legacy = render.snapshot_provenance_verdict(
            _legacy_snap("2026-12-09-legacy"))
        self.assertEqual(legacy["verdict"], "legacy")

    def test_matrix_covers_eight_variants_in_registry_order(self) -> None:
        try:
            from compiler_variants import VARIANT_ORDER
            expected = tuple(k for k in VARIANT_ORDER
                             if k in render.CANONICAL_MATRIX_VARIANTS)
        except ImportError:
            expected = render.CANONICAL_MATRIX_VARIANTS
        self.assertEqual(tuple(render.CANONICAL_MATRIX_VARIANTS), expected)
        self.assertEqual(len(render.CANONICAL_MATRIX_VARIANTS), 8)
        snap = _accepted_snap("2026-12-09-ok")
        snap["graalvm_warm"] = {"geomean_ratio": 0.39,
                                "benchmarks": {"tiny:default": 0.39}}
        matrix = render.variant_matrix({"snapshots": [snap]})
        plat = render.snapshot_platform(snap)
        row = matrix[plat]
        self.assertEqual(list(row), list(
            render.CANONICAL_MATRIX_VARIANTS))
        self.assertEqual(row["temurin-jar"]["status"], "measured")
        self.assertEqual(row["graal-jar"]["status"], "measured")
        self.assertEqual(row["stock"]["status"], "baseline")
        for variant in ("stock-stable-ghc", "ghc-ng-ncg", "ghc-ng-llvm",
                        "temurin-ncg", "temurin-llvm"):
            with self.subTest(variant=variant):
                self.assertEqual(row[variant]["status"], "gap")
                self.assertIn("never fabricated", row[variant]["detail"])
        md = render.render_variant_matrix_markdown({"snapshots": [snap]})
        for variant in render.CANONICAL_MATRIX_VARIANTS:
            self.assertIn(f"`{variant}`", md)

    def test_fresh_ledger_is_not_stale(self) -> None:
        with tempfile.TemporaryDirectory(
                prefix="perf-w258-fresh-") as tmpdir:
            probe = Path(tmpdir) / "perf-history.json"
            probe.write_text("{}", encoding="utf-8")
            fresh = render.history_freshness(probe)
            self.assertTrue(fresh["exists"])
            self.assertFalse(fresh["stale"])
            self.assertLess(fresh["age_hours"], 1.0)

    def test_real_ledger_audits_clean_and_renders(self) -> None:
        history = json.loads(HISTORY.read_text(encoding="utf-8"))
        audit = render.audit_history_provenance(history)
        self.assertEqual(audit["refused_ids"], [])
        self.assertEqual(audit["quarantined_ids"], [])
        md = render.render_stratification_markdown(history)
        self.assertIn("## Platform Stratification", md)
        self.assertIn("### Provenance (INV-TEST-004)", md)
        self.assertIn("### Compiler-Variant Matrix", md)
        self.assertIn("### Ledger Freshness", md)
        html = render.render_stratification_html(history)
        self.assertIn('id="platform-stratification"', html)
        self.assertIn("Provenance (INV-TEST-004)", html)
        self.assertIn("Compiler-Variant Matrix", html)
        payload = render.platform_payload(history, HISTORY)
        self.assertIn("platforms", payload)
        self.assertIn("provenance", payload)
        self.assertIn("variant_matrix", payload)
        self.assertIn("freshness", payload)
        # Cross-dashboard hygiene gate stays green on the new section.
        sys.path.insert(0, str(SCRIPTS))
        import check_all_dashboards as gate  # noqa: E402
        problems = gate.check_html_hygiene("perf-dashboard.html",
                                           f"<html><body>{html}</body></html>")
        self.assertEqual(problems, [])

    def test_render_mode_writes_sections_on_clean_history(self) -> None:
        with tempfile.TemporaryDirectory(
                prefix="perf-w258-render-") as tmpdir:
            tmp = Path(tmpdir)
            history = _write_history([_accepted_snap("2026-12-09-ok"),
                                      _legacy_snap("2026-12-09-legacy")],
                                     tmp)
            md_out = tmp / "PERF-DASHBOARD.md"
            html_out = tmp / "perf-dashboard.html"
            json_out = tmp / "perf-dashboard.json"
            rc = render.main(["--history", str(history),
                              "--md-out", str(md_out),
                              "--html-out", str(html_out),
                              "--json-out", str(json_out),
                              "--render"])
            self.assertEqual(rc, 0)
            md_text = md_out.read_text(encoding="utf-8")
            self.assertIn("### Provenance (INV-TEST-004)", md_text)
            self.assertIn("### Compiler-Variant Matrix", md_text)
            payload = json.loads(json_out.read_text(encoding="utf-8"))
            self.assertEqual(payload["provenance"]["counts"]["verified"], 1)
            self.assertEqual(payload["provenance"]["counts"]["legacy"], 1)


class NegativeProvenanceTests(unittest.TestCase):
    """negative (-) leg: malformed claims + stale ledger fail closed."""

    def test_claim_missing_sha256_is_refused(self) -> None:
        snap = _legacy_snap("2026-12-09-nosha")
        snap["provenance"] = {
            "provenance_mode": "canonical-hs-pipeline",
            "same_argv": True,
            "stdout_byte_identical": True,
            "seeded_canary_passed": True,
            "seeded_canary_seeds": [7, 19],
        }
        verdict = render.snapshot_provenance_verdict(snap)
        self.assertEqual(verdict["verdict"], "refused")
        self.assertIn("canonical_source_sha256", verdict["reason"])

    def test_claim_with_nonhex_sha256_is_refused(self) -> None:
        snap = _legacy_snap("2026-12-09-badsha")
        snap["provenance"] = {
            "provenance_mode": "canonical-hs-pipeline",
            "same_argv": True,
            "stdout_byte_identical": True,
            "seeded_canary_passed": True,
            "seeded_canary_seeds": [7, 19],
            "canonical_source_sha256": "not-a-digest",
        }
        verdict = render.snapshot_provenance_verdict(snap)
        self.assertEqual(verdict["verdict"], "refused")

    def test_complete_claim_with_digests_is_verified(self) -> None:
        snap = _legacy_snap("2026-12-09-claim")
        snap["provenance"] = {
            "provenance_mode": "canonical-hs-pipeline",
            "same_argv": True,
            "stdout_byte_identical": True,
            "seeded_canary_passed": True,
            "seeded_canary_seeds": [7, 19],
            "canonical_source_sha256": {"tiny": _CANON_SHA},
            "native_stdout_sha256": _OTHER_SHA,
            "target_stdout_sha256": _OTHER_SHA,
        }
        verdict = render.snapshot_provenance_verdict(snap)
        self.assertEqual(verdict["verdict"], "verified")

    def test_one_sided_stdout_digest_is_refused(self) -> None:
        snap = _legacy_snap("2026-12-09-onesided")
        snap["provenance"] = {
            "provenance_mode": "canonical-hs-pipeline",
            "same_argv": True,
            "stdout_byte_identical": True,
            "seeded_canary_passed": True,
            "seeded_canary_seeds": [7, 19],
            "canonical_source_sha256": {"tiny": _CANON_SHA},
            "native_stdout_sha256": _OTHER_SHA,
        }
        verdict = render.snapshot_provenance_verdict(snap)
        self.assertEqual(verdict["verdict"], "refused")
        self.assertIn("one-sided", verdict["reason"])

    def test_mismatched_stdout_digest_is_refused(self) -> None:
        snap = _legacy_snap("2026-12-09-diverged")
        snap["cells"]["tiny:default"]["native_stdout_sha256"] = _CANON_SHA
        snap["cells"]["tiny:default"]["target_stdout_sha256"] = _OTHER_SHA
        verdict = render.snapshot_provenance_verdict(snap)
        self.assertEqual(verdict["verdict"], "refused")
        self.assertIn("mismatch", verdict["reason"])

    def test_failing_canary_is_refused(self) -> None:
        snap = _legacy_snap("2026-12-09-nocanary")
        snap["seeded_canary_passed"] = False
        verdict = render.snapshot_provenance_verdict(snap)
        self.assertEqual(verdict["verdict"], "refused")

    def test_stale_ledger_warns_then_fails_strict(self) -> None:
        with tempfile.TemporaryDirectory(
                prefix="perf-w258-stale-") as tmpdir:
            tmp = Path(tmpdir)
            probe = tmp / "perf-history.json"
            probe.write_text("{}", encoding="utf-8")
            old = 30 * 3600.0
            os.utime(probe, (old, old))
            stale = render.history_freshness(
                probe, now=old + 30 * 3600.0, max_age_h=24.0)
            self.assertTrue(stale["stale"])
            self.assertIn("> 24h", stale["note"])
            history = _write_history(
                [_legacy_snap("2026-12-09-legacy")], tmp)
            os.utime(history, (old, old))
            # Advisory by default: render succeeds despite staleness.
            rc = render.main(["--history", str(history),
                              "--md-out", str(tmp / "md.md"),
                              "--html-out", str(tmp / "p.html"),
                              "--json-out", str(tmp / "p.json"),
                              "--max-age-h", "0.0001",
                              "--render"])
            self.assertEqual(rc, 0)
            # Fail-closed under --strict-freshness, writing nothing.
            md_strict = tmp / "strict.md"
            rc = render.main(["--history", str(history),
                              "--md-out", str(md_strict),
                              "--html-out", str(tmp / "strict.html"),
                              "--json-out", str(tmp / "strict.json"),
                              "--max-age-h", "0.0001",
                              "--strict-freshness",
                              "--render"])
            self.assertEqual(rc, 2)
            self.assertFalse(md_strict.exists())


if __name__ == "__main__":
    unittest.main()
