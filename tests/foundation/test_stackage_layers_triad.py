# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 triad for Lane 92 (4-layer Stackage differential smoke test).

Regression: the 71 core packages from ``stackage-914-conformance.json``
default to layer ``L0``; the rendered ``stackage-dashboard.json`` snapshot
carries a ``layers`` summary covering ``L0``..``L3``; and
``project-dashboard.html`` shows the ``L0``..``L3`` ladder wording instead
of the old ``71-pkg subset`` subtitle.

Positive (+): ``--layer L0 --dry-run`` / ``--list-packages`` filtering
works; the single source of truth ``STACKAGE_LAYERS`` is shared by the
matrix runner and both dashboard renderers; differential test-suite
verdicts (``MATCH`` / ``DIVERGED`` / ``ORACLE_FAIL`` / ``PENDING``) and
compile-telemetry ratios vs the ``stock`` oracle compute end-to-end.

Negative (-): an invalid ``--layer L9`` fails closed with a non-zero exit
code; missing/unexecuted test-suite cells never fabricate ``MATCH``
(``INV-TEST-002``: they stay ``UNRUN``/``PENDING``).
"""

from __future__ import annotations

import importlib.util
import io
import json
import shutil
import subprocess
import sys
import tempfile
import unittest
from contextlib import redirect_stdout
from pathlib import Path

REPO = Path(__file__).resolve().parents[2]
SCRIPTS = REPO / "scripts"


def _load(name):
    spec = importlib.util.spec_from_file_location(name, SCRIPTS / (name + ".py"))
    mod = importlib.util.module_from_spec(spec)
    sys.modules[name] = mod
    spec.loader.exec_module(mod)
    return mod


matrix = _load("run_stackage_matrix")
render = _load("render_stackage_dashboard")
proj = _load("render_project_dashboard")

EXPECTED_LAYER_ORDER = ("L0", "L1", "L2", "L3")
EXPECTED_TARGETS = {"L0": 71, "L1": 300, "L2": 1000, "L3": 3500}


def _fresh_cell(pkg_name, variant, status="PASS", stdout="probe:1\n",
                exit_code=0, wall=4.0, rss=100.0, cpu=50.0):
    """One executed probe cell with sampled telemetry + a fresh suite."""
    samples = [
        {"t": 0.0, "rss_mb": rss / 2.0, "cpu_pct": cpu / 2.0},
        {"t": wall / 2.0, "rss_mb": rss, "cpu_pct": cpu + 10.0},
        {"t": wall, "rss_mb": rss * 0.9, "cpu_pct": cpu},
    ]
    return {
        "package": pkg_name,
        "variant": variant,
        "layer": "L0",
        "status": status,
        "exit_code": exit_code if status == "PASS" else 1,
        "timed_out": False,
        "build": {"command": ["ghc", "--make", "Main.hs"],
                  "exit_code": exit_code if status == "PASS" else 1,
                  "timed_out": False, "stdout": "built ok", "stderr": ""},
        "suites": [
            {"name": "matrix-probe", "origin": "driver", "status": status,
             "exit_code": exit_code if status == "PASS" else 1,
             "wall_seconds": 0.5, "stdout": stdout, "stderr": "",
             "verdict_vs_stock": "PENDING_STOCK_COMPARE", "detail": "fresh"},
        ],
        "telemetry": {"wall_seconds": wall, "peak_rss_mb": rss,
                       "avg_cpu_pct": cpu, "peak_cpu_pct": cpu + 10.0,
                       "samples": samples, "truncated": False},
        "test_telemetry": {"wall_seconds": 0.5, "peak_rss_mb": 10.0,
                            "avg_cpu_pct": 5.0, "peak_cpu_pct": 20.0,
                            "samples": [], "truncated": False},
        "products": [{"path": "probe-bin", "kind": "native binary",
                      "size_bytes": 1200, "sha256": "ab" * 32}],
        "artifact_bytes": 1200,
        "meta": {"modules": 1, "ghc_version": "9.14.1", "flags": ["-O1"]},
        "note": "synthetic lane-92 test record",
    }


def _write_repo(files):
    tmp = Path(tempfile.mkdtemp(prefix="stackage-layers-"))
    for rel, text in files.items():
        path = tmp / rel
        path.parent.mkdir(parents=True, exist_ok=True)
        path.write_text(text, encoding="utf-8")
    return tmp


def _real_records(extra_cells=None):
    """Full 71-package records from the real conformance seed."""
    repo = _write_repo({
        "docs/reports/stackage-matrix-runs.json": json.dumps({
            "schema": 1, "tool": "run_stackage_matrix.py",
            "tool_version": "1.1", "shard": None,
            "packages": sorted({k.split("\0")[0]
                                for k in (extra_cells or {})}),
            "variants": list(matrix.VARIANT_ORDER),
            "cells": dict(extra_cells or {}), "summary": {}}),
        "docs/reports/stackage-914-conformance.json":
            (REPO / "docs/reports/stackage-914-conformance.json").read_text(
                encoding="utf-8"),
    })
    try:
        _, records, summary, snapshot, html_text = render.build(repo)
    finally:
        shutil.rmtree(repo, ignore_errors=True)
    return records, summary, snapshot, html_text


class RegressionTest(unittest.TestCase):
    """L0 tagging, layers summary, and project ladder wording."""

    def test_layers_metadata_single_source_of_truth(self):
        self.assertEqual(tuple(matrix.LAYER_ORDER), EXPECTED_LAYER_ORDER)
        self.assertEqual(tuple(render.LAYER_ORDER), EXPECTED_LAYER_ORDER)
        for key in EXPECTED_LAYER_ORDER:
            self.assertIn(key, matrix.STACKAGE_LAYERS)
            self.assertEqual(
                render.STACKAGE_LAYERS[key]["label"],
                matrix.STACKAGE_LAYERS[key]["label"])
            self.assertEqual(
                int(render.STACKAGE_LAYERS[key]["target_count"]),
                EXPECTED_TARGETS[key])
        # Exact labels/descriptions required by the lane contract.
        self.assertEqual(matrix.STACKAGE_LAYERS["L0"]["label"],
                         "L0 · Core Backbone")
        self.assertEqual(matrix.STACKAGE_LAYERS["L0"]["target_count"], 71)
        self.assertEqual(matrix.STACKAGE_LAYERS["L1"]["label"],
                         "L1 · App Closure")
        self.assertEqual(matrix.STACKAGE_LAYERS["L2"]["label"],
                         "L2 · Mid-Tier")
        self.assertEqual(matrix.STACKAGE_LAYERS["L3"]["label"],
                         "L3 · Full Stackage")
        for key in EXPECTED_LAYER_ORDER:
            self.assertTrue(
                str(matrix.STACKAGE_LAYERS[key]["description"]).strip())

    def test_l0_assigned_to_71_core_packages(self):
        smoke = matrix.load_smoke_set(REPO)
        self.assertEqual(len(smoke), 71)
        for pkg in smoke:
            self.assertEqual(pkg.get("layer"), "L0",
                             f"{pkg['name']} is not tagged L0")
            self.assertEqual(matrix.layer_of(pkg), "L0")
        records, summary, snapshot, _ = _real_records()
        self.assertEqual(len(records), 71)
        for rec in records:
            self.assertEqual(rec.get("layer"), "L0")

    def test_layers_summary_present_in_snapshot(self):
        _, summary, snapshot, _ = _real_records()
        for view in (summary, snapshot):
            layers = view.get("layers")
            self.assertIsInstance(layers, dict)
            self.assertEqual(set(layers), set(EXPECTED_LAYER_ORDER))
        for key in EXPECTED_LAYER_ORDER:
            info = summary["layers"][key]
            for field in ("label", "target_count", "cataloged_count",
                          "cells_passed", "diff_match_count",
                          "diff_diverged_count", "telemetry_cells"):
                self.assertIn(field, info)
            self.assertEqual(info["target_count"], EXPECTED_TARGETS[key])
        self.assertEqual(summary["layers"]["L0"]["cataloged_count"], 71)
        self.assertEqual(snapshot["layers"]["L0"]["cataloged_count"], 71)

    def test_project_dashboard_shows_layer_ladder(self):
        ctx = proj.build_context(REPO, probe=False)
        html_text = proj.render_html(ctx)
        self.assertIn("Stackage L0:", html_text)
        self.assertIn("L1: 300", html_text)
        self.assertIn("L2: 1k", html_text)
        self.assertIn("L3: 3.5k+ full", html_text)
        self.assertNotIn("71-pkg subset", html_text)


class PositiveTest(unittest.TestCase):
    """Layer filtering, verdicts, and telemetry ratios end-to-end."""

    def test_layer_filter_dry_run_and_list(self):
        buf = io.StringIO()
        with redirect_stdout(buf):
            rc = matrix.main(["--all", "--layer", "L0", "--dry-run"])
        self.assertEqual(rc, 0)
        out = buf.getvalue()
        self.assertIn("dry-run: 71 packages", out)
        self.assertIn("layer L0", out)
        # Every listed package carries its L0 tag column.
        tagged = [ln for ln in out.splitlines() if "\tL0" in ln]
        self.assertEqual(len(tagged), 71)

        buf = io.StringIO()
        with redirect_stdout(buf):
            rc = matrix.main(["--all", "--list-packages"])
        self.assertEqual(rc, 0)
        self.assertEqual(len(buf.getvalue().strip().splitlines()), 71)

    def test_layer_all_selects_everything(self):
        smoke = matrix.load_smoke_set(REPO)
        self.assertEqual(
            len(matrix.select_packages(smoke, packages=None, waves=None,
                                       shard=None, layer=None)),
            71)
        self.assertEqual(
            len(matrix.select_packages(smoke, packages=None, waves=None,
                                       shard=None, layer="L0")),
            71)
        self.assertEqual(
            matrix.select_packages(smoke, packages=None, waves=None,
                                   shard=None, layer="L3"),
            [])

    def test_diff_verdicts_and_telemetry_ratios(self):
        cells = {
            "Diff\0stock": _fresh_cell("Diff", "stock", wall=4.0, rss=100.0,
                                       stdout="probe:1\n"),
            "Diff\0ghc-ng-ncg": _fresh_cell(
                "Diff", "ghc-ng-ncg", wall=6.0, rss=150.0,
                stdout="probe:1\n"),
            "Diff\0temurin-jar": _fresh_cell(
                "Diff", "temurin-jar", wall=5.0, rss=120.0,
                stdout="probe:2\n"),
        }
        records, _, snapshot, _ = _real_records(cells)
        by_variant = {c["variant"]: c
                      for r in records if r["name"] == "Diff"
                      for c in r["cells"]}
        # Identical stdout hash both sides -> MATCH.
        self.assertEqual(by_variant["ghc-ng-ncg"]["diff_vs_stock"], "MATCH")
        # Same pass tallies but different stdout -> DIVERGED.
        self.assertEqual(by_variant["temurin-jar"]["diff_vs_stock"],
                         "DIVERGED")
        # Compile telemetry aliases preserved end-to-end.
        self.assertAlmostEqual(
            by_variant["ghc-ng-ncg"]["compile_wall_s"], 6.0)
        self.assertAlmostEqual(
            by_variant["ghc-ng-ncg"]["compile_peak_rss_mb"], 150.0)
        # Snapshot keeps the fields too (backwards-compatible schema).
        snap_cells = {c["variant"]: c
                      for p in snapshot["packages"] if p["name"] == "Diff"
                      for c in p["cells"]}
        self.assertEqual(snap_cells["ghc-ng-ncg"]["diff_vs_stock"], "MATCH")
        self.assertAlmostEqual(
            snap_cells["ghc-ng-ncg"]["compile_wall_s"], 6.0)
        # Renderer wall/CPU/peak-RSS ratios vs stock still work.
        rec = next(r for r in records if r["name"] == "Diff")
        comp = rec["oracle"]["ghc-ng-ncg"]
        self.assertAlmostEqual(comp["wall_ratio"], 1.5)
        self.assertAlmostEqual(comp["rss_ratio"], 1.5)
        # Layer Ladder strip renders all four layers with counts.
        _, _, _, html_text = _real_records(cells)
        self.assertIn("Layer Ladder", html_text)
        self.assertIn('id="layerLadder"', html_text)
        self.assertIn("71/71", html_text)
        self.assertIn("L0", html_text)
        problems = render.check_outputs(html_text, snapshot, records)
        self.assertEqual(problems, [])

    def test_oracle_fail_and_pending_verdicts(self):
        # Both sides executed but tallies differ (stock suite failed,
        # variant suite passed) -> DIVERGED.
        cells = {
            "Diff\0stock": _fresh_cell("Diff", "stock", status="FAIL",
                                       exit_code=3),
            "Diff\0ghc-ng-ncg": _fresh_cell("Diff", "ghc-ng-ncg"),
        }
        records, _, _, _ = _real_records(cells)
        by_variant = {c["variant"]: c
                      for r in records if r["name"] == "Diff"
                      for c in r["cells"]}
        self.assertEqual(by_variant["ghc-ng-ncg"]["diff_vs_stock"],
                         "DIVERGED")
        # Oracle never executed -> ORACLE_FAIL, never MATCH.
        self.assertEqual(
            matrix.diff_vs_stock_for_cell(
                _fresh_cell("Diff", "ghc-ng-ncg"),
                {"status": "PENDING", "suites": []}),
            "ORACLE_FAIL")
        self.assertEqual(
            matrix.diff_vs_stock_for_cell(
                _fresh_cell("Diff", "ghc-ng-ncg"), None),
            "ORACLE_FAIL")
        # Executed cell whose fresh suites vanished -> PENDING, never MATCH.
        lonely = _fresh_cell("Diff", "ghc-ng-llvm")
        lonely["suites"] = []
        stamped = matrix._stamp_cell_lane92(lonely)
        self.assertEqual(stamped["diff_vs_stock"], "PENDING")
        self.assertNotEqual(stamped["diff_vs_stock"], "MATCH")


class NegativeTest(unittest.TestCase):
    """Invalid layers fail closed; unrun cells never fabricate MATCH."""

    def test_invalid_layer_fails_closed(self):
        with self.assertRaises(SystemExit) as ctx:
            matrix.main(["--all", "--layer", "L9", "--dry-run"])
        self.assertNotEqual(ctx.exception.code, 0)
        self.assertIn("bad --layer", str(ctx.exception.code))
        with self.assertRaises(SystemExit) as ctx2:
            matrix.parse_layer("L9")
        self.assertIn("bad --layer", str(ctx2.exception.code))

    def test_unexecuted_cells_never_fabricate_match(self):
        records, summary, snapshot, _ = _real_records()
        for rec in records:
            for cell in rec["cells"]:
                self.assertNotEqual(cell.get("diff_vs_stock"), "MATCH")
                self.assertIn(cell.get("diff_vs_stock"),
                              ("PENDING", "UNRUN"))
        for pkg in snapshot["packages"]:
            for cell in pkg["cells"]:
                self.assertNotEqual(cell.get("diff_vs_stock"), "MATCH")
        self.assertEqual(summary["layers"]["L0"]["diff_match_count"], 0)
        self.assertEqual(
            summary["layers"]["L0"]["diff_counts"]["MATCH"], 0)

    def test_missing_toolchain_cell_stays_unrun(self):
        smoke = matrix.load_smoke_set(REPO)
        pkg = next(p for p in smoke if p["name"] == "Diff")
        cell = matrix.run_cell(pkg, "temurin-jar", timeout=30.0)
        if cell["status"] == "PENDING":
            # Host without the toolchain: honestly unexecuted.
            self.assertEqual(cell["diff_vs_stock"], "UNRUN")
            self.assertIsNone(cell["compile_wall_s"])
            self.assertIsNone(cell["compile_peak_rss_mb"])


if __name__ == "__main__":
    unittest.main()
