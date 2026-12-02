#!/usr/bin/env python3
"""INV-QUAL-007 triad: stackage-dashboard.html cell click navigation & metric labels."""

from __future__ import annotations

import re
import sys
import unittest
from pathlib import Path

REPO = Path(__file__).resolve().parents[2]
sys.path.insert(0, str(REPO / "scripts"))

import render_stackage_dashboard as render  # noqa: E402


def _sample_record(wall: float | None = 10.2, rss: float | None = 245.0,
                   other_wall: float | None = 14.2, other_rss: float | None = 267.0) -> list[dict]:
    cells = []
    for key in render.VARIANT_ORDER:
        if key == "stock":
            w, r, st, suites = wall, rss, "PASS", [{"name": "t", "status": "PASS", "origin": "FRESH"}]
        elif key == "stock-stable-ghc":
            w, r, st, suites = other_wall, other_rss, "PASS", [{"name": "t", "status": "PASS", "origin": "FRESH"}]
        else:
            w, r, st, suites = None, None, "PENDING", []
        cells.append({
            "variant": key,
            "label": key,
            "short_label": key,
            "status": st,
            "status_class": "green" if st == "PASS" else "slate",
            "description": f"{key} {st}",
            "wall_seconds": w,
            "peak_rss_mb": r,
            "avg_cpu_pct": 92.0 if st == "PASS" else None,
            "peak_cpu_pct": 140.0 if st == "PASS" else None,
            "user_seconds": w,
            "sys_seconds": 0.5 if st == "PASS" else None,
            "artifact_bytes": 1024 if st == "PASS" else None,
            "suites": suites,
            "build": {"command": [], "exit_code": 0 if st == "PASS" else None,
                      "timed_out": False, "stdout": "", "stderr": ""},
            "products": [],
            "telemetry": [],
            "samples": [],
            "note": "",
            "commit": "abc1234",
            "host": "darwin-4",
        })
    oracle_cell = next(c for c in cells if c["variant"] == "stock")
    oracle_map = {c["variant"]: render.compare_cells(oracle_cell, c) for c in cells}
    return [{
        "name": "array",
        "version": "0.5.8.0",
        "wave": 0,
        "layer": "L0",
        "profile": "c-ffi",
        "legacy_build": "built",
        "legacy_status": "built",
        "legacy_source": "",
        "legacy_suites": [],
        "cells": cells,
        "oracle": oracle_map,
    }]


class StackageCellClickAndLabelsTriadTest(unittest.TestCase):
    def test_regression_cell_links_target_real_panels_and_open_dossier(self) -> None:
        recs = _sample_record()
        matrix_html = render.render_matrix(recs)
        dossiers_html = render.render_dossiers(recs)
        panel_ids = set(re.findall(r'class="vpanel[^"]*" id="([^"]+)"', dossiers_html))
        dossier_ids = set(re.findall(r'class="dossier" id="([^"]+)"', dossiers_html))
        links = re.findall(
            r'<a class="cell-link[^"]*" href="#([^"]+)" data-panel="([^"]+)" data-dossier="([^"]+)"',
            matrix_html,
        )
        self.assertGreaterEqual(len(links), 2)
        for href, pid, did in links:
            self.assertEqual(pid, f"{href}-panel")
            self.assertIn(pid, panel_ids, f"missing vpanel #{pid}")
            self.assertIn(did, dossier_ids, f"missing dossier #{did}")
        js = render.FILTER_TABS_CHART_JS
        self.assertIn('document.getElementById(id+"-panel")', js)
        self.assertIn('closest("details.dossier")', js)
        self.assertIn("det.open=true", js)
        self.assertIn("scrollIntoView", js)

    def test_positive_explicit_metric_labels_and_cell_key_legend(self) -> None:
        recs = _sample_record()
        matrix_html = render.render_matrix(recs)
        self.assertIn("wall 10.2s · RSS 245 MiB", matrix_html)
        self.assertIn("wall 14.2s · RSS 267 MiB", matrix_html)
        self.assertIn("suites 1/1", matrix_html)
        self.assertIn("oracle baseline", matrix_html)
        self.assertIn("1.39x wall", matrix_html)
        self.assertIn("Cell key:", matrix_html)
        self.assertIn("compile wall time", matrix_html)
        self.assertIn("peak compiler RSS", matrix_html)

    def test_negative_missing_telemetry_degrades_cleanly(self) -> None:
        recs = _sample_record(wall=None, rss=None, other_wall=None, other_rss=None)
        matrix_html = render.render_matrix(recs)
        self.assertIn("no telemetry", matrix_html)
        self.assertIn("n/a", matrix_html)
        self.assertNotIn("None", matrix_html)
        self.assertIn("if(!panel){return false;}", render.FILTER_TABS_CHART_JS)


if __name__ == "__main__":
    unittest.main()
