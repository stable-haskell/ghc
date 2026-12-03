#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""+ / - / regression triad for JUnit <testcase time="..."> capture and
Perf-Hotspot Timing Correlation in scripts/testsuite_pixel_matrix.py.
"""

from __future__ import annotations

import sys
import tempfile
import unittest
from pathlib import Path

REPO = Path(__file__).resolve().parents[2]
if str(REPO) not in sys.path:
    sys.path.insert(0, str(REPO))

from scripts import testsuite_pixel_matrix as tpm


class TestPixelTimingCorrelationTriad(unittest.TestCase):
    # --- Regression ---

    def test_regression_junit_time_preserved_on_ingest(self) -> None:
        """Regression: ingest_runtests previously dropped <testcase time="...">.
        Verify timings_ms is captured and paired against stock.
        """
        xml = (
            '<?xml version="1.0" encoding="UTF-8"?>\n'
            '<testsuites><testsuite name="t" tests="2">\n'
            '  <testcase classname="normal" name="conc001(normal)" time="4.250"/>\n'
            '  <testcase classname="normal" name="stm002(normal)" time="1.500"/>\n'
            '</testsuite></testsuites>\n'
        )
        by_id = {
            "tests/concurrent/should_run:conc001": {
                "id": "tests/concurrent/should_run:conc001",
                "n": "conc001",
                "s": "tests/concurrent/should_run",
                "r": "compile_and_run",
                "g": [],
            },
            "tests/stm/should_run:stm002": {
                "id": "tests/stm/should_run:stm002",
                "n": "stm002",
                "s": "tests/stm/should_run",
                "r": "compile_and_run",
                "g": [],
            },
        }
        with tempfile.TemporaryDirectory() as td:
            jp = Path(td) / "junit.xml"
            jp.write_text(xml, encoding="utf-8")
            runs = tpm.ingest_runtests(
                str(jp), by_id, target="temurin-jar", way="normal",
                commit="abc123456789",
            )
            self.assertEqual(len(runs), 1)
            run = runs[0]
            self.assertIn("timings_ms", run)
            self.assertEqual(run["timings_ms"]["tests/concurrent/should_run:conc001"], 4250)
            self.assertEqual(run["timings_ms"]["tests/stm/should_run:stm002"], 1500)

    # --- Positive (+) ---

    def test_positive_paired_timing_correlation_and_html_render(self) -> None:
        runs_data = {
            "runs": [
                {
                    "target": "stock",
                    "way": "normal",
                    "outcomes": {
                        "tests/concurrent/should_run:conc001": "PASS",
                        "tests/stm/should_run:stm002": "PASS",
                        "tests/ffi/should_run:ffi003": "FAIL",
                    },
                    "timings_ms": {
                        "tests/concurrent/should_run:conc001": 250,
                        "tests/stm/should_run:stm002": 500,
                        "tests/ffi/should_run:ffi003": 100,
                    },
                },
                {
                    "target": "temurin-jar",
                    "way": "normal",
                    "outcomes": {
                        "tests/concurrent/should_run:conc001": "PASS",
                        "tests/stm/should_run:stm002": "PASS",
                        "tests/ffi/should_run:ffi003": "PASS",
                    },
                    "timings_ms": {
                        "tests/concurrent/should_run:conc001": 4000,
                        "tests/stm/should_run:stm002": 1000,
                        "tests/ffi/should_run:ffi003": 9000,
                    },
                },
            ]
        }
        corr = tpm.compute_timing_correlation(runs_data)
        self.assertEqual(len(corr["pairs"]), 1)
        pair = corr["pairs"][0]
        self.assertEqual(pair["target"], "temurin-jar")
        self.assertEqual(pair["matched"], 2)  # ffi003 excluded (stock FAIL)
        self.assertEqual(pair["hotspots"][0]["id"], "tests/concurrent/should_run:conc001")
        self.assertAlmostEqual(pair["hotspots"][0]["ratio"], 16.0, places=2)
        self.assertEqual(pair["subsystems"][0]["subsystem"], "concurrent/should_run")

        html_out = tpm.timing_correlation_html(runs_data)
        self.assertIn('id="timingCorrelation"', html_out)
        self.assertIn("temurin-jar vs stock (normal)", html_out)
        self.assertIn("16.00x", html_out)
        self.assertIn("INV-TEST-002", html_out)

    # --- Negative (-) ---

    def test_negative_malformed_and_empty_timings_fail_closed(self) -> None:
        for bad in (None, "", "nan", "inf", "-1.5", "not-a-float", True):
            self.assertIsNone(tpm._parse_junit_time_ms(bad))

        corr_empty = tpm.compute_timing_correlation({"runs": []})
        self.assertEqual(corr_empty["pairs"], [])
        self.assertEqual(corr_empty["single_runs"], [])
        html_empty = tpm.timing_correlation_html({"runs": []})
        self.assertIn('id="timingCorrelation"', html_empty)
        self.assertIn("No ingested runs carry per-test", html_empty)

        # Zero / negative / boolean timings inside a run are ignored safely
        corr_bad = tpm.compute_timing_correlation({
            "runs": [
                {"target": "stock", "way": "normal",
                 "outcomes": {"a:x": "PASS"}, "timings_ms": {"a:x": 0}},
                {"target": "temurin-jar", "way": "normal",
                 "outcomes": {"a:x": "PASS"}, "timings_ms": {"a:x": -5}},
            ]
        })
        self.assertEqual(corr_bad["pairs"], [])


if __name__ == "__main__":
    unittest.main()
