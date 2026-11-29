# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 triad for Lane 47 ``generate_remediation_backlog.py``.

Positive (+): a synthetic testsuite store (stock-PASS vs JVM-FAIL
clusters plus a commit PASS -> non-PASS regression) and a synthetic
perf history (>= 2.0x cells, NoFib outliers, one > 5% wave regression,
plus negative/zero/NaN ratios that must be skipped) produce the exact
ranked ``items[]``, proper ``P2`` vs ``P3`` classification with the
right ``queue_role`` / ``resource_class`` / ``est_min``, and correct
``--next-filler`` output.

Negative (-): missing files, corrupt JSON, a missing stock baseline, an
empty-outcomes run, a non-string status, zero canonical waves, and a
non-positive ``--next-filler`` argument all fail closed (``BacklogError``
or exit code 2) with zero crashes.

Regression: runs against the real repo
``docs/reports/testsuite-pixel-normal.json`` and
``docs/reports/perf-history.json`` verify ``--check`` passes
deterministically (two fresh builds byte-identical), the committed
outputs carry zero emojis, and the queue holds both P2 alerts and P3
fillers with zero duplicate IDs.

Checkout portability (``darwin-5``: ``/private/tmp/...`` vs
``/Users/angerman/...``): ``generated_from`` derives repo-relative
paths dynamically (see Note [Checkout-independent provenance] in the
script), so ``--check`` and the committed-output comparisons verify
on any checkout.
"""

from __future__ import annotations

import importlib.util
import io
import json
import subprocess
import sys
import tempfile
import unittest
from contextlib import redirect_stdout
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
SCRIPT = ROOT / "scripts" / "generate_remediation_backlog.py"
TS_STORE = ROOT / "docs" / "reports" / "testsuite-pixel-normal.json"
PERF_HISTORY = ROOT / "docs" / "reports" / "perf-history.json"
COMMITTED_JSON = ROOT / "docs" / "reports" / "remediation-backlog.json"
COMMITTED_MD = ROOT / "docs" / "reports" / "REMEDIATION-BACKLOG.md"


def _load_module():
    spec = importlib.util.spec_from_file_location(
        "generate_remediation_backlog", SCRIPT
    )
    module = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(module)
    return module


REM = _load_module()

SYNTHETIC_TS = {
    "schema": 1,
    "runs": [
        {
            "run_id": "stock-1",
            "target": "stock-ghc-oracle",
            "way": "normal",
            "timestamp": "2026-01-01T00:00:00Z",
            "commit": "stock",
            "outcomes": {
                        "a:T1": "PASS",
                        "a:T2": "PASS",
                        "b:T3": "PASS",
                        "b:T4": "PASS",
                        "c:T5": "PASS",
                        "d:T6": "FAIL",
                    },
        },
        {
            "run_id": "prev-normal",
            "target": "jvm-temurin",
            "way": "normal",
            "timestamp": "2026-01-02T00:00:00Z",
            "commit": "aaa",
            "outcomes": {
                        "a:T1": "PASS",
                        "a:T2": "PASS",
                        "b:T3": "PASS",
                        "b:T4": "FAIL",
                        "c:T5": "PASS",
                    },
        },
        {
            "run_id": "latest-normal",
            "target": "jvm-temurin",
            "way": "normal",
            "timestamp": "2026-01-03T00:00:00Z",
            "commit": "bbb",
            "outcomes": {
                        "a:T1": "FAIL",
                        "a:T2": "PASS",
                        "b:T3": "FAIL:COMPILE",
                        "b:T4": "FAIL",
                        "c:T5": "BLOCKED",
                    },
        },
        {
            "run_id": "only-optasm",
            "target": "jvm-temurin",
            "way": "optasm",
            "timestamp": "2026-01-03T00:00:00Z",
            "commit": "ccc",
            "outcomes": {
                        "a:T1": "FAIL",
                        "a:T2": "PASS",
                        "b:T3": "PASS",
                        "b:T4": "FAIL",
                        "c:T5": "PASS",
                    },
        },
    ],
}

SYNTHETIC_PERF = {
    "schema_version": 1,
    "snapshots": [
        {
            "id": "wave-1",
            "timestamp": "2026-01-01T00:00:00Z",
            "cells": {
                        "cellA": {"warm_ratio": 2.0},
                        "cellB": {"warm_ratio": 1.0},
                        "cellC": {"warm_ratio": 10.0},
                    },
            "nofib_summary": {
                        "benchmarks": {
                            "n1": {"ratio": 6.0},
                            "n2": {"ratio": 4.9},
                        }
                    },
        },
        {
            "id": "wave-2",
            "timestamp": "2026-01-02T00:00:00Z",
            "cells": {
                        "cellA": {"warm_ratio": 2.2},
                        "cellB": {"warm_ratio": 1.0},
                        "cellC": {"warm_ratio": 9.0},
                        "cellD": {"warm_ratio": 3.0},
                        "cellE": {"warm_ratio": -1.0},
                        "cellF": {"warm_ratio": 0},
                        "cellG": {"warm_ratio": float("nan")},
                    },
            "nofib_summary": {
                        "benchmarks": {
                            "n1": {"ratio": 6.0},
                            "n2": {"ratio": 4.9},
                            "n3": {"ratio": 5.0},
                            "n4": {"ratio": "fast"},
                        }
                    },
        },
    ],
}

EXPECTED_ORDER = [
    "ts-regression-jvm-temurin-normal-a-t1",
    "ts-regression-jvm-temurin-normal-b-t3",
    "ts-regression-jvm-temurin-normal-c-t5",
    "perf-suite-regression-cella",
    "perf-suite-outlier-cellc",
    "perf-nofib-outlier-n1",
    "perf-suite-outlier-celld",
    "perf-nofib-outlier-n3",
    "perf-suite-outlier-cella",
    "ts-cluster-normal-a-fail",
    "ts-cluster-normal-b-fail",
    "ts-cluster-normal-b-fail-compile",
    "ts-cluster-normal-c-blocked",
    "ts-cluster-optasm-a-fail",
    "ts-cluster-optasm-b-fail",
]


class PositiveTest(unittest.TestCase):
    def setUp(self):
        self.tmp = tempfile.TemporaryDirectory()
        self.ts_path = Path(self.tmp.name) / "ts.json"
        self.perf_path = Path(self.tmp.name) / "perf.json"
        self.ts_path.write_text(json.dumps(SYNTHETIC_TS), encoding="utf-8")
        self.perf_path.write_text(
            json.dumps(SYNTHETIC_PERF), encoding="utf-8"
        )
        self.backlog = REM.build_backlog(self.ts_path, self.perf_path)

    def tearDown(self):
        self.tmp.cleanup()

    def test_exact_ranked_items(self):
        self.assertEqual(
            [it["id"] for it in self.backlog["items"]], EXPECTED_ORDER
        )

    def test_p2_vs_p3_classification(self):
        by_id = {it["id"]: it for it in self.backlog["items"]}
        for item_id in EXPECTED_ORDER[:4]:
            item = by_id[item_id]
            self.assertEqual(item["priority"], "P2")
            self.assertEqual(item["queue_role"], "regression_alert")
            self.assertEqual(item["resource_class"], "M")
        for item_id in EXPECTED_ORDER[4:]:
            item = by_id[item_id]
            self.assertEqual(item["priority"], "P3")
            self.assertEqual(item["queue_role"], "idle_slot_filler")
            self.assertEqual(item["resource_class"], "M")
        kinds = {it["id"]: it["kind"] for it in self.backlog["items"]}
        self.assertEqual(kinds[EXPECTED_ORDER[0]], "regression")
        self.assertEqual(kinds[EXPECTED_ORDER[9]], "cluster")
        self.assertEqual(kinds[EXPECTED_ORDER[4]], "outlier")

    def test_est_min_and_evidence(self):
        by_id = {it["id"]: it for it in self.backlog["items"]}
        self.assertEqual(by_id[EXPECTED_ORDER[9]]["est_min"], 30)
        self.assertEqual(by_id[EXPECTED_ORDER[4]]["est_min"], 35)
        cluster = by_id["ts-cluster-normal-b-fail-compile"]
        self.assertEqual(cluster["evidence"]["affected_count"], 1)
        self.assertEqual(cluster["evidence"]["sample_tests"], ["b:T3"])
        self.assertEqual(
            cluster["evidence"]["suggested_slice_id"],
            "rem-ts-b-fail-compile",
        )
        reg = by_id["perf-suite-regression-cella"]
        self.assertAlmostEqual(reg["evidence"]["regression_pct"], 10.0)
        self.assertEqual(self.backlog["summary"]["total"], 15)
        self.assertEqual(
            self.backlog["summary"]["p2_regression_alerts"], 4
        )
        self.assertEqual(
            self.backlog["summary"]["p3_idle_slot_fillers"], 11
        )

    def test_next_filler_output(self):
        buf = io.StringIO()
        with redirect_stdout(buf):
            code = REM.main(
                [
                    "--testsuite",
                    str(self.ts_path),
                    "--perf",
                    str(self.perf_path),
                    "--next-filler",
                    "2",
                ]
            )
        self.assertEqual(code, 0)
        fillers = json.loads(buf.getvalue())
        self.assertEqual(
            [it["id"] for it in fillers], EXPECTED_ORDER[4:6]
        )
        self.assertTrue(
            all(it["priority"] == "P3" for it in fillers)
        )


class NegativeTest(unittest.TestCase):
    def setUp(self):
        self.tmp = tempfile.TemporaryDirectory()
        self.ts_path = Path(self.tmp.name) / "ts.json"
        self.perf_path = Path(self.tmp.name) / "perf.json"
        self.ts_path.write_text(json.dumps(SYNTHETIC_TS), encoding="utf-8")
        self.perf_path.write_text(
            json.dumps(SYNTHETIC_PERF), encoding="utf-8"
        )

    def tearDown(self):
        self.tmp.cleanup()

    def _write(self, name, payload):
        path = Path(self.tmp.name) / name
        path.write_text(payload, encoding="utf-8")
        return path

    def test_missing_file_fails_closed(self):
        with self.assertRaises(REM.BacklogError):
            REM.build_backlog(
                Path(self.tmp.name) / "absent.json", self.perf_path
            )
        code = REM.main(
            [
                "--testsuite",
                str(Path(self.tmp.name) / "absent.json"),
                "--perf",
                str(self.perf_path),
            ]
        )
        self.assertEqual(code, 2)

    def test_corrupt_json_fails_closed(self):
        bad = self._write("bad.json", "{not json")
        with self.assertRaises(REM.BacklogError):
            REM.build_backlog(bad, self.perf_path)
        bad_perf = self._write("badperf.json", "[1, 2")
        with self.assertRaises(REM.BacklogError):
            REM.build_backlog(self.ts_path, bad_perf)

    def test_missing_stock_baseline_fails_closed(self):
        store = {
            "schema": 1,
            "runs": [
                {
                    "run_id": "lonely",
                    "target": "jvm-temurin",
                    "way": "normal",
                    "timestamp": "2026-01-01T00:00:00Z",
                    "commit": "x",
                    "outcomes": {"a:T1": "PASS"},
                }
            ],
        }
        path = self._write("nostock.json", json.dumps(store))
        with self.assertRaises(REM.BacklogError):
            REM.build_backlog(path, self.perf_path)

    def test_empty_outcomes_and_bad_status_fail_closed(self):
        empty = {
            "schema": 1,
            "runs": [
                {
                    "run_id": "s",
                    "target": "stock-ghc-oracle",
                    "way": "normal",
                    "timestamp": "2026-01-01T00:00:00Z",
                    "commit": "s",
                    "outcomes": {},
                }
            ],
        }
        path = self._write("empty.json", json.dumps(empty))
        with self.assertRaises(REM.BacklogError):
            REM.build_backlog(path, self.perf_path)
        bad_status = {
            "schema": 1,
            "runs": [
                {
                    "run_id": "s",
                    "target": "stock-ghc-oracle",
                    "way": "normal",
                    "timestamp": "2026-01-01T00:00:00Z",
                    "commit": "s",
                    "outcomes": {"a:T1": 42},
                }
            ],
        }
        path2 = self._write("badstatus.json", json.dumps(bad_status))
        with self.assertRaises(REM.BacklogError):
            REM.build_backlog(path2, self.perf_path)

    def test_zero_canonical_waves_and_bad_filler_n(self):
        perf = {"schema_version": 1, "snapshots": []}
        path = self._write("nowaves.json", json.dumps(perf))
        with self.assertRaises(REM.BacklogError):
            REM.build_backlog(self.ts_path, path)
        self.assertEqual(
            REM.main(
                [
                    "--testsuite",
                    str(self.ts_path),
                    "--perf",
                    str(self.perf_path),
                    "--next-filler",
                    "0",
                ]
            ),
            2,
        )


class RealRepoCheckoutPortabilityTest(unittest.TestCase):
    """Regression: provenance never bakes in the checkout prefix.

    Remote ``darwin-5`` failed ``--check`` with
    ``/private/tmp/jvm-ghc-pixel/docs/reports/...`` vs the committed
    ``/Users/angerman/...`` prefix. ``generated_from`` must derive
    repo-relative paths dynamically (see Note [Checkout-independent
    provenance] in ``generate_remediation_backlog.py``) so the same
    inputs verify on any checkout.
    """

    def test_repo_rel_inside_checkout(self):
        self.assertEqual(
            REM._repo_rel(TS_STORE),
            "docs/reports/testsuite-pixel-normal.json",
        )
        self.assertEqual(
            REM._repo_rel(PERF_HISTORY),
            "docs/reports/perf-history.json",
        )

    def test_repo_rel_anchors_foreign_checkout_prefix(self):
        self.assertEqual(
            REM._repo_rel(
                "/private/tmp/jvm-ghc-pixel/docs/reports/"
                "testsuite-pixel-normal.json"
            ),
            "docs/reports/testsuite-pixel-normal.json",
        )
        self.assertEqual(
            REM._repo_rel(
                "/Users/angerman/Projects/zw3rk/jvm-ghc/docs/reports/"
                "perf-history.json"
            ),
            "docs/reports/perf-history.json",
        )

    def test_repo_rel_leaves_foreign_paths_absolute(self):
        self.assertEqual(
            REM._repo_rel("/tmp/elsewhere/custom.json"),
            "/tmp/elsewhere/custom.json",
        )

    def test_synthetic_build_records_no_checkout_prefix(self):
        with tempfile.TemporaryDirectory() as tmp:
            foreign = Path(tmp) / "foreign-checkout" / "docs" / "reports"
            foreign.mkdir(parents=True)
            ts_path = foreign / "ts.json"
            perf_path = foreign / "perf.json"
            ts_path.write_text(json.dumps(SYNTHETIC_TS), encoding="utf-8")
            perf_path.write_text(
                json.dumps(SYNTHETIC_PERF), encoding="utf-8"
            )
            backlog = REM.build_backlog(ts_path, perf_path)
            gen = backlog["generated_from"]
            self.assertEqual(gen["testsuite_store"], "docs/reports/ts.json")
            self.assertEqual(gen["perf_history"], "docs/reports/perf.json")
            self.assertNotIn(str(ROOT), REM.render_json(backlog))
            self.assertNotIn(
                str(ROOT), REM.render_markdown(backlog)
            )


class RealRepoRegressionTest(unittest.TestCase):
    def test_check_passes_deterministically(self):
        first = subprocess.run(
            [sys.executable, str(SCRIPT), "--check"],
            capture_output=True,
            text=True,
            cwd=str(ROOT),
        )
        second = subprocess.run(
            [sys.executable, str(SCRIPT), "--check"],
            capture_output=True,
            text=True,
            cwd=str(ROOT),
        )
        self.assertEqual(first.returncode, 0, first.stderr)
        self.assertEqual(second.returncode, 0, second.stderr)
        self.assertIn("check ok", first.stdout)

    def test_committed_outputs_have_no_emoji(self):
        blob = COMMITTED_JSON.read_text(encoding="utf-8")
        md = COMMITTED_MD.read_text(encoding="utf-8")
        self.assertNotRegex(blob, REM._EMOJI_RE)
        self.assertNotRegex(md, REM._EMOJI_RE)
        backlog = json.loads(blob)
        items = REM.validate_backlog(backlog)
        self.assertGreater(len(items), 0)
        self.assertTrue(any(it["priority"] == "P2" for it in items))
        self.assertTrue(any(it["priority"] == "P3" for it in items))
        self.assertEqual(len({it["id"] for it in items}), len(items))
        # See Note [Checkout-independent provenance]: committed outputs
        # may carry a previous checkout's absolute provenance prefix;
        # normalize both sides before the byte comparison.
        gen = backlog.get("generated_from")
        if isinstance(gen, dict):
            for key in ("testsuite_store", "perf_history"):
                if key in gen:
                    gen[key] = REM._normalize_report_paths(str(gen[key]))
        fresh = REM.build_backlog(TS_STORE, PERF_HISTORY)
        self.assertEqual(REM.render_json(fresh), REM.render_json(backlog))
        self.assertEqual(
            REM._normalize_report_paths(REM.render_markdown(fresh)),
            REM._normalize_report_paths(md),
        )


if __name__ == "__main__":
    unittest.main()