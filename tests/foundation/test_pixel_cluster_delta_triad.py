# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 triad for the commit-over-commit remediation delta tracker.

Covers ``compute_facet_delta`` / ``--delta`` in
``scripts/analyze_pixel_clusters.py`` and ``compute_remediation_delta`` /
``build_remediation_deltas`` in ``scripts/generate_remediation_backlog.py``.

Positive (+): a synthetic two-commit fixture with every covered
transition (plain FIXED, BLOCKED -> PASS/FAIL UNBLOCKED,
FAIL:COMPILE_TIMEOUT -> PASS/FAIL TIMEOUT_ELIMINATED, PASS ->
non-PASS REGRESSED, one-sided tests ignored) yields the exact counts,
sorted member lists, and top improved/regressed suites; analyzer and
backlog agree, and ``--delta`` flows through ``analyze`` /
``summarize`` / ``render_markdown`` / ``--check``.

Negative (-): a missing stock baseline, a mismatched (target, way)
pair, and a corrupt store (bad JSON, unknown status, non-object
outcomes) all fail closed with ``StoreError`` / ``BacklogError`` or
exit code 2, writing no files.

Regression: pinning zero fabricated fixes -- a FAIL:COMPILE_TIMEOUT
that merely flips to SKIPPED or BLOCKED counts as neither FIXED nor
TIMEOUT_ELIMINATED, a BLOCKED that flips to SKIPPED counts as neither
FIXED nor UNBLOCKED, and the same invariant is verified against the
real repo store.
"""

from __future__ import annotations

import importlib.util
import json
import subprocess
import sys
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
SCRIPTS = ROOT / "scripts"
STORE = ROOT / "docs" / "reports" / "testsuite-pixel-normal.json"
CATALOG = ROOT / "docs" / "testing" / "testsuite-catalog.json"
PERF_HISTORY = ROOT / "docs" / "reports" / "perf-history.json"


def _load(name):
    spec = importlib.util.spec_from_file_location(
        name, SCRIPTS / (name + ".py")
    )
    mod = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(mod)
    return mod


apc = _load("analyze_pixel_clusters")
REM = _load("generate_remediation_backlog")


def _run(rid, commit, ts, target, way, outcomes):
    return {
        "run_id": rid,
        "commit": commit,
        "timestamp": ts,
        "target": target,
        "way": way,
        "outcomes": outcomes,
    }


def _fixture_store():
    prev = {
        "a:T1": "FAIL",
        "a:T2": "FAIL:COMPILE",
        "a:T3": "BLOCKED",
        "a:T4": "BLOCKED",
        "a:T5": "BLOCKED",
        "b:T6": "FAIL:COMPILE_TIMEOUT",
        "b:T7": "FAIL:COMPILE_TIMEOUT",
        "b:T8": "FAIL:COMPILE_TIMEOUT",
        "b:T9": "FAIL:COMPILE_TIMEOUT",
        "c:T10": "PASS",
        "c:T11": "PASS",
        "c:T12": "PASS",
        "c:T13": "FAIL",
        "d:T14": "FAIL",
    }
    latest = {
        "a:T1": "PASS",
        "a:T2": "PASS",
        "a:T3": "PASS",
        "a:T4": "FAIL",
        "a:T5": "SKIPPED",
        "b:T6": "PASS",
        "b:T7": "FAIL",
        "b:T8": "SKIPPED",
        "b:T9": "BLOCKED",
        "c:T10": "FAIL",
        "c:T11": "SKIPPED",
        "c:T12": "PASS",
        "c:T13": "FAIL",
        "d:T15": "PASS",
    }
    return {
        "schema": 1,
        "runs": [
            _run("stock:oracle", "stock", "2026-01-01T00:00:00Z",
                 "stock-ghc-oracle", "normal",
                 {tid: "PASS" for tid in set(prev) | set(latest)}),
            _run("m:c1:jvm:normal", "c1", "2026-01-02T00:00:00Z",
                 "jvm", "normal", prev),
            _run("m:c2:jvm:normal", "c2", "2026-01-03T00:00:00Z",
                 "jvm", "normal", latest),
            _run("m:c1:jvm:optasm", "c1", "2026-01-02T00:00:00Z",
                 "jvm", "optasm",
                 {"a:T1": "PASS", "b:T6": "FAIL:COMPILE_TIMEOUT"}),
        ],
    }


def _write(tmp, name, payload):
    path = Path(tmp) / name
    path.write_text(payload, encoding="utf-8")
    return str(path)


class PositiveTest(unittest.TestCase):
    """Positive (+) leg: exact classification over fixture transitions."""

    def test_compute_facet_delta_exact_counts_and_members(self):
        store = _fixture_store()
        prev, latest = store["runs"][1], store["runs"][2]
        delta = apc.compute_facet_delta(prev, latest)
        self.assertEqual(delta["target"], "jvm")
        self.assertEqual(delta["way"], "normal")
        self.assertEqual(delta["prev_run_id"], "m:c1:jvm:normal")
        self.assertEqual(delta["latest_run_id"], "m:c2:jvm:normal")
        self.assertEqual(
            delta["counts"],
            {"fixed": 4, "regressed": 2, "unblocked": 2,
             "timeout_eliminated": 2, "net": 2},
        )
        self.assertEqual(
            delta["fixed"], ["a:T1", "a:T2", "a:T3", "b:T6"])
        self.assertEqual(delta["regressed"], ["c:T10", "c:T11"])
        self.assertEqual(delta["unblocked"], ["a:T3", "a:T4"])
        self.assertEqual(delta["timeout_eliminated"], ["b:T6", "b:T7"])
        self.assertEqual(
            delta["top_improved_suites"],
            [{"suite": "a", "fixed": 3}, {"suite": "b", "fixed": 1}],
        )
        self.assertEqual(
            delta["top_regressed_suites"],
            [{"suite": "c", "regressed": 2}],
        )

    def test_compute_facet_deltas_skips_single_run_facets(self):
        store = _fixture_store()
        deltas = apc.compute_facet_deltas(store["runs"])
        self.assertEqual(len(deltas), 1)
        self.assertEqual(
            (deltas[0]["target"], deltas[0]["way"]), ("jvm", "normal"))

    def test_backlog_delta_agrees_with_analyzer(self):
        store = _fixture_store()
        prev = store["runs"][1]["outcomes"]
        latest = store["runs"][2]["outcomes"]
        ours = REM.compute_remediation_delta(prev, latest)
        theirs = apc.compute_facet_delta(
            store["runs"][1], store["runs"][2])
        for key in ("fixed", "regressed", "unblocked",
                    "timeout_eliminated"):
            self.assertEqual(ours[key], theirs[key], key)
        self.assertEqual(ours["counts"], theirs["counts"])
        built = REM.build_remediation_deltas(store["runs"])
        self.assertEqual(len(built), 1)
        self.assertEqual(built[0]["facet"], "jvm/normal")
        self.assertEqual(
            built[0]["top_improved_suites"],
            theirs["top_improved_suites"])

    def test_delta_flows_through_report_summary_markdown_check(self):
        store = _fixture_store()
        # Dynamic expectation: one delta per multi-run facet.
        facets = {(r["target"], r["way"]) for r in store["runs"]
                  if not apc.is_stock_target(r.get("target"))}
        n_multi = sum(
            1 for facet in facets
            if sum(1 for r in store["runs"]
                   if (r["target"], r["way"]) == facet) > 1)
        self.assertGreater(n_multi, 0)
        with tempfile.TemporaryDirectory() as tmp:
            spath = _write(tmp, "store.json", json.dumps(store))
            cpath = _write(tmp, "catalog.json",
                           json.dumps({"tests": []}))
            plain = apc.analyze(spath, None)
            self.assertEqual(plain["facet_deltas"], [])
            self.assertEqual(
                apc.summarize(plain)["facet_deltas"], [])
            report = apc.analyze(spath, None, include_delta=True)
            self.assertEqual(len(report["facet_deltas"]), n_multi)
            summary = apc.summarize(report)
            self.assertEqual(len(summary["facet_deltas"]), n_multi)
            row = next(d for d in summary["facet_deltas"]
                       if (d["target"], d["way"]) == ("jvm", "normal"))
            self.assertEqual(
                (row["fixed"], row["regressed"], row["unblocked"],
                 row["timeout_eliminated"], row["net"]),
                (4, 2, 2, 2, 2))
            self.assertEqual(
                row["top_improved_suites"],
                [{"suite": "a", "fixed": 3},
                 {"suite": "b", "fixed": 1}])
            text = apc.render_markdown(report)
            self.assertIn("## Remediation deltas", text)
            self.assertIn("a (3)", text)
            jpath = str(Path(tmp) / "r.json")
            mpath = str(Path(tmp) / "r.md")
            self.assertEqual(
                apc.main(["--store", spath, "--no-catalog", "--delta",
                          "--json", jpath, "--markdown", mpath]), 0)
            back = json.loads(Path(jpath).read_text(encoding="utf-8"))
            self.assertEqual(len(back["facet_deltas"]), n_multi)
            self.assertIn("## Remediation deltas",
                          Path(mpath).read_text(encoding="utf-8"))

    def test_backlog_carries_delta_section(self):
        with tempfile.TemporaryDirectory() as tmp:
            ts_path = Path(tmp) / "ts.json"
            ts_path.write_text(json.dumps(_fixture_store()),
                               encoding="utf-8")
            backlog = REM.build_backlog(ts_path, PERF_HISTORY)
            (delta,) = [d for d in backlog["remediation_delta"]
                        if d["facet"] == "jvm/normal"]
            self.assertEqual(
                (delta["counts"]["fixed"],
                 delta["counts"]["regressed"],
                 delta["counts"]["unblocked"],
                 delta["counts"]["timeout_eliminated"]),
                (4, 2, 2, 2))
            text = REM.render_markdown(backlog)
            self.assertIn("## Remediation delta (commit-over-commit)",
                          text)
            self.assertIn("jvm/normal", text)


class NegativeTest(unittest.TestCase):
    """Negative (-) leg: corrupt or mismatched inputs fail closed."""

    def test_missing_baseline_refused(self):
        store = _fixture_store()
        store["runs"] = [r for r in store["runs"]
                         if r["target"] != "stock-ghc-oracle"]
        with tempfile.TemporaryDirectory() as tmp:
            spath = _write(tmp, "nostock.json", json.dumps(store))
            with self.assertRaises(apc.StoreError):
                apc.analyze(spath, None, include_delta=True)
            self.assertEqual(
                apc.main(["--store", spath, "--no-catalog", "--delta",
                          "--check"]), 2)
            deltas = REM.build_remediation_deltas(store["runs"])
            self.assertEqual(len(deltas), 1)
            with self.assertRaises(REM.BacklogError):
                REM.build_backlog(Path(spath), PERF_HISTORY)

    def test_mismatched_facet_refused(self):
        store = _fixture_store()
        prev = store["runs"][1]
        other_facet = dict(store["runs"][3])
        with self.assertRaises(apc.StoreError):
            apc.compute_facet_delta(prev, other_facet)
        malformed = dict(prev)
        del malformed["outcomes"]
        with self.assertRaises(apc.StoreError):
            apc.compute_facet_delta(malformed, store["runs"][2])
        with self.assertRaises(apc.StoreError):
            apc.compute_facet_delta("not-a-run", store["runs"][2])

    def test_corrupt_store_refused(self):
        with tempfile.TemporaryDirectory() as tmp:
            bad = _write(tmp, "bad.json", "{not json")
            with self.assertRaises(apc.StoreError):
                apc.analyze(bad, None, include_delta=True)
            self.assertEqual(
                apc.main(["--store", bad, "--no-catalog", "--delta"]), 2)
            store = _fixture_store()
            store["runs"][1]["outcomes"]["a:T1"] = "BOGUS_STATUS"
            bogus = _write(tmp, "bogus.json", json.dumps(store))
            with self.assertRaises(apc.StoreError):
                apc.analyze(bogus, None, include_delta=True)
            with self.assertRaises(REM.BacklogError):
                REM.compute_remediation_delta("nope", {})
                REM.compute_remediation_delta({}, None)


class FabricatedFixRegressionTest(unittest.TestCase):
    """Regression leg: timeout/blocked evaporation is never a fix."""

    def test_timeout_to_skipped_or_blocked_is_no_fix(self):
        prev = {"t:T1": "FAIL:COMPILE_TIMEOUT",
                "t:T2": "FAIL:COMPILE_TIMEOUT",
                "t:T3": "BLOCKED",
                "t:T4": "PASS"}
        latest = {"t:T1": "SKIPPED",
                  "t:T2": "BLOCKED",
                  "t:T3": "SKIPPED",
                  "t:T4": "SKIPPED"}
        delta = REM.compute_remediation_delta(prev, latest)
        self.assertEqual(delta["fixed"], [])
        self.assertEqual(delta["timeout_eliminated"], [])
        self.assertEqual(delta["unblocked"], [])
        self.assertEqual(delta["regressed"], ["t:T4"])
        same = apc.compute_facet_delta(
            _run("p", "c1", "2026-01-01T00:00:00Z", "jvm", "normal",
                 prev),
            _run("l", "c2", "2026-01-02T00:00:00Z", "jvm", "normal",
                 latest))
        self.assertEqual(same["counts"]["timeout_eliminated"], 0)
        self.assertEqual(same["counts"]["fixed"], 0)
        self.assertEqual(same["counts"]["unblocked"], 0)

    def test_one_sided_tests_never_count(self):
        store = _fixture_store()
        delta = apc.compute_facet_delta(
            store["runs"][1], store["runs"][2])
        for key in ("fixed", "regressed", "unblocked",
                    "timeout_eliminated"):
            self.assertNotIn("d:T14", delta[key])
            self.assertNotIn("d:T15", delta[key])

    def test_real_store_delta_has_no_fabricated_fixes(self):
        store = apc.load_store(str(STORE))
        by_run = {r["run_id"]: r for r in store["runs"]}
        for delta in apc.compute_facet_deltas(store["runs"]):
            prev = by_run[delta["prev_run_id"]]["outcomes"]
            latest = by_run[delta["latest_run_id"]]["outcomes"]
            for tid in delta["timeout_eliminated"]:
                self.assertEqual(prev[tid], "FAIL:COMPILE_TIMEOUT", tid)
                self.assertIn(latest[tid], ("PASS", "FAIL"), tid)
            for tid in delta["unblocked"]:
                self.assertEqual(prev[tid], "BLOCKED", tid)
                self.assertIn(latest[tid], ("PASS", "FAIL"), tid)
            for tid in delta["fixed"]:
                self.assertNotEqual(prev[tid], "PASS", tid)
                self.assertEqual(latest[tid], "PASS", tid)
            counts = delta["counts"]
            self.assertEqual(counts["fixed"], len(delta["fixed"]))
            self.assertEqual(counts["net"],
                             counts["fixed"] - counts["regressed"])
            self.assertEqual(
                delta["fixed"], sorted(delta["fixed"]))


if __name__ == "__main__":
    unittest.main()
