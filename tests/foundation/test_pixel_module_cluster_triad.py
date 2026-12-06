# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 ``+`` / ``-`` / regression triad for the retired
O2/optasm ``module SKIPPED`` pixel clusters
(``ts-cluster-o2-module-skipped``, ``ts-cluster-optasm-module-skipped``:
200 stock-PASS ``module`` tests ``SKIPPED`` on the pre-canonical
``matrix:*:jvm-temurin:O2`` / ``:optasm`` rows).  The clusters stay gone
from the canonical backlog; the canonical ``temurin-jar/opt`` row
evaluates the way-gated suite instead of skipping it (see below).

Defect: ``generate_remediation_backlog._build_testsuite_items`` grouped
every stock-PASS test whose latest JVM facet run is non-PASS into a gap
cluster with no regard for upstream way gating. The whole ``module``
suite carries ``setTestOpts(only_ways(['normal']))`` (upstream
``testsuite/tests/module/all.T``), so all 200 rows are unevaluatable on
``O2``/``optasm`` -- stock GHC run through the upstream driver skips
them identically (verified live: ``module/mod5`` at ``--way O2`` with
stock GHC 9.14 reports the case skipped). The clusters misdirected idle
slots at rows no implementation can ever fix.

Fix (general, zero per-test special-casing, zero new product CLI
flags): Note [Way-gated parity] -- gap accounting skips tests whose
catalog ``wl``/gates exclude the facet way (same semantics as
``testsuite_pixel_matrix.way_excluded``). Exclusion needs positive gate
evidence; unknown test IDs stay counted.

Scope (``INV-TEST-001..004``): no oracle, threshold, normalizer, or
classification is weakened -- the representatives keep their exact
stored verdicts on the canonical rows (stock-stable-ghc ``PASS`` on
normal; temurin-jar ``FAIL`` on normal for all three reps, and the
exact ``PASS`` / ``FAIL`` / ``PASS`` triple on ``temurin-jar/opt``,
where the canonical upstream runner evaluates rather than skips the
suite). The normal-way Backpack cluster follows the canonical
taxonomy (``ts-cluster-normal-backpack-fail`` keeps 135 tests; the
``_fail``-lane Backpack refusal policy stays as pinned by
``test_pixel_backpack_cluster_triad``).

Note [Canonical variant keys]
The pixel store retired the pre-canonical ``matrix:<sha>:<target>:<way>``
run IDs and the ``jvm-temurin`` / ``jvm-graal`` target labels (see
docs/architecture/COMPILER-VARIANTS.md and scripts/compiler_variants.py):
JVM evidence now arrives as ``runtests:<target>:<way>:<sha>`` rows under
the canonical ``temurin-jar`` / ``graal-jar`` / ``stock-stable-ghc``
keys.  Pins below name those canonical rows exactly.
"""

from __future__ import annotations

import importlib.util
import json
import sys
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
SCRIPTS = ROOT / "scripts"
STORE = ROOT / "docs" / "reports" / "testsuite-pixel-normal.json"
CATALOG = ROOT / "docs" / "testing" / "testsuite-catalog.json"
PERF_HISTORY = ROOT / "docs" / "reports" / "perf-history.json"
BACKLOG_JSON = ROOT / "docs" / "reports" / "remediation-backlog.json"


def _load(name):
    spec = importlib.util.spec_from_file_location(
        name, SCRIPTS / (name + ".py")
    )
    mod = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(mod)
    return mod


REM = _load("generate_remediation_backlog")
TPM = _load("testsuite_pixel_matrix")

O2_MODULE_CLUSTERS = (
    "ts-cluster-o2-module-skipped",
    "ts-cluster-optasm-module-skipped",
)
MODULE_REPS = [
    "module:MultiExport",
    "module:T10233",
    "module:T1074",
]

# Canonical rows (See Note [Canonical variant keys]): the optimized
# facet is ``temurin-jar/opt`` -- the canonical runner evaluates the
# way-gated suite there instead of skipping it.
JVM_NORMAL_RUN = "runtests:temurin-jar:normal:9b964fb1c"
JVM_OPT_RUN = "runtests:temurin-jar:opt:8aec8382272a"
STOCK_RUN = "runtests:stock-stable-ghc:normal:9dfeef2bf"


def _run(rid, commit, ts, target, way, outcomes):
    return {
        "run_id": rid,
        "commit": commit,
        "timestamp": ts,
        "target": target,
        "way": way,
        "outcomes": outcomes,
    }


def _synthetic_store():
    stock_outcomes = {
        "m:OnlyNormal": "PASS",
        "m:OmitO2": "PASS",
        "m:GhciOnly": "PASS",
        "m:Free": "PASS",
        "m:Unknown": "PASS",
        "m:NormalSkip": "PASS",
    }
    o2_outcomes = {
        "m:OnlyNormal": "SKIPPED",
        "m:OmitO2": "SKIPPED",
        "m:GhciOnly": "SKIPPED",
        "m:Free": "FAIL:COMPILE",
        "m:Unknown": "SKIPPED",
        "m:NormalSkip": "PASS",
    }
    normal_outcomes = {
        "m:OnlyNormal": "PASS",
        "m:OmitO2": "PASS",
        "m:GhciOnly": "SKIPPED",
        "m:Free": "PASS",
        "m:Unknown": "PASS",
        "m:NormalSkip": "SKIPPED",
    }
    return {
        "schema": 1,
        "runs": [
            _run("stock:s", "s", "2026-01-01T00:00:00Z",
                 "stock-ghc-oracle", "normal", stock_outcomes),
            _run("m:c1:jvm:O2", "c1", "2026-01-02T00:00:00Z",
                 "jvm-temurin", "O2", o2_outcomes),
            _run("m:c1:jvm:normal", "c1", "2026-01-02T00:00:00Z",
                 "jvm-temurin", "normal", normal_outcomes),
        ],
    }


def _synthetic_catalog():
    return {
        "tests": [
            {"id": "m:OnlyNormal", "wl": {"only": ["normal"]}},
            {"id": "m:OmitO2", "wl": {"omit": ["O2"]}},
            {"id": "m:GhciOnly", "r": "ghci_script"},
            {"id": "m:Free", "r": "compile"},
            {"id": "m:NormalSkip", "r": "compile"},
        ]
    }


def _synthetic_perf():
    return {
        "schema_version": 1,
        "snapshots": [
            {
                "id": "wave-1",
                "timestamp": "2026-01-01T00:00:00Z",
                "cells": {"cellA": {"warm_ratio": 1.0}},
                "nofib_summary": {"benchmarks": {"n1": {"ratio": 1.0}}},
            },
            {
                "id": "wave-2",
                "timestamp": "2026-01-02T00:00:00Z",
                "cells": {"cellA": {"warm_ratio": 1.0}},
                "nofib_summary": {"benchmarks": {"n1": {"ratio": 1.0}}},
            },
        ],
    }


def _cluster_ids(backlog):
    return {it["id"] for it in backlog["items"] if it["kind"] == "cluster"}


class RegressionTest(unittest.TestCase):
    """The exact reported false clusters are gone; oracles untouched."""

    @classmethod
    def setUpClass(cls):
        cls.store = json.loads(STORE.read_text(encoding="utf-8"))
        cls.runs = {r["run_id"]: r for r in cls.store["runs"]}

    def test_o2_optasm_module_skipped_clusters_gone(self):
        backlog = REM.build_backlog(STORE, PERF_HISTORY)
        ids = _cluster_ids(backlog)
        for cid in O2_MODULE_CLUSTERS:
            self.assertNotIn(cid, ids)

    def test_stored_pixel_verdicts_untouched(self):
        stock = self.runs[STOCK_RUN]["outcomes"]
        opt = self.runs[JVM_OPT_RUN]["outcomes"]
        for tid in MODULE_REPS:
            self.assertEqual(stock.get(tid), "PASS")
        # Canonical runner evaluates the way-gated suite on the
        # optimized facet instead of skipping it: exact stored triple.
        # (See Note [Canonical variant keys].)
        self.assertEqual(opt.get("module:MultiExport"), "PASS")
        self.assertEqual(opt.get("module:T10233"), "FAIL")
        self.assertEqual(opt.get("module:T1074"), "PASS")

    def test_normal_way_module_rows_still_evaluate(self):
        normal = self.runs[JVM_NORMAL_RUN]["outcomes"]
        # Evaluated and failing on the normal facet (members of the
        # live ``ts-cluster-normal-module-fail`` cluster), never
        # skipped or blocked.
        self.assertEqual(normal.get("module:MultiExport"), "FAIL")
        self.assertEqual(normal.get("module:T10233"), "FAIL")
        self.assertEqual(normal.get("module:T1074"), "FAIL")
        backlog = REM.build_backlog(STORE, PERF_HISTORY)
        ids = _cluster_ids(backlog)
        self.assertIn("ts-cluster-normal-backpack-fail", ids)
        kept = next(
            it for it in backlog["items"]
            if it["id"] == "ts-cluster-normal-backpack-fail"
        )
        self.assertEqual(kept["evidence"]["affected_count"], 135)

    def test_committed_backlog_matches_fresh_build(self):
        committed = BACKLOG_JSON.read_text(encoding="utf-8")
        fresh = REM.build_backlog(STORE, PERF_HISTORY)
        self.assertEqual(REM.render_json(fresh), committed)


class PositiveTest(unittest.TestCase):
    """General gate behavior on synthetic fixtures plus real catalog."""

    def setUp(self):
        self.tmp = tempfile.TemporaryDirectory()
        self.ts_path = Path(self.tmp.name) / "ts.json"
        self.perf_path = Path(self.tmp.name) / "perf.json"
        self.cat_path = Path(self.tmp.name) / "catalog.json"
        self.ts_path.write_text(
            json.dumps(_synthetic_store()), encoding="utf-8"
        )
        self.perf_path.write_text(
            json.dumps(_synthetic_perf()), encoding="utf-8"
        )
        self.cat_path.write_text(
            json.dumps(_synthetic_catalog()), encoding="utf-8"
        )
        self.backlog = REM.build_backlog(
            self.ts_path, self.perf_path, self.cat_path
        )

    def tearDown(self):
        self.tmp.cleanup()

    def _o2_members(self, subdir, status):
        cid = "ts-cluster-o2-%s-%s" % (
            subdir, status.replace(":", "-").lower()
        )
        for it in self.backlog["items"]:
            if it["id"] == cid:
                return it["evidence"]
        return None

    def test_only_omit_ghci_gated_skips_excluded_on_o2(self):
        by_id = {t["id"]: t for t in _synthetic_catalog()["tests"]}
        self.assertEqual(
            REM._way_excluded_for_facet(by_id["m:OnlyNormal"], "O2"),
            (True, "only_ways"),
        )
        self.assertEqual(
            REM._way_excluded_for_facet(by_id["m:OmitO2"], "O2"),
            (True, "omit_ways"),
        )
        self.assertEqual(
            REM._way_excluded_for_facet(by_id["m:GhciOnly"], "O2"),
            (True, "ghci-way-only"),
        )
        ev = self._o2_members("m", "SKIPPED")
        self.assertIsNotNone(ev)
        self.assertEqual(ev["sample_tests"], ["m:Unknown"])

    def test_ungated_o2_failures_still_cluster(self):
        ev = self._o2_members("m", "FAIL:COMPILE")
        self.assertIsNotNone(ev)
        self.assertEqual(ev["affected_count"], 1)

    def test_same_way_skip_still_clusters(self):
        normal_skipped = [
            it for it in self.backlog["items"]
            if it["kind"] == "cluster"
            and it["id"] == "ts-cluster-normal-m-skipped"
        ]
        self.assertEqual(len(normal_skipped), 1)
        self.assertEqual(
            normal_skipped[0]["evidence"]["sample_tests"],
            ["m:NormalSkip"],
        )

    def test_agrees_with_canonical_gate_over_full_catalog(self):
        catalog = json.loads(CATALOG.read_text(encoding="utf-8"))
        mismatches = []
        for entry in catalog["tests"]:
            for way in ("normal", "optasm", "O2"):
                mine = REM._way_excluded_for_facet(entry, way)
                theirs = TPM.way_excluded(entry, way)
                if mine != theirs:
                    mismatches.append((entry["id"], way, mine, theirs))
        self.assertEqual(mismatches, [])

    def test_all_real_module_entries_excluded_on_o2(self):
        catalog = json.loads(CATALOG.read_text(encoding="utf-8"))
        modules = [t for t in catalog["tests"]
                   if str(t.get("id", "")).startswith("module:")]
        self.assertGreater(len(modules), 100)
        for entry in modules:
            excluded, _ = REM._way_excluded_for_facet(entry, "O2")
            self.assertTrue(excluded, entry["id"])


class NegativeTest(unittest.TestCase):
    """Refusals and fail-closed visibility."""

    def setUp(self):
        self.tmp = tempfile.TemporaryDirectory()
        self.ts_path = Path(self.tmp.name) / "ts.json"
        self.perf_path = Path(self.tmp.name) / "perf.json"
        self.ts_path.write_text(
            json.dumps(_synthetic_store()), encoding="utf-8"
        )
        self.perf_path.write_text(
            json.dumps(_synthetic_perf()), encoding="utf-8"
        )

    def tearDown(self):
        self.tmp.cleanup()

    def _write(self, name, payload):
        path = Path(self.tmp.name) / name
        path.write_text(payload, encoding="utf-8")
        return path

    def test_missing_catalog_fails_closed(self):
        with self.assertRaises(REM.BacklogError):
            REM.build_backlog(
                self.ts_path, self.perf_path,
                Path(self.tmp.name) / "absent-catalog.json",
            )

    def test_corrupt_catalog_fails_closed(self):
        bad = self._write("bad-catalog.json", "{not json")
        with self.assertRaises(REM.BacklogError):
            REM.build_backlog(self.ts_path, self.perf_path, bad)
        wrong = self._write("wrong-catalog.json", json.dumps({"x": 1}))
        with self.assertRaises(REM.BacklogError):
            REM.build_backlog(self.ts_path, self.perf_path, wrong)

    def test_unknown_test_ids_stay_counted(self):
        cat = self._write(
            "catalog.json", json.dumps(_synthetic_catalog())
        )
        backlog = REM.build_backlog(self.ts_path, self.perf_path, cat)
        o2_skipped = [
            it for it in backlog["items"]
            if it["kind"] == "cluster"
            and it["id"] == "ts-cluster-o2-m-skipped"
        ]
        self.assertEqual(len(o2_skipped), 1)
        self.assertEqual(
            o2_skipped[0]["evidence"]["sample_tests"], ["m:Unknown"]
        )

    def test_malformed_gate_shapes_fail_closed_visible(self):
        for rec in (
            {"id": "m:X", "wl": "only_ways"},
            {"id": "m:X", "wl": {"only": "normal"}},
            {"id": "m:X", "wl": {"omit": "O2"}},
            {"id": "m:X", "r": ["compile"], "g": "req_interp"},
            "not-a-dict",
            None,
        ):
            excluded, _ = REM._way_excluded_for_facet(rec, "O2")
            self.assertFalse(excluded, rec)


if __name__ == "__main__":
    unittest.main()
