# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 ``+`` / ``-`` / regression triad for P3 module-skip triage.

Batch 35 Slot 7B triages ``ts-cluster-o2-module-skipped``: 200
``testsuite/tests/module/*`` tests are stock-PASS (``normal`` way) yet
recorded ``SKIPPED`` on the ``jvm-temurin`` ``O2`` and ``optasm`` facets,
while ``docs/reports/testsuite-pixel-normal.json`` stamps catalog
``fe702fc5`` against the live ``docs/testing/testsuite-catalog.json``
``ff4afa5b``.

Root-cause finding (verified against the real store and catalog, pinned
by the regression leg below): neither the runner nor the classifier
mis-verdicts.  Every one of the 200 tests carries a catalog
``only_ways: [normal]`` binding, so ``SKIPPED`` on ``O2``/``optasm`` is
correct upstream way gating (``way_excluded`` -> ``SKIPPED``, never
``FAIL`` or ``NOT_RUN``), and the catalog delta ``fe702fc5 ->
ff4afa5b`` is strictly additive (60 ``hc``/``em`` runner-input
enrichments plus one ``wl`` scope refinement, zero removals, zero
``g``/``xb`` verdict-oracle changes).  The remediation is therefore
diagnostic, not verdict-changing: ``diagnose_stock_skips`` proves each
skip expected, and ``reconcile-catalog`` re-stamps the store only after
proving the upgrade additive -- stored verdicts are never reclassified,
dropped, or synthesized.

The positive (+) leg pins valid additive reconciles and expected
way-gated triage.  The negative (-) leg pins fail-closed refusal when a
referenced test ID is deleted, when a ``g``/``xb`` verdict oracle
changes, when the baseline sha is unproven, or when inputs are
malformed -- plus honest ``unexpected`` triage for skips the catalog
says should run.  The regression leg pins the exact reported
``fe702fc5 -> ff4afa5b`` + 200-module-``SKIPPED`` signature.
"""

import hashlib
import importlib.util
import json
import tempfile
import unittest
from pathlib import Path

REPO = Path(__file__).resolve().parents[2]
SCRIPTS = REPO / "scripts"
STORE = REPO / "docs" / "reports" / "testsuite-pixel-normal.json"
CATALOG = REPO / "docs" / "testing" / "testsuite-catalog.json"

# Exact pair triaged by this slot: the stamped (ingested-from) revision
# and the live catalog revision.
STORED_SHA = "fe702fc544e9b64d6f72e1c431281509b74bcd660135a73a7cf6fa94ac4b8c70"
LIVE_SHA = "79bf0d49ad826aa7ab5c7e93f922be2de7767c4078342f0501914d94531c9fc2"


def _load(name):
    spec = importlib.util.spec_from_file_location(name, SCRIPTS / (name + ".py"))
    mod = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(mod)
    return mod


tpm = _load("testsuite_pixel_matrix")


def _sha_bytes(raw):
    return hashlib.sha256(raw).hexdigest()


def _write_json(path, obj):
    path = Path(path)
    path.write_text(json.dumps(obj, separators=(",", ":")), encoding="utf-8")
    return path


def _catalog(records):
    return {"schema": 1, "tests": records}


def _old_new_pair(tmp):
    """Synthetic old/new catalogs: additive enrichment only."""
    old = _catalog([
        {"id": "module:T1", "r": "compile", "wl": {"only": ["normal"]}},
        {"id": "s:t", "r": "compile"},
        {"id": "s:xb", "r": "compile", "g": ["expect_broken"]},
    ])
    new = _catalog([
        {"id": "module:T1", "r": "compile", "wl": {"only": ["normal"]}},
        {"id": "s:t", "r": "compile", "hc": "-O2"},
        {"id": "s:xb", "r": "compile", "g": ["expect_broken"]},
        {"id": "s:added", "r": "compile"},
    ])
    old_p = _write_json(Path(tmp) / "old-catalog.json", old)
    new_p = _write_json(Path(tmp) / "new-catalog.json", new)
    return old, new, old_p, new_p


def _store_for(old_sha):
    """Synthetic two-run store stamped with *old_sha*."""
    return {
        "schema": 1,
        "catalog_sha256": old_sha,
        "runs": [
            {"run_id": "stock:oracle:normal", "commit": "stock",
             "timestamp": "2026-01-01T00:00:00Z", "target": "stock-ghc-oracle",
             "way": "normal",
             "outcomes": {"module:T1": "PASS", "s:t": "PASS",
                          "s:xb": "EXPECTED_BROKEN"}},
            {"run_id": "matrix:c1:jvm:O2", "commit": "c1",
             "timestamp": "2026-01-02T00:00:00Z", "target": "jvm",
             "way": "O2",
             "outcomes": {"module:T1": "SKIPPED", "s:t": "PASS",
                          "s:xb": "PASS"},
             "details": {"module:T1": "SKIPPED:WAY_NA only_ways way=O2"}},
        ],
    }


class ReconcilePositiveTest(unittest.TestCase):
    """Positive (+) leg: valid additive upgrades reconcile cleanly."""

    def test_additive_upgrade_restamps_and_preserves_verdicts(self):
        with tempfile.TemporaryDirectory() as tmp:
            old, new, old_p, new_p = _old_new_pair(tmp)
            old_sha = _sha_bytes(old_p.read_bytes())
            new_sha = _sha_bytes(new_p.read_bytes())
            store = _store_for(old_sha)
            before = json.loads(json.dumps(store))
            result = tpm.reconcile_catalog_store(store, old, new, old_sha,
                                                 new_sha)
            self.assertEqual(result["store"]["catalog_sha256"], new_sha)
            self.assertEqual(result["store"]["runs"], before["runs"])
            self.assertEqual(result["report"]["removed"], [])
            self.assertEqual(result["report"]["oracle_changed"], [])
            self.assertEqual(result["report"]["added"], ["s:added"])
            # Input store is never mutated by the re-stamp.
            self.assertEqual(store, before)

    def test_cli_reconcile_catalog_writes_restamped_store(self):
        with tempfile.TemporaryDirectory() as tmp:
            _old, _new, old_p, new_p = _old_new_pair(tmp)
            old_sha = _sha_bytes(old_p.read_bytes())
            new_sha = _sha_bytes(new_p.read_bytes())
            store_p = _write_json(Path(tmp) / "store.json", _store_for(old_sha))
            out_p = Path(tmp) / "restamped.json"
            tpm.main(["reconcile-catalog", "--runs", str(store_p),
                      "--catalog", str(new_p), "--old-catalog", str(old_p),
                      "--out", str(out_p)])
            restamped = json.loads(out_p.read_text(encoding="utf-8"))
            self.assertEqual(restamped["catalog_sha256"], new_sha)
            self.assertEqual(restamped["runs"],
                             json.loads(store_p.read_text(encoding="utf-8"))
                             ["runs"])

    def test_only_normal_skip_diagnosed_expected(self):
        with tempfile.TemporaryDirectory() as tmp:
            old, _new, _old_p, _new_p = _old_new_pair(tmp)
            by_id = {t["id"]: t for t in old["tests"]}
            diag = tpm.diagnose_stock_skips({"module:T1": "PASS"},
                                            {"module:T1": "SKIPPED"},
                                            by_id, "O2")
            self.assertEqual(len(diag["expected"]), 1)
            self.assertEqual(diag["expected"][0]["id"], "module:T1")
            self.assertEqual(diag["expected"][0]["reason"], "only_ways")
            self.assertEqual(diag["unexpected"], [])

    def test_ghci_confined_skip_diagnosed_expected_boundary(self):
        by_id = {"s:g": {"id": "s:g", "r": "ghci_script"}}
        diag = tpm.diagnose_stock_skips({"s:g": "PASS"}, {"s:g": "SKIPPED"},
                                        by_id, "O2")
        self.assertEqual([e["reason"] for e in diag["expected"]],
                         ["ghci-way-only"])
        self.assertEqual(diag["unexpected"], [])


class ReconcileNegativeTest(unittest.TestCase):
    """Negative (-) leg: non-additive or unproven upgrades fail closed."""

    def test_removed_referenced_id_fails_closed(self):
        with tempfile.TemporaryDirectory() as tmp:
            old, new, _old_p, _new_p = _old_new_pair(tmp)
            new["tests"] = [t for t in new["tests"] if t["id"] != "s:t"]
            old_sha, new_sha = "old-sha", "new-sha"
            store = _store_for(old_sha)
            with self.assertRaises(ValueError):
                tpm.reconcile_catalog_store(store, old, new, old_sha, new_sha)
            self.assertEqual(store["catalog_sha256"], old_sha)

    def test_expect_broken_gate_change_fails_closed(self):
        with tempfile.TemporaryDirectory() as tmp:
            old, new, _old_p, _new_p = _old_new_pair(tmp)
            for t in new["tests"]:
                if t["id"] == "s:xb":
                    t["g"] = []
            with self.assertRaises(ValueError):
                tpm.reconcile_catalog_store(_store_for("o"), old, new,
                                            "o", "n")

    def test_structured_expect_broken_change_fails_closed(self):
        with tempfile.TemporaryDirectory() as tmp:
            old, _new, _old_p, _new_p = _old_new_pair(tmp)
            new = json.loads(json.dumps(old))
            for t in new["tests"]:
                if t["id"] == "s:t":
                    t["xb"] = [["T123", ["normal"]]]
            with self.assertRaises(ValueError):
                tpm.reconcile_catalog_store(_store_for("o"), old, new,
                                            "o", "n")

    def test_baseline_sha_mismatch_fails_closed(self):
        with tempfile.TemporaryDirectory() as tmp:
            old, new, _old_p, _new_p = _old_new_pair(tmp)
            with self.assertRaises(ValueError):
                tpm.reconcile_catalog_store(_store_for("wrong-sha"), old,
                                            new, "claimed-old", "n")

    def test_malformed_new_catalog_fails_closed(self):
        with tempfile.TemporaryDirectory() as tmp:
            old, _new, _old_p, _new_p = _old_new_pair(tmp)
            dup = _catalog([{"id": "s:t", "r": "compile"},
                            {"id": "s:t", "r": "compile"}])
            with self.assertRaises(ValueError):
                tpm.reconcile_catalog_store(_store_for("o"), old, dup,
                                            "o", "n")
            with self.assertRaises(ValueError):
                tpm.reconcile_catalog_store(_store_for("o"), old,
                                            {"tests": []}, "o", "n")

    def test_cli_refuses_removal_with_exit(self):
        with tempfile.TemporaryDirectory() as tmp:
            old, new, old_p, new_p = _old_new_pair(tmp)
            new["tests"] = [t for t in new["tests"] if t["id"] != "s:t"]
            _write_json(new_p, new)
            old_sha = _sha_bytes(old_p.read_bytes())
            store_p = _write_json(Path(tmp) / "store.json", _store_for(old_sha))
            with self.assertRaises(SystemExit):
                tpm.main(["reconcile-catalog", "--runs", str(store_p),
                          "--catalog", str(new_p),
                          "--old-catalog", str(old_p),
                          "--out", str(Path(tmp) / "out.json")])

    def test_skip_where_way_applies_is_unexpected(self):
        by_id = {"s:t": {"id": "s:t", "r": "compile"}}
        diag = tpm.diagnose_stock_skips({"s:t": "PASS"}, {"s:t": "SKIPPED"},
                                        by_id, "O2")
        self.assertEqual(diag["expected"], [])
        self.assertEqual([(e["id"], e["reason"]) for e in diag["unexpected"]],
                         [("s:t", "way-applies")])

    def test_unknown_test_id_skip_is_unexpected(self):
        diag = tpm.diagnose_stock_skips({"s:ghost": "PASS"},
                                        {"s:ghost": "SKIPPED"}, {}, "O2")
        self.assertEqual(diag["expected"], [])
        self.assertEqual([(e["id"], e["reason"]) for e in diag["unexpected"]],
                         [("s:ghost", "unknown-test-id")])


class ModuleSkippedRegressionTest(unittest.TestCase):
    """Regression leg: the exact reported ``fe702fc5``/200-skip signature."""

    @classmethod
    def setUpClass(cls):
        cls.store = json.loads(STORE.read_text(encoding="utf-8"))
        cls.catalog = json.loads(CATALOG.read_text(encoding="utf-8"))
        cls.by_id = {t["id"]: t for t in cls.catalog["tests"]}
        # Canonical stock baseline for skip triage: later slots added
        # full (-j8 unlit+cabal) and optasm stock runs, so select the
        # canonical normal oracle run explicitly instead of assuming it
        # is the only stock run in the store.
        stock = [r for r in cls.store["runs"]
                 if r["run_id"] == "runtests:stock-ghc-9.14.1:normal"]
        assert len(stock) == 1
        cls.stock_outcomes = stock[0]["outcomes"]

    def test_pinned_sha_pair_reconciled(self):
        # Batch 36 Slot 7A reconciled the store STORED_SHA -> LIVE_SHA
        # with zero verdict edits; the pair below documents that upgrade.
        self.assertNotEqual(STORED_SHA, LIVE_SHA)
        self.assertEqual(self.store["catalog_sha256"], LIVE_SHA)
        live_sha = _sha_bytes(CATALOG.read_bytes())
        self.assertEqual(live_sha, LIVE_SHA)

    def test_real_o2_module_skips_all_stock_pass_and_all_expected(self):
        o2_runs = [r for r in self.store["runs"]
                   if r["target"] == "jvm-temurin" and r["way"] == "O2"]
        self.assertTrue(o2_runs)
        latest = o2_runs[-1]
        module_skipped = sorted(
            tid for tid, st in latest["outcomes"].items()
            if tid.startswith("module") and st == "SKIPPED")
        self.assertEqual(len(module_skipped), 200)
        for tid in module_skipped:
            self.assertEqual(self.stock_outcomes.get(tid), "PASS",
                             "module skip without stock-PASS baseline: %s"
                             % tid)
        diag = tpm.diagnose_stock_skips(self.stock_outcomes,
                                        latest["outcomes"], self.by_id, "O2")
        module_expected = {e["id"] for e in diag["expected"]
                           if e["id"].startswith("module")}
        module_unexpected = [e for e in diag["unexpected"]
                             if e["id"].startswith("module")]
        self.assertEqual(module_unexpected, [])
        self.assertEqual(module_expected, set(module_skipped))
        reasons = {e["reason"] for e in diag["expected"]
                   if e["id"].startswith("module")}
        self.assertEqual(reasons, {"only_ways"})

    def test_real_optasm_module_skips_all_expected(self):
        optasm_runs = [r for r in self.store["runs"]
                       if r["target"] == "jvm-temurin"
                       and r["way"] == "optasm"]
        self.assertTrue(optasm_runs)
        latest = optasm_runs[-1]
        module_skipped = [tid for tid, st in latest["outcomes"].items()
                          if tid.startswith("module") and st == "SKIPPED"]
        self.assertEqual(len(module_skipped), 200)
        diag = tpm.diagnose_stock_skips(self.stock_outcomes,
                                        latest["outcomes"], self.by_id,
                                        "optasm")
        self.assertEqual([e for e in diag["unexpected"]
                          if e["id"].startswith("module")], [])

    def test_real_store_ids_all_survive_in_live_catalog(self):
        referenced = set()
        for run in self.store["runs"]:
            referenced.update(run["outcomes"])
            referenced.update((run.get("details") or {}))
        missing = sorted(tid for tid in referenced if tid not in self.by_id)
        self.assertEqual(missing, [])


if __name__ == "__main__":
    unittest.main()
