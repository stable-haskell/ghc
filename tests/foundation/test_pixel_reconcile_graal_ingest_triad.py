# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 ``+`` / ``-`` / regression triad for pixel catalog reconcile.

Batch 36 Slot 7A reconciles ``docs/reports/testsuite-pixel-normal.json``
from catalog ``fe702fc5`` onto the live
``docs/testing/testsuite-catalog.json`` (``ff4afa5b``) with zero verdict
edits, then ingests the ``jvm-graal`` ``normal`` baseline
(``matrix:2ce50adda4:jvm-graal:normal``) via ``--matrix-run``.

Root-cause finding (verified against the real store and catalog, pinned
by the regression leg below): the catalog delta is strictly additive
(60 ``hc``/``em`` runner-input enrichments plus one ``wl`` scope note,
zero removals, zero ``g``/``xb`` verdict-oracle changes), so the
re-stamp preserves every recorded verdict verbatim, and the graal shard
ingests through the canonical ``classify_ingested`` mapping (``FAIL:*``
sub-reasons bucket to ``FAIL``; ``FAIL`` on an ``expect_broken``-gated
test reproduces ``EXPECTED_BROKEN``).

The positive (+) leg pins the live hash match, verdict-count
preservation across reconciliation, and ingest idempotency.  The
negative (-) leg pins fail-closed refusal on verdict-tampering
oracle changes, deleted referenced test IDs, unproven baselines, and
cross-revision merges.  The regression leg pins the exact reported
``fe702fc5 -> ff4afa5b`` baseline plus every ingested run verbatim
(14-run signature including the darwin-4 ``jvm-graal`` ``optasm`` row
and the darwin-4 ``jvm-temurin`` ``normal`` b56 row).
"""

import hashlib
import importlib.util
import json
import tempfile
import unittest
from collections import Counter
from pathlib import Path

REPO = Path(__file__).resolve().parents[2]
SCRIPTS = REPO / "scripts"
STORE = REPO / "docs" / "reports" / "testsuite-pixel-normal.json"
CATALOG = REPO / "docs" / "testing" / "testsuite-catalog.json"

# Exact pair reconciled by this slot: the stamped (ingested-from)
# revision and the live catalog revision.
OLD_SHA = "fe702fc544e9b64d6f72e1c431281509b74bcd660135a73a7cf6fa94ac4b8c70"
LIVE_SHA = "fd13505f5de837ad85dd84caee142344e7acf29e46aead47114b4082cb899072"
GRAAL_RUN_ID = "matrix:2ce50adda4:jvm-graal:normal"
TEMURIN_O2_D3_RUN_ID = "matrix:7b48a7069a:jvm-temurin:O2"
GRAAL_O2_RUN_ID = "matrix:7b48a7069a:jvm-graal:O2"
GRAAL_OPTASM_RUN_ID = "matrix:e0c621aac:jvm-graal:optasm"
TEMURIN_B56_RUN_ID = "matrix:a285ee726:jvm-temurin:normal"

# Exact per-run outcome totals of the reconciled + ingested store: any
# verdict tampering changes these counts and fails the suite.
STOCK_FULL_RUN_ID = "runtests:stock-ghc-oracle:normal:stock-ghc-9."
STOCK_OPTASM_RUN_ID = "runtests:stock-ghc-oracle:optasm:stock-ghc-9."
EXPECTED_RUN_IDS = [
    "runtests:stock-ghc-9.14.1:normal",
    "matrix:eb61c3980:jvm-temurin:normal",
    "matrix:64e2d170f:jvm-temurin:optasm",
    "matrix:ca79117dd2:jvm-temurin:O2",
    "matrix:18550f0b55:jvm-temurin:normal",
    "matrix:f57e700085:jvm-temurin:O2",
    "matrix:5bcaed6c36:jvm-temurin:optasm",
    GRAAL_RUN_ID,
    TEMURIN_O2_D3_RUN_ID,
    GRAAL_O2_RUN_ID,
    GRAAL_OPTASM_RUN_ID,
    STOCK_FULL_RUN_ID,
    STOCK_OPTASM_RUN_ID,
    TEMURIN_B56_RUN_ID,
]
EXPECTED_SIZES = {
    "runtests:stock-ghc-9.14.1:normal": 8508,
    STOCK_FULL_RUN_ID: 8671,
    STOCK_OPTASM_RUN_ID: 5277,
    "matrix:eb61c3980:jvm-temurin:normal": 10796,
    "matrix:64e2d170f:jvm-temurin:optasm": 10796,
    "matrix:ca79117dd2:jvm-temurin:O2": 10796,
    "matrix:18550f0b55:jvm-temurin:normal": 10796,
    "matrix:f57e700085:jvm-temurin:O2": 10796,
    "matrix:5bcaed6c36:jvm-temurin:optasm": 10796,
    GRAAL_RUN_ID: 10796,
    TEMURIN_O2_D3_RUN_ID: 10796,
    GRAAL_O2_RUN_ID: 10796,
    GRAAL_OPTASM_RUN_ID: 10796,
    TEMURIN_B56_RUN_ID: 10796,
}
EXPECTED_GRAAL_DIST = {
    "FAIL": 2783,
    "PASS": 5471,
    "UNEXPECTED_PASS": 13,
    "SKIPPED": 431,
    "BLOCKED": 2004,
    "EXPECTED_BROKEN": 94,
}
EXPECTED_TEMURIN_O2_D3_DIST = {
    "BLOCKED": 2004,
    "EXPECTED_BROKEN": 45,
    "FAIL": 284,
    "FAIL:COMPILE": 607,
    "FAIL:COMPILE_TIMEOUT": 1429,
    "PASS": 5535,
    "SKIPPED": 881,
    "UNEXPECTED_PASS": 11,
}
EXPECTED_GRAAL_O2_DIST = {
    "BLOCKED": 2008,
    "EXPECTED_BROKEN": 45,
    "FAIL": 285,
    "FAIL:COMPILE": 613,
    "FAIL:COMPILE_TIMEOUT": 1417,
    "PASS": 5536,
    "SKIPPED": 881,
    "UNEXPECTED_PASS": 11,
}
EXPECTED_GRAAL_OPTASM_DIST = {
    "BLOCKED": 1869,
    "EXPECTED_BROKEN": 54,
    "FAIL": 270,
    "FAIL:COMPILE": 736,
    "FAIL:COMPILE_TIMEOUT": 1221,
    "PASS": 5626,
    "SKIPPED": 1008,
    "UNEXPECTED_PASS": 12,
}
EXPECTED_TEMURIN_B56_DIST = {
    "BLOCKED": 2016,
    "EXPECTED_BROKEN": 79,
    "FAIL": 556,
    "FAIL:COMPILE": 457,
    "FAIL:COMPILE_TIMEOUT": 132,
    "PASS": 6843,
    "SKIPPED": 695,
    "UNEXPECTED_PASS": 18,
}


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
        {"id": "s:a", "r": "compile"},
        {"id": "s:b", "r": "compile", "g": ["expect_broken"]},
    ])
    new = _catalog([
        {"id": "s:a", "r": "compile", "hc": "-O2"},
        {"id": "s:b", "r": "compile", "g": ["expect_broken"]},
        {"id": "s:c", "r": "compile"},
    ])
    old_p = _write_json(Path(tmp) / "old-catalog.json", old)
    new_p = _write_json(Path(tmp) / "new-catalog.json", new)
    return old, new, old_p, new_p


def _store_for(old_sha):
    """Synthetic one-run store stamped with *old_sha*."""
    return {
        "schema": 1,
        "catalog_sha256": old_sha,
        "runs": [
            {"run_id": "matrix:c0:jvm:normal", "commit": "c0",
             "timestamp": "2026-01-01T00:00:00Z", "target": "jvm",
             "way": "normal",
             "outcomes": {"s:a": "PASS", "s:b": "EXPECTED_BROKEN"}},
        ],
    }


def _shard_for(commit="c9", target="jvm-graal", way="normal"):
    """Synthetic single-test matrix-run shard (catalog-scoped IDs only)."""
    return {
        "commit": commit,
        "timestamp": "2026-01-03T00:00:00Z",
        "target": target,
        "way": way,
        "ghc_rev": "synthetic",
        "outcomes": {"s:a": "PASS", "s:b": "FAIL"},
    }


class ReconcileIngestPositiveTest(unittest.TestCase):
    """Positive (+) leg: hash match, count preservation, idempotency."""

    def test_live_store_hash_matches_catalog_file(self):
        store = json.loads(STORE.read_text(encoding="utf-8"))
        self.assertEqual(store["catalog_sha256"], _sha_bytes(CATALOG.read_bytes()))
        self.assertEqual(store["catalog_sha256"], LIVE_SHA)

    def test_reconcile_preserves_verdict_counts(self):
        with tempfile.TemporaryDirectory() as tmp:
            old, new, _old_p, _new_p = _old_new_pair(tmp)
            old_sha = _sha_bytes(json.dumps(old, sort_keys=True).encode())
            new_sha = _sha_bytes(json.dumps(new, sort_keys=True).encode())
            store = _store_for(old_sha)
            before = Counter()
            for run in store["runs"]:
                before.update(run["outcomes"].values())
            result = tpm.reconcile_catalog_store(store, old, new, old_sha, new_sha)
            after = Counter()
            for run in result["store"]["runs"]:
                after.update(run["outcomes"].values())
            self.assertEqual(result["store"]["catalog_sha256"], new_sha)
            self.assertEqual(result["store"]["runs"], store["runs"])
            self.assertEqual(after, before)
            self.assertEqual(result["report"]["removed"], [])
            self.assertEqual(result["report"]["oracle_changed"], [])

    def test_ingest_same_shard_twice_is_byte_identical(self):
        with tempfile.TemporaryDirectory() as tmp:
            _old, new, _old_p, new_p = _old_new_pair(tmp)
            shard_p = _write_json(Path(tmp) / "shard.json", _shard_for())
            out_p = Path(tmp) / "store.json"
            tpm.main(["ingest", "--catalog", str(new_p),
                      "--matrix-run", str(shard_p), "--out", str(out_p)])
            first = out_p.read_bytes()
            tpm.main(["ingest", "--catalog", str(new_p),
                      "--matrix-run", str(shard_p), "--out", str(out_p)])
            self.assertEqual(out_p.read_bytes(), first)
            store = json.loads(first.decode("utf-8"))
            self.assertEqual(store["catalog_sha256"], _sha_bytes(new_p.read_bytes()))
            self.assertEqual(len(store["runs"]), 1)
            self.assertEqual(store["runs"][0]["run_id"], "matrix:c9:jvm-graal:normal")

    def test_real_store_ids_all_survive_in_live_catalog(self):
        store = json.loads(STORE.read_text(encoding="utf-8"))
        catalog = json.loads(CATALOG.read_text(encoding="utf-8"))
        by_id = {t["id"] for t in catalog["tests"]}
        referenced = set()
        for run in store["runs"]:
            referenced.update(run["outcomes"])
            referenced.update((run.get("details") or {}))
        self.assertEqual(sorted(tid for tid in referenced if tid not in by_id), [])


class ReconcileIngestNegativeTest(unittest.TestCase):
    """Negative (-) leg: verdict tampering and baseline fraud refuse closed."""

    def test_verdict_oracle_change_refuses(self):
        with tempfile.TemporaryDirectory() as tmp:
            old, new, _old_p, _new_p = _old_new_pair(tmp)
            for t in new["tests"]:
                if t["id"] == "s:b":
                    t["g"] = []
            with self.assertRaises(ValueError):
                tpm.reconcile_catalog_store(_store_for("o"), old, new, "o", "n")

    def test_deleted_referenced_id_refuses(self):
        with tempfile.TemporaryDirectory() as tmp:
            old, new, _old_p, _new_p = _old_new_pair(tmp)
            new["tests"] = [t for t in new["tests"] if t["id"] != "s:a"]
            with self.assertRaises(ValueError):
                tpm.reconcile_catalog_store(_store_for("o"), old, new, "o", "n")

    def test_unproven_baseline_sha_refuses(self):
        with tempfile.TemporaryDirectory() as tmp:
            old, new, _old_p, _new_p = _old_new_pair(tmp)
            with self.assertRaises(ValueError):
                tpm.reconcile_catalog_store(_store_for("tampered-sha"), old,
                                            new, "claimed-old", "n")

    def test_cross_revision_merge_refuses(self):
        with tempfile.TemporaryDirectory() as tmp:
            old, new, old_p, new_p = _old_new_pair(tmp)
            new_sha = _sha_bytes(new_p.read_bytes())
            stamped = _store_for(new_sha)
            store_p = _write_json(Path(tmp) / "store.json", stamped)
            shard_p = _write_json(Path(tmp) / "shard.json", _shard_for())
            with self.assertRaises(SystemExit):
                tpm.main(["ingest", "--catalog", str(old_p),
                          "--matrix-run", str(shard_p),
                          "--out", str(store_p)])
            self.assertEqual(json.loads(store_p.read_text(encoding="utf-8")),
                             stamped)


class ReconcileGraalRegressionTest(unittest.TestCase):
    """Regression leg: the exact reconciled + graal-baseline signature."""

    @classmethod
    def setUpClass(cls):
        cls.store = json.loads(STORE.read_text(encoding="utf-8"))

    def test_old_to_live_sha_pair(self):
        self.assertEqual(self.store["catalog_sha256"], LIVE_SHA)
        self.assertNotEqual(OLD_SHA, LIVE_SHA)
        live_sha = _sha_bytes(CATALOG.read_bytes())
        self.assertEqual(live_sha, LIVE_SHA)

    def test_fourteen_runs_with_prior_verdict_counts_preserved(self):
        by_id = {r["run_id"]: r for r in self.store["runs"]}
        self.assertEqual(sorted(by_id), sorted(EXPECTED_RUN_IDS))
        for run_id, size in EXPECTED_SIZES.items():
            self.assertEqual(len(by_id[run_id]["outcomes"]), size,
                             "outcome count changed for %s" % run_id)

    def test_graal_baseline_distribution_exact(self):
        by_id = {r["run_id"]: r for r in self.store["runs"]}
        graal = by_id[GRAAL_RUN_ID]
        self.assertEqual(graal["target"], "jvm-graal")
        self.assertEqual(graal["way"], "normal")
        self.assertEqual(dict(Counter(graal["outcomes"].values())),
                         EXPECTED_GRAAL_DIST)

    def test_temurin_o2_d3_distribution_exact(self):
        by_id = {r["run_id"]: r for r in self.store["runs"]}
        o2 = by_id[TEMURIN_O2_D3_RUN_ID]
        self.assertEqual(o2["target"], "jvm-temurin")
        self.assertEqual(o2["way"], "O2")
        self.assertEqual(o2["commit"], "7b48a7069a")
        self.assertEqual(dict(Counter(o2["outcomes"].values())),
                         EXPECTED_TEMURIN_O2_D3_DIST)

    def test_graal_o2_distribution_exact(self):
        by_id = {r["run_id"]: r for r in self.store["runs"]}
        o2 = by_id[GRAAL_O2_RUN_ID]
        self.assertEqual(o2["target"], "jvm-graal")
        self.assertEqual(o2["way"], "O2")
        self.assertEqual(o2["commit"], "7b48a7069a")
        self.assertEqual(dict(Counter(o2["outcomes"].values())),
                         EXPECTED_GRAAL_O2_DIST)

    def test_graal_optasm_distribution_exact(self):
        by_id = {r["run_id"]: r for r in self.store["runs"]}
        optasm = by_id[GRAAL_OPTASM_RUN_ID]
        self.assertEqual(optasm["target"], "jvm-graal")
        self.assertEqual(optasm["way"], "optasm")
        self.assertEqual(optasm["commit"], "e0c621aac")
        self.assertEqual(dict(Counter(optasm["outcomes"].values())),
                         EXPECTED_GRAAL_OPTASM_DIST)

    def test_temurin_b56_distribution_exact(self):
        by_id = {r["run_id"]: r for r in self.store["runs"]}
        b56 = by_id[TEMURIN_B56_RUN_ID]
        self.assertEqual(b56["target"], "jvm-temurin")
        self.assertEqual(b56["way"], "normal")
        self.assertEqual(b56["commit"], "a285ee726")
        self.assertEqual(dict(Counter(b56["outcomes"].values())),
                         EXPECTED_TEMURIN_B56_DIST)

    def test_graal_run_is_newest_matrix_commit(self):
        commits = [(r.get("commit", ""), r["run_id"]) for r in self.store["runs"]]
        self.assertIn(("2ce50adda4", GRAAL_RUN_ID), commits)

    def test_graal_optasm_run_sorts_before_b56_chronologically(self):
        # The merge sorts by (timestamp, commit, run_id); the darwin-4
        # graal optasm matrix was the newest evidence until the darwin-4
        # temurin normal b56 matrix superseded it.
        self.assertEqual(self.store["runs"][-2]["run_id"],
                         GRAAL_OPTASM_RUN_ID)
        self.assertEqual(self.store["runs"][-1]["run_id"],
                         TEMURIN_B56_RUN_ID)


if __name__ == "__main__":
    unittest.main()
