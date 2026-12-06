# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 ``+`` / ``-`` / regression triad for pixel catalog reconcile.

The live ``docs/reports/testsuite-pixel-normal.json`` is a 53-run
``runtests:*`` store stamped at catalog ``d0d616d8`` (10,820 tests):
every JVM row uses a canonical target key (``temurin-jar`` /
``graal-jar`` / ``stock-stable-ghc`` / ``stock``; See Note [Canonical
variant keys]) and the coarse upstream verdict vocabulary (``FAIL`` /
``PASS`` / ``EXPECTED_BROKEN`` / ``UNEXPECTED_PASS``).  The retired
pre-canonical ``matrix:<sha>:jvm-temurin:jvm-graal`` rows the earlier
``fe702fc5 -> ff4afa5b`` reconcile pinned are gone; the reconcile
machinery below is unchanged (additive catalog deltas re-stamp with
zero verdict edits, shards ingest verbatim and idempotently).

The positive (+) leg pins the live hash match, verdict-count
preservation across reconciliation, and ingest idempotency.  The
negative (-) leg pins fail-closed refusal on verdict-tampering
oracle changes, deleted referenced test IDs, unproven baselines, and
cross-revision merges.  The regression leg pins the exact live
canonical signature: catalog SHA, all 53 run IDs and outcome sizes,
and the full distributions of the canonical ``graal-jar`` /
``temurin-jar`` rows.
"""

# Note [Canonical variant keys]
# The pixel store retired the pre-canonical ``matrix:<sha>:<target>:<way>``
# run IDs and the ``jvm-temurin`` / ``jvm-graal`` target labels (see
# docs/architecture/COMPILER-VARIANTS.md and scripts/compiler_variants.py):
# JVM evidence now arrives as ``runtests:<target>:<way>:<sha>`` rows under
# the canonical ``temurin-jar`` / ``graal-jar`` / ``stock-stable-ghc``
# keys.  Pins below name those canonical rows exactly.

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

# Live catalog revision and canonical JVM rows
# (See Note [Canonical variant keys]).
LIVE_SHA = "d0d616d814ba7dfecef6d15d56845f621eea9b019e4bff58a01c93e52026a72a"
GRAAL_RUN_ID = "runtests:graal-jar:normal:8aec8382272a"
TEMURIN_RUN_ID = "runtests:temurin-jar:normal:9b964fb1c"
TEMURIN_OPT_RUN_ID = "runtests:temurin-jar:opt:8aec8382272a"

# Exact live store signature (53 canonical ``runtests:*`` rows): any
# verdict tampering, dropped row, or size change fails the suite.
EXPECTED_RUN_IDS = [
    "runtests:stock-ghc-9.14.1:normal",
    "runtests:stock-ghc-oracle:normal:stock-ghc-9.",
    "runtests:stock-ghc-oracle:optasm:stock-ghc-9.",
    "runtests:stock-stable-ghc:normal:3344562e1",
    "runtests:stock-stable-ghc:optasm:8291ca64c",
    "runtests:stock-stable-ghc:threaded1:86c8840f6",
    "runtests:stock-stable-ghc:ghci:779f7f201",
    "runtests:stock-stable-ghc:threaded2:779f7f201",
    "runtests:stock-stable-ghc:ghci-opt:0857674f2",
    "runtests:temurin-jar:normal:7d09fba6d",
    "runtests:graal-jar:normal:7d09fba6d",
    "runtests:temurin-jar:opt:9647e6f53",
    "runtests:graal-jar:opt:172ec458d",
    "runtests:graal-jar:O2:321cbd244",
    "runtests:stock:O2:stock-ghc-9.14.1",
    "runtests:stock:optasm:stock-ghc-9.14.1",
    "runtests:stock:normal:stock-ghc-9.",
    "runtests:stock:normal:beb27862965e",
    "runtests:stock:optasm:ee3d3fb78",
    "runtests:stock:threaded1:79e097b48",
    "runtests:stock:threaded2:b2dbb9770",
    "runtests:stock:ghci:fbfd1c1c4",
    "runtests:stock:ghci-opt:035b53ec3",
    "runtests:stock-stable-ghc:normal:a67784a40",
    "runtests:stock-stable-ghc:threaded1:5a41bfe24",
    "runtests:stock-stable-ghc:optasm:865aa0f49",
    "runtests:stock-stable-ghc:ghci:5dcc81258",
    "runtests:stock-stable-ghc:ghci-opt:5dcc81258",
    "runtests:stock-stable-ghc:threaded2:501036873",
    "runtests:stock:normal:04ebbc3e0",
    "runtests:stock:optasm:04ebbc3e0",
    "runtests:stock:threaded1:04ebbc3e0",
    "runtests:stock:threaded2:04ebbc3e0",
    "runtests:stock:ghci:04ebbc3e0",
    "runtests:stock:ghci-opt:04ebbc3e0",
    "runtests:stock-stable-ghc:normal:07b5fd4f9",
    "runtests:stock-stable-ghc:optasm:07b5fd4f9",
    TEMURIN_RUN_ID,
    "runtests:stock:normal:64daecef3",
    "runtests:stock:optasm:64daecef3",
    "runtests:temurin-jar:opt:64daecef3",
    TEMURIN_OPT_RUN_ID,
    GRAAL_RUN_ID,
    "runtests:stock:normal:4a4557d83",
    "runtests:stock:optasm:4a4557d83",
    "runtests:stock-stable-ghc:normal:4a4557d83",
    "runtests:stock-stable-ghc:optasm:12a5cc2a6",
    "runtests:stock-stable-ghc:normal:9dfeef2bf",
    "runtests:stock-stable-ghc:optasm:f15f85748",
    "runtests:stock-stable-ghc:ghci:f15f85748",
    "runtests:stock-stable-ghc:threaded1:f15f85748",
    "runtests:stock-stable-ghc:threaded2:f15f85748",
    "runtests:stock-stable-ghc:ghci-opt:f15f85748",
]
EXPECTED_SIZES = {
    "runtests:stock-ghc-9.14.1:normal": 8508,
    "runtests:stock-ghc-oracle:normal:stock-ghc-9.": 8671,
    "runtests:stock-ghc-oracle:optasm:stock-ghc-9.": 5277,
    "runtests:stock-stable-ghc:normal:3344562e1": 8544,
    "runtests:stock-stable-ghc:optasm:8291ca64c": 5242,
    "runtests:stock-stable-ghc:threaded1:86c8840f6": 1887,
    "runtests:stock-stable-ghc:ghci:779f7f201": 2445,
    "runtests:stock-stable-ghc:threaded2:779f7f201": 1862,
    "runtests:stock-stable-ghc:ghci-opt:0857674f2": 2367,
    "runtests:temurin-jar:normal:7d09fba6d": 7186,
    "runtests:graal-jar:normal:7d09fba6d": 7186,
    "runtests:temurin-jar:opt:9647e6f53": 7186,
    "runtests:graal-jar:opt:172ec458d": 7186,
    "runtests:graal-jar:O2:321cbd244": 7186,
    "runtests:stock:O2:stock-ghc-9.14.1": 8536,
    "runtests:stock:optasm:stock-ghc-9.14.1": 5234,
    "runtests:stock:normal:stock-ghc-9.": 8676,
    "runtests:stock:normal:beb27862965e": 8676,
    "runtests:stock:optasm:ee3d3fb78": 5280,
    "runtests:stock:threaded1:79e097b48": 1874,
    "runtests:stock:threaded2:b2dbb9770": 1865,
    "runtests:stock:ghci:fbfd1c1c4": 2445,
    "runtests:stock:ghci-opt:035b53ec3": 2379,
    "runtests:stock-stable-ghc:normal:a67784a40": 8538,
    "runtests:stock-stable-ghc:threaded1:5a41bfe24": 1881,
    "runtests:stock-stable-ghc:optasm:865aa0f49": 5236,
    "runtests:stock-stable-ghc:ghci:5dcc81258": 2443,
    "runtests:stock-stable-ghc:ghci-opt:5dcc81258": 2376,
    "runtests:stock-stable-ghc:threaded2:501036873": 1871,
    "runtests:stock:normal:04ebbc3e0": 8618,
    "runtests:stock:optasm:04ebbc3e0": 5284,
    "runtests:stock:threaded1:04ebbc3e0": 1917,
    "runtests:stock:threaded2:04ebbc3e0": 1909,
    "runtests:stock:ghci:04ebbc3e0": 2481,
    "runtests:stock:ghci-opt:04ebbc3e0": 2414,
    "runtests:stock-stable-ghc:normal:07b5fd4f9": 8505,
    "runtests:stock-stable-ghc:optasm:07b5fd4f9": 5209,
    TEMURIN_RUN_ID: 7323,
    "runtests:stock:normal:64daecef3": 8582,
    "runtests:stock:optasm:64daecef3": 5254,
    "runtests:temurin-jar:opt:64daecef3": 7496,
    TEMURIN_OPT_RUN_ID: 7815,
    GRAAL_RUN_ID: 7816,
    "runtests:stock:normal:4a4557d83": 8866,
    "runtests:stock:optasm:4a4557d83": 5534,
    "runtests:stock-stable-ghc:normal:4a4557d83": 8789,
    "runtests:stock-stable-ghc:optasm:12a5cc2a6": 5573,
    "runtests:stock-stable-ghc:normal:9dfeef2bf": 8804,
    "runtests:stock-stable-ghc:optasm:f15f85748": 5498,
    "runtests:stock-stable-ghc:ghci:f15f85748": 2682,
    "runtests:stock-stable-ghc:threaded1:f15f85748": 2136,
    "runtests:stock-stable-ghc:threaded2:f15f85748": 2124,
    "runtests:stock-stable-ghc:ghci-opt:f15f85748": 2616,
}
EXPECTED_GRAAL_DIST = {
    "EXPECTED_BROKEN": 6,
    "FAIL": 1639,
    "PASS": 5807,
    "UNEXPECTED_PASS": 364,
}
EXPECTED_TEMURIN_DIST = {
    "EXPECTED_BROKEN": 5,
    "FAIL": 4730,
    "PASS": 2435,
    "UNEXPECTED_PASS": 153,
}
EXPECTED_TEMURIN_OPT_DIST = {
    "EXPECTED_BROKEN": 6,
    "FAIL": 1613,
    "PASS": 5833,
    "UNEXPECTED_PASS": 363,
}
# (The retired pre-canonical ``matrix:*`` distributions live on in the
# git history of this file; the live pins above replace them.)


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
            {"run_id": "matrix:c0:graal-jar:normal", "commit": "c0",
             "timestamp": "2026-01-01T00:00:00Z", "target": "graal-jar",
             "way": "normal",
             "outcomes": {"s:a": "PASS", "s:b": "EXPECTED_BROKEN"}},
        ],
    }


def _shard_for(commit="c9", target="graal-jar", way="normal"):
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
            self.assertEqual(store["runs"][0]["run_id"], "matrix:c9:graal-jar:normal")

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

    def test_live_sha_pair(self):
        self.assertEqual(self.store["catalog_sha256"], LIVE_SHA)
        live_sha = _sha_bytes(CATALOG.read_bytes())
        self.assertEqual(live_sha, LIVE_SHA)

    def test_fifty_three_runs_with_verdict_counts_preserved(self):
        by_id = {r["run_id"]: r for r in self.store["runs"]}
        self.assertEqual(sorted(by_id), sorted(EXPECTED_RUN_IDS))
        for run_id, size in EXPECTED_SIZES.items():
            self.assertEqual(len(by_id[run_id]["outcomes"]), size,
                             "outcome count changed for %s" % run_id)
        # Store purity: 100% canonical upstream ``runtests:*`` rows,
        # zero legacy ``matrix:`` rows (See Note [Canonical variant keys]).
        for run in self.store["runs"]:
            self.assertTrue(run["run_id"].startswith("runtests:"))
            self.assertNotIn(run["target"], ("jvm-temurin", "jvm-graal"))

    def test_graal_baseline_distribution_exact(self):
        by_id = {r["run_id"]: r for r in self.store["runs"]}
        graal = by_id[GRAAL_RUN_ID]
        self.assertEqual(graal["target"], "graal-jar")
        self.assertEqual(graal["way"], "normal")
        self.assertEqual(dict(Counter(graal["outcomes"].values())),
                         EXPECTED_GRAAL_DIST)

    def test_temurin_baseline_distribution_exact(self):
        by_id = {r["run_id"]: r for r in self.store["runs"]}
        temurin = by_id[TEMURIN_RUN_ID]
        self.assertEqual(temurin["target"], "temurin-jar")
        self.assertEqual(temurin["way"], "normal")
        self.assertEqual(temurin["commit"], "9b964fb1c")
        self.assertEqual(dict(Counter(temurin["outcomes"].values())),
                         EXPECTED_TEMURIN_DIST)

    def test_temurin_opt_distribution_exact(self):
        by_id = {r["run_id"]: r for r in self.store["runs"]}
        opt = by_id[TEMURIN_OPT_RUN_ID]
        self.assertEqual(opt["target"], "temurin-jar")
        self.assertEqual(opt["way"], "opt")
        self.assertTrue(opt["commit"].startswith("8aec8382272a"))
        self.assertEqual(dict(Counter(opt["outcomes"].values())),
                         EXPECTED_TEMURIN_OPT_DIST)

    def test_canonical_rows_sort_chronologically(self):
        # The merge sorts by (timestamp, commit, run_id); the canonical
        # JVM rows keep their exact sorted slots.
        # (See Note [Canonical variant keys].)
        keys = [(r.get("timestamp", ""), r.get("commit", ""),
                 r["run_id"]) for r in self.store["runs"]]
        self.assertEqual(keys, sorted(keys))
        self.assertEqual(len(self.store["runs"]), 53)
        self.assertEqual(self.store["runs"][37]["run_id"], TEMURIN_RUN_ID)
        self.assertEqual(self.store["runs"][41]["run_id"], TEMURIN_OPT_RUN_ID)
        self.assertEqual(self.store["runs"][42]["run_id"], GRAAL_RUN_ID)


if __name__ == "__main__":
    unittest.main()
