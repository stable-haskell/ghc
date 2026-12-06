# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 ``+`` / ``-`` / regression triad for the temurin-jar normal ingest.

The canonical ``runtests:temurin-jar:normal:9b964fb1c`` 7,323-outcome
row (2,435 PASS, 4,730 FAIL, 153 UNEXPECTED_PASS, 5 EXPECTED_BROKEN)
merged into ``docs/reports/testsuite-pixel-normal.json`` under the
live catalog ``d0d616d8`` (10,820 tests).  The retired pre-canonical
``matrix:a285ee726:jvm-temurin:normal`` row it succeeds used the legacy
``jvm-temurin`` target label and the fine-grained ``FAIL:COMPILE`` /
``FAIL:COMPILE_TIMEOUT`` / ``BLOCKED`` / ``SKIPPED`` sub-buckets; the
canonical upstream runner buckets everything coarsely to ``FAIL`` /
``PASS`` / ``EXPECTED_BROKEN`` / ``UNEXPECTED_PASS`` (See Note
[Canonical variant keys]).

The positive (+) leg pins the live hash match, the verbatim merge,
merge idempotency, and the two-row ``temurin-jar/normal`` facet render.
The negative (-) leg pins fail-closed refusal on verdict-oracle
tampering, deleted referenced IDs, cross-revision merges, and corrupt
statuses.  The regression leg pins the exact ``temurin-jar:normal``
signature: run ID, target/way/commit, outcome size, full distribution,
runner summary cross-check, and chronological merge position.
"""

# Note [Canonical variant keys]
# The pixel store retired the pre-canonical ``matrix:<sha>:<target>:<way>``
# run IDs and the ``jvm-temurin`` / ``jvm-graal`` target labels (see
# docs/architecture/COMPILER-VARIANTS.md and scripts/compiler_variants.py):
# JVM evidence now arrives as ``runtests:<target>:<way>:<sha>`` rows under
# the canonical ``temurin-jar`` / ``graal-jar`` / ``stock-stable-ghc``
# keys with the coarse upstream verdict vocabulary (``FAIL`` / ``PASS`` /
# ``EXPECTED_BROKEN`` / ``UNEXPECTED_PASS``; no ``BLOCKED`` / ``SKIPPED`` /
# ``FAIL:COMPILE`` / ``FAIL:COMPILE_TIMEOUT`` sub-buckets).  Pins below
# name those canonical rows exactly.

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

# Live catalog revision (See Note [Canonical variant keys]).
LIVE_SHA = "d0d616d814ba7dfecef6d15d56845f621eea9b019e4bff58a01c93e52026a72a"
TEMURIN_RUN_ID = "runtests:temurin-jar:normal:9b964fb1c"

# Exact outcome totals of the canonical temurin-jar normal row:
# any verdict tampering changes these counts and fails the suite.
EXPECTED_TEMURIN_DIST = {
    "EXPECTED_BROKEN": 5,
    "FAIL": 4730,
    "PASS": 2435,
    "UNEXPECTED_PASS": 153,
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
        {"id": "s:a", "r": "compile", "em": "noise-filter"},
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
            {"run_id": "matrix:c0:temurin-jar:normal", "commit": "c0",
             "timestamp": "2026-01-01T00:00:00Z", "target": "temurin-jar",
             "way": "normal",
             "outcomes": {"s:a": "PASS", "s:b": "EXPECTED_BROKEN"}},
        ],
    }


def _shard_for(commit="c9", target="temurin-jar", way="normal"):
    """Synthetic single-test matrix-run shard (catalog-scoped IDs only)."""
    return {
        "commit": commit,
        "timestamp": "2026-01-03T00:00:00Z",
        "target": target,
        "way": way,
        "ghc_rev": "synthetic",
        "outcomes": {"s:a": "PASS", "s:b": "FAIL"},
    }


class TemurinB56IngestPositiveTest(unittest.TestCase):
    """Positive (+) leg: hash match, verbatim merge, render."""

    def test_live_store_hash_matches_catalog_file(self):
        store = json.loads(STORE.read_text(encoding="utf-8"))
        self.assertEqual(store["catalog_sha256"], _sha_bytes(CATALOG.read_bytes()))
        self.assertEqual(store["catalog_sha256"], LIVE_SHA)

    def test_reconcile_preserves_verdicts_verbatim(self):
        with tempfile.TemporaryDirectory() as tmp:
            old, new, _old_p, _new_p = _old_new_pair(tmp)
            old_sha = _sha_bytes(json.dumps(old, sort_keys=True).encode())
            new_sha = _sha_bytes(json.dumps(new, sort_keys=True).encode())
            store = _store_for(old_sha)
            result = tpm.reconcile_catalog_store(store, old, new, old_sha, new_sha)
            self.assertEqual(result["store"]["catalog_sha256"], new_sha)
            self.assertEqual(result["store"]["runs"], store["runs"])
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
            self.assertEqual(len(store["runs"]), 1)
            self.assertEqual(store["runs"][0]["run_id"],
                             "matrix:c9:temurin-jar:normal")

    def test_temurin_normal_facet_renders_two_rows(self):
        catalog = json.loads(CATALOG.read_text(encoding="utf-8"))
        store = json.loads(STORE.read_text(encoding="utf-8"))
        fruns = tpm.facet_runs(store["runs"], "temurin-jar", "normal")
        self.assertEqual(
            [r["run_id"] for r in fruns],
            ["runtests:temurin-jar:normal:7d09fba6d", TEMURIN_RUN_ID])
        blob = tpm.render_facet_png(catalog, fruns)
        _w, h, _rows = tpm.decode_png_rgb(blob)
        self.assertEqual((len(catalog["tests"]), h), (10820, 2))
        counts = tpm.scoreboard(tpm.facet_matrix(catalog, [fruns[-1]]))
        self.assertEqual(counts["PASS"], 2435)
        self.assertEqual(counts["FAIL"], 4730)
        self.assertEqual(counts["EXPECTED_BROKEN"], 5)
        self.assertEqual(counts["UNEXPECTED_PASS"], 153)
        self.assertEqual(counts["BLOCKED"], 0)
        self.assertEqual(counts["SKIPPED"], 1016)
        self.assertEqual(counts["NOT_RUN"], 2481)

    def test_real_temurin_ids_all_survive_in_live_catalog(self):
        store = json.loads(STORE.read_text(encoding="utf-8"))
        catalog = json.loads(CATALOG.read_text(encoding="utf-8"))
        by_id = {t["id"] for t in catalog["tests"]}
        temurin = next(r for r in store["runs"]
                       if r["run_id"] == TEMURIN_RUN_ID)
        missing = sorted(tid for tid in temurin["outcomes"]
                         if tid not in by_id)
        self.assertEqual(missing, [])


class TemurinB56IngestNegativeTest(unittest.TestCase):
    """Negative (-) leg: tampering and baseline fraud refuse closed."""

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

    def test_corrupt_temurin_facet_status_fails_closed(self):
        catalog = _catalog([{"id": "s:a", "r": "compile"}])
        runs = [{"run_id": "matrix:c0:temurin-jar:normal", "commit": "c0",
                 "timestamp": "2026-01-01T00:00:00Z", "target": "temurin-jar",
                 "way": "normal", "outcomes": {"s:a": "BOGUS_STATUS"}}]
        with self.assertRaises(ValueError):
            tpm.facet_matrix(catalog, runs)


class TemurinB56IngestRegressionTest(unittest.TestCase):
    """Regression leg: the exact ingested ``temurin-jar:normal`` signature."""

    @classmethod
    def setUpClass(cls):
        cls.store = json.loads(STORE.read_text(encoding="utf-8"))

    def test_old_to_live_sha_pair_reconciled(self):
        self.assertEqual(self.store["catalog_sha256"], LIVE_SHA)
        live_sha = _sha_bytes(CATALOG.read_bytes())
        self.assertEqual(live_sha, LIVE_SHA)

    def test_temurin_run_identity_exact(self):
        by_id = {r["run_id"]: r for r in self.store["runs"]}
        self.assertIn(TEMURIN_RUN_ID, by_id)
        run = by_id[TEMURIN_RUN_ID]
        self.assertEqual(run["target"], "temurin-jar")
        self.assertEqual(run["way"], "normal")
        self.assertEqual(run["commit"], "9b964fb1c")
        self.assertEqual(run["timestamp"], "2026-12-03T17:52:10Z")
        self.assertEqual(len(run["outcomes"]), 7323)

    def test_temurin_distribution_exact(self):
        by_id = {r["run_id"]: r for r in self.store["runs"]}
        run = by_id[TEMURIN_RUN_ID]
        self.assertEqual(dict(Counter(run["outcomes"].values())),
                         EXPECTED_TEMURIN_DIST)

    def test_temurin_runner_summary_agrees_with_outcomes(self):
        by_id = {r["run_id"]: r for r in self.store["runs"]}
        run = by_id[TEMURIN_RUN_ID]
        summary = run.get("summary_text", "")
        self.assertIn("2435 expected passes", summary)
        self.assertIn("153 unexpected passes", summary)
        self.assertIn("5 fragile tests", summary)
        # The upstream summary splits failures into framework failures
        # plus unexpected failures; their sum must equal the exact
        # coarse FAIL count recorded in the outcomes.
        dist = Counter(run["outcomes"].values())
        self.assertIn("17 caused framework failures", summary)
        self.assertIn("4713 unexpected failures", summary)
        self.assertEqual(dist["FAIL"], 4730)
        self.assertEqual(17 + 4713, 4730)

    def test_temurin_run_chronological_position_exact(self):
        # The store merge sorts by (timestamp, commit, run_id); the
        # canonical temurin-jar normal row keeps its exact sorted slot.
        # (See Note [Canonical variant keys].)
        keys = [(r.get("timestamp", ""), r.get("commit", ""),
                 r["run_id"]) for r in self.store["runs"]]
        self.assertEqual(keys, sorted(keys))
        self.assertEqual(self.store["runs"][37]["run_id"], TEMURIN_RUN_ID)
        self.assertEqual(len(self.store["runs"]), 53)


if __name__ == "__main__":
    unittest.main()
