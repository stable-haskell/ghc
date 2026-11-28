# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 ``+`` / ``-`` / regression triad for the ``jvm-graal`` O2 ingest.

Slot 5 (testsuite-pixel, P1/Wave-1) ingests the finished ``darwin-3``
``jvm-graal --way O2`` 10,796-test matrix
(``matrix:7b48a7069a:jvm-graal:O2``: 5,536 PASS, 2,008 BLOCKED,
613 FAIL:COMPILE, 1,417 FAIL:COMPILE_TIMEOUT, 285 FAIL, 881 SKIPPED,
45 EXPECTED_BROKEN, 11 UNEXPECTED_PASS) into
``docs/reports/testsuite-pixel-normal.json``.  The fetched matrix was
stamped at catalog ``ff4afa5b`` and reconciled onto the live catalog
``79bf0d49`` (2 ``em`` runner-input enrichments, zero verdict-oracle
changes), then merged verbatim as the store's 12th run.

The positive (+) leg pins the live hash match, the verbatim reconcile,
ingest idempotency, and a one-row ``jvm-graal/O2`` facet render.  The
negative (-) leg pins fail-closed refusal on verdict-oracle tampering,
deleted referenced IDs, cross-revision merges, and corrupt statuses.
The regression leg pins the exact ``jvm-graal:O2`` signature: run ID,
target/way/commit, outcome size, full distribution, runner summary
cross-check, and chronological merge position (second-to-last since
the darwin-4 ``jvm-graal:optasm`` ingest superseded it as newest).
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
OLD_SHA = "ff4afa5b8e8f6bec233c4a0917d5307599ab0651300c920319a09e3bd5be2623"
LIVE_SHA = "79bf0d49ad826aa7ab5c7e93f922be2de7767c4078342f0501914d94531c9fc2"
GRAAL_O2_RUN_ID = "matrix:7b48a7069a:jvm-graal:O2"

# Exact outcome totals of the ingested darwin-3 jvm-graal O2 run: any
# verdict tampering changes these counts and fails the suite.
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
            {"run_id": "matrix:c0:jvm-graal:O2", "commit": "c0",
             "timestamp": "2026-01-01T00:00:00Z", "target": "jvm-graal",
             "way": "O2",
             "outcomes": {"s:a": "PASS", "s:b": "EXPECTED_BROKEN"}},
        ],
    }


def _shard_for(commit="c9", target="jvm-graal", way="O2"):
    """Synthetic single-test matrix-run shard (catalog-scoped IDs only)."""
    return {
        "commit": commit,
        "timestamp": "2026-01-03T00:00:00Z",
        "target": target,
        "way": way,
        "ghc_rev": "synthetic",
        "outcomes": {"s:a": "PASS", "s:b": "FAIL"},
    }


class GraalO2IngestPositiveTest(unittest.TestCase):
    """Positive (+) leg: hash match, verbatim reconcile, render."""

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
                             "matrix:c9:jvm-graal:O2")

    def test_graal_o2_facet_renders_single_row(self):
        catalog = json.loads(CATALOG.read_text(encoding="utf-8"))
        store = json.loads(STORE.read_text(encoding="utf-8"))
        fruns = tpm.facet_runs(store["runs"], "jvm-graal", "O2")
        self.assertEqual([r["run_id"] for r in fruns], [GRAAL_O2_RUN_ID])
        blob = tpm.render_facet_png(catalog, fruns)
        _w, h, _rows = tpm.decode_png_rgb(blob)
        self.assertEqual((len(catalog["tests"]), h), (10796, 1))
        counts = tpm.scoreboard(tpm.facet_matrix(catalog, fruns))
        self.assertEqual(counts["PASS"], 5536)
        self.assertEqual(counts["SKIPPED"], 881)
        self.assertEqual(counts["NOT_RUN"], 0)

    def test_real_graal_o2_ids_all_survive_in_live_catalog(self):
        store = json.loads(STORE.read_text(encoding="utf-8"))
        catalog = json.loads(CATALOG.read_text(encoding="utf-8"))
        by_id = {t["id"] for t in catalog["tests"]}
        graal_o2 = next(r for r in store["runs"]
                        if r["run_id"] == GRAAL_O2_RUN_ID)
        missing = sorted(tid for tid in graal_o2["outcomes"] if tid not in by_id)
        self.assertEqual(missing, [])


class GraalO2IngestNegativeTest(unittest.TestCase):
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

    def test_corrupt_graal_facet_status_fails_closed(self):
        catalog = _catalog([{"id": "s:a", "r": "compile"}])
        runs = [{"run_id": "matrix:c0:jvm-graal:O2", "commit": "c0",
                 "timestamp": "2026-01-01T00:00:00Z", "target": "jvm-graal",
                 "way": "O2", "outcomes": {"s:a": "BOGUS_STATUS"}}]
        with self.assertRaises(ValueError):
            tpm.facet_matrix(catalog, runs)


class GraalO2IngestRegressionTest(unittest.TestCase):
    """Regression leg: the exact ingested ``jvm-graal:O2`` signature."""

    @classmethod
    def setUpClass(cls):
        cls.store = json.loads(STORE.read_text(encoding="utf-8"))

    def test_old_to_live_sha_pair_reconciled(self):
        self.assertEqual(self.store["catalog_sha256"], LIVE_SHA)
        self.assertNotEqual(OLD_SHA, LIVE_SHA)
        live_sha = _sha_bytes(CATALOG.read_bytes())
        self.assertEqual(live_sha, LIVE_SHA)

    def test_graal_o2_run_identity_exact(self):
        by_id = {r["run_id"]: r for r in self.store["runs"]}
        self.assertIn(GRAAL_O2_RUN_ID, by_id)
        run = by_id[GRAAL_O2_RUN_ID]
        self.assertEqual(run["target"], "jvm-graal")
        self.assertEqual(run["way"], "O2")
        self.assertEqual(run["commit"], "7b48a7069a")
        self.assertEqual(len(run["outcomes"]), 10796)

    def test_graal_o2_distribution_exact(self):
        by_id = {r["run_id"]: r for r in self.store["runs"]}
        run = by_id[GRAAL_O2_RUN_ID]
        self.assertEqual(dict(Counter(run["outcomes"].values())),
                         EXPECTED_GRAAL_O2_DIST)

    def test_graal_o2_runner_summary_agrees_with_outcomes(self):
        by_id = {r["run_id"]: r for r in self.store["runs"]}
        run = by_id[GRAAL_O2_RUN_ID]
        summary = run.get("summary_text", "")
        self.assertIn("5536 passed", summary)
        self.assertIn("(613 compile failures, 1417 timeouts)", summary)
        self.assertIn("2008 blocked, 881 skipped", summary)
        self.assertGreater(run.get("elapsed_s", 0), 0)

    def test_graal_o2_run_sorts_before_optasm_chronologically(self):
        # The ingest merge sorts by (timestamp, commit, run_id); the
        # darwin-3 graal O2 matrix was the newest evidence until the
        # darwin-4 graal optasm matrix superseded it, itself superseded
        # by the darwin-4 temurin normal b56 matrix.
        self.assertEqual(self.store["runs"][-3]["run_id"], GRAAL_O2_RUN_ID)
        self.assertEqual(self.store["runs"][-2]["run_id"],
                         "matrix:e0c621aac:jvm-graal:optasm")
        self.assertEqual(self.store["runs"][-1]["run_id"],
                         "matrix:a285ee726:jvm-temurin:normal")


if __name__ == "__main__":
    unittest.main()
