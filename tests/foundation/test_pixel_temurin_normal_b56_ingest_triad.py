# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 ``+`` / ``-`` / regression triad for the b56 temurin normal ingest.

Slot 5 (testsuite-pixel) ingests the finished ``darwin-4``
``jvm-temurin --way normal (-O0)`` 10,796-test matrix
(``matrix:a285ee726:jvm-temurin:normal``: 6,843 PASS, 556 FAIL,
457 FAIL:COMPILE, 132 FAIL:COMPILE_TIMEOUT, 2,016 BLOCKED, 695 SKIPPED,
79 EXPECTED_BROKEN, 18 UNEXPECTED_PASS) into
``docs/reports/testsuite-pixel-normal.json``.  The fetched ``/tmp`` matrix
was stamped at the live catalog ``79bf0d49`` (no reconcile needed:
staged and live SHAs match), then merged verbatim as the store's 14th
run with exactly one honest re-recording: the runner's
``commit: UNBOUND:matrix`` (synced jars built from ``a285ee726`` on
``/private/tmp/jvm-ghc-bench``) becomes ``commit: a285ee726`` in the
run, its ``run_id``, and its ``summary_text``.  Runner-taxonomy
``FAIL:RUNTIME`` (307) / ``FAIL:OUTPUT_MISMATCH`` (29) bucket to coarse
``FAIL`` on ingest -- the matrix only splits out ``FAIL:COMPILE`` /
``FAIL:COMPILE_TIMEOUT`` (chart-only), matching every prior row.

The positive (+) leg pins the live hash match, the verbatim merge,
merge idempotency, and a three-row ``jvm-temurin/normal`` facet render.
The negative (-) leg pins fail-closed refusal on verdict-oracle
tampering, deleted referenced IDs, cross-revision merges, and corrupt
statuses.  The regression leg pins the exact ``jvm-temurin:normal``
signature: run ID, target/way/commit, outcome size, full distribution,
runner summary cross-check, and chronological merge position.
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

# Staged catalog revision and the live catalog revision are identical
# for this slot: the darwin-4 temurin normal matrix needed no reconciliation.
LIVE_SHA = "79bf0d49ad826aa7ab5c7e93f922be2de7767c4078342f0501914d94531c9fc2"
TEMURIN_B56_RUN_ID = "matrix:a285ee726:jvm-temurin:normal"

# Exact outcome totals of the ingested darwin-4 temurin normal run
# (after the established FAIL:* bucketing: only FAIL:COMPILE and
# FAIL:COMPILE_TIMEOUT stay split out; 307 FAIL:RUNTIME + 29
# FAIL:OUTPUT_MISMATCH bucket to coarse FAIL, so 220 + 307 + 29 = 556):
# any verdict tampering changes these counts and fails the suite.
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
            {"run_id": "matrix:c0:jvm-temurin:normal", "commit": "c0",
             "timestamp": "2026-01-01T00:00:00Z", "target": "jvm-temurin",
             "way": "normal",
             "outcomes": {"s:a": "PASS", "s:b": "EXPECTED_BROKEN"}},
        ],
    }


def _shard_for(commit="c9", target="jvm-temurin", way="normal"):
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
                             "matrix:c9:jvm-temurin:normal")

    def test_temurin_normal_facet_renders_three_rows(self):
        catalog = json.loads(CATALOG.read_text(encoding="utf-8"))
        store = json.loads(STORE.read_text(encoding="utf-8"))
        fruns = tpm.facet_runs(store["runs"], "jvm-temurin", "normal")
        self.assertEqual([r["run_id"] for r in fruns],
                         ["matrix:eb61c3980:jvm-temurin:normal",
                          "matrix:18550f0b55:jvm-temurin:normal",
                          TEMURIN_B56_RUN_ID])
        blob = tpm.render_facet_png(catalog, fruns)
        _w, h, _rows = tpm.decode_png_rgb(blob)
        self.assertEqual((len(catalog["tests"]), h), (10796, 3))
        counts = tpm.scoreboard(tpm.facet_matrix(catalog, [fruns[-1]]))
        self.assertEqual(counts["PASS"], 6843)
        self.assertEqual(counts["SKIPPED"], 695)
        self.assertEqual(counts["NOT_RUN"], 0)

    def test_real_temurin_b56_ids_all_survive_in_live_catalog(self):
        store = json.loads(STORE.read_text(encoding="utf-8"))
        catalog = json.loads(CATALOG.read_text(encoding="utf-8"))
        by_id = {t["id"] for t in catalog["tests"]}
        b56 = next(r for r in store["runs"]
                   if r["run_id"] == TEMURIN_B56_RUN_ID)
        missing = sorted(tid for tid in b56["outcomes"]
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
        runs = [{"run_id": "matrix:c0:jvm-temurin:normal", "commit": "c0",
                 "timestamp": "2026-01-01T00:00:00Z", "target": "jvm-temurin",
                 "way": "normal", "outcomes": {"s:a": "BOGUS_STATUS"}}]
        with self.assertRaises(ValueError):
            tpm.facet_matrix(catalog, runs)


class TemurinB56IngestRegressionTest(unittest.TestCase):
    """Regression leg: the exact ingested ``jvm-temurin:normal`` signature."""

    @classmethod
    def setUpClass(cls):
        cls.store = json.loads(STORE.read_text(encoding="utf-8"))

    def test_old_to_live_sha_pair_reconciled(self):
        self.assertEqual(self.store["catalog_sha256"], LIVE_SHA)
        live_sha = _sha_bytes(CATALOG.read_bytes())
        self.assertEqual(live_sha, LIVE_SHA)

    def test_temurin_b56_run_identity_exact(self):
        by_id = {r["run_id"]: r for r in self.store["runs"]}
        self.assertIn(TEMURIN_B56_RUN_ID, by_id)
        run = by_id[TEMURIN_B56_RUN_ID]
        self.assertEqual(run["target"], "jvm-temurin")
        self.assertEqual(run["way"], "normal")
        self.assertEqual(run["commit"], "a285ee726")
        self.assertEqual(run["timestamp"], "2026-11-28T11:20:51Z")
        self.assertEqual(len(run["outcomes"]), 10796)

    def test_temurin_b56_distribution_exact(self):
        by_id = {r["run_id"]: r for r in self.store["runs"]}
        run = by_id[TEMURIN_B56_RUN_ID]
        self.assertEqual(dict(Counter(run["outcomes"].values())),
                         EXPECTED_TEMURIN_B56_DIST)

    def test_temurin_b56_runner_summary_agrees_with_outcomes(self):
        by_id = {r["run_id"]: r for r in self.store["runs"]}
        run = by_id[TEMURIN_B56_RUN_ID]
        summary = run.get("summary_text", "")
        self.assertIn("6843 passed", summary)
        self.assertIn("commit: a285ee726", summary)
        self.assertNotIn("UNBOUND", summary)
        self.assertIn("(457 compile failures, 132 timeouts)", summary)
        self.assertIn("2016 blocked, 695 skipped", summary)
        # The runner's "1145 unexpected failures" must equal the exact
        # runtime/compile/timeout split recorded in the outcomes
        # (307 FAIL:RUNTIME + 29 FAIL:OUTPUT_MISMATCH bucket to FAIL).
        dist = Counter(run["outcomes"].values())
        self.assertEqual(dist["FAIL:COMPILE"], 457)
        self.assertEqual(dist["FAIL:COMPILE_TIMEOUT"], 132)
        self.assertEqual(dist["FAIL"], 556)
        self.assertIn("1145 unexpected failures", summary)
        self.assertEqual(556 + 457 + 132, 1145)
        self.assertGreater(run.get("elapsed_s", 0), 0)

    def test_temurin_b56_run_sorts_last_chronologically(self):
        # The ingest merge sorts by (timestamp, commit, run_id); the
        # darwin-4 temurin normal b56 matrix is the newest evidence.
        self.assertEqual(self.store["runs"][-1]["run_id"],
                         TEMURIN_B56_RUN_ID)


if __name__ == "__main__":
    unittest.main()
