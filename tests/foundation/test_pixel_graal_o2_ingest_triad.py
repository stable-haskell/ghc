# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 ``+`` / ``-`` / regression triad for the graal ``O2`` ingest.

The live ``testsuite-pixel-normal.json`` store moved on from the Slot 5
``matrix:7b48a7069a:jvm-graal:O2`` snapshot: runs now ingest from
``runtests.py`` JUnit evidence under canonical variant keys
(``graal-jar`` / ``temurin-jar``) and the store is stamped at the
current catalog revision (computed dynamically, no hardcoded SHA).
This triad discovers the live canonical ``graal-jar:O2`` facet run
instead of pinning the retired matrix run ID.

The positive (+) leg pins the live hash match, the verbatim reconcile,
ingest idempotency, the ``graal-jar/O2`` facet render shape, and that
every recorded outcome ID survives in the live catalog.  The negative
(-) leg pins fail-closed refusal on verdict-oracle tampering, deleted
referenced IDs, cross-revision merges, and corrupt statuses.  The
regression leg pins the live canonical ``graal-jar:O2`` signature:
ingest naming contract, outcome/catalog/scoreboard/PNG consistency,
provenance fields, and chronological merge order.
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

# Canonical live facet under test: the retired
# ``matrix:7b48a7069a:jvm-graal:O2`` snapshot is gone, so the run is
# discovered dynamically (target/way ``graal-jar``/``O2``, latest commit).
GRAAL_O2_TARGET = "graal-jar"
GRAAL_O2_WAY = "O2"


def _live_catalog_sha():
    """Current catalog revision, straight from the catalog file bytes."""
    return _sha_bytes(CATALOG.read_bytes())


def _graal_o2_runs(store):
    """Live canonical ``graal-jar``/``O2`` facet runs, oldest commit first."""
    fruns = tpm.facet_runs(store["runs"], GRAAL_O2_TARGET, GRAAL_O2_WAY)
    assert fruns, "live store has no graal-jar/O2 facet run"
    return fruns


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
        live_sha = _live_catalog_sha()
        self.assertTrue(live_sha, "catalog file must be non-empty")
        self.assertEqual(store["catalog_sha256"], live_sha)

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

    def test_graal_o2_facet_renders_facet_shape(self):
        catalog = json.loads(CATALOG.read_text(encoding="utf-8"))
        store = json.loads(STORE.read_text(encoding="utf-8"))
        fruns = _graal_o2_runs(store)
        self.assertTrue(all(r["target"] == GRAAL_O2_TARGET
                            and r["way"] == GRAAL_O2_WAY for r in fruns))
        blob = tpm.render_facet_png(catalog, fruns)
        w, h, _rows = tpm.decode_png_rgb(blob)
        self.assertEqual((w, h), (len(catalog["tests"]), len(fruns)))
        counts = tpm.scoreboard(tpm.facet_matrix(catalog, fruns))
        self.assertEqual(sum(counts.values()), w * h)
        latest = fruns[-1]["outcomes"]
        self.assertEqual(counts["PASS"],
                         sum(1 for v in latest.values() if v == "PASS"))

    def test_real_graal_o2_ids_all_survive_in_live_catalog(self):
        store = json.loads(STORE.read_text(encoding="utf-8"))
        catalog = json.loads(CATALOG.read_text(encoding="utf-8"))
        by_id = {t["id"] for t in catalog["tests"]}
        for run in _graal_o2_runs(store):
            missing = sorted(tid for tid in run["outcomes"]
                             if tid not in by_id)
            self.assertEqual(missing, [], run["run_id"])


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
    """Regression leg: the live canonical ``graal-jar:O2`` signature."""

    @classmethod
    def setUpClass(cls):
        cls.store = json.loads(STORE.read_text(encoding="utf-8"))
        cls.catalog = json.loads(CATALOG.read_text(encoding="utf-8"))
        cls.fruns = _graal_o2_runs(cls.store)
        cls.live = cls.fruns[-1]

    def test_live_store_hash_tracks_catalog_file(self):
        self.assertEqual(self.store["catalog_sha256"], _live_catalog_sha())

    def test_graal_o2_run_identity_exact(self):
        run = self.live
        self.assertEqual(run["target"], GRAAL_O2_TARGET)
        self.assertEqual(run["way"], GRAAL_O2_WAY)
        # runtests ingest naming contract (scripts/testsuite_pixel_matrix.py):
        # ``runtests:<target>:<way>:<commit>``.
        self.assertEqual(run["run_id"], "runtests:%s:%s:%s"
                         % (run["target"], run["way"], run["commit"]))
        self.assertTrue(run["outcomes"], run["run_id"])
        by_id = {t["id"] for t in self.catalog["tests"]}
        self.assertTrue(set(run["outcomes"]) <= by_id, run["run_id"])
        for status in run["outcomes"].values():
            # Every recorded verdict must bucket to the coarse legend
            # (unknown strings raise); corrupt statuses fail closed here.
            tpm.canonical_status(status)

    def test_graal_o2_outcome_matrix_scoreboard_png_agree(self):
        outcomes = self.live["outcomes"]
        dist = dict(Counter(outcomes.values()))
        self.assertEqual(sum(dist.values()), len(outcomes))
        matrix = tpm.facet_matrix(self.catalog, self.fruns)
        board = tpm.scoreboard(matrix)
        ncols, nrows = len(self.catalog["tests"]), len(self.fruns)
        self.assertEqual(sum(board.values()), ncols * nrows)
        # Only NOT_RUN/SKIPPED cells pad the matrix (uncovered catalog
        # tests); every recorded verdict shows up verbatim in the board.
        for status, total in dist.items():
            if status in ("NOT_RUN", "SKIPPED"):
                self.assertLessEqual(total, board[status], status)
            else:
                self.assertEqual(board[status], total, status)
        blob = tpm.render_facet_png(self.catalog, self.fruns)
        w, h, rows = tpm.decode_png_rgb(blob)
        self.assertEqual((w, h), (ncols, nrows))
        inverse = {rgb: status for status, rgb in tpm.RGB.items()}
        pixels = Counter(inverse[tuple(px)] for row in rows for px in row)
        self.assertEqual(dict(pixels), {s: n for s, n in board.items() if n})

    def test_graal_o2_run_carries_provenance(self):
        run = self.live
        summary = run.get("summary_text", "")
        self.assertTrue(isinstance(summary, str) and summary.strip(),
                        run["run_id"])
        self.assertIn("SUMMARY", summary)
        self.assertIn("ghc_rev", run, run["run_id"])
        self.assertEqual(run.get("summary_source"), "runtests",
                         run["run_id"])

    def test_graal_o2_run_sorts_chronologically(self):
        # The ingest merge keeps runs sorted by (timestamp, commit,
        # run_id); the facet selector returns the same oldest-first
        # order as the store position.
        keys = [(r.get("timestamp", ""), r.get("commit", ""),
                 r["run_id"]) for r in self.store["runs"]]
        self.assertEqual(keys, sorted(keys))
        self.assertEqual(
            [r["run_id"] for r in self.fruns],
            [r["run_id"] for r in
             sorted((r for r in self.store["runs"]
                     if r["target"] == GRAAL_O2_TARGET
                     and r["way"] == GRAAL_O2_WAY),
                    key=lambda r: (r.get("timestamp", ""),
                                   r.get("commit", ""), r["run_id"]))])
        self.assertEqual(self.live["run_id"],
                         [r["run_id"] for r in self.store["runs"]
                          if r["target"] == GRAAL_O2_TARGET
                          and r["way"] == GRAAL_O2_WAY][-1])


if __name__ == "__main__":
    unittest.main()
