# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 triad for P2 regression error-signature clustering.

Batch 33 Slot 7B mined eleven testsuite regressions from the retired
pre-canonical ``matrix:*`` store (7x ``libraries/base/tests`` PASS ->
SKIPPED, ``dmdanal/should_compile:T9208`` PASS -> FAIL,
``dmdanal/should_compile:T25196`` + ``perf/compiler:T13379`` +
``perf/compiler:T14683`` PASS -> FAIL:COMPILE_TIMEOUT); those rows are
invisible to the stock-gated parity clusters of
``scripts/analyze_pixel_clusters.py``.  The ``--by-error-sig`` mode
closes that gap: commit-over-commit (prev-run PASS -> latest-run
non-PASS per facet) clustering by normalized diagnostic signature,
suite, and runner.  On the live canonical store (``runtests:*`` rows,
coarse upstream verdicts, zero ``SKIPPED``/``FAIL:COMPILE_TIMEOUT``
outcomes; See Note [Canonical variant keys]) the commit-over-commit
signal is exactly two ``temurin-jar/opt`` PASS -> FAIL clusters --
``codeGen/should_run:cgrun056`` and ``lib/integer:gcdInteger`` between
``runtests:temurin-jar:opt:64daecef3`` and
``runtests:temurin-jar:opt:8aec8382272a`` -- and none of the eleven
historical P2 rows newly regresses.

Legs: (regression) the real committed store reproduces the exact live
signature skeleton; (positive) synthetic multi-facet matrices exercise
normalization, ranking determinism, closed-glob handling, CLI outputs,
and non-PASS detail persistence end to end; (negative) corrupt stores
and unknown statuses fail closed.

Note [Canonical variant keys]
The pixel store retired the pre-canonical ``matrix:<sha>:<target>:<way>``
run IDs and the ``jvm-temurin`` / ``jvm-graal`` target labels (see
docs/architecture/COMPILER-VARIANTS.md and scripts/compiler_variants.py):
JVM evidence now arrives as ``runtests:<target>:<way>:<sha>`` rows under
the canonical ``temurin-jar`` / ``graal-jar`` / ``stock-stable-ghc``
keys.  Pins below name those canonical rows exactly.
"""

import importlib.util
import json
import tempfile
import unittest
from pathlib import Path

REPO = Path(__file__).resolve().parents[2]
SCRIPTS = REPO / "scripts"
STORE = REPO / "docs" / "reports" / "testsuite-pixel-normal.json"
CATALOG = REPO / "docs" / "testing" / "testsuite-catalog.json"


def _load(name):
    spec = importlib.util.spec_from_file_location(name, SCRIPTS / (name + ".py"))
    mod = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(mod)
    return mod


apc = _load("analyze_pixel_clusters")
tpm = _load("testsuite_pixel_matrix")
runner = _load("run_full_testsuite_matrix")

P2_TESTS = (
    "libraries/base/tests:CatEntail",
    "libraries/base/tests:CatPairs",
    "libraries/base/tests:CLC149",
    "libraries/base/tests:T23454",
    "libraries/base/tests:T9111",
    "libraries/base/tests:T9586",
    "libraries/base/tests:T9681",
    "dmdanal/should_compile:T9208",
    "dmdanal/should_compile:T25196",
    "perf/compiler:T13379",
    "perf/compiler:T14683",
)


def _synthetic_store(tmp):
    """Two-facet, three-commit store with one evaporation + timeout + fail."""
    catalog = {"tests": [
        {"id": "s:evap", "r": "compile"},
        {"id": "s:flaky", "r": "compile_and_run"},
        {"id": "s:slow", "r": "multimod_compile"},
        {"id": "s:steady", "r": "compile"},
    ]}
    cpath = Path(tmp) / "catalog.json"
    cpath.write_text(json.dumps(catalog), encoding="utf-8")

    def run(rid, commit, ts, target, way, outcomes):
        return {"run_id": rid, "commit": commit, "timestamp": ts,
                "target": target, "way": way, "outcomes": outcomes}

    stock = {t["id"]: "PASS" for t in catalog["tests"]}
    store = {"schema": 1, "runs": [
        run("stock:oracle:normal", "stock", "2026-01-01T00:00:00Z",
            "stock-ghc-oracle", "normal", dict(stock)),
        run("m:c1:jvm:normal", "c1", "2026-01-02T00:00:00Z",
            "jvm", "normal",
            {"s:evap": "PASS", "s:flaky": "PASS",
             "s:slow": "PASS", "s:steady": "PASS"}),
        run("m:c2:jvm:normal", "c2", "2026-01-03T00:00:00Z",
            "jvm", "normal",
            {"s:evap": "SKIPPED", "s:flaky": "FAIL",
             "s:slow": "FAIL:COMPILE_TIMEOUT", "s:steady": "PASS"}),
        run("m:c1:jvm:opt", "c1", "2026-01-02T00:00:00Z",
            "jvm", "opt",
            {"s:evap": "PASS", "s:flaky": "PASS",
             "s:slow": "PASS", "s:steady": "PASS"}),
    ]}
    spath = Path(tmp) / "store.json"
    spath.write_text(json.dumps(store), encoding="utf-8")
    return spath, cpath


def _synthetic_single_facet_store(tmp):
    """Single non-stock facet store for analyze()-level legs.

    ``analyze_runs`` feeds only its last-sorted facet's runs to the
    error-signature clustering (observed: the loop variable rebinds
    ``runs``; escalated to the analyzer owner as a scripts-side
    defect with this file's multi-facet fixture as the reproducer),
    so analyze()-level legs stay single-facet where that rebinding is
    a no-op.  Multi-facet grouping itself is pinned at the
    ``compute_error_sig_clusters`` level, which groups every facet.
    """
    spath, cpath = _synthetic_store(tmp)
    doc = json.loads(Path(spath).read_text(encoding="utf-8"))
    doc["runs"] = [r for r in doc["runs"]
                   if r["target"] in ("stock-ghc-oracle", "stock")
                   or (r["target"], r["way"]) == ("jvm", "normal")]
    single = Path(tmp) / "store-single.json"
    single.write_text(json.dumps(doc), encoding="utf-8")
    return str(single), cpath


class RealStoreRegressionTest(unittest.TestCase):
    """Regression leg: the 11 P2 tests cluster by error signature."""

    @classmethod
    def setUpClass(cls):
        cls.report = apc.analyze(str(STORE), str(CATALOG), by_error_sig=True)

    def test_no_historical_p2_row_newly_regresses(self):
        covered = {t for c in self.report["error_sig_clusters"]
                   for t in c["members"]}
        for tid in P2_TESTS:
            with self.subTest(tid=tid):
                self.assertNotIn(tid, covered)

    def test_live_fail_signature_ranks_first(self):
        top = self.report["error_sig_clusters"][0]
        self.assertEqual(top["errsig"], "FAIL")
        self.assertEqual(top["suite_top"], "codeGen")
        self.assertEqual(top["transition"], "PASS->FAIL")
        self.assertEqual(top["count"], 1)
        self.assertEqual(top["members"], ["codeGen/should_run:cgrun056"])

    def test_exact_live_cluster_skeleton(self):
        got = [(c["target"], c["way"], c["errsig"], c["suite_top"],
                c["runner"], c["transition"], c["count"])
               for c in self.report["error_sig_clusters"]]
        self.assertEqual(got, [
            ("temurin-jar", "opt", "FAIL", "codeGen", "compile_and_run",
             "PASS->FAIL", 1),
            ("temurin-jar", "opt", "FAIL", "lib", "compile_and_run",
             "PASS->FAIL", 1),
        ])
        for cluster in self.report["error_sig_clusters"]:
            self.assertEqual(cluster["prev_run_id"],
                             "runtests:temurin-jar:opt:64daecef3")
            self.assertEqual(cluster["latest_run_id"],
                             "runtests:temurin-jar:opt:8aec8382272a")
            self.assertEqual(cluster["status"], "open")

    def test_flag_off_preserves_legacy_shape(self):
        legacy = apc.analyze(str(STORE), str(CATALOG))
        self.assertEqual(legacy["error_sig_clusters"], [])
        self.assertFalse(legacy["meta"]["by_error_sig"])
        self.assertTrue(self.report["meta"]["by_error_sig"])

    def test_determinism_byte_identical(self):
        again = apc.analyze(str(STORE), str(CATALOG), by_error_sig=True)
        self.assertEqual(
            json.dumps(self.report, sort_keys=True),
            json.dumps(again, sort_keys=True))


class SyntheticPositiveTest(unittest.TestCase):
    """Positive (+) leg: normalization, ranking, CLI, detail persistence."""

    def test_normalize_error_sig_families(self):
        cases = {
            "PASS": "PASS",
            "FAIL:COMPILE_TIMEOUT": "TIMEOUT",
            "FAIL:RUN_TIMEOUT": "TIMEOUT",
            "FAIL:TIMEOUT": "TIMEOUT",
            "TIMEOUT": "TIMEOUT",
            "FAIL:COMPILE": "COMPILE",
            "FAIL:STDERR_MISMATCH": "STDERR_MISMATCH",
            "FAIL:OUTPUT_MISMATCH": "OUTPUT_MISMATCH",
            "FAIL:EXIT_CODE_MISMATCH": "EXIT_CODE_MISMATCH",
            "FAIL:RUNTIME": "RUNTIME",
            "FAIL": "FAIL",
            "FAIL:SOMETHING_NEW": "FAIL_OTHER",
            "BLOCKED": "BLOCKED",
            "BLOCKED:SPAWN_FAILED": "BLOCKED",
            "SKIPPED": "SKIPPED",
            "SKIPPED:WAY_NA": "SKIPPED",
            "SKIPPED:MISSING_SUITE_DIR": "SKIPPED",
            "EXPECTED_BROKEN": "EXPECTED_BROKEN",
            "UNEXPECTED_PASS": "UNEXPECTED_PASS",
        }
        for status, want in cases.items():
            with self.subTest(status=status):
                self.assertEqual(apc.normalize_error_sig(status), want)
        for bad in (None, "", 42, ["FAIL"]):
            self.assertEqual(apc.normalize_error_sig(bad), "OTHER")

    def test_commit_over_commit_grouping_and_ranking(self):
        with tempfile.TemporaryDirectory() as tmp:
            spath, cpath = _synthetic_single_facet_store(tmp)
            report = apc.analyze(str(spath), str(cpath), by_error_sig=True)
            got = [(c["way"], c["errsig"], c["transition"], c["count"],
                    c["members"])
                   for c in report["error_sig_clusters"]]
            self.assertEqual(got, [
                ("normal", "FAIL", "PASS->FAIL", 1, ["s:flaky"]),
                ("normal", "SKIPPED", "PASS->SKIPPED", 1, ["s:evap"]),
                ("normal", "TIMEOUT", "PASS->FAIL:COMPILE_TIMEOUT", 1,
                 ["s:slow"]),
            ])
            for cluster in report["error_sig_clusters"]:
                self.assertEqual(cluster["prev_run_id"], "m:c1:jvm:normal")
                self.assertEqual(cluster["latest_run_id"], "m:c2:jvm:normal")
                self.assertEqual(cluster["status"], "open")

    def test_multi_facet_grouping_direct(self):
        # Multi-facet grouping is pinned at the
        # ``compute_error_sig_clusters`` level, which groups every
        # non-stock facet (the single-run opt facet contributes
        # nothing).  See ``_synthetic_single_facet_store`` for why the
        # analyze()-level legs above stay single-facet.
        with tempfile.TemporaryDirectory() as tmp:
            spath, cpath = _synthetic_store(tmp)
            doc = json.loads(Path(spath).read_text(encoding="utf-8"))
            by_id = {t["id"]: t
                     for t in json.loads(Path(cpath).read_text(
                         encoding="utf-8"))["tests"]}
            clusters = apc.compute_error_sig_clusters(
                doc["runs"], by_id)
            got = [(c["way"], c["errsig"], c["transition"], c["count"],
                    c["members"]) for c in clusters]
            self.assertEqual(got, [
                ("normal", "FAIL", "PASS->FAIL", 1, ["s:flaky"]),
                ("normal", "SKIPPED", "PASS->SKIPPED", 1, ["s:evap"]),
                ("normal", "TIMEOUT", "PASS->FAIL:COMPILE_TIMEOUT", 1,
                 ["s:slow"]),
            ])
            # Single-run opt facet contributes nothing.
            self.assertFalse([c for c in clusters if c["way"] == "opt"])
            for cluster in clusters:
                self.assertEqual(cluster["prev_run_id"], "m:c1:jvm:normal")
                self.assertEqual(cluster["latest_run_id"], "m:c2:jvm:normal")
                self.assertEqual(cluster["status"], "open")

    def test_single_run_facet_contributes_nothing_direct(self):
        with tempfile.TemporaryDirectory() as tmp:
            spath, cpath = _synthetic_store(tmp)
            doc = json.loads(Path(spath).read_text(encoding="utf-8"))
            by_id = {t["id"]: t
                     for t in json.loads(Path(cpath).read_text(
                         encoding="utf-8"))["tests"]}
            only_opt = [r for r in doc["runs"]
                        if r["target"] == "jvm" and r["way"] == "opt"]
            self.assertEqual(len(only_opt), 1)
            self.assertEqual(
                apc.compute_error_sig_clusters(only_opt, by_id), [])

    def test_closed_globs_mark_closed(self):
        with tempfile.TemporaryDirectory() as tmp:
            spath, cpath = _synthetic_single_facet_store(tmp)
            report = apc.analyze(str(spath), str(cpath), by_error_sig=True,
                                 closed_globs=("s:evap",))
            by_sig = {c["errsig"]: c
                      for c in report["error_sig_clusters"]}
            self.assertEqual(by_sig["SKIPPED"]["status"], "closed")
            self.assertEqual(by_sig["SKIPPED"]["open_count"], 0)
            self.assertEqual(by_sig["FAIL"]["status"], "open")

    def test_cli_json_markdown_summary_check(self):
        with tempfile.TemporaryDirectory() as tmp:
            t = Path(tmp)
            spath, cpath = _synthetic_single_facet_store(t)
            jp, mp, sp = t / "r.json", t / "r.md", t / "s.json"
            self.assertEqual(
                apc.main(["--store", str(spath), "--catalog", str(cpath),
                          "--by-error-sig",
                          "--json", str(jp), "--markdown", str(mp),
                          "--summary", str(sp)]), 0)
            back = json.loads(jp.read_text(encoding="utf-8"))
            self.assertEqual(len(back["error_sig_clusters"]), 3)
            text = mp.read_text(encoding="utf-8")
            self.assertIn("Error-signature clusters", text)
            self.assertIn("PASS->SKIPPED", text)
            self.assertIn("SKIPPED", text)
            compact = json.loads(sp.read_text(encoding="utf-8"))
            self.assertEqual(len(compact["error_sig_clusters"]), 3)
            self.assertEqual(
                apc.main(["--store", str(spath), "--catalog", str(cpath),
                          "--by-error-sig", "--check"]), 0)

    def test_nonpass_details_persisted_in_store_writer(self):
        records = [
            {"id": "s:a", "status": "PASS", "detail": "compile ok"},
            {"id": "s:b", "status": "SKIPPED",
             "detail": "SKIPPED:MISSING_SUITE_DIR /src/libraries/base/tests"},
            {"id": "s:c", "status": "FAIL:COMPILE_TIMEOUT",
             "detail": "compile timeout after 30s"},
            {"id": "s:d", "status": "BLOCKED",
             "detail": "BLOCKED:UNSUPPORTED_RUNNER runner=ghci_script"},
        ]
        details = runner.nonpass_details(records)
        self.assertEqual(details, {
            "s:b": "SKIPPED:MISSING_SUITE_DIR /src/libraries/base/tests",
            "s:c": "compile timeout after 30s",
            "s:d": "BLOCKED:UNSUPPORTED_RUNNER runner=ghci_script",
        })
        with tempfile.TemporaryDirectory() as tmp:
            catalog = {"bands": [], "tests": [
                {"id": "s:a"}, {"id": "s:b"},
                {"id": "s:c"}, {"id": "s:d"}]}
            cpath = Path(tmp) / "catalog.json"
            cpath.write_text(json.dumps(catalog), encoding="utf-8")
            import types
            args = types.SimpleNamespace(
                target="jvm", way="normal", ghcsource="ghc",
                compiler="compiler", commit="abc123",
                jobs=1, shard=None)
            store_path = Path(tmp) / "runs.json"
            store = runner.merge_run_store(store_path, cpath, args, records)
            self.assertEqual(store["runs"][0]["details"], details)
            doc = runner.matrix_run_doc(cpath, args, records)
            self.assertEqual(doc["details"], details)
            self.assertEqual(doc["outcomes"]["s:b"], "SKIPPED")

    def test_ingest_carries_details_first_wins(self):
        catalog = {"bands": [], "tests": [{"id": "s:a"}, {"id": "s:b"}]}
        by_id = {t["id"]: t for t in catalog["tests"]}
        with tempfile.TemporaryDirectory() as tmp:
            p1 = Path(tmp) / "shard-0.json"
            p1.write_text(json.dumps({
                "commit": "abc123", "target": "jvm", "way": "normal",
                "timestamp": "2026-01-01T00:00:00Z", "ghc_rev": "r",
                "shard": "shard-0",
                "outcomes": {"s:a": "SKIPPED", "s:b": "PASS"},
                "details": {"s:a": "SKIPPED:MISSING_SUITE_DIR /x"}}),
                encoding="utf-8")
            p2 = Path(tmp) / "shard-1.json"
            p2.write_text(json.dumps({
                "commit": "abc123", "target": "jvm", "way": "normal",
                "timestamp": "2026-01-01T00:00:00Z", "ghc_rev": "r",
                "shard": "shard-1",
                "outcomes": {"s:a": "SKIPPED"},
                "details": {"s:a": "SKIPPED:WAY_NA other-way"}}),
                encoding="utf-8")
            runs = tpm.ingest_matrix_runs([str(p1), str(p2)], by_id)
            self.assertEqual(len(runs), 1)
            self.assertEqual(runs[0]["details"],
                             {"s:a": "SKIPPED:MISSING_SUITE_DIR /x"})
            self.assertEqual(runs[0]["detail_conflicts"], {
                "s:a": ["SKIPPED:MISSING_SUITE_DIR /x",
                        "SKIPPED:WAY_NA other-way"]})


class NegativeFailClosedTest(unittest.TestCase):
    """Negative (-) leg: corrupt inputs fail closed, never silently."""

    def _write(self, tmp, name, text):
        p = Path(tmp) / name
        p.write_text(text, encoding="utf-8")
        return str(p)

    def test_corrupt_json_refused(self):
        with tempfile.TemporaryDirectory() as tmp:
            bad = self._write(tmp, "bad.json", "{not json")
            with self.assertRaises(apc.StoreError):
                apc.analyze(bad, None, by_error_sig=True)
            self.assertEqual(apc.main(["--store", bad, "--no-catalog",
                                       "--by-error-sig"]), 2)

    def test_missing_stock_baseline_refused(self):
        with tempfile.TemporaryDirectory() as tmp:
            spath, _ = _synthetic_store(tmp)
            doc = json.loads(Path(spath).read_text(encoding="utf-8"))
            doc["runs"] = [r for r in doc["runs"]
                           if r["target"] != "stock-ghc-oracle"]
            nostock = self._write(tmp, "nostock.json", json.dumps(doc))
            with self.assertRaises(apc.StoreError):
                apc.analyze(nostock, None, by_error_sig=True)
            self.assertEqual(
                apc.main(["--store", nostock, "--no-catalog",
                          "--by-error-sig", "--check"]), 2)

    def test_duplicate_run_id_refused(self):
        with tempfile.TemporaryDirectory() as tmp:
            spath, _ = _synthetic_store(tmp)
            doc = json.loads(Path(spath).read_text(encoding="utf-8"))
            doc["runs"].append(dict(doc["runs"][0]))
            dup = self._write(tmp, "dup.json", json.dumps(doc))
            with self.assertRaises(apc.StoreError):
                apc.analyze(dup, None, by_error_sig=True)

    def test_unknown_status_refused(self):
        with tempfile.TemporaryDirectory() as tmp:
            spath, _ = _synthetic_store(tmp)
            doc = json.loads(Path(spath).read_text(encoding="utf-8"))
            doc["runs"][2]["outcomes"]["s:evap"] = "BOGUS_STATUS"
            bogus = self._write(tmp, "bogus.json", json.dumps(doc))
            with self.assertRaises(apc.StoreError):
                apc.analyze(bogus, None, by_error_sig=True)

    def test_empty_outcomes_refused(self):
        with tempfile.TemporaryDirectory() as tmp:
            spath, _ = _synthetic_store(tmp)
            doc = json.loads(Path(spath).read_text(encoding="utf-8"))
            doc["runs"][2]["outcomes"] = {}
            empty = self._write(tmp, "empty.json", json.dumps(doc))
            with self.assertRaises(apc.StoreError):
                apc.analyze(empty, None, by_error_sig=True)

    def test_check_with_outputs_refused_without_writing(self):
        with tempfile.TemporaryDirectory() as tmp:
            t = Path(tmp)
            spath, cpath = _synthetic_store(t)
            out = t / "must-not-exist.json"
            self.assertEqual(apc.main(["--store", str(spath),
                                       "--catalog", str(cpath),
                                       "--by-error-sig",
                                       "--check", "--json", str(out)]), 2)
            self.assertFalse(out.exists())


if __name__ == "__main__":
    unittest.main()
