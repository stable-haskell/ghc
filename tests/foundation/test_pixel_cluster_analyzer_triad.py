# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 triad for the pixel cluster root-cause analyzer."""

import importlib.util
import json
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


def _live_facets(store):
    """Non-stock ``(target, way)`` facets in first-seen store order."""
    facets = []
    for run in store["runs"]:
        if apc.is_stock_target(run.get("target")):
            continue
        key = (run.get("target"), run.get("way"))
        if key not in facets:
            facets.append(key)
    return facets


def _synthetic(tmp, catalog_tests=("compile", "compile_and_run")):
    """Write a two-facet, two-commit synthetic store + catalog; return paths."""
    tests = []
    for i, runner in enumerate(catalog_tests):
        tests.append({"id": "s:t%d" % i, "r": runner})
    tests.append({"id": "s:t9", "r": "compile"})
    catalog = {"tests": tests}
    cpath = tmp / "catalog.json"
    cpath.write_text(json.dumps(catalog), encoding="utf-8")

    def run(rid, commit, ts, target, way, outcomes):
        return {"run_id": rid, "commit": commit, "timestamp": ts,
                "target": target, "way": way, "outcomes": outcomes}

    stock = {t["id"]: "PASS" for t in tests}
    store = {"schema": 1, "runs": [
        run("stock:oracle:normal", "stock", "2026-01-01T00:00:00Z",
            "stock-ghc-oracle", "normal", dict(stock)),
        run("m:c1:jvm:normal", "c1", "2026-01-02T00:00:00Z",
            "jvm", "normal",
            {"s:t0": "FAIL:COMPILE", "s:t1": "PASS", "s:t9": "FAIL"}),
        run("m:c2:jvm:normal", "c2", "2026-01-03T00:00:00Z",
            "jvm", "normal",
            {"s:t0": "FAIL:COMPILE", "s:t1": "FAIL", "s:t9": "PASS"}),
        run("m:c1:jvm:optasm", "c1", "2026-01-02T00:00:00Z",
            "jvm", "optasm",
            {"s:t0": "PASS", "s:t1": "BLOCKED", "s:t9": "SKIPPED"}),
    ]}
    spath = tmp / "store.json"
    spath.write_text(json.dumps(store), encoding="utf-8")
    return spath, cpath


class RealStoreRegressionTest(unittest.TestCase):
    """Regression leg: the real store analyzes deterministically."""

    @classmethod
    def setUpClass(cls):
        cls.report = apc.analyze(str(STORE), str(CATALOG))

    def test_facets_and_stock_baseline_pinned(self):
        store = json.loads(STORE.read_text(encoding="utf-8"))
        live = _live_facets(store)
        self.assertEqual(self.report["meta"]["facets"],
                         sorted("%s:%s" % key for key in live))
        # Canonical variant keys only: the legacy jvm-graal / jvm-temurin
        # labels are gone from the live store.
        targets = {key[0] for key in live}
        self.assertTrue(targets, "live store has no non-stock facets")
        self.assertTrue(targets <= set(tpm.CANONICAL_VARIANT_KEYS), targets)
        self.assertTrue({"graal-jar", "temurin-jar"} <= targets)
        self.assertEqual(self.report["meta"]["stock_run_id"],
                         "runtests:stock-ghc-9.14.1:normal")
        baseline = apc.pick_stock_baseline(store["runs"])
        stock_pass = sum(1 for status in baseline["outcomes"].values()
                         if status == "PASS")
        for facet in self.report["parity"]:
            self.assertEqual(facet["runs"][0]["vs_stock"]["stock_pass"],
                             stock_pass)

    def test_determinism_byte_identical(self):
        again = apc.analyze(str(STORE), str(CATALOG))
        self.assertEqual(
            json.dumps(self.report, sort_keys=True),
            json.dumps(again, sort_keys=True))

    def test_per_facet_commits_and_regressed_match_store(self):
        # Commit counts now reach 5 (stock-stable-ghc:normal), and the old
        # monotonic-nonincreasing trend no longer holds live
        # (stock-stable-ghc:optasm runs [15, 15, 18, 34, 18]): pin the
        # exact per-facet run counts plus an independent recount of every
        # reported regressed_fail tally and the parity partition invariant
        # (every vs_stock bucket sums to stock_pass) instead.
        store = json.loads(STORE.read_text(encoding="utf-8"))
        baseline = apc.pick_stock_baseline(store["runs"])
        stock_pass_ids = {tid for tid, status in baseline["outcomes"].items()
                          if status == "PASS"}
        by_facet = {}
        for run in store["runs"]:
            if apc.is_stock_target(run.get("target")):
                continue
            by_facet.setdefault((run["target"], run["way"]), []).append(run)
        got = {(f["target"], f["way"]): f for f in self.report["parity"]}
        self.assertEqual(set(got), set(by_facet))
        buckets = ("matched_pass", "regressed_fail", "blocked", "skipped",
                   "expected_broken", "unexpected_pass", "not_run")
        by_run_id = {r["run_id"]: r for r in store["runs"]}
        for key, facet_runs in by_facet.items():
            facet = got[key]
            self.assertEqual(facet["commits"], len(facet_runs), key)
            self.assertEqual(len(facet["runs"]), len(facet_runs), key)
            if len(facet_runs) == 1:
                self.assertIsNone(facet["runs"][0]["delta_vs_prev"], facet)
                continue
            for row in facet["runs"][1:]:
                self.assertIsNotNone(row["delta_vs_prev"], row)
            for row in facet["runs"]:
                run = by_run_id[row["run_id"]]
                vs = row["vs_stock"]
                self.assertEqual(vs["stock_pass"], len(stock_pass_ids),
                                 (key, row["run_id"]))
                self.assertEqual(
                    vs["regressed_fail"],
                    sum(1 for tid in stock_pass_ids
                        if run["outcomes"].get(tid) in apc.REGRESSED),
                    (key, row["run_id"]))
                self.assertEqual(
                    sum(vs[bucket] for bucket in buckets), vs["stock_pass"],
                    (key, row["run_id"]))

    def test_clusters_cover_latest_regressions(self):
        for facet in self.report["parity"]:
            latest = facet["runs"][-1]["vs_stock"]["regressed_fail"]
            grouped = sum(c["count"] for c in self.report["clusters"]
                          if c["target"] == facet["target"]
                          and c["way"] == facet["way"])
            self.assertEqual(grouped, latest, facet)
        self.assertTrue(all(c["status"] == "open"
                            for c in self.report["clusters"]))


class SyntheticPositiveTest(unittest.TestCase):
    """Positive (+) leg: multi-facet / multi-commit synthetic matrices."""

    def test_parity_deltas_and_transitions(self):
        import tempfile
        with tempfile.TemporaryDirectory() as tmp:
            t = Path(tmp)
            spath, cpath = _synthetic(t)
            report = apc.analyze(str(spath), str(cpath))
            by_facet = {(f["target"], f["way"]): f
                        for f in report["parity"]}
            normal = by_facet[("jvm", "normal")]
            self.assertEqual([r["vs_stock"]["regressed_fail"]
                              for r in normal["runs"]], [2, 2])
            self.assertEqual(normal["runs"][1]["delta_vs_prev"]["pass_delta"],
                             0)
            # c2 fixes t9 but regresses t1: matched drops by one.
            self.assertEqual(
                [r["vs_stock"]["matched_pass"] for r in normal["runs"]],
                [1, 1])
            opt = by_facet[("jvm", "optasm")]
            self.assertEqual(opt["runs"][0]["vs_stock"]["blocked"], 1)
            self.assertEqual(opt["runs"][0]["vs_stock"]["skipped"], 1)

    def test_clusters_group_by_suite_runner_transition(self):
        import tempfile
        with tempfile.TemporaryDirectory() as tmp:
            t = Path(tmp)
            spath, cpath = _synthetic(t)
            report = apc.analyze(str(spath), str(cpath))
            got = {(c["suite_top"], c["runner"], c["transition"]): c["count"]
                   for c in report["clusters"] if c["way"] == "normal"}
            self.assertEqual(got, {("s", "compile", "PASS->FAIL:COMPILE"): 1,
                                   ("s", "compile_and_run", "PASS->FAIL"): 1})

    def test_closed_globs_mark_closed(self):
        import tempfile
        with tempfile.TemporaryDirectory() as tmp:
            t = Path(tmp)
            spath, cpath = _synthetic(t)
            report = apc.analyze(str(spath), str(cpath),
                                 closed_globs=("s:t0",))
            by_key = {(c["runner"], c["transition"]): c
                      for c in report["clusters"] if c["way"] == "normal"}
            compile_cl = by_key[("compile", "PASS->FAIL:COMPILE")]
            self.assertEqual(compile_cl["status"], "closed")
            self.assertEqual(compile_cl["open_count"], 0)
            other = by_key[("compile_and_run", "PASS->FAIL")]
            self.assertEqual(other["status"], "open")

    def test_json_markdown_check_modes(self):
        import tempfile
        with tempfile.TemporaryDirectory() as tmp:
            t = Path(tmp)
            spath, cpath = _synthetic(t)
            jp, mp = t / "r.json", t / "r.md"
            self.assertEqual(
                apc.main(["--store", str(spath), "--catalog", str(cpath),
                          "--json", str(jp), "--markdown", str(mp)]), 0)
            back = json.loads(jp.read_text(encoding="utf-8"))
            self.assertEqual(back["meta"]["facets"],
                             ["jvm:normal", "jvm:optasm"])
            text = mp.read_text(encoding="utf-8")
            self.assertIn("Actionable clusters", text)
            self.assertIn("s", text)
            # --check prints but writes zero files.
            self.assertEqual(
                apc.main(["--store", str(spath), "--catalog", str(cpath),
                          "--check"]), 0)
            self.assertEqual([p.name for p in t.iterdir()
                              if p.suffix in (".json", ".md")
                              and p.name.startswith("r.")],
                             ["r.json", "r.md"])


class NegativeFailClosedTest(unittest.TestCase):
    """Negative (-) leg: corrupt inputs fail closed, never silently."""

    def _write(self, tmp, name, text):
        p = Path(tmp) / name
        p.write_text(text, encoding="utf-8")
        return str(p)

    def test_corrupt_json_refused(self):
        import tempfile
        with tempfile.TemporaryDirectory() as tmp:
            bad = self._write(tmp, "bad.json", "{not json")
            with self.assertRaises(apc.StoreError):
                apc.analyze(bad, None)
            self.assertEqual(apc.main(["--store", bad, "--no-catalog"]), 2)

    def test_missing_stock_baseline_refused(self):
        import tempfile
        with tempfile.TemporaryDirectory() as tmp:
            spath, _ = _synthetic(Path(tmp))
            doc = json.loads(Path(spath).read_text(encoding="utf-8"))
            doc["runs"] = [r for r in doc["runs"]
                           if r["target"] != "stock-ghc-oracle"]
            nostock = self._write(tmp, "nostock.json", json.dumps(doc))
            with self.assertRaises(apc.StoreError):
                apc.analyze(nostock, None)
            self.assertEqual(
                apc.main(["--store", nostock, "--no-catalog", "--check"]), 2)

    def test_duplicate_run_id_refused(self):
        import tempfile
        with tempfile.TemporaryDirectory() as tmp:
            spath, _ = _synthetic(Path(tmp))
            doc = json.loads(Path(spath).read_text(encoding="utf-8"))
            doc["runs"].append(dict(doc["runs"][0]))
            dup = self._write(tmp, "dup.json", json.dumps(doc))
            with self.assertRaises(apc.StoreError):
                apc.analyze(dup, None)

    def test_unknown_status_and_bad_timestamp_refused(self):
        import tempfile
        with tempfile.TemporaryDirectory() as tmp:
            spath, _ = _synthetic(Path(tmp))
            doc = json.loads(Path(spath).read_text(encoding="utf-8"))
            doc["runs"][1]["outcomes"]["s:t0"] = "BOGUS_STATUS"
            bogus = self._write(tmp, "bogus.json", json.dumps(doc))
            with self.assertRaises(apc.StoreError):
                apc.analyze(bogus, None)
            doc["runs"][1]["outcomes"]["s:t0"] = "FAIL"
            doc["runs"][1]["timestamp"] = "not-a-time"
            badts = self._write(tmp, "badts.json", json.dumps(doc))
            with self.assertRaises(apc.StoreError):
                apc.analyze(badts, None)

    def test_empty_catalog_refused(self):
        import tempfile
        with tempfile.TemporaryDirectory() as tmp:
            spath, _ = _synthetic(Path(tmp))
            empty = self._write(tmp, "empty.json", json.dumps({"tests": []}))
            with self.assertRaises(apc.StoreError):
                apc.analyze(str(spath), empty)
            self.assertEqual(apc.main(["--store", str(spath),
                                       "--catalog", empty]), 2)

    def test_check_with_outputs_refused_without_writing(self):
        import tempfile
        with tempfile.TemporaryDirectory() as tmp:
            t = Path(tmp)
            spath, cpath = _synthetic(t)
            out = t / "must-not-exist.json"
            self.assertEqual(apc.main(["--store", str(spath),
                                       "--catalog", str(cpath),
                                       "--check", "--json", str(out)]), 2)
            self.assertFalse(out.exists())


if __name__ == "__main__":
    unittest.main()
