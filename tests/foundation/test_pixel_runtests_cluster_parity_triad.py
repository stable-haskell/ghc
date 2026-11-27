# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 triad: runtests JUnit cluster-diff parity.

Batch 38 Slot 7B.  Upstream ``runtests.py`` JUnit + ``--summary-file``
ingest must preserve per-test ``details`` / ``extra_errmsg_normaliser``
(``em``) fidelity and feed identically into
``scripts/analyze_pixel_clusters.py --by-error-sig``,
``--compare-facets`` auto-summary, and
``scripts/generate_remediation_backlog.py``: zero dropped verdicts,
fail-closed refusal on malformed XML / mismatch catalog.

Legs: (regression) successive runtests ingests (prev PASS, latest FAIL
with JUnit diagnostic text) cluster by error signature and surface a P2
backlog regression carrying the detail note; (positive) details survive
``em`` normalization, explicit ``--compare-facets`` diffs count
PASS->FAIL, and a bare ``--summary`` auto-fills the present canonical
pair; (negative) malformed XML, unknown IDs, bad compare specs, and
summary-without-JUnit fail closed.
"""

import importlib.util
import json
import tempfile
import unittest
from pathlib import Path

REPO = Path(__file__).resolve().parents[2]
SCRIPTS = REPO / "scripts"


def _load(name):
    spec = importlib.util.spec_from_file_location(name, SCRIPTS / (name + ".py"))
    mod = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(mod)
    return mod


tpm = _load("testsuite_pixel_matrix")
apc = _load("analyze_pixel_clusters")
backlog = _load("generate_remediation_backlog")


def _catalog():
    return {
        "schema": 1,
        "bands": [{"order": 1, "id": "triad"}],
        "tests": [
            {"id": "s:steady", "b": 1, "s": "s", "n": "steady",
             "r": "compile", "col": 0},
            {"id": "s:flaky", "b": 1, "s": "s", "n": "flaky",
             "r": "compile_and_run", "col": 1},
            {"id": "s:filtered", "b": 1, "s": "s", "n": "filtered",
             "r": "compile", "col": 2,
             "em": [{"f": "grep_errmsg", "needle": "Arity="}]},
        ],
    }


def _junit(status_text, way="normal"):
    return (
        "<testsuites><testsuite id=\"0\" package=\"ghc\">"
        "<testcase classname=\"%(way)s\" name=\"steady(%(way)s)\"/>"
        "<testcase classname=\"%(way)s\" name=\"flaky(%(way)s)\">"
        "<failure type=\"failure\" message=\"exit code\">"
        "%(text)s</failure></testcase>"
        "<testcase classname=\"%(way)s\" name=\"filtered(%(way)s)\">"
        "<failure type=\"failure\" message=\"dump\">"
        "noise line\nArity=ok detail\ntail</failure></testcase>"
        "</testsuite></testsuites>"
        % {"way": way, "text": status_text}
    )


def _junit_pass(way="normal"):
    return (
        "<testsuites><testsuite id=\"0\" package=\"ghc\">"
        "<testcase classname=\"%(way)s\" name=\"steady(%(way)s)\"/>"
        "<testcase classname=\"%(way)s\" name=\"flaky(%(way)s)\"/>"
        "<testcase classname=\"%(way)s\" name=\"filtered(%(way)s)\"/>"
        "</testsuite></testsuites>" % {"way": way}
    )


def _write_store(tmp, c1_runs, c2_runs, target="jvm", way="normal"):
    catalog = _catalog()
    by_id = {t["id"]: t for t in catalog["tests"]}
    c1 = tpm.ingest_runtests(str(c1_runs), by_id, target=target,
                             way=way, commit="c1" * 20,
                             timestamp="2026-01-02T00:00:00Z")[0]
    c2 = tpm.ingest_runtests(str(c2_runs), by_id, target=target,
                             way=way, commit="c2" * 20,
                             timestamp="2026-01-03T00:00:00Z")[0]
    stock = {"run_id": "stock:oracle:normal", "commit": "stock",
             "timestamp": "2026-01-01T00:00:00Z",
             "target": "stock-ghc-oracle", "way": "normal",
             "outcomes": {t["id"]: "PASS" for t in catalog["tests"]}}
    store = {"schema": 1, "runs": [stock, c1, c2]}
    spath = Path(tmp) / "store.json"
    spath.write_text(json.dumps(store), encoding="utf-8")
    cpath = Path(tmp) / "catalog.json"
    cpath.write_text(json.dumps(catalog), encoding="utf-8")
    return spath, cpath


class RuntestsClusterParityRegressionTest(unittest.TestCase):
    """Regression: runtests PASS->FAIL feeds error-sig + backlog."""

    def test_prev_pass_latest_fail_clusters_and_backlogs(self):
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            j1 = root / "j1.xml"
            j1.write_text(_junit_pass(), encoding="utf-8")
            j2 = root / "j2.xml"
            j2.write_text(_junit("exit code 1: stdout mismatch"),
                          encoding="utf-8")
            spath, cpath = _write_store(tmp, j1, j2)
            report = apc.analyze(str(spath), str(cpath), by_error_sig=True)
            sigs = {c["errsig"] for c in report["error_sig_clusters"]}
            # FAIL verdicts normalize to the FAIL family; both failing
            # tests were PASS in the previous run of this facet.
            self.assertIn("FAIL", sigs)
            covered = {t for c in report["error_sig_clusters"]
                       for t in c["members"]}
            self.assertIn("s:flaky", covered)
            self.assertIn("s:filtered", covered)
            items, _meta = backlog._build_testsuite_items(
                json.loads(spath.read_text(encoding="utf-8")))
            regs = [i for i in items if i["kind"] == "regression"]
            by_test = {i["evidence"]["test"]: i for i in regs}
            self.assertIn("s:flaky", by_test)
            # The JUnit diagnostic note travels into the backlog item.
            self.assertIn("detail_note",
                          by_test["s:flaky"]["evidence"])
            self.assertIn("exit code",
                          by_test["s:flaky"]["evidence"]["detail_note"])


class RuntestsClusterParityPositiveTest(unittest.TestCase):
    """Positive (+): details, em fidelity, compare diff, auto-summary."""

    def test_details_preserved_and_pass_has_no_detail(self):
        by_id = {t["id"]: t for t in _catalog()["tests"]}
        with tempfile.TemporaryDirectory() as tmp:
            junit = Path(tmp) / "j.xml"
            junit.write_text(_junit("boom"), encoding="utf-8")
            runs = tpm.ingest_runtests(str(junit), by_id,
                                       target="jvm", way="normal")
            details = runs[0]["details"]
            self.assertIn("s:flaky", details)
            self.assertNotIn("s:steady", details)
            self.assertIn("boom", details["s:flaky"])

    def test_em_grep_normaliser_narrows_detail(self):
        by_id = {t["id"]: t for t in _catalog()["tests"]}
        with tempfile.TemporaryDirectory() as tmp:
            junit = Path(tmp) / "j.xml"
            junit.write_text(_junit("boom"), encoding="utf-8")
            runs = tpm.ingest_runtests(str(junit), by_id,
                                       target="jvm", way="normal")
            # Only the Arity= line survives the catalog grep_errmsg.
            self.assertEqual(runs[0]["details"]["s:filtered"],
                             "Arity=ok detail\n")
            # Unknown em shapes fail closed, never silently passed.
            bad = dict(by_id["s:filtered"])
            bad["em"] = [{"f": "bogus_filter", "needle": "x"}]
            with self.assertRaises(ValueError):
                tpm._apply_em_filters("x", bad)

    def test_explicit_compare_facets_counts_pass_to_fail(self):
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            catalog = {"tests": [
                {"id": "s:a", "n": "a", "r": "compile"},
                {"id": "s:b", "n": "b", "r": "compile"},
            ]}
            cpath = root / "catalog.json"
            cpath.write_text(json.dumps(catalog), encoding="utf-8")
            by_id = {t["id"]: t for t in catalog["tests"]}
            base_j = root / "base.xml"
            base_j.write_text(
                "<testsuites><testsuite>"
                "<testcase classname=\"normal\" name=\"a(normal)\"/>"
                "<testcase classname=\"normal\" name=\"b(normal)\"/>"
                "</testsuite></testsuites>", encoding="utf-8")
            other_j = root / "other.xml"
            other_j.write_text(
                "<testsuites><testsuite>"
                "<testcase classname=\"O2\" name=\"a(O2)\"/>"
                "<testcase classname=\"O2\" name=\"b(O2)\">"
                "<failure type=\"failure\">boom</failure>"
                "</testcase></testsuite></testsuites>", encoding="utf-8")
            base = tpm.ingest_runtests(str(base_j), by_id, target="jvm",
                                       way="normal", commit="b1" * 20,
                                       timestamp="2026-01-02T00:00:00Z")[0]
            other = tpm.ingest_runtests(str(other_j), by_id, target="jvm",
                                        way="O2", commit="b1" * 20,
                                        timestamp="2026-01-02T00:00:00Z")[0]
            stock = {"run_id": "stock:oracle", "commit": "stock",
                     "timestamp": "2026-01-01T00:00:00Z",
                     "target": "stock-ghc-oracle", "way": "normal",
                     "outcomes": {"s:a": "PASS", "s:b": "PASS"}}
            store = {"schema": 1, "runs": [stock, base, other]}
            spath = root / "store.json"
            spath.write_text(json.dumps(store), encoding="utf-8")
            report = apc.analyze(str(spath), str(cpath),
                                 compare_facets=("jvm/normal=jvm/O2",))
            self.assertEqual(len(report["cross_facets"]), 1)
            cross = report["cross_facets"][0]
            self.assertEqual(cross["counts"]["pass_to_fail"], 1)
            self.assertEqual(cross["pass_to_fail"], ["s:b"])
            compact = apc.summarize(report)
            self.assertEqual(compact["cross_facets"][0]["pass_to_fail"], 1)

    def test_bare_summary_autofills_present_canonical_pair(self):
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            catalog = {"tests": [{"id": "s:a", "n": "a",
                                        "r": "compile"}]}
            cpath = root / "catalog.json"
            cpath.write_text(json.dumps(catalog), encoding="utf-8")
            by_id = {t["id"]: t for t in catalog["tests"]}
            stock = {"run_id": "stock:oracle", "commit": "stock",
                     "timestamp": "2026-01-01T00:00:00Z",
                     "target": "stock-ghc-oracle", "way": "normal",
                     "outcomes": {"s:a": "PASS"}}
            runs = [stock]
            for target, way in (("jvm-temurin", "normal"),
                                ("jvm-temurin", "O2")):
                junit = root / ("j-%s-%s.xml" % (target, way))
                junit.write_text(
                    "<testsuites><testsuite>"
                    "<testcase classname=\"%(w)s\" name=\"a(%(w)s)\"/>"
                    "</testsuite></testsuites>" % {"w": way},
                    encoding="utf-8")
                runs.extend(tpm.ingest_runtests(
                    str(junit), by_id, target=target, way=way,
                    commit="cc" * 20, timestamp="2026-01-02T00:00:00Z"))
            spath = root / "store.json"
            spath.write_text(json.dumps({"schema": 1, "runs": runs}),
                             encoding="utf-8")
            self.assertEqual(
                apc.default_compare_specs(
                    json.loads(spath.read_text(encoding="utf-8"))["runs"]),
                ["jvm-temurin/normal=jvm-temurin/O2"])
            out = root / "summary.json"
            self.assertEqual(apc.main(["--store", str(spath),
                                       "--catalog", str(cpath),
                                       "--summary", str(out)]), 0)
            compact = json.loads(out.read_text(encoding="utf-8"))
            self.assertEqual(len(compact["cross_facets"]), 1)
            self.assertEqual(compact["cross_facets"][0]["spec"],
                             "jvm-temurin/normal=jvm-temurin/O2")
            # Explicit-only outputs stay empty without a request.
            self.assertEqual(apc.analyze(
                str(spath), str(cpath))["cross_facets"], [])


class RuntestsClusterParityNegativeTest(unittest.TestCase):
    """Negative (-): corrupt inputs fail closed, nothing dropped."""

    def test_malformed_junit_fails_closed(self):
        by_id = {t["id"]: t for t in _catalog()["tests"]}
        with tempfile.TemporaryDirectory() as tmp:
            bad = Path(tmp) / "bad.xml"
            bad.write_text("<testsuites><testcase", encoding="utf-8")
            with self.assertRaises(ValueError) as ctx:
                tpm.ingest_runtests(str(bad), by_id)
            self.assertIn("malformed JUnit XML", str(ctx.exception))

    def test_unknown_test_ids_fail_closed(self):
        by_id = {t["id"]: t for t in _catalog()["tests"]}
        with tempfile.TemporaryDirectory() as tmp:
            junit = Path(tmp) / "j.xml"
            junit.write_text(
                "<testsuites><testsuite>"
                "<testcase classname=\"normal\" name=\"Nope(normal)\"/>"
                "</testsuite></testsuites>", encoding="utf-8")
            with self.assertRaises(ValueError) as ctx:
                tpm.ingest_runtests(str(junit), by_id)
            self.assertIn("unknown runtests test IDs", str(ctx.exception))

    def test_bad_compare_facet_fails_closed(self):
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            j1 = root / "j1.xml"
            j1.write_text(_junit_pass(), encoding="utf-8")
            j2 = root / "j2.xml"
            j2.write_text(_junit("boom"), encoding="utf-8")
            spath, cpath = _write_store(tmp, j1, j2)
            with self.assertRaises(apc.StoreError):
                apc.analyze(str(spath), str(cpath),
                            compare_facets=("not-a-spec",))
            self.assertEqual(apc.main(["--store", str(spath),
                                       "--catalog", str(cpath),
                                       "--compare-facets", "a/b/c=d",
                                       "--check"]), 2)

    def test_summary_without_junit_refused(self):
        with tempfile.TemporaryDirectory() as tmp:
            out = Path(tmp) / "runs.json"
            catalog = Path(tmp) / "catalog.json"
            catalog.write_text(json.dumps(_catalog()), encoding="utf-8")
            summary = Path(tmp) / "summary.txt"
            summary.write_text("Unexpected failures:\n", encoding="utf-8")
            with self.assertRaises(SystemExit) as ctx:
                tpm.main(["ingest", "--catalog", str(catalog),
                          "--runtests-summary", str(summary),
                          "--target", "jvm", "--way", "normal",
                          "--out", str(out)])
            self.assertIn("--from-runtests", str(ctx.exception))


if __name__ == "__main__":
    unittest.main()
