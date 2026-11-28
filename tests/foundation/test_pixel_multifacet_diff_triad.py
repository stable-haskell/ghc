# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 triad for the pixel cross-facet differential matrix.

Regression: the real ``testsuite-pixel-normal`` store compares
``jvm-temurin/normal`` vs ``jvm-temurin/O2`` deterministically (pure -O2
optimization/lowering regressions) and the analyzer/viewer/markdown
projections agree byte-for-byte.  Positive (+): synthetic
normal/O2/graal stores exercise PASS->FAIL/FAIL:COMPILE regressions,
FAIL*->PASS fixes, VM/JIT divergences, identical facets, spec
normalization, and the viewer drilldown panel.  Negative (-): unknown
facets, malformed specs, and corrupt run stores fail closed on every
entry point (library, ``--check`` CLI, and ``render-html``).
"""

import importlib.util
import io
import json
import unittest
from contextlib import redirect_stdout
from pathlib import Path

REPO = Path(__file__).resolve().parents[2]
SCRIPTS = REPO / "scripts"
STORE = REPO / "docs" / "reports" / "testsuite-pixel-normal.json"
CATALOG = REPO / "docs" / "testing" / "testsuite-catalog.json"

O2_SPEC = "jvm-temurin/normal=jvm-temurin/O2"
GRAAL_SPEC = "jvm-temurin/normal=jvm-graal/normal"


def _load(name):
    spec = importlib.util.spec_from_file_location(name, SCRIPTS / (name + ".py"))
    mod = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(mod)
    return mod


apc = _load("analyze_pixel_clusters")
tpm = _load("testsuite_pixel_matrix")


def _synthetic(tmp):
    """Write a three-facet synthetic store + catalog; return paths.

    t0 regresses normal->O2 (PASS->FAIL); t1 regresses harder
    (PASS->FAIL:COMPILE) and also diverges on graal; t2 is identical
    everywhere; t3 is fixed by O2 (FAIL->PASS); t4 only diverges on
    graal (the VM/JIT signal); t5 is identically SKIPPED.
    """
    catalog = {
        "bands": [{"order": 0, "id": "band-a"}],
        "tests": [{"id": "s:t%d" % i, "b": 0, "s": "s",
                   "f": "s/all.T", "l": i + 1, "n": "t%d" % i,
                   "r": "compile"} for i in range(6)],
    }

    def run(rid, commit, ts, target, way, outcomes):
        return {"run_id": rid, "commit": commit, "timestamp": ts,
                "target": target, "way": way, "outcomes": outcomes}

    stock = {t["id"]: "PASS" for t in catalog["tests"]}
    runs = {"schema": 1, "runs": [
        run("stock:oracle:normal", "stock", "2026-01-01T00:00:00Z",
            "stock-ghc-oracle", "normal", dict(stock)),
        run("m:c1:temurin:normal", "c1", "2026-01-02T00:00:00Z",
            "jvm-temurin", "normal",
            {"s:t0": "PASS", "s:t1": "PASS", "s:t2": "PASS",
             "s:t3": "FAIL", "s:t4": "PASS", "s:t5": "SKIPPED"}),
        run("m:c1:temurin:O2", "c1", "2026-01-02T00:00:00Z",
            "jvm-temurin", "O2",
            {"s:t0": "FAIL", "s:t1": "FAIL:COMPILE", "s:t2": "PASS",
             "s:t3": "PASS", "s:t4": "PASS", "s:t5": "SKIPPED"}),
        run("m:c1:graal:normal", "c1", "2026-01-02T00:00:00Z",
            "jvm-graal", "normal",
            {"s:t0": "PASS", "s:t1": "FAIL", "s:t2": "PASS",
             "s:t3": "FAIL", "s:t4": "FAIL", "s:t5": "SKIPPED"}),
    ]}
    spath = tmp / "store.json"
    spath.write_text(json.dumps(runs), encoding="utf-8")
    cpath = tmp / "catalog.json"
    cpath.write_text(json.dumps(catalog), encoding="utf-8")
    return spath, cpath


class RealStoreRegressionTest(unittest.TestCase):
    """Regression leg: the real store's O2 differential matrix is pinned."""

    @classmethod
    def setUpClass(cls):
        cls.report = apc.analyze(str(STORE), str(CATALOG),
                                 compare_facets=(O2_SPEC,))

    def test_compare_spec_recorded_in_meta(self):
        self.assertEqual(self.report["meta"]["compare_facets"], [O2_SPEC])

    def test_o2_regression_counts_pinned(self):
        (cross,) = self.report["cross_facets"]
        self.assertEqual(cross["spec"], O2_SPEC)
        self.assertEqual(cross["label"],
                         "jvm-temurin/normal vs jvm-temurin/O2")
        self.assertEqual(cross["counts"]["compared"], 10796)
        # darwin-4 temurin normal b56 (a285ee726) is the newest normal
        # row vs the darwin-3 true -O2 cutover (7b48a7069a): 2,459
        # divergences (1,078 PASS->FAIL*, 103 FAIL*->PASS).
        self.assertEqual(cross["counts"]["diverged"], 2459)
        self.assertEqual(cross["counts"]["pass_to_fail"], 1078)
        self.assertEqual(cross["counts"]["fail_to_pass"], 103)
        self.assertEqual(cross["counts"]["identical"],
                         10796 - 2459)
        self.assertEqual(cross["base"]["run_id"],
                         "matrix:a285ee726:jvm-temurin:normal")
        self.assertEqual(cross["other"]["run_id"],
                         "matrix:7b48a7069a:jvm-temurin:O2")

    def test_known_o2_regressions_listed(self):
        (cross,) = self.report["cross_facets"]
        self.assertIn("printer:T18052a", cross["pass_to_fail"])
        self.assertEqual(cross["pass_to_fail"],
                         sorted(cross["pass_to_fail"]))
        self.assertEqual(cross["diverged"], sorted(cross["diverged"]))

    def test_analysis_is_deterministic(self):
        again = apc.analyze(str(STORE), str(CATALOG),
                            compare_facets=(O2_SPEC,))
        self.assertEqual(json.dumps(self.report, sort_keys=True),
                         json.dumps(again, sort_keys=True))

    def test_markdown_and_summary_agree(self):
        text = apc.render_markdown(self.report)
        self.assertIn("## Cross-facet: jvm-temurin/normal vs jvm-temurin/O2",
                      text)
        self.assertIn("annotations/should_fail:annfail04", text)
        summary = apc.summarize(self.report)
        (row,) = summary["cross_facets"]
        self.assertEqual(row["spec"], O2_SPEC)
        self.assertEqual(row["diverged"], 2459)
        self.assertEqual(row["pass_to_fail"], 1078)
        self.assertEqual(row["fail_to_pass"], 103)


class SyntheticPositiveTest(unittest.TestCase):
    """Positive (+) leg: valid general, boundary, and corpus-shaped inputs."""

    def test_o2_pair_regressions_and_fixes(self):
        import tempfile
        with tempfile.TemporaryDirectory() as tmp:
            spath, cpath = _synthetic(Path(tmp))
            report = apc.analyze(str(spath), str(cpath),
                                 compare_facets=(O2_SPEC,))
            (cross,) = report["cross_facets"]
            # Pure -O2 lowering regressions: PASS(normal) -> FAIL*(O2).
            self.assertEqual(cross["pass_to_fail"], ["s:t0", "s:t1"])
            self.assertEqual(cross["fail_to_pass"], ["s:t3"])
            self.assertEqual(cross["diverged"], ["s:t0", "s:t1", "s:t3"])
            self.assertEqual(cross["counts"]["compared"], 6)
            by_trans = {(t["from"], t["to"]): t["count"]
                        for t in cross["transitions"]}
            self.assertEqual(by_trans[("PASS", "FAIL")], 1)
            self.assertEqual(by_trans[("PASS", "FAIL:COMPILE")], 1)
            self.assertEqual(by_trans[("FAIL", "PASS")], 1)

    def test_graal_pair_vm_jit_divergences(self):
        import tempfile
        with tempfile.TemporaryDirectory() as tmp:
            spath, cpath = _synthetic(Path(tmp))
            report = apc.analyze(str(spath), str(cpath),
                                 compare_facets=(GRAAL_SPEC,))
            (cross,) = report["cross_facets"]
            self.assertEqual(cross["pass_to_fail"], ["s:t1", "s:t4"])
            self.assertEqual(cross["fail_to_pass"], [])
            self.assertEqual(cross["diverged"], ["s:t1", "s:t4"])

    def test_multiple_specs_keep_order_and_normalize(self):
        import tempfile
        with tempfile.TemporaryDirectory() as tmp:
            spath, cpath = _synthetic(Path(tmp))
            report = apc.analyze(
                str(spath), str(cpath),
                compare_facets=("  " + GRAAL_SPEC + " ", O2_SPEC))
            self.assertEqual([c["spec"] for c in report["cross_facets"]],
                             [GRAAL_SPEC, O2_SPEC])
            self.assertEqual(report["meta"]["compare_facets"],
                             [GRAAL_SPEC, O2_SPEC])

    def test_identical_facets_agree_everywhere(self):
        import tempfile
        with tempfile.TemporaryDirectory() as tmp:
            spath, cpath = _synthetic(Path(tmp))
            report = apc.analyze(
                str(spath), str(cpath),
                compare_facets=("jvm-temurin/normal=jvm-temurin/normal",))
            (cross,) = report["cross_facets"]
            self.assertEqual(cross["counts"]["diverged"], 0)
            self.assertEqual(cross["diverged"], [])
            text = apc.render_markdown(report)
            self.assertIn("No divergences", text)

    def test_check_cli_reports_compare_line(self):
        import tempfile
        with tempfile.TemporaryDirectory() as tmp:
            t = Path(tmp)
            spath, cpath = _synthetic(t)
            buf = io.StringIO()
            with redirect_stdout(buf):
                self.assertEqual(
                    apc.main(["--store", str(spath),
                              "--catalog", str(cpath),
                              "--compare-facets", O2_SPEC,
                              "--compare-facets", GRAAL_SPEC,
                              "--check"]), 0)
            out = buf.getvalue()
            self.assertIn("compare jvm-temurin/normal vs jvm-temurin/O2",
                          out)
            self.assertIn("pass_to_fail=2", out)
            self.assertIn("compare jvm-temurin/normal vs jvm-graal/normal",
                          out)

    def test_auto_specs_split_present_and_skipped(self):
        import tempfile
        with tempfile.TemporaryDirectory() as tmp:
            spath, _ = _synthetic(Path(tmp))
            runs = json.loads(Path(spath).read_text(encoding="utf-8"))
            present, skipped = tpm.auto_cross_specs(runs)
            self.assertEqual(present, [O2_SPEC, GRAAL_SPEC])
            self.assertEqual(skipped, [])
            runs["runs"] = [r for r in runs["runs"]
                            if r["target"] != "jvm-graal"]
            present, skipped = tpm.auto_cross_specs(runs)
            self.assertEqual(present, [O2_SPEC])
            self.assertEqual(skipped, [GRAAL_SPEC])

    def test_viewer_panel_lists_regressions(self):
        import tempfile
        with tempfile.TemporaryDirectory() as tmp:
            t = Path(tmp)
            spath, cpath = _synthetic(t)
            catalog = json.loads(cpath.read_text(encoding="utf-8"))
            runs = json.loads(spath.read_text(encoding="utf-8"))
            report = apc.analyze(str(spath), str(cpath),
                                 compare_facets=(O2_SPEC,))
            html = tpm.render_html(catalog, runs,
                                   cluster_report=report)
            self.assertEqual(html.count('id="crossFacetPanel"'), 1)
            self.assertIn("Cross-Facet Differential Matrix", html)
            self.assertIn("jvm-temurin/normal vs jvm-temurin/O2", html)
            self.assertIn("s:t0", html)
            # Deterministic: re-rendering the same inputs is byte-identical.
            again = tpm.render_html(catalog, runs,
                                    cluster_report=report)
            self.assertEqual(html, again)

    def test_viewer_unavailable_panel_without_comparison(self):
        import tempfile
        with tempfile.TemporaryDirectory() as tmp:
            t = Path(tmp)
            spath, cpath = _synthetic(t)
            catalog = json.loads(cpath.read_text(encoding="utf-8"))
            runs = json.loads(spath.read_text(encoding="utf-8"))
            html = tpm.render_html(catalog, runs, cluster_report=None,
                                   cross_facets=None)
            self.assertEqual(html.count('id="crossFacetPanel"'), 1)
            self.assertIn("comparison unavailable", html)


class NegativeFailClosedTest(unittest.TestCase):
    """Negative (-) leg: corrupt inputs fail closed, never silently."""

    def _write(self, tmp, name, text):
        p = Path(tmp) / name
        p.write_text(text, encoding="utf-8")
        return str(p)

    def test_unknown_facet_refused(self):
        import tempfile
        with tempfile.TemporaryDirectory() as tmp:
            spath, cpath = _synthetic(Path(tmp))
            with self.assertRaises(apc.StoreError):
                apc.analyze(str(spath), str(cpath),
                            compare_facets=("jvm-temurin/normal=jvm-graal/normal2",))
            with self.assertRaises(apc.StoreError):
                apc.analyze(str(spath), str(cpath),
                            compare_facets=("nope/normal=jvm-temurin/O2",))
            buf = io.StringIO()
            with redirect_stdout(buf):
                self.assertEqual(
                    apc.main(["--store", str(spath),
                              "--catalog", str(cpath),
                              "--compare-facets", GRAAL_SPEC,
                              "--compare-facets",
                              "jvm-temurin/normal=nope/normal",
                              "--check"]), 2)

    def test_malformed_specs_refused_without_writing(self):
        import tempfile
        with tempfile.TemporaryDirectory() as tmp:
            t = Path(tmp)
            spath, cpath = _synthetic(t)
            for bad in ("bogus", "a/b/c=d", "=b/c", "a/=b", "a/b=",
                        "a/b", "", "a/b=c", "a=b=c/d"):
                with self.assertRaises(apc.StoreError, msg=bad):
                    apc.analyze(str(spath), str(cpath),
                                compare_facets=(bad,))
                out = t / "must-not-exist.json"
                self.assertEqual(
                    apc.main(["--store", str(spath),
                              "--catalog", str(cpath),
                              "--compare-facets", bad,
                              "--json", str(out)]), 2)
                self.assertFalse(out.exists())

    def test_corrupt_store_with_compare_refused(self):
        import tempfile
        with tempfile.TemporaryDirectory() as tmp:
            bad = self._write(tmp, "bad.json", "{not json")
            with self.assertRaises(apc.StoreError):
                apc.analyze(bad, None, compare_facets=(O2_SPEC,))
            spath, _ = _synthetic(Path(tmp))
            doc = json.loads(Path(spath).read_text(encoding="utf-8"))
            doc["runs"][1]["outcomes"]["s:t0"] = "BOGUS_STATUS"
            bogus = self._write(tmp, "bogus.json", json.dumps(doc))
            with self.assertRaises(apc.StoreError):
                apc.analyze(bogus, None, compare_facets=(O2_SPEC,))

    def test_render_html_explicit_unknown_facet_fails_closed(self):
        import tempfile
        with tempfile.TemporaryDirectory() as tmp:
            t = Path(tmp)
            spath, cpath = _synthetic(t)
            out = t / "out.html"
            with self.assertRaises(SystemExit):
                tpm.cmd_render_html(type("Args", (), {
                    "catalog": str(cpath), "runs": str(spath),
                    "out": str(out), "title": "t",
                    "compare_facets": [GRAAL_SPEC,
                                       "jvm-temurin/normal=nope/normal"],
                })())
            self.assertFalse(out.exists())

    def test_render_html_baseline_less_store_still_compares(self):
        import tempfile
        with tempfile.TemporaryDirectory() as tmp:
            t = Path(tmp)
            spath, cpath = _synthetic(t)
            doc = json.loads(Path(spath).read_text(encoding="utf-8"))
            # Drop the stock baseline: clusters are unavailable but the
            # cross-facet matrix needs no baseline.
            doc["runs"] = [r for r in doc["runs"]
                           if r["target"] != "stock-ghc-oracle"]
            nostock = t / "nostock.json"
            nostock.write_text(json.dumps(doc), encoding="utf-8")
            out = t / "out.html"
            tpm.cmd_render_html(type("Args", (), {
                "catalog": str(cpath), "runs": str(nostock),
                "out": str(out), "title": "t",
            })())
            html = out.read_text(encoding="utf-8")
            self.assertIn("missing stock-ghc-oracle baseline", html)
            self.assertIn("Cross-Facet Differential Matrix", html)
            self.assertIn("jvm-temurin/normal vs jvm-temurin/O2", html)
            self.assertIn("s:t0", html)


if __name__ == "__main__":
    unittest.main()
