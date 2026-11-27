# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 triad for the pixel matrix UI/UX pass.

Regression: the real ``testsuite-pixel-normal`` rendering carries exactly
one run-summary section per kind (no duplicates), the self-explanatory
legend/howto/cluster panels, and zero external fetches.  Positive:
synthetic stores render legend + cluster panels (including the empty and
unavailable cases).  Negative: corrupt stores fail closed, never rendering
fabricated clusters or pixels.
"""

import importlib.util
import json
import unittest
from pathlib import Path

REPO = Path(__file__).resolve().parents[2]
SCRIPTS = REPO / "scripts"
CATALOG = REPO / "docs" / "testing" / "testsuite-catalog.json"
STORE = REPO / "docs" / "reports" / "testsuite-pixel-normal.json"


def _load(name):
    spec = importlib.util.spec_from_file_location(name, SCRIPTS / (name + ".py"))
    mod = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(mod)
    return mod


tpm = _load("testsuite_pixel_matrix")
apc = _load("analyze_pixel_clusters")

# Static single-instance sections: exactly one per rendered page.  A second
# copy of any of these is a duplicate run-summary card by another name.
SINGLE_IDS = ("id=\"howto\"", "id=\"clusterPanel\"", "id=\"legend\"",
              "id=\"compCard\"", "id=\"kpiPass\"", "id=\"kpiParity\"",
              "id=\"kpiCommit\"", "id=\"kpiScope\"", "id=\"matrixWrap\"",
              "id=\"bands\"")

# Any of these in the bytes means the "standalone" report phones home.
# Lane 46: the unified cockpit nav adds same-directory sibling links
# (href="...-dashboard.html"); only remote href targets count as external.
EXTERNAL_MARKERS = ("src=", 'href="http', "<link", "@import", "url(http",
                    "http://", "https://", "cdn.")


def _synthetic(tmp):
    """Write a tiny catalog + run store; return (catalog, runs, report)."""
    catalog = {"bands": [{"order": 0, "id": "band-a"}],
               "tests": [{"id": "s:t%d" % i, "b": 0, "s": "s",
                           "f": "s/all.T", "l": i + 1, "n": "t%d" % i,
                           "r": "compile" if i == 0 else "compile_and_run"}
                          for i in range(3)]}

    def run(rid, commit, ts, target, way, outcomes):
        return {"run_id": rid, "commit": commit, "timestamp": ts,
                "target": target, "way": way, "outcomes": outcomes}

    stock = {t["id"]: "PASS" for t in catalog["tests"]}
    runs = {"schema": 1, "runs": [
        run("stock:oracle:normal", "stock", "2026-01-01T00:00:00Z",
            "stock-ghc-oracle", "normal", dict(stock)),
        run("m:c1:jvm:normal", "c1", "2026-01-02T00:00:00Z",
            "jvm", "normal",
            {"s:t0": "FAIL:COMPILE", "s:t1": "PASS", "s:t2": "FAIL"}),
        run("m:c2:jvm:normal", "c2", "2026-01-03T00:00:00Z",
            "jvm", "normal",
            {"s:t0": "FAIL:COMPILE", "s:t1": "PASS", "s:t2": "PASS"}),
    ]}
    spath = tmp / "store.json"
    spath.write_text(json.dumps(runs), encoding="utf-8")
    cpath = tmp / "catalog.json"
    cpath.write_text(json.dumps(catalog), encoding="utf-8")
    catalog = json.loads(cpath.read_text(encoding="utf-8"))
    runs = json.loads(spath.read_text(encoding="utf-8"))
    return catalog, runs, apc.analyze(str(spath), str(cpath))


class RealStoreRegressionTest(unittest.TestCase):
    """Regression leg: the real report renders complete, once, standalone."""

    @classmethod
    def setUpClass(cls):
        catalog = json.loads(CATALOG.read_text(encoding="utf-8"))
        runs = json.loads(STORE.read_text(encoding="utf-8"))
        cls.report = apc.analyze(str(STORE), str(CATALOG))
        cls.html = tpm.render_html(catalog, runs, cluster_report=cls.report)

    def test_zero_duplicate_sections(self):
        for marker in SINGLE_IDS:
            self.assertEqual(self.html.count(marker), 1, marker)
        self.assertEqual(self.html.count("<table"), 0)

    def test_zero_external_fetches(self):
        for marker in EXTERNAL_MARKERS:
            self.assertEqual(self.html.count(marker), 0, marker)

    def test_legend_explains_every_abbreviation(self):
        for code in ("PASS", "FAIL", "EXPECTED_BROKEN", "UNEXPECTED_PASS",
                     "BLOCKED", "SKIPPED", "NOT_RUN",
                     "FAIL:COMPILE", "TIMEOUT"):
            self.assertIn(code, self.html)
        # Chart-only splits are labelled as chart-only, with tooltips.
        self.assertIn("chart-only", self.html)
        self.assertIn("would not compile", self.html)
        self.assertIn("timed out", self.html)

    def test_howto_covers_ways_and_metrics(self):
        self.assertIn("How to read this page", self.html)
        lowered = self.html.lower()
        for label in ("normal (-o0)", "opt (-o1)", "o2 (-o2)"):
            self.assertIn(label, lowered)
        for phrase in ("stock parity", "greening vs prior",
                       "why the non-green pixels exist"):
            self.assertIn(phrase, lowered)

    def test_cluster_panel_surfaces_root_causes(self):
        self.assertIn("Open Cluster Root-Cause Summary", self.html)
        self.assertIn("Parity per facet", self.html)
        n_open = sum(1 for c in self.report["clusters"]
                     if c["status"] == "open")
        self.assertIn("%d open cluster" % n_open, self.html)
        top = self.report["clusters"][0]
        self.assertIn(top["suite_top"], self.html)
        # Static HTML escapes ">", so decode the transition for the check.
        self.assertIn(top["transition"].replace(">", "&gt;"), self.html)

    def test_render_is_deterministic(self):
        catalog = json.loads(CATALOG.read_text(encoding="utf-8"))
        runs = json.loads(STORE.read_text(encoding="utf-8"))
        again = tpm.render_html(catalog, runs, cluster_report=self.report)
        self.assertEqual(self.html, again)


class SyntheticPositiveTest(unittest.TestCase):
    """Positive (+) leg: synthetic payloads render panels faithfully."""

    def test_synthetic_cluster_panel_lists_open_cluster(self):
        import tempfile
        with tempfile.TemporaryDirectory() as tmp:
            catalog, runs, report = _synthetic(Path(tmp))
            html = tpm.render_html(catalog, runs, cluster_report=report)
            for marker in SINGLE_IDS:
                self.assertEqual(html.count(marker), 1, marker)
            self.assertIn("Open Cluster Root-Cause Summary", html)
            self.assertIn("PASS-&gt;FAIL:COMPILE", html)
            self.assertIn("s:t0", html)
            self.assertIn("How to read this page", html)
            for marker in EXTERNAL_MARKERS:
                self.assertEqual(html.count(marker), 0, marker)

    def test_empty_clusters_render_explicit_all_green(self):
        import tempfile
        with tempfile.TemporaryDirectory() as tmp:
            t = Path(tmp)
            catalog, runs, _ = _synthetic(t)
            for run in runs["runs"]:
                runs["runs"][runs["runs"].index(run)]["outcomes"] = {
                    tid: "PASS" for tid in ("s:t0", "s:t1", "s:t2")}
            store = t / "green.json"
            store.write_text(json.dumps(runs), encoding="utf-8")
            cpath = t / "catalog.json"
            cpath.write_text(json.dumps(catalog), encoding="utf-8")
            report = apc.analyze(str(store), str(cpath))
            self.assertEqual(report["clusters"], [])
            html = tpm.render_html(catalog, runs, cluster_report=report)
            self.assertEqual(html.count("id=\"clusterPanel\""), 1)
            self.assertIn("No open stock-PASS", html)

    def test_missing_report_renders_refusal_not_fabrication(self):
        import tempfile
        with tempfile.TemporaryDirectory() as tmp:
            catalog, runs, _ = _synthetic(Path(tmp))
            html = tpm.render_html(catalog, runs, cluster_report=None)
            self.assertEqual(html.count("id=\"clusterPanel\""), 1)
            self.assertIn("cluster analysis unavailable", html)
            self.assertNotIn("s:t0", html.split("clusterPanel")[1])


class NegativeFailClosedTest(unittest.TestCase):
    """Negative (-) leg: corrupt stores fail closed, never render."""

    def _write(self, tmp, name, text):
        p = Path(tmp) / name
        p.write_text(text, encoding="utf-8")
        return p

    def test_corrupt_store_refuses_analysis(self):
        import tempfile
        with tempfile.TemporaryDirectory() as tmp:
            t = Path(tmp)
            bad = self._write(t, "bad.json", "{not json")
            with self.assertRaises(apc.StoreError):
                apc.analyze(str(bad), None)
            catalog, runs, _ = _synthetic(t)
            doc = json.loads((t / "store.json").read_text(encoding="utf-8"))
            doc["runs"].append(dict(doc["runs"][0]))
            dup = self._write(t, "dup.json", json.dumps(doc))
            with self.assertRaises(apc.StoreError):
                apc.analyze(str(dup), None)
            doc["runs"] = [r for r in doc["runs"]
                           if r["target"] != "stock-ghc-oracle"]
            nostock = self._write(t, "nostock.json", json.dumps(doc))
            with self.assertRaises(apc.StoreError):
                apc.analyze(str(nostock), None)

    def test_unknown_status_refuses_render(self):
        import tempfile
        with tempfile.TemporaryDirectory() as tmp:
            catalog, runs, _ = _synthetic(Path(tmp))
            runs["runs"][1]["outcomes"]["s:t0"] = "BOGUS_STATUS"
            with self.assertRaises(ValueError):
                tpm.render_html(catalog, runs, cluster_report=None)

    def test_render_html_cli_refuses_corrupt_store(self):
        import tempfile
        with tempfile.TemporaryDirectory() as tmp:
            t = Path(tmp)
            catalog, _, _ = _synthetic(t)
            cpath = t / "catalog.json"
            cpath.write_text(json.dumps(catalog), encoding="utf-8")
            corrupt = self._write(t, "corrupt.json", "{not json")
            out = t / "out.html"
            with self.assertRaises(SystemExit):
                tpm.cmd_render_html(type("Args", (), {
                    "catalog": str(cpath), "runs": str(corrupt),
                    "out": str(out), "title": "t"})())
            self.assertFalse(out.exists())


if __name__ == "__main__":
    unittest.main()
