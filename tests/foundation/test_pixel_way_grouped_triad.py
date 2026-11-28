# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Lane 52 INV-QUAL-007 triad: single synchronized sticky-column table.

Positive (+): synthetic multi-way runs (stock/temurin/graal across
normal/optasm/O2, including two stock rows in normal) render in exact
way-group order inside ONE ``<div class="umatrix-scroll">`` wrapping
ONE ``<table class="umatrix-tbl">``: sticky left labels, a shared
directory-band ruler in ``<thead>``, one way ``<tbody>`` per group
with a clean ``<tr class="uway-row">`` header (no literal
``===``/``---``), one ``<tr class="urow">`` per run with its own
``height="1"`` canvas, the Fit/2x/4x zoom, the Diff-vs-Stock toggle,
and a uniform structured SUMMARY hover block on every stock, temurin,
and graal row (verbatim when from ``runtests.py``, identically
formatted from exact counts otherwise).

Negative (-): a way with no ingested stock baseline renders a clean
muted placeholder row above the row-border dashed divider without
shifting the JVM rows; corrupt or empty runs fail closed.

Regression: the real ``docs/reports/testsuite-pixel-normal.html``
renders cleanly, passes ``scripts/check_dashboard_js.py``
(``node --check``), both panels render structured tables, and the
existing pixel-matrix + dashboard-chrome suites stay green.
"""

import importlib.util
import json
import re
import subprocess
import sys
import unittest
from pathlib import Path

REPO = Path(__file__).resolve().parents[2]
SCRIPTS = REPO / "scripts"
CATALOG = REPO / "docs" / "testing" / "testsuite-catalog.json"
RUNS_JSON = REPO / "docs" / "reports" / "testsuite-pixel-normal.json"
RENDERED_HTML = REPO / "docs" / "reports" / "testsuite-pixel-normal.html"


def _load(name):
    spec = importlib.util.spec_from_file_location(name, SCRIPTS / (name + ".py"))
    mod = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(mod)
    return mod


tpm = _load("testsuite_pixel_matrix")


def _mini_catalog():
    return {
        "bands": [{"order": 1, "id": "b-one"}],
        "tests": [
            {"id": "s:a", "b": 1, "s": "s", "f": "s/all.T",
             "l": 1, "n": "a", "r": "compile", "col": 0},
            {"id": "s:b", "b": 1, "s": "s", "f": "s/all.T",
             "l": 2, "n": "b", "r": "compile", "col": 1},
            {"id": "s:c", "b": 1, "s": "s", "f": "s/all.T",
             "l": 3, "n": "c", "r": "compile", "col": 2},
            {"id": "s:d", "b": 1, "s": "s", "f": "s/all.T",
             "l": 4, "n": "d", "r": "compile", "col": 3},
        ],
    }


def _run(rid, commit, ts, target, way, outcomes, summary=None):
    run = {"run_id": rid, "commit": commit, "timestamp": ts,
           "target": target, "way": way, "outcomes": outcomes}
    if summary is not None:
        run["summary_text"] = summary
        run["summary_source"] = "runtests"
    return run


def _multiway():
    runs_data = {"runs": [
        _run("s0", "aaaaaaaaaaaaaaaa", "2026-01-01T00:00:00+00:00",
             "stock-ghc-oracle", "normal",
             {"s:a": "PASS", "s:b": "PASS",
              "s:c": "FAIL", "s:d": "PASS"},
             summary="OVERALL SUMMARY stock normal first"),
        _run("s0b", "bbbbbbbbbbbbbbbb", "2026-01-02T00:00:00+00:00",
             "stock-ghc-oracle", "normal",
             {"s:a": "PASS", "s:b": "FAIL",
              "s:c": "FAIL", "s:d": "PASS"},
             summary="OVERALL SUMMARY stock normal second"),
        _run("n1", "1111111111111111", "2026-01-03T00:00:00+00:00",
             "jvm-temurin", "normal",
             {"s:a": "PASS", "s:b": "PASS",
              "s:c": "NOT_RUN", "s:d": "PASS"}),
        _run("n2", "2222222222222222", "2026-01-04T00:00:00+00:00",
             "jvm-temurin", "normal",
             {"s:a": "PASS", "s:b": "PASS",
              "s:c": "PASS", "s:d": "PASS"}),
        _run("g1", "3333333333333333", "2026-01-05T00:00:00+00:00",
             "jvm-graal", "normal",
             {"s:a": "FAIL", "s:b": "PASS",
              "s:c": "PASS", "s:d": "PASS"}),
        _run("o1", "4444444444444444", "2026-01-06T00:00:00+00:00",
             "jvm-temurin", "optasm",
             {"s:a": "PASS", "s:b": "PASS",
              "s:c": "PASS", "s:d": "PASS"}),
        _run("t1", "5555555555555555", "2026-01-07T00:00:00+00:00",
             "jvm-temurin", "O2",
             {"s:a": "PASS", "s:b": "FAIL",
              "s:c": "PASS", "s:d": "PASS"}),
    ]}
    return _mini_catalog(), runs_data


def _unified_section(doc):
    start = doc.index('id="unifiedMatrix"')
    return doc[start:doc.index("</section>", start)]


class UnifiedPositiveTest(unittest.TestCase):
    def test_way_groups_in_canonical_order(self):
        catalog, runs_data = _multiway()
        groups = tpm.unified_way_groups(runs_data)
        self.assertEqual([k for k, _ in groups],
                         ["normal", "opt", "O2"])
        by_key = dict(groups)
        self.assertEqual(
            [r["run_id"] for r in by_key["normal"]],
            ["s0", "s0b", "n1", "n2", "g1"])
        self.assertEqual(
            [r["run_id"] for r in by_key["opt"]], ["o1"])
        self.assertEqual(
            [r["run_id"] for r in by_key["O2"]], ["t1"])
        self.assertEqual(tpm.way_group_key("opt"), "opt")
        self.assertEqual(tpm.way_group_key("optasm"), "opt")
        self.assertEqual(tpm.way_group_key("normal"), "normal")
        self.assertEqual(tpm.way_group_key("O2"), "O2")
        self.assertEqual(tpm.way_group_key("threaded1"), "threaded1")
        self.assertEqual(tpm.way_group_title("normal"),
                         "Normal \u00b7 -O0")
        self.assertEqual(tpm.way_group_title("opt"),
                         "Opt / Optasm \u00b7 -O1")
        self.assertEqual(tpm.way_group_title("O2"), "O2 \u00b7 -O2")

    def test_no_literal_heading_or_divider_runs(self):
        catalog, runs_data = _multiway()
        doc = tpm.render_html(catalog, runs_data)
        section = _unified_section(doc)
        for token in ("=== normal (-O0) ===",
                      "=== opt / optasm (-O1) ===",
                      "=== O2 (-O2) ==="):
            self.assertNotIn(token, doc)
        for head in re.findall(r'<tr class="uway-row".*?</tr>',
                               section, re.S):
            self.assertNotIn("===", head)
        self.assertNotIn("---", section)
        self.assertIn("Normal \u00b7 -O0", doc)
        self.assertIn("Opt / Optasm \u00b7 -O1", doc)
        self.assertIn("O2 \u00b7 -O2", doc)

    def test_single_synchronized_table_scrolls_together(self):
        catalog, runs_data = _multiway()
        doc = tpm.render_html(catalog, runs_data)
        section = _unified_section(doc)
        # Exactly ONE outer scroll container wrapping ONE table: every
        # bar and the ruler share the strip column, so zooming scrolls
        # all of them together while the labels stay pinned.
        self.assertEqual(section.count('<div class="umatrix-scroll">'), 1)
        self.assertEqual(section.count('<table class="umatrix-tbl"'), 1)
        scroll_open = section.index('<div class="umatrix-scroll">')
        table_open = section.index('<table class="umatrix-tbl"')
        table_close = section.index("</table>")
        for body in ("normal", "opt", "O2"):
            idx = section.index('data-waygroup="%s"' % body)
            self.assertLess(table_open, idx)
            self.assertLess(idx, table_close)
        # The shared ruler lives in the table head, not in a per-way
        # card, and every run canvas sits in the same table.
        head_open = section.index("<thead>")
        head_close = section.index("</thead>")
        self.assertLess(table_open, head_open)
        self.assertLess(head_close, table_close)
        self.assertIn("u-corner", section[head_open:head_close])
        self.assertIn("uruler-bands", section[head_open:head_close])
        self.assertEqual(
            section.count('<canvas class="ucanvas ucanvas1" height="1"'),
            len(runs_data["runs"]))
        # Sticky left column + single zoom var on the table; no
        # leftover per-way scroll containers from the old layout.
        self.assertIn("position:sticky;left:0", doc)
        self.assertIn("width:320px;min-width:320px", doc)
        self.assertIn("--u-zoom", tpm.VIEWER_JS)
        self.assertIn("setProperty('--u-zoom'", tpm.VIEWER_JS)
        for stale in ('class="waygroup"', 'class="wayband"',
                      'class="wayrows"', 'ubasedivider', 'class="uright"',
                      'class="urow uruler"'):
            self.assertNotIn(stale, doc)

    def test_stock_rows_above_dashed_divider(self):
        catalog, runs_data = _multiway()
        doc = tpm.render_html(catalog, runs_data)
        normal_way = doc.index("Normal \u00b7 -O0")
        opt_way = doc.index("Opt / Optasm \u00b7 -O1")
        o2_way = doc.index("O2 \u00b7 -O2")
        self.assertLess(normal_way, opt_way)
        self.assertLess(opt_way, o2_way)
        normal_block = doc[normal_way:opt_way]
        # The stock/JVM separator is a dashed border ON the first JVM
        # row, not a spacer row: stock rows above, JVM rows below.
        self.assertIn("u-stock-divide", normal_block)
        self.assertIn("border-top:1px dashed var(--border-strong)", doc)
        divider = normal_block.index("u-stock-divide")
        self.assertLess(normal_block.index("data-commit=\"aaaaaaaaaaaaaaaa\""),
                        divider)
        self.assertLess(normal_block.index("data-commit=\"bbbbbbbbbbbbbbbb\""),
                        divider)
        self.assertGreater(normal_block.index("data-commit=\"1111111111111111\""),
                           divider)
        self.assertGreater(normal_block.index("data-commit=\"3333333333333333\""),
                           divider)
        self.assertLess(
            normal_block.index("data-commit=\"bbbbbbbbbbbbbbbb\""),
            normal_block.index("data-commit=\"1111111111111111\""))
        self.assertLess(
            normal_block.index("data-commit=\"2222222222222222\""),
            normal_block.index("data-commit=\"3333333333333333\""))
        self.assertIn('class="urow is-stock"', normal_block)
        self.assertIn("upill", normal_block)

    def test_every_run_has_own_single_row_canvas(self):
        catalog, runs_data = _multiway()
        doc = tpm.render_html(catalog, runs_data)
        section = _unified_section(doc)
        canvases = re.findall(
            r'<canvas class="ucanvas ucanvas1" height="1"[^>]*>', section)
        self.assertEqual(len(canvases), len(runs_data["runs"]))
        width = len(catalog["tests"])
        for run in runs_data["runs"]:
            rid = run["run_id"]
            row_open = re.search(
                r'<tr class="urow[^"]*" data-run="%s"' % re.escape(rid),
                section).start()
            row_close = section.index("</tr>", row_open)
            canvas = section.index(
                '<canvas class="ucanvas ucanvas1" height="1" '
                'width="%d" data-run="%s"' % (width, rid))
            label = section.index("urowlabel", row_open)
            strip = section.index("u-strip", row_open)
            # Sticky label cell, strip cell, and 1px canvas all live in
            # the same table row: zero vertical blending, zero
            # off-by-one misalignment.
            self.assertLess(row_open, label)
            self.assertLess(label, strip)
            self.assertLess(strip, canvas)
            self.assertLess(canvas, row_close)
        self.assertIn("position:sticky;left:0", doc)
        self.assertIn("width:320px;min-width:320px", doc)
        self.assertIn("display:block;height:16px;width:100%", doc)
        self.assertIn("image-rendering:pixelated", doc)
        self.assertIn("image-rendering:crisp-edges", doc)
        self.assertIn("ctx.imageSmoothingEnabled = false", tpm.VIEWER_JS)

    def test_uniform_summary_hover_all_targets(self):
        catalog, runs_data = _multiway()
        # Verbatim upstream text is preserved exactly.
        verbatim = runs_data["runs"][0]
        self.assertEqual(
            tpm.format_uniform_summary_text(verbatim),
            verbatim["summary_text"])
        # Temurin/graal rows without a stored block get the identical
        # structured format synthesized from their exact counts.
        bare = runs_data["runs"][2]
        self.assertNotIn("summary_text", bare)
        text = tpm.format_uniform_summary_text(bare)
        self.assertIn("OVERALL SUMMARY for test run", text)
        self.assertIn("target: jvm-temurin  way: normal", text)
        self.assertIn("commit: 1111111111111111", text)
        self.assertIn("4 total tests", text)
        self.assertIn("3 passed", text)
        self.assertIn(
            "0 unexpected failures (0 runtime, 0 compile failures, "
            "0 timeouts)", text)
        self.assertIn("1 not run", text)
        # Precomputed raw-status counts render the same block shape,
        # with FAIL:COMPILE / FAIL:COMPILE_TIMEOUT split out.
        counted = tpm.format_uniform_summary_text(
            {"timestamp": "2026-01-08T00:00:00+00:00",
             "target": "jvm-graal", "way": "O2", "commit": "cccc"},
            {"PASS": 3, "FAIL:COMPILE": 1, "FAIL:COMPILE_TIMEOUT": 1,
             "FAIL:RUNTIME": 2, "EXPECTED_BROKEN": 1,
             "UNEXPECTED_PASS": 1, "BLOCKED:SPAWN_FAILED": 1,
             "SKIPPED:WAY_NA": 1})
        self.assertIn("OVERALL SUMMARY for test run", counted)
        self.assertIn("11 total tests", counted)
        self.assertIn("4 unexpected failures", counted)
        self.assertIn("(2 runtime, 1 compile failures, 1 timeouts)",
                      counted)
        self.assertIn("1 blocked, 1 skipped", counted)
        # Every rendered run row (stock, temurin, graal) carries a
        # non-empty structured SUMMARY hover payload.
        doc = tpm.render_html(catalog, runs_data)
        payloads = re.findall(
            r'<span class="usummary" hidden>(.*?)</span>', doc, re.S)
        self.assertEqual(len(payloads), len(runs_data["runs"]))
        for payload in payloads:
            self.assertTrue(payload.strip())
            self.assertIn("OVERALL SUMMARY", payload)
        # The viewer payload synthesizes the same uniform block for
        # runs the store left bare.
        payload = tpm.viewer_payload(catalog, runs_data)
        by_id = {r["run_id"]: r for r in payload["runs"]}
        self.assertEqual(by_id["n1"]["summary_source"], "synthesized")
        self.assertIn("OVERALL SUMMARY for test run",
                      by_id["n1"]["summary_text"])
        self.assertEqual(by_id["s0"]["summary_source"], "runtests")

    def test_ingest_matrix_run_emits_uniform_summary(self):
        import tempfile
        catalog = _mini_catalog()
        by_id = {t["id"]: t for t in catalog["tests"]}
        shard = {"commit": "aaaaaaaaaaaaaaaa", "target": "jvm-temurin",
                 "way": "normal", "timestamp": "2026-01-09T00:00:00+00:00",
                 "ghc_rev": "", "shard": "shard-00",
                 "outcomes": {"s:a": "PASS", "s:b": "FAIL:RUNTIME",
                              "s:c": "FAIL:COMPILE", "s:d": "SKIPPED"}}
        with tempfile.TemporaryDirectory() as tmp:
            p = Path(tmp) / "matrix-run.json"
            p.write_text(json.dumps(shard), encoding="utf-8")
            runs = tpm.ingest_matrix_runs([str(p)], by_id)
        self.assertEqual(runs[0]["summary_source"], "synthesized")
        self.assertIn("OVERALL SUMMARY for test run",
                      runs[0]["summary_text"])
        self.assertIn("target: jvm-temurin  way: normal",
                      runs[0]["summary_text"])

    def test_ruler_zoom_and_toggle_present(self):
        catalog, runs_data = _multiway()
        doc = tpm.render_html(catalog, runs_data)
        self.assertIn("uruler-bands", doc)
        self.assertIn('class="useg"', doc)
        self.assertIn('data-uzoom="1"', doc)
        self.assertIn('data-uzoom="2"', doc)
        self.assertIn('data-uzoom="4"', doc)
        self.assertIn("uhoverKey", tpm.VIEWER_JS)
        self.assertIn("All Outcomes", doc)
        self.assertIn("Diff vs Stock Oracle", doc)
        self.assertIn('id="modeAll"', doc)
        self.assertIn('id="modeDiff"', doc)
        self.assertIn("wayGroupKey", tpm.VIEWER_JS)
        self.assertIn("unifiedGroups", tpm.VIEWER_JS)
        self.assertIn("uhoverX", tpm.VIEWER_JS)
        self.assertIn("U_DIFF_DIM", tpm.VIEWER_JS)
        self.assertIn('id="legacyFacet"', doc)
        self.assertIn('id="matrixWrap"', doc)
        self.assertIn('id="raster"', doc)
        self.assertIn('id="rowlabels"', doc)

    def test_gutter_metrics_and_toggle(self):
        catalog, runs_data = _multiway()
        doc = tpm.render_html(catalog, runs_data)
        self.assertIn("PASS 4 (100.0%)", doc)
        self.assertIn("+1 vs prior", doc)
        self.assertIn("100.0% of stock", doc)
        self.assertIn("50.0% of stock", doc)
        self.assertIn("first row", doc)
        self.assertIn("OVERALL SUMMARY stock normal first", doc)
        self.assertIn("utarget", doc)

    def test_row_stats_parity_and_delta(self):
        catalog, runs_data = _multiway()
        by_id = {r["run_id"]: r for r in runs_data["runs"]}
        stock_latest = tpm.unified_group_stock(
            [r for r in runs_data["runs"]
             if tpm.way_group_key(r["way"]) == "normal"])
        self.assertEqual(stock_latest["run_id"], "s0b")
        passed, delta, parity, denom = tpm.unified_row_stat(
            catalog, by_id["n2"], by_id["n1"], stock_latest)
        # Latest stock (s0b) passes a and d; n2 passes all four.
        self.assertEqual(passed, 4)
        self.assertEqual(delta, 1)
        self.assertEqual(denom, 2)
        self.assertAlmostEqual(parity, 100.0)
        _p, first_delta, _pp, _dd = tpm.unified_row_stat(
            catalog, by_id["n1"], None, stock_latest)
        self.assertIsNone(first_delta)


class UnifiedNegativeTest(unittest.TestCase):
    def test_missing_stock_baseline_renders_honest_placeholder(self):
        catalog = _mini_catalog()
        runs_data = {"runs": [
            _run("o1", "4444444444444444", "2026-01-06T00:00:00+00:00",
                 "jvm-temurin", "optasm",
                 {"s:a": "PASS", "s:b": "PASS",
                  "s:c": "PASS", "s:d": "PASS"}),
        ]}
        groups = tpm.unified_way_groups(runs_data)
        self.assertEqual([k for k, _ in groups], ["opt"])
        self.assertIsNone(tpm.unified_group_stock(groups[0][1]))
        doc = tpm.render_html(catalog, runs_data)
        section = _unified_section(doc)
        self.assertIn("Opt / Optasm \u00b7 -O1", doc)
        self.assertNotIn("===", section)
        self.assertIn("ustock-missing", doc)
        self.assertIn("stock-ghc-oracle / optasm", doc)
        self.assertIn("not yet ingested", doc)
        self.assertIn("awaiting stock baseline", doc)
        self.assertIn("uawait", doc)
        self.assertLess(section.index("ustock-missing"),
                        section.index("u-stock-divide"))
        self.assertLess(section.index("u-stock-divide"),
                        section.index("data-commit=\"4444444444444444\""))
        passed, _delta, parity, denom = tpm.unified_row_stat(
            catalog, runs_data["runs"][0], None, None)
        self.assertEqual(passed, 4)
        self.assertIsNone(parity)
        self.assertEqual(denom, 0)

    def test_o2_placeholder_sits_above_divider_without_shift(self):
        catalog, runs_data = _multiway()
        doc = tpm.render_html(catalog, runs_data)
        o2 = doc[doc.index("O2 \u00b7 -O2"):]
        o2 = o2[:o2.index("</section>")]
        self.assertIn("ustock-missing", o2)
        self.assertIn("uawait", o2)
        self.assertLess(o2.index('class="urow ustock-missing"'),
                        o2.index("u-stock-divide"))
        self.assertLess(o2.index("u-stock-divide"),
                        o2.index("data-commit=\"5555555555555555\""))
        self.assertIn("stock-ghc-oracle / O2", o2)

    def test_corrupt_unified_cell_fails_closed(self):
        import copy
        catalog, runs_data = _multiway()
        bad = copy.deepcopy(runs_data)
        bad["runs"][3]["outcomes"]["s:a"] = "BOGUS_STATUS"
        with self.assertRaises(ValueError):
            tpm.unified_row_stat(catalog, bad["runs"][3])
        with self.assertRaises(ValueError):
            tpm.render_html(catalog, bad)

    def test_empty_store_renders_no_waygroups(self):
        catalog = _mini_catalog()
        self.assertEqual(tpm.unified_way_groups({"runs": []}), [])
        doc = tpm.render_html(catalog, {"runs": []})
        self.assertIn('id="unifiedMatrix"', doc)
        section = _unified_section(doc)
        self.assertNotIn("<tbody", section)
        self.assertNotIn("uway-row", section)
        self.assertNotIn('<tr class="urow"', section)
        self.assertNotIn("<tbody", section)
        self.assertNotIn("wayband", section)
        self.assertIn('<table class="umatrix-tbl"', section)

    def test_cluster_panel_renders_table(self):
        report = {
            "meta": {"stock_run_id": "s0"},
            "parity": [{
                "target": "jvm-temurin", "way": "normal", "commits": 1,
                "runs": [{"run_id": "n1",
                          "vs_stock": {"stock_pass": 2, "matched_pass": 1,
                                       "regressed_fail": 1, "blocked": 0,
                                       "skipped": 0},
                          "delta_vs_prev": None}]}],
            "clusters": [{
                "suite_top": "typecheck", "runner": "compile",
                "transition": "PASS->FAIL", "count": 3, "open_count": 2,
                "status": "open",
                "open_members": ["typecheck:T1", "typecheck:T2"]}],
        }
        panel = tpm.cluster_panel_html(report)
        self.assertIn('id="clusterPanel"', panel)
        self.assertIn("<table", panel)
        self.assertIn("<th>Directory</th>", panel)
        self.assertIn("<th>Status</th>", panel)
        self.assertIn("<th>Sample Tests</th>", panel)
        self.assertIn("cpill", panel)
        self.assertIn("tchip", panel)
        self.assertIn("typecheck:T1", panel)
        self.assertNotIn('<ul class="clusters">', panel)

    def test_cross_facet_panel_renders_table(self):
        comp = {
            "label": "jvm-temurin/normal vs jvm-temurin/O2",
            "base": {"run_id": "n1"}, "other": {"run_id": "t1"},
            "counts": {"compared": 4, "diverged": 2, "identical": 2,
                       "pass_to_fail": 1, "fail_to_pass": 1},
            "transitions": [{"from": "PASS", "to": "FAIL", "count": 1},
                            {"from": "FAIL", "to": "PASS", "count": 1}],
            "pass_to_fail": ["sometest:T1"],
            "fail_to_pass": ["sometest:T2"],
            "diverged": ["sometest:T1", "sometest:T2"],
        }
        panel = tpm.cross_facet_panel_html([comp], None)
        self.assertIn('id="crossFacetPanel"', panel)
        self.assertIn("xcard", panel)
        self.assertIn("PASS &#8594; FAIL", panel)
        self.assertIn("FAIL &#8594; PASS", panel)
        self.assertIn("<table", panel)
        self.assertIn("<th>Directory</th>", panel)
        self.assertIn("<th>Count</th>", panel)
        self.assertIn("<th>Sample Tests</th>", panel)


class UnifiedRegressionTest(unittest.TestCase):
    def test_real_page_renders_unified_matrix(self):
        catalog = json.loads(CATALOG.read_text(encoding="utf-8"))
        runs_data = json.loads(RUNS_JSON.read_text(encoding="utf-8"))
        groups = tpm.unified_way_groups(runs_data)
        self.assertEqual([k for k, _ in groups],
                         ["normal", "opt", "O2"])
        ana = _load("analyze_pixel_clusters")
        specs, skipped = tpm.auto_cross_specs(runs_data)
        report = ana.analyze(str(RUNS_JSON), str(CATALOG),
                             compare_facets=specs)
        doc = tpm.render_html(
            catalog, runs_data, cluster_report=report,
            cross_facets=report.get("cross_facets", []),
            cross_skipped=skipped)
        section = _unified_section(doc)
        for token in ("Normal \u00b7 -O0",
                      "Opt / Optasm \u00b7 -O1",
                      "O2 \u00b7 -O2",
                      "umatrix-scroll", "umatrix-tbl", "u-corner",
                      "uway-row", "u-stock-divide", "urowlabel",
                      "All Outcomes", "Diff vs Stock Oracle",
                      "unifiedMatrix", "ucanvas", "10796",
                      "uruler-bands", "legacyFacet"):
            with self.subTest(token=token):
                self.assertIn(token, doc)
        self.assertNotIn("=== normal (-O0) ===", doc)
        self.assertNotIn("=== opt / optasm (-O1) ===", doc)
        self.assertNotIn("=== O2 (-O2) ===", doc)
        self.assertNotIn("---", section)
        self.assertEqual(
            section.count('<canvas class="ucanvas ucanvas1" height="1"'),
            len(runs_data["runs"]))
        # Real store, real gap: the two temurin rows without a stored
        # block hover the identical-format synthesized SUMMARY while
        # the stock rows keep their verbatim runtests.py text.
        payloads = re.findall(
            r'<span class="usummary" hidden>(.*?)</span>', doc, re.S)
        self.assertEqual(len(payloads), len(runs_data["runs"]))
        for payload in payloads:
            self.assertTrue(payload.strip())
            self.assertIn("SUMMARY", payload)
        self.assertIn('<table class="ctable"', doc)
        self.assertIn('<table class="xtable"', doc)

    def test_rendered_html_passes_js_lint(self):
        checker = _load("check_dashboard_js")
        self.assertTrue(RENDERED_HTML.is_file())
        html_text = RENDERED_HTML.read_text(encoding="utf-8")
        errors = checker.lint_html_js(html_text,
                                      label=str(RENDERED_HTML))
        self.assertEqual(errors, [])
        self.assertIn("unifiedMatrix", html_text)

    def test_existing_suites_stay_green(self):
        for suite in ("tests.foundation.test_testsuite_pixel_matrix",
                      "tests.foundation.test_dashboard_chrome_triad"):
            proc = subprocess.run(
                [sys.executable, "-m", "unittest", suite],
                cwd=str(REPO), capture_output=True, text=True,
                timeout=900)
            self.assertEqual(
                proc.returncode, 0,
                msg="suite %s failed:\n%s\n%s"
                % (suite, proc.stdout[-2000:], proc.stderr[-2000:]))


if __name__ == "__main__":
    unittest.main()
