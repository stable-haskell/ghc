# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Unit and integration tests for the longitudinal testsuite pixel matrix."""

import html
import importlib.util
import json
import re
import unittest
from pathlib import Path

REPO = Path(__file__).resolve().parents[2]
SCRIPTS = REPO / "scripts"
CATALOG = REPO / "docs" / "testing" / "testsuite-catalog.json"
LEDGER = REPO / "state" / "ghc-testsuite" / "ledger.json"
CAMPAIGN = REPO / "docs" / "reports" / "ghc-testsuite-campaign.json"
STOCK = REPO / "docs" / "reports" / "ghc-stock-runtests.json"
PINNED = Path("/nix/store/vxm9dwf6isypzsjrn16fyhh8gr19y17h-source")


def _load(name):
    spec = importlib.util.spec_from_file_location(name, SCRIPTS / (name + ".py"))
    mod = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(mod)
    return mod


tpm = _load("testsuite_pixel_matrix")
parser = _load("testsuite_t_parser")


class ParserAccuracyTest(unittest.TestCase):
    def test_multiline_and_modifiers(self):
        src = ("test('T20735',\n"
               "     [req_c, omit_ghci],\n"
               "     multi_compile_and_run,\n"
               "     ['T20735', [('T20735_c.c', '')], ''])\n")
        parsed = parser.parse_t_source(src, t_relpath="x/all.T",
                                       suite_relpath="codeGen/should_run")
        self.assertEqual(len(parsed.records), 1)
        rec = parsed.records[0]
        self.assertEqual(rec["name"], "T20735")
        self.assertEqual(rec["runner"], "multi_compile_and_run")
        self.assertIn("req_c", rec["gates"])
        self.assertIn("omit_ways", rec["gates"])
        self.assertEqual(rec["c_sources"], ["T20735_c.c"])

    def test_settestopts_and_commented(self):
        src = ("setTestOpts(only_ways(['optasm']))\n"
               "\n"
               "test('T8425', normal, compile_and_run, [''])\n"
               "#test('T99999', normal, compile, [''])\n")
        parsed = parser.parse_t_source(src, t_relpath="x/all.T",
                                       suite_relpath="dmdanal/should_run")
        self.assertEqual(len(parsed.file_testopts), 1)
        self.assertIn("only_ways", parsed.file_testopts[0]["src"])
        self.assertEqual(len(parsed.commented), 1)
        self.assertEqual(parsed.commented[0]["line"], 4)

    def test_guarded_settestopts_not_file_wide(self):
        src = ("setTestOpts(req_th)\n"
               "if llvm_build():\n"
               "    setTestOpts(fragile_for(16087, ['ext-interp']))\n"
               "test('TH_mkName', normal, compile, ['-v0'])\n")
        parsed = parser.parse_t_source(src, t_relpath="x/all.T",
                                       suite_relpath="th")
        self.assertEqual(len(parsed.file_testopts), 1)
        self.assertIn("req_th", parsed.file_testopts[0]["src"])
        rec = parsed.records[0]
        self.assertEqual(rec["merged_opts_srcs"], ["req_th", "normal"])
        self.assertEqual(parser.extract_markers(rec["merged_opts_srcs"]), [])

    def test_docstring_templates_excluded(self):
        src = ('"""\ntest(\'\', normal, compile_fail, [\'\'])\n"""\n'
               "test('ann01', [req_th], compile, ['-v0'])\n")
        parsed = parser.parse_t_source(src, t_relpath="x/all.T",
                                       suite_relpath="annotations/should_compile")
        self.assertEqual([r["name"] for r in parsed.records], ["ann01"])

    def test_loop_expansion_and_helper(self):
        src = ("for name in ['loopA', 'loopB']:\n"
               "    test(name, normal, compile, [''])\n"
               "def wrap(nm):\n"
               "    test(nm, normal, compile_and_run, [''])\n"
               "wrap('helpA')\n")
        parsed = parser.parse_t_source(src, t_relpath="x/all.T", suite_relpath="s")
        names = sorted(r["name"] for r in parsed.records)
        self.assertEqual(names, ["helpA", "loopA", "loopB"])

    def test_expect_broken_for_gate(self):
        src = ("test('T123', [expect_broken_for(123, ['ghci']), only_ways(['normal'])],\n"
               "     compile, [''])\n")
        parsed = parser.parse_t_source(src, t_relpath="x/all.T", suite_relpath="s")
        self.assertIn("expect_broken_for", parsed.records[0]["gates"])
        self.assertIn("only_ways", parsed.records[0]["gates"])

    def test_c_header_classification(self):
        self.assertEqual(parser.classify_c_source_text('#include "Rts.h"\n', ".c"),
                         "ghc_rts_internal_c")
        self.assertEqual(parser.classify_c_source_text("StgClosure *p;\n", ".c"),
                         "ghc_rts_internal_c")
        self.assertEqual(parser.classify_c_source_text("#include <stdio.h>\n", ".c"),
                         "ordinary_c_ffi")
        self.assertEqual(parser.classify_c_source_text("anything", ".cmm"),
                         "handwritten_cmm")

    def test_real_tricky_files(self):
        cases = [
            ("testsuite/tests/annotations/should_compile/all.T",
             "annotations/should_compile", 3, 0),
            ("testsuite/tests/dmdanal/should_run/T8425/all.T",
             "dmdanal/should_run", 1, 0),
            ("testsuite/tests/codeGen/should_run/T23146/all.T",
             "codeGen/should_run", 4, 0),
        ]
        for rel, suite, nrec, ncom in cases:
            with self.subTest(rel=rel):
                parsed = parser.parse_t_file(PINNED / rel, t_relpath=rel,
                                             suite_relpath=suite)
                self.assertEqual(len(parsed.records), nrec)
                self.assertEqual(len(parsed.commented), ncom)


class CatalogSchemaTest(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        cls.catalog = json.loads(CATALOG.read_text(encoding="utf-8"))
        cls.tests = cls.catalog["tests"]

    def test_all_t_files_accounted(self):
        actual = {str(p.relative_to(PINNED)) for p in PINNED.glob("testsuite/tests/**/*.T")}
        actual |= {str(p.relative_to(PINNED))
                   for p in (PINNED / "libraries").glob("*/tests/**/*.T")}
        covered = {t["f"] for t in self.tests}
        accounted = set()
        for f in actual - covered:
            # A .T file with no active declarations is accounted for iff it
            # is empty or parses to zero records (commented-only, e.g. the
            # haddock flag file, which holds 3 commented declarations).
            if (PINNED / f).stat().st_size == 0:
                accounted.add(f)
                continue
            parsed = parser.parse_t_file(
                PINNED / f, t_relpath=f,
                suite_relpath=f.split("testsuite/tests/")[-1].rsplit("/", 1)[0])
            if not [r for r in parsed.records
                    if r["name"] and not r["disabled_template"]]:
                accounted.add(f)
        self.assertEqual(actual - covered - accounted, set(),
                         "missing .T files: %s" % sorted(actual - covered - accounted)[:10])

    def test_no_duplicate_ids_and_sorted_columns(self):
        ids = [t["id"] for t in self.tests]
        self.assertEqual(len(ids), len(set(ids)), "duplicate canonical_ids")
        cols = [t["col"] for t in self.tests]
        self.assertEqual(cols, list(range(len(self.tests))))
        keys = [(t["b"], t["s"], t["n"]) for t in self.tests]
        self.assertEqual(keys, sorted(keys), "columns not in band/suite/name order")

    def test_record_shape(self):
        required = {"id", "b", "s", "f", "l", "n", "r", "col"}
        for t in self.tests:
            self.assertTrue(required <= set(t),
                            "record missing keys: %s" % t.get("id"))
            self.assertIn(t["b"], range(1, 17))
            self.assertTrue(t["id"].startswith(t["s"] + ":"))
        bands = {b["order"] for b in self.catalog["bands"]}
        self.assertEqual(bands, set(range(1, 17)))

    def test_reconciliation_with_campaign_suites(self):
        # Campaign denominators count the top-level all.T per suite (live +
        # commented lines); the catalog additionally holds per-test subdir
        # all.T files missed by shard-10/shard-08.  Every campaign name must
        # exist in the catalog; the documented extras are exact.
        import collections
        campaign = json.loads(
            (REPO / "docs" / "reports" / "ghc-testsuite-campaign.json")
            .read_text(encoding="utf-8"))
        by_suite = collections.Counter(t["s"] for t in self.tests)
        extra = {"codeGen/should_run": {"T20137", "T20735", "T23146",
                                        "T23146_lifted", "T23146_liftedeq",
                                        "T23146_lifted_unlifted", "T25374"},
                 "simplCore/should_run": {"T16893"}}
        for suite, per in campaign["per_suite"].items():
            names = {r["test"] for r in per.get("results", [])}
            mine = {t["n"] for t in self.tests if t["s"] == suite}
            self.assertTrue(names <= mine, "%s: campaign names missing" % suite)
            self.assertEqual(mine - names, extra.get(suite, set()),
                             "%s unexpected delta" % suite)
        # Denominators count live top-level declarations plus commented-out
        # lines; only codeGen/should_run carries one (#test('T7319')).
        decl = {"codeGen/should_run": (174, 1), "primops/should_run": (53, 0),
                "numeric/should_run": (69, 0), "concurrent/should_run": (102, 0),
                "ffi/should_run": (74, 0), "simplCore/should_run": (90, 0)}
        for suite, (live, commented) in decl.items():
            live_here = by_suite[suite] - len(extra.get(suite, ()))
            self.assertEqual(live_here, live, suite)
            _ = commented  # documented: codeGen denominator is 174 + 1

    def test_reconciliation_with_stock_suites(self):
        stock = json.loads(
            (REPO / "docs" / "reports" / "ghc-stock-runtests.json")
            .read_text(encoding="utf-8"))
        self.assertEqual(len(stock["suites"]), 34)
        self.assertEqual(stock["total_declarations"], 1174)
        have_suites = {t["s"] for t in self.tests}
        for suite in stock["suites"]:
            self.assertIn(suite, have_suites, "stock suite missing: %s" % suite)
        have_ids = {t["id"] for t in self.tests}
        missing = {(r["suite"], r["test"]) for r in stock["tests"]
                   if "%s:%s" % (r["suite"], r["test"]) not in have_ids}
        self.assertEqual(missing, set())

    def test_catalog_size_reasonable(self):
        self.assertLess(CATALOG.stat().st_size, 4 * 1024 * 1024)


class RuntestsResolveTriadTest(unittest.TestCase):
    """INV-QUAL-007 triad: directory-less d3-stock-normal IDs resolve.

    Regression: bare ``T17516`` failed closed (ambiguous live perf
    test vs commented-out cmm twin).  Positive: both large-project
    makedepend names and directory-qualified T17516 resolve.
    Negative: genuinely unknown names still return None.
    """

    @classmethod
    def setUpClass(cls):
        cls.by_id = {t["id"]: t
                     for t in json.loads(CATALOG.read_text(encoding="utf-8"))["tests"]}

    def test_regression_bare_t17516_resolves_to_live_perf(self):
        self.assertEqual(
            tpm.normalize_runtests_test_id(None, "T17516", self.by_id),
            "perf/compiler:T17516")

    def test_positive_makedepend_and_qualified_ids(self):
        for name in ("large-project-makedepend-4000",
                     "large-project-makedepend-10000"):
            self.assertEqual(
                tpm.normalize_runtests_test_id(None, name, self.by_id),
                "perf/compiler/large-project:" + name)
        self.assertEqual(
            tpm.normalize_runtests_test_id("perf/compiler", "T17516", self.by_id),
            "perf/compiler:T17516")

    def test_negative_unknown_name_fails_closed(self):
        self.assertIsNone(
            tpm.normalize_runtests_test_id(None, "T99999_no_such_test", self.by_id))


class GatePolicyTest(unittest.TestCase):
    def test_ledger_applies_gates_stock_keeps_source_verdict(self):
        gated = {"id": "s:t", "g": ["expect_broken"]}
        # ledger carries no expectation: gates decide
        self.assertEqual(tpm.classify_ingested("FAIL", gated, "normal"),
                         "EXPECTED_BROKEN")
        self.assertEqual(tpm.classify_ingested("PASS", gated, "normal"),
                         "UNEXPECTED_PASS")
        # campaign/stock carry their own verdicts: never reclassified
        self.assertEqual(tpm.classify_ingested("FAIL", gated, "normal",
                                              apply_gates=False), "FAIL")
        self.assertEqual(tpm.classify_ingested("expected_pass", gated,
                                              "normal", apply_gates=False),
                         "PASS")
        self.assertEqual(tpm.classify_ingested("unexpected_pass", gated,
                                              "normal", apply_gates=False),
                         "UNEXPECTED_PASS")

    def test_campaign_admission_failure_ignores_breakage_gates(self):
        import tempfile
        gated = {"id": "s:t", "n": "t", "g": ["expect_broken"]}
        by_id = {"s:t": gated}
        campaign = {"generated": "2026-01-01T00:00:00+00:00",
                    "ghc_source": "", "total_declarations": 2,
                    "summary": {"live_declarations": 2},
                    "per_suite": {"s": {"results": [
                        {"test": "t", "verdict": "FAIL:RUNTIME"}]}}}
        with tempfile.TemporaryDirectory() as tmp:
            p = Path(tmp) / "campaign.json"
            p.write_text(json.dumps(campaign), encoding="utf-8")
            runs = tpm.ingest_campaign(str(p), by_id)
        # genuine backend failure reproduces the upstream expectation
        self.assertEqual(runs[0]["outcomes"]["s:t"], "EXPECTED_BROKEN")
        # structural non-admission is classified with gates off; re-ingest
        # an admission-only campaign to pin FAIL
        campaign["per_suite"]["s"]["results"] = [
            {"test": "t", "verdict": "FAIL:ADMISSION"}]
        with tempfile.TemporaryDirectory() as tmp:
            p = Path(tmp) / "campaign.json"
            p.write_text(json.dumps(campaign), encoding="utf-8")
            runs = tpm.ingest_campaign(str(p), by_id)
        self.assertEqual(runs[0]["outcomes"]["s:t"], "FAIL")


class IngestTaxonomyTriadTest(unittest.TestCase):
    """WO-FIX-PIXEL-TAXONOMY INV-QUAL-007 triad: FAIL:*/UNEXPECTED_PASS ingest."""

    def _catalog(self, ids, gated=()):
        tests = []
        for i, tid in enumerate(ids):
            rec = {"id": tid, "b": 1, "s": "s", "f": "s/all.T",
                   "l": i + 1, "n": tid.split(":")[1], "r": "compile",
                   "col": i}
            if tid in gated:
                rec["g"] = ["expect_broken"]
            tests.append(rec)
        catalog = {"bands": [], "tests": tests}
        return catalog, {t["id"]: t for t in tests}

    def _ingest_shard(self, by_id, outcomes):
        import tempfile
        shard = {"commit": "abcdef1234567890", "target": "jvm",
                 "way": "normal", "timestamp": "2026-01-01T00:00:00+00:00",
                 "ghc_rev": "", "shard": "shard-00", "outcomes": outcomes}
        with tempfile.TemporaryDirectory() as tmp:
            p = Path(tmp) / "matrix-run.json"
            p.write_text(json.dumps(shard), encoding="utf-8")
            runs = tpm.ingest_matrix_runs([str(p)], by_id)
        return runs

    def test_regression_fail_colon_and_unexpected_pass_not_dropped(self):
        # Regression repro for the 10,796-test campaign miscount: shards
        # carrying FAIL:COMPILE / FAIL:COMPILE_TIMEOUT / FAIL:RUNTIME and
        # UNEXPECTED_PASS used to collapse all four to NOT_RUN (the bug
        # reported UNEXPECTED_PASS=0 with NOT_RUN == 902 + 1371 + 14).
        ids = ["s:a", "s:b", "s:c", "s:d"]
        catalog, by_id = self._catalog(ids)
        runs = self._ingest_shard(by_id, {
            "s:a": "FAIL:COMPILE", "s:b": "FAIL:COMPILE_TIMEOUT",
            "s:c": "FAIL:RUNTIME", "s:d": "UNEXPECTED_PASS"})
        self.assertEqual(runs[0]["outcomes"],
                         {"s:a": "FAIL", "s:b": "FAIL", "s:c": "FAIL",
                          "s:d": "UNEXPECTED_PASS"})
        matrix = tpm.facet_matrix(catalog, runs)
        counts = tpm.scoreboard(matrix)
        self.assertEqual(counts["FAIL"], 3)
        self.assertEqual(counts["UNEXPECTED_PASS"], 1)
        self.assertEqual(counts["NOT_RUN"], 0)

    def test_positive_prefixed_and_gated_verdicts_stay_faithful(self):
        # Positive (+) leg: valid boundary verdicts keep their coarse
        # meaning through ingest; ingest_matrix_runs classifies with
        # apply_gates=True so already-classified EXPECTED_BROKEN /
        # UNEXPECTED_PASS / FAIL:COMPILE verdicts from
        # run_full_testsuite_matrix.py stay losslessly faithful.
        catalog, by_id = self._catalog(["s:a", "s:b", "s:c", "s:d", "s:e"],
                                       gated={"s:e"})
        plain, gated = by_id["s:a"], by_id["s:e"]
        self.assertEqual(
            tpm.classify_ingested("BLOCKED:UNSUPPORTED_RUNNER", plain,
                                  "normal"), "BLOCKED")
        self.assertEqual(
            tpm.classify_ingested("SKIPPED:WAY_NA", plain, "normal"),
            "SKIPPED")
        self.assertEqual(
            tpm.classify_ingested("EXPECTED_BROKEN", plain, "normal"),
            "EXPECTED_BROKEN")
        self.assertEqual(
            tpm.classify_ingested("PASS", plain, "normal"), "PASS")
        self.assertEqual(
            tpm.classify_ingested("UNEXPECTED_PASS", plain, "normal"),
            "UNEXPECTED_PASS")
        # expect_broken-gated FAIL:COMPILE reproduces the expectation
        # with gates on and stays a plain FAIL with gates off.
        self.assertEqual(
            tpm.classify_ingested("FAIL:COMPILE", gated, "normal",
                                  apply_gates=True), "EXPECTED_BROKEN")
        self.assertEqual(
            tpm.classify_ingested("FAIL:COMPILE", gated, "normal",
                                  apply_gates=False), "FAIL")
        runs = self._ingest_shard(by_id, {
            "s:a": "BLOCKED:SPAWN_FAILED", "s:b": "SKIPPED:WAY_NA",
            "s:c": "EXPECTED_BROKEN", "s:d": "UNEXPECTED_PASS",
            "s:e": "FAIL:COMPILE"})
        self.assertEqual(runs[0]["outcomes"],
                         {"s:a": "BLOCKED", "s:b": "SKIPPED",
                          "s:c": "EXPECTED_BROKEN", "s:d": "UNEXPECTED_PASS",
                          "s:e": "EXPECTED_BROKEN"})
        matrix = tpm.facet_matrix(catalog, runs)
        self.assertEqual(tpm.scoreboard(matrix)["NOT_RUN"], 0)

    def test_negative_unknown_statuses_fail_closed(self):
        # Negative (-) leg: genuinely unknown, empty, or missing raw
        # statuses classify safely to NOT_RUN, while canonical_status
        # (used by viewer_payload) refuses the corrupt input with
        # ValueError instead of rendering a wrong pixel.
        _catalog, by_id = self._catalog(["s:a"])
        test = by_id["s:a"]
        for raw in ("BOGUS_STATUS", "", None):
            with self.subTest(raw=raw):
                self.assertEqual(
                    tpm.classify_ingested(raw, test, "normal"), "NOT_RUN")
                with self.assertRaises(ValueError):
                    tpm.canonical_status(raw)
        catalog = {"bands": [], "tests": [
            {"id": "s:a", "b": 1, "s": "s", "f": "s/all.T",
             "l": 1, "n": "a", "r": "compile", "col": 0}]}
        runs_data = {"runs": [{"run_id": "r", "commit": "c",
                               "timestamp": "", "target": "jvm",
                               "way": "normal",
                               "outcomes": {"s:a": "BOGUS_STATUS"}}]}
        with self.assertRaises(ValueError):
            tpm.viewer_payload(catalog, runs_data)


class PngCodecTest(unittest.TestCase):
    def test_roundtrip_exact_pixels(self):
        rows = [[(0x22, 0xC5, 0x5E), (0xEF, 0x44, 0x44)],
                [(0x0F, 0x17, 0x2A), (0x06, 0xB6, 0xD4)]]
        blob = tpm.encode_png_rgb(2, 2, rows)
        w, h, back = tpm.decode_png_rgb(blob)
        self.assertEqual((w, h), (2, 2))
        self.assertEqual(back, rows)

    def test_status_palette_matches_spec(self):
        self.assertEqual(tpm.RGB["PASS"], (0x22, 0xC5, 0x5E))
        self.assertEqual(tpm.RGB["FAIL"], (0xEF, 0x44, 0x44))
        self.assertEqual(tpm.RGB["EXPECTED_BROKEN"], (0xF5, 0x9E, 0x0B))
        self.assertEqual(tpm.RGB["UNEXPECTED_PASS"], (0x06, 0xB6, 0xD4))
        self.assertEqual(tpm.RGB["BLOCKED"], (0xA8, 0x55, 0xF7))
        self.assertEqual(tpm.RGB["SKIPPED"], (0x33, 0x41, 0x55))
        self.assertEqual(tpm.RGB["NOT_RUN"], (0x0F, 0x17, 0x2A))


class FacetAndDiffTest(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        cls.catalog = json.loads(CATALOG.read_text(encoding="utf-8"))
        cls.by_id = {t["id"]: t for t in cls.catalog["tests"]}

    def _mini(self):
        catalog = {"bands": [], "tests": [
            {"id": "s:a", "b": 1, "s": "s", "f": "s/all.T", "l": 1,
             "n": "a", "r": "compile", "col": 0},
            {"id": "s:b", "b": 1, "s": "s", "f": "s/all.T", "l": 2,
             "n": "b", "r": "ghci_script", "col": 1},
        ]}
        return catalog

    def test_way_na_never_fail_or_not_run(self):
        catalog = self._mini()
        matrix = tpm.facet_matrix(catalog, [{"way": "normal", "outcomes": {}}])
        self.assertEqual(matrix, [["NOT_RUN", "SKIPPED"]])
        matrix_ghci = tpm.facet_matrix(
            catalog, [{"way": "ghci", "outcomes": {}}])
        self.assertEqual(matrix_ghci, [["NOT_RUN", "NOT_RUN"]])

    def test_diff_regression_and_fix(self):
        before = [["PASS", "FAIL", "PASS"]]
        after = [["FAIL", "PASS", "PASS"]]
        rows = tpm.diff_matrices(before, after)
        self.assertEqual(rows[0][0], tpm.DIFF_RGB["regression"])
        self.assertEqual(rows[0][1], tpm.DIFF_RGB["fix"])
        self.assertEqual(rows[0][2], tpm.DIFF_RGB["same"])

    def test_update_catalog_preserves_columns(self):
        import copy
        import shutil
        import tempfile
        catalog = copy.deepcopy(self.catalog)
        before = {t["id"]: t["col"] for t in catalog["tests"]}
        target = next(t for t in catalog["tests"]
                      if t["s"] == "codeGen/should_run")
        with tempfile.TemporaryDirectory() as tmp:
            # mirror the real upstream file plus one appended declaration
            p = Path(tmp) / target["f"]
            p.parent.mkdir(parents=True, exist_ok=True)
            real = (PINNED / target["f"]).read_text(encoding="utf-8")
            p.write_text(real + "test('zznew999', normal, compile, [''])\n",
                         encoding="utf-8")
            updated, added, removed = tpm.update_catalog(
                catalog, target["f"], target["s"], target["b"], "10-codegen",
                source_root=tmp)
            self.assertIn("codeGen/should_run:zznew999", added)
            self.assertEqual(removed, [])
            for t in updated["tests"]:
                if t["id"] in before and t["id"] != "codeGen/should_run:zznew999":
                    if t["b"] < target["b"]:
                        self.assertEqual(t["col"], before[t["id"]])


class IngestionTest(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        cls.catalog = json.loads(CATALOG.read_text(encoding="utf-8"))
        cls.by_id = {t["id"]: t for t in cls.catalog["tests"]}

    def test_ingest_real_sources_lossless(self):
        ledger_runs = tpm.ingest_ledger(LEDGER, self.by_id)
        ledger = json.loads(LEDGER.read_text(encoding="utf-8"))
        n_events = len(ledger["events"])
        self.assertGreater(n_events, 0)
        # every ledger event names a catalogued test; retries collapse to
        # one cell (any FAIL wins) with full attempt accounting
        self.assertEqual(sum(r["attempts"] for r in ledger_runs), n_events)
        have_ids = set(self.by_id)
        for ev in ledger["events"]:
            self.assertIn("%s:%s" % (ev.get("suite"), ev.get("test")), have_ids)
        flaky = {tid: r["flaky"][tid] for r in ledger_runs
                 for tid in r["flaky"]}
        self.assertIn("codeGen/should_run:cgrun004", flaky)
        cgrun004 = next(r["outcomes"]["codeGen/should_run:cgrun004"]
                        for r in ledger_runs
                        if "codeGen/should_run:cgrun004" in r["outcomes"]
                        and r["way"] == "normal"
                        and r["commit"] == "a2d6623364273e068578c4ee10e78b866e537501")
        self.assertEqual(cgrun004, "FAIL")
        groups = {(e.get("implementation_commit"), e.get("way", "normal"))
                  for e in ledger["events"]}
        self.assertEqual(len(ledger_runs), len(groups))
        for r in ledger_runs:
            self.assertRegex(r["commit"], r"^(UNBOUND:|[0-9a-f]{40}|UNKNOWN:)")
            self.assertIn("ghc_rev", r)

        campaign_runs = tpm.ingest_campaign(CAMPAIGN, self.by_id)
        self.assertEqual(len(campaign_runs), 1)
        campaign = json.loads(CAMPAIGN.read_text(encoding="utf-8"))
        live = sum(len(per.get("results", []))
                   for per in campaign["per_suite"].values())
        self.assertEqual(len(campaign_runs[0]["outcomes"]), live)

        stock_runs = tpm.ingest_stock(STOCK, self.by_id)
        self.assertEqual(len(stock_runs), 1)
        stock = json.loads(STOCK.read_text(encoding="utf-8"))
        self.assertEqual(len(stock_runs[0]["outcomes"]), len(stock["tests"]))
        self.assertIn("denominator", stock_runs[0])

    def test_build_runs_and_facet_render(self):
        runs = tpm.build_runs(CATALOG, ledger_path=LEDGER,
                             campaign_path=CAMPAIGN, stock_path=STOCK)
        self.assertEqual(runs["catalog_sha256"],
                         tpm._file_sha256(str(CATALOG)))
        facets = {(r["target"], r["way"]) for r in runs["runs"]}
        self.assertIn(("jvm", "normal"), facets)
        self.assertIn(("stock", "normal"), facets)
        fruns = tpm.facet_runs(runs["runs"], "stock", "normal")
        blob = tpm.render_facet_png(self.catalog, fruns)
        w, h, rows = tpm.decode_png_rgb(blob)
        self.assertEqual(w, len(self.catalog["tests"]))
        self.assertEqual(h, len(fruns))
        # a known stock failure lands on a red pixel
        idx = next(i for i, t in enumerate(self.catalog["tests"])
                   if t["id"] == "codeGen/should_run:PopCnt")
        self.assertEqual(rows[0][idx], tpm.RGB["FAIL"])
        self.assertEqual(tpm.scoreboard(tpm.facet_matrix(self.catalog, fruns))["FAIL"],
                         37)


class IngestMergeTest(unittest.TestCase):
    """Triad companion: ``ingest --out`` merges, never clobbers.

    Regression: a second ingest into an existing store used to drop
    the first run.  Positive: ledger re-ingest is idempotent and
    matrix shards append chronologically.  Negative: a foreign
    catalog revision refuses with guidance.
    """

    @classmethod
    def setUpClass(cls):
        cls.catalog = json.loads(CATALOG.read_text(encoding="utf-8"))
        cls.by_id = {t["id"]: t for t in cls.catalog["tests"]}

    def test_regression_second_ingest_preserves_first(self):
        import tempfile
        with tempfile.TemporaryDirectory() as tmp:
            out = str(Path(tmp) / "runs.json")
            tpm.main(["ingest", "--catalog", str(CATALOG),
                      "--ledger", str(LEDGER), "--out", out])
            first = json.loads(Path(out).read_text(encoding="utf-8"))
            self.assertGreater(len(first["runs"]), 0)
            tpm.main(["ingest", "--catalog", str(CATALOG),
                      "--stock", str(STOCK), "--out", out])
            merged = json.loads(Path(out).read_text(encoding="utf-8"))
            self.assertEqual(len(merged["runs"]),
                             len(first["runs"]) + 1)
            stamps = [(r.get("timestamp", ""), r.get("commit", ""),
                       r.get("run_id", "")) for r in merged["runs"]]
            self.assertEqual(stamps, sorted(stamps))
            # Re-ingesting the same ledger is idempotent: same run_ids
            # replace in place, the row count stays flat.
            tpm.main(["ingest", "--catalog", str(CATALOG),
                      "--ledger", str(LEDGER), "--out", out])
            again = json.loads(Path(out).read_text(encoding="utf-8"))
            self.assertEqual(len(again["runs"]), len(merged["runs"]))

    def test_negative_foreign_catalog_refused(self):
        import tempfile
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            out = str(root / "runs.json")
            tpm.main(["ingest", "--catalog", str(CATALOG),
                      "--ledger", str(LEDGER), "--out", out])
            trimmed = dict(self.catalog)
            trimmed["tests"] = trimmed["tests"][:10]
            foreign = root / "foreign.json"
            foreign.write_text(json.dumps(trimmed), encoding="utf-8")
            with self.assertRaises(SystemExit) as ctx:
                tpm.main(["ingest", "--catalog", str(foreign),
                          "--stock", str(STOCK), "--out", out])
            self.assertIn("different catalog", str(ctx.exception))
            kept = json.loads(Path(out).read_text(encoding="utf-8"))
            self.assertGreater(len(kept["runs"]), 0)


class HtmlViewerTest(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        cls.catalog = json.loads(CATALOG.read_text(encoding="utf-8"))
        cls.runs = tpm.build_runs(CATALOG, ledger_path=LEDGER,
                                  campaign_path=CAMPAIGN, stock_path=STOCK)

    def test_payload_integrity(self):
        payload = tpm.viewer_payload(self.catalog, self.runs)
        self.assertEqual(len(payload["columns"]), len(self.catalog["tests"]))
        self.assertEqual(len(payload["runs"]), len(self.runs["runs"]))
        col_ids = [c["id"] for c in payload["columns"]]
        self.assertEqual(col_ids, [t["id"] for t in self.catalog["tests"]])
        for run, prow in zip(self.runs["runs"], payload["runs"]):
            self.assertEqual(len(prow["outcomes"]), len(run["outcomes"]))

    def test_standalone_html(self):
        doc = tpm.render_html(self.catalog, self.runs)
        self.assertIn("image-rendering:pixelated", doc)
        self.assertIn("imageSmoothingEnabled = false", doc)
        self.assertIn("window.PIXEL_MATRIX", doc)
        self.assertIn("difffacet", doc)
        self.assertIn("score", doc)
        # no external references: standalone file (the cockpit live
        # client keeps a same-origin htmx progressive-enhancement string
        # that only fires over http(s), never on file://, so match real
        # external tags rather than the JS string `h.src=`).
        self.assertNotIn("http://", doc)
        self.assertNotIn("https://", doc)
        self.assertNotIn("<script src=", doc)
        self.assertNotIn("<img src=", doc)


class ViewerEncodingTest(unittest.TestCase):
    def test_status_chars_cover_all_statuses(self):
        self.assertEqual(set(tpm._STATUS_CHAR), set(tpm.STATUSES))
        self.assertEqual(len(set(tpm._STATUS_CHAR.values())), len(tpm.STATUSES))
        for status, char in tpm._STATUS_CHAR.items():
            self.assertEqual(tpm._CHAR_STATUS[char], status)

    def test_viewer_payload_buckets_fine_grained_status(self):
        catalog = {"bands": [], "tests": [
            {"id": "s:a", "b": 1, "s": "s", "f": "s/all.T",
             "l": 1, "n": "a", "r": "compile", "col": 0}]}
        runs_data = {"runs": [{"run_id": "r", "commit": "c",
                               "timestamp": "", "target": "jvm", "way": "normal",
                               "outcomes": {"s:a": "FAIL:COMPILE"}}]}
        payload = tpm.viewer_payload(catalog, runs_data)
        self.assertEqual(payload["runs"][0]["outcomes"], {"0": "F"})

    def test_viewer_payload_rejects_unknown_status(self):
        # Silently rendering a corrupt store as NOT_RUN hides data
        # corruption; genuinely unknown strings fail closed instead.
        catalog = {"bands": [], "tests": [
            {"id": "s:a", "b": 1, "s": "s", "f": "s/all.T",
             "l": 1, "n": "a", "r": "compile", "col": 0}]}
        runs_data = {"runs": [{"run_id": "r", "commit": "c",
                               "timestamp": "", "target": "jvm", "way": "normal",
                               "outcomes": {"s:a": "SOME_FUTURE_STATUS"}}]}
        with self.assertRaises(ValueError):
            tpm.viewer_payload(catalog, runs_data)

    def test_diff_uncovered_involves_not_run(self):
        self.assertEqual(tpm.diff_matrices([["PASS"]], [["NOT_RUN"]]),
                         [[tpm.DIFF_RGB["uncovered"]]])
        self.assertEqual(tpm.diff_matrices([["NOT_RUN"]], [["FAIL"]]),
                         [[tpm.DIFF_RGB["uncovered"]]])
        self.assertEqual(tpm.scoreboard([]),
                         {s: 0 for s in tpm.STATUSES})


class HtmlUxTest(unittest.TestCase):
    """WO-PIXEL-HTML-UX: reset control, gutter hashes, legend, baseline."""

    def _mini(self):
        catalog = {"bands": [{"order": 1, "id": "b-one"}],
                   "tests": [
                       {"id": "s:a", "b": 1, "s": "s", "f": "s/all.T",
                        "l": 1, "n": "a", "r": "compile", "col": 0},
                       {"id": "s:b", "b": 1, "s": "s", "f": "s/all.T",
                        "l": 2, "n": "b", "r": "compile", "col": 1},
                       {"id": "s:c", "b": 1, "s": "s", "f": "s/all.T",
                        "l": 3, "n": "c", "r": "compile", "col": 2},
                   ]}
        runs_data = {"runs": [
            {"run_id": "stock", "commit": "UNBOUND:stock-oracle",
             "timestamp": "2026-01-01T00:00:00+00:00",
             "target": "stock-ghc-oracle", "way": "normal",
             "outcomes": {"s:a": "PASS", "s:b": "PASS", "s:c": "FAIL"}},
            {"run_id": "jvm", "commit": "UNBOUND:jvm-row",
             "timestamp": "2026-01-02T00:00:00+00:00",
             "target": "jvm", "way": "normal",
             "outcomes": {"s:a": "PASS", "s:b": "FAIL", "s:c": "NOT_RUN"}},
        ]}
        return catalog, runs_data

    def test_reset_to_all_control(self):
        catalog, runs_data = self._mini()
        doc = tpm.render_html(catalog, runs_data)
        self.assertIn("_all_", doc)
        self.assertIn("All bands", doc)
        self.assertIn("Show All", doc)
        self.assertIn("showAll", tpm.VIEWER_JS)
        self.assertIn("Reset", doc)
        self.assertIn("Escape", doc)
        self.assertIn("Esc to reset", doc)
        self.assertIn("defaultFacet", doc)

    def test_left_gutter_hash_and_hover_metadata(self):
        catalog, runs_data = self._mini()
        payload = tpm.viewer_payload(catalog, runs_data)
        for run in payload["runs"]:
            self.assertIn("commit_subject", run)
            self.assertIn("timestamp", run)
            self.assertIn("commit", run)
        doc = tpm.render_html(catalog, runs_data)
        self.assertIn("rowlabels", doc)
        self.assertIn("commit_subject", doc)
        self.assertIn("timestamp", doc)

    def test_color_legend_covers_all_statuses(self):
        import html as _html
        self.assertEqual(set(tpm.STATUS_DESCRIPTIONS), set(tpm.STATUSES))
        catalog, runs_data = self._mini()
        doc = tpm.render_html(catalog, runs_data)
        self.assertIn("Color Legend", doc)
        for status in tpm.STATUSES:
            self.assertIn(status, doc)
            r, g, b = tpm.RGB[status]
            self.assertIn("#%02x%02x%02x" % (r, g, b), doc.lower())
            self.assertIn(_html.escape(tpm.STATUS_DESCRIPTIONS[status]),
                          doc)

    def test_pinned_baseline_parity_and_delta(self):
        catalog, runs_data = self._mini()
        self.assertEqual(tpm._stock_baseline_pass(catalog, runs_data), 2)
        doc = tpm.render_html(catalog, runs_data)
        self.assertIn("stock-ghc-oracle", doc)
        self.assertIn("baseline", doc)
        self.assertIn("apples-to-apples", doc)
        # Compact floating-card wording (numbers live in the hover card,
        # not the gutter text).
        self.assertIn("% of stock", doc)
        self.assertIn("vs prior", doc)
        self.assertIn("Only stock-passing", doc)
        self.assertIn("Highlight newly green", doc)
        # Old noisy gutter phrases are gone from gutter + tooltip code.
        self.assertNotIn("stock-parity", tpm.VIEWER_JS)
        self.assertNotIn("green vs prior", tpm.VIEWER_JS)

    def test_gutter_hash_only_no_verbose(self):
        # Regression: left gutter labels carry only the short hash (plus a
        # compact stock badge on the pinned baseline row); PASS counts,
        # parity %, and green/red deltas moved into the hover card.
        js = tpm.VIEWER_JS
        self.assertIn("shortHash(base.r.commit) + ' stock'", js)
        self.assertIn("labelDiv(shortHash(row.r.commit)", js)
        self.assertNotIn("stock-parity", js)
        self.assertNotIn("green vs prior", js)
        # Old gutter noise markers (counts/span colors baked into the
        # label text) are gone; the 'vs prior row' highlight *option*
        # value stays as a legitimate control value.
        self.assertNotIn(" green'", js)
        self.assertNotIn(" red'", js)

    def test_floating_tooltip_card_structured(self):
        # Positive: floating hover card exists with test name, runner pill,
        # stock swatch, last-5 trend markers, commit section, row summary.
        catalog, runs_data = self._mini()
        doc = tpm.render_html(catalog, runs_data)
        self.assertIn('<div id="tip"', doc)
        self.assertIn("tip-head", doc)
        self.assertIn("tip-runner", doc)
        self.assertIn("tip-trend", doc)
        js = tpm.VIEWER_JS
        for token in ("tip-head", "tip-runner", "tip-trend", "trendHtml",
                      "rowSummaryLine", "rowCardHtml", "pixelCardFor",
                      "showTip", "placeTip", "commit_subject", "timestamp",
                      "ring", "% of stock", "vs prior"):
            self.assertIn(token, js)
        # Trend markers cap at five squares with the hovered row ringed.
        self.assertIn("fr.length - 5", js)

    def test_tooltip_degrades_without_stock(self):
        # Negative: payloads without a stock baseline still render the
        # floating card shell and degrade the stock slot to n/a.
        catalog = {"bands": [], "tests": [
            {"id": "s:a", "b": 1, "s": "s", "f": "s/all.T",
             "l": 1, "n": "a", "r": "compile", "col": 0}]}
        runs_data = {"runs": [
            {"run_id": "jvm", "commit": "UNBOUND:jvm-row",
             "timestamp": "2026-01-02T00:00:00+00:00",
             "target": "jvm", "way": "normal",
             "outcomes": {"s:a": "PASS"}},
        ]}
        doc = tpm.render_html(catalog, runs_data)
        self.assertIn('<div id="tip"', doc)
        self.assertIn("n/a", tpm.VIEWER_JS)

    def test_real_stock_ceiling_pass_count(self):
        catalog = json.loads(CATALOG.read_text(encoding="utf-8"))
        runs_data = json.loads(
            (REPO / "docs" / "reports" / "testsuite-pixel-normal.json")
            .read_text(encoding="utf-8"))
        self.assertEqual(tpm._stock_baseline_pass(catalog, runs_data), 7776)

    def test_commit_subject_graceful_fallback(self):
        self.assertEqual(tpm._commit_subject("UNBOUND:stock-oracle"), "")
        self.assertEqual(tpm._commit_subject(""), "")
        self.assertEqual(
            tpm._commit_subject("0000000000000000000000000000000000000000"),
            "")


class HtmlUx3Test(unittest.TestCase):
    """WO-PIXEL-HTML-UX-3: clean layout, KPI cards, unified band strip,
    merged legend, pinned canvas baseline row, hash-only gutter."""

    def _mini(self):
        catalog = {"bands": [{"order": 1, "id": "b-one"}],
                   "tests": [
                       {"id": "s:a", "b": 1, "s": "s", "f": "s/all.T",
                        "l": 1, "n": "a", "r": "compile", "col": 0},
                       {"id": "s:b", "b": 1, "s": "s", "f": "s/all.T",
                        "l": 2, "n": "b", "r": "compile", "col": 1},
                       {"id": "s:c", "b": 1, "s": "s", "f": "s/all.T",
                        "l": 3, "n": "c", "r": "compile", "col": 2},
                   ]}
        runs_data = {"runs": [
            {"run_id": "stock", "commit": "UNBOUND:stock-oracle",
             "timestamp": "2026-01-01T00:00:00+00:00",
             "target": "stock-ghc-oracle", "way": "normal",
             "outcomes": {"s:a": "PASS", "s:b": "PASS", "s:c": "FAIL"}},
            {"run_id": "jvm", "commit": "UNBOUND:jvm-row",
             "timestamp": "2026-01-02T00:00:00+00:00",
             "target": "jvm", "way": "normal",
             "outcomes": {"s:a": "PASS", "s:b": "FAIL"}},
        ]}
        return catalog, runs_data

    def test_kpi_cards_present_and_live(self):
        catalog, runs_data = self._mini()
        doc = tpm.render_html(catalog, runs_data)
        for token in ("kpiPass", "kpiPassBar", "kpiParity", "kpiCommit",
                      "kpiScope", "Latest Pass Rate", "Stock GHC Parity",
                      "Latest Commit", "Current View / Scope", "Show All",
                      "Each pixel column is one upstream GHC 9.14 test",
                      "from oldest to newest",
                      "max-width:1480px", "#0b1120", "#111827",
                      "tabular-nums"):
            self.assertIn(token, doc)
        # Static first paint matches the newest jvm row: 1/3 PASS, stock
        # parity 1/2 (a green, b red, c not stock-passing), scope all bands.
        self.assertIn("<b>1 / 3</b>", doc)
        self.assertIn("<b>50.0%</b><span>of 2 stock-passing</span>", doc)
        self.assertIn("All 1 bands", doc)
        for token in ("updateKpis", "updateLegend", "latestCounts",
                      "greening vs prior"):
            self.assertIn(token, tpm.VIEWER_JS)

    def test_unified_band_strip_replaces_sparkbars(self):
        catalog, runs_data = self._mini()
        doc = tpm.render_html(catalog, runs_data)
        self.assertIn('<nav id="bands"', doc)
        self.assertIn('data-band="_all_"', doc)
        self.assertIn('data-band="1"', doc)
        self.assertIn("bname", doc)
        self.assertIn("bcount", doc)
        self.assertIn("bandbar", doc)
        self.assertNotIn('id="sparkbars"', doc)
        self.assertNotIn('id="score"', doc)
        self.assertNotIn('id="info"', doc)
        for token in ("updateBandBars", "bandCols", "bndsName",
                      "markBandButtons"):
            self.assertIn(token, tpm.VIEWER_JS)

    def test_legend_shows_latest_row_counts(self):
        catalog, runs_data = self._mini()
        doc = tpm.render_html(catalog, runs_data)
        self.assertIn("Color Legend", doc)
        self.assertIn("legcount", doc)
        # Newest jvm row over the full scope: P/F/N exactly once each.
        self.assertIn("<b>PASS</b> <b class=\"legcount\">1</b>", doc)
        self.assertIn("<b>FAIL</b> <b class=\"legcount\">1</b>", doc)
        self.assertIn("<b>NOT_RUN</b> <b class=\"legcount\">1</b>", doc)
        for status in ("EXPECTED_BROKEN", "UNEXPECTED_PASS", "BLOCKED",
                       "SKIPPED"):
            self.assertIn("<b>%s</b> <b class=\"legcount\">0</b>" % status,
                          doc)

    def test_pinned_baseline_row_on_canvas(self):
        catalog, runs_data = self._mini()
        doc = tpm.render_html(catalog, runs_data)
        self.assertIn("stockpill", doc)
        self.assertIn("rowgap", doc)
        js = tpm.VIEWER_JS
        for token in ("BASELINE_GAP", "drawFrame", "rowHeightFor",
                      "drawImage(off, view.x0, 0, vw, 1",
                      "rgba(226,232,240,0.16)", "hoverX"):
            self.assertIn(token, js)
        # Generous rows for few commits, compact rows for long histories.
        self.assertIn("n <= 10", js)
        self.assertIn("n >= 50", js)

    def test_search_count_and_clear(self):
        catalog, runs_data = self._mini()
        doc = tpm.render_html(catalog, runs_data)
        self.assertIn('id="search"', doc)
        self.assertIn('id="searchCount"', doc)
        self.assertIn('id="searchClear"', doc)
        self.assertIn("Search test", doc)
        self.assertIn("no matches", tpm.VIEWER_JS)

    def test_latest_scope_stats_helper(self):
        catalog, runs_data = self._mini()
        self.assertEqual(tpm._default_facet_target_way(runs_data),
                         ("jvm", "normal"))
        (counts, parity_pct, parity_denom, delta_g, delta_r, latest,
         _prev, _base, target, way) = tpm._latest_scope_stats(
             catalog, runs_data)
        self.assertEqual((target, way), ("jvm", "normal"))
        self.assertEqual(
            counts, {"PASS": 1, "FAIL": 1, "EXPECTED_BROKEN": 0,
                     "UNEXPECTED_PASS": 0, "BLOCKED": 0, "SKIPPED": 0,
                     "NOT_RUN": 1})
        self.assertEqual(parity_denom, 2)
        self.assertAlmostEqual(parity_pct, 50.0)
        # Newest jvm row vs the missing (empty) prior row: no greening yet
        # on this fixture (single target row); the helper still reports
        # the newest run.
        self.assertEqual(latest["run_id"], "jvm")
        self.assertIsNone(_prev)
        self.assertEqual((delta_g, delta_r), (0, 0))

    def test_real_page_kpi_numbers(self):
        catalog = json.loads(CATALOG.read_text(encoding="utf-8"))
        runs_data = json.loads(
            (REPO / "docs" / "reports" / "testsuite-pixel-normal.json")
            .read_text(encoding="utf-8"))
        (counts, parity_pct, parity_denom, _g, _r, _latest, _prev,
         _base, _t, _w) = tpm._latest_scope_stats(catalog, runs_data)
        self.assertEqual(sum(counts.values()), len(catalog["tests"]))
        self.assertEqual(parity_denom, 7776)
        doc = tpm.render_html(catalog, runs_data)
        self.assertIn("of 7776 stock-passing", doc)


class MultiwayUx4Test(unittest.TestCase):
    """WO-PIXEL-MULTIWAY-UX: multi-way facet rows + live HTML verification.

    INV-QUAL-007 triad on a 4-facet multi-row store: ``stock-ghc-oracle``
    baseline plus ``jvm-temurin`` ``normal`` (6 rows) / ``optasm`` (2
    rows) / ``O2`` (1 row).  The viewer renders one facet at a time with
    the stock row pinned, so multi-way comparison means: honest per-way
    labels, stock parity % on every row card, greening delta vs the
    prior row of the same facet, and a 5-marker per-column history that
    caps cleanly once a facet grows past five rows.
    """

    STOCK = "stock-ghc-oracle"

    def _multiway(self):
        catalog = {"bands": [{"order": 1, "id": "b-one"}],
                   "tests": [
                       {"id": "s:a", "b": 1, "s": "s", "f": "s/all.T",
                        "l": 1, "n": "a", "r": "compile", "col": 0},
                       {"id": "s:b", "b": 1, "s": "s", "f": "s/all.T",
                        "l": 2, "n": "b", "r": "compile", "col": 1},
                       {"id": "s:c", "b": 1, "s": "s", "f": "s/all.T",
                        "l": 3, "n": "c", "r": "compile", "col": 2},
                       {"id": "s:d", "b": 1, "s": "s", "f": "s/all.T",
                        "l": 4, "n": "d", "r": "compile", "col": 3},
                   ]}

        def run(rid, commit, ts, target, way, outcomes):
            return {"run_id": rid, "commit": commit, "timestamp": ts,
                    "target": target, "way": way, "outcomes": outcomes}

        runs_data = {"runs": [
            run("s0", "UNBOUND:stock-oracle", "2026-01-01T00:00:00+00:00",
                self.STOCK, "normal",
                {"s:a": "PASS", "s:b": "PASS",
                 "s:c": "FAIL", "s:d": "PASS"}),
            run("n1", "111111111111", "2026-01-02T00:00:00+00:00",
                "jvm-temurin", "normal",
                {"s:a": "PASS", "s:b": "FAIL:COMPILE",
                 "s:c": "NOT_RUN", "s:d": "PASS"}),
            run("n2", "222222222222", "2026-01-03T00:00:00+00:00",
                "jvm-temurin", "normal",
                {"s:a": "PASS", "s:b": "PASS",
                 "s:c": "FAIL:RUNTIME", "s:d": "PASS"}),
            run("n3", "333333333333", "2026-01-04T00:00:00+00:00",
                "jvm-temurin", "normal",
                {"s:a": "FAIL:OUTPUT_MISMATCH", "s:b": "PASS",
                 "s:c": "PASS", "s:d": "SKIPPED"}),
            run("n4", "444444444444", "2026-01-05T00:00:00+00:00",
                "jvm-temurin", "normal",
                {"s:a": "PASS", "s:b": "FAIL:STDERR_MISMATCH",
                 "s:c": "EXPECTED_BROKEN", "s:d": "BLOCKED"}),
            run("n5", "555555555555", "2026-01-06T00:00:00+00:00",
                "jvm-temurin", "normal",
                {"s:a": "PASS", "s:b": "FAIL",
                 "s:c": "FAIL", "s:d": "PASS"}),
            run("n6", "666666666666", "2026-01-07T00:00:00+00:00",
                "jvm-temurin", "normal",
                {"s:a": "PASS", "s:b": "PASS",
                 "s:c": "PASS", "s:d": "UNEXPECTED_PASS"}),
            run("o1", "111111111111", "2026-01-02T00:00:00+00:00",
                "jvm-temurin", "optasm",
                {"s:a": "PASS", "s:b": "FAIL:COMPILE_TIMEOUT",
                 "s:c": "PASS", "s:d": "SKIPPED"}),
            run("o2", "222222222222", "2026-01-03T00:00:00+00:00",
                "jvm-temurin", "optasm",
                {"s:a": "PASS", "s:b": "FAIL:EXIT_CODE_MISMATCH",
                 "s:c": "EXPECTED_BROKEN", "s:d": "PASS"}),
            run("t1", "111111111111", "2026-01-02T00:00:00+00:00",
                "jvm-temurin", "O2",
                {"s:a": "FAIL:RUNTIME", "s:b": "PASS",
                 "s:c": "PASS", "s:d": "PASS"}),
        ]}
        return catalog, runs_data

    def test_regression_fine_grained_fail_codes_named_in_legend(self):
        # Regression: every FAIL:* verdict the matrix runner emits
        # bucketed to coarse FAIL, but no code string appeared anywhere
        # in the HTML -- a red pixel was undecodable in the viewer.
        # The legend now names each bucketed code (plus the upstream
        # "expected fail" wording behind EXPECTED_BROKEN).
        catalog, runs_data = self._multiway()
        for code in ("FAIL:COMPILE", "FAIL:COMPILE_TIMEOUT",
                     "FAIL:RUNTIME", "FAIL:OUTPUT_MISMATCH",
                     "FAIL:STDERR_MISMATCH", "FAIL:EXIT_CODE_MISMATCH"):
            with self.subTest(code=code):
                self.assertEqual(tpm.canonical_status(code), "FAIL")
        doc = tpm.render_html(catalog, runs_data)
        for code in ("FAIL:COMPILE", "FAIL:COMPILE_TIMEOUT",
                     "FAIL:RUNTIME", "FAIL:OUTPUT_MISMATCH",
                     "FAIL:STDERR_MISMATCH", "FAIL:EXIT_CODE_MISMATCH"):
            with self.subTest(code=code):
                self.assertIn(code, doc)
        self.assertIn("expected fail", doc.lower())

    def test_positive_multiway_facets_and_honest_labels(self):
        # Positive (+): all four facets ingest to their own row sets
        # and every way renders its honest flags (never bare optasm
        # on the managed target); the stock baseline row pins cleanly.
        catalog, runs_data = self._multiway()
        expect_rows = {(self.STOCK, "normal"): 1,
                       ("jvm-temurin", "normal"): 6,
                       ("jvm-temurin", "optasm"): 2,
                       ("jvm-temurin", "O2"): 1}
        for (target, way), nrows in expect_rows.items():
            with self.subTest(facet=(target, way)):
                fruns = tpm.facet_runs(runs_data["runs"], target, way)
                self.assertEqual(len(fruns), nrows)
                matrix = tpm.facet_matrix(catalog, fruns)
                self.assertEqual(len(matrix), nrows)
                self.assertTrue(all(len(row) == 4 for row in matrix))
        self.assertEqual(tpm.facet_display_label("jvm-temurin", "normal"),
                         "jvm-temurin / normal (-O0)")
        self.assertEqual(tpm.facet_display_label("jvm-temurin", "optasm"),
                         "jvm-temurin / opt (-O1)")
        self.assertEqual(tpm.facet_display_label("jvm-temurin", "O2"),
                         "jvm-temurin / O2 (-O2)")
        self.assertEqual(
            tpm.facet_display_label(self.STOCK, "normal"),
            "stock-ghc-oracle / normal (-O0)")
        for token in ("MANAGED_RE", "function wayLabel", "facetLabel",
                      "function wayTip", "opt (-O1)", "O2 (-O2)"):
            self.assertIn(token, tpm.VIEWER_JS)
        doc = tpm.render_html(catalog, runs_data)
        for token in ("stockpill", "rowlabels", "tip-trend",
                      "window.PIXEL_MATRIX"):
            self.assertIn(token, doc)
        payload = tpm.viewer_payload(catalog, runs_data)
        normal = [r for r in payload["runs"]
                  if r["target"] == "jvm-temurin" and r["way"] == "normal"]
        self.assertEqual([r["commit"][:6] for r in normal],
                         ["111111", "222222", "333333",
                          "444444", "555555", "666666"])

    def test_positive_parity_vs_stock_and_delta_vs_prior(self):
        # Positive (+): newest normal row (P/P/P/U) scores 2/3 stock
        # parity (d went UNEXPECTED_PASS, missing stock parity) and a
        # +2/-1 greening delta vs the prior row (b,c greened; d reddened).
        catalog, runs_data = self._multiway()
        (counts, parity_pct, parity_denom, delta_g, delta_r,
         latest, prev, _base, target, way) = tpm._latest_scope_stats(
             catalog, runs_data)
        self.assertEqual((target, way), ("jvm-temurin", "normal"))
        self.assertEqual(counts["PASS"], 3)
        self.assertEqual(counts["UNEXPECTED_PASS"], 1)
        self.assertEqual(parity_denom, 3)
        self.assertAlmostEqual(parity_pct, 100.0 * 2 / 3)
        self.assertEqual((delta_g, delta_r), (2, 1))
        self.assertEqual(latest["run_id"], "n6")
        self.assertEqual(prev["run_id"], "n5")
        doc = tpm.render_html(catalog, runs_data)
        self.assertIn("<b>3 / 4</b>", doc)
        self.assertIn("<b>66.7%</b><span>of 3 stock-passing</span>", doc)
        self.assertIn("<b>+2 / -1</b>", doc)

    def test_positive_reset_gutter_tooltips_five_marker_history(self):
        # Positive (+): one-click Reset -> All, hash-only left gutter
        # with stock pill, rich hover cards, and the per-column trend
        # capped at five markers across the six normal rows.
        import re
        catalog, runs_data = self._multiway()
        doc = tpm.render_html(catalog, runs_data)
        for token in ("_all_", "All bands", "Show All", "showAll",
                      "Reset", "Escape", "Esc to reset", "defaultFacet",
                      "resetBand", "shortHash"):
            with self.subTest(token=token):
                self.assertIn(token, doc + tpm.VIEWER_JS)
        self.assertIn("shortHash(base.r.commit) + ' stock'", tpm.VIEWER_JS)
        self.assertIn("labelDiv(shortHash(row.r.commit)", tpm.VIEWER_JS)
        # The gutter stays hash-only: row counts and parity/delta lines
        # live in the hover card, never in the label text.
        self.assertNotIn("stock-parity", tpm.VIEWER_JS)
        self.assertNotIn(" green'", tpm.VIEWER_JS)
        self.assertNotIn(" red'", tpm.VIEWER_JS)
        # Left-aligned gutter: the .rowlabel rule sets no centering or
        # right alignment (default UA left wins inside the flex column).
        m = re.search(r"\.rowlabel\{[^}]*\}", doc)
        self.assertIsNotNone(m)
        self.assertNotIn("text-align", m.group(0))
        for token in ("tip-head", "tip-runner", "tip-trend", "trendHtml",
                      "pixelCardFor", "rowCardHtml", "rowSummaryLine",
                      "showTip", "placeTip", "commit_subject", "timestamp",
                      "ring", "% of stock", "vs prior", "Only stock-passing",
                      "Highlight newly green"):
            with self.subTest(token=token):
                self.assertIn(token, doc + tpm.VIEWER_JS)
        # Six normal rows engage the five-marker cap exactly.
        fruns = tpm.facet_runs(runs_data["runs"],
                               "jvm-temurin", "normal")
        self.assertEqual(len(fruns), 6)
        self.assertIn("fr.length - 5", tpm.VIEWER_JS)
        self.assertEqual(min(5, len(fruns)), 5)
        # Static first paint scores the newest normal row live.
        for status, want in (("PASS", 3), ("UNEXPECTED_PASS", 1),
                             ("FAIL", 0), ("NOT_RUN", 0)):
            self.assertIn('<b>%s</b> <b class="legcount">%d</b>'
                          % (status, want), doc)

    def test_negative_corrupt_multiway_store_fails_closed(self):
        # Negative (-): one corrupt cell poisons its facet loudly, an
        # unknown way never rewrites its label, and unequal-shape
        # diffs refuse instead of silently truncating rows.
        import copy
        catalog, runs_data = self._multiway()
        bad = copy.deepcopy(runs_data)
        bad["runs"][7]["outcomes"]["s:a"] = "BOGUS_STATUS"
        with self.assertRaises(ValueError):
            tpm.viewer_payload(catalog, bad)
        with self.assertRaises(ValueError):
            tpm.render_html(catalog, bad)
        self.assertEqual(tpm.way_display_label("mystery-way",
                                               "jvm-temurin"),
                         "mystery-way")
        with self.assertRaises(ValueError):
            tpm.diff_matrices([["PASS", "FAIL"]], [["PASS"]])

    def test_live_pinned_html_renders_multiway_ux(self):
        # Live verification on the pinned 10,801-column store: the
        # re-rendered page carries every multi-way UX control.
        # Lane 67: the live store is canonical-only, so the default
        # facet is the two-row stock/normal facet (Lane 75 unified the
        # legacy stock-ghc-oracle label into canonical stock).
        catalog = json.loads(CATALOG.read_text(encoding="utf-8"))
        runs_data = json.loads(
            (REPO / "docs" / "reports" / "testsuite-pixel-normal.json")
            .read_text(encoding="utf-8"))
        self.assertEqual(tpm._default_facet_target_way(runs_data),
                         ("stock", "normal"))
        doc = tpm.render_html(catalog, runs_data)
        for token in ("_all_", "Reset", "Escape", "Color Legend",
                      "stockpill", "rowlabels", "trendHtml",
                      "rowCardHtml", "pixelCardFor", "% of stock",
                      "Only stock-passing", "Highlight newly green",
                      "FAIL:COMPILE", "FAIL:COMPILE_TIMEOUT",
                      "FAIL:RUNTIME", "FAIL:OUTPUT_MISMATCH",
                      "FAIL:STDERR_MISMATCH", "FAIL:EXIT_CODE_MISMATCH",
                      "MANAGED_RE", "opt (-O1)"):
            with self.subTest(token=token):
                self.assertIn(token, doc + tpm.VIEWER_JS)


# Note [Composition NaN probe is SVG-scoped]
# ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
# The bare ``NaN`` token also matches the static dashboard-chrome
# JS that ships on every page (``Number(h.disk_used_pct):NaN``
# fail-closed fallback guards, guarded by ``isFinite`` at use),
# so a full-document substring probe false-positives on content
# no composition store can influence.  The honest chart
# contract -- every emitted coordinate is a finite number -- is
# the word-boundary probe (``dominant-baseline`` SVG attributes
# excluded by the boundary, as in the Lane 60 progress-chart
# legs) on the composition ``<svg>`` fragment, which is the only
# surface carrying computed chart geometry.  A ``NaN`` /
# ``Infinity`` coordinate inside that fragment still fails the
# suite, and the zero-total JS guards stay pinned below.
_NAN_WORD_RE = re.compile(r"(?<![A-Za-z])nan(?![A-Za-z])")


def _composition_svg_fragment(doc):
    """Return the ``<svg id="compositionChart">...</svg>`` fragment."""
    start = doc.index('<svg id="compositionChart"')
    return doc[start:doc.index("</svg>", start)]


class CompositionChartTest(unittest.TestCase):
    """WO-PIXEL-STACKED-COMPOSITION-CHART INV-QUAL-007 triad.

    Stacked Test-Composition-Over-Time chart: fine-grained FAIL:COMPILE
    (C) / TIMEOUT (T) codes travel in a parallel payload dict while the
    coarse pixel raster stays intact; small histories render stacked
    bars, long histories render a stacked area, and empty scopes degrade
    without NaN coordinates or JS division-by-zero.
    """

    def _catalog(self, n=4):
        tests = [{"id": "s:t%d" % i, "b": 1, "s": "s", "f": "s/all.T",
                  "l": i + 1, "n": "t%d" % i, "r": "compile", "col": i}
                 for i in range(n)]
        return {"bands": [{"order": 1, "id": "b-one"}], "tests": tests}

    def _run(self, rid, commit, ts, target, way, outcomes):
        return {"run_id": rid, "commit": commit, "timestamp": ts,
                "target": target, "way": way, "outcomes": outcomes}

    def _stock(self):
        return self._run("stock", "UNBOUND:stock-oracle",
                         "2026-01-01T00:00:00+00:00",
                         "stock-ghc-oracle", "normal",
                         {"s:t0": "PASS", "s:t1": "PASS",
                          "s:t2": "FAIL", "s:t3": "PASS"})

    def _jvm_row(self, k):
        verdicts = ["PASS", "FAIL", "FAIL:COMPILE",
                    "FAIL:COMPILE_TIMEOUT", "FAIL:RUN_TIMEOUT",
                    "EXPECTED_BROKEN", "UNEXPECTED_PASS",
                    "BLOCKED", "SKIPPED", "NOT_RUN"]
        outcomes = {"s:t%d" % i: verdicts[(k + i) % len(verdicts)]
                    for i in range(4)}
        return self._run("j%d" % k, "%040d" % (k + 1),
                         "2026-01-%02dT00:00:00+00:00" % (k + 2),
                         "jvm", "normal", outcomes)

    def test_positive_bars_small_history(self):
        # Positive (+): stock + 2 commits render crisp stacked bars with
        # the full bucket set and a dashed baseline divider.
        catalog = self._catalog()
        runs_data = {"runs": [self._stock(), self._jvm_row(0),
                              self._jvm_row(1)]}
        series, show_base = tpm._composition_series(
            catalog, runs_data, "jvm", "normal")
        self.assertEqual(len(series), 3)
        self.assertTrue(show_base)
        self.assertTrue(series[0]["isBaseline"])
        # Fine buckets split C/T out of the coarse FAIL red
        # (t0 PASS, t1 FAIL, t2 FAIL:COMPILE, t3 COMPILE_TIMEOUT).
        self.assertEqual(series[1]["counts"]["FAIL:COMPILE"], 1)
        self.assertEqual(series[1]["counts"]["TIMEOUT"], 1)
        self.assertEqual(series[1]["counts"]["FAIL"], 1)
        doc = tpm.render_html(catalog, runs_data)
        self.assertIn('<svg id="compositionChart"', doc)
        self.assertIn('height="128"', doc)
        self.assertIn('data-mode="bars"', doc)
        self.assertIn("Test Composition Over Time", doc)
        self.assertIn("tabular-nums", doc)
        for token in ("PASS", "FAIL", "FAIL:COMPILE", "TIMEOUT",
                      "BLOCKED", "SKIPPED", "comp-bar", "stroke-dasharray",
                      'rx="2"', "compTip", "compLegend", "compSubtitle",
                      "100%", "50%", "0%"):
            with self.subTest(token=token):
                self.assertIn(token, doc)
        for color in ("#22c55e", "#ef4444", "#f97316", "#ec4899",
                      "#a855f7", "#334155"):
            with self.subTest(color=color):
                self.assertIn(color, doc)
        # See Note [Composition NaN probe is SVG-scoped]: the
        # computed-coordinate surface is the chart fragment.
        svg = _composition_svg_fragment(doc)
        self.assertEqual(_NAN_WORD_RE.findall(svg.lower()), [])
        self.assertNotIn("Infinity", svg)

    def test_positive_area_large_history(self):
        # Positive (+): 7+ slots switch to the 100% stacked area with a
        # hover rule, dots layer, and overlay.
        catalog = self._catalog()
        runs_data = {"runs": [self._stock()] +
                     [self._jvm_row(k) for k in range(7)]}
        series, _ = tpm._composition_series(catalog, runs_data, "jvm",
                                            "normal")
        self.assertEqual(len(series), 8)
        doc = tpm.render_html(catalog, runs_data)
        self.assertIn('<svg id="compositionChart"', doc)
        self.assertIn('data-mode="area"', doc)
        for token in ("comp-layer", "compOverlay", "compHover", "compRule",
                      "compDots", "FAIL:COMPILE", "TIMEOUT", "renderComposition",
                      "compSvg", "compTipHtml", "wireCompBars",
                      "No composition data for this scope"):
            with self.subTest(token=token):
                self.assertIn(token, doc + tpm.VIEWER_JS)
        # See Note [Composition NaN probe is SVG-scoped].
        svg = _composition_svg_fragment(doc)
        self.assertEqual(_NAN_WORD_RE.findall(svg.lower()), [])
        self.assertNotIn("Infinity", svg)

    def test_positive_fine_codes_keep_coarse_pixels(self):
        # Positive (+): C/T ride a parallel dict; the coarse raster and
        # every existing pixel color stay byte-identical.
        catalog = self._catalog()
        runs_data = {"runs": [self._jvm_row(0)]}
        payload = tpm.viewer_payload(catalog, runs_data)
        prow = payload["runs"][0]
        self.assertEqual(prow["outcomes"], {"0": "P", "1": "F",
                                            "2": "F", "3": "F"})
        self.assertEqual(prow["fine"], {"0": "P", "1": "F",
                                        "2": "C", "3": "T"})
        self.assertEqual(tpm.fine_bucket("FAIL:COMPILE"), "FAIL:COMPILE")
        self.assertEqual(tpm.fine_bucket("FAIL:COMPILE_TIMEOUT"),
                         "TIMEOUT")
        self.assertEqual(tpm.fine_bucket("FAIL:RUN_TIMEOUT"), "TIMEOUT")
        self.assertEqual(tpm.fine_bucket("FAIL:TIMEOUT"), "TIMEOUT")
        self.assertEqual(tpm.fine_bucket("FAIL:RUNTIME"), "FAIL")
        self.assertEqual(tpm.fine_bucket("PASS"), "PASS")
        self.assertEqual(tpm._FINE_CHAR["FAIL:COMPILE"], "C")
        self.assertEqual(tpm._FINE_CHAR["TIMEOUT"], "T")
        with self.assertRaises(ValueError):
            tpm.fine_bucket("BOGUS_STATUS")

    def test_positive_live_rerender(self):
        # Positive (+): the pinned 10,796-column store re-renders with
        # the chart and real C/T swatches, with zero NaN coordinates.
        # The expected bars/area mode is derived from the default
        # facet's series length (same ``<= 6`` threshold as
        # ``_composition_svg``): the store grows as runs are
        # harvested, so pinning one mode would rot.
        catalog = json.loads(CATALOG.read_text(encoding="utf-8"))
        runs_data = json.loads(
            (REPO / "docs" / "reports" / "testsuite-pixel-normal.json")
            .read_text(encoding="utf-8"))
        target, way = tpm._default_facet_target_way(runs_data)
        series, _ = tpm._composition_series(
            catalog, runs_data, target, way)
        self.assertGreater(len(series), 0)
        expected_mode = "bars" if len(series) <= 6 else "area"
        doc = tpm.render_html(catalog, runs_data)
        self.assertIn('<svg id="compositionChart"', doc)
        self.assertIn('data-mode="%s"' % expected_mode, doc)
        for token in ("Test Composition Over Time", "FAIL:COMPILE",
                      "TIMEOUT", "#f97316", "#ec4899", "compTip",
                      "renderComposition"):
            with self.subTest(token=token):
                self.assertIn(token, doc + tpm.VIEWER_JS)
        # See Note [Composition NaN probe is SVG-scoped].
        svg = _composition_svg_fragment(doc)
        self.assertEqual(_NAN_WORD_RE.findall(svg.lower()), [])
        self.assertNotIn("Infinity", svg)

    def test_negative_empty_and_not_run_scope_degrades(self):
        # Negative (-): empty/all-NOT_RUN scopes and zero-match search
        # filters degrade to a labeled empty chart -- never NaN, never
        # a JS division-by-zero.
        catalog = self._catalog()
        # A facet with no recorded outcomes at all: every cell NOT_RUN.
        runs_data = {"runs": [self._run(
            "j0", "abcdef1234567890abcd", "2026-01-02T00:00:00+00:00",
            "jvm", "normal", {})]}
        series, _ = tpm._composition_series(catalog, runs_data, "jvm",
                                            "normal")
        self.assertEqual(series[0]["counts"]["NOT_RUN"], 4)
        doc = tpm.render_html(catalog, runs_data)
        self.assertIn('<svg id="compositionChart"', doc)
        self.assertIn("NOT_RUN", doc)
        # See Note [Composition NaN probe is SVG-scoped]: the
        # computed-coordinate surface is the chart fragment.
        svg = _composition_svg_fragment(doc)
        self.assertEqual(_NAN_WORD_RE.findall(svg.lower()), [])
        self.assertNotIn("Infinity", svg)
        # An unknown band selects zero columns: labeled empty SVG.
        empty_series, _ = tpm._composition_series(
            catalog, runs_data, "jvm", "normal", band=999)
        self.assertEqual(empty_series[0]["total"], 0)
        svg = tpm._composition_svg(empty_series, False)
        self.assertIn("No composition data for this scope", svg)
        self.assertNotIn("NaN", svg)
        self.assertIn("No composition data for this scope", tpm.VIEWER_JS)
        # Every live division is guarded by a zero-total check.
        self.assertIn("entry.total ?", tpm.VIEWER_JS)
        self.assertIn("series.every", tpm.VIEWER_JS)


class RunSummaryHoverTest(unittest.TestCase):
    """WO-PIXEL-SUMMARY-HOVER INV-QUAL-007 triad: summary capture + hover."""

    _UPSTREAM_SUMMARY = (
        "OVERALL SUMMARY for test run started at Thu Nov 27 10:00:00 UTC 2026\n"
        "  6100 total tests, which gave rise to\n"
        "  6100 test cases, of which\n"
        "  7 were skipped\n"
        "  0 had missing libraries\n"
        "  6000 expected passes\n"
        "  10 expected failures\n"
        "  0 caused framework failures\n"
        "  5 unexpected passes\n"
        "  70 unexpected failures\n"
        "  1 unexpected stat failures\n"
        "  0 fragile tests\n"
        "\n"
        "Unexpected passes:\n"
        "   concurrent  T1234 [bad] (normal)\n"
        "Unexpected failures:\n"
        "   codeGen/should_run  PopCnt [output mismatch] (normal)\n"
    )

    def _mini_catalog(self):
        tests = [
            {"id": "concurrent:T1234", "b": 1, "s": "concurrent",
             "f": "c/all.T", "l": 1, "n": "T1234", "r": "compile",
             "col": 0},
            {"id": "codeGen/should_run:PopCnt", "b": 1,
             "s": "codeGen/should_run", "f": "c/all.T", "l": 2,
             "n": "PopCnt", "r": "compile", "col": 1},
        ]
        return {"bands": [], "tests": tests}

    def test_positive_extract_keeps_totals_drops_per_test_list(self):
        # Positive (+): a realistic upstream GHC summary keeps the
        # OVERALL SUMMARY header/totals and excludes the verbose lists.
        block = tpm.extract_overall_summary_block(self._UPSTREAM_SUMMARY)
        self.assertIn("OVERALL SUMMARY for test run", block)
        self.assertIn("6000 expected passes", block)
        self.assertIn("70 unexpected failures", block)
        self.assertNotIn("Unexpected failures:", block)
        self.assertNotIn("Unexpected passes:", block)
        self.assertNotIn("PopCnt", block)
        # Path input reads the file; caps bound the hover payload.
        import tempfile
        big = ("OVERALL SUMMARY for test run started at X\n"
               + "".join("  %d expected passes\n" % i for i in range(100)))
        with tempfile.NamedTemporaryFile("w", suffix=".txt",
                                         delete=False) as fh:
            fh.write(big)
            path = fh.name
        try:
            capped = tpm.extract_overall_summary_block(path)
        finally:
            Path(path).unlink()
        self.assertLessEqual(len(capped.splitlines()),
                             tpm._SUMMARY_MAX_LINES)
        self.assertLessEqual(len(capped), tpm._SUMMARY_MAX_CHARS)
        long_lines = ("OVERALL SUMMARY for test run started at X\n"
                      + "  " + "9" * 5000 + "\n")
        self.assertLessEqual(
            len(tpm.extract_overall_summary_block(long_lines)),
            tpm._SUMMARY_MAX_CHARS)

    def test_positive_ingest_stores_summary_and_payload_renders_hooks(self):
        # Positive (+): ingest_runtests stores summary_text/source and the
        # viewer payload + HTML carry the hover hooks.
        import tempfile
        by_id = {t["id"]: t for t in self._mini_catalog()["tests"]}
        junit = ('<testsuite>'
                 '<testcase classname="normal" name="T1234(normal)"/>'
                 '<testcase classname="normal" name="PopCnt(normal)">'
                 '<failure type="failure">boom</failure></testcase>'
                 '</testsuite>')
        with tempfile.TemporaryDirectory() as tmp:
            junit_p = Path(tmp) / "junit.xml"
            junit_p.write_text(junit, encoding="utf-8")
            sum_p = Path(tmp) / "summary.txt"
            sum_p.write_text(self._UPSTREAM_SUMMARY, encoding="utf-8")
            runs = tpm.ingest_runtests(str(junit_p), by_id,
                                      summary_path=str(sum_p),
                                      target="jvm", way="normal",
                                      commit="abcdef1234567890")
        self.assertEqual(runs[0]["summary_source"], "runtests")
        self.assertIn("OVERALL SUMMARY", runs[0]["summary_text"])
        self.assertNotIn("PopCnt [output mismatch]",
                         runs[0]["summary_text"])
        catalog = self._mini_catalog()
        payload = tpm.viewer_payload(
            catalog, {"runs": runs})
        self.assertEqual(payload["runs"][0]["summary_source"], "runtests")
        self.assertIn("OVERALL SUMMARY",
                      payload["runs"][0]["summary_text"])
        doc = tpm.render_html(catalog, {"runs": runs})
        self.assertIn("comp-summary-pre", doc)
        self.assertIn("runtests.py summary", doc)
        self.assertIn("summaryPreHtml", tpm.VIEWER_JS)
        self.assertIn("summary_text", tpm.VIEWER_JS)

    def test_positive_legacy_run_synthesizes_summary(self):
        # Positive (+): runs without a stored block fall back cleanly.
        catalog = self._mini_catalog()
        runs_data = {"runs": [{
            "run_id": "legacy", "commit": "UNBOUND:legacy",
            "timestamp": "2026-01-02T00:00:00+00:00",
            "target": "jvm", "way": "normal",
            "outcomes": {"concurrent:T1234": "PASS",
                         "codeGen/should_run:PopCnt": "FAIL:COMPILE"},
        }]}
        payload = tpm.viewer_payload(catalog, runs_data)
        row = payload["runs"][0]
        self.assertEqual(row["summary_source"], "synthesized")
        # Lane 53 canonical SUMMARY block from the exact outcomes.
        self.assertIn("SUMMARY \u2014 jvm / Normal", row["summary_text"])
        self.assertIn("Total catalog tests:", row["summary_text"])
        self.assertIn("PASS:", row["summary_text"])
        self.assertIn("FAIL (runtime):", row["summary_text"])
        self.assertIn("FAIL:COMPILE:", row["summary_text"])
        text = tpm.format_synthesized_summary(runs_data["runs"][0])
        self.assertIn("jvm", text)
        self.assertIn("normal", text)

    def test_negative_malformed_summary_fails_closed_and_escapes(self):
        # Negative (-): truncated/malformed/empty inputs fail closed to
        # "" (callers synthesize) and hostile markup never leaks raw HTML.
        self.assertEqual(tpm.extract_overall_summary_block(""), "")
        self.assertEqual(
            tpm.extract_overall_summary_block("no header here\n"), "")
        self.assertEqual(
            tpm.extract_overall_summary_block(
                "OVERALL SUMMARY for test run started at X"),  # truncated
            "OVERALL SUMMARY for test run started at X")
        self.assertEqual(tpm.extract_overall_summary_block(None), "")
        self.assertEqual(tpm.extract_overall_summary_block(b"\xff\xfe"), "")
        evil = ("OVERALL SUMMARY for test run started at X\n"
                "  1 expected passes\n"
                "<script>alert(1)</script>\n"
                "Unexpected failures:\n"
                "   s  t [r] (normal)\n")
        block = tpm.extract_overall_summary_block(evil)
        self.assertIn("<script>", block)  # raw text kept, not executed
        catalog = self._mini_catalog()
        runs_data = {"runs": [{
            "run_id": "evil", "commit": "UNBOUND:evil",
            "timestamp": "", "target": "jvm", "way": "normal",
            "outcomes": {"concurrent:T1234": "PASS"},
            "summary_text": block, "summary_source": "runtests",
        }]}
        doc = tpm.render_html(catalog, runs_data)
        # The payload JSON escapes </ so no hostile text closes the
        # embedding <script> block (only the seven genuine closers remain:
        # payload, viewer, theme preload, theme toggle, the Lane 68
        # screenshot-mode redact toggle, the Lane 69 live client, and the
        # annotate client).
        self.assertEqual(doc.count("</script>"), 7)
        self.assertIn("<\\/script>", doc)
        # Tooltip rendering escapes via esc(): the unescaped payload never
        # reaches innerHTML.
        self.assertIn("esc(text)", tpm.VIEWER_JS)

    def test_comp_tip_uses_fixed_viewport_positioning(self):
        # Regression: compShowTip positions #compTip using viewport clientX/clientY;
        # position:absolute inside position:relative #compWrap double-offsets it
        # toward the bottom-right corner.
        catalog = self._mini_catalog()
        runs_data = {"runs": [{
            "run_id": "r1", "commit": "abc1234", "timestamp": "",
            "target": "jvm", "way": "normal",
            "outcomes": {"concurrent:T1234": "PASS"},
        }]}
        doc = tpm.render_html(catalog, runs_data)
        self.assertIn('id="compTip" role="tooltip" style="position:fixed;', doc)
        self.assertNotIn('id="compTip" role="tooltip" style="position:absolute;', doc)

    def test_extract_ghc914_summary_for_test_run_header(self):
        # Regression: GHC 9.14 --summary-file starts with "SUMMARY for test run"
        # (without "OVERALL").
        sample = (
            "Unexpected results from:\nTEST=\"foo\"\n\n"
            "SUMMARY for test run started at Thu Nov 26 16:26:03 2026\n"
            "0:21:59.619582 spent to go through\n"
            "    7780 expected passes\n"
            "Unexpected failures:\n"
            "   foo bar [exit 1] (normal)\n"
        )
        blk = tpm.extract_overall_summary_block(sample)
        self.assertTrue(blk.startswith("SUMMARY for test run started at"))
        self.assertIn("7780 expected passes", blk)
        self.assertNotIn("Unexpected failures:", blk)


class UnifiedWayGroupedMatrixTest(unittest.TestCase):
    """Lane 50: unified all-ways matrix grouped by optimization way.

    Additive coverage only: the single-facet viewer, composition chart,
    cluster panel, and every invariant above are untouched.  The unified
    section renders every present way group in canonical order with the
    stock baseline above the dashed divider and the Diff-vs-Stock
    toggle in the matrix toolbar.
    """

    def _two_way(self):
        catalog = {"bands": [{"order": 1, "id": "b-one"}],
                   "tests": [
                       {"id": "s:a", "b": 1, "s": "s",
                        "f": "s/all.T", "l": 1, "n": "a",
                        "r": "compile", "col": 0},
                       {"id": "s:b", "b": 1, "s": "s",
                        "f": "s/all.T", "l": 2, "n": "b",
                        "r": "compile", "col": 1},
                   ]}

        def run(rid, commit, ts, target, way, outcomes):
            return {"run_id": rid, "commit": commit, "timestamp": ts,
                    "target": target, "way": way, "outcomes": outcomes}

        runs_data = {"runs": [
            run("s0", "aaaaaaaaaaaaaaaa", "2026-01-01T00:00:00+00:00",
                "stock-ghc-oracle", "normal",
                {"s:a": "PASS", "s:b": "PASS"}),
            run("n1", "1111111111111111", "2026-01-02T00:00:00+00:00",
                "jvm-temurin", "normal",
                {"s:a": "PASS", "s:b": "FAIL"}),
            run("o1", "2222222222222222", "2026-01-03T00:00:00+00:00",
                "jvm-temurin", "optasm",
                {"s:a": "PASS", "s:b": "PASS"}),
        ]}
        return catalog, runs_data

    def test_unified_section_on_synthetic_store(self):
        catalog, runs_data = self._two_way()
        groups = tpm.unified_way_groups(runs_data)
        self.assertEqual([k for k, _ in groups], ["normal", "opt"])
        doc = tpm.render_html(catalog, runs_data)
        for token in ("unifiedMatrix", "Normal",
                      "Opt / Optasm", "u-stock-divide",
                      "ustock-missing", "not yet ingested",
                      "urowlabel", "All Outcomes", "Diff vs Stock Oracle",
                      "modeAll", "modeDiff", "ucanvas"):
            with self.subTest(token=token):
                self.assertIn(token, doc)

    def test_unified_section_on_real_store(self):
        catalog = json.loads(CATALOG.read_text(encoding="utf-8"))
        runs_data = json.loads(
            (REPO / "docs" / "reports" / "testsuite-pixel-normal.json")
            .read_text(encoding="utf-8"))
        groups = tpm.unified_way_groups(runs_data)
        keys = [k for k, _ in groups]
        # Canonical order is normal, opt, O2, then any other present
        # way sorted (WAY_GROUP_ORDER); the store carries graal-jar O2
        # rows since the Lane 68 O2 ingest, so O2 is present again.
        self.assertEqual(keys[:3], ["normal", "opt", "O2"])
        self.assertEqual(keys[3:], sorted(keys[3:]))
        doc = tpm.render_html(catalog, runs_data)
        for token in ("Normal",
                      "Opt / Optasm",
                      "ustock-missing",
                      "Diff vs Stock Oracle", "ucanvas"):
            with self.subTest(token=token):
                self.assertIn(token, doc)
        # Placeholder text appears iff at least one present way still
        # lacks a stock baseline (deterministically tested in
        # test_unified_section_on_synthetic_store above).
        any_missing_stock = any(
            not any(tpm.canonical_target_group(r.get("target")) == "stock"
                    for r in grp_runs)
            for _, grp_runs in groups
        )
        if any_missing_stock:
            self.assertIn("not yet ingested", doc)
        else:
            self.assertNotIn("not yet ingested", doc)


class UnifiedWayHeadTriadTest(unittest.TestCase):
    """INV-QUAL-007 triad for the unified way-header flag-chip fix.

    Regression: ``_unified_way_head_html`` used to emit the bare
    group title (``Normal``), so the server-rendered unified section
    missed the canonical viewer ``wayGroupTitle`` strings (``Normal
    · -O0``) that ``UnifiedWayGroupedMatrixTest`` requires; the two
    store tests above are the failing-first regression reproducers.
    Positive (+): every known group header carries its short flag
    chip, and an unknown-but-valid group renders its bare title.
    Negative (-): unknown or adversarial group keys never gain a
    fabricated flag suffix and never break out of the header cell.
    """

    def test_positive_known_groups_carry_flag_chip(self):
        expected = {
            "normal": "Normal \u00b7 -O0",
            "opt": "Opt / Optasm \u00b7 -O1",
            "O2": "O2 \u00b7 -O2",
        }
        for key, token in expected.items():
            with self.subTest(key=key):
                cell = tpm._unified_way_head_html(key, "50.0% of stock")
                self.assertIn(token, cell)
                self.assertIn("wayname", cell)

    def test_positive_unknown_group_renders_bare_title(self):
        cell = tpm._unified_way_head_html("threaded1", "no stock baseline")
        self.assertIn("threaded1", cell)
        self.assertNotIn("\u00b7", cell)

    def test_negative_unknown_group_gains_no_suffix(self):
        for key in ("threaded2", "", "O3"):
            with self.subTest(key=key):
                cell = tpm._unified_way_head_html(key, "no stock baseline")
                self.assertNotIn("\u00b7", cell)
                self.assertIn("uway-row", cell)

    def test_negative_adversarial_key_stays_escaped(self):
        evil = "<script>alert(1)</script>"
        cell = tpm._unified_way_head_html(evil, "no stock baseline")
        self.assertNotIn(evil, cell)
        self.assertIn(html.escape(evil), cell)
        self.assertNotIn("\u00b7", cell)


if __name__ == "__main__":
    unittest.main()
