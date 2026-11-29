# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 triad: standalone multi-way ``runtests.py`` contract.

Covers the zero-Hadrian ``scripts/run_upstream_runtests.py`` runner
(``TEST_HC=...``, no Hadrian) and the ``--from-runtests`` ingestor
(``scripts/testsuite_pixel_matrix.py ingest``) across the ``normal`` /
``optasm`` / ``O2`` / ``prof`` way forwarding, the JUnit XML +
``--summary-file`` round trip, and the status taxonomy (``PASS``,
``FAIL``, ``EXPECTED_BROKEN``, ``UNEXPECTED_PASS``, ``SKIPPED``,
``FAIL:COMPILE``, ``FAIL:COMPILE_TIMEOUT``) with zero ``NOT_RUN``
misclassifications among covered tests:

* regression: every way forwards verbatim with probed zero-Hadrian
  plumbing; summary verdicts override JUnit verdicts; ``FAIL:*``
  sub-statuses never collapse to ``NOT_RUN``;
* positive (``+``): all four ways ingest through the CLI into one
  merged store deterministically (byte-identical re-ingest), with
  exact columns, distinct facet labels, and a faithful scoreboard;
* negative (``-``): malformed JUnit XML, mismatched ``--target`` /
  ``--way``, path traversal in test case names, and unknown way
  tokens fail closed with actionable errors.
"""

import importlib.util
import io
import json
import os
import tempfile
import unittest
from contextlib import redirect_stdout
from pathlib import Path
from unittest import mock

REPO = Path(__file__).resolve().parents[2]
SCRIPTS = REPO / "scripts"


def _load(name):
    spec = importlib.util.spec_from_file_location(name, SCRIPTS / (name + ".py"))
    mod = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(mod)
    return mod


tpm = _load("testsuite_pixel_matrix")
runner = _load("run_upstream_runtests")

WAYS = ("normal", "optasm", "O2", "prof")


def _triad_catalog():
    """Six columns: one taxonomy pixel per covered verdict + one gap."""
    return {
        "schema": 1,
        "bands": [{"order": 1, "id": "multiway"}],
        "tests": [
            {"id": "mw/compile:MW001", "b": 1, "s": "mw/compile",
             "f": "testsuite/tests/mw/compile/all.T", "l": 1,
             "n": "MW001", "r": "compile", "col": 0},
            {"id": "mw/compile:MW002", "b": 1, "s": "mw/compile",
             "f": "testsuite/tests/mw/compile/all.T", "l": 2,
             "n": "MW002", "r": "compile_and_run", "col": 1},
            {"id": "mw/compile:MW003", "b": 1, "s": "mw/compile",
             "f": "testsuite/tests/mw/compile/all.T", "l": 3,
             "n": "MW003", "r": "compile",
             "g": ["expect_broken"], "xb": [4242], "col": 2},
            {"id": "mw/compile:MW004", "b": 1, "s": "mw/compile",
             "f": "testsuite/tests/mw/compile/all.T", "l": 4,
             "n": "MW004", "r": "compile",
             "g": ["expect_broken"], "xb": [4243], "col": 3},
            {"id": "mw/compile:MW005", "b": 1, "s": "mw/compile",
             "f": "testsuite/tests/mw/compile/all.T", "l": 5,
             "n": "MW005", "r": "compile", "col": 4},
            {"id": "mw/compile:MW006", "b": 1, "s": "mw/compile",
             "f": "testsuite/tests/mw/compile/all.T", "l": 6,
             "n": "MW006", "r": "compile", "col": 5},
        ],
    }


def _junit_for(way):
    return """\
<testsuites>
  <testsuite id="0" package="ghc" tests="5" failures="3" errors="0">
    <testcase classname="%(way)s" name="MW001(%(way)s)"/>
    <testcase classname="%(way)s" name="MW002(%(way)s)">
      <failure type="unexpected failure" message="exit code">out</failure>
    </testcase>
    <testcase classname="%(way)s" name="MW003(%(way)s)">
      <failure type="unexpected failure" message="exit code">out</failure>
    </testcase>
    <testcase classname="%(way)s" name="MW004(%(way)s)">
      <failure type="unexpected pass" message="passed">out</failure>
    </testcase>
    <testcase classname="%(way)s" name="MW005(%(way)s)">
      <skipped message="way"/>
    </testcase>
  </testsuite>
</testsuites>
""" % {"way": way}


def _summary_for(way):
    return """\
OVERALL SUMMARY for test run started at Thu Jan  1 00:00:00 2026

   5 total tests, which gave rise to
   5 test cases, of which
   0 were skipped
   0 had missing libraries

Unexpected failures:
   mw/compile  MW002 [exit code] (%(way)s)

Unexpected passes:
   mw/compile  MW004 [passed] (%(way)s)

Expected failures:
   mw/compile  MW003 [marked broken] (%(way)s)

""" % {"way": way}


EXPECTED_OUTCOMES = {
    "mw/compile:MW001": "PASS",
    "mw/compile:MW002": "FAIL",
    "mw/compile:MW003": "EXPECTED_BROKEN",
    "mw/compile:MW004": "UNEXPECTED_PASS",
    "mw/compile:MW005": "SKIPPED",
}

_FACTS = {
    "platform": "aarch64-apple-darwin", "os": "darwin",
    "arch": "aarch64", "wordsize": "64", "windows": False,
    "darwin": True, "have_ncg": True, "have_interp": True,
    "unregisterised": False, "have_rts_linker": True,
    "ghc_dynamic": False, "compiler_profiled": False,
    "compiler_debugged": False, "debug_rts": True,
    "threaded_rts": True, "dynamic_rts": False,
    "target_has_smp": True, "tables_next_to_code": True,
    "leading_underscore": True,
    "libdir": "/tmp/fake-lib", "stage": "2",
}


def _stub_tree(root):
    ghc_src = root / "ghc-src"
    (ghc_src / "testsuite" / "driver").mkdir(parents=True)
    (ghc_src / "testsuite" / "driver" / "runtests.py").write_text(
        "# upstream driver\n", encoding="utf-8")
    (ghc_src / "testsuite" / "config").mkdir(parents=True)
    (ghc_src / "testsuite" / "config" / "ghc").write_text(
        "# upstream config\n", encoding="utf-8")
    return ghc_src


def _dry_run(argv):
    """Run the zero-Hadrian runner with probed plumbing stubbed."""
    with mock.patch.object(runner, "probe_compiler",
                           return_value=dict(_FACTS)), \
        mock.patch.object(runner, "resolve_ghc_pkg",
                          return_value="/tmp/fake-ghc-pkg"), \
        mock.patch.object(runner, "resolve_timeout_prog",
                          return_value="/tmp/fake-timeout"), \
        mock.patch.object(runner, "have_fast_bignum",
                          return_value=False), \
        mock.patch.object(runner, "have_gdb_readelf",
                          return_value=(False, False)):
        buf = io.StringIO()
        with redirect_stdout(buf):
            rc = runner.main(argv)
    return rc, buf.getvalue().strip().split()


class MultiwayForwardingRegressionTest(unittest.TestCase):
    """Regression: every way forwards verbatim with zero-Hadrian plumbing."""

    def test_each_way_forwards_verbatim_zero_hadrian(self):
        for way in WAYS:
            with self.subTest(way=way):
                with tempfile.TemporaryDirectory() as tmp:
                    root = Path(tmp)
                    ghc_src = _stub_tree(root)
                    rc, printed = _dry_run([
                        "--ghc-src", str(ghc_src), "--hc", "/tmp/fake-hc",
                        "--ghc-pkg", "/tmp/fake-ghc-pkg",
                        "--way", way, "--threads", "4",
                        "--junit", str(root / "j.xml"),
                        "--summary-file", str(root / "s.txt"),
                        "--only", "MW001", "--dry-run"])
                    self.assertEqual(rc, 0)
                    for token in ("--way", way, "--only", "MW001",
                                  "--config", "compiler=/tmp/fake-hc",
                                  "ghc_pkg=/tmp/fake-ghc-pkg",
                                  "timeout_prog=/tmp/fake-timeout",
                                  "-e", "darwin=True",
                                  "-e", "config.in_tree_compiler=False"):
                        self.assertIn(token, printed)
                    lowered = " ".join(printed).lower()
                    self.assertNotIn("hadrian", lowered)
                    self.assertNotIn("cabal", lowered)

    def test_test_hc_env_default_with_prof_way(self):
        # The standalone contract reads the compiler from $TEST_HC; pin
        # it on the profiling way (the CCS Slice 7+1 lane).
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            ghc_src = _stub_tree(root)
            env = {"TEST_HC": "/tmp/env-hc", "GHC_PKG": "/tmp/env-pkg"}
            with mock.patch.dict(os.environ, env):
                args = runner.parse_args(["--ghc-src", str(ghc_src),
                                          "--way", "prof"])
                self.assertEqual(args.hc, "/tmp/env-hc")
                self.assertEqual(args.ghc_pkg, "/tmp/env-pkg")
                rc, printed = _dry_run([
                    "--ghc-src", str(ghc_src),
                    "--way", "prof",
                    "--junit", str(root / "j.xml"),
                    "--summary-file", str(root / "s.txt"),
                    "--dry-run"])
            self.assertEqual(rc, 0)
            self.assertIn("compiler=/tmp/env-hc", printed)

    def test_profiling_ways_share_the_matrix_vocabulary(self):
        # CCS Slice 7+1 mirror: every PROF_WAYS lane must validate.
        self.assertTrue(set(runner.PROF_WAYS) <= set(runner.KNOWN_WAYS))
        for way in sorted(runner.PROF_WAYS):
            self.assertEqual(runner.validate_way(way), way)

    def test_summary_verdict_overrides_junit(self):
        # The summary is the driver's final word: a JUnit PASS overturned
        # by an Unexpected-failures section ingests as FAIL, never PASS.
        by_id = {t["id"]: t for t in _triad_catalog()["tests"]}
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            junit = root / "junit.xml"
            junit.write_text(
                "<testsuites><testsuite id=\"0\">"
                "<testcase classname=\"normal\" name=\"MW001(normal)\"/>"
                "<testcase classname=\"normal\" name=\"MW002(normal)\"/>"
                "</testsuite></testsuites>", encoding="utf-8")
            summary = root / "summary.txt"
            summary.write_text(
                "Unexpected failures:\n"
                "   mw/compile  MW002 [exit code] (normal)\n",
                encoding="utf-8")
            run = tpm.ingest_runtests(
                str(junit), by_id, summary_path=str(summary),
                target="stock-ghc-oracle", way="normal")[0]
            self.assertEqual(run["outcomes"]["mw/compile:MW001"], "PASS")
            self.assertEqual(run["outcomes"]["mw/compile:MW002"], "FAIL")

    def test_fail_colon_taxonomy_never_not_run(self):
        # Regression pin for the campaign-miscount shape: fine-grained
        # FAIL:COMPILE / FAIL:COMPILE_TIMEOUT verdicts must bucket to
        # FAIL (never NOT_RUN), split deterministically for composition,
        # and score exactly.
        plain = {"id": "mw/compile:MW001"}
        gated = {"id": "mw/compile:MW003", "g": ["expect_broken"],
                 "xb": [4242]}
        for raw in ("FAIL:COMPILE", "FAIL:COMPILE_TIMEOUT",
                    "FAIL:RUNTIME", "FAIL:OUTPUT_MISMATCH"):
            with self.subTest(raw=raw):
                self.assertEqual(
                    tpm.classify_ingested(raw, plain, "normal"), "FAIL")
                self.assertEqual(tpm.canonical_status(raw), "FAIL")
        self.assertEqual(
            tpm.classify_ingested("FAIL:COMPILE", gated, "normal",
                                  apply_gates=True), "EXPECTED_BROKEN")
        self.assertEqual(tpm.fine_bucket("FAIL:COMPILE"), "FAIL:COMPILE")
        self.assertEqual(tpm.fine_bucket("FAIL:COMPILE_TIMEOUT"), "TIMEOUT")
        self.assertEqual(tpm.fine_bucket("FAIL:RUN_TIMEOUT"), "TIMEOUT")
        catalog = _triad_catalog()
        matrix = tpm.facet_matrix(catalog, [{
            "target": "jvm", "way": "normal",
            "outcomes": {"mw/compile:MW001": "FAIL:COMPILE",
                         "mw/compile:MW002": "FAIL:COMPILE_TIMEOUT",
                         "mw/compile:MW004": "UNEXPECTED_PASS"}}])
        counts = tpm.scoreboard(matrix)
        self.assertEqual(counts["FAIL"], 2)
        self.assertEqual(counts["UNEXPECTED_PASS"], 1)
        cols = tpm.column_index(catalog)
        for tid in ("mw/compile:MW001", "mw/compile:MW002",
                    "mw/compile:MW004"):
            self.assertNotEqual(matrix[0][cols[tid]], "NOT_RUN", tid)


class MultiwayRoundTripPositiveTest(unittest.TestCase):
    """``+``: four ways ingest, merge, and round-trip deterministically."""

    MTIME = 1700000000

    def _ingest_way(self, root, way, commit, catalog_text=None):
        catalog = root / "catalog.json"
        if catalog_text is None:
            catalog_text = json.dumps(_triad_catalog())
        catalog.write_text(catalog_text, encoding="utf-8")
        junit = root / ("junit-%s.xml" % way)
        junit.write_text(_junit_for(way), encoding="utf-8")
        summary = root / ("summary-%s.txt" % way)
        summary.write_text(_summary_for(way), encoding="utf-8")
        os.utime(junit, (self.MTIME, self.MTIME))
        os.utime(summary, (self.MTIME, self.MTIME))
        out = root / "runs.json"
        tpm.main(["ingest", "--catalog", str(catalog),
                  "--from-runtests", str(junit),
                  "--runtests-summary", str(summary),
                  "--target", "stock-ghc-oracle", "--way", way,
                  "--commit", commit, "--out", str(out)])
        return json.loads(out.read_text(encoding="utf-8"))

    def test_four_way_taxonomy_exact_per_facet(self):
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            store = None
            for way, commit in (("normal", "a" * 40),
                                ("optasm", "c" * 40),
                                ("O2", "d" * 40),
                                ("prof", "e" * 40)):
                store = self._ingest_way(root, way, commit)
            self.assertEqual(len(store["runs"]), 4)
            self.assertEqual(
                [(r["target"], r["way"]) for r in store["runs"]],
                [("stock-ghc-oracle", w) for w in WAYS])
            for run in store["runs"]:
                self.assertEqual(run["source"], "runtests")
                self.assertRegex(run["run_id"],
                                 r"^runtests:stock-ghc-oracle:\S+:[0-9a-f]{12}$")
                self.assertEqual(run["outcomes"], EXPECTED_OUTCOMES)
                for status in run["outcomes"].values():
                    self.assertNotEqual(status, "NOT_RUN")
            # Re-ingesting every way is idempotent: same run_ids replace
            # in place, the row count stays flat and payloads identical.
            before = json.dumps(store, sort_keys=True)
            for way, commit in (("normal", "a" * 40),
                                ("optasm", "c" * 40),
                                ("O2", "d" * 40),
                                ("prof", "e" * 40)):
                store = self._ingest_way(root, way, commit)
            self.assertEqual(len(store["runs"]), 4)
            self.assertEqual(json.dumps(store, sort_keys=True), before)

    def test_round_trip_is_byte_deterministic(self):
        # Two fresh ingests of the same evidence with fixed mtimes
        # produce byte-identical stores (run_id/timestamp/ordering).
        stores = []
        for _ in range(2):
            with tempfile.TemporaryDirectory() as tmp:
                root = Path(tmp)
                store = None
                for way, commit in (("normal", "a" * 40),
                                    ("O2", "d" * 40)):
                    store = self._ingest_way(root, way, commit)
                stores.append((root / "runs.json").read_bytes())
        self.assertEqual(stores[0], stores[1])

    def test_merged_facets_label_distinctly_and_score_clean(self):
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            store = None
            for way, commit in (("normal", "a" * 40),
                                ("optasm", "c" * 40),
                                ("O2", "d" * 40),
                                ("prof", "e" * 40)):
                store = self._ingest_way(root, way, commit)
            facets = sorted({(r["target"], r["way"]) for r in store["runs"]})
            self.assertEqual(len(facets), 4)
            labels = [tpm.facet_display_label(t, w) for t, w in facets]
            self.assertEqual(len(set(labels)), 4)
            self.assertIn("stock-ghc-oracle / normal (-O0)", labels)
            self.assertIn("stock-ghc-oracle / optasm (-O1)", labels)
            self.assertIn("stock-ghc-oracle / O2 (-O2)", labels)
            self.assertIn("stock-ghc-oracle / prof", labels[3])
            catalog = _triad_catalog()
            cols = tpm.column_index(catalog)
            for target, way in facets:
                fruns = tpm.facet_runs(store["runs"], target, way)
                matrix = tpm.facet_matrix(catalog, fruns)
                # Covered columns never misclassify to NOT_RUN; the
                # uncovered MW006 column stays honestly NOT_RUN.
                for tid in EXPECTED_OUTCOMES:
                    self.assertNotEqual(matrix[0][cols[tid]], "NOT_RUN",
                                        (way, tid))
                self.assertEqual(matrix[0][cols["mw/compile:MW006"]],
                                 "NOT_RUN")
                counts = tpm.scoreboard(matrix)
                self.assertEqual(counts["NOT_RUN"], 1)
            blob = tpm.render_facet_png(
                catalog, tpm.facet_runs(store["runs"],
                                        "stock-ghc-oracle", "normal"))
            w, h, rows = tpm.decode_png_rgb(blob)
            self.assertEqual((w, h), (len(catalog["tests"]), 1))
            self.assertEqual(rows[0][cols["mw/compile:MW001"]],
                             tpm.RGB["PASS"])
            self.assertEqual(rows[0][cols["mw/compile:MW002"]],
                             tpm.RGB["FAIL"])
            tpm.render_html(catalog, store)

    def test_way_labels_stay_honest_on_managed_and_native(self):
        self.assertEqual(tpm.way_display_label("normal", "stock-ghc-oracle"),
                         "normal (-O0)")
        self.assertEqual(tpm.way_display_label("optasm", "stock-ghc-oracle"),
                         "optasm (-O1)")
        self.assertEqual(tpm.way_display_label("optasm", "jvm"),
                         "opt (-O1)")
        self.assertEqual(tpm.way_display_label("O2", "jvm"), "O2 (-O2)")
        self.assertEqual(tpm.way_display_label("prof", "jvm"),
                         "prof (-prof -fprof-auto, +RTS -p)")
        self.assertEqual(tpm.way_tooltip("prof"), "GHC way: prof")
        # Python/JS label parity: every flagged Python label renders
        # identically in the viewer (no bare-way drift).
        for way in ("prof", "profasm", "profthreaded"):
            with self.subTest(way=way):
                self.assertIn(tpm.way_display_label(way, "jvm"),
                              tpm.VIEWER_JS)


class MultiwayRefusalNegativeTest(unittest.TestCase):
    """``-``: corrupt evidence, mismatched labels, and bad ways refuse."""

    def _catalog_by_id(self):
        catalog = _triad_catalog()
        return catalog, {t["id"]: t for t in catalog["tests"]}

    def test_malformed_junit_variants_fail_closed(self):
        _, by_id = self._catalog_by_id()
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            truncated = root / "truncated.xml"
            truncated.write_text("<testsuites><testsuite><testcase",
                                 encoding="utf-8")
            with self.assertRaises(ValueError) as ctx:
                tpm.ingest_runtests(str(truncated), by_id,
                                    target="stock-ghc-oracle", way="normal")
            self.assertIn("malformed JUnit XML", str(ctx.exception))
            wrong_root = root / "wrong.xml"
            wrong_root.write_text("<unrelated/>", encoding="utf-8")
            with self.assertRaises(ValueError) as ctx:
                tpm.ingest_runtests(str(wrong_root), by_id,
                                    target="stock-ghc-oracle", way="normal")
            self.assertIn("malformed JUnit XML", str(ctx.exception))
            catalog = root / "catalog.json"
            catalog.write_text(json.dumps(_triad_catalog()), encoding="utf-8")
            with self.assertRaises(SystemExit) as cli:
                tpm.main(["ingest", "--catalog", str(catalog),
                          "--from-runtests", str(truncated),
                          "--target", "stock-ghc-oracle", "--way", "normal",
                          "--out", str(root / "runs.json")])
            self.assertIn("malformed JUnit XML", str(cli.exception))

    def test_mismatched_target_way_fails_closed(self):
        # A label half missing is a caller error, not a defaultable facet.
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            catalog = root / "catalog.json"
            catalog.write_text(json.dumps(_triad_catalog()), encoding="utf-8")
            junit = root / "junit.xml"
            junit.write_text(_junit_for("normal"), encoding="utf-8")
            base = ["ingest", "--catalog", str(catalog),
                    "--from-runtests", str(junit),
                    "--out", str(root / "runs.json")]
            with self.assertRaises(SystemExit) as ctx:
                tpm.main(base + ["--target", "stock-ghc-oracle"])
            self.assertIn("--target and --way", str(ctx.exception))
            with self.assertRaises(SystemExit) as ctx:
                tpm.main(base + ["--way", "normal"])
            self.assertIn("--target and --way", str(ctx.exception))
            _, by_id = self._catalog_by_id()
            with self.assertRaises(ValueError) as ctx:
                tpm.ingest_runtests(str(junit), by_id,
                                    target="stock-ghc-oracle", way=None)
            self.assertIn("--target", str(ctx.exception))

    def test_way_mismatch_against_evidence_fails_closed(self):
        # normal-only evidence ingested as optasm must refuse: the old
        # silent empty run rendered an all-NOT_RUN facet row.
        _, by_id = self._catalog_by_id()
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            junit = root / "junit.xml"
            junit.write_text(_junit_for("normal"), encoding="utf-8")
            summary = root / "summary.txt"
            summary.write_text(_summary_for("normal"), encoding="utf-8")
            with self.assertRaises(ValueError) as ctx:
                tpm.ingest_runtests(str(junit), by_id,
                                    summary_path=str(summary),
                                    target="stock-ghc-oracle", way="optasm")
            self.assertIn("no runtests entries for way 'optasm'",
                          str(ctx.exception))
            self.assertIn("normal", str(ctx.exception))
            catalog = root / "catalog.json"
            catalog.write_text(json.dumps(_triad_catalog()), encoding="utf-8")
            with self.assertRaises(SystemExit) as cli:
                tpm.main(["ingest", "--catalog", str(catalog),
                          "--from-runtests", str(junit),
                          "--runtests-summary", str(summary),
                          "--target", "stock-ghc-oracle", "--way", "O2",
                          "--out", str(root / "runs.json")])
            self.assertIn("no runtests entries for way", str(cli.exception))

    def test_path_traversal_names_fail_closed(self):
        _, by_id = self._catalog_by_id()
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            junit = root / "evil.xml"
            junit.write_text(
                "<testsuites><testsuite id=\"0\">"
                "<testcase classname=\"normal\""
                " name=\"../../etc/passwd(normal)\"/>"
                "</testsuite></testsuites>", encoding="utf-8")
            with self.assertRaises(ValueError) as ctx:
                tpm.ingest_runtests(str(junit), by_id,
                                    target="stock-ghc-oracle", way="normal")
            self.assertIn("unknown runtests test IDs", str(ctx.exception))
            self.assertIn("../../etc/passwd", str(ctx.exception))
            slashed = root / "slashed.xml"
            slashed.write_text(
                "<testsuites><testsuite id=\"0\">"
                "<testcase classname=\"normal\""
                " name=\"mw/compile/../../MW001(normal)\"/>"
                "</testsuite></testsuites>", encoding="utf-8")
            with self.assertRaises(ValueError) as ctx:
                tpm.ingest_runtests(str(slashed), by_id,
                                    target="stock-ghc-oracle", way="normal")
            self.assertIn("unknown runtests test IDs", str(ctx.exception))
            good_junit = root / "good.xml"
            good_junit.write_text(
                "<testsuites><testsuite id=\"0\">"
                "<testcase classname=\"normal\" name=\"MW001(normal)\"/>"
                "</testsuite></testsuites>", encoding="utf-8")
            evil_summary = root / "evil.txt"
            evil_summary.write_text(
                "Unexpected failures:\n"
                "   ../../evil  ../../passwd [boom] (normal)\n",
                encoding="utf-8")
            with self.assertRaises(ValueError) as ctx:
                tpm.ingest_runtests(str(good_junit), by_id,
                                    summary_path=str(evil_summary),
                                    target="stock-ghc-oracle", way="normal")
            self.assertIn("unknown runtests test IDs", str(ctx.exception))

    def test_unknown_way_token_fails_closed(self):
        # The upstream driver only warns on unknown --way and runs
        # nothing; the standalone runner refuses loudly instead.
        for bad in ("bogus-way!!", "../normal", "", "O3", "NORMAL"):
            with self.subTest(bad=bad):
                with self.assertRaises(SystemExit) as ctx:
                    runner.validate_way(bad)
                self.assertIn("unknown --way", str(ctx.exception))
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            ghc_src = _stub_tree(root)
            with self.assertRaises(SystemExit) as ctx:
                runner.main(["--ghc-src", str(ghc_src), "--hc", "hc",
                             "--ghc-pkg", "pkg", "--way", "bogus-way!!",
                             "--dry-run"])
            self.assertIn("unknown --way", str(ctx.exception))
            # An unknown ingest way matches no evidence either.
            _, by_id = self._catalog_by_id()
            junit = root / "junit.xml"
            junit.write_text(_junit_for("normal"), encoding="utf-8")
            with self.assertRaises(ValueError) as ctx:
                tpm.ingest_runtests(str(junit), by_id,
                                    target="stock-ghc-oracle",
                                    way="bogus-way!!")
            self.assertIn("no runtests entries for way",
                          str(ctx.exception))


if __name__ == "__main__":
    unittest.main()
