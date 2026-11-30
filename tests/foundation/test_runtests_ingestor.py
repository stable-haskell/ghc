# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 triad for the upstream ``runtests.py`` runner + ingestor.

Covers ``scripts/run_upstream_runtests.py`` (zero-Hadrian
``testsuite/driver/runtests.py`` wrapper) and the ``--from-runtests`` /
``--runtests-summary`` ingestor in ``scripts/testsuite_pixel_matrix.py``:

* positive (``+``): synthetic JUnit XML + summary spanning PASS, FAIL,
  EXPECTED_BROKEN, UNEXPECTED_PASS and SKIPPED across ``makefile_test`` /
  ``ghci_script`` / ``compile_and_run`` runners land on exact catalog
  columns with exact ``stats`` and a working ``render-html``;
* negative (``-``): malformed XML, unknown test IDs, and missing
  ``--target``/``--way`` fail closed with clear errors;
* regression: ``run_upstream_runtests.py --dry-run`` emits a valid
  zero-Hadrian driver argv (never ``hadrian``/``cabal``).
"""

import importlib.util
import io
import json
import os
import tempfile
import unittest
from contextlib import redirect_stdout
from pathlib import Path

REPO = Path(__file__).resolve().parents[2]
SCRIPTS = REPO / "scripts"


def _load(name):
    spec = importlib.util.spec_from_file_location(name, SCRIPTS / (name + ".py"))
    mod = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(mod)
    return mod


tpm = _load("testsuite_pixel_matrix")
runner = _load("run_upstream_runtests")


def _synthetic_catalog():
    """Three-column catalog: one runner kind per pixel under test."""
    return {
        "schema": 1,
        "bands": [{"order": 1, "id": "triad"}],
        "tests": [
            {"id": "layout:layout001", "b": 1, "s": "layout",
             "f": "testsuite/tests/layout/all.T", "l": 1, "n": "layout001",
             "r": "makefile_test", "col": 0},
            {"id": "codeGen/should_run:cgrun003", "b": 1,
             "s": "codeGen/should_run",
             "f": "testsuite/tests/codeGen/should_run/all.T", "l": 2,
             "n": "cgrun003", "r": "compile_and_run", "col": 1},
            {"id": "parser/should_fail:ListTuplePunsFail1", "b": 1,
             "s": "parser/should_fail",
             "f": "testsuite/tests/parser/should_fail/all.T", "l": 225,
             "n": "ListTuplePunsFail1", "r": "ghci_script",
             "g": ["expect_broken"], "xb": [23135], "col": 2},
            {"id": "parser/should_compile:T10582", "b": 1,
             "s": "parser/should_compile",
             "f": "testsuite/tests/parser/should_compile/all.T", "l": 113,
             "n": "T10582", "r": "compile",
             "g": ["expect_broken"], "xb": [10582], "col": 3},
            {"id": "rename/should_compile:T7319", "b": 1,
             "s": "rename/should_compile",
             "f": "testsuite/tests/rename/should_compile/all.T", "l": 7,
             "n": "T7319", "r": "compile", "col": 4},
        ],
    }


JUNIT_POSITIVE = """\
<testsuites>
  <testsuite id="0" package="ghc" tests="4" failures="1" errors="0">
    <testcase classname="normal" name="layout001(normal)"/>
    <testcase classname="normal" name="cgrun003(normal)">
      <failure type="unexpected failure" message="exit code">stdout</failure>
    </testcase>
    <testcase classname="normal" name="ListTuplePunsFail1(normal)">
      <skipped message="missing library"/>
    </testcase>
    <testcase classname="normal" name="T7319(normal)"/>
  </testsuite>
</testsuites>
"""

SUMMARY_POSITIVE = """\
SUMMARY for test run started at Thu Jan  1 00:00:00 2026

       4 total tests, which gave rise to
       4 test cases, of which
       0 were skipped
       0 had missing libraries

       2 expected passes
       1 expected failures

       0 caused framework failures
       0 caused framework warnings
       1 unexpected passes
       1 unexpected failures
       0 unexpected stat failures
       0 fragile tests

Unexpected passes:
   parser/should_compile  T10582 [pass] (normal)

Unexpected failures:
   codeGen/should_run  cgrun003 [exit code] (normal)

Expected failures:
   parser/should_fail  ListTuplePunsFail1 [marked broken] (normal)

"""


class RuntestsIngestorPositiveTest(unittest.TestCase):
    """``+``: every verdict lands on its exact catalog column."""

    def test_ingest_junit_plus_summary_exact_columns(self):
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            catalog_path = root / "catalog.json"
            catalog_path.write_text(json.dumps(_synthetic_catalog()),
                                    encoding="utf-8")
            junit = root / "junit.xml"
            junit.write_text(JUNIT_POSITIVE, encoding="utf-8")
            summary = root / "summary.txt"
            summary.write_text(SUMMARY_POSITIVE, encoding="utf-8")
            store = tpm.build_runs(str(catalog_path),
                                   runtests_junit=str(junit),
                                   runtests_summary=str(summary),
                                   target="jvm", way="normal",
                                   commit="abc123def456")
        self.assertEqual(len(store["runs"]), 1)
        run = store["runs"][0]
        self.assertEqual(run["source"], "runtests")
        self.assertEqual((run["target"], run["way"]), ("jvm", "normal"))
        # Exact column placement per verdict.
        self.assertEqual(run["outcomes"]["layout:layout001"], "PASS")
        self.assertEqual(run["outcomes"]["codeGen/should_run:cgrun003"],
                         "FAIL")
        self.assertEqual(
            run["outcomes"]["parser/should_fail:ListTuplePunsFail1"],
            "EXPECTED_BROKEN")
        self.assertEqual(
            run["outcomes"]["parser/should_compile:T10582"],
            "UNEXPECTED_PASS")
        self.assertEqual(run["outcomes"]["rename/should_compile:T7319"],
                         "PASS")
        # Scoreboard over the one-row facet sees each pixel exactly once.
        by_id = {t["id"]: t for t in _synthetic_catalog()["tests"]}
        matrix = tpm.facet_matrix({"tests": _synthetic_catalog()["tests"]},
                                  store["runs"])
        self.assertEqual(len(matrix), 1)
        cols = tpm.column_index({"tests": _synthetic_catalog()["tests"]})
        self.assertEqual(matrix[0][cols["layout:layout001"]], "PASS")
        self.assertEqual(
            matrix[0][cols["codeGen/should_run:cgrun003"]], "FAIL")
        self.assertEqual(
            matrix[0][cols["parser/should_fail:ListTuplePunsFail1"]],
            "EXPECTED_BROKEN")
        self.assertEqual(
            matrix[0][cols["parser/should_compile:T10582"]],
            "UNEXPECTED_PASS")
        counts = tpm.scoreboard(matrix)
        self.assertEqual(
            (counts["PASS"], counts["FAIL"], counts["EXPECTED_BROKEN"],
             counts["UNEXPECTED_PASS"], counts["SKIPPED"],
             counts["NOT_RUN"]),
            (2, 1, 1, 1, 0, 0))

    def test_skipped_junit_and_render_html(self):
        catalog = _synthetic_catalog()
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            catalog_path = root / "catalog.json"
            catalog_path.write_text(json.dumps(catalog), encoding="utf-8")
            junit = root / "junit.xml"
            junit.write_text(
                "<testsuites><testsuite id=\"0\" package=\"ghc\" tests=\"1\">"
                "<testcase classname=\"normal\" name=\"cgrun003(normal)\">"
                "<skipped message=\"way\"/></testcase>"
                "</testsuite></testsuites>", encoding="utf-8")
            store = tpm.build_runs(str(catalog_path),
                                   runtests_junit=str(junit),
                                   target="jvm", way="normal")
            run = store["runs"][0]
            self.assertEqual(
                run["outcomes"]["codeGen/should_run:cgrun003"], "SKIPPED")
            # Everything else unexecuted -> NOT_RUN, never SKIPPED/FAIL.
            matrix = tpm.facet_matrix(catalog, store["runs"])
            cols = tpm.column_index(catalog)
            self.assertEqual(matrix[0][cols["layout:layout001"]], "NOT_RUN")
            self.assertEqual(matrix[0][cols["codeGen/should_run:cgrun003"]],
                             "SKIPPED")
            out = root / "runs.json"
            out.write_text(json.dumps(store), encoding="utf-8")
            html_out = root / "view.html"
            tpm.main(["render-html", "--catalog", str(catalog_path),
                      "--runs", str(out), "--out", str(html_out)])
            self.assertTrue(html_out.is_file())
            html = html_out.read_text(encoding="utf-8")
            self.assertIn("PIXEL_MATRIX", html)
            # Regression pin for the missing-baseline refusal: a
            # well-formed store without a stock baseline still renders,
            # and the cluster panel names exactly what is missing
            # instead of fabricating parity.
            # Lane 75 unified the legacy stock-ghc-oracle row into the
            # canonical stock row, so the reason names the stock baseline.
            self.assertIn("clusterPanel", html)
            self.assertIn("cluster analysis unavailable", html)
            self.assertIn("missing stock baseline", html)

    def test_render_html_with_baseline_shows_cluster_panel(self):
        # Positive (+): with a stock baseline present the viewer renders
        # the real cluster panel for the stock-PASS -> JVM-FAIL row.
        catalog = _synthetic_catalog()
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            catalog_path = root / "catalog.json"
            catalog_path.write_text(json.dumps(catalog), encoding="utf-8")
            outcomes = {t["id"]: "PASS" for t in catalog["tests"]}
            stock = {"run_id": "stock:oracle:normal", "commit": "stock",
                     "timestamp": "2026-01-01T00:00:00Z",
                     "target": "stock-ghc-oracle", "way": "normal",
                     "outcomes": dict(outcomes)}
            jvm_outcomes = dict(outcomes)
            jvm_outcomes["codeGen/should_run:cgrun003"] = "FAIL"
            jvm = {"run_id": "matrix:jvm:normal", "commit": "c1",
                   "timestamp": "2026-01-02T00:00:00Z",
                   "target": "jvm", "way": "normal",
                   "outcomes": jvm_outcomes}
            out = root / "runs.json"
            out.write_text(json.dumps({"schema": 1, "runs": [stock, jvm]}),
                           encoding="utf-8")
            html_out = root / "view.html"
            tpm.main(["render-html", "--catalog", str(catalog_path),
                      "--runs", str(out), "--out", str(html_out)])
            html = html_out.read_text(encoding="utf-8")
            self.assertIn("clusterPanel", html)
            self.assertNotIn("cluster analysis unavailable", html)
            self.assertIn("codeGen/should_run:cgrun003", html)

    def test_cli_ingest_from_runtests_end_to_end(self):
        catalog = _synthetic_catalog()
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            catalog_path = root / "catalog.json"
            catalog_path.write_text(json.dumps(catalog), encoding="utf-8")
            junit = root / "junit.xml"
            junit.write_text(JUNIT_POSITIVE, encoding="utf-8")
            summary = root / "summary.txt"
            summary.write_text(SUMMARY_POSITIVE, encoding="utf-8")
            out = root / "runs.json"
            buf = io.StringIO()
            with redirect_stdout(buf):
                tpm.main(["ingest", "--catalog", str(catalog_path),
                          "--from-runtests", str(junit),
                          "--runtests-summary", str(summary),
                          "--target", "jvm", "--way", "normal",
                          "--out", str(out)])
            self.assertIn("runs=1", buf.getvalue())
            store = json.loads(out.read_text(encoding="utf-8"))
            self.assertEqual(
                store["runs"][0]["outcomes"]
                ["parser/should_compile:T10582"], "UNEXPECTED_PASS")


class RuntestsIngestorNegativeTest(unittest.TestCase):
    """``-``: corrupt input, unknown IDs, and missing labels fail closed."""

    def test_malformed_xml_fails_closed(self):
        catalog = _synthetic_catalog()
        by_id = {t["id"]: t for t in catalog["tests"]}
        with tempfile.TemporaryDirectory() as tmp:
            bad = Path(tmp) / "bad.xml"
            bad.write_text("<testsuites><testcase", encoding="utf-8")
            with self.assertRaises(ValueError) as ctx:
                tpm.ingest_runtests(str(bad), by_id)
            self.assertIn("malformed JUnit XML", str(ctx.exception))

    def test_unknown_test_ids_fail_closed(self):
        catalog = _synthetic_catalog()
        by_id = {t["id"]: t for t in catalog["tests"]}
        with tempfile.TemporaryDirectory() as tmp:
            junit = Path(tmp) / "junit.xml"
            junit.write_text(
                "<testsuites><testsuite id=\"0\">"
                "<testcase classname=\"normal\" name=\"NoSuchTest(normal)\"/>"
                "</testsuite></testsuites>", encoding="utf-8")
            with self.assertRaises(ValueError) as ctx:
                tpm.ingest_runtests(str(junit), by_id)
            self.assertIn("unknown runtests test IDs", str(ctx.exception))
            self.assertIn("NoSuchTest", str(ctx.exception))

    def test_unknown_summary_ids_fail_closed(self):
        catalog = _synthetic_catalog()
        by_id = {t["id"]: t for t in catalog["tests"]}
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            junit = root / "junit.xml"
            junit.write_text(
                "<testsuites><testsuite id=\"0\">"
                "<testcase classname=\"normal\" name=\"layout001(normal)\"/>"
                "</testsuite></testsuites>", encoding="utf-8")
            summary = root / "summary.txt"
            summary.write_text(
                "Unexpected failures:\n"
                "   nowhere/suite  GhostTest [boom] (normal)\n",
                encoding="utf-8")
            with self.assertRaises(ValueError) as ctx:
                tpm.ingest_runtests(str(junit), by_id,
                                    summary_path=str(summary))
            self.assertIn("nowhere/suite:GhostTest", str(ctx.exception))

    def test_missing_target_or_way_fails_closed(self):
        catalog = _synthetic_catalog()
        by_id = {t["id"]: t for t in catalog["tests"]}
        with tempfile.TemporaryDirectory() as tmp:
            junit = Path(tmp) / "junit.xml"
            junit.write_text(
                "<testsuites><testsuite id=\"0\">"
                "<testcase classname=\"normal\" name=\"layout001(normal)\"/>"
                "</testsuite></testsuites>", encoding="utf-8")
            with self.assertRaises(ValueError) as ctx:
                tpm.ingest_runtests(str(junit), by_id, target=None, way=None)
            self.assertIn("--target", str(ctx.exception))
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            catalog_path = root / "catalog.json"
            catalog_path.write_text(json.dumps(_synthetic_catalog()),
                                    encoding="utf-8")
            junit = root / "junit.xml"
            junit.write_text(
                "<testsuites><testsuite id=\"0\">"
                "<testcase classname=\"normal\" name=\"layout001(normal)\"/>"
                "</testsuite></testsuites>", encoding="utf-8")
            with self.assertRaises(SystemExit) as cli:
                tpm.main(["ingest", "--catalog", str(catalog_path),
                          "--from-runtests", str(junit),
                          "--out", str(root / "runs.json")])
            self.assertIn("--target", str(cli.exception))

    def test_render_html_corrupt_store_fails_closed(self):
        # Negative (-): a genuinely corrupt store (unknown status) still
        # fails closed at render time and writes zero files, even though
        # a merely baseline-less store now renders with an explicit
        # unavailable notice.
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            catalog_path = root / "catalog.json"
            catalog_path.write_text(json.dumps(_synthetic_catalog()),
                                    encoding="utf-8")
            out = root / "runs.json"
            out.write_text(json.dumps({
                "schema": 1,
                "runs": [{"run_id": "bogus", "commit": "c",
                          "timestamp": "2026-01-01T00:00:00Z",
                          "target": "jvm", "way": "normal",
                          "outcomes": {"layout:layout001": "BOGUS"}}]}),
                encoding="utf-8")
            html_out = root / "view.html"
            with self.assertRaises(SystemExit) as ctx:
                tpm.main(["render-html", "--catalog", str(catalog_path),
                          "--runs", str(out), "--out", str(html_out)])
            self.assertIn("corrupt run store", str(ctx.exception))
            self.assertFalse(html_out.exists())

    def test_summary_without_junit_fails_closed(self):
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            catalog_path = root / "catalog.json"
            catalog_path.write_text(json.dumps(_synthetic_catalog()),
                                    encoding="utf-8")
            summary = root / "summary.txt"
            summary.write_text("Unexpected passes:\n", encoding="utf-8")
            with self.assertRaises(SystemExit) as ctx:
                tpm.main(["ingest", "--catalog", str(catalog_path),
                          "--runtests-summary", str(summary),
                          "--target", "jvm", "--way", "normal",
                          "--out", str(root / "runs.json")])
            self.assertIn("--from-runtests", str(ctx.exception))


class RunUpstreamRuntestsRegressionTest(unittest.TestCase):
    """Regression: ``--dry-run`` prints a valid zero-Hadrian driver argv."""

    _FACTS = {
        "platform": "aarch64-apple-darwin", "os": "darwin",
        "arch": "aarch64", "wordsize": "8", "windows": False,
        "darwin": True, "have_ncg": True, "have_interp": True,
        "unregisterised": False, "have_rts_linker": True,
        "ghc_dynamic": False, "compiler_profiled": False,
        "compiler_debugged": False, "debug_rts": True,
        "threaded_rts": True, "dynamic_rts": False,
        "target_has_smp": True, "tables_next_to_code": True,
        "leading_underscore": True,
        "libdir": "/tmp/fake-lib", "stage": "2",
    }

    def _stub_tree(self, root: Path) -> Path:
        ghc_src = root / "ghc-src"
        driver = ghc_src / "testsuite" / "driver"
        driver.mkdir(parents=True)
        (driver / "runtests.py").write_text("# upstream driver\n",
                                            encoding="utf-8")
        (ghc_src / "testsuite" / "config").mkdir(parents=True)
        (ghc_src / "testsuite" / "config" / "ghc").write_text(
            "# upstream config\n", encoding="utf-8")
        return ghc_src

    def _patched_main(self, argv):
        old_probe = runner.probe_compiler
        old_pkg = runner.resolve_ghc_pkg
        old_timeout = runner.resolve_timeout_prog
        old_bignum = runner.have_fast_bignum
        old_tools = runner.have_gdb_readelf
        runner.probe_compiler = lambda hc: dict(self._FACTS)
        runner.resolve_ghc_pkg = (
            lambda hc, explicit, target=None,
            libdir="": "/tmp/fake-ghc-pkg")
        runner.resolve_timeout_prog = (
            lambda explicit, ghc_src, top, python: "/tmp/fake-timeout")
        runner.have_fast_bignum = lambda ghc_pkg, libdir: False
        runner.have_gdb_readelf = lambda: (False, False)
        try:
            buf = io.StringIO()
            with redirect_stdout(buf):
                rc = runner.main(argv)
        finally:
            runner.probe_compiler = old_probe
            runner.resolve_ghc_pkg = old_pkg
            runner.resolve_timeout_prog = old_timeout
            runner.have_fast_bignum = old_bignum
            runner.have_gdb_readelf = old_tools
        return rc, buf.getvalue().strip().split()

    def test_dry_run_argv_is_zero_hadrian(self):
        with tempfile.TemporaryDirectory() as tmp:
            ghc_src = self._stub_tree(Path(tmp))
            argv = ["--ghc-src", str(ghc_src), "--hc", "/tmp/fake-hc",
                    "--ghc-pkg", "/tmp/fake-ghc-pkg",
                    "--way", "normal", "--threads", "4",
                    "--junit", str(Path(tmp) / "j.xml"),
                    "--summary-file", str(Path(tmp) / "s.txt"),
                    "--only", "T10582", "--dry-run"]
            rc, printed = self._patched_main(argv)
            self.assertEqual(rc, 0)
            self.assertIn(
                str(ghc_src / "testsuite" / "driver" / "runtests.py"),
                printed)
            for token in ("--way", "normal", "--threads", "4",
                          "--junit", "--summary-file",
                          "--config-file",
                          str(ghc_src / "testsuite" / "config" / "ghc"),
                          "--config", "compiler=/tmp/fake-hc",
                          "--config", "ghc_pkg=/tmp/fake-ghc-pkg",
                          "--config", "timeout_prog=/tmp/fake-timeout",
                          "--rootdir",
                          str(ghc_src / "testsuite" / "tests"),
                          "--only", "T10582", "--top",
                          str(ghc_src / "testsuite"),
                          "-e", "darwin=True",
                          "-e", "config.in_tree_compiler=False"):
                self.assertIn(token, printed)
            lowered = " ".join(printed).lower()
            self.assertNotIn("hadrian", lowered)
            self.assertNotIn("cabal", lowered)

    def test_dry_run_reads_test_hc_env(self):
        with tempfile.TemporaryDirectory() as tmp:
            ghc_src = self._stub_tree(Path(tmp))
            old = dict(os.environ)
            try:
                os.environ["TEST_HC"] = "/tmp/env-hc"
                os.environ["GHC_PKG"] = "/tmp/env-pkg"
                args = runner.parse_args(["--ghc-src", str(ghc_src)])
                self.assertEqual(args.hc, "/tmp/env-hc")
                self.assertEqual(args.ghc_pkg, "/tmp/env-pkg")
            finally:
                os.environ.clear()
                os.environ.update(old)

    def test_missing_driver_fails_closed(self):
        with tempfile.TemporaryDirectory() as tmp:
            with self.assertRaises(SystemExit) as ctx:
                runner.main(["--ghc-src", str(Path(tmp) / "empty"),
                             "--hc", "hc", "--ghc-pkg", "pkg", "--dry-run"])
            self.assertIn("runtests.py", str(ctx.exception))


def _nested_catalog():
    """Two nested suites plus a shared-name pair (no hardcoded verdicts)."""
    return {
        "schema": 1,
        "bands": [{"order": 1, "id": "nested"}],
        "tests": [
            {"id": "driver/boot-target:boot1", "b": 16,
             "s": "driver/boot-target",
             "f": "testsuite/tests/driver/boot-target/all.T", "l": 2,
             "n": "boot1", "r": "makefile_test", "col": 0},
            {"id": "driver/boot-target:boot2", "b": 16,
             "s": "driver/boot-target",
             "f": "testsuite/tests/driver/boot-target/all.T", "l": 2,
             "n": "boot2", "r": "makefile_test", "col": 1},
            {"id": "driver/nested-a:shared", "b": 1,
             "s": "driver/nested-a",
             "f": "testsuite/tests/driver/nested-a/all.T", "l": 1,
             "n": "shared", "r": "compile", "col": 2},
            {"id": "driver/nested-b:shared", "b": 1,
             "s": "driver/nested-b",
             "f": "testsuite/tests/driver/nested-b/all.T", "l": 1,
             "n": "shared", "r": "compile", "col": 3},
        ],
    }


def _nested_junit(names, way="normal"):
    cases = "\n".join(
        '    <testcase classname="%s" name="%s(%s)"/>' % (way, n, way)
        for n in names)
    return ("<testsuites>\n"
            '  <testsuite id="0" package="ghc" tests="%d">\n%s\n'
            "  </testsuite>\n</testsuites>\n" % (len(names), cases))


class NestedIngestLiveRegressionTest(unittest.TestCase):
    """Regression: bare JUnit basenames for nested suites ingest.

    The live ``darwin-4`` ghci sweep failed ingest on
    ``boot1``/``boot2``/``boot3`` because JUnit drops the suite
    directory while passing verdicts never reach ``summary.txt``.
    """

    def test_bare_ghci_basenames_ingest_without_summary(self):
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            catalog_path = root / "catalog.json"
            catalog_path.write_text(json.dumps(_nested_catalog()),
                                    encoding="utf-8")
            junit = root / "junit.xml"
            junit.write_text(_nested_junit(("boot1", "boot2"), "ghci"),
                             encoding="utf-8")
            _, by_id = tpm.load_catalog(str(catalog_path))
            (run,) = tpm.ingest_runtests(str(junit), by_id,
                                         target="stock-ghc-oracle",
                                         way="ghci")
            self.assertEqual(
                run["outcomes"]["driver/boot-target:boot1"], "PASS")
            self.assertEqual(
                run["outcomes"]["driver/boot-target:boot2"], "PASS")

    def test_summary_failures_override_bare_junit_passes(self):
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            catalog_path = root / "catalog.json"
            catalog_path.write_text(json.dumps(_nested_catalog()),
                                    encoding="utf-8")
            junit = root / "junit.xml"
            junit.write_text(_nested_junit(("boot1", "boot2")),
                             encoding="utf-8")
            summary = root / "summary.txt"
            summary.write_text(
                "Unexpected failures:\n"
                "   /tmp/ghc-src-914/testsuite/tests/driver/boot-target/"
                "boot1.run  boot1 [bad exit code] (normal)\n",
                encoding="utf-8")
            _, by_id = tpm.load_catalog(str(catalog_path))
            (run,) = tpm.ingest_runtests(str(junit), by_id,
                                         summary_path=str(summary),
                                         target="stock-ghc-oracle",
                                         way="normal")
            self.assertEqual(
                run["outcomes"]["driver/boot-target:boot1"], "FAIL")
            self.assertEqual(
                run["outcomes"]["driver/boot-target:boot2"], "PASS")


class NestedIngestPositiveTest(unittest.TestCase):
    """``+``: omitted prefixes and same-run hints resolve generally."""

    def test_omitted_prefix_summary_dir_resolves(self):
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            catalog_path = root / "catalog.json"
            catalog_path.write_text(json.dumps(_nested_catalog()),
                                    encoding="utf-8")
            junit = root / "junit.xml"
            junit.write_text(_nested_junit(("shared",)), encoding="utf-8")
            summary = root / "summary.txt"
            summary.write_text(
                "Unexpected failures:\n"
                "   nested-a  shared [boom] (normal)\n",
                encoding="utf-8")
            _, by_id = tpm.load_catalog(str(catalog_path))
            (run,) = tpm.ingest_runtests(str(junit), by_id,
                                         summary_path=str(summary),
                                         target="stock", way="normal")
            self.assertEqual(
                run["outcomes"]["driver/nested-a:shared"], "FAIL")
            self.assertNotIn("driver/nested-b:shared", run["outcomes"])

    def test_summary_hint_pins_bare_junit_of_other_way(self):
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            catalog_path = root / "catalog.json"
            catalog_path.write_text(json.dumps(_nested_catalog()),
                                    encoding="utf-8")
            junit = root / "junit.xml"
            junit.write_text(_nested_junit(("shared",), "ghci"),
                             encoding="utf-8")
            summary = root / "summary.txt"
            summary.write_text(
                "Unexpected failures:\n"
                "   driver/nested-b  shared [boom] (normal)\n",
                encoding="utf-8")
            _, by_id = tpm.load_catalog(str(catalog_path))
            (run,) = tpm.ingest_runtests(str(junit), by_id,
                                         summary_path=str(summary),
                                         target="stock", way="ghci")
            self.assertEqual(
                run["outcomes"]["driver/nested-b:shared"], "PASS")


class NestedIngestNegativeTest(unittest.TestCase):
    """``-``: ambiguous or fabricated nested IDs still fail closed."""

    def test_bare_ambiguous_name_fails_closed(self):
        by_id = {t["id"]: t for t in _nested_catalog()["tests"]}
        with tempfile.TemporaryDirectory() as tmp:
            junit = Path(tmp) / "junit.xml"
            junit.write_text(_nested_junit(("shared",)), encoding="utf-8")
            with self.assertRaises(ValueError) as ctx:
                tpm.ingest_runtests(str(junit), by_id, target="stock",
                                    way="normal")
            self.assertIn("unknown runtests test IDs", str(ctx.exception))
            self.assertIn("shared", str(ctx.exception))

    def test_fabricated_nested_id_fails_closed_with_dir(self):
        by_id = {t["id"]: t for t in _nested_catalog()["tests"]}
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            junit = root / "junit.xml"
            junit.write_text(_nested_junit(("NoSuchNested",)),
                             encoding="utf-8")
            summary = root / "summary.txt"
            summary.write_text(
                "Unexpected failures:\n"
                "   driver/boot-target  NoSuchNested [boom] (normal)\n",
                encoding="utf-8")
            with self.assertRaises(ValueError) as ctx:
                tpm.ingest_runtests(str(junit), by_id,
                                    summary_path=str(summary),
                                    target="stock", way="normal")
            self.assertIn("driver/boot-target:NoSuchNested",
                          str(ctx.exception))


if __name__ == "__main__":
    unittest.main()
