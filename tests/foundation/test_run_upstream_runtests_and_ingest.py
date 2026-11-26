# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 triad: live stock-baseline smoke + taxonomy + refusal.

Covers the hardened zero-Hadrian runner
(``scripts/run_upstream_runtests.py``) and the ``--from-runtests``
ingestor (``scripts/testsuite_pixel_matrix.py ingest``) for the
``stock-ghc-oracle`` baseline:

* regression: ``--dry-run`` emits probed zero-Hadrian plumbing, and (when
  a realized GHC 9.14 + GHC 9.14 testsuite tree are present) one real
  upstream test runs end-to-end to a green driver exit with JUnit XML +
  summary that ingest to ``PASS``;
* positive (``+``): ``passed`` / ``unexpected_failures`` /
  ``expected_broken`` / ``skipped`` / ``framework_failures`` /
  ``unexpected_passes`` map onto ``PASS`` / ``FAIL`` / ``EXPECTED_BROKEN``
  / ``UNEXPECTED_PASS`` / ``SKIPPED`` with zero ``NOT_RUN`` among covered
  tests, for ``--target stock-ghc-oracle`` with ``--way normal``,
  ``optasm`` and ``O2``;
* negative (``-``): malformed JUnit, unknown test IDs, missing
  toolchain/config/timeout plumbing, and summary-without-JUnit fail
  closed with actionable errors.
"""

import glob
import importlib.util
import json
import os
import tempfile
import unittest
from pathlib import Path

REPO = Path(__file__).resolve().parents[2]
SCRIPTS = REPO / "scripts"
CATALOG = REPO / "docs" / "testing" / "testsuite-catalog.json"


def _load(name):
    spec = importlib.util.spec_from_file_location(name, SCRIPTS / (name + ".py"))
    mod = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(mod)
    return mod


tpm = _load("testsuite_pixel_matrix")
runner = _load("run_upstream_runtests")


def _resolve_live_toolchain():
    """Return ``(hc, ghc_pkg, ghc_src)`` or ``None`` when unavailable."""
    hc = os.environ.get("TEST_HC", "")
    if not hc:
        cands = sorted(glob.glob(
            "/nix/store/*ghc-jvm-native-oracle-9.14/bin/ghc"))
        hc = cands[0] if cands else ""
    ghc_pkg = os.environ.get("GHC_PKG", "")
    if not ghc_pkg and hc:
        sib = str(Path(hc).parent / "ghc-pkg")
        if Path(sib).is_file():
            ghc_pkg = sib
        else:
            host = sorted(glob.glob(
                "/nix/store/*ghc-jvm-native-oracle-9.14/e4-host-ghc/bin/"
                "ghc-pkg"))
            ghc_pkg = host[0] if host else ""
    ghc_src = os.environ.get("GHC_SRC", "")
    if not ghc_src:
        home = Path(os.environ.get("HOME", ""))
        for cand in (home / "Projects" / "zw3rk" / "ghc-914-reloc",
                     REPO / "ghc-914-reloc"):
            if (cand / "testsuite" / "driver" / "runtests.py").is_file():
                ghc_src = str(cand)
                break
    if not (hc and Path(hc).is_file() and ghc_pkg
            and Path(ghc_pkg).is_file() and ghc_src
            and Path(ghc_src, "testsuite", "driver",
                     "runtests.py").is_file()):
        return None
    return hc, ghc_pkg, ghc_src


LIVE = _resolve_live_toolchain()
LIVE_REASON = ("needs realized GHC 9.14 ($TEST_HC), its ghc-pkg "
               "($GHC_PKG), and a GHC 9.14 tree ($GHC_SRC)")


def _triad_catalog():
    """Six columns: one pixel per taxonomy verdict under test."""
    return {
        "schema": 1,
        "bands": [{"order": 1, "id": "triad"}],
        "tests": [
            {"id": "rename/should_compile:T1789_2", "b": 1,
             "s": "rename/should_compile",
             "f": "testsuite/tests/rename/should_compile/all.T", "l": 108,
             "n": "T1789_2", "r": "compile", "col": 0},
            {"id": "parser/should_compile:ColumnPragma", "b": 1,
             "s": "parser/should_compile",
             "f": "testsuite/tests/parser/should_compile/all.T", "l": 99,
             "n": "ColumnPragma", "r": "compile", "col": 1},
            {"id": "parser/should_compile:OpaqueParseWarn1", "b": 1,
             "s": "parser/should_compile",
             "f": "testsuite/tests/parser/should_compile/all.T", "l": 190,
             "n": "OpaqueParseWarn1", "r": "compile", "col": 2},
            {"id": "rename/should_compile:T5313", "b": 1,
             "s": "rename/should_compile",
             "f": "testsuite/tests/rename/should_compile/all.T", "l": 7,
             "n": "T5313", "r": "compile",
             "g": ["expect_broken"], "xb": [5313], "col": 3},
            {"id": "rename/should_compile:T7319", "b": 1,
             "s": "rename/should_compile",
             "f": "testsuite/tests/rename/should_compile/all.T", "l": 8,
             "n": "T7319", "r": "compile", "col": 4},
            {"id": "rename/should_compile:TUncovered", "b": 1,
             "s": "rename/should_compile",
             "f": "testsuite/tests/rename/should_compile/all.T", "l": 9,
             "n": "TUncovered", "r": "compile", "col": 5},
        ],
    }


class RuntestsDryRunRegressionTest(unittest.TestCase):
    """Regression: probed plumbing, quoted, zero-Hadrian, out-of-the-box."""

    def test_dry_run_emits_probed_zero_hadrian_argv(self):
        facts = {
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
        old = (runner.probe_compiler, runner.resolve_timeout_prog,
               runner.have_fast_bignum, runner.have_gdb_readelf)
        runner.probe_compiler = lambda hc: dict(facts)
        runner.resolve_timeout_prog = (
            lambda explicit, ghc_src, top, python: "/tmp/fake-timeout")
        runner.have_fast_bignum = lambda ghc_pkg, libdir: False
        runner.have_gdb_readelf = lambda: (False, False)
        try:
            import io
            from contextlib import redirect_stdout
            with tempfile.TemporaryDirectory() as tmp:
                root = Path(tmp)
                ghc_src = root / "ghc-src"
                (ghc_src / "testsuite" / "driver").mkdir(parents=True)
                (ghc_src / "testsuite" / "driver" / "runtests.py").write_text(
                    "# driver\n", encoding="utf-8")
                (ghc_src / "testsuite" / "config").mkdir(parents=True)
                (ghc_src / "testsuite" / "config" / "ghc").write_text(
                    "# config\n", encoding="utf-8")
                buf = io.StringIO()
                with redirect_stdout(buf):
                    rc = runner.main([
                        "--ghc-src", str(ghc_src), "--hc", "/tmp/fake-hc",
                        "--ghc-pkg", "/tmp/fake-ghc-pkg",
                        "--way", "normal",
                        "--junit", str(root / "j.xml"),
                        "--summary-file", str(root / "s.txt"),
                        "--only", "T1789_2", "--dry-run"])
                self.assertEqual(rc, 0)
                printed = buf.getvalue().strip().split()
        finally:
            (runner.probe_compiler, runner.resolve_timeout_prog,
             runner.have_fast_bignum,
             runner.have_gdb_readelf) = old
        # Paths travel via --config (setattr), never bare -e exec strings.
        for token in ("--config-file", "--config", "compiler=/tmp/fake-hc",
                      "ghc_pkg=/tmp/fake-ghc-pkg",
                      "timeout_prog=/tmp/fake-timeout",
                      "-e", "darwin=True",
                      "-e", "config.in_tree_compiler=False",
                      "-e", "config.wordsize='8'",
                      "-e", "config.os='darwin'",
                      "--rootdir", "--top", "--only", "T1789_2"):
            self.assertIn(token, printed)
        lowered = " ".join(printed).lower()
        self.assertNotIn("hadrian", lowered)
        self.assertNotIn("cabal", lowered)

    def test_runner_defaults_to_stock_oracle_target(self):
        args = runner.parse_args(["--ghc-src", "/tmp/x"])
        self.assertEqual(args.target, "stock-ghc-oracle")

    @unittest.skipUnless(LIVE is not None, LIVE_REASON)
    def test_live_single_test_smoke_ingests_to_pass(self):
        hc, ghc_pkg, ghc_src = LIVE
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            junit, summary = root / "junit.xml", root / "summary.txt"
            rc = runner.main([
                "--ghc-src", ghc_src, "--hc", hc, "--ghc-pkg", ghc_pkg,
                "--top", str(Path(ghc_src) / "testsuite"),
                "--way", "normal", "--threads", "2",
                "--junit", str(junit), "--summary-file", str(summary),
                "--only", "T1789_2"])
            self.assertEqual(rc, 0)
            self.assertTrue(junit.is_file())
            self.assertTrue(summary.is_file())
            store = tpm.build_runs(
                str(CATALOG), runtests_junit=str(junit),
                runtests_summary=str(summary),
                target="stock-ghc-oracle", way="normal", commit="smoke")
            run = store["runs"][0]
            self.assertEqual(
                (run["target"], run["way"]), ("stock-ghc-oracle", "normal"))
            self.assertEqual(
                run["outcomes"]["rename/should_compile:T1789_2"], "PASS")


class FromRuntestsTaxonomyPositiveTest(unittest.TestCase):
    """``+``: every verdict lands on its canonical pixel."""

    JUNIT = """\
<testsuites>
  <testsuite id="0" package="ghc" tests="4" failures="3" errors="0">
    <testcase classname="normal" name="T1789_2(normal)"/>
    <testcase classname="normal" name="ColumnPragma(normal)">
      <failure type="unexpected failure" message="exit code">out</failure>
    </testcase>
    <testcase classname="normal" name="T7319(normal)">
      <failure type="unexpected pass" message="passed">out</failure>
    </testcase>
    <testcase classname="normal" name="T5313(normal)">
      <failure type="expected failure" message="marked broken">out</failure>
    </testcase>
  </testsuite>
</testsuites>
"""

    SUMMARY = """\
SUMMARY for test run started at Thu Jan  1 00:00:00 2026

       4 total tests, which gave rise to
       4 test cases, of which
       0 were skipped
       0 had missing libraries

Unexpected failures:
   rename/should_compile  ColumnPragma [exit code] (normal)

Unexpected passes:
   rename/should_compile  T7319 [passed] (normal)

Expected failures:
   rename/should_compile  T5313 [marked broken] (normal)

Framework failures:
   parser/should_compile  OpaqueParseWarn1 [exit code] (normal)

"""

    def _ingest(self, root, way="normal", junit=None, summary=None):
        catalog = root / "catalog.json"
        catalog.write_text(json.dumps(_triad_catalog()), encoding="utf-8")
        junit_path = root / "junit.xml"
        junit_path.write_text(
            junit if junit is not None else self.JUNIT, encoding="utf-8")
        args = ["ingest", "--catalog", str(catalog),
                "--from-runtests", str(junit_path),
                "--target", "stock-ghc-oracle", "--way", way,
                "--out", str(root / "runs.json")]
        if summary is not None:
            summary_path = root / "summary.txt"
            summary_path.write_text(summary, encoding="utf-8")
            args[5:5] = ["--runtests-summary", str(summary_path)]
        tpm.main(args)
        return json.loads((root / "runs.json").read_text(encoding="utf-8"))

    def test_full_taxonomy_mapping_normal(self):
        with tempfile.TemporaryDirectory() as tmp:
            store = self._ingest(Path(tmp), summary=self.SUMMARY)
            outcomes = store["runs"][0]["outcomes"]
            self.assertEqual(outcomes["rename/should_compile:T1789_2"],
                             "PASS")
            self.assertEqual(
                outcomes["parser/should_compile:ColumnPragma"], "FAIL")
            self.assertEqual(
                outcomes["parser/should_compile:OpaqueParseWarn1"], "FAIL")
            self.assertEqual(outcomes["rename/should_compile:T7319"],
                             "UNEXPECTED_PASS")
            self.assertEqual(outcomes["rename/should_compile:T5313"],
                             "EXPECTED_BROKEN")
            # Covered tests never stay NOT_RUN; the uncovered column does.
            for tid, status in outcomes.items():
                self.assertNotEqual(status, "NOT_RUN", tid)
            catalog = _triad_catalog()
            matrix = tpm.facet_matrix(catalog, store["runs"])
            cols = tpm.column_index(catalog)
            self.assertEqual(
                matrix[0][cols["rename/should_compile:TUncovered"]],
                "NOT_RUN")

    def test_skipped_maps_to_skipped(self):
        junit = ("<testsuites><testsuite id=\"0\">"
                 "<testcase classname=\"normal\" name=\"T1789_2(normal)\">"
                 "<skipped message=\"way\"/></testcase>"
                 "</testsuite></testsuites>")
        with tempfile.TemporaryDirectory() as tmp:
            store = self._ingest(Path(tmp), junit=junit)
            self.assertEqual(
                store["runs"][0]["outcomes"]
                ["rename/should_compile:T1789_2"], "SKIPPED")

    def test_optasm_and_o2_ways_on_stock_target(self):
        for way in ("optasm", "O2"):
            junit = (
                "<testsuites><testsuite id=\"0\">"
                "<testcase classname=\"%s\" name=\"T1789_2(%s)\"/>"
                "</testsuite></testsuites>" % (way, way))
            with tempfile.TemporaryDirectory() as tmp:
                store = self._ingest(Path(tmp), way=way, junit=junit)
                run = store["runs"][0]
                self.assertEqual((run["target"], run["way"]),
                                 ("stock-ghc-oracle", way))
                self.assertEqual(
                    run["outcomes"]["rename/should_compile:T1789_2"],
                    "PASS")
        self.assertEqual(
            tpm.way_display_label("optasm", "stock-ghc-oracle"),
            "optasm (-O1)")
        self.assertEqual(tpm.way_display_label("O2", "stock-ghc-oracle"),
                         "O2 (-O2)")
        self.assertEqual(tpm.way_display_label("normal", "stock-ghc-oracle"),
                         "normal (-O0)")


class RuntestsRefusalNegativeTest(unittest.TestCase):
    """``-``: corrupt input and missing plumbing fail closed."""

    def test_malformed_junit_fails_closed(self):
        by_id = {t["id"]: t for t in _triad_catalog()["tests"]}
        with tempfile.TemporaryDirectory() as tmp:
            bad = Path(tmp) / "bad.xml"
            bad.write_text("<testsuites><testcase", encoding="utf-8")
            with self.assertRaises(ValueError) as ctx:
                tpm.ingest_runtests(str(bad), by_id, target="stock-ghc-oracle",
                                    way="normal")
            self.assertIn("malformed JUnit XML", str(ctx.exception))

    def test_unknown_ids_fail_closed(self):
        by_id = {t["id"]: t for t in _triad_catalog()["tests"]}
        with tempfile.TemporaryDirectory() as tmp:
            junit = Path(tmp) / "junit.xml"
            junit.write_text(
                "<testsuites><testsuite id=\"0\">"
                "<testcase classname=\"normal\" name=\"NoSuchTest(normal)\"/>"
                "</testsuite></testsuites>", encoding="utf-8")
            with self.assertRaises(ValueError) as ctx:
                tpm.ingest_runtests(str(junit), by_id,
                                    target="stock-ghc-oracle", way="normal")
            self.assertIn("unknown runtests test IDs", str(ctx.exception))

    def test_wrong_root_fails_closed(self):
        by_id = {t["id"]: t for t in _triad_catalog()["tests"]}
        with tempfile.TemporaryDirectory() as tmp:
            junit = Path(tmp) / "junit.xml"
            junit.write_text(
                "<unrelated/>", encoding="utf-8")
            with self.assertRaises(ValueError) as ctx:
                tpm.ingest_runtests(str(junit), by_id,
                                    target="stock-ghc-oracle", way="normal")
            self.assertIn("malformed JUnit XML", str(ctx.exception))

    def test_runner_refuses_missing_compiler(self):
        old = dict(os.environ)
        try:
            os.environ.pop("TEST_HC", None)
            with self.assertRaises(SystemExit) as ctx:
                runner.main(["--ghc-src", "/tmp/x", "--hc", "",
                             "--ghc-pkg", "pkg"])
            self.assertIn("TEST_HC", str(ctx.exception))
        finally:
            os.environ.clear()
            os.environ.update(old)

    def test_runner_refuses_missing_driver_and_config(self):
        with tempfile.TemporaryDirectory() as tmp:
            with self.assertRaises(SystemExit) as ctx:
                runner.main(["--ghc-src", str(Path(tmp) / "empty"),
                             "--hc", "hc", "--ghc-pkg", "pkg", "--dry-run"])
            self.assertIn("runtests.py", str(ctx.exception))
            src = Path(tmp) / "src"
            (src / "testsuite" / "driver").mkdir(parents=True)
            (src / "testsuite" / "driver" / "runtests.py").write_text(
                "# driver\n", encoding="utf-8")
            with self.assertRaises(SystemExit) as ctx:
                runner.main(["--ghc-src", str(src),
                             "--hc", "hc", "--ghc-pkg", "pkg", "--dry-run"])
            self.assertIn("config file", str(ctx.exception))

    def test_runner_refuses_missing_timeout_wrapper(self):
        with tempfile.TemporaryDirectory() as tmp:
            src = Path(tmp) / "src"
            (src / "testsuite" / "timeout").mkdir(parents=True)
            with self.assertRaises(SystemExit) as ctx:
                runner.resolve_timeout_prog(
                    "", src, src / "testsuite", "/usr/bin/python3")
            self.assertIn("timeout", str(ctx.exception))

    def test_summary_without_junit_refused(self):
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            catalog = root / "catalog.json"
            catalog.write_text(json.dumps(_triad_catalog()), encoding="utf-8")
            summary = root / "summary.txt"
            summary.write_text("Unexpected passes:\n", encoding="utf-8")
            with self.assertRaises(SystemExit) as ctx:
                tpm.main(["ingest", "--catalog", str(catalog),
                          "--runtests-summary", str(summary),
                          "--target", "stock-ghc-oracle", "--way", "normal",
                          "--out", str(root / "runs.json")])
            self.assertIn("--from-runtests", str(ctx.exception))


if __name__ == "__main__":
    unittest.main()
