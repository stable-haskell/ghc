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
gjvm = _load("ghc_jvm")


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
            # Compiler version identity for the Lane 113
            # foreign-testsuite guard (stock 9.14.1, matching the
            # configure.ac written beside the inline tree below).
            "ghc_numeric_version": "9.14.1",
            "project_version": "9.14.1", "project_commit": "",
        }
        old = (runner.probe_compiler, runner.resolve_timeout_prog,
               runner.resolve_ghc_pkg, runner.have_fast_bignum,
               runner.have_gdb_readelf)
        runner.probe_compiler = lambda hc: dict(facts)
        runner.resolve_ghc_pkg = (
            lambda hc, explicit, target=None,
            libdir="": "/tmp/fake-ghc-pkg")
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
                # Release identity for the Lane 113
                # foreign-testsuite guard (stock 9.14.1, matching
                # the facts above).
                ghc_src.mkdir(parents=True, exist_ok=True)
                (ghc_src / "configure.ac").write_text(
                    "AC_INIT([The Glorious Haskell Compilation System], "
                    "[9.14.1],\n"
                    "        [glasgow-haskell-bugs@haskell.org], [ghc])\n",
                    encoding="utf-8")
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
             runner.resolve_ghc_pkg, runner.have_fast_bignum,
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


class RuntestsO2WayRegressionTest(unittest.TestCase):
    """Regression: ``--way O2`` dry-runs emit probed zero-Hadrian plumbing.

    The ``normal``-way regression above pins the out-of-the-box shape;
    the optimized batch way must carry the identical probed tail with
    only the gate key changed, so ``--way O2`` (``-O2``) runs stay
    Hadrian/Cabal-free.  ``--only-way`` remains the deprecated alias
    for the same gate key.
    """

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
        # Compiler version identity for the Lane 113
        # foreign-testsuite guard (stock 9.14.1, matching the
        # configure.ac written beside each inline tree below).
        "ghc_numeric_version": "9.14.1",
        "project_version": "9.14.1", "project_commit": "",
    }

    def _dry_run(self, extra_args):
        import io
        from contextlib import redirect_stdout
        old = (runner.probe_compiler, runner.resolve_timeout_prog,
               runner.resolve_ghc_pkg, runner.have_fast_bignum,
               runner.have_gdb_readelf)
        runner.probe_compiler = lambda hc: dict(self._FACTS)
        runner.resolve_ghc_pkg = (
            lambda hc, explicit, target=None,
            libdir="": "/tmp/fake-ghc-pkg")
        runner.resolve_timeout_prog = (
            lambda explicit, ghc_src, top, python: "/tmp/fake-timeout")
        runner.have_fast_bignum = lambda ghc_pkg, libdir: False
        runner.have_gdb_readelf = lambda: (False, False)
        try:
            with tempfile.TemporaryDirectory() as tmp:
                root = Path(tmp)
                ghc_src = root / "ghc-src"
                # Release identity for the Lane 113
                # foreign-testsuite guard (stock 9.14.1, matching
                # self._FACTS above).
                ghc_src.mkdir(parents=True, exist_ok=True)
                (ghc_src / "configure.ac").write_text(
                    "AC_INIT([The Glorious Haskell Compilation System], "
                    "[9.14.1],\n"
                    "        [glasgow-haskell-bugs@haskell.org], [ghc])\n",
                    encoding="utf-8")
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
                        "--junit", str(root / "j.xml"),
                        "--summary-file", str(root / "s.txt"),
                        "--only", "T1789_2", *extra_args, "--dry-run"])
                self.assertEqual(rc, 0)
                return buf.getvalue().strip().split()
        finally:
            (runner.probe_compiler, runner.resolve_timeout_prog,
             runner.resolve_ghc_pkg, runner.have_fast_bignum,
             runner.have_gdb_readelf) = old

    def test_o2_dry_run_emits_way_o2_zero_hadrian(self):
        printed = self._dry_run(["--way", "O2"])
        for token in ("--way", "O2", "--only", "T1789_2",
                      "--config", "compiler=/tmp/fake-hc"):
            self.assertIn(token, printed)
        # The always-flags ride as one quoted -e value (whitespace
        # splits it), so assert on the joined argv instead of a token.
        joined = " ".join(printed)
        self.assertIn("ghc_compiler_always_flags=", joined)
        lowered = joined.lower()
        self.assertNotIn("hadrian", lowered)
        self.assertNotIn("cabal", lowered)

    def test_only_way_alias_selects_o2(self):
        printed = self._dry_run(["--only-way", "O2"])
        self.assertIn("--way", printed)
        self.assertIn("O2", printed)
        self.assertNotIn("--only-way", printed)

    @unittest.skipUnless(LIVE is not None, LIVE_REASON)
    def test_live_o2_dry_run_probes_real_toolchain(self):
        # Live: the real ``ghc --info`` / ``ghc-pkg`` / ``timeout.py``
        # probes feed the ``O2`` driver argv end to end (no test
        # execution, so this stays cheap while proving the standalone
        # interaction against the realized GHC 9.14 tree).  The Lane
        # 113 foreign-testsuite guard is explicitly overridden: dev
        # realizations may vendor the driver tree (e.g. a builder
        # workspace whose root configure.ac is not a GHC release),
        # and this plumbing probe intentionally accepts that skew.
        import io
        from contextlib import redirect_stdout
        hc, ghc_pkg, ghc_src = LIVE
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            buf = io.StringIO()
            with redirect_stdout(buf):
                rc = runner.main([
                    "--ghc-src", ghc_src, "--hc", hc, "--ghc-pkg", ghc_pkg,
                    "--top", str(Path(ghc_src) / "testsuite"),
                    "--way", "O2", "--threads", "2",
                    "--junit", str(root / "junit.xml"),
                    "--summary-file", str(root / "summary.txt"),
                    "--only", "T1789_2", "--dry-run",
                    "--allow-foreign-testsuite"])
            self.assertEqual(rc, 0)
            printed = buf.getvalue()
            self.assertIn("--way O2", printed)
            self.assertIn("compiler=%s" % hc, printed)
            self.assertIn("ghc_pkg=%s" % ghc_pkg, printed)
            self.assertNotIn("hadrian", printed.lower())
            self.assertNotIn("cabal", printed.lower())


class JvmDriverO2ProfPureTHPositiveTest(unittest.TestCase):
    """``+``: ``-O2`` / ``-prof`` / ``PureTH`` shapes reach the frontend.

    The upstream matrix carries ``-O2`` (way ``O2``), ``-prof`` and
    Template Haskell / QuasiQuotes (``PureTH``) spells; the standalone
    ``jvm-unknown-java25-ghc`` driver must forward every one verbatim
    to the pinned frontend (which validates loudly) instead of dying
    with ``unrecognized arguments``.
    """

    def test_o_spellings_normalize_last_wins(self):
        self.assertEqual(gjvm.normalize_opt_level("-O2"), "-O2")
        self.assertEqual(gjvm.normalize_opt_level("-O"), "-O1")
        self.assertEqual(gjvm.normalize_opt_level("-O1"), "-O1")
        self.assertEqual(gjvm.normalize_opt_level("-Onot"), "-O0")
        self.assertEqual(gjvm.normalize_opt_level("-O0"), "-O0")
        # GHC has no level above -O2: -O3+ clamps, never invents -O3.
        self.assertEqual(gjvm.normalize_opt_level("-O3"), "-O2")
        self.assertEqual(gjvm.normalize_opt_level("-O9"), "-O2")
        cleaned, opt, err = gjvm.extract_opt_level(
            ["-O0", "-O2", "-prof"])
        self.assertIsNone(err)
        self.assertEqual(opt, "-O2")
        self.assertEqual(cleaned, ["-prof"])

    def test_prof_and_px_ride_verbatim_in_order(self):
        cleaned, extra, verbose, err = gjvm.extract_frontend_passthrough(
            ["-prof", "-px", "Foo.hs"])
        self.assertIsNone(err)
        self.assertEqual(cleaned, ["Foo.hs"])
        self.assertEqual(extra, ["-prof", "-px"])
        self.assertFalse(verbose)

    def test_pureth_shapes_reach_discovery_not_argparse(self):
        # Regression-flavoured positive: the PureTH extension and
        # plugin shapes parse (no "unrecognized arguments"); without
        # an install tree the call then fails closed at discovery.
        import io
        from contextlib import redirect_stdout, redirect_stderr
        from unittest import mock
        with tempfile.TemporaryDirectory() as tmp:
            src = Path(tmp) / "Foo.hs"
            src.write_text("module Foo where\nx = 1\n", encoding="utf-8")
            for argv in (["-c", "-XTemplateHaskell", str(src)],
                         ["-c", "-XQuasiQuotes", str(src)],
                         ["-c", "-XTemplateHaskell", "-XQuasiQuotes",
                          str(src)],
                         ["-c", "-fplugin=Foo", str(src)],
                         ["-c", "-prof", str(src)],
                         ["-c", "-px", str(src)],
                         ["-c", "-O2", str(src)],
                         ["-c", "-O3", str(src)],
                         ["-c", "-O2", "-prof", "-XTemplateHaskell",
                          str(src)]):
                with self.subTest(argv=[a for a in argv if not a.endswith(".hs")] +
                                  ["<src>"]):
                    with mock.patch.dict(
                            os.environ,
                            {"GHC_JVM_HOME": "/nonexistent-home"}):
                        out, err = io.StringIO(), io.StringIO()
                        with redirect_stdout(out), redirect_stderr(err):
                            try:
                                rc = gjvm.executable_command(list(argv))
                            except SystemExit as e:
                                rc = e.code
                    self.assertEqual(rc, 2)
                    self.assertNotIn("unrecognized arguments", err.getvalue())
                    self.assertIn("is missing", err.getvalue())

    def test_combined_o2_prof_pureth_placed_after_opt_level(self):
        import argparse
        args = argparse.Namespace(
            opt="-O2", verbose=False,
            extra_frontend_args=["-prof", "-XTemplateHaskell",
                                 "-XQuasiQuotes"])
        with tempfile.TemporaryDirectory() as tmp:
            src = Path(tmp) / "Foo.hs"
            src.write_text("module Foo where\nx = 1\n", encoding="utf-8")
            argv = gjvm.executable_frontend_argv(
                args, {"frontend": Path("/fe")}, src, Path(tmp))
        opt_at = argv.index("-O2")
        # Extras travel verbatim right after the opt level, ahead of
        # the driver-owned -no-link / -outputdir (never after them,
        # so caller flags cannot redirect artifacts).
        self.assertEqual(argv[opt_at + 1:opt_at + 4],
                         ["-prof", "-XTemplateHaskell", "-XQuasiQuotes"])
        self.assertEqual(argv.index("-no-link"), opt_at + 4)
        self.assertLess(argv.index("-no-link"), argv.index("-outputdir"))


class O2ProfPureTHRefusalNegativeTest(unittest.TestCase):
    """``-``: malformed ``-O`` / unknown options / runner misuse refuse."""

    def test_malformed_o_shapes_normalize_to_none(self):
        for bad in ("-Ofoo", "-O-1", "-Ox", "-O1x"):
            self.assertIsNone(gjvm.normalize_opt_level(bad), bad)
        cleaned, opt, err = gjvm.extract_opt_level(["-Ofoo", "Foo.hs"])
        self.assertIsNotNone(err)
        self.assertIn("-Ofoo", err)
        self.assertEqual((cleaned, opt), (["-Ofoo", "Foo.hs"], None))

    def test_malformed_o_exits_2_through_driver(self):
        import io
        from contextlib import redirect_stdout, redirect_stderr
        from unittest import mock
        with tempfile.TemporaryDirectory() as tmp:
            src = Path(tmp) / "Foo.hs"
            src.write_text("module Foo where\nx = 1\n", encoding="utf-8")
            for argv in (["-Ofoo", "-c", str(src)],
                         ["-O-1", str(src)]):
                with self.subTest(argv=argv[:1]):
                    with mock.patch.dict(
                            os.environ,
                            {"GHC_JVM_HOME": "/nonexistent-home"}):
                        out, err = io.StringIO(), io.StringIO()
                        with redirect_stdout(out), redirect_stderr(err):
                            try:
                                rc = gjvm.executable_command(list(argv))
                            except SystemExit as e:
                                rc = e.code
                    self.assertEqual(rc, 2)
                    self.assertIn("unrecognized arguments",
                                  err.getvalue())

    def test_unknown_option_still_refused(self):
        import io
        from contextlib import redirect_stdout, redirect_stderr
        from unittest import mock
        with tempfile.TemporaryDirectory() as tmp:
            src = Path(tmp) / "Foo.hs"
            src.write_text("module Foo where\nx = 1\n", encoding="utf-8")
            with mock.patch.dict(os.environ,
                                 {"GHC_JVM_HOME": "/nonexistent-home"}):
                out, err = io.StringIO(), io.StringIO()
                with redirect_stdout(out), redirect_stderr(err):
                    try:
                        rc = gjvm.executable_command(
                            ["-c", "--frobnicate", str(src)])
                    except SystemExit as e:
                        rc = e.code
            self.assertEqual(rc, 2)
            self.assertIn("unrecognized arguments", err.getvalue())

    def test_runner_rejects_only_way_conflict(self):
        with tempfile.TemporaryDirectory() as tmp:
            src = Path(tmp) / "src"
            (src / "testsuite" / "driver").mkdir(parents=True)
            (src / "testsuite" / "driver" / "runtests.py").write_text(
                "# driver\n", encoding="utf-8")
            (src / "testsuite" / "config").mkdir(parents=True)
            (src / "testsuite" / "config" / "ghc").write_text(
                "# config\n", encoding="utf-8")
            with self.assertRaises(SystemExit) as ctx:
                runner.main(["--ghc-src", str(src), "--hc", "hc",
                             "--ghc-pkg", "pkg", "--way", "O2",
                             "--only-way", "normal", "--dry-run"])
            self.assertIn("conflict", str(ctx.exception))

    def test_runner_rejects_bad_threads(self):
        with tempfile.TemporaryDirectory() as tmp:
            src = Path(tmp) / "src"
            (src / "testsuite" / "driver").mkdir(parents=True)
            (src / "testsuite" / "driver" / "runtests.py").write_text(
                "# driver\n", encoding="utf-8")
            (src / "testsuite" / "config").mkdir(parents=True)
            (src / "testsuite" / "config" / "ghc").write_text(
                "# config\n", encoding="utf-8")
            with self.assertRaises(SystemExit) as ctx:
                runner.main(["--ghc-src", str(src), "--hc", "hc",
                             "--ghc-pkg", "pkg", "--threads", "0",
                             "--dry-run"])
            self.assertIn("--threads", str(ctx.exception))

    def test_runner_rejects_missing_ghc_pkg(self):
        old = dict(os.environ)
        try:
            os.environ.pop("GHC_PKG", None)
            with self.assertRaises(SystemExit) as ctx:
                runner.resolve_ghc_pkg("/nonexistent/hc", "")
            self.assertIn("ghc-pkg", str(ctx.exception))
        finally:
            os.environ.clear()
            os.environ.update(old)


class RuntestsStoreMergeTest(unittest.TestCase):
    """Triad: successive ``--from-runtests`` ingests merge, never clobber.

    The stock-baseline workflow ingests ``normal`` / ``optasm`` / ``O2``
    successively into one store; a second ingest into the same ``--out``
    must preserve earlier rows in chronological order, stay idempotent
    on re-ingest, and refuse incompatible existing files loudly.
    """

    WAY_JUNIT = (
        "<testsuites><testsuite id=\"0\">"
        "<testcase classname=\"{way}\" name=\"T1789_2({way})\"/>"
        "<testcase classname=\"{way}\" name=\"ColumnPragma({way})\"/>"
        "</testsuite></testsuites>")

    def _ingest_way(self, root, way, commit, mtime, catalog_text=None):
        catalog = root / "catalog.json"
        if catalog_text is None:
            catalog_text = json.dumps(_triad_catalog())
        catalog.write_text(catalog_text, encoding="utf-8")
        junit = root / ("junit-%s.xml" % way)
        junit.write_text(self.WAY_JUNIT.format(way=way), encoding="utf-8")
        os.utime(junit, (mtime, mtime))
        out = root / "runs.json"
        tpm.main(["ingest", "--catalog", str(catalog),
                  "--from-runtests", str(junit),
                  "--target", "stock-ghc-oracle", "--way", way,
                  "--commit", commit, "--out", str(out)])
        return json.loads(out.read_text(encoding="utf-8"))

    def test_regression_successive_ingests_preserve_all_rows(self):
        # Regression: the second ingest into the same --out used to
        # overwrite the first run (only 1 row survived).
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            self._ingest_way(root, "normal", "aaaa-normal", 1700000000)
            store = self._ingest_way(root, "optasm", "bbbb-optasm",
                                     1700000100)
            self.assertEqual(len(store["runs"]), 2)
            self.assertEqual(
                [(r["target"], r["way"]) for r in store["runs"]],
                [("stock-ghc-oracle", "normal"),
                 ("stock-ghc-oracle", "optasm")])

    def test_positive_multiway_chronology_and_labels(self):
        # Positive (+): normal/optasm/O2 merge oldest-first and every
        # stock oracle facet labels distinctly alongside a standalone
        # row; the combined store renders and scores.
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            self._ingest_way(root, "O2", "cccc-o2", 1700000200)
            self._ingest_way(root, "normal", "aaaa-normal", 1700000000)
            store = self._ingest_way(root, "optasm", "bbbb-optasm",
                                     1700000100)
            self.assertEqual(
                [r["way"] for r in store["runs"]],
                ["normal", "optasm", "O2"])
            store["runs"].append(
                {"run_id": "matrix:abc:jvm:normal", "source": "matrix",
                 "commit": "abcabcabcabc",
                 "timestamp": "2026-01-04T00:00:00Z",
                 "target": "jvm", "way": "normal", "outcomes": {}})
            (root / "runs.json").write_text(json.dumps(store),
                                           encoding="utf-8")
            facets = sorted({(r["target"], r["way"])
                             for r in store["runs"]})
            self.assertEqual(len(facets), 4)
            labels = [tpm.facet_display_label(t, w) for t, w in facets]
            self.assertEqual(len(set(labels)), 4)
            self.assertIn("stock-ghc-oracle / normal (-O0)", labels)
            self.assertIn("stock-ghc-oracle / optasm (-O1)", labels)
            self.assertIn("stock-ghc-oracle / O2 (-O2)", labels)
            self.assertIn("jvm / normal (-O0)", labels)
            for target, way in facets:
                fruns = tpm.facet_runs(store["runs"], target, way)
                stamps = [r["timestamp"] for r in fruns]
                self.assertEqual(stamps, sorted(stamps))
            catalog = _triad_catalog()
            tpm.render_html(catalog, store)
            tpm.scoreboard(tpm.facet_matrix(
                catalog, tpm.facet_runs(store["runs"],
                                        "stock-ghc-oracle", "normal")))
            # Re-ingesting an unchanged way is idempotent: same run_id
            # replaces in place, the row count stays flat.
            rerun = self._ingest_way(root, "normal", "aaaa-normal",
                                     1700000000)
            self.assertEqual(len(rerun["runs"]), 4)

    def test_negative_incompatible_existing_store_refused(self):
        # Negative (-): corrupt JSON, non-store JSON, schema drift, and
        # a foreign catalog revision all fail closed with guidance.
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            catalog = root / "catalog.json"
            catalog.write_text(json.dumps(_triad_catalog()),
                               encoding="utf-8")
            junit = root / "junit.xml"
            junit.write_text(self.WAY_JUNIT.format(way="normal"),
                             encoding="utf-8")
            base = ["ingest", "--catalog", str(catalog),
                    "--from-runtests", str(junit),
                    "--target", "stock-ghc-oracle", "--way", "normal",
                    "--out", str(root / "runs.json")]
            out = root / "runs.json"
            out.write_text("{not json", encoding="utf-8")
            with self.assertRaises(SystemExit) as ctx:
                tpm.main(base)
            self.assertIn("cannot merge", str(ctx.exception))
            out.write_text(json.dumps({"runs": "nope"}), encoding="utf-8")
            with self.assertRaises(SystemExit) as ctx:
                tpm.main(base)
            self.assertIn("not a run store", str(ctx.exception))
            out.write_text(json.dumps({"schema": 999, "runs": []}),
                           encoding="utf-8")
            with self.assertRaises(SystemExit) as ctx:
                tpm.main(base)
            self.assertIn("schema", str(ctx.exception))
            foreign = dict(_triad_catalog())
            foreign["tests"] = foreign["tests"][:1]
            foreign_path = root / "foreign.json"
            foreign_path.write_text(json.dumps(foreign), encoding="utf-8")
            foreign_store = root / "foreign-runs.json"
            foreign_junit = root / "foreign-junit.xml"
            foreign_junit.write_text(
                "<testsuites><testsuite id=\"0\">"
                "<testcase classname=\"normal\" name=\"T1789_2(normal)\"/>"
                "</testsuite></testsuites>", encoding="utf-8")
            tpm.main(["ingest", "--catalog", str(foreign_path),
                      "--from-runtests", str(foreign_junit),
                      "--target", "stock-ghc-oracle", "--way", "normal",
                      "--out", str(foreign_store)])
            foreign_store.rename(out)
            with self.assertRaises(SystemExit) as ctx:
                tpm.main(base)
            self.assertIn("different catalog", str(ctx.exception))

    @unittest.skipUnless(LIVE is not None, LIVE_REASON)
    def test_live_multidir_two_way_smoke_merges(self):
        # Live: the real 3-directory subset passes under both ways and
        # both rows land in one merged store via --ingest-into chaining.
        # The Lane 113 foreign-testsuite guard is explicitly overridden
        # (see test_live_o2_dry_run_probes_real_toolchain): dev
        # realizations may vendor the driver tree, and this smoke run
        # intentionally accepts that skew as a diagnostic comparison.
        hc, ghc_pkg, ghc_src = LIVE
        rootdirs = [
            str(Path(ghc_src) / "testsuite" / "tests" / d)
            for d in ("rename/should_compile", "parser/should_compile",
                      "typecheck/should_compile")]
        for d in rootdirs:
            self.assertTrue(Path(d).is_dir(), d)
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            store = str(root / "runs.json")
            for way in ("normal", "optasm"):
                rc = runner.main([
                    "--ghc-src", ghc_src, "--hc", hc, "--ghc-pkg", ghc_pkg,
                    "--top", str(Path(ghc_src) / "testsuite"),
                    *(a for rd in rootdirs for a in ("--rootdir", rd)),
                    "--way", way, "--threads", "8",
                    "--junit", str(root / ("junit-%s.xml" % way)),
                    "--summary-file",
                    str(root / ("summary-%s.txt" % way)),
                    "--only", "T1789_2", "--only", "ColumnPragma",
                    "--only", "tc001", "--ingest-into", store,
                    "--catalog", str(CATALOG),
                    "--commit", "live-%s" % way,
                    "--allow-foreign-testsuite"])
                self.assertEqual(rc, 0, way)
            merged = json.loads(Path(store).read_text(encoding="utf-8"))
            self.assertEqual(len(merged["runs"]), 2)
            by_way = {r["way"]: r for r in merged["runs"]}
            for way in ("normal", "optasm"):
                outcomes = by_way[way]["outcomes"]
                self.assertEqual(
                    outcomes["rename/should_compile:T1789_2"], "PASS")
                self.assertEqual(
                    outcomes["parser/should_compile:ColumnPragma"], "PASS")
                self.assertEqual(
                    outcomes["typecheck/should_compile:tc001"], "PASS")


def _write_fake_hc(root, info_text, numeric_version="9.14.1"):
    """Executable fake ``ghc`` answering ``--info`` (real probe path).

    Also answers ``--numeric-version`` (``$HC_NUMERIC_VERSION`` when
    set, else ``numeric_version``) for the Lane 113
    foreign-testsuite guard's compiler identity probe.
    """
    info = root / "info.txt"
    info.write_text(info_text, encoding="utf-8")
    hc = root / "hc"
    hc.write_text(
        "#!/bin/sh\nif [ \"x$1\" = \"x--info\" ]; then "
        "cat \"$HC_INFO\"; exit 0; fi\n"
        "if [ \"x$1\" = \"x--numeric-version\" ]; then "
        "echo \"${HC_NUMERIC_VERSION:-%s}\"; exit 0; fi\n"
        "echo /fake-lib\n" % numeric_version,
        encoding="utf-8")
    hc.chmod(0o755)
    return str(hc), {"HC_INFO": str(info)}


_FAKE_INFO_TEMPLATE = """\
("Target platform","%s")
,("target os string","darwin")
,("target arch string","aarch64")
,("target word size","%s")
,("target word size in bits","%s")
,("RTS ways","v thr debug thr_debug")
,("Have native code generator","YES")
,("Have interpreter","YES")
,("Unregisterised","NO")
,("target has RTS linker","YES")
,("GHC Dynamic","NO")
,("GHC Profiled","NO")
,("Debug on","NO")
,("Support SMP","YES")
,("Tables next to code","YES")
,("Leading underscore","YES")
,("LibDir","/tmp/fake-lib")
,("Stage","2")
"""


class RuntestsWordsizeBitsRegressionTest(unittest.TestCase):
    """Regression: ``config.wordsize`` follows the upstream bits convention.

    The runner used to pass ``ghc --info`` ``target word size`` (bytes,
    ``8``); the driver consumes bits (``wordsize(64)`` guards,
    ``*.stdout-ws-64``).  Bytes silently disabled every 64-bit
    expectation — ``tcrun002`` failed on 64-bit with its 32-bit default
    and passes once ``64`` is probed.
    """

    def _probe(self, platform, byte_size, bit_size):
        from unittest import mock
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            info = _FAKE_INFO_TEMPLATE % (platform, byte_size, bit_size)
            hc, extra_env = _write_fake_hc(root, info)
            with mock.patch.dict(os.environ, extra_env):
                return runner.probe_compiler(hc)

    def test_bits_key_wins_over_bytes(self):
        facts = self._probe("aarch64-apple-darwin", "8", "64")
        self.assertEqual(facts["wordsize"], "64")

    def test_bytes_fallback_scales_by_eight(self):
        # Positive (+): older trees without the bits key still probe
        # correctly from bytes (4 -> 32).
        info = _FAKE_INFO_TEMPLATE % ("i386-unknown-linux", "4", "")
        from unittest import mock
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            hc, extra_env = _write_fake_hc(root, info)
            with mock.patch.dict(os.environ, extra_env):
                facts = runner.probe_compiler(hc)
        self.assertEqual(facts["wordsize"], "32")

    def test_missing_wordsize_fails_closed(self):
        # Negative (-): no bits key and no parseable bytes key refuse
        # loudly instead of guessing a word size.
        from unittest import mock
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            hc, extra_env = _write_fake_hc(
                root, _FAKE_INFO_TEMPLATE
                % ("aarch64-apple-darwin", "", ""))
            with mock.patch.dict(os.environ, extra_env):
                with self.assertRaises(SystemExit) as ctx:
                    runner.probe_compiler(hc)
            self.assertIn("word size", str(ctx.exception))
            bad = root / "bad.txt"
            bad.write_text(
                _FAKE_INFO_TEMPLATE % ("aarch64-apple-darwin",
                                       "eight", "wide"),
                encoding="utf-8")
            with mock.patch.dict(os.environ, {"HC_INFO": str(bad)}):
                with self.assertRaises(SystemExit) as ctx:
                    runner.probe_compiler(hc)
            self.assertIn("word size", str(ctx.exception))


def _write_stage2_tool(root, plat, pkg_dir, name):
    """Same-version tool binary inside a fake oracle ``stage2`` tree."""
    exe = (root / "stage2" / "build" / "host" / plat / pkg_dir
           / "build" / name / name)
    exe.parent.mkdir(parents=True, exist_ok=True)
    exe.write_text("#!/bin/sh\nexit 0\n", encoding="utf-8")
    exe.chmod(0o755)
    return str(exe)


_FAKE_DRIVER = """\
import json, os, sys
argv = sys.argv[1:]
out = argv[argv.index("--summary-file") + 1]
keys = ("MAKE", "SHELL", "TEST_HC", "GHC_PKG", "HSC2HS", "HP2PS_ABS",
        "HPC", "HADDOCK", "TIMEOUT_PROG", "PATH")
json.dump({"argv": argv,
           "env": {k: os.environ.get(k, "") for k in keys}},
          open(out, "w", encoding="utf-8"))
"""


class RuntestsMakefileEnvRegressionTest(unittest.TestCase):
    """Regression: makefile-test plumbing reaches the driver child env.

    Without ``$MAKE`` every ``makefile_test`` recipe died with exit 127,
    and without ``GHC_PKG``/``HSC2HS``/``HP2PS_ABS``/``HPC`` beside
    ``TEST_HC`` upstream ``boilerplate.mk`` hard-errors before the first
    recipe (``driver011`` failed).  The runner now exports ``MAKE``
    (``test.mk`` ``export MAKE`` parity) plus exactly the tools that
    resolved honestly, preferring the oracle's own same-version stage2
    outputs over unrelated ``PATH`` binaries.
    """

    _PLAT = "aarch64-apple-darwin"

    def _oracle(self, root, with_stage2=True, with_sibling_hpc=False):
        hc = root / "bin" / "hc"
        hc.parent.mkdir(parents=True, exist_ok=True)
        hc.write_text("#!/bin/sh\nexit 0\n", encoding="utf-8")
        hc.chmod(0o755)
        pkg = root / "pkgbin" / "ghc-pkg"
        pkg.parent.mkdir(parents=True, exist_ok=True)
        pkg.write_text("#!/bin/sh\nexit 0\n", encoding="utf-8")
        pkg.chmod(0o755)
        hsc2hs = root / "pkgbin" / "hsc2hs"
        hsc2hs.write_text("#!/bin/sh\nexit 0\n", encoding="utf-8")
        hsc2hs.chmod(0o755)
        tools = {}
        if with_stage2:
            tools["hp2ps"] = _write_stage2_tool(
                root, self._PLAT, "hp2ps-0.1-hp2ps", "hp2ps")
            tools["hpc"] = _write_stage2_tool(
                root, self._PLAT, "hpc-bin-0.69-hpc", "hpc")
        if with_sibling_hpc:
            sib = root / "bin" / "hpc"
            sib.write_text("#!/bin/sh\nexit 0\n", encoding="utf-8")
            sib.chmod(0o755)
            return str(hc), str(pkg), str(hsc2hs), str(sib)
        return str(hc), str(pkg), str(hsc2hs), tools

    def test_stage2_tools_resolve_before_path(self):
        # Positive (+): same-version stage2 hp2ps/hpc resolve; gs stays
        # honestly absent when nothing provides it.
        from unittest import mock
        with tempfile.TemporaryDirectory() as tmp:
            hc, pkg, _, tools = self._oracle(Path(tmp))
            with mock.patch("shutil.which", return_value=None):
                self.assertEqual(
                    runner.resolve_tool("hp2ps", hc, pkg, None),
                    tools["hp2ps"])
                self.assertEqual(
                    runner.resolve_tool("hpc", hc, pkg, None),
                    tools["hpc"])
                self.assertEqual(
                    runner.resolve_tool("gs", hc, pkg, None), "")

    def test_sibling_and_explicit_win_over_stage2(self):
        # Positive (+): precedence is explicit > sibling > stage2.
        from unittest import mock
        with tempfile.TemporaryDirectory() as tmp:
            hc, pkg, _, sib = self._oracle(Path(tmp),
                                           with_sibling_hpc=True)
            with mock.patch("shutil.which", return_value=None):
                self.assertEqual(
                    runner.resolve_tool("hpc", hc, pkg, None), sib)
                self.assertEqual(
                    runner.resolve_tool("hpc", hc, pkg, "/x/tool"), "/x/tool")

    def test_matching_haddock_wins_over_path_haddock(self):
        # Positive (+): a compiler-adjacent haddock (here the oracle
        # stage2 output) wins over a version-skewed PATH haddock such
        # as nix develop's GHC 9.8.4 binary.
        from unittest import mock
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            hc, pkg, _, _ = self._oracle(root)
            stage2_haddock = _write_stage2_tool(
                root, self._PLAT, "haddock-2.0-haddock", "haddock")
            with mock.patch("shutil.which",
                            return_value="/nix/store/aaa-ghc-9.8.4/bin/haddock"):
                self.assertEqual(
                    runner.resolve_tool("haddock", hc, pkg, None),
                    stage2_haddock)

    def test_isolated_mode_refuses_path_haddock(self):
        # Negative (-): with JVM_GHC_ISOLATED_TOOLS=1 the PATH fallback
        # is skipped, so a host haddock never leaks in when the
        # compiler under test carries no matching tool.
        from unittest import mock
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            hc, pkg, _, _ = self._oracle(root)
            with mock.patch.dict(
                    os.environ, {runner.ISOLATED_TOOLS_ENV: "1"}):
                with mock.patch(
                        "shutil.which",
                        return_value="/nix/store/aaa-ghc-9.8.4/bin/haddock"):
                    self.assertEqual(
                        runner.resolve_tool("haddock", hc, pkg, None), "")
            # Outside isolated mode the PATH candidate still resolves
            # (no behavior change for non-isolated runs).
            with mock.patch.dict(os.environ, {}, clear=False):
                os.environ.pop(runner.ISOLATED_TOOLS_ENV, None)
                with mock.patch(
                        "shutil.which",
                        return_value="/nix/store/aaa-ghc-9.8.4/bin/haddock"):
                    self.assertEqual(
                        runner.resolve_tool("haddock", hc, pkg, None),
                        "/nix/store/aaa-ghc-9.8.4/bin/haddock")

    def test_make_env_override_and_fallback(self):
        # Positive (+) / negative (-): $MAKE wins; PATH fallback skips
        # SIP-gated Apple paths for the Nix gmake; nothing usable
        # leaves MAKE unset (loud 127 as before).
        import sys
        from unittest import mock
        with mock.patch.dict(os.environ, {"MAKE": "/custom/make"}):
            self.assertEqual(runner.resolve_make(), "/custom/make")
        old = os.environ.pop("MAKE", None)
        try:
            with tempfile.TemporaryDirectory() as tmp:
                nixbin = Path(tmp) / "bin"
                nixbin.mkdir()
                gmake = nixbin / "gmake"
                gmake.write_text("#!/bin/sh\nexit 0\n", encoding="utf-8")
                gmake.chmod(0o755)
                # Forced darwin semantics: Apple /usr/bin/make is
                # SIP-gated and skipped even though it precedes the
                # Nix gmake on PATH.
                with mock.patch.object(sys, "platform", "darwin"):
                    with mock.patch.dict(
                            os.environ,
                            {"PATH": "/usr/bin:/bin:%s" % nixbin}):
                        self.assertEqual(runner.resolve_make(),
                                         str(gmake))
                    with mock.patch.dict(
                            os.environ, {"PATH": "/usr/bin:/bin"}):
                        with mock.patch.object(
                                runner, "_NIX_TOOL_DIRS", ()):
                            self.assertEqual(runner.resolve_make(), "")
        finally:
            if old is not None:
                os.environ["MAKE"] = old

    def test_child_env_exports_resolved_tools(self):
        from unittest import mock
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            hc, pkg, hsc2hs, _ = self._oracle(root)
            src = root / "ghc-src"
            # Release identity for the Lane 113
            # foreign-testsuite guard (stock 9.14.1, matching the
            # fake_hc --numeric-version below).
            src.mkdir(parents=True, exist_ok=True)
            (src / "configure.ac").write_text(
                "AC_INIT([The Glorious Haskell Compilation System], "
                "[9.14.1],\n"
                "        [glasgow-haskell-bugs@haskell.org], [ghc])\n",
                encoding="utf-8")
            (src / "testsuite" / "driver").mkdir(parents=True)
            (src / "testsuite" / "driver" / "runtests.py").write_text(
                _FAKE_DRIVER, encoding="utf-8")
            (src / "testsuite" / "config").mkdir(parents=True)
            (src / "testsuite" / "config" / "ghc").write_text(
                "# config\n", encoding="utf-8")
            info = _FAKE_INFO_TEMPLATE % ("aarch64-apple-darwin",
                                           "8", "64")
            fake_hc, hc_env = _write_fake_hc(root, info)
            summary, junit = root / "s.txt", root / "j.xml"
            old = (runner.probe_compiler, runner.resolve_timeout_prog,
                   runner.have_fast_bignum, runner.have_gdb_readelf)

            def fake_probe(ignored):
                with mock.patch.dict(os.environ, hc_env):
                    return old[0](fake_hc)

            runner.probe_compiler = fake_probe
            runner.resolve_timeout_prog = (
                lambda explicit, ghc_src, top, python: "/tmp/fake-timeout")
            runner.have_fast_bignum = lambda ghc_pkg, libdir: False
            runner.have_gdb_readelf = lambda: (False, False)
            try:
                # SIP-gated Apple paths must never reach the child env:
                # non-SIP Nix-tool stand-ins propagate verbatim.
                fake_make = root / "fakemake"
                fake_make.write_text("#!/bin/sh\nexit 0\n",
                                     encoding="utf-8")
                fake_make.chmod(0o755)
                fake_bash = root / "fakebash"
                fake_bash.write_text("#!/bin/sh\nexit 0\n",
                                     encoding="utf-8")
                fake_bash.chmod(0o755)
                with mock.patch.dict(os.environ,
                                      {"MAKE": str(fake_make),
                                       "SHELL": str(fake_bash)},
                                      clear=False):
                    for k in ("HP2PS_ABS", "HPC", "HADDOCK"):
                        os.environ.pop(k, None)
                    # Isolate PATH: the host shell (e.g. nix develop's
                    # GHC 9.8.4 haddock) must not leak into this
                    # absent-optional-tool check; haddock is honestly
                    # absent from the fake oracle, so HADDOCK == "".
                    with mock.patch("shutil.which", return_value=None):
                        rc = runner.main([
                            "--ghc-src", str(src), "--hc", hc,
                            "--ghc-pkg", pkg, "--hsc2hs", hsc2hs,
                            "--way", "normal",
                            "--junit", str(junit),
                            "--summary-file", str(summary),
                            "--only", "T1789_2"])
                self.assertEqual(rc, 0)
            finally:
                (runner.probe_compiler, runner.resolve_timeout_prog,
                 runner.have_fast_bignum,
                 runner.have_gdb_readelf) = old
            dumped = json.loads(summary.read_text(encoding="utf-8"))
            child = dumped["env"]
            self.assertEqual(child["MAKE"], str(fake_make))
            self.assertEqual(child["SHELL"], str(fake_bash))
            self.assertEqual(child["TEST_HC"], hc)
            self.assertEqual(child["GHC_PKG"], pkg)
            self.assertEqual(child["HSC2HS"], hsc2hs)
            self.assertTrue(child["HP2PS_ABS"].endswith(
                "/build/hp2ps/hp2ps"), child["HP2PS_ABS"])
            self.assertTrue(child["HPC"].endswith("/build/hpc/hpc"),
                            child["HPC"])
            self.assertEqual(child["HADDOCK"], "")
            # The probed bits wordsize rides the driver argv end to end.
            self.assertIn("config.wordsize='64'", dumped["argv"])

    def test_ghc_pkg_auto_resolves_oracle_host_bindir(self):
        # Regression (+): no --ghc-pkg/$GHC_PKG needed for oracle-split
        # layouts; the host bindir tool is found without manual flags.
        from unittest import mock
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            hc = root / "bin" / "hc"
            hc.parent.mkdir(parents=True)
            hc.write_text("#!/bin/sh\nexit 0\n", encoding="utf-8")
            pkg = root / "e4-host-ghc" / "bin" / "ghc-pkg"
            pkg.parent.mkdir(parents=True)
            pkg.write_text("#!/bin/sh\nexit 0\n", encoding="utf-8")
            pkg.chmod(0o755)
            with mock.patch.dict(os.environ, {}, clear=False):
                os.environ.pop("GHC_PKG", None)
                self.assertEqual(runner.resolve_ghc_pkg(str(hc), None),
                                 str(pkg))
            # hsc2hs rides the same host bindir fallback.
            host_hsc2hs = root / "e4-host-ghc" / "bin" / "hsc2hs"
            host_hsc2hs.write_text("#!/bin/sh\nexit 0\n", encoding="utf-8")
            host_hsc2hs.chmod(0o755)
            with mock.patch("shutil.which", return_value=None):
                self.assertEqual(
                    runner.resolve_hsc2hs(str(hc), str(pkg), None),
                    str(host_hsc2hs))

    def test_ghc_pkg_wrapper_pins_db_and_passes_through(self):
        # Positive (+): the shim pins --global-package-db first and
        # forwards every other argument verbatim.
        import subprocess
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            tool = root / "ghc-pkg"
            tool.write_text("#!/bin/sh\nprintf '%s\\n' \"$@\"\n",
                            encoding="utf-8")
            tool.chmod(0o755)
            libdir = root / "lib"
            (libdir / "package.conf.d").mkdir(parents=True)
            shim = runner.ghc_pkg_wrapper(str(tool), str(libdir))
            self.assertIn("jvm-ghc-runtests-ghc-pkg-", shim)
            proc = subprocess.run(
                [shim, "field", "ghc-bignum", "exposed-modules"],
                capture_output=True, text=True, timeout=60, check=False)
            self.assertEqual(proc.returncode, 0)
            self.assertEqual(
                proc.stdout.splitlines()[:2],
                ["--global-package-db",
                 str(libdir / "package.conf.d")])
            self.assertEqual(
                proc.stdout.splitlines()[2:],
                ["field", "ghc-bignum", "exposed-modules"])
            # Stable cache: same inputs hit the same shim path.
            self.assertEqual(
                shim, runner.ghc_pkg_wrapper(str(tool), str(libdir)))

    def test_auto_ghc_pkg_db_pinned_in_child_env(self):
        # End to end: auto-resolved oracle ghc-pkg reaches the driver
        # child as the db-pinned shim, both via --config and $GHC_PKG.
        from unittest import mock
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            hc = root / "bin" / "hc"
            hc.parent.mkdir(parents=True)
            hc.write_text("#!/bin/sh\nexit 0\n", encoding="utf-8")
            pkg = root / "e4-host-ghc" / "bin" / "ghc-pkg"
            pkg.parent.mkdir(parents=True)
            pkg.write_text("#!/bin/sh\nexit 0\n", encoding="utf-8")
            pkg.chmod(0o755)
            libdir = root / "lib"
            (libdir / "package.conf.d").mkdir(parents=True)
            src = root / "ghc-src"
            (src / "testsuite" / "driver").mkdir(parents=True)
            (src / "testsuite" / "driver" / "runtests.py").write_text(
                _FAKE_DRIVER, encoding="utf-8")
            (src / "testsuite" / "config").mkdir(parents=True)
            (src / "testsuite" / "config" / "ghc").write_text(
                "# config\n", encoding="utf-8")
            info = _FAKE_INFO_TEMPLATE % ("aarch64-apple-darwin",
                                           "8", "64")
            fake_hc, hc_env = _write_fake_hc(root, info)
            summary = root / "s.txt"
            # Release identity for the Lane 113
            # foreign-testsuite guard (stock 9.14.1, matching the
            # fake_hc --numeric-version below).
            (src / "configure.ac").write_text(
                "AC_INIT([The Glorious Haskell Compilation System], "
                "[9.14.1],\n"
                "        [glasgow-haskell-bugs@haskell.org], [ghc])\n",
                encoding="utf-8")
            old = (runner.probe_compiler, runner.resolve_timeout_prog,
                   runner.have_fast_bignum, runner.have_gdb_readelf)

            def fake_probe(ignored):
                with mock.patch.dict(os.environ, hc_env):
                    facts = old[0](fake_hc)
                facts["libdir"] = str(libdir)
                return facts

            runner.probe_compiler = fake_probe
            runner.resolve_timeout_prog = (
                lambda explicit, ghc_src, top, python: "/tmp/fake-timeout")
            runner.have_fast_bignum = lambda ghc_pkg, libdir: False
            runner.have_gdb_readelf = lambda: (False, False)
            try:
                with mock.patch.dict(os.environ, hc_env):
                    os.environ.pop("GHC_PKG", None)
                    rc = runner.main([
                        "--ghc-src", str(src), "--hc", str(hc),
                        # No --ghc-pkg: exercise auto-resolution.
                        "--way", "normal",
                        "--junit", str(root / "j.xml"),
                        "--summary-file", str(summary),
                        "--only", "T1789_2"])
                self.assertEqual(rc, 0)
            finally:
                (runner.probe_compiler, runner.resolve_timeout_prog,
                 runner.have_fast_bignum,
                 runner.have_gdb_readelf) = old
            dumped = json.loads(summary.read_text(encoding="utf-8"))
            self.assertIn("jvm-ghc-runtests-ghc-pkg-",
                          dumped["env"]["GHC_PKG"])
            self.assertTrue(
                any(a.startswith("ghc_pkg=")
                    and "jvm-ghc-runtests-ghc-pkg-" in a
                    for a in dumped["argv"]),
                dumped["argv"])

    def test_missing_tools_omit_env_exports(self):
        # Negative (-): no stage2, no PATH tools -> no HP2PS_ABS/HPC
        # exports (boilerplate then fails closed instead of skewing).
        from unittest import mock
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            hc = root / "bin" / "hc"
            hc.parent.mkdir(parents=True, exist_ok=True)
            hc.write_text("#!/bin/sh\nexit 0\n", encoding="utf-8")
            pkg = root / "pkgbin" / "ghc-pkg"
            pkg.parent.mkdir(parents=True, exist_ok=True)
            pkg.write_text("#!/bin/sh\nexit 0\n", encoding="utf-8")
            pkg.chmod(0o755)
            src = root / "ghc-src"
            # Release identity for the Lane 113
            # foreign-testsuite guard (stock 9.14.1, matching the
            # fake_hc --numeric-version below).
            src.mkdir(parents=True, exist_ok=True)
            (src / "configure.ac").write_text(
                "AC_INIT([The Glorious Haskell Compilation System], "
                "[9.14.1],\n"
                "        [glasgow-haskell-bugs@haskell.org], [ghc])\n",
                encoding="utf-8")
            (src / "testsuite" / "driver").mkdir(parents=True)
            (src / "testsuite" / "driver" / "runtests.py").write_text(
                _FAKE_DRIVER, encoding="utf-8")
            (src / "testsuite" / "config").mkdir(parents=True)
            (src / "testsuite" / "config" / "ghc").write_text(
                "# config\n", encoding="utf-8")
            info = _FAKE_INFO_TEMPLATE % ("aarch64-apple-darwin",
                                           "8", "64")
            fake_hc, hc_env = _write_fake_hc(root, info)
            summary = root / "s.txt"
            old = (runner.probe_compiler, runner.resolve_timeout_prog,
                   runner.have_fast_bignum, runner.have_gdb_readelf)

            def fake_probe(ignored):
                with mock.patch.dict(os.environ, hc_env):
                    return old[0](fake_hc)

            runner.probe_compiler = fake_probe
            runner.resolve_timeout_prog = (
                lambda explicit, ghc_src, top, python: "/tmp/fake-timeout")
            runner.have_fast_bignum = lambda ghc_pkg, libdir: False
            runner.have_gdb_readelf = lambda: (False, False)
            try:
                with mock.patch("shutil.which", return_value=None):
                    with mock.patch.dict(os.environ, hc_env):
                        os.environ.pop("MAKE", None)
                        os.environ.pop("HP2PS_ABS", None)
                        os.environ.pop("HPC", None)
                        rc = runner.main([
                            "--ghc-src", str(src), "--hc", str(hc),
                            "--ghc-pkg", str(pkg),
                            "--way", "normal",
                            "--junit", str(root / "j.xml"),
                            "--summary-file", str(summary),
                            "--only", "T1789_2"])
                self.assertEqual(rc, 0)
            finally:
                (runner.probe_compiler, runner.resolve_timeout_prog,
                 runner.have_fast_bignum,
                 runner.have_gdb_readelf) = old
            child = json.loads(
                summary.read_text(encoding="utf-8"))["env"]
            self.assertEqual(child["MAKE"], "")
            self.assertEqual(child["HP2PS_ABS"], "")
            self.assertEqual(child["HPC"], "")


if __name__ == "__main__":
    unittest.main()
