#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Phase 27 upstream GHC testsuite campaign gates.

Validates the campaign script, the warm-JVM batch driver source, the exact
563-declaration denominator against the live upstream all.T files, and the
committed reports (via ``scripts/run_upstream_testsuite_campaign.py
--check``) without re-running the 563 tests.
"""
from __future__ import annotations

import contextlib
import importlib.util
import io
import json
import os
import shutil
import stat
import subprocess
import sys
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
SCRIPT = ROOT / "scripts" / "run_upstream_testsuite_campaign.py"
DRIVER = ROOT / "jvm" / "compiler" / "test" / "ghcjvm" / "compiler" / \
    "UpstreamTestsuiteBatchDriver.java"
MAIN = ROOT / "jvm" / "compiler" / "src" / "ghcjvm" / "compiler" / "Main.java"

TESTSUITE_ROOT = Path(
    os.environ.get("GHC_TESTSUITE_ROOT")
    or (
        str(Path(os.environ["GHC_PINNED_SRC"]) / "testsuite" / "tests")
        if os.environ.get("GHC_PINNED_SRC")
        else "/nix/store/vxm9dwf6isypzsjrn16fyhh8gr19y17h-source/testsuite/tests"
    )
)


def load_script():
    spec = importlib.util.spec_from_file_location(
        "run_upstream_testsuite_campaign", SCRIPT)
    module = importlib.util.module_from_spec(spec)
    assert spec.loader is not None
    spec.loader.exec_module(module)
    return module


C = load_script()


class CampaignFilesTest(unittest.TestCase):
    def test_script_present_executable_spdx(self):
        self.assertTrue(SCRIPT.is_file(), SCRIPT)
        mode = SCRIPT.stat().st_mode
        self.assertTrue(mode & stat.S_IXUSR, "campaign script is executable")
        head = SCRIPT.read_text(encoding="utf-8").splitlines()[:2]
        self.assertTrue(head[0].startswith("#!"),
                        "campaign script has a shebang line")
        self.assertIn("SPDX-License-Identifier: Apache-2.0", "\n".join(head))

    def test_driver_present_in_package(self):
        self.assertTrue(DRIVER.is_file(), DRIVER)
        text = DRIVER.read_text(encoding="utf-8")
        self.assertIn("SPDX-License-Identifier: Apache-2.0", text)
        self.assertIn("package ghcjvm.compiler;", text)
        for needle in ("frozenBootProgram", "forFrozenProgram",
                       "compileModule", "sharedBootEntries",
                       "UpstreamTestsuiteBatchDriver", '"event"', '"ready"',
                       "writeFastJar", "Deflater.BEST_SPEED"):
            self.assertIn(needle, text, needle)
        for needle in ("installPrefix", "GHC_JVM_HOME",
                       "GHC_JVM_INSTALL_PREFIX", "Main.agree",
                       "testPaths", "TOO_DEEP: StackOverflowError"):
            self.assertIn(needle, text, needle)
        self.assertNotIn("/private/tmp/jvm-ghc-install", text)
        self.assertNotIn("moduleFileStem", text)

    def test_main_compile_module_visible_to_driver(self):
        text = MAIN.read_text(encoding="utf-8")
        self.assertRegex(
            text,
            r"(?m)^  static Map<String, byte\[\]> compileModule\(",
            "Main.compileModule must be package-visible (no private) "
            "so the same-package batch driver can call it",
        )


class DenominatorTest(unittest.TestCase):
    EXPECTED = {
        "codeGen/should_run": 175,
        "primops/should_run": 53,
        "numeric/should_run": 69,
        "concurrent/should_run": 102,
        "ffi/should_run": 74,
        "simplCore/should_run": 90,
    }
    LIVE = {
        "codeGen/should_run": 174,
        "primops/should_run": 53,
        "numeric/should_run": 69,
        "concurrent/should_run": 102,
        "ffi/should_run": 74,
        "simplCore/should_run": 90,
    }

    def test_denominator_against_live_all_t(self):
        total = 0
        for suite, want in self.EXPECTED.items():
            text = (TESTSUITE_ROOT / suite / "all.T").read_text(
                encoding="utf-8")
            got = C.count_declarations(text)
            self.assertEqual(got, want, f"{suite} denominator")
            total += got
        self.assertEqual(total, 563)
        self.assertEqual(C.TOTAL_DECLARATIONS, 563)

    def test_live_parse_counts(self):
        for suite, want in self.LIVE.items():
            text = (TESTSUITE_ROOT / suite / "all.T").read_text(
                encoding="utf-8")
            decls = C.parse_all_t(text)
            self.assertEqual(len(decls), want, f"{suite} live count")


class ClassifyTest(unittest.TestCase):
    def setUp(self):
        self.tmp = tempfile.TemporaryDirectory(prefix="campaign-test-")
        self.addCleanup(self.tmp.cleanup)
        self.suite_dir = Path(self.tmp.name)
        (self.suite_dir / "ok.hs").write_text("main = print 1\n")

    def classify(self, name, setup, action, args, files=(),
                   suite_opts=""):
        for f in files:
            (self.suite_dir / f).write_text("main = print 1\n")
        decl = C.Decl(name, setup, action, args)
        return C.classify_pre("s", self.suite_dir, decl, {}, {name},
                              opsys="darwin", arch="aarch64", wordsize=64,
                              suite_opts=suite_opts)

    def test_normal_runs(self):
        kind, category, info = self.classify("ok", "normal",
                                             "compile_and_run", "['']")
        self.assertEqual((kind, category), ("run", ""))
        self.assertEqual(info["expected_exit"], 0)

    def test_exit_code_and_ignore_stdout(self):
        kind, _, info = self.classify(
            "ok", "[exit_code(3), ignore_stdout]", "compile_and_run", "['']")
        self.assertEqual(kind, "run")
        self.assertEqual(info["expected_exit"], 3)
        self.assertTrue(info["ignore_stdout"])

    def test_non_run_action_is_foreign(self):
        kind, category, _ = self.classify("ok", "normal", "makefile_test",
                                          "['']")
        self.assertEqual((kind, category),
                         ("skip", "SKIPPED:FOREIGN_C_OR_CMM_BUILD"))

    def test_c_companion_is_foreign(self):
        kind, category, info = self.classify(
            "ok", "[req_c]", "compile_and_run", "['ok_c.c']")
        self.assertEqual((kind, category),
                         ("skip", "SKIPPED:FOREIGN_C_OR_CMM_BUILD"))
        self.assertIn("foreign-build", info["reason"])

    def test_unless_wordsize64_does_not_skip_on_64bit(self):
        kind, _, _ = self.classify(
            "Word2Float64", "unless(wordsize(64), skip)",
            "compile_and_run", "['']", files=("Word2Float64.hs",))
        self.assertEqual(kind, "run")

    def test_unless_aarch64_does_not_skip_on_aarch64(self):
        kind, _, _ = self.classify(
            "aarch64-sxtw-run", "[unless(arch('aarch64'), skip)]",
            "compile_and_run", "['-O']",
            files=("aarch64-sxtw-run.hs",))
        self.assertEqual(kind, "run")

    def test_callconv_asm_is_foreign(self):
        kind, category, info = self.classify(
            "CallConv",
            "[when(unregisterised(), skip), "
            "unless(arch('x86_64') or arch('aarch64'), skip), "
            "when(arch('x86_64'), extra_hc_opts('CallConv_x86_64.s')), "
            "when(arch('aarch64'), extra_hc_opts('CallConv_aarch64.s'))]",
            "compile_and_run", "['']")
        self.assertEqual((kind, category),
                         ("skip", "SKIPPED:FOREIGN_C_OR_CMM_BUILD"))
        self.assertIn("foreign-build", info["reason"])

    def test_cmm_switch_req_cmm_is_foreign(self):
        kind, category, info = self.classify(
            "CmmSwitchTest64", "[unless(wordsize(64), skip), req_cmm]",
            "compile_and_run", "['']")
        self.assertEqual((kind, category),
                         ("skip", "SKIPPED:FOREIGN_C_OR_CMM_BUILD"))
        self.assertIn("foreign-build", info["reason"])

    def test_only_prof_ways_excludes_normal(self):
        kind, category, _ = self.classify(
            "ok", "[only_ways(['profasm'])]", "compile_and_run", "['']")
        self.assertEqual((kind, category),
                         ("skip",
                          "SKIPPED:HARNESS_CONDITION_OR_MULTI_FILE"))

    def test_only_threaded_ways_excludes_normal(self):
        kind, category, _ = self.classify(
            "ok", "[only_ways(['ghci','threaded1','threaded2'])]",
            "compile_and_run", "['']")
        self.assertEqual(category,
                         "SKIPPED:HARNESS_CONDITION_OR_MULTI_FILE")

    def test_req_th_excluded(self):
        kind, category, _ = self.classify("ok", "[req_th]",
                                          "compile_and_run", "['']")
        self.assertEqual(category, "SKIPPED:HARNESS_CONDITION_OR_MULTI_FILE")

    def test_non_boot_package(self):
        kind, category, info = self.classify(
            "ok", "normal", "compile_and_run", "['-package containers']")
        self.assertEqual((kind, category),
                         ("skip", "SKIPPED:NON_BOOT_PACKAGE"))
        self.assertIn("containers", info["reason"])

    def test_missing_source(self):
        kind, category, _ = self.classify("ghost", "normal",
                                           "compile_and_run", "['']")
        self.assertEqual(category, "SKIPPED:HARNESS_CONDITION_OR_MULTI_FILE")

    def test_wasm_guard_does_not_skip_darwin(self):
        kind, _, _ = self.classify("ok", "[when(arch('wasm32'), skip)]",
                                   "compile_and_run", "['']")
        self.assertEqual(kind, "run")

    def test_darwin_guard_skips(self):
        kind, category, _ = self.classify(
            "ok", "[when(opsys('darwin'), skip)]",
            "compile_and_run", "['']")
        self.assertEqual(category, "SKIPPED:HARNESS_CONDITION_OR_MULTI_FILE")

    def test_explicit_skip(self):
        kind, category, _ = self.classify("ok", "skip", "compile_and_run",
                                          "['']")
        self.assertEqual(category, "SKIPPED:HARNESS_CONDITION_OR_MULTI_FILE")

    def test_multimod_top_module(self):
        kind, _, info = self.classify("T1", "normal",
                                      "multimod_compile_and_run",
                                      "['T1', '']", files=("T1.hs", "T1a.hs"))
        self.assertEqual(kind, "run")
        self.assertEqual(info["top_module"], "T1")

    def test_omit_concurrent_ways_does_not_skip_normal(self):
        kind, category, _ = self.classify(
            "conc071", "[omit_ways(concurrent_ways)]",
            "compile_and_run", "['']", files=("conc071.hs",))
        self.assertEqual((kind, category), ("run", ""))

    def test_only_concurrent_ways_still_skips(self):
        kind, category, _ = self.classify(
            "conc072", "only_ways(concurrent_ways)",
            "compile_and_run", "['']", files=("conc072.hs",))
        self.assertEqual(category, "SKIPPED:HARNESS_CONDITION_OR_MULTI_FILE")

    def test_only_optasm_runs_with_dash_o(self):
        kind, _, info = self.classify(
            "simplrun001", "normal", "compile_and_run", "['']",
            files=("simplrun001.hs",))
        self.assertEqual(kind, "run")
        self.assertEqual(info["flags"], [""])
        kind, _, info = self.classify(
            "simplrun001", "normal", "compile_and_run", "['']",
            files=("simplrun001.hs",),
            suite_opts="setTestOpts(f)\ndef f( name, opts ):\n"
            "  opts.only_ways = ['optasm']\n")
        self.assertEqual(kind, "run")
        self.assertEqual(info["flags"][0], "-O")

    def test_only_optasm_keeps_explicit_opt(self):
        _, _, info = self.classify(
            "simplrun001", "normal", "compile_and_run", "['-O2']",
            files=("simplrun001.hs",),
            suite_opts="only_ways(['optasm'])")
        self.assertEqual(info["flags"], ["-O2"])

    def test_wasm_guarded_exit_code_and_stderr_ignored_on_darwin(self):
        kind, _, info = self.classify(
            "w", "[when(arch('wasm32'), [ignore_stderr, exit_code(1)])]",
            "compile_and_run", "['']", files=("w.hs",))
        self.assertEqual(kind, "run")
        self.assertEqual(info["expected_exit"], 0)
        self.assertFalse(info["ignore_stderr"])
        self.assertFalse(info["ignore_stdout"])

    def test_extra_files_parsed_and_staged(self):
        kind, _, info = self.classify(
            "e", "[extra_files(['e.dat'])]", "compile_and_run", "['']",
            files=("e.hs",))
        self.assertEqual(kind, "run")
        self.assertEqual(info["extra_files"], ["e.dat"])
        (self.suite_dir / "e.dat").write_text("data\n")
        (self.suite_dir / "staging-e").mkdir(exist_ok=True)
        staged = C.stage_sources(
            self.suite_dir, C.Decl("e", "[extra_files(['e.dat'])]",
                                   "compile_and_run", "['']"),
            info, {"e"}, self.suite_dir / "staging-e")
        self.assertIn("e.dat", [p.name for p in staged])

    def test_helper_sibling_staged_for_single_module(self):
        kind, _, info = self.classify("T3972", "normal", "compile_and_run",
                                      "['']", files=("T3972.hs", "T3972A.hs"))
        self.assertEqual(kind, "run")
        out = Path(self.suite_dir) / "staging-h"
        out.mkdir(exist_ok=True)
        staged = C.stage_sources(
            self.suite_dir,
            C.Decl("T3972", "normal", "compile_and_run", "['']"),
            info, {"T3972"}, out)
        self.assertEqual({"T3972.hs", "T3972A.hs"},
                         {p.name for p in staged})

    def test_suite_default_opts_empty_without_settestopts(self):
        self.assertEqual(C.suite_default_opts("test('a', normal, f, [''])\n"),
                         "")

    def test_suite_default_opts_captures_optasm_function(self):
        text = ("# Only compile with optimisation\n"
                "def f( name, opts ):\n"
                "  opts.only_ways = ['optasm']\n\nsetTestOpts(f)\n")
        self.assertIn("optasm", C.suite_default_opts(text))


class OracleTest(unittest.TestCase):
    def test_crlf_and_trailing_newline(self):
        self.assertTrue(C.outputs_match(C.normalize_output(b"a\r\n"), "a\n"))
        self.assertTrue(C.outputs_match("a\n", "a"))
        self.assertFalse(C.outputs_match("a\n", "b\n"))

    def test_missing_module_maps_to_non_boot(self):
        verdict, reason = C.frontend_failure_verdict(
            "error: Could not find module `Data.Map'\n")
        self.assertEqual(verdict, "SKIPPED:NON_BOOT_PACKAGE")
        self.assertIn("Data.Map", reason)

    def test_generic_frontend_failure(self):
        verdict, _ = C.frontend_failure_verdict("ghc-jvm-frontend: boom\n")
        self.assertEqual(verdict, "FAIL:FRONTEND")

    def test_unicode_quoted_module_maps_to_non_boot(self):
        verdict, reason = C.frontend_failure_verdict(
            "Main.hs:5:1: error: Could not find module ‘Data.Map’\n")
        self.assertEqual(verdict, "SKIPPED:NON_BOOT_PACKAGE")
        self.assertEqual(reason, "module=Data.Map")

    def test_first_error_line_wins_over_gutter(self):
        verdict, reason = C.frontend_failure_verdict(
            "Main.hs:5:1: error: variable not in scope\n"
            "  |\n5 | foo bar\n  | ^^^^^\n")
        self.assertEqual(verdict, "FAIL:FRONTEND")
        self.assertIn("variable not in scope", reason)


class ExpectedOutputTest(unittest.TestCase):
    def setUp(self):
        self.tmp = tempfile.TemporaryDirectory(prefix="oracle-test-")
        self.addCleanup(self.tmp.cleanup)
        self.suite_dir = Path(self.tmp.name)

    def test_platform_candidate_order(self):
        (self.suite_dir / "t.stdout").write_text("base\n")
        (self.suite_dir / "t.stdout-ws-64").write_text("ws64\n")
        (self.suite_dir / "t.stdout.darwin").write_text("dot\n")
        (self.suite_dir / "t.stdout-darwin").write_text("dash\n")
        (self.suite_dir / "t.stdout-aarch64-darwin").write_text("arch\n")
        text, oracle = C.expected_output(self.suite_dir, "t", "stdout")
        self.assertEqual((text, oracle),
                         ("arch\n", "t.stdout-aarch64-darwin"))
        (self.suite_dir / "t.stdout-aarch64-darwin").unlink()
        text, oracle = C.expected_output(self.suite_dir, "t", "stdout")
        self.assertEqual(oracle, "t.stdout-darwin")
        (self.suite_dir / "t.stdout-darwin").unlink()
        text, oracle = C.expected_output(self.suite_dir, "t", "stdout")
        self.assertEqual(oracle, "t.stdout.darwin")
        (self.suite_dir / "t.stdout.darwin").unlink()
        text, oracle = C.expected_output(self.suite_dir, "t", "stdout")
        self.assertEqual(oracle, "t.stdout-ws-64")

    def test_stderr_ghc_fallback_and_empty(self):
        text, oracle = C.expected_output(self.suite_dir, "nope", "stderr")
        self.assertEqual((text, oracle), ("", None))
        (self.suite_dir / "nope.ghc.stderr").write_text("ghc\n")
        text, oracle = C.expected_output(self.suite_dir, "nope", "stderr")
        self.assertEqual(oracle, "nope.ghc.stderr")
        (self.suite_dir / "nope.stderr").write_text("plain\n")
        text, oracle = C.expected_output(self.suite_dir, "nope", "stderr")
        self.assertEqual(oracle, "nope.stderr")


class RerunAffectedSelectionTest(unittest.TestCase):
    def test_simplcore_always_selected(self):
        self.assertTrue(C._select_affected(
            "simplCore/should_run", Path("."), C.Decl("x", "", "", ""),
            "run", "", {}, {"verdict": "PASS"}))

    def test_failed_verdicts_selected(self):
        for verdict in ("FAIL:FRONTEND", "FAIL:ADMISSION",
                        "FAIL:OUTPUT_MISMATCH"):
            self.assertTrue(C._select_affected(
                "numeric/should_run", Path("."), C.Decl("x", "", "", ""),
                "run", "", {"flags": [], "extra_files": [],
                            "expected_exit": 0},
                {"verdict": verdict, "expected_exit": 0}))

    def test_unchanged_pass_not_selected(self):
        self.assertFalse(C._select_affected(
            "numeric/should_run", Path("."), C.Decl("x", "", "", ""),
            "run", "", {"flags": [""], "extra_files": [],
                        "expected_exit": 0},
            {"verdict": "PASS", "expected_exit": 0}))

    def test_newly_runnable_skip_selected(self):
        self.assertTrue(C._select_affected(
            "concurrent/should_run", Path("."), C.Decl("x", "", "", ""),
            "run", "", {"flags": [""], "extra_files": [],
                        "expected_exit": 0},
            {"verdict": "SKIPPED:HARNESS_CONDITION_OR_MULTI_FILE",
             "expected_exit": 0}))

    def test_expected_exit_change_selected(self):
        self.assertFalse(C._select_affected(
            "ffi/should_run", Path("."), C.Decl("x", "", "", ""),
            "run", "", {"flags": [""], "extra_files": [],
                        "expected_exit": 0},
            {"verdict": "PASS", "expected_exit": 0}))
        self.assertTrue(C._select_affected(
            "ffi/should_run", Path("."), C.Decl("x", "", "", ""),
            "run", "", {"flags": [""], "extra_files": [],
                        "expected_exit": 1},
            {"verdict": "FAIL:RUNTIME", "expected_exit": 0}))


class RerunTimeoutsTest(unittest.TestCase):
    def test_new_timeout_contract(self):
        self.assertEqual(C.FRONTEND_TIMEOUT, 25)
        self.assertEqual(C.RUNTIME_TIMEOUT, 25)
        self.assertEqual(C.MAX_WORKERS, 3)

    def test_timeout_selector(self):
        self.assertTrue(C._is_timeout_record(
            {"actual_exit": 124, "detail": "runtime timeout after 25s"}))
        self.assertTrue(C._is_timeout_record(
            {"actual_exit": None,
             "detail": "frontend timeout after 25s: expired"}))
        self.assertFalse(C._is_timeout_record(
            {"actual_exit": 0, "detail": "exit 0"}))
        self.assertFalse(C._is_timeout_record(
            {"actual_exit": 3,
             "detail": "link refused: ghc-jvm: link refused: boom"}))

    def test_single_rts_attempt(self):
        text = SCRIPT.read_text(encoding="utf-8")
        self.assertNotIn("retried once", text)


class CheckGateTest(unittest.TestCase):
    def test_check_passes(self):
        proc = subprocess.run(
            [sys.executable, str(SCRIPT), "--check"],
            cwd=str(ROOT), capture_output=True, text=True, timeout=300)
        self.assertEqual(proc.returncode, 0,
                         f"--check failed:\n{proc.stdout}\n{proc.stderr}")


class CheckEnforcementTest(unittest.TestCase):
    def _patched_report_paths(self, report):
        tmp = tempfile.TemporaryDirectory(prefix="check-enforce-")
        self.addCleanup(tmp.cleanup)
        json_path = Path(tmp.name) / "campaign.json"
        md_path = Path(tmp.name) / "CAMPAIGN.md"
        report.setdefault("environment", dict(C.ENVIRONMENT))
        report.setdefault("compatibility_profile", dict(C.ENVIRONMENT))
        json_path.write_text(json.dumps(report, indent=2, sort_keys=True),
                             encoding="utf-8")
        md_path.write_text(C.render_markdown(report), encoding="utf-8")
        old_json, old_md = C.JSON_PATH, C.MD_PATH
        C.JSON_PATH, C.MD_PATH = json_path, md_path
        self.addCleanup(setattr, C, "JSON_PATH", old_json)
        self.addCleanup(setattr, C, "MD_PATH", old_md)
        return json_path, md_path

    def _live(self):
        return (TESTSUITE_ROOT.is_dir()
                and (TESTSUITE_ROOT / "codeGen/should_run/all.T").is_file()
                and C.JSON_PATH.is_file())

    def test_missing_testsuite_root_fails_closed(self):
        tmp = tempfile.TemporaryDirectory(prefix="check-offline-")
        self.addCleanup(tmp.cleanup)
        json_path = Path(tmp.name) / "campaign.json"
        md_path = Path(tmp.name) / "CAMPAIGN.md"
        report = {
            "schema": C.SCHEMA,
            "generator": "scripts/run_upstream_testsuite_campaign.py",
            "environment": dict(C.ENVIRONMENT),
            "compatibility_profile": dict(C.ENVIRONMENT),
        }
        json_path.write_text(json.dumps(report), encoding="utf-8")
        md_path.write_text("placeholder", encoding="utf-8")
        old_json, old_md = C.JSON_PATH, C.MD_PATH
        C.JSON_PATH, C.MD_PATH = json_path, md_path
        self.addCleanup(setattr, C, "JSON_PATH", old_json)
        self.addCleanup(setattr, C, "MD_PATH", old_md)
        with contextlib.redirect_stdout(io.StringIO()):
            rc = C.check_reports(Path(tmp.name) / "does-not-exist")
        self.assertEqual(rc, 1)

    def test_misclassified_verdict_fails_check(self):
        if not self._live():
            self.skipTest("needs live testsuite root and committed report")
        report = json.loads(C.JSON_PATH.read_text(encoding="utf-8"))
        suite = "concurrent/should_run"
        text = (TESTSUITE_ROOT / suite / "all.T").read_text(encoding="utf-8")
        decls = C.parse_all_t(text)
        assigns = C.way_assignments(text)
        suite_opts = C.suite_default_opts(text)
        all_names = {d.name for d in decls}
        stored = {r.get("test"): r
                  for r in (report.get("per_suite") or {}).get(suite, {})
                  .get("results") or []}
        target = None
        for decl in decls:
            kind, _, _ = C.classify_pre(
                suite, TESTSUITE_ROOT / suite, decl, assigns, all_names,
                suite_opts=suite_opts)
            rec = stored.get(decl.name)
            if (kind == "run" and rec is not None
                    and not str(rec.get("verdict", "")).startswith("SKIPPED")):
                target = decl.name
                break
        if target is None:
            self.skipTest("no runnable stored test to flip")
        old_verdict = stored[target].get("verdict")
        for r in report["per_suite"][suite]["results"]:
            if r.get("test") == target:
                r["verdict"] = "SKIPPED:HARNESS_CONDITION_OR_MULTI_FILE"
        # Keep every recount consistent so that only the fresh
        # classify_pre enforcement can fail the check.
        per = report["per_suite"][suite]
        summary = report["summary"]
        if old_verdict == "PASS":
            per["pass"] -= 1
            summary["pass"] -= 1
        else:
            per["fail"] -= 1
            summary["fail_total"] -= 1
            fbv = summary["fail_by_verdict"]
            fbv[old_verdict] -= 1
            if fbv[old_verdict] <= 0:
                del fbv[old_verdict]
        per["skipped"] += 1
        summary["skipped_total"] += 1
        sbv = summary["skipped_by_verdict"]
        sbv["SKIPPED:HARNESS_CONDITION_OR_MULTI_FILE"] = (
            sbv.get("SKIPPED:HARNESS_CONDITION_OR_MULTI_FILE", 0) + 1)
        self._patched_report_paths(report)
        with contextlib.redirect_stdout(io.StringIO()):
            rc = C.check_reports(TESTSUITE_ROOT)
        self.assertEqual(rc, 1)

    def test_missing_commented_t7319_fails_check(self):
        if not self._live():
            self.skipTest("needs live testsuite root and committed report")
        report = json.loads(C.JSON_PATH.read_text(encoding="utf-8"))
        tmp = tempfile.TemporaryDirectory(prefix="check-t7319-")
        self.addCleanup(tmp.cleanup)
        fake_root = Path(tmp.name)
        for suite in C.SUITES:
            dest = fake_root / suite
            dest.mkdir(parents=True)
            shutil.copy2(TESTSUITE_ROOT / suite / "all.T", dest / "all.T")
            os.chmod(dest / "all.T", 0o644)
        codegen = fake_root / "codeGen/should_run/all.T"
        text = codegen.read_text(encoding="utf-8")
        self.assertIn("#test('T7319'", text)
        codegen.write_text(text.replace("#test('T7319'", "#test('T7319x'",
                                        1),
                           encoding="utf-8")
        self._patched_report_paths(report)
        buf = io.StringIO()
        with contextlib.redirect_stdout(buf):
            rc = C.check_reports(fake_root)
        self.assertEqual(rc, 1)
        self.assertIn("T7319", buf.getvalue())


if __name__ == "__main__":
    unittest.main()
