#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk ptd. ltd.
"""bkp220: Backpack CLI/effective-session execution gate (astra218 MAJOR).

An allowed .bkp header must not admit an execution-capable effective
session via command-line flags (TH, quasiquotes, CPP, plugins):
the CLI -X selection is deny-by-default positive, and the parsed
effective DynFlags are re-validated before plugins/doBackpack.
Live negatives use the inert pristine bkpreex10 recipe (no splice
code is ever written or run) and assert refusal with no objects
and no sentinel side-effect file.
"""
from __future__ import annotations
import os, subprocess, sys, tempfile, unittest
from pathlib import Path
ROOT = Path(__file__).resolve().parents[2]; sys.path.insert(0, str(ROOT / "scripts"))
import ghc_testsuite_compiler_adapter as adapter  # noqa: E402
import unified_testsuite_argv as argv_mod  # noqa: E402
ALWAYS = ["-dcore-lint", "-dstg-lint", "-dcmm-lint", "-fno-dump-with-ways", "-no-user-package-db", "-rtsopts", "-fno-warn-missed-specialisations", "-fshow-warning-groups", "-fdiagnostics-color=never", "-fno-diagnostics-show-caret", "-fprint-error-index-links=never", "-Werror=compat", "-dno-debug-output"]
def tc_shape(stem):
    return ["--backpack", stem + ".bkp", "-O0"] + ALWAYS + ["-fno-code", "-fwrite-interface", "-outputdir", stem + ".out"]
def live_paths():
    root = Path(os.environ.get("GHC_SRC", "")) / "testsuite/tests/backpack/reexport"
    return os.getenv("GHC_JVM_EXE_GHC", ""), os.getenv("GHC_JVM_PRODUCTION_BOOT_JAR", ""), root
def ns_src():
    return (ROOT / "native-hs/ghcd/GHC/Driver/NativeSession.hs").read_text()
def main_src():
    return (ROOT / "native-hs/ghcd/GhcdMain.hs").read_text()
class Bkp220UnitTest(unittest.TestCase):
    def test_regression_effective_gate_before_plugins_and_dobackpack(self):
        # Failing-first on pre-fix code: no CLI/effective gate existed.
        seg = ns_src().split("backpackSession ::", 1)[1]
        self.assertLess(seg.index("backpackEffectiveDefects df0 df3"),
                        seg.index("initializeSessionPlugins"))
        self.assertLess(seg.index("backpackEffectiveDefects df0 df3"),
                        seg.index("doBackpack [recipe]"))
        self.assertIn("parseDynamicFilePragma (hsc_logger env0) dfForced srcOpts", seg)
        self.assertLess(seg.index("backpackEffectiveDefects df0 dfEff"),
                        seg.index("initializeSessionPlugins"))
        self.assertIn("backpackPragmaOptionsAllowed (map unLoc srcOpts)", seg)
    def test_positive_cli_selection_and_other_doors_preserved(self):
        src = ns_src()
        self.assertIn("nativeBackpackTypecheck, backpackCliExtensionFlag", src)
        self.assertIn('a `elem` backpackAllowedPragmaOptions = True', src)
        self.assertIn("LangExt.ConstraintKinds", src)
        self.assertIn("languageExtensions (Just Haskell2010)", src)
        block = src.split("backpackAllowedPragmaOptions =\n", 1)[1].split("]", 1)[0]
        self.assertIn('"-XConstraintKinds"', block)
        gh = main_src()
        self.assertIn("backpackFrontendFlag a = go rest", gh)
        self.assertIn('"-X" `isPrefixOf` a = backpackCliExtensionFlag a', gh)
        # Broad frontendFlag vocabulary preserved for all other doors.
        self.assertIn('("-X" `isPrefixOf` a && length a > 2)', gh)
    def test_negative_execution_surface_not_admitted(self):
        src = ns_src()
        denied = src.split("backpackDeniedExtensionNames =\n", 1)[1].split("]", 1)[0]
        for name in ('"TemplateHaskell"', '"QuasiQuotes"', '"Cpp"', '"CApiFFI"', '"MagicHash"'):
            with self.subTest(name=name):
                self.assertIn(name, denied)  # negation-only, never positive
        gate = src.split("backpackEffectiveDefects ::", 1)[1].split("backpackSession ::", 1)[0]
        for needle in ("pluginModNames df", "externalPluginSpecs df", "Opt_Pp",
                       "toolSettings_opt_P", "toolSettings_pgm_F", "extensionFlags df"):
            with self.subTest(needle=needle):
                self.assertIn(needle, gate)
        gh = main_src()
        self.assertIn('a == "-cpp" = False', gh.split("backpackFrontendFlag ::", 1)[1][:400])
@unittest.skipUnless(all(live_paths()) and Path(live_paths()[0]).exists()
                     and Path(live_paths()[1]).is_file()
                     and Path(live_paths()[2], "bkpreex10.bkp").is_file(),
                     "requires installed ghc, its boot archive and the upstream Backpack fixture")
class Bkp220LiveTest(unittest.TestCase):
    def production(self):
        return argv_mod.production_argv(
            adapter.compile_arguments(tc_shape("bkpreex10"), backpack_typecheck_lane=True),
            Path(live_paths()[1]))
    def run_live(self, extra=(), rsp_text=None, header=""):
        with tempfile.TemporaryDirectory(prefix="bkp220-live-") as td:
            Path(td, "bkpreex10.bkp").write_text(
                header + Path(live_paths()[2], "bkpreex10.bkp").read_text())
            cli = list(extra)
            if rsp_text is not None:
                Path(td, "cli.rsp").write_text(rsp_text)
                cli.append("@cli.rsp")
            cmd = [live_paths()[0], *self.production(), *cli]
            if sys.platform == "darwin":
                policy = ('(version 1)(allow default)(deny network*)(deny file-write*)'
                          f'(allow file-write* (subpath "{Path(td).resolve()}") (literal "/dev/null"))')
                cmd = ["/usr/bin/sandbox-exec", "-p", policy, *cmd]
            r = subprocess.run(cmd, cwd=td, env=dict(os.environ, TMPDIR=td),
                               capture_output=True, text=True, timeout=300)
            return r, [str(p) for p in Path(td).rglob("*.o")], Path(td, "executed").exists()
    def test_live_regression_allowed_header_exact(self):
        r, objects, executed = self.run_live()
        self.assertEqual(r.returncode, 0, r.stderr + r.stdout)
        self.assertEqual(r.stdout, Path(live_paths()[2], "bkpreex10.stderr").read_text())
        self.assertEqual((objects, executed), ([], False))
    def test_live_positive_cli_allowlisted_extension(self):
        r, objects, executed = self.run_live(extra=["-XConstraintKinds"])
        self.assertEqual(r.returncode, 0, r.stderr + r.stdout)
        self.assertEqual((objects, executed), ([], False))
    def test_live_regression_type_families_implies_two_extensions(self):
        r, objects, executed = self.run_live(header="{-# LANGUAGE TypeFamilies #-}\n")
        self.assertEqual(r.returncode, 0, r.stderr + r.stdout)
        self.assertEqual(r.stdout, Path(live_paths()[2], "bkpreex10.stderr").read_text())
        self.assertEqual((objects, executed), ([], False))

    def test_live_positive_implied_syntax_on_cli(self):
        r, objects, executed = self.run_live(extra=[
            "-XGADTs", "-XTypeOperators", "-XDuplicateRecordFields"])
        self.assertEqual(r.returncode, 0, r.stderr + r.stdout)
        self.assertEqual((objects, executed), ([], False))

    def test_live_negative_implied_syntax_never_grants_execution(self):
        r, objects, executed = self.run_live(
            header="{-# LANGUAGE TypeFamilies, TemplateHaskell #-}\n")
        self.assertNotEqual(r.returncode, 0)
        self.assertIn("refus", (r.stderr + r.stdout).lower())
        self.assertEqual((objects, executed), ([], False))

    def test_live_negative_cli_execution_flags_refuse_inert(self):
        # Allowed header (pristine ConstraintKinds) + execution-capable
        # CLI flag: refuse before running anything. Recipe stays inert.
        cases = {
            "cli_template_haskell": (["-XTemplateHaskell"], None),
            "cli_quasiquotes": (["-XQuasiQuotes"], None),
            "cli_xcpp": (["-XCPP"], None),
            "cli_cpp": (["-cpp"], None),
            "cli_plugin": (["-fplugin=Foo"], None),
            "response_file_template_haskell": ([], "-XTemplateHaskell\n"),
        }
        for name, (extra, rsp) in cases.items():
            with self.subTest(name=name):
                r, objects, executed = self.run_live(extra=extra, rsp_text=rsp)
                out = r.stderr + r.stdout
                self.assertNotEqual(r.returncode, 0, out)
                self.assertTrue("unsupported flag" in out or "execution-capable" in out, out)
                self.assertEqual((objects, executed), ([], False))
if __name__ == "__main__":
    unittest.main()
