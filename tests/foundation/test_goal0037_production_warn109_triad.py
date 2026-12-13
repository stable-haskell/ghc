#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Goal 0037 production warning triad (warn109): adapter warning flags.

Regression: ``production_argv`` refused ``-Wall``/``-Werror``/
``-W<name>``/``-fwarn-<name>`` spellings that
``ghc_testsuite_compiler_adapter`` forwards, failing testsuite rows
before compilation.  Positive (+): pinned groups, named polarities,
``-Werror=``/``-Wno-error=``/``-Wwarn=`` payloads, ``x-``/
``deprecations`` custom categories and ``-fwarn-``/``-fno-warn-``
controls are preserved verbatim in compile-only and link modes, and
the source chain really applies them: GhcdMain ``frontendFlag``
admits them into ``ccFrontendFlags``, forwarded to the pinned
session's ``parseDynamicFlags``.  Negative (-): tool injection
(``-Wl,...``), unknown names (``-Wfoo``), empty/bogus payloads and
malformed controls fail closed at both gates, never silently
ignored.  Behavioural via public ``production_argv`` plus the real
installed compiler for warning-visible / ``-Werror`` cases."""
from __future__ import annotations
import os, sys, tempfile, unittest
from pathlib import Path
from tests.foundation.test_goal0037_production_installedcold78_triad import InstalledCompilerFixture
ROOT = Path(__file__).resolve().parents[2]; sys.path.insert(0, str(ROOT / "scripts"))
import unified_testsuite_argv as argv_mod  # noqa: E402
PREFIX = ["--make", "--target=jvm", "--rts-abi=production", "--boot-jar"]
GOOD = ["-Wall", "-Werror", "-W", "-Wcompat", "-Wno-all", "-Wno-extra",
        "-Wunused-imports", "-Wno-unused-imports", "-Wmissing-methods",
        "-Werror=missing-methods", "-Wno-error=compat-unqualified-imports",
        "-Werror=compat", "-Wwarn=extra", "-Wno-error=all",
        "-Wx-custom", "-Wno-x-custom", "-Wdeprecations",
        "-Werror=x-custom", "-fwarn-unused-imports",
        "-fno-warn-name-shadowing", "-fwarn-tabs"]

class ProductionWarn109Test(unittest.TestCase):
    def setUp(self):
        tmp = tempfile.TemporaryDirectory(prefix="warn109-")
        self.addCleanup(tmp.cleanup)
        self.dir = Path(tmp.name)
        self.boot = self.dir / "boot.jar"; self.boot.write_bytes(b"jar")
        self.old_cwd = Path.cwd(); self.addCleanup(os.chdir, self.old_cwd)
        os.chdir(self.dir)
        (self.dir / "Main.hs").write_text(
            "module Main where\nmain :: IO ()\nmain = pure ()\n")
    def translate(self, args):
        return argv_mod.production_argv(list(args), self.boot)

    def test_regression_wall_unused_imports_compile_only(self):
        got = self.translate(["--make", "-Wall", "-Wunused-imports", "-c", "Main.hs"])
        self.assertEqual(got[:5], [*PREFIX, str(self.boot)])
        self.assertEqual(got[5:], ["-Wall", "-Wunused-imports", "-c", "Main.hs"])
        self.assertNotIn("--entry", got)
    def test_positive_all_supported_warning_spellings_preserved(self):
        got = self.translate(["--make", "-c", *GOOD, "Main.hs"])
        self.assertEqual(got[5:], ["-c", *GOOD, "Main.hs"])
    def test_positive_positions_duplicates_and_link_mode(self):
        for args in (["-Wall", "-c", "Main.hs"],
                     ["-c", "-Werror", "Main.hs", "-Wall"],
                     ["-Wall", "-Wall", "-c", "Main.hs"]):
            with self.subTest(args=args):
                self.assertEqual(self.translate(args)[5:], args)
        got = self.translate(["-Wall", "-Werror", "Main.hs", "-oapp.jar"])
        self.assertEqual(got[5:], ["--entry", "main", "-Wall", "-Werror",
                                   "Main.hs", "-oapp.jar"])
    def test_positive_warn_chain_in_sources(self):
        ghcd = (ROOT / "native-hs/ghcd/GhcdMain.hs").read_text(encoding="utf-8")
        self.assertIn("|| isWarningFlag a", ghcd)  # frontendFlag whitelist
        self.assertIn('"unused-imports"', ghcd)  # pinned warning name
        self.assertIn("validWarningControlName", ghcd)  # -fwarn- grammar
        self.assertIn("frontendFlag a = go (cfg {ccFrontendFlags", ghcd)
        capture = (ROOT / "native-hs/mstg/GHC/Driver/MstgCapture.hs").read_text(encoding="utf-8")
        self.assertIn("G.parseDynamicFlags", capture)
    def test_regression_tool_option_is_not_attached_output(self):
        for token in ("-optc-Wall", "-optl-Wall", "-optP-Iinc"):
            with self.assertRaises(ValueError):
                self.translate(["-c", token, "Main.hs"])
        for opts in (["-o", "ptc-Wall"], ["-oApp.jar"]):
            args = ["-c", *opts, "Main.hs"]
            self.assertEqual(self.translate(args)[5:], args)

    def test_negative_injection_and_bogus_spellings_refuse(self):
        for bad in ("-Wl,-z,now", "-Wl", "-Wfoo", "-Wbar", "-Werror=",
                    "-Werror=bogus-xyz", "-Werror=x-", "-Wwarn=unused-imports",
                    "-Wno-error=bogus", "-fwarn-", "-fwarn-Upper",
                    "-fwarn-unused-imports=x", "-fno-warn-", "-optc-Wall",
                    "-optl-Wall", "-fplugin=Foo", "--wall"):
            with self.subTest(bad=bad), self.assertRaises(ValueError):
                self.translate(["-c", bad, "Main.hs"])
    def test_negative_warning_flag_without_source_refuses(self):
        for args in (["-Wall", "-c"], ["-Wall", "-Wfoo", "-c", "Main.hs"]):
            with self.subTest(args=args), self.assertRaises(ValueError):
                self.translate(args)


class WarnCompiler(InstalledCompilerFixture):
    def _source(self, land):
        source = land / "Hello.hs"
        text = source.read_text().replace(
            "import System.IO", "import Data.Maybe (isJust)\nimport System.IO")
        source.write_text(text)
    def test_warning_visible_under_wall(self):
        land = self.workdir("warnvis"); self._source(land)
        cmd = argv_mod.production_argv(
            ["--make", "-v0", "-Wall", "-Wunused-imports", "Hello.hs", "-o", "Hello.jar"],
            self.libexec / "boot.jar")
        result = self.compile(self.ghc, cmd, "Hello.jar", land)
        self.assert_jar(land / "Hello.jar")
        self.assertIn(b"unused", result.stderr.lower())
    def test_werror_turns_warning_into_failure(self):
        land = self.workdir("warnerr"); self._source(land)
        cmd = argv_mod.production_argv(
            ["--make", "-v0", "-Werror", "-Wunused-imports", "Hello.hs", "-o", "Hello.jar"],
            self.libexec / "boot.jar")
        result = self.compile(self.ghc, cmd, "Hello.jar", land, ok=False)
        self.assertIn(b"unused", result.stderr.lower())
    def test_negative_linker_injection_refuses_on_real_door(self):
        land = self.workdir("warninj"); self._source(land)
        cmd = ["--make", "--target=jvm", "--rts-abi=production", "--boot-jar",
               str(self.libexec / "boot.jar"), "-Wl,-z,now", "-o", "Hello.jar", "Hello.hs"]
        self.compile(self.ghc, cmd, "Hello.jar", land, ok=False)
        cmd = cmd[:cmd.index("-Wl,-z,now")] + ["-c", "-optc-Wall", "Hello.hs"]
        self.compile(self.ghc, cmd, "ptc-Wall", land, ok=False)
        self.assertFalse((land / "ptc-Wall").exists())


if __name__ == "__main__":
    unittest.main()
