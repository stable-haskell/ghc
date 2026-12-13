#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Goal 0037 production quiet triad (quiet108): exact ``-v0``.

Regression: ``production_argv`` refused ``-v0`` with "unsupported
flag for the production --make door", failing T3057, T10997,
SafeInfered05, T8540 and T23573 before compilation.  Positive (+):
``-v0`` is preserved verbatim in compile-only and link modes, in
any argv position, alongside the warning/diagnostic always-flags,
and the source chain really applies it: GhcdMain ``frontendFlag``
admits ``"-v0"`` into ``ccFrontendFlags``, ``captureSources``
forwards those flags, and ``MstgCapture`` parses them (after its
own ``-v0`` default) with ``parseDynamicFlags`` -- GHC verbosity 0
is errors and warnings only, so warnings survive.  The levels
``-v``/``-v1``/``-v2``/``-v3`` are now forwarded verbatim too
(flags128 owns that lane; converted here to preservation).
Negative (-): every other verbosity spelling (``-v4``, ``-v5``,
``-v00``, ...), attached/glued forms, malformed warning-suppression
``-w0`` and ``-v0`` without a source all fail closed.  Behavioural via public
``production_argv`` plus read-only source-chain assertions."""
from __future__ import annotations
import os, sys, tempfile, unittest
from pathlib import Path
from tests.foundation.test_goal0037_production_installedcold78_triad import InstalledCompilerFixture
ROOT = Path(__file__).resolve().parents[2]; sys.path.insert(0, str(ROOT / "scripts"))
import unified_testsuite_argv as argv_mod  # noqa: E402
PREFIX = ["--make", "--target=jvm", "--rts-abi=production", "--boot-jar"]
WARN = ["-fshow-warning-groups", "-fdiagnostics-color=never",
        "-fno-diagnostics-show-caret", "-Werror=compat"]

class ProductionQuiet108Test(unittest.TestCase):
    def setUp(self):
        tmp = tempfile.TemporaryDirectory(prefix="quiet108-")
        self.addCleanup(tmp.cleanup)
        self.dir = Path(tmp.name)
        self.boot = self.dir / "boot.jar"; self.boot.write_bytes(b"jar")
        self.old_cwd = Path.cwd(); self.addCleanup(os.chdir, self.old_cwd)
        os.chdir(self.dir)
        (self.dir / "Main.hs").write_text("module Main where\nmain :: IO ()\nmain = pure ()\n")
    def translate(self, args):
        return argv_mod.production_argv(list(args), self.boot)

    def test_regression_v0_make_compile_only_preserved(self):
        # Exact tem106 failing shape for the five named tests.
        got = self.translate(["--make", "-v0", "-c", "Main.hs"])
        self.assertEqual(got[:5], [*PREFIX, str(self.boot)])
        self.assertEqual(got[5:], ["-v0", "-c", "Main.hs"])
        self.assertNotIn("--entry", got)
    def test_positive_v0_positions_and_duplicates(self):
        for args in (["-v0", "-c", "Main.hs"], ["-c", "-v0", "Main.hs"],
                     ["-c", "Main.hs", "-v0"],
                     ["-v0", "-v0", "-c", "Main.hs"]):
            with self.subTest(args=args):
                self.assertEqual(self.translate(args)[5:], args)
    def test_positive_v0_link_mode_and_warning_flags_preserved(self):
        got = self.translate(["-v0", *WARN, "Main.hs", "-oapp.jar"])
        self.assertEqual(got[5:], ["--entry", "main", "-v0", *WARN, "Main.hs", "-oapp.jar"])
        self.assertEqual(got.count("--entry"), 1)
        self.assertNotIn("-w", got)
    def test_positive_quiet_chain_in_sources(self):
        ghcd = (ROOT / "native-hs/ghcd/GhcdMain.hs").read_text(encoding="utf-8")
        self.assertIn('"-v0"', ghcd)  # frontendFlag whitelist
        self.assertIn("ccFrontendFlags cfg ++ mainIsFlags", ghcd)
        self.assertIn("frontendFlag a = go (cfg {ccFrontendFlags", ghcd)
        capture = (ROOT / "native-hs/mstg/GHC/Driver/MstgCapture.hs").read_text(encoding="utf-8")
        dyn = capture.index('"-v0"')
        self.assertLess(dyn, capture.index("++ flags", dyn))
        self.assertIn("G.parseDynamicFlags", capture)
    def test_positive_explicit_warning_suppression(self):
        flags = ["-c", "-v0", "-Wunused-imports", "-w", "Main.hs"]
        self.assertEqual(self.translate(flags)[5:], flags)

    def test_positive_levels_preserved_verbatim(self):
        # -v/-v1/-v2/-v3 forwarded since flags128; exact verbatim.
        for flag in ("-v", "-v1", "-v2", "-v3"):
            with self.subTest(flag=flag):
                self.assertEqual(self.translate(["-c", "Main.hs", flag])[5:],
                                 ["-c", "Main.hs", flag])
    def test_negative_other_verbosity_spellings_refuse(self):
        for bad in ("-v4", "-v5", "-v00", "-v0x", "-verbose",
                    "--verbose", "-v-0", "-v0Main.hs", "-w0"):
            with self.subTest(bad=bad), self.assertRaises(ValueError):
                self.translate(["-c", bad, "Main.hs"])
    def test_negative_v0_without_source_or_with_bad_flag_refuses(self):
        # MissingModule (not .hs): root resolution fails on the
        # missing source itself; -v1 is supported, not the refusal.
        for args in (["-v0", "-c"], ["-v0", "-c", "MissingModule", "-v1"],
                     ["-v0", "-c", "Main.hs", "--bogus"]):
            with self.subTest(args=args), self.assertRaises(ValueError):
                self.translate(args)


class QuietCompiler(InstalledCompilerFixture):
    def test_warning_visible_without_progress(self):
        land = self.workdir("quiet")
        source = land / "Hello.hs"
        source.write_text("{-# OPTIONS_GHC -Wunused-imports #-}\n" +
                          source.read_text().replace("import System.IO", "import Data.Maybe (isJust)\nimport System.IO"))
        cmd = argv_mod.production_argv(["--make", "-v0", "Hello.hs", "-o", "Hello.jar"],
                                       self.libexec / "boot.jar")
        result = self.compile(self.ghc, cmd, "Hello.jar", land)
        self.assert_jar(land / "Hello.jar")
        self.assertIn(b"-Wunused-imports", result.stderr)
        self.assertNotIn(b"Compiling Main", result.stdout + result.stderr)


if __name__ == "__main__":
    unittest.main()
