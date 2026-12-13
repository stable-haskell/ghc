#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Forward pinned verbosity levels through the production door.

Regression: production_argv refused -v1 ("unsupported flag for the
production --make door"), failing driver:T20030_test6, whose golden
is the twelve "[n of 12] Compiling ..." lines -v1 produces.
Upstream test6 appends -v1 after the source list in extra_hc_opts
(multimod_compile); the adapter preserves argv order verbatim after
--make (consumed and re-emitted in the production prefix), so the
regression shape requires exact verbatim after --make, no reorder.
Positive (+): exact -v/-v1/-v2/-v3 (bare -v is level 3 per pinned
Session.hs setVerbosity; levels 0-3 are Note [Verbosity levels])
pass verbatim in any position/mode and reach parseDynamicFlags
after capture's -v0 default via GhcdMain frontendFlag.
Negative (-): -v4/-v5 (=-ddump-most/-all: no Cmm/asm phase here),
glued/malformed spellings, -ddump-cmm-from-stg (no Cmm phase) and
-fasm (native backend selector) all refuse.
"""
from __future__ import annotations
import os, sys, tempfile, unittest
from pathlib import Path
from tests.foundation.test_goal0037_production_installedcold78_triad import InstalledCompilerFixture
ROOT = Path(__file__).resolve().parents[2]; sys.path.insert(0, str(ROOT / "scripts"))
import unified_testsuite_argv as argv_mod  # noqa: E402
PREFIX = ["--make", "--target=jvm", "--rts-abi=production", "--boot-jar"]
LEVELS = ["-v", "-v1", "-v2", "-v3"]
BAD = ["-v4", "-v5", "-v00", "-v01", "-v1x", "-vx", "-v=1", "-v=0",
       "-verbose", "--verbose", "-v-1", "-vv", "-v1Main.hs",
       "-ddump-cmm-from-stg", "-ddump-cmm", "-fasm", "--fdiagnostics"]

class ProductionFlags128Test(unittest.TestCase):
    def setUp(self):
        tmp = tempfile.TemporaryDirectory(prefix="flags128-")
        self.addCleanup(tmp.cleanup); self.dir = Path(tmp.name)
        self.boot = self.dir / "boot.jar"; self.boot.write_bytes(b"jar")
        self.old_cwd = Path.cwd(); self.addCleanup(os.chdir, self.old_cwd)
        os.chdir(self.dir)
        (self.dir / "Main.hs").write_text("module Main where\nmain :: IO ()\nmain = pure ()\n")
    def translate(self, args):
        return argv_mod.production_argv(list(args), self.boot)
    def test_regression_t20030_test6_shape(self):
        args = ["--make", "-c", "Main.hs", "-v1"]
        got = self.translate(args)
        self.assertEqual(got[:5], [*PREFIX, str(self.boot)])
        self.assertEqual(got[5:], args[1:])  # exact verbatim after --make
    def test_positive_levels_verbatim_any_position(self):
        for flag in LEVELS:
            for args in (["-c", flag, "Main.hs"], ["-c", "Main.hs", flag],
                         [flag, flag, "-c", "Main.hs"]):
                with self.subTest(args=args):
                    self.assertEqual(self.translate(args)[5:], args)
        got = self.translate(["-v2", "Main.hs", "-o", "app.jar"])
        self.assertEqual(got[5:], ["--entry", "main", "-v2", "Main.hs", "-o", "app.jar"])
        got = self.translate(["-fno-code", "-v3", "Main.hs"])
        self.assertEqual(got[5:], ["-c", "-fno-code", "-v3", "Main.hs"])
    def test_positive_haskell_door_exact_spellings(self):
        source = (ROOT / "native-hs/ghcd/GhcdMain.hs").read_text()
        door = source[source.index("frontendFlag a ="):]
        for flag in [*LEVELS, "-v0"]:
            with self.subTest(flag=flag):
                self.assertIn(f'"{flag}"', door.split("#else")[0])
        capture = (ROOT / "native-hs/mstg/GHC/Driver/MstgCapture.hs").read_text()
        self.assertLess(capture.index('"-v0"'), capture.index("++ flags"))
        self.assertIn("parseDynamicFlags", capture)
    def test_negative_spellings_refuse(self):
        for bad in BAD:
            with self.subTest(bad=bad), self.assertRaises(ValueError):
                self.translate(["-c", bad, "Main.hs"])
    def test_negative_level_without_source_refuses(self):
        # Levels are supported; refusal must be the missing source.
        for args in (["-v1", "-c"], ["-v2"], ["-c", "-v3"]):
            with self.subTest(args=args), self.assertRaises(ValueError) as cm:
                self.translate(args)
            self.assertIn("needs at least one .hs/.lhs source", str(cm.exception))

class Flags128Compiler(InstalledCompilerFixture):
    def compile_level(self, name, flag):
        # Actual --make semantics (mirrors quiet108's live lane and
        # upstream test6): --make link of the workdir Main source,
        # verbosity after the source, -o jar; assert_jar runs Main.
        land = self.workdir(name)
        args = argv_mod.production_argv(
            ["--make", "Hello.hs", flag, "-o", "Hello.jar"], self.libexec / "boot.jar")
        result = self.compile(self.ghc, args, "Hello.jar", land)
        self.assert_jar(land / "Hello.jar")
        return result.stdout + result.stderr
    def test_verbosity_levels_print_compiling_herald(self):
        quiet = self.compile_level("v0", "-v0")
        self.assertNotIn(b"Compiling", quiet)
        for name, flag in [("v1", "-v1"), ("vbare", "-v"), ("v3", "-v3")]:
            with self.subTest(flag=flag):
                out = self.compile_level(name, flag)
                self.assertIn(b"Compiling", out)
                self.assertIn(b"Main", out)

if __name__ == "__main__":
    unittest.main()
