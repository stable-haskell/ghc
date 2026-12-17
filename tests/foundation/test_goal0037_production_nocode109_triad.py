#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Goal 0037 nocode109 triad: exact ``-fno-code`` compile-only lane.

Regression: ``production_argv`` refused exact ``-fno-code`` with
"unsupported flag for the production --make door", failing the
multimod ``--make -fno-code -fwrite-interface`` lanes (SI07/SI34)
and ``compile`` rows carrying ``-Wall -fno-code`` before any
compilation.  Positive (+): exact ``-fno-code`` rides the
production prefix with no ``--entry``/``-o`` (a ``-c`` is added
when none was forwarded), in any position, deduped, with
``-fwrite-interface``/``-fwrite-ide-info`` and the always-flags;
the Haskell chain delegates it to ``noCodeSession`` (pinned GHC
API, ``noBackend``/``NoLink``) from ``noCodeDispatch`` ahead of
the JVM make door.  Negative (-): glued/renamed spellings,
codegen selectors, ``-o``/``--entry`` link shapes,
``-fwrite-interface`` without ``-fno-code``, door-flag collisions,
missing source/boot all refuse.  Behavioural via public
``production_argv`` plus read-only source-chain assertions."""
from __future__ import annotations
import os, subprocess, sys, tempfile, unittest
from tests.foundation.test_goal0037_production_installedcold78_triad import InstalledCompilerFixture
from pathlib import Path
ROOT = Path(__file__).resolve().parents[2]; sys.path.insert(0, str(ROOT / "scripts"))
import unified_testsuite_argv as argv_mod  # noqa: E402
PREFIX = ["--make", "--target=jvm", "--rts-abi=production", "--boot-jar"]

class ProductionNocode109Test(unittest.TestCase):
    def setUp(self):
        tmp = tempfile.TemporaryDirectory(prefix="nocode109-")
        self.addCleanup(tmp.cleanup)
        self.dir = Path(tmp.name)
        self.boot = self.dir / "boot-archive.jar"; self.boot.write_bytes(b"jar")
        self.old_cwd = Path.cwd(); self.addCleanup(os.chdir, self.old_cwd)
        os.chdir(self.dir)
        (self.dir / "Main.hs").write_text("module Main where\nmain :: IO ()\nmain = pure ()\n")
        (self.dir / "SI07.hs").write_text("module SI07 where\nx :: Int\nx = 1\n")
    def translate(self, args, boot=None):
        return argv_mod.production_argv(list(args), boot or self.boot)

    def test_regression_make_fno_code_multimod_exact(self):
        got = self.translate(["--make", "-fno-code", "-fwrite-interface", "SI07"])
        self.assertEqual(got[:5], [*PREFIX, str(self.boot)])
        self.assertEqual(got[5:], ["-c", "-fno-code", "-fwrite-interface", "SI07.hs"])
        self.assertNotIn("--entry", got)
        got = self.translate(["--make", "-fno-code", "Main.hs"])
        self.assertEqual(got[5:], ["-c", "-fno-code", "Main.hs"])
    def test_positive_positions_dedup_and_companion_flags(self):
        for args, want in (
            (["-c", "-fno-code", "Main.hs"], ["-c", "-fno-code", "Main.hs"]),
            (["-fno-code", "Main.hs"], ["-c", "-fno-code", "Main.hs"]),
            (["-fno-code", "-fno-code", "-c", "Main.hs"],
             ["-fno-code", "-c", "Main.hs"]),
            (["-fwrite-interface", "-fno-code", "--make", "SI07"],
             ["-c", "-fwrite-interface", "-fno-code", "SI07.hs"]),
        ):
            with self.subTest(args=args):
                self.assertEqual(self.translate(args)[5:], want)
        got = self.translate(["--make", "-fno-code", "-v0", "-dcore-lint",
                              "-fwrite-ide-info", "Main.hs"])
        self.assertEqual(got[5:], ["-c", "-fno-code", "-v0", "-dcore-lint",
                                   "-fwrite-ide-info", "Main.hs"])
        self.assertEqual(got.count("-fno-code"), 1)
    def test_positive_haskell_chain_in_sources(self):
        session = (ROOT / "native-hs/ghcd/GHC/Driver/NativeSession.hs").read_text(encoding="utf-8")
        self.assertIn("module GHC.Driver.NativeSession (nativeSession, noCodeSession, nativeBackpackTypecheck, nativeBackpackCompile, backpackCliExtensionFlag) where", session)
        self.assertIn('import "ghc" GHC.Driver.Backend (noBackend, backendSupportsInterfaceWriting)', session)
        self.assertIn("validateNoCodeArgs", session)
        self.assertIn("backend = if forceNoCode then noBackend", session)
        self.assertIn("ghcLink = if exCompileOnly ex || forceNoCode then NoLink", session)
        ghcd = (ROOT / "native-hs/ghcd/GhcdMain.hs").read_text(encoding="utf-8")
        self.assertIn('"--make" : "--target=jvm" : "--rts-abi=production" : "--boot-jar"', ghcd)
        self.assertIn("noCodeSession libdir raw", ghcd)
        self.assertLess(ghcd.index("noCodeDispatch got"), ghcd.index("nativeRequest got"))
    def test_negative_link_shapes_refuse(self):
        for args in (["--make", "-fno-code", "Main.hs", "-o", "app"],
                     ["-fno-code", "-oapp", "Main.hs"],
                     ["--make", "-fno-code", "--entry", "main", "Main.hs"],
                     ["-fno-code", "--entry=main", "Main.hs"]):
            with self.subTest(args=args), self.assertRaises(ValueError):
                self.translate(args)
    def test_negative_write_interface_without_fno_code_refuses(self):
        for args in (["-c", "-fwrite-interface", "Main.hs"],
                     ["--make", "-fwrite-interface", "Main.hs", "-o", "app.jar"]):
            with self.subTest(args=args), self.assertRaises(ValueError):
                self.translate(args)
    def test_negative_spellings_and_collisions_refuse(self):
        # "-fobject-code" alone on -c is the obj188 positive lane;
        # beside -fno-code (either order) it refuses here too.
        for args in (["-c", "-fno-code", "-fobject-code", "Main.hs"],
                     ["-c", "-fobject-code", "-fno-code", "Main.hs"]):
            with self.subTest(args=args), self.assertRaises(ValueError):
                self.translate(args)
        for bad in ("-fcode", "-fbyte-code", "--fno-code",
                    "-fno-codex", "-fno-code=1", "-fno-Code"):
            with self.subTest(bad=bad), self.assertRaises(ValueError):
                self.translate(["-c", bad, "Main.hs"])
        for args in (["-fno-code", "--target=jvm", "Main.hs"],
                     ["-fno-code", "-c"],
                     ["--make", "--make", "-fno-code", "Main.hs"]):
            with self.subTest(args=args), self.assertRaises(ValueError):
                self.translate(args)
        with self.assertRaises(ValueError):  # boot validation preserved
            self.translate(["--make", "-fno-code", "Main.hs"],
                           boot=self.dir / "missing.jar")


class NoCodeCompiler(InstalledCompilerFixture):
    def check(self, name, text, flags=(), ok=True, corrupt=False):
        land = self.workdir(name)
        (land / "Unit.hs").write_text("module Unit where\n" + text)
        boot = self.libexec / "boot.jar"
        if corrupt:
            boot = land / "bad.jar"
            boot.write_bytes(b"broken")
        args = argv_mod.production_argv(["--make", "-fno-code", "Unit.hs", *flags], boot)
        result = subprocess.run([self.ghc, *args], cwd=land, env=self.child,
                                capture_output=True, timeout=240)
        self.assertEqual(result.returncode == 0, ok, result.stderr[-1500:])
        for name in ("Unit.o", "Unit.jar", "Unit.class"):
            self.assertFalse((land / name).exists())
        return land, result

    def test_real_interface_only(self):
        land, _ = self.check("interface", "answer :: Int\nanswer = 42\n", ["-fwrite-interface"])
        self.assertGreater((land / "Unit.hi").stat().st_size, 0)

    def test_real_type_error_fails(self):
        _, result = self.check("error", "invalid :: Int\ninvalid = True\n", ok=False)
        self.assertIn(b"Unit.hs:3:", result.stderr)
        self.assertNotIn(b"usage:", result.stderr)

    def test_regression_source_error_exits_once(self):
        # Exercise the typed ExitCode guard in nativeSessionCore.
        land, result = self.check("exit", "x :: Bool\nx = (1 :: Int)\n",
                                  ["-fwrite-interface"], ok=False)
        self.assertEqual(result.returncode, 1)
        self.assertIn(b"Unit.hs:3:", result.stderr)
        self.assertNotIn(b"ExitFailure", result.stderr)
        self.assertFalse((land / "Unit.hi").exists())

    def test_positive_no_interface_without_explicit_write(self):
        land, result = self.check("checkonly", "x :: Bool\nx = True\n")
        self.assertFalse((land / "Unit.hi").exists())
        self.assertEqual(result.returncode, 0)

    def test_corrupt_boot_fails_before_typechecking(self):
        land, _ = self.check("boot", "v = True\n", ["-fwrite-interface"], ok=False, corrupt=True)
        self.assertFalse((land / "Unit.hi").exists())


if __name__ == "__main__":
    unittest.main()
