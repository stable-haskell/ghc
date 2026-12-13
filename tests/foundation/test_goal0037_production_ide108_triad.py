#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Goal 0037 production ide108 triad: T23492 ``-fwrite-ide-info``.

Regression: testsuite ``hiefile/should_run:T23492`` (compile_and_run
with ``-package ghc -fwrite-ide-info``) failed at the argv door with
``production_argv: unsupported flag ... '-fwrite-ide-info'`` (tem106
evidence), so no real HIE file was ever written for the program to
read via ``TestUtils.readTestHie``. Positive (+): the exact boolean
tokens ``-fwrite-ide-info``/``-fno-write-ide-info`` are preserved
verbatim by ``production_argv`` and admitted by GhcdMain's
``frontendFlag`` whitelist, and MstgCapture honours GHC's own HIE
placement (``gopt Opt_WriteHie``) instead of forcing the scratch
``hieDir`` that capture deletes. Negative (-): valued/near-miss
spellings fail closed at the argv door, and neither token is
accepted by a prefix/substring match in the Haskell doors.
Behavioural via public ``production_argv``; Haskell doors are
source-checked only (no-build lane: coordinator runs the build).
"""
from __future__ import annotations

import os
import sys
import tempfile
import unittest
from pathlib import Path
from tests.foundation.test_goal0037_production_installedcold78_triad import InstalledCompilerFixture

ROOT = Path(__file__).resolve().parents[2]
sys.path.insert(0, str(ROOT / "scripts"))
import unified_testsuite_argv as argv_mod  # noqa: E402

PREFIX = ["--make", "--target=jvm", "--rts-abi=production", "--boot-jar"]
TOKENS = ("-fwrite-ide-info", "-fno-write-ide-info")


class Ide108TriadTest(unittest.TestCase):
    def setUp(self):
        tmp = tempfile.TemporaryDirectory(prefix="ide108-")
        self.addCleanup(tmp.cleanup)
        self.dir = Path(tmp.name)
        self.boot = self.dir / "boot-archive.jar"
        self.boot.write_bytes(b"jar")
        self.old_cwd = Path.cwd()
        self.addCleanup(os.chdir, self.old_cwd)
        os.chdir(self.dir)
        (self.dir / "T23492.hs").write_text("module Main where\nmain = pure ()\n")

    def translate(self, args):
        return argv_mod.production_argv(list(args), self.boot)

    # Regression: exact tem106 failing argv shape now translates.
    def test_regression_t23492_argv_preserved(self):
        got = self.translate(
            ["--make", "-package", "ghc", "-fwrite-ide-info",
             "-c", "T23492.hs"])
        self.assertEqual(got[:5], [*PREFIX, str(self.boot)])
        self.assertEqual(got[5:], ["-package", "ghc", "-fwrite-ide-info",
                                   "-c", "T23492.hs"])

    # Positive (+): negative boolean and link-mode shapes preserved.
    def test_positive_flag_variants_preserved(self):
        for tok in TOKENS:
            got = self.translate([tok, "-c", "T23492.hs"])
            self.assertEqual(got[5:], [tok, "-c", "T23492.hs"])
        got = self.translate(["-fwrite-ide-info", "-o", "prog", "T23492.hs"])
        self.assertIn("-fwrite-ide-info", got)
        self.assertEqual(got[5:7], ["--entry", "main"])
        # Both spellings together: GHC parse order decides (last wins);
        # the door must not drop or rewrite either token.
        got = self.translate(
            ["-fwrite-ide-info", "-fno-write-ide-info", "-c", "T23492.hs"])
        self.assertEqual(got[5:], ["-fwrite-ide-info",
                                   "-fno-write-ide-info", "-c", "T23492.hs"])

    # Negative (-): valued and near-miss spellings refuse closed.
    def test_negative_near_miss_spellings_refuse(self):
        for bad in ("-fwrite-ide-info=true", "-fwrite-ide-info=1",
                    "-fwrite-ide-infox", "-xfwrite-ide-info",
                    "-fwrit-ide-info", "-fwrite-hie", "-hiedir", "-hiedir=out"):
            with self.assertRaises(ValueError, msg=bad):
                self.translate([bad, "-c", "T23492.hs"])

    # Haskell doors (source-checked; build is coordinator-owned).
    def test_ghcd_frontend_flag_exact_tokens(self):
        src = (ROOT / "native-hs/ghcd/GhcdMain.hs").read_text()
        for tok in TOKENS:
            self.assertIn(f'"{tok}"', src)
        # Exact-list admission only: no prefix match may admit it.
        self.assertNotIn('"-fwrite-ide-info" `isPrefixOf`', src)
        self.assertNotIn("fwrite-ide", src.split("frontendFlag a =")[1]
                         .split("#else")[0].replace('"-fwrite-ide-info"', "")
                         .replace('"-fno-write-ide-info"', ""))

    def test_capture_honours_write_hie_placement(self):
        src = (ROOT / "native-hs/mstg/GHC/Driver/MstgCapture.hs").read_text()
        self.assertIn("gopt Opt_WriteHie", src)
        self.assertIn("hieDir df1", src)
        # Unconditional scratch forcing is gone.
        self.assertNotIn(", hieDir = Just hieDirS\n", src)


class HieCompiler(InstalledCompilerFixture):
    def test_link_writes_real_hie_and_disable_respected(self):
        for enabled in (True, False):
            land = self.workdir("hie-" + str(enabled))
            flags = ["-fwrite-ide-info"]
            if not enabled:
                flags.append("-fno-write-ide-info")
            cmd = argv_mod.production_argv(["--make", "Hello.hs", "-o", "Hello.jar", *flags],
                                           self.libexec / "boot.jar")
            self.compile(self.ghc, cmd, "Hello.jar", land)
            self.assert_jar(land / "Hello.jar")
            hie = land / "Hello.hie"
            self.assertEqual(hie.exists(), enabled)
            if enabled:
                self.assertEqual(hie.read_bytes()[:3], b"HIE")


if __name__ == "__main__":
    unittest.main()
