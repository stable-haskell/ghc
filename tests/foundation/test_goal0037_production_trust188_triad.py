#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Safe Haskell trust flags (trust188): boot-lane trust, pinned frontend.

Regression: ``-trust base`` died at production_argv; sourceless
``-c -trust M.hs`` must report the missing source, yet untargeted
values refuse whenever a source is present. Positive: Check10 order
survives adapter (which prepends ``-O0``), production_argv and both
GhcdMain doors; the frontend enforces it (Check09 fails, Check10 ok).
Negative: untargeted/fake/missing/suffixed values and -package-db refuse.
"""
import sys
import tempfile
import unittest
from pathlib import Path

from tests.foundation.test_goal0037_production_installedcold78_triad import (
    InstalledCompilerFixture,
)

ROOT = Path(__file__).resolve().parents[2]
sys.path.insert(0, str(ROOT / "scripts"))
import ghc_testsuite_compiler_adapter as adapter  # noqa: E402
from unified_testsuite_argv import production_argv  # noqa: E402

CHECK10_FLAGS = ["-fpackage-trust", "-distrust-all-packages",
                 "-trust", "bytestring", "-trust", "base"]
SAFE20_SRC = ("{-# LANGUAGE Haskell2010 #-}\n{-# LANGUAGE Safe #-}\n"
              "{-# OPTIONS_GHC -fpackage-trust #-}\n"
              "-- | Basic test to see if Safe flags compiles\n"
              "module SafeFlags20 where\n\nf :: Int\nf = 1\n\n")
SAFE17_SRC = SAFE20_SRC.replace("SafeFlags20", "SafeFlags17")
CHECK_SRC = ("{-# LANGUAGE Haskell2010 #-}\n{-# LANGUAGE Safe #-}\n"
             "module {n} where\n\nimport Prelude\n"
             "import Data.ByteString.Char8\n\nb :: ByteString\n"
             "b = pack \"Hello World\"\n\n")


class TrustLaneUnit(unittest.TestCase):
    def setUp(self):
        tmp = tempfile.TemporaryDirectory()
        self.addCleanup(tmp.cleanup)
        self.boot = Path(tmp.name) / "boot.jar"
        self.boot.write_bytes(b"jar")

    def shot_tail(self, args):
        got = production_argv(list(args), self.boot)
        self.assertEqual(got[:4], ["--target=jvm", "--rts-abi=production",
                                   "--boot-jar", str(self.boot)])
        self.assertNotIn("--make", got)
        return got[4:]

    def test_regression_safeflags20_reaches_production_door(self):
        args = ["-c", "SafeFlags20.hs", "-trust", "base"]
        self.assertEqual(self.shot_tail(args), args)
        self.assertEqual(adapter.compile_arguments(args), ["-O0", *args])

    def test_regression_sourceless_trust_reports_missing_source(self):
        with self.assertRaisesRegex(adapter.AdapterError,
                                    "at least one .hs source"):
            adapter.compile_arguments(["-c", "-trust", "M.hs"])
        with self.assertRaisesRegex(ValueError, "at least one .hs"):
            production_argv(["-c", "-trust", "M.hs"], self.boot)
        with self.assertRaises(adapter.AdapterError):
            adapter.compile_arguments(["-c", "-trust", "M.hs", "N.hs"])

    def test_regression_untargeted_trust_value_refused(self):
        with self.assertRaises(adapter.AdapterError):
            adapter.compile_arguments(
                ["-c", "M.hs", "-trust", "doesnotexist"])

    def test_positive_check10_order_preserved_everywhere(self):
        args = ["-c", "Check10.hs", *CHECK10_FLAGS]
        self.assertEqual(self.shot_tail(args), args)
        self.assertEqual(adapter.compile_arguments(args), ["-O0", *args])
        joined = ["-c", "Check10.hs", "-distrust=base", "-trust=base"]
        self.assertEqual(self.shot_tail(joined), joined)
        self.assertEqual(adapter.compile_arguments(joined), ["-O0", *joined])

    def test_positive_repeated_trust_sequence_never_reordered(self):
        args = ["-c", "M.hs", "-distrust", "base", "-trust", "base",
                "-distrust", "ghc-internal", "-trust=bytestring"]
        self.assertEqual(self.shot_tail(args), args)
        self.assertEqual(adapter.compile_arguments(args), ["-O0", *args])

    def test_positive_haskell_doors_carry_trust_lane(self):
        ghcd = (ROOT / "native-hs/ghcd/GhcdMain.hs").read_text()
        for needle in ('"-trust"', '"-distrust"', '"-trust="',
                       '"-distrust="', '"-fpackage-trust"',
                       '"-distrust-all-packages"', "trustBootPackages",
                       "validTrustPkgName"):
            with self.subTest(needle=needle):
                self.assertIn(needle, ghcd)
        self.assertGreaterEqual(ghcd.count('"-trust" : rest)'), 2)
        capture = (ROOT / "native-hs/mstg/GHC/Driver/MstgCapture.hs").read_text()
        self.assertIn('"-trust="', capture)
        self.assertIn('"-distrust="', capture)

    def test_negative_untargeted_and_fake_trust_refuse_adapter(self):
        bad = [["-trust", "doesnotexist"], ["-distrust", "safePkg01"],
               ["-trust", "base-4.19.0.0"], ["-trust", "ghc (M as N)"],
               ["-trust"], ["-trust", "-fpackage-trust"], ["-trust=",],
               ["-trust=evil"], ["-trust-all-packages"],
               ["-package-trust"], ["-fno-package-trust"],
               ["-package-db", "db", "-trust", "base"],
               ["-trust", "base\n-x"], ["-trust", ""]]
        for flags in bad:
            with self.subTest(flags=flags), \
                    self.assertRaises(adapter.AdapterError):
                adapter.compile_arguments(["-c", "M.hs", *flags])

    def test_negative_untargeted_and_fake_trust_refuse_production(self):
        bad = [["-trust", "doesnotexist"], ["-distrust", "evil"],
               ["-trust"], ["-trust", "-fpackage-trust"],
               ["-trust="], ["-trust=base "], ["-trust-all-packages"],
               ["-package-trust"], ["-fno-package-trust"],
               ["-trust", "base-4.19"]]
        for flags in bad:
            with self.subTest(flags=flags), self.assertRaises(ValueError):
                production_argv(["-c", "M.hs", *flags], self.boot)


class RealTrustEnforcement(InstalledCompilerFixture):
    def compile_flags(self, name, src, flags, ok):
        land = self.workdir(name)
        (land / (name + ".hs")).write_text(src)
        args = production_argv(
            ["-c", name + ".hs", *flags, "-o", "Out.jar"],
            self.libexec / "boot.jar")
        return self.compile(self.ghc, args, "Out.jar", land, ok=ok)

    def test_safeflags20_trust_base_compiles(self):
        self.compile_flags("SafeFlags20", SAFE20_SRC, ["-trust", "base"],
                           ok=True)

    def test_safeflags17_distrust_base_refused_by_frontend(self):
        res = self.compile_flags("SafeFlags17", SAFE17_SRC,
                                 ["-distrust", "base"], ok=False)
        self.assertIn(b"isn't trusted", res.stdout + res.stderr)

    def test_check09_distrust_all_refused_by_frontend(self):
        self.compile_flags("Check09", CHECK_SRC.replace("{n}", "Check09"),
                           ["-fpackage-trust", "-distrust-all-packages"],
                           ok=False)

    def test_check10_trust_after_distrust_all_compiles(self):
        self.compile_flags("Check10", CHECK_SRC.replace("{n}", "Check10"),
                           CHECK10_FLAGS, ok=True)


if __name__ == "__main__":
    unittest.main()
