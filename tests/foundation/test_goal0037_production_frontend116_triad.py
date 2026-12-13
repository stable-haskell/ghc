#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Goal 0037 production frontend116 triad: pinned diagnostic/opt flags.

Regression: both argv gates refused the pinned-GHC boolean DynFlags
``-fprint-explicit-foralls``, ``-fprint-explicit-coercions``,
``-fvalidate-ide-info``, ``-fno-ignore-asserts``,
``-fpolymorphic-specialisation``, ``-fforce-recomp`` and
``-fhide-source-paths`` (Session.hs ``flagSpec`` names), failing
stock rows hie001-hie026, polykinds:T15592b, rep-poly:T20363_show_co,
simplCore:T22611/T24625, deSugar:T14815 and multipleHomeUnits
before compilation.  Positive (+): both ``-f``/``-fno-`` spellings
of each flag are preserved verbatim in compile-only, -fno-code and
link modes, and the source chain forwards them via GhcdMain
``frontendFlag``/``ccFrontendFlags`` into the pinned session's
``parseDynamicFlags``.  Negative (-): valued, near-miss and
non-GHC spellings refuse closed at the argv door.  Behavioural via
public ``production_argv``; flag-specific output is checked on the
real installed compiler (validate-ide-info messages, explicit
foralls in the types dump's family-instance section)."""
from __future__ import annotations
import os, subprocess, sys, tempfile, unittest
from pathlib import Path
from tests.foundation.test_goal0037_production_installedcold78_triad import InstalledCompilerFixture
ROOT = Path(__file__).resolve().parents[2]; sys.path.insert(0, str(ROOT / "scripts"))
import unified_testsuite_argv as argv_mod  # noqa: E402
PREFIX = ["--make", "--target=jvm", "--rts-abi=production", "--boot-jar"]
FLAGS = ["-fprint-explicit-foralls", "-fno-print-explicit-foralls",
         "-fprint-explicit-coercions", "-fno-print-explicit-coercions",
         "-fvalidate-ide-info", "-fno-validate-ide-info",
         "-fignore-asserts", "-fno-ignore-asserts",
         "-fpolymorphic-specialisation", "-fno-polymorphic-specialisation",
         "-fforce-recomp", "-fno-force-recomp",
         "-fhide-source-paths", "-fno-hide-source-paths"]

class ProductionFrontend116Test(unittest.TestCase):
    def setUp(self):
        tmp = tempfile.TemporaryDirectory(prefix="frontend116-")
        self.addCleanup(tmp.cleanup)
        self.dir = Path(tmp.name)
        self.boot = self.dir / "boot.jar"; self.boot.write_bytes(b"jar")
        self.old_cwd = Path.cwd(); self.addCleanup(os.chdir, self.old_cwd)
        os.chdir(self.dir)
        (self.dir / "Main.hs").write_text("module Main where\nmain :: IO ()\nmain = pure ()\n")
        (self.dir / "hie005.hs").write_text("module Main where\nx :: Int\nx = 1\n")
    def translate(self, args):
        return argv_mod.production_argv(list(args), self.boot)

    def test_regression_stock_corpus_shapes(self):
        # hiefile/should_compile hie005: -fno-code -fwrite-ide-info -fvalidate-ide-info
        got = self.translate(["-fno-code", "-fwrite-ide-info",
                              "-fvalidate-ide-info", "hie005.hs"])
        self.assertEqual(got[:5], [*PREFIX, str(self.boot)])
        self.assertEqual(got[5:], ["-c", "-fno-code", "-fwrite-ide-info",
                                   "-fvalidate-ide-info", "hie005.hs"])
        # polykinds T15592b / simplCore T22611, T24625 shapes
        for args in (["-c", "-ddump-types", "-fprint-explicit-foralls", "Main.hs"],
                     ["-c", "-fprint-explicit-coercions", "Main.hs"],
                     ["-c", "-O", "-fpolymorphic-specialisation", "-ddump-simpl",
                      "-dsuppress-uniques", "-dsuppress-all", "Main.hs"],
                     ["-c", "-O", "-fno-ignore-asserts", "-ddump-simpl",
                      "-dsuppress-uniques", "Main.hs"],
                     ["-c", "-fforce-recomp", "Main.hs"],
                     ["-c", "-fhide-source-paths", "Main.hs"]):
            with self.subTest(args=args):
                self.assertEqual(self.translate(args)[5:], args)
    def test_positive_all_spellings_preserved_verbatim(self):
        got = self.translate(["--make", "-c", *FLAGS, "Main.hs"])
        self.assertEqual(got[:5], [*PREFIX, str(self.boot)])
        self.assertEqual(got[5:], ["-c", *FLAGS, "Main.hs"])
        got = self.translate(["-fvalidate-ide-info", "-fhide-source-paths",
                              "Main.hs", "-o", "app.jar"])
        self.assertEqual(got[5:], ["--entry", "main", "-fvalidate-ide-info",
                                   "-fhide-source-paths", "Main.hs", "-o", "app.jar"])
        for args in (["-fforce-recomp", "-c", "Main.hs"],
                     ["-c", "Main.hs", "-fno-ignore-asserts"],
                     ["-fno-validate-ide-info", "-fno-validate-ide-info",
                      "-c", "Main.hs"]):
            with self.subTest(args=args):
                self.assertEqual(self.translate(args)[5:], args)
    def test_positive_haskell_chain_in_sources(self):
        ghcd = (ROOT / "native-hs/ghcd/GhcdMain.hs").read_text(encoding="utf-8")
        for tok in FLAGS:
            self.assertIn(f'"{tok}"', ghcd)  # exact frontendFlag tokens
        self.assertIn("frontendFlag a = go (cfg {ccFrontendFlags", ghcd)
        self.assertIn("frontendFlag a = go (cfg {mkCfg", ghcd)
        capture = (ROOT / "native-hs/mstg/GHC/Driver/MstgCapture.hs").read_text(encoding="utf-8")
        self.assertIn("G.parseDynamicFlags", capture)
    def test_negative_valued_and_near_miss_spellings_refuse(self):
        for bad in ("-fvalidate-ide-info=true", "-fvalidate-ide-info=1",
                    "-fprint-explicit-foralls=x", "-fforce-recomp=1",
                    "-fno-ignore-asserts=0", "-fhide-source-paths=yes",
                    "-fpolymorphic-specialisation=x",
                    "-fprint-explicit-coercion", "-fprint-explicit-forall",
                    "-fhide-source-path", "-fno-ignore-assert",
                    "-fvalidate-ide-infos", "-fpolymorphic-specialization",
                    "-force-recomp", "-validate-ide-info", "--fforce-recomp"):
            with self.subTest(bad=bad), self.assertRaises(ValueError):
                self.translate(["-c", bad, "Main.hs"])
    def test_negative_flag_without_source_refuses(self):
        for args in (["-fvalidate-ide-info", "-c"], ["-fforce-recomp"]):
            with self.subTest(args=args), self.assertRaises(ValueError):
                self.translate(args)


class FrontendCompiler(InstalledCompilerFixture):
    def test_validate_ide_info_reports_valid_hie(self):
        land = self.workdir("valide")
        cmd = argv_mod.production_argv(
            ["--make", "-fwrite-ide-info", "-fvalidate-ide-info",
             "Hello.hs", "-o", "Hello.jar"], self.libexec / "boot.jar")
        result = self.compile(self.ghc, cmd, "Hello.jar", land)
        self.assert_jar(land / "Hello.jar")
        self.assertEqual((land / "Hello.hie").read_bytes()[:3], b"HIE")
        out = result.stdout + result.stderr
        self.assertIn(b"Got valid scopes", out)
        self.assertIn(b"Got no roundtrip errors", out)
    def test_print_explicit_foralls_in_types_dump(self):
        # Regression (cold118): TYPE SIGNATURES is not flag-sensitive --
        # ppr_ty prints a top-level sigma type via ShowForAllMust, so
        # `poly :: forall a. a -> a` appears under both spellings.  The
        # FAMILY INSTANCES section uses pprUserForAll, which prints the
        # forall only when the flag is on (binder kind is Type here).
        src = ("{-# LANGUAGE TypeFamilies #-}\nmodule FamPoly where\n"
               "type family F a\ntype instance F a = [a]\npoly :: F Int\npoly = [1]\n")
        native = os.environ.get("PINNED_GHC", "")
        if not Path(native).is_file(): self.skipTest("missing PINNED_GHC native oracle")
        for flag, want, unwanted in (
                ("-fprint-explicit-foralls", b"type instance forall a. F a", b"type instance F a"),
                ("-fno-print-explicit-foralls", b"type instance F a", b"type instance forall a. F a")):
            land = self.workdir("foralls" + flag); (land / "FamPoly.hs").write_text(src)
            nat = subprocess.run([native, "-c", "-fno-code", "FamPoly.hs", "-ddump-types", flag],
                                 cwd=land, capture_output=True, timeout=300)
            self.assertEqual(nat.returncode, 0, nat.stderr[-1000:])
            ndump = nat.stdout + nat.stderr
            self.assertIn(want, ndump); self.assertNotIn(unwanted, ndump)
            cmd = argv_mod.production_argv(
                ["-c", "FamPoly.hs", "-ddump-types", flag, "-o", "Out.jar"],
                self.libexec / "boot.jar")
            result = self.compile(self.ghc, cmd, "Out.jar", land)
            dump = result.stdout + result.stderr
            self.assertIn(b"FAMILY INSTANCES", dump)
            self.assertIn(want, dump); self.assertNotIn(unwanted, dump)


if __name__ == "__main__":
    unittest.main()
