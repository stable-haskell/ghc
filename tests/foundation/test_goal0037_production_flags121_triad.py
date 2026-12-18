#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Forward pinned diagnostic flags through the production and typecheck paths."""
from __future__ import annotations
import os, subprocess, sys, tempfile, unittest
from pathlib import Path
from tests.foundation.test_goal0037_production_installedcold78_triad import InstalledCompilerFixture
ROOT = Path(__file__).resolve().parents[2]; sys.path.insert(0, str(ROOT / "scripts"))
import unified_testsuite_argv as argv_mod  # noqa: E402
PREFIX = ["--make", "--target=jvm", "--rts-abi=production", "--boot-jar"]
FLAGS = ["-fdiagnostics-show-caret", "-fprint-explicit-kinds",
         "-fno-print-explicit-kinds",
         "-fprint-typechecker-elaboration", "-fdefer-type-errors",
         "-fno-max-valid-hole-fits", "-fno-show-error-context",
         "-dsuppress-unfoldings"]
BAD = ["-fdiagnostics-show-caret=true", "-fprint-explicit-kinds=1",
       "-fprint-typechecker-elaboration=x", "-fdefer-type-errors=1",
       "-fno-max-valid-hole-fits=0", "-fno-show-error-context=yes",
       "-dsuppress-unfoldings=1", "-fdiagnostics-show-care",
       "-fprint-explicit-kind", "-fdefer-type-error",
       "-fmax-valid-hole-fits", "-fmax-valid-hole-fits3",
       "-fshow-error-context",
       "-fno-print-explicit-kinds=1", "-fno-print-explicit-kind",
       "-fno-print-explicit-kindss",
       "-dno-suppress-unfoldings", "-force-recomp", "--fdefer-type-errors"]
BAD_SRC = "module Bad where\nx :: Bool\nx = (42 :: Int)\n"

class ProductionFlags121Test(unittest.TestCase):
    def setUp(self):
        tmp = tempfile.TemporaryDirectory(prefix="flags121-")
        self.addCleanup(tmp.cleanup); self.dir = Path(tmp.name)
        self.boot = self.dir / "boot.jar"; self.boot.write_bytes(b"jar")
        self.old_cwd = Path.cwd(); self.addCleanup(os.chdir, self.old_cwd)
        os.chdir(self.dir)
        (self.dir / "Main.hs").write_text("module Main where\nmain :: IO ()\nmain = pure ()\n")
    def translate(self, args):
        return argv_mod.production_argv(list(args), self.boot)
    def single_shot_tail(self, args):
        got = self.translate(args)
        self.assertEqual(got[:4], PREFIX[1:] + [str(self.boot)])
        self.assertNotIn("--make", got)
        return got[4:]
    def test_regression_corpus_shapes(self):
        shapes = [
            ["-c", "-fdiagnostics-show-caret", "Main.hs"],
            ["-c", "-fprint-explicit-kinds", "Main.hs"],
            ["-c", "-fno-print-explicit-kinds", "Main.hs"],
            ["-c", "-ddump-types", "-fprint-typechecker-elaboration",
             "-fprint-explicit-coercions", "Main.hs"],
            ["-c", "-fdefer-type-errors", "-fno-max-valid-hole-fits", "Main.hs"],
            ["-c", "-fno-show-error-context", "Main.hs"],
            ["-c", "-O", "-ddump-simpl", "-dsuppress-uniques",
             "-dno-typeable-binds", "-dsuppress-unfoldings", "Main.hs"]]
        for args in shapes:
            with self.subTest(args=args):
                self.assertEqual(self.single_shot_tail(args), args)
        got = self.translate(["-fno-code", "-fdefer-type-errors",
                              "-fno-max-valid-hole-fits", "Main.hs"])
        self.assertEqual(got[:5], [*PREFIX, str(self.boot)])
        self.assertEqual(got[5:], ["-c", "-fno-code", "-fdefer-type-errors",
                                   "-fno-max-valid-hole-fits", "Main.hs"])
    def test_positive_verbatim_repeated_ordered_link(self):
        got = self.translate(["--make", "-c", *FLAGS, *FLAGS, "Main.hs"])
        self.assertEqual(got[:5], [*PREFIX, str(self.boot)])
        self.assertEqual(got[5:], ["-c", *FLAGS, *FLAGS, "Main.hs"])
        got = self.translate(["-fprint-explicit-kinds", "Main.hs", "-o", "app.jar"])
        self.assertEqual(got[:5], [*PREFIX, str(self.boot)])
        self.assertEqual(got[5:], ["--entry", "main", "-fprint-explicit-kinds",
                                   "Main.hs", "-o", "app.jar"])
        for args in (["-fno-show-error-context", "-c", "Main.hs"],
                     ["-c", "Main.hs", "-dsuppress-unfoldings"]):
            with self.subTest(args=args):
                self.assertEqual(self.single_shot_tail(args), args)
    def test_negative_spellings_refuse(self):
        for bad in BAD:
            with self.subTest(bad=bad), self.assertRaises(ValueError):
                self.translate(["-c", bad, "Main.hs"])
    def test_negative_flag_without_source_refuses(self):
        for args in (["-fdiagnostics-show-caret", "-c"], ["-fdefer-type-errors"]):
            with self.subTest(args=args), self.assertRaises(ValueError):
                self.translate(args)

class Flags121Compiler(InstalledCompilerFixture):
    def compile_flags(self, name, src_name, src, args, out, ok=True):
        land = self.workdir(name); (land / src_name).write_text(src)
        cmd = argv_mod.production_argv(args, self.libexec / "boot.jar")
        res = self.compile(self.ghc, cmd, out, land, ok=ok)
        return res.stdout + res.stderr
    def test_caret_and_error_context_diagnostics(self):
        on = self.compile_flags("caret_on", "Bad.hs", BAD_SRC,
            ["-c", "Bad.hs", "-fdiagnostics-show-caret",
             "-fno-show-error-context", "-o", "Bad.jar"], "Bad.jar", ok=False)
        self.assertIn(b"Couldn't match expected type", on)
        self.assertIn(b"^^", on); self.assertNotIn(b"In the expression", on)
        off = self.compile_flags("caret_off", "Bad.hs", BAD_SRC,
            ["-c", "Bad.hs", "-fno-diagnostics-show-caret",
             "-o", "Bad.jar"], "Bad.jar", ok=False)
        self.assertIn(b"Couldn't match expected type", off)
        self.assertNotIn(b"^^", off); self.assertIn(b"In the expression", off)
    def test_deferred_hole_limit(self):
        source = ("module Hole where\n"
                  "g :: Int -> Int -> Int -> Int -> Int -> Int -> Int -> Int -> Int\n"
                  "g a b c d e f h i = _hole\n")
        for name, extra in [("limited", []), ("all", ["-fno-max-valid-hole-fits"])]:
            with self.subTest(name=name):
                land = self.workdir(name)
                (land / "Hole.hs").write_text(source)
                args = argv_mod.production_argv(
                    ["-fno-code", "-fdefer-type-errors", *extra, "Hole.hs"],
                    self.libexec / "boot.jar")
                result = subprocess.run([self.ghc, *args], cwd=land, env=self.child,
                                        capture_output=True, timeout=240)
                self.assertEqual(result.returncode, 0, result.stderr[-1500:])
                self.assertIn(b"Valid hole fits include", result.stderr)
                self.assertEqual(b"Some hole fits suppressed" in result.stderr, not extra)
                self.assertFalse(any(land.glob("*.jar")))
        self.assertFalse(self.hits.exists())
    def test_print_flags_change_real_dumps(self):
        cases = [
            ("kinds", "Kinds.hs", "{-# LANGUAGE PolyKinds #-}\nmodule Kinds where\nimport Data.Proxy\nidk :: Proxy a -> Proxy a\nidk x = x\n",
             "-ddump-types", "-fprint-explicit-kinds", b"TYPE SIGNATURES"),
            ("elab", "Elab.hs", "module Elab where\nx :: String\nx = show (1 :: Int)\n",
             "-ddump-tc", "-fprint-typechecker-elaboration",
             b"==================== Typechecker ===================="),
            # Pinned GHC 9.14: Opt_D_dump_simpl dumps only CoreTidy
            # (Config/Core/Lint coreDumpFlag), titled "Tidy Core"
            # (Core/Opt/Pipeline/Types ppr CoreTidy).  The "Simplifier"
            # pass (CoreDoSimplify) requires -dverbose-core2core.
            # Upstream goldens T22375/ExposeOverloaded/T18052a confirm.
            ("supp", "Supp.hs", "module Supp where\n{-# INLINE inc #-}\ninc :: Int -> Int\ninc x = x + 1\nuse :: Int\nuse = inc 41\n",
             "-ddump-simpl", "-dsuppress-unfoldings",
             b"==================== Tidy Core ====================")]
        for name, fn, src, dump, flag, needle in cases:
            with self.subTest(flag=flag):
                base = ["-c", fn, "-O", "-dsuppress-uniques", dump, "-o", "Out.jar"]
                plain = self.compile_flags(name + "_off", fn, src, base, "Out.jar")
                withflag = self.compile_flags(name + "_on", fn, src,
                    ["-c", fn, "-O", "-dsuppress-uniques", dump, flag,
                     "-o", "Out.jar"], "Out.jar")
                if needle: self.assertIn(needle, plain + withflag)
                self.assertNotEqual(plain, withflag)
                if name == "supp":
                    # Regression: -ddump-simpl never titles a pass
                    # "Simplifier" (that pass needs -dverbose-core2core).
                    self.assertNotIn(b"Simplifier", plain + withflag)
                    # -dsuppress-unfoldings (Core/Ppr pp_tmpl): the
                    # StableUser unfolding template "Tmpl=" vanishes,
                    # while the Unf=Unf{...Guidance=} record remains.
                    # Golden T22375 (-dsuppress-unfoldings): no Tmpl=.
                    self.assertIn(b"Tmpl=", plain)
                    self.assertNotIn(b"Tmpl=", withflag)
                    self.assertIn(b"Unf=Unf{", withflag)
                    self.assertIn(b"Guidance=", withflag)
                self.assertIn(b"idk" if name == "kinds" else b"x" if name == "elab" else b"inc", withflag)

if __name__ == "__main__":
    unittest.main()
