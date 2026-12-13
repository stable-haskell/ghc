#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Headings/case for production dump flags, pinned GHC 9.14-verified.

Regression (failed before this slice): flags121 predicted b"Simplifier"
for -ddump-simpl.  Pinned GHC maps Opt_D_dump_simpl to CoreTidy only
(Driver/Config/Core/Lint coreDumpFlag CoreTidy); its title is "Tidy Core"
(Core/Opt/Pipeline/Types ppr).  CoreDoSimplify, titled "Simplifier",
maps to Opt_D_verbose_core2core instead.  Upstream goldens T22375,
ExposeOverloaded and T18052a all show the Tidy Core banner.
Positive: -dsuppress-unfoldings removes only the unfolding template
(Tmpl=, Core/Ppr pp_tmpl) while Unf={...Guidance=} remains (T22375
golden has zero Tmpl=); -ddump-types/-ddump-tc headings are the exact
uppercase "TYPE SIGNATURES" (Tc/Module ppr_types) and the
"==================== Typechecker ====================" banner
(Roles2 golden).  Negative: spellings that would smuggle a different
heading (-dverbose-core2core, =values, -dno-suppress-unfoldings)
refuse at the production argv door before any compile.
"""
from __future__ import annotations
import os, sys, tempfile, unittest
from pathlib import Path
from tests.foundation.test_goal0037_production_installedcold78_triad import InstalledCompilerFixture
ROOT = Path(__file__).resolve().parents[2]; sys.path.insert(0, str(ROOT / "scripts"))
import unified_testsuite_argv as argv_mod  # noqa: E402
SUPP_SRC = ("module Supp where\n{-# INLINE inc #-}\ninc :: Int -> Int\n"
            "inc x = x + 1\nuse :: Int\nuse = inc 41\n")
TIDY = b"==================== Tidy Core ===================="
TC_BANNER = b"==================== Typechecker ===================="
BAD = ["-dverbose-core2core", "-ddump-simpl=true", "-dsuppress-unfoldings=1",
       "-dno-suppress-unfoldings", "-ddump-simplx", "--ddump-simpl"]

class HeadingArgv132Test(unittest.TestCase):
    def setUp(self):
        tmp = tempfile.TemporaryDirectory(prefix="flag132-")
        self.addCleanup(tmp.cleanup); self.dir = Path(tmp.name)
        self.boot = self.dir / "boot.jar"; self.boot.write_bytes(b"jar")
        self.old_cwd = Path.cwd(); self.addCleanup(os.chdir, self.old_cwd)
        os.chdir(self.dir)
        (self.dir / "Supp.hs").write_text(SUPP_SRC)
    def test_negative_heading_smuggling_refuses(self):
        for bad in BAD:
            with self.subTest(bad=bad), self.assertRaises(ValueError):
                argv_mod.production_argv(["-c", bad, "Supp.hs"], self.boot)
    def test_positive_exact_dump_spellings_forward(self):
        args = ["-c", "-O", "-ddump-simpl", "-dsuppress-unfoldings", "Supp.hs"]
        self.assertEqual(argv_mod.production_argv(args, self.boot)[5:], args)

class HeadingLive132Test(InstalledCompilerFixture):
    def compile_flags(self, name, src_name, src, args, out="Out.jar"):
        land = self.workdir(name); (land / src_name).write_text(src)
        cmd = argv_mod.production_argv(args, self.libexec / "boot.jar")
        res = self.compile(self.ghc, cmd, out, land)
        return res.stdout + res.stderr
    def test_regression_tidy_core_banner_unfolding_suppression(self):
        base = ["-c", "Supp.hs", "-O", "-dsuppress-uniques",
                "-ddump-simpl", "-o", "Out.jar"]
        plain = self.compile_flags("tidy_plain", "Supp.hs", SUPP_SRC, base)
        supp = self.compile_flags("tidy_supp", "Supp.hs", SUPP_SRC,
            ["-c", "Supp.hs", "-O", "-dsuppress-uniques", "-ddump-simpl",
             "-dsuppress-unfoldings", "-o", "Out.jar"])
        self.assertIn(TIDY, plain); self.assertIn(TIDY, supp)
        self.assertNotIn(b"Simplifier", plain + supp)
        self.assertIn(b"Tmpl=", plain); self.assertNotIn(b"Tmpl=", supp)
        self.assertIn(b"Unf={", supp); self.assertIn(b"Guidance=", supp)
        self.assertNotEqual(plain, supp); self.assertFalse(self.hits.exists())
    def test_positive_tc_dump_headings_exact_case(self):
        src = ("{-# LANGUAGE PolyKinds #-}\nmodule Elab where\n"
               "import Data.Proxy\nidk :: Proxy a -> Proxy a\nidk x = x\n"
               "x :: String\nx = show (1 :: Int)\n")
        out = self.compile_flags("tc_headings", "Elab.hs", src,
            ["-c", "Elab.hs", "-O", "-dsuppress-uniques", "-ddump-types",
             "-ddump-tc", "-fprint-explicit-kinds",
             "-fprint-typechecker-elaboration", "-o", "Out.jar"])
        self.assertIn(b"TYPE SIGNATURES", out); self.assertIn(TC_BANNER, out)
        self.assertNotIn(b"Type signatures", out)
        self.assertFalse(self.hits.exists())

if __name__ == "__main__":
    unittest.main()
