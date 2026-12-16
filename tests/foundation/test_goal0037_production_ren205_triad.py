#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Goal 0037 ren205 triad: -package renaming on production capture.

Regression: upstream package01 (-package "containers (Data.Map as
Map, Data.Set)") died at production_argv although the adapter forwarded
it and pinned GHC parses it natively. Positive (+): the exact upstream
compile spellings (package01/05/10, T24732, pair/= forms, with-form,
duplicate-alias shape) ride verbatim as one argument, in order, through
production_argv and GhcdMain's capture doors, and compile installed.
Negative (-): malformed suffixes, unverified/versioned heads, package-db
/ unit selectors, and suffixed Backpack/trust values refuse at the door;
package09e's duplicate alias passes the door and pinned GHC itself
refuses it (compile_fail). Haskell: source-checked (coordinator builds).
"""
from __future__ import annotations

import sys
import tempfile
import unittest
from pathlib import Path

from tests.foundation.test_goal0037_production_installedcold78_triad import (
    InstalledCompilerFixture,
)

ROOT = Path(__file__).resolve().parents[2]
sys.path.insert(0, str(ROOT / "scripts"))
from unified_testsuite_argv import production_argv  # noqa: E402

INCR_CONTAINERS = "containers (Data.Map as Map, Data.Set)"
INCR_GHC = "ghc (GHC.Hs.Type as GHC.Hs.MyTypes, GHC.Hs.Utils)"
PKG10_FLAG = "ghc (GHC.Types.Unique.FM as Prelude)"
DUP_FLAG = "containers (Data.Map as M, Data.Set as M)"
T24732_FLAG = "base(Prelude, Text.Printf as P')"
PKG01_SRC = "module Package01 where\nimport Map\nimport Data.Set\n"
PKG10_SRC = "module Package10 where\nx = emptyUFM\n"
PKG09E_SRC = "module Package09e where\nimport M\n"
T24732_SRC = "import P'\n\nmain :: IO ()\nmain = printf \"Hello World\\n\""


class Ren205ArgvUnit(unittest.TestCase):
    def setUp(self):
        tmp = tempfile.TemporaryDirectory(prefix="ren205-")
        self.addCleanup(tmp.cleanup)
        self.boot = Path(tmp.name) / "boot.jar"
        self.boot.write_bytes(b"jar")

    def translate(self, args):
        return production_argv(list(args), self.boot)[5:]

    def test_regression_package01_upstream_shape_preserved(self):
        args = ["--make", "-hide-all-packages", "-XNoImplicitPrelude",
                "-package", INCR_CONTAINERS, "-c", "Package01.hs"]
        self.assertEqual(self.translate(args), args[1:])

    def test_positive_upstream_renaming_values_verbatim_in_order(self):
        for value in [INCR_CONTAINERS, INCR_GHC, PKG10_FLAG, DUP_FLAG,
                      T24732_FLAG, "containers with (Data.Map as Map)",
                      "containers ()", "containers"]:
            with self.subTest(value=value):
                args = ["-c", "M.hs", "-package", value]
                self.assertEqual(self.translate(args), args)
        args = ["-c", "M.hs", "-package=" + INCR_CONTAINERS,
                "-package", "stm", "-package=" + T24732_FLAG]
        self.assertEqual(self.translate(args), args)

    def test_negative_malformed_and_unverified_values_refuse(self):
        bad = ["containers (Data.Map as Map", "containers (data.Map as Map)",
               "containers (Data.Map As Map)", "containers (Data.Map as)",
               "containers (Data.Map,)", "containers with Data.Map",
               "containers (Data.Map) junk", "containers\t(Data.Map)",
               "containers (Data.Map as map)", "evil (Data.Map as Map)",
               "containers-0.8 (Data.Map as Map)", "(Data.Map as Map)", ""]
        for value in bad:
            with self.subTest(value=value), self.assertRaises(ValueError):
                self.translate(["-c", "M.hs", "-package", value])
            with self.subTest(eq=value), self.assertRaises(ValueError):
                self.translate(["-c", "M.hs", "-package=" + value])
        for flags in [["-package-db", "db"], ["-package-id", "containers"],
                      ["-unit", "x"], ["-unit=x"]]:
            with self.subTest(flags=flags), self.assertRaises(ValueError):
                self.translate(["-c", "M.hs", *flags])

    def test_negative_backpack_and_trust_stay_bare_only(self):
        bkp = ["--backpack", "bkp1.bkp", "-outputdir", "bkp1.out",
               "-fno-code", "-package", INCR_CONTAINERS]
        with self.assertRaises(ValueError):
            production_argv(bkp, self.boot)
        with self.assertRaises(ValueError):
            production_argv(bkp[:-1] + ["-package=" + INCR_CONTAINERS],
                            self.boot)
        bare = ["--backpack", "bkp1.bkp", "-outputdir", "bkp1.out",
                "-fno-code", "-package", "containers"]
        self.assertEqual(production_argv(bare, self.boot)[-2:],
                         ["-package", "containers"])
        for flags in [["-trust", "containers (Data.Map as Map)"],
                      ["-distrust=" + INCR_CONTAINERS]]:
            with self.subTest(flags=flags), self.assertRaises(ValueError):
                self.translate(["-c", "M.hs", *flags])
        args = ["-c", "M.hs", "-trust", "containers"]
        self.assertEqual(self.translate(args), args)

    def test_haskell_doors_widen_capture_only(self):
        src = (ROOT / "native-hs/ghcd/GhcdMain.hs").read_text()
        self.assertIn("validPkgValue :: String -> Bool", src)
        self.assertIn("| validPkgValue v = Right v", src)
        self.assertIn("| validPkgValue n = invalidPkgName ns", src)
        # Re-emission rides the ordered frontend lane (addPackage):
        # the full renaming spelling stays one -package argument.
        self.assertIn('ccFrontendFlags c ++ ["-package", v]', src)
        backpack = src.split("validateBackpackRest ::")[1] \
            .split("Note [Goal 0037 --run production door]")[0]
        self.assertIn("validPkgName v", backpack)
        self.assertNotIn("validPkgValue", backpack)
        run = src.split("parseRunOpts ::")[1] \
            .split("Note [Cabal compiler queries]")[0]
        self.assertIn("validPkgName v", run)
        self.assertNotIn("validPkgValue", run)
        self.assertIn("validTrustPkgName v = validPkgName v", src)


class Ren205Installed(InstalledCompilerFixture):
    def compile_flags(self, name, src_text, flags, ok):
        land = self.workdir(name)
        (land / (name + ".hs")).write_text(src_text)
        args = production_argv(
            ["-c", name + ".hs", *flags, "-o", "Out.jar"],
            self.libexec / "boot.jar")
        return self.compile(self.ghc, args, "Out.jar", land, ok=ok)

    def test_positive_package01_compile(self):
        self.compile_flags("Package01", PKG01_SRC,
                           ["-hide-all-packages", "-XNoImplicitPrelude",
                            "-package", INCR_CONTAINERS], ok=True)

    def test_positive_package10_compile(self):
        self.compile_flags("Package10", PKG10_SRC,
                           ["-hide-all-packages", "-package", PKG10_FLAG],
                           ok=True)

    def test_positive_t24732_prime_alias_compiles(self):
        self.compile_flags("T24732", T24732_SRC,
                           ["-package", T24732_FLAG], ok=True)

    def test_negative_package09e_duplicate_alias_compile_fail(self):
        res = self.compile_flags("Package09e", PKG09E_SRC,
                                 ["-package", DUP_FLAG], ok=False)
        self.assertIn(b"Ambiguous", res.stdout + res.stderr)


if __name__ == "__main__":
    unittest.main()
