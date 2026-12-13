#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Prim-bounds marker on the real ghc (typed198).

Regression: upstream CheckBoundsReadWord64Array (-fcheck-prim-bounds,
exit 134) died at production_argv/GhcdMain -- neither spelling was
preserved, so no JarMain marker was ever baked on this lane.
Positive: in-bounds reads run clean with the marker; last-wins
-f/-fno- sequences preserve order end to end. Negative: misspellings
refuse at adapter and production_argv, malformed markers refuse in
the wrapper probe, and -fno-code never links an executable marker.
"""
import sys
import tempfile
import unittest
import zipfile
from pathlib import Path

from tests.foundation.test_goal0037_production_installedcold78_triad import (
    InstalledCompilerFixture,
)

ROOT = Path(__file__).resolve().parents[2]
sys.path.insert(0, str(ROOT / "scripts"))
import ghc_testsuite_compiler_adapter as adapter  # noqa: E402
import ghc_testsuite_target_wrapper as wrapper  # noqa: E402
from unified_testsuite_argv import production_argv  # noqa: E402

MARKER = "META-INF/ghc-jvm-check-prim-bounds"
ON, OFF = "-fcheck-prim-bounds", "-fno-check-prim-bounds"
OOB_SRC = """{-# LANGUAGE UnboxedTuples #-}
{-# LANGUAGE MagicHash #-}
module Main where
import GHC.Exts
import GHC.IO
main :: IO ()
main = do
    IO $ \\s0 ->
      case newByteArray# 23# s0 of
        (# s1, marr #) ->
          case readWord64Array# marr (-1#) s1 of
            (# s2, _n #) -> (# s2, () #)
"""
OK_SRC = OOB_SRC.replace("(-1#)", "(0#)")


def toggles(argv): return [a for a in argv if a in (ON, OFF)]


class PrimBoundsUnit(unittest.TestCase):
    def setUp(self):
        tmp = tempfile.TemporaryDirectory()
        self.addCleanup(tmp.cleanup)
        self.boot = Path(tmp.name) / "boot.jar"
        self.boot.write_bytes(b"jar")

    def test_regression_both_spellings_preserved_in_order(self):
        args = ["Main.hs", ON, OFF, ON, "-o", "Out.jar"]
        self.assertEqual(toggles(adapter.compile_arguments(args)),
                         [ON, OFF, ON])
        self.assertEqual(production_argv(args, self.boot)[5:], ["--entry", "main", *args])
        solo = ["Main.hs", OFF, "-o", "O.jar"]
        self.assertEqual(production_argv(solo, self.boot)[5:], ["--entry", "main", *solo])

    def test_positive_haskell_doors_fold_last_wins_and_bake_marker(self):
        ghcd = (ROOT / "native-hs/ghcd/GhcdMain.hs").read_text()
        for needle in (f'"{ON}"', f'"{OFF}"', "primBoundsVerdict",
                       'step _ "-fcheck-prim-bounds" = True',
                       'step _ "-fno-check-prim-bounds" = False',
                       "packageProductionExecutableSnapshotWithPrimBounds"):
            with self.subTest(needle=needle):
                self.assertIn(needle, ghcd)
        self.assertEqual(
            ghcd.count("packageProductionExecutableSnapshotWithPrimBounds"), 3)
        pkg = (ROOT / "native-hs/mstg/JvmProductionExecutable.hs").read_text()
        for needle in (MARKER, '"check-prim-bounds\\n"',
                       "already carries a prim-bounds marker",
                       "productionEntryRowsWithPrimBounds"):
            with self.subTest(needle=needle):
                self.assertIn(needle, pkg)

    def test_negative_misspellings_refuse_everywhere(self):
        bad = ["-fcheck-prim-bound", "-fcheck-prim-bounds=1",
               "-fno-check-prim-boundsx", "-fcheck_prim_bounds",
               "-fno-check-prim-bound", "-check-prim-bounds"]
        for flag in bad:
            with self.subTest(flag=flag), \
                    self.assertRaises(adapter.AdapterError):
                adapter.compile_arguments(["Main.hs", flag, "-o", "Out.jar"])
            with self.subTest(flag=flag), self.assertRaises(ValueError):
                production_argv(["Main.hs", flag, "-o", "Out.jar"], self.boot)

    def test_negative_malformed_marker_refuses_wrapper_probe(self):
        jar = self.boot.with_name("bad.jar")
        with zipfile.ZipFile(jar, "w") as z:
            z.writestr(MARKER, b"check-prim-bounds")  # missing newline
        with self.assertRaises(wrapper.Refused):
            wrapper.prim_bounds_jvm_opts(str(jar))
        with zipfile.ZipFile(jar, "w") as z:
            z.writestr(MARKER, b"check-prim-bounds\n")
            z.writestr(MARKER, b"check-prim-bounds\n")
        with self.assertRaises(wrapper.Refused):
            wrapper.prim_bounds_jvm_opts(str(jar))

    def test_negative_fno_code_lane_links_no_executable(self):
        out = production_argv(["-fno-code", ON, "Main.hs"], self.boot)
        self.assertIn(ON, out)  # validated frontend state, never dropped
        self.assertNotIn("--entry", out)
        self.assertNotIn("-o", out)


class RealPrimBounds(InstalledCompilerFixture):
    def build(self, name, src, flags):
        land = self.workdir(name)
        (land / "Main.hs").write_text(src)
        args = production_argv(["Main.hs", *flags, "-o", "Out.jar"],
                               self.libexec / "boot.jar")
        self.compile(self.ghc, args, "Out.jar", land, ok=True)
        jar = land / "Out.jar"
        with zipfile.ZipFile(jar) as z:
            return jar, z.namelist(), (
                z.read(MARKER) if MARKER in z.namelist() else None)

    def test_regression_oob_with_flag_traps_134(self):
        jar, names, marker = self.build("PBReg", OOB_SRC, [ON])
        self.assertEqual(marker, b"check-prim-bounds\n")
        self.assertEqual(self.run_jar(jar).returncode, 134)

    def test_positive_in_bounds_with_flag_runs_clean(self):
        jar, _names, marker = self.build("PBOk", OK_SRC, [ON])
        self.assertEqual(marker, b"check-prim-bounds\n")
        self.assertEqual(self.run_jar(jar).returncode, 0)

    def test_positive_unflagged_and_last_wins_off_exit_4_no_marker(self):
        for name, flags in (("PBOff", []), ("PBLastOff", [ON, OFF])):
            jar, names, marker = self.build(name, OOB_SRC, flags)
            self.assertIsNone(marker, flags)
            self.assertEqual(names.count(MARKER), 0, flags)
            self.assertEqual(self.run_jar(jar).returncode, 4, flags)

    def test_positive_last_wins_on_traps_134(self):
        jar, _names, marker = self.build("PBLastOn", OOB_SRC, [OFF, ON])
        self.assertEqual(marker, b"check-prim-bounds\n")
        self.assertEqual(self.run_jar(jar).returncode, 134)


if __name__ == "__main__":
    unittest.main()
