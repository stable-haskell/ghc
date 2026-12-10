# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk ptd. ltd.
"""Triad (W271): MHU/T20030 driver flags in the testsuite adapter.

Regression: ``driver/multipleHomeUnits`` lanes (``--make -unit @file
<dummy>.hs``, sourceless makefile lanes, ``t25139`` working-dir
units) and ``driver/T20030`` multimod rows failed the adapter seam:
bare ``@args.rsp`` response files and ``-unit=@file`` refused, and a
sourceless ``--make`` unit lane refused for want of a source.
Positive: those exact shapes now ride (response words expand through
the same classifier; ``-unit @file`` values never expand; sourceless
unit lanes ride; ``--make`` restores). Negative: missing/cyclic/
traversing response files, bad ``-unit=`` payloads, and a bare
sourceless ``--make`` still refuse fail-closed.
"""
import importlib.util
import os
import shutil
import sys
import tempfile
import unittest
from pathlib import Path

REPO = Path(__file__).resolve().parents[2]
sys.path.insert(0, str(REPO / "scripts"))
_spec = importlib.util.spec_from_file_location(
    "ghc_testsuite_compiler_adapter_w271",
    REPO / "scripts" / "ghc_testsuite_compiler_adapter.py")
ad = importlib.util.module_from_spec(_spec)
sys.modules[_spec.name] = ad
_spec.loader.exec_module(ad)


class MhuDriverFlagsTriad(unittest.TestCase):
    def setUp(self):
        self._cwd = os.getcwd()
        self.root = Path(tempfile.mkdtemp(prefix="w271-"))
        (self.root / "t25139").mkdir()
        (self.root / "unitA").write_text("-i -i./a A -this-unit-id a\n")
        (self.root / "t25139/u1").write_text(
            "A A2\n-this-unit-id u1\n-working-dir t25139\n-i\n-iu1src\n")
        os.chdir(self.root)
        self.addCleanup(self._restore)

    def _restore(self):
        os.chdir(self._cwd)
        shutil.rmtree(self.root, ignore_errors=True)

    def compile(self, argv):
        return ad.restore_no_link_make(argv, ad.compile_arguments(list(argv)))

    def test_regression_mhu_single_and_multi(self):
        got = self.compile(["--make", "-unit", "@unitA",
                            "multipleHomeUnits_single1.hs",
                            "-fhide-source-paths", "-v0"])
        self.assertEqual(got, ["--make", "-O0", "-unit", "@unitA",
                               "multipleHomeUnits_single1.hs",
                               "-fhide-source-paths", "-v0"])
        got = self.compile(["--make", "-unit", "@unitA", "-unit", "@unitB",
                            "multipleHomeUnits001.hs", "-fhide-source-paths"])
        self.assertIn("-unit", got)
        self.assertIn("@unitB", got)

    def test_regression_mhu_sourceless_and_working_dir(self):
        got = self.compile(["--make", "-unit", "@t25139/u1", "-v0"])
        self.assertEqual(got, ["--make", "-O0", "-unit", "@t25139/u1", "-v0"])
        got = self.compile(["-unit", "@unitA", "-v0"])  # makefile lane
        self.assertEqual(got[0], "--make")
        self.assertIn("-unit", got)

    def test_positive_response_file_and_unit_eq(self):
        (self.root / "args.rsp").write_text(
            "--make -unit @t25139/u1 -working-dir=t25139 T25139.hs -v0\n")
        got = self.compile(["@args.rsp"])
        self.assertEqual(got[0], "--make")
        self.assertIn("@t25139/u1", got)
        self.assertIn("-working-dir=t25139", got)
        got = self.compile(["--make", "-unit=@unitA", "Main.hs"])
        self.assertIn("-unit", got)
        self.assertIn("@unitA", got)
        self.assertNotIn("-unit=@unitA", got)

    def test_positive_t20030_multimod(self):
        got = self.compile(["--make", "I.hs", "K.hs", "-v1"])
        self.assertEqual(got, ["--make", "-O0", "I.hs", "K.hs", "-v1"])

    def test_negative_response_files_refuse(self):
        with self.assertRaises(ad.AdapterError):
            ad.compile_arguments(["@nope.rsp"])
        (self.root / "a.rsp").write_text("@b.rsp\n")
        (self.root / "b.rsp").write_text("@a.rsp\n")
        with self.assertRaises(ad.AdapterError) as ctx:
            ad.compile_arguments(["@a.rsp"])
        self.assertIn("cycle", str(ctx.exception))
        with self.assertRaises(ad.AdapterError):
            ad.compile_arguments(["@../esc.rsp"])

    def test_negative_bad_unit_and_sourceless_make_refuse(self):
        for argv in (["--make", "-unit=@/abs", "Main.hs"],
                     ["--make", "-unit=", "Main.hs"],
                     ["--make", "-unit", "@/abs", "Main.hs"],
                     ["--make"],
                     ["--make", "-working-dir", "../up", "Main.hs"]):
            with self.subTest(argv=argv):
                with self.assertRaises(ad.AdapterError):
                    ad.compile_arguments(list(argv))


if __name__ == "__main__":
    unittest.main()
