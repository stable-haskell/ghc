#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Back211: adapter -O0 default must not displace leading --backpack."""
from __future__ import annotations
import sys, tempfile, unittest
from pathlib import Path
ROOT = Path(__file__).resolve().parents[2]; sys.path.insert(0, str(ROOT / "scripts"))
import ghc_testsuite_compiler_adapter as adapter  # noqa: E402
import unified_testsuite_argv as argv_mod  # noqa: E402
ALWAYS = ["-dcore-lint", "-dstg-lint", "-dcmm-lint", "-fno-dump-with-ways", "-no-user-package-db", "-rtsopts", "-fno-warn-missed-specialisations", "-fshow-warning-groups", "-fdiagnostics-color=never", "-fno-diagnostics-show-caret", "-fprint-error-index-links=never", "-Werror=compat", "-dno-debug-output"]
def tc_shape(stem):  # upstream backpack_typecheck (way normal): no -O token
    return ["--backpack", stem + ".bkp"] + ALWAYS + ["-fno-code", "-fwrite-interface", "-outputdir", stem + ".out"]
class Back211Test(unittest.TestCase):
    def setUp(self):
        tmp = tempfile.TemporaryDirectory(prefix="back211-"); self.addCleanup(tmp.cleanup)
        self.boot = Path(tmp.name) / "boot-archive.jar"; self.boot.write_bytes(b"jar")
    def adapter_tc(self, args):
        return adapter.compile_arguments(list(args), backpack_typecheck_lane=True)
    def produce(self, args):
        return argv_mod.production_argv(self.adapter_tc(args), self.boot)
    def test_regression_bkpreex02_no_opt_token(self):
        # Failing-first: adapter emitted ['-O0', '--backpack', ...],
        # which production_argv refuses (must head the lane).
        shape = tc_shape("bkpreex02")
        got = self.adapter_tc(shape)
        self.assertEqual(got[:3], ["--backpack", "bkpreex02.bkp", "-O0"])
        self.assertEqual(got, ["--backpack", "bkpreex02.bkp", "-O0"] + shape[2:])
        self.assertEqual(got.count("-O0"), 1)
        self.assertEqual(self.produce(shape),
                         ["--backpack", "--target=jvm", "--rts-abi=production",
                          "--boot-jar", str(self.boot), "bkpreex02.bkp",
                          "-outputdir", "bkpreex02.out", "-fno-code", "-O0",
                          *ALWAYS, "-fwrite-interface"])
    def test_positive_explicit_opt_not_duplicated(self):
        for opt in ("-O", "-O0", "-O1", "-O2"):
            with self.subTest(opt=opt):
                shape = tc_shape("bkp12")[:2] + [opt] + tc_shape("bkp12")[2:]
                self.assertEqual(self.adapter_tc(shape), shape)
                self.assertEqual(self.adapter_tc(shape).count("-O0"), 1 if opt == "-O0" else 0)
                out = self.produce(shape)
                self.assertIn(opt, out)
                if opt != "-O0":
                    self.assertNotIn("-O0", out)
        late = tc_shape("bkp12") + ["-O2"]  # explicit opt later in argv
        self.assertEqual(self.adapter_tc(late), late)
        self.assertNotIn("-O0", self.produce(late))
    def test_positive_ordinary_inputs_unchanged(self):
        self.assertEqual(adapter.compile_arguments(["-o", "prog", "Main.hs"]),
                         ["-O0", "-o", "prog", "Main.hs"])
        self.assertEqual(adapter.compile_arguments(["-O1", "-o", "prog", "Main.hs"]),
                         ["-O1", "-o", "prog", "Main.hs"])
        self.assertEqual(adapter.compile_arguments(["-c", "Main.hs"]),
                         ["-O0", "-c", "Main.hs"])
        # Native Backpack lane keeps its historical -O0 prepend.
        shape = tc_shape("bkp12")
        self.assertEqual(adapter.compile_arguments(shape, backpack_lane=True),
                         ["-O0", *shape])
    def test_negative_raw_production_misplaced_or_duplicated(self):
        shape = tc_shape("bkp12")
        cases = [["-O0", *shape], ["-fno-code", *shape],
                 ["--backpack", "bkp12.bkp", *shape],
                 [*shape, "--backpack", "bkp12.bkp"],
                 ["--backpack"], ["--backpack", "bkp12.bkp"],
                 shape + ["-O3"], shape + ["-o", "bkp12"]]
        for args in cases:
            with self.subTest(args=args), self.assertRaises(ValueError):
                argv_mod.production_argv(list(args), self.boot)
    def test_negative_adapter_misplaced_duplicated_malformed(self):
        shape = tc_shape("bkp12")
        cases = [["-O0", *shape], ["-fno-code", *shape],
                 ["--backpack", "bkp12.bkp", *shape],
                 ["--backpack"], ["--backpack", "-O0", *shape[2:]],
                 shape + ["-O3"], shape + ["bkp12.bkp"],
                 shape[:-2] + ["-outputdir=bkp12.out", "-fno-code"]]
        for args in cases:
            with self.subTest(args=args), self.assertRaises(adapter.AdapterError):
                self.adapter_tc(args)
if __name__ == "__main__":
    unittest.main()
