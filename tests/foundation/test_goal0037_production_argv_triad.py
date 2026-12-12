#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Goal 0037 production argv triad (arg43): always flags, module
roots, -odir/-hidir/-o forms. Regression: ``production_argv``
refused the driver always-flags, ``--make`` module-name roots and
the GhcdMain ``-odir``/``-hidir``/attached-``-o`` spellings.
Positive (+): exact always-flag tokens preserved verbatim;
module roots resolve from ``-i`` dirs then cwd (``.hs`` before
``.lhs``, per GhcdMain ``resolveMakeImport``); dir flags and
attached ``-o`` preserved verbatim. Negative (-): unresolved or
malformed module roots, ``-o``/``--out-dir``/``-odir`` collisions
in either order, duplicates, empty/flag-like dir values, ``-o=``
and ``--odir``-attached spellings, and near-miss lint flags all
fail closed. Behavioural via public ``production_argv`` only."""
from __future__ import annotations
import os, sys, tempfile, unittest
from pathlib import Path
ROOT = Path(__file__).resolve().parents[2]; sys.path.insert(0, str(ROOT / "scripts"))
import unified_testsuite_argv as argv_mod  # noqa: E402
ALWAYS = ("-dcore-lint -dstg-lint -dcmm-lint -fno-dump-with-ways "
          "-no-user-package-db -rtsopts -fno-warn-missed-specialisations "
          "-fshow-warning-groups -fdiagnostics-color=never "
          "-fno-diagnostics-show-caret -fprint-error-index-links=never "
          "-Werror=compat -dno-debug-output").split()
PREFIX = ["--make", "--target=jvm", "--rts-abi=production", "--boot-jar"]

class ProductionArgvArg43Test(unittest.TestCase):
    def setUp(self):
        tmp = tempfile.TemporaryDirectory(prefix="argv-arg43-")
        self.addCleanup(tmp.cleanup)
        self.dir = Path(tmp.name)
        self.boot = self.dir / "boot-archive.jar"; self.boot.write_bytes(b"jar")
        self.old_cwd = Path.cwd(); self.addCleanup(os.chdir, self.old_cwd)
        os.chdir(self.dir)
        self.write("Lib.hs"); self.write("Main.hs")
    def write(self, rel):
        p = self.dir / rel; p.parent.mkdir(parents=True, exist_ok=True)
        p.write_text("module X where\n"); return p
    def translate(self, args):
        return argv_mod.production_argv(list(args), self.boot)

    def test_regression_always_flags_preserved_verbatim(self):
        got = self.translate([*ALWAYS, "-c", "Main.hs"])
        self.assertEqual(got[:5], [*PREFIX, str(self.boot)])
        self.assertEqual(got[5:], [*ALWAYS, "-c", "Main.hs"])
    def test_regression_module_roots_resolve_i_then_cwd(self):
        self.write("src/Foo.hs"); self.write("src/Pkg/Bar.lhs")
        self.write("Top.hs")
        got = self.translate(["--make", "-i", "src", "-c", "Foo", "Pkg.Bar", "Top"])
        self.assertEqual(got[5:], ["-i", "src", "-c", "src/Foo.hs",
                                   "src/Pkg/Bar.lhs", "Top.hs"])
        # A following -i still resolves an earlier module root.
        got = self.translate(["-c", "Foo", "-isrc"])
        self.assertEqual(got[5:], ["-c", "src/Foo.hs", "-isrc"])
    def test_positive_hs_before_lhs_and_i_before_cwd(self):
        self.write("src/Foo.hs"); self.write("src/Foo.lhs"); self.write("Foo.hs")
        self.assertIn("src/Foo.hs", self.translate(["-i", "src", "-c", "Foo"]))
        self.write("src/Only.lhs")
        self.assertIn("src/Only.lhs", self.translate(["-i", "src", "-c", "Only"]))
    def test_positive_dir_and_attached_o_forms(self):
        cases = [["-c", "Lib.hs", "-odir", "obj"],
                 ["-c", "Lib.hs", "-odir=obj", "-hidir", "hi"],
                 ["-c", "Lib.hs", "-odirObj", "-hidirHi"],
                 ["-c", "Lib.hs", "--odir", "obj", "--hidir=hi"],
                 ["-c", "Lib.hs", "--out-dir", "obj"],
                 ["-c", "Lib.hs", "-hidir", "hi", "-o", "Lib.o"]]
        for args in cases:
            with self.subTest(args=args):
                got = self.translate(args)
                self.assertEqual(got[:5], [*PREFIX, str(self.boot)])
                self.assertEqual(got[5:], args)
        got = self.translate(["-c", "Lib.hs", "-oLib.o"])
        self.assertEqual(got[5:], ["-c", "Lib.hs", "-oLib.o"])
        self.assertNotIn("--entry", got)
        got = self.translate(["Main.hs", "-oapp.jar"])
        self.assertIn("-oapp.jar", got); self.assertEqual(got.count("--entry"), 1)
    def test_negative_module_roots_fail_closed(self):
        for args in (["-c", "Missing"], ["-c", "lower"], ["-c", "Foo..Bar"],
                     ["-c", "Foo."], ["-c", ".Foo"], ["-c", "Foo/Bar"],
                     ["-i", "src", "-c", "Missing"]):
            with self.subTest(args=args), self.assertRaises(ValueError):
                self.translate(args)
    def test_negative_dir_collisions_duplicates_and_spellings(self):
        cases = [["-c", "Lib.hs", "-o", "Lib.o", "-odir", "obj"],
                 ["-c", "Lib.hs", "-odir", "obj", "-oLib.o"],
                 ["-c", "Lib.hs", "--out-dir", "obj", "-odir", "obj"],
                 ["-c", "Lib.hs", "-odir", "a", "-odir", "b"],
                 ["-c", "Lib.hs", "-hidir", "a", "--hidir=b"],
                 ["-c", "Lib.hs", "--out-dir=a", "--out-dir", "b"],
                 ["Main.hs", "-oapp", "-ob"],
                 ["-c", "Lib.hs", "-o=Lib.o"],
                 ["-c", "Lib.hs", "--odirObj"],
                 ["-c", "Lib.hs", "-odir"],
                 ["-c", "Lib.hs", "-odir="],
                 ["-c", "Lib.hs", "-odir", "-hidir"],
                 ["-c", "Lib.hs", "-dcore-lintx"],
                 ["-c", "Lib.hs", "-fdiagnostics-color=always"],
                 ["-c", "Lib.hs", "-oLib.hs"]]
        for args in cases:
            with self.subTest(args=args), self.assertRaises(ValueError):
                self.translate(args)

if __name__ == "__main__":
    unittest.main()
