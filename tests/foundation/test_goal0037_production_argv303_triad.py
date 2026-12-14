#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""argv303: stock --make verbosity on synthesized -c with no -o.

Regression: explicit --make with no -o and no -v (multimod_compile /
multimod_compile_fail: Check07, overloadedrecfldsfail10, SafeLang12)
synthesized -c and stayed at capture's -v0, so the Compiling herald
was absent. Positive (+): one -v1 rides ahead of forwarded flags,
module and stem roots keep order, an explicit -v1/-v/-v2 is not
duplicated, and link / --entry / implicit-output argv is unchanged.
Negative (-): explicit -v0 stays quiet, a later -v0 is not clobbered,
direct -c, a bare root, and -fno-code gain no -v1, and glued -v,
duplicate --make, and a user implicit-output trigger still refuse.
"""
from __future__ import annotations
import os, sys, tempfile, unittest
from pathlib import Path
ROOT = Path(__file__).resolve().parents[2]
sys.path.insert(0, str(ROOT / "scripts"))
import unified_testsuite_argv as argv_mod  # noqa: E402
PREFIX = ["--make", "--target=jvm", "--rts-abi=production", "--boot-jar"]

class ProductionArgv303Test(unittest.TestCase):
    def setUp(self):
        tmp = tempfile.TemporaryDirectory(prefix="argv303-")
        self.addCleanup(tmp.cleanup)
        self.dir = Path(tmp.name)
        self.boot = self.dir / "boot.jar"
        self.boot.write_bytes(b"jar")
        self.old = Path.cwd()
        self.addCleanup(os.chdir, self.old)
        os.chdir(self.dir)
        for name in ("Check07", "SafeLang12", "SafeLang12_A",
                     "overloadedrecfldsfail10", "Main"):
            (self.dir / f"{name}.hs").write_text(f"module {name} where\n")
    def translate(self, args):
        return argv_mod.production_argv(list(args), self.boot)
    def tail(self, args):
        got = self.translate(args)
        self.assertEqual(got[:5], [*PREFIX, str(self.boot)])
        return got[5:]

    def test_regression_explicit_make_no_o_gains_one_v1(self):
        # Post-adapter multimod shape: --make, no -c, no -o, no -v.
        flags = ["-O0", "-dcore-lint", "-fdiagnostics-color=never",
                 "-Werror=compat"]
        got = self.tail(["--make", *flags, "Check07"])
        self.assertEqual(got, ["-c", "-v1", *flags, "Check07.hs"])
        self.assertEqual(got.count("-v1"), 1)
        self.assertNotIn("--entry", got)
        self.assertNotIn("--testsuite-implicit-output", got)
        stem = self.tail(["--make", "overloadedrecfldsfail10"])
        self.assertEqual(stem, ["-c", "-v1", "overloadedrecfldsfail10.hs"])
        safe = self.tail(["--make", "SafeLang12", "SafeLang12_A.hs"])
        self.assertEqual(safe, ["-c", "-v1", "SafeLang12.hs", "SafeLang12_A.hs"])

    def test_positive_user_level_link_and_entry_unchanged(self):
        # T20030_test6 already passes an explicit -v1; do not duplicate it.
        self.assertEqual(self.tail(["--make", "Main.hs", "-v1"]),
                         ["-c", "Main.hs", "-v1"])
        self.assertEqual(self.tail(["--make", "-v", "Main.hs"]),
                         ["-c", "-v", "Main.hs"])
        self.assertEqual(self.tail(["--make", "-v2", "-v2", "Main.hs"]),
                         ["-c", "-v2", "-v2", "Main.hs"])
        self.assertEqual(self.tail(["--make", "-c", "Main.hs"]),
                         ["-c", "Main.hs"])
        self.assertEqual(self.tail(["Main.hs", "-o", "app.jar"]),
                         ["--entry", "main", "Main.hs", "-o", "app.jar"])
        kept = self.tail(["--entry", "main", "Main.hs"])
        self.assertEqual(kept[:2], ["--entry", "main"])
        self.assertNotIn("-v1", kept)
        self.assertIn("--testsuite-implicit-output", kept)
        implicit = self.tail(["Main.hs", "-main-is", "Main.main"])
        self.assertEqual(implicit[:1], ["--entry"])
        self.assertNotIn("-c", implicit)
        self.assertNotIn("-v1", implicit)
        self.assertIn("--testsuite-implicit-output", implicit)

    def test_negative_quiet_lanes_and_refusals(self):
        self.assertEqual(self.tail(["--make", "-v0", "Main.hs"]),
                         ["-c", "-v0", "Main.hs"])
        # A later user -v0 must stay last; synthesized -v1 must not clobber it.
        quiet = self.tail(["--make", "-v1", "-v0", "Check07"])
        self.assertEqual(quiet, ["-c", "-v1", "-v0", "Check07.hs"])
        self.assertEqual(quiet.count("-v1"), 1)
        self.assertEqual(self.tail(["-c", "Main.hs"]), ["-c", "Main.hs"])
        self.assertEqual(self.tail(["Main.hs"]), ["-c", "Main.hs"])
        self.assertEqual(self.tail(["--make", "-fno-code", "Main.hs"]),
                         ["-c", "-fno-code", "Main.hs"])
        for args in (["--make", "-v01", "Main.hs"],
                     ["--make", "-v=1", "Main.hs"],
                     ["--make", "--make", "Main.hs"],
                     ["--make", "--testsuite-implicit-output", "Main.hs"],
                     ["-c", "Main.hs", "--testsuite-implicit-output=out"]):
            with self.subTest(args=args), self.assertRaises(ValueError):
                self.translate(args)

if __name__ == "__main__":
    unittest.main()
