#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Only the production argv translator is under test here.

Driver T12752pass carries the joined CPP define ``-DSHOULD_PASS=1``
beside ``-Wcpp-undef``; the adapter and GhcdMain's ``cppDefineFlag``
already admit that token, so this door must forward it verbatim on
Haskell sources and refuse every malformed neighbour fail-closed.
"""
from __future__ import annotations

import os
import sys
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
sys.path.insert(0, str(ROOT / "scripts"))
import unified_testsuite_argv as argv_mod  # noqa: E402

PREFIX = ["--make", "--target=jvm", "--rts-abi=production", "--boot-jar"]

INVALID = (
    "-D", "-U", "-D=1", "-D1FOO", "-DFOO-BAR=1", "-DFOO=",
    "-DFOO=a b", "-DFOO=a\tb", "-DFOO=a\rb", "-DFOO=a\x01b",
    "-DFOO=a\x7fb", "-U1X", "-UFOO-BAR",
    # GhcdMain's cppDefineFlag rejects a payload on -U even though
    # the adapter grammar alone admits one: the intersection refuses.
    "-UFOO=1",
    "--define=FOO", "-dFOO",
)


class Cpp337Test(unittest.TestCase):
    def setUp(self):
        tmp = tempfile.TemporaryDirectory(prefix="cpp337-")
        self.addCleanup(tmp.cleanup)
        self.dir = Path(tmp.name)
        self.boot = self.dir / "boot.jar"
        self.boot.write_bytes(b"jar")
        self.old = Path.cwd()
        self.addCleanup(os.chdir, self.old)
        os.chdir(self.dir)
        (self.dir / "Main.hs").write_text(
            "module Main where\nmain :: IO ()\nmain = pure ()\n")

    def translate(self, args):
        return argv_mod.production_argv(list(args), self.boot)

    def tail(self, args):
        got = self.translate(args)
        self.assertEqual(got[:5], [*PREFIX, str(self.boot)])
        return got[5:]

    def test_regression_t12752pass_shape_translates(self):
        # Upstream driver:T12752pass (compile, -DSHOULD_PASS=1
        # -Wcpp-undef): refused as unsupported before this fix.
        self.assertEqual(
            self.tail(["-c", "Main.hs", "-DSHOULD_PASS=1", "-Wcpp-undef"]),
            ["-c", "Main.hs", "-DSHOULD_PASS=1", "-Wcpp-undef"])

    def test_positive_joined_forms_order_and_lanes(self):
        # No-value define, value carrying '=' and punctuation, and
        # an undef, repeats included, all verbatim in argv order.
        self.assertEqual(
            self.tail(["-c", "Main.hs", "-DALPHA", "-DBETA=a=b",
                       "-UGAMMA", "-DBETA=(x,y)"]),
            ["-c", "Main.hs", "-DALPHA", "-DBETA=a=b",
             "-UGAMMA", "-DBETA=(x,y)"])
        # Module-name root resolves to the same Haskell source.
        self.assertEqual(self.tail(["-DX=1", "-c", "Main"]),
                         ["-DX=1", "-c", "Main.hs"])
        # Executable link lane.
        self.assertEqual(
            self.tail(["-o", "Prog", "Main.hs", "-DSHOULD_PASS=1"]),
            ["--entry", "main", "-o", "Prog", "Main.hs", "-DSHOULD_PASS=1"])
        # Plain --make auto-link lane keeps the token with the root.
        self.assertEqual(
            self.tail(["--make", "Main.hs", "-DX=1"]),
            ["--entry", "main", "Main.hs", "-DX=1",
             "--testsuite-auto-link"])
        # -fno-code typecheck lane: token rides, no entry synthesized.
        nocode = self.tail(["Main.hs", "-fno-code", "-DX=1"])
        self.assertIn("-fno-code", nocode)
        self.assertIn("-DX=1", nocode)
        self.assertNotIn("--entry", nocode)

    def test_negative_invalid_joined_forms_refuse(self):
        for tok in INVALID:
            with self.subTest(tok=tok):
                with self.assertRaises(ValueError):
                    self.translate(["-c", "Main.hs", tok])

    def test_negative_pair_foreign_and_backpack_refuse(self):
        # AnySuffix defines consume no separate token: pair forms
        # refuse instead of claiming the following word.
        for args in (["-c", "Main.hs", "-D", "FOO=1"],
                     ["-c", "Main.hs", "-U", "FOO"],
                     ["-c", "Main.hs", "-D", "FOO"]):
            with self.subTest(args=args):
                with self.assertRaises(ValueError):
                    self.translate(args)
        # Haskell sources only: no source, or a foreign root beside
        # the define, refuses.
        for args in (["-c", "-DSHOULD_PASS=1"],
                     ["-c", "Main.hs", "-DX=1", "Other.c"],
                     ["-c", "Main.hs", "-DX=1", "Other.cmm"]):
            with self.subTest(args=args):
                with self.assertRaises(ValueError):
                    self.translate(args)
        # The Backpack door keeps refusing joined defines unchanged.
        with self.assertRaises(ValueError):
            self.translate(["--backpack", "m.bkp", "-outputdir", "m.out",
                            "-fno-code", "-DX=1"])


if __name__ == "__main__":
    unittest.main()
