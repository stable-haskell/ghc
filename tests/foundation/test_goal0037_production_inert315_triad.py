#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Only the production argv translator is under test here.

Exercise native register allocation and object retention switches with
the real T22798, T23002 and T4114c shapes. Check exact spellings, root
and option order and the stricter Backpack path. The enclosing adapter
has its own flag policy.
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
INERT = ("-fregs-graph", "-keep-o-files", "-no-keep-o-files")
DEBUG_LEVELS = ("-g", "-g0", "-g1", "-g2", "-g3")


class Inert315Test(unittest.TestCase):
    def setUp(self):
        tmp = tempfile.TemporaryDirectory(prefix="inert315-")
        self.addCleanup(tmp.cleanup)
        self.dir = Path(tmp.name)
        self.boot = self.dir / "boot.jar"
        self.boot.write_bytes(b"jar")
        self.old = Path.cwd()
        self.addCleanup(os.chdir, self.old)
        os.chdir(self.dir)
        (self.dir / "Main.hs").write_text("module Main where\nmain :: IO ()\nmain = pure ()\n")

    def translate(self, args):
        return argv_mod.production_argv(list(args), self.boot)

    def tail(self, args):
        got = self.translate(args)
        self.assertEqual(got[:5], [*PREFIX, str(self.boot)])
        return got[5:]

    def test_regression_evidenced_shapes_translate(self):
        # T22798/T23002 (-fregs-graph), T4114c (-no-keep-o-files).
        self.assertEqual(self.tail(["-c", "Main.hs", "-fregs-graph"]),
                         ["-c", "Main.hs"])
        link = self.tail(["-o", "Prog", "Main.hs", "-no-keep-o-files"])
        self.assertEqual(link, ["--entry", "main", "-o", "Prog", "Main.hs"])
        # This translator does not classify debug information as inert.
        for tok in DEBUG_LEVELS:
            with self.subTest(tok=tok):
                with self.assertRaises(ValueError):
                    self.translate(["-c", "Main.hs", tok])

    def test_positive_all_spellings_strip_order_and_roots_intact(self):
        got = self.tail(["--make", "-O0", "Main.hs", *INERT, *INERT])
        # Plain --make takes the auto-link lane; flag order untouched.
        self.assertEqual(got, ["--entry", "main", "-O0", "Main.hs",
                               "--testsuite-auto-link"])
        for tok in INERT:
            self.assertNotIn(tok, got)
        # A stripped token never claims the following root as an operand.
        self.assertEqual(self.tail(["-fregs-graph", "Main.hs", "-keep-o-files"]),
                         ["-c", "Main.hs"])
        # -fno-code lane: token strips, typecheck-only mode preserved.
        nocode = self.tail(["Main.hs", "-fno-code", "-no-keep-o-files"])
        self.assertIn("-fno-code", nocode)
        self.assertNotIn("-no-keep-o-files", nocode)
        self.assertNotIn("--entry", nocode)

    def test_negative_near_spellings_and_semantic_neighbours_refuse(self):
        for tok in (*DEBUG_LEVELS, "-g4", "-g33", "-gx", "-g=1", "-g-1",
                    "-fregs-graph=x", "-fno-regs-graph", "-fregs-graphs",
                    "-keep-o-files=x", "-no-keep-o-files=x",
                    "-keep-o-file", "-fhpc", "-with-rtsopts=-G3"):
            with self.subTest(tok=tok):
                with self.assertRaises(ValueError):
                    self.translate(["-c", "Main.hs", tok])
        # Glued debug level behind a stripped token still refuses.
        with self.assertRaises(ValueError):
            self.translate(["-c", "Main.hs", "-fregs-graph", "-g3"])
        # Response-file tokens are not expanded at the door (adapter
        # glue expands them before this classifier): never stripped.
        (self.dir / "rsp.txt").write_text("-fregs-graph\n")
        with self.assertRaises(ValueError):
            self.translate(["-c", "Main.hs", "@rsp.txt"])

    def test_negative_backpack_door_keeps_refusing(self):
        with self.assertRaises(ValueError):
            self.translate(["--backpack", "m.bkp", "-outputdir", "m.out",
                            "-fno-code", "-fregs-graph"])


if __name__ == "__main__":
    unittest.main()
