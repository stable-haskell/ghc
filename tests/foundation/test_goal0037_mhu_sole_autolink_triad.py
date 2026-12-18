#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Triad for the sole-unit MHU auto-link entry selection.

Regression: ``multipleHomeUnits_target-file-path`` (one frozen unit
``-working-dir p1 Main.hs -this-unit-id p1-0 -this-package-name p1``
under outer ``--make -unit @unitP1 -fhide-source-paths``) elaborated
to the synthesized compile-only lane, printing only
``[1 of 1] Compiling Main`` where pinned ``doMake`` links
``[2 of 2] Linking p1/Main``.  Exit was 0, so the missing link step
was silent.
Positive (+): that sole-unit shape (and each identity spelling
alone, pair or ``=``) now elaborates to the graph-selected
auto-link argv: ``--entry main`` plus ``--testsuite-auto-link``,
no synthesized ``-c``/``-v1`` and no implicit-output trigger, with
every unit token preserved for the pinned session.  GhcdMain then
links only when the one pinned graph has ``Main`` (output from the
main source path) and takes the per-root no-link path otherwise.
Retained lanes stay put: plain ``--make`` with the same identities
and no ``-unit`` keeps synthesized ``-c`` (argv303), and a sole
unit with explicit ``-o`` keeps its explicit-output link.
Negative (-): sole units carrying ``-reexported-module`` /
``-hidden-module`` / ``-no-hs-main``, an outer ``-c``/``-no-link``,
a hand-supplied auto-link trigger, or a duplicate
``-this-unit-id`` never take the knob lane; multi-unit lanes keep
the frozen compile-only graph lane.
"""
import os, sys, tempfile, unittest
from pathlib import Path
REPO = Path(__file__).resolve().parents[2]
sys.path.insert(0, str(REPO / "scripts"))
import ghc_testsuite_compiler_adapter as ad  # noqa: E402
import unified_testsuite_argv as argv_mod  # noqa: E402

AUTO = "--testsuite-auto-link"
IMPLICIT = "--testsuite-implicit-output"
BEGIN = "--ghc-jvm-mhu-unit-begin"


class MhuSoleAutoLinkTriad(unittest.TestCase):
    def setUp(self):
        self.td = tempfile.TemporaryDirectory(); self.addCleanup(self.td.cleanup)
        self.root = Path(self.td.name); self.boot = self.root / "boot.jar"
        self.boot.write_bytes(b"x")
        (self.root / "Foo.hs").write_text("module Foo where\nx = 1\n")
        (self.root / "Main.hs").write_text("module Main where\nmain = return ()\n")
        (self.root / "p1").mkdir()
        (self.root / "p1" / "Main.hs").write_text(
            "module Main where\nmain = return ()\n")
        (self.root / "c").mkdir()
        (self.root / "c" / "C.hs").write_text(
            "module Main where\nmain = return ()\n")
        self._cwd = os.getcwd(); os.chdir(self.root); self.addCleanup(os.chdir, self._cwd)

    def unit(self, name, text):
        (self.root / name).write_text(text)

    def elaborate(self, argv):
        return ad._mhu_elaborate(list(argv), self.boot)

    def sole(self, unit_text, outer=("--make", "-fhide-source-paths")):
        self.unit("unitSole", unit_text)
        tr = self.elaborate([*outer, "-unit", "@unitSole"])
        self.assertEqual(len(tr), 1)
        return tr[0]

    def test_regression_target_file_path_shape_takes_auto_link(self):
        # Pre-fix: synthesized "-c -v1", no entry, no link step.
        argv = self.sole(
            "-working-dir p1 Main.hs -this-unit-id p1-0 "
            "-this-package-name p1",
            outer=("--make", "-fhide-source-paths",
                   "multipleHomeUnits_target-file-path.hs"))
        self.assertIn(AUTO, argv)
        self.assertIn("--entry", argv)
        self.assertNotIn("-c", argv)
        self.assertNotIn("-v1", argv)
        self.assertNotIn(IMPLICIT, argv)
        self.assertNotIn(BEGIN, argv)
        for tok in ("-working-dir", "p1", "Main.hs", "-this-unit-id",
                    "p1-0", "-this-package-name", "-fhide-source-paths"):
            self.assertIn(tok, argv)

    def test_positive_each_identity_spelling_takes_auto_link(self):
        for text in ("Foo.hs -this-unit-id a",
                     "Foo.hs -this-package-name a",
                     "Foo.hs -this-unit-id=p1-0 -this-package-name=p1",
                     "-working-dir=p1 Main.hs -this-unit-id p1-0"):
            with self.subTest(text=text):
                argv = self.sole(text)
                self.assertIn(AUTO, argv)
                self.assertNotIn("-c", argv)
                self.assertNotIn(IMPLICIT, argv)

    def test_positive_retained_lanes_unchanged(self):
        # Plain --make (no -unit): identities keep synthesized -c.
        got = argv_mod.production_argv(
            ["--make", "-this-unit-id", "p1-0",
             "-this-package-name", "p1", "Main.hs"], self.boot)
        self.assertEqual(got[5:], ["-c", "-v1", "-this-unit-id", "p1-0",
                                   "-this-package-name", "p1", "Main.hs"])
        # Sole unit with explicit -o: explicit-output link, no auto.
        argv = self.sole("-i c/C.hs -o ./c/C -this-unit-id c")
        self.assertNotIn(AUTO, argv)
        self.assertNotIn(IMPLICIT, argv)
        self.assertIn("-o", argv)

    def test_negative_retained_exclusions_never_take_knob_lane(self):
        cases = [
            ("Foo.hs -this-unit-id a -reexported-module Foo", ()),
            ("Foo.hs -this-unit-id a -hidden-module Foo", ()),
            ("Foo.hs -this-unit-id a -no-hs-main", ()),
            ("Foo.hs -this-unit-id a", ("-c",)),
            ("Foo.hs -this-unit-id a", ("-no-link",)),
        ]
        for text, extra in cases:
            with self.subTest(text=text, extra=extra):
                argv = self.sole(text, outer=("--make", *extra))
                self.assertNotIn(AUTO, argv)
                self.assertIn("-c", argv)
        # Hand-supplied trigger and duplicate identity refuse.
        self.unit("unitSole", "Foo.hs -this-unit-id a")
        with self.assertRaises(ad.AdapterError):
            self.elaborate(["--make", AUTO, "-unit", "@unitSole"])
        self.unit("unitSole",
                  "Foo.hs -this-unit-id a -this-unit-id b")
        with self.assertRaises(ad.AdapterError):
            self.elaborate(["--make", "-unit", "@unitSole"])

    def test_negative_multiunit_lane_keeps_frozen_compile_only(self):
        self.unit("unitA", "Foo.hs -this-unit-id a -this-package-name a")
        self.unit("unitB", "Foo.hs -this-unit-id b -package-id a")
        (argv,) = self.elaborate(
            ["--make", "-unit", "@unitA", "-unit", "@unitB",
             "-fhide-source-paths"])
        self.assertIn(BEGIN, argv)
        self.assertIn("-c", argv)
        self.assertNotIn(AUTO, argv)


if __name__ == "__main__":
    unittest.main()
