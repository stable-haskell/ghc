#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Goal 0037 namedargv108 triad: -this-unit-id on sole-unit links.

Regression: a real single-unit executable link carrying an explicit
``-this-unit-id`` (upstream ``T23613`` direct ``-o`` link, and the
``multipleHomeUnits_single3`` ``-unit @unitC`` lane whose unit file
carries ``-o ./c/C -this-unit-id c``) refused at the production argv
door ("link/entry argv takes no home-unit identity") even though the
sole home unit is exactly the unit the pinned session captures.
Positive (+): pair/``=``/joined-``-o`` spellings and ``-main-is``
beside an explicit ``-o`` ride verbatim onto the ``--entry main``
link lane (no synthesized ``-c``, no implicit-output trigger); the
single-unit MHU lane elaborates to one real link with ``-o ./c/C``
preserved. Negative (-): implicit-output links (``--entry`` /
``-main-is`` with no ``-o``), duplicates, malformed values, output
naming a source, ``-o``/``-odir`` collisions, ``-fno-code -o``, and
multi-unit link lanes (including a cross-unit substitution where
only one unit links) refuse fail-closed. Compile-only and plain
``--make`` synthesized-``-c`` shapes keep their legacy admission.
No wire change: the validated unit operand rides verbatim for the
driver's exact owner checks; upstream expectations are untouched.
"""
from __future__ import annotations
import os, sys, tempfile, unittest
from pathlib import Path
ROOT = Path(__file__).resolve().parents[2]
sys.path.insert(0, str(ROOT / "scripts"))
import unified_testsuite_argv as argv_mod  # noqa: E402
import ghc_testsuite_compiler_adapter as adapter  # noqa: E402
PREFIX = ["--make", "--target=jvm", "--rts-abi=production", "--boot-jar"]
MAIN = "module Main where\nmain :: IO ()\nmain = return ()\n"
class NamedArgv108Test(unittest.TestCase):
    def setUp(self):
        tmp = tempfile.TemporaryDirectory(prefix="named108-")
        self.addCleanup(tmp.cleanup)
        self.dir = Path(tmp.name)
        self.boot = self.dir / "boot.jar"; self.boot.write_bytes(b"jar")
        self.old_cwd = Path.cwd(); self.addCleanup(os.chdir, self.old_cwd)
        os.chdir(self.dir)
        (self.dir / "Main.hs").write_text(MAIN)
    def translate(self, args):
        return argv_mod.production_argv(list(args), self.boot)
    def elaborate(self, forwarded):
        return adapter._mhu_elaborate(
            adapter._production_strip_inert(list(forwarded)), self.boot)
    def unit_file(self, name, text):
        (self.dir / name).write_text(text)
    # Regression: exact failing-first shapes from the live lanes.
    def test_regression_direct_explicit_output_link(self):
        got = self.translate(["-this-unit-id=foo", "Main.hs", "-o", "T23613"])
        self.assertEqual(got[:5], [*PREFIX, str(self.boot)])
        self.assertIn("--entry", got)
        self.assertIn("-this-unit-id=foo", got)
        self.assertEqual(got[got.index("-o") + 1], "T23613")
        self.assertNotIn("-c", got)
        self.assertNotIn("--testsuite-implicit-output", got)
    def test_regression_mhu_single_unit_file_link(self):
        (self.dir / "c").mkdir()
        (self.dir / "c/C.hs").write_text(MAIN)
        self.unit_file("unitC", "-i c/C.hs -o ./c/C -this-unit-id c\n")
        got = self.elaborate(["--make", "-unit", "@unitC",
                              "-fhide-source-paths"])
        self.assertEqual(len(got), 1)
        self.assertEqual(got[0][:5], [*PREFIX, str(self.boot)])
        self.assertIn("--entry", got[0])
        self.assertEqual(got[0][got[0].index("-o") + 1], "./c/C")
        self.assertIn("-this-unit-id", got[0])
        self.assertEqual(got[0][got[0].index("-this-unit-id") + 1], "c")
        self.assertIn("c/C.hs", got[0])
        self.assertNotIn("-c", got[0][5:])
    # Positive boundary spellings.
    def test_positive_pair_and_joined_output_spellings(self):
        got = self.translate(["--make", "-this-unit-id", "me",
                              "Main.hs", "-oapp.jar"])
        self.assertIn("--entry", got)
        self.assertIn("-oapp.jar", got)
        self.assertEqual(got[got.index("-this-unit-id") + 1], "me")
    def test_positive_main_is_beside_explicit_output(self):
        got = self.translate(["-main-is", "Main.main",
                              "-this-unit-id", "c", "Main.hs", "-o", "app"])
        self.assertIn("--entry", got)
        self.assertIn("-main-is", got)
        self.assertEqual(got[got.index("-o") + 1], "app")
    def test_positive_compile_only_shapes_retained(self):
        got = self.translate(["-c", "-this-unit-id", "me", "Main.hs"])
        self.assertNotIn("--entry", got)
        got = self.translate(["--make", "-this-unit-id", "main", "Main.hs"])
        self.assertEqual(got[5:], ["-c", "-v1", "-this-unit-id", "main",
                                   "Main.hs"])
    def test_positive_rts_payload_is_not_a_unit_claim(self):
        got = self.translate(["+RTS", "-this-unit-id", "-RTS",
                              "Main.hs", "-o", "app"])
        self.assertIn("+RTS", got)
        self.assertIn("--entry", got)
    def test_positive_with_rtsopts_not_stripped_on_link(self):
        stripped = adapter._production_strip_inert(
            ["-o", "app", "-this-unit-id", "me", "Main.hs",
             "-with-rtsopts=-K1"])
        self.assertIn("-with-rtsopts=-K1", stripped)
    def test_positive_multiunit_compile_only_retained(self):
        # Behavioural correction (MHU initMulti lane): compile-only
        # multi-unit lanes now take one same-session graph
        # invocation with both units frozen inline, never a
        # per-unit split (progress/ordering are GHC's own).
        self.unit_file("uA", "Main.hs -this-unit-id a\n")
        self.unit_file("uB", "Main.hs -this-unit-id b\n")
        got = self.elaborate(["--make", "-unit", "@uA", "-unit", "@uB"])
        self.assertEqual(len(got), 1)
        self.assertEqual(got[0].count("--ghc-jvm-mhu-unit-begin"), 2)
        self.assertNotIn("-o", got[0])
    # Negative shapes.
    def test_negative_implicit_output_links_refuse(self):
        for args in (["-this-unit-id=me", "--entry", "main", "Main.hs"],
                     ["-this-unit-id=me", "-main-is", "Main.main",
                      "Main.hs"]):
            with self.subTest(args=args), self.assertRaises(ValueError):
                self.translate(args)
    def test_negative_duplicate_and_malformed_beside_output_refuse(self):
        for args in (["-this-unit-id", "me", "-this-unit-id=you",
                      "Main.hs", "-o", "app"],
                     ["-this-unit-id=", "Main.hs", "-o", "app"],
                     ["-this-unit-id=a/b", "Main.hs", "-o", "app"],
                     ["-this-unit-id=@me", "Main.hs", "-o", "app"],
                     ["-this-unit-id", "Main.hs", "-o", "app"]):
            with self.subTest(args=args), self.assertRaises(ValueError):
                self.translate(args)
    def test_negative_output_checks_preserved(self):
        for args in (["-this-unit-id", "me", "Main.hs", "-o", "Main.hs"],
                     ["-this-unit-id", "me", "Main.hs", "-o", "app",
                      "-odir", "out"],
                     ["-fno-code", "-this-unit-id=me", "Main.hs",
                      "-o", "app"]):
            with self.subTest(args=args), self.assertRaises(ValueError):
                self.translate(args)
    def test_negative_multiunit_link_refuses(self):
        self.unit_file("uA", "Main.hs -o ./a/A -this-unit-id a\n")
        self.unit_file("uB", "Main.hs -o ./b/B -this-unit-id b\n")
        with self.assertRaises(adapter.AdapterError):
            self.elaborate(["--make", "-unit", "@uA", "-unit", "@uB"])
    def test_negative_multiunit_cross_unit_link_refuses(self):
        self.unit_file("uA", "Main.hs -o ./a/A -this-unit-id a\n")
        self.unit_file("uB", "Main.hs -this-unit-id b\n")
        with self.assertRaises(adapter.AdapterError):
            self.elaborate(["--make", "-unit", "@uA", "-unit", "@uB"])
    def test_negative_multiunit_duplicate_ids_refuse(self):
        self.unit_file("uA", "Main.hs -o ./a/A -this-unit-id a\n")
        self.unit_file("uB", "Main.hs -o ./b/B -this-unit-id a\n")
        with self.assertRaises(adapter.GhcCliError):
            self.elaborate(["--make", "-unit", "@uA", "-unit", "@uB"])

if __name__ == "__main__":
    unittest.main()
