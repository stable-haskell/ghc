#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Goal 0037 main218 triad: general named ``-main-is`` entry routing.

Regression: ``typecheck:T19397E3/E4`` + ``T19397M2/M3/M4`` +
``T16453M6`` (``-main-is foo``), ``warnings:T13727f-k``
(``-main-is AltMain.alt_main``) and ``module:T13704b``
(``-main-is T13704b2.program``) died at ``production_argv`` with
"only -main-is Main[.main] has a production lane", although
GhcdMain already forwards a general ``-main-is`` operand verbatim
to the pinned GHC session (``validMainIs``/``ccMainIs``), which
generates the synthetic ``:Main.main`` root in the declaring
module behind the unchanged ``--entry main``.
Positive (+): bare (``foo``), qualified (``AltMain.alt_main``,
``Main.program``, ``T13704b2.program``), module-only (``Main``)
and ``=`` spellings ride verbatim, in argv order, on the
executable link lane (with or without ``-o``); the operand is
claimed as the flag value, never as a source/path root.
Negative (-): missing/empty/dash-led/whitespace/malformed
(lowercase module segment) values, duplicates, glued spellings
and any ``-main-is`` beside ``-c``/``-fno-code`` refuse
fail-closed -- no ``-c`` lane, no external launcher, no dropped
or swallowed token.  Pure ``production_argv`` only; the
installed-compiler guest run is the coordinator's lease.
"""
from __future__ import annotations
import os, sys, tempfile, unittest
from pathlib import Path
ROOT = Path(__file__).resolve().parents[2]; sys.path.insert(0, str(ROOT / "scripts"))
import unified_testsuite_argv as argv_mod  # noqa: E402


class Main218PureTest(unittest.TestCase):
    def setUp(self):
        tmp = tempfile.TemporaryDirectory(prefix="argv-main218-")
        self.addCleanup(tmp.cleanup)
        self.dir = Path(tmp.name)
        self.boot = self.dir / "boot-archive.jar"; self.boot.write_bytes(b"jar")
        self.old_cwd = Path.cwd(); self.addCleanup(os.chdir, self.old_cwd)
        os.chdir(self.dir)
        for name, mod in (("Main.hs", "Main"), ("AltMain.hs", "AltMain"),
                          ("T13704b1.hs", "T13704b1"), ("T13704b2.hs", "T13704b2")):
            (self.dir / name).write_text(f"module {mod} where\n")
    def translate(self, args):
        return argv_mod.production_argv(list(args), self.boot)
    def link(self, args):
        out = self.translate(args)
        self.assertEqual(out[:5], ["--make", "--target=jvm",
                                   "--rts-abi=production", "--boot-jar",
                                   str(self.boot)])
        self.assertEqual(out[5:7], ["--entry", "main"])
        self.assertNotIn("-c", out)
        return out[7:]
    def test_regression_bare_foo_with_o(self):
        # T19397M2 shape: bare named entry in Main, explicit -o.
        self.assertEqual(
            self.link(["-main-is", "foo", "Main.hs", "-o", "app.jar"]),
            ["-main-is", "foo", "Main.hs", "-o", "app.jar"])
        self.assertEqual(
            self.link(["Main.hs", "-o", "app.jar", "-main-is=foo"]),
            ["Main.hs", "-o", "app.jar", "-main-is=foo"])
    def test_positive_qualified_and_module_forms(self):
        cases = [
            (["AltMain.hs", "-main-is", "AltMain.alt_main", "-o", "a.jar"],
             ["AltMain.hs", "-main-is", "AltMain.alt_main", "-o", "a.jar"]),
            (["--make", "AltMain.hs", "-main-is=AltMain.alt_main", "-o", "a.jar"],
             ["AltMain.hs", "-main-is=AltMain.alt_main", "-o", "a.jar"]),
            (["Main.hs", "-main-is", "Main.program", "-o", "a.jar"],
             ["Main.hs", "-main-is", "Main.program", "-o", "a.jar"]),
            (["Main.hs", "-main-is", "Main", "-o", "a.jar"],
             ["Main.hs", "-main-is", "Main", "-o", "a.jar"]),
            (["Main.hs", "-main-is", "Main.main", "-o", "a.jar"],
             ["Main.hs", "-main-is", "Main.main", "-o", "a.jar"]),
            (["Main.hs", "-main-is", "_entry", "-o", "a.jar"],
             ["Main.hs", "-main-is", "_entry", "-o", "a.jar"]),
        ]
        for args, want in cases:
            with self.subTest(args=args):
                self.assertEqual(self.link(args), want)
    def test_positive_no_o_promotes_to_link_not_c(self):
        # T13727f/T13704b shapes: multimod_compile carries no -o;
        # -main-is alone selects the link lane. GHC resolves the main source.
        self.assertEqual(
            self.link(["T13704b1.hs", "T13704b2.hs",
                       "-main-is", "T13704b2.program"]),
            ["T13704b1.hs", "T13704b2.hs", "-main-is", "T13704b2.program", "--testsuite-implicit-output"])
        self.assertEqual(
            self.link(["AltMain.hs", "-main-is=AltMain.alt_main"]),
            ["AltMain.hs", "-main-is=AltMain.alt_main", "--testsuite-implicit-output"])
    def test_negative_malformed_values(self):
        bad = ["", "-Main", "a b", "Main .main", "Main.main ", "other.start",
               "main.Main", "9foo", ".Main", "Main.", "Main..main",
               "Main.9x", "Main.-x", "Main.mai n", "Main.module-x"]
        for value in bad:
            for args in (["Main.hs", "-main-is", value, "-o", "a.jar"],
                         ["Main.hs", "-main-is=" + value, "-o", "a.jar"]):
                with self.subTest(args=args), self.assertRaises(ValueError):
                    self.translate(args)
    def test_negative_missing_duplicate_and_glued(self):
        for args in (["Main.hs", "-main-is"],
                     ["Main.hs", "-main-is", "-o", "a.jar"],
                     ["Main.hs", "-main-is="],
                     ["Main.hs", "-main-is", "foo", "-main-is", "bar",
                      "-o", "a.jar"],
                     ["Main.hs", "-main-is=foo", "-main-is", "foo",
                      "-o", "a.jar"],
                     ["Main.hs", "-main-isfoo", "-o", "a.jar"],
                     ["Main.hs", "-main-isMain.main", "-o", "a.jar"],
                     ["Main.hs", "--main-is", "foo", "-o", "a.jar"],
                     ["-main-is", "foo"],
                     ["Main.hs", "-main-is", "foo", "-this-unit-id", "me",
                      "-o", "a.jar"]):
            with self.subTest(args=args), self.assertRaises(ValueError):
                self.translate(args)
    def test_negative_compile_only_lanes(self):
        for args in (["-c", "Main.hs", "-main-is", "Main.program"],
                     ["Main.hs", "-main-is=foo", "-c"],
                     ["-c", "-main-is", "foo", "Main.hs", "-o", "a.jar"],
                     ["-fno-code", "Main.hs", "-main-is", "foo"],
                     ["Main.hs", "-main-is", "foo", "-fno-code"]):
            with self.subTest(args=args), self.assertRaises(ValueError):
                self.translate(args)


if __name__ == "__main__":
    unittest.main()
