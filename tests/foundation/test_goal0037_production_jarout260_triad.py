#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Goal 0037 jarout260 triad: implicit ``-o`` on the link lane.

Regression: ``warnings:T13727g`` (``multimod_compile``
``['src-exe/AltMain.hs', '-main-is AltMain.alt_main -isrc-exe
-isrc-lib -Wmissing-home-modules']``) carries no ``-o``; without
one GhcdMain's ``--make`` link door streams the JAR to stdout and
wedges the testsuite driver's diagnostic capture.  Following
upstream ``guessOutputFile`` (drop the extension of the main
module's source path), ``production_argv`` now synthesizes that
exact ``-o`` on link lanes with no ``-o``/``-odir``/``--out-dir``.
Positive (+): ``AltMain.alt_main``/bare/module-only ``-main-is``
and bare ``--entry`` shapes name the main module's stem (not the
first root); explicit ``-o`` rides verbatim once; ``-odir`` lanes
and compile-only lanes invent nothing.  Negative (-): explicit
``-o -``/``-o-`` keep refusing (no synthesized stdout pipe ever),
a ``..``-escaping implicit name refuses, and unknown flags /
``-main-is`` beside ``-c`` still fail closed.  Pure
``production_argv`` only; guest runs are the coordinator's lease.
"""
from __future__ import annotations
import os, sys, tempfile, unittest
from pathlib import Path
ROOT = Path(__file__).resolve().parents[2]; sys.path.insert(0, str(ROOT / "scripts"))
import unified_testsuite_argv as argv_mod  # noqa: E402


class Jarout260Test(unittest.TestCase):
    def setUp(self):
        tmp = tempfile.TemporaryDirectory(prefix="argv-jarout260-")
        self.addCleanup(tmp.cleanup)
        self.dir = Path(tmp.name)
        self.boot = self.dir / "boot-archive.jar"; self.boot.write_bytes(b"jar")
        self.old_cwd = Path.cwd(); self.addCleanup(os.chdir, self.old_cwd)
        os.chdir(self.dir)
        for rel in ("src-exe/AltMain.hs", "src-exe/Main.hs", "src-lib/M1.hs",
                    "Main.hs", "Lib.hs", "T13704b1.hs", "T13704b2.hs"):
            p = self.dir / rel; p.parent.mkdir(parents=True, exist_ok=True)
            p.write_text("module X where\n")
    def translate(self, args):
        return argv_mod.production_argv(list(args), self.boot)
    def outputs(self, out):
        got = []
        for i, t in enumerate(out):
            if t == "-o":
                got.append(out[i + 1])
            elif t.startswith("-o") and len(t) > 2 \
                    and not t.startswith(("-odir", "-opt")):
                got.append(t[2:])
        return got
    def link(self, args):
        out = self.translate(args)
        self.assertEqual(out[5:7], ["--entry", "main"])
        self.assertNotIn("-c", out)
        self.assertNotIn("-", self.outputs(out))
        return out
    def test_regression_t13727g_names_altmain_exe_file(self):
        out = self.link(["src-exe/AltMain.hs", "-main-is",
                         "AltMain.alt_main", "-isrc-exe", "-isrc-lib",
                         "-Wmissing-home-modules"])
        self.assertEqual(self.outputs(out), ["src-exe/AltMain"])
        self.assertIn("src-exe/AltMain.hs", out)
    def test_positive_main_module_stem_not_first_root(self):
        cases = [
            (["AltMain", "-main-is", "AltMain.alt_main", "-isrc-exe"],
             "src-exe/AltMain"),
            (["src-exe/AltMain.hs", "src-exe/Main.hs",
              "-main-is=AltMain.alt_main"], "src-exe/AltMain"),
            (["T13704b1.hs", "T13704b2.hs", "-main-is",
              "T13704b2.program"], "T13704b2"),
            (["Main.hs", "-main-is", "foo"], "Main"),
            (["Main.hs", "-main-is", "Main"], "Main"),
            (["Main.hs", "-main-is", "Main.main"], "Main"),
            (["Lib.hs", "Main.hs", "--entry", "main"], "Main"),
            (["Main", "-isrc-exe", "--entry", "main"], "src-exe/Main"),
        ]
        for args, want in cases:
            with self.subTest(args=args):
                self.assertEqual(self.outputs(self.link(args)), [want])
    def test_positive_explicit_o_and_odir_unchanged(self):
        out = self.link(["Main.hs", "-main-is", "foo", "-o", "app.jar"])
        self.assertEqual(self.outputs(out), ["app.jar"])
        out = self.link(["Main.hs", "-main-is", "foo", "-odir", "obj"])
        self.assertEqual(self.outputs(out), [])
        self.assertIn("-odir", out)
    def test_negative_implicit_name_cannot_follow_a_link(self):
        with tempfile.TemporaryDirectory() as outside:
            file = Path(outside) / "Other.hs"
            file.write_text("module Other where")
            (self.dir / "Main").symlink_to(self.dir / "Lib.hs")
            (self.dir / "outside").symlink_to(outside)
            for src in ("Main.hs", str(file), "outside/Other.hs"):
                with self.subTest(src=src), self.assertRaises(ValueError):
                    self.translate([src, "-main-is", "Main"])

    def test_positive_compile_only_invents_no_output(self):
        for args in (["-c", "Main.hs"], ["Main.hs"],
                     ["-fno-code", "Main.hs"], ["-c", "Lib.hs", "-o", "L.o"]):
            with self.subTest(args=args):
                out = self.translate(args)
                self.assertNotIn("--entry", out)
                if "-o" not in args:
                    self.assertEqual(self.outputs(out), [])
    def test_negative_explicit_stdout_o_refuses(self):
        for args in (["Main.hs", "-o", "-"], ["Main.hs", "-o-"],
                     ["Main.hs", "-o", "-x"]):
            with self.subTest(args=args), self.assertRaises(ValueError):
                self.translate(args)
    def test_negative_path_escape_and_bad_lanes_refuse(self):
        work = self.dir / "work"; work.mkdir()
        (self.dir / "Main.hs").write_text("module Main where\n")
        os.chdir(work)
        with self.assertRaises(ValueError):  # implicit name escapes cwd
            self.translate(["../Main.hs", "-main-is", "Main.main"])
        os.chdir(self.dir)
        for args in (["Main.hs", "-main-is", "foo", "-bogus-flag"],
                     ["-c", "Main.hs", "-main-is", "Main.main"],
                     ["Main.hs", "-main-is", "foo", "-o", "a.jar",
                      "-o", "b.jar"]):
            with self.subTest(args=args), self.assertRaises(ValueError):
                self.translate(args)


if __name__ == "__main__":
    unittest.main()
