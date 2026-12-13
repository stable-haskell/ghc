#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Goal 0037 attr205 triad: exact compile-only ``-no-hs-main``.

Regression: upstream ``multimod_compile{,_fail}`` rows
``indexed-types/should_compile:impexp`` (``Imp -w -no-hs-main -c``),
``should_fail:Over``/``OverDirectThisMod``/``OverIndirectThisMod``
(``-no-hs-main -c -v0``), ``showIface/should_fail:THPutDoc*``
(``-no-hs-main -haddock -c -v0``) and ``typecheck/should_fail:
T6018fail`` were refused by ``production_argv`` as unsupported.
Positive (+): exact token verbatim, in order, on the ``-c`` lane
(explicit or synthesized; GhcdMain ``--make`` records it in
``ccFrontendFlags`` beside the capture session's ``-no-link``).
Negative (-): link/``--entry`` final-executable shapes, the
``-fno-code`` and Backpack doors, foreign/checked-C/serialized
roots, glued near-misses and installed app/bare/direct doors all
refuse fail-closed with no jar.
"""
from __future__ import annotations
import os, sys, tempfile, unittest
from pathlib import Path
ROOT = Path(__file__).resolve().parents[2]; sys.path.insert(0, str(ROOT / "scripts"))
import unified_testsuite_argv as argv_mod  # noqa: E402
from tests.foundation.test_goal0037_production_installedcold78_triad import InstalledCompilerFixture  # noqa: E402
PREFIX = ["--make", "--target=jvm", "--rts-abi=production", "--boot-jar"]
LIB = "module Lib where\nanswer :: Int\nanswer = 42\n"

class Attr205ArgvTest(unittest.TestCase):
    def setUp(self):
        tmp = tempfile.TemporaryDirectory(prefix="argv-attr205-")
        self.addCleanup(tmp.cleanup); self.dir = Path(tmp.name)
        self.boot = self.dir / "boot-archive.jar"; self.boot.write_bytes(b"jar")
        self.old = Path.cwd(); self.addCleanup(os.chdir, self.old); os.chdir(self.dir)
        for stem in ("Main", "Imp", "Exp", "OverD", "THPutDocExternal"):
            (self.dir / f"{stem}.hs").write_text(f"module {stem} where\nx :: Int\nx = 1\n")
    def translate(self, args):
        return argv_mod.production_argv(list(args), self.boot)
    def test_regression_upstream_multimod_shapes(self):
        cases = [
            (["--make", "Imp", "-w", "-no-hs-main", "-c"],
             ["Imp.hs", "-w", "-no-hs-main", "-c"]),
            (["--make", "OverD", "-no-hs-main", "-c", "-v0"],
             ["OverD.hs", "-no-hs-main", "-c", "-v0"]),
            (["--make", "THPutDocExternal", "-no-hs-main", "-haddock", "-c", "-v0"],
             ["THPutDocExternal.hs", "-no-hs-main", "-haddock", "-c", "-v0"]),
        ]
        for args, tail in cases:
            with self.subTest(args=args):
                got = self.translate(args)
                self.assertEqual(got[:5], [*PREFIX, str(self.boot)])
                self.assertEqual(got[5:], tail); self.assertNotIn("--entry", got)
    def test_positive_repeated_ordered_and_synthesized_c(self):
        got = self.translate(["-c", "-no-hs-main", "-v0", "-no-hs-main", "Main.hs"])
        self.assertEqual(got[5:], ["-c", "-no-hs-main", "-v0", "-no-hs-main", "Main.hs"])
        got = self.translate(["Main.hs", "-no-hs-main"])  # bare: -c synthesized
        self.assertEqual(got[5:], ["-c", "Main.hs", "-no-hs-main"])
        got = self.translate(["-c", "-no-hs-main", "Main.hs", "-o", "Lib.jar"])
        self.assertEqual(got[5:], ["-c", "-no-hs-main", "Main.hs", "-o", "Lib.jar"])
    def test_negative_link_entry_fnocode(self):
        bad = [
            ["-no-hs-main", "Main.hs", "-o", "app.jar"],
            ["--entry", "main", "-no-hs-main", "Main.hs"],
            ["--entry=main", "-no-hs-main", "Main.hs", "-o", "app.jar"],
            ["-c", "--entry", "main", "-no-hs-main", "Main.hs"],
            ["-fno-code", "-no-hs-main", "Main.hs"],
            ["-no-hs-main", "-fno-code", "Main.hs"],
            ["-c", "-no-hs-main"],  # no source
        ]
        for args in bad:
            with self.subTest(args=args), self.assertRaises(ValueError):
                self.translate(args)
    def test_negative_foreign_and_glued(self):
        bad = [
            ["-c", "-no-hs-main", "Main.hs", "helper.c"],   # checked-C companion
            ["-c", "-no-hs-main", "helper.c"],
            ["-c", "-no-hs-main", "Main.hs", "Main.mstg"],
            ["-c", "--no-hs-main", "Main.hs"],
            ["-c", "-no-hs-main=x", "Main.hs"],
            ["-c", "-no-hs-mainx", "Main.hs"],
            ["-c", "-no-hs-mai", "Main.hs"],
            ["--backpack", "x.bkp", "-fno-code", "-outputdir", "x.out", "-no-hs-main"],
        ]
        for args in bad:
            with self.subTest(args=args), self.assertRaises(ValueError):
                self.translate(args)

class Attr205InstalledTest(InstalledCompilerFixture):
    def land(self, name):
        d = self.workdir(name); (d / "Lib.hs").write_text(LIB); return d
    def prod(self, *tail):
        return ["--make", "--target=jvm", "--rts-abi=production", "--boot-jar",
                str(self.libexec / "boot.jar"), *tail]
    def test_regression_multimod_compile_only_no_main(self):
        d = self.land("reg")
        self.compile(self.ghc, self.prod("-no-hs-main", "-c", "-v0", "Lib.hs", "-o", "Lib.jar"), "Lib.jar", d)
    def test_positive_compile_only_with_main_module(self):
        d = self.land("pos")
        self.compile(self.ghc, self.prod("-c", "-no-hs-main", "Hello.hs", "-o", "Hello.jar"), "Hello.jar", d)
    def test_negative_app_entry_refused_no_jar(self):
        d = self.land("app")
        res = self.compile(self.ghc, self.prod("--entry", "main", "-no-hs-main",
                             "Lib.hs", "-o", "app.jar"), "app.jar", d, ok=False)
        self.assertIn(b"-no-hs-main needs compile-only", res.stderr)
    def test_negative_bare_and_entry_c_refused_no_jar(self):
        for name, tail in (("bare", ["-no-hs-main", "Lib.hs"]),
                           ("entryc", ["-c", "--entry", "main", "-no-hs-main", "Lib.hs"])):
            with self.subTest(name=name):
                d = self.land(name)
                res = self.compile(self.ghc, self.prod(*tail), "app.jar", d, ok=False)
                self.assertIn(b"-no-hs-main needs compile-only", res.stderr)
    def test_negative_direct_jvm_door_refused_no_jar(self):
        d = self.land("direct")
        args = ["--target=jvm", "--rts-abi=production", "--boot-jar",
                str(self.libexec / "boot.jar"), "-no-hs-main", "Lib.hs", "-o", "app.jar"]
        res = self.compile(self.ghc, args, "app.jar", d, ok=False)
        self.assertIn(b"-no-hs-main", res.stderr)

if __name__ == "__main__":
    unittest.main()
