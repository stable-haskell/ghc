#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Goal 0037 production unit121 triad: pinned -this-unit-id (T22424).

Regression: upstream ``T22424`` compiles with the exact spelling
``-this-unit-id="me"`` and its TH splice builds field selectors in
unit ``me`` (``mkNameG_fld "me" ...``), so the home unit must really
be ``me``.  Positive (+): pair, ``=`` and quoted spellings ride
compile-only argv (``-c``, ``-c -o``, ``-fno-code`` lane) and sole-unit
explicit-``-o`` link argv, and the real installed compiler stamps
the requested unit into the archive interface (``unit: me``, from
the pinned session's ``moduleUnit``) while the no-flag control
records ``main``.  Negative (-): empty, missing, flag-like,
whitespace, slash, ``@``-led, non-ASCII, misquoted payloads,
duplicates, serialized inputs, and implicit-output entry argv (no
explicit ``-o``) refuse fail-closed with no output.  GhcdMain
forwards the operand to the pinned session exactly like
``-main-is``.
"""
from __future__ import annotations
import os, sys, tempfile, unittest, zipfile
from pathlib import Path
from tests.foundation.test_goal0037_production_installedcold78_triad import InstalledCompilerFixture
ROOT = Path(__file__).resolve().parents[2]; sys.path.insert(0, str(ROOT / "scripts"))
import unified_testsuite_argv as argv_mod  # noqa: E402
PREFIX = ["--make", "--target=jvm", "--rts-abi=production", "--boot-jar"]
SRC = "module Unit121 where\nx :: Int\nx = 1\n"
class ProductionUnit121Test(unittest.TestCase):
    def setUp(self):
        tmp = tempfile.TemporaryDirectory(prefix="unit121-")
        self.addCleanup(tmp.cleanup)
        self.dir = Path(tmp.name)
        self.boot = self.dir / "boot.jar"; self.boot.write_bytes(b"jar")
        self.old_cwd = Path.cwd(); self.addCleanup(os.chdir, self.old_cwd)
        os.chdir(self.dir)
        (self.dir / "Unit121.hs").write_text(SRC)
    def translate(self, args):
        return argv_mod.production_argv(list(args), self.boot)

    def test_regression_t22424_quoted_compile_only(self):
        got = self.translate(["--make", '-this-unit-id="me"', "-c", "Unit121.hs"])
        self.assertEqual(got[:5], [*PREFIX, str(self.boot)])
        self.assertEqual(got[5:], ["-this-unit-id=me", "-c", "Unit121.hs"])
        self.assertNotIn("--entry", got)
    def test_positive_spellings_and_positions(self):
        cases = [
            (["-c", "-this-unit-id", "me", "Unit121.hs"],
             ["-c", "-this-unit-id", "me", "Unit121.hs"]),
            (["-this-unit-id=unit-1.0", "-c", "Unit121.hs"],
             ["-this-unit-id=unit-1.0", "-c", "Unit121.hs"]),
            (["-c", "Unit121.hs", "-this-unit-id", '"me_2"'],
             ["-c", "Unit121.hs", "-this-unit-id", "me_2"]),
            (["--make", "-this-unit-id", "me", "Unit121.hs"],
             ["-c", "-v1", "-this-unit-id", "me", "Unit121.hs"]),
            (["-c", "-this-unit-id", "me", "Unit121.hs", "-o", "Unit121.jar"],
             ["-c", "-this-unit-id", "me", "Unit121.hs", "-o", "Unit121.jar"]),
            (["-fno-code", "-this-unit-id", "me", "Unit121.hs"],
             ["-c", "-fno-code", "-this-unit-id", "me", "Unit121.hs"]),
        ]
        for args, want in cases:
            with self.subTest(args=args):
                self.assertEqual(self.translate(args)[5:], want)
    def test_negative_malformed_values_refuse(self):
        bad_args = [
            ["-c", "-this-unit-id=", "Unit121.hs"],
            ["-c", "-this-unit-id"],
            ["-c", "-this-unit-id", "-Wall", "Unit121.hs"],
            ["-c", "-this-unit-id", "a b", "Unit121.hs"],
            ["-c", "-this-unit-id", "a\tb", "Unit121.hs"],
            ["-c", "-this-unit-id=a/b", "Unit121.hs"],
            ["-c", "-this-unit-id=@me", "Unit121.hs"],
            ["-c", "-this-unit-id=mé", "Unit121.hs"],
            ["-c", '-this-unit-id="me', "Unit121.hs"],
            ["-c", '-this-unit-id=me"', "Unit121.hs"],
            ["-c", '-this-unit-id=""me""', "Unit121.hs"],
            ["-c", '-this-unit-id="a b"', "Unit121.hs"],
            ["-c", "-this-unit-id", "me", "-this-unit-id=you", "Unit121.hs"],
            ["-c", "-this-unit-id=me", "-this-unit-id", "you", "Unit121.hs"],
        ]
        for args in bad_args:
            with self.subTest(args=args), self.assertRaises(ValueError):
                self.translate(args)
    def test_positive_explicit_output_link_spellings(self):
        cases = [
            (["-this-unit-id", "me", "Unit121.hs", "-o", "app.jar"],
             ["--entry", "main", "-this-unit-id", "me", "Unit121.hs",
              "-o", "app.jar"]),
            (["-this-unit-id=me", "Unit121.hs", "-oapp.jar"],
             ["--entry", "main", "-this-unit-id=me", "Unit121.hs",
              "-oapp.jar"]),
        ]
        for args, want in cases:
            with self.subTest(args=args):
                self.assertEqual(self.translate(args)[5:], want)
    def test_negative_implicit_link_and_entry_argv_refuse(self):
        for args in (["-this-unit-id=me", "--entry", "main", "Unit121.hs"],
                     ["-c", "--entry", "main", "-this-unit-id=me", "Unit121.hs"],
                     ["-fno-code", "-this-unit-id=me", "Unit121.hs", "-o", "app.jar"]):
            with self.subTest(args=args), self.assertRaises(ValueError):
                self.translate(args)

class Unit121Compiler(InstalledCompilerFixture):
    def _land(self, name):
        land = self.workdir(name)
        (land / "Unit121.hs").write_text(SRC)
        return land
    def _unit121(self, land, extra, out):
        cmd = argv_mod.production_argv(
            ["--make", *extra, "-c", "Unit121.hs", "-hidir", "hi", "-o", out],
            self.libexec / "boot.jar")
        self.compile(self.ghc, cmd, out, land)
        self.assertIn("unit: ", (land / "hi/Unit121.hi").read_text())
        return (land / "hi/Unit121.hi").read_text()
    def test_positive_archive_carries_requested_unit(self):
        land = self._land("unit121me")
        hi = self._unit121(land, ["-this-unit-id", "me"], "Unit121.jar")
        self.assertIn("\nunit: me\n", hi)
        with zipfile.ZipFile(land / "Unit121.jar") as z:
            self.assertIn("hs/me/Unit121.class", z.namelist())
            self.assertIn("hs/me/Unit121.link.json", z.namelist())
    def test_regression_default_unit_is_main_without_flag(self):
        land = self._land("unit121def")
        hi = self._unit121(land, [], "Unit121.jar")
        self.assertIn("\nunit: main\n", hi)
    def test_negative_real_door_refuses_before_output(self):
        land = self._land("unit121bad")
        base = ["--make", "--target=jvm", "--rts-abi=production",
                "--boot-jar", str(self.libexec / "boot.jar")]
        self.compile(self.ghc, base + ["-c", "-this-unit-id=", "Unit121.hs"],
                     "Unit121.jar", land, ok=False)
        self.compile(self.ghc, base + ["-this-unit-id", "me", "Unit121.hs",
                                       "-o", "Unit121.jar"],
                     "Unit121.jar", land, ok=False)
        self.compile(self.ghc, base + ["-c", "-this-unit-id", "me",
                                       "-this-unit-id=you", "Unit121.hs"],
                     "Unit121.jar", land, ok=False)
        app = ["--target=jvm", "--rts-abi=production",
               "--boot-jar", str(self.libexec / "boot.jar")]
        self.compile(self.ghc, app + ["-this-unit-id", "me", "Unit121.hs",
                                      "-o", "Unit121.jar"],
                     "Unit121.jar", land, ok=False)


if __name__ == "__main__":
    unittest.main()
