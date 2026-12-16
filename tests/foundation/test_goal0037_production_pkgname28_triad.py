#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Goal 0037 production pkgname28 triad: -this-package-name/-reexported-module.

Regression: the MHU unit lanes (``multipleHomeUnits_single2``
unitB ``-this-unit-id b -this-package-name b``; ``_warnings``
``-reexported-module B -this-unit-id unit-warnings``;
``multipleHomeUnits001``/``004``, ``t25150``) died at
``production_argv`` with "unsupported flag for the production
--make door" although the adapter (w274) already forwards both
flags with the pinned grammar.  Positive (+): pair and ``=``
spellings ride compile-only argv (``-c``, synthesized ``-c``,
``-fno-code`` lane) verbatim and in order -- repeats keep pinned
semantics (``setPackageName`` last-wins, ``addReexportedModule``
accumulates) -- and the installed compiler stamps the MHU home
unit while rejecting a not-found reexport at the frontend.
Negative (-): missing/flag-led/empty/``@``-led/whitespace/slash/
non-ASCII/lowercase/``as``-renaming/glued values, serialized
doors, and link/entry argv refuse fail-closed with no output.
GhcdMain records both validated operands in ``ccFrontendFlags``
pair/= forms on both compile doors for the pinned session's
``parseDynamicFlags`` (Session.hs ``this-package-name``
``hasArg setPackageName`` / ``reexported-module``
``HasArg addReexportedModule``, adapter grammar mirrored).
"""
from __future__ import annotations

import os
import sys
import tempfile
import unittest
from pathlib import Path

from tests.foundation.test_goal0037_production_installedcold78_triad import (
    InstalledCompilerFixture,
)

ROOT = Path(__file__).resolve().parents[2]
sys.path.insert(0, str(ROOT / "scripts"))
import ghc_testsuite_compiler_adapter as adapter  # noqa: E402
import unified_testsuite_argv as argv_mod  # noqa: E402

PREFIX = ["--make", "--target=jvm", "--rts-abi=production", "--boot-jar"]
SRC = "module Pkg28 where\nx :: Int\nx = 1\n"


class PkgNameProduction(unittest.TestCase):
    def setUp(self):
        tmp = tempfile.TemporaryDirectory(prefix="pkgname28-")
        self.addCleanup(tmp.cleanup)
        self.dir = Path(tmp.name)
        self.boot = self.dir / "boot.jar"
        self.boot.write_bytes(b"jar")
        self.old_cwd = Path.cwd()
        self.addCleanup(os.chdir, self.old_cwd)
        os.chdir(self.dir)
        (self.dir / "Pkg28.hs").write_text(SRC)

    def translate(self, args):
        return argv_mod.production_argv(list(args), self.boot)

    def test_regression_mhu_unit_shapes_reach_make_door(self):
        # unitB shape (single2): synthesized compile-only lane.
        got = self.translate(
            ["--make", "Pkg28.hs", "-this-unit-id", "b",
             "-this-package-name", "b"])
        self.assertEqual(got[:5], [*PREFIX, str(self.boot)])
        self.assertEqual(got[5:], ["-c", "-v1", "Pkg28.hs",
                                   "-this-unit-id", "b",
                                   "-this-package-name", "b"])
        self.assertNotIn("--entry", got)
        # unitWarnings shape minus -hidden-module (other lane).
        got = self.translate(
            ["--make", "Pkg28.hs", "-reexported-module", "B",
             "-this-unit-id", "unit-warnings"])
        self.assertEqual(got[5:], ["-c", "-v1", "Pkg28.hs",
                                   "-reexported-module", "B",
                                   "-this-unit-id", "unit-warnings"])
        # reexport/unitP1 identity pair minus -working-dir lane.
        got = self.translate(
            ["--make", "Pkg28.hs", "-this-unit-id", "p1-0",
             "-package", "text", "-this-package-name", "p1",
             "-reexported-module", "Data.Text"])
        for tok in ("-this-package-name", "p1", "-reexported-module",
                    "Data.Text", "-package", "text"):
            self.assertIn(tok, got)
        self.assertEqual(
            adapter.compile_arguments(
                ["--make", "Pkg28.hs", "-this-package-name", "p1"]),
            ["-O0", "Pkg28.hs", "-this-package-name", "p1"])

    def test_positive_spellings_repeats_and_positions(self):
        cases = [
            (["-c", "-this-package-name", "p1", "Pkg28.hs"],
             ["-c", "-this-package-name", "p1", "Pkg28.hs"]),
            (["-this-package-name=p2", "-c", "Pkg28.hs"],
             ["-this-package-name=p2", "-c", "Pkg28.hs"]),
            (["-c", "Pkg28.hs", "-reexported-module", "Data.Text"],
             ["-c", "Pkg28.hs", "-reexported-module", "Data.Text"]),
            (["-c", "Pkg28.hs", "-reexported-module=Foo.Bar"],
             ["-c", "Pkg28.hs", "-reexported-module=Foo.Bar"]),
            # Repeated spellings ride in order: pinned session
            # applies setPackageName last-wins / accumulates the
            # reexport list; nothing is dropped or reordered here.
            (["-c", "Pkg28.hs", "-this-package-name", "p1",
              "-reexported-module", "Data.Text",
              "-reexported-module=Foo'.Bar",
              "-this-package-name=p2"],
             ["-c", "Pkg28.hs", "-this-package-name", "p1",
              "-reexported-module", "Data.Text",
              "-reexported-module=Foo'.Bar",
              "-this-package-name=p2"]),
            (["-fno-code", "-this-package-name", "p1",
              "-reexported-module", "Data.Text", "Pkg28.hs"],
             ["-c", "-fno-code", "-this-package-name", "p1",
              "-reexported-module", "Data.Text", "Pkg28.hs"]),
        ]
        for args, want in cases:
            with self.subTest(args=args):
                self.assertEqual(self.translate(args)[5:], want)

    def test_positive_haskell_doors_carry_both_lanes(self):
        ghcd = (ROOT / "native-hs/ghcd/GhcdMain.hs").read_text()
        for needle in ('"-this-package-name"', '"-reexported-module"',
                       '"-this-package-name="', '"-reexported-module="',
                       "validThisPackageName", "validReexportedModule"):
            with self.subTest(needle=needle):
                self.assertIn(needle, ghcd)
        self.assertGreaterEqual(
            ghcd.count('"-this-package-name" : rest)'), 2)
        self.assertGreaterEqual(
            ghcd.count('"-reexported-module" : rest)'), 2)

    def test_negative_malformed_values_refuse(self):
        bad_args = [
            ["-c", "-this-package-name=", "Pkg28.hs"],
            ["-c", "-this-package-name"],
            ["-c", "-this-package-name", "-O0", "Pkg28.hs"],
            ["-c", "-this-package-name", "a b", "Pkg28.hs"],
            ["-c", "-this-package-name", "a\tb", "Pkg28.hs"],
            ["-c", "-this-package-name=a/b", "Pkg28.hs"],
            ["-c", "-this-package-name=@p1", "Pkg28.hs"],
            ["-c", "-this-package-name=pé", "Pkg28.hs"],
            ["-c", "-this-package-namep1", "Pkg28.hs"],
            ["-c", "-reexported-module=", "Pkg28.hs"],
            ["-c", "-reexported-module"],
            ["-c", "-reexported-module", "-Wall", "Pkg28.hs"],
            ["-c", "-reexported-module", "data.Text", "Pkg28.hs"],
            ["-c", "-reexported-module", "Data.Text as Foo", "Pkg28.hs"],
            ["-c", "-reexported-module=Data..Text", "Pkg28.hs"],
            ["-c", "-reexported-module=Data.", "Pkg28.hs"],
            ["-c", "-reexported-moduleData.Text", "Pkg28.hs"],
        ]
        for args in bad_args:
            with self.subTest(args=args), self.assertRaises(ValueError):
                self.translate(args)

    def test_negative_link_and_entry_argv_refuse(self):
        for args in (
                ["Pkg28.hs", "-this-package-name", "p1", "-o", "app.jar"],
                ["-this-package-name=p1", "--entry", "main", "Pkg28.hs"],
                ["Pkg28.hs", "-reexported-module", "Data.Text",
                 "-oapp.jar"],
                ["-c", "--entry", "main",
                 "-reexported-module=Data.Text", "Pkg28.hs"],
                ["-fno-code", "-this-package-name=p1", "Pkg28.hs",
                 "-o", "app.jar"]):
            with self.subTest(args=args), self.assertRaises(ValueError):
                self.translate(args)


class PkgName28Compiler(InstalledCompilerFixture):
    def _land(self, name):
        land = self.workdir(name)
        (land / "Pkg28.hs").write_text(SRC)
        return land

    def test_positive_installed_mhu_identity_compiles(self):
        land = self._land("pkg28pos")
        cmd = argv_mod.production_argv(
            ["--make", "-c", "Pkg28.hs", "-this-unit-id", "p1-0",
             "-this-package-name", "p1", "-hidir", "hi",
             "-o", "Pkg28.jar"],
            self.libexec / "boot.jar")
        self.compile(self.ghc, cmd, "Pkg28.jar", land)
        self.assertIn("\nunit: p1-0\n", (land / "hi/Pkg28.hi").read_text())

    def test_positive_installed_reexport_compiles(self):
        land = self._land("pkg28reexp")
        cmd = argv_mod.production_argv(
            ["--make", "-c", "Pkg28.hs", "-package", "text",
             "-reexported-module", "Data.Text", "-o", "Pkg28.jar"],
            self.libexec / "boot.jar")
        self.compile(self.ghc, cmd, "Pkg28.jar", land)

    def test_negative_installed_frontend_refuses_unfound_reexport(self):
        land = self._land("pkg28neg")
        cmd = argv_mod.production_argv(
            ["--make", "-c", "Pkg28.hs", "-this-unit-id", "unit-warnings",
             "-package", "text", "-reexported-module", "B",
             "-hidir", "hi", "-o", "Pkg28.jar"],
            self.libexec / "boot.jar")
        res = self.compile(self.ghc, cmd, "Pkg28.jar", land, ok=False)
        self.assertIn(b"reexported", res.stdout + res.stderr)

    def test_negative_real_door_refuses_before_output(self):
        land = self._land("pkg28door")
        base = ["--make", "--target=jvm", "--rts-abi=production",
                "--boot-jar", str(self.libexec / "boot.jar")]
        self.compile(self.ghc,
                     base + ["-c", "-this-package-name=@p1", "Pkg28.hs"],
                     "Pkg28.jar", land, ok=False)
        self.compile(self.ghc,
                     base + ["-c", "-reexported-module", "data.Text",
                             "Pkg28.hs"],
                     "Pkg28.jar", land, ok=False)
        self.compile(self.ghc,
                     base + ["-this-package-name", "p1", "Pkg28.hs",
                             "-o", "Pkg28.jar"],
                     "Pkg28.jar", land, ok=False)


if __name__ == "__main__":
    unittest.main()
