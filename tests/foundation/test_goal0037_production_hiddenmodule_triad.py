#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Goal 0037 production hidden-module triad: -hidden-module MOD.

Regression: the raw pinned MHU unit files ride ``-hidden-module``
in pair form (``multipleHomeUnits/unitWarnings``:
``-reexported-module B -hidden-module C -this-unit-id
unit-warnings``; ``unitMV``: ``-this-unit-id mv -hidden-module
MV2``), but the production translator and GhcdMain refused the
well-formed pair as an unsupported flag, so those expanded unit
lanes never reached the pinned session.  Positive (+): pair and
``=`` spellings ride compile-only argv verbatim and in order,
repeats included (pinned ``addHiddenModule`` accumulates a set).
Negative (-): missing/flag-led/empty/whitespace/lowercase/
``as``-renaming/glued values and link/entry argv refuse
fail-closed.  The pinned grammar is Session.hs ``HasArg
addHiddenModule`` (``mkModuleName``, no renaming parser); the
validated dotted uppercase-led module grammar mirrors
``-reexported-module`` exactly, and the ``OPTIONS_GHC`` pragma
lane is untouched (stock refuses ``-hidden-module=A`` there).
"""
from __future__ import annotations

import os
import sys
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
sys.path.insert(0, str(ROOT / "scripts"))
import ghc_testsuite_compiler_adapter as adapter  # noqa: E402
import unified_testsuite_argv as argv_mod  # noqa: E402

PREFIX = ["--make", "--target=jvm", "--rts-abi=production", "--boot-jar"]
SRC = "module Hidden28 where\nx :: Int\nx = 1\n"


class HiddenModuleProduction(unittest.TestCase):
    def setUp(self):
        tmp = tempfile.TemporaryDirectory(prefix="hidden28-")
        self.addCleanup(tmp.cleanup)
        self.dir = Path(tmp.name)
        self.boot = self.dir / "boot.jar"
        self.boot.write_bytes(b"jar")
        self.old_cwd = Path.cwd()
        self.addCleanup(os.chdir, self.old_cwd)
        os.chdir(self.dir)
        (self.dir / "Hidden28.hs").write_text(SRC)

    def translate(self, args):
        return argv_mod.production_argv(list(args), self.boot)

    def test_regression_raw_unit_file_shapes(self):
        # unitWarnings flags in raw order (reexport, hidden, unit).
        got = self.translate(
            ["--make", "Hidden28.hs", "-reexported-module", "B",
             "-hidden-module", "C", "-this-unit-id", "unit-warnings"])
        self.assertEqual(got[:5], [*PREFIX, str(self.boot)])
        self.assertEqual(got[5:], ["-c", "-v1", "Hidden28.hs",
                                   "-reexported-module", "B",
                                   "-hidden-module", "C",
                                   "-this-unit-id", "unit-warnings"])
        self.assertNotIn("--entry", got)
        # unitMV flags in raw order (unit-id before hidden).
        got = self.translate(
            ["--make", "-c", "Hidden28.hs", "-this-unit-id", "mv",
             "-hidden-module", "MV2"])
        self.assertEqual(got[5:], ["-c", "Hidden28.hs",
                                   "-this-unit-id", "mv",
                                   "-hidden-module", "MV2"])
        # The adapter seam forwards the same pair verbatim.
        self.assertIn(
            ["-hidden-module", "C"],
            [adapter.compile_arguments(
                ["--make", "Hidden28.hs", "-hidden-module", "C"])[i:i + 2]
             for i in range(3)])

    def test_positive_spellings_repeats_and_order(self):
        cases = [
            (["-c", "-hidden-module", "Data.Text", "Hidden28.hs"],
             ["-c", "-hidden-module", "Data.Text", "Hidden28.hs"]),
            (["-hidden-module=Foo.Bar", "-c", "Hidden28.hs"],
             ["-hidden-module=Foo.Bar", "-c", "Hidden28.hs"]),
            (["-c", "Hidden28.hs", "-hidden-module", "C",
              "-hidden-module=MV2", "-reexported-module", "B",
              "-hidden-module", "Data.Text"],
             ["-c", "Hidden28.hs", "-hidden-module", "C",
              "-hidden-module=MV2", "-reexported-module", "B",
              "-hidden-module", "Data.Text"]),
            (["-fno-code", "-hidden-module", "C", "Hidden28.hs"],
             ["-c", "-fno-code", "-hidden-module", "C", "Hidden28.hs"]),
        ]
        for args, want in cases:
            with self.subTest(args=args):
                self.assertEqual(self.translate(args)[5:], want)
        got = adapter.compile_arguments(
            ["--make", "Hidden28.hs", "-hidden-module=Foo.Bar"])
        self.assertIn("-hidden-module=Foo.Bar", got)

    def test_positive_haskell_doors_carry_hidden_lane(self):
        ghcd = (ROOT / "native-hs/ghcd/GhcdMain.hs").read_text()
        for needle in ('"-hidden-module"', '"-hidden-module="',
                       "validHiddenModule", "hasHiddenModuleFlag",
                       'stripPrefix "-hidden-module="'):
            with self.subTest(needle=needle):
                self.assertTrue(needle in ghcd, needle)
        self.assertGreaterEqual(ghcd.count('"-hidden-module" : rest'), 2)
        self.assertGreaterEqual(
            ghcd.count('stripPrefix "-hidden-module="'), 2)
        # Serialized-input and link/entry gates both consult it.
        self.assertEqual(
            ghcd.count("hasHiddenModuleFlag (ccFrontendFlags cfg)"), 2)

    def test_negative_malformed_values_refuse(self):
        bad_args = [
            ["-c", "-hidden-module=", "Hidden28.hs"],
            ["-c", "-hidden-module"],
            ["-c", "-hidden-module", "-Wall", "Hidden28.hs"],
            ["-c", "-hidden-module", "a b", "Hidden28.hs"],
            ["-c", "-hidden-module=data.Text", "Hidden28.hs"],
            ["-c", "-hidden-module", "data.Text", "Hidden28.hs"],
            ["-c", "-hidden-module", "Data.Text as Foo", "Hidden28.hs"],
            ["-c", "-hidden-module=Data..Text", "Hidden28.hs"],
            ["-c", "-hidden-module=Data.", "Hidden28.hs"],
            ["-c", "-hidden-moduleC", "Hidden28.hs"],
            ["-c", "-hidden-module=a/b", "Hidden28.hs"],
        ]
        for args in bad_args:
            with self.subTest(args=args), self.assertRaises(ValueError):
                self.translate(args)
        for args in (["--make", "Hidden28.hs", "-hidden-module"],
                     ["--make", "Hidden28.hs", "-hidden-module", "data.Text"],
                     ["--make", "Hidden28.hs", "-hidden-module="]):
            with self.subTest(args=args), self.assertRaises(
                    adapter.AdapterError):
                adapter.compile_arguments(list(args))

    def test_negative_link_and_entry_argv_refuse(self):
        for args in (
                ["Hidden28.hs", "-hidden-module", "C", "-o", "app.jar"],
                ["-hidden-module=C", "--entry", "main", "Hidden28.hs"],
                ["-c", "--entry", "main",
                 "-hidden-module=MV2", "Hidden28.hs"]):
            with self.subTest(args=args), self.assertRaises(ValueError):
                self.translate(args)


if __name__ == "__main__":
    unittest.main()
