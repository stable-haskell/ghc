#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""The bare -c driver must preserve the pinned compiler's lint diagnostic.

For the same invalid Core, stock --make reports ExitFailure 1 through the
compilation manager while one-shot compilation exits silently after reporting
the lint failure. Exercise both installed paths with T21115b's TH splice.
"""
from __future__ import annotations
import subprocess
import sys
import unittest
from tests.foundation.test_goal0037_production_installedcold78_triad import InstalledCompilerFixture
from pathlib import Path
ROOT = Path(__file__).resolve().parents[2]
sys.path.insert(0, str(ROOT / "scripts"))
import unified_testsuite_argv as argv_mod  # noqa: E402

T21115B = """{-# LANGUAGE LambdaCase, MagicHash, TemplateHaskell #-}

module T21115b where

import GHC.Exts (Double#, Int#)
import Language.Haskell.TH.Syntax

foo :: Double# -> Int#
foo =
  $( return $ LamCaseE
      [ Match (LitP $ DoublePrimL 0.0) (NormalB $ LitE $ IntPrimL 2) []
      , Match (LitP $ DoublePrimL 2.0) (NormalB $ LitE $ IntPrimL 3) []
      , Match WildP                    (NormalB $ LitE $ IntPrimL 5) []
      ]
   )
"""

LINT_FLAGS = ["-dcore-lint", "-dsuppress-uniques", "-dsuppress-all",
              "-package=template-haskell"]


class T21115bGhcExit(InstalledCompilerFixture):
    def compile_door(self, name, text, flags=(), boot=None, *, make=False):
        land = self.workdir(name)
        (land / "Unit.hs").write_text(text, encoding="utf-8")
        args = argv_mod.production_argv(
            (["--make"] if make else []) + ["-c", *flags, "Unit.hs"],
            boot or (self.libexec / "boot.jar"))
        result = subprocess.run([self.ghc, *args], cwd=land,
                                env=self.child, capture_output=True,
                                timeout=240)
        return land, result

    def test_regression_lint_failure_exits_once(self):
        land, result = self.compile_door(
            "lint", T21115B.replace("module T21115b", "module Unit"),
            LINT_FLAGS)
        self.assertEqual(result.returncode, 1, result.stderr[-1500:])
        self.assertIn(b"*** End of Offense ***", result.stderr)
        self.assertEqual(result.stderr.count(b"Compilation had errors"), 1)
        self.assertNotIn(b"ExitFailure", result.stderr)
        self.assertFalse((land / "Unit.jar").exists())

    def test_positive_make_keeps_compilation_manager_diagnostic(self):
        land, result = self.compile_door(
            "make", T21115B.replace("module T21115b", "module Unit"),
            LINT_FLAGS, make=True)
        self.assertEqual(result.returncode, 1, result.stderr[-1500:])
        self.assertIn(b"*** End of Offense ***", result.stderr)
        self.assertEqual(result.stderr.count(b"Compilation had errors"), 1)
        self.assertEqual(result.stderr.count(b"ExitFailure 1"), 1)
        self.assertNotIn(b"refusing: capture", result.stderr)
        self.assertFalse((land / "Unit.jar").exists())

    def test_positive_type_error_diagnostic_preserved(self):
        _, result = self.compile_door(
            "typeerr", "module Unit where\nx :: Bool\nx = (1 :: Int)\n")
        self.assertEqual(result.returncode, 1, result.stderr[-1500:])
        self.assertIn(b"Unit.hs:3:", result.stderr)
        self.assertNotIn(b"ExitFailure", result.stderr)

    def test_positive_valid_module_compiles(self):
        land, result = self.compile_door(
            "valid", "module Unit where\nanswer :: Int\nanswer = 42\n")
        self.assertEqual(result.returncode, 0, result.stderr[-1500:])
        self.assertNotIn(b"ExitFailure", result.stderr)
        self.assertTrue(any(f.is_file() and f.name != "Unit.hs" for f in land.rglob("Unit.*")), list(land.iterdir()))

    def test_negative_corrupt_boot_fails_closed(self):
        land = self.workdir("badboot")
        bad = land / "bad.jar"
        bad.write_bytes(b"broken")
        (land / "Unit.hs").write_text(
            "module Unit where\nx :: Int\nx = 1\n", encoding="utf-8")
        landing, result = self.compile_door(
            "badboot2", "module Unit where\nx :: Int\nx = 1\n", boot=bad)
        self.assertNotEqual(result.returncode, 0)
        self.assertFalse((landing / "Unit.jar").exists())

    def test_negative_missing_source_fails_closed(self):
        land = self.workdir("missing")
        args = argv_mod.production_argv(
            ["-c", "Missing.hs"], self.libexec / "boot.jar")
        result = subprocess.run([self.ghc, *args], cwd=land,
                                env=self.child, capture_output=True,
                                timeout=240)
        self.assertNotEqual(result.returncode, 0)
        self.assertTrue(result.stderr.strip())


if __name__ == "__main__":
    unittest.main()
