# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Keep GHC's requested dump file when the capture directory is removed."""
from pathlib import Path
import sys
import tempfile
import unittest

from tests.foundation.test_goal0037_production_installedcold78_triad import InstalledCompilerFixture
sys.path.insert(0, str(Path(__file__).resolve().parents[2] / "scripts"))
from unified_testsuite_argv import production_argv

NAME = "CStringLength_core"
ARGS = ["-c", NAME + ".hs", "-ddump-to-file", "-dsuppress-all", "-ddump-simpl", "-O"]


class DumpFileOptions(unittest.TestCase):
    def test_regression_grep_core(self):
        with tempfile.TemporaryDirectory() as tmp:
            boot = Path(tmp) / "boot.jar"
            boot.write_bytes(b"jar")
            self.assertEqual(production_argv(ARGS, boot)[5:], ARGS)

    def test_negative_no_dump_path_injection(self):
        with tempfile.TemporaryDirectory() as tmp:
            boot = Path(tmp) / "boot.jar"
            boot.write_bytes(b"jar")
            for arg in ("-ddump-to-file=/tmp/file", "-ddump-file-prefix=../foo", "-dumpdir=.."):
                with self.subTest(arg=arg), self.assertRaises(ValueError):
                    production_argv([*ARGS, arg], boot)


class CoreDumpFiles(InstalledCompilerFixture):
    def test_positive_dump_on_disk(self):
        land = self.workdir("core")
        (land / (NAME + ".hs")).write_text("""{-# language MagicHash #-}

module CStringLengthCore
  ( ozymandias
  ) where

import GHC.Exts

ozymandias :: Int
ozymandias =
  I# (cstringLength# "I met a traveller from an antique land"#)
""")
        cmd = production_argv([*ARGS, "-o", "Library.jar"], self.libexec / "boot.jar")
        result = self.compile(self.ghc, cmd, "Library.jar", land)
        self.assertNotIn(b"Tidy Core", result.stdout + result.stderr)
        self.assertIn(b"I# 38#", (land / (NAME + ".dump-simpl")).read_bytes())
