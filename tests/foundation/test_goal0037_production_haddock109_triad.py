# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Pass the upstream parser and documentation controls to the real frontend."""
import sys
import tempfile
import unittest
from pathlib import Path

from tests.foundation.test_goal0037_production_installedcold78_triad import InstalledCompilerFixture

sys.path.insert(0, str(Path(__file__).resolve().parents[2] / "scripts"))
from unified_testsuite_argv import production_argv

FLAGS = ["-haddock", "-Winvalid-haddock", "-ddump-parsed"]


class ParserArguments(unittest.TestCase):
    def setUp(self):
        tmp = tempfile.TemporaryDirectory()
        self.addCleanup(tmp.cleanup)
        self.boot = Path(tmp.name) / "boot.jar"
        self.boot.write_bytes(b"jar")

    def test_regression_haddockA005(self):
        args = ["-c", "haddockA005.hs", *FLAGS]
        self.assertEqual(production_argv(args, self.boot)[5:], args)

    def test_positive_dump_without_haddock(self):
        args = ["-ddump-parsed", "-c", "Foo.hs"]
        self.assertEqual(production_argv(args, self.boot)[5:], args)

    def test_negative_refuse_injected_values(self):
        for flag in ("-haddock=/tmp/doc", "-ddump-parsed=/tmp/out", "-ddump-parsed-more"):
            with self.subTest(flag=flag), self.assertRaises(ValueError):
                production_argv(["-c", "Foo.hs", flag], self.boot)


class ParserOutput(InstalledCompilerFixture):
    def test_real_haddock_comment(self):
        land = self.workdir("comment")
        name = "haddockA005.hs"
        (land / name).write_text("hej = undefined\n\n-- | 1l3i1j3 as\nmain = undefined\n")
        args = production_argv(["-c", name, *FLAGS, "-o", "Library.jar"], self.libexec / "boot.jar")
        result = self.compile(self.ghc, args, "Library.jar", land)
        dump = result.stdout + result.stderr
        self.assertIn(b"==================== Parser ====================", dump)
        self.assertIn(b"hej = undefined\n<document comment>\nmain = undefined", dump)
