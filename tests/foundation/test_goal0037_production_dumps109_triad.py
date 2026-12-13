# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Pinned GHC owns both type and simplifier dumps on the JVM route."""
import sys
import tempfile
import unittest
from pathlib import Path

from tests.foundation.test_goal0037_production_installedcold78_triad import InstalledCompilerFixture

sys.path.insert(0, str(Path(__file__).resolve().parents[2] / "scripts"))
from unified_testsuite_argv import production_argv

TYPES = ["-ddump-types", "-fno-warn-partial-type-signatures"]
CORE = ["-ddump-simpl", "-O", "-dsuppress-all", "-dsuppress-uniques", "-dno-typeable-binds"]


class DumpOptions(unittest.TestCase):
    def setUp(self):
        tmp = tempfile.TemporaryDirectory()
        self.addCleanup(tmp.cleanup)
        self.boot = Path(tmp.name) / "boot.jar"
        self.boot.write_bytes(b"jar")

    def test_regression_upstream_dumps(self):
        for source, flags in (("SimpleGen.hs", TYPES), ("T20376.hs", CORE)):
            args = ["-c", source, "-O0", *flags]
            self.assertEqual(production_argv(args, self.boot)[5:], args)

    def test_positive_multiple_requested_dumps(self):
        args = ["Foo.hs", "-c", *TYPES, *CORE]
        self.assertEqual(production_argv(args, self.boot)[5:], args)

    def test_negative_dump_output_injection(self):
        for flag in ("-ddump-types=foo", "-ddump-simpl=out", "-dsuppress-all-x"):
            with self.subTest(flag=flag), self.assertRaises(ValueError):
                production_argv(["-c", "Foo.hs", flag], self.boot)


class RealDumps(InstalledCompilerFixture):
    def compile_dump(self, name, src, flags):
        land = self.workdir(name)
        (land / (name + ".hs")).write_text(src)
        args = production_argv(["-c", name + ".hs", *flags, "-o", "Out.jar"],
                               self.libexec / "boot.jar")
        result = self.compile(self.ghc, args, "Out.jar", land)
        return result.stdout + result.stderr

    def test_partial_type(self):
        dump = self.compile_dump("SimpleGen", """{-# LANGUAGE PartialTypeSignatures #-}
module SimpleGen where

bar :: _ -> Bool
bar _ = True
""", TYPES)
        self.assertIn(b"TYPE SIGNATURES", dump)
        self.assertIn(b"bar :: forall {w}. w -> Bool", dump)
        self.assertNotIn(b"warning:", dump)

    def test_simplified_core(self):
        dump = self.compile_dump("Add", "module Add where\nadd :: Int\nadd = 20 + 22\n", CORE)
        self.assertIn(b"Tidy Core", dump)
        self.assertIn(b"42#", dump)
