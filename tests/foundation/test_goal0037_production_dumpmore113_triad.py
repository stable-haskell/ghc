# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Adapter-forwarded pre-Cmm dumps reach the pinned GHC session."""
import sys
import tempfile
import unittest
from pathlib import Path

from tests.foundation.test_goal0037_production_installedcold78_triad import (
    InstalledCompilerFixture,
)

sys.path.insert(0, str(Path(__file__).resolve().parents[2] / "scripts"))
from unified_testsuite_argv import production_argv

ROOT = Path(__file__).resolve().parents[2]
# ghc_testsuite_compiler_adapter _ORACLE_DUMP_FLAGS + _UNBOUNDED_DUMP_FLAGS
# minus -ddump-cmm-from-stg (no Cmm phase runs in the capture session)
# and dumps the adapter itself keeps refused (traces, signatures;
# exact -ddump-json rides since 087249ece, only =payload refuses).
NEW_DUMPS = [
    "-ddump-deriv", "-ddump-dmdanal", "-ddump-ds", "-ddump-exitify",
    "-ddump-parsed-ast", "-ddump-prep", "-ddump-rn", "-ddump-rn-ast",
    "-ddump-rule-firings", "-ddump-rule-rewrites", "-ddump-rules",
    "-ddump-spec", "-ddump-splices", "-ddump-tc", "-ddump-tc-ast",
]


class DumpMoreOptions(unittest.TestCase):
    def setUp(self):
        tmp = tempfile.TemporaryDirectory()
        self.addCleanup(tmp.cleanup)
        self.boot = Path(tmp.name) / "boot.jar"
        self.boot.write_bytes(b"jar")

    def test_regression_adapter_dumps_refused_at_production_door(self):
        args = ["-c", "Foo.hs", *NEW_DUMPS]
        self.assertEqual(production_argv(args, self.boot)[5:], args)
        # Exact -ddump-json forwards at the production door since
        # 087249ece (see test_pixel_ddump_json_triad.py).
        self.assertIn("-ddump-json", production_argv(
            ["-c", "Foo.hs", "-ddump-json"], self.boot))

    def test_positive_haskell_door_admits_same_exact_spellings(self):
        source = (ROOT / "native-hs/ghcd/GhcdMain.hs").read_text()
        for flag in NEW_DUMPS:
            with self.subTest(flag=flag):
                self.assertIn(f'"{flag}"', source)

    def test_negative_unsupported_and_malformed_dumps_refuse(self):
        for flag in ("-ddump-cmm-from-stg", "-ddump-cmm",
                     "-ddump-json=payload", "-ddump-stg-from-core",
                     "-ddump-splices=out", "-ddump-rn-x"):
            with self.subTest(flag=flag), self.assertRaises(ValueError):
                production_argv(["-c", "Foo.hs", flag], self.boot)


class RealDumpMore(InstalledCompilerFixture):
    def compile_dump(self, name, src, flags):
        land = self.workdir(name)
        (land / (name + ".hs")).write_text(src)
        args = production_argv(["-c", name + ".hs", *flags, "-o", "Out.jar"],
                               self.libexec / "boot.jar")
        result = self.compile(self.ghc, args, "Out.jar", land)
        return result.stdout + result.stderr

    def test_frontend_phase_dumps_are_real(self):
        dump = self.compile_dump(
            "Phases", "module Phases where\n{-# NOINLINE f #-}\nf :: Int -> Int\nf x = x\n",
            ["-ddump-parsed-ast", "-ddump-rn", "-ddump-rn-ast", "-ddump-tc",
             "-ddump-tc-ast", "-ddump-ds", "-ddump-prep", "-ddump-rules"])
        for header in (b"Parser AST", b"Renamer", b"Typechecker", b"Desugar",
                       b"CorePrep", b"Tidy Core rules"):
            self.assertIn(header, dump)

    def test_deriving_dump_is_real(self):
        dump = self.compile_dump(
            "Deriv1",
            "module Deriv1 where\ndata T = A | B Int deriving Eq\n",
            ["-ddump-deriv"])
        self.assertIn(b"Derived instances", dump)

    def test_demand_and_exitify_dumps_are_real(self):
        src = ("module Dem1 where\nsmall :: Int -> Int\n"
               "small x = go 0 x\n  where\n"
               "    go z 0 = z * x\n    go z y = go (z+y) (y-1)\n")
        dump = self.compile_dump("Dem1", src,
                                 ["-O1", "-ddump-dmdanal", "-ddump-exitify"])
        self.assertIn(b"Demand analysis", dump)
        self.assertIn(b"Exitification transformation", dump)

    def test_specialise_and_rule_dumps_are_real(self):
        spec = self.compile_dump(
            "Spec1",
            "module Spec1 where\nfoo :: Num a => a -> a\n"
            "foo x = x + x\n{-# SPECIALIZE foo :: Int -> Int #-}\n"
            "bar :: Int\nbar = foo 42\n",
            ["-O1", "-ddump-spec"])
        self.assertIn(b"Specialise", spec)
        self.assertIn(b"$sfoo", spec)
        rules = self.compile_dump(
            "Rules1",
            "module Rules1 where\n{-# RULES \"idInt\" forall x. f x = x #-}\n"
            "{-# NOINLINE f #-}\nf :: Int -> Int\nf x = x\ng :: Int\ng = f 41\n",
            ["-O1", "-ddump-rule-firings", "-ddump-rule-rewrites"])
        self.assertIn(b"Rule fired", rules)
