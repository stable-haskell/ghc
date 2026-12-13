#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Goal 0037 production warnw116 triad: general ``-w`` suppression.

Regression: the adapter already forwards exact ``-w`` verbatim
(``_DIAGNOSTIC_TOGGLES``), but ``production_argv`` and GhcdMain's
``frontendFlag`` refused it, failing upstream rows carrying CLI
``-w`` (``typecheck/should_compile:T21558``, ``WarningCategory4``/
``WarningCategory7``, ``driver:T12056a``) before compilation.
Positive (+): exact ``-w`` is preserved verbatim, in argv order
relative to ``-W`` spellings, in compile-only and link modes, and
the real pinned frontend applies it through ``ccFrontendFlags`` ->
``parseDynamicFlags`` -- never locally filtered: the same source
diagnoses ``-Wunused-imports`` without ``-w`` and is silent with a
trailing ``-w``.  Negative (-): every other ``-w`` spelling and
``-w`` without a source fail closed at the translator, an invalid
spelling fails on the real door, and ``-Werror`` after ``-w``
re-enables its warning as an error (upstream WarningCategory4
order semantics)."""
from __future__ import annotations
import os, sys, tempfile, unittest
from pathlib import Path
from tests.foundation.test_goal0037_production_installedcold78_triad import InstalledCompilerFixture
ROOT = Path(__file__).resolve().parents[2]; sys.path.insert(0, str(ROOT / "scripts"))
import unified_testsuite_argv as argv_mod  # noqa: E402
PREFIX = ["--make", "--target=jvm", "--rts-abi=production", "--boot-jar"]

class ProductionWarnW116Test(unittest.TestCase):
    def setUp(self):
        tmp = tempfile.TemporaryDirectory(prefix="warnw116-")
        self.addCleanup(tmp.cleanup)
        self.dir = Path(tmp.name)
        self.boot = self.dir / "boot.jar"; self.boot.write_bytes(b"jar")
        self.old_cwd = Path.cwd(); self.addCleanup(os.chdir, self.old_cwd)
        os.chdir(self.dir)
        (self.dir / "Main.hs").write_text(
            "module Main where\nmain :: IO ()\nmain = pure ()\n")
    def translate(self, args):
        return argv_mod.production_argv(list(args), self.boot)

    def test_regression_t21558_shape_compile_only(self):
        got = self.translate(["--make", "-w", "-c", "Main.hs"])
        self.assertEqual(got[:5], [*PREFIX, str(self.boot)])
        self.assertEqual(got[5:], ["-w", "-c", "Main.hs"])
        self.assertNotIn("--entry", got)
    def test_positive_positions_duplicates_and_order_preserved(self):
        for args in (["-w", "-c", "Main.hs"], ["-c", "-w", "Main.hs"],
                     ["-c", "Main.hs", "-w"], ["-w", "-w", "-c", "Main.hs"],
                     ["-Wunused-imports", "-w", "-c", "Main.hs"],
                     ["-w", "-Wunused-imports", "-Werror", "-c", "Main.hs"],
                     ["-v0", "-w", "-c", "Main.hs"]):
            with self.subTest(args=args):
                self.assertEqual(self.translate(args)[5:], args)
    def test_positive_link_mode(self):
        got = self.translate(["-w", "Main.hs", "-o", "app.jar"])
        self.assertEqual(got[5:], ["--entry", "main", "-w", "Main.hs",
                                   "-o", "app.jar"])
        self.assertEqual(got.count("--entry"), 1)
    def test_positive_suppression_chain_in_sources(self):
        adapter = (ROOT / "scripts/ghc_testsuite_compiler_adapter.py").read_text(encoding="utf-8")
        toggles = adapter[adapter.index("_DIAGNOSTIC_TOGGLES = ("):]
        self.assertIn('"-w"', toggles[:800])  # adapter forwards verbatim
        ghcd = (ROOT / "native-hs/ghcd/GhcdMain.hs").read_text(encoding="utf-8")
        section = ghcd.split("frontendFlag a =")[1].split("#else")[0]
        self.assertIn('"-w"', section)  # frontendFlag whitelist
        self.assertIn("ccFrontendFlags cfg ++ mainIsFlags", ghcd)
        self.assertIn("frontendFlag a = go (cfg {ccFrontendFlags", ghcd)
        capture = (ROOT / "native-hs/mstg/GHC/Driver/MstgCapture.hs").read_text(encoding="utf-8")
        self.assertIn("G.parseDynamicFlags", capture)
    def test_negative_other_w_spellings_refuse(self):
        for bad in ("-ww", "-w0", "-wfoo", "-w=x", "-Ww", "--w", "-w-"):
            with self.subTest(bad=bad), self.assertRaises(ValueError):
                self.translate(["-c", bad, "Main.hs"])
    def test_negative_w_without_source_refuses(self):
        for args in (["-w", "-c"], ["-w", "-c", "Missing.hs", "-ww"]):
            with self.subTest(args=args), self.assertRaises(ValueError):
                self.translate(args)


class WarnWCompiler(InstalledCompilerFixture):
    def _source(self, land):
        source = land / "Hello.hs"
        source.write_text(source.read_text().replace(
            "import System.IO", "import Data.Maybe (isJust)\nimport System.IO"))
    def _compile(self, land, flags, out="Hello.jar", ok=True):
        cmd = argv_mod.production_argv(
            ["--make", "-v0", *flags, "Hello.hs", "-o", out],
            self.libexec / "boot.jar")
        return self.compile(self.ghc, cmd, out, land, ok=ok)
    def test_positive_unused_imports_diagnosed_without_w(self):
        land = self.workdir("warnw116diag"); self._source(land)
        result = self._compile(land, ["-Wunused-imports"])
        self.assert_jar(land / "Hello.jar")
        self.assertIn(b"unused", result.stderr.lower())
    def test_positive_unused_imports_suppressed_with_trailing_w(self):
        land = self.workdir("warnw116supp"); self._source(land)
        result = self._compile(land, ["-Wunused-imports", "-w"])
        self.assert_jar(land / "Hello.jar")
        self.assertNotIn(b"unused", result.stderr.lower())
    def test_negative_werror_after_w_reenables_as_error(self):
        land = self.workdir("warnw116err"); self._source(land)
        result = self._compile(land, ["-w", "-Wunused-imports", "-Werror"],
                               ok=False)
        self.assertIn(b"unused", result.stderr.lower())
    def test_negative_invalid_w_spelling_refuses_on_real_door(self):
        land = self.workdir("warnw116bad"); self._source(land)
        cmd = ["--make", "--target=jvm", "--rts-abi=production", "--boot-jar",
               str(self.libexec / "boot.jar"), "-ww", "-o", "Hello.jar",
               "Hello.hs"]
        self.compile(self.ghc, cmd, "Hello.jar", land, ok=False)


if __name__ == "__main__":
    unittest.main()
