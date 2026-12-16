#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Goal 0037 CPP-inactive triad: production --make explicit -o links.

Regression: the explicit-output production link handed pinned capture
every path from the naive scanned topo (``map modPath topo``).  The
scanner sees imports inside inactive CPP branches (ben-raytrace
``SamplerMonad``/``Random``: only the ``#else`` branch is compiled),
so an inactive cycle, duplicate module, or malformed inactive module
refused a valid explicit ``-o`` link and could emit ``.hi`` for
modules GHC never compiled.  The implicit lane already handed
capture the canonical deduplicated roots; the explicit production
link now does the same and takes its graph (and ``.hi`` set) from
pinned GHC.  Non-production backends and ``--make -c`` keep the
scanned graph; the implicit link announcement is unchanged.

Positive (+): ben-raytrace sampler shape and an inactive malformed
``Ghost`` import link and run with explicit ``-o``; ``.hi`` files
exist for selected modules only; the same file spelled twice as a
root deduplicates.
Negative (-): a selected malformed module, a selected import cycle,
and two different root files claiming one module all fail closed
with no jar (and no ``.hi`` for the refused module).

Pure source invariants always run.  Behavioural legs use the
installed-compiler fixture (``InstalledCompilerFixture``) and skip
when its opt-in artifacts are absent; they are never faked.
"""
from __future__ import annotations
import os
from pathlib import Path
import subprocess
import sys
import unittest

from tests.foundation.test_goal0037_production_installedcold78_triad import (
    InstalledCompilerFixture,
)

ROOT = Path(__file__).resolve().parents[2]
sys.path.insert(0, str(ROOT / "scripts"))
from unified_testsuite_argv import production_argv  # noqa: E402

GHCD = ROOT / "native-hs/ghcd/GhcdMain.hs"


def make_graph_segment(text: str) -> str:
    start = text.index("makeGraphMain ::")
    end = text.index("rootModuleNames ::", start)
    return text[start:end]


class CppInactiveSourceTest(unittest.TestCase):
    """Pure source invariants (no compiler runs)."""

    def setUp(self):
        self.text = GHCD.read_text(encoding="utf-8")
        self.seg = make_graph_segment(self.text)

    def test_regression_explicit_production_uses_dedup_roots_not_topo(self):
        for needle in ("let productionLink = bootAppMode && not (mkCompileOnly mcfg)",
                       "productionRoots <- dedupCanonicalRoots hsInputs",
                       "captureSources captureCfg productionRoots >>= eitherOrRefuse",
                       "discRoots = map (offsetByWorkingDir wd) hsInputs",
                       "when productionLink $ checkProductionRootDuplicates discRoots"):
            self.assertIn(needle, self.seg)
        # The scanned topo capture survives only on the non-production lane.
        self.assertIn("ccFrontendFlags = \"-v1\" : stripWorkingDirFlags (ccFrontendFlags cfg)", self.seg)
        self.assertIn("else captureSources strippedCaptureCfg (map modPath topo) >>= eitherOrRefuse",
                      self.seg)
        self.assertLess(self.seg.index("productionLink"),
                        self.seg.index("discoverMakeGraph"))

    def test_positive_hi_from_captured_modules_not_scanned_topo(self):
        for needle in ("then emitHiFiles cfg [] modules",
                       "else emitMakeHiFiles cfg (makeUnitOf modules) topo",
                       "data ModInfo = ModInfo"):
            self.assertIn(needle, self.text)
        self.assertNotIn("\n      emitMakeHiFiles cfg (makeUnitOf modules) topo",
                         self.seg)
        # --make -c keeps its scanned closure .hi emission.
        self.assertIn("emitMakeHiFiles cfg (makeUnitOf modules) closure",
                      self.text)

    def test_positive_implicit_announcement_and_other_lanes_kept(self):
        for needle in ("captureSourcesWithGraph cliCaptureAbort captureGraph captureCfg implicitRoots",
                       "dedupCanonicalRoots hsInputs",
                       "publishedGraph <- readIORef graphRef",
                       "Just (_, _, _, announce) -> announce",
                       "makeCompileOnlyMain abi mcfg cfg targets prof topo byName rootNames mBoot",
                       "discoverMakeGraph ::"):
            self.assertIn(needle, self.text)

    def test_negative_selected_failures_not_swallowed(self):
        # Production capture still fails closed through eitherOrRefuse,
        # and distinct root files claiming one module still refuse
        # before capture (the graphout269 duplicate-root contract).
        self.assertIn("captureSources captureCfg productionRoots >>= eitherOrRefuse",
                      self.seg)
        for needle in ("are different source files claiming module",
                       "make: duplicate module "):
            self.assertIn(needle, self.text)


def w(rel_dir: Path, rel: str, text: str) -> None:
    p = rel_dir / rel
    p.parent.mkdir(parents=True, exist_ok=True)
    p.write_text(text, encoding="utf-8")


class CppInactiveInstalledTest(InstalledCompilerFixture):
    """Behavioural legs: explicit -o through the installed compiler."""

    def launch(self, work, roots, extra=()):
        old = Path.cwd()
        try:
            os.chdir(work)
            argv = production_argv(["--make", *roots, "-main-is", "Main.main", *extra],
                                   self.libexec / "boot.jar")
        finally:
            os.chdir(old)
        return subprocess.run([self.ghc, *argv], cwd=work, env=self.child,
                              timeout=900, capture_output=True)

    def check_jar(self, result, artifact, stdout):
        self.assertEqual(result.returncode, 0, result.stderr[-1200:])
        self.assertTrue(artifact.is_file(), artifact)
        ran = self.run_jar(artifact)
        self.assertEqual((ran.returncode, ran.stdout), (0, stdout),
                         ran.stderr[-1200:])

    def test_regression_ben_raytrace_inactive_sampler_shape(self):
        work = self.workdir("raytrace")
        w(work, "Main.hs",
          "module Main where\n"
          "import SamplerMonad\nimport Random\n"
          "import System.IO (putStrLn)\n"
          "main :: IO ()\nmain = putStrLn (show (tick + seedVal))\n")
        # ben-raytrace SamplerMonad.hs shape: only #else is compiled.
        w(work, "SamplerMonad.hs",
          "{-# LANGUAGE CPP #-}\n"
          "module SamplerMonad (tick) where\n"
          "#if defined(UNBOXED_SAMPLER)\n"
          "import SamplerMonad.Unboxed\n"
          "#elif defined(STRAND_SAMPLER)\n"
          "import SamplerMonad.STRand\n"
          "#else\n"
          "import SamplerMonad.Naive\n"
          "#endif\n")
        w(work, "SamplerMonad/Naive.hs",
          "module SamplerMonad.Naive (tick) where\nimport Data.Word (Word64)\ntick :: Word64\ntick = 42\n")
        # Inactive pair forms a cycle the scanner used to refuse on.
        w(work, "SamplerMonad/Unboxed.hs",
          "module SamplerMonad.Unboxed (tick) where\n"
          "import SamplerMonad.STRand\ntick = STRand.tick\n")
        w(work, "SamplerMonad/STRand.hs",
          "module SamplerMonad.STRand (tick) where\n"
          "import SamplerMonad.Unboxed\ntick = 1\n")
        # ben-raytrace Random.hs shape: inactive local branches.
        w(work, "Random.hs",
          "{-# LANGUAGE CPP #-}\n"
          "module Random (seedVal) where\n"
          "#if defined(RNG_LEHMER64_MUT)\n"
          "import Random.Lehmer64Mut\n"
          "#elif defined(RNG_WYHASH64)\n"
          "import Random.Wyhash64\n"
          "#else\n"
          "import Data.Word (Word64)\n"
          "seedVal :: Word64\nseedVal = 7\n"
          "#endif\n")
        w(work, "Random/Lehmer64Mut.hs",
          "module Random.Lehmer64Mut (seedVal) where\n"
          "import Main\nseedVal = 0\n")
        w(work, "Random/Wyhash64.hs",
          "module Random.Wyhash64 (seedVal) where\nseedVal = 0\n")
        result = self.launch(work, ["Main.hs"],
                              extra=["-o", "chosen.jar", "-hidir", "hi"])
        self.check_jar(result, work / "chosen.jar", b"49\n")
        # .hi only for modules pinned GHC actually compiled.
        self.assertTrue((work / "hi/SamplerMonad/Naive.hi").is_file())
        self.assertTrue((work / "hi/SamplerMonad.hi").is_file())
        self.assertFalse((work / "hi/SamplerMonad/Unboxed.hi").exists())
        self.assertFalse((work / "hi/SamplerMonad/STRand.hi").exists())
        self.assertFalse((work / "hi/Random/Lehmer64Mut.hi").exists())
        self.assertFalse((work / "hi/Random/Wyhash64.hi").exists())

    def test_positive_inactive_malformed_import_never_seen(self):
        work = self.workdir("inactive-malformed")
        w(work, "Main.hs",
          "{-# LANGUAGE CPP #-}\n"
          "module Main where\n"
          "#if defined(NEVER_DEFINED_MACRO_XYZ)\n"
          "import Ghost\n"
          "#else\n"
          "import Lib\n"
          "#endif\n"
          "import System.IO (putStrLn)\n"
          "main :: IO ()\nmain = putStrLn Lib.message\n")
        w(work, "Ghost.hs",
          "module Ghost where\nimport Main\nbroken = (((\n")
        w(work, "Lib.hs",
          "module Lib (message) where\n"
          "message :: String\nmessage = \"selected only\"\n")
        result = self.launch(work, ["Main.hs"],
                              extra=["-o", "chosen.jar", "-hidir", "hi"])
        self.check_jar(result, work / "chosen.jar", b"selected only\n")
        self.assertTrue((work / "hi/Lib.hi").is_file())
        self.assertFalse((work / "hi/Ghost.hi").exists())

    def test_positive_same_root_spelled_twice_deduplicates(self):
        work = self.workdir("root-alias")
        w(work, "Lib.hs",
          "module Lib (message) where\n"
          "message :: String\nmessage = \"deduped\"\n")
        w(work, "App.hs",
          "module Main where\nimport Lib\n"
          "import System.IO (putStrLn)\n"
          "main :: IO ()\nmain = putStrLn Lib.message\n")
        result = self.launch(work, ["Lib.hs", "./Lib.hs", "App.hs"],
                              extra=["-o", "chosen.jar"])
        self.check_jar(result, work / "chosen.jar", b"deduped\n")

    def test_negative_selected_malformed_import_fails_closed(self):
        work = self.workdir("selected-malformed")
        w(work, "Main.hs",
          "module Main where\nimport Bad\n"
          "import System.IO (putStrLn)\n"
          "main :: IO ()\nmain = putStrLn (show Bad.value)\n")
        w(work, "Bad.hs", "module Bad where\nvalue = (((\n")
        result = self.launch(work, ["Main.hs"],
                              extra=["-o", "chosen.jar", "-hidir", "hi"])
        self.assertNotEqual(result.returncode, 0, result.stderr[-1200:])
        self.assertFalse((work / "chosen.jar").exists())
        self.assertFalse((work / "hi/Bad.hi").exists())

    def test_negative_selected_cycle_fails_closed(self):
        work = self.workdir("selected-cycle")
        w(work, "Main.hs",
          "module Main where\nimport CycA\n"
          "import System.IO (putStrLn)\n"
          "main :: IO ()\nmain = putStrLn (show CycA.aVal)\n")
        w(work, "CycA.hs",
          "module CycA where\nimport CycB\naVal = CycB.bVal\n")
        w(work, "CycB.hs",
          "module CycB where\nimport CycA\nbVal = 1\n")
        result = self.launch(work, ["Main.hs"], extra=["-o", "chosen.jar"])
        self.assertNotEqual(result.returncode, 0, result.stderr[-1200:])
        self.assertFalse((work / "chosen.jar").exists())

    def test_negative_two_root_files_one_module_refuse(self):
        work = self.workdir("dup-roots")
        w(work, "Lib.hs",
          "module Lib (message) where\nmessage :: String\nmessage = \"one\"\n")
        w(work, "sub/Lib.hs",
          "module Lib (message) where\nmessage :: String\nmessage = \"two\"\n")
        w(work, "App.hs",
          "module Main where\nimport Lib\n"
          "import System.IO (putStrLn)\n"
          "main :: IO ()\nmain = putStrLn Lib.message\n")
        result = self.launch(work, ["Lib.hs", "sub/Lib.hs", "App.hs"],
                              extra=["-o", "chosen.jar"])
        self.assertNotEqual(result.returncode, 0, result.stderr[-1200:])
        self.assertIn(b"duplicate module Lib", result.stderr)
        self.assertIn(b"different source files", result.stderr)
        self.assertFalse((work / "chosen.jar").exists())


if __name__ == "__main__":
    unittest.main()
