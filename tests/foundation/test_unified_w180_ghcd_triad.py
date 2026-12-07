# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 triad for ``\\cases`` (LamCases) parity in GhcdMcpHs (w180).

Defect: ``GhcParserExtractor`` parses with ``LambdaCase`` forced on and
lowers both ``\\case`` and ``\\cases`` through
``SurfaceSyntax.lowerLamCase``, but ``GhcdMcpHs.parseHsText`` used plain
``initParserOpts`` (so ``\\cases`` lexed as an ordinary variable and the
module failed to parse) and ``walkLExpr`` answered ``[]`` for
``H.LamCases`` (so holes under ``\\cases`` were silently dropped while
the extractor lowers them).

Fix: ``parseHsText`` forces the same extension
(``xopt_set df LambdaCase``) and ``walkLExpr`` descends into
``H.LamCases`` exactly like ``H.LamCase`` (See
``Note [LamCases in GhcdMcpHs]`` in ``native-hs/ghcd/GhcdMcpHs.hs``).

Extended in w180 with lowered-form hole parity: ``GhcParserExtractor``
lowers boolean/pattern guards through ``SurfaceSyntax.guardedRhs``,
multi-way if through the same chain, list comprehensions through
``lowerListComp``, and bounded arithmetic sequences through
``lowerEnumFromTo``/``lowerEnumFromThenTo``, but ``GhcdMcpHs.walkGRHS``
skipped guards and ``walkLExpr`` answered ``[]`` for ``H.HsMultiIf``,
``H.HsDo``, and ``H.ArithSeq``. A hole in any of those positions was
silently dropped from hole diagnostics while the extractor lowered it —
worse, the unpatched hole still reached the extractor (which refuses
typed holes), so the whole file failed to load. Fix: ``walkGRHS``
descends into guard statements exactly like ``guardAlt``,
``walkLExpr`` descends into multi-way-if alternatives via
``walkGRHS``, into list-comprehension statements, and into
``FromTo``/``FromThenTo`` bounds (See
``Note [Lowered-form holes in GhcdMcpHs]``).
"""

from __future__ import annotations

import os
import subprocess
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
GHCD_MCP_HS = ROOT / "native-hs" / "ghcd" / "GhcdMcpHs.hs"
PINNED_GHC = os.environ.get(
    "PINNED_GHC",
    "/nix/store/yvg3dxx4hl7dn6r0m4vxvgdw80zngyi-ghc-jvm-native-oracle-9.14/bin/ghc",
)

PROBE_HS = r"""module Main where

import GhcdMcpHs (HsWorkspace (..), hsHoleInfoAt, loadHsWorkspace, renderHsLoadError)
import System.Environment (getArgs)
import System.Exit (exitFailure)

main :: IO ()
main = do
  (mode : libdir : rest) <- getArgs
  case (mode, rest) of
    ("span", [path, binder, n]) -> do
      src <- readFile path
      msp <- hsHoleInfoAt path src binder (read n)
      case msp of
        Just (sp, inLet) -> putStrLn ("SPAN:" ++ show sp ++ ":" ++ show inLet)
        Nothing -> putStrLn "NONE"
    ("load", [path]) -> do
      src <- readFile path
      res <- loadHsWorkspace (Just libdir) [(path, src)]
      case res of
        Right ws -> putStrLn ("LOAD_OK:" ++ show (length (hswDiags ws))
                              ++ ":" ++ show (length (hswDecls ws)))
        Left err -> putStrLn ("LOAD_FAIL:" ++ renderHsLoadError err)
    _ -> exitFailure
"""

LAMCASES_HS = """module LamCases where
pick :: Int -> Int -> Int
pick = \\cases
  x 0 -> x
  x _ -> _
"""

CASE_SINGLE_HS = """module CaseSingle where
f :: Int -> Int
f = \\case
  0 -> 1
  _ -> _
"""

MIXED_ARITY_HS = """module MixedArity where
g :: Int -> Int -> Int
g = \\cases
  x y -> x
  z -> z
"""

BROKEN_HS = "module Broken where\nbad = (\n"

GUARD_BOOL_HS = """module GuardBool where
f :: Int -> Int
f x | x == _ = 1
    | otherwise = 0
"""

GUARD_PAT_HS = """{-# LANGUAGE PatternGuards #-}
module GuardPat where
f :: Maybe Int -> Int
f m | Just y <- _ = y
    | otherwise = 0
"""

LISTCOMP_HS = """module ListCompHole where
g :: [Int] -> [Int]
g xs = [ y | y <- xs, y == _ ]
"""

LISTCOMP_GEN_HS = """module ListCompGenHole where
g :: [Int] -> [Int]
g xs = [ y | y <- _ ]
"""

ARITHSEQ_HS = """module ArithSeqHole where
h :: Int -> [Int]
h m = [1 .. _]
"""

MULTIIF_HS = """{-# LANGUAGE MultiWayIf #-}
module MultiIfHole where
f :: Int -> Int
f x = if | x == _ -> 1
         | otherwise -> 0
"""


class GhcdMcpHsLamCasesTriad(unittest.TestCase):
    """+ / - / regression triad for GhcdMcpHs ``\\cases`` parity."""

    @classmethod
    def setUpClass(cls) -> None:
        cls._tmp = tempfile.TemporaryDirectory(prefix="w180-ghcd-lamcases-")
        cls.work = Path(cls._tmp.name)
        (cls.work / "bin").mkdir()
        cls.exe = cls.work / "bin" / "ghcd_lamcases_probe"
        cls.libdir = subprocess.check_output([PINNED_GHC, "--print-libdir"], text=True).strip()
        # hsHoleInfoAt resolves the GHC libdir relative to the executable.
        try:
            os.symlink(cls.libdir, cls.work / "lib")
        except FileExistsError:
            pass
        main_hs = cls.work / "Main.hs"
        main_hs.write_text(PROBE_HS, encoding="utf-8")
        obj_dir = cls.work / "obj"
        obj_dir.mkdir(parents=True, exist_ok=True)
        cmd = [
            PINNED_GHC,
            "--make",
            "-Wall",
            "-Werror",
            "-Wcompat",
            "-Wincomplete-patterns",
            "-Wincomplete-uni-patterns",
            "-Wincomplete-record-updates",
            "-Widentities",
            "-Wredundant-constraints",
            "-threaded",
            "-package", "base",
            "-package", "containers",
            "-package", "directory",
            "-package", "filepath",
            "-package", "time",
            "-package", "bytestring",
            "-package", "unix",
            "-package", "ghc",
            "-package", "ghc-boot",
            "-package", "process",
            "-package", "text",
            "-package", "stm",
            "-package", "array",
            f"-i{ROOT / 'native-hs' / 'ghcd'}",
            f"-i{ROOT / 'native-hs' / 'declscc'}",
            f"-i{ROOT / 'native-hs' / 'driver'}",
            f"-i{ROOT / 'native-hs' / 'codegen'}",
            f"-i{ROOT / 'native-hs' / 'jstg'}",
            f"-i{ROOT / 'native-hs' / 'plan'}",
            "-j4",
            str(main_hs),
            "-outputdir",
            str(obj_dir),
            "-o",
            str(cls.exe),
        ]
        res = subprocess.run(cmd, cwd=str(ROOT), capture_output=True, text=True, timeout=600)
        if res.returncode != 0:
            raise AssertionError(f"Failed to compile GhcdMcpHs probe:\n{res.stdout}\n{res.stderr}")

    @classmethod
    def tearDownClass(cls) -> None:
        cls._tmp.cleanup()

    def _write(self, name: str, src: str) -> str:
        p = self.work / name
        p.write_text(src, encoding="utf-8")
        return str(p)

    def test_regression_note_and_parity_markers(self) -> None:
        src = GHCD_MCP_HS.read_text(encoding="utf-8")
        self.assertIn("Note [LamCases in GhcdMcpHs]", src)
        self.assertIn("xopt_set df LambdaCase", src)
        self.assertIn("H.LamCases -> walkMatches", src)

    def test_positive_lamcases_hole_loads_and_spans(self) -> None:
        path = self._write("LamCases.hs", LAMCASES_HS)
        r = subprocess.run([str(self.exe), "load", self.libdir, path],
                           capture_output=True, text=True, timeout=60)
        self.assertEqual(r.returncode, 0, msg=r.stdout + r.stderr)
        parts = r.stdout.strip().split(":")
        self.assertEqual(parts[0], "LOAD_OK", r.stdout)
        self.assertGreaterEqual(int(parts[1]), 1, r.stdout)
        self.assertGreaterEqual(int(parts[2]), 1, r.stdout)
        r = subprocess.run([str(self.exe), "span", self.libdir, path, "pick", "0"],
                           capture_output=True, text=True, timeout=60)
        self.assertEqual(r.returncode, 0, msg=r.stdout + r.stderr)
        out = r.stdout.strip()
        self.assertTrue(out.startswith("SPAN:"), out)
        self.assertIn("spanStartLine = 5", out)
        self.assertIn("spanStartCol = 10", out)
        self.assertTrue(out.endswith(":False"), out)

    def test_positive_case_singular_no_regression(self) -> None:
        path = self._write("CaseSingle.hs", CASE_SINGLE_HS)
        r = subprocess.run([str(self.exe), "load", self.libdir, path],
                           capture_output=True, text=True, timeout=60)
        self.assertEqual(r.returncode, 0, msg=r.stdout + r.stderr)
        self.assertTrue(r.stdout.strip().startswith("LOAD_OK"), r.stdout)
        r = subprocess.run([str(self.exe), "span", self.libdir, path, "f", "0"],
                           capture_output=True, text=True, timeout=60)
        self.assertEqual(r.returncode, 0, msg=r.stdout + r.stderr)
        self.assertTrue(r.stdout.strip().startswith("SPAN:"), r.stdout)

    def test_regression_lowered_form_markers(self) -> None:
        src = GHCD_MCP_HS.read_text(encoding="utf-8")
        self.assertIn("Note [Lowered-form holes in GhcdMcpHs]", src)
        self.assertIn("walkGuardStmt", src)
        self.assertIn("walkLcStmt", src)
        self.assertIn("H.HsMultiIf", src)
        self.assertIn("FromThenTo", src)

    def _assert_loads_with_hole_span(self, name: str, src: str, binder: str,
                                     line: int, col: int) -> None:
        path = self._write(name, src)
        r = subprocess.run([str(self.exe), "load", self.libdir, path],
                           capture_output=True, text=True, timeout=60)
        self.assertEqual(r.returncode, 0, msg=r.stdout + r.stderr)
        parts = r.stdout.strip().split(":")
        self.assertEqual(parts[0], "LOAD_OK", r.stdout)
        self.assertGreaterEqual(int(parts[1]), 1, r.stdout)
        self.assertGreaterEqual(int(parts[2]), 1, r.stdout)
        r = subprocess.run([str(self.exe), "span", self.libdir, path, binder, "0"],
                           capture_output=True, text=True, timeout=60)
        self.assertEqual(r.returncode, 0, msg=r.stdout + r.stderr)
        out = r.stdout.strip()
        self.assertTrue(out.startswith("SPAN:"), out)
        self.assertIn(f"spanStartLine = {line}", out)
        self.assertIn(f"spanStartCol = {col}", out)
        self.assertTrue(out.endswith(":False"), out)

    def test_positive_boolean_guard_hole_loads_and_spans(self) -> None:
        self._assert_loads_with_hole_span(
            "GuardBool.hs", GUARD_BOOL_HS, "f", 3, 12)

    def test_positive_pattern_guard_hole_loads_and_spans(self) -> None:
        self._assert_loads_with_hole_span(
            "GuardPat.hs", GUARD_PAT_HS, "f", 4, 17)

    def test_positive_listcomp_guard_hole_loads_and_spans(self) -> None:
        self._assert_loads_with_hole_span(
            "ListCompHole.hs", LISTCOMP_HS, "g", 3, 28)

    def test_positive_listcomp_generator_hole_loads_and_spans(self) -> None:
        self._assert_loads_with_hole_span(
            "ListCompGenHole.hs", LISTCOMP_GEN_HS, "g", 3, 19)

    def test_positive_arithseq_hole_loads_and_spans(self) -> None:
        self._assert_loads_with_hole_span(
            "ArithSeqHole.hs", ARITHSEQ_HS, "h", 3, 13)

    def test_positive_multiif_hole_loads_and_spans(self) -> None:
        self._assert_loads_with_hole_span(
            "MultiIfHole.hs", MULTIIF_HS, "f", 4, 17)

    def test_negative_mixed_arity_refused(self) -> None:
        path = self._write("MixedArity.hs", MIXED_ARITY_HS)
        r = subprocess.run([str(self.exe), "load", self.libdir, path],
                           capture_output=True, text=True, timeout=60)
        self.assertEqual(r.returncode, 0, msg=r.stdout + r.stderr)
        out = r.stdout.strip()
        self.assertTrue(out.startswith("LOAD_FAIL:"), out)
        self.assertIn("same number", out)

    def test_negative_broken_and_unknown_binder_fail_closed(self) -> None:
        path = self._write("Broken.hs", BROKEN_HS)
        r = subprocess.run([str(self.exe), "load", self.libdir, path],
                           capture_output=True, text=True, timeout=60)
        self.assertEqual(r.returncode, 0, msg=r.stdout + r.stderr)
        self.assertTrue(r.stdout.strip().startswith("LOAD_FAIL:"), r.stdout)
        good = self._write("LamCasesGood.hs", LAMCASES_HS)
        r = subprocess.run([str(self.exe), "span", self.libdir, good, "nope", "0"],
                           capture_output=True, text=True, timeout=60)
        self.assertEqual(r.returncode, 0, msg=r.stdout + r.stderr)
        self.assertEqual(r.stdout.strip(), "NONE")


if __name__ == "__main__":
    unittest.main()
