# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 triad for GhcdMcpHs total PView pattern handling (w180).

Defect: after DeclSCC added ``PView Expr Pat`` to ``SurfaceSyntax.Pat``,
``GhcdMcpHs.clauseParams`` and ``GhcdMcpHs.isVarWildPat`` failed
``-Wincomplete-patterns -Werror`` during ``check-ghcd-mcp.sh``.

Fix: handle ``PView`` totals cleanly in both functions (See
``Note [PView in GhcdMcpHs]`` in ``native-hs/ghcd/GhcdMcpHs.hs``).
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
    "/nix/store/yvg3dxx4hl7dn6r0m4vxzvgdw80zngyi-ghc-jvm-native-oracle-9.14/bin/ghc",
)

PROBE_HS = r"""{-# LANGUAGE ViewPatterns #-}
module Main where

import GhcdMcpHs (HsLoadError (..), HsWorkspace (..), loadHsWorkspace, lowerDeclClauses, renderHsLoadError)
import qualified SurfaceSyntax as Surf
import System.Environment (getArgs)
import System.Exit (exitFailure)

main :: IO ()
main = do
  [mode, libdir, path] <- getArgs
  case mode of
    "positive_view" -> do
      src <- readFile path
      res <- loadHsWorkspace (Just libdir) [(path, src)]
      case res of
        Right ws | not (null (hswDecls ws)) -> putStrLn "POS_VIEW_OK"
        Right _ -> putStrLn "unexpected empty decls" >> exitFailure
        Left err -> putStrLn (renderHsLoadError err) >> exitFailure
    "positive_clauses" ->
      case lowerDeclClauses [([Surf.PView (Surf.EVar Nothing "id") (Surf.PVar "y")], Surf.EVar Nothing "y")] of
        Right (["matchArg1"], _) -> putStrLn "POS_CLAUSES_OK"
        Right other -> print other >> exitFailure
        Left err -> putStrLn err >> exitFailure
    "negative_empty" ->
      case lowerDeclClauses [] of
        Left msg -> putStrLn ("NEG_EMPTY:" ++ msg)
        Right _ -> exitFailure
    "negative_bad_hs" -> do
      src <- readFile path
      res <- loadHsWorkspace (Just libdir) [(path, src)]
      case res of
        Left (HsLoadError _ msg) -> putStrLn ("NEG_ERR:" ++ take 40 msg)
        Right _ -> exitFailure
    _ -> exitFailure
"""


class GhcdMcpHsPViewTriad(unittest.TestCase):
    """+ / - / regression triad for GhcdMcpHs PView total handling."""

    @classmethod
    def setUpClass(cls) -> None:
        cls._tmp = tempfile.TemporaryDirectory(prefix="w180-ghcd-pview-")
        cls.work = Path(cls._tmp.name)
        cls.exe = cls.work / "ghcd_pview_probe"
        cls.libdir = subprocess.check_output([PINNED_GHC, "--print-libdir"], text=True).strip()
        main_hs = cls.work / "Main.hs"
        main_hs.write_text(PROBE_HS, encoding="utf-8")
        prebuilt = ROOT / ".build" / "native-cli" / "ghcdmcp-obj"
        obj_dir = cls.work / "obj"
        if (prebuilt / "GhcdMcpHs.o").is_file():
            subprocess.run(["/bin/cp", "-Rc", str(prebuilt), str(obj_dir)], check=True)
        else:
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

    def test_regression_note_and_mcp_gate(self) -> None:
        src = GHCD_MCP_HS.read_text(encoding="utf-8")
        self.assertIn("Note [PView in GhcdMcpHs]", src)
        self.assertIn("PView _view _p", src)

    def test_positive_view_pattern_lowers(self) -> None:
        view_hs = self.work / "ViewDemo.hs"
        view_hs.write_text(
            "{-# LANGUAGE ViewPatterns #-}\n"
            "module ViewDemo where\n"
            "addOne :: Int -> Int\n"
            "addOne x = x + 1\n"
            "useView :: Int -> Int\n"
            "useView (addOne -> y) = y\n",
            encoding="utf-8",
        )
        r1 = subprocess.run([str(self.exe), "positive_view", self.libdir, str(view_hs)], capture_output=True, text=True, timeout=30)
        self.assertEqual(r1.returncode, 0, msg=r1.stdout + r1.stderr)
        self.assertEqual(r1.stdout.strip(), "POS_VIEW_OK")
        r2 = subprocess.run([str(self.exe), "positive_clauses", self.libdir, str(view_hs)], capture_output=True, text=True, timeout=30)
        self.assertEqual(r2.returncode, 0, msg=r2.stdout + r2.stderr)
        self.assertEqual(r2.stdout.strip(), "POS_CLAUSES_OK")

    def test_negative_empty_and_malformed_hs(self) -> None:
        bad_hs = self.work / "Broken.hs"
        bad_hs.write_text("module Broken where\nbad = (\n", encoding="utf-8")
        r1 = subprocess.run([str(self.exe), "negative_empty", self.libdir, str(bad_hs)], capture_output=True, text=True, timeout=30)
        self.assertEqual(r1.returncode, 0, msg=r1.stdout + r1.stderr)
        self.assertTrue(r1.stdout.strip().startswith("NEG_EMPTY:"), r1.stdout)
        r2 = subprocess.run([str(self.exe), "negative_bad_hs", self.libdir, str(bad_hs)], capture_output=True, text=True, timeout=30)
        self.assertEqual(r2.returncode, 0, msg=r2.stdout + r2.stderr)
        self.assertTrue(r2.stdout.strip().startswith("NEG_ERR:"), r2.stdout)


if __name__ == "__main__":
    unittest.main()
