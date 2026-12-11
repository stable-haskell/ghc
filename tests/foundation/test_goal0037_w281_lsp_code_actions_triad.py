#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Goal 0037 w281-s7c triad (INV-QUAL-007): LSP safe quick fixes.

Regression: `(x]` netted bracket balance 0 and parsed as a decl (no
stub, no diagnostic); a bare-name unused-import scan missed qualified
uses such as `Lib.inc`. (+): typed bracketIssues/missing closers,
close-brackets insertion fix, provably-unused import suggestions via
complete home/boot export lists. (-): mismatched/unmatched brackets,
unknown-export imports, and stale applies fail closed.
Build flags mirror ghcd-lsp.cabal common warnings (-Wall -Werror ...)."""
from __future__ import annotations
import shutil, subprocess, tempfile, unittest
from pathlib import Path
ROOT = Path(__file__).resolve().parents[2]
FLAGS = ["-O1", "-Wall", "-Werror", "-Wcompat", "-Wincomplete-uni-patterns",
         "-Wincomplete-record-updates", "-Widentities", "-Wredundant-constraints",
         "-threaded", "-hide-all-packages", "-package", "base", "-package", "containers"]
PROBE = r'''
{-# OPTIONS_GHC -Wno-missing-signatures #-}
module Main (main) where
import qualified Data.Map.Strict as Map
import Data.List (isInfixOf)
import System.Exit (exitFailure)
import GreenCst
import IncrementalChecker
import LspServer
mkDecl n b = Decl n Nothing SigPartial True b Nothing [] False False False
toksOf s = fst (scanToks s)
isUnmatched (BracketUnmatchedClose _t) = True
isUnmatched _other = False
idsOf boots ws f = case workspaceCodeActionsIn boots ws f 1 0 9 80 of
  Right as -> map caId as; Left _e -> []
srvOf ws f = case Map.lookup f (wsFiles ws) of Just s -> s; Nothing -> newServer "" [] [] [] []
main = do
  let boots = Map.fromList [("bootUtil", "Boot")]
      ws = foldr (\(f, src, ds) w -> workspaceAddFile w f src [] ds [] []) emptyWorkspace
        [ (1, "module Lib\ninc = 1\nhelper = 2\n", [mkDecl "inc" "1", mkDecl "helper" "2"])
        , (2, "module App\nimport Lib\nimport Boot\nmain = Lib.inc + bootUtil\n", [mkDecl "main" "Lib.inc bootUtil"])
        , (3, "module Idle\nimport Lib\nlonely = 1\n", [mkDecl "lonely" "1"])
        , (4, "module Broken\nfoo x = ([x,\n", [mkDecl "foo" "[x"])
        , (5, "module Bad\nfoo = (1]\n", [mkDecl "foo" "(1]"])
        , (6, "module Quiet\nimport Mystery\nq = 1\n", [mkDecl "q" "1"]) ]
      docM = chunkModule [] "module Bad\nfoo = (1]\n"
      stubNotes = [n | g <- greenOfModule docM, Just n <- [stubError g]]
      applied = workspaceApplyCodeAction ws 4 "close-brackets"
      afterFix = case applied of
        Right (_d, w2) -> bracketFixOf (srvOf w2 4) 1 99 == Nothing
          && any ("])" `isInfixOf`) (docLines (srvDoc (srvOf w2 4)))
        Left _e -> False
      legs =
        [ ("regression/mismatch-stub", any ("mismatched" `isInfixOf`) stubNotes)
        , ("regression/mismatch-issue", case bracketIssues (toksOf "foo = (1]") of
            [BracketMismatch _t c] -> c == ')'; _other -> False)
        , ("regression/unclosed-closers", bracketMissingClosers (toksOf "foo x = ([{x") == "}])")
        , ("positive/balanced-nested", bracketIssues (toksOf "foo = ([{1}])") == []
            && bracketMissingClosers (toksOf "foo = ([{1}])") == "")
        , ("positive/unmatched-issue", case bracketIssues (toksOf "foo = 1)") of
            [i] -> isUnmatched i; _other -> False)
        , ("positive/unused-imports", unusedImportsOf
            [("Lib", ["helper", "inc"]), ("Data.Map", ["lookup"]), ("Boot", ["bootUtil"])]
            ["main", "Data.Map.lookup", "bootUtil"] == ["Lib"])
        , ("positive/qualified-used", unusedImportsOf [("Lib", ["helper"])] ["Lib.helper"] == [])
        , ("positive/suggest-unused", "remove-import:Lib" `elem` idsOf boots ws 3)
        , ("positive/qualified-not-unused", not ("remove-import:Lib" `elem` idsOf boots ws 2)
            && not ("remove-import:Boot" `elem` idsOf boots ws 2))
        , ("positive/close-brackets-offered", "close-brackets" `elem` idsOf boots ws 4)
        , ("positive/close-brackets-applies", afterFix)
        , ("negative/mismatch-no-fix", not ("close-brackets" `elem` idsOf boots ws 5)
            && case workspaceApplyCodeAction ws 5 "close-brackets" of
                 Left e -> "stale-action" `isInfixOf` e; Right _r -> False)
        , ("negative/unknown-export-kept", not ("remove-import:Mystery" `elem` idsOf boots ws 6))
        , ("negative/stale-on-balanced", case workspaceApplyCodeAction ws 2 "close-brackets" of
            Left e -> "stale-action" `isInfixOf` e; Right _r -> False)
        , ("negative/unknown-action", case workspaceApplyCodeAction ws 4 "bogus" of
            Left e -> "unknown-action" `isInfixOf` e; Right _r -> False) ]
  mapM_ (\(n, ok) -> putStrLn ((if ok then "PASS " else "FAIL ") ++ n)) legs
  if all snd legs then return () else exitFailure
'''
class W281LspCodeActionsTriad(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        cls.ghc = shutil.which("ghc")
        if cls.ghc is None: raise unittest.SkipTest("ghc not on PATH")
        cls.tmp = tempfile.TemporaryDirectory(prefix="w281-lsp-"); td = Path(cls.tmp.name)
        (td / "Probe.hs").write_text(PROBE, encoding="utf-8")
        cmd = [cls.ghc, "--make", *FLAGS, "-inative-hs/ghcd", "-outputdir", str(td / "obj"),
               "-o", str(td / "probe"), str(td / "Probe.hs")]
        proc = subprocess.run(cmd, cwd=str(ROOT), capture_output=True, text=True, timeout=900)
        if proc.returncode != 0: raise AssertionError("probe build failed:\n" + proc.stderr[-4000:])
        cls.out = subprocess.run([str(td / "probe")], capture_output=True, text=True, timeout=300)
    @classmethod
    def tearDownClass(cls) -> None:
        cls.tmp.cleanup()
    def test_probe_legs(self) -> None:
        legs = ("regression/mismatch-stub", "regression/mismatch-issue", "regression/unclosed-closers",
                "positive/balanced-nested", "positive/unmatched-issue", "positive/unused-imports",
                "positive/qualified-used", "positive/suggest-unused", "positive/qualified-not-unused",
                "positive/close-brackets-offered", "positive/close-brackets-applies",
                "negative/mismatch-no-fix", "negative/unknown-export-kept",
                "negative/stale-on-balanced", "negative/unknown-action")
        for leg in legs:
            with self.subTest(leg=leg):
                self.assertIn("PASS " + leg, self.out.stdout, self.out.stdout + self.out.stderr)
        self.assertNotIn("FAIL ", self.out.stdout)
        self.assertEqual(self.out.returncode, 0, self.out.stdout + self.out.stderr)
if __name__ == "__main__": unittest.main()
