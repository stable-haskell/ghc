#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad w282-s7b: tight multi-module LSP spans (Goal 0037 --lsp).
Regression: chunk-span stabbing resolved literal cursors and qualified
ALib.longerName uses to the containing chunk binder; use ranges ended at
col+1; renameWord rewrote 1foo. (+): exact heading/use token ranges, qualified
def/hover/rename with qualifier-preserving sites, CST hover + edit-script
commutation vs fresh parse. (-): literal/bad-qualifier cursors refuse
fail-closed; digit-led fragments never rename. Cabal leg stages a temp copy
(cabal-version first, library other-modules) as in the w277 triad.
"""
from __future__ import annotations
import os, shutil, subprocess, tempfile, unittest
from pathlib import Path
ROOT = Path(__file__).resolve().parents[2]; GHCD = ROOT / "native-hs" / "ghcd"
FLAGS = ["-O1", "-Wall", "-Werror", "-Wcompat", "-Wincomplete-uni-patterns",
         "-Wincomplete-record-updates", "-Widentities", "-Wredundant-constraints",
         "-Wmissing-export-lists"]
PROBE = r'''
module Main (main) where
import GreenCst (applyEdit, chunkModule, chunkTokenSpanAt, qualifiedBase, renderGreenCst)
import IncrementalChecker (Decl(..), SigStatus(..), renameWord)
import LspServer
import qualified Data.Map.Strict as Map
main :: IO ()
main = do
  let mkD n s b = Decl n s SigComplete True b Nothing [] False False False
      srcA = unlines ["module ALib where","","longerName :: Int -> Int",
        "longerName x = x + 1","helper :: Int","helper = longerName 41",
        "selfQ :: Int","selfQ = ALib.longerName 44"]
      srcB = unlines ["module B where","import ALib","","caller :: Int",
        "caller = longerName 42","callerQ :: Int","callerQ = ALib.longerName 43",
        "callerR :: Int","callerR = Other.longerName 45"]
      dsA = [mkD "longerName" (Just "Int -> Int") "x + 1",
             mkD "helper" (Just "Int") "longerName 41",
             mkD "selfQ" (Just "Int") "ALib.longerName 44"]
      dsB = [mkD "caller" (Just "Int") "longerName 42",
             mkD "callerQ" (Just "Int") "ALib.longerName 43",
             mkD "callerR" (Just "Int") "Other.longerName 45"]
      ws0 = workspaceAddFile emptyWorkspace 1 srcA [] dsA
              [("helper","longerName"),("selfQ","longerName")] []
      ws = workspaceAddFile ws0 2 srcB [] dsB
             [("caller","longerName"),("callerQ","longerName")] []
      q lbl v = putStrLn (lbl ++ "=" ++ show v)
      cod r = either renameRefusalCode show r
      docB = chunkModule [] srcB
      srvA = newServer srcA [] dsA [("helper","longerName"),("selfQ","longerName")] []
      spliced = take 3 (lines srcB) ++ ["-- note"] ++ drop 3 (lines srcB)
      (doc2, _st) = applyEdit docB 4 4 ["-- note"]
      fresh = chunkModule [] (unlines spliced)
  q "DEF-BARE" (workspaceDefinitionRangesAt ws 2 5 10)
  q "REFS" (workspaceReferencesToggled ws 2 5 10 False)
  q "HIGHLIGHTS" (workspaceHighlightsAt ws 2 5 10)
  q "DEF-QUAL" (workspaceDefinitionRangesAt ws 2 7 16)
  q "HOVER-QUAL" (workspaceHover ws 2 7 16)
  q "PREP-QUAL" (cod (workspacePrepareRename ws 2 7 16))
  q "RENAME-QUAL" (cod (workspaceRename ws 2 7 16 "shorter"))
  q "PREP-DEF" (cod (workspacePrepareRename ws 1 4 2))
  q "DEF-LIT" (workspaceDefinitionRangesAt ws 2 5 22)
  q "HOVER-LIT" (workspaceHover ws 2 5 22)
  q "HOVERAT-LIT" (workspaceHoverAt ws 2 5 22)
  q "PREP-LIT" (cod (workspacePrepareRename ws 2 5 22))
  q "RENAME-LIT" (cod (workspaceRename ws 2 5 22 "shorter"))
  q "DEF-BADQUAL" (workspaceDefinitionRangesAt ws 2 9 17)
  q "HOVER-BADQUAL" (workspaceHover ws 2 9 17)
  q "WORD" (renameWord "foo" "wibble" "1foo foo xfoo ALib.foo _foo")
  q "TOKSPAN-QUAL" (chunkTokenSpanAt docB 7 16)
  q "QUALBASE" (qualifiedBase "Data.List.map")
  q "CSTHOVER-QUAL" (cstHoverAt srvA 8 22)
  q "SINGLE-REFS" (singleReferencesToggled srvA 1 6 10 False)
  q "COMMUTE" (chunkTokenSpanAt doc2 8 16 == chunkTokenSpanAt fresh 8 16
               && chunkTokenSpanAt doc2 8 16 == Just ("ALib.longerName", 10, 25)
               && renderGreenCst doc2 == renderGreenCst fresh)
  case workspaceRenameApply ws 2 7 16 "shorter" of
    Left r -> putStrLn ("APPLY=Left " ++ renameRefusalCode r)
    Right o -> do
      let w = roWorkspace o
          srcOf g = case Map.lookup g (wsSpecs w) of
            Just sp -> specSrc sp; Nothing -> "<none>"
      putStrLn ("APPLY-SITES=" ++ show (roSites o))
      putStrLn ("APPLY-B7=" ++ show (lines (srcOf 2) !! 6))
      putStrLn ("APPLY-B5=" ++ show (lines (srcOf 2) !! 4))
      putStrLn ("APPLY-A8=" ++ show (lines (srcOf 1) !! 7))
'''
def _run(cmd, cwd, timeout=900):
    return subprocess.run(cmd, cwd=cwd, capture_output=True, text=True,
                          timeout=timeout, env=dict(os.environ, CABAL_JOBS="2", GHC_NUM_THREADS="2"))
class Triad(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        cls.ghc, cls.cabal = shutil.which("ghc"), shutil.which("cabal")
        if not cls.ghc or not cls.cabal: raise unittest.SkipTest("pinned ghc/cabal not on PATH")
        cls.tmp = Path(tempfile.mkdtemp(prefix="w282-lsp-", dir="/tmp")); cls.out = ""
        d = cls.tmp / "ghcd-lsp"; d.mkdir()
        for f in GHCD.glob("*.hs"): (d / f.name).symlink_to(f.resolve())
        (d / "GHC").symlink_to((GHCD / "GHC").resolve(), target_is_directory=True)
        lines = (GHCD / "ghcd-lsp.cabal").read_text().splitlines()
        text = "\n".join([x for x in lines if x.startswith("cabal-version:")]
                         + [x for x in lines if not x.startswith("cabal-version:")]) + "\n"
        text = text.replace("    , LspServer\n",
                            "    , LspServer\n  other-modules:\n      GreenCst\n    , GhcdSlice9\n", 1)
        (d / "ghcd-lsp.cabal").write_text(text)
        r = _run([cls.cabal, "build", f"--builddir={cls.tmp}/dist", "lib:ghcd-lsp"], cwd=d)
        assert r.returncode == 0, f"cabal ghcd-lsp:\n{r.stdout}\n{r.stderr}"
        src = cls.tmp / "Probe.hs"; src.write_text(PROBE)
        r = _run([cls.ghc] + FLAGS + [f"-i{GHCD}", f"-outputdir={cls.tmp}/obj",
                                      "-o", str(cls.tmp / "probe"), str(src)], cwd=cls.tmp)
        assert r.returncode == 0, f"ghc probe:\n{r.stdout}\n{r.stderr}"
        r = _run([str(cls.tmp / "probe")], cwd=ROOT, timeout=120)
        cls.out = r.stdout + r.stderr; assert r.returncode == 0, cls.out
    @classmethod
    def tearDownClass(cls): shutil.rmtree(cls.tmp, ignore_errors=True)
    def lines(self, k): return [x[len(k) + 1:] for x in self.out.splitlines() if x.startswith(k + "=")]
    def test_regression_cabal_and_strict_build(self):
        self.assertTrue((self.tmp / "dist").exists())
        self.assertTrue(self.lines("DEF-BARE") and self.lines("PREP-DEF"))
    def test_plus_exact_definition_and_use_ranges(self):
        self.assertEqual(eval(self.lines("DEF-BARE")[0]), [(1, 3, 0, 3, 10), (1, 4, 0, 4, 10)])
        self.assertEqual(eval(self.lines("REFS")[0]),
                         [(1, 3, 0, 3, 10), (1, 4, 0, 4, 10), (1, 6, 9, 6, 19),
                          (1, 8, 8, 8, 23), (2, 5, 9, 5, 19), (2, 7, 10, 7, 25)])
        self.assertEqual(eval(self.lines("SINGLE-REFS")[0]),
                         [(3, 0, 3, 10), (4, 0, 4, 10), (6, 9, 6, 19), (8, 8, 8, 23)])
    def test_plus_qualified_def_hover_rename(self):
        self.assertEqual(eval(self.lines("DEF-QUAL")[0]), [(1, 3, 0, 3, 10), (1, 4, 0, 4, 10)])
        self.assertEqual(self.lines("HOVER-QUAL"), ['Just "longerName :: Int -> Int  [arity 0]"'])
        self.assertEqual(self.lines("RENAME-QUAL"),
                         ['"[(1,3,0),(1,4,0),(1,6,9),(1,8,13),(2,5,9),(2,7,15)]"'])
        self.assertEqual(self.lines("APPLY-B7"), ['"callerQ = ALib.shorter 43"'])
        self.assertEqual(self.lines("APPLY-A8"), ['"selfQ = ALib.shorter 44"'])
    def test_plus_cst_hover_and_edit_commutation(self):
        self.assertEqual(self.lines("TOKSPAN-QUAL"), ['Just ("ALib.longerName",10,25)'])
        self.assertEqual(self.lines("CSTHOVER-QUAL"), ['Just "longerName :: Int -> Int  [arity 0]"'])
        self.assertEqual(self.lines("COMMUTE"), ["True"])
    def test_minus_literal_and_bad_qualifier_refuse(self):
        self.assertEqual(eval(self.lines("DEF-LIT")[0]), [])
        self.assertEqual(self.lines("HOVER-LIT"), ["Nothing"])
        self.assertTrue(self.lines("HOVERAT-LIT")[0].startswith("Left"))
        for k in ("PREP-LIT", "RENAME-LIT"):
            self.assertEqual(self.lines(k), ['"rename-no-symbol"'], k)
        self.assertEqual(eval(self.lines("DEF-BADQUAL")[0]), [])
        self.assertEqual(self.lines("HOVER-BADQUAL"), ["Nothing"])
    def test_minus_digit_led_word_never_renames(self):
        self.assertEqual(self.lines("WORD"), ['"1foo wibble xfoo ALib.wibble _foo"'])
if __name__ == "__main__": unittest.main()
