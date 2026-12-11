#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad w285-s7c: operator binder hover/signature (Goal 0037 --lsp).

Regression: 'chunkTokenSpanAt' matched only 'TkIdent', so operator
binders '((+++))' got no token span, no 'chunkSignature' (its pattern
required an identifier heading), and no hover at definition or use
sites locally or cross-module via a qualified 'ALib.+++' use;
'renameWord' likewise never rewrote operator occurrences (it scanned
identifier runs only). Numeric literals lexed as 'TkIdent' ("42")
also posed as name tokens at the cursor.
(+): exact operator token spans at heading/use/qualified sites,
declared signature for '(+++)' and colon-carrying '(:++)', bare and
cross-module qualified hover, heading definition ranges, operator
rename preserving qualifiers and longer operator runs, and
edit-script commutation (token spans + diagnostics + render vs a
fresh parse after edits that rewrite the operator use site).
(-): cursor on '::', on an undeclared '+', and on a numeric literal
refuse fail-closed (no token / no hover / no definitions).
Cabal leg stages a temp copy (cabal-version first, library
other-modules) as in the w277/w282 triads.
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
import GreenCst (applyEdit, chunkModule, chunkSignature, chunkTokenSpanAt,
                 moduleDiagnostics, renderGreenCst)
import IncrementalChecker (Decl(..), SigStatus(..), renameWord)
import LspServer
main :: IO ()
main = do
  let mkD n s b = Decl n s SigComplete True b Nothing [] False False False
      srcA = unlines ["module ALib where","","(+++) :: Int -> Int -> Int",
        "x +++ y = x + y","","helper :: Int","helper = 1 +++ 2"]
      srcB = unlines ["module B where","import ALib","","caller :: Int",
        "caller = 40 +++ 2","","callerQ :: Int","callerQ = ALib.+++ 41 2",
        "plain :: Int","plain = 1 + 42","badQ = Other.+++ 1 2"]
      srcC = unlines ["module C where","","(:++) :: Int -> Int -> Int",
        "x :++ y = x"]
      dsA = [mkD "+++" (Just "Int -> Int -> Int") "x + y",
             mkD "helper" (Just "Int") "1 +++ 2"]
      dsB = [mkD "caller" (Just "Int") "40 +++ 2",
             mkD "callerQ" (Just "Int") "ALib.+++ 41 2",
             mkD "plain" (Just "Int") "1 + 42"]
      ws0 = workspaceAddFile emptyWorkspace 1 srcA [] dsA [("helper","+++")] []
      ws = workspaceAddFile ws0 2 srcB [] dsB
             [("caller","+++"),("callerQ","+++")] []
      q lbl v = putStrLn (lbl ++ "=" ++ show v)
      docA = chunkModule [] srcA; docB = chunkModule [] srcB
      docC = chunkModule [] srcC
      srvA = newServer srcA [] dsA [("helper","+++")] []
      (doc2, _st) = applyEdit docA 7 8 ["helper = _ +++ 2"]
      fresh = chunkModule [] (unlines (take 6 (lines srcA) ++ ["helper = _ +++ 2"]))
  q "SIG-OP" (chunkSignature docA "+++")
  q "SIG-COLONOP" (chunkSignature docC ":++")
  q "TOK-DEF" (chunkTokenSpanAt docA 3 2)
  q "TOK-USE" (chunkTokenSpanAt docA 7 12)
  q "TOK-QUALOP" (chunkTokenSpanAt docB 8 16)
  q "HOV-A" (cstHoverAt srvA 7 12)
  q "HOV-QUAL" (workspaceHover ws 2 8 16)
  q "HOVAT-QUAL" (workspaceHoverAt ws 2 8 16)
  q "DEF-QUAL" (workspaceDefinitionRangesAt ws 2 8 16)
  q "WORDOP" (renameWord "+++" "<+>" "x +++ y ++++ ALib.+++ z")
  q "TOK-COLON" (chunkTokenSpanAt docA 3 6)
  q "TOK-NUM" (chunkTokenSpanAt docB 10 13)
  q "HOV-PLUS" (workspaceHover ws 2 10 10)
  q "DEF-NUM" (workspaceDefinitionRangesAt ws 2 10 13)
  q "HOV-BADQUAL" (workspaceHover ws 2 11 14)
  q "DEF-BADQUAL" (workspaceDefinitionRangesAt ws 2 11 14)
  q "COMMUTE" (chunkTokenSpanAt doc2 7 12 == chunkTokenSpanAt fresh 7 12
               && chunkTokenSpanAt doc2 7 12 == Just ("+++",11,14)
               && moduleDiagnostics doc2 == moduleDiagnostics fresh
               && renderGreenCst doc2 == renderGreenCst fresh)
'''
def _run(cmd, cwd, timeout=900):
    return subprocess.run(cmd, cwd=cwd, capture_output=True, text=True,
                          timeout=timeout, env=dict(os.environ, CABAL_JOBS="2", GHC_NUM_THREADS="2"))
class Triad(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        cls.ghc, cls.cabal = shutil.which("ghc"), shutil.which("cabal")
        if not cls.ghc or not cls.cabal: raise unittest.SkipTest("pinned ghc/cabal not on PATH")
        cls.tmp = Path(tempfile.mkdtemp(prefix="w285-s7c-lsp-", dir="/tmp")); cls.out = ""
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
    def test_regression_strict_build(self):
        self.assertTrue((self.tmp / "dist").exists())
        self.assertTrue(self.lines("SIG-OP") and self.lines("TOK-USE"))
    def test_plus_operator_signature_and_token_spans(self):
        self.assertEqual(self.lines("SIG-OP"), ['Just "Int -> Int -> Int"'])
        self.assertEqual(self.lines("SIG-COLONOP"), ['Just "Int -> Int -> Int"'])
        self.assertEqual(self.lines("TOK-DEF"), ['Just ("+++",1,4)'])
        self.assertEqual(self.lines("TOK-USE"), ['Just ("+++",11,14)'])
        self.assertEqual(self.lines("TOK-QUALOP"), ['Just (".+++",14,18)'])
    def test_plus_operator_hover_and_definition(self):
        self.assertEqual(self.lines("HOV-A"), ['Just "+++ :: Int -> Int -> Int  [arity 0]"'])
        self.assertEqual(self.lines("HOV-QUAL"), ['Just "+++ :: Int -> Int -> Int  [arity 0]"'])
        self.assertEqual(self.lines("HOVAT-QUAL"), ['Right "+++ :: Int -> Int -> Int  [arity 0]"'])
        self.assertEqual(eval(self.lines("DEF-QUAL")[0]), [(1, 3, 1, 3, 4)])
    def test_plus_operator_rename_word(self):
        self.assertEqual(self.lines("WORDOP"), ['"x <+> y ++++ ALib.<+> z"'])
    def test_plus_edit_commutation(self):
        self.assertEqual(self.lines("COMMUTE"), ["True"])
    def test_minus_punctuation_and_literals_refuse(self):
        self.assertEqual(self.lines("TOK-COLON"), ["Nothing"])
        self.assertEqual(self.lines("TOK-NUM"), ["Nothing"])
        self.assertEqual(self.lines("HOV-PLUS"), ["Nothing"])
        self.assertEqual(eval(self.lines("DEF-NUM")[0]), [])
        self.assertEqual(self.lines("HOV-BADQUAL"), ["Nothing"])
        self.assertEqual(eval(self.lines("DEF-BADQUAL")[0]), [])
if __name__ == "__main__": unittest.main()
