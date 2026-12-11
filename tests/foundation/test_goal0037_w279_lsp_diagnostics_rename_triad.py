#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad w279-s7b: safe incremental rename across 2+ buffers + diagnostics invalidation.
Regression: rename was plan-only; workspaceRenameApply now atomically pre-validates sites, rewrites buffers+metadata, invalidates defining-module cone, refreshes dirty diagnostics.
(+): foo->wibble spans A+B, dirty=[1,2,3], definition resolves, C hole refreshed, whole-word boundaries respected.
(-): collision/reserved/operator/qualified/unknown/bad-position/dead/boot refusals fail closed; unknown module plans nothing.
"""
from __future__ import annotations
import os, re, shutil, subprocess, tempfile, unittest
from pathlib import Path
ROOT = Path(__file__).resolve().parents[2]
LSP = ROOT / "native-hs/ghcd/LspServer.hs"
CHK = ROOT / "native-hs/ghcd/IncrementalChecker.hs"
FLAGS = ["-Wall", "-Werror", "-Wcompat", "-Wincomplete-uni-patterns",
         "-Wincomplete-record-updates", "-Widentities",
         "-Wredundant-constraints", "-Wmissing-export-lists"]
PROBE = r'''
module Main (main) where
import IncrementalChecker (Decl(..), SigStatus(..), buildModGraph,
  planRenameInvalidation, renameDecls, renameWord)
import LspServer
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
main :: IO ()
main = do
  let mkD n s b = Decl n s SigComplete True b Nothing [] False False False
      srcA = unlines ["module A where","","foo :: Int -> Int",
        "foo x = x + 1","bar :: Int","bar = foo 1"]
      srcB = unlines ["module B where","import A","","baz :: Int",
        "baz = foo 2"]
      srcC = unlines ["module C where","import B","","qux :: Int",
        "qux = baz _"]
      dsA = [mkD "foo" (Just "Int -> Int") "x + 1", mkD "bar" (Just "Int") "foo 1"]
      dsB = [mkD "baz" (Just "Int") "foo 2"]
      dsC = [mkD "qux" (Just "Int") "baz _"]
      ws0 = workspaceAddFile emptyWorkspace 1 srcA [] dsA [("bar","foo")] []
      ws = workspaceAddFile ws0 2 srcB [] dsB [("baz","foo")] []
      ws3 = workspaceAddFile ws 3 srcC [] dsC [("qux","baz")] []
      srcOf w g = case Map.lookup g (wsSpecs w) of
        Just sp -> specSrc sp; Nothing -> "<none>"
      codeOf r = either renameRefusalCode (const "OK") r
  case workspaceRenameApply ws3 1 4 0 "wibble" of
    Left r -> putStrLn ("APPLY=Left " ++ renameRefusalCode r)
    Right o -> do
      let w = roWorkspace o
      putStrLn ("SITES=" ++ show (roSites o))
      putStrLn ("DIRTY=" ++ show (roDirtyFiles o))
      putStrLn ("DIAGS=" ++ show (roDiagnostics o))
      putStrLn ("DEF=" ++ show (workspaceDefinition w 2 5 6))
      putStrLn ("SRC1=" ++ show (lines (srcOf w 1) !! 5))
      putStrLn ("SRC2=" ++ show (lines (srcOf w 2) !! 4))
      putStrLn ("SRC3=" ++ show (lines (srcOf w 3) !! 4))
  mapM_ (\(lbl, r) -> putStrLn (lbl ++ "=" ++ codeOf r))
    [ ("COLL", workspaceRenameApply ws3 1 4 0 "bar")
    , ("RESV", workspaceRenameApply ws3 1 4 0 "case")
    , ("OPER", workspaceRenameApply ws3 1 4 0 "+")
    , ("QUAL", workspaceRenameApply ws3 1 4 0 "Q.wibble")
    , ("UNKN", workspaceRenameApply ws3 9 4 0 "wibble")
    , ("BADP", workspaceRenameApply ws3 1 0 0 "wibble")
    , ("DEAD", workspaceRenameApply ws3 1 1 0 "wibble") ]
  putStrLn ("BOOT=" ++ codeOf
    (workspaceRenameApplyIn (Set.singleton "A") ws3 1 4 0 "wibble"))
  let g3 = buildModGraph [("A",[]),("B",["A"]),("C",["B"])]
  putStrLn ("GRAPH=" ++ show (planRenameInvalidation g3 "A" ["B"]))
  putStrLn ("GRAPHUNK=" ++ show (planRenameInvalidation g3 "Z" ["A"]))
  putStrLn ("WORD=" ++ renameWord "foo" "wibble" "foo foobar foo1 foo x=foo")
  putStrLn ("DECLS=" ++ show (map declName (renameDecls "foo" "wibble" dsA))
    ++ show (map declBody (renameDecls "foo" "wibble" dsA)))
'''
def ghc_bin():
    p = os.environ.get("PINNED_GHC")
    if p and Path(p).exists(): return p
    h = Path.home() / ".ghcup/bin/ghc"
    if h.exists(): return str(h)
    w = shutil.which("ghc")
    if w is None: raise unittest.SkipTest("no GHC on PATH")
    return w
class Probe(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        cls.tmp = tempfile.TemporaryDirectory(prefix="w279-")
        t = Path(cls.tmp.name); (t / "Probe.hs").write_text(PROBE)
        p = subprocess.run([ghc_bin(), "-O1", *FLAGS, "-i" + str(ROOT / "native-hs/ghcd"),
                            str(t / "Probe.hs"), "-outputdir", str(t / "o"),
                            "-o", str(t / "probe"), "--make"],
                           capture_output=True, timeout=600, cwd=str(t))
        cls.rc, cls.err, cls.bin = p.returncode, p.stderr.decode(), t / "probe"
        cls.out = ""
        if p.returncode == 0:
            r = subprocess.run([str(cls.bin)], capture_output=True, timeout=60,
                               env={**os.environ, "PATH": "/nonexistent-w279"})
            cls.out = r.stdout.decode(); cls.rc2 = r.returncode
    @classmethod
    def tearDownClass(cls): cls.tmp.cleanup()
    def lines(self, k): return [x[len(k) + 1:] for x in self.out.splitlines() if x.startswith(k + "=")]
class TestW279(Probe):
    def test_regression_strict_build_clean(self):
        self.assertEqual((self.rc, self.err, self.rc2), (0, "", 0), self.err[-3000:])
    def test_regression_exports_and_note(self):
        chk = CHK.read_text().split(") where")[0]; lsp = LSP.read_text()
        for n in ("planRenameInvalidation", "renameDecls", "renameCallPairs", "renameWord"):
            self.assertIn(n, chk)
        for n in ("planRenameInvalidation", "renameDecls", "renameCallPairs"):
            self.assertIn(n, lsp)
        for n in ("workspaceRenameApply", "RenameOutcome"):
            self.assertIn(n, lsp.split(") where")[0])
        self.assertIn("Note [Safe rename invalidation]", CHK.read_text())
        self.assertIn("Note [Safe incremental rename apply]", lsp)
    def test_plus_sites_span_two_buffers(self):
        self.assertEqual(eval(self.lines("SITES")[0]),
                         [(1, 3, 0), (1, 4, 0), (1, 6, 6), (2, 5, 6)])
    def test_plus_dirty_is_transitive_cone(self):
        self.assertEqual(eval(self.lines("DIRTY")[0]), [1, 2, 3])
        self.assertEqual(eval(self.lines("GRAPH")[0]), ["A", "B", "C"])
    def test_plus_buffers_rewritten_and_def_resolves(self):
        self.assertIn("wibble", self.lines("SRC1")[0])
        self.assertNotIn("foo", self.lines("SRC1")[0])
        self.assertIn("wibble 2", self.lines("SRC2")[0])
        self.assertIn("baz", self.lines("SRC3")[0])  # untouched name
        self.assertEqual(eval(self.lines("DEF")[0]), [(1, 3, 0), (1, 4, 0)])
    def test_plus_refreshed_diag_covers_dirty_cone(self):
        d = eval(self.lines("DIAGS")[0])
        self.assertTrue(any(f == 3 for f, _l, _m in d), d)  # C hole refreshed
        self.assertTrue(all(f in (1, 2, 3) for f, _l, _m in d), d)
    def test_plus_whole_word_and_decl_metadata(self):
        self.assertEqual(self.lines("WORD")[0], "wibble foobar foo1 wibble x=wibble")
        self.assertTrue(self.lines("DECLS")[0].startswith('["wibble","bar"]["x + 1","wibble 1"]'))
    def test_minus_refusals_fail_closed(self):
        want = {"COLL": "rename-collision", "RESV": "rename-reserved-name",
                "OPER": "rename-reserved-name", "QUAL": "rename-foreign-symbol",
                "UNKN": "rename-unknown-file", "BADP": "rename-bad-position",
                "DEAD": "rename-no-symbol", "BOOT": "rename-boot-symbol"}
        for k, v in want.items(): self.assertEqual(self.lines(k), [v], k)
    def test_minus_unknown_module_plans_nothing(self):
        self.assertEqual(eval(self.lines("GRAPHUNK")[0]), [])
    def test_minus_no_subprocess_tokens(self):
        for pth in (LSP, CHK):
            code = "\n".join(x for x in pth.read_text().splitlines()
                             if not x.lstrip().startswith("--"))
            for tok in (r"System\.Process", r"createProcess", r"rawSystem",
                        r"callProcess", r"readProcess"):
                self.assertIsNone(re.search(tok, code), (pth, tok))
if __name__ == "__main__":
    unittest.main()
