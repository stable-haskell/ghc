#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad for w278-s7b: deterministic hover / goto-definition
spans and incremental CST diagnostics (exact hole spans, sorted and
deduplicated) in LspServer.hs + GreenCst.hs, in-memory only.

Regression: diagnostics pinned holes to the chunk start line (one per
chunk) and workspaceRefreshDiagnostics followed caller order with
duplicates; now GreenCst.moduleDiagnostics gives exact token spans,
sorted/deduped, and LspServer surfaces them deterministically.
Positive (+): exact spans for two holes on one continuation line and an
unbalanced stub; sorted single-file definition ranges; hover at a use
site; incremental-edit diagnostics equal a fresh chunk.
Negative (-): invalid/unknown hover and definition positions fail
closed; clean modules diagnose nothing; a clamped corrupt edit span
still commutes with a fresh chunk; no subprocess tokens in owned code.
"""
from __future__ import annotations
import os, re, shutil, subprocess, tempfile, unittest
from pathlib import Path
ROOT = Path(__file__).resolve().parents[2]
LSP = ROOT / "native-hs/ghcd/LspServer.hs"
CST = ROOT / "native-hs/ghcd/GreenCst.hs"
FLAGS = ["-Wall", "-Werror", "-Wcompat", "-Wincomplete-uni-patterns",
         "-Wincomplete-record-updates", "-Widentities",
         "-Wredundant-constraints", "-Wmissing-export-lists"]
PROBE = r'''
module Main (main) where
import GreenCst
import IncrementalChecker (Decl(..), SigStatus(..))
import LspServer
main :: IO ()
main = do
  let mkD n s b = Decl n s SigComplete True b Nothing [] False False False
      srcA = unlines ["module M where","","foo :: Int -> Int","foo x =",
        "  _ + _","bar :: Int","bar = foo 1","baz = bar","broken = [1,"]
      ds = [mkD "foo" (Just "Int -> Int") "x", mkD "bar" (Just "Int") "foo 1",
            mkD "baz" Nothing "bar"]
      cs = [("bar","foo"),("baz","bar")]
      fmt (s,m) = show (spStartLine s,spStartCol s,spEndLine s,spEndCol s,m)
      doc = chunkModule [] srcA
      srv = newServer srcA [] ds cs []
      ws = workspaceAddFile emptyWorkspace 1 srcA [] ds cs []
      ws2 = workspaceAddFile ws 2 "module N where\n\nholey = _\n" []
              [mkD "holey" (Just "Int") "_"] [] []
      clean = unlines (take 3 (docLines doc) ++ ["foo x = 1","bar = foo 1"])
      cdoc = chunkModule [] clean
      (idoc,_s) = applyEdit cdoc 4 5 ["foo x =","  _ + _"]
      (xdoc,_t) = applyEdit cdoc 99 1 ["z = _"]
  mapM_ (\d -> putStrLn ("DIAG=" ++ fmt d)) (moduleDiagnostics doc)
  mapM_ (\d -> putStrLn ("SDIAG=" ++ show d)) (serverDiagnostics srv)
  putStrLn ("CLEAN=" ++ show (moduleDiagnostics cdoc))
  putStrLn ("INCR=" ++ show (moduleDiagnostics idoc
    == moduleDiagnostics (chunkModule [] (unlines (docLines idoc)))))
  putStrLn ("CLAMP=" ++ show (moduleDiagnostics xdoc
    == moduleDiagnostics (chunkModule [] (unlines (docLines xdoc)))))
  putStrLn ("SDEF=" ++ show (singleDefinitionRanges srv 1 7 6))
  putStrLn ("WDEF=" ++ show (workspaceDefinition ws 1 7 6))
  putStrLn ("HOVER=" ++ show (workspaceHover ws 1 7 6))
  putStrLn ("HOVNEG=" ++ show (workspaceHover ws 1 0 6)
    ++ show (workspaceHover ws 1 7 (-1)) ++ show (workspaceHover ws 9 7 6))
  putStrLn ("DEFNEG=" ++ show (singleDefinitionRanges srv 1 0 6)
    ++ show (singleDefinitionRanges srv 9 7 6)
    ++ show (workspaceDefinitionRangesAt ws 9 7 6))
  putStrLn ("RDIAG=" ++ show (workspaceRefreshDiagnostics ws2 [2,1,2]))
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
        cls.tmp = tempfile.TemporaryDirectory(prefix="w278-")
        t = Path(cls.tmp.name); (t / "Probe.hs").write_text(PROBE)
        p = subprocess.run([ghc_bin(), "-O1", *FLAGS, "-i" + str(ROOT / "native-hs/ghcd"),
                            str(t / "Probe.hs"), "-outputdir", str(t / "o"),
                            "-o", str(t / "probe"), "--make"],
                           capture_output=True, timeout=600, cwd=str(t))
        cls.rc, cls.err, cls.bin = p.returncode, p.stderr.decode(), t / "probe"
        cls.out = ""
        if p.returncode == 0:
            r = subprocess.run([str(cls.bin)], capture_output=True, timeout=60,
                               env={**os.environ, "PATH": "/nonexistent-w278"})
            cls.out = r.stdout.decode(); cls.rc2 = r.returncode
    @classmethod
    def tearDownClass(cls): cls.tmp.cleanup()
    def lines(self, k): return [x[len(k) + 1:] for x in self.out.splitlines() if x.startswith(k + "=")]
class TestW278(Probe):
    def test_regression_strict_build_clean(self):
        self.assertEqual((self.rc, self.err, self.rc2), (0, "", 0), self.err[-3000:])
    def test_regression_exports_and_note(self):
        cst = CST.read_text(); lsp = LSP.read_text()
        for n in ("moduleDiagnostics", "spanOfTok"):
            self.assertIn(n, cst.split(") where")[0]); self.assertIn(n, cst)
        self.assertIn("Note [Deterministic CST diagnostics]", cst)
        self.assertIn("moduleDiagnostics", lsp)
    def test_plus_exact_hole_and_stub_spans(self):
        d = self.lines("DIAG")
        self.assertEqual(len(d), 3, d)
        self.assertTrue(d[0].startswith("(5,2,5,3,"), d)   # first hole token
        self.assertTrue(d[1].startswith("(5,6,5,7,"), d)   # second hole token
        self.assertTrue(d[2].startswith("(9,0,9,12,"), d)  # stub covers chunk toks
        self.assertIn("hole:", d[0]); self.assertIn("error:", d[2])
        self.assertEqual(d, sorted(d))                     # deterministic order
    def test_plus_server_diagnostics_use_exact_lines(self):
        sd = self.lines("SDIAG")
        self.assertEqual(len(sd), 3, sd)
        self.assertTrue(sd[0].startswith("(5,"), sd)       # not chunk line 4
        self.assertTrue(sd[2].startswith("(9,"), sd)
    def test_plus_incremental_diag_equals_fresh(self):
        self.assertEqual(self.lines("INCR"), ["True"])
        self.assertEqual(self.lines("CLEAN"), ["[]"])
    def test_plus_sorted_definition_ranges(self):
        self.assertEqual(self.lines("SDEF"), ["[(3,0,3,1000),(4,0,5,1000)]"])
        w = self.lines("WDEF")[0]
        self.assertEqual(eval(w), sorted(eval(w)))
        self.assertEqual(eval(w), [(1, 3, 0), (1, 4, 0)])
    def test_plus_hover_at_use_site(self):
        h = self.lines("HOVER")[0]
        self.assertNotEqual(h, "Nothing"); self.assertIn("Int -> Int", h)
    def test_plus_refresh_diagnostics_sorted_dedup_files(self):
        r = eval(self.lines("RDIAG")[0])
        files = [f for f, _l, _m in r]
        self.assertEqual(files, sorted(files))             # FileId order
        self.assertEqual(files.count(2), 1, r)             # dup file collapsed
        self.assertEqual(len(r), 4, r)
    def test_minus_invalid_positions_fail_closed(self):
        self.assertEqual(self.lines("HOVNEG")[0], "NothingNothingNothing")
        self.assertEqual(self.lines("DEFNEG")[0], "[][][]")
    def test_minus_clamped_edit_still_commutes(self):
        self.assertEqual(self.lines("CLAMP"), ["True"])
    def test_minus_no_subprocess_tokens(self):
        for pth in (LSP, CST):
            code = "\n".join(x for x in pth.read_text().splitlines()
                             if not x.lstrip().startswith("--"))
            for tok in (r"System\.Process", r"createProcess", r"rawSystem",
                        r"callProcess", r"readProcess"):
                self.assertIsNone(re.search(tok, code), (pth, tok))
if __name__ == "__main__":
    unittest.main()
