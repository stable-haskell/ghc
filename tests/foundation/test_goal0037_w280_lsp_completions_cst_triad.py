#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad for w280-s7b: deterministic completion and
type-signature hover lookups from GreenCst + IncrementalChecker in
LspServer.hs, zero subprocess spawns.
Regression: a source-only server (no caller Decl metadata) completed
nothing and hovered null; now GreenCst chunk binders/signatures feed
the same lookups deterministically (sorted, checker sig wins).
Positive (+): CST binders/signatures, token-at-position, sorted
completions with signature detail, hover at def/use sites, LSP JSON.
Negative (-): non-binder tokens, invalid positions, unknown prefixes
fail closed; no subprocess tokens in owned code.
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
      src = unlines ["module M where","","foo :: Int -> Int",
        "foo x = x + 1","bar = foo 1","baz :: String","baz = \"hi\""]
      doc = chunkModule [] src
      srv0 = newServer src [] [] [] []
      srvD = newServer src [] [mkD "foo" (Just "Bool") "x"] [] []
      compReq = "{\"jsonrpc\":\"2.0\",\"id\":2,\"method\":"
        ++ "\"textDocument/completion\",\"params\":{\"prefix\":\"ba\"}}"
      hovReq = "{\"jsonrpc\":\"2.0\",\"id\":3,\"method\":"
        ++ "\"textDocument/hover\",\"params\":{\"file\":1,\"line\":5,\"col\":6}}"
      (_s1, compOut) = handleJson srv0 compReq
      (_s2, hovOut) = handleJson srv0 hovReq
  mapM_ putStrLn
    [ "BINDERS=" ++ show (chunkBinders doc)
    , "SIGFOO=" ++ show (chunkSignature doc "foo")
    , "SIGBAZ=" ++ show (chunkSignature doc "baz")
    , "SIGBAR=" ++ show (chunkSignature doc "bar")
    , "TOKUSE=" ++ show (chunkTokenAt doc 5 6)
    , "TOKTYPE=" ++ show (chunkTokenAt doc 3 7)
    , "COMPALL=" ++ show (cstCompletionItems srv0 "")
    , "COMPPRE=" ++ show (cstCompletionItems srv0 "ba")
    , "COMPCHECKSIG=" ++ show (cstCompletionItems srvD "")
    , "HOVUSE=" ++ show (cstHoverAt srv0 5 6)
    , "HOVDEF=" ++ show (cstHoverAt srv0 4 0)
    , "HOVBAR=" ++ show (cstHoverAt srv0 5 0)
    , "HOVTYPE=" ++ show (cstHoverAt srv0 3 7)
    , "HOVNEG=" ++ show (cstHoverAt srv0 0 6)
      ++ show (cstHoverAt srv0 5 (-1)) ++ show (cstHoverAt srv0 99 0)
    , "COMPNEG=" ++ show (cstCompletionItems srv0 "zzz")
      ++ show (cstCompletionItems srv0 "Int")
    , "JSONCOMP=" ++ show compOut
    , "JSONHOV=" ++ show hovOut
    ]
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
        cls.tmp = tempfile.TemporaryDirectory(prefix="w280-")
        t = Path(cls.tmp.name); (t / "Probe.hs").write_text(PROBE)
        p = subprocess.run([ghc_bin(), "-O1", *FLAGS, "-i" + str(ROOT / "native-hs/ghcd"),
                            str(t / "Probe.hs"), "-outputdir", str(t / "o"),
                            "-o", str(t / "probe"), "--make"],
                           capture_output=True, timeout=600, cwd=str(t))
        cls.rc, cls.err, cls.bin = p.returncode, p.stderr.decode(), t / "probe"
        cls.out = ""
        if p.returncode == 0:
            r = subprocess.run([str(cls.bin)], capture_output=True, timeout=60,
                               env={**os.environ, "PATH": "/nonexistent-w280"})
            cls.out = r.stdout.decode(); cls.rc2 = r.returncode
    @classmethod
    def tearDownClass(cls): cls.tmp.cleanup()
    def line(self, k):
        v = [x[len(k) + 1:] for x in self.out.splitlines() if x.startswith(k + "=")]
        self.assertEqual(len(v), 1, (k, self.out))
        return v[0]
class TestW280(Probe):
    def test_regression_strict_build_clean(self):
        self.assertEqual((self.rc, self.err, self.rc2), (0, "", 0), self.err[-3000:])
    def test_regression_exports_and_note(self):
        cst = CST.read_text(); lsp = LSP.read_text()
        for n in ("chunkBinders", "chunkSignature", "chunkTokenAt"):
            self.assertIn(n, cst.split(") where")[0])
        for n in ("cstCompletionItems", "cstHoverAt"):
            self.assertIn(n, lsp.split(") where")[0]); self.assertIn(n, lsp)
        self.assertIn("Note [CST completion and hover lookups]", lsp)
        self.assertIn("Note [CST completion and hover lookups]", cst)
    def test_plus_cst_binders_and_signatures(self):
        self.assertEqual(self.line("BINDERS"), '["bar","baz","foo"]')
        self.assertEqual(self.line("SIGFOO"), 'Just "Int -> Int"')
        self.assertEqual(self.line("SIGBAZ"), 'Just "String"')
        self.assertEqual(self.line("SIGBAR"), "Nothing")
    def test_plus_token_at_use_and_type_sites(self):
        self.assertEqual(self.line("TOKUSE"), 'Just "foo"')
        self.assertEqual(self.line("TOKTYPE"), 'Just "Int"')
    def test_plus_source_only_completions_sorted_with_sigs(self):
        self.assertEqual(self.line("COMPALL"),
            '[("bar","inferred"),("baz","String"),("foo","Int -> Int")]')
        self.assertEqual(self.line("COMPPRE"),
            '[("bar","inferred"),("baz","String")]')
    def test_plus_checker_sig_wins_over_cst(self):
        self.assertIn('("foo","Bool")', self.line("COMPCHECKSIG"))
        self.assertIn('("baz","String")', self.line("COMPCHECKSIG"))
    def test_plus_hover_def_use_and_inferred(self):
        self.assertEqual(self.line("HOVUSE"), 'Just "foo :: Int -> Int  [arity 0]"')
        self.assertEqual(self.line("HOVDEF"), 'Just "foo :: Int -> Int  [arity 0]"')
        self.assertEqual(self.line("HOVBAR"), 'Just "bar :: inferred  [arity 0]"')
    def test_plus_lsp_json_completion_and_hover(self):
        comp = self.line("JSONCOMP")
        self.assertIn("bar", comp); self.assertIn("baz", comp)
        self.assertIn("String", comp); self.assertNotIn("additionalTextEdits", comp)
        self.assertIn("Int -> Int", self.line("JSONHOV"))
    def test_minus_type_token_hover_fails_closed(self):
        self.assertEqual(self.line("HOVTYPE"), "Nothing")
    def test_minus_invalid_positions_fail_closed(self):
        self.assertEqual(self.line("HOVNEG"), "NothingNothingNothing")
    def test_minus_unknown_prefixes_complete_nothing(self):
        self.assertEqual(self.line("COMPNEG"), "[][]")
    def test_minus_no_subprocess_tokens(self):
        for pth in (LSP, CST):
            code = "\n".join(x for x in pth.read_text().splitlines()
                             if not x.lstrip().startswith("--"))
            for tok in (r"System\.Process", r"createProcess", r"rawSystem",
                        r"callProcess", r"readProcess"):
                self.assertIsNone(re.search(tok, code), (pth, tok))
if __name__ == "__main__":
    unittest.main()
