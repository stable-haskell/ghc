#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Goal 0037 w277: LSP edit-sequence commutation (INV-QUAL-003).

Folds ``applyEdit`` over 40-step sequences on real ``.hs`` files; after
each step the chunk projection ``(key, tokText, entry, exit, hash)`` and
render must equal fresh ``chunkModule`` of the clamped splice
(``applyEdits == freshParse``, 0 panics). Same probe drives LSP
``incrementalEdit`` and checker ``applyBodyEdit`` sequences vs fresh
rebuilds. Triad: regression = multi-step fold (single edits existed);
positive (+) = real-file, LSP, checker sequences; negative (-) =
0/gigaline spans commute via ``clampEditSpan``, bad-range/unknown-file
LSP edits refuse ``-32602`` unchanged, unknown checker decls no-op.
Cabal leg stages temp copies (cabal-version first; ghcd-lsp gains its
missing library other-modules) as in-tree ``.cabal`` files are outside
this slice and predate cabal 3.17's parser.
"""
from __future__ import annotations
import os, shutil, subprocess, tempfile, unittest
from pathlib import Path
ROOT = Path(__file__).resolve().parents[2]; GHCD = ROOT / "native-hs" / "ghcd"
REAL = ["GreenCst.hs", "LspServer.hs", "IncrementalChecker.hs", "GhcdLspCheck.hs"]
STRICT = ["-O1", "-Wall", "-Werror", "-Wcompat", "-Wincomplete-uni-patterns", "-Wincomplete-record-updates", "-Widentities", "-Wredundant-constraints", "-Wmissing-export-lists"]
PROBE = r'''
module Main (main) where
import Control.Exception (SomeException, evaluate, try)
import Data.List (isInfixOf)
import Data.Word (Word32, Word64)
import GreenCst
import IncrementalChecker
import LspServer
import System.Environment (getArgs)
import System.Exit (exitFailure)
type Proj = [(String, [String], Checkpoint, Checkpoint, Word64)]
proj :: ModuleDoc -> Proj
proj d = [(chunkKey c, map tokText (chunkToks c), chunkEntry c, chunkExit c, chunkHash c) | c <- docChunks d]
payloads :: [[String]]
payloads = [["x = x + 1"], ["-- c {- n -} t"], ["{- b", "mid -}", "y = 2"], ["s = \"g \\", "  c\""], ["", "z = [q|qq|]"], ["{-# INLINE x #-}", "w = x"]]
splice :: [String] -> Int -> Int -> [String] -> [String]
splice ls sl el pay = let (a, b) = clampEditSpan (length ls) sl el in take (a - 1) ls ++ pay ++ drop (b - 1) ls
seqCheck :: String -> Bool
seqCheck src = go (chunkModule [] src) (lines src) 40 12345
  where
    go :: ModuleDoc -> [String] -> Int -> Word32 -> Bool
    go _ _ 0 _ = True
    go doc ls n sd =
      let s1 = sd * 1664525 + 1013904223; s2 = s1 * 1664525 + 1013904223; s3 = s2 * 1664525 + 1013904223
          sl0 = 1 + fromIntegral ((s1 `div` 65536) `mod` fromIntegral (max 1 (length ls)))
          el0 = sl0 + fromIntegral ((s2 `div` 65536) `mod` 3)
          (sl, el) = if n `mod` 9 == 8 then (0, 99999) else (sl0, el0)
          pay = payloads !! fromIntegral ((s3 `div` 65536) `mod` 6)
          (doc2, _st) = applyEdit doc sl el pay
          fresh = chunkModule [] (unlines (splice ls sl el pay))
      in proj doc2 == proj fresh && renderGreenCst doc2 == renderGreenCst fresh && go doc2 (splice ls sl el pay) (n - 1) s3
mkD :: String -> String -> Decl
mkD n b = Decl n (Just "Int") SigComplete True b Nothing [] False False False
fixSrc :: String
fixSrc = unlines ["module M where", "", "foo :: Int -> Int", "foo x = x + 1", "", "bar :: Int", "bar = foo 41", "", "baz = foo bar", ""]
decls0 :: [Decl]
decls0 = [mkD "foo" "x + 1", mkD "bar" "foo 41", mkD "baz" "foo bar"]
calls0 :: [(String, String)]
calls0 = [("bar", "foo"), ("baz", "foo"), ("baz", "bar")]
fixs0 :: [(String, (Int, Assoc))]
fixs0 = [("+", (6, AssocL))]
lspMsg :: Int -> Int -> Int -> String -> String
lspMsg f sl el txt = "{\"jsonrpc\":\"2.0\",\"id\":1,\"method\":\"textDocument/incrementalEdit\",\"params\":{\"file\":" ++ show f ++ ",\"startLine\":" ++ show sl ++ ",\"endLine\":" ++ show el ++ ",\"startCol\":0,\"endCol\":0,\"text\":\"" ++ txt ++ "\"}}"
lspLeg :: Bool
lspLeg = seqOk && negOk
  where
    srv0 = newServer fixSrc [] decls0 calls0 fixs0
    edits = [(4, 5, "foo x = x + 2"), (4, 5, "foo x = x + 3"), (7, 8, "bar = foo 42"), (3, 3, "-- sig"), (9, 10, "baz = foo bar + 1")]
    goL :: ServerState -> [String] -> [(Int, Int, String)] -> Bool
    goL _ _ [] = True
    goL srv cur ((sl, el, txt) : rest) =
      let (srv', rsps) = handleJson srv (lspMsg 1 sl el txt); fresh = chunkModule [] (unlines (splice cur sl el (lines txt)))
      in proj (srvDoc srv') == proj fresh && any ("\"applied\":true" `isInfixOf`) rsps && goL srv' (splice cur sl el (lines txt)) rest
    seqOk = goL srv0 (lines fixSrc) edits
    refuse msg = let (s', rs) = handleJson srv0 msg in any ("-32602" `isInfixOf`) rs && proj (srvDoc s') == proj (srvDoc srv0)
    negOk = refuse (lspMsg 1 5 4 "x") && refuse (lspMsg 99 1 2 "x")
chkLeg :: Bool
chkLeg = seqOk && commentOk && unknownOk
  where
    names = ["foo", "bar", "baz"]; w0 = buildWorld decls0 calls0 fixs0
    seqE = [("foo", "x + 2"), ("bar", "foo 42"), ("foo", "x + 3"), ("baz", "foo bar + 1"), ("foo", "x + 1")]
    goW :: World -> [Decl] -> [(String, String)] -> Bool
    goW _ _ [] = True
    goW w ds ((nm, bd) : rest) =
      let (w', _e) = applyBodyEdit w nm bd; ds' = [if declName d == nm then d { declBody = bd } else d | d <- ds]; fw = buildWorld ds' calls0 fixs0
      in all (\n -> hsSigOf w' n == hsSigOf fw n && hsSemOf w' n == hsSemOf fw n) names && goW w' ds' rest
    seqOk = goW w0 decls0 seqE
    (wc, ec) = applyCommentEdit w0 "foo" "x + 1 -- hi"
    commentOk = eeSemEqual ec && hsSemOf wc "foo" == hsSemOf w0 "foo"
    (wu, _eu) = applyBodyEdit w0 "ghost" "x"
    unknownOk = all (\n -> hsSigOf wu n == hsSigOf w0 n && hsSemOf wu n == hsSemOf w0 n) names
main :: IO ()
main = do
  files <- getArgs; srcs <- mapM readFile files
  r <- try (evaluate (all seqCheck srcs && lspLeg && chkLeg)) :: IO (Either SomeException Bool)
  case r of
    Left e -> print ("PANICS 1 " ++ show e) >> exitFailure
    Right ok -> putStrLn ("SEQ-OK " ++ show ok ++ " files=" ++ show (length srcs) ++ " LSP-OK " ++ show lspLeg ++ " CHK-OK " ++ show chkLeg ++ " PANICS 0") >> if ok then pure () else exitFailure
'''
def _run(cmd, cwd, timeout=900):
    return subprocess.run(cmd, cwd=cwd, capture_output=True, text=True, timeout=timeout, env=dict(os.environ, CABAL_JOBS="2", GHC_NUM_THREADS="2"))
class Triad(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        cls.ghc, cls.cabal = shutil.which("ghc"), shutil.which("cabal")
        if not cls.ghc or not cls.cabal: raise unittest.SkipTest("pinned ghc/cabal not on PATH")
        cls.tmp = Path(tempfile.mkdtemp(prefix="w277-lsp-", dir="/tmp")); cls.out = ""
        for pkg in ("ghcd-cst", "ghcd-lsp"):
            d = cls.tmp / pkg; d.mkdir()
            for f in GHCD.glob("*.hs"): (d / f.name).symlink_to(f.resolve())
            (d / "GHC").symlink_to((GHCD / "GHC").resolve(), target_is_directory=True)
            lines = (GHCD / f"{pkg}.cabal").read_text().splitlines()
            text = "\n".join([x for x in lines if x.startswith("cabal-version:")] + [x for x in lines if not x.startswith("cabal-version:")]) + "\n"
            if pkg == "ghcd-lsp": text = text.replace("    , LspServer\n", "    , LspServer\n  other-modules:\n      GreenCst\n    , GhcdSlice9\n", 1)
            (d / f"{pkg}.cabal").write_text(text)
            r = _run([cls.cabal, "build", f"--builddir={cls.tmp}/dist-{pkg}", f"lib:{pkg}"], cwd=d)
            assert r.returncode == 0, f"cabal {pkg}:\n{r.stdout}\n{r.stderr}"
        src = cls.tmp / "Probe.hs"; src.write_text(PROBE)
        r = _run([cls.ghc] + STRICT + [f"-i{GHCD}", f"-outputdir={cls.tmp}/obj", "-o", str(cls.tmp / "probe"), str(src)], cwd=cls.tmp)
        assert r.returncode == 0, f"ghc probe:\n{r.stdout}\n{r.stderr}"
        r = _run([str(cls.tmp / "probe")] + [str(GHCD / f) for f in REAL], cwd=ROOT, timeout=600)
        cls.out = r.stdout + r.stderr; assert r.returncode == 0, cls.out
    @classmethod
    def tearDownClass(cls): shutil.rmtree(cls.tmp, ignore_errors=True)
    def test_cabal_wall_werror_build(self):
        self.assertTrue((self.tmp / "dist-ghcd-cst").exists() and (self.tmp / "dist-ghcd-lsp").exists())
    def test_regression_sequence_commutation(self): self.assertIn("SEQ-OK True", self.out); self.assertIn("files=4", self.out)
    def test_positive_lsp_and_checker_sequences(self): self.assertIn("LSP-OK True", self.out); self.assertIn("CHK-OK True", self.out)
    def test_negative_refusals_and_zero_panics(self): self.assertIn("PANICS 0", self.out); self.assertNotIn("PANICS 1", self.out)
if __name__ == "__main__": unittest.main()
