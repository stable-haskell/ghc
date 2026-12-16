#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Wave 310 slot 02: PkgCas meta duplicate-field refusal (INV-COMP-008/003).
Regression: first-wins meta lookup accepted a duplicated compiler line at
load and let GC classify (and prune) a current entry as stale when a forged
duplicate line came first. Positive: store/load roundtrip, epoch miss, GC
keeps current and prunes stale, four-target bundle roundtrip. Negative:
duplicate bmstg/target lines, truncated meta, newline unit id refuse."""
from __future__ import annotations
import os, shutil, subprocess, sys, tempfile, unittest
from pathlib import Path
sys.path.insert(0, str(Path(__file__).resolve().parent))
from _jvm_test_cache import find_banned_git_log_s
ROOT = Path(__file__).resolve().parents[2]; BUILD = ROOT / ".build/w310-pkgcas"
HARNESS = r"""
module Main (main) where
import qualified Data.ByteString as B
import Data.Char (isAlphaNum)
import Data.List (isInfixOf)
import PkgCasFormat
import PkgCasHash (sha256)
import PkgCasWriter
import System.Directory (createDirectoryIfMissing, doesFileExist)
import System.FilePath ((</>))
mkH = sha256 . utf8Encode
bmstgB = utf8Encode "BMSTG\3\0\0payload-w310"
zeros64 = replicate 64 '0'
fp1 = mkCasFingerprint "ghc-9.14" "rts-1" "jvm"
fp2 = mkCasFingerprint "ghc-9.15" "rts-1" "jvm"
unitOf fp uid = PkgCasUnit { puUnitId = uid, puWireHash = cfCompiler fp
  , puCallHash = cfCodegen fp, puRtsHash = cfRts fp, puIfaceHash = mkH "BMSTG\3\0\0payload-w310"
  , puBackend = 1, puBits = 8, puPurity = 1, puPureProfile = False, puIndefinite = False
  , puModules = [ModuleSpec "p" "Alpha" 1 0 0]
  , puSccs = [SccSpec "p" "Alpha" "entry" NsValue KindValue 1 False 2 2 0 1 0 0 [] [] 0 []
      (utf8Encode "type:entry") (utf8Encode "bcore:entry") (mkH "sem:entry") (mkH "mstg:entry") Nothing]
  , puReexports = [], puCoh = [], puFixities = []
  , puCodes = [CodeSpec (mkH "mstg:atom0") 5 (mkH "epoch:0") (B.pack [0 .. 63]) B.empty [RelocSpec 8 1 0 0]]
  , puHeaders = [], puLibs = [], puHoles = [] }
isL (Left _) = True; isL (Right _) = False
msgL (Left m) = m; msgL (Right _) = "accepted"
src1 = utf8Encode "src-a"; src2 = utf8Encode "src-b"; hiB = utf8Encode "hi-w310"
readStrict p = do bs <- B.readFile p; case utf8Decode bs of { Right t -> pure t; Left e -> error (show e) }
main = do
  createDirectoryIfMissing True "cas"
  ra <- storeCasModule "cas" fp1 "unit-a" src1 [] bmstgB hiB (unitOf fp1 "unit-a")
  rb <- storeCasModule "cas" fp2 "unit-b" src2 [] bmstgB hiB (unitOf fp2 "unit-b")
  case (ra, rb) of
    (Right ka, Right kb) -> do
      let metaA = "cas" </> csrKeyHex ka ++ ".meta"
      loaded <- loadCasModule "cas" fp1 "unit-a" src1 []
      miss <- loadCasModule "cas" fp1 "unit-b" src2 []
      putStrLn ("POS-STORELOAD " ++ show (either (const False) (\c -> clBmstg c == bmstgB) loaded))
      putStrLn ("POS-EPOCH-MISS " ++ show ("cas-miss" `isInfixOf` msgL miss))
      orig <- readStrict metaA
      writeFile metaA (orig ++ "compiler " ++ zeros64 ++ "\n")
      dupLoad <- loadCasModule "cas" fp1 "unit-a" src1 []
      putStrLn ("REG-DUP-COMPILER " ++ show (isL dupLoad && "cas-refuse" `isInfixOf` msgL dupLoad))
      writeFile metaA orig
      gc1 <- gcCasStore "cas" fp1 10 100
      putStrLn ("POS-GC " ++ show (either (const False)
        (\r -> csrKeyHex ka `elem` cgrKept r && csrKeyHex kb `elem` cgrPruned r) gc1))
      writeFile metaA ("compiler " ++ zeros64 ++ "\n" ++ orig)
      gc2 <- gcCasStore "cas" fp1 10 100
      alive <- doesFileExist metaA
      putStrLn ("REG-GC-DUP " ++ show (alive && either (const False)
        (\r -> csrKeyHex ka `elem` cgrRefused r) gc2))
      writeFile metaA (unlines [l | l <- lines orig, takeWhile isAlphaNum l /= "compiler"])
      truncLoad <- loadCasModule "cas" fp1 "unit-a" src1 []
      putStrLn ("NEG-TRUNC-META " ++ show (isL truncLoad))
      writeFile metaA orig
      nl <- storeCasModule "cas" fp1 "bad\nunit" src1 [] bmstgB hiB (unitOf fp1 "bad-unit")
      putStrLn ("NEG-NEWLINE-UNIT " ++ show (isL nl))
      let arts = [(t, utf8Encode ("art-" ++ t)) | t <- casFourTargets]
      bk <- storeCasBundle "cas" fp1 "unit-a" src1 [] arts
      case bk of
        Left e -> putStrLn ("POS-BUNDLE False -- " ++ e)
        Right bhex -> do
          bl <- loadCasBundle "cas" fp1 "unit-a" src1 []
          putStrLn ("POS-BUNDLE " ++ show (not (isL bl)))
          let bmeta = "cas" </> bhex ++ ".bundle.meta"
          borig <- readStrict bmeta
          writeFile bmeta (borig ++ "target jvm " ++ zeros64 ++ "\n")
          bdup <- loadCasBundle "cas" fp1 "unit-a" src1 []
          putStrLn ("REG-BUNDLE-DUP " ++ show (isL bdup))
          writeFile bmeta borig
    _ -> do
      putStrLn "POS-STORELOAD False"; putStrLn "POS-EPOCH-MISS False"
      putStrLn "REG-DUP-COMPILER False"; putStrLn "POS-GC False"
      putStrLn "REG-GC-DUP False"; putStrLn "NEG-TRUNC-META False"
      putStrLn "NEG-NEWLINE-UNIT False"; putStrLn "POS-BUNDLE False"
      putStrLn "REG-BUNDLE-DUP False"
"""
def clean_env():
    return {k: v for k, v in os.environ.items() if k != "GHCRTS"}
class W310PkgCasTriad(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        cls.tmp = Path(tempfile.mkdtemp(prefix="w310-pkgcas-")); ghc = shutil.which("ghc"); assert ghc
        (cls.tmp / "Harness.hs").write_text(HARNESS, encoding="utf-8"); BUILD.mkdir(parents=True, exist_ok=True)
        pkgs = sum((["-package", x] for x in ("base", "bytestring", "containers", "directory", "filepath", "unix")), [])
        r = subprocess.run([ghc, "--make", "-O1", "-Wall", "-Werror", "-Wno-missing-signatures", "-hide-all-packages", *pkgs,
                            f"-i{ROOT}/native-hs/mstg", "-main-is", "Main", str(cls.tmp / "Harness.hs"),
                            "-outputdir", str(BUILD / "obj"), "-o", str(BUILD / "harness")],
                           capture_output=True, text=True, timeout=900, env=clean_env())
        assert r.returncode == 0, (r.stdout + r.stderr)[-3000:]
        r = subprocess.run([str(BUILD / "harness")], capture_output=True, text=True, timeout=300, cwd=cls.tmp, env=clean_env())
        assert r.returncode == 0, r.stderr; cls.log = r.stdout
    def test_regression_duplicate_meta_fields_refused(self):
        for line in ("REG-DUP-COMPILER True", "REG-GC-DUP True", "REG-BUNDLE-DUP True"):
            self.assertIn(line, self.log)
    def test_positive_store_load_gc_bundle(self):
        for line in ("POS-STORELOAD True", "POS-EPOCH-MISS True", "POS-GC True", "POS-BUNDLE True"):
            self.assertIn(line, self.log)
    def test_negative_truncated_and_newline(self):
        for line in ("NEG-TRUNC-META True", "NEG-NEWLINE-UNIT True"):
            self.assertIn(line, self.log)
        self.assertEqual(find_banned_git_log_s([Path(__file__)]), [])
if __name__ == "__main__":
    unittest.main()
