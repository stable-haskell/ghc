#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Goal 0037 w284-s8b: CoreSem alpha/epoch/disk hardening triad.
Regression: GADT existential renames changed H_adt (existentials were
unbound, encoded by name); unicode StrTyLit truncated mod-256 and
collided; flag drift (-O0 vs -O1) hit stale entries (no epoch salt);
disk entries whose embedded hash/index mismatched the requested slot
loaded as hits; negative projIdx stored and loaded.
Positive (+): alpha renames (lambda/let/case/local-rec) keep H_sem;
matching disk entry and same-epoch cache lookup hit.
Negative (-): unicode pair differs; epoch drift misses + rehashes;
mismatched disk entry refused; negative proj refused; wrong-epoch
cache lookup misses."""

from __future__ import annotations
import shutil, subprocess, sys, tempfile, unittest
from pathlib import Path
sys.path.insert(0, str(Path(__file__).resolve().parent)); from _jvm_test_cache import find_banned_git_log_s
ROOT = Path(__file__).resolve().parents[2]

HARNESS = r'''
module Main (main) where
import Control.Monad (when)
import Data.Char (chr, ord)
import Data.List (find)
import Data.IORef (IORef, newIORef, modifyIORef', readIORef)
import qualified Data.ByteString as BS
import System.Directory (createDirectoryIfMissing)
import System.Environment (getArgs)
import System.Exit (exitFailure)
import System.FilePath ((</>), takeDirectory)
import CoreSemCache (Hash256, SemOptFacts (..), SemSummaryEntry (..), defaultMaxBytes, defaultMaxEntries, encodeEntryJSON, hash256FromBytes, insertSemCache, insertSemCacheEpoch, lookupSemCache, lookupSemCacheEpoch, newCoreSemCache, newCoreSemCacheEpoch, readEntryDisk, semEntryPath, writeEntryDisk)
import CoreSemDriver (DriverConfig (..), ModuleHash (..), SccOutcome (..), compilePackageGraph, defaultDriverConfig, hashCoreFiles, outcomeFor)
import CoreSemHasher (SccHash (..), TyConSccHash (..))
import qualified GHC.Core.TyCon as TC
import GHC.Types.Name (getOccName)
import GHC.Types.Name.Occurrence (occNameString)
import GHC.Types.Var (varName)
type Fails = IORef Int
rep :: Fails -> String -> Bool -> IO ()
rep fr name ok = do putStrLn ((if ok then "[PASS] " else "[FAIL] ") ++ name); when (not ok) (modifyIORef' fr (+1))
utf8 :: Char -> BS.ByteString
utf8 c | n < 128 = BS.pack [fromIntegral n]
       | n < 2048 = BS.pack [fromIntegral (192 + n `div` 64), fromIntegral (128 + n `mod` 64)]
       | otherwise = BS.pack [fromIntegral (224 + n `div` 4096), fromIntegral (128 + (n `div` 64) `mod` 64), fromIntegral (128 + n `mod` 64)]
  where n = ord c
wutf :: FilePath -> String -> IO ()
wutf p s = BS.writeFile p (BS.concat (map (\c -> if ord c < 128 then BS.pack [fromIntegral (ord c)] else utf8 c) s))
hashSrc :: String -> FilePath -> String -> String -> IO (Either String [ModuleHash])
hashSrc libd dir mf content = do
  createDirectoryIfMissing True dir; wutf (dir </> mf) content
  let cfg = defaultDriverConfig { dcGhcLibdir = libd, dcExtraFlags = ["-i" ++ dir] }
  hashCoreFiles cfg [dir </> mf]
findMod :: [ModuleHash] -> String -> Maybe ModuleHash
findMod mhs want = find (\mh -> mhModule mh == want) mhs
valOf :: [ModuleHash] -> String -> String -> Maybe Hash256
valOf mhs m occ = do mh <- findMod mhs m; sh <- find (\s -> occ `elem` map (occNameString . getOccName . varName . fst) (shMembers s)) (mhSccs mh); return (shSem sh)
tyOf :: [ModuleHash] -> String -> String -> Maybe Hash256
tyOf mhs m occ = do mh <- findMod mhs m; th <- find (\t -> occ `elem` map (occNameString . getOccName . TC.tyConName . fst) (thSlots t)) (mhTyCons mh); return (thAdt th)
relEq :: Either String [ModuleHash] -> Either String [ModuleHash] -> String -> String -> String -> Bool
relEq ra rb ma mb occ = case (ra, rb) of (Right a, Right b) -> valOf a ma occ /= Nothing && valOf a ma occ == valOf b mb occ; _ -> False
main :: IO ()
main = do
  (libd : work : _) <- getArgs
  createDirectoryIfMissing True work
  fr <- newIORef 0
  let a1 = unlines ["module PA where", "f :: Int -> Int", "f = \\x -> let y = x + 1 in case y of { z -> z + y }"]
      b1 = unlines ["module PB where", "f :: Int -> Int", "f = \\u -> let v = u + 1 in case v of { w -> w + v }"]
  ra <- hashSrc libd (work </> "pa") "PA.hs" a1; rb <- hashSrc libd (work </> "pb") "PB.hs" b1
  rep fr "alpha-basic-equal" (relEq ra rb "PA" "PB" "f")
  let ea = unlines ["module XA where", "data WA where WA :: forall a. a -> WA", "unA :: WA -> Int", "unA (WA x) = case x of _ -> 0"]
      eb = unlines ["module XB where", "data WB where WB :: forall b. b -> WB", "unB :: WB -> Int", "unB (WB x) = case x of _ -> 0"]
  rx <- hashSrc libd (work </> "xa") "XA.hs" ea; ry <- hashSrc libd (work </> "xb") "XB.hs" eb
  case (rx, ry) of
    (Right ma, Right mb) -> do rep fr "existential-rename-adt-equal" (tyOf ma "XA" "WA" /= Nothing && tyOf ma "XA" "WA" == tyOf mb "XB" "WB"); rep fr "existential-rename-user-equal" (valOf ma "XA" "unA" /= Nothing && valOf ma "XA" "unA" == valOf mb "XB" "unB")
    _ -> do rep fr "existential-rename-adt-equal" False; rep fr "existential-rename-user-equal" False
  let mkU c = unlines ["{-# LANGUAGE DataKinds #-}", "module UM where", "import Data.Proxy (Proxy)", "import GHC.TypeLits (Symbol)", "data D = D (Proxy (\"" ++ [c] ++ "\" :: Symbol))"]
  ru1 <- hashSrc libd (work </> "ua") "UM.hs" (mkU (chr 948)); ru2 <- hashSrc libd (work </> "ub") "UM.hs" (mkU (chr 180))
  case (ru1, ru2) of (Right ma, Right mb) -> rep fr "unicode-strtylit-differ" (tyOf ma "UM" "D" /= Nothing && tyOf ma "UM" "D" /= tyOf mb "UM" "D"); _ -> rep fr "unicode-strtylit-differ" False
  let la = unlines ["module LA where", "f :: Int -> Int", "f = let { ping x = pong x; pong x = ping x } in ping"]
      lb = unlines ["module LB where", "f :: Int -> Int", "f = let { aa x = bb x; bb x = aa x } in aa"]
  rl1 <- hashSrc libd (work </> "la") "LA.hs" la; rl2 <- hashSrc libd (work </> "lb") "LB.hs" lb
  rep fr "local-rec-rename-equal" (relEq rl1 rl2 "LA" "LB" "f")
  let src = work </> "epsrc"; cache = work </> "epcache"
  createDirectoryIfMissing True src; wutf (src </> "EM.hs") (unlines ["module EM where", "f :: Int -> Int", "f x = x + 1"])
  let mkCfg extra = defaultDriverConfig { dcGhcLibdir = libd, dcExtraFlags = ["-i" ++ src, extra], dcCacheDir = Just cache }
  g1 <- compilePackageGraph (mkCfg "-O0") [src </> "EM.hs"]; g2 <- compilePackageGraph (mkCfg "-O1") [src </> "EM.hs"]
  case (g1, g2) of
    (Right r1, Right r2) -> do
      rep fr "epoch-flagdrift-miss" (maybe False (not . soCached) (outcomeFor r2 "EM" "f"))
      rep fr "epoch-flagdrift-hashdiffer" (fmap soSem (outcomeFor r1 "EM" "f") /= fmap soSem (outcomeFor r2 "EM" "f") && outcomeFor r1 "EM" "f" /= Nothing)
    _ -> rep fr "epoch-flagdrift" False
  let dir = work </> "cacheprobe"
  createDirectoryIfMissing True dir
  case (hash256FromBytes (BS.pack [0 .. 31]), hash256FromBytes (BS.replicate 32 0xAB)) of
    (Right h1, Right h2) -> do
      let entry = SemSummaryEntry h2 3 (SemOptFacts 1 True [] [] Nothing 3) BS.empty Nothing []
          path = semEntryPath dir h1 3
      createDirectoryIfMissing True (takeDirectory path); BS.writeFile path (encodeEntryJSON entry)
      mm <- readEntryDisk dir h1 3; rep fr "disk-hashmismatch-refused" (mm == Nothing)
      let good = SemSummaryEntry h1 0 (SemOptFacts 0 False [] [] Nothing 0) BS.empty Nothing []
      writeEntryDisk (work </> "cacheprobe2") good []; m2 <- readEntryDisk (work </> "cacheprobe2") h1 0
      rep fr "disk-matching-hit" (m2 == Just (good, []))
      cache2 <- newCoreSemCache Nothing defaultMaxEntries defaultMaxBytes
      insertSemCache cache2 (SemSummaryEntry h1 (-1) (SemOptFacts 0 False [] [] Nothing 0) BS.empty Nothing []) []
      neg <- lookupSemCache cache2 h1 (-1); rep fr "negative-proj-refused" (neg == Nothing)
      ecache <- newCoreSemCacheEpoch 7 Nothing defaultMaxEntries defaultMaxBytes
      insertSemCacheEpoch ecache 7 good []; wrong <- lookupSemCacheEpoch ecache 8 (semHash good) 0; right <- lookupSemCacheEpoch ecache 7 (semHash good) 0
      rep fr "epoch-cache-wrong-miss" (wrong == Nothing); rep fr "epoch-cache-right-hit" (right == Just good)
    _ -> rep fr "cache-literals" False
  n <- readIORef fr; when (n > 0) exitFailure
'''

class CoreSemEpochTriad(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        cls.ghc = shutil.which("ghc-9.14") or shutil.which("ghc") or str(Path.home() / ".ghcup/bin/ghc-9.14")
        cls.libdir = subprocess.check_output([cls.ghc, "--print-libdir"], text=True).strip()
        cls.tmp = Path(tempfile.mkdtemp(prefix="w284-coresem-"))
        src = cls.tmp / "Harness.hs"; src.write_text(HARNESS, encoding="utf-8")
        (cls.tmp / "obj").mkdir()
        r = subprocess.run([cls.ghc, "--make", "-O1", "-Wall", "-Werror", "-package", "ghc",
                            f"-i{ROOT / 'native-hs' / 'mstg'}", str(src), "-outputdir", str(cls.tmp / "obj"),
                            "-o", str(cls.tmp / "harness")], capture_output=True, text=True, timeout=900)
        if r.returncode: raise AssertionError((r.stdout + r.stderr)[-3000:])
        r2 = subprocess.run([str(cls.tmp / "harness"), cls.libdir, str(cls.tmp / "work")],
                            capture_output=True, text=True, timeout=900)
        cls.rc, cls.out = r2.returncode, r2.stdout + r2.stderr
    def test_harness_exit(self): self.assertEqual(self.rc, 0, self.out[-3000:])
    def test_cases(self):
        for name in ("alpha-basic-equal", "existential-rename-adt-equal", "existential-rename-user-equal",
                     "unicode-strtylit-differ", "local-rec-rename-equal", "epoch-flagdrift-miss",
                     "epoch-flagdrift-hashdiffer", "disk-hashmismatch-refused", "disk-matching-hit",
                     "negative-proj-refused", "epoch-cache-wrong-miss", "epoch-cache-right-hit"):
            self.assertIn(f"[PASS] {name}", self.out)
        self.assertNotIn("[FAIL]", self.out)
    def test_no_banned(self): self.assertEqual(find_banned_git_log_s([Path(__file__)]), [])

if __name__ == "__main__": unittest.main()
