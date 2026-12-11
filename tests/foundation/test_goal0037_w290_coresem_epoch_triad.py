#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Goal 0037 w290-g10: CoreSemCache instance-epoch disk stamps (<=140 LOC).
Regression: a cache bound to epoch B scored a disk HIT on an entry written
under epoch A (disk layer stamped/checked defaultSemEpoch, not cscEpoch).
Positive: same-epoch memory+disk round-trip incl. sidecar rows, Java probe
verifies the on-disk epoch stamp. Negative: wrong/missing/duplicate/overflow
epoch stamps, negative projIdx, and stale sidecars fail closed."""
from __future__ import annotations
import shutil, subprocess, sys, tempfile, unittest
from pathlib import Path
sys.path.insert(0, str(Path(__file__).resolve().parent))
from _jvm_test_cache import cached_javac, find_banned_git_log_s
ROOT = Path(__file__).resolve().parents[2]; BUILD = ROOT / ".build/w290-g10"
HARNESS = r"""
module Main (main) where
import CoreSemCache
import qualified Data.ByteString as BS
import System.Directory (doesFileExist)
import System.Environment (getArgs); import System.Exit (exitFailure)
import System.IO (hPutStrLn, stderr)
die :: String -> IO a
die m = hPutStrLn stderr m >> exitFailure
isLeft :: Either a b -> Bool
isLeft (Left _) = True; isLeft (Right _) = False
main :: IO ()
main = do
  args <- getArgs
  dir <- case args of
    [d] -> return d
    _ -> die "usage: harness DIR"
  h <- case hash256FromHex (replicate 64 'a') of
    Right hh -> return hh
    Left e -> die e
  let
      e = SemSummaryEntry h 0 (SemOptFacts 1 True [] [] Nothing 4) (utf8Bytes "abc") Nothing []
      syms = [SymbolEntry 7 "u" "M" "f" "v" "M.hs" 1 1 1 10 h 0]
      epA = semEpochFor ["w290g10-epoch-a"]; epB = semEpochFor ["w290g10-epoch-b"]
      ascii bs = map (toEnum . fromIntegral) (BS.unpack bs)
      txt = ascii (encodeEntryJSONEpoch epA e)
      dupTxt = "{\"epoch\":" ++ show epA ++ "," ++ drop 1 txt
      ovfTxt = "{\"epoch\":" ++ show ((fromIntegral epA :: Integer) + 18446744073709551616) ++ dropWhile (/= ',') (drop 9 txt)
  cacheA <- newCoreSemCacheEpoch epA (Just dir) 16 1048576
  insertSemCache cacheA e syms
  cacheB <- newCoreSemCacheEpoch epB (Just dir) 16 1048576
  missB <- lookupSemCache cacheB h 0
  cacheA2 <- newCoreSemCacheEpoch epA (Just dir) 16 1048576
  hitA <- lookupSemCache cacheA2 h 0
  rowsA <- lookupSemSymbols cacheA2 h 0
  putStrLn ("EPOCH-A " ++ show epA)
  putStrLn ("ENTRY-PATH " ++ semEntryPath dir h 0)
  putStrLn ("REGRESSION-FOREIGN-MISS " ++ show (missB == Nothing))
  putStrLn ("POSITIVE-SAME-HIT " ++ show (hitA == Just e))
  putStrLn ("POSITIVE-SYMBOLS " ++ show (rowsA == Just syms))
  putStrLn ("NEG-WRONG-EPOCH " ++ show (isLeft (decodeEntryJSONEpoch epB (encodeEntryJSONEpoch epA e))))
  putStrLn ("NEG-UNSTAMPED " ++ show (isLeft (decodeEntryJSONEpoch epA (encodeEntryJSON e))))
  putStrLn ("NEG-DUP-EPOCH " ++ show (isLeft (decodeEntryJSONEpoch epA (utf8Bytes dupTxt))))
  putStrLn ("NEG-OVERFLOW-EPOCH " ++ show (isLeft (decodeEntryJSONEpoch epA (utf8Bytes ovfTxt))))
  putStrLn ("POSITIVE-EPOCH-ROUNDTRIP " ++ show (decodeEntryJSONEpoch epA (encodeEntryJSONEpoch epA e) == Right e))
  putStrLn ("NEG-BARE-SIDECAR " ++ show (isLeft (decodeSymbolsJSONEpoch epA (encodeSymbolsJSON syms))))
  negE <- return (e { semProjIdx = -1 })
  writeEntryDiskEpoch dir epA negE []
  negFile <- doesFileExist (semEntryPath dir h (-1))
  negRead <- readEntryDiskEpoch dir epA h (-1)
  putStrLn ("NEG-NEGPROJ-NOWRITE " ++ show (not negFile))
  putStrLn ("NEG-NEGPROJ-NOREAD " ++ show (negRead == Nothing))
  BS.writeFile (semSymPath dir h 0) (encodeSymbolsJSONEpoch epB syms)
  stale <- readEntryDiskEpoch dir epA h 0
  putStrLn ("NEG-STALE-SIDECAR-ROWS " ++ show (stale == Just (e, [])))
  legacy <- readEntryDisk dir h 0
  putStrLn ("POSITIVE-LEGACY-SIDECAR " ++ show (legacy == Just (e, syms)))
"""
JAVA = """
import java.nio.file.*;
public class Probe290g10 { public static void main(String[] a) throws Exception {
  String s = Files.readString(Path.of(a[0])); int i = s.indexOf("\\"epoch\\":");
  long got = Long.parseUnsignedLong(s.substring(i + 8, s.indexOf(',', i)));
  System.out.println(got == Long.parseUnsignedLong(a[1]) ? "STAMP-OK" : "STAMP-BAD " + got); } }
"""
def run(cmd, timeout=900): return subprocess.run(cmd, capture_output=True, text=True, timeout=timeout)
class CoreSemEpochTriad(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        cls.tmp = Path(tempfile.mkdtemp(prefix="w290-g10-")); ghc = shutil.which("ghc"); assert ghc
        (cls.tmp / "Harness.hs").write_text(HARNESS, encoding="utf-8"); BUILD.mkdir(parents=True, exist_ok=True)
        pkgs = sum((["-package", x] for x in ("base", "bytestring", "containers", "directory", "filepath")), [])
        r = run([ghc, "--make", "-Wall", "-Werror", "-O0", "-threaded", "-hide-all-packages", *pkgs,
                 f"-i{ROOT}/native-hs/mstg", "-main-is", "Main", str(cls.tmp / "Harness.hs"),
                 "-outputdir", str(BUILD / "obj"), "-o", str(BUILD / "harness")])
        assert r.returncode == 0, (r.stdout + r.stderr)[-3000:]
        cls.cache = cls.tmp / "cache"; cls.cache.mkdir()
        r = run([str(BUILD / "harness"), str(cls.cache)], timeout=300); assert r.returncode == 0, r.stderr; cls.log = r.stdout
        (cls.tmp / "Probe290g10.java").write_text(JAVA, encoding="utf-8"); cls.jcp = Path(cached_javac([cls.tmp / "Probe290g10.java"]))
        cls.kv = dict(l.split(" ", 1) for l in cls.log.splitlines() if " " in l)
    def test_regression_foreign_epoch_disk_miss(self):
        self.assertEqual(self.kv.get("REGRESSION-FOREIGN-MISS"), "True", self.log)
        self.assertNotEqual(self.kv.get("EPOCH-A"), self.kv.get("EPOCH-B", ""), self.log)
        self.assertEqual(find_banned_git_log_s([Path(__file__)]), [])
    def test_positive_same_epoch_roundtrip_and_java_stamp(self):
        self.assertEqual(self.kv.get("POSITIVE-SAME-HIT"), "True", self.log)
        self.assertEqual(self.kv.get("POSITIVE-SYMBOLS"), "True", self.log)
        self.assertEqual(self.kv.get("POSITIVE-EPOCH-ROUNDTRIP"), "True", self.log)
        self.assertEqual(self.kv.get("POSITIVE-LEGACY-SIDECAR"), "True", self.log)
        java = shutil.which("java"); assert java
        r = run([java, "-cp", str(self.jcp), "Probe290g10", self.kv["ENTRY-PATH"], self.kv["EPOCH-A"]], timeout=300)
        self.assertEqual(r.returncode, 0, r.stderr); self.assertIn("STAMP-OK", r.stdout)
        src = (ROOT / "native-hs/mstg/CoreSemCache.hs").read_text(encoding="utf-8")
        self.assertIn("readEntryDiskEpoch dir (cscEpoch c)", src); self.assertIn("writeEntryDiskEpoch dir (cscEpoch c)", src)
    def test_negative_fail_closed(self):
        for k in ("NEG-WRONG-EPOCH", "NEG-UNSTAMPED", "NEG-DUP-EPOCH", "NEG-OVERFLOW-EPOCH",
                  "NEG-BARE-SIDECAR", "NEG-NEGPROJ-NOWRITE", "NEG-NEGPROJ-NOREAD", "NEG-STALE-SIDECAR-ROWS"):
            self.assertEqual(self.kv.get(k), "True", f"{k}: {self.log}")
        src = (ROOT / "native-hs/mstg/CoreSemHasher.hs").read_text(encoding="utf-8")
        self.assertIn("Set.toList (hcNominalTags cfg)", src); self.assertIn("blobB", src)
if __name__ == "__main__": unittest.main()
