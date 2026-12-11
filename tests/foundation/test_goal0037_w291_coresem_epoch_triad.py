#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Goal 0037 w291-g02: CoreSemCache epoch/decode tightening (<=140 LOC).
Regression: dup JSON fields, overflowing projIdx, `-imacros` epoch drop and
oversized-disk eviction. Positive: stamped round-trip, `-i` path exclusion,
Java stamp check. Negative: dup/overflow/negative/surrogate/missing-arg."""
from __future__ import annotations
import shutil, subprocess, sys, tempfile, unittest
from pathlib import Path
sys.path.insert(0, str(Path(__file__).resolve().parent))
from _jvm_test_cache import cached_javac, find_banned_git_log_s
ROOT = Path(__file__).resolve().parents[2]; BUILD = ROOT / ".build/w291-g02"
ORACLE = Path("/nix/store/yvg3dxx4hl7dn6r0m4vxzvgdw80zngyi-ghc-jvm-native-oracle-9.14/bin/ghc")
HARNESS = r"""
module Main (main) where
import CoreSemCache
import CoreSemDriver (DriverConfig(..), defaultDriverConfig, driverMain, driverSemEpoch)
import qualified Data.ByteString as BS
import Data.List (isPrefixOf)
import System.Environment (getArgs); import System.Exit (exitFailure)
import System.IO (hPutStrLn, stderr)
die :: String -> IO a
die m = hPutStrLn stderr m >> exitFailure
isLeft :: Either a b -> Bool
isLeft (Left _) = True; isLeft (Right _) = False
repl1 :: String -> String -> String -> String
repl1 needle repl s = go s
  where
    go [] = []
    go t@(c : cs)
      | needle `isPrefixOf` t = repl ++ drop (length needle) t
      | otherwise = c : go cs
main :: IO ()
main = do
  args <- getArgs
  case args of
    ("--cli-probe" : rest) -> driverMain rest
    [dir] -> run dir
    _ -> die "usage: harness DIR | --cli-probe ARGS"
run :: FilePath -> IO ()
run dir = do
  h <- case hash256FromHex (replicate 64 'a') of
    Right hh -> return hh
    Left e -> die e
  hB <- case hash256FromHex (replicate 64 'b') of
    Right hh -> return hh
    Left e -> die e
  let rc = PropertyReceipt "p" 1 1 True
      e = SemSummaryEntry h 0 (SemOptFacts 1 True [] [] Nothing 4) (utf8Bytes "abc") Nothing [rc]
      syms = [SymbolEntry 7 "u" "M" "f" "v" "M.hs" 1 1 1 10 h 0]
      epA = semEpochFor ["w291g02-epoch-a"]
      ascii bs = map (toEnum . fromIntegral) (BS.unpack bs)
      txt = ascii (encodeEntryJSONEpoch epA e)
      dupProj = repl1 "\"projIdx\":0" "\"projIdx\":0,\"projIdx\":1" txt
      ovfProj = repl1 "\"projIdx\":0" "\"projIdx\":18446744073709551616" txt
      negProj = repl1 "\"projIdx\":0" "\"projIdx\":-1" txt
      dupSeed = repl1 "\"seed\":1" "\"seed\":1,\"seed\":2" txt
      surrRc = repl1 "\"propertyId\":\"p\"" "\"propertyId\":\"\\ud800p\"" txt
      dupEpochTxt = "{\"epoch\":" ++ show epA ++ "," ++ drop 1 txt
  cacheA <- newCoreSemCacheEpoch epA (Just dir) 16 1048576
  insertSemCache cacheA e syms
  cacheA2 <- newCoreSemCacheEpoch epA (Just dir) 16 1048576
  hitA <- lookupSemCache cacheA2 h 0
  rowsA <- lookupSemSymbols cacheA2 h 0
  putStrLn ("EPOCH-A " ++ show epA)
  putStrLn ("ENTRY-PATH " ++ semEntryPath dir h 0)
  putStrLn ("POSITIVE-SAME-HIT " ++ show (hitA == Just e))
  putStrLn ("POSITIVE-SYMBOLS " ++ show (rowsA == Just syms))
  putStrLn ("POSITIVE-ROUNDTRIP " ++ show (decodeEntryJSONEpoch epA (encodeEntryJSONEpoch epA e) == Right e))
  putStrLn ("REGRESSION-DUP-PROJIDX " ++ show (isLeft (decodeEntryJSONEpoch epA (utf8Bytes dupProj))))
  putStrLn ("REGRESSION-DUP-RECEIPT-SEED " ++ show (isLeft (decodeEntryJSONEpoch epA (utf8Bytes dupSeed))))
  putStrLn ("REGRESSION-OVERFLOW-PROJIDX " ++ show (isLeft (decodeEntryJSONEpoch epA (utf8Bytes ovfProj))))
  putStrLn ("NEG-DUP-EPOCH-LEGACY " ++ show (isLeft (decodeEntryJSON (utf8Bytes dupEpochTxt))))
  putStrLn ("NEG-NEG-PROJIDX " ++ show (isLeft (decodeEntryJSONEpoch epA (utf8Bytes negProj))))
  putStrLn ("NEG-SURROGATE-U " ++ show (isLeft (decodeEntryJSONEpoch epA (utf8Bytes surrRc))))
  let baseCfg = defaultDriverConfig
      epOf fs = driverSemEpoch baseCfg { dcExtraFlags = fs }
      epBase = epOf []
  putStrLn ("POSITIVE-EPOCH-I-SEPARATE " ++ show (epOf ["-i", "/some/where"] == epBase))
  putStrLn ("POSITIVE-EPOCH-I-ATTACHED " ++ show (epOf ["-i/some/where"] == epBase))
  putStrLn ("REGRESSION-EPOCH-IMACROS-FLAG " ++ show (epOf ["-imacros", "a.h"] /= epOf ["a.h"]))
  putStrLn ("NEG-EPOCH-IMACROS-ARG " ++ show (epOf ["-imacros", "a.h"] /= epOf ["-imacros", "b.h"]))
  putStrLn ("POSITIVE-EPOCH-DETERMINISTIC " ++ show (epOf ["-imacros", "a.h"] == epOf ["-imacros", "a.h"]))
  cacheS <- newCoreSemCacheEpoch epA (Just dir) 16 1024
  insertSemCache cacheS e syms
  let bigE = e { semHash = hB, semUnfolding = BS.replicate 2000 65 }
  writeEntryDiskEpoch dir epA bigE []
  hitBig <- lookupSemCache cacheS hB 0
  (nAfter, _, _, _) <- cacheStats cacheS
  putStrLn ("POSITIVE-OVERSIZED-DISK-HIT " ++ show (hitBig == Just bigE))
  putStrLn ("REGRESSION-OVERSIZED-NOEVICT " ++ show (nAfter == 1))
"""
JAVA = """
import java.nio.file.*;
public class Probe291g02 { public static void main(String[] a) throws Exception {
  String s = Files.readString(Path.of(a[0])); int i = s.indexOf("\\"epoch\\":");
  long got = Long.parseUnsignedLong(s.substring(i + 8, s.indexOf(',', i)));
  System.out.println(got == Long.parseUnsignedLong(a[1]) ? "STAMP-OK" : "STAMP-BAD " + got); } }
"""
def run(cmd, timeout=900): return subprocess.run(cmd, capture_output=True, text=True, timeout=timeout)
def ghc_bin(): return str(ORACLE) if ORACLE.exists() else shutil.which("ghc")
def sdk_flags():
    if subprocess.run(["xcrun", "--show-sdk-path"], capture_output=True).returncode == 0: return []
    sdks = sorted(Path("/nix/store").glob("*-apple-sdk-*/Platforms/MacOSX.platform/Developer/SDKs/MacOSX.sdk/usr/lib/libSystem.tbd")); icons = sorted(Path("/nix/store").glob("*-libiconv-*/lib/libiconv.dylib"))
    return ["-optl-isysroot", "-optl" + str(sdks[0].parents[2]), "-optl-L" + str(icons[0].parent)] if sdks and icons else []
class CoreSemEpochTriad291(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        cls.tmp = Path(tempfile.mkdtemp(prefix="w291-g02-")); ghc = ghc_bin(); assert ghc, "no ghc"
        (cls.tmp / "Harness.hs").write_text(HARNESS, encoding="utf-8"); BUILD.mkdir(parents=True, exist_ok=True)
        pkgs = sum((["-package", x] for x in ("base", "bytestring", "containers", "directory", "filepath", "ghc")), [])
        crypto = ["-lcrypto"] if sys.platform.startswith("linux") else []
        r = run([ghc, "--make", "-Wall", "-Werror", "-O0", "-threaded", "-hide-all-packages", *pkgs,
                 f"-i{ROOT}/native-hs/mstg", "-main-is", "Main", str(cls.tmp / "Harness.hs"),
                 "-outputdir", str(BUILD / "obj"), "-o", str(BUILD / "harness"), *crypto, *sdk_flags()])
        assert r.returncode == 0, (r.stdout + r.stderr)[-3000:]; cls.cache = cls.tmp / "cache"; cls.cache.mkdir()
        r = run([str(BUILD / "harness"), str(cls.cache)], timeout=300); assert r.returncode == 0, r.stderr; cls.log = r.stdout
        (cls.tmp / "Probe291g02.java").write_text(JAVA, encoding="utf-8"); cls.jcp = Path(cached_javac([cls.tmp / "Probe291g02.java"]))
        cls.kv = dict(l.split(" ", 1) for l in cls.log.splitlines() if " " in l)
    def test_regression_fail_closed(self):
        for k in ("REGRESSION-DUP-PROJIDX", "REGRESSION-DUP-RECEIPT-SEED", "REGRESSION-OVERFLOW-PROJIDX",
                  "REGRESSION-EPOCH-IMACROS-FLAG", "REGRESSION-OVERSIZED-NOEVICT"):
            self.assertEqual(self.kv.get(k), "True", f"{k}: {self.log}")
        self.assertEqual(find_banned_git_log_s([Path(__file__)]), [])
        r = run([str(BUILD / "harness"), "--cli-probe", "--hash-core", "--ghc-libdir"], timeout=300)
        self.assertNotEqual(r.returncode, 0); self.assertIn("--ghc-libdir requires an argument", r.stderr)
    def test_positive_roundtrip_and_java_stamp(self):
        for k in ("POSITIVE-SAME-HIT", "POSITIVE-SYMBOLS", "POSITIVE-ROUNDTRIP", "POSITIVE-EPOCH-I-SEPARATE",
                  "POSITIVE-EPOCH-I-ATTACHED", "POSITIVE-EPOCH-DETERMINISTIC", "POSITIVE-OVERSIZED-DISK-HIT"):
            self.assertEqual(self.kv.get(k), "True", f"{k}: {self.log}")
        java = shutil.which("java"); assert java
        r = run([java, "-cp", str(self.jcp), "Probe291g02", self.kv["ENTRY-PATH"], self.kv["EPOCH-A"]], timeout=300)
        self.assertEqual(r.returncode, 0, r.stderr); self.assertIn("STAMP-OK", r.stdout)
        src = (ROOT / "native-hs/mstg/CoreSemHasher.hs").read_text(encoding="utf-8")
        self.assertIn("Set.toList (hcHomeModules cfg)", src)
    def test_negative_fail_closed(self):
        for k in ("NEG-DUP-EPOCH-LEGACY", "NEG-NEG-PROJIDX", "NEG-SURROGATE-U", "NEG-EPOCH-IMACROS-ARG"):
            self.assertEqual(self.kv.get(k), "True", f"{k}: {self.log}")
if __name__ == "__main__": unittest.main()
