#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Goal 0037 w276-s8b: .pkg-cas 207-doc boot round-trip triad.

Regression: a 207-module boot-archive unit (Boot000..Boot206, one SCC
each) builds deterministically, reloads via PkgCasUnitLoader
(openUnitPack + symbol lookup + resolveUnitPacks) and via the
file-backed PkgCasReader, and round-trips writer CAS cache.
Positive (+): same-epoch reload/cache hit. Negative (-): RTS bump
misses at both layers; flipped/truncated/trailing/empty refuse.
The harness links the real PkgCas{Format,Hash,Reader,Writer,
UnitLoader} modules; pkg-cas.cabal is also built -Wall -Werror.
"""
from __future__ import annotations
import glob, os, shutil, subprocess, sys, tempfile, unittest
from pathlib import Path
sys.path.insert(0, str(Path(__file__).resolve().parent)); from _jvm_test_cache import find_banned_git_log_s
ROOT = Path(__file__).resolve().parents[2]; MSTG = ROOT / "native-hs/mstg"
BIN = ROOT / ".build/w276-s8b/harness"; HS_FILES = ("PkgCasFormat.hs", "PkgCasHash.hs", "PkgCasReader.hs", "PkgCasWriter.hs", "PkgCasUnitLoader.hs")
HARNESS = r'''
module Main (main) where
import qualified Data.ByteString as B
import Data.Word (Word8)
import PkgCasFormat
import PkgCasHash (sha256)
import PkgCasReader (CasKeyProfile (..), MmapMode (..), closePack, openPkgCas, verifyPackFull)
import PkgCasUnitLoader
import PkgCasWriter
import System.Environment (getArgs)
import System.Exit (exitFailure)
import System.IO (hPutStrLn, stderr)
h :: String -> B.ByteString; h = sha256 . utf8Encode
mkFp :: String -> String -> String -> String -> String -> Word8 -> CasFingerprint
mkFp c r g t a o = case mkCasFingerprintWithProfile c r g (CasKeyProfile t a o) of Right fp -> fp; Left e -> error e
fp0 :: CasFingerprint; fp0 = mkFp "compiler-1" "rts-1" "codegen-1" "aarch64-apple-darwin" "rts-abi-1" 2
fpRts :: CasFingerprint; fpRts = mkFp "compiler-1" "rts-2" "codegen-1" "aarch64-apple-darwin" "rts-abi-1" 2
src :: B.ByteString; src = utf8Encode "module Boot000 where\nx=1\n"
bmstg :: B.ByteString; bmstg = B.pack [0x42,0x4D,0x53,0x54,0x47,3,0,0] <> utf8Encode "boot207"
hi :: B.ByteString; hi = utf8Encode "hi-bytes"
pad3 :: Int -> String; pad3 n = let s = show n in replicate (3-length s) '0' ++ s
bName :: Int -> String; bName i = "Boot" ++ pad3 i
sccFor :: Int -> SccSpec
sccFor i = SccSpec "boot" (bName i) ("f"++show i) NsValue KindValue 1 False 0 0 0 1 0 0 [] [] 0 [] (utf8Encode ("type:f"++show i)) (utf8Encode ("unfold:f"++show i)) (h ("sem:f"++show i)) (h ("mstg:f"++show i)) Nothing
unit0 :: PkgCasUnit
unit0 = PkgCasUnit { puUnitId="boot-1", puWireHash=cfCompiler fp0, puCallHash=cfCodegen fp0, puRtsHash=cfRts fp0, puIfaceHash=sha256 bmstg, puBackend=1, puBits=8, puPurity=1, puPureProfile=True, puIndefinite=False, puModules=[ModuleSpec "boot" (bName i) 1 0 0 | i<-[0..206]], puSccs=[sccFor i | i<-[0..206]], puReexports=[], puCoh=[], puFixities=[], puCodes=[], puHeaders=[], puLibs=[], puHoles=[] }
unitRts :: PkgCasUnit; unitRts = unit0 { puUnitId="boot-2", puRtsHash = cfRts fpRts }
die :: String -> IO a; die m = do hPutStrLn stderr m; exitFailure
dieE :: PkgCasError -> IO a; dieE = die . pceReason
tagL :: Either String CasLoaded -> String; tagL (Left e)=e; tagL (Right (CasLoaded k _ _ _ _))="Right "++casKeyHex k
main :: IO ()
main = do
  args <- getArgs
  case args of
    ["roundtrip",dir,packPath] -> do
      (bytes,_) <- either dieE pure (buildPkgCas unit0)
      (bytes2,_) <- either dieE pure (buildPkgCas unit0)
      putStrLn ("deterministic="++show (bytes==bytes2)); B.writeFile packPath bytes
      pack <- either (die . pceReason) pure (openUnitPack bytes)
      putStrLn ("mods="++show (length (upMods pack))++" sccs="++show (upSccCount pack)++" unit="++upUnitId pack)
      putStrLn ("lookup-first="++show (lookupUnitSymbol pack "boot" (bName 0) "f0" NsValue))
      putStrLn ("lookup-last="++show (lookupUnitSymbol pack "boot" (bName 206) "f206" NsValue))
      putStrLn ("lookup-miss="++show (lookupUnitSymbol pack "boot" (bName 206) "nope" NsValue))
      case resolveUnitPacks [pack] of Left e -> die (pceReason e); Right ps -> putStrLn ("resolve="++show (map upUnitId ps))
      (dbytes,_) <- either dieE pure (buildPkgCas unitRts)
      dpack <- either (die . pceReason) pure (openUnitPack dbytes)
      putStrLn ("epochMismatch="++show (epochMismatch (upAbi pack) (upAbi dpack))++" sameEpoch="++show (sameEpoch (upAbi pack) (upAbi dpack)))
      case resolveUnitPacks [pack,dpack] of Left e -> putStrLn ("drift-resolve=Left "++pceReason e); Right _ -> putStrLn "drift-resolve=Right"
      stored <- storeCasModule dir fp0 "boot-1" src [] bmstg hi unit0
      case stored of Left e -> die (pceReason e); Right r -> putStrLn ("stored="++csrKeyHex r++" reused="++show (csrReused r))
      stored2 <- storeCasModule dir fp0 "boot-1" src [] bmstg hi unit0
      case stored2 of Left e -> die (pceReason e); Right r -> putStrLn ("stored2-reused="++show (csrReused r))
      same <- loadCasModule dir fp0 "boot-1" src []
      drift <- loadCasModule dir fpRts "boot-1" src []
      putStrLn ("cache-same="++tagL same); putStrLn ("cache-rts-drift="++tagL drift)
    ["open",path] -> do
      bytes <- B.readFile path
      case openUnitPack bytes of
        Left e -> putStrLn ("OPEN-REFUSED "++pceReason e)
        Right pack -> do
          opened <- openPkgCas ForcePRead path
          case opened of
            Left e -> putStrLn ("OPEN-REFUSED reader:"++pceReason e)
            Right rp -> do v <- verifyPackFull rp; closePack rp
                           case v of Left e -> putStrLn ("OPEN-REFUSED reader-verify:"++pceReason e); Right _ -> putStrLn ("OPEN-OK mods="++show (length (upMods pack)))
    _ -> die "usage"
'''
def run(cmd, cwd, timeout=900, env=None):
    return subprocess.run(cmd, capture_output=True, text=True, cwd=str(cwd), timeout=timeout, env=env)
def build_harness(work: Path) -> Path:
    ghc = os.environ.get("GHC") or shutil.which("ghc"); assert ghc, "ghc 9.14 not on PATH"
    owned = [MSTG / n for n in HS_FILES] + [Path(__file__)]
    if BIN.is_file() and all(BIN.stat().st_mtime >= p.stat().st_mtime for p in owned): return BIN
    BIN.parent.mkdir(parents=True, exist_ok=True)
    harness = work / "Harness.hs"; harness.write_text(HARNESS, encoding="utf-8")
    pkgs = [x for p in "base bytestring containers directory filepath unix".split() for x in ("-package", p)]
    flags = ["-Wall", "-Werror", "-Wcompat", "-Wincomplete-uni-patterns", "-Wincomplete-record-updates"]
    proc = run([ghc, "--make", "-O0", *flags, "-hide-all-packages", *pkgs, f"-i{MSTG}", "-o", str(BIN), "-outputdir", str(BIN.parent / "obj"), str(harness)], ROOT)
    assert proc.returncode == 0, (proc.stdout + proc.stderr)[-3000:]
    return BIN
def cabal_build(work: Path) -> None:
    cabal = shutil.which("cabal"); assert cabal, "cabal not on PATH"
    src = work / "cabal-src"; src.mkdir(parents=True, exist_ok=True)
    shutil.copy(MSTG / "pkg-cas.cabal", src / "pkg-cas.cabal")
    for f in glob.glob(str(MSTG / "PkgCas*.hs")): shutil.copy(f, src / Path(f).name)
    env = {**os.environ, "CABAL_JOBS": "2", "GHC_NUM_THREADS": "2"}
    proc = run([cabal, "build", "lib:pkg-cas", f"--builddir={work / 'cabal-dist'}"], src, env=env)
    assert proc.returncode == 0, (proc.stdout + proc.stderr)[-3000:]
class PkgCasBoot207Test(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        cls.tmp = tempfile.TemporaryDirectory(prefix="w276s8b-"); cls.work = Path(cls.tmp.name)
        cls.bin = build_harness(cls.work); cabal_build(cls.work)
        cls.pack = cls.work / "good.pkg-cas"
        proc = run([str(cls.bin), "roundtrip", str(cls.work / "cas"), str(cls.pack)], cls.work, 300)
        assert proc.returncode == 0, proc.stderr[-2000:]
        cls.rt = dict(line.split("=", 1) for line in proc.stdout.splitlines() if "=" in line)
    @classmethod
    def tearDownClass(cls) -> None: cls.tmp.cleanup()
    def open_out(self, data: bytes, name: str) -> str:
        path = self.work / name; path.write_bytes(data)
        proc = run([str(self.bin), "open", str(path)], self.work, 120)
        self.assertEqual(proc.returncode, 0, proc.stderr[-2000:]); return proc.stdout.strip()
    def test_1_regression_boot207_roundtrip(self) -> None:
        self.assertEqual(self.rt["deterministic"], "True")
        self.assertEqual(self.rt["mods"], "207 sccs=207 unit=boot-1")
        self.assertEqual(self.rt["lookup-first"], "Right (Just 0)")
        self.assertEqual(self.rt["lookup-last"], "Right (Just 206)")
        self.assertEqual(self.rt["lookup-miss"], "Right Nothing")
        self.assertEqual(self.rt["resolve"], '["boot-1"]')
        self.assertEqual(self.open_out(self.pack.read_bytes(), "good2.pkg-cas"), "OPEN-OK mods=207")
        self.assertEqual(find_banned_git_log_s([Path(__file__)]), [])
    def test_2_positive_epoch_and_cache_hit(self) -> None:
        self.assertEqual(self.rt["epochMismatch"], 'Just "rts" sameEpoch=False')
        self.assertTrue(self.rt["cache-same"].startswith("Right "))
        self.assertEqual(self.rt["cache-same"][6:], self.rt["stored"].split(" reused")[0])
        self.assertEqual(self.rt["stored2-reused"], "True")
    def test_3_negative_rts_miss_and_corrupt_refused(self) -> None:
        self.assertIn("epoch drift: rts", self.rt["drift-resolve"])
        self.assertIn("cas-miss", self.rt["cache-rts-drift"])
        good = bytearray(self.pack.read_bytes()); flipped = bytearray(good); flipped[len(flipped) // 2] ^= 0xFF
        cases = {"flip": bytes(flipped), "trunc": bytes(good[:1000]), "trail": bytes(good) + b"\x00", "empty": b""}
        for name, data in cases.items(): self.assertTrue(self.open_out(data, f"{name}.pkg-cas").startswith("OPEN-REFUSED"), name)
if __name__ == "__main__":
    unittest.main()
