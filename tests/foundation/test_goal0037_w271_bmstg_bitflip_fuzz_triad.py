#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Goal 0037 w271 INV-QUAL-003 bit-flip/truncation/cycle fuzz triad.
Regression: checked .bmstg decode/stdin pipe had no size bound or exception guard; .pkg-cas open/verify/lookup let crashes on corrupt bytes escape.
Positive (+): valid .bmstg/.pkg-cas decode, open, verify, lookup.
Negative (-): >=120 .bmstg + >=50 .pkg-cas mutations refuse (or, .bmstg only, accept solely as canonical re-freeze); no crash/hang.
Obj under .build/w271-s8c/obj.
"""
from __future__ import annotations
import shutil, struct, subprocess, sys, tempfile, unittest
from pathlib import Path
sys.path.insert(0, str(Path(__file__).resolve().parent))
from _jvm_test_cache import find_banned_git_log_s
ROOT = Path(__file__).resolve().parents[2]
MSTG = ROOT / "native-hs/mstg"
BIN = ROOT / ".build/w271-s8c/harness"
OBJ = ROOT / ".build/w271-s8c/obj"
PINNED = Path("/nix/store/yvg3dxx4hl7dn6r0m4vxzvgdw80zngyi-ghc-jvm-native-oracle-9.14/bin/ghc")
MAGIC = b"BMSTG\x03\x00\x00"
HARNESS = r'''
module Main (main) where
import qualified Data.ByteString as BS
import MstgAst
import MstgCodec (freezeBinary)
import PkgCasFormat
import PkgCasHash (sha256)
import PkgCasReader (MmapMode(..), closePack, lookupSymbol, openPkgCas, verifyPackBmstg, verifyPackFull)
import PkgCasWriter (CasFingerprint(..), CasStoreResult(..), mkCasFingerprint, storeCasModuleTarget, targetCasFingerprint)
import UnifiedMstgPhasePipe (bmstgLengthChecked, decodeBmstgBytesCheckedSafe, decodeBmstgStreamCheckedSafe, maxBmstgInputBytes, readBmstgStdinChecked)
import System.Directory (listDirectory)
import System.Environment (getArgs)
import System.Exit (exitFailure)
import Data.List (sort)
import System.FilePath ((</>))
import System.IO (hPutStrLn, stderr)
failWith :: String -> IO a; failWith m = hPutStrLn stderr m >> exitFailure
entryB :: MstgBinder; entryB = MstgBinder (MstgIdent (Just "probe") (Just "Main") "v" "entry" Nothing Nothing) [MstgRep "int"] (Just False)
bind1 :: MstgBind; bind1 = MstgBind entryB (MClosure "updatable" "dont-care" [] [] (MLit (NumberLit "int" "42")) (Just [MstgRep "int"]) Nothing)
mod1 :: MstgModule; mod1 = MstgModule "probe" "Main" "jvm25" "3.0" [] [] [] [] [] [MBindGroup False [bind1]]
fp1 :: CasFingerprint; fp1 = mkCasFingerprint "ghc-9.14:e1" "rts:1" "codegen:1"
isL :: Either a b -> Bool; isL (Left _) = True; isL (Right _) = False
check :: String -> Bool -> IO (); check name ok = if ok then putStrLn ("OK " ++ name) else failWith ("FAIL " ++ name)
unitSpec :: BS.ByteString -> PkgCasUnit; unitSpec bm = PkgCasUnit { puUnitId = "probe-1", puWireHash = cfCompiler (targetCasFingerprint fp1 "jvm"), puCallHash = cfCodegen (targetCasFingerprint fp1 "jvm"), puRtsHash = cfRts (targetCasFingerprint fp1 "jvm"), puIfaceHash = sha256 bm, puBackend = 1, puBits = 8, puPurity = 1, puPureProfile = True, puIndefinite = True, puModules = [ModuleSpec "probe" "Main" 1 0 0], puSccs = [SccSpec "probe" "Main" "entry" NsValue KindValue 1 False 0 0 0 1 0 0 [] [] 0 [] (BS.pack [1]) BS.empty (sha256 (BS.pack [1])) (sha256 BS.empty) Nothing], puReexports = [], puCoh = [], puFixities = [], puCodes = [], puHeaders = [], puLibs = [], puHoles = [] }
setup :: FilePath -> IO (); setup dir = do
  let bm = freezeBinary mod1
  BS.writeFile (dir </> "valid.bmstg") bm
  stored <- storeCasModuleTarget dir fp1 "jvm" "probe/Main" (BS.pack [42]) [] bm (BS.pack [7]) (unitSpec bm)
  cl <- either (failWith . ("store: " ++) . show) return stored
  BS.writeFile (dir </> "valid.pkg-cas") =<< BS.readFile (csrPkgCas cl); putStrLn "SETUP-OK"
bmBatch :: FilePath -> IO (); bmBatch dir = mapM_ (\n -> do
  bs <- BS.readFile (dir </> n); a <- decodeBmstgBytesCheckedSafe bs; b <- decodeBmstgStreamCheckedSafe bs
  if isL a && isL b then putStrLn ("REFUSED " ++ n) else case a of
    Right m | freezeBinary m == bs && not (isL b) -> putStrLn ("ACCEPT-CANONICAL " ++ n)
    _ -> putStrLn ("BAD-ACCEPT " ++ n)) =<< sorted dir where sorted d = sort <$> listDirectory d
pkgVerdict :: FilePath -> IO String; pkgVerdict path = do
  opened <- openPkgCas ForcePRead path
  case opened of
    Left _ -> return "REFUSED"
    Right pack -> do
      v <- verifyPackFull pack
      case v of
        Left _ -> closePack pack >> return "REFUSED"
        Right _ -> do lk <- lookupSymbol pack "probe" "Main" "entry" NsValue
                      closePack pack
                      return (case lk of Right (Just _) -> "ACCEPTED"; Right Nothing -> "REFUSED"; Left _ -> "REFUSED")
pkgBatch :: FilePath -> IO (); pkgBatch dir = mapM_ (\n -> do verdict <- pkgVerdict (dir </> n); putStrLn (verdict ++ " " ++ n)) =<< sorted dir where sorted d = sort <$> listDirectory d
positives :: FilePath -> IO (); positives dir = do
  bm <- BS.readFile (dir </> "valid.bmstg"); r <- decodeBmstgBytesCheckedSafe bm
  smm <- readBmstgStdinChecked
  check "positive-stdin-decode" (case smm of Right m -> freezeBinary m == bm; Left _ -> False)
  check "positive-bmstg" (case r of Right m -> freezeBinary m == bm; Left _ -> False)
  check "length-boundary" (isL (bmstgLengthChecked (maxBmstgInputBytes + 1)) && not (isL (bmstgLengthChecked maxBmstgInputBytes)) && isL (bmstgLengthChecked (-1)))
  opened <- openPkgCas ForcePRead (dir </> "valid.pkg-cas")
  case opened of
    Left e -> failWith ("positive-pkg-open: " ++ show e)
    Right pack -> do
      v <- verifyPackFull pack
      check "positive-pkg-verify" (not (isL v))
      check "positive-pkg-bmstg" (not (isL (verifyPackBmstg pack bm)))
      lk <- lookupSymbol pack "probe" "Main" "entry" NsValue
      check "positive-pkg-lookup" (case lk of Right (Just _) -> True; _ -> False)
      closePack pack
main :: IO (); main = do
  (mode : args) <- getArgs
  case mode of
    "setup" -> setup (args !! 0)
    "bmstg-batch" -> bmBatch (args !! 0)
    "pkg-batch" -> pkgBatch (args !! 0)
    "positives" -> positives (args !! 0)
    _ -> failWith ("unknown mode " ++ mode)
'''
def run(cmd, timeout=600, inp=None): return subprocess.run(cmd, capture_output=True, timeout=timeout, input=inp)
def build():
    ghc = str(PINNED) if PINNED.is_file() else shutil.which("ghc"); assert ghc, "pinned GHC 9.14 not found"
    owned = [MSTG / n for n in ("UnifiedMstgPhasePipe.hs", "PkgCasReader.hs")] + [Path(__file__)]
    if BIN.is_file() and all(BIN.stat().st_mtime >= p.stat().st_mtime for p in owned): return
    BIN.parent.mkdir(parents=True, exist_ok=True); OBJ.mkdir(parents=True, exist_ok=True); src = OBJ / "Harness.hs"; src.write_text(HARNESS, encoding="utf-8")
    dirs = [ROOT / "native-hs" / d for d in ("mstg", "clr", "codegen", "declscc", "jstg", "llvm", "wasmgc")]
    pkgs = [x for p in ("base", "bytestring", "containers", "directory", "filepath", "unix") for x in ("-package", p)]
    r = run([ghc, "--make", "-j4", "-O1", "-Wall", "-Werror", "-Wcompat", "-Wincomplete-uni-patterns", "-Wincomplete-record-updates", "-threaded", "-hide-all-packages", *pkgs, *[f"-i{d}" for d in dirs], "-main-is", "Main", str(src), "-outputdir", str(OBJ), "-o", str(BIN)], 3600)
    assert r.returncode == 0, (r.stdout + r.stderr)[-4000:].decode(errors="ignore")
def harness(*a, inp=None): r = run([str(BIN), *a], 300, inp=inp); assert r.returncode == 0, r.stderr[-2000:]; return r.stdout.decode()
def tick_frame(depth):  # cycle-analogue: self-nested MTick frames (w180 pattern)
    return MAGIC + b"\x00" * 9 + b"\x01\x00\x00\x01" + b"\x00" * 8 + b"\x02" + b"\x08\x01t" * depth + b"\x02\x00\x03int\x011"
def covered_ranges(data):  # header+auth+TOC plus every TOC section range
    n = struct.unpack_from("<I", data, 0x78)[0]
    return [(0, 192 + 64 * n)] + [(o, o + ln) for o, ln in (struct.unpack_from("<QQ", data, 192 + 64 * i + 8) for i in range(n))]
class BmstgBitflipFuzzTriad(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        build(); cls.tmp = Path(tempfile.mkdtemp(prefix="w271-s8c-")); cls.valid = cls.tmp / "valid"; cls.valid.mkdir()
        out = harness("setup", str(cls.valid)); assert "SETUP-OK" in out, out
        cls.bm = (cls.valid / "valid.bmstg").read_bytes(); cls.pkg = (cls.valid / "valid.pkg-cas").read_bytes()
    def test_positive_valid_roundtrip_and_bounds(self):
        out = harness("positives", str(self.valid), inp=self.bm)
        for m in ("positive-bmstg", "length-boundary", "positive-pkg-verify", "positive-pkg-bmstg", "positive-pkg-lookup", "positive-stdin-decode"): self.assertIn("OK " + m, out)
    def test_regression_guard_symbols_wired(self):
        for f, needles in ((MSTG / "UnifiedMstgPhasePipe.hs", ("maxBmstgInputBytes", "bmstgLengthChecked", "decodeBmstgBytesCheckedSafe", "decodeBmstgStreamCheckedSafe", "stream exceeds bound")), (MSTG / "PkgCasReader.hs", ("guardPkgCas", "fuzz-guard", "verifyPackFullInner", "packSliceChecked"))):
            src = f.read_text(encoding="utf-8")
            for n in needles: self.assertIn(n, src, f.name)
        self.assertEqual(find_banned_git_log_s([Path(__file__)]), [])
    def test_negative_bmstg_bitflip_truncation_fuzz(self):
        d = self.tmp / "bm"; d.mkdir(); files = {"empty": b"", "deep5000": tick_frame(5000), "trailing0": self.bm + b"\x00", "trailing-magic": self.bm + MAGIC}
        for i in range(0, len(self.bm)): files[f"flip{i}"] = self.bm[:i] + bytes([self.bm[i] ^ 0xFF]) + self.bm[i+1:]
        for i in range(0, len(self.bm), 2): files[f"flip1-{i}"] = self.bm[:i] + bytes([self.bm[i] ^ 0x01]) + self.bm[i+1:]
        for ln in range(0, len(self.bm)): files[f"trunc{ln}"] = self.bm[:ln]
        for name, data in files.items(): (d / name).write_bytes(data)
        out = harness("bmstg-batch", str(d))
        lines = [ln for ln in out.splitlines() if ln.split(" ", 1)[0] in ("REFUSED", "ACCEPT-CANONICAL", "BAD-ACCEPT")]
        self.assertGreaterEqual(len(files), 120); self.assertEqual(len(lines), len(files), out[-2000:])
        self.assertNotIn("BAD-ACCEPT", out); self.assertIn("REFUSED deep5000", lines)
        print(f"w271 bmstg mutations={len(files)} refused={sum(ln.startswith('REFUSED') for ln in lines)} canonical={sum(ln.startswith('ACCEPT') for ln in lines)}")
    def test_negative_pkgcas_bitflip_truncation_fuzz(self):
        d = self.tmp / "pkg"; d.mkdir(); offsets = sorted({o for a, b in covered_ranges(self.pkg) for o in range(a, b, 13)})
        files = {}
        for k, i in enumerate(offsets): files[f"flip{k}"] = self.pkg[:i] + bytes([self.pkg[i] ^ 0xFF]) + self.pkg[i+1:]
        for k, i in enumerate(offsets[::3]): files[f"flip1-{k}"] = self.pkg[:i] + bytes([self.pkg[i] ^ 0x01]) + self.pkg[i+1:]
        for pct in (10, 25, 50, 75, 90, 99): files[f"trunc{pct}"] = self.pkg[: len(self.pkg) * pct // 100]
        for name, data in files.items(): (d / name).write_bytes(data)
        out = harness("pkg-batch", str(d))
        lines = [ln for ln in out.splitlines() if ln.split(" ", 1)[0] in ("REFUSED", "ACCEPTED")]
        self.assertGreaterEqual(len(files), 50); self.assertEqual(len(lines), len(files), out[-2000:])
        self.assertNotIn("ACCEPTED", out)
        print(f"w271 pkgcas mutations={len(files)} all refused")
if __name__ == "__main__": unittest.main()
