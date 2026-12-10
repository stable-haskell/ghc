#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Goal 0037 w272 INV-COMP-008/INV-QUAL-003 epoch GC + read-checksum triad.
Regression: packSlice/section reads served bytes with no TOC SHA check, and stale-epoch CAS entries were never pruned (unbounded growth).
Positive (+): verified section/slice reads on a valid pack; bounded GC keeps newest current-epoch entry, prunes older + stale-epoch.
Negative (-): tampered section refuses verified read while plain slice still serves it; corrupt meta is refused-not-deleted; flipped bmstg sidecar refuses load; scan bound refuses and deletes nothing.
Obj under .build/w272-s8b/obj.
"""
from __future__ import annotations
import os, shutil, struct, subprocess, sys, tempfile, unittest
from pathlib import Path
sys.path.insert(0, str(Path(__file__).resolve().parent))
from _jvm_test_cache import find_banned_git_log_s
ROOT = Path(__file__).resolve().parents[2]
MSTG = ROOT / "native-hs/mstg"
BIN = ROOT / ".build/w272-s8b/harness"
OBJ = ROOT / ".build/w272-s8b/obj"
PINNED = Path("/nix/store/yvg3dxx4hl7dn6r0m4vxzvgdw80zngyi-ghc-jvm-native-oracle-9.14/bin/ghc")
HARNESS = r'''
module Main (main) where
import qualified Data.ByteString as BS
import qualified Data.Map.Strict as Map
import PkgCasFormat
import PkgCasHash (sha256)
import PkgCasReader (MmapMode(..), TocEntry(..), closePack, openPkgCas, packSections, packSlice, packSliceVerified, readSectionVerified)
import PkgCasWriter (CasFingerprint(..), CasGcPlan(..), CasGcReport(..), CasStoreResult(..), gcCasStoreTarget, loadCasModuleTarget, mkCasFingerprint, planCasGc, storeCasModuleTarget, targetCasFingerprint)
import System.Environment (getArgs)
import System.Exit (exitFailure)
import Data.List (intercalate)
import System.FilePath ((</>))
import System.IO (hPutStrLn, stderr)
failWith :: String -> IO a; failWith m = hPutStrLn stderr m >> exitFailure
bmBytes :: BS.ByteString; bmBytes = BS.pack [0x42, 0x4D, 0x53, 0x54, 0x47, 0x03, 0x00, 0x00, 42]
fp1, fpOld :: CasFingerprint; fp1 = mkCasFingerprint "ghc-9.14:e1" "rts:1" "codegen:1"; fpOld = mkCasFingerprint "ghc-old:e0" "rts:1" "codegen:1"
isL :: Either a b -> Bool; isL (Left _) = True; isL (Right _) = False
check :: String -> Bool -> IO (); check name ok = if ok then putStrLn ("OK " ++ name) else failWith ("FAIL " ++ name)
unitSpec :: CasFingerprint -> BS.ByteString -> PkgCasUnit; unitSpec fp bm = PkgCasUnit { puUnitId = "probe-1", puWireHash = cfCompiler fp, puCallHash = cfCodegen fp, puRtsHash = cfRts fp, puIfaceHash = sha256 bm, puBackend = 1, puBits = 8, puPurity = 1, puPureProfile = True, puIndefinite = True, puModules = [ModuleSpec "probe" "Main" 1 0 0], puSccs = [SccSpec "probe" "Main" "entry" NsValue KindValue 1 False 0 0 0 1 0 0 [] [] 0 [] (BS.pack [1]) BS.empty (sha256 (BS.pack [1])) (sha256 BS.empty) Nothing], puReexports = [], puCoh = [], puFixities = [], puCodes = [], puHeaders = [], puLibs = [], puHoles = [] }
setup :: FilePath -> IO (); setup dir = do
  let bm = bmBytes
  BS.writeFile (dir </> "valid.bmstg") bm
  let tfp = targetCasFingerprint fp1 "jvm"; ofp = targetCasFingerprint fpOld "jvm"
  a <- either (failWith . ("storeA: " ++) . show) return =<< storeCasModuleTarget dir fp1 "jvm" "probe/A" (BS.pack [1]) [] bm (BS.pack [7]) (unitSpec tfp bm)
  b <- either (failWith . ("storeB: " ++) . show) return =<< storeCasModuleTarget dir fp1 "jvm" "probe/B" (BS.pack [2]) [] bm (BS.pack [8]) (unitSpec tfp bm)
  o <- either (failWith . ("storeOld: " ++) . show) return =<< storeCasModuleTarget dir fpOld "jvm" "probe/Old" (BS.pack [3]) [] bm (BS.pack [9]) (unitSpec ofp bm)
  BS.writeFile (dir </> "valid.pkg-cas") =<< BS.readFile (csrPkgCas b)
  putStrLn ("KEY A " ++ csrKeyHex a); putStrLn ("KEY B " ++ csrKeyHex b); putStrLn ("KEY OLD " ++ csrKeyHex o); putStrLn "SETUP-OK"
positives :: FilePath -> IO (); positives dir = do
  check "plan-keep-newest" (case planCasGc 2 10 ([("a", 10, True), ("b", 20, True), ("c", 30, True)] :: [(String, Integer, Bool)]) of Right p -> cgpPrune p == ["a"] && cgpKeep p == ["b", "c"]; Left _ -> False)
  ; check "plan-tie-hex" (case planCasGc 1 10 ([("b", 10, True), ("a", 10, True)] :: [(String, Integer, Bool)]) of Right p -> cgpKeep p == ["b"] && cgpPrune p == ["a"]; Left _ -> False)
  check "plan-stale-pruned" (case planCasGc 1 10 ([("cur", 10, True), ("old", 99, False)] :: [(String, Integer, Bool)]) of Right p -> cgpPrune p == ["old"] && cgpKeep p == ["cur"]; Left _ -> False); check "plan-bounds-refused" (isL (planCasGc (-1) 10 ([] :: [(String, Integer, Bool)])) && isL (planCasGc 1 0 ([] :: [(String, Integer, Bool)])) && isL (planCasGc 1 1 ([("a", 1, True), ("b", 2, True)] :: [(String, Integer, Bool)])))
  opened <- openPkgCas ForcePRead (dir </> "valid.pkg-cas")
  case opened of
    Left e -> failWith ("positive-open: " ++ show e)
    Right pack -> do
      v1 <- readSectionVerified pack tagSTR
      check "verified-str" (not (isL v1))
      case Map.lookup tagSTR (packSections pack) of
        Nothing -> failWith "no STR toc entry"
        Just e -> do
          s1 <- packSliceVerified pack (teOff e) 8
          check "verified-slice" (case (s1, v1) of (Right s, Right body) -> s == BS.take 8 body; _ -> False)
          s2 <- packSliceVerified pack 0 8
          check "verified-outside-refused" (isL s2); s3 <- readSectionVerified pack 0xDEADBEEF; check "verified-unknown-tag" (isL s3)
      closePack pack
  loaded <- loadCasModuleTarget dir fp1 "jvm" "probe/B" (BS.pack [2]) []
  check "positive-load" (not (isL loaded))
verified :: FilePath -> IO (); verified dir = do
  opened <- openPkgCas ForcePRead (dir </> "pkg.cas")
  case opened of
    Left _ -> putStrLn "OPEN-REFUSED"
    Right pack -> do
      putStrLn "OPEN-ACCEPT"
      case Map.lookup tagSTR (packSections pack) of
        Nothing -> putStrLn "PLAIN-NONE"
        Just e -> do
          plain <- packSlice pack (teOff e) (teLen e)
          putStrLn (case plain of Right b -> "PLAIN-OK " ++ show (BS.length b); Left _ -> "PLAIN-REFUSED")
          ver <- readSectionVerified pack tagSTR
          putStrLn (case ver of Right _ -> "VERIFIED-OK"; Left err -> "VERIFIED-REFUSED " ++ pceReason err)
      closePack pack
gcMode :: FilePath -> String -> String -> IO (); gcMode dir keep scan = do
  r <- gcCasStoreTarget dir fp1 "jvm" (read keep) (read scan)
  case r of
    Left e -> putStrLn ("GC-REFUSED " ++ e)
    Right rep -> putStrLn ("GC-OK scanned=" ++ show (cgrScanned rep) ++ " kept=" ++ intercalate "," (cgrKept rep) ++ " pruned=" ++ intercalate "," (cgrPruned rep) ++ " refused=" ++ intercalate "," (cgrRefused rep))
loadMode :: FilePath -> String -> String -> IO (); loadMode dir unitId byte = do
  r <- loadCasModuleTarget dir fp1 "jvm" unitId (BS.pack [read byte]) []
  putStrLn (case r of Right _ -> "LOAD-OK"; Left e -> "LOAD-REFUSED " ++ e)
main :: IO (); main = do
  (mode : args) <- getArgs
  case mode of
    "setup" -> setup (args !! 0)
    "positives" -> positives (args !! 0)
    "verified" -> verified (args !! 0)
    "gc" -> gcMode (args !! 0) (args !! 1) (args !! 2)
    "load" -> loadMode (args !! 0) (args !! 1) (args !! 2)
    _ -> failWith ("unknown mode " ++ mode)
'''
def run(cmd, timeout=600, inp=None): return subprocess.run(cmd, capture_output=True, timeout=timeout, input=inp)
def build():
    ghc = str(PINNED) if PINNED.is_file() else shutil.which("ghc"); assert ghc, "pinned GHC 9.14 not found"; owned = [MSTG / n for n in ("PkgCasReader.hs", "PkgCasWriter.hs")] + [Path(__file__)]
    if BIN.is_file() and all(BIN.stat().st_mtime >= p.stat().st_mtime for p in owned): return
    BIN.parent.mkdir(parents=True, exist_ok=True); OBJ.mkdir(parents=True, exist_ok=True); src = OBJ / "Harness.hs"; src.write_text(HARNESS, encoding="utf-8")
    dirs = [ROOT / "native-hs/mstg"]; pkgs = [x for p in ("base", "bytestring", "containers", "directory", "filepath", "unix") for x in ("-package", p)]; linkopts = [f"-optl-L{d}" for d in os.environ.get("W272_LINK_DIRS", os.environ.get("LIBRARY_PATH", "")).split(":") if d and Path(d).is_dir()]; sdkroot = os.environ.get("SDKROOT", ""); linkopts += [f"-optl-L{sdkroot}/usr/lib"] if sdkroot and Path(sdkroot, "usr", "lib").is_dir() else []
    r = run([ghc, "--make", "-j4", "-O1", "-Wall", "-Werror", "-Wcompat", "-Wincomplete-uni-patterns", "-Wincomplete-record-updates", "-threaded", "-hide-all-packages", *pkgs, *[f"-i{d}" for d in dirs], *linkopts, "-main-is", "Main", str(src), "-outputdir", str(OBJ), "-o", str(BIN)], 3600)
    assert r.returncode == 0, (r.stdout + r.stderr)[-4000:].decode(errors="ignore")
def harness(*a): r = run([str(BIN), *a], 300); assert r.returncode == 0, r.stderr[-2000:]; return r.stdout.decode()
def str_section(data):
    n = struct.unpack_from("<I", data, 0x78)[0]; rng = [(struct.unpack_from("<I", data, 192 + 64 * i)[0], *struct.unpack_from("<QQ", data, 192 + 64 * i + 8)) for i in range(n)]; return next((o, ln) for t, o, ln in rng if t == 0x20525453)
class CasGcCorruptTriad(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        build(); cls.tmp = Path(tempfile.mkdtemp(prefix="w272-s8b-")); cls.store = cls.tmp / "store"; cls.store.mkdir()
        out = harness("setup", str(cls.store)); assert "SETUP-OK" in out, out; cls.keys = {ln.split()[1]: ln.split()[2] for ln in out.splitlines() if ln.startswith("KEY ")}
        cls.pkg = (cls.store / "valid.pkg-cas").read_bytes()
    @classmethod
    def tearDownClass(cls): shutil.rmtree(cls.tmp, ignore_errors=True)
    def copy_store(self, name):
        d = self.tmp / name; shutil.copytree(self.store, d); return d
    def test_positive_verified_reads_and_bounded_plan(self):
        out = harness("positives", str(self.store))
        for m in ("plan-keep-newest", "plan-tie-hex", "plan-stale-pruned", "plan-bounds-refused", "verified-str", "verified-slice", "verified-outside-refused", "verified-unknown-tag", "positive-load"): self.assertIn("OK " + m, out)
    def test_regression_wiring_symbols(self):
        for f, needles in ((MSTG / "PkgCasReader.hs", ("readSectionVerified", "packSliceVerified", "section-checksum")), (MSTG / "PkgCasWriter.hs", ("planCasGc", "gcCasStore", "gcCasStoreTarget", "cas-gc"))):
            src = f.read_text(encoding="utf-8")
            for n in needles: self.assertIn(n, src, f.name)
        self.assertEqual(find_banned_git_log_s([Path(__file__)]), [])
    def test_negative_tampered_section_verified_read_refuses(self):
        off, ln = str_section(self.pkg); bad = bytearray(self.pkg); bad[off + ln - 1] ^= 0xFF
        d = self.tmp / "tamper"; d.mkdir(); (d / "pkg.cas").write_bytes(bytes(bad))
        out = harness("verified", str(d)); self.assertIn("OPEN-ACCEPT", out); self.assertIn(f"PLAIN-OK {ln}", out); self.assertIn("VERIFIED-REFUSED", out); self.assertNotIn("VERIFIED-OK", out)
    def test_negative_gc_scan_bound_and_corrupt_meta(self):
        d = self.copy_store("gc"); fake = "f" * 64
        for suf, data in ((".pkg-cas", b"junk"), (".meta", b"garbage\n")): (d / (fake + suf)).write_bytes(data)
        out = harness("gc", str(d), "1", "2"); self.assertIn("GC-REFUSED", out); assert all((d / (k + ".pkg-cas")).exists() for k in list(self.keys.values()) + [fake])
        for name, ts in (("A", 1000000), ("B", 2000000), ("OLD", 3000000)): os.utime(d / (self.keys[name] + ".pkg-cas"), (ts, ts))
        out = harness("gc", str(d), "1", "16"); self.assertIn("GC-OK scanned=4", out); self.assertIn(f"kept={self.keys['B']}", out); self.assertIn(fake, out.split("refused=")[1])
        for gone in ("A", "OLD"):
            for suf in (".pkg-cas", ".bmstg", ".hi", ".meta"): self.assertFalse((d / (self.keys[gone] + suf)).exists(), gone + suf)
        for kept_suf in (".pkg-cas", ".bmstg", ".hi", ".meta"): self.assertTrue((d / (self.keys["B"] + kept_suf)).exists(), kept_suf)
        self.assertTrue((d / (fake + ".pkg-cas")).exists())
        print(f"w272 gc kept=B pruned=A,OLD refused=fake scanned=4")
    def test_negative_flipped_bmstg_sidecar_refuses_load(self):
        d = self.copy_store("load"); p = d / (self.keys["B"] + ".bmstg"); data = bytearray(p.read_bytes()); data[-1] ^= 0xFF; p.write_bytes(bytes(data)); out = harness("load", str(d), "probe/B", "2"); self.assertIn("LOAD-REFUSED", out); self.assertIn("bmstg sidecar digest mismatch", out)
if __name__ == "__main__": unittest.main()
