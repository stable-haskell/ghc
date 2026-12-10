#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Goal 0037 w273 INV-COMP-008 concurrent CAS lock + atomic-rename triad. Regression: pid-only staging collided between same-process threads, and store/load raced (pkg present, meta absent -> good entry refused).
Positive (+): concurrent same-key stores/loads never refuse, same-out installs are whole builds, no staging leftovers. Negative (-): flipped bmstg, wrong fingerprint, tampered section all refuse. Obj under .build/w273-s8c/obj.
"""
from __future__ import annotations
import os, shutil, struct, subprocess, sys, tempfile, unittest
from pathlib import Path
sys.path.insert(0, str(Path(__file__).resolve().parent))
from _jvm_test_cache import find_banned_git_log_s
ROOT = Path(__file__).resolve().parents[2]; MSTG = ROOT / "native-hs/mstg"
BIN = ROOT / ".build/w273-s8c/harness"; OBJ = ROOT / ".build/w273-s8c/obj"
PINNED = Path("/nix/store/yvg3dxx4hl7dn6r0m4vxzvgdw80zngyi-ghc-jvm-native-oracle-9.14/bin/ghc")
HARNESS = r'''
module Main (main) where
import Control.Concurrent (forkIO, threadDelay)
import Control.Concurrent.MVar (newEmptyMVar, putMVar, takeMVar)
import Control.Exception (SomeException, try)
import Data.IORef (atomicModifyIORef', newIORef, readIORef, writeIORef)
import qualified Data.ByteString as BS
import qualified Data.Map.Strict as Map
import Data.Bits (xor)
import Data.List (isInfixOf, isPrefixOf)
import PkgCasFormat
import PkgCasHash (sha256)
import PkgCasReader (MmapMode(..), TocEntry(..), closePack, openPkgCas, packSections, packSlice, readSectionVerified, verifyPackFull)
import PkgCasWriter (CasFingerprint(..), CasStoreResult(..), buildPkgCas, loadCasModuleTarget, mkCasFingerprint, storeCasModuleTarget, targetCasFingerprint, writePkgCas)
import System.Directory (doesFileExist, listDirectory)
import System.Environment (getArgs)
import System.Exit (exitFailure)
import System.FilePath ((</>))
import System.IO (hPutStrLn, stderr)
failWith :: String -> IO a; failWith m = hPutStrLn stderr m >> exitFailure
bmBytes :: BS.ByteString; bmBytes = BS.pack [0x42, 0x4D, 0x53, 0x54, 0x47, 0x03, 0x00, 0x00, 42]
fp1 :: CasFingerprint; fp1 = mkCasFingerprint "ghc-9.14:e1" "rts:1" "codegen:1"
isL :: Either a b -> Bool; isL (Left _) = True; isL (Right _) = False
check :: String -> Bool -> IO (); check name ok = if ok then putStrLn ("OK " ++ name) else failWith ("FAIL " ++ name)
unitSpec :: CasFingerprint -> BS.ByteString -> String -> PkgCasUnit; unitSpec fp bm uid = PkgCasUnit { puUnitId = uid, puWireHash = cfCompiler fp, puCallHash = cfCodegen fp, puRtsHash = cfRts fp, puIfaceHash = sha256 bm, puBackend = 1, puBits = 8, puPurity = 1, puPureProfile = True, puIndefinite = True, puModules = [ModuleSpec "probe" "Main" 1 0 0], puSccs = [SccSpec "probe" "Main" "entry" NsValue KindValue 1 False 0 0 0 1 0 0 [] [] 0 [] (BS.pack [1]) BS.empty (sha256 (BS.pack [1])) (sha256 BS.empty) Nothing], puReexports = [], puCoh = [], puFixities = [], puCodes = [], puHeaders = [], puLibs = [], puHoles = [] }
storeOnce :: FilePath -> IO (Either PkgCasError CasStoreResult)
storeOnce dir = storeCasModuleTarget dir fp1 "jvm" "probe/A" (BS.pack [1]) [] bmBytes (BS.pack [7]) (unitSpec (targetCasFingerprint fp1 "jvm") bmBytes "probe-1")
race :: FilePath -> IO (); race dir = do
  let storeDir = dir </> "store"; out = dir </> "out.pkg-cas"
      tfp = targetCasFingerprint fp1 "jvm"
      unitA = unitSpec tfp bmBytes "probe-1"; unitB = unitSpec tfp bmBytes "probe-2"
  bytesA <- case buildPkgCas unitA of Left e -> failWith (show e); Right (b, _) -> pure b
  bytesB <- case buildPkgCas unitB of Left e -> failWith (show e); Right (b, _) -> pure b
  started <- newIORef (0 :: Int); goRef <- newIORef False; bad <- newIORef ([] :: [String]); good <- newIORef (0 :: Int); miss <- newIORef (0 :: Int); done <- newEmptyMVar
  let bump r = atomicModifyIORef' r (\n -> (n + 1, ()))
      noteBad m = atomicModifyIORef' bad (\es -> (m : es, ()))
      waitGo = do g <- readIORef goRef; if g then pure () else threadDelay 200 >> waitGo
      worker body = forkIO $ do
        atomicModifyIORef' started (\n -> (n + 1, ()))
        r <- try (waitGo >> body) :: IO (Either SomeException ())
        case r of Left e -> noteBad ("worker-exc: " ++ show e); Right () -> pure ()
        putMVar done ()
      storeWork = do r <- storeOnce storeDir; case r of Left e -> noteBad ("store: " ++ show e); Right _ -> bump good
      loadWork = mapM_ (\_ -> do r <- loadCasModuleTarget storeDir fp1 "jvm" "probe/A" (BS.pack [1]) []; case r of Right _ -> bump good; Left msg | "cas-miss" `isPrefixOf` msg -> bump miss; Left msg -> noteBad ("load: " ++ msg)) [1 .. 25 :: Int]
      writeWork u = mapM_ (\_ -> do r <- writePkgCas out u; case r of Left e -> noteBad ("writePkgCas: " ++ show e); Right () -> bump good) [1 .. 8 :: Int]
      nWorkers = 10 + 10 + 8
  mapM_ (\_ -> worker storeWork) [1 .. 10 :: Int]
  mapM_ (\_ -> worker loadWork) [1 .. 10 :: Int]
  mapM_ (\i -> worker (writeWork (if odd i then unitA else unitB))) [1 .. 8 :: Int]
  let waitStarted = do n <- readIORef started; if n >= nWorkers then pure () else threadDelay 200 >> waitStarted
  waitStarted; writeIORef goRef True
  mapM_ (\_ -> takeMVar done) [1 .. nWorkers]
  bads <- readIORef bad; goods <- readIORef good; misses <- readIORef miss
  finals <- BS.readFile out
  check "no-bad-results" (null bads)
  check "stores-and-loads-ok" (goods >= 10 + 8 * 8)
  check "final-is-one-whole-build" (finals == bytesA || finals == bytesB)
  opened <- openPkgCas ForcePRead out
  case opened of
    Left e -> failWith ("final-open: " ++ show e)
    Right pack -> do v <- verifyPackFull pack; closePack pack; check "final-verifies" (not (isL v))
  leftovers <- listDirectory dir
  check "no-staging-leftovers" (not (any (".tmp." `isInfixOf`) leftovers))
  putStrLn ("RACE-OK goods=" ++ show goods ++ " misses=" ++ show misses ++ " bads=" ++ show (length bads))
negative :: FilePath -> IO (); negative dir = do
  r0 <- storeOnce dir; case r0 of Left e -> failWith ("neg-store: " ++ show e); Right _ -> pure ()
  bmPath <- listDirectory dir >>= \names -> case [n | n <- names, ".bmstg" `isInfixOf` n, not ("tmp" `isInfixOf` n)] of (n : _) -> pure (dir </> n); [] -> failWith "no bmstg sidecar"
  raw <- BS.readFile bmPath; BS.writeFile bmPath (BS.init raw `BS.append` BS.pack [BS.last raw `xor` 0xFF])
  loaded <- loadCasModuleTarget dir fp1 "jvm" "probe/A" (BS.pack [1]) []
  check "flipped-bmstg-refused" (case loaded of Left m -> "bmstg sidecar digest mismatch" `isInfixOf` m; Right _ -> False)
  wrong <- storeCasModuleTarget dir fp1 "jvm" "probe/W" (BS.pack [9]) [] bmBytes (BS.pack [3]) (unitSpec fp1 bmBytes "probe-wrong")
  check "wrong-fingerprint-store-refused" (isL wrong)
  haveEntry <- doesFileExist bmPath; check "entry-untouched" haveEntry
verified :: FilePath -> IO (); verified path = do
  opened <- openPkgCas ForcePRead path
  case opened of
    Left e -> putStrLn ("OPEN-REFUSED " ++ pceReason e)
    Right pack -> do
      putStrLn "OPEN-ACCEPT"
      _ <- case Map.lookup tagSTR (packSections pack) of
        Nothing -> putStrLn "PLAIN-NONE"
        Just e -> do p <- packSlice pack (teOff e) (teLen e); putStrLn (case p of Right b -> "PLAIN-OK " ++ show (BS.length b); Left _ -> "PLAIN-REFUSED")
      v <- readSectionVerified pack tagSTR
      putStrLn (case v of Right _ -> "VERIFIED-OK"; Left err -> "VERIFIED-REFUSED " ++ pceReason err)
      closePack pack
setupPack :: FilePath -> IO (); setupPack path = do
  r <- writePkgCas path (unitSpec (targetCasFingerprint fp1 "jvm") bmBytes "probe-1")
  case r of Left e -> failWith (show e); Right () -> putStrLn "SETUP-OK"
main :: IO (); main = do
  (mode : args) <- getArgs
  case mode of
    "race" -> race (args !! 0)
    "negative" -> negative (args !! 0)
    "verified" -> verified (args !! 0)
    "setuppack" -> setupPack (args !! 0)
    _ -> failWith ("unknown mode " ++ mode)
'''
def run(cmd, timeout=600, inp=None): return subprocess.run(cmd, capture_output=True, timeout=timeout, input=inp)
def build():
    ghc = str(PINNED) if PINNED.is_file() else shutil.which("ghc"); assert ghc, "pinned GHC 9.14 not found"; owned = [MSTG / n for n in ("PkgCasReader.hs", "PkgCasWriter.hs")] + [Path(__file__)]
    if BIN.is_file() and all(BIN.stat().st_mtime >= p.stat().st_mtime for p in owned): return
    BIN.parent.mkdir(parents=True, exist_ok=True); OBJ.mkdir(parents=True, exist_ok=True); src = OBJ / "Harness.hs"; src.write_text(HARNESS, encoding="utf-8")
    dirs = [ROOT / "native-hs/mstg"]; pkgs = [x for p in ("base", "bytestring", "containers", "directory", "filepath", "unix") for x in ("-package", p)]; linkopts = [f"-optl-L{d}" for d in os.environ.get("W273_LINK_DIRS", os.environ.get("LIBRARY_PATH", "")).split(":") if d and Path(d).is_dir()]; sdkroot = os.environ.get("SDKROOT", ""); linkopts += [f"-optl-L{sdkroot}/usr/lib"] if sdkroot and Path(sdkroot, "usr", "lib").is_dir() else []
    r = run([ghc, "--make", "-j4", "-O1", "-Wall", "-Werror", "-Wcompat", "-Wincomplete-uni-patterns", "-Wincomplete-record-updates", "-threaded", "-hide-all-packages", *pkgs, *[f"-i{d}" for d in dirs], *linkopts, "-main-is", "Main", str(src), "-outputdir", str(OBJ), "-o", str(BIN)], 3600)
    assert r.returncode == 0, (r.stdout + r.stderr)[-4000:].decode(errors="ignore")
def harness(*a): r = run([str(BIN), *a, "+RTS", "-N4"], 600); assert r.returncode == 0, r.stderr[-3000:]; return r.stdout.decode()
def str_section(data):
    n = struct.unpack_from("<I", data, 0x78)[0]; rng = [(struct.unpack_from("<I", data, 192 + 64 * i)[0], *struct.unpack_from("<QQ", data, 192 + 64 * i + 8)) for i in range(n)]; return next((o, ln) for t, o, ln in rng if t == 0x20525453)
class CasConcurrentLockTriad(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        build(); cls.tmp = Path(tempfile.mkdtemp(prefix="w273-s8c-"))
    @classmethod
    def tearDownClass(cls): shutil.rmtree(cls.tmp, ignore_errors=True)
    def test_positive_concurrent_store_load_rename(self):
        d = self.tmp / "race"; (d / "store").mkdir(parents=True); out = harness("race", str(d))
        [self.assertIn("OK " + m, out) for m in ("no-bad-results", "stores-and-loads-ok", "final-is-one-whole-build", "final-verifies", "no-staging-leftovers")]
        self.assertIn("RACE-OK goods=", out); self.assertIn("bads=0", out); self.assertEqual(list(d.rglob("*tmp*")), [])
    def test_regression_wiring_symbols(self):
        for f, needles in ((MSTG / "PkgCasReader.hs", ("heap snapshot identity", "size changed after mmap")), (MSTG / "PkgCasWriter.hs", ("c_flock", "withEntryLock", "stagingSeq"))):
            src = f.read_text(encoding="utf-8")
            for n in needles: self.assertIn(n, src, f.name)
        self.assertEqual(find_banned_git_log_s([Path(__file__)]), [])
    def test_negative_flipped_bmstg_and_wrong_fingerprint(self):
        d = self.tmp / "neg"; d.mkdir(); out = harness("negative", str(d))
        [self.assertIn("OK " + m, out) for m in ("flipped-bmstg-refused", "wrong-fingerprint-store-refused", "entry-untouched")]
    def test_negative_tampered_section_verified_read_refuses(self):
        d = self.tmp / "tamper"; d.mkdir(); p = d / "pkg.cas"; self.assertIn("SETUP-OK", harness("setuppack", str(p)))
        data = bytearray(p.read_bytes()); off, ln = str_section(bytes(data)); data[off + ln - 1] ^= 0xFF; p.write_bytes(bytes(data)); out = harness("verified", str(p))
        self.assertIn("OPEN-ACCEPT", out); self.assertIn(f"PLAIN-OK {ln}", out); self.assertIn("VERIFIED-REFUSED", out); self.assertNotIn("VERIFIED-OK", out)
if __name__ == "__main__": unittest.main()
