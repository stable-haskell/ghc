#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Goal 0037 w274 INV-COMP-008 cross-host CAS key triad. Regression: keys bound only compiler/RTS/codegen+target, so another triple/RTS-ABI/opt level served stale entries.
Positive (+): each profile component drift derives a different key; same profile hits. Negative (-): invalid profiles and tampered profile meta refuse fail-closed. Obj under .build/w274-s8b/obj.
"""
from __future__ import annotations
import shutil, subprocess, sys, tempfile, unittest
from pathlib import Path
sys.path.insert(0, str(Path(__file__).resolve().parent))
from _jvm_test_cache import find_banned_git_log_s
ROOT = Path(__file__).resolve().parents[2]; MSTG = ROOT / "native-hs/mstg"
BIN = ROOT / ".build/w274-s8b/harness"; OBJ = ROOT / ".build/w274-s8b/obj"
HARNESS = r'''
module Main (main) where
import qualified Data.ByteString as BS
import Data.List (isInfixOf, isPrefixOf)
import Data.Word (Word8)
import PkgCasFormat
import PkgCasHash (sha256)
import PkgCasReader (CasKeyProfile (..), casKeyProfileHash, validCasKeyProfile)
import PkgCasWriter (CasFingerprint (..), casFingerprintBytes, casKeyHex, casSourceKey, casTargetKey, loadCasModule, mkCasFingerprint, mkCasFingerprintWithProfile, storeCasModule, withCasKeyProfile)
import System.Directory (listDirectory)
import System.Environment (getArgs)
import System.Exit (exitFailure)
import System.FilePath ((</>))
import System.IO (hPutStrLn, stderr)
failWith :: String -> IO a; failWith m = hPutStrLn stderr m >> exitFailure
check :: String -> Bool -> IO (); check n ok = if ok then putStrLn ("OK " ++ n) else failWith ("FAIL " ++ n)
isL :: Either a b -> Bool; isL (Left _) = True; isL (Right _) = False
bmBytes :: BS.ByteString; bmBytes = BS.pack [0x42, 0x4D, 0x53, 0x54, 0x47, 0x03, 0x00, 0x00, 42]
prof :: String -> String -> Word8 -> CasKeyProfile; prof t a o = CasKeyProfile t a o
pBase :: CasKeyProfile; pBase = prof "aarch64-apple-darwin" "rts-jvm25-v1" 1
mkFp :: CasKeyProfile -> IO CasFingerprint
mkFp p = case mkCasFingerprintWithProfile "ghc-9.14:e1" "rts:1" "codegen:1" p of Right fp -> pure fp; Left e -> failWith e
keyOf :: CasFingerprint -> BS.ByteString; keyOf fp = casSourceKey fp "probe/A" (BS.pack [1]) []
unitSpec :: CasFingerprint -> PkgCasUnit; unitSpec fp = PkgCasUnit { puUnitId = "probe-1", puWireHash = cfCompiler fp, puCallHash = cfCodegen fp, puRtsHash = cfRts fp, puIfaceHash = sha256 bmBytes, puBackend = 1, puBits = 8, puPurity = 1, puPureProfile = True, puIndefinite = True, puModules = [ModuleSpec "probe" "Main" 1 0 0], puSccs = [SccSpec "probe" "Main" "entry" NsValue KindValue 1 False 0 0 0 1 0 0 [] [] 0 [] (BS.pack [1]) BS.empty (sha256 (BS.pack [1])) (sha256 BS.empty) Nothing], puReexports = [], puCoh = [], puFixities = [], puCodes = [], puHeaders = [], puLibs = [], puHoles = [] }
keys :: IO (); keys = do
  fp <- mkFp pBase; fpT <- mkFp (prof "x86_64-unknown-linux-gnu" "rts-jvm25-v1" 1); fpA <- mkFp (prof "aarch64-apple-darwin" "rts-jvm21-v0" 1); fpO <- mkFp (prof "aarch64-apple-darwin" "rts-jvm25-v1" 2); fp0 <- mkFp (prof "aarch64-apple-darwin" "rts-jvm25-v1" 0); fpS <- mkFp pBase
  let k = keyOf fp
  check "fp-bytes-161" (BS.length (casFingerprintBytes fp) == 161)
  check "same-profile-same-key" (keyOf fpS == k && casKeyHex k == casKeyHex (keyOf fpS))
  check "triple-differs" (keyOf fpT /= k)
  check "rtsabi-differs" (keyOf fpA /= k)
  check "opt-differs" (keyOf fpO /= k && keyOf fp0 /= k && keyOf fp0 /= keyOf fpO)
  check "profile-hash-differs" (casKeyProfileHash pBase /= casKeyProfileHash (prof "x86_64-unknown-linux-gnu" "rts-jvm25-v1" 1))
  check "target-key-opt-differs" (casTargetKey fp "jvm" "probe/A" (BS.pack [1]) [] /= casTargetKey fpO "jvm" "probe/A" (BS.pack [1]) [])
  check "legacy-mk-differs" (keyOf (mkCasFingerprint "ghc-9.14:e1" "rts:1" "codegen:1") /= k)
  check "invalid-empty-triple" (isL (withCasKeyProfile fp (prof "" "rts-jvm25-v1" 1)))
  check "invalid-empty-abi" (isL (withCasKeyProfile fp (prof "aarch64-apple-darwin" "" 1)))
  check "invalid-opt-4" (isL (withCasKeyProfile fp (prof "aarch64-apple-darwin" "rts-jvm25-v1" 4)) && not (validCasKeyProfile (prof "aarch64-apple-darwin" "rts-jvm25-v1" 4)))
  check "valid-opt-0-3" (validCasKeyProfile (prof "aarch64-apple-darwin" "rts-jvm25-v1" 0) && validCasKeyProfile (prof "aarch64-apple-darwin" "rts-jvm25-v1" 3))
  putStrLn ("KEYS-OK base=" ++ casKeyHex k)
roundtrip :: FilePath -> IO (); roundtrip dir = do
  fp <- mkFp pBase; fpO <- mkFp (prof "aarch64-apple-darwin" "rts-jvm25-v1" 2); fpT <- mkFp (prof "x86_64-unknown-linux-gnu" "rts-jvm25-v1" 1); fpA <- mkFp (prof "aarch64-apple-darwin" "rts-jvm21-v0" 1)
  stored <- storeCasModule dir fp "probe/A" (BS.pack [1]) [] bmBytes (BS.pack [7]) (unitSpec fp)
  case stored of Left e -> failWith ("store: " ++ show e); Right _ -> pure ()
  same <- loadCasModule dir fp "probe/A" (BS.pack [1]) []
  check "same-profile-loads" (not (isL same))
  let isMiss r = case r of Left m -> "cas-miss" `isPrefixOf` m; Right _ -> False
  check "other-opt-misses" =<< isMiss <$> loadCasModule dir fpO "probe/A" (BS.pack [1]) []
  check "other-triple-misses" =<< isMiss <$> loadCasModule dir fpT "probe/A" (BS.pack [1]) []
  check "other-abi-misses" =<< isMiss <$> loadCasModule dir fpA "probe/A" (BS.pack [1]) []
  putStrLn "ROUNDTRIP-OK"
tamper :: FilePath -> IO (); tamper dir = do
  fp <- mkFp pBase
  stored <- storeCasModule dir fp "probe/A" (BS.pack [1]) [] bmBytes (BS.pack [7]) (unitSpec fp)
  case stored of Left e -> failWith ("store: " ++ show e); Right _ -> pure ()
  names <- listDirectory dir
  case [n | n <- names, ".meta" `isInfixOf` n] of
    [] -> failWith "no meta sidecar"
    (n : _) -> do
      let path = dir </> n
      raw <- BS.readFile path
      text <- case utf8Decode raw of Left e -> failWith (show e); Right t -> pure t
      BS.writeFile path (utf8Encode (unlines (map scrub (lines text))))
      loaded <- loadCasModule dir fp "probe/A" (BS.pack [1]) []
      check "tampered-triple-refused" (case loaded of Left m -> "key-profile" `isInfixOf` m; Right _ -> False)
      putStrLn "TAMPER-OK"
  where
    scrub line = if "triple " `isPrefixOf` line then "triple " ++ replicate 64 '0' else line
main :: IO (); main = do
  (mode : args) <- getArgs
  case mode of
    "keys" -> keys
    "roundtrip" -> roundtrip (args !! 0)
    "tamper" -> tamper (args !! 0)
    _ -> failWith ("unknown mode " ++ mode)
'''
def run(cmd, timeout=600):
    return subprocess.run(cmd, capture_output=True, timeout=timeout)
def build():
    ghc = shutil.which("ghc"); assert ghc, "GHC 9.14 not on PATH"
    owned = [MSTG / n for n in ("PkgCasReader.hs", "PkgCasWriter.hs", "PkgCasHash.hs", "PkgCasFormat.hs")] + [Path(__file__)]
    if BIN.is_file() and all(BIN.stat().st_mtime >= p.stat().st_mtime for p in owned):
        return
    BIN.parent.mkdir(parents=True, exist_ok=True); OBJ.mkdir(parents=True, exist_ok=True)
    src = OBJ / "Harness.hs"; src.write_text(HARNESS, encoding="utf-8")
    pkgs = [x for p in ("base", "bytestring", "containers", "directory", "filepath", "unix") for x in ("-package", p)]
    r = run([ghc, "--make", "-j2", "-O1", "-Wall", "-Werror", "-Wcompat", "-Wincomplete-uni-patterns", "-Wincomplete-record-updates", "-threaded", "-hide-all-packages", *pkgs, f"-i{MSTG}", "-main-is", "Main", str(src), "-outputdir", str(OBJ), "-o", str(BIN)], 3600)
    assert r.returncode == 0, (r.stdout + r.stderr)[-4000:].decode(errors="ignore")
def harness(*a):
    r = run([str(BIN), *a], 600); assert r.returncode == 0, r.stderr[-3000:]; return r.stdout.decode()
class CasCrossHostKeyTriad(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        build(); cls.tmp = Path(tempfile.mkdtemp(prefix="w274-s8b-"))
    @classmethod
    def tearDownClass(cls):
        shutil.rmtree(cls.tmp, ignore_errors=True)
    def test_positive_profile_components_bind_keys(self):
        out = harness("keys")
        for m in ("fp-bytes-161", "same-profile-same-key", "triple-differs", "rtsabi-differs", "opt-differs", "profile-hash-differs", "target-key-opt-differs", "legacy-mk-differs", "valid-opt-0-3"):
            self.assertIn("OK " + m, out)
        base = [ln.split("base=")[1] for ln in out.splitlines() if ln.startswith("KEYS-OK")][0]
        self.assertEqual(len(base), 64)
    def test_regression_same_profile_loads_other_profile_misses(self):
        d = self.tmp / "rt"; out = harness("roundtrip", str(d))
        for m in ("same-profile-loads", "other-opt-misses", "other-triple-misses", "other-abi-misses"):
            self.assertIn("OK " + m, out)
        self.assertIn("ROUNDTRIP-OK", out)
    def test_negative_invalid_profile_and_tampered_meta_refuse(self):
        out = harness("keys")
        for m in ("invalid-empty-triple", "invalid-empty-abi", "invalid-opt-4"):
            self.assertIn("OK " + m, out)
        out2 = harness("tamper", str(self.tmp / "tp"))
        self.assertIn("OK tampered-triple-refused", out2)
    def test_regression_wiring_symbols(self):
        for f, needles in ((MSTG / "PkgCasReader.hs", ("casKeyProfileHash", "checkCasMetaProfile", "validCasKeyProfile")), (MSTG / "PkgCasWriter.hs", ("cfTriple", "cfRtsAbi", "cfOptLevel", "pkg-cas-key/2", "mkCasFingerprintWithProfile"))):
            src = f.read_text(encoding="utf-8")
            for n in needles:
                self.assertIn(n, src, f.name)
        self.assertEqual(find_banned_git_log_s([Path(__file__)]), [])
if __name__ == "__main__":
    unittest.main()
