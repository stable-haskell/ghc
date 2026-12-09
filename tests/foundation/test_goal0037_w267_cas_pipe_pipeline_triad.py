#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Goal 0037 w267-10 CAS+pipe pipeline triad (INV-QUAL-007).

Regression: the in-memory CAS keyed only on canonical module bytes
and the cached compile had no epoch/target binding, so a stale-epoch
or cross-target artifact could be served as a hit.
Positive (+): epoch-cached compile and the composable .bmstg pipe
(--dump-mstg-stdout | --from-mstg) reproduce byte-identical verified
.jar/.dll/.bc/.wasm artifacts; .pkg-cas store/load round-trips.
Negative (-): stale epoch and wrong target derive different keys
(miss, never a serve), corrupt cached bytes fail the magic check,
flipped-magic/truncated .bmstg and flipped .pkg-cas sidecars fail
closed. Obj dir under .build/w267-10/obj; no build lock wrapping.
"""
from __future__ import annotations
import shutil, subprocess, sys, tempfile, unittest
from pathlib import Path
sys.path.insert(0, str(Path(__file__).resolve().parent))
from _jvm_test_cache import find_banned_git_log_s
ROOT = Path(__file__).resolve().parents[2]
MSTG = ROOT / "native-hs/mstg"
BIN = ROOT / ".build/w267-10/harness"
OBJ = ROOT / ".build/w267-10/obj"
PINNED = Path("/nix/store/yvg3dxx4hl7dn6r0m4vxzvgdw80zngyi-ghc-jvm-native-oracle-9.14/bin/ghc")
HARNESS = r'''
module Main (main) where
import qualified Data.ByteString as BS
import MstgAst
import MstgCodec (freezeBinary)
import PkgCasFormat
import PkgCasHash (sha256)
import PkgCasWriter (CasFingerprint(..), CasLoaded(..), CasStoreResult(..), casKeyHex, loadCasModule, mkCasFingerprint, storeCasModule, targetCasFingerprint)
import StgMultiTargetPipeline
import System.Environment (getArgs)
import System.Exit (exitFailure)
import System.FilePath ((</>))
import System.IO (hPutStrLn, stderr)
failWith :: String -> IO a; failWith m = hPutStrLn stderr m >> exitFailure
entryB :: MstgBinder; entryB = MstgBinder (MstgIdent (Just "probe") (Just "Main") "v" "entry" Nothing Nothing) [MstgRep "int"] (Just False)
mod1 :: MstgModule; mod1 = MstgModule "probe" "Main" "jvm25" "3.0" [] [] [] [] []
  [MBindGroup False [MstgBind entryB (MClosure "updatable" "dont-care" [] [] (MLit (NumberLit "int" "42")) (Just [MstgRep "int"]) Nothing)]]
opts :: PipelineOpts; opts = PipelineOpts "entry" [TargetJvmJar, TargetCilDll, TargetLlvmBc, TargetWasmGc] False False
fpOf :: String -> CasFingerprint; fpOf e = mkCasFingerprint ("ghc-9.14:" ++ e) "rts:1" "codegen:1"
writeArts :: FilePath -> [TargetArtifact] -> IO (); writeArts dir arts = mapM_ (\(TargetArtifact t b _) -> BS.writeFile (dir </> ("a" ++ targetSuffix t)) b) arts
both :: String -> Either String a -> IO a; both label run = case run of Left e -> failWith (label ++ ": " ++ e); Right x -> return x
main :: IO (); main = do
  (mode : args) <- getArgs
  case mode of
    "direct" -> do arts <- both "direct" (compileModulesToTargets opts [mod1]); writeArts (args !! 0) arts
    "cached" -> do
      let fp = fpOf (args !! 1)
      (cold, c1) <- both "cold" (compileModulesToTargetsCached fp emptyEpochCache opts [mod1])
      (warm, _) <- both "warm" (compileModulesToTargetsCached fp c1 opts [mod1])
      if map taBytes warm == map taBytes cold && map taTarget warm == map taTarget cold
        then writeArts (args !! 0) warm >> putStrLn "warm-hit-identical"
        else failWith "warm cache bytes differ from cold"
    "pipe" -> do
      bm <- both "dump" (dumpBmstgStdout opts [mod1])
      BS.writeFile (args !! 0 </> "pipe.bmstg") bm
      arts <- both "pipe" (compileBmstgToTargets opts [bm])
      writeArts (args !! 0) arts
      if BS.take 8 bm == BS.pack [0x42,0x4D,0x53,0x54,0x47,0x03,0x00,0x00] then putStrLn "bmstg-magic-ok" else failWith "bmstg magic"
    "neg" -> do
      let fp1 = fpOf "e1"; fp2 = fpOf "e2"; bm = freezeBinary mod1
          keys = [epochCacheKey fp1 TargetJvmJar opts mod1, epochCacheKey fp1 TargetLlvmBc opts mod1, epochCacheKey fp2 TargetJvmJar opts mod1]
      check "epoch-target-keys-distinct" (keys !! 0 /= keys !! 1 && keys !! 0 /= keys !! 2 && keys !! 1 /= keys !! 2)
      check "stale-epoch-key-differs" (epochCacheKey fp2 TargetJvmJar opts mod1 /= epochCacheKey fp1 TargetJvmJar opts mod1)
      check "wrong-target-magic-refused" (eitherOf (const True) (const False) (verifyArtifactMagic TargetLlvmBc (BS.pack [0x50,0x4B,0x03,0x04])))
      check "bad-bmstg-magic-refused" (isLeft (compileBmstgToTargets opts [BS.pack [0x58,0x58,0x58,0x58] `BS.append` BS.drop 4 bm]))
      check "truncated-bmstg-refused" (isLeft (compileBmstgToTargets opts [BS.take (BS.length bm - 3) bm]))
      let fpT = targetCasFingerprint fp1 "jvm-jar"
          unit = PkgCasUnit { puUnitId = "probe-1", puWireHash = cfCompiler fpT, puCallHash = cfCodegen fpT, puRtsHash = cfRts fpT, puIfaceHash = sha256 bm, puBackend = 1, puBits = 8, puPurity = 1, puPureProfile = True, puIndefinite = True, puModules = [ModuleSpec "probe" "Main" 1 0 0], puSccs = [SccSpec "probe" "Main" "entry" NsValue KindValue 1 False 0 0 0 1 0 0 [] [] 0 [] (BS.pack [1]) BS.empty (sha256 (BS.pack [1])) (sha256 BS.empty) Nothing], puReexports = [], puCoh = [], puFixities = [], puCodes = [], puHeaders = [], puLibs = [], puHoles = [] }
          src = BS.pack [42]
      stored <- storeCasModule (args !! 0) fpT "probe/Main" src [] bm (BS.pack [7]) unit
      case stored of
        Left e -> failWith ("pkgcas-store: " ++ show e)
        Right res -> do
          loaded <- loadCasModule (args !! 0) fpT "probe/Main" src []
          case loaded of
            Left e -> failWith ("pkgcas-load: " ++ e)
            Right cl -> check "pkgcas-roundtrip" (clBmstg cl == bm)
          stale <- loadCasModule (args !! 0) (targetCasFingerprint fp1 "llvm-bc") "probe/Main" src []
          check "pkgcas-wrong-target-miss" (isLeft stale)
          BS.writeFile (args !! 0 </> (casKeyHex (csrKey res) ++ ".bmstg")) (BS.pack [0x58] `BS.append` BS.drop 1 bm)
          flipped <- loadCasModule (args !! 0) fpT "probe/Main" src []
          check "pkgcas-flipped-sidecar-refused" (isLeft flipped)
    _ -> failWith ("unknown mode " ++ mode)
  where
    isLeft (Left _) = True; isLeft (Right _) = False
    eitherOf f _ (Left x) = f x; eitherOf _ g (Right y) = g y
    check name ok = if ok then putStrLn ("NEG-OK " ++ name) else failWith ("NEG-FAIL " ++ name)
'''
def run(cmd, timeout=1200, inp=None):
    return subprocess.run(cmd, capture_output=True, timeout=timeout, input=inp)
def build():
    ghc = str(PINNED) if PINNED.is_file() else shutil.which("ghc")
    assert ghc, "pinned GHC 9.14 not found"
    owned = [MSTG / n for n in ("StgMultiTargetPipeline.hs", "UnifiedMstgPhasePipe.hs", "PkgCasWriter.hs", "PkgCasReader.hs")] + [Path(__file__)]
    if BIN.is_file() and all(BIN.stat().st_mtime >= p.stat().st_mtime for p in owned):
        return
    BIN.parent.mkdir(parents=True, exist_ok=True); OBJ.mkdir(parents=True, exist_ok=True)
    src = OBJ / "Harness.hs"; src.write_text(HARNESS, encoding="utf-8")
    dirs = [ROOT / "native-hs" / d for d in ("mstg", "clr", "codegen", "declscc", "jstg", "llvm", "wasmgc")]
    pkgs = [x for p in ("base", "bytestring", "containers", "directory", "filepath", "unix") for x in ("-package", p)]
    r = run([ghc, "--make", "-j4", "-O1", "-Wall", "-Werror", "-threaded", "-hide-all-packages", *pkgs,
             *[f"-i{d}" for d in dirs], "-main-is", "Main", str(src), "-outputdir", str(OBJ), "-o", str(BIN)], 3600)
    assert r.returncode == 0, (r.stdout + r.stderr)[-4000:].decode(errors="ignore")
class CasPipeTriad(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        build(); cls.tmp = Path(tempfile.mkdtemp(prefix="w267-10-"))
    def arts(self, sub):
        d = self.tmp / sub; d.mkdir(parents=True, exist_ok=True); return d
    def harness(self, *a):
        r = run([str(BIN), *a], 600); self.assertEqual(r.returncode, 0, r.stderr[-2000:]); return r
    def test_positive_direct_cached_pipe_identical(self):
        magic = {"a.jar": b"PK\x03\x04", "a.dll": b"MZ", "a.bc": b"BC\xc0\xde", "a.wasm": b"\x00asm"}
        for mode, extra in (("direct", []), ("cached", ["e1"]), ("pipe", [])):
            d = self.arts(mode); self.harness(mode, str(d), *extra)
            for name, m in magic.items():
                data = (d / name).read_bytes(); self.assertEqual(data[:len(m)], m, name)
        for name in magic:
            self.assertEqual((self.tmp / "direct" / name).read_bytes(), (self.tmp / "cached" / name).read_bytes(), name)
            self.assertEqual((self.tmp / "direct" / name).read_bytes(), (self.tmp / "pipe" / name).read_bytes(), name)
        self.assertTrue((self.tmp / "pipe" / "pipe.bmstg").read_bytes().startswith(b"BMSTG\x03\x00\x00"))
    def test_regression_keys_bind_epoch_and_target(self):
        for f, needles in ((MSTG / "PkgCasWriter.hs", ("targetCasFingerprint", "casTargetKey")),
                           (MSTG / "StgMultiTargetPipeline.hs", ("epochCacheKey", "compileModulesToTargetsCached", "compileBmstgToTargets", "verifyArtifactMagic")),
                           (MSTG / "UnifiedMstgPhasePipe.hs", ("decodeBmstgBytesChecked", "casEpochKey", "--dump-mstg-stdout", "--from-mstg")),
                           (MSTG / "PkgCasReader.hs", ("checkPackTarget",))):
            src = f.read_text(encoding="utf-8")
            for n in needles: self.assertIn(n, src, f.name)
        self.assertEqual(find_banned_git_log_s([Path(__file__)]), [])
    def test_negative_stale_corrupt_wrong_target(self):
        d = self.arts("neg"); d.mkdir(exist_ok=True)
        r = self.harness("neg", str(d))
        for marker in (b"NEG-OK epoch-target-keys-distinct", b"NEG-OK stale-epoch-key-differs",
                       b"NEG-OK wrong-target-magic-refused", b"NEG-OK bad-bmstg-magic-refused",
                       b"NEG-OK truncated-bmstg-refused", b"NEG-OK pkgcas-roundtrip",
                       b"NEG-OK pkgcas-wrong-target-miss", b"NEG-OK pkgcas-flipped-sidecar-refused"):
            self.assertIn(marker, r.stdout)
if __name__ == "__main__":
    unittest.main()
