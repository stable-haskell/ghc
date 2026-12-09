#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Goal 0037 w268-10 composable pipe triad (INV-QUAL-007).
Regression: only --dump-*-stdout spellings existed; `--dump-bmstg -`,
`--from-mstg -`, `--to-target={jvm,llvm-bc,wasmgc,clr}` were refused,
re-entry/dump did not deterministically lint, no target CAS wrapper.
Positive (+): direct == dump-to-stdout | from-stdin per target
(byte-identical jar/dll/bc/wasm); CAS target round-trip is exact.
Negative (-): bad --to-target/operands, empty/truncated/trailing/
flipped streams, lint-dirty re-entry, wrong/empty CAS target fail
closed. Obj under .build/w268-10/obj; no build lock wrapping.
"""
from __future__ import annotations
import shutil, subprocess, sys, tempfile, unittest
from pathlib import Path
sys.path.insert(0, str(Path(__file__).resolve().parent))
from _jvm_test_cache import find_banned_git_log_s
ROOT = Path(__file__).resolve().parents[2]
MSTG = ROOT / "native-hs/mstg"
BIN = ROOT / ".build/w268-10/harness"
OBJ = ROOT / ".build/w268-10/obj"
PINNED = Path("/nix/store/yvg3dxx4hl7dn6r0m4vxzvgdw80zngyi-ghc-jvm-native-oracle-9.14/bin/ghc")
HARNESS = r'''
module Main (main) where
import qualified Data.ByteString as BS
import MstgAst
import MstgCodec (freezeBinary)
import PkgCasFormat
import PkgCasHash (sha256)
import PkgCasReader (MmapMode(..), closePack, openPkgCas, verifyPackBmstg)
import PkgCasWriter (CasFingerprint(..), CasLoaded(..), loadCasModuleTarget, mkCasFingerprint, storeCasModuleTarget, targetCasFingerprint)
import StgMultiTargetPipeline
import UnifiedMstgPhasePipe (StagePipeOpts(..), decodeBmstgStreamChecked, encodeBmstgBytes, parseStagePipeArgs, readBmstgStdinChecked, writeBmstgStdoutBytes, writeBytesStdout)
import System.Environment (getArgs)
import System.Exit (exitFailure)
import System.FilePath ((</>))
import System.IO (hPutStrLn, stderr)
failWith :: String -> IO a; failWith m = hPutStrLn stderr m >> exitFailure
entryB :: MstgBinder; entryB = MstgBinder (MstgIdent (Just "probe") (Just "Main") "v" "entry" Nothing Nothing) [MstgRep "int"] (Just False)
bind1 :: MstgBind; bind1 = MstgBind entryB (MClosure "updatable" "dont-care" [] [] (MLit (NumberLit "int" "42")) (Just [MstgRep "int"]) Nothing)
mod1 :: MstgModule; mod1 = MstgModule "probe" "Main" "jvm25" "3.0" [] [] [] [] [] [MBindGroup False [bind1]]
dupMod :: MstgModule; dupMod = mod1 {mstgItems = [MBindGroup False [bind1, bind1]]}
opts :: PipelineOpts; opts = PipelineOpts "entry" [TargetJvmJar, TargetCilDll, TargetLlvmBc, TargetWasmGc] False False
fp1 :: CasFingerprint; fp1 = mkCasFingerprint "ghc-9.14:e1" "rts:1" "codegen:1"
writeArts :: FilePath -> [TargetArtifact] -> IO (); writeArts dir arts = mapM_ (\(TargetArtifact t b _) -> BS.writeFile (dir </> ("a" ++ targetSuffix t)) b) arts
both :: String -> Either String a -> IO a; both l r = case r of Left e -> failWith (l ++ ": " ++ e); Right x -> return x
tgts :: [MultiTarget]; tgts = [TargetJvmJar, TargetCilDll, TargetLlvmBc, TargetWasmGc]
main :: IO (); main = do
  (mode : args) <- getArgs
  case mode of
    "direct" -> do arts <- both "direct" (compileModulesToTargets opts [mod1]); writeArts (args !! 0) arts
    "pipe" -> do
      bm <- both "dump" (dumpBmstgStdout opts [mod1])
      arts <- mapM (\t -> TargetArtifact t <$> both "stream" (compileBmstgStreamToTarget opts t bm) <*> pure mod1) tgts
      writeArts (args !! 0) arts; BS.writeFile (args !! 0 </> "pipe.bmstg") bm
    "dumpstdout" -> do bm <- both "dump" (dumpBmstgStdout opts [mod1]); writeBmstgStdoutBytes bm
    "fromstdin" -> do
      t <- both "target" (parsePipeTarget (args !! 0))
      mmRes <- readBmstgStdinChecked; mm <- both "stdin" mmRes
      bytes <- both "stream" (compileBmstgStreamToTarget opts t (encodeBmstgBytes mm))
      writeBytesStdout bytes
    "neg" -> do
      let bm = freezeBinary mod1
      check "pipe-target-aliases" (parsePipeTarget "jvm" == Right TargetJvmJar && parsePipeTarget "clr" == Right TargetCilDll && parsePipeTarget "llvm-bc" == Right TargetLlvmBc && parsePipeTarget "wasmgc" == Right TargetWasmGc)
      check "pipe-target-all-refused" (isLeft (parsePipeTarget "all") && isLeft (parsePipeTarget "") && isLeft (parsePipeTarget "bogus"))
      case parseStagePipeArgs ["--from-mstg", "-", "--to-target=jvm", "--dump-bmstg", "-"] of
        Right (spo, paths) -> check "dash-stage-flags" (spoFromMstgStdout spo && spoDumpBinary spo && spoToTarget spo == Just "jvm" && null paths)
        Left e -> failWith ("dash-stage-flags: " ++ e)
      check "stage-empty-operands-refused" (isLeft (parseStagePipeArgs ["--to-target="]) && isLeft (parseStagePipeArgs ["--to-target"]) && isLeft (parseStagePipeArgs ["--from-mstg="]) && isLeft (parseStagePipeArgs ["--dump-bmstg="]))
      check "empty-stream-refused" (isLeft (decodeBmstgStreamChecked BS.empty)); check "trailing-stream-refused" (isLeft (compileBmstgStreamToTarget opts TargetJvmJar (bm `BS.append` BS.pack [0])))
      check "truncated-stream-refused" (isLeft (compileBmstgStreamToTarget opts TargetJvmJar (BS.take (BS.length bm - 3) bm))); check "flipped-magic-refused" (isLeft (compileBmstgStreamToTarget opts TargetLlvmBc (BS.pack [0x58,0x58,0x58,0x58] `BS.append` BS.drop 4 bm)))
      check "lint-dirty-reentry-refused" (isLeft (decodeBmstgStreamChecked (freezeBinary dupMod)))
      let fpT = targetCasFingerprint fp1 "jvm"
          unit = PkgCasUnit { puUnitId = "probe-1", puWireHash = cfCompiler fpT, puCallHash = cfCodegen fpT, puRtsHash = cfRts fpT, puIfaceHash = sha256 bm, puBackend = 1, puBits = 8, puPurity = 1, puPureProfile = True, puIndefinite = True, puModules = [ModuleSpec "probe" "Main" 1 0 0], puSccs = [SccSpec "probe" "Main" "entry" NsValue KindValue 1 False 0 0 0 1 0 0 [] [] 0 [] (BS.pack [1]) BS.empty (sha256 (BS.pack [1])) (sha256 BS.empty) Nothing], puReexports = [], puCoh = [], puFixities = [], puCodes = [], puHeaders = [], puLibs = [], puHoles = [] }
          src = BS.pack [42]
      badT <- storeCasModuleTarget (args !! 0) fp1 "" "probe/Main" src [] bm (BS.pack [7]) unit
      check "cas-empty-target-refused" (isLeft badT)
      badM <- storeCasModuleTarget (args !! 0) fp1 "jvm" "probe/Main" src [] (BS.pack [0x58] `BS.append` BS.drop 1 bm) (BS.pack [7]) unit
      check "cas-badmagic-store-refused" (isLeft badM); stored <- storeCasModuleTarget (args !! 0) fp1 "jvm" "probe/Main" src [] bm (BS.pack [7]) unit
      case stored of
        Left e -> failWith ("cas-store: " ++ show e)
        Right _ -> do
          loaded <- loadCasModuleTarget (args !! 0) fp1 "jvm" "probe/Main" src []
          case loaded of
            Left e -> failWith ("cas-load: " ++ e)
            Right cl -> do
              check "cas-target-roundtrip" (clBmstg cl == bm)
              opened <- openPkgCas ForcePRead (clPkgCas cl)
              case opened of
                Left e -> failWith ("pack-open: " ++ show e)
                Right pack -> do
                  check "pack-bmstg-verified" (isRight (verifyPackBmstg pack bm)); check "pack-bmstg-flipped-refused" (isLeft (verifyPackBmstg pack (BS.pack [0x58] `BS.append` BS.drop 1 bm)))
                  closePack pack
          stale <- loadCasModuleTarget (args !! 0) fp1 "clr" "probe/Main" src []
          check "cas-wrong-target-miss" (isLeft stale)
    _ -> failWith ("unknown mode " ++ mode)
  where
    isLeft (Left _) = True; isLeft (Right _) = False
    isRight (Right _) = True; isRight (Left _) = False; check name ok = if ok then putStrLn ("NEG-OK " ++ name) else failWith ("NEG-FAIL " ++ name)
'''
def run(cmd, timeout=1200, inp=None): return subprocess.run(cmd, capture_output=True, timeout=timeout, input=inp)
def build():
    ghc = str(PINNED) if PINNED.is_file() else shutil.which("ghc"); assert ghc, "pinned GHC 9.14 not found"
    owned = [MSTG / n for n in ("StgMultiTargetPipeline.hs", "UnifiedMstgPhasePipe.hs", "PkgCasWriter.hs", "PkgCasReader.hs")] + [Path(__file__)]
    if BIN.is_file() and all(BIN.stat().st_mtime >= p.stat().st_mtime for p in owned):
        return
    BIN.parent.mkdir(parents=True, exist_ok=True); OBJ.mkdir(parents=True, exist_ok=True); src = OBJ / "Harness.hs"; src.write_text(HARNESS, encoding="utf-8")
    dirs = [ROOT / "native-hs" / d for d in ("mstg", "clr", "codegen", "declscc", "jstg", "llvm", "wasmgc")]
    pkgs = [x for p in ("base", "bytestring", "containers", "directory", "filepath", "unix") for x in ("-package", p)]
    r = run([ghc, "--make", "-j4", "-O1", "-Wall", "-Werror", "-threaded", "-hide-all-packages", *pkgs,
             *[f"-i{d}" for d in dirs], "-main-is", "Main", str(src), "-outputdir", str(OBJ), "-o", str(BIN)], 3600)
    assert r.returncode == 0, (r.stdout + r.stderr)[-4000:].decode(errors="ignore")
class ComposablePipeTriad(unittest.TestCase):
    @classmethod
    def setUpClass(cls): build(); cls.tmp = Path(tempfile.mkdtemp(prefix="w268-10-"))
    def arts(self, sub): d = self.tmp / sub; d.mkdir(parents=True, exist_ok=True); return d
    def harness(self, *a, inp=None): r = run([str(BIN), *a], 900, inp=inp); self.assertEqual(r.returncode, 0, r.stderr[-2000:]); return r
    def test_positive_direct_pipe_and_stdout_stdin_parity(self):
        magic = {"a.jar": b"PK\x03\x04", "a.dll": b"MZ", "a.bc": b"BC\xc0\xde", "a.wasm": b"\x00asm"}
        for mode in ("direct", "pipe"):
            d = self.arts(mode); self.harness(mode, str(d))
            for name, m in magic.items():
                self.assertEqual((d / name).read_bytes()[:len(m)], m, name)
        for name in magic: self.assertEqual((self.tmp / "direct" / name).read_bytes(), (self.tmp / "pipe" / name).read_bytes(), name)
        bm = self.harness("dumpstdout").stdout; self.assertTrue(bm.startswith(b"BMSTG\x03\x00\x00")); self.assertEqual(bm, (self.tmp / "pipe" / "pipe.bmstg").read_bytes())
        for tgt, name in (("jvm", "a.jar"), ("clr", "a.dll"), ("llvm-bc", "a.bc"), ("wasmgc", "a.wasm")):
            out = self.harness("fromstdin", tgt, inp=bm).stdout
            self.assertEqual(out, (self.tmp / "direct" / name).read_bytes(), tgt)
        self.assertNotEqual(run([str(BIN), "fromstdin", "jvm"], 900, inp=bm[:-2]).returncode, 0)
    def test_regression_dash_and_target_spellings_wired(self):
        for f, needles in ((MSTG / "UnifiedMstgPhasePipe.hs", ("--dump-bmstg", "--from-mstg", "--to-target", "decodeBmstgStreamChecked", "readBmstgStdinChecked", "spoToTarget")),
                           (MSTG / "StgMultiTargetPipeline.hs", ("parsePipeTarget", "compileBmstgStreamToTarget", '"wasmgc"', '"clr"')),
                           (MSTG / "PkgCasWriter.hs", ("storeCasModuleTarget", "loadCasModuleTarget")),
                           (MSTG / "PkgCasReader.hs", ("checkBmstgMagic", "verifyPackBmstg"))):
            src = f.read_text(encoding="utf-8")
            for n in needles: self.assertIn(n, src, f.name)
        self.assertEqual(find_banned_git_log_s([Path(__file__)]), [])
    def test_negative_corrupt_streams_and_cas_target(self):
        d = self.arts("neg")
        r = self.harness("neg", str(d))
        for marker in (b"pipe-target-aliases", b"pipe-target-all-refused", b"dash-stage-flags", b"stage-empty-operands-refused", b"empty-stream-refused", b"trailing-stream-refused", b"truncated-stream-refused", b"flipped-magic-refused", b"lint-dirty-reentry-refused", b"cas-empty-target-refused", b"cas-badmagic-store-refused", b"cas-target-roundtrip", b"pack-bmstg-verified", b"pack-bmstg-flipped-refused", b"cas-wrong-target-miss"):
            self.assertIn(b"NEG-OK " + marker, r.stdout)
if __name__ == "__main__":
    unittest.main()
