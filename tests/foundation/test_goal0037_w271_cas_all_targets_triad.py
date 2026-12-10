#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Goal 0037 w271 CAS all-targets bundle triad (INV-QUAL-007).
Regression: .pkg-cas epoch storage bound one module to one target
string; a multi-module compile's jvm/llvm/clr/wasmgc artifacts had
no joint fingerprint, so bytes could serve cross-target/stale.
Positive (+): two modules store one epoch-bound four-target bundle
and reload byte-identical artifacts (jvm jar probed by javac/java).
Negative (-): stale epoch, touched module, subset/superset/unknown
targets, flipped artifact, empty/wrong reader bundle: fail closed.
"""
from __future__ import annotations
import shutil, subprocess, sys, tempfile, unittest
from pathlib import Path
sys.path.insert(0, str(Path(__file__).resolve().parent))
from _jvm_test_cache import cached_javac, find_banned_git_log_s, resolve_javac
ROOT = Path(__file__).resolve().parents[2]; MSTG = ROOT / "native-hs/mstg"
BIN = ROOT / ".build/w271/harness"; OBJ = ROOT / ".build/w271/obj"
HARNESS = r'''
module Main (main) where
import qualified Data.ByteString as BS
import Data.List (isPrefixOf)
import MstgAst
import PkgCasFormat
import PkgCasHash (sha256)
import PkgCasReader (MmapMode(..), checkPackTargetAmong, closePack, openPkgCas, packBundleEpochRoot)
import PkgCasWriter (CasFingerprint(..), CasStoreResult(..), casKeyHex, mkCasFingerprint, storeCasModule, targetCasFingerprint, validCasTarget)
import StgMultiTargetPipeline
import System.Environment (getArgs)
import System.Exit (exitFailure)
import System.FilePath ((</>))
import System.IO (hPutStrLn, stderr)
failWith :: String -> IO a; failWith m = hPutStrLn stderr m >> exitFailure
binderOf :: String -> String -> String -> MstgBinder
binderOf p m o = MstgBinder (MstgIdent (Just p) (Just m) "v" o Nothing Nothing) [MstgRep "int"] (Just False)
closOf :: String -> MstgRhs
closOf lit = MClosure "updatable" "dont-care" [] [] (MLit (NumberLit "int" lit)) (Just [MstgRep "int"]) Nothing
libMod, mainMod, touchedLib :: MstgModule
libMod = MstgModule "probe-lib" "Lib" "jvm25" "3.0" [] [] [] [] [] [MBindGroup False [MstgBind (binderOf "probe-lib" "Lib" "helper") (closOf "20")]]
touchedLib = libMod {mstgItems = [MBindGroup False [MstgBind (binderOf "probe-lib" "Lib" "helper") (closOf "21")]]}
mainMod = MstgModule "probe" "Main" "jvm25" "3.0" [] [] [] [] [] [MBindGroup False [MstgBind (binderOf "probe" "Main" "entry") (closOf "42")]]
mods :: [MstgModule]; mods = [libMod, mainMod]
opts :: PipelineOpts; opts = PipelineOpts "entry" [TargetJvmJar, TargetCilDll, TargetLlvmBc, TargetWasmGc] False False
fpOf :: String -> CasFingerprint; fpOf e = mkCasFingerprint ("ghc-9.14:" ++ e) "rts:1" "codegen:1"
both :: String -> Either String a -> IO a; both l r = case r of Left e -> failWith (l ++ ": " ++ e); Right x -> return x
eitherIO :: String -> IO (Either String a) -> IO a; eitherIO l r = r >>= either (\e -> failWith (l ++ ": " ++ e)) return
main :: IO (); main = do
  (mode : args) <- getArgs
  case mode of
    "round" -> do
      let fp = fpOf (args !! 1); dir = args !! 0
      arts <- both "compile" (compileModulesToTargets opts mods)
      hexE <- eitherIO "store" (storeFourBundle dir fp opts mods arts)
      keyE <- both "key" (epochBundleKey fp opts mods)
      loaded <- eitherIO "load" (loadFourBundle dir fp opts mods)
      let bytesOf t = case [taBytes a | a <- arts, taTarget a == t] of [b] -> Just b; _ -> Nothing
          gotOk = map fst loaded == map fst fourCasTargets && all (\(t, b) -> bytesOf t == Just b) loaded
      if gotOk && keyE == hexE && length arts == 4 then putStrLn ("BUNDLE-OK " ++ hexE) else failWith "bundle mismatch"
    "neg" -> do
      let fp1 = fpOf "e1"; fp2 = fpOf "e2"; dir = args !! 0
          k1 = epochBundleKey fp1 opts mods; k2 = epochBundleKey fp2 opts mods; kT = epochBundleKey fp1 opts [touchedLib, mainMod]
      arts <- both "compile" (compileModulesToTargets opts mods)
      check "stale-epoch-key-differs" (k1 /= k2 && isRight k1)
      check "touched-module-key-differs" (k1 /= kT)
      check "empty-modules-refused" (isLeft (epochBundleKey fp1 opts []))
      check "valid-target-spellings" (validCasTarget "jvm" && validCasTarget "llvm" && validCasTarget "clr" && validCasTarget "wasmgc" && not (validCasTarget "JVM") && not (validCasTarget "") && not (validCasTarget "arm64-elf"))
      sub <- storeFourBundle dir fp1 opts mods (drop 1 arts)
      check "subset-bundle-refused" (isLeft sub)
      extra <- storeFourBundle dir fp1 opts mods (arts ++ [TargetArtifact TargetArm64Elf (BS.pack [1, 2]) mainMod])
      check "superset-bundle-refused" (isLeft extra)
      hexE <- eitherIO "store" (storeFourBundle dir fp1 opts mods arts)
      stale <- loadFourBundle dir fp2 opts mods
      check "stale-epoch-miss" (either (isPrefixOf "cas-miss:") (const False) stale)
      good <- loadFourBundle dir fp1 opts mods
      check "roundtrip-ok" (either (const False) (const True) good)
      let artPath = dir </> (hexE ++ ".llvm.art")
      raw <- BS.readFile artPath
      BS.writeFile artPath (BS.pack [0xFF] `BS.append` BS.drop 1 raw)
      flipped <- loadFourBundle dir fp1 opts mods
      check "flipped-artifact-refused" (either (isPrefixOf "cas-refuse:") (const False) flipped)
      let fpT = targetCasFingerprint fp1 "jvm-jar"; bm = BS.pack [0x42, 0x4D, 0x53, 0x54, 0x47, 0x03, 0x00, 0x00, 7]
          unit = PkgCasUnit { puUnitId = "probe-1", puWireHash = cfCompiler fpT, puCallHash = cfCodegen fpT, puRtsHash = cfRts fpT, puIfaceHash = sha256 bm, puBackend = 1, puBits = 8, puPurity = 1, puPureProfile = True, puIndefinite = True, puModules = [ModuleSpec "probe" "Main" 1 0 0], puSccs = [SccSpec "probe" "Main" "entry" NsValue KindValue 1 False 0 0 0 1 0 0 [] [] 0 [] (BS.pack [1]) BS.empty (sha256 (BS.pack [1])) (sha256 BS.empty) Nothing], puReexports = [], puCoh = [], puFixities = [], puCodes = [], puHeaders = [], puLibs = [], puHoles = [] }
      stored <- storeCasModule (dir </> "pack") fpT "probe/Main" (BS.pack [42]) [] bm (BS.pack [7]) unit
      case stored of
        Left e -> failWith ("pack-store: " ++ show e)
        Right res -> do
          opened <- openPkgCas ForcePRead (dir </> "pack" </> (casKeyHex (csrKey res) ++ ".pkg-cas"))
          case opened of
            Left e -> failWith ("pack-open: " ++ show e)
            Right pack -> do
              check "pack-target-among-ok" (checkPackTargetAmong [(1, 8, 1, 0), (2, 8, 1, 0)] pack == Right ())
              check "pack-target-among-refused" (isLeft (checkPackTargetAmong [] pack) && isLeft (checkPackTargetAmong [(2, 8, 1, 0)] pack))
              empty <- packBundleEpochRoot []
              check "empty-bundle-root-refused" (isLeft empty)
              one <- packBundleEpochRoot [pack]; two <- packBundleEpochRoot [pack, pack]
              check "bundle-root-binds-count" (isRight one && one /= two)
              closePack pack
    _ -> failWith ("unknown mode " ++ mode)
  where
    isLeft (Left _) = True; isLeft (Right _) = False
    isRight (Right _) = True; isRight (Left _) = False
    check name ok = if ok then putStrLn ("NEG-OK " ++ name) else failWith ("NEG-FAIL " ++ name)
'''
def run(cmd, timeout=1200): return subprocess.run(cmd, capture_output=True, timeout=timeout)
def build():
    ghc = shutil.which("ghc"); assert ghc, "GHC 9.14 not on PATH (fast toolchain)"
    owned = [MSTG / n for n in ("PkgCasWriter.hs", "PkgCasReader.hs", "StgMultiTargetPipeline.hs")] + [Path(__file__)]
    if BIN.is_file() and all(BIN.stat().st_mtime >= p.stat().st_mtime for p in owned): return
    BIN.parent.mkdir(parents=True, exist_ok=True); OBJ.mkdir(parents=True, exist_ok=True)
    (OBJ / "Harness.hs").write_text(HARNESS, encoding="utf-8")
    dirs = [ROOT / "native-hs" / d for d in ("mstg", "clr", "codegen", "declscc", "jstg", "llvm", "wasmgc")]
    pkgs = [x for p in ("base", "bytestring", "containers", "directory", "filepath", "unix") for x in ("-package", p)]
    r = run([ghc, "--make", "-j2", "-O1", "-Wall", "-Werror", "-Wcompat", "-Wincomplete-uni-patterns", "-Wincomplete-record-updates", "-threaded", "-hide-all-packages", *pkgs, *[f"-i{d}" for d in dirs], "-main-is", "Main", str(OBJ / "Harness.hs"), "-outputdir", str(OBJ), "-o", str(BIN)], 3600)
    assert r.returncode == 0, (r.stdout + r.stderr)[-4000:].decode(errors="ignore")
PROBE = "import java.io.File;import java.util.jar.JarFile;import java.util.Enumeration;import java.util.jar.JarEntry;\npublic class Probe{public static void main(String[]a)throws Exception{try(JarFile j=new JarFile(new File(a[0]))){Enumeration<JarEntry> e=j.entries();int n=0;while(e.hasMoreElements()){if(e.nextElement().getName().endsWith(\".class\"))n++;}System.out.println(\"classes=\"+n);if(n==0)System.exit(3);}}}\n"
class CasAllTargetsTriad(unittest.TestCase):
    @classmethod
    def setUpClass(cls): build(); cls.tmp = Path(tempfile.mkdtemp(prefix="w271-"))
    def harness(self, *a):
        r = run([str(BIN), *a], 600); self.assertEqual(r.returncode, 0, r.stderr[-2000:]); return r
    def test_positive_bundle_roundtrip_all_four(self):
        d = self.tmp / "cas"; r = self.harness("round", str(d), "e1"); hexkey = r.stdout.decode().split()[1]
        for t, m in {"jvm": b"PK\x03\x04", "llvm": b"BC\xc0\xde", "clr": b"MZ", "wasmgc": b"\x00asm"}.items():
            self.assertEqual((d / f"{hexkey}.{t}.art").read_bytes()[:len(m)], m, t)
        self.assertTrue((d / f"{hexkey}.bundle.meta").is_file())
        try: javac = resolve_javac()
        except FileNotFoundError: self.skipTest("javac unavailable for jar probe")
        src = self.tmp / "Probe.java"; src.write_text(PROBE, encoding="utf-8")
        out = cached_javac([src], javac_bin=javac)
        p = run([str(Path(javac).parent / "java"), "-cp", str(out), "Probe", str(d / f"{hexkey}.jvm.art")], 120)
        self.assertEqual(p.returncode, 0, p.stderr[-1000:]); self.assertIn(b"classes=", p.stdout)
    def test_regression_source_pins(self):
        for f, needles in ((MSTG / "PkgCasWriter.hs", ("casFourTargets", "casBundleKey", "storeCasBundle", "loadCasBundle")), (MSTG / "PkgCasReader.hs", ("checkPackTargetAmong", "packBundleEpochRoot")), (MSTG / "StgMultiTargetPipeline.hs", ("fourCasTargets", "epochBundleKey", "storeFourBundle", "loadFourBundle"))):
            for n in needles: self.assertIn(n, f.read_text(encoding="utf-8"), f.name)
        self.assertEqual(find_banned_git_log_s([Path(__file__)]), [])
    def test_negative_stale_touched_corrupt_refused(self):
        d = self.tmp / "neg"; d.mkdir(parents=True, exist_ok=True); r = self.harness("neg", str(d))
        for marker in (b"stale-epoch-key-differs", b"touched-module-key-differs", b"empty-modules-refused", b"valid-target-spellings", b"subset-bundle-refused", b"superset-bundle-refused", b"stale-epoch-miss", b"roundtrip-ok", b"flipped-artifact-refused", b"pack-target-among-ok", b"pack-target-among-refused", b"empty-bundle-root-refused", b"bundle-root-binds-count"):
            self.assertIn(b"NEG-OK " + marker, r.stdout)
if __name__ == "__main__": unittest.main()
