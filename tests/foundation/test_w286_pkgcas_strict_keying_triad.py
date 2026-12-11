# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 triad (w286-g10): strict INV-COMP-008 SHA-256 keying.

Regression: pre-fix planCasDag/store/load/GC accepted fingerprints with
short/zero components or opt>3, dep keys of any length keyed entries,
and checkCasMetaProfile accepted short expected hashes.
Plus: valid fingerprints key distinctly per component, packs verify.
Minus: malformed fingerprints/dep-keys/meta expectations and sampled
single-byte pack corruptions fail closed (Left), zero crashes/hangs.
"""
from __future__ import annotations
import shutil, subprocess, sys, tempfile, unittest
from pathlib import Path
ROOT = Path(__file__).resolve().parents[2]
PROBE = r"""module Main (main) where
import qualified Data.ByteString as B
import Data.Bits (xor)
import PkgCasFormat
import PkgCasHash (sha256, toHexLower)
import PkgCasReader
import PkgCasWriter
import System.Environment (getArgs)
import System.Exit (exitFailure)
import System.FilePath ((</>))
import System.IO (hPutStrLn, stderr)
die :: String -> IO a
die m = hPutStrLn stderr m >> exitFailure
refuse :: String -> Either e a -> IO ()
refuse l (Left _) = putStrLn ("minus: " ++ l ++ "=refused")
refuse l (Right _) = die ("ACCEPTED: " ++ l)
firstKey :: String -> CasFingerprint -> B.ByteString
firstKey t f = case keyOfPlans of { (k : _) -> k; [] -> error "no plans" }
  where keyOfPlans = case planCasDag f t specs of { Right ps -> map cdpKey ps; Left e -> error e }
unitFor :: CasFingerprint -> String -> PkgCasUnit
unitFor fp uid = PkgCasUnit { puUnitId = uid, puWireHash = cfCompiler fp, puCallHash = cfCodegen fp, puRtsHash = cfRts fp, puIfaceHash = sha256 (utf8Encode uid), puBackend = 1, puBits = 8, puPurity = 1, puPureProfile = False, puIndefinite = False, puModules = [ModuleSpec "mini" "Lib" 1 0 0], puSccs = [SccSpec "mini" "Lib" "f" NsValue KindValue 1 False 0 0 0 1 0 0 [] [] 0 [] (utf8Encode "t:f") (utf8Encode "b:f") (sha256 (utf8Encode "sem:f")) (sha256 (utf8Encode "m:f")) Nothing], puReexports = [], puCoh = [], puFixities = [], puCodes = [], puHeaders = [], puLibs = [], puHoles = [] }
specs :: [CasDagSpec]
specs = [CasDagSpec "A" (B.pack [1]) [], CasDagSpec "B" (B.pack [2]) ["A"]]
flipAt :: B.ByteString -> Int -> B.ByteString
flipAt bs i = B.take i bs `B.append` B.singleton (B.index bs i `xor` 0xFF) `B.append` B.drop (i + 1) bs
main :: IO ()
main = do
  [dir] <- getArgs
  let base = mkCasFingerprint "gcc-14" "rts-1" "jvm-25"
      prof = CasKeyProfile "aarch64-apple-darwin" "rts-abi-2" 2
      fp = case withCasKeyProfile base prof of { Right f -> f; Left e -> error e }
      keyOf f t = case planCasDag f t specs of { Right ps -> map cdpKey ps; Left e -> error e }
      keys = map (\f -> keyOf f "jvm") [fp, fp { cfCompiler = sha256 (utf8Encode "gcc-15") }, fp { cfRts = sha256 (utf8Encode "rts-9") }, fp { cfCodegen = sha256 (utf8Encode "jvm-26") }, fp { cfTriple = casTripleHash "x86_64-linux" }, fp { cfRtsAbi = casRtsAbiHash "rts-abi-3" }, fp { cfOptLevel = 3 }]
  if length (foldr (\k acc -> if k `elem` acc then acc else k : acc) [] (concat keys)) == length keys * 2 && keyOf fp "llvm" /= keyOf fp "jvm" then putStrLn "plus: keys-distinct" else die "plus keys alias"
  if keyOf fp "jvm" == keyOf fp "jvm" then putStrLn "regression: plan-stable" else die "plan unstable"
  let badFps = [("short-compiler", fp { cfCompiler = B.take 31 (cfCompiler fp) }), ("empty-rts", fp { cfRts = B.empty }), ("short-codegen", fp { cfCodegen = B.pack [1, 2] }), ("zero-triple", fp { cfTriple = B.replicate 32 0 }), ("short-rtsabi", fp { cfRtsAbi = B.take 16 (cfRtsAbi fp) }), ("opt-level-9", fp { cfOptLevel = 9 }), ("zero-compiler", fp { cfCompiler = B.replicate 32 0 })]
  mapM_ (\(l, f) -> refuse ("regression-fp-" ++ l) (planCasDag f "jvm" specs)) badFps
  mapM_ (\(l, f) -> refuse ("regression-bundle-" ++ l) (casBundleKey f "A" (B.pack [1]) [] [(t, B.pack [7]) | t <- casFourTargets])) badFps
  refuse "regression-depkey-short" (casBundleKey fp "A" (B.pack [1]) [B.pack [1, 2, 3]] [(t, B.pack [7]) | t <- casFourTargets])
  r1 <- loadCasModule dir (fp { cfCompiler = B.take 31 (cfCompiler fp) }) "A" (B.pack [1]) []
  refuse "regression-load-shortfp" r1
  r2 <- loadCasModule dir fp "A" (B.pack [1]) [B.pack [9]]
  refuse "minus-load-shortdep" r2
  gu <- gcCasStore dir (fp { cfOptLevel = 9 }) 1 10
  refuse "regression-gc-badfp" gu
  let hex = toHexLower (cfTriple fp)
      meta = unlines ["triple " ++ hex, "rtsabi " ++ toHexLower (cfRtsAbi fp), "optlevel 2"]
  case checkCasMetaProfile meta (cfTriple fp) (cfRtsAbi fp) 2 of { Right () -> putStrLn "plus: meta-profile-ok"; Left e -> die ("meta ok refused: " ++ show e) }
  refuse "regression-meta-short-triple" (checkCasMetaProfile meta (B.take 31 (cfTriple fp)) (cfRtsAbi fp) 2)
  refuse "regression-meta-opt9" (checkCasMetaProfile meta (cfTriple fp) (cfRtsAbi fp) 9)
  refuse "minus-meta-dag-nonhex" (checkCasMetaDag meta "XYZ" [])
  let dagMeta = unlines ["dagkey " ++ toHexLower (firstKey "jvm" fp)]
  case checkCasMetaDag dagMeta (toHexLower (firstKey "jvm" fp)) [] of { Right () -> putStrLn "plus: meta-dag-ok"; Left e -> die ("dag ok refused: " ++ show e) }
  (good, _) <- case buildPkgCas (unitFor fp "mini-1") of { Right x -> return x; Left e -> die ("build: " ++ show e) }
  (good2, _) <- case buildPkgCas (unitFor fp "mini-1") of { Right x -> return x; Left e -> die ("build2: " ++ show e) }
  if good == good2 then putStrLn "regression: bytes-identical" else die "rebuild differs"
  sr <- storeCasModule dir (fp { cfRts = B.empty }) "A" (B.pack [1]) [] (B.pack [1]) (B.pack [2]) (unitFor fp "mini-1")
  refuse "regression-store-shortfp" sr
  sr2 <- storeCasModule dir fp "A" (B.pack [1]) [B.pack [1]] (B.pack [1]) (B.pack [2]) (unitFor fp "mini-1")
  refuse "minus-store-shortdep" sr2
  B.writeFile (dir </> "good.pkg-cas") good
  opened <- openPkgCas ForcePRead (dir </> "good.pkg-cas")
  pk <- case opened of { Right p -> return p; Left e -> die ("open good: " ++ show e) }
  vr <- verifyPackFull pk
  case vr of { Right _ -> putStrLn "plus: open-verify-ok"; Left e -> die ("verify good: " ++ show e) }
  let total = B.length good
      offs = [0, 8, 10, 111, 112, 120, 130, 160, 191, 192, 250, total - 1]
  mapM_ (\i -> do
    B.writeFile (dir </> "flip.pkg-cas") (flipAt good i)
    o <- openPkgCas ForcePRead (dir </> "flip.pkg-cas")
    case o of
      Left _ -> putStrLn ("minus: flip" ++ show i ++ "=refused")
      Right p -> do v <- verifyPackFull p; refuse ("minus-flip" ++ show i) v) offs
  mapM_ (\n -> refuse ("minus-trunc" ++ show n) (validatePkgCasHeader (fromIntegral n) (B.take n good))) [0, 64, 127, 128]
  putStrLn "triad: done"
"""
class TriadTest(unittest.TestCase):
    def test_strict_keying_triage(self) -> None:
        ghc = shutil.which("ghc")
        if ghc is None: self.skipTest("no ghc on PATH")
        with tempfile.TemporaryDirectory(prefix="w286g10-") as tmp:
            src = Path(tmp) / "Main.hs"; src.write_text(PROBE, encoding="utf-8")
            exe = Path(tmp) / "probe"
            cmd = [ghc, "--make", "-Wall", "-Werror", "-inative-hs/mstg", str(src), "-odir", tmp + "/o", "-hidir", tmp + "/o", "-o", str(exe)]
            if sys.platform.startswith("linux"): cmd.append("-optl-lcrypto")
            b = subprocess.run(cmd, cwd=str(ROOT), capture_output=True, text=True, timeout=600)
            self.assertEqual(b.returncode, 0, b.stderr[-3000:])
            r = subprocess.run([str(exe), tmp], capture_output=True, text=True, timeout=300)
            self.assertEqual(r.returncode, 0, r.stderr[-3000:] + r.stdout[-2000:])
            for m in ["plus: keys-distinct", "plus: open-verify-ok", "plus: meta-profile-ok", "regression: bytes-identical", "triad: done"]:
                self.assertIn(m, r.stdout)
            self.assertGreaterEqual(r.stdout.count("=refused"), 20)
if __name__ == "__main__": unittest.main()
