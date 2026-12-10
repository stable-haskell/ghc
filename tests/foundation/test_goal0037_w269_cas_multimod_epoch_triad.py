#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Goal 0037 w269-10 multi-module DAG .pkg-cas epoch triad (INV-QUAL-007).
Regression: epoch keys bound one merged module with depKeys=[], so a
leaf edit missed everything or (per-module) served dependents stale.
Positive (+): editing leaf A misses A/B/Main keys on all targets and
in .pkg-cas, untouched C hits; dag-cached artifacts == direct.
Negative (-): dup/missing-dep/empty-target plans refused, wrong-
target miss, flipped bmstg/meta/pack sidecars refused. (.build/w269-10)
"""
from __future__ import annotations
import shutil, subprocess, sys, tempfile, unittest
from pathlib import Path
sys.path.insert(0, str(Path(__file__).resolve().parent))
from _jvm_test_cache import find_banned_git_log_s
ROOT = Path(__file__).resolve().parents[2]
MSTG = ROOT / "native-hs/mstg"
BIN = ROOT / ".build/w269-10/harness"
OBJ = ROOT / ".build/w269-10/obj"
PINNED = Path("/nix/store/yvg3dxx4hl7dn6r0m4vxzvgdw80zngyi-ghc-jvm-native-oracle-9.14/bin/ghc")
HARNESS = r'''
module Main (main) where
import qualified Data.ByteString as BS
import Data.Bits (xor)
import Data.List (isPrefixOf)
import Data.Maybe (fromMaybe)
import MstgAst
import MstgCodec (freezeBinary)
import PkgCasFormat
import PkgCasHash (sha256)
import PkgCasReader (checkCasMetaDag)
import PkgCasWriter (CasDagPlan(..), CasDagSpec(..), CasFingerprint(..), CasLoaded(..), CasStoreResult(..), casKeyHex, loadCasModuleTarget, mkCasFingerprint, planCasDag, storeCasModuleTarget, targetCasFingerprint)
import StgMultiTargetPipeline
import UnifiedMstgPhasePipe (CasDagModulePlan(..), CasStats(..), casDagPlanModules, casDagUnitId, casProbeDag, casStoreDagModules, emptyCasStore)
import System.Environment (getArgs)
import System.Exit (exitFailure)
import System.FilePath ((</>))
import System.IO (hPutStrLn, stderr)
failWith :: String -> IO a; failWith m = hPutStrLn stderr m >> exitFailure
both :: String -> Either String a -> IO a; both l r = case r of Left e -> failWith (l ++ ": " ++ e); Right x -> return x
tgts :: [MultiTarget]; tgts = [TargetJvmJar, TargetCilDll, TargetLlvmBc, TargetWasmGc]
opts :: PipelineOpts; opts = PipelineOpts "entry" tgts False False
fp1 :: CasFingerprint; fp1 = mkCasFingerprint "ghc-9.14:e1" "rts:1" "codegen:1"
fp2 :: CasFingerprint; fp2 = mkCasFingerprint "ghc-9.14:e2" "rts:1" "codegen:1"
bindFor :: String -> String -> MstgRhs -> MstgBind; bindFor mn nm rhs = MstgBind (MstgBinder (MstgIdent (Just "probe") (Just mn) "v" nm Nothing Nothing) [MstgRep "int"] (Just False)) rhs
litBind :: String -> String -> String -> MstgBind; litBind mn nm lit = bindFor mn nm (MClosure "updatable" "dont-care" [] [] (MLit (NumberLit "int" lit)) (Just [MstgRep "int"]) Nothing)
refBind :: String -> String -> String -> String -> MstgBind; refBind mn nm dm dn = bindFor mn nm (MClosure "updatable" "dont-care" [] [] (MVar (MstgIdent (Just "probe") (Just dm) "v" dn Nothing Nothing)) (Just [MstgRep "int"]) Nothing)
mkMod :: String -> MstgBind -> MstgModule; mkMod nm b = MstgModule "probe" nm "jvm25" "3.0" [] [] [] [] [] [MBindGroup False [b]]
modA :: String -> MstgModule; modA lit = mkMod "A" (litBind "A" "fa" lit); modB :: MstgModule; modB = mkMod "B" (refBind "B" "fb" "A" "fa")
modMain :: MstgModule; modMain = mkMod "Main" (refBind "Main" "entry" "B" "fb"); modC :: String -> MstgModule; modC lit = mkMod "C" (litBind "C" "fc" lit)
batch :: String -> String -> [MstgModule]; batch a c = [modA a, modB, modMain, modC c]
planOf :: String -> [CasDagModulePlan] -> CasDagPlan; planOf uid ps = fromMaybe (error "plan") (lookup uid [(cdpUnitId (cdmpPlan p), cdmpPlan p) | p <- ps])
modOf :: String -> [MstgModule] -> MstgModule; modOf uid ms = fromMaybe (error "mod") (lookup uid [(casDagUnitId mm, mm) | mm <- ms])
keyOf :: String -> [CasDagModulePlan] -> String; keyOf uid ps = cdpKeyHex (planOf uid ps); depthOf :: String -> [CasDagModulePlan] -> Int; depthOf uid ps = cdpDepth (planOf uid ps)
hitsOf :: DagCompileReport -> [Bool]; hitsOf = map (\(_, _, h) -> h) . dcrTargetKeys; keysOf :: DagCompileReport -> [(String, String)]; keysOf = map (\r -> (dmrUnitId r, dmrKeyHex r)) . dcrModules
artsEq :: [TargetArtifact] -> [TargetArtifact] -> Bool; artsEq xs ys = length xs == length ys && and (zipWith (\(TargetArtifact _ a _) (TargetArtifact _ b _) -> a == b) xs ys)
unitFor :: CasFingerprint -> String -> String -> BS.ByteString -> PkgCasUnit; unitFor fpT mn occ bm = PkgCasUnit { puUnitId = "probe-1", puWireHash = cfCompiler fpT, puCallHash = cfCodegen fpT, puRtsHash = cfRts fpT, puIfaceHash = sha256 bm, puBackend = 1, puBits = 8, puPurity = 1, puPureProfile = True, puIndefinite = True, puModules = [ModuleSpec "probe" mn 1 0 0], puSccs = [SccSpec "probe" mn occ NsValue KindValue 1 False 0 0 0 1 0 0 [] [] 0 [] (BS.pack [1]) BS.empty (sha256 (BS.pack [1])) (sha256 BS.empty) Nothing], puReexports = [], puCoh = [], puFixities = [], puCodes = [], puHeaders = [], puLibs = [], puHoles = [] }
occOf :: String -> String; occOf "probe/A" = "fa"; occOf "probe/B" = "fb"; occOf "probe/C" = "fc"; occOf _ = "entry"
flipAt :: Int -> BS.ByteString -> BS.ByteString; flipAt i bs = BS.pack [if n == i then xor b 255 else b | (n, b) <- zip [0 ..] (BS.unpack bs)]
baseOf :: CasLoaded -> String; baseOf cl = take (length (clPkgCas cl) - 8) (clPkgCas cl)
tamperLine :: String -> String; tamperLine l | "dagkey " `isPrefixOf` l = "dagkey " ++ flipHead (drop 7 l) | "depkey " `isPrefixOf` l = "depkey " ++ flipHead (drop 7 l) | otherwise = l
flipHead :: String -> String; flipHead (c : cs) = (if c == '0' then '1' else '0') : cs; flipHead [] = "0"
main :: IO ()
main = do
  (dir : dir2 : _) <- getArgs
  let b1 = batch "1" "9"; b2 = batch "2" "9"; fpT = targetCasFingerprint fp1 "jvm"
  p1 <- both "p1" (casDagPlanModules fp1 "jvm" b1); p2 <- both "p2" (casDagPlanModules fp1 "jvm" b2); p2c <- both "p2c" (casDagPlanModules fp1 "jvm" (batch "2" "8")); pClr <- both "pclr" (casDagPlanModules fp1 "clr" b1)
  check "leaf-edit-invalidates-dependents" (keyOf "probe/A" p1 /= keyOf "probe/A" p2 && keyOf "probe/B" p1 /= keyOf "probe/B" p2 && keyOf "probe/Main" p1 /= keyOf "probe/Main" p2)
  check "untouched-module-hits" (keyOf "probe/C" p1 == keyOf "probe/C" p2 && keyOf "probe/C" p1 /= keyOf "probe/C" p2c && keyOf "probe/Main" p2 == keyOf "probe/Main" p2c)
  check "depths-topological" (depthOf "probe/A" p1 == 0 && depthOf "probe/B" p1 == 1 && depthOf "probe/Main" p1 == 2 && depthOf "probe/C" p1 == 0)
  check "target-isolation" (keyOf "probe/Main" p1 /= keyOf "probe/Main" pClr && keyOf "probe/C" p1 /= keyOf "probe/C" pClr)
  check "empty-target-refused" (isLeft (planCasDag fp1 "" [CasDagSpec "probe/A" (BS.pack [1]) []])) >> check "empty-batch-refused" (isLeft (planCasDag fp1 "jvm" []))
  check "duplicate-refused" (isLeft (planCasDag fp1 "jvm" [CasDagSpec "probe/A" (BS.pack [1]) [], CasDagSpec "probe/A" (BS.pack [2]) []]))
  check "missing-dep-refused" (isLeft (planCasDag fp1 "jvm" [CasDagSpec "probe/B" (BS.pack [1]) ["probe/Z"]]))
  check "cycle-condensed" (case planCasDag fp1 "jvm" [CasDagSpec "x/X" (BS.pack [1]) ["x/Y"], CasDagSpec "x/Y" (BS.pack [2]) ["x/X"]] of Right [p, q] -> cdpDepth p == cdpDepth q && cdpKey p /= cdpKey q; _ -> False)
  (a1, c1, r1) <- both "cold" (compileModulesToTargetsDagCached fp1 emptyEpochCache opts b1)
  check "cold-misses-all-targets" (hitsOf r1 == [False, False, False, False])
  direct <- both "direct" (compileModulesToTargets opts b1); check "artifacts-equal-direct" (artsEq a1 direct)
  (_a2, c2, r2) <- both "edit" (compileModulesToTargetsDagCached fp1 c1 opts b2)
  check "leaf-edit-misses-all-targets" (hitsOf r2 == [False, False, False, False] && lookup "probe/C" (keysOf r1) == lookup "probe/C" (keysOf r2) && lookup "probe/Main" (keysOf r1) /= lookup "probe/Main" (keysOf r2))
  (_a3, _c3, r3) <- both "warm" (compileModulesToTargetsDagCached fp1 c2 opts b2); check "unchanged-hits-all" (hitsOf r3 == [True, True, True, True])
  (_a4, _c4, r4) <- both "cedit" (compileModulesToTargetsDagCached fp1 c2 opts (batch "2" "8")); check "unrelated-edit-hits" (hitsOf r4 == [True, True, True, True])
  (_a5, _c5, r5) <- both "stale" (compileModulesToTargetsDagCached fp2 c2 opts b2); check "stale-epoch-misses" (hitsOf r5 == [False, False, False, False])
  st1 <- both "store" (casStoreDagModules fp1 "jvm" emptyCasStore b1)
  (miss2, stats2) <- both "probe" (casProbeDag fp1 "jvm" st1 b2)
  check "casstore-probe" (casHits stats2 == 1 && casMisses stats2 == 3 && map casDagUnitId miss2 == ["probe/A", "probe/B", "probe/Main"])
  mapM_ (\p -> do let mm = modOf (cdpUnitId p) b1; bm = freezeBinary mm
                  sr <- storeCasModuleTarget dir fp1 "jvm" (cdpUnitId p) bm (cdpDepKeys p) bm (BS.pack [7]) (unitFor fpT (mstgName mm) (occOf (cdpUnitId p)) bm)
                  case sr of Left e -> failWith ("store: " ++ show e); Right r -> check ("store-key-" ++ cdpUnitId p) (csrKey r == cdpKey p)) (map cdmpPlan p1)
  loaded1 <- mapM (\p -> loadCasModuleTarget dir fp1 "jvm" (cdpUnitId p) (freezeBinary (modOf (cdpUnitId p) b1)) (cdpDepKeys p)) (map cdmpPlan p1)
  check "cas-load-all-hit" (all isRight loaded1 && map (clBmstg . fromRight) loaded1 == map (freezeBinary . cdmpModule) p1)
  loaded2 <- mapM (\p -> loadCasModuleTarget dir fp1 "jvm" (cdpUnitId p) (freezeBinary (modOf (cdpUnitId p) b2)) (cdpDepKeys p)) (map cdmpPlan p2)
  check "cas-leaf-misses-dependents" (isLeft (leftOf p2 "probe/A" loaded2) && isLeft (leftOf p2 "probe/B" loaded2) && isLeft (leftOf p2 "probe/Main" loaded2))
  check "cas-untouched-hits" (isRight (leftOf p2 "probe/C" loaded2))
  stale <- loadCasModuleTarget dir fp1 "clr" "probe/C" (freezeBinary (modC "9")) (cdpDepKeys (planOf "probe/C" p1)); check "cas-wrong-target-miss" (isLeft stale)
  let clC = fromRight (leftOf p2 "probe/C" loaded2); baseC = baseOf clC
  metaRaw <- BS.readFile (baseC ++ ".meta"); metaText <- both "meta" (case utf8Decode metaRaw of Left e -> Left (show e); Right t -> Right t)
  check "meta-verified" (isRight (checkCasMetaDag metaText (casKeyHex (cdpKey (planOf "probe/C" p1))) (map casKeyHex (cdpDepKeys (planOf "probe/C" p1)))))
  check "meta-tampered-refused" (isLeft (checkCasMetaDag (unlines (map tamperLine (lines metaText))) (casKeyHex (cdpKey (planOf "probe/C" p1))) (map casKeyHex (cdpDepKeys (planOf "probe/C" p1)))))
  bmRaw <- BS.readFile (baseC ++ ".bmstg"); BS.writeFile (baseC ++ ".bmstg") (flipAt 12 bmRaw)
  badBm <- loadCasModuleTarget dir fp1 "jvm" "probe/C" (freezeBinary (modC "9")) (cdpDepKeys (planOf "probe/C" p1)); check "corrupt-bmstg-refused" (isLeft badBm)
  let clB = fromRight (loaded1 !! 1); baseB = baseOf clB
  metaB <- BS.readFile (baseB ++ ".meta"); BS.writeFile (baseB ++ ".meta") (BS.pack (map (fromIntegral . fromEnum) (unlines (map tamperLine (lines (bothUtf8 metaB))))))
  badMeta <- loadCasModuleTarget dir fp1 "jvm" "probe/B" (freezeBinary modB) (cdpDepKeys (planOf "probe/B" p1)); check "corrupt-meta-refused" (isLeft badMeta)
  let clA = fromRight (loaded1 !! 0)
  pkRaw <- BS.readFile (clPkgCas clA)
  BS.writeFile (clPkgCas clA) (flipAt (BS.length pkRaw - 5) pkRaw)
  badPk <- loadCasModuleTarget dir fp1 "jvm" "probe/A" (freezeBinary (modA "1")) (cdpDepKeys (planOf "probe/A" p1)); check "corrupt-pack-refused" (isLeft badPk)
  mapM_ (\(TargetArtifact t b _) -> BS.writeFile (dir2 </> ("a" ++ targetSuffix t)) b) a1
  where
    isLeft (Left _) = True; isLeft (Right _) = False; isRight (Right _) = True; isRight (Left _) = False
    check n ok = if ok then putStrLn ("OK " ++ n) else failWith ("FAIL " ++ n)
    fromRight (Right x) = x; fromRight (Left e) = error e
    bothUtf8 bs = case utf8Decode bs of Right t -> t; Left e -> error (show e)
    leftOf ps uid rs = case lookup uid (zip (map (cdpUnitId . cdmpPlan) ps) rs) of Just r -> r; Nothing -> case rs of (r : _) -> r; [] -> error "empty"
'''
def run(cmd, timeout=1200, inp=None): return subprocess.run(cmd, capture_output=True, timeout=timeout, input=inp)
def build():
    ghc = str(PINNED) if PINNED.is_file() else shutil.which("ghc"); assert ghc, "pinned GHC 9.14 not found"
    owned = [MSTG / n for n in ("StgMultiTargetPipeline.hs", "UnifiedMstgPhasePipe.hs", "PkgCasWriter.hs", "PkgCasReader.hs")] + [Path(__file__)]
    if BIN.is_file() and all(BIN.stat().st_mtime >= p.stat().st_mtime for p in owned): return
    BIN.parent.mkdir(parents=True, exist_ok=True); OBJ.mkdir(parents=True, exist_ok=True); src = OBJ / "Harness.hs"; src.write_text(HARNESS, encoding="utf-8")
    dirs = [ROOT / "native-hs" / d for d in ("mstg", "clr", "codegen", "declscc", "jstg", "llvm", "wasmgc")]
    pkgs = [x for p in ("base", "bytestring", "containers", "directory", "filepath", "unix") for x in ("-package", p)]
    r = run([ghc, "--make", "-j4", "-O1", "-Wall", "-Werror", "-threaded", "-hide-all-packages", *pkgs, *[f"-i{d}" for d in dirs], "-main-is", "Main", str(src), "-outputdir", str(OBJ), "-o", str(BIN)], 3600)
    assert r.returncode == 0, (r.stdout + r.stderr)[-4000:].decode(errors="ignore")
class CasMultimodEpochTriad(unittest.TestCase):
    @classmethod
    def setUpClass(cls): build(); cls.tmp = Path(tempfile.mkdtemp(prefix="w269-10-"))
    def test_triad(self):
        cas, arts = self.tmp / "cas", self.tmp / "arts"; cas.mkdir(); arts.mkdir()
        r = run([str(BIN), str(cas), str(arts)], 900); self.assertEqual(r.returncode, 0, r.stderr[-2000:])
        markers = ("leaf-edit-invalidates-dependents", "untouched-module-hits", "depths-topological", "target-isolation", "empty-target-refused", "empty-batch-refused", "duplicate-refused", "missing-dep-refused", "cycle-condensed", "cold-misses-all-targets", "artifacts-equal-direct", "leaf-edit-misses-all-targets", "unchanged-hits-all", "unrelated-edit-hits", "stale-epoch-misses", "casstore-probe", "cas-load-all-hit", "cas-leaf-misses-dependents", "cas-untouched-hits", "cas-wrong-target-miss", "meta-verified", "meta-tampered-refused", "corrupt-bmstg-refused", "corrupt-meta-refused", "corrupt-pack-refused")
        for m in markers: self.assertIn(b"OK " + m.encode(), r.stdout)
        for uid in ("A", "B", "Main", "C"): self.assertIn(b"OK store-key-probe/" + uid.encode(), r.stdout)
        for name, m in {"a.jar": b"PK\x03\x04", "a.dll": b"MZ", "a.bc": b"BC\xc0\xde", "a.wasm": b"\x00asm"}.items(): self.assertEqual((arts / name).read_bytes()[:len(m)], m, name)
    def test_regression_wiring(self):
        for f, needles in ((MSTG / "PkgCasWriter.hs", ("planCasDag", "CasDagPlan", "renderMetaDag")), (MSTG / "PkgCasReader.hs", ("checkCasMetaDag",)), (MSTG / "UnifiedMstgPhasePipe.hs", ("casDagPlanModules", "casProbeDag")), (MSTG / "StgMultiTargetPipeline.hs", ("compileModulesToTargetsDagCached", "DagCompileReport", "materializeWasmTopRefs"))):
            for n in needles: self.assertIn(n, f.read_text(encoding="utf-8"), f.name)
        self.assertEqual(find_banned_git_log_s([Path(__file__)]), [])
if __name__ == "__main__":
    unittest.main()
