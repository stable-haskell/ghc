#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Goal 0037 w273-s8b 4-target incremental .pkg-cas rebuild triad (INV-QUAL-007).
Regression: iface-selective DAG keys were proven for jvm only (w271); no
end-to-end path bound jvm/llvm/clr/wasmgc artifacts to the entry module's
iface-selective key, so an upstream interface bump could serve stale
artifacts on some target while others missed.
Positive (+): cold 4-target compile misses all, warm unchanged hits all
(byte-identical artifacts == direct), .pkg-cas loads hit for all modules
x all four targets; unchanged leaf C keeps its key/entry after the bump.
Negative (-): upstream A iface bump deterministically misses A/B/Main
entries and all four target artifacts (new keys, then hit at the new key);
empty/dup target list, empty iface refused; flipped leaf .bmstg refused.
Obj under .build/w273-s8b/obj.
"""
from __future__ import annotations
import shutil, subprocess, sys, tempfile, unittest
from pathlib import Path
sys.path.insert(0, str(Path(__file__).resolve().parent))
from _jvm_test_cache import cached_javac, find_banned_git_log_s, resolve_javac
ROOT = Path(__file__).resolve().parents[2]
MSTG = ROOT / "native-hs/mstg"
BIN = ROOT / ".build/w273-s8b/harness"
OBJ = ROOT / ".build/w273-s8b/obj"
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
import PkgCasWriter (CasDagPlan(..), CasFingerprint(..), CasIfaceDagSpec(..), CasLoaded(..), CasStoreResult(..), casFourTargets, loadCasModuleTarget, mkCasFingerprint, planCasDagIfaceTargets, storeCasModuleTarget, targetCasFingerprint)
import StgMultiTargetPipeline (DagCompileReport(..), DagModuleReport(..), MultiTarget(..), PipelineOpts(..), TargetArtifact(..), compileModulesToTargets, compileModulesToTargetsIfaceDagCached, emptyEpochCache, targetSuffix)
import UnifiedMstgPhasePipe (casDagUnitId)
import System.Environment (getArgs)
import System.Exit (exitFailure)
import System.FilePath ((</>))
import System.IO (hPutStrLn, stderr)
failWith :: String -> IO a; failWith m = hPutStrLn stderr m >> exitFailure
both :: String -> Either String a -> IO a; both l r = case r of Left e -> failWith (l ++ ": " ++ e); Right x -> return x
bs :: String -> BS.ByteString; bs = BS.pack . map (fromIntegral . fromEnum)
tgts :: [MultiTarget]; tgts = [TargetJvmJar, TargetCilDll, TargetLlvmBc, TargetWasmGc]
opts :: PipelineOpts; opts = PipelineOpts "entry" tgts False False
fp1 :: CasFingerprint; fp1 = mkCasFingerprint "ghc-9.14:e1" "rts:1" "codegen:1"
bindFor :: String -> String -> MstgRhs -> MstgBind; bindFor mn nm rhs = MstgBind (MstgBinder (MstgIdent (Just "probe") (Just mn) "v" nm Nothing Nothing) [MstgRep "int"] (Just False)) rhs
litBind :: String -> String -> String -> MstgBind; litBind mn nm lit = bindFor mn nm (MClosure "updatable" "dont-care" [] [] (MLit (NumberLit "int" lit)) (Just [MstgRep "int"]) Nothing)
refBind :: String -> String -> String -> String -> MstgBind; refBind mn nm dm dn = bindFor mn nm (MClosure "updatable" "dont-care" [] [] (MVar (MstgIdent (Just "probe") (Just dm) "v" dn Nothing Nothing)) (Just [MstgRep "int"]) Nothing)
mkMod :: String -> MstgBind -> MstgModule; mkMod nm b = MstgModule "probe" nm "jvm25" "3.0" [] [] [] [] [] [MBindGroup False [b]]
modA, modB, modMain, modC :: MstgModule
modA = mkMod "A" (litBind "A" "fa" "1"); modB = mkMod "B" (refBind "B" "fb" "A" "fa"); modMain = mkMod "Main" (refBind "Main" "entry" "B" "fb"); modC = mkMod "C" (litBind "C" "fc" "9")
b1 :: [MstgModule]; b1 = [modA, modB, modMain, modC]
iface1, iface2 :: MstgModule -> BS.ByteString
iface1 mm = bs ("iface-" ++ mstgName mm); iface2 mm = bs ("iface-" ++ mstgName mm ++ (if mstgName mm == "A" then "-v2" else ""))
depsFor :: String -> [String]; depsFor "B" = ["probe/A"]; depsFor "Main" = ["probe/B"]; depsFor _ = []
specsOf :: (MstgModule -> BS.ByteString) -> [CasIfaceDagSpec]; specsOf ifc = [CasIfaceDagSpec (casDagUnitId mm) (freezeBinary mm) (ifc mm) (depsFor (mstgName mm)) | mm <- b1]
modOf :: String -> MstgModule; modOf uid = fromMaybe (error "mod") (lookup uid [(casDagUnitId mm, mm) | mm <- b1])
occOf :: String -> String; occOf "probe/A" = "fa"; occOf "probe/B" = "fb"; occOf "probe/C" = "fc"; occOf _ = "entry"
unitFor :: CasFingerprint -> String -> String -> BS.ByteString -> PkgCasUnit; unitFor fpT mn occ bm = PkgCasUnit { puUnitId = "probe-1", puWireHash = cfCompiler fpT, puCallHash = cfCodegen fpT, puRtsHash = cfRts fpT, puIfaceHash = sha256 bm, puBackend = 1, puBits = 8, puPurity = 1, puPureProfile = True, puIndefinite = True, puModules = [ModuleSpec "probe" mn 1 0 0], puSccs = [SccSpec "probe" mn occ NsValue KindValue 1 False 0 0 0 1 0 0 [] [] 0 [] (BS.pack [1]) BS.empty (sha256 (BS.pack [1])) (sha256 BS.empty) Nothing], puReexports = [], puCoh = [], puFixities = [], puCodes = [], puHeaders = [], puLibs = [], puHoles = [] }
hitsOf :: DagCompileReport -> [Bool]; hitsOf = map (\(_, _, h) -> h) . dcrTargetKeys
tkeysOf :: DagCompileReport -> [(String, String)]; tkeysOf = map (\(n, k, _) -> (n, k)) . dcrTargetKeys
mkeysOf :: DagCompileReport -> [(String, String)]; mkeysOf = map (\r -> (dmrUnitId r, dmrKeyHex r)) . dcrModules
artsEq :: [TargetArtifact] -> [TargetArtifact] -> Bool; artsEq xs ys = length xs == length ys && and (zipWith (\(TargetArtifact _ a _) (TargetArtifact _ b _) -> a == b) xs ys)
allPlans :: [(String, [CasDagPlan])] -> [(String, CasDagPlan)]; allPlans ps = [(t, p) | (t, qs) <- ps, p <- qs]
flipAt :: Int -> BS.ByteString -> BS.ByteString; flipAt i xl = BS.pack [if n == i then xor b 255 else b | (n, b) <- zip [0 ..] (BS.unpack xl)]
main :: IO ()
main = do
  (dir : dir2 : _) <- getArgs
  (a1, c1, r1) <- both "cold" (compileModulesToTargetsIfaceDagCached iface1 fp1 emptyEpochCache opts b1)
  check "cold-misses-4targets" (hitsOf r1 == [False, False, False, False] && length a1 == 4)
  direct <- both "direct" (compileModulesToTargets opts b1); check "artifacts-equal-direct" (artsEq a1 direct)
  (aW, _cW, rW) <- both "warm" (compileModulesToTargetsIfaceDagCached iface1 fp1 c1 opts b1)
  check "unchanged-hits-4targets" (hitsOf rW == [True, True, True, True] && tkeysOf rW == tkeysOf r1 && artsEq aW a1)
  (a2, c2, r2) <- both "bump" (compileModulesToTargetsIfaceDagCached iface2 fp1 c1 opts b1)
  check "iface-bump-misses-4targets" (hitsOf r2 == [False, False, False, False] && all (\k -> k `notElem` tkeysOf r1) (tkeysOf r2))
  check "iface-bump-artifacts-byte-identical" (artsEq a2 a1)
  check "leaf-key-unchanged-after-bump" (lookup "probe/C" (mkeysOf r1) == lookup "probe/C" (mkeysOf r2) && lookup "probe/Main" (mkeysOf r1) /= lookup "probe/Main" (mkeysOf r2) && lookup "probe/A" (mkeysOf r1) /= lookup "probe/A" (mkeysOf r2))
  (_a3, _c3, r3) <- both "bump-again" (compileModulesToTargetsIfaceDagCached iface2 fp1 c2 opts b1)
  check "bump-deterministic-newkey-hits" (hitsOf r3 == [True, True, True, True] && tkeysOf r3 == tkeysOf r2)
  check "iface-compile-empty-refused" (isLeft (compileModulesToTargetsIfaceDagCached (const BS.empty) fp1 emptyEpochCache opts b1))
  plans0 <- both "plans0" (planCasDagIfaceTargets fp1 casFourTargets (specsOf iface1))
  plansB <- both "plansB" (planCasDagIfaceTargets fp1 casFourTargets (specsOf iface2))
  plansB2 <- both "plansB2" (planCasDagIfaceTargets fp1 casFourTargets (specsOf iface2))
  check "four-target-plan-order-and-determinism" (map fst plans0 == casFourTargets && plansB == plansB2 && length (allPlans plans0) == 16)
  check "empty-target-list-refused" (isLeft (planCasDagIfaceTargets fp1 [] (specsOf iface1))) >> check "dup-target-refused" (isLeft (planCasDagIfaceTargets fp1 ["jvm", "jvm"] (specsOf iface1)))
  check "empty-target-refused" (isLeft (planCasDagIfaceTargets fp1 [""] (specsOf iface1))) >> check "empty-iface-refused" (isLeft (planCasDagIfaceTargets fp1 casFourTargets [CasIfaceDagSpec "probe/A" (bs "s") BS.empty []]))
  mapM_ (\(t, p) -> do let uid = cdpUnitId p; mm = modOf uid; bm = freezeBinary mm
                       sr <- storeCasModuleTarget dir fp1 t uid bm (cdpDepKeys p) bm (BS.pack [7]) (unitFor (targetCasFingerprint fp1 t) (mstgName mm) (occOf uid) bm)
                       case sr of Left e -> failWith ("store: " ++ show e); Right r -> check ("store-" ++ t ++ "-" ++ uid) (csrKey r == cdpKey p && not (csrReused r))) (allPlans plans0)
  loaded0 <- mapM (loadOne dir) (allPlans plans0); check "pkgcas-unchanged-16-hit" (length loaded0 == 16 && all isRight3 loaded0)
  loadedB <- mapM (loadOne dir) (allPlans plansB)
  check "pkgcas-leaf-hits-4targets-after-bump" (all (\t -> isR (resOf "probe/C" loadedB t)) casFourTargets)
  check "pkgcas-bump-misses-dependents-4targets" (all (\t -> all (\u -> isMiss (resOf u loadedB t)) ["probe/A", "probe/B", "probe/Main"]) casFourTargets)
  loadedB2 <- mapM (loadOne dir) (allPlans plansB)
  check "pkgcas-bump-miss-deterministic" (leftOf "jvm" "probe/Main" loadedB2 == leftOf "jvm" "probe/Main" loadedB && leftOf "jvm" "probe/Main" loadedB /= "")
  let clC = case resOf "probe/C" loadedB "jvm" of Just (Right cl) -> cl; _ -> error "leaf jvm load"
      baseC = take (length (clPkgCas clC) - 8) (clPkgCas clC)
  bmRaw <- BS.readFile (baseC ++ ".bmstg"); BS.writeFile (baseC ++ ".bmstg") (flipAt 12 bmRaw)
  badC <- loadCasModuleTarget dir fp1 "jvm" "probe/C" (freezeBinary modC) (cdpDepKeys (planAt "jvm" "probe/C" plans0))
  check "corrupt-leaf-bmstg-refused" (case badC of Left m -> not ("cas-miss:" `isPrefixOf` m); Right _ -> False)
  mapM_ (\(TargetArtifact t b _) -> BS.writeFile (dir2 </> ("a" ++ targetSuffix t)) b) a1
  where
    isLeft (Left _) = True; isLeft (Right _) = False
    check n ok = if ok then putStrLn ("OK " ++ n) else failWith ("FAIL " ++ n)
    loadOne d (t, p) = do r <- loadCasModuleTarget d fp1 t (cdpUnitId p) (freezeBinary (modOf (cdpUnitId p))) (cdpDepKeys p); return (t, cdpUnitId p, r)
    resOf uid rs t = lookup (t, uid) [((tt, uu), r) | (tt, uu, r) <- rs]
    isR (Just (Right _)) = True; isR _ = False
    isMiss (Just (Left m)) = "cas-miss:" `isPrefixOf` m; isMiss _ = False
    isRight3 (_, _, Right _) = True; isRight3 _ = False
    leftOf t uid rs = case resOf uid rs t of Just (Left m) -> m; _ -> ""
    planAt t uid ps = case lookup uid [(cdpUnitId p, p) | p <- fromMaybe [] (lookup t ps)] of Just p -> p; Nothing -> error "planAt"
'''
def run(cmd, timeout=1200): return subprocess.run(cmd, capture_output=True, timeout=timeout)
def build():
    ghc = shutil.which("ghc"); assert ghc, "ghc (fast PATH toolchain) not found"
    owned = [MSTG / n for n in ("StgMultiTargetPipeline.hs", "PkgCasWriter.hs")] + [Path(__file__)]
    if BIN.is_file() and all(BIN.stat().st_mtime >= p.stat().st_mtime for p in owned): return
    BIN.parent.mkdir(parents=True, exist_ok=True); OBJ.mkdir(parents=True, exist_ok=True); (OBJ / "Harness.hs").write_text(HARNESS, encoding="utf-8")
    dirs = [ROOT / "native-hs" / d for d in ("mstg", "clr", "codegen", "declscc", "jstg", "llvm", "wasmgc")]
    pkgs = [x for p in ("base", "bytestring", "containers", "directory", "filepath", "unix") for x in ("-package", p)]
    r = run([ghc, "--make", "-j2", "-O1", "-Wall", "-Werror", "-Wcompat", "-Wincomplete-uni-patterns", "-Wincomplete-record-updates", "-threaded", "-hide-all-packages", *pkgs, *[f"-i{d}" for d in dirs], "-main-is", "Main", str(OBJ / "Harness.hs"), "-outputdir", str(OBJ), "-o", str(BIN)], 3600)
    assert r.returncode == 0, (r.stdout + r.stderr)[-4000:].decode(errors="ignore")
PROBE = "import java.io.File;import java.util.jar.JarFile;import java.util.Enumeration;import java.util.jar.JarEntry;\npublic class Probe{public static void main(String[]a)throws Exception{try(JarFile j=new JarFile(new File(a[0]))){Enumeration<JarEntry> e=j.entries();int n=0;while(e.hasMoreElements()){if(e.nextElement().getName().endsWith(\".class\"))n++;}System.out.println(\"classes=\"+n);if(n==0)System.exit(3);}}}\n"
class Cas4TargetIncrementalTriad(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        build(); cls.tmp = Path(tempfile.mkdtemp(prefix="w273-s8b-")); cas, cls.arts = cls.tmp / "cas", cls.tmp / "arts"; cas.mkdir(); cls.arts.mkdir()
        cls.r = run([str(BIN), str(cas), str(cls.arts)], 900); assert cls.r.returncode == 0, cls.r.stderr[-2000:]
    def test_positive_warm_hit_and_leaf_hit(self):
        for m in ("cold-misses-4targets", "artifacts-equal-direct", "unchanged-hits-4targets", "leaf-key-unchanged-after-bump", "four-target-plan-order-and-determinism", "pkgcas-unchanged-16-hit", "pkgcas-leaf-hits-4targets-after-bump", "store-jvm-probe/C", "store-wasmgc-probe/Main"): self.assertIn(b"OK " + m.encode(), self.r.stdout, m)
        for name, m in {"a.jar": b"PK\x03\x04", "a.dll": b"MZ", "a.bc": b"BC\xc0\xde", "a.wasm": b"\x00asm"}.items(): self.assertEqual((self.arts / name).read_bytes()[:len(m)], m, name)
        try: javac = resolve_javac()
        except FileNotFoundError: self.skipTest("javac unavailable for jar probe")
        src = self.tmp / "Probe.java"; src.write_text(PROBE, encoding="utf-8"); out = cached_javac([src], javac_bin=javac)
        p = run([str(Path(javac).parent / "java"), "-cp", str(out), "Probe", str(self.arts / "a.jar")], 120); self.assertEqual(p.returncode, 0, p.stderr[-1000:]); self.assertIn(b"classes=", p.stdout)
    def test_negative_bump_miss_and_refusals(self):
        for m in ("iface-bump-misses-4targets", "iface-bump-artifacts-byte-identical", "bump-deterministic-newkey-hits", "pkgcas-bump-misses-dependents-4targets", "pkgcas-bump-miss-deterministic", "empty-target-list-refused", "dup-target-refused", "empty-target-refused", "empty-iface-refused", "iface-compile-empty-refused", "corrupt-leaf-bmstg-refused"): self.assertIn(b"OK " + m.encode(), self.r.stdout, m)
    def test_regression_wiring_and_loc(self):
        self.assertLessEqual(len(Path(__file__).read_text(encoding="utf-8").splitlines()), 145)
        for f, needles in ((MSTG / "PkgCasWriter.hs", ("planCasDagIfaceTargets", "cas-iface-targets")), (MSTG / "StgMultiTargetPipeline.hs", ("compileModulesToTargetsIfaceDagCached", "compileDagCachedWith"))):
            for n in needles: self.assertIn(n, f.read_text(encoding="utf-8"), f.name)
        self.assertEqual(find_banned_git_log_s([Path(__file__)]), [])
if __name__ == "__main__": unittest.main()
