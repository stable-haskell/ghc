#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Goal 0037 w271-s8d ModIface hash DAG selective rebuild triad (INV-QUAL-007).
Regression: whole-module DAG keys made a body-only upstream edit miss every
dependent, so unchanged downstream modules never hit .pkg-cas.
Positive (+): body-only A edit misses A only (B/Main/C hit .pkg-cas);
A signature (iface) edit misses A/B/Main deterministically, C hits.
Negative (-): empty iface/target/batch/dup/unknown-dep refused, wrong
target misses, tampered .bmstg sidecar refused. (.build/w271-s8d)
"""
from __future__ import annotations
import shutil, subprocess, sys, tempfile, unittest
from pathlib import Path
sys.path.insert(0, str(Path(__file__).resolve().parent))
from _jvm_test_cache import find_banned_git_log_s
ROOT = Path(__file__).resolve().parents[2]
MSTG = ROOT / "native-hs/mstg"
BIN = ROOT / ".build/w271-s8d/harness"
OBJ = ROOT / ".build/w271-s8d/obj"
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
import PkgCasWriter (CasDagPlan(..), CasFingerprint(..), CasLoaded(..), CasStoreResult(..), loadCasModuleTarget, mkCasFingerprint, planCasDagIface, CasIfaceDagSpec(..), storeCasModuleTarget, targetCasFingerprint)
import StgMultiTargetPipeline (DagIfaceModulePlan(..), dagIfacePlanModules)
import System.Environment (getArgs)
import System.Exit (exitFailure)
import System.IO (hPutStrLn, stderr)
failWith :: String -> IO a; failWith m = hPutStrLn stderr m >> exitFailure
both :: String -> Either String a -> IO a; both l r = case r of Left e -> failWith (l ++ ": " ++ e); Right x -> return x
fp1 :: CasFingerprint; fp1 = mkCasFingerprint "ghc-9.14:e1" "rts:1" "codegen:1"
bs :: String -> BS.ByteString; bs = BS.pack . map (fromIntegral . fromEnum)
bindFor :: String -> String -> MstgRhs -> MstgBind; bindFor mn nm rhs = MstgBind (MstgBinder (MstgIdent (Just "probe") (Just mn) "v" nm Nothing Nothing) [MstgRep "int"] (Just False)) rhs
litBind :: String -> String -> MstgBind; litBind nm lit = bindFor nm ("f" ++ nm) (MClosure "updatable" "dont-care" [] [] (MLit (NumberLit "int" lit)) (Just [MstgRep "int"]) Nothing)
refBind :: String -> String -> MstgBind; refBind nm dn = bindFor nm ("f" ++ nm) (MClosure "updatable" "dont-care" [] [] (MVar (MstgIdent (Just "probe") (Just (depMod dn)) "v" dn Nothing Nothing)) (Just [MstgRep "int"]) Nothing)
  where depMod "fA" = "A"; depMod "fB" = "B"; depMod _ = "A"
mkMod :: String -> MstgBind -> MstgModule; mkMod nm b = MstgModule "probe" nm "jvm25" "3.0" [] [] [] [] [] [MBindGroup False [b]]
modA :: String -> MstgModule; modA lit = mkMod "A" (litBind "A" lit); modB :: MstgModule; modB = mkMod "B" (refBind "B" "fA"); modMain :: MstgModule; modMain = mkMod "Main" (bindFor "Main" "entry" (MClosure "updatable" "dont-care" [] [] (MVar (MstgIdent (Just "probe") (Just "B") "v" "fB" Nothing Nothing)) (Just [MstgRep "int"]) Nothing)); modC :: String -> MstgModule; modC lit = mkMod "C" (litBind "C" lit)
batch :: String -> String -> [MstgModule]; batch litA litC = [modA litA, modB, modMain, modC litC]
specs :: String -> String -> String -> [CasIfaceDagSpec]
specs srcA ifA srcC = [CasIfaceDagSpec "probe/A" (bs srcA) (bs ifA) [], CasIfaceDagSpec "probe/B" (bs "src-B") (bs "iface-B") ["probe/A"], CasIfaceDagSpec "probe/Main" (bs "src-Main") (bs "iface-Main") ["probe/B"], CasIfaceDagSpec "probe/C" (bs srcC) (bs "iface-C") []]
keyOf :: String -> [CasDagPlan] -> String; keyOf uid ps = cdpKeyHex (fromMaybe (error "plan") (lookup uid [(cdpUnitId p, p) | p <- ps]))
unitFor :: CasFingerprint -> String -> String -> BS.ByteString -> PkgCasUnit; unitFor fpT mn occ bm = PkgCasUnit { puUnitId = "probe-1", puWireHash = cfCompiler fpT, puCallHash = cfCodegen fpT, puRtsHash = cfRts fpT, puIfaceHash = sha256 bm, puBackend = 1, puBits = 8, puPurity = 1, puPureProfile = True, puIndefinite = True, puModules = [ModuleSpec "probe" mn 1 0 0], puSccs = [SccSpec "probe" mn occ NsValue KindValue 1 False 0 0 0 1 0 0 [] [] 0 [] (BS.pack [1]) BS.empty (sha256 (BS.pack [1])) (sha256 BS.empty) Nothing], puReexports = [], puCoh = [], puFixities = [], puCodes = [], puHeaders = [], puLibs = [], puHoles = [] }
occOf :: String -> String; occOf "probe/A" = "fA"; occOf "probe/B" = "fB"; occOf "probe/C" = "fC"; occOf _ = "entry"
flipAt :: Int -> BS.ByteString -> BS.ByteString; flipAt i xl = BS.pack [if n == i then xor b 255 else b | (n, b) <- zip [0 ..] (BS.unpack xl)]
main :: IO ()
main = do
  (dir : _) <- getArgs
  let base = specs "src-A1" "iface-A1" "src-C9"; body = specs "src-A2" "iface-A1" "src-C9"; sig = specs "src-A1" "iface-A2" "src-C9"; cedit = specs "src-A1" "iface-A1" "src-C8"
      fpT = targetCasFingerprint fp1 "jvm"
  p0 <- both "p0" (planCasDagIface fp1 "jvm" base); pBody <- both "pb" (planCasDagIface fp1 "jvm" body); pSig <- both "ps" (planCasDagIface fp1 "jvm" sig); pC <- both "pc" (planCasDagIface fp1 "jvm" cedit)
  pRev <- both "pr" (planCasDagIface fp1 "jvm" (reverse base)); pAgain <- both "pa" (planCasDagIface fp1 "jvm" base)
  check "body-edit-misses-only-A" (keyOf "probe/A" p0 /= keyOf "probe/A" pBody && keyOf "probe/B" p0 == keyOf "probe/B" pBody && keyOf "probe/Main" p0 == keyOf "probe/Main" pBody && keyOf "probe/C" p0 == keyOf "probe/C" pBody)
  check "sig-edit-invalidates-dependents" (keyOf "probe/A" p0 /= keyOf "probe/A" pSig && keyOf "probe/B" p0 /= keyOf "probe/B" pSig && keyOf "probe/Main" p0 /= keyOf "probe/Main" pSig && keyOf "probe/C" p0 == keyOf "probe/C" pSig && keyOf "probe/Main" p0 == keyOf "probe/Main" pC)
  check "deterministic-reorder-stable" (pAgain == p0 && all (\u -> keyOf u pRev == keyOf u p0) ["probe/A", "probe/B", "probe/Main", "probe/C"])
  check "empty-iface-refused" (isLeft (planCasDagIface fp1 "jvm" [CasIfaceDagSpec "probe/A" (bs "s") BS.empty []]))
  check "empty-target-refused" (isLeft (planCasDagIface fp1 "" base)) >> check "empty-batch-refused" (isLeft (planCasDagIface fp1 "jvm" []))
  check "duplicate-refused" (isLeft (planCasDagIface fp1 "jvm" [CasIfaceDagSpec "probe/A" (bs "s") (bs "i") [], CasIfaceDagSpec "probe/A" (bs "t") (bs "j") []]))
  check "missing-dep-refused" (isLeft (planCasDagIface fp1 "jvm" [CasIfaceDagSpec "probe/B" (bs "s") (bs "i") ["probe/Z"]]))
  let mods = batch "1" "9"; byName nm = fromMaybe (error "mod") (lookup nm [(mstgName m, m) | m <- mods])
      ifaceConst mm = bs ("iface-" ++ mstgName mm)
      ifaceSig mm = bs ("iface-" ++ mstgName mm ++ if mstgName mm == "A" then "-v2" else "")
  w0 <- both "w0" (dagIfacePlanModules ifaceConst fp1 "jvm" mods); wBody <- both "wb" (dagIfacePlanModules ifaceConst fp1 "jvm" (batch "2" "9")); wSig <- both "ws" (dagIfacePlanModules ifaceSig fp1 "jvm" mods)
  let wk uid ws = cdpKeyHex (dimpPlan (fromMaybe (error "wplan") (lookup uid [(cdpUnitId (dimpPlan x), x) | x <- ws])))
  check "wrapper-body-hits-downstream" (wk "probe/B" w0 == wk "probe/B" wBody && wk "probe/Main" w0 == wk "probe/Main" wBody && wk "probe/A" w0 /= wk "probe/A" wBody)
  check "wrapper-sig-misses-downstream" (wk "probe/B" w0 /= wk "probe/B" wSig && wk "probe/Main" w0 /= wk "probe/Main" wSig && wk "probe/C" w0 == wk "probe/C" wSig)
  check "wrapper-empty-iface-refused" (isLeft (dagIfacePlanModules (const BS.empty) fp1 "jvm" mods))
  mapM_ (\p -> do let uid = cdpUnitId p; mm = byName (drop 6 uid); bm = freezeBinary mm; sp = fromMaybe (error "spec") (lookup uid [(cidsUnitId s, s) | s <- base])
                  sr <- storeCasModuleTarget dir fp1 "jvm" uid (cidsSource sp) (cdpDepKeys p) bm (BS.pack [7]) (unitFor fpT (mstgName mm) (occOf uid) bm)
                  case sr of Left e -> failWith ("store: " ++ show e); Right r -> check ("store-key-" ++ uid) (csrKey r == cdpKey p)) p0
  let loadWith ps spList uid = let sp = fromMaybe (error "spec") (lookup uid [(cidsUnitId s, s) | s <- spList]); pl = fromMaybe (error "plan") (lookup uid [(cdpUnitId q, q) | q <- ps]) in loadCasModuleTarget dir fp1 "jvm" uid (cidsSource sp) (cdpDepKeys pl)
  r0 <- mapM (loadWith p0 base) ["probe/A", "probe/B", "probe/Main", "probe/C"]; check "pkgcas-unchanged-all-hit" (all isRight r0)
  rB <- mapM (loadWith pBody body) ["probe/A", "probe/B", "probe/Main", "probe/C"]
  check "pkgcas-body-downstream-hit" (isLeft (rB !! 0) && isRight (rB !! 1) && isRight (rB !! 2) && isRight (rB !! 3))
  rS <- mapM (loadWith pSig sig) ["probe/A", "probe/B", "probe/Main", "probe/C"]
  check "pkgcas-sig-dependents-miss" (isLeft (rS !! 0) && isLeft (rS !! 1) && isLeft (rS !! 2) && isRight (rS !! 3))
  badT <- loadCasModuleTarget dir fp1 "clr" "probe/C" (bs "src-C9") (cdpDepKeys (fromMaybe (error "p") (lookup "probe/C" [(cdpUnitId q, q) | q <- p0]))); check "pkgcas-wrong-target-miss" (isLeft badT)
  let clC = fromRight (r0 !! 3); baseC = take (length (clPkgCas clC) - 8) (clPkgCas clC)
  bmRaw <- BS.readFile (baseC ++ ".bmstg"); BS.writeFile (baseC ++ ".bmstg") (flipAt 12 bmRaw)
  badBm <- loadWith p0 base "probe/C"; check "pkgcas-corrupt-bmstg-refused" (isLeft badBm && not (isPrefixOf "cas-miss" (leftMsg badBm)))
  where
    isLeft (Left _) = True; isLeft (Right _) = False; isRight (Right _) = True; isRight (Left _) = False
    leftMsg (Left m) = m; leftMsg (Right _) = ""
    check n ok = if ok then putStrLn ("OK " ++ n) else failWith ("FAIL " ++ n)
    fromRight (Right x) = x; fromRight (Left e) = error e
'''
def run(cmd, timeout=1200): return subprocess.run(cmd, capture_output=True, timeout=timeout)
def build():
    ghc = shutil.which("ghc") or ""
    assert ghc, "ghc (fast PATH toolchain) not found"
    owned = [MSTG / n for n in ("StgMultiTargetPipeline.hs", "PkgCasWriter.hs")] + [Path(__file__)]
    if BIN.is_file() and all(BIN.stat().st_mtime >= p.stat().st_mtime for p in owned): return
    BIN.parent.mkdir(parents=True, exist_ok=True); OBJ.mkdir(parents=True, exist_ok=True)
    (OBJ / "Harness.hs").write_text(HARNESS, encoding="utf-8")
    dirs = [ROOT / "native-hs" / d for d in ("mstg", "clr", "codegen", "declscc", "jstg", "llvm", "wasmgc")]
    pkgs = [x for p in ("base", "bytestring", "containers", "directory", "filepath", "unix") for x in ("-package", p)]
    flags = ["-Wall", "-Werror", "-Wcompat", "-Wincomplete-uni-patterns", "-Wincomplete-record-updates"]
    r = run([ghc, "--make", "-j2", "-O1", *flags, "-threaded", "-hide-all-packages", *pkgs, *[f"-i{d}" for d in dirs], "-main-is", "Main", str(OBJ / "Harness.hs"), "-outputdir", str(OBJ), "-o", str(BIN)], 3600)
    assert r.returncode == 0, (r.stdout + r.stderr)[-4000:].decode(errors="ignore")
class ModIfaceDagRebuildTriad(unittest.TestCase):
    @classmethod
    def setUpClass(cls): build(); cls.tmp = Path(tempfile.mkdtemp(prefix="w271-s8d-"))
    def test_triad(self):
        self.assertLessEqual(len(Path(__file__).read_text(encoding="utf-8").splitlines()), 145)
        cas = self.tmp / "cas"; cas.mkdir()
        r = run([str(BIN), str(cas)], 900); self.assertEqual(r.returncode, 0, r.stderr[-2000:])
        for m in ("body-edit-misses-only-A", "sig-edit-invalidates-dependents", "deterministic-reorder-stable", "empty-iface-refused", "empty-target-refused", "empty-batch-refused", "duplicate-refused", "missing-dep-refused", "wrapper-body-hits-downstream", "wrapper-sig-misses-downstream", "wrapper-empty-iface-refused", "pkgcas-unchanged-all-hit", "pkgcas-body-downstream-hit", "pkgcas-sig-dependents-miss", "pkgcas-wrong-target-miss", "pkgcas-corrupt-bmstg-refused"):
            self.assertIn(b"OK " + m.encode(), r.stdout, m)
        for uid in ("probe/A", "probe/B", "probe/Main", "probe/C"): self.assertIn(b"OK store-key-" + uid.encode(), r.stdout)
    def test_regression_wiring(self):
        for f, needles in ((MSTG / "PkgCasWriter.hs", ("planCasDagIface", "CasIfaceDagSpec")), (MSTG / "StgMultiTargetPipeline.hs", ("dagIfacePlanModules", "DagIfaceModulePlan"))):
            for n in needles: self.assertIn(n, f.read_text(encoding="utf-8"), f.name)
        self.assertEqual(find_banned_git_log_s([Path(__file__)]), [])
if __name__ == "__main__":
    unittest.main()
