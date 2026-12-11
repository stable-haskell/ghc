#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Goal 0037 w288 triad: PhaseIrs composition across MstgBridge/MstgDriverPipeline.
Regression: FrozenIr/freezeFrozenIr/thawFrozenIr/stgToMstgModule absent; non-canonical
tycon order froze differently and an unknown-magic stream had no driver re-entry.
Positive (+): all four sample IRs freeze/thaw identically, canonical fingerprint is
order-invariant and change-sensitive, Stg<->Mstg/Jstg and Ustg round-trips hold
(modulo documented type/IdInfo/closure-rep erasure, normalized in-harness).
Negative (-): empty/short/bad-magic/version-flip/trailing/truncated/non-canonical
bytes, Core/Cmm-to-Mstg, MTmcLoop node, bogus rep spelling, non-unarised Stg refuse.
"""
from __future__ import annotations
import glob, os, shutil, subprocess, sys, unittest
from pathlib import Path
sys.path.insert(0, str(Path(__file__).resolve().parent))
from _jvm_test_cache import find_banned_git_log_s
ROOT = Path(__file__).resolve().parents[2]
MSTG = ROOT / "native-hs/mstg"
BIN = ROOT / ".build/w288-g01/harness"
OBJ = ROOT / ".build/w288-g01/obj"
PINNED = Path("/nix/store/yvg3dxx4hl7dn6r0m4vxzvgdw80zngyi-ghc-jvm-native-oracle-9.14/bin/ghc")
HARNESS = r'''
module Main (main) where
import qualified Data.ByteString as BS
import MstgAst
import MstgBridge (mstgToStgModule, stgToMstgModule, stgToUstgModule, ustgToStgModule, stgToJstgDoc, jstgDocToStgModule)
import MstgDriverPipeline (freezeFrozenIr, thawFrozenIr, frozenIrFingerprint, frozenIrToMstg, thawFrozenIrToMstg, frozenIrFileName)
import qualified PhaseIrs as PI
import DualWireCodec (freezeBin)
import System.Exit (exitFailure)
import System.IO (hPutStrLn, stderr)
failWith :: String -> IO a; failWith m = hPutStrLn stderr m >> exitFailure
check :: String -> Bool -> IO (); check n ok = if ok then putStrLn ("OK " ++ n) else failWith ("FAIL " ++ n)
isL :: Either a b -> Bool; isL (Left _) = True; isL (Right _) = False
isR :: Either a b -> Bool; isR (Right _) = True; isR (Left _) = False
normRep :: PI.PrimRep -> String; normRep r = case r of PI.LiftedRep -> "lifted"; PI.IntRep -> "int"; _ -> "other"
normId :: PI.StgId -> PI.StgId; normId sid = sid { PI.sidType = PI.LitTy (case PI.sidReps sid of [] -> "lifted"; (r:_) -> normRep r), PI.sidInfo = PI.stdIdInfo }
normCi :: PI.ClosureInfo -> PI.ClosureInfo; normCi ci = ci { PI.ciReps = [], PI.ciCaptures = map normId (PI.ciCaptures ci) }
normArg :: PI.StgArg -> PI.StgArg; normArg a = case a of PI.StgVarArg s -> PI.StgVarArg (normId s); PI.StgLitArg l -> PI.StgLitArg l
normAlt :: PI.StgAlt -> PI.StgAlt; normAlt (PI.StgAlt c bs e) = PI.StgAlt c (map normId bs) (normE e)
normRhs :: PI.StgRhs -> PI.StgRhs; normRhs r = case r of PI.StgCon dc a -> PI.StgCon dc (map normArg a); PI.StgThunk ci e -> PI.StgThunk (normCi ci) (normE e); PI.StgFun ci a e -> PI.StgFun (normCi ci) (map normId a) (normE e)
normBind :: PI.StgBind -> PI.StgBind; normBind b = case b of PI.StgNonRec s r -> PI.StgNonRec (normId s) (normRhs r); PI.StgRec ps -> PI.StgRec [(normId s, normRhs r) | (s,r) <- ps]
normE :: PI.StgExpr -> PI.StgExpr; normE e = case e of PI.SVar s -> PI.SVar (normId s); PI.SLit l -> PI.SLit l; PI.SApp f a -> PI.SApp (normId f) (map normArg a); PI.SCon dc a -> PI.SCon dc (map normArg a); PI.SOp n a -> PI.SOp n (map normArg a); PI.SLet b e2 -> PI.SLet (normBind b) (normE e2); PI.SCase s b a -> PI.SCase (normE s) (normId b) (map normAlt a); PI.STick t e2 -> PI.STick t (normE e2)
normMod :: PI.StgModule -> PI.StgModule; normMod m = PI.StgModule (PI.smodName m) (PI.smodTyCons m) (map normBind (PI.smodBinds m))
twoTyStg :: PI.StgModule; twoTyStg = PI.sampleStgModule { PI.smodTyCons = [PI.boolTyCon, PI.intTyCon] }
revTyStg :: PI.StgModule; revTyStg = PI.sampleStgModule { PI.smodTyCons = [PI.intTyCon, PI.boolTyCon] }
renamedStg :: PI.StgModule; renamedStg = PI.sampleStgModule { PI.smodName = "Other" }
withFirstBind :: (MstgBind -> MstgBind) -> MstgModule -> MstgModule
withFirstBind f mm = mm { mstgItems = case mstgItems mm of (MBindGroup r (b:bs):rest) -> MBindGroup r (f b : bs) : rest; items -> items }
badRepMod :: MstgModule; badRepMod = withFirstBind (\(MstgBind bd rhs) -> MstgBind (MstgBinder (binderIdent bd) [MstgRep "bogus"] Nothing) rhs) (stgToMstgModule PI.sampleStgModule)
tmcMod :: MstgModule; tmcMod = withFirstBind (\(MstgBind bd _) -> MstgBind bd (MThunk (MTmcLoop bd (MLitArg (NumberLit "int" "0")) (MLit (NumberLit "int" "0")) (binderIdent bd) (binderIdent bd) (binderIdent bd)))) (stgToMstgModule PI.sampleStgModule)
main :: IO (); main = do
  let samples = [("core", PI.FrozenCore PI.sampleCoreModule), ("stg", PI.FrozenStg PI.sampleStgModule), ("ustg", PI.FrozenUstg PI.sampleUstgModule), ("cmm", PI.FrozenCmm PI.sampleCmmModule)]
  mapM_ (\(n,f) -> check ("freeze-thaw-" ++ n) (thawFrozenIr (freezeFrozenIr f) == Right f)) samples
  check "file-stg" (frozenIrFileName (PI.FrozenStg PI.sampleStgModule) == "Sample.bstg")
  check "canon-freeze-eq" (freezeFrozenIr (PI.FrozenStg twoTyStg) == freezeFrozenIr (PI.FrozenStg revTyStg))
  check "canon-fp-eq" (frozenIrFingerprint (PI.FrozenStg twoTyStg) == frozenIrFingerprint (PI.FrozenStg revTyStg))
  check "fp-changes" (frozenIrFingerprint (PI.FrozenStg PI.sampleStgModule) /= frozenIrFingerprint (PI.FrozenStg renamedStg))
  check "fp-len16" (length (frozenIrFingerprint (PI.FrozenStg PI.sampleStgModule)) == 16)
  case mstgToStgModule (stgToMstgModule PI.sampleStgModule) of Right back -> check "stg-mstg-stg-norm" (normMod back == normMod PI.sampleStgModule); Left e -> failWith e
  check "ustg-roundtrip" (stgToUstgModule (ustgToStgModule PI.sampleUstgModule) == Right PI.sampleUstgModule)
  case stgToJstgDoc PI.sampleStgModule of
    Right doc -> case jstgDocToStgModule jvm25Profile doc of
      Right back -> check "stg-jstg-stg-norm" (normMod back == normMod PI.sampleStgModule)
      Left e -> failWith e
    Left e -> failWith e
  check "driver-ustg-to-mstg" (isR (frozenIrToMstg (PI.FrozenUstg PI.sampleUstgModule)))
  check "driver-stg-bytes-to-mstg" (isR (thawFrozenIrToMstg (freezeFrozenIr (PI.FrozenStg PI.sampleStgModule))))
  let good = freezeFrozenIr (PI.FrozenStg PI.sampleStgModule)
  check "neg-empty" (isL (thawFrozenIr BS.empty))
  check "neg-short" (isL (thawFrozenIr (BS.pack [66,83,84])))
  check "neg-badmagic" (isL (thawFrozenIr (BS.pack [88,88,88,88,0,0,0,1,65,0,0,0,0])))
  check "neg-version" (isL (thawFrozenIr (BS.concat [BS.take 7 good, BS.pack [2], BS.drop 8 good])))
  check "neg-trailing" (isL (thawFrozenIr (BS.snoc good 0)))
  check "neg-trunc" (isL (thawFrozenIr (BS.take (BS.length good - 1) good)))
  check "neg-magicflip" (isL (thawFrozenIr (BS.concat [BS.pack [66,83,84,88], BS.drop 4 good])))
  check "neg-noncanon" (isL (thawFrozenIr (freezeBin twoTyStg)))
  check "neg-core-to-mstg" (isL (frozenIrToMstg (PI.FrozenCore PI.sampleCoreModule)))
  check "neg-cmm-to-mstg" (isL (frozenIrToMstg (PI.FrozenCmm PI.sampleCmmModule)))
  check "neg-tmc" (isL (mstgToStgModule tmcMod))
  check "neg-bogusrep" (isL (mstgToStgModule badRepMod))
  check "neg-notunarised" (isL (stgToUstgModule PI.sampleStgModule))
  putStrLn "ALL-OK"
'''
def build():
    ghc = str(PINNED) if PINNED.is_file() else shutil.which("ghc"); assert ghc, "pinned GHC 9.14 not found"
    owned = [MSTG / n for n in ("PhaseIrs.hs", "MstgBridge.hs", "MstgDriverPipeline.hs")] + [Path(__file__)]
    if BIN.is_file() and all(BIN.stat().st_mtime >= p.stat().st_mtime for p in owned): return
    BIN.parent.mkdir(parents=True, exist_ok=True); OBJ.mkdir(parents=True, exist_ok=True); src = OBJ / "Harness.hs"; src.write_text(HARNESS, encoding="utf-8")
    dirs = [ROOT / "native-hs" / d for d in ("mstg", "clr", "codegen", "declscc", "jstg", "llvm", "wasmgc", "ghcd")]
    pkgs = [x for p in ("base", "bytestring", "containers", "directory", "filepath") for x in ("-package", p)]
    env = dict(os.environ); iconv = sorted(glob.glob("/nix/store/*-libiconv-115.100.1/lib"))
    if iconv: env["LIBRARY_PATH"] = iconv[0] + os.pathsep + env.get("LIBRARY_PATH", "")
    r = subprocess.run([ghc, "--make", "-j4", "-O1", "-Wall", "-Werror", "-Wcompat", "-Wincomplete-uni-patterns", "-threaded", "-hide-all-packages", *pkgs, *[f"-i{d}" for d in dirs], "-main-is", "Main", str(src), "-outputdir", str(OBJ), "-o", str(BIN)], capture_output=True, timeout=3600, env=env)
    assert r.returncode == 0, (r.stdout + r.stderr)[-4000:].decode(errors="ignore")
class W288BridgePipelineTriad(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        build(); r = subprocess.run([str(BIN)], capture_output=True, timeout=300); assert r.returncode == 0, r.stderr[-2000:]; cls.out = r.stdout.decode()
    def test_positive_freeze_thaw_bridge_roundtrips(self):
        for m in ("freeze-thaw-core", "freeze-thaw-stg", "freeze-thaw-ustg", "freeze-thaw-cmm", "canon-freeze-eq", "canon-fp-eq", "fp-changes", "stg-mstg-stg-norm", "ustg-roundtrip", "stg-jstg-stg-norm", "driver-ustg-to-mstg", "driver-stg-bytes-to-mstg", "ALL-OK"): self.assertIn("OK " + m if not m == "ALL-OK" else m, self.out)
    def test_regression_wiring_present(self):
        for f, needles in ((MSTG / "PhaseIrs.hs", ("data FrozenIr", "frozenCanonical", "tagForMagic")), (MSTG / "MstgBridge.hs", ("stgToMstgModule", "mstgToStgModule", "stgToUstgModule")), (MSTG / "MstgDriverPipeline.hs", ("freezeFrozenIr", "thawFrozenIr", "frozenIrFingerprint", "thawFrozenIrToMstg"))):
            src = f.read_text(encoding="utf-8")
            for n in needles: self.assertIn(n, src, f.name)
        self.assertEqual(find_banned_git_log_s([Path(__file__)]), [])
    def test_negative_corrupt_and_failclosed_refused(self):
        for m in ("neg-empty", "neg-short", "neg-badmagic", "neg-version", "neg-trailing", "neg-trunc", "neg-magicflip", "neg-noncanon", "neg-core-to-mstg", "neg-cmm-to-mstg", "neg-tmc", "neg-bogusrep", "neg-notunarised"): self.assertIn("OK " + m, self.out)
if __name__ == "__main__": unittest.main()
