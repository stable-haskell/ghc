#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Perf w278-s6b: MSTG box->case unbox + leaf-wrapper inline (-O2).

Regression: strictFusion's case-of-known-value refused MAllocCon /
MRegionVirtualCon and tick/charge-wrapped manifest scrutinees, and
etaReduce refused non-eta leaf wrappers (single-node op/con/app
bodies, permuted arguments), so -O2 kept the box/case roundtrip and
the wrapper call hop.
Positive (+): alloc/region/tick/charge/let-bound manifest cases fold
under strictFusion alone; leaf and permuted wrappers inline under
etaReduce; MstgEval -O0 == -O2 and -dmstg-lint clean at every tier.
Negative (-): live case binder, non-matching head, bare/arity/self
wrapper uses are kept fail-closed.
"""
from __future__ import annotations
import shutil, subprocess, tempfile, unittest
from pathlib import Path
ROOT = Path(__file__).resolve().parents[2]
OPT = ROOT / "native-hs/mstg/MstgOpt.hs"
GEN = ROOT / "native-hs/mstg/MstgOptGeneral.hs"
STRICT = ["-Wall", "-Werror", "-Wcompat", "-Wincomplete-uni-patterns", "-Wincomplete-record-updates"]
PROBE = r"""module Main where
import Data.List (isInfixOf)
import MstgAst
import MstgEval (EvalError, EvalValue, evalModule)
import MstgLint (lintModule)
import MstgOptGeneral (countCaseKnownSites, countEtaSites, etaReduce, strictFusion)
import qualified StgMultiTargetPipeline as Multi
gI :: String -> MstgIdent; gI n = MstgIdent (Just "p") (Just "P") "v" n Nothing Nothing
lI :: String -> Integer -> MstgIdent; lI n o = MstgIdent Nothing Nothing "v" n Nothing (Just o)
gB :: String -> MstgBinder; gB n = MstgBinder (gI n) [] (Just False)
lB :: String -> Integer -> MstgBinder; lB n o = MstgBinder (lI n o) [] Nothing
liftB :: String -> Integer -> MstgBinder; liftB n o = MstgBinder (lI n o) [MstgRep "lifted"] Nothing
pairC :: MstgIdent; pairC = MstgIdent (Just "p") (Just "P") "d" "Pair" Nothing Nothing
othC :: MstgIdent; othC = MstgIdent (Just "p") (Just "P") "d" "Other" Nothing Nothing
pairT :: MstgIdent; pairT = MstgIdent (Just "p") (Just "P") "t" "PairT" Nothing Nothing
cons :: [MstgDataCon]; cons = [MstgDataCon pairC pairT 1 2 (FieldReps [MstgRep "lifted", MstgRep "lifted"]), MstgDataCon othC pairT 2 2 (FieldReps [MstgRep "lifted", MstgRep "lifted"])]
mkMod :: [MstgItem] -> MstgModule; mkMod items = MstgModule "p" "P" "jvm25" "3.0" [] [] cons [MstgTyCon pairT [(pairC, 1), (othC, 2)]] [] items
top :: String -> MstgRhs -> MstgItem; top n rhs = MBindGroup False [MstgBind (gB n) rhs]
clos :: [MstgBinder] -> MstgExpr -> MstgRhs; clos args body = MClosure "updatable" "dont-care" [] args body Nothing Nothing
lit :: String -> MstgArg; lit n = MLitArg (NumberLit "int" n)
litE :: String -> MstgExpr; litE n = MLit (NumberLit "int" n)
op :: String -> [MstgArg] -> MstgExpr; op o a = MOp (MPrimOp o) a [MstgRep "int"] Nothing
pa :: MstgArg; pa = MVarArg (lI "fldA" 301); pb :: MstgArg; pb = MVarArg (lI "fldB" 302)
pairAlts :: [MstgAlt]; pairAlts = [MstgAlt (MDataAlt pairC) [liftB "fldA" 301, liftB "fldB" 302] (op "+#" [pa, pb]), MstgAlt MDefaultAlt [] (litE "0")]
allocScrut :: MstgExpr; allocScrut = MAllocCon InitPlain pairC [lit "40", lit "2"]
caseMod :: MstgExpr -> [MstgAlt] -> MstgModule; caseMod scrut alts = mkMod [top "entry" (clos [] (MCase scrut (lB "scrutT" 300) (MAlgAlt pairT) alts))]
allocMod :: MstgModule; allocMod = caseMod allocScrut pairAlts
tickMod :: MstgModule; tickMod = caseMod (MTick "prof" allocScrut) pairAlts
regionMod :: MstgModule; regionMod = caseMod (MRegionVirtualCon pairC [lit "40", lit "2"]) pairAlts
chargeMod :: MstgModule; chargeMod = caseMod (MChargeBytes 8 (MCon pairC [lit "40", lit "2"])) pairAlts
missMod :: MstgModule; missMod = caseMod allocScrut [MstgAlt (MDataAlt othC) [liftB "othA" 310, liftB "othB" 311] (MVar (lI "othA" 310))]
liveMod :: MstgModule; liveMod = caseMod allocScrut [MstgAlt (MDataAlt pairC) [liftB "fldA" 301, liftB "fldB" 302] (MVar (lI "scrutT" 300))]
letBoxMod :: MstgModule; letBoxMod = mkMod [top "entry" (clos [] (MLet False [MstgBind (lB "boxX" 400) (MThunk allocScrut)] (MCase (MVar (lI "boxX" 400)) (lB "scrutT" 300) (MAlgAlt pairT) pairAlts)))]
leafBind :: MstgBind; leafBind = MstgBind (lB "leafWrap" 100) (clos [lB "leafArg" 101] (op "+#" [MVarArg (lI "leafArg" 101), lit "1"]))
leafMod :: MstgModule; leafMod = mkMod [top "entry" (clos [] (MLet False [leafBind] (MApp (lI "leafWrap" 100) [lit "41"])))]
conBind :: MstgBind; conBind = MstgBind (lB "mkWrap" 110) (clos [lB "mkArg" 111] (MCon pairC [MVarArg (lI "mkArg" 111), lit "2"]))
conLeafMod :: MstgModule; conLeafMod = mkMod [top "entry" (clos [] (MLet False [conBind] (MCase (MApp (lI "mkWrap" 110) [lit "40"]) (lB "scrutT" 300) (MAlgAlt pairT) pairAlts)))]
swapBind :: MstgBind; swapBind = MstgBind (lB "swapWrap" 120) (clos [lB "swA" 121, lB "swB" 122] (MApp (gI "subTgt") [MVarArg (lI "swB" 122), MVarArg (lI "swA" 121)]))
permMod :: MstgModule; permMod = mkMod [top "entry" (clos [] (MLet False [swapBind] (MApp (lI "swapWrap" 120) [lit "2", lit "10"]))), top "subTgt" (clos [lB "subX" 130, lB "subY" 131] (op "-#" [MVarArg (lI "subX" 130), MVarArg (lI "subY" 131)]))]
bareMod :: MstgModule; bareMod = mkMod [top "entry" (clos [] (MLet False [leafBind] (MApp (gI "consume") [MVarArg (lI "leafWrap" 100)]))), top "consume" (clos [lB "conArg" 140] (MCase (MVar (lI "conArg" 140)) (lB "conScrut" 141) (MPrimAlt (MstgRep "int")) [MstgAlt (MLitAlt (NumberLit "int" "0")) [] (litE "1"), MstgAlt MDefaultAlt [] (litE "0")]))]
arityMod :: MstgModule; arityMod = mkMod [top "entry" (clos [] (MLet False [leafBind] (MApp (lI "leafWrap" 100) [lit "41", lit "42"])))]
selfMod :: MstgModule; selfMod = mkMod [top "entry" (clos [] (MLet False [MstgBind (lB "leafWrap" 100) (clos [lB "leafArg" 101] (MApp (lI "leafWrap" 100) [MVarArg (lI "leafArg" 101)]))] (MApp (lI "leafWrap" 100) [lit "1"])))]
ev :: MstgModule -> Either EvalError EvalValue; ev mm = evalModule mm (gI "entry") []
tierStr :: Multi.MstgOptTier -> MstgModule -> String; tierStr tier mm = case Multi.runMstgOptTier tier jvm25Profile mm of Right m2 -> show (ev m2) ++ "|" ++ show (lintModule m2 == Right ()) ++ "|" ++ show ("MAllocCon" `isInfixOf` show m2 || "leafWrap" `isInfixOf` show m2 || "MCase" `isInfixOf` show m2); Left e -> "LEFT:" ++ take 40 e
nofuse :: MstgModule -> Bool; nofuse mm = not ("MCase" `isInfixOf` show (strictFusion mm)) && not ("MAllocCon" `isInfixOf` show (strictFusion mm))
noLeaf :: MstgModule -> Bool; noLeaf mm = not ("leafWrap" `isInfixOf` show (etaReduce mm))
main :: IO (); main = do
  putStrLn ("lint-input:" ++ show (all (\m -> lintModule m == Right ()) [allocMod, tickMod, regionMod, chargeMod, letBoxMod, leafMod, conLeafMod, permMod]))
  putStrLn ("known-counts:" ++ show (map countCaseKnownSites [allocMod, tickMod, regionMod, chargeMod]))
  putStrLn ("eta-counts:" ++ show (map countEtaSites [leafMod, conLeafMod, permMod]))
  putStrLn ("alloc-fold:" ++ show (nofuse allocMod && nofuse tickMod && nofuse regionMod && nofuse chargeMod && nofuse letBoxMod))
  putStrLn ("leaf-inline:" ++ show (noLeaf leafMod && not ("mkWrap" `isInfixOf` show (etaReduce conLeafMod)) && not ("swapWrap" `isInfixOf` show (etaReduce permMod))))
  putStrLn ("eval-parity:" ++ show (ev allocMod == ev (strictFusion allocMod) && ev leafMod == ev (etaReduce leafMod) && ev conLeafMod == ev (strictFusion (etaReduce conLeafMod)) && ev permMod == ev (etaReduce permMod)))
  putStrLn ("conleaf-fuse:" ++ show (nofuse (etaReduce conLeafMod)))
  putStrLn ("alloc-o0:" ++ tierStr Multi.OptNone allocMod) >> putStrLn ("alloc-o2:" ++ tierStr Multi.OptFull allocMod)
  putStrLn ("leaf-o0:" ++ tierStr Multi.OptNone leafMod) >> putStrLn ("leaf-o2:" ++ tierStr Multi.OptFull leafMod)
  putStrLn ("neg-kept:" ++ show (strictFusion missMod == missMod && strictFusion liveMod == liveMod && etaReduce bareMod == bareMod && etaReduce arityMod == arityMod && etaReduce selfMod == selfMod && strictFusion missMod == missMod))
  putStrLn ("neg-parts:" ++ show (strictFusion missMod == missMod, strictFusion liveMod == liveMod, etaReduce bareMod == bareMod, etaReduce arityMod == arityMod, etaReduce selfMod == selfMod))
  putStrLn ("idem:" ++ show (strictFusion (strictFusion allocMod) == strictFusion allocMod && etaReduce (etaReduce leafMod) == etaReduce leafMod))
"""
_cache = None
def _lines():
    global _cache
    if _cache is not None: return _cache
    ghc = shutil.which("ghc"); assert ghc, "pinned ghc not on PATH"
    with tempfile.TemporaryDirectory(prefix="w278-s6b-") as td:
        w = Path(td); (w / "Probe.hs").write_text(PROBE)
        arc = subprocess.run(["git", "archive", "HEAD", "native-hs/jstg", "native-hs/llvm", "native-hs/clr", "native-hs/codegen", "native-hs/wasmgc", "native-hs/declscc"], cwd=str(ROOT), capture_output=True, timeout=120)
        assert arc.returncode == 0
        subprocess.run(["tar", "-x", "-C", str(w)], input=arc.stdout, check=True, timeout=120)
        incs = [f"-i{ROOT/'native-hs/mstg'}"] + [f"-i{w/'native-hs'/d}" for d in ("jstg", "llvm", "clr", "codegen", "wasmgc", "declscc")]
        r = subprocess.run([ghc, "--make", "-j2", "-O0", *STRICT, "-hide-all-packages", "-package", "base",
            "-package", "containers", "-package", "bytestring", "-package", "directory", "-package", "unix", "-package", "filepath", "-package", "process",
            *incs, "-main-is", "Main", str(w / "Probe.hs"), "-outputdir", str(w / "o"), "-o", str(w / "p")],
            cwd=str(w), capture_output=True, text=True, timeout=1500)
        assert r.returncode == 0, (r.stdout + r.stderr)[-3000:]
        p = subprocess.run([str(w / "p")], cwd=str(w), capture_output=True, text=True, timeout=300)
        assert p.returncode == 0, p.stderr[-2000:]
    _cache = dict((l.partition(":")[0], l.partition(":")[2]) for l in p.stdout.splitlines() if ":" in l)
    return _cache
class SourcePin(unittest.TestCase):
    def test_wiring(self):
        self.assertLessEqual(len(Path(__file__).read_text().splitlines()), 145)
        o, g = OPT.read_text(), GEN.read_text()
        for n in ("EtaLeafInline", "leafBodyOf", "MAllocCon _ con args -> foldCon", "MRegionVirtualCon con args -> foldCon"):
            self.assertIn(n, g)
        self.assertIn("leaf", o.split("defaultPipeline ::")[0].lower())
class Triad(unittest.TestCase):
    @classmethod
    def setUpClass(cls): cls.o = _lines()
    def test_positive(self):
        self.assertEqual(self.o.get("lint-input"), "True")
        for k in ("alloc-fold", "leaf-inline", "eval-parity", "conleaf-fuse", "idem"):
            self.assertEqual(self.o.get(k), "True", k)
    def test_regression_counts(self):
        self.assertEqual(self.o.get("known-counts"), "[1,1,1,1]")
        self.assertEqual(self.o.get("eta-counts"), "[1,1,2]")
        self.assertEqual(self.o.get("alloc-o0"), "Right (VInt 42)|True|True")
        self.assertEqual(self.o.get("alloc-o2"), "Right (VInt 42)|True|False")
        self.assertEqual(self.o.get("leaf-o0"), "Right (VInt 42)|True|True")
        self.assertEqual(self.o.get("leaf-o2"), "Right (VInt 42)|True|False")
    def test_negative(self):
        self.assertEqual(self.o.get("neg-kept"), "True")
if __name__ == "__main__": unittest.main()
