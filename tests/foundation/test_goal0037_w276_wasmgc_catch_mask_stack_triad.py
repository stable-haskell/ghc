#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Goal 0037 w276-s6a triad: WasmGC catch#/raise#/mask on HsXStack.

Regression: catch#/raise# refused ("needs exception values") and mask
primops saved the mask lane only in a per-frame local, so a raise
inside a masked action had no explicit Haskell stack to unwind.
Positive (+): catch# over a masked raise# of Box 55 runs the handler
on the boxed payload (55+22, x10) and restores masking to 0, total
770 under wasmtime; a pure action under catch# returns 7 untouched.
Negative (-): captured catch actions and bad raise# arity refuse.
"""
from __future__ import annotations
import glob, os, shutil, subprocess, sys, tempfile, unittest
from pathlib import Path
sys.path.insert(0, str(Path(__file__).resolve().parent))
from _jvm_test_cache import cached_javac, find_banned_git_log_s
ROOT = Path(__file__).resolve().parents[2]; CACHE = ROOT / ".build" / "w276-s6a"; WASMGC = ROOT / "native-hs/wasmgc"
HARNESS_HS = r'''
{-# OPTIONS_GHC -Wno-missing-signatures -Wno-type-defaults #-}
module Main (main) where
import qualified Data.ByteString as BS
import MstgAst
import MstgToWasmGc (compileModule)
import WasmGcAst
import WasmGcBinaryWriter (writeWasmEither)
import WasmGcVerifier (verifyWasmGcBytes, verifyWasmModule)
import System.Environment (getArgs); import System.Exit (exitFailure)
intR = MstgRep "int"; liftedR = MstgRep "lifted"; unlR = MstgRep "unlifted"
glob n = MstgIdent (Just "main") (Just "Main") "v" n Nothing Nothing
bnd i reps = MstgBinder i reps Nothing
numA n = MLitArg (NumberLit "int" (show n))
nullA = MLitArg NullAddrLit
boxC = MstgIdent (Just "main") (Just "Main") "d" "Box" Nothing Nothing
boxT = MstgIdent (Just "main") (Just "Main") "t" "BoxT" Nothing Nothing
cons = [MstgDataCon boxC boxT 1 1 (FieldReps [intR])]; tys = [MstgTyCon boxT [(boxC, 1)]]
iop n args = MOp (MPrimOp n) args [intR] Nothing
vA n o = MVarArg (localIdent n o)
lst n o = bnd (localIdent n o) [unlR]
thrower = glob "thrower"; hdl = glob "hdl"; pure7F = glob "pure7"; maskedF = glob "maskedA"; capF = glob "capAct"
raiseBody = MLet False [MstgBind (bnd (localIdent "x" 1) [liftedR]) (MConRhs "updatable" boxC [numA 55] Nothing)]
              (iop "raise#" [vA "x" 1])
hdlBody = MCase (MVar (localIdent "e" 1)) (bnd (localIdent "s0" 9) [liftedR]) (MAlgAlt boxT)
            [MstgAlt (MDataAlt boxC) [bnd (localIdent "n" 2) [intR]] (iop "+#" [vA "n" 2, numA 22])]
catchE a = iop "catch#" [MVarArg a, MVarArg hdl, nullA]
maskedBody = iop "maskAsyncExceptions#" [MVarArg thrower, nullA]
mainBody = MLet False [MstgBind (bnd (localIdent "r" 1) [intR]) (MThunk (catchE maskedF))]
             (MLet False [MstgBind (bnd (localIdent "t" 2) [intR]) (MThunk (iop "*#" [vA "r" 1, numA 10]))]
               (MLet False [MstgBind (bnd (localIdent "m" 3) [intR]) (MThunk (iop "getMaskingState#" []))]
                 (iop "+#" [vA "t" 2, vA "m" 3])))
top nm args body = (glob nm, args, Just [intR], body)
mkMod mainB = MstgModule { mstgUnit = "main", mstgName = "Main", mstgTarget = "wasmgc"
  , mstgJstgVersion = "3.0", mstgHeader = [], mstgAdvisory = [], mstgDataCons = cons, mstgTyCons = tys
  , mstgExternals = [], mstgItems = [MBindGroup True [MstgBind (bnd n []) (MClosure "updatable" "dont-care" [] a b r Nothing) | (n, a, r, b) <- tops]] }
  where tops = [top "main" [] mainB, top "thrower" [lst "s" 1] raiseBody, top "hdl" [bnd (localIdent "e" 1) [liftedR], lst "s" 2] hdlBody
              , top "pure7" [lst "s" 1] (MLit (NumberLit "int" "7")), top "maskedA" [lst "s" 1] maskedBody
              , top "capAct" [bnd (localIdent "n" 1) [intR], lst "s" 2] (MVar (localIdent "n" 1))]
goodMod = mkMod mainBody
pureMod = mkMod (catchE pure7F)
negCapMod = mkMod (catchE capF)
negRaiseMod = mkMod (iop "raise#" [])
comp m = compileModule wasmGcProfile m (glob "main")
allInstrs wm = concatMap (walk . wfBody) (wmFuncs wm)
  where walk [] = []; walk (i : r) = i : walk r ++ case i of { I_Block _ b -> walk b; I_Loop _ b -> walk b; I_If _ t e -> walk t ++ walk e; I_TryTable _ _ b -> walk b; _ -> [] }
probeMods wm = do
  putStrLn ("VERIFYMOD: " ++ show (either (const False) (const True) (verifyWasmModule wm)))
  putStrLn ("TAGS: " ++ show (length (wmTags wm)))
  let flat = flattenTypes (wmTypes wm)
      hsxIdxs = [i | (i, s) <- zip [0 ..] flat, s == hsXFrameSubtype (fromIntegral i)]
  putStrLn ("HSXIDX: " ++ show hsxIdxs)
  putStrLn ("HSXNEW: " ++ show (any (\i -> i `elem` [x | I_StructNew x <- allInstrs wm]) hsxIdxs))
  putStrLn ("THROW0: " ++ show (any (== I_Throw 0) (allInstrs wm)))
  putStrLn ("MASKWALK: " ++ show (any (\i -> case i of { I_StructGet _ f -> f == hsXFieldSavedMask; _ -> False }) (allInstrs wm)))
emitOrg m o = case comp m of
  Left e -> putStrLn ("REFUSED: " ++ e) >> exitFailure
  Right wm -> case writeWasmEither wm of
    Left e -> putStrLn ("REFUSED: " ++ e) >> exitFailure
    Right bs -> do
      BS.writeFile o bs; probeMods wm
      putStrLn ("VERIFYBYTES: " ++ show (either (const False) (const True) (verifyWasmGcBytes bs)))
main = do
  (mode : rest) <- getArgs
  case (mode, rest) of
    ("good", [o]) -> emitOrg goodMod o
    ("pure", [o]) -> emitOrg pureMod o
    ("neg", []) -> mapM_ (\(nm, m) -> putStrLn (nm ++ ": " ++ either id (const "ACCEPTED") (comp m >> Right ()))) [("CAP", negCapMod), ("RAISEARITY", negRaiseMod)]
    _ -> exitFailure
'''
def _run(a, t=900, env=None): return subprocess.run(a, stdout=subprocess.PIPE, stderr=subprocess.STDOUT, timeout=t, cwd=str(ROOT), env=env)
def _ghc():
    pin = "/nix/store/cl4yyabnr48mw07ysydiq00lm7605sjk-ghc-9.14.1/bin/ghc"
    for c in [pin] + sorted(glob.glob("/nix/store/*ghc-9.14*/bin/ghc")) + [shutil.which("ghc") or ""]:
        if c and Path(c).is_file() and "9.14" in _run([c, "--version"], 60).stdout.decode(): return c
    raise unittest.SkipTest("no pinned GHC 9.14")
def _wm():
    if shutil.which("wasmtime"): return shutil.which("wasmtime")
    hits = sorted(glob.glob("/nix/store/*wasmtime*/bin/wasmtime"))
    if hits: return hits[0]
    raise unittest.SkipTest("no wasmtime")
_BUILT = None
def _harness():
    global _BUILT
    if _BUILT is None:
        CACHE.mkdir(parents=True, exist_ok=True); (CACHE / "obj").mkdir(exist_ok=True); (CACHE / "bin").mkdir(exist_ok=True)
        src = CACHE / "Harness.hs"; src.write_text(HARNESS_HS); out = CACHE / "bin" / "harness"
        env = dict(os.environ); env["CABAL_JOBS"] = "2"; env["GHC_NUM_THREADS"] = "2"
        incs = [f"-i{ROOT / d}" for d in ("native-hs/wasmgc", "native-hs/mstg", "native-hs/jstg")]
        p = _run([_ghc(), "--make", "-O0", "-Wall", "-Werror", "-Wcompat", "-Wincomplete-uni-patterns", "-Wincomplete-record-updates", "-j2"] + incs + ["-main-is", "Main", "-outputdir", str(CACHE / "obj"), "-o", str(out), str(src)], 1200, env)
        assert p.returncode == 0, p.stdout.decode()[-3000:]; _BUILT = str(out)
    return _BUILT
class W276WasmgcCatchMaskStackTriad(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        d = CACHE / "javaprobe"; d.mkdir(parents=True, exist_ok=True); s = d / "Probe.java"; s.write_text("public class Probe {}\n"); cached_javac([s])
        cls.bin = _harness(); cls.wm = _wasmtime_path(); cls.work = Path(tempfile.mkdtemp(prefix="w276-s6a-")); cls.addClassCleanup(shutil.rmtree, cls.work, ignore_errors=True)
        cls.good = cls.work / "good.wasm"; cls.pure = cls.work / "pure.wasm"
        p = _run([cls.bin, "good", str(cls.good)], 300); assert p.returncode == 0, p.stdout.decode(); cls.good_out = p.stdout.decode()
        p2 = _run([cls.bin, "pure", str(cls.pure)], 300); assert p2.returncode == 0, p2.stdout.decode()
    def _invoke(self, f):
        p = _run([_wm(), "run", "-W", "exceptions=y,gc=y,function-references=y,tail-call=y", "--invoke", "main", str(f)], 300)
        self.assertEqual(p.returncode, 0, p.stdout.decode()[-2000:]); return p.stdout.decode().strip().splitlines()[-1]
    def test_regression_masked_raise_unwinds_on_hsxstack(self):
        self.assertEqual(self._invoke(self.good), "770")
        for n in ("VERIFYMOD: True", "VERIFYBYTES: True", "TAGS: 1", "HSXNEW: True", "THROW0: True", "MASKWALK: True"):
            self.assertIn(n, self.good_out)
        for f, needles in (("WasmGcAst.hs", ("HsXFrameKind", "hsXFrameSubtype", "hsXFieldPayload")), ("MstgToWasmGc.hs", ("cmpCatch", "cmpRaise", "hsXPush", "hsXPopHead", "Note [Explicit Haskell stack exceptions"))):
            src = (WASMGC / f).read_text()
            for n in needles: self.assertIn(n, src, f"{f} missing {n}")
    def test_positive_pure_action_and_handler_payload(self):
        self.assertEqual(self._invoke(self.pure), "7")
        # Handler saw Box 55 in the regression leg (55+22=77, x10, +0 mask).
        self.assertIn("HSXIDX: [", self.good_out); self.assertNotIn("HSXIDX: []", self.good_out)
    def test_negative_refusals(self):
        out = _run([self.bin, "neg"], 300).stdout.decode()
        self.assertIn("CAP: refuse-wasmgc: catch# action argument count disagrees", out); self.assertIn("captured actions unsupported", out)
        self.assertIn("RAISEARITY: refuse-wasmgc: raise# needs exactly one exception argument", out)
        trunc = self.work / "trunc.wasm"; trunc.write_bytes(self.good.read_bytes()[:50])
        self.assertNotEqual(_run([_wm(), "compile", "-W", "exceptions=y,gc=y", "-o", str(self.work / "t.cwasm"), str(trunc)], 300).returncode, 0)
        self.assertEqual(find_banned_git_log_s([Path(__file__)]), [])
def _wasmtime_path(): return _wm()
if __name__ == "__main__": unittest.main()
