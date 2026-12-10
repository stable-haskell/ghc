#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Goal 0037 w277-s6b: multi-alt unboxed sums + ByteArray# bulk ops.
Regression: hand-MSTG MMultiAlt with two sum alternatives refused.
Positive: static + tag-lane dispatch verifies, wasmtime == -2022; bulk wasmtime == native == 74733.
Negative: binder-skew refuses, truncated wasm fails verification."""
from __future__ import annotations
import shutil, subprocess, sys, tempfile, unittest
from pathlib import Path
sys.path.insert(0, str(Path(__file__).resolve().parent))
from _jvm_test_cache import find_banned_git_log_s
ROOT = Path(__file__).resolve().parents[2]; BUILD = ROOT / ".build/w277-s6b"
BIN = BUILD / "bin/ghc-stg-multitarget"; OBJ = BUILD / "obj"; WASMGC = ROOT / "native-hs/wasmgc"
VMOD = ["MstgToWasmGc.hs", "WasmGcAst.hs", "WasmGcHeapLowering.hs", "WasmGcVerifier.hs", "WasmGcBinaryWriter.hs"]
ICONV = sorted(Path("/nix/store").glob("*libiconv-113/lib")); LINK = [f"-optl-L{ICONV[0]}"] if ICONV else []
BULK = """{-# LANGUAGE MagicHash, UnboxedTuples #-}
module T where
import GHC.Exts
import GHC.Prim (copyByteArray#, copyMutableByteArray#, copyMutableByteArrayNonOverlapping#, setByteArray#)
wr arr i v s = case writeInt8Array# arr i (intToInt8# v) s of s' -> s'
go s0 = case newByteArray# 8# s0 of
  (# s1, arr #) -> case wr arr 0# 65# (wr arr 1# 66# (wr arr 2# 67# (wr arr 3# 68# s1))) of
    s5 -> case setByteArray# arr 4# 2# 90# s5 of
      s6 -> case copyMutableByteArray# arr 0# arr 5# 3# s6 of
        s7 -> case unsafeFreezeByteArray# arr s7 of
          (# s8, ba #) -> case newByteArray# 4# s8 of
            (# s9, arr2 #) -> case copyMutableByteArrayNonOverlapping# arr 5# arr2 0# 2# s9 of
              s10 -> case unsafeFreezeByteArray# arr2 s10 of
                (# _, ba2 #) -> int8ToInt# (indexInt8Array# ba 5#) +# int8ToInt# (indexInt8Array# ba 6#) *# 10# +# int8ToInt# (indexInt8Array# ba 4#) *# 100# +# int8ToInt# (indexInt8Array# ba2 0#) *# 1000# +# sizeofByteArray# ba
main :: IO ()
main = print (I# (runRW# go))
"""
HARNESS = r'''
module Main where
import qualified Data.ByteString as BS
import System.Environment (getArgs); import System.Exit (exitFailure)
import Data.Either (isLeft, isRight); import Data.List (uncons)
import MstgAst
import MstgToWasmGc (compileModule)
import WasmGcBinaryWriter (writeWasmEither)
import WasmGcVerifier (verifyWasmGcBytes)
import WasmGcArraySimd
gV :: String -> MstgIdent; gV n = MstgIdent (Just "u") (Just "S") "v" n Nothing Nothing
gC :: String -> MstgIdent; gC n = MstgIdent (Just "u") (Just "S") "c" n Nothing Nothing
gT :: String -> MstgIdent; gT n = MstgIdent (Just "u") (Just "S") "t" n Nothing Nothing
intR :: MstgRep; intR = MstgRep "int"
lI :: String -> Integer -> MstgBinder; lI n o = MstgBinder (localIdent n o) [intR] Nothing
num :: Integer -> MstgArg; num n = MLitArg (NumberLit "int" (show n)); var :: MstgIdent -> MstgArg; var = MVarArg
iop :: String -> [MstgArg] -> MstgExpr; iop op as = MOp (MPrimOp op) as [intR] Nothing
gFn :: String -> [MstgBinder] -> MstgExpr -> MstgItem; gFn n as b = MBindGroup False [MstgBind (MstgBinder (gV n) [intR] Nothing) (MClosure "updatable" "dont-care" [] as b Nothing Nothing)]
n1 :: MstgIdent; n1 = localIdent "n" 1; arg0Of :: [String] -> String; arg0Of rest = maybe "" fst (uncons rest)
sumModule :: Bool -> MstgModule; sumModule skew =
  let cons = [MstgDataCon (gC "SumL") (gT "Sum") 1 1 (UnboxedLayout "sum"), MstgDataCon (gC "SumR") (gT "Sum") 2 1 (UnboxedLayout "sum"), MstgDataCon (gC "Pair2") (gT "PairTy") 1 2 (UnboxedLayout "tuple")]
      tys = [MstgTyCon (gT "Sum") [(gC "SumL", 1), (gC "SumR", 2)], MstgTyCon (gT "PairTy") [(gC "Pair2", 1)]]
      pick = gFn "pick" [lI "n" 1] (MCase (iop "<#" [var n1, num 0]) (lI "w" 2) (MPrimAlt intR)
        [ MstgAlt (MLitAlt (NumberLit "int" "1")) [] (MLet False [MstgBind (lI "t" 30) (MThunk (iop "-#" [var n1, num 100]))] (MUnboxedReturn (gC "Pair2") [num 1, var (localIdent "t" 30)]))
        , MstgAlt MDefaultAlt [] (MLet False [MstgBind (lI "t" 31) (MThunk (iop "+#" [var n1, num 100]))] (MUnboxedReturn (gC "Pair2") [num 2, var (localIdent "t" 31)])) ])
      leftBinders = if skew then [lI "t1" 5] else [lI "t1" 5, lI "v1" 6]
      useSum = gFn "useSum" [lI "n" 3] (MCase (MApp (gV "pick") [var (localIdent "n" 3)]) (lI "u" 4) (MMultiAlt 2)
        [ MstgAlt (MDataAlt (gC "SumL")) leftBinders (iop "*#" [var (localIdent "v1" 6), num 2])
        , MstgAlt (MDataAlt (gC "SumR")) [lI "t2" 7, lI "v2" 8] (iop "+#" [var (localIdent "v2" 8), num 1]) ])
      useDirect = gFn "useDirect" [lI "n" 9] (MLet False [MstgBind (lI "t" 32) (MThunk (iop "+#" [var (localIdent "n" 9), num 1]))] (MCase (MUnboxedReturn (gC "SumL") [var (localIdent "t" 32)]) (lI "u2" 10) (MMultiAlt 1)
        [ MstgAlt (MDataAlt (gC "SumL")) [lI "a" 11] (iop "*#" [var (localIdent "a" 11), num 2])
        , MstgAlt (MDataAlt (gC "SumR")) [lI "b" 12] (iop "+#" [var (localIdent "b" 12), num 9]) ]))
      mainB = gFn "main" [] (MLet False [MstgBind (lI "m0" 20) (MThunk (MApp (gV "useSum") [num 5]))] (MLet False [MstgBind (lI "m1" 21) (MThunk (MApp (gV "useSum") [num (-7)]))] (MLet False [MstgBind (lI "m2" 22) (MThunk (MApp (gV "useDirect") [num 5]))] (MLet False [MstgBind (lI "m3" 23) (MThunk (iop "*#" [var (localIdent "m1" 21), num 10]))] (MLet False [MstgBind (lI "m4" 24) (MThunk (iop "+#" [var (localIdent "m0" 20), var (localIdent "m3" 23)]))] (iop "+#" [var (localIdent "m4" 24), var (localIdent "m2" 22)]))))))
  in MstgModule "u" "S" "wasmgc" mstgVersion [] [] cons tys [] [pick, useSum, useDirect, mainB]
simdChecks :: [Bool]; simdChecks =
  [ lookupPrimopLowering "setByteArray#" == Right (PrimopLowering "setByteArray#" 4 [ArrFill 1] Guarded)
  , lookupPrimopLowering "copyMutableByteArray#" == Right (PrimopLowering "copyMutableByteArray#" 5 [ArrCopy 1 1] Guarded)
  , lookupPrimopLowering "copyMutableByteArrayNonOverlapping#" == Right (PrimopLowering "copyMutableByteArrayNonOverlapping#" 5 [ArrCopy 1 1] Guarded)
  , isRight checkPrimopTable, simArrayFill [1,2,3] (FillSpec 3 1 2 9) == Right [1,9,9]
  , decodeArrayOpAll (BS.pack [0xFB, 0x10, 0x01]) == Right [ArrFill 1]
  , isLeft (lookupPrimopLowering "fillByteArray#"), isLeft (checkArrayFillBounds (FillSpec 3 2 2 9))
  , isLeft (checkArrayFillBounds (FillSpec 3 (-1) 1 9)), isLeft (checkArrayAccess Unguarded (ArrFill 1))
  , isLeft (simArrayFill [1,2] (FillSpec 3 0 1 9)) ]
main :: IO ()
main = do
  (mode : rest) <- getArgs
  case mode of
    "sum" -> case compileModule wasmGcProfile (sumModule False) (gV "main") of
      Left err -> putStrLn err >> exitFailure
      Right wm -> case writeWasmEither wm of
        Left err -> putStrLn err >> exitFailure
        Right bs -> BS.writeFile (arg0Of rest) bs
    "neg" -> case compileModule wasmGcProfile (sumModule True) (gV "main") of
      Left err | take 13 err == "refuse-wasmgc" -> putStrLn "NEG-OK"; _ -> putStrLn "NEG-FAILED" >> exitFailure
    "simd" -> if and simdChecks then putStrLn "SIMD-OK" else putStrLn "SIMD-FAILED" >> exitFailure
    "verify" -> do bs <- BS.readFile (arg0Of rest); case verifyWasmGcBytes bs of { Right _ -> putStrLn "VERIFY-OK"; Left err -> putStrLn err >> exitFailure }
    _ -> exitFailure
'''
def run(cmd, timeout=900, cwd=None): return subprocess.run(cmd, capture_output=True, text=True, timeout=timeout, cwd=cwd)
def pinned_ghc():
    cands = ([Path(shutil.os.environ["PINNED_GHC"])] if "PINNED_GHC" in shutil.os.environ else []) + sorted(Path("/nix/store").glob("*ghc-jvm-native-oracle-9.14/bin/ghc")) + ([Path(shutil.which("ghc"))] if shutil.which("ghc") else [])
    for cand in cands:
        if cand.is_file() and "9.14" in run([str(cand), "--version"], 60).stdout: return str(cand)
    raise AssertionError("pinned GHC 9.14 not found")
def wasmtime(): hits = sorted(Path("/nix/store").glob("*wasmtime*/bin/wasmtime")); w = shutil.which("wasmtime") or (str(hits[0]) if hits else None); assert w; return w
INCS = [ROOT / f"native-hs/{d}" for d in ("mstg", "clr", "codegen", "jstg", "llvm", "wasmgc", "declscc")]
PKGS = ["ghc", "ghc-boot", "base", "bytestring", "containers", "directory", "filepath", "process", "unix", "array"]
def build(ghc, out, obj, main_path, srcs, threaded):
    out.parent.mkdir(parents=True, exist_ok=True); obj.mkdir(parents=True, exist_ok=True)
    if out.is_file() and out.stat().st_mtime >= max(q.stat().st_mtime for q in srcs): return out
    r = run([ghc, "--make", "-O0", "-Wall", "-Werror", "-j4", "-threaded", "-rtsopts"] + (["-threaded"] if threaded else [])
            + [x for q in PKGS for x in ("-package", q)] + [f"-i{d}" for d in INCS]
            + LINK + ["-main-is", "Main", str(main_path), "-outputdir", str(obj), "-o", str(out)], timeout=1800)
    assert r.returncode == 0, (r.stdout + r.stderr)[-3000:]; return out
FEATS = ["-W", "gc=y,function-references=y,tail-call=y"]
def drive_run(ghc, wm, tmp, name, src):
    d = tmp / name; d.mkdir(parents=True, exist_ok=True); (d / "T.hs").write_text(src, encoding="utf-8")
    wasm = d / "prog.wasm"; libdir = run([ghc, "--print-libdir"], 60).stdout.strip()
    drive = run([str(BIN), "--ghc-libdir", libdir, "--target=wasm-gc", "--entry", "main", "--no-dmstg-lint", "-o", str(wasm), "-no-link", str(d / "T.hs")], timeout=600, cwd=str(d))
    out = {"drive": drive, "wasm": wasm, "dir": d}
    if drive.returncode == 0:
        nb = run([ghc, "-O0", "-main-is", "T"] + LINK + [str(d / "T.hs"), "-o", str(d / "native")], timeout=600, cwd=str(d))
        out["native"] = run([str(d / "native")], 120) if nb.returncode == 0 else nb
        comp = run([wm, "compile", *FEATS, "-o", str(d / "prog.cwasm"), str(wasm)], timeout=300); out["compile"] = comp
        out["wasmtime"] = run([wm, "run", *FEATS, "--invoke", "main", str(wasm)], timeout=120) if comp.returncode == 0 else comp
    return out
class W277S6bUnboxedSumSimdTriad(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        cls.ghc = pinned_ghc(); cls.wm = wasmtime()
        (BUILD / "hsrc").mkdir(parents=True, exist_ok=True); (BUILD / "hsrc/Main.hs").write_text(HARNESS, encoding="utf-8")
        cls.harness = build(cls.ghc, BUILD / "w277-harness", BUILD / "hobj", BUILD / "hsrc/Main.hs", [BUILD / "hsrc/Main.hs"] + [WASMGC / m for m in VMOD + ["WasmGcArraySimd.hs", "WasmGcLeb128.hs"]], False)
        build(cls.ghc, BIN, OBJ, ROOT / "native-hs/mstg/StgMultiTargetDriver.hs", [ROOT / "native-hs/mstg/StgMultiTargetDriver.hs"] + [WASMGC / m for m in VMOD], True)
        cls.tmp = Path(tempfile.mkdtemp(prefix="w277-s6b-")); cls.sumwasm = cls.tmp / "sum.wasm"; cls.sumrun = run([str(cls.harness), "sum", str(cls.sumwasm)], 300)
        cls.bulk = drive_run(cls.ghc, cls.wm, cls.tmp, "bulk", BULK)
    def test_regression_multi_alt_sum_and_bulk_rows(self):
        self.assertEqual(self.sumrun.returncode, 0, (self.sumrun.stdout + self.sumrun.stderr)[-2500:]); self.assertEqual(self.sumwasm.read_bytes()[:4], b"\x00asm")
        for f, needles in (("MstgToWasmGc.hs", ("dispatchSumCase", "$sumlane", "Multi-alternative unboxed sums")), ("WasmGcArraySimd.hs", ("ArrFill", "setByteArray#", "copyMutableByteArray#", "simArrayFill", "Bulk byte-array copy and fill"))):
            src = (WASMGC / f).read_text(encoding="utf-8")
            for needle in needles: self.assertIn(needle, src)
        self.assertEqual(find_banned_git_log_s([Path(__file__)]), [])
    def test_positive_verify_wasmtime_matches_native(self):
        v = run([str(self.harness), "verify", str(self.sumwasm)], 120); self.assertEqual((v.returncode, v.stdout.strip()), (0, "VERIFY-OK"), v.stdout + v.stderr)
        w = run([self.wm, "run", *FEATS, "--invoke", "main", str(self.sumwasm)], 120); self.assertEqual((w.returncode, w.stdout), (0, "-2022\n"), w.stderr[-1000:])
        sm = run([str(self.harness), "simd"], 120); self.assertEqual((sm.returncode, sm.stdout.strip()), (0, "SIMD-OK"), sm.stdout + sm.stderr)
        p = self.bulk; self.assertEqual(p["drive"].returncode, 0, (p["drive"].stdout + p["drive"].stderr)[-2500:]); self.assertEqual(p["native"].stdout, "74733\n")
        self.assertEqual(p["compile"].returncode, 0, (p["compile"].stdout + p["compile"].stderr)[-1500:]); self.assertEqual((p["wasmtime"].returncode, p["wasmtime"].stdout), (0, "74733\n0\n"), p["wasmtime"].stderr[-1000:])
    def test_negative_fail_closed(self):
        n = run([str(self.harness), "neg"], 120); self.assertEqual((n.returncode, n.stdout.strip()), (0, "NEG-OK"), n.stdout + n.stderr)
        good = self.sumwasm.read_bytes(); trunc = self.tmp / "trunc.wasm"; trunc.write_bytes(good[: len(good) // 2])
        self.assertNotEqual(run([str(self.harness), "verify", str(trunc)], 120).returncode, 0)
if __name__ == "__main__":
    unittest.main()
