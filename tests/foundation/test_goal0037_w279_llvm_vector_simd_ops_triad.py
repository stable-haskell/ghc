# SPDX-License-Identifier: Apache-2.0  # Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Goal 0037 w279-s10b triad: indexInt8OffAddr# + writeWord64Array# +
128-bit SIMD arithmetic/broadcast in MstgToLlvm, mirrored in
CmmLlvmToBitcode (Vec* primop classification at exactly 128 bits).
Regression: the signed OffAddr byte lane, the Word64 array lane and
every 128-bit vector primop were unnamed (harness fails to build
pre-fix: lowerIndexInt8OffAddr/lowerWriteWord64Array/
simd128PrimopByName/classifyCmmVectorPrimop absent).
Positive (+): harness .bc through the new lowerers passes
opt -passes=verify + llvm-bcanalyzer, clang-links and executes:
indexInt8OffAddr# zero-extends 0xFF to 255, writeWord64Array# stores
at header+8*idx, broadcast+add of 20/22 extracts 42.
Negative (-): non-pointer bases, float/int lane mismatches, non-128
vectors (Int32X8/DoubleX4), integer divide and float and refuse;
non-broadcast shuffle mask and zero-count vector binop fail audit;
truncated/garbage .bc fails the LLVM tools."""
from __future__ import annotations
import glob, os, shutil, subprocess, tempfile, unittest
from pathlib import Path
ROOT = Path(__file__).resolve().parents[2]; CACHE = ROOT / ".build" / "w279-s10b"
HARNESS_HS = r'''
module Main (main) where
import qualified Data.ByteString as BS
import CmmLlvmToBitcode (classifyCmmVectorPrimop, requireCmmVectorPrimop, requireSimd128VectorType)
import qualified GHC.Builtin.PrimOps as PrimOp
import qualified GHC.Cmm.Type as CT
import qualified GHC.Llvm as G
import LlvmBitcodeAst
import LlvmBitcodeWriter (encodeModule)
import MstgToLlvm
import System.Environment (getArgs)
import System.Exit (exitFailure)
failWith :: String -> IO a; failWith e = putStrLn e >> exitFailure
i64, i32 :: LlvmType; i64 = TyInt 64; i32 = TyInt 32
v4i32 :: LlvmType; v4i32 = TyVector 4 i32
mustSeq :: Either String [LlvmInst] -> [LlvmInst]; mustSeq (Right i) = i; mustSeq (Left e) = error e
must1 :: Either String LlvmInst -> LlvmInst; must1 (Right i) = i; must1 (Left e) = error e
mkFn :: String -> LlvmType -> [(LlvmType, [LlvmAttr])] -> LlvmType -> LlvmValue -> [LlvmInst] -> LlvmFunc
mkFn n r ps rt rv body = LlvmFunc n LExternal VDefault CCC r ps [] [] Nothing Nothing UANone Nothing (Just [LlvmBlock "entry" (body ++ [IRet (Just (rt, rv))])])
readFn, writeFn, vecFn :: LlvmFunc
readFn = mkFn "read_i8" i64 [(TyPtr, []), (i64, [])] i64 (ValTmp 2) (mustSeq (lowerIndexInt8OffAddr TyPtr (ValArg 0) (ValArg 1) 0))
writeFn = LlvmFunc "write_w64" LExternal VDefault CCC TyVoid [(TyPtr, []), (i64, []), (i64, [])] [] [] Nothing Nothing UANone Nothing (Just [LlvmBlock "entry" (mustSeq (lowerWriteWord64Array TyPtr (ValArg 0) (ValArg 1) (ValArg 2) 0) ++ [IRet Nothing])])
vecFn = mkFn "vec_add" i32 [(i32, []), (i32, [])] i32 (ValTmp 5) bc
  where bc = mustSeq (lowerSimd128Broadcast v4i32 (ValArg 0) 0) ++ mustSeq (lowerSimd128Broadcast v4i32 (ValArg 1) 2)
          ++ [must1 (lowerSimd128Binop v4i32 BAdd (ValTmp 1) (ValTmp 3)), IExtractElement (ValTmp 4) (ValConst (ConstInt i32 0))]
goodMod :: LlvmModule
goodMod = LlvmModule "arm64-apple-macosx14.0.0" "" "t" [] [] [readFn, writeFn, vecFn] False
badMaskMod, badVecMod :: LlvmModule
badMaskMod = LlvmModule "arm64-apple-macosx14.0.0" "" "t" [] [] [mkFn "bad" v4i32 [(v4i32, [])] v4i32 (ValTmp 0) [IShuffleVector (ValArg 0) (ValArg 0) (ValConst (ConstVector [ConstInt i32 0, ConstInt i32 1, ConstInt i32 0, ConstInt i32 0]))]] False
badVecMod = LlvmModule "arm64-apple-macosx14.0.0" "" "t" [] [] [mkFn "bad" v4i32 [(v4i32, []), (v4i32, [])] v4i32 (ValTmp 0) [IBinop BAdd [] (TyVector 0 i32) (ValArg 0) (ValArg 1)]] False
emit :: FilePath -> IO ()
emit outp = BS.writeFile outp (encodeModule goodMod)
probe :: IO ()
probe = do
  putStrLn ("CLS: " ++ show (simd128PrimopByName "plusInt32X4#") ++ " / " ++ show (simd128PrimopByName "plusFloatX4#") ++ " / " ++ show (simd128PrimopByName "broadcastWord8X16#") ++ " / " ++ show (simd128PrimopByName "divideDoubleX2#") ++ " / " ++ show (simd128PrimopByName "negateInt64X2#"))
  putStrLn ("CLSBAD: " ++ show (simd128PrimopByName "divideInt32X4#") ++ " / " ++ show (simd128PrimopByName "andFloatX4#") ++ " / " ++ show (simd128PrimopByName "plusInt32X8#") ++ " / " ++ show (simd128PrimopByName "plusWord64X4#"))
  putStrLn ("BA: " ++ show (byteArrayPrimopByName "writeWord64Array#") ++ " / " ++ show (byteArrayPrimopArity BaWriteWord64) ++ " / " ++ show (isMutableByteArrayPrimop BaWriteWord64))
  putStrLn ("AD: " ++ show (addrPrimopByName "indexInt8OffAddr#") ++ " / " ++ show (addrPrimopByName "writeInt8OffAddr#"))
  putStrLn ("OK128: " ++ show (isSimd128Type v4i32) ++ " " ++ show (validateSimd128Type (TyVector 4 TyDouble)) ++ " " ++ show (lowerSimd128Negate (TyVector 2 TyDouble) (ValArg 0)))
  putStrLn ("BADBINOP: " ++ show (lowerSimd128Binop v4i32 BFAdd (ValArg 0) (ValArg 1)))
  putStrLn ("BADIDX: " ++ show (lowerIndexInt8OffAddr i64 (ValArg 0) (ValArg 1) 0))
  putStrLn ("BADWR: " ++ show (lowerWriteWord64Array i32 (ValArg 0) (ValArg 1) (ValArg 2) 0))
  putStrLn ("AUDIT: " ++ show (auditSimd128 goodMod) ++ " / " ++ show (auditSimd128 badMaskMod) ++ " / " ++ show (auditSimd128 badVecMod))
  putStrLn ("CMM: " ++ show (classifyCmmVectorPrimop (PrimOp.VecAddOp PrimOp.IntVec 4 CT.W32)) ++ " / " ++ show (classifyCmmVectorPrimop (PrimOp.VecBroadcastOp PrimOp.FloatVec 4 CT.W32)) ++ " / " ++ show (classifyCmmVectorPrimop (PrimOp.VecAddOp PrimOp.IntVec 8 CT.W32)) ++ " / " ++ show (classifyCmmVectorPrimop PrimOp.ParOp))
  putStrLn ("CMMKIND: " ++ show (requireCmmVectorPrimop "probe" PrimOp.ParOp))
  putStrLn ("CMMTY: " ++ show (requireSimd128VectorType (G.LMVector 4 (G.LMInt 32))) ++ " / " ++ show (requireSimd128VectorType (G.LMVector 4 (G.LMDouble))) ++ " / " ++ show (requireSimd128VectorType (G.LMInt 64)))
main :: IO ()
main = do { args <- getArgs; case args of { ["emit", o] -> emit o; ["probe"] -> probe; _ -> failWith "usage: emit <bc>|probe" } }'''
SHIM_C = ('#include <stdio.h>\n'
  'extern long read_i8(const char*, long);\nextern void write_w64(unsigned long*, long, unsigned long);\nextern int vec_add(int, int);\n'
  'static char bytes[] = {0x7f, (char)0x80, (char)0xff, 5};\nstatic unsigned long buf[4] = {3, 0, 0, 0};\n'
  'int main(void) { long a = read_i8(bytes, 2); write_w64(buf, 2, 0x1122334455667788UL);\n'
  'printf("%ld %lx %d\\n", a, buf[3], vec_add(20, 22)); return 0; }\n')
_BUILT: dict[str, str] = {}
def _run(a, t=600): return subprocess.run(a, stdout=subprocess.PIPE, stderr=subprocess.STDOUT, timeout=t, cwd=str(ROOT))
def _ghc() -> str:
    for c in [os.environ.get("PINNED_GHC")] + sorted(glob.glob("/nix/store/*-ghc-jvm-native-oracle-9.14/bin/ghc")) + sorted(glob.glob("/nix/store/*-ghc-9.14*/bin/ghc")) + [shutil.which("ghc")]:
        if c and Path(c).is_file() and "9.14" in _run([c, "--version"], 60).stdout.decode(): return c
    raise unittest.SkipTest("no pinned GHC 9.14")
def _tool(n: str) -> str:
    for d in sorted(glob.glob("/nix/store/*-llvm-21.1.8/bin")):
        if (Path(d) / n).is_file(): return str(Path(d) / n)
    return shutil.which(n) or (_ for _ in ()).throw(unittest.SkipTest(n))
def _build() -> Path:
    if "low" not in _BUILT:
        CACHE.mkdir(parents=True, exist_ok=True); (CACHE / "obj").mkdir(parents=True, exist_ok=True); (CACHE / "bin").mkdir(parents=True, exist_ok=True)
        src = CACHE / "Harness.hs"; src.write_text(HARNESS_HS); out = CACHE / "bin" / "low"
        p = _run([_ghc(), "--make", "-O0", "-Wall", "-Werror", "-Wcompat", "-Wincomplete-uni-patterns", "-Wincomplete-record-updates", "-threaded", "-package", "ghc", "-package", "bytestring", "-inative-hs/llvm", "-main-is", "Main", "-outputdir", str(CACHE / "obj"), "-o", str(out), str(src)])
        assert p.returncode == 0, f"harness build failed:\n{p.stdout.decode()[-3000:]}"; _BUILT["low"] = str(out)
    return Path(_BUILT["low"])
class W279LlvmVectorSimdTriad(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        cls.low = _build(); cls.work = Path(tempfile.mkdtemp(prefix="w279-s10b-")); cls.bc = cls.work / "simd.bc"
        p = _run([str(cls.low), "emit", str(cls.bc)], 120); assert p.returncode == 0, p.stdout.decode()[-2000:]
    @classmethod
    def tearDownClass(cls): shutil.rmtree(cls.work, ignore_errors=True)
    def test_regression_lowering_and_refusals(self):
        self.assertTrue(self.bc.read_bytes().startswith(b"BC\xc0\xde"))
        dis = _run([_tool("llvm-dis"), str(self.bc), "-o", "-"], 120); self.assertEqual(dis.returncode, 0, dis.stdout.decode()[-2000:])
        ir = dis.stdout.decode()
        for needle in ("getelementptr inbounds i8", "load i8", "zext i8", "mul i64", "store i64", "shufflevector", "insertelement", "<4 x i32>"): self.assertIn(needle, ir)
        p = _run([str(self.low), "probe"], 120).stdout.decode()
        for needle in ("Just (TyVector 4 (TyInt 32),SimdBinop BAdd)", "Just (TyVector 4 TyFloat,SimdBinop BFAdd)", "SimdBroadcast", "SimdBinop BFDiv", "SimdNegate", "Just BaWriteWord64", "Just AddrIndexInt8", "OK128: True Left", "BADBINOP: Left", "BADIDX: Left", "BADWR: Left", "AUDIT: Nothing / Just", "zero-count", "not a broadcast", "CmmVecAdd", "CmmVecBroadcast", "primop outside the 128-bit vector table", "Right (4,TyInt 32)"): self.assertIn(needle, p)
        self.assertIn("CLSBAD: Nothing / Nothing / Nothing / Nothing", p)
    def test_positive_verify_clang_exec(self):
        for argv in ([_tool("opt"), "-passes=verify", "-disable-output"], [_tool("llvm-bcanalyzer")]):
            p = _run(argv + [str(self.bc)], 180); self.assertEqual(p.returncode, 0, f"{argv}:\n{p.stdout.decode()[-2000:]}")
        bc2 = self.work / "simd2.bc"; self.assertEqual(_run([str(self.low), "emit", str(bc2)], 120).returncode, 0)
        self.assertEqual(bc2.read_bytes(), self.bc.read_bytes(), "bitcode emission not deterministic")
        clang = shutil.which("clang") or self.skipTest("no clang")
        (self.work / "shim.c").write_text(SHIM_C); exe = self.work / "target"
        p = _run([clang, "-O0", "-w", str(self.bc), str(self.work / "shim.c"), "-o", str(exe)], 300)
        self.assertEqual(p.returncode, 0, p.stdout.decode()[-2000:])
        got = _run([str(exe)], 60); self.assertEqual(got.returncode, 0, got.stdout.decode()[-1000:])
        self.assertEqual(got.stdout, b"255 1122334455667788 42\n")
    def test_negative_refusals(self):
        p = _run([str(self.low), "probe"], 120).stdout.decode()
        for needle in ("BADBINOP: Left", "BADIDX: Left", "vector type is not 128-bit", "not a vector type"): self.assertIn(needle, p)
        bad = self.work / "trunc.bc"; bad.write_bytes(self.bc.read_bytes()[:64]); self.assertNotEqual(_run([_tool("opt"), "-passes=verify", "-disable-output", str(bad)]).returncode, 0)
        garb = self.work / "garb.bc"; garb.write_bytes(b"not bitcode at all"); self.assertNotEqual(_run([_tool("llvm-bcanalyzer"), str(garb)]).returncode, 0)
if __name__ == "__main__": unittest.main()
