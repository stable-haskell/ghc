# SPDX-License-Identifier: Apache-2.0  # Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Goal 0037 w277-s10b triad: atomicModifyMutVar#/casMutVar# (strong seq_cst
cmpxchg) + atomicReadIntArray# (seq_cst atomicrmw add 0) + atomicWriteIntArray#
(seq_cst atomic store) in MstgToLlvm, mirrored in CmmLlvmToBitcode (PrimOp
classification + seq_cst/natural-align Cmm atomic lane).
Regression: neither table knew the four primops (harness fails to build
pre-fix: MvCas/lowerCasMutVar/classifyCmmAtomicPrimop absent) and the Cmm
lane emitted unaligned order-preserving atomics.
Positive (+): harness-emitted .bc (built through the new lowerers) passes
llvm-bcanalyzer + opt -passes=verify, dis shows seq_cst cmpxchg/atomicrmw/
store, clang-links and the CAS executes (predecessor returned, cell updated).
Negative (-): struct/double cells and non-atomic PrimOps refuse; truncated/
garbage .bc fails the LLVM tools."""
from __future__ import annotations
import glob, os, shutil, subprocess, tempfile, unittest
from pathlib import Path
ROOT = Path(__file__).resolve().parents[2]; CACHE = ROOT / ".build" / "w277-s10b"
HARNESS_HS = r'''
module Main (main) where
import qualified Data.ByteString as BS
import CmmLlvmToBitcode (CmmAtomicPrimop (..), atomicAlignOfVar, classifyCmmAtomicPrimop, cmmAtomicPrimopOrdering, requireCmmAtomicPrimop)
import qualified GHC.Builtin.PrimOps as PrimOp
import qualified GHC.Llvm as G
import LlvmBitcodeAst
import LlvmBitcodeWriter (encodeModule)
import MstgToLlvm
import System.Environment (getArgs)
import System.Exit (exitFailure)
failWith :: String -> IO a; failWith e = putStrLn e >> exitFailure
i64 :: LlvmType; i64 = TyInt 64
must :: Either String LlvmInst -> LlvmInst; must (Right i) = i; must (Left e) = error e
emit :: FilePath -> IO ()
emit outp = BS.writeFile outp (encodeModule (LlvmModule "arm64-apple-macosx14.0.0" "" "t" [] [] [func] False))
  where
    cas = must (lowerCasMutVar i64 (ValArg 0) (ValArg 1) (ValArg 2))
    modc = must (lowerAtomicModifyMutVarCas i64 (ValArg 0) (ValArg 1) (ValArg 2))
    rd = must (lowerAtomicReadIntArray (ValArg 0))
    wr = must (lowerAtomicWriteIntArray (ValArg 0) (ValArg 2))
    body = [cas, modc, IExtractValue (ValTmp 0) [0], IExtractValue (ValTmp 1) [0], rd, wr, IRet (Just (i64, ValTmp 2))]
    func = LlvmFunc "run" LExternal VDefault CCC i64 [(TyPtr, []), (i64, []), (i64, [])] [] [] Nothing Nothing UANone Nothing (Just [LlvmBlock "entry" body])
probe :: IO ()
probe = do
  putStrLn ("MV: " ++ show (mutVarPrimopByName "casMutVar#") ++ " / " ++ show (mutVarPrimopByName "atomicModifyMutVar#") ++ " / " ++ show (mutVarPrimopArity MvCas) ++ " / " ++ show (mutVarPrimopArity MvAtomicModify))
  putStrLn ("AR: " ++ show (arrayPrimopByName "atomicReadIntArray#") ++ " / " ++ show (arrayPrimopByName "atomicWriteIntArray#") ++ " / " ++ show (arrayPrimopArity ArAtomicReadInt) ++ " / " ++ show (arrayPrimopArity ArAtomicWriteInt) ++ " / " ++ show (isMutableArrayPrimop ArAtomicWriteInt))
  putStrLn ("CAS: " ++ show (lowerCasMutVar i64 (ValArg 0) (ValArg 1) (ValArg 2)))
  putStrLn ("MOD: " ++ show (lowerAtomicModifyMutVarCas TyPtr (ValArg 0) (ValArg 1) (ValArg 2)))
  putStrLn ("RD: " ++ show (lowerAtomicReadIntArray (ValArg 0)))
  putStrLn ("WR: " ++ show (lowerAtomicWriteIntArray (ValArg 0) (ValArg 1)))
  putStrLn ("BADSTRUCT: " ++ show (lowerCasMutVar (TyStruct False [TyInt 64]) (ValArg 0) (ValArg 1) (ValArg 2)))
  putStrLn ("BADDBL: " ++ show (lowerCasMutVar TyDouble (ValArg 0) (ValArg 1) (ValArg 2)))
  putStrLn ("CMM: " ++ show (classifyCmmAtomicPrimop PrimOp.CasMutVarOp) ++ " / " ++ show (classifyCmmAtomicPrimop PrimOp.AtomicModifyMutVar_Op) ++ " / " ++ show (classifyCmmAtomicPrimop PrimOp.AtomicModifyMutVar2Op) ++ " / " ++ show (classifyCmmAtomicPrimop PrimOp.AtomicReadByteArrayOp_Int) ++ " / " ++ show (classifyCmmAtomicPrimop PrimOp.AtomicWriteByteArrayOp_Int) ++ " / " ++ show (classifyCmmAtomicPrimop PrimOp.ParOp))
  putStrLn ("CMMORD: " ++ show (cmmAtomicPrimopOrdering CmmAtomicCasMutVar) ++ " / " ++ show (requireCmmAtomicPrimop "probe" PrimOp.ParOp))
  putStrLn ("ALIGN: " ++ show (atomicAlignOfVar (G.LMLitVar (G.LMIntLit 0 (G.LMInt 64)))) ++ " / " ++ show (atomicAlignOfVar (G.LMLitVar (G.LMIntLit 0 (G.LMInt 32)))))
main :: IO ()
main = do { args <- getArgs; case args of { ["emit", o] -> emit o; ["probe"] -> probe; _ -> failWith "usage: emit <bc>|probe" } }'''
SHIM_C = 'extern long run(long*, long, long);\nstatic long cell = 41;\n#include <stdio.h>\nint main(void) { long r = run(&cell, 41, 42); printf("%ld %ld\\n", r, cell); return 0; }\n'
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
        assert p.returncode == 0, f"harness build failed:\n{p.stdout.decode()[-3000:]}"
        _BUILT["low"] = str(out)
    return Path(_BUILT["low"])
class W277LlvmAtomicCasTriad(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        cls.low = _build(); cls.work = Path(tempfile.mkdtemp(prefix="w277-s10b-")); cls.bc = cls.work / "atomic.bc"
        p = _run([str(cls.low), "emit", str(cls.bc)], 120); assert p.returncode == 0, p.stdout.decode()[-2000:]
    def test_regression_seqcst_cmpxchg_atomicrmw_store(self):
        self.assertTrue(self.bc.read_bytes().startswith(b"BC\xc0\xde"))
        dis = _run([_tool("llvm-dis"), str(self.bc), "-o", "-"], 120); self.assertEqual(dis.returncode, 0, dis.stdout.decode()[-2000:])
        ir = dis.stdout.decode()
        for needle in ("cmpxchg ptr", "seq_cst seq_cst", "atomicrmw add ptr", "store atomic i64", "align 8"): self.assertIn(needle, ir)
        self.assertGreaterEqual(ir.count("seq_cst"), 5)
    def test_positive_verify_clang_exec_and_probe(self):
        for argv in ([_tool("opt"), "-passes=verify", "-disable-output"], [_tool("llvm-bcanalyzer")]):
            p = _run(argv + [str(self.bc)], 180); self.assertEqual(p.returncode, 0, f"{argv}:\n{p.stdout.decode()[-2000:]}")
        bc2 = self.work / "atomic2.bc"; self.assertEqual(_run([str(self.low), "emit", str(bc2)], 120).returncode, 0)
        self.assertEqual(bc2.read_bytes(), self.bc.read_bytes(), "bitcode emission not deterministic")
        p = _run([str(self.low), "probe"], 120).stdout.decode()
        for needle in ("Just MvCas", "Just MvAtomicModify", "Just ArAtomicReadInt", "Just ArAtomicWriteInt", "ICmpXchg False", "AOSeqCst AOSeqCst SyncSystem (Just 8)", "IAtomicRMW RMWAdd", "IStoreAtomic", "Just CmmAtomicCasMutVar", "Just CmmAtomicModifyMutVar", "Just CmmAtomicReadIntArray", "Just CmmAtomicWriteIntArray"): self.assertIn(needle, p)
        (self.work / "shim.c").write_text(SHIM_C); exe = self.work / "target"
        clang = shutil.which("clang") or self.skipTest("no clang")
        p = _run([clang, "-O0", "-w", str(self.bc), str(self.work / "shim.c"), "-o", str(exe)], 300)
        self.assertEqual(p.returncode, 0, p.stdout.decode()[-2000:])
        got = _run([str(exe)], 60); self.assertEqual(got.returncode, 0, got.stdout.decode()[-1000:]); self.assertEqual(got.stdout, b"41 42\n")
    def test_negative_refusals(self):
        p = _run([str(self.low), "probe"], 120).stdout.decode()
        for needle in ("BADSTRUCT: Left", "BADDBL: Left", "primop outside the seq_cst atomic table", "Nothing"): self.assertIn(needle, p)
        bad = self.work / "trunc.bc"; bad.write_bytes(self.bc.read_bytes()[:64]); self.assertNotEqual(_run([_tool("opt"), "-passes=verify", "-disable-output", str(bad)]).returncode, 0)
        garb = self.work / "garb.bc"; garb.write_bytes(b"not bitcode at all"); self.assertNotEqual(_run([_tool("llvm-bcanalyzer"), str(garb)]).returncode, 0)
if __name__ == "__main__": unittest.main()
