#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Goal 0037 w293-g03 LLVM bitcode operand-type lanes triad. Regression:
ret-lane/call-arity/phi-arm/condbr/binop/icmp-float shapes linted clean
(probe-verified pre-fix) now fail closed as W293 LintMalformed, mirrored
by MstgToLlvm auditGepPhiInst. Positive: correct lanes lint-clean,
encode, Java magic; vararg call with extra args clean."""
from __future__ import annotations
import shutil, subprocess, sys, tempfile, unittest
from pathlib import Path
sys.path.insert(0, str(Path(__file__).resolve().parent))
from _jvm_test_cache import cached_javac, find_banned_git_log_s  # noqa: E402
ROOT = Path(__file__).resolve().parents[2]; LLVM = ROOT / "native-hs" / "llvm"; JSTG = ROOT / "native-hs" / "jstg"; STRICT = ["-Wall", "-Werror", "-Wcompat", "-Wincomplete-uni-patterns", "-Wincomplete-record-updates"]
HARNESS = r'''
module Main (main) where
import LlvmBitcodeAst
import BitcodeLinter (lintModule)
import MstgToLlvm (auditGepPhiInst)
import LlvmBitcodeWriter (encodeModule)
import qualified Data.ByteString as BS
import Control.Exception (SomeException, try, evaluate)
import Data.List (isInfixOf)
import System.Exit (exitFailure)
i64,i32,i1 :: LlvmType
i64 = TyInt 64; i32 = TyInt 32; i1 = TyInt 1
fn :: String -> LlvmType -> [(LlvmType,[LlvmAttr])] -> [LlvmBlock] -> LlvmFunc
fn n rt ps bs = LlvmFunc n LExternal VDefault CCC rt ps [] [] Nothing Nothing UANone Nothing (Just bs)
e1 :: [LlvmInst] -> LlvmBlock
e1 is = LlvmBlock "entry" is
mod1 :: LlvmFunc -> LlvmModule
mod1 f = LlvmModule "x86_64-pc-linux-gnu" "" "e.c" [] [] [f] False
goodF :: LlvmFunc
goodF = fn "g" i64 [(i64,[])] [e1 [IBinop BAdd [] i64 (ValArg 0) (ValArg 0), IRet (Just (i64, ValTmp 0))]]
callF :: LlvmFunc
callF = fn "c" i64 [(i64,[])] [e1 [ICall TailNone CCC (TyFun i64 [i64] False) (ValGlobal "c") [ValArg 0] [], IRet (Just (i64, ValTmp 0))]]
varargF :: LlvmFunc
varargF = fn "va" i64 [(i64,[])] [e1 [ICall TailNone CCC (TyFun i64 [i64] True) (ValGlobal "va") [ValArg 0, ValConst (ConstInt i64 7)] [], IRet (Just (i64, ValTmp 0))]]
phiF :: LlvmFunc
phiF = fn "p" i64 [(i64,[]),(i1,[])] [e1 [ICondBr (ValArg 1) "t" "f"], LlvmBlock "t" [IBr "m"], LlvmBlock "f" [IBr "m"], LlvmBlock "m" [IPhi i64 [(ValArg 0,"t"),(ValConst (ConstInt i64 7),"f")], IRet (Just (i64, ValTmp 0))]]
voidF :: LlvmFunc
voidF = fn "v" TyVoid [(i64,[])] [e1 [IRet Nothing]]
badRetTyF, badRetVoidF, badValuedVoidF, badRetValF, badArityF, badArgTyF, badFnTyF, badPhiF, badCondF, badBinopF, badIcmpF, badFcmpF :: LlvmFunc
badRetTyF = fn "a1" i64 [(i64,[])] [e1 [IRet (Just (i32, ValConst (ConstInt i32 3)))]]
badRetVoidF = fn "a2" i64 [(i64,[])] [e1 [IRet Nothing]]
badValuedVoidF = fn "a3" TyVoid [(i64,[])] [e1 [IRet (Just (i64, ValArg 0))]]
badRetValF = fn "a4" i64 [(i64,[])] [e1 [IRet (Just (i64, ValConst (ConstInt i32 3)))]]
badArityF = fn "b1" i64 [(i64,[]),(i64,[])] [e1 [ICall TailNone CCC (TyFun i64 [i64,i64] False) (ValGlobal "b1") [ValArg 0] [], IRet (Just (i64, ValTmp 0))]]
badArgTyF = fn "b2" i64 [(i64,[])] [e1 [ICall TailNone CCC (TyFun i64 [i32] False) (ValGlobal "b2") [ValArg 0] [], IRet (Just (i64, ValTmp 0))]]
badFnTyF = fn "b3" i64 [(i64,[])] [e1 [ICall TailNone CCC i64 (ValGlobal "b3") [ValArg 0] [], IRet (Just (i64, ValTmp 0))]]
badPhiF = fn "c1" i64 [(i64,[])] [e1 [IBr "m"], LlvmBlock "m" [IPhi i64 [(ValConst (ConstInt i32 3),"entry")], IRet (Just (i64, ValTmp 0))]]
badCondF = fn "d1" i64 [(i64,[])] [e1 [ICondBr (ValArg 0) "t" "f"], LlvmBlock "t" [IRet (Just (i64, ValArg 0))], LlvmBlock "f" [IRet (Just (i64, ValArg 0))]]
badBinopF = fn "e1" i64 [(i64,[])] [e1 [IBinop BAdd [] i64 (ValConst (ConstInt i32 1)) (ValConst (ConstInt i32 2)), IRet (Just (i64, ValTmp 0))]]
badIcmpF = fn "f1" i1 [(TyFloat,[])] [e1 [ICmp ICmpEq TyFloat (ValArg 0) (ValArg 0), IRet (Just (i1, ValTmp 0))]]
badFcmpF = fn "f2" i1 [(i64,[])] [e1 [FCmp FCmpOeq i64 (ValArg 0) (ValArg 0), IRet (Just (i1, ValTmp 0))]]
badCallInst :: LlvmInst
badCallInst = ICall TailNone CCC (TyFun i64 [i64,i64] False) (ValGlobal "x") [ValArg 0] []
has :: String -> LlvmModule -> Bool
has sub m = sub `isInfixOf` show (lintModule m)
clean :: LlvmFunc -> Bool
clean f = lintModule (mod1 f) == []
tryEnc :: LlvmModule -> IO String
tryEnc m = do r <- try (evaluate (length (BS.unpack (encodeModule m)))) :: IO (Either SomeException Int); return (either (\ex -> "EXC " ++ show ex) (\n -> "OK " ++ show n) r)
die :: String -> IO ()
die m = putStrLn ("FAIL " ++ m) >> exitFailure
leg :: String -> Bool -> IO ()
leg n b = if b then putStrLn ("ok " ++ n) else die n
main :: IO ()
main = do
  mapM_ (uncurry leg)
    [ ("pos-good-clean", clean goodF), ("pos-call-clean", clean callF)
    , ("pos-vararg-clean", clean varargF), ("pos-phi-cond-clean", clean phiF)
    , ("pos-void-clean", clean voidF)
    , ("neg-ret-ty", has "ret type disagrees with function" (mod1 badRetTyF))
    , ("neg-ret-void", has "ret void in non-void function" (mod1 badRetVoidF))
    , ("neg-valued-void", has "valued ret in void function" (mod1 badValuedVoidF))
    , ("neg-ret-value-ty", has "ret value type disagrees" (mod1 badRetValF))
    , ("neg-call-arity", has "call arity disagrees with prototype" (mod1 badArityF))
    , ("neg-call-arg-ty", has "call argument type disagrees" (mod1 badArgTyF))
    , ("neg-call-fn-ty", has "call with a non-function type" (mod1 badFnTyF))
    , ("neg-phi-arm-ty", has "phi incoming type disagrees" (mod1 badPhiF))
    , ("neg-condbr-i64", has "condbr condition must be i1" (mod1 badCondF))
    , ("neg-binop-ty", has "operand type disagrees" (mod1 badBinopF))
    , ("neg-icmp-float", has "icmp operand type must be integer" (mod1 badIcmpF))
    , ("neg-fcmp-int", has "fcmp operand type must be floating-point" (mod1 badFcmpF))
    , ("neg-audit-arity", maybe False ("call arity disagrees with its function type" `isInfixOf`) (auditGepPhiInst badCallInst))
    , ("pos-audit-good-call", auditGepPhiInst (ICall TailNone CCC (TyFun i64 [i64] False) (ValGlobal "x") [ValArg 0] []) == Nothing) ]
  enc <- tryEnc (mod1 goodF); leg "pos-encode-good" ("OK " `isInfixOf` enc)
  BS.writeFile "seed.bc" (encodeModule (mod1 goodF))
'''
def ghc_bin(): return str(sorted(Path("/nix/store").glob("*ghc-9.14*/bin/ghc"))[0]) if Path("/nix/store").glob("*ghc-9.14*/bin/ghc") else shutil.which("ghc")
JAVA = 'import java.nio.file.*; public final class BcMagic { public static void main(String[] a) throws Exception { byte[] b = Files.readAllBytes(Path.of(a[0])); if (b.length < 4 || b[0] != 66 || b[1] != 67 || (b[2] & 0xff) != 0xC0 || (b[3] & 0xff) != 0xDE) throw new AssertionError("bad magic"); System.out.println("MAGIC-OK " + b.length); } }'
class W293Triad(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        cls.td = tempfile.TemporaryDirectory(prefix="w293g03-"); cls.addClassCleanup(cls.td.cleanup)
        cls.work = Path(cls.td.name); (cls.work / "Main.hs").write_text(HARNESS, encoding="utf-8")
        r = subprocess.run([ghc_bin(), "-O1", *STRICT, "-outputdir", str(cls.work / "obj"), f"-i{LLVM}", f"-i{JSTG}", "--make", str(cls.work / "Main.hs"), "-o", str(cls.work / "probe")], capture_output=True, timeout=1200, cwd=ROOT)
        assert r.returncode == 0, r.stderr.decode(errors="ignore")[-3000:]
        cls.exe = str(cls.work / "probe"); r = subprocess.run([cls.exe], capture_output=True, timeout=300, cwd=cls.work)
        cls.out = r.stdout.decode(); assert r.returncode == 0, cls.out[-2000:] + r.stderr.decode(errors="ignore")[-500:]
    def test_regression_surface_present(self):
        for name, marks in [("BitcodeLinter.hs", ("W293 Operand-Type Lanes", "retDetail", "callDetail", "W293 linter")), ("MstgToLlvm.hs", ("W293 Call Arity Lane", "arityBad"))]:
            src = (LLVM / name).read_text(encoding="utf-8"); [self.assertIn(mk, src, name) for mk in marks]
        self.assertEqual(find_banned_git_log_s([Path(__file__)]), [])
    def test_positive_emission_and_java_magic(self):
        for legname in ("pos-good-clean", "pos-call-clean", "pos-vararg-clean", "pos-phi-cond-clean", "pos-void-clean", "pos-audit-good-call", "pos-encode-good"): self.assertIn(f"ok {legname}", self.out)
        src = self.work / "BcMagic.java"; src.write_text(JAVA, encoding="utf-8")
        clsdir = cached_javac([src])
        r = subprocess.run([shutil.which("java"), "-cp", str(clsdir), "BcMagic", str(self.work / "seed.bc")], capture_output=True, timeout=120)
        self.assertEqual(r.returncode, 0, r.stderr.decode(errors="ignore")[:300]); self.assertIn("MAGIC-OK", r.stdout.decode())
    def test_negative_lint_and_audit(self):
        for legname in ("neg-ret-ty", "neg-ret-void", "neg-valued-void", "neg-ret-value-ty", "neg-call-arity", "neg-call-arg-ty", "neg-call-fn-ty", "neg-phi-arm-ty", "neg-condbr-i64", "neg-binop-ty", "neg-icmp-float", "neg-fcmp-int", "neg-audit-arity"): self.assertIn(f"ok {legname}", self.out)
if __name__ == "__main__": unittest.main()
