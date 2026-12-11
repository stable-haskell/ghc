#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Goal 0037 w289-g05 fastcc/musttail SSA + BitcodeLinter triad. Regression:
linter spuriously refused void musttail+ret void and accepted wrong-type
carrying ret; emitter spelled void jumps as valued ret. Positive: clean
fastcc pairs, void/i64 emitter shapes, wordPowLoop tail, Java magic.
Negative: ret-lane, vararg, wrong-cc, non-function, negative CCOther, boxed."""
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
import MstgToLlvm (TailSite (..), DirectWorkerSpec (..), lowerDirectWorkerSeq)
import MstgToLlvmBitcode (wordPowLoopTailSeq)
import LlvmBitcodeWriter (encodeModule)
import qualified Data.ByteString as BS
import Control.Exception (SomeException, try, evaluate)
import Data.List (isInfixOf)
import System.Exit (exitFailure)
i64 :: LlvmType
i64 = TyInt 64
fn :: String -> CallConv -> LlvmType -> [(LlvmType, [LlvmAttr])] -> [LlvmInst] -> LlvmFunc
fn n cc rt ps body = LlvmFunc n LExternal VDefault cc rt ps [] [] Nothing Nothing UANone Nothing (Just [LlvmBlock "entry" body])
mod1 :: LlvmFunc -> LlvmModule
mod1 f = LlvmModule "x86_64-pc-linux-gnu" "" "e.c" [] [] [f] False
mt :: String -> CallConv -> LlvmType -> LlvmType -> LlvmInst
mt n cc ret param = ICall TailMustTail cc (TyFun ret [param] False) (ValGlobal n) [ValArg 0] []
self1 :: [(LlvmType, [LlvmAttr])]
self1 = [(i64, [])]
voidLoopF, voidValuedF, goodFastF, badRetF, retVoidF, varargF, wrongCcF, nonfunF, negCcF, negCallF :: LlvmFunc
voidLoopF = fn "vloop" CCFast TyVoid self1 [mt "vloop" CCFast TyVoid i64, IRet Nothing]
voidValuedF = fn "vloop" CCFast TyVoid self1 [mt "vloop" CCFast TyVoid i64, IRet (Just (TyVoid, ValConst (ConstInt i64 0)))]
goodFastF = fn "g" CCFast i64 self1 [mt "g" CCFast i64 i64, IRet (Just (i64, ValTmp 0))]
badRetF = fn "g" CCFast i64 self1 [mt "g" CCFast i64 i64, IRet (Just (TyInt 32, ValTmp 0))]
retVoidF = fn "g" CCFast i64 self1 [mt "g" CCFast i64 i64, IRet Nothing]
varargF = fn "g" CCFast i64 self1 [ICall TailMustTail CCFast (TyFun i64 [i64] True) (ValGlobal "g") [ValArg 0] [], IRet (Just (i64, ValTmp 0))]
wrongCcF = fn "g" CCTail i64 self1 [mt "g" CCFast i64 i64, IRet (Just (i64, ValTmp 0))]
nonfunF = fn "g" CCFast i64 self1 [ICall TailMustTail CCFast i64 (ValGlobal "g") [ValArg 0] [], IRet (Just (i64, ValTmp 0))]
negCcF = fn "nc" (CCOther (-3)) TyVoid [] [IRet Nothing]
negCallF = fn "c" CCFast i64 [] [ICall TailNone (CCOther (-1)) (TyFun i64 [] False) (ValGlobal "c") [] [], IRet (Just (i64, ValTmp 0))]
goodMod :: LlvmModule
goodMod = LlvmModule "x86_64-pc-linux-gnu" "" "e.c" [] [] [goodFastF, voidLoopF] False
site :: CallConv -> LlvmType -> TailSite
site cc ret = TailSite True False cc cc True False ret
has :: String -> LlvmModule -> Bool
has sub m = sub `isInfixOf` show (lintModule m)
negE :: String -> Either String [LlvmInst] -> Bool
negE sub r = case r of Left e -> sub `isInfixOf` e; Right _ -> False
tryEnc :: LlvmModule -> IO String
tryEnc m = do r <- try (evaluate (length (BS.unpack (encodeModule m)))) :: IO (Either SomeException Int); return (either (\e -> "EXC " ++ show e) (\n -> "OK " ++ show n) r)
die :: String -> IO (); die m = putStrLn ("FAIL " ++ m) >> exitFailure
leg :: String -> Bool -> IO (); leg n b = if b then putStrLn ("ok " ++ n) else die n
main :: IO ()
main = do
  let voidEmit = lowerDirectWorkerSeq (site CCFast TyVoid) (DirectWorkerSpec "w" TyVoid [i64]) (ValGlobal "w") [ValArg 0] 0
      i64Emit = lowerDirectWorkerSeq (site CCFast i64) (DirectWorkerSpec "w" i64 [i64]) (ValGlobal "w") [ValArg 0] 0
      wpEmit = wordPowLoopTailSeq (ValArg 0) (ValArg 1) (ValArg 2) 7
      purelegs = [ ("reg-void-lint-clean", lintModule (mod1 voidLoopF) == [])
                 , ("pos-goodfast-lint-clean", lintModule (mod1 goodFastF) == [])
                 , ("reg-badret-lint", has "musttail ret type disagrees with call" (mod1 badRetF))
                 , ("neg-void-valued-ret", has "musttail void call followed by valued ret" (mod1 voidValuedF))
                 , ("neg-nonvoid-ret-void", has "musttail non-void call followed by ret void" (mod1 retVoidF))
                 , ("neg-vararg-musttail", has "variadic function type" (mod1 varargF))
                 , ("neg-wrong-cc", has "musttail call convention disagrees" (mod1 wrongCcF))
                 , ("neg-nonfun-musttail", has "non-function type" (mod1 nonfunF))
                 , ("neg-negcc-func", has "W289 linter: calling convention out of range" (mod1 negCcF))
                 , ("neg-negcc-call", has "W289 linter: calling convention out of range" (mod1 negCallF))
                 , ("pos-void-emit", voidEmit == Right [ICall TailMustTail CCFast (TyFun TyVoid [i64] False) (ValGlobal "w") [ValArg 0] [], IRet Nothing])
                 , ("pos-i64-emit", i64Emit == Right [ICall TailMustTail CCFast (TyFun i64 [i64] False) (ValGlobal "w") [ValArg 0] [], IRet (Just (i64, ValTmp 0))])
                 , ("pos-wordpow-tail", wpEmit == Right [ICall TailMustTail CCFast (TyFun i64 [i64, i64, i64] False) (ValGlobal "mstg.wordPowLoop") [ValArg 0, ValArg 1, ValArg 2] [], IRet (Just (i64, ValTmp 7))])
                 , ("neg-emit-boxed", negE "boxed" (lowerDirectWorkerSeq (site CCFast i64) (DirectWorkerSpec "w" i64 [TyPtr]) (ValGlobal "w") [ValArg 0] 0))
                 , ("neg-emit-mixed-cc", negE "needs a fastcc caller" (lowerDirectWorkerSeq (site CCTail i64) (DirectWorkerSpec "w" i64 [i64]) (ValGlobal "w") [ValArg 0] 0))
                 , ("neg-emit-indirect", negE "static global" (lowerDirectWorkerSeq (site CCFast i64) (DirectWorkerSpec "w" i64 [i64]) (ValArg 0) [ValArg 0] 0)) ]
  mapM_ (uncurry leg) purelegs
  e <- tryEnc goodMod; leg "pos-encode-clean" ("OK " `isInfixOf` e)
  BS.writeFile "seed.bc" (encodeModule goodMod)
'''
def ghc_bin(): return str(sorted(Path("/nix/store").glob("*ghc-9.14*/bin/ghc"))[0]) if Path("/nix/store").glob("*ghc-9.14*/bin/ghc") else shutil.which("ghc")
JAVA = 'import java.nio.file.*; public final class BcMagic { public static void main(String[] a) throws Exception { byte[] b = Files.readAllBytes(Path.of(a[0])); if (b.length < 4 || b[0] != 66 || b[1] != 67 || (b[2] & 0xff) != 0xC0 || (b[3] & 0xff) != 0xDE) throw new AssertionError("bad magic"); System.out.println("MAGIC-OK " + b.length); } }'
class W289Triad(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        cls.td = tempfile.TemporaryDirectory(prefix="w289g05-"); cls.addClassCleanup(cls.td.cleanup)
        cls.work = Path(cls.td.name); (cls.work / "Main.hs").write_text(HARNESS, encoding="utf-8")
        r = subprocess.run([ghc_bin(), "-O1", *STRICT, "-outputdir", str(cls.work / "obj"), f"-i{LLVM}", f"-i{JSTG}", "--make", str(cls.work / "Main.hs"), "-o", str(cls.work / "probe")], capture_output=True, timeout=1200, cwd=ROOT)
        assert r.returncode == 0, r.stderr.decode(errors="ignore")[-3000:]
        cls.exe = str(cls.work / "probe"); r = subprocess.run([cls.exe], capture_output=True, timeout=300, cwd=cls.work)
        cls.out = r.stdout.decode(); assert r.returncode == 0, cls.out[-2000:] + r.stderr.decode(errors="ignore")[-500:]
    def test_regression_surface_present(self):
        for name, marks in [("BitcodeLinter.hs", ("W289 linter: calling convention out of range", "musttail ret type disagrees with call", "musttail void call followed by valued ret", "retLaneDetail")), ("MstgToLlvm.hs", ("W289 Musttail Void and Ret-Type Discipline", "musttailRetInst")), ("MstgToLlvmBitcode.hs", ("wordPowLoopTailSeq", "W289 WordPowLoop Fastcc Tail Sequence"))]:
            src = (LLVM / name).read_text(encoding="utf-8"); [self.assertIn(mk, src, name) for mk in marks]
        self.assertEqual(find_banned_git_log_s([Path(__file__)]), [])
    def test_positive_emission_and_java_magic(self):
        for legname in ("reg-void-lint-clean", "pos-goodfast-lint-clean", "pos-void-emit", "pos-i64-emit", "pos-wordpow-tail", "pos-encode-clean"): self.assertIn(f"ok {legname}", self.out)
        src = self.work / "BcMagic.java"; src.write_text(JAVA, encoding="utf-8")
        clsdir = cached_javac([src])
        r = subprocess.run([shutil.which("java"), "-cp", str(clsdir), "BcMagic", str(self.work / "seed.bc")], capture_output=True, timeout=120)
        self.assertEqual(r.returncode, 0, r.stderr.decode(errors="ignore")[:300]); self.assertIn("MAGIC-OK", r.stdout.decode())
    def test_negative_lint_and_emit(self):
        for legname in ("reg-badret-lint", "neg-void-valued-ret", "neg-nonvoid-ret-void", "neg-vararg-musttail", "neg-wrong-cc", "neg-nonfun-musttail", "neg-negcc-func", "neg-negcc-call", "neg-emit-boxed", "neg-emit-mixed-cc", "neg-emit-indirect"): self.assertIn(f"ok {legname}", self.out)
if __name__ == "__main__": unittest.main()
