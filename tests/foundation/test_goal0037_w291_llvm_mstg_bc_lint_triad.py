#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Goal 0037 w291-g06 fastcc/tail-call + BitcodeLinter triad. Regression:
linter refused writer-legal bitcast-carried musttail (musttail; bitcast;
ret) and accepted rets carrying a non-call value of the right type.
Positive: bitcast lane clean+audit clean+encodes, direct-ret lane,
cc-resolution/demotion helpers, Java magic. Negative: ret carries arg /
other tmp, bitcast wrong operand / ret carries call / two bitcasts /
dest mismatch, audit mirrors, mixed fastcc/tailcc demotion."""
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
import MstgToLlvm (auditTailccFrames)
import MstgToLlvmBitcode (resolveTailCalleeCc, keepMusttailForFrame)
import LlvmBitcodeWriter (encodeModule)
import qualified Data.ByteString as BS
import Control.Exception (SomeException, try, evaluate)
import Data.List (isInfixOf)
import System.Exit (exitFailure)
i64 :: LlvmType
i64 = TyInt 64
i32 :: LlvmType
i32 = TyInt 32
fn :: String -> CallConv -> LlvmType -> [(LlvmType, [LlvmAttr])] -> [LlvmInst] -> LlvmFunc
fn n cc rt ps body = LlvmFunc n LExternal VDefault cc rt ps [] [] Nothing Nothing UANone Nothing (Just [LlvmBlock "entry" body])
mod1 :: LlvmFunc -> LlvmModule
mod1 f = LlvmModule "x86_64-pc-linux-gnu" "" "e.c" [] [] [f] False
self1 :: [(LlvmType, [LlvmAttr])]
self1 = [(i64, [])]
mt :: String -> CallConv -> LlvmType -> LlvmInst
mt n cc ret = ICall TailMustTail cc (TyFun ret [i64] False) (ValGlobal n) [ValArg 0] []
goodF, bitcastF, carriesArgF, carriesOtherF, bcWrongOpF, bcRetCallF, twoBcF, bcDestF :: LlvmFunc
goodF = fn "g" CCFast i64 self1 [mt "g" CCFast i64, IRet (Just (i64, ValTmp 0))]
bitcastF = fn "bc" CCFast i32 [(i64, [])] [mt "bc" CCFast i32, ICast CBitCast (ValTmp 0) i32, IRet (Just (i32, ValTmp 1))]
carriesArgF = fn "g" CCFast i64 self1 [mt "g" CCFast i64, IRet (Just (i64, ValArg 0))]
carriesOtherF = fn "g" CCFast i64 self1 [IBinop BAdd [] i64 (ValArg 0) (ValArg 0), mt "g" CCFast i64, IRet (Just (i64, ValTmp 0))]
bcWrongOpF = fn "bc" CCFast i32 [(i64, [])] [mt "bc" CCFast i32, ICast CBitCast (ValArg 0) i32, IRet (Just (i32, ValTmp 1))]
bcRetCallF = fn "bc" CCFast i32 [(i64, [])] [mt "bc" CCFast i32, ICast CBitCast (ValTmp 0) i32, IRet (Just (i32, ValTmp 0))]
twoBcF = fn "bc" CCFast i32 [(i64, [])] [mt "bc" CCFast i32, ICast CBitCast (ValTmp 0) i32, ICast CBitCast (ValTmp 1) i32, IRet (Just (i32, ValTmp 2))]
bcDestF = fn "bc" CCFast i32 [(i64, [])] [mt "bc" CCFast i32, ICast CBitCast (ValTmp 0) TyFloat, IRet (Just (TyFloat, ValTmp 1))]
has :: String -> LlvmModule -> Bool
has sub m = sub `isInfixOf` show (lintModule m)
auditBad :: String -> LlvmModule -> Bool
auditBad sub m = case auditTailccFrames m of Just e -> sub `isInfixOf` e; Nothing -> False
tryEnc :: LlvmModule -> IO String
tryEnc m = do r <- try (evaluate (length (BS.unpack (encodeModule m)))) :: IO (Either SomeException Int); return (either (\e -> "EXC " ++ show e) (\n -> "OK " ++ show n) r)
die :: String -> IO (); die m = putStrLn ("FAIL " ++ m) >> exitFailure
leg :: String -> Bool -> IO (); leg n b = if b then putStrLn ("ok " ++ n) else die n
main :: IO ()
main = do
  let purelegs = [ ("reg-bitcast-lint-clean", not (has "musttail" (mod1 bitcastF)))
                 , ("pos-direct-lint-clean", lintModule (mod1 goodF) == [])
                 , ("pos-bitcast-audit-clean", auditTailccFrames (mod1 bitcastF) == Nothing)
                 , ("neg-ret-carries-arg", has "musttail call not followed by carrying ret" (mod1 carriesArgF))
                 , ("neg-ret-carries-other", has "musttail call not followed by carrying ret" (mod1 carriesOtherF))
                 , ("neg-bc-wrong-operand", has "bitcast consumes" (mod1 bcWrongOpF))
                 , ("neg-bc-ret-carries-call", has "musttail call not followed by carrying ret" (mod1 bcRetCallF))
                 , ("neg-two-bitcasts", has "musttail call not followed by carrying ret" (mod1 twoBcF))
                 , ("neg-bc-dest-mismatch", has "bitcast destination disagrees with call" (mod1 bcDestF))
                 , ("neg-audit-carries-arg", auditBad "not followed by a carrying ret" (mod1 carriesArgF))
                 , ("pos-cc-from-proto", resolveTailCalleeCc (Just CCFast) False == CCFast)
                 , ("pos-cc-worker-fallback", resolveTailCalleeCc Nothing True == CCFast)
                 , ("pos-cc-user-fallback", resolveTailCalleeCc Nothing False == CCTail)
                 , ("pos-keep-musttail-fastcc", keepMusttailForFrame CCFast CCFast TailMustTail == TailMustTail)
                 , ("pos-keep-musttail-tailcc", keepMusttailForFrame CCTail CCTail TailMustTail == TailMustTail)
                 , ("neg-demote-mixed-musttail", keepMusttailForFrame CCTail CCFast TailMustTail == TailCall)
                 , ("pos-demote-keeps-hint", keepMusttailForFrame CCTail CCFast TailCall == TailCall && keepMusttailForFrame CCTail CCFast TailNone == TailNone) ]
  mapM_ (uncurry leg) purelegs
  e1 <- tryEnc (mod1 bitcastF); leg "pos-encode-bitcast" ("OK " `isInfixOf` e1)
  e2 <- tryEnc (mod1 goodF); leg "pos-encode-direct" ("OK " `isInfixOf` e2)
  BS.writeFile "seed.bc" (encodeModule (mod1 bitcastF))
'''
def ghc_bin(): return str(sorted(Path("/nix/store").glob("*ghc-9.14*/bin/ghc"))[0]) if Path("/nix/store").glob("*ghc-9.14*/bin/ghc") else shutil.which("ghc")
JAVA = 'import java.nio.file.*; public final class BcMagic { public static void main(String[] a) throws Exception { byte[] b = Files.readAllBytes(Path.of(a[0])); if (b.length < 4 || b[0] != 66 || b[1] != 67 || (b[2] & 0xff) != 0xC0 || (b[3] & 0xff) != 0xDE) throw new AssertionError("bad magic"); System.out.println("MAGIC-OK " + b.length); } }'
class W291Triad(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        cls.td = tempfile.TemporaryDirectory(prefix="w291g06-"); cls.addClassCleanup(cls.td.cleanup)
        cls.work = Path(cls.td.name); (cls.work / "Main.hs").write_text(HARNESS, encoding="utf-8")
        r = subprocess.run([ghc_bin(), "-O1", *STRICT, "-outputdir", str(cls.work / "obj"), f"-i{LLVM}", f"-i{JSTG}", "--make", str(cls.work / "Main.hs"), "-o", str(cls.work / "probe")], capture_output=True, timeout=1200, cwd=ROOT)
        assert r.returncode == 0, r.stderr.decode(errors="ignore")[-3000:]
        cls.exe = str(cls.work / "probe"); r = subprocess.run([cls.exe], capture_output=True, timeout=300, cwd=cls.work)
        cls.out = r.stdout.decode(); assert r.returncode == 0, cls.out[-2000:] + r.stderr.decode(errors="ignore")[-500:]
    def test_regression_surface_present(self):
        for name, marks in [("BitcodeLinter.hs", ("W291 Musttail Bitcast Lane", "bitcast consumes", "retLaneDetail")), ("MstgToLlvm.hs", ("W291 Musttail Bitcast Lane", "carriesRet")), ("MstgToLlvmBitcode.hs", ("W291 Direct Tail Fastcc Demotion", "resolveTailCalleeCc", "keepMusttailForFrame"))]:
            src = (LLVM / name).read_text(encoding="utf-8"); [self.assertIn(mk, src, name) for mk in marks]
        self.assertEqual(find_banned_git_log_s([Path(__file__)]), [])
    def test_positive_emission_and_java_magic(self):
        for legname in ("reg-bitcast-lint-clean", "pos-direct-lint-clean", "pos-bitcast-audit-clean", "pos-cc-from-proto", "pos-cc-worker-fallback", "pos-cc-user-fallback", "pos-keep-musttail-fastcc", "pos-keep-musttail-tailcc", "pos-demote-keeps-hint", "pos-encode-bitcast", "pos-encode-direct"): self.assertIn(f"ok {legname}", self.out)
        src = self.work / "BcMagic.java"; src.write_text(JAVA, encoding="utf-8")
        clsdir = cached_javac([src])
        r = subprocess.run([shutil.which("java"), "-cp", str(clsdir), "BcMagic", str(self.work / "seed.bc")], capture_output=True, timeout=120)
        self.assertEqual(r.returncode, 0, r.stderr.decode(errors="ignore")[:300]); self.assertIn("MAGIC-OK", r.stdout.decode())
    def test_negative_lint_and_emit(self):
        for legname in ("neg-ret-carries-arg", "neg-ret-carries-other", "neg-bc-wrong-operand", "neg-bc-ret-carries-call", "neg-two-bitcasts", "neg-bc-dest-mismatch", "neg-audit-carries-arg", "neg-demote-mixed-musttail"): self.assertIn(f"ok {legname}", self.out)
if __name__ == "__main__": unittest.main()
