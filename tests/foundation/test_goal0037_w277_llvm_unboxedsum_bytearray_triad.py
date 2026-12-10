# SPDX-License-Identifier: Apache-2.0  # Copyright (c) 2026 Moritz Angerman, zw3rk pte. ltd.
"""Goal 0037 w277-s10a triad: unboxed sums (# a | b #) + ByteArray# copy/set/index -> LLVM .bc.
Regression: MstgToLlvm had no ByteArray bulk policy (copy/set/compare/indexWord8) or unboxed-sum
layout gate; a multi-field sum constructor lowered to a bare payload struct (tag dropped) and a
MultiAlt-spelled sum case refused. Pre-fix the synth multi/multialt probes fail to verify/refuse wrong.
Positive (+): real .hs -> .bc passes llvm-bcanalyzer + opt -passes=verify, clang-links, stdout matches native.
Negative (-): unknown/wrong-arity ByteArray primops and sum arity drift refuse; truncated/garbage .bc and bad .mstg fail."""
from __future__ import annotations
import glob, os, shutil, subprocess, tempfile, unittest
from pathlib import Path
ROOT = Path(__file__).resolve().parents[2]; CACHE = ROOT / ".build" / "w277-s10a"
SAMPLE_HS = '''{-# LANGUAGE MagicHash, UnboxedTuples #-}
module Sample (main, sumL, sumR, baResult) where
import GHC.Exts
import GHC.Types (IO(..))
sumL :: Int -> (# Int# | Int# #); sumL (I# n) = (# n | #)
sumR :: Int -> (# Int# | Int# #); sumR (I# n) = (# | n #)
unwrap :: (# Int# | Int# #) -> Int; unwrap (# x | #) = I# x; unwrap (# | y #) = I# (y +# 1000#)
w8 :: ByteArray# -> Int# -> Int#; w8 a i = word2Int# (word8ToWord# (indexWord8Array# a i))
baResult :: IO Int
baResult = IO $ \\s -> case newByteArray# 16# s of
  (# s1, mba #) -> case writeWord8Array# mba 0# (wordToWord8# (int2Word# 65#)) s1 of
    s2 -> case writeWord8Array# mba 1# (wordToWord8# (int2Word# 7#)) s2 of
      s3 -> case newByteArray# 16# s3 of
        (# s4, mba2 #) -> case setByteArray# mba2 0# 4# 3# s4 of
          s5 -> case copyMutableByteArray# mba 0# mba2 4# 2# s5 of
            s6 -> case unsafeFreezeByteArray# mba s6 of
              (# s7, arr1 #) -> case copyByteArray# arr1 0# mba2 8# 2# s7 of
                s8 -> case unsafeFreezeByteArray# mba2 s8 of
                  (# s9, arr #) -> (# s9, I# (w8 arr 0# +# w8 arr 4# +# w8 arr 1# +# w8 arr 5# +# w8 arr 8# +# w8 arr 9#) #)
result :: Int; result = unwrap (sumL 41) + unwrap (sumR 1)
main :: IO (); main = do n <- baResult; putStrLn (show (result + n))'''
HARNESS_HS = r'''
module Main (main) where
import qualified Data.ByteString as BS
import LlvmBitcodeAst
import LlvmBitcodeWriter (encodeModule)
import Jstg.Ast
import MstgBridge (toJstgDoc)
import MstgCodec (thawText)
import MstgToLlvm (byteArrayPrimopArity, byteArrayPrimopByName, isMutableByteArrayPrimop, validateByteArrayPrimop, validateUnboxedSumLayout)
import MstgToLlvmBitcode (lowerDocWith, stripDeadMetadataBinds)
import System.Environment (getArgs)
import System.Exit (exitFailure)
failWith :: String -> IO a; failWith e = putStrLn e >> exitFailure
renameEntry :: LlvmModule -> LlvmModule; renameEntry m@LlvmModule{modFuncs = fs} = m{modFuncs = map ren fs} where ren f = if funName f == "main" then f{funName = "hs_entry"} else f
low :: Bool -> FilePath -> FilePath -> IO (); low ren inp outp = do
  mm <- (either failWith pure . thawText) =<< BS.readFile inp
  doc <- either failWith pure (toJstgDoc mm)
  case stripDeadMetadataBinds [doc] of
    [doc'] -> either failWith (\m -> BS.writeFile outp (encodeModule (if ren then renameEntry m else m)) >> putStrLn "BC-WROTE") (lowerDocWith Nothing doc')
    _ -> failWith "STRIP-LEFT"
probeV :: String -> Either String () -> IO (); probeV v r = putStrLn (v ++ case r of { Left e -> "-REFUSED: " ++ e; Right () -> "-OK" })
probeEmit :: IO ()
probeEmit = do
  putStrLn ("BA: " ++ show (byteArrayPrimopByName "copyByteArray#") ++ " " ++ show (byteArrayPrimopByName "setByteArray#") ++ " " ++ show (byteArrayPrimopByName "indexByteArray#") ++ " " ++ show (byteArrayPrimopByName "bogus#"))
  putStrLn ("MUT: " ++ show (fmap isMutableByteArrayPrimop (byteArrayPrimopByName "copyMutableByteArray#")) ++ " " ++ show (fmap isMutableByteArrayPrimop (byteArrayPrimopByName "compareByteArrays#")) ++ " " ++ show (fmap byteArrayPrimopArity (byteArrayPrimopByName "setByteArray#")))
  probeV "BAOK" (validateByteArrayPrimop "copyByteArray#" 6); probeV "BABAD" (validateByteArrayPrimop "copyByteArray#" 5); probeV "BABOGUS" (validateByteArrayPrimop "bogus#" 1)
  probeV "SUMOK" (validateUnboxedSumLayout "sum" 1 2 2); probeV "SUMBAD" (validateUnboxedSumLayout "sum" 1 3 2); probeV "SUMKIND" (validateUnboxedSumLayout "tuple" 0 1 1)
ident :: Entity -> String -> AstIdent; ident e n = AstIdent e (Just "main") (Just "Lib") "v" n Nothing Nothing
binder :: String -> String -> AstBinder; binder n r = AstBinder (ident BindingEntity n) [AstRep r] (Just True)
litE :: Integer -> AstExpr; litE n = AstLit (NumberLiteral "int" (show n))
litA :: Integer -> AstArg; litA n = AstLitArg (NumberLiteral "int" (show n))
mkL, mkR, mkA, mkB :: AstIdent; mkL = ident ConstructorEntity "MkL"; mkR = ident ConstructorEntity "MkR"; mkA = ident ConstructorEntity "MkA"; mkB = ident ConstructorEntity "MkB"
sumTy, multiTy :: AstIdent; sumTy = ident TyconEntity "Sum2"; multiTy = ident TyconEntity "UMulti"
sumCons :: [AstConstructor]; sumCons = [AstConstructor mkL sumTy 0 1 (UnboxedLayout "sum"), AstConstructor mkR sumTy 1 1 (UnboxedLayout "sum")]
multiCons :: [AstConstructor]; multiCons = [AstConstructor mkA multiTy 0 2 (UnboxedLayout "sum"), AstConstructor mkB multiTy 1 3 (UnboxedLayout "sum")]
litArm :: AstIdent -> String -> AstExpr -> AstAlt; litArm con b e = AstAlt (DataAlt con) [binder b "int"] e
sumBody :: AstAltType -> AstExpr; sumBody altTy = AstCase (AstCon mkR [litA 41] []) (binder "s" "lifted") altTy [litArm mkL "x" (litE 7), litArm mkR "y" (AstApp (ident BindingEntity "y") [])]
multiBody :: AstExpr; multiBody = AstCase (AstCon mkB [litA 1, litA 2, litA 3] []) (binder "s" "lifted") (AlgAlt multiTy) [AstAlt (DataAlt mkA) [binder "a" "int", binder "b" "int"] (AstApp (ident BindingEntity "a") []), AstAlt (DataAlt mkB) [binder "a" "int", binder "bb" "int", binder "c" "int"] (AstApp (ident BindingEntity "c") [])]
docOf :: [AstConstructor] -> [AstTycon] -> AstExpr -> AstDoc; docOf cons tys b = AstDoc "2.2-draft" "main" "Lib" [] [AstBindGroup False [AstBind (binder "entry" "lifted") (AstClosure "updatable" "caf" [] [] b (Just [AstRep "lifted"]) Nothing)]] cons tys []
synth :: String -> FilePath -> IO (); synth mode outp = do
  let (cons, tys, body) = case mode of
        "multi" -> (multiCons, [AstTycon multiTy [(mkA,0),(mkB,1)]], multiBody)
        "badarity" -> (multiCons, [AstTycon multiTy [(mkA,0),(mkB,1)]], AstCon mkB [litA 1, litA 2] [])
        "multialt" -> (sumCons, [AstTycon sumTy [(mkL,0),(mkR,1)]], sumBody (MultiAlt 2))
        _other -> (sumCons, [AstTycon sumTy [(mkL,0),(mkR,1)]], sumBody (AlgAlt sumTy))
  either failWith (\m -> BS.writeFile outp (encodeModule m) >> putStrLn "BC-WROTE") (lowerDocWith Nothing (docOf cons tys body))
main :: IO (); main = do
  args <- getArgs
  case args of
    ["low", i, o] -> low False i o
    ["lowexec", i, o] -> low True i o
    ["probe"] -> probeEmit
    ["synth", m, o] -> synth m o
    _ -> failWith "usage: low|lowexec|probe|synth"'''
SHIM_C = 'extern int hs_entry(int, char **);\nint main(int argc, char **argv) { return hs_entry(argc, argv); }\n'
_BUILT: dict[str, str] = {}
def _run(a, t=600): return subprocess.run(a, stdout=subprocess.PIPE, stderr=subprocess.STDOUT, timeout=t, cwd=str(ROOT))
def _ghc() -> str:
    for c in [os.environ.get("PINNED_GHC")] + sorted(glob.glob("/nix/store/*-ghc-jvm-native-oracle-9.14/bin/ghc")) + [shutil.which("ghc")]:
        if c and Path(c).is_file() and "9.14" in _run([c, "--version"], 60).stdout.decode(): return c
    raise unittest.SkipTest("no pinned GHC 9.14")
def _tool(n: str) -> str:
    for d in sorted(glob.glob("/nix/store/*-llvm-21.1.8/bin")):
        if (Path(d) / n).is_file(): return str(Path(d) / n)
    return shutil.which(n) or (_ for _ in ()).throw(unittest.SkipTest(n))
def _build(k: str, argv: list[str]) -> Path:
    if k not in _BUILT:
        obj = CACHE / "obj" if k == "low" else CACHE / "obj" / "prod"; obj.mkdir(parents=True, exist_ok=True); (CACHE / "bin").mkdir(parents=True, exist_ok=True)
        out = CACHE / "bin" / k; p = _run(argv + ["-outputdir", str(obj), "-o", str(out)])
        assert p.returncode == 0, f"build {k} failed:\n{p.stdout.decode()[-3000:]}"
        _BUILT[k] = str(out)
    return Path(_BUILT[k])
def _bins() -> tuple[Path, Path]:
    g = _ghc(); CACHE.mkdir(parents=True, exist_ok=True); src = CACHE / "Harness.hs"; src.write_text(HARNESS_HS)
    prod = _build("stg-to-mstg", [g, "--make", "-O0", "-Wall", "-Werror", "-threaded", "-rtsopts", "-package", "ghc", "-package", "ghc-boot", "-package", "base", "-package", "bytestring", "-package", "containers", "-package", "directory", "-package", "filepath", "-inative-hs/mstg", "-inative-hs/jstg", "-ifrontend/src", "-main-is", "Main", str(ROOT / "native-hs/mstg/StgToMstgDriver.hs")])
    low = _build("low", [g, "--make", "-O0", "-Wall", "-Werror", "-Wcompat", "-Wincomplete-uni-patterns", "-Wincomplete-record-updates", "-threaded", "-rtsopts", "-inative-hs/llvm", "-inative-hs/mstg", "-inative-hs/jstg", "-inative-hs/codegen", "-main-is", "Main", str(src)])
    return prod, low
class W277LlvmUnboxedSumByteArrayTriad(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        cls.prod, cls.low = _bins(); cls.work = Path(tempfile.mkdtemp(prefix="w277-s10a-"))
        (cls.work / "Sample.hs").write_text(SAMPLE_HS); mstg = cls.work / "mstg-out"; mstg.mkdir()
        lib = str(Path(_ghc()).parent.parent / "lib")
        p = _run([str(cls.prod), str(cls.work / "Sample.hs"), "--target", "llvm-phaseB", "--mstg-out", str(mstg), "-no-link", "--no-dmstg-lint", "--ghc-libdir", lib, "-O2"], 300)
        assert p.returncode == 0, p.stdout.decode()[-2000:]
        cls.mstg = next(mstg.glob("*.mstg")); cls.bc = cls.work / "sample.bc"; p = _run([str(cls.low), "low", str(cls.mstg), str(cls.bc)], 300); assert p.returncode == 0, p.stdout.decode()[-2000:]
    def test_regression_sum_and_bytearray_policy_ir(self):
        self.assertTrue(self.bc.read_bytes().startswith(b"BC\xc0\xde")); dis = _run([_tool("llvm-dis"), str(self.bc), "-o", "-"], 120); self.assertEqual(dis.returncode, 0, dis.stdout.decode()[-2000:])
        ir = dis.stdout.decode()
        for needle in ("@memmove", "@memset", "store i8"): self.assertIn(needle, ir)
        self.assertEqual(ir.count("call ptr @memmove("), 2)
        p = _run([str(self.low), "probe"], 120).stdout.decode()
        for needle in ("Just BaCopy", "Just BaSet", "Just BaIndexByteArray", "Nothing", "Just True", "Just False", "Just 5", "BAOK-OK", "BABAD-REFUSED", "BABOGUS-REFUSED", "SUMOK-OK", "SUMBAD-REFUSED", "SUMKIND-REFUSED"): self.assertIn(needle, p)
        for mode in ("sum", "multialt", "multi"):
            sb = self.work / f"{mode}.bc"; q = _run([str(self.low), "synth", mode, str(sb)], 120); self.assertEqual(q.returncode, 0, q.stdout.decode()[-1000:])
            self.assertEqual(_run([_tool("opt"), "-passes=verify", "-disable-output", str(sb)], 120).returncode, 0)
            sir = _run([_tool("llvm-dis"), str(sb), "-o", "-"], 120).stdout.decode(); self.assertIn("switch i64", sir); q = _run([str(self.low), "synth", "badarity", str(self.work / "bad.bc")], 120)
        self.assertNotEqual(q.returncode, 0); self.assertIn("unboxed sum arity mismatch: declared 3, applied to 2", q.stdout.decode())
    def test_positive_verify_clang_exec_parity(self):
        for argv in ([_tool("opt"), "-passes=verify", "-disable-output"], [_tool("llvm-bcanalyzer")]):
            p = _run(argv + [str(self.bc)], 180); self.assertEqual(p.returncode, 0, f"{argv}:\n{p.stdout.decode()[-2000:]}")
        bc2 = self.work / "sample2.bc"; self.assertEqual(_run([str(self.low), "low", str(self.mstg), str(bc2)], 300).returncode, 0); self.assertEqual(bc2.read_bytes(), self.bc.read_bytes(), "bitcode emission not deterministic")
        g = _ghc(); nat = self.work / "native"; p = _run([g, "-O2", "-main-is", "Sample", "-o", str(nat), str(self.work / "Sample.hs"), "-outputdir", str(self.work / "ghc-obj")], 300); self.assertEqual(p.returncode, 0, p.stdout.decode()[-2000:])
        native = _run([str(nat)], 60); self.assertEqual(native.returncode, 0); self.assertEqual(native.stdout, b"1192\n"); exec_bc = self.work / "exec.bc"; self.assertEqual(_run([str(self.low), "lowexec", str(self.mstg), str(exec_bc)], 300).returncode, 0)
        p = _run([_tool("opt"), "-passes=verify", "-disable-output", str(exec_bc)], 180); self.assertEqual(p.returncode, 0, p.stdout.decode()[-2000:]); (self.work / "shim.c").write_text(SHIM_C); exe = self.work / "target"
        clang = shutil.which("clang") or self.skipTest("no clang")
        p = _run([clang, "-O0", "-w", str(exec_bc), str(self.work / "shim.c"), "-o", str(exe)], 300); self.assertEqual(p.returncode, 0, p.stdout.decode()[-2000:])
        got = _run([str(exe)], 60); self.assertEqual(got.returncode, 0, got.stdout.decode()[-1000:]); self.assertEqual(got.stdout, native.stdout)
    def test_negative_refusals(self):
        bad = self.work / "trunc.bc"; bad.write_bytes(self.bc.read_bytes()[:64]); self.assertNotEqual(_run([_tool("opt"), "-passes=verify", "-disable-output", str(bad)]).returncode, 0)
        garb = self.work / "garb.bc"; garb.write_bytes(b"not bitcode at all"); self.assertNotEqual(_run([_tool("llvm-bcanalyzer"), str(garb)]).returncode, 0)
        tm = self.work / "trunc.mstg"; tm.write_bytes(self.mstg.read_bytes()[:80]); self.assertNotEqual(_run([str(self.low), "low", str(tm), str(self.work / "x.bc")], 120).returncode, 0)
if __name__ == "__main__": unittest.main()
