# SPDX-License-Identifier: Apache-2.0  # Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Goal 0037 w269-07 triad: CString/Text, PAP closures, IORef parity.
Regression: Addr#/CString unpack+index+plus/minus, PAPs/higher-order fns and IORef (MutVar#/State#) sequencing lower via MstgToLlvmBitcode -> encodeModule, whose new auditCStringPapIORef gate refuses corrupt CString globals, drifted .apply trampolines and non-value stores at encode time.
Positive (+): real .hs -> StgToMstg -> .bc passes llvm-bcanalyzer + opt -passes=verify, clang-links, stdout matches native GHC.
Negative (-): writer refusals; truncated/garbage .bc fails tools; bad .mstg fails.
"""
from __future__ import annotations
import glob, os, shutil, subprocess, tempfile, unittest
from pathlib import Path
ROOT = Path(__file__).resolve().parents[2]; CACHE = ROOT / ".build" / "w269-07"
SAMPLE_HS = '''{-# LANGUAGE MagicHash #-}
module Sample (main, papVal, cstrVal, addrVal, ioRefVal, applyTwice, add5val) where
import GHC.Exts (Int(..), (+#))
import GHC.Prim (minusAddr#, plusAddr#, indexWord8OffAddr#, word8ToWord#, word2Int#)
import GHC.CString (unpackCString#)
import Data.IORef (newIORef, readIORef, writeIORef, modifyIORef)
add2 :: Int -> Int -> Int; add2 a b = a + b
applyTwice :: (Int -> Int) -> Int -> Int; applyTwice f x = f (f x)
add5val :: Int -> Int; add5val = add2 5
papVal :: Int; papVal = add5val 37 + applyTwice (+ 1) 10 + applyTwice add5val 3
cstrVal :: String; cstrVal = unpackCString# "cstring-ok"#
addrVal :: Int; addrVal = I# (word2Int# (word8ToWord# (indexWord8OffAddr# (plusAddr# "BA"# 0#) 1#)) +# minusAddr# "hello"# "hello"#)
ioRefVal :: IO Int; ioRefVal = do r <- newIORef 0; writeIORef r 41; modifyIORef r (+ 1); readIORef r
main :: IO (); main = do putStrLn "hello-literal"; putStrLn cstrVal; print papVal; print addrVal; n <- ioRefVal; print n'''
HARNESS_HS = r'''
module Main (main) where
import Control.Exception (ErrorCall, evaluate, try)
import qualified Data.ByteString as BS
import LlvmBitcodeAst
import LlvmBitcodeWriter (encodeModule)
import MstgBridge (toJstgDoc)
import MstgCodec (thawText)
import MstgToLlvm (CStringPrimop(..), MutVarPrimop(..), addrPrimopByName, cstringIsUtf8, cstringPrimopByName, lowerCStringGlobal, lowerMutVarRead, lowerPapCall, mutVarPrimopArity, mutVarPrimopByName, papShape, remainingArity)
import MstgToLlvmBitcode (lowerDocWith, stripDeadMetadataBinds)
import System.Environment (getArgs)
import System.Exit (exitFailure)
failWith :: String -> IO a; failWith e = putStrLn e >> exitFailure
renameEntry :: LlvmModule -> LlvmModule
renameEntry m@LlvmModule{modFuncs = fs} = m{modFuncs = map ren fs}
  where ren f = if funName f == "main" then f{funName = "hs_entry"} else f
low :: Bool -> FilePath -> FilePath -> IO ()
low ren inp outp = do
  mm <- (either failWith pure . thawText) =<< BS.readFile inp
  doc <- either failWith pure (toJstgDoc mm)
  case stripDeadMetadataBinds [doc] of
    [doc'] -> either failWith (\m -> BS.writeFile outp (encodeModule (if ren then renameEntry m else m)) >> putStrLn "BC-WROTE") (lowerDocWith Nothing doc')
    _ -> failWith "STRIP-LEFT"
i32, i64 :: LlvmType; i32 = TyInt 32; i64 = TyInt 64
mkF :: String -> [(LlvmType, [LlvmAttr])] -> LlvmType -> [LlvmBlock] -> LlvmFunc
mkF n ps r b = LlvmFunc n LExternal VDefault CCC r ps [] [] Nothing Nothing UANone Nothing (Just b)
mkM :: String -> [LlvmGlobal] -> [LlvmFunc] -> LlvmModule; mkM nm gs fs = LlvmModule "arm64-apple-macosx14.0.0" "" nm gs [] fs False
badStrMod :: LlvmModule; badStrMod = mkM "t" [LlvmGlobal "badstr" LExternal VDefault True (TyArray 4 (TyInt 8)) (Just (ConstCString (BS.pack [65, 0, 66]))) Nothing Nothing UANone []] []
badTrampMod, goodPapMod, badStoreMod :: LlvmModule
badTrampMod = mkM "t" [] [mkF "code" [(i32, [])] i32 [LlvmBlock "entry" [IRet (Just (i32, ValArg 0))]], mkF "code.apply" [(TyPtr, []), (i32, [])] i64 [LlvmBlock "entry" [IRet (Just (i64, ValConst (ConstInt i64 0)))]]]
goodPapMod = mkM "t" [] [mkF "code" [(i32, [])] i32 [LlvmBlock "entry" [IRet (Just (i32, ValArg 0))]], mkF "code.apply" [(TyPtr, []), (i32, [])] i32 [LlvmBlock "entry" [IRet (Just (i32, ValArg 1))]], mkF "caller" [(TyPtr, []), (i32, [])] i32 [LlvmBlock "entry" [ICall TailNone CCFast (TyFun i32 [TyPtr, i32] False) (ValGlobal "code.apply") [ValArg 0, ValArg 1] [], IRet (Just (i32, ValTmp 0))]]]
badStoreMod = mkM "t" [] [mkF "f" [(TyPtr, [])] TyVoid [LlvmBlock "entry" [IStore (ValConstTy TyLabel ConstUndef) (ValArg 0) Nothing False, IRet Nothing]]]
probeBad :: String -> LlvmModule -> IO ()
probeBad name m = do { r <- try (evaluate (BS.length (encodeModule m))) :: IO (Either ErrorCall Int); case r of { Left e -> putStrLn (name ++ "-REFUSED: " ++ show e); Right n -> putStrLn (name ++ "-ACCEPTED len=" ++ show n) } }
probeEmit :: IO ()
probeEmit = do
  putStrLn ("CS: " ++ show (cstringPrimopByName "unpackCStringUtf8#") ++ " utf8=" ++ show (cstringIsUtf8 CsUnpack) ++ "/" ++ show (cstringIsUtf8 CsUnpackUtf8) ++ " bogus=" ++ show (cstringPrimopByName "bogus#") ++ " ADDR: " ++ show (addrPrimopByName "plusAddr#") ++ " / " ++ show (addrPrimopByName "bogusAddr#"))
  putStrLn ("PAP: " ++ show (papShape 2 1) ++ " rem=" ++ show (remainingArity 2 1) ++ " full=" ++ show (papShape 2 2) ++ " over=" ++ show (papShape 2 3))
  case lowerPapCall (TyFun i32 [i32] False) (ValGlobal "code.apply") [ValArg 0, ValArg 1] of { Left e -> putStrLn ("PAPBAD-REFUSED: " ++ e); Right i -> putStrLn ("PAPBAD-ACCEPTED: " ++ show i) }
  case lowerPapCall (TyFun i32 [i32] False) (ValGlobal "code.apply") [ValArg 0] of { Left e -> putStrLn ("PAPOK-REFUSED: " ++ e); Right i -> putStrLn ("PAPOK-OK: " ++ show i) }
  putStrLn ("MV: " ++ show (mutVarPrimopByName "writeMutVar#") ++ " arity=" ++ show (mutVarPrimopArity MvWrite) ++ " bogus=" ++ show (mutVarPrimopByName "bogus#"))
  case lowerMutVarRead (TyFun i32 [] False) (ValArg 0) of { Left e -> putStrLn ("MVREAD-REFUSED: " ++ e); Right i -> putStrLn ("MVREAD-ACCEPTED: " ++ show i) }
  case lowerCStringGlobal "s" [65, 0, 66] of { Left e -> putStrLn ("CSG-REFUSED: " ++ e); Right g -> putStrLn ("CSG-ACCEPTED: " ++ globName g) }
  case lowerCStringGlobal "ok" [65, 66] of { Left e -> putStrLn ("CSGOK-REFUSED: " ++ e); Right g -> putStrLn ("CSGOK-OK " ++ show (globType g)) }
main :: IO ()
main = do
  args <- getArgs
  case args of
    ["low", i, o] -> low False i o
    ["lowexec", i, o] -> low True i o
    ["badstr"] -> probeBad "STR" badStrMod
    ["badtramp"] -> probeBad "TRAMP" badTrampMod
    ["badstore"] -> probeBad "STORE" badStoreMod
    ["goodpap"] -> do probeBad "GOODPAP" goodPapMod; probeEmit
    _ -> failWith "usage: low|lowexec|badstr|badtramp|badstore|goodpap"'''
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
    low = _build("low", [g, "--make", "-O0", "-Wall", "-Werror", "-threaded", "-rtsopts", "-inative-hs/llvm", "-inative-hs/mstg", "-inative-hs/jstg", "-inative-hs/codegen", "-main-is", "Main", str(src)])
    return prod, low
class W269LlvmStringsPapsTriad(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        cls.prod, cls.low = _bins(); cls.work = Path(tempfile.mkdtemp(prefix="w269-07-"))
        (cls.work / "Sample.hs").write_text(SAMPLE_HS); mstg = cls.work / "mstg-out"; mstg.mkdir()
        lib = str(Path(_ghc()).parent.parent / "lib")
        p = _run([str(cls.prod), str(cls.work / "Sample.hs"), "--target", "llvm-phaseB", "--mstg-out", str(mstg), "-no-link", "--no-dmstg-lint", "--ghc-libdir", lib, "-O2"], 300)
        assert p.returncode == 0, p.stdout.decode()[-2000:]
        cls.mstg = next(mstg.glob("*.mstg")); cls.bc = cls.work / "sample.bc"
        p = _run([str(cls.low), "low", str(cls.mstg), str(cls.bc)], 300); assert p.returncode == 0, p.stdout.decode()[-2000:]
    def test_regression_cstring_pap_ioref_lane(self):
        self.assertTrue(self.bc.read_bytes().startswith(b"BC\xc0\xde"))
        dis = _run([_tool("llvm-dis"), str(self.bc), "-o", "-"], 120); self.assertEqual(dis.returncode, 0, dis.stdout.decode()[-2000:])
        ir = dis.stdout.decode()
        for needle in ('c"hello-literal\\00"', "mstg.str.top", "mstg.unpackAppendCString", "mstg.minusAddr", "store i64 41"): self.assertIn(needle, ir)
        p = _run([str(self.low), "badstr"], 120).stdout.decode()
        self.assertIn("STR-REFUSED", p); self.assertIn("interior NUL byte", p)
        p = _run([str(self.low), "badtramp"], 120).stdout.decode()
        self.assertIn("TRAMP-REFUSED", p); self.assertIn("return type disagrees with base function", p)
        p = _run([str(self.low), "badstore"], 120).stdout.decode()
        self.assertIn("STORE-REFUSED", p); self.assertIn("store of non-value type", p)
    def test_positive_verify_clang_exec_parity(self):
        for argv in ([_tool("opt"), "-passes=verify", "-disable-output"], [_tool("llvm-bcanalyzer")]):
            p = _run(argv + [str(self.bc)], 180); self.assertEqual(p.returncode, 0, f"{argv}:\n{p.stdout.decode()[-2000:]}")
        bc2 = self.work / "sample2.bc"; self.assertEqual(_run([str(self.low), "low", str(self.mstg), str(bc2)], 300).returncode, 0)
        self.assertEqual(bc2.read_bytes(), self.bc.read_bytes(), "bitcode emission not deterministic")
        p = _run([str(self.low), "goodpap"], 120).stdout.decode()
        for needle in ("GOODPAP-ACCEPTED", "Just CsUnpackUtf8", "Just AddrPlus", "Right PapPartial", "over-applied PAP", "PAPBAD-REFUSED", "PAPOK-OK", "Just MvWrite", "arity=3", "MutVar cell of non-value type", "CSG-REFUSED", "CSGOK-OK"): self.assertIn(needle, p)
        g = _ghc(); nat = self.work / "native"; p = _run([g, "-O2", "-main-is", "Sample", "-o", str(nat), str(self.work / "Sample.hs"), "-outputdir", str(self.work / "ghc-obj")], 300)
        self.assertEqual(p.returncode, 0, p.stdout.decode()[-2000:])
        native = _run([str(nat)], 60); self.assertEqual(native.returncode, 0); self.assertEqual(native.stdout, b"hello-literal\ncstring-ok\n67\n65\n42\n")
        exec_bc = self.work / "exec.bc"; self.assertEqual(_run([str(self.low), "lowexec", str(self.mstg), str(exec_bc)], 300).returncode, 0)
        p = _run([_tool("opt"), "-passes=verify", "-disable-output", str(exec_bc)], 180); self.assertEqual(p.returncode, 0, p.stdout.decode()[-2000:])
        (self.work / "shim.c").write_text(SHIM_C); exe = self.work / "target"
        clang = shutil.which("clang") or self.skipTest("no clang")
        p = _run([clang, "-O0", "-w", str(exec_bc), str(self.work / "shim.c"), "-o", str(exe)], 300)
        self.assertEqual(p.returncode, 0, p.stdout.decode()[-2000:])
        got = _run([str(exe)], 60); self.assertEqual(got.returncode, 0, got.stdout.decode()[-1000:]); self.assertEqual(got.stdout, native.stdout)
    def test_negative_refusals(self):
        bad = self.work / "trunc.bc"; bad.write_bytes(self.bc.read_bytes()[:64]); self.assertNotEqual(_run([_tool("opt"), "-passes=verify", "-disable-output", str(bad)]).returncode, 0)
        garb = self.work / "garb.bc"; garb.write_bytes(b"not bitcode at all"); self.assertNotEqual(_run([_tool("llvm-bcanalyzer"), str(garb)]).returncode, 0)
        tm = self.work / "trunc.mstg"; tm.write_bytes(self.mstg.read_bytes()[:80]); self.assertNotEqual(_run([str(self.low), "low", str(tm), str(self.work / "x.bc")], 120).returncode, 0)
if __name__ == "__main__": unittest.main()
