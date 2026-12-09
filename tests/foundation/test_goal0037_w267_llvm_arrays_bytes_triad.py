# SPDX-License-Identifier: Apache-2.0  # Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Goal 0037 w267-07 triad: real .hs ByteArray/ADT -> StgToMstg -> LLVM .bc.
Regression: ByteArray (newByteArray#/writeInt8Array#/indexInt8Array#), boxed
Either, list recursion and a tail-recursive loop lower via
MstgToLlvmBitcode.lowerDocWith -> LlvmBitcodeWriter.encodeModule, and an
out-of-range constant shift (shl i32 by 32) is refused at encode time by the
MstgToLlvm.auditShiftAndIntWidths gate in encodeModule (pre-fix the writer
encoded it cleanly; LLVM verifies overshift as poison).
Positive (+): .bc passes llvm-bcanalyzer + opt -passes=verify, clang links it
with a minimal C shim main (hs_entry forwarder), stdout byte-matches native GHC.
Negative (-): truncated/garbage .bc fails opt/bcanalyzer; i0 width and overshift
modules refused by writer; truncated .mstg fails lowering.
"""
from __future__ import annotations
import glob, os, shutil, subprocess, tempfile, unittest
from pathlib import Path
ROOT = Path(__file__).resolve().parents[2]; CACHE = ROOT / ".build" / "w267-07"
SAMPLE_HS = '''{-# LANGUAGE MagicHash, UnboxedTuples #-}
module Sample (main, result, ba, loopN, listSum, eitherVal, unpackEither) where
import GHC.Exts (Int(..), newByteArray#, writeInt8Array#, indexInt8Array#, unsafeFreezeByteArray#, intToInt8#, int8ToInt#, (+#))
import GHC.Types (IO(..))
loopN :: Int -> Int -> Int
loopN 0 acc = acc
loopN n acc = loopN (n - 1) (acc + n)
listSum :: [Int] -> Int
listSum [] = 0
listSum (x : xs) = x + listSum xs
eitherVal :: Either Int Int
eitherVal = Right 41
unpackEither :: Either Int Int -> Int
unpackEither (Left n) = n
unpackEither (Right n) = n + 1
ba :: IO Int
ba = IO $ \\s -> case newByteArray# 16# s of
  (# s1, mba #) -> case writeInt8Array# mba 0# (intToInt8# 65#) s1 of
    s2 -> case writeInt8Array# mba 1# (intToInt8# 7#) s2 of
      s3 -> case unsafeFreezeByteArray# mba s3 of
        (# s4, arr #) -> (# s4, I# (int8ToInt# (indexInt8Array# arr 0#) +# int8ToInt# (indexInt8Array# arr 1#)) #)
result :: Int
result = loopN 100 0 + listSum [1 .. 10] + unpackEither eitherVal
main :: IO ()
main = do n <- ba; putStrLn (show (result + n))'''
HARNESS_HS = r'''
module Main (main) where
import Control.Exception (ErrorCall, evaluate, try)
import qualified Data.ByteString as BS
import LlvmBitcodeAst
import LlvmBitcodeWriter (encodeModule)
import MstgBridge (toJstgDoc)
import MstgCodec (thawText)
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
i32 :: LlvmType; i32 = TyInt 32
mkF :: String -> [(LlvmType, [LlvmAttr])] -> LlvmType -> [LlvmBlock] -> LlvmFunc
mkF n ps r b = LlvmFunc n LExternal VDefault CCC r ps [] [] Nothing Nothing UANone Nothing (Just b)
mkM :: [LlvmFunc] -> LlvmModule; mkM fs = LlvmModule "arm64-apple-macosx14.0.0" "" "t" [] [] fs False
badShiftMod, badTypeMod :: LlvmModule
badShiftMod = mkM [mkF "f" [(i32, [])] i32 [LlvmBlock "entry" [IBinop BShl [] i32 (ValArg 0) (ValConst (ConstInt i32 32)), IRet (Just (i32, ValTmp 0))]]]
badTypeMod = mkM [mkF "g" [(TyInt 0, [])] i32 [LlvmBlock "entry" [IRet (Just (i32, ValConst (ConstInt i32 0)))]]]
probeBad :: String -> LlvmModule -> IO ()
probeBad name m = do
  r <- try (evaluate (BS.length (encodeModule m))) :: IO (Either ErrorCall Int)
  case r of
    Left e -> putStrLn (name ++ "-REFUSED: " ++ show e)
    Right n -> putStrLn (name ++ "-ACCEPTED len=" ++ show n)
main :: IO ()
main = do
  args <- getArgs
  case args of
    ["low", i, o] -> low False i o
    ["lowexec", i, o] -> low True i o
    ["badshift"] -> probeBad "SHIFT" badShiftMod
    ["badtype"] -> probeBad "TYPE" badTypeMod
    _ -> failWith "usage: low|lowexec|badshift|badtype"'''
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
class W267LlvmTriad(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        cls.prod, cls.low = _bins(); cls.work = Path(tempfile.mkdtemp(prefix="w267-07-"))
        (cls.work / "Sample.hs").write_text(SAMPLE_HS); mstg = cls.work / "mstg-out"; mstg.mkdir()
        lib = str(Path(_ghc()).parent.parent / "lib")
        p = _run([str(cls.prod), str(cls.work / "Sample.hs"), "--target", "llvm-phaseB", "--mstg-out", str(mstg), "-no-link", "--no-dmstg-lint", "--ghc-libdir", lib, "-O2"], 300)
        assert p.returncode == 0, p.stdout.decode()[-2000:]
        cls.mstg = next(mstg.glob("*.mstg")); cls.bc = cls.work / "sample.bc"
        p = _run([str(cls.low), "low", str(cls.mstg), str(cls.bc)], 300); assert p.returncode == 0, p.stdout.decode()[-2000:]
    def test_regression_bytearray_adt_lowering_and_overshift(self):
        self.assertTrue(self.bc.read_bytes().startswith(b"BC\xc0\xde"))
        dis = _run([_tool("llvm-dis"), str(self.bc), "-o", "-"], 120); self.assertEqual(dis.returncode, 0, dis.stdout.decode()[-2000:])
        ir = dis.stdout.decode()
        for needle in ("store i8 65", "sext i8", "$wloopN", "$wlistSum", "mstg.main.Sample.result"): self.assertIn(needle, ir)
        p = _run([str(self.low), "badshift"], 120)
        self.assertIn("SHIFT-REFUSED", p.stdout.decode()); self.assertIn("shift amount out of range: 32 for i32", p.stdout.decode())
    def test_positive_verify_clang_exec_parity(self):
        for argv in ([_tool("opt"), "-passes=verify", "-disable-output"], [_tool("llvm-bcanalyzer")]):
            p = _run(argv + [str(self.bc)], 180); self.assertEqual(p.returncode, 0, f"{argv}:\n{p.stdout.decode()[-2000:]}")
        bc2 = self.work / "sample2.bc"; self.assertEqual(_run([str(self.low), "low", str(self.mstg), str(bc2)], 300).returncode, 0)
        self.assertEqual(bc2.read_bytes(), self.bc.read_bytes(), "bitcode emission not deterministic")
        g = _ghc(); nat = self.work / "native"; p = _run([g, "-O2", "-main-is", "Sample", "-o", str(nat), str(self.work / "Sample.hs"), "-outputdir", str(self.work / "ghc-obj")], 300)
        self.assertEqual(p.returncode, 0, p.stdout.decode()[-2000:])
        native = _run([str(nat)], 60); self.assertEqual(native.returncode, 0); self.assertEqual(native.stdout, b"5219\n")
        exec_bc = self.work / "exec.bc"; self.assertEqual(_run([str(self.low), "lowexec", str(self.mstg), str(exec_bc)], 300).returncode, 0)
        (self.work / "shim.c").write_text(SHIM_C); exe = self.work / "target"
        clang = shutil.which("clang") or self.skipTest("no clang")
        p = _run([clang, "-O0", "-w", str(exec_bc), str(self.work / "shim.c"), "-o", str(exe)], 300)
        self.assertEqual(p.returncode, 0, p.stdout.decode()[-2000:])
        got = _run([str(exe)], 60); self.assertEqual(got.returncode, 0, got.stdout.decode()[-1000:]); self.assertEqual(got.stdout, native.stdout)
    def test_negative_refusals(self):
        bad = self.work / "trunc.bc"; bad.write_bytes(self.bc.read_bytes()[:64])
        self.assertNotEqual(_run([_tool("opt"), "-passes=verify", "-disable-output", str(bad)]).returncode, 0)
        garb = self.work / "garb.bc"; garb.write_bytes(b"not bitcode at all"); self.assertNotEqual(_run([_tool("llvm-bcanalyzer"), str(garb)]).returncode, 0)
        p = _run([str(self.low), "badtype"], 120)
        self.assertIn("TYPE-REFUSED", p.stdout.decode()); self.assertIn("integer width out of range: 0", p.stdout.decode())
        tm = self.work / "trunc.mstg"; tm.write_bytes(self.mstg.read_bytes()[:80])
        self.assertNotEqual(_run([str(self.low), "low", str(tm), str(self.work / "x.bc")], 120).returncode, 0)
if __name__ == "__main__": unittest.main()
