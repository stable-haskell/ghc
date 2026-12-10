# SPDX-License-Identifier: Apache-2.0  # Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Goal 0037 w272-s10a triad: Int64#/Word64# bitwise/shift/compare + switch.
Regression: widePrimopByName missed and64#/or64#/xor64#/not64#, and a
corrupt ISwitch encoded cleanly. Positive (+): real .hs -> .bc passes llvm-bcanalyzer + opt -passes=verify, clang-links, stdout matches native."""
from __future__ import annotations
import glob, os, shutil, subprocess, tempfile, unittest
from pathlib import Path
ROOT = Path(__file__).resolve().parents[2]; CACHE = ROOT / ".build" / "w272-s10a"
SAMPLE_HS = '''{-# LANGUAGE MagicHash #-}
module Sample (main, cl, cw) where
import GHC.Exts (Int(..))
import GHC.Prim (Int#, Int64#, Word64#, subInt64#, subWord64#, and64#, or64#, xor64#, not64#, negateInt64#, uncheckedIShiftL64#, uncheckedIShiftRA64#, uncheckedIShiftRL64#, uncheckedShiftL64#, uncheckedShiftRL64#, eqInt64#, ltWord64#, gtInt64#, int64ToInt#, word64ToInt64#, intToInt64#, int64ToWord64#)
import Data.Int (Int64)
import Data.Word (Word64)
{-# NOINLINE i64calc #-}
i64calc (k :: Int64#) = int64ToInt# (uncheckedIShiftRA64# (word64ToInt64# (and64# (xor64# (int64ToWord64# (subInt64# (uncheckedIShiftL64# k 2#) k)) (not64# (int64ToWord64# (intToInt64# 0#)))) (int64ToWord64# (intToInt64# 255#)))) 1#)
{-# NOINLINE w64calc #-}
w64calc (k :: Word64#) = int64ToInt# (word64ToInt64# (uncheckedShiftRL64# (or64# (xor64# (subWord64# (uncheckedShiftL64# k 3#) k) (not64# (int64ToWord64# (intToInt64# 0#)))) (int64ToWord64# (intToInt64# 16#))) 2#))
{-# NOINLINE cmp #-}
cmp :: Int64# -> Word64# -> Int#
cmp a b = case eqInt64# a a of 1# -> case ltWord64# b (uncheckedShiftL64# b 1#) of 1# -> case gtInt64# a (intToInt64# 0#) of 1# -> 7#; _ -> 5#; _ -> 3#; _ -> 1#
cl :: Int64 -> Int
cl 0 = 10; cl 1 = 11; cl 2 = 12; cl _ = 13
cw :: Word64 -> Int
cw 0 = 20; cw 3 = 23; cw _ = 29
{-# NOINLINE swi #-}
swi :: Int# -> Int#
swi k = case k of 0# -> 10#; 1# -> 11#; 2# -> 12#; 3# -> 14#; _ -> 13#
main :: IO ()
main = do print (I# (i64calc (intToInt64# 20#))); print (I# (w64calc (int64ToWord64# (intToInt64# 7#)))); print (I# (cmp (negateInt64# (intToInt64# 5#)) (int64ToWord64# (intToInt64# 3#)))); print (cl 1); print (cl 99); print (cw 3); print (cw 8); print (I# (swi 2#)); print (I# (swi 9#))'''
HARNESS_HS = r'''
module Main (main) where
import Control.Exception (ErrorCall, evaluate, try)
import qualified Data.ByteString as BS
import LlvmBitcodeAst
import LlvmBitcodeWriter (encodeModule)
import MstgBridge (toJstgDoc)
import MstgCodec (thawText)
import MstgToLlvm (lowerSwitchJumpTable, lowerWideBinop, widePrimopByName)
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
i64 :: LlvmType; i64 = TyInt 64
i32 :: LlvmType; i32 = TyInt 32
mkF :: String -> [(LlvmType, [LlvmAttr])] -> LlvmType -> [LlvmBlock] -> LlvmFunc
mkF n ps r b = LlvmFunc n LExternal VDefault CCC r ps [] [] Nothing Nothing UANone Nothing (Just b)
mkM :: String -> [LlvmFunc] -> LlvmModule; mkM nm fs = LlvmModule "arm64-apple-macosx14.0.0" "" nm [] [] fs False
ret0 :: LlvmBlock; ret0 = LlvmBlock "bb0" [IRet (Just (i64, ValConst (ConstInt i64 0)))]
swMod :: [(LlvmConst, String)] -> LlvmModule
swMod cases = mkM "t" [mkF "f" [(i64, [])] i64 [LlvmBlock "entry" [ISwitch i64 (ValArg 0) "bb0" cases], ret0]]
dupSwMod, goodSwMod :: LlvmModule
dupSwMod = swMod [(ConstInt i64 1, "bb0"), (ConstInt i64 1, "bb0")]
goodSwMod = swMod [(ConstInt i64 0, "bb0"), (ConstInt i64 1, "bb0"), (ConstInt i64 (-1), "bb0")]
probeBad :: String -> LlvmModule -> IO ()
probeBad name m = do { r <- try (evaluate (BS.length (encodeModule m))) :: IO (Either ErrorCall Int); case r of { Left e -> putStrLn (name ++ "-REFUSED: " ++ show e); Right n -> putStrLn (name ++ "-ACCEPTED len=" ++ show n) } }
probeEmit :: IO ()
probeEmit = do
  putStrLn ("WP: " ++ show (widePrimopByName "and64#") ++ " / " ++ show (widePrimopByName "xor64#") ++ " / " ++ show (widePrimopByName "not64#") ++ " / " ++ show (widePrimopByName "bogus#"))
  case lowerWideBinop BAnd (ValArg 0) (ValArg 1) of { Left e -> putStrLn ("WIDEAND-REFUSED: " ++ e); Right i -> putStrLn ("WIDEAND-OK: " ++ show i) }
  case lowerSwitchJumpTable i64 (ValArg 0) "bb0" [(ConstInt i64 0, "bb0"), (ConstInt i64 1, "bb0")] of { Left e -> putStrLn ("SWGOOD-REFUSED: " ++ e); Right i -> putStrLn ("SWGOOD-OK: " ++ show i) }
  case lowerSwitchJumpTable TyDouble (ValArg 0) "bb0" [] of { Left e -> putStrLn ("SWFLOAT-REFUSED: " ++ e); Right i -> putStrLn ("SWFLOAT-ACCEPTED: " ++ show i) }
  case lowerSwitchJumpTable i32 (ValArg 0) "bb0" [(ConstInt i32 4294967296, "bb0")] of { Left e -> putStrLn ("SWRANGE-REFUSED: " ++ e); Right i -> putStrLn ("SWRANGE-ACCEPTED: " ++ show i) }
  case lowerSwitchJumpTable i64 (ValArg 0) "bb0" [(ConstInt i64 1, "bb0"), (ConstInt i64 1, "bb0")] of { Left e -> putStrLn ("SWDUP-REFUSED: " ++ e); Right i -> putStrLn ("SWDUP-ACCEPTED: " ++ show i) }
main :: IO ()
main = do
  args <- getArgs
  case args of
    ["low", i, o] -> low False i o
    ["lowexec", i, o] -> low True i o
    ["badswitch"] -> probeBad "DUP" dupSwMod
    ["goodswitch"] -> do probeBad "GOOD" goodSwMod; probeEmit
    _ -> failWith "usage: low|lowexec|badswitch|goodswitch"'''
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
class W272LlvmInt64SwitchTriad(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        cls.prod, cls.low = _bins(); cls.work = Path(tempfile.mkdtemp(prefix="w272-s10a-"))
        (cls.work / "Sample.hs").write_text(SAMPLE_HS); mstg = cls.work / "mstg-out"; mstg.mkdir()
        lib = str(Path(_ghc()).parent.parent / "lib")
        p = _run([str(cls.prod), str(cls.work / "Sample.hs"), "--target", "llvm-phaseB", "--mstg-out", str(mstg), "-no-link", "--no-dmstg-lint", "--ghc-libdir", lib, "-O2"], 300)
        assert p.returncode == 0, p.stdout.decode()[-2000:]
        cls.mstg = next(mstg.glob("*.mstg")); cls.bc = cls.work / "sample.bc"
        p = _run([str(cls.low), "low", str(cls.mstg), str(cls.bc)], 300); assert p.returncode == 0, p.stdout.decode()[-2000:]
    def test_regression_switch_and_wide_refusals(self):
        self.assertTrue(self.bc.read_bytes().startswith(b"BC\xc0\xde"))
        dis = _run([_tool("llvm-dis"), str(self.bc), "-o", "-"], 120); self.assertEqual(dis.returncode, 0, dis.stdout.decode()[-2000:])
        ir = dis.stdout.decode()
        for needle in ("switch i64", "and i64", "xor i64", "or i64", "shl i64", "lshr i64", "ashr i64", "icmp eq i64", "icmp ult i64", "icmp sgt i64"): self.assertIn(needle, ir)
        p = _run([str(self.low), "badswitch"], 120).stdout.decode()
        self.assertIn("DUP-REFUSED", p); self.assertIn("duplicate switch case value", p)
    def test_positive_verify_clang_exec_parity(self):
        for argv in ([_tool("opt"), "-passes=verify", "-disable-output"], [_tool("llvm-bcanalyzer")]):
            p = _run(argv + [str(self.bc)], 180); self.assertEqual(p.returncode, 0, f"{argv}:\n{p.stdout.decode()[-2000:]}")
        bc2 = self.work / "sample2.bc"; self.assertEqual(_run([str(self.low), "low", str(self.mstg), str(bc2)], 300).returncode, 0)
        self.assertEqual(bc2.read_bytes(), self.bc.read_bytes(), "bitcode emission not deterministic")
        p = _run([str(self.low), "goodswitch"], 120).stdout.decode()
        for needle in ("GOOD-ACCEPTED", "SWGOOD-OK", "Just (WBinop BAnd)", "Just (WBinop BXor)", "Just WNot", "SWFLOAT-REFUSED", "SWRANGE-REFUSED", "SWDUP-REFUSED", "WIDEAND-OK"): self.assertIn(needle, p)
        g = _ghc(); nat = self.work / "native"; p = _run([g, "-O2", "-main-is", "Sample", "-o", str(nat), str(self.work / "Sample.hs"), "-outputdir", str(self.work / "ghc-obj")], 300)
        self.assertEqual(p.returncode, 0, p.stdout.decode()[-2000:])
        native = _run([str(nat)], 60); self.assertEqual(native.returncode, 0); self.assertEqual(native.stdout, b"97\n4611686018427387895\n5\n11\n13\n23\n29\n12\n13\n")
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
