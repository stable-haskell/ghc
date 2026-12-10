# SPDX-License-Identifier: Apache-2.0  # Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Goal 0037 w276-s10a triad: Int64#/Word64# + Float#/Double# arith, tagToEnum#/dataToTag#.
Regression: MstgToLlvm had no tag-primop policy (classifier/emitter) for
tagToEnum#/dataToTag{Small,Large}#; harness probes fail to build pre-fix.
Positive (+): real .hs -> .bc passes llvm-bcanalyzer + opt -passes=verify, clang-links, stdout matches native.
Negative (-): unknown/wrong-arity tag primops refuse; truncated/garbage .bc and bad .mstg fail."""
from __future__ import annotations
import glob, os, shutil, subprocess, tempfile, unittest
from pathlib import Path
ROOT = Path(__file__).resolve().parents[2]; CACHE = ROOT / ".build" / "w276-s10a"
SAMPLE_HS = '''{-# LANGUAGE MagicHash #-}
module Sample (main, tagOf, mkE) where
import GHC.Exts (Int(..), dataToTag#, tagToEnum#)
import GHC.Prim (Int#, Int64#, Word64#, Float#, Double#, plusInt64#, subInt64#, timesInt64#, quotInt64#, remInt64#, negateInt64#, plusWord64#, subWord64#, timesWord64#, quotWord64#, remWord64#, eqInt64#, gtInt64#, ltWord64#, uncheckedIShiftL64#, uncheckedIShiftRA64#, uncheckedShiftL64#, uncheckedShiftRL64#, int64ToInt#, word64ToInt64#, int64ToWord64#, intToInt64#, int2Float#, float2Int#, int2Double#, double2Int#, plusFloat#, minusFloat#, timesFloat#, divideFloat#, negateFloat#, eqFloat#, ltFloat#, (+##), (-##), (*##), (/##), (==##), (/=##), (<##), negateDouble#)
data E = Alpha | Beta | Gamma deriving (Eq, Show)
tagOf :: E -> Int; tagOf x = I# (dataToTag# x)
mkE :: Int -> E; mkE (I# k) = tagToEnum# k
fromE :: E -> Int; fromE Alpha = 10; fromE Beta = 20; fromE Gamma = 30
{-# NOINLINE ic #-}
ic :: Int64# -> Int#; ic k = int64ToInt# (uncheckedIShiftRA64# (plusInt64# (timesInt64# (subInt64# (uncheckedIShiftL64# k 2#) k) (quotInt64# (plusInt64# (intToInt64# 64#) k) (intToInt64# 2#))) (remInt64# (negateInt64# k) (plusInt64# (intToInt64# 6#) (subInt64# k k)))) 1#)
{-# NOINLINE wc #-}
wc :: Word64# -> Int#; wc k = int64ToInt# (word64ToInt64# (uncheckedShiftRL64# (plusWord64# (timesWord64# (subWord64# (uncheckedShiftL64# k 3#) k) (quotWord64# (plusWord64# (int64ToWord64# (intToInt64# 100#)) k) (int64ToWord64# (intToInt64# 4#)))) (remWord64# k (plusWord64# (int64ToWord64# (intToInt64# 5#)) (subWord64# k k)))) 1#))
{-# NOINLINE fc #-}
fc :: Float# -> Int#; fc k = float2Int# (plusFloat# (timesFloat# k 2.5#) (negateFloat# (minusFloat# k 1.0#)))
{-# NOINLINE dc #-}
dc :: Double# -> Int#; dc k = double2Int# (((k +## 2.0##) *## 3.0## -## negateDouble# k) /## 2.0##)
{-# NOINLINE cmp #-}
cmp :: Int64# -> Word64# -> Float# -> Double# -> Int#
cmp a b f d = case eqInt64# a a of 1# -> case gtInt64# a (intToInt64# 0#) of 1# -> case ltWord64# b (uncheckedShiftL64# b 1#) of 1# -> case eqFloat# (divideFloat# f 2.0#) 3.0# of 1# -> case d ==## 8.0## of 1# -> 7#; _ -> 6#; _ -> 5#; _ -> 4#; _ -> 3#; _ -> 1#
main :: IO ()
main = do print (I# (ic (intToInt64# 20#))); print (I# (wc (int64ToWord64# (intToInt64# 9#)))); print (I# (fc (int2Float# 6#))); print (I# (dc (int2Double# 8#))); print (I# (cmp (intToInt64# 5#) (int64ToWord64# (intToInt64# 3#)) (int2Float# 6#) (int2Double# 8#))); print (tagOf Alpha); print (tagOf Gamma); print (fromE (mkE 1)); print (fromE (mkE 2)); print (fromE (mkE (tagOf Beta)))'''
HARNESS_HS = r'''
module Main (main) where
import qualified Data.ByteString as BS
import LlvmBitcodeAst
import LlvmBitcodeWriter (encodeModule)
import MstgBridge (toJstgDoc)
import MstgCodec (thawText)
import MstgToLlvm (floatPrimopByName, lowerTagPrimop, tagPrimopArity, tagPrimopByName, validateTagPrimop, widePrimopByName)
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
probeEmit :: IO ()
probeEmit = do
  putStrLn ("TAG: " ++ show (tagPrimopByName "tagToEnum#") ++ " / " ++ show (tagPrimopByName "dataToTagSmall#") ++ " / " ++ show (tagPrimopByName "bogus#"))
  putStrLn ("TAGARITY: " ++ show (fmap tagPrimopArity (tagPrimopByName "dataToTag#")))
  putStrLn ("WP: " ++ show (widePrimopByName "plusWord64#") ++ " / " ++ show (floatPrimopByName "+##") ++ " / " ++ show (floatPrimopByName "plusFloat#"))
  case lowerTagPrimop "tagToEnum#" (ValArg 0) of { Left e -> putStrLn ("TAGUP-REFUSED: " ++ e); Right i -> putStrLn ("TAGUP-OK: " ++ show i) }
  case lowerTagPrimop "dataToTagLarge#" (ValArg 0) of { Left e -> putStrLn ("TAGDN-REFUSED: " ++ e); Right i -> putStrLn ("TAGDN-OK: " ++ show i) }
  case lowerTagPrimop "bogus#" (ValArg 0) of { Left e -> putStrLn ("TAGBOGUS-REFUSED: " ++ e); Right i -> putStrLn ("TAGBOGUS-ACCEPTED: " ++ show i) }
  case validateTagPrimop "tagToEnum#" 1 of { Left e -> putStrLn ("VALOK-REFUSED: " ++ e); Right () -> putStrLn "VALOK-OK" }
  case validateTagPrimop "dataToTag#" 2 of { Left e -> putStrLn ("VALBAD-REFUSED: " ++ e); Right () -> putStrLn "VALBAD-ACCEPTED" }
  case validateTagPrimop "bogus#" 1 of { Left e -> putStrLn ("VALBOGUS-REFUSED: " ++ e); Right () -> putStrLn "VALBOGUS-ACCEPTED" }
main :: IO ()
main = do
  args <- getArgs
  case args of
    ["low", i, o] -> low False i o
    ["lowexec", i, o] -> low True i o
    ["probe"] -> probeEmit
    _ -> failWith "usage: low|lowexec|probe"'''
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
class W276LlvmInt64FloatTagTriad(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        cls.prod, cls.low = _bins(); cls.work = Path(tempfile.mkdtemp(prefix="w276-s10a-"))
        (cls.work / "Sample.hs").write_text(SAMPLE_HS); mstg = cls.work / "mstg-out"; mstg.mkdir()
        lib = str(Path(_ghc()).parent.parent / "lib")
        p = _run([str(cls.prod), str(cls.work / "Sample.hs"), "--target", "llvm-phaseB", "--mstg-out", str(mstg), "-no-link", "--no-dmstg-lint", "--ghc-libdir", lib, "-O2"], 300)
        assert p.returncode == 0, p.stdout.decode()[-2000:]
        cls.mstg = next(mstg.glob("*.mstg")); cls.bc = cls.work / "sample.bc"
        p = _run([str(cls.low), "low", str(cls.mstg), str(cls.bc)], 300); assert p.returncode == 0, p.stdout.decode()[-2000:]
    def test_regression_tag_policy_and_ir(self):
        self.assertTrue(self.bc.read_bytes().startswith(b"BC\xc0\xde"))
        dis = _run([_tool("llvm-dis"), str(self.bc), "-o", "-"], 120); self.assertEqual(dis.returncode, 0, dis.stdout.decode()[-2000:])
        ir = dis.stdout.decode()
        for needle in ("sdiv i64", "srem i64", "udiv i64", "urem i64", "shl i64", "ashr i64", "lshr i64", "fadd float", "fsub float", "fmul float", "fdiv float", "fneg float", "fadd double", "fneg double", "icmp sgt i64", "icmp ult i64"): self.assertIn(needle, ir)
        p = _run([str(self.low), "probe"], 120).stdout.decode()
        for needle in ("Just TagToEnum", "Just DataToTagSmall", "Nothing", "Just 1", "TAGUP-OK", "TAGDN-OK", "TAGBOGUS-REFUSED", "VALOK-OK", "VALBAD-REFUSED", "VALBOGUS-REFUSED"): self.assertIn(needle, p)
    def test_positive_verify_clang_exec_parity(self):
        for argv in ([_tool("opt"), "-passes=verify", "-disable-output"], [_tool("llvm-bcanalyzer")]):
            p = _run(argv + [str(self.bc)], 180); self.assertEqual(p.returncode, 0, f"{argv}:\n{p.stdout.decode()[-2000:]}")
        bc2 = self.work / "sample2.bc"; self.assertEqual(_run([str(self.low), "low", str(self.mstg), str(bc2)], 300).returncode, 0)
        self.assertEqual(bc2.read_bytes(), self.bc.read_bytes(), "bitcode emission not deterministic")
        g = _ghc(); nat = self.work / "native"; p = _run([g, "-O2", "-main-is", "Sample", "-o", str(nat), str(self.work / "Sample.hs"), "-outputdir", str(self.work / "ghc-obj")], 300)
        self.assertEqual(p.returncode, 0, p.stdout.decode()[-2000:])
        native = _run([str(nat)], 60); self.assertEqual(native.returncode, 0); self.assertEqual(native.stdout, b"1259\n852\n10\n19\n7\n0\n2\n20\n30\n20\n")
        exec_bc = self.work / "exec.bc"; self.assertEqual(_run([str(self.low), "lowexec", str(self.mstg), str(exec_bc)], 300).returncode, 0)
        p = _run([_tool("opt"), "-passes=verify", "-disable-output", str(exec_bc)], 180); self.assertEqual(p.returncode, 0, p.stdout.decode()[-2000:])
        (self.work / "shim.c").write_text(SHIM_C); exe = self.work / "target"
        clang = shutil.which("clang") or self.skipTest("no clang")
        p = _run([clang, "-O0", "-w", str(exec_bc), str(self.work / "shim.c"), "-o", str(exe)], 300)
        self.assertEqual(p.returncode, 0, p.stdout.decode()[-2000:])
        got = _run([str(exe)], 60); self.assertEqual(got.returncode, 0, got.stdout.decode()[-1000:]); self.assertEqual(got.stdout, native.stdout)
    def test_negative_refusals(self):
        bad = self.work / "trunc.bc"; bad.write_bytes(self.bc.read_bytes()[:64]); self.assertNotEqual(_run([_tool("opt"), "-passes=verify", "-disable-output", str(bad)]).returncode, 0)
        garb = self.work / "garb.bc"; garb.write_bytes(b"not bitcode at all"); self.assertNotEqual(_tool_run_garb(garb), 0)
        tm = self.work / "trunc.mstg"; tm.write_bytes(self.mstg.read_bytes()[:80]); self.assertNotEqual(_run([str(self.low), "low", str(tm), str(self.work / "x.bc")], 120).returncode, 0)
def _tool_run_garb(p: Path) -> int: return _run([_tool("llvm-bcanalyzer"), str(p)]).returncode
if __name__ == "__main__": unittest.main()
