# SPDX-License-Identifier: Apache-2.0  # Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Goal 0037 w274-s10e triad: LLVM bitcode, mutual recursion + floats + arrays.
Regression: printing a Double via print/show refused at lowering with
"sshowSignedFloat needs an Int# precedence": show's minExpt precedence reaches
sshowDoubleObj as the floated lifted I# 0 CAF, not a bare Int#. Pre-fix every
program printing a Double failed to lower (no .bc at all). The fix forces a
boxed-Int precedence and reads its payload word, like a boxed Double.
Positive (+): .hs -> .bc with mutual tailcc musttail calls ($wev/$wod,
$wsumE/$wsumO), fadd/fmul/fneg/fdiv float+double ops and Int/Double array
lanes; passes opt -passes=verify and llvm-bcanalyzer, clang -Wall -Werror
links and runs; stdout matches native GHC byte-for-byte; deterministic.
Negative (-): truncated/garbage .bc fails opt/bcanalyzer/clang, truncated
.mstg fails lowering -- all fail closed, no partial output run.
"""
from __future__ import annotations
import glob, os, shutil, subprocess, sys, tempfile, unittest
from pathlib import Path
sys.path.insert(0, str(Path(__file__).resolve().parent))
from _jvm_test_cache import cached_javac, find_banned_git_log_s
ROOT = Path(__file__).resolve().parents[2]; CACHE = ROOT / ".build" / "w274-s10e"
SAMPLE_HS = '''{-# LANGUAGE MagicHash, UnboxedTuples #-}
module Sample (main, ev, od, sumE, sumO, dval, fval, aval, dCompute) where
import GHC.Exts (Int(..), newByteArray#, writeIntArray#, indexIntArray#, writeDoubleArray#, indexDoubleArray#, unsafeFreezeByteArray#, (+#))
import GHC.Prim (double2Int#, float2Int#, int2Double#, int2Float#, (+##), (-##), (*##), (/##), plusFloat#, timesFloat#, negateFloat#)
import GHC.Types (IO(..))
{-# NOINLINE ev #-}
ev :: Int -> Int; ev 0 = 1; ev n = od (n - 1)
{-# NOINLINE od #-}
od :: Int -> Int; od 0 = 0; od n = ev (n - 1)
{-# NOINLINE sumE #-}
sumE :: Int -> Int -> Int; sumE 0 acc = acc; sumE n acc = sumO (n - 1) (acc + n * 2)
{-# NOINLINE sumO #-}
sumO :: Int -> Int -> Int; sumO 0 acc = acc; sumO n acc = sumE (n - 1) (acc + n)
dCompute :: Double -> Double; dCompute x = x * 1.5 + 2.25
df :: Int -> Int; df (I# k) = I# (double2Int# (((int2Double# k +## 2.25##) *## 4.0## -## 1.0##) /## 2.0##))
ff :: Int -> Int; ff (I# k) = I# (float2Int# (plusFloat# (timesFloat# (int2Float# k) 2.5#) (negateFloat# (int2Float# k))))
dval :: Int; dval = df 10
fval :: Int; fval = ff 7
arrIO :: IO Int
arrIO = IO $ \\s -> case newByteArray# 64# s of
  (# s1, mba #) -> case writeIntArray# mba 0# 40# s1 of
    s2 -> case writeIntArray# mba 1# 2# s2 of
      s3 -> case writeDoubleArray# mba 2# 1.5## s3 of
        s4 -> case unsafeFreezeByteArray# mba s4 of
          (# s5, arr #) -> (# s5, I# (indexIntArray# arr 0# +# indexIntArray# arr 1# +# double2Int# (indexDoubleArray# arr 2#)) #)
aval :: IO Int; aval = arrIO
main :: IO ()
main = do print (ev 10); print (od 10); print (sumE 10 0); print (sumO 7 0); print dval; print fval; print (dCompute 10); n <- aval; print n; print (dCompute (fromIntegral n)); print (df n); print (ff n); print (df (sumE 5 0))'''
EXPECTED = b"1\n0\n85\n40\n24\n10\n17.25\n43\n66.75\n90\n64\n52\n"
HARNESS_HS = r'''
module Main (main) where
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
  case stripDeadMetadataBinds [doc] of { [doc'] -> either failWith (\m -> BS.writeFile outp (encodeModule (if ren then renameEntry m else m)) >> putStrLn "BC-WROTE") (lowerDocWith Nothing doc'); _ -> failWith "STRIP-LEFT" }
main :: IO ()
main = do
  args <- getArgs
  case args of
    ["low", i, o] -> low False i o
    ["lowexec", i, o] -> low True i o
    _ -> failWith "usage: low|lowexec"'''
SHIM_C = 'extern int hs_entry(int, char **);\nint main(int argc, char **argv) { return hs_entry(argc, argv); }\n'
_BUILT: dict[str, str] = {}
def _run(a, t=600): return subprocess.run(a, stdout=subprocess.PIPE, stderr=subprocess.STDOUT, timeout=t, cwd=str(ROOT))
def _ghc() -> str:
    for c in [os.environ.get("PINNED_GHC"), "/nix/store/yvg3dxx4hl7dn6r0m4vxzvgdw80zngyi-ghc-jvm-native-oracle-9.14/bin/ghc"] + sorted(glob.glob("/nix/store/*-ghc-jvm-native-oracle-9.14/bin/ghc")) + [shutil.which("ghc")]:
        if c and Path(c).is_file() and "9.14" in _run([c, "--version"], 60).stdout.decode(): return c
    raise unittest.SkipTest("no pinned GHC 9.14")
def _tool(n: str) -> str:
    for d in sorted(glob.glob("/nix/store/*-llvm-21.1.8/bin")):
        if (Path(d) / n).is_file(): return str(Path(d) / n)
    return shutil.which(n) or (_ for _ in ()).throw(unittest.SkipTest(n))
def _build(k: str, argv: list[str]) -> Path:
    if k not in _BUILT:
        obj = CACHE / "obj" if k == "low" else CACHE / "obj" / "prod"; obj.mkdir(parents=True, exist_ok=True); (CACHE / "bin").mkdir(parents=True, exist_ok=True); out = CACHE / "bin" / k; p = _run(argv + ["-outputdir", str(obj), "-o", str(out)])
        assert p.returncode == 0, f"build {k} failed:\n{p.stdout.decode()[-3000:]}"; _BUILT[k] = str(out)
    return Path(_BUILT[k])
def _bins() -> tuple[Path, Path]:
    g = _ghc(); CACHE.mkdir(parents=True, exist_ok=True); src = CACHE / "Harness.hs"; src.write_text(HARNESS_HS)
    iconv = sorted(glob.glob("/nix/store/*-libiconv-*/lib")); ld = ["-optl-L" + iconv[0]] if iconv else []
    prod = _build("stg-to-mstg", [g, "--make", "-O1", "-Wall", "-Werror", "-threaded", "-rtsopts", "-package", "ghc", "-package", "ghc-boot", "-package", "base", "-package", "bytestring", "-package", "containers", "-package", "directory", "-package", "filepath", "-inative-hs/mstg", "-inative-hs/jstg", "-ifrontend/src", "-main-is", "Main", str(ROOT / "native-hs/mstg/StgToMstgDriver.hs")] + ld)
    low = _build("low", [g, "--make", "-O1", "-Wall", "-Werror", "-Wcompat", "-Wincomplete-uni-patterns", "-Wincomplete-record-updates", "-threaded", "-rtsopts", "-inative-hs/llvm", "-inative-hs/mstg", "-inative-hs/jstg", "-inative-hs/codegen", "-main-is", "Main", str(src)] + ld)
    return prod, low
class W274LlvmFibMutualE2eTriad(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        cls.prod, cls.low = _bins(); cls.work = Path(tempfile.mkdtemp(prefix="w274-s10e-")); cls.addClassCleanup(shutil.rmtree, cls.work, ignore_errors=True)
        jp = CACHE / "javaprobe"; jp.mkdir(parents=True, exist_ok=True); (jp / "Probe.java").write_text("public class Probe {}\n"); cached_javac([jp / "Probe.java"])
        (cls.work / "Sample.hs").write_text(SAMPLE_HS); mstg = cls.work / "mstg-out"; mstg.mkdir()
        lib = str(Path(_ghc()).parent.parent / "lib"); p = _run([str(cls.prod), str(cls.work / "Sample.hs"), "--target", "llvm-phaseB", "--mstg-out", str(mstg), "-no-link", "--no-dmstg-lint", "--ghc-libdir", lib, "-O2"], 300)
        assert p.returncode == 0, p.stdout.decode()[-2000:]; cls.mstg = next(mstg.glob("*.mstg")); cls.bc = cls.work / "sample.bc"; p = _run([str(cls.low), "low", str(cls.mstg), str(cls.bc)], 300); assert p.returncode == 0, p.stdout.decode()[-2000:]
    def test_regression_boxed_precedence_and_ir_shapes(self):
        self.assertEqual(find_banned_git_log_s([__file__]), [])
        self.assertTrue(self.bc.read_bytes().startswith(b"BC\xc0\xde")); dis = _run([_tool("llvm-dis"), str(self.bc), "-o", "-"], 120); self.assertEqual(dis.returncode, 0, dis.stdout.decode()[-2000:])
        ir = dis.stdout.decode()
        for needle in ("fadd double", "fmul double", "fdiv double", "fmul float", "fneg float", "fadd float", "store i64 40", "store double 1.500000e+00", '$wsumE', '$wsumO', '$wev', '$wod', "musttail call tailcc"): self.assertIn(needle, ir)
        self.assertIn('musttail call tailcc i64 @"mstg.main.Sample.$wsumE"', ir); self.assertIn('musttail call tailcc i64 @"mstg.main.Sample.$wsumO"', ir)
        bc2 = self.work / "sample2.bc"; self.assertEqual(_run([str(self.low), "low", str(self.mstg), str(bc2)], 300).returncode, 0)
        self.assertEqual(bc2.read_bytes(), self.bc.read_bytes(), "bitcode emission not deterministic")
    def test_positive_verify_clang_exec_parity(self):
        for argv in ([_tool("opt"), "-passes=verify", "-disable-output"], [_tool("llvm-bcanalyzer")]):
            p = _run(argv + [str(self.bc)], 180); self.assertEqual(p.returncode, 0, f"{argv}:\n{p.stdout.decode()[-2000:]}")
        g = _ghc(); nat = self.work / "native"; iconvs = sorted(glob.glob("/nix/store/*-libiconv-*/lib")); ld = ["-optl-L" + iconvs[0]] if iconvs else []
        p = _run([g, "-O2", "-main-is", "Sample", "-o", str(nat), str(self.work / "Sample.hs"), "-outputdir", str(self.work / "ghc-obj")] + ld, 300)
        self.assertEqual(p.returncode, 0, p.stdout.decode()[-2000:]); native = _run([str(nat)], 60); self.assertEqual(native.returncode, 0); self.assertEqual(native.stdout, EXPECTED)
        exec_bc = self.work / "exec.bc"; self.assertEqual(_run([str(self.low), "lowexec", str(self.mstg), str(exec_bc)], 300).returncode, 0); p = _run([_tool("opt"), "-passes=verify", "-disable-output", str(exec_bc)], 180); self.assertEqual(p.returncode, 0, p.stdout.decode()[-2000:])
        (self.work / "shim.c").write_text(SHIM_C); clang = shutil.which("clang") or self.skipTest("no clang")
        # -Wno-error=override-module: canonical triple is versionless vs clang's SDK-versioned default (w274-s10b note).
        p = _run([clang, "-O2", "-Wall", "-Werror", "-Wno-error=override-module", str(exec_bc), str(self.work / "shim.c"), "-o", str(self.work / "target")], 300); self.assertEqual(p.returncode, 0, p.stdout.decode()[-2000:])
        got = _run([str(self.work / "target")], 120); self.assertEqual(got.returncode, 0, got.stdout.decode()[-1000:]); self.assertEqual(got.stdout, native.stdout)
    def test_negative_refusals(self):
        clang = shutil.which("clang") or self.skipTest("no clang")
        bad = self.work / "trunc.bc"; bad.write_bytes(self.bc.read_bytes()[:64])
        self.assertNotEqual(_run([_tool("opt"), "-passes=verify", "-disable-output", str(bad)]).returncode, 0)
        self.assertNotEqual(_run([clang, "-O2", "-Wall", "-Werror", "-c", str(bad), "-o", str(self.work / "x.o")], 120).returncode, 0)
        garb = self.work / "garb.bc"; garb.write_bytes(b"not bitcode at all"); self.assertNotEqual(_run([_tool("llvm-bcanalyzer"), str(garb)]).returncode, 0)
        tm = self.work / "trunc.mstg"; tm.write_bytes(self.mstg.read_bytes()[:80]); self.assertNotEqual(_run([str(self.low), "low", str(tm), str(self.work / "x.bc")], 120).returncode, 0)
if __name__ == "__main__": unittest.main()
