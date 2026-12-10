# SPDX-License-Identifier: Apache-2.0  # Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Goal 0037 w274-s10b triad: LLVM closure nursery allocation + heap-overflow slow path.
Regression: closure/constructor/thunk heap objects must bump-allocate in the
shared mstg.hp/mstg.hp_lim nursery (alwaysinline mstg.alloc) and, on nursery
exhaustion, heap-overflow call out to the noinline mstg.allocSlow refiller
(locked fresh-slab install / large-object calloc) instead of corrupting the
slab, returning null, or trapping. Programs allocating >8MiB of live cells
must run to the native-GHC result through that slow path.
Positive (+): .hs -> .bc carries the nursery fast path + allocSlow callout,
passes opt -passes=verify and llvm-bcanalyzer, clang -Wall -Werror links and
runs; stdout matches native GHC byte-for-byte; emission is deterministic.
Negative (-): truncated/garbage .bc fails opt/llvm-bcanalyzer/clang, and a
truncated .mstg fails lowering -- all fail closed, no partial output run.
"""
from __future__ import annotations
import glob, os, shutil, subprocess, tempfile, unittest
from pathlib import Path
ROOT = Path(__file__).resolve().parents[2]; CACHE = ROOT / ".build" / "w274-s10b"
SAMPLE_HS = '''module Sample (main) where
{-# NOINLINE buildList #-}
buildList :: Int -> [Int]
buildList 0 = []
buildList n = n : buildList (n - 1)
{-# NOINLINE spineSum #-}
spineSum :: [Int] -> Int -> Int
spineSum [] acc = acc
spineSum (x : xs) acc = spineSum xs (acc + x)
{-# NOINLINE pairSum #-}
pairSum :: Int -> Int -> Int
pairSum 0 acc = acc
pairSum n acc = pairSum (n - 1) (acc + case (n, n * 2) of (a, b) -> a + b)
main :: IO ()
main = do print (spineSum (buildList 400000) 0); print (pairSum 200000 0)'''
EXPECTED = b"80000200000\n60000300000\n"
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
SHIM_ARGC = 'extern int hs_entry(int, char **);\nint main(int argc, char **argv) { return hs_entry(argc, argv); }\n'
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
    prod = _build("stg-to-mstg", [g, "--make", "-O0", "-Wall", "-Werror", "-threaded", "-rtsopts", "-package", "ghc", "-package", "ghc-boot", "-package", "base", "-package", "bytestring", "-package", "containers", "-package", "directory", "-package", "filepath", "-inative-hs/mstg", "-inative-hs/jstg", "-ifrontend/src", "-main-is", "Main", str(ROOT / "native-hs/mstg/StgToMstgDriver.hs")] + ld)
    low = _build("low", [g, "--make", "-O0", "-Wall", "-Werror", "-threaded", "-rtsopts", "-inative-hs/llvm", "-inative-hs/mstg", "-inative-hs/jstg", "-inative-hs/codegen", "-main-is", "Main", str(src)] + ld)
    return prod, low
class W274LlvmClosureGcTriad(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        cls.prod, cls.low = _bins(); cls.work = Path(tempfile.mkdtemp(prefix="w274-s10b-")); (cls.work / "Sample.hs").write_text(SAMPLE_HS); mstg = cls.work / "mstg-out"; mstg.mkdir()
        lib = str(Path(_ghc()).parent.parent / "lib"); p = _run([str(cls.prod), str(cls.work / "Sample.hs"), "--target", "llvm-phaseB", "--mstg-out", str(mstg), "-no-link", "--no-dmstg-lint", "--ghc-libdir", lib, "-O2"], 300)
        assert p.returncode == 0, p.stdout.decode()[-2000:]; cls.mstg = next(mstg.glob("*.mstg")); cls.bc = cls.work / "sample.bc"; p = _run([str(cls.low), "low", str(cls.mstg), str(cls.bc)], 300); assert p.returncode == 0, p.stdout.decode()[-2000:]
    def test_regression_nursery_and_overflow_callout_in_ir(self):
        self.assertTrue(self.bc.read_bytes().startswith(b"BC\xc0\xde")); dis = _run([_tool("llvm-dis"), str(self.bc), "-o", "-"], 120); self.assertEqual(dis.returncode, 0, dis.stdout.decode()[-2000:])
        ir = dis.stdout.decode()
        for needle in ("@mstg.hp =", "@mstg.hp_lim =", "define internal fastcc noalias ptr @mstg.alloc(", "define internal fastcc noalias ptr @mstg.allocSlow(", "call fastcc ptr @mstg.allocSlow(", "call fastcc noalias ptr @mstg.alloc("): self.assertIn(needle, ir)
        alloc_def = ir[ir.index("define internal fastcc noalias ptr @mstg.alloc("):]; alloc_def = alloc_def[:alloc_def.index("\ndefine ") if "\ndefine " in alloc_def else len(alloc_def)]
        slow_def = ir[ir.index("define internal fastcc noalias ptr @mstg.allocSlow("):]; slow_def = slow_def[:slow_def.index("\ndefine ") if "\ndefine " in slow_def else len(slow_def)]
        self.assertIn("; Function Attrs: alwaysinline\ndefine internal fastcc noalias ptr @mstg.alloc(", ir); self.assertNotIn("@malloc", alloc_def)
        self.assertIn("; Function Attrs: noinline\ndefine internal fastcc noalias ptr @mstg.allocSlow(", ir); self.assertIn("@calloc", slow_def); self.assertIn("@mstg.slowLock", slow_def)
        bc2 = self.work / "sample2.bc"; self.assertEqual(_run([str(self.low), "low", str(self.mstg), str(bc2)], 300).returncode, 0)
        self.assertEqual(bc2.read_bytes(), self.bc.read_bytes(), "bitcode emission not deterministic")
    def test_positive_verify_bcanalyzer_clang_exec_parity(self):
        for argv in ([_tool("opt"), "-passes=verify", "-disable-output"], [_tool("llvm-bcanalyzer")]):
            p = _run(argv + [str(self.bc)], 180); self.assertEqual(p.returncode, 0, f"{argv}:\n{p.stdout.decode()[-2000:]}")
        g = _ghc(); nat = self.work / "native"; iconvs = sorted(glob.glob("/nix/store/*-libiconv-*/lib")); ld = ["-optl-L" + iconvs[0]] if iconvs else []
        p = _run([g, "-O2", "-main-is", "Sample", "-o", str(nat), str(self.work / "Sample.hs"), "-outputdir", str(self.work / "ghc-obj")] + ld, 300)
        self.assertEqual(p.returncode, 0, p.stdout.decode()[-2000:]); native = _run([str(nat)], 60); self.assertEqual(native.returncode, 0); self.assertEqual(native.stdout, EXPECTED)
        exec_bc = self.work / "exec.bc"; self.assertEqual(_run([str(self.low), "lowexec", str(self.mstg), str(exec_bc)], 300).returncode, 0); p = _run([_tool("opt"), "-passes=verify", "-disable-output", str(exec_bc)], 180); self.assertEqual(p.returncode, 0, p.stdout.decode()[-2000:])
        (self.work / "shim.c").write_text(SHIM_ARGC); clang = shutil.which("clang") or self.skipTest("no clang")
        # -Wno-error=override-module: the canonical module triple is versionless
        # (arm64-apple-macosx) while clang always appends an SDK version, so the
        # known triple override warns on every clang .bc link (w273 used -w).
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
