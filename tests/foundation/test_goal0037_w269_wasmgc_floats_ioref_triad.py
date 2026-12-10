#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Goal 0037 w269-08: WasmGC Float/Double, heap Strings, IORef.
Regression: boxed Double/Float Num and Show, dynamic [Char]
(map/append/show) and IORef/MutVar operations refused before
(Num dictionary, Show dictionary, unknown show/map/IORef/bind).
Positive: .hs -> StgToMstg -> MstgToWasmGc -> .wasm verifies and
wasmtime -W gc output matches the pinned native oracle. Negative:
truncated/mutated binaries and print True fail closed. Each float
print is its own program: several prints in one main float several
same-named main_sat tops that the shared driver link refuses
(pre-existing pipeline limit, outside this slice)."""
from __future__ import annotations
import shutil, subprocess, sys, tempfile, unittest
from pathlib import Path
sys.path.insert(0, str(Path(__file__).resolve().parent))
from _jvm_test_cache import find_banned_git_log_s
ROOT = Path(__file__).resolve().parents[2]; BUILD = ROOT / ".build/w269-08"
BIN = BUILD / "bin/ghc-stg-multitarget"; OBJ = BUILD / "obj"; WASMGC = ROOT / "native-hs/wasmgc"
VMOD = ["MstgToWasmGc.hs", "WasmGcHeapLowering.hs", "WasmGcVerifier.hs", "WasmGcBinaryWriter.hs"]
P1 = "module T where\nmain :: IO ()\nmain = print ((1.5 :: Double) + 2.25)\n"
P1F = "module T where\nmain :: IO ()\nmain = print ((1.5 :: Float) * 2.5)\n"
P1M = "module T where\nmain :: IO ()\nmain = print ((2.0 :: Double) * 3.0 - 1.5)\n"
P2 = """module T where
import Data.Char (toUpper)
main :: IO ()
main = putStrLn ((map toUpper "abc") ++ show (42 :: Int))
"""
P3 = """module T where
import Data.IORef
{-# NOINLINE showIt #-}
showIt :: Int -> IO ()
showIt v = print v
{-# NOINLINE afterWrite #-}
afterWrite :: IORef Int -> IO ()
afterWrite r = writeIORef r 42 >> readIORef r >>= showIt
main :: IO ()
main = newIORef (40 :: Int) >>= afterWrite
"""
P4 = "module T where\nmain :: IO ()\nmain = print True\n"
VHARNESS = """module Main where
import qualified Data.ByteString as BS
import System.Environment (getArgs); import System.Exit (exitFailure)
import WasmGcVerifier (verifyWasmGcBytes)
main :: IO ()
main = do (path:_) <- getArgs; bs <- BS.readFile path; case verifyWasmGcBytes bs of { Right _ -> putStrLn "VERIFY-OK"; Left err -> putStrLn err >> exitFailure }
"""
def run(cmd, timeout=900):
    return subprocess.run(cmd, capture_output=True, text=True, timeout=timeout)
def pinned_ghc():
    cands = [Path(shutil.os.environ["PINNED_GHC"])] if "PINNED_GHC" in shutil.os.environ else []
    cands += sorted(Path("/nix/store").glob("*ghc-jvm-native-oracle-9.14/bin/ghc"))
    if shutil.which("ghc"): cands.append(Path(shutil.which("ghc")))
    for cand in cands:
        if cand.is_file() and "9.14" in run([str(cand), "--version"], 60).stdout: return str(cand)
    raise AssertionError("pinned GHC 9.14 not found")
def wasmtime():
    if shutil.which("wasmtime"): return shutil.which("wasmtime")
    for cand in sorted(Path("/nix/store").glob("*wasmtime*/bin/wasmtime")): return str(cand)
    raise AssertionError("wasmtime not found")
def build_driver(ghc):
    BIN.parent.mkdir(parents=True, exist_ok=True); OBJ.mkdir(parents=True, exist_ok=True)
    srcs = [ROOT / "native-hs/mstg/StgMultiTargetDriver.hs"] + [WASMGC / m for m in VMOD]
    if BIN.is_file() and BIN.stat().st_mtime >= max(p.stat().st_mtime for p in srcs): return
    incs = [ROOT / f"native-hs/{d}" for d in ("mstg", "clr", "codegen", "jstg", "llvm", "wasmgc")]
    pkgs = ["ghc", "ghc-boot", "base", "bytestring", "containers", "directory", "filepath", "process", "unix", "array"]
    r = run([ghc, "--make", "-O0", "-Wall", "-Werror", "-Wcompat", "-Wincomplete-uni-patterns", "-Wincomplete-record-updates", "-j4", "-threaded", "-rtsopts"]
            + [x for p in pkgs for x in ("-package", p)] + [f"-i{d}" for d in incs]
            + ["-main-is", "Main", str(srcs[0]), "-outputdir", str(OBJ), "-o", str(BIN)], timeout=1800)
    assert r.returncode == 0, (r.stdout + r.stderr)[-3000:]
def build_verifier(ghc):
    out = BUILD / "verify-harness"; obj = BUILD / "vobj"; src = BUILD / "vsrc"
    obj.mkdir(parents=True, exist_ok=True); src.mkdir(parents=True, exist_ok=True)
    (src / "VerifyMain.hs").write_text(VHARNESS, encoding="utf-8")
    if out.is_file() and out.stat().st_mtime >= max((src / "VerifyMain.hs").stat().st_mtime, *[(WASMGC / m).stat().st_mtime for m in VMOD]): return out
    r = run([ghc, "--make", "-O0", "-Wall", "-Werror", "-threaded", "-package", "base",
             "-package", "bytestring", "-package", "containers", "-i" + str(WASMGC),
             "-main-is", "Main", str(src / "VerifyMain.hs"), "-outputdir", str(obj), "-o", str(out)], timeout=900)
    assert r.returncode == 0, (r.stdout + r.stderr)[-3000:]
    return out
FEATS = ["-W", "gc=y,function-references=y,tail-call=y"]
def drive_run(ghc, wm, tmp, name, src):
    d = tmp / name; d.mkdir(parents=True, exist_ok=True); (d / "T.hs").write_text(src, encoding="utf-8")
    libdir = run([ghc, "--print-libdir"], 60).stdout.strip(); wasm = d / "prog.wasm"
    drive = run([str(BIN), "--ghc-libdir", libdir, "--target=wasm-gc", "--entry", "main", "--no-dmstg-lint", "-o", str(wasm), "-no-link", str(d / "T.hs")], timeout=600)
    out = {"drive": drive, "wasm": wasm, "dir": d}
    if drive.returncode == 0:
        nb = run([ghc, "-O0", "-main-is", "T", str(d / "T.hs"), "-o", str(d / "native")], timeout=600)
        out["native"] = run([str(d / "native")], 120) if nb.returncode == 0 else nb
        comp = run([wm, "compile", *FEATS, "-o", str(d / "prog.cwasm"), str(wasm)], timeout=300)
        out["compile"] = comp
        out["wasmtime"] = run([wm, "run", *FEATS, "--invoke", "main", str(wasm)], timeout=120) if comp.returncode == 0 else comp
    return out
def mutate_bounds(data):
    for i in range(len(data) - 2):
        if data[i] == 0xFB and data[i + 1] == 0x00 and data[i + 2] < 0x80 and data[i + 2] != 0x7E:
            mut = bytearray(data); mut[i + 2] = 0x7E; return bytes(mut)
    raise AssertionError("no single-byte struct.new operand found")
class W26908WasmGcFloatsIorefTriad(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        cls.ghc = pinned_ghc(); cls.wm = wasmtime(); build_driver(cls.ghc); cls.verify = build_verifier(cls.ghc)
        cls.tmp = Path(tempfile.mkdtemp(prefix="w269-08-"))
        cls.p1 = drive_run(cls.ghc, cls.wm, cls.tmp, "p1", P1); cls.p1f = drive_run(cls.ghc, cls.wm, cls.tmp, "p1f", P1F); cls.p1m = drive_run(cls.ghc, cls.wm, cls.tmp, "p1m", P1M)
        cls.p2 = drive_run(cls.ghc, cls.wm, cls.tmp, "p2", P2)
        cls.p3 = drive_run(cls.ghc, cls.wm, cls.tmp, "p3", P3)
        cls.p4 = drive_run(cls.ghc, cls.wm, cls.tmp, "p4", P4)
    def test_regression_real_hs_compiles(self):
        for p in (self.p1, self.p1f, self.p1m, self.p2, self.p3):
            self.assertEqual(p["drive"].returncode, 0, (p["drive"].stdout + p["drive"].stderr)[-2000:])
            self.assertEqual(p["wasm"].read_bytes()[:4], b"\x00asm")
        src = (WASMGC / "MstgToWasmGc.hs").read_text(encoding="utf-8")
        for needle in ("cmpDtosCode", "cmpAppend", "cmpMap", "spineLoopCode", "cmpShow", "cmpBindIO", "cmpNewIORef", "cmpReadIORef", "cmpWriteIORef", "cmpNumIntOp", "cmpPrintInt", "LCDeferred", "Note [Deferred effect thunks in WasmGC]", "Note [Boxed Float Num operators in WasmGC]", "Note [Decimal rendering in WasmGC]", "Note [Heap strings in WasmGC]", "Note [IORef in WasmGC]"):
            self.assertIn(needle, src)
        self.assertEqual(find_banned_git_log_s([Path(__file__)]), [])
    def test_positive_verify_wasmtime_matches_native(self):
        self.assertEqual(self.p1["native"].stdout, "3.75\n"); self.assertEqual(self.p1f["native"].stdout, "3.75\n"); self.assertEqual(self.p1m["native"].stdout, "4.5\n")
        self.assertEqual(self.p2["native"].stdout, "ABC42\n")
        self.assertEqual(self.p3["native"].stdout, "42\n")
        for p in (self.p1, self.p1f, self.p1m, self.p2, self.p3):
            v = run([str(self.verify), str(p["wasm"])], 120)
            self.assertEqual((v.returncode, v.stdout.strip()), (0, "VERIFY-OK"), v.stdout + v.stderr)
            self.assertEqual(p["compile"].returncode, 0, (p["compile"].stdout + p["compile"].stderr)[-1500:])
            self.assertEqual((p["wasmtime"].returncode, p["wasmtime"].stdout), (0, p["native"].stdout + "0\n"), p["wasmtime"].stderr[-1000:])
    def test_negative_fail_closed(self):
        good = self.p1["wasm"].read_bytes()
        trunc = self.tmp / "trunc.wasm"; trunc.write_bytes(good[: len(good) // 2])
        v = run([str(self.verify), str(trunc)], 120); self.assertNotEqual(v.returncode, 0)
        mut = self.tmp / "mut.wasm"; mut.write_bytes(mutate_bounds(good)); self.assertNotEqual(mut.read_bytes(), good)
        v = run([str(self.verify), str(mut)], 120); self.assertNotEqual(v.returncode, 0)
        self.assertIn("out of range", v.stdout + v.stderr)
        self.assertNotEqual(self.p4["drive"].returncode, 0)
        self.assertIn("Int Show dictionary", self.p4["drive"].stdout + self.p4["drive"].stderr)
if __name__ == "__main__":
    unittest.main()
