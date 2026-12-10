#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Goal 0037 w272-s6a: WasmGC Int64#/Word64# arith/div/bitwise/shifts.
Regression: uncheckedIShiftL64#/uncheckedIShiftRA64#/
uncheckedIShiftRL64#/uncheckedShiftL64#/uncheckedShiftRL64#/
bitReverse64# refused as unsupported primops before this slice.
Positive: real .hs -> StgToMstg -> MstgToWasmGc -> .wasm ;
wasmtime compile ok and wasmtime run output matches the native
oracle. Programs use prim-pattern helpers (generic Int64/Word64
Num/fromIntegral/fromInteger dictionary globals are unknown
functions in this lane, a pre-existing limit outside this slice).
Negative: Int64 quot by zero traps in wasm (native primop div-by-zero
is undefined and yields 0 here),
truncated .wasm rejected by wasmtime compile, and pdep64# (BMI2,
documented gap) refused by the driver. Each program prints once:
several prints in one main trip a pre-existing driver link limit."""
from __future__ import annotations
import os, shutil, subprocess, sys, tempfile, unittest
from pathlib import Path
sys.path.insert(0, str(Path(__file__).resolve().parent))
from _jvm_test_cache import find_banned_git_log_s
ROOT = Path(__file__).resolve().parents[2]; BUILD = ROOT / ".build/w272-s6a"
if Path("/usr/bin/clang").is_file(): os.environ["PATH"] = "/usr/bin:/bin:" + os.environ.get("PATH", "")
BIN = BUILD / "bin/ghc-stg-multitarget"; OBJ = BUILD / "obj"; WASMGC = ROOT / "native-hs/wasmgc"
VMOD = ["MstgToWasmGc.hs", "WasmGcHeapLowering.hs", "WasmGcVerifier.hs", "WasmGcBinaryWriter.hs"]
PRE = """{-# LANGUAGE MagicHash #-}
module T where
import GHC.Prim
import GHC.Internal.Int (Int64(..), Int(..))
import GHC.Internal.Word (Word64(..))
i64 (I# x) = I64# (intToInt64# x); u2i (I64# x) = I# (int64ToInt# x)
w64 (I# x) = W64# (int64ToWord64# (intToInt64# x)); w2u (W64# x) = I# (word2Int# (word64ToWord# x))
addI (I64# a) (I64# b) = I64# (plusInt64# a b); subI (I64# a) (I64# b) = I64# (subInt64# a b)
mulI (I64# a) (I64# b) = I64# (timesInt64# a b); quotI (I64# a) (I64# b) = I64# (quotInt64# a b)
remI (I64# a) (I64# b) = I64# (remInt64# a b); negI (I64# a) = I64# (negateInt64# a)
andI (I64# a) (I64# b) = I64# (word64ToInt64# (and64# (int64ToWord64# a) (int64ToWord64# b)))
orI (I64# a) (I64# b) = I64# (word64ToInt64# (or64# (int64ToWord64# a) (int64ToWord64# b)))
xorI (I64# a) (I64# b) = I64# (word64ToInt64# (xor64# (int64ToWord64# a) (int64ToWord64# b)))
notI (I64# a) = I64# (word64ToInt64# (not64# (int64ToWord64# a)))
shlI (I64# a) (I# n) = I64# (uncheckedIShiftL64# a n); shrIA (I64# a) (I# n) = I64# (uncheckedIShiftRA64# a n)
shrIL (I64# a) (I# n) = I64# (uncheckedIShiftRL64# a n)
addW (W64# a) (W64# b) = W64# (plusWord64# a b); subW (W64# a) (W64# b) = W64# (subWord64# a b)
mulW (W64# a) (W64# b) = W64# (timesWord64# a b); quotW (W64# a) (W64# b) = W64# (quotWord64# a b)
remW (W64# a) (W64# b) = W64# (remWord64# a b); andW (W64# a) (W64# b) = W64# (and64# a b)
orW (W64# a) (W64# b) = W64# (or64# a b); xorW (W64# a) (W64# b) = W64# (xor64# a b)
notW (W64# a) = W64# (not64# a); shlW (W64# a) (I# n) = W64# (uncheckedShiftL64# a n)
shrW (W64# a) (I# n) = W64# (uncheckedShiftRL64# a n); revW (W64# x) = W64# (bitReverse64# x)
depW (W64# a) (W64# b) = W64# (pdep64# a b)
ngI (I64# a) = I64# (subInt64# (intToInt64# 0#) a); ngW (W64# a) = W64# (subWord64# (int64ToWord64# (intToInt64# 0#)) a)
"""
P1 = PRE + """main :: IO ()
main = print (u2i (addI (i64 100) (i64 7)) + u2i (subI (i64 100) (i64 7)) + u2i (mulI (i64 100) (i64 7)) + u2i (quotI (i64 100) (i64 7)) + u2i (remI (i64 100) (i64 7)) + u2i (negI (i64 100)) + u2i (andI (i64 100) (i64 7)) + u2i (orI (i64 100) (i64 7)) + u2i (xorI (i64 100) (i64 7)) + u2i (notI (i64 100)) + u2i (quotI (ngI (i64 100)) (i64 7)) + u2i (remI (ngI (i64 100)) (i64 7)))
"""
P2 = PRE + """main :: IO ()
main = print (w2u (addW (w64 100) (w64 7)) + w2u (subW (w64 100) (w64 7)) + w2u (mulW (w64 100) (w64 7)) + w2u (quotW (w64 100) (w64 7)) + w2u (remW (w64 100) (w64 7)) + w2u (andW (w64 100) (w64 7)) + w2u (orW (w64 100) (w64 7)) + w2u (xorW (w64 100) (w64 7)) + w2u (notW (w64 100)) + w2u (quotW (ngW (w64 1)) (w64 3)) + w2u (remW (ngW (w64 1)) (w64 7)))
"""
P3 = PRE + """main :: IO ()
main = print (u2i (shlI (i64 3) 4) + u2i (shlI (i64 1) 40) + u2i (shrIA (i64 100) 2) + u2i (shrIA (ngI (i64 100)) 2) + u2i (shrIL (ngI (i64 8)) 2) + u2i (shrIA (ngI (i64 1)) 63) + u2i (shlI (i64 5) 0))
"""
P4 = PRE + """main :: IO ()
main = print (w2u (shlW (w64 3) 4) + w2u (shlW (w64 1) 40) + w2u (shrW (w64 800) 3) + w2u (shrW (ngW (w64 1)) 60) + w2u (shlW (w64 5) 0))
"""
P5 = PRE + """main :: IO ()
main = print (w2u (revW (w64 3)) + w2u (revW (ngW (w64 1))) + w2u (revW (w64 256)))
"""
P6 = PRE + """main :: IO ()
main = print (u2i (quotI (i64 100) (i64 0)))
"""
P7 = PRE + """main :: IO ()
main = print (w2u (depW (w64 7) (w64 3)))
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
    incs = [p for p in sorted((ROOT / "native-hs").iterdir()) if p.is_dir()]
    pkgs = ["ghc", "ghc-boot", "base", "bytestring", "containers", "directory", "filepath", "process", "unix", "array"]
    r = run([ghc, "--make", "-O0", "-Wall", "-Werror", "-Wcompat", "-Wincomplete-uni-patterns", "-Wincomplete-record-updates", "-j2", "-threaded", "-rtsopts"]
            + [x for p in pkgs for x in ("-package", p)] + [f"-i{d}" for d in incs]
            + ["-main-is", "Main", str(srcs[0]), "-outputdir", str(OBJ), "-o", str(BIN)], timeout=1800)
    assert r.returncode == 0, (r.stdout + r.stderr)[-3000:]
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
class W272S6aWasmGcInt64BitopsTriad(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        cls.ghc = pinned_ghc(); cls.wm = wasmtime(); build_driver(cls.ghc)
        cls.tmp = Path(tempfile.mkdtemp(prefix="w272-s6a-"))
        cls.progs = {n: drive_run(cls.ghc, cls.wm, cls.tmp, n, s) for n, s in
                     [("p1", P1), ("p2", P2), ("p3", P3), ("p4", P4), ("p5", P5), ("p6", P6), ("p7", P7)]}
    def test_regression_shift_and_bitreverse_primops(self):
        src = (WASMGC / "MstgToWasmGc.hs").read_text(encoding="utf-8")
        for needle in ("uncheckedIShiftL64#", "uncheckedIShiftRA64#", "uncheckedIShiftRL64#", "uncheckedShiftL64#", "uncheckedShiftRL64#", "bitReverse64#", "bitReverse64", "Note [64-bit shifts and bit reverse in WasmGC]"):
            self.assertIn(needle, src)
        for name in ("p3", "p4", "p5"):
            p = self.progs[name]
            self.assertEqual(p["drive"].returncode, 0, (name, p["drive"].stdout + p["drive"].stderr)[-2000:])
            self.assertEqual(p["wasm"].read_bytes()[:4], b"\x00asm")
        self.assertEqual(find_banned_git_log_s([Path(__file__)]), [])
    def test_positive_wasmtime_matches_native(self):
        for name in ("p1", "p2", "p3", "p4", "p5"):
            p = self.progs[name]
            self.assertEqual(p["drive"].returncode, 0, (name, p["drive"].stdout + p["drive"].stderr)[-2000:])
            self.assertEqual((p["native"].returncode, p["native"].stdout), (0, p["native"].stdout))
            self.assertEqual(p["compile"].returncode, 0, (name, p["compile"].stdout + p["compile"].stderr)[-1500:])
            self.assertEqual((p["wasmtime"].returncode, p["wasmtime"].stdout), (0, p["native"].stdout + "0\n"), (name, p["wasmtime"].stderr[-1000:]))
    def test_negative_fail_closed(self):
        p6 = self.progs["p6"]
        self.assertEqual(p6["drive"].returncode, 0, (p6["drive"].stdout + p6["drive"].stderr)[-2000:])
        self.assertEqual(p6["compile"].returncode, 0, (p6["compile"].stdout + p6["compile"].stderr)[-1500:])
        self.assertNotEqual(p6["wasmtime"].returncode, 0)
        self.assertEqual((p6["native"].returncode, p6["native"].stdout), (0, "0\n"))  # native primop div0 undefined (0 here); wasm traps
        good = self.progs["p1"]["wasm"].read_bytes()
        trunc = self.tmp / "trunc.wasm"; trunc.write_bytes(good[: len(good) // 2])
        comp = run([self.wm, "compile", *FEATS, "-o", str(self.tmp / "trunc.cwasm"), str(trunc)], timeout=300)
        self.assertNotEqual(comp.returncode, 0)
        p7 = self.progs["p7"]
        self.assertNotEqual(p7["drive"].returncode, 0)
        self.assertIn("pdep64#", p7["drive"].stdout + p7["drive"].stderr)
if __name__ == "__main__":
    unittest.main()
