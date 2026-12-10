#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Goal 0037 w276-s6b: WasmGC Int64#/Word64# shifts, clz#/ctz#/popCnt#,
Float#/Double# math (sqrt/sin/int2Double#/double2Int#, max/min).
Regression: maxDouble#/minDouble#/maxFloat#/minFloat# refused as
unsupported primops before this slice (the shifts, bit counts,
sqrt/sin and conversions already had primSpec rows, pinned here).
Positive: real .hs -> StgToMstg -> MstgToWasmGc (WasmGcVerifier in
the driver) -> wasmtime compile/run matches the native oracle.
Negative: fmaddDouble# refused (unfused composition would round
twice; documented fail-closed), truncated .wasm rejected by
wasmtime compile. Each program prints once (driver link limit)."""
from __future__ import annotations
import os, shutil, subprocess, sys, tempfile, unittest
from pathlib import Path
sys.path.insert(0, str(Path(__file__).resolve().parent))
from _jvm_test_cache import find_banned_git_log_s
ROOT = Path(__file__).resolve().parents[2]; BUILD = ROOT / ".build/w276-s6b"
if Path("/usr/bin/clang").is_file(): os.environ["PATH"] = "/usr/bin:/bin:" + os.environ.get("PATH", "")
BIN = BUILD / "bin/ghc-stg-multitarget"; OBJ = BUILD / "obj"; WASMGC = ROOT / "native-hs/wasmgc"
VMOD = ["MstgToWasmGc.hs", "WasmGcHeapLowering.hs", "WasmGcVerifier.hs", "WasmGcBinaryWriter.hs"]
PRE = """{-# LANGUAGE MagicHash #-}
module T where
import GHC.Prim
import GHC.Internal.Int (Int64(..), Int(..))
import GHC.Internal.Word (Word64(..), Word(..))
import GHC.Internal.Types (Double(..), Float(..))
i64 (I# x) = I64# (intToInt64# x); u2i (I64# x) = I# (int64ToInt# x)
w64 (I# x) = W64# (int64ToWord64# (intToInt64# x)); w2u (W64# x) = I# (word2Int# (word64ToWord# x))
ngI (I64# a) = I64# (subInt64# (intToInt64# 0#) a); ngW (W64# a) = W64# (subWord64# (int64ToWord64# (intToInt64# 0#)) a)
shlI (I64# a) (I# n) = I64# (uncheckedIShiftL64# a n); shrIA (I64# a) (I# n) = I64# (uncheckedIShiftRA64# a n)
shrIL (I64# a) (I# n) = I64# (uncheckedIShiftRL64# a n)
shlW (W64# a) (I# n) = W64# (uncheckedShiftL64# a n); shrW (W64# a) (I# n) = W64# (uncheckedShiftRL64# a n)
clzW (W64# a) = I# (word2Int# (clz64# a)); ctzW (W64# a) = I# (word2Int# (ctz64# a)); popW (W64# a) = I# (word2Int# (popCnt64# a))
clz0 (W# x) = I# (word2Int# (clz# x)); ctz0 (W# x) = I# (word2Int# (ctz# x)); pop0 (W# x) = I# (word2Int# (popCnt# x))
toD (I# x) = D# (int2Double# x); toF (I# x) = F# (int2Float# x)
d2i (D# x) = I# (double2Int# x); f2i (F# x) = I# (float2Int# x)
sqrD (D# x) = D# (sqrtDouble# x); sinD (D# x) = D# (sinDouble# x)
sqrF (F# x) = F# (sqrtFloat# x); sinF (F# x) = F# (sinFloat# x)
mxD (D# a) (D# b) = D# (maxDouble# a b); mnD (D# a) (D# b) = D# (minDouble# a b)
mxF (F# a) (F# b) = F# (maxFloat# a b); mnF (F# a) (F# b) = F# (minFloat# a b)
scD (D# x) = I# (double2Int# (x *## 1000000.0##)); scF (F# x) = I# (float2Int# (timesFloat# x 1000.0#))
sgnD (D# x) = I# (word2Int# (word64ToWord# (castDoubleToWord64# x)))
nzD = D# (negateDouble# 0.0##); pzD = D# 0.0##; nanD = sqrD (D# (-1.0##))
nan01 (D# x) = I# (x /=## x)
{-# NOINLINE fmD #-}
fmD (D# a) (D# b) (D# c) = D# (fmaddDouble# a b c)
"""
P1 = PRE + """main :: IO ()
main = print (u2i (shlI (i64 3) 4) + u2i (shlI (i64 1) 40) + u2i (shrIA (i64 100) 2) + u2i (shrIA (ngI (i64 100)) 2) + u2i (shrIL (ngI (i64 8)) 2) + u2i (shrIA (ngI (i64 1)) 63) + w2u (shlW (w64 3) 4) + w2u (shrW (w64 800) 3) + clzW (w64 1) + clzW (w64 255) + clzW (w64 0) + ctzW (w64 8) + ctzW (w64 0) + ctzW (shlW (w64 1) 40) + popW (w64 255) + popW (ngW (w64 1)) + popW (w64 0) + clz0 1 + ctz0 8 + pop0 7)
"""
P2 = PRE + """main :: IO ()
main = print (scD (sqrD (toD 2)) + scD (sinD (toD 1)) + scF (sinF (toF 1)) + scF (sqrF (F# 2.25#)) + d2i (mxD (toD 3) (toD 7)) + d2i (mnD (toD 3) (toD 7)) + f2i (mxF (F# 2.5#) (F# 9.5#)) + f2i (mnF (F# 2.5#) (F# 9.5#)) + d2i (toD 8) + f2i (toF 6) + scD (mxD (toD 3) (toD 7)))
"""
P3 = PRE + """main :: IO ()
main = print (sgnD (mxD nzD pzD) + sgnD (mxD pzD nzD) + sgnD (mxD nzD nzD) + sgnD (mnD nzD pzD) + sgnD (mnD pzD nzD) + sgnD (mnD pzD pzD) + nan01 (mxD nanD (toD 5)) + nan01 (mnD (toD 5) nanD) + nan01 (mxD (toD 5) (toD 7)))
"""
P4 = PRE + """main :: IO ()
main = print (d2i (fmD (toD 2) (toD 3) (toD 4)))
"""
def run(cmd, timeout=900):
    return subprocess.run(cmd, capture_output=True, text=True, timeout=timeout)
def pinned_ghc():
    cands = [Path(os.environ["PINNED_GHC"])] if "PINNED_GHC" in os.environ else []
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
class W276S6bWasmGcInt64FloatOpsTriad(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        cls.ghc = pinned_ghc(); cls.wm = wasmtime(); build_driver(cls.ghc)
        cls.tmp = Path(tempfile.mkdtemp(prefix="w276-s6b-"))
        cls.progs = {n: drive_run(cls.ghc, cls.wm, cls.tmp, n, s) for n, s in
                     [("p1", P1), ("p2", P2), ("p3", P3), ("p4", P4)]}
    def test_regression_max_min_primops(self):
        src = (WASMGC / "MstgToWasmGc.hs").read_text(encoding="utf-8")
        for needle in ("maxDouble#", "minDouble#", "maxFloat#", "minFloat#", "maxF", "minF", "Note [Float max/min in WasmGC]", "uncheckedIShiftL64#", "uncheckedShiftRL64#", "clz64#", "ctz64#", "popCnt64#", "sqrtDouble#", "sinDouble#", "int2Double#", "double2Int#"):
            self.assertIn(needle, src)
        for name in ("p1", "p2", "p3"):
            p = self.progs[name]
            self.assertEqual(p["drive"].returncode, 0, (name, p["drive"].stdout + p["drive"].stderr)[-2000:])
            self.assertEqual(p["wasm"].read_bytes()[:4], b"\x00asm")
        self.assertEqual(find_banned_git_log_s([Path(__file__)]), [])
    def test_positive_wasmtime_matches_native(self):
        for name in ("p1", "p2", "p3"):
            p = self.progs[name]
            self.assertEqual(p["drive"].returncode, 0, (name, p["drive"].stdout + p["drive"].stderr)[-2000:])
            self.assertEqual((p["native"].returncode, p["native"].stdout), (0, p["native"].stdout))
            self.assertEqual(p["compile"].returncode, 0, (name, p["compile"].stdout + p["compile"].stderr)[-1500:])
            self.assertEqual((p["wasmtime"].returncode, p["wasmtime"].stdout), (0, p["native"].stdout + "0\n"), (name, p["wasmtime"].stderr[-1000:]))
    def test_negative_fail_closed(self):
        p4 = self.progs["p4"]
        self.assertNotEqual(p4["drive"].returncode, 0)
        self.assertIn("fmaddDouble#", p4["drive"].stdout + p4["drive"].stderr)
        good = self.progs["p1"]["wasm"].read_bytes()
        trunc = self.tmp / "trunc.wasm"; trunc.write_bytes(good[: len(good) // 2])
        comp = run([self.wm, "compile", *FEATS, "-o", str(self.tmp / "trunc.cwasm"), str(trunc)], timeout=300)
        self.assertNotEqual(comp.returncode, 0)
if __name__ == "__main__":
    unittest.main()
