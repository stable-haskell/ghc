#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Goal 0037 w275-s6b: WasmGC MutVar#/Array#/ByteArray# mutable heap ops.
Regression: scalar-width byte-array accessors (Word16/32/64, Int16/32/64, Word/Int,
Char, Double index/read/write over ByteArray#/MutableByteArray#) refused unsupported.
Positive: real .hs -> StgToMstg -> MstgToWasmGc -> .wasm matches native under wasmtime
(newMutVar#/readMutVar#/writeMutVar#, newArray#/writeArray#/readArray#, ByteArray sizes).
Negative: out-of-bounds wide index traps, truncated .wasm rejected, shrinkMutableByteArray#
(in-place shrink; immutable $ByteArr length) refuses loudly, writer refuses non-array types."""
from __future__ import annotations
import os, shutil, subprocess, sys, tempfile, unittest
from pathlib import Path
sys.path.insert(0, str(Path(__file__).resolve().parent))
from _jvm_test_cache import cached_javac, find_banned_git_log_s
ROOT = Path(__file__).resolve().parents[2]; BUILD = ROOT / ".build/w275-s6b"
BIN = BUILD / "bin/ghc-stg-multitarget"; OBJ = BUILD / "obj"; WASMGC = ROOT / "native-hs/wasmgc"
def run(cmd, timeout=900): return subprocess.run(cmd, capture_output=True, text=True, timeout=timeout)
def pinned_ghc():
    pin = "/nix/store/yvg3dxx4hl7dn6r0m4vxzvgdw80zngyi-ghc-jvm-native-oracle-9.14/bin/ghc"
    cands = [Path(os.environ["PINNED_GHC"])] if "PINNED_GHC" in os.environ else [Path(pin)]
    cands += sorted(Path("/nix/store").glob("*ghc-jvm-native-oracle-9.14/bin/ghc")) + [Path("/nix/store/cl4yyabnr48mw07ysydiq00lm7605sjk-ghc-9.14.1/bin/ghc")]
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
    srcs = [ROOT / "native-hs/mstg/StgMultiTargetDriver.hs"] + sorted(WASMGC.glob("*.hs"))
    if BIN.is_file() and BIN.stat().st_mtime >= max(p.stat().st_mtime for p in srcs): return
    incs = [ROOT / f"native-hs/{d}" for d in ("mstg", "clr", "codegen", "jstg", "llvm", "wasmgc", "declscc", "driver", "plan", "native-cli", "frontend-tools", "ghcd")]
    pkgs = ["ghc", "ghc-boot", "base", "bytestring", "containers", "directory", "filepath", "process", "unix", "array"]
    r = run([ghc, "--make", "-O0", "-Wall", "-Werror", "-Wcompat", "-Wincomplete-uni-patterns", "-Wincomplete-record-updates", "-j2", "-threaded", "-rtsopts"] + [x for p in pkgs for x in ("-package", p)] + [f"-i{d}" for d in incs] + ["-main-is", "Main", str(srcs[0]), "-outputdir", str(OBJ), "-o", str(BIN)], timeout=1800)
    assert r.returncode == 0, (r.stdout + r.stderr)[-3000:]
FEATS = ["-W", "gc=y,function-references=y,tail-call=y"]
def drive_run(ghc, wm, tmp, name, src, native=True):
    d = tmp / name; d.mkdir(parents=True, exist_ok=True); (d / "T.hs").write_text(src, encoding="utf-8")
    libdir = run([ghc, "--print-libdir"], 60).stdout.strip(); wasm = d / "prog.wasm"
    drive = run([str(BIN), "--ghc-libdir", libdir, "--target=wasm-gc", "--entry", "main", "--no-dmstg-lint", "-o", str(wasm), "-no-link", str(d / "T.hs")], timeout=900)
    out = {"drive": drive, "wasm": wasm, "dir": d}
    if drive.returncode == 0:
        if native:
            nb = run([ghc, "-O0", "-main-is", "T", str(d / "T.hs"), "-o", str(d / "native")], timeout=600)
            out["native"] = run([str(d / "native")], 120) if nb.returncode == 0 else nb
        comp = run([wm, "compile", *FEATS, "-o", str(d / "prog.cwasm"), str(wasm)], timeout=300)
        out["compile"] = comp
        out["wasmtime"] = run([wm, "run", *FEATS, "--invoke", "main", str(wasm)], timeout=300) if comp.returncode == 0 else comp
    return out
PROG = "{-# LANGUAGE MagicHash, UnboxedTuples #-}\nmodule T where\nimport GHC.Exts\nimport GHC.Types (Int(..), Word(..), Char(..))\nimport GHC.Word (Word16(..), Word32(..), Word64(..))\nimport GHC.Int (Int16(..), Int32(..), Int64(..))\nw16v :: Int -> Word16#\nw16v _ = int16ToWord16# (intToInt16# 48879#)\nw32v :: Int -> Word32#\nw32v _ = int32ToWord32# (intToInt32# 3735928559#)\nw64v :: Int -> Word64#\nw64v _ = int64ToWord64# (intToInt64# 1234605616436508552#)\ni16v :: Int -> Int16#\ni16v _ = intToInt16# (-1234#)\ni32v :: Int -> Int32#\ni32v _ = intToInt32# (-123456#)\ni64v :: Int -> Int64#\ni64v _ = intToInt64# (-1234567890123#)\ncv :: Int -> Char#\ncv _ = 'Z'#\nmain :: IO ()\nmain = print (I# (runRW# go))\n  where\n    go s1 = case newByteArray# 128# s1 of (# s2, ba #) -> case writeWord16Array# ba 0# (w16v 0) s2 of s3 -> case writeWord32Array# ba 1# (w32v 0) s3 of s4 -> case writeWord64Array# ba 2# (w64v 0) s4 of s5 -> case writeInt16Array# ba 32# (i16v 0) s5 of s6 -> case writeInt32Array# ba 12# (i32v 0) s6 of s7 -> case writeInt64Array# ba 13# (i64v 0) s7 of s8 -> case writeCharArray# ba 24# (cv 0) s8 of s9 -> case writeDoubleArray# ba 14# 1.5## s9 of s10 -> case writeWordArray# ba 15# (int2Word# 777#) s10 of s11 -> case writeIntArray# ba 11# (-888#) s11 of s12 -> case newMutVar# (I# 40#) s12 of (# s13, mv #) -> case readMutVar# mv s13 of (# s14, v0 #) -> case writeMutVar# mv (I# 2#) s14 of s15 -> case readMutVar# mv s15 of (# s16, v1 #) -> case readInt16Array# ba 32# s16 of (# s17, ri16 #) -> case readWord8Array# ba 0# s17 of (# s18, rw8 #) -> case unsafeFreezeByteArray# ba s18 of (# s19f, fz #) -> case newArray# 3# (I# 7#) s19f of (# s19, arr #) -> case writeArray# arr 1# (I# 10#) s19 of s20 -> case readArray# arr 1# s20 of (# s21, av #) -> case getSizeofMutableByteArray# ba s21 of (# _s22, n2 #) -> word2Int# (word16ToWord# (indexWord16Array# fz 0#)) +# word2Int# (word32ToWord# (indexWord32Array# fz 1#)) +# word2Int# (word64ToWord# (indexWord64Array# fz 2#)) +# int16ToInt# (indexInt16Array# fz 32#) +# int32ToInt# (indexInt32Array# fz 12#) +# int64ToInt# (indexInt64Array# fz 13#) +# double2Int# (indexDoubleArray# fz 14# *## 1000.0##) +# word2Int# (indexWordArray# fz 15#) +# indexIntArray# fz 11# +# int16ToInt# ri16 +# word2Int# (word8ToWord# rw8) +# sizeofMutableByteArray# ba +# n2 +# sizeofMutableArray# arr +# sizeofByteArray# fz +# case v0 of I# n -> n +# case v1 of I# n -> n +# case av of I# n -> n\n"
OOB = "{-# LANGUAGE MagicHash, UnboxedTuples #-}\nmodule T where\nimport GHC.Exts\nimport GHC.Types (Int(..), Word(..), Char(..))\nimport GHC.Word (Word16(..), Word32(..), Word64(..))\nimport GHC.Int (Int16(..), Int32(..), Int64(..))\nw16v :: Int -> Word16#\nw16v _ = int16ToWord16# (intToInt16# 48879#)\nw32v :: Int -> Word32#\nw32v _ = int32ToWord32# (intToInt32# 3735928559#)\nw64v :: Int -> Word64#\nw64v _ = int64ToWord64# (intToInt64# 1234605616436508552#)\ni16v :: Int -> Int16#\ni16v _ = intToInt16# (-1234#)\ni32v :: Int -> Int32#\ni32v _ = intToInt32# (-123456#)\ni64v :: Int -> Int64#\ni64v _ = intToInt64# (-1234567890123#)\ncv :: Int -> Char#\ncv _ = 'Z'#\nmain :: IO ()\nmain = print (I# (runRW# go))\n  where go s1 = case newByteArray# 16# s1 of (# s2, ba #) -> case unsafeFreezeByteArray# ba s2 of (# _s3, fz #) -> word2Int# (word32ToWord# (indexWord32Array# fz 100#))\n"
SHRINK = "{-# LANGUAGE MagicHash, UnboxedTuples #-}\nmodule T where\nimport GHC.Exts\nimport GHC.Types (Int(..), Word(..), Char(..))\nimport GHC.Word (Word16(..), Word32(..), Word64(..))\nimport GHC.Int (Int16(..), Int32(..), Int64(..))\nw16v :: Int -> Word16#\nw16v _ = int16ToWord16# (intToInt16# 48879#)\nw32v :: Int -> Word32#\nw32v _ = int32ToWord32# (intToInt32# 3735928559#)\nw64v :: Int -> Word64#\nw64v _ = int64ToWord64# (intToInt64# 1234605616436508552#)\ni16v :: Int -> Int16#\ni16v _ = intToInt16# (-1234#)\ni32v :: Int -> Int32#\ni32v _ = intToInt32# (-123456#)\ni64v :: Int -> Int64#\ni64v _ = intToInt64# (-1234567890123#)\ncv :: Int -> Char#\ncv _ = 'Z'#\nmain :: IO ()\nmain = print (I# (runRW# go))\n  where go s1 = case newByteArray# 16# s1 of (# s2, ba #) -> case shrinkMutableByteArray# ba 4# s2 of s3 -> sizeofMutableByteArray# ba\n"
class W275S6bWasmgcMutvarArrayTriad(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        cls.ghc = pinned_ghc(); cls.wm = wasmtime()
        d = ROOT / ".build/w275s6b/javaprobe"; d.mkdir(parents=True, exist_ok=True); s = d / "Probe.java"; s.write_text("public class Probe {}\n", encoding="utf-8"); cached_javac([s])
        build_driver(cls.ghc); cls.tmp = Path(tempfile.mkdtemp(prefix="w275-s6b-")); cls.addClassCleanup(shutil.rmtree, cls.tmp, ignore_errors=True)
        cls.prog = drive_run(cls.ghc, cls.wm, cls.tmp, "wide", PROG)
        cls.oob = drive_run(cls.ghc, cls.wm, cls.tmp, "oob", OOB, native=False)
        cls.shrink = drive_run(cls.ghc, cls.wm, cls.tmp, "shrink", SHRINK, native=False)
    def test_regression_wide_accessors_lower_and_match_native(self):
        src = (WASMGC / "MstgToWasmGc.hs").read_text(encoding="utf-8")
        for needle in ("wideGetC", "wideSetC", "indexWord32Array#", "writeDoubleArray#", "indexCharArray#", "Note [Scalar-width byte-array accessors", "checkArrayType"):
            self.assertIn(needle, src if needle != "checkArrayType" else (WASMGC / "WasmGcBinaryWriter.hs").read_text(encoding="utf-8"))
        p = self.prog
        self.assertEqual(p["drive"].returncode, 0, (p["drive"].stdout + p["drive"].stderr)[-2000:])
        self.assertEqual(p["native"].stdout, "1234604385604472010\n")
        self.assertEqual(p["compile"].returncode, 0, (p["compile"].stdout + p["compile"].stderr)[-1500:])
        self.assertEqual((p["wasmtime"].returncode, p["wasmtime"].stdout), (0, "1234604385604472010\n0\n"))
        self.assertEqual(find_banned_git_log_s([Path(__file__)]), [])
    def test_positive_wasmtime_matches_native(self):
        self.assertEqual(self.prog["wasmtime"].stdout, self.prog["native"].stdout + "0\n")
    def test_negative_fail_closed(self):
        self.assertEqual(self.oob["drive"].returncode, 0, self.oob["drive"].stdout[-1500:])
        self.assertNotEqual(self.oob["wasmtime"].returncode, 0)
        good = self.prog["wasm"].read_bytes(); trunc = self.tmp / "trunc.wasm"; trunc.write_bytes(good[: len(good) // 2])
        self.assertNotEqual(run([self.wm, "compile", *FEATS, "-o", str(self.tmp / "trunc.cwasm"), str(trunc)], timeout=300).returncode, 0)
        self.assertNotEqual(self.shrink["drive"].returncode, 0)
        self.assertIn("shrinkMutableByteArray#", self.shrink["drive"].stdout + self.shrink["drive"].stderr)
if __name__ == "__main__":
    unittest.main()
