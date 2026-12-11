#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Goal 0037 w282-s9a: WasmGC ByteArray# copy/slice + Double#/Float# math.
Regression: castFloatToWord32#/castWord32ToFloat# refused ("needs an f32 lane")
and index/read/writeFloatArray# unsupported, so Float# buffer code could not
lower. Positive: real .hs -> .wasm matches native under wasmtime (float-array
ops, copyByteArray# slice, overlapping copyMutableByteArray# memmove, binary32
bitcasts incl. subnormal/inf/NaN/-0.0, tail-recursive bitcast loop).
Negative: shrinkMutableByteArray# refuses, OOB indexFloatArray# traps,
truncated .wasm rejected."""
from __future__ import annotations
import os, shutil, subprocess, sys, tempfile, unittest
from pathlib import Path
sys.path.insert(0, str(Path(__file__).resolve().parent))
from _jvm_test_cache import cached_javac, find_banned_git_log_s
ROOT = Path(__file__).resolve().parents[2]; BUILD = ROOT / ".build/w282-s9a"
if Path("/usr/bin/clang").is_file(): os.environ["PATH"] = "/usr/bin:/bin:" + os.environ.get("PATH", "")
BIN = BUILD / "bin/ghc-stg-multitarget"; OBJ = BUILD / "obj"; WASMGC = ROOT / "native-hs/wasmgc"
PRE = """{-# LANGUAGE MagicHash, UnboxedTuples #-}
module T where
import GHC.Exts
import GHC.Types (Int(..), Double(..), Float(..))
"""
POS = PRE + """fb :: Float# -> Int#; fb fv = word2Int# (word32ToWord# (castFloatToWord32# fv))
{-# NOINLINE cnt #-}
cnt :: Int# -> Int# -> Int#
cnt 0# a = a
cnt n a = cnt (n -# 1#) (a +# fb (int2Float# n))
d30u :: Int# -> Float#
d30u _ = int2Float# 1073741824#
subB :: Float
subB = F# (divideFloat# (divideFloat# (divideFloat# (divideFloat# (int2Float# 1#) (d30u 0#)) (d30u 0#)) (d30u 0#)) (d30u 0#))
sub2 :: Int# -> Float#
sub2 _ = case subB of F# fv -> fv
nanF :: Int# -> Float#
nanF _ = case (F# (divideFloat# 0.0# 0.0#)) of F# fv -> fv
infF :: Int# -> Float#
infF _ = case (F# (divideFloat# 1.0# 0.0#)) of F# fv -> fv
nanEq :: Int# -> Int#
nanEq _ = eqFloat# (nanF 0#) (nanF 0#)
main :: IO ()
main = print (I# (runRW# go))
  where go s0 = case newByteArray# 32# s0 of { (# s1, a #) ->
        case writeFloatArray# a 0# 1.5# s1 of { s2 ->
        case writeFloatArray# a 1# (negateFloat# 2.25#) s2 of { s3 ->
        case writeFloatArray# a 2# (sub2 0#) s3 of { s4 ->
        case readFloatArray# a 1# s4 of { (# s5, v1 #) ->
        case unsafeFreezeByteArray# a s5 of { (# s6, fa #) ->
        case newByteArray# 32# s6 of { (# s7, b #) ->
        case copyByteArray# fa 4# b 0# 8# s7 of { s8 ->
        case copyMutableByteArray# b 0# b 1# 3# s8 of { s9 ->
        case writeWord32Array# b 4# (castFloatToWord32# 3.5#) s9 of { s10 ->
        case unsafeFreezeByteArray# b s10 of { (# _s11, fb2 #) ->
        fb (indexFloatArray# fa 0#) +# fb (indexFloatArray# fa 2#)
        +# double2Int# (float2Double# v1 *## 100.0##)
        +# word2Int# (word32ToWord# (indexWord32Array# fb2 1#))
        +# word2Int# (word8ToWord# (indexWord8Array# fb2 3#))
        +# fb (sub2 0#) +# fb (infF 0#)
        +# (105# -# 105# *# nanEq 0#)
        +# fb (negateFloat# 0.0#)
        +# fb (castWord32ToFloat# (castFloatToWord32# (int2Float# 7#)))
        +# cnt 5# 0# } } } } } } } } } } }
"""
OOB = PRE + """fb2 :: Float# -> Int#; fb2 fv = word2Int# (word32ToWord# (castFloatToWord32# fv))
main :: IO ()
main = print (I# (runRW# go))
  where go s0 = case newByteArray# 16# s0 of { (# s1, a #) ->
        case writeFloatArray# a 0# 1.5# s1 of { s2 ->
        case unsafeFreezeByteArray# a s2 of { (# _s3, fa #) ->
        fb2 (indexFloatArray# fa 99#) } } }
"""
SHRINK = PRE + """main :: IO ()
main = print (I# (runRW# go))
  where go s0 = case newByteArray# 16# s0 of { (# s1, a #) ->
        case shrinkMutableByteArray# a 8# s1 of { s2 ->
        case getSizeofMutableByteArray# a s2 of { (# _s3, n #) -> n } } }
"""
def run(cmd, timeout=900): return subprocess.run(cmd, capture_output=True, text=True, timeout=timeout)
def pinned_ghc():
    pin = "/nix/store/yvg3dxx4hl7dn6r0m4vxzvgdw80zngyi-ghc-jvm-native-oracle-9.14/bin/ghc"
    cands = [Path(os.environ["PINNED_GHC"])] if "PINNED_GHC" in os.environ else [Path(pin)]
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
class W282S9aWasmgcBytearrayFpOpsTriad(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        cls.ghc = pinned_ghc(); cls.wm = wasmtime()
        d = ROOT / ".build/w282s9a/javaprobe"; d.mkdir(parents=True, exist_ok=True); s = d / "Probe.java"; s.write_text("public class Probe {}\n", encoding="utf-8"); cached_javac([s])
        build_driver(cls.ghc); cls.tmp = Path(tempfile.mkdtemp(prefix="w282-s9a-")); cls.addClassCleanup(shutil.rmtree, cls.tmp, ignore_errors=True)
        cls.pos = drive_run(cls.ghc, cls.wm, cls.tmp, "pos", POS)
        cls.oob = drive_run(cls.ghc, cls.wm, cls.tmp, "oob", OOB, native=False)
        cls.shrink = drive_run(cls.ghc, cls.wm, cls.tmp, "shrink", SHRINK, native=False)
    def test_regression_bitcasts_and_float_array_lower(self):
        src = (WASMGC / "MstgToWasmGc.hs").read_text(encoding="utf-8")
        ast = (WASMGC / "WasmGcAst.hs").read_text(encoding="utf-8")
        for needle in ("castFloatToWord32#", "castWord32ToFloat#", "indexFloatArray#", "readFloatArray#", "writeFloatArray#", "Note [Binary32 bitcasts"):
            self.assertIn(needle, src)
        for needle in ("f32BitsOfF64", "f64OfF32Bits", "Note [Binary32 bitcast fragments"):
            self.assertIn(needle, ast)
        p = self.pos
        self.assertEqual(p["drive"].returncode, 0, (p["drive"].stdout + p["drive"].stderr)[-2000:])
        self.assertEqual(p["native"].returncode, 0, (p["native"].stdout + p["native"].stderr)[-1000:])
        self.assertEqual(find_banned_git_log_s([Path(__file__)]), [])
    def test_positive_wasmtime_matches_native(self):
        p = self.pos
        self.assertEqual(p["compile"].returncode, 0, (p["compile"].stdout + p["compile"].stderr)[-1500:])
        self.assertEqual((p["wasmtime"].returncode, p["wasmtime"].stdout), (0, p["native"].stdout + "0\n"))
    def test_negative_fail_closed(self):
        self.assertEqual(self.oob["drive"].returncode, 0, (self.oob["drive"].stdout + self.oob["drive"].stderr)[-1500:])
        self.assertNotEqual(self.oob["wasmtime"].returncode, 0)
        good = self.pos["wasm"].read_bytes(); trunc = self.tmp / "trunc.wasm"; trunc.write_bytes(good[: len(good) // 2])
        self.assertNotEqual(run([self.wm, "compile", *FEATS, "-o", str(self.tmp / "trunc.cwasm"), str(trunc)], timeout=300).returncode, 0)
        self.assertNotEqual(self.shrink["drive"].returncode, 0)
        self.assertIn("shrinkMutableByteArray#", self.shrink["drive"].stdout + self.shrink["drive"].stderr)
if __name__ == "__main__":
    unittest.main()
