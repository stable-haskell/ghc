#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Goal 0037 w274-s6a: WasmGC Array#/MutableArray# slice ops + Double#/Float# math primops.
Regression: clone/freeze/thaw/copyMutable array slice family + getSizeofSmallMutableArray# refused
unsupported; sin/cos/tan/asin/acos/atan/sinh/cosh/tanh/asinh/acosh/atanh/exp/log/expm1/log1p Double#/Float#
twins, **##, powerFloat# had no lowering (no libm opcode in wasm). Positive: real .hs -> StgToMstg ->
MstgToWasmGc -> .wasm matches native under wasmtime (202; 47792342; sqrtDouble#/casts/comparisons covered).
Negative: out-of-range clone traps, truncated .wasm rejected, shrinkSmallMutableArray# (in-place; immutable
$SmallArr length) and castFloatToWord32# (f32 lane) refuse loudly."""
from __future__ import annotations
import glob, os, shutil, subprocess, sys, tempfile, unittest
from pathlib import Path
sys.path.insert(0, str(Path(__file__).resolve().parent))
from _jvm_test_cache import cached_javac, find_banned_git_log_s
ROOT = Path(__file__).resolve().parents[2]; BUILD = ROOT / ".build/w274-s6a"
if Path("/usr/bin/clang").is_file(): os.environ["PATH"] = "/usr/bin:/bin:" + os.environ.get("PATH", "")
BIN = BUILD / "bin/ghc-stg-multitarget"; OBJ = BUILD / "obj"; WASMGC = ROOT / "native-hs/wasmgc"
PRE = """{-# LANGUAGE MagicHash, UnboxedTuples #-}
module T where
import GHC.Exts
import GHC.Types (Int(..), Double(..), Float(..))
un :: Int -> Int#
un (I# n) = n
"""
ARR = PRE + """main :: IO ()
main = print (I# (runRW# go))
  where
    go s1 = case newArray# 4# (I# 7#) s1 of { (# s2, a #) -> case writeArray# a 1# (I# 10#) s2 of { s3 -> case writeArray# a 2# (I# 20#) s3 of { s4 -> case
writeArray# a 3# (I# 30#) s4 of { s5 -> case freezeArray# a 0# 3# s5 of { (# s6, fz #) -> case cloneArray# fz 1# 2# of { cl -> case thawArray# fz 1#
2# s6 of { (# s7, th #) -> case writeArray# th 0# (I# 99#) s7 of { s8 -> case cloneMutableArray# a 2# 2# s8 of { (# s9, cm #) -> case
copyMutableArray# a 0# cm 0# 2# s9 of { s10 -> case unsafeThawArray# fz s10 of { (# s11, ut #) -> case readArray# ut 0# s11 of { (# s12, v1 #) -> case
indexArray# cl 1# of { (# v2 #) -> case readArray# cm 1# s12 of { (# s13, v3 #) -> case readArray# th 1# s13 of { (# s14, v4 #) -> case indexArray# fz
2# of { (# v5 #) -> case newSmallArray# 3# (I# 5#) s14 of { (# s15, sma #) -> case writeSmallArray# sma 1# (I# 15#) s15 of { s16 -> case
writeSmallArray# sma 2# (I# 25#) s16 of { s17 -> case unsafeFreezeSmallArray# sma s17 of { (# s18, sfa #) -> case cloneSmallArray# sfa 1# 1# of { scl
-> case cloneSmallMutableArray# sma 0# 2# s18 of { (# s19, scm #) -> case copySmallMutableArray# sma 2# scm 0# 1# s19 of { s20 -> case
indexSmallArray# scl 0# of { (# w1 #) -> case readSmallArray# scm 0# s20 of { (# s21, w2 #) -> case getSizeofSmallMutableArray# scm s21 of { (# s22,
w3 #) -> case thawSmallArray# scl 0# 1# s22 of { (# s23, sth #) -> case writeSmallArray# sth 0# (I# 77#) s23 of { s24 -> case readSmallArray# sth 0#
s24 of { (# _s25, w5 #) -> un v1 +# un v2 +# un v3 +# un v4 +# un v5 +# un w1 +# un w2 +# w3 +# un w5 +# sizeofArray# fz +# sizeofMutableArray# cm +#
sizeofSmallArray# scl } } } } } } } } } } } } } } } } } } } } } } } } } } } } }
"""
FLT = PRE + """sc :: Double# -> Int#
sc x = double2Int# (x *## 1000000.0##)
fsin = case (2.5 :: Float) of F# fv -> I# (sc (float2Double# (sinFloat# fv)))
fexp = case (1.25 :: Float) of F# fv -> I# (sc (float2Double# (expFloat# fv)))
fpow = case (3.0 :: Float) of F# fb -> case (2.5 :: Float) of F# fe -> I# (sc (float2Double# (powerFloat# fb fe)))
main :: IO ()
main = print (I# (sc (sinDouble# 0.7##) +# sc (cosDouble# 0.7##) +# sc (tanDouble# 0.3##)
  +# sc (expDouble# 0.5##) +# sc (logDouble# 2.5##) +# sc (sqrtDouble# 2.0##)
  +# sc (asinDouble# 0.4##) +# sc (acosDouble# 0.4##) +# sc (atanDouble# 0.6##)
  +# sc (sinhDouble# 0.4##) +# sc (coshDouble# 0.4##) +# sc (tanhDouble# 0.4##)
  +# sc (asinhDouble# 0.4##) +# sc (acoshDouble# 1.4##) +# sc (atanhDouble# 0.3##)
  +# sc (expm1Double# 0.5##) +# sc (log1pDouble# 0.5##) +# sc ((2.0##) **## (3.5##))
  +# un fsin +# un fexp +# un fpow
  +# sc (castWord64ToDouble# (castDoubleToWord64# 1.5##))
  +# (1.5## ==## 1.5##) +# (1.5## <## 2.5##) +# sc (int2Double# 3#) +# double2Int# 2.75##))
"""
OOB = PRE + """main :: IO ()
main = print (I# (runRW# go))
  where go s1 = case newArray# 3# (I# 7#) s1 of
          (# s2, a #) -> case freezeArray# a 0# 3# s2 of
            (# _s3, fz #) -> case indexArray# (cloneArray# fz 2# 5#) 0# of
              (# v #) -> case v of I# n -> n
"""
SHRINK = PRE + """main :: IO ()
main = print (I# (runRW# go))
  where go s1 = case newSmallArray# 3# (I# 5#) s1 of
          (# s2, a #) -> case shrinkSmallMutableArray# a 2# s2 of
            s3 -> case getSizeofSmallMutableArray# a s3 of (# _s4, n #) -> n
"""
CASTF = PRE + """main :: IO ()
{-# NOINLINE cf #-}
cf (F# fv) = I# (word2Int# (word32ToWord# (castFloatToWord32# fv)))
main = print (cf 1.5)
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
class W274S6aWasmgcArrayFloatTriad(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        cls.ghc = pinned_ghc(); cls.wm = wasmtime()
        d = ROOT / ".build/w274s6a/javaprobe"; d.mkdir(parents=True, exist_ok=True); s = d / "Probe.java"; s.write_text("public class Probe {}\n", encoding="utf-8"); cached_javac([s])
        build_driver(cls.ghc); cls.tmp = Path(tempfile.mkdtemp(prefix="w274-s6a-")); cls.addClassCleanup(shutil.rmtree, cls.tmp, ignore_errors=True)
        cls.progs = {n: drive_run(cls.ghc, cls.wm, cls.tmp, n, s) for n, s in [("arr", ARR), ("flt", FLT)]}
        cls.oob = drive_run(cls.ghc, cls.wm, cls.tmp, "oob", OOB, native=False)
        cls.shrink = drive_run(cls.ghc, cls.wm, cls.tmp, "shrink", SHRINK, native=False)
        cls.castf = drive_run(cls.ghc, cls.wm, cls.tmp, "castf", CASTF, native=False)
    def test_regression_clone_and_math_lower_and_match_native(self):
        src = (WASMGC / "MstgToWasmGc.hs").read_text(encoding="utf-8")
        for needle in ("boxedCloneLoop", "boxedSliceTmpOf", "cloneMutableArray#", "freezeArray#", "getSizeofSmallMutableArray#", "sinDouble#", "powerFloat#", "**##", "expF", "logF", "sinCosParts", "Note [Boxed array clone", "Note [Float transcendental math"):
            self.assertIn(needle, src)
        for name, want in (("arr", "202\n"), ("flt", "47792342\n")):
            p = self.progs[name]
            self.assertEqual(p["drive"].returncode, 0, (name, p["drive"].stdout + p["drive"].stderr)[-2000:])
            self.assertEqual(p["native"].stdout, want, name)
            self.assertEqual(p["compile"].returncode, 0, (name, p["compile"].stdout + p["compile"].stderr)[-1500:])
            self.assertEqual(p["wasmtime"].stdout, want + "0\n", name)
        self.assertEqual(find_banned_git_log_s([Path(__file__)]), [])
    def test_positive_wasmtime_matches_native(self):
        for name in ("arr", "flt"):
            p = self.progs[name]
            self.assertEqual((p["wasmtime"].returncode, p["wasmtime"].stdout), (0, p["native"].stdout + "0\n"), name)
    def test_negative_fail_closed(self):
        self.assertEqual(self.oob["drive"].returncode, 0, self.oob["drive"].stdout[-1500:])
        self.assertNotEqual(self.oob["wasmtime"].returncode, 0)
        good = self.progs["arr"]["wasm"].read_bytes(); trunc = self.tmp / "trunc.wasm"; trunc.write_bytes(good[: len(good) // 2])
        self.assertNotEqual(run([self.wm, "compile", *FEATS, "-o", str(self.tmp / "trunc.cwasm"), str(trunc)], timeout=300).returncode, 0)
        self.assertNotEqual(self.shrink["drive"].returncode, 0)
        self.assertIn("shrinkSmallMutableArray#", self.shrink["drive"].stdout + self.shrink["drive"].stderr)
        self.assertNotEqual(self.castf["drive"].returncode, 0)
        self.assertIn("castFloatToWord32#", self.castf["drive"].stdout + self.castf["drive"].stderr)
if __name__ == "__main__":
    unittest.main()