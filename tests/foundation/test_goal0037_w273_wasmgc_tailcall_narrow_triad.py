#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Goal 0037 w273-s6c: return_call_ref mutual tail recursion +
Int32#/Word32# narrowing primops (incl. sized quotRem pairs).
Regression: opaque funcref-parameter tail call in a prim-case arm
refused ("case alternatives disagree"); quotRemInt32#/Word32# (and
8/16 twins) refused as unsupported primops. Positive: real .hs ->
StgToMstg -> MstgToWasmGc -> .wasm matches native under wasmtime.
Negative: sized quot by zero traps, truncated .wasm rejected,
pdep64# (documented gap) refused by the driver."""
from __future__ import annotations
import os, shutil, subprocess, sys, tempfile, unittest
from pathlib import Path
sys.path.insert(0, str(Path(__file__).resolve().parent))
from _jvm_test_cache import find_banned_git_log_s
ROOT = Path(__file__).resolve().parents[2]; BUILD = ROOT / ".build/w273-s6c"
if Path("/usr/bin/clang").is_file(): os.environ["PATH"] = "/usr/bin:/bin:" + os.environ.get("PATH", "")
BIN = BUILD / "bin/ghc-stg-multitarget"; OBJ = BUILD / "obj"; WASMGC = ROOT / "native-hs/wasmgc"
VMOD = ["MstgToWasmGc.hs", "WasmGcHeapLowering.hs", "WasmGcVerifier.hs", "WasmGcBinaryWriter.hs"]
PRE = """{-# LANGUAGE MagicHash, UnboxedTuples #-}
module T where
import GHC.Prim
import GHC.Internal.Int (Int32(..), Int8(..), Int16(..), Int(..)); import GHC.Internal.Word (Word32(..), Word64(..), Word16(..), Word(..))
i32 (I# x) = I32# (intToInt32# x); u32 (I32# x) = I# (int32ToInt# x); n32 (I# x) = I# (narrow32Int# x)
nw32m = I# (word2Int# (narrow32Word# (minusWord# (int2Word# 0#) (int2Word# 1#))))
i2w (I32# x) = W32# (int32ToWord32# x); w2i (W32# x) = I32# (word32ToInt32# x)
w32 (W# x) = W32# (wordToWord32# x); wu (W32# x) = I# (word2Int# (word32ToWord# x))
i8 (I# x) = I8# (intToInt8# x); w16 (W# x) = W16# (wordToWord16# x); wu16 (W16# x) = I# (word2Int# (word16ToWord# x))
pf (I32# a) (I32# b) = I32# (plusInt32# a b); sf (I32# a) (I32# b) = I32# (subInt32# a b); tf (I32# a) (I32# b) = I32# (timesInt32# a b)
qf (I32# a) (I32# b) = I32# (quotInt32# a b); rf (I32# a) (I32# b) = I32# (remInt32# a b); ngf (I32# a) = I32# (negateInt32# a)
pw (W32# a) (W32# b) = W32# (plusWord32# a b); tw (W32# a) (W32# b) = W32# (timesWord32# a b); qw (W32# a) (W32# b) = W32# (quotWord32# a b)
rw (W32# a) (W32# b) = W32# (remWord32# a b); aw (W32# a) (W32# b) = W32# (andWord32# a b); ow (W32# a) (W32# b) = W32# (orWord32# a b)
xw (W32# a) (W32# b) = W32# (xorWord32# a b); nw (W32# a) = W32# (notWord32# a)
shlI (I32# a) (I# n) = I32# (uncheckedShiftLInt32# a n); shrIA (I32# a) (I# n) = I32# (uncheckedShiftRAInt32# a n); shrIL (I32# a) (I# n) = I32# (uncheckedShiftRLInt32# a n)
shlW (W32# a) (I# n) = W32# (uncheckedShiftLWord32# a n); shrW (W32# a) (I# n) = W32# (uncheckedShiftRLWord32# a n)
eqf (I32# a) (I32# b) = case eqInt32# a b of { 1# -> I# 1#; _ -> I# 0# }; ltf (I32# a) (I32# b) = case ltInt32# a b of { 1# -> I# 1#; _ -> I# 0# }
ew (W32# a) (W32# b) = case eqWord32# a b of { 1# -> I# 1#; _ -> I# 0# }; lw (W32# a) (W32# b) = case ltWord32# a b of { 1# -> I# 1#; _ -> I# 0# }
pc (W# a) = I# (word2Int# (popCnt32# a)); cz (W# a) = I# (word2Int# (clz32# a)); ct (W# a) = I# (word2Int# (ctz32# a)); {-# NOINLINE qrI #-}
qrI (I32# a) (I32# b) = case (quotRemInt32# a b) of { (# q, r #) -> I# (int32ToInt# q +# int32ToInt# r) }; {-# NOINLINE qrW #-}
qrW (W32# a) (W32# b) = case (quotRemWord32# a b) of { (# q, r #) -> I# (word2Int# (word32ToWord# q) +# word2Int# (word32ToWord# r)) }; {-# NOINLINE qr8 #-}
qr8 (I8# a) (I8# b) = case (quotRemInt8# a b) of { (# q, r #) -> I# (int8ToInt# q +# int8ToInt# r) }; {-# NOINLINE qrW16 #-}
qrW16 (W16# a) (W16# b) = case (quotRemWord16# a b) of { (# q, r #) -> I# (word2Int# (word16ToWord# q) +# word2Int# (word16ToWord# r)) }
n100 :: Int; n100 = I# (0# -# 100#); n7 :: Int; n7 = I# (0# -# 7#)
depW (W64# a) (W64# b) = W64# (pdep64# a b)
"""
P1 = PRE + "main :: IO ()\nmain = print (n32 2147483648 + u32 (i32 4294967295) + u32 (pf (i32 2147483647) (i32 1)) + u32 (sf (i32 0) (i32 1)) + u32 (tf (i32 65536) (i32 65536)) + u32 (qf (i32 100) (i32 7)) + u32 (rf (i32 100) (i32 7)) + u32 (ngf (i32 5)) + u32 (w2i (i2w (i32 305419896))) + nw32m)\n"
P2 = PRE + "main :: IO ()\nmain = print (wu (pw (w32 4294967295) (w32 1)) + wu (tw (w32 65536) (w32 65536)) + wu (qw (w32 100) (w32 7)) + wu (rw (w32 100) (w32 7)) + wu (aw (w32 12) (w32 10)) + wu (ow (w32 12) (w32 10)) + wu (xw (w32 12) (w32 10)) + wu (nw (w32 0)))\n"
P3 = PRE + "main :: IO ()\nmain = print (u32 (shlI (i32 1) 31) + u32 (shrIA (i32 305419896) 4) + u32 (shrIL (i32 305419896) 4) + wu (shlW (w32 1) 32) + wu (shrW (w32 4294967295) 4) + eqf (i32 7) (i32 7) + ltf (i32 2147483647) (i32 1) + ew (w32 9) (w32 9) + lw (w32 4294967295) (w32 1) + pc (W# (word32ToWord# (case w32 255 of W32# y -> y))) + cz (W# (word32ToWord# (case w32 1 of W32# y -> y))) + ct (W# (word32ToWord# (case w32 8 of W32# y -> y))))\n"
P4 = PRE + "main :: IO ()\nmain = print (qrI (i32 100) (i32 7) + qrI (i32 n100) (i32 7) + qrI (i32 100) (i32 n7) + qrI (i32 2147483647) (i32 2) + qrW (w32 4294967295) (w32 7) + qrW (w32 100) (w32 7) + qr8 (i8 n100) (i8 7) + qrW16 (w16 65535) (w16 7))\n"
P5 = PRE + "main :: IO ()\nmain = print (qrI (i32 100) (i32 0))\n"
P6 = PRE + "main :: IO ()\nmain = print (case depW (W64# (int64ToWord64# (intToInt64# 7#))) (W64# (int64ToWord64# (intToInt64# 3#))) of W64# x -> I# (word2Int# (word64ToWord# x)))\n"
TAILREF = """{-# LANGUAGE MagicHash #-}
module T where
import GHC.Prim; import GHC.Internal.Int (Int(..)); {-# NOINLINE evenF #-}
evenF :: (Int -> Int) -> Int -> Int
evenF f (I# n) = case n <=# 0# of { 1# -> I# 0#; _ -> f (I# (n -# 1#)) }
{-# NOINLINE oddF #-}
oddF :: Int -> Int
oddF (I# n) = case n <=# 0# of { 1# -> I# 1#; _ -> evenF oddF (I# (n -# 1#)) }
main :: IO (); main = print (evenF oddF (I# 200001#))
"""
DIRECT = """{-# LANGUAGE MagicHash #-}
module T where
import GHC.Prim; import GHC.Internal.Int (Int(..)); {-# NOINLINE evenD #-}
evenD :: Int -> Int
evenD (I# n) = case n <=# 0# of { 1# -> I# 0#; _ -> oddD (I# (n -# 1#)) }
{-# NOINLINE oddD #-}
oddD :: Int -> Int
oddD (I# n) = case n <=# 0# of { 1# -> I# 1#; _ -> evenD (I# (n -# 1#)) }
main :: IO (); main = print (evenD (I# 200000#))
"""
def run(cmd, timeout=900): return subprocess.run(cmd, capture_output=True, text=True, timeout=timeout)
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
def wasm_tools():
    hits = sorted(Path("/nix/store").glob("*wasm-tools*/bin/wasm-tools"))
    return str(hits[0]) if hits else shutil.which("wasm-tools")
def build_driver(ghc):
    BIN.parent.mkdir(parents=True, exist_ok=True); OBJ.mkdir(parents=True, exist_ok=True)
    srcs = [ROOT / "native-hs/mstg/StgMultiTargetDriver.hs"] + [WASMGC / m for m in VMOD]
    if BIN.is_file() and BIN.stat().st_mtime >= max(p.stat().st_mtime for p in srcs): return
    incs = [ROOT / f"native-hs/{d}" for d in ("mstg", "clr", "codegen", "jstg", "llvm", "wasmgc", "declscc", "driver", "plan")]
    pkgs = ["ghc", "ghc-boot", "base", "bytestring", "containers", "directory", "filepath", "process", "unix", "array"]
    r = run([ghc, "--make", "-O0", "-Wall", "-Werror", "-Wcompat", "-Wincomplete-uni-patterns", "-Wincomplete-record-updates", "-j2", "-threaded", "-rtsopts"] + [x for p in pkgs for x in ("-package", p)] + [f"-i{d}" for d in incs] + ["-main-is", "Main", str(srcs[0]), "-outputdir", str(OBJ), "-o", str(BIN)], timeout=1800)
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
class W273S6cWasmGcTailcallNarrowTriad(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        cls.ghc = pinned_ghc(); cls.wm = wasmtime(); build_driver(cls.ghc)
        cls.tmp = Path(tempfile.mkdtemp(prefix="w273-s6c-"))
        cls.progs = {n: drive_run(cls.ghc, cls.wm, cls.tmp, n, s) for n, s in [("p1", P1), ("p2", P2), ("p3", P3), ("p4", P4), ("p5", P5), ("p6", P6), ("tailref", TAILREF), ("direct", DIRECT)]}
    def test_regression_tailcall_and_sized_quotrem(self):
        src = (WASMGC / "MstgToWasmGc.hs").read_text(encoding="utf-8")
        for needle in ("sizedQuotRem", "quotRemInt32#", "quotRemWord32#", "isQuotRemOp", "Sized quotient", "Mutually recursive signatures in WasmGC", "topoSccs"):
            self.assertIn(needle, src)
        for name in ("tailref", "direct", "p4"):
            p = self.progs[name]
            self.assertEqual(p["drive"].returncode, 0, (name, p["drive"].stdout + p["drive"].stderr)[-2000:])
            self.assertEqual(p["wasm"].read_bytes()[:4], b"\x00asm")
        self.assertEqual(find_banned_git_log_s([Path(__file__)]), [])
    def test_positive_wasmtime_matches_native(self):
        for name in ("p1", "p2", "p3", "p4", "tailref", "direct"):
            p = self.progs[name]
            self.assertEqual(p["drive"].returncode, 0, (name, p["drive"].stdout + p["drive"].stderr)[-2000:])
            self.assertEqual((p["native"].returncode, p["native"].stdout), (0, p["native"].stdout))
            self.assertEqual(p["compile"].returncode, 0, (name, p["compile"].stdout + p["compile"].stderr)[-1500:])
            self.assertEqual((p["wasmtime"].returncode, p["wasmtime"].stdout), (0, p["native"].stdout + "0\n"), (name, p["wasmtime"].stderr[-1000:]))
        wt = wasm_tools()
        if wt:
            self.assertIn("return_call_ref", run([wt, "print", str(self.progs["tailref"]["wasm"])], 120).stdout)
            self.assertIn("return_call $", run([wt, "print", str(self.progs["direct"]["wasm"])], 120).stdout)
    def test_negative_fail_closed(self):
        p5 = self.progs["p5"]
        self.assertEqual(p5["drive"].returncode, 0, (p5["drive"].stdout + p5["drive"].stderr)[-2000:])
        self.assertEqual(p5["compile"].returncode, 0, (p5["compile"].stdout + p5["compile"].stderr)[-1500:])
        self.assertNotEqual(p5["wasmtime"].returncode, 0)
        good = self.progs["p1"]["wasm"].read_bytes(); trunc = self.tmp / "trunc.wasm"; trunc.write_bytes(good[: len(good) // 2])
        self.assertNotEqual(run([self.wm, "compile", *FEATS, "-o", str(self.tmp / "trunc.cwasm"), str(trunc)], timeout=300).returncode, 0)
        p6 = self.progs["p6"]
        self.assertNotEqual(p6["drive"].returncode, 0)
        self.assertIn("pdep64#", p6["drive"].stdout + p6["drive"].stderr)
if __name__ == "__main__":
    unittest.main()
