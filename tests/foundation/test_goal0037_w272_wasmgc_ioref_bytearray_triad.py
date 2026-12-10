#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Goal 0037 w273-s6a triad: WasmGC MutVar# (IORef cell) + ByteArray# copy/slice.
Regression: resizeMutableByteArray#/copyMutableByteArrayNonOverlapping#/
unsafeThawByteArray#/newPinnedByteArray#/newAlignedPinnedByteArray# and
atomicSwapMutVar# hit "unsupported primop" before this slice.
Positive (+): real .hs programs compile via the shared driver, pass
WasmGcVerifier, wasmtime-compile and run matching pinned native GHC
(ByteArray slice/resize/thaw/pinned sum = 153; MutVar swap 40+42 = 82).
Negative (-): casMutVar# (needs reference equality; no ref.eq on this
lane) still fails closed; truncated/garbage wasm fail verification."""
from __future__ import annotations
import glob, os, shutil, subprocess, sys, tempfile, unittest
from pathlib import Path
sys.path.insert(0, str(Path(__file__).resolve().parent))
from _jvm_test_cache import find_banned_git_log_s
ROOT = Path(__file__).resolve().parents[2]; CACHE = ROOT / ".build" / "w273-s6a"; WASMGC = ROOT / "native-hs/wasmgc"
VMOD = ["MstgToWasmGc.hs", "WasmGcHeapLowering.hs", "WasmGcVerifier.hs", "WasmGcBinaryWriter.hs"]
BA_PROG = r'''{-# LANGUAGE MagicHash, UnboxedTuples #-}
module T where
import GHC.Exts (Int(..), ByteArray#, MutableByteArray#, State#, RealWorld, runRW#)
import GHC.Prim (newByteArray#, writeInt8Array#, intToInt8#, indexInt8Array#, int8ToInt#, sizeofByteArray#, sizeofMutableByteArray#, copyMutableByteArrayNonOverlapping#, resizeMutableByteArray#, unsafeThawByteArray#, newPinnedByteArray#, newAlignedPinnedByteArray#, unsafeFreezeByteArray#, (+#), Int#)
go :: State# RealWorld -> Int#
go s0 = case newByteArray# 8# s0 of
  (# s1, a1# #) -> case writeInt8Array# a1# 0# (intToInt8# 10#) s1 of
    s2 -> case writeInt8Array# a1# 1# (intToInt8# 11#) s2 of
      s3 -> case writeInt8Array# a1# 2# (intToInt8# 12#) s3 of
        s4 -> case writeInt8Array# a1# 3# (intToInt8# 13#) s4 of
          s5 -> case newPinnedByteArray# 6# s5 of
            (# s6, dst# #) -> case copyMutableByteArrayNonOverlapping# a1# 1# dst# 2# 3# s6 of
              s7 -> case resizeMutableByteArray# dst# 4# s7 of
                (# s8, rs# #) -> case writeInt8Array# rs# 3# (intToInt8# 77#) s8 of
                  s9 -> case unsafeFreezeByteArray# rs# s9 of
                    (# s10, fr# #) -> case unsafeThawByteArray# fr# s10 of
                      (# s11, th# #) -> case writeInt8Array# th# 1# (intToInt8# 55#) s11 of
                        s12 -> case unsafeFreezeByteArray# th# s12 of
                          (# s13, thf# #) -> case newAlignedPinnedByteArray# 2# 8# s13 of
                            (# _, al# #) ->
                              int8ToInt# (indexInt8Array# fr# 0#) +# int8ToInt# (indexInt8Array# fr# 2#) +# int8ToInt# (indexInt8Array# fr# 3#)
                              +# int8ToInt# (indexInt8Array# thf# 1#)
                              +# sizeofByteArray# fr# +# sizeofMutableByteArray# rs# +# sizeofMutableByteArray# al#
main :: IO ()
main = print (I# (runRW# go))
'''
MV_PROG = r'''{-# LANGUAGE MagicHash, UnboxedTuples #-}
module T where
import GHC.Exts (Int(..), MutVar#, State#, RealWorld, runRW#, Int#)
import GHC.Prim (newMutVar#, readMutVar#, writeMutVar#, atomicSwapMutVar#, (+#))
go :: State# RealWorld -> Int#
go s0 = case newMutVar# (I# 40#) s0 of
  (# s1, mv# #) -> case atomicSwapMutVar# mv# (I# 2#) s1 of
    (# s2, old# #) -> case writeMutVar# mv# (I# 42#) s2 of
      s3 -> case readMutVar# mv# s3 of
        (# _, cur# #) -> case cur# of
          I# curI# -> case old# of
            I# oldI# -> oldI# +# curI#
main :: IO ()
main = print (I# (runRW# go))
'''
NEG_PROG = r'''{-# LANGUAGE MagicHash, UnboxedTuples #-}
module T where
import GHC.Exts (Int(..), MutVar#, State#, RealWorld, runRW#, Int#)
import GHC.Prim (newMutVar#, casMutVar#)
go :: State# RealWorld -> Int#
go s0 = case newMutVar# (I# 40#) s0 of
  (# s1, mv# #) -> case casMutVar# mv# (I# 40#) (I# 41#) s1 of
    (# _, ok# #) -> ok#
main :: IO ()
main = print (I# (runRW# go))
'''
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
    cands = [Path(os.environ["PINNED_GHC"])] if "PINNED_GHC" in os.environ else []
    cands += sorted(Path("/nix/store").glob("*ghc-jvm-native-oracle-9.14/bin/ghc"))
    cands += sorted(Path("/nix/store").glob("*ghc-9.14.1/bin/ghc"))
    if shutil.which("ghc"): cands.append(Path(shutil.which("ghc")))
    for cand in cands:
        if cand.is_file() and "9.14" in run([str(cand), "--version"], 60).stdout: return str(cand)
    raise unittest.SkipTest("pinned GHC 9.14 not found")
def wasmtime():
    if shutil.which("wasmtime"): return shutil.which("wasmtime")
    for cand in sorted(Path("/nix/store").glob("*wasmtime*/bin/wasmtime")): return str(cand)
    raise unittest.SkipTest("wasmtime not found")
def build(ghc, name, srcs, incs, pkgs):
    out = CACHE / "bin" / name; obj = CACHE / "obj" / name
    out.parent.mkdir(parents=True, exist_ok=True); obj.mkdir(parents=True, exist_ok=True)
    if out.is_file() and out.stat().st_mtime >= max(Path(s).stat().st_mtime for s in srcs): return out
    iconv = sorted(Path("/nix/store").glob("*libiconv*/lib/libiconv.dylib"))
    extra = [f"-L{iconv[0].parent}"] if iconv else []
    r = run([ghc, "--make", "-O0", "-Wall", "-Werror", "-Wcompat", "-Wincomplete-uni-patterns", "-Wincomplete-record-updates", "-j2", "-threaded", "-rtsopts"] + extra + [x for p in pkgs for x in ("-package", p)] + [f"-i{ROOT / d}" for d in incs] + ["-main-is", "Main"] + srcs + ["-outputdir", str(obj), "-o", str(out)], timeout=1800)
    assert r.returncode == 0, (r.stdout + r.stderr)[-3000:]
    return out
FEATS = ["-W", "gc=y,function-references=y,tail-call=y"]
def drive_run(ghc, wm, tmp, name, src):
    d = tmp / name; d.mkdir(parents=True, exist_ok=True); (d / "T.hs").write_text(src, encoding="utf-8")
    libdir = run([ghc, "--print-libdir"], 60).stdout.strip(); wasm = d / "prog.wasm"
    drive = run([str(CACHE / "bin/ghc-stg-multitarget"), "--ghc-libdir", libdir, "--target=wasm-gc", "--entry", "main", "--no-dmstg-lint", "-o", str(wasm), "-no-link", str(d / "T.hs")], timeout=600)
    out = {"drive": drive, "wasm": wasm, "dir": d}
    if drive.returncode == 0:
        iconv = sorted(Path("/nix/store").glob("*libiconv*/lib/libiconv.dylib")); nb = run([ghc, "-O0"] + ([f"-L{iconv[0].parent}"] if iconv else []) + ["-main-is", "T", str(d / "T.hs"), "-o", str(d / "native"), "-outputdir", str(d / "obj")], timeout=600)
        out["native"] = run([str(d / "native")], 120) if nb.returncode == 0 else nb
        out["compile"] = run([wm, "compile", *FEATS, "-o", str(d / "prog.cwasm"), str(wasm)], timeout=300)
        out["wasmtime"] = run([wm, "run", *FEATS, "--invoke", "main", str(wasm)], timeout=120) if out["compile"].returncode == 0 else out["compile"]
    return out
class W273WasmgcIorefBytearrayTriad(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        cls.ghc = pinned_ghc(); cls.wm = wasmtime(); CACHE.mkdir(parents=True, exist_ok=True)
        vsrc = CACHE / "VerifyMain.hs"; vsrc.write_text(VHARNESS, encoding="utf-8")
        cls.verify = build(cls.ghc, "verify-harness", [str(vsrc)] + [str(WASMGC / m) for m in VMOD], ["native-hs/wasmgc", "native-hs/mstg", "native-hs/clr", "native-hs/codegen", "native-hs/jstg", "native-hs/llvm", "native-hs/declscc", "frontend/src"], ["base", "bytestring", "containers"])
        cls.driver = build(cls.ghc, "ghc-stg-multitarget", [str(ROOT / "native-hs/mstg/StgMultiTargetDriver.hs")] + [str(WASMGC / m) for m in VMOD], ["native-hs/mstg", "native-hs/clr", "native-hs/codegen", "native-hs/jstg", "native-hs/llvm", "native-hs/wasmgc", "native-hs/declscc", "frontend/src"], ["ghc", "ghc-boot", "base", "bytestring", "containers", "directory", "filepath", "process", "unix", "array"])
        cls.tmp = Path(tempfile.mkdtemp(prefix="w273-s6a-"))
        cls.ba = drive_run(cls.ghc, cls.wm, cls.tmp, "ba", BA_PROG); cls.mv = drive_run(cls.ghc, cls.wm, cls.tmp, "mv", MV_PROG); cls.neg = drive_run(cls.ghc, cls.wm, cls.tmp, "neg", NEG_PROG)
    def test_regression_primop_compile(self):
        for p in (self.ba, self.mv):
            self.assertEqual(p["drive"].returncode, 0, (p["drive"].stdout + p["drive"].stderr)[-2000:])
            self.assertEqual(p["wasm"].read_bytes()[:4], b"\x00asm")
        src = (WASMGC / "MstgToWasmGc.hs").read_text(encoding="utf-8")
        for needle in ("resizeMutableByteArray#", "copyMutableByteArrayNonOverlapping#", "unsafeThawByteArray#", "newPinnedByteArray#", "newAlignedPinnedByteArray#", "atomicSwapMutVar#", "byteResizeLoop", "sliceTmpOf", "Note [ByteArray resize and pinned allocation in WasmGC]", "Note [Atomic MutVar swap in WasmGC]"):
            self.assertIn(needle, src)
        self.assertEqual(find_banned_git_log_s([Path(__file__)]), [])
    def test_positive_verify_wasmtime_matches_native(self):
        self.assertEqual(self.ba["native"].stdout, "153\n"); self.assertEqual(self.mv["native"].stdout, "82\n")
        for p in (self.ba, self.mv):
            v = run([str(self.verify), str(p["wasm"])], 120)
            self.assertEqual((v.returncode, v.stdout.strip()), (0, "VERIFY-OK"), v.stdout + v.stderr)
            self.assertEqual(p["compile"].returncode, 0, (p["compile"].stdout + p["compile"].stderr)[-1500:])
            self.assertEqual((p["wasmtime"].returncode, p["wasmtime"].stdout), (0, p["native"].stdout + "0\n"), p["wasmtime"].stderr[-1000:])
    def test_negative_fail_closed(self):
        self.assertNotEqual(self.neg["drive"].returncode, 0, (self.neg["drive"].stdout + self.neg["drive"].stderr)[-1000:])
        good = self.ba["wasm"].read_bytes()
        trunc = self.tmp / "trunc.wasm"; trunc.write_bytes(good[: len(good) // 2])
        self.assertNotEqual(run([str(self.verify), str(trunc)], 120).returncode, 0)
        bad = self.tmp / "garbage.wasm"; bad.write_bytes(b"not a wasm module")
        self.assertNotEqual(run([self.wm, "compile", *FEATS, "-o", str(self.tmp / "bad.cwasm"), str(bad)], 120).returncode, 0)
if __name__ == "__main__":
    unittest.main()
