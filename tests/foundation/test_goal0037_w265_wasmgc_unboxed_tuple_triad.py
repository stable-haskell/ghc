#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Goal 0037 w265-07: real multi-value unboxed-tuple WasmGC lowering.
Regression: GHC 9.14 StgToMstg spells (# Int#, Int# #) as MCon on an
UnboxedLayout constructor, refused as heap-allocated before. Positive
(+): verifyWasmGcBytes + wasmtime compile/run pass. Negative (-):
type-section arity skew refuses fail-closed in WasmGcVerifier."""
from __future__ import annotations
import shutil, subprocess, sys, tempfile, unittest
from pathlib import Path
sys.path.insert(0, str(Path(__file__).resolve().parent))
from _jvm_test_cache import find_banned_git_log_s
ROOT = Path(__file__).resolve().parents[2]; BUILD = ROOT / ".build/w265-07"
BIN = BUILD / "bin/ghc-stg-multitarget"; OBJ = BUILD / "obj"; WASMGC = ROOT / "native-hs/wasmgc"
VMOD = ["MstgToWasmGc.hs", "WasmGcHeapLowering.hs", "WasmGcVerifier.hs"]
SRC = """{-# LANGUAGE MagicHash, UnboxedTuples #-}
import GHC.Exts
{-# NOINLINE quotRem2# #-}
quotRem2# :: Int# -> Int# -> (# Int#, Int# #)
quotRem2# a b = (# quotInt# a b, remInt# a b #)
{-# NOINLINE mixed# #-}
mixed# :: Int# -> (# Int#, Int #)
mixed# a = (# a, I# a #)
{-# NOINLINE void2# #-}
void2# :: Int# -> (# #)
void2# _ = (# #)
{-# NOINLINE swap2 #-}
swap2 :: Int# -> Int# -> (# Int#, Int# #)
swap2 a b = case a <# b of { 1# -> (# b, a #); _ -> (# a, b #) }
{-# NOINLINE entry #-}
entry :: Int
entry = case quotRem2# 17# 5# of { (# q, r #) -> case mixed# q of { (# u, v #) -> case v of { I# w -> case void2# w of { (# #) -> case swap2 r w of { (# s, t #) -> I# (s +# t *# 10# +# u) } } } } }
main :: IO ()
main = print entry
"""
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
def build_driver(ghc):
    BIN.parent.mkdir(parents=True, exist_ok=True); OBJ.mkdir(parents=True, exist_ok=True)
    srcs = [ROOT / "native-hs/mstg/StgMultiTargetDriver.hs"] + [WASMGC / m for m in VMOD]
    if BIN.is_file() and BIN.stat().st_mtime >= max(p.stat().st_mtime for p in srcs): return
    incs = [ROOT / f"native-hs/{d}" for d in ("mstg", "clr", "codegen", "jstg", "llvm", "wasmgc")]
    pkgs = ["ghc", "ghc-boot", "base", "bytestring", "containers", "directory", "filepath", "process", "unix", "array"]
    r = run([ghc, "--make", "-O0", "-Wall", "-Werror", "-j4", "-threaded", "-rtsopts"]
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
def skew_module(data):
    """Drop one result lane from the [i64,i64]->[i64,i64] type."""
    def uleb(off):
        val = shift = 0
        while True:
            byte = data[off]; off += 1; val |= (byte & 0x7F) << shift; shift += 7
            if byte < 0x80: return val, off
    def enc(val):
        outb = bytearray()
        while True:
            byte = val & 0x7F; val >>= 7; outb.append(byte | (0x80 if val else 0))
            if not val: return bytes(outb)
    pat = b"\x60\x02\x7e\x7e\x02\x7e\x7e"; assert pat in data
    off = 8; out = bytearray(data[:8])
    while off < len(data):
        sid = data[off]; size, body_at = uleb(off + 1)
        body = bytes(data[body_at:body_at + size])
        if sid == 1: body = body.replace(pat, b"\x60\x02\x7e\x7e\x01\x7e", 1)
        out.append(sid); out += enc(len(body)); out += body; off = body_at + size
    return bytes(out)
class W26507WasmGcUnboxedTupleTriad(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        cls.ghc = pinned_ghc(); build_driver(cls.ghc); cls.verify = build_verifier(cls.ghc)
        cls.tmp = Path(tempfile.mkdtemp(prefix="w265-07-")); cls.wasm = cls.tmp / "prog.wasm"
        (cls.tmp / "Tup.hs").write_text(SRC, encoding="utf-8")
        libdir = run([cls.ghc, "--print-libdir"], 60).stdout.strip()
        cls.drive = run([str(BIN), "--ghc-libdir", libdir, "--target=wasm-gc", "--entry", "entry", "--no-dmstg-lint", "-o", str(cls.wasm), "-no-link", str(cls.tmp / "Tup.hs")], timeout=600)
    def test_regression_real_ghc_unboxed_tuple_compiles(self):
        self.assertEqual(self.drive.returncode, 0, (self.drive.stdout + self.drive.stderr)[-2000:])
        self.assertEqual(self.wasm.read_bytes()[:4], b"\x00asm")
        src = (WASMGC / "MstgToWasmGc.hs").read_text(encoding="utf-8")
        for needle in ("lowerUnboxedCons", "MUnboxedReturn con args", "caseResults", "blockTypeFor", "checkBlockTypeArity", "Note [Unboxed constructor multi-value lowering in WasmGC]", "Note [Multi-result case arms in WasmGC]"):
            self.assertIn(needle, src)
        self.assertIn("checkBlockTypeArity", (WASMGC / "WasmGcHeapLowering.hs").read_text())
        self.assertIn("arity mismatch", (WASMGC / "WasmGcVerifier.hs").read_text())
        self.assertEqual(find_banned_git_log_s([Path(__file__)]), [])
    def test_positive_verify_and_wasmtime_execute(self):
        v = run([str(self.verify), str(self.wasm)], 120)
        self.assertEqual((v.returncode, v.stdout.strip()), (0, "VERIFY-OK"), v.stdout + v.stderr)
        wasmtime = shutil.which("wasmtime"); self.assertIsNotNone(wasmtime)
        feats = ["-W", "gc=y,function-references=y,tail-call=y"]
        c = run([wasmtime, "compile", *feats, "-o", str(self.tmp / "prog.cwasm"), str(self.wasm)], 300)
        self.assertEqual(c.returncode, 0, (c.stdout + c.stderr)[-1500:])
        w = run([wasmtime, "run", *feats, "--invoke", "main", str(self.wasm)], 120)
        self.assertEqual((w.returncode, w.stdout.strip()), (0, "26"), w.stderr[-1000:])
    def test_negative_arity_skew_refused_fail_closed(self):
        good = self.wasm.read_bytes(); bad = self.tmp / "skew.wasm"; bad.write_bytes(skew_module(good))
        self.assertNotEqual(bad.read_bytes(), good)
        v = run([str(self.verify), str(bad)], 120); self.assertNotEqual(v.returncode, 0)
        self.assertIn("arity mismatch", v.stdout + v.stderr)
        if shutil.which("wasmtime"):
            c = run([shutil.which("wasmtime"), "compile", "-W", "gc=y,function-references=y,tail-call=y", "-o", str(self.tmp / "bad.cwasm"), str(bad)], 300)
            self.assertNotEqual(c.returncode, 0)
if __name__ == "__main__":
    unittest.main()
