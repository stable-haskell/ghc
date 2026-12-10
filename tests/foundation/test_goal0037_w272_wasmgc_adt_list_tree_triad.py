#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Goal 0037 w272-s6b: multi-module recursive ADTs, seq, wide ctors.
Regression: Lib-defined Tree/Lst/Wide(20) used from Main plus seq
forcing refused before. Positive: .hs -> MSTG -> WasmGC verifies,
wasmtime matches native oracle. Negative: truncated/mutated wasm
and a non-Int print fail closed."""
from __future__ import annotations
import shutil, subprocess, sys, tempfile, unittest
from pathlib import Path
sys.path.insert(0, str(Path(__file__).resolve().parent))
from _jvm_test_cache import find_banned_git_log_s
ROOT = Path(__file__).resolve().parents[2]; BUILD = ROOT / ".build/w272-s6b"
BIN = BUILD / "bin/ghc-stg-multitarget"; OBJ = BUILD / "obj"; WASMGC = ROOT / "native-hs/wasmgc"
VMOD = ["MstgToWasmGc.hs", "WasmGcHeapLowering.hs", "WasmGcVerifier.hs", "WasmGcBinaryWriter.hs"]
ICONV = sorted(Path("/nix/store").glob("*libiconv-113/lib")); LINK = [f"-optl-L{ICONV[0]}"] if ICONV else []
W20 = " ".join(str(i) for i in range(1, 21)); WIDS = " ".join(chr(97 + i) for i in range(20)); WSUM = " + ".join(WIDS.split()); WINTS = " ".join(["Int"] * 20)
def subst(s): return s.replace("@WINTS@", WINTS).replace("@WIDS@", WIDS).replace("@WSUM@", WSUM).replace("@W20@", W20)
LIB = subst("""module Lib where
data Tree = Leaf Int | Node Tree Int Tree
data Lst = Nil | Cons Int Lst
data Wide = Wide @WINTS@
{-# NOINLINE sumTree #-}
sumTree :: Tree -> Int
sumTree (Leaf n) = n
sumTree (Node l n r) = sumTree l + n + sumTree r
{-# NOINLINE sumLst #-}
sumLst :: Lst -> Int
sumLst Nil = 0
sumLst (Cons x xs) = x + sumLst xs
{-# NOINLINE sumWide #-}
sumWide :: Wide -> Int
sumWide (Wide @WIDS@) = @WSUM@
""")
MAIN = subst("""module App where
import Lib
{-# NOINLINE forced #-}
forced :: Tree -> Int
forced t = seq (Node (Leaf 0) 0 (Leaf 0)) (seq t (sumTree t + sumLst (Cons 3 (Cons 4 Nil)) + sumWide (Wide @W20@)))
main :: IO ()
main = print (seq (6 * 7 :: Int) (forced (Node (Leaf 1) 2 (Node (Leaf 4) 8 (Leaf 16)))))
""")
P2 = subst("""module T where
data One = One @WINTS@
{-# NOINLINE sumOne #-}
sumOne :: One -> Int
sumOne (One @WIDS@) = @WSUM@
main :: IO ()
main = print (seq (sumOne (One @W20@)) (sumOne (One @W20@)))
""")
BAD = "module T where\nmain :: IO ()\nmain = print True\n"
VHARNESS = """module Main where
import qualified Data.ByteString as BS
import System.Environment (getArgs); import System.Exit (exitFailure)
import WasmGcVerifier (verifyWasmGcBytes)
main :: IO ()
main = do (path:_) <- getArgs; bs <- BS.readFile path; case verifyWasmGcBytes bs of { Right _ -> putStrLn "VERIFY-OK"; Left err -> putStrLn err >> exitFailure }
"""
def run(cmd, timeout=900, cwd=None):
    return subprocess.run(cmd, capture_output=True, text=True, timeout=timeout, cwd=cwd)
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
    incs = [ROOT / f"native-hs/{d}" for d in ("mstg", "clr", "codegen", "jstg", "llvm", "wasmgc", "declscc")]
    pkgs = ["ghc", "ghc-boot", "base", "bytestring", "containers", "directory", "filepath", "process", "unix", "array"]
    r = run([ghc, "--make", "-O0", "-Wall", "-Werror", "-j4", "-threaded", "-rtsopts"]
            + [x for p in pkgs for x in ("-package", p)] + [f"-i{d}" for d in incs]
            + LINK + ["-main-is", "Main", str(srcs[0]), "-outputdir", str(OBJ), "-o", str(BIN)], timeout=1800)
    assert r.returncode == 0, (r.stdout + r.stderr)[-3000:]
def build_verifier(ghc):
    out = BUILD / "verify-harness"; obj = BUILD / "vobj"; src = BUILD / "vsrc"
    obj.mkdir(parents=True, exist_ok=True); src.mkdir(parents=True, exist_ok=True)
    (src / "VerifyMain.hs").write_text(VHARNESS, encoding="utf-8")
    if out.is_file() and out.stat().st_mtime >= max((src / "VerifyMain.hs").stat().st_mtime, *[(WASMGC / m).stat().st_mtime for m in VMOD]): return out
    r = run([ghc, "--make", "-O0", "-Wall", "-Werror", "-threaded", "-package", "base",
             "-package", "bytestring", "-package", "containers", "-i" + str(WASMGC),
             ] + LINK + ["-main-is", "Main", str(src / "VerifyMain.hs"), "-outputdir", str(obj), "-o", str(out)], timeout=900)
    assert r.returncode == 0, (r.stdout + r.stderr)[-3000:]
    return out
FEATS = ["-W", "gc=y,function-references=y,tail-call=y"]
def drive_run(ghc, wm, tmp, name, files, mainmod="Main"):
    d = tmp / name; d.mkdir(parents=True, exist_ok=True)
    for fn, src in files.items(): (d / fn).write_text(src, encoding="utf-8")
    libdir = run([ghc, "--print-libdir"], 60).stdout.strip(); wasm = d / "prog.wasm"
    srcs = [str(d / fn) for fn in files]
    drive = run([str(BIN), "--ghc-libdir", libdir, "--target=wasm-gc", "--entry", "main", "--no-dmstg-lint", "-o", str(wasm), "-no-link"] + srcs, timeout=600, cwd=str(d))
    out = {"drive": drive, "wasm": wasm, "dir": d}
    if drive.returncode == 0:
        nb = run([ghc, "-O0", "-main-is", mainmod] + LINK + [str(d / (mainmod + ".hs")), "-o", str(d / "native")], timeout=600, cwd=str(d))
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
class W272S6bWasmGcAdtListTreeTriad(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        cls.ghc = pinned_ghc(); cls.wm = wasmtime(); build_driver(cls.ghc); cls.verify = build_verifier(cls.ghc)
        cls.tmp = Path(tempfile.mkdtemp(prefix="w272-s6b-"))
        cls.p1 = drive_run(cls.ghc, cls.wm, cls.tmp, "p1", {"Lib.hs": LIB, "App.hs": MAIN}, mainmod="App")
        cls.p2 = drive_run(cls.ghc, cls.wm, cls.tmp, "p2", {"T.hs": P2}, mainmod="T")
        cls.p3 = drive_run(cls.ghc, cls.wm, cls.tmp, "p3", {"T.hs": BAD}, mainmod="T")
    def test_regression_multimodule_seq_wide_compiles(self):
        for p in (self.p1, self.p2):
            self.assertEqual(p["drive"].returncode, 0, (p["drive"].stdout + p["drive"].stderr)[-2500:])
            self.assertEqual(p["wasm"].read_bytes()[:4], b"\x00asm")
        src = (WASMGC / "MstgToWasmGc.hs").read_text(encoding="utf-8")
        for needle in ("cmpPrintInt", "isTyconConSort", "Note [Constructor scrutinee sorts in WasmGC]"):
            self.assertIn(needle, src)
        self.assertEqual(find_banned_git_log_s([Path(__file__)]), [])
    def test_positive_verify_wasmtime_matches_native(self):
        self.assertEqual(self.p1["native"].stdout, "248\n"); self.assertEqual(self.p2["native"].stdout, "210\n")
        for p in (self.p1, self.p2):
            v = run([str(self.verify), str(p["wasm"])], 120)
            self.assertEqual((v.returncode, v.stdout.strip()), (0, "VERIFY-OK"), v.stdout + v.stderr)
            self.assertEqual(p["compile"].returncode, 0, (p["compile"].stdout + p["compile"].stderr)[-1500:])
            self.assertEqual((p["wasmtime"].returncode, p["wasmtime"].stdout), (0, p["native"].stdout + "0\n"), p["wasmtime"].stderr[-1000:])
    def test_negative_fail_closed(self):
        good = self.p1["wasm"].read_bytes()
        trunc = self.tmp / "trunc.wasm"; trunc.write_bytes(good[: len(good) // 2])
        self.assertNotEqual(run([str(self.verify), str(trunc)], 120).returncode, 0)
        mut = self.tmp / "mut.wasm"; mut.write_bytes(mutate_bounds(good)); self.assertNotEqual(mut.read_bytes(), good)
        v = run([str(self.verify), str(mut)], 120); self.assertNotEqual(v.returncode, 0)
        self.assertIn("out of range", v.stdout + v.stderr)
        self.assertNotEqual(self.p3["drive"].returncode, 0)
        self.assertIn("Int Show dictionary", self.p3["drive"].stdout + self.p3["drive"].stderr)
if __name__ == "__main__":
    unittest.main()
