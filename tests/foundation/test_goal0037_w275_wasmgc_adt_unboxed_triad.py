#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Goal 0037 w275-s6a: boxed Eq/Ord/negate + sparse ADT ref.test dispatch.
Regression: boxed Double/Float literal patterns (via ==), Int/Word/Char
guards ((if n < 3 ...) + 5 thunk cases) and negate refused as unknown
function / case alternatives disagree. Positive: multi-constructor
Double#-field ADT + sparse Quad case verifies, wasmtime-matches native
(18734). Negative: Integer Eq, truncated/mutated wasm fail closed."""
from __future__ import annotations
import shutil, subprocess, sys, tempfile, unittest
from pathlib import Path
sys.path.insert(0, str(Path(__file__).resolve().parent))
from _jvm_test_cache import find_banned_git_log_s
ROOT = Path(__file__).resolve().parents[2]; BUILD = ROOT / ".build/w275-s6a"
BIN = BUILD / "bin/ghc-stg-multitarget"; OBJ = BUILD / "obj"; WASMGC = ROOT / "native-hs/wasmgc"
VMOD = ["MstgToWasmGc.hs", "WasmGcAst.hs", "WasmGcHeapLowering.hs", "WasmGcVerifier.hs", "WasmGcBinaryWriter.hs"]
ICONV = sorted(Path("/nix/store").glob("*libiconv-113/lib")); LINK = [f"-optl-L{ICONV[0]}"] if ICONV else []
SRC = """{-# LANGUAGE MagicHash #-}
module T where
import GHC.Exts
import GHC.Word (Word)
import GHC.Types (Int(..))
data Shape = Circle Double# | Rect Double# Double# | Point
data Quad = Qa | Qb | Qc | Qd
{-# NOINLINE classify #-}
classify :: Shape -> Int
classify (Circle r) = if D# r > 2.0 then 40 else 10
classify (Rect w h) = if D# (w *## h) == 12.0 then 18 else 1
classify Point = negate (5 :: Int)
{-# NOINLINE rank #-}
rank :: Quad -> Int
rank Qa = 1
rank Qc = 3
rank s = case s of { Qb -> 2; Qd -> 4 }
{-# NOINLINE fDouble #-}
fDouble :: Double -> Int
fDouble d = case d of { 1.5 -> 7; _ -> 8 }
{-# NOINLINE fFloat #-}
fFloat :: Float -> Int
fFloat x = (case x of { 2.5 -> 7; _ -> 8 }) + (if x < 2.0 then 70 else 0)
{-# NOINLINE fWord #-}
fWord :: Word -> Int
fWord w = (if w < 3 then 1 else 0) + (if w == 3 then 10 else 0) + (if w > 3 then 100 else 0)
{-# NOINLINE fChar #-}
fChar :: Char -> Int
fChar c = (if c < 'z' then 1 else 0) + (if c == 'a' then 10 else 0) + (if c >= 'a' then 100 else 0)
{-# NOINLINE fInt #-}
fInt :: Int -> Int
fInt n = (if n < 3 then 1 else 0) + (if n == 2 then 10 else 0) + (if n >= 2 then 100 else 0) + (if n /= 2 then 1000 else 0)
{-# NOINLINE fNeg #-}
fNeg :: Int -> Double -> Int
fNeg n d = negate n + (if negate d < 0.0 then 5 else 0)
main :: IO ()
main = print (classify (Circle 3.0##) + classify (Rect 3.0## 4.0##) + classify Point + fDouble 1.5 + fDouble 2.5 * 10 + fFloat 2.5 + fFloat 1.5 * 10 + fWord 3 + fWord 9 * 10 + fWord 1 * 100 + fChar 'a' + fChar 'z' * 10 + fInt 2 + fInt 5 * 10 + negate (3 :: Int) + negate (-10 :: Int) + fNeg 3 (-2.5) + fNeg (-10) 1.5 * 10 + rank Qa + rank Qb * 10 + rank Qc * 100 + rank Qd * 1000)
"""
NEG = "module T where\nf :: Integer -> Int\nf n = if n == 3 then 1 else 0\nmain :: IO ()\nmain = print (f 3)\n"
VHARNESS = """module Main where
import qualified Data.ByteString as BS
import System.Environment (getArgs); import System.Exit (exitFailure)
import WasmGcVerifier (verifyWasmGcBytes)
main :: IO ()
main = do (path:_) <- getArgs; bs <- BS.readFile path; case verifyWasmGcBytes bs of { Right _ -> putStrLn "VERIFY-OK"; Left err -> putStrLn err >> exitFailure }
"""
def run(cmd, timeout=900, cwd=None): return subprocess.run(cmd, capture_output=True, text=True, timeout=timeout, cwd=cwd)
def pinned_ghc():
    cands = ([Path(shutil.os.environ["PINNED_GHC"])] if "PINNED_GHC" in shutil.os.environ else []) + sorted(Path("/nix/store").glob("*ghc-jvm-native-oracle-9.14/bin/ghc")) + ([Path(shutil.which("ghc"))] if shutil.which("ghc") else [])
    for cand in cands:
        if cand.is_file() and "9.14" in run([str(cand), "--version"], 60).stdout: return str(cand)
    raise AssertionError("pinned GHC 9.14 not found")
def wasmtime():
    hits = sorted(Path("/nix/store").glob("*wasmtime*/bin/wasmtime")); w = shutil.which("wasmtime") or (str(hits[0]) if hits else None); assert w, "wasmtime not found"; return w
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
def drive_run(ghc, wm, tmp, name, src):
    d = tmp / name; d.mkdir(parents=True, exist_ok=True); (d / "T.hs").write_text(src, encoding="utf-8")
    libdir = run([ghc, "--print-libdir"], 60).stdout.strip(); wasm = d / "prog.wasm"
    drive = run([str(BIN), "--ghc-libdir", libdir, "--target=wasm-gc", "--entry", "main", "--no-dmstg-lint", "-o", str(wasm), "-no-link", str(d / "T.hs")], timeout=600, cwd=str(d))
    out = {"drive": drive, "wasm": wasm, "dir": d}
    if drive.returncode == 0:
        nb = run([ghc, "-O0", "-main-is", "T"] + LINK + [str(d / "T.hs"), "-o", str(d / "native")], timeout=600, cwd=str(d))
        out["native"] = run([str(d / "native")], 120) if nb.returncode == 0 else nb
        comp = run([wm, "compile", *FEATS, "-o", str(d / "prog.cwasm"), str(wasm)], timeout=300); out["compile"] = comp
        out["wasmtime"] = run([wm, "run", *FEATS, "--invoke", "main", str(wasm)], timeout=120) if comp.returncode == 0 else comp
    return out
def mutate_bounds(data):
    for i in range(len(data) - 2):
        if data[i] == 0xFB and data[i + 1] == 0x00 and data[i + 2] < 0x80 and data[i + 2] != 0x7E:
            mut = bytearray(data); mut[i + 2] = 0x7E; return bytes(mut)
    raise AssertionError("no single-byte struct.new operand found")
class W275S6aWasmGcAdtUnboxedTriad(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        cls.ghc = pinned_ghc(); cls.wm = wasmtime(); build_driver(cls.ghc); cls.verify = build_verifier(cls.ghc)
        cls.tmp = Path(tempfile.mkdtemp(prefix="w275-s6a-"))
        cls.p1 = drive_run(cls.ghc, cls.wm, cls.tmp, "p1", SRC)
        cls.pneg = drive_run(cls.ghc, cls.wm, cls.tmp, "pneg", NEG)
    def test_regression_boxed_cmp_negate_sparse_ref_test(self):
        p = self.p1
        self.assertEqual(p["drive"].returncode, 0, (p["drive"].stdout + p["drive"].stderr)[-2500:])
        self.assertEqual(p["wasm"].read_bytes()[:4], b"\x00asm")
        src = (WASMGC / "MstgToWasmGc.hs").read_text(encoding="utf-8")
        for needle in ("cmpBoxedCmpOp", "cmpNumNegateOp", "isCmpOpIdent", "caseResultsFor", "I_RefTest (concreteRefType cidx)", "Note [Boxed Eq/Ord and negate in WasmGC]", "Note [Non-tail case results in WasmGC]"):
            self.assertIn(needle, src)
        self.assertIn("concreteRefType", (WASMGC / "WasmGcAst.hs").read_text(encoding="utf-8"))
        wasm = p["wasm"].read_bytes()
        for pat in (b"\xfb\x00", b"\xfb\x18", b"\xfb\x14"):
            self.assertIn(pat, wasm)
        self.assertEqual(find_banned_git_log_s([Path(__file__)]), [])
    def test_positive_verify_wasmtime_matches_native(self):
        p = self.p1
        self.assertEqual(p["native"].stdout, "18734\n")
        v = run([str(self.verify), str(p["wasm"])], 120)
        self.assertEqual((v.returncode, v.stdout.strip()), (0, "VERIFY-OK"), v.stdout + v.stderr)
        self.assertEqual(p["compile"].returncode, 0, (p["compile"].stdout + p["compile"].stderr)[-1500:])
        self.assertEqual((p["wasmtime"].returncode, p["wasmtime"].stdout), (0, "18734\n0\n"), p["wasmtime"].stderr[-1000:])
    def test_negative_fail_closed(self):
        self.assertNotEqual(self.pneg["drive"].returncode, 0)
        self.assertIn("refuse-wasmgc", self.pneg["drive"].stdout + self.pneg["drive"].stderr)
        good = self.p1["wasm"].read_bytes()
        trunc = self.tmp / "trunc.wasm"; trunc.write_bytes(good[: len(good) // 2])
        self.assertNotEqual(run([str(self.verify), str(trunc)], 120).returncode, 0)
        mut = self.tmp / "mut.wasm"; mut.write_bytes(mutate_bounds(good)); self.assertNotEqual(mut.read_bytes(), good)
        v = run([str(self.verify), str(mut)], 120); self.assertNotEqual(v.returncode, 0)
        self.assertIn("out of range", v.stdout + v.stderr)
if __name__ == "__main__":
    unittest.main()
