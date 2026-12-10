#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Goal 0037 w275-s6c: capture-free mutual/self `letrec` float + bounded
`return_call_ref` trampoline census + multi-CAF one-shot init globals.
Regression: a local mutual pair capturing nothing (`evenF`/`oddF`) refused
`local closure captures locals (cannot lift)`; multi-use nullary CAFs
re-evaluated per use. Positive: real .hs -> StgToMstg -> MstgToWasmGc ->
.wasm verifies (WasmGcVerifier), wasmtime-compiles and matches native
(41; 500507; 40; 1; 124). Negative: a self-referential CAF traps on its
black-hole state instead of hanging, truncated .wasm is rejected."""
from __future__ import annotations
import os, shutil, subprocess, sys, tempfile, unittest
from pathlib import Path
sys.path.insert(0, str(Path(__file__).resolve().parent))
from _jvm_test_cache import cached_javac, find_banned_git_log_s
ROOT = Path(__file__).resolve().parents[2]; BUILD = ROOT / ".build/w275-s6c"
if Path("/usr/bin/clang").is_file(): os.environ["PATH"] = "/usr/bin:/bin:" + os.environ.get("PATH", "")
BIN = BUILD / "bin/ghc-stg-multitarget"; OBJ = BUILD / "obj"; WASMGC = ROOT / "native-hs/wasmgc"
VMOD = ["MstgToWasmGc.hs", "WasmGcHeapLowering.hs", "WasmGcVerifier.hs", "WasmGcBinaryWriter.hs"]
VHARNESS = """module Main where
import qualified Data.ByteString as BS
import System.Environment (getArgs); import System.Exit (exitFailure)
import WasmGcVerifier (verifyWasmGcBytes)
main :: IO ()
main = do (path:_) <- getArgs; bs <- BS.readFile path; case verifyWasmGcBytes bs of { Right _ -> putStrLn "VERIFY-OK"; Left err -> putStrLn err >> exitFailure }
"""
PRE = """{-# LANGUAGE MagicHash #-}
module T where
import GHC.Prim
import GHC.Internal.Int (Int(..))
"""
MUTUAL = PRE + """{-# NOINLINE probe #-}
probe :: Int
probe =
  let evenF (I# n) = case n <=# 0# of { 1# -> I# 0#; _ -> oddF (I# (n -# 1#)) }
      oddF (I# n) = case n <=# 0# of { 1# -> I# 1#; _ -> evenF (I# (n -# 1#)) }
  in case evenF (I# 200000#) of I# a -> case oddF (I# 200001#) of I# b -> I# (a +# b +# 41#)
main :: IO (); main = print probe
"""
SELFREE = PRE + """{-# NOINLINE probe #-}
probe :: Int -> Int; probe (I# x) =
  let go (I# n) (I# a) = case n <=# 0# of { 1# -> I# a; _ -> go (I# (n -# 1#)) (I# (a +# n)) }
  in case go (I# 1000#) (I# 0#) of I# r -> I# (r +# x)
main :: IO (); main = print (probe (I# 7#))
"""
MUTCAP = PRE + """{-# NOINLINE probe #-}
probe :: Int -> Int
probe (I# x) =
  let evenF (I# n) = case n <=# 0# of { 1# -> I# x; _ -> oddF (I# (n -# 1#)) }
      oddF (I# n) = case n <=# 0# of { 1# -> I# (x +# 1#); _ -> evenF (I# (n -# 1#)) }
  in evenF (I# 100000#)
main :: IO (); main = print (probe (I# 40#))
"""
TAILREF = PRE + """{-# NOINLINE evenF #-}
evenF :: (Int -> Int) -> Int -> Int; evenF f (I# n) = case n <=# 0# of { 1# -> I# 0#; _ -> f (I# (n -# 1#)) }
{-# NOINLINE oddF #-}
oddF :: Int -> Int; oddF (I# n) = case n <=# 0# of { 1# -> I# 1#; _ -> evenF oddF (I# (n -# 1#)) }
main :: IO (); main = print (evenF oddF (I# 200001#))
"""
CAFP = """module T where
cafA :: Int; cafA = 40
cafB :: Int; cafB = cafA + 2
main :: IO (); main = print (cafB + cafA + cafB)
"""
CAFLOOP = """module T where
cafLoop :: Int; cafLoop = cafLoop + 1
main :: IO (); main = print (cafLoop + cafLoop)
"""
def run(cmd, timeout=900): return subprocess.run(cmd, capture_output=True, text=True, timeout=timeout)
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
def wasm_tools():
    hits = sorted(Path("/nix/store").glob("*wasm-tools*/bin/wasm-tools"))
    return str(hits[0]) if hits else shutil.which("wasm-tools")
def build(ghc, name, srcs, incs, pkgs):
    out = BUILD / "bin" / name; obj = BUILD / "obj" / name
    out.parent.mkdir(parents=True, exist_ok=True); obj.mkdir(parents=True, exist_ok=True)
    if out.is_file() and out.stat().st_mtime >= max(Path(s).stat().st_mtime for s in srcs): return out
    r = run([ghc, "--make", "-O0", "-Wall", "-Werror", "-Wcompat", "-Wincomplete-uni-patterns", "-Wincomplete-record-updates", "-j2", "-threaded", "-rtsopts"] + [x for p in pkgs for x in ("-package", p)] + [f"-i{ROOT / d}" for d in incs] + ["-main-is", "Main"] + srcs + ["-outputdir", str(obj), "-o", str(out)], timeout=1800)
    assert r.returncode == 0, (r.stdout + r.stderr)[-3000:]
    return out
FEATS = ["-W", "gc=y,function-references=y,tail-call=y"]
def drive_run(ghc, wm, tmp, name, src):
    d = tmp / name; d.mkdir(parents=True, exist_ok=True); (d / "T.hs").write_text(src, encoding="utf-8")
    libdir = run([ghc, "--print-libdir"], 60).stdout.strip(); wasm = d / "prog.wasm"
    drive = run([str(BIN), "--ghc-libdir", libdir, "--target=wasm-gc", "--entry", "main", "--no-dmstg-lint", "-o", str(wasm), "-no-link", str(d / "T.hs")], timeout=600)
    out = {"drive": drive, "wasm": wasm, "dir": d}
    if drive.returncode == 0:
        nb = run([ghc, "-O0", "-main-is", "T", str(d / "T.hs"), "-o", str(d / "native")], timeout=600)
        out["native"] = run([str(d / "native")], 120) if nb.returncode == 0 else nb
        out["compile"] = run([wm, "compile", *FEATS, "-o", str(d / "prog.cwasm"), str(wasm)], timeout=300)
        out["wasmtime"] = run([wm, "run", *FEATS, "--invoke", "main", str(wasm)], timeout=120) if out["compile"].returncode == 0 else out["compile"]
    return out
class W275S6cWasmgcLetrecTailTriad(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        cls.ghc = pinned_ghc(); cls.wm = wasmtime()
        d = BUILD / "javaprobe"; d.mkdir(parents=True, exist_ok=True); s = d / "Probe.java"; s.write_text("public class Probe {}\n", encoding="utf-8"); cached_javac([s])
        (BUILD / "VerifyMain.hs").write_text(VHARNESS, encoding="utf-8")
        cls.verify = build(cls.ghc, "verify-harness", [str(BUILD / "VerifyMain.hs")] + [str(WASMGC / m) for m in VMOD], ["native-hs/wasmgc", "native-hs/mstg", "native-hs/clr", "native-hs/codegen", "native-hs/jstg", "native-hs/llvm", "native-hs/declscc"], ["base", "bytestring", "containers"])
        build(cls.ghc, "ghc-stg-multitarget", [str(ROOT / "native-hs/mstg/StgMultiTargetDriver.hs")] + [str(WASMGC / m) for m in VMOD], ["native-hs/mstg", "native-hs/clr", "native-hs/codegen", "native-hs/jstg", "native-hs/llvm", "native-hs/wasmgc", "native-hs/declscc", "native-hs/driver", "native-hs/plan", "native-hs/native-cli", "native-hs/frontend-tools", "native-hs/ghcd"], ["ghc", "ghc-boot", "base", "bytestring", "containers", "directory", "filepath", "process", "unix", "array"])
        cls.tmp = Path(tempfile.mkdtemp(prefix="w275-s6c-")); cls.addClassCleanup(shutil.rmtree, cls.tmp, ignore_errors=True)
        cls.progs = {n: drive_run(cls.ghc, cls.wm, cls.tmp, n, s) for n, s in [("mutual", MUTUAL), ("selfree", SELFREE), ("mutcap", MUTCAP), ("tailref", TAILREF), ("cafp", CAFP), ("cafloop", CAFLOOP)]}
    def test_regression_letrec_caf_compile(self):
        src = (WASMGC / "MstgToWasmGc.hs").read_text(encoding="utf-8")
        for needle in ("Capture-free mutual letrec in WasmGC", "Bounded tail bounces in WasmGC", "Multi-CAF one-shot init globals in WasmGC", "cafForceSeq", "checkTailBounceSites", "returnCallRefIdxsInInstrs"):
            self.assertIn(needle, src)
        cbsrc = (WASMGC / "WasmGcCallbackTable.hs").read_text(encoding="utf-8")
        for needle in ("TailBounce", "maxTailBounces", "checkTailBounceSites", "Bounded tail bounces in WasmGC"):
            self.assertIn(needle, cbsrc)
        for name, p in self.progs.items():
            self.assertEqual(p["drive"].returncode, 0, (name, p["drive"].stdout + p["drive"].stderr)[-2000:])
            self.assertEqual(p["wasm"].read_bytes()[:4], b"\x00asm")
        self.assertEqual(find_banned_git_log_s([Path(__file__)]), [])
    def test_positive_verify_wasmtime_matches_native(self):
        for name in ("mutual", "selfree", "mutcap", "tailref", "cafp"):
            p = self.progs[name]
            v = run([str(self.verify), str(p["wasm"])], 120)
            self.assertEqual((v.returncode, v.stdout.strip()), (0, "VERIFY-OK"), (name, v.stdout + v.stderr))
            self.assertEqual(p["compile"].returncode, 0, (name, p["compile"].stdout + p["compile"].stderr)[-1500:])
            self.assertEqual((p["wasmtime"].returncode, p["wasmtime"].stdout), (0, p["native"].stdout + "0\n"), (name, p["wasmtime"].stderr[-1000:]))
        wt = wasm_tools()
        if wt:
            self.assertIn("return_call $", run([wt, "print", str(self.progs["mutual"]["wasm"])], 120).stdout)
            self.assertIn("return_call_ref", run([wt, "print", str(self.progs["tailref"]["wasm"])], 120).stdout)
            cafprint = run([wt, "print", str(self.progs["cafp"]["wasm"])], 120).stdout
            self.assertGreaterEqual(cafprint.count("(global"), 4)
            self.assertIn("global.set", cafprint)
    def test_negative_fail_closed(self):
        loop = self.progs["cafloop"]
        self.assertEqual(loop["compile"].returncode, 0, (loop["compile"].stdout + loop["compile"].stderr)[-1500:])
        self.assertNotEqual(loop["wasmtime"].returncode, 0)
        good = self.progs["cafp"]["wasm"].read_bytes(); trunc = self.tmp / "trunc.wasm"; trunc.write_bytes(good[: len(good) // 2])
        self.assertNotEqual(run([str(self.verify), str(trunc)], 120).returncode, 0)
if __name__ == "__main__":
    unittest.main()
