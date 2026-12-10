#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Goal 0037 w274-s6c: nested multi-capture closures + partial-application saturation in WasmGC.
Regression: a capturing local closure (eta-expanded PAP `\\e0 e1 -> f4 1 2 e0 e1`, or a let-bound
multi-capture `g`) passed as a higher-order argument to a saturated global (`apply2 g 3 4`) refused
`local closure captures locals (cannot lift)` -- float bails on value uses, Pap structs are not
funcrefs. Positive: real .hs -> StgToMstg -> MstgToWasmGc -> .wasm matches native under wasmtime
(306535; nested/deep captures, staged Pap saturation, held Pap). Negative: a callee that returns or
stores its function formal still refuses (no spec clone), truncated .wasm rejected by wasmtime."""
from __future__ import annotations
import os, shutil, subprocess, sys, tempfile, unittest
from pathlib import Path
sys.path.insert(0, str(Path(__file__).resolve().parent))
from _jvm_test_cache import cached_javac, find_banned_git_log_s
ROOT = Path(__file__).resolve().parents[2]; BUILD = ROOT / ".build/w274-s6c"
if Path("/usr/bin/clang").is_file(): os.environ["PATH"] = "/usr/bin:/bin:" + os.environ.get("PATH", "")
BIN = BUILD / "bin/ghc-stg-multitarget"; OBJ = BUILD / "obj"; WASMGC = ROOT / "native-hs/wasmgc"
POS = """module T where
{-# NOINLINE f4 #-}
f4 :: Int -> Int -> Int -> Int -> Int
f4 a b c d = a*1000 + b*100 + c*10 + d
{-# NOINLINE f5 #-}
f5 :: Int -> Int -> Int -> Int -> Int -> Int
f5 a b c d e = a*10000 + b*1000 + c*100 + d*10 + e
{-# NOINLINE mk #-}
mk :: Int -> Int -> Int -> Int -> Int -> Int
mk x y a b c = x*100000 + y*10000 + a*1000 + b*100 + c*10 + 7
{-# NOINLINE apply2 #-}
apply2 :: (Int -> Int -> Int) -> Int -> Int -> Int
apply2 f a b = f a b
{-# NOINLINE held #-}
held :: Int -> Int -> Int
held = f4 1 2
{-# NOINLINE probeA #-}
probeA :: Int -> Int -> Int -> Int
probeA x y z = let g a b = x*10000 + y*1000 + z*100 + a*10 + b
                   h c = let k d = g c d + x in k (c + y)
               in h 5
{-# NOINLINE probeM #-}
probeM :: Int -> Int -> Int -> Int
probeM x y z = let g a b = x*10000 + y*1000 + z*100 + a*10 + b in apply2 g 3 4
{-# NOINLINE probeJ #-}
probeJ :: Int -> Int -> Int
probeJ x y = let g a = \\b c -> x*10000 + y*1000 + a*100 + b*10 + c
                 h = g 3
             in h 4 5
{-# NOINLINE probeL #-}
probeL :: Int -> Int
probeL x = let g a = \\b -> \\c d -> x*100000 + a*10000 + b*1000 + c*100 + d*10 + 3
           in g 2 5 6 7
main :: IO ()
main = print (probeA 1 2 3 + f4 4 3 2 1 + apply2 (f4 1 2) 3 4 + probeM 1 2 3
  + apply2 (mk 1 2 3) 4 5 + (let p = f4 1 2 in let q = p 3 in q 4)
  + (let p = f5 1 in let q = p 2 3 in let r = q 4 in r 5) + held 3 4 + probeJ 1 2 + probeL 1)
"""
NEGRET = """module T where
{-# NOINLINE idF #-}
idF :: (Int -> Int) -> (Int -> Int)
idF f = f
main :: IO ()
main = print (let g a = a + a in idF g 21)
"""
NEGSTORE = """module T where
{-# NOINLINE twiceStore #-}
twiceStore :: (Int -> Int) -> Int -> Int
twiceStore f a = f a + (case [f] of { h:_ -> h a; [] -> 0 })
{-# NOINLINE probe #-}
probe :: Int -> Int
probe x = let g a = x*100 + a in twiceStore g 5
main :: IO ()
main = print (probe 1)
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
class W274S6cWasmgcClosureCaptureTriad(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        cls.ghc = pinned_ghc(); cls.wm = wasmtime()
        d = ROOT / ".build/w274s6c/javaprobe"; d.mkdir(parents=True, exist_ok=True); s = d / "Probe.java"; s.write_text("public class Probe {}\n", encoding="utf-8"); cached_javac([s])
        build_driver(cls.ghc); cls.tmp = Path(tempfile.mkdtemp(prefix="w274-s6c-")); cls.addClassCleanup(shutil.rmtree, cls.tmp, ignore_errors=True)
        cls.pos = drive_run(cls.ghc, cls.wm, cls.tmp, "pos", POS)
        cls.negret = drive_run(cls.ghc, cls.wm, cls.tmp, "negret", NEGRET, native=False)
        cls.negstore = drive_run(cls.ghc, cls.wm, cls.tmp, "negstore", NEGSTORE, native=False)
    def test_regression_higher_order_capture_saturates(self):
        src = (WASMGC / "MstgToWasmGc.hs").read_text(encoding="utf-8")
        for needle in ("papSpecs", "papSpecClone", "specFormalOk", "Note [Higher-order capture specialization in WasmGC]", "\\0spec$"):
            self.assertIn(needle, src)
        p = self.pos
        self.assertEqual(p["drive"].returncode, 0, (p["drive"].stdout + p["drive"].stderr)[-2000:])
        self.assertEqual(p["native"].stdout, "306535\n")
        self.assertEqual(p["compile"].returncode, 0, (p["compile"].stdout + p["compile"].stderr)[-1500:])
        self.assertEqual(p["wasmtime"].stdout, "306535\n0\n")
        self.assertEqual(find_banned_git_log_s([Path(__file__)]), [])
    def test_positive_wasmtime_matches_native(self):
        p = self.pos
        self.assertEqual((p["wasmtime"].returncode, p["wasmtime"].stdout), (0, p["native"].stdout + "0\n"))
    def test_negative_fail_closed(self):
        for p in (self.negret, self.negstore):
            self.assertNotEqual(p["drive"].returncode, 0)
            self.assertIn("refuse-wasmgc", p["drive"].stdout + p["drive"].stderr)
        good = self.pos["wasm"].read_bytes(); trunc = self.tmp / "trunc.wasm"; trunc.write_bytes(good[: len(good) // 2])
        self.assertNotEqual(run([self.wm, "compile", *FEATS, "-o", str(self.tmp / "trunc.cwasm"), str(trunc)], timeout=300).returncode, 0)
if __name__ == "__main__":
    unittest.main()
