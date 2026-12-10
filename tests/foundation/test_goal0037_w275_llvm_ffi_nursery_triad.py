# SPDX-License-Identifier: Apache-2.0  # Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Goal 0037 w275-s10c triad: LLVM C-FFI & closure-nursery bounds (Cmm lane).

Regression: safe/unsafe *static* ccall must lower through LlvmBitcodeDriver
to verified bitcode (safe bracketed by suspendThread/resumeThread, unsafe
direct), closure allocation must keep the stg_gc_* nursery slow path, and
the resolved target triple must stay pinned in the emitted module.
Positive (+): Safe.hs (safe+unsafe abs, 200k-cell nursery churn) verifies
with opt, is deterministic, links and runs byte-identical to native GHC.
Negative (-): dynamic ccall (runtime FunPtr) and foreign import prim are
refused fail-closed by the driver (nonzero exit, no .bc emitted); a
truncated .bc fails opt verification.
"""
from __future__ import annotations
import glob, os, re, shutil, subprocess, tempfile, unittest
from pathlib import Path
ROOT = Path(__file__).resolve().parents[2]
SAFE_HS = '''{-# LANGUAGE ForeignFunctionInterface #-}
module Main (main) where
import Foreign.C.Types
foreign import ccall unsafe "abs" c_abs :: CInt -> CInt
foreign import ccall safe "abs" c_abs_safe :: CInt -> CInt
buildList :: Int -> [Int]
buildList 0 = []
buildList n = n : buildList (n - 1)
sumL :: [Int] -> Int -> Int
sumL [] a = a
sumL (x : xs) a = sumL xs (a + x)
main :: IO ()
main = do print (c_abs (-42)); print (c_abs_safe (-42)); print (sumL (buildList 200000) 0)'''
DYN_HS = '''{-# LANGUAGE ForeignFunctionInterface #-}
module Dyn (main, runDyn) where
import Foreign.C.Types
import Foreign.Ptr
foreign import ccall "dynamic" dynWrap :: FunPtr (CInt -> CInt) -> CInt -> CInt
{-# NOINLINE runDyn #-}
runDyn :: FunPtr (CInt -> CInt) -> CInt -> CInt
runDyn p x = dynWrap p x
foreign import ccall "&abs" c_abs_ptr :: FunPtr (CInt -> CInt)
main :: IO ()
main = print (runDyn c_abs_ptr (-7))'''
PRIM_HS = '''{-# LANGUAGE ForeignFunctionInterface, MagicHash, GHCForeignImportPrim, UnliftedFFITypes #-}
module Prim (main) where
import GHC.Exts
foreign import prim "prim_add" primAdd :: Int32# -> Int32# -> Int32#
main :: IO ()
main = print (case int32ToInt# (primAdd (intToInt32# 40#) (intToInt32# 2#)) of r -> I# r)'''
EXPECTED = b"42\n42\n20000100000\n"
def _run(a, t=600, env=None):
    return subprocess.run(a, stdout=subprocess.PIPE, stderr=subprocess.STDOUT, timeout=t, cwd=str(ROOT), env=env)
def _glob(pat, name):
    hits = sorted(glob.glob(pat))
    for h in hits:
        if Path(h).is_file(): return h
    return shutil.which(name)
def _ghc() -> str:
    c = _glob("/nix/store/*-ghc-jvm-native-oracle-9.14/bin/ghc", "ghc")
    if c and "9.14" in _run([c, "--version"], 60).stdout.decode(): return c
    raise unittest.SkipTest("no pinned GHC 9.14 oracle")
def _tool(name: str) -> str:
    c = _glob(f"/nix/store/*-llvm-21.1.8/bin/{name}", name)
    if c: return c
    raise unittest.SkipTest(name)
class W275LlvmFfiNurseryTriad(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        cls.ghc, cls.clang = _ghc(), _glob("/nix/store/*-clang-wrapper-21.1.8/bin/clang", "clang")
        if not cls.clang: raise unittest.SkipTest("no pinned clang")
        cls.opt, cls.dis = _tool("opt"), _tool("llvm-dis")
        cls.work = Path(tempfile.mkdtemp(prefix="w275-s10c-"))
        for src, name in ((SAFE_HS, "Main.hs"), (DYN_HS, "Dyn.hs"), (PRIM_HS, "Prim.hs")):
            (cls.work / name).write_text(src)
        # -Wall -Werror Cabal-equivalent: the tree builds this driver via
        # ghc --make (Makefile check-llvm-bitcode-build); no .cabal exists.
        cls.drv = cls.work / "llvm-bitcode-driver"
        p = _run([cls.ghc, "-O1", "-Wall", "-Werror", "-Wcompat", "-Wincomplete-uni-patterns",
                  "-Wincomplete-record-updates", "-package", "ghc", "-inative-hs/llvm", "--make",
                  "native-hs/llvm/LlvmBitcodeDriver.hs", "-outputdir", str(cls.work / "obj"),
                  "-o", str(cls.drv)], 900)
        assert p.returncode == 0, p.stdout.decode()[-3000:]
    @classmethod
    def tearDownClass(cls):
        shutil.rmtree(cls.work, ignore_errors=True)
    def _drive(self, mod: str, tag: str) -> tuple[subprocess.CompletedProcess, Path]:
        out = self.work / f"out-{tag}"; shutil.rmtree(out, ignore_errors=True)
        p = _run([str(self.drv), "--clang-bin", self.clang, "--ghc-bin", self.ghc,
                  "--bitcode-out", str(out), "-O1", str(self.work / f"{mod}.hs")], 600)
        return p, out / f"{mod}.bc"
    def test_regression_static_ccall_bracket_triple_and_nursery_slowpath(self):
        p, bc = self._drive("Main", "safe1"); self.assertEqual(p.returncode, 0, p.stdout.decode()[-2000:])
        self.assertTrue(bc.read_bytes().startswith(b"BC\xc0\xde"))
        dis = _run([self.dis, str(bc), "-o", "-"], 120); self.assertEqual(dis.returncode, 0, dis.stdout.decode()[-2000:])
        ir = dis.stdout.decode()
        m = re.search(r'target triple = "([^"]+)"', ir); self.assertIsNotNone(m)
        self.assertRegex(m.group(1), r"^[^-\s]+-[^-\s]+-[^-\s]+", "pinned triple malformed")
        # Safe static ccall: exactly one suspend/resume bracket around @abs.
        self.assertEqual(ir.count("call ptr @suspendThread"), 1); self.assertEqual(ir.count("call ptr @resumeThread"), 1)
        s, a, r = ir.index("call ptr @suspendThread"), ir.index("bitcast ptr @abs"), ir.index("call ptr @resumeThread")
        self.assertLess(s, a); self.assertLess(a, r)
        # Unsafe static ccall lowers direct: a second @abs bitcast exists.
        self.assertGreaterEqual(ir.count("bitcast ptr @abs"), 2)
        # Closure nursery heap-overflow slow path survives lowering.
        self.assertIn("@stg_gc_unpt_r1", ir)
        p2, bc2 = self._drive("Main", "safe2"); self.assertEqual(p2.returncode, 0, p2.stdout.decode()[-2000:])
        self.assertEqual(bc2.read_bytes(), bc.read_bytes(), "bitcode emission not deterministic")
        self.bc = bc
    def test_positive_verify_link_and_native_parity(self):
        bc = getattr(self, "bc", None) or self.work / "out-safe1" / "Main.bc"
        if not bc.exists():
            p0, bc = self._drive("Main", "safe1"); self.assertEqual(p0.returncode, 0, p0.stdout.decode()[-2000:])
        p = _run([self.opt, "-passes=verify", "-disable-output", str(bc)], 180)
        self.assertEqual(p.returncode, 0, p.stdout.decode()[-2000:])
        obj, app = self.work / "Main.o", self.work / "target"
        p = _run([self.clang, "-O2", "-Wno-override-module", "-c", str(bc), "-o", str(obj)], 300)
        self.assertEqual(p.returncode, 0, p.stdout.decode()[-2000:])
        strip = "-Wl,-dead_strip" if os.uname().sysname == "Darwin" else "-Wl,--gc-sections"
        p = _run([self.ghc, "-O2", str(obj), "-o", str(app), "-optl" + strip], 300)
        self.assertEqual(p.returncode, 0, p.stdout.decode()[-2000:])
        got = _run([str(app)], 120); self.assertEqual(got.returncode, 0, got.stdout.decode()[-1000:])
        self.assertEqual(got.stdout, EXPECTED)
        nat = self.work / "native"
        p = _run([self.ghc, "-O1", "-o", str(nat), str(self.work / "Main.hs"),
                  "-outputdir", str(self.work / "ghc-obj")], 300)
        self.assertEqual(p.returncode, 0, p.stdout.decode()[-2000:])
        self.assertEqual(_run([str(nat)], 120).stdout, EXPECTED)
    def test_negative_dynamic_and_prim_refused(self):
        if not (self.work / "out-safe1" / "Main.bc").exists():
            p0, _ = self._drive("Main", "safe1"); self.assertEqual(p0.returncode, 0, p0.stdout.decode()[-2000:])
        for mod in ("Dyn", "Prim"):
            p, bc = self._drive(mod, mod.lower())
            self.assertNotEqual(p.returncode, 0, f"{mod} accepted:\n{p.stdout.decode()[-2000:]}")
            self.assertIn("foreign call refused", p.stdout.decode())
            self.assertFalse(bc.exists(), f"{mod}: partial .bc emitted on refusal")
        bad = self.work / "trunc.bc"; bad.write_bytes((self.work / "out-safe1" / "Main.bc").read_bytes()[:64])
        self.assertNotEqual(_run([self.opt, "-passes=verify", "-disable-output", str(bad)], 120).returncode, 0)
if __name__ == "__main__": unittest.main()
