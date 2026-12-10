# SPDX-License-Identifier: Apache-2.0  # Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Goal 0037 w277-s10c triad: LLVM target triple/datalayout pinning.

Regression: a pinned triple paired with the other target's datalayout (or a
malformed triple) encoded silently before the pin; the writer now refuses.
Positive (+): aarch64-apple-darwin and x86_64-linux-gnu each emit their exact
pinned datalayout deterministically (empty layout is filled with the pin) and
llvm-dis shows the exact pair. Negative (-): swapped layouts, malformed
triples and garbage layouts are refused; the driver queries clang with an
explicit --target and refuses a layout differing from the pin.
"""
from __future__ import annotations
import glob, os, shutil, subprocess, tempfile, unittest
from pathlib import Path
ROOT = Path(__file__).resolve().parents[2]
CACHE = ROOT / ".build" / "w277-llvm-triple"
ARM = ("aarch64-apple-darwin",
       "e-m:o-p270:32:32-p271:32:32-p272:64:64-i64:64-i128:128-n32:64-S128-Fn32")
X86 = ("x86_64-linux-gnu",
       "e-m:e-p270:32:32-p271:32:32-p272:64:64-i64:64-i128:128-f80:128-n8:16:32:64-S128")
HARNESS_HS = r'''
module Main (main) where
import Control.Exception (ErrorCall, evaluate, try)
import LlvmBitcodeAst (LlvmModule (..))
import LlvmBitcodeWriter (encodeModule)
import System.Environment (getArgs)
import System.Exit (exitFailure)
import qualified Data.ByteString as BS
main :: IO ()
main = do
  args <- getArgs
  case args of
    [triple, layout, outp] -> do
      let m = LlvmModule triple layout "pin-src" [] [] [] False
      r <- try (evaluate (BS.length (encodeModule m))) :: IO (Either ErrorCall Int)
      case r of
        Left e -> putStrLn ("REFUSED: " ++ show e) >> exitFailure
        Right _ -> BS.writeFile outp (encodeModule m) >> putStrLn "WROTE"
    _ -> putStrLn "usage: triple layout out.bc" >> exitFailure
'''
_BUILT: dict[str, str] = {}
def _run(a, t=600): return subprocess.run(a, stdout=subprocess.PIPE, stderr=subprocess.STDOUT, timeout=t, cwd=str(ROOT))
def _ghc() -> str:
    cands = [os.environ.get("PINNED_GHC"), shutil.which("ghc")] + sorted(glob.glob("/nix/store/*-ghc-9.14*/bin/ghc"))
    for c in cands:
        if c and Path(c).is_file() and "9.14" in _run([c, "--version"], 60).stdout.decode(): return c
    raise unittest.SkipTest("no pinned GHC 9.14")
def _tool(n: str) -> str:
    for d in sorted(glob.glob("/nix/store/*-llvm-21*/bin")):
        if (Path(d) / n).is_file(): return str(Path(d) / n)
    return shutil.which(n) or (_ for _ in ()).throw(unittest.SkipTest(n))
def _harness() -> Path:
    if "h" not in _BUILT:
        obj = CACHE / "obj"; obj.mkdir(parents=True, exist_ok=True); (CACHE / "bin").mkdir(parents=True, exist_ok=True)
        src = CACHE / "PinHarness.hs"; src.write_text(HARNESS_HS); out = CACHE / "bin" / "pin-harness"
        p = _run([_ghc(), "--make", "-O1", "-Wall", "-Werror", "-Wcompat",
                  "-Wincomplete-uni-patterns", "-Wincomplete-record-updates",
                  "-inative-hs/llvm", "-main-is", "Main", str(src),
                  "-outputdir", str(obj), "-o", str(out)])
        assert p.returncode == 0, p.stdout.decode()[-3000:]
        _BUILT["h"] = str(out)
    return Path(_BUILT["h"])
class W277LlvmTripleTriad(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        cls.bin = _harness(); cls.tmp = tempfile.TemporaryDirectory(prefix="w277-triple-")
        cls.work = Path(cls.tmp.name)
    @classmethod
    def tearDownClass(cls): cls.tmp.cleanup()
    def emit(self, triple, layout, name="m.bc"):
        out = self.work / name
        return out, _run([str(self.bin), triple, layout, str(out)], 120)
    def dis(self, bc):
        p = _run([_tool("llvm-dis"), str(bc), "-o", "-"], 120)
        self.assertEqual(p.returncode, 0, p.stdout.decode()[-2000:])
        return p.stdout.decode()
    def test_regression_mismatched_pair_refused(self):
        # Before the pin this swapped pair encoded silently; now refused.
        out, p = self.emit(ARM[0], X86[1])
        self.assertNotEqual(p.returncode, 0); self.assertIn("mismatched", p.stdout.decode())
        self.assertFalse(out.exists())
    def test_positive_exact_pinned_pairs_deterministic(self):
        for triple, layout in (ARM, X86):
            a, p1 = self.emit(triple, layout, "a.bc"); self.assertEqual(p1.returncode, 0, p1.stdout.decode())
            b, p2 = self.emit(triple, "", "b.bc"); self.assertEqual(p2.returncode, 0, p2.stdout.decode())
            self.assertEqual(a.read_bytes(), b.read_bytes())  # empty layout filled with pin
            text = self.dis(a)
            self.assertIn(f'target triple = "{triple}"', text)
            self.assertIn(f'target datalayout = "{layout}"', text)
            v = _run([_tool("opt"), "-passes=verify", "-disable-output", str(a)], 120)
            self.assertEqual(v.returncode, 0, v.stdout.decode()[-2000:])
    def test_negative_malformed_and_garbage_refused(self):
        bad = [(X86[0], ARM[1]), ("x86_64", ""), ("x86_64--gnu", ""), ("x86_64 linux-gnu", ""),
               ("x86_64-linux-gnu ", ""), ("x86_64-linux-gnu", "not a layout"),
               ("x86_64-linux-gnu", "e-m:e-i64:64 "), (ARM[0], "")]
        for triple, layout in bad[:-1]:  # last (ARM,"") is the positive fill case
            out, p = self.emit(triple, layout, "bad.bc")
            self.assertNotEqual(p.returncode, 0, f"{triple!r} {layout!r} encoded")
            self.assertFalse(out.exists())
    def test_driver_target_query_and_pin_guard(self):
        src = (ROOT / "native-hs/llvm/LlvmBitcodeDriver.hs").read_text()
        self.assertIn('"--target=" ++ triple', src)
        self.assertIn("pinnedDataLayout triple", src)
        self.assertIn("requirePinnedLayout", src)
if __name__ == "__main__": unittest.main()
