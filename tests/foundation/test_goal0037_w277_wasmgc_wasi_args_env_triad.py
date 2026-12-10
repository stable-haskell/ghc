#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Goal 0037 w277-s6c: deterministic WASI args/environ/clock boundary.
Regression: environ_sizes_get/environ_get were not wired at all, and a
wasi_snapshot_preview1 import with a wrong signature encoded fine.
Positive: the seven pinned imports emit deterministically (permuted
import order -> identical bytes) and pass wasmtime compile.
Negative: wrong environ_get/clock_time_get signatures and unknown
preview1 names refuse fail closed with the writer: prefix."""
from __future__ import annotations
import glob, os, shutil, subprocess, sys, tempfile, unittest
from pathlib import Path
sys.path.insert(0, str(Path(__file__).resolve().parent))
from _jvm_test_cache import find_banned_git_log_s
ROOT = Path(__file__).resolve().parents[2]; WASMGC = ROOT / "native-hs/wasmgc"
VMOD = ["MstgToWasmGc.hs", "WasmGcHeapLowering.hs", "WasmGcVerifier.hs",
        "WasmGcBinaryWriter.hs", "WasmGcWasiDriver.hs"]
FLAGS = ["-Wall", "-Werror", "-Wcompat", "-Wincomplete-uni-patterns", "-Wincomplete-record-updates"]
PROBE = r'''
module Main where
import System.Environment (getArgs)
import qualified Data.ByteString as B
import WasmGcAst
import WasmGcBinaryWriter (writeWasmDeterministic)
import WasmGcWasiDriver (wasiImportModule, wasiImportNames)
pair, ioS, clkS, exitS :: FuncType
pair = FuncType [VT_I32, VT_I32] [VT_I32]
ioS = FuncType [VT_I32, VT_I32, VT_I32, VT_I32] [VT_I32]
clkS = FuncType [VT_I32, VT_I64, VT_I32] [VT_I32]
exitS = FuncType [VT_I32] []
sigs :: [FuncType]
sigs = [pair, pair, pair, pair, ioS, clkS, exitS]
goodImps :: [WasmImport]
goodImps = zipWith (WasmImport wasiImportModule) wasiImportNames sigs
mkMod :: [WasmImport] -> WasmModule
mkMod imps = WasmModule [] imps [] [] [] Nothing [] [] []
bad :: String -> [WasmImport]
bad "env" = [WasmImport wasiImportModule "environ_get" (FuncType [] [VT_I32])]
bad "clock" = [WasmImport wasiImportModule "clock_time_get" pair]
bad _ = [WasmImport wasiImportModule "fd_cheat" ioS]
showEither :: Either String B.ByteString -> String
showEither (Left e) = "Left " ++ e
showEither (Right _) = "Right"
main :: IO ()
main = do
  (mode : rest) <- getArgs
  case mode of
    "names" -> mapM_ putStrLn wasiImportNames
    "good" -> case (rest, writeWasmDeterministic (mkMod goodImps)) of
      (path : _, Right bs) -> B.writeFile path bs >> putStrLn "ok"
      (_, Left e) -> putStrLn ("Left " ++ e)
      _ -> putStrLn "Left writer: missing output path"
    "perm" ->
      let a = writeWasmDeterministic (mkMod goodImps)
          b = writeWasmDeterministic (mkMod (reverse goodImps)) in
      putStrLn (if a == b then "EQUAL" else "DIFF " ++ showEither a ++ showEither b)
    _ -> putStrLn (showEither (writeWasmDeterministic (mkMod (bad mode))))
'''
def run(cmd, timeout=900, **kw): return subprocess.run(cmd, capture_output=True, text=True, timeout=timeout, **kw)
def find_tool(pat, name):
    hits = sorted(glob.glob(pat))
    return str(next((Path(h) for h in hits if Path(h).is_file()), "")) or shutil.which(name) or ""
def cabal_build(ghc, cabal, tmp):
    pkg = tmp / "wpkg"; (pkg / "src").mkdir(parents=True)
    (pkg / "wpkg.cabal").write_text(
        "cabal-version: 2.4\nname: wpkg\nversion: 0.1.0.0\nbuild-type: Simple\nlicense: Apache-2.0\n"
        "library\n  hs-source-dirs: " + str(WASMGC) + "\n"
        "  exposed-modules: WasmGcBinaryWriter\n"
        "  other-modules: WasmGcAst, WasmGcLeb128, WasmGcVerifier\n"
        "  build-depends: base, bytestring, containers\n"
        "  ghc-options: " + " ".join(FLAGS) + "\n  default-language: Haskell2010\n")
    env = dict(os.environ, PATH=str(Path(ghc).parent) + os.pathsep + os.environ.get("PATH", ""))
    r = run([cabal, "build", "--with-compiler=" + ghc, "--jobs=2"], timeout=900, cwd=str(pkg), env=env)
    assert r.returncode == 0, (r.stdout + r.stderr)[-2500:]
class W277WasiArgsEnvTriad(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        cls.ghc = find_tool("/nix/store/*ghc-9.14*/bin/ghc", "ghc")
        cls.cabal = find_tool("/nix/store/*cabal-install*/bin/cabal", "cabal")
        cls.wm = find_tool("/nix/store/*wasmtime*/bin/wasmtime", "wasmtime")
        assert cls.ghc and cls.cabal, "pinned ghc/cabal not found"
        cls.tmp = Path(tempfile.mkdtemp(prefix="w277-s6c-"))
        cabal_build(cls.ghc, cls.cabal, cls.tmp)
        (cls.tmp / "Probe.hs").write_text(PROBE, encoding="utf-8")
        incs = [ROOT / f"native-hs/{d}" for d in ("mstg", "clr", "codegen", "jstg", "llvm", "wasmgc", "declscc", "driver", "plan")]
        pkgs = ["ghc", "ghc-boot", "base", "bytestring", "containers", "directory", "filepath", "process", "unix", "array"]
        r = run([cls.ghc, "--make", "-O0", *FLAGS, "-j2", "-threaded", "-rtsopts"]
                + [x for p in pkgs for x in ("-package", p)] + [f"-i{d}" for d in incs]
                + [f"-i{cls.tmp}", "-main-is", "Main", str(cls.tmp / "Probe.hs"),
                   "-outputdir", str(cls.tmp / "obj"), "-o", str(cls.tmp / "probe")], timeout=1800)
        assert r.returncode == 0, (r.stdout + r.stderr)[-2500:]
        cls.probe = str(cls.tmp / "probe")
    def test_regression_environ_wired_and_bad_sig_refused(self):
        names = run([self.probe, "names"], 120).stdout.split()
        self.assertEqual(names, ["args_sizes_get", "args_get", "environ_sizes_get",
                                 "environ_get", "fd_write", "clock_time_get", "proc_exit"])
        self.assertTrue(run([self.probe, "env"], 120).stdout.startswith("Left writer: wasi import signature mismatch: environ_get"))
        self.assertEqual(find_banned_git_log_s([Path(__file__)]), [])
    def test_positive_deterministic_emission(self):
        self.assertEqual(run([self.probe, "perm"], 120).stdout.strip(), "EQUAL")
        wasm = self.tmp / "good.wasm"
        self.assertEqual(run([self.probe, "good", str(wasm)], 120).stdout.strip(), "ok")
        raw = wasm.read_bytes(); self.assertEqual(raw[:4], b"\x00asm")
        for needle in (b"args_get", b"environ_get", b"clock_time_get"): self.assertIn(needle, raw)
        if self.wm:
            r = run([self.wm, "compile", "-o", str(self.tmp / "good.cwasm"), str(wasm)], 300)
            self.assertEqual(r.returncode, 0, (r.stdout + r.stderr)[-1500:])
    def test_negative_fail_closed(self):
        for mode, needle in (("clock", "clock_time_get"), ("bogus", "fd_cheat")):
            out = run([self.probe, mode], 120).stdout
            self.assertTrue(out.startswith("Left writer: wasi import"), (mode, out))
            self.assertIn(needle, out)
if __name__ == "__main__":
    unittest.main()
