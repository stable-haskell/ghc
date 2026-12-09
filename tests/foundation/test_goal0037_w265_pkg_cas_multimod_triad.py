#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Goal 0037 (w265-10): multi-module .pkg-cas persistence + linking.

Real LibA->LibB->Main GHC 9.14 compiles persist deterministic
.bmstg+.hi+SHA-256-keyed .pkg-cas entries (INV-COMP-008 keys bind
compiler+RTS+codegen+CAS-schema fingerprints), link cross-module
$direct calls in-process to a verified jar, and reuse unchanged
deps without a GHC session. No ghc/javac/python3 subprocesses.
"""
from __future__ import annotations
import os, re, shutil, subprocess, sys, tempfile, unittest
from pathlib import Path
sys.path.insert(0, str(Path(__file__).resolve().parent))
from _jvm_test_cache import find_banned_git_log_s

ROOT = Path(__file__).resolve().parents[2]
MSTG = ROOT / "native-hs/mstg"
PINNED = Path("/nix/store/yvg3dxx4hl7dn6r0m4vxzvgdw80zngyi-ghc-jvm-native-oracle-9.14/bin/ghc")
BIN = ROOT / ".build/w265-10/pkgcas-harness"
E1, E2 = "a" * 64, "b" * 64
SRC = {
    "LibA.hs": "module LibA where\n{-# NOINLINE base #-}\nbase :: Int\nbase = 20\n",
    "LibB.hs": "module LibB where\nimport LibA (base)\n{-# NOINLINE triple #-}\ntriple :: Int\ntriple = base * 2\n",
    "Main.hs": "module Main where\nimport LibB (triple)\n{-# NOINLINE result #-}\nresult :: Int\nresult = triple + 2\nmain :: IO ()\nmain = pure ()\n",
}
HARNESS = """module Main (main) where
import qualified Data.ByteString as BS
import InTreeMstgPipeline (CasModuleReport (..), InTreeConfig (..), compileModulesWithCas, defaultInTreeConfig, linkCompiledJar)
import System.Environment (getArgs)
import System.Exit (exitFailure)
import System.IO (hPutStrLn, stderr)
failWith :: String -> IO a
failWith msg = do hPutStrLn stderr msg; exitFailure
main :: IO ()
main = do
  (libdir : workDir : casDir : epoch : entry : outJar : srcs@(_ : _)) <- getArgs
  let cfg = (defaultInTreeConfig workDir) {itcLibdir = Just libdir, itcLint = False}
  result <- compileModulesWithCas cfg casDir epoch srcs
  case result of
    Left err -> failWith err
    Right (mods, reps) -> do
      mapM_ (\\(CasModuleReport n k hit) -> putStrLn ((if hit then "cas-hit " else "cas-store ") ++ n ++ " " ++ k)) reps
      case linkCompiledJar False entry mods of
        Left err -> failWith err
        Right jar -> BS.writeFile outJar jar
"""


def run(cmd, cwd, timeout=1200, env=None):
    return subprocess.run(cmd, capture_output=True, text=True, cwd=str(cwd), timeout=timeout, env=env)


def build_harness(work: Path) -> tuple[Path, str]:
    ghc = os.environ.get("PINNED_GHC") or (str(PINNED) if PINNED.is_file() else shutil.which("ghc"))
    assert ghc, "pinned GHC 9.14 not found"
    libdir = run([ghc, "--print-libdir"], ROOT, 60).stdout.strip()
    owned = [MSTG / n for n in ("PkgCasWriter.hs", "InTreeMstgPipeline.hs", "UnifiedInTreePipeline.hs")] + [Path(__file__)]
    if BIN.is_file() and all(BIN.stat().st_mtime >= p.stat().st_mtime for p in owned):
        return BIN, libdir
    pkgs = [x for p in "base bytestring containers directory filepath process unix ghc ghc-boot time".split() for x in ("-package", p)]
    dirs = [ROOT / "native-hs" / d for d in "mstg clr codegen declscc driver frontend-tools ghcd jstg llvm native-cli plan wasmgc".split()]
    harness = work / "Harness.hs"; harness.write_text(HARNESS, encoding="utf-8")
    BIN.parent.mkdir(parents=True, exist_ok=True)
    objdir = BIN.parent / "obj"; objdir.mkdir(parents=True, exist_ok=True)
    proc = run([ghc, "--make", "-j4", "-O0", "-Wall", "-Werror", "-threaded", "-rtsopts",
                "-hide-all-packages", *pkgs, f"-i{ROOT / 'frontend/src'}",
                *[f"-i{d}" for d in dirs], "-main-is", "Main", str(harness),
                "-outputdir", str(objdir), "-o", str(BIN)], ROOT, timeout=2400)
    assert proc.returncode == 0, (proc.stdout + proc.stderr)[-3000:]
    return BIN, libdir


class PkgCasMultiModTest(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        cls.tmp = tempfile.TemporaryDirectory(prefix="w265-cas-"); cls.work = Path(cls.tmp.name)
        cls.src = cls.work / "src"; cls.src.mkdir()
        for name, text in SRC.items():
            (cls.src / name).write_text(text, encoding="utf-8")
        cls.cas = cls.work / "cas"
        cls.bin, cls.libdir = build_harness(cls.work)
        cls.java = shutil.which("java") or str(Path(os.environ.get("JAVA_HOME", "")) / "bin/java")
        cls.shims = cls.work / "shims"; cls.shims.mkdir(); cls.hits = cls.shims / "hits.log"
        for tool in ("ghc", "javac", "python3"):
            shim = cls.shims / tool
            shim.write_text(f"#!/bin/sh\necho hit >> {cls.hits}\nexit 99\n", encoding="utf-8"); shim.chmod(0o755)
        cls.keys: dict[str, str] = {}
    @classmethod
    def tearDownClass(cls) -> None:
        cls.tmp.cleanup()
    def compile_jar(self, epoch: str, out: str):
        env = dict(os.environ, PATH=f"{self.shims}:{os.environ['PATH']}")
        args = [str(self.bin), self.libdir, str(self.work / "wd"), str(self.cas), epoch, "result",
                str(self.work / out), "LibA.hs", "LibB.hs", "Main.hs"]
        return run(args, self.src, timeout=300, env=env)
    def reports(self, proc) -> dict[str, str]:
        self.assertEqual(proc.returncode, 0, proc.stderr[-2000:])
        self.assertFalse(self.hits.exists(), "poisoned tool was invoked")
        reps = dict(re.findall(r"cas-(?:hit|store) (\w+) ([0-9a-f]{64})", proc.stdout))
        self.assertEqual(set(reps), {"LibA", "LibB", "Main"})
        return reps
    def jar_stdout(self, jar: Path) -> str:
        out = run([self.java, "-Xverify:all", "-jar", str(jar)], self.work, timeout=120)
        self.assertEqual(out.returncode, 0, out.stderr[-2000:])
        return out.stdout.strip()
    def test_1_regression_cold_store_then_warm_hits(self) -> None:
        proc = self.compile_jar(E1, "cold.jar")
        self.keys.update(self.reports(proc))
        for key in self.keys.values():
            pack = self.cas / f"{key}.pkg-cas"
            self.assertEqual(pack.read_bytes()[:8], b"GHCPKGC1")
            self.assertGreater((self.cas / f"{key}.bmstg").stat().st_size, 0)
            self.assertGreater((self.cas / f"{key}.hi").stat().st_size, 0)
        cold = (self.work / "cold.jar").read_bytes()
        self.assertEqual(self.jar_stdout(self.work / "cold.jar"), "42")
        warm = self.compile_jar(E1, "warm.jar"); self.reports(warm)
        self.assertIn("cas-hit LibA", warm.stdout); self.assertIn("cas-hit Main", warm.stdout)
        self.assertEqual(self.keys, self.reports(warm))
        self.assertEqual((self.work / "warm.jar").read_bytes(), cold)
        self.assertEqual(self.jar_stdout(self.work / "warm.jar"), "42")
    def test_2_positive_touched_libb_rekeys_dependents(self) -> None:
        before = {k: (self.cas / f"{v}.pkg-cas").read_bytes() for k, v in self.keys.items()}
        (self.src / "LibB.hs").write_text(SRC["LibB.hs"].replace("base * 2", "base * 3"), encoding="utf-8")
        proc = self.compile_jar(E1, "touched.jar"); reps = self.reports(proc)
        self.assertEqual(reps["LibA"], self.keys["LibA"])
        self.assertNotEqual(reps["LibB"], self.keys["LibB"]); self.assertNotEqual(reps["Main"], self.keys["Main"])
        self.assertEqual((self.cas / f"{reps['LibA']}.pkg-cas").read_bytes(), before["LibA"])
        self.assertEqual(self.jar_stdout(self.work / "touched.jar"), "62")
        self.keys.update(reps)
    def test_3_negative_corrupt_refuses_and_epoch_misses(self) -> None:
        pack = self.cas / f"{self.keys['LibB']}.pkg-cas"
        data = bytearray(pack.read_bytes()); data[len(data) // 2] ^= 0xFF; pack.write_bytes(bytes(data))
        proc = self.compile_jar(E1, "corrupt.jar")
        self.assertNotEqual(proc.returncode, 0)
        self.assertIn("cas-refuse", proc.stderr + proc.stdout)
        self.assertFalse((self.work / "corrupt.jar").exists())
        proc = self.compile_jar(E2, "epoch2.jar"); reps = self.reports(proc)
        for name in ("LibA", "LibB", "Main"):
            self.assertNotEqual(reps[name], self.keys[name])
        self.assertEqual(self.jar_stdout(self.work / "epoch2.jar"), "62")
        for text_file in (MSTG / "PkgCasWriter.hs", MSTG / "InTreeMstgPipeline.hs", MSTG / "UnifiedInTreePipeline.hs"):
            text = text_file.read_text(encoding="utf-8")
            self.assertNotIn("System.Process", text); self.assertNotIn('rawSystem "ghc"', text)
        self.assertEqual(find_banned_git_log_s([Path(__file__)]), [])
if __name__ == "__main__":
    unittest.main()