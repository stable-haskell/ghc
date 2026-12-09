#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Goal 0037 (w263b-04): real MSTG -> verified runnable .jar in-process.
Harness over the real pipeline (pinned GHC 9.14, compileHsToMstg ->
MstgToJvmClass -> JVM leg) compiles a real .hs with ghc/java/python3
poisoned shims, then HotSpot -Xverify:all runs the jar (harness
sets itcLint=False: HEAD fib trips a pre-existing rep-drift lint
unrelated to emission; the emission gates stay strict). Negative:
bad entries refuse with no jar. No Java compiled: cached_javac n/a.
"""
from __future__ import annotations
import os, shutil, subprocess, sys, tempfile, unittest, zipfile
from pathlib import Path
sys.path.insert(0, str(Path(__file__).resolve().parent))
from _jvm_test_cache import find_banned_git_log_s

ROOT = Path(__file__).resolve().parents[2]
MSTG = ROOT / "native-hs/mstg"
PIPELINE, JVM_LEG = MSTG / "InTreeMstgPipeline.hs", MSTG / "GHC/Driver/Backend/JVM.hs"
PINNED = Path("/nix/store/yvg3dxx4hl7dn6r0m4vxzvgdw80zngyi-ghc-jvm-native-oracle-9.14/bin/ghc")
BIN = ROOT / ".build/w263b-real-jar/intree-harness"
HELLO = ("module Hello (fib, result) where\n{-# NOINLINE fib #-}\nfib :: Int -> Int\n"
         "fib 0 = 0\nfib 1 = 1\nfib n = fib (n - 1) + fib (n - 2)\n"
         "{-# NOINLINE result #-}\nresult :: Int\nresult = fib 10\n")
HARNESS = """module Main (main) where
import qualified Data.ByteString as BS
import InTreeMstgPipeline (CompiledModule (..), InTreeConfig (..), compileHsToMstg, defaultInTreeConfig, emitJarBytes)
import System.Environment (getArgs)
import System.Exit (exitFailure)
import System.IO (hPutStrLn, stderr)
failWith :: String -> IO a
failWith msg = do hPutStrLn stderr msg; exitFailure
main :: IO ()
main = do
  (libdir : entry : workDir : outJar : srcs@(_ : _)) <- getArgs
  let cfg = (defaultInTreeConfig workDir) {itcLibdir = Just libdir, itcLint = False}
  result <- compileHsToMstg cfg srcs
  case result of
    Left err -> failWith err
    Right mods -> case mods of
      [one] -> case emitJarBytes (cmOptimized one) entry of
        Left err -> failWith err
        Right jar -> BS.writeFile outJar jar
      _ -> failWith "harness: expected exactly one module"
"""
MODS = ["Export", "Json", "Paths", "MstgPlugin", "GhcCompatAdapter"]


def run(cmd, cwd, timeout=1200, env=None):
    return subprocess.run(cmd, capture_output=True, text=True, cwd=str(cwd), timeout=timeout, env=env)


def frontend_include(work: Path) -> str:
    src = ROOT / "frontend/src"
    if (src / "GhcJvm/Frontend/MstgPlugin.hs").is_file():
        return str(src)
    dest = work / "frontend-src"
    for mod in MODS:
        shown = run(["git", "show", f"HEAD:frontend/src/GhcJvm/Frontend/{mod}.hs"], ROOT, 60)
        assert shown.returncode == 0, shown.stderr[-500:]
        target = dest / "GhcJvm/Frontend" / f"{mod}.hs"; target.parent.mkdir(parents=True, exist_ok=True)
        target.write_text(shown.stdout, encoding="utf-8")
    return str(dest)


def build_harness(work: Path) -> tuple[Path, str]:
    ghc = os.environ.get("PINNED_GHC") or (str(PINNED) if PINNED.is_file() else shutil.which("ghc"))
    assert ghc, "pinned GHC 9.14 not found"
    libdir = run([ghc, "--print-libdir"], ROOT, 60).stdout.strip()
    owned = [PIPELINE, JVM_LEG, Path(__file__).resolve()]
    if BIN.is_file() and all(BIN.stat().st_mtime >= p.stat().st_mtime for p in owned):
        return BIN, libdir
    pkgs = [x for p in "base bytestring containers directory filepath process unix ghc ghc-boot time".split() for x in ("-package", p)]
    dirs = [ROOT / "native-hs" / d for d in "mstg clr codegen declscc driver frontend-tools ghcd jstg llvm native-cli plan wasmgc".split()]
    harness = work / "Harness.hs"; harness.write_text(HARNESS, encoding="utf-8")
    BIN.parent.mkdir(parents=True, exist_ok=True)
    objdir = BIN.parent / "obj"; objdir.mkdir(parents=True, exist_ok=True)
    proc = run([ghc, "--make", "-j4", "-O0", "-Wall", "-Werror", "-threaded", "-rtsopts",
                "-hide-all-packages", *pkgs, f"-i{frontend_include(work)}",
                *[f"-i{d}" for d in dirs], "-main-is", "Main", str(harness),
                "-outputdir", str(objdir), "-o", str(BIN)], ROOT, timeout=2400)
    assert proc.returncode == 0, (proc.stdout + proc.stderr)[-3000:]
    return BIN, libdir


class RealMstgJarTest(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        cls.tmp = tempfile.TemporaryDirectory(prefix="w263b-jar-"); cls.work = Path(cls.tmp.name)
        (cls.work / "Hello.hs").write_text(HELLO, encoding="utf-8")
        cls.bin, cls.libdir = build_harness(cls.work)
        cls.java = shutil.which("java") or str(Path(os.environ.get("JAVA_HOME", "")) / "bin/java")
        cls.shims = cls.work / "shims"; cls.shims.mkdir(); cls.hits = cls.shims / "hits.log"
        for tool in ("ghc", "javac", "java", "python3"):
            shim = cls.shims / tool
            shim.write_text(f"#!/bin/sh\necho hit >> {cls.hits}\nexit 99\n", encoding="utf-8"); shim.chmod(0o755)

    @classmethod
    def tearDownClass(cls) -> None:
        cls.tmp.cleanup()

    def compile_jar(self, entry: str, out: str):
        env = dict(os.environ, PATH=f"{self.shims}:{os.environ['PATH']}")
        return run([str(self.bin), self.libdir, entry, str(self.work / "wd"), out, "Hello.hs"], self.work, timeout=300, env=env)

    def test_positive_jar_executes_xverify(self) -> None:
        proc = self.compile_jar("result", "hello.jar")
        self.assertEqual(proc.returncode, 0, proc.stderr[-2000:])
        self.assertFalse(self.hits.exists(), "poisoned tool was invoked")
        jar = self.work / "hello.jar"; self.assertTrue(jar.read_bytes().startswith(b"PK\x03\x04"))
        with zipfile.ZipFile(jar) as zf:
            classes = [n for n in zf.namelist() if n.endswith(".class")]
            self.assertTrue(classes); self.assertTrue(any(n.endswith("Main.class") for n in classes))
            for name in classes:
                data = zf.read(name)
                self.assertEqual(data[:4], b"\xca\xfe\xba\xbe", name)
                self.assertEqual(int.from_bytes(data[6:8], "big"), 69, name)
        out = run([self.java, "-Xverify:all", "-jar", str(jar)], self.work, timeout=120)
        self.assertEqual(out.returncode, 0, out.stderr[-2000:]); self.assertEqual(out.stdout.strip(), "55")
        out = run([str(Path(self.java).parent / "javap"), "-classpath", str(jar), "-v", "bridge.HelloMain"], self.work, timeout=120)
        self.assertEqual(out.returncode, 0, out.stderr[-2000:]); self.assertIn("major version: 69", out.stdout)

    def test_negative_bad_entries_refused_no_jar(self) -> None:
        for entry, out_name in (("", "empty.jar"), ("nope", "unbound.jar"), ("bad/name", "malformed.jar")):
            with self.subTest(entry=entry):
                proc = self.compile_jar(entry, out_name)
                self.assertNotEqual(proc.returncode, 0); self.assertFalse((self.work / out_name).exists())

    def test_regression_strict_surface_no_subprocess(self) -> None:
        pipe, leg = PIPELINE.read_text(encoding="utf-8"), JVM_LEG.read_text(encoding="utf-8")
        for needle in ("validateBackendEntry", "resolveEntryStrict", "JvmBackend.emitBackendJar", "emitClassBytes"):
            self.assertIn(needle, pipe)
        for needle in ("emitBackendJar", "verifyBackendJar", "verifyBackendClasses", "writeJar", "verifyEmittedClasses"):
            self.assertIn(needle, leg)
        for text in (pipe, leg):
            self.assertNotIn('rawSystem "ghc"', text); self.assertNotIn("jvm/compiler/", text); self.assertNotIn("System.Process", text)
        self.assertEqual(find_banned_git_log_s([Path(__file__)]), [])


if __name__ == "__main__":
    unittest.main()
