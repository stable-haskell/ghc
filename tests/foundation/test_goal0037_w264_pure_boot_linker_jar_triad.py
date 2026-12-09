#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Goal 0037 (w265-05): PureJvmBootLinker multi-module boot JAR triad.
Regression: Lib.hs + Main.hs + BootProbeLib (boot closure) compile in
memory (pinned GHC API, -O1 STG) and link via linkWorkloadJar to one
runnable jar. Positive: link/emit under poisoned PATH, then
java -Xverify:all -jar prints 177. Negative: missing import / missing
entry / duplicate boot module fail closed, nonzero, no jar written.
"""
from __future__ import annotations
import glob, hashlib, os, shutil, subprocess, sys, tempfile, unittest, zipfile
from pathlib import Path
sys.path.insert(0, str(Path(__file__).resolve().parent))
from _jvm_test_cache import find_banned_git_log_s
ROOT = Path(__file__).resolve().parents[2]
LINKER, WRITER = ROOT / "native-hs/driver/PureJvmBootLinker.hs", ROOT / "native-hs/codegen/ClassFileWriter.hs"
BUILD, BIN, OBJ = ROOT / ".build/w265-05-pure-link", ROOT / ".build/w265-05-pure-link/harness", ROOT / ".build/w265-05-pure-link/obj"
LIB = ("module Lib where\nimport Data.List (foldl')\n{-# NOINLINE fib #-}\nfib :: Int -> Int\n"
       "fib 0 = 0\nfib 1 = 1\nfib n = fib (n - 1) + fib (n - 2)\n{-# NOINLINE total #-}\n"
       "total :: [Int] -> Int\ntotal xs = foldl' (+) 0 xs\n")
BOOT = ("{-# LANGUAGE MagicHash #-}\nmodule BootProbeLib where\nimport GHC.Exts\n"
        "{-# NOINLINE probeAdd #-}\nprobeAdd :: Int# -> Int# -> Int#\nprobeAdd x y = x +# y\n")
MAIN = ("{-# LANGUAGE MagicHash #-}\nmodule Main where\nimport GHC.Exts\nimport Lib (fib, total)\n"
        "import BootProbeLib (probeAdd)\n{-# NOINLINE entry #-}\nentry :: Int\n"
        "entry = I# (probeAdd 100# 7#) + fib 10 + total [1, 2, 3, 4, 5]\nmain :: IO ()\nmain = print entry\n")
HARNESS = """module Main (main) where
import qualified Data.ByteString as BS
import PureJvmBootLinker (BootLinkStats(..), GhcToolchain(..), compileHsToMstg, defaultBootLinkSpec, linkWorkloadJar)
import System.Environment (getArgs)
import System.Exit (exitFailure)
import System.FilePath (takeFileName)
import System.IO (hPutStrLn, stderr)
failWith :: String -> IO a
failWith m = do hPutStrLn stderr m; exitFailure
main :: IO ()
main = do
  (libdir : mode : entry : tmpRoot : outJar : srcPaths) <- getArgs
  contents <- mapM (\\p -> do c <- readFile p; pure (takeFileName p, c)) srcPaths
  compiled <- compileHsToMstg (GhcToolchain libdir "-O1") tmpRoot contents
  case compiled of
    Left err -> failWith err
    Right pairs ->
      let bootMods = [m | (n, m) <- pairs, n == "BootProbeLib"]
          userMods = [m | (n, m) <- pairs, n /= "BootProbeLib"]
          bootArg = if mode == "dup" then bootMods ++ bootMods else bootMods
      in case linkWorkloadJar (defaultBootLinkSpec entry) userMods bootArg of
        Left err -> failWith err
        Right (jar, stats) -> do BS.writeFile outJar jar; putStrLn ("bootLinked=" ++ show (blsBootModulesLinked stats))
"""
DIRS = "mstg clr codegen declscc driver frontend-tools ghcd jstg llvm native-cli plan wasmgc".split()
PKGS = [x for p in "base bytestring containers directory filepath process unix ghc ghc-boot time".split() for x in ("-package", p)]
def run(cmd, cwd, timeout=300, env=None):
    return subprocess.run(cmd, capture_output=True, text=True, cwd=str(cwd), timeout=timeout, env=env)
def pinned_ghc() -> str:
    if os.environ.get("PINNED_GHC"):
        return os.environ["PINNED_GHC"]
    hits = sorted(glob.glob("/nix/store/*ghc-jvm-native-oracle-9.14/bin/ghc"))
    return hits[-1] if hits else shutil.which("ghc") or ""
def build_harness() -> tuple[Path, str]:
    ghc = pinned_ghc(); assert ghc, "pinned GHC 9.14 not found"
    libdir = run([ghc, "--print-libdir"], ROOT, 60).stdout.strip()
    stamp = hashlib.sha256(HARNESS.encode()).hexdigest()
    fresh = (BIN.is_file() and (BUILD / "harness.sha256").is_file() and (BUILD / "harness.sha256").read_text().strip() == stamp
             and all(BIN.stat().st_mtime >= p.stat().st_mtime for p in (LINKER, WRITER, Path(__file__))))
    if fresh:
        return BIN, libdir
    BUILD.mkdir(parents=True, exist_ok=True); OBJ.mkdir(parents=True, exist_ok=True)
    src = BUILD / "Harness.hs"; src.write_text(HARNESS, encoding="utf-8")
    proc = run([ghc, "--make", "-j4", "-O0", "-Wall", "-Werror", "-threaded", "-rtsopts", "-hide-all-packages", *PKGS,
                *[f"-i{ROOT / 'native-hs' / d}" for d in DIRS], "-main-is", "Main", str(src),
                "-outputdir", str(OBJ), "-o", str(BIN)], ROOT, timeout=1200)
    assert proc.returncode == 0, (proc.stdout + proc.stderr)[-3000:]
    (BUILD / "harness.sha256").write_text(stamp + "\n", encoding="utf-8")
    return BIN, libdir
class PureBootLinkerJarTest(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        cls.tmp = tempfile.TemporaryDirectory(prefix="w265-link-"); cls.work = Path(cls.tmp.name)
        cls.bin, cls.libdir = build_harness()
        cls.java = shutil.which("java") or ""; assert cls.java, "java not found"
        cls.shims = cls.work / "shims"; cls.shims.mkdir(); cls.hits = cls.work / "hits.log"
        for tool in ("ghc", "javac", "java", "python3"):
            shim = cls.shims / tool
            shim.write_text(f"#!/bin/sh\necho hit >> {cls.hits}\nexit 99\n", encoding="utf-8"); shim.chmod(0o755)
    @classmethod
    def tearDownClass(cls) -> None:
        cls.tmp.cleanup()
    def link(self, tag: str, mode: str, entry: str = "Main.entry", main_src: str | None = None):
        srcdir = self.work / f"src-{tag}"; srcdir.mkdir(exist_ok=True)
        for name, text in (("Lib.hs", LIB), ("BootProbeLib.hs", BOOT), ("Main.hs", main_src or MAIN)):
            (srcdir / name).write_text(text, encoding="utf-8")
        out = self.work / f"{tag}.jar"
        env = dict(os.environ, PATH=f"{self.shims}:{os.environ['PATH']}")
        proc = run([str(self.bin), self.libdir, mode, entry, str(self.work / f"mstg-{tag}"), str(out),
                    str(srcdir / "Lib.hs"), str(srcdir / "BootProbeLib.hs"), str(srcdir / "Main.hs")], self.work, timeout=300, env=env)
        return proc, out
    def test_regression_multimodule_boot_link(self) -> None:
        proc, jar = self.link("regression", "link")
        self.assertEqual(proc.returncode, 0, (proc.stdout + proc.stderr)[-2000:]); self.assertIn("bootLinked=1", proc.stdout)
        out = run([self.java, "-Xverify:all", "-jar", str(jar)], self.work, timeout=120)
        self.assertEqual(out.returncode, 0, out.stderr[-2000:]); self.assertEqual(out.stdout.strip(), "177")
    def test_positive_poisoned_path_xverify(self) -> None:
        proc, jar = self.link("poisoned", "link")
        self.assertEqual(proc.returncode, 0, (proc.stdout + proc.stderr)[-2000:])
        self.assertFalse(self.hits.exists(), "poisoned ghc/javac/java/python3 invoked during link/emit")
        linker = LINKER.read_text(encoding="utf-8")
        self.assertNotIn('rawSystem "ghc"', linker); self.assertNotIn('"javac"', linker)
        self.assertEqual(find_banned_git_log_s([Path(__file__)]), [])
        with zipfile.ZipFile(jar) as zf:
            self.assertIn("Main-Class: bridge.Main", zf.read("META-INF/MANIFEST.MF").decode())
            for name in zf.namelist():
                if name.endswith(".class"):
                    data = zf.read(name)
                    self.assertEqual(data[:4], b"\xca\xfe\xba\xbe", name)
                    self.assertEqual(int.from_bytes(data[6:8], "big"), 69, name)
        out = run([self.java, "-Xverify:all", "-jar", str(jar)], self.work, timeout=120)
        self.assertEqual(out.returncode, 0, out.stderr[-2000:]); self.assertEqual(out.stdout.strip(), "177")
    def test_negative_fail_closed_no_jar(self) -> None:
        missing = MAIN.replace("import Lib (fib, total)", "import MissingLib (fib, total)")
        for tag, mode, entry, src in [("missingmod", "link", "Main.entry", missing), ("missingentry", "link", "Main.nope", None), ("dupboot", "dup", "Main.entry", None)]:
            with self.subTest(case=tag):
                proc, jar = self.link(tag, mode, entry, src)
                self.assertNotEqual(proc.returncode, 0, proc.stdout[-1000:]); self.assertFalse(jar.exists(), f"{tag}: jar written on failure")
if __name__ == "__main__":
    unittest.main()
