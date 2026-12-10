#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Goal 0037 (w268-06): in-process .hs -> .jar Float#/Double#/IORef/catch# triad.
Regression: plusFloat#/timesFloat# stubbed to 0.0 and IORef/catch# shapes
never reached real MutVar/exception-table lowering, so the jar printed a
wrong sum. Positive: poisoned-PATH link, then java -Xverify:all -jar prints
the native oracle result (63). Negative: bad entry / dropped Lib fail closed.
"""
from __future__ import annotations
import glob, hashlib, os, shutil, subprocess, sys, tempfile, unittest, zipfile
from pathlib import Path
sys.path.insert(0, str(Path(__file__).resolve().parent))
from _jvm_test_cache import find_banned_git_log_s
ROOT = Path(__file__).resolve().parents[2]
BUILD, BIN, OBJ = ROOT / ".build/w268-06", ROOT / ".build/w268-06/harness", ROOT / ".build/w268-06/obj"
OWNED = [ROOT / f"native-hs/mstg/{n}" for n in ("MstgToJvmClass.hs", "PureJvmBootLinker.hs", "InTreeMstgPipeline.hs")]
LIB = ("{-# LANGUAGE MagicHash #-}\nmodule Lib where\nimport GHC.Exts\nimport GHC.Types (IO (IO))\n"
       "import Data.IORef\nimport Control.Exception (try, SomeException)\nimport System.IO.Unsafe (unsafePerformIO)\n"
       "{-# NOINLINE probeDouble #-}\nprobeDouble :: Double# -> Double# -> Double#\nprobeDouble x y = (x *## y +## 2.0##) /## 2.0##\n"
       "{-# NOINLINE probeFloatD #-}\nprobeFloatD :: Float# -> Float#\nprobeFloatD x = plusFloat# x x\n"
       "{-# NOINLINE boxedD #-}\nboxedD :: Double -> Double\nboxedD x = sqrt (x * x + 16)\n"
       "{-# NOINLINE boxedF #-}\nboxedF :: Float -> Float\nboxedF x = x * 1.5 + 0.25\n"
       "{-# NOINLINE raiseAction #-}\nraiseAction :: IO Int\nraiseAction = IO (\\s -> raiseIO# (userError \"boom\") s)\n"
       "{-# NOINLINE ioProbe #-}\nioProbe :: Int\nioProbe = unsafePerformIO $ do\n"
       "  ref <- newIORef (41 :: Int)\n  writeIORef ref 42\n  v <- readIORef ref\n  r <- try raiseAction\n"
       "  case r of\n    Left (_ :: SomeException) -> pure v\n    Right n -> pure (n + 1000)\n")
MAIN = ("{-# LANGUAGE MagicHash #-}\nmodule Main where\nimport GHC.Exts\nimport Lib\n"
        "{-# NOINLINE entry #-}\nentry :: Int\n"
        "entry = I# (double2Int# (probeDouble 3.0## 4.0##)) + I# (float2Int# (probeFloatD (int2Float# 3#)))\n"
        "      + (case boxedD 3 of D# d -> I# (double2Int# d)) + (case boxedF 2 of F# f -> I# (float2Int# f)) + ioProbe\n"
        "main :: IO ()\nmain = print entry\n")
HARNESS = """module Main (main) where
import qualified Data.ByteString as BS
import InTreeMstgPipeline (CompiledModule (..), InTreeConfig (..), defaultInTreeConfig, compileHsToMstg)
import PureJvmBootLinker (defaultLinkSpec, linkModulesJar)
import System.Environment (getArgs)
import System.Exit (exitFailure)
import System.IO (hPutStrLn, stderr)
failWith :: String -> IO a
failWith m = do hPutStrLn stderr m; exitFailure
main :: IO ()
main = do
  (libdir : mode : entry : workDir : outJar : srcs@(_:_)) <- getArgs
  let cfg = (defaultInTreeConfig workDir) {itcLibdir = Just libdir, itcLint = False}
  r <- compileHsToMstg cfg srcs
  case r of
    Left e -> failWith e
    Right mods ->
      let linked = if mode == "drop" then filter (\\c -> cmName c /= "Lib") mods else mods
      in case linkModulesJar (defaultLinkSpec entry) linked of
        Left e -> failWith e
        Right (jar, stats) -> do BS.writeFile outJar jar; putStrLn ("linkedModules=" ++ show stats)
"""
DIRS = "mstg clr codegen declscc ghcd jstg llvm wasmgc".split()
PKGS = [x for p in "base bytestring containers directory filepath process unix ghc ghc-boot time".split() for x in ("-package", p)]
def run(cmd, cwd, timeout=300, env=None): return subprocess.run(cmd, capture_output=True, text=True, cwd=str(cwd), timeout=timeout, env=env)
def pinned_ghc() -> str:
    if os.environ.get("PINNED_GHC"): return os.environ["PINNED_GHC"]
    hits = sorted(glob.glob("/nix/store/*ghc-jvm-native-oracle-9.14/bin/ghc"))
    return hits[-1] if hits else shutil.which("ghc") or ""
def find_java() -> str:
    cands = [os.path.join(os.environ["JAVA_HOME"], "bin", "java")] if os.environ.get("JAVA_HOME") else []
    cands += sorted(glob.glob("/nix/store/*temurin-bin-25*/bin/java")) + [shutil.which("java") or ""]
    return next((c for c in cands if c and Path(c).is_file()), "")
def build_harness() -> tuple[Path, str]:
    ghc = pinned_ghc(); assert ghc, "pinned GHC 9.14 not found"
    libdir = run([ghc, "--print-libdir"], ROOT, 60).stdout.strip()
    stamp = hashlib.sha256(HARNESS.encode()).hexdigest()
    fresh = (BIN.is_file() and (BUILD / "harness.sha256").is_file() and (BUILD / "harness.sha256").read_text().strip() == stamp and all(BIN.stat().st_mtime >= p.stat().st_mtime for p in OWNED + [Path(__file__)]))
    if fresh: return BIN, libdir
    BUILD.mkdir(parents=True, exist_ok=True); OBJ.mkdir(parents=True, exist_ok=True)
    src = BUILD / "Harness.hs"; src.write_text(HARNESS, encoding="utf-8")
    proc = run([ghc, "--make", "-j4", "-O0", "-Wall", "-Werror", "-threaded", "-rtsopts", "-hide-all-packages", *PKGS, f"-i{ROOT / 'frontend/src'}", *[f"-i{ROOT / 'native-hs' / d}" for d in DIRS], "-main-is", "Main", str(src), "-outputdir", str(OBJ), "-o", str(BIN)], ROOT, timeout=2400)
    assert proc.returncode == 0, (proc.stdout + proc.stderr)[-3000:]
    (BUILD / "harness.sha256").write_text(stamp + "\n", encoding="utf-8"); return BIN, libdir
class PrimopsTest(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        cls.tmp = tempfile.TemporaryDirectory(prefix="w268-06-"); cls.work = Path(cls.tmp.name)
        cls.bin, cls.libdir = build_harness(); cls.java = find_java(); assert cls.java, "java (Temurin 25) not found"
        cls.ghc = pinned_ghc(); cls.shims = cls.work / "shims"; cls.shims.mkdir(); cls.hits = cls.work / "hits.log"
        for tool in ("ghc", "javac", "java", "python3"):
            shim = cls.shims / tool; shim.write_text(f"#!/bin/sh\necho hit >> {cls.hits}\nexit 99\n", encoding="utf-8"); shim.chmod(0o755)
    @classmethod
    def tearDownClass(cls) -> None: cls.tmp.cleanup()
    def link(self, tag: str, mode: str, entry: str = "entry"):
        srcdir = self.work / f"src-{tag}"; srcdir.mkdir(exist_ok=True)
        (srcdir / "Lib.hs").write_text(LIB, encoding="utf-8"); (srcdir / "Main.hs").write_text(MAIN, encoding="utf-8")
        out = self.work / f"{tag}.jar"; env = dict(os.environ, PATH=f"{self.shims}:{os.environ['PATH']}")
        proc = run([str(self.bin), self.libdir, mode, entry, str(self.work / f"wd-{tag}"), str(out), str(srcdir / "Lib.hs"), str(srcdir / "Main.hs")], self.work, timeout=300, env=env)
        return proc, out
    def test_regression_primops_jar(self) -> None:
        proc, jar = self.link("regression", "link"); self.assertEqual(proc.returncode, 0, (proc.stdout + proc.stderr)[-2000:])
        out = run([self.java, "-Xverify:all", "-jar", str(jar)], self.work, timeout=120)
        self.assertEqual(out.returncode, 0, out.stderr[-1000:]); self.assertEqual(out.stdout.strip(), "63")
    def test_positive_matches_native_poisoned_path(self) -> None:
        srcdir = self.work / "src-native"; srcdir.mkdir(exist_ok=True)
        (srcdir / "Lib.hs").write_text(LIB, encoding="utf-8"); (srcdir / "Main.hs").write_text(MAIN, encoding="utf-8")
        nat = run([self.ghc, "-O1", "Main.hs", "Lib.hs", "-o", str(self.work / "native")], srcdir, timeout=300); self.assertEqual(nat.returncode, 0, nat.stderr[-1000:])
        expected = run([str(self.work / "native")], self.work, timeout=60).stdout.strip(); self.assertEqual(expected, "63")
        proc, jar = self.link("positive", "link"); self.assertEqual(proc.returncode, 0, (proc.stdout + proc.stderr)[-2000:])
        self.assertFalse(self.hits.exists(), "poisoned tool invoked during in-process link")
        for owned in OWNED:
            text = owned.read_text(encoding="utf-8"); self.assertNotIn('rawSystem "ghc"', text); self.assertNotIn("jvm/compiler/", text)
        self.assertEqual(find_banned_git_log_s([Path(__file__)]), [])
        with zipfile.ZipFile(jar) as zf:
            self.assertIn("Main-Class:", zf.read("META-INF/MANIFEST.MF").decode())
            for name in zf.namelist():
                if name.endswith(".class"):
                    data = zf.read(name); self.assertEqual(data[:4], b"\xca\xfe\xba\xbe", name); self.assertEqual(int.from_bytes(data[6:8], "big"), 69, name)
        out = run([self.java, "-Xverify:all", "-jar", str(jar)], self.work, timeout=120)
        self.assertEqual(out.returncode, 0, out.stderr[-1000:]); self.assertEqual(out.stdout.strip(), expected)
    def test_negative_fail_closed_no_jar(self) -> None:
        for tag, mode, entry in [("badentry", "link", "nopeEntry"), ("drop", "drop", "entry")]:
            with self.subTest(case=tag):
                proc, jar = self.link(tag, mode, entry); self.assertNotEqual(proc.returncode, 0, proc.stdout[-1000:] + proc.stderr[-1000:]); self.assertFalse(jar.exists(), f"{tag}: jar written on failure")
if __name__ == "__main__": unittest.main()
