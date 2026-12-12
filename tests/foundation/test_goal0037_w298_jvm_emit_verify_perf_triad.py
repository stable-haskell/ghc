#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Goal 0037 w298-g01: JvmEmitVerify set-membership perf triad (INV-QUAL-007).
Regression: verifyEmittedClasses rescanned program names/allowlists per reference (quadratic elem/any): 20,000 synthetic classes did not finish in 20s pre-fix (72,836-class boot gate >26 min CPU).
Positive (+): allowlisted Object/Closure/Con$/UnboxedRet$/companion refs pass, the 20,000-class set verifies in <15s, and a real stage1 JVM jar runs under java -Xverify:all (=42) with Loader.check classifying every class.
Negative (-): non-allowlisted RTS, Throwable, IOOBE, java/lang/System, duplicate and empty names all fail closed naming the cause.
"""
from __future__ import annotations
import glob, os, shutil, subprocess, sys, tempfile, unittest, zipfile
from pathlib import Path
sys.path.insert(0, str(Path(__file__).resolve().parent))
from _jvm_test_cache import cached_javac, find_banned_git_log_s
ROOT = Path(__file__).resolve().parents[2]
GATE = ROOT / "native-hs/mstg/JvmEmitVerify.hs"
BIN = ROOT / ".build/goal0037/stage1/ghc"
PINNED = "/nix/store/cl4yyabnr48mw07ysydiq00lm7605sjk-ghc-9.14.1/bin/ghc"
HARNESS = """module Main (main) where
import qualified Data.ByteString as BS
import Data.Word (Word8)
import JvmEmitVerify (verifyEmittedClasses)
import System.CPUTime (getCPUTime)
import System.Environment (getArgs)
utf8 :: String -> BS.ByteString
utf8 s = BS.pack ([1, fromIntegral (length s `div` 256), fromIntegral (length s `mod` 256)] ++ map (fromIntegral . fromEnum) s :: [Word8])
mkClass :: String -> [String] -> BS.ByteString
mkClass owner refs = BS.pack ([0xCA,0xFE,0xBA,0xBE,0,0,0,69,0,count] :: [Word8]) <> BS.concat entries <> BS.pack ([0,2,0,2,0,0,0] :: [Word8])
  where
    names = owner : refs
    count = fromIntegral (1 + 2 * length names)
    entries = concatMap entryOf (zip [1 :: Int ..] names)
    entryOf (i, n) = [utf8 n, BS.pack [7,0,fromIntegral (2 * i - 1)]]
showV :: String -> [(String, BS.ByteString)] -> String
showV m cs = case verifyEmittedClasses m cs of Left e -> "LEFT " ++ e; Right _ -> "RIGHT"
main :: IO ()
main = do
  args <- getArgs
  case args of
    ("syn" : owner : refs) -> putStrLn (showV owner [(owner, mkClass owner refs)])
    ["mass", ns] -> do
      let n = read ns :: Int
          ownerOf :: Int -> String
          ownerOf i = "hs/M" ++ show i
          classes = [(ownerOf i, mkClass (ownerOf i) ["java/lang/Object", "ghcjvm/rts/Closure", ownerOf i ++ "$Inner", "hs/M0"]) | i <- [0 .. n - 1]]
      t0 <- getCPUTime
      case verifyEmittedClasses (ownerOf 0) classes of
        Left e -> putStrLn ("LEFT " ++ e)
        Right rep -> do t1 <- getCPUTime; putStrLn ("RIGHT cpu_ms=" ++ show ((t1 - t0) `div` 1000000000) ++ " " ++ show rep)
    ["dup"] -> putStrLn (showV "hs/A" [("hs/A", mkClass "hs/A" []), ("hs/A", mkClass "hs/A" [])])
    ["emptyname"] -> putStrLn (showV "" [("", mkClass "" [])])
    _ -> putStrLn "LEFT usage"
"""
PROBE = """import ghcjvm.rts.Loader;
import java.util.zip.ZipFile;
public class LoaderProbe {
  public static void main(String[] a) throws Exception {
    int ok = 0, rej = 0;
    try (ZipFile zf = new ZipFile(a[0])) {
      var es = zf.entries();
      while (es.hasMoreElements()) {
        var e = es.nextElement();
        if (!e.getName().endsWith(".class")) continue;
        String n = e.getName().substring(0, e.getName().length() - 6);
        try { Loader.check(n, n, zf.getInputStream(e).readAllBytes()); ok++; } catch (Loader.Rejected r) { rej++; }
      }
    }
    System.out.println("LOADER-PROBE ok=" + ok + " rejected=" + rej);
  }
}
"""
def run(cmd, cwd, timeout=600, env=None):
    return subprocess.run(cmd, capture_output=True, text=True, cwd=str(cwd), timeout=timeout, env=env)
def find_java():
    cands = ([os.path.join(os.environ["JAVA_HOME"], "bin", "java")] if os.environ.get("JAVA_HOME") else [])
    return next((c for c in cands + sorted(glob.glob("/nix/store/*temurin-bin-25*/bin/java")) + [shutil.which("java") or ""] if c and Path(c).is_file()), "")
def pinned_ghc():
    return os.environ.get("PINNED_GHC") or (PINNED if Path(PINNED).is_file() else shutil.which("ghc") or "")
def build_stage1():
    if BIN.is_file() and BIN.stat().st_mtime >= GATE.stat().st_mtime: return
    env = dict(os.environ, PINNED_GHC=pinned_ghc())
    r = subprocess.run(["make", "-f", "mk/goal0037-stage12.mk", "stage1"], cwd=str(ROOT), capture_output=True, text=True, timeout=3600, env=env)
    assert r.returncode == 0 and BIN.is_file(), (r.stdout + r.stderr)[-3000:]
class EmitVerifyPerfTriad(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        cls.tmp = tempfile.TemporaryDirectory(prefix="w298-"); cls.addClassCleanup(cls.tmp.cleanup)
        cls.work = Path(cls.tmp.name); cls.java = find_java(); assert cls.java, "java25 not found"
        src = cls.work / "Main.hs"; src.write_text(HARNESS)
        (cls.work / "obj").mkdir()
        ghc = pinned_ghc(); assert ghc and Path(ghc).is_file(), "pinned GHC 9.14 not found"
        cls.harness = cls.work / "harness"
        r = run([ghc, "-O2", "-Wall", "-Werror", f"-i{ROOT / 'native-hs/mstg'}", "-outputdir", str(cls.work / "obj"),
                 "-package", "bytestring", "-package", "containers", str(src), "-o", str(cls.harness)], cls.work, timeout=300)
        assert r.returncode == 0 and cls.harness.is_file(), (r.stdout + r.stderr)[-3000:]
    def harness_run(self, *args):
        p = run([str(self.harness), *args], self.work, timeout=300)
        self.assertEqual(p.returncode, 0, (p.stdout + p.stderr)[-2000:])
        return p.stdout.strip()
    def test_regression_mass_set_fast(self):
        out = self.harness_run("mass", "20000")
        self.assertTrue(out.startswith("RIGHT"), out)
        cpu_ms = int(out.split("cpu_ms=")[1].split()[0])
        self.assertLess(cpu_ms, 15000, f"20k-class verify took {cpu_ms}ms (quadratic rescan?)"); self.assertIn("evrClasses = 20000", out)
    def test_positive_allowlist_and_real_jar(self):
        out = self.harness_run("syn", "hs/A", "java/lang/Object", "ghcjvm/rts/Closure",
                               "ghcjvm/rts/Con$W3", "ghcjvm/rts/UnboxedRet$RetRR", "hs/A$Inner")
        self.assertEqual(out, "RIGHT")
        build_stage1()
        (self.work / "Hello.hs").write_text("module Hello where\nentry = 42\n")
        jar = self.work / "hello.jar"
        p = run([str(BIN), "--target=jvm", "-o", str(jar), "Hello.hs"], self.work, timeout=600)
        self.assertEqual(p.returncode, 0, (p.stdout + p.stderr)[-2000:])
        v = run([self.java, "-Xverify:all", "-jar", str(jar)], self.work, timeout=300)
        self.assertEqual(v.returncode, 0, v.stderr[-2000:]); self.assertEqual(v.stdout.strip(), "42")
        lp = ROOT / "jvm/rts/src/ghcjvm/rts/Loader.java"
        lp = lp if lp.is_file() else Path("/Users/angerman/Projects/zw3rk/jvm-ghc/jvm/rts/src/ghcjvm/rts/Loader.java")
        src = self.work / "LoaderProbe.java"; src.write_text(PROBE)
        cp = cached_javac([lp, src], extra_flags=("-Xlint:all", "-Werror", "-sourcepath", str(lp.parents[2])),
                          javac_bin=str(Path(self.java).parent / "javac"))
        probe = run([self.java, "-cp", str(cp), "LoaderProbe", str(jar)], self.work, timeout=300)
        self.assertEqual(probe.returncode, 0, probe.stdout[-1000:] + probe.stderr[-1000:])
        with zipfile.ZipFile(jar) as zf: n = sum(1 for x in zf.namelist() if x.endswith(".class"))
        line = [x for x in probe.stdout.splitlines() if x.startswith("LOADER-PROBE")][0]
        self.assertEqual(int(line.split("ok=")[1].split()[0]) + int(line.split("rejected=")[1].split()[0]), n)
        self.assertEqual(find_banned_git_log_s([Path(__file__)]), [])
    def test_negative_fail_closed(self):
        for ref in ("ghcjvm/rts/NotAllowed", "java/lang/Throwable",
                    "java/lang/IndexOutOfBoundsException", "java/lang/System"):
            with self.subTest(ref=ref):
                out = self.harness_run("syn", "hs/A", ref)
                self.assertTrue(out.startswith("LEFT"), out)
                self.assertIn(ref, out)
        self.assertIn("duplicate class name hs/A", self.harness_run("dup"))
        self.assertIn("empty name", self.harness_run("emptyname"))
if __name__ == "__main__":
    unittest.main()
