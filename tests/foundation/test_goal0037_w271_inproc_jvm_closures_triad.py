#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Goal 0037 (w271-s9a): in-process multi-module closures/CAF/exception triad.
Regression: mutually recursive Bool closures shared the null
representation, HOF-returned closures, cross-module lvl collisions,
lifted Int entries ending in join applications, error stubbing to
null under catch#, recursive CAFs forcing their own blackhole, and
stackmap frames written top-first at heterogeneous joins.
Positive: poisoned-PATH link, java -Xverify:all prints the native
result (353), Loader.check classifies every bridge class.
Regression: .bmstg resume reproduces 353. Negative: missing home
unit, corrupt .bmstg, missing file, bad entry fail closed, no jar.
"""
from __future__ import annotations
import glob, hashlib, os, shutil, subprocess, sys, tempfile, unittest, zipfile
from pathlib import Path
sys.path.insert(0, str(Path(__file__).resolve().parent))
from _jvm_test_cache import cached_javac, find_banned_git_log_s
ROOT = Path(__file__).resolve().parents[2]
BUILD, BIN, OBJ = ROOT / ".build/w271-s9a", ROOT / ".build/w271-s9a/driver", ROOT / ".build/w271-s9a/obj"
OWNED = [ROOT / f"native-hs/mstg/{n}" for n in ("MstgToJvmClass.hs", "PureJvmBootLinker.hs", "InTreeMstgPipeline.hs", "InTreeMstgDriverMain.hs")]
LIB = ("{-# LANGUAGE MagicHash #-}\nmodule Lib where\nimport Control.Exception (try, evaluate, SomeException)\n"
 "import System.IO.Unsafe (unsafePerformIO)\nimport GHC.Types (IO (IO))\nimport GHC.Exts (raiseIO#)\n"
 "{-# NOINLINE evenF #-}\nevenF :: Int -> Bool\nevenF n = case n of 0 -> True; _ -> oddF (n-1)\n"
 "{-# NOINLINE oddF #-}\noddF :: Int -> Bool\noddF n = case n of 0 -> False; _ -> evenF (n-1)\n"
 "{-# NOINLINE fact #-}\nfact :: Int -> Int\nfact n = case n of 0 -> 1; _ -> n * fact (n-1)\n" "{-# NOINLINE applyTwice #-}\napplyTwice :: (Int -> Int) -> Int -> Int\napplyTwice f x = f (f x)\n" "{-# NOINLINE composeF #-}\ncomposeF :: (Int -> Int) -> (Int -> Int) -> Int -> Int\ncomposeF f g x = f (g x)\n"
 "{-# NOINLINE bump #-}\nbump :: Int -> Int\nbump x = x + 1\n" "{-# NOINLINE sumWith #-}\nsumWith :: (Int -> Int) -> [Int] -> Int\nsumWith f xs = go xs 0\n"
 "  where go [] acc = acc\n        go (y:ys) acc = go ys (acc + f y)\n"
 "{-# NOINLINE adder #-}\nadder :: Int -> Int -> Int\nadder n = \\m -> n + m\n"
 "{-# NOINLINE takeSum #-}\ntakeSum :: Int -> [Int] -> Int\ntakeSum k xs = case k of { 0 -> 0; _ -> case xs of { [] -> 0; (y:ys) -> y + takeSum (k-1) ys } }\n"
 "{-# NOINLINE ones #-}\nones :: [Int]\nones = 1 : ones\n" "{-# NOINLINE evens #-}\nevens :: [Int]\nevens = 0 : odds\n"
 "{-# NOINLINE odds #-}\nodds :: [Int]\nodds = 2 : evens\n" "{-# NOINLINE cafVal #-}\ncafVal :: Int\ncafVal = sumWith bump [1,2,3]\n"
 "{-# NOINLINE boom #-}\nboom :: Int\nboom = error \"boom-x\"\n"
 "{-# NOINLINE exnProbe #-}\nexnProbe :: Int\nexnProbe = unsafePerformIO $ do\n  r <- try (evaluate boom)\n  case r of Left (_ :: SomeException) -> pure 41; Right n -> pure (n + 1000)\n"
 "{-# NOINLINE raiseAction #-}\nraiseAction :: IO Int\nraiseAction = IO (\\s -> raiseIO# (userError \"io-boom\") s)\n"
 "{-# NOINLINE catchProbe #-}\ncatchProbe :: Int\ncatchProbe = unsafePerformIO $ do\n  r <- try raiseAction\n  case r of Left (_ :: SomeException) -> pure 2; Right n -> pure (n + 1000)\n")
MAIN = ("module Main where\nimport Lib\n"
        "{-# NOINLINE entry #-}\nentry :: Int\n"
        "entry = (case evenF 10 of True -> 100; False -> 0) + (case oddF 7 of True -> 10; False -> 0)\n"
        "      + fact 5 + applyTwice bump 3 + composeF bump bump 10 + sumWith (*2) [1,2,3] + adder 20 5\n"
        "      + takeSum 4 ones + takeSum 4 evens + cafVal + cafVal + exnProbe + catchProbe\n"
        "main :: IO ()\nmain = print entry\n")
PROBE = """import ghcjvm.rts.Loader;
import java.util.zip.ZipFile;
public class LoaderProbe {
  public static void main(String[] a) throws Exception {
    int ok = 0, rej = 0;
    try (ZipFile zf = new ZipFile(a[0])) { var es = zf.entries();
      while (es.hasMoreElements()) { var e = es.nextElement();
        if (!e.getName().endsWith(".class")) { continue; }
        String in = e.getName().substring(0, e.getName().length() - 6);
        try { Loader.check(in, in, zf.getInputStream(e).readAllBytes()); ok++; }
        catch (Loader.Rejected r) { rej++; System.out.println("LOADER-REJECT " + in + ": " + r.getMessage()); } } }
    System.out.println("LOADER-PROBE ok=" + ok + " rejected=" + rej); } }
"""
DIRS = "mstg clr codegen declscc ghcd jstg llvm wasmgc".split()
PKGS = [x for p in "base bytestring containers directory filepath process unix ghc ghc-boot time".split() for x in ("-package", p)]
def run(cmd, cwd, timeout=300, env=None):
    return subprocess.run(cmd, capture_output=True, text=True, cwd=str(cwd), timeout=timeout, env=env)
def pinned_ghc() -> str:
    hits = sorted(glob.glob("/nix/store/*ghc-jvm-native-oracle-9.14/bin/ghc"))
    return os.environ.get("PINNED_GHC") or (hits[-1] if hits else shutil.which("ghc") or "")
def find_java() -> str:
    cands = [os.path.join(os.environ["JAVA_HOME"], "bin", "java")] if os.environ.get("JAVA_HOME") else []
    cands += sorted(glob.glob("/nix/store/*temurin-bin-25*/bin/java")) + [shutil.which("java") or ""]
    return next((c for c in cands if c and Path(c).is_file()), "")
def build_driver() -> tuple[Path, str]:
    ghc = pinned_ghc(); assert ghc, "pinned GHC 9.14 not found"
    libdir = run([ghc, "--print-libdir"], ROOT, 60).stdout.strip()
    stamp = hashlib.sha256(b"".join(p.read_bytes() for p in OWNED) + Path(__file__).read_bytes()).hexdigest()
    if BIN.is_file() and (BUILD / "driver.sha256").is_file() and (BUILD / "driver.sha256").read_text().strip() == stamp:
        return BIN, libdir
    BUILD.mkdir(parents=True, exist_ok=True); OBJ.mkdir(parents=True, exist_ok=True)
    proc = run([ghc, "--make", "-j4", "-O0", "-Wall", "-Werror", "-threaded", "-rtsopts", "-hide-all-packages", *PKGS,
                f"-i{ROOT / 'frontend/src'}", *[f"-i{ROOT / 'native-hs' / d}" for d in DIRS],
                "-main-is", "Main", str(ROOT / "native-hs/mstg/InTreeMstgDriverMain.hs"), "-outputdir", str(OBJ), "-o", str(BIN)], ROOT, timeout=2400)
    assert proc.returncode == 0, (proc.stdout + proc.stderr)[-3000:]
    (BUILD / "driver.sha256").write_text(stamp + "\n", encoding="utf-8"); return BIN, libdir
class ClosuresTriadTest(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        cls.tmp = tempfile.TemporaryDirectory(prefix="w271-s9a-"); cls.addClassCleanup(cls.tmp.cleanup); cls.work = Path(cls.tmp.name)
        cls.bin, cls.libdir = build_driver(); cls.java = find_java(); assert cls.java, "java (Temurin 25) not found"
        cls.ghc = pinned_ghc(); cls.shims = cls.work / "shims"; cls.shims.mkdir(); cls.hits = cls.work / "hits.log"
        for tool in ("ghc", "javac", "java", "python3"):
            shim = cls.shims / tool
            shim.write_text(f"#!/bin/sh\necho hit >> {cls.hits}\nexit 99\n", encoding="utf-8"); shim.chmod(0o755)
        cls.env = dict(os.environ, PATH=f"{cls.shims}:{os.environ['PATH']}")
        cls.srcdir = cls.work / "src"; cls.srcdir.mkdir()
        (cls.srcdir / "Lib.hs").write_text(LIB, encoding="utf-8"); (cls.srcdir / "Main.hs").write_text(MAIN, encoding="utf-8")
        cls.bmdir = cls.work / "bmstg"
        cls.hsproc, cls.jar = ClosuresTriadTest.driver(cls, "hs", ["--ghc-libdir", cls.libdir, "--entry", "entry", "--bmstg-out", str(cls.bmdir), "-o", "hs.jar", "Lib.hs", "Main.hs"], cls.srcdir)
    def driver(self, tag: str, args: list[str], cwd: Path):
        out = self.work / f"{tag}.jar"; fixed = [str(out) if a.endswith(".jar") else a for a in args]
        return run([str(self.bin), "--work-dir", str(self.work / f"wd-{tag}"), "--no-dmstg-lint", *fixed], cwd, timeout=600, env=self.env), out
    def java_out(self, jar: Path) -> str:
        out = run([self.java, "-Xverify:all", "-jar", str(jar)], self.work, timeout=120)
        self.assertEqual(out.returncode, 0, out.stderr[-1000:]); return out.stdout.strip()
    def test_positive_hs_jar_native_loader(self) -> None:
        self.assertEqual(self.hsproc.returncode, 0, (self.hsproc.stdout + self.hsproc.stderr)[-2000:])
        self.assertFalse(self.hits.exists(), "poisoned ghc/javac/java/python3 invoked during in-process link")
        nat = run([self.ghc, "-O1", "Main.hs", "Lib.hs", "-o", str(self.work / "native")], self.srcdir, timeout=300)
        self.assertEqual(nat.returncode, 0, nat.stderr[-1000:])
        expected = run([str(self.work / "native")], self.work, timeout=60).stdout.strip()
        self.assertEqual(expected, "353"); self.assertEqual(self.java_out(self.jar), expected)
        self.assertEqual(find_banned_git_log_s([Path(__file__)]), [])
        for owned in OWNED:
            self.assertNotIn("jvm/compiler/", owned.read_text(encoding="utf-8"))
        with zipfile.ZipFile(self.jar) as zf:
            self.assertIn("Main-Class:", zf.read("META-INF/MANIFEST.MF").decode())
            classes = [n for n in zf.namelist() if n.endswith(".class")]; self.assertTrue(classes)
            for name in classes:
                data = zf.read(name)
                self.assertEqual(data[:4], b"\xca\xfe\xba\xbe", name); self.assertEqual(int.from_bytes(data[6:8], "big"), 69, name)
        probe_src = BUILD / "LoaderProbe.java"; probe_src.parent.mkdir(parents=True, exist_ok=True); probe_src.write_text(PROBE, encoding="utf-8")
        cp = cached_javac([ROOT / "jvm/rts/src/ghcjvm/rts/Loader.java", probe_src], extra_flags=("-Xlint:all", "-Werror", "-sourcepath", str(ROOT / "jvm/rts/src")), javac_bin=str(Path(self.java).parent / "javac"))
        probe = run([self.java, "-cp", str(cp), "LoaderProbe", str(self.jar)], self.work, timeout=120)
        self.assertEqual(probe.returncode, 0, probe.stdout[-1000:])
        rejects = [ln for ln in probe.stdout.splitlines() if ln.startswith("LOADER-REJECT")]
        self.assertEqual(len(rejects), len(classes), probe.stdout[-1500:])
        for ln in rejects:
            self.assertIn("superclass must be ghcjvm/rts/Code", ln)
    def test_regression_bmstg_resume_same_output(self) -> None:
        self.assertEqual(self.hsproc.returncode, 0, (self.hsproc.stdout + self.hsproc.stderr)[-2000:])
        self.assertTrue((self.bmdir / "Lib.bmstg").is_file() and (self.bmdir / "Main.bmstg").is_file())
        proc, jar = self.driver("resume", ["--entry", "entry", "-x", "bmstg", "-o", "resume.jar", str(self.bmdir / "Lib.bmstg"), str(self.bmdir / "Main.bmstg")], self.work)
        self.assertEqual(proc.returncode, 0, (proc.stdout + proc.stderr)[-2000:]); self.assertEqual(self.java_out(jar), "353")
    def test_negative_fail_closed_no_jar(self) -> None:
        corrupt = self.work / "Lib-corrupt.bmstg"
        data = bytearray((self.bmdir / "Lib.bmstg").read_bytes()); data[0] ^= 0xFF; corrupt.write_bytes(bytes(data))
        cases = {"missing-unit": ["--entry", "entry", "-o", "missing-unit.jar", str(self.bmdir / "Main.bmstg")],
                 "corrupt-bmstg": ["--entry", "entry", "-o", "corrupt-bmstg.jar", str(corrupt), str(self.bmdir / "Main.bmstg")],
                 "missing-file": ["--entry", "entry", "-o", "missing-file.jar", str(self.work / "Nope.bmstg")],
                 "bad-entry": ["--entry", "nopeEntry", "-o", "bad-entry.jar", str(self.bmdir / "Lib.bmstg"), str(self.bmdir / "Main.bmstg")]}
        for tag, args in cases.items():
            with self.subTest(case=tag):
                proc, jar = self.driver(tag, args, self.work)
                self.assertNotEqual(proc.returncode, 0, (tag, proc.stdout[-500:], proc.stderr[-500:]))
                self.assertFalse(jar.exists(), f"{tag}: jar written on failure")
                if tag == "missing-unit":
                    self.assertIn("unlinked", proc.stderr + proc.stdout)
if __name__ == "__main__":
    unittest.main()
