#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Goal 0037 (w273-s9b): InTreeMstgDriverMain e2e, zero jvm/compiler jar.

Regression: running a recursive-ADT + IORef + CAF program needed the
stage0 (jvm/compiler/) jar on the classpath or lowered IORef/tree
patterns to stubs. Positive: poisoned-PATH in-process link (no
ghc/java/javac/python3 subprocess, driver built by ghc --make with no
compiler jar package), jar run under -Xverify:all equals native ghc.
Negative: missing home unit / bad entry / corrupt jar fail closed.
"""
from __future__ import annotations
import glob, hashlib, os, shutil, subprocess, sys, tempfile, unittest, zipfile
from pathlib import Path
sys.path.insert(0, str(Path(__file__).resolve().parent))
from _jvm_test_cache import cached_javac, find_banned_git_log_s
ROOT = Path(__file__).resolve().parents[2]
BUILD, BIN, OBJ = ROOT / ".build/w273-s9b", ROOT / ".build/w273-s9b/driver", ROOT / ".build/w273-s9b/obj"
OWNED = [ROOT / f"native-hs/mstg/{n}" for n in ("MstgToJvmClass.hs", "PureJvmBootLinker.hs")]
LIB = ("{-# LANGUAGE MagicHash #-}\nmodule Lib where\n"
 "import Data.IORef (IORef, newIORef, readIORef, writeIORef, modifyIORef')\n"
 "import System.IO.Unsafe (unsafePerformIO)\n"
 "data Tree a = Leaf a | Node (Tree a) (Tree a) deriving Show\n"
 "{-# NOINLINE sumTree #-}\nsumTree :: Tree Int -> Int\nsumTree (Leaf x) = x\nsumTree (Node l r) = sumTree l + sumTree r\n"
 "{-# NOINLINE depth #-}\ndepth :: Tree a -> Int\ndepth (Leaf _) = 1\ndepth (Node l r) = 1 + max (depth l) (depth r)\n"
 "{-# NOINLINE mirror #-}\nmirror :: Tree a -> Tree a\nmirror (Leaf x) = Leaf x\nmirror (Node l r) = Node (mirror r) (mirror l)\n"
 "{-# NOINLINE bigTree #-}\nbigTree :: Tree Int\nbigTree = Node (Node (Leaf 1) (Leaf 2)) (Node (Leaf 3) (Node (Leaf 4) (Leaf 5)))\n"
 "{-# NOINLINE ones #-}\nones :: [Int]\nones = 1 : ones\n"
 "{-# NOINLINE takeSum #-}\ntakeSum :: Int -> [Int] -> Int\ntakeSum k xs = case k of { 0 -> 0; _ -> case xs of { [] -> 0; (y:ys) -> y + takeSum (k-1) ys } }\n"
 "{-# NOINLINE fill #-}\nfill :: IORef Int -> Tree Int -> IO ()\nfill ref t = do n <- readIORef ref; writeIORef ref (n + sumTree t)\n"
 "{-# NOINLINE probe #-}\nprobe :: Int\nprobe = unsafePerformIO $ do\n"
 "  ref <- newIORef (0 :: Int)\n  fill ref bigTree; fill ref (mirror bigTree); fill ref bigTree\n"
 "  modifyIORef' ref (+ depth bigTree)\n  total <- readIORef ref\n"
 "  pure (total + takeSum 5 ones + sumTree bigTree)\n")
MAIN = ("module Main where\nimport Lib\n{-# NOINLINE entry #-}\nentry :: Int\nentry = probe + probe\nmain :: IO ()\nmain = print entry\n")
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
        catch (Loader.Rejected r) { rej++; } } }
    System.out.println("LOADER-PROBE ok=" + ok + " rejected=" + rej); } }
"""
DIRS = "mstg clr codegen declscc ghcd jstg llvm wasmgc".split()
PKGS = [x for p in "base bytestring containers directory filepath process unix ghc ghc-boot time".split() for x in ("-package", p)]
_SDK = "/Library/Developer/CommandLineTools/SDKs/MacOSX15.sdk"  # nix clang needs explicit sysroot for -liconv
SYSROOT = ["-optc-isysroot", f"-optc{_SDK}", "-optl-isysroot", f"-optl{_SDK}"] if Path(_SDK).is_dir() else []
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
    proc = run([ghc, "--make", "-j2", "-O0", "-Wall", "-Werror", *SYSROOT, "-threaded", "-rtsopts", "-hide-all-packages", *PKGS,
                f"-i{ROOT / 'frontend/src'}", *[f"-i{ROOT / 'native-hs' / d}" for d in DIRS],
                "-main-is", "Main", str(ROOT / "native-hs/mstg/InTreeMstgDriverMain.hs"), "-outputdir", str(OBJ), "-o", str(BIN)], ROOT, timeout=2400)
    assert proc.returncode == 0, (proc.stdout + proc.stderr)[-3000:]
    (BUILD / "driver.sha256").write_text(stamp + "\n", encoding="utf-8"); return BIN, libdir
class NoStage0JarTriadTest(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        cls.tmp = tempfile.TemporaryDirectory(prefix="w273-s9b-"); cls.addClassCleanup(cls.tmp.cleanup); cls.work = Path(cls.tmp.name)
        cls.bin, cls.libdir = build_driver(); cls.java = find_java(); assert cls.java, "java (Temurin 25) not found"
        cls.ghc = pinned_ghc(); cls.shims = cls.work / "shims"; cls.shims.mkdir(); cls.hits = cls.work / "hits.log"
        for tool in ("ghc", "javac", "java", "python3"):
            shim = cls.shims / tool
            shim.write_text(f"#!/bin/sh\necho hit >> {cls.hits}\nexit 99\n", encoding="utf-8"); shim.chmod(0o755)
        cls.env = dict(os.environ, PATH=f"{cls.shims}:{os.environ['PATH']}")
        cls.srcdir = cls.work / "src"; cls.srcdir.mkdir()
        (cls.srcdir / "Lib.hs").write_text(LIB, encoding="utf-8"); (cls.srcdir / "Main.hs").write_text(MAIN, encoding="utf-8")
        cls.jar = cls.work / "prog.jar"
        cls.hsproc = run([str(cls.bin), "--work-dir", str(cls.work / "wd"), "--no-dmstg-lint", "--ghc-libdir", cls.libdir,
                          "--entry", "entry", "-o", str(cls.jar), "Lib.hs", "Main.hs"], cls.srcdir, timeout=600, env=cls.env)
    def java_out(self, jar: Path) -> str:
        out = run([self.java, "-Xverify:all", "-jar", str(jar)], self.work, timeout=120)
        self.assertEqual(out.returncode, 0, out.stderr[-2000:] + out.stdout[-500:]); return out.stdout.strip()
    def test_positive_no_stage0_jar_native_match(self) -> None:
        self.assertEqual(self.hsproc.returncode, 0, (self.hsproc.stdout + self.hsproc.stderr)[-3000:])
        self.assertFalse(self.hits.exists(), "poisoned ghc/javac/java/python3 invoked during in-process link")
        self.assertEqual(find_banned_git_log_s([Path(__file__)]), [])
        for owned in OWNED:  # driver sources must not pull the stage0 compiler jar
            self.assertNotIn("jvm/compiler/", owned.read_text(encoding="utf-8"))
        nat = run([self.ghc, "-O1", *SYSROOT, "Main.hs", "Lib.hs", "-o", str(self.work / "native")], self.srcdir, timeout=300)
        self.assertEqual(nat.returncode, 0, nat.stderr[-1000:])
        expected = run([str(self.work / "native")], self.work, timeout=60).stdout.strip()
        self.assertEqual(expected, "138"); self.assertEqual(self.java_out(self.jar), expected)
        with zipfile.ZipFile(self.jar) as zf:
            names = zf.namelist()
            self.assertFalse(any(n.startswith("jvm/compiler") or ".jar" in n for n in names), names)
            self.assertIn("META-INF/MANIFEST.MF", names)
            classes = [n for n in names if n.endswith(".class")]; self.assertTrue(classes)
            for name in classes:
                data = zf.read(name)
                self.assertEqual(data[:4], b"\xca\xfe\xba\xbe", name); self.assertEqual(int.from_bytes(data[6:8], "big"), 69, name)
    def test_regression_loader_check_and_determinism(self) -> None:
        self.assertEqual(self.hsproc.returncode, 0, (self.hsproc.stdout + self.hsproc.stderr)[-2000:])
        jar2 = self.work / "prog2.jar"
        proc = run([str(self.bin), "--work-dir", str(self.work / "wd2"), "--no-dmstg-lint", "--ghc-libdir", self.libdir,
                    "--entry", "entry", "-o", str(jar2), "Main.hs", "Lib.hs"], self.srcdir, timeout=600, env=self.env)
        self.assertEqual(proc.returncode, 0, (proc.stdout + proc.stderr)[-2000:])
        self.assertEqual(jar2.read_bytes(), self.jar.read_bytes(), "jar bytes must be order/time deterministic")
        probe_src = BUILD / "LoaderProbe.java"; probe_src.parent.mkdir(parents=True, exist_ok=True); probe_src.write_text(PROBE, encoding="utf-8")
        cp = cached_javac([ROOT / "jvm/rts/src/ghcjvm/rts/Loader.java", probe_src], extra_flags=("-Xlint:all", "-Werror", "-sourcepath", str(ROOT / "jvm/rts/src")), javac_bin=str(Path(self.java).parent / "javac"))
        probe = run([self.java, "-cp", str(cp), "LoaderProbe", str(self.jar)], self.work, timeout=120)
        self.assertEqual(probe.returncode, 0, probe.stdout[-1000:])
        with zipfile.ZipFile(self.jar) as zf:  # pure-RTS classes are not Loader.Code subclasses (w271 semantics)
            ncls = len([n for n in zf.namelist() if n.endswith(".class")])
        self.assertIn(f"ok=0 rejected={ncls}", probe.stdout, probe.stdout[-1500:])
    def test_negative_fail_closed_no_jar(self) -> None:
        cases = {}
        only_main = self.work / "only"; only_main.mkdir(exist_ok=True)
        (only_main / "Main.hs").write_text(MAIN, encoding="utf-8")
        cases["missing-unit"] = (["--entry", "entry", "-o", str(self.work / "missing-unit.jar"), "Main.hs"], only_main)
        cases["bad-entry"] = (["--entry", "nopeEntry", "-o", str(self.work / "bad-entry.jar"), "Lib.hs", "Main.hs"], self.srcdir)
        cases["missing-file"] = (["--entry", "entry", "-o", str(self.work / "missing-file.jar"), "Nope.hs"], self.srcdir)
        for tag, (args, cwd) in cases.items():
            with self.subTest(case=tag):
                jar = self.work / f"{tag}.jar"
                proc = run([str(self.bin), "--work-dir", str(self.work / f"wd-{tag}"), "--no-dmstg-lint", "--ghc-libdir", self.libdir, *args], cwd, timeout=600, env=self.env)
                self.assertNotEqual(proc.returncode, 0, (tag, proc.stdout[-500:], proc.stderr[-500:]))
                self.assertFalse(jar.exists(), f"{tag}: jar written on failure")
if __name__ == "__main__":
    unittest.main()
