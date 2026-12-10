#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Goal 0037 (w277-s9d): in-process JVM boot-archive executable triad.
Regression: retained w275-s9c sequential MutVar/MVar lowering was absent on
this branch (tryPut/isEmpty/atomicModify programs refused by the boot linker),
and a no---entry .hs link could refuse when entry+main were both bound.
Positive: Lib imports boot modules Data.List/Data.Maybe plus IORef/MVar
tryPut/isEmpty; Util is a leaf imported by Lib; Main imports Lib+Util. InTreeMstgDriverMain
(no jvm/compiler subprocess, poisoned PATH) links .hs -> self-contained
runnable jar; java -Xverify:all prints the native result; Loader.check via
cached_javac classifies every class. Negative: forkIO, missing home unit,
and bad entry fail closed with no jar written.
"""
from __future__ import annotations
import glob, hashlib, os, shutil, subprocess, sys, tempfile, unittest, zipfile
from pathlib import Path
sys.path.insert(0, str(Path(__file__).resolve().parent))
from _jvm_test_cache import cached_javac, find_banned_git_log_s
ROOT = Path(__file__).resolve().parents[2]
BUILD, BIN, OBJ = ROOT / ".build/w277-s9d", ROOT / ".build/w277-s9d/driver", ROOT / ".build/w277-s9d/obj"
OWNED = [ROOT / f"native-hs/mstg/{n}" for n in ("InTreeMstgPipeline.hs", "InTreeMstgDriverMain.hs")]
LIB = ("module Lib where\nimport Data.List (foldl')\nimport Data.Maybe (fromMaybe)\n"
       "import Data.IORef (newIORef, readIORef, writeIORef, modifyIORef')\n"
       "import Control.Concurrent.MVar (MVar, newEmptyMVar, isEmptyMVar, tryPutMVar, takeMVar)\nimport Util (adjust)\n"
       "{-# NOINLINE total #-}\ntotal :: [Int] -> Int\ntotal xs = foldl' (+) 0 xs\n"
       "{-# NOINLINE pick #-}\npick :: Maybe Int -> Int\npick = fromMaybe 41\n"
       "{-# NOINLINE mutableRound #-}\nmutableRound :: IO Int\n"
       "mutableRound = do ref <- newIORef (40 :: Int); modifyIORef' ref (+ 2); v1 <- readIORef ref; writeIORef ref (v1 + 1); v2 <- readIORef ref; mv <- newEmptyMVar :: IO (MVar Int); e0 <- isEmptyMVar mv; p0 <- tryPutMVar mv 41; e1 <- isEmptyMVar mv; v3 <- takeMVar mv; pure (adjust (v2 + v3 + (if e0 then 1 else 1000) + (if p0 then 2 else 2000) + (if e1 then 4000 else 4)))\n"
       "")
UTIL = ("module Util where\n{-# NOINLINE adjust #-}\nadjust :: Int -> Int\nadjust x = x + 1\n")
MAIN = ("module Main where\nimport Lib (mutableRound, total, pick)\nimport System.IO.Unsafe (unsafePerformIO)\n{-# NOINLINE entry #-}\nentry :: Int\nentry = unsafePerformIO $ do m <- mutableRound; pure (m + total [1, 2, 3] + pick Nothing + total [10])\nmain :: IO ()\nmain = print entry\n")
FORK = ("module Lib where\nimport Control.Concurrent (forkIO)\nimport Control.Concurrent.MVar (MVar, newEmptyMVar, putMVar, takeMVar)\n"
        "import System.IO.Unsafe (unsafePerformIO)\n{-# NOINLINE entry #-}\nentry :: Int\n"
        "entry = unsafePerformIO $ do mv <- newEmptyMVar :: IO (MVar Int); _ <- forkIO (putMVar mv 41); takeMVar mv\n")
PROBE = ("import ghcjvm.rts.Loader; import java.util.zip.ZipFile;\n"
         "public class LoaderProbe {\n"
         "  public static void main(String[] a) throws Exception { int ok = 0, rej = 0;\n"
         "    try (ZipFile zf = new ZipFile(a[0])) { var es = zf.entries(); while (es.hasMoreElements()) { var e = es.nextElement(); if (!e.getName().endsWith(\".class\")) { continue; } String in = e.getName().substring(0, e.getName().length() - 6); try { Loader.check(in, in, zf.getInputStream(e).readAllBytes()); ok++; } catch (Loader.Rejected r) { rej++; System.out.println(\"LOADER-REJECT \" + in + \": \" + r.getMessage()); } } }\n"
         "    System.out.println(\"LOADER-PROBE ok=\" + ok + \" rejected=\" + rej); } }\n")
DIRS = "mstg clr codegen declscc ghcd jstg llvm wasmgc".split()
PKGS = [x for p in "base bytestring containers directory filepath process unix ghc ghc-boot time".split() for x in ("-package", p)]
def run(cmd, cwd, timeout=300, env=None):
    return subprocess.run(cmd, capture_output=True, text=True, cwd=str(cwd), timeout=timeout, env=env)
def pinned_ghc() -> str:
    hits = sorted(glob.glob("/nix/store/*ghc-9.14.1/bin/ghc"))
    cands = [os.environ.get("PINNED_GHC") or "", hits[-1] if hits else "", shutil.which("ghc") or ""]
    for c in cands:
        if c and "9.14" in run([c, "--version"], ROOT, 60).stdout: return c
    return next((c for c in cands if c and Path(c).is_file()), "")
def find_java() -> str:
    cands = [os.path.join(os.environ["JAVA_HOME"], "bin", "java")] if os.environ.get("JAVA_HOME") else []
    cands += sorted(glob.glob("/nix/store/*temurin-bin-25*/bin/java")) + [shutil.which("java") or ""]
    return next((c for c in cands if c and Path(c).is_file()), "")
def build_driver() -> tuple[Path, str]:
    ghc = pinned_ghc(); assert ghc, "pinned GHC 9.14 not found"
    libdir = run([ghc, "--print-libdir"], ROOT, 60).stdout.strip()
    stamp = hashlib.sha256(b"".join(p.read_bytes() for p in OWNED) + Path(__file__).read_bytes()).hexdigest()
    if BIN.is_file() and (BUILD / "driver.sha256").is_file() and (BUILD / "driver.sha256").read_text().strip() == stamp: return BIN, libdir
    BUILD.mkdir(parents=True, exist_ok=True); OBJ.mkdir(parents=True, exist_ok=True)
    proc = run([ghc, "--make", "-j2", "-O0", "-Wall", "-Werror", "-Wincomplete-uni-patterns", "-Wincomplete-record-updates", "-threaded", "-rtsopts", "-hide-all-packages", *PKGS,
                f"-i{ROOT / 'frontend/src'}", *[f"-i{ROOT / 'native-hs' / d}" for d in DIRS],
                "-main-is", "Main", str(ROOT / "native-hs/mstg/InTreeMstgDriverMain.hs"), "-outputdir", str(OBJ), "-o", str(BIN)], ROOT, timeout=2400)
    assert proc.returncode == 0, (proc.stdout + proc.stderr)[-3000:]
    (BUILD / "driver.sha256").write_text(stamp + "\n", encoding="utf-8"); return BIN, libdir
class InProcJvmBootExeTest(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        cls.tmp = tempfile.TemporaryDirectory(prefix="w277-s9d-"); cls.addClassCleanup(cls.tmp.cleanup); cls.work = Path(cls.tmp.name)
        cls.bin, cls.libdir = build_driver(); cls.java = find_java(); assert cls.java, "java (Temurin 25) not found"
        cls.ghc = pinned_ghc(); cls.shims = cls.work / "shims"; cls.shims.mkdir(); cls.hits = cls.work / "hits.log"
        for tool in ("ghc", "javac", "java", "python3"):
            s = cls.shims / tool; s.write_text(f"#!/bin/sh\necho hit >> {cls.hits}\nexit 99\n", encoding="utf-8"); s.chmod(0o755)
        cls.env = dict(os.environ, PATH=f"{cls.shims}:{os.environ['PATH']}")
        cls.srcdir = cls.work / "src"; cls.srcdir.mkdir()
        for name, text in (("Lib.hs", LIB), ("Util.hs", UTIL), ("Main.hs", MAIN)): (cls.srcdir / name).write_text(text, encoding="utf-8")
        cls.forkdir = cls.work / "src-fork"; cls.forkdir.mkdir()
        (cls.forkdir / "Lib.hs").write_text(FORK, encoding="utf-8"); (cls.forkdir / "Main.hs").write_text("module Main where\nimport Lib (entry)\nmain :: IO ()\nmain = print entry\n", encoding="utf-8")
        cls.bmdir = cls.work / "bmstg"
        cls.hsproc, cls.jar = cls.drive("hs", ["--ghc-libdir", cls.libdir, "--entry", "entry", "--bmstg-out", str(cls.bmdir), "-o", "hs.jar", "Lib.hs", "Util.hs", "Main.hs"], cls.srcdir)
        nat = run([cls.ghc, "-O1", "Main.hs", "Util.hs", "Lib.hs", "-o", str(cls.work / "native")], cls.srcdir, timeout=300); assert nat.returncode == 0, nat.stderr[-1000:]
        cls.expected = run([str(cls.work / "native")], cls.work, timeout=60).stdout.strip(); assert cls.expected == "149", cls.expected
    @classmethod
    def drive(cls, tag: str, args: list[str], cwd: Path):
        out = cls.work / f"{tag}.jar"; fixed = [str(out) if a.endswith(".jar") else a for a in args]
        return run([str(cls.bin), "--work-dir", str(cls.work / f"wd-{tag}"), "--no-dmstg-lint", *fixed], cwd, timeout=900, env=cls.env), out
    def java_out(self, jar: Path) -> str:
        out = run([self.java, "-Xverify:all", "-jar", str(jar)], self.work, timeout=180)
        self.assertEqual(out.returncode, 0, out.stderr[-1000:]); return out.stdout.strip()
    def test_regression_mutable_primops_and_default_entry(self) -> None:
        self.assertEqual(self.hsproc.returncode, 0, (self.hsproc.stdout + self.hsproc.stderr)[-2000:])
        self.assertFalse(self.hits.exists(), "poisoned ghc/javac/java/python3 invoked during in-process link")
        self.assertEqual(self.java_out(self.jar), self.expected)
        proc, jar = self.drive("noentry-hs", ["--ghc-libdir", self.libdir, "-o", "noentry-hs.jar", "Lib.hs", "Util.hs", "Main.hs"], self.srcdir)
        self.assertEqual(proc.returncode, 0, (proc.stdout + proc.stderr)[-2000:]); self.assertEqual(self.java_out(jar), self.expected)
        self.assertTrue((self.bmdir / "Lib.bmstg").is_file() and (self.bmdir / "Util.bmstg").is_file() and (self.bmdir / "Main.bmstg").is_file())
        proc, jar = self.drive("noentry-resume", ["-x", "bmstg", "-o", "noentry-resume.jar", str(self.bmdir / "Lib.bmstg"), str(self.bmdir / "Util.bmstg"), str(self.bmdir / "Main.bmstg")], self.work)
        self.assertEqual(proc.returncode, 0, (proc.stdout + proc.stderr)[-2000:]); self.assertEqual(self.java_out(jar), self.expected)
    def test_positive_boot_archive_xverify_loader(self) -> None:
        self.assertEqual(find_banned_git_log_s([Path(__file__)]), [])
        for owned in OWNED: self.assertNotIn("jvm" + "/compiler/", owned.read_text(encoding="utf-8"))
        with zipfile.ZipFile(self.jar) as zf:
            self.assertIn("Main-Class:", zf.read("META-INF/MANIFEST.MF").decode())
            classes = [n for n in zf.namelist() if n.endswith(".class")]; self.assertTrue(classes)
            for name in classes:
                data = zf.read(name); self.assertEqual(data[:4], b"\xca\xfe\xba\xbe", name); self.assertEqual(int.from_bytes(data[6:8], "big"), 69, name)
        src = BUILD / "LoaderProbe.java"; src.parent.mkdir(parents=True, exist_ok=True); src.write_text(PROBE, encoding="utf-8")
        cp = cached_javac([ROOT / "jvm/rts/src/ghcjvm/rts/Loader.java", src], extra_flags=("-Xlint:all", "-Werror", "-sourcepath", str(ROOT / "jvm/rts/src")), javac_bin=str(Path(self.java).parent / "javac"))
        probe = run([self.java, "-cp", str(cp), "LoaderProbe", str(self.jar)], self.work, timeout=180)
        self.assertEqual(probe.returncode, 0, probe.stdout[-1000:])
        for ln in probe.stdout.splitlines():
            if ln.startswith("LOADER-REJECT"): self.assertIn("superclass must be ghcjvm/rts/Code", ln)
    def test_negative_fail_closed_no_jar(self) -> None:
        cases = {"fork": (["--ghc-libdir", self.libdir, "--entry", "entry", "-o", "fork.jar", "Lib.hs", "Main.hs"], self.forkdir, "fork#"),
                 "missing-unit": (["--entry", "entry", "-x", "bmstg", "-o", "missing-unit.jar", str(self.bmdir / "Main.bmstg")], self.work, "unlinked"),
                 "bad-entry": (["--entry", "nopeEntry", "-o", "bad-entry.jar", "Lib.hs", "Main.hs"], self.srcdir, "")}
        for tag, (args, cwd, needle) in cases.items():
            with self.subTest(case=tag):
                proc, jar = self.drive(tag, args, cwd)
                self.assertNotEqual(proc.returncode, 0, (tag, proc.stdout[-500:], proc.stderr[-500:])); self.assertFalse(jar.exists(), f"{tag}: jar written on failure")
                if needle: self.assertIn(needle, proc.stderr + proc.stdout)
if __name__ == "__main__":
    unittest.main()
