#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Verify a nullary two-result join in the real pinned dump and execute both branches.
The loop count uses the low 16 bits while the accumulator carries the entire Int#.
"""
from __future__ import annotations
import os, re, shutil, subprocess, sys, tempfile, unittest
from pathlib import Path
ROOT = Path(__file__).resolve().parents[2]
EXE = Path(os.environ.get("GHC_JVM_EXE_GHC", ROOT / ".build/goal0037/stage1/ghc"))
RTS = Path(os.environ.get("GHC_JVM_RTS_JAR", ROOT / ".build/jvm/ghc-jvm-rts.jar"))
BOOT = Path(os.environ.get("BOOT_ARCHIVE_JAR", ROOT / ".build/boot-archive/boot-archive.jar"))
LIBDIR = Path(os.environ.get("GHC_JVM_GHC_LIBDIR", ROOT / ".build/goal0037/stage1/lib/ghc-9.14.1/lib"))
ABI = "--rts-abi=production"
SRC = """{-# LANGUAGE MagicHash, NoImplicitPrelude, UnboxedTuples #-}
module JoinLive where
import GHC.Prim
{-# NOINLINE expensive #-}
expensive :: Int# -> (# Int#, Int# #)
expensive x = quotRemInt# x 10#
{-# NOINLINE check #-}
check :: Int# -> (# Int#, Int# #)
check x = case (case x <# 0# of { 1# -> 0# ; _ -> x <# 10# }) of
  1# -> (# 0#, x #)
  _ -> expensive x
shared :: Int# -> Int#
shared x = case check x of (# q, r #) -> q -# r
pairOf :: Int# -> (# Int#, Int# #)
pairOf x = case x <# 0# of
  1# -> p
  _  -> p
  where p = quotRemInt# (x +# 1#) 10#
fromPair :: Int# -> Int#
fromPair x = case pairOf x of (# q, r #) -> q *# 3# +# r
loopStep :: Int# -> Int# -> Int#
loopStep n acc = case n <# 1# of
  1# -> case quotRemInt# acc 100# of (# q, r #) -> q +# r
  _  -> case quotRemInt# acc 100# of (# q, r #) -> loopStep (n -# 1#) (q +# r)
entry :: Int# -> Int#
entry x = loopStep (andI# x 65535#) x
"""
BAD_UNKNOWN = SRC.replace("quotRemInt# x 10#", "quotRemInt# missing 10#", 1)
BAD_TYPE = SRC.replace("q -# r", 'q -# "x"', 1)
PROBE = """
import ghcjvm.rts.*; import java.util.zip.ZipFile;
public class LoaderProbe {
  public static void main(String[] a) throws Exception {
    try (ZipFile zf = new ZipFile(a[0])) {
      if (zf.getEntry(a[1] + ".class") == null) { System.out.println("LOADER-MISSING " + a[1]); System.exit(2); }
      try { Loader.check(a[1], a[1], zf.getInputStream(zf.getEntry(a[1] + ".class")).readAllBytes()); System.out.println("LOADER-OK " + a[1]); }
      catch (Loader.Rejected r) { System.out.println("LOADER-REJECT " + a[1] + ": " + r.getMessage()); System.exit(3); }
    } } }
"""
JOIN_RE = re.compile(r'\(closure\s+"jumped-to"\s+"[^"]*"\s+\(free\b(?:\s*\(ident [^()]*\))*\)\n(?P<i>[ ]*)\(args\)\n.*?\n(?P=i)\(reps((?: "[^"]*")*)\)', re.S)
def find_jdk_bin() -> Path:
    jh = Path(os.environ.get("JAVA_HOME", ""))
    if (jh / "bin/java").is_file(): return jh / "bin"
    found = shutil.which("java")
    return Path(found).parent if found else Path("")

def nullary_join_reps(dump: bytes):
    """Reps of every nullary jumped-to closure in a -ddump-mstg dump."""
    text = dump.decode("utf-8", "replace")
    return [re.findall(r'"([^"]*)"', m.group(2)) for m in JOIN_RE.finditer(text)]

def qr(x, d=10):
    q = abs(x) // d
    if x < 0: q = -q
    return q, x - q * d
def wrap(v):
    return ((v + (1 << 63)) % (1 << 64)) - (1 << 63)

def loop_model(n, acc):  # mirror loopStep
    while True:
        q, r = qr(acc, 100)
        if n < 1: return wrap(q + r)
        acc, n = q + r, n - 1

class ProductionJoinTriadTest(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        for path, tag in ((EXE, "GHC_JVM_EXE_GHC"), (RTS, "GHC_JVM_RTS_JAR"), (BOOT, "BOOT_ARCHIVE_JAR")):
            if not path.is_file(): raise unittest.SkipTest(f"missing {tag} artifact: {path}")
        cls.jdk = find_jdk_bin()
        if not (cls.jdk / "java").is_file() or not (cls.jdk / "javac").is_file():
            raise unittest.SkipTest("no JDK (set JAVA_HOME)")
        tmp = tempfile.TemporaryDirectory(prefix="joinlive-"); cls.addClassCleanup(tmp.cleanup)
        cls.cwd = Path(tmp.name).resolve()
        for src, dst in ((RTS, "rts.jar"), (BOOT, "boot.jar")): shutil.copyfile(src, cls.cwd / dst)
        (cls.cwd / "LoaderProbe.java").write_text(PROBE, encoding="utf-8")
        subprocess.run([str(cls.jdk / "javac"), "-cp", "rts.jar", "LoaderProbe.java"],
                       cwd=cls.cwd, check=True, timeout=60, capture_output=True)
        cls.shims = cls.cwd / "shims"; cls.shims.mkdir()
        for name in ("java", "javac", "ghc", "python", "python3"):
            stub = cls.shims / name; stub.write_text("#!/bin/sh\necho hit >> hits\nexit 99\n", encoding="utf-8"); stub.chmod(0o700)
        cls.env = dict(os.environ, PATH=f"{cls.shims}:{os.environ['PATH']}", BOOT_ARCHIVE_JAR=str(BOOT))
        if LIBDIR.is_dir(): cls.env["GHC_JVM_GHC_LIBDIR"] = str(LIBDIR)
    def compile_src(self, text, ok=True):
        (self.cwd / "JoinLive.hs").write_text(text, encoding="utf-8")
        jar = self.cwd / "two.jar"
        if jar.exists(): jar.unlink()
        res = subprocess.run([str(EXE), "--target=jvm", ABI, "--boot-archive", "-O1",
                              "-ddump-mstg", "-o", "two.jar", "JoinLive.hs"],
                             cwd=self.cwd, timeout=300, capture_output=True, env=self.env)
        self.assertFalse((self.cwd / "hits").exists(), "external tool invoked")
        self.assertEqual(res.returncode == 0, ok, res.stderr[:2000])
        if not ok: self.assertFalse(jar.exists(), "refused compile wrote a jar")
        return res
    def java(self, *args):
        cmd = [str(self.jdk / "java"), "-Xverify:all", "-Xmx256m", "-XX:ActiveProcessorCount=2",
               "-XX:-UsePerfData", "-cp", "rts.jar:boot.jar:.:two.jar", *args]
        if sys.platform == "darwin":
            policy = ('(version 1)(allow default)(deny network*)(deny file-write*)'
                      f'(allow file-write* (subpath "{self.cwd}") (literal "/dev/null"))'
                      '(deny file-read* (subpath "/Users"))')
            cmd = ["/usr/bin/sandbox-exec", "-p", policy, *cmd]
        res = subprocess.run(cmd, cwd=self.cwd, timeout=120, capture_output=True)
        self.assertEqual(res.returncode, 0, res.stdout + res.stderr[:2000])
        return res.stdout.decode()
    def entry(self, name, x):
        return self.java("ghcjvm.rts.Main", "two.jar", "JoinLive." + name, str(x)).strip()
    def test_regression_shared_quotrem_continuation_proven_join(self):
        res = self.compile_src(SRC)
        reps = nullary_join_reps(res.stderr)
        self.assertIn(["int", "int"], reps,
                        f"no nullary multi-result/void jumped-to join in -O1 dump; census={reps}")
        self.assertIn("LOADER-OK hs/main/JoinLive", self.java("LoaderProbe", "two.jar", "hs/main/JoinLive"))
        for x in (37, -37, 0, 9, -9, 10, -10, 1 << 62, -(1 << 63), (1 << 63) - 1):
            q, r = qr(x)
            self.assertEqual(self.entry("shared", x), str(wrap(q - r)), x)
    def test_positive_pair_and_loop_continuations(self):
        self.compile_src(SRC)
        for x in (59, -61, 90, -91, 0):
            q, r = qr(x + 1)
            self.assertEqual(self.entry("fromPair", x), str(wrap(3 * q + r)), x)
        for x in (5, 12345, -987654321, (1 << 40) + 7):
            self.assertEqual(self.entry("entry", x), str(loop_model(x & 65535, x)), x)
    def test_negative_malformed_continuations_refused(self):
        self.assertNotEqual(BAD_UNKNOWN, SRC); self.assertNotEqual(BAD_TYPE, SRC)
        self.compile_src(BAD_UNKNOWN, ok=False)
        self.compile_src(BAD_TYPE, ok=False)
        self.compile_src(SRC)
        q, r = qr(37)
        self.assertEqual(self.entry("shared", 37), str(q - r))

if __name__ == "__main__":
    unittest.main()
