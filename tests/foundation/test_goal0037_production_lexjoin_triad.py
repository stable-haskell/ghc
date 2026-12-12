#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Recursive worker referring to an outer zero-arg join (lexjoin).

Live shape from explore24/probe22: GHC factors the shared
``expensive`` continuation into a nullary jumped-to join that the
recursive ``go`` tail-jumps to. Before join-capture expansion this
refused with ``variable lane mismatch $j``.
"""
from __future__ import annotations
import os, re, shutil, subprocess, sys, tempfile, unittest
from pathlib import Path
ROOT = Path(__file__).resolve().parents[2]
EXE = Path(os.environ.get("GHC_JVM_EXE_GHC", ROOT / ".build/goal0037/stage1/ghc"))
RTS = Path(os.environ.get("GHC_JVM_RTS_JAR", ROOT / ".build/jvm/ghc-jvm-rts.jar"))
BOOT = Path(os.environ.get("BOOT_ARCHIVE_JAR", ROOT / ".build/boot-archive/boot-archive.jar"))
LIBDIR = Path(os.environ.get("GHC_JVM_GHC_LIBDIR", ROOT / ".build/goal0037/stage1/lib/ghc-9.14.1/lib"))
SRC = """{-# LANGUAGE MagicHash, NoImplicitPrelude, UnboxedTuples #-}
module LexjoinLive where
import GHC.Prim
{-# NOINLINE expensive #-}
expensive :: Int# -> (# Int#, Int# #)
expensive x = quotRemInt# x 10#
{-# NOINLINE check #-}
check :: Int# -> (# Int#, Int# #)
check x = case (case x <# 0# of { 1# -> 0# ; _ -> x <# 10# }) of
  1# -> (# 0#, x #)
  _ -> expensive x
{-# NOINLINE series #-}
series :: Int# -> (# Int#, Int# #)
series x = let go i = case i <# 0# of
                     1# -> expensive x
                     _ -> case i ==# 1# of
                            1# -> expensive x
                            _ -> go (i -# 1#)
           in go x
runSeries :: Int# -> Int#
runSeries x = case series x of (# q, r #) -> q *# 1000# +# r
runCheck :: Int# -> Int#
runCheck x = case check x of (# q, r #) -> q *# 1000# +# r
"""
BAD_UNKNOWN = SRC.replace("expensive x\n", "expensive missing\n", 1)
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
def nullary_join_reps(dump: bytes):
    return [re.findall(r'"([^"]*)"', m.group(2)) for m in JOIN_RE.finditer(dump.decode("utf-8", "replace"))]
def qr(x, d=10):
    q = abs(x) // d
    if x < 0: q = -q
    return q, x - q * d
def wrap(v):
    return ((v + (1 << 63)) % (1 << 64)) - (1 << 63)
def series_model(x):
    # Both exits call expensive on the captured x, independent of the loop counter.
    q, r = qr(x)
    return wrap(q * 1000 + r)
def check_model(x):
    q, r = (0, x) if 0 <= x < 10 else qr(x)
    return wrap(q * 1000 + r)
class ProductionLexjoinTriadTest(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        for path, tag in ((EXE, "GHC_JVM_EXE_GHC"), (RTS, "GHC_JVM_RTS_JAR"), (BOOT, "BOOT_ARCHIVE_JAR")):
            if not path.is_file(): raise unittest.SkipTest(f"missing {tag} artifact: {path}")
        cls.jdk = Path(os.environ.get("JAVA_HOME", ""))
        if not (cls.jdk / "bin/java").is_file() or not (cls.jdk / "bin/javac").is_file():
            raise unittest.SkipTest("no JDK (set JAVA_HOME)")
        tmp = tempfile.TemporaryDirectory(prefix="lexjoinlive-"); cls.addClassCleanup(tmp.cleanup)
        cls.cwd = Path(tmp.name).resolve(); cls.jdk = cls.jdk / "bin"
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
        (self.cwd / "LexjoinLive.hs").write_text(text, encoding="utf-8")
        jar = self.cwd / "lex.jar"
        if jar.exists(): jar.unlink()
        res = subprocess.run([str(EXE), "--target=jvm", "--rts-abi=production", "--boot-archive", "-O1",
                              "-ddump-mstg", "-o", "lex.jar", "LexjoinLive.hs"],
                             cwd=self.cwd, timeout=300, capture_output=True, env=self.env)
        self.assertFalse((self.cwd / "hits").exists(), "external tool invoked")
        self.assertEqual(res.returncode == 0, ok, res.stderr[:2000])
        if not ok: self.assertFalse(jar.exists(), "refused compile wrote a jar")
        return res
    def java(self, *args):
        cmd = [str(self.jdk / "java"), "-Xverify:all", "-Xmx256m", "-XX:ActiveProcessorCount=2",
               "-XX:-UsePerfData", "-cp", "rts.jar:boot.jar:.:lex.jar", *args]
        if sys.platform == "darwin":
            policy = ('(version 1)(allow default)(deny network*)(deny file-write*)'
                      f'(allow file-write* (subpath "{self.cwd}") (literal "/dev/null"))'
                      '(deny file-read* (subpath "/Users"))')
            cmd = ["/usr/bin/sandbox-exec", "-p", policy, *cmd]
        res = subprocess.run(cmd, cwd=self.cwd, timeout=120, capture_output=True)
        self.assertEqual(res.returncode, 0, res.stdout + res.stderr[:2000])
        return res.stdout.decode()
    def entry(self, name, x):
        return self.java("ghcjvm.rts.Main", "lex.jar", "LexjoinLive." + name, str(x)).strip()
    def test_regression_recursive_go_outer_join(self):
        res = self.compile_src(SRC)
        self.assertIn(["int", "int"], nullary_join_reps(res.stderr),
                      "no nullary two-result jumped-to join in -O1 dump")
        clsname = "hs/main/LexjoinLive"
        self.assertIn("LOADER-OK " + clsname, self.java("LoaderProbe", "lex.jar", clsname))
        for x in (37, 2, 1, 0, -5, 9, 10, 12345):
            self.assertEqual(self.entry("runSeries", x), str(series_model(x)), x)
    def test_positive_same_frame_join(self):
        self.compile_src(SRC)
        for x in (59, -61, 0, 9, 10):
            self.assertEqual(self.entry("runCheck", x), str(check_model(x)), x)
    def test_negative_unknown_variable_refused(self):
        self.assertNotEqual(BAD_UNKNOWN, SRC)
        self.compile_src(BAD_UNKNOWN, ok=False)
        self.compile_src(SRC)
        self.assertEqual(self.entry("runSeries", 3), str(series_model(3)))
if __name__ == "__main__":
    unittest.main()
