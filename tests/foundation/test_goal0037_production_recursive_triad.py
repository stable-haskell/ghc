#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Recursive value binds (recValueThunk) through the real production CLI.

A cyclic ``let xs = keepS (S x xs)`` allocates the thunk cell empty and
fills its saved word/ref lanes (`Thunk.setEnv`) in the group fill phase,
so the constructor can reference the still-unevaluated cell itself.
`xs` is forced repeatedly below (head, then tail, then tail-of-tail);
every traversal re-enters the same cycle and must yield `x`.
"""
from __future__ import annotations
import os, shutil, subprocess, sys, tempfile, unittest, zipfile
from pathlib import Path
ROOT = Path(__file__).resolve().parents[2]
EXE = Path(os.environ.get("GHC_JVM_EXE_GHC", ROOT / ".build/goal0037/stage1/ghc"))
RTS = Path(os.environ.get("GHC_JVM_RTS_JAR", ROOT / ".build/jvm/ghc-jvm-rts.jar"))
BOOT = Path(os.environ.get("BOOT_ARCHIVE_JAR", ROOT / ".build/boot-archive/boot-archive.jar"))
LIBDIR = Path(os.environ.get("GHC_JVM_GHC_LIBDIR", ROOT / ".build/goal0037/stage1/lib/ghc-9.14.1/lib"))
ABI = "--rts-abi=production"
SRC = """{-# LANGUAGE MagicHash, NoImplicitPrelude #-}
module RecLive where
import GHC.Prim
data Stream = S Int# Stream
{-# NOINLINE keepS #-}
keepS :: Stream -> Stream
keepS s = s
headS :: Stream -> Int#
headS (S y _) = y
tailS :: Stream -> Stream
tailS (S _ t) = t
entry :: Int# -> Int#
entry x =
  let xs = keepS (S x xs)
  in headS xs +# (headS (tailS xs) +# headS (tailS (tailS xs)))
mutual :: Int# -> Int#
mutual x =
  let xs = keepS (S x ys)
      ys = keepS (S x xs)
  in headS xs +# (headS (tailS xs) +# headS (tailS (tailS xs)))
mixedFn :: Int# -> Int#
mixedFn x =
  let xs = keepS (S x xs)
      pick :: Stream -> Int#
      pick s = headS xs
  in pick xs +# headS (tailS xs)
"""
BAD_WORD = """{-# LANGUAGE MagicHash, NoImplicitPrelude #-}
module RecLive where
import GHC.Prim
wordRec :: Int# -> Int#
wordRec x =
  let n = n +# 1#
  in n +# x
"""
BAD_UNKNOWN = SRC.replace("keepS (S x xs)\n  in headS xs", "keepS (S x missing)\n  in headS xs", 1)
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


def find_jdk_bin() -> Path:
    jh = Path(os.environ.get("JAVA_HOME", ""))
    if (jh / "bin/java").is_file(): return jh / "bin"
    found = shutil.which("java")
    return Path(found).parent if found else Path("")


class ProductionRecursiveTriadTest(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        for path, tag in ((EXE, "GHC_JVM_EXE_GHC"), (RTS, "GHC_JVM_RTS_JAR"), (BOOT, "BOOT_ARCHIVE_JAR")):
            if not path.is_file(): raise unittest.SkipTest(f"missing {tag} artifact: {path}")
        cls.jdk = find_jdk_bin()
        if not (cls.jdk / "java").is_file() or not (cls.jdk / "javac").is_file():
            raise unittest.SkipTest("no JDK (set JAVA_HOME)")
        tmp = tempfile.TemporaryDirectory(prefix="reclive-"); cls.addClassCleanup(tmp.cleanup)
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
        (self.cwd / "RecLive.hs").write_text(text, encoding="utf-8")
        jar = self.cwd / "two.jar"
        if jar.exists(): jar.unlink()
        res = subprocess.run([str(EXE), "--target=jvm", ABI, "--boot-archive", "-o", "two.jar", "RecLive.hs"],
                             cwd=self.cwd, timeout=300, capture_output=True, env=self.env)
        self.assertFalse((self.cwd / "hits").exists(), "external tool invoked")
        self.assertEqual(res.returncode == 0, ok, res.stderr[:2000])
        if not ok:
            self.assertEqual(b"", res.stdout); self.assertFalse(jar.exists(), "refused compile wrote a jar")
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
        return self.java("ghcjvm.rts.Main", "two.jar", "RecLive." + name, str(x)).strip()

    def test_regression_self_recursive_value_forced_thrice(self):
        self.compile_src(SRC)
        with zipfile.ZipFile(self.cwd / "two.jar") as jar:
            self.assertIn("hs/main/RecLive.class", jar.namelist())
            self.assertIn(b"setEnv", jar.read("hs/main/RecLive.class"))
        self.assertIn("LOADER-OK hs/main/RecLive",
                      self.java("LoaderProbe", "two.jar", "hs/main/RecLive"))
        wrap = lambda v: ((v + (1 << 63)) % (1 << 64)) - (1 << 63)
        for x in (14, -1, 0, 1 << 62, -(1 << 63), (1 << 63) - 1):
            self.assertEqual(self.entry("entry", x), str(wrap(3 * x)), x)

    def test_positive_mutual_and_function_sibling_captures(self):
        self.compile_src(SRC)
        for x in (14, -5, 1 << 61):
            self.assertEqual(self.entry("mutual", x), str(3 * x), x)
        for x, want in ((21, 42), (-1, -2), (-(1 << 63), 0)):
            self.assertEqual(self.entry("mixedFn", x), str(want), x)

    def test_negative_malformed_recursion_refused(self):
        self.assertNotEqual(BAD_WORD, SRC); self.assertNotEqual(BAD_UNKNOWN, SRC)
        self.compile_src(BAD_WORD, ok=False)     # recursive word value bind
        self.compile_src(BAD_UNKNOWN, ok=False)  # unbound name in the cycle
        self.compile_src(SRC)                    # refusal left no stale jar/state
        self.assertEqual(self.entry("entry", 14), "42")


if __name__ == "__main__":
    unittest.main()
