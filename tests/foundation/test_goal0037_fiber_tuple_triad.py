#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Goal 0037 (lslotcheck): production-archive unboxed tuples in a Fiber.
Regression: mixed/empty tuple returns and Addr#/Float#/Double# lanes lacked
production-CLI-through-Dispatcher coverage. Positive (+): real CLI archive,
Loader.check + HotSpot -Xverify:all, genuine production Info via Dispatcher
on a Fiber stopped by Stop.frame(wr, rr), asserting info counts and ordered
w[]/r[] results (negative 64-bit, swapped words, Addr#/lifted identity, raw
Float#/Double# bits). Negative (-): duplicate/malformed inputs, truncated
jar, unknown binding refuse."""
from __future__ import annotations
import os, shutil, subprocess, sys, tempfile, unittest, zipfile
from pathlib import Path
try:
    from .test_goal0037_w300_linkabi_production_triad import BOOT, EXE, LIBDIR, PROBE, RTS, find_jdk_bin
except ImportError:
    from test_goal0037_w300_linkabi_production_triad import BOOT, EXE, LIBDIR, PROBE, RTS, find_jdk_bin
HS = """{-# LANGUAGE MagicHash, UnboxedTuples #-}
module TupleMod where
import GHC.Prim (Addr#, Double#, Float#, Int#, (+#))
{-# NOINLINE mix #-}
mix :: Int# -> Int# -> Int -> (# Int#, Int#, Int #)
mix a b z = (# b, a, z #)
{-# NOINLINE void #-}
void :: Int# -> (# #)
void _ = (# #)
{-# NOINLINE addrArg #-}
addrArg :: Addr# -> Int# -> (# Addr#, Int# #)
addrArg p n = (# p, n +# 1# #)
{-# NOINLINE floatPass #-}
floatPass :: Float# -> Float#
floatPass f = f
{-# NOINLINE doublePass #-}
doublePass :: Double# -> Double#
doublePass d = d
"""
PROBE_JAVA = """
import ghcjvm.rts.*;
public class FiberProbe {
  static void ck(boolean c, String m) { if (!c) throw new AssertionError(m); }
  public static void main(String[] a) throws Exception {
    Code code = Class.forName("hs.main.TupleMod").asSubclass(Code.class)
      .getConstructor(Info[].class, Object[].class, Info[].class)
      .newInstance(new Info[0], new Object[0], new Info[0]);
    Info info = null;
    for (int k = 0; k < 5; ++k) { Info i = code.info(k);
      if (i != null && ("TupleMod." + a[0]).equals(i.name)) info = i; }
    ck(info != null, "INFO-MISSING TupleMod." + a[0]);
    switch (a[0]) {
      case "mix" -> { Object z = new Object();
        ck(info.kind == Abi.FUNCTION && info.wordArgs == 2 && info.refArgs == 1 && info.formalArity == 3, "mix info");
        Fiber f = new Fiber(65536L, 1024, true); ck(f.reserve(2, 2), "reserve");
        f.w[0] = 111L; f.w[1] = Long.MIN_VALUE; f.r[0] = z;
        f.pushInfo(Stop.frame(2, 1)); f.next = info;
        ck(Dispatcher.run(f) == Abi.DONE, "mix DONE");
        ck(f.w[0] == Long.MIN_VALUE && f.w[1] == 111L && f.r[0] == z, "mix lanes"); }
      case "void" -> { ck(info.wordArgs == 1 && info.refArgs == 0 && info.formalArity == 1, "void info");
        Fiber f = new Fiber(65536L, 1024, true); ck(f.reserve(2, 2), "reserve"); f.w[0] = 42L;
        f.pushInfo(Stop.frame(0, 0)); f.next = info; ck(Dispatcher.run(f) == Abi.DONE, "void DONE"); }
      case "addrArg" -> { Addr p = Addr.pure(0x1234L);
        ck(info.wordArgs == 1 && info.refArgs == 1 && info.formalArity == 2, "addr info");
        Fiber f = new Fiber(65536L, 1024, true); ck(f.reserve(2, 2), "reserve");
        f.r[0] = p; f.w[0] = 41L; f.pushInfo(Stop.frame(1, 1)); f.next = info;
        ck(Dispatcher.run(f) == Abi.DONE, "addr DONE"); ck(f.w[0] == 42L && f.r[0] == p, "addr lanes"); }
      case "floatPass" -> { int bits = Float.floatToRawIntBits(-2.5f);
        ck(info.wordArgs == 1 && info.refArgs == 0 && info.formalArity == 1, "float info");
        Fiber f = new Fiber(65536L, 1024, true); ck(f.reserve(2, 2), "reserve"); f.w[0] = Integer.toUnsignedLong(bits);
        f.pushInfo(Stop.frame(1, 0)); f.next = info;
        ck(Dispatcher.run(f) == Abi.DONE, "float DONE"); ck((int) f.w[0] == bits, "float bits"); }
      case "doublePass" -> { long bits = 0x7ff8000000000001L;
        ck(info.wordArgs == 1 && info.refArgs == 0 && info.formalArity == 1, "double info");
        Fiber f = new Fiber(65536L, 1024, true); ck(f.reserve(2, 2), "reserve"); f.w[0] = bits;
        f.pushInfo(Stop.frame(1, 0)); f.next = info;
        ck(Dispatcher.run(f) == Abi.DONE, "double DONE"); ck(f.w[0] == bits, "double bits"); }
      default -> throw new AssertionError("INFO-MISSING TupleMod." + a[0]);
    }
    System.out.println("FIBER-OK " + a[0]);
  }
}
"""


class FiberTupleTriadTest(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        for path, tag in ((EXE, "GHC_JVM_EXE_GHC"), (RTS, "GHC_JVM_RTS_JAR"), (BOOT, "BOOT_ARCHIVE_JAR")):
            if not path.is_file(): raise unittest.SkipTest(f"missing {tag} artifact: {path}")
        cls.jdk = find_jdk_bin()
        if not (cls.jdk / "java").is_file() or not (cls.jdk / "javac").is_file():
            raise unittest.SkipTest("no JDK (set JAVA_HOME)")
        tmp = tempfile.TemporaryDirectory(prefix="g37-fiber-tuple-"); cls.addClassCleanup(tmp.cleanup)
        cls.cwd = Path(tmp.name).resolve()
        for src, dst in ((RTS, "rts.jar"), (BOOT, "boot.jar")): shutil.copyfile(src, cls.cwd / dst)
        (cls.cwd / "TupleMod.hs").write_text(HS, encoding="utf-8")
        (cls.cwd / "LoaderProbe.java").write_text(PROBE, encoding="utf-8")
        (cls.cwd / "FiberProbe.java").write_text(PROBE_JAVA, encoding="utf-8")
        subprocess.run([str(cls.jdk / "javac"), "-cp", "rts.jar", "LoaderProbe.java", "FiberProbe.java"],
                       cwd=cls.cwd, check=True, timeout=60, capture_output=True)
        cls.shims = cls.cwd / "shims"; cls.shims.mkdir()
        for name in ("java", "javac", "ghc", "python", "python3"):
            stub = cls.shims / name; stub.write_text("#!/bin/sh\necho hit >> hits\nexit 99\n", encoding="utf-8"); stub.chmod(0o700)
        cls.env = dict(os.environ, PATH=f"{cls.shims}:{os.environ['PATH']}", BOOT_ARCHIVE_JAR=str(BOOT))
        if LIBDIR.is_dir(): cls.env["GHC_JVM_GHC_LIBDIR"] = str(LIBDIR)
        self = cls()
        self.compile("TupleMod.hs")
        with zipfile.ZipFile(cls.cwd / "tuple.jar") as jar:
            self.assertEqual(sorted(n for n in jar.namelist() if n.endswith(".class")), ["hs/main/TupleMod.class"])
            self.assertIn("LOADER-OK hs/main/TupleMod", self.java("LoaderProbe", "tuple.jar", "hs/main/TupleMod"))

    def compile(self, *inputs, ok=True, out="tuple.jar"):
        target = self.cwd / out
        if target.exists(): target.unlink()
        res = subprocess.run([str(EXE), "--target=jvm", "--rts-abi=production", "--boot-archive",
                              "-o", out, *inputs], cwd=self.cwd, timeout=300, capture_output=True, env=self.env)
        self.assertFalse((self.cwd / "hits").exists(), "external tool invoked"); self.assertEqual(res.returncode == 0, ok, res.stderr[:2000])
        if not ok: self.assertEqual(b"", res.stdout); self.assertFalse(target.exists(), "refused compile wrote a jar")
        return res

    def java_raw(self, who, *args):
        cmd = [str(self.jdk / "java"), "-Xverify:all", "-Xmx256m", "-XX:ActiveProcessorCount=2",
               "-XX:-UsePerfData", "-cp", "rts.jar:boot.jar:.:tuple.jar", who, *args]
        if sys.platform == "darwin":
            policy = ('(version 1)(allow default)(deny network*)(deny file-write*)'
                      f'(allow file-write* (subpath "{self.cwd}") (literal "/dev/null"))'
                      '(deny file-read* (subpath "/Users"))')
            cmd = ["/usr/bin/sandbox-exec", "-p", policy, *cmd]
        return subprocess.run(cmd, cwd=self.cwd, timeout=120, capture_output=True)

    def java(self, who, *args):
        res = self.java_raw(who, *args); self.assertEqual(res.returncode, 0, res.stdout + res.stderr[:2000]); return res.stdout.decode()

    def test_regression_mixed_tuple_ordered_fiber_results(self):
        self.assertEqual(self.java("FiberProbe", "mix").strip(), "FIBER-OK mix")

    def test_positive_empty_addr_float_double_lanes(self):
        for name in ("void", "addrArg", "floatPass", "doublePass"):
            with self.subTest(name=name): self.assertEqual(self.java("FiberProbe", name).strip(), f"FIBER-OK {name}")

    def test_negative_malformed_fixtures_refused(self):
        self.compile("TupleMod.hs", "TupleMod.hs", ok=False, out="bad.jar")
        (self.cwd / "Broken.hs").write_text("module Broken where\nx :: Int# ->\n", encoding="utf-8")
        self.compile("Broken.hs", ok=False, out="bad.jar")
        good = (self.cwd / "tuple.jar").read_bytes(); (self.cwd / "trunc.jar").write_bytes(good[: len(good) // 2])
        res = self.java_raw("LoaderProbe", "trunc.jar", "hs/main/TupleMod")
        self.assertNotEqual(res.returncode, 0, res.stdout); self.assertNotIn(b"LOADER-OK", res.stdout)
        res = self.java_raw("FiberProbe", "absent")
        self.assertNotEqual(res.returncode, 0, res.stdout); self.assertIn(b"INFO-MISSING", res.stderr)

if __name__ == "__main__":
    unittest.main()
