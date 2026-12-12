#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Goal 0037 (livearrays): production mutable arrays with real State#.
Regression: newByteArray#/writeWordArray#/readWordArray# and
newArray#/writeArray#/readArray# lacked production-CLI coverage through
GHC unarisation. Positive (+): real CLI archive + Loader.check, genuine
production Info via Dispatcher on a Fiber, signed-64-bit Word# round-trip
at word index 1 and lifted-element identity (written value, not fill).
Negative (-): ill-typed/malformed sources refuse with no jar, truncated
jar rejected by Loader, absent binding reported missing."""
from __future__ import annotations
import json, os, shutil, subprocess, sys, tempfile, unittest, zipfile
from pathlib import Path
try:
    from .test_goal0037_w300_linkabi_production_triad import BOOT, EXE, LIBDIR, PROBE, RTS, find_jdk_bin
except ImportError:
    from test_goal0037_w300_linkabi_production_triad import BOOT, EXE, LIBDIR, PROBE, RTS, find_jdk_bin
HS = """{-# LANGUAGE MagicHash, UnboxedTuples #-}
module ArrayMod where
import GHC.Prim (Int#, Word#, State#,
  newByteArray#, writeWordArray#, readWordArray#, newArray#, writeArray#, readArray#, (*#),
  RealWorld, Addr#, neAddr#, plusAddr#, indexWord8OffAddr#, word8ToWord#, getMaskingState#,
  newMutVar#, readMutVar#, writeMutVar#, reallyUnsafePtrEquality#)
{-# NOINLINE byteWord #-}
byteWord :: Int# -> Word# -> State# s -> (# State# s, Word# #)
byteWord n v s0 = case newByteArray# (n *# 8#) s0 of
  (# s1, mba #) -> case writeWordArray# mba 1# v s1 of
    s2 -> case readWordArray# mba 1# s2 of (# s3, out #) -> (# s3, out #)
{-# NOINLINE arrLifted #-}
arrLifted :: Int# -> Int -> Int -> State# s -> (# State# s, Int #)
arrLifted n z w s0 = case newArray# n z s0 of
  (# s1, ma #) -> case writeArray# ma 1# w s1 of
    s2 -> case readArray# ma 1# s2 of (# s3, out #) -> (# s3, out #)
{-# NOINLINE cell #-}
cell :: Int -> Int -> State# s -> (# State# s, Int #)
cell z w s0 = case newMutVar# z s0 of
  (# s1, v #) -> case writeMutVar# v w s1 of
    s2 -> readMutVar# v s2
{-# NOINLINE identical #-}
identical :: Int -> Int -> Int#
identical x y = reallyUnsafePtrEquality# x y
different :: Addr# -> Addr# -> Int#
different x y = neAddr# x y
byteAt :: Addr# -> Int# -> Word#
byteAt a n = word8ToWord# (indexWord8OffAddr# (plusAddr# a n) 0#)
maskValue :: State# RealWorld -> (# State# RealWorld, Int# #)
maskValue s = getMaskingState# s
"""
ILLTYPED = """{-# LANGUAGE MagicHash, UnboxedTuples #-}
module IllMod where
import GHC.Prim (Int#, State#, newByteArray#, writeWordArray#)
bad :: Int# -> State# s -> (# State# s, Int# #)
bad n s0 = case newByteArray# n s0 of
  (# s1, mba #) -> case writeWordArray# mba 0# n s1 of s2 -> (# s2, n #)
"""
PROBE_JAVA = """
import ghcjvm.rts.*;
public class ArrayProbe {
  static void ck(boolean c, String m) { if (!c) throw new AssertionError(m); }
  public static void main(String[] a) throws Exception {
    Code code = Class.forName("hs.main.ArrayMod").asSubclass(Code.class)
      .getConstructor(Info[].class, Object[].class, Info[].class)
      .newInstance(new Info[0], new Object[0], new Info[0]);
    Info info = null;
    for (int k = 0; k < 7; ++k) { Info i = code.info(k);
      if (i != null && ("ArrayMod." + a[0]).equals(i.name)) info = i; }
    ck(info != null, "INFO-MISSING ArrayMod." + a[0]);
    Fiber f = new Fiber(65536L, 1024, true); ck(f.reserve(2, 2), "reserve");
    switch (a[0]) {
      case "byteWord" -> { long want = Long.parseLong(a[1]);
        ck(info.wordArgs == 2 && info.refArgs == 0 && info.formalArity == 3, "byte info");
        long before = f.allocCounter.get();
        f.w[0] = 4L; f.w[1] = want; f.pushInfo(Stop.frame(1, 0)); f.next = info;
        ck(Dispatcher.run(f) == Abi.DONE, "byte DONE"); ck(f.w[0] == want, "byte bits");
        ck(before - f.allocCounter.get() == 48, "missing 32-byte array plus two header words"); }
      case "arrLifted" -> { Object z = new Object(), w = new Object();
        ck(info.wordArgs == 1 && info.refArgs == 2 && info.formalArity == 4, "arr info");
        f.w[0] = 4L; f.r[0] = z; f.r[1] = w; f.pushInfo(Stop.frame(0, 1)); f.next = info;
        ck(Dispatcher.run(f) == Abi.DONE, "arr DONE");
        ck(f.r[0] == w && f.r[0] != z, "arr identity"); }
      case "cell" -> { Object initial = new Object(), next = new Object();
        ck(info.wordArgs == 0 && info.refArgs == 2 && info.formalArity == 3, "cell info");
        f.r[0] = initial; f.r[1] = next; f.pushInfo(Stop.frame(0, 1)); f.next = info;
        ck(Dispatcher.run(f) == Abi.DONE, "cell DONE");
        ck(f.r[0] == next, "mutvar write/read identity"); }
      case "identical" -> {
        ck(info.wordArgs == 0 && info.refArgs == 2 && info.formalArity == 2, "identity info");
        boolean same = Boolean.parseBoolean(a[1]);
        f.r[0] = new Object(); f.r[1] = same ? f.r[0] : new Object();
        f.pushInfo(Stop.frame(1, 0)); f.next = info;
        ck(Dispatcher.run(f) == Abi.DONE, "ptrEq DONE");
        ck(f.w[0] == (same ? 1L : 0L), "ptrEq result"); }
      case "different" -> {
        Addr x = Addr.staticBytes(new byte[]{9, 10});
        int offset = Integer.parseInt(a[1]);
        f.r[0] = x; f.r[1] = x.plus(offset);
        f.pushInfo(Stop.frame(1, 0)); f.next = info;
        ck(Dispatcher.run(f) == Abi.DONE, "neAddr DONE");
        ck(f.w[0] == offset, "neAddr must return 0 or 1, got " + f.w[0]); }
      case "byteAt" -> {
        f.r[0] = Addr.staticBytes(new byte[]{42, -1}); f.w[0] = 1;
        f.pushInfo(Stop.frame(1, 0)); f.next = info;
        ck(Dispatcher.run(f) == Abi.DONE, "byteAt DONE");
        ck(f.w[0] == 255L, "byteAt must zero extend"); }
      case "maskValue" -> {
        int mask = Integer.parseInt(a[1]); f.mask = mask;
        f.pushInfo(Stop.frame(1, 0)); f.next = info;
        ck(Dispatcher.run(f) == Abi.DONE, "mask DONE");
        ck(f.w[0] == mask, "mask changed"); }
      default -> throw new AssertionError("INFO-MISSING ArrayMod." + a[0]);
    }
    System.out.println("ARRAY-OK " + a[0]);
  }
}
"""


class LiveArraysTriadTest(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        for path, tag in ((EXE, "GHC_JVM_EXE_GHC"), (RTS, "GHC_JVM_RTS_JAR"), (BOOT, "BOOT_ARCHIVE_JAR")):
            if not path.is_file(): raise unittest.SkipTest(f"missing {tag} artifact: {path}")
        cls.jdk = find_jdk_bin()
        if not (cls.jdk / "java").is_file() or not (cls.jdk / "javac").is_file():
            raise unittest.SkipTest("no JDK (set JAVA_HOME)")
        tmp = tempfile.TemporaryDirectory(prefix="g37-livearrays-"); cls.addClassCleanup(tmp.cleanup)
        cls.cwd = Path(tmp.name).resolve()
        for src, dst in ((RTS, "rts.jar"), (BOOT, "boot.jar")): shutil.copyfile(src, cls.cwd / dst)
        (cls.cwd / "ArrayMod.hs").write_text(HS, encoding="utf-8")
        (cls.cwd / "LoaderProbe.java").write_text(PROBE, encoding="utf-8")
        (cls.cwd / "ArrayProbe.java").write_text(PROBE_JAVA, encoding="utf-8")
        subprocess.run([str(cls.jdk / "javac"), "-cp", "rts.jar", "LoaderProbe.java", "ArrayProbe.java"],
                       cwd=cls.cwd, check=True, timeout=60, capture_output=True)
        cls.shims = cls.cwd / "shims"; cls.shims.mkdir()
        for name in ("java", "javac", "ghc", "python", "python3"):
            stub = cls.shims / name; stub.write_text("#!/bin/sh\necho hit >> hits\nexit 99\n", encoding="utf-8"); stub.chmod(0o700)
        cls.env = dict(os.environ, PATH=f"{cls.shims}:{os.environ['PATH']}", BOOT_ARCHIVE_JAR=str(BOOT))
        if LIBDIR.is_dir(): cls.env["GHC_JVM_GHC_LIBDIR"] = str(LIBDIR)
        self = cls()
        self.compile("ArrayMod.hs")
        with zipfile.ZipFile(cls.cwd / "arrays.jar") as jar:
            self.assertEqual(sorted(n for n in jar.namelist() if n.endswith(".class")), ["hs/main/ArrayMod.class"])
            rows = json.loads(jar.read("hs/main/ArrayMod.link.json"))["bindings"]
            self.assertCountEqual([r["id"]["name"] for r in rows if r["kind"] == "function"],
                                  ["byteWord", "arrLifted", "cell", "identical", "different", "byteAt", "maskValue"])
            self.assertIn("LOADER-OK hs/main/ArrayMod", self.java("LoaderProbe", "arrays.jar", "hs/main/ArrayMod"))

    def compile(self, *inputs, ok=True, out="arrays.jar"):
        target = self.cwd / out
        if target.exists(): target.unlink()
        res = subprocess.run([str(EXE), "--target=jvm", "--rts-abi=production", "--boot-archive",
                              "-o", out, *inputs], cwd=self.cwd, timeout=300, capture_output=True, env=self.env)
        self.assertFalse((self.cwd / "hits").exists(), "external tool invoked"); self.assertEqual(res.returncode == 0, ok, res.stderr[:2000])
        if not ok: self.assertEqual(b"", res.stdout); self.assertFalse(target.exists(), "refused compile wrote a jar")
        return res

    def java_raw(self, who, *args):
        cmd = [str(self.jdk / "java"), "-Xverify:all", "-Xmx256m", "-XX:ActiveProcessorCount=2",
               "-XX:-UsePerfData", "-cp", "rts.jar:boot.jar:.:arrays.jar", who, *args]
        if sys.platform == "darwin":
            policy = ('(version 1)(allow default)(deny network*)(deny file-write*)'
                      f'(allow file-write* (subpath "{self.cwd}") (literal "/dev/null"))'
                      '(deny file-read* (subpath "/Users"))')
            cmd = ["/usr/bin/sandbox-exec", "-p", policy, *cmd]
        return subprocess.run(cmd, cwd=self.cwd, timeout=120, capture_output=True)

    def java(self, who, *args):
        res = self.java_raw(who, *args); self.assertEqual(res.returncode, 0, res.stdout + res.stderr[:2000]); return res.stdout.decode()

    def test_regression_bytearray_word_roundtrip_signed64(self):
        for bits in ("9223372036854775807", "-9223372036854775808", "-1"):
            with self.subTest(bits=bits):
                self.assertEqual(self.java("ArrayProbe", "byteWord", bits).strip(), "ARRAY-OK byteWord")

    def test_positive_lifted_array_write_identity(self):
        self.assertEqual(self.java("ArrayProbe", "arrLifted").strip(), "ARRAY-OK arrLifted")

    def test_mutvar_and_pointer_identity(self):
        self.assertEqual(self.java("ArrayProbe", "cell").strip(), "ARRAY-OK cell")
        for same in ("true", "false"):
            self.assertEqual(self.java("ArrayProbe", "identical", same).strip(), "ARRAY-OK identical")

    def test_address_and_mask_results(self):
        for offset in ("1", "0"):
            self.java("ArrayProbe", "different", offset)
        self.java("ArrayProbe", "byteAt")
        for mask in ("0", "1", "2"):
            self.java("ArrayProbe", "maskValue", mask)

    def test_negative_illtyped_malformed_and_truncated_refused(self):
        (self.cwd / "IllMod.hs").write_text(ILLTYPED, encoding="utf-8")
        self.compile("IllMod.hs", ok=False, out="bad.jar")
        (self.cwd / "Broken.hs").write_text("module Broken where\nx :: Int# ->\n", encoding="utf-8")
        self.compile("Broken.hs", ok=False, out="bad.jar")
        self.compile("ArrayMod.hs", "ArrayMod.hs", ok=False, out="bad.jar")
        good = (self.cwd / "arrays.jar").read_bytes(); (self.cwd / "trunc.jar").write_bytes(good[: len(good) // 2])
        res = self.java_raw("LoaderProbe", "trunc.jar", "hs/main/ArrayMod")
        self.assertNotEqual(res.returncode, 0, res.stdout); self.assertNotIn(b"LOADER-OK", res.stdout)
        res = self.java_raw("ArrayProbe", "absent")
        self.assertNotEqual(res.returncode, 0, res.stdout); self.assertIn(b"INFO-MISSING", res.stderr)


if __name__ == "__main__":
    unittest.main()
