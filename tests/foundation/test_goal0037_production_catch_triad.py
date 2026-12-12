#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Goal 0037 (livecatch): production catch#/raiseIO# with real State#.
Regression: catch# normal + thrown handler paths, raiseIO# payload
delivery to the RTS standard trampoline, and maskAsyncExceptions#
restoration lacked production-CLI coverage. Positive (+): real CLI
archive + Loader.check, production Info via Dispatcher on a Fiber:
normal 41, handled payload 99, masked read 2, masked-unmask read 0,
raise-under-mask handler observes interruptible masking before restoration. Negative (-):
ill-typed/malformed sources refuse with no jar, truncated jar
rejected by Loader, absent binding reported missing."""
from __future__ import annotations
import json, os, shutil, subprocess, sys, tempfile, unittest, zipfile
from pathlib import Path
try:
    from .test_goal0037_w300_linkabi_production_triad import BOOT, EXE, LIBDIR, PROBE, RTS, find_jdk_bin
except ImportError:
    from test_goal0037_w300_linkabi_production_triad import BOOT, EXE, LIBDIR, PROBE, RTS, find_jdk_bin
HS = """{-# LANGUAGE MagicHash, UnboxedTuples #-}
module CatchMod where
import GHC.Prim (Int#, State#, RealWorld, catch#, raiseIO#,
  maskAsyncExceptions#, unmaskAsyncExceptions#, getMaskingState#)
type E = State# RealWorld -> (# State# RealWorld, Int# #)
{-# NOINLINE actOk #-}
actOk :: State# RealWorld -> (# State# RealWorld, Int# #)
actOk s = (# s, 41# #)
{-# NOINLINE actRaise #-}
actRaise :: State# RealWorld -> (# State# RealWorld, Int# #)
actRaise s = raiseIO# actOk s
{-# NOINLINE handle99 #-}
handle99 :: E -> State# RealWorld -> (# State# RealWorld, Int# #)
handle99 _ s = (# s, 99# #)
{-# NOINLINE handleMask #-}
handleMask :: E -> State# RealWorld -> (# State# RealWorld, Int# #)
handleMask _ s = getMaskingState# s
{-# NOINLINE getMask #-}
getMask :: State# RealWorld -> (# State# RealWorld, Int# #)
getMask s = getMaskingState# s
{-# NOINLINE unmaskAct #-}
unmaskAct :: State# RealWorld -> (# State# RealWorld, Int# #)
unmaskAct s = unmaskAsyncExceptions# getMask s
{-# NOINLINE raiseMasked #-}
raiseMasked :: State# RealWorld -> (# State# RealWorld, Int# #)
raiseMasked s = maskAsyncExceptions# actRaise s
normal :: State# RealWorld -> (# State# RealWorld, Int# #)
normal s = catch# actOk handle99 s
caught :: State# RealWorld -> (# State# RealWorld, Int# #)
caught s = catch# actRaise handle99 s
maskedGet :: State# RealWorld -> (# State# RealWorld, Int# #)
maskedGet s = maskAsyncExceptions# getMask s
maskedUnmask :: State# RealWorld -> (# State# RealWorld, Int# #)
maskedUnmask s = maskAsyncExceptions# unmaskAct s
maskedRaise :: State# RealWorld -> (# State# RealWorld, Int# #)
maskedRaise s = catch# raiseMasked handleMask s
"""
ILLTYPED = """{-# LANGUAGE MagicHash, UnboxedTuples #-}
module IllMod where
import GHC.Prim (Int#, State#, RealWorld, catch#, raiseIO#)
data E = E
actRaise :: State# s -> (# State# s, Int# #)
actRaise s = raiseIO# E s
badHandle :: Int -> State# s -> (# State# s, Int# #)
badHandle _ s = (# s, 1#)
bad :: State# RealWorld -> (# State# RealWorld, Int# #)
bad s = catch# actRaise badHandle s
"""
PROBE_JAVA = """
import ghcjvm.rts.*;
public class CatchProbe {
  static void ck(boolean c, String m) { if (!c) throw new AssertionError(m); }
  public static void main(String[] a) throws Exception {
    Code code = Class.forName("hs.main.CatchMod").asSubclass(Code.class)
      .getConstructor(Info[].class, Object[].class, Info[].class)
      .newInstance(new Info[0], new Object[0], new Info[0]);
    Info info = null;
    for (int k = 0; k < 12; ++k) { Info i = code.info(k);
      if (i != null && ("CatchMod." + a[0]).equals(i.name)) info = i; }
    ck(info != null, "INFO-MISSING CatchMod." + a[0]);
    ck(info.wordArgs == 0 && info.refArgs == 0 && info.formalArity == 1, "entry info");
    Fiber f = new Fiber(65536L, 1024, true); ck(f.reserve(2, 2), "reserve");
    f.pushInfo(Stop.frame(1, 0)); f.next = info; ck(Dispatcher.run(f) == Abi.DONE, a[0] + " DONE");
    ck(f.w[0] == Long.parseLong(a[1]), a[0] + " result " + f.w[0]); ck(f.mask == 0, a[0] + " mask: " + f.mask);
    System.out.println("CATCH-OK " + a[0]);
  }
}
"""
ENTRIES = ("normal", "caught", "maskedGet", "maskedUnmask", "maskedRaise")

class LiveCatchTriadTest(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        for path, tag in ((EXE, "GHC_JVM_EXE_GHC"), (RTS, "GHC_JVM_RTS_JAR"), (BOOT, "BOOT_ARCHIVE_JAR")):
            if not path.is_file(): raise unittest.SkipTest(f"missing {tag} artifact: {path}")
        cls.jdk = find_jdk_bin()
        if not (cls.jdk / "java").is_file() or not (cls.jdk / "javac").is_file():
            raise unittest.SkipTest("no JDK (set JAVA_HOME)")
        tmp = tempfile.TemporaryDirectory(prefix="g37-livecatch-"); cls.addClassCleanup(tmp.cleanup)
        cls.cwd = Path(tmp.name).resolve()
        for src, dst in ((RTS, "rts.jar"), (BOOT, "boot.jar")): shutil.copyfile(src, cls.cwd / dst)
        (cls.cwd / "CatchMod.hs").write_text(HS, encoding="utf-8")
        (cls.cwd / "LoaderProbe.java").write_text(PROBE, encoding="utf-8")
        (cls.cwd / "CatchProbe.java").write_text(PROBE_JAVA, encoding="utf-8")
        subprocess.run([str(cls.jdk / "javac"), "-cp", "rts.jar", "LoaderProbe.java", "CatchProbe.java"],
                       cwd=cls.cwd, check=True, timeout=60, capture_output=True)
        cls.shims = cls.cwd / "shims"; cls.shims.mkdir()
        for name in ("java", "javac", "ghc", "python", "python3"):
            stub = cls.shims / name; stub.write_text("#!/bin/sh\necho hit >> hits\nexit 99\n", encoding="utf-8"); stub.chmod(0o700)
        cls.env = dict(os.environ, PATH=f"{cls.shims}:{os.environ['PATH']}", BOOT_ARCHIVE_JAR=str(BOOT))
        if LIBDIR.is_dir(): cls.env["GHC_JVM_GHC_LIBDIR"] = str(LIBDIR)
        self = cls(); self.compile("CatchMod.hs")
        with zipfile.ZipFile(cls.cwd / "catch.jar") as jar:
            self.assertEqual(sorted(n for n in jar.namelist() if n.endswith(".class")), ["hs/main/CatchMod.class"])
            rows = json.loads(jar.read("hs/main/CatchMod.link.json"))["bindings"]
            names = {r["id"]["name"] for r in rows if r["kind"] == "function"}
            self.assertTrue(set(ENTRIES) <= names, f"missing entries: {set(ENTRIES) - names}")
            self.assertIn("LOADER-OK hs/main/CatchMod", self.java("LoaderProbe", "catch.jar", "hs/main/CatchMod"))
    def compile(self, *inputs, ok=True, out="catch.jar"):
        target = self.cwd / out
        if target.exists(): target.unlink()
        res = subprocess.run([str(EXE), "--target=jvm", "--rts-abi=production", "--boot-archive",
                              "-o", out, *inputs], cwd=self.cwd, timeout=300, capture_output=True, env=self.env)
        self.assertFalse((self.cwd / "hits").exists(), "external tool invoked"); self.assertEqual(res.returncode == 0, ok, res.stderr[:2000])
        if not ok: self.assertEqual(b"", res.stdout); self.assertFalse(target.exists(), "refused compile wrote a jar")
        return res
    def java_raw(self, who, *args):
        cmd = [str(self.jdk / "java"), "-Xverify:all", "-Xmx256m", "-XX:ActiveProcessorCount=2",
               "-XX:-UsePerfData", "-cp", "rts.jar:boot.jar:.:catch.jar", who, *args]
        if sys.platform == "darwin":
            policy = ('(version 1)(allow default)(deny network*)(deny file-write*)'
                      f'(allow file-write* (subpath "{self.cwd}") (literal "/dev/null"))' '(deny file-read* (subpath "/Users"))')
            cmd = ["/usr/bin/sandbox-exec", "-p", policy, *cmd]
        return subprocess.run(cmd, cwd=self.cwd, timeout=120, capture_output=True)
    def java(self, who, *args):
        res = self.java_raw(who, *args); self.assertEqual(res.returncode, 0, res.stdout + res.stderr[:2000]); return res.stdout.decode()
    def test_regression_masked_raise_handler_restores_caller_mask(self):
        self.assertEqual(self.java("CatchProbe", "maskedRaise", "2").strip(), "CATCH-OK maskedRaise")
    def test_positive_normal_and_thrown_payload_paths(self):
        self.assertEqual(self.java("CatchProbe", "normal", "41").strip(), "CATCH-OK normal")
        self.assertEqual(self.java("CatchProbe", "caught", "99").strip(), "CATCH-OK caught")
    def test_positive_masking_and_restoration(self):
        self.assertEqual(self.java("CatchProbe", "maskedGet", "2").strip(), "CATCH-OK maskedGet")
        self.assertEqual(self.java("CatchProbe", "maskedUnmask", "0").strip(), "CATCH-OK maskedUnmask")
    def test_negative_illtyped_malformed_and_truncated_refused(self):
        (self.cwd / "IllMod.hs").write_text(ILLTYPED, encoding="utf-8")
        self.compile("IllMod.hs", ok=False, out="bad.jar")
        (self.cwd / "Broken.hs").write_text("module Broken where\nx :: Int# ->\n", encoding="utf-8")
        self.compile("Broken.hs", ok=False, out="bad.jar")
        self.compile("CatchMod.hs", "CatchMod.hs", ok=False, out="bad.jar")
        good = (self.cwd / "catch.jar").read_bytes(); (self.cwd / "trunc.jar").write_bytes(good[: len(good) // 2])
        res = self.java_raw("LoaderProbe", "trunc.jar", "hs/main/CatchMod")
        self.assertNotEqual(res.returncode, 0, res.stdout); self.assertNotIn(b"LOADER-OK", res.stdout)
        res = self.java_raw("CatchProbe", "absent", "0")
        self.assertNotEqual(res.returncode, 0, res.stdout); self.assertIn(b"INFO-MISSING", res.stderr)

if __name__ == "__main__":
    unittest.main()
