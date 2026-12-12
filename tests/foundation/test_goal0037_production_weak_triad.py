#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Goal 0037 (weaklive): production mkWeakNoFinalizer#, real State#.
Regression: mkWeakNoFinalizer# in non-tail (case-scrutinee) position
lacked coverage; probe16 fails it in Conc.Sync/Weak. Positive (+):
archive + Loader.check, -Xverify:all, Dispatcher/Fiber; tail and
non-tail creations publish a live Weak whose deRef value is the exact
object, the first weak survives the continuation's second creation,
and a registry pre-filled to Weak.TRIGGER_MIN makes both creations
bounce through the WeakResume YIELD arm (yields >= 2). Negative (-):
null/non-heap values FAULT at the RTS; ill-typed/malformed sources
refuse with no jar; truncated jar and absent binding refused."""
from __future__ import annotations
import json, os, shutil, subprocess, sys, tempfile, unittest, zipfile
from pathlib import Path
try:
    from .test_goal0037_w300_linkabi_production_triad import BOOT, EXE, LIBDIR, PROBE, RTS, find_jdk_bin
except ImportError:
    from test_goal0037_w300_linkabi_production_triad import BOOT, EXE, LIBDIR, PROBE, RTS, find_jdk_bin
HS = """{-# LANGUAGE MagicHash, UnboxedTuples #-}
module WeakMod where
import GHC.Prim (RealWorld, State#, Weak#, mkWeakNoFinalizer#)
{-# NOINLINE mkW #-}
mkW :: k -> v -> State# RealWorld -> (# State# RealWorld, Weak# v #)
mkW k v s = mkWeakNoFinalizer# k v s
{-# NOINLINE mkFirst #-}
mkFirst :: k -> v -> State# RealWorld -> (# State# RealWorld, Weak# v #)
mkFirst k v s0 = case mkWeakNoFinalizer# k v s0 of (# s1, w1 #) -> case mkWeakNoFinalizer# k v s1 of (# s2, _w2 #) -> (# s2, w1 #)
{-# NOINLINE mkSecond #-}
mkSecond :: k -> v -> v -> State# RealWorld -> (# State# RealWorld, Weak# v #)
mkSecond k v1 v2 s0 = case mkWeakNoFinalizer# k v1 s0 of (# s1, _w1 #) -> mkWeakNoFinalizer# k v2 s1
"""
ILLTYPED = """{-# LANGUAGE MagicHash, UnboxedTuples #-}
module IllMod where
import GHC.Prim (Int#, State#, mkWeakNoFinalizer#)
bad :: Int# -> State# s -> (# State# s, Int# #)
bad v s = mkWeakNoFinalizer# v v s
"""
PROBE_JAVA = """
import ghcjvm.rts.*;
public class WeakProbe {
  static void ck(boolean c, String m) { if (!c) throw new AssertionError(m); }
  static Fiber fiber() { Fiber f = new Fiber(65536L, 1024, true); ck(f.reserve(4, 2), "reserve"); return f; }
  static void ckDeRef(Object weak, Object v, String tag) {
    Fiber pf = fiber(); ck(Weak.deRef(pf, weak) == Abi.RETURN && pf.w[0] == 1 && pf.r[0] == v, tag); }
  static Fiber run(Info info, Object... refs) {
    Fiber f = fiber(); for (int i = 0; i < refs.length; ++i) f.r[i] = refs[i];
    f.pushInfo(Stop.frame(0, 1)); f.next = info; return f; }
  public static void main(String[] a) throws Exception {
    Code code = Class.forName("hs.main.WeakMod").asSubclass(Code.class).getConstructor(Info[].class, Object[].class, Info[].class).newInstance(new Info[0], new Object[0], new Info[0]);
    String want = a[0].equals("yieldTwice") ? "mkSecond" : a[0].equals("badNull") || a[0].equals("badPlain") ? "mkW" : a[0];
    Info info = null;
    for (int k = 0; k < 3; ++k) { Info i = code.info(k); if (i != null && ("WeakMod." + want).equals(i.name)) info = i; }
    ck(info != null, "INFO-MISSING WeakMod." + a[0]);
    Object key = new MVar(), v = new MVar(), v2 = new MVar();
    switch (a[0]) {
      case "mkW", "mkFirst" -> {
        ck(info.wordArgs == 0 && info.refArgs == 2 && info.formalArity == 3, a[0] + " info");
        Fiber f = run(info, key, v);
        ck(Dispatcher.run(f) == Abi.DONE, a[0] + " DONE"); ck(f.yields == 0, a[0] + " unexpected yield");
        ck(f.r[0] instanceof Weak && f.r[0] != key && f.r[0] != v, a[0] + " wrapper identity"); ckDeRef(f.r[0], v, a[0] + " deRef identity"); }
      case "mkSecond" -> {
        ck(info.wordArgs == 0 && info.refArgs == 3 && info.formalArity == 4, "mkSecond info");
        Fiber f = run(info, key, v, v2);
        ck(Dispatcher.run(f) == Abi.DONE, "mkSecond DONE");
        ck(f.r[0] instanceof Weak, "mkSecond wrapper"); ckDeRef(f.r[0], v2, "mkSecond continuation deRef"); }
      case "yieldTwice" -> {
        Fiber pf = fiber(); pf.next = WeakResume.createFrame();
        for (int i = 0; i < Weak.TRIGGER_MIN; ++i) ck(Weak.mkNoFinalizer(pf, key, v) == Abi.RETURN, "prefill must RETURN at/below trigger");
        Fiber f = run(info, key, v, v2);
        ck(Dispatcher.run(f) == Abi.DONE, "yieldTwice DONE");
        ck(f.yields >= 2, "both creations must cross the registry YIELD, yields=" + f.yields);
        ck(f.r[0] instanceof Weak, "yieldTwice wrapper"); ckDeRef(f.r[0], v2, "yieldTwice deRef"); }
      case "badNull", "badPlain" -> { Fiber f = run(info, key, a[0].equals("badNull") ? null : new Object()); ck(Dispatcher.run(f) == Abi.FAULT, a[0] + " must FAULT, never DONE"); }
      default -> throw new AssertionError("INFO-MISSING WeakMod." + a[0]);
    }
    System.out.println("WEAK-OK " + a[0]);
  }
}
"""
ENTRIES = ("mkW", "mkFirst", "mkSecond")

class LiveWeakTriadTest(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        for path, tag in ((EXE, "GHC_JVM_EXE_GHC"), (RTS, "GHC_JVM_RTS_JAR"), (BOOT, "BOOT_ARCHIVE_JAR")):
            if not path.is_file(): raise unittest.SkipTest(f"missing {tag} artifact: {path}")
        cls.jdk = find_jdk_bin()
        if not (cls.jdk / "java").is_file() or not (cls.jdk / "javac").is_file(): raise unittest.SkipTest("no JDK (set JAVA_HOME)")
        tmp = tempfile.TemporaryDirectory(prefix="g37-weaklive-"); cls.addClassCleanup(tmp.cleanup)
        cls.cwd = Path(tmp.name).resolve()
        for src, dst in ((RTS, "rts.jar"), (BOOT, "boot.jar")): shutil.copyfile(src, cls.cwd / dst)
        (cls.cwd / "WeakMod.hs").write_text(HS, encoding="utf-8")
        (cls.cwd / "LoaderProbe.java").write_text(PROBE, encoding="utf-8")
        (cls.cwd / "WeakProbe.java").write_text(PROBE_JAVA, encoding="utf-8")
        subprocess.run([str(cls.jdk / "javac"), "-cp", "rts.jar", "LoaderProbe.java", "WeakProbe.java"], cwd=cls.cwd, check=True, timeout=60, capture_output=True)
        cls.shims = cls.cwd / "shims"; cls.shims.mkdir()
        for name in ("java", "javac", "ghc", "python", "python3"):
            stub = cls.shims / name; stub.write_text("#!/bin/sh\necho hit >> hits\nexit 99\n", encoding="utf-8"); stub.chmod(0o700)
        cls.env = dict(os.environ, PATH=f"{cls.shims}:{os.environ['PATH']}", BOOT_ARCHIVE_JAR=str(BOOT))
        if LIBDIR.is_dir(): cls.env["GHC_JVM_GHC_LIBDIR"] = str(LIBDIR)
        self = cls(); self.compile("WeakMod.hs")
        with zipfile.ZipFile(cls.cwd / "weak.jar") as jar:
            self.assertEqual(sorted(n for n in jar.namelist() if n.endswith(".class")), ["hs/main/WeakMod.class"])
            rows = json.loads(jar.read("hs/main/WeakMod.link.json"))["bindings"]
            names = {r["id"]["name"] for r in rows if r["kind"] == "function"}
            self.assertTrue(set(ENTRIES) <= names, f"missing entries: {set(ENTRIES) - names}")
            self.assertIn("LOADER-OK hs/main/WeakMod", self.java("LoaderProbe", "weak.jar", "hs/main/WeakMod"))
    def compile(self, *inputs, ok=True, out="weak.jar"):
        target = self.cwd / out
        if target.exists(): target.unlink()
        res = subprocess.run([str(EXE), "--target=jvm", "--rts-abi=production", "--boot-archive",
                              "-o", out, *inputs], cwd=self.cwd, timeout=300, capture_output=True, env=self.env)
        self.assertFalse((self.cwd / "hits").exists(), "external tool invoked"); self.assertEqual(res.returncode == 0, ok, res.stderr[:2000])
        if not ok: self.assertEqual(b"", res.stdout); self.assertFalse(target.exists(), "refused compile wrote a jar")
        return res
    def java_raw(self, who, *args):
        cmd = [str(self.jdk / "java"), "-Xverify:all", "-Xmx256m", "-XX:ActiveProcessorCount=2",
               "-XX:-UsePerfData", "-cp", "rts.jar:boot.jar:.:weak.jar", who, *args]
        if sys.platform == "darwin":
            policy = ('(version 1)(allow default)(deny network*)(deny file-write*)' f'(allow file-write* (subpath "{self.cwd}") (literal "/dev/null"))' '(deny file-read* (subpath "/Users"))')
            cmd = ["/usr/bin/sandbox-exec", "-p", policy, *cmd]
        return subprocess.run(cmd, cwd=self.cwd, timeout=120, capture_output=True)
    def java(self, who, *args):
        res = self.java_raw(who, *args); self.assertEqual(res.returncode, 0, res.stdout + res.stderr[:2000]); return res.stdout.decode()
    def test_regression_tail_creation_exact_identity(self):
        self.assertEqual(self.java("WeakProbe", "mkW").strip(), "WEAK-OK mkW")
    def test_positive_non_tail_continuation_preserves_weaks(self):
        for name in ("mkFirst", "mkSecond"):
            with self.subTest(name=name): self.assertEqual(self.java("WeakProbe", name).strip(), "WEAK-OK " + name)
    def test_positive_registry_yield_crossing_preserves_continuation(self):
        self.assertEqual(self.java("WeakProbe", "yieldTwice").strip(), "WEAK-OK yieldTwice")
    def test_negative_bad_values_and_refused_compiles(self):
        for name in ("badNull", "badPlain"):
            with self.subTest(name=name): self.assertEqual(self.java("WeakProbe", name).strip(), "WEAK-OK " + name)
        (self.cwd / "IllMod.hs").write_text(ILLTYPED, encoding="utf-8")
        self.compile("IllMod.hs", ok=False, out="bad.jar")
        (self.cwd / "Broken.hs").write_text("module Broken where\nx :: Int# ->\n", encoding="utf-8")
        self.compile("Broken.hs", ok=False, out="bad.jar")
        self.compile("WeakMod.hs", "WeakMod.hs", ok=False, out="bad.jar")
        good = (self.cwd / "weak.jar").read_bytes(); (self.cwd / "trunc.jar").write_bytes(good[: len(good) // 2])
        res = self.java_raw("LoaderProbe", "trunc.jar", "hs/main/WeakMod")
        self.assertNotEqual(res.returncode, 0, res.stdout); self.assertNotIn(b"LOADER-OK", res.stdout)
        res = self.java_raw("WeakProbe", "absent")
        self.assertNotEqual(res.returncode, 0, res.stdout); self.assertIn(b"INFO-MISSING", res.stderr)
if __name__ == "__main__":
    unittest.main()
