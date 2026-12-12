#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Loader-checked weak lifetime, action delivery and invalid carrier refusal."""
from __future__ import annotations
import json, os, shutil, subprocess, sys, tempfile, unittest, zipfile
from pathlib import Path
try:
    from .test_goal0037_w300_linkabi_production_triad import BOOT, EXE, LIBDIR, PROBE, RTS, find_jdk_bin
except ImportError:
    from test_goal0037_w300_linkabi_production_triad import BOOT, EXE, LIBDIR, PROBE, RTS, find_jdk_bin
HS = """{-# LANGUAGE MagicHash, UnboxedTuples #-}
module WeakLifeMod where
import GHC.Prim (Int#, RealWorld, State#, Weak#, deRefWeak#, finalizeWeak#, mkWeak#, mkWeakNoFinalizer#)
{-# NOINLINE mkW #-}
mkW :: k -> v -> State# RealWorld -> (# State# RealWorld, Weak# v #)
mkW k v s = mkWeak# k v (\\s1 -> (# s1, v #)) s
{-# NOINLINE mkNoFin #-}
mkNoFin :: k -> v -> State# RealWorld -> (# State# RealWorld, Weak# v #)
mkNoFin k v s = mkWeakNoFinalizer# k v s
{-# NOINLINE deRefTail #-}
deRefTail :: Weak# v -> State# RealWorld -> (# State# RealWorld, Int#, v #)
deRefTail w s = deRefWeak# w s
{-# NOINLINE deRefCase #-}
deRefCase :: Weak# v -> State# RealWorld -> (# State# RealWorld, Int#, v #)
deRefCase w s = case deRefWeak# w s of (# s1, flag, v #) -> (# s1, flag, v #)
{-# NOINLINE finTail #-}
finTail :: Weak# v -> State# RealWorld -> (# State# RealWorld, Int#, (State# RealWorld -> (# State# RealWorld, a #)) #)
finTail w s = finalizeWeak# w s
{-# NOINLINE finCase #-}
finCase :: Weak# v -> State# RealWorld -> (# State# RealWorld, Int#, (State# RealWorld -> (# State# RealWorld, a #)) #)
finCase w s = case finalizeWeak# w s of (# s1, flag, a #) -> (# s1, flag, a #)
"""
ILLTYPED = """{-# LANGUAGE MagicHash, UnboxedTuples #-}
module IllMod where
import GHC.Prim (Int#, State#, deRefWeak#)
bad :: Int# -> State# s -> (# State# s, Int#, Int# #)
bad w s = deRefWeak# w s
"""
PROBE_JAVA = """
import ghcjvm.rts.*;
public class WeakLifeProbe {
  static void ck(boolean c, String m) { if (!c) throw new AssertionError(m); }
  static Fiber fiber() { Fiber f = new Fiber(65536L, 1024, true); ck(f.reserve(2, 2), "reserve"); return f; }
  static Fiber run(Info info, int wr, Object... refs) {
    Fiber f = fiber(); for (int i = 0; i < refs.length; ++i) f.r[i] = refs[i];
    f.pushInfo(Stop.frame(wr, 1)); f.next = info; return f; }
  public static void main(String[] a) throws Exception {
    Code code = Class.forName("hs.main.WeakLifeMod").asSubclass(Code.class).getConstructor(Info[].class, Object[].class, Info[].class).newInstance(new Info[0], new Object[0], new Info[0]);
    java.util.Map<String, Info> infos = new java.util.HashMap<>();
    for (int k = 0; k < 6; ++k) { Info i = code.info(k); if (i == null) break; infos.put(i.name, i); }
    ck(infos.size() >= 6, "INFO-COUNT " + infos.size());
    Object key = new MVar(), v = new MVar();
    switch (a[0]) {
      case "life" -> {
        Info mk = infos.get("WeakLifeMod.mkW"); ck(mk != null && mk.wordArgs == 0 && mk.refArgs == 2 && mk.formalArity == 3, "mkW info");
        Fiber f0 = run(mk, 0, key, v); ck(Dispatcher.run(f0) == Abi.DONE, "mkW DONE");
        ck(f0.r[0] instanceof Weak, "actual Weak with action"); Object w = f0.r[0];
        for (String fn : new String[] {"deRefTail", "deRefCase"}) {
          Info d = infos.get("WeakLifeMod." + fn);
          ck(d != null && d.wordArgs == 0 && d.refArgs == 1 && d.formalArity == 2, fn + " info");
          Fiber f = run(d, 1, w); ck(Dispatcher.run(f) == Abi.DONE, fn + " live DONE");
          ck(f.w[0] == 1 && f.r[0] == v, fn + " live flag/value identity"); }
        Info fc = infos.get("WeakLifeMod.finCase"); ck(fc != null && fc.refArgs == 1 && fc.formalArity == 2, "finCase info");
        Fiber g1 = run(fc, 1, w); ck(Dispatcher.run(g1) == Abi.DONE, "finCase DONE"); ck(g1.w[0] == 1 && g1.r[0] instanceof Pap, "first finalize delivers a callable action");
        Fiber call = fiber(); call.pushInfo(Stop.frame(0, 1));
        ck(Apply.applyVoid(call, g1.r[0]) == Abi.CONTINUE, "action enters");
        ck(Dispatcher.run(call) == Abi.DONE && call.r[0] == v, "finalizer retains the captured value");
        Info ft = infos.get("WeakLifeMod.finTail"); ck(ft != null && ft.refArgs == 1 && ft.formalArity == 2, "finTail info");
        Fiber g2 = run(ft, 1, w); ck(Dispatcher.run(g2) == Abi.DONE, "finTail DONE"); ck(g2.w[0] == 0 && g2.r[0] == Weak.DUMMY, "second finalize must not redeliver");
        Fiber f9 = run(infos.get("WeakLifeMod.deRefCase"), 1, w); ck(Dispatcher.run(f9) == Abi.DONE, "dead deRef DONE");
        ck(f9.w[0] == 0 && f9.r[0] == Weak.DUMMY, "dead deRef reports 0 + DUMMY"); }
      case "noAction" -> {
        Info mk = infos.get("WeakLifeMod.mkNoFin"); ck(mk != null && mk.refArgs == 2 && mk.formalArity == 3, "mkNoFin info");
        Fiber f0 = run(mk, 0, key, v); ck(Dispatcher.run(f0) == Abi.DONE, "mkNoFin DONE");
        ck(f0.r[0] instanceof Weak, "no-action Weak"); Object w = f0.r[0];
        Fiber g = run(infos.get("WeakLifeMod.finTail"), 1, w); ck(Dispatcher.run(g) == Abi.DONE, "finTail DONE");
        ck(g.w[0] == 0 && g.r[0] == Weak.DUMMY, "action-free finalize reports 0 + DUMMY");
        Fiber f = run(infos.get("WeakLifeMod.deRefTail"), 1, w); ck(Dispatcher.run(f) == Abi.DONE, "dead deRefTail DONE");
        ck(f.w[0] == 0 && f.r[0] == Weak.DUMMY, "action-free weak is dead after finalize"); }
      case "badWeak" -> {
        for (String fn : new String[] {"deRefTail", "deRefCase", "finTail", "finCase"}) {
          Info i = infos.get("WeakLifeMod." + fn); ck(i != null, fn + " info");
          for (Object bad : new Object[] {null, new Object()}) {
            Fiber f = run(i, 1, bad); ck(Dispatcher.run(f) == Abi.FAULT, fn + " on invalid weak must FAULT");
            ck(f.faultMessage() != null && f.faultMessage().contains("non-Weak"), fn + " fault names the refusal"); } } }
      default -> throw new AssertionError("INFO-MISSING WeakLifeMod." + a[0]);
    }
    System.out.println("WEAKLIFE-OK " + a[0]);
  }
}
"""
ENTRIES = ("mkW", "mkNoFin", "deRefTail", "deRefCase", "finTail", "finCase")
class LiveWeakLifeTriadTest(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        for path, tag in ((EXE, "GHC_JVM_EXE_GHC"), (RTS, "GHC_JVM_RTS_JAR"), (BOOT, "BOOT_ARCHIVE_JAR")):
            if not path.is_file(): raise unittest.SkipTest(f"missing {tag} artifact: {path}")
        cls.jdk = find_jdk_bin()
        if not (cls.jdk / "java").is_file() or not (cls.jdk / "javac").is_file(): raise unittest.SkipTest("no JDK (set JAVA_HOME)")
        tmp = tempfile.TemporaryDirectory(prefix="g37-weaklife-"); cls.addClassCleanup(tmp.cleanup)
        cls.cwd = Path(tmp.name).resolve()
        for src, dst in ((RTS, "rts.jar"), (BOOT, "boot.jar")): shutil.copyfile(src, cls.cwd / dst)
        (cls.cwd / "WeakLifeMod.hs").write_text(HS, encoding="utf-8"); (cls.cwd / "LoaderProbe.java").write_text(PROBE, encoding="utf-8"); (cls.cwd / "WeakLifeProbe.java").write_text(PROBE_JAVA, encoding="utf-8")
        subprocess.run([str(cls.jdk / "javac"), "-cp", "rts.jar", "LoaderProbe.java", "WeakLifeProbe.java"], cwd=cls.cwd, check=True, timeout=60, capture_output=True)
        cls.shims = cls.cwd / "shims"; cls.shims.mkdir()
        for name in ("java", "javac", "ghc", "python", "python3"):
            stub = cls.shims / name; stub.write_text("#!/bin/sh\necho hit >> hits\nexit 99\n", encoding="utf-8"); stub.chmod(0o700)
        cls.env = dict(os.environ, PATH=f"{cls.shims}:{os.environ['PATH']}", BOOT_ARCHIVE_JAR=str(BOOT))
        if LIBDIR.is_dir(): cls.env["GHC_JVM_GHC_LIBDIR"] = str(LIBDIR)  # pinned paths via env
        self = cls(); self.compile("WeakLifeMod.hs")
        with zipfile.ZipFile(cls.cwd / "weaklife.jar") as jar:
            self.assertEqual(sorted(n for n in jar.namelist() if n.endswith(".class")), ["hs/main/WeakLifeMod.class"])
            rows = json.loads(jar.read("hs/main/WeakLifeMod.link.json"))["bindings"]
            names = {r["id"]["name"] for r in rows if r["kind"] == "function"}
            self.assertTrue(set(ENTRIES) <= names, f"missing entries: {set(ENTRIES) - names}")
            self.assertIn("LOADER-OK hs/main/WeakLifeMod", self.java("LoaderProbe", "weaklife.jar", "hs/main/WeakLifeMod"))
    def compile(self, *inputs, ok=True, out="weaklife.jar"):
        target = self.cwd / out
        if target.exists(): target.unlink()
        res = subprocess.run([str(EXE), "--target=jvm", "--rts-abi=production", "--boot-archive",
                              "-o", out, *inputs], cwd=self.cwd, timeout=300, capture_output=True, env=self.env)
        self.assertFalse((self.cwd / "hits").exists(), "external tool invoked"); self.assertEqual(res.returncode == 0, ok, res.stderr[:2000])
        if not ok: self.assertEqual(b"", res.stdout); self.assertFalse(target.exists(), "refused compile wrote a jar")
        return res
    def java_raw(self, who, *args):
        cmd = [str(self.jdk / "java"), "-Xverify:all", "-Xmx256m", "-XX:ActiveProcessorCount=2", "-XX:-UsePerfData", "-cp", "rts.jar:boot.jar:.:weaklife.jar", who, *args]
        if sys.platform == "darwin":
            policy = ('(version 1)(allow default)(deny network*)(deny file-write*)' f'(allow file-write* (subpath "{self.cwd}") (literal "/dev/null"))' '(deny file-read* (subpath "/Users"))')
            cmd = ["/usr/bin/sandbox-exec", "-p", policy, *cmd]
        return subprocess.run(cmd, cwd=self.cwd, timeout=120, capture_output=True)
    def java(self, who, *args):
        res = self.java_raw(who, *args); self.assertEqual(res.returncode, 0, res.stdout + res.stderr[:2000]); return res.stdout.decode()
    def test_regression_live_deref_and_finalize_once(self):
        self.assertEqual(self.java("WeakLifeProbe", "life").strip(), "WEAKLIFE-OK life")
    def test_positive_action_free_finalize_is_dead(self):
        self.assertEqual(self.java("WeakLifeProbe", "noAction").strip(), "WEAKLIFE-OK noAction")
    def test_negative_invalid_weak_and_refused_compiles(self):
        self.assertEqual(self.java("WeakLifeProbe", "badWeak").strip(), "WEAKLIFE-OK badWeak")
        (self.cwd / "IllMod.hs").write_text(ILLTYPED, encoding="utf-8"); self.compile("IllMod.hs", ok=False, out="bad.jar")
        (self.cwd / "Broken.hs").write_text("module Broken where\nx :: Int# ->\n", encoding="utf-8"); self.compile("Broken.hs", ok=False, out="bad.jar")
        self.compile("WeakLifeMod.hs", "WeakLifeMod.hs", ok=False, out="bad.jar")
        good = (self.cwd / "weaklife.jar").read_bytes(); (self.cwd / "trunc.jar").write_bytes(good[: len(good) // 2])
        res = self.java_raw("LoaderProbe", "trunc.jar", "hs/main/WeakLifeMod")
        self.assertNotEqual(res.returncode, 0, res.stdout); self.assertNotIn(b"LOADER-OK", res.stdout)
        res = self.java_raw("WeakLifeProbe", "absent")
        self.assertNotEqual(res.returncode, 0, res.stdout); self.assertIn(b"INFO-MISSING", res.stderr)
if __name__ == "__main__":
    unittest.main()
