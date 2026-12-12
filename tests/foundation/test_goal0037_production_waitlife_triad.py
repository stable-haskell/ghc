#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Goal 0037 (waitlife): production delay# on a real TimerService/Scheduler.
State-only delay# return, then continuation word; manual VIRTUAL clock,
no-timer fault, and the zero/negative boundary of Delay.delayUs (us<=0
parks-and-fires with a zero-nanosecond arm)."""
from __future__ import annotations
import json, os, shutil, subprocess, sys, tempfile, unittest, zipfile
from pathlib import Path
try:
    from .test_goal0037_w300_linkabi_production_triad import BOOT, EXE, LIBDIR, PROBE, RTS, find_jdk_bin
except ImportError:
    from test_goal0037_w300_linkabi_production_triad import BOOT, EXE, LIBDIR, PROBE, RTS, find_jdk_bin
HS = """{-# LANGUAGE MagicHash, UnboxedTuples #-}
module WaitMod where
import GHC.Prim (Int#, State#, RealWorld, delay#)
{-# NOINLINE delayW #-}
delayW :: Int# -> State# RealWorld -> (# State# RealWorld, Int# #)
delayW us s = case delay# us s of s1 -> (# s1, 77# #)
{-# NOINLINE delayTailW #-}
delayTailW :: Int# -> State# RealWorld -> State# RealWorld
delayTailW us s = delay# us s
"""
ILLTYPED = """{-# LANGUAGE MagicHash, UnboxedTuples #-}
module IllMod where
import GHC.Prim (Int#, State#, RealWorld, delay#)
badSwap :: Int# -> State# RealWorld -> State# RealWorld
badSwap us s = delay# s us
badArity :: State# RealWorld -> State# RealWorld
badArity s = delay# s
"""
PROBE_JAVA = """
import ghcjvm.rts.*;
import java.util.ArrayList;
public class WaitProbe {
  static void ck(boolean c, String m) { if (!c) throw new AssertionError(m); }
  static Info find(Code code, String name) { for (int k = 0; k < 16; ++k) { Info i = code.info(k); if (i != null && ("WaitMod." + name).equals(i.name)) return i; } return null; }
  static final class Receive extends Code {
    long value; int calls; final Info ret = Info.block(this, 0, Abi.RETURN_POINT, "receive", 1, 0, 0, 0);
    public Info info(int label) { return ret; }
    public int run(int label, Fiber f) { f.popR(); value = f.w[0]; calls++; return Abi.RETURN; }
  }
  static final class Done extends Code {
    int calls; final Info ret = Info.block(this, 0, Abi.RETURN_POINT, "done", 0, 0, 0, 0);
    public Info info(int label) { return ret; }
    public int run(int label, Fiber f) { f.popR(); ck(++calls == 1, "tail resumed twice"); return Abi.RETURN; }
  }
  static Fiber parent(Scheduler sch, Info info, int wStop, int rStop, Info ret) { Fiber p = sch.newFiber(0); p.pushInfo(Stop.frame(wStop, rStop)); p.pushInfo(ret); p.next = info; return p; }
  static Scheduler timers(TimerService.Mode mode) { Scheduler sch = new Scheduler(1); sch.attachTimers(new TimerService(mode, new ArrayList<>())); return sch; }
  public static void main(String[] a) throws Exception {
    Code code = Class.forName("hs.main.WaitMod").asSubclass(Code.class).getConstructor(Info[].class, Object[].class, Info[].class).newInstance(new Info[0], new Object[0], new Info[0]);
    Info info = find(code, a[0].equals("delayTailW") ? "delayTailW" : "delayW"); ck(info != null, "INFO-MISSING WaitMod." + a[0]);
    ck(info.wordArgs == 1 && info.refArgs == 0 && info.formalArity == 2, "delay info");
    switch (a[0]) {
      case "delayW" -> { Scheduler sch = timers(TimerService.Mode.VIRTUAL); Receive r = new Receive(); Fiber p = parent(sch, info, 1, 0, r.ret); p.w[0] = 1500;
        ck(Dispatcher.run(p) == Abi.BLOCK, "delay must BLOCK on the timer"); ck(r.calls == 0, "continuation must not run inline");
        sch.timers().advanceVirtual(1); sch.runUntilIdle(); ck(r.calls == 0, "1ms before the 2ms ceiling deadline: not due");
        sch.timers().advanceVirtual(1); sch.runUntilIdle(); ck(r.calls == 1 && r.value == 77, "resumed word 77: calls=" + r.calls + " value=" + r.value + " fault=" + p.faultMessage()); }
      case "delayTailW" -> { Scheduler sch = timers(TimerService.Mode.VIRTUAL); Done d = new Done(); Fiber p = parent(sch, info, 0, 0, d.ret); p.w[0] = 1500;
        ck(Dispatcher.run(p) == Abi.BLOCK, "tail delay must BLOCK"); ck(d.calls == 0, "tail return must not run inline");
        sch.timers().advanceVirtual(2); sch.runUntilIdle(); ck(d.calls == 1, "tail state-only return after wake: calls=" + d.calls + " fault=" + p.faultMessage()); }
      case "delayZeroW", "delayNegW", "delayRealZeroW" -> { long us = a[0].equals("delayNegW") ? -5000 : 0;
        Scheduler sch = timers(a[0].equals("delayRealZeroW") ? TimerService.Mode.REAL : TimerService.Mode.VIRTUAL);
        Receive r = new Receive(); Fiber p = parent(sch, info, 1, 0, r.ret); p.w[0] = us;
        ck(Dispatcher.run(p) == Abi.BLOCK, "us<=0 parks-and-fires (BLOCK, never CONTINUE)");
        sch.runUntilIdle(); ck(r.calls == 1 && r.value == 77, "zero/negative boundary resumes with no clock advance: calls=" + r.calls + " value=" + r.value + " fault=" + p.faultMessage()); }
      case "delayNoTimerW" -> { Scheduler sch = new Scheduler(1); Receive r = new Receive(); Fiber p = parent(sch, info, 1, 0, r.ret); p.w[0] = 1500;
        int st = Dispatcher.run(p); ck(st == Abi.FAULT, "no-timer delay must FAULT, saw " + st); ck(r.calls == 0, "no continuation on fault");
        ck(p.faultMessage() != null && p.faultMessage().contains("no timer service"), "no-timer fault message: " + p.faultMessage()); }
      default -> throw new AssertionError("INFO-MISSING WaitMod." + a[0]);
    }
    System.out.println("WAIT-OK " + a[0]); }
}
"""
ENTRIES = ("delayW", "delayTailW")
class LiveWaitlifeTriadTest(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        for path, tag in ((EXE, "GHC_JVM_EXE_GHC"), (RTS, "GHC_JVM_RTS_JAR"), (BOOT, "BOOT_ARCHIVE_JAR")):
            if not path.is_file(): raise unittest.SkipTest(f"missing {tag} artifact: {path}")
        cls.jdk = find_jdk_bin()
        if not (cls.jdk / "java").is_file() or not (cls.jdk / "javac").is_file(): raise unittest.SkipTest("no JDK (set JAVA_HOME)")
        tmp = tempfile.TemporaryDirectory(prefix="g37-waitlife-wait-"); cls.addClassCleanup(tmp.cleanup)
        cls.cwd = Path(tmp.name).resolve()
        for src, dst in ((RTS, "rts.jar"), (BOOT, "boot.jar")): shutil.copyfile(src, cls.cwd / dst)
        (cls.cwd / "WaitMod.hs").write_text(HS, encoding="utf-8"); (cls.cwd / "LoaderProbe.java").write_text(PROBE, encoding="utf-8"); (cls.cwd / "WaitProbe.java").write_text(PROBE_JAVA, encoding="utf-8")
        subprocess.run([str(cls.jdk / "javac"), "-cp", "rts.jar", "LoaderProbe.java", "WaitProbe.java"], cwd=cls.cwd, check=True, timeout=60, capture_output=True)
        cls.shims = cls.cwd / "shims"; cls.shims.mkdir()
        for name in ("java", "javac", "ghc", "python", "python3"):
            stub = cls.shims / name
            stub.write_text("#!/bin/sh\necho hit >> hits\nexit 99\n", encoding="utf-8"); stub.chmod(0o700)
        cls.env = dict(os.environ, PATH=f"{cls.shims}:{os.environ['PATH']}", BOOT_ARCHIVE_JAR=str(BOOT))
        if LIBDIR.is_dir(): cls.env["GHC_JVM_GHC_LIBDIR"] = str(LIBDIR)
        self = cls(); self.compile("WaitMod.hs")
        with zipfile.ZipFile(cls.cwd / "wait.jar") as jar:
            self.assertEqual(sorted(n for n in jar.namelist() if n.endswith(".class")), ["hs/main/WaitMod.class"])
            rows = json.loads(jar.read("hs/main/WaitMod.link.json"))["bindings"]
            names = {r["id"]["name"] for r in rows if r["kind"] == "function"}
            self.assertTrue(set(ENTRIES) <= names, f"missing entries: {set(ENTRIES) - names}")
            self.assertIn("LOADER-OK hs/main/WaitMod", self.java("LoaderProbe", "wait.jar", "hs/main/WaitMod"))
    def compile(self, *inputs, ok=True, out="wait.jar"):
        target = self.cwd / out; target.unlink() if target.exists() else None
        res = subprocess.run([str(EXE), "--target=jvm", "--rts-abi=production", "--boot-archive", "-o", out, *inputs], cwd=self.cwd, timeout=300, capture_output=True, env=self.env)
        self.assertFalse((self.cwd / "hits").exists(), "external tool invoked"); self.assertEqual(res.returncode == 0, ok, res.stderr[:2000])
        if not ok: self.assertEqual(b"", res.stdout); self.assertFalse(target.exists(), "refused compile wrote a jar")
        return res
    def java_raw(self, who, *args):
        cmd = [str(self.jdk / "java"), "-Xverify:all", "-Xmx256m", "-XX:ActiveProcessorCount=2", "-XX:-UsePerfData", "-cp", "rts.jar:boot.jar:.:wait.jar", who, *args]
        if sys.platform == "darwin":
            policy = '(version 1)(allow default)(deny network*)(deny file-write*)' f'(allow file-write* (subpath "{self.cwd}") (literal "/dev/null"))' '(deny file-read* (subpath "/Users"))'; cmd = ["/usr/bin/sandbox-exec", "-p", policy, *cmd]
        return subprocess.run(cmd, cwd=self.cwd, timeout=120, capture_output=True)
    def java(self, who, *args):
        res = self.java_raw(who, *args); self.assertEqual(res.returncode, 0, res.stdout + res.stderr[:2000]); return res.stdout.decode()
    def test_regression_multi_scrutinee_delay_continuation_word(self):
        self.assertEqual(self.java("WaitProbe", "delayW").strip(), "WAIT-OK delayW")
    def test_positive_tail_state_only_return(self):
        self.assertEqual(self.java("WaitProbe", "delayTailW").strip(), "WAIT-OK delayTailW")
    def test_positive_zero_and_negative_boundary(self):
        for name in ("delayZeroW", "delayNegW", "delayRealZeroW"): self.assertEqual(self.java("WaitProbe", name).strip(), "WAIT-OK " + name)
    def test_negative_no_timer_service_faults(self):
        self.assertEqual(self.java("WaitProbe", "delayNoTimerW").strip(), "WAIT-OK delayNoTimerW")
    def test_negative_illtyped_malformed_and_truncated_refused(self):
        (self.cwd / "IllMod.hs").write_text(ILLTYPED, encoding="utf-8"); self.compile("IllMod.hs", ok=False, out="bad.jar")
        (self.cwd / "Broken.hs").write_text("module Broken where\nx :: Int ->\n", encoding="utf-8"); self.compile("Broken.hs", ok=False, out="bad.jar")
        self.compile("WaitMod.hs", "WaitMod.hs", ok=False, out="bad.jar")
        good = (self.cwd / "wait.jar").read_bytes(); (self.cwd / "trunc.jar").write_bytes(good[: len(good) // 2])
        res = self.java_raw("LoaderProbe", "trunc.jar", "hs/main/WaitMod"); self.assertNotEqual(res.returncode, 0, res.stdout); self.assertNotIn(b"LOADER-OK", res.stdout)
        res = self.java_raw("WaitProbe", "absent")
        self.assertNotEqual(res.returncode, 0, res.stdout); self.assertIn(b"INFO-MISSING", res.stderr)
if __name__ == "__main__": unittest.main()
