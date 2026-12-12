#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Goal 0037 (forklive): production fork#/forkOn#/yield#/killThread#.
Exercise scheduling, child effects and exception identity at runtime."""
from __future__ import annotations
import json, os, shutil, subprocess, sys, tempfile, unittest, zipfile
from pathlib import Path
try:
    from .test_goal0037_w300_linkabi_production_triad import BOOT, EXE, LIBDIR, PROBE, RTS, find_jdk_bin
except ImportError:
    from test_goal0037_w300_linkabi_production_triad import BOOT, EXE, LIBDIR, PROBE, RTS, find_jdk_bin
HS = """{-# LANGUAGE MagicHash, UnboxedTuples #-}
module ForkMod where
import GHC.Prim (Int#, MVar#, State#, RealWorld, ThreadId#, fork#, forkOn#, yield#, killThread#, putMVar#, catch#, (+#))
{-# NOINLINE childYield #-}
childYield :: State# RealWorld -> State# RealWorld
childYield s = yield# s
{-# NOINLINE forkW #-}
forkW :: (State# RealWorld -> (# State# RealWorld, Int #)) -> State# RealWorld -> (# State# RealWorld, ThreadId# #)
forkW act s = fork# act s
{-# NOINLINE forkChildW #-}
forkChildW :: MVar# RealWorld Int -> Int -> State# RealWorld -> (# State# RealWorld, ThreadId# #)
forkChildW mv x s = fork# (\\s1 -> case putMVar# mv x s1 of s2 -> (# s2, x #)) s
{-# NOINLINE forkOnChildW #-}
forkOnChildW :: Int# -> MVar# RealWorld Int -> Int -> State# RealWorld -> (# State# RealWorld, ThreadId# #)
forkOnChildW cpu mv x s = forkOn# cpu (\\s1 -> case putMVar# mv x s1 of s2 -> (# s2, x #)) s
{-# NOINLINE yieldW #-}
yieldW :: Int# -> State# RealWorld -> (# State# RealWorld, Int# #)
yieldW n s = case yield# s of s1 -> (# s1, n +# 1# #)
{-# NOINLINE yieldTailW #-}
yieldTailW :: State# RealWorld -> State# RealWorld
yieldTailW s = yield# s
{-# NOINLINE killSelfW #-}
killSelfW :: ThreadId# -> Int -> State# RealWorld -> State# RealWorld
killSelfW tid x s = killThread# tid x s
{-# NOINLINE killSelfThenW #-}
killSelfThenW :: ThreadId# -> Int -> State# RealWorld -> (# State# RealWorld, Int# #)
killSelfThenW tid x s = case killThread# tid x s of s1 -> (# s1, 111# #)
handle77 :: Int -> State# RealWorld -> (# State# RealWorld, Int# #)
handle77 _ s = (# s, 77# #)
{-# NOINLINE caughtKillW #-}
caughtKillW :: ThreadId# -> Int -> State# RealWorld -> (# State# RealWorld, Int# #)
caughtKillW tid x s = catch# (killSelfThenW tid x) handle77 s
"""
ILLTYPED = """{-# LANGUAGE MagicHash, UnboxedTuples #-}
module IllMod where
import GHC.Prim (Int#, State#, RealWorld, yield#, fork#)
badYield :: Int# -> State# RealWorld -> State# RealWorld
badYield n s = yield# n
badFork :: State# RealWorld -> (# State# RealWorld, Int# #)
badFork s = case fork# (1# :: Int#) s of (# s1, _ #) -> (# s1, 1# #)
"""
PROBE_JAVA = """
import ghcjvm.rts.*;
public class ForkProbe {
  static void ck(boolean c, String m) { if (!c) throw new AssertionError(m); }
  static Fiber fiber() { Fiber f = new Fiber(65536L, 1024, true); ck(f.reserve(2, 2), "reserve"); return f; }
  static Info find(Code code, String name) { for (int k = 0; k < 16; ++k) { Info i = code.info(k); if (i != null && ("ForkMod." + name).equals(i.name)) return i; } return null; }
  static void ckFull(MVar mv, Object v, String tag) { Fiber pf = fiber(); ck(mv.tryRead(pf) == Abi.CONTINUE && pf.w[0] == 1 && pf.r[0] == v, tag); }
  static void ckEmpty(MVar mv, String tag) { Fiber pf = fiber(); ck(mv.tryRead(pf) == Abi.CONTINUE && pf.w[0] == 0 && mv.isEmpty(), tag); }
  static final class Receive extends Code {
    long value; int calls; final Info ret = Info.block(this, 0, Abi.RETURN_POINT, "receive", 1, 0, 0, 0);
    public Info info(int label) { return ret; }
    public int run(int label, Fiber f) { f.popR(); value = f.w[0]; calls++; return Abi.RETURN; }
  }
  static Fiber schedParent(Scheduler sch, Info info, int wStop, int rStop) { Fiber p = sch.newFiber(0); p.pushInfo(Stop.frame(wStop, rStop)); p.next = info; return p; }
  public static void main(String[] a) throws Exception {
    Code code = Class.forName("hs.main.ForkMod").asSubclass(Code.class).getConstructor(Info[].class, Object[].class, Info[].class).newInstance(new Info[0], new Object[0], new Info[0]);
    Info info = find(code, a[0].equals("yieldSchedW") ? "yieldW" : a[0]); ck(info != null, "INFO-MISSING ForkMod." + a[0]);
    switch (a[0]) {
      case "yieldW" -> { Fiber f = fiber(); ck(info.wordArgs == 1 && info.refArgs == 0 && info.formalArity == 2, "yield info"); f.w[0] = 41; f.pushInfo(Stop.frame(1, 0)); f.next = info;
        ck(Dispatcher.run(f) == Abi.DONE, "yield DONE"); ck(f.yields >= 1, "yield YIELD arm"); ck(f.w[0] == 42, "non-tail yield word"); }
      case "yieldTailW" -> { Fiber f = fiber(); ck(info.wordArgs == 0 && info.refArgs == 0 && info.formalArity == 1, "yieldTail info");
        f.pushInfo(Stop.frame(0, 0)); f.next = info; ck(Dispatcher.run(f) == Abi.DONE, "yieldTail DONE"); ck(f.yields >= 1, "tail yield arm"); }
      case "yieldSchedW" -> { Scheduler sch = new Scheduler(1); Fiber p = schedParent(sch, info, 1, 0); Receive r = new Receive(); p.pushInfo(r.ret); p.w[0] = 41;
        ck(Dispatcher.run(p) == Abi.YIELD, "scheduler yield must exit YIELD"); ck(p.yields >= 1, "sched yields"); sch.runUntilIdle(); ck(r.calls == 1 && r.value == 42, "scheduler-resumed continuation word "+r.value+" calls "+r.calls+" fault "+p.faultMessage()); ck(p.yields >= 1, "sched yields kept"); }
      case "forkW" -> { Scheduler sch = new Scheduler(1); Fiber p = schedParent(sch, info, 0, 1); Info child = find(code, "childYield"); ck(child != null, "child info"); ck(info.wordArgs == 0 && info.refArgs == 1 && info.formalArity == 2, "fork info");
        p.r[0] = child; ck(Dispatcher.run(p) == Abi.DONE, "fork DONE"); ck(p.r[0] instanceof ThreadId, "fork holder type"); ThreadId holder = (ThreadId) p.r[0];
        ck(holder != ThreadId.forFiber(p), "child holder distinct from parent"); ck(holder.toString().startsWith("ThreadId "), "holder show"); sch.runUntilIdle(); }
      case "forkChildW", "forkOnChildW" -> { for (long cpu : a[0].equals("forkOnChildW") ? new long[]{5, -1} : new long[]{0}) {
        Scheduler sch = new Scheduler(2); MVar mv = new MVar(); Object sentinel = new Object(); Fiber p = schedParent(sch, info, 0, 1);
        if (a[0].equals("forkOnChildW")) { ck(info.wordArgs == 1 && info.refArgs == 2 && info.formalArity == 4, "forkOn info"); p.w[0] = cpu; p.r[0] = mv; p.r[1] = sentinel; }
        else { ck(info.wordArgs == 0 && info.refArgs == 2 && info.formalArity == 3, "forkChild info"); p.r[0] = mv; p.r[1] = sentinel; }
        ck(Dispatcher.run(p) == Abi.DONE, "forkChild DONE"); ck(p.r[0] instanceof ThreadId, "child holder"); ck(((ThreadId) p.r[0]) != ThreadId.forFiber(p), "child distinct"); ckEmpty(mv, "child must not run inline");
        sch.runUntilIdle(); ckFull(mv, sentinel, "child put sentinel identity"); } }
      case "killSelfW", "killSelfThenW", "caughtKillW" -> { Scheduler sch = new Scheduler(1); Fiber p = schedParent(sch, info, 0, a[0].equals("killSelfW") ? 0 : 1); Object exc = new Object(); ck(info.wordArgs == 0 && info.refArgs == 2 && info.formalArity == 3, "kill info");
        p.r[0] = ThreadId.forFiber(p); p.r[1] = exc; p.w[0] = -99;
        int st = Dispatcher.run(p); if (a[0].equals("caughtKillW")) { ck(st == Abi.DONE, "caught kill DONE"); ck(p.w[0] == 77, "caught kill handler 77, not continuation 111"); }
        else { ck(st == Abi.FAULT, "uncaught self-kill FAULT"); ck(p.raised != null && p.raised.payload() == exc, "self-kill payload identity"); ck(HsException.USER.equals(p.raised.tag()), "self-kill USER tag"); if (!a[0].equals("killSelfW")) ck(p.w[0] == -99, "111 never ran"); } }
      default -> throw new AssertionError("INFO-MISSING ForkMod." + a[0]);
    }
    System.out.println("FORK-OK " + a[0]); }
}
"""
ENTRIES = ("yieldW", "yieldTailW", "forkW", "forkChildW", "forkOnChildW", "killSelfW", "killSelfThenW", "caughtKillW", "childYield")
class LiveForkTriadTest(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        for path, tag in ((EXE, "GHC_JVM_EXE_GHC"), (RTS, "GHC_JVM_RTS_JAR"), (BOOT, "BOOT_ARCHIVE_JAR")):
            if not path.is_file(): raise unittest.SkipTest(f"missing {tag} artifact: {path}")
        cls.jdk = find_jdk_bin()
        if not (cls.jdk / "java").is_file() or not (cls.jdk / "javac").is_file(): raise unittest.SkipTest("no JDK (set JAVA_HOME)")
        tmp = tempfile.TemporaryDirectory(prefix="g37-forklive-fork-"); cls.addClassCleanup(tmp.cleanup)
        cls.cwd = Path(tmp.name).resolve()
        for src, dst in ((RTS, "rts.jar"), (BOOT, "boot.jar")): shutil.copyfile(src, cls.cwd / dst)
        (cls.cwd / "ForkMod.hs").write_text(HS, encoding="utf-8"); (cls.cwd / "LoaderProbe.java").write_text(PROBE, encoding="utf-8"); (cls.cwd / "ForkProbe.java").write_text(PROBE_JAVA, encoding="utf-8")
        subprocess.run([str(cls.jdk / "javac"), "-cp", "rts.jar", "LoaderProbe.java", "ForkProbe.java"], cwd=cls.cwd, check=True, timeout=60, capture_output=True)
        cls.shims = cls.cwd / "shims"; cls.shims.mkdir()
        for name in ("java", "javac", "ghc", "python", "python3"):
            stub = cls.shims / name
            stub.write_text("#!/bin/sh\necho hit >> hits\nexit 99\n", encoding="utf-8"); stub.chmod(0o700)
        cls.env = dict(os.environ, PATH=f"{cls.shims}:{os.environ['PATH']}", BOOT_ARCHIVE_JAR=str(BOOT))
        if LIBDIR.is_dir(): cls.env["GHC_JVM_GHC_LIBDIR"] = str(LIBDIR)
        self = cls(); self.compile("ForkMod.hs")
        with zipfile.ZipFile(cls.cwd / "fork.jar") as jar:
            self.assertEqual(sorted(n for n in jar.namelist() if n.endswith(".class")), ["hs/main/ForkMod.class"])
            rows = json.loads(jar.read("hs/main/ForkMod.link.json"))["bindings"]
            names = {r["id"]["name"] for r in rows if r["kind"] == "function"}
            self.assertTrue(set(ENTRIES) <= names, f"missing entries: {set(ENTRIES) - names}")
            self.assertIn("LOADER-OK hs/main/ForkMod", self.java("LoaderProbe", "fork.jar", "hs/main/ForkMod"))
    def compile(self, *inputs, ok=True, out="fork.jar"):
        target = self.cwd / out; target.unlink() if target.exists() else None
        res = subprocess.run([str(EXE), "--target=jvm", "--rts-abi=production", "--boot-archive", "-o", out, *inputs], cwd=self.cwd, timeout=300, capture_output=True, env=self.env)
        self.assertFalse((self.cwd / "hits").exists(), "external tool invoked"); self.assertEqual(res.returncode == 0, ok, res.stderr[:2000])
        if not ok: self.assertEqual(b"", res.stdout); self.assertFalse(target.exists(), "refused compile wrote a jar")
        return res
    def java_raw(self, who, *args):
        cmd = [str(self.jdk / "java"), "-Xverify:all", "-Xmx256m", "-XX:ActiveProcessorCount=2", "-XX:-UsePerfData", "-cp", "rts.jar:boot.jar:.:fork.jar", who, *args]
        if sys.platform == "darwin":
            policy = '(version 1)(allow default)(deny network*)(deny file-write*)' f'(allow file-write* (subpath "{self.cwd}") (literal "/dev/null"))' '(deny file-read* (subpath "/Users"))'; cmd = ["/usr/bin/sandbox-exec", "-p", policy, *cmd]
        return subprocess.run(cmd, cwd=self.cwd, timeout=120, capture_output=True)
    def java(self, who, *args):
        res = self.java_raw(who, *args); self.assertEqual(res.returncode, 0, res.stdout + res.stderr[:2000]); return res.stdout.decode()
    def test_regression_non_tail_yield_continuation(self):
        self.assertEqual(self.java("ForkProbe", "yieldW").strip(), "FORK-OK yieldW")
    def test_positive_tail_and_scheduler_yield(self):
        for name in ("yieldTailW", "yieldSchedW"): self.assertEqual(self.java("ForkProbe", name).strip(), "FORK-OK " + name)
    def test_positive_fork_child_not_inline(self):
        for name in ("forkW", "forkChildW", "forkOnChildW"): self.assertEqual(self.java("ForkProbe", name).strip(), "FORK-OK " + name)
    def test_positive_self_kill_and_caught_kill(self):
        for name in ("killSelfW", "killSelfThenW", "caughtKillW"): self.assertEqual(self.java("ForkProbe", name).strip(), "FORK-OK " + name)
    def test_negative_illtyped_malformed_and_truncated_refused(self):
        (self.cwd / "IllMod.hs").write_text(ILLTYPED, encoding="utf-8"); self.compile("IllMod.hs", ok=False, out="bad.jar")
        (self.cwd / "Broken.hs").write_text("module Broken where\nx :: Int ->\n", encoding="utf-8"); self.compile("Broken.hs", ok=False, out="bad.jar")
        self.compile("ForkMod.hs", "ForkMod.hs", ok=False, out="bad.jar")
        good = (self.cwd / "fork.jar").read_bytes(); (self.cwd / "trunc.jar").write_bytes(good[: len(good) // 2])
        res = self.java_raw("LoaderProbe", "trunc.jar", "hs/main/ForkMod"); self.assertNotEqual(res.returncode, 0, res.stdout); self.assertNotIn(b"LOADER-OK", res.stdout)
        res = self.java_raw("ForkProbe", "absent")
        self.assertNotEqual(res.returncode, 0, res.stdout); self.assertIn(b"INFO-MISSING", res.stderr)
if __name__ == "__main__": unittest.main()
