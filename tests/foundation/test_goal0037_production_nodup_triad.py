#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Goal 0037 (nodupreal): production noDuplicate#, real State# token.
Regression: valid noDuplicate# refused outright in the pinned corpus
(Conc.Sync/Debug.Trace/Event.Thread, probe16), so unsafePerformIO-style
exactly-once guards could not compile at all. Positive (+): archive +
Loader.check, -Xverify:all, Dispatcher/Fiber; tail noDuplicate# returns
the token, and non-tail noDuplicate# inside a let-bound shared thunk
suspends at an empty gate MVar# -- a second fiber forcing the same
thunk parks on the eager blackhole (blockedOn == thunk, never the
gate) -- one gate fill wakes the owner, publishes the exact sentinel,
and the waiter completes with that identical object and no second
take (gate empty: the effect ran exactly once). Negative (-):
ill-typed/malformed sources refuse with no jar; truncated jar and
absent binding refused/missing. Deterministic single-carrier schedule,
no sleeps, no threads spawned."""
from __future__ import annotations
import json, os, shutil, subprocess, sys, tempfile, unittest, zipfile
from pathlib import Path
try:
    from .test_goal0037_w300_linkabi_production_triad import BOOT, EXE, LIBDIR, PROBE, RTS, find_jdk_bin
except ImportError:
    from test_goal0037_w300_linkabi_production_triad import BOOT, EXE, LIBDIR, PROBE, RTS, find_jdk_bin
HS = """{-# LANGUAGE MagicHash, UnboxedTuples #-}
module NoDupMod where
import GHC.Prim (MVar#, RealWorld, State#, noDuplicate#, takeMVar#, realWorld#)
{-# NOINLINE effectBody #-}
effectBody :: MVar# RealWorld Int -> State# RealWorld -> (# State# RealWorld, Int #)
effectBody gate s0 = case noDuplicate# s0 of s1 -> takeMVar# gate s1
{-# NOINLINE mkSharedW #-}
mkSharedW :: MVar# RealWorld Int -> State# RealWorld -> (# State# RealWorld, Int #)
mkSharedW gate s0 = let t = case effectBody gate realWorld# of (# _, v #) -> v in (# s0, t #)
{-# NOINLINE forceW #-}
forceW :: a -> State# RealWorld -> (# State# RealWorld, a #)
forceW x s0 = x `seq` (# s0, x #)
{-# NOINLINE dupTailW #-}
dupTailW :: State# RealWorld -> State# RealWorld
dupTailW s = noDuplicate# s
"""
ILLTYPED = """{-# LANGUAGE MagicHash, UnboxedTuples #-}
module IllMod where
import GHC.Prim (Int#, RealWorld, State#, noDuplicate#)
bad :: Int# -> State# RealWorld -> (# State# RealWorld, Int# #)
bad n s = case noDuplicate# n of s1 -> (# s1, n #)
"""
PROBE_JAVA = """
import ghcjvm.rts.*;
public class NoDupProbe {
  static void ck(boolean c, String m) { if (!c) throw new AssertionError(m); }
  static Fiber fiber() { Fiber f = new Fiber(65536L, 1024, true); ck(f.reserve(4, 2), "reserve"); return f; }
  static Info find(Code code, String name) { for (int k = 0; k < 4; ++k) { Info i = code.info(k); if (i != null && ("NoDupMod." + name).equals(i.name)) return i; } return null; }
  static Fiber run(Info info, Object... refs) { Fiber f = fiber(); for (int i = 0; i < refs.length; ++i) f.r[i] = refs[i]; f.pushInfo(Stop.frame(0, 1)); f.next = info; return f; }
  static void fill(MVar mv, Object v) { Fiber pf = fiber(); pf.r[1] = v; ck(mv.put(pf) == Abi.CONTINUE, "fill put"); }
  public static void main(String[] a) throws Exception {
    Code code = Class.forName("hs.main.NoDupMod").asSubclass(Code.class).getConstructor(Info[].class, Object[].class, Info[].class).newInstance(new Info[0], new Object[0], new Info[0]);
    Info force = find(code, "forceW"), mk = find(code, "mkSharedW"), dup = find(code, "dupTailW");
    ck(force != null && mk != null && dup != null, "INFO-MISSING NoDupMod." + a[0]);
    ck(force.wordArgs == 0 && force.refArgs == 1 && force.formalArity == 2, "force info");
    switch (a[0]) {
      case "dupTailW" -> { Fiber f = fiber(); f.pushInfo(Stop.frame(0, 0)); f.next = dup;
        ck(Dispatcher.run(f) == Abi.DONE, "tail noDuplicate# DONE"); }
      case "compete", "solo" -> {
        MVar gate = new MVar(); Object sentinel = Con.of0(1);
        Fiber m = run(mk, gate); ck(Dispatcher.run(m) == Abi.DONE, "mkShared DONE");
        ck(m.r[0] instanceof Thunk, "shared cell is an updatable Thunk, saw " + m.r[0]); Thunk t = (Thunk) m.r[0];
        ck(t.stateAcquire() == Thunk.UNEVALUATED, "shared cell unevaluated");
        if (a[0].equals("solo")) fill(gate, sentinel);
        Fiber f1 = run(force, t);
        int s1 = Dispatcher.run(f1);
        if (a[0].equals("solo")) { ck(s1 == Abi.DONE && f1.r[0] == sentinel, "solo owner DONE identity"); }
        else {
          ck(s1 == Abi.BLOCK && f1.blockedOn == gate, "owner suspends at gate after noDuplicate#, blockedOn=" + f1.blockedOn);
          ck(t.stateAcquire() == Thunk.BLACKHOLE, "eager blackhole owned by suspended fiber");
          Fiber f2 = run(force, t);
          ck(Dispatcher.run(f2) == Abi.BLOCK && f2.blockedOn == t, "second fiber parks on thunk blackhole, blockedOn=" + f2.blockedOn);
          ck(gate.isEmpty(), "gate still empty: effect not yet run");
          fill(gate, sentinel);
          ck(Dispatcher.run(f1) == Abi.DONE && f1.r[0] == sentinel, "woken owner DONE identity");
          ck(t.stateAcquire() == Thunk.INDIRECTION && t.payload() == sentinel, "published exact sentinel");
          ck(Dispatcher.run(f2) == Abi.DONE && f2.r[0] == sentinel, "waiter shares identical result");
        }
        ck(gate.isEmpty(), "exactly one take consumed the single gate value");
        Fiber f3 = run(force, t);
        ck(Dispatcher.run(f3) == Abi.DONE && f3.r[0] == sentinel, "third force shares published value, body never re-runs");
        ck(gate.isEmpty(), "no second take after publish"); }
      default -> throw new AssertionError("INFO-MISSING NoDupMod." + a[0]);
    }
    System.out.println("NODUP-OK " + a[0]);
  }
}
"""
ENTRIES = ("effectBody", "mkSharedW", "forceW", "dupTailW")
class LiveNoDupTriadTest(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        for path, tag in ((EXE, "GHC_JVM_EXE_GHC"), (RTS, "GHC_JVM_RTS_JAR"), (BOOT, "BOOT_ARCHIVE_JAR")):
            if not path.is_file(): raise unittest.SkipTest(f"missing {tag} artifact: {path}")
        cls.jdk = find_jdk_bin()
        if not (cls.jdk / "java").is_file() or not (cls.jdk / "javac").is_file(): raise unittest.SkipTest("no JDK (set JAVA_HOME)")
        tmp = tempfile.TemporaryDirectory(prefix="g37-nodupreal-"); cls.addClassCleanup(tmp.cleanup)
        cls.cwd = Path(tmp.name).resolve()
        for src, dst in ((RTS, "rts.jar"), (BOOT, "boot.jar")): shutil.copyfile(src, cls.cwd / dst)
        (cls.cwd / "NoDupMod.hs").write_text(HS, encoding="utf-8")
        (cls.cwd / "LoaderProbe.java").write_text(PROBE, encoding="utf-8")
        (cls.cwd / "NoDupProbe.java").write_text(PROBE_JAVA, encoding="utf-8")
        subprocess.run([str(cls.jdk / "javac"), "-cp", "rts.jar", "LoaderProbe.java", "NoDupProbe.java"], cwd=cls.cwd, check=True, timeout=60, capture_output=True)
        cls.shims = cls.cwd / "shims"; cls.shims.mkdir()
        for name in ("java", "javac", "ghc", "python", "python3"):
            stub = cls.shims / name; stub.write_text("#!/bin/sh\necho hit >> hits\nexit 99\n", encoding="utf-8"); stub.chmod(0o700)
        cls.env = dict(os.environ, PATH=f"{cls.shims}:{os.environ['PATH']}", BOOT_ARCHIVE_JAR=str(BOOT))
        if LIBDIR.is_dir(): cls.env["GHC_JVM_GHC_LIBDIR"] = str(LIBDIR)
        self = cls(); self.compile("NoDupMod.hs")
        with zipfile.ZipFile(cls.cwd / "nodup.jar") as jar:
            self.assertEqual(sorted(n for n in jar.namelist() if n.endswith(".class")), ["hs/main/NoDupMod.class"])
            rows = json.loads(jar.read("hs/main/NoDupMod.link.json"))["bindings"]
            names = {r["id"]["name"] for r in rows if r["kind"] == "function"}
            self.assertTrue(set(ENTRIES) <= names, f"missing entries: {set(ENTRIES) - names}")
            self.assertIn("LOADER-OK hs/main/NoDupMod", self.java("LoaderProbe", "nodup.jar", "hs/main/NoDupMod"))
    def compile(self, *inputs, ok=True, out="nodup.jar"):
        target = self.cwd / out
        if target.exists(): target.unlink()
        res = subprocess.run([str(EXE), "--target=jvm", "--rts-abi=production", "--boot-archive", "-o", out, *inputs], cwd=self.cwd, timeout=300, capture_output=True, env=self.env)
        self.assertFalse((self.cwd / "hits").exists(), "external tool invoked"); self.assertEqual(res.returncode == 0, ok, res.stderr[:2000])
        if not ok: self.assertEqual(b"", res.stdout); self.assertFalse(target.exists(), "refused compile wrote a jar")
        return res
    def java_raw(self, who, *args):
        cmd = [str(self.jdk / "java"), "-Xverify:all", "-Xmx256m", "-XX:ActiveProcessorCount=2", "-XX:-UsePerfData", "-cp", "rts.jar:boot.jar:.:nodup.jar", who, *args]
        if sys.platform == "darwin":
            policy = ('(version 1)(allow default)(deny network*)(deny file-write*)' f'(allow file-write* (subpath "{self.cwd}") (literal "/dev/null"))' '(deny file-read* (subpath "/Users"))')
            cmd = ["/usr/bin/sandbox-exec", "-p", policy, *cmd]
        return subprocess.run(cmd, cwd=self.cwd, timeout=120, capture_output=True)
    def java(self, who, *args):
        res = self.java_raw(who, *args); self.assertEqual(res.returncode, 0, res.stdout + res.stderr[:2000]); return res.stdout.decode()
    def test_regression_competing_fibers_share_one_effect(self):
        self.assertEqual(self.java("NoDupProbe", "compete").strip(), "NODUP-OK compete")
    def test_positive_tail_and_solo_paths(self):
        for name in ("dupTailW", "solo"): self.assertEqual(self.java("NoDupProbe", name).strip(), "NODUP-OK " + name)
    def test_negative_illtyped_malformed_and_truncated_refused(self):
        (self.cwd / "IllMod.hs").write_text(ILLTYPED, encoding="utf-8"); self.compile("IllMod.hs", ok=False, out="bad.jar")
        (self.cwd / "Broken.hs").write_text("module Broken where\nx :: Int ->\n", encoding="utf-8"); self.compile("Broken.hs", ok=False, out="bad.jar")
        self.compile("NoDupMod.hs", "NoDupMod.hs", ok=False, out="bad.jar")
        good = (self.cwd / "nodup.jar").read_bytes(); (self.cwd / "trunc.jar").write_bytes(good[: len(good) // 2])
        res = self.java_raw("LoaderProbe", "trunc.jar", "hs/main/NoDupMod"); self.assertNotEqual(res.returncode, 0, res.stdout); self.assertNotIn(b"LOADER-OK", res.stdout)
        res = self.java_raw("NoDupProbe", "absent"); self.assertNotEqual(res.returncode, 0, res.stdout); self.assertIn(b"INFO-MISSING", res.stderr)
if __name__ == "__main__": unittest.main()
