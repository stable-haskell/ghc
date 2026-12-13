#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Goal 0037 weak234 triad: stale wrappers must not bypass refusal under grant.
Regression: with -Dghcjvm.allowUserFfi=true a freed wrapper classified
null and fell through the generic C downcall leg (RETURN, admitted);
owner-local provenance now refuses it stale BEFORE registration.
Negative (-): enabled stale (vp/vpp/pp) and a latch-controlled
release-vs-register race FAULT with nothing attached; disabled stale
and ordinary native FAULT. Positive (+): enabled live wrapper and
enabled ordinary unstamped native both register; enabled live wrapper
finalization still takes the exact fatal prohibition (exit 1)."""
from __future__ import annotations
import os, shutil, subprocess, sys, tempfile, unittest
from pathlib import Path
ROOT = Path(__file__).resolve().parents[2]
RTS = Path(os.environ.get("GHC_JVM_RTS_JAR", ROOT / ".build/jvm/ghc-jvm-rts.jar"))
def find_jdk_bin():
    jh = Path(os.environ.get("JAVA_HOME", "")); found = shutil.which("java")
    return jh / "bin" if (jh / "bin/java").is_file() else (Path(found).parent if found else Path(""))
EXPECTED = (b"ffi020: error: a C finalizer called back into Haskell.\n"
            b"   This was previously allowed, but is disallowed in GHC 6.10.2 and later.\n"
            b"   To create finalizers that may call back into Haskell, use\n"
            b"   Foreign.Concurrent.newForeignPtr instead of Foreign.newForeignPtr.\n")
def sandboxed(cwd, cmd):  # every test-class java/javac run stays sandboxed
    if sys.platform != "darwin": return cmd
    policy = ('(version 1)(allow default)(deny network*)(deny file-write*)'
              f'(allow file-write* (subpath "{cwd}") (literal "/dev/null"))' '(deny file-read* (subpath "/Users"))')
    return ["/usr/bin/sandbox-exec", "-p", policy, *cmd]
PROBE_JAVA = """
package ghcjvm.rts;
import java.nio.charset.StandardCharsets;
import java.util.concurrent.CountDownLatch;
import java.util.concurrent.TimeUnit;
import java.util.concurrent.atomic.AtomicReference;
public class Weak234Probe {
  static void ck(boolean c, String m) { if (!c) throw new AssertionError(m); }
  static Fiber fiber() { Fiber f = new Fiber(65536L, 1024, true); ck(f.reserve(4, 2), "reserve"); return f; }
  static Addr wrapper(String desc) {
    Object carrier = StablePtrOps.make(new MVar());
    return MallocOps.createAdjustor(carrier, null,
        Addr.staticBytes((desc + "\\0").getBytes(StandardCharsets.UTF_8))); }
  static Object liveWeak(Fiber f) {
    ck(Weak.mkNoFinalizer(f, new MVar(), new MVar()) == Abi.RETURN, "mkNoFinalizer");
    return f.r[0]; }
  static int addC(Fiber f, Addr fp, long flag, Object weak) {
    return Weak.addC(f, fp, Addr.nullAddr(), flag, Addr.nullAddr(), weak); }
  public static void main(String[] a) throws Exception {
    switch (a[0]) {
      case "stale" -> {
        Fiber f = fiber(); Object w = liveWeak(f);
        Addr vp = wrapper("vp"); MallocOps.freeHaskellFunPtr(vp);
        ck(addC(f, vp, 0L, w) == Abi.FAULT, "enabled stale vp must FAULT");
        Addr vpp = wrapper("vpp"); MallocOps.freeHaskellFunPtr(vpp);
        ck(addC(f, vpp, 1L, w) == Abi.FAULT, "enabled stale vpp must FAULT");
        Addr pp = wrapper("pp"); MallocOps.freeHaskellFunPtr(pp);
        ck(addC(f, pp, 0L, w) == Abi.FAULT, "enabled stale pp must FAULT");
        ck(((Weak) w).cFinalizerCount() == 0, "enabled stale attaches nothing"); }
      case "race" -> {
        Fiber f = fiber(); Object w = liveWeak(f); Addr fp = wrapper("vp");
        CountDownLatch holding = new CountDownLatch(1), go = new CountDownLatch(1);
        AtomicReference<Throwable> err = new AtomicReference<>();
        AtomicReference<Integer> outcome = new AtomicReference<>();
        Thread releaser = new Thread(() -> {
          try { synchronized (w) { holding.countDown(); go.await(); MallocOps.freeHaskellFunPtr(fp); } }
          catch (Throwable t) { err.set(t); } });
        Thread adder = new Thread(() -> outcome.set(
            Weak.addC(fiber(), fp, Addr.nullAddr(), 0L, Addr.nullAddr(), w)));
        releaser.start(); ck(holding.await(30, TimeUnit.SECONDS), "releaser holds weak monitor");
        adder.start(); go.countDown();
        releaser.join(30000); adder.join(30000);
        ck(!releaser.isAlive() && !adder.isAlive(), "race threads stuck");
        ck(err.get() == null, "releaser failed: " + err.get());
        ck(outcome.get() != null && outcome.get() == Abi.FAULT,
           "enabled race release must FAULT stale, got " + outcome.get());
        ck(((Weak) w).cFinalizerCount() == 0, "race attaches nothing"); }
      case "plus" -> {
        Fiber f = fiber(); Object w = liveWeak(f);
        ck(addC(f, wrapper("vp"), 0L, w) == Abi.RETURN && f.w[0] == 1, "enabled live vp registers");
        Fiber g = fiber(); Object w2 = liveWeak(g);
        ck(addC(g, new NativeSegment(8).addr(0), 0L, w2) == Abi.RETURN && g.w[0] == 1,
           "enabled ordinary unstamped native registers"); }
      case "minus" -> {
        Fiber f = fiber(); Object w = liveWeak(f);
        Addr stale = wrapper("vp"); MallocOps.freeHaskellFunPtr(stale);
        ck(addC(f, stale, 0L, w) == Abi.FAULT, "disabled stale must FAULT");
        ck(addC(f, new NativeSegment(8).addr(0), 0L, w) == Abi.FAULT,
           "disabled ordinary native must FAULT");
        ck(((Weak) w).cFinalizerCount() == 0, "disabled attaches nothing"); }
      case "finalize" -> {
        Main.activeProgramName = "ffi020";
        Fiber f = fiber(); Object w = liveWeak(f);
        ck(addC(f, wrapper("vp"), 0L, w) == Abi.RETURN && f.w[0] == 1, "enabled live registers");
        Weak.finalizeExplicit(fiber(), w);
        System.out.println("FINALIZE-RETURNED"); System.exit(3); }
      default -> throw new AssertionError("no mode " + a[0]);
    }
    System.out.println("WEAK234-OK " + a[0]);
  }
}
"""
class Weak234TriadTest(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        if not RTS.is_file(): raise unittest.SkipTest(f"missing GHC_JVM_RTS_JAR artifact: {RTS}")
        cls.jdk = find_jdk_bin()
        if not (cls.jdk / "java").is_file() or not (cls.jdk / "javac").is_file(): raise unittest.SkipTest("no JDK (set JAVA_HOME)")
        tmp = tempfile.TemporaryDirectory(prefix="g37-weak234-"); cls.addClassCleanup(tmp.cleanup)
        cls.cwd = Path(tmp.name).resolve()
        shutil.copyfile(RTS, cls.cwd / "rts.jar")
        (cls.cwd / "Weak234Probe.java").write_text(PROBE_JAVA, encoding="utf-8")
        # -d . puts the packaged ghcjvm.rts probe class under ./ghcjvm/rts/ on ".".
        subprocess.run(sandboxed(cls.cwd, [str(cls.jdk / "javac"), "-d", ".", "-cp", "rts.jar", "Weak234Probe.java"]), cwd=cls.cwd, check=True, timeout=60, capture_output=True)
    def probe(self, mode, grant):
        flag = "-Dghcjvm.allowUserFfi=true" if grant else "-Dghcjvm.allowUserFfi=false"
        return subprocess.run(sandboxed(self.cwd, [str(self.jdk / "java"), flag, "-Xverify:all", "-Xmx256m",
                              "--enable-native-access=ALL-UNNAMED", "-XX:ActiveProcessorCount=2",
                              "-XX:-UsePerfData", "-cp", "rts.jar:.", "ghcjvm.rts.Weak234Probe", mode]),
                              cwd=self.cwd, timeout=120, capture_output=True)
    def assertOk(self, res, mode):
        self.assertEqual((res.returncode, res.stdout.strip()), (0, f"WEAK234-OK {mode}".encode()), res.stderr[:2000])
    def test_regression_enabled_stale_wrapper_refused_before_registration(self):
        self.assertOk(self.probe("stale", True), "stale")
    def test_negative_enabled_release_race_refused(self):
        self.assertOk(self.probe("race", True), "race")
    def test_positive_enabled_live_wrapper_and_ordinary_native_register(self):
        self.assertOk(self.probe("plus", True), "plus")
    def test_regression_enabled_live_wrapper_finalize_fatal_exact(self):
        res = self.probe("finalize", True)
        self.assertEqual(res.returncode, 1, res.stdout + res.stderr[:2000])
        self.assertEqual(res.stderr, EXPECTED); self.assertNotIn(b"FINALIZE-RETURNED", res.stdout)
    def test_negative_disabled_stale_and_ordinary_native_refused(self):
        self.assertOk(self.probe("minus", False), "minus")
if __name__ == "__main__":
    unittest.main()
