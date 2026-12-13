#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Goal 0037 weak237 triad: wrapper identity across reuse, aliases, races.
Regression: freed A at reused raw address removed/freed B; native alias
of a live wrapper fell through the generic leg; provenance retained the
AdjustorEntry/hptr callback graph. Positive (+): live readAddrOffAddr#
alias keeps vp registration and pp signature refusal. Negative (-):
stale A (stamped+unstamped) free refuses leaving B intact; released
alias FAULT enabled+disabled; race FAULT after adder proven BLOCKED on
the weak monitor via ThreadMXBean (bounded poll, no sleep-for-sync);
stamp fields are only long/String, never entry/carrier/arena."""
from __future__ import annotations
import os, shutil, subprocess, sys, tempfile, unittest
from pathlib import Path
ROOT = Path(__file__).resolve().parents[2]
RTS = Path(os.environ.get("GHC_JVM_RTS_JAR", ROOT / ".build/jvm/ghc-jvm-rts.jar"))
def find_jdk_bin():
    jh = Path(os.environ.get("JAVA_HOME", "")); found = shutil.which("java")
    return jh / "bin" if (jh / "bin/java").is_file() else (Path(found).parent if found else Path(""))
def sandboxed(cwd, cmd):  # every test-class java/javac run stays sandboxed
    if sys.platform != "darwin": return cmd
    policy = ('(version 1)(allow default)(deny network*)(deny file-write*)'
              f'(allow file-write* (subpath "{cwd}") (literal "/dev/null"))' '(deny file-read* (subpath "/Users"))')
    return ["/usr/bin/sandbox-exec", "-p", policy, *cmd]
PROBE_JAVA = """
package ghcjvm.rts;
import java.lang.management.*;
import java.lang.reflect.Field;
import java.nio.charset.StandardCharsets;
import java.util.Map;
import java.util.concurrent.*;
import java.util.concurrent.atomic.AtomicReference; import java.util.concurrent.locks.LockSupport;
public class Weak237Probe {
  static void ck(boolean c, String m) { if (!c) throw new AssertionError(m); }
  static Fiber fiber() { Fiber f = new Fiber(65536L, 1024, true); ck(f.reserve(4, 2), "reserve"); return f; }
  static Addr wrapper(String desc, Object carrier) {
    return MallocOps.createAdjustor(carrier, null, Addr.staticBytes((desc + "\\0").getBytes(StandardCharsets.UTF_8))); }
  static Object liveWeak(Fiber f) {
    ck(Weak.mkNoFinalizer(f, new MVar(), new MVar()) == Abi.RETURN, "mkNoFinalizer"); return f.r[0]; }
  static int addC(Fiber f, Addr fp, long flag, Object weak) {
    return Weak.addC(f, fp, Addr.nullAddr(), flag, Addr.nullAddr(), weak); }
  static Addr aliasOf(Addr target) {  // C-written cell read back via readAddrOffAddr#
    NativeSegment src = new NativeSegment(8); src.markNativeTouched();
    src.setLong(0, MallocOps.toNativeAddress(target).address()); return src.addr(0).readAddrOff(0); }
  static boolean freeRefused(Addr fp) { try { MallocOps.freeHaskellFunPtr(fp); } catch (IllegalStateException e) { return true; } return false; }
  @SuppressWarnings("unchecked")
  static Map<Long, Object> adjustorMap() throws Exception {
    Field fld = MallocOps.class.getDeclaredField("ADJUSTOR_MAP"); fld.setAccessible(true); return (Map<Long, Object>) fld.get(null); }
  public static void main(String[] a) throws Exception {
    switch (a[0]) {
      case "reuse" -> {  // controlled reuse: B entry rekeyed to A's raw address
        Addr staleA = wrapper("vp", StablePtrOps.make(new MVar()));
        long rawA = MallocOps.toNativeAddress(staleA).address();
        MallocOps.freeHaskellFunPtr(staleA);
        Object carrierB = StablePtrOps.make(new MVar()); Addr b = wrapper("vp", carrierB);
        long rawB = MallocOps.toNativeAddress(b).address();
        Map<Long, Object> map = adjustorMap(); Object entryB = map.get(rawB);
        ck(entryB != null, "B registered");
        map.remove(rawB); map.put(rawA, entryB);  // allocator reuse of A's address by B
        Addr unstamped = NativeSegment.borrowExternal(java.lang.foreign.MemorySegment.ofAddress(rawA).reinterpret(Long.MAX_VALUE)).addr(0);
        ck(freeRefused(unstamped), "unstamped stale free must refuse after reuse");
        ck(freeRefused(staleA), "stamped stale A free must refuse after reuse");
        ck(map.get(rawA) == entryB, "stale frees must not remove B registration"); ck(StablePtrOps.deRef(carrierB) != null, "stale frees must not free B stable ptr"); }
      case "alias" -> {  // enabled: live alias keeps signature + stale status
        Fiber f = fiber(); Object w = liveWeak(f);
        Addr vp = wrapper("vp", StablePtrOps.make(new MVar())); Addr aliasVp = aliasOf(vp);
        ck(addC(f, aliasVp, 0L, w) == Abi.RETURN && f.w[0] == 1, "enabled live vp alias registers");
        Fiber g = fiber(); Object w2 = liveWeak(g);
        Addr pp = wrapper("pp", StablePtrOps.make(new MVar()));
        ck(addC(g, aliasOf(pp), 0L, w2) == Abi.FAULT, "enabled live pp alias signature must FAULT");
        MallocOps.freeHaskellFunPtr(vp);
        Fiber h = fiber(); Object w3 = liveWeak(h);
        ck(addC(h, aliasVp, 0L, w3) == Abi.FAULT && ((Weak) w3).cFinalizerCount() == 0, "enabled released alias must FAULT stale"); }
      case "minus" -> {  // Unregistered native cells refuse before registration.
        Addr vp = wrapper("vp", StablePtrOps.make(new MVar())); long bits = MallocOps.toNativeAddress(vp).address();
        NativeSegment src = new NativeSegment(8); src.markNativeTouched(); src.setLong(0, bits);
        for (int i = 0; i < 2; i++) {
          if (i == 1) MallocOps.freeHaskellFunPtr(vp);
          try { src.addr(0).readAddrOff(0); throw new AssertionError("unregistered alias"); }
          catch (IllegalStateException e) { ck(e.getMessage().contains("unregistered pointer cell"), e.toString()); } } }
      case "race" -> {  // adder proven BLOCKED on releaser-held weak monitor first
        Object w = liveWeak(fiber()); Addr fp = wrapper("vp", StablePtrOps.make(new MVar()));
        CountDownLatch holding = new CountDownLatch(1), go = new CountDownLatch(1);
        AtomicReference<Throwable> err = new AtomicReference<>();
        AtomicReference<Integer> outcome = new AtomicReference<>();
        Thread releaser = new Thread(() -> {
          try { synchronized (w) { holding.countDown(); go.await(); MallocOps.freeHaskellFunPtr(fp); } }
          catch (Throwable t) { err.set(t); } }, "weak237-releaser");
        Thread adder = new Thread(() -> outcome.set(Weak.addC(fiber(), fp, Addr.nullAddr(), 0L, Addr.nullAddr(), w)), "weak237-adder");
        releaser.start(); ck(holding.await(30, TimeUnit.SECONDS), "releaser holds weak monitor");
        adder.start();
        ThreadMXBean mx = ManagementFactory.getThreadMXBean(); boolean blocked = false;
        long deadline = System.nanoTime() + TimeUnit.SECONDS.toNanos(30);
        while (!blocked && System.nanoTime() < deadline) {
          ThreadInfo ti = mx.getThreadInfo(adder.threadId());
          blocked = ti != null && ti.getThreadState() == Thread.State.BLOCKED
              && ti.getLockOwnerId() == releaser.threadId();
          if (!blocked) LockSupport.parkNanos(1_000_000L); }
        ck(blocked, "adder never BLOCKED acquiring weak monitor from releaser"); go.countDown(); releaser.join(30000); adder.join(30000);
        ck(!releaser.isAlive() && !adder.isAlive(), "race threads stuck"); ck(err.get() == null, "releaser failed: " + err.get());
        ck(outcome.get() != null && outcome.get() == Abi.FAULT, "raced release must FAULT stale"); ck(((Weak) w).cFinalizerCount() == 0, "race attaches nothing"); }
      case "retention" -> {  // stamp after release holds no entry/carrier/graph
        Object carrier = StablePtrOps.make(new MVar());
        Addr fp = wrapper("vp", carrier);
        Field wf = NativeSegment.class.getDeclaredField("wrapperProvenance");
        wf.setAccessible(true); Object prov = wf.get(fp.owner);
        ck(prov != null, "owner stamp present"); MallocOps.freeHaskellFunPtr(fp);
        ck(wf.get(fp.owner) == prov, "stamp survives release as same lightweight token");
        for (Field pf : prov.getClass().getDeclaredFields()) {
          if (pf.isSynthetic()) continue;
          String tn = pf.getType().getName();           ck(!tn.contains("AdjustorEntry") && !tn.contains("StablePtr") && !tn.contains("Arena") && !tn.contains("Addr"), "stamp field heavy: " + pf);
          ck(pf.getType() == long.class || pf.getType() == String.class, "stamp field not lightweight: " + pf);
          pf.setAccessible(true); ck(pf.get(prov) != carrier, "stamp retains carrier"); } }
      default -> throw new AssertionError("no mode " + a[0]);
    }
    System.out.println("WEAK237-OK " + a[0]);
  }
}
"""
class Weak237TriadTest(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        if not RTS.is_file(): raise unittest.SkipTest(f"missing GHC_JVM_RTS_JAR artifact: {RTS}")
        cls.jdk = find_jdk_bin()
        if not (cls.jdk / "java").is_file() or not (cls.jdk / "javac").is_file(): raise unittest.SkipTest("no JDK (set JAVA_HOME)")
        tmp = tempfile.TemporaryDirectory(prefix="g37-weak237-"); cls.addClassCleanup(tmp.cleanup)
        cls.cwd = Path(tmp.name).resolve()
        shutil.copyfile(RTS, cls.cwd / "rts.jar")
        (cls.cwd / "Weak237Probe.java").write_text(PROBE_JAVA, encoding="utf-8")
        subprocess.run(sandboxed(cls.cwd, [str(cls.jdk / "javac"), "-d", ".", "-cp", "rts.jar", "Weak237Probe.java"]), cwd=cls.cwd, check=True, timeout=60, capture_output=True)
    def probe(self, mode, grant):
        flag = "-Dghcjvm.allowUserFfi=true" if grant else "-Dghcjvm.allowUserFfi=false"
        return subprocess.run(sandboxed(self.cwd, [str(self.jdk / "java"), flag, "-Xverify:all", "-Xmx256m",
                              "--enable-native-access=ALL-UNNAMED", "-XX:ActiveProcessorCount=2",
                              "-XX:-UsePerfData", "-cp", "rts.jar:.", "ghcjvm.rts.Weak237Probe", mode]),
                              cwd=self.cwd, timeout=120, capture_output=True)
    def assertOk(self, res, mode): self.assertEqual((res.returncode, res.stdout.strip()), (0, f"WEAK237-OK {mode}".encode()), res.stderr[:2000])
    def test_regression_stale_free_after_reuse_preserves_new_registration(self):
        self.assertOk(self.probe("reuse", True), "reuse")
    def test_positive_live_alias_keeps_signature_and_stale_status(self):
        self.assertOk(self.probe("alias", True), "alias")
    def test_negative_disabled_alias_refused(self):
        self.assertOk(self.probe("minus", False), "minus")
    def test_negative_blocked_race_proven_by_threadmxbean(self):
        self.assertOk(self.probe("race", True), "race")
    def test_negative_provenance_retains_no_callback_graph(self):
        self.assertOk(self.probe("retention", True), "retention")
if __name__ == "__main__":
    unittest.main()
