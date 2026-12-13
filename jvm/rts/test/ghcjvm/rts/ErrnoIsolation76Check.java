// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;
import java.lang.foreign.*;
import java.lang.foreign.Linker;
import java.lang.invoke.*;
import java.util.*;
import java.util.concurrent.atomic.*;
/**
 * Diagnostic for Linux9/Temurin25 {@code w10fb-threads-isolated: 1 mismatches;
 * first id=3 virtual=true leg=abs-1l i=3 pre=1153 dev=11 nat=11 result=7}:
 * successful {@code abs} on a virtual thread captured 11 (Linux EAGAIN) in
 * both cells instead of preserving the published pre-errno. Lanes, counted
 * exactly and failing on any mismatch: cold then warm hammer (exact original
 * lanes, per platform/virtual x getpid/abs-1l); direct native publish/read
 * control; own FFM {@code captureCallState("errno")} control. Cold vs warm
 * separates first-carrier/plan-cache state from steady state. Finite joined tasks only; no external writes.
 */
public final class ErrnoIsolation76Check {
  private ErrnoIsolation76Check() {}
  private static final List<String> FAILURES = new ArrayList<>();
  private static final MethodHandle LOC = initLoc();
  private static final AtomicReference<String> VT_RESULT = new AtomicReference<>();
  @SuppressWarnings("restricted")
  private static MethodHandle initLoc() {
    Linker link = Linker.nativeLinker();
    for (String sym : new String[] {"__error", "__errno_location"}) {
      try {
        Optional<MemorySegment> fn = link.defaultLookup().find(sym);
        if (fn.isPresent()) return link.downcallHandle(fn.get(), FunctionDescriptor.of(ValueLayout.ADDRESS));
      } catch (Throwable ignored) {}
    }
    return null;
  }
  private static void check(String name, boolean ok, String detail) {
    System.out.println((ok ? "ok " : "FAIL ") + name + (ok ? "" : ": " + detail));
    if (!ok) FAILURES.add(name);
  }
  public static int run() {
    FAILURES.clear();
    try { refusals(); hammer("cold"); controls(); hammer("warm"); }
    catch (Throwable t) { check("errnodiag76-ran", false, t.toString()); }
    return FAILURES.size();
  }
  public static void main(String[] args) {
    int n = run();
    if (n != 0) { System.out.println("failed: " + FAILURES); System.exit(1); }
  }
  private static void refusals() {
    DeviceErrno.set(1777);
    boolean nulls = MallocOps.resolveDowncallPlan(null, null) == null
        && MallocOps.resolveDowncallPlan(null, "->int32") == null
        && MallocOps.resolveDowncallPlan("abs", null) == null;
    boolean dyn = MallocOps.resolveDowncallPlan("<dynamic>", "->int32") == null;
    boolean malformed = MallocOps.resolveDowncallPlan("abs", "int32") == null
        && MallocOps.resolveDowncallPlan("abs", "int32->bogusrep") == null;
    check("errnodiag76-refuse-plans", nulls && dyn && malformed, "nulls=" + nulls + " dyn=" + dyn + " malformed=" + malformed);
    check("errnodiag76-refuse-keeps-errno", DeviceErrno.get() == 1777, "errno=" + DeviceErrno.get());
    DeviceErrno.set(0);
  }
  @SuppressWarnings("restricted")
  private static MemorySegment nativeCell() throws Throwable { return ((MemorySegment) LOC.invokeExact()).reinterpret(ValueLayout.JAVA_INT.byteSize()); }
  private static int directRead() throws Throwable { return nativeCell().get(ValueLayout.JAVA_INT_UNALIGNED, 0L); }
  private static void directPublish(int v) throws Throwable { nativeCell().set(ValueLayout.JAVA_INT_UNALIGNED, 0L, v); }
  private static String det(int id, boolean v, String leg, int i, int pre, int dev, int nat, Object res) {
    return "id=" + id + " virtual=" + v + " leg=" + leg + " i=" + i + " pre=" + pre + " dev=" + dev + " nat=" + nat + " result=" + res;
  }
  private static void record(AtomicInteger[] c, AtomicReference<String> f, boolean v, boolean abs, String d) {
    c[(v ? 2 : 0) + (abs ? 1 : 0)].incrementAndGet(); f.compareAndSet(null, d);
  }
  /** One phase; lanes: platform/getpid, platform/abs-1l, virtual/getpid, virtual/abs-1l. */
  private static void hammer(String phase) throws Exception {
    Object pidPlan = MallocOps.resolveDowncallPlan("getpid", "->int32");
    Object absPlan = MallocOps.resolveDowncallPlan("abs", "int32->int32");
    check("errnodiag76-" + phase + "-plans", pidPlan != null && absPlan != null, "a plan did not resolve");
    if (pidPlan == null || absPlan == null) return;
    AtomicInteger[] c = new AtomicInteger[4];
    for (int k = 0; k < 4; k++) c[k] = new AtomicInteger();
    AtomicReference<String> first = new AtomicReference<>();
    List<Thread> threads = new ArrayList<>();
    for (int t = 0; t < 8; t++) {
      final int id = t; final boolean virtual = (t % 2) == 1;
      Runnable work = () -> {
        int ci = -1, cp = 0; String leg = "startup";
        try {
          for (int i = 0; i < 150; i++) {
            if (virtual) { Thread.yield(); java.util.concurrent.locks.LockSupport.parkNanos(1_000L); }
            int pre = 1000 + id * 50 + (i % 50); ci = i; cp = pre; leg = "getpid";
            DeviceErrno.set(pre);
            Object pid = MallocOps.invokeForeignPlan(pidPlan, "getpid", "->int32", new Object[0]);
            int dev = DeviceErrno.get(), nat = directRead();
            if (!(pid instanceof Number) || ((Number) pid).longValue() <= 0 || dev != pre || nat != pre)
              record(c, first, virtual, false, det(id, virtual, leg, i, pre, dev, nat, pid));
            leg = "abs-1l"; DeviceErrno.set(pre);
            long av = MallocOps.invokeForeignPlan1L(absPlan, "abs", "int32->int32", -7L);
            dev = DeviceErrno.get(); nat = directRead();
            if (av != 7L || dev != pre || nat != pre)
              record(c, first, virtual, true, det(id, virtual, leg, i, pre, dev, nat, av));
          }
        } catch (Throwable th) {
          record(c, first, virtual, "abs-1l".equals(leg), det(id, virtual, leg, ci, cp, DeviceErrno.get(), -1, th));
        } finally { DeviceErrno.set(0); }
      };
      threads.add(virtual ? Thread.ofVirtual().unstarted(work) : Thread.ofPlatform().unstarted(work));
    }
    for (Thread th : threads) th.start();
    for (Thread th : threads) th.join(120_000L);
    boolean alive = false; for (Thread th : threads) alive |= th.isAlive(); int total = c[0].get() + c[1].get() + c[2].get() + c[3].get();
    System.out.println("counts errnodiag76-" + phase + " platform/getpid=" + c[0].get() + " platform/abs-1l=" + c[1].get()
        + " virtual/getpid=" + c[2].get() + " virtual/abs-1l=" + c[3].get());
    check("errnodiag76-" + phase + "-joined", !alive, "a worker did not finish");
    check("errnodiag76-" + phase + "-isolated", total == 0 && !alive, total + " mismatches; first: " + first.get());
    DeviceErrno.set(0);
  }
  /** Success controls: direct publish/read and own captureCallState handles, platform + virtual. */
  @SuppressWarnings("restricted")
  private static void controls() throws Exception {
    check("errnodiag76-direct-oracle", LOC != null, "no __errno_location handle");
    String d = directOnce(); check("errnodiag76-direct-platform", d == null, "" + d);
    runVirtualOnce("errnodiag76-direct-virtual", () -> VT_RESULT.set(directOnce()));
    Linker link = Linker.nativeLinker();
    Optional<MemorySegment> absFn = link.defaultLookup().find("abs");
    Optional<MemorySegment> pidFn = link.defaultLookup().find("getpid");
    check("errnodiag76-ffm-symbols", absFn.isPresent() && pidFn.isPresent(), "abs=" + absFn.isPresent() + " getpid=" + pidFn.isPresent());
    if (absFn.isEmpty() || pidFn.isEmpty()) return;
    VarHandle vh = Linker.Option.captureStateLayout().varHandle(MemoryLayout.PathElement.groupElement("errno"));
    MethodHandle mhAbs = link.downcallHandle(absFn.get(), FunctionDescriptor.of(ValueLayout.JAVA_INT, ValueLayout.JAVA_INT), Linker.Option.captureCallState("errno"));
    MethodHandle mhPid = link.downcallHandle(pidFn.get(), FunctionDescriptor.of(ValueLayout.JAVA_INT), Linker.Option.captureCallState("errno"));
    String f = ffmOnce(mhAbs, mhPid, vh); check("errnodiag76-ffm-platform", f == null, "" + f);
    runVirtualOnce("errnodiag76-ffm-virtual", () -> VT_RESULT.set(ffmOnce(mhAbs, mhPid, vh)));
    DeviceErrno.set(0);
  }
  private static void runVirtualOnce(String label, Runnable work) throws Exception {
    VT_RESULT.set("not-run");
    Thread vt = Thread.ofVirtual().unstarted(work); vt.start(); vt.join(30_000L);
    check(label, !vt.isAlive() && VT_RESULT.get() == null, "alive=" + vt.isAlive() + " detail=" + VT_RESULT.get());
  }
  private static String directOnce() {
    try {
      int pre = 1761; DeviceErrno.set(pre); directPublish(pre);
      int dev = DeviceErrno.get(), nat = directRead();
      return dev == pre && nat == pre ? null : det(0, Thread.currentThread().isVirtual(), "direct", 0, pre, dev, nat, null);
    } catch (Throwable t) { return "throwable=" + t; } finally { DeviceErrno.set(0); }
  }
  private static String ffmOnce(MethodHandle mhAbs, MethodHandle mhPid, VarHandle vh) {
    try (Arena arena = Arena.ofConfined()) {
      int pre = 1762; MemorySegment seg = arena.allocate(Linker.Option.captureStateLayout());
      DeviceErrno.set(pre); directPublish(pre);
      int rc = (int) mhAbs.invokeExact(seg, -7); int cap = (int) vh.get(seg, 0L);
      if (rc != 7 || cap != pre) return "abs pre=" + pre + " captured=" + cap + " result=" + rc;
      directPublish(pre); int pid = (int) mhPid.invokeExact(seg); cap = (int) vh.get(seg, 0L);
      return pid <= 0 || cap != pre ? "getpid pre=" + pre + " captured=" + cap + " result=" + pid : null;
    } catch (Throwable t) { return "throwable=" + t; } finally { DeviceErrno.set(0); }
  }
}
