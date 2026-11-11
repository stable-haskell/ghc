// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.lang.foreign.Arena;
import java.lang.foreign.FunctionDescriptor;
import java.lang.foreign.Linker;
import java.lang.foreign.MemorySegment;
import java.lang.foreign.ValueLayout;
import java.lang.invoke.MethodHandle;
import java.lang.invoke.MethodHandles;
import java.lang.invoke.MethodType;
import java.lang.reflect.Field;
import java.lang.reflect.Method;
import java.nio.charset.StandardCharsets;
import java.util.ArrayList;
import java.util.List;
import java.util.concurrent.ConcurrentHashMap;
import java.util.concurrent.atomic.AtomicReference;

/**
 * WT-W6 FFI/stdio/errno perf checks: lazy {@code cStdioMaybeDirty} tracking,
 * platform-thread errno-cell caching, and cached C-finalizer handles.
 *
 * <p>Run: {@code java --enable-native-access=ALL-UNNAMED -Xmx1g -Xverify:all
 * -cp <classes> ghcjvm.rts.Wave6FfiThreadPerfCheck}.
 */
@SuppressWarnings("restricted")
public final class Wave6FfiThreadPerfCheck {
  private Wave6FfiThreadPerfCheck() {}

  private static final List<String> FAILURES = new ArrayList<>();
  private static int passed;

  private static void check(String name, boolean ok, String detail) {
    System.out.println((ok ? "ok " : "FAIL ") + name + (ok ? "" : ": " + detail));
    if (ok) {
      passed++;
    } else {
      FAILURES.add(name);
    }
  }

  // ---------------------------------------------------------- reflection seams

  private static Field field(String name) throws Exception {
    Field f = MallocOps.class.getDeclaredField(name);
    f.setAccessible(true);
    return f;
  }

  private static boolean getDirty() throws Exception {
    return field("cStdioMaybeDirty").getBoolean(null);
  }

  private static void setDirty(boolean v) throws Exception {
    field("cStdioMaybeDirty").setBoolean(null, v);
  }

  private static long getFlushCalls() throws Exception {
    return field("cStdioFlushCalls").getLong(null);
  }

  private static boolean hasFflush() throws Exception {
    return field("MH_FFLUSH").get(null) != null;
  }

  private static boolean hasErrnoHandle() throws Exception {
    return field("ERRNO_LOCATION_HANDLE").get(null) != null;
  }

  @SuppressWarnings("unchecked")
  private static ThreadLocal<MemorySegment> errnoTl() throws Exception {
    return (ThreadLocal<MemorySegment>) field("PLATFORM_ERRNO_CELL").get(null);
  }

  private static MemorySegment errnoCellReflect() throws Exception {
    Method m = MallocOps.class.getDeclaredMethod("errnoCell");
    m.setAccessible(true);
    try {
      return (MemorySegment) m.invoke(null);
    } catch (java.lang.reflect.InvocationTargetException e) {
      Throwable c = e.getCause();
      if (c instanceof RuntimeException re) {
        throw re;
      }
      throw new IllegalStateException(c);
    }
  }

  private static int getNativeErrnoReflect() throws Exception {
    Method m = MallocOps.class.getDeclaredMethod("getNativeErrno");
    m.setAccessible(true);
    try {
      return (int) m.invoke(null);
    } catch (java.lang.reflect.InvocationTargetException e) {
      throw new IllegalStateException(e.getCause());
    }
  }

  private static void setNativeErrnoReflect(int v) throws Exception {
    Method m = MallocOps.class.getDeclaredMethod("setNativeErrno", int.class);
    m.setAccessible(true);
    try {
      m.invoke(null, v);
    } catch (java.lang.reflect.InvocationTargetException e) {
      throw new IllegalStateException(e.getCause());
    }
  }

  @SuppressWarnings("unchecked")
  private static ConcurrentHashMap<Long, MethodHandle> cfinMap(String name) throws Exception {
    return (ConcurrentHashMap<Long, MethodHandle>) field(name).get(null);
  }

  private static void drainDirty() {
    MallocOps.flushCStdioIfNeeded();
  }

  // ---------------------------------------------------------- + dirty flag

  private static void lazyDirtyFlag() throws Exception {
    // Start clean.
    drainDirty();
    setDirty(false);
    long base = getFlushCalls();

    Object plan1 = MallocOps.resolveDowncallPlan("abs", "int32->int32");
    check("w6-dirty-has1L", plan1 != null && MallocOps.hasUnboxed1L(plan1),
        "abs plan missing 1L; plan=" + plan1);
    for (int i = 0; i < 200; i++) {
      long r = MallocOps.invokeForeignPlan1L(plan1, "abs", "int32->int32", -7L);
      if (r != 7L) {
        check("w6-dirty-1L-value", false, "got " + r);
        return;
      }
    }
    check("w6-dirty-1L-marks", getDirty(), "1L did not mark dirty");
    check("w6-dirty-1L-noflush", getFlushCalls() == base,
        "1L flushed per call: " + base + " -> " + getFlushCalls());
    drainDirty();
    check("w6-dirty-1L-clears", !getDirty(), "flushIfNeeded did not clear");
    long after1 = getFlushCalls();
    check("w6-dirty-1L-flushes",
        !hasFflush() || after1 == base + 1, "expected one flush, got " + (after1 - base));

    Object plan2 = MallocOps.resolveDowncallPlan("ftruncate", "int32,int64->int32");
    if (plan2 == null || !MallocOps.hasUnboxed2L(plan2)) {
      plan2 = MallocOps.resolveDowncallPlan("dup2", "int32,int32->int32");
    }
    check("w6-dirty-has2L", plan2 != null && MallocOps.hasUnboxed2L(plan2),
        "no 2L plan (ftruncate/dup2)");
    if (plan2 != null && MallocOps.hasUnboxed2L(plan2)) {
      setDirty(false);
      base = getFlushCalls();
      String sym = "ftruncate";
      // dup2 fallback: detect by re-resolving.
      if (MallocOps.resolveDowncallPlan("ftruncate", "int32,int64->int32") == null
          || !MallocOps.hasUnboxed2L(
              MallocOps.resolveDowncallPlan("ftruncate", "int32,int64->int32"))) {
        sym = "dup2";
      }
      String sig = "dup2".equals(sym) ? "int32,int32->int32" : "int32,int64->int32";
      for (int i = 0; i < 200; i++) {
        MallocOps.invokeForeignPlan2L(plan2, sym, sig, -1L, 0L);
      }
      check("w6-dirty-2L-marks", getDirty(), "2L did not mark dirty");
      check("w6-dirty-2L-noflush", getFlushCalls() == base,
          "2L flushed per call: " + base + " -> " + getFlushCalls());
      drainDirty();
      check("w6-dirty-2L-clears", !getDirty(), "flushIfNeeded did not clear after 2L");
    }

    // Boxed executePlan path via invokeForeign (abs) and via plan.
    setDirty(false);
    base = getFlushCalls();
    for (int i = 0; i < 100; i++) {
      Object r = MallocOps.invokeForeign("abs", "int32->int32", new Object[] {-11L});
      if (!(r instanceof Number n) || n.longValue() != 11L) {
        check("w6-dirty-boxed-value", false, "got " + r);
        return;
      }
    }
    check("w6-dirty-boxed-marks", getDirty(), "executePlan did not mark dirty");
    check("w6-dirty-boxed-noflush", getFlushCalls() == base,
        "executePlan flushed per call: " + base + " -> " + getFlushCalls());
    drainDirty();
    check("w6-dirty-boxed-clears", !getDirty(), "flushIfNeeded did not clear after boxed");

    // fflush downcall itself clears instead of setting.
    setDirty(true);
    try {
      MallocOps.invokeForeign("fflush", "addr->int32", new Object[] {Addr.nullAddr()});
    } catch (Throwable t) {
      check("w6-dirty-fflush-call", false, "fflush threw: " + t);
      return;
    }
    check("w6-dirty-fflush-clears", !getDirty(), "fflush downcall left dirty set");
    drainDirty();
    setDirty(false);
  }

  // ---------------------------------------------------------- + interleaved order

  private static void putcharQ() {
    MallocOps.invokeForeign("putchar", "int32->int32", new Object[] {(long) 'Q'});
  }

  private static void interleavedOrdering() throws Exception {
    // putchar (no newline) then DeviceWrite.write(fd 2): flush precedes.
    drainDirty();
    setDirty(false);
    putcharQ();
    check("w6-order-putchar-dirty", getDirty(), "putchar did not mark dirty");
    long base = getFlushCalls();
    byte[] devLine = "ok w6-device-raw\n".getBytes(StandardCharsets.UTF_8);
    DeviceWrite.write(1L, Addr.staticBytes(devLine), devLine.length);
    check("w6-order-device-drains", !getDirty(), "DeviceWrite did not drain C stdio");
    check("w6-order-device-flushes",
        !hasFflush() || getFlushCalls() == base + 1,
        "DeviceWrite did not flush: " + base + " -> " + getFlushCalls());

    // FdWrite.write(fd 1): raw bytes are an ok line so stdout stays parseable.
    putcharQ();
    check("w6-order-putchar2-dirty", getDirty(), "second putchar did not mark dirty");
    base = getFlushCalls();
    byte[] line = "ok w6-fdwrite-raw\n".getBytes(StandardCharsets.UTF_8);
    FdWrite.write(1L, Addr.staticBytes(line), line.length);
    check("w6-order-fdwrite-drains", !getDirty(), "FdWrite did not drain C stdio");
    check("w6-order-fdwrite-flushes",
        !hasFflush() || getFlushCalls() == base + 1,
        "FdWrite did not flush: " + base + " -> " + getFlushCalls());

    // Main.flushLauncherOutput drains.
    putcharQ();
    check("w6-order-putchar3-dirty", getDirty(), "third putchar did not mark dirty");
    base = getFlushCalls();
    Main.flushLauncherOutput();
    check("w6-order-launcher-drains", !getDirty(), "launcher flush did not drain C stdio");
    check("w6-order-launcher-flushes",
        !hasFflush() || getFlushCalls() == base + 1,
        "launcher flush did not flush: " + base + " -> " + getFlushCalls());

    // ErrorBelchOps drains before belch bytes (stderr, no stdout pollution).
    putcharQ();
    base = getFlushCalls();
    Addr fmt = Addr.staticBytes(new byte[] {'%', 's', 0});
    Addr msg = Addr.staticBytes("w6-belch\n\0".getBytes(StandardCharsets.UTF_8));
    ErrorBelchOps.errorBelch2(null, fmt, msg);
    check("w6-order-belch-drains", !getDirty(), "ErrorBelchOps did not drain C stdio");
    check("w6-order-belch-flushes",
        !hasFflush() || getFlushCalls() >= base + 1,
        "belch path did not flush: " + base + " -> " + getFlushCalls());

    // PosixFdOps.write (fd 2) drains when the native profile binds.
    try {
      PosixFdOps.selectNativeProfile();
    } catch (Throwable t) {
      check("w6-order-posix-skip", true, "no native profile, skipped");
      drainDirty();
      setDirty(false);
      return;
    }
    putcharQ();
    check("w6-order-putchar4-dirty", getDirty(), "putchar before posix write not dirty");
    base = getFlushCalls();
    byte[] posixLine = "ok w6-posix-raw\n".getBytes(StandardCharsets.UTF_8);
    NativeSegment seg = new NativeSegment(posixLine.length);
    for (int i = 0; i < posixLine.length; i++) {
      seg.setByte(i, posixLine[i]);
    }
    Addr buf = Addr.nativeAddr(seg, 0);
    try {
      PosixFdOps.write(1L, buf, posixLine.length);
    } catch (Throwable t) {
      check("w6-order-posix-write", false, "posix write threw: " + t);
      return;
    }
    check("w6-order-posix-drains", !getDirty(), "PosixFdOps.write did not drain C stdio");
    check("w6-order-posix-flushes",
        !hasFflush() || getFlushCalls() == base + 1,
        "posix write did not flush: " + base + " -> " + getFlushCalls());
    drainDirty();
    setDirty(false);
  }

  // ---------------------------------------------------------- + errno cache

  private static void errnoPlatformCache() throws Exception {
    if (!hasErrnoHandle()) {
      check("w6-errno-skip", true, "no errno handle, skipped");
      return;
    }
    ThreadLocal<MemorySegment> tl = errnoTl();
    tl.remove();
    check("w6-errno-cold", tl.get() == null, "expected empty cache");

    setNativeErrnoReflect(22);
    MemorySegment c1 = tl.get();
    check("w6-errno-caches", c1 != null, "platform thread did not cache errno cell");
    MemorySegment c2 = errnoCellReflect();
    check("w6-errno-stable", c1 == c2 || (c1 != null && c1.address() == c2.address()),
        "errnoCell not stable across calls");
    check("w6-errno-roundtrip", getNativeErrnoReflect() == 22,
        "got " + getNativeErrnoReflect());

    int[] vals = {22, 2, 34, 0};
    for (int v : vals) {
      DeviceErrno.set(v);
      setNativeErrnoReflect(v);
      int back = getNativeErrnoReflect();
      check("w6-errno-rt-" + v, back == v, "got " + back);
      check("w6-errno-dev-" + v, DeviceErrno.get() == v, "device got " + DeviceErrno.get());
    }
    MemorySegment c3 = errnoCellReflect();
    check("w6-errno-still-cached", tl.get() == c3 || tl.get().address() == c3.address(),
        "cache changed mid-test");
  }

  private static void errnoVirtualNoCache() throws Exception {
    if (!hasErrnoHandle()) {
      check("w6-errno-virt-skip", true, "no errno handle, skipped");
      return;
    }
    AtomicReference<String> failure = new AtomicReference<>();
    Thread vt = Thread.ofPlatform().unstarted(() -> {});
    boolean virtualSupported;
    try {
      Thread.ofVirtual().unstarted(() -> {});
      virtualSupported = true;
    } catch (Throwable t) {
      virtualSupported = false;
    }
    if (!virtualSupported) {
      check("w6-errno-virt-skip2", true, "no virtual threads, skipped");
      return;
    }
    Thread t = Thread.ofVirtual().unstarted(() -> {
      try {
        ThreadLocal<MemorySegment> tl = errnoTl();
        tl.remove();
        setNativeErrnoReflect(5);
        int back = getNativeErrnoReflect();
        if (back != 5) {
          failure.set("roundtrip got " + back);
          return;
        }
        setNativeErrnoReflect(0);
        if (getNativeErrnoReflect() != 0) {
          failure.set("zero roundtrip failed");
          return;
        }
        if (tl.get() != null) {
          failure.set("virtual thread cached in PLATFORM_ERRNO_CELL");
        }
      } catch (Throwable e) {
        failure.set("threw: " + e);
      }
    });
    t.start();
    t.join(10000);
    check("w6-errno-virt-joins", !t.isAlive(), "virtual thread hung");
    if (t.isAlive()) {
      t.interrupt();
      return;
    }
    check("w6-errno-virt-roundtrip", failure.get() == null,
        failure.get() == null ? "" : failure.get());
  }

  // ---------------------------------------------------------- + finalizer cache

  private static volatile int finCount1;
  private static volatile int finCount2;

  public static void finNoop1(MemorySegment p) {
    finCount1++;
  }

  public static void finNoop2(MemorySegment a, MemorySegment b) {
    finCount2++;
  }

  private static Addr stubFor(String name, FunctionDescriptor desc, MethodType type)
      throws Exception {
    MethodHandle mh = MethodHandles.lookup().findStatic(
        Wave6FfiThreadPerfCheck.class, name, type);
    MemorySegment stub =
        Linker.nativeLinker().upcallStub(mh, desc, Arena.global());
    return NativeSegment.borrowExternal(stub.reinterpret(Long.MAX_VALUE)).addr(0);
  }

  private static void finalizerCache() throws Exception {
    cfinMap("CFINALIZER_MH_1").clear();
    cfinMap("CFINALIZER_MH_2").clear();
    Addr dummy = Addr.nullAddr();

    Addr fp1 = stubFor("finNoop1",
        FunctionDescriptor.ofVoid(ValueLayout.ADDRESS),
        MethodType.methodType(void.class, MemorySegment.class));
    finCount1 = 0;
    MallocOps.invokeCFinalizer(fp1, dummy, 0L, dummy);
    check("w6-fin-1-runs", finCount1 == 1, "got " + finCount1);
    MethodHandle h1a = cfinMap("CFINALIZER_MH_1").values().iterator().next();
    check("w6-fin-1-cached", cfinMap("CFINALIZER_MH_1").size() == 1,
        "size=" + cfinMap("CFINALIZER_MH_1").size());
    for (int i = 0; i < 1000; i++) {
      MallocOps.invokeCFinalizer(fp1, dummy, 0L, dummy);
    }
    check("w6-fin-1-reused", finCount1 == 1001, "got " + finCount1);
    check("w6-fin-1-one-entry", cfinMap("CFINALIZER_MH_1").size() == 1,
        "size=" + cfinMap("CFINALIZER_MH_1").size());
    MethodHandle h1b = cfinMap("CFINALIZER_MH_1").values().iterator().next();
    check("w6-fin-1-same-handle", h1a == h1b, "handle not reused");

    Addr fp2 = stubFor("finNoop2",
        FunctionDescriptor.ofVoid(ValueLayout.ADDRESS, ValueLayout.ADDRESS),
        MethodType.methodType(void.class, MemorySegment.class, MemorySegment.class));
    finCount2 = 0;
    MallocOps.invokeCFinalizer(fp2, dummy, 1L, dummy);
    check("w6-fin-2-runs", finCount2 == 1, "got " + finCount2);
    check("w6-fin-2-cached", cfinMap("CFINALIZER_MH_2").size() == 1,
        "size=" + cfinMap("CFINALIZER_MH_2").size());
    MethodHandle h2a = cfinMap("CFINALIZER_MH_2").values().iterator().next();
    for (int i = 0; i < 1000; i++) {
      MallocOps.invokeCFinalizer(fp2, dummy, 1L, dummy);
    }
    check("w6-fin-2-reused", finCount2 == 1001, "got " + finCount2);
    MethodHandle h2b = cfinMap("CFINALIZER_MH_2").values().iterator().next();
    check("w6-fin-2-same-handle", h2a == h2b, "handle not reused");
  }

  // ---------------------------------------------------------- - edge cases

  private static void finalizerNull() {
    try {
      MallocOps.invokeCFinalizer(null, Addr.nullAddr(), 0L, Addr.nullAddr());
      MallocOps.invokeCFinalizer(Addr.nullAddr(), Addr.nullAddr(), 0L, Addr.nullAddr());
      MallocOps.invokeCFinalizer(Addr.nullAddr(), Addr.nullAddr(), 1L, Addr.nullAddr());
      MallocOps.invokeCFinalizer(Addr.pure(0L), Addr.nullAddr(), 0L, Addr.nullAddr());
    } catch (Throwable t) {
      check("w6-fin-null", false, "threw: " + t);
      return;
    }
    check("w6-fin-null", true, "");
  }

  private static void errnoPreservation() {
    try {
      PosixFdOps.selectNativeProfile();
    } catch (Throwable t) {
      check("w6-errno-preserve-skip", true, "no native profile, skipped");
      return;
    }
    DeviceErrno.set(0);
    int rc = PosixFdOps.close(-1L);
    check("w6-errno-close-rc", rc == -1, "got " + rc);
    check("w6-errno-close-ebadf", DeviceErrno.get() == DeviceErrno.EBADF,
        "got " + DeviceErrno.get());
  }

  // ---------------------------------------------------------- main

  public static int run() {
    FAILURES.clear();
    passed = 0;
    try {
      lazyDirtyFlag();
    } catch (Throwable t) {
      check("w6-dirty-ran", false, t.toString());
    }
    try {
      interleavedOrdering();
    } catch (Throwable t) {
      check("w6-order-ran", false, t.toString());
    }
    try {
      errnoPlatformCache();
    } catch (Throwable t) {
      check("w6-errno-ran", false, t.toString());
    }
    try {
      errnoVirtualNoCache();
    } catch (Throwable t) {
      check("w6-errno-virt-ran", false, t.toString());
    }
    try {
      finalizerCache();
    } catch (Throwable t) {
      check("w6-fin-ran", false, t.toString());
    }
    try {
      finalizerNull();
    } catch (Throwable t) {
      check("w6-fin-null-ran", false, t.toString());
    }
    try {
      errnoPreservation();
    } catch (Throwable t) {
      check("w6-errno-preserve-ran", false, t.toString());
    }
    drainDirty();
    return FAILURES.size();
  }

  public static void main(String[] args) {
    int n = run();
    System.out.println("wave6ffithreadperf-checks " + passed);
    if (n != 0) {
      System.out.println("failed: " + FAILURES);
      System.exit(1);
    }
  }
}
