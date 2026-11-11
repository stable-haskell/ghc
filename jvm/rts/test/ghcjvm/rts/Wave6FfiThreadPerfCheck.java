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
 * WT-W6 FFI/stdio/errno perf checks: lazy C-stdio dirty-sequence tracking,
 * platform-thread errno-cell caching, cached C-finalizer handles, and the
 * five {@code gpt-6-astra} P2 regression proofs (flush serialization,
 * {@code fflush(stream)} ordering, fd-ordering foreign calls, launcher/belch
 * ordering, callback entry/exit), plus the {@code <dynamic>} fd-ordering and
 * upcall-exit edges.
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

  private static boolean getDirty() {
    return MallocOps.isCStdioDirty();
  }

  private static void setDirty(boolean v) {
    if (v) {
      MallocOps.markCStdioDirty();
    } else {
      MallocOps.flushCStdioIfNeeded();
    }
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
      // P2-3: the 2L vehicle (ftruncate/dup2) is an fd-ordering symbol, so
      // it drains the previous call's post-mark before executing: the first
      // call after a clean state performs no flush, each of the remaining
      // 199 calls flushes exactly once.
      check("w6-dirty-2L-fd-preflush", !hasFflush() || getFlushCalls() == base + 199,
          "2L fd-ordering pre-flushes: " + base + " -> " + getFlushCalls());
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

    // P2-2: an fflush downcall MARKS dirty instead of clearing: only
    // flushCStdioIfNeeded (fflush(NULL)) advances the flushed sequence.
    setDirty(true);
    drainDirty();
    try {
      MallocOps.invokeForeign("fflush", "addr->int32", new Object[] {Addr.nullAddr()});
    } catch (Throwable t) {
      check("w6-dirty-fflush-call", false, "fflush threw: " + t);
      return;
    }
    check("w6-dirty-fflush-marks", getDirty(), "fflush downcall left clean (P2-2)");
    drainDirty();
    check("w6-dirty-fflush-drains", !getDirty(), "flushIfNeeded did not clear after fflush");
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

  /** P2-5: a C finalizer that mutates errno (both cells) when it runs. */
  public static void finMutateErrno(MemorySegment p) {
    finCount1++;
    DeviceErrno.set(99);
    try {
      setNativeErrnoReflect(99);
    } catch (Throwable ignored) {
    }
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

  // ---------------------------------------------------------- P2 pipe helpers

  private static void putcharA() {
    MallocOps.invokeForeign("putchar", "int32->int32", new Object[] {(long) 'A'});
  }

  private static Addr nativeByte(byte b) {
    NativeSegment seg = new NativeSegment(1);
    seg.setByte(0, b);
    return Addr.nativeAddr(seg, 0);
  }

  private static int[] openPipe() {
    NativeSegment seg = new NativeSegment(8);
    Object rc =
        MallocOps.invokeForeign("pipe", "addr->int32", new Object[] {Addr.nativeAddr(seg, 0)});
    if (!(rc instanceof Number n) || n.longValue() != 0L) {
      throw new IllegalStateException("pipe failed: " + rc);
    }
    return new int[] {seg.getInt(0), seg.getInt(4)};
  }

  private static byte[] readAllFrom(int fd) {
    java.io.ByteArrayOutputStream out = new java.io.ByteArrayOutputStream();
    NativeSegment buf = new NativeSegment(256);
    Addr addr = Addr.nativeAddr(buf, 0);
    for (int guard = 0; guard < 1024; guard++) {
      long n = PosixFdOps.read(fd, addr, 256);
      if (n <= 0) {
        break;
      }
      for (int i = 0; i < n; i++) {
        out.write(buf.getByte(i));
      }
      if (n < 256) {
        break;
      }
    }
    return out.toByteArray();
  }

  // ---------------------------------------------------------- P2-1 flush serialization

  private static void p2FlushSerialization() throws Exception {
    // + : concurrent mark+flush from many threads ends clean, never stuck.
    drainDirty();
    int threads = 8;
    int iters = 200;
    long base = getFlushCalls();
    Thread[] ts = new Thread[threads];
    for (int i = 0; i < threads; i++) {
      ts[i] =
          Thread.ofPlatform()
              .unstarted(
                  () -> {
                    for (int k = 0; k < iters; k++) {
                      MallocOps.markCStdioDirty();
                      MallocOps.flushCStdioIfNeeded();
                    }
                  });
    }
    for (Thread t : ts) {
      t.start();
    }
    for (Thread t : ts) {
      t.join(30000);
    }
    boolean allDone = true;
    for (Thread t : ts) {
      allDone &= !t.isAlive();
    }
    check("p2-1-hammer-joins", allDone, "worker hung");
    drainDirty();
    check("p2-1-hammer-clean", !getDirty(), "dirty after hammer + drain");
    check("p2-1-hammer-flushed", !hasFflush() || getFlushCalls() > base,
        "no flush executed: " + base + " -> " + getFlushCalls());

    // + : a second flusher waits for an in-progress flush (lock held).
    java.lang.reflect.Field lockF = MallocOps.class.getDeclaredField("CSTDIO_FLUSH_LOCK");
    lockF.setAccessible(true);
    Object lock = lockF.get(null);
    MallocOps.markCStdioDirty();
    AtomicReference<String> workerErr = new AtomicReference<>();
    Thread worker =
        Thread.ofPlatform()
            .unstarted(
                () -> {
                  try {
                    MallocOps.flushCStdioIfNeeded();
                  } catch (Throwable t) {
                    workerErr.set(String.valueOf(t));
                  }
                });
    synchronized (lock) {
      worker.start();
      worker.join(500);
      check("p2-1-flush-waits", worker.isAlive(), "flusher did not wait for the lock");
    }
    worker.join(10000);
    check("p2-1-flush-proceeds", !worker.isAlive(), "flusher hung after unlock");
    check("p2-1-flush-worker-ok", workerErr.get() == null,
        workerErr.get() == null ? "" : workerErr.get());
    check("p2-1-flush-drained", !getDirty(), "dirty after serialized flush");

    // - : a clean flush is a no-op (no extra fflush).
    long b2 = getFlushCalls();
    MallocOps.flushCStdioIfNeeded();
    check("p2-1-clean-noop", !hasFflush() || getFlushCalls() == b2,
        "clean flush executed: " + b2 + " -> " + getFlushCalls());
    drainDirty();
  }

  // ---------------------------------------------------------- P2-2 fflush(stream) ordering

  private static java.util.Optional<Long> stderrFilePtr() {
    for (String sym : new String[] {"stderr", "__stderrp"}) {
      try {
        java.util.Optional<MemorySegment> opt = MallocOps.findSymbolOpt(sym);
        if (opt.isEmpty()) {
          continue;
        }
        long global = opt.get().reinterpret(8).get(ValueLayout.JAVA_LONG, 0);
        if (global != 0L) {
          return java.util.Optional.of(global);
        }
      } catch (Throwable ignored) {
      }
    }
    return java.util.Optional.empty();
  }

  private static void p2FflushStreamOrdering() throws Exception {
    try {
      PosixFdOps.selectNativeProfile();
    } catch (Throwable t) {
      check("p2-2-skip", true, "no native profile, skipped");
      return;
    }
    java.util.Optional<Long> errPtr = stderrFilePtr();
    if (errPtr.isEmpty()) {
      check("p2-2-skip-nostderr", true, "no stderr symbol, skipped");
      return;
    }
    // + : downcall classification stays conservative.
    check("p2-2-fflush-not-fd", !isFdOrdering("fflush"), "fflush classified as fd-ordering");
    check("p2-2-printf-not-fd", !isFdOrdering("printf"), "printf classified as fd-ordering");

    // Regression: putchar('A') then fflush(stderr) then a direct fd write of
    // 'B' must capture "AB" — fflush(stderr) must NOT clear stdout's dirt.
    int[] pw = openPipe();
    int r = pw[0];
    int w = pw[1];
    int saved = -1;
    String detail;
    boolean ok;
    try {
      saved = PosixFdOps.dup(1);
      PosixFdOps.dup2(w, 1);
      PosixFdOps.close(w);
      w = -1;
      drainDirty();
      putcharA();
      boolean dirtyAfterPutchar = getDirty();
      Object fr =
          MallocOps.invokeForeign(
              "fflush", "addr->int32", new Object[] {Addr.pure(errPtr.get())});
      boolean dirtyAfterFflushErr = getDirty();
      long frc = fr instanceof Number n ? n.longValue() : -99L;
      DeviceWrite.write(1L, Addr.staticBytes(new byte[] {'B'}), 1);
      MallocOps.flushCStdioIfNeeded();
      PosixFdOps.close(1);
      byte[] got = readAllFrom(r);
      PosixFdOps.dup2(saved, 1);
      PosixFdOps.close(saved);
      saved = -1;
      PosixFdOps.close(r);
      r = -1;
      ok =
          dirtyAfterPutchar
              && dirtyAfterFflushErr
              && frc == 0L
              && java.util.Arrays.equals(got, new byte[] {'A', 'B'});
      detail =
          "dirtyAfterPutchar="
              + dirtyAfterPutchar
              + " dirtyAfterFflushErr="
              + dirtyAfterFflushErr
              + " fflushRc="
              + frc
              + " bytes="
              + new String(got, StandardCharsets.UTF_8);
    } finally {
      try {
        if (w >= 0) {
          PosixFdOps.close(w);
        }
      } catch (Throwable ignored) {
      }
      try {
        if (r >= 0) {
          PosixFdOps.close(r);
        }
      } catch (Throwable ignored) {
      }
      if (saved >= 0) {
        try {
          PosixFdOps.dup2(saved, 1);
        } catch (Throwable ignored) {
        }
        try {
          PosixFdOps.close(saved);
        } catch (Throwable ignored) {
        }
      }
      drainDirty();
    }
    check("p2-2-fflush-stderr-keeps-order", ok, detail);
  }

  private static boolean isFdOrdering(String sym) throws Exception {
    java.lang.reflect.Method m =
        MallocOps.class.getDeclaredMethod("isFdOrderingSymbol", String.class);
    m.setAccessible(true);
    try {
      return (boolean) m.invoke(null, sym);
    } catch (java.lang.reflect.InvocationTargetException e) {
      Throwable c = e.getCause();
      if (c instanceof RuntimeException re) {
        throw re;
      }
      throw new IllegalStateException(c);
    }
  }

  // ---------------------------------------------------------- P2-3 fd-ordering foreign calls

  /**
   * P2-5 edge: a Haskell callback whose evaluation performs
   * {@code putchar('A')} via FFI, then answers a value. Drives the
   * {@code evalUpcallClosure}/{@code handleUpcall} normal-return path with
   * genuine in-callback C-stdio dirt.
   */
  private static final class PutcharThunk extends Code {
    private final Con value;
    private final Info self;

    PutcharThunk(Con value) {
      this.value = value;
      this.self = Info.thunk(this, 0, "p2-5-putchar-callback");
    }

    Info entry() {
      return self;
    }

    @Override
    public int run(int label, Fiber f) {
      putcharA();
      f.r[0] = value;
      return Abi.RETURN;
    }

    @Override
    public Info info(int label) {
      return self;
    }
  }

  private static Object callEvalUpcallClosure(Object closure, Object[] boxedArgs)
      throws Exception {
    Method m = MallocOps.class.getDeclaredMethod(
        "evalUpcallClosure", Object.class, Object[].class);
    m.setAccessible(true);
    try {
      return m.invoke(null, closure, (Object) boxedArgs);
    } catch (java.lang.reflect.InvocationTargetException e) {
      Throwable c = e.getCause();
      if (c instanceof RuntimeException re) {
        throw re;
      }
      throw new IllegalStateException(c);
    }
  }

  private static Object callHandleUpcall(
      Object closure, boolean isStablePtr, String typeDesc, Object[] rawArgs)
      throws Exception {
    Method m = MallocOps.class.getDeclaredMethod(
        "handleUpcall", Object.class, boolean.class, String.class, Object[].class);
    m.setAccessible(true);
    try {
      return m.invoke(null, closure, isStablePtr, typeDesc, (Object) rawArgs);
    } catch (java.lang.reflect.InvocationTargetException e) {
      Throwable c = e.getCause();
      if (c instanceof RuntimeException re) {
        throw re;
      }
      throw new IllegalStateException(c);
    }
  }

  /**
   * Raw C-side {@code write(fd, buf, len)} with no RTS pre-drain: models
   * native C calling {@code write} after a callback returns.
   */
  private static long rawWriteFd(int fd, MemorySegment buf, long len) {
    try {
      Linker linker = Linker.nativeLinker();
      MemorySegment sym = linker.defaultLookup().find("write")
          .orElseThrow(() -> new IllegalStateException("no write symbol"));
      MethodHandle mh = linker.downcallHandle(sym,
          FunctionDescriptor.of(ValueLayout.JAVA_LONG,
              ValueLayout.JAVA_INT, ValueLayout.ADDRESS, ValueLayout.JAVA_LONG));
      return (long) mh.invokeExact(fd, buf, len);
    } catch (Throwable t) {
      throw new IllegalStateException("raw write failed: " + t, t);
    }
  }

  private static void p2FdOrderingSymbols() throws Exception {
    // + : every listed fd operation orders (raw, _-prefixed, CAPI-mangled,
    // __hscore_-wrapped spellings).
    String[] yes = {
      "write", "read", "close", "lseek", "dup", "dup2", "ftruncate", "fsync", "_exit", "exit",
      "_write", "__hscore_ftruncate",
      "ghczuwrapperZC22headerZCread", "someZCprefixZCdup2", "someZCprefixZCfsync",
    };
    for (String s : yes) {
      check("p2-3-fd-yes-" + s.replaceAll("[^A-Za-z0-9]", "_"), isFdOrdering(s),
          s + " not classified as fd-ordering");
    }
    // - : stdio/allocator/user symbols never order.
    String[] no = {"abs", "putchar", "fflush", "printf", "malloc", "free", "open", "", "readx"};
    for (String s : no) {
      check("p2-3-fd-no-" + (s.isEmpty() ? "empty" : s), !isFdOrdering(s),
          s + " wrongly classified as fd-ordering");
    }
    check("p2-3-fd-no-null", !isFdOrdering(null), "null classified as fd-ordering");
  }

  private static void p2FdOrderingWriteBytes() throws Exception {
    try {
      PosixFdOps.selectNativeProfile();
    } catch (Throwable t) {
      check("p2-3-write-skip", true, "no native profile, skipped");
      return;
    }
    // Regression: putchar('A') then a generic invokeForeign("write",...)
    // of 'B' must capture "AB": the foreign write drains C stdio first.
    int[] pw = openPipe();
    int r = pw[0];
    int w = pw[1];
    int saved = -1;
    String detail;
    boolean ok;
    try {
      saved = PosixFdOps.dup(1);
      PosixFdOps.dup2(w, 1);
      PosixFdOps.close(w);
      w = -1;
      drainDirty();
      putcharA();
      Object res =
          MallocOps.invokeForeign(
              "write", "int32,addr,int64->int64", new Object[] {1L, nativeByte((byte) 'B'), 1L});
      long rc = res instanceof Number n ? n.longValue() : -99L;
      MallocOps.flushCStdioIfNeeded();
      PosixFdOps.close(1);
      byte[] got = readAllFrom(r);
      PosixFdOps.dup2(saved, 1);
      PosixFdOps.close(saved);
      saved = -1;
      PosixFdOps.close(r);
      r = -1;
      ok = rc == 1L && java.util.Arrays.equals(got, new byte[] {'A', 'B'});
      detail = "writeRc=" + rc + " bytes=" + new String(got, StandardCharsets.UTF_8);
    } finally {
      try {
        if (w >= 0) {
          PosixFdOps.close(w);
        }
      } catch (Throwable ignored) {
      }
      try {
        if (r >= 0) {
          PosixFdOps.close(r);
        }
      } catch (Throwable ignored) {
      }
      if (saved >= 0) {
        try {
          PosixFdOps.dup2(saved, 1);
        } catch (Throwable ignored) {
        }
        try {
          PosixFdOps.close(saved);
        } catch (Throwable ignored) {
        }
      }
      drainDirty();
    }
    check("p2-3-foreign-write-keeps-order", ok, detail);
  }

  private static void p2FdOrderingPlanFlush() throws Exception {
    // Regression: the unboxed 1L/2L paths flush fd-ordering calls BEFORE
    // executing (observable via the flush count: the downcall's own
    // post-mark re-dirties, so dirt alone cannot show the pre-flush).
    Object plan2 = MallocOps.resolveDowncallPlan("dup2", "int32,int32->int32");
    if (plan2 == null || !MallocOps.hasUnboxed2L(plan2)) {
      check("p2-3-2L-skip", true, "no 2L dup2 plan, skipped");
      return;
    }
    int[] pw = openPipe();
    int r = pw[0];
    int w = pw[1];
    int saved = -1;
    String detail;
    boolean ok;
    try {
      saved = PosixFdOps.dup(1);
      PosixFdOps.dup2(w, 1);
      PosixFdOps.close(w);
      w = -1;
      drainDirty();
      putcharA();
      long base = getFlushCalls();
      // dup2(r, r): same-fd success, no bytes moved; must still drain first.
      long rc = MallocOps.invokeForeignPlan2L(plan2, "dup2", "int32,int32->int32", r, r);
      long flushed = getFlushCalls() - base;
      DeviceWrite.write(1L, Addr.staticBytes(new byte[] {'B'}), 1);
      MallocOps.flushCStdioIfNeeded();
      PosixFdOps.close(1);
      byte[] got = readAllFrom(r);
      PosixFdOps.dup2(saved, 1);
      PosixFdOps.close(saved);
      saved = -1;
      PosixFdOps.close(r);
      int dupTarget = pw[0];
      r = -1;
      ok =
          rc == (long) dupTarget
              && flushed >= 1
              && java.util.Arrays.equals(got, new byte[] {'A', 'B'});
      detail =
          "dup2Rc=" + rc + " preFlushes=" + flushed + " bytes=" + new String(got,
              StandardCharsets.UTF_8);
    } finally {
      try {
        if (w >= 0) {
          PosixFdOps.close(w);
        }
      } catch (Throwable ignored) {
      }
      try {
        if (r >= 0) {
          PosixFdOps.close(r);
        }
      } catch (Throwable ignored) {
      }
      if (saved >= 0) {
        try {
          PosixFdOps.dup2(saved, 1);
        } catch (Throwable ignored) {
        }
        try {
          PosixFdOps.close(saved);
        } catch (Throwable ignored) {
        }
      }
      drainDirty();
    }
    check("p2-3-plan2L-drains-first", ok, detail);

    // 1L path: abs is not fd-ordering, so no pre-flush happens there —
    // only the conservative post-mark.
    drainDirty();
    long base1 = getFlushCalls();
    Object plan1 = MallocOps.resolveDowncallPlan("abs", "int32->int32");
    if (plan1 != null && MallocOps.hasUnboxed1L(plan1)) {
      MallocOps.invokeForeignPlan1L(plan1, "abs", "int32->int32", -5L);
      check("p2-3-1L-no-prefix-flush", !hasFflush() || getFlushCalls() == base1,
          "non-fd 1L call flushed: " + base1 + " -> " + getFlushCalls());
      check("p2-3-1L-marks", getDirty(), "1L call did not mark dirty");
    } else {
      check("p2-3-1L-skip", true, "no 1L abs plan, skipped");
    }
    drainDirty();
  }

  private static void p2DynamicFdOrdering() throws Exception {
    // P2-3 edge: "<dynamic>" is conservatively fd-ordering.
    check("p2-3-dynamic-is-fd", isFdOrdering("<dynamic>"),
        "\"<dynamic>\" not classified as fd-ordering");
    try {
      PosixFdOps.selectNativeProfile();
    } catch (Throwable t) {
      check("p2-3-dynamic-skip", true, "no native profile, skipped");
      return;
    }
    // Regression: putchar('A') then a <dynamic> write(1, "B", 1) through a
    // resolved write pointer must capture "AB": the dynamic call drains C
    // stdio first even though the symbol names no fd operation.
    int[] pw = openPipe();
    int r = pw[0];
    int w = pw[1];
    int saved = -1;
    String detail;
    boolean ok;
    try {
      saved = PosixFdOps.dup(1);
      PosixFdOps.dup2(w, 1);
      PosixFdOps.close(w);
      w = -1;
      drainDirty();
      putcharA();
      Addr writeAddr = MallocOps.resolveLabel("write");
      Object res = MallocOps.invokeForeign("<dynamic>", "addr,int32,addr,int64->int64",
          new Object[] {writeAddr, 1L, nativeByte((byte) 'B'), 1L});
      long rc = res instanceof Number n ? n.longValue() : -99L;
      MallocOps.flushCStdioIfNeeded();
      PosixFdOps.close(1);
      byte[] got = readAllFrom(r);
      PosixFdOps.dup2(saved, 1);
      PosixFdOps.close(saved);
      saved = -1;
      PosixFdOps.close(r);
      r = -1;
      ok = rc == 1L && java.util.Arrays.equals(got, new byte[] {'A', 'B'});
      detail = "dynamicWriteRc=" + rc + " bytes=" + new String(got,
          StandardCharsets.UTF_8);
    } finally {
      try {
        if (w >= 0) {
          PosixFdOps.close(w);
        }
      } catch (Throwable ignored) {
      }
      try {
        if (r >= 0) {
          PosixFdOps.close(r);
        }
      } catch (Throwable ignored) {
      }
      if (saved >= 0) {
        try {
          PosixFdOps.dup2(saved, 1);
        } catch (Throwable ignored) {
        }
        try {
          PosixFdOps.close(saved);
        } catch (Throwable ignored) {
        }
      }
      drainDirty();
    }
    check("p2-3-dynamic-write-keeps-order", ok, detail);
  }

  // ---------------------------------------------------------- P2-4 launcher + belch ordering

  private static void p2LauncherFlushOrder() throws Exception {
    try {
      PosixFdOps.selectNativeProfile();
    } catch (Throwable t) {
      check("p2-4-launcher-skip", true, "no native profile, skipped");
      return;
    }
    // Regression: putchar('A') then launcher flush then a direct fd write
    // of 'B' must capture "AB".
    int[] pw = openPipe();
    int r = pw[0];
    int w = pw[1];
    int saved = -1;
    String detail;
    boolean ok;
    try {
      saved = PosixFdOps.dup(1);
      PosixFdOps.dup2(w, 1);
      PosixFdOps.close(w);
      w = -1;
      drainDirty();
      putcharA();
      long base = getFlushCalls();
      Main.flushLauncherOutput();
      long flushed = getFlushCalls() - base;
      boolean cleanAfterLauncher = !getDirty();
      // - : a second launcher flush with nothing dirty is a no-op.
      Main.flushLauncherOutput();
      long flushed2 = getFlushCalls() - base;
      DeviceWrite.write(1L, Addr.staticBytes(new byte[] {'B'}), 1);
      MallocOps.flushCStdioIfNeeded();
      PosixFdOps.close(1);
      byte[] got = readAllFrom(r);
      PosixFdOps.dup2(saved, 1);
      PosixFdOps.close(saved);
      saved = -1;
      PosixFdOps.close(r);
      r = -1;
      ok =
          cleanAfterLauncher
              && (!hasFflush() || flushed == 1)
              && (!hasFflush() || flushed2 == flushed)
              && java.util.Arrays.equals(got, new byte[] {'A', 'B'});
      detail =
          "clean=" + cleanAfterLauncher + " flushes=" + flushed + "/" + flushed2 + " bytes="
              + new String(got, StandardCharsets.UTF_8);
    } finally {
      try {
        if (w >= 0) {
          PosixFdOps.close(w);
        }
      } catch (Throwable ignored) {
      }
      try {
        if (r >= 0) {
          PosixFdOps.close(r);
        }
      } catch (Throwable ignored) {
      }
      if (saved >= 0) {
        try {
          PosixFdOps.dup2(saved, 1);
        } catch (Throwable ignored) {
        }
        try {
          PosixFdOps.close(saved);
        } catch (Throwable ignored) {
        }
      }
      drainDirty();
    }
    check("p2-4-launcher-keeps-order", ok, detail);
  }

  private static void p2DebugBelchOrder() throws Exception {
    try {
      PosixFdOps.selectNativeProfile();
    } catch (Throwable t) {
      check("p2-4-belch-skip", true, "no native profile, skipped");
      return;
    }
    // + : ErrorBelchOps.debugBelch2 exists and drains C stdio first; with
    // fds 1+2 joined on one pipe, 'A' must precede the belch bytes.
    int[] pw = openPipe();
    int r = pw[0];
    int w = pw[1];
    int savedOut = -1;
    int savedErr = -1;
    String detail;
    boolean ok;
    try {
      savedOut = PosixFdOps.dup(1);
      savedErr = PosixFdOps.dup(2);
      PosixFdOps.dup2(w, 1);
      PosixFdOps.dup2(w, 2);
      PosixFdOps.close(w);
      w = -1;
      drainDirty();
      putcharA();
      long base = getFlushCalls();
      Addr fmt = Addr.staticBytes(new byte[] {'%', 's', 0});
      Addr msg = Addr.staticBytes("w6-debug\n\0".getBytes(StandardCharsets.UTF_8));
      ErrorBelchOps.debugBelch2(null, fmt, msg);
      long flushed = getFlushCalls() - base;
      boolean cleanAfter = !getDirty();
      MallocOps.flushCStdioIfNeeded();
      PosixFdOps.close(1);
      PosixFdOps.close(2);
      byte[] got = readAllFrom(r);
      PosixFdOps.dup2(savedOut, 1);
      PosixFdOps.dup2(savedErr, 2);
      PosixFdOps.close(savedOut);
      PosixFdOps.close(savedErr);
      savedOut = -1;
      savedErr = -1;
      PosixFdOps.close(r);
      r = -1;
      String s = new String(got, StandardCharsets.UTF_8);
      ok = cleanAfter && (!hasFflush() || flushed >= 1) && s.startsWith("A")
          && s.contains("w6-debug\n");
      detail = "clean=" + cleanAfter + " flushes=" + flushed + " bytes=" + s;
    } finally {
      try {
        if (w >= 0) {
          PosixFdOps.close(w);
        }
      } catch (Throwable ignored) {
      }
      try {
        if (r >= 0) {
          PosixFdOps.close(r);
        }
      } catch (Throwable ignored) {
      }
      if (savedOut >= 0) {
        try {
          PosixFdOps.dup2(savedOut, 1);
        } catch (Throwable ignored) {
        }
        try {
          PosixFdOps.close(savedOut);
        } catch (Throwable ignored) {
        }
      }
      if (savedErr >= 0) {
        try {
          PosixFdOps.dup2(savedErr, 2);
        } catch (Throwable ignored) {
        }
        try {
          PosixFdOps.close(savedErr);
        } catch (Throwable ignored) {
        }
      }
      drainDirty();
    }
    check("p2-4-debugbelch-keeps-order", ok, detail);

    // - : a bad debugBelch2 format refuses loudly (no silent mis-emit).
    try {
      Addr badFmt = Addr.staticBytes(new byte[] {'%', 'd', 0});
      Addr msg = Addr.staticBytes("x\0".getBytes(StandardCharsets.UTF_8));
      ErrorBelchOps.debugBelch2(null, badFmt, msg);
      check("p2-4-debugbelch-badfmt", false, "bad format did not refuse");
    } catch (IllegalStateException e) {
      check("p2-4-debugbelch-badfmt", String.valueOf(e.getMessage()).startsWith("REFUSED:"),
          "wrong refusal: " + e.getMessage());
    }
    drainDirty();
  }

  // ---------------------------------------------------------- P2-5 upcall/callback + errno

  private static void p2UpcallEntryFlush() throws Exception {
    // + : upcall entries drain C stdio even mid-downcall: putchar('A')
    // dirties, and the hs_try_putmvar upcall entry flushes it.
    drainDirty();
    putcharA();
    check("p2-5-upcall-dirty-before", getDirty(), "putchar did not mark dirty");
    long base = getFlushCalls();
    MallocOps.hsTryPutMvarUpcall(0, 0L);
    check("p2-5-upcall-drains", !getDirty(), "upcall entry did not drain C stdio");
    check("p2-5-upcall-flushes", !hasFflush() || getFlushCalls() == base + 1,
        "upcall entry did not flush: " + base + " -> " + getFlushCalls());
    // Callback exit path re-marks: invokeForeignExport exit flushes again.
    drainDirty();
  }

  private static void p2UpcallExitFlush() throws Exception {
    try {
      PosixFdOps.selectNativeProfile();
    } catch (Throwable t) {
      check("p2-5-exit-skip", true, "no native profile, skipped");
      return;
    }
    Info ansInfo = Info.constructor(
        "p2-5:PutcharAnswer(d)", 1, new byte[] {Abi.REP_WORD});
    // Direct evalUpcallClosure normal return: the callback's putchar('A')
    // dirt is drained before returning.
    drainDirty();
    Object res = callEvalUpcallClosure(
        new Thunk(new PutcharThunk(new Con.W1(ansInfo, 77L)).entry()), new Object[0]);
    check("p2-5-eval-exit-value", res instanceof Con.W1 w1 && w1.w0 == 77L,
        "got " + res);
    check("p2-5-eval-exit-drains", !getDirty(),
        "callback dirt survived evalUpcallClosure return");
    drainDirty();
    // Regression: a handleUpcall callback that putchars 'A' via FFI, then
    // returns normally to C which does a raw write(1, "B", 1), must capture
    // "AB": the upcall exit drains C stdio before returning to native C.
    int[] pw = openPipe();
    int r = pw[0];
    int w = pw[1];
    int saved = -1;
    String detail;
    boolean ok;
    try {
      saved = PosixFdOps.dup(1);
      PosixFdOps.dup2(w, 1);
      PosixFdOps.close(w);
      w = -1;
      drainDirty();
      Object hres = callHandleUpcall(
          new Thunk(new PutcharThunk(new Con.W1(ansInfo, 77L)).entry()),
          false, "v", new Object[0]);
      boolean handleClean = !getDirty();
      NativeSegment bseg = new NativeSegment(1);
      bseg.setByte(0, (byte) 'B');
      long rc = rawWriteFd(1, bseg.segment(), 1L);
      MallocOps.flushCStdioIfNeeded();
      PosixFdOps.close(1);
      byte[] got = readAllFrom(r);
      PosixFdOps.dup2(saved, 1);
      PosixFdOps.close(saved);
      saved = -1;
      PosixFdOps.close(r);
      r = -1;
      ok = hres == null && handleClean && rc == 1L
          && java.util.Arrays.equals(got, new byte[] {'A', 'B'});
      detail = "handleNull=" + (hres == null) + " clean=" + handleClean
          + " rawWriteRc=" + rc + " bytes=" + new String(got, StandardCharsets.UTF_8);
    } finally {
      try {
        if (w >= 0) {
          PosixFdOps.close(w);
        }
      } catch (Throwable ignored) {
      }
      try {
        if (r >= 0) {
          PosixFdOps.close(r);
        }
      } catch (Throwable ignored) {
      }
      if (saved >= 0) {
        try {
          PosixFdOps.dup2(saved, 1);
        } catch (Throwable ignored) {
        }
        try {
          PosixFdOps.close(saved);
        } catch (Throwable ignored) {
        }
      }
      drainDirty();
    }
    check("p2-5-upcall-exit-keeps-order", ok, detail);
  }

  private static void p2FinalizerErrnoAndDirty() throws Exception {
    // + : C finalizers mark dirty on cold AND cached calls, and never
    // clobber the Haskell errno cell — even when the finalizer itself
    // mutates errno (both the device and the native cell).
    cfinMap("CFINALIZER_MH_1").clear();
    Addr dummy = Addr.nullAddr();
    Addr fp =
        stubFor("finMutateErrno",
            FunctionDescriptor.ofVoid(ValueLayout.ADDRESS),
            MethodType.methodType(void.class, MemorySegment.class));
    for (int round = 0; round < 2; round++) {
      boolean cold = round == 0;
      MallocOps.invokeForeign(
          "__hscore_set_errno", "int32->void", new Object[] {11L});
      setNativeErrnoReflect(11);
      drainDirty();
      finCount1 = 0;
      MallocOps.invokeCFinalizer(fp, dummy, 0L, dummy);
      check("p2-5-fin-" + (cold ? "cold" : "cached") + "-runs", finCount1 == 1,
          "got " + finCount1);
      check("p2-5-fin-" + (cold ? "cold" : "cached") + "-marks", getDirty(),
          "finalizer did not mark dirty");
      check("p2-5-fin-" + (cold ? "cold" : "cached") + "-errno", DeviceErrno.get() == 11,
          "device errno clobbered: " + DeviceErrno.get());
      check("p2-5-fin-" + (cold ? "cold" : "cached") + "-native-errno",
          !hasErrnoHandle() || getNativeErrnoReflect() == 11,
          "native errno clobbered: " + getNativeErrnoReflect());
      drainDirty();
    }
    // - : a null finalizer performs no downcall and marks nothing.
    drainDirty();
    long nb = getFlushCalls();
    MallocOps.invokeCFinalizer(null, Addr.nullAddr(), 0L, Addr.nullAddr());
    MallocOps.invokeCFinalizer(Addr.nullAddr(), Addr.nullAddr(), 1L, Addr.nullAddr());
    check("p2-5-fin-null-clean", !getDirty(), "null finalizer marked dirty");
    check("p2-5-fin-null-noflush", !hasFflush() || getFlushCalls() == nb,
        "null finalizer flushed: " + nb + " -> " + getFlushCalls());
  }

  private static void p2PlatformErrnoIsolation() throws Exception {
    // + : concurrent platform threads keep distinct errno cells/values.
    if (!hasErrnoHandle()) {
      check("p2-5-isolation-skip", true, "no errno handle, skipped");
      return;
    }
    java.util.concurrent.CyclicBarrier barrier = new java.util.concurrent.CyclicBarrier(2);
    AtomicReference<String> failure = new AtomicReference<>();
    int[] seen = new int[2];
    Thread t1 =
        Thread.ofPlatform()
            .unstarted(
                () -> {
                  try {
                    setNativeErrnoReflect(21);
                    barrier.await(10, java.util.concurrent.TimeUnit.SECONDS);
                    barrier.await(10, java.util.concurrent.TimeUnit.SECONDS);
                    seen[0] = getNativeErrnoReflect();
                    if (seen[0] != 21) {
                      failure.set("t1 saw " + seen[0]);
                    }
                  } catch (Throwable e) {
                    failure.set("t1: " + e);
                  }
                });
    Thread t2 =
        Thread.ofPlatform()
            .unstarted(
                () -> {
                  try {
                    barrier.await(10, java.util.concurrent.TimeUnit.SECONDS);
                    setNativeErrnoReflect(22);
                    barrier.await(10, java.util.concurrent.TimeUnit.SECONDS);
                    seen[1] = getNativeErrnoReflect();
                    if (seen[1] != 22) {
                      failure.set("t2 saw " + seen[1]);
                    }
                  } catch (Throwable e) {
                    failure.set("t2: " + e);
                  }
                });
    t1.start();
    t2.start();
    t1.join(20000);
    t2.join(20000);
    check("p2-5-isolation-joins", !t1.isAlive() && !t2.isAlive(), "worker hung");
    check("p2-5-isolation-values", failure.get() == null,
        failure.get() == null ? "" : failure.get());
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
    try {
      p2FlushSerialization();
    } catch (Throwable t) {
      check("p2-1-ran", false, t.toString());
    }
    try {
      p2FflushStreamOrdering();
    } catch (Throwable t) {
      check("p2-2-ran", false, t.toString());
    }
    try {
      p2FdOrderingSymbols();
    } catch (Throwable t) {
      check("p2-3-syms-ran", false, t.toString());
    }
    try {
      p2FdOrderingWriteBytes();
    } catch (Throwable t) {
      check("p2-3-write-ran", false, t.toString());
    }
    try {
      p2FdOrderingPlanFlush();
    } catch (Throwable t) {
      check("p2-3-plan-ran", false, t.toString());
    }
    try {
      p2DynamicFdOrdering();
    } catch (Throwable t) {
      check("p2-3-dynamic-ran", false, t.toString());
    }
    try {
      p2LauncherFlushOrder();
    } catch (Throwable t) {
      check("p2-4-launcher-ran", false, t.toString());
    }
    try {
      p2DebugBelchOrder();
    } catch (Throwable t) {
      check("p2-4-belch-ran", false, t.toString());
    }
    try {
      p2UpcallEntryFlush();
    } catch (Throwable t) {
      check("p2-5-upcall-ran", false, t.toString());
    }
    try {
      p2UpcallExitFlush();
    } catch (Throwable t) {
      check("p2-5-exit-ran", false, t.toString());
    }
    try {
      p2FinalizerErrnoAndDirty();
    } catch (Throwable t) {
      check("p2-5-fin-ran", false, t.toString());
    }
    try {
      p2PlatformErrnoIsolation();
    } catch (Throwable t) {
      check("p2-5-isolation-ran", false, t.toString());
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
