// SPDX-License-Identifier: Apache-2.0
// W15-4 Project Valhalla carrier benchmark, identity (boxed) leg.
//
// Compiles and runs on every JDK 25 (no preview flags). Loop shapes mirror
// ValueCarrierBench exactly; the Wave 15 harness compares ns/op and
// bytes/op across the two legs to quantify scalarization when JEP 401 is
// present, and reports this leg alone when it is not.
public final class IdentityCarrierBench {
  private IdentityCarrierBench() {}

  /** Escape sink: storing here forces a real heap carrier (both legs). */
  static Object escape;

  private static long threadAllocatedBytes() {
    java.lang.management.ThreadMXBean bean =
        java.lang.management.ManagementFactory.getThreadMXBean();
    if (bean instanceof com.sun.management.ThreadMXBean sunBean) {
      if (!sunBean.isThreadAllocatedMemoryEnabled()) {
        sunBean.setThreadAllocatedMemoryEnabled(true);
      }
      return sunBean.getThreadAllocatedBytes(Thread.currentThread().threadId());
    }
    return -1L;
  }

  public static void main(String[] args) {
    long iters = 10_000_000L;
    for (String arg : args) {
      if (arg.startsWith("--iters=")) {
        iters = Long.parseLong(arg.substring("--iters=".length()));
      }
    }
    Object owner = new Object();
    // Warmup: let C2 compile the loops before measuring.
    for (int round = 0; round < 3; round++) {
      addrBox(owner, iters / 10);
      word2Add(iters / 10);
      word2Escape(iters / 10);
      carrierBench("IdentityMultiReturn2", iters / 10, iters / 10, triangle10(iters), false);
      carrierBench("IdentityMultiReturn3", iters / 10, 2 * (iters / 10),
          triangle10(iters), false);
    }
    report("addrBox", iters, addrBox(owner, iters));
    report("word2Add", iters, word2Add(iters));
    report("word2Escape", iters, word2Escape(iters));
    // W18-2b multi-return loops: run when co-compiled with the carriers,
    // skipped (with a note, never a failure) in a legacy standalone
    // compile. Closed forms: local == iters (2-lane) / 2*iters (3-lane),
    // escape == triangle.
    long triangle = iters * (iters - 1) / 2;
    carrierBench("IdentityMultiReturn2", iters, iters, triangle, true);
    carrierBench("IdentityMultiReturn3", iters, 2 * iters, triangle, true);
  }

  private static long triangle10(long iters) {
    long w = iters / 10;
    return w * (w - 1) / 2;
  }

  /**
   * W18-2b multi-return driver, resolved reflectively: the carrier loops
   * are hosted in the carrier classes as direct (non-reflective) code, so
   * this bench stays compilable standalone (the Wave 15 harness compiles
   * only the legacy carrier files) while exercising the real carriers
   * whenever they are co-compiled (the Wave 18 harness). The single
   * reflective call per carrier sits outside the timed regions.
   */
  private static boolean carrierBench(String carrier, long iters, long wantLocal,
      long wantEscape, boolean validate) {
    try {
      Class<?> cls = Class.forName(carrier);
      long[] accs = (long[]) cls.getMethod("benchAll", long.class).invoke(null, iters);
      if (validate && (accs[0] != wantLocal || accs[1] != wantEscape)) {
        throw new AssertionError(carrier + " wrong: local=" + accs[0] + " (want " + wantLocal
            + ") escape=" + accs[1] + " (want " + wantEscape + ")");
      }
      return true;
    } catch (ClassNotFoundException | NoSuchMethodException e) {
      System.out.println("note multiReturn skipped (" + carrier + " absent from this compile)");
      return false;
    } catch (ReflectiveOperationException e) {
      throw new AssertionError("multiReturn loop failed: " + e, e);
    }
  }

  private static long addrBox(Object owner, long iters) {
    long t0 = System.nanoTime();
    long alloc0 = threadAllocatedBytes();
    long acc = 0;
    for (long i = 0; i < iters; i++) {
      IdentityAddr a = IdentityAddr.box(owner, i).bump(1L);
      acc += a.offset();
    }
    long alloc1 = threadAllocatedBytes();
    long t1 = System.nanoTime();
    escape = Long.valueOf(acc);
    System.out.printf("bench addrBox iters=%d ns/op=%.3f bytes/op=%.3f acc=%d%n",
        iters, (t1 - t0) / (double) iters,
        alloc0 < 0 ? -1.0 : (alloc1 - alloc0) / (double) iters, acc);
    return acc;
  }

  private static long word2Add(long iters) {
    long t0 = System.nanoTime();
    long alloc0 = threadAllocatedBytes();
    IdentityWord2 t = IdentityWord2.of(0L, 1L);
    for (long i = 0; i < iters; i++) {
      t = t.add(i, 1L);
    }
    long acc = t.fold();
    long alloc1 = threadAllocatedBytes();
    long t1 = System.nanoTime();
    escape = t;
    System.out.printf("bench word2Add iters=%d ns/op=%.3f bytes/op=%.3f acc=%d%n",
        iters, (t1 - t0) / (double) iters,
        alloc0 < 0 ? -1.0 : (alloc1 - alloc0) / (double) iters, acc);
    return acc;
  }

  private static long word2Escape(long iters) {
    long t0 = System.nanoTime();
    long alloc0 = threadAllocatedBytes();
    long acc = 0;
    for (long i = 0; i < iters; i++) {
      IdentityWord2 t = IdentityWord2.of(i, i + 1);
      escape = t;
      acc += t.w0;
    }
    long alloc1 = threadAllocatedBytes();
    long t1 = System.nanoTime();
    System.out.printf("bench word2Escape iters=%d ns/op=%.3f bytes/op=%.3f acc=%d%n",
        iters, (t1 - t0) / (double) iters,
        alloc0 < 0 ? -1.0 : (alloc1 - alloc0) / (double) iters, acc);
    return acc;
  }

  private static void report(String name, long iters, long acc) {
    // acc is already printed per-loop; this keeps the harness contract
    // (three `bench <loop>` lines) while consuming the value.
    if (acc == 0x123456789L && iters < 0) {
      System.out.println("unreachable " + name);
    }
  }
}
