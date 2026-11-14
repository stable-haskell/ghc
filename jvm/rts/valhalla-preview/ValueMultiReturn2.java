// SPDX-License-Identifier: Apache-2.0
// W18-2b Project Valhalla `value record` multi-return carrier (JEP 401 preview).
//
// `value record` twin of IdentityMultiReturn2: candidate carrier for 2-lane
// `(long, Object)` unboxed tuple multi-returns threaded through
// loop-carried locals (scalarized by the Valhalla layout) instead of being
// written back to `Fiber.w[]` / `Fiber.r[]`. Compiles ONLY on a
// JEP-401-enabled JDK (Valhalla early-access, NOT standard JDK 25:
// `javac --release 25 --enable-preview`, run with `java --enable-preview`).
// Never part of the RTS build (this directory is outside `jvm/rts/src`);
// the Wave 18 harness compiles it conditionally after a live `javac`
// `value record` probe, exactly like the Wave 15 `value class` probe.
public value record ValueMultiReturn2(long w0, Object r0) {
  public static ValueMultiReturn2 of(long w0, Object r0) {
    return new ValueMultiReturn2(w0, r0);
  }

  public ValueMultiReturn2 bump(long delta) {
    return new ValueMultiReturn2(w0 + delta, r0);
  }

  public long fold() {
    return w0;
  }

  /** Escape sink for the must-allocate control (both legs). */
  static Object escape;

  /** Fixed token for the lifted lane: identical content in both legs. */
  static final Object TOKEN = "w18-multi-return";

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

  /**
   * W18-2b loop-local 2-lane multi-return loop on the `value record`
   * carrier: the Valhalla scalarization candidate. Closed form: returned
   * acc == iters (must equal the identity leg exactly). Hosted here so the
   * bench main stays compilable standalone; see IdentityMultiReturn2.
   */
  public static long runLocal(long iters) {
    long t0 = System.nanoTime();
    long alloc0 = threadAllocatedBytes();
    ValueMultiReturn2 t = ValueMultiReturn2.of(0L, TOKEN);
    for (long i = 0; i < iters; i++) {
      t = t.bump(1L);
    }
    long acc = t.w0();
    long alloc1 = threadAllocatedBytes();
    long t1 = System.nanoTime();
    escape = t;
    System.out.printf("bench multiReturn2 iters=%d ns/op=%.3f bytes/op=%.3f acc=%d%n",
        iters, (t1 - t0) / (double) iters,
        alloc0 < 0 ? -1.0 : (alloc1 - alloc0) / (double) iters, acc);
    return acc;
  }

  /**
   * W18-2b 2-lane must-allocate control: every carrier escapes (boxes on
   * store to the sink). Closed form: returned acc == iters*(iters-1)/2.
   */
  public static long runEscape(long iters) {
    long t0 = System.nanoTime();
    long alloc0 = threadAllocatedBytes();
    long acc = 0;
    for (long i = 0; i < iters; i++) {
      ValueMultiReturn2 t = ValueMultiReturn2.of(i, TOKEN);
      escape = t;
      acc += t.w0();
    }
    long alloc1 = threadAllocatedBytes();
    long t1 = System.nanoTime();
    System.out.printf("bench multiReturn2Escape iters=%d ns/op=%.3f bytes/op=%.3f acc=%d%n",
        iters, (t1 - t0) / (double) iters,
        alloc0 < 0 ? -1.0 : (alloc1 - alloc0) / (double) iters, acc);
    return acc;
  }

  /**
   * Runs both 2-lane loops (local + escape), printing both `bench` lines.
   * Returns `{localAcc, escapeAcc}` for the caller's closed-form checks.
   */
  public static long[] benchAll(long iters) {
    return new long[] {runLocal(iters), runEscape(iters)};
  }
}
