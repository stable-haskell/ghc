// SPDX-License-Identifier: Apache-2.0
// W18-2b Project Valhalla multi-return carrier prototype (identity leg).
//
// Identity (reference-class) twin of ValueMultiReturn3: byte-identical API,
// plain `record` so it compiles on every JDK 25. Models GHC 3-lane unboxed
// tuple returns `(# Int#, Int#, a #)` (e.g. multi-word arithmetic with a
// lifted result, `splitAt`/parser `(Count, Offset, Result)` returns)
// threaded through loop-carried locals instead of being written back to
// `Fiber.w[]` / `Fiber.r[]`. See IdentityMultiReturn2 for the harness
// contract.
public record IdentityMultiReturn3(long w0, long w1, Object r0) {
  public static IdentityMultiReturn3 of(long w0, long w1, Object r0) {
    return new IdentityMultiReturn3(w0, w1, r0);
  }

  public IdentityMultiReturn3 bump(long d0, long d1) {
    return new IdentityMultiReturn3(w0 + d0, w1 + d1, r0);
  }

  public long fold() {
    return w0 * 31 + w1;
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
   * W18-2b loop-local 3-lane multi-return loop (the scalarization
   * candidate). Closed form: returned acc == 2 * iters. Hosted here so the
   * bench main stays compilable standalone; see IdentityMultiReturn2.
   */
  public static long runLocal(long iters) {
    long t0 = System.nanoTime();
    long alloc0 = threadAllocatedBytes();
    IdentityMultiReturn3 t = IdentityMultiReturn3.of(0L, 0L, TOKEN);
    for (long i = 0; i < iters; i++) {
      t = t.bump(1L, 1L);
    }
    long acc = t.w0() + t.w1();
    long alloc1 = threadAllocatedBytes();
    long t1 = System.nanoTime();
    escape = t;
    System.out.printf("bench multiReturn3 iters=%d ns/op=%.3f bytes/op=%.3f acc=%d%n",
        iters, (t1 - t0) / (double) iters,
        alloc0 < 0 ? -1.0 : (alloc1 - alloc0) / (double) iters, acc);
    return acc;
  }

  /**
   * W18-2b 3-lane must-allocate control: every carrier escapes. Closed
   * form: returned acc == iters*(iters-1)/2.
   */
  public static long runEscape(long iters) {
    long t0 = System.nanoTime();
    long alloc0 = threadAllocatedBytes();
    long acc = 0;
    for (long i = 0; i < iters; i++) {
      IdentityMultiReturn3 t = IdentityMultiReturn3.of(i, i + 1, TOKEN);
      escape = t;
      acc += t.w0();
    }
    long alloc1 = threadAllocatedBytes();
    long t1 = System.nanoTime();
    System.out.printf("bench multiReturn3Escape iters=%d ns/op=%.3f bytes/op=%.3f acc=%d%n",
        iters, (t1 - t0) / (double) iters,
        alloc0 < 0 ? -1.0 : (alloc1 - alloc0) / (double) iters, acc);
    return acc;
  }

  /**
   * Runs both 3-lane loops (local + escape), printing both `bench` lines.
   * Returns `{localAcc, escapeAcc}` for the caller's closed-form checks.
   */
  public static long[] benchAll(long iters) {
    return new long[] {runLocal(iters), runEscape(iters)};
  }
}
