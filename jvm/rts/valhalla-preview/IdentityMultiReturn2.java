// SPDX-License-Identifier: Apache-2.0
// W18-2b Project Valhalla multi-return carrier prototype (identity leg).
//
// Identity (reference-class) twin of ValueMultiReturn2: byte-identical API,
// plain `record` so it compiles on every JDK 25. Models GHC unboxed tuple
// returns `(# Int#, a #)` (e.g. `State# RealWorld -> (# State# RealWorld,
// a #)`, `quotRem#`, parser `(Result, Offset)` returns) threaded through
// loop-carried locals instead of being written back to `Fiber.w[]` /
// `Fiber.r[]`. The Wave 18 harness runs this leg unconditionally and runs
// the `value record` leg only when the live `javac --enable-preview` probe
// proves JEP 401 `value record` support, comparing exact numerical parity
// plus ns/op and bytes/op across both legs.
public record IdentityMultiReturn2(long w0, Object r0) {
  public static IdentityMultiReturn2 of(long w0, Object r0) {
    return new IdentityMultiReturn2(w0, r0);
  }

  public IdentityMultiReturn2 bump(long delta) {
    return new IdentityMultiReturn2(w0 + delta, r0);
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
   * W18-2b loop-local 2-lane multi-return loop: threads the carrier through
   * a loop-carried local (the scalarization candidate) instead of writing
   * back to `Fiber.w[]` / `Fiber.r[]`. Closed form: returned acc == iters.
   *
   * <p>Hosted here (rather than in the bench main) so the bench stays
   * compilable standalone: the Wave 15 harness compiles only the legacy
   * carrier files, while the Wave 18 harness co-compiles the carriers and
   * invokes this directly (no reflective overhead inside the timed loop).
   */
  public static long runLocal(long iters) {
    long t0 = System.nanoTime();
    long alloc0 = threadAllocatedBytes();
    IdentityMultiReturn2 t = IdentityMultiReturn2.of(0L, TOKEN);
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
   * W18-2b 2-lane must-allocate control: every carrier escapes, so no
   * scalarization is possible. Closed form: returned acc == iters*(iters-1)/2.
   */
  public static long runEscape(long iters) {
    long t0 = System.nanoTime();
    long alloc0 = threadAllocatedBytes();
    long acc = 0;
    for (long i = 0; i < iters; i++) {
      IdentityMultiReturn2 t = IdentityMultiReturn2.of(i, TOKEN);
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
