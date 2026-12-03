// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import com.sun.management.ThreadMXBean;
import java.lang.management.ManagementFactory;
import java.util.ArrayList;
import java.util.List;

/**
 * P0 lane {@code perf(bytestring-json-opt)} RTS verification: empty
 * {@code Addr <-> ByteArray} copy probes.
 *
 * <p>Covers the {@code Note [Empty-copy probe segment]} change in {@link
 * ByteArrayAddrCopyOps}: the two zero-length probes (the PURE null-token
 * {@code copyAddrToByteArray#} fast path taken per empty bytestring chunk,
 * and the zero-length STATIC validation probe) share one zero-length
 * segment instead of wrapping a fresh {@code byte[0]} per call.
 *
 * <p>Gate 1 (positive parity): empty copies validate exactly like before
 * (destination bounds, frozen mutability) and store nothing; non-empty
 * STATIC copies still move the literal plus the NUL terminator.
 *
 * <p>Gate 2 (negative refusal): past-end empty ranges, PURE non-empty
 * sources, STATIC overruns, frozen destinations, closed sources, and
 * wrong carriers all fail closed with the same exception types as before
 * (the shared segment never weakens a check: every refusal fires before
 * the segment is touched, and the segment itself is never read).
 *
 * <p>Gate 3 (allocation): {@link ThreadMXBean} allocated-bytes delta over
 * a warmed empty-probe loop stays at (amortized) zero per probe; the
 * pre-fix shape (one {@code byte[0]} plus one segment wrapper per probe)
 * provably exceeds the bound (see the triad's non-vacuity leg).
 *
 * <p>Runs green under default flags and under {@code -Xint
 * -Dghcjvm.allowUserFfi=true -Dghcjvm.rts.counters=true}.
 */
public final class ByteArrayEmptyProbeCheck {
  private ByteArrayEmptyProbeCheck() {}

  private static int passed;
  private static int total;
  private static final List<String> failures = new ArrayList<>();

  public static void main(String[] args) throws Exception {
    try {
      gate1EmptyParity();
      gate2Refusals();
      gate3Allocation();
    } catch (Throwable t) {
      t.printStackTrace(System.out);
      failures.add("threw: " + t);
    } finally {
      System.out.println(
          "ByteArrayEmptyProbeCheck: " + passed + "/" + total + " assertions passed");
      if (!failures.isEmpty()) {
        System.out.println("FAILURES:");
        for (String f : failures) {
          System.out.println("  - " + f);
        }
        System.exit(1);
      }
    }
  }

  private static void check(boolean cond, String name) {
    total++;
    if (cond) {
      passed++;
      System.out.println("ok " + name);
    } else {
      failures.add(name);
      System.out.println("FAIL " + name);
    }
  }

  private static void check(boolean cond, String name, String detail) {
    total++;
    if (cond) {
      passed++;
      System.out.println("ok " + name);
    } else {
      failures.add(name + ": " + detail);
      System.out.println("FAIL " + name + ": " + detail);
    }
  }

  private static void expect(Class<? extends Throwable> cls, Runnable r, String name) {
    total++;
    try {
      r.run();
      failures.add(name + ": no throw");
      System.out.println("FAIL " + name + ": no throw");
    } catch (Throwable t) {
      if (cls.isInstance(t)) {
        passed++;
        System.out.println("ok " + name);
      } else {
        failures.add(name + ": wrong " + t.getClass().getName());
        System.out.println("FAIL " + name + ": wrong " + t.getClass().getName());
      }
    }
  }

  private static byte[] baBytes(ByteArray ba, int n) {
    byte[] out = new byte[n];
    for (int i = 0; i < n; i++) {
      out[i] = ba.readInt8(i);
    }
    return out;
  }

  private static boolean bytesEqual(byte[] a, byte[] b) {
    if (a.length != b.length) {
      return false;
    }
    for (int i = 0; i < a.length; i++) {
      if (a[i] != b[i]) {
        return false;
      }
    }
    return true;
  }

  /** Gate 1: empty probes validate and store nothing; STATIC still copies. */
  private static void gate1EmptyParity() {
    // PURE null token, length zero: validates bounds + frozen, stores nothing.
    ByteArray dst = new ByteArray(4);
    dst.writeInt8(0, (byte) 7);
    ByteArrayAddrCopyOps.fromAddr(Addr.pure(0), dst, 4L, 0L);
    check(bytesEqual(baBytes(dst, 4), new byte[] {7, 0, 0, 0}),
        "empty-pure-end-exact-noop");
    // End-exact at 0 on an empty destination is also a no-op.
    ByteArray empty = new ByteArray(0);
    ByteArrayAddrCopyOps.fromAddr(Addr.pure(0), empty, 0L, 0L);
    check(true, "empty-pure-empty-dst-noop");
    // STATIC zero-length probe: end-exact after the terminator validates
    // but must not write a NUL byte (D-141).
    ByteArray zeroed = new ByteArray(4);
    Addr lit = Addr.staticBytes(new byte[] {97, 98});
    ByteArrayAddrCopyOps.fromAddr(lit, zeroed, 0L, 0L);
    check(bytesEqual(baBytes(zeroed, 4), new byte[] {0, 0, 0, 0}),
        "empty-static-no-nul-write");
    // Non-empty STATIC still copies the literal plus the NUL terminator.
    ByteArrayAddrCopyOps.fromAddr(lit, zeroed, 0L, 3L);
    check(bytesEqual(baBytes(zeroed, 4), new byte[] {97, 98, 0, 0}),
        "static-literal-plus-nul");
    // toAddr zero-length end-exact is a no-op through the shared path.
    ByteArray src = new ByteArray(4);
    src.writeInt8(0, (byte) 9);
    try (NativeSegment seg = new NativeSegment(4)) {
      Addr p = seg.addr(0);
      ByteArrayAddrCopyOps.toAddr(src, 4L, p.plus(4), 0L);
      check(seg.getByte(0) == 0, "empty-toaddr-end-exact-noop");
    }
  }

  /** Gate 2: every refusal fires before (and regardless of) the segment. */
  private static void gate2Refusals() {
    ByteArray dst = new ByteArray(4);
    // PURE empty with past-end destination refuses.
    expect(IndexOutOfBoundsException.class,
        () -> ByteArrayAddrCopyOps.fromAddr(Addr.pure(0), dst, 5L, 0L),
        "neg-pure-empty-dst-past-end");
    // PURE non-empty refuses loudly.
    expect(IllegalStateException.class,
        () -> ByteArrayAddrCopyOps.fromAddr(Addr.pure(0), dst, 0L, 1L),
        "neg-pure-nonempty-refused");
    // STATIC overrun refuses.
    Addr lit = Addr.staticBytes(new byte[] {1});
    expect(IndexOutOfBoundsException.class,
        () -> ByteArrayAddrCopyOps.fromAddr(lit, dst, 0L, 3L),
        "neg-static-overrun");
    // Frozen destination refuses even for an empty PURE probe.
    ByteArray frozen = dst.freeze();
    expect(IllegalStateException.class,
        () -> ByteArrayAddrCopyOps.fromAddr(Addr.pure(0), frozen, 0L, 0L),
        "neg-frozen-dst-empty");
    check(bytesEqual(baBytes(dst, 4), new byte[] {0, 0, 0, 0}),
        "neg-frozen-untouched");
    // Wrong carriers refuse.
    expect(IllegalArgumentException.class,
        () -> ByteArrayAddrCopyOps.fromAddr("nope", dst, 0L, 0L),
        "neg-wrong-src");
    expect(IllegalArgumentException.class,
        () -> ByteArrayAddrCopyOps.fromAddr(Addr.pure(0), "nope", 0L, 0L),
        "neg-wrong-dst");
    // Closed native source refuses, including zero-length.
    NativeSegment c = new NativeSegment(4);
    Addr src = c.addr(0);
    c.close();
    ByteArray dst2 = new ByteArray(4);
    expect(IllegalStateException.class,
        () -> ByteArrayAddrCopyOps.fromAddr(src, dst2, 0L, 0L),
        "neg-closed-src-empty");
    // Negative length refuses before anything else.
    expect(IndexOutOfBoundsException.class,
        () -> ByteArrayAddrCopyOps.fromAddr(Addr.pure(0), dst, 0L, -1L),
        "neg-len");
  }

  /**
   * Gate 3: warmed empty probes allocate (amortized) nothing per call.
   * The pre-fix shape allocates one {@code byte[0]} plus one segment
   * wrapper per probe (see the triad non-vacuity leg); the shared probe
   * segment removes both, leaving only monitor acquisition (allocation
   * free) and bounds arithmetic.
   */
  private static void gate3Allocation() {
    ThreadMXBean tmx = (ThreadMXBean) ManagementFactory.getThreadMXBean();
    long tid = Thread.currentThread().threadId();
    ByteArray dst = new ByteArray(4);
    Addr nul = Addr.pure(0);
    for (int i = 0; i < 20000; i++) {
      ByteArrayAddrCopyOps.fromAddr(nul, dst, 0L, 0L);
    }
    int rounds = 100000;
    long t0 = System.nanoTime();
    long a0 = tmx.getThreadAllocatedBytes(tid);
    for (int i = 0; i < rounds; i++) {
      ByteArrayAddrCopyOps.fromAddr(nul, dst, 0L, 0L);
    }
    long a1 = tmx.getThreadAllocatedBytes(tid);
    long t1 = System.nanoTime();
    double bytesPerProbe = (double) (a1 - a0) / rounds;
    double nsPerProbe = (double) (t1 - t0) / rounds;
    System.out.println("perf empty-probe-alloc-bytes-per-op " + bytesPerProbe);
    System.out.println("perf empty-probe-ns-per-op " + nsPerProbe);
    check(bytesPerProbe < 1.0, "empty-probe-zero-alloc",
        "bytesPerProbe=" + bytesPerProbe);
  }
}
