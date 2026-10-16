// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.lang.reflect.Constructor;
import java.lang.reflect.Method;
import java.lang.reflect.Modifier;
import java.util.ArrayList;
import java.util.List;
import java.util.concurrent.CountDownLatch;
import java.util.concurrent.atomic.AtomicLong;

/**
 * Pure predicate checks for {@link MonotonicClock}.
 *
 * <p>Contract refs (pinned, read-only): GHC {@code Clock.hsc} {@code
 * getMonotonicTimeNSec} ({@code ccall unsafe IO Word64}); RTS {@code
 * GetTime.h} {@code StgWord64 getMonotonicNSec(void)}; POSIX {@code
 * GetTime.c} ({@code clock_gettime}/{@code mach}/{@code gettimeofday}
 * backends); JDK 25 {@code System.java} {@code nanoTime} (arbitrary
 * JVM-wide origin, MAY BE NEGATIVE, 2^63 overflow note). C ABI: {@code
 * StgWord64(void)}; monotonic nanoseconds; arbitrary origin; not
 * wall-clock time.
 *
 * <p>Predicates only: no absolute origin value is ever asserted here
 * (upstream T23687 is the independent clock oracle). Elapsed
 * predicates use plain {@code long} subtraction and {@link
 * Long#compareUnsigned}, the exact operations consumers rely on.
 *
 * <p>Run: {@code timeout 120 java -Xmx1g -cp <classes>
 * ghcjvm.rts.MonotonicClockCheck}. Prints {@code ok <name>} / {@code
 * FAIL <name>} lines plus a final {@code passed/failed} count; throws
 * on any failure (nonzero exit via exception).
 */
public final class MonotonicClockCheck {
  private MonotonicClockCheck() {}

  private static final List<String> FAILURES = new ArrayList<>();
  private static int passed;

  private static void check(String name, boolean ok, String detail) {
    if (ok) {
      passed++;
      System.out.println("ok " + name);
    } else {
      System.err.println("FAIL " + name + ": " + detail);
      FAILURES.add(name);
    }
  }

  /** (1) Repeated live calls are nondecreasing; equal readings allowed. */
  private static void repeatedNondecreasing() {
    long prev = MonotonicClock.nowNanos();
    boolean ordered = true;
    for (int i = 0; i < 10_000; i++) {
      long cur = MonotonicClock.nowNanos();
      long delta = cur - prev;
      if (delta < 0) {
        ordered = false;
        break;
      }
      prev = cur;
    }
    check("repeated-nondecreasing", ordered, "live reads went backwards");
  }

  /** (2) Negative-origin elapsed identity on synthetic pairs. */
  private static void negativeOriginIdentity() {
    long start = -100L;
    long end = -90L;
    long delta = end - start;
    check("negative-origin-elapsed", delta == 10L, "delta=" + delta);
    check("negative-origin-unsigned",
        Long.compareUnsigned(delta, 10L) == 0, "delta=" + delta);
  }

  /** (3) Signed raw rollover wraps through the exact consumer operation. */
  private static void signedRollover() {
    long start = Long.MAX_VALUE - 5L;
    long end = Long.MIN_VALUE + 4L;
    long delta = end - start;
    check("signed-rollover", delta == 10L, "delta=" + delta);
    check("signed-rollover-unsigned",
        Long.compareUnsigned(delta, 10L) == 0, "delta=" + delta);
  }

  /** (4) Deltas wider than 2^32 are preserved exactly (no 32-bit lane). */
  private static void wideDeltaPreserved() {
    long big = (1L << 32) + 5L;
    long delta = big - 0L;
    check("wide-delta-exact", delta == 0x1_0000_0005L, "delta=" + delta);
    check("wide-delta-unsigned",
        Long.compareUnsigned(delta, 0x1_0000_0005L) == 0, "delta=" + delta);
    long crossed = (1L << 32) - (-1L);
    check("wide-delta-crosses-zero",
        crossed == 0x1_0000_0001L, "crossed=" + crossed);
  }

  /**
   * (5) One epoch across threads: handoff-ordered reads are
   * nondecreasing. Order-based only (thread-start, latch, join
   * edges); no absolute time bound anywhere.
   */
  private static void singleEpochOrderedThreads() throws InterruptedException {
    long t0 = MonotonicClock.nowNanos();
    AtomicLong t1 = new AtomicLong();
    AtomicLong t2 = new AtomicLong();
    CountDownLatch handoff = new CountDownLatch(1);
    Thread first = new Thread(() -> {
      t1.set(MonotonicClock.nowNanos());
      handoff.countDown();
    });
    Thread second = new Thread(() -> {
      try {
        handoff.await();
      } catch (InterruptedException e) {
        Thread.currentThread().interrupt();
        return;
      }
      t2.set(MonotonicClock.nowNanos());
    });
    first.start();
    second.start();
    first.join();
    second.join();
    check("ordered-threads-joined", !first.isAlive() && !second.isAlive(),
        "first-alive=" + first.isAlive() + " second-alive=" + second.isAlive());
    long d1 = t1.get() - t0;
    long d2 = t2.get() - t1.get();
    check("ordered-threads-t1-after-t0", d1 >= 0, "d1=" + d1);
    check("ordered-threads-t2-after-t1", d2 >= 0, "d2=" + d2);
  }

  /**
   * (6) Errno canary. A pure JVM clock read performs no native call,
   * so it is errno-neutral by construction: there is no native
   * boundary at which this read could observe or disturb {@code
   * errno}. This row records that contract and asserts its load-bearing
   * half, that {@link MonotonicClock} declares no native method.
   */
  private static void errnoCanary() {
    boolean anyNative = false;
    for (Method m : MonotonicClock.class.getDeclaredMethods()) {
      if (Modifier.isNative(m.getModifiers())) {
        anyNative = true;
      }
    }
    check("errno-neutral-no-native", !anyNative,
        "MonotonicClock must declare no native methods");
  }

  /** Reflective seam: descriptor, finality, and constructor shape. */
  private static void seam() throws NoSuchMethodException {
    check("seam-class-final",
        Modifier.isFinal(MonotonicClock.class.getModifiers()),
        "MonotonicClock must be final");
    Constructor<?>[] ctors = MonotonicClock.class.getDeclaredConstructors();
    check("seam-single-private-ctor",
        ctors.length == 1 && Modifier.isPrivate(ctors[0].getModifiers()),
        "ctors=" + ctors.length);
    Method m = MonotonicClock.class.getMethod("nowNanos");
    boolean shape = m.getParameterCount() == 0
        && m.getReturnType() == long.class
        && Modifier.isStatic(m.getModifiers())
        && Modifier.isPublic(m.getModifiers());
    // ()J: no parameters, long return, static entry.
    check("seam-nowNanos-descriptor-J", shape, "method=" + m);
    Method[] declared = MonotonicClock.class.getDeclaredMethods();
    check("seam-only-method",
        declared.length == 1 && declared[0].getName().equals("nowNanos"),
        "declared=" + declared.length);
  }

  public static void main(String[] args) throws Exception {
    if (args.length != 0) {
      throw new IllegalArgumentException("no modes: runs all legs");
    }
    repeatedNondecreasing();
    negativeOriginIdentity();
    signedRollover();
    wideDeltaPreserved();
    singleEpochOrderedThreads();
    errnoCanary();
    seam();
    System.out.println(
        "monotonic-clock-checks " + passed + " passed, " + FAILURES.size() + " failed");
    if (!FAILURES.isEmpty()) {
      throw new AssertionError("MonotonicClockCheck failures: " + FAILURES);
    }
  }
}
