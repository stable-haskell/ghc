// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.lang.foreign.ValueLayout;
import java.lang.reflect.Method;
import java.lang.reflect.Modifier;
import java.util.ArrayList;
import java.util.List;
import java.util.Map;
import java.util.concurrent.CountDownLatch;
import java.util.concurrent.TimeUnit;
import java.util.concurrent.atomic.AtomicInteger;
import java.util.concurrent.atomic.AtomicReference;

/**
 * Single-CX NAND step checks for {@link AtomicNandOps} (Goal 0024 D5
 * NAND legs, NEW-only author lane; the integrator runs all
 * qualification).
 *
 * <p>Harness discipline mirrors {@code MutVarAtomicCheck} ({@code ok}
/{@code FAIL} lines, retained failure list, nonzero exit) with the
 * {@code ByteArrayAtomicCheck} refusal shape and the {@code
 * NarrowAddrCasCheck} contention skeleton (daemon workers, ready/start
 * latches, bounded attempts, bounded joins, deterministic success
 * counts). Scope is the steps ONLY: NAND truth, OLD-witness return,
 * single-shot loss (live witness, no store, hence no hidden retry),
 * adjacent-lane isolation, element-index mapping, inherited loud
 * refusals, lifted-cell intersection, and witness-seeded contention
 * composition. Retry/YIELD/resume delivery, SC/ordering, and mixed
 * native/Pin paths stay coordinator-owned.
 */
public final class AtomicNandCheck {
  private AtomicNandCheck() {}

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

  private static void refuses(String name, Class<? extends Throwable> type, Runnable action) {
    try {
      action.run();
    } catch (Throwable failure) {
      check(name, type.isInstance(failure), "threw " + failure);
      return;
    }
    check(name, false, "admitted");
  }

  private static void seam(
      Class<?> owner, String name, Class<?> ret, Class<?>... params) throws Exception {
    Method m = owner.getMethod(name, params);
    boolean exact = m.getReturnType() == ret
        && Modifier.isPublic(m.getModifiers())
        && Modifier.isStatic(m.getModifiers());
    check("seam AtomicNandOps." + name, exact, m.toString());
  }

  // --- Addr truth: new = ~(old & operand), OLD returned. ---

  private static final long[][] TRUTH = {
    {0L, 0L},
    {0L, -1L},
    {-1L, -1L},
    {0b1100L, 0b1010L},
    {Long.MIN_VALUE, -1L},
    {0xF0F0F0F0F0F0F0F0L, 0xFF00FF00FF00FF00L},
    {0x8000000000000000L, 0x8000000000000001L},
  };

  private static void addrTruth() {
    try (NativeSegment segment = new NativeSegment(16)) {
      Addr addr = segment.addr(0);
      for (long[] row : TRUTH) {
        long old = row[0];
        long operand = row[1];
        long want = ~(old & operand);
        segment.segment().set(ValueLayout.JAVA_LONG, 0, old);
        segment.segment().set(ValueLayout.JAVA_LONG, 8, 0x8877665544332211L);
        long witness = AtomicNandOps.addr(addr, operand, old);
        check("addr-truth witness old=" + old + " op=" + operand,
            witness == old, "witness=" + witness);
        check("addr-truth stored old=" + old + " op=" + operand,
            addr.atomicReadWord() == want, "want=" + want);
      }
      check("addr-truth adjacent lane untouched",
          segment.segment().get(ValueLayout.JAVA_LONG, 8) == 0x8877665544332211L,
          "lane drift");
    }
  }

  private static void addrLossSingleShot() {
    try (NativeSegment segment = new NativeSegment(8)) {
      Addr addr = segment.addr(0);
      long live = 0x123456789ABCDEF0L;
      segment.segment().set(ValueLayout.JAVA_LONG, 0, live);
      // Termination plus the live witness plus an unchanged store proves
      // one CX with no hidden retry (a retry could never match here).
      long first = AtomicNandOps.addr(addr, 0x0F0F0F0F0F0F0F0FL, 0L);
      check("addr-loss returns live witness", first == live, "witness=" + first);
      check("addr-loss stores nothing", addr.atomicReadWord() == live, "drift");
      long second = AtomicNandOps.addr(addr, -1L, ~live);
      check("addr-loss second returns live witness", second == live, "witness=" + second);
      check("addr-loss still stores nothing", addr.atomicReadWord() == live, "drift");
    }
  }

  // --- Array truth, both representations. ---

  private static ByteArray fresh(boolean pinned, int cap) {
    return pinned ? ByteArrayOps.newPinnedByteArray(cap) : ByteArrayOps.newByteArray(cap);
  }

  private static void arrayTruth(String rep, boolean pinned) {
    ByteArray a = fresh(pinned, 32);
    for (long[] row : TRUTH) {
      long old = row[0];
      long operand = row[1];
      long want = ~(old & operand);
      ByteArrayOps.atomicWriteWord(a, 1, old);
      long witness = AtomicNandOps.array(a, 1, operand, old);
      check(rep + " array-truth witness old=" + old + " op=" + operand,
          witness == old, "witness=" + witness);
      check(rep + " array-truth stored old=" + old + " op=" + operand,
          ByteArrayOps.atomicReadWord(a, 1) == want, "want=" + want);
    }
  }

  private static void arrayLossSingleShot(String rep, boolean pinned) {
    ByteArray a = fresh(pinned, 32);
    long live = 0x0FEDCBA987654321L;
    ByteArrayOps.atomicWriteWord(a, 0, live);
    long first = AtomicNandOps.array(a, 0, 0x3333333333333333L, 0L);
    check(rep + " array-loss returns live witness", first == live, "witness=" + first);
    check(rep + " array-loss stores nothing",
        ByteArrayOps.atomicReadWord(a, 0) == live, "drift");
  }

  private static void arrayIndexWords(String rep, boolean pinned) {
    // Element index is in machine words (D5 binding): index 2 is byte 16.
    ByteArray a = fresh(pinned, 32);
    ByteArrayOps.atomicWriteWord(a, 2, 0b1100L);
    long witness = AtomicNandOps.array(a, 2, 0b1010L, 0b1100L);
    check(rep + " array-index witness", witness == 0b1100L, "witness=" + witness);
    check(rep + " array-index byte lane",
        a.readInt64(16) == ~(0b1100L & 0b1010L), "readInt64(16)=" + a.readInt64(16));
  }

  private static void arrayAdjacent(String rep, boolean pinned) {
    ByteArray a = fresh(pinned, 32);
    ByteArrayOps.atomicWriteWord(a, 0, 0x1111111111111111L);
    ByteArrayOps.atomicWriteWord(a, 1, 0x2222222222222222L);
    ByteArrayOps.atomicWriteWord(a, 2, 0x3333333333333333L);
    ByteArrayOps.atomicWriteWord(a, 3, 0x4444444444444444L);
    AtomicNandOps.array(a, 1, -1L, 0x2222222222222222L);
    check(rep + " array-adjacent neighbours intact",
        ByteArrayOps.atomicReadWord(a, 0) == 0x1111111111111111L
            && ByteArrayOps.atomicReadWord(a, 2) == 0x3333333333333333L
            && ByteArrayOps.atomicReadWord(a, 3) == 0x4444444444444444L,
        "neighbour drift");
    check(rep + " array-adjacent target complemented",
        ByteArrayOps.atomicReadWord(a, 1) == ~0x2222222222222222L, "target drift");
  }

  // --- Inherited loud refusals (exact sibling exception types). ---

  private static void refusalsAddr() {
    refuses("addr-refuses-null",
        IllegalStateException.class, () -> AtomicNandOps.addr(null, 1L, 0L));
    refuses("addr-refuses-pure",
        IllegalStateException.class, () -> AtomicNandOps.addr(Addr.pure(0), 1L, 0L));
    refuses("addr-refuses-static",
        IllegalStateException.class,
        () -> AtomicNandOps.addr(Addr.staticBytes(new byte[8]), 1L, 0L));
    try (NativeSegment segment = new NativeSegment(8)) {
      refuses("addr-refuses-short-span",
          IndexOutOfBoundsException.class,
          () -> AtomicNandOps.addr(segment.addr(5), 1L, 0L));
      refuses("addr-refuses-negative-token",
          IndexOutOfBoundsException.class,
          () -> AtomicNandOps.addr(segment.addr(-1), 1L, 0L));
    }
    try (NativeSegment wide = new NativeSegment(16)) {
      refuses("addr-refuses-unaligned-token",
          IndexOutOfBoundsException.class,
          () -> AtomicNandOps.addr(wide.addr(4), 1L, 0L));
    }
    NativeSegment closed = new NativeSegment(8);
    Addr stale = closed.addr(0);
    closed.close();
    refuses("addr-refuses-closed",
        IllegalStateException.class, () -> AtomicNandOps.addr(stale, 1L, 0L));
    NativeSegment readOnly =
        NativeSegment.readOnlyCString(new byte[] {1, 2, 3, 4, 5, 6, 7, 8});
    refuses("addr-refuses-readonly",
        IllegalStateException.class, () -> AtomicNandOps.addr(readOnly.addr(0), 1L, 0L));
  }

  private static void refusalsArray() {
    ByteArray heap = fresh(false, 32);
    ByteArray pinned = fresh(true, 32);
    refuses("array-refuses-null",
        IllegalArgumentException.class, () -> AtomicNandOps.array(null, 0, 1L, 0L));
    refuses("array-refuses-non-bytearray",
        IllegalArgumentException.class, () -> AtomicNandOps.array("x", 0, 1L, 0L));
    refuses("array-refuses-frozen-heap",
        IllegalStateException.class,
        () -> AtomicNandOps.array(ByteArrayOps.freeze(heap), 0, 1L, 0L));
    refuses("array-refuses-frozen-pinned",
        IllegalStateException.class,
        () -> AtomicNandOps.array(ByteArrayOps.freeze(pinned), 0, 1L, 0L));
    refuses("array-refuses-negative-index",
        IndexOutOfBoundsException.class, () -> AtomicNandOps.array(heap, -1, 1L, 0L));
    refuses("array-refuses-index-overflow",
        IndexOutOfBoundsException.class,
        () -> AtomicNandOps.array(heap, Long.MAX_VALUE, 1L, 0L));
    refuses("array-refuses-beyond-logical",
        IndexOutOfBoundsException.class, () -> AtomicNandOps.array(heap, 4, 1L, 0L));
  }

  // --- Lifted-cell intersection (F-STAB mirror of NarrowAddrCasCheck). ---

  private static void liftedAddr(String name, long cellAt) {
    try (NativeSegment segment = new NativeSegment(32)) {
      var memory = segment.segment();
      long live = 0x123456789ABCDEF0L;
      memory.set(ValueLayout.JAVA_LONG, 8, live);
      StableTable.StablePtr carrier = StableTable.RUNTIME.mkPtr(new Object());
      try {
        segment.setLiftedCells(new NativeSegment.StablePtrCellTable(
            Map.of(cellAt, new NativeSegment.StablePtrCell(carrier))));
        refuses(name, IllegalStateException.class,
            () -> AtomicNandOps.addr(segment.addr(8), 0x0F0F0F0F0F0F0F0FL, live));
        check(name + "-raw-bytes-unchanged",
            memory.get(ValueLayout.JAVA_LONG, 8) == live, "drift");
      } finally {
        segment.setLiftedCells(null);
        StableTable.RUNTIME.free(carrier.id);
      }
    }
  }

  private static void liftedAddrEndAdjacent() {
    try (NativeSegment segment = new NativeSegment(16)) {
      var memory = segment.segment();
      long live = 0x123456789ABCDEF0L;
      long operand = 0x0F0F0F0F0F0F0F0FL;
      memory.set(ValueLayout.JAVA_LONG, 8, live);
      StableTable.StablePtr carrier = StableTable.RUNTIME.mkPtr(new Object());
      try {
        segment.setLiftedCells(new NativeSegment.StablePtrCellTable(
            Map.of(0L, new NativeSegment.StablePtrCell(carrier))));
        long witness = AtomicNandOps.addr(segment.addr(8), operand, live);
        check("addr-lifted-end-adjacent-witness", witness == live, "witness=" + witness);
        check("addr-lifted-end-adjacent-store",
            memory.get(ValueLayout.JAVA_LONG, 8) == ~(live & operand), "drift");
      } finally {
        segment.setLiftedCells(null);
        StableTable.RUNTIME.free(carrier.id);
      }
    }
  }

  // --- Witness-seeded contention (NarrowAddrCasCheck skeleton). ---

  private static boolean stopWorkers(Thread first, Thread second, CountDownLatch start)
      throws InterruptedException {
    start.countDown();
    first.interrupt();
    second.interrupt();
    first.join(1_000);
    second.join(1_000);
    return !first.isAlive() && !second.isAlive();
  }

  private static void contentionAddr() throws InterruptedException {
    final int perThread = 200;
    final long init = 0x123456789ABCDEF0L;
    // Operand -1 complements: new = ~(old & -1) = ~old. Exactly 2*perThread
    // successes (even) restore the init, so success counts and the final
    // value are both deterministic.
    try (NativeSegment segment = new NativeSegment(8)) {
      Addr addr = segment.addr(0);
      segment.segment().set(ValueLayout.JAVA_LONG, 0, init);
      CountDownLatch ready = new CountDownLatch(2);
      CountDownLatch start = new CountDownLatch(1);
      AtomicInteger successes = new AtomicInteger();
      AtomicReference<Throwable> failure = new AtomicReference<>();
      Runnable worker = () -> {
        ready.countDown();
        try {
          if (!start.await(2, TimeUnit.SECONDS)) {
            throw new AssertionError("contention start timed out");
          }
          int completed = 0;
          int attempts = 0;
          long expected = init;
          while (completed < perThread && attempts < 100_000) {
            if (Thread.currentThread().isInterrupted()) {
              throw new InterruptedException("NAND worker interrupted");
            }
            attempts++;
            long witness = AtomicNandOps.addr(addr, -1L, expected);
            if (witness == expected) {
              completed++;
              successes.incrementAndGet();
              expected = ~(expected & -1L);
            } else {
              expected = witness;
            }
          }
          if (completed != perThread) {
            throw new AssertionError("bounded attempts exhausted at " + completed);
          }
        } catch (Throwable thrown) {
          failure.compareAndSet(null, thrown);
        }
      };
      Thread first = new Thread(worker, "atomic-nand-addr-1");
      Thread second = new Thread(worker, "atomic-nand-addr-2");
      first.setDaemon(true);
      second.setDaemon(true);
      first.start();
      second.start();
      try {
        if (!ready.await(2, TimeUnit.SECONDS)) {
          if (!stopWorkers(first, second, start)) {
            throw new AssertionError("NAND workers did not stop after readiness timeout");
          }
          throw new AssertionError("workers did not become ready");
        }
        start.countDown();
        first.join(5_000);
        second.join(5_000);
        if (first.isAlive() || second.isAlive()) {
          if (!stopWorkers(first, second, start)) {
            throw new AssertionError("NAND workers exceeded bounded join and failed cleanup");
          }
          throw new AssertionError("NAND workers exceeded bounded join");
        }
      } catch (InterruptedException interrupted) {
        if (!stopWorkers(first, second, start)) {
          interrupted.addSuppressed(new AssertionError("interrupted NAND workers failed cleanup"));
        }
        Thread.currentThread().interrupt();
        throw interrupted;
      }
      if (failure.get() != null) {
        throw new AssertionError("NAND worker failed", failure.get());
      }
      check("addr-contention-exact-successes",
          successes.get() == perThread * 2, "successes=" + successes.get());
      check("addr-contention-final-value",
          segment.segment().get(ValueLayout.JAVA_LONG, 0) == init, "drift");
    }
  }

  private static void contentionArrayPinned() throws InterruptedException {
    final int perThread = 200;
    final long init = 0x0FEDCBA987654321L;
    ByteArray a = fresh(true, 8);
    ByteArrayOps.atomicWriteWord(a, 0, init);
    CountDownLatch ready = new CountDownLatch(2);
    CountDownLatch start = new CountDownLatch(1);
    AtomicInteger successes = new AtomicInteger();
    AtomicReference<Throwable> failure = new AtomicReference<>();
    Runnable worker = () -> {
      ready.countDown();
      try {
        if (!start.await(2, TimeUnit.SECONDS)) {
          throw new AssertionError("contention start timed out");
        }
        int completed = 0;
        int attempts = 0;
        long expected = init;
        while (completed < perThread && attempts < 100_000) {
          if (Thread.currentThread().isInterrupted()) {
            throw new InterruptedException("NAND worker interrupted");
          }
          attempts++;
          long witness = AtomicNandOps.array(a, 0, -1L, expected);
          if (witness == expected) {
            completed++;
            successes.incrementAndGet();
            expected = ~(expected & -1L);
          } else {
            expected = witness;
          }
        }
        if (completed != perThread) {
          throw new AssertionError("bounded attempts exhausted at " + completed);
        }
      } catch (Throwable thrown) {
        failure.compareAndSet(null, thrown);
      }
    };
    Thread first = new Thread(worker, "atomic-nand-array-1");
    Thread second = new Thread(worker, "atomic-nand-array-2");
    first.setDaemon(true);
    second.setDaemon(true);
    first.start();
    second.start();
    try {
      if (!ready.await(2, TimeUnit.SECONDS)) {
        if (!stopWorkers(first, second, start)) {
          throw new AssertionError("NAND workers did not stop after readiness timeout");
        }
        throw new AssertionError("workers did not become ready");
      }
      start.countDown();
      first.join(5_000);
      second.join(5_000);
      if (first.isAlive() || second.isAlive()) {
        if (!stopWorkers(first, second, start)) {
          throw new AssertionError("NAND workers exceeded bounded join and failed cleanup");
        }
        throw new AssertionError("NAND workers exceeded bounded join");
      }
    } catch (InterruptedException interrupted) {
      if (!stopWorkers(first, second, start)) {
        interrupted.addSuppressed(new AssertionError("interrupted NAND workers failed cleanup"));
      }
      Thread.currentThread().interrupt();
      throw interrupted;
    }
    if (failure.get() != null) {
      throw new AssertionError("NAND worker failed", failure.get());
    }
    check("array-contention-exact-successes",
        successes.get() == perThread * 2, "successes=" + successes.get());
    check("array-contention-final-value",
        ByteArrayOps.atomicReadWord(a, 0) == init, "drift");
  }

  public static void main(String[] args) throws Exception {
    seam(AtomicNandOps.class, "addr", long.class, Addr.class, long.class, long.class);
    seam(AtomicNandOps.class, "array", long.class,
        Object.class, long.class, long.class, long.class);
    addrTruth();
    addrLossSingleShot();
    arrayTruth("heap", false);
    arrayTruth("pinned", true);
    arrayLossSingleShot("heap", false);
    arrayLossSingleShot("pinned", true);
    arrayIndexWords("heap", false);
    arrayIndexWords("pinned", true);
    arrayAdjacent("heap", false);
    arrayAdjacent("pinned", true);
    refusalsAddr();
    refusalsArray();
    liftedAddr("addr-lifted-exact", 8);
    liftedAddr("addr-lifted-partial", 15);
    liftedAddrEndAdjacent();
    contentionAddr();
    contentionArrayPinned();
    if (!FAILURES.isEmpty()) {
      System.out.println("failed: " + FAILURES);
      System.exit(1);
    }
    System.out.println("atomic-nand-checks " + passed);
  }
}
