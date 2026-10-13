// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.lang.reflect.Method;
import java.lang.reflect.Modifier;
import java.util.ArrayList;
import java.util.List;
import java.util.SplittableRandom;
import java.util.concurrent.atomic.AtomicBoolean;
import java.util.concurrent.atomic.AtomicLong;
import java.util.concurrent.atomic.AtomicReference;

/**
 * Word/32/64 atomic checks (Goal 0024 / ADR 0022): ten-op heap/pinned
 * positives (witnesses/fail/wrap/index32/frozen/aliases/alignment/bounds)
 * plus the BA-L1/2/3/5/6/8/S2/S3 litmus suite and chronological BA-L7.
 *
 * <p>Hand-rolled harness discipline (no jcstress): one frozen master seed
 * with derived per-litmus streams, N&gt;=1000 operations per concurrency
 * litmus, zero forbidden outcomes, and retained must-fail plants (a split-copy
 * plant that must lose conservation, scripted forbidden outcomes through the
 * real detector predicates, and a report-only plain-SB probe) proving the
 * detectors bite. Litmus sections run sequentially (one heavy at a time).
 */
public final class ByteArrayAtomicCheck {
  private ByteArrayAtomicCheck() {}

  /** Frozen master seed; per-litmus streams derive deterministically. */
  private static final long BASE_SEED = 0x24A70C11L;

  private static int passed = 0;

  private static void check(String name, boolean ok) {
    if (!ok) {
      throw new AssertionError(name);
    }
    passed++;
    System.out.println("ok atomic: " + name);
  }

  private static void check(String name, boolean ok, String detail) {
    if (!ok) {
      throw new AssertionError(name + ": " + detail);
    }
    passed++;
    System.out.println("ok atomic: " + name + " [" + detail + "]");
  }

  private static void refuses(
      String name, Class<? extends RuntimeException> type, Runnable action) {
    try {
      action.run();
    } catch (RuntimeException e) {
      check(name, type.isInstance(e), e.toString());
      return;
    }
    throw new AssertionError(name + ": accepted");
  }

  /** Start daemon workers, join with a loud timeout, rethrow first failure. */
  private static void runWorkers(String name, Runnable... bodies) {
    AtomicReference<Throwable> failure = new AtomicReference<>();
    Thread[] workers = new Thread[bodies.length];
    for (int i = 0; i < bodies.length; i++) {
      final int at = i;
      workers[i] = new Thread(() -> {
        try {
          bodies[at].run();
        } catch (Throwable e) {
          failure.compareAndSet(null, e);
        }
      }, name + "-" + at);
      workers[i].setDaemon(true);
      workers[i].start();
    }
    for (Thread worker : workers) {
      try {
        worker.join(30_000);
      } catch (InterruptedException e) {
        Thread.currentThread().interrupt();
        throw new AssertionError(name + ": join interrupted", e);
      }
      if (worker.isAlive()) {
        throw new AssertionError(name + ": worker stuck");
      }
    }
    if (failure.get() != null) {
      throw new AssertionError(name + ": worker failed", failure.get());
    }
  }

  private static ByteArray fresh(boolean pinned, int cap) {
    return pinned ? ByteArrayOps.newPinnedByteArray(cap) : ByteArrayOps.newByteArray(cap);
  }

  // --- Exact ten-entry seam (ADR 0022 D4 descriptors). ---

  private static void seam(
      Class<?> owner, String name, Class<?> ret, Class<?>... params) throws Exception {
    Method m = owner.getMethod(name, params);
    boolean exact = m.getReturnType() == ret
        && Modifier.isPublic(m.getModifiers())
        && (owner == ByteArrayOps.class) == Modifier.isStatic(m.getModifiers());
    check("seam " + owner.getSimpleName() + "." + name, exact, m.toString());
  }

  private static void seamDescriptors() throws Exception {
    seam(ByteArray.class, "atomicReadWord", long.class, int.class);
    seam(ByteArray.class, "atomicWriteWord", void.class, int.class, long.class);
    seam(ByteArray.class, "casWord", long.class, int.class, long.class, long.class);
    seam(ByteArray.class, "casInt32", int.class, int.class, int.class, int.class);
    seam(ByteArray.class, "casInt64", long.class, int.class, long.class, long.class);
    seam(ByteArray.class, "fetchAddWord", long.class, int.class, long.class);
    seam(ByteArray.class, "fetchSubWord", long.class, int.class, long.class);
    seam(ByteArray.class, "fetchAndWord", long.class, int.class, long.class);
    seam(ByteArray.class, "fetchOrWord", long.class, int.class, long.class);
    seam(ByteArray.class, "fetchXorWord", long.class, int.class, long.class);
    seam(ByteArrayOps.class, "atomicReadWord", long.class, Object.class, long.class);
    seam(ByteArrayOps.class, "atomicWriteWord", void.class,
        Object.class, long.class, long.class);
    seam(ByteArrayOps.class, "casWord", long.class,
        Object.class, long.class, long.class, long.class);
    seam(ByteArrayOps.class, "casInt32", long.class,
        Object.class, long.class, long.class, long.class);
    seam(ByteArrayOps.class, "casInt64", long.class,
        Object.class, long.class, long.class, long.class);
    seam(ByteArrayOps.class, "fetchAddWord", long.class, Object.class, long.class, long.class);
    seam(ByteArrayOps.class, "fetchSubWord", long.class, Object.class, long.class, long.class);
    seam(ByteArrayOps.class, "fetchAndWord", long.class, Object.class, long.class, long.class);
    seam(ByteArrayOps.class, "fetchOrWord", long.class, Object.class, long.class, long.class);
    seam(ByteArrayOps.class, "fetchXorWord", long.class, Object.class, long.class, long.class);
  }

  /** Narrow 8/16-bit CAS and Nand are refused by absence (ADR 0022 D5). */
  private static void noNarrowSeam() {
    String[] refused = {
      "casInt8", "casInt16", "casInt8Array", "casInt16Array",
      "fetchNandWord", "fetchNandIntArray",
    };
    List<String> names = new ArrayList<>();
    for (Method m : ByteArray.class.getMethods()) {
      names.add(m.getName());
    }
    for (Method m : ByteArrayOps.class.getMethods()) {
      names.add(m.getName());
    }
    for (String n : refused) {
      check("refused " + n, !names.contains(n));
    }
    check("refused *Nand*", names.stream().noneMatch(n -> n.contains("Nand")));
  }

  // --- Ten-op positives, per representation. ---

  private static void positiveReadWrite(String rep, boolean pinned) {
    ByteArray a = fresh(pinned, 64);
    a.atomicWriteWord(0, 0x123456789ABCDEF0L);
    a.atomicWriteWord(8, -1L);
    a.atomicWriteWord(56, 1L);
    check(rep + " rw word lanes",
        a.atomicReadWord(0) == 0x123456789ABCDEF0L
            && a.atomicReadWord(8) == -1L
            && a.atomicReadWord(56) == 1L);
    ByteArrayOps.atomicWriteWord(a, 2, 0x0BADF00DL);
    check(rep + " ops lanes",
        ByteArrayOps.atomicReadWord(a, 2) == 0x0BADF00DL
            && a.atomicReadWord(16) == 0x0BADF00DL
            && a.readInt64(16) == 0x0BADF00DL);
  }

  private static void positiveCas(String rep, boolean pinned) {
    ByteArray a = fresh(pinned, 64);
    check(rep + " casWord witness-0",
        a.casWord(0, 0L, 0x11L) == 0L && a.atomicReadWord(0) == 0x11L);
    check(rep + " casWord fail keeps value",
        a.casWord(0, 0L, 0x22L) == 0x11L && a.atomicReadWord(0) == 0x11L);
    check(rep + " casWord success swaps",
        a.casWord(0, 0x11L, 0x22L) == 0x11L && a.atomicReadWord(0) == 0x22L);
    check(rep + " casInt64 witness",
        a.casInt64(8, 0L, -5L) == 0L && a.atomicReadWord(8) == -5L);
    check(rep + " ops casWord lane",
        ByteArrayOps.casWord(a, 1, -5L, 7L) == -5L
            && a.atomicReadWord(8) == 7L);
    check(rep + " ops casInt64 lane",
        ByteArrayOps.casInt64(a, 1, 0L, 9L) == 7L && a.atomicReadWord(8) == 7L);
  }

  private static void positiveCasInt32(String rep, boolean pinned) {
    ByteArray a = fresh(pinned, 64);
    check(rep + " casInt32 fresh",
        a.casInt32(0, 0, 5) == 0 && a.atomicReadWord(0) == 5L);
    a.atomicWriteWord(8, 0x1122334455667788L);
    check(rep + " casInt32 low half",
        a.casInt32(8, 0x55667788, 0xAABBCCDD) == 0x55667788
            && a.atomicReadWord(8) == 0x11223344AABBCCDDL);
    check(rep + " casInt32 high half",
        a.casInt32(12, 0x11223344, 1) == 0x11223344
            && a.atomicReadWord(8) == 0x00000001AABBCCDDL);
    check(rep + " casInt32 fail witness",
        a.casInt32(8, 0, 0) == 0xAABBCCDD
            && a.atomicReadWord(8) == 0x00000001AABBCCDDL);
    // Object/long lanes: element index, low-32 inputs, sign-extended witness.
    ByteArray b = fresh(pinned, 64);
    check(rep + " ops casInt32 low32 in",
        ByteArrayOps.casInt32(b, 0, 0L, -1L) == 0L
            && b.readInt32(0) == -1);
    check(rep + " ops casInt32 sign-extended witness",
        ByteArrayOps.casInt32(b, 0, 0x1FFFFFFFFL, 0L) == -1L
            && b.readInt32(0) == 0);
    ByteArrayOps.casInt32(b, 1, 0L, 0xFF00000005L);
    check(rep + " ops casInt32 index lane",
        b.readInt32(4) == 5 && b.atomicReadWord(0) == 0x0000000500000000L);
  }

  private static void positiveFetchWrap(String rep, boolean pinned) {
    ByteArray a = fresh(pinned, 64);
    a.atomicWriteWord(16, Long.MAX_VALUE);
    check(rep + " fetchAdd wrap witness",
        a.fetchAddWord(16, 1L) == Long.MAX_VALUE
            && a.atomicReadWord(16) == Long.MIN_VALUE);
    a.atomicWriteWord(16, 0L);
    check(rep + " fetchSub underflow",
        a.fetchSubWord(16, 1L) == 0L && a.atomicReadWord(16) == -1L);
    a.atomicWriteWord(16, 0L);
    check(rep + " fetchSub MIN_VALUE",
        a.fetchSubWord(16, Long.MIN_VALUE) == 0L
            && a.atomicReadWord(16) == Long.MIN_VALUE);
    a.atomicWriteWord(16, 0L);
    check(rep + " ops fetchSub MIN_VALUE",
        ByteArrayOps.fetchSubWord(a, 2, Long.MIN_VALUE) == 0L
            && a.atomicReadWord(16) == Long.MIN_VALUE);
    check(rep + " ops fetchAdd lane",
        ByteArrayOps.fetchAddWord(a, 2, 1L) == Long.MIN_VALUE
            && a.atomicReadWord(16) == Long.MIN_VALUE + 1);
  }

  private static void positiveFetchBits(String rep, boolean pinned) {
    ByteArray a = fresh(pinned, 64);
    a.atomicWriteWord(24, 0b1100L);
    check(rep + " fetchAnd truth",
        a.fetchAndWord(24, 0b1010L) == 0b1100L && a.atomicReadWord(24) == 0b1000L);
    check(rep + " fetchOr truth",
        a.fetchOrWord(24, 0b0111L) == 0b1000L && a.atomicReadWord(24) == 0b1111L);
    check(rep + " fetchXor truth",
        a.fetchXorWord(24, 0b1010L) == 0b1111L && a.atomicReadWord(24) == 0b0101L);
    a.atomicWriteWord(32, 0xF0F0F0F0F0F0F0F0L);
    check(rep + " ops fetch lanes",
        ByteArrayOps.fetchAndWord(a, 4, 0xFF00FF00FF00FF00L) == 0xF0F0F0F0F0F0F0F0L
            && ByteArrayOps.fetchOrWord(a, 4, 0x0000FFFF0000FFFFL)
                == 0xF000F000F000F000L
            && ByteArrayOps.fetchXorWord(a, 4, 0xFFFFFFFFFFFFFFFFL)
                == 0xF000FFFFF000FFFFL
            && a.atomicReadWord(32) == 0x0FFF00000FFF0000L);
  }

  private static void positiveFrozen(String rep, boolean pinned) {
    ByteArray f = fresh(pinned, 64).freeze();
    refuses(rep + " frozen atomicReadWord", IllegalStateException.class,
        () -> f.atomicReadWord(0));
    refuses(rep + " frozen atomicWriteWord", IllegalStateException.class,
        () -> f.atomicWriteWord(0, 1L));
    refuses(rep + " frozen casWord", IllegalStateException.class,
        () -> f.casWord(0, 0L, 1L));
    refuses(rep + " frozen casInt32", IllegalStateException.class,
        () -> f.casInt32(0, 0, 1));
    refuses(rep + " frozen casInt64", IllegalStateException.class,
        () -> f.casInt64(0, 0L, 1L));
    refuses(rep + " frozen fetchAddWord", IllegalStateException.class,
        () -> f.fetchAddWord(0, 1L));
    refuses(rep + " frozen fetchSubWord", IllegalStateException.class,
        () -> f.fetchSubWord(0, 1L));
    refuses(rep + " frozen fetchAndWord", IllegalStateException.class,
        () -> f.fetchAndWord(0, 1L));
    refuses(rep + " frozen fetchOrWord", IllegalStateException.class,
        () -> f.fetchOrWord(0, 1L));
    refuses(rep + " frozen fetchXorWord", IllegalStateException.class,
        () -> f.fetchXorWord(0, 1L));
    refuses(rep + " frozen ops read", IllegalStateException.class,
        () -> ByteArrayOps.atomicReadWord(f, 0));
    refuses(rep + " frozen ops fetch", IllegalStateException.class,
        () -> ByteArrayOps.fetchAddWord(f, 0, 1L));
  }

  private static void positiveAliases(String rep, boolean pinned) {
    ByteArray m = fresh(pinned, 64);
    ByteArray t = m.freeze().thaw();
    ByteArray f = m.freeze();
    check(rep + " alias fetchAdd shared",
        t.fetchAddWord(0, 41L) == 0L && m.atomicReadWord(0) == 41L);
    check(rep + " alias cas shared",
        m.casWord(0, 41L, 42L) == 41L && t.atomicReadWord(0) == 42L);
    check(rep + " frozen plain sees atomics", f.readInt64(0) == 42L);
    check(rep + " frozen snapshot detached",
        f.payload()[0] == 42 && m.payload()[0] == 42);
  }

  private static void positivePayload(String rep, boolean pinned) {
    ByteArray a = fresh(pinned, 8);
    a.writeInt8(0, (byte) 7);
    a.writeInt8(7, (byte) 9);
    byte[] snap = a.payload();
    check(rep + " payload snapshot length", snap.length == 8);
    check(rep + " payload snapshot bytes", snap[0] == 7 && snap[7] == 9);
    snap[0] = (byte) 99;
    check(rep + " payload writes unsupported",
        a.readInt8(0) == 7 && a.payload()[0] == 7);
    a.shrink(4);
    byte[] shrunk = a.payload();
    check(rep + " payload post-shrink",
        shrunk.length == 8 && shrunk[0] == 7 && shrunk[7] == 0);
  }

  private static void positiveAlignment(String rep, boolean pinned) {
    ByteArray a = fresh(pinned, 64);
    for (int off = 1; off < 8; off++) {
      final int at = off;
      refuses(rep + " unaligned read @" + at, IndexOutOfBoundsException.class,
          () -> a.atomicReadWord(at));
      refuses(rep + " unaligned write @" + at, IndexOutOfBoundsException.class,
          () -> a.atomicWriteWord(at, 1L));
      refuses(rep + " unaligned casWord @" + at, IndexOutOfBoundsException.class,
          () -> a.casWord(at, 0L, 1L));
      refuses(rep + " unaligned casInt64 @" + at, IndexOutOfBoundsException.class,
          () -> a.casInt64(at, 0L, 1L));
      refuses(rep + " unaligned fetchAdd @" + at, IndexOutOfBoundsException.class,
          () -> a.fetchAddWord(at, 1L));
      refuses(rep + " unaligned fetchSub @" + at, IndexOutOfBoundsException.class,
          () -> a.fetchSubWord(at, 1L));
      refuses(rep + " unaligned fetchAnd @" + at, IndexOutOfBoundsException.class,
          () -> a.fetchAndWord(at, 1L));
      refuses(rep + " unaligned fetchOr @" + at, IndexOutOfBoundsException.class,
          () -> a.fetchOrWord(at, 1L));
      refuses(rep + " unaligned fetchXor @" + at, IndexOutOfBoundsException.class,
          () -> a.fetchXorWord(at, 1L));
    }
    for (int off : new int[] {1, 2, 3, 5, 6, 7}) {
      refuses(rep + " unaligned casInt32 @" + off, IndexOutOfBoundsException.class,
          () -> a.casInt32(off, 0, 1));
    }
    check(rep + " aligned int32 lanes",
        a.casInt32(0, 0, 1) == 0 && a.casInt32(4, 0, 2) == 0
            && a.casInt32(60, 0, 3) == 0
            && a.atomicReadWord(0) == 0x0000000200000001L
            && a.atomicReadWord(56) == 0x0000000300000000L);
    check(rep + " aligned word edge", a.atomicReadWord(56) == 0x0000000300000000L);
  }

  private static void positiveBounds(String rep, boolean pinned) {
    ByteArray a = fresh(pinned, 16);
    refuses(rep + " negative word", IndexOutOfBoundsException.class,
        () -> a.atomicReadWord(-8));
    refuses(rep + " negative int32", IndexOutOfBoundsException.class,
        () -> a.casInt32(-4, 0, 1));
    refuses(rep + " logical-end word", IndexOutOfBoundsException.class,
        () -> a.atomicReadWord(16));
    refuses(rep + " logical-end int32", IndexOutOfBoundsException.class,
        () -> a.casInt32(16, 0, 1));
    refuses(rep + " straddle word", IndexOutOfBoundsException.class,
        () -> a.atomicReadWord(12));
    check(rep + " last aligned word", a.atomicReadWord(8) == 0L);
    a.shrink(8);
    refuses(rep + " shrunk word", IndexOutOfBoundsException.class,
        () -> a.atomicReadWord(8));
    refuses(rep + " shrunk ops word", IndexOutOfBoundsException.class,
        () -> ByteArrayOps.atomicReadWord(a, 1));
    refuses(rep + " ops negative index", IndexOutOfBoundsException.class,
        () -> ByteArrayOps.atomicReadWord(a, -1));
    refuses(rep + " ops multiply overflow", IndexOutOfBoundsException.class,
        () -> ByteArrayOps.atomicReadWord(a, (1L << 62) + 1L));
    try {
      ByteArrayOps.atomicReadWord(a, 1L << 29);
      throw new AssertionError(rep + " ops int-size: accepted");
    } catch (ArithmeticException e) {
      check(rep + " ops int-size ArithmeticException", true);
    }
    try {
      ByteArrayOps.casInt32(a, 1L << 30, 0L, 0L);
      throw new AssertionError(rep + " ops int32 int-size: accepted");
    } catch (ArithmeticException e) {
      check(rep + " ops int32 int-size ArithmeticException", true);
    }
  }

  // --- Litmus detector predicates (shared with the scripted plant). ---

  private static boolean l1Forbidden(long r1, long r2) {
    return r1 == 0 && r2 == 0;
  }

  private static boolean l2Forbidden(long a, long b, long c, long d) {
    return a == 1 && b == 0 && c == 1 && d == 0;
  }

  private static boolean l5Forbidden(long r1, long r2, long fin) {
    if (r1 == 0 && r2 == 0) {
      return true;
    }
    if (fin != 1 && fin != 2) {
      return true;
    }
    return (r1 == 0 && fin != 1) || (r2 == 0 && fin != 2);
  }

  /** BA-L7 chronological step: same epoch continues, or a shrink reset to 0. */
  private static boolean l7StepOk(long prev, long next) {
    return next == prev + 1 || next == 0;
  }

  // --- BA-L1 store-buffering (SC, not acq/rel): N=1000 trials, 0 forbidden. ---

  private static void litmusL1(String rep, boolean pinned) {
    ByteArray cells = fresh(pinned, 16);
    int forbidden = 0;
    for (int t = 0; t < 1000; t++) {
      cells.atomicWriteWord(0, 0L);
      cells.atomicWriteWord(8, 0L);
      final long[] r1 = new long[1];
      final long[] r2 = new long[1];
      runWorkers("BA-L1",
          () -> {
            cells.atomicWriteWord(0, 1L);
            r1[0] = cells.atomicReadWord(8);
          },
          () -> {
            cells.atomicWriteWord(8, 1L);
            r2[0] = cells.atomicReadWord(0);
          });
      if (l1Forbidden(r1[0], r2[0])) {
        forbidden++;
      }
    }
    check("BA-L1 " + rep + " SB zero forbidden (N=1000)", forbidden == 0,
        "forbidden=" + forbidden);
  }

  // --- BA-L2 independent-reads-independent-writes: N=1000, 0 forbidden. ---

  private static void litmusL2(String rep, boolean pinned) {
    ByteArray cells = fresh(pinned, 16);
    int forbidden = 0;
    for (int t = 0; t < 1000; t++) {
      cells.atomicWriteWord(0, 0L);
      cells.atomicWriteWord(8, 0L);
      final long[] a = new long[1];
      final long[] b = new long[1];
      final long[] c = new long[1];
      final long[] d = new long[1];
      runWorkers("BA-L2",
          () -> cells.atomicWriteWord(0, 1L),
          () -> cells.atomicWriteWord(8, 1L),
          () -> {
            a[0] = cells.atomicReadWord(0);
            b[0] = cells.atomicReadWord(8);
          },
          () -> {
            c[0] = cells.atomicReadWord(8);
            d[0] = cells.atomicReadWord(0);
          });
      if (l2Forbidden(a[0], b[0], c[0], d[0])) {
        forbidden++;
      }
    }
    check("BA-L2 " + rep + " IRIW zero forbidden (N=1000)", forbidden == 0,
        "forbidden=" + forbidden);
  }

  // --- BA-L3 fetchAdd conservation: 4x250 = 1000, final exact. ---

  private static void litmusL3(String rep, boolean pinned) {
    ByteArray cell = fresh(pinned, 8);
    runWorkers("BA-L3",
        () -> addLoop(cell, 250),
        () -> addLoop(cell, 250),
        () -> addLoop(cell, 250),
        () -> addLoop(cell, 250));
    check("BA-L3 " + rep + " conservation (N=1000)",
        cell.atomicReadWord(0) == 1000L, "final=" + cell.atomicReadWord(0));
  }

  private static void addLoop(ByteArray cell, int n) {
    for (int k = 0; k < n; k++) {
      cell.fetchAddWord(0, 1L);
    }
  }

  // --- BA-L5 CAS single-winner: N=1000 trials, 0 forbidden. ---

  private static void litmusL5(String rep, boolean pinned) {
    ByteArray cell = fresh(pinned, 8);
    int forbidden = 0;
    for (int t = 0; t < 1000; t++) {
      cellsWrite(cell);
      final long[] r1 = new long[1];
      final long[] r2 = new long[1];
      runWorkers("BA-L5",
          () -> r1[0] = cell.casWord(0, 0L, 1L),
          () -> r2[0] = cell.casWord(0, 0L, 2L));
      long fin = cell.atomicReadWord(0);
      if (l5Forbidden(r1[0], r2[0], fin)) {
        forbidden++;
      }
    }
    check("BA-L5 " + rep + " single-winner zero forbidden (N=1000)",
        forbidden == 0, "forbidden=" + forbidden);
  }

  private static void cellsWrite(ByteArray cell) {
    cell.atomicWriteWord(0, 0L);
  }

  // --- BA-L6 migration integrity: adds concurrent with materialization,
  // --- shrink/grow and realloc; final exact (N=1000 adds). ---

  private static void litmusL6(String rep, boolean pinned, SplittableRandom seed) {
    ByteArray cell = fresh(pinned, 64);
    // Pinned arrays start unmaterialized so T5's first contents call races
    // the adders through the materialization copy (A2.2); shrink/grow
    // cycles exercise in-place realloc (A2.4) while word 0 stays live.
    runWorkers("BA-L6",
        () -> addLoop(cell, 250),
        () -> addLoop(cell, 250),
        () -> addLoop(cell, 250),
        () -> addLoop(cell, 250),
        () -> migrateLoop(cell, pinned, new SplittableRandom(seed.nextLong())));
    check("BA-L6 " + rep + " migration conservation (N=1000)",
        cell.atomicReadWord(0) == 1000L && cell.length() == 64,
        "final=" + cell.atomicReadWord(0) + " len=" + cell.length());
  }

  private static void migrateLoop(ByteArray cell, boolean pinned, SplittableRandom pace) {
    for (int c = 0; c < 50; c++) {
      if (pinned) {
        ByteArrayOps.mutableByteArrayContents(cell);
        cell.pin();
      }
      cell.shrink(8);
      cell.resize(64);
      if (c % 10 == 9) {
        ByteArray grown = cell.resize(128);
        if (grown == cell || cell.length() != 64) {
          throw new AssertionError("BA-L6 realloc shape");
        }
      }
      for (int s = 0, n = pace.nextInt(8); s < n; s++) {
        Thread.onSpinWait();
      }
    }
  }

  // --- BA-L8 mixed-width: word fetchAdd vs int32 CAS-loop increments. ---

  private static void litmusL8(String rep, boolean pinned) {
    ByteArray cell = fresh(pinned, 8);
    runWorkers("BA-L8",
        () -> addLoop(cell, 500),
        () -> cas32Loop(cell, 500));
    check("BA-L8 " + rep + " mixed-width conservation (N=1000)",
        cell.atomicReadWord(0) == 1000L, "final=" + cell.atomicReadWord(0));
  }

  private static void cas32Loop(ByteArray cell, int n) {
    for (int k = 0; k < n; k++) {
      int spins = 0;
      for (;;) {
        int lo = (int) cell.atomicReadWord(0);
        if (cell.casInt32(0, lo, lo + 1) == lo) {
          break;
        }
        if (++spins > 100_000) {
          throw new AssertionError("BA-L8 int32 CAS livelock");
        }
      }
    }
  }

  // --- BA-S2 frozen/alias: refusal + join-ordered same-copy observation. ---

  private static void litmusS2(String rep, boolean pinned) {
    ByteArray m = fresh(pinned, 64);
    ByteArray f = m.freeze();
    refuses("BA-S2 " + rep + " frozen write refuses", IllegalStateException.class,
        () -> f.atomicWriteWord(0, 1L));
    refuses("BA-S2 " + rep + " frozen read refuses", IllegalStateException.class,
        () -> f.atomicReadWord(0));
    refuses("BA-S2 " + rep + " frozen cas refuses", IllegalStateException.class,
        () -> f.casWord(0, 0L, 1L));
    refuses("BA-S2 " + rep + " frozen int32 refuses", IllegalStateException.class,
        () -> f.casInt32(0, 0, 1));
    runWorkers("BA-S2",
        () -> addLoop(m, 500),
        () -> addLoop(m, 500));
    check("BA-S2 " + rep + " frozen plain sees joined adds",
        f.readInt64(0) == 1000L && m.atomicReadWord(0) == 1000L,
        "frozen=" + f.readInt64(0));
  }

  // --- BA-S3 bounds/negative + every atomic once at lane 0, both reps. ---

  private static void litmusS3(String rep, boolean pinned) {
    ByteArray a = fresh(pinned, 64);
    // No IllegalStateException/UnsupportedOperationException on any valid
    // lane of either representation; any other throw is a loud failure.
    try {
      a.atomicWriteWord(0, 10L);
      check("BA-S3 " + rep + " all ten at lane 0",
          a.atomicReadWord(0) == 10L
              && a.casWord(0, 10L, 20L) == 10L
              && a.casInt64(0, 20L, 30L) == 20L
              && a.casInt32(0, 30, 40) == 30
              && a.atomicReadWord(0) == 40L
              && a.fetchAddWord(0, 5L) == 40L
              && a.fetchSubWord(0, 5L) == 45L
              && a.fetchAndWord(0, 0xFL) == 40L
              && a.fetchOrWord(0, 0x30L) == 8L
              && a.fetchXorWord(0, 0x3FL) == 0x38L
              && a.atomicReadWord(0) == 0x07L);
      ByteArray b = fresh(pinned, 64);
      ByteArrayOps.atomicWriteWord(b, 0, 3L);
      check("BA-S3 " + rep + " ops ten at index 0",
          ByteArrayOps.atomicReadWord(b, 0) == 3L
              && ByteArrayOps.casWord(b, 0, 3L, 4L) == 3L
              && ByteArrayOps.casInt64(b, 0, 4L, 5L) == 4L
              && ByteArrayOps.casInt32(b, 0, 5L, 6L) == 5L
              && ByteArrayOps.fetchAddWord(b, 0, 1L) == 6L
              && ByteArrayOps.fetchSubWord(b, 0, 1L) == 7L
              && ByteArrayOps.fetchAndWord(b, 0, 6L) == 6L
              && ByteArrayOps.fetchOrWord(b, 0, 1L) == 6L
              && ByteArrayOps.fetchXorWord(b, 0, 7L) == 7L
              && b.atomicReadWord(0) == 0L);
    } catch (IllegalStateException | UnsupportedOperationException e) {
      throw new AssertionError("BA-S3 " + rep + " valid lane fault: " + e, e);
    }
    refuses("BA-S3 " + rep + " negative offset", IndexOutOfBoundsException.class,
        () -> a.atomicReadWord(-8));
    refuses("BA-S3 " + rep + " negative lane", IndexOutOfBoundsException.class,
        () -> ByteArrayOps.fetchAddWord(a, -1, 1L));
    refuses("BA-S3 " + rep + " overflow lane", IndexOutOfBoundsException.class,
        () -> ByteArrayOps.casWord(a, (1L << 62) + 1L, 0L, 0L));
    refuses("BA-S3 " + rep + " beyond logical", IndexOutOfBoundsException.class,
        () -> a.fetchAddWord(64, 1L));
  }

  // --- BA-L7 chronological shrink accounting (N=1000 adds). ---
  //
  // T1 fetchAdds the last word while T2 cycles shrink(56)/resize(64). Each
  // op wholly precedes a shrink or sees the new length (A3.1): consecutive
  // T1 successes in one epoch observe exact consecutive old-values (only T1
  // writes), and any shrink between them resets the cell to exactly 0. The
  // pass criterion is chronological per-op accounting -- never "final equals
  // all historical successes", which destructive zeroing legitimately breaks.

  private static void litmusL7(String rep, boolean pinned, SplittableRandom seed) {
    boolean evidenced = false;
    for (int attempt = 0; attempt < 3 && !evidenced; attempt++) {
      evidenced = litmusL7Attempt(
          rep, pinned, attempt, new SplittableRandom(seed.nextLong()));
    }
    check("BA-L7 " + rep + " shrink race evidenced", evidenced);
  }

  private static boolean litmusL7Attempt(
      String rep, boolean pinned, int attempt, SplittableRandom pace) {
    ByteArray cell = fresh(pinned, 64);
    List<Long> succ = new ArrayList<>();
    final long[] iobe = new long[1];
    AtomicBoolean done = new AtomicBoolean(false);
    AtomicLong cycles = new AtomicLong(0);
    Thread churn = new Thread(() -> {
      long c = 0;
      do {
        cell.shrink(56);
        cell.resize(64);
        c++;
        for (int s = 0, n = pace.nextInt(8); s < n; s++) {
          Thread.onSpinWait();
        }
      } while (!done.get() || c < 50);
      cycles.set(c);
    }, "BA-L7-churn");
    churn.setDaemon(true);
    churn.start();
    runWorkers("BA-L7-add",
        () -> {
          for (int k = 0; k < 1000; k++) {
            try {
              succ.add(cell.fetchAddWord(56, 1L));
            } catch (IndexOutOfBoundsException expected) {
              iobe[0]++;
            }
          }
          done.set(true);
        });
    try {
      churn.join(30_000);
    } catch (InterruptedException e) {
      Thread.currentThread().interrupt();
      throw new AssertionError("BA-L7 join interrupted", e);
    }
    check("BA-L7 " + rep + " churn joined", !churn.isAlive());
    cell.resize(64);
    long fin = cell.atomicReadWord(56);
    check("BA-L7 " + rep + " attempt " + attempt + " op census",
        succ.size() + iobe[0] == 1000,
        "succ=" + succ.size() + " iobe=" + iobe[0]);
    int bad = 0;
    int resets = 0;
    for (int j = 1; j < succ.size(); j++) {
      if (succ.get(j) != succ.get(j - 1) + 1) {
        resets++;
      }
      if (!l7StepOk(succ.get(j - 1), succ.get(j))) {
        bad++;
      }
    }
    check("BA-L7 " + rep + " attempt " + attempt + " chronological steps",
        bad == 0, "bad=" + bad + " resets=" + resets);
    boolean tailOk = succ.isEmpty()
        ? fin == 0
        : fin == succ.get(succ.size() - 1) + 1 || fin == 0;
    check("BA-L7 " + rep + " attempt " + attempt + " tail",
        tailOk, "final=" + fin + " cycles=" + cycles.get());
    check("BA-L7 " + rep + " attempt " + attempt + " churn volume",
        cycles.get() >= 50, "cycles=" + cycles.get());
    return iobe[0] > 0 || resets > 0;
  }

  // --- Retained must-fail plants. ---

  /**
   * Split-copy plant (A2.1 shape): two individually-atomic cells behind a
   * racy selector. Both phases join, so each cell is exact, but the
   * canonical cell must LOSE conservation -- proving this suite's
   * conservation accounting bites. A plant that conserves is a broken plant.
   */
  private static void plantSplitLoss() {
    AtomicLong cellA = new AtomicLong(0);
    AtomicLong cellB = new AtomicLong(0);
    AtomicBoolean selectB = new AtomicBoolean(false);
    Runnable adder = () -> {
      for (int k = 0; k < 500; k++) {
        (selectB.get() ? cellB : cellA).getAndIncrement();
      }
    };
    runWorkers("plant-split-1", adder, adder);
    selectB.set(true);
    runWorkers("plant-split-2", adder, adder);
    check("plant split cells accounted",
        cellA.get() == 1000L && cellB.get() == 1000L,
        "A=" + cellA.get() + " B=" + cellB.get());
    check("plant split canonical loses", cellA.get() != 2000L,
        "plant failed to fail: A=" + cellA.get());
  }

  /** Scripted forbidden outcomes through the real detector predicates. */
  private static void plantDetectors() {
    check("plant L1 detector bites",
        l1Forbidden(0, 0) && !l1Forbidden(0, 1)
            && !l1Forbidden(1, 0) && !l1Forbidden(1, 1));
    check("plant L2 detector bites",
        l2Forbidden(1, 0, 1, 0) && !l2Forbidden(1, 1, 1, 1)
            && !l2Forbidden(0, 0, 0, 0));
    check("plant L5 detector bites",
        l5Forbidden(0, 0, 1) && l5Forbidden(5, 6, 0) && l5Forbidden(0, 2, 2)
            && !l5Forbidden(0, 1, 1) && !l5Forbidden(2, 0, 2));
    check("plant L7 detector bites",
        l7StepOk(0, 1) && l7StepOk(41, 42) && l7StepOk(41, 0)
            && !l7StepOk(0, 2) && !l7StepOk(5, 3) && !l7StepOk(0, -1));
  }

  // Report-only plain-SB probe: racy by design, never gated.
  private static int plantX;
  private static int plantY;

  private static void plantPlainSb() {
    int forbidden = 0;
    for (int t = 0; t < 5000; t++) {
      plantX = 0;
      plantY = 0;
      final int[] r1 = new int[1];
      final int[] r2 = new int[1];
      runWorkers("plant-sb",
          () -> {
            plantX = 1;
            r1[0] = plantY;
          },
          () -> {
            plantY = 1;
            r2[0] = plantX;
          });
      if (r1[0] == 0 && r2[0] == 0) {
        forbidden++;
      }
    }
    passed++;
    System.out.println(
        "ok atomic: plant plain-SB diagnostic forbidden=" + forbidden + " (N=5000, ungated)");
  }

  // --- Driver. ---

  private static void positives(String rep, boolean pinned) {
    positiveReadWrite(rep, pinned);
    positiveCas(rep, pinned);
    positiveCasInt32(rep, pinned);
    positiveFetchWrap(rep, pinned);
    positiveFetchBits(rep, pinned);
    positiveFrozen(rep, pinned);
    positiveAliases(rep, pinned);
    positivePayload(rep, pinned);
    positiveAlignment(rep, pinned);
    positiveBounds(rep, pinned);
  }

  public static void main(String[] args) throws Exception {
    SplittableRandom seeds = new SplittableRandom(BASE_SEED);
    long l6Seed = seeds.nextLong();
    long l7Seed = seeds.nextLong();
    System.out.println("atomic seeds: base=" + BASE_SEED
        + " l6=" + l6Seed + " l7=" + l7Seed);
    seamDescriptors();
    noNarrowSeam();
    positives("heap", false);
    positives("pinned", true);
    litmusL1("heap", false);
    litmusL1("pinned", true);
    litmusL2("heap", false);
    litmusL2("pinned", true);
    litmusL3("heap", false);
    litmusL3("pinned", true);
    litmusL5("heap", false);
    litmusL5("pinned", true);
    litmusL6("heap", false, new SplittableRandom(l6Seed));
    litmusL6("pinned", true, new SplittableRandom(l6Seed));
    litmusL8("heap", false);
    litmusL8("pinned", true);
    litmusS2("heap", false);
    litmusS2("pinned", true);
    litmusS3("heap", false);
    litmusS3("pinned", true);
    litmusL7("heap", false, new SplittableRandom(l7Seed));
    litmusL7("pinned", true, new SplittableRandom(l7Seed));
    plantSplitLoss();
    plantDetectors();
    plantPlainSb();
    System.out.println("bytearray atomic checks passed (" + passed + " checks)");
  }
}
