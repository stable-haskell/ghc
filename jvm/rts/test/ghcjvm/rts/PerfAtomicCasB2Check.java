// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.lang.classfile.ClassFile;
import java.lang.classfile.ClassModel;
import java.lang.classfile.CodeElement;
import java.lang.classfile.CodeModel;
import java.lang.classfile.Instruction;
import java.lang.classfile.MethodModel;
import java.lang.management.ManagementFactory;
import java.util.ArrayList;
import java.util.List;
import java.util.concurrent.atomic.AtomicReference;

/**
 * P0 {@code perf-atomic-cas-b2} triad check: the lock-free word/narrow
 * atomic fast lanes (See Note [Atomic seqlock fast lane] in
 * {@link ByteArray}).
 *
 * <p>Covers the exact primop mix the {@code atomic-primops-cas} workload
 * hammers ({@code atomicReadIntArray#}, {@code casIntArray#},
 * {@code fetchAddIntArray#} over a single shared cell) plus every sibling
 * width ({@code casInt32Array#}, {@code casInt64Array#}, {@code
 * casInt8Array#}, {@code casInt16Array#}, the fetch family):
 *
 * <ul>
 *   <li>regression: contended CAS-loop + fetch-add + read conservation
 *   (exact sums, zero lost updates), per-thread zero-allocation fast-path
 *   evidence, and the word/narrow cover parity against the exact paths;</li>
 *   <li>positive (+): all element widths (8/16/32/64-bit, heap and pinned),
 *   {@link Long#MIN_VALUE}/{@link Long#MAX_VALUE} wraparound, neighbor
 *   preservation under contention, ABA and single-winner laws;</li>
 *   <li>negative (-): out-of-bounds, negative, overflowed, null,
 *   wrong-type, misaligned, and frozen inputs refuse fail-closed with
 *   identical outcomes on the {@code Object} and typed overloads.</li>
 * </ul>
 *
 * <p>General-purpose and mode-agnostic: synthetic cells and values only, no
 * workload identity, no system properties read (zero flag-sprawl surface).
 * Harness protocol: {@code ok b2-<name>} per leg; any failure prints
 * {@code FAIL b2-<name>} and exits nonzero.
 *
 * <p>Run (both modes):
 * {@code java -Xmx384m -Xverify:all --enable-native-access=ALL-UNNAMED -cp
 * <rts>:<rts-test> ghcjvm.rts.PerfAtomicCasB2Check}, plus the
 * {@code -Xint} variant.
 */
public final class PerfAtomicCasB2Check {
  private PerfAtomicCasB2Check() {}

  private static final List<String> FAILURES = new ArrayList<>();
  private static int passed = 0;

  private static void check(String name, boolean ok, String detail) {
    if (ok) {
      passed++;
      System.out.println("ok b2-" + name);
    } else {
      FAILURES.add(name);
      System.out.println("FAIL b2-" + name + ": " + detail);
    }
  }

  private static void check(String name, boolean ok) {
    check(name, ok, "");
  }

  private static String outcome(Call c) {
    try {
      return "ok:" + c.run();
    } catch (Throwable t) {
      return "ex:" + t.getClass().getName() + ":" + t.getMessage();
    }
  }

  private interface Call {
    long run();
  }

  private static ByteArray cell() {
    return ByteArrayOps.newByteArray(32);
  }

  private static ByteArray cellWith(long v) {
    ByteArray a = cell();
    a.atomicWriteWord(0, v);
    return a;
  }

  private static void sameOutcome(String name, Call a, Call b) {
    String ra = outcome(a);
    String rb = outcome(b);
    check(name, ra.equals(rb), "obj=" + ra + " typed=" + rb);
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
        worker.join(60_000);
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

  // --- Regression: contended trio conservation (the benchmark kernel). ---

  /** One benchmark-shaped round: CAS-loop increment plus one fetch-add. */
  private static void trioRound(ByteArray c) {
    for (;;) {
      long old = c.atomicReadWord(0);
      if (c.casWord(0, old, old + 1) == old) {
        break;
      }
    }
    c.fetchAddWord(0, 1L);
  }

  private static void trioConservation() {
    ByteArray c = ByteArrayOps.newByteArray(8);
    int workers = 8;
    int rounds = 500;
    Thread[] ts = new Thread[workers];
    for (int w = 0; w < workers; w++) {
      ts[w] = new Thread(() -> {
        for (int k = 0; k < rounds; k++) {
          trioRound(c);
        }
      }, "b2-trio-" + w);
      ts[w].setDaemon(true);
    }
    for (Thread t : ts) {
      t.start();
    }
    runJoin("b2-trio", ts);
    check("trio-conservation", c.atomicReadWord(0) == 2L * workers * rounds,
        "final=" + c.atomicReadWord(0));
  }

  private static void runJoin(String name, Thread[] ts) {
    for (Thread t : ts) {
      try {
        t.join(120_000);
      } catch (InterruptedException e) {
        Thread.currentThread().interrupt();
        throw new AssertionError(name + ": join interrupted", e);
      }
      if (t.isAlive()) {
        throw new AssertionError(name + ": worker stuck");
      }
    }
  }

  private static void fetchAddConservation() {
    ByteArray c = ByteArrayOps.newByteArray(8);
    runWorkers("b2-add",
        () -> addLoop(c, 500), () -> addLoop(c, 500),
        () -> addLoop(c, 500), () -> addLoop(c, 500),
        () -> addLoop(c, 500), () -> addLoop(c, 500),
        () -> addLoop(c, 500), () -> addLoop(c, 500));
    check("fetchadd-conservation", c.atomicReadWord(0) == 4000L,
        "final=" + c.atomicReadWord(0));
  }

  private static void addLoop(ByteArray c, int n) {
    for (int k = 0; k < n; k++) {
      c.fetchAddWord(0, 1L);
    }
  }

  private static void casLoopConservation() {
    ByteArray c = ByteArrayOps.newByteArray(8);
    runWorkers("b2-cas",
        () -> casLoop(c, 500), () -> casLoop(c, 500),
        () -> casLoop(c, 500), () -> casLoop(c, 500),
        () -> casLoop(c, 500), () -> casLoop(c, 500),
        () -> casLoop(c, 500), () -> casLoop(c, 500));
    check("cas-conservation", c.atomicReadWord(0) == 4000L,
        "final=" + c.atomicReadWord(0));
  }

  private static void casLoop(ByteArray c, int n) {
    for (int k = 0; k < n; k++) {
      for (;;) {
        long old = c.atomicReadWord(0);
        if (c.casWord(0, old, old + 1) == old) {
          break;
        }
      }
    }
  }

  // --- Regression (INV-QUAL-007): BA-L6 migration conservation. ---
  //
  // The 12d762b74 seqlock replayed mutating stores/RMWs after a failed
  // validation: a stale fetchAdd witness plus concurrent progress is
  // indistinguishable from a dropped effect, so the repair re-applied and
  // conservation read 1018 instead of 1000 (ditto double-CAS witness lies
  // and reordered atomicWrite stores). This leg replays the exact BA-L6
  // race — 4 adders plus a concurrent shrink/resize churn thread — over
  // repeated rounds and every mutating family (fetchAdd/fetchSub/CAS-loop/
  // atomicWrite-store), in both default and -Xint modes (the harness runs
  // this class under both), demanding the exact sum every round.

  /** One BA-L6 churn cycle: in-place shrink/grow, word 0 stays live. */
  private static void migrateChurn(ByteArray cell) {
    for (int c = 0; c < 50; c++) {
      cell.shrink(8);
      cell.resize(64);
      if (c % 10 == 9) {
        ByteArray grown = cell.resize(128);
        if (grown == cell || cell.length() != 64) {
          throw new AssertionError("b2-migration realloc shape");
        }
      }
    }
  }

  private static void subLoop(ByteArray c, int n) {
    for (int k = 0; k < n; k++) {
      c.fetchSubWord(0, 1L);
    }
  }

  private static void writeLoop(ByteArray c, long v, int n) {
    for (int k = 0; k < n; k++) {
      c.atomicWriteWord(0, v);
    }
  }

  private static void migrationConservation() {
    // (+) fetchAdd conservation under churn, 5 rounds: the exact BA-L6 shape.
    for (int round = 0; round < 5; round++) {
      ByteArray cell = ByteArrayOps.newByteArray(64);
      runWorkers("b2-migrate-add",
          () -> addLoop(cell, 250),
          () -> addLoop(cell, 250),
          () -> addLoop(cell, 250),
          () -> addLoop(cell, 250),
          () -> migrateChurn(cell));
      check("migration-conservation", cell.atomicReadWord(0) == 1000L
          && cell.length() == 64,
          "round=" + round + " final=" + cell.atomicReadWord(0)
              + " len=" + cell.length());
    }
    // (+) fetchSub conservation under churn: 1000 - 4x250 == 0 every round.
    for (int round = 0; round < 2; round++) {
      ByteArray cell = ByteArrayOps.newByteArray(64);
      cell.atomicWriteWord(0, 1000L);
      runWorkers("b2-migrate-sub",
          () -> subLoop(cell, 250),
          () -> subLoop(cell, 250),
          () -> subLoop(cell, 250),
          () -> subLoop(cell, 250),
          () -> migrateChurn(cell));
      check("migration-conservation-sub", cell.atomicReadWord(0) == 0L
          && cell.length() == 64,
          "round=" + round + " final=" + cell.atomicReadWord(0)
              + " len=" + cell.length());
    }
    // (+) CAS-loop conservation under churn: 4x250 single-winner increments.
    for (int round = 0; round < 2; round++) {
      ByteArray cell = ByteArrayOps.newByteArray(64);
      runWorkers("b2-migrate-cas",
          () -> casLoop(cell, 250),
          () -> casLoop(cell, 250),
          () -> casLoop(cell, 250),
          () -> casLoop(cell, 250),
          () -> migrateChurn(cell));
      check("migration-conservation-cas", cell.atomicReadWord(0) == 1000L
          && cell.length() == 64,
          "round=" + round + " final=" + cell.atomicReadWord(0)
              + " len=" + cell.length());
    }
    // (+) atomicWrite store coherence under churn: two writers store
    // distinct values concurrently with the churn; the joined final value
    // is exactly one of them (a stale replay would reorder a loser last).
    for (int round = 0; round < 2; round++) {
      ByteArray cell = ByteArrayOps.newByteArray(64);
      runWorkers("b2-migrate-write",
          () -> writeLoop(cell, 0x1111111111111111L, 250),
          () -> writeLoop(cell, 0x2222222222222222L, 250),
          () -> migrateChurn(cell));
      long fin = cell.atomicReadWord(0);
      check("migration-conservation-write",
          (fin == 0x1111111111111111L || fin == 0x2222222222222222L)
              && cell.length() == 64,
          "round=" + round + " final=" + Long.toHexString(fin)
              + " len=" + cell.length());
    }
    // (-) racing OOB lanes refuse fail-closed under churn (never a torn
    // witness or silent success): word 8 is out of bounds while shrunk.
    ByteArray oob = ByteArrayOps.newByteArray(64);
    oob.shrink(8);
    boolean refused = false;
    try {
      oob.fetchAddWord(8, 1L);
    } catch (IndexOutOfBoundsException expected) {
      refused = true;
    }
    check("migration-conservation-oob", refused, "shrunk lane must refuse");
    oob.resize(64);
  }

  private static void narrowNeighborConservation() {
    // Eight int8 lanes in one word, one lane per thread: every lane counts
    // exactly, proving covers preserve neighbors under contention.
    ByteArray c = ByteArrayOps.newByteArray(8);
    runWorkers("b2-narrow",
        () -> narrowLoop(c, 0, 200), () -> narrowLoop(c, 1, 200),
        () -> narrowLoop(c, 2, 200), () -> narrowLoop(c, 3, 200),
        () -> narrowLoop(c, 4, 200), () -> narrowLoop(c, 5, 200),
        () -> narrowLoop(c, 6, 200), () -> narrowLoop(c, 7, 200));
    boolean exact = true;
    for (int lane = 0; lane < 8; lane++) {
      if ((c.readInt8(lane) & 0xFF) != 200) {
        exact = false;
      }
    }
    check("narrow-neighbor-conservation", exact, "lanes=" + lanes(c));
  }

  private static String lanes(ByteArray c) {
    StringBuilder sb = new StringBuilder();
    for (int lane = 0; lane < 8; lane++) {
      if (lane > 0) {
        sb.append(',');
      }
      sb.append(c.readInt8(lane) & 0xFF);
    }
    return sb.toString();
  }

  private static void narrowLoop(ByteArray c, int lane, int n) {
    for (int k = 0; k < n; k++) {
      for (;;) {
        long cur = NarrowByteArrayCasOps.casInt8(c, lane, (byte) k, (byte) (k + 1));
        if (cur == (byte) k) {
          break;
        }
      }
    }
  }

  private static void int32NeighborConservation() {
    // Two int32 lanes in one word, one CAS-loop per lane: the high half
    // survives the low-half hammer and vice versa.
    ByteArray c = ByteArrayOps.newByteArray(8);
    c.atomicWriteWord(0, 0xAABBCCDD00000000L);
    runWorkers("b2-cover",
        () -> cas32Loop(c, 0, 200), () -> cas32Loop(c, 1, 200));
    check("cover-neighbor-conservation",
        c.atomicReadWord(0) == 0xAABBCDA5000000C8L,
        "final=" + Long.toHexString(c.atomicReadWord(0)));
  }

  private static void cas32Loop(ByteArray c, int idx, int n) {
    for (int k = 0; k < n; k++) {
      for (;;) {
        long word = ByteArrayOps.atomicReadWord(c, 0);
        int cur = idx == 0 ? (int) word : (int) (word >>> 32);
        if (ByteArrayOps.casInt32(c, idx, cur, cur + 1) == cur) {
          break;
        }
      }
    }
  }

  // --- Regression: zero-allocation fast paths. ---

  private static final com.sun.management.ThreadMXBean ALLOC_MX =
      (com.sun.management.ThreadMXBean) ManagementFactory.getThreadMXBean();

  private static long allocatedBytes() {
    return ALLOC_MX.getThreadAllocatedBytes(Thread.currentThread().threadId());
  }

  /**
   * True under {@code -Xint}: the interpreter allocates (no inlining,
   * temporary boxes), so the zero-allocation legs are skipped there and
   * pinned by the default-mode run instead. Reads only the standard
   * {@code java.vm.info} property (zero flag-sprawl surface).
   */
  private static boolean interpretedMode() {
    return System.getProperty("java.vm.info", "").contains("interpreted");
  }

  private static void skip(String name, String detail) {
    System.out.println("skip b2-" + name + ": " + detail);
  }

  private static void zeroAllocWord() {
    if (interpretedMode()) {
      skip("zero-alloc-word", "interpreter allocates; pinned by default mode");
      return;
    }
    ByteArray c = ByteArrayOps.newByteArray(8);
    for (int k = 0; k < 200_000; k++) {
      c.atomicReadWord(0);
      c.casWord(0, 0L, 1L);
      c.casWord(0, 1L, 0L);
      c.fetchAddWord(0, 1L);
      c.fetchSubWord(0, 1L);
      c.fetchAndWord(0, 0xFFL);
      c.fetchOrWord(0, 0xFFL);
      c.fetchXorWord(0, 0xFFL);
      c.casInt64(0, 0L, 1L);
      ByteArrayOps.casInt32(c, 0, 0L, 1L);
    }
    long before = allocatedBytes();
    for (int k = 0; k < 500_000; k++) {
      c.atomicReadWord(0);
      c.casWord(0, 0L, 1L);
      c.casWord(0, 1L, 0L);
      c.fetchAddWord(0, 1L);
      c.fetchSubWord(0, 1L);
      c.fetchAndWord(0, 0xFFL);
      c.fetchOrWord(0, 0xFFL);
      c.fetchXorWord(0, 0xFFL);
      c.casInt64(0, 0L, 1L);
      ByteArrayOps.casInt32(c, 0, 0L, 1L);
    }
    check("zero-alloc-word", allocatedBytes() == before,
        "delta=" + (allocatedBytes() - before));
  }

  private static void zeroAllocNarrow() {
    if (interpretedMode()) {
      skip("zero-alloc-narrow", "interpreter allocates; pinned by default mode");
      return;
    }
    ByteArray c = ByteArrayOps.newByteArray(8);
    for (int k = 0; k < 100_000; k++) {
      NarrowByteArrayCasOps.casInt8(c, 0, 0L, 1L);
      NarrowByteArrayCasOps.casInt8(c, 0, 1L, 0L);
      NarrowByteArrayCasOps.casInt16(c, 0, 0L, 1L);
      NarrowByteArrayCasOps.casInt16(c, 0, 1L, 0L);
    }
    long before = allocatedBytes();
    for (int k = 0; k < 200_000; k++) {
      NarrowByteArrayCasOps.casInt8(c, 0, 0L, 1L);
      NarrowByteArrayCasOps.casInt8(c, 0, 1L, 0L);
      NarrowByteArrayCasOps.casInt16(c, 0, 0L, 1L);
      NarrowByteArrayCasOps.casInt16(c, 0, 1L, 0L);
    }
    check("zero-alloc-narrow", allocatedBytes() == before,
        "delta=" + (allocatedBytes() - before));
  }

  private static void zeroAllocContended() {
    if (interpretedMode()) {
      skip("zero-alloc-contended", "interpreter allocates; pinned by default mode");
      return;
    }
    ByteArray c = ByteArrayOps.newByteArray(8);
    int workers = 4;
    long[] deltas = new long[workers];
    runWorkers("b2-alloc-warm",
        () -> mixedLoop(c, 50_000), () -> mixedLoop(c, 50_000),
        () -> mixedLoop(c, 50_000), () -> mixedLoop(c, 50_000));
    AtomicReference<Throwable> failure = new AtomicReference<>();
    Thread[] ts = new Thread[workers];
    for (int w = 0; w < workers; w++) {
      final int at = w;
      ts[w] = new Thread(() -> {
        try {
          long id = Thread.currentThread().threadId();
          long before = ALLOC_MX.getThreadAllocatedBytes(id);
          mixedLoop(c, 100_000);
          deltas[at] = ALLOC_MX.getThreadAllocatedBytes(id) - before;
        } catch (Throwable e) {
          failure.compareAndSet(null, e);
        }
      }, "b2-alloc-" + w);
      ts[w].setDaemon(true);
      ts[w].start();
    }
    runJoin("b2-alloc", ts);
    if (failure.get() != null) {
      throw new AssertionError("b2-alloc: worker failed", failure.get());
    }
    boolean allZero = true;
    for (long d : deltas) {
      if (d != 0L) {
        allZero = false;
      }
    }
    check("zero-alloc-contended", allZero,
        "deltas=" + deltas[0] + "," + deltas[1] + "," + deltas[2] + "," + deltas[3]);
  }

  private static void mixedLoop(ByteArray c, int n) {
    for (int k = 0; k < n; k++) {
      long w;
      do {
        w = c.atomicReadWord(0);
      } while (c.casWord(0, w, w + 1) != w);
      c.fetchAddWord(0, 1L);
    }
  }

  // --- Regression: cover/exact parity. ---

  private static void coverParity() {
    // Heap cells take the lock-free word cover, pinned cells the exact
    // monitor path: witness and effect must agree bit-for-bit.
    long[] words = {
      0L, 1L, -1L, 0x1122334455667788L, Long.MIN_VALUE, Long.MAX_VALUE,
      0x00000001FFFFFFFFL, 0xFFFFFFFF00000000L,
    };
    for (long word : words) {
      for (long lane : new long[] {0L, 1L}) {
        for (long expect : new long[] {0L, 1L, -1L, 0x80000000L, 0x7FFFFFFFL}) {
          final long ff = word;
          final long ll = lane;
          final long ee = expect;
          sameOutcome("cover-parity",
              () -> {
                ByteArray a = cell();
                a.atomicWriteWord(0, ff);
                long wit = ByteArrayOps.casInt32(a, ll, ee, ee + 1);
                return wit | (a.atomicReadWord(0) * 31);
              },
              () -> {
                ByteArray b = ByteArrayOps.newPinnedByteArray(32);
                b.atomicWriteWord(0, ff);
                long wit = ByteArrayOps.casInt32(b, ll, ee, ee + 1);
                return wit | (b.atomicReadWord(0) * 31);
              });
        }
      }
    }
  }

  private static void narrowCoverParity() {
    // Heap lanes take the lock-free word cover, pinned lanes the exact
    // envelope path: lane witness and cell effect must agree bit-for-bit,
    // on wins and on mismatches.
    long[] fills = {0L, -1L, 0x1122334455667788L, 0x00FF00FF00FF00FFL};
    for (long fill : fills) {
      final long ff = fill;
      int lane8 = (int) ((ff >>> 24) & 0xFFL);
      for (int expect8 : new int[] {lane8, lane8 ^ 0xFF}) {
        final int ee = expect8;
        sameOutcome("narrow-cover-parity-8",
            () -> {
              ByteArray a = cell();
              a.atomicWriteWord(0, ff);
              long wit = NarrowByteArrayCasOps.casInt8(a, 3, ee, ee + 1);
              return (wit & 0xFF) | (a.atomicReadWord(0) * 31);
            },
            () -> {
              ByteArray b = ByteArrayOps.newPinnedByteArray(32);
              b.atomicWriteWord(0, ff);
              long wit = NarrowByteArrayCasOps.casInt8(b, 3, ee, ee + 1);
              return (wit & 0xFF) | (b.atomicReadWord(0) * 31);
            });
      }
      int lane16 = (int) ((ff >>> 32) & 0xFFFFL);
      for (int expect16 : new int[] {lane16, lane16 ^ 0xFFFF}) {
        final int ee = expect16;
        sameOutcome("narrow-cover-parity-16",
            () -> {
              ByteArray a = cell();
              a.atomicWriteWord(0, ff);
              long wit = NarrowByteArrayCasOps.casInt16(a, 2, ee, ee + 1);
              return (wit & 0xFFFF) | (a.atomicReadWord(0) * 31);
            },
            () -> {
              ByteArray b = ByteArrayOps.newPinnedByteArray(32);
              b.atomicWriteWord(0, ff);
              long wit = NarrowByteArrayCasOps.casInt16(b, 2, ee, ee + 1);
              return (wit & 0xFFFF) | (b.atomicReadWord(0) * 31);
            });
      }
    }
  }

  // --- Regression: B4 narrow-cover first step ends speculation. ---
  //
  // ADR 0022 D2a: the first heap narrow-cover step (caxInt8/caxInt16)
  // invalidates SP_NO_PIN_OR_SHRINK and drains in-epoch plain stores. The
  // lock-free covers (caxInt8Cover/caxInt16Cover) therefore refuse with
  // CoverDoubt while the guard is live, so the very first heap narrow CAS
  // of each width falls through to the exact step exactly once; steady
  // state keeps winning, mismatching, and preserving neighbors exactly.
  private static void b4NarrowCoverFirstStep() {
    RtsSwitchPoints.resetForTests();
    ByteArray a = ByteArrayOps.newByteArray(8);
    boolean doubt8 = false;
    try {
      a.caxInt8Cover(0, 0, 1);
    } catch (ByteArray.CoverDoubt d) {
      doubt8 = true;
    }
    ByteArray b = ByteArrayOps.newByteArray(8);
    boolean doubt16 = false;
    try {
      b.caxInt16Cover(0, 0, 1);
    } catch (ByteArray.CoverDoubt d) {
      doubt16 = true;
    }
    check("b4-narrow-cover-doubt",
        doubt8 && doubt16 && RtsSwitchPoints.isNoPinOrShrink(),
        "pre-transition covers must refuse without invalidating");
    // The very first heap narrow CAS of each width falls through once,
    // wins, and ends speculation.
    long w8 = NarrowByteArrayCasOps.casInt8(a, 0, 0, 1);
    long w16 = NarrowByteArrayCasOps.casInt16(b, 0, 0, 1);
    check("b4-narrow-cover-transition",
        w8 == 0 && a.readInt8(0) == 1 && w16 == 0 && b.readInt16(0) == 1
            && !RtsSwitchPoints.isNoPinOrShrink(),
        "wit8=" + w8 + " wit16=" + w16);
    // Steady state stays exact: wins, mismatches, neighbor preservation.
    ByteArray c = ByteArrayOps.newByteArray(8);
    long win8 = NarrowByteArrayCasOps.casInt8(c, 0, 0, 0x11);
    long miss8 = NarrowByteArrayCasOps.casInt8(c, 0, 0, 0x22);
    long win16 = NarrowByteArrayCasOps.casInt16(c, 1, 0, 0x3344);
    long miss16 = NarrowByteArrayCasOps.casInt16(c, 1, 0, 1);
    check("b4-narrow-cover-steady",
        win8 == 0 && c.readInt8(0) == (byte) 0x11
            && miss8 == (byte) 0x11 && c.readInt8(0) == (byte) 0x11
            && win16 == 0 && c.readInt16(2) == (short) 0x3344
            && miss16 == (short) 0x3344
            && c.atomicReadWord(0) == 0x0000000033440011L,
        "win8=" + win8 + " miss8=" + miss8
            + " win16=" + win16 + " miss16=" + miss16);
  }

  // --- Positive: widths, wraparound, witnesses. ---

  private static final long[] WITNESS_GRID =
      {0L, 1L, -1L, 7L, 0x123456789ABCDEF0L, Long.MIN_VALUE, Long.MAX_VALUE};

  private static void wordWitnessGrid() {
    for (boolean pinned : new boolean[] {false, true}) {
      ByteArray a = pinned ? ByteArrayOps.newPinnedByteArray(8) : ByteArrayOps.newByteArray(8);
      for (long v : WITNESS_GRID) {
        a.atomicWriteWord(0, v);
        long wit = a.casWord(0, v, v + 1);
        check("word-witness", wit == v && a.atomicReadWord(0) == v + 1,
            "pinned=" + pinned + " v=" + v);
        long miss = a.casWord(0, v, 0L);
        check("word-miss", miss == v + 1 && a.atomicReadWord(0) == v + 1,
            "pinned=" + pinned + " v=" + v);
        long w64 = a.casInt64(0, v + 1, v + 2);
        check("word-64", w64 == v + 1 && a.atomicReadWord(0) == v + 2,
            "pinned=" + pinned + " v=" + v);
      }
    }
  }

  private static void fetchWrap() {
    ByteArray a = cell();
    a.atomicWriteWord(0, -1L);
    check("fetch-wrap", a.fetchAddWord(0, 1L) == -1L && a.atomicReadWord(0) == 0L,
        "cell=" + a.atomicReadWord(0));
    a.atomicWriteWord(0, Long.MAX_VALUE);
    check("fetch-wrap-max", a.fetchAddWord(0, 1L) == Long.MAX_VALUE
        && a.atomicReadWord(0) == Long.MIN_VALUE, "cell=" + a.atomicReadWord(0));
    a.atomicWriteWord(0, 0L);
    check("fetch-sub-underflow", a.fetchSubWord(0, 1L) == 0L
        && a.atomicReadWord(0) == -1L, "cell=" + a.atomicReadWord(0));
    a.atomicWriteWord(0, 0L);
    check("fetch-sub-min", a.fetchSubWord(0, Long.MIN_VALUE) == 0L
        && a.atomicReadWord(0) == Long.MIN_VALUE, "cell=" + a.atomicReadWord(0));
    a.atomicWriteWord(0, 0xF0F0L);
    check("fetch-and", a.fetchAndWord(0, 0xFFL) == 0xF0F0L
        && a.atomicReadWord(0) == 0xF0L, "cell=" + a.atomicReadWord(0));
    check("fetch-or", a.fetchOrWord(0, 0x0FL) == 0xF0L
        && a.atomicReadWord(0) == 0xFFL, "cell=" + a.atomicReadWord(0));
    check("fetch-xor", a.fetchXorWord(0, 0xFFL) == 0xFFL
        && a.atomicReadWord(0) == 0L, "cell=" + a.atomicReadWord(0));
  }

  private static void int32Lanes() {
    for (boolean pinned : new boolean[] {false, true}) {
      ByteArray a = pinned
          ? ByteArrayOps.newPinnedByteArray(32) : ByteArrayOps.newByteArray(32);
      check("int32-fresh", ByteArrayOps.casInt32(a, 0, 0L, -1L) == 0L
          && a.readInt32(0) == -1, "pinned=" + pinned);
      check("int32-sign", ByteArrayOps.casInt32(a, 0, 0x1FFFFFFFFL, 0L) == -1L
          && a.readInt32(0) == 0, "pinned=" + pinned);
      ByteArrayOps.casInt32(a, 1, 0L, 0xFF00000005L);
      check("int32-index", a.readInt32(4) == 5
          && (a.atomicReadWord(0) & 0xFFFFFFFF00000000L) == 0x0000000500000000L,
          "pinned=" + pinned + " word=" + Long.toHexString(a.atomicReadWord(0)));
      // Neighbor preservation: low-half CAS keeps the high half bit-identical.
      a.atomicWriteWord(8, 0x1122334455667788L);
      long wit = ByteArrayOps.casInt32(a, 2, 0x55667788L, 1L);
      check("int32-neighbor", wit == 0x55667788L
          && a.atomicReadWord(8) == 0x1122334400000001L,
          "pinned=" + pinned + " word=" + Long.toHexString(a.atomicReadWord(8)));
      long witHi = ByteArrayOps.casInt32(a, 3, 0x11223344L, 0L);
      check("int32-neighbor-hi", witHi == 0x11223344L
          && a.atomicReadWord(8) == 0x0000000000000001L,
          "pinned=" + pinned + " word=" + Long.toHexString(a.atomicReadWord(8)));
    }
  }

  private static void narrowLanes() {
    for (boolean pinned : new boolean[] {false, true}) {
      ByteArray a = pinned
          ? ByteArrayOps.newPinnedByteArray(16) : ByteArrayOps.newByteArray(16);
      // Low-8 truncation: only the low byte selects the lane value.
      check("narrow8-trunc",
          NarrowByteArrayCasOps.casInt8(a, 0, 0x100L, 0x2FEL) == 0L
              && (a.readInt8(0) & 0xFF) == 0xFE,
          "pinned=" + pinned);
      // Sign extension: 0xFE reads back as -2.
      check("narrow8-sign",
          NarrowByteArrayCasOps.casInt8(a, 0, 0xFEL, 0xFEL) == -2L,
          "pinned=" + pinned);
      // Neighbor preservation inside the cover word.
      a.atomicWriteWord(8, 0x1122334455667788L);
      long wit = NarrowByteArrayCasOps.casInt8(a, 8, 0x88L, 0xAA);
      check("narrow8-neighbor", wit == (byte) 0x88
          && a.atomicReadWord(8) == 0x11223344556677AAL,
          "pinned=" + pinned + " word=" + Long.toHexString(a.atomicReadWord(8)));
      // 16-bit lane: low-16 truncation, sign extension, neighbor safety.
      // Index 1 (bytes 2-3) stays clear of the byte-0 legs above.
      check("narrow16-trunc",
          NarrowByteArrayCasOps.casInt16(a, 1, 0x10000L, 0x2FEDCL) == 0L
              && (a.readInt16(2) & 0xFFFF) == 0xFEDC,
          "pinned=" + pinned);
      check("narrow16-sign",
          NarrowByteArrayCasOps.casInt16(a, 1, 0xFEDCL, 0xFEDCL) == (short) 0xFEDC,
          "pinned=" + pinned);
      a.atomicWriteWord(8, 0x1122334455667788L);
      long wit16 = NarrowByteArrayCasOps.casInt16(a, 4, 0x7788L, 0x1234L);
      check("narrow16-neighbor", wit16 == (short) 0x7788
          && a.atomicReadWord(8) == 0x1122334455661234L,
          "pinned=" + pinned + " word=" + Long.toHexString(a.atomicReadWord(8)));
      // Tail partial word: lanes past the last full cover succeed through
      // the padded envelope with identical witness semantics.
      ByteArray tiny = pinned
          ? ByteArrayOps.newPinnedByteArray(5) : ByteArrayOps.newByteArray(5);
      check("narrow8-tail",
          NarrowByteArrayCasOps.casInt8(tiny, 4, 0L, 0x7FL) == 0L
              && (tiny.readInt8(4) & 0xFF) == 0x7F,
          "pinned=" + pinned);
    }
  }

  private static void singleWinner() {
    for (int t = 0; t < 50; t++) {
      ByteArray c = ByteArrayOps.newByteArray(8);
      final long[] r1 = new long[1];
      final long[] r2 = new long[1];
      runWorkers("b2-winner",
          () -> r1[0] = c.casWord(0, 0L, 1L),
          () -> r2[0] = c.casWord(0, 0L, 2L));
      long fin = c.atomicReadWord(0);
      boolean exactlyOne = (r1[0] == 0L) != (r2[0] == 0L);
      boolean loserSeesWinner =
          (r1[0] == 0L && r2[0] == 1L && fin == 1L)
              || (r2[0] == 0L && r1[0] == 2L && fin == 2L);
      if (!exactlyOne || !loserSeesWinner || (fin != 1L && fin != 2L)) {
        check("cas-single-winner", false,
            "trial=" + t + " r1=" + r1[0] + " r2=" + r2[0] + " fin=" + fin);
        return;
      }
    }
    check("cas-single-winner", true, "50/50");
  }

  private static void aba() {
    ByteArray c = ByteArrayOps.newByteArray(8);
    long a = 0x1111111111111111L;
    long b = 0x2222222222222222L;
    c.atomicWriteWord(0, a);
    check("cas-aba", c.casWord(0, a, b) == a && c.atomicReadWord(0) == b, "a->b");
    check("cas-aba", c.casWord(0, b, a) == b && c.atomicReadWord(0) == a, "b->a");
    check("cas-aba", c.casWord(0, b, 0L) == a && c.atomicReadWord(0) == a, "stale");
  }

  // --- Negative: refusals fail closed, identically on both overloads. ---

  private static void refuses(String name, Runnable action,
      Class<? extends Throwable> type, String fragment) {
    try {
      action.run();
    } catch (Throwable t) {
      boolean ok = type.isInstance(t) && t.getMessage() != null
          && t.getMessage().contains(fragment);
      check(name, ok, String.valueOf(t));
      return;
    }
    check(name, false, "admitted");
  }

  private static void overloadRefusals() {
    ByteArray frozen = cell().freeze();
    Object nullBa = null;
    Object wrong = "not-a-bytearray";
    // Null and wrong-type refuse before any index validation.
    sameOutcome("refuse-null-read",
        () -> ByteArrayOps.atomicReadWord(nullBa, 0),
        () -> ByteArrayOps.atomicReadWord((ByteArray) nullBa, 0));
    try {
      ByteArrayOps.atomicReadWord(nullBa, 0);
      check("refuse-null-read", false, "admitted");
    } catch (IllegalArgumentException e) {
      check("refuse-null-read", true, "null refuses");
    }
    // The Object overload validates and refuses with IllegalArgumentException;
    // a mistyped typed-callsite fails closed at the caller's checkcast
    // (ClassCastException before any lane runs). Both are loud and total.
    try {
      ByteArrayOps.casWord(wrong, 0, 0L, 1L);
      check("refuse-wrongtype-cas", false, "admitted");
    } catch (IllegalArgumentException e) {
      check("refuse-wrongtype-cas", e.getMessage().contains("not a ByteArray"),
          String.valueOf(e.getMessage()));
    }
    try {
      ByteArrayOps.casWord((ByteArray) wrong, 0, 0L, 1L);
      check("refuse-wrongtype-typed", false, "admitted");
    } catch (ClassCastException e) {
      check("refuse-wrongtype-typed", true, "CCE fail-closed");
    }
    // Out-of-bounds: negative, past-end, and index*width overflow.
    sameOutcome("refuse-neg-read",
        () -> ByteArrayOps.atomicReadWord(cell(), -1),
        () -> ByteArrayOps.atomicReadWord(cell(), -1));
    refuses("refuse-neg-read", () -> ByteArrayOps.atomicReadWord(cell(), -1),
        IndexOutOfBoundsException.class, "size");
    sameOutcome("refuse-past-end",
        () -> ByteArrayOps.casWord(cell(), 4, 0L, 1L),
        () -> ByteArrayOps.casWord(cell(), 4, 0L, 1L));
    refuses("refuse-past-end", () -> ByteArrayOps.casWord(cell(), 4, 0L, 1L),
        IndexOutOfBoundsException.class, "of 32");
    sameOutcome("refuse-overflow",
        () -> ByteArrayOps.fetchAddWord(cell(), (1L << 62) + 1L, 1L),
        () -> ByteArrayOps.fetchAddWord(cell(), (1L << 62) + 1L, 1L));
    refuses("refuse-overflow",
        () -> ByteArrayOps.fetchAddWord(cell(), (1L << 62) + 1L, 1L),
        IndexOutOfBoundsException.class, "overflow");
    sameOutcome("refuse-neg-narrow",
        () -> NarrowByteArrayCasOps.casInt8(cell(), -1, 0L, 1L),
        () -> NarrowByteArrayCasOps.casInt8(cell(), -1, 0L, 1L));
    refuses("refuse-neg-narrow",
        () -> NarrowByteArrayCasOps.casInt8(cell(), -1, 0L, 1L),
        IndexOutOfBoundsException.class, "size");
    sameOutcome("refuse-neg-narrow16",
        () -> NarrowByteArrayCasOps.casInt16(cell(), -1, 0L, 1L),
        () -> NarrowByteArrayCasOps.casInt16(cell(), -1, 0L, 1L));
    refuses("refuse-oob-narrow16",
        () -> NarrowByteArrayCasOps.casInt16(cell(), 16, 0L, 1L),
        IndexOutOfBoundsException.class, "of 32");
    // Misaligned lanes refuse loudly (never a silent torn lane). The
    // element-indexed ByteArrayOps overloads cannot express misalignment
    // (i*width is aligned by construction), so these legs pin the direct
    // byte-offset lane, which owns the alignment fault.
    refuses("refuse-misaligned-word", () -> cell().atomicReadWord(4),
        IndexOutOfBoundsException.class, "unaligned");
    refuses("refuse-misaligned-word", () -> cell().casWord(4, 0L, 1L),
        IndexOutOfBoundsException.class, "unaligned");
    refuses("refuse-misaligned-32", () -> cell().casInt32(2, 0, 1),
        IndexOutOfBoundsException.class, "unaligned");
    // Frozen arrays refuse atomics (including reads) on both overloads.
    sameOutcome("refuse-frozen-read",
        () -> ByteArrayOps.atomicReadWord((Object) frozen, 0),
        () -> ByteArrayOps.atomicReadWord(frozen, 0));
    refuses("refuse-frozen-read", () -> ByteArrayOps.atomicReadWord(frozen, 0),
        IllegalStateException.class, "frozen");
    sameOutcome("refuse-frozen-cas",
        () -> ByteArrayOps.casWord((Object) frozen, 0, 0L, 1L),
        () -> ByteArrayOps.casWord(frozen, 0, 0L, 1L));
    refuses("refuse-frozen-cas", () -> ByteArrayOps.casWord(frozen, 0, 0L, 1L),
        IllegalStateException.class, "frozen");
    sameOutcome("refuse-frozen-fetch",
        () -> ByteArrayOps.fetchAddWord((Object) frozen, 0, 1L),
        () -> ByteArrayOps.fetchAddWord(frozen, 0, 1L));
    sameOutcome("refuse-frozen-narrow8",
        () -> NarrowByteArrayCasOps.casInt8(frozen, 0, 0L, 1L),
        () -> (long) frozen.caxInt8(0, 0, 0, 1));
    refuses("refuse-frozen-narrow8",
        () -> NarrowByteArrayCasOps.casInt8(frozen, 0, 0L, 1L),
        IllegalStateException.class, "frozen");
    sameOutcome("refuse-frozen-narrow16",
        () -> NarrowByteArrayCasOps.casInt16(frozen, 0, 0L, 1L),
        () -> (long) frozen.caxInt16(0, 0, 0, 1));
    refuses("refuse-frozen-narrow16",
        () -> NarrowByteArrayCasOps.casInt16(frozen, 0, 0L, 1L),
        IllegalStateException.class, "frozen");
    sameOutcome("refuse-frozen-32",
        () -> ByteArrayOps.casInt32((Object) frozen, 0, 0L, 1L),
        () -> ByteArrayOps.casInt32(frozen, 0, 0L, 1L));
  }

  // --- Budgets and seams. ---

  private static int codeSize(Class<?> c, String method) throws Exception {
    String res = c.getSimpleName() + ".class";
    try (var raw = c.getResourceAsStream(res)) {
      if (raw == null) {
        throw new AssertionError("no class resource " + res);
      }
      byte[] bytes = raw.readAllBytes();
      ClassModel cm = ClassFile.of().parse(bytes);
      for (MethodModel mm : cm.methods()) {
        if (!mm.methodName().stringValue().equals(method)) {
          continue;
        }
        var code = mm.code();
        if (code.isEmpty()) {
          return -1;
        }
        CodeModel cmodel = code.get();
        int sum = 0;
        for (CodeElement e : cmodel) {
          if (e instanceof Instruction i) {
            sum += i.sizeInBytes();
          }
        }
        return sum;
      }
    }
    return -1;
  }

  private static void budget(String label, Class<?> c, String method) throws Exception {
    int size = codeSize(c, method);
    check("budget-present-" + label, size >= 0, "missing " + method);
    check("budget-hot-" + label, size >= 0 && size <= 325,
        c.getSimpleName() + "." + method + "=" + size + "B");
    System.out.println(
        "b2-bytecode " + c.getSimpleName() + "." + method + "=" + size + "B");
  }

  private static void budgets() throws Exception {
    budget("read", ByteArray.class, "atomicReadWord");
    budget("write", ByteArray.class, "atomicWriteWord");
    budget("cas", ByteArray.class, "casWord");
    budget("cas64", ByteArray.class, "casInt64");
    budget("cas32", ByteArray.class, "casInt32");
    budget("cover32", ByteArray.class, "casInt32Cover");
    budget("fetchadd", ByteArray.class, "fetchAddWord");
    budget("fetchsub", ByteArray.class, "fetchSubWord");
    budget("fetchand", ByteArray.class, "fetchAndWord");
    budget("fetchor", ByteArray.class, "fetchOrWord");
    budget("fetchxor", ByteArray.class, "fetchXorWord");
    budget("cover8", ByteArray.class, "caxInt8Cover");
    budget("cover16", ByteArray.class, "caxInt16Cover");
    budget("enter", ByteArray.class, "enterAtomicSeq");
    budget("mut-enter", ByteArray.class, "enterAtomicMutFast");
    budget("ops-read", ByteArrayOps.class, "atomicReadWord");
    budget("ops-cas", ByteArrayOps.class, "casWord");
    budget("ops-cas32", ByteArrayOps.class, "casInt32");
    budget("ops-cas64", ByteArrayOps.class, "casInt64");
    budget("ops-fetchadd", ByteArrayOps.class, "fetchAddWord");
    budget("narrow8", NarrowByteArrayCasOps.class, "casInt8");
    budget("narrow16", NarrowByteArrayCasOps.class, "casInt16");
  }

  private static void seamDescriptors() throws Exception {
    var cover8 = ByteArray.class.getDeclaredMethod(
        "caxInt8Cover", int.class, int.class, int.class);
    check("seam-cover8", cover8.getReturnType() == int.class
        && !java.lang.reflect.Modifier.isPublic(cover8.getModifiers()));
    var cover16 = ByteArray.class.getDeclaredMethod(
        "caxInt16Cover", int.class, int.class, int.class);
    check("seam-cover16", cover16.getReturnType() == int.class
        && !java.lang.reflect.Modifier.isPublic(cover16.getModifiers()));
    var enter = ByteArray.class.getDeclaredMethod("enterAtomicSeq", int.class);
    check("seam-enter", enter.getReturnType() == long.class
        && !java.lang.reflect.Modifier.isPublic(enter.getModifiers()));
    var validate = ByteArray.class.getDeclaredMethod("validateAtomicSeq", long.class);
    check("seam-validate", validate.getReturnType() == boolean.class
        && !java.lang.reflect.Modifier.isPublic(validate.getModifiers()));
    // Mutations never replay: the enrolled epoch entry/exit plus its cold
    // outline exist, and no *Repair method remains (BA-L6 double-apply).
    var mutEnter = ByteArray.class.getDeclaredMethod("enterAtomicMutFast", int.class);
    check("seam-mut-enter", mutEnter.getReturnType() == int.class
        && !java.lang.reflect.Modifier.isPublic(mutEnter.getModifiers()));
    var mutSlow = ByteArray.class.getDeclaredMethod("enterAtomicMutSlow", int.class);
    check("seam-mut-slow", mutSlow.getReturnType() == int.class
        && !java.lang.reflect.Modifier.isPublic(mutSlow.getModifiers()));
    var mutExit = ByteArray.class.getDeclaredMethod("exitAtomicMutFast", int.class);
    check("seam-mut-exit", mutExit.getReturnType() == void.class
        && java.lang.reflect.Modifier.isStatic(mutExit.getModifiers())
        && !java.lang.reflect.Modifier.isPublic(mutExit.getModifiers()));
    boolean noRepair = true;
    for (var m : ByteArray.class.getDeclaredMethods()) {
      if (m.getName().endsWith("Repair")) {
        noRepair = false;
      }
    }
    check("seam-no-repair", noRepair, "mutating replay must be gone");
    // The legacy reflection probe stays answered: -2 zero-fence, -1 locked.
    var legacy = ByteArray.class.getDeclaredMethod("enterAtomicWordsFast", int.class);
    check("seam-legacy", legacy.getReturnType() == int.class
        && !java.lang.reflect.Modifier.isPublic(legacy.getModifiers()));
    // Narrow CAS never grows a public ByteArray/ByteArrayOps seam (D5).
    List<String> names = new ArrayList<>();
    for (var m : ByteArray.class.getMethods()) {
      names.add(m.getName());
    }
    for (var m : ByteArrayOps.class.getMethods()) {
      names.add(m.getName());
    }
    for (String n : new String[] {"casInt8", "casInt16", "fetchNandWord"}) {
      check("refuse-seam-" + n, !names.contains(n), n + " became public");
    }
  }

  public static void main(String[] args) throws Exception {
    seamDescriptors();
    trioConservation();
    fetchAddConservation();
    casLoopConservation();
    migrationConservation();
    narrowNeighborConservation();
    int32NeighborConservation();
    zeroAllocWord();
    zeroAllocNarrow();
    zeroAllocContended();
    coverParity();
    narrowCoverParity();
    b4NarrowCoverFirstStep();
    wordWitnessGrid();
    fetchWrap();
    int32Lanes();
    narrowLanes();
    singleWinner();
    aba();
    overloadRefusals();
    budgets();
    if (!FAILURES.isEmpty()) {
      System.out.println("FAILED perf-atomic-cas-b2: " + FAILURES);
      System.exit(1);
    }
    System.out.println("perf-atomic-cas-b2-cases " + passed);
  }
}
