// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.util.ArrayList;
import java.util.List;

/**
 * Two-slot direct log-access lock-in (Note [Two-Slot Direct Log Access] in
 * {@link TVar} and Note [Dedicated-Entry Pre-Scan Exemption] in {@link
 * StmTxn}).
 *
 * <p>Covers the 1-2 TVar read/write/commit shapes at RTS level: direct-slot
 * hits, slot-indexed snapshot appends on miss with room, the 3rd-TVar
 * fallthrough to the general inline body, reverse insertion order, {@code
 * orElse} / {@code catchSTM} merges over small-slot snapshots, retry park /
 * wake delivery, rollback on conflict or exception, and
 * negative/adversarial refusal legs (stale commits abort with zero partial
 * publish, locks released, waiter residue zero).
 *
 * <p>Semantics are identical with and without the two-slot fusion: the fused
 * entries write the same slot fields, the same write-mask bits, and the
 * same (version, value) pairs as the shared 8-way dispatch, and the
 * pre-scan exemption only removes a heuristic-only probe (the authoritative
 * under-lock validation still runs on every path). Every leg below passes
 * on either tree; the discriminating regression — the two-slot entries,
 * the slot-indexed appends, the reorder, and both Notes exist and are
 * absent pre-change — is asserted structurally by
 * {@code tests/bench/test_perf_stm_two_slot_opt_triad.py}. All
 * transactions here are parentless roots over {@code NO_TRACE}, so every
 * 1-TVar commit exercises {@code finishInline1} and every 2-TVar commit
 * exercises {@code finishInline2} past the exempted scan.
 *
 * <p>Run: {@code java -cp <rts>:<rts-test>
 * ghcjvm.rts.StmTwoSlotOptCheck}.
 */
public final class StmTwoSlotOptCheck {
  private StmTwoSlotOptCheck() {}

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

  private static Fiber fiber() {
    Fiber f = new Fiber(Abi.DEFAULT_FUEL, 64, false);
    f.next = ContinueResume.frame();
    f.state = FiberState.RUNNING;
    return f;
  }

  // ------------------------------------------------------------ + positive

  /** One 2-TVar transfer commits with exact balance movement. */
  private static void twoSlotTransferCommits() {
    TVar from = new TVar(4000L, StmTxn.NO_TRACE);
    TVar to = new TVar(4000L, StmTxn.NO_TRACE);
    Fiber f = fiber();
    StmTxn txn = StmTxn.acquire(f, StmTxn.NO_TRACE);
    long va = (Long) txn.read(from);
    txn.write(from, va - 1);
    long vb = (Long) txn.read(to);
    txn.write(to, vb + 1);
    boolean committed = txn.finish(f, false) == StmTxn.Outcome.COMMITTED;
    StmTxn q = StmTxn.acquire(f, StmTxn.NO_TRACE);
    Object ra = q.read(from);
    Object rb = q.read(to);
    boolean readsOk = q.finish(f, false) == StmTxn.Outcome.COMMITTED;
    check("twoslot: 2tvar transfer commits",
        committed && Long.valueOf(3999L).equals(ra) && Long.valueOf(4001L).equals(rb) && readsOk,
        "committed=" + committed + " from=" + ra + " to=" + rb);
  }

  /** One 1-TVar read/write commits through the fused single slot. */
  private static void singleTvarSmallCommits() {
    TVar a = new TVar(41L, StmTxn.NO_TRACE);
    Fiber f = fiber();
    StmTxn txn = StmTxn.acquire(f, StmTxn.NO_TRACE);
    long va = (Long) txn.read(a);
    txn.write(a, va + 1);
    boolean committed = txn.finish(f, false) == StmTxn.Outcome.COMMITTED;
    StmTxn q = StmTxn.acquire(f, StmTxn.NO_TRACE);
    Object v = q.read(a);
    boolean readsOk = q.finish(f, false) == StmTxn.Outcome.COMMITTED;
    check("twoslot: 1tvar commits",
        committed && Long.valueOf(42L).equals(v) && readsOk, "v=" + v);
  }

  /** A write without a prior read appends the slot directly. */
  private static void writeMissAppendsDirect() {
    TVar a = new TVar(1L, StmTxn.NO_TRACE);
    TVar b = new TVar(2L, StmTxn.NO_TRACE);
    Fiber f = fiber();
    StmTxn txn = StmTxn.acquire(f, StmTxn.NO_TRACE);
    txn.write(a, 10L);
    txn.write(b, 20L);
    boolean committed = txn.finish(f, false) == StmTxn.Outcome.COMMITTED;
    StmTxn q = StmTxn.acquire(f, StmTxn.NO_TRACE);
    Object ra = q.read(a);
    Object rb = q.read(b);
    boolean readsOk = q.finish(f, false) == StmTxn.Outcome.COMMITTED;
    check("twoslot: write-miss commits",
        committed && Long.valueOf(10L).equals(ra) && Long.valueOf(20L).equals(rb) && readsOk,
        "a=" + ra + " b=" + rb);
  }

  /** A re-read after a write observes the write (direct-slot hit). */
  private static void duplicateReadSeesWrite() {
    TVar a = new TVar(1L, StmTxn.NO_TRACE);
    Fiber f = fiber();
    StmTxn txn = StmTxn.acquire(f, StmTxn.NO_TRACE);
    txn.read(a);
    txn.write(a, 99L);
    Object v = txn.read(a);
    boolean committed = txn.finish(f, false) == StmTxn.Outcome.COMMITTED;
    check("twoslot: read-after-write sees write",
        Long.valueOf(99L).equals(v) && committed, "v=" + v);
  }

  /** A 3-TVar transaction falls through to the general body and commits. */
  private static void thirdTvarFallsThrough() {
    TVar a = new TVar(100L, StmTxn.NO_TRACE);
    TVar b = new TVar(100L, StmTxn.NO_TRACE);
    TVar c = new TVar(100L, StmTxn.NO_TRACE);
    Fiber f = fiber();
    StmTxn txn = StmTxn.acquire(f, StmTxn.NO_TRACE);
    long va = (Long) txn.read(a);
    long vb = (Long) txn.read(b);
    long vc = (Long) txn.read(c);
    txn.write(a, va - 1);
    txn.write(b, vb - 1);
    txn.write(c, vc + 2);
    boolean committed = txn.finish(f, false) == StmTxn.Outcome.COMMITTED;
    StmTxn q = StmTxn.acquire(f, StmTxn.NO_TRACE);
    long total = (Long) q.read(a) + (Long) q.read(b) + (Long) q.read(c);
    boolean readsOk = q.finish(f, false) == StmTxn.Outcome.COMMITTED;
    check("twoslot: 3tvar falls through and conserves",
        committed && total == 300L && readsOk, "total=" + total);
  }

  /** Reverse insertion order commits (slot order differs from lock order). */
  private static void reverseInsertionCommits() {
    TVar a = new TVar(5L, StmTxn.NO_TRACE);
    TVar b = new TVar(7L, StmTxn.NO_TRACE);
    // Lock order follows creation: a before b. Insert b first so the log
    // order (b, a) disagrees with the lock order (a, b).
    Fiber f = fiber();
    StmTxn txn = StmTxn.acquire(f, StmTxn.NO_TRACE);
    long vb = (Long) txn.read(b);
    long va = (Long) txn.read(a);
    txn.write(b, vb + 1);
    txn.write(a, va + 1);
    boolean committed = txn.finish(f, false) == StmTxn.Outcome.COMMITTED;
    StmTxn q = StmTxn.acquire(f, StmTxn.NO_TRACE);
    Object ra = q.read(a);
    Object rb = q.read(b);
    boolean readsOk = q.finish(f, false) == StmTxn.Outcome.COMMITTED;
    check("twoslot: reverse insertion commits",
        committed && Long.valueOf(6L).equals(ra) && Long.valueOf(8L).equals(rb) && readsOk,
        "a=" + ra + " b=" + rb);
  }

  /** Multi-threaded contended ring conserves funds through the fused path. */
  private static void contendedRingConserves() throws Exception {
    int workers = 4;
    int transfers = 2000;
    TVar[] acc = new TVar[workers];
    for (int i = 0; i < workers; i++) {
      acc[i] = new TVar(2L * transfers, StmTxn.NO_TRACE);
    }
    Thread[] threads = new Thread[workers];
    for (int w = 0; w < workers; w++) {
      final TVar from = acc[w];
      final TVar to = acc[(w + 1) % workers];
      threads[w] =
          new Thread(
              () -> {
                Fiber f = fiber();
                for (int k = 0; k < transfers; ) {
                  StmTxn txn = StmTxn.acquire(f, StmTxn.NO_TRACE);
                  long va = (Long) txn.read(from);
                  if (va <= 0) {
                    txn.requestRetry();
                    StmTxn.Outcome o = txn.finish(f, true);
                    if (o == StmTxn.Outcome.RETRY) {
                      StmTxn.clearWatchesOnWake(f);
                      StmTxn.cancelWatches(f);
                    }
                    continue;
                  }
                  txn.write(from, va - 1);
                  long vb = (Long) txn.read(to);
                  txn.write(to, vb + 1);
                  if (txn.finish(f, false) == StmTxn.Outcome.COMMITTED) {
                    k++;
                  }
                }
              });
      threads[w].setDaemon(true);
    }
    for (Thread t : threads) {
      t.start();
    }
    for (Thread t : threads) {
      t.join(120_000);
    }
    boolean alive = false;
    for (Thread t : threads) {
      alive |= t.isAlive();
    }
    check("twoslot: 4-thread ring joins", !alive, "worker stuck");
    StmTxn q = StmTxn.acquire(fiber(), StmTxn.NO_TRACE);
    long total = 0;
    boolean negative = false;
    for (TVar tv : acc) {
      long v = (Long) q.read(tv);
      total += v;
      negative |= v < 0;
    }
    boolean conserved =
        q.finish(null, false) == StmTxn.Outcome.COMMITTED
            && total == (long) workers * 2L * transfers
            && !negative;
    check("twoslot: 4-thread ring conserves", conserved, "total=" + total);
  }

  /** orElse with a retrying left branch commits the live right branch. */
  private static void orElseMergesSmallSlots() {
    List<String> trace = new ArrayList<>();
    TVar gate = new TVar(0, trace);
    TVar published = new TVar(0, trace);
    Fiber f = fiber();
    StmTxn.Outcome out =
        Stm.orElse(
            f,
            trace,
            txn -> {
              int value = (Integer) txn.read(gate);
              if (value <= 0) {
                Stm.retry();
              }
              txn.write(published, 1);
            },
            txn -> {
              txn.read(gate);
              txn.write(published, 2);
            });
    check("twoslot: orelse picks live branch", out == StmTxn.Outcome.COMMITTED, "out=" + out);
    StmTxn q = new StmTxn(trace);
    Object v = q.read(published);
    check("twoslot: orelse published value",
        Integer.valueOf(2).equals(v)
            && q.finish(null, false) == StmTxn.Outcome.COMMITTED,
        "v=" + v);
  }

  /** catchSTM child validates and merges small-slot snapshots. */
  private static void catchStmChildMergesSmall() {
    TVar a = new TVar(1L, StmTxn.NO_TRACE);
    TVar b = new TVar(2L, StmTxn.NO_TRACE);
    Fiber f = fiber();
    StmTxn parent = StmTxn.acquire(f, StmTxn.NO_TRACE);
    parent.read(a);
    parent.write(a, 10L);
    StmTxn child = parent.beginOrElse();
    long vb = (Long) child.read(b);
    child.write(b, vb + 1);
    boolean merged = parent.commitChild(child);
    check("twoslot: catchstm child merges", merged, "merge failed");
    boolean committed = parent.finish(f, false) == StmTxn.Outcome.COMMITTED;
    StmTxn q = StmTxn.acquire(f, StmTxn.NO_TRACE);
    Object ra = q.read(a);
    Object rb = q.read(b);
    boolean readsOk = q.finish(f, false) == StmTxn.Outcome.COMMITTED;
    check("twoslot: catchstm merged writes visible",
        committed && Long.valueOf(10L).equals(ra) && Long.valueOf(3L).equals(rb) && readsOk,
        "a=" + ra + " b=" + rb);
  }

  /** A parked retry is woken by a funding commit; the value is visible. */
  private static void retryParksThenWakesSmall() {
    TVar a = new TVar(0L, StmTxn.NO_TRACE);
    Fiber waiter = fiber();
    StmTxn park = StmTxn.acquire(waiter, StmTxn.NO_TRACE);
    park.read(a);
    check("twoslot: retry parks",
        park.finish(waiter, true) == StmTxn.Outcome.RETRY
            && waiter.state == FiberState.BLOCKED && waiter.waitToken != null,
        "state=" + waiter.state);
    Fiber waker = fiber();
    StmTxn w = StmTxn.acquire(waker, StmTxn.NO_TRACE);
    w.read(a);
    w.write(a, 7L);
    check("twoslot: funding commit commits",
        w.finish(waker, false) == StmTxn.Outcome.COMMITTED, "waker failed");
    check("twoslot: waiter edge awoke",
        waiter.waitToken instanceof WaitEdge edge && edge.state() == WaitEdge.State.AWAKE,
        "token=" + waiter.waitToken);
    StmTxn.clearWatchesOnWake(waiter);
    StmTxn.cancelWatches(waiter);
    StmTxn reread = StmTxn.acquire(fiber(), StmTxn.NO_TRACE);
    Object v = reread.read(a);
    check("twoslot: funded value visible",
        Long.valueOf(7L).equals(v)
            && reread.finish(null, false) == StmTxn.Outcome.COMMITTED,
        "v=" + v);
  }

  /** Commits through the fused path allocate nothing per attempt. */
  private static void zeroAllocTwoSlotCommits() {
    Object mbean = java.lang.management.ManagementFactory.getThreadMXBean();
    if (!(mbean instanceof com.sun.management.ThreadMXBean)) {
      check("twoslot: zero-alloc commits", false, "no com.sun ThreadMXBean");
      return;
    }
    com.sun.management.ThreadMXBean alloc = (com.sun.management.ThreadMXBean) mbean;
    if (!alloc.isThreadAllocatedMemorySupported()) {
      check("twoslot: zero-alloc commits", false, "thread alloc unsupported");
      return;
    }
    try {
      alloc.setThreadAllocatedMemoryEnabled(true);
    } catch (SecurityException se) {
      check("twoslot: zero-alloc commits", false, "alloc accounting denied");
      return;
    }
    TVar from = new TVar(100L, StmTxn.NO_TRACE);
    TVar to = new TVar(100L, StmTxn.NO_TRACE);
    Fiber f = fiber();
    for (int i = 0; i < 9000; i++) {
      alternatingTransfer(f, from, to, i);
    }
    // Three exact-zero measurement windows: a genuine per-attempt leak
    // dirties every window by orders of magnitude, while rare
    // JVM-housekeeping events (observed single-window ~2K uc here, ~88B in
    // StmFlatLogOptCheck) can touch at most one. Same bar as the flat16
    // probe: at least one window stays exactly zero — no tolerance budget
    // beyond the single documented housekeeping event — and every window
    // is reported on failure.
    long tid = Thread.currentThread().threadId();
    long[] deltas = new long[3];
    boolean completed = true;
    for (int w = 0; w < 3 && completed; w++) {
      long start = alloc.getThreadAllocatedBytes(tid);
      for (int i = 0; i < 3000; i++) {
        if (!alternatingTransfer(f, from, to, i)) {
          completed = false;
          break;
        }
      }
      deltas[w] = alloc.getThreadAllocatedBytes(tid) - start;
    }
    check("twoslot: zero-alloc commits",
        completed && (deltas[0] == 0 || deltas[1] == 0 || deltas[2] == 0),
        "completed=" + completed
            + " deltas=[" + deltas[0] + "," + deltas[1] + "," + deltas[2] + "]");
  }

  private static boolean alternatingTransfer(Fiber f, TVar from, TVar to, int i) {
    StmTxn txn = StmTxn.acquire(f, StmTxn.NO_TRACE);
    if ((i & 1) == 0) {
      long va = (Long) txn.read(from);
      txn.write(from, va - 1);
      long vb = (Long) txn.read(to);
      txn.write(to, vb + 1);
    } else {
      long vb = (Long) txn.read(to);
      txn.write(to, vb - 1);
      long va = (Long) txn.read(from);
      txn.write(from, va + 1);
    }
    return txn.finish(f, false) == StmTxn.Outcome.COMMITTED;
  }

  // ------------------------------------------------------------ - negative

  /** A stale 2-TVar commit aborts with zero partial publish. */
  private static void stalePairAbortsClean() {
    TVar a = new TVar(1L, StmTxn.NO_TRACE);
    TVar b = new TVar(2L, StmTxn.NO_TRACE);
    StmTxn stale = StmTxn.acquire(fiber(), StmTxn.NO_TRACE);
    stale.read(a);
    stale.read(b);
    stale.write(a, 100L);
    stale.write(b, 200L);
    StmTxn bump = StmTxn.acquire(fiber(), StmTxn.NO_TRACE);
    bump.read(a);
    bump.write(a, 10L);
    boolean bumped = bump.finish(null, false) == StmTxn.Outcome.COMMITTED;
    StmTxn.Outcome out = stale.finish(null, false);
    StmTxn q = StmTxn.acquire(fiber(), StmTxn.NO_TRACE);
    Object va = q.read(a);
    Object vb = q.read(b);
    boolean readsOk = q.finish(null, false) == StmTxn.Outcome.COMMITTED;
    boolean locksFree = a.commitLock.tryLock();
    if (locksFree) {
      a.commitLock.unlock();
    }
    boolean secondFree = b.commitLock.tryLock();
    if (secondFree) {
      b.commitLock.unlock();
    }
    check("twoslot: stale pair aborts",
        bumped && out == StmTxn.Outcome.ABORTED, "out=" + out);
    check("twoslot: stale pair publishes nothing",
        Long.valueOf(10L).equals(va) && Long.valueOf(2L).equals(vb) && readsOk,
        "a=" + va + " b=" + vb);
    check("twoslot: stale pair releases both locks", locksFree && secondFree, "lock retained");
  }

  /** A stale 1-TVar commit aborts with zero publish and a free lock. */
  private static void staleSingleAbortsClean() {
    TVar a = new TVar(1L, StmTxn.NO_TRACE);
    StmTxn stale = StmTxn.acquire(fiber(), StmTxn.NO_TRACE);
    stale.read(a);
    stale.write(a, 100L);
    StmTxn bump = StmTxn.acquire(fiber(), StmTxn.NO_TRACE);
    bump.read(a);
    bump.write(a, 10L);
    boolean bumped = bump.finish(null, false) == StmTxn.Outcome.COMMITTED;
    StmTxn.Outcome out = stale.finish(null, false);
    StmTxn q = StmTxn.acquire(fiber(), StmTxn.NO_TRACE);
    Object v = q.read(a);
    boolean readsOk = q.finish(null, false) == StmTxn.Outcome.COMMITTED;
    boolean lockFree = a.commitLock.tryLock();
    if (lockFree) {
      a.commitLock.unlock();
    }
    check("twoslot: stale single aborts",
        bumped && out == StmTxn.Outcome.ABORTED, "out=" + out);
    check("twoslot: stale single publishes nothing",
        Long.valueOf(10L).equals(v) && readsOk, "a=" + v);
    check("twoslot: stale single releases lock", lockFree, "lock retained");
  }

  /**
   * A doomed 2-TVar commit whose second lock is held elsewhere aborts
   * without ever blocking on (or acquiring) the second lock.
   */
  private static void stalePairSecondHeldAborts() {
    TVar a = new TVar(1L, StmTxn.NO_TRACE);
    TVar b = new TVar(2L, StmTxn.NO_TRACE);
    StmTxn stale = StmTxn.acquire(fiber(), StmTxn.NO_TRACE);
    stale.read(a);
    stale.read(b);
    stale.write(a, 100L);
    stale.write(b, 200L);
    StmTxn bump = StmTxn.acquire(fiber(), StmTxn.NO_TRACE);
    bump.read(b);
    bump.write(b, 20L);
    boolean bumped = bump.finish(null, false) == StmTxn.Outcome.COMMITTED;
    b.commitLock.lock();
    StmTxn.Outcome out;
    try {
      // Same-thread: if the commit blocked on b, this test would deadlock,
      // so a return at all proves the non-blocking abort.
      out = stale.finish(null, false);
    } finally {
      b.commitLock.unlock();
    }
    StmTxn q = StmTxn.acquire(fiber(), StmTxn.NO_TRACE);
    Object va = q.read(a);
    Object vb = q.read(b);
    boolean readsOk = q.finish(null, false) == StmTxn.Outcome.COMMITTED;
    boolean firstFree = a.commitLock.tryLock();
    if (firstFree) {
      a.commitLock.unlock();
    }
    check("twoslot: stale pair with held second aborts",
        bumped && out == StmTxn.Outcome.ABORTED, "out=" + out);
    check("twoslot: held-second abort publishes nothing",
        Long.valueOf(1L).equals(va) && Long.valueOf(20L).equals(vb) && readsOk,
        "a=" + va + " b=" + vb);
    check("twoslot: held-second abort releases first", firstFree, "first retained");
  }

  /** Empty-read-set retry aborts instead of parking forever. */
  private static void emptyRetryAborts() {
    Fiber f = fiber();
    StmTxn txn = StmTxn.acquire(f, StmTxn.NO_TRACE);
    txn.requestRetry();
    check("twoslot: empty retry aborts",
        txn.finish(f, true) == StmTxn.Outcome.ABORTED, "parked on empty set");
  }

  /** Conflicting nested children condemn with nothing published. */
  private static void conflictingChildrenCondemn() {
    TVar a = new TVar(1L, StmTxn.NO_TRACE);
    StmTxn parent = StmTxn.acquire(fiber(), StmTxn.NO_TRACE);
    parent.read(a);
    StmTxn child = parent.beginOrElse();
    child.read(a);
    child.write(a, 999L);
    StmTxn bump = StmTxn.acquire(fiber(), StmTxn.NO_TRACE);
    bump.read(a);
    bump.write(a, 5L);
    boolean bumped = bump.finish(null, false) == StmTxn.Outcome.COMMITTED;
    StmTxn.ChildCommit verdict = parent.commitChildEx(child);
    StmTxn q = StmTxn.acquire(fiber(), StmTxn.NO_TRACE);
    Object v = q.read(a);
    boolean readsOk = q.finish(null, false) == StmTxn.Outcome.COMMITTED;
    check("twoslot: conflicting child condemned",
        bumped && verdict != StmTxn.ChildCommit.MERGED, "verdict=" + verdict);
    check("twoslot: conflict publishes nothing",
        Long.valueOf(5L).equals(v) && readsOk, "a=" + v);
  }

  /** A cancelled park leaves zero watcher residue and refuses double cancel. */
  private static void parkCancelLeavesNoResidue() {
    TVar a = new TVar(0L, StmTxn.NO_TRACE);
    Fiber waiter = fiber();
    StmTxn park = StmTxn.acquire(waiter, StmTxn.NO_TRACE);
    park.read(a);
    boolean parked = park.finish(waiter, true) == StmTxn.Outcome.RETRY;
    StmTxn.cancelWatches(waiter);
    boolean residue = !a.waitEdges().isEmpty();
    StmTxn.Outcome reread =
        StmTxn.acquire(fiber(), StmTxn.NO_TRACE).finish(null, false);
    check("twoslot: park then cancel leaves no residue",
        parked && !residue && reread == StmTxn.Outcome.COMMITTED,
        "parked=" + parked + " residue=" + residue);
  }

  /** TVar versions increase by exactly one per commit (probe monotonicity). */
  private static void versionsIncreaseMonotonically() {
    TVar a = new TVar(5L, StmTxn.NO_TRACE);
    long v0 = a.version();
    Fiber f = fiber();
    StmTxn t1 = StmTxn.acquire(f, StmTxn.NO_TRACE);
    t1.read(a);
    t1.write(a, 6L);
    boolean c1 = t1.finish(f, false) == StmTxn.Outcome.COMMITTED;
    long v1 = a.version();
    StmTxn t2 = StmTxn.acquire(f, StmTxn.NO_TRACE);
    t2.read(a);
    t2.write(a, 7L);
    boolean c2 = t2.finish(f, false) == StmTxn.Outcome.COMMITTED;
    long v2 = a.version();
    check("twoslot: versions increase monotonically",
        c1 && c2 && v1 == v0 + 1 && v2 == v1 + 1,
        "v0=" + v0 + " v1=" + v1 + " v2=" + v2);
  }

  public static void main(String[] args) throws Exception {
    twoSlotTransferCommits();
    singleTvarSmallCommits();
    writeMissAppendsDirect();
    duplicateReadSeesWrite();
    thirdTvarFallsThrough();
    reverseInsertionCommits();
    contendedRingConserves();
    orElseMergesSmallSlots();
    catchStmChildMergesSmall();
    retryParksThenWakesSmall();
    zeroAllocTwoSlotCommits();
    stalePairAbortsClean();
    staleSingleAbortsClean();
    stalePairSecondHeldAborts();
    emptyRetryAborts();
    conflictingChildrenCondemn();
    parkCancelLeavesNoResidue();
    versionsIncreaseMonotonically();
    if (!FAILURES.isEmpty()) {
      System.out.println("stm-twoslot-opt-cases FAIL " + FAILURES);
      System.exit(1);
    }
    System.out.println("stm-twoslot-opt-cases " + passed);
  }
}
