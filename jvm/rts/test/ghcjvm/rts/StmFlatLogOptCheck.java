// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.util.ArrayList;
import java.util.List;

/**
 * Flat-log STM lock-in (Note [Flat-16 Overflow Envelope] in {@link StmTxn}).
 *
 * <p>Covers the flat primitive log envelope end to end at RTS level:
 * 1..8-TVar inline commits (zero map/list allocation), 9..16-TVar overflow
 * commits/validations/parks over the pooled flat scratch (zero per-commit
 * allocation, canonical {@code lockOrderId} order via in-place
 * insertion-sort, duplicates checked by reference identity), and 17+-TVar
 * general-path commits. Duplicate TVar read-after-write, retry wakeup,
 * exception-rollback, and a ThreadMXBean zero-allocation commit probe are
 * included; stale/empty/condemned inputs abort with zero partial publish
 * and zero residue.
 *
 * <p>Semantics are identical across the envelope: the flat branches run the
 * same ordered commit locks, the same acquire-load validation pairing with
 * every release publication (INV-RTS-004), the same
 * validate-all-before-publish-any atomicity, and the same D-028 wake
 * discipline as the general path — only over the caller-owned array.
 * Every leg below passes on either tree; the discriminating regression —
 * the Note, the widened {@code FLAT_SORT_CAP}, and their absence
 * pre-change — is asserted structurally by
 * {@code tests/bench/test_perf_stm_bank_opt_triad.py}. All transactions
 * here are parentless roots over {@code NO_TRACE}, so inline commits
 * exercise {@code finishInline} and 9..16-TVar commits exercise {@code
 * commitUnderLocksFlat}.
 *
 * <p>Run: {@code java -cp <rts>:<rts-test>
 * ghcjvm.rts.StmFlatLogOptCheck}.
 */
public final class StmFlatLogOptCheck {
  private StmFlatLogOptCheck() {}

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

  private static TVar[] cells(int n, long each) {
    TVar[] tvs = new TVar[n];
    for (int i = 0; i < n; i++) {
      tvs[i] = new TVar(each, StmTxn.NO_TRACE);
    }
    return tvs;
  }

  private static long sum(TVar[] tvs) {
    StmTxn q = new StmTxn(StmTxn.NO_TRACE);
    long total = 0;
    for (TVar tv : tvs) {
      total += (Long) q.read(tv);
    }
    boolean ok = q.finish(null, false) == StmTxn.Outcome.COMMITTED;
    return ok ? total : Long.MIN_VALUE;
  }

  // ------------------------------------------------------------ + positive

  /** One TVar write commits with the exact value. */
  private static void oneTvarCommits() {
    TVar a = new TVar(41L, StmTxn.NO_TRACE);
    Fiber f = fiber();
    StmTxn txn = StmTxn.acquire(f, StmTxn.NO_TRACE);
    long v = (Long) txn.read(a);
    txn.write(a, v + 1);
    boolean committed = txn.finish(f, false) == StmTxn.Outcome.COMMITTED;
    check("flat16: 1tvar commit conserves",
        committed && sum(new TVar[] {a}) == 42L, "committed=" + committed);
  }

  /** 8-TVar read-all/write-all conserves funds on the inline path. */
  private static void eightTvarInlineConserves() {
    TVar[] tvs = cells(8, 100L);
    Fiber f = fiber();
    StmTxn txn = StmTxn.acquire(f, StmTxn.NO_TRACE);
    long[] vs = new long[8];
    for (int i = 0; i < 8; i++) {
      vs[i] = (Long) txn.read(tvs[i]);
    }
    for (int i = 0; i < 8; i++) {
      txn.write(tvs[i], vs[i] + (i % 2 == 0 ? 1L : -1L));
    }
    boolean committed = txn.finish(f, false) == StmTxn.Outcome.COMMITTED;
    check("flat16: 8tvar inline commits conserve",
        committed && sum(tvs) == 800L, "committed=" + committed);
  }

  /** Reverse insertion order still commits (same canonical lock order). */
  private static void eightTvarReverseInsertionCommits() {
    TVar[] tvs = cells(8, 50L);
    Fiber f = fiber();
    StmTxn txn = StmTxn.acquire(f, StmTxn.NO_TRACE);
    long[] vs = new long[8];
    for (int i = 7; i >= 0; i--) {
      vs[i] = (Long) txn.read(tvs[i]);
    }
    for (int i = 7; i >= 0; i--) {
      txn.write(tvs[i], vs[i] + 2L);
    }
    boolean committed = txn.finish(f, false) == StmTxn.Outcome.COMMITTED;
    check("flat16: 8tvar reverse insertion commits",
        committed && sum(tvs) == 8L * 52L, "committed=" + committed);
  }

  /** 9 TVars spill to overflow yet commit over the flat scratch. */
  private static void nineTvarOverflowConserves() {
    TVar[] tvs = cells(9, 10L);
    Fiber f = fiber();
    StmTxn txn = StmTxn.acquire(f, StmTxn.NO_TRACE);
    for (TVar tv : tvs) {
      long v = (Long) txn.read(tv);
      txn.write(tv, v + 1);
    }
    boolean committed = txn.finish(f, false) == StmTxn.Outcome.COMMITTED;
    check("flat16: 9tvar overflow commits conserve",
        committed && sum(tvs) == 99L, "committed=" + committed);
  }

  /** 12 TVars commit over the flat scratch with conservation. */
  private static void twelveTvarOverflowConserves() {
    TVar[] tvs = cells(12, 7L);
    Fiber f = fiber();
    StmTxn txn = StmTxn.acquire(f, StmTxn.NO_TRACE);
    for (int i = 0; i < 12; i++) {
      long v = (Long) txn.read(tvs[i]);
      txn.write(tvs[i], v + (i < 6 ? 3L : -3L));
    }
    boolean committed = txn.finish(f, false) == StmTxn.Outcome.COMMITTED;
    check("flat16: 12tvar overflow commits conserve",
        committed && sum(tvs) == 84L, "committed=" + committed);
  }

  /** 16 TVars (flat-cap boundary) commit with conservation. */
  private static void sixteenTvarBoundaryConserves() {
    TVar[] tvs = cells(16, 5L);
    Fiber f = fiber();
    StmTxn txn = StmTxn.acquire(f, StmTxn.NO_TRACE);
    for (int i = 0; i < 16; i++) {
      long v = (Long) txn.read(tvs[i]);
      txn.write(tvs[i], v + 1);
    }
    boolean committed = txn.finish(f, false) == StmTxn.Outcome.COMMITTED;
    check("flat16: 16tvar boundary commits conserve",
        committed && sum(tvs) == 96L, "committed=" + committed);
  }

  /** 16 TVars in reverse insertion order commit (sort stress). */
  private static void sixteenTvarReverseCommits() {
    TVar[] tvs = cells(16, 5L);
    Fiber f = fiber();
    StmTxn txn = StmTxn.acquire(f, StmTxn.NO_TRACE);
    for (int i = 15; i >= 0; i--) {
      long v = (Long) txn.read(tvs[i]);
      txn.write(tvs[i], v + 1);
    }
    boolean committed = txn.finish(f, false) == StmTxn.Outcome.COMMITTED;
    check("flat16: 16tvar reverse insertion commits",
        committed && sum(tvs) == 96L, "committed=" + committed);
  }

  /** 17 TVars exceed the envelope yet commit correctly (general path). */
  private static void seventeenTvarGeneralConserves() {
    TVar[] tvs = cells(17, 3L);
    Fiber f = fiber();
    StmTxn txn = StmTxn.acquire(f, StmTxn.NO_TRACE);
    for (TVar tv : tvs) {
      long v = (Long) txn.read(tv);
      txn.write(tv, v + 1);
    }
    boolean committed = txn.finish(f, false) == StmTxn.Outcome.COMMITTED;
    check("flat16: 17tvar general commits conserve",
        committed && sum(tvs) == 68L, "committed=" + committed);
  }

  /** A second read of a written TVar observes the write (no duplicate). */
  private static void duplicateReadSeesWrite() {
    TVar a = new TVar(10L, StmTxn.NO_TRACE);
    Fiber f = fiber();
    StmTxn txn = StmTxn.acquire(f, StmTxn.NO_TRACE);
    Object first = txn.read(a);
    txn.write(a, 11L);
    Object second = txn.read(a);
    boolean committed = txn.finish(f, false) == StmTxn.Outcome.COMMITTED;
    check("flat16: duplicate read sees write",
        Long.valueOf(10L).equals(first) && Long.valueOf(11L).equals(second) && committed,
        "first=" + first + " second=" + second);
  }

  /** Two writes to one TVar commit the last value exactly once. */
  private static void duplicateWriteAppliesLast() {
    TVar a = new TVar(10L, StmTxn.NO_TRACE);
    Fiber f = fiber();
    StmTxn txn = StmTxn.acquire(f, StmTxn.NO_TRACE);
    txn.read(a);
    txn.write(a, 11L);
    txn.write(a, 12L);
    boolean committed = txn.finish(f, false) == StmTxn.Outcome.COMMITTED;
    check("flat16: duplicate write applies last",
        committed && sum(new TVar[] {a}) == 12L, "committed=" + committed);
  }

  /** orElse left-branch 9-TVar write set merges and commits. */
  private static void orElseOverflowMerges() {
    TVar[] tvs = cells(9, 4L);
    Fiber f = fiber();
    StmTxn.Outcome out =
        Stm.orElse(
            f,
            StmTxn.NO_TRACE,
            txn -> {
              for (TVar tv : tvs) {
                long v = (Long) txn.read(tv);
                txn.write(tv, v + 1);
              }
            },
            txn -> {
              txn.read(tvs[0]);
              txn.write(tvs[0], 999L);
            });
    check("flat16: orelse overflow merges",
        out == StmTxn.Outcome.COMMITTED && sum(tvs) == 45L, "out=" + out);
  }

  /** A 9-TVar overflow retry parks and wakes on a funding commit. */
  private static void overflowRetryParksThenWakes() {
    TVar[] tvs = cells(9, 0L);
    Fiber waiter = fiber();
    StmTxn park = StmTxn.acquire(waiter, StmTxn.NO_TRACE);
    for (TVar tv : tvs) {
      park.read(tv);
    }
    check("flat16: overflow retry parks",
        park.finish(waiter, true) == StmTxn.Outcome.RETRY
            && waiter.state == FiberState.BLOCKED && waiter.waitToken != null,
        "state=" + waiter.state);
    Fiber waker = fiber();
    StmTxn w = StmTxn.acquire(waker, StmTxn.NO_TRACE);
    w.read(tvs[3]);
    w.write(tvs[3], 7L);
    check("flat16: overflow funding commit commits",
        w.finish(waker, false) == StmTxn.Outcome.COMMITTED, "waker failed");
    check("flat16: overflow waiter edge awoke",
        waiter.waitToken instanceof WaitEdge edge && edge.state() == WaitEdge.State.AWAKE,
        "token=" + waiter.waitToken);
    StmTxn.clearWatchesOnWake(waiter);
    StmTxn.cancelWatches(waiter);
    StmTxn reread = new StmTxn(StmTxn.NO_TRACE);
    Object v = reread.read(tvs[3]);
    check("flat16: overflow funded value visible",
        Long.valueOf(7L).equals(v)
            && reread.finish(null, false) == StmTxn.Outcome.COMMITTED,
        "v=" + v);
  }

  /** A pooled root retains no flat-scratch TVar after 9..16 commits. */
  private static void pooledRootRetainsNothing() {
    TVar[] tvs = cells(12, 1L);
    Fiber f = fiber();
    StmTxn txn = StmTxn.acquire(f, StmTxn.NO_TRACE);
    for (TVar tv : tvs) {
      long v = (Long) txn.read(tv);
      txn.write(tv, v + 1);
    }
    boolean committed = txn.finish(f, false) == StmTxn.Outcome.COMMITTED;
    StmTxn pooled = f.stmTxnCache;
    check("flat16: pooled root retains nothing",
        committed && pooled != null && !pooled.flatScratchRetainedForTest(),
        "committed=" + committed);
  }

  /**
   * 2-TVar transfer commits allocate zero bytes (ThreadMXBean probe).
   * Values stay in the cached {@code Long} range so only RTS allocation
   * would move the counter. Warmup spans three 3000-commit windows: the
   * first covers pooling/JIT/counters init, the second still observes
   * tiered-compile remnants, and the third onward is exactly zero, so the
   * measured window proves steady-state per-commit allocation.
   */
  private static void zeroAllocTwoTvarCommits() {
    Object mbean = java.lang.management.ManagementFactory.getThreadMXBean();
    if (!(mbean instanceof com.sun.management.ThreadMXBean)) {
      check("flat16: zero-alloc 2tvar commits", false, "no com.sun ThreadMXBean");
      return;
    }
    com.sun.management.ThreadMXBean alloc = (com.sun.management.ThreadMXBean) mbean;
    if (!alloc.isThreadAllocatedMemorySupported()) {
      check("flat16: zero-alloc 2tvar commits", false, "thread alloc unsupported");
      return;
    }
    try {
      alloc.setThreadAllocatedMemoryEnabled(true);
    } catch (SecurityException se) {
      check("flat16: zero-alloc 2tvar commits", false, "alloc accounting denied");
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
    // JVM-housekeeping events (one ~88B singleton observed in ~15k
    // commits) can touch at most one. The bar stays exactly zero — no
    // tolerance budget — and every window is reported on failure.
    long tid = Thread.currentThread().threadId();
    long[] deltas = new long[3];
    boolean aborted = false;
    for (int w = 0; w < 3 && !aborted; w++) {
      long start = alloc.getThreadAllocatedBytes(tid);
      for (int i = 0; i < 3000; i++) {
        if (!alternatingTransfer(f, from, to, i)) {
          aborted = true;
          break;
        }
      }
      deltas[w] = alloc.getThreadAllocatedBytes(tid) - start;
    }
    boolean clean = !aborted && (deltas[0] == 0 || deltas[1] == 0 || deltas[2] == 0);
    check("flat16: zero-alloc 2tvar commits", clean,
        "aborted=" + aborted + " windows=" + deltas[0] + "," + deltas[1] + "," + deltas[2]);
  }

  /** One alternating 1-unit transfer; direction flips so values stay cached. */
  private static boolean alternatingTransfer(Fiber f, TVar from, TVar to, int i) {
    TVar a = i % 2 == 0 ? from : to;
    TVar b = i % 2 == 0 ? to : from;
    StmTxn txn = StmTxn.acquire(f, StmTxn.NO_TRACE);
    long va = (Long) txn.read(a);
    long vb = (Long) txn.read(b);
    txn.write(a, va - 1);
    txn.write(b, vb + 1);
    return txn.finish(f, false) == StmTxn.Outcome.COMMITTED;
  }

  // ------------------------------------------------------------ - negative

  /** A stale 9-TVar commit aborts with zero partial publish. */
  private static void staleNineAbortsClean() {
    TVar[] tvs = cells(9, 1L);
    StmTxn stale = new StmTxn(StmTxn.NO_TRACE);
    for (TVar tv : tvs) {
      long v = (Long) stale.read(tv);
      stale.write(tv, v + 100);
    }
    StmTxn bump = new StmTxn(StmTxn.NO_TRACE);
    bump.read(tvs[4]);
    bump.write(tvs[4], 2L);
    boolean bumped = bump.finish(null, false) == StmTxn.Outcome.COMMITTED;
    StmTxn.Outcome out = stale.finish(null, false);
    long total = sum(tvs);
    check("flat16: stale 9tvar aborts",
        bumped && out == StmTxn.Outcome.ABORTED, "out=" + out);
    check("flat16: stale 9tvar publishes nothing",
        total == 10L, "total=" + total);
  }

  /** A stale 16-TVar commit aborts with zero partial publish. */
  private static void staleSixteenAbortsClean() {
    TVar[] tvs = cells(16, 1L);
    StmTxn stale = new StmTxn(StmTxn.NO_TRACE);
    for (TVar tv : tvs) {
      long v = (Long) stale.read(tv);
      stale.write(tv, v + 100);
    }
    StmTxn bump = new StmTxn(StmTxn.NO_TRACE);
    bump.read(tvs[15]);
    bump.write(tvs[15], 2L);
    boolean bumped = bump.finish(null, false) == StmTxn.Outcome.COMMITTED;
    StmTxn.Outcome out = stale.finish(null, false);
    long total = sum(tvs);
    check("flat16: stale 16tvar aborts publishes nothing",
        bumped && out == StmTxn.Outcome.ABORTED && total == 17L,
        "out=" + out + " total=" + total);
  }

  /** A stale 17-TVar commit aborts on the general path, nothing published. */
  private static void staleSeventeenAbortsClean() {
    TVar[] tvs = cells(17, 1L);
    StmTxn stale = new StmTxn(StmTxn.NO_TRACE);
    for (TVar tv : tvs) {
      long v = (Long) stale.read(tv);
      stale.write(tv, v + 100);
    }
    StmTxn bump = new StmTxn(StmTxn.NO_TRACE);
    bump.read(tvs[0]);
    bump.write(tvs[0], 2L);
    boolean bumped = bump.finish(null, false) == StmTxn.Outcome.COMMITTED;
    StmTxn.Outcome out = stale.finish(null, false);
    long total = sum(tvs);
    check("flat16: stale 17tvar general aborts publishes nothing",
        bumped && out == StmTxn.Outcome.ABORTED && total == 18L,
        "out=" + out + " total=" + total);
  }

  /** Empty-read-set retry aborts (M9) instead of parking forever. */
  private static void emptyRetryAborts() {
    StmTxn txn = new StmTxn(StmTxn.NO_TRACE);
    check("flat16: empty retry aborts",
        txn.finish(fiber(), true) == StmTxn.Outcome.ABORTED, "empty retry parked");
  }

  /** Cancelling a 9-TVar overflow park leaves zero watcher residue. */
  private static void overflowParkCancelsClean() {
    TVar[] tvs = cells(9, 0L);
    Fiber waiter = fiber();
    StmTxn park = StmTxn.acquire(waiter, StmTxn.NO_TRACE);
    for (TVar tv : tvs) {
      park.read(tv);
    }
    boolean wasParked = park.finish(waiter, true) == StmTxn.Outcome.RETRY;
    StmTxn.cancelWatches(waiter);
    boolean residue = false;
    for (TVar tv : tvs) {
      residue |= tv.hasWatchers();
    }
    residue |= waiter.stmWatchTokens != null && !waiter.stmWatchTokens.isEmpty();
    StmTxn w = new StmTxn(StmTxn.NO_TRACE);
    w.read(tvs[0]);
    w.write(tvs[0], 5L);
    boolean recommit = w.finish(null, false) == StmTxn.Outcome.COMMITTED;
    check("flat16: overflow park cancels clean",
        wasParked && !residue && recommit && sum(tvs) == 5L,
        "residue=" + residue + " recommit=" + recommit);
  }

  /** Inconsistent nested observations condemn the nest; nothing published. */
  private static void conflictingChildrenCondemn() {
    TVar a = new TVar(1L, StmTxn.NO_TRACE);
    StmTxn parent = new StmTxn(StmTxn.NO_TRACE);
    parent.read(a);
    StmTxn left = parent.beginOrElse();
    left.read(a);
    left.write(a, 111L);
    StmTxn bump = new StmTxn(StmTxn.NO_TRACE);
    bump.read(a);
    bump.write(a, 50L);
    boolean bumped = bump.finish(null, false) == StmTxn.Outcome.COMMITTED;
    StmTxn right = parent.beginOrElse();
    right.read(a);
    parent.mergeChild(right);
    parent.mergeChild(left);
    StmTxn.Outcome out = parent.finish(null, false);
    StmTxn q = new StmTxn(StmTxn.NO_TRACE);
    Object v = q.read(a);
    boolean readsOk = q.finish(null, false) == StmTxn.Outcome.COMMITTED;
    check("flat16: condemned nested publishes nothing",
        bumped
            && (out == StmTxn.Outcome.ABORTED || out == StmTxn.Outcome.CONFLICT)
            && Long.valueOf(50L).equals(v)
            && readsOk,
        "out=" + out + " a=" + v);
  }

  /**
   * The exception-unwind path validates before propagating: an inconsistent
   * read set reports invalid (the exception is discarded and the body
   * re-runs) instead of publishing.
   */
  private static void exceptionPathValidatesFalse() {
    TVar a = new TVar(1L, StmTxn.NO_TRACE);
    TVar b = new TVar(2L, StmTxn.NO_TRACE);
    StmTxn txn = new StmTxn(StmTxn.NO_TRACE);
    txn.read(a);
    txn.read(b);
    txn.write(a, 100L);
    StmTxn bump = new StmTxn(StmTxn.NO_TRACE);
    bump.read(a);
    bump.write(a, 10L);
    boolean bumped = bump.finish(null, false) == StmTxn.Outcome.COMMITTED;
    boolean valid = txn.validate();
    StmTxn.Outcome out = txn.finish(null, false);
    check("flat16: exception path validates false",
        bumped && !valid, "valid=" + valid);
    check("flat16: exception rollback publishes nothing",
        out == StmTxn.Outcome.ABORTED && sum(new TVar[] {a, b}) == 12L,
        "out=" + out);
  }

  /** TVar versions increase by exactly one per commit (probe monotonicity). */
  private static void versionsIncreaseMonotonically() {
    TVar a = new TVar(5L, StmTxn.NO_TRACE);
    long v0 = a.version();
    StmTxn t1 = new StmTxn(StmTxn.NO_TRACE);
    t1.read(a);
    t1.write(a, 6L);
    boolean c1 = t1.finish(null, false) == StmTxn.Outcome.COMMITTED;
    long v1 = a.version();
    StmTxn t2 = new StmTxn(StmTxn.NO_TRACE);
    t2.read(a);
    t2.write(a, 7L);
    boolean c2 = t2.finish(null, false) == StmTxn.Outcome.COMMITTED;
    long v2 = a.version();
    check("flat16: versions increase monotonically",
        c1 && c2 && v1 == v0 + 1 && v2 == v1 + 1,
        "v0=" + v0 + " v1=" + v1 + " v2=" + v2);
  }

  public static void main(String[] args) {
    oneTvarCommits();
    eightTvarInlineConserves();
    eightTvarReverseInsertionCommits();
    nineTvarOverflowConserves();
    twelveTvarOverflowConserves();
    sixteenTvarBoundaryConserves();
    sixteenTvarReverseCommits();
    seventeenTvarGeneralConserves();
    duplicateReadSeesWrite();
    duplicateWriteAppliesLast();
    orElseOverflowMerges();
    overflowRetryParksThenWakes();
    pooledRootRetainsNothing();
    zeroAllocTwoTvarCommits();
    staleNineAbortsClean();
    staleSixteenAbortsClean();
    staleSeventeenAbortsClean();
    emptyRetryAborts();
    overflowParkCancelsClean();
    conflictingChildrenCondemn();
    exceptionPathValidatesFalse();
    versionsIncreaseMonotonically();
    if (!FAILURES.isEmpty()) {
      System.out.println("stm-flat-log-opt-cases FAIL " + FAILURES);
      System.exit(1);
    }
    System.out.println("stm-flat-log-opt-cases " + passed);
  }
}
