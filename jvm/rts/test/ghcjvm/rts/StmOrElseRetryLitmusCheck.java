// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.util.ArrayList;
import java.util.List;
import java.util.concurrent.CountDownLatch;
import java.util.concurrent.TimeUnit;
import java.util.concurrent.atomic.AtomicLong;
import java.util.concurrent.atomic.AtomicReference;

/**
 * Batch 32 Slot 6A (Class M): RTS STM {@code retry} / {@code orElse} /
 * {@code catchSTM} contention and TSO wakeup litmus.
 *
 * <p>Runs the same legs in BOTH default and {@code fastRuntime} modes with
 * identical verdicts (the mode only changes which inline path retires the
 * operation; every leg below asserts the same semantic outcome either way).
 *
 * <p>INV-QUAL-007 triad: this file is the regression pin (exact leg names
 * below fail before any fix and pass after) plus the positive (+) valid /
 * boundary legs and the negative (-) refusal / invalid-input legs; see
 * {@code tests/foundation/test_rts_stm_retry_litmus_triad.py}.
 *
 * <ul>
 *   <li>Deep nested {@code orElse} + partial {@code retry}: left-branch
 *   writes roll back cleanly before the right branch runs, while a
 *   dual-{@code retry} unions both branches' read sets into one parked
 *   watch group (INV-RTS-002).</li>
 *   <li>Multi-worker contended commit conflict retries (losers observe a
 *   conflict outcome and re-run; no lost updates) plus waking several
 *   blocked {@code retry} waiters with one commit to a watched {@code
 *   TVar} (INV-RTS-001, INV-QUAL-003).</li>
 *   <li>{@code throwTo} async deferral inside {@code atomically} /
 *   {@code catchSTM} respecting {@link MaskFrame} (masked-uninterruptible
 *   parks defer with the park intact; delivery after the unmask clears the
 *   watches) without committing partial transaction writes
 *   (INV-RTS-002).</li>
 *   <li>Negative fail-closed/boundary invariants: an invalid outer-write
 *   after abort publishes nothing, {@code readTVar#}/{@code writeTVar#}
 *   outside {@code atomically#} refuse loudly, an empty-read-set {@code
 *   retry} aborts instead of parking forever, and stale retry-waiter
 *   state never leaks a wake (INV-RTS-004).</li>
 * </ul>
 */
public final class StmOrElseRetryLitmusCheck {
  private StmOrElseRetryLitmusCheck() {}

  private static int failures;

  private static void check(String name, boolean ok, String detail) {
    System.out.println((ok ? "ok " : "FAIL ") + name + (ok ? "" : ": " + detail));
    if (!ok) {
      failures++;
    }
  }

  private static void joinGuarded(Thread t, String name) throws InterruptedException {
    t.join(120_000);
    check("sor:" + name + "-joins", !t.isAlive(), "thread still alive after 120s");
  }

  private static long wakeCount(List<String> trace) {
    long n = 0;
    for (String e : trace) {
      if ("stm-wake".equals(e)) {
        n++;
      }
    }
    return n;
  }

  private static Object readCommitted(TVar tv) {
    List<String> trace = new ArrayList<>();
    Scheduler probeSched = new Scheduler(1);
    try {
      Fiber probe = probeSched.newFiber(0);
      StmTxn txn = StmTxn.acquire(probe, trace);
      Object v = txn.read(tv);
      StmTxn.Outcome out = txn.finish(probe, false);
      if (out != StmTxn.Outcome.COMMITTED) {
        throw new AssertionError("audit read did not commit: " + out);
      }
      return v;
    } finally {
      RtsSwitchPoints.resetForTests();
    }
  }

  public static void main(String[] args) throws Exception {
    failures = 0;
    String mode = System.getProperty("ghcjvm.fastRuntime", "unset");
    System.out.println("stm-orelse-retry mode=ghcjvm.fastRuntime:" + mode);
    checkNestedOrElseRollbackAndUnion();
    checkContendedCommitAndMultiWake();
    checkThrowToDeferralAndCatchStm();
    checkNegativeFailClosed();
    if (failures != 0) {
      System.exit(1);
    }
    System.out.println("stm-orelse-retry-litmus-cases ok");
  }

  // ------------------- deep nested orElse + partial retry
  //
  // Left branch reads gateA, stages a scratch write, then retries through a
  // nested child whose reads merge but whose writes are dropped: the right
  // branch (itself a nested child merge) commits alone, so the scratch cell
  // keeps its old value while the published cell lands. A second orElse
  // retries on BOTH branches and therefore parks on the union of the two
  // read sets: one commit to the right-branch TVar wakes the waiter, and
  // the retained resume body re-runs to a commit.

  private static void checkNestedOrElseRollbackAndUnion() {
    RtsSwitchPoints.resetForTests();
    List<String> trace = new ArrayList<>();
    Scheduler s = new Scheduler(1);
    s.bindCarrier(0);
    try {
      TVar gateA = Stm.newTVar(Integer.valueOf(0), trace);
      TVar gateB = Stm.newTVar(Integer.valueOf(0), trace);
      TVar scratch = Stm.newTVar(Integer.valueOf(0), trace);
      TVar published = Stm.newTVar(Integer.valueOf(-1), trace);

      // Positive (+): left-branch partial writes roll back; nested right
      // child merges and commits.
      Fiber f = s.newFiber(0);
      StmTxn.Outcome o =
          Stm.orElse(
              f,
              trace,
              left -> {
                StmTxn child = left.beginOrElse();
                child.read(gateA);
                child.write(scratch, Integer.valueOf(999));
                child.requestRetry();
                left.mergeReads(child);
                Stm.retry();
              },
              right -> {
                StmTxn inner = right.beginOrElse();
                inner.read(gateB);
                inner.write(published, Integer.valueOf(7));
                right.mergeChild(inner);
              });
      check("sor:orelse-left-rollback-commits", o == StmTxn.Outcome.COMMITTED, "o=" + o);
      check("sor:orelse-trace-marks-branch", trace.contains("stm-orelse"), trace.toString());
      check("sor:orelse-right-published",
          Integer.valueOf(7).equals(readCommitted(published)), "");
      check("sor:orelse-left-scratch-rolled-back",
          Integer.valueOf(0).equals(readCommitted(scratch)), "");

      // Regression: dual retry parks on the UNION of both branches' reads.
      TVar gateC = Stm.newTVar(Integer.valueOf(0), trace);
      TVar gateD = Stm.newTVar(Integer.valueOf(0), trace);
      TVar result = Stm.newTVar(Integer.valueOf(-1), trace);
      Fiber waiter = s.newFiber(0);
      StmTxn.Outcome parked =
          Stm.orElse(
              waiter,
              trace,
              left -> {
                int v = ((Integer) left.read(gateC)).intValue();
                if (v < 1) {
                  Stm.retry();
                }
                left.write(result, Integer.valueOf(100));
              },
              right -> {
                int v = ((Integer) right.read(gateD)).intValue();
                if (v < 1) {
                  Stm.retry();
                }
                right.write(result, Integer.valueOf(200));
              });
      check("sor:orelse-dual-retry-parks", parked == StmTxn.Outcome.RETRY, "o=" + parked);
      check("sor:orelse-union-blocked-head",
          waiter.state == FiberState.BLOCKED && waiter.blockedOn == gateC,
          "state=" + waiter.state + " blockedOn=" + waiter.blockedOn);
      check("sor:orelse-union-watch-count",
          waiter.stmWatchTokens != null && waiter.stmWatchTokens.size() == 2,
          "watches=" + waiter.stmWatchTokens);
      check("sor:orelse-resume-armed", waiter.stmResumeBody != null, "");
      // One commit to the RIGHT-branch TVar must wake the union park.
      Fiber writer = s.newFiber(0);
      StmTxn.Outcome committed =
          Stm.atomically(writer, trace, txn -> txn.write(gateD, Integer.valueOf(1)));
      check("sor:orelse-union-commit", committed == StmTxn.Outcome.COMMITTED, "o=" + committed);
      s.caps.get(0).drainInbox();
      check("sor:orelse-union-woken",
          waiter.state == FiberState.READY && waiter.blockedOn == null
              && (waiter.stmWatchTokens == null || waiter.stmWatchTokens.isEmpty()),
          "state=" + waiter.state + " blockedOn=" + waiter.blockedOn);
      // The retained body re-runs the orElse: gateC still 0 (left retries),
      // gateD now 1, so the right branch commits.
      StmTxn.Outcome resumed = Stm.resumeIfPending(waiter);
      check("sor:orelse-resume-commits", resumed == StmTxn.Outcome.COMMITTED, "o=" + resumed);
      check("sor:orelse-resume-disarms",
          waiter.stmResumeBody == null
              && (waiter.stmWatchTokens == null || waiter.stmWatchTokens.isEmpty()),
          "");
      check("sor:orelse-resume-value",
          Integer.valueOf(200).equals(readCommitted(result)), "");
      // The untouched left gate still reads 0: no phantom merge happened.
      check("sor:orelse-left-gate-untouched",
          Integer.valueOf(0).equals(readCommitted(gateC)), "");
    } finally {
      try {
        s.unbindCarrier(0);
      } finally {
        RtsSwitchPoints.resetForTests();
      }
    }
  }

  // ------------------- contended commits + multi-waiter wake
  //
  // A stale reader observes a conflict outcome (never a silent commit) and
  // a fresh re-run lands; gated multi-threaded increments conserve every
  // update through the contended CAS path; one commit wakes every parked
  // retry waiter on the watched TVar.

  private static void checkContendedCommitAndMultiWake() throws InterruptedException {
    RtsSwitchPoints.resetForTests();
    List<String> trace = new ArrayList<>();
    Scheduler s = new Scheduler(1);
    s.bindCarrier(0);
    try {
      // Regression: stale snapshot fails the commit validation.
      TVar cell = Stm.newTVar(Integer.valueOf(0), trace);
      Fiber staleF = s.newFiber(0);
      StmTxn stale = StmTxn.acquire(staleF, trace);
      stale.read(cell);
      stale.write(cell, Integer.valueOf(999));
      Fiber writerF = s.newFiber(0);
      StmTxn.Outcome w =
          Stm.atomically(writerF, trace, txn -> txn.write(cell, Integer.valueOf(1)));
      check("sor:conflict-writer-lands", w == StmTxn.Outcome.COMMITTED, "o=" + w);
      check("sor:conflict-stale-aborts",
          stale.finish(staleF, false) == StmTxn.Outcome.ABORTED,
          "stale committed over a newer version");
      check("sor:conflict-no-partial-publish",
          Integer.valueOf(1).equals(readCommitted(cell)), "");
      // Positive (+): a fresh re-run over the new version lands.
      Fiber freshF = s.newFiber(0);
      StmTxn.Outcome fresh =
          Stm.atomically(freshF, trace,
              txn -> txn.write(cell, ((Integer) txn.read(cell)).intValue() + 1));
      check("sor:conflict-retry-lands", fresh == StmTxn.Outcome.COMMITTED, "o=" + fresh);
      check("sor:conflict-sum-conserved",
          Integer.valueOf(2).equals(readCommitted(cell)), "");

      // Positive (+): gated multi-worker increments conserve every update.
      final TVar counter = Stm.newTVar(Integer.valueOf(0));
      final int workers = 4;
      final int perWorker = 250;
      // A start gate alone lets a fast carrier finish all 250 increments
      // before another worker reads the counter. Hold the first snapshots
      // until all workers have seen version zero, then let commits race.
      final CountDownLatch firstReads = new CountDownLatch(workers);
      final AtomicLong conflicts = new AtomicLong();
      final AtomicReference<Throwable> err = new AtomicReference<>();
      List<Thread> threads = new ArrayList<>();
      for (int k = 0; k < workers; k++) {
        Thread t =
            new Thread(
                () -> {
                  try {
                    Fiber self = s.newFiber(0);
                    for (int i = 0; i < perWorker; i++) {
                      for (int attempt = 0; ; attempt++) {
                        if (attempt >= 100_000) {
                          throw new AssertionError("increment never landed");
                        }
                        StmTxn txn = StmTxn.acquire(self, StmTxn.NO_TRACE);
                        int v = ((Integer) txn.read(counter)).intValue();
                        if (i == 0 && attempt == 0) {
                          firstReads.countDown();
                          if (!firstReads.await(30, TimeUnit.SECONDS) || v != 0) {
                            throw new AssertionError("workers did not share the initial snapshot");
                          }
                        }
                        txn.write(counter, Integer.valueOf(v + 1));
                        StmTxn.Outcome out = txn.finish(self, false);
                        if (out == StmTxn.Outcome.COMMITTED) {
                          break;
                        }
                        conflicts.incrementAndGet();
                      }
                    }
                  } catch (Throwable th) {
                    err.compareAndSet(null, th);
                  }
                },
                "sor-counter-" + k);
        threads.add(t);
      }
      for (Thread t : threads) {
        t.start();
      }
      for (Thread t : threads) {
        joinGuarded(t, "counter-" + t.getName());
      }
      check("sor:contended-noError", err.get() == null,
          err.get() == null ? "" : err.get().toString());
      check("sor:contended-saw-conflicts", conflicts.get() >= workers - 1,
          "conflicts=" + conflicts.get());
      check("sor:contended-sum-conserved",
          Integer.valueOf(workers * perWorker).equals(readCommitted(counter)),
          "conflicts=" + conflicts.get());

      // Positive (+): one commit wakes every blocked retry waiter.
      final int waiters = 4;
      TVar gateW = Stm.newTVar(Integer.valueOf(0), trace);
      List<Fiber> parked = new ArrayList<>();
      for (int k = 0; k < waiters; k++) {
        Fiber wf = s.newFiber(0);
        StmTxn txn = StmTxn.acquire(wf, trace);
        txn.read(gateW);
        check("sor:multiwake-parks-" + k,
            txn.finish(wf, true) == StmTxn.Outcome.RETRY, "");
        parked.add(wf);
      }
      for (int k = 0; k < waiters; k++) {
        check("sor:multiwake-blocked-" + k,
            parked.get(k).state == FiberState.BLOCKED, "state=" + parked.get(k).state);
      }
      Fiber waker = s.newFiber(0);
      check("sor:multiwake-commit",
          Stm.atomically(waker, trace, txn -> txn.write(gateW, Integer.valueOf(1)))
              == StmTxn.Outcome.COMMITTED,
          "");
      s.caps.get(0).drainInbox();
      for (int k = 0; k < waiters; k++) {
        Fiber wf = parked.get(k);
        check("sor:multiwake-ready-" + k,
            wf.state == FiberState.READY && wf.blockedOn == null
                && (wf.stmWatchTokens == null || wf.stmWatchTokens.isEmpty()),
            "state=" + wf.state + " blockedOn=" + wf.blockedOn);
      }
      check("sor:multiwake-value",
          Integer.valueOf(1).equals(readCommitted(gateW)), "");
    } finally {
      try {
        s.unbindCarrier(0);
      } finally {
        RtsSwitchPoints.resetForTests();
      }
    }
  }

  // ------------------- throwTo deferral inside atomically / catchSTM
  //
  // A fiber parked on retry under MASKED_UNINTERRUPTIBLE (mask carried on
  // the explicit Haskell stack via MaskFrame, INV-STACK-002/003) defers an
  // async throwTo with the park intact and the bank sum untouched; after
  // the inline unmask restores the previous mask the same throwTo delivers
  // and clears the watches. catchSTM child abort retains reads and drops
  // writes, and a validated child merges exactly once.

  private static void checkThrowToDeferralAndCatchStm() {
    RtsSwitchPoints.resetForTests();
    List<String> trace = new ArrayList<>();
    Scheduler s = new Scheduler(1);
    s.bindCarrier(0);
    try {
      Capability cap = s.caps.get(0);
      // MaskFrame geometry: the mask rides the explicit stack and the
      // inline unmask restores it (both runtime modes).
      Fiber mf = s.newFiber(0);
      mf.mask = Abi.UNMASKED;
      int base = mf.stackDepthRefs();
      check("sor:mask-push", MaskFrame.push(mf, mf.mask), "");
      mf.mask = Abi.MASKED_UNINTERRUPTIBLE;
      int depth = mf.stackDepthRefs();
      check("sor:mask-top", mf.topInfo() == MaskFrame.frame(), "");
      // The boolean is only an inline-continuation hint (mode-dependent by
      // design); the semantic outcome — mask restored — is identical in
      // both modes, so like the JMM litmus this leg ignores it.
      MaskFrame.finishInline(mf, depth, null);
      check("sor:mask-restored", mf.mask == Abi.UNMASKED, "mask=" + mf.mask);
      check("sor:mask-popped", mf.stackDepthRefs() == base, "");

      // STM bank whose sum must survive the whole deferral dance.
      final TVar[] acc = new TVar[4];
      for (int i = 0; i < acc.length; i++) {
        acc[i] = Stm.newTVar(Integer.valueOf(i), trace);
      }
      Fiber waiter = s.newFiber(0);
      check("sor:defer-push", MaskFrame.push(waiter, waiter.mask), "");
      waiter.mask = Abi.MASKED_UNINTERRUPTIBLE;
      int mdepth = waiter.stackDepthRefs();
      StmTxn park = StmTxn.acquire(waiter, trace);
      for (TVar tv : acc) {
        park.read(tv);
      }
      check("sor:defer-parks", park.finish(waiter, true) == StmTxn.Outcome.RETRY, "");
      int watches = waiter.stmWatchTokens == null ? 0 : waiter.stmWatchTokens.size();
      check("sor:defer-watches-registered", watches == acc.length, "watches=" + watches);
      Fiber sender = s.newFiber(0);
      sender.scheduler = s;
      sender.capId = 0;
      sender.mountedCap = cap;
      String res = s.throwTo(sender, waiter, new HsException(HsException.USER, "sor"));
      check("sor:defer-masked-defers", "blocked".equals(res), "res=" + res);
      check("sor:defer-park-intact",
          waiter.state == FiberState.BLOCKED && waiter.blockedOn == acc[0]
              && waiter.stmWatchTokens != null
              && waiter.stmWatchTokens.size() == watches,
          "state=" + waiter.state);
      Fiber auditor = s.newFiber(0);
      StmTxn audit = StmTxn.acquire(auditor, StmTxn.NO_TRACE);
      long sum = 0L;
      for (TVar tv : acc) {
        sum += ((Integer) audit.read(tv)).intValue();
      }
      check("sor:defer-sum-intact",
          audit.finish(auditor, false) == StmTxn.Outcome.COMMITTED && sum == 6L,
          "sum=" + sum);
      // Inline unmask at the safe point, then the deferred async delivers.
      // The boolean is only an inline-continuation hint (mode-dependent by
      // design); the semantic outcome — mask restored — is identical in
      // both modes.
      MaskFrame.finishInline(waiter, mdepth, null);
      check("sor:defer-mask-restored", waiter.mask == Abi.UNMASKED, "mask=" + waiter.mask);
      Fiber sender2 = s.newFiber(0);
      sender2.scheduler = s;
      sender2.capId = 0;
      sender2.mountedCap = cap;
      String res2 = s.throwTo(sender2, waiter, new HsException(HsException.USER, "sor2"));
      check("sor:defer-delivers-after-unmask", "delivered".equals(res2), "res=" + res2);
      check("sor:defer-cleared",
          waiter.blockedOn == null
              && (waiter.stmWatchTokens == null || waiter.stmWatchTokens.isEmpty()),
          "blockedOn=" + waiter.blockedOn);
      check("sor:defer-sum-still-intact",
          Integer.valueOf(0).equals(readCommitted(acc[0]))
              && Integer.valueOf(3).equals(readCommitted(acc[3])),
          "");

      // catchSTM child abort: reads retained in the parent, writes dropped.
      TVar gate = Stm.newTVar(Integer.valueOf(5), trace);
      TVar scratch = Stm.newTVar(Integer.valueOf(0), trace);
      Fiber pf = s.newFiber(0);
      StmTxn parent = StmTxn.acquire(pf, trace);
      parent.read(gate);
      StmTxn child = parent.beginOrElse();
      child.read(gate);
      child.write(scratch, Integer.valueOf(77));
      StmCatchOps.abortChild(parent, child);
      check("sor:catch-abort-retains-reads",
          parent.readsSnapshot().containsKey(gate), parent.readsSnapshot().toString());
      check("sor:catch-abort-drops-writes",
          !parent.writesSnapshot().containsKey(scratch),
          parent.writesSnapshot().toString());
      check("sor:catch-abort-parent-commits",
          parent.finish(pf, false) == StmTxn.Outcome.COMMITTED, "");
      check("sor:catch-abort-no-partial-publish",
          Integer.valueOf(0).equals(readCommitted(scratch))
              && Integer.valueOf(5).equals(readCommitted(gate)),
          "");

      // catchSTM validated child: merges exactly once, then commits.
      Fiber qf = s.newFiber(0);
      StmTxn parent2 = StmTxn.acquire(qf, trace);
      StmTxn child2 = parent2.beginOrElse();
      child2.read(gate);
      child2.write(scratch, Integer.valueOf(11));
      check("sor:catch-child-merges",
          parent2.commitChildEx(child2) == StmTxn.ChildCommit.MERGED, "");
      check("sor:catch-child-write-visible",
          parent2.writesSnapshot().containsKey(scratch), "");
      check("sor:catch-child-parent-commits",
          parent2.finish(qf, false) == StmTxn.Outcome.COMMITTED, "");
      check("sor:catch-child-published",
          Integer.valueOf(11).equals(readCommitted(scratch)), "");
    } finally {
      try {
        s.unbindCarrier(0);
      } finally {
        RtsSwitchPoints.resetForTests();
      }
    }
  }

  // ------------------- negative fail-closed / boundary invariants
  //
  // Empty-read-set retry aborts instead of parking forever, STM primitives
  // outside atomically refuse loudly without touching cells, an aborted
  // transaction publishes nothing, and cancelled/stale retry state never
  // leaks a wake.

  private static void checkNegativeFailClosed() {
    RtsSwitchPoints.resetForTests();
    List<String> trace = new ArrayList<>();
    Scheduler s = new Scheduler(1);
    s.bindCarrier(0);
    try {
      // Negative (-): empty-read-set retry aborts, parks nothing.
      Fiber ef = s.newFiber(0);
      StmTxn empty = StmTxn.acquire(ef, trace);
      check("sor:neg-empty-retry-aborts",
          empty.finish(ef, true) == StmTxn.Outcome.ABORTED, "");
      check("sor:neg-empty-no-park",
          ef.state != FiberState.BLOCKED && ef.blockedOn == null
              && (ef.stmWatchTokens == null || ef.stmWatchTokens.isEmpty()),
          "state=" + ef.state);

      // Negative (-): STM primitives outside atomically refuse loudly.
      TVar cell = Stm.newTVar(Integer.valueOf(3), trace);
      Fiber stray = s.newFiber(0);
      boolean readRefused = false;
      try {
        Stm.readTVar(stray, cell);
      } catch (IllegalStateException expected) {
        readRefused = true;
      }
      check("sor:neg-read-outside-refuses", readRefused, "");
      boolean writeRefused = false;
      try {
        Stm.writeTVar(stray, cell, Integer.valueOf(4));
      } catch (IllegalStateException expected) {
        writeRefused = true;
      }
      check("sor:neg-write-outside-refuses", writeRefused, "");
      check("sor:neg-outside-untouched",
          Integer.valueOf(3).equals(readCommitted(cell)), "");

      // Negative (-): an aborted transaction publishes nothing.
      TVar bank = Stm.newTVar(Integer.valueOf(10), trace);
      Fiber doomedF = s.newFiber(0);
      StmTxn doomed = StmTxn.acquire(doomedF, trace);
      doomed.read(bank);
      doomed.write(bank, Integer.valueOf(999));
      Fiber winnerF = s.newFiber(0);
      check("sor:neg-winner-lands",
          Stm.atomically(winnerF, trace, txn -> txn.write(bank, Integer.valueOf(11)))
              == StmTxn.Outcome.COMMITTED,
          "");
      check("sor:neg-doomed-aborts",
          doomed.finish(doomedF, false) == StmTxn.Outcome.ABORTED, "");
      check("sor:neg-abort-publishes-nothing",
          Integer.valueOf(11).equals(readCommitted(bank)), "");

      // Negative (-): cancelled retry state never leaks a wake.
      TVar gate = Stm.newTVar(Integer.valueOf(0), trace);
      Fiber waiter = s.newFiber(0);
      StmTxn txn = StmTxn.acquire(waiter, trace);
      txn.read(gate);
      check("sor:neg-cancel-parks", txn.finish(waiter, true) == StmTxn.Outcome.RETRY, "");
      check("sor:neg-cancel-blocked", waiter.state == FiberState.BLOCKED, "");
      long token = waiter.stmWatchTokens.get(0).token;
      check("sor:neg-cancel-removes-once", gate.cancelWatch(waiter, token), "");
      check("sor:neg-cancel-stale-refuses", !gate.cancelWatch(waiter, token), "");
      long wakesBefore = wakeCount(trace);
      Stm.cancel(waiter);
      check("sor:neg-cancel-cleared",
          waiter.state == FiberState.READY && waiter.blockedOn == null
              && (waiter.stmWatchTokens == null || waiter.stmWatchTokens.isEmpty()),
          "state=" + waiter.state + " blockedOn=" + waiter.blockedOn);
      Fiber writer = s.newFiber(0);
      check("sor:neg-cancel-commit",
          Stm.atomically(writer, trace, t -> t.write(gate, Integer.valueOf(1)))
              == StmTxn.Outcome.COMMITTED,
          "");
      s.caps.get(0).drainInbox();
      check("sor:neg-cancel-no-stale-wake",
          wakeCount(trace) == wakesBefore && waiter.state == FiberState.READY
              && waiter.blockedOn == null
              && (waiter.stmWatchTokens == null || waiter.stmWatchTokens.isEmpty()),
          "state=" + waiter.state);
      check("sor:neg-cancel-value-lands",
          Integer.valueOf(1).equals(readCommitted(gate)), "");

      // Boundary: the pooled root retains no guest references after commit.
      Fiber pooledF = s.newFiber(0);
      StmTxn.Outcome ok =
          Stm.atomically(pooledF, trace, t -> t.write(gate, Integer.valueOf(2)));
      check("sor:pool-commit", ok == StmTxn.Outcome.COMMITTED, "o=" + ok);
      StmTxn pooled = pooledF.stmTxnCache;
      check("sor:pool-cached", pooled != null, "");
      if (pooled != null) {
        check("sor:pool-no-retained-refs", !pooled.flatScratchRetainedForTest(), "");
        check("sor:pool-log-scrubbed",
            pooled.readsSnapshot().isEmpty() && pooled.writesSnapshot().isEmpty(),
            pooled.readsSnapshot().toString());
      }
      check("sor:pool-value-lands",
          Integer.valueOf(2).equals(readCommitted(gate)), "");
    } finally {
      try {
        s.unbindCarrier(0);
      } finally {
        RtsSwitchPoints.resetForTests();
      }
    }
  }
}
