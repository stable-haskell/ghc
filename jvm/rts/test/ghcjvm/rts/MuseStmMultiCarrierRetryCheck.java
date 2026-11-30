// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.util.ArrayList;
import java.util.Collections;
import java.util.List;
import java.util.concurrent.CountDownLatch;
import java.util.concurrent.TimeUnit;
import java.util.concurrent.atomic.AtomicReference;

/**
 * D-028 multi-carrier regression: a multi-TVar STM retry parked on one
 * capability must wake exactly once (never dropped, never duplicated) when
 * the commit, the park, or an async cancel runs on another platform thread.
 *
 * <p>Single-threaded coverage already exists ({@link StmMultiTVarRetryCheck},
 * {@link StmRetryCancelRaceCheck}, {@link StmWakeGenerationCheck}); those
 * checks order every interleaving through one carrier or a seam hook. This
 * check is the Goal 0023 two-platform-thread evidence for the STM retry
 * block kind: real {@link Thread} carriers race a park against a commit
 * (non-last and last TVar) and a commit against a cancel.
 *
 * <p>D-028 observation-point discipline (darwin-5 job-0062): the commit's
 * exactly-once claim ({@link TVar#collectRetryWakes}) clears the fiber watch
 * list EAGERLY in the same {@link RtsLock} section as the claim — before the
 * wake is posted and long before either carrier joins. By join time the fiber
 * list is therefore always empty on the RETRY path, while {@code waitToken}
 * (the canonical edge) and {@code blockedOn} (the canonical head TVar) stay
 * put until the owner drain. A post-join assertion on the pre-drain fiber
 * list can never observe the registration it names. Registration shape (both
 * watches share the canonical first-read token) is pinned instead by the
 * deterministic park-then-commit legs below, where no concurrent claimer
 * exists; the two-thread races assert only end-state and counts, which hold
 * in every schedule: a commit that wins before park validation reports
 * CONFLICT with no registration and no wake; a park that registers first
 * yields exactly one canonical wake; a cancel raced with a commit ends READY
 * with at most one wake.
 *
 * <p>Source-only check (host hold: EXECUTION UNRUN). Uses only pre-existing
 * seams ({@link StmTxn}, {@link TVar}, {@link Stm}, {@link Scheduler},
 * {@link WaitEdge}); no new production hooks. On the pre-D-028 code the
 * non-last-write race strands the fiber BLOCKED after the owner drain
 * (wrong-edge wake refused), so that leg fails without the fix.
 */
public final class MuseStmMultiCarrierRetryCheck {
  private MuseStmMultiCarrierRetryCheck() {}

  private static final long WAIT_SECONDS = 10;

  private static final List<String> FAILURES = Collections.synchronizedList(new ArrayList<>());
  private static int passed;

  private static void check(String name, boolean ok, String detail) {
    System.out.println((ok ? "ok " : "FAIL ") + name + (ok ? "" : ": " + detail));
    if (ok) {
      passed++;
    } else {
      FAILURES.add(name);
    }
  }

  private static long wakeCount(List<String> trace) {
    synchronized (trace) {
      long n = 0;
      for (String s : trace) {
        if ("stm-wake".equals(s)) {
          n++;
        }
      }
      return n;
    }
  }

  private static void await(CountDownLatch latch, String detail) {
    try {
      if (!latch.await(WAIT_SECONDS, TimeUnit.SECONDS)) {
        throw new AssertionError("schedule timeout: " + detail);
      }
    } catch (InterruptedException problem) {
      Thread.currentThread().interrupt();
      throw new AssertionError("interrupted: " + detail, problem);
    }
  }

  private static void joinBounded(Thread thread, String detail) {
    try {
      thread.join(TimeUnit.SECONDS.toMillis(WAIT_SECONDS));
    } catch (InterruptedException problem) {
      Thread.currentThread().interrupt();
      throw new AssertionError("interrupted joining: " + detail, problem);
    }
    if (thread.isAlive()) {
      throw new AssertionError("owned thread did not exit: " + detail);
    }
  }

  /**
   * Establish both read snapshots on [a, b] (read order fixes the canonical
   * first edge). Split from the finish so a two-thread race can gate the
   * park-finish vs commit window on completed reads: a commit that wins after
   * the reads but before park validation reports CONFLICT, and a commit can
   * no longer slip entirely before the reads and strand a legitimate park
   * with no future wake.
   */
  private static StmTxn beginReadAB(TVar a, TVar b, List<String> trace) {
    StmTxn txn = new StmTxn(trace);
    txn.read(a);
    txn.read(b);
    return txn;
  }

  /** Park {@code f} on reads [a, b] (read order fixes the canonical first edge). */
  private static StmTxn.Outcome parkAB(Fiber f, TVar a, TVar b, List<String> trace) {
    return beginReadAB(a, b, trace).finish(f, true);
  }

  private static StmTxn.Outcome commitWrite(Fiber w, TVar tv, Object value, List<String> trace) {
    StmTxn txn = new StmTxn(trace);
    txn.write(tv, value);
    return txn.finish(w, false);
  }

  private static void checkClean(String label, Fiber waiter) {
    check(
        label + " no watches",
        waiter.stmWatchTokens == null || waiter.stmWatchTokens.isEmpty(),
        "tokens=" + waiter.stmWatchTokens);
    check(label + " detached", waiter.blockedOn == null, "blockedOn=" + waiter.blockedOn);
    check(label + " no live token", waiter.waitToken == null, "waitToken=" + waiter.waitToken);
  }

  /**
   * Deterministic registration proof for one park-then-commit schedule
   * (positive leg of the INV-QUAL-007 triad; {@code label} is "first" for the
   * discriminating non-last write, "last" for the waking control). With no
   * concurrent claimer, the park registration is synchronously observable:
   * both watches share the canonical first-read token, {@code blockedOn} is
   * the canonical head TVar, and the commit's exactly-once claim then clears
   * the fiber list eagerly while {@code waitToken}/{@code blockedOn} survive
   * until the owner drain — the protocol the two-thread race below can only
   * observe end-state. A stale refusal (non-canonical wake delivery) would
   * leave the fiber BLOCKED after the drain, so READY plus exactly one wake
   * proves the canonical token rode the wake.
   */
  private static void parkThenCommitDeterministic(String label, boolean targetIsFirst) {
    List<String> trace = new ArrayList<>();
    Scheduler scheduler = new Scheduler(2);
    TVar a = Stm.newTVar(0, trace);
    TVar b = Stm.newTVar(0, trace);
    TVar target = targetIsFirst ? a : b;
    Fiber waiter = scheduler.newFiber(0);
    Fiber writer = scheduler.newFiber(1);
    StmTxn.Outcome parkOutcome = parkAB(waiter, a, b, trace);
    check(
        "muse-park-" + label + "-parked",
        parkOutcome == StmTxn.Outcome.RETRY,
        "park=" + parkOutcome);
    check(
        "muse-park-" + label + "-blocked",
        waiter.state == FiberState.BLOCKED,
        "state=" + waiter.state);
    Object canonical = waiter.waitToken;
    check(
        "muse-park-" + label + "-canonical-token",
        canonical instanceof WaitEdge,
        "waitToken=" + canonical);
    boolean membersShare =
        waiter.stmWatchTokens != null && waiter.stmWatchTokens.size() == 2;
    if (membersShare) {
      for (StmTxn.StmWatch watch : waiter.stmWatchTokens) {
        if (watch.group == null || watch.group.canonical() != canonical) {
          membersShare = false;
          break;
        }
      }
    }
    check("muse-park-" + label + "-members-share-canonical", membersShare, "tokens="
        + waiter.stmWatchTokens);
    if (canonical instanceof WaitEdge edge) {
      check(
          "muse-park-" + label + "-canonical-first-read",
          edge.resource == a,
          "resource=" + edge.resource);
    }
    check(
        "muse-park-" + label + "-commit",
        commitWrite(writer, target, 1, trace) == StmTxn.Outcome.COMMITTED,
        "commit did not win");
    // D-028 eager claim: the fiber list is already empty before the drain,
    // while the canonical token and the head pin survive until owner apply.
    check(
        "muse-park-" + label + "-claimed",
        waiter.stmWatchTokens == null || waiter.stmWatchTokens.isEmpty(),
        "tokens=" + waiter.stmWatchTokens);
    check(
        "muse-park-" + label + "-token-survives-claim",
        waiter.waitToken == canonical,
        "waitToken=" + waiter.waitToken);
    check(
        "muse-park-" + label + "-still-blocked",
        waiter.state == FiberState.BLOCKED && waiter.blockedOn == a,
        "state=" + waiter.state + " blockedOn=" + waiter.blockedOn);
    scheduler.caps.get(0).drainInbox();
    check(
        "muse-park-" + label + "-ready",
        waiter.state == FiberState.READY,
        "state=" + waiter.state + " blockedOn=" + waiter.blockedOn);
    checkClean("muse-park-" + label + "-woke", waiter);
    check(
        "muse-park-" + label + "-one-wake",
        wakeCount(trace) == 1,
        trace.toString());
    scheduler.caps.get(0).drainInbox();
    check(
        "muse-park-" + label + "-no-duplicate",
        wakeCount(trace) == 1 && waiter.state == FiberState.READY,
        trace.toString());
  }

  /**
   * Race a park on [a, b] against a single commit of {@code target} on two
   * platform threads. {@code label} names the leg ("first" for the
   * discriminating non-last write, "last" for the waking control). Both read
   * snapshots are established before the park-finish vs commit window opens,
   * so the only remaining schedules are commit-before-validation (CONFLICT)
   * and park-before-commit (exactly one wake); the race itself stays genuinely
   * concurrent after the gate.
   */
  private static void raceSingleWrite(String label, boolean targetIsFirst) {
    List<String> trace = Collections.synchronizedList(new ArrayList<>());
    Scheduler scheduler = new Scheduler(2);
    TVar a = Stm.newTVar(0, trace);
    TVar b = Stm.newTVar(0, trace);
    TVar target = targetIsFirst ? a : b;
    Fiber waiter = scheduler.newFiber(0);
    Fiber writer = scheduler.newFiber(1);
    CountDownLatch readsDone = new CountDownLatch(1);
    CountDownLatch go = new CountDownLatch(1);
    AtomicReference<StmTxn.Outcome> parkOutcome = new AtomicReference<>();
    AtomicReference<StmTxn.Outcome> commitOutcome = new AtomicReference<>();
    AtomicReference<Throwable> failure = new AtomicReference<>();

    Thread parker =
        new Thread(
            () -> {
              scheduler.bindCarrier(0);
              try {
                StmTxn txn = beginReadAB(a, b, trace);
                readsDone.countDown();
                await(go, label + " parker finish");
                parkOutcome.set(txn.finish(waiter, true));
              } catch (Throwable problem) {
                failure.compareAndSet(null, problem);
              } finally {
                scheduler.unbindCarrier(0);
              }
            },
            "muse-stm-race-parker-" + label);
    Thread committer =
        new Thread(
            () -> {
              scheduler.bindCarrier(1);
              try {
                await(go, label + " committer start");
                commitOutcome.set(commitWrite(writer, target, 1, trace));
              } catch (Throwable problem) {
                failure.compareAndSet(null, problem);
              } finally {
                scheduler.unbindCarrier(1);
              }
            },
            "muse-stm-race-committer-" + label);
    parker.setDaemon(true);
    committer.setDaemon(true);
    parker.start();
    committer.start();
    await(readsDone, label + " reads");
    go.countDown();
    joinBounded(parker, label + " parker");
    joinBounded(committer, label + " committer");
    if (failure.get() != null) {
      throw new AssertionError("worker failed on leg " + label, failure.get());
    }

    check(
        "muse-race-" + label + "-commit",
        commitOutcome.get() == StmTxn.Outcome.COMMITTED,
        "commit=" + commitOutcome.get());
    if (parkOutcome.get() == StmTxn.Outcome.CONFLICT) {
      // The commit won before park validation: nothing was registered, so
      // no wake may exist and no strand is possible on either code version.
      check(
          "muse-race-" + label + "-conflict-unparked",
          waiter.state != FiberState.BLOCKED,
          "state=" + waiter.state);
      checkClean("muse-race-" + label + "-conflict", waiter);
      check(
          "muse-race-" + label + "-conflict-no-wake",
          wakeCount(trace) == 0,
          trace.toString());
      return;
    }
    check(
        "muse-race-" + label + "-parked",
        parkOutcome.get() == StmTxn.Outcome.RETRY,
        "park=" + parkOutcome.get());
    check(
        "muse-race-" + label + "-blocked",
        waiter.state == FiberState.BLOCKED,
        "state=" + waiter.state);
    // The canonical token and the head pin survive the eager claim (only the
    // fiber watch list is cleared at commit), so they stay observable here;
    // the shared-canonical list shape itself is pinned deterministically
    // above (parkThenCommitDeterministic) — see the class discipline note.
    Object canonical = waiter.waitToken;
    check(
        "muse-race-" + label + "-canonical-token",
        canonical instanceof WaitEdge,
        "waitToken=" + canonical);
    if (canonical instanceof WaitEdge edge) {
      check(
          "muse-race-" + label + "-canonical-first-read",
          edge.resource == a,
          "resource=" + edge.resource);
    }

    scheduler.caps.get(0).drainInbox();
    check(
        "muse-race-" + label + "-ready",
        waiter.state == FiberState.READY,
        "state=" + waiter.state + " blockedOn=" + waiter.blockedOn);
    checkClean("muse-race-" + label + "-woke", waiter);
    check(
        "muse-race-" + label + "-one-wake",
        wakeCount(trace) == 1,
        trace.toString());
    scheduler.caps.get(0).drainInbox();
    check(
        "muse-race-" + label + "-no-duplicate",
        wakeCount(trace) == 1 && waiter.state == FiberState.READY,
        trace.toString());
  }

  /**
   * Deterministic commit-after-read/before-park control: the parker's reads
   * complete, then a commit of {@code a} runs to completion on this thread
   * (main-thread commits are established practice, cf. StmCheck), and only
   * then the parker finishes. The finish must report CONFLICT with no
   * registration, no strand, and no wake on either code version. This is the
   * schedule the two-thread race covers non-deterministically.
   */
  private static void raceConflictAfterRead() {
    List<String> trace = Collections.synchronizedList(new ArrayList<>());
    Scheduler scheduler = new Scheduler(2);
    TVar a = Stm.newTVar(0, trace);
    TVar b = Stm.newTVar(0, trace);
    Fiber waiter = scheduler.newFiber(0);
    Fiber writer = scheduler.newFiber(1);
    StmTxn txn = beginReadAB(a, b, trace);
    check(
        "muse-race-ordered-commit",
        commitWrite(writer, a, 1, trace) == StmTxn.Outcome.COMMITTED,
        "commit did not win");
    StmTxn.Outcome parkOutcome = txn.finish(waiter, true);
    check(
        "muse-race-ordered-conflict",
        parkOutcome == StmTxn.Outcome.CONFLICT,
        "park=" + parkOutcome);
    check(
        "muse-race-ordered-unparked",
        waiter.state != FiberState.BLOCKED,
        "state=" + waiter.state);
    checkClean("muse-race-ordered", waiter);
    check(
        "muse-race-ordered-no-wake",
        wakeCount(trace) == 0,
        trace.toString());
  }

  /**
   * Race a commit of {@code a} against an async cancel of a fiber already
   * parked on [a, b]. Either side may win: a won cancel posts no wake, a won
   * claim posts exactly one wake that the owner drain applies (or no-ops
   * when the cancel already readied the fiber). Every schedule ends READY,
   * detached, watch-free, with at most one wake.
   */
  private static void raceCancelVsCommit() {
    List<String> trace = Collections.synchronizedList(new ArrayList<>());
    Scheduler scheduler = new Scheduler(2);
    TVar a = Stm.newTVar(0, trace);
    TVar b = Stm.newTVar(0, trace);
    Fiber waiter = scheduler.newFiber(0);
    Fiber writer = scheduler.newFiber(1);
    check(
        "muse-race-cancel-park",
        parkAB(waiter, a, b, trace) == StmTxn.Outcome.RETRY,
        "state=" + waiter.state);
    check(
        "muse-race-cancel-blocked",
        waiter.state == FiberState.BLOCKED,
        "state=" + waiter.state);

    CountDownLatch go = new CountDownLatch(1);
    AtomicReference<StmTxn.Outcome> commitOutcome = new AtomicReference<>();
    AtomicReference<Throwable> failure = new AtomicReference<>();
    Thread canceller =
        new Thread(
            () -> {
              scheduler.bindCarrier(0);
              try {
                await(go, "canceller start");
                Stm.cancel(waiter);
              } catch (Throwable problem) {
                failure.compareAndSet(null, problem);
              } finally {
                scheduler.unbindCarrier(0);
              }
            },
            "muse-stm-race-canceller");
    Thread committer =
        new Thread(
            () -> {
              scheduler.bindCarrier(1);
              try {
                await(go, "committer start");
                commitOutcome.set(commitWrite(writer, a, 1, trace));
              } catch (Throwable problem) {
                failure.compareAndSet(null, problem);
              } finally {
                scheduler.unbindCarrier(1);
              }
            },
            "muse-stm-race-committer-cancel");
    canceller.setDaemon(true);
    committer.setDaemon(true);
    canceller.start();
    committer.start();
    go.countDown();
    joinBounded(canceller, "canceller");
    joinBounded(committer, "committer");
    if (failure.get() != null) {
      throw new AssertionError("worker failed on cancel leg", failure.get());
    }

    check(
        "muse-race-cancel-commit",
        commitOutcome.get() == StmTxn.Outcome.COMMITTED,
        "commit=" + commitOutcome.get());
    scheduler.caps.get(0).drainInbox();
    check(
        "muse-race-cancel-ready",
        waiter.state == FiberState.READY,
        "state=" + waiter.state + " blockedOn=" + waiter.blockedOn);
    checkClean("muse-race-cancel-terminal", waiter);
    long wakes = wakeCount(trace);
    check("muse-race-cancel-at-most-one-wake", wakes <= 1, "wakes=" + wakes);
  }

  public static void main(String[] args) {
    parkThenCommitDeterministic("first", true);
    parkThenCommitDeterministic("last", false);
    raceSingleWrite("first", true);
    raceSingleWrite("last", false);
    raceConflictAfterRead();
    raceCancelVsCommit();
    if (!FAILURES.isEmpty()) {
      System.out.println("failed: " + FAILURES);
      System.exit(1);
    }
    System.out.println("muse-stm-multi-carrier-retry-cases " + passed);
  }
}
