// SPDX-License-Identifier: Apache-2.0
// Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
package ghcjvm.rts;

import java.util.ArrayList;
import java.util.List;

/**
 * Multi-affected-entry regression for {@link Scheduler#abortOwnerActivity}.
 *
 * <p>Companion to {@link MigrationOwnershipCheck#main} (DO NOT MODIFY that
 * file or {@code Scheduler.java}; only stable public/package seams are used
 * here). Two affected fibers on cap0 each hold a deferred migrate to cap1
 * while one unrelated fiber on cap1 holds a deferred migrate to cap0. A real
 * owner step on cap0 escapes the exact sentinel {@link Error} identity, so
 * the unmarked outermost close aborts ONLY the cap0-owned queues; the
 * unrelated cap1 queue must survive and settle later.
 *
 * <p>The scenario runs with two creation/request order variants. Checks do
 * not assume an IdentityHashMap iteration order.
 *
 * <p>The old runtime reproduces the selected abort failure; the corrected
 * scheduler passes this check and MigrationOwnershipCheck. Root retains
 * exact source/artifact bindings and execution results in the existing
 * defect ledger.
 */
public final class MuseMigrationAbortMultiPendingCheck {
  private MuseMigrationAbortMultiPendingCheck() {}

  private static final Error MUSE_ABORT_SENTINEL = new Error("muse-abort-multi-sentinel");

  private static void museAbortCheck(String name, boolean condition, String detail) {
    if (!condition) {
      throw new AssertionError(name + ": " + detail);
    }
  }

  private static int museAbortRunqOccurrences(Scheduler s, int cap, Fiber f) {
    synchronized (RtsLock.LOCK) {
      int n = 0;
      for (Fiber g : s.caps.get(cap).runq) {
        if (g == f) {
          n++;
        }
      }
      return n;
    }
  }

  private static List<String> museAbortTrace(Scheduler s) {
    synchronized (RtsLock.LOCK) {
      return new ArrayList<>(s.trace);
    }
  }

  private static int museAbortCountPrefix(List<String> trace, String prefix) {
    int n = 0;
    for (String line : trace) {
      if (line.startsWith(prefix)) {
        n++;
      }
    }
    return n;
  }

  private static int museAbortIndexOf(List<String> trace, String infix) {
    for (int i = 0; i < trace.size(); i++) {
      if (trace.get(i).contains(infix)) {
        return i;
      }
    }
    return -1;
  }

  private static void museAbortUnbindQuietly(Scheduler s, int cap) {
    try {
      s.unbindCarrier(cap);
    } catch (RuntimeException ignored) {
      // Already unbound; bindings stay clean either way.
    }
  }

  /** Requests migration to cap1 while dispatched, then escapes the sentinel. */
  private static final class MuseAbortErrorBody extends Code {
    final Scheduler sched;
    int executions;
    final Info self = Info.thunk(this, 0, "muse-abort-error");

    MuseAbortErrorBody(Scheduler sched) {
      this.sched = sched;
    }

    @Override
    public int run(int label, Fiber f) {
      executions++;
      sched.migrate(f, 1);
      throw MUSE_ABORT_SENTINEL;
    }

    @Override
    public Info info(int label) {
      return self;
    }
  }

  /** Counts executions, then returns DONE (no-double-execution witness). */
  private static final class MuseAbortDoneBody extends Code {
    int executions;
    final Info self = Info.thunk(this, 0, "muse-abort-done");

    @Override
    public int run(int label, Fiber f) {
      executions++;
      return Abi.DONE;
    }

    @Override
    public Info info(int label) {
      return self;
    }
  }

  private static void museAbortScenario(boolean reverse) {
    String tag = reverse ? "reversed" : "forward";
    Scheduler s = new Scheduler(2);
    MuseAbortErrorBody err = new MuseAbortErrorBody(s);
    Fiber a1;
    Fiber a2;
    Fiber u;
    if (!reverse) {
      a1 = s.newFiber(0);
      a2 = s.newFiber(0);
      u = s.newFiber(1);
    } else {
      u = s.newFiber(1);
      a2 = s.newFiber(0);
      a1 = s.newFiber(0);
    }
    a1.next = err.self;
    // Second affected fiber parks BLOCKED (off runqueue) so both affected
    // fibers end off runqueues after the abort.
    a2.next = ContinueResume.frame();
    MVar museAbortM2 = new MVar(s.trace);
    museAbortCheck(tag + " park a2 BLOCK",
        museAbortM2.take(a2) == Abi.BLOCK, "rc=" + a2.state);
    Object museAbortTok2 = a2.waitToken;
    // Unrelated fiber parks BLOCKED on cap1 with a deferred migrate to cap0.
    u.next = ContinueResume.frame();
    MVar museAbortMu = new MVar(s.trace);
    museAbortCheck(tag + " park u BLOCK",
        museAbortMu.take(u) == Abi.BLOCK, "rc=" + u.state);
    Object museAbortToku = u.waitToken;
    // Both destination/current activities live before any request, so every
    // migrate below defers and the unrelated queue outlives the abort.
    // a1 is NOT pre-migrated here: its sole deferred request is created
    // inside its body during the real owner step below (one defer per
    // affected fiber; a pre-migrate plus the body migrate would double
    // the a1 defer and break the exact-once counts).
    OwnerActivity museAbortDest = OwnerActivity.begin(s, s.caps.get(1));
    OwnerActivity museAbortSrc = OwnerActivity.begin(s, s.caps.get(0));
    try {
      if (!reverse) {
        s.migrate(a2, 1);
        s.migrate(u, 0);
      } else {
        s.migrate(u, 0);
        s.migrate(a2, 1);
      }
      synchronized (RtsLock.LOCK) {
        museAbortCheck(tag + " affected pending", a1.capId == 0 && a2.capId == 0,
            "caps=" + a1.capId + "/" + a2.capId);
        museAbortCheck(tag + " unrelated pending", u.capId == 1, "capId=" + u.capId);
      }
      // Real owner step: dispatches a1, which defers its migrate then escapes
      // the exact sentinel; the nested activity close is depth-only, so the
      // abort lands on the unmarked outermost close below.
      Throwable escaped = null;
      try {
        s.stepCapability(0);
      } catch (Error thrown) {
        escaped = thrown;
      } finally {
        museAbortUnbindQuietly(s, 0);
      }
      museAbortCheck(tag + " error escapes", escaped == MUSE_ABORT_SENTINEL,
          String.valueOf(escaped));
      museAbortCheck(tag + " error ran once", err.executions == 1,
          "n=" + err.executions);
      // Unmarked outermost close: aborts ONLY cap0-owned queues, preserving
      // the original Error identity (no invented fault/ack).
      museAbortCheck(tag + " failed fiber not DONE", a1.state != FiberState.DONE,
          "state=" + a1.state);
    } finally {
      museAbortSrc.close();
    }
    // Abort verified BEFORE the unrelated settlement: each affected fiber
    // aborted exactly once, zero commits for affected, unrelated still
    // pending, no bookkeeping failure.
    List<String> mid = museAbortTrace(s);
    museAbortCheck(tag + " affected defers exact",
        museAbortCountPrefix(mid, "migrate-defer " + a1.id + " cap=1") == 1
            && museAbortCountPrefix(mid, "migrate-defer " + a2.id + " cap=1") == 1,
        String.valueOf(mid));
    museAbortCheck(tag + " unrelated defer exact",
        museAbortCountPrefix(mid, "migrate-defer " + u.id + " cap=0") == 1,
        String.valueOf(mid));
    museAbortCheck(tag + " each affected aborted once",
        museAbortCountPrefix(mid, "migrate-abort " + a1.id) == 1
            && museAbortCountPrefix(mid, "migrate-abort " + a2.id) == 1,
        String.valueOf(mid));
    museAbortCheck(tag + " unrelated not aborted",
        museAbortCountPrefix(mid, "migrate-abort " + u.id) == 0, String.valueOf(mid));
    museAbortCheck(tag + " no commit for affected",
        museAbortIndexOf(mid, "migrate " + a1.id + " cap=") < 0
            && museAbortIndexOf(mid, "migrate " + a2.id + " cap=") < 0,
        String.valueOf(mid));
    museAbortCheck(tag + " unrelated still pending", u.capId == 1, "capId=" + u.capId);
    museAbortCheck(tag + " no abort bookkeeping failure",
        museAbortIndexOf(mid, "owner-abort-failed") < 0, String.valueOf(mid));
    museAbortCheck(tag + " no invented fault or ack",
        museAbortCountPrefix(mid, "fault ") == 0
            && museAbortCountPrefix(mid, "throwto-ack ") == 0,
        String.valueOf(mid));
    museAbortCheck(tag + " error exit unrecorded", s.exitStatus() == Abi.EXIT_OK,
        "exit=" + s.exitStatus());
    synchronized (RtsLock.LOCK) {
      museAbortCheck(tag + " thrown fiber off runqueues",
          museAbortRunqOccurrences(s, 0, a1) == 0 && museAbortRunqOccurrences(s, 1, a1) == 0,
          "requeued");
      museAbortCheck(tag + " parked affected off runqueues",
          museAbortRunqOccurrences(s, 0, a2) == 0 && museAbortRunqOccurrences(s, 1, a2) == 0,
          "requeued");
      museAbortCheck(tag + " unrelated off runqueues while BLOCKED",
          museAbortRunqOccurrences(s, 0, u) == 0 && museAbortRunqOccurrences(s, 1, u) == 0,
          "requeued");
    }
    museAbortCheck(tag + " parked affected keeps token",
        a2.state == FiberState.BLOCKED && a2.waitToken == museAbortTok2,
        "state=" + a2.state);
    // The unrelated queue settles on the normal close of its own activity.
    museAbortDest.markNormal();
    museAbortDest.close();
    museAbortCheck(tag + " unrelated commits", u.capId == 0, "capId=" + u.capId);
    // Post-settlement: affected STILL aborted (a pre-settle check alone would
    // let an abort-no-op pass), unrelated committed exactly once, no queue
    // invention, no double execution.
    List<String> end = museAbortTrace(s);
    museAbortCheck(tag + " affected STILL original owner",
        a1.capId == 0 && a2.capId == 0, "caps=" + a1.capId + "/" + a2.capId);
    museAbortCheck(tag + " abort counts unchanged",
        museAbortCountPrefix(end, "migrate-abort " + a1.id) == 1
            && museAbortCountPrefix(end, "migrate-abort " + a2.id) == 1
            && museAbortCountPrefix(end, "migrate-abort " + u.id) == 0,
        String.valueOf(end));
    museAbortCheck(tag + " still no commit for affected",
        museAbortIndexOf(end, "migrate " + a1.id + " cap=") < 0
            && museAbortIndexOf(end, "migrate " + a2.id + " cap=") < 0,
        String.valueOf(end));
    museAbortCheck(tag + " unrelated committed once",
        museAbortCountPrefix(end, "migrate " + u.id + " cap=0") == 1,
        String.valueOf(end));
    museAbortCheck(tag + " no queue invention",
        museAbortCountPrefix(end, "migrate-defer ") == 3
            && museAbortCountPrefix(end, "migrate ") == 1,
        String.valueOf(end));
    museAbortCheck(tag + " affected still not DONE",
        a1.state != FiberState.DONE && a2.state != FiberState.DONE,
        "states=" + a1.state + "/" + a2.state);
    synchronized (RtsLock.LOCK) {
      museAbortCheck(tag + " affected still off runqueues",
          museAbortRunqOccurrences(s, 0, a1) == 0 && museAbortRunqOccurrences(s, 1, a1) == 0
              && museAbortRunqOccurrences(s, 0, a2) == 0
              && museAbortRunqOccurrences(s, 1, a2) == 0,
          "requeued");
    }
    museAbortCheck(tag + " unrelated keeps token",
        u.state == FiberState.BLOCKED && u.waitToken == museAbortToku,
        "state=" + u.state);
    museAbortCheck(tag + " no double execution", err.executions == 1,
        "n=" + err.executions);
    // No sticky abort: a healthy sibling still dispatches exactly once.
    Fiber h = s.newFiber(0);
    MuseAbortDoneBody healthy = new MuseAbortDoneBody();
    h.next = healthy.self;
    try {
      museAbortCheck(tag + " sibling dispatches", s.stepCapability(0), "stuck after abort");
    } finally {
      museAbortUnbindQuietly(s, 0);
    }
    museAbortCheck(tag + " sibling DONE", h.state == FiberState.DONE, "state=" + h.state);
    museAbortCheck(tag + " sibling ran once", healthy.executions == 1,
        "n=" + healthy.executions);
    System.out.println("ok muse-migration-abort-multi-pending " + tag);
  }

  public static void main(String[] args) {
    museAbortScenario(false);
    museAbortScenario(true);
    System.out.println("ok muse-migration-abort-multi-pending-check");
  }
}
