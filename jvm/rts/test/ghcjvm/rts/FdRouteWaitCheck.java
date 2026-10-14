// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.util.ArrayList;
import java.util.HashMap;
import java.util.HashSet;
import java.util.List;
import java.util.Map;
import java.util.Set;
import java.util.concurrent.atomic.AtomicBoolean;
import java.util.concurrent.atomic.AtomicInteger;

/**
 * Checks for {@link FdRouteWait}: bounded root-drive classification
 * (pending completion vs terminal quiescence) and fd routing/closed guards
 * for admitted dup descriptors.
 *
 * <p>Standalone harness (not wired into counts): byte-free (no
 * {@link DeviceWrite} call), deterministic, no threads, no timing, no
 * fixtures, no network. No arguments runs every check and exits 1 on any
 * failure, printing one {@code ok}/{@code FAIL} line per check.
 */
public final class FdRouteWaitCheck {
  private FdRouteWaitCheck() {}

  private static final List<String> FAILURES = new ArrayList<>();

  private static void check(String name, boolean ok, String detail) {
    System.out.println((ok ? "ok " : "FAIL ") + name + (ok ? "" : ": " + detail));
    if (!ok) {
      FAILURES.add(name);
    }
  }

  public static void main(String[] argv) {
    if (argv.length != 0) {
      System.err.println("usage: FdRouteWaitCheck");
      System.exit(2);
      return;
    }
    rootDrive();
    rootDriveBoundary();
    fdRoute();
    fdClosed();
    fdConfig();
    fdErrno();
    if (!FAILURES.isEmpty()) {
      System.out.println("failed: " + FAILURES);
      System.exit(1);
    }
  }

  /** A stepper over a fixed boolean script. */
  private static FdRouteWait.Stepper script(boolean... values) {
    AtomicInteger i = new AtomicInteger(0);
    return () -> {
      int at = i.getAndIncrement();
      if (at >= values.length) {
        throw new IllegalStateException("stepper overran script at " + at);
      }
      return values[at];
    };
  }

  private static void rootDrive() {
    check("root: frozen cap pins Main SR1",
        FdRouteWait.ROOT_STEP_CAP == 100000, "cap=" + FdRouteWait.ROOT_STEP_CAP);

    FdRouteWait.RootWait q =
        FdRouteWait.driveRoot(() -> false, () -> false, () -> false, 10);
    check("root: empty run queue without pending is quiescent",
        q.outcome() == FdRouteWait.RootOutcome.QUIESCENT
            && q.steps() == 0 && !q.more() && !q.pending() && q.cause() == null,
        String.valueOf(q));

    FdRouteWait.RootWait p =
        FdRouteWait.driveRoot(() -> false, () -> true, () -> false, 10);
    check("root: empty run queue with pending is pending, never terminal",
        p.outcome() == FdRouteWait.RootOutcome.PENDING && p.pending() && !p.more(),
        String.valueOf(p));

    FdRouteWait.RootWait pq =
        FdRouteWait.driveRoot(script(true, true, false), () -> false, () -> false, 10);
    check("root: progress then drain is quiescent with step count",
        pq.outcome() == FdRouteWait.RootOutcome.QUIESCENT && pq.steps() == 2 && !pq.more(),
        String.valueOf(pq));

    FdRouteWait.RootWait pp =
        FdRouteWait.driveRoot(script(true, false), () -> true, () -> false, 10);
    check("root: progress then drain with pending is pending",
        pp.outcome() == FdRouteWait.RootOutcome.PENDING && pp.steps() == 1 && pp.pending(),
        String.valueOf(pp));

    IllegalStateException boom = new IllegalStateException("boom");
    FdRouteWait.RootWait f =
        FdRouteWait.driveRoot(
            () -> {
              throw boom;
            },
            () -> {
              throw new IllegalStateException("probe must not run after a fault");
            },
            () -> {
              throw new IllegalStateException("runnable must not run after a fault");
            },
            10);
    check("root: stepper fault wins with cause, probes unqueried",
        f.outcome() == FdRouteWait.RootOutcome.FAULT && f.cause() == boom && f.more(),
        String.valueOf(f));

    AtomicInteger f1Steps = new AtomicInteger(0);
    FdRouteWait.RootWait f1 =
        FdRouteWait.driveRoot(
            () -> {
              if (f1Steps.incrementAndGet() <= 2) {
                return true;
              }
              throw boom;
            },
            () -> false,
            () -> false,
            10);
    check("root: fault after progress keeps partial step count",
        f1.outcome() == FdRouteWait.RootOutcome.FAULT && f1.cause() == boom && f1.steps() == 2,
        String.valueOf(f1));

    boolean capZero = false;
    try {
      FdRouteWait.driveRoot(() -> false, () -> false, () -> false, 0);
    } catch (IllegalArgumentException e) {
      capZero = true;
    }
    check("root: zero cap is refused (no unbounded or empty wait)", capZero, "accepted");

    boolean capNeg = false;
    try {
      FdRouteWait.driveRoot(() -> false, () -> false, () -> false, -1);
    } catch (IllegalArgumentException e) {
      capNeg = true;
    }
    check("root: negative cap is refused", capNeg, "accepted");

    boolean nullStepper = false;
    try {
      FdRouteWait.driveRoot(null, () -> false, () -> false, 10);
    } catch (NullPointerException e) {
      nullStepper = true;
    }
    boolean nullPending = false;
    try {
      FdRouteWait.driveRoot(() -> false, null, () -> false, 10);
    } catch (NullPointerException e) {
      nullPending = true;
    }
    boolean nullRunnable = false;
    try {
      FdRouteWait.driveRoot(() -> false, () -> false, null, 10);
    } catch (NullPointerException e) {
      nullRunnable = true;
    }
    check("root: null stepper/pending/runnable are refused",
        nullStepper && nullPending && nullRunnable,
        nullStepper + "/" + nullPending + "/" + nullRunnable);
  }

  private static void rootDriveBoundary() {
    AtomicBoolean runnableRead = new AtomicBoolean(false);
    FdRouteWait.RootWait breach =
        FdRouteWait.driveRoot(
            () -> true,
            () -> false,
            () -> {
              runnableRead.set(true);
              return true;
            },
            3);
    check("root: cap reached with more and non-empty run queue breaches (SR1)",
        breach.outcome() == FdRouteWait.RootOutcome.GUARD_BREACH
            && breach.steps() == 3 && breach.more() && runnableRead.get(),
        String.valueOf(breach));

    AtomicBoolean drainedRead = new AtomicBoolean(false);
    FdRouteWait.RootWait drained =
        FdRouteWait.driveRoot(
            () -> true,
            () -> false,
            () -> {
              drainedRead.set(true);
              return false;
            },
            3);
    check("root: cap reached with drained run queue is quiescent, not breach",
        drained.outcome() == FdRouteWait.RootOutcome.QUIESCENT && drained.steps() == 3,
        String.valueOf(drained));

    FdRouteWait.RootWait drainedPending =
        FdRouteWait.driveRoot(() -> true, () -> true, () -> false, 3);
    check("root: cap reached drained with pending is pending, not breach",
        drainedPending.outcome() == FdRouteWait.RootOutcome.PENDING && drainedPending.steps() == 3,
        String.valueOf(drainedPending));

    AtomicBoolean offBoundary = new AtomicBoolean(false);
    FdRouteWait.driveRoot(
        script(true, false),
        () -> false,
        () -> {
          offBoundary.set(true);
          return true;
        },
        10);
    check("root: runnable probe is not read off the cap boundary", !offBoundary.get(), "read");
  }

  private static void fdRoute() {
    check("route: std descriptors are not dups",
        FdRouteWait.isStdWriteFd(1L) && FdRouteWait.isStdWriteFd(2L)
            && !FdRouteWait.isStdWriteFd(0L)
            && !FdRouteWait.isStdWriteFd(3L) && !FdRouteWait.isStdWriteFd(-1L),
        "misclassified");

    FdRouteWait.FdRoute out = FdRouteWait.route(1L, null, null);
    FdRouteWait.FdRoute err = FdRouteWait.route(2L, null, null);
    check("route: 1->OUT and 2->ERR with no tables",
        out.admitted() && out.lane() == FdRouteWait.FdLane.OUT
            && err.admitted() && err.lane() == FdRouteWait.FdLane.ERR,
        out + "/" + err);

    boolean stdClosedTolerant = FdRouteWait.route(1L, Map.of(), Set.of()).admitted()
        && FdRouteWait.route(2L, Map.of(), Set.of()).admitted();
    check("route: empty tables admit std", stdClosedTolerant, "rejected");

    long[] rejected = {0L, 3L, 99L, -1L, 1000000L};
    StringBuilder bad = new StringBuilder();
    for (long fd : rejected) {
      FdRouteWait.FdRoute r = FdRouteWait.route(fd, null, null);
      if (r.admitted() || r.lane() != null) {
        bad.append("[").append(fd).append("->").append(r).append("]");
      }
    }
    check("route: fd0/unadmitted/negative/description-ID-like reject (EBADF path)",
        bad.length() == 0, bad.toString());

    Map<Long, Long> dups = Map.of(3L, 1L, 4L, 2L);
    FdRouteWait.FdRoute d3 = FdRouteWait.route(3L, dups, null);
    FdRouteWait.FdRoute d4 = FdRouteWait.route(4L, dups, null);
    FdRouteWait.FdRoute d5 = FdRouteWait.route(5L, dups, null);
    check("route: admitted dups reach their target lane, others reject",
        d3.admitted() && d3.lane() == FdRouteWait.FdLane.OUT
            && d4.admitted() && d4.lane() == FdRouteWait.FdLane.ERR
            && !d5.admitted() && d5.lane() == null,
        d3 + "/" + d4 + "/" + d5);

    check("route: worker lanes map OUT/ERR",
        FdRouteWait.workerLane(FdRouteWait.FdLane.OUT) == DeviceWorker.Lane.OUT
            && FdRouteWait.workerLane(FdRouteWait.FdLane.ERR) == DeviceWorker.Lane.ERR,
        "mismapped");
    boolean nullLane = false;
    try {
      FdRouteWait.workerLane(null);
    } catch (IllegalArgumentException e) {
      nullLane = true;
    }
    check("route: null worker lane is refused", nullLane, "accepted");
  }

  private static void fdClosed() {
    Map<Long, Long> dups = Map.of(3L, 1L, 4L, 2L);
    FdRouteWait.FdRoute c1 = FdRouteWait.route(1L, dups, Set.of(1L));
    FdRouteWait.FdRoute c2 = FdRouteWait.route(2L, dups, Set.of(1L));
    check("closed: closing 1 rejects 1 but keeps 2",
        !c1.admitted() && c2.admitted(), c1 + "/" + c2);

    FdRouteWait.FdRoute c3 = FdRouteWait.route(3L, dups, Set.of(3L));
    FdRouteWait.FdRoute s1 = FdRouteWait.route(1L, dups, Set.of(3L));
    check("closed: closing dup 3 rejects 3 but keeps std 1 (per-descriptor)",
        !c3.admitted() && s1.admitted(), c3 + "/" + s1);

    FdRouteWait.FdRoute dupSurvives =
        FdRouteWait.route(3L, dups, Set.of(1L));
    check("closed: closing std 1 does not close admitted dup 3 (dup semantics)",
        dupSurvives.admitted() && dupSurvives.lane() == FdRouteWait.FdLane.OUT,
        String.valueOf(dupSurvives));

    Set<Long> mutable = new HashSet<>(Set.of(4L));
    boolean before = FdRouteWait.route(4L, dups, mutable).admitted();
    mutable.remove(4L);
    boolean after = FdRouteWait.route(4L, dups, mutable).admitted();
    check("closed: close set is caller-owned and re-readable",
        !before && after, before + "/" + after);
  }

  private static void fdConfig() {
    long[] badTargets = {0L, 3L, 99L, -2L};
    StringBuilder bad = new StringBuilder();
    for (long t : badTargets) {
      try {
        FdRouteWait.route(5L, Map.of(5L, t), null);
        bad.append("[target ").append(t).append(" accepted]");
      } catch (IllegalArgumentException expected) {
        // loud misconfiguration, never a silent reroute or EBADF
      }
    }
    check("config: presented dup with non-1/2 target faults loudly", bad.length() == 0, bad.toString());

    // Std descriptors route before the dup table is consulted.
    FdRouteWait.FdRoute stdFirst = FdRouteWait.route(1L, Map.of(1L, 2L), null);
    check("config: std routes first even with a corrupt std-keyed entry",
        stdFirst.admitted() && stdFirst.lane() == FdRouteWait.FdLane.OUT,
        String.valueOf(stdFirst));

    List<Map<Long, Long>> invalid = new ArrayList<>();
    invalid.add(Map.of(0L, 1L));
    invalid.add(Map.of(1L, 2L));
    invalid.add(Map.of(2L, 1L));
    invalid.add(Map.of(-3L, 1L));
    invalid.add(Map.of(7L, 0L));
    invalid.add(Map.of(7L, 3L));
    Map<Long, Long> nullKey = new HashMap<>();
    nullKey.put(null, 1L);
    invalid.add(nullKey);
    Map<Long, Long> nullValue = new HashMap<>();
    nullValue.put(7L, null);
    invalid.add(nullValue);
    StringBuilder accepted = new StringBuilder();
    for (Map<Long, Long> m : invalid) {
      try {
        FdRouteWait.validateDupMap(m);
        accepted.append("[").append(m).append("]");
      } catch (IllegalArgumentException expected) {
        // expected
      }
    }
    check("config: validateDupMap rejects std/negative/null/bad-target keys",
        accepted.length() == 0, accepted.toString());

    boolean validOk;
    try {
      FdRouteWait.validateDupMap(null);
      FdRouteWait.validateDupMap(Map.of());
      FdRouteWait.validateDupMap(Map.of(3L, 1L, 4L, 2L, 1000000L, 2L));
      validOk = true;
    } catch (RuntimeException e) {
      validOk = false;
    }
    check("config: validateDupMap accepts null/empty/explicit admission", validOk, "rejected");
  }

  private static void fdErrno() {
    // Byte-free: routeOrSetErrno never writes, it only classifies + sets EBADF.
    FdRouteWait.FdRoute bad = FdRouteWait.routeOrSetErrno(99L, null, null);
    check("errno: unadmitted fd rejects with EBADF",
        !bad.admitted() && DeviceErrno.get() == DeviceErrno.EBADF,
        bad + " errno=" + DeviceErrno.get());

    FdRouteWait.FdRoute good = FdRouteWait.routeOrSetErrno(1L, null, null);
    check("errno: admitted fd preserves errno",
        good.admitted() && DeviceErrno.get() == DeviceErrno.EBADF,
        good + " errno=" + DeviceErrno.get());

    Map<Long, Long> dups = Map.of(3L, 1L);
    FdRouteWait.FdRoute dupBad = FdRouteWait.routeOrSetErrno(3L, dups, Set.of(3L));
    FdRouteWait.FdRoute dupGood = FdRouteWait.routeOrSetErrno(3L, dups, null);
    check("errno: closed dup sets EBADF, open dup preserves",
        !dupBad.admitted() && DeviceErrno.get() == DeviceErrno.EBADF && dupGood.admitted(),
        dupBad + "/" + dupGood + " errno=" + DeviceErrno.get());
  }

}
