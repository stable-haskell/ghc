// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.util.ArrayList;
import java.util.List;

/**
 * Span-adoption checks for {@link StrerrorOps} (Goal 0028): the
 * {@code acquireSpan}-after-validation placement, the SAME-lease threading
 * through {@code StrerrorTask}, worker release after the last buffer use and
 * before completion/fault publish, early release only on
 * definitely-not-started rejection, drained-queue release before fault
 * publication on lane death, claimed/current pin retention until the
 * executor's last use, and the synchronous direct-call lease across
 * downcall plus ERANGE ellipsis writes.
 *
 * <p>Run: {@code timeout 300 java -Xmx1g --enable-native-access=ALL-UNNAMED
 * -cp <classes> ghcjvm.rts.StrerrorSpanCheck}. Exits nonzero on any failure.
 * The dead-lane rejection leg kills the shared {@link StrerrorOps#LANE} and
 * runs last; this check owns its process.
 */
public final class StrerrorSpanCheck {
  private StrerrorSpanCheck() {}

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

  public static void main(String[] args) {
    if (args.length > 0) {
      System.err.println("usage: StrerrorSpanCheck");
      System.exit(2);
      return;
    }
    Scheduler s = new Scheduler(1);
    try {
      queuedPin(s);
      deathDrains(s);
      deathRetainsCurrent(s);
      liveRoundtrip(s);
      closedRefuses(s);
      syncPinZero();
      syncCloseHammer();
      deadLaneRejects(s);
    } finally {
      try {
        s.unbindCarrier(0);
      } catch (RuntimeException ignored) {
        // Never bound.
      }
      s.shutdown();
    }
    if (!FAILURES.isEmpty()) {
      System.out.println("failed: " + FAILURES);
      System.exit(1);
    }
    System.out.println("strerrorspan-cases " + passed);
  }

  /**
   * A queued task carries the SAME span-only lease: identity, no fd lane,
   * pin held across the hop (close refuses), manual release unpins (the
   * scratch lane runs no worker loop, so the test is the releaser).
   */
  private static void queuedPin(Scheduler s) {
    NativeSegment seg = new NativeSegment(32);
    Fiber f = s.newFiber(0);
    f.next = ContinueResume.frame();
    Addr buf = Addr.nativeAddr(seg, 0);
    NativeOpLease lease = NativeOpLease.acquireSpan(buf, 32);
    try {
      StrerrorOps.StrerrorLane lane = new StrerrorOps.StrerrorLane("strerrorspan-queue", false);
      WaitEdge edge = new WaitEdge(
          WaitEdge.Kind.SAFE_STRERROR,
          WaitEdge.EdgeClass.RESOURCE_TO_WAITER,
          lane,
          f,
          21L);
      StrerrorOps.StrerrorTask task =
          new StrerrorOps.StrerrorTask(BoundTask.OwnerKind.POOL, f, edge, 2, seg, 0, 32, lease);
      check("queue.same-lease", task.lease == lease, "task carries a different lease");
      check("queue.span-only", !lease.hasFd(), "span lease reports an fd lane");
      lane.submitTask(task);
      check("queue.pinned", NativeOpLease.leasedCount(seg) == 1,
          "leased=" + NativeOpLease.leasedCount(seg));
      String refused = null;
      try {
        seg.close();
      } catch (IllegalStateException e) {
        refused = e.getMessage();
      }
      check("queue.close-refuses",
          refused != null && refused.startsWith("REFUSED") && refused.contains("in-flight"),
          String.valueOf(refused));
      lease.release();
      check("queue.released", NativeOpLease.leasedCount(seg) == 0,
          "leased=" + NativeOpLease.leasedCount(seg));
      boolean closed = false;
      String closeDetail = "";
      try {
        seg.close();
        closed = true;
      } catch (IllegalStateException e) {
        closeDetail = String.valueOf(e.getMessage());
      }
      check("queue.close-ok", closed, closeDetail);
    } finally {
      try {
        lease.release();
      } catch (IllegalStateException ignored) {
        // Already released; retained pins fail closed elsewhere.
      }
      try {
        seg.close();
      } catch (IllegalStateException ignored) {
        // Recorded above.
      }
    }
  }

  /**
   * Lane death releases every definitely-drained queue task's SAME lease
   * before its fault publishes: the pin count reaches zero with NO
   * test-side release, and close succeeds. No waiter is linked, so the
   * fault drops stale without scheduler side effects.
   */
  private static void deathDrains(Scheduler s) {
    NativeSegment seg = new NativeSegment(32);
    Fiber f = s.newFiber(0);
    f.next = ContinueResume.frame();
    NativeOpLease lease = NativeOpLease.acquireSpan(Addr.nativeAddr(seg, 0), 32);
    try {
      StrerrorOps.StrerrorLane lane = new StrerrorOps.StrerrorLane("strerrorspan-drain", false);
      WaitEdge edge = new WaitEdge(
          WaitEdge.Kind.SAFE_STRERROR,
          WaitEdge.EdgeClass.RESOURCE_TO_WAITER,
          lane,
          f,
          22L);
      StrerrorOps.StrerrorTask task =
          new StrerrorOps.StrerrorTask(BoundTask.OwnerKind.POOL, f, edge, 2, seg, 0, 32, lease);
      lane.submitTask(task);
      check("drain.was-queued", lane.queue.contains(task), "task never queued");
      lane.workerDied(new RuntimeException("injected strerrorspan death"));
      check("drain.drained", lane.queue.isEmpty(), "queue=" + lane.queue.size());
      // Decisive: zero WITHOUT any test-side release (none precedes this).
      check("drain.pin-zero", NativeOpLease.leasedCount(seg) == 0,
          "leased=" + NativeOpLease.leasedCount(seg));
      boolean closed = false;
      String closeDetail = "";
      try {
        seg.close();
        closed = true;
      } catch (IllegalStateException e) {
        closeDetail = String.valueOf(e.getMessage());
      }
      check("drain.close-ok", closed, closeDetail);
    } finally {
      // Post-assertion cleanup only (idempotent); the pin-zero row above
      // precedes any test-side release.
      try {
        lease.release();
      } catch (IllegalStateException ignored) {
        // Already released by the drain.
      }
      try {
        seg.close();
      } catch (IllegalStateException ignored) {
        // Recorded above.
      }
    }
  }

  /**
   * Lane death retains the claimed/current task's pin: the executor owns
   * it until its last use, so close still refuses in-flight after the
   * drain, and only the owner's release unpins. The claim is simulated
   * exactly as the worker loop does it ({@code poll} then {@code
   * current}); no waiter is linked, so the fault drops stale.
   */
  private static void deathRetainsCurrent(Scheduler s) {
    NativeSegment seg = new NativeSegment(32);
    Fiber f = s.newFiber(0);
    f.next = ContinueResume.frame();
    NativeOpLease lease = NativeOpLease.acquireSpan(Addr.nativeAddr(seg, 0), 32);
    try {
      StrerrorOps.StrerrorLane lane = new StrerrorOps.StrerrorLane("strerrorspan-claimed", false);
      WaitEdge edge = new WaitEdge(
          WaitEdge.Kind.SAFE_STRERROR,
          WaitEdge.EdgeClass.RESOURCE_TO_WAITER,
          lane,
          f,
          23L);
      StrerrorOps.StrerrorTask task =
          new StrerrorOps.StrerrorTask(BoundTask.OwnerKind.POOL, f, edge, 2, seg, 0, 32, lease);
      lane.submitTask(task);
      StrerrorOps.StrerrorTask claimed = lane.queue.poll();
      check("claimed.claimed", claimed == task, "worker claim simulation failed");
      lane.current = claimed;
      lane.workerDied(new RuntimeException("injected strerrorspan death"));
      check("claimed.pin-retained", NativeOpLease.leasedCount(seg) == 1,
          "leased=" + NativeOpLease.leasedCount(seg));
      String refused = null;
      try {
        seg.close();
      } catch (IllegalStateException e) {
        refused = e.getMessage();
      }
      check("claimed.close-refuses",
          refused != null && refused.startsWith("REFUSED") && refused.contains("in-flight"),
          String.valueOf(refused));
      // Executor's last use: the owner release unpins, then close succeeds.
      lease.release();
      check("claimed.released", NativeOpLease.leasedCount(seg) == 0,
          "leased=" + NativeOpLease.leasedCount(seg));
      boolean closed = false;
      String closeDetail = "";
      try {
        seg.close();
        closed = true;
      } catch (IllegalStateException e) {
        closeDetail = String.valueOf(e.getMessage());
      }
      check("claimed.close-ok", closed, closeDetail);
    } finally {
      try {
        lease.release();
      } catch (IllegalStateException ignored) {
        // Already released as the executor's last use.
      }
      try {
        seg.close();
      } catch (IllegalStateException ignored) {
        // Recorded above.
      }
    }
  }

  /**
   * Live roundtrip through the shared lane: the worker runs the call and
   * releases the span lease after the last buffer use, before the
   * completion publishes — afterwards no pin remains and close succeeds.
   * The NUL row proves the native call ran, so the release rows are not
   * vacuous.
   */
  private static void liveRoundtrip(Scheduler s) {
    NativeSegment msg = new NativeSegment(512);
    try {
      Fiber f = s.newFiber(0);
      f.next = ContinueResume.frame();
      for (int i = 0; i < 512; i++) {
        msg.setByte(i, (byte) 0xA5);
      }
      int st = StrerrorOps.request(f, 2, Addr.nativeAddr(msg, 0), 512);
      check("live.block", st == Abi.BLOCK, "st=" + st);
      long deadline = System.nanoTime() + 5_000_000_000L;
      boolean parked = true;
      while (parked && System.nanoTime() < deadline) {
        s.caps.get(0).drainInbox();
        synchronized (RtsLock.LOCK) {
          parked = f.state == FiberState.BLOCKED;
        }
        if (parked) {
          java.util.concurrent.locks.LockSupport.parkNanos(1_000_000L);
        }
      }
      check("live.completed", !parked, "state=" + f.state);
      int guard = 10;
      while (f.state != FiberState.DONE && guard-- > 0) {
        s.stepCapability(0);
      }
      check("live.resume-done", f.state == FiberState.DONE && f.w[0] == 0L,
          "state=" + f.state + " w0=" + f.w[0]);
      int nul = -1;
      for (int i = 0; i < 512; i++) {
        if (msg.getByte(i) == 0) {
          nul = i;
          break;
        }
      }
      check("live.message-nul", nul > 0, "nul=" + nul);
      check("live.released", NativeOpLease.leasedCount(msg) == 0,
          "leased=" + NativeOpLease.leasedCount(msg));
      boolean closed = false;
      String closeDetail = "";
      try {
        msg.close();
        closed = true;
      } catch (IllegalStateException e) {
        closeDetail = String.valueOf(e.getMessage());
      }
      check("live.close-ok", closed, closeDetail);
    } finally {
      try {
        msg.close();
      } catch (IllegalStateException ignored) {
        // Recorded above.
      }
    }
  }

  /**
   * Validation precedes acquisition: a closed owner refuses in the shared
   * validator before any lease exists — the fiber stays RUNNING, unparked,
   * with no waiter and no pin.
   */
  private static void closedRefuses(Scheduler s) {
    Fiber f = s.newFiber(0);
    f.next = ContinueResume.frame();
    NativeSegment doomed = new NativeSegment(32);
    Addr doomedAddr = Addr.nativeAddr(doomed, 0);
    doomed.close();
    String message = null;
    try {
      StrerrorOps.request(f, 2, doomedAddr, 32);
    } catch (IllegalStateException e) {
      message = e.getMessage();
    } catch (Throwable t) {
      check("refuse.closed", false, "WRONG THROWABLE: " + t);
      return;
    }
    check("refuse.closed",
        message != null && message.startsWith("REFUSED") && message.contains("closed"),
        String.valueOf(message));
    check("refuse.fiber-untouched",
        f.state == FiberState.RUNNING && f.blockedOn == null && f.waitToken == null,
        "state=" + f.state);
    boolean leaked;
    synchronized (RtsLock.LOCK) {
      leaked = StrerrorOps.LANE.waiters.stream().anyMatch(w -> w.fiber == f);
    }
    check("refuse.no-waiter", !leaked, "waiter leaked");
    check("refuse.no-pin", NativeOpLease.leasedCount(doomed) == 0,
        "leased=" + NativeOpLease.leasedCount(doomed));
  }

  /**
   * The synchronous direct call holds a span lease across the downcall
   * plus the ERANGE ellipsis writes and releases it in a finally: after
   * repeated direct calls no pin remains. The NUL row proves the native
   * calls ran, so the release row is not vacuous.
   */
  private static void syncPinZero() {
    NativeSegment msg = new NativeSegment(512);
    try {
      boolean ran = true;
      String detail = "";
      for (int i = 0; i < 25; i++) {
        try {
          int rc = StrerrorOps.strerror(2, Addr.nativeAddr(msg, 0), 512);
          if (rc != 0) {
            ran = false;
            detail = "rc=" + rc;
            break;
          }
        } catch (Throwable t) {
          ran = false;
          detail = String.valueOf(t);
          break;
        }
      }
      check("sync.calls-ran", ran, detail);
      int nul = -1;
      for (int i = 0; i < 512; i++) {
        if (msg.getByte(i) == 0) {
          nul = i;
          break;
        }
      }
      check("sync.message-nul", nul > 0, "nul=" + nul);
      check("sync.released", NativeOpLease.leasedCount(msg) == 0,
          "leased=" + NativeOpLease.leasedCount(msg));
      boolean closed = false;
      String closeDetail = "";
      try {
        msg.close();
        closed = true;
      } catch (IllegalStateException e) {
        closeDetail = String.valueOf(e.getMessage());
      }
      check("sync.close-ok", closed, closeDetail);
    } finally {
      try {
        msg.close();
      } catch (IllegalStateException ignored) {
        // Recorded above.
      }
    }
  }

  /**
   * A racing close cannot win between the pin, the downcall, and the
   * ERANGE ellipsis writes: a closer thread hammers the round's segment
   * while the caller loops the synchronous direct call. A close that
   * wins BEFORE the pin is legal and surfaces either as a clean {@code
   * REFUSED} (validation or acquire) or as {@code use-after-close} from
   * the pre-pin validation window ({@code validated} touches {@code
   * seg.segment()} before {@code acquireSpan}; the async path shares
   * this window by reviewed design). The {@code use-after-close}
   * classification is exact: while the pin is held close refuses, so
   * the flag it reports can never trip mid-call — only a failure with
   * any other signature (an FFM scope error from the downcall or the
   * ellipsis writes) fails the leg. A fresh segment per round keeps
   * every round raced. Bounded: fixed rounds and iterations, one
   * joined closer thread.
   */
  private static void syncCloseHammer() {
    final int rounds = 200;
    final int perRound = 50;
    final java.util.concurrent.atomic.AtomicReference<NativeSegment> current =
        new java.util.concurrent.atomic.AtomicReference<>(null);
    final java.util.concurrent.atomic.AtomicBoolean stop =
        new java.util.concurrent.atomic.AtomicBoolean(false);
    Thread closer = new Thread(() -> {
      while (!stop.get()) {
        NativeSegment seg = current.get();
        if (seg != null) {
          try {
            seg.close();
          } catch (IllegalStateException ignored) {
            // Leased in-flight or already closed: keep hammering.
          }
        } else {
          Thread.yield();
        }
      }
    }, "strerrorspan-sync-closer");
    closer.setDaemon(true);
    closer.start();
    int raced = 0;
    int cleanEnds = 0;
    int validationRaceEnds = 0;
    int bad = 0;
    String firstBad = null;
    try {
      for (int r = 0; r < rounds; r++) {
        NativeSegment seg = new NativeSegment(512);
        Addr buf = Addr.nativeAddr(seg, 0);
        current.set(seg);
        try {
          for (int i = 0; i < perRound; i++) {
            raced++;
            try {
              int rc = StrerrorOps.strerror(2, buf, 512);
              if (rc != 0) {
                bad++;
                if (firstBad == null) {
                  firstBad = "round " + r + " iter " + i + ": rc=" + rc;
                }
                break;
              }
            } catch (RuntimeException e) {
              String m = e.getMessage();
              if (m != null && m.startsWith("REFUSED")) {
                // Legal: the racing close won between calls.
                cleanEnds++;
                break;
              }
              if ("use-after-close".equals(m)) {
                // Legal: the racing close won inside the pre-pin
                // validation window (see the leg note).
                validationRaceEnds++;
                break;
              }
              bad++;
              if (firstBad == null) {
                firstBad = "round " + r + " iter " + i + ": " + e;
              }
              break;
            }
          }
        } finally {
          current.set(null);
          try {
            seg.close();
          } catch (IllegalStateException ignored) {
            // The closer may have won: recorded via cleanEnds.
          }
        }
      }
    } finally {
      stop.set(true);
      try {
        closer.join(5000);
      } catch (InterruptedException e) {
        Thread.currentThread().interrupt();
      }
    }
    check("sync-hammer.closer-done", !closer.isAlive(), "closer still running");
    check("sync-hammer.raced", raced >= rounds, "raced=" + raced);
    check("sync-hammer.contended", cleanEnds + validationRaceEnds >= 1,
        "cleanEnds=" + cleanEnds + " validationRaceEnds=" + validationRaceEnds);
    check("sync-hammer.no-midcall-wins", bad == 0,
        "bad=" + bad
            + " first="
            + firstBad
            + " cleanEnds="
            + cleanEnds
            + " validationRaceEnds="
            + validationRaceEnds);
  }

  /**
   * Definitely-not-started rejection is the only early release: with the
   * shared lane dead, submit refuses before enqueue and request() releases
   * the lease it just acquired — no pin remains and close succeeds. Runs
   * last: it kills the shared lane.
   */
  private static void deadLaneRejects(Scheduler s) {
    StrerrorOps.LANE.workerDied(new RuntimeException("injected strerrorspan lane death"));
    Fiber f = s.newFiber(0);
    f.next = ContinueResume.frame();
    NativeSegment seg = new NativeSegment(32);
    try {
      String message = null;
      try {
        StrerrorOps.request(f, 2, Addr.nativeAddr(seg, 0), 32);
      } catch (IllegalStateException e) {
        message = e.getMessage();
      } catch (Throwable t) {
        check("reject.dead-lane", false, "WRONG THROWABLE: " + t);
        return;
      }
      check("reject.dead-lane", "strerror worker died".equals(message), String.valueOf(message));
      check("reject.fiber-untouched",
          f.state == FiberState.RUNNING && f.blockedOn == null && f.waitToken == null,
          "state=" + f.state);
      boolean leaked;
      synchronized (RtsLock.LOCK) {
        leaked = StrerrorOps.LANE.waiters.stream().anyMatch(w -> w.fiber == f);
      }
      check("reject.no-waiter", !leaked, "waiter leaked");
      check("reject.released", NativeOpLease.leasedCount(seg) == 0,
          "leased=" + NativeOpLease.leasedCount(seg));
      boolean closed = false;
      String closeDetail = "";
      try {
        seg.close();
        closed = true;
      } catch (IllegalStateException e) {
        closeDetail = String.valueOf(e.getMessage());
      }
      check("reject.close-ok", closed, closeDetail);
    } finally {
      try {
        seg.close();
      } catch (IllegalStateException ignored) {
        // Recorded above.
      }
    }
  }
}
