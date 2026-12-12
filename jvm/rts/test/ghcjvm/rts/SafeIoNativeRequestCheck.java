// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.util.concurrent.CountDownLatch;
import java.util.concurrent.atomic.AtomicBoolean;

/**
 * NativeRequest/Slot arbitration checks for the ACTUAL {@link SafeIoOps.Request}
 * (Goal 0028 safeioarb slice; same package so the real request type is used).
 *
 * <p>Covers the frozen seam against real requests only (never a foreign-Slot-only
 * substitute): lane-then-Slot order, Slot-then-lane order, same-request rewrap
 * and the two-slot one-winner race (sequential plus threaded), the shared
 * {@code settled} latch, concrete token/fiber/fd/span/direction binding negatives
 * with adjacent valid cases, and the SafeIo {@code complete} path (result
 * recording shares the winning settlement's {@link RtsLock} decision).
 *
 * <p>Each case prints one {@code safeio-nativerequest <name> PASS|FAIL} line with
 * exact evidence bytes; the run exits nonzero while any case fails. Failing
 * binding negatives are source defects for the integrator (never weakened here).
 */
public final class SafeIoNativeRequestCheck {
  private SafeIoNativeRequestCheck() {}

  private static int passed = 0;
  private static int failed = 0;

  /** One named case returning exact evidence bytes on success. */
  private interface Case {
    String run();
  }

  public static void main(String[] args) {
    if (args.length != 0) {
      throw new IllegalArgumentException("usage: SafeIoNativeRequestCheck");
    }
    run("lane-then-slot", SafeIoNativeRequestCheck::laneThenSlot);
    run("slot-then-lane", SafeIoNativeRequestCheck::slotThenLane);
    run("rewrap-loses", SafeIoNativeRequestCheck::rewrapLoses);
    run("two-slot-one-winner", SafeIoNativeRequestCheck::twoSlotOneWinner);
    run("latch-shared", SafeIoNativeRequestCheck::latchShared);
    run("token-waiter-mismatch", SafeIoNativeRequestCheck::tokenWaiterMismatch);
    run("token-waiter-valid", SafeIoNativeRequestCheck::tokenWaiterValid);
    run("direction-read-vs-write", SafeIoNativeRequestCheck::directionReadVsWrite);
    run("direction-write-valid", SafeIoNativeRequestCheck::directionWriteValid);
    run("direction-write-vs-read", SafeIoNativeRequestCheck::directionWriteVsRead);
    run("direction-read-valid", SafeIoNativeRequestCheck::directionReadValid);
    run("direction-unrelated-kind", SafeIoNativeRequestCheck::directionUnrelatedKind);
    run("fd-mismatch", SafeIoNativeRequestCheck::fdMismatch);
    run("fd-valid", SafeIoNativeRequestCheck::fdValid);
    run("span-on-fd-lane", SafeIoNativeRequestCheck::spanOnFdLane);
    run("fd-lease-valid", SafeIoNativeRequestCheck::fdLeaseValid);
    run("complete-path", SafeIoNativeRequestCheck::completePath);
    System.out.println(
        "safeio-nativerequest-cases " + (passed + failed) + " passed=" + passed + " failed=" + failed);
    if (failed != 0) {
      System.exit(1);
    }
  }

  private static void run(String name, Case body) {
    try {
      String evidence = body.run();
      passed++;
      System.out.println("safeio-nativerequest " + name + " PASS " + evidence);
    } catch (Throwable t) {
      failed++;
      System.out.println("safeio-nativerequest " + name + " FAIL " + t);
    }
  }

  /** Lane-then-Slot order: lane wins, Slot publishes, tryArbitrate loses. */
  private static String laneThenSlot() {
    Scheduler s = new Scheduler(1);
    Fiber f = parkable(s);
    NativeSegment seg = new NativeSegment(64);
    try {
      Addr buf = seg.addr(0);
      NativeOpLease lease = NativeOpLease.acquire(5L, buf, 16L);
      try {
        WaitEdge edge = fdEdge(f, false);
        SafeIoOps.Request req =
            new SafeIoOps.Request(BoundTask.OwnerKind.POOL, f, edge, 5, buf, 16L, false, lease);
        boolean laneWon;
        synchronized (RtsLock.LOCK) {
          laneWon = req.trySettle();
        }
        require(laneWon, "lane trySettle lost on a fresh real request");
        // A settled request still publishes; only its re-arbitration loses.
        BoundTask.Slot slot = new BoundTask.Slot(req);
        BoundTask task = liveTask();
        task.installSlot(slot);
        boolean arbitrated = task.tryArbitrate(slot, edge);
        require(!arbitrated, "tryArbitrate won after the lane settled");
        require(req.settled(), "request latch missed the lane win");
        require(BoundTask.isSettled(slot), "seam latch missed the lane win");
        synchronized (RtsLock.LOCK) {
          require(!req.trySettle(), "second trySettle won after lane win");
        }
        return "laneWon=true published=true arbitrate=false settled=true";
      } finally {
        lease.release();
      }
    } finally {
      seg.close();
    }
  }

  /** Reverse order: install Slot, tryArbitrate wins, request.trySettle loses. */
  private static String slotThenLane() {
    Scheduler s = new Scheduler(1);
    Fiber f = parkable(s);
    NativeSegment seg = new NativeSegment(64);
    try {
      Addr buf = seg.addr(0);
      NativeOpLease lease = NativeOpLease.acquire(7L, buf, 16L);
      try {
        WaitEdge edge = fdEdge(f, true);
        SafeIoOps.Request req =
            new SafeIoOps.Request(BoundTask.OwnerKind.POOL, f, edge, 7, buf, 16L, true, lease);
        BoundTask.Slot slot = new BoundTask.Slot(req);
        BoundTask task = liveTask();
        task.installSlot(slot);
        boolean arbitrated = task.tryArbitrate(slot, edge);
        require(arbitrated, "tryArbitrate lost on an unsettled installed slot");
        boolean late;
        synchronized (RtsLock.LOCK) {
          late = req.trySettle();
        }
        require(!late, "request.trySettle won after the Slot won");
        require(!task.tryArbitrate(slot, edge), "second tryArbitrate won after Slot win");
        require(req.settled() && BoundTask.isSettled(slot), "latch not shared-settled");
        return "arbitrate=true trySettle=false re-arbitrate=false settled=true";
      } finally {
        lease.release();
      }
    } finally {
      seg.close();
    }
  }

  /** Same-request rewrap: a NEW Slot on the SAME settled request loses. */
  private static String rewrapLoses() {
    Scheduler s = new Scheduler(1);
    Fiber f = parkable(s);
    NativeSegment seg = new NativeSegment(64);
    try {
      Addr buf = seg.addr(0);
      NativeOpLease lease = NativeOpLease.acquire(5L, buf, 16L);
      try {
        WaitEdge edge = fdEdge(f, false);
        SafeIoOps.Request req =
            new SafeIoOps.Request(BoundTask.OwnerKind.POOL, f, edge, 5, buf, 16L, false, lease);
        synchronized (RtsLock.LOCK) {
          require(req.trySettle(), "setup trySettle lost");
        }
        // Publication of the settled request is admitted; arbitration loses.
        BoundTask.Slot rewrap = new BoundTask.Slot(req);
        BoundTask task = liveTask();
        task.installSlot(rewrap);
        require(!task.tryArbitrate(rewrap, edge), "rewrapped settled request won arbitration");
        require(req.settled() && BoundTask.isSettled(rewrap), "latch not shared-settled");
        return "published=true arbitrate=false settled=true";
      } finally {
        lease.release();
      }
    } finally {
      seg.close();
    }
  }

  /**
   * Two-slot race, one winner: two Slots wrap the SAME unsettled request;
   * exactly one arbitration wins (sequential, then 100 threaded rounds).
   */
  private static String twoSlotOneWinner() {
    Scheduler s = new Scheduler(1);
    NativeSegment seg = new NativeSegment(64);
    try {
      Addr buf = seg.addr(0);
      NativeOpLease lease = NativeOpLease.acquire(5L, buf, 16L);
      try {
        // Sequential: the shared latch admits exactly one winner.
        Fiber f = parkable(s);
        WaitEdge edge = fdEdge(f, true);
        SafeIoOps.Request req =
            new SafeIoOps.Request(BoundTask.OwnerKind.POOL, f, edge, 5, buf, 16L, true, lease);
        BoundTask.Slot first = new BoundTask.Slot(req);
        BoundTask.Slot second = new BoundTask.Slot(req);
        BoundTask taskA = liveTask();
        BoundTask taskB = liveTask();
        taskA.installSlot(first);
        taskB.installSlot(second);
        boolean wonA = taskA.tryArbitrate(first, edge);
        boolean wonB = taskB.tryArbitrate(second, edge);
        require(wonA && !wonB, "sequential two-slot race gave wonA=" + wonA + " wonB=" + wonB);
        require(req.settled() && BoundTask.isSettled(first) && BoundTask.isSettled(second),
            "latch not shared-settled across both slots");

        // Threaded: under real contention exactly one still wins, every round.
        for (int round = 0; round < 100; round++) {
          Fiber rf = parkable(s);
          WaitEdge redge = fdEdge(rf, (round & 1) == 0);
          SafeIoOps.Request rreq = new SafeIoOps.Request(BoundTask.OwnerKind.POOL, rf, redge, 5,
              buf, 16L, (round & 1) == 0, lease);
          BoundTask.Slot slotA = new BoundTask.Slot(rreq);
          BoundTask.Slot slotB = new BoundTask.Slot(rreq);
          BoundTask raceA = liveTask();
          BoundTask raceB = liveTask();
          raceA.installSlot(slotA);
          raceB.installSlot(slotB);
          AtomicBoolean winA = new AtomicBoolean(false);
          AtomicBoolean winB = new AtomicBoolean(false);
          CountDownLatch gun = new CountDownLatch(1);
          Thread a = new Thread(() -> {
            awaitGun(gun);
            winA.set(raceA.tryArbitrate(slotA, redge));
          });
          Thread b = new Thread(() -> {
            awaitGun(gun);
            winB.set(raceB.tryArbitrate(slotB, redge));
          });
          a.setDaemon(true);
          b.setDaemon(true);
          a.start();
          b.start();
          gun.countDown();
          joinBounded(a, "raceA round " + round);
          joinBounded(b, "raceB round " + round);
          require(winA.get() != winB.get(),
              "round " + round + " gave winA=" + winA.get() + " winB=" + winB.get());
        }
        return "sequential=one-winner threaded=100/100-one-winner latch=shared";
      } finally {
        lease.release();
      }
    } finally {
      seg.close();
    }
  }

  /** Latch identity: request.settled == isSettled, unsettled then settled. */
  private static String latchShared() {
    Scheduler s = new Scheduler(1);
    Fiber f = parkable(s);
    NativeSegment seg = new NativeSegment(64);
    try {
      Addr buf = seg.addr(0);
      NativeOpLease lease = NativeOpLease.acquire(5L, buf, 16L);
      try {
        WaitEdge edge = fdEdge(f, false);
        SafeIoOps.Request req =
            new SafeIoOps.Request(BoundTask.OwnerKind.POOL, f, edge, 5, buf, 16L, false, lease);
        BoundTask.Slot slot = new BoundTask.Slot(req);
        require(!req.settled() && !BoundTask.isSettled(slot), "fresh latch reads settled");
        BoundTask task = liveTask();
        task.installSlot(slot);
        require(task.tryArbitrate(slot, edge), "setup arbitration lost");
        require(req.settled() && BoundTask.isSettled(slot), "latch diverged after win");
        return "before=false/true-after=true latch=request==slot";
      } finally {
        lease.release();
      }
    } finally {
      seg.close();
    }
  }

  /** Negative: token waiter is not the request fiber — publication refuses. */
  private static String tokenWaiterMismatch() {
    Scheduler s = new Scheduler(1);
    Fiber f = parkable(s);
    Fiber other = parkable(s);
    NativeSegment seg = new NativeSegment(64);
    try {
      Addr buf = seg.addr(0);
      NativeOpLease lease = NativeOpLease.acquire(5L, buf, 16L);
      try {
        WaitEdge foreign = fdEdge(other, false);
        SafeIoOps.Request req;
        try {
          req = new SafeIoOps.Request(
              BoundTask.OwnerKind.POOL, f, foreign, 5, buf, 16L, false, lease);
        } catch (IllegalStateException refused) {
          return "refused at request: " + refused.getMessage();
        }
        try {
          new BoundTask.Slot(req);
        } catch (IllegalStateException refused) {
          return "refused at slot: " + refused.getMessage();
        }
        throw new AssertionError("misbound token waiter admitted: waiter=fiber#" + other.id
            + " requestFiber=fiber#" + f.id + " fd=5 kind=" + foreign.kind);
      } finally {
        lease.release();
      }
    } finally {
      seg.close();
    }
  }

  /** Adjacent valid: token waiter is the request fiber — admitted, wins. */
  private static String tokenWaiterValid() {
    Scheduler s = new Scheduler(1);
    Fiber f = parkable(s);
    Fiber other = parkable(s);
    NativeSegment seg = new NativeSegment(64);
    try {
      Addr buf = seg.addr(0);
      NativeOpLease lease = NativeOpLease.acquire(5L, buf, 16L);
      try {
        WaitEdge edge = fdEdge(f, false);
        require(edge.waiter == f && edge.waiter != other, "setup waiter miswired");
        SafeIoOps.Request req =
            new SafeIoOps.Request(BoundTask.OwnerKind.POOL, f, edge, 5, buf, 16L, false, lease);
        BoundTask.Slot slot = new BoundTask.Slot(req);
        BoundTask task = liveTask();
        task.installSlot(slot);
        require(task.tryArbitrate(slot, edge), "admitted valid slot lost arbitration");
        return "published=true arbitrate=true waiter=fiber#" + f.id;
      } finally {
        lease.release();
      }
    } finally {
      seg.close();
    }
  }

  /** Negative: FD_READ edge on a write request — publication refuses. */
  private static String directionReadVsWrite() {
    Scheduler s = new Scheduler(1);
    Fiber f = parkable(s);
    NativeSegment seg = new NativeSegment(64);
    try {
      Addr buf = seg.addr(0);
      NativeOpLease lease = NativeOpLease.acquire(5L, buf, 16L);
      try {
        WaitEdge edge = fdEdge(f, false);
        require(edge.kind == WaitEdge.Kind.FD_READ, "setup kind miswired");
        SafeIoOps.Request req;
        try {
          req = new SafeIoOps.Request(
              BoundTask.OwnerKind.POOL, f, edge, 5, buf, 16L, true, lease);
        } catch (IllegalStateException refused) {
          return "refused at request: " + refused.getMessage();
        }
        try {
          new BoundTask.Slot(req);
        } catch (IllegalStateException refused) {
          return "refused at slot: " + refused.getMessage();
        }
        throw new AssertionError(
            "misbound direction admitted: write=true kind=FD_READ fd=5");
      } finally {
        lease.release();
      }
    } finally {
      seg.close();
    }
  }

  /** Adjacent valid: FD_WRITE edge on a write request — admitted, wins. */
  private static String directionWriteValid() {
    Scheduler s = new Scheduler(1);
    Fiber f = parkable(s);
    NativeSegment seg = new NativeSegment(64);
    try {
      Addr buf = seg.addr(0);
      NativeOpLease lease = NativeOpLease.acquire(5L, buf, 16L);
      try {
        WaitEdge edge = fdEdge(f, true);
        require(edge.kind == WaitEdge.Kind.FD_WRITE, "setup kind miswired");
        SafeIoOps.Request req =
            new SafeIoOps.Request(BoundTask.OwnerKind.POOL, f, edge, 5, buf, 16L, true, lease);
        BoundTask.Slot slot = new BoundTask.Slot(req);
        BoundTask task = liveTask();
        task.installSlot(slot);
        require(task.tryArbitrate(slot, edge), "admitted valid slot lost arbitration");
        return "published=true arbitrate=true write=true kind=FD_WRITE";
      } finally {
        lease.release();
      }
    } finally {
      seg.close();
    }
  }

  /** Negative: FD_WRITE edge on a read request — publication refuses. */
  private static String directionWriteVsRead() {
    Scheduler s = new Scheduler(1);
    Fiber f = parkable(s);
    NativeSegment seg = new NativeSegment(64);
    try {
      Addr buf = seg.addr(0);
      NativeOpLease lease = NativeOpLease.acquire(5L, buf, 16L);
      try {
        WaitEdge edge = fdEdge(f, true);
        require(edge.kind == WaitEdge.Kind.FD_WRITE, "setup kind miswired");
        SafeIoOps.Request req;
        try {
          req = new SafeIoOps.Request(
              BoundTask.OwnerKind.POOL, f, edge, 5, buf, 16L, false, lease);
        } catch (IllegalStateException refused) {
          return "refused at request: " + refused.getMessage();
        }
        try {
          new BoundTask.Slot(req);
        } catch (IllegalStateException refused) {
          return "refused at slot: " + refused.getMessage();
        }
        throw new AssertionError(
            "misbound direction admitted: write=false kind=FD_WRITE fd=5");
      } finally {
        lease.release();
      }
    } finally {
      seg.close();
    }
  }

  /** Negative: unrelated edge kind on a read request — publication refuses. */
  private static String directionUnrelatedKind() {
    Scheduler s = new Scheduler(1);
    Fiber f = parkable(s);
    NativeSegment seg = new NativeSegment(64);
    try {
      Addr buf = seg.addr(0);
      NativeOpLease lease = NativeOpLease.acquire(5L, buf, 16L);
      try {
        WaitEdge edge = new WaitEdge(WaitEdge.Kind.SAFE_STRERROR,
            WaitEdge.EdgeClass.RESOURCE_TO_WAITER, SafeIoOps.LANE, f,
            SafeIoOps.LANE.nextEdge.getAndIncrement());
        SafeIoOps.Request req;
        try {
          req = new SafeIoOps.Request(
              BoundTask.OwnerKind.POOL, f, edge, 5, buf, 16L, false, lease);
        } catch (IllegalStateException refused) {
          return "refused at request: " + refused.getMessage();
        }
        try {
          new BoundTask.Slot(req);
        } catch (IllegalStateException refused) {
          return "refused at slot: " + refused.getMessage();
        }
        throw new AssertionError(
            "misbound direction admitted: write=false kind=SAFE_STRERROR fd=5");
      } finally {
        lease.release();
      }
    } finally {
      seg.close();
    }
  }

  /** Adjacent valid: FD_READ edge on a read request — admitted, wins. */
  private static String directionReadValid() {
    Scheduler s = new Scheduler(1);
    Fiber f = parkable(s);
    NativeSegment seg = new NativeSegment(64);
    try {
      Addr buf = seg.addr(0);
      NativeOpLease lease = NativeOpLease.acquire(5L, buf, 16L);
      try {
        WaitEdge edge = fdEdge(f, false);
        require(edge.kind == WaitEdge.Kind.FD_READ, "setup kind miswired");
        SafeIoOps.Request req =
            new SafeIoOps.Request(BoundTask.OwnerKind.POOL, f, edge, 5, buf, 16L, false, lease);
        BoundTask.Slot slot = new BoundTask.Slot(req);
        BoundTask task = liveTask();
        task.installSlot(slot);
        require(task.tryArbitrate(slot, edge), "admitted valid slot lost arbitration");
        return "published=true arbitrate=true write=false kind=FD_READ";
      } finally {
        lease.release();
      }
    } finally {
      seg.close();
    }
  }

  /** Negative: request fd lane differs from the lease fd — publication refuses. */
  private static String fdMismatch() {
    Scheduler s = new Scheduler(1);
    Fiber f = parkable(s);
    NativeSegment seg = new NativeSegment(64);
    try {
      Addr buf = seg.addr(0);
      NativeOpLease lease = NativeOpLease.acquire(7L, buf, 16L);
      try {
        require(lease.hasFd() && lease.fd() == 7L, "setup lease miswired");
        WaitEdge edge = fdEdge(f, false);
        SafeIoOps.Request req;
        try {
          req = new SafeIoOps.Request(
              BoundTask.OwnerKind.POOL, f, edge, 5, buf, 16L, false, lease);
        } catch (IllegalStateException refused) {
          return "refused at request: " + refused.getMessage();
        }
        try {
          new BoundTask.Slot(req);
        } catch (IllegalStateException refused) {
          return "refused at slot: " + refused.getMessage();
        }
        throw new AssertionError("misbound fd admitted: requestFd=5 leaseFd=7");
      } finally {
        lease.release();
      }
    } finally {
      seg.close();
    }
  }

  /** Adjacent valid: request fd lane equals the lease fd — admitted, wins. */
  private static String fdValid() {
    Scheduler s = new Scheduler(1);
    Fiber f = parkable(s);
    NativeSegment seg = new NativeSegment(64);
    try {
      Addr buf = seg.addr(0);
      NativeOpLease lease = NativeOpLease.acquire(5L, buf, 16L);
      try {
        require(lease.hasFd() && lease.fd() == 5L, "setup lease miswired");
        WaitEdge edge = fdEdge(f, false);
        SafeIoOps.Request req =
            new SafeIoOps.Request(BoundTask.OwnerKind.POOL, f, edge, 5, buf, 16L, false, lease);
        BoundTask.Slot slot = new BoundTask.Slot(req);
        BoundTask task = liveTask();
        task.installSlot(slot);
        require(task.tryArbitrate(slot, edge), "admitted valid slot lost arbitration");
        return "published=true arbitrate=true requestFd=5 leaseFd=5";
      } finally {
        lease.release();
      }
    } finally {
      seg.close();
    }
  }

  /** Negative: span-only lease on an fd-lane request — publication refuses. */
  private static String spanOnFdLane() {
    Scheduler s = new Scheduler(1);
    Fiber f = parkable(s);
    NativeSegment seg = new NativeSegment(64);
    try {
      Addr buf = seg.addr(0);
      NativeOpLease span = NativeOpLease.acquireSpan(buf, 16L);
      try {
        require(!span.hasFd(), "setup span carries an fd lane");
        WaitEdge edge = fdEdge(f, false);
        SafeIoOps.Request req;
        try {
          req = new SafeIoOps.Request(
              BoundTask.OwnerKind.POOL, f, edge, 5, buf, 16L, false, span);
        } catch (IllegalStateException refused) {
          return "refused at request: " + refused.getMessage();
        }
        try {
          new BoundTask.Slot(req);
        } catch (IllegalStateException refused) {
          return "refused at slot: " + refused.getMessage();
        }
        throw new AssertionError("span-only lease admitted on fd lane: requestFd=5 hasFd=false");
      } finally {
        span.release();
      }
    } finally {
      seg.close();
    }
  }

  /** Adjacent valid: fd lease on an fd-lane request — admitted, wins. */
  private static String fdLeaseValid() {
    Scheduler s = new Scheduler(1);
    Fiber f = parkable(s);
    NativeSegment seg = new NativeSegment(64);
    try {
      Addr buf = seg.addr(0);
      NativeOpLease lease = NativeOpLease.acquire(9L, buf, 16L);
      try {
        require(lease.hasFd() && lease.fd() == 9L, "setup lease miswired");
        WaitEdge edge = fdEdge(f, true);
        SafeIoOps.Request req =
            new SafeIoOps.Request(BoundTask.OwnerKind.POOL, f, edge, 9, buf, 16L, true, lease);
        BoundTask.Slot slot = new BoundTask.Slot(req);
        BoundTask task = liveTask();
        task.installSlot(slot);
        require(task.tryArbitrate(slot, edge), "admitted valid slot lost arbitration");
        return "published=true arbitrate=true requestFd=9 leaseFd=9";
      } finally {
        lease.release();
      }
    } finally {
      seg.close();
    }
  }

  /**
   * SafeIo complete path on a real lane-linked request: the winning settlement
   * records the result under the same {@link RtsLock} decision, a losing second
   * completion records nothing, and the seam latch observes the lane win.
   */
  private static String completePath() {
    Scheduler s = new Scheduler(1);
    Fiber f = parkable(s);
    NativeSegment seg = new NativeSegment(64);
    WaitEdge edge = null;
    try {
      Addr buf = seg.addr(8);
      NativeOpLease lease = NativeOpLease.acquire(11L, buf, 16L);
      try {
        edge = fdEdge(f, false);
        SafeIoOps.Request req = new SafeIoOps.Request(
            BoundTask.OwnerKind.POOL, f, edge, 11, buf, 16L, false, lease);
        // Manual lane-link mirroring submit (no queue: no worker involvement).
        synchronized (RtsLock.LOCK) {
          SafeIoOps.LANE.linking = req;
          try {
            Fiber.park(f, SafeIoOps.LANE, edge);
          } catch (RuntimeException e) {
            SafeIoOps.LANE.linking = null;
            throw e;
          }
          SafeIoOps.LANE.linking = null;
          require(f.state == FiberState.BLOCKED, "manual lane-link did not BLOCK");
        }
        s.block(f);
        require(SafeIoOps.LANE.requests.contains(req), "request not lane-linked");
        SafeIoOps.complete(req, 7L, 0, null);
        require(req.settled, "complete did not settle");
        require(req.result == 7L && req.errno == 0 && req.failure == null,
            "complete recorded result=" + req.result + " errno=" + req.errno
                + " failure=" + req.failure);
        // Production trace recording is optional. Check the actual owner
        // inbox and the exact request token before delivery instead.
        synchronized (RtsLock.LOCK) {
          require(s.caps.get(0).inbox.peekLast() instanceof MessageSafeIoComplete posted
              && posted.target() == f && posted.token() == edge
              && posted.result() == 7L && posted.errno() == 0 && posted.failureText() == null,
              "complete did not post to the owner");
        }
        // A losing second completion records nothing: the winner's bytes stand.
        SafeIoOps.complete(req, 99L, 5, "late");
        require(req.result == 7L && req.errno == 0 && req.failure == null,
            "losing complete overwrote winner: result=" + req.result + " errno=" + req.errno
                + " failure=" + req.failure);
        BoundTask.Slot slot = new BoundTask.Slot(req);
        require(BoundTask.isSettled(slot), "seam latch missed the lane settlement");
        return "settled=true result=7 errno=0 failure=null loser=no-overwrite posted=true";
      } finally {
        lease.release();
        synchronized (RtsLock.LOCK) {
          SafeIoOps.LANE.afterWake(f, edge);
        }
        require(!laneHas(f, edge), "lane cleanup left the request linked");
      }
    } finally {
      seg.close();
    }
  }

  /** True while the global lane still links exactly this request. */
  private static boolean laneHas(Fiber f, WaitEdge edge) {
    for (SafeIoOps.Request r : SafeIoOps.LANE.requests) {
      if (r.fiber == f && r.edge == edge) {
        return true;
      }
    }
    return false;
  }

  /** An fd-lane park edge for {@code f}, exactly as the submit path builds it. */
  private static WaitEdge fdEdge(Fiber f, boolean write) {
    return new WaitEdge(write ? WaitEdge.Kind.FD_WRITE : WaitEdge.Kind.FD_READ,
        WaitEdge.EdgeClass.RESOURCE_TO_WAITER, SafeIoOps.LANE, f,
        SafeIoOps.LANE.nextEdge.getAndIncrement());
  }

  /** A RUNNING fiber with a resume point, ready for {@link Fiber#park}. */
  private static Fiber parkable(Scheduler s) {
    Fiber f = s.newFiber(0);
    f.next = ContinueResume.frame();
    return f;
  }

  /** A bound task with a live generation, ready for {@code installSlot}. */
  private static BoundTask liveTask() {
    Scheduler s = new Scheduler(1);
    Fiber f = s.newFiber(0);
    f.osBound = true;
    BoundTask task = new BoundTask();
    task.attach(f, Thread.currentThread());
    task.offer();
    return task;
  }

  private static void awaitGun(CountDownLatch gun) {
    try {
      gun.await();
    } catch (InterruptedException e) {
      Thread.currentThread().interrupt();
      throw new AssertionError("race gun interrupted", e);
    }
  }

  private static void joinBounded(Thread t, String what) {
    try {
      t.join(5000L);
    } catch (InterruptedException e) {
      Thread.currentThread().interrupt();
      throw new AssertionError(what + " join interrupted", e);
    }
    if (t.isAlive()) {
      throw new AssertionError(what + " still alive after 5000ms");
    }
  }

  private static void require(boolean condition, String message) {
    if (!condition) {
      throw new AssertionError(message);
    }
  }
}
