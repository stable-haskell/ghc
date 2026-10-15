// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.util.ArrayList;
import java.util.List;

/**
 * NativeRequest-adoption checks for {@link StrerrorOps} (Goal 0028): the
 * adopted typed-request contract implemented DIRECTLY on {@code StrerrorTask}
 * (final POOL owner, fiber, edge, SAME span lease, one authoritative
 * settlement latch), edge-before-task construction, linking-task binding
 * validation in {@code link} (never settling), the single task latch shared
 * by completion/fault/cancel, and both arbitration orders against {@link
 * BoundTask.Slot} with exactly one winner.
 *
 * <p>Deterministic and native-free: scratch non-starting lanes, canned
 * completion answers, direct fault injection, and real scheduler posts —
 * no sleeps, no worker loops, no libc calls. Every acquired span lease is
 * released by the test (the scratch lanes run no worker loop).
 *
 * <p>Run: {@code timeout 300 java -Xmx1g -cp <classes>
 * ghcjvm.rts.StrerrorReqCheck}. Exits nonzero on any failure.
 */
public final class StrerrorReqCheck {
  private StrerrorReqCheck() {}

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
      System.err.println("usage: StrerrorReqCheck");
      System.exit(2);
      return;
    }
    slotIdentity();
    slotNegatives();
    linkBinding();
    laneThenSlot();
    slotThenLane();
    faultVersusSlot();
    if (!FAILURES.isEmpty()) {
      System.out.println("failed: " + FAILURES);
      System.exit(1);
    }
    System.out.println("strerrorreq-cases " + passed);
  }

  private static BoundTask attached(String tag) {
    BoundTask t = new BoundTask();
    Fiber bound = new Fiber(1000L, 64, false);
    bound.osBound = true;
    bound.state = FiberState.RUNNING;
    t.attach(bound, new Thread(tag));
    return t;
  }

  private static WaitEdge edgeFor(Object lane, Fiber f, long token) {
    return new WaitEdge(
        WaitEdge.Kind.SAFE_STRERROR, WaitEdge.EdgeClass.RESOURCE_TO_WAITER, lane, f, token);
  }

  private static StrerrorOps.StrerrorTask task(
      Fiber f, WaitEdge edge, NativeSegment seg, NativeOpLease lease) {
    return new StrerrorOps.StrerrorTask(
        BoundTask.OwnerKind.POOL, f, edge, 2, seg, 0, 32, lease);
  }

  /** Simulated park on a scratch lane: link plus BLOCKED state under the lock. */
  private static void linkSimulated(
      StrerrorOps.StrerrorLane lane, Fiber f, StrerrorOps.StrerrorTask task, WaitEdge edge) {
    synchronized (RtsLock.LOCK) {
      lane.linkingTask = task;
      try {
        lane.link(f, edge);
      } finally {
        lane.linkingTask = null;
      }
      f.blockedOn = lane;
      f.waitToken = edge;
      f.state = FiberState.BLOCKED;
    }
  }

  private static boolean hasHandoffFor(Scheduler s, Fiber f) {
    synchronized (RtsLock.LOCK) {
      return s.caps.get(0).inbox.stream()
          .anyMatch(m -> m instanceof MessageHandOffComplete ho && ho.target() == f);
    }
  }

  private static boolean hasNullSlotHandoffFor(Scheduler s, Fiber f) {
    synchronized (RtsLock.LOCK) {
      return s.caps.get(0).inbox.stream()
          .anyMatch(
              m -> m instanceof MessageHandOffComplete ho
                  && ho.target() == f
                  && ho.payloadSlot() == null);
    }
  }

  private static void shutdown(Scheduler s) {
    try {
      s.unbindCarrier(0);
    } catch (RuntimeException ignored) {
      // Never bound.
    }
    s.shutdown();
  }

  /**
   * Slot identity: the slot publishes the SAME concrete task (never a
   * wrapper) and every accessor delegates to the request's fixed
   * identity; the lease accessor returns the SAME span lease. The
   * leaseless mechanics task still publishes (the lease is never
   * liveness-checked) with {@code hasLease} false and a loud {@code
   * lease()} refusal.
   */
  private static void slotIdentity() {
    Scheduler s = new Scheduler(1);
    NativeSegment seg = new NativeSegment(32);
    try {
      Fiber f = s.newFiber(0);
      f.next = ContinueResume.frame();
      StrerrorOps.StrerrorLane lane = new StrerrorOps.StrerrorLane("strerrorreq-ident", false);
      WaitEdge edge = edgeFor(lane, f, 31L);
      NativeOpLease lease = NativeOpLease.acquireSpan(Addr.nativeAddr(seg, 0), 32);
      try {
        StrerrorOps.StrerrorTask t = task(f, edge, seg, lease);
        BoundTask.Slot slot = new BoundTask.Slot(t);
        check("ident.same-request", slot.request() == t, "slot wrapped the task");
        check("ident.owner-pool", slot.owner() == BoundTask.OwnerKind.POOL,
            String.valueOf(slot.owner()));
        check("ident.fiber", slot.fiber() == f, "fiber mismatch");
        check("ident.token", slot.token() == edge, "token mismatch");
        check("ident.kind", edge.kind == WaitEdge.Kind.SAFE_STRERROR,
            String.valueOf(edge.kind));
        check("ident.has-lease", slot.hasLease(), "span lease not reported");
        check("ident.same-lease", slot.lease() == lease, "lease mismatch");
        WaitEdge bareEdge = edgeFor(lane, f, 32L);
        StrerrorOps.StrerrorTask bare =
            new StrerrorOps.StrerrorTask(BoundTask.OwnerKind.POOL, f, bareEdge, 2, seg, 0, 32);
        BoundTask.Slot bareSlot = new BoundTask.Slot(bare);
        check("ident.bare-publishes", bareSlot.request() == bare, "leaseless task refused");
        check("ident.bare-no-lease", !bareSlot.hasLease(), "phantom lease reported");
        String refused = null;
        try {
          bareSlot.lease();
        } catch (IllegalStateException e) {
          refused = e.getMessage();
        }
        check("ident.bare-lease-refuses",
            refused != null && refused.contains("carries no lease"), String.valueOf(refused));
      } finally {
        lease.release();
      }
    } finally {
      seg.close();
      shutdown(s);
    }
  }

  private static String slotRefused(StrerrorOps.StrerrorTask t) {
    try {
      new BoundTask.Slot(t);
    } catch (IllegalStateException | NullPointerException e) {
      return String.valueOf(e.getMessage());
    }
    return null;
  }

  /**
   * Binding negatives with adjacent valid rows: publication validates the
   * fixed (owner, fiber, token, token-waiter) identity. Each refusal names
   * its field; the exact-identity task beside it publishes.
   */
  private static void slotNegatives() {
    Scheduler s = new Scheduler(1);
    NativeSegment seg = new NativeSegment(32);
    try {
      Fiber f = s.newFiber(0);
      f.next = ContinueResume.frame();
      Fiber g = s.newFiber(0);
      g.next = ContinueResume.frame();
      StrerrorOps.StrerrorLane lane = new StrerrorOps.StrerrorLane("strerrorreq-neg", false);
      WaitEdge edge = edgeFor(lane, f, 33L);
      NativeOpLease lease = NativeOpLease.acquireSpan(Addr.nativeAddr(seg, 0), 32);
      try {
        StrerrorOps.StrerrorTask valid = task(f, edge, seg, lease);
        check("bind.valid", new BoundTask.Slot(valid).request() == valid, "valid refused");
        String mOwner = slotRefused(
            new StrerrorOps.StrerrorTask(null, f, edge, 2, seg, 0, 32, lease));
        check("bind.owner-null-refuses",
            mOwner != null && mOwner.contains("owner"), String.valueOf(mOwner));
        String mFiber = slotRefused(
            new StrerrorOps.StrerrorTask(BoundTask.OwnerKind.POOL, null, edge, 2, seg, 0, 32,
                lease));
        check("bind.fiber-null-refuses",
            mFiber != null && mFiber.contains("fiber"), String.valueOf(mFiber));
        String mToken = slotRefused(
            new StrerrorOps.StrerrorTask(BoundTask.OwnerKind.POOL, f, null, 2, seg, 0, 32, lease));
        check("bind.token-null-refuses",
            mToken != null && mToken.contains("token"), String.valueOf(mToken));
        WaitEdge foreign = edgeFor(lane, g, 34L);
        String mWaiter = slotRefused(
            new StrerrorOps.StrerrorTask(
                BoundTask.OwnerKind.POOL, f, foreign, 2, seg, 0, 32, lease));
        check("bind.waiter-mismatch-refuses",
            mWaiter != null && mWaiter.contains("token waiter"), String.valueOf(mWaiter));
        check("bind.exact-token-valid",
            new BoundTask.Slot(task(f, edge, seg, lease)).token() == edge, "exact refused");
        check("bind.exact-fiber-valid",
            new BoundTask.Slot(task(f, edge, seg, lease)).fiber() == f, "exact refused");
        String mNull = slotRefused(null);
        check("bind.null-request-refuses",
            mNull != null && mNull.contains("BoundTask.Slot request"), String.valueOf(mNull));
      } finally {
        lease.release();
      }
    } finally {
      seg.close();
      shutdown(s);
    }
  }

  private static String linkRefused(StrerrorOps.StrerrorLane lane, Fiber f, WaitEdge edge) {
    try {
      lane.link(f, edge);
    } catch (IllegalStateException e) {
      return e.getMessage();
    }
    return null;
  }

  /**
   * Link binding: {@code link} validates the linking-task triple
   * (task/edge/fiber correspondence) and links nothing on mismatch; the
   * exact triple links, records the waiter, and never settles. Unlink is
   * exact-token at owner wake-apply.
   */
  private static void linkBinding() {
    Scheduler s = new Scheduler(1);
    NativeSegment seg = new NativeSegment(32);
    try {
      Fiber f = s.newFiber(0);
      f.next = ContinueResume.frame();
      Fiber g = s.newFiber(0);
      g.next = ContinueResume.frame();
      StrerrorOps.StrerrorLane lane = new StrerrorOps.StrerrorLane("strerrorreq-link", false);
      WaitEdge edge = edgeFor(lane, f, 35L);
      WaitEdge other = edgeFor(lane, f, 36L);
      NativeOpLease lease = NativeOpLease.acquireSpan(Addr.nativeAddr(seg, 0), 32);
      try {
        StrerrorOps.StrerrorTask t = task(f, edge, seg, lease);
        String mNone;
        int sizeNone;
        synchronized (RtsLock.LOCK) {
          mNone = linkRefused(lane, f, edge);
          sizeNone = lane.waiters.size();
        }
        check("link.none-refuses",
            mNone != null && mNone.contains("without a submitted task"), String.valueOf(mNone));
        check("link.none-empty", sizeNone == 0, "size=" + sizeNone);
        String mFiber;
        int sizeFiber;
        synchronized (RtsLock.LOCK) {
          lane.linkingTask = t;
          try {
            mFiber = linkRefused(lane, g, edge);
          } finally {
            lane.linkingTask = null;
          }
          sizeFiber = lane.waiters.size();
        }
        check("link.fiber-mismatch-refuses",
            mFiber != null && mFiber.contains("without a submitted task"), String.valueOf(mFiber));
        check("link.fiber-mismatch-empty", sizeFiber == 0, "size=" + sizeFiber);
        String mEdge;
        int sizeEdge;
        synchronized (RtsLock.LOCK) {
          lane.linkingTask = t;
          try {
            mEdge = linkRefused(lane, f, other);
          } finally {
            lane.linkingTask = null;
          }
          sizeEdge = lane.waiters.size();
        }
        check("link.edge-mismatch-refuses",
            mEdge != null && mEdge.contains("without a submitted task"), String.valueOf(mEdge));
        check("link.edge-mismatch-empty", sizeEdge == 0, "size=" + sizeEdge);
        boolean linked;
        boolean unsettled;
        synchronized (RtsLock.LOCK) {
          lane.linkingTask = t;
          try {
            lane.link(f, edge);
          } finally {
            lane.linkingTask = null;
          }
          linked = lane.waiters.size() == 1 && lane.waiters.getFirst().task == t;
          unsettled = !t.settled() && !lane.waiters.getFirst().settled();
        }
        check("link.exact-links", linked, "waiter not recorded");
        check("link.never-settles", unsettled, "link settled the task");
        int sizeWrong;
        synchronized (RtsLock.LOCK) {
          lane.afterWake(f, other);
          sizeWrong = lane.waiters.size();
          lane.afterWake(f, edge);
        }
        check("link.unlink-exact-token", sizeWrong == 1, "size=" + sizeWrong);
        int sizeAfter;
        synchronized (RtsLock.LOCK) {
          sizeAfter = lane.waiters.size();
        }
        check("link.owner-unlinks", sizeAfter == 0, "size=" + sizeAfter);
      } finally {
        lease.release();
      }
    } finally {
      seg.close();
      shutdown(s);
    }
  }

  /**
   * Lane-then-Slot: the lane completion wins (answer recorded, handoff
   * posted, waiter kept BLOCKED until the owner applies it); a Slot
   * arbitration on the SAME task loses, a same-request rewrap on a fresh
   * generation loses, a late fault records nothing, and cancel is LOST.
   */
  private static void laneThenSlot() {
    Scheduler s = new Scheduler(1);
    NativeSegment seg = new NativeSegment(32);
    try {
      Fiber f = s.newFiber(0);
      f.next = ContinueResume.frame();
      StrerrorOps.StrerrorLane lane = new StrerrorOps.StrerrorLane("strerrorreq-lane-first", false);
      NativeOpLease lease = NativeOpLease.acquireSpan(Addr.nativeAddr(seg, 0), 32);
      try {
        WaitEdge edge = edgeFor(lane, f, 37L);
        StrerrorOps.StrerrorTask t = task(f, edge, seg, lease);
        lane.submitTask(t);
        linkSimulated(lane, f, t, edge);
        s.block(f);
        check("order.live-cancel-defers",
            lane.cancel(f, edge) == CancelResult.NOT_INTERRUPTIBLE, "live cancel did not defer");
        lane.complete(t, 42);
        boolean alias;
        boolean kept;
        synchronized (RtsLock.LOCK) {
          alias = lane.waiters.size() == 1 && lane.waiters.getFirst().settled();
          kept = lane.waiters.size() == 1 && lane.waiters.getFirst().task == t;
        }
        check("order.lane-wins-settled", t.settled(), "task latch missed");
        check("order.lane-wins-alias", alias, "waiter alias missed");
        check("order.lane-wins-w0", f.w[0] == 42L, "w0=" + f.w[0]);
        check("order.lane-wins-handoff", hasNullSlotHandoffFor(s, f), "no null-slot handoff");
        check("order.lane-wins-blocked", f.state == FiberState.BLOCKED,
            "state=" + f.state);
        check("order.lane-wins-kept", kept, "waiter unlinked pre-owner");
        BoundTask bt = attached("strerrorreq-lane-first-slot");
        bt.offer();
        BoundTask.Slot slot = new BoundTask.Slot(t);
        bt.installSlot(slot);
        check("order.slot-after-lane-loses", !bt.tryArbitrate(slot, edge), "Slot won second");
        check("order.slot-after-lane-once", !bt.tryArbitrate(slot, edge), "second won");
        BoundTask bu = attached("strerrorreq-lane-first-rewrap");
        bu.offer();
        BoundTask.Slot rewrap = new BoundTask.Slot(t);
        check("order.rewrap-same", rewrap.request() == t, "not the same request");
        bu.installSlot(rewrap);
        check("order.rewrap-loses", !bu.tryArbitrate(rewrap, edge), "settled request won again");
        lane.failTask(t, new RuntimeException("late fault"));
        check("order.fault-after-win-loses", f.faultMessage() == null,
            "fault=" + f.faultMessage());
        check("order.cancel-lost", lane.cancel(f, edge) == CancelResult.LOST, "cancel not LOST");
        s.caps.get(0).drainInbox();
        boolean unlinked;
        synchronized (RtsLock.LOCK) {
          unlinked = lane.waiters.isEmpty();
        }
        check("order.owner-ready",
            f.state == FiberState.READY && f.blockedOn == null && f.waitToken == null,
            "state=" + f.state);
        check("order.owner-unlinks", unlinked, "settled waiter leaked");
        int guard = 10;
        while (f.state != FiberState.DONE && guard-- > 0) {
          s.stepCapability(0);
        }
        check("order.resume-done", f.state == FiberState.DONE && f.w[0] == 42L,
            "state=" + f.state + " w0=" + f.w[0]);
      } finally {
        lease.release();
      }
    } finally {
      seg.close();
      shutdown(s);
    }
  }

  /**
   * Slot-then-lane: the Slot arbitration wins; the lane completion loses
   * (no write, no post, fiber stays parked with its waiter kept), the
   * lane fault loses, and cancel is LOST. The owner wake-apply unlinks
   * the waiter and clears the task slot through the explicit owner path.
   */
  private static void slotThenLane() {
    Scheduler s = new Scheduler(1);
    NativeSegment seg = new NativeSegment(32);
    try {
      Fiber f = s.newFiber(0);
      f.next = ContinueResume.frame();
      StrerrorOps.StrerrorLane lane = new StrerrorOps.StrerrorLane("strerrorreq-slot-first", false);
      NativeOpLease lease = NativeOpLease.acquireSpan(Addr.nativeAddr(seg, 0), 32);
      try {
        WaitEdge edge = edgeFor(lane, f, 38L);
        StrerrorOps.StrerrorTask t = task(f, edge, seg, lease);
        lane.submitTask(t);
        linkSimulated(lane, f, t, edge);
        s.block(f);
        f.w[0] = -7L;
        BoundTask bt = attached("strerrorreq-slot-first-slot");
        bt.offer();
        BoundTask.Slot slot = new BoundTask.Slot(t);
        bt.installSlot(slot);
        check("reverse.slot-wins", bt.tryArbitrate(slot, edge), "lost the race");
        check("reverse.slot-once", !bt.tryArbitrate(slot, edge), "second won");
        check("reverse.latch-shared", t.settled() && BoundTask.isSettled(slot), "latch split");
        lane.complete(t, 99);
        boolean kept;
        boolean alias;
        synchronized (RtsLock.LOCK) {
          kept = lane.waiters.size() == 1 && lane.waiters.getFirst().task == t;
          alias = lane.waiters.size() == 1 && lane.waiters.getFirst().settled();
        }
        check("reverse.complete-loses-w0", f.w[0] == -7L, "w0=" + f.w[0]);
        check("reverse.complete-loses-no-post", !hasHandoffFor(s, f), "stale handoff posted");
        check("reverse.complete-loses-blocked", f.state == FiberState.BLOCKED,
            "state=" + f.state);
        check("reverse.complete-loses-kept", kept, "waiter unlinked pre-owner");
        check("reverse.settled-alias", alias, "waiter alias missed");
        lane.failTask(t, new RuntimeException("late fault"));
        check("reverse.fault-loses",
            f.faultMessage() == null && !hasHandoffFor(s, f),
            "fault=" + f.faultMessage());
        check("reverse.cancel-lost", lane.cancel(f, edge) == CancelResult.LOST, "cancel not LOST");
        synchronized (RtsLock.LOCK) {
          lane.afterWake(f, edge);
        }
        int sizeAfter;
        synchronized (RtsLock.LOCK) {
          sizeAfter = lane.waiters.size();
        }
        check("reverse.owner-unlinks", sizeAfter == 0, "size=" + sizeAfter);
        check("reverse.owner-clear", bt.clearSlotOnOwnerWake(slot, edge), "clear refused");
        check("reverse.cleared", bt.slot() == null, "slot kept");
        // Test-only finish: no integrated bound owner exists in this slice,
        // so retire the fiber directly (mirrors the g-fiber cleanup in
        // StrerrorCheck).
        synchronized (RtsLock.LOCK) {
          f.blockedOn = null;
          f.waitToken = null;
          f.state = FiberState.DONE;
        }
      } finally {
        lease.release();
      }
    } finally {
      seg.close();
      shutdown(s);
    }
  }

  /**
   * Fault-versus-Slot: the lane fault wins (message recorded, handoff
   * posted, waiter kept BLOCKED); a Slot arbitration on the SAME task
   * loses, a late completion writes nothing, and cancel is LOST.
   */
  private static void faultVersusSlot() {
    Scheduler s = new Scheduler(1);
    NativeSegment seg = new NativeSegment(32);
    try {
      Fiber f = s.newFiber(0);
      f.next = ContinueResume.frame();
      StrerrorOps.StrerrorLane lane = new StrerrorOps.StrerrorLane("strerrorreq-fault-first", false);
      NativeOpLease lease = NativeOpLease.acquireSpan(Addr.nativeAddr(seg, 0), 32);
      try {
        WaitEdge edge = edgeFor(lane, f, 39L);
        StrerrorOps.StrerrorTask t = task(f, edge, seg, lease);
        lane.submitTask(t);
        linkSimulated(lane, f, t, edge);
        s.block(f);
        f.w[0] = -7L;
        lane.failTask(t, new RuntimeException("injected fault-first"));
        check("fault.wins-settled", t.settled(), "task latch missed");
        check("fault.wins-message",
            f.faultMessage() != null && f.faultMessage().contains("injected fault-first"),
            "fault=" + f.faultMessage());
        check("fault.wins-handoff", hasNullSlotHandoffFor(s, f), "no null-slot handoff");
        check("fault.wins-blocked", f.state == FiberState.BLOCKED, "state=" + f.state);
        BoundTask bt = attached("strerrorreq-fault-first-slot");
        bt.offer();
        BoundTask.Slot slot = new BoundTask.Slot(t);
        bt.installSlot(slot);
        check("fault.slot-after-loses", !bt.tryArbitrate(slot, edge), "Slot won second");
        lane.complete(t, 5);
        check("fault.complete-loses-w0", f.w[0] == -7L, "w0=" + f.w[0]);
        check("fault.cancel-lost", lane.cancel(f, edge) == CancelResult.LOST, "cancel not LOST");
        s.caps.get(0).drainInbox();
        boolean unlinked;
        synchronized (RtsLock.LOCK) {
          unlinked = lane.waiters.isEmpty();
        }
        check("fault.owner-ready",
            f.state == FiberState.READY && f.blockedOn == null && f.waitToken == null,
            "state=" + f.state);
        check("fault.owner-unlinks", unlinked, "settled waiter leaked");
        int guard = 10;
        while (f.state != FiberState.DONE && guard-- > 0) {
          s.stepCapability(0);
        }
        check("fault.owner-done",
            f.state == FiberState.DONE && f.faultMessage() != null, "state=" + f.state);
      } finally {
        lease.release();
      }
    } finally {
      seg.close();
      shutdown(s);
    }
  }
}
