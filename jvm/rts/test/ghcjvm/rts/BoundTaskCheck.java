// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.util.ArrayDeque;
import java.util.ArrayList;
import java.util.List;

/**
 * Bound-task mechanics checks (Goal 0028 bound-task slice): attachment,
 * epoch/phase transfer, helper-finally RELEASED ACK with generation
 * revocation, carrier-null-is-not-ACK, typed slot ownership, pool-death
 * scoping, token arbitration, SAFE lane non-interruptibility, two-way
 * eligibility search (no drop/reorder/false-idle), helper sessions, native
 * outcome capture, and shared-budget accounting.
 *
 * <p>The adopted BOUND REQUEST seam is exercised throughout: {@code
 * TestRequest} implements {@link BoundTask.NativeRequest} DIRECTLY on the
 * concrete request object (final identity, RtsLock-guarded latch, no
 * per-slot wrapper), slots store only the request, and settlement is the
 * request's own false-&gt;true latch. The span factory is consumed directly:
 * slot leases ARE {@link NativeOpLease} objects ({@link
 * NativeOpLease#acquireSpan} for span-only pins; no private registry). The
 * full regression bar runs here: mismatched payload/token/lease refused,
 * lane-then-slot and reverse one winner, NEW slot on a settled SAME request
 * loses, two-slot race one winner, post-ACK/revocation still allows
 * unsettled, and arbitration/race negatives under contention.
 *
 * <p>Unit mechanics only: no scheduler wiring, no carriers started, no
 * native calls, no network. Every thread value is an unstarted identity
 * except the bounded joining race threads. The Haskell+C pthread/TLS proof
 * matrix runs after coordinator wiring and is NOT claimed here.
 */
public final class BoundTaskCheck {
  private BoundTaskCheck() {}

  private static int total = 0;
  private static int failed = 0;

  private static void check(String name, boolean cond, String detail) {
    total++;
    if (cond) {
      System.out.println("ok " + name);
    } else {
      failed++;
      System.out.println("FAIL " + name + " :: " + detail);
    }
  }

  private static Fiber fiber(boolean osBound, FiberState state) {
    Fiber f = new Fiber(1000L, 64, false);
    f.osBound = osBound;
    f.state = state;
    return f;
  }

  private static BoundTask attached() {
    BoundTask t = new BoundTask();
    t.attach(fiber(true, FiberState.RUNNING), new Thread("bound-task"));
    return t;
  }

  /**
   * Concrete test request implementing the adopted {@link
   * BoundTask.NativeRequest} view DIRECTLY (final identity fixed before
   * publication, RtsLock-guarded settled latch, trySettle is only the
   * false-&gt;true winner decision). No per-slot wrapper exists anywhere:
   * slots hold this same object.
   */
  private static final class TestRequest implements BoundTask.NativeRequest {
    private final BoundTask.OwnerKind owner;
    private final Fiber fiber;
    private final WaitEdge token;
    private final NativeOpLease lease;
    /** Guard: {@link RtsLock#LOCK}. */
    private boolean settled;

    TestRequest(
        BoundTask.OwnerKind owner, Fiber fiber, WaitEdge token, NativeOpLease lease) {
      this.owner = owner;
      this.fiber = fiber;
      this.token = token;
      this.lease = lease;
    }

    @Override
    public BoundTask.OwnerKind owner() {
      return owner;
    }

    @Override
    public Fiber fiber() {
      return fiber;
    }

    @Override
    public WaitEdge token() {
      return token;
    }

    @Override
    public NativeOpLease lease() {
      return lease;
    }

    @Override
    public boolean settled() {
      synchronized (RtsLock.LOCK) {
        return settled;
      }
    }

    @Override
    public boolean trySettle() {
      synchronized (RtsLock.LOCK) {
        if (settled) {
          return false;
        }
        settled = true;
        return true;
      }
    }
  }

  private static TestRequest request(
      BoundTask.OwnerKind owner, Fiber fiber, WaitEdge token, NativeOpLease lease) {
    return new TestRequest(owner, fiber, token, lease);
  }

  private static BoundTask.Slot slot(
      BoundTask.OwnerKind owner, WaitEdge token, NativeOpLease lease) {
    // The request fiber is the token waiter (exact correspondence); every
    // migrated call site builds its edge on the intended fiber.
    return new BoundTask.Slot(new TestRequest(owner, token.waiter, token, lease));
  }

  private static BoundTask.Slot slotOn(
      BoundTask.OwnerKind owner, Fiber fiber, WaitEdge token, NativeOpLease lease) {
    return new BoundTask.Slot(new TestRequest(owner, fiber, token, lease));
  }

  private static WaitEdge edge(Fiber f, Object resource, WaitEdge.Kind kind) {
    return new WaitEdge(
        kind, WaitEdge.EdgeClass.RESOURCE_TO_WAITER, resource, f, 0L);
  }

  // ---- bound park snapshots -------------------------------------------------

  private static void snapshotBoundGroup() {
    // A fiber parked on a bound lane with the installed slot naming its
    // exact fiber/token is ALWAYS_LIVE (slot presence is the liveness
    // fact; settled-ness is never consulted).
    BoundTask t = attached();
    t.offer();
    BoundTask.BoundTaskLane lane = new BoundTask.BoundTaskLane(t);
    Fiber f = t.boundFiber();
    f.state = FiberState.RUNNING;
    f.next = ContinueResume.frame();
    WaitEdge e = edge(f, lane, WaitEdge.Kind.FD_READ);
    BoundTask.Slot s = slot(BoundTask.OwnerKind.BOUND, e, null);
    t.installSlot(s);
    synchronized (RtsLock.LOCK) {
      Fiber.park(f, lane, e);
    }
    RootSnapshot.ParkClass park = null;
    String detail = "";
    try {
      park = parkOf(new RootSnapshot.Builder().addFiber(f).build(), f);
    } catch (RootSnapshot.SnapshotFailedException failed) {
      detail = String.valueOf(failed.getMessage());
    }
    check("snap.bound-live", park == RootSnapshot.ParkClass.ALWAYS_LIVE, detail);
    synchronized (RtsLock.LOCK) {
      lane.afterWake(f, e);
    }

    // A forged token kind on the same lane shape fails before any generic
    // FD rejection: link accepts the kind, the classifier must not.
    BoundTask u = attached();
    u.offer();
    BoundTask.BoundTaskLane ulane = new BoundTask.BoundTaskLane(u);
    Fiber uf = u.boundFiber();
    uf.state = FiberState.RUNNING;
    uf.next = ContinueResume.frame();
    WaitEdge ue = edge(uf, ulane, WaitEdge.Kind.TIMER);
    BoundTask.Slot us = slot(BoundTask.OwnerKind.BOUND, ue, null);
    u.installSlot(us);
    synchronized (RtsLock.LOCK) {
      Fiber.park(uf, ulane, ue);
    }
    RootSnapshot.ParkClass upark = null;
    String udetail = "";
    try {
      upark = parkOf(new RootSnapshot.Builder().addFiber(uf).build(), uf);
    } catch (RootSnapshot.SnapshotFailedException failed) {
      udetail = String.valueOf(failed.getMessage());
    }
    check("snap.bound-kind-refuses",
        upark == null && udetail.contains("unpaired bound park"), udetail);
    synchronized (RtsLock.LOCK) {
      ulane.afterWake(uf, ue);
    }

    // A POOL-owned slot installs and links (installSlot/link do not check
    // ownership), but the classifier must not root it as a bound park.
    BoundTask p = attached();
    p.offer();
    BoundTask.BoundTaskLane plane = new BoundTask.BoundTaskLane(p);
    Fiber pf = p.boundFiber();
    pf.state = FiberState.RUNNING;
    pf.next = ContinueResume.frame();
    WaitEdge pe = edge(pf, plane, WaitEdge.Kind.FD_WRITE);
    BoundTask.Slot ps = slotOn(BoundTask.OwnerKind.POOL, pf, pe, null);
    p.installSlot(ps);
    synchronized (RtsLock.LOCK) {
      Fiber.park(pf, plane, pe);
    }
    RootSnapshot.ParkClass ppark = null;
    String pdetail = "";
    try {
      ppark = parkOf(new RootSnapshot.Builder().addFiber(pf).build(), pf);
    } catch (RootSnapshot.SnapshotFailedException failed) {
      pdetail = String.valueOf(failed.getMessage());
    }
    check("snap.bound-owner-refuses",
        ppark == null && pdetail.contains("without an installed request"), pdetail);
    synchronized (RtsLock.LOCK) {
      plane.afterWake(pf, pe);
    }

    // A slot for a foreign fiber installs and links on this task's lane,
    // but the classifier requires the task's attached fiber.
    BoundTask g = attached();
    g.offer();
    BoundTask.BoundTaskLane glane = new BoundTask.BoundTaskLane(g);
    Fiber gf = fiber(false, FiberState.RUNNING);
    gf.next = ContinueResume.frame();
    WaitEdge ge = edge(gf, glane, WaitEdge.Kind.FD_READ);
    TestRequest greq = request(BoundTask.OwnerKind.BOUND, gf, ge, null);
    BoundTask.Slot gs = new BoundTask.Slot(greq);
    g.installSlot(gs);
    synchronized (RtsLock.LOCK) {
      Fiber.park(gf, glane, ge);
    }
    RootSnapshot.ParkClass gpark = null;
    String gdetail = "";
    try {
      gpark = parkOf(new RootSnapshot.Builder().addFiber(gf).build(), gf);
    } catch (RootSnapshot.SnapshotFailedException failed) {
      gdetail = String.valueOf(failed.getMessage());
    }
    check("snap.bound-fiber-refuses",
        gpark == null && gdetail.contains("without an installed request"), gdetail);
    synchronized (RtsLock.LOCK) {
      glane.afterWake(gf, ge);
    }

    // Settled-but-installed stays live: arbitration won before the park,
    // so phase/settled-ness must never gate the root.
    BoundTask v = attached();
    v.offer();
    BoundTask.BoundTaskLane vlane = new BoundTask.BoundTaskLane(v);
    Fiber vf = v.boundFiber();
    WaitEdge ve = edge(vf, vlane, WaitEdge.Kind.FD_READ);
    TestRequest vreq = request(BoundTask.OwnerKind.BOUND, vf, ve, null);
    BoundTask.Slot vs = new BoundTask.Slot(vreq);
    v.installSlot(vs);
    check("snap.bound-settled-wins", v.tryArbitrate(vs, ve), "lost");
    vf.state = FiberState.RUNNING;
    vf.next = ContinueResume.frame();
    synchronized (RtsLock.LOCK) {
      Fiber.park(vf, vlane, ve);
    }
    RootSnapshot.ParkClass vpark = null;
    String vdetail = "";
    try {
      vpark = parkOf(new RootSnapshot.Builder().addFiber(vf).build(), vf);
    } catch (RootSnapshot.SnapshotFailedException failed) {
      vdetail = String.valueOf(failed.getMessage());
    }
    check("snap.bound-settled-live", vpark == RootSnapshot.ParkClass.ALWAYS_LIVE, vdetail);
    synchronized (RtsLock.LOCK) {
      vlane.afterWake(vf, ve);
    }
  }

  private static RootSnapshot.ParkClass parkOf(RootSnapshot snap, Fiber f) {
    for (RootSnapshot.FiberRoots roots : snap.fibers()) {
      if (roots.fiberId == f.id) {
        return roots.park;
      }
    }
    throw new AssertionError("fiber " + f.id + " missing from snapshot");
  }

  // ---- attachment ---------------------------------------------------------

  private static void attachGroup() {
    Fiber f = fiber(true, FiberState.RUNNING);
    Thread c = new Thread("bound-task");
    BoundTask t = new BoundTask();
    t.attach(f, c);
    check("attach.ok", t.boundFiber() == f && t.boundCarrier() == c, "identity");
    check("attach.phase-idle", t.phase() == BoundTask.Phase.IDLE, String.valueOf(t.phase()));
    check("attach.epoch-zero", t.epoch() == 0L, "epoch=" + t.epoch());

    BoundTask u = new BoundTask();
    try {
      u.attach(null, c);
      check("attach.null-fiber", false, "no throw");
    } catch (NullPointerException e) {
      check("attach.null-fiber", true, "");
    }
    try {
      u.attach(f, null);
      check("attach.null-task", false, "no throw");
    } catch (NullPointerException e) {
      check("attach.null-task", true, "");
    }
    try {
      u.attach(fiber(false, FiberState.RUNNING), c);
      check("attach.unbound-refused", false, "no throw");
    } catch (IllegalStateException e) {
      check("attach.unbound-refused", true, "");
    }
    check("attach.unbound-no-mutation", u.boundFiber() == null, "attached");
    try {
      t.attach(fiber(true, FiberState.RUNNING), new Thread("other"));
      check("attach.double-refused", false, "no throw");
    } catch (IllegalStateException e) {
      check("attach.double-refused", true, "");
    }
    check("attach.double-keeps-first", t.boundCarrier() == c, "moved");
  }

  // ---- offer/bind/ack -----------------------------------------------------

  private static void transferGroup() {
    BoundTask t = attached();
    long g = t.offer();
    check("offer.epoch-one", g == 1L, "g=" + g);
    check("offer.phase", t.phase() == BoundTask.Phase.OFFERED, String.valueOf(t.phase()));
    check("offer.live", t.isLive(g) && !t.isLive(g + 1) && !t.isLive(0L), "live set");
    Thread h = new Thread("helper");
    check("bind.ok", t.bind(g, h), "refused");
    check("bind.phase", t.phase() == BoundTask.Phase.HELD, String.valueOf(t.phase()));
    check("bind.carrier", t.helperCarrier() == h, "carrier");
    check("bind.live-held", t.isLive(g), "not live in HELD");
    check("ack.ok", t.ack(g), "refused");
    check("ack.phase", t.phase() == BoundTask.Phase.RELEASED, String.valueOf(t.phase()));
    check("ack.released", t.isReleased(), "not released");
    check("ack.not-live", !t.isLive(g), "still live");
    check("ack.clears-carrier", t.helperCarrier() == null, "carrier kept");
    long g2 = t.offer();
    check("offer.after-release", g2 == 2L && t.phase() == BoundTask.Phase.OFFERED, "g2=" + g2);
    check("offer.old-dead", !t.isLive(g) && t.isLive(g2), "old live");
  }

  private static void offerNegativeGroup() {
    BoundTask u = new BoundTask();
    try {
      u.offer();
      check("offer.unattached-refused", false, "no throw");
    } catch (IllegalStateException e) {
      check("offer.unattached-refused", true, "");
    }
    BoundTask t = attached();
    t.offer();
    try {
      t.offer();
      check("offer.double-refused", false, "no throw");
    } catch (IllegalStateException e) {
      check("offer.double-refused", true, "");
    }
    check("offer.double-no-bump", t.epoch() == 1L, "epoch=" + t.epoch());
  }

  private static void bindNegativeGroup() {
    BoundTask t = attached();
    // No offer: the owner is live on its task; a helper must not steal it.
    check("bind.idle-no-steal", !t.bind(1L, new Thread("h")), "stole live owner");
    check("bind.idle-phase", t.phase() == BoundTask.Phase.IDLE, String.valueOf(t.phase()));
    long g = t.offer();
    check("bind.foreign-gen", !t.bind(g + 1, new Thread("h")), "bound foreign gen");
    check("bind.zero-gen", !t.bind(0L, new Thread("h")), "bound gen 0");
    try {
      t.bind(g, null);
      check("bind.null-helper", false, "no throw");
    } catch (NullPointerException e) {
      check("bind.null-helper", true, "");
    }
    check("bind.null-no-mutation", t.phase() == BoundTask.Phase.OFFERED, String.valueOf(t.phase()));
    Thread h1 = new Thread("h1");
    Thread h2 = new Thread("h2");
    check("bind.first", t.bind(g, h1), "refused");
    check("bind.second-refused", !t.bind(g, h2), "second helper bound");
    check("bind.keeps-first", t.helperCarrier() == h1, "carrier moved");
  }

  private static void ackNegativeGroup() {
    BoundTask t = attached();
    long g = t.offer();
    check("ack.offered-refused", !t.ack(g), "acked OFFERED");
    check("ack.foreign-refused", !t.ack(g + 100), "acked foreign gen");
    Thread h = new Thread("h");
    t.bind(g, h);
    check("ack.first", t.ack(g), "refused");
    check("ack.second-refused", !t.ack(g), "double ACK");
    check("ack.released-kept", t.isReleased(), "lost RELEASED");
  }

  // ---- revocation ---------------------------------------------------------

  private static void revokeGroup() {
    // Return before bind revokes the generation.
    BoundTask t = attached();
    long g = t.offer();
    check("revoke.offered", t.revokeOnNativeReturn(), "not revoked");
    check("revoke.phase-idle", t.phase() == BoundTask.Phase.IDLE, String.valueOf(t.phase()));
    check("revoke.gen-dead", !t.isLive(g), "still live");
    check("revoke.late-bind", !t.bind(g, new Thread("late")), "late bind won");
    check("revoke.late-ack", !t.ack(g), "late ACK won");
    check("revoke.not-released", !t.isReleased(), "revoke looks released");
    long g2 = t.offer();
    check("revoke.next-offer", g2 == g + 1 && t.isLive(g2), "g2=" + g2);

    // Return while HELD arms return-pending; the helper ACK is still required.
    BoundTask u = attached();
    long h = u.offer();
    u.bind(h, new Thread("helper"));
    check("revoke.held-arms", !u.revokeOnNativeReturn(), "revoked HELD");
    check("revoke.held-kept", u.phase() == BoundTask.Phase.HELD, String.valueOf(u.phase()));
    check("revoke.pending", u.isReturnPending(), "not pending");
    check("revoke.held-live", u.isLive(h), "not live");
    check("revoke.ack-after-return", u.ack(h), "ACK refused after return");
    check("revoke.released", u.isReleased(), "not released");

    // No outstanding transfer: no-op.
    BoundTask v = attached();
    check("revoke.idle-noop", !v.revokeOnNativeReturn(), "revoked IDLE");
    check("revoke.idle-clean", !v.isReturnPending(), "pending set");
  }

  private static void carrierNullGroup() {
    BoundTask t = attached();
    long g = t.offer();
    t.bind(g, new Thread("helper"));
    t.noteUnbound();
    check("carrier.null-clears", t.helperCarrier() == null, "carrier kept");
    check("carrier.null-not-ack", !t.isReleased(), "null carrier reads RELEASED");
    check("carrier.null-keeps-held", t.phase() == BoundTask.Phase.HELD, String.valueOf(t.phase()));
    t.noteUnbound();
    check("carrier.unbind-idempotent", t.phase() == BoundTask.Phase.HELD, "moved");
    check("carrier.ack-after-unbind", t.ack(g), "ACK refused");
    check("carrier.released", t.isReleased(), "not released");
  }

  // ---- slot ---------------------------------------------------------------

  private static void slotGroup() {
    BoundTask t = attached();
    Fiber f = t.boundFiber();
    WaitEdge e = edge(f, new Object(), WaitEdge.Kind.FD_READ);
    BoundTask.Slot s = slot(BoundTask.OwnerKind.BOUND, e, null);
    try {
      t.installSlot(s);
      check("slot.idle-refused", false, "no throw");
    } catch (IllegalStateException ex) {
      check("slot.idle-refused", true, "");
    }
    long g = t.offer();
    try {
      t.installSlot(null);
      check("slot.null-refused", false, "no throw");
    } catch (NullPointerException ex) {
      check("slot.null-refused", true, "");
    }
    t.installSlot(s);
    check("slot.installed", t.slot() == s, "not installed");
    try {
      t.installSlot(slot(BoundTask.OwnerKind.POOL, e, null));
      check("slot.double-refused", false, "no throw");
    } catch (IllegalStateException ex) {
      check("slot.double-refused", true, "");
    }
    check("slot.keeps-first", t.slot() == s, "replaced");
    check("slot.owner", s.owner() == BoundTask.OwnerKind.BOUND, String.valueOf(s.owner()));
    check("slot.token", s.token() == e, "token moved");
    check("slot.fiber", s.fiber() == f, "fiber moved");
    check("slot.no-lease", !s.hasLease(), "lease claimed");
    try {
      s.lease();
      check("slot.absent-lease-refused", false, "no throw");
    } catch (IllegalStateException ex) {
      check("slot.absent-lease-refused", true, "");
    }
    t.bind(g, new Thread("helper"));
    check("slot.kept-held", t.slot() == s, "slot lost in HELD");
    t.ack(g);
    // Slot lifecycle: ACK never clears; the SAME triple survives for
    // post-ACK arbitration until explicit owner clear.
    check("slot.kept-on-ack", t.slot() == s, "slot cleared by ACK");
    check("slot.unsettled-after-ack", !BoundTask.isSettled(s), "settled by ACK");
    // Owner clear before settlement refuses.
    check("slot.clear-unsettled", !t.clearSlotOnOwnerWake(s, e), "cleared unsettled");
    check("slot.kept-after-clear-refusal", t.slot() == s, "slot lost");
    // Requests whose token waiter is not the request fiber refuse
    // pre-publication (waiter correspondence), before install runs.
    BoundTask v = attached();
    v.offer();
    WaitEdge ve = edge(v.boundFiber(), new Object(), WaitEdge.Kind.FD_READ);
    Fiber stranger = fiber(false, FiberState.RUNNING);
    try {
      new BoundTask.Slot(request(BoundTask.OwnerKind.BOUND, stranger, ve, null));
      check("slot.waiter-mismatch-refused", false, "no throw");
    } catch (IllegalStateException ex) {
      check("slot.waiter-mismatch-refused", true, "");
    }
    check("slot.waiter-mismatch-clean", v.slot() == null, "slot installed");

    BoundTask u = attached();
    u.offer();
    WaitEdge ue = edge(u.boundFiber(), new Object(), WaitEdge.Kind.FD_WRITE);
    BoundTask.Slot s2 = slot(BoundTask.OwnerKind.POOL, ue, null);
    u.installSlot(s2);
    u.revokeOnNativeReturn();
    // Revoke never clears either: post-revoke arbitration still wins.
    check("slot.kept-on-revoke", u.slot() == s2, "slot cleared by revoke");
    check("slot.clear-unsettled-revoke", !u.clearSlotOnOwnerWake(s2, ue), "cleared unsettled");
  }

  private static void slotCtorGroup() {
    Fiber f = fiber(false, FiberState.RUNNING);
    WaitEdge e = edge(f, new Object(), WaitEdge.Kind.FD_READ);
    try {
      new BoundTask.Slot(null);
      check("slot.ctor-null-request", false, "no throw");
    } catch (NullPointerException ex) {
      check("slot.ctor-null-request", true, "");
    }
    // Identity not fixed pre-publication refuses loudly (never NPE: the
    // request exists but its seam contract is unmet).
    try {
      new BoundTask.Slot(request(null, f, e, null));
      check("slot.ctor-null-owner", false, "no throw");
    } catch (IllegalStateException ex) {
      check("slot.ctor-null-owner", true, "");
    }
    try {
      new BoundTask.Slot(request(BoundTask.OwnerKind.BOUND, null, e, null));
      check("slot.ctor-null-fiber", false, "no throw");
    } catch (IllegalStateException ex) {
      check("slot.ctor-null-fiber", true, "");
    }
    try {
      new BoundTask.Slot(request(BoundTask.OwnerKind.BOUND, f, null, null));
      check("slot.ctor-null-token", false, "no throw");
    } catch (IllegalStateException ex) {
      check("slot.ctor-null-token", true, "");
    }
    Fiber stranger = fiber(false, FiberState.RUNNING);
    try {
      new BoundTask.Slot(request(BoundTask.OwnerKind.BOUND, stranger, e, null));
      check("slot.ctor-waiter-mismatch", false, "no throw");
    } catch (IllegalStateException ex) {
      check("slot.ctor-waiter-mismatch", true, "");
    }
  }

  private static void poolDeathGroup() {
    WaitEdge e = edge(fiber(false, FiberState.RUNNING), new Object(), WaitEdge.Kind.FD_READ);
    BoundTask.Slot bound = slot(BoundTask.OwnerKind.BOUND, e, null);
    BoundTask.Slot pool = slot(BoundTask.OwnerKind.POOL, e, null);
    check("pooldeath.bound-spared", !BoundTask.poolDeathAffects(bound), "bound failed");
    check("pooldeath.pool-fails", BoundTask.poolDeathAffects(pool), "pool spared");
    try {
      BoundTask.poolDeathAffects(null);
      check("pooldeath.null", false, "no throw");
    } catch (NullPointerException ex) {
      check("pooldeath.null", true, "");
    }
  }

  // ---- arbitration --------------------------------------------------------

  private static void arbitrationGroup() {
    BoundTask t = attached();
    long g = t.offer();
    Fiber f = t.boundFiber();
    WaitEdge e = edge(f, new Object(), WaitEdge.Kind.FD_READ);
    WaitEdge other = edge(f, new Object(), WaitEdge.Kind.FD_READ);
    BoundTask.Slot s = slot(BoundTask.OwnerKind.BOUND, e, null);
    // Not installed: foreign to this generation.
    check("arbitrate.uninstalled", !t.tryArbitrate(s, e), "won uninstalled");
    t.installSlot(s);
    check("arbitrate.mismatch", !t.tryArbitrate(s, other), "won on mismatch");
    check("arbitrate.unsettled", !BoundTask.isSettled(s), "settled by loss");
    // The fiber's waitToken stays through owner arbitration.
    f.waitToken = e;
    check("arbitrate.win", t.tryArbitrate(s, e), "lost the race");
    check("arbitrate.settled", BoundTask.isSettled(s), "not settled");
    check("arbitrate.token-kept", f.waitToken == e, "waitToken cleared");
    check("arbitrate.second", !t.tryArbitrate(s, e), "second completion won");
    BoundTask.Slot foreign = slot(BoundTask.OwnerKind.BOUND, e, null);
    check("arbitrate.foreign-slot", !t.tryArbitrate(foreign, e), "foreign slot won");
    try {
      t.tryArbitrate(null, e);
      check("arbitrate.null-slot", false, "no throw");
    } catch (NullPointerException ex) {
      check("arbitrate.null-slot", true, "");
    }
    try {
      t.tryArbitrate(s, null);
      check("arbitrate.null-token", false, "no throw");
    } catch (NullPointerException ex) {
      check("arbitrate.null-token", true, "");
    }
    try {
      BoundTask.isSettled(null);
      check("arbitrate.settled-null", false, "no throw");
    } catch (NullPointerException ex) {
      check("arbitrate.settled-null", true, "");
    }
    // Keep the generation variable live for the state-machine shape.
    check("arbitrate.gen-live", t.isLive(g), "generation lost");
  }

  // ---- typed-request seam -------------------------------------------------

  private static void seamGroup() {
    Fiber f = fiber(true, FiberState.RUNNING);
    WaitEdge e = edge(f, new Object(), WaitEdge.Kind.FD_READ);
    NativeSegment seg = new NativeSegment(32L);
    NativeOpLease span = NativeOpLease.acquireSpan(seg.addr(0), 32L);
    try {
      // The view lives DIRECTLY on the concrete request: no wrapper class,
      // slot holds the same object, every accessor delegates by identity.
      TestRequest r = request(BoundTask.OwnerKind.BOUND, f, e, span);
      BoundTask.Slot s = new BoundTask.Slot(r);
      check("seam.same-request", s.request() == r, "wrapped or copied");
      check("seam.owner", s.owner() == BoundTask.OwnerKind.BOUND, String.valueOf(s.owner()));
      check("seam.fiber", s.fiber() == f, "fiber moved");
      check("seam.token", s.token() == e, "token moved");
      check("seam.lease", s.hasLease() && s.lease() == span, "lease moved");
      // trySettle is only the persistent false->true winner decision.
      check("seam.unsettled", !r.settled(), "settled fresh");
      check("seam.first-wins", r.trySettle(), "first lost");
      check("seam.settled", r.settled(), "not latched");
      check("seam.second-loses", !r.trySettle(), "second won");
      check("seam.still-settled", r.settled(), "latch moved");
      check("seam.slot-reads-latch", BoundTask.isSettled(s), "slot disagrees");
    } finally {
      span.release();
    }
    // A null lease is the only non-request state: absent pin, loud accessor.
    Fiber g = fiber(false, FiberState.RUNNING);
    WaitEdge ge = edge(g, new Object(), WaitEdge.Kind.FD_WRITE);
    BoundTask.Slot bare = slot(BoundTask.OwnerKind.POOL, ge, null);
    check("seam.bare-no-lease", !bare.hasLease(), "lease claimed");
    try {
      bare.lease();
      check("seam.bare-lease-refused", false, "no throw");
    } catch (IllegalStateException ex) {
      check("seam.bare-lease-refused", true, "");
    }
  }

  // ---- mismatch negatives -------------------------------------------------

  private static void mismatchGroup() {
    BoundTask t = attached();
    t.offer();
    Fiber f = t.boundFiber();
    WaitEdge e = edge(f, new Object(), WaitEdge.Kind.FD_READ);
    WaitEdge wrongToken = edge(f, new Object(), WaitEdge.Kind.FD_READ);
    NativeSegment segA = new NativeSegment(64L);
    NativeSegment segB = new NativeSegment(64L);
    NativeOpLease spanA = NativeOpLease.acquireSpan(segA.addr(0), 64L);
    NativeOpLease spanB = NativeOpLease.acquireSpan(segB.addr(0), 64L);
    try {
      TestRequest r = request(BoundTask.OwnerKind.BOUND, f, e, spanA);
      BoundTask.Slot s = new BoundTask.Slot(r);
      t.installSlot(s);
      // Mismatched token: same slot, wrong token loses without mutation.
      check("mismatch.token", !t.tryArbitrate(s, wrongToken), "won on wrong token");
      check("mismatch.token-unsettled", !r.settled(), "settled by loss");
      // Mismatched payload: same token shape, different request object loses.
      TestRequest impostor = request(BoundTask.OwnerKind.BOUND, f, e, spanA);
      BoundTask.Slot impostorSlot = new BoundTask.Slot(impostor);
      check("mismatch.payload", !t.tryArbitrate(impostorSlot, e), "impostor won");
      check("mismatch.payload-unsettled", !r.settled() && !impostor.settled(), "settled");
      // Mismatched lease: same fiber/token shape, different lease object loses.
      TestRequest leased = request(BoundTask.OwnerKind.BOUND, f, e, spanB);
      BoundTask.Slot leasedSlot = new BoundTask.Slot(leased);
      check("mismatch.lease", !t.tryArbitrate(leasedSlot, e), "wrong lease won");
      check("mismatch.lease-unsettled", !r.settled() && !leased.settled(), "settled");
      // The exact triple still wins exactly once afterwards.
      check("mismatch.exact-wins", t.tryArbitrate(s, e), "exact lost");
      check("mismatch.exact-once", !t.tryArbitrate(s, e), "second won");
      check("mismatch.latch", r.settled() && BoundTask.isSettled(s), "latch missed");
    } finally {
      spanA.release();
      spanB.release();
    }
  }

  // ---- link/arbitration order ---------------------------------------------

  private static void orderGroup() {
    // Lane-then-slot: install -> park/link -> arbitrate -> owner wake-apply.
    BoundTask t = attached();
    t.offer();
    BoundTask.BoundTaskLane lane = new BoundTask.BoundTaskLane(t);
    Fiber f = t.boundFiber();
    f.state = FiberState.RUNNING;
    f.next = ContinueResume.frame();
    WaitEdge e = edge(f, lane, WaitEdge.Kind.FD_READ);
    BoundTask.Slot s = slot(BoundTask.OwnerKind.BOUND, e, null);
    t.installSlot(s);
    synchronized (RtsLock.LOCK) {
      Fiber.park(f, lane, e);
    }
    check("order.link-first-parked", f.state == FiberState.BLOCKED, String.valueOf(f.state));
    check("order.link-first-win", t.tryArbitrate(s, e), "lost");
    check("order.link-first-once", !t.tryArbitrate(s, e), "second won");
    synchronized (RtsLock.LOCK) {
      lane.afterWake(f, e);
    }
    check("order.link-first-cleared", t.slot() == null, "slot kept");

    // Reverse: install -> arbitrate -> park/link -> owner wake-apply. Link
    // validates only (never settles), so the reverse order still yields one
    // winner and the same settled latch.
    BoundTask u = attached();
    u.offer();
    BoundTask.BoundTaskLane ulane = new BoundTask.BoundTaskLane(u);
    Fiber uf = u.boundFiber();
    WaitEdge ue = edge(uf, ulane, WaitEdge.Kind.FD_WRITE);
    TestRequest ureq = request(BoundTask.OwnerKind.BOUND, uf, ue, null);
    BoundTask.Slot us = new BoundTask.Slot(ureq);
    u.installSlot(us);
    check("order.arb-first-win", u.tryArbitrate(us, ue), "lost");
    uf.state = FiberState.RUNNING;
    uf.next = ContinueResume.frame();
    synchronized (RtsLock.LOCK) {
      Fiber.park(uf, ulane, ue);
    }
    check("order.arb-first-parked", uf.state == FiberState.BLOCKED, String.valueOf(uf.state));
    check("order.arb-first-once", !u.tryArbitrate(us, ue), "second won");
    check("order.arb-first-latch", ureq.settled() && BoundTask.isSettled(us), "latch missed");
    // Cancel of the settled wait reports LOST (exactly-once completion kept).
    CancelResult settled;
    synchronized (RtsLock.LOCK) {
      settled = ulane.cancel(uf, ue);
    }
    check("order.arb-first-cancel-lost", settled == CancelResult.LOST, String.valueOf(settled));
    synchronized (RtsLock.LOCK) {
      ulane.afterWake(uf, ue);
    }
    check("order.arb-first-cleared", u.slot() == null, "slot kept");
  }

  // ---- settled-request reuse ----------------------------------------------

  private static void settledReuseGroup() {
    // A NEW Slot on the SAME settled request installs (publication never
    // consults settled-ness) but its arbitration LOSES: the latch already
    // flipped, and trySettle admits no second winner.
    BoundTask t = attached();
    t.offer();
    Fiber f = t.boundFiber();
    WaitEdge e = edge(f, new Object(), WaitEdge.Kind.FD_READ);
    TestRequest r = request(BoundTask.OwnerKind.BOUND, f, e, null);
    BoundTask.Slot first = new BoundTask.Slot(r);
    t.installSlot(first);
    check("reuse.first-wins", t.tryArbitrate(first, e), "lost");
    check("reuse.owner-clear", t.clearSlotOnOwnerWake(first, e), "clear refused");
    BoundTask.Slot second = new BoundTask.Slot(r);
    check("reuse.same-request", second.request() == r, "not the same request");
    t.installSlot(second);
    check("reuse.installed", t.slot() == second, "not installed");
    check("reuse.arbitrate-loses", !t.tryArbitrate(second, e), "settled request won again");
    check("reuse.latch-shared", BoundTask.isSettled(second) && r.settled(), "latch split");
    // The explicit owner path still releases the task slot (settled+installed).
    check("reuse.owner-clear-second", t.clearSlotOnOwnerWake(second, e), "clear refused");
    check("reuse.cleared", t.slot() == null, "slot kept");
  }

  // ---- two-slot race ------------------------------------------------------

  private static void twoSlotRaceGroup() throws InterruptedException {
    // Two slots on two tasks sharing ONE request: concurrent arbitration
    // yields exactly one winner; both slots read the shared latch; each task
    // clears its own slot through the explicit owner path.
    BoundTask t1 = attached();
    BoundTask t2 = attached();
    t1.offer();
    t2.offer();
    Fiber f = fiber(false, FiberState.RUNNING);
    WaitEdge e = edge(f, new Object(), WaitEdge.Kind.FD_READ);
    TestRequest r = request(BoundTask.OwnerKind.BOUND, f, e, null);
    BoundTask.Slot s1 = new BoundTask.Slot(r);
    BoundTask.Slot s2 = new BoundTask.Slot(r);
    t1.installSlot(s1);
    t2.installSlot(s2);
    int threads = 8;
    java.util.concurrent.atomic.AtomicInteger wins = new java.util.concurrent.atomic.AtomicInteger(0);
    java.util.concurrent.CountDownLatch ready = new java.util.concurrent.CountDownLatch(threads);
    java.util.concurrent.CountDownLatch go = new java.util.concurrent.CountDownLatch(1);
    Thread[] ts = new Thread[threads];
    for (int i = 0; i < threads; i++) {
      final BoundTask task = (i % 2 == 0) ? t1 : t2;
      final BoundTask.Slot s = (i % 2 == 0) ? s1 : s2;
      ts[i] = new Thread(
          () -> {
            ready.countDown();
            try {
              go.await();
            } catch (InterruptedException ex) {
              Thread.currentThread().interrupt();
              return;
            }
            if (task.tryArbitrate(s, e)) {
              wins.incrementAndGet();
            }
          },
          "boundtask-twoslot-" + i);
      ts[i].setDaemon(true);
      ts[i].start();
    }
    ready.await();
    go.countDown();
    for (Thread th : ts) {
      th.join(5000L);
    }
    boolean joined = true;
    for (Thread th : ts) {
      joined &= !th.isAlive();
    }
    check("twoslot.joined", joined, "thread stuck");
    check("twoslot.exactly-once", wins.get() == 1, "wins=" + wins.get());
    check("twoslot.shared-latch", r.settled(), "request unsettled");
    check(
        "twoslot.both-read-settled",
        BoundTask.isSettled(s1) && BoundTask.isSettled(s2),
        "slot disagrees");
    check("twoslot.clear-first", t1.clearSlotOnOwnerWake(s1, e), "first clear refused");
    check("twoslot.clear-second", t2.clearSlotOnOwnerWake(s2, e), "second clear refused");
    check("twoslot.cleared", t1.slot() == null && t2.slot() == null, "slot kept");
  }

  // ---- released-lease arbitration -----------------------------------------

  private static void leaseReleaseGroup() {
    // The executor releases before posting: owner arbitration must NOT
    // require the lease to be still active.
    BoundTask t = attached();
    t.offer();
    Fiber f = t.boundFiber();
    WaitEdge e = edge(f, new Object(), WaitEdge.Kind.FD_READ);
    NativeSegment seg = new NativeSegment(64L);
    NativeOpLease span = NativeOpLease.acquireSpan(seg.addr(0), 64L);
    TestRequest r = request(BoundTask.OwnerKind.BOUND, f, e, span);
    BoundTask.Slot s = new BoundTask.Slot(r);
    t.installSlot(s);
    check("released.pinned", NativeOpLease.leasedCount(seg) == 1, "not pinned");
    span.release();
    check("released.unpinned", NativeOpLease.leasedCount(seg) == 0, "still pinned");
    check("released.win", t.tryArbitrate(s, e), "lost after release");
    check("released.settled", BoundTask.isSettled(s), "not settled");
    check("released.clear", t.clearSlotOnOwnerWake(s, e), "clear refused");
    seg.close();

    // Install itself never consults lease liveness either.
    BoundTask u = attached();
    u.offer();
    Fiber uf = u.boundFiber();
    WaitEdge ue = edge(uf, new Object(), WaitEdge.Kind.FD_WRITE);
    NativeSegment seg2 = new NativeSegment(64L);
    NativeOpLease span2 = NativeOpLease.acquireSpan(seg2.addr(0), 64L);
    span2.release();
    BoundTask.Slot us = slotOn(BoundTask.OwnerKind.BOUND, uf, ue, span2);
    u.installSlot(us);
    check("released.install-allowed", u.slot() == us, "install refused");
    check("released.install-win", u.tryArbitrate(us, ue), "lost");
    seg2.close();
  }

  // ---- span-factory adoption ----------------------------------------------

  private static void spanAdoptionGroup() {
    // The slot carries the SAME acquireSpan object: one registry, one close
    // consult, close blocked while pinned, clean after release.
    NativeSegment seg = new NativeSegment(64L);
    check("spanadopt.unpinned", NativeOpLease.leasedCount(seg) == 0, "pinned");
    NativeOpLease span = NativeOpLease.acquireSpan(seg.addr(8), 32L);
    try {
      Fiber f = fiber(true, FiberState.RUNNING);
      WaitEdge e = edge(f, new Object(), WaitEdge.Kind.SAFE_STRERROR);
      BoundTask.Slot s = slotOn(BoundTask.OwnerKind.BOUND, f, e, span);
      check("spanadopt.same-object", s.lease() == span, "not the factory object");
      check("spanadopt.has-lease", s.hasLease(), "lease hidden");
      check("spanadopt.span-only", !span.hasFd(), "fd lane claimed");
      try {
        span.fd();
        check("spanadopt.fd-refused", false, "no throw");
      } catch (IllegalStateException ex) {
        check("spanadopt.fd-refused", ex.getMessage().startsWith("REFUSED:"), ex.getMessage());
      }
      check("spanadopt.count-one", NativeOpLease.leasedCount(seg) == 1, "not pinned");
      try {
        seg.close();
        check("spanadopt.close-blocked", false, "closed under pin");
      } catch (IllegalStateException ex) {
        check("spanadopt.close-blocked", ex.getMessage().startsWith("REFUSED:"), ex.getMessage());
      }
    } finally {
      span.release();
    }
    check("spanadopt.unpinned-after", NativeOpLease.leasedCount(seg) == 0, "kept");
    seg.close();
    check("spanadopt.close-after-release", seg.isClosed(), "not closed");
  }

  // ---- lane ---------------------------------------------------------------

  private static void laneGroup() {
    BoundTask t = attached();
    t.offer();
    BoundTask.BoundTaskLane lane = new BoundTask.BoundTaskLane(t);
    check(
        "lane.uninterruptible",
        lane.interruptibility() == Interruptibility.UNINTERRUPTIBLE,
        String.valueOf(lane.interruptibility()));
    check("lane.task", lane.task() == t, "wrong task");
    try {
      new BoundTask.BoundTaskLane(null);
      check("lane.null-task", false, "no throw");
    } catch (NullPointerException ex) {
      check("lane.null-task", true, "");
    }
    Fiber f = t.boundFiber();
    f.state = FiberState.RUNNING;
    f.next = ContinueResume.frame();
    WaitEdge e = edge(f, lane, WaitEdge.Kind.FD_READ);
    // Link without an installed task slot refuses (single-home handoff).
    try {
      Fiber.park(f, lane, e);
      check("lane.link-no-submit", false, "no throw");
    } catch (IllegalStateException ex) {
      check("lane.link-no-submit", true, "");
    }
    check("lane.link-no-park", f.state == FiberState.RUNNING, String.valueOf(f.state));
    // Install, then link verifies token/fiber/resource triple.
    BoundTask.Slot s = slot(BoundTask.OwnerKind.BOUND, e, null);
    t.installSlot(s);
    Fiber g = fiber(false, FiberState.RUNNING);
    g.next = ContinueResume.frame();
    WaitEdge foreignEdge = edge(g, lane, WaitEdge.Kind.FD_READ);
    try {
      synchronized (RtsLock.LOCK) {
        lane.link(g, foreignEdge);
      }
      check("lane.link-token-mismatch", false, "no throw");
    } catch (IllegalStateException ex) {
      check("lane.link-token-mismatch", true, "");
    }
    WaitEdge wrongLane = edge(f, new Object(), WaitEdge.Kind.FD_READ);
    try {
      synchronized (RtsLock.LOCK) {
        lane.link(f, wrongLane);
      }
      check("lane.link-resource-mismatch", false, "no throw");
    } catch (IllegalStateException ex) {
      check("lane.link-resource-mismatch", true, "");
    }
    // Same installed token, wrong parking fiber: payload mismatch refuses.
    Fiber other = fiber(false, FiberState.RUNNING);
    other.next = ContinueResume.frame();
    try {
      synchronized (RtsLock.LOCK) {
        lane.link(other, e);
      }
      check("lane.link-fiber-mismatch", false, "no throw");
    } catch (IllegalStateException ex) {
      check("lane.link-fiber-mismatch", true, "");
    }
    check("lane.mismatch-keeps-slot", t.slot() == s, "slot disturbed");
    // Submit, park, cancel: live waits are NOT_INTERRUPTIBLE.
    synchronized (RtsLock.LOCK) {
      Fiber.park(f, lane, e);
    }
    check("lane.parked", f.state == FiberState.BLOCKED, String.valueOf(f.state));
    CancelResult live;
    synchronized (RtsLock.LOCK) {
      live = lane.cancel(f, e);
    }
    check("lane.live-not-interruptible", live == CancelResult.NOT_INTERRUPTIBLE, String.valueOf(live));
    check("lane.live-kept", f.blockedOn == lane && f.waitToken == e, "unlinked");
    // Foreign fiber with the same token reports LOST (no match).
    CancelResult foreign;
    synchronized (RtsLock.LOCK) {
      foreign = lane.cancel(fiber(false, FiberState.BLOCKED), e);
    }
    check("lane.foreign-lost", foreign == CancelResult.LOST, String.valueOf(foreign));
    // Settle through the task (SAME concrete slot), then cancel reports LOST.
    check("lane.settle", t.tryArbitrate(s, e), "lost");
    CancelResult settled;
    synchronized (RtsLock.LOCK) {
      settled = lane.cancel(f, e);
    }
    check("lane.settled-lost", settled == CancelResult.LOST, String.valueOf(settled));
    CancelResult absent;
    synchronized (RtsLock.LOCK) {
      absent = lane.cancel(f, edge(f, lane, WaitEdge.Kind.FD_WRITE));
    }
    check("lane.absent-lost", absent == CancelResult.LOST, String.valueOf(absent));
    // Owner wake-apply unlink clears the task slot (explicit owner path).
    synchronized (RtsLock.LOCK) {
      lane.afterWake(f, e);
    }
    check("lane.afterwake-clears-slot", t.slot() == null, "slot kept");
    CancelResult gone;
    synchronized (RtsLock.LOCK) {
      gone = lane.cancel(f, e);
    }
    check("lane.afterwake-unlinks", gone == CancelResult.LOST, String.valueOf(gone));
    // Second afterWake is a no-op (already cleared).
    synchronized (RtsLock.LOCK) {
      lane.afterWake(f, e);
    }
    check("lane.afterwake-idempotent", t.slot() == null, "slot resurrected");
  }

  // ---- eligibility --------------------------------------------------------

  private static void boundVerdictGroup() {
    BoundTask t = attached();
    Fiber bound = t.boundFiber();
    Thread carrier = t.boundCarrier();
    bound.state = FiberState.READY;
    check(
        "elig.bound-ok",
        BoundTaskEligibility.boundTaskVerdict(bound, t, carrier)
            == BoundTaskEligibility.Verdict.ELIGIBLE,
        "refused");
    Fiber child = fiber(false, FiberState.READY);
    check(
        "elig.bound-refuses-child",
        BoundTaskEligibility.boundTaskVerdict(child, t, carrier)
            == BoundTaskEligibility.Verdict.UNBOUND_FIBER_ON_BOUND_TASK,
        "child admitted");
    // Re-queued YIELD child: still refused on the attached carrier.
    child.state = FiberState.READY;
    check(
        "elig.bound-refuses-yield-child",
        BoundTaskEligibility.boundTaskVerdict(child, t, carrier)
            == BoundTaskEligibility.Verdict.UNBOUND_FIBER_ON_BOUND_TASK,
        "yield child admitted");
    check(
        "elig.bound-off-task",
        BoundTaskEligibility.boundTaskVerdict(bound, t, new Thread("x"))
            == BoundTaskEligibility.Verdict.BOUND_FIBER_OFF_TASK,
        "bound fiber admitted off task");
    bound.state = FiberState.BLOCKED;
    check(
        "elig.bound-blocked",
        BoundTaskEligibility.boundTaskVerdict(bound, t, carrier)
            == BoundTaskEligibility.Verdict.NOT_READY,
        "BLOCKED admitted");
    bound.state = FiberState.DONE;
    check(
        "elig.bound-done",
        BoundTaskEligibility.boundTaskVerdict(bound, t, carrier)
            == BoundTaskEligibility.Verdict.NOT_READY,
        "DONE admitted");
    bound.state = FiberState.READY;
    try {
      BoundTaskEligibility.boundTaskVerdict(null, t, carrier);
      check("elig.bound-null-fiber", false, "no throw");
    } catch (NullPointerException e) {
      check("elig.bound-null-fiber", true, "");
    }
    try {
      BoundTaskEligibility.boundTaskVerdict(bound, null, carrier);
      check("elig.bound-null-task", false, "no throw");
    } catch (NullPointerException e) {
      check("elig.bound-null-task", true, "");
    }
    try {
      BoundTaskEligibility.boundTaskVerdict(bound, t, null);
      check("elig.bound-null-carrier", false, "no throw");
    } catch (NullPointerException e) {
      check("elig.bound-null-carrier", true, "");
    }
  }

  private static void helperVerdictGroup() {
    BoundTask t = attached();
    Fiber bound = t.boundFiber();
    bound.state = FiberState.READY;
    // The bound fiber re-queued READY after YIELD: the helper still refuses it.
    check(
        "elig.helper-refuses-bound",
        BoundTaskEligibility.helperVerdict(bound, t)
            == BoundTaskEligibility.Verdict.BOUND_FIBER_OFF_TASK,
        "helper admitted bound main");
    bound.state = FiberState.BLOCKED;
    check(
        "elig.helper-refuses-bound-blocked",
        BoundTaskEligibility.helperVerdict(bound, t)
            == BoundTaskEligibility.Verdict.BOUND_FIBER_OFF_TASK,
        "helper admitted bound BLOCKED");
    Fiber other = fiber(true, FiberState.READY);
    check(
        "elig.helper-refuses-osbound",
        BoundTaskEligibility.helperVerdict(other, t)
            == BoundTaskEligibility.Verdict.BOUND_FIBER_OFF_TASK,
        "helper admitted foreign bound fiber");
    Fiber child = fiber(false, FiberState.READY);
    check(
        "elig.helper-ok",
        BoundTaskEligibility.helperVerdict(child, t) == BoundTaskEligibility.Verdict.ELIGIBLE,
        "refused");
    child.state = FiberState.BLOCKED;
    check(
        "elig.helper-blocked",
        BoundTaskEligibility.helperVerdict(child, t) == BoundTaskEligibility.Verdict.NOT_READY,
        "BLOCKED admitted");
    child.state = FiberState.DONE;
    check(
        "elig.helper-done",
        BoundTaskEligibility.helperVerdict(child, t) == BoundTaskEligibility.Verdict.NOT_READY,
        "DONE admitted");
    try {
      BoundTaskEligibility.helperVerdict(null, t);
      check("elig.helper-null-fiber", false, "no throw");
    } catch (NullPointerException e) {
      check("elig.helper-null-fiber", true, "");
    }
    try {
      BoundTaskEligibility.helperVerdict(child, null);
      check("elig.helper-null-task", false, "no throw");
    } catch (NullPointerException e) {
      check("elig.helper-null-task", true, "");
    }
  }

  private static void searchGroup() {
    BoundTask t = attached();
    Fiber bound = t.boundFiber();
    bound.state = FiberState.READY;
    Thread carrier = t.boundCarrier();
    Fiber c1 = fiber(false, FiberState.READY);
    Fiber c2 = fiber(false, FiberState.READY);
    Fiber blocked = fiber(false, FiberState.BLOCKED);

    // Helper site: skips the bound fiber and the BLOCKED child, finds c1 first.
    ArrayDeque<Fiber> runq = new ArrayDeque<>(List.of(bound, blocked, c1, c2));
    List<Fiber> before = new ArrayList<>(runq);
    BoundTaskEligibility.SearchResult r =
        BoundTaskEligibility.search(runq, BoundTaskEligibility.Site.HELPER, t, new Thread("h"));
    check("search.helper-found", r.outcome() == BoundTaskEligibility.Outcome.FOUND, String.valueOf(r.outcome()));
    check("search.helper-fiber", r.fiber() == c1, "wrong fiber");
    check("search.helper-index", r.index() == 2, "index=" + r.index());
    check("search.helper-scanned", r.scanned() == 3, "scanned=" + r.scanned());
    check("search.no-drop", new ArrayList<>(runq).equals(before), "queue mutated");

    // Bound-task site on the same queue: finds only the bound fiber at 0.
    BoundTaskEligibility.SearchResult b =
        BoundTaskEligibility.search(runq, BoundTaskEligibility.Site.BOUND_TASK, t, carrier);
    check("search.bound-found", b.outcome() == BoundTaskEligibility.Outcome.FOUND, String.valueOf(b.outcome()));
    check("search.bound-fiber", b.fiber() == bound && b.index() == 0, "index=" + b.index());

    // Bound fiber absent: bound-task site reports ALL_INELIGIBLE, not idle.
    ArrayDeque<Fiber> children = new ArrayDeque<>(List.of(c1, c2));
    BoundTaskEligibility.SearchResult ai =
        BoundTaskEligibility.search(children, BoundTaskEligibility.Site.BOUND_TASK, t, carrier);
    check(
        "search.bound-all-ineligible",
        ai.outcome() == BoundTaskEligibility.Outcome.ALL_INELIGIBLE,
        String.valueOf(ai.outcome()));
    check("search.bound-no-false-idle", ai.fiber() == null && ai.scanned() == 2, "scanned=" + ai.scanned());

    // Only the bound fiber queued: helper site reports ALL_INELIGIBLE.
    ArrayDeque<Fiber> boundOnly = new ArrayDeque<>(List.of(bound));
    BoundTaskEligibility.SearchResult hi =
        BoundTaskEligibility.search(boundOnly, BoundTaskEligibility.Site.HELPER, t, new Thread("h"));
    check(
        "search.helper-all-ineligible",
        hi.outcome() == BoundTaskEligibility.Outcome.ALL_INELIGIBLE,
        String.valueOf(hi.outcome()));

    // Empty is EMPTY on both sites.
    ArrayDeque<Fiber> empty = new ArrayDeque<>();
    check(
        "search.helper-empty",
        BoundTaskEligibility.search(empty, BoundTaskEligibility.Site.HELPER, t, new Thread("h")).outcome()
            == BoundTaskEligibility.Outcome.EMPTY,
        "not EMPTY");
    check(
        "search.bound-empty",
        BoundTaskEligibility.search(empty, BoundTaskEligibility.Site.BOUND_TASK, t, carrier).outcome()
            == BoundTaskEligibility.Outcome.EMPTY,
        "not EMPTY");

    try {
      BoundTaskEligibility.search(null, BoundTaskEligibility.Site.HELPER, t, new Thread("h"));
      check("search.null-runq", false, "no throw");
    } catch (NullPointerException e) {
      check("search.null-runq", true, "");
    }
    try {
      BoundTaskEligibility.search(children, null, t, new Thread("h"));
      check("search.null-site", false, "no throw");
    } catch (NullPointerException e) {
      check("search.null-site", true, "");
    }
    try {
      BoundTaskEligibility.search(children, BoundTaskEligibility.Site.HELPER, null, new Thread("h"));
      check("search.null-task", false, "no throw");
    } catch (NullPointerException e) {
      check("search.null-task", true, "");
    }
    try {
      BoundTaskEligibility.search(children, BoundTaskEligibility.Site.BOUND_TASK, t, null);
      check("search.null-carrier", false, "no throw");
    } catch (NullPointerException e) {
      check("search.null-carrier", true, "");
    }
  }

  // ---- session ------------------------------------------------------------

  private static void sessionGroup() {
    // No offer: acquire refuses (no stealing from the live owner).
    BoundTask t = attached();
    BoundTaskHelper.Session s = new BoundTaskHelper.Session(t, new Thread("h"));
    check("session.acquire-idle", !s.acquire(), "acquired IDLE");
    check("session.bind-idle", !s.bind(), "bound without offer");
    check("session.release-idle", !s.release(), "released without offer");
    check("session.revoked-before", s.isRevoked(), "not revoked before acquire");
    check("session.gen-neg", s.generation() == -1L, "gen=" + s.generation());

    // Full cycle: acquire, bind, finally-release ACKs.
    long g = t.offer();
    check("session.acquire", s.acquire(), "refused");
    check("session.gen", s.generation() == g, "gen=" + s.generation());
    check("session.live", !s.isRevoked(), "revoked");
    check("session.bind", s.bind(), "refused");
    check("session.rebind", !s.bind(), "rebound");
    check("session.release", s.release(), "ACK refused");
    check("session.released", t.isReleased(), "not released");
    check("session.release-once", !s.release(), "second release ACKed");

    // Revoked session: binds and ACKs nothing.
    BoundTask u = attached();
    BoundTaskHelper.Session r = new BoundTaskHelper.Session(u, new Thread("h"));
    long g2 = u.offer();
    check("session.rev-acquire", r.acquire() && r.generation() == g2, "refused");
    u.revokeOnNativeReturn();
    check("session.revoked", r.isRevoked(), "not revoked");
    check("session.rev-bind", !r.bind(), "bound revoked gen");
    check("session.rev-release", !r.release(), "ACKed revoked gen");
    check("session.rev-clean", !u.isReleased(), "revoked reads released");

    try {
      new BoundTaskHelper.Session(null, new Thread("h"));
      check("session.null-task", false, "no throw");
    } catch (NullPointerException e) {
      check("session.null-task", true, "");
    }
    try {
      new BoundTaskHelper.Session(t, null);
      check("session.null-helper", false, "no throw");
    } catch (NullPointerException e) {
      check("session.null-helper", true, "");
    }
  }

  private static void handbackGroup() {
    BoundTask t = attached();
    t.offer();
    BoundTaskHelper.Session s = new BoundTaskHelper.Session(t, new Thread("h"));
    s.acquire();
    s.bind();
    // Helper failure shape: catch records terminal cause, finally releases.
    boolean acked = false;
    try {
      try {
        throw new IllegalStateException("helper blew up");
      } catch (IllegalStateException e) {
        check("handback.first", s.handbackTerminal(String.valueOf(e)), "dropped");
        throw e;
      } finally {
        acked = s.release();
      }
    } catch (IllegalStateException expected) {
      check("handback.rethrown", true, "");
    }
    check("handback.ack", acked, "ACK lost on failure path");
    check("handback.released", t.isReleased(), "not released");
    check(
        "handback.cause",
        "java.lang.IllegalStateException: helper blew up".equals(s.terminalCause()),
        String.valueOf(s.terminalCause()));
    check("handback.second-dropped", !s.handbackTerminal("later"), "second cause won");
    check(
        "handback.keeps-first",
        "java.lang.IllegalStateException: helper blew up".equals(s.terminalCause()),
        String.valueOf(s.terminalCause()));
    try {
      s.handbackTerminal(null);
      check("handback.null", false, "no throw");
    } catch (NullPointerException e) {
      check("handback.null", true, "");
    }
    BoundTaskHelper.Session clean =
        new BoundTaskHelper.Session(attached(), new Thread("h"));
    check("handback.clean-null", clean.terminalCause() == null, "cause set");
  }

  // ---- outcome ------------------------------------------------------------

  private static void outcomeGroup() {
    // Success preserves the device errno cell, exactly like C.
    BoundTaskHelper.NativeOutcome ok = new BoundTaskHelper.NativeOutcome();
    check("outcome.fresh", !ok.isCaptured(), "captured");
    ok.capture(7L, 99);
    check("outcome.captured", ok.isCaptured(), "not captured");
    Fiber f = fiber(false, FiberState.BLOCKED);
    f.deviceErrno = 5;
    ok.publishTo(f);
    check("outcome.rc", f.w[0] == 7L, "w[0]=" + f.w[0]);
    check("outcome.errno-preserved", f.deviceErrno == 5, "errno=" + f.deviceErrno);

    // -1 records the captured errno.
    BoundTaskHelper.NativeOutcome err = new BoundTaskHelper.NativeOutcome();
    err.capture(-1L, 9);
    Fiber g = fiber(false, FiberState.BLOCKED);
    g.deviceErrno = 5;
    err.publishTo(g);
    check("outcome.err-rc", g.w[0] == -1L, "w[0]=" + g.w[0]);
    check("outcome.err-recorded", g.deviceErrno == 9, "errno=" + g.deviceErrno);

    // Other negatives (not -1) preserve the cell: errno iff rc == -1.
    BoundTaskHelper.NativeOutcome neg2 = new BoundTaskHelper.NativeOutcome();
    neg2.capture(-2L, 99);
    Fiber h = fiber(false, FiberState.BLOCKED);
    h.deviceErrno = 5;
    neg2.publishTo(h);
    check("outcome.neg2-rc", h.w[0] == -2L, "w[0]=" + h.w[0]);
    check("outcome.neg2-preserved", h.deviceErrno == 5, "errno=" + h.deviceErrno);
    BoundTaskHelper.NativeOutcome neg100 = new BoundTaskHelper.NativeOutcome();
    neg100.capture(-100L, 99);
    Fiber i = fiber(false, FiberState.BLOCKED);
    i.deviceErrno = 7;
    neg100.publishTo(i);
    check("outcome.neg100-preserved", i.deviceErrno == 7, "errno=" + i.deviceErrno);

    try {
      ok.capture(1L, 0);
      check("outcome.double-capture", false, "no throw");
    } catch (IllegalStateException e) {
      check("outcome.double-capture", true, "");
    }
    try {
      new BoundTaskHelper.NativeOutcome().publishTo(fiber(false, FiberState.BLOCKED));
      check("outcome.publish-uncaptured", false, "no throw");
    } catch (IllegalStateException e) {
      check("outcome.publish-uncaptured", true, "");
    }
    try {
      ok.publishTo(null);
      check("outcome.null-fiber", false, "no throw");
    } catch (NullPointerException e) {
      check("outcome.null-fiber", true, "");
    }
  }

  // ---- budget -------------------------------------------------------------

  private static void budgetGroup() {
    check("budget.cap", BoundTaskHelper.Budget.SHARED_CAP == 100000, "cap moved");
    BoundTaskHelper.Budget b = new BoundTaskHelper.Budget();
    check("budget.fresh", b.remaining() == 100000 && b.charged() == 0L, "not fresh");
    // Main and helper charge the SAME instance.
    check("budget.main", b.tryCharge(99999), "refused");
    check("budget.helper", b.tryCharge(1), "helper refused");
    check("budget.spent", b.remaining() == 0 && b.charged() == 100000L, "remaining=" + b.remaining());
    check("budget.exhausted", !b.tryCharge(1), "step 100001 charged");
    check("budget.no-mutation", b.remaining() == 0 && b.charged() == 100000L, "mutated");
    BoundTaskHelper.Budget c = new BoundTaskHelper.Budget();
    check("budget.over", !c.tryCharge(100001), "over-cap charged");
    check("budget.over-clean", c.remaining() == 100000 && c.charged() == 0L, "mutated");
    try {
      c.tryCharge(0);
      check("budget.zero", false, "no throw");
    } catch (IllegalArgumentException e) {
      check("budget.zero", true, "");
    }
    try {
      c.tryCharge(-3);
      check("budget.negative", false, "no throw");
    } catch (IllegalArgumentException e) {
      check("budget.negative", true, "");
    }
  }

  // ---- post-ACK / post-revoke arbitration + stale cases --------------------

  private static void postAckGroup() {
    // Normal nativeReturn -> finally-ACK -> arbitrate keeps its completion.
    BoundTask t = attached();
    long g = t.offer();
    Fiber f = t.boundFiber();
    WaitEdge e = edge(f, new Object(), WaitEdge.Kind.FD_READ);
    BoundTask.Slot s = slot(BoundTask.OwnerKind.BOUND, e, null);
    t.installSlot(s);
    t.bind(g, new Thread("helper"));
    check("postack.held-arms", !t.revokeOnNativeReturn(), "revoked HELD");
    check("postack.ack", t.ack(g), "ACK refused");
    check("postack.slot-kept", t.slot() == s, "slot cleared by ACK");
    f.waitToken = e;
    check("postack.win", t.tryArbitrate(s, e), "lost post-ACK race");
    check("postack.settled", BoundTask.isSettled(s), "not settled");
    check("postack.token-kept", f.waitToken == e, "waitToken cleared");
    check("postack.clear", t.clearSlotOnOwnerWake(s, e), "owner clear refused");
    check("postack.cleared", t.slot() == null, "slot kept after owner clear");
    // Reuse after owner clear succeeds on the next generation.
    long g2 = t.offer();
    WaitEdge e2 = edge(f, new Object(), WaitEdge.Kind.FD_READ);
    BoundTask.Slot s2 = slot(BoundTask.OwnerKind.BOUND, e2, null);
    t.installSlot(s2);
    check("postack.reuse", t.slot() == s2 && t.isLive(g2), "reuse refused");

    // Return-before-bind revokes but keeps the slot for post-revoke wins.
    BoundTask u = attached();
    long h = u.offer();
    Fiber uf = u.boundFiber();
    WaitEdge ue = edge(uf, new Object(), WaitEdge.Kind.FD_WRITE);
    BoundTask.Slot us = slot(BoundTask.OwnerKind.BOUND, ue, null);
    u.installSlot(us);
    check("postrevoke.revoked", u.revokeOnNativeReturn(), "not revoked");
    check("postrevoke.slot-kept", u.slot() == us, "slot cleared by revoke");
    check("postrevoke.win", u.tryArbitrate(us, ue), "lost post-revoke race");
    check("postrevoke.stale-bind", !u.bind(h, new Thread("late")), "late bind won");
    check("postrevoke.stale-ack", !u.ack(h), "late ACK won");
    check("postrevoke.clear", u.clearSlotOnOwnerWake(us, ue), "owner clear refused");
  }

  private static void staleSlotGroup() {
    // Cross-generation: old slot survives the next offer; new install refuses
    // while old is unsettled (no reuse); old arbitration still wins.
    BoundTask t = attached();
    long g1 = t.offer();
    Fiber f = t.boundFiber();
    WaitEdge e1 = edge(f, new Object(), WaitEdge.Kind.FD_READ);
    BoundTask.Slot s1 = slot(BoundTask.OwnerKind.BOUND, e1, null);
    t.installSlot(s1);
    t.bind(g1, new Thread("h"));
    t.ack(g1);
    long g2 = t.offer();
    check("stale.offer-keeps-slot", t.slot() == s1, "slot cleared by next offer");
    WaitEdge e2 = edge(f, new Object(), WaitEdge.Kind.FD_READ);
    BoundTask.Slot s2 = slot(BoundTask.OwnerKind.BOUND, e2, null);
    try {
      t.installSlot(s2);
      check("stale.reuse-refused", false, "no throw");
    } catch (IllegalStateException ex) {
      check("stale.reuse-refused", true, "");
    }
    check("stale.old-kept", t.slot() == s1, "slot replaced");
    check("stale.old-wins", t.tryArbitrate(s1, e1), "old completion lost");
    check("stale.new-loses", !t.tryArbitrate(s2, e2), "uninstalled new won");
    check("stale.clear-old", t.clearSlotOnOwnerWake(s1, e1), "owner clear refused");
    t.installSlot(s2);
    check("stale.reuse-after-clear", t.slot() == s2 && t.isLive(g2), "reuse refused");

    // Stale request: same token shape, different request object loses
    // (slot/request identity decides; separate settled latches).
    BoundTask u = attached();
    u.offer();
    Fiber uf = u.boundFiber();
    WaitEdge ue = edge(uf, new Object(), WaitEdge.Kind.FD_READ);
    TestRequest reqA = request(BoundTask.OwnerKind.BOUND, uf, ue, null);
    TestRequest reqB = request(BoundTask.OwnerKind.BOUND, uf, ue, null);
    BoundTask.Slot sa = new BoundTask.Slot(reqA);
    BoundTask.Slot sb = new BoundTask.Slot(reqB);
    u.installSlot(sa);
    check("stale.req-foreign-loses", !u.tryArbitrate(sb, ue), "stale request won");
    check("stale.req-unsettled", !BoundTask.isSettled(sa) && !BoundTask.isSettled(sb), "settled");
    check("stale.req-installed-wins", u.tryArbitrate(sa, ue), "installed lost");
    check("stale.req-latch-on-request", reqA.settled() && !reqB.settled(), "shared latch");

    // Stale lease: same fiber/token shape, different span-lease object loses.
    BoundTask v = attached();
    v.offer();
    Fiber vf = v.boundFiber();
    WaitEdge ve = edge(vf, new Object(), WaitEdge.Kind.FD_READ);
    NativeSegment segA = new NativeSegment(64L);
    NativeSegment segB = new NativeSegment(64L);
    NativeOpLease spanA = NativeOpLease.acquireSpan(segA.addr(0), 64L);
    NativeOpLease spanB = NativeOpLease.acquireSpan(segB.addr(0), 64L);
    try {
      BoundTask.Slot sla =
          new BoundTask.Slot(request(BoundTask.OwnerKind.BOUND, vf, ve, spanA));
      BoundTask.Slot slb =
          new BoundTask.Slot(request(BoundTask.OwnerKind.BOUND, vf, ve, spanB));
      v.installSlot(sla);
      check("stale.lease-foreign-loses", !v.tryArbitrate(slb, ve), "stale lease won");
      check("stale.lease-installed-wins", v.tryArbitrate(sla, ve), "installed lost");
      check("stale.lease-carried", sla.lease() == spanA && sla.hasLease(), "lease moved");
    } finally {
      spanA.release();
      spanB.release();
    }

    // Stale generation ACK/bind refuse without touching the slot.
    BoundTask w = attached();
    long wg1 = w.offer();
    Fiber wf = w.boundFiber();
    WaitEdge we = edge(wf, new Object(), WaitEdge.Kind.FD_READ);
    BoundTask.Slot ws = slot(BoundTask.OwnerKind.BOUND, we, null);
    w.installSlot(ws);
    w.bind(wg1, new Thread("h"));
    check("stale.gen-foreign-ack", !w.ack(wg1 + 100), "foreign ACK won");
    check("stale.gen-slot-kept", w.slot() == ws, "slot disturbed");
    check("stale.gen-win", w.tryArbitrate(ws, we), "lost");
  }

  private static void clearSlotGroup() {
    BoundTask t = attached();
    t.offer();
    Fiber f = t.boundFiber();
    WaitEdge e = edge(f, new Object(), WaitEdge.Kind.FD_READ);
    WaitEdge other = edge(f, new Object(), WaitEdge.Kind.FD_READ);
    BoundTask.Slot s = slot(BoundTask.OwnerKind.BOUND, e, null);
    t.installSlot(s);
    // Unsettled clear refuses (all negatives), without mutation.
    check("clear.unsettled", !t.clearSlotOnOwnerWake(s, e), "cleared unsettled");
    check("clear.unsettled-kept", t.slot() == s, "slot lost");
    check("clear.unsettled-token", !t.clearSlotOnOwnerWake(s, other), "cleared on mismatch");
    BoundTask.Slot foreign = slot(BoundTask.OwnerKind.BOUND, e, null);
    check("clear.foreign", !t.clearSlotOnOwnerWake(foreign, e), "foreign cleared");
    try {
      t.clearSlotOnOwnerWake(null, e);
      check("clear.null-slot", false, "no throw");
    } catch (NullPointerException ex) {
      check("clear.null-slot", true, "");
    }
    try {
      t.clearSlotOnOwnerWake(s, null);
      check("clear.null-token", false, "no throw");
    } catch (NullPointerException ex) {
      check("clear.null-token", true, "");
    }
    // Settle, then token-mismatched clear still refuses.
    check("clear.settle", t.tryArbitrate(s, e), "lost");
    check("clear.mismatch-after-settle", !t.clearSlotOnOwnerWake(s, other), "cleared on mismatch");
    check("clear.kept-after-mismatch", t.slot() == s, "slot lost");
    // Exact owner clear wins once, then refuses (already cleared).
    check("clear.win", t.clearSlotOnOwnerWake(s, e), "refused");
    check("clear.cleared", t.slot() == null, "slot kept");
    check("clear.second", !t.clearSlotOnOwnerWake(s, e), "second clear won");
  }

  private static void raceGroup() throws InterruptedException {
    // Actual contention: N threads race tryArbitrate on one slot; exactly one wins.
    BoundTask t = attached();
    t.offer();
    Fiber f = t.boundFiber();
    WaitEdge e = edge(f, new Object(), WaitEdge.Kind.FD_READ);
    BoundTask.Slot s = slot(BoundTask.OwnerKind.BOUND, e, null);
    t.installSlot(s);
    int threads = 8;
    java.util.concurrent.atomic.AtomicInteger wins = new java.util.concurrent.atomic.AtomicInteger(0);
    java.util.concurrent.CountDownLatch ready = new java.util.concurrent.CountDownLatch(threads);
    java.util.concurrent.CountDownLatch go = new java.util.concurrent.CountDownLatch(1);
    Thread[] ts = new Thread[threads];
    for (int i = 0; i < threads; i++) {
      ts[i] = new Thread(
          () -> {
            ready.countDown();
            try {
              go.await();
            } catch (InterruptedException ex) {
              Thread.currentThread().interrupt();
              return;
            }
            if (t.tryArbitrate(s, e)) {
              wins.incrementAndGet();
            }
          },
          "boundtask-race-" + i);
      ts[i].setDaemon(true);
      ts[i].start();
    }
    ready.await();
    go.countDown();
    for (Thread th : ts) {
      th.join(5000L);
    }
    boolean joined = true;
    for (Thread th : ts) {
      joined &= !th.isAlive();
    }
    check("race.joined", joined, "thread stuck");
    check("race.exactly-once", wins.get() == 1, "wins=" + wins.get());
    check("race.settled", BoundTask.isSettled(s), "not settled");

    // Contended clear: N threads race clearSlotOnOwnerWake after settlement;
    // exactly one clears. Unsettled concurrent clear wins zero.
    BoundTask u = attached();
    u.offer();
    Fiber uf = u.boundFiber();
    WaitEdge ue = edge(uf, new Object(), WaitEdge.Kind.FD_READ);
    BoundTask.Slot us = slot(BoundTask.OwnerKind.BOUND, ue, null);
    u.installSlot(us);
    java.util.concurrent.atomic.AtomicInteger earlyWins = new java.util.concurrent.atomic.AtomicInteger(0);
    Thread[] early = new Thread[4];
    for (int i = 0; i < early.length; i++) {
      early[i] = new Thread(
          () -> {
            if (u.clearSlotOnOwnerWake(us, ue)) {
              earlyWins.incrementAndGet();
            }
          },
          "boundtask-earlyclear-" + i);
      early[i].setDaemon(true);
      early[i].start();
    }
    for (Thread th : early) {
      th.join(5000L);
    }
    check("race.early-clear-zero", earlyWins.get() == 0 && u.slot() == us, "wins=" + earlyWins.get());
    check("race.settle-for-clear", u.tryArbitrate(us, ue), "lost");
    java.util.concurrent.atomic.AtomicInteger clearWins = new java.util.concurrent.atomic.AtomicInteger(0);
    Thread[] late = new Thread[4];
    for (int i = 0; i < late.length; i++) {
      late[i] = new Thread(
          () -> {
            if (u.clearSlotOnOwnerWake(us, ue)) {
              clearWins.incrementAndGet();
            }
          },
          "boundtask-lateclear-" + i);
      late[i].setDaemon(true);
      late[i].start();
    }
    for (Thread th : late) {
      th.join(5000L);
    }
    check("race.clear-once", clearWins.get() == 1 && u.slot() == null, "wins=" + clearWins.get());

    // Capability churn vs arbitration: revoke+ACK on a sibling task while this
    // task arbitrates — the slot is independent, so arbitration still wins.
    BoundTask v = attached();
    long vg = v.offer();
    Fiber vf = v.boundFiber();
    WaitEdge ve = edge(vf, new Object(), WaitEdge.Kind.FD_READ);
    BoundTask.Slot vs = slot(BoundTask.OwnerKind.BOUND, ve, null);
    v.installSlot(vs);
    v.bind(vg, new Thread("helper"));
    Thread churn = new Thread(
        () -> {
          v.revokeOnNativeReturn();
          v.ack(vg);
          v.offer();
        },
        "boundtask-churn");
    churn.setDaemon(true);
    churn.start();
    // Arbitrate concurrently with churn; independence means exactly this wins.
    boolean won = false;
    for (int i = 0; i < 100 && !won; i++) {
      won |= v.tryArbitrate(vs, ve);
      Thread.yield();
    }
    churn.join(5000L);
    check("race.churn-joined", !churn.isAlive(), "churn stuck");
    check("race.churn-win", won && BoundTask.isSettled(vs), "lost under churn");
    check("race.churn-slot-kept", v.slot() == vs, "slot cleared by churn");
  }

  private static void raceNegativeGroup() throws InterruptedException {
    // Contended negatives: one winner thread (exact slot+token) races wrong-
    // token and foreign-slot threads; exactly one wins, every mismatch loses,
    // and no loss settles.
    BoundTask t = attached();
    t.offer();
    Fiber f = t.boundFiber();
    WaitEdge e = edge(f, new Object(), WaitEdge.Kind.FD_READ);
    TestRequest r = request(BoundTask.OwnerKind.BOUND, f, e, null);
    BoundTask.Slot s = new BoundTask.Slot(r);
    t.installSlot(s);
    WaitEdge[] wrong = new WaitEdge[4];
    for (int i = 0; i < wrong.length; i++) {
      wrong[i] = edge(f, new Object(), WaitEdge.Kind.FD_READ);
    }
    TestRequest impostor = request(BoundTask.OwnerKind.BOUND, f, e, null);
    BoundTask.Slot foreign = new BoundTask.Slot(impostor);
    int threads = 1 + wrong.length + 3;
    java.util.concurrent.atomic.AtomicInteger wins = new java.util.concurrent.atomic.AtomicInteger(0);
    java.util.concurrent.atomic.AtomicInteger losses = new java.util.concurrent.atomic.AtomicInteger(0);
    java.util.concurrent.CountDownLatch ready = new java.util.concurrent.CountDownLatch(threads);
    java.util.concurrent.CountDownLatch go = new java.util.concurrent.CountDownLatch(1);
    Thread[] ts = new Thread[threads];
    ts[0] = new Thread(
        () -> {
          ready.countDown();
          try {
            go.await();
          } catch (InterruptedException ex) {
            Thread.currentThread().interrupt();
            return;
          }
          // The winner retries: exactly one of its attempts wins.
          for (int i = 0; i < 100; i++) {
            if (t.tryArbitrate(s, e)) {
              wins.incrementAndGet();
            }
            Thread.yield();
          }
        },
        "boundtask-neg-winner");
    for (int i = 0; i < wrong.length; i++) {
      final WaitEdge w = wrong[i];
      ts[1 + i] = new Thread(
          () -> {
            ready.countDown();
            try {
              go.await();
            } catch (InterruptedException ex) {
              Thread.currentThread().interrupt();
              return;
            }
            for (int k = 0; k < 50; k++) {
              if (!t.tryArbitrate(s, w)) {
                losses.incrementAndGet();
              } else {
                wins.incrementAndGet();
              }
            }
          },
          "boundtask-neg-token-" + i);
    }
    for (int i = 0; i < 3; i++) {
      ts[1 + wrong.length + i] = new Thread(
          () -> {
            ready.countDown();
            try {
              go.await();
            } catch (InterruptedException ex) {
              Thread.currentThread().interrupt();
              return;
            }
            for (int k = 0; k < 50; k++) {
              if (!t.tryArbitrate(foreign, e)) {
                losses.incrementAndGet();
              } else {
                wins.incrementAndGet();
              }
            }
          },
          "boundtask-neg-slot-" + i);
    }
    for (Thread th : ts) {
      th.setDaemon(true);
      th.start();
    }
    ready.await();
    go.countDown();
    for (Thread th : ts) {
      th.join(5000L);
    }
    boolean joined = true;
    for (Thread th : ts) {
      joined &= !th.isAlive();
    }
    check("nebrace.joined", joined, "thread stuck");
    check("nebrace.exactly-once", wins.get() == 1, "wins=" + wins.get());
    check(
        "nebrace.all-mismatch-lost",
        losses.get() == wrong.length * 50 + 3 * 50,
        "losses=" + losses.get());
    check("nebrace.settled", r.settled() && BoundTask.isSettled(s), "not settled");
    check("nebrace.impostor-clean", !impostor.settled(), "impostor settled");
  }

  public static void main(String[] argv) throws InterruptedException {
    attachGroup();
    transferGroup();
    offerNegativeGroup();
    bindNegativeGroup();
    ackNegativeGroup();
    revokeGroup();
    carrierNullGroup();
    slotGroup();
    slotCtorGroup();
    poolDeathGroup();
    arbitrationGroup();
    seamGroup();
    mismatchGroup();
    orderGroup();
    settledReuseGroup();
    twoSlotRaceGroup();
    leaseReleaseGroup();
    spanAdoptionGroup();
    postAckGroup();
    staleSlotGroup();
    clearSlotGroup();
    raceGroup();
    raceNegativeGroup();
    laneGroup();
    boundVerdictGroup();
    helperVerdictGroup();
    searchGroup();
    sessionGroup();
    handbackGroup();
    outcomeGroup();
    budgetGroup();
    snapshotBoundGroup();
    System.out.println("total=" + total + " failed=" + failed);
    if (failed != 0) {
      System.exit(1);
    }
  }
}
