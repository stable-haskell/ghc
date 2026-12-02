// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.util.ArrayList;
import java.util.List;

/**
 * Lane {@code rts-throwto-blocker} audit: deep check over the five owned
 * files ({@link MessageThrowTo}, {@link ThrowToBlocker}, {@link
 * ThrowToWaitIndex}, {@link HsException}, {@link HaskellRuntimeException})
 * against INV-RTS-002 (throwTo wait-index lookup/removal, synchronous vs
 * async propagation, null-safety), INV-RTS-004 (RtsLock/JMM fences), and
 * INV-QUAL-006 (no per-workload or per-symbol branches).
 *
 * <p>Covers: the fail-closed {@code HaskellRuntimeException} tag/message
 * contract (regression: null/empty tags and null messages were silently
 * accepted); the {@code ThrowToBlocker} exactly-one-edge cancel protocol
 * (revoke wins once, stale revokes lose, newer registrations survive);
 * the {@link ThrowToWaitIndex} fast-slot and map paths (link/unlink
 * idempotence, re-park supersede, death drain); the {@link MessageThrowTo}
 * and {@link HsException} null-safety contracts; and the tolerated
 * null-request {@code ThrowToBlocker} shape {@link ThreadOpsCheck} relies on.
 *
 * <p>Locking and reachability discipline:
 * See Note [ThrowTo wait-index protocol] in {@link ThrowToWaitIndex}.
 *
 * <p>Run: {@code java -cp <classes> ghcjvm.rts.ThrowToBlockerAuditCheck}.
 */
public final class ThrowToBlockerAuditCheck {
  private ThrowToBlockerAuditCheck() {}

  private static final List<String> FAILURES = new ArrayList<>();
  private static int checks;

  private static void check(String name, boolean ok, String detail) {
    checks++;
    System.out.println((ok ? "ok " : "FAIL ") + name + (ok ? "" : ": " + detail));
    if (!ok) {
      FAILURES.add(name);
    }
  }

  private static void expectThrow(String name, Class<? extends Throwable> want, Runnable body) {
    try {
      body.run();
    } catch (Throwable t) {
      check(name, want.isInstance(t), "threw " + t.getClass().getName());
      return;
    }
    check(name, false, "no throw");
  }

  private static HsException userEx(String payload) {
    return new HsException(HsException.USER, payload);
  }

  private static Scheduler boundScheduler() {
    Scheduler s = new Scheduler(1);
    s.bindCarrier(0);
    synchronized (RtsLock.LOCK) {
      s.caps.get(0).runq.clear();
    }
    return s;
  }

  /**
   * Regression: the structured failure must fail closed on a null tag
   * instead of publishing {@code hsTag() == null} with a {@code "tag=null"}
   * message. Failed before the fix (no throw); passes after.
   */
  private static void nullTagRefused() {
    expectThrow(
        "reg.haskell-runtime-null-tag-refused",
        NullPointerException.class,
        () -> new HaskellRuntimeException(null, "payload"));
  }

  /**
   * Regression: the structured failure must fail closed on an empty tag,
   * mirroring the {@link HsException} tag contract. Failed before the fix
   * (no throw); passes after.
   */
  private static void emptyTagRefused() {
    expectThrow(
        "reg.haskell-runtime-empty-tag-refused",
        IllegalArgumentException.class,
        () -> new HaskellRuntimeException("", "payload"));
  }

  /**
   * Regression: the unstructured trampoline failure carries its fault
   * string as both message and payload, so a null message must fail
   * closed. Failed before the fix (no throw); passes after.
   */
  private static void nullMessageRefused() {
    expectThrow(
        "reg.haskell-runtime-null-message-refused",
        NullPointerException.class,
        () -> new HaskellRuntimeException((String) null));
  }

  /**
   * (+): the structured failure preserves its Haskell tag and payload,
   * and the host message names the tag for diagnosis.
   */
  private static void structuredCarriesTag() {
    HaskellRuntimeException hre = new HaskellRuntimeException(HsException.USER, "boom");
    check(
        "pos.haskell-runtime-structured-carries-tag",
        HsException.USER.equals(hre.hsTag())
            && "boom".equals(hre.hsPayload())
            && hre.getMessage() != null
            && hre.getMessage().contains(HsException.USER),
        "tag=" + hre.hsTag() + " payload=" + hre.hsPayload() + " msg=" + hre.getMessage());
  }

  /**
   * (+): the unstructured failure keeps its sentinel tag and echoes the
   * fault string as the payload.
   */
  private static void unstructuredShape() {
    HaskellRuntimeException hre = new HaskellRuntimeException("Haskell fiber fault: x");
    check(
        "pos.haskell-runtime-unstructured-shape",
        "HaskellRuntimeException".equals(hre.hsTag())
            && "Haskell fiber fault: x".equals(hre.hsPayload()),
        "tag=" + hre.hsTag() + " payload=" + hre.hsPayload());
  }

  /**
   * (+): the delivery request carries target, sender, exception, and the
   * mask-awareness bit end to end (INV-RTS-002 sync/async shape).
   */
  private static void messageShape() {
    Scheduler s = boundScheduler();
    try {
      Fiber target = s.newFiber(0);
      Fiber sender = s.newFiber(0);
      HsException ex = userEx("x");
      MessageThrowTo aware = new MessageThrowTo(target, sender, ex, true);
      MessageThrowTo bypass = new MessageThrowTo(target, sender, ex, false);
      check(
          "pos.message-throwto-shape",
          aware.target() == target
              && aware.sender() == sender
              && aware.exception() == ex
              && aware.maskAware()
              && !bypass.maskAware()
              && bypass.target() == target,
          "maskAware=" + aware.maskAware() + "/" + bypass.maskAware());
    } finally {
      s.unbindCarrier(0);
      s.shutdown();
    }
  }

  /**
   * (+): the blocker exposes its registration and declares the sender
   * wait interruptible (INV-RTS-002: every throwTo sender wait is
   * interruptible).
   */
  private static void blockerShape() {
    Scheduler s = boundScheduler();
    try {
      Fiber target = s.newFiber(0);
      Fiber sender = s.newFiber(0);
      HsException ex = userEx("x");
      AsyncReq req = new AsyncReq(0L, ex, "audit", sender);
      MessageThrowTo msg = new MessageThrowTo(target, sender, ex, true);
      ThrowToBlocker b = new ThrowToBlocker(s, msg, req, false);
      check(
          "pos.blocker-shape",
          b.target() == target
              && b.message() == msg
              && b.request() == req
              && b.owner() == s
              && b.interruptibility() == Interruptibility.INTERRUPTIBLE,
          "interruptibility=" + b.interruptibility());
    } finally {
      s.unbindCarrier(0);
      s.shutdown();
    }
  }

  /**
   * (+): the Haskell-side carrier round-trips its tag/payload, and the
   * shared retry control carrier matches on the tag with a null payload.
   */
  private static void hsExceptionContract() {
    HsException ex = userEx("v");
    check(
        "pos.hs-exception-tag-contract",
        HsException.USER.equals(ex.tag())
            && "v".equals(ex.payload())
            && HsException.STM_RETRY_SHARED.tag().equals(HsException.STM_RETRY)
            && HsException.STM_RETRY_SHARED.payload() == null,
        "tag=" + ex.tag());
  }

  /** (+): the first edge parks in the allocation-free fast slot. */
  private static void fastSlotLinkUnlink() {
    Scheduler s = boundScheduler();
    try {
      Fiber target = s.newFiber(0);
      Fiber sender = s.newFiber(0);
      Object edge = new Object();
      ThrowToWaitIndex idx = s.throwToWaitIndex;
      idx.link(target, sender, edge);
      boolean linked = idx.size() == 1 && idx.hasWaiters(target) && idx.hasSender(sender);
      idx.link(target, sender, edge);
      boolean idempotent = idx.size() == 1;
      idx.unlink(target, sender, edge);
      boolean unlinked = idx.isEmpty() && !idx.hasWaiters(target) && !idx.hasSender(sender);
      idx.unlink(target, sender, edge);
      check(
          "pos.wait-index-fast-slot",
          linked && idempotent && unlinked && idx.isEmpty(),
          "size=" + idx.size());
    } finally {
      s.unbindCarrier(0);
      s.shutdown();
    }
  }

  /** (+): a second concurrent sender falls through to the exact map path. */
  private static void mapPathTwoSenders() {
    Scheduler s = boundScheduler();
    try {
      Fiber target = s.newFiber(0);
      Fiber first = s.newFiber(0);
      Fiber second = s.newFiber(0);
      Object edgeA = new Object();
      Object edgeB = new Object();
      ThrowToWaitIndex idx = s.throwToWaitIndex;
      idx.link(target, first, edgeA);
      idx.link(target, second, edgeB);
      boolean two = idx.size() == 2 && idx.hasWaiters(target);
      java.util.List<Fiber> drained;
      synchronized (RtsLock.LOCK) {
        drained = idx.removeAll(target);
      }
      boolean both =
          drained != null
              && drained.size() == 2
              && drained.contains(first)
              && drained.contains(second);
      check(
          "pos.wait-index-map-path-two-senders",
          two && both && idx.isEmpty(),
          "size=" + idx.size() + " drained=" + drained);
    } finally {
      s.unbindCarrier(0);
      s.shutdown();
    }
  }

  /** (+): re-parking the same sender supersedes the stale edge (at most one). */
  private static void reparkSupersedes() {
    Scheduler s = boundScheduler();
    try {
      Fiber target = s.newFiber(0);
      Fiber sender = s.newFiber(0);
      Object oldEdge = new Object();
      Object newEdge = new Object();
      ThrowToWaitIndex idx = s.throwToWaitIndex;
      idx.link(target, sender, oldEdge);
      idx.link(target, sender, newEdge);
      boolean one = idx.size() == 1 && idx.hasSender(sender);
      idx.unlink(target, sender, newEdge);
      boolean drained = idx.isEmpty();
      idx.unlink(target, sender, oldEdge);
      check(
          "pos.wait-index-repark-supersedes",
          one && drained && idx.isEmpty(),
          "size=" + idx.size());
    } finally {
      s.unbindCarrier(0);
      s.shutdown();
    }
  }

  /** (+): the sender kill CAS wins exactly once while blocked. */
  private static void cancelRevokeWins() {
    Scheduler s = boundScheduler();
    try {
      Fiber target = s.newFiber(0);
      Fiber sender = s.newFiber(0);
      HsException ex = userEx("x");
      AsyncReq req = new AsyncReq(0L, ex, "audit", sender);
      ThrowToBlocker b =
          new ThrowToBlocker(s, new MessageThrowTo(target, sender, ex, true), req, false);
      ThrowToBlocker.arrangePark(sender, b);
      Object token = sender.waitToken;
      CancelResult first = b.cancel(sender, token);
      boolean removed =
          first == CancelResult.REMOVED
              && s.throwToWaitIndex.isEmpty()
              && sender.blockedOn == b;
      CancelResult second = b.cancel(sender, token);
      // The revoke winner ends the wait here; settle the harness park.
      synchronized (RtsLock.LOCK) {
        if (sender.blockedOn == b) {
          sender.blockedOn = null;
        }
        if (sender.lastThrowToWaitIndex != null) {
          sender.lastThrowToWaitIndex.removeSender(sender);
          sender.lastThrowToWaitIndex = null;
        }
      }
      sender.waitToken = null;
      check(
          "pos.blocker-cancel-revoke-wins",
          removed && second == CancelResult.LOST,
          "first=" + first + " second=" + second);
    } finally {
      s.unbindCarrier(0);
      s.shutdown();
    }
  }

  /** (+): a stale revoke after a re-park loses and keeps the newer wait. */
  private static void staleRevokeLosesNewerKept() {
    Scheduler s = boundScheduler();
    try {
      Fiber target = s.newFiber(0);
      Fiber sender = s.newFiber(0);
      HsException first = userEx("one");
      AsyncReq req1 = new AsyncReq(0L, first, "audit", sender);
      ThrowToBlocker oldBlocker =
          new ThrowToBlocker(s, new MessageThrowTo(target, sender, first, true), req1, false);
      ThrowToBlocker.arrangePark(sender, oldBlocker);
      Object oldToken = sender.waitToken;
      check(
          "pos.blocker-cancel-second-lost",
          oldBlocker.cancel(sender, oldToken) == CancelResult.REMOVED
              && oldBlocker.cancel(sender, oldToken) == CancelResult.LOST,
          "double-cancel must be REMOVED then LOST");
      HsException second = userEx("two");
      AsyncReq req2 = new AsyncReq(1L, second, "audit", sender);
      ThrowToBlocker newBlocker =
          new ThrowToBlocker(s, new MessageThrowTo(target, sender, second, true), req2, false);
      ThrowToBlocker.arrangePark(sender, newBlocker);
      Object newToken = sender.waitToken;
      CancelResult stale = oldBlocker.cancel(sender, oldToken);
      boolean kept =
          stale == CancelResult.LOST
              && s.throwToWaitIndex.size() == 1
              && s.throwToWaitIndex.hasWaiters(target)
              && sender.blockedOn == newBlocker;
      CancelResult cleanup = newBlocker.cancel(sender, newToken);
      synchronized (RtsLock.LOCK) {
        if (sender.blockedOn == newBlocker) {
          sender.blockedOn = null;
        }
        if (sender.lastThrowToWaitIndex != null) {
          sender.lastThrowToWaitIndex.removeSender(sender);
          sender.lastThrowToWaitIndex = null;
        }
      }
      sender.waitToken = null;
      check(
          "pos.blocker-cancel-stale-lost-newer-kept",
          kept && cleanup == CancelResult.REMOVED && s.throwToWaitIndex.isEmpty(),
          "stale=" + stale + " cleanup=" + cleanup + " size=" + s.throwToWaitIndex.size());
    } finally {
      s.unbindCarrier(0);
      s.shutdown();
    }
  }

  /** (+): releasing the sender unparks it and drops its wait edge. */
  private static void senderReleaseUnparks() {
    Scheduler s = boundScheduler();
    try {
      Fiber target = s.newFiber(0);
      Fiber sender = s.newFiber(0);
      HsException ex = userEx("x");
      AsyncReq req = new AsyncReq(0L, ex, "audit", sender);
      ThrowToBlocker b =
          new ThrowToBlocker(s, new MessageThrowTo(target, sender, ex, true), req, false);
      ThrowToBlocker.arrangePark(sender, b);
      s.releaseThrowToSender(sender, target, "test");
      check(
          "pos.sender-release-unparks",
          s.throwToWaitIndex.isEmpty()
              && sender.blockedOn == null
              && sender.state != FiberState.BLOCKED,
          "blockedOn=" + sender.blockedOn + " state=" + sender.state);
    } finally {
      s.unbindCarrier(0);
      s.shutdown();
    }
  }

  /** (+): the death drain drops the wait edge and clears the index pointer. */
  private static void deathDrainDropsEdge() {
    Scheduler s = boundScheduler();
    try {
      Fiber target = s.newFiber(0);
      Fiber sender = s.newFiber(0);
      HsException ex = userEx("x");
      AsyncReq req = new AsyncReq(0L, ex, "audit", sender);
      ThrowToBlocker b =
          new ThrowToBlocker(s, new MessageThrowTo(target, sender, ex, true), req, false);
      ThrowToBlocker.arrangePark(sender, b);
      synchronized (RtsLock.LOCK) {
        target.state = FiberState.DONE;
      }
      s.ackThrowers(target, "dead");
      check(
          "pos.death-drain-drops-edge",
          s.throwToWaitIndex.isEmpty() && sender.lastThrowToWaitIndex == null,
          "size=" + s.throwToWaitIndex.size() + " last=" + sender.lastThrowToWaitIndex);
    } finally {
      s.unbindCarrier(0);
      s.shutdown();
    }
  }

  /**
   * (+): a null {@link AsyncReq} is a tolerated shape (the resource-only
   * probe in {@link ThreadOpsCheck} relies on it): construction and cancel
   * stay total, and cancel loses without touching the index.
   */
  private static void nullRequestTolerated() {
    Scheduler s = boundScheduler();
    try {
      Fiber target = s.newFiber(0);
      Fiber sender = s.newFiber(0);
      HsException ex = userEx("x");
      ThrowToBlocker b =
          new ThrowToBlocker(s, new MessageThrowTo(target, sender, ex, true), null, false);
      CancelResult result = b.cancel(sender, null);
      check(
          "pos.blocker-null-request-tolerated",
          b.request() == null && result == CancelResult.LOST && s.throwToWaitIndex.isEmpty(),
          "result=" + result);
    } finally {
      s.unbindCarrier(0);
      s.shutdown();
    }
  }

  /** (-): delivery requests fail closed on every null component. */
  private static void messageNullRefused() {
    Scheduler s = boundScheduler();
    try {
      Fiber target = s.newFiber(0);
      Fiber sender = s.newFiber(0);
      HsException ex = userEx("x");
      expectThrow(
          "neg.message-throwto-null-target",
          NullPointerException.class,
          () -> new MessageThrowTo(null, sender, ex, true));
      expectThrow(
          "neg.message-throwto-null-sender",
          NullPointerException.class,
          () -> new MessageThrowTo(target, null, ex, true));
      expectThrow(
          "neg.message-throwto-null-exception",
          NullPointerException.class,
          () -> new MessageThrowTo(target, sender, null, true));
    } finally {
      s.unbindCarrier(0);
      s.shutdown();
    }
  }

  /** (-): blockers fail closed without an owning scheduler or message. */
  private static void blockerNullRefused() {
    Scheduler s = boundScheduler();
    try {
      Fiber target = s.newFiber(0);
      Fiber sender = s.newFiber(0);
      HsException ex = userEx("x");
      MessageThrowTo msg = new MessageThrowTo(target, sender, ex, true);
      expectThrow(
          "neg.blocker-null-scheduler",
          NullPointerException.class,
          () -> new ThrowToBlocker(null, msg, null, false));
      expectThrow(
          "neg.blocker-null-message",
          NullPointerException.class,
          () -> new ThrowToBlocker(s, null, null, false));
    } finally {
      s.unbindCarrier(0);
      s.shutdown();
    }
  }

  /** (-): index links fail closed on nulls; unlinks stay silent no-ops. */
  private static void indexNullLegs() {
    Scheduler s = boundScheduler();
    try {
      Fiber target = s.newFiber(0);
      Fiber sender = s.newFiber(0);
      Object edge = new Object();
      ThrowToWaitIndex idx = s.throwToWaitIndex;
      expectThrow(
          "neg.wait-index-link-null",
          NullPointerException.class,
          () -> idx.link(null, sender, edge));
      expectThrow(
          "neg.wait-index-link-null-sender",
          NullPointerException.class,
          () -> idx.link(target, null, edge));
      expectThrow(
          "neg.wait-index-link-null-blocker",
          NullPointerException.class,
          () -> idx.link(target, sender, null));
      int before = idx.size();
      idx.unlink(null, sender, edge);
      idx.unlink(target, null, edge);
      idx.unlink(target, sender, null);
      idx.unlink(null, null);
      check(
          "neg.wait-index-unlink-null-silent",
          idx.size() == before && idx.isEmpty(),
          "size=" + idx.size());
    } finally {
      s.unbindCarrier(0);
      s.shutdown();
    }
  }

  /**
   * (-): resolving the blocker from live park state without a live park
   * fails closed instead of indexing a phantom edge (INV-HEAP-002).
   */
  private static void linkWithoutParkRefused() {
    Scheduler s = boundScheduler();
    try {
      Fiber target = s.newFiber(0);
      Fiber sender = s.newFiber(0);
      expectThrow(
          "neg.wait-index-link-without-park",
          IllegalStateException.class,
          () -> s.throwToWaitIndex.link(target, sender));
    } finally {
      s.unbindCarrier(0);
      s.shutdown();
    }
  }

  /** (-): the Haskell-side tag contract refuses null and empty tags. */
  private static void hsExceptionTagRefused() {
    expectThrow(
        "neg.hs-exception-null-tag",
        IllegalArgumentException.class,
        () -> new HsException(null, "x"));
    expectThrow(
        "neg.hs-exception-empty-tag",
        IllegalArgumentException.class,
        () -> new HsException("", "x"));
  }

  public static void main(String[] args) {
    nullTagRefused();
    emptyTagRefused();
    nullMessageRefused();
    structuredCarriesTag();
    unstructuredShape();
    messageShape();
    blockerShape();
    hsExceptionContract();
    fastSlotLinkUnlink();
    mapPathTwoSenders();
    reparkSupersedes();
    cancelRevokeWins();
    staleRevokeLosesNewerKept();
    senderReleaseUnparks();
    deathDrainDropsEdge();
    nullRequestTolerated();
    messageNullRefused();
    blockerNullRefused();
    indexNullLegs();
    linkWithoutParkRefused();
    hsExceptionTagRefused();
    System.out.println("throwto-blocker-audit-cases " + checks);
    System.out.println("throwto-blocker-audit " + checks + " checks failures " + FAILURES.size());
    if (!FAILURES.isEmpty()) {
      System.out.println("failed: " + FAILURES);
      System.exit(1);
    }
  }
}
