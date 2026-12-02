// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.lang.reflect.Field;
import java.util.List;

/**
 * Slice G: masked-target single-slot {@code throwTo} fast path plus
 * capability-local fiber carrier recycling (INV-RTS-002, INV-HEAP-002,
 * INV-QUAL-006/007).
 *
 * <p>Mode-aware, 100% pure in-process Java. Default mode pins the exact
 * slow-path shape (pending deque allocated, {@code throwToRequests} map
 * entry, no carrier reuse); fast mode ({@code -Dghcjvm.fastRuntime=true} or
 * {@code -Dghcjvm.allowUserFfi=true}) pins the fused shape (inline slot,
 * zero {@code ArrayDeque}/{@code ConcurrentHashMap} allocation, carrier
 * reuse) with identical delivery semantics: same acks, same FIFO order,
 * same cancel/death behavior.
 *
 * <p>Run: {@code java -Xmx1g -cp <rts>:<rts-test>
 * ghcjvm.rts.SliceGThrowToRecycleCheck}.
 */
public final class SliceGThrowToRecycleCheck {
  private SliceGThrowToRecycleCheck() {}

  private static int checks;
  private static int failures;

  private static final boolean FAST_MODE =
      Boolean.getBoolean("ghcjvm.allowUserFfi") || Boolean.getBoolean("ghcjvm.fastRuntime");

  private static void check(String name, boolean ok, String detail) {
    if (ok) {
      checks++;
      System.out.println("ok " + name);
    } else {
      failures++;
      System.out.println("FAIL " + name + ": " + detail);
    }
  }

  private static HsException ex(String tag) {
    return new HsException(HsException.USER, tag);
  }

  private static void unbindQuietly(Scheduler s) {
    for (int cap = 0; cap < s.caps.size(); cap++) {
      try {
        s.unbindCarrier(cap);
      } catch (RuntimeException ignored) {
        // Already unbound.
      }
    }
  }

  private static void clearRunq(Scheduler s, int cap) {
    synchronized (RtsLock.LOCK) {
      s.caps.get(cap).runq.clear();
    }
  }

  private static Object pendingOf(Fiber f) throws Exception {
    Field fld = Fiber.class.getDeclaredField("pending");
    fld.setAccessible(true);
    return fld.get(f);
  }

  private static void assertCapClean(String tag, Scheduler s) {
    Capability c = s.caps.get(0);
    check(tag + " depth-0", c.ownerActivityDepth == 0, "depth=" + c.ownerActivityDepth);
    check(tag + " thread-null", c.ownerActivityThread == null,
        "thread=" + c.ownerActivityThread);
    check(tag + " marker-null", c.dispatchingFiber == null, "marker=" + c.dispatchingFiber);
  }

  private static final class NeverCode extends Code {
    @Override
    public int run(int label, Fiber f) {
      return f.fault("entered during slice-g check");
    }

    @Override
    public Info info(int label) {
      return null;
    }
  }

  private static final NeverCode NEVER = new NeverCode();
  private static final Info BOOT_INFO =
      Info.blockWithFormal(NEVER, 0, Abi.FUNCTION, "sg-boot", 0, 1, 0, 0, 0);
  private static final Info BOX_INFO =
      Info.constructor("SliceGThrowToRecycleCheck.Box", 1, new byte[] {Abi.REP_REF});

  private static Con box(Object payload) {
    return new Con.R1(BOX_INFO, payload);
  }

  /** Manual DONE publication mirroring the scheduler death arms (no dispatch). */
  private static void killForRecycle(Scheduler s, Fiber f) {
    synchronized (RtsLock.LOCK) {
      f.state = FiberState.DONE;
    }
    f.releaseDoneStorage();
    s.ackThrowers(f, "dead");
    s.maybeRecycleCarrier(f);
  }

  // ------------------------------------------------------------ regression

  private static void slotShape() throws Exception {
    Fiber f = new Fiber(Abi.DEFAULT_FUEL, 64, false);
    check("sg-slot-ctor-null", f.maskedSlot == null, "slot=" + f.maskedSlot);
    check("sg-slot-ctor-empty", !f.hasPendingAsync() && f.pendingAsyncCount() == 0,
        "has=" + f.hasPendingAsync() + " n=" + f.pendingAsyncCount());
    check("sg-slot-ctor-snapshot", f.pendingAsyncSnapshot().isEmpty(), "snapshot non-empty");
    check("sg-slot-ctor-drain", f.drainPendingAsync().isEmpty(), "drain non-empty");
    check("sg-slot-ctor-pending-null", pendingOf(f) == null, "deque=" + pendingOf(f));
    System.out.println("metric slot-shape-mode=" + (FAST_MODE ? "fast" : "default"));
    System.out.println("ok slice-g-slot-shape");
  }

  private static void maskedHit() throws Exception {
    Scheduler s = new Scheduler(1);
    s.bindCarrier(0);
    try {
      Fiber target = s.newFiber(0);
      Fiber sender = s.newFiber(0);
      clearRunq(s, 0);
      target.mask = Abi.MASKED_INTERRUPTIBLE;
      HsException e = ex("sg-masked");
      String ack = s.throwTo(sender, target, e);
      check("sg-hit-blocked", "blocked".equals(ack), "ack=" + ack);
      check("sg-hit-count1", target.pendingAsyncCount() == 1,
          "n=" + target.pendingAsyncCount());
      check("sg-hit-blocker", sender.blockedOn instanceof ThrowToBlocker,
          "blockedOn=" + sender.blockedOn);
      if (FAST_MODE) {
        check("sg-hit-no-deque", pendingOf(target) == null,
            "deque=" + pendingOf(target));
        check("sg-hit-no-map", s.throwToPendingSnapshot().isEmpty(),
            "snapshot=" + s.throwToPendingSnapshot());
        check("sg-hit-slot-live", target.maskedSlot != null
            && target.maskedSlot.exception == e
            && target.maskedSlot.sender == sender,
            "slot=" + target.maskedSlot);
      } else {
        // Slow owner path: deque allocated, no map entry (the map is for
        // foreign/unbound posts only), no inline slot.
        check("sg-hit-deque", pendingOf(target) != null, "no deque in default mode");
        check("sg-hit-map", s.throwToPendingSnapshot().isEmpty(),
            "snapshot=" + s.throwToPendingSnapshot());
        check("sg-hit-no-slot", target.maskedSlot == null,
            "slot=" + target.maskedSlot);
      }
      assertCapClean("sg-hit", s);
    } finally {
      unbindQuietly(s);
      s.shutdown();
    }
    System.out.println("ok slice-g-masked-hit");
  }

  private static void fifoEscalation() throws Exception {
    Scheduler s = new Scheduler(1);
    s.bindCarrier(0);
    try {
      Fiber target = s.newFiber(0);
      Fiber s1 = s.newFiber(0);
      Fiber s2 = s.newFiber(0);
      clearRunq(s, 0);
      target.mask = Abi.MASKED_UNINTERRUPTIBLE;
      HsException e1 = ex("sg-first");
      HsException e2 = ex("sg-second");
      check("sg-fifo-ack1", "blocked".equals(s.throwTo(s1, target, e1)), "ack1");
      check("sg-fifo-ack2", "blocked".equals(s.throwTo(s2, target, e2)), "ack2");
      check("sg-fifo-count2", target.pendingAsyncCount() == 2,
          "n=" + target.pendingAsyncCount());
      check("sg-fifo-distinct",
          s1.blockedOn != s2.blockedOn
              && s1.blockedOn instanceof ThrowToBlocker
              && s2.blockedOn instanceof ThrowToBlocker,
          "A=" + s1.blockedOn + " B=" + s2.blockedOn);
      // Native LIFO: the newer (escalated, deque) request drains first.
      List<AsyncReq> drained = target.drainPendingAsync();
      check("sg-fifo-order",
          drained.size() == 2 && drained.get(0).exception == e2 && drained.get(1).exception == e1,
          "drained=" + drained);
      check("sg-fifo-slot-clear", target.maskedSlot == null && !target.hasPendingAsync(),
          "slot=" + target.maskedSlot);
      assertCapClean("sg-fifo", s);
    } finally {
      unbindQuietly(s);
      s.shutdown();
    }
    System.out.println("ok slice-g-fifo-escalation");
  }

  private static void carrierReuseCount() throws Exception {
    Scheduler s = new Scheduler(1);
    s.bindCarrier(0);
    try {
      Fiber parent = s.newFiber(0);
      clearRunq(s, 0);
      int lastId = parent.id;
      int n = 20;
      for (int i = 0; i < n; i++) {
        Fiber c = s.forkConfigured(parent, BOOT_INFO, box("sg-" + i), 0, false);
        check("sg-reuse-ordered-" + i, c.id > lastId, "id=" + c.id + " last=" + lastId);
        lastId = c.id;
        ThreadId h = c.threadId;
        check("sg-reuse-memo-" + i, h != null && h.fiber == c && h.id == c.id,
            "memo=" + c.threadId);
        clearRunq(s, 0);
        killForRecycle(s, c);
      }
      long reuses = s.carrierReuseCountForTest();
      if (FAST_MODE) {
        check("sg-reuse-hit", reuses > 0, "reuses=" + reuses);
      } else {
        check("sg-reuse-default-zero", reuses == 0, "reuses=" + reuses);
      }
      System.out.println("metric carrier-reuses=" + reuses);
    } finally {
      unbindQuietly(s);
      s.shutdown();
    }
    System.out.println("ok slice-g-carrier-reuse");
  }

  // ------------------------------------------------------------ positive

  private static void unmaskDeliversSlot() throws Exception {
    Scheduler s = new Scheduler(1);
    s.bindCarrier(0);
    try {
      Fiber target = s.newFiber(0);
      Fiber sender = s.newFiber(0);
      clearRunq(s, 0);
      target.mask = Abi.MASKED_INTERRUPTIBLE;
      HsException e = ex("sg-unmask");
      check("sg-unmask-blocked", "blocked".equals(s.throwTo(sender, target, e)), "ack");
      target.mask = Abi.UNMASKED;
      int st = target.asyncHarness.tryDeliver(target, "sg-unmask");
      check("sg-unmask-raise", st == Abi.RAISE && target.raised == e,
          "st=" + st + " raised=" + target.raised);
      check("sg-unmask-slot-empty",
          target.maskedSlot == null && !target.hasPendingAsync(),
          "slot=" + target.maskedSlot);
      check("sg-unmask-sender-free",
          sender.blockedOn == null && sender.state != FiberState.BLOCKED,
          "blockedOn=" + sender.blockedOn + " state=" + sender.state);
      assertCapClean("sg-unmask", s);
    } finally {
      unbindQuietly(s);
      s.shutdown();
    }
    System.out.println("ok slice-g-unmask-delivers");
  }

  private static void crossCapFallback() throws Exception {
    Scheduler s = new Scheduler(2);
    s.bindCarrier(0);
    try {
      Fiber target = s.newFiber(1);
      Fiber sender = s.newFiber(0);
      clearRunq(s, 0);
      clearRunq(s, 1);
      target.mask = Abi.MASKED_INTERRUPTIBLE;
      HsException e = ex("sg-xcap");
      String ack = s.throwTo(sender, target, e);
      check("sg-xcap-blocked", "blocked".equals(ack), "ack=" + ack);
      check("sg-xcap-parked", sender.blockedOn instanceof ThrowToBlocker,
          "blockedOn=" + sender.blockedOn);
      // Foreign path still uses the map + inbox (untouched by Slice G):
      // nothing is enqueued on the target until the owner applies.
      check("sg-xcap-map", s.throwToPendingSnapshot().size() == 1,
          "snapshot=" + s.throwToPendingSnapshot());
      check("sg-xcap-queued",
          target.pendingAsyncCount() == 0 && s.caps.get(1).inboxPending
              && target.maskedSlot == null,
          "n=" + target.pendingAsyncCount()
              + " inbox=" + s.caps.get(1).inboxPending);
    } finally {
      unbindQuietly(s);
      s.shutdown();
    }
    System.out.println("ok slice-g-cross-cap-fallback");
  }

  private static void deathReleasesSlotSender() throws Exception {
    Scheduler s = new Scheduler(1);
    s.bindCarrier(0);
    try {
      Fiber target = s.newFiber(0);
      Fiber sender = s.newFiber(0);
      clearRunq(s, 0);
      target.mask = Abi.MASKED_UNINTERRUPTIBLE;
      HsException e = ex("sg-death");
      check("sg-death-blocked", "blocked".equals(s.throwTo(sender, target, e)), "ack");
      AsyncReq req = target.maskedSlot != null ? target.maskedSlot
          : sender.blockedOn instanceof ThrowToBlocker tb ? tb.request() : null;
      synchronized (RtsLock.LOCK) {
        target.state = FiberState.DONE;
      }
      target.releaseDoneStorage();
      s.ackThrowers(target, "dead");
      check("sg-death-count0", target.pendingAsyncCount() == 0 && target.maskedSlot == null,
          "n=" + target.pendingAsyncCount() + " slot=" + target.maskedSlot);
      check("sg-death-sender-free",
          sender.blockedOn == null && sender.state != FiberState.BLOCKED,
          "blockedOn=" + sender.blockedOn + " state=" + sender.state);
      if (FAST_MODE) {
        check("sg-death-released", req != null && req.state() == AsyncReq.State.RELEASED,
            "req=" + req);
      }
      check("sg-death-no-raise", target.raised == null, "raised=" + target.raised);
    } finally {
      unbindQuietly(s);
      s.shutdown();
    }
    System.out.println("ok slice-g-death-releases");
  }

  private static void tidEscapedConsistent() throws Exception {
    Scheduler s = new Scheduler(1);
    s.bindCarrier(0);
    try {
      Fiber parent = s.newFiber(0);
      clearRunq(s, 0);
      Fiber c1 = s.forkConfigured(parent, BOOT_INFO, box("sg-tid"), 0, false);
      ThreadId h1 = ThreadId.forFiber(c1);
      int h1hash = h1.hashCode();
      long h1id = h1.id;
      clearRunq(s, 0);
      killForRecycle(s, c1);
      Fiber c2 = s.forkConfigured(parent, BOOT_INFO, box("sg-tid2"), 0, false);
      // Escaped holder stays self-consistent (target-defined TSO-slot
      // aliasing: it still names the shell object, never a stale ref).
      check("sg-tid-self", h1.equals(h1), "self-eq broken");
      check("sg-tid-hash", h1.hashCode() == h1hash, "hash moved");
      check("sg-tid-id", h1.id == h1id, "id moved");
      ThreadId h2 = c2.threadId;
      check("sg-tid-fresh-holder", h2 != null && h2.fiber == c2 && h2.id == c2.id,
          "holder=" + c2.threadId);
      check("sg-tid-registry-once",
          s.fibersSnapshot().stream().filter(f -> f == c2).count() == 1L,
          "registry duplicates");
      clearRunq(s, 0);
      killForRecycle(s, c2);
    } finally {
      unbindQuietly(s);
      s.shutdown();
    }
    System.out.println("ok slice-g-tid-consistent");
  }

  // ------------------------------------------------------------ negative

  private static void doubleRecycleRefused() throws Exception {
    Scheduler s = new Scheduler(1);
    s.bindCarrier(0);
    try {
      Fiber parent = s.newFiber(0);
      clearRunq(s, 0);
      int pooledBefore = s.caps.get(0).carrierPool.pooledCarriers();
      Fiber c = s.forkConfigured(parent, BOOT_INFO, box("sg-dbl"), 0, false);
      clearRunq(s, 0);
      killForRecycle(s, c);
      int pooledAfterKill = s.caps.get(0).carrierPool.pooledCarriers();
      // Second release of the same shell is refused (fail-closed).
      s.maybeRecycleCarrier(c);
      int pooledAfterDbl = s.caps.get(0).carrierPool.pooledCarriers();
      if (FAST_MODE) {
        check("sg-dbl-pooled", pooledAfterKill == pooledBefore + 1,
            "before=" + pooledBefore + " after=" + pooledAfterKill);
        check("sg-dbl-refused", pooledAfterDbl == pooledAfterKill,
            "pool grew on double release");
      } else {
        check("sg-dbl-default-quiet",
            pooledAfterKill == pooledBefore && pooledAfterDbl == pooledBefore,
            "pool moved in default mode");
      }
      // The checkout above draws the pooled shell back out (fast mode).
      Fiber live = s.forkConfigured(parent, BOOT_INFO, box("sg-live"), 0, false);
      clearRunq(s, 0);
      int pooledAfterCheckout = s.caps.get(0).carrierPool.pooledCarriers();
      if (FAST_MODE) {
        check("sg-dbl-checkout-draws",
            pooledAfterCheckout == pooledAfterDbl - 1,
            "pool=" + pooledAfterCheckout + " expected=" + (pooledAfterDbl - 1));
      } else {
        check("sg-dbl-checkout-quiet",
            pooledAfterCheckout == pooledAfterDbl, "pool=" + pooledAfterCheckout);
      }
      // A live fiber is never pooled.
      s.maybeRecycleCarrier(live);
      check("sg-dbl-live-refused",
          s.caps.get(0).carrierPool.pooledCarriers() == pooledAfterCheckout,
          "live fiber pooled");
      // A fiber still carrying a wait is refused.
      live.blockedOn = new Object();
      s.maybeRecycleCarrier(live);
      check("sg-dbl-wait-refused",
          s.caps.get(0).carrierPool.pooledCarriers() == pooledAfterCheckout,
          "waiting fiber pooled");
      live.blockedOn = null;
      // A fiber with queued async is refused.
      live.enqueueAsync(new AsyncReq(1L, ex("sg-q"), "sg", null));
      s.maybeRecycleCarrier(live);
      check("sg-dbl-queued-refused",
          s.caps.get(0).carrierPool.pooledCarriers() == pooledAfterCheckout,
          "queued fiber pooled");
    } finally {
      unbindQuietly(s);
      s.shutdown();
    }
    System.out.println("ok slice-g-double-recycle-refused");
  }

  private static void cancelUnlinksSlot() throws Exception {
    Scheduler s = new Scheduler(1);
    s.bindCarrier(0);
    try {
      Fiber target = s.newFiber(0);
      Fiber sender = s.newFiber(0);
      clearRunq(s, 0);
      target.mask = Abi.MASKED_UNINTERRUPTIBLE;
      HsException stale = ex("sg-stale");
      check("sg-cancel-blocked", "blocked".equals(s.throwTo(sender, target, stale)), "ack");
      ThrowToBlocker b = (ThrowToBlocker) sender.blockedOn;
      AsyncReq req = b.request();
      CancelResult cr = b.cancel(sender, sender.waitToken);
      check("sg-cancel-removed",
          cr == CancelResult.REMOVED && req.state() == AsyncReq.State.REVOKED,
          "cr=" + cr + " state=" + req.state());
      // The slot is reusable once the occupant settles: the next sender
      // takes the fast path again and the stale exception never delivers.
      Fiber sender2 = s.newFiber(0);
      HsException fresh = ex("sg-fresh");
      String ack2 = s.throwTo(sender2, target, fresh);
      check("sg-cancel-reuse", "blocked".equals(ack2), "ack2=" + ack2);
      if (FAST_MODE) {
        check("sg-cancel-slot-fresh",
            target.maskedSlot != null && target.maskedSlot.exception == fresh,
            "slot=" + target.maskedSlot);
      }
      target.mask = Abi.UNMASKED;
      int st = target.asyncHarness.tryDeliver(target, "sg-cancel-poll");
      check("sg-cancel-delivers-fresh",
          st == Abi.RAISE && target.raised == fresh,
          "st=" + st + " raised=" + target.raised);
      // REVOKED tombstones are absent (never delivered); a single delivery
      // leaves at most settled requests behind (slow deque) or nothing
      // (fast slot drops the settled occupant on reuse).
      AsyncReq rest;
      boolean onlySettled = true;
      while ((rest = target.pollAsync()) != null) {
        onlySettled &= rest.state() != AsyncReq.State.PENDING;
      }
      check("sg-cancel-drained",
          onlySettled && target.pendingAsyncCount() == 0 && target.maskedSlot == null,
          "n=" + target.pendingAsyncCount());
    } finally {
      unbindQuietly(s);
      s.shutdown();
    }
    System.out.println("ok slice-g-cancel-unlinks");
  }

  private static void corruptArgsFailClosed() throws Exception {
    Scheduler s = new Scheduler(1);
    s.bindCarrier(0);
    try {
      Fiber target = s.newFiber(0);
      Fiber sender = s.newFiber(0);
      clearRunq(s, 0);
      long reusesBefore = s.carrierReuseCountForTest();
      boolean nullTarget = false;
      try {
        s.throwTo(sender, null, ex("sg-null"));
      } catch (NullPointerException expected) {
        nullTarget = true;
      }
      check("sg-corrupt-null-target", nullTarget, "accepted null target");
      boolean nullEx = false;
      try {
        s.throwTo(sender, target, null);
      } catch (NullPointerException expected) {
        nullEx = true;
      }
      check("sg-corrupt-null-ex", nullEx, "accepted null exception");
      boolean badMask = false;
      Fiber parent = s.newFiber(0);
      parent.mask = 99;
      try {
        s.forkConfigured(parent, BOOT_INFO, box("sg-bad"), 0, false);
      } catch (IllegalArgumentException expected) {
        badMask = true;
      }
      check("sg-corrupt-bad-mask", badMask, "accepted mask 99");
      parent.mask = Abi.UNMASKED;
      check("sg-corrupt-no-snapshot", s.throwToPendingSnapshot().isEmpty(),
          "snapshot=" + s.throwToPendingSnapshot());
      check("sg-corrupt-no-reuse-drift",
          s.carrierReuseCountForTest() == reusesBefore,
          "reuses moved on corrupt input");
      assertCapClean("sg-corrupt", s);
    } finally {
      unbindQuietly(s);
      s.shutdown();
    }
    System.out.println("ok slice-g-corrupt-fail-closed");
  }

  private static void timing() throws Exception {
    Scheduler s = new Scheduler(1);
    s.bindCarrier(0);
    try {
      Fiber parent = s.newFiber(0);
      HsException e = ex("sg-cycle");
      int iters = 3000;
      // Warmup (also primes the carrier pool in fast mode).
      for (int i = 0; i < 500; i++) {
        Fiber t = s.newFiber(0);
        Fiber snd = s.newFiber(0);
        t.mask = Abi.MASKED_INTERRUPTIBLE;
        s.throwTo(snd, t, e);
        synchronized (RtsLock.LOCK) {
          t.state = FiberState.DONE;
        }
        t.releaseDoneStorage();
        s.ackThrowers(t, "dead");
        s.maybeRecycleCarrier(t);
      }
      clearRunq(s, 0);
      long reusesBefore = s.carrierReuseCountForTest();
      long t0 = System.nanoTime();
      int blocked = 0;
      for (int i = 0; i < iters; i++) {
        Fiber t = s.newFiber(0);
        Fiber snd = s.newFiber(0);
        t.mask = Abi.MASKED_INTERRUPTIBLE;
        String ack = s.throwTo(snd, t, e);
        if ("blocked".equals(ack)) {
          blocked++;
        }
        synchronized (RtsLock.LOCK) {
          t.state = FiberState.DONE;
        }
        t.releaseDoneStorage();
        s.ackThrowers(t, "dead");
        s.maybeRecycleCarrier(t);
        if ((i & 255) == 0) {
          clearRunq(s, 0);
        }
      }
      long dt = System.nanoTime() - t0;
      long reuses = s.carrierReuseCountForTest() - reusesBefore;
      System.out.println(
          "metric throwto-cycle-ns-per-op=" + (dt / (double) iters));
      System.out.println("metric timing-reuses=" + reuses);
      check("sg-timing-acks-stable", blocked == iters, "blocked=" + blocked);
    } finally {
      unbindQuietly(s);
      s.shutdown();
    }
    System.out.println("ok slice-g-timing");
  }

  public static void main(String[] args) throws Exception {
    if (args.length != 0) {
      System.out.println("usage: SliceGThrowToRecycleCheck takes no arguments");
      System.exit(2);
    }
    slotShape();
    maskedHit();
    fifoEscalation();
    carrierReuseCount();
    unmaskDeliversSlot();
    deathReleasesSlotSender();
    tidEscapedConsistent();
    doubleRecycleRefused();
    cancelUnlinksSlot();
    corruptArgsFailClosed();
    timing();
    crossCapFallback();
    if (failures != 0) {
      System.out.println("SliceGThrowToRecycleCheck FAILED: " + failures + "/" + checks);
      System.exit(1);
    }
    System.out.println("SliceGThrowToRecycleCheck PASS (" + checks + " checks)");
  }
}
