// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

/**
 * Wave 43 (P2 mvar-pingpong / thread-ring) check: strict-alternation MVar
 * ping-pong and token-ring handoff twins with exact-value verification,
 * waiter-allocation steadiness, FIFO wake order, and refusal legs.
 *
 * <p>Each twin pumps the exact production hand-off protocol single-threaded
 * through a miniature dispatcher ({@link Scheduler#bindCarrier},
 * {@link Scheduler#takeNext}, {@code dispatchingFiber}, {@link MVar#put} /
 * {@link MVar#take} or the {@code tryPutSyncFast} / {@code tryTakeSyncFast}
 * sync-fast outline, {@link Capability#drainInbox}): every transfer goes
 * through a real park, a real waiter hand-off ({@code putIntoEmptyLocked} /
 * {@code wakePutterLocked}), and a real wake-apply — bypass
 * ({@link Scheduler#postHandoffWakeLocked}) or inbox fallback. The twins
 * mirror {@code benchmarks/suite/tier3/mvar-pingpong/Main.hs} (two workers
 * exchange a strict integer through two empty MVars; final value must equal
 * {@code seed + 2 * rounds}) and
 * {@code benchmarks/suite/tier3/thread-ring/Main.hs} (one token traverses a
 * ring of MVars; final counter must equal {@code seed + hops}): both run with
 * two seeds and assert the exact final values, empty cells, precise waiter
 * counts, and an empty owner inbox (every wake took the zero-allocation
 * bypass — no {@code MessageHandOffComplete} fallback on the hot path).
 *
 * <p>Zero per-handoff allocation is pinned by the {@link MVar} waiter census
 * ({@link MVar#waiterAllocations} steady across a full twin after warmup, and
 * no overflow deques: strict alternation fits the fast single-waiter slots).
 * Strict FIFO waiter order (INV-RTS-002) is pinned by the three-taker leg.
 * Async {@code throwTo} delivery, blocked/cancel refusal, stale-token
 * refusal, and empty/full miss legs run in both modes. No timing assertions:
 * performance evidence lives in {@code docs/reports/perf-history.json}; this
 * harness pins the protocol invariants the optimization must preserve.
 */
public final class P2MVarThreadRingCheck {
  private P2MVarThreadRingCheck() {}

  private static int failures;
  private static int quietOk;

  private static void check(String name, boolean ok, String detail) {
    System.out.println((ok ? "ok " : "FAIL ") + name + (ok ? "" : ": " + detail));
    if (!ok) {
      failures++;
    }
  }

  /**
   * Hot per-step check: silent on success (the pump executes thousands of
   * steps; the per-round/per-hop exactness legs below carry the loud
   * evidence), loud on failure. The run total is tallied at the end.
   */
  private static void qcheck(String name, boolean ok, String detail) {
    if (ok) {
      quietOk++;
    } else {
      System.out.println("FAIL " + name + ": " + detail);
      failures++;
    }
  }

  /** Whether the sync-fast outline is armed (same gate as production). */
  private static final boolean FAST =
      Boolean.getBoolean("ghcjvm.allowUserFfi") || Boolean.getBoolean("ghcjvm.fastRuntime");

  /** Miniature dispatcher scope: bound carrier, drained on close. */
  private static final class Pump implements AutoCloseable {
    final Scheduler sched;
    final Capability cap;
    final Fiber main;

    Pump() {
      RtsSwitchPoints.resetForTests();
      sched = new Scheduler(1);
      sched.bindCarrier(0);
      cap = sched.caps.get(0);
      main = new Fiber(50_000, 1 << 16, false);
      main.scheduler = sched;
      main.capId = 0;
      main.mountedCap = cap;
    }

    @Override
    public void close() {
      try {
        cap.dispatchingFiber = null;
        try {
          sched.unbindCarrier(0);
        } finally {
          RtsSwitchPoints.resetForTests();
        }
      } catch (RuntimeException e) {
        check("p2:pump-close", false, e.toString());
      }
    }
  }

  private static Fiber parkedFiber(Pump p) {
    Fiber f = new Fiber(50_000, 1 << 16, false);
    f.scheduler = p.sched;
    f.capId = 0;
    f.mountedCap = p.cap;
    f.pushInfo(Stop.frame(0, 1));
    f.next = ContinueResume.frame();
    return f;
  }

  /**
   * Dispatch step: dequeue the head runnable (production dequeue, clears the
   * off-queue flag exactly like the dispatcher) and mark it dispatching.
   */
  private static Fiber dispatch(Pump p, Fiber expect) {
    Fiber f = p.sched.takeNext(p.cap);
    qcheck("p2:dispatch", f == expect, "got=" + (f == null ? "null" : f.id));
    if (f != expect) {
      throw new IllegalStateException("dispatch mismatch");
    }
    f.state = FiberState.RUNNING;
    p.cap.dispatchingFiber = f;
    return f;
  }

  private static int handoffValue(Fiber f) {
    Object v = f.readHandoffRef(0);
    if (v instanceof Integer i) {
      return i.intValue();
    }
    check("p2:handoff-type", false, String.valueOf(v));
    throw new IllegalStateException("non-integer handoff: " + v);
  }

  private static void putStep(Pump p, Fiber w, MVar mv, int v, boolean syncFast) {
    p.cap.dispatchingFiber = w;
    if (syncFast) {
      boolean hit = mv.tryPutSyncFast(w, Integer.valueOf(v));
      qcheck("p2:put-fast", hit, "v=" + v);
      if (!hit) {
        throw new IllegalStateException("sync-fast put missed");
      }
    } else {
      w.r[1] = Integer.valueOf(v);
      int st = mv.put(w);
      qcheck("p2:put", st == Abi.CONTINUE, "v=" + v);
      if (st != Abi.CONTINUE) {
        throw new IllegalStateException("put failed");
      }
    }
    qcheck("p2:inbox-quiet", p.cap.inbox.isEmpty(), "fallback allocated on hot path");
  }

  private static void parkStep(Pump p, Fiber w, MVar mv) {
    p.cap.dispatchingFiber = w;
    int st = mv.take(w);
    qcheck("p2:park", st == Abi.BLOCK && w.blockedOn == mv, "state=" + w.state);
    if (st != Abi.BLOCK) {
      throw new IllegalStateException("take did not park");
    }
  }

  // ------------------------------------------------------- ping-pong twin

  /**
   * Strict-alternation ping-pong twin of {@code mvar-pingpong/Main.hs}:
   * {@code W1: take(a); put(b, v+1)} alternates with
   * {@code W2: take(b); put(a, v+1)}. After {@code rounds} rounds the woken
   * {@code W1} holds exactly {@code seed + 2 * rounds} in its handoff slot.
   */
  private static void checkPongTwin(int seed, int rounds, boolean syncFast) {
    String tag = "p2:pong-seed" + seed + (syncFast ? "-fast" : "-put");
    try (Pump p = new Pump()) {
      MVar a = new MVar();
      MVar b = new MVar();
      Fiber w1 = parkedFiber(p);
      Fiber w2 = parkedFiber(p);
      parkStep(p, w1, a);
      parkStep(p, w2, b);
      // Seed: hands off to W1 (mirrors the parent's initial putMVar).
      putStep(p, p.main, a, seed, false);
      check(tag + "-seeded", w1.state == FiberState.READY && handoffValue(w1) == seed, "");
      if (w1.state != FiberState.READY) {
        return;
      }
      for (int r = 1; r <= rounds; r++) {
        dispatch(p, w1);
        int v1 = handoffValue(w1);
        putStep(p, w1, b, v1 + 1, syncFast);
        parkStep(p, w1, a);
        dispatch(p, w2);
        int v2 = handoffValue(w2);
        putStep(p, w2, a, v2 + 1, syncFast);
        parkStep(p, w2, b);
        int expect = seed + 2 * r;
        check(tag + "-round[" + r + "]", handoffValue(w1) == expect,
            "got=" + handoffValue(w1));
        if (handoffValue(w1) != expect) {
          return;
        }
      }
      int fin = handoffValue(w1);
      check(tag + "-final", fin == seed + 2 * rounds, "got=" + fin);
      check(tag + "-empty", a.isEmpty() && b.isEmpty(), "");
      check(tag + "-waiters", a.waiters() == 0 && b.waiters() == 1,
          "a=" + a.waiters() + " b=" + b.waiters());
      check(tag + "-inbox", p.cap.inbox.isEmpty(), "");
    }
  }

  // ------------------------------------------------------- thread-ring twin

  /**
   * Token-ring twin of {@code thread-ring/Main.hs}: one token traverses
   * {@code k} MVars; hop {@code h} is run by fiber {@code h % k}, which puts
   * {@code v + 1} into the next MVar (handing off to the next waiter) and
   * re-parks on its own. After {@code hops} hops the woken fiber holds
   * exactly {@code seed + hops}.
   */
  private static void checkRingTwin(int seed, int hops, int k, boolean syncFast) {
    String tag = "p2:ring-seed" + seed + (syncFast ? "-fast" : "-put");
    try (Pump p = new Pump()) {
      MVar[] ring = new MVar[k];
      Fiber[] ws = new Fiber[k];
      for (int i = 0; i < k; i++) {
        ring[i] = new MVar();
        ws[i] = parkedFiber(p);
        parkStep(p, ws[i], ring[i]);
      }
      putStep(p, p.main, ring[0], seed, false);
      for (int h = 0; h < hops; h++) {
        int i = h % k;
        int j = (h + 1) % k;
        dispatch(p, ws[i]);
        int v = handoffValue(ws[i]);
        putStep(p, ws[i], ring[j], v + 1, syncFast);
        parkStep(p, ws[i], ring[i]);
        int expect = seed + h + 1;
        check(tag + "-hop[" + h + "]", handoffValue(ws[j]) == expect,
            "got=" + handoffValue(ws[j]));
        if (handoffValue(ws[j]) != expect) {
          return;
        }
      }
      int last = hops % k;
      int fin = handoffValue(ws[last]);
      check(tag + "-final", fin == seed + hops, "got=" + fin);
      boolean cellsEmpty = true;
      for (MVar m : ring) {
        cellsEmpty &= m.isEmpty();
      }
      check(tag + "-empty", cellsEmpty, "");
      boolean waitersExact = true;
      for (int i = 0; i < k; i++) {
        waitersExact &= ring[i].waiters() == (i == last ? 0 : 1);
      }
      check(tag + "-waiters", waitersExact, "");
      check(tag + "-inbox", p.cap.inbox.isEmpty(), "");
    }
  }

  // ------------------------------------------------------- sync-fast refill

  /**
   * Sync-fast take against a FULL contended episode with a queued putter:
   * consumes and refills from the putter (GHC PerformPut, cell stays FULL),
   * exercising the take-hint witness plus {@code wakePutterLocked}.
   */
  private static void checkSyncTakeRefill() {
    if (!FAST) {
      System.out.println("ok p2:refill-skipped-no-fast");
      return;
    }
    try (Pump p = new Pump()) {
      MVar mv = new MVar();
      Fiber taker = parkedFiber(p);
      Fiber putter = parkedFiber(p);
      taker.r[1] = null;
      // Fill the cell, then park a putter on the full cell.
      putter.r[1] = Integer.valueOf(1);
      check("p2:refill-fill", mv.put(putter) == Abi.CONTINUE && mv.isFull(), "");
      putter.r[1] = Integer.valueOf(2);
      check("p2:refill-park-putter", mv.put(putter) == Abi.BLOCK, "");
      p.cap.dispatchingFiber = taker;
      Object got = mv.tryTakeSyncFast(taker);
      check("p2:refill-take", Integer.valueOf(1).equals(got), "got=" + got);
      check("p2:refill-cell-full", mv.isFull(), "");
      check("p2:refill-putter-ready", putter.state == FiberState.READY, "" + putter.state);
      p.cap.dispatchingFiber = taker;
      Object got2 = mv.tryTakeSyncFast(taker);
      check("p2:refill-take2", Integer.valueOf(2).equals(got2), "got=" + got2);
      check("p2:refill-empty", mv.isEmpty(), "");
      check("p2:refill-inbox", p.cap.inbox.isEmpty(), "");
    }
  }

  // ------------------------------------------------------- FIFO order

  /** Three takers park in order; three puts must wake them head-first. */
  private static void checkFifo3(boolean syncFast) {
    String tag = "p2:fifo3" + (syncFast ? "-fast" : "-put");
    if (syncFast && !FAST) {
      System.out.println("ok " + tag + "-skipped-no-fast");
      return;
    }
    try (Pump p = new Pump()) {
      MVar mv = new MVar();
      Fiber[] ts = new Fiber[3];
      for (int i = 0; i < 3; i++) {
        ts[i] = parkedFiber(p);
        parkStep(p, ts[i], mv);
      }
      Fiber putter = parkedFiber(p);
      String[] vals = {"k1", "k2", "k3"};
      for (int i = 0; i < 3; i++) {
        p.cap.dispatchingFiber = putter;
        if (syncFast) {
          check(tag + "-put[" + i + "]", mv.tryPutSyncFast(putter, vals[i]), "");
        } else {
          putter.r[1] = vals[i];
          check(tag + "-put[" + i + "]", mv.put(putter) == Abi.CONTINUE, "");
        }
        Object got = ts[i].readHandoffRef(0);
        check(tag + "-order[" + i + "]", vals[i].equals(got), "got=" + got);
      }
      check(tag + "-drained", mv.waiters() == 0 && mv.isEmpty(), "");
      check(tag + "-inbox", p.cap.inbox.isEmpty(), "");
    }
  }

  // ------------------------------------------------------- allocation census

  /** Steady-state ping-pong must not grow the waiter census (zero per-hop alloc). */
  private static void checkAllocSteady() {
    try (Pump p = new Pump()) {
      MVar a = new MVar();
      MVar b = new MVar();
      Fiber w1 = parkedFiber(p);
      Fiber w2 = parkedFiber(p);
      parkStep(p, w1, a);
      parkStep(p, w2, b);
      putStep(p, p.main, a, 0, false);
      // Warmup round trips (episode install, edge + waiter cache warm).
      for (int r = 0; r < 50; r++) {
        dispatch(p, w1);
        putStep(p, w1, b, r + 1, false);
        parkStep(p, w1, a);
        dispatch(p, w2);
        putStep(p, w2, a, r + 2, false);
        parkStep(p, w2, b);
      }
      long before = MVar.waiterAllocations();
      for (int r = 0; r < 200; r++) {
        dispatch(p, w1);
        putStep(p, w1, b, r + 1, false);
        parkStep(p, w1, a);
        dispatch(p, w2);
        putStep(p, w2, a, r + 2, false);
        parkStep(p, w2, b);
      }
      long after = MVar.waiterAllocations();
      check("p2:alloc-steady", after == before, "before=" + before + " after=" + after);
      check("p2:no-overflow-deque",
          !a.hasOverflowDequeForTest() && !b.hasOverflowDequeForTest(), "");
    }
  }

  // ------------------------------------------------------- negatives

  private static void checkNegatives() {
    try (Pump p = new Pump()) {
      MVar mv = new MVar();
      Fiber f = parkedFiber(p);
      // Empty take misses without parking.
      check("p2:neg-tryTake-empty",
          mv.tryTake(f) == Abi.CONTINUE && f.w[0] == 0L
              && f.state == FiberState.RUNNING && f.blockedOn == null
              && mv.isEmpty(),
          "state=" + f.state);
      if (FAST) {
        check("p2:neg-syncTake-empty", mv.tryTakeSyncFast(f) == MVar.FAST_MISS, "");
      }
      // Full put refuses without publishing.
      f.r[1] = "keep";
      check("p2:neg-fill", mv.tryPutDirect(f, "keep") == 1L && mv.isFull(), "");
      check("p2:neg-tryPutDirect-full", mv.tryPutDirect(f, "clobber") == 0L && mv.isFull(), "");
      if (FAST) {
        check("p2:neg-syncPut-full", !mv.tryPutSyncFast(f, "clobber") && mv.isFull(), "");
      }
      check("p2:neg-full-intact",
          mv.tryTake(f) == Abi.CONTINUE && f.w[0] == 1L && "keep".equals(f.r[0]), "");
      // Blocked take cancels cleanly; the cell is reusable afterwards.
      Fiber t = parkedFiber(p);
      check("p2:neg-park", mv.take(t) == Abi.BLOCK && t.blockedOn == mv, "");
      Object token = t.waitToken;
      check("p2:neg-token", token != null, "");
      check("p2:neg-cancel", mv.cancel(t) && t.state == FiberState.READY
          && t.blockedOn == null && mv.waiters() == 0, "");
      check("p2:neg-double-cancel", !mv.cancel(t), "");
      check("p2:neg-cancel-token-lost",
          mv.cancel(t, token) == CancelResult.LOST, "");
      t.r[1] = "after";
      check("p2:neg-reuse",
          mv.put(t) == Abi.CONTINUE && mv.isFull()
              && mv.take(t) == Abi.CONTINUE && "after".equals(t.r[0]),
          "");
      // Stale wake with the pre-cancel token is a pure no-op.
      Fiber u = parkedFiber(p);
      check("p2:neg-stale-park", mv.take(u) == Abi.BLOCK, "");
      Object stale = u.waitToken;
      check("p2:neg-stale-cancel", mv.cancel(u), "");
      p.cap.dispatchingFiber = p.main;
      p.sched.postHandoffWake(u, stale);
      p.cap.drainInbox();
      check("p2:neg-stale-noop",
          u.state == FiberState.READY && u.blockedOn == null && mv.waiters() == 0
              && p.cap.inbox.isEmpty(),
          "state=" + u.state);
    }
  }

  // ------------------------------------------------------- async throwTo

  private static void checkThrowTo() {
    try (Pump p = new Pump()) {
      MVar mv = new MVar();
      Fiber taker = parkedFiber(p);
      check("p2:throwto-park",
          mv.take(taker) == Abi.BLOCK && taker.blockedOn == mv, "");
      Fiber sender = parkedFiber(p);
      String res = p.sched.throwTo(sender, taker,
          new HsException(HsException.USER, "p2-mvar-thread-ring"));
      check("p2:throwto-delivered", "delivered".equals(res), "res=" + res);
      check("p2:throwto-unlinked",
          mv.waiters() == 0 && taker.blockedOn == null, "waiters=" + mv.waiters());
      check("p2:throwto-ready", taker.state == FiberState.READY, "" + taker.state);
      Fiber putter = parkedFiber(p);
      putter.r[1] = "after-throw";
      check("p2:throwto-reuse",
          mv.put(putter) == Abi.CONTINUE && mv.isFull()
              && mv.take(putter) == Abi.CONTINUE
              && "after-throw".equals(putter.r[0]),
          "");
      check("p2:throwto-inbox", p.cap.inbox.isEmpty(), "");
    }
  }

  public static void main(String[] args) {
    failures = 0;
    checkPongTwin(3, 200, false);
    checkPongTwin(11, 200, false);
    if (FAST) {
      checkPongTwin(3, 100, true);
      checkPongTwin(11, 100, true);
    }
    checkRingTwin(5, 200, 4, false);
    checkRingTwin(17, 200, 4, false);
    if (FAST) {
      checkRingTwin(5, 100, 4, true);
      checkRingTwin(17, 100, 4, true);
    }
    checkSyncTakeRefill();
    checkFifo3(false);
    checkFifo3(true);
    checkAllocSteady();
    checkNegatives();
    checkThrowTo();
    if (failures != 0) {
      System.exit(1);
    }
    System.out.println("ok p2:quiet-steps " + quietOk);
    System.out.println("p2-mvar-thread-ring-cases ok");
  }
}
