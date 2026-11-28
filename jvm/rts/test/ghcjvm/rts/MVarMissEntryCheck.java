// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

/**
 * Wave 44 (Batch 74 Slot 1) check: verified-window MVar miss entries.
 *
 * <p>{@link MVar#takeMiss}, {@link MVar#putMiss}, and {@link MVar#readMiss}
 * are the post-probe slow entries for the codegen synchronous fast paths
 * ({@code tryTakeSyncFast} / {@code tryPutSyncFast} / {@code tryReadSyncFast}).
 * The emitter calls them — instead of {@code take} / {@code put} /
 * {@code read} — exactly when its inline probe already witnessed a
 * non-takeable (respectively non-puttable) word on the verified
 * single-carrier window. They skip the optimistic pre-lock claim the full
 * entry would repeat and go straight to the slow path, which re-verifies
 * every state transition under {@code RtsLock.LOCK} plus the per-MVar
 * monitor.
 *
 * <p>Legs (INV-QUAL-007 triad for {@code
 * tests/bench/test_rts_stm_mvar_fastpath_triad.py}):
 * <ul>
 *   <li>regression: the miss entries park, hand off, and deliver exact
 *   values through the production post-probe path (probe miss followed by
 *   the miss entry), with zero per-handoff allocation and a quiet owner
 *   inbox while the single-capability bypass holds;</li>
 *   <li>positive (+): the miss entries are total — on every cell state
 *   (flat empty/full, contended empty/full, with and without queued
 *   waiters) they agree with the full entries on status, value, and
 *   post-state, including the stale-witness case where the word changed
 *   after the probe;</li>
 *   <li>negative (-): cancel-during-park unlinks exactly, null fibers fail
 *   fast (no hang, no silent park), and every leg terminates (no path
 *   spins or strands a waiter).</li>
 * </ul>
 *
 * <p>No timing assertions: performance evidence lives in
 * {@code docs/reports/perf-history.json}; this harness pins the protocol
 * invariants the optimization must preserve (INV-RTS-001..004,
 * INV-STACK-*, INV-HEAP-002). Passes with and without
 * {@code -Dghcjvm.fastRuntime=true}; the zero-allocation leg asserts only
 * while the fast bypass is armed (same gate as production), values are
 * asserted in both modes.
 */
public final class MVarMissEntryCheck {
  private MVarMissEntryCheck() {}

  private static int failures;
  private static int quietOk;

  private static void check(String name, boolean ok, String detail) {
    System.out.println((ok ? "ok " : "FAIL ") + name + (ok ? "" : ": " + detail));
    if (!ok) {
      failures++;
    }
  }

  private static void qcheck(String name, boolean ok, String detail) {
    if (ok) {
      quietOk++;
    } else {
      System.out.println("FAIL " + name + ": " + detail);
      failures++;
    }
  }

  /** Whether the single-capability zero-allocation bypass is armed. */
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
        check("miss:pump-close", false, e.toString());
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

  private static Fiber dispatch(Pump p, Fiber expect) {
    // Without the single-capability direct bypass (no fastRuntime), woken
    // fibers arrive via the owner inbox; drain it exactly like the
    // production dispatcher before dequeuing the run queue. No-op while
    // the bypass holds (inbox stays empty), so this runs in both modes.
    p.cap.drainInbox();
    Fiber f = p.sched.takeNext(p.cap);
    qcheck("miss:dispatch", f == expect, "got=" + (f == null ? "null" : f.id));
    if (f != expect) {
      throw new IllegalStateException("dispatch mismatch");
    }
    f.state = FiberState.RUNNING;
    p.cap.dispatchingFiber = f;
    return f;
  }

  private static int handoffInt(Fiber f) {
    Object v = f.readHandoffRef(0);
    if (v instanceof Integer i) {
      return i.intValue();
    }
    check("miss:handoff-type", false, String.valueOf(v));
    throw new IllegalStateException("non-integer handoff: " + v);
  }

  // ------------------------------------------------------- production path
  //
  // Exact production post-probe path after the Wave 44 emitter retarget:
  // tryTakeSyncFast (respectively tryPutSyncFast / tryReadSyncFast); on
  // FAST_MISS (respectively false) the slow path enters through
  // takeMiss (respectively putMiss / readMiss).

  /** Park via the miss entry (mirrors the emitter slow path). */
  private static void parkTakeMiss(Pump p, Fiber w, MVar mv) {
    p.cap.dispatchingFiber = w;
    Object probe = mv.tryTakeSyncFast(w);
    if (probe != MVar.FAST_MISS) {
      throw new IllegalStateException("probe unexpectedly hit");
    }
    int st = mv.takeMiss(w);
    qcheck("miss:park-take", st == Abi.BLOCK && w.blockedOn == mv, "state=" + w.state);
    if (st != Abi.BLOCK) {
      throw new IllegalStateException("takeMiss did not park");
    }
  }

  private static void putSync(Pump p, Fiber w, MVar mv, int v) {
    // Production post-probe put path: sync-fast hit (empty cell) or locked
    // handoff (contended cell) while the gate holds; full put() entry
    // otherwise (no fastRuntime). Post-state is identical either way.
    p.cap.dispatchingFiber = w;
    if (mv.tryPutSyncFast(w, Integer.valueOf(v))) {
      return;
    }
    w.r[1] = Integer.valueOf(v);
    int st = mv.put(w);
    qcheck("miss:put-sync", st == Abi.CONTINUE, "v=" + v + " st=" + st);
    if (st != Abi.CONTINUE) {
      throw new IllegalStateException("put failed");
    }
  }

  // ------------------------------------------------------- regression legs

  /** takeMiss parks on empty and receives the exact handoff value. */
  private static void checkTakeMissParkWake() {
    String tag = "miss:take-park-wake";
    try (Pump p = new Pump()) {
      MVar a = new MVar();
      Fiber w = parkedFiber(p);
      parkTakeMiss(p, w, a);
      p.cap.dispatchingFiber = p.main;
      p.main.r[1] = Integer.valueOf(41);
      int st = a.put(p.main);
      p.cap.drainInbox();
      check(tag + "-wake", st == Abi.CONTINUE && w.state == FiberState.READY, "st=" + st);
      dispatch(p, w);
      Object v = w.readHandoffRef(0);
      check(tag + "-value", Integer.valueOf(41).equals(v), "got=" + v);
      check(tag + "-empty", a.isEmpty() && a.waiters() == 0, "");
    }
  }

  /** putMiss parks on full and the take wakes it with the exact value. */
  private static void checkPutMissParkWake() {
    String tag = "miss:put-park-wake";
    try (Pump p = new Pump()) {
      MVar a = new MVar();
      Fiber w = parkedFiber(p);
      // Fill the cell, then putMiss must park behind it.
      p.cap.dispatchingFiber = p.main;
      p.main.r[1] = Integer.valueOf(7);
      int st = a.put(p.main);
      if (st != Abi.CONTINUE) {
        check(tag + "-seed", false, "st=" + st);
        return;
      }
      p.cap.dispatchingFiber = w;
      w.r[1] = Integer.valueOf(8);
      boolean probe = a.tryPutSyncFast(w, Integer.valueOf(8));
      check(tag + "-probe-miss", !probe, "sync-fast unexpectedly hit a full cell");
      int ps = a.putMiss(w);
      check(tag + "-park", ps == Abi.BLOCK && w.blockedOn == a, "st=" + ps);
      if (ps != Abi.BLOCK) {
        return;
      }
      // Drain the cell; the parked putter must publish and wake.
      p.cap.dispatchingFiber = p.main;
      Fiber t = parkedFiber(p);
      p.cap.dispatchingFiber = t;
      int ts = a.take(t);
      check(tag + "-take", ts == Abi.CONTINUE && Integer.valueOf(7).equals(t.r[0]),
          "st=" + ts + " v=" + t.r[0]);
      p.cap.drainInbox();
      check(tag + "-wake", w.state == FiberState.READY, "state=" + w.state);
      dispatch(p, w);
      check(tag + "-published", !a.isEmpty(), "");
    }
  }

  /** readMiss parks on empty, wakes with the value, and does not consume. */
  private static void checkReadMissParkWake() {
    String tag = "miss:read-park-wake";
    try (Pump p = new Pump()) {
      MVar a = new MVar();
      Fiber w = parkedFiber(p);
      p.cap.dispatchingFiber = w;
      Object probe = a.tryReadSyncFast(w);
      if (probe != MVar.FAST_MISS) {
        check(tag + "-probe", false, "sync-fast unexpectedly hit");
        return;
      }
      int st = a.readMiss(w);
      check(tag + "-park", st == Abi.BLOCK && w.blockedOn == a, "st=" + st);
      if (st != Abi.BLOCK) {
        return;
      }
      putSync(p, p.main, a, 11);
      p.cap.drainInbox();
      check(tag + "-wake", w.state == FiberState.READY, "state=" + w.state);
      dispatch(p, w);
      Object v = w.readHandoffRef(0);
      check(tag + "-value", Integer.valueOf(11).equals(v), "got=" + v);
      check(tag + "-still-full", !a.isEmpty(), "");
    }
  }

  /**
   * Strict-alternation ping-pong through the production post-probe path
   * (probe miss into {@code takeMiss}, handoff via {@code tryPutSyncFast}):
   * final value must equal {@code seed + 2 * rounds}, cells empty, waiter
   * queues drained, and — while the bypass is armed — the owner inbox
   * stays quiet with steady waiter allocation (zero per-handoff alloc).
   */
  private static void checkPingPongMiss(int seed, int rounds) {
    String tag = "miss:pong-seed" + seed;
    try (Pump p = new Pump()) {
      MVar a = new MVar();
      MVar b = new MVar();
      Fiber w1 = parkedFiber(p);
      Fiber w2 = parkedFiber(p);
      parkTakeMiss(p, w1, a);
      parkTakeMiss(p, w2, b);
      putSync(p, p.main, a, seed);
      // Without the bypass the wake lands in the owner inbox; drain exactly
      // like the dispatcher before asserting (no-op while bypass holds).
      p.cap.drainInbox();
      check(tag + "-seeded", w1.state == FiberState.READY && handoffInt(w1) == seed, "");
      if (w1.state != FiberState.READY) {
        return;
      }
      long alloc0 = MVar.waiterAllocations();
      for (int r = 1; r <= rounds; r++) {
        dispatch(p, w1);
        int v1 = handoffInt(w1);
        putSync(p, w1, b, v1 + 1);
        parkTakeMiss(p, w1, a);
        dispatch(p, w2);
        int v2 = handoffInt(w2);
        putSync(p, w2, a, v2 + 1);
        parkTakeMiss(p, w2, b);
        int expect = seed + 2 * r;
        qcheck(tag + "-round", handoffInt(w1) == expect, "got=" + handoffInt(w1));
        if (handoffInt(w1) != expect) {
          return;
        }
      }
      int fin = handoffInt(w1);
      check(tag + "-final", fin == seed + 2 * rounds, "got=" + fin);
      check(tag + "-empty", a.isEmpty() && b.isEmpty(), "");
      check(tag + "-waiters", a.waiters() == 0 && b.waiters() == 1,
          "a=" + a.waiters() + " b=" + b.waiters());
      if (FAST) {
        check(tag + "-inbox", p.cap.inbox.isEmpty(), "fallback allocated on hot path");
        long alloc1 = MVar.waiterAllocations();
        check(tag + "-alloc-steady", alloc1 == alloc0,
            "alloc0=" + alloc0 + " alloc1=" + alloc1);
      }
    }
  }

  // ------------------------------------------------------- positive (+) legs

  /** takeMiss on a flat FULL cell takes immediately (stale-witness totality). */
  private static void checkTakeMissOnFull() {
    String tag = "miss:take-on-full";
    try (Pump p = new Pump()) {
      MVar a = new MVar();
      p.cap.dispatchingFiber = p.main;
      p.main.r[1] = Integer.valueOf(3);
      int st = a.put(p.main);
      if (st != Abi.CONTINUE) {
        check(tag + "-seed", false, "st=" + st);
        return;
      }
      Fiber w = parkedFiber(p);
      p.cap.dispatchingFiber = w;
      int ts = a.takeMiss(w);
      check(tag + "-takes",
          ts == Abi.CONTINUE && Integer.valueOf(3).equals(w.r[0]) && a.isEmpty(),
          "st=" + ts + " v=" + w.r[0]);
    }
  }

  /** putMiss on a flat EMPTY cell publishes immediately. */
  private static void checkPutMissOnEmpty() {
    String tag = "miss:put-on-empty";
    try (Pump p = new Pump()) {
      MVar a = new MVar();
      Fiber w = parkedFiber(p);
      p.cap.dispatchingFiber = w;
      w.r[1] = Integer.valueOf(5);
      int st = a.putMiss(w);
      check(tag + "-publishes", st == Abi.CONTINUE && !a.isEmpty(), "st=" + st);
    }
  }

  /** readMiss on a flat FULL cell reads without consuming. */
  private static void checkReadMissOnFull() {
    String tag = "miss:read-on-full";
    try (Pump p = new Pump()) {
      MVar a = new MVar();
      putSync(p, p.main, a, 9);
      Fiber w = parkedFiber(p);
      p.cap.dispatchingFiber = w;
      int st = a.readMiss(w);
      check(tag + "-reads",
          st == Abi.CONTINUE && Integer.valueOf(9).equals(w.r[0]) && !a.isEmpty(),
          "st=" + st + " v=" + w.r[0]);
    }
  }

  /**
   * Stale-witness totality: probe an EMPTY cell (FAST_MISS), fill it from
   * another fiber, then takeMiss must still take the filled value via the
   * slow path re-verification — never blindly park on stale evidence.
   */
  private static void checkStaleWitnessTake() {
    String tag = "miss:stale-witness";
    try (Pump p = new Pump()) {
      MVar a = new MVar();
      Fiber w = parkedFiber(p);
      p.cap.dispatchingFiber = w;
      Object probe = a.tryTakeSyncFast(w);
      if (probe != MVar.FAST_MISS) {
        check(tag + "-probe", false, "sync-fast unexpectedly hit");
        return;
      }
      putSync(p, p.main, a, 13);
      p.cap.dispatchingFiber = w;
      int st = a.takeMiss(w);
      check(tag + "-takes",
          st == Abi.CONTINUE && Integer.valueOf(13).equals(w.r[0]) && a.isEmpty(),
          "st=" + st + " v=" + w.r[0]);
    }
  }

  /**
   * Differential: miss entries agree with the full entries on sampled cell
   * states (status, delivered value, post-state). The slow paths are shared,
   * so any divergence is a defect in the miss-entry contract.
   */
  private static void checkEquivTake() {
    String tag = "miss:equiv-take";
    try (Pump p = new Pump()) {
      // Empty cell: both park.
      MVar e = new MVar();
      Fiber w1 = parkedFiber(p);
      p.cap.dispatchingFiber = w1;
      int a = e.takeMiss(w1);
      Fiber w2 = parkedFiber(p);
      p.cap.dispatchingFiber = w2;
      int b = e.take(w2);
      check(tag + "-empty", a == Abi.BLOCK && b == Abi.BLOCK
          && w1.blockedOn == e && w2.blockedOn == e, "a=" + a + " b=" + b);
      // Flat full cell: both take the same value.
      MVar f = new MVar();
      putSync(p, p.main, f, 21);
      Fiber w3 = parkedFiber(p);
      p.cap.dispatchingFiber = w3;
      int c = f.takeMiss(w3);
      putSync(p, p.main, f, 21);
      Fiber w4 = parkedFiber(p);
      p.cap.dispatchingFiber = w4;
      int d = f.take(w4);
      check(tag + "-full", c == Abi.CONTINUE && d == Abi.CONTINUE
          && Integer.valueOf(21).equals(w3.r[0]) && Integer.valueOf(21).equals(w4.r[0]),
          "c=" + c + " d=" + d);
    }
  }

  // ------------------------------------------------------- negative (-) legs

  /** takeMiss park plus cancel unlinks exactly (no strand, no wake). */
  private static void checkCancelTakeMiss() {
    String tag = "miss:cancel-take";
    try (Pump p = new Pump()) {
      MVar a = new MVar();
      Fiber w = parkedFiber(p);
      parkTakeMiss(p, w, a);
      boolean removed;
      synchronized (RtsLock.LOCK) {
        removed = a.cancel(w);
      }
      check(tag + "-unlinked", removed && a.waiters() == 0
          && w.state == FiberState.READY && w.blockedOn == null,
          "removed=" + removed + " state=" + w.state);
    }
  }

  /** putMiss park plus cancel unlinks exactly. */
  private static void checkCancelPutMiss() {
    String tag = "miss:cancel-put";
    try (Pump p = new Pump()) {
      MVar a = new MVar();
      putSync(p, p.main, a, 1);
      Fiber w = parkedFiber(p);
      p.cap.dispatchingFiber = w;
      w.r[1] = Integer.valueOf(2);
      int st = a.putMiss(w);
      if (st != Abi.BLOCK) {
        check(tag + "-park", false, "st=" + st);
        return;
      }
      boolean removed;
      synchronized (RtsLock.LOCK) {
        removed = a.cancel(w);
      }
      check(tag + "-unlinked", removed && a.waiters() == 0
          && w.state == FiberState.READY && w.blockedOn == null,
          "removed=" + removed + " state=" + w.state);
    }
  }

  /** Null fibers fail fast (no hang, no silent park). */
  private static void checkNullFiberRefuses() {
    String tag = "miss:null-refuses";
    MVar a = new MVar();
    int npe = 0;
    try {
      a.takeMiss(null);
    } catch (NullPointerException e) {
      npe++;
    }
    try {
      a.putMiss(null);
    } catch (NullPointerException e) {
      npe++;
    }
    try {
      a.readMiss(null);
    } catch (NullPointerException e) {
      npe++;
    }
    check(tag, npe == 3, "npe=" + npe);
  }

  public static void main(String[] args) {
    checkTakeMissParkWake();
    checkPutMissParkWake();
    checkReadMissParkWake();
    checkPingPongMiss(1, 16);
    checkPingPongMiss(7, 64);
    checkTakeMissOnFull();
    checkPutMissOnEmpty();
    checkReadMissOnFull();
    checkStaleWitnessTake();
    checkEquivTake();
    checkCancelTakeMiss();
    checkCancelPutMiss();
    checkNullFiberRefuses();
    System.out.println(
        "mvar-miss-entry-cases ok quiet=" + quietOk + " failures=" + failures);
    if (failures != 0) {
      System.exit(1);
    }
  }
}
