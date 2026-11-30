// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.util.ArrayList;
import java.util.List;

/**
 * Slot 1 (MVar single-lock + batched STM retry-wake post) check: protocol
 * preservation and exact-value verification for the sub-2x slice.
 *
 * <p>Regression (fails before the slice): the MVar slow paths hold only
 * {@link RtsLock#LOCK} (the per-MVar monitor nesting is gone), the traced
 * monitor-only pre-claims are deleted, and STM retry wakes post under ONE
 * lock section. The source-shape half of this is pinned by
 * {@code tests/bench/test_slot1_mvar_singlelock_sub2x_triad.py}; this
 * harness pins the behavioral half: identical hand-off protocol, identical
 * trace lines, identical waiter/cancel/throwTo semantics, and exact
 * conservation on the ping-pong / ring / hammer shapes.
 *
 * <p>Positive (+): strict-alternation ping-pong and token-ring twins with
 * exact final values (production {@code put}/{@code take} slow paths),
 * traced-cell event-count parity, {@code tryPut}/{@code tryTake}/{@code
 * tryRead} exactness on flat and contended cells (every deleted pre-claim
 * arm), 3-taker FIFO with middle cancel, 3-watcher single-section wake
 * batch order + delivery, and a 4-thread {@code tryPut}/{@code tryTake}
 * conservation hammer under real OS-thread contention.
 *
 * <p>Negative (-): stale-token wake is a no-op, double/wrong-token cancel
 * is LOST, {@code tryPut} on FULL never consumes, {@code tryTake} on EMPTY
 * never parks, async {@code throwTo} still preempts a parked taker, and
 * {@code postToOwnerLocked} keeps the exact bad-cap diagnostic.
 */
public final class Slot1MVarSingleLockSub2xCheck {
  private Slot1MVarSingleLockSub2xCheck() {}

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
        check("slot1:pump-close", false, e.toString());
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
    Fiber f = p.sched.takeNext(p.cap);
    qcheck("slot1:dispatch", f == expect, "got=" + (f == null ? null : f.id));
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
    check("slot1:handoff-type", false, String.valueOf(v));
    throw new IllegalStateException("non-integer handoff: " + v);
  }

  private static void putStep(Pump p, Fiber w, MVar mv, int v) {
    p.cap.dispatchingFiber = w;
    w.r[1] = Integer.valueOf(v);
    int st = mv.put(w);
    qcheck("slot1:put", st == Abi.CONTINUE, "v=" + v);
    if (st != Abi.CONTINUE) {
      throw new IllegalStateException("put failed");
    }
    qcheck("slot1:inbox-quiet", p.cap.inbox.isEmpty(), "fallback allocated on hot path");
  }

  private static void parkStep(Pump p, Fiber w, MVar mv) {
    p.cap.dispatchingFiber = w;
    int st = mv.take(w);
    qcheck("slot1:park", st == Abi.BLOCK && w.blockedOn == mv, "state=" + w.state);
    if (st != Abi.BLOCK) {
      throw new IllegalStateException("take did not park");
    }
  }

  // ------------------------------------------------------- traced parity

  /**
   * Traced-cell ping-pong through the exact production slow paths. The
   * deleted monitor-only pre-claims served traced cells too, so this pins
   * event-count parity: every handoff emits exactly one mvar-put plus one
   * mvar-wake, every take exactly one mvar-block-take, and the seed exactly
   * one mvar-put — with an exact final value, empty cells, and a quiet
   * owner inbox.
   */
  private static void checkTracedParity(int seed, int rounds) {
    String tag = "slot1:traced-seed" + seed;
    try (Pump p = new Pump()) {
      List<String> trace = new ArrayList<>();
      MVar a = new MVar(trace);
      MVar b = new MVar(trace);
      Fiber w1 = parkedFiber(p);
      Fiber w2 = parkedFiber(p);
      parkStep(p, w1, a);
      parkStep(p, w2, b);
      putStep(p, p.main, a, seed);
      for (int r = 1; r <= rounds; r++) {
        dispatch(p, w1);
        int v1 = handoffValue(w1);
        putStep(p, w1, b, v1 + 1);
        parkStep(p, w1, a);
        dispatch(p, w2);
        int v2 = handoffValue(w2);
        putStep(p, w2, a, v2 + 1);
        parkStep(p, w2, b);
        int expect = seed + 2 * r;
        if (handoffValue(w1) != expect) {
          check(tag + "-round[" + r + "]", false, "got=" + handoffValue(w1));
          return;
        }
      }
      check(tag + "-final", handoffValue(w1) == seed + 2 * rounds, "");
      long puts = trace.stream().filter("mvar-put"::equals).count();
      long wakes = trace.stream().filter("mvar-wake"::equals).count();
      long blocks = trace.stream().filter("mvar-block-take"::equals).count();
      // 2R handoff puts plus the seed; the seed hands off (wake) to the
      // first waiter; the two initial parks block before the seed lands.
      check(tag + "-puts", puts == 2L * rounds + 1, "puts=" + puts);
      check(tag + "-wakes", wakes == 2L * rounds + 1, "wakes=" + wakes);
      check(tag + "-blocks", blocks == 2L * rounds + 2, "blocks=" + blocks);
      check(tag + "-empty", a.isEmpty() && b.isEmpty(), "");
      check(tag + "-waiters", a.waiters() == 0 && b.waiters() == 1,
          "a=" + a.waiters() + " b=" + b.waiters());
      check(tag + "-inbox", p.cap.inbox.isEmpty(), "");
    }
  }

  // ------------------------------------------------------- exact twins

  private static void checkPongTwin(int seed, int rounds) {
    String tag = "slot1:pong-seed" + seed;
    try (Pump p = new Pump()) {
      MVar a = new MVar();
      MVar b = new MVar();
      Fiber w1 = parkedFiber(p);
      Fiber w2 = parkedFiber(p);
      parkStep(p, w1, a);
      parkStep(p, w2, b);
      putStep(p, p.main, a, seed);
      for (int r = 1; r <= rounds; r++) {
        dispatch(p, w1);
        int v1 = handoffValue(w1);
        putStep(p, w1, b, v1 + 1);
        parkStep(p, w1, a);
        dispatch(p, w2);
        int v2 = handoffValue(w2);
        putStep(p, w2, a, v2 + 1);
        parkStep(p, w2, b);
        int expect = seed + 2 * r;
        if (handoffValue(w1) != expect) {
          check(tag + "-round[" + r + "]", false, "got=" + handoffValue(w1));
          return;
        }
      }
      check(tag + "-final", handoffValue(w1) == seed + 2 * rounds, "");
      check(tag + "-empty", a.isEmpty() && b.isEmpty(), "");
      check(tag + "-waiters", a.waiters() == 0 && b.waiters() == 1, "");
      check(tag + "-inbox", p.cap.inbox.isEmpty(), "");
    }
  }

  private static void checkRingTwin(int seed, int hops, int k) {
    String tag = "slot1:ring-seed" + seed;
    try (Pump p = new Pump()) {
      MVar[] ring = new MVar[k];
      Fiber[] ws = new Fiber[k];
      for (int i = 0; i < k; i++) {
        ring[i] = new MVar();
        ws[i] = parkedFiber(p);
        parkStep(p, ws[i], ring[i]);
      }
      putStep(p, p.main, ring[0], seed);
      for (int h = 0; h < hops; h++) {
        int i = h % k;
        int j = (h + 1) % k;
        dispatch(p, ws[i]);
        int v = handoffValue(ws[i]);
        putStep(p, ws[i], ring[j], v + 1);
        parkStep(p, ws[i], ring[i]);
        if (handoffValue(ws[j]) != seed + h + 1) {
          check(tag + "-hop[" + h + "]", false, "got=" + handoffValue(ws[j]));
          return;
        }
      }
      check(tag + "-final", handoffValue(ws[hops % k]) == seed + hops, "");
      boolean cellsEmpty = true;
      for (MVar m : ring) {
        cellsEmpty &= m.isEmpty();
      }
      check(tag + "-empty", cellsEmpty, "");
      check(tag + "-inbox", p.cap.inbox.isEmpty(), "");
    }
  }

  // ------------------------------------------------------- try-op exactness

  /**
   * Every deleted monitor-only pre-claim arm, on traced and untraced
   * cells: the RtsLock loop must produce identical results, bank writes,
   * and trace notes.
   */
  private static void checkTryOps(boolean traced) {
    String tag = "slot1:tryops" + (traced ? "-traced" : "-plain");
    try (Pump p = new Pump()) {
      List<String> trace = traced ? new ArrayList<>() : StmTxn.NO_TRACE;
      MVar mv = new MVar(trace);
      Fiber f = parkedFiber(p);
      p.cap.dispatchingFiber = f;
      // Empty: tryTake fails with flag 0 and never parks.
      check(tag + "-take-empty",
          mv.tryTake(f) == Abi.CONTINUE && f.w[0] == 0L && f.state == FiberState.RUNNING
              && f.blockedOn == null && mv.isEmpty(),
          "w0=" + f.w[0] + " state=" + f.state);
      // Empty: tryRead fails with flag 0.
      check(tag + "-read-empty",
          mv.tryRead(f) == Abi.CONTINUE && f.w[0] == 0L, "w0=" + f.w[0]);
      // Fill through tryPut: claims with flag 1.
      f.r[1] = "v1";
      check(tag + "-tryput-claim",
          mv.tryPut(f) == Abi.CONTINUE && f.w[0] == 1L && mv.isFull(), "");
      // Full: tryPut fails with flag 0 and NEVER consumes the value.
      f.r[1] = "clobber";
      check(tag + "-tryput-full",
          mv.tryPut(f) == Abi.CONTINUE && f.w[0] == 0L && mv.isFull(), "");
      Fiber g = parkedFiber(p);
      p.cap.dispatchingFiber = g;
      check(tag + "-full-intact",
          mv.tryTake(g) == Abi.CONTINUE && g.w[0] == 1L && "v1".equals(g.r[0]), "");
      // Refill: take consumes one, refills the queued putter, stays FULL.
      Fiber taker = parkedFiber(p);
      Fiber putter = parkedFiber(p);
      p.cap.dispatchingFiber = putter;
      putter.r[1] = "p1";
      check(tag + "-refill-fill", mv.put(putter) == Abi.CONTINUE && mv.isFull(), "");
      putter.r[1] = "p2";
      check(tag + "-refill-park", mv.put(putter) == Abi.BLOCK, "");
      p.cap.dispatchingFiber = taker;
      check(tag + "-refill-take",
          mv.tryTake(taker) == Abi.CONTINUE && taker.w[0] == 1L
              && "p1".equals(taker.r[0]) && mv.isFull(),
          "r0=" + taker.r[0]);
      check(tag + "-refill-take2",
          mv.tryTake(taker) == Abi.CONTINUE && taker.w[0] == 1L
              && "p2".equals(taker.r[0]) && mv.isEmpty(),
          "r0=" + taker.r[0]);
      check(tag + "-refill-putter-ready",
          putter.state == FiberState.READY, "" + putter.state);
      // Handoff: tryPut hands directly to a parked taker.
      Fiber w = parkedFiber(p);
      p.cap.dispatchingFiber = w;
      check(tag + "-handoff-park", mv.take(w) == Abi.BLOCK, "");
      p.cap.dispatchingFiber = f;
      f.r[1] = "h";
      check(tag + "-handoff-put",
          mv.tryPut(f) == Abi.CONTINUE && f.w[0] == 1L && mv.isEmpty()
              && "h".equals(w.readHandoffRef(0)) && w.state == FiberState.READY,
          "wstate=" + w.state);
      if (traced) {
        // Exact event parity for every deleted monitor-only pre-claim arm.
        // One deliberate uniformity change vs the pre-slice traced shape:
        // a flat-FULL tryPut-fail now wraps the sticky episode (exactly
        // like production cells always did), so the following take drains
        // through the refill arm ("mvar-take") instead of the retired flat
        // claim ("mvar-try-take"). Results, bank writes, FIFO, and wakeups
        // are identical; only this trace label differs, and only on
        // traced cells.
        List<String> expect = List.of(
            "mvar-try-take-fail", "mvar-try-read-fail", "mvar-try-put",
            "mvar-try-put-fail", "mvar-take", "mvar-put", "mvar-block-put",
            "mvar-take", "mvar-put", "mvar-wake-put", "mvar-take",
            "mvar-block-take", "mvar-put", "mvar-wake", "mvar-try-put");
        check(tag + "-notes", trace.equals(expect), String.valueOf(trace));
      }
      check(tag + "-inbox", p.cap.inbox.isEmpty(), "");
    }
  }

  // ------------------------------------------------------- FIFO + cancel

  private static void checkFifoCancel() {
    try (Pump p = new Pump()) {
      MVar mv = new MVar();
      Fiber[] ts = new Fiber[3];
      for (int i = 0; i < 3; i++) {
        ts[i] = parkedFiber(p);
        parkStep(p, ts[i], mv);
      }
      // Cancel the middle waiter: the queue stays FIFO around the hole.
      Object midToken = ts[1].waitToken;
      check("slot1:fifo-cancel", mv.cancel(ts[1]) && ts[1].state == FiberState.READY
          && mv.waiters() == 2, "");
      check("slot1:fifo-cancel-token-lost",
          mv.cancel(ts[1], midToken) == CancelResult.LOST, "");
      Fiber putter = parkedFiber(p);
      String[] vals = {"k1", "k2"};
      Fiber[] expect = {ts[0], ts[2]};
      for (int i = 0; i < 2; i++) {
        p.cap.dispatchingFiber = putter;
        putter.r[1] = vals[i];
        check("slot1:fifo-put[" + i + "]", mv.put(putter) == Abi.CONTINUE, "");
        check("slot1:fifo-order[" + i + "]",
            vals[i].equals(expect[i].readHandoffRef(0)), "");
      }
      check("slot1:fifo-drained", mv.waiters() == 0 && mv.isEmpty(), "");
      check("slot1:fifo-inbox", p.cap.inbox.isEmpty(), "");
    }
  }

  // ------------------------------------------------------- stale + throwTo

  private static void checkStaleWakeNoop() {
    try (Pump p = new Pump()) {
      MVar mv = new MVar();
      Fiber u = parkedFiber(p);
      check("slot1:stale-park", mv.take(u) == Abi.BLOCK, "");
      Object stale = u.waitToken;
      check("slot1:stale-cancel", mv.cancel(u), "");
      p.cap.dispatchingFiber = p.main;
      p.sched.postHandoffWake(u, stale);
      p.cap.drainInbox();
      check("slot1:stale-noop",
          u.state == FiberState.READY && u.blockedOn == null && mv.waiters() == 0
              && p.cap.inbox.isEmpty(),
          "state=" + u.state);
    }
  }

  private static void checkThrowToStillWins() {
    try (Pump p = new Pump()) {
      MVar mv = new MVar();
      Fiber taker = parkedFiber(p);
      check("slot1:throwto-park",
          mv.take(taker) == Abi.BLOCK && taker.blockedOn == mv, "");
      Fiber sender = parkedFiber(p);
      String res = p.sched.throwTo(sender, taker,
          new HsException(HsException.USER, "slot1-single-lock"));
      check("slot1:throwto-delivered", "delivered".equals(res), "res=" + res);
      check("slot1:throwto-unlinked",
          mv.waiters() == 0 && taker.blockedOn == null, "waiters=" + mv.waiters());
      Fiber putter = parkedFiber(p);
      putter.r[1] = "after-throw";
      check("slot1:throwto-reuse",
          mv.put(putter) == Abi.CONTINUE && mv.isFull()
              && mv.take(putter) == Abi.CONTINUE
              && "after-throw".equals(putter.r[0]),
          "");
      check("slot1:throwto-inbox", p.cap.inbox.isEmpty(), "");
    }
  }

  // ------------------------------------------------------- retry wake batch

  /**
   * Single-section STM retry-wake post: three retry watchers on one TVar
   * drain through one commit, claim in order, post under ONE RtsLock
   * section (behavioral pin: same order, same delivery, quiet inbox
   * afterwards), and all three fibers run again after the owner drain.
   */
  private static void checkRetryWakeBatch() {
    try (Pump p = new Pump()) {
      TVar tv = new TVar(Integer.valueOf(10), StmTxn.NO_TRACE);
      Fiber[] fs = new Fiber[3];
      for (int i = 0; i < 3; i++) {
        fs[i] = parkedFiber(p);
        WaitEdge edge = new WaitEdge(
            WaitEdge.Kind.STM_RETRY, WaitEdge.EdgeClass.RESOURCE_TO_WAITER,
            tv, fs[i], 100L + i);
        tv.watch(fs[i], edge);
        if (fs[i].state != FiberState.BLOCKED || fs[i].blockedOn != tv) {
          check("slot1:batch-watch[" + i + "]", false, "" + fs[i].state);
          return;
        }
      }
      List<TVar.Watch> deferred = new ArrayList<>();
      tv.commitLock.lock();
      boolean applied;
      try {
        applied = tv.applyWriteLocked(1L, Integer.valueOf(11), deferred);
      } finally {
        tv.commitLock.unlock();
      }
      check("slot1:batch-applied", applied && deferred.size() == 3,
          "deferred=" + deferred.size());
      List<MessageWakeup> pending = new ArrayList<>();
      TVar.collectRetryWakes(deferred, pending);
      check("slot1:batch-claimed", pending.size() == 3, "pending=" + pending.size());
      TVar.postRetryWakes(pending, StmTxn.NO_TRACE);
      check("slot1:batch-inbox", p.cap.inbox.size() == 3, "inbox=" + p.cap.inbox.size());
      boolean order = true;
      for (int i = 0; i < 3; i++) {
        Message got = p.cap.inbox.pollFirst();
        order &= got instanceof MessageWakeup w
            && w.token() == fs[i].waitToken
            && w.target() == fs[i];
      }
      check("slot1:batch-order", order, "");
      // Re-post and drain through the owner: every fiber must run again.
      TVar.postRetryWakes(pending, StmTxn.NO_TRACE);
      p.cap.drainInbox();
      boolean ready = true;
      for (Fiber f : fs) {
        ready &= f.state == FiberState.READY && f.blockedOn == null
            && f.waitToken == null;
      }
      check("slot1:batch-delivered", ready, "");
      check("slot1:batch-quiet", p.cap.inbox.isEmpty(), "");
    }
  }

  // ------------------------------------------------------- hammer

  /**
   * Real OS-thread contention on the single-lock slow paths: four threads
   * race {@code tryPut}/{@code tryTake} on one cell (never parking, so no
   * scheduler is needed). Conservation must hold exactly: every successful
   * take removes one successful put.
   */
  private static void checkContendedHammer() throws InterruptedException {
    try (Pump p = new Pump()) {
      MVar mv = new MVar();
      int threads = 4;
      int iters = 2000;
      java.util.concurrent.atomic.AtomicLong puts = new java.util.concurrent.atomic.AtomicLong();
      java.util.concurrent.atomic.AtomicLong takes = new java.util.concurrent.atomic.AtomicLong();
      Thread[] ts = new Thread[threads];
      Throwable[] errors = new Throwable[threads];
      for (int t = 0; t < threads; t++) {
        final int id = t;
        ts[t] = new Thread(() -> {
          try {
            Fiber f = new Fiber(50_000, 1 << 16, false);
            f.scheduler = p.sched;
            f.capId = 0;
            f.pushInfo(Stop.frame(0, 1));
            f.next = ContinueResume.frame();
            for (int i = 0; i < iters; i++) {
              f.r[1] = Integer.valueOf(id);
              if (mv.tryPut(f) == Abi.CONTINUE && f.w[0] == 1L) {
                puts.incrementAndGet();
              }
              if (mv.tryTake(f) == Abi.CONTINUE && f.w[0] == 1L) {
                takes.incrementAndGet();
              }
            }
          } catch (Throwable e) {
            errors[id] = e;
          }
        }, "slot1-hammer-" + t);
      }
      for (Thread t : ts) {
        t.start();
      }
      for (Thread t : ts) {
        t.join();
      }
      boolean clean = true;
      for (Throwable e : errors) {
        clean &= e == null;
      }
      check("slot1:hammer-clean", clean, "");
      long either = takes.get() + (mv.isFull() ? 1 : 0);
      check("slot1:hammer-conservation", puts.get() == either,
          "puts=" + puts.get() + " takes=" + takes.get() + " full=" + mv.isFull());
      check("slot1:hammer-quiet", mv.waiters() == 0, "waiters=" + mv.waiters());
    }
  }

  private static void checkPostToOwnerLockedDiagnostics() {
    try (Pump p = new Pump()) {
      Fiber f = parkedFiber(p);
      // Null fiber: NPE, exactly like the unlocked entry.
      boolean npe = false;
      try {
        p.sched.postToOwner(null, new MessageWakeup(f, new Object()));
      } catch (NullPointerException e) {
        npe = true;
      }
      check("slot1:post-null", npe, "");
      // Bad capId: identical diagnostic text to the pre-slice entry.
      f.capId = 99;
      boolean bad = false;
      String msg = "";
      try {
        synchronized (RtsLock.LOCK) {
          p.sched.postToOwnerLocked(f, new MessageWakeup(f, new Object()));
        }
      } catch (IllegalArgumentException e) {
        bad = true;
        msg = e.getMessage();
      }
      check("slot1:post-badcap", bad && ("postToOwner: bad capId " + 99).equals(msg),
          "msg=" + msg);
    }
  }

  public static void main(String[] args) throws InterruptedException {
    failures = 0;
    checkTracedParity(3, 100);
    checkTracedParity(11, 100);
    checkPongTwin(3, 200);
    checkPongTwin(11, 200);
    checkRingTwin(5, 200, 8);
    checkRingTwin(17, 200, 8);
    checkTryOps(false);
    checkTryOps(true);
    checkFifoCancel();
    checkStaleWakeNoop();
    checkThrowToStillWins();
    checkRetryWakeBatch();
    checkContendedHammer();
    checkPostToOwnerLockedDiagnostics();
    if (failures != 0) {
      System.exit(1);
    }
    System.out.println("ok slot1:quiet-steps " + quietOk);
    System.out.println("slot1-mvar-single-lock-sub2x-cases ok");
  }
}
