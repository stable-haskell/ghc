// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.util.ArrayList;
import java.util.Collections;
import java.util.List;
import java.util.concurrent.CountDownLatch;
import java.util.concurrent.atomic.AtomicReference;

/**
 * Episode-threading check for the contended MVar 1-to-1 hand-off (perf slice
 * for the strict-alternation hand-off shape: every hop parks one fiber and
 * hands off to it under the threaded episode).
 *
 * <p>Regression (fails before the slice): the observed-word overloads
 * ({@code ensureContendedLocked(Object)} and the {@code known} episode of
 * {@code parkLocked}, see Note [Contended Episode Threading] in {@link
 * MVar}) exist and every contended slow path threads its witnessed word
 * through them instead of re-reading the volatile cell. The Python triad
 * pins the marker; this harness pins the protocol the threading must
 * preserve.
 *
 * <p>Positive (+): strict-alternation two-cell and token-ring twins move
 * exact integers through real parks, waiter hand-offs
 * ({@code putIntoEmptyLocked} / {@code wakePutterLocked}) and bypass wakes
 * ({@code postHandoffWakeLocked}) with an empty owner inbox (zero
 * {@code MessageHandOffComplete} fallback); the waiter census stays steady
 * across a full twin after warmup with no overflow deque (zero per-hop
 * queue-node churn); strict FIFO wake order; {@code forkConfigured}
 * plumbing (distinct ids/handles, mask inheritance, FIFO enqueue);
 * {@code readMVar#} hit/miss exactness on flat and contended cells.
 *
 * <p>Negative (-): empty {@code tryTake} misses with flag 0 and no park;
 * full {@code tryPutDirect} refuses with flag 0 and the value intact;
 * unknown/double cancel is LOST/false with no counter movement; a stale
 * wake token is a pure no-op; a cancelled park leaves a reusable cell.
 *
 * <p>Stress (JMM/concurrency): a multi-thread {@code tryPutDirect} /
 * {@code tryTake} hammer across real OS threads conserves every value
 * exactly once and quiesces (release/acquire payload publication,
 * CAS-guarded episode installs, no lost or duplicate wakeups); a
 * cancel-vs-handoff race retires exactly one outcome with a reusable cell.
 * No timing assertions.
 */
public final class MVarHandoffEpisodeOptCheck {
  private MVarHandoffEpisodeOptCheck() {}

  private static int failures;
  private static int quietOk;

  private static void check(String name, boolean ok, String detail) {
    System.out.println((ok ? "ok " : "FAIL ") + name + (ok ? "" : ": " + detail));
    if (!ok) {
      failures++;
    }
  }

  /**
   * Hot per-hop check: silent on success (twins pump thousands of hops; the
   * per-twin finals below carry the loud evidence), loud on failure.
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
        check("epopt:pump-close", false, e.toString());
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
    qcheck("epopt:dispatch", f == expect, "got=" + (f == null ? "null" : f.id));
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
    check("epopt:handoff-type", false, String.valueOf(v));
    throw new IllegalStateException("non-integer handoff: " + v);
  }

  private static void putStep(Pump p, Fiber w, MVar mv, int v, boolean syncFast) {
    p.cap.dispatchingFiber = w;
    if (syncFast) {
      boolean hit = mv.tryPutSyncFast(w, Integer.valueOf(v));
      qcheck("epopt:put-fast", hit, "v=" + v);
      if (!hit) {
        throw new IllegalStateException("sync-fast put missed");
      }
    } else {
      w.r[1] = Integer.valueOf(v);
      int st = mv.put(w);
      qcheck("epopt:put", st == Abi.CONTINUE, "v=" + v);
      if (st != Abi.CONTINUE) {
        throw new IllegalStateException("put failed");
      }
    }
    qcheck("epopt:inbox-quiet", p.cap.inbox.isEmpty(), "fallback allocated on hot path");
  }

  private static void parkStep(Pump p, Fiber w, MVar mv) {
    p.cap.dispatchingFiber = w;
    int st = mv.take(w);
    qcheck("epopt:park", st == Abi.BLOCK && w.blockedOn == mv, "state=" + w.state);
    if (st != Abi.BLOCK) {
      throw new IllegalStateException("take did not park");
    }
  }

  // ------------------------------------------------------- two-cell twin

  /**
   * Strict-alternation two-cell twin: {@code W1: take(a); put(b, v+1)}
   * alternates with {@code W2: take(b); put(a, v+1)}. After {@code rounds}
   * rounds the woken {@code W1} holds exactly {@code seed + 2 * rounds}.
   * Every hop parks one fiber and hands off to it under the threaded
   * episode (no volatile re-read on the hysteresis reset or the wrap
   * entry).
   */
  private static void checkPongTwin(int seed, int rounds, boolean syncFast) {
    String tag = "epopt:pong-seed" + seed + (syncFast ? "-fast" : "-put");
    try (Pump p = new Pump()) {
      MVar a = new MVar();
      MVar b = new MVar();
      Fiber w1 = parkedFiber(p);
      Fiber w2 = parkedFiber(p);
      parkStep(p, w1, a);
      parkStep(p, w2, b);
      // Seed: hands off to W1 (mirrors the parent's initial putMVar).
      putStep(p, p.main, a, seed, false);
      qcheck(tag + "-seeded",
          w1.state == FiberState.READY && handoffValue(w1) == seed, "");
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
        qcheck(tag + "-round", handoffValue(w1) == expect,
            "r=" + r + " got=" + handoffValue(w1));
      }
      check(tag + "-final", handoffValue(w1) == seed + 2 * rounds,
          "got=" + handoffValue(w1));
      check(tag + "-empty", a.isEmpty() && b.isEmpty(), "");
      check(tag + "-waiters", a.waiters() == 0 && b.waiters() == 1,
          "a=" + a.waiters() + " b=" + b.waiters());
      check(tag + "-inbox", p.cap.inbox.isEmpty(), "");
    }
  }

  // ------------------------------------------------------- token-ring twin

  /**
   * Token-ring twin: one token traverses {@code k} MVars; hop {@code h} is
   * run by fiber {@code h % k}, which puts {@code v + 1} into the next MVar
   * (handing off to the next waiter) and re-parks on its own. After {@code
   * hops} hops the woken fiber holds exactly {@code seed + hops}.
   */
  private static void checkRingTwin(int seed, int hops, int k, boolean syncFast) {
    String tag = "epopt:ring-seed" + seed + (syncFast ? "-fast" : "-put");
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
        qcheck(tag + "-hop", handoffValue(ws[j]) == expect,
            "h=" + h + " got=" + handoffValue(ws[j]));
      }
      int last = hops % k;
      check(tag + "-final", handoffValue(ws[last]) == seed + hops,
          "got=" + handoffValue(ws[last]));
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

  // ------------------------------------------------------- allocation census

  /** Steady-state alternation must not grow the waiter census (zero per-hop alloc). */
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
      // Puts carry the handoff value + 1, so the final is exactly
      // 2 * (warmup + measured) rounds: value conservation pins the
      // threaded hand-off end to end.
      for (int r = 0; r < 50; r++) {
        dispatch(p, w1);
        putStep(p, w1, b, handoffValue(w1) + 1, false);
        parkStep(p, w1, a);
        dispatch(p, w2);
        putStep(p, w2, a, handoffValue(w2) + 1, false);
        parkStep(p, w2, b);
      }
      long before = MVar.waiterAllocations();
      for (int r = 0; r < 200; r++) {
        dispatch(p, w1);
        putStep(p, w1, b, handoffValue(w1) + 1, false);
        parkStep(p, w1, a);
        dispatch(p, w2);
        putStep(p, w2, a, handoffValue(w2) + 1, false);
        parkStep(p, w2, b);
      }
      long after = MVar.waiterAllocations();
      check("epopt:alloc-steady", after == before, "before=" + before + " after=" + after);
      check("epopt:no-overflow-deque",
          !a.hasOverflowDequeForTest() && !b.hasOverflowDequeForTest(), "");
      check("epopt:census-exact-final", handoffValue(w1) == 2 * (50 + 200),
          "got=" + handoffValue(w1));
    }
  }

  // ------------------------------------------------------- FIFO order

  /** Three takers park in order; three puts must wake them head-first. */
  private static void checkFifo3(boolean syncFast) {
    String tag = "epopt:fifo3" + (syncFast ? "-fast" : "-put");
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
          qcheck(tag + "-put", mv.tryPutSyncFast(putter, vals[i]), "");
        } else {
          putter.r[1] = vals[i];
          qcheck(tag + "-put", mv.put(putter) == Abi.CONTINUE, "");
        }
        Object got = ts[i].readHandoffRef(0);
        check(tag + "-order[" + i + "]", vals[i].equals(got), "got=" + got);
      }
      check(tag + "-drained", mv.waiters() == 0 && mv.isEmpty(), "");
      check(tag + "-inbox", p.cap.inbox.isEmpty(), "");
    }
  }

  // ------------------------------------------------------- fork plumbing

  private static final class SpawnProbe extends Code {
    @Override
    public int run(int label, Fiber fiber) {
      return Abi.DONE;
    }

    @Override
    public Info info(int label) {
      if (label != 0) {
        throw new IllegalArgumentException("epopt child label " + label);
      }
      return SPAWN_ENTRY;
    }
  }

  private static final Info SPAWN_ENTRY = Info.blockWithFormal(
      new SpawnProbe(), 0, Abi.FUNCTION, "<epopt-spawn-child>", 0, 1, 1, 0, 0);

  /**
   * {@code forkIO#} scheduler plumbing (one bulk spawn, as in ring setup):
   * two children publish with distinct ids and canonical holders, inherit
   * the parent mask, land on the parent capability in FIFO order, and join
   * through MVar done flags with exact values.
   */
  private static void checkForkJoin() {
    try (Pump p = new Pump()) {
      Fiber c1 = p.sched.forkConfigured(p.main, SPAWN_ENTRY, "act1", 0, false);
      Fiber c2 = p.sched.forkConfigured(p.main, SPAWN_ENTRY, "act2", 0, false);
      check("epopt:fork-distinct-id", c1.id != c2.id && c1.id != p.main.id,
          "c1=" + c1.id + " c2=" + c2.id);
      check("epopt:fork-distinct-holder",
          c1.threadId != c2.threadId && c1.threadId.id == c1.id
              && c2.threadId.id == c2.id,
          "");
      check("epopt:fork-mask", c1.mask == p.main.mask && c2.mask == p.main.mask, "");
      check("epopt:fork-cap", c1.capId == 0 && c2.capId == 0
          && !c1.capabilityLocked && !c2.capabilityLocked, "");
      Fiber d1 = p.sched.takeNext(p.cap);
      Fiber d2 = p.sched.takeNext(p.cap);
      check("epopt:fork-fifo", d1 == c1 && d2 == c2, "");
      MVar done1 = new MVar();
      MVar done2 = new MVar();
      Fiber w1 = parkedFiber(p);
      Fiber w2 = parkedFiber(p);
      check("epopt:fork-join-park1", done1.take(w1) == Abi.BLOCK, "");
      check("epopt:fork-join-park2", done2.take(w2) == Abi.BLOCK, "");
      // Fork children start unmounted (zero scratch); mount each on the
      // capability before staging its put payload, sequentially, exactly
      // like the dispatcher mount at dispatch entry.
      p.cap.dispatchingFiber = d1;
      d1.mount(p.cap);
      d1.r[1] = Integer.valueOf(7);
      check("epopt:fork-join-put1", done1.put(d1) == Abi.CONTINUE, "");
      p.cap.dispatchingFiber = d2;
      d2.mount(p.cap);
      d2.r[1] = Integer.valueOf(8);
      check("epopt:fork-join-put2", done2.put(d2) == Abi.CONTINUE, "");
      check("epopt:fork-join-exact",
          w1.state == FiberState.READY && handoffValue(w1) == 7
              && w2.state == FiberState.READY && handoffValue(w2) == 8, "");
      check("epopt:fork-join-inbox", p.cap.inbox.isEmpty(), "");
    }
  }

  // ------------------------------------------------------- readMVar legs

  /**
   * {@code readMVar#} exactness on flat and contended cells: a FULL read
   * observes without consuming; an EMPTY read parks; a contended FULL read
   * with a queued putter delivers without disturbing the refill.
   */
  private static void checkReadLegs() {
    try (Pump p = new Pump()) {
      MVar mv = new MVar();
      Fiber r = parkedFiber(p);
      p.cap.dispatchingFiber = r;
      check("epopt:read-empty-park", mv.read(r) == Abi.BLOCK && r.blockedOn == mv, "");
      check("epopt:read-empty-cancel", mv.cancel(r) && mv.waiters() == 0, "");
      Fiber w = parkedFiber(p);
      w.r[1] = Integer.valueOf(42);
      p.cap.dispatchingFiber = w;
      check("epopt:read-fill", mv.put(w) == Abi.CONTINUE && mv.isFull(), "");
      p.cap.dispatchingFiber = r;
      check("epopt:read-hit",
          mv.read(r) == Abi.CONTINUE && Integer.valueOf(42).equals(r.r[0])
              && mv.isFull(),
          "got=" + r.r[0]);
      if (FAST) {
        p.cap.dispatchingFiber = r;
        check("epopt:read-sync-hit", Integer.valueOf(42).equals(mv.tryReadSyncFast(r)), "");
      }
      Fiber putter = parkedFiber(p);
      putter.r[1] = Integer.valueOf(43);
      p.cap.dispatchingFiber = putter;
      check("epopt:read-park-putter", mv.put(putter) == Abi.BLOCK, "");
      p.cap.dispatchingFiber = r;
      check("epopt:read-contended-hit",
          mv.read(r) == Abi.CONTINUE && Integer.valueOf(42).equals(r.r[0])
              && mv.isFull() && mv.waiters() == 1,
          "got=" + r.r[0] + " waiters=" + mv.waiters());
      p.cap.dispatchingFiber = w;
      check("epopt:read-take-refills",
          mv.take(w) == Abi.CONTINUE && Integer.valueOf(42).equals(w.r[0])
              && mv.isFull(),
          "got=" + w.r[0]);
      check("epopt:read-putter-ready", putter.state == FiberState.READY, "" + putter.state);
      p.cap.dispatchingFiber = putter;
      check("epopt:read-refill-value",
          mv.take(putter) == Abi.CONTINUE
              && Integer.valueOf(43).equals(putter.r[0]) && mv.isEmpty(),
          "got=" + putter.r[0]);
      check("epopt:read-inbox", p.cap.inbox.isEmpty(), "");
    }
  }

  // ------------------------------------------------------- negatives

  private static void checkNegatives() {
    try (Pump p = new Pump()) {
      MVar mv = new MVar();
      Fiber f = parkedFiber(p);
      check("epopt:neg-tryTake-empty",
          mv.tryTake(f) == Abi.CONTINUE && f.w[0] == 0L
              && f.state == FiberState.RUNNING && f.blockedOn == null
              && mv.isEmpty(),
          "state=" + f.state);
      if (FAST) {
        check("epopt:neg-syncTake-empty", mv.tryTakeSyncFast(f) == MVar.FAST_MISS, "");
      }
      f.r[1] = "keep";
      check("epopt:neg-fill", mv.tryPutDirect(f, "keep") == 1L && mv.isFull(), "");
      check("epopt:neg-tryPutDirect-full",
          mv.tryPutDirect(f, "clobber") == 0L && mv.isFull(), "");
      if (FAST) {
        check("epopt:neg-syncPut-full", !mv.tryPutSyncFast(f, "clobber") && mv.isFull(), "");
      }
      check("epopt:neg-full-intact",
          mv.tryTake(f) == Abi.CONTINUE && f.w[0] == 1L && "keep".equals(f.r[0]), "");
      Fiber t = parkedFiber(p);
      check("epopt:neg-park", mv.take(t) == Abi.BLOCK && t.blockedOn == mv, "");
      Object token = t.waitToken;
      check("epopt:neg-token", token != null, "");
      check("epopt:neg-cancel", mv.cancel(t) && t.state == FiberState.READY
          && t.blockedOn == null && mv.waiters() == 0, "");
      check("epopt:neg-double-cancel", !mv.cancel(t), "");
      check("epopt:neg-cancel-token-lost",
          mv.cancel(t, token) == CancelResult.LOST, "");
      t.r[1] = "after";
      check("epopt:neg-reuse",
          mv.put(t) == Abi.CONTINUE && mv.isFull()
              && mv.take(t) == Abi.CONTINUE && "after".equals(t.r[0]), "");
      Fiber u = parkedFiber(p);
      check("epopt:neg-stale-park", mv.take(u) == Abi.BLOCK, "");
      Object stale = u.waitToken;
      check("epopt:neg-stale-cancel", mv.cancel(u), "");
      p.cap.dispatchingFiber = p.main;
      p.sched.postHandoffWake(u, stale);
      p.cap.drainInbox();
      check("epopt:neg-stale-noop",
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
      check("epopt:throwto-park",
          mv.take(taker) == Abi.BLOCK && taker.blockedOn == mv, "");
      Fiber sender = parkedFiber(p);
      String res = p.sched.throwTo(sender, taker,
          new HsException(HsException.USER, "epopt-handoff"));
      check("epopt:throwto-delivered", "delivered".equals(res), "res=" + res);
      check("epopt:throwto-unlinked",
          mv.waiters() == 0 && taker.blockedOn == null, "waiters=" + mv.waiters());
      check("epopt:throwto-ready", taker.state == FiberState.READY, "" + taker.state);
      Fiber putter = parkedFiber(p);
      putter.r[1] = "after-throw";
      check("epopt:throwto-reuse",
          mv.put(putter) == Abi.CONTINUE && mv.isFull()
              && mv.take(putter) == Abi.CONTINUE
              && "after-throw".equals(putter.r[0]), "");
      check("epopt:throwto-inbox", p.cap.inbox.isEmpty(), "");
    }
  }

  // ------------------------------------------------------- JMM hammer

  private static Fiber bareFiber() {
    return new Fiber(50_000, 1 << 16, false);
  }

  private static void joinGuarded(Thread t, String name) throws InterruptedException {
    t.join(120_000);
    check("epopt:" + name + "-joins", !t.isAlive(), "thread still alive after 120s");
  }

  /**
   * Multi-thread {@code tryPutDirect} / {@code tryTake} hammer across real
   * OS threads with bare fibers: every value must arrive exactly once and
   * the cell must quiesce. Exercises the threaded wrap entry
   * ({@code ensureContendedLocked(Object)}) under real install races — a
   * stale witnessed word must still converge through the CAS guard — plus
   * release/acquire payload publication across threads.
   */
  private static void checkHammer() throws InterruptedException {
    RtsSwitchPoints.resetForTests();
    final MVar mv = new MVar();
    final int producers = 3;
    final int perProducer = 2_000;
    final int total = producers * perProducer;
    final List<Integer> received = Collections.synchronizedList(new ArrayList<>(total));
    final AtomicReference<Throwable> err = new AtomicReference<>();
    final CountDownLatch gate = new CountDownLatch(1);
    List<Thread> threads = new ArrayList<>();
    for (int k = 0; k < producers; k++) {
      final int base = k * perProducer;
      Thread t = new Thread(
          () -> {
            try {
              gate.await();
              Fiber f = bareFiber();
              for (int i = 0; i < perProducer; i++) {
                Integer v = Integer.valueOf(base + i);
                while (mv.tryPutDirect(f, v) != 1L) {
                  Thread.yield();
                }
              }
            } catch (Throwable th) {
              err.compareAndSet(null, th);
            }
          },
          "epopt-produce" + k);
      threads.add(t);
      Thread c = new Thread(
          () -> {
            try {
              gate.await();
              Fiber f = bareFiber();
              for (int i = 0; i < perProducer; i++) {
                for (;;) {
                  mv.tryTake(f);
                  if (f.w[0] == 1L) {
                    break;
                  }
                  Thread.yield();
                }
                received.add((Integer) f.r[0]);
              }
            } catch (Throwable th) {
              err.compareAndSet(null, th);
            }
          },
          "epopt-consume" + k);
      threads.add(c);
    }
    for (Thread t : threads) {
      t.start();
    }
    gate.countDown();
    for (Thread t : threads) {
      joinGuarded(t, "hammer-" + t.getName());
    }
    check("epopt:hammer-noError", err.get() == null,
        err.get() == null ? "" : err.get().toString());
    check("epopt:hammer-count", received.size() == total, "got=" + received.size());
    boolean[] seen = new boolean[total];
    boolean dup = false;
    for (int v : received) {
      if (v < 0 || v >= total || seen[v]) {
        dup = true;
        break;
      }
      seen[v] = true;
    }
    boolean all = !dup;
    for (int i = 0; all && i < total; i++) {
      all = seen[i];
    }
    check("epopt:hammer-exactlyOnce", all, "dup=" + dup);
    check("epopt:hammer-quiescent", mv.isEmpty() && mv.waiters() == 0,
        "waiters=" + mv.waiters());
  }

  /**
   * Cancel-vs-handoff race: a parked taker is cancelled from a second OS
   * thread while the owner puts. Exactly one outcome must retire (handoff
   * with the value, or cancel with a FULL cell) and the cell stays reusable
   * — the threaded hysteresis reset runs identically on both outcomes.
   */
  private static void checkCancelRace() throws InterruptedException {
    for (int round = 0; round < 200; round++) {
      Pump p = new Pump();
      MVar mv = new MVar();
      Fiber taker = parkedFiber(p);
      p.cap.dispatchingFiber = taker;
      if (mv.take(taker) != Abi.BLOCK) {
        check("epopt:cancel-race-park", false, "round=" + round);
        p.close();
        return;
      }
      Fiber putter = parkedFiber(p);
      putter.r[1] = Integer.valueOf(round);
      CountDownLatch gate = new CountDownLatch(1);
      AtomicReference<Throwable> err = new AtomicReference<>();
      Thread canceller = new Thread(
          () -> {
            try {
              gate.await();
              mv.cancel(taker);
            } catch (Throwable th) {
              err.compareAndSet(null, th);
            }
          },
          "epopt-cancel-race");
      canceller.start();
      p.cap.dispatchingFiber = putter;
      gate.countDown();
      int st = mv.put(putter);
      canceller.join(120_000);
      if (err.get() != null) {
        check("epopt:cancel-race-noError", false, err.get().toString());
        p.close();
        return;
      }
      qcheck("epopt:cancel-race-joined", !canceller.isAlive(), "round=" + round);
      check("epopt:cancel-race-put", st == Abi.CONTINUE, "round=" + round + " st=" + st);
      if (Integer.valueOf(round).equals(taker.readHandoffRef(0))
          && taker.blockedOn == null) {
        // Put won: taker was handed the value; cancel lost.
        qcheck("epopt:cancel-race-handoff",
            taker.state == FiberState.READY && mv.waiters() == 0,
            "round=" + round + " state=" + taker.state);
      } else {
        // Cancel won: the put published FULL; the value is still exact.
        qcheck("epopt:cancel-race-cancelled",
            taker.state == FiberState.READY && taker.blockedOn == null
                && mv.isFull() && mv.waiters() == 0,
            "round=" + round + " state=" + taker.state);
        Fiber drain = parkedFiber(p);
        p.cap.dispatchingFiber = drain;
        qcheck("epopt:cancel-race-drain",
            mv.take(drain) == Abi.CONTINUE
                && Integer.valueOf(round).equals(drain.r[0]) && mv.isEmpty(),
            "round=" + round);
      }
      // The cell is reusable either way.
      putter.r[1] = "reuse";
      p.cap.dispatchingFiber = putter;
      qcheck("epopt:cancel-race-reusable",
          mv.put(putter) == Abi.CONTINUE && mv.isFull(), "round=" + round);
      p.close();
    }
    check("epopt:cancel-race-done", true, "");
  }

  public static void main(String[] args) throws Exception {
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
    checkFifo3(false);
    checkFifo3(true);
    checkAllocSteady();
    checkForkJoin();
    checkReadLegs();
    checkNegatives();
    checkThrowTo();
    checkHammer();
    checkCancelRace();
    if (failures != 0) {
      System.exit(1);
    }
    System.out.println("ok epopt:quiet-steps " + quietOk);
    System.out.println("mvar-handoff-episode-opt-cases ok");
  }
}
