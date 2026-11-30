// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.io.DataInputStream;
import java.io.InputStream;
import java.nio.charset.StandardCharsets;
import java.util.ArrayList;
import java.util.HashMap;
import java.util.List;
import java.util.Map;

/**
 * Wave 29AX single-capability concurrency, STM 2-TVar reuse, MVar
 * ring/ping-pong, and async/timeout fast-path regression.
 *
 * <p>Functional assertions only (no timing): STM 1/2/3+ TVar
 * commit/conflict/retry/orElse/cancel plus pooled-transaction closure
 * release (INV-HEAP-002), MVar ping-pong/ring/readers/async-throwTo-unlink
 * plus multi-capability handoff safety, single-capability and
 * multi-capability scheduler handoff, timer-park throwTo cancel (the
 * timeout-cancel analog), and bytecode {@code Code} length budgets
 * ({@code < 250} hot STM entries for C2/Graal inlining, {@code < 325}
 * handoff/async entries under {@code FreqInlineSize}).
 */
public final class Wave29AXConcurrencyAndCancelSub2xCheck {
  private Wave29AXConcurrencyAndCancelSub2xCheck() {}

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

  public static void main(String[] args) throws Exception {
    // Fast-runtime flags engage the fused single-cap paths under test
    // (direct handoff-wake bypass, throwTo direct delivery). Contained:
    // every check in this repo runs in its own JVM.
    String prevFast = System.getProperty("ghcjvm.fastRuntime");
    System.setProperty("ghcjvm.fastRuntime", "true");
    try {
      RtsSwitchPoints.resetForTests();
      stmOneTwoThreeTVar();
      stmConflictAbort();
      stmRetryWake();
      stmOrElse();
      stmCancelClears();
      stmPoolRetainsNothing();
      stmSingleCapMounted();
      mvarPingPongSingleCap();
      mvarRingSingleCap();
      mvarReaders();
      mvarThrowToUnlinkStandalone();
      schedulerThrowToMVarDelivered();
      timerThrowToCancel();
      // Creates a 2-capability scheduler (ends single-capability
      // speculation): keep last among the runtime sections.
      mvarTwoCapHandoff();
      checkBytecodeBudgets();
    } finally {
      if (prevFast == null) {
        System.clearProperty("ghcjvm.fastRuntime");
      } else {
        System.setProperty("ghcjvm.fastRuntime", prevFast);
      }
    }
    if (!FAILURES.isEmpty()) {
      System.out.println("failed: " + FAILURES);
      System.exit(1);
    }
    System.out.println("wave29ax-concurrency-and-cancel-sub2x-cases " + passed);
  }

  private static Fiber bareFiber() {
    return new Fiber(Abi.DEFAULT_FUEL, 256, false);
  }

  // ------------------------------------------------------------ STM: 1/2/3+

  private static void stmOneTwoThreeTVar() {
    // 1-TVar read-write commit.
    TVar solo = new TVar(1L, StmTxn.NO_TRACE);
    StmTxn one = new StmTxn(StmTxn.NO_TRACE);
    check("1tvar read", Long.valueOf(1L).equals(one.read(solo)), "v=" + one.read(solo));
    one.write(solo, 2L);
    check("1tvar commits", one.finish(bareFiber(), false) == StmTxn.Outcome.COMMITTED, "commit");
    StmTxn oneRe = new StmTxn(StmTxn.NO_TRACE);
    check("1tvar visible", Long.valueOf(2L).equals(oneRe.read(solo))
        && oneRe.finish(bareFiber(), false) == StmTxn.Outcome.COMMITTED, "reread");
    // 2-TVar conservation over single-threaded transfers (the bank shape).
    TVar from = new TVar(1000L, StmTxn.NO_TRACE);
    TVar to = new TVar(0L, StmTxn.NO_TRACE);
    boolean allCommitted = true;
    for (int i = 0; i < 500; i++) {
      StmTxn txn = new StmTxn(StmTxn.NO_TRACE);
      long va = (Long) txn.read(from);
      long vb = (Long) txn.read(to);
      txn.write(from, va - 1);
      txn.write(to, vb + 1);
      if (txn.finish(bareFiber(), false) != StmTxn.Outcome.COMMITTED) {
        allCommitted = false;
        break;
      }
    }
    check("2tvar 500 transfers commit", allCommitted, "uncontended commit failed");
    StmTxn q = new StmTxn(StmTxn.NO_TRACE);
    long fa = (Long) q.read(from);
    long ta = (Long) q.read(to);
    check("2tvar conservation", q.finish(bareFiber(), false) == StmTxn.Outcome.COMMITTED
        && fa == 500L && ta == 500L, "from=" + fa + " to=" + ta);
    // 3-TVar commit stays on the general inline path.
    TVar a = new TVar(1L, StmTxn.NO_TRACE);
    TVar b = new TVar(2L, StmTxn.NO_TRACE);
    TVar cc = new TVar(3L, StmTxn.NO_TRACE);
    StmTxn three = new StmTxn(StmTxn.NO_TRACE);
    three.read(a);
    three.read(b);
    three.read(cc);
    three.write(a, 10L);
    three.write(cc, 30L);
    check("3tvar commits", three.finish(bareFiber(), false) == StmTxn.Outcome.COMMITTED, "3tvar");
    // Traced 2-TVar commit rides the general path (same contract, observed).
    List<String> trace = new ArrayList<>();
    TVar x0 = new TVar(5L, trace);
    TVar x1 = new TVar(6L, trace);
    StmTxn t = new StmTxn(trace);
    t.read(x0);
    t.read(x1);
    t.write(x0, 7L);
    t.write(x1, 8L);
    check("2tvar traced commits", t.finish(bareFiber(), false) == StmTxn.Outcome.COMMITTED,
        "traced 2-tvar failed");
    check("2tvar traced event", trace.contains("stm-commit"), trace.toString());
    // 5-TVar overflow commit.
    TVar d = new TVar(4L, StmTxn.NO_TRACE);
    TVar e = new TVar(5L, StmTxn.NO_TRACE);
    StmTxn five = new StmTxn(StmTxn.NO_TRACE);
    five.read(a);
    five.read(b);
    five.read(cc);
    five.read(d);
    five.read(e);
    five.write(e, 50L);
    check("5tvar overflow commits", five.finish(bareFiber(), false) == StmTxn.Outcome.COMMITTED,
        "5tvar");
  }

  private static void stmConflictAbort() {
    TVar t0 = new TVar(0L, StmTxn.NO_TRACE);
    TVar t1 = new TVar(100L, StmTxn.NO_TRACE);
    StmTxn stale = new StmTxn(StmTxn.NO_TRACE);
    stale.read(t0);
    stale.read(t1);
    // Racing commit bumps t0; the stale 2-TVar transaction must abort with
    // neither slot published (atomicity: t1 keeps its value too).
    StmTxn bump = new StmTxn(StmTxn.NO_TRACE);
    bump.write(t0, 1L);
    check("race commits", bump.finish(bareFiber(), false) == StmTxn.Outcome.COMMITTED, "bump");
    check("stale 2tvar aborts",
        stale.finish(bareFiber(), false) == StmTxn.Outcome.ABORTED, "expected ABORTED");
    StmTxn re = new StmTxn(StmTxn.NO_TRACE);
    long v0 = (Long) re.read(t0);
    long v1 = (Long) re.read(t1);
    check("abort published nothing", re.finish(bareFiber(), false) == StmTxn.Outcome.COMMITTED
        && v0 == 1L && v1 == 100L, "t0=" + v0 + " t1=" + v1);
    // Single-write conflict on the general path.
    TVar g0 = new TVar(0L, StmTxn.NO_TRACE);
    TVar g1 = new TVar(0L, StmTxn.NO_TRACE);
    TVar g2 = new TVar(0L, StmTxn.NO_TRACE);
    StmTxn stale3 = new StmTxn(StmTxn.NO_TRACE);
    stale3.read(g0);
    stale3.read(g1);
    stale3.read(g2);
    StmTxn bump3 = new StmTxn(StmTxn.NO_TRACE);
    bump3.write(g1, 9L);
    check("race3 commits", bump3.finish(bareFiber(), false) == StmTxn.Outcome.COMMITTED, "bump3");
    check("stale 3tvar aborts",
        stale3.finish(bareFiber(), false) == StmTxn.Outcome.ABORTED, "expected ABORTED");
  }

  private static void stmRetryWake() {
    TVar t0 = new TVar(0L, StmTxn.NO_TRACE);
    TVar t1 = new TVar(0L, StmTxn.NO_TRACE);
    // 1-TVar retry park + single-writer wake.
    TVar single = new TVar(0L, StmTxn.NO_TRACE);
    Fiber solo = bareFiber();
    StmTxn park1 = new StmTxn(StmTxn.NO_TRACE);
    park1.read(single);
    check("1tvar park retries", park1.finish(solo, true) == StmTxn.Outcome.RETRY, "park1");
    check("1tvar park blocks", solo.state == FiberState.BLOCKED, "state=" + solo.state);
    StmTxn wake1 = new StmTxn(StmTxn.NO_TRACE);
    wake1.write(single, 5L);
    check("1tvar waker commits", wake1.finish(bareFiber(), false) == StmTxn.Outcome.COMMITTED,
        "wake1");
    StmTxn again1 = new StmTxn(StmTxn.NO_TRACE);
    check("1tvar wake visible", Long.valueOf(5L).equals(again1.read(single))
        && again1.finish(bareFiber(), false) == StmTxn.Outcome.COMMITTED, "reread");
    // 2-TVar park: RETRY with one canonical edge per TVar.
    Fiber waiter = bareFiber();
    StmTxn park = new StmTxn(StmTxn.NO_TRACE);
    park.read(t0);
    park.read(t1);
    check("2tvar park retries", park.finish(waiter, true) == StmTxn.Outcome.RETRY, "park");
    check("2tvar park blocks", waiter.state == FiberState.BLOCKED, "state=" + waiter.state);
    check("2tvar park watches", waiter.stmWatchTokens != null && waiter.stmWatchTokens.size() == 2,
        "watches=" + (waiter.stmWatchTokens == null ? -1 : waiter.stmWatchTokens.size()));
    WaitEdge canonical = waiter.stmWatchTokens.get(0).edge;
    Fiber writer = bareFiber();
    StmTxn w = new StmTxn(StmTxn.NO_TRACE);
    w.write(t0, 1L);
    check("waker commits", w.finish(writer, false) == StmTxn.Outcome.COMMITTED, "waker");
    check("wake claims edge", canonical.state() == WaitEdge.State.AWAKE,
        "edge=" + canonical.state());
    check("wake clears watches", waiter.stmWatchTokens.isEmpty(), "watches retained");
    StmTxn again = new StmTxn(StmTxn.NO_TRACE);
    long nv = (Long) again.read(t0);
    check("wake visible on re-run", again.finish(bareFiber(), false) == StmTxn.Outcome.COMMITTED
        && nv == 1L, "v=" + nv);
  }

  private static void stmOrElse() {
    TVar empty = new TVar(0L, StmTxn.NO_TRACE);
    TVar full = new TVar(10L, StmTxn.NO_TRACE);
    Fiber f = bareFiber();
    Object[] picked = new Object[1];
    StmTxn.Outcome out =
        Stm.orElse(
            f,
            StmTxn.NO_TRACE,
            l -> {
              long e = (Long) l.read(empty);
              if (e <= 0) {
                Stm.retry();
              }
              picked[0] = e;
            },
            r -> picked[0] = r.read(full));
    check("orElse picks live branch", out == StmTxn.Outcome.COMMITTED
        && Long.valueOf(10L).equals(picked[0]), "out=" + out + " picked=" + picked[0]);
    // Both branches retry: the union parks.
    Fiber both = bareFiber();
    StmTxn.Outcome out2 =
        Stm.orElse(
            both,
            StmTxn.NO_TRACE,
            l -> {
              l.read(empty);
              Stm.retry();
            },
            r -> {
              r.read(full);
              r.write(full, 11L);
              Stm.retry();
            });
    check("orElse both-retry parks", out2 == StmTxn.Outcome.RETRY, "out=" + out2);
    check("orElse park blocks", both.state == FiberState.BLOCKED, "state=" + both.state);
    check("orElse park watches", both.stmWatchTokens != null && !both.stmWatchTokens.isEmpty(),
        "no watches");
    Stm.cancel(both);
    check("orElse cancel clears", both.stmWatchTokens.isEmpty() && both.blockedOn == null
        && both.state == FiberState.READY, "state=" + both.state);
  }

  private static void stmCancelClears() {
    TVar t0 = new TVar(0L, StmTxn.NO_TRACE);
    TVar t1 = new TVar(0L, StmTxn.NO_TRACE);
    Fiber waiter = bareFiber();
    StmTxn park = new StmTxn(StmTxn.NO_TRACE);
    park.read(t0);
    park.read(t1);
    check("cancel park retries", park.finish(waiter, true) == StmTxn.Outcome.RETRY, "park");
    Stm.cancel(waiter);
    check("cancel clears watches", waiter.stmWatchTokens.isEmpty(), "watches retained");
    check("cancel unparks", waiter.blockedOn == null && waiter.waitToken == null
        && waiter.state == FiberState.READY, "state=" + waiter.state);
    check("cancel unlinks queues", !t0.hasWatchers() && !t1.hasWatchers(), "watchers remain");
    // Cancel with nothing parked is a no-op.
    Fiber idle = bareFiber();
    Stm.cancel(idle);
    check("cancel idle noop", idle.state == FiberState.RUNNING && idle.blockedOn == null,
        "state=" + idle.state);
  }

  private static void stmPoolRetainsNothing() {
    // Pooled root reuse stays zero-alloc and scrubbed (INV-HEAP-002): after
    // a 5-TVar commit (reusable flat scratch) the cached transaction holds
    // no TVar and the scratch holds no reference.
    Fiber f = bareFiber();
    TVar[] bank = new TVar[5];
    for (int i = 0; i < bank.length; i++) {
      bank[i] = new TVar((long) i, StmTxn.NO_TRACE);
    }
    StmTxn txn = StmTxn.acquire(f, StmTxn.NO_TRACE);
    for (TVar tv : bank) {
      txn.read(tv);
    }
    txn.write(bank[4], 44L);
    check("pool 5tvar commits", txn.finish(f, false) == StmTxn.Outcome.COMMITTED, "commit");
    StmTxn pooled = f.stmTxnCache;
    check("pool caches root", pooled != null, "no cached txn");
    check("pool log scrubbed", pooled.readsSnapshot().isEmpty()
        && pooled.writesSnapshot().isEmpty(), "log retained");
    check("pool scratch released", !pooled.flatScratchRetainedForTest(), "scratch retains TVar");
    // Reuse stays allocation-free in shape: a 2-TVar commit over the same
    // pooled root commits and re-caches clean.
    StmTxn txn2 = StmTxn.acquire(f, StmTxn.NO_TRACE);
    check("pool reuses root", txn2 == pooled, "fresh txn allocated");
    txn2.read(bank[0]);
    txn2.read(bank[1]);
    txn2.write(bank[0], 100L);
    txn2.write(bank[1], 101L);
    check("pool 2tvar commits", txn2.finish(f, false) == StmTxn.Outcome.COMMITTED, "commit2");
    check("pool clean again", f.stmTxnCache.readsSnapshot().isEmpty()
        && !f.stmTxnCache.flatScratchRetainedForTest(), "retained");
  }

  private static void stmSingleCapMounted() {
    // Mounted single-capability fiber: acquire stamps singleCapMounted, so
    // reads use the plain snapshot append and finish rides the lock-free
    // single-cap commit (release publication, volatile watcher census).
    Scheduler s = new Scheduler(1);
    s.bindCarrier(0);
    try {
      Fiber f = s.newFiber(0);
      dequeueForTest(s, f);
      f.mountedCap = s.caps.get(0);
      try {
        TVar from = new TVar(300L, StmTxn.NO_TRACE);
        TVar to = new TVar(0L, StmTxn.NO_TRACE);
        boolean ok = true;
        for (int i = 0; i < 200; i++) {
          StmTxn txn = StmTxn.acquire(f, StmTxn.NO_TRACE);
          long a = (Long) txn.read(from);
          long b = (Long) txn.read(to);
          txn.write(from, a - 1);
          txn.write(to, b + 1);
          if (txn.finish(f, false) != StmTxn.Outcome.COMMITTED) {
            ok = false;
            break;
          }
        }
        check("singlecap 200 transfers commit", ok, "commit failed");
        StmTxn q = StmTxn.acquire(f, StmTxn.NO_TRACE);
        long fa = (Long) q.read(from);
        long ta = (Long) q.read(to);
        check("singlecap conservation", q.finish(f, false) == StmTxn.Outcome.COMMITTED
            && fa == 100L && ta == 200L, "from=" + fa + " to=" + ta);
        check("singlecap pool clean", f.stmTxnCache.readsSnapshot().isEmpty()
            && !f.stmTxnCache.flatScratchRetainedForTest(), "retained");
      } finally {
        f.mountedCap = null;
      }
    } finally {
      s.unbindCarrier(0);
    }
    s.shutdown();
  }

  private static void dequeueForTest(Scheduler s, Fiber f) {
    synchronized (RtsLock.LOCK) {
      s.caps.get(f.capId).runq.remove(f);
      f.runQueueCap = -1;
    }
  }

  // ------------------------------------------------- MVar ping-pong + ring

  /**
   * One protocol step per dispatch: take from {@code in}, put to {@code out}.
   * BLOCK parks with this frame as the {@code ResumePoint}; on wake the same
   * frame re-runs and the in-flight op is skipped (its result was handed off
   * into the lanes), so every hop lands exactly once.
   */
  private static final class Pinger extends Code implements ResumePoint {
    final MVar in;
    final MVar out;
    int remaining;
    boolean takePhase = true;
    boolean inFlight;
    final Info frame = Info.block(this, 0, Abi.RETURN_POINT, "w29ax-pinger", 0, 0, 0, 0);

    Pinger(MVar in, MVar out, int rounds) {
      this.in = in;
      this.out = out;
      this.remaining = rounds;
    }

    @Override
    public Info info() {
      return frame;
    }

    @Override
    public Info info(int label) {
      return frame;
    }

    @Override
    public int run(int label, Fiber f) {
      while (remaining > 0) {
        if (takePhase) {
          if (!(inFlight && f.blockedOn == null)) {
            int st = in.take(f);
            if (st == Abi.BLOCK) {
              inFlight = true;
              return Abi.BLOCK;
            }
            if (st != Abi.CONTINUE) {
              return st;
            }
          }
          inFlight = false;
          takePhase = false;
        }
        f.r[1] = f.r[0];
        if (!(inFlight && f.blockedOn == null)) {
          int st = out.put(f);
          if (st == Abi.BLOCK) {
            inFlight = true;
            return Abi.BLOCK;
          }
          if (st != Abi.CONTINUE) {
            return st;
          }
        }
        inFlight = false;
        takePhase = true;
        f.r[0] = null;
        f.r[1] = null;
        remaining--;
      }
      return Abi.DONE;
    }
  }

  private static void mvarPingPongSingleCap() {
    // Warmup run: installs sticky episodes and warms fiber waiter caches.
    runPingPong(200);
    long before = MVar.waiterAllocations();
    runPingPong(600);
    long growth = MVar.waiterAllocations() - before;
    // Steady state allocates no waiter per hop: only first-park setup for
    // the two fresh fibers (one Waiter each), with slack.
    check("pingpong steady-state waiter alloc", growth <= 4, "growth=" + growth);
  }

  private static void runPingPong(int rounds) {
    final Object token = new Object();
    Scheduler s = new Scheduler(1);
    MVar mA = new MVar();
    MVar mB = new MVar();
    Fiber seed = bareFiber();
    seed.r[1] = token;
    check("ping seed", mA.put(seed) == Abi.CONTINUE, "seed put failed");
    Fiber fa = s.newFiber(0);
    Pinger pa = new Pinger(mA, mB, rounds);
    fa.next = pa.info();
    Fiber fb = s.newFiber(0);
    Pinger pb = new Pinger(mB, mA, rounds);
    fb.next = pb.info();
    s.handshake();
    s.runUntilIdle();
    check("ping A done", fa.state == FiberState.DONE, "A=" + fa.state);
    check("ping B done", fb.state == FiberState.DONE, "B=" + fb.state);
    check("ping rounds", pa.remaining == 0 && pb.remaining == 0,
        "A=" + pa.remaining + " B=" + pb.remaining);
    check("ping single-slot only", !mA.hasOverflowDequeForTest() && !mB.hasOverflowDequeForTest(),
        "overflow deque allocated");
    Fiber probe = bareFiber();
    check("ping token home", mA.tryTake(probe) == Abi.CONTINUE && probe.r[0] == token,
        "token lost");
    Fiber probeB = bareFiber();
    check("ping peer drained", mB.tryTake(probeB) == Abi.CONTINUE && probeB.w[0] == 0,
        "mB not empty");
    check("ping dispatch clean", s.caps.get(0).dispatchingFiber == null,
        "dispatchingFiber retained");
    s.shutdown();
  }

  private static void mvarRingSingleCap() {
    final int members = 3;
    final int rounds = 200;
    final Object token = new Object();
    Scheduler s = new Scheduler(1);
    MVar[] ms = new MVar[members];
    for (int i = 0; i < members; i++) {
      ms[i] = new MVar();
    }
    Fiber seed = bareFiber();
    seed.r[1] = token;
    check("ring seed", ms[0].put(seed) == Abi.CONTINUE, "seed put failed");
    Fiber[] fibers = new Fiber[members];
    Pinger[] pingers = new Pinger[members];
    for (int i = 0; i < members; i++) {
      fibers[i] = s.newFiber(0);
      pingers[i] = new Pinger(ms[i], ms[(i + 1) % members], rounds);
      fibers[i].next = pingers[i].info();
    }
    s.handshake();
    s.runUntilIdle();
    boolean allDone = true;
    boolean allRounds = true;
    for (int i = 0; i < members; i++) {
      allDone &= fibers[i].state == FiberState.DONE;
      allRounds &= pingers[i].remaining == 0;
    }
    check("ring all done", allDone, "ring fiber not DONE");
    check("ring rounds", allRounds, "ring rounds incomplete");
    Fiber probe = bareFiber();
    check("ring token home", ms[0].tryTake(probe) == Abi.CONTINUE && probe.r[0] == token,
        "token lost");
    boolean drained = true;
    for (int i = 1; i < members; i++) {
      Fiber p = bareFiber();
      drained &= ms[i].tryTake(p) == Abi.CONTINUE && p.w[0] == 0;
    }
    check("ring peers drained", drained, "ring MVar not empty");
    check("ring dispatch clean", s.caps.get(0).dispatchingFiber == null,
        "dispatchingFiber retained");
    s.shutdown();
  }

  private static void mvarReaders() {
    MVar m = new MVar();
    Object value = new Object();
    Fiber putter = bareFiber();
    putter.r[1] = value;
    check("readers put", m.put(putter) == Abi.CONTINUE, "put failed");
    // Two readers observe without consuming; the cell stays FULL.
    Fiber r1 = bareFiber();
    check("reader1 reads", m.read(r1) == Abi.CONTINUE && r1.r[0] == value, "r1 miss");
    Fiber r2 = bareFiber();
    check("reader2 reads", m.read(r2) == Abi.CONTINUE && r2.r[0] == value, "r2 miss");
    Fiber tr = bareFiber();
    check("read stays full", m.tryRead(tr) == Abi.CONTINUE && tr.w[0] == 1 && tr.r[0] == value,
        "not full");
    // One taker consumes; the next take parks (strict alternation shape).
    Fiber taker = bareFiber();
    taker.next = ContinueResume.frame();
    check("readers take", m.take(taker) == Abi.CONTINUE && taker.r[0] == value, "take miss");
    Fiber parker = bareFiber();
    parker.next = ContinueResume.frame();
    check("take parks on empty", m.take(parker) == Abi.BLOCK
        && parker.state == FiberState.BLOCKED, "state=" + parker.state);
    check("take park queued", m.waiters() == 1, "waiters=" + m.waiters());
    // Refill wakes exactly the parker with the new value.
    Fiber refiller = bareFiber();
    refiller.r[1] = value;
    check("refill hands off", m.put(refiller) == Abi.CONTINUE, "refill failed");
    check("parker woken", parker.state == FiberState.READY && parker.blockedOn == null,
        "state=" + parker.state);
  }

  private static void mvarThrowToUnlinkStandalone() {
    // Async cancel of an MVar wait unlinks exactly once (INV-RTS-002):
    // REMOVED, READY, no waiter left, no dead closure on the queues.
    MVar m = new MVar();
    Fiber taker = bareFiber();
    taker.next = ContinueResume.frame();
    check("unlink take parks", m.take(taker) == Abi.BLOCK, "no park");
    check("unlink waiter queued", m.waiters() == 1, "waiters=" + m.waiters());
    check("unlink cancel removes",
        taker.clearBlockForAsync() == CancelResult.REMOVED, "not removed");
    check("unlink unparks", taker.state == FiberState.READY && taker.blockedOn == null
        && taker.waitToken == null, "state=" + taker.state);
    check("unlink queue drained", m.waiters() == 0, "waiters=" + m.waiters());
    // A second cancel is an idempotent no-op (null-wait clear path reports
    // REMOVED with no state change and no queue to disturb).
    check("unlink second cancel idempotent",
        taker.clearBlockForAsync() == CancelResult.REMOVED
            && taker.state == FiberState.READY && m.waiters() == 0,
        "state=" + taker.state);
  }

  // --------------------------------------- Scheduler throwTo + timer cancel

  private static void clearRunqForTest(Scheduler s) {
    synchronized (RtsLock.LOCK) {
      for (Capability c : s.caps) {
        for (Fiber f : c.runq) {
          f.runQueueCap = -1;
        }
        c.runq.clear();
      }
    }
  }

  private static void schedulerThrowToMVarDelivered() {
    // throwTo to an MVar-parked fiber: waiter unlinked exactly once,
    // raise committed, sender released (covers the interruptible-park
    // delivery both sides of the direct/slow boundary).
    Scheduler s = new Scheduler(1);
    s.bindCarrier(0);
    try {
      MVar m = new MVar();
      Fiber target = s.newFiber(0);
      target.next = ContinueResume.frame();
      clearRunqForTest(s);
      check("throwto take parks", m.take(target) == Abi.BLOCK, "no park");
      check("throwto waiter queued", m.waiters() == 1, "waiters=" + m.waiters());
      Fiber sender = s.newFiber(0);
      clearRunqForTest(s);
      HsException ex = new HsException(HsException.USER, "w29ax-throwto");
      String ack = s.throwTo(sender, target, ex);
      check("throwto delivered", "delivered".equals(ack), "ack=" + ack);
      check("throwto raise committed", target.deliveringAsync && target.raised == ex,
          "raised=" + target.raised);
      check("throwto waiter unlinked", m.waiters() == 0, "waiters=" + m.waiters());
      check("throwto target ready", target.state == FiberState.READY
          && target.blockedOn == null && target.waitToken == null,
          "state=" + target.state);
      check("throwto sender released", sender.blockedOn == null, "blockedOn=" + sender.blockedOn);
    } finally {
      s.unbindCarrier(0);
    }
    s.shutdown();
  }

  private static void timerThrowToCancel() {
    // Timeout-cancel analog: a VIRTUAL-timer-parked fiber takes a throwTo.
    // The timer wait cancels exactly (no fire, no leak) and the raise
    // commits — the System.Timeout kill path at scheduler level.
    Scheduler s = new Scheduler(1);
    TimerService ts = new TimerService(TimerService.Mode.VIRTUAL, s.trace);
    s.attachTimers(ts);
    s.bindCarrier(0);
    try {
      Fiber target = s.newFiber(0);
      target.next = ContinueResume.frame();
      clearRunqForTest(s);
      check("timer parks", Delay.delayUs(target, 60_000_000L) == Abi.BLOCK
          && target.blockedOn instanceof TimerService.Handle,
          "blockedOn=" + target.blockedOn);
      Fiber sender = s.newFiber(0);
      clearRunqForTest(s);
      HsException ex = new HsException(HsException.USER, "w29ax-timeout");
      String ack = s.throwTo(sender, target, ex);
      check("timer throwto delivered", "delivered".equals(ack), "ack=" + ack);
      check("timer raise committed", target.deliveringAsync && target.raised == ex,
          "raised=" + target.raised);
      check("timer wait cancelled", target.blockedOn == null && target.waitToken == null
          && target.state == FiberState.READY, "state=" + target.state);
      check("timer sender released", sender.blockedOn == null, "blockedOn=" + sender.blockedOn);
    } finally {
      s.unbindCarrier(0);
    }
    s.shutdown();
  }

  private static void mvarTwoCapHandoff() {
    // Multi-capability safety: the inbox handoff path (no direct bypass)
    // conserves the token and leaves no dispatch residue.
    final int rounds = 200;
    final Object token = new Object();
    Scheduler s = new Scheduler(2);
    MVar mA = new MVar();
    MVar mB = new MVar();
    Fiber seed = bareFiber();
    seed.r[1] = token;
    check("2cap seed", mA.put(seed) == Abi.CONTINUE, "seed put failed");
    Fiber fa = s.newFiber(0);
    Pinger pa = new Pinger(mA, mB, rounds);
    fa.next = pa.info();
    Fiber fb = s.newFiber(1);
    Pinger pb = new Pinger(mB, mA, rounds);
    fb.next = pb.info();
    s.handshake();
    s.runUntilIdle();
    check("2cap A done", fa.state == FiberState.DONE, "A=" + fa.state);
    check("2cap B done", fb.state == FiberState.DONE, "B=" + fb.state);
    check("2cap rounds", pa.remaining == 0 && pb.remaining == 0,
        "A=" + pa.remaining + " B=" + pb.remaining);
    Fiber probe = bareFiber();
    check("2cap token home", mA.tryTake(probe) == Abi.CONTINUE && probe.r[0] == token,
        "token lost");
    boolean clean = true;
    for (int i = 0; i < 2; i++) {
      clean &= s.caps.get(i).dispatchingFiber == null;
    }
    check("2cap dispatch clean", clean, "dispatchingFiber retained");
    s.shutdown();
  }

  // ------------------------------------------------------- bytecode budgets

  private static void checkBytecodeBudgets() throws Exception {
    // Hot STM entries stay small enough to inline cleanly (< 250B);
    // handoff/async entries stay under FreqInlineSize (< 325B).
    Map<String, Integer> stm = codeLengths(StmTxn.class);
    checkBudget(stm, "acquire", 250);
    checkBudget(stm, "read", 250);
    checkBudget(stm, "write", 250);
    checkBudget(stm, "finish", 250);
    checkBudget(stm, "finishInner", 250);
    checkBudget(stm, "finishInline", 250);
    checkBudget(stm, "finishInline2", 250);
    checkBudget(stm, "finishInline2Locked", 250);
    checkBudget(stm, "finishInlineSingleCap", 250);
    Map<String, Integer> entry = codeLengths(Stm.class);
    checkBudget(entry, "atomically", 250);
    checkBudget(entry, "readTVar", 250);
    checkBudget(entry, "writeTVar", 250);
    Map<String, Integer> tvar = codeLengths(TVar.class);
    checkBudget(tvar, "appendSnapshotIntoSingleCap", 250);
    checkBudget(tvar, "applyWriteSingleCap", 250);
    checkBudget(tvar, "hasWatchers", 250);
    Map<String, Integer> mvar = codeLengths(MVar.class);
    checkBudget(mvar, "put", 325);
    checkBudget(mvar, "take", 325);
    checkBudget(mvar, "read", 325);
    checkBudget(mvar, "tryPut", 325);
    checkBudget(mvar, "tryTake", 325);
    checkBudget(mvar, "tryRead", 325);
    checkBudget(mvar, "tryPutSyncFast", 325);
    checkBudget(mvar, "tryTakeSyncFast", 325);
    checkBudget(mvar, "tryReadSyncFast", 325);
    checkBudget(mvar, "putSlow", 512);
    // WO-W29AZ: keep takeSlow cold (> 325B FreqInlineSize) so C2
    // never inlines the RtsLock section into MVar.take.
    Integer takeSlowLen = mvar.get("takeSlow");
    check("bytecode takeSlow cold>=326", takeSlowLen != null && takeSlowLen >= 326 && takeSlowLen < 512,
        "takeSlow=" + takeSlowLen);
    checkBudget(mvar, "tryTakeSyncSlow", 325);
    // Slot 1 single-lock: the traced monitor-only pre-claim is deleted —
    // the RtsLock loop decides flat words first — so pin its absence.
    check("bytecode tryTakeSyncSlowTraced deleted", mvar.get("tryTakeSyncSlowTraced") == null,
        "retired pre-claim still present");
    checkBudget(mvar, "parkLocked", 325);
    checkBudget(mvar, "postWake", 325);
    Map<String, Integer> sched = codeLengths(Scheduler.class);
    checkBudget(sched, "postHandoffWake", 325);
    checkBudget(sched, "postHandoffWakeLocked", 325);
    checkBudget(sched, "postToOwnerLocked", 325);
    checkBudget(sched, "tryBeginFastDispatch", 325);
    checkBudget(sched, "runFastDispatch", 325);
    checkBudget(sched, "runFastDispatchBatch", 325);
    checkBudget(sched, "tryChainNextLocked", 325);
    checkBudget(sched, "stepCapabilityBatch", 325);
    checkBudget(sched, "block", 325);
    checkBudget(sched, "ready", 325);
    checkBudget(sched, "applyWake", 325);
    checkBudget(sched, "throwToDirectUnblockedLocked", 325);
    checkBudget(sched, "throwToDirectBlockedLocked", 325);
    Map<String, Integer> disp = codeLengths(Dispatcher.class);
    checkBudget(disp, "pollAsync", 325);
    checkBudget(disp, "drainAtSafePoint", 325);
  }

  private static void checkBudget(Map<String, Integer> lens, String method, int bound) {
    Integer len = lens.get(method);
    check("bytecode " + method + " present<" + bound, len != null,
        "missing " + method);
    if (len != null) {
      check("bytecode " + method + "<" + bound, len < bound, method + "=" + len);
    }
  }

  /**
   * Minimal classfile parser: maps each method name to its {@code Code}
   * {@code code_length} (absence means native/abstract). No external tools.
   */
  private static Map<String, Integer> codeLengths(Class<?> c) throws Exception {
    Map<String, Integer> out = new HashMap<>();
    String res = c.getSimpleName() + ".class";
    try (InputStream raw = c.getResourceAsStream(res)) {
      if (raw == null) {
        throw new AssertionError("no class resource " + res);
      }
      DataInputStream in = new DataInputStream(raw);
      if (in.readInt() != 0xCAFEBABE) {
        throw new AssertionError("bad class magic");
      }
      in.readUnsignedShort();
      in.readUnsignedShort();
      int cpCount = in.readUnsignedShort();
      String[] utf8 = new String[cpCount];
      for (int i = 1; i < cpCount; i++) {
        int tag = in.readUnsignedByte();
        switch (tag) {
          case 1 -> {
            int len = in.readUnsignedShort();
            byte[] b = new byte[len];
            in.readFully(b);
            utf8[i] = new String(b, StandardCharsets.UTF_8);
          }
          case 3, 4 -> in.skipBytes(4);
          case 5, 6 -> {
            in.skipBytes(8);
            i++;
          }
          case 7, 8, 16, 19, 20 -> in.skipBytes(2);
          case 9, 10, 11, 12, 17, 18 -> in.skipBytes(4);
          case 15 -> in.skipBytes(3);
          default -> throw new AssertionError("bad cp tag " + tag);
        }
      }
      in.skipBytes(6);
      int ifaces = in.readUnsignedShort();
      in.skipBytes(2 * ifaces);
      int fields = in.readUnsignedShort();
      for (int k = 0; k < fields; k++) {
        in.skipBytes(6);
        int attrs = in.readUnsignedShort();
        for (int a = 0; a < attrs; a++) {
          in.skipBytes(2);
          skipFully(in, in.readInt());
        }
      }
      int methods = in.readUnsignedShort();
      for (int k = 0; k < methods; k++) {
        in.skipBytes(2);
        int nameIdx = in.readUnsignedShort();
        in.skipBytes(2);
        int attrs = in.readUnsignedShort();
        String name = utf8[nameIdx];
        Integer codeLen = null;
        for (int a = 0; a < attrs; a++) {
          int attrName = in.readUnsignedShort();
          int attrLen = in.readInt();
          if ("Code".equals(utf8[attrName]) && codeLen == null) {
            in.skipBytes(4);
            codeLen = in.readInt();
            skipFully(in, attrLen - 8);
          } else {
            skipFully(in, attrLen);
          }
        }
        if (codeLen != null && !out.containsKey(name)) {
          out.put(name, codeLen);
        }
      }
    }
    return out;
  }

  private static void skipFully(DataInputStream in, long n) throws Exception {
    long remaining = n;
    while (remaining > 0) {
      long skipped = in.skip(remaining);
      if (skipped <= 0) {
        if (in.read() == -1) {
          throw new AssertionError("truncated classfile");
        }
        remaining--;
      } else {
        remaining -= skipped;
      }
    }
  }
}
