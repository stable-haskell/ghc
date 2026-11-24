// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.util.ArrayList;
import java.util.List;
import java.util.Random;

/**
 * Wave 29AV sub-2x regression: 2-TVar inline {@code StmTxn} commit/park,
 * {@code keepAlive#} inline return + {@code Weak} explicit-finalize audit,
 * and single/multi-capability scheduler baton handoff.
 *
 * <p>Covers: 0/1/2-TVar read-only and read-write commits (single-threaded
 * conservation plus a 4-thread x 2000-transfer contended bank with opposite
 * (a,b)/(b,a) lock order: sum conserved, no deadlock, no lost wake), self
 * alias (from == to), 3-TVar and 5-TVar (overflow) commits, nested
 * orElse-merge spill with RETRY_CHILD/RESTART_OUTER discrimination, retry
 * park + single-writer wake claim (CONFLICT vs RETRY), the
 * {@code KeepAlive.apply} inline fast-return pop (taken when open, declined
 * when checking; raise retains the keeper for unwind), {@code Weak.mk} /
 * {@code addC} / explicit {@code finalizeWeak#} preserving
 * {@code RtsSwitchPoints.isSingleFiberUnbounded()} with exactly-once
 * delivery, and single-capability MVar ping-pong plus 4-capability ring
 * conservation with {@code dispatchingFiber == null} on every capability at
 * exit.
 */
public final class Wave29AVStmSchedulerWeakSub2xCheck {
  private Wave29AVStmSchedulerWeakSub2xCheck() {}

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
    stmTwoTVarCommits();
    stmSelfAliasAndSpill();
    stmNestedOrElse();
    stmRetryWakeAndConflict();
    stmContendedBank();
    keepAliveInlineReturn();
    weakExplicitFinalize();
    schedSingleCapPingPong();
    schedFourCapRing();
    if (!FAILURES.isEmpty()) {
      System.out.println("failed: " + FAILURES);
      System.exit(1);
    }
    System.out.println("wave29av-stm-scheduler-weak-sub2x-cases " + passed);
  }

  private static Fiber bareFiber() {
    return new Fiber(Abi.DEFAULT_FUEL, 256, false);
  }

  // ---------------------------------------------------------- StmTxn: 2-TVar

  private static void stmTwoTVarCommits() {
    TVar t0 = new TVar(1L, StmTxn.NO_TRACE);
    TVar t1 = new TVar(2L, StmTxn.NO_TRACE);
    // Read-only 2-TVar commit: zero writes, zero locking beyond validation.
    StmTxn r = new StmTxn(StmTxn.NO_TRACE);
    Object a = r.read(t0);
    Object b = r.read(t1);
    check("2tvar read-only commits", r.finish(bareFiber(), false) == StmTxn.Outcome.COMMITTED,
        "a=" + a + " b=" + b);
    check("2tvar read-only values", Long.valueOf(1L).equals(a) && Long.valueOf(2L).equals(b),
        "a=" + a + " b=" + b);
    // Read-write 2-TVar conservation over 2000 single-threaded transfers.
    TVar from = new TVar(10000L, StmTxn.NO_TRACE);
    TVar to = new TVar(0L, StmTxn.NO_TRACE);
    Fiber f = bareFiber();
    boolean allCommitted = true;
    for (int i = 0; i < 2000; i++) {
      StmTxn txn = new StmTxn(StmTxn.NO_TRACE);
      long va = (Long) txn.read(from);
      long vb = (Long) txn.read(to);
      txn.write(from, va - 1);
      txn.write(to, vb + 1);
      if (txn.finish(f, false) != StmTxn.Outcome.COMMITTED) {
        allCommitted = false;
        break;
      }
    }
    check("2tvar 2000 transfers commit", allCommitted, "uncontended commit failed");
    StmTxn q = new StmTxn(StmTxn.NO_TRACE);
    long fa = (Long) q.read(from);
    long ta = (Long) q.read(to);
    check("2tvar conservation", q.finish(bareFiber(), false) == StmTxn.Outcome.COMMITTED
        && fa == 8000L && ta == 2000L, "from=" + fa + " to=" + ta);
    // One-write 2-TVar commit (only `to` written) and zero-write re-read.
    StmTxn one = new StmTxn(StmTxn.NO_TRACE);
    one.read(from);
    one.read(to);
    one.write(to, ta + 100);
    check("2tvar single-write commits", one.finish(bareFiber(), false) == StmTxn.Outcome.COMMITTED,
        "one.write(to) failed");
    StmTxn re = new StmTxn(StmTxn.NO_TRACE);
    long ta2 = (Long) re.read(to);
    check("2tvar single-write visible", re.finish(bareFiber(), false) == StmTxn.Outcome.COMMITTED
        && ta2 == 2100L, "to=" + ta2);
    // Traced 2-TVar commit exercises the traced write-application delegation.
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
  }

  private static void stmSelfAliasAndSpill() {
    // Self alias: from == to is a 1-TVar transaction.
    TVar self = new TVar(42L, StmTxn.NO_TRACE);
    StmTxn s = new StmTxn(StmTxn.NO_TRACE);
    long v = (Long) s.read(self);
    s.write(self, v + 1);
    check("self-alias commits", s.finish(bareFiber(), false) == StmTxn.Outcome.COMMITTED, "self");
    StmTxn s2 = new StmTxn(StmTxn.NO_TRACE);
    long v2 = (Long) s2.read(self);
    check("self-alias visible", s2.finish(bareFiber(), false) == StmTxn.Outcome.COMMITTED
        && v2 == 43L, "v=" + v2);
    // 3-TVar commit stays on the general inline path.
    TVar a = new TVar(1L, StmTxn.NO_TRACE);
    TVar b = new TVar(2L, StmTxn.NO_TRACE);
    TVar c = new TVar(3L, StmTxn.NO_TRACE);
    StmTxn three = new StmTxn(StmTxn.NO_TRACE);
    three.read(a);
    three.read(b);
    three.read(c);
    three.write(a, 10L);
    three.write(c, 30L);
    check("3tvar commits", three.finish(bareFiber(), false) == StmTxn.Outcome.COMMITTED, "3tvar");
    // 5-TVar commit spills into the overflow representation.
    TVar d = new TVar(4L, StmTxn.NO_TRACE);
    TVar e = new TVar(5L, StmTxn.NO_TRACE);
    StmTxn five = new StmTxn(StmTxn.NO_TRACE);
    five.read(a);
    five.read(b);
    five.read(c);
    five.read(d);
    five.read(e);
    five.write(e, 50L);
    check("5tvar overflow commits", five.finish(bareFiber(), false) == StmTxn.Outcome.COMMITTED,
        "5tvar");
    StmTxn chk = new StmTxn(StmTxn.NO_TRACE);
    long ve = (Long) chk.read(e);
    check("5tvar overflow visible", chk.finish(bareFiber(), false) == StmTxn.Outcome.COMMITTED
        && ve == 50L, "e=" + ve);
  }

  private static void stmNestedOrElse() {
    TVar t0 = new TVar(0L, StmTxn.NO_TRACE);
    TVar t1 = new TVar(1L, StmTxn.NO_TRACE);
    TVar t2 = new TVar(2L, StmTxn.NO_TRACE);
    TVar t3 = new TVar(3L, StmTxn.NO_TRACE);
    TVar t4 = new TVar(4L, StmTxn.NO_TRACE);
    // Nested orElse child spills (5 distinct TVars) and merges.
    StmTxn parent = new StmTxn(StmTxn.NO_TRACE);
    parent.read(t0);
    StmTxn child = parent.beginOrElse();
    child.read(t0);
    child.read(t1);
    child.read(t2);
    child.read(t3);
    child.read(t4);
    check("orElse spill merges", parent.commitChildEx(child) == StmTxn.ChildCommit.MERGED,
        "child spill merge failed");
    check("orElse spill union", parent.readsSnapshot().size() == 5,
        "size=" + parent.readsSnapshot().size());
    check("orElse spill commits", parent.finish(bareFiber(), false) == StmTxn.Outcome.COMMITTED,
        "spill root commit failed");
    // Stale child only: RETRY_CHILD (ancestor reads stay valid).
    StmTxn p2 = new StmTxn(StmTxn.NO_TRACE);
    p2.read(t0);
    StmTxn c2 = p2.beginOrElse();
    c2.read(t0);
    c2.read(t1);
    t1.applyWriteLocked(t1.version(), 11L, null);
    check("orElse stale child retries",
        p2.commitChildEx(c2) == StmTxn.ChildCommit.RETRY_CHILD, "expected RETRY_CHILD");
    // Stale ancestor: RESTART_OUTER (fresh children would inherit it).
    StmTxn p3 = new StmTxn(StmTxn.NO_TRACE);
    p3.read(t0);
    StmTxn c3 = p3.beginOrElse();
    c3.read(t0);
    t0.applyWriteLocked(t0.version(), 100L, null);
    check("orElse stale ancestor restarts",
        p3.commitChildEx(c3) == StmTxn.ChildCommit.RESTART_OUTER, "expected RESTART_OUTER");
  }

  private static void stmRetryWakeAndConflict() {
    TVar t0 = new TVar(0L, StmTxn.NO_TRACE);
    TVar t1 = new TVar(0L, StmTxn.NO_TRACE);
    // Empty read set retries as ABORTED (M9), never parks forever.
    StmTxn empty = new StmTxn(StmTxn.NO_TRACE);
    check("empty retry aborts", empty.finish(bareFiber(), true) == StmTxn.Outcome.ABORTED,
        "empty retry must abort");
    // A racing commit between read and park registration reports CONFLICT
    // (H3): the race runs through a real transaction on a fresh pair so the
    // parked watches below stay undisturbed.
    TVar u0 = new TVar(0L, StmTxn.NO_TRACE);
    TVar u1 = new TVar(0L, StmTxn.NO_TRACE);
    Fiber racy = bareFiber();
    StmTxn stale = new StmTxn(StmTxn.NO_TRACE);
    stale.read(u0);
    stale.read(u1);
    StmTxn bump = new StmTxn(StmTxn.NO_TRACE);
    bump.write(u1, 9L);
    check("2tvar race commits", bump.finish(bareFiber(), false) == StmTxn.Outcome.COMMITTED,
        "racing commit failed");
    check("2tvar stale park conflicts",
        stale.finish(racy, true) == StmTxn.Outcome.CONFLICT, "expected CONFLICT");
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
    // Single writer wakes the parked 2-TVar reader: claim clears watches.
    Fiber writer = bareFiber();
    StmTxn w = new StmTxn(StmTxn.NO_TRACE);
    w.write(t0, 1L);
    check("waker commits", w.finish(writer, false) == StmTxn.Outcome.COMMITTED, "waker");
    check("wake claims edge", canonical.state() == WaitEdge.State.AWAKE,
        "edge=" + canonical.state());
    check("wake clears watches", waiter.stmWatchTokens.isEmpty(), "watches retained");
    // Re-run observes the fixpoint: no lost wake.
    StmTxn again = new StmTxn(StmTxn.NO_TRACE);
    long nv = (Long) again.read(t0);
    check("wake visible on re-run", again.finish(bareFiber(), false) == StmTxn.Outcome.COMMITTED
        && nv == 1L, "v=" + nv);
  }

  private static void stmContendedBank() throws Exception {
    final int accounts = 8;
    final TVar[] bank = new TVar[accounts];
    for (int i = 0; i < accounts; i++) {
      bank[i] = new TVar(1000L, StmTxn.NO_TRACE);
    }
    final int threads = 4;
    final int transfers = 2000;
    final Thread[] workers = new Thread[threads];
    final boolean[] done = new boolean[threads];
    final String[] errors = new String[threads];
    for (int k = 0; k < threads; k++) {
      final int id = k;
      workers[k] = new Thread(() -> {
        try {
          Random rnd = new Random(0x29a0000L + id);
          Fiber f = bareFiber();
          for (int n = 0; n < transfers; n++) {
            int a = rnd.nextInt(accounts);
            int b = rnd.nextInt(accounts - 1);
            if (b >= a) {
              b++;
            }
            // Random direction: opposite (a,b) vs (b,a) orders contend the
            // same pair under the deterministic lockOrderId order.
            boolean flip = rnd.nextBoolean();
            TVar from = flip ? bank[a] : bank[b];
            TVar to = flip ? bank[b] : bank[a];
            boolean committed = false;
            for (int attempt = 0; attempt < 200_000 && !committed; attempt++) {
              StmTxn txn = new StmTxn(StmTxn.NO_TRACE);
              long va = (Long) txn.read(from);
              long vb = (Long) txn.read(to);
              txn.write(from, va - 1);
              txn.write(to, vb + 1);
              committed = txn.finish(f, false) == StmTxn.Outcome.COMMITTED;
            }
            if (!committed) {
              errors[id] = "transfer " + n + " never committed";
              return;
            }
          }
          done[id] = true;
        } catch (Throwable t) {
          errors[id] = t.toString();
        }
      });
      workers[k].setDaemon(true);
    }
    for (Thread t : workers) {
      t.start();
    }
    for (Thread t : workers) {
      t.join(60_000L);
    }
    boolean allDone = true;
    for (int k = 0; k < threads; k++) {
      if (workers[k].isAlive() || !done[k]) {
        allDone = false;
      }
    }
    check("bank no deadlock", allDone, "threads stuck: check for ABBA deadlock");
    check("bank no errors", errors[0] == null && errors[1] == null
        && errors[2] == null && errors[3] == null,
        errors[0] + "/" + errors[1] + "/" + errors[2] + "/" + errors[3]);
    long sum = 0;
    StmTxn total = new StmTxn(StmTxn.NO_TRACE);
    for (TVar tv : bank) {
      sum += (Long) total.read(tv);
    }
    // 8 TVars: overflow path; conservation is what matters here.
    check("bank conserved", total.finish(bareFiber(), false) == StmTxn.Outcome.COMMITTED
        && sum == (long) accounts * 1000L, "sum=" + sum);
  }

  // --------------------------------------------- KeepAlive inline fast return

  private static class KaAction extends Code {
    final Object result;
    int calls;
    final Info self =
        Info.blockWithFormal(this, 0, Abi.FUNCTION, "w29av-ka-action", 0, 0, 1, 0, 0);

    KaAction(Object result) {
      this.result = result;
    }

    @Override
    public int run(int label, Fiber f) {
      calls++;
      f.r[0] = result;
      return Abi.RETURN;
    }

    @Override
    public Info info(int label) {
      return self;
    }
  }

  private static final class Invoke extends Code {
    private final Object kept;
    private final Object action;
    private final Info self = Info.block(this, 0, Abi.FUNCTION, "w29av-invoke", 0, 0, 0, 0);

    Invoke(Object kept, Object action) {
      this.kept = kept;
      this.action = action;
    }

    @Override
    public int run(int label, Fiber f) {
      return KeepAlive.apply(f, kept, action);
    }

    @Override
    public Info info(int label) {
      return self;
    }
  }

  private static final class KaHandler extends Code {
    final Object expected;
    int calls;
    final Info self = Info.block(this, 0, Abi.FUNCTION, "w29av-handler", 0, 1, 0, 0);

    KaHandler(Object expected) {
      this.expected = expected;
    }

    @Override
    public int run(int label, Fiber f) {
      calls++;
      f.r[0] = expected;
      return Abi.DONE;
    }

    @Override
    public Info info(int label) {
      return self;
    }
  }

  private static boolean stackHas(Fiber f, Object value) {
    try {
      java.lang.reflect.Field refs = Fiber.class.getDeclaredField("rs");
      refs.setAccessible(true);
      for (Object ref : (Object[]) refs.get(f)) {
        if (ref == value) {
          return true;
        }
      }
      return false;
    } catch (ReflectiveOperationException e) {
      throw new AssertionError(e);
    }
  }

  private static Fiber kaFiber(boolean checking) {
    Fiber f = new Fiber(Abi.DEFAULT_FUEL, 128, checking);
    f.pushInfo(Stop.frame(0, 1));
    return f;
  }

  private static void keepAliveInlineReturn() {
    Object kept = new Object();
    Object result = new Object();
    // Production shape: the keepAlive# action is a PAP entered through the
    // keeper root. The Wave 30G inline fast-return pop runs it and pops the
    // keeper without a Dispatcher bounce; the end state below is identical
    // either way and pins the withForeignPtr leg of foreignptr-finalize.
    KaAction action = new KaAction(result);
    Fiber f = kaFiber(false);
    f.next = new Invoke(kept, Pap.ofFunction(action.self)).self;
    check("keepalive completes", Dispatcher.run(f) == Abi.DONE, "open-gate run failed");
    check("keepalive action ran once", action.calls == 1, "calls=" + action.calls);
    check("keepalive result published", f.r[0] == result, "r0 lost");
    check("keepalive keeper popped", !stackHas(f, kept) && f.stackDepthRefs() == 0,
        "depth=" + f.stackDepthRefs());
    // Checking fibers complete through the same contract (fuel/alloc
    // accounting intact on the non-elided path).
    KaAction guarded = new KaAction(result);
    Fiber g = kaFiber(true);
    g.next = new Invoke(kept, Pap.ofFunction(guarded.self)).self;
    check("keepalive checking completes", Dispatcher.run(g) == Abi.DONE, "checking run failed");
    check("keepalive checking action ran once", guarded.calls == 1, "calls=" + guarded.calls);
    check("keepalive checking result published", g.r[0] == result, "r0 lost");
    check("keepalive checking keeper popped", !stackHas(g, kept) && g.stackDepthRefs() == 0,
        "depth=" + g.stackDepthRefs());
    // Raise unwinds through the keeper: the handler runs, the root clears.
    Object exception = new Object();
    KaAction raising =
        new KaAction(null) {
          @Override
          public int run(int label, Fiber fh) {
            calls++;
            return fh.raise(new HsException(HsException.USER, exception));
          }
        };
    Fiber h = kaFiber(false);
    KaHandler handler = new KaHandler(exception);
    check("keepalive catch reserves", CatchFrame.push(h, handler.self, Abi.UNMASKED),
        "catch install failed");
    h.next = new Invoke(kept, Pap.ofFunction(raising.self)).self;
    check("keepalive raise reaches handler",
        Dispatcher.run(h) == Abi.DONE && handler.calls == 1, "raise mishandled");
    check("keepalive raise clears keeper", !stackHas(h, kept), "keeper retained");
    check("keepalive raising action ran once", raising.calls == 1, "calls=" + raising.calls);
  }

  // --------------------------------------- Weak explicit-finalize speculation

  private static final class FinCode extends Code {
    final Info self = Info.block(this, 0, Abi.FUNCTION, "w29av-finalizer", 0, 0, 0, 0);

    @Override
    public int run(int label, Fiber f) {
      f.r[0] = this;
      return Abi.RETURN;
    }

    @Override
    public Info info(int label) {
      return self;
    }
  }

  private static void weakExplicitFinalize() {
    RtsSwitchPoints.resetForTests();
    Weak.resetForTest();
    check("weak speculation holds initially", RtsSwitchPoints.isSingleFiberUnbounded(),
        "single-fiber-unbounded already invalid");
    int spawnsBefore = RtsSwitchPoints.fiberSpawnTotal();
    Fiber f = new Fiber(Abi.DEFAULT_FUEL, 256, false);
    TVar key = new TVar("w29av-key", StmTxn.NO_TRACE);
    TVar value = new TVar("w29av-value", StmTxn.NO_TRACE);
    Thunk action = new Thunk(Info.thunk(new FinCode(), 0, "w29av-fin-action"));
    // mkWeak# with a Haskell finalizer action.
    check("weak mk returns", Weak.mk(f, key, value, action) == Abi.RETURN, "mk failed");
    check("weak mk publishes", f.r[0] instanceof Weak, "r0=" + f.r[0]);
    Weak w = (Weak) f.r[0];
    // The foreignptr-finalize attach shape: one admitted one-pointer finalizer.
    int add = Weak.addC(
        f, LibdwDisabled.poolReleaseAddress(), Addr.pure(0x1000L), 0L, Addr.pure(0L), w);
    check("weak addC admits", add == Abi.RETURN && f.w[0] == 1, "addC=" + add);
    check("weak singleC scalar", w.cFinalizerCount() == 1, "count=" + w.cFinalizerCount());
    check("weak speculation survives mk+addC",
        RtsSwitchPoints.isSingleFiberUnbounded()
            && RtsSwitchPoints.fiberSpawnTotal() == spawnsBefore,
        "registration spawned a fiber");
    // Explicit finalize runs inline on the caller fiber: no spawn, action out.
    check("weak finalize returns", Weak.finalizeExplicit(f, w) == Abi.RETURN, "finalize failed");
    check("weak finalize delivers action", f.w[0] == 1 && f.r[0] == action,
        "w0=" + f.w[0] + " r0=" + f.r[0]);
    check("weak speculation survives finalize",
        RtsSwitchPoints.isSingleFiberUnbounded()
            && RtsSwitchPoints.fiberSpawnTotal() == spawnsBefore,
        "finalize spawned a fiber");
    // Exactly once: the second claim loses.
    check("weak finalize once", Weak.finalizeExplicit(f, w) == Abi.RETURN
        && f.w[0] == 0 && f.r[0] == Weak.DUMMY, "w0=" + f.w[0] + " r0=" + f.r[0]);
    // No-finalizer weak: empty C set finalizes without dispatch.
    check("weak mkNoFinalizer returns",
        Weak.mkNoFinalizer(f, key, value) == Abi.RETURN, "mkNoFinalizer failed");
    Weak bare = (Weak) f.r[0];
    check("weak empty finalizes",
        Weak.finalizeExplicit(f, bare) == Abi.RETURN && f.w[0] == 0
            && f.r[0] == Weak.DUMMY,
        "w0=" + f.w[0]);
    check("weak speculation holds at end",
        RtsSwitchPoints.isSingleFiberUnbounded()
            && RtsSwitchPoints.fiberSpawnTotal() == spawnsBefore,
        "single-fiber-unbounded lost");
  }

  // ---------------------------------------- Scheduler local baton handoff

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
    final Info frame = Info.block(this, 0, Abi.RETURN_POINT, "w29av-pinger", 0, 0, 0, 0);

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

  private static void schedSingleCapPingPong() {
    final int rounds = 2000;
    final Object token = new Object();
    Scheduler s = new Scheduler(1);
    MVar mA = new MVar(StmTxn.NO_TRACE);
    MVar mB = new MVar(StmTxn.NO_TRACE);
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

  private static void schedFourCapRing() {
    final int rounds = 250;
    final Object token = new Object();
    Scheduler s = new Scheduler(4);
    MVar[] ms = new MVar[4];
    for (int i = 0; i < 4; i++) {
      ms[i] = new MVar(StmTxn.NO_TRACE);
    }
    Fiber seed = bareFiber();
    seed.r[1] = token;
    check("ring seed", ms[0].put(seed) == Abi.CONTINUE, "seed put failed");
    Fiber[] fibers = new Fiber[4];
    Pinger[] pingers = new Pinger[4];
    for (int i = 0; i < 4; i++) {
      fibers[i] = s.newFiber(i);
      pingers[i] = new Pinger(ms[i], ms[(i + 1) % 4], rounds);
      fibers[i].next = pingers[i].info();
    }
    s.handshake();
    s.runUntilIdle();
    boolean allDone = true;
    boolean allRounds = true;
    for (int i = 0; i < 4; i++) {
      allDone &= fibers[i].state == FiberState.DONE;
      allRounds &= pingers[i].remaining == 0;
    }
    check("ring all done", allDone, "ring fiber not DONE");
    check("ring rounds", allRounds, "ring rounds incomplete");
    Fiber probe = bareFiber();
    check("ring token home", ms[0].tryTake(probe) == Abi.CONTINUE && probe.r[0] == token,
        "token lost");
    boolean drained = true;
    for (int i = 1; i < 4; i++) {
      Fiber p = bareFiber();
      drained &= ms[i].tryTake(p) == Abi.CONTINUE && p.w[0] == 0;
    }
    check("ring peers drained", drained, "ring MVar not empty");
    boolean clean = true;
    for (int i = 0; i < 4; i++) {
      clean &= s.caps.get(i).dispatchingFiber == null;
    }
    check("ring dispatch clean", clean, "dispatchingFiber retained");
    s.shutdown();
  }
}
