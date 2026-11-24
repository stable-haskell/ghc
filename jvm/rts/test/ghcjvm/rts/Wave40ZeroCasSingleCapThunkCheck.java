// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.lang.classfile.ClassFile;
import java.lang.classfile.ClassModel;
import java.lang.classfile.CodeElement;
import java.lang.classfile.CodeModel;
import java.lang.classfile.Instruction;
import java.lang.classfile.MethodModel;
import java.util.ArrayList;
import java.util.Arrays;
import java.util.List;
import java.util.concurrent.CountDownLatch;
import java.util.concurrent.atomic.AtomicInteger;

/**
 * WO-NOFIB-D zero-CAS single-capability {@code Thunk} claim/update check
 * (ADR 0013 amendment D).
 *
 * <p>While {@link RtsSwitchPoints#isSingleCarrierFast()} holds (the calling
 * thread is the registered single-capability carrier and both the
 * single-capability and no-pin-or-shrink speculations are valid), claim
 * ({@code UNEVAL_SENTINEL → Fiber}), update ({@code Fiber → value}), and
 * slot reads use plain field loads/stores with no {@code VarHandle}
 * barrier; everywhere else the machine falls back bit-for-bit to the
 * single-word CAS plus acquire/release path (ADR 0013 L1–L5).
 *
 * <ul>
 *   <li>Leg A (gate on, sequential on the registered carrier): plain claim
 *       plus plain update evaluate exactly once through the scheduler
 *       (count, state, payload, both DONE); the same lane is then replicated
 *       standalone ({@code Dispatcher.run}, still on the carrier) to assert
 *       the terminal {@code r0} values, which the scheduler leg cannot
 *       observe in fast runtime by design (done-storage release,
 *       INV-HEAP-002; LitmusCheck L3/L4 pattern). Entering your own
 *       blackhole still raises {@code <<loop>>}; same-capability two-fiber
 *       blackhole contention still parks and wakes with the value (a
 *       contended black hole takes the locked slow path even on the
 *       carrier); an owner-death revert (L4) still restores {@code
 *       UNEVALUATED} and wakes the waiter; the bounded direct forcers claim
 *       through the same fast lane.</li>
 *   <li>Leg B (gate off after a preceding invalidation, then concurrent
 *       multi-thread stress): contended claim elects exactly one evaluator
 *       (L1/L2), every parker wakes with the published value (L3, no lost
 *       wakeup), and self-entry still raises {@code <<loop>>} on the CAS
 *       fallback.</li>
 *   <li>Leg C (budgets): the hot claim/update/read methods stay under the
 *       C2 inline budgets so the barrier-free shapes actually inline.</li>
 * </ul>
 *
 * <p>Mode-agnostic: run with and without {@code -Dghcjvm.fastRuntime=true}.
 */
public final class Wave40ZeroCasSingleCapThunkCheck {
  private Wave40ZeroCasSingleCapThunkCheck() {}

  private static int fails;
  private static int passes;

  private static void check(String name, boolean ok, String detail) {
    if (ok) {
      System.out.println("ok zc40." + name);
      passes++;
    } else {
      System.out.println("FAIL zc40." + name + ": " + detail);
      fails++;
    }
  }

  public static void main(String[] args) throws Exception {
    singleCapExactnessLeg();
    invalidationThenStressLeg();
    bytecodeBudgetLeg();
    if (fails != 0) {
      System.err.println("zero-cas-single-cap: " + fails + " failure(s)");
      System.exit(1);
    }
    System.out.println("zero-cas-single-cap cases passed: " + passes);
  }

  private static Con con(long v) {
    return Con.make(Info.constructor("I#", 1, new byte[] {Abi.REP_INT}), new long[] {v}, new Object[0]);
  }

  private static Fiber freshFiber() {
    return new Fiber(Abi.DEFAULT_FUEL, 64, false);
  }

  private static void awaitGate(CountDownLatch gate) {
    try {
      gate.await();
    } catch (InterruptedException e) {
      Thread.currentThread().interrupt();
    }
  }

  // ------------------------------------------------------------------
  // Leg A: gate on, sequential exactness on the registered carrier.
  // ------------------------------------------------------------------

  private static void singleCapExactnessLeg() {
    RtsSwitchPoints.resetForTests();
    Scheduler s = new Scheduler(1);
    s.bindCarrier(0);
    try {
      // The scheduler bind/unbind cycle clears the Tier-0 registration
      // between steps, so (re-)register the test thread before every
      // scheduler-free sub-leg; singleCapabilityActive itself never falls
      // on a one-capability scheduler.
      ensureCarrier();
      check("a.gate-on", RtsSwitchPoints.isSingleCarrierFast(), "single-carrier gate not live");
      fastClaimAndUpdate(s);
      ensureCarrier();
      selfBlackholeLoop();
      ensureCarrier();
      sameCapTwoFiberContention(s);
      ensureCarrier();
      ownerDeathRevertWakes(s);
      ensureCarrier();
      directForcersFastLane();
      check("a.gate-still-on", RtsSwitchPoints.isSingleCarrierFast(), "gate fell mid-leg");
    } finally {
      s.unbindCarrier(0);
      RtsSwitchPoints.resetForTests();
    }
  }

  /** Plain claim + plain update evaluate exactly once through the scheduler. */
  private static void fastClaimAndUpdate(Scheduler s) {
    Con value = con(42);
    CountingBody body = new CountingBody(value);
    Thunk t = new Thunk(body.entry());
    Fiber owner = s.newFiber(0);
    Fiber waiter = s.newFiber(0);
    owner.next = new EnterThunk(t).entry();
    waiter.next = new EnterThunk(t).entry();
    s.runUntilIdle();
    check("a.claim-update-once", body.count == 1, "body ran " + body.count + " times");
    check("a.claim-update-state", t.stateAcquire() == Thunk.INDIRECTION, "state=" + t.stateAcquire());
    check("a.claim-update-payload", t.payload() == value, "payload=" + t.payload());
    // Scheduler-observable completion in both modes: DONE states survive the
    // fast-runtime done-storage release, registers do not (INV-HEAP-002), so
    // the terminal-r0 conjuncts live in standaloneClaimAndShare below (the
    // same LitmusCheck L3/L4 standalone pattern), not here.
    check("a.sched-owner-done", owner.state == FiberState.DONE && owner.blockedOn == null,
        "state=" + owner.state + " blockedOn=" + owner.blockedOn);
    check("a.sched-waiter-done", waiter.state == FiberState.DONE && waiter.blockedOn == null,
        "state=" + waiter.state + " blockedOn=" + waiter.blockedOn);
    standaloneClaimAndShare();
  }

  /**
   * Standalone replication of the Leg A fast-lane claim/update/share (gate
   * still on, same carrier thread, same zero-CAS path): the owner claims,
   * evaluates once, and publishes; the waiter then shares the indirection.
   * Driven with {@link Dispatcher#run} off-scheduler, so no
   * done-storage release clears the terminal registers in either mode and
   * the original {@code DONE && r0 == value} conjunctions stay exact under
   * both runtimes (LitmusCheck L3/L4 pattern).
   */
  private static void standaloneClaimAndShare() {
    Con value = con(43);
    CountingBody body = new CountingBody(value);
    Thunk t = new Thunk(body.entry());
    Fiber owner = freshFiber();
    owner.reserve(0, 2);
    owner.pushInfo(Stop.frame(0, 1));
    owner.next = new EnterThunk(t).entry();
    int stOwn = Dispatcher.run(owner);
    check("a.owner-done",
        stOwn == Abi.DONE && owner.r[0] == value && body.count == 1,
        "st=" + stOwn + " r0=" + owner.r[0] + " count=" + body.count);
    check("a.share-published", t.stateAcquire() == Thunk.INDIRECTION && t.payload() == value,
        "state=" + t.stateAcquire());
    Fiber waiter = freshFiber();
    waiter.reserve(0, 1);
    waiter.pushInfo(Stop.frame(0, 1));
    waiter.next = new EnterThunk(t).entry();
    int stWait = Dispatcher.run(waiter);
    check("a.waiter-shares", stWait == Abi.DONE && waiter.r[0] == value,
        "st=" + stWait + " r0=" + waiter.r[0]);
  }

  /** (Re-)register the test thread as the single carrier (idempotent). */
  private static void ensureCarrier() {
    RtsSwitchPoints.registerSingleCarrier(Thread.currentThread());
  }

  /** Entering your own blackhole raises {@code <<loop>>} on the fast lane. */
  private static void selfBlackholeLoop() {
    Con value = con(7);
    Thunk t = new Thunk(new ConstBody(value).entry());
    Fiber f = freshFiber();
    f.reserve(0, 2);
    int stClaim = t.enter(f);
    check("a.loop-claim", stClaim == Abi.CONTINUE && t.stateAcquire() == Thunk.BLACKHOLE,
        "st=" + stClaim + " state=" + t.stateAcquire());
    int stLoop = t.enter(f);
    check("a.loop-raises",
        stLoop == Abi.RAISE && f.raised != null && f.raised.payload() == RtsExceptions.nonTermination(),
        "st=" + stLoop + " raised=" + f.raised);
    check("a.loop-still-blackhole", t.stateAcquire() == Thunk.BLACKHOLE,
        "state=" + t.stateAcquire());
    t.revertBlackhole();
    check("a.loop-reverted", t.stateAcquire() == Thunk.UNEVALUATED, "state=" + t.stateAcquire());
  }

  /**
   * Same-capability two-fiber contention: the waiter parks on the owner's
   * blackhole (locked {@link ContendedBlackhole} install even on the
   * carrier) and the owner's plain update wakes it with the value.
   */
  private static void sameCapTwoFiberContention(Scheduler s) {
    Con value = con(11);
    Thunk t = new Thunk(new ConstBody(value).entry());
    Fiber owner = freshFiber();
    owner.reserve(0, 2);
    int stClaim = t.enter(owner);
    if (stClaim != Abi.CONTINUE) {
      check("a.contend-owner-claims", false, "st=" + stClaim);
      return;
    }
    check("a.contend-owner-claims", true, "");
    Fiber waiter = freshFiber();
    waiter.reserve(0, 1);
    waiter.r[0] = t;
    waiter.next = ReEnter.frame();
    int stWait = t.enter(waiter);
    check("a.contend-waiter-parks", stWait == Abi.BLOCK && waiter.blockedOn == t,
        "st=" + stWait + " blockedOn=" + waiter.blockedOn);
    owner.r[0] = value;
    t.publish(value);
    check("a.contend-published", t.stateAcquire() == Thunk.INDIRECTION && t.payload() == value,
        "state=" + t.stateAcquire());
    check("a.contend-waiter-woken", waiter.blockedOn == null, "blockedOn=" + waiter.blockedOn);
    waiter.r[0] = t;
    waiter.next = ReEnter.frame();
    int stShare = t.enter(waiter);
    check("a.contend-waiter-shares", stShare == Abi.RETURN && waiter.r[0] == value,
        "st=" + stShare + " r0=" + waiter.r[0]);
  }

  /**
   * L4 under the gate: an owner-death revert restores {@code UNEVALUATED}
   * and wakes the parked waiter, which then claims and completes.
   */
  private static void ownerDeathRevertWakes(Scheduler s) {
    Con value = con(13);
    Thunk t = new Thunk(new ConstBody(value).entry());
    Fiber owner = freshFiber();
    owner.reserve(0, 2);
    int stClaim = t.enter(owner);
    if (stClaim != Abi.CONTINUE) {
      check("a.revert-owner-claims", false, "st=" + stClaim);
      return;
    }
    check("a.revert-owner-claims", true, "");
    Fiber waiter = freshFiber();
    waiter.reserve(0, 1);
    waiter.r[0] = t;
    waiter.next = ReEnter.frame();
    int stWait = t.enter(waiter);
    if (!(stWait == Abi.BLOCK && waiter.blockedOn == t)) {
      check("a.revert-waiter-parks", false, "st=" + stWait);
      return;
    }
    check("a.revert-waiter-parks", true, "");
    // Simulate owner death (what Fiber.revertOwnedBlackholes does).
    t.revertBlackhole();
    check("a.revert-unevaluated", t.stateAcquire() == Thunk.UNEVALUATED,
        "state=" + t.stateAcquire());
    check("a.revert-wakes", waiter.blockedOn == null, "blockedOn=" + waiter.blockedOn);
    Fiber retry = freshFiber();
    retry.reserve(0, 2);
    int stRetry = t.enter(retry);
    check("a.revert-retry-claims", stRetry == Abi.CONTINUE, "st=" + stRetry);
    retry.r[0] = value;
    t.publish(value);
    check("a.revert-retry-publishes", t.payload() == value, "payload=" + t.payload());
  }

  /** The bounded direct forcers claim through the same single-carrier lane. */
  private static void directForcersFastLane() {
    Con value = con(17);
    Info retInfo = Info.block(DUMMY_CODE, 0, Abi.RETURN_POINT, "zc40-ret", 0, 0, 0, 0);
    Fiber f = freshFiber();
    f.pushInfo(retInfo);
    int depth = f.stackDepthRefs();
    Thunk t = new Thunk(new ConstBody(value).entry());
    boolean fastRuntime =
        Boolean.getBoolean("ghcjvm.fastRuntime") || Boolean.getBoolean("ghcjvm.allowUserFfi");
    int stForce = Thunk.forceDirect(f, t, retInfo, depth);
    if (fastRuntime) {
      check("a.forceDirect-inline",
          (stForce == Integer.MIN_VALUE || stForce == Abi.RETURN)
              && f.r[0] == value && t.stateAcquire() == Thunk.INDIRECTION,
          "st=" + stForce + " r0=" + f.r[0] + " state=" + t.stateAcquire());
    } else {
      check("a.forceDirect-declines", stForce == Abi.ENTER && f.r[0] == t, "st=" + stForce);
      f.popFrame(retInfo);
    }
    // tryClaimUnevaluated fast lane: true once, false when already claimed.
    Thunk u = new Thunk(new ConstBody(value).entry());
    Fiber g = freshFiber();
    check("a.tryClaim-fast-true", u.tryClaimUnevaluated(g), "fast claim refused");
    check("a.tryClaim-fast-false", !u.tryClaimUnevaluated(freshFiber()), "double claim allowed");
    check("a.tryClaim-state", u.stateAcquire() == Thunk.BLACKHOLE, "state=" + u.stateAcquire());
  }

  // ------------------------------------------------------------------
  // Leg B: invalidate first, then concurrent multi-thread stress (CAS).
  // ------------------------------------------------------------------

  private static void invalidationThenStressLeg() {
    RtsSwitchPoints.resetForTests();
    // Widening before any concurrent access: the invalidation (and its
    // global safepoint) completes before the stress threads start, so every
    // claim/update below takes the atomic CAS fallback bit-for-bit.
    RtsSwitchPoints.invalidateSingleCapability();
    try {
      check("b.gate-off", !RtsSwitchPoints.isSingleCapability()
          && !RtsSwitchPoints.isSingleCarrierFast(), "gate survived invalidation");
      contendedSingleEvalStress();
      waiterWakeupStress();
      selfLoopFallback();
    } finally {
      RtsSwitchPoints.resetForTests();
    }
  }

  /** L1/L2: contended claim elects exactly one evaluator, payload never torn. */
  private static void contendedSingleEvalStress() {
    int rounds = 200;
    int contenders = 4;
    int doubleClaim = 0;
    int overwritten = 0;
    int interrupted = 0;
    for (int round = 0; round < rounds; round++) {
      CountingBody body = new CountingBody(con(1000 + round));
      Thunk t = new Thunk(body.entry());
      AtomicInteger winners = new AtomicInteger();
      Object[] winnerSlot = new Object[1];
      CountDownLatch gate = new CountDownLatch(1);
      Thread[] racers = new Thread[contenders];
      for (int i = 0; i < contenders; i++) {
        final Fiber f = freshFiber();
        final Object mine = new Object();
        racers[i] = new Thread(() -> {
          awaitGate(gate);
          f.reserve(0, 1);
          f.r[0] = t;
          int st = t.enter(f);
          if (st == Abi.CONTINUE) {
            winners.incrementAndGet();
            synchronized (winnerSlot) {
              if (winnerSlot[0] == null) {
                winnerSlot[0] = mine;
              }
            }
            t.publish(mine);
          }
        }, "zc40-claim-" + i);
      }
      for (Thread th : racers) {
        th.start();
      }
      gate.countDown();
      boolean joined = true;
      for (Thread th : racers) {
        try {
          th.join();
        } catch (InterruptedException e) {
          Thread.currentThread().interrupt();
          joined = false;
        }
      }
      if (!joined) {
        interrupted++;
        continue;
      }
      if (winners.get() != 1) {
        doubleClaim++;
        continue;
      }
      if (t.stateAcquire() != Thunk.INDIRECTION || t.payload() != winnerSlot[0]) {
        overwritten++;
      }
    }
    check("b.stress-single-eval", doubleClaim == 0, "double/no claim in " + doubleClaim + " rounds");
    check("b.stress-no-overwrite", overwritten == 0, "overwritten in " + overwritten + " rounds");
    check("b.stress-uninterrupted", interrupted == 0, "interrupted in " + interrupted + " rounds");
  }

  /** L3: every parker wakes with the published value, none orphaned. */
  private static void waiterWakeupStress() {
    int rounds = 100;
    int parkers = 3;
    int lost = 0;
    int interrupted = 0;
    for (int round = 0; round < rounds; round++) {
      Con value = con(2000 + round);
      Thunk t = new Thunk(new ConstBody(value).entry());
      Fiber owner = freshFiber();
      owner.reserve(0, 2);
      if (t.enter(owner) != Abi.CONTINUE) {
        lost++;
        continue;
      }
      CountDownLatch gate = new CountDownLatch(1);
      Fiber[] ws = new Fiber[parkers];
      Thread[] ths = new Thread[parkers];
      for (int i = 0; i < parkers; i++) {
        final Fiber w = freshFiber();
        ws[i] = w;
        ths[i] = new Thread(() -> {
          awaitGate(gate);
          w.reserve(0, 1);
          w.r[0] = t;
          w.next = ReEnter.frame();
          t.enter(w);
        }, "zc40-park-" + i);
      }
      for (Thread th : ths) {
        th.start();
      }
      gate.countDown();
      for (Thread th : ths) {
        try {
          th.join();
        } catch (InterruptedException e) {
          Thread.currentThread().interrupt();
        }
      }
      owner.r[0] = value;
      t.publish(value);
      for (Fiber w : ws) {
        if (w.blockedOn != null) {
          lost++;
          break;
        }
      }
      if (t.payload() != value) {
        lost++;
      }
    }
    check("b.wakeup-none-lost", lost == 0, "lost wakeup/payload in " + lost + " rounds");
    check("b.wakeup-uninterrupted", interrupted == 0, "interrupted in " + interrupted + " rounds");
  }

  /** Self-entry still raises {@code <<loop>>} on the CAS fallback. */
  private static void selfLoopFallback() {
    Thunk t = new Thunk(new ConstBody(con(3)).entry());
    Fiber f = freshFiber();
    f.reserve(0, 2);
    int stClaim = t.enter(f);
    check("b.loop-claim", stClaim == Abi.CONTINUE, "st=" + stClaim);
    int stLoop = t.enter(f);
    check("b.loop-raises",
        stLoop == Abi.RAISE && f.raised != null && f.raised.payload() == RtsExceptions.nonTermination(),
        "st=" + stLoop + " raised=" + f.raised);
  }

  // ------------------------------------------------------------------
  // Leg C: C2 inline budgets for the hot claim/update/read methods.
  // ------------------------------------------------------------------

  private static void bytecodeBudgetLeg() throws Exception {
    // FreqInlineSize (325B) is the hard ceiling for every hot method; the
    // three hottest (claim, update, enter) must additionally clear MaxInlineSize
    // (250B) so C2 inlines them at every lazy call site.
    budget("enter", 250);
    budget("claimUnevaluated", 250);
    budget("publish", 250);
    budget("publishGeneral", 325);
    budget("tryClaimUnevaluated", 325);
    budget("slotAcquire", 325);
    budget("stateAcquire", 325);
    budget("payload", 325);
    budget("unwrapWhnfOrNull", 325);
  }

  private static void budget(String method, int max) throws Exception {
    int size = codeSize(Thunk.class, method);
    check("c.bytecode-" + method + "-present", size >= 0, "missing");
    check("c.bytecode-" + method + "-under-" + max, size >= 0 && size <= max,
        method + "=" + size + "B");
    System.out.println("zc40-bytecode " + method + "=" + size + "B");
  }

  private static int codeSize(Class<?> c, String method) throws Exception {
    String res = c.getSimpleName() + ".class";
    try (var raw = c.getResourceAsStream(res)) {
      if (raw == null) {
        throw new AssertionError("no class resource " + res);
      }
      byte[] bytes = raw.readAllBytes();
      ClassModel cm = ClassFile.of().parse(bytes);
      for (MethodModel mm : cm.methods()) {
        if (!mm.methodName().stringValue().equals(method)) {
          continue;
        }
        var code = mm.code();
        if (code.isEmpty()) {
          return -1;
        }
        CodeModel cmodel = code.get();
        int sum = 0;
        for (CodeElement e : cmodel) {
          if (e instanceof Instruction i) {
            sum += i.sizeInBytes();
          }
        }
        return sum;
      }
    }
    return -1;
  }

  // ------------------------------------------------------------------
  // Fixtures (check-local; mirrors the sibling blackhole/litmus checks).
  // ------------------------------------------------------------------

  private static final Code DUMMY_CODE =
      new Code() {
        @Override
        public int run(int label, Fiber f) {
          return f.fault("zc40 dummy");
        }

        @Override
        public Info info(int label) {
          return null;
        }
      };

  private static final class ConstBody extends Code {
    private final Con value;
    private final Info self;

    ConstBody(Con value) {
      this.value = value;
      this.self = Info.thunk(this, 0, "zc40-const");
    }

    Info entry() {
      return self;
    }

    @Override
    public int run(int label, Fiber f) {
      f.r[0] = value;
      return Abi.RETURN;
    }

    @Override
    public Info info(int label) {
      return self;
    }
  }

  private static final class CountingBody extends Code {
    private final Con value;
    private final Info self;
    int count;

    CountingBody(Con value) {
      this.value = value;
      this.self = Info.thunk(this, 0, "zc40-counting");
    }

    Info entry() {
      return self;
    }

    @Override
    public int run(int label, Fiber f) {
      count++;
      f.r[0] = value;
      return Abi.RETURN;
    }

    @Override
    public Info info(int label) {
      return self;
    }
  }

  private static final class EnterThunk extends Code {
    private final Thunk thunk;
    private final Info self;

    EnterThunk(Thunk thunk) {
      this.thunk = thunk;
      this.self = Info.block(this, 0, Abi.FUNCTION, "zc40-enter-thunk", 0, 0, 0, 0);
    }

    Info entry() {
      return self;
    }

    @Override
    public int run(int label, Fiber f) {
      f.r[0] = thunk;
      return Abi.ENTER;
    }

    @Override
    public Info info(int label) {
      return self;
    }
  }
}
