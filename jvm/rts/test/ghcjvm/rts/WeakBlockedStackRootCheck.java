// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.util.List;

/**
 * T7970 pixel shape: a weak whose key is held ONLY by a BLOCKED fiber's own
 * stack must survive the pass.
 *
 * <p>Pinned oracle (upstream GHC testsuite {@code concurrent/should_run/T7970},
 * {@code T7970.stdout}): {@code main} blocks in {@code takeMVar} on an MVar
 * reachable only from its own stack, with an {@code IORef} key (also
 * stack-held) under a {@code mkWeakIORef} finalizer. Native prints the weak
 * alive before AND after the {@code BlockedIndefinitely} catch and runs no
 * finalizer. The pre-fix pass kills that weak (early Haskell finalizer +
 * dead {@code deRefWeak}) because a {@code CONDITIONAL} fiber is never
 * marked: the fixed-point loop retains a waiter only when its resource is
 * already marked, and a self-reachable MVar never is. See Note [Blocked-fiber
 * stacks stay roots for weak liveness] in {@link WeakTrace}.
 *
 * <p>Legs: the register lane (key in {@code r[0]} across the take park) and
 * the stack lane (key pushed on {@code rs[]}) both stay live with zero
 * deaths; the wait edge still classifies {@code CONDITIONAL} and the
 * census still reports the waiter unretained (deadlock delivery inputs are
 * unchanged — only weak-key liveness is repaired); an unrooted key still
 * dies; a key held only by a {@code DONE} fiber's stack still dies; the
 * pass entry gate still refuses a non-{@code BLOCKED} trigger.
 */
public final class WeakBlockedStackRootCheck {
  private WeakBlockedStackRootCheck() {}

  private static int failures;

  private static void check(String leg, boolean cond, String detail) {
    if (cond) {
      System.out.println("ok " + leg);
    } else {
      failures++;
      System.out.println("NOT OK " + leg + ": " + detail);
    }
  }

  private static final Info BOX_INFO =
      Info.constructor("WeakBlockedStackRoot.Box", 1, new byte[] {Abi.REP_REF});

  private static Con box(Object payload) {
    return new Con.R1(BOX_INFO, payload);
  }

  private static final class FailCode extends Code {
    @Override
    public int run(int label, Fiber f) {
      return f.fault("entered during weak-blocked-stack-root check");
    }

    @Override
    public Info info(int label) {
      return null;
    }
  }

  private static final FailCode ACT_BODY = new FailCode();

  private static Pap act() {
    return Pap.ofFunction(
        Info.blockWithFormal(ACT_BODY, 0, Abi.FUNCTION, "weak-blocked-act", 0, 0, 1, 0, 0));
  }

  private static Fiber fresh() {
    Fiber f = new Fiber(Abi.DEFAULT_FUEL, 64, false);
    f.pushInfo(Stop.frame(0, 1));
    return f;
  }

  /** Park a fiber on an empty MVar through the real take path. */
  private static Fiber parkOn(MVar m) {
    Fiber f = fresh();
    f.next = ReEnter.frame();
    int st = m.take(f);
    if (st != Abi.BLOCK || f.state != FiberState.BLOCKED) {
      throw new AssertionError("park setup status=" + st + " state=" + f.state);
    }
    return f;
  }

  /**
   * T7970 regression: both stack-held keys of an MVar-blocked fiber survive
   * a pass whose snapshot roots nothing else. Pre-fix this reports 2 deaths
   * (the early-finalizer shape); post-fix it reports 0 with both weaks live.
   */
  private static void blockedStackKeysSurvive() throws Exception {
    Weak.resetForTest();
    try {
      Fiber mut = fresh();
      MVar gate = new MVar();
      // IORef-shaped key (T7970's `ref`): a MutVar staged in the register
      // lane across the take park (take preserves r[0] on a pure BLOCK).
      MutVar keyReg = new MutVar(box("io-ref-cell"));
      Object valReg = box("reg-v");
      Object actReg = act();
      Weak.mk(mut, keyReg, valReg, actReg);
      Weak wReg = (Weak) mut.r[0];
      // Stack-lane key: a plain box pushed on rs[] after the park.
      Object keyStack = box("stack-key");
      Object valStack = box("stack-v");
      Object actStack = act();
      Weak.mk(mut, keyStack, valStack, actStack);
      Weak wStack = (Weak) mut.r[0];

      Fiber blocked = fresh();
      blocked.r[0] = keyReg;
      blocked.next = ReEnter.frame();
      int st = gate.take(blocked);
      if (st != Abi.BLOCK || blocked.state != FiberState.BLOCKED) {
        throw new AssertionError("park setup status=" + st + " state=" + blocked.state);
      }
      if (!blocked.reserve(0, 1)) {
        throw new AssertionError("stack setup");
      }
      blocked.pushR(keyStack);

      RootSnapshot snap = new RootSnapshot.Builder().addFiber(blocked).build();
      check("t7970.park-class",
          snap.fibers().get(0).park == RootSnapshot.ParkClass.CONDITIONAL,
          String.valueOf(snap.fibers().get(0).park));
      WeakTrace.PassResult r = WeakTrace.runPass(blocked, snap);
      check("t7970.no-deaths",
          !r.aborted && r.deaths == 0,
          "aborted=" + r.aborted + " deaths=" + r.deaths);
      Fiber probe = fresh();
      check("t7970.reg-key-live",
          wReg.stateAcquire() == Weak.LIVE
              && Weak.deRef(probe, wReg) == Abi.RETURN && probe.w[0] == 1
              && probe.r[0] == valReg,
          "state=" + wReg.stateAcquire() + " w0=" + probe.w[0]);
      check("t7970.stack-key-live",
          wStack.stateAcquire() == Weak.LIVE
              && Weak.deRef(probe, wStack) == Abi.RETURN && probe.w[0] == 1
              && probe.r[0] == valStack,
          "state=" + wStack.stateAcquire() + " w0=" + probe.w[0]);
      // Deadlock-delivery inputs are untouched by the liveness repair: the
      // self-reachable waiter stays census-unretained (still a
      // BlockedIndefinitely candidate), exactly as before.
      boolean[] flags = r.censusRetainedCopy();
      check("t7970.waiter-still-unretained",
          flags != null && flags.length == 1 && !flags[0],
          "flags=" + java.util.Arrays.toString(flags));
    } finally {
      Weak.resetForTest();
    }
  }

  /**
   * Anti-over-retention pins (hold pre- and post-fix): an unrooted key still
   * dies, and a key held only by a DONE fiber's stack still dies.
   */
  private static void deadKeysStillDie() throws Exception {
    Weak.resetForTest();
    try {
      Fiber mut = fresh();
      MVar gate = new MVar();
      Fiber blocked = parkOn(gate);
      // Unrooted key: referenced from no fiber lane at all.
      Object lost = box("unrooted");
      Weak.mk(mut, lost, box("unrooted-v"), act());
      Weak wLost = (Weak) mut.r[0];
      // DONE-held key: staged on a DONE fiber's stack, which contributes
      // no roots (DONE fibers are never marked).
      Object doneHeld = box("done-held");
      Fiber done = fresh();
      if (!done.reserve(0, 1)) {
        throw new AssertionError("done stack setup");
      }
      done.pushR(doneHeld);
      done.state = FiberState.DONE;
      Weak.mk(mut, doneHeld, box("done-v"), act());
      Weak wDone = (Weak) mut.r[0];

      RootSnapshot snap =
          new RootSnapshot.Builder().addFiber(blocked).addFiber(done).build();
      WeakTrace.PassResult r = WeakTrace.runPass(blocked, snap);
      check("deadkeys.two-deaths",
          !r.aborted && r.deaths == 2,
          "aborted=" + r.aborted + " deaths=" + r.deaths);
      Fiber probe = fresh();
      check("deadkeys.unrooted-dies",
          wLost.stateAcquire() != Weak.LIVE
              && Weak.deRef(probe, wLost) == Abi.RETURN && probe.w[0] == 0,
          "state=" + wLost.stateAcquire() + " w0=" + probe.w[0]);
      check("deadkeys.done-held-dies",
          wDone.stateAcquire() != Weak.LIVE
              && Weak.deRef(probe, wDone) == Abi.RETURN && probe.w[0] == 0,
          "state=" + wDone.stateAcquire() + " w0=" + probe.w[0]);
    } finally {
      Weak.resetForTest();
    }
  }

  /** The pass entry gate still refuses a non-BLOCKED trigger. */
  private static void entryGateStillRefuses() throws Exception {
    Weak.resetForTest();
    try {
      Fiber running = fresh();
      boolean threw = false;
      try {
        RootSnapshot snap = new RootSnapshot.Builder().addFiber(running).build();
        WeakTrace.runPass(running, snap);
      } catch (IllegalStateException e) {
        threw = e.getMessage() != null && e.getMessage().contains("REFUSED");
      }
      check("gate.running-refuses", threw, "no REFUSED gate");
    } finally {
      Weak.resetForTest();
    }
  }

  public static void main(String[] args) throws Exception {
    blockedStackKeysSurvive();
    deadKeysStillDie();
    entryGateStillRefuses();
    if (failures != 0) {
      System.out.println("weak-blocked-stack-root-cases FAILURES=" + failures);
      System.exit(1);
    }
    System.out.println("weak-blocked-stack-root-cases ok");
  }
}
