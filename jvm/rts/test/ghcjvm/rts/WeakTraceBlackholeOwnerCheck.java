// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.util.List;

/**
 * T15349 shape: a runtime thunk's administrative {@code blackholeOwner}
 * must not, by itself, seed phase-A retention of a {@code CONDITIONAL}
 * fiber.
 *
 * <p>Pinned oracle (upstream GHC testsuite {@code T15349}: {@code mfix}
 * over an {@code STRef} whose thunk blackholes its CAF while the fiber
 * blocks in {@code takeMVar} on an unreachable MVar). Native delivers
 * {@code BlockedIndefinitely}; the pre-fix pass census-retains the
 * blocked fiber through {@code CAF -> blackholeOwner -> markFiberOnto}
 * ({@code pushEdges} thunk edge), the scheduler idle walk skips it as
 * retained, and the program faults {@code root idle nonterminal}
 * instead of exiting 1 with the expected stderr. See Note [Blackhole
 * owner alone cannot retain a conditional fiber] in {@link WeakTrace}.
 *
 * <p>INV-QUAL-007 triad:
 *
 * <ul>
 *   <li>regression (red pre-fix, green post-fix): the blackholed-CAF
 *       owner on an unreachable MVar is census-unretained.
 *   <li>positive (+): a genuine wait edge (resource reachable from a
 *       root) still retains the same owner; a {@code STRONG} owner is
 *       still retained; the blocked fiber's stack-held weak key still
 *       lives in phase B with zero deaths.
 *   <li>negative (-): an unowned blackhole and a {@code DONE} owner
 *       retain nothing and abort nothing.
 * </ul>
 *
 * <p>Runtime closures are traced through {@link WeakTrace#runRuntimePass}
 * (the production {@code performGC} route); no thunk body is entered.
 */
public final class WeakTraceBlackholeOwnerCheck {
  private WeakTraceBlackholeOwnerCheck() {}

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
      Info.constructor("WeakTraceBlackholeOwner.Box", 1, new byte[] {Abi.REP_REF});

  private static Con box(Object payload) {
    return new Con.R1(BOX_INFO, payload);
  }

  private static final class FailCode extends Code {
    @Override
    public int run(int label, Fiber f) {
      return f.fault("entered during weak-trace-blackhole-owner check");
    }

    @Override
    public Info info(int label) {
      return null;
    }
  }

  private static final FailCode ACT_BODY = new FailCode();

  private static Pap act() {
    return Pap.ofFunction(
        Info.blockWithFormal(ACT_BODY, 0, Abi.FUNCTION, "weak-bh-act", 0, 0, 1, 0, 0));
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

  /** A blackholed CAF-shape thunk claimed by {@code owner} (no body runs). */
  private static Thunk blackholedBy(Fiber owner, String name) {
    Thunk caf = new Thunk(Info.thunk(new FailCode(), 0, name));
    if (!caf.tryClaimUnevaluated(owner)) {
      throw new AssertionError("blackhole claim setup for " + name);
    }
    if (caf.stateAcquire() != Thunk.BLACKHOLE || caf.blackholeOwner() != owner) {
      throw new AssertionError("blackhole owner setup for " + name);
    }
    return caf;
  }

  private static boolean retained(WeakTrace.PassResult r, int at) {
    boolean[] flags = r.censusRetainedCopy();
    return flags != null && at >= 0 && at < flags.length && flags[at];
  }

  private static String flags(WeakTrace.PassResult r) {
    return java.util.Arrays.toString(r.censusRetainedCopy());
  }

  /**
   * Regression: a CAF blackholed by a fiber blocked on an unreachable
   * (empty, unrooted) MVar must not census-retain that fiber in phase A.
   * Pre-fix the owner edge marks it retained; post-fix it stays a
   * {@code BlockedIndefinitely} candidate. Its stack-held weak key must
   * still live (phase B traces blocked stacks regardless of the census).
   */
  private static void conditionalOwnerNotRetainedByBlackhole() throws Exception {
    Weak.resetForTest();
    try {
      Fiber mut = fresh();
      Fiber owner = parkOn(new MVar());
      // Stack-held weak key (phase-B pin): reachable only from owner.
      Object keyStack = box("bh-stack-key");
      Object valStack = box("bh-stack-v");
      Weak.mk(mut, keyStack, valStack, act());
      Weak wStack = (Weak) mut.r[0];
      if (!owner.reserve(0, 1)) {
        throw new AssertionError("stack setup");
      }
      owner.pushR(keyStack);
      Thunk caf = blackholedBy(owner, "T15349.caf");

      RootSnapshot snap =
          new RootSnapshot.Builder()
              .addFiber(owner)
              .cafs(List.<Object>of(caf))
              .build();
      check("reg.park-class",
          snap.fibers().get(0).park == RootSnapshot.ParkClass.CONDITIONAL,
          String.valueOf(snap.fibers().get(0).park));
      WeakTrace.PassResult r = WeakTrace.runRuntimePass(owner, snap, null);
      check("reg.no-abort", !r.aborted, "reason=" + r.abortReason);
      check("reg.census-unretained", !retained(r, 0), "flags=" + flags(r));
      check("reg.zero-deaths", !r.aborted && r.deaths == 0, "deaths=" + r.deaths);
      Fiber probe = fresh();
      check("phaseb.stack-key-live",
          wStack.stateAcquire() == Weak.LIVE
              && Weak.deRef(probe, wStack) == Abi.RETURN && probe.w[0] == 1
              && probe.r[0] == valStack,
          "state=" + wStack.stateAcquire() + " w0=" + probe.w[0]);
    } finally {
      Weak.resetForTest();
    }
  }

  /**
   * Positive: the same blackholed owner retains through its genuine
   * wait edge once the waited-on MVar is reachable from a root, and a
   * {@code STRONG} (running) owner is retained exactly as before.
   */
  private static void genuineRootsStillRetain() throws Exception {
    Weak.resetForTest();
    try {
      // Wait-edge arm: reachable MVar resource + blackholed CAF owner.
      MVar gate = new MVar();
      Fiber waiter = parkOn(gate);
      Thunk cafWait = blackholedBy(waiter, "T15349.wait-caf");
      RootSnapshot waitSnap =
          new RootSnapshot.Builder()
              .addFiber(waiter)
              .cafs(List.<Object>of(cafWait))
              .statics(List.<Object>of(gate))
              .build();
      WeakTrace.PassResult rw = WeakTrace.runRuntimePass(waiter, waitSnap, null);
      check("pos.wait-no-abort", !rw.aborted, "reason=" + rw.abortReason);
      check("pos.wait-resource-retains", retained(rw, 0), "flags=" + flags(rw));

      // STRONG arm: running owner of a rooted blackholed CAF.
      Fiber parked = parkOn(new MVar());
      Fiber strong = fresh();
      Thunk cafStrong = blackholedBy(strong, "T15349.strong-caf");
      RootSnapshot strongSnap =
          new RootSnapshot.Builder()
              .addFiber(parked)
              .addFiber(strong)
              .cafs(List.<Object>of(cafStrong))
              .build();
      check("pos.strong-park-class",
          strongSnap.fibers().get(1).park == RootSnapshot.ParkClass.STRONG,
          String.valueOf(strongSnap.fibers().get(1).park));
      WeakTrace.PassResult rs = WeakTrace.runRuntimePass(parked, strongSnap, null);
      check("pos.strong-no-abort", !rs.aborted, "reason=" + rs.abortReason);
      check("pos.strong-owner-retains", retained(rs, 1), "flags=" + flags(rs));
      check("pos.strong-parker-unretained", !retained(rs, 0), "flags=" + flags(rs));
    } finally {
      Weak.resetForTest();
    }
  }

  /**
   * Negative: an unowned blackhole (contended carrier, null owner) and
   * a blackhole owned by a {@code DONE} fiber retain nothing, abort
   * nothing, and kill nothing.
   */
  private static void unownedAndDoneOwnersRetainNothing() throws Exception {
    Weak.resetForTest();
    try {
      Fiber parked = parkOn(new MVar());
      Thunk unowned = new Thunk(Info.thunk(new FailCode(), 0, "T15349.unowned"));
      if (!unowned.tryClaimForTest() || unowned.blackholeOwner() != null) {
        throw new AssertionError("unowned blackhole setup");
      }
      RootSnapshot unownedSnap =
          new RootSnapshot.Builder()
              .addFiber(parked)
              .cafs(List.<Object>of(unowned))
              .build();
      WeakTrace.PassResult ru = WeakTrace.runRuntimePass(parked, unownedSnap, null);
      check("neg.unowned-no-abort", !ru.aborted, "reason=" + ru.abortReason);
      check("neg.unowned-unretained", !retained(ru, 0), "flags=" + flags(ru));

      Fiber parked2 = parkOn(new MVar());
      Fiber done = fresh();
      done.state = FiberState.DONE;
      Thunk doneCaf = blackholedBy(done, "T15349.done-caf");
      RootSnapshot doneSnap =
          new RootSnapshot.Builder()
              .addFiber(parked2)
              .addFiber(done)
              .cafs(List.<Object>of(doneCaf))
              .build();
      WeakTrace.PassResult rd = WeakTrace.runRuntimePass(parked2, doneSnap, null);
      check("neg.done-no-abort", !rd.aborted, "reason=" + rd.abortReason);
      check("neg.done-owner-unretained", !retained(rd, 1), "flags=" + flags(rd));
      check("neg.done-parker-unretained", !retained(rd, 0), "flags=" + flags(rd));
    } finally {
      Weak.resetForTest();
    }
  }

  public static void main(String[] args) throws Exception {
    conditionalOwnerNotRetainedByBlackhole();
    genuineRootsStillRetain();
    unownedAndDoneOwnersRetainNothing();
    if (failures != 0) {
      System.out.println("weak-trace-blackhole-owner-cases FAILURES=" + failures);
      System.exit(1);
    }
    System.out.println("weak-trace-blackhole-owner-cases ok");
  }
}
