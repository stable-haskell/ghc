// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.util.HashSet;
import java.util.List;

/**
 * Phase-B label pin (ADR 0023 H3; W180 follow-up): {@code FiberRoots.label}
 * is a conditional edge source, never a pass root. Phase B traces every
 * non-DONE fiber's stack contents for weak-key liveness (see Note
 * [Blocked-fiber stacks stay roots for weak liveness] in {@link WeakTrace}),
 * but it must not root a blocked waiter's label merely because the waiter's
 * contents were traced, and a holder reached only through Phase-B tracing
 * (a transitive chain with no Phase-A census root) must not root its
 * label either. The label still survives when it is itself a stack slot,
 * and when a genuinely reached holder marks the fiber in Phase A.
 *
 * <p>Legs: a weak keyed only on a blocked waiter's label dies (census
 * false); the same label staged as a stack slot survives with census still
 * false; an explicitly rooted holder keeps the label; a transitive holder
 * chain hanging off a blocked fiber's lane keeps no labels and dies along
 * with an unrooted neighbor; a zero-object budget aborts fail-closed with
 * zero deaths and the weak left live.
 */
public final class WeakTracePhaseBLabelCheck {
  private WeakTracePhaseBLabelCheck() {}

  private static int failures;

  private static void check(String leg, boolean cond, String detail) {
    if (cond) {
      System.out.println("ok " + leg);
    } else {
      failures++;
      System.out.println("NOT OK " + leg + ": " + detail);
    }
  }

  private static final class FailCode extends Code {
    @Override
    public int run(int label, Fiber f) {
      return f.fault("entered during phaseb-label check");
    }

    @Override
    public Info info(int label) {
      return null;
    }
  }

  private static final FailCode NEVER = new FailCode();
  private static final Info BOOT_INFO =
      Info.blockWithFormal(NEVER, 0, Abi.FUNCTION, "phaseb-label-boot", 0, 1, 0, 0, 0);
  private static final Info DUMMY0 =
      Info.blockWithFormal(NEVER, 0, Abi.FUNCTION, "phaseb-label-dummy", 0, 0, 0, 0, 0);
  private static final Info BOX_INFO =
      Info.constructor("WeakTracePhaseBLabel.Box", 1, new byte[] {Abi.REP_REF});

  private static Con box(Object payload) {
    return new Con.R1(BOX_INFO, payload);
  }

  private static Fiber fresh() {
    Fiber f = new Fiber(Abi.DEFAULT_FUEL, 64, false);
    f.pushInfo(Stop.frame(0, 1));
    return f;
  }

  private static Fiber newRoot(Scheduler s) {
    return s.newRoot(0, 1000, 64, false, DUMMY0, false);
  }

  /**
   * A fork child parked (CONDITIONAL) on a private unreached MVar: without
   * a reached holder or resource the pass leaves it census-unretained.
   */
  private static Fiber condChild(Scheduler s, Fiber parent) {
    Fiber c = s.forkConfigured(parent, BOOT_INFO, box("run"), 0, false);
    c.next = ReEnter.frame();
    c.mount(s.caps.get(0));
    try {
      int st = new MVar().take(c);
      if (st != Abi.BLOCK || c.state != FiberState.BLOCKED) {
        throw new AssertionError("condChild park status=" + st + " state=" + c.state);
      }
    } finally {
      c.saveAndUnmount();
    }
    return c;
  }

  private static HashSet<Object> deathKeys(WeakTrace.PassResult p) {
    HashSet<Object> keys = new HashSet<>();
    for (WeakTrace.Death d : p.deathRecords) {
      keys.add(d.key);
    }
    return keys;
  }

  /** Regression: the label alone on a blocked waiter is not a Phase-B root. */
  private static void labelAloneDies() throws Exception {
    Weak.resetForTest();
    try {
      Scheduler s = new Scheduler(1);
      Fiber parent = newRoot(s);
      Fiber child = condChild(s, parent);
      ByteArray label = new ByteArray(4);
      child.label = label;
      Fiber mut = fresh();
      if (Weak.mkNoFinalizer(mut, label, box("v")) != Abi.RETURN) {
        throw new AssertionError("mk refused");
      }
      RootSnapshot snap = new RootSnapshot.Builder().addFiber(child).build();
      WeakTrace.PassResult r = WeakTrace.runPass(child, snap);
      check("phaseb-label.alone-dies",
          !r.aborted && r.deaths == 1 && deathKeys(r).contains(label),
          "aborted=" + r.aborted + " reason=" + r.abortReason + " deaths=" + r.deaths);
      boolean[] flags = r.censusRetainedCopy();
      check("phaseb-label.alone-census-false",
          flags != null && flags.length == 1 && !flags[0],
          "flags=" + java.util.Arrays.toString(flags));
    } finally {
      Weak.resetForTest();
    }
  }

  /** Positive: the same label as a genuine stack slot survives Phase B. */
  private static void labelOnStackSurvives() throws Exception {
    Weak.resetForTest();
    try {
      Scheduler s = new Scheduler(1);
      Fiber parent = newRoot(s);
      Fiber child = condChild(s, parent);
      ByteArray label = new ByteArray(4);
      child.label = label;
      if (!child.reserve(0, 1)) {
        throw new AssertionError("stack setup");
      }
      child.pushR(label);
      Fiber mut = fresh();
      if (Weak.mkNoFinalizer(mut, label, box("v")) != Abi.RETURN) {
        throw new AssertionError("mk refused");
      }
      RootSnapshot snap = new RootSnapshot.Builder().addFiber(child).build();
      WeakTrace.PassResult r = WeakTrace.runPass(child, snap);
      check("phaseb-label.stack-key-survives",
          !r.aborted && r.deaths == 0,
          "aborted=" + r.aborted + " reason=" + r.abortReason + " deaths=" + r.deaths);
      boolean[] flags = r.censusRetainedCopy();
      check("phaseb-label.stack-key-census-false",
          flags != null && flags.length == 1 && !flags[0],
          "flags=" + java.util.Arrays.toString(flags));
    } finally {
      Weak.resetForTest();
    }
  }

  /** Positive: an explicitly rooted holder keeps the Phase-A label. */
  private static void rootedHolderSurvives() throws Exception {
    Weak.resetForTest();
    try {
      Scheduler s = new Scheduler(1);
      Fiber parent = newRoot(s);
      Fiber child = condChild(s, parent);
      ByteArray label = new ByteArray(4);
      child.label = label;
      Fiber mut = fresh();
      if (Weak.mkNoFinalizer(mut, label, box("v")) != Abi.RETURN) {
        throw new AssertionError("mk refused");
      }
      RootSnapshot snap = new RootSnapshot.Builder()
          .addFiber(child).rtsRoots(List.of(child.threadId)).build();
      WeakTrace.PassResult r = WeakTrace.runPass(child, snap);
      check("phaseb-label.rooted-holder-survives",
          !r.aborted && r.deaths == 0,
          "aborted=" + r.aborted + " reason=" + r.abortReason + " deaths=" + r.deaths);
    } finally {
      Weak.resetForTest();
    }
  }

  /**
   * Negative: a transitive holder chain reachable only from a blocked
   * fiber's lane (Phase B, no census roots) keeps no labels; an unrooted
   * neighbor key dies with them.
   */
  private static void transitiveChainKeepsNoLabels() throws Exception {
    Weak.resetForTest();
    try {
      Scheduler s = new Scheduler(1);
      Fiber parent = newRoot(s);
      Fiber a = condChild(s, parent);
      Fiber b = condChild(s, parent);
      ByteArray aLabel = new ByteArray(4);
      ByteArray bLabel = new ByteArray(4);
      a.label = aLabel;
      b.label = bLabel;
      a.writeHandoffRef(0, b.threadId);
      Object neighbor = box("neighbor");
      Fiber mut = fresh();
      Weak.mkNoFinalizer(mut, aLabel, box("va"));
      Weak.mkNoFinalizer(mut, bLabel, box("vb"));
      Weak.mkNoFinalizer(mut, neighbor, box("vn"));
      RootSnapshot snap =
          new RootSnapshot.Builder().addFiber(a).addFiber(b).build();
      WeakTrace.PassResult r = WeakTrace.runPass(a, snap);
      HashSet<Object> keys = deathKeys(r);
      check("phaseb-label.chain-labels-die",
          !r.aborted && r.deaths == 3 && keys.contains(aLabel) && keys.contains(bLabel),
          "aborted=" + r.aborted + " reason=" + r.abortReason + " deaths=" + r.deaths);
      check("phaseb-label.neighbor-dies",
          keys.contains(neighbor), "deaths=" + r.deaths);
      boolean[] flags = r.censusRetainedCopy();
      check("phaseb-label.chain-census-false",
          flags != null && flags.length == 2 && !flags[0] && !flags[1],
          "flags=" + java.util.Arrays.toString(flags));
    } finally {
      Weak.resetForTest();
    }
  }

  /** Negative: a zero-object budget aborts fail-closed, weak stays live. */
  private static void tightBudgetAborts() throws Exception {
    Weak.resetForTest();
    try {
      Scheduler s = new Scheduler(1);
      Fiber parent = newRoot(s);
      Fiber child = condChild(s, parent);
      ByteArray label = new ByteArray(4);
      child.label = label;
      if (!child.reserve(0, 1)) {
        throw new AssertionError("stack setup");
      }
      child.pushR(label);
      Fiber mut = fresh();
      Weak.mkNoFinalizer(mut, label, box("v"));
      Weak w = (Weak) mut.r[0];
      RootSnapshot snap = new RootSnapshot.Builder()
          .addFiber(child).statics(List.of(label)).build();
      long future = System.nanoTime() + 60_000_000_000L;
      WeakTrace.PassResult r = WeakTrace.runPass(child, snap,
          new WeakTrace.Budget(0, 1_000_000L, 1_000_000, future));
      check("phaseb-label.budget-aborts-zero",
          r.aborted && r.deaths == 0 && r.deathRecords.isEmpty(),
          "aborted=" + r.aborted + " deaths=" + r.deaths);
      Fiber probe = fresh();
      check("phaseb-label.budget-weak-live",
          w.stateAcquire() == Weak.LIVE
              && Weak.deRef(probe, w) == Abi.RETURN && probe.w[0] == 1,
          "state=" + w.stateAcquire() + " w0=" + probe.w[0]);
    } finally {
      Weak.resetForTest();
    }
  }

  public static void main(String[] args) throws Exception {
    labelAloneDies();
    labelOnStackSurvives();
    rootedHolderSurvives();
    transitiveChainKeepsNoLabels();
    tightBudgetAborts();
    if (failures != 0) {
      System.out.println("weak-phaseb-label-cases FAILURES=" + failures);
      System.exit(1);
    }
    System.out.println("weak-phaseb-label-cases ok");
  }
}
