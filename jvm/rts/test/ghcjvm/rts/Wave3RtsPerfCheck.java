// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.util.ArrayList;
import java.util.List;
import java.util.concurrent.atomic.AtomicBoolean;
import java.util.concurrent.atomic.AtomicInteger;

/**
 * Wave 3 RTS apply/inbox checks (perf {@code WT-W3-RTS-APPLY-EXCEPTIONS}).
 *
 * <p>Covers the W3-4 multi-arity unknown-application drain in {@link Apply}
 * (exact saturation, partial fold, the {@code applyRR/RW/WR/WW} entries, void
 * formals, thunk targets, stack-overflow discipline), the W3-5a trimmed
 * register-file snapshot/restore in {@link Fiber} and {@link AsyncResume},
 * the W3-5b {@link Capability#inboxPending} fast drain, and the W3-6
 * {@code -XX:-DontCompileHugeMethods} child-JVM flag.
 *
 * <p>Each section pairs the expectation that must hold with the control that
 * must fail without the change, so a check that detects nothing cannot pass.
 * Callable from {@link SelfCheck}; returns the failure count.
 */
public final class Wave3RtsPerfCheck {
  private Wave3RtsPerfCheck() {}

  private static final List<String> FAILURES = new ArrayList<>();

  private static void check(String name, boolean ok, String detail) {
    System.out.println((ok ? "ok " : "FAIL ") + name + (ok ? "" : ": " + detail));
    if (!ok) {
      FAILURES.add(name);
    }
  }

  /** Runs every section; returns the failure count. Callable from {@link SelfCheck}. */
  public static int run() {
    FAILURES.clear();
    try {
      applySaturatingDrain();
    } catch (Throwable t) {
      check("w3-apply-saturating-ran", false, t.toString());
    }
    try {
      applyPartialDrain();
    } catch (Throwable t) {
      check("w3-apply-partial-ran", false, t.toString());
    }
    try {
      applyVoidFormalDrain();
    } catch (Throwable t) {
      check("w3-apply-void-ran", false, t.toString());
    }
    try {
      applyTwoArgEntries();
    } catch (Throwable t) {
      check("w3-apply-twoarg-ran", false, t.toString());
    }
    try {
      applyTwoArgNegative();
    } catch (Throwable t) {
      check("w3-apply-twoarg-neg-ran", false, t.toString());
    }
    try {
      applyFallbackRegression();
    } catch (Throwable t) {
      check("w3-apply-fallback-ran", false, t.toString());
    }
    try {
      snapshotTrimsAndRestores();
    } catch (Throwable t) {
      check("w3-snapshot-ran", false, t.toString());
    }
    try {
      inboxPendingFlag();
    } catch (Throwable t) {
      check("w3-inbox-ran", false, t.toString());
    }
    try {
      hugeMethodsFlag();
    } catch (Throwable t) {
      check("w3-huge-ran", false, t.toString());
    }
    try {
      papFlatTriad();
    } catch (Throwable t) {
      check("w3-flat-triad-ran", false, t.toString());
    }
    return FAILURES.size();
  }

  // ---------------------------------------------------------- scaffolding

  private static Fiber fiber() {
    return new Fiber(Abi.DEFAULT_FUEL, Abi.DEFAULT_STACK_LIMIT, false);
  }

  private static Fiber checkingFiber() {
    return new Fiber(Abi.DEFAULT_FUEL, Abi.DEFAULT_STACK_LIMIT, true);
  }

  /** A FUNCTION info with the given lane geometry and formal arity. */
  private static Info funInfo(String name, int wordArgs, int refArgs, int formalArity) {
    return Info.blockWithFormal(new DoneCode(name), 0, Abi.FUNCTION, name,
        wordArgs, refArgs, formalArity, 0, 0);
  }

  /**
   * Shape-agnostic lane snapshots: flat Pap shapes (R1/R2/W1/...) carry
   * lanes in fields with empty array views by design (zero-copy sharing
   * lives only on N), so tests must read via refAt/wordAt.
   */
  private static Object[] refsOf(Pap p) {
    Object[] out = new Object[p.refCount()];
    for (int i = 0; i < out.length; i++) {
      out[i] = p.refAt(i);
    }
    return out;
  }

  private static long[] wordsOf(Pap p) {
    long[] out = new long[p.wordCount()];
    for (int i = 0; i < out.length; i++) {
      out[i] = p.wordAt(i);
    }
    return out;
  }

  private static final class DoneCode extends Code {
    private final Info self;

    DoneCode(String name) {
      self = Info.block(this, 0, Abi.FUNCTION, name, 0, 0, 0, 0);
    }

    @Override
    public int run(int label, Fiber f) {
      return Abi.DONE;
    }

    @Override
    public Info info(int label) {
      return self;
    }
  }

  private static void pushRefFrame(Fiber f, Object arg) {
    if (!f.reserve(0, 2)) {
      throw new AssertionError("ref frame reserve failed: " + f.faultMessage());
    }
    f.pushR(arg);
    f.pushInfo(ApplyFrame.ref());
  }

  private static void pushWordFrame(Fiber f, long arg) {
    if (!f.reserve(1, 1)) {
      throw new AssertionError("word frame reserve failed: " + f.faultMessage());
    }
    f.pushW(arg);
    f.pushInfo(ApplyFrame.word());
  }

  private static void pushVoidFrame(Fiber f) {
    if (!f.reserve(0, 1)) {
      throw new AssertionError("void frame reserve failed: " + f.faultMessage());
    }
    f.pushInfo(ApplyFrame.voidFrame());
  }

  // --------------------------------------------- W3-4 saturating drain (+)

  /**
   * Multi-frame saturation through the public single-argument entries: 2-arg
   * and 3-arg PAPs with 1-2 stacked {@code Apply} frames.
   *
   * <p>When the drain gate is open the call must enter the function directly
   * (CONTINUE, {@code f.next == fun}, all lanes populated, frames popped,
   * zero intermediate PAPs). When the gate is closed the call must take the
   * legacy single-step fallback (RETURN, one-argument PAP, frames intact).
   */
  private static void applySaturatingDrain() {
    // Two-arg PAP, head ref + one stacked ref frame.
    {
      Info fun = funInfo("w3-sat2", 0, 2, 2);
      Pap pap = Pap.ofFunction(fun);
      Fiber f = fiber();
      pushRefFrame(f, "y");
      int st = Apply.applyRef(f, pap, "x");
      boolean gate = Apply.drainGateOpen(f);
      if (gate) {
        check("w3-sat2.status", st == Abi.CONTINUE, "status=" + st);
        check("w3-sat2.next", f.next == fun, "next=" + f.next);
        check("w3-sat2.lanes",
            "x".equals(f.r[0]) && "y".equals(f.r[1]),
            "r0=" + f.r[0] + " r1=" + f.r[1]);
        check("w3-sat2.popped", f.stackDepthRefs() == 0,
            "refs=" + f.stackDepthRefs());
      } else {
        check("w3-sat2.fallback-status", st == Abi.RETURN, "status=" + st);
        check("w3-sat2.fallback-pap",
            f.r[0] instanceof Pap p && p.arityLeft == 1,
            "r0=" + f.r[0]);
        check("w3-sat2.fallback-frames", f.stackDepthRefs() == 2,
            "refs=" + f.stackDepthRefs());
      }
    }
    // Three-arg PAP, head ref + stacked ref and word frames.
    {
      Info fun = funInfo("w3-sat3", 1, 2, 3);
      Pap pap = Pap.ofFunction(fun);
      Fiber f = fiber();
      pushWordFrame(f, 0xC0FFEEL);
      pushRefFrame(f, "y");
      int st = Apply.applyRef(f, pap, "x");
      boolean gate = Apply.drainGateOpen(f);
      if (gate) {
        check("w3-sat3.status", st == Abi.CONTINUE, "status=" + st);
        check("w3-sat3.next", f.next == fun, "next=" + f.next);
        check("w3-sat3.lanes",
            "x".equals(f.r[0]) && "y".equals(f.r[1]) && f.w[0] == 0xC0FFEEL,
            "r0=" + f.r[0] + " r1=" + f.r[1] + " w0=" + f.w[0]);
        check("w3-sat3.popped",
            f.stackDepthRefs() == 0 && f.stackDepthWords() == 0,
            "refs=" + f.stackDepthRefs() + " words=" + f.stackDepthWords());
      } else {
        check("w3-sat3.fallback-status", st == Abi.RETURN, "status=" + st);
        check("w3-sat3.fallback-pap",
            f.r[0] instanceof Pap p && p.arityLeft == 2,
            "r0=" + f.r[0]);
        check("w3-sat3.fallback-frames",
            f.stackDepthRefs() == 3 && f.stackDepthWords() == 1,
            "refs=" + f.stackDepthRefs() + " words=" + f.stackDepthWords());
      }
    }
    // Three-arg PAP via the word head: head word + ref + word frames.
    {
      Info fun = funInfo("w3-sat3w", 2, 1, 3);
      Pap pap = Pap.ofFunction(fun);
      Fiber f = fiber();
      pushWordFrame(f, 0xBEEFL);
      pushRefFrame(f, "y");
      int st = Apply.applyWord(f, pap, 0x5A5AL);
      boolean gate = Apply.drainGateOpen(f);
      if (gate) {
        check("w3-sat3w.status", st == Abi.CONTINUE, "status=" + st);
        check("w3-sat3w.next", f.next == fun, "next=" + f.next);
        check("w3-sat3w.lanes",
            f.w[0] == 0x5A5AL && "y".equals(f.r[0]) && f.w[1] == 0xBEEFL,
            "w0=" + f.w[0] + " r0=" + f.r[0] + " w1=" + f.w[1]);
      } else {
        check("w3-sat3w.fallback-status", st == Abi.RETURN, "status=" + st);
        check("w3-sat3w.fallback-pap",
            f.r[0] instanceof Pap p && p.arityLeft == 2,
            "r0=" + f.r[0]);
      }
    }
    // Saturated drain through the shared core: direct enterFromStack with a
    // void frame stacked between lane frames (gate-independent white box).
    {
      Info fun = funInfo("w3-sat-void", 0, 2, 3);
      Pap pap = Pap.ofFunction(fun);
      Fiber f = fiber();
      pushVoidFrame(f);
      pushRefFrame(f, "y");
      int st = Pap.enterFromStack(f, pap, Apply.HEAD_REF, 0L, "x");
      check("w3-sat-void.status", st == Abi.CONTINUE, "status=" + st);
      check("w3-sat-void.next", f.next == fun, "next=" + f.next);
      check("w3-sat-void.lanes",
          "x".equals(f.r[0]) && "y".equals(f.r[1]),
          "r0=" + f.r[0] + " r1=" + f.r[1]);
      check("w3-sat-void.popped", f.stackDepthRefs() == 0,
          "refs=" + f.stackDepthRefs());
    }
  }

  // ----------------------------------------------- W3-4 partial drain (+)

  /**
   * Partial drain: a 4-arg PAP applied to one head argument with only two
   * contiguous {@code Apply} frames stacked. The drain must pop both frames
   * and return a single combined PAP (RETURN) holding all three arguments
   * instead of three intermediate PAPs; with the gate closed the legacy path
   * consumes only the head argument and leaves the frames stacked.
   */
  private static void applyPartialDrain() {
    // White box through the shared core: order, lanes, reps, remainder.
    {
      Info fun = funInfo("w3-part-core", 1, 2, 4);
      Pap pap = Pap.ofFunction(fun);
      Fiber f = fiber();
      pushWordFrame(f, 0xC0FFEEL); // deepest stacked arg (z)
      pushRefFrame(f, "y"); // top stacked arg
      int k = f.contiguousApplyFrameCount(pap.arityLeft - 1);
      check("w3-part-core.count", k == 2, "k=" + k);
      Pap combined = Apply.combineDrained(f, pap, Apply.HEAD_REF, 0L, "x", k);
      check("w3-part-core.left", combined.arityLeft == 1,
          "left=" + combined.arityLeft);
      check("w3-part-core.refs",
          combined.refCount() == 2
              && "x".equals(combined.refAt(0))
              && "y".equals(combined.refAt(1)),
          "refs=" + java.util.Arrays.toString(refsOf(combined)));
      check("w3-part-core.words",
          combined.wordCount() == 1 && combined.wordAt(0) == 0xC0FFEEL,
          "words=" + java.util.Arrays.toString(wordsOf(combined)));
      check("w3-part-core.reps",
          combined.argReps().length == 3
              && combined.argReps()[0] == Abi.REP_REF
              && combined.argReps()[1] == Abi.REP_REF
              && combined.argReps()[2] == Abi.REP_INT,
          "reps=" + java.util.Arrays.toString(combined.argReps()));
      check("w3-part-core.fun", combined.fun == fun, "fun=" + combined.fun);
      check("w3-part-core.popped",
          f.stackDepthRefs() == 0 && f.stackDepthWords() == 0,
          "refs=" + f.stackDepthRefs() + " words=" + f.stackDepthWords());
      check("w3-part-core.sealed",
          pap.arityLeft == 4 && pap.refCount() == 0 && pap.wordCount() == 0,
          "source pap mutated: " + pap.arityLeft);
    }
    // Integrated through applyRef: gate-aware, both modes pinned.
    {
      Info fun = funInfo("w3-part-int", 0, 4, 4);
      Pap pap = Pap.ofFunction(fun);
      Fiber f = fiber();
      pushRefFrame(f, "z");
      pushRefFrame(f, "y");
      int st = Apply.applyRef(f, pap, "x");
      boolean gate = Apply.drainGateOpen(f);
      if (gate) {
        check("w3-part-int.status", st == Abi.RETURN, "status=" + st);
        boolean ok = f.r[0] instanceof Pap p
            && p.arityLeft == 1
            && p.refCount() == 3
            && "x".equals(p.refAt(0))
            && "y".equals(p.refAt(1))
            && "z".equals(p.refAt(2));
        check("w3-part-int.combined", ok, "r0=" + f.r[0]);
        check("w3-part-int.popped", f.stackDepthRefs() == 0,
            "refs=" + f.stackDepthRefs());
      } else {
        check("w3-part-int.fallback-status", st == Abi.RETURN, "status=" + st);
        boolean ok = f.r[0] instanceof Pap p
            && p.arityLeft == 3
            && p.refCount() == 1
            && "x".equals(p.refAt(0));
        check("w3-part-int.fallback-pap", ok, "r0=" + f.r[0]);
        check("w3-part-int.fallback-frames", f.stackDepthRefs() == 4,
            "refs=" + f.stackDepthRefs());
      }
    }
    // No drainable frames at all: the core is not entered (stays -1 /
    // single-step fallback), even with the gate open.
    {
      Info fun = funInfo("w3-part-none", 0, 2, 2);
      Pap pap = Pap.ofFunction(fun);
      Fiber f = fiber();
      Info stop = Stop.frame(0, 0);
      f.pushInfo(stop);
      int st = Apply.applyRef(f, pap, "x");
      check("w3-part-none.status", st == Abi.RETURN, "status=" + st);
      check("w3-part-none.pap",
          f.r[0] instanceof Pap p && p.arityLeft == 1,
          "r0=" + f.r[0]);
      check("w3-part-none.stop-intact", f.topInfo() == stop,
          "top=" + f.topInfo());
    }
  }

  // ----------------------------------------- W3-4 void formals (-/regression)

  /**
   * A PAP whose formal arity exceeds its captured lanes (zero-width formals)
   * with stacked void and lane frames: exact saturation counts every frame as
   * one formal and never disturbs the lanes; a partial run folds the lanes
   * and drops the voids.
   */
  private static void applyVoidFormalDrain() {
    // Exact: formal 3, head ref + stacked ref + void frame saturates.
    {
      Info fun = funInfo("w3-void-sat", 0, 2, 3);
      Pap pap = Pap.ofFunction(fun);
      Fiber f = fiber();
      pushVoidFrame(f);
      pushRefFrame(f, "y");
      int st = Apply.applyRef(f, pap, "x");
      boolean gate = Apply.drainGateOpen(f);
      if (gate) {
        check("w3-void-sat.status", st == Abi.CONTINUE, "status=" + st);
        check("w3-void-sat.next", f.next == fun, "next=" + f.next);
        check("w3-void-sat.lanes",
            "x".equals(f.r[0]) && "y".equals(f.r[1]),
            "r0=" + f.r[0] + " r1=" + f.r[1]);
        check("w3-void-sat.popped", f.stackDepthRefs() == 0,
            "refs=" + f.stackDepthRefs());
      } else {
        check("w3-void-sat.fallback-pap",
            st == Abi.RETURN && f.r[0] instanceof Pap p && p.arityLeft == 2,
            "status=" + st + " r0=" + f.r[0]);
      }
    }
    // Partial white box: formal 4, head ref + stacked void over ref.
    {
      Info fun = funInfo("w3-void-part", 0, 3, 4);
      Pap pap = Pap.ofFunction(fun);
      Fiber f = fiber();
      pushRefFrame(f, "y");
      pushVoidFrame(f);
      int k = f.contiguousApplyFrameCount(pap.arityLeft - 1);
      check("w3-void-part.count", k == 2, "k=" + k);
      Pap combined = Apply.combineDrained(f, pap, Apply.HEAD_REF, 0L, "x", k);
      check("w3-void-part.left", combined.arityLeft == 1,
          "left=" + combined.arityLeft);
      check("w3-void-part.refs",
          combined.refCount() == 2
              && "x".equals(combined.refAt(0))
              && "y".equals(combined.refAt(1)),
          "refs=" + java.util.Arrays.toString(refsOf(combined)));
      check("w3-void-part.words", combined.wordCount() == 0,
          "words=" + java.util.Arrays.toString(wordsOf(combined)));
      check("w3-void-part.reps",
          combined.argReps().length == 2
              && combined.argReps()[0] == Abi.REP_REF
              && combined.argReps()[1] == Abi.REP_REF,
          "reps=" + java.util.Arrays.toString(combined.argReps()));
      check("w3-void-part.popped", f.stackDepthRefs() == 0,
          "refs=" + f.stackDepthRefs());
    }
    // Void head still undersaturates through the shared core shape.
    {
      Info fun = funInfo("w3-void-head", 0, 1, 3);
      Pap pap = Pap.ofFunction(fun);
      Fiber f = fiber();
      pushRefFrame(f, "y");
      int k = f.contiguousApplyFrameCount(pap.arityLeft - 1);
      Pap combined = Apply.combineDrained(f, pap, Apply.HEAD_VOID, 0L, null, k);
      check("w3-void-head.left", combined.arityLeft == 1,
          "left=" + combined.arityLeft);
      check("w3-void-head.refs",
          combined.refCount() == 1 && "y".equals(combined.refAt(0)),
          "refs=" + java.util.Arrays.toString(refsOf(combined)));
      check("w3-void-head.reps",
          combined.argReps().length == 1 && combined.argReps()[0] == Abi.REP_REF,
          "reps=" + java.util.Arrays.toString(combined.argReps()));
    }
  }

  // ------------------------------------------ W3-4 two-argument entries (+)

  /**
   * The direct two-argument entries: saturated installs both lanes and
   * enters; undersaturated returns one combined PAP; oversaturated pushes
   * the second argument's frame and enters with the first.
   */
  private static void applyTwoArgEntries() {
    // Saturated (arity 2) across all four lane signatures.
    {
      Info fun = funInfo("w3-rr-sat", 0, 2, 2);
      Pap pap = Pap.ofFunction(fun);
      Fiber f = fiber();
      int st = Apply.applyRR(f, pap, "a", "b");
      check("w3-rr-sat.status", st == Abi.CONTINUE, "status=" + st);
      check("w3-rr-sat.next", f.next == fun, "next=" + f.next);
      check("w3-rr-sat.lanes", "a".equals(f.r[0]) && "b".equals(f.r[1]),
          "r0=" + f.r[0] + " r1=" + f.r[1]);
      check("w3-rr-sat.stack", f.stackDepthRefs() == 0,
          "refs=" + f.stackDepthRefs());
    }
    {
      Info fun = funInfo("w3-rw-sat", 1, 1, 2);
      Pap pap = Pap.ofFunction(fun);
      Fiber f = fiber();
      int st = Apply.applyRW(f, pap, "a", 7L);
      check("w3-rw-sat.status", st == Abi.CONTINUE, "status=" + st);
      check("w3-rw-sat.next", f.next == fun, "next=" + f.next);
      check("w3-rw-sat.lanes", "a".equals(f.r[0]) && f.w[0] == 7L,
          "r0=" + f.r[0] + " w0=" + f.w[0]);
    }
    {
      Info fun = funInfo("w3-wr-sat", 1, 1, 2);
      Pap pap = Pap.ofFunction(fun);
      Fiber f = fiber();
      int st = Apply.applyWR(f, pap, 7L, "b");
      check("w3-wr-sat.status", st == Abi.CONTINUE, "status=" + st);
      check("w3-wr-sat.next", f.next == fun, "next=" + f.next);
      check("w3-wr-sat.lanes", f.w[0] == 7L && "b".equals(f.r[0]),
          "w0=" + f.w[0] + " r0=" + f.r[0]);
    }
    {
      Info fun = funInfo("w3-ww-sat", 2, 0, 2);
      Pap pap = Pap.ofFunction(fun);
      Fiber f = fiber();
      int st = Apply.applyWW(f, pap, 7L, 9L);
      check("w3-ww-sat.status", st == Abi.CONTINUE, "status=" + st);
      check("w3-ww-sat.next", f.next == fun, "next=" + f.next);
      check("w3-ww-sat.lanes", f.w[0] == 7L && f.w[1] == 9L,
          "w0=" + f.w[0] + " w1=" + f.w[1]);
    }
    // Undersaturated (arity 3): one combined PAP with both args, ORDER kept.
    {
      Info fun = funInfo("w3-rr-under", 0, 3, 3);
      Pap pap = Pap.ofFunction(fun);
      Fiber f = fiber();
      int st = Apply.applyRR(f, pap, "a", "b");
      check("w3-rr-under.status", st == Abi.RETURN, "status=" + st);
      boolean ok = f.r[0] instanceof Pap p
          && p.arityLeft == 1
          && p.refCount() == 2
          && "a".equals(p.refAt(0))
          && "b".equals(p.refAt(1))
          && p.argReps().length == 2
          && p.argReps()[0] == Abi.REP_REF
          && p.argReps()[1] == Abi.REP_REF;
      check("w3-rr-under.combined", ok, "r0=" + f.r[0]);
      check("w3-rr-under.stack", f.stackDepthRefs() == 0,
          "refs=" + f.stackDepthRefs());
    }
    {
      Info fun = funInfo("w3-rw-under", 1, 2, 3);
      Pap pap = Pap.ofFunction(fun);
      Fiber f = fiber();
      int st = Apply.applyRW(f, pap, "a", 7L);
      check("w3-rw-under.status", st == Abi.RETURN, "status=" + st);
      boolean ok = f.r[0] instanceof Pap p
          && p.arityLeft == 1
          && p.refCount() == 1
          && "a".equals(p.refAt(0))
          && p.wordCount() == 1
          && p.wordAt(0) == 7L
          && p.argReps().length == 2
          && p.argReps()[0] == Abi.REP_REF
          && p.argReps()[1] == Abi.REP_INT;
      check("w3-rw-under.combined", ok, "r0=" + f.r[0]);
    }
    {
      Info fun = funInfo("w3-wr-under", 1, 2, 3);
      Pap pap = Pap.ofFunction(fun);
      Fiber f = fiber();
      int st = Apply.applyWR(f, pap, 7L, "b");
      check("w3-wr-under.status", st == Abi.RETURN, "status=" + st);
      boolean ok = f.r[0] instanceof Pap p
          && p.arityLeft == 1
          && p.wordCount() == 1
          && p.wordAt(0) == 7L
          && p.refCount() == 1
          && "b".equals(p.refAt(0))
          && p.argReps().length == 2
          && p.argReps()[0] == Abi.REP_INT
          && p.argReps()[1] == Abi.REP_REF;
      check("w3-wr-under.combined", ok, "r0=" + f.r[0]);
    }
    {
      Info fun = funInfo("w3-ww-under", 3, 0, 3);
      Pap pap = Pap.ofFunction(fun);
      Fiber f = fiber();
      int st = Apply.applyWW(f, pap, 7L, 9L);
      check("w3-ww-under.status", st == Abi.RETURN, "status=" + st);
      boolean ok = f.r[0] instanceof Pap p
          && p.arityLeft == 1
          && p.wordCount() == 2
          && p.wordAt(0) == 7L
          && p.wordAt(1) == 9L;
      check("w3-ww-under.combined", ok, "r0=" + f.r[0]);
    }
    // Oversaturated (arity 1): a1's frame is pushed, a0 enters.
    {
      Info fun = funInfo("w3-rr-over", 0, 2, 1);
      Pap pap = Pap.ofFunction(fun);
      Fiber f = fiber();
      int st = Apply.applyRR(f, pap, "a", "b");
      check("w3-rr-over.status", st == Abi.CONTINUE, "status=" + st);
      check("w3-rr-over.next", f.next == fun, "next=" + f.next);
      check("w3-rr-over.entered", "a".equals(f.r[0]), "r0=" + f.r[0]);
      check("w3-rr-over.frame",
          f.stackDepthRefs() == 2
              && f.topInfo() == ApplyFrame.ref()
              && "b".equals(frameArgRef(f)),
          "refs=" + f.stackDepthRefs());
    }
    {
      Info fun = funInfo("w3-rw-over", 1, 1, 1);
      Pap pap = Pap.ofFunction(fun);
      Fiber f = fiber();
      int st = Apply.applyRW(f, pap, "a", 7L);
      check("w3-rw-over.status", st == Abi.CONTINUE, "status=" + st);
      check("w3-rw-over.next", f.next == fun, "next=" + f.next);
      check("w3-rw-over.frame",
          f.stackDepthRefs() == 1
              && f.stackDepthWords() == 1
              && f.topInfo() == ApplyFrame.word(),
          "refs=" + f.stackDepthRefs() + " words=" + f.stackDepthWords());
      f.popR();
      check("w3-rw-over.arg", f.popW() == 7L, "word arg lost");
    }
    {
      Info fun = funInfo("w3-wr-over", 1, 1, 1);
      Pap pap = Pap.ofFunction(fun);
      Fiber f = fiber();
      int st = Apply.applyWR(f, pap, 7L, "b");
      check("w3-wr-over.status", st == Abi.CONTINUE, "status=" + st);
      check("w3-wr-over.next", f.next == fun, "next=" + f.next);
      check("w3-wr-over.lanes", f.w[0] == 7L, "w0=" + f.w[0]);
      check("w3-wr-over.frame",
          f.stackDepthRefs() == 2 && f.topInfo() == ApplyFrame.ref(),
          "refs=" + f.stackDepthRefs());
    }
    {
      Info fun = funInfo("w3-ww-over", 2, 0, 1);
      Pap pap = Pap.ofFunction(fun);
      Fiber f = fiber();
      int st = Apply.applyWW(f, pap, 7L, 9L);
      check("w3-ww-over.status", st == Abi.CONTINUE, "status=" + st);
      check("w3-ww-over.next", f.next == fun, "next=" + f.next);
      check("w3-ww-over.frame",
          f.stackDepthRefs() == 1
              && f.stackDepthWords() == 1
              && f.topInfo() == ApplyFrame.word(),
          "refs=" + f.stackDepthRefs() + " words=" + f.stackDepthWords());
    }
    // Non-function target refuses in every lane signature.
    {
      Object bad = "not-a-function";
      check("w3-rr-bad", Apply.applyRR(fiber(), bad, "a", "b") == Abi.FAULT, "no fault");
      check("w3-rw-bad", Apply.applyRW(fiber(), bad, "a", 1L) == Abi.FAULT, "no fault");
      check("w3-wr-bad", Apply.applyWR(fiber(), bad, 1L, "b") == Abi.FAULT, "no fault");
      check("w3-ww-bad", Apply.applyWW(fiber(), bad, 1L, 2L) == Abi.FAULT, "no fault");
    }
  }

  /** Read the argument slot under the top Info without disturbing registers. */
  private static Object frameArgRef(Fiber f) {
    f.popR(); // Info
    Object arg = f.popR();
    return arg;
  }

  // -------------------------------------------- W3-4 two-arg negative (-)

  /** Thunk targets push both frames (a0 applies first) and ENTER. */
  private static Thunk thunkTarget(String name) {
    return new Thunk(Info.block(new DoneCode(name), 0, Abi.THUNK, name, 0, 0, 0, 0));
  }

  private static void applyTwoArgNegative() {
    // Thunk: both frames pushed in order, r[0] is the thunk, ENTER.
    {
      Thunk t = thunkTarget("w3-thunk-rr");
      Fiber f = fiber();
      int st = Apply.applyRR(f, t, "a", "b");
      check("w3-thunk-rr.status", st == Abi.ENTER, "status=" + st);
      check("w3-thunk-rr.target", f.r[0] == t, "r0=" + f.r[0]);
      check("w3-thunk-rr.stack", f.stackDepthRefs() == 4,
          "refs=" + f.stackDepthRefs());
      check("w3-thunk-rr.order",
          f.topInfo() == ApplyFrame.ref()
              && "a".equals(frameArgRef(f))
              && f.topInfo() == ApplyFrame.ref()
              && "b".equals(frameArgRef(f)),
          "frame order wrong");
    }
    {
      Thunk t = thunkTarget("w3-thunk-rw");
      Fiber f = fiber();
      int st = Apply.applyRW(f, t, "a", 7L);
      check("w3-thunk-rw.status", st == Abi.ENTER, "status=" + st);
      check("w3-thunk-rw.stack",
          f.stackDepthRefs() == 3 && f.stackDepthWords() == 1,
          "refs=" + f.stackDepthRefs() + " words=" + f.stackDepthWords());
      check("w3-thunk-rw.order",
          f.topInfo() == ApplyFrame.ref()
              && "a".equals(frameArgRef(f))
              && f.topInfo() == ApplyFrame.word(),
          "frame order wrong");
      f.popR();
      check("w3-thunk-rw.arg", f.popW() == 7L, "word arg lost");
    }
    {
      Thunk t = thunkTarget("w3-thunk-wr");
      Fiber f = fiber();
      int st = Apply.applyWR(f, t, 7L, "b");
      check("w3-thunk-wr.status", st == Abi.ENTER && f.r[0] == t,
          "status=" + st);
      check("w3-thunk-wr.order",
          f.topInfo() == ApplyFrame.word()
              && frameArgWord(f) == 7L
              && f.topInfo() == ApplyFrame.ref()
              && "b".equals(frameArgRef(f)),
          "frame order wrong");
    }
    {
      Thunk t = thunkTarget("w3-thunk-ww");
      Fiber f = fiber();
      int st = Apply.applyWW(f, t, 7L, 9L);
      check("w3-thunk-ww.status", st == Abi.ENTER && f.r[0] == t,
          "status=" + st);
      check("w3-thunk-ww.order",
          f.topInfo() == ApplyFrame.word()
              && frameArgWord(f) == 7L
              && f.topInfo() == ApplyFrame.word()
              && frameArgWord(f) == 9L,
          "frame order wrong");
    }
    // Stack overflow: reserve fails cleanly with no stack mutation.
    {
      Thunk t = thunkTarget("w3-overflow-rr");
      Fiber f = new Fiber(Abi.DEFAULT_FUEL, 4, false);
      pushRefFrame(f, "p0");
      pushRefFrame(f, "p1");
      int before = f.stackDepthRefs();
      int st = Apply.applyRR(f, t, "a", "b");
      check("w3-overflow-rr.status", st == Abi.RAISE, "status=" + st);
      check("w3-overflow-rr.raised",
          f.raised != null && HsException.STACK_OVERFLOW.equals(f.raised.tag()),
          "raised=" + (f.raised == null ? "null" : f.raised.tag()));
      check("w3-overflow-rr.unmutated", f.stackDepthRefs() == before,
          "refs=" + f.stackDepthRefs());
    }
    {
      Info fun = funInfo("w3-overflow-over", 0, 2, 1);
      Pap pap = Pap.ofFunction(fun);
      Fiber f = new Fiber(Abi.DEFAULT_FUEL, 4, false);
      pushRefFrame(f, "p0");
      pushRefFrame(f, "p1");
      int before = f.stackDepthRefs();
      int st = Apply.applyRR(f, pap, "a", "b");
      check("w3-overflow-over.status", st == Abi.RAISE, "status=" + st);
      check("w3-overflow-over.unmutated", f.stackDepthRefs() == before,
          "refs=" + f.stackDepthRefs());
    }
  }

  /** Read the word argument slot under the top Info. */
  private static long frameArgWord(Fiber f) {
    f.popR(); // Info
    return f.popW();
  }

  // -------------------------------------- W3-4 fallback regression (-)

  /**
   * With the drain gate closed (checking fibers never drain), single-argument
   * apply keeps its exact legacy shape: one intermediate PAP per call, frames
   * untouched, no saturation from the stack.
   */
  private static void applyFallbackRegression() {
    check("w3-fb.gate-closed", !Apply.drainGateOpen(checkingFiber()),
        "checking fiber must not drain");
    {
      Info fun = funInfo("w3-fb-ref", 0, 2, 2);
      Pap pap = Pap.ofFunction(fun);
      Fiber f = checkingFiber();
      pushRefFrame(f, "y");
      int st = Apply.applyRef(f, pap, "x");
      check("w3-fb-ref.status", st == Abi.RETURN, "status=" + st);
      boolean ok = f.r[0] instanceof Pap p
          && p.arityLeft == 1
          && p.refCount() == 1
          && "x".equals(p.refAt(0));
      check("w3-fb-ref.single-step", ok, "r0=" + f.r[0]);
      check("w3-fb-ref.frames", f.stackDepthRefs() == 2,
          "refs=" + f.stackDepthRefs());
      check("w3-fb-ref.top", f.topInfo() == ApplyFrame.ref(),
          "top=" + f.topInfo());
    }
    {
      Info fun = funInfo("w3-fb-word", 2, 0, 2);
      Pap pap = Pap.ofFunction(fun);
      Fiber f = checkingFiber();
      pushWordFrame(f, 9L);
      int st = Apply.applyWord(f, pap, 7L);
      check("w3-fb-word.status", st == Abi.RETURN, "status=" + st);
      boolean ok = f.r[0] instanceof Pap p
          && p.arityLeft == 1
          && p.wordCount() == 1
          && p.wordAt(0) == 7L;
      check("w3-fb-word.single-step", ok, "r0=" + f.r[0]);
      check("w3-fb-word.frames",
          f.stackDepthRefs() == 1 && f.stackDepthWords() == 1,
          "refs=" + f.stackDepthRefs() + " words=" + f.stackDepthWords());
    }
    {
      Info fun = funInfo("w3-fb-void", 0, 1, 2);
      Pap pap = Pap.ofFunction(fun);
      Fiber f = checkingFiber();
      pushVoidFrame(f);
      int st = Apply.applyVoid(f, pap);
      check("w3-fb-void.status", st == Abi.RETURN, "status=" + st);
      boolean ok = f.r[0] instanceof Pap p && p.arityLeft == 1;
      check("w3-fb-void.single-step", ok, "r0=" + f.r[0]);
      check("w3-fb-void.frames", f.stackDepthRefs() == 1,
          "refs=" + f.stackDepthRefs());
    }
    // One-argument saturation never drained (gate-independent fast path).
    {
      Info fun = funInfo("w3-fb-sat1", 0, 1, 1);
      Pap pap = Pap.ofFunction(fun);
      Fiber f = checkingFiber();
      pushRefFrame(f, "y");
      int st = Apply.applyRef(f, pap, "x");
      check("w3-fb-sat1.status", st == Abi.CONTINUE, "status=" + st);
      check("w3-fb-sat1.next", f.next == fun, "next=" + f.next);
      check("w3-fb-sat1.lane", "x".equals(f.r[0]), "r0=" + f.r[0]);
      check("w3-fb-sat1.frame-kept", f.stackDepthRefs() == 2,
          "refs=" + f.stackDepthRefs());
    }
  }

  // ---------------------------------------------- W3-5a snapshots (+/-)

  /**
   * The register-file snapshot keeps its full 256/257 geometry and exact
   * contents (sparse and high lanes), defensively copies the banks (later
   * bank writes never leak into the snap), and replays through the real
   * {@code ApStack} restore; the legacy frame replay path restores the same
   * image without a transient bank copy.
   */
  private static void snapshotTrimsAndRestores() {
    // Sparse + high lanes: exact shape and contents.
    Object regA = new Object();
    Object regB = new Object();
    Fiber f = fiber();
    f.w[5] = 0x5A5AL;
    f.w[200] = 0xC0FFEEL;
    f.w[255] = 0xBEEFL;
    f.r[3] = regA;
    f.r[200] = regB;
    f.r[255] = regA;
    Info recv = funInfo("w3-snap-recv", 0, 1, 1);
    f.next = recv;
    ApStack.FrameSnap snap = f.resumeSnap();
    check("w3-snap.shape",
        snap.info == AsyncResume.frame()
            && snap.words.length == Abi.REGISTER_CAPACITY
            && snap.refs.length == Abi.REGISTER_CAPACITY + 1,
        "words=" + snap.words.length + " refs=" + snap.refs.length);
    check("w3-snap.sparse",
        snap.words[5] == 0x5A5AL && snap.refs[3] == regA
            && snap.words[0] == 0L && snap.refs[0] == null
            && snap.refs[1] == null,
        "sparse lanes wrong");
    check("w3-snap.high",
        snap.words[200] == 0xC0FFEEL && snap.refs[200] == regB
            && snap.words[255] == 0xBEEFL && snap.refs[255] == regA,
        "high lanes wrong");
    check("w3-snap.receiver", snap.refs[Abi.REGISTER_CAPACITY] == recv,
        "receiver=" + snap.refs[Abi.REGISTER_CAPACITY]);
    // Empty banks snapshot to the all-zero/all-null image.
    Fiber e = fiber();
    e.next = recv;
    ApStack.FrameSnap empty = e.resumeSnap();
    boolean allZero = true;
    for (long w : empty.words) {
      allZero &= w == 0L;
    }
    boolean allNull = true;
    for (int i = 0; i < Abi.REGISTER_CAPACITY; i++) {
      allNull &= empty.refs[i] == null;
    }
    check("w3-snap.empty", allZero && allNull
        && empty.refs[Abi.REGISTER_CAPACITY] == recv, "empty image dirty");
    // The snapshot is a copy: later bank writes never leak into it.
    f.w[5] = 0L;
    f.r[3] = null;
    check("w3-snap.copy",
        snap.words[5] == 0x5A5AL && snap.refs[3] == regA,
        "snapshot aliases live banks");
    // Replay through the real ApStack restore installs the exact banks.
    {
      AtomicBoolean saw = new AtomicBoolean();
      CheckerRecv checker = new CheckerRecv(saw, 0x5A5AL, regA, 0xC0FFEEL, regB);
      Fiber src = fiber();
      src.w[5] = 0x5A5AL;
      src.r[3] = regA;
      src.w[200] = 0xC0FFEEL;
      src.r[200] = regB;
      src.next = checker.self;
      ApStack.FrameSnap s2 = src.resumeSnap();
      ApStack ap = new ApStack(java.util.List.of(s2));
      Fiber g = fiber();
      g.pushInfo(Stop.frame(0, 0));
      g.next = ap.entry();
      int st = Dispatcher.run(g);
      check("w3-snap.replay-status", st == Abi.DONE, "status=" + st);
      check("w3-snap.replay-banks", saw.get(), "receiver saw wrong banks");
      check("w3-snap.replay-fault", g.faultMessage() == null,
          "fault=" + g.faultMessage());
    }
    // Direct frame replay restores the same image without a transient copy.
    {
      Fiber g = fiber();
      if (!g.reserve(256, 258)) {
        check("w3-resume.reserve", false, "reserve failed");
        return;
      }
      for (int i = 0; i < Abi.REGISTER_CAPACITY; i++) {
        g.pushW(1000L + i);
      }
      for (int i = 0; i < Abi.REGISTER_CAPACITY; i++) {
        g.pushR(i == 200 ? regB : null);
      }
      Info recv2 = funInfo("w3-resume-recv", 0, 0, 1);
      g.pushR(recv2);
      Info frame = AsyncResume.frame();
      g.pushInfo(frame);
      int st = frame.code.run(0, g);
      check("w3-resume.status", st == Abi.CONTINUE, "status=" + st);
      check("w3-resume.next", g.next == recv2, "next=" + g.next);
      boolean banksOk = g.w[0] == 1000L && g.w[200] == 1200L && g.w[255] == 1255L
          && g.r[200] == regB && g.r[0] == null && g.r[255] == null;
      check("w3-resume.banks", banksOk, "w200=" + g.w[200] + " r200=" + g.r[200]);
      check("w3-resume.empty-stack",
          g.stackDepthRefs() == 0 && g.stackDepthWords() == 0,
          "refs=" + g.stackDepthRefs() + " words=" + g.stackDepthWords());
    }
    // A non-Info receiver faults loudly instead of dispatching into junk.
    {
      Fiber g = fiber();
      if (!g.reserve(256, 258)) {
        check("w3-resume-bad.reserve", false, "reserve failed");
        return;
      }
      for (int i = 0; i < Abi.REGISTER_CAPACITY; i++) {
        g.pushW(0L);
      }
      for (int i = 0; i < Abi.REGISTER_CAPACITY; i++) {
        g.pushR(null);
      }
      g.pushR("not-an-info");
      g.pushInfo(AsyncResume.frame());
      int st = AsyncResume.frame().code.run(0, g);
      check("w3-resume-bad.status", st == Abi.FAULT, "status=" + st);
      check("w3-resume-bad.message",
          "async resume without an Info".equals(g.faultMessage()),
          "fault=" + g.faultMessage());
    }
  }

  /** Receiver that verifies the replay-installed register banks. */
  private static final class CheckerRecv extends Code {
    final Info self = Info.block(this, 0, Abi.FUNCTION, "w3-checker-recv", 0, 0, 0, 0);
    private final AtomicBoolean saw;
    private final long expectW5;
    private final Object expectR3;
    private final long expectW200;
    private final Object expectR200;

    CheckerRecv(AtomicBoolean saw, long w5, Object r3, long w200, Object r200) {
      this.saw = saw;
      this.expectW5 = w5;
      this.expectR3 = r3;
      this.expectW200 = w200;
      this.expectR200 = r200;
    }

    @Override
    public int run(int label, Fiber f) {
      saw.set(f.w[5] == expectW5 && f.r[3] == expectR3
          && f.w[200] == expectW200 && f.r[200] == expectR200);
      return Abi.DONE;
    }

    @Override
    public Info info(int label) {
      return self;
    }
  }

  // ------------------------------------------------- W3-5b inbox (+/-)

  /**
   * The {@code inboxPending} flag transitions false -&gt; true across a post
   * and true -&gt; false across a drain, and a message posted mid-dispatch is
   * drained at the next block boundary (the body runs once, not ~1024
   * times) in every profile.
   */
  private static void inboxPendingFlag() {
    // Direct transitions: post raises, drain clears, empty drain is quiet.
    {
      Scheduler s = new Scheduler(1);
      try {
        Fiber target = s.newFiber(0);
        Fiber sender = s.newFiber(0);
        clearRunq(s);
        Capability cap = s.caps.get(0);
        check("w3-inbox.start-clear", !cap.inboxPending, "flag set at rest");
        s.postToOwner(target, new MessageWakeup(target, new Object()));
        check("w3-inbox.post-raises",
            cap.inboxPending && !cap.inbox.isEmpty(), "flag=" + cap.inboxPending);
        cap.drainInbox();
        check("w3-inbox.drain-clears",
            !cap.inboxPending && cap.inbox.isEmpty(),
            "flag=" + cap.inboxPending + " empty=" + cap.inbox.isEmpty());
        s.postToOwner(sender, new MessageWakeup(sender, new Object()));
        synchronized (RtsLock.LOCK) {
          cap.inbox.pollFirst();
        }
        cap.drainInbox();
        check("w3-inbox.drain-empty-quiet",
            !cap.inboxPending && cap.inbox.isEmpty(), "flag=" + cap.inboxPending);
      } finally {
        try {
          s.unbindCarrier(0);
        } catch (RuntimeException ignored) {
          // Never bound; directly-driven path.
        }
      }
    }
    // Mid-dispatch post: the very next block boundary drains and delivers.
    {
      Scheduler s = new Scheduler(1);
      try {
        Fiber target = s.newFiber(0);
        Fiber sender = s.newFiber(0);
        clearRunq(s);
        target.mask = Abi.UNMASKED;
        AtomicBoolean handlerRan = new AtomicBoolean();
        AtomicInteger handlerRuns = new AtomicInteger();
        AtomicInteger bodyRuns = new AtomicInteger();
        PingHandler handler = new PingHandler(handlerRan, handlerRuns);
        handler.self = Info.block(handler, 0, Abi.FUNCTION, "w3-ping-h", 0, 0, 0, 0);
        if (!CatchFrame.push(target, handler.self, Abi.UNMASKED)) {
          check("w3-inbox-mid.catch", false, "reserve failed");
          return;
        }
        HsException ex = new HsException(HsException.USER, "w3-ping");
        PostOnce body = new PostOnce(s, sender, ex, bodyRuns);
        target.next = Info.block(body, 0, Abi.FUNCTION, "w3-ping-body", 0, 0, 0, 0);
        addRunq(s, target);
        s.stepCapability(0);
        s.stepCapability(0);
        s.stepCapability(0);
        Capability cap = s.caps.get(0);
        check("w3-inbox-mid.delivered", handlerRan.get() && handlerRuns.get() == 1,
            "ran=" + handlerRan.get() + " runs=" + handlerRuns.get());
        check("w3-inbox-mid.no-tick-wait", bodyRuns.get() <= 5,
            "bodyRuns=" + bodyRuns.get());
        check("w3-inbox-mid.drained",
            !cap.inboxPending && cap.inbox.isEmpty(),
            "flag=" + cap.inboxPending);
        check("w3-inbox-mid.done",
            target.state == FiberState.DONE && target.faultMessage() == null,
            "state=" + target.state + " fault=" + target.faultMessage());
      } finally {
        try {
          s.unbindCarrier(0);
        } catch (RuntimeException ignored) {
          // Already unbound or never bound.
        }
      }
    }
  }

  private static void clearRunq(Scheduler s) {
    synchronized (RtsLock.LOCK) {
      for (Capability c : s.caps) {
        c.runq.clear();
      }
    }
  }

  private static void addRunq(Scheduler s, Fiber f) {
    synchronized (RtsLock.LOCK) {
      s.caps.get(f.capId).runq.remove(f);
      s.caps.get(f.capId).runq.addLast(f);
      f.runQueueCap = f.capId;
    }
  }

  /** Posts one throwTo to its own fiber on the first run, then CONTINUEs. */
  private static final class PostOnce extends Code {
    private final Scheduler s;
    private final Fiber sender;
    private final HsException ex;
    private final AtomicInteger runs;
    private final Info self = Info.block(this, 0, Abi.FUNCTION, "w3-post-once", 0, 0, 0, 0);

    PostOnce(Scheduler s, Fiber sender, HsException ex, AtomicInteger runs) {
      this.s = s;
      this.sender = sender;
      this.ex = ex;
      this.runs = runs;
    }

    @Override
    public int run(int label, Fiber f) {
      int n = runs.incrementAndGet();
      if (n == 1) {
        s.postToOwner(f, new MessageThrowTo(f, sender, ex, true));
        return Abi.CONTINUE;
      }
      // Liveness backstop: delivery must long precede this ceiling.
      if (n >= 3000) {
        return Abi.DONE;
      }
      return Abi.CONTINUE;
    }

    @Override
    public Info info(int label) {
      return self;
    }
  }

  /** Catch handler: records delivery, then RETURNs through Stop to DONE. */
  private static final class PingHandler extends Code {
    final AtomicBoolean saw;
    final AtomicInteger runs;
    Info self;

    PingHandler(AtomicBoolean saw, AtomicInteger runs) {
      this.saw = saw;
      this.runs = runs;
    }

    @Override
    public int run(int label, Fiber f) {
      saw.set(!(f.r[0] instanceof HsException) && "w3-ping".equals(f.r[0]));
      runs.incrementAndGet();
      return Abi.RETURN;
    }

    @Override
    public Info info(int label) {
      return self;
    }
  }

  // ------------------------------------------------------- W3-6 flag (+)

  /**
   * The child JVM always carries {@code -XX:-DontCompileHugeMethods} unless
   * the user already picked a polarity. Since Perf Wave 11-6 the same
   * defaults also carry {@code -XX:+UseCompactObjectHeaders} on its own
   * dimension (see {@code Wave11CompactHeadersCheck}); the equalities below
   * pin both flags, in emission order.
   */
  private static void hugeMethodsFlag() {
    check("w3-huge.value",
        "-XX:-DontCompileHugeMethods".equals(Reexec.HUGE_METHODS_FLAG),
        "flag=" + Reexec.HUGE_METHODS_FLAG);
    check("w3-huge.wired",
        Reexec.withJitDefaults(java.util.List.of()).equals(
            java.util.List.of("-XX:-DontCompileHugeMethods", "-XX:+UseCompactObjectHeaders")),
        "wired=" + Reexec.withJitDefaults(java.util.List.of()));
    java.util.List<String> userPlus =
        Reexec.withJitDefaults(java.util.List.of("-XX:+DontCompileHugeMethods"));
    check("w3-huge.user-wins",
        userPlus.equals(
            java.util.List.of("-XX:+DontCompileHugeMethods", "-XX:+UseCompactObjectHeaders")),
        "user=" + userPlus);
    java.util.List<String> userMinus =
        Reexec.withJitDefaults(
            java.util.List.of("-Xmx2g", "-XX:-DontCompileHugeMethods"));
    check("w3-huge.user-minus-kept",
        userMinus.equals(java.util.List.of(
            "-Xmx2g", "-XX:-DontCompileHugeMethods", "-XX:+UseCompactObjectHeaders")),
        "user=" + userMinus);
    check("w3-huge.allow-minus",
        Reexec.allowlistedResourceFlag("-XX:-DontCompileHugeMethods"),
        "allowlist dropped -XX:-DontCompileHugeMethods");
    check("w3-huge.allow-plus",
        Reexec.allowlistedResourceFlag("-XX:+DontCompileHugeMethods"),
        "allowlist dropped -XX:+DontCompileHugeMethods");
    check("w3-huge.allow-bogus",
        !Reexec.allowlistedResourceFlag("-XX:DontCompileHugeMethods=1"),
        "bogus flag allowlisted");
    java.util.List<String> defaultArgv =
        Reexec.execArgv("/bin/java", java.nio.file.Path.of("/app.jar"), List.of(),
            Reexec.withJitDefaults(List.of()), null);
    check("w3-huge.argv-default",
        defaultArgv.contains("-XX:-DontCompileHugeMethods"),
        "argv=" + defaultArgv);
    java.util.List<String> plusArgv =
        Reexec.execArgv("/bin/java", java.nio.file.Path.of("/app.jar"), List.of(),
            Reexec.withJitDefaults(List.of("-XX:+DontCompileHugeMethods")), null);
    check("w3-huge.argv-plus",
        plusArgv.contains("-XX:+DontCompileHugeMethods")
            && !plusArgv.contains("-XX:-DontCompileHugeMethods"),
        "argv=" + plusArgv);
  }

  /**
   * INV-QUAL-007 triad for the flat Pap layout (regression: combined PAPs
   * expose lanes via refAt/wordAt while array views stay empty; positive:
   * R2/W1R1 lane round-trips; negative: non-function targets refuse).
   */
  private static void papFlatTriad() {
    Info fun = funInfo("w3-flat-triad", 1, 1, 3);
    Pap pap = Pap.ofFunction(fun);
    // Regression: flat C0 has no lanes; array views stay empty by design.
    check("w3-flat-triad: regression C0 empty",
        pap.refCount() == 0 && pap.wordCount() == 0, "refs=" + pap.refCount());
    check("w3-flat-triad: regression C0 array views empty",
        pap.arrayRefsOrNull().length == 0 && pap.arrayWordsOrNull().length == 0, "array non-empty");
    // Positive (+): a 2-lane undersaturated PAP keeps order via refAt/wordAt.
    Fiber f = fiber();
    int st = Apply.applyRW(f, pap, "a", 7L);
    boolean ok = st == Abi.RETURN && f.r[0] instanceof Pap q
        && q.arityLeft == 1 && q.refCount() == 1 && "a".equals(q.refAt(0))
        && q.wordCount() == 1 && q.wordAt(0) == 7L;
    check("w3-flat-triad: + RW lanes round-trip", ok, "r0=" + f.r[0]);
    // Negative (-): non-function targets refuse in every lane signature.
    Object bad = "not-a-function";
    check("w3-flat-triad: - RR refuses", Apply.applyRR(fiber(), bad, "a", "b") == Abi.FAULT, "no fault");
    check("w3-flat-triad: - WW refuses", Apply.applyWW(fiber(), bad, 1L, 2L) == Abi.FAULT, "no fault");
  }
}
