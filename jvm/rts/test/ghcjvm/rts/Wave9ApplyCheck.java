// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.util.ArrayList;
import java.util.Arrays;
import java.util.List;
import java.util.Objects;

/**
 * Wave 9-4 RTS apply checks (WT 9-4): zero-scratch short PAP drains, the
 * {@code INDIRECTION -> Pap} shortcut, and the {@code FAST_RUNTIME} gate.
 *
 * <ul>
 *   <li>{@code k = 1}, {@code k = 2} (zero-scratch locals) and {@code k = 3}
 *       (general loop) drains across word/ref/void permutations, including
 *       zero-growth lane sharing.</li>
 *   <li>{@code INDIRECTION -> Pap} (1-hop and multi-hop) for {@link
 *       Apply#applyWord}, {@link Apply#applyRef}, {@link Apply#applyVoid},
 *       {@link Apply#applyRR}, {@link Apply#applyRW}, {@link Apply#applyWR}
 *       and {@link Apply#applyWW}, each compared step-for-step against the
 *       slow path (push frames, {@code ENTER} the thunk, run the stacked
 *       {@link ApplyFrame}s).</li>
 *   <li>{@code -Dghcjvm.fastRuntime=true} behavior: open drain gate, skipped
 *       register-lane fills, fuel-decrement {@code YIELD}/{@code CONTINUE}.</li>
 *   <li>Negative cases: unevaluated/black-hole thunks, indirections over a
 *       {@link Con}, a raise closure or an {@link ApStack}, cyclic
 *       indirections, tight stack limits, checking fibers, and the public
 *       {@link Pap} cloning constructor.</li>
 * </ul>
 *
 * <p>Mode-aware entry point, 100% pure in-process Java in both modes: with
 * {@code -Dghcjvm.fastRuntime=true} (or {@code -Dghcjvm.allowUserFfi=true},
 * the packaged {@code JarMain}/nofib configuration) {@link #main} runs the
 * fast-mode suite directly; otherwise it verifies the default-mode
 * invariants (closed gate, conservative fallback paths reaching the same
 * Haskell results, active register clearing). The Makefile runs this check
 * in both default mode and with {@code -Dghcjvm.fastRuntime=true} to cover
 * both suites. Callable from {@link SelfCheck}; returns the failure count.
 */
public final class Wave9ApplyCheck {
  private Wave9ApplyCheck() {}

  private static final List<String> FAILURES = new ArrayList<>();

  private static void check(String name, boolean ok, String detail) {
    System.out.println((ok ? "ok " : "FAIL ") + name + (ok ? "" : ": " + detail));
    if (!ok) {
      FAILURES.add(name);
    }
  }

  /**
   * Whether the fast runtime is armed, mirroring {@code Apply}/{@code Pap}:
   * user FFI allowed or the packaged pre-armed fast mode.
   */
  private static final boolean FAST_RUNTIME =
      Boolean.getBoolean("ghcjvm.allowUserFfi") || Boolean.getBoolean("ghcjvm.fastRuntime");

  /**
   * Runs every fast-mode section; requires {@link #FAST_RUNTIME}. Returns the
   * failure count. Callable from {@link SelfCheck}.
   */
  public static int run() {
    FAILURES.clear();
    check("w9-gate-open", Apply.drainGateOpen(fiber()), "drain gate closed without fastRuntime?");
    try {
      drainsK1();
    } catch (Throwable t) {
      check("w9-drain-k1-ran", false, t.toString());
    }
    try {
      drainsK2();
    } catch (Throwable t) {
      check("w9-drain-k2-ran", false, t.toString());
    }
    try {
      drainsK3();
    } catch (Throwable t) {
      check("w9-drain-k3-ran", false, t.toString());
    }
    try {
      laneSharing();
    } catch (Throwable t) {
      check("w9-sharing-ran", false, t.toString());
    }
    try {
      indirectionSingle();
    } catch (Throwable t) {
      check("w9-ind-single-ran", false, t.toString());
    }
    try {
      indirectionTwoArg();
    } catch (Throwable t) {
      check("w9-ind-twoarg-ran", false, t.toString());
    }
    try {
      indirectionSpillBoundary();
    } catch (Throwable t) {
      check("w9-ind-spill-ran", false, t.toString());
    }
    try {
      fastRuntimeBehavior();
    } catch (Throwable t) {
      check("w9-fastruntime-ran", false, t.toString());
    }
    try {
      negative();
    } catch (Throwable t) {
      check("w9-negative-ran", false, t.toString());
    }
    return FAILURES.size();
  }

  /**
   * Runs the default-mode invariants. Returns the failure count.
   */
  public static int runDefaultMode() {
    FAILURES.clear();
    try {
      defaultGateClosed();
    } catch (Throwable t) {
      check("w9-default-gate-ran", false, t.toString());
    }
    try {
      defaultDrainFallback();
    } catch (Throwable t) {
      check("w9-default-drain-ran", false, t.toString());
    }
    try {
      defaultIndirectionFallback();
    } catch (Throwable t) {
      check("w9-default-ind-ran", false, t.toString());
    }
    try {
      defaultRegisterClearing();
    } catch (Throwable t) {
      check("w9-default-clearing-ran", false, t.toString());
    }
    return FAILURES.size();
  }

  public static void main(String[] args) {
    int n;
    if (FAST_RUNTIME) {
      n = run();
    } else {
      n = runDefaultMode();
    }
    if (n != 0) {
      System.exit(1);
    }
  }

  // ------------------------------------------------------- default mode

  /** Gate stays closed without the fast runtime. */
  private static void defaultGateClosed() {
    check("w9-default-gate-closed", !Apply.drainGateOpen(fiber()),
        "drain gate open without fastRuntime?");
    check("w9-default-gate-checking-closed", !Apply.drainGateOpen(checkingFiber()),
        "drain gate open on a checking fiber without fastRuntime?");
  }

  /**
   * Conservative fallback for stacked frames: with the gate closed the head
   * apply takes the single-step path (one PAP, frames preserved), and running
   * the preserved frames reaches the same combined PAP the fast drain would
   * have built in one step.
   */
  private static void defaultDrainFallback() {
    // Ref lane: head plus one ref frame on an arity-4 function.
    {
      Info fun = funInfo("w9-default-drain-rr", 0, 4, 4);
      Pap pap = Pap.ofFunction(fun);
      Fiber f = fiber();
      pushRefFrame(f, "y");
      int st = Apply.applyRef(f, pap, "x");
      boolean singleOk = st == Abi.RETURN
          && f.r[0] instanceof Pap p
          && p.arityLeft == 3
          && p.arrayRefsOrNull().length == 1
          && "x".equals(p.arrayRefsOrNull()[0])
          && p.arrayWordsOrNull().length == 0
          && f.stackDepthRefs() == 2
          && f.stackDepthWords() == 0;
      check("w9-default-drain-single", singleOk,
          "status=" + st + " r0=" + papDesc(f.r[0])
              + " depths=" + f.stackDepthWords() + "/" + f.stackDepthRefs());
      if (singleOk) {
        int st2 = f.topInfo().code.run(0, f);
        boolean combinedOk = st2 == Abi.RETURN
            && f.r[0] instanceof Pap p2
            && p2.arityLeft == 2
            && p2.arrayRefsOrNull().length == 2
            && "x".equals(p2.arrayRefsOrNull()[0])
            && "y".equals(p2.arrayRefsOrNull()[1])
            && p2.arrayWordsOrNull().length == 0
            && p2.fun == fun
            && f.stackDepthRefs() == 0
            && f.stackDepthWords() == 0;
        check("w9-default-drain-combined", combinedOk,
            "status=" + st2 + " r0=" + papDesc(f.r[0]));
      }
    }
    // Word lane: head plus one word frame.
    {
      Info fun = funInfo("w9-default-drain-ww", 4, 0, 4);
      Pap pap = Pap.ofFunction(fun);
      Fiber f = fiber();
      pushWordFrame(f, 0xBEEFL);
      int st = Apply.applyWord(f, pap, 0x5A5AL);
      boolean singleOk = st == Abi.RETURN
          && f.r[0] instanceof Pap p
          && p.arityLeft == 3
          && p.arrayWordsOrNull().length == 1
          && p.arrayWordsOrNull()[0] == 0x5A5AL
          && f.stackDepthWords() == 1
          && f.stackDepthRefs() == 1;
      check("w9-default-drain-single-w", singleOk,
          "status=" + st + " r0=" + papDesc(f.r[0]));
      if (singleOk) {
        int st2 = f.topInfo().code.run(0, f);
        boolean combinedOk = st2 == Abi.RETURN
            && f.r[0] instanceof Pap p2
            && p2.arityLeft == 2
            && p2.arrayWordsOrNull().length == 2
            && p2.arrayWordsOrNull()[0] == 0x5A5AL
            && p2.arrayWordsOrNull()[1] == 0xBEEFL
            && f.stackDepthRefs() == 0
            && f.stackDepthWords() == 0;
        check("w9-default-drain-combined-w", combinedOk,
            "status=" + st2 + " r0=" + papDesc(f.r[0]));
      }
    }
  }

  /**
   * Conservative fallback for an evaluated-thunk indirection: with the gate
   * closed the head apply takes the slow {@code ENTER} path, and stepping the
   * thunk plus the preserved frame reaches the same PAP the shortcut would
   * have returned directly.
   */
  private static void defaultIndirectionFallback() {
    Info fun = funInfo("w9-default-ind", 0, 4, 4);
    Pap pap = Pap.ofFunction(fun);
    Thunk t = evaluatedTo("w9-default-ind-th", pap);
    Fiber f = fiber();
    int st = Apply.applyRef(f, t, "a0");
    boolean enterOk = st == Abi.ENTER
        && f.r[0] == t
        && f.stackDepthWords() == 0
        && f.stackDepthRefs() == 2;
    check("w9-default-ind-enter", enterOk, "status=" + st);
    if (!enterOk) {
      return;
    }
    int st2 = ((Thunk) f.r[0]).enter(f);
    boolean resolvedOk = st2 == Abi.RETURN && f.r[0] == pap;
    check("w9-default-ind-resolved", resolvedOk,
        "status=" + st2 + " r0=" + papDesc(f.r[0]));
    if (!resolvedOk) {
      return;
    }
    int st3 = f.topInfo().code.run(0, f);
    boolean finalOk = st3 == Abi.RETURN
        && f.r[0] instanceof Pap p
        && p.arityLeft == 3
        && p.arrayRefsOrNull().length == 1
        && "a0".equals(p.arrayRefsOrNull()[0])
        && p.fun == fun
        && f.stackDepthRefs() == 0
        && f.stackDepthWords() == 0;
    check("w9-default-ind-combined", finalOk,
        "status=" + st3 + " r0=" + papDesc(f.r[0]));
  }

  /**
   * Default mode keeps register clearing active and never yields on fuel:
   * a saturated apply installs the lanes, clears the rest, returns
   * {@code CONTINUE}, and leaves fuel untouched.
   */
  private static void defaultRegisterClearing() {
    {
      Info fun = funInfo("w9-default-clear", 0, 2, 2);
      Pap pap = Pap.ofFunction(fun);
      Fiber f = fiber();
      Object sentinel = new Object();
      f.r[2] = sentinel;
      f.r[9] = sentinel;
      f.w[3] = 0xDEADL;
      long fuelBefore = f.fuel;
      int st = Apply.applyRR(f, pap, "a0", "a1");
      boolean ok = st == Abi.CONTINUE
          && f.next == fun
          && "a0".equals(f.r[0])
          && "a1".equals(f.r[1])
          && f.r[2] == null
          && f.r[9] == null
          && f.w[3] == 0L
          && f.fuel == fuelBefore;
      check("w9-default-register-clearing", ok,
          "status=" + st + " r2=" + f.r[2] + " w3=" + f.w[3] + " fuel=" + f.fuel);
    }
    {
      Info fun = funInfo("w9-default-noyield", 0, 2, 2);
      Pap pap = Pap.ofFunction(fun);
      Fiber f = fuelFiber(1);
      int st = Apply.applyRR(f, pap, "a0", "a1");
      check("w9-default-no-yield", st == Abi.CONTINUE && f.next == fun && f.fuel == 1,
          "status=" + st + " fuel=" + f.fuel);
    }
  }

  // ---------------------------------------------------------- scaffolding

  private static Fiber fiber() {
    return new Fiber(Abi.DEFAULT_FUEL, Abi.DEFAULT_STACK_LIMIT, false);
  }

  private static Fiber checkingFiber() {
    return new Fiber(Abi.DEFAULT_FUEL, Abi.DEFAULT_STACK_LIMIT, true);
  }

  private static Fiber fuelFiber(long fuel) {
    return new Fiber(fuel, Abi.DEFAULT_STACK_LIMIT, false);
  }

  private static Info funInfo(String name, int wordArgs, int refArgs, int formalArity) {
    return Info.blockWithFormal(new DoneCode(name), 0, Abi.FUNCTION, name,
        wordArgs, refArgs, formalArity, 0, 0);
  }

  private static Info thunkInfo(String name) {
    return Info.block(new DoneCode(name), 0, Abi.THUNK, name, 0, 0, 0, 0);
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

  /** Thunk already evaluated to {@code pap} (single hop). */
  private static Thunk evaluatedTo(String name, Pap pap) {
    Thunk t = new Thunk(thunkInfo(name));
    t.publish(pap);
    return t;
  }

  /** Two-hop chain {@code t1 -> t2 -> pap}. Returns {@code t1}. */
  private static Thunk evaluatedChain(String name, Pap pap) {
    Thunk t2 = new Thunk(thunkInfo(name + "-inner"));
    t2.publish(pap);
    Thunk t1 = new Thunk(thunkInfo(name + "-outer"));
    t1.publish(t2);
    return t1;
  }

  /**
   * Multi-hop chain {@code t1 -> t2 -> ... -> tn -> pap}, all links
   * pre-published. Returns the thunks outer-first for the shortcut side,
   * which must see every link already evaluated.
   */
  private static List<Thunk> evaluatedChainN(String name, Pap pap, int hops) {
    if (hops < 1) {
      throw new IllegalArgumentException("hops=" + hops);
    }
    List<Thunk> chain = new ArrayList<>();
    Object next = pap;
    for (int i = hops; i >= 1; i--) {
      Thunk t = new Thunk(thunkInfo(name + "-" + i));
      t.publish(next);
      chain.add(0, t);
      next = t;
    }
    return chain;
  }

  /** Multi-hop chain of fresh unevaluated thunks, outer-first, for the slow side. */
  private static List<Thunk> freshChain(String name, int hops) {
    if (hops < 1) {
      throw new IllegalArgumentException("hops=" + hops);
    }
    List<Thunk> chain = new ArrayList<>();
    for (int i = 1; i <= hops; i++) {
      chain.add(new Thunk(thunkInfo(name + "-" + i)));
    }
    return chain;
  }

  private static boolean samePap(Pap a, Pap b) {
    return a != null
        && b != null
        && a.fun == b.fun
        && a.arityLeft == b.arityLeft
        && Arrays.equals(a.arrayWordsOrNull(), b.arrayWordsOrNull())
        && Arrays.equals(a.arrayRefsOrNull(), b.arrayRefsOrNull())
        && Arrays.equals(a.argReps(), b.argReps());
  }

  private static String papDesc(Object r0) {
    if (!(r0 instanceof Pap p)) {
      return String.valueOf(r0);
    }
    return "Pap(left=" + p.arityLeft + " words=" + Arrays.toString(p.arrayWordsOrNull())
        + " refs=" + Arrays.toString(p.arrayRefsOrNull()) + " reps=" + Arrays.toString(p.argReps()) + ")";
  }

  private static boolean isApplyFrame(Info top) {
    return top == ApplyFrame.ref() || top == ApplyFrame.word() || top == ApplyFrame.voidFrame();
  }

  // ------------------------------------------------------- k = 1 drains

  /**
   * Zero-scratch {@code k = 1} folds through the public single-argument
   * entries: head plus one stacked frame over word/ref/void permutations.
   */
  private static void drainsK1() {
    // Head ref over a ref frame: pure-ref extension on a fresh PAP.
    {
      Info fun = funInfo("w9-k1-rr", 0, 4, 4);
      Pap pap = Pap.ofFunction(fun);
      Fiber f = fiber();
      pushRefFrame(f, "y");
      int st = Apply.applyRef(f, pap, "x");
      boolean ok = st == Abi.RETURN
          && f.r[0] instanceof Pap p
          && p.arityLeft == 2
          && p.arrayRefsOrNull().length == 2
          && "x".equals(p.arrayRefsOrNull()[0])
          && "y".equals(p.arrayRefsOrNull()[1])
          && p.arrayWordsOrNull().length == 0
          && p.argReps().length == 2
          && p.argReps()[0] == Abi.REP_REF
          && p.argReps()[1] == Abi.REP_REF
          && p.fun == fun
          && f.stackDepthRefs() == 0
          && f.stackDepthWords() == 0;
      check("w9-k1-rr", ok, "status=" + st + " r0=" + papDesc(f.r[0]));
    }
    // Head word over a word frame.
    {
      Info fun = funInfo("w9-k1-ww", 4, 0, 4);
      Pap pap = Pap.ofFunction(fun);
      Fiber f = fiber();
      pushWordFrame(f, 0xBEEFL);
      int st = Apply.applyWord(f, pap, 0x5A5AL);
      boolean ok = st == Abi.RETURN
          && f.r[0] instanceof Pap p
          && p.arityLeft == 2
          && p.arrayWordsOrNull().length == 2
          && p.arrayWordsOrNull()[0] == 0x5A5AL
          && p.arrayWordsOrNull()[1] == 0xBEEFL
          && p.arrayRefsOrNull().length == 0
          && p.argReps().length == 2
          && p.argReps()[0] == Abi.REP_INT
          && p.argReps()[1] == Abi.REP_INT
          && f.stackDepthRefs() == 0
          && f.stackDepthWords() == 0;
      check("w9-k1-ww", ok, "status=" + st + " r0=" + papDesc(f.r[0]));
    }
    // Head void over a void frame: no lanes move, arity drops by two.
    {
      Info fun = funInfo("w9-k1-vv", 0, 2, 4);
      Pap pap = Pap.ofFunction(fun);
      Fiber f = fiber();
      pushVoidFrame(f);
      int st = Apply.applyVoid(f, pap);
      boolean ok = st == Abi.RETURN
          && f.r[0] instanceof Pap p
          && p.arityLeft == 2
          && p.arrayWordsOrNull().length == 0
          && p.arrayRefsOrNull().length == 0
          && p.argReps().length == 0
          && f.stackDepthRefs() == 0
          && f.stackDepthWords() == 0;
      check("w9-k1-vv", ok, "status=" + st + " r0=" + papDesc(f.r[0]));
    }
    // Head ref over a word frame (mixed lanes).
    {
      Info fun = funInfo("w9-k1-rw", 2, 2, 4);
      Pap pap = Pap.ofFunction(fun);
      Fiber f = fiber();
      pushWordFrame(f, 0xC0FFEEL);
      int st = Apply.applyRef(f, pap, "x");
      boolean ok = st == Abi.RETURN
          && f.r[0] instanceof Pap p
          && p.arityLeft == 2
          && p.arrayRefsOrNull().length == 1
          && "x".equals(p.arrayRefsOrNull()[0])
          && p.arrayWordsOrNull().length == 1
          && p.arrayWordsOrNull()[0] == 0xC0FFEEL
          && p.argReps().length == 2
          && p.argReps()[0] == Abi.REP_REF
          && p.argReps()[1] == Abi.REP_INT
          && f.stackDepthRefs() == 0
          && f.stackDepthWords() == 0;
      check("w9-k1-rw", ok, "status=" + st + " r0=" + papDesc(f.r[0]));
    }
    // Head word over a ref frame (mixed lanes).
    {
      Info fun = funInfo("w9-k1-wr", 2, 2, 4);
      Pap pap = Pap.ofFunction(fun);
      Fiber f = fiber();
      pushRefFrame(f, "y");
      int st = Apply.applyWord(f, pap, 0x5A5AL);
      boolean ok = st == Abi.RETURN
          && f.r[0] instanceof Pap p
          && p.arityLeft == 2
          && p.arrayWordsOrNull().length == 1
          && p.arrayWordsOrNull()[0] == 0x5A5AL
          && p.arrayRefsOrNull().length == 1
          && "y".equals(p.arrayRefsOrNull()[0])
          && p.argReps().length == 2
          && p.argReps()[0] == Abi.REP_INT
          && p.argReps()[1] == Abi.REP_REF
          && f.stackDepthRefs() == 0
          && f.stackDepthWords() == 0;
      check("w9-k1-wr", ok, "status=" + st + " r0=" + papDesc(f.r[0]));
    }
    // Head void over a ref frame.
    {
      Info fun = funInfo("w9-k1-vr", 0, 3, 4);
      Pap pap = Pap.ofFunction(fun);
      Fiber f = fiber();
      pushRefFrame(f, "y");
      int st = Apply.applyVoid(f, pap);
      boolean ok = st == Abi.RETURN
          && f.r[0] instanceof Pap p
          && p.arityLeft == 2
          && p.arrayRefsOrNull().length == 1
          && "y".equals(p.arrayRefsOrNull()[0])
          && p.arrayWordsOrNull().length == 0
          && p.argReps().length == 1
          && p.argReps()[0] == Abi.REP_REF
          && f.stackDepthRefs() == 0;
      check("w9-k1-vr", ok, "status=" + st + " r0=" + papDesc(f.r[0]));
    }
    // Head ref over a void frame.
    {
      Info fun = funInfo("w9-k1-rv", 0, 3, 4);
      Pap pap = Pap.ofFunction(fun);
      Fiber f = fiber();
      pushVoidFrame(f);
      int st = Apply.applyRef(f, pap, "x");
      boolean ok = st == Abi.RETURN
          && f.r[0] instanceof Pap p
          && p.arityLeft == 2
          && p.arrayRefsOrNull().length == 1
          && "x".equals(p.arrayRefsOrNull()[0])
          && p.argReps().length == 1
          && p.argReps()[0] == Abi.REP_REF
          && f.stackDepthRefs() == 0;
      check("w9-k1-rv", ok, "status=" + st + " r0=" + papDesc(f.r[0]));
    }
    // Captured lanes offset correctly: PAP already holding one word.
    {
      Info fun = funInfo("w9-k1-cap", 3, 1, 5);
      Pap base = Pap.ofFunction(fun);
      Object step = base.applyWord(0x1111L);
      Pap pap = (Pap) step;
      Fiber f = fiber();
      pushRefFrame(f, "y");
      int st = Apply.applyRef(f, pap, "x");
      boolean ok = st == Abi.RETURN
          && f.r[0] instanceof Pap p
          && p.arityLeft == 2
          && p.arrayWordsOrNull().length == 1
          && p.arrayWordsOrNull()[0] == 0x1111L
          && p.arrayRefsOrNull().length == 2
          && "x".equals(p.arrayRefsOrNull()[0])
          && "y".equals(p.arrayRefsOrNull()[1])
          && p.argReps().length == 3
          && f.stackDepthRefs() == 0
          && f.stackDepthWords() == 0;
      check("w9-k1-cap", ok, "status=" + st + " r0=" + papDesc(f.r[0]));
    }
  }

  // ------------------------------------------------------- k = 2 drains

  /** Zero-scratch {@code k = 2} folds: head plus two stacked frames. */
  private static void drainsK2() {
    // Pure refs: head plus two ref frames.
    {
      Info fun = funInfo("w9-k2-rrr", 0, 5, 5);
      Pap pap = Pap.ofFunction(fun);
      Fiber f = fiber();
      pushRefFrame(f, "z");
      pushRefFrame(f, "y");
      int st = Apply.applyRef(f, pap, "x");
      boolean ok = st == Abi.RETURN
          && f.r[0] instanceof Pap p
          && p.arityLeft == 2
          && p.arrayRefsOrNull().length == 3
          && "x".equals(p.arrayRefsOrNull()[0])
          && "y".equals(p.arrayRefsOrNull()[1])
          && "z".equals(p.arrayRefsOrNull()[2])
          && p.arrayWordsOrNull().length == 0
          && p.argReps().length == 3
          && f.stackDepthRefs() == 0
          && f.stackDepthWords() == 0;
      check("w9-k2-rrr", ok, "status=" + st + " r0=" + papDesc(f.r[0]));
    }
    // Pure words: head plus two word frames.
    {
      Info fun = funInfo("w9-k2-www", 5, 0, 5);
      Pap pap = Pap.ofFunction(fun);
      Fiber f = fiber();
      pushWordFrame(f, 3L);
      pushWordFrame(f, 2L);
      int st = Apply.applyWord(f, pap, 1L);
      boolean ok = st == Abi.RETURN
          && f.r[0] instanceof Pap p
          && p.arityLeft == 2
          && p.arrayWordsOrNull().length == 3
          && p.arrayWordsOrNull()[0] == 1L
          && p.arrayWordsOrNull()[1] == 2L
          && p.arrayWordsOrNull()[2] == 3L
          && p.arrayRefsOrNull().length == 0
          && p.argReps().length == 3
          && f.stackDepthRefs() == 0
          && f.stackDepthWords() == 0;
      check("w9-k2-www", ok, "status=" + st + " r0=" + papDesc(f.r[0]));
    }
    // Mixed: head ref, word on top, ref below.
    {
      Info fun = funInfo("w9-k2-rwr", 2, 3, 5);
      Pap pap = Pap.ofFunction(fun);
      Fiber f = fiber();
      pushRefFrame(f, "z");
      pushWordFrame(f, 0xC0FFEEL);
      int st = Apply.applyRef(f, pap, "x");
      boolean ok = st == Abi.RETURN
          && f.r[0] instanceof Pap p
          && p.arityLeft == 2
          && p.arrayRefsOrNull().length == 2
          && "x".equals(p.arrayRefsOrNull()[0])
          && "z".equals(p.arrayRefsOrNull()[1])
          && p.arrayWordsOrNull().length == 1
          && p.arrayWordsOrNull()[0] == 0xC0FFEEL
          && p.argReps().length == 3
          && p.argReps()[0] == Abi.REP_REF
          && p.argReps()[1] == Abi.REP_INT
          && p.argReps()[2] == Abi.REP_REF
          && f.stackDepthRefs() == 0
          && f.stackDepthWords() == 0;
      check("w9-k2-rwr", ok, "status=" + st + " r0=" + papDesc(f.r[0]));
    }
    // Head word with word over ref below.
    {
      Info fun = funInfo("w9-k2-wwr", 3, 2, 5);
      Pap pap = Pap.ofFunction(fun);
      Fiber f = fiber();
      pushRefFrame(f, "z");
      pushWordFrame(f, 2L);
      int st = Apply.applyWord(f, pap, 1L);
      boolean ok = st == Abi.RETURN
          && f.r[0] instanceof Pap p
          && p.arityLeft == 2
          && p.arrayWordsOrNull().length == 2
          && p.arrayWordsOrNull()[0] == 1L
          && p.arrayWordsOrNull()[1] == 2L
          && p.arrayRefsOrNull().length == 1
          && "z".equals(p.arrayRefsOrNull()[0])
          && p.argReps().length == 3
          && p.argReps()[0] == Abi.REP_INT
          && p.argReps()[1] == Abi.REP_INT
          && p.argReps()[2] == Abi.REP_REF
          && f.stackDepthRefs() == 0
          && f.stackDepthWords() == 0;
      check("w9-k2-wwr", ok, "status=" + st + " r0=" + papDesc(f.r[0]));
    }
    // Voids interleaved: head void over void over ref.
    {
      Info fun = funInfo("w9-k2-vvr", 0, 3, 5);
      Pap pap = Pap.ofFunction(fun);
      Fiber f = fiber();
      pushRefFrame(f, "z");
      pushVoidFrame(f);
      int st = Apply.applyVoid(f, pap);
      boolean ok = st == Abi.RETURN
          && f.r[0] instanceof Pap p
          && p.arityLeft == 2
          && p.arrayRefsOrNull().length == 1
          && "z".equals(p.arrayRefsOrNull()[0])
          && p.arrayWordsOrNull().length == 0
          && p.argReps().length == 1
          && p.argReps()[0] == Abi.REP_REF
          && f.stackDepthRefs() == 0
          && f.stackDepthWords() == 0;
      check("w9-k2-vvr", ok, "status=" + st + " r0=" + papDesc(f.r[0]));
    }
    // Head ref over void over word.
    {
      Info fun = funInfo("w9-k2-rvw", 2, 3, 5);
      Pap pap = Pap.ofFunction(fun);
      Fiber f = fiber();
      pushWordFrame(f, 9L);
      pushVoidFrame(f);
      int st = Apply.applyRef(f, pap, "x");
      boolean ok = st == Abi.RETURN
          && f.r[0] instanceof Pap p
          && p.arityLeft == 2
          && p.arrayRefsOrNull().length == 1
          && "x".equals(p.arrayRefsOrNull()[0])
          && p.arrayWordsOrNull().length == 1
          && p.arrayWordsOrNull()[0] == 9L
          && p.argReps().length == 2
          && f.stackDepthRefs() == 0
          && f.stackDepthWords() == 0;
      check("w9-k2-rvw", ok, "status=" + st + " r0=" + papDesc(f.r[0]));
    }
  }

  // ------------------------------------------------------- k = 3 drains

  /** General-loop {@code k = 3} folds stay exact (and share zero-growth lanes). */
  private static void drainsK3() {
    // Pure refs through the general loop.
    {
      Info fun = funInfo("w9-k3-rrrr", 0, 6, 6);
      Pap pap = Pap.ofFunction(fun);
      Fiber f = fiber();
      pushRefFrame(f, "w");
      pushRefFrame(f, "z");
      pushRefFrame(f, "y");
      int st = Apply.applyRef(f, pap, "x");
      boolean ok = st == Abi.RETURN
          && f.r[0] instanceof Pap p
          && p.arityLeft == 2
          && p.arrayRefsOrNull().length == 4
          && "x".equals(p.arrayRefsOrNull()[0])
          && "y".equals(p.arrayRefsOrNull()[1])
          && "z".equals(p.arrayRefsOrNull()[2])
          && "w".equals(p.arrayRefsOrNull()[3])
          && p.arrayWordsOrNull().length == 0
          && p.argReps().length == 4
          && f.stackDepthRefs() == 0
          && f.stackDepthWords() == 0;
      check("w9-k3-rrrr", ok, "status=" + st + " r0=" + papDesc(f.r[0]));
    }
    // Mixed lanes through the general loop.
    {
      Info fun = funInfo("w9-k3-mix", 3, 3, 6);
      Pap pap = Pap.ofFunction(fun);
      Fiber f = fiber();
      pushWordFrame(f, 8L);
      pushRefFrame(f, "z");
      pushWordFrame(f, 7L);
      int st = Apply.applyRef(f, pap, "x");
      boolean ok = st == Abi.RETURN
          && f.r[0] instanceof Pap p
          && p.arityLeft == 2
          && p.arrayRefsOrNull().length == 2
          && "x".equals(p.arrayRefsOrNull()[0])
          && "z".equals(p.arrayRefsOrNull()[1])
          && p.arrayWordsOrNull().length == 2
          && p.arrayWordsOrNull()[0] == 7L
          && p.arrayWordsOrNull()[1] == 8L
          && p.argReps().length == 4
          && p.argReps()[0] == Abi.REP_REF
          && p.argReps()[1] == Abi.REP_INT
          && p.argReps()[2] == Abi.REP_REF
          && p.argReps()[3] == Abi.REP_INT
          && f.stackDepthRefs() == 0
          && f.stackDepthWords() == 0;
      check("w9-k3-mix", ok, "status=" + st + " r0=" + papDesc(f.r[0]));
    }
    // Pure words through the general loop.
    {
      Info fun = funInfo("w9-k3-wwww", 6, 0, 6);
      Pap pap = Pap.ofFunction(fun);
      Fiber f = fiber();
      pushWordFrame(f, 4L);
      pushWordFrame(f, 3L);
      pushWordFrame(f, 2L);
      int st = Apply.applyWord(f, pap, 1L);
      boolean ok = st == Abi.RETURN
          && f.r[0] instanceof Pap p
          && p.arityLeft == 2
          && p.arrayWordsOrNull().length == 4
          && p.arrayWordsOrNull()[0] == 1L
          && p.arrayWordsOrNull()[1] == 2L
          && p.arrayWordsOrNull()[2] == 3L
          && p.arrayWordsOrNull()[3] == 4L
          && p.arrayRefsOrNull().length == 0
          && f.stackDepthRefs() == 0
          && f.stackDepthWords() == 0;
      check("w9-k3-wwww", ok, "status=" + st + " r0=" + papDesc(f.r[0]));
    }
  }

  // ------------------------------------------------ zero-growth sharing

  /**
   * Zero-growth lanes share the source array instead of cloning it: a
   * pure-ref extension keeps {@code pap.arrayWordsOrNull()}, a pure-word extension keeps
   * {@code pap.arrayRefsOrNull()}, and an all-void fold keeps every lane. The pre-existing
   * {@link Pap#applyWord}/{@link Pap#applyRef} sharing is pinned too, as is
   * the unchanged defensive clone of the public {@link Pap} constructor.
   */
  private static void laneSharing() {
    // k = 1 pure-ref: words lane shared by identity.
    {
      Info fun = funInfo("w9-share-k1r", 0, 4, 4);
      Pap pap = Pap.ofFunction(fun);
      Fiber f = fiber();
      pushRefFrame(f, "y");
      int st = Apply.applyRef(f, pap, "x");
      boolean ok = st == Abi.RETURN
          && f.r[0] instanceof Pap p
          && p.arrayWordsOrNull() == pap.arrayWordsOrNull()
          && p.arrayRefsOrNull().length == 2;
      check("w9-share-k1r", ok, "status=" + st + " r0=" + papDesc(f.r[0]));
    }
    // k = 1 pure-word: refs lane shared by identity.
    {
      Info fun = funInfo("w9-share-k1w", 4, 0, 4);
      Pap pap = Pap.ofFunction(fun);
      Fiber f = fiber();
      pushWordFrame(f, 2L);
      int st = Apply.applyWord(f, pap, 1L);
      boolean ok = st == Abi.RETURN
          && f.r[0] instanceof Pap p
          && p.arrayRefsOrNull() == pap.arrayRefsOrNull()
          && p.arrayWordsOrNull().length == 2;
      check("w9-share-k1w", ok, "status=" + st + " r0=" + papDesc(f.r[0]));
    }
    // k = 2 pure-ref: words lane shared by identity.
    {
      Info fun = funInfo("w9-share-k2r", 0, 5, 5);
      Pap pap = Pap.ofFunction(fun);
      Fiber f = fiber();
      pushRefFrame(f, "z");
      pushRefFrame(f, "y");
      int st = Apply.applyRef(f, pap, "x");
      boolean ok = st == Abi.RETURN
          && f.r[0] instanceof Pap p
          && p.arrayWordsOrNull() == pap.arrayWordsOrNull()
          && p.arrayRefsOrNull().length == 3;
      check("w9-share-k2r", ok, "status=" + st + " r0=" + papDesc(f.r[0]));
    }
    // k = 2 pure-word: refs lane shared by identity.
    {
      Info fun = funInfo("w9-share-k2w", 5, 0, 5);
      Pap pap = Pap.ofFunction(fun);
      Fiber f = fiber();
      pushWordFrame(f, 3L);
      pushWordFrame(f, 2L);
      int st = Apply.applyWord(f, pap, 1L);
      boolean ok = st == Abi.RETURN
          && f.r[0] instanceof Pap p
          && p.arrayRefsOrNull() == pap.arrayRefsOrNull()
          && p.arrayWordsOrNull().length == 3;
      check("w9-share-k2w", ok, "status=" + st + " r0=" + papDesc(f.r[0]));
    }
    // k = 3 pure-ref (general loop): words lane shared by identity.
    {
      Info fun = funInfo("w9-share-k3r", 0, 6, 6);
      Pap pap = Pap.ofFunction(fun);
      Fiber f = fiber();
      pushRefFrame(f, "w");
      pushRefFrame(f, "z");
      pushRefFrame(f, "y");
      int st = Apply.applyRef(f, pap, "x");
      boolean ok = st == Abi.RETURN
          && f.r[0] instanceof Pap p
          && p.arrayWordsOrNull() == pap.arrayWordsOrNull()
          && p.arrayRefsOrNull().length == 4;
      check("w9-share-k3r", ok, "status=" + st + " r0=" + papDesc(f.r[0]));
    }
    // k = 3 pure-word (general loop): refs lane shared by identity.
    {
      Info fun = funInfo("w9-share-k3w", 6, 0, 6);
      Pap pap = Pap.ofFunction(fun);
      Fiber f = fiber();
      pushWordFrame(f, 4L);
      pushWordFrame(f, 3L);
      pushWordFrame(f, 2L);
      int st = Apply.applyWord(f, pap, 1L);
      boolean ok = st == Abi.RETURN
          && f.r[0] instanceof Pap p
          && p.arrayRefsOrNull() == pap.arrayRefsOrNull()
          && p.arrayWordsOrNull().length == 4;
      check("w9-share-k3w", ok, "status=" + st + " r0=" + papDesc(f.r[0]));
    }
    // All-void k = 2: every lane shared by identity.
    {
      Info fun = funInfo("w9-share-k2v", 0, 2, 4);
      Pap pap = Pap.ofFunction(fun);
      Fiber f = fiber();
      pushVoidFrame(f);
      pushVoidFrame(f);
      Pap combined = Apply.combineDrained(f, pap, Apply.HEAD_VOID, 0L, null, 2);
      boolean ok = combined.arityLeft == 1
          && combined.arrayWordsOrNull() == pap.arrayWordsOrNull()
          && combined.arrayRefsOrNull() == pap.arrayRefsOrNull()
          && combined.argReps() == pap.argReps()
          && f.stackDepthRefs() == 0;
      check("w9-share-k2v", ok, papDesc(combined));
    }
    // Non-empty source lanes share (not just the empty singletons): a PAP
    // holding a word, extended by refs only, keeps its words array.
    {
      Info fun = funInfo("w9-share-cap", 2, 3, 5);
      Pap pap = (Pap) Pap.ofFunction(fun).applyWord(0x1111L);
      Fiber f = fiber();
      pushRefFrame(f, "z");
      pushRefFrame(f, "y");
      int st = Apply.applyRef(f, pap, "x");
      boolean ok = st == Abi.RETURN
          && f.r[0] instanceof Pap p
          && p.arrayWordsOrNull() == pap.arrayWordsOrNull()
          && p.arrayWordsOrNull().length == 1
          && p.arrayWordsOrNull()[0] == 0x1111L
          && p.arrayRefsOrNull().length == 3;
      check("w9-share-cap", ok, "status=" + st + " r0=" + papDesc(f.r[0]));
    }
    // Pap.applyWord shares the refs lane; Pap.applyRef shares the words lane.
    {
      Info fun = funInfo("w9-share-pap", 2, 2, 4);
      Pap pap = Pap.ofFunction(fun);
      Object rw = pap.applyWord(7L);
      Object rr = pap.applyRef("a");
      boolean ok = rw instanceof Pap pw
          && pw.arrayWordsOrNull().length == 1
          && pw.arrayWordsOrNull()[0] == 7L
          && pw.arrayRefsOrNull() == pap.arrayRefsOrNull()
          && rr instanceof Pap pr
          && pr.arrayRefsOrNull().length == 1
          && "a".equals(pr.arrayRefsOrNull()[0])
          && pr.arrayWordsOrNull() == pap.arrayWordsOrNull();
      check("w9-share-pap", ok, "rw=" + papDesc(rw) + " rr=" + papDesc(rr));
    }
    // Public Pap constructor still defensively clones caller arrays.
    {
      Info fun = funInfo("w9-share-clone", 1, 1, 3);
      long[] w = new long[] {1L};
      Object[] r = new Object[] {"a"};
      byte[] reps = new byte[] {Abi.REP_INT, Abi.REP_REF};
      Pap pap = Pap.ofN(Pap.descriptor("w9/clone"), fun, w, r, reps, 2);
      w[0] = 99L;
      r[0] = "mutated";
      reps[0] = Abi.REP_REF;
      boolean ok = pap.arrayWordsOrNull().length == 1
          && pap.arrayWordsOrNull()[0] == 1L
          && pap.arrayRefsOrNull().length == 1
          && "a".equals(pap.arrayRefsOrNull()[0])
          && pap.argReps().length == 2
          && pap.argReps()[0] == Abi.REP_INT;
      check("w9-share-clone", ok, papDesc(pap));
    }
  }

  // --------------------------------- INDIRECTION -> Pap: single-arg entries

  /**
   * Runs the slow path to completion without the dispatcher. The thunk starts
   * unevaluated so the {@code Apply} call is forced through
   * {@code enterThenApply*} ({@code ENTER} plus pushed frames, never the
   * shortcut); it is then published with {@code pap} — the value its first
   * evaluation would have produced — entered, and each stacked {@link
   * ApplyFrame} is run exactly as the dispatcher would. The end state
   * (status, {@code r[0]}, {@code next}, register lanes, stack depths) is
   * the oracle the shortcut must match. Genuinely single-hop only: multi-hop
   * comparisons must use {@link #runSlowChainToCompletion}, which steps real
   * chained indirections instead of collapsing to this 1-hop enter.
   */
  private static int runSlowToCompletion(Fiber f, Pap pap, int kind, long w, Object r) {
    Thunk thunk = new Thunk(thunkInfo("w9-slow"));
    int st;
    if (kind == Apply.HEAD_WORD) {
      st = Apply.applyWord(f, thunk, w);
    } else if (kind == Apply.HEAD_REF) {
      st = Apply.applyRef(f, thunk, r);
    } else {
      st = Apply.applyVoid(f, thunk);
    }
    if (st != Abi.ENTER) {
      throw new AssertionError("slow path did not ENTER: " + st);
    }
    thunk.publish(pap);
    st = thunk.enter(f);
    // Only RETURN keeps consuming stacked frames (the dispatcher runs
    // f.next on CONTINUE, e.g. an oversaturated enter leaving frames).
    while (st == Abi.RETURN && f.stackDepthRefs() > 0 && isApplyFrame(f.topInfo())) {
      st = f.topInfo().code.run(0, f);
    }
    return st;
  }

  /** Two-argument analogue of {@link #runSlowToCompletion}. */
  private static int runSlowTwoArg(
      Fiber f, Pap pap, int which, Object a0r, long a0w, Object a1r, long a1w) {
    Thunk thunk = new Thunk(thunkInfo("w9-slow2"));
    int st;
    if (which == 0) {
      st = Apply.applyRR(f, thunk, a0r, a1r);
    } else if (which == 1) {
      st = Apply.applyRW(f, thunk, a0r, a1w);
    } else if (which == 2) {
      st = Apply.applyWR(f, thunk, a0w, a1r);
    } else {
      st = Apply.applyWW(f, thunk, a0w, a1w);
    }
    if (st != Abi.ENTER) {
      throw new AssertionError("slow path did not ENTER: " + st);
    }
    thunk.publish(pap);
    st = thunk.enter(f);
    while (st == Abi.RETURN && f.stackDepthRefs() > 0 && isApplyFrame(f.topInfo())) {
      st = f.topInfo().code.run(0, f);
    }
    return st;
  }

  /**
   * Runs one single-argument head apply against {@code thunk}. Shared by the
   * chained slow-path helpers so every entry funnels through the same call.
   */
  private static int applySlowHead(Fiber f, Thunk thunk, int kind, long w, Object r) {
    if (kind == Apply.HEAD_WORD) {
      return Apply.applyWord(f, thunk, w);
    }
    if (kind == Apply.HEAD_REF) {
      return Apply.applyRef(f, thunk, r);
    }
    return Apply.applyVoid(f, thunk);
  }

  /** Two-argument analogue of {@link #applySlowHead}. */
  private static int applySlowHeadTwoArg(
      Fiber f, Thunk thunk, int which, Object a0r, long a0w, Object a1r, long a1w) {
    if (which == 0) {
      return Apply.applyRR(f, thunk, a0r, a1r);
    }
    if (which == 1) {
      return Apply.applyRW(f, thunk, a0r, a1w);
    }
    if (which == 2) {
      return Apply.applyWR(f, thunk, a0w, a1r);
    }
    return Apply.applyWW(f, thunk, a0w, a1w);
  }

  /**
   * Runs stacked {@link ApplyFrame}s after a {@link Abi#RETURN}, stopping at
   * the first {@link Abi#ENTER} (the next unevaluated thunk in a chain),
   * {@link Abi#RAISE}/{@link Abi#FAULT}, or a drained stack.
   */
  private static int pumpFrames(Fiber f, int st) {
    while (st == Abi.RETURN && f.stackDepthRefs() > 0 && isApplyFrame(f.topInfo())) {
      st = f.topInfo().code.run(0, f);
      if (st == Abi.ENTER) {
        break;
      }
    }
    return st;
  }

  /**
   * Steps a {@code Thunk -> ... -> Pap} chain exactly as the dispatcher
   * would: each thunk is entered once and each stacked {@link ApplyFrame}
   * runs in turn. When {@code publishAsWeGo} every thunk starts unevaluated
   * and is published to its successor (or {@code pap}) just before it is
   * entered, so every intermediate hop performs the real unary slow-path
   * reserve (including any segment spill it triggers); otherwise the chain
   * is already published and hops are only entered. Returns the first
   * {@link Abi#RAISE}/{@link Abi#FAULT}, else the drained end status.
   */
  private static int stepChain(Fiber f, List<Thunk> chain, Pap pap, boolean publishAsWeGo, int st) {
    for (int i = 0; i < chain.size(); i++) {
      if (st != Abi.ENTER) {
        throw new AssertionError("chain stalled before hop " + i + ": " + st);
      }
      Thunk cur = chain.get(i);
      if (publishAsWeGo) {
        cur.publish(i + 1 < chain.size() ? chain.get(i + 1) : pap);
      }
      if (f.r[0] != cur) {
        throw new AssertionError("chain diverged at hop " + i + ": r[0]=" + f.r[0]);
      }
      st = cur.enter(f);
      st = pumpFrames(f, st);
      if (st == Abi.RAISE || st == Abi.FAULT) {
        return st;
      }
    }
    return pumpFrames(f, st);
  }

  /**
   * Multi-hop analogue of {@link #runSlowToCompletion}: the {@code hops}
   * thunks start unevaluated and are published outer-to-inner as the chain is
   * stepped, so intermediate hops take the genuine unary slow path instead
   * of collapsing to a 1-hop {@code Thunk -> Pap} enter.
   */
  private static int runSlowChainToCompletion(
      Fiber f, Pap pap, int kind, long w, Object r, int hops) {
    List<Thunk> chain = freshChain("w9-slowchain", hops);
    int st = applySlowHead(f, chain.get(0), kind, w, r);
    if (st != Abi.ENTER) {
      throw new AssertionError("slow chain did not ENTER: " + st);
    }
    return stepChain(f, chain, pap, true, st);
  }

  /** Multi-hop analogue of {@link #runSlowTwoArg}. */
  private static int runSlowChainTwoArg(
      Fiber f, Pap pap, int which, Object a0r, long a0w, Object a1r, long a1w, int hops) {
    List<Thunk> chain = freshChain("w9-slowchain2", hops);
    int st = applySlowHeadTwoArg(f, chain.get(0), which, a0r, a0w, a1r, a1w);
    if (st != Abi.ENTER) {
      throw new AssertionError("slow chain did not ENTER: " + st);
    }
    return stepChain(f, chain, pap, true, st);
  }

  /**
   * Steps an already-published chain after the shortcut refused it (the head
   * apply hence returned {@link Abi#ENTER} via the slow path). Used by the
   * spill-boundary regressions to run the fast fiber's fallback to
   * completion.
   */
  private static int stepPublishedChain(Fiber f, List<Thunk> chain, int st) {
    if (st != Abi.ENTER) {
      throw new AssertionError("published chain did not ENTER: " + st);
    }
    return stepChain(f, chain, null, false, st);
  }

  private static void compareEndStates(
      String name, int stFast, Fiber fast, int stSlow, Fiber slow, int wLen, int rLen) {
    boolean statusOk = stFast == stSlow;
    boolean r0Ok;
    if (fast.r[0] instanceof Pap pf && slow.r[0] instanceof Pap ps) {
      r0Ok = samePap(pf, ps);
    } else {
      r0Ok = Objects.equals(fast.r[0], slow.r[0]);
    }
    boolean nextOk = fast.next == slow.next;
    boolean regsOk = true;
    for (int i = 0; i < wLen && regsOk; i++) {
      regsOk = fast.w[i] == slow.w[i];
    }
    for (int i = 0; i < rLen && regsOk; i++) {
      Object a = fast.r[i];
      Object b = slow.r[i];
      regsOk = a == null ? b == null : a.equals(b);
    }
    boolean stacksOk = fast.stackDepthWords() == slow.stackDepthWords()
        && fast.stackDepthRefs() == slow.stackDepthRefs();
    check(
        name,
        statusOk && r0Ok && nextOk && regsOk && stacksOk,
        "fast(status=" + stFast + " r0=" + papDesc(fast.r[0]) + ")"
            + " slow(status=" + stSlow + " r0=" + papDesc(slow.r[0]) + ")");
  }

  /**
   * {@code INDIRECTION -> Pap} for the single-argument entries, 1-hop and
   * 2-hop, undersaturated and saturated: the shortcut's single call must
   * match the stepped slow path exactly.
   */
  private static void indirectionSingle() {
    // applyWord undersaturated, 1-hop.
    {
      Info fun = funInfo("w9-ind-w1", 4, 0, 4);
      Pap pap = Pap.ofFunction(fun);
      Fiber fast = fiber();
      long fuelBefore = fast.fuel;
      int stFast = Apply.applyWord(fast, evaluatedTo("w9-w1", pap), 7L);
      Fiber slow = fiber();
      int stSlow = runSlowToCompletion(slow, pap, Apply.HEAD_WORD, 7L, null);
      compareEndStates("w9-ind-w1hop", stFast, fast, stSlow, slow, 0, 0);
      check("w9-ind-w1hop-fuel", fast.fuel == fuelBefore - 1,
          "fuel=" + fast.fuel + " expected=" + (fuelBefore - 1));
    }
    // applyWord undersaturated, 2-hop chain (two fuel units).
    {
      Info fun = funInfo("w9-ind-w2", 4, 0, 4);
      Pap pap = Pap.ofFunction(fun);
      Fiber fast = fiber();
      long fuelBefore = fast.fuel;
      int stFast = Apply.applyWord(fast, evaluatedChain("w9-w2", pap), 7L);
      boolean ok = stFast == Abi.RETURN
          && fast.r[0] instanceof Pap p
          && p.arityLeft == 3
          && p.arrayWordsOrNull().length == 1
          && p.arrayWordsOrNull()[0] == 7L
          && fast.stackDepthRefs() == 0
          && fast.fuel == fuelBefore - 2;
      check("w9-ind-w2hop", ok,
          "status=" + stFast + " r0=" + papDesc(fast.r[0]) + " fuel=" + fast.fuel);
    }
    // applyWord saturated (arity 1), 1-hop: enters with identical lanes.
    {
      Info fun = funInfo("w9-ind-wsat", 1, 0, 1);
      Pap pap = Pap.ofFunction(fun);
      Fiber fast = fiber();
      int stFast = Apply.applyWord(fast, evaluatedTo("w9-wsat", pap), 7L);
      Fiber slow = fiber();
      int stSlow = runSlowToCompletion(slow, pap, Apply.HEAD_WORD, 7L, null);
      compareEndStates("w9-ind-wsat", stFast, fast, stSlow, slow, 1, 0);
      check("w9-ind-wsat-next", fast.next == fun && slow.next == fun,
          "fast.next=" + fast.next + " slow.next=" + slow.next);
    }
    // applyRef undersaturated, 1-hop.
    {
      Info fun = funInfo("w9-ind-r1", 0, 4, 4);
      Pap pap = Pap.ofFunction(fun);
      Fiber fast = fiber();
      int stFast = Apply.applyRef(fast, evaluatedTo("w9-r1", pap), "a0");
      Fiber slow = fiber();
      int stSlow = runSlowToCompletion(slow, pap, Apply.HEAD_REF, 0L, "a0");
      compareEndStates("w9-ind-r1hop", stFast, fast, stSlow, slow, 0, 0);
    }
    // applyRef undersaturated, 2-hop.
    {
      Info fun = funInfo("w9-ind-r2", 0, 4, 4);
      Pap pap = Pap.ofFunction(fun);
      Fiber fast = fiber();
      int stFast = Apply.applyRef(fast, evaluatedChain("w9-r2", pap), "a0");
      Fiber slow = fiber();
      int stSlow = runSlowChainToCompletion(slow, pap, Apply.HEAD_REF, 0L, "a0", 2);
      compareEndStates("w9-ind-r2hop", stFast, fast, stSlow, slow, 0, 0);
    }
    // applyRef saturated (arity 1), 1-hop.
    {
      Info fun = funInfo("w9-ind-rsat", 0, 1, 1);
      Pap pap = Pap.ofFunction(fun);
      Fiber fast = fiber();
      int stFast = Apply.applyRef(fast, evaluatedTo("w9-rsat", pap), "a0");
      Fiber slow = fiber();
      int stSlow = runSlowToCompletion(slow, pap, Apply.HEAD_REF, 0L, "a0");
      compareEndStates("w9-ind-rsat", stFast, fast, stSlow, slow, 0, 1);
    }
    // applyRef 3-hop chain.
    {
      Info fun = funInfo("w9-ind-r3", 0, 4, 4);
      Pap pap = Pap.ofFunction(fun);
      Thunk t3 = new Thunk(thunkInfo("w9-r3-3"));
      t3.publish(pap);
      Thunk t2 = new Thunk(thunkInfo("w9-r3-2"));
      t2.publish(t3);
      Thunk t1 = new Thunk(thunkInfo("w9-r3-1"));
      t1.publish(t2);
      Fiber fast = fiber();
      long fuelBefore = fast.fuel;
      int stFast = Apply.applyRef(fast, t1, "a0");
      boolean ok = stFast == Abi.RETURN
          && fast.r[0] instanceof Pap p
          && p.arityLeft == 3
          && "a0".equals(p.arrayRefsOrNull()[0])
          && fast.fuel == fuelBefore - 3;
      check("w9-ind-r3hop", ok,
          "status=" + stFast + " r0=" + papDesc(fast.r[0]) + " fuel=" + fast.fuel);
    }
    // applyVoid undersaturated, 1-hop and 2-hop.
    {
      Info fun = funInfo("w9-ind-v1", 0, 2, 3);
      Pap pap = Pap.ofFunction(fun);
      Fiber fast = fiber();
      int stFast = Apply.applyVoid(fast, evaluatedTo("w9-v1", pap));
      Fiber slow = fiber();
      int stSlow = runSlowToCompletion(slow, pap, Apply.HEAD_VOID, 0L, null);
      compareEndStates("w9-ind-v1hop", stFast, fast, stSlow, slow, 0, 0);
    }
    {
      Info fun = funInfo("w9-ind-v2", 0, 2, 3);
      Pap pap = Pap.ofFunction(fun);
      Fiber fast = fiber();
      int stFast = Apply.applyVoid(fast, evaluatedChain("w9-v2", pap));
      Fiber slow = fiber();
      int stSlow = runSlowChainToCompletion(slow, pap, Apply.HEAD_VOID, 0L, null, 2);
      compareEndStates("w9-ind-v2hop", stFast, fast, stSlow, slow, 0, 0);
    }
    // applyVoid saturated (arity 1), 1-hop.
    {
      Info fun = funInfo("w9-ind-vsat", 1, 0, 1);
      Pap pap = Pap.ofFunction(fun);
      Fiber fast = fiber();
      int stFast = Apply.applyVoid(fast, evaluatedTo("w9-vsat", pap));
      Fiber slow = fiber();
      int stSlow = runSlowToCompletion(slow, pap, Apply.HEAD_VOID, 0L, null);
      compareEndStates("w9-ind-vsat", stFast, fast, stSlow, slow, 0, 0);
    }
    // Single-arg shortcut with pre-existing frames: drains identically.
    {
      Info fun = funInfo("w9-ind-pre", 0, 4, 4);
      Pap pap = Pap.ofFunction(fun);
      Fiber fast = fiber();
      pushRefFrame(fast, "z");
      int stFast = Apply.applyRef(fast, evaluatedTo("w9-pre", pap), "x");
      Fiber slow = fiber();
      pushRefFrame(slow, "z");
      int stSlow = runSlowToCompletion(slow, pap, Apply.HEAD_REF, 0L, "x");
      compareEndStates("w9-ind-pre", stFast, fast, stSlow, slow, 0, 0);
    }
  }

  // ---------------------------------- INDIRECTION -> Pap: two-arg entries

  /**
   * {@code INDIRECTION -> Pap} for {@link Apply#applyRR}, {@link
   * Apply#applyRW}, {@link Apply#applyWR} and {@link Apply#applyWW}: 1-hop
   * and 2-hop, undersaturated, saturated and oversaturated. With an empty
   * pre-stack the shortcut's single call must match the stepped slow path
   * exactly.
   */
  private static void indirectionTwoArg() {
    // applyRR undersaturated (arity 3), 1-hop and 2-hop.
    {
      Info fun = funInfo("w9-ind-rr1", 0, 3, 3);
      Pap pap = Pap.ofFunction(fun);
      Fiber fast = fiber();
      int stFast = Apply.applyRR(fast, evaluatedTo("w9-rr1", pap), "a0", "a1");
      Fiber slow = fiber();
      int stSlow = runSlowTwoArg(slow, pap, 0, "a0", 0L, "a1", 0L);
      compareEndStates("w9-ind-rr1hop", stFast, fast, stSlow, slow, 0, 0);
    }
    {
      Info fun = funInfo("w9-ind-rr2", 0, 3, 3);
      Pap pap = Pap.ofFunction(fun);
      Fiber fast = fiber();
      long fuelBefore = fast.fuel;
      int stFast = Apply.applyRR(fast, evaluatedChain("w9-rr2", pap), "a0", "a1");
      Fiber slow = fiber();
      int stSlow = runSlowChainTwoArg(slow, pap, 0, "a0", 0L, "a1", 0L, 2);
      compareEndStates("w9-ind-rr2hop", stFast, fast, stSlow, slow, 0, 0);
      check("w9-ind-rr2hop-fuel", fast.fuel == fuelBefore - 2,
          "fuel=" + fast.fuel + " expected=" + (fuelBefore - 2));
    }
    // applyRR saturated (arity 2), 1-hop: installs both lanes and enters.
    {
      Info fun = funInfo("w9-ind-rrsat", 0, 2, 2);
      Pap pap = Pap.ofFunction(fun);
      Fiber fast = fiber();
      int stFast = Apply.applyRR(fast, evaluatedTo("w9-rrsat", pap), "a0", "a1");
      Fiber slow = fiber();
      int stSlow = runSlowTwoArg(slow, pap, 0, "a0", 0L, "a1", 0L);
      compareEndStates("w9-ind-rrsat", stFast, fast, stSlow, slow, 0, 2);
    }
    // applyRR oversaturated (arity 1), 1-hop: pushes a1's frame and enters.
    {
      Info fun = funInfo("w9-ind-rrov", 0, 1, 1);
      Pap pap = Pap.ofFunction(fun);
      Fiber fast = fiber();
      int stFast = Apply.applyRR(fast, evaluatedTo("w9-rrov", pap), "a0", "a1");
      Fiber slow = fiber();
      int stSlow = runSlowTwoArg(slow, pap, 0, "a0", 0L, "a1", 0L);
      compareEndStates("w9-ind-rrov", stFast, fast, stSlow, slow, 0, 1);
    }
    // applyRW undersaturated (arity 3), 1-hop and 2-hop.
    {
      Info fun = funInfo("w9-ind-rw1", 1, 2, 3);
      Pap pap = Pap.ofFunction(fun);
      Fiber fast = fiber();
      int stFast = Apply.applyRW(fast, evaluatedTo("w9-rw1", pap), "a0", 11L);
      Fiber slow = fiber();
      int stSlow = runSlowTwoArg(slow, pap, 1, "a0", 0L, null, 11L);
      compareEndStates("w9-ind-rw1hop", stFast, fast, stSlow, slow, 0, 0);
    }
    {
      Info fun = funInfo("w9-ind-rw2", 1, 2, 3);
      Pap pap = Pap.ofFunction(fun);
      Fiber fast = fiber();
      int stFast = Apply.applyRW(fast, evaluatedChain("w9-rw2", pap), "a0", 11L);
      Fiber slow = fiber();
      int stSlow = runSlowChainTwoArg(slow, pap, 1, "a0", 0L, null, 11L, 2);
      compareEndStates("w9-ind-rw2hop", stFast, fast, stSlow, slow, 0, 0);
    }
    // applyRW saturated (arity 2), 1-hop.
    {
      Info fun = funInfo("w9-ind-rwsat", 1, 1, 2);
      Pap pap = Pap.ofFunction(fun);
      Fiber fast = fiber();
      int stFast = Apply.applyRW(fast, evaluatedTo("w9-rwsat", pap), "a0", 11L);
      Fiber slow = fiber();
      int stSlow = runSlowTwoArg(slow, pap, 1, "a0", 0L, null, 11L);
      compareEndStates("w9-ind-rwsat", stFast, fast, stSlow, slow, 1, 1);
    }
    // applyWR undersaturated (arity 3), 1-hop and 2-hop.
    {
      Info fun = funInfo("w9-ind-wr1", 2, 1, 3);
      Pap pap = Pap.ofFunction(fun);
      Fiber fast = fiber();
      int stFast = Apply.applyWR(fast, evaluatedTo("w9-wr1", pap), 10L, "a1");
      Fiber slow = fiber();
      int stSlow = runSlowTwoArg(slow, pap, 2, null, 10L, "a1", 0L);
      compareEndStates("w9-ind-wr1hop", stFast, fast, stSlow, slow, 0, 0);
    }
    {
      Info fun = funInfo("w9-ind-wr2", 2, 1, 3);
      Pap pap = Pap.ofFunction(fun);
      Fiber fast = fiber();
      int stFast = Apply.applyWR(fast, evaluatedChain("w9-wr2", pap), 10L, "a1");
      Fiber slow = fiber();
      int stSlow = runSlowChainTwoArg(slow, pap, 2, null, 10L, "a1", 0L, 2);
      compareEndStates("w9-ind-wr2hop", stFast, fast, stSlow, slow, 0, 0);
    }
    // applyWR saturated (arity 2), 1-hop.
    {
      Info fun = funInfo("w9-ind-wrsat", 1, 1, 2);
      Pap pap = Pap.ofFunction(fun);
      Fiber fast = fiber();
      int stFast = Apply.applyWR(fast, evaluatedTo("w9-wrsat", pap), 10L, "a1");
      Fiber slow = fiber();
      int stSlow = runSlowTwoArg(slow, pap, 2, null, 10L, "a1", 0L);
      compareEndStates("w9-ind-wrsat", stFast, fast, stSlow, slow, 1, 1);
    }
    // applyWW undersaturated (arity 3), 1-hop and 2-hop.
    {
      Info fun = funInfo("w9-ind-ww1", 3, 0, 3);
      Pap pap = Pap.ofFunction(fun);
      Fiber fast = fiber();
      int stFast = Apply.applyWW(fast, evaluatedTo("w9-ww1", pap), 10L, 11L);
      Fiber slow = fiber();
      int stSlow = runSlowTwoArg(slow, pap, 3, null, 10L, null, 11L);
      compareEndStates("w9-ind-ww1hop", stFast, fast, stSlow, slow, 0, 0);
    }
    {
      Info fun = funInfo("w9-ind-ww2", 3, 0, 3);
      Pap pap = Pap.ofFunction(fun);
      Fiber fast = fiber();
      int stFast = Apply.applyWW(fast, evaluatedChain("w9-ww2", pap), 10L, 11L);
      Fiber slow = fiber();
      int stSlow = runSlowChainTwoArg(slow, pap, 3, null, 10L, null, 11L, 2);
      compareEndStates("w9-ind-ww2hop", stFast, fast, stSlow, slow, 0, 0);
    }
    // applyWW saturated (arity 2), 1-hop.
    {
      Info fun = funInfo("w9-ind-wwsat", 2, 0, 2);
      Pap pap = Pap.ofFunction(fun);
      Fiber fast = fiber();
      int stFast = Apply.applyWW(fast, evaluatedTo("w9-wwsat", pap), 10L, 11L);
      Fiber slow = fiber();
      int stSlow = runSlowTwoArg(slow, pap, 3, null, 10L, null, 11L);
      compareEndStates("w9-ind-wwsat", stFast, fast, stSlow, slow, 2, 0);
    }
    // applyWW oversaturated (arity 1), 1-hop.
    {
      Info fun = funInfo("w9-ind-wwov", 1, 0, 1);
      Pap pap = Pap.ofFunction(fun);
      Fiber fast = fiber();
      int stFast = Apply.applyWW(fast, evaluatedTo("w9-wwov", pap), 10L, 11L);
      Fiber slow = fiber();
      int stSlow = runSlowTwoArg(slow, pap, 3, null, 10L, null, 11L);
      compareEndStates("w9-ind-wwov", stFast, fast, stSlow, slow, 1, 0);
    }
  }

  // ----------------------- INDIRECTION -> Pap: spill-boundary regressions

  /**
   * Fiber with 1024-slot banks and limit 1026, refs prefilled with inert
   * padding to {@code depth}. The padding sits below every frame the test
   * pushes; the boundary paths raise before any drain can reach it.
   */
  private static Fiber spillFiber(int depth) {
    Fiber f = new Fiber(Abi.DEFAULT_FUEL, 1026, false, 1024);
    if (!f.reserve(0, depth)) {
      throw new AssertionError("prefill reserve failed: " + f.faultMessage());
    }
    for (int i = 0; i < depth; i++) {
      f.pushR("w9-pad" + i);
    }
    if (f.stackDepthRefs() != depth) {
      throw new AssertionError("prefill depth=" + f.stackDepthRefs());
    }
    return f;
  }

  /** Both sides must raise {@code STACK_OVERFLOW} at identical stack depths. */
  private static void checkOverflowEquiv(
      String name, int stFast, Fiber fast, int stSlow, Fiber slow) {
    boolean overflowFast = stFast == Abi.RAISE
        && fast.raised != null
        && HsException.STACK_OVERFLOW.equals(fast.raised.tag());
    boolean overflowSlow = stSlow == Abi.RAISE
        && slow.raised != null
        && HsException.STACK_OVERFLOW.equals(slow.raised.tag());
    boolean depthsOk = fast.stackDepthWords() == slow.stackDepthWords()
        && fast.stackDepthRefs() == slow.stackDepthRefs();
    check(name, overflowFast && overflowSlow && depthsOk,
        "fast(status=" + stFast + " tag=" + (fast.raised == null ? "null" : fast.raised.tag())
            + " depths=" + fast.stackDepthWords() + "/" + fast.stackDepthRefs() + ")"
            + " slow(status=" + stSlow + " tag=" + (slow.raised == null ? "null" : slow.raised.tag())
            + " depths=" + slow.stackDepthWords() + "/" + slow.stackDepthRefs() + ")");
  }

  /**
   * P2 (senior review): the old {@code (wNeed, rNeed + 2)} headroom check
   * admitted multi-hop shortcuts whose slow path spills the segment at an
   * intermediate unary hop and then exceeds {@code stackLimit}. Each case
   * below pins the exact spill boundary for its entry: the fiber starts at
   * the named ref depth with 1024-slot banks and limit 1026, so hop 0 fills
   * the segment, one frame pops, and the intermediate unary reserve needs
   * one slot past the segment (the spill link pair then lands one slot past
   * the limit). The fixed headroom check must refuse the shortcut and fall
   * back to the same slow path, so fast and slow agree exactly: {@link
   * Abi#RAISE} with {@link HsException#STACK_OVERFLOW}.
   */
  private static void indirectionSpillBoundary() {
    // applyRR at depth 1020: 1020 + 4 = 1024 fills the segment, one frame
    // pops to 1022, and the intermediate applyRef reserve of 3 needs 1025:
    // spill adds the link pair, 1022 + 3 + 2 = 1027 > 1026.
    {
      Info fun = funInfo("w9-spill-rr", 0, 3, 3);
      Pap pap = Pap.ofFunction(fun);
      Fiber fast = spillFiber(1020);
      List<Thunk> chain = evaluatedChainN("w9-spill-rr", pap, 2);
      int stFast = Apply.applyRR(fast, chain.get(0), "a0", "a1");
      check("w9-spill-rr-refused", stFast == Abi.ENTER, "status=" + stFast);
      if (stFast == Abi.ENTER) {
        stFast = stepPublishedChain(fast, chain, stFast);
      }
      Fiber slow = spillFiber(1020);
      int stSlow = runSlowChainTwoArg(slow, pap, 0, "a0", 0L, "a1", 0L, 2);
      checkOverflowEquiv("w9-spill-rr", stFast, fast, stSlow, slow);
    }
    // applyRW at depth 1021: 1021 + 3 = 1024 fills the segment, the ref
    // frame pops to 1022, and the applyRef reserve of 3 needs 1025: spill,
    // 1022 + 3 + 2 = 1027 > 1026.
    {
      Info fun = funInfo("w9-spill-rw", 1, 2, 3);
      Pap pap = Pap.ofFunction(fun);
      Fiber fast = spillFiber(1021);
      List<Thunk> chain = evaluatedChainN("w9-spill-rw", pap, 2);
      int stFast = Apply.applyRW(fast, chain.get(0), "a0", 11L);
      check("w9-spill-rw-refused", stFast == Abi.ENTER, "status=" + stFast);
      if (stFast == Abi.ENTER) {
        stFast = stepPublishedChain(fast, chain, stFast);
      }
      Fiber slow = spillFiber(1021);
      int stSlow = runSlowChainTwoArg(slow, pap, 1, "a0", 0L, null, 11L, 2);
      checkOverflowEquiv("w9-spill-rw", stFast, fast, stSlow, slow);
    }
    // applyWR at depth 1021: symmetric to applyRW via the word frame; the
    // intermediate applyWord reserve of (1, 2) at refs 1023 needs 1025:
    // spill, 1023 + 2 + 2 = 1027 > 1026.
    {
      Info fun = funInfo("w9-spill-wr", 2, 1, 3);
      Pap pap = Pap.ofFunction(fun);
      Fiber fast = spillFiber(1021);
      List<Thunk> chain = evaluatedChainN("w9-spill-wr", pap, 2);
      int stFast = Apply.applyWR(fast, chain.get(0), 10L, "a1");
      check("w9-spill-wr-refused", stFast == Abi.ENTER, "status=" + stFast);
      if (stFast == Abi.ENTER) {
        stFast = stepPublishedChain(fast, chain, stFast);
      }
      Fiber slow = spillFiber(1021);
      int stSlow = runSlowChainTwoArg(slow, pap, 2, null, 10L, "a1", 0L, 2);
      checkOverflowEquiv("w9-spill-wr", stFast, fast, stSlow, slow);
    }
    // applyWW at depth 1022: 1022 + 2 = 1024 fills the segment, the word
    // frame pops to 1023, and the applyWord reserve of (1, 2) needs 1025:
    // spill, 1023 + 2 + 2 = 1027 > 1026.
    {
      Info fun = funInfo("w9-spill-ww", 3, 0, 3);
      Pap pap = Pap.ofFunction(fun);
      Fiber fast = spillFiber(1022);
      List<Thunk> chain = evaluatedChainN("w9-spill-ww", pap, 2);
      int stFast = Apply.applyWW(fast, chain.get(0), 10L, 11L);
      check("w9-spill-ww-refused", stFast == Abi.ENTER, "status=" + stFast);
      if (stFast == Abi.ENTER) {
        stFast = stepPublishedChain(fast, chain, stFast);
      }
      Fiber slow = spillFiber(1022);
      int stSlow = runSlowChainTwoArg(slow, pap, 3, null, 10L, null, 11L, 2);
      checkOverflowEquiv("w9-spill-ww", stFast, fast, stSlow, slow);
    }
  }

  // ------------------------------------------------ fastRuntime behavior

  /**
   * {@code ghcjvm.fastRuntime=true} behavior: the drain gate is open, a
   * saturated apply skips the register-lane clears and debits fuel, and an
   * exhausted fuel quantum yields instead of continuing.
   */
  private static void fastRuntimeBehavior() {
    // Saturated applyRR skips unused register lanes on a plain fiber.
    {
      Info fun = funInfo("w9-fr-fill", 0, 2, 2);
      Pap pap = Pap.ofFunction(fun);
      Fiber f = fiber();
      Object sentinel = new Object();
      f.r[2] = sentinel;
      f.r[9] = sentinel;
      f.w[3] = 0xDEADL;
      long fuelBefore = f.fuel;
      int st = Apply.applyRR(f, pap, "a0", "a1");
      boolean ok = st == Abi.CONTINUE
          && f.next == fun
          && "a0".equals(f.r[0])
          && "a1".equals(f.r[1])
          && f.r[2] == sentinel
          && f.r[9] == sentinel
          && f.w[3] == 0xDEADL
          && f.fuel == fuelBefore - 1;
      check("w9-fr-fill-skip", ok, "status=" + st + " r2=" + f.r[2] + " fuel=" + f.fuel);
    }
    // Checking fibers still clear unused lanes and still enter.
    {
      Info fun = funInfo("w9-fr-chk", 0, 2, 2);
      Pap pap = Pap.ofFunction(fun);
      Fiber f = checkingFiber();
      Object sentinel = new Object();
      f.r[2] = sentinel;
      f.r[9] = sentinel;
      f.w[3] = 0xDEADL;
      int st = Apply.applyRR(f, pap, "a0", "a1");
      boolean ok = st == Abi.CONTINUE
          && f.next == fun
          && "a0".equals(f.r[0])
          && "a1".equals(f.r[1])
          && f.r[2] == null
          && f.r[9] == null
          && f.w[3] == 0L;
      check("w9-fr-checking-clears", ok,
          "status=" + st + " r2=" + f.r[2] + " w3=" + f.w[3]);
    }
    // Shortcut plus saturating enter on one fuel unit yields.
    {
      Info fun = funInfo("w9-fr-yield", 0, 1, 1);
      Pap pap = Pap.ofFunction(fun);
      Fiber f = fuelFiber(2);
      int st = Apply.applyRef(f, evaluatedTo("w9-yield", pap), "a0");
      boolean ok = st == Abi.YIELD && f.next == fun && "a0".equals(f.r[0]);
      check("w9-fr-shortcut-yield", ok, "status=" + st + " fuel=" + f.fuel);
    }
    // Direct saturated apply on one fuel unit yields.
    {
      Info fun = funInfo("w9-fr-yield2", 0, 2, 2);
      Pap pap = Pap.ofFunction(fun);
      Fiber f = fuelFiber(1);
      int st = Apply.applyRR(f, pap, "a0", "a1");
      check("w9-fr-direct-yield", st == Abi.YIELD && f.next == fun,
          "status=" + st + " fuel=" + f.fuel);
    }
    // Pap.enter on one fuel unit yields (and nulls r0 when no refs captured).
    {
      Info fun = funInfo("w9-fr-enter", 1, 0, 1);
      Fiber f = fuelFiber(1);
      int st = Pap.enter(f, new Pap.Saturated(fun, new long[] {5L}, new Object[0]));
      boolean ok = st == Abi.YIELD && f.next == fun && f.w[0] == 5L && f.r[0] == null;
      check("w9-fr-enter-yield", ok, "status=" + st);
    }
  }

  // ------------------------------------------------------------- negatives

  /**
   * Minus cases: unevaluated and black-holed thunks, indirections over a
   * {@link Con}, a raise closure or an {@link ApStack}, a cyclic indirection
   * chain, a tight stack limit, armed async/checking guards, and a checking
   * fiber's register clearing.
   */
  private static void negative() {
    // Unevaluated thunks take the slow path on every entry (ENTER + frames).
    {
      Fiber f = fiber();
      int st = Apply.applyWord(f, new Thunk(thunkInfo("w9-neg-w")), 7L);
      check("w9-neg-uneval-word", st == Abi.ENTER
          && f.r[0] instanceof Thunk
          && f.stackDepthWords() == 1
          && f.stackDepthRefs() == 1, "status=" + st);
    }
    {
      Fiber f = fiber();
      int st = Apply.applyRef(f, new Thunk(thunkInfo("w9-neg-r")), "a");
      check("w9-neg-uneval-ref", st == Abi.ENTER
          && f.r[0] instanceof Thunk
          && f.stackDepthWords() == 0
          && f.stackDepthRefs() == 2, "status=" + st);
    }
    {
      Fiber f = fiber();
      int st = Apply.applyVoid(f, new Thunk(thunkInfo("w9-neg-v")));
      check("w9-neg-uneval-void", st == Abi.ENTER
          && f.r[0] instanceof Thunk
          && f.stackDepthRefs() == 1, "status=" + st);
    }
    {
      Fiber f = fiber();
      int st = Apply.applyRR(f, new Thunk(thunkInfo("w9-neg-rr")), "a0", "a1");
      check("w9-neg-uneval-rr", st == Abi.ENTER
          && f.r[0] instanceof Thunk
          && f.stackDepthRefs() == 4, "status=" + st);
    }
    {
      Fiber f = fiber();
      int st = Apply.applyRW(f, new Thunk(thunkInfo("w9-neg-rw")), "a0", 1L);
      check("w9-neg-uneval-rw", st == Abi.ENTER
          && f.r[0] instanceof Thunk
          && f.stackDepthWords() == 1
          && f.stackDepthRefs() == 3, "status=" + st);
    }
    {
      Fiber f = fiber();
      int st = Apply.applyWR(f, new Thunk(thunkInfo("w9-neg-wr")), 1L, "a1");
      check("w9-neg-uneval-wr", st == Abi.ENTER
          && f.r[0] instanceof Thunk
          && f.stackDepthWords() == 1
          && f.stackDepthRefs() == 3, "status=" + st);
    }
    {
      Fiber f = fiber();
      int st = Apply.applyWW(f, new Thunk(thunkInfo("w9-neg-ww")), 1L, 2L);
      check("w9-neg-uneval-ww", st == Abi.ENTER
          && f.r[0] instanceof Thunk
          && f.stackDepthWords() == 2
          && f.stackDepthRefs() == 2, "status=" + st);
    }
    // Black-holed thunk: never resolves, slow path.
    {
      Thunk blackholed = new Thunk(thunkInfo("w9-neg-bh"));
      check("w9-neg-bh-claimed", blackholed.tryClaimForTest(), "claim failed");
      Fiber f = fiber();
      int st = Apply.applyWord(f, blackholed, 7L);
      check("w9-neg-blackhole", st == Abi.ENTER && f.r[0] == blackholed,
          "status=" + st);
    }
    // INDIRECTION over a Con: not a Pap, slow path.
    {
      Info conInfo = Info.constructor("W#", 0, new byte[] {Abi.REP_INT});
      Con con = Con.make(conInfo, new long[] {42L}, new Object[0]);
      Thunk t = new Thunk(thunkInfo("w9-neg-con"));
      t.publish(con);
      Fiber f = fiber();
      int st = Apply.applyWord(f, t, 7L);
      check("w9-neg-con", st == Abi.ENTER && f.r[0] == t
          && f.stackDepthWords() == 1 && f.stackDepthRefs() == 1,
          "status=" + st);
    }
    // INDIRECTION over a raise closure: not a Pap, slow path.
    {
      Thunk t = new Thunk(thunkInfo("w9-neg-raise"));
      t.publishRaise(new HsException("w9-boom", "boom"));
      Fiber f = fiber();
      int st = Apply.applyRef(f, t, "a");
      check("w9-neg-raise", st == Abi.ENTER && f.r[0] == t,
          "status=" + st);
    }
    // INDIRECTION over an ApStack: not a Pap, slow path.
    {
      Thunk t = new Thunk(thunkInfo("w9-neg-ap"));
      t.publishApStack(new ApStack(List.of()));
      Fiber f = fiber();
      int st = Apply.applyVoid(f, t);
      check("w9-neg-apstack", st == Abi.ENTER && f.r[0] == t,
          "status=" + st);
    }
    // Cyclic indirection chain: bounded hops fall back cleanly, no hang.
    {
      Thunk t1 = new Thunk(thunkInfo("w9-neg-cyc1"));
      Thunk t2 = new Thunk(thunkInfo("w9-neg-cyc2"));
      t1.publish(t2);
      t2.publish(t1);
      Fiber f = fiber();
      int st = Apply.applyWord(f, t1, 7L);
      check("w9-neg-cycle", st == Abi.ENTER && f.r[0] == t1
          && f.stackDepthWords() == 1 && f.stackDepthRefs() == 1,
          "status=" + st);
    }
    // Tight stack limit: the headroom check refuses the shortcut and the
    // slow-path reserve raises STACK_OVERFLOW with no stack mutation.
    {
      Info fun = funInfo("w9-neg-lim", 1, 0, 1);
      Pap pap = Pap.ofFunction(fun);
      Thunk t = evaluatedTo("w9-lim", pap);
      Fiber f = new Fiber(Abi.DEFAULT_FUEL, 64, false);
      if (!f.reserve(0, 63)) {
        throw new AssertionError("prefill reserve failed: " + f.faultMessage());
      }
      for (int i = 0; i < 63; i++) {
        f.pushR("pad" + i);
      }
      int wordsBefore = f.stackDepthWords();
      int refsBefore = f.stackDepthRefs();
      int st = Apply.applyWord(f, t, 7L);
      boolean ok = st == Abi.RAISE
          && f.raised != null
          && HsException.STACK_OVERFLOW.equals(f.raised.tag())
          && f.r[0] == null
          && f.stackDepthWords() == wordsBefore
          && f.stackDepthRefs() == refsBefore;
      check("w9-neg-stacklimit", ok,
          "status=" + st + " fault=" + f.faultMessage());
    }
    // Same shape with room takes the shortcut and saturates.
    {
      Info fun = funInfo("w9-neg-limok", 1, 0, 1);
      Pap pap = Pap.ofFunction(fun);
      Thunk t = evaluatedTo("w9-limok", pap);
      Fiber f = new Fiber(Abi.DEFAULT_FUEL, 64, false);
      int st = Apply.applyWord(f, t, 7L);
      check("w9-neg-stacklimit-room", st == Abi.CONTINUE && f.next == fun && f.w[0] == 7L,
          "status=" + st);
    }
    // Armed guards disable the shortcut: checking, async delivery, allocation
    // limit, skipped poll, deferred and pending async requests.
    {
      Info fun = funInfo("w9-neg-guard", 0, 4, 4);
      Pap pap = Pap.ofFunction(fun);
      Thunk t = evaluatedTo("w9-guard", pap);
      Fiber c = checkingFiber();
      int stc = Apply.applyWord(c, t, 7L);
      check("w9-neg-guard-checking",
          stc == Abi.ENTER && c.r[0] == t, "status=" + stc);
      Fiber d = fiber();
      d.deliveringAsync = true;
      int std = Apply.applyWord(d, t, 7L);
      check("w9-neg-guard-delivering",
          std == Abi.ENTER && d.r[0] == t, "status=" + std);
      Fiber a = fiber();
      a.allocLimitEnabled = true;
      int sta = Apply.applyWord(a, t, 7L);
      check("w9-neg-guard-alloclimit",
          sta == Abi.ENTER && a.r[0] == t, "status=" + sta);
      Fiber s = fiber();
      s.skipAsyncPoll = true;
      int sts = Apply.applyWord(s, t, 7L);
      check("w9-neg-guard-skippoll",
          sts == Abi.ENTER && s.r[0] == t, "status=" + sts);
      Fiber p = fiber();
      p.deferredAsync = new AsyncReq(1, new HsException("w9-deferred", "x"), "w9");
      int stp = Apply.applyWord(p, t, 7L);
      check("w9-neg-guard-deferred",
          stp == Abi.ENTER && p.r[0] == t, "status=" + stp);
      Fiber q = fiber();
      q.enqueueAsync(new AsyncReq(2, new HsException("w9-pending", "x"), "w9"));
      int stq = Apply.applyWord(q, t, 7L);
      check("w9-neg-guard-pending",
          stq == Abi.ENTER && q.r[0] == t, "status=" + stq);
    }
    // Checking fiber still clears register lanes on a saturating enter.
    {
      Info fun = funInfo("w9-neg-chkfill", 0, 1, 1);
      Pap pap = Pap.ofFunction(fun);
      Fiber f = checkingFiber();
      Object sentinel = new Object();
      f.r[4] = sentinel;
      f.w[5] = 0xBEEFL;
      int st = Apply.applyRef(f, pap, "x");
      check("w9-neg-checking-clears", st == Abi.CONTINUE
          && "x".equals(f.r[0])
          && f.next == fun
          && f.r[4] == null
          && f.w[5] == 0L, "status=" + st);
    }
  }
}
