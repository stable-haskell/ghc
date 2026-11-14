// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.util.ArrayList;
import java.util.Arrays;
import java.util.List;

/**
 * Wave 11-5 flat small-capture {@code Pap} checks (WT 11-5): all nine
 * {@code Pap.of0..ofW2R2} factories produce flat PAPs with zero lane-array
 * allocation, every apply/enter path reads through the flat/array accessors,
 * undersaturated extensions stay array-backed (existing {@code
 * pap.arrayWordsOrNull()}/{@code pap.arrayRefsOrNull()} identity, length and element assertions keep
 * holding), saturated installs land flat captures with no arraycopy, {@code
 * unsafeSharingEnv} groups stay array-backed and sealable, and {@code
 * WeakTrace} reaches flat refs while rejecting flat null refs.
 *
 * <p>Mode-aware entry point, 100% pure in-process Java in both modes: with
 * {@code -Dghcjvm.fastRuntime=true} (or {@code -Dghcjvm.allowUserFfi=true})
 * {@link #main} runs the fast-mode suite directly (stacked frames fold in one
 * call, saturating enters debit fuel); otherwise it verifies the default-mode
 * invariants (single-step drains, active register clearing, no fuel debit).
 */
public final class Wave11FlatPapCheck {
  private Wave11FlatPapCheck() {}

  private static final List<String> FAILURES = new ArrayList<>();

  private static void check(String name, boolean ok, String detail) {
    System.out.println((ok ? "ok " : "FAIL ") + name + (ok ? "" : ": " + detail));
    if (!ok) {
      FAILURES.add(name);
    }
  }

  private static final boolean FAST_RUNTIME =
      Boolean.getBoolean("ghcjvm.allowUserFfi") || Boolean.getBoolean("ghcjvm.fastRuntime");

  public static int run() {
    FAILURES.clear();
    if (!FAST_RUNTIME) {
      check("w11-fast-required", false, "fast suite without fastRuntime");
      return FAILURES.size();
    }
    runAll();
    return FAILURES.size();
  }

  public static int runDefaultMode() {
    FAILURES.clear();
    if (FAST_RUNTIME) {
      check("w11-default-required", false, "default suite with fastRuntime");
      return FAILURES.size();
    }
    runAll();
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

  private static void runAll() {
    try {
      flatShapes();
    } catch (Throwable t) {
      check("w11-shapes-ran", false, t.toString());
    }
    try {
      repNormalization();
    } catch (Throwable t) {
      check("w11-reps-ran", false, t.toString());
    }
    try {
      flatValidation();
    } catch (Throwable t) {
      check("w11-validate-ran", false, t.toString());
    }
    try {
      extensions();
    } catch (Throwable t) {
      check("w11-extend-ran", false, t.toString());
    }
    try {
      saturation();
    } catch (Throwable t) {
      check("w11-sat-ran", false, t.toString());
    }
    try {
      oversaturation();
    } catch (Throwable t) {
      check("w11-oversat-ran", false, t.toString());
    }
    try {
      stackedDrains();
    } catch (Throwable t) {
      check("w11-drains-ran", false, t.toString());
    }
    try {
      sharingEnv();
    } catch (Throwable t) {
      check("w11-share-ran", false, t.toString());
    }
    try {
      weakTrace();
    } catch (Throwable t) {
      check("w11-weak-ran", false, t.toString());
    }
  }

  // ---------------------------------------------------------- scaffolding

  private static Fiber fiber() {
    return new Fiber(Abi.DEFAULT_FUEL, Abi.DEFAULT_STACK_LIMIT, false);
  }

  private static Fiber fresh() {
    Fiber f = new Fiber(Abi.DEFAULT_FUEL, 64, false);
    f.pushInfo(Stop.frame(0, 1));
    return f;
  }

  private static Info funInfo(String name, int wordArgs, int refArgs, int formalArity) {
    return Info.blockWithFormal(new DoneCode(name), 0, Abi.FUNCTION, name,
        wordArgs, refArgs, formalArity, 0, 0);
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

  private static String papDesc(Object r0) {
    if (!(r0 instanceof Pap p)) {
      return String.valueOf(r0);
    }
    return "Pap(left=" + p.arityLeft + " words=" + Arrays.toString(p.arrayWordsOrNull())
        + " refs=" + Arrays.toString(p.arrayRefsOrNull()) + " reps=" + Arrays.toString(p.argReps()) + ")";
  }

  private static boolean saturatedOk(int st, long fuelBefore, long fuelAfter) {
    if (FAST_RUNTIME) {
      return st == Abi.CONTINUE && fuelAfter == fuelBefore - 1;
    }
    return st == Abi.CONTINUE && fuelAfter == fuelBefore;
  }

  private static Info papInfo(String name) {
    return Pap.descriptor(name);
  }

  private static byte[] reps(int... lanes) {
    byte[] out = new byte[lanes.length];
    for (int i = 0; i < lanes.length; i++) {
      out[i] = lanes[i] == 1 ? Abi.REP_REF : Abi.REP_INT;
    }
    return out;
  }

  // --------------------------------------------------------- flat shapes

  /**
   * All nine factories produce flat PAPs: zero lane arrays (the shared EMPTY
   * singletons), canonical reps by identity, and accessor reads agreeing with
   * the constructor arguments.
   */
  private static void flatShapes() {
    Info fun = funInfo("w11-shape", 2, 2, 4);
    Info pi = papInfo("w11-shape/pap");
    {
      Pap p = Pap.of0(pi, fun, 2);
      check("w11-of0", p.isFlatEnv() && p.wordCount() == 0 && p.refCount() == 0
          && p.arrayWordsOrNull() == Pap.EMPTY_WORDS && p.arrayRefsOrNull() == Pap.EMPTY_REFS
          && p.argReps() == Pap.canonicalReps(0, 0) && p.arityLeft == 2,
          papDesc(p));
    }
    {
      Pap p = Pap.ofW1(pi, fun, 11L, reps(0), 3);
      check("w11-ofW1", p.isFlatEnv() && p.wordCount() == 1 && p.refCount() == 0
          && p.wordAt(0) == 11L && p.arrayWordsOrNull() == Pap.EMPTY_WORDS && p.arrayRefsOrNull() == Pap.EMPTY_REFS
          && p.argReps() == Pap.canonicalReps(0, 1) && Arrays.equals(p.argReps(), reps(0))
          && p.arityLeft == 3,
          papDesc(p));
    }
    {
      Pap p = Pap.ofW2(pi, fun, 11L, 22L, reps(0, 0), 4);
      check("w11-ofW2", p.isFlatEnv() && p.wordCount() == 2 && p.refCount() == 0
          && p.wordAt(0) == 11L && p.wordAt(1) == 22L
          && p.arrayWordsOrNull() == Pap.EMPTY_WORDS && p.arrayRefsOrNull() == Pap.EMPTY_REFS
          && p.argReps() == Pap.canonicalReps(0, 2) && Arrays.equals(p.argReps(), reps(0, 0)),
          papDesc(p));
    }
    {
      Pap p = Pap.ofR1(pi, fun, "r0", reps(1), 2);
      check("w11-ofR1", p.isFlatEnv() && p.wordCount() == 0 && p.refCount() == 1
          && "r0".equals(p.refAt(0)) && p.arrayWordsOrNull() == Pap.EMPTY_WORDS
          && p.arrayRefsOrNull() == Pap.EMPTY_REFS && p.argReps() == Pap.canonicalReps(1, 1)
          && Arrays.equals(p.argReps(), reps(1)),
          papDesc(p));
    }
    {
      Pap p = Pap.ofR2(pi, fun, "r0", "r1", reps(1, 1), 3);
      check("w11-ofR2", p.isFlatEnv() && p.wordCount() == 0 && p.refCount() == 2
          && "r0".equals(p.refAt(0)) && "r1".equals(p.refAt(1))
          && p.arrayWordsOrNull() == Pap.EMPTY_WORDS && p.arrayRefsOrNull() == Pap.EMPTY_REFS
          && p.argReps() == Pap.canonicalReps(0b11, 2)
          && Arrays.equals(p.argReps(), reps(1, 1)),
          papDesc(p));
    }
    {
      Pap p = Pap.ofW1R1(pi, fun, 7L, "r0", reps(0, 1), 3);
      check("w11-ofW1R1", p.isFlatEnv() && p.wordCount() == 1 && p.refCount() == 1
          && p.wordAt(0) == 7L && "r0".equals(p.refAt(0))
          && p.arrayWordsOrNull() == Pap.EMPTY_WORDS && p.arrayRefsOrNull() == Pap.EMPTY_REFS
          && p.argReps() == Pap.canonicalReps(0b10, 2)
          && Arrays.equals(p.argReps(), reps(0, 1)),
          papDesc(p));
    }
    {
      Pap p = Pap.ofW1R2(pi, fun, 7L, "r0", "r1", reps(0, 1, 1), 4);
      check("w11-ofW1R2", p.isFlatEnv() && p.wordCount() == 1 && p.refCount() == 2
          && p.wordAt(0) == 7L && "r0".equals(p.refAt(0)) && "r1".equals(p.refAt(1))
          && p.arrayWordsOrNull() == Pap.EMPTY_WORDS && p.arrayRefsOrNull() == Pap.EMPTY_REFS
          && p.argReps() == Pap.canonicalReps(0b110, 3),
          papDesc(p));
    }
    {
      Pap p = Pap.ofW2R1(pi, fun, 7L, 8L, "r0", reps(0, 0, 1), 4);
      check("w11-ofW2R1", p.isFlatEnv() && p.wordCount() == 2 && p.refCount() == 1
          && p.wordAt(0) == 7L && p.wordAt(1) == 8L && "r0".equals(p.refAt(0))
          && p.arrayWordsOrNull() == Pap.EMPTY_WORDS && p.arrayRefsOrNull() == Pap.EMPTY_REFS
          && p.argReps() == Pap.canonicalReps(0b100, 3),
          papDesc(p));
    }
    {
      Pap p = Pap.ofW2R2(pi, fun, 7L, 8L, "r0", "r1", reps(0, 0, 1, 1), 5);
      check("w11-ofW2R2", p.isFlatEnv() && p.wordCount() == 2 && p.refCount() == 2
          && p.wordAt(0) == 7L && p.wordAt(1) == 8L
          && "r0".equals(p.refAt(0)) && "r1".equals(p.refAt(1))
          && p.arrayWordsOrNull() == Pap.EMPTY_WORDS && p.arrayRefsOrNull() == Pap.EMPTY_REFS
          && p.argReps() == Pap.canonicalReps(0b1100, 4),
          papDesc(p));
    }
    // ofFunction (0, 0) is flat too, observably identical to shared empties.
    {
      Info f0 = funInfo("w11-offun", 0, 0, 1);
      Pap p = Pap.ofFunction(f0);
      check("w11-offun-flat", p.isFlatEnv() && p.wordCount() == 0 && p.refCount() == 0
          && p.arrayWordsOrNull() == Pap.EMPTY_WORDS && p.arrayRefsOrNull() == Pap.EMPTY_REFS
          && p.argReps() == Pap.canonicalReps(0, 0) && p.arityLeft == 1,
          papDesc(p));
    }
    // Out-of-range accessor reads fault like array indexing does, on both
    // shapes (flat bounds via Objects.checkIndex, array-backed via the JVM).
    {
      Pap p = Pap.ofW1R1(pi, fun, 7L, "r0", reps(0, 1), 3);
      boolean wBad = false;
      try {
        p.wordAt(1);
      } catch (IndexOutOfBoundsException expected) {
        wBad = true;
      }
      boolean rBad = false;
      try {
        p.refAt(1);
      } catch (IndexOutOfBoundsException expected) {
        rBad = true;
      }
      boolean wNeg = false;
      try {
        p.wordAt(-1);
      } catch (IndexOutOfBoundsException expected) {
        wNeg = true;
      }
      Pap e = Pap.of0(papInfo("w11-shape/e"), fun, 1);
      boolean ewBad = false;
      try {
        e.wordAt(0);
      } catch (IndexOutOfBoundsException expected) {
        ewBad = true;
      }
      boolean erBad = false;
      try {
        e.refAt(0);
      } catch (IndexOutOfBoundsException expected) {
        erBad = true;
      }
      check("w11-flat-bounds", wBad && rBad && wNeg && ewBad && erBad, papDesc(p));
    }
  }

  /** Rep order follows application order; lane-only inputs stay byte-identical. */
  private static void repNormalization() {
    Info fun = funInfo("w11-reps", 2, 2, 4);
    Info pi = papInfo("w11-reps/pap");
    {
      Pap a = Pap.ofW1R1(pi, fun, 7L, "r0", reps(1, 0), 3);
      Pap b = Pap.ofR2(pi, fun, "x", "y", reps(1, 1), 3);
      check("w11-rep-order", a.argReps() == Pap.canonicalReps(0b01, 2)
          && Arrays.equals(a.argReps(), reps(1, 0))
          && b.argReps() == Pap.canonicalReps(0b11, 2), papDesc(a));
    }
    {
      // Exotic word reps classify as word lane (concatReps convention).
      Pap p = Pap.ofW1(pi, fun, 7L, new byte[] {Abi.REP_WORD}, 2);
      check("w11-rep-exotic", p.argReps() == Pap.canonicalReps(0, 1)
          && Arrays.equals(p.argReps(), reps(0)), Arrays.toString(p.argReps()));
    }
  }

  /** Factory validation matches the cloning constructor contract. */
  private static void flatValidation() {
    Info fun = funInfo("w11-val", 1, 1, 3);
    Info pi = papInfo("w11-val/pap");
    Info badKind = Info.blockWithFormal(new DoneCode("w11-bad"), 0, Abi.FUNCTION,
        "w11-bad", 0, 0, 0, 0, 0);
    int bad = 0;
    try {
      Pap.ofW1(pi, fun, 1L, null, 2);
    } catch (IllegalArgumentException expected) {
      bad++;
    }
    try {
      Pap.ofW1(pi, fun, 1L, reps(0, 0), 2);
    } catch (IllegalArgumentException expected) {
      bad++;
    }
    try {
      Pap.ofR1(pi, fun, "x", reps(1), 0);
    } catch (IllegalArgumentException expected) {
      bad++;
    }
    try {
      Pap.of0(badKind, fun, 1);
    } catch (IllegalArgumentException expected) {
      bad++;
    }
    try {
      Pap.of0(pi, Pap.descriptor("w11-nf/pap"), 1);
    } catch (IllegalArgumentException expected) {
      bad++;
    }
    check("w11-validate", bad == 5, "bad=" + bad);
  }

  // ------------------------------------------------------ undersaturation

  /**
   * Flat 0 -&gt; 1 -&gt; 2 -&gt; 3 transitions across word/ref mixes: extension
   * results stay array-backed (existing {@code .arrayWordsOrNull()}/{@code .arrayRefsOrNull()}
   * assertions keep holding) with lanes in application order.
   */
  private static void extensions() {
    // Words then ref: (0,0) -> (1,0) -> (1,1) -> Saturated.
    {
      Info fun = funInfo("w11-ext-wr", 2, 1, 3);
      Pap p0 = Pap.of0(papInfo("w11-ext-wr/pap"), fun, 3);
      Object s1 = p0.applyWord(11L);
      boolean b1 = s1 instanceof Pap p1 && !p1.isFlatEnv()
          && p1.arrayWordsOrNull().length == 1 && p1.arrayWordsOrNull()[0] == 11L && p1.arrayRefsOrNull().length == 0
          && p1.wordCount() == 1 && p1.wordAt(0) == 11L && p1.arityLeft == 2;
      check("w11-ext-1", b1, papDesc(s1));
      if (!b1) {
        return;
      }
      Object s2 = ((Pap) s1).applyRef("r");
      boolean b2 = s2 instanceof Pap p2
          && p2.arrayWordsOrNull().length == 1 && p2.arrayWordsOrNull()[0] == 11L
          && p2.arrayRefsOrNull().length == 1 && "r".equals(p2.arrayRefsOrNull()[0])
          && p2.argReps().length == 2 && p2.arityLeft == 1;
      check("w11-ext-2", b2, papDesc(s2));
      if (!b2) {
        return;
      }
      Object s3 = ((Pap) s2).applyWord(22L);
      boolean b3 = s3 instanceof Pap.Saturated sat && sat.fun() == fun
          && sat.words().length == 2 && sat.words()[0] == 11L && sat.words()[1] == 22L
          && sat.refs().length == 1 && "r".equals(sat.refs()[0]);
      check("w11-ext-3-sat", b3, String.valueOf(s3));
      if (!b3) {
        return;
      }
      Fiber f = fiber();
      int st = Pap.enter(f, (Pap.Saturated) s3);
      check("w11-ext-3-enter", (st == Abi.CONTINUE || st == Abi.YIELD)
          && f.next == fun && f.w[0] == 11L && f.w[1] == 22L && "r".equals(f.r[0]),
          "status=" + st);
    }
    // Refs then word, ending in a flat-source Saturated via ofR1.
    {
      Info fun = funInfo("w11-ext-rw", 1, 2, 3);
      Pap p0 = Pap.ofR1(papInfo("w11-ext-rw/pap"), fun, "a", reps(1), 1);
      Object s = p0.applyWord(5L);
      boolean ok = s instanceof Pap.Saturated sat && sat.fun() == fun
          && sat.words().length == 1 && sat.words()[0] == 5L
          && sat.refs().length == 1 && "a".equals(sat.refs()[0]);
      check("w11-ext-flatsat", ok, String.valueOf(s));
    }
    // Flat sources saturate through the same package: of0 and ofFunction.
    {
      Info fun = funInfo("w11-ext-fsat", 1, 0, 1);
      Pap p0 = Pap.of0(papInfo("w11-ext-fsat/pap"), fun, 1);
      Object s = p0.applyWord(5L);
      boolean ok = s instanceof Pap.Saturated sat && sat.fun() == fun
          && sat.words().length == 1 && sat.words()[0] == 5L
          && sat.refs().length == 0;
      check("w11-ext-fsat", ok, String.valueOf(s));
    }
    // Void on a flat word capture preserves the lane, array-backed.
    {
      Info fun = funInfo("w11-ext-v", 1, 0, 2);
      Pap p0 = Pap.ofW1(papInfo("w11-ext-v/pap"), fun, 9L, reps(0), 2);
      Object s = p0.applyVoid();
      boolean ok = s instanceof Pap p1 && !p1.isFlatEnv() && p1.arityLeft == 1
          && p1.arrayWordsOrNull().length == 1 && p1.arrayWordsOrNull()[0] == 9L && p1.arrayRefsOrNull().length == 0;
      check("w11-ext-void", ok, papDesc(s));
      if (!ok) {
        return;
      }
      Object s2 = ((Pap) s).applyVoid();
      boolean ok2 = s2 instanceof Pap.Saturated sat && sat.words().length == 1
          && sat.words()[0] == 9L && sat.refs().length == 0;
      check("w11-ext-void-sat", ok2, String.valueOf(s2));
    }
    // Mixed 0 -> 1 -> 2 across ofW2R1: extensions read flat fields exactly.
    {
      Info fun = funInfo("w11-ext-mix", 2, 2, 4);
      Pap p0 = Pap.ofW1R1(papInfo("w11-ext-mix/pap"), fun, 1L, "a", reps(0, 1), 4);
      Object s1 = p0.applyRef("b");
      boolean b1 = s1 instanceof Pap p1 && p1.arityLeft == 3
          && p1.wordCount() == 1 && p1.refCount() == 2
          && p1.wordAt(0) == 1L && "a".equals(p1.refAt(0)) && "b".equals(p1.refAt(1));
      check("w11-ext-mix", b1, papDesc(s1));
    }
  }

  // ---------------------------------------------------------- saturation

  /**
   * Exact saturation of flat PAPs through the public {@code Apply} paths:
   * flat captures install with zero arraycopy; lanes and {@code next} match
   * the array-backed contract in both modes (fuel-aware).
   */
  private static void saturation() {
    // Word head saturates a flat ofFunction (empty prefix installs, no copy).
    {
      Info fun = funInfo("w11-sat-w", 1, 0, 1);
      Pap pap = Pap.ofFunction(fun);
      Fiber f = fiber();
      long fuelBefore = f.fuel;
      int st = Apply.applyWord(f, pap, 10L);
      check("w11-sat-w", saturatedOk(st, fuelBefore, f.fuel) && f.next == fun
          && f.w[0] == 10L, "status=" + st);
    }
    // Ref head saturates a flat ofFunction.
    {
      Info fun = funInfo("w11-sat-r", 0, 1, 1);
      Pap pap = Pap.ofFunction(fun);
      Fiber f = fiber();
      long fuelBefore = f.fuel;
      int st = Apply.applyRef(f, pap, "a1");
      check("w11-sat-r", saturatedOk(st, fuelBefore, f.fuel) && f.next == fun
          && "a1".equals(f.r[0]), "status=" + st);
    }
    // Void saturates a flat of0 (no lanes move).
    {
      Info fun = funInfo("w11-sat-v0", 0, 0, 1);
      Pap pap = Pap.of0(papInfo("w11-sat-v0/pap"), fun, 1);
      Fiber f = fiber();
      long fuelBefore = f.fuel;
      int st = Apply.applyVoid(f, pap);
      check("w11-sat-v0", saturatedOk(st, fuelBefore, f.fuel) && f.next == fun,
          "status=" + st);
    }
    // Void saturates a (1, 1) capture through the shared enter path.
    {
      Info fun = funInfo("w11-sat-v", 1, 1, 3);
      Pap pap = Pap.ofW1R1(papInfo("w11-sat-v/pap"), fun, 3L, "z", reps(0, 1), 1);
      Fiber f = fiber();
      long fuelBefore = f.fuel;
      int st = Apply.applyVoid(f, pap);
      check("w11-sat-v", saturatedOk(st, fuelBefore, f.fuel) && f.next == fun
          && f.w[0] == 3L && "z".equals(f.r[0]), "status=" + st);
    }
    // Pair saturations over flat captures.
    {
      Info fun = funInfo("w11-sat-rr", 0, 2, 2);
      Pap pap = Pap.of0(papInfo("w11-sat-rr/pap"), fun, 2);
      Fiber f = fiber();
      long fuelBefore = f.fuel;
      int st = Apply.applyRR(f, pap, "a0", "a1");
      check("w11-sat-rr", saturatedOk(st, fuelBefore, f.fuel) && f.next == fun
          && "a0".equals(f.r[0]) && "a1".equals(f.r[1]), "status=" + st);
    }
    {
      Info fun = funInfo("w11-sat-ww", 2, 0, 2);
      Pap pap = Pap.of0(papInfo("w11-sat-ww/pap"), fun, 2);
      Fiber f = fiber();
      long fuelBefore = f.fuel;
      int st = Apply.applyWW(f, pap, 10L, 11L);
      check("w11-sat-ww", saturatedOk(st, fuelBefore, f.fuel) && f.next == fun
          && f.w[0] == 10L && f.w[1] == 11L, "status=" + st);
    }
    {
      Info fun = funInfo("w11-sat-rw", 1, 2, 3);
      Pap pap = Pap.ofR1(papInfo("w11-sat-rw/pap"), fun, "c", reps(1), 2);
      Fiber f = fiber();
      long fuelBefore = f.fuel;
      int st = Apply.applyRW(f, pap, "a0", 11L);
      check("w11-sat-rw", saturatedOk(st, fuelBefore, f.fuel) && f.next == fun
          && "c".equals(f.r[0]) && "a0".equals(f.r[1]) && f.w[0] == 11L,
          "status=" + st);
    }
    {
      Info fun = funInfo("w11-sat-wr", 2, 2, 4);
      Pap pap = Pap.ofW2(papInfo("w11-sat-wr/pap"), fun, 1L, 2L, reps(0, 0), 2);
      Fiber f = fiber();
      long fuelBefore = f.fuel;
      int st = Apply.applyWR(f, pap, 3L, "a1");
      check("w11-sat-wr", saturatedOk(st, fuelBefore, f.fuel) && f.next == fun
          && f.w[0] == 1L && f.w[1] == 2L && f.w[2] == 3L
          && "a1".equals(f.r[0]), "status=" + st);
    }
    {
      Info fun = funInfo("w11-sat-w2", 4, 0, 4);
      Pap pap = Pap.ofW2(papInfo("w11-sat-w2/pap"), fun, 1L, 2L, reps(0, 0), 2);
      Fiber f = fiber();
      long fuelBefore = f.fuel;
      int st = Apply.applyWW(f, pap, 3L, 4L);
      check("w11-sat-ww2", saturatedOk(st, fuelBefore, f.fuel) && f.next == fun
          && f.w[0] == 1L && f.w[1] == 2L && f.w[2] == 3L && f.w[3] == 4L,
          "status=" + st);
    }
  }

  /**
   * Oversaturation of a flat PAP pushes the surplus frame and enters with the
   * head argument; running the leftover frame afterwards applies the surplus.
   */
  private static void oversaturation() {
    // RR over a flat of0: the surplus frame waits, the head enters.
    {
      Info fun = funInfo("w11-ov-rr", 0, 2, 2);
      Pap pap = Pap.of0(papInfo("w11-ov-rr/pap"), fun, 1);
      Fiber f = fiber();
      long fuelBefore = f.fuel;
      int st = Apply.applyRR(f, pap, "a0", "a1");
      boolean entered = saturatedOk(st, fuelBefore, f.fuel) && f.next == fun
          && "a0".equals(f.r[0])
          && f.stackDepthWords() == 0 && f.stackDepthRefs() == 2;
      check("w11-ov-rr-enter", entered,
          "status=" + st + " depths=" + f.stackDepthWords() + "/" + f.stackDepthRefs());
      if (!entered) {
        return;
      }
      Info other = funInfo("w11-ov-rr-next", 0, 2, 2);
      f.r[0] = Pap.ofFunction(other);
      int st2 = f.topInfo().code.run(0, f);
      boolean ok = st2 == Abi.RETURN && f.r[0] instanceof Pap p
          && p.fun == other && p.arityLeft == 1
          && p.arrayRefsOrNull().length == 1 && "a1".equals(p.arrayRefsOrNull()[0])
          && f.stackDepthWords() == 0 && f.stackDepthRefs() == 0;
      check("w11-ov-rr-frame", ok, "status=" + st2 + " r0=" + papDesc(f.r[0]));
    }
    // WW over a flat arity-1 word capture.
    {
      Info fun = funInfo("w11-ov-ww", 2, 0, 2);
      Pap pap = Pap.ofW1(papInfo("w11-ov-ww/pap"), fun, 7L, reps(0), 1);
      Fiber f = fiber();
      long fuelBefore = f.fuel;
      int st = Apply.applyWW(f, pap, 10L, 11L);
      boolean entered = saturatedOk(st, fuelBefore, f.fuel) && f.next == fun
          && f.w[0] == 7L && f.w[1] == 10L
          && f.stackDepthWords() == 1 && f.stackDepthRefs() == 1;
      check("w11-ov-ww-enter", entered, "status=" + st);
      if (!entered) {
        return;
      }
      Info other = funInfo("w11-ov-ww-next", 2, 0, 2);
      f.r[0] = Pap.ofFunction(other);
      int st2 = f.topInfo().code.run(0, f);
      boolean ok = st2 == Abi.RETURN && f.r[0] instanceof Pap p
          && p.fun == other && p.arityLeft == 1
          && p.arrayWordsOrNull().length == 1 && p.arrayWordsOrNull()[0] == 11L
          && f.stackDepthWords() == 0 && f.stackDepthRefs() == 0;
      check("w11-ov-ww-frame", ok, "status=" + st2 + " r0=" + papDesc(f.r[0]));
    }
  }

  // ------------------------------------------------------- stacked drains

  /**
   * Head plus stacked frames fold into one combined PAP over a flat source:
   * one call in fast mode, step-by-step in default mode, identical contents.
   * Fold results stay array-backed, so {@code .arrayWordsOrNull()}/{@code .arrayRefsOrNull()} read
   * exactly as they did before flattening.
   */
  private static void stackedDrains() {
    // k = 1: head ref over one ref frame on a flat ofFunction source.
    {
      Info fun = funInfo("w11-dr-k1", 0, 4, 4);
      Pap pap = Pap.ofFunction(fun);
      Fiber f = fiber();
      pushRefFrame(f, "y");
      if (FAST_RUNTIME) {
        int st = Apply.applyRef(f, pap, "x");
        boolean ok = st == Abi.RETURN && f.r[0] instanceof Pap p
            && p.arityLeft == 2 && p.arrayRefsOrNull().length == 2
            && "x".equals(p.arrayRefsOrNull()[0]) && "y".equals(p.arrayRefsOrNull()[1])
            && p.arrayWordsOrNull().length == 0
            && f.stackDepthWords() == 0 && f.stackDepthRefs() == 0;
        check("w11-dr-k1", ok, "status=" + st + " r0=" + papDesc(f.r[0]));
      } else {
        int st = Apply.applyRef(f, pap, "x");
        boolean single = st == Abi.RETURN && f.r[0] instanceof Pap p
            && p.arityLeft == 3 && p.arrayRefsOrNull().length == 1 && f.stackDepthRefs() == 2;
        check("w11-dr-k1-single", single, "status=" + st + " r0=" + papDesc(f.r[0]));
        if (!single) {
          return;
        }
        Pap fin = stepAllFrames(f);
        boolean ok = fin.arityLeft == 2 && fin.arrayRefsOrNull().length == 2
            && "x".equals(fin.arrayRefsOrNull()[0]) && "y".equals(fin.arrayRefsOrNull()[1])
            && fin.arrayWordsOrNull().length == 0;
        check("w11-dr-k1", ok, papDesc(fin));
      }
    }
    // k = 2: head word over word-over-ref frames on a flat (1, 1) capture.
    {
      Info fun = funInfo("w11-dr-k2", 3, 2, 6);
      Pap pap = Pap.ofW1R1(papInfo("w11-dr-k2/pap"), fun, 1L, "a", reps(0, 1), 6);
      Fiber f = fiber();
      pushRefFrame(f, "z");
      pushWordFrame(f, 2L);
      if (FAST_RUNTIME) {
        int st = Apply.applyWord(f, pap, 9L);
        boolean ok = st == Abi.RETURN && f.r[0] instanceof Pap p
            && p.arityLeft == 3
            && p.arrayWordsOrNull().length == 3 && p.arrayWordsOrNull()[0] == 1L && p.arrayWordsOrNull()[1] == 9L && p.arrayWordsOrNull()[2] == 2L
            && p.arrayRefsOrNull().length == 2 && "a".equals(p.arrayRefsOrNull()[0]) && "z".equals(p.arrayRefsOrNull()[1])
            && p.argReps().length == 5
            && f.stackDepthWords() == 0 && f.stackDepthRefs() == 0;
        check("w11-dr-k2", ok, "status=" + st + " r0=" + papDesc(f.r[0]));
      } else {
        int st = Apply.applyWord(f, pap, 9L);
        boolean single = st == Abi.RETURN && f.r[0] instanceof Pap p
            && p.arityLeft == 5 && p.arrayWordsOrNull().length == 2 && p.arrayRefsOrNull().length == 1;
        check("w11-dr-k2-single", single, "status=" + st + " r0=" + papDesc(f.r[0]));
        if (!single) {
          return;
        }
        Pap fin = stepAllFrames(f);
        boolean ok = fin.arityLeft == 3
            && fin.arrayWordsOrNull().length == 3 && fin.arrayWordsOrNull()[0] == 1L && fin.arrayWordsOrNull()[1] == 9L
            && fin.arrayWordsOrNull()[2] == 2L
            && fin.arrayRefsOrNull().length == 2 && "a".equals(fin.arrayRefsOrNull()[0]) && "z".equals(fin.arrayRefsOrNull()[1]);
        check("w11-dr-k2", ok, papDesc(fin));
      }
    }
  }

  /** Run stacked frames one at a time (default-mode path) to the combined PAP. */
  private static Pap stepAllFrames(Fiber f) {
    while (f.stackDepthWords() != 0 || f.stackDepthRefs() != 0) {
      int st = f.topInfo().code.run(0, f);
      if (st != Abi.RETURN || !(f.r[0] instanceof Pap)) {
        throw new AssertionError("frame step status=" + st + " r0=" + papDesc(f.r[0]));
      }
    }
    return (Pap) f.r[0];
  }

  // ------------------------------------------------------- sharing env

  /**
   * Recursive {@code unsafeSharingEnv} groups stay 100% array-backed: the
   * constructor shares the array references, post-construction fills are
   * visible, {@code seal()} publishes, and saturation reads them exactly.
   */
  private static void sharingEnv() {
    Info fun = funInfo("w11-share", 2, 1, 3);
    Info pi = papInfo("w11-share/pap");
    long[] words = new long[1];
    Object[] refs = new Object[1];
    Pap p = Pap.unsafeSharingEnv(pi, fun, words, refs, reps(0, 1), 2);
    boolean shared = p.arrayWordsOrNull() == words && p.arrayRefsOrNull() == refs && !p.isFlatEnv()
        && p.wordCount() == 1 && p.refCount() == 1;
    check("w11-share-alias", shared, papDesc(p));
    words[0] = 7L;
    refs[0] = "s";
    Pap.seal();
    boolean filled = p.wordCount() == 1 && p.wordAt(0) == 7L
        && "s".equals(p.refAt(0));
    check("w11-share-fill", filled, papDesc(p));
    if (!filled) {
      return;
    }
    Fiber f = fiber();
    int st = Apply.applyWord(f, p, 9L);
    boolean folded = st == Abi.RETURN && f.r[0] instanceof Pap q && q.arityLeft == 1
        && q.arrayWordsOrNull().length == 2 && q.arrayWordsOrNull()[0] == 7L && q.arrayWordsOrNull()[1] == 9L
        && q.arrayRefsOrNull().length == 1 && "s".equals(q.arrayRefsOrNull()[0]);
    check("w11-share-extend", folded, "status=" + st + " r0=" + papDesc(f.r[0]));
    if (!folded) {
      return;
    }
    Fiber g = fiber();
    long fuelBefore = g.fuel;
    int st2 = Apply.applyVoid(g, f.r[0]);
    check("w11-share-enter", saturatedOk(st2, fuelBefore, g.fuel) && g.next == fun
        && g.w[0] == 7L && g.w[1] == 9L && "s".equals(g.r[0]), "status=" + st2);
  }

  // ---------------------------------------------------------- WeakTrace

  private static final Info BOX_INFO =
      Info.constructor("Wave11FlatPapCheck.Box", 1, new byte[] {Abi.REP_REF});

  private static Con box(Object payload) {
    return new Con.R1(BOX_INFO, payload);
  }

  private static Pap act() {
    return Pap.ofFunction(Info.blockWithFormal(new DoneCode("w11-act"), 0, Abi.FUNCTION,
        "w11-act", 0, 0, 1, 0, 0));
  }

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
   * Flat PAPs trace through {@code refAt}: a flat-held key keeps its weak
   * alive, and a flat null capture aborts the pass like the array-backed one.
   */
  private static void weakTrace() throws Exception {
    // Live: flat ofR2 roots both refs.
    {
      Weak.resetForTest();
      Fiber mut = fresh();
      MVar gate = new MVar();
      Fiber parked = parkOn(gate);
      Object k1 = box("k1");
      Object k2 = box("k2");
      Info fun = funInfo("w11-weak-live", 0, 2, 2);
      Pap pap = Pap.ofR2(papInfo("w11-weak-live/pap"), fun, k1, k2, reps(1, 1), 2);
      if (!pap.isFlatEnv()) {
        check("w11-weak-live-flat", false, "expected flat: " + papDesc(pap));
        return;
      }
      Weak.mk(mut, k1, box("v1"), act());
      Weak.mk(mut, k2, box("v2"), act());
      RootSnapshot snap =
          new RootSnapshot.Builder().addFiber(parked).statics(List.of(pap)).build();
      WeakTrace.PassResult res = WeakTrace.runPass(parked, snap);
      check("w11-weak-live", !res.aborted && res.deaths == 0,
          "aborted=" + res.aborted + " deaths=" + res.deaths);
    }
    // Flat: of0 traces cleanly with zero captured refs.
    {
      Weak.resetForTest();
      Fiber parked = parkOn(new MVar());
      Info fun = funInfo("w11-weak-flat", 0, 0, 1);
      Pap pap = Pap.of0(papInfo("w11-weak-flat/pap"), fun, 1);
      if (!pap.isFlatEnv()) {
        check("w11-weak-flat-shape", false, "expected flat: " + papDesc(pap));
        return;
      }
      RootSnapshot snap =
          new RootSnapshot.Builder().addFiber(parked).statics(List.of(pap)).build();
      WeakTrace.PassResult res = WeakTrace.runPass(parked, snap);
      check("w11-weak-flat", !res.aborted && res.deaths == 0,
          "aborted=" + res.aborted + " deaths=" + res.deaths);
    }
    // Null: flat ofR1 with a null capture aborts the pass.
    {
      Weak.resetForTest();
      Fiber parked = parkOn(new MVar());
      Info fun = funInfo("w11-weak-null", 0, 1, 1);
      Pap bad = Pap.ofR1(papInfo("w11-weak-null/pap"), fun, null, reps(1), 1);
      RootSnapshot snap =
          new RootSnapshot.Builder().addFiber(parked).statics(List.of(bad)).build();
      WeakTrace.PassResult res = WeakTrace.runPass(parked, snap);
      check("w11-weak-null", res.aborted && res.deaths == 0,
          "aborted=" + res.aborted + " deaths=" + res.deaths);
    }
  }
}
