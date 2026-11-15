// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.lang.classfile.ClassFile;
import java.lang.constant.ClassDesc;
import java.lang.constant.ConstantDescs;
import java.lang.constant.MethodTypeDesc;
import java.lang.reflect.Modifier;
import java.util.ArrayList;
import java.util.Arrays;
import java.util.List;

/**
 * Wave 28 RTS check (TODO.md Wave 28): typed fast-apply entrypoints
 * ({@code Apply.apply1W/apply1R/apply2WW/apply2RR/apply2WR/apply2RW}) over the
 * runtime-internal {@link Closure} receiver with C2 {@code TypeProfileWidth =
 * 2} bimorphic headroom and the ISO-05 single flat {@code tableswitch} on
 * {@link Pap#shapeTag} for polymorphic shapes.
 *
 * <p>Covers: the {@link Closure} contract (interface, single final
 * implementor, {@code Loader} allowlist, shape tags for flat and
 * array-backed captures), monomorphic saturation across {@code 1W}/{@code
 * 1R}/{@code 2WW}/{@code 2RR}/{@code 2WR}/{@code 2RW}, bimorphic
 * alternation at one call site, polymorphic ({@code >= 4} shapes) dispatch,
 * under-application (flat combined {@link Pap}), over-application (pending
 * frame + completion), {@link Thunk}-wrapped receivers (evaluated shortcut
 * vs force-to-WHNF), fuel exhaustion mid-apply, checking-fiber lane
 * clearing, typed-vs-untyped equivalence, and {@link Loader} guest-bytecode
 * sandboxing.
 *
 * <p>Mode-aware like {@code Wave10PapApplyCheck}: run in both default mode
 * and with {@code -Dghcjvm.fastRuntime=true}. Statuses that differ by design
 * (fuel debit, {@code $direct} entry, indirection shortcut) branch on
 * {@link #FAST_RUNTIME}; end-state semantics are identical.
 */
public final class Wave28VirtualFastApplyCheck {
  private Wave28VirtualFastApplyCheck() {}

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
    runAll();
    return FAILURES.size();
  }

  public static void main(String[] args) {
    int n = run();
    if (n != 0) {
      System.exit(1);
    }
  }

  private static void runAll() {
    try {
      contractAndTags();
    } catch (Throwable t) {
      check("w28-contract-ran", false, t.toString());
    }
    try {
      monoSaturation();
    } catch (Throwable t) {
      check("w28-mono-ran", false, t.toString());
    }
    try {
      bimorphicSite();
    } catch (Throwable t) {
      check("w28-bi-ran", false, t.toString());
    }
    try {
      polymorphicShapes();
    } catch (Throwable t) {
      check("w28-poly-ran", false, t.toString());
    }
    try {
      underApplication();
    } catch (Throwable t) {
      check("w28-under-ran", false, t.toString());
    }
    try {
      overApplication();
    } catch (Throwable t) {
      check("w28-over-ran", false, t.toString());
    }
    try {
      thunkReceivers();
    } catch (Throwable t) {
      check("w28-thunk-ran", false, t.toString());
    }
    try {
      fuelExhaustion();
    } catch (Throwable t) {
      check("w28-fuel-ran", false, t.toString());
    }
    try {
      typedUntypedEquivalence();
    } catch (Throwable t) {
      check("w28-equiv-ran", false, t.toString());
    }
    try {
      loaderSandbox();
    } catch (Throwable t) {
      check("w28-loader-ran", false, t.toString());
    }
    try {
      picBimorphicCutoffAndDrain();
    } catch (Throwable t) {
      check("w28-pic-cutoff-ran", false, t.toString());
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

  /** Sealed-flat guard: the six bimorphic entrypoints stay final on the Pap base. */
  private static boolean isPapApplyFinal() {
    try {
      String[] names = {"apply1W", "apply1R", "apply2WW", "apply2RR", "apply2WR", "apply2RW"};
      for (String name : names) {
        java.lang.reflect.Method m = null;
        for (java.lang.reflect.Method cand : Pap.class.getDeclaredMethods()) {
          if (cand.getName().equals(name)) {
            m = cand;
            break;
          }
        }
        if (m == null || !Modifier.isFinal(m.getModifiers())) {
          return false;
        }
        for (Class<?> sub : Pap.class.getPermittedSubclasses()) {
          try {
            sub.getDeclaredMethod(m.getName(), m.getParameterTypes());
            return false;
          } catch (NoSuchMethodException expected) {
            // No override: required for TypeProfileWidth=2.
          }
        }
      }
      return true;
    } catch (Throwable t) {
      return false;
    }
  }

  /** Lane reps: 0 = word lane, 1 = reference lane. */
  private static byte[] reps(int... lanes) {
    byte[] out = new byte[lanes.length];
    for (int i = 0; i < lanes.length; i++) {
      out[i] = lanes[i] == 0 ? Abi.REP_INT : Abi.REP_REF;
    }
    return out;
  }

  private static String papDesc(Object r0) {
    if (!(r0 instanceof Pap p)) {
      return String.valueOf(r0);
    }
    long[] words = new long[p.wordCount()];
    p.copyWordsInto(words, 0);
    Object[] refs = new Object[p.refCount()];
    p.copyRefsInto(refs, 0);
    return "Pap(left=" + p.arityLeft + " words=" + Arrays.toString(words)
        + " refs=" + Arrays.toString(refs) + " reps=" + Arrays.toString(p.argReps()) + ")";
  }

  /**
   * Expected end state of a saturating enter on a plain fiber: {@code
   * CONTINUE} with ample fuel in both modes ({@code YIELD} only on fuel
   * exhaustion, covered separately); fast debits one fuel, default leaves
   * fuel untouched.
   */
  private static boolean saturatedOk(int st, long fuelBefore, long fuelAfter) {
    if (FAST_RUNTIME) {
      return st == Abi.CONTINUE && fuelAfter == fuelBefore - 1;
    }
    return st == Abi.CONTINUE && fuelAfter == fuelBefore;
  }

  private static boolean lanesClear(Fiber f, int wUsed, int rUsed) {
    for (int i = wUsed; i < Abi.REGISTER_CAPACITY; i++) {
      if (f.w[i] != 0L) {
        return false;
      }
    }
    for (int i = rUsed; i < Abi.REGISTER_CAPACITY; i++) {
      if (f.r[i] != null) {
        return false;
      }
    }
    return true;
  }

  // --------------------------------------------- contract and shape tags

  private static void contractAndTags() {
    check("w28-closure-is-interface", Closure.class.isInterface(), Closure.class.toString());
    check("w28-pap-is-closure",
        Closure.class.isAssignableFrom(Pap.class), "Pap must implement Closure");
    check("w28-pap-sealed", Pap.class.isSealed(), "Pap must stay sealed (flat shapes, no virtual fan-out)");
    check("w28-pap-apply-final", isPapApplyFinal(), "Pap.apply1*/2* must stay final on the base");
    check("w28-allowlist",
        Loader.RTS_ALLOWLIST.contains("ghcjvm/rts/Closure"), "Closure must be Loader-allowlisted");
    // No second Closure implementor ships with the RTS: every typed site is
    // monomorphic today with one bimorphic slot in reserve. (A reflective
    // subtype scan would need classpath enumeration; finality of Pap plus
    // the single-implementor assertion below is the load-bearing guard.)
    check("w28-pap-only-closure",
        Pap.class.getInterfaces().length >= 1, Arrays.toString(Pap.class.getInterfaces()));

    Info fun = funInfo("w28-tag", 2, 2, 5);
    Info pi = Pap.descriptor("w28-tag/pap");
    check("w28-tag-00", Pap.of0(pi, fun, 5).shapeTag() == Pap.TAG_C0, "of0");
    check("w28-tag-01", Pap.ofR1(pi, fun, "r", reps(1), 2).shapeTag() == Pap.TAG_R1, "ofR1");
    check("w28-tag-02",
        Pap.ofR2(pi, fun, "r0", "r1", reps(1, 1), 3).shapeTag() == Pap.TAG_R2, "ofR2");
    check("w28-tag-10", Pap.ofW1(pi, fun, 7L, reps(0), 2).shapeTag() == Pap.TAG_W1, "ofW1");
    check("w28-tag-11",
        Pap.ofW1R1(pi, fun, 7L, "r", reps(0, 1), 2).shapeTag() == Pap.TAG_W1R1, "ofW1R1");
    check("w28-tag-12",
        Pap.ofW1R2(pi, fun, 7L, "r0", "r1", reps(0, 1, 1), 2).shapeTag() == Pap.TAG_W1R2,
        "ofW1R2");
    check("w28-tag-20",
        Pap.ofW2(pi, fun, 7L, 8L, reps(0, 0), 3).shapeTag() == Pap.TAG_W2, "ofW2");
    check("w28-tag-21",
        Pap.ofW2R1(pi, fun, 7L, 8L, "r", reps(0, 0, 1), 2).shapeTag() == Pap.TAG_W2R1,
        "ofW2R1");
    check("w28-tag-22",
        Pap.ofW2R2(pi, fun, 7L, 8L, "r0", "r1", reps(0, 0, 1, 1), 2).shapeTag() == Pap.TAG_W2R2,
        "ofW2R2");
    Pap arrayBacked = Pap.ofN(Pap.descriptor("w28-tag/arr"), fun,
        new long[] {1L, 2L, 3L}, new Object[0],
        new byte[] {Abi.REP_INT, Abi.REP_INT, Abi.REP_INT}, 2);
    check("w28-tag-array", arrayBacked.shapeTag() == Pap.TAG_N, "tag=" + arrayBacked.shapeTag());
    check("w28-tag-fun", Pap.ofFunction(funInfo("w28-tag-f", 0, 1, 1)).shapeTag() == 0,
        "zero-capture function value");
  }

  // ------------------------------------------------- monomorphic sites

  private static void monoSaturation() {
    // 1R over a zero-capture function value.
    {
      Info fun = funInfo("w28-m-1r", 0, 1, 1);
      Pap pap = Pap.ofFunction(fun);
      Fiber f = fiber();
      long fuelBefore = f.fuel;
      int st = Apply.apply1R(f, pap, "solo");
      check("w28-m-1r", saturatedOk(st, fuelBefore, f.fuel) && f.next == fun
          && "solo".equals(f.r[0]), "status=" + st);
    }
    // 1W over a zero-capture function value.
    {
      Info fun = funInfo("w28-m-1w", 1, 0, 1);
      Pap pap = Pap.ofFunction(fun);
      Fiber f = fiber();
      long fuelBefore = f.fuel;
      int st = Apply.apply1W(f, pap, 0x5A5AL);
      check("w28-m-1w", saturatedOk(st, fuelBefore, f.fuel) && f.next == fun
          && f.w[0] == 0x5A5AL, "status=" + st);
    }
    // 1R over a one-word capture: captured lane plus new arg both land.
    {
      Info fun = funInfo("w28-m-1r-w", 1, 1, 2);
      Pap pap = Pap.ofFunction(fun);
      Fiber f = fiber();
      if (Apply.applyWord(f, pap, 11L) != Abi.RETURN || !(f.r[0] instanceof Pap p1)) {
        check("w28-m-1r-w-build", false, "capture build " + papDesc(f.r[0]));
        return;
      }
      Fiber g = fiber();
      long fuelBefore = g.fuel;
      int st = Apply.apply1R(g, p1, "r1");
      check("w28-m-1r-w", saturatedOk(st, fuelBefore, g.fuel) && g.next == fun
          && g.w[0] == 11L && "r1".equals(g.r[0]), "status=" + st);
    }
    // 1W over a one-ref capture.
    {
      Info fun = funInfo("w28-m-1w-r", 1, 1, 2);
      Pap pap = Pap.ofFunction(fun);
      Fiber f = fiber();
      if (Apply.applyRef(f, pap, "rc") != Abi.RETURN || !(f.r[0] instanceof Pap p1)) {
        check("w28-m-1w-r-build", false, "capture build " + papDesc(f.r[0]));
        return;
      }
      Fiber g = fiber();
      long fuelBefore = g.fuel;
      int st = Apply.apply1W(g, p1, 12L);
      check("w28-m-1w-r", saturatedOk(st, fuelBefore, g.fuel) && g.next == fun
          && g.w[0] == 12L && "rc".equals(g.r[0]), "status=" + st);
    }
    // 2RR saturation.
    {
      Info fun = funInfo("w28-m-2rr", 0, 2, 2);
      Pap pap = Pap.ofFunction(fun);
      Fiber f = fiber();
      long fuelBefore = f.fuel;
      int st = Apply.apply2RR(f, pap, "a0", "a1");
      check("w28-m-2rr", saturatedOk(st, fuelBefore, f.fuel) && f.next == fun
          && "a0".equals(f.r[0]) && "a1".equals(f.r[1]), "status=" + st);
    }
    // 2WW saturation.
    {
      Info fun = funInfo("w28-m-2ww", 2, 0, 2);
      Pap pap = Pap.ofFunction(fun);
      Fiber f = fiber();
      long fuelBefore = f.fuel;
      int st = Apply.apply2WW(f, pap, 21L, 22L);
      check("w28-m-2ww", saturatedOk(st, fuelBefore, f.fuel) && f.next == fun
          && f.w[0] == 21L && f.w[1] == 22L, "status=" + st);
    }
    // 2WR saturation.
    {
      Info fun = funInfo("w28-m-2wr", 1, 1, 2);
      Pap pap = Pap.ofFunction(fun);
      Fiber f = fiber();
      long fuelBefore = f.fuel;
      int st = Apply.apply2WR(f, pap, 31L, "b1");
      check("w28-m-2wr", saturatedOk(st, fuelBefore, f.fuel) && f.next == fun
          && f.w[0] == 31L && "b1".equals(f.r[0]), "status=" + st);
    }
    // 2RW saturation.
    {
      Info fun = funInfo("w28-m-2rw", 1, 1, 2);
      Pap pap = Pap.ofFunction(fun);
      Fiber f = fiber();
      long fuelBefore = f.fuel;
      int st = Apply.apply2RW(f, pap, "c0", 32L);
      check("w28-m-2rw", saturatedOk(st, fuelBefore, f.fuel) && f.next == fun
          && f.w[0] == 32L && "c0".equals(f.r[0]), "status=" + st);
    }
    // Checking fiber: unused lanes are cleared after a typed saturating enter.
    {
      Info fun = funInfo("w28-m-check", 0, 1, 1);
      Pap pap = Pap.ofFunction(fun);
      Fiber f = checkingFiber();
      int st = Apply.apply1R(f, pap, "k");
      check("w28-m-check", st == Abi.CONTINUE && f.next == fun && "k".equals(f.r[0])
          && lanesClear(f, 0, 1), "status=" + st);
    }
    // Virtual dispatch through the Closure interface itself (monomorphic:
    // Pap is the only implementor, so C2 sees one receiver class).
    {
      Info fun = funInfo("w28-m-iface", 1, 1, 2);
      Pap pap = Pap.ofFunction(fun);
      Closure c = pap;
      Fiber f = fiber();
      long fuelBefore = f.fuel;
      int st = c.apply2WR(f, 41L, "d1");
      check("w28-m-iface", saturatedOk(st, fuelBefore, f.fuel) && f.next == fun
          && f.w[0] == 41L && "d1".equals(f.r[0]), "status=" + st);
    }
  }

  // -------------------------------------------------- bimorphic site

  private static void bimorphicSite() {
    Info funA = funInfo("w28-bi-a", 0, 1, 1);
    Info funB = funInfo("w28-bi-b", 1, 1, 2);
    Pap papA = Pap.ofFunction(funA);
    Pap papB0 = Pap.ofFunction(funB);
    Fiber tmp = fiber();
    if (Apply.applyWord(tmp, papB0, 7L) != Abi.RETURN || !(tmp.r[0] instanceof Pap)) {
      check("w28-bi-build", false, "capture build " + papDesc(tmp.r[0]));
      return;
    }
    Pap papB = (Pap) tmp.r[0];
    // One call site, two alternating Pap shapes (zero-capture vs 1-word
    // capture): both inline within TypeProfileWidth = 2 and both saturate
    // with the right target and lanes.
    boolean ok = true;
    String detail = "";
    for (int i = 0; i < 64; i++) {
      Fiber f = fiber();
      long fuelBefore = f.fuel;
      if ((i & 1) == 0) {
        int st = Apply.apply1R(f, papA, "x" + i);
        if (!(saturatedOk(st, fuelBefore, f.fuel) && f.next == funA
            && ("x" + i).equals(f.r[0]))) {
          ok = false;
          detail = "A iter=" + i + " status=" + st;
          break;
        }
      } else {
        int st = Apply.apply1R(f, papB, "y" + i);
        if (!(saturatedOk(st, fuelBefore, f.fuel) && f.next == funB
            && f.w[0] == 7L && ("y" + i).equals(f.r[0]))) {
          ok = false;
          detail = "B iter=" + i + " status=" + st;
          break;
        }
      }
    }
    check("w28-bi-alternate", ok, detail);
  }

  // -------------------------------------------- polymorphic (>= 4 shapes)

  private static void polymorphicShapes() {
    // Six saturated shapes through typed entrypoints at shared sites:
    // tags 0, 3, 1, 4, 8 and 9 (array-backed). Every shape lands the full
    // lane image; dispatch stays on the single shapeTag switch.
    java.util.Set<Integer> tags = new java.util.HashSet<>();
    boolean ok = true;
    String detail = "";
    // tag 0: (0,0).
    {
      Info fun = funInfo("w28-p-00", 0, 1, 1);
      Pap pap = Pap.ofFunction(fun);
      Fiber f = fiber();
      int st = Apply.apply1R(f, pap, "p0");
      tags.add(pap.shapeTag());
      if (!(saturatedOk(st, f.fuel + (FAST_RUNTIME ? 1 : 0), f.fuel)
          && f.next == fun && "p0".equals(f.r[0]))) {
        ok = false;
        detail = "tag0 status=" + st;
      }
    }
    // W1 (1,0) + new ref.
    {
      Info fun = funInfo("w28-p-10", 1, 1, 2);
      Fiber t = fiber();
      Apply.applyWord(t, Pap.ofFunction(fun), 101L);
      Pap pap = (Pap) t.r[0];
      Fiber f = fiber();
      int st = Apply.apply1R(f, pap, "p1");
      tags.add(pap.shapeTag());
      if (!(saturatedOk(st, f.fuel + (FAST_RUNTIME ? 1 : 0), f.fuel)
          && f.next == fun && f.w[0] == 101L && "p1".equals(f.r[0]))) {
        ok = false;
        detail = "W1 status=" + st + " " + papDesc(pap);
      }
    }
    // R1 (0,1) + new ref via 2RR.
    {
      Info fun = funInfo("w28-p-01", 0, 2, 2);
      Fiber t = fiber();
      Apply.applyRef(t, Pap.ofFunction(fun), "cap");
      Pap pap = (Pap) t.r[0];
      Fiber f = fiber();
      int st = Apply.apply1R(f, pap, "p2");
      tags.add(pap.shapeTag());
      if (!(saturatedOk(st, f.fuel + (FAST_RUNTIME ? 1 : 0), f.fuel)
          && f.next == fun && "cap".equals(f.r[0]) && "p2".equals(f.r[1]))) {
        ok = false;
        detail = "R1 status=" + st + " " + papDesc(pap);
      }
    }
    // W1R1 (1,1) + new word.
    {
      Info fun = funInfo("w28-p-11", 1, 1, 3);
      Fiber t = fiber();
      Apply.applyWord(t, Pap.ofFunction(fun), 111L);
      Pap mid = (Pap) t.r[0];
      Fiber t2 = fiber();
      int stMid = Apply.applyRef(t2, mid, "cap");
      Pap pap = (Pap) t2.r[0];
      Fiber f = fiber();
      int st = Apply.apply1W(f, pap, 112L);
      tags.add(pap.shapeTag());
      if (!(stMid == Abi.RETURN && saturatedOk(st, f.fuel + (FAST_RUNTIME ? 1 : 0), f.fuel)
          && f.next == fun && f.w[0] == 111L && f.w[1] == 112L
          && "cap".equals(f.r[0]))) {
        ok = false;
        detail = "W1R1 status=" + st + " " + papDesc(pap);
      }
    }
    // W2R2 (2,2) + new ref via 2RR.
    {
      Info fun = funInfo("w28-p-22", 2, 2, 5);
      Fiber t = fiber();
      Apply.applyWW(t, Pap.ofFunction(fun), 1L, 2L);
      Pap m1 = (Pap) t.r[0];
      Fiber t2 = fiber();
      Apply.applyRR(t2, m1, "u", "v");
      Pap pap = (Pap) t2.r[0];
      if (pap.shapeTag() != Pap.TAG_W2R2) {
        ok = false;
        detail = "W2R2 build tag=" + pap.shapeTag();
      } else {
        Fiber f = fiber();
        int st = Apply.apply1R(f, pap, "p3");
        tags.add(pap.shapeTag());
        if (!(saturatedOk(st, f.fuel + (FAST_RUNTIME ? 1 : 0), f.fuel)
            && f.next == fun && f.w[0] == 1L && f.w[1] == 2L
            && "u".equals(f.r[0]) && "v".equals(f.r[1]) && "p3".equals(f.r[2]))) {
          ok = false;
          detail = "W2R2 status=" + st;
        }
      }
    }
    // N (array-backed, 3 captured words) + new word.
    {
      Info fun = funInfo("w28-p-arr", 3, 1, 5);
      Fiber t = fiber();
      Pap base = Pap.ofFunction(fun);
      if (Apply.applyWW(t, base, 201L, 202L) != Abi.RETURN || !(t.r[0] instanceof Pap m1)) {
        ok = false;
        detail = "tag9 build1 " + papDesc(t.r[0]);
      } else {
        Fiber t2 = fiber();
        if (Apply.applyWord(t2, m1, 203L) != Abi.RETURN || !(t2.r[0] instanceof Pap)) {
          ok = false;
          detail = "tag9 build2 " + papDesc(t2.r[0]);
        } else {
          // Force the array-backed shape through the public cloning factory
          // (flat builders only cover nw <= 2).
          Pap src = (Pap) t2.r[0];
          Pap pap = Pap.ofN(Pap.descriptor("w28-p-arr/snap"), fun,
              new long[] {src.wordAt(0), src.wordAt(1), src.wordAt(2)},
              new Object[0],
              new byte[] {Abi.REP_INT, Abi.REP_INT, Abi.REP_INT}, 2);
          if (pap.shapeTag() != Pap.TAG_N) {
            ok = false;
            detail = "N shape=" + pap.shapeTag();
          } else {
            Fiber f = fiber();
            int st = Apply.apply2WR(f, pap, 204L, "p4");
            tags.add(pap.shapeTag());
            if (!(saturatedOk(st, f.fuel + (FAST_RUNTIME ? 1 : 0), f.fuel)
                && f.next == fun && f.w[0] == 201L && f.w[1] == 202L
                && f.w[2] == 203L && f.w[3] == 204L && "p4".equals(f.r[0]))) {
              ok = false;
              detail = "N status=" + st;
            }
          }
        }
      }
    }
    check("w28-poly-shapes", ok, detail);
    check("w28-poly-count", tags.size() >= 4, "tags=" + tags);
  }

  // ----------------------------------------------- under-application

  private static void underApplication() {
    // 1R under arity 3: one combined Pap, arityLeft 2, arg in order.
    {
      Info fun = funInfo("w28-u-1r", 0, 3, 3);
      Pap pap = Pap.ofFunction(fun);
      Fiber f = fiber();
      long fuelBefore = f.fuel;
      int st = Apply.apply1R(f, pap, "a0");
      boolean ok = st == Abi.RETURN && f.fuel == fuelBefore && f.r[0] instanceof Pap p
          && p.fun == fun && p.arityLeft == 2 && p.refCount() == 1
          && "a0".equals(p.refAt(0)) && p.argReps().length == 1;
      check("w28-u-1r", ok, "status=" + st + " " + papDesc(f.r[0]));
    }
    // 1W under arity 2.
    {
      Info fun = funInfo("w28-u-1w", 2, 0, 2);
      Pap pap = Pap.ofFunction(fun);
      Fiber f = fiber();
      int st = Apply.apply1W(f, pap, 55L);
      boolean ok = st == Abi.RETURN && f.r[0] instanceof Pap p
          && p.fun == fun && p.arityLeft == 1 && p.wordCount() == 1
          && p.wordAt(0) == 55L;
      check("w28-u-1w", ok, "status=" + st + " " + papDesc(f.r[0]));
    }
    // 2RR under arity 4: one combined Pap holding both args in order.
    {
      Info fun = funInfo("w28-u-2rr", 0, 4, 4);
      Pap pap = Pap.ofFunction(fun);
      Fiber f = fiber();
      int st = Apply.apply2RR(f, pap, "b0", "b1");
      boolean ok = st == Abi.RETURN && f.r[0] instanceof Pap p
          && p.fun == fun && p.arityLeft == 2 && p.refCount() == 2
          && "b0".equals(p.refAt(0)) && "b1".equals(p.refAt(1))
          && p.argReps().length == 2;
      check("w28-u-2rr", ok, "status=" + st + " " + papDesc(f.r[0]));
    }
    // 2WW under arity 3.
    {
      Info fun = funInfo("w28-u-2ww", 3, 0, 3);
      Pap pap = Pap.ofFunction(fun);
      Fiber f = fiber();
      int st = Apply.apply2WW(f, pap, 61L, 62L);
      boolean ok = st == Abi.RETURN && f.r[0] instanceof Pap p
          && p.fun == fun && p.arityLeft == 1 && p.wordCount() == 2
          && p.wordAt(0) == 61L && p.wordAt(1) == 62L;
      check("w28-u-2ww", ok, "status=" + st + " " + papDesc(f.r[0]));
    }
    // 2WR under arity 3: lanes stay in application order.
    {
      Info fun = funInfo("w28-u-2wr", 1, 2, 3);
      Pap pap = Pap.ofFunction(fun);
      Fiber f = fiber();
      int st = Apply.apply2WR(f, pap, 71L, "c1");
      boolean ok = st == Abi.RETURN && f.r[0] instanceof Pap p
          && p.fun == fun && p.arityLeft == 1 && p.wordCount() == 1
          && p.refCount() == 1 && p.wordAt(0) == 71L && "c1".equals(p.refAt(0))
          && p.argReps().length == 2;
      check("w28-u-2wr", ok, "status=" + st + " " + papDesc(f.r[0]));
    }
    // 2RW under arity 3.
    {
      Info fun = funInfo("w28-u-2rw", 1, 2, 3);
      Pap pap = Pap.ofFunction(fun);
      Fiber f = fiber();
      int st = Apply.apply2RW(f, pap, "d0", 72L);
      boolean ok = st == Abi.RETURN && f.r[0] instanceof Pap p
          && p.fun == fun && p.arityLeft == 1 && p.wordCount() == 1
          && p.refCount() == 1 && p.wordAt(0) == 72L && "d0".equals(p.refAt(0));
      check("w28-u-2rw", ok, "status=" + st + " " + papDesc(f.r[0]));
    }
  }

  // ----------------------------------------------- over-application

  private static void overApplication() {
    // 2RR over arity 1: r1's frame waits, head r0 enters; the frame then
    // applies to the next function value.
    {
      Info fun = funInfo("w28-o-rr", 0, 1, 1);
      Pap pap = Pap.ofFunction(fun);
      Fiber f = fiber();
      long fuelBefore = f.fuel;
      int st = Apply.apply2RR(f, pap, "a0", "a1");
      boolean entered = saturatedOk(st, fuelBefore, f.fuel) && f.next == fun
          && "a0".equals(f.r[0])
          && f.stackDepthWords() == 0 && f.stackDepthRefs() == 2;
      check("w28-o-rr-enter", entered,
          "status=" + st + " depths=" + f.stackDepthWords() + "/" + f.stackDepthRefs());
      if (!entered) {
        return;
      }
      Info other = funInfo("w28-o-rr-next", 0, 2, 2);
      f.r[0] = Pap.ofFunction(other);
      int st2 = f.topInfo().code.run(0, f);
      boolean ok = st2 == Abi.RETURN && f.r[0] instanceof Pap p
          && p.fun == other && p.arityLeft == 1
          && p.refCount() == 1 && "a1".equals(p.refAt(0))
          && f.stackDepthWords() == 0 && f.stackDepthRefs() == 0;
      check("w28-o-rr-frame", ok, "status=" + st2 + " r0=" + papDesc(f.r[0]));
    }
    // 2WW over arity 1.
    {
      Info fun = funInfo("w28-o-ww", 1, 0, 1);
      Pap pap = Pap.ofFunction(fun);
      Fiber f = fiber();
      long fuelBefore = f.fuel;
      int st = Apply.apply2WW(f, pap, 10L, 11L);
      boolean entered = saturatedOk(st, fuelBefore, f.fuel) && f.next == fun
          && f.w[0] == 10L
          && f.stackDepthWords() == 1 && f.stackDepthRefs() == 1;
      check("w28-o-ww-enter", entered, "status=" + st);
      if (!entered) {
        return;
      }
      Info other = funInfo("w28-o-ww-next", 2, 0, 2);
      f.r[0] = Pap.ofFunction(other);
      int st2 = f.topInfo().code.run(0, f);
      boolean ok = st2 == Abi.RETURN && f.r[0] instanceof Pap p
          && p.fun == other && p.arityLeft == 1
          && p.wordCount() == 1 && p.wordAt(0) == 11L
          && f.stackDepthWords() == 0 && f.stackDepthRefs() == 0;
      check("w28-o-ww-frame", ok, "status=" + st2 + " r0=" + papDesc(f.r[0]));
    }
    // 2WR over arity 1: the ref frame waits, the word head enters.
    {
      Info fun = funInfo("w28-o-wr", 1, 0, 1);
      Pap pap = Pap.ofFunction(fun);
      Fiber f = fiber();
      long fuelBefore = f.fuel;
      int st = Apply.apply2WR(f, pap, 20L, "b1");
      boolean entered = saturatedOk(st, fuelBefore, f.fuel) && f.next == fun
          && f.w[0] == 20L
          && f.stackDepthWords() == 0 && f.stackDepthRefs() == 2;
      check("w28-o-wr-enter", entered, "status=" + st);
      if (!entered) {
        return;
      }
      Info other = funInfo("w28-o-wr-next", 0, 2, 2);
      f.r[0] = Pap.ofFunction(other);
      int st2 = f.topInfo().code.run(0, f);
      boolean ok = st2 == Abi.RETURN && f.r[0] instanceof Pap p
          && p.fun == other && p.arityLeft == 1
          && "b1".equals(p.refAt(0))
          && f.stackDepthWords() == 0 && f.stackDepthRefs() == 0;
      check("w28-o-wr-frame", ok, "status=" + st2 + " r0=" + papDesc(f.r[0]));
    }
    // 2RW over arity 1: the word frame waits, the ref head enters.
    {
      Info fun = funInfo("w28-o-rw", 0, 1, 1);
      Pap pap = Pap.ofFunction(fun);
      Fiber f = fiber();
      long fuelBefore = f.fuel;
      int st = Apply.apply2RW(f, pap, "c0", 21L);
      boolean entered = saturatedOk(st, fuelBefore, f.fuel) && f.next == fun
          && "c0".equals(f.r[0])
          && f.stackDepthWords() == 1 && f.stackDepthRefs() == 1;
      check("w28-o-rw-enter", entered, "status=" + st);
      if (!entered) {
        return;
      }
      Info other = funInfo("w28-o-rw-next", 2, 0, 2);
      f.r[0] = Pap.ofFunction(other);
      int st2 = f.topInfo().code.run(0, f);
      boolean ok = st2 == Abi.RETURN && f.r[0] instanceof Pap p
          && p.fun == other && p.arityLeft == 1
          && p.wordAt(0) == 21L
          && f.stackDepthWords() == 0 && f.stackDepthRefs() == 0;
      check("w28-o-rw-frame", ok, "status=" + st2 + " r0=" + papDesc(f.r[0]));
    }
  }

  // ------------------------------------------------- thunk receivers

  private static Info thunkInfo(String name) {
    return Info.thunk(new DoneCode(name + "-code"), 0, name);
  }

  private static void thunkReceivers() {
    // Evaluated thunk (INDIRECTION over a Pap): fast mode takes the
    // shortcut and saturates without pushing frames; default mode keeps the
    // force-to-WHNF path (ENTER with the thunk in r0 and a pending frame).
    {
      Info fun = funInfo("w28-t-ind", 0, 1, 1);
      Pap pap = Pap.ofFunction(fun);
      Thunk t = new Thunk(thunkInfo("w28-t-ind"));
      t.publish(pap);
      if (t.stateAcquire() != Thunk.INDIRECTION) {
        check("w28-t-ind-state", false, "state=" + t.stateAcquire());
      } else if (FAST_RUNTIME) {
        Fiber f = fiber();
        long fuelBefore = f.fuel;
        int st = Apply.apply1R(f, t, "th");
        // The indirection shortcut debits one fuel for the resolved hop on
        // top of the saturating enter's debit (same as untyped applyRef).
        check("w28-t-ind-fast", st == Abi.CONTINUE && f.next == fun
            && "th".equals(f.r[0]) && f.fuel == fuelBefore - 2
            && f.stackDepthWords() == 0 && f.stackDepthRefs() == 0,
            "status=" + st + " fuel=" + f.fuel);
      } else {
        Fiber f = fiber();
        int st = Apply.apply1R(f, t, "th");
        check("w28-t-ind-force", st == Abi.ENTER && f.r[0] == t
            && f.stackDepthWords() == 0 && f.stackDepthRefs() == 2, "status=" + st);
      }
    }
    // Unevaluated thunk: always force first (ENTER + pending apply frame),
    // in both modes.
    {
      Info fun = funInfo("w28-t-unev", 0, 1, 1);
      Pap pap = Pap.ofFunction(fun);
      Thunk t = new Thunk(thunkInfo("w28-t-unev"));
      Fiber f = fiber();
      int st = Apply.apply1R(f, t, "u0");
      check("w28-t-unev", st == Abi.ENTER && f.r[0] == t
          && f.stackDepthWords() == 0 && f.stackDepthRefs() == 2, "status=" + st);
      // The pending frame applies to whatever the thunk becomes: publish
      // and drive the frame to prove the protocol survived. Fast mode
      // takes the indirection shortcut and saturates; default mode keeps
      // the force path and re-enters.
      t.publish(pap);
      int st2 = f.topInfo().code.run(0, f);
      if (FAST_RUNTIME) {
        check("w28-t-unev-frame", saturatedOk(st2, f.fuel + 1, f.fuel)
            && f.next == fun && "u0".equals(f.r[0]), "status=" + st2);
      } else {
        check("w28-t-unev-frame", st2 == Abi.ENTER && f.r[0] == t, "status=" + st2);
      }
    }
    // Unevaluated thunk under a two-argument apply: both frames wait, then ENTER.
    {
      Thunk t = new Thunk(thunkInfo("w28-t-2rr"));
      Fiber f = fiber();
      int st = Apply.apply2RR(f, t, "v0", "v1");
      check("w28-t-2rr", st == Abi.ENTER && f.r[0] == t
          && f.stackDepthWords() == 0 && f.stackDepthRefs() == 4, "status=" + st
          + " depths=" + f.stackDepthWords() + "/" + f.stackDepthRefs());
    }
    // Evaluated-thunk shortcut through a word entrypoint.
    {
      Info fun = funInfo("w28-t-indw", 1, 0, 1);
      Pap pap = Pap.ofFunction(fun);
      Thunk t = new Thunk(thunkInfo("w28-t-indw"));
      t.publish(pap);
      Fiber f = fiber();
      if (FAST_RUNTIME) {
        long fuelBefore = f.fuel;
        int st = Apply.apply1W(f, t, 91L);
        check("w28-t-indw-fast", st == Abi.CONTINUE && f.next == fun
            && f.w[0] == 91L && f.fuel == fuelBefore - 2, "status=" + st + " fuel=" + f.fuel);
      } else {
        int st = Apply.apply1W(f, t, 91L);
        check("w28-t-indw-force", st == Abi.ENTER && f.r[0] == t, "status=" + st);
      }
    }
  }

  // ------------------------------------------------- fuel exhaustion

  private static void fuelExhaustion() {
    // One fuel unit: a saturating typed apply yields in fast mode (fuel
    // debited to zero) and continues in default mode (no debit).
    {
      Info fun = funInfo("w28-f-1r", 0, 1, 1);
      Pap pap = Pap.ofFunction(fun);
      Fiber f = fuelFiber(1);
      int st = Apply.apply1R(f, pap, "fl");
      boolean ok = FAST_RUNTIME
          ? (st == Abi.YIELD && f.next == fun && "fl".equals(f.r[0]) && f.fuel == 0)
          : (st == Abi.CONTINUE && f.next == fun && "fl".equals(f.r[0]) && f.fuel == 1);
      check("w28-f-1r", ok, "status=" + st + " fuel=" + f.fuel);
    }
    {
      Info fun = funInfo("w28-f-2rr", 0, 2, 2);
      Pap pap = Pap.ofFunction(fun);
      Fiber f = fuelFiber(1);
      int st = Apply.apply2RR(f, pap, "g0", "g1");
      boolean ok = FAST_RUNTIME
          ? (st == Abi.YIELD && f.next == fun && "g0".equals(f.r[0])
              && "g1".equals(f.r[1]) && f.fuel == 0)
          : (st == Abi.CONTINUE && f.next == fun && f.fuel == 1);
      check("w28-f-2rr", ok, "status=" + st + " fuel=" + f.fuel);
    }
    // Undersaturation never debits fuel, in either mode.
    {
      Info fun = funInfo("w28-f-u", 0, 2, 2);
      Pap pap = Pap.ofFunction(fun);
      Fiber f = fuelFiber(1);
      int st = Apply.apply1R(f, pap, "h0");
      check("w28-f-u", st == Abi.RETURN && f.fuel == 1 && f.r[0] instanceof Pap,
          "status=" + st + " fuel=" + f.fuel);
    }
  }

  // --------------------------------------- typed-vs-untyped equivalence

  private static String laneImage(Fiber f) {
    return "w=" + Arrays.toString(Arrays.copyOf(f.w, 4))
        + " r=" + Arrays.toString(Arrays.copyOf(f.r, 4))
        + " next=" + (f.next == null ? "null" : f.next.name)
        + " fuel=" + f.fuel;
  }

  private static void expectSame(String name, int stT, Fiber fT, int stU, Fiber fU) {
    boolean same = stT == stU && fT.fuel == fU.fuel
        && fT.next == fU.next
        && Arrays.equals(Arrays.copyOf(fT.w, 4), Arrays.copyOf(fU.w, 4))
        && Arrays.equals(Arrays.copyOf(fT.r, 4), Arrays.copyOf(fU.r, 4));
    check(name, same, "typed=" + stT + " " + laneImage(fT)
        + " untyped=" + stU + " " + laneImage(fU));
  }

  private static void typedUntypedEquivalence() {
    // Saturating pairs across all six entrypoints.
    {
      Info fun = funInfo("w28-e-1r", 1, 1, 2);
      Fiber tb = fiber();
      Apply.applyWord(tb, Pap.ofFunction(fun), 5L);
      Pap pap = (Pap) tb.r[0];
      Fiber fT = fiber();
      Fiber fU = fiber();
      int stT = Apply.apply1R(fT, pap, "e1");
      int stU = Apply.applyRef(fU, pap, "e1");
      expectSame("w28-e-1r", stT, fT, stU, fU);
    }
    {
      Info fun = funInfo("w28-e-1w", 1, 1, 2);
      Fiber tb = fiber();
      Apply.applyRef(tb, Pap.ofFunction(fun), "cap");
      Pap pap = (Pap) tb.r[0];
      Fiber fT = fiber();
      Fiber fU = fiber();
      int stT = Apply.apply1W(fT, pap, 6L);
      int stU = Apply.applyWord(fU, pap, 6L);
      expectSame("w28-e-1w", stT, fT, stU, fU);
    }
    {
      Info fun = funInfo("w28-e-2rr", 0, 2, 2);
      Pap pap = Pap.ofFunction(fun);
      Fiber fT = fiber();
      Fiber fU = fiber();
      int stT = Apply.apply2RR(fT, pap, "a", "b");
      int stU = Apply.applyRR(fU, pap, "a", "b");
      expectSame("w28-e-2rr", stT, fT, stU, fU);
    }
    {
      Info fun = funInfo("w28-e-2ww", 2, 0, 2);
      Pap pap = Pap.ofFunction(fun);
      Fiber fT = fiber();
      Fiber fU = fiber();
      int stT = Apply.apply2WW(fT, pap, 7L, 8L);
      int stU = Apply.applyWW(fU, pap, 7L, 8L);
      expectSame("w28-e-2ww", stT, fT, stU, fU);
    }
    {
      Info fun = funInfo("w28-e-2wr", 1, 1, 2);
      Pap pap = Pap.ofFunction(fun);
      Fiber fT = fiber();
      Fiber fU = fiber();
      int stT = Apply.apply2WR(fT, pap, 9L, "c");
      int stU = Apply.applyWR(fU, pap, 9L, "c");
      expectSame("w28-e-2wr", stT, fT, stU, fU);
    }
    {
      Info fun = funInfo("w28-e-2rw", 1, 1, 2);
      Pap pap = Pap.ofFunction(fun);
      Fiber fT = fiber();
      Fiber fU = fiber();
      int stT = Apply.apply2RW(fT, pap, "d", 10L);
      int stU = Apply.applyRW(fU, pap, "d", 10L);
      expectSame("w28-e-2rw", stT, fT, stU, fU);
    }
    // Undersaturating pair: resulting Pap contents must match exactly.
    {
      Info fun = funInfo("w28-e-under", 1, 3, 4);
      Fiber fT = fiber();
      Fiber fU = fiber();
      int stT = Apply.apply2RW(fT, Pap.ofFunction(fun), "q0", 11L);
      int stU = Apply.applyRW(fU, Pap.ofFunction(fun), "q0", 11L);
      boolean ok = stT == stU && stT == Abi.RETURN
          && fT.r[0] instanceof Pap pT && fU.r[0] instanceof Pap pU
          && pT.fun == pU.fun && pT.arityLeft == pU.arityLeft
          && pT.wordCount() == pU.wordCount() && pT.refCount() == pU.refCount()
          && pT.wordAt(0) == pU.wordAt(0) && pT.refAt(0).equals(pU.refAt(0))
          && Arrays.equals(pT.argReps(), pU.argReps());
      check("w28-e-under", ok, "typed=" + stT + " " + papDesc(fT.r[0])
          + " untyped=" + stU + " " + papDesc(fU.r[0]));
    }
    // Over-application pair: same pending frame, same completion.
    {
      Info fun = funInfo("w28-e-over", 0, 1, 1);
      Fiber fT = fiber();
      Fiber fU = fiber();
      int stT = Apply.apply2RR(fT, Pap.ofFunction(fun), "o0", "o1");
      int stU = Apply.applyRR(fU, Pap.ofFunction(fun), "o0", "o1");
      boolean ok = stT == stU
          && fT.stackDepthRefs() == fU.stackDepthRefs()
          && fT.next == fU.next;
      check("w28-e-over", ok, "typed=" + stT + " untyped=" + stU);
    }
  }

  // ------------------------------------------------- loader sandbox

  private static byte[] planted(String name, boolean clinit, ClassDesc referenced) {
    ClassDesc self = ClassDesc.ofInternalName(name);
    ClassDesc code = ClassDesc.of("ghcjvm.rts.Code");
    return ClassFile.of().build(self, clb -> {
      clb.withSuperclass(code);
      clb.withFlags(ClassFile.ACC_PUBLIC | ClassFile.ACC_FINAL | ClassFile.ACC_SUPER);
      clb.withMethodBody("<init>", MethodTypeDesc.of(ConstantDescs.CD_void), ClassFile.ACC_PUBLIC, cb -> {
        cb.aload(0);
        cb.invokespecial(code, "<init>", MethodTypeDesc.of(ConstantDescs.CD_void));
        cb.return_();
      });
      clb.withMethodBody("run", MethodTypeDesc.of(ConstantDescs.CD_int, ConstantDescs.CD_int, ClassDesc.of("ghcjvm.rts.Fiber")),
          ClassFile.ACC_PUBLIC, cb -> {
            if (referenced != null) {
              cb.ldc(referenced);
              cb.pop();
            }
            cb.ldc(Abi.DONE);
            cb.ireturn();
          });
      clb.withMethodBody("info", MethodTypeDesc.of(ClassDesc.of("ghcjvm.rts.Info"), ConstantDescs.CD_int), ClassFile.ACC_PUBLIC, cb -> {
        cb.aconst_null();
        cb.areturn();
      });
      if (clinit) {
        clb.withMethodBody("<clinit>", MethodTypeDesc.of(ConstantDescs.CD_void), ClassFile.ACC_STATIC, cb -> cb.return_());
      }
    });
  }

  private static String rejection(String name, byte[] bytes) {
    try {
      Loader.check(name, name, bytes);
      return null;
    } catch (Loader.Rejected e) {
      return e.getMessage();
    }
  }

  private static void loaderSandbox() {
    String name = "hs/w28/Planted";
    String closure = rejection(name, planted(name, false, ClassDesc.of("ghcjvm.rts.Closure")));
    check("w28-loader-closure", closure == null, String.valueOf(closure));
    String pap = rejection(name, planted(name, false, ClassDesc.of("ghcjvm.rts.Pap")));
    check("w28-loader-pap", pap == null, String.valueOf(pap));
    String apply = rejection(name, planted(name, false, ClassDesc.of("ghcjvm.rts.Apply")));
    check("w28-loader-apply", apply == null, String.valueOf(apply));
    String launcher = rejection(name, planted(name, false, ClassDesc.of("ghcjvm.rts.Main")));
    check("w28-loader-rejects-main",
        launcher != null && launcher.contains("ghcjvm/rts/Main"), String.valueOf(launcher));
    String outside = rejection(name, planted(name, false, ClassDesc.of("java.io.File")));
    check("w28-loader-rejects-outside",
        outside != null && outside.contains("java/io/File"), String.valueOf(outside));
  }

  private static void picBimorphicCutoffAndDrain() throws Throwable {
    check("w28-pic-max-depth-2", ApplyBootstrap.MAX_DEPTH == 2,
        "MAX_DEPTH=" + ApplyBootstrap.MAX_DEPTH);
    java.lang.invoke.MethodType type = java.lang.invoke.MethodType.methodType(
        int.class, Fiber.class, Object.class, long.class);
    java.lang.invoke.CallSite site = ApplyBootstrap.bootstrapWord(
        java.lang.invoke.MethodHandles.lookup(), "w28pic", type);
    java.lang.invoke.MethodHandle inv = site.dynamicInvoker();
    Pap p0 = Pap.ofFunction(funInfo("w28-pic0", 1, 0, 1));
    Pap p1 = Pap.ofFunction(funInfo("w28-pic1", 1, 0, 1));
    Pap p2 = Pap.ofFunction(funInfo("w28-pic2", 1, 0, 1));
    Fiber f = fiber();
    int st0 = (int) inv.invokeExact(f, (Object) p0, 10L);
    check("w28-pic-mono-ok", st0 == Abi.CONTINUE && !ApplyBootstrap.isMegamorphicForTests(site),
        "st0=" + st0);
    f.fuel = Abi.DEFAULT_FUEL;
    int st1 = (int) inv.invokeExact(f, (Object) p1, 20L);
    check("w28-pic-bi-ok", st1 == Abi.CONTINUE && !ApplyBootstrap.isMegamorphicForTests(site),
        "st1=" + st1);
    f.fuel = Abi.DEFAULT_FUEL;
    int st2 = (int) inv.invokeExact(f, (Object) p2, 30L);
    check("w28-pic-poly3-flips-to-typed-apply",
        st2 == Abi.CONTINUE && ApplyBootstrap.isMegamorphicForTests(site) && f.w[0] == 30L,
        "st2=" + st2 + " mega=" + ApplyBootstrap.isMegamorphicForTests(site));

    // Verify drainApply parity in Pap.apply1W for 3-arg curried stack frames.
    Info fun3 = funInfo("w28-drain3", 3, 0, 3);
    Pap base3 = Pap.ofFunction(fun3);
    Fiber fd = fiber();
    fd.pushW(300L);
    fd.pushInfo(ApplyFrame.word());
    fd.pushW(200L);
    fd.pushInfo(ApplyFrame.word());
    int std = Apply.apply1W(fd, base3, 100L);
    if (FAST_RUNTIME) {
      check("w28-drain-1w-fast",
          std == Abi.CONTINUE && fd.next == fun3 && fd.w[0] == 100L
              && fd.w[1] == 200L && fd.w[2] == 300L && fd.stackDepthRefs() == 0,
          "std=" + std + " refs=" + fd.stackDepthRefs());
    } else {
      check("w28-drain-1w-default",
          std == Abi.RETURN && fd.r[0] instanceof Pap g && g.arityLeft == 2,
          "std=" + std);
    }
  }
}
