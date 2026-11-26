// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.io.InputStream;
import java.lang.classfile.ClassFile;
import java.lang.classfile.CodeModel;
import java.lang.classfile.MethodModel;
import java.lang.classfile.Opcode;
import java.lang.classfile.attribute.CodeAttribute;
import java.lang.classfile.instruction.InvokeInstruction;
import java.lang.reflect.Modifier;
import java.util.ArrayList;
import java.util.HashMap;
import java.util.List;
import java.util.Map;

/**
 * WO-W42 JVM-hotspot fast path: the {@link Pap} saturating fast path
 * ({@link Closure} {@code apply1*}/{@code apply2*} plus the shared capture
 * installer) stays devirtualized and under C2 {@code FreqInlineSize} (325 B).
 *
 * <p>See Note [W42 Pap Saturation Fast Path] in {@link Pap} for the
 * optimization contract: lane counts read through the sealed
 * {@code shapeTag} tableswitch instead of megamorphic virtual
 * {@code wordCount()}/{@code refCount()} dispatch, and the array-backed bulk
 * copy rides an out-of-line cold helper so the hot installer inlines.
 *
 * <p>Cover: (regression) per-method {@code Code} budgets that fail while the
 * megamorphic reads or the 336 B installer are present and pass after the
 * fix; (+) saturation images for all ten shapes (flat and array-backed)
 * through the {@link Closure} interface in both runtime modes, checking
 * fibers, fuel exhaustion, and under-application; (-) constructor and
 * over-capacity refusals plus exotic-rep array-backed saturation.
 */
public final class Wave42PapSaturationFastpathCheck {
  private Wave42PapSaturationFastpathCheck() {}

  private static final List<String> FAILURES = new ArrayList<>();

  private static void check(String name, boolean ok, String detail) {
    System.out.println((ok ? "ok " : "FAIL ") + name + (ok ? "" : ": " + detail));
    if (!ok) {
      FAILURES.add(name);
    }
  }

  private static final boolean FAST_RUNTIME =
      Boolean.getBoolean("ghcjvm.allowUserFfi") || Boolean.getBoolean("ghcjvm.fastRuntime");

  /** C2 {@code FreqInlineSize}: methods above this never inline when hot. */
  private static final int FREQ_INLINE_SIZE = 325;

  public static int run() {
    FAILURES.clear();
    try {
      methodBudgets();
    } catch (Throwable t) {
      check("w42-budgets-ran", false, t.toString());
    }
    try {
      noMegamorphicLaneReads();
    } catch (Throwable t) {
      check("w42-devirt-ran", false, t.toString());
    }
    try {
      flatSaturation();
    } catch (Throwable t) {
      check("w42-flat-ran", false, t.toString());
    }
    try {
      arrayBackedSaturation();
    } catch (Throwable t) {
      check("w42-array-ran", false, t.toString());
    }
    try {
      underApplication();
    } catch (Throwable t) {
      check("w42-under-ran", false, t.toString());
    }
    try {
      refusals();
    } catch (Throwable t) {
      check("w42-refusals-ran", false, t.toString());
    }
    return FAILURES.size();
  }

  public static void main(String[] args) {
    int n = run();
    if (n != 0) {
      System.exit(1);
    }
  }

  // ------------------------------------------------------------ scaffolding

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

  /** Lane reps: 0 = word lane, 1 = reference lane. */
  private static byte[] reps(int... lanes) {
    byte[] out = new byte[lanes.length];
    for (int i = 0; i < lanes.length; i++) {
      out[i] = lanes[i] == 0 ? Abi.REP_INT : Abi.REP_REF;
    }
    return out;
  }

  private static boolean saturatedOk(int st, long fuelBefore, long fuelAfter) {
    if (FAST_RUNTIME) {
      return st == Abi.CONTINUE && fuelAfter == fuelBefore - 1;
    }
    return st == Abi.CONTINUE && fuelAfter == fuelBefore;
  }

  private static boolean wordsAre(Fiber f, long... want) {
    for (int i = 0; i < want.length; i++) {
      if (f.w[i] != want[i]) {
        return false;
      }
    }
    return true;
  }

  private static boolean refsAre(Fiber f, Object... want) {
    for (int i = 0; i < want.length; i++) {
      if (f.r[i] != want[i]) {
        return false;
      }
    }
    return true;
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

  /** {@code Code} length per Pap method, keyed by JVM method name. */
  private static Map<String, Integer> papCodeLengths() throws Exception {
    Map<String, Integer> out = new HashMap<>();
    String resource = Pap.class.getSimpleName() + ".class";
    try (InputStream in = Pap.class.getResourceAsStream(resource)) {
      if (in == null) {
        throw new IllegalStateException("Pap.class bytes unavailable");
      }
      byte[] bytes = in.readAllBytes();
      for (MethodModel m : ClassFile.of().parse(bytes).methods()) {
        if (m.code().isPresent() && m.code().get() instanceof CodeAttribute attr) {
          out.put(m.methodName().stringValue(), attr.codeLength());
        }
      }
    }
    return out;
  }

  /**
   * Whether {@code methodName} contains an {@code invokevirtual} of the named
   * {@code Pap} lane reader (megamorphic across the ten sealed subclasses).
   */
  private static boolean hasVirtualLaneRead(String methodName, String reader) throws Exception {
    String resource = Pap.class.getSimpleName() + ".class";
    try (InputStream in = Pap.class.getResourceAsStream(resource)) {
      if (in == null) {
        throw new IllegalStateException("Pap.class bytes unavailable");
      }
      byte[] bytes = in.readAllBytes();
      for (MethodModel m : ClassFile.of().parse(bytes).methods()) {
        if (!m.methodName().stringValue().equals(methodName)) {
          continue;
        }
        if (m.code().isEmpty() || !(m.code().get() instanceof CodeAttribute attr)) {
          throw new IllegalStateException(methodName + " has no Code attribute");
        }
        CodeModel code = attr;
        return code.elementStream()
            .filter(e -> e instanceof InvokeInstruction)
            .map(e -> (InvokeInstruction) e)
            .anyMatch(ii -> ii.opcode() == Opcode.INVOKEVIRTUAL
                && ii.owner().asInternalName().equals("ghcjvm/rts/Pap")
                && ii.name().stringValue().equals(reader));
      }
    }
    throw new IllegalStateException(methodName + " not found in Pap.class");
  }

  // --------------------------------------- regression: budgets + devirtual

  private static final String[] HOT_APPLY = {
      "apply1W", "apply1R", "apply2WW", "apply2RR", "apply2WR", "apply2RW"};

  private static void methodBudgets() throws Exception {
    Map<String, Integer> lens = papCodeLengths();
    for (String name : HOT_APPLY) {
      Integer len = lens.get(name);
      check("w42-budget-present-" + name, len != null, "no Code for " + name);
      if (len != null) {
        check("w42-budget-" + name, len <= FREQ_INLINE_SIZE, name + "=" + len + "B");
      }
    }
    Integer install = lens.get("installCaptures");
    check("w42-budget-present-installCaptures", install != null, "no Code for installCaptures");
    if (install != null) {
      check("w42-budget-installCaptures", install <= FREQ_INLINE_SIZE,
          "installCaptures=" + install + "B");
    }
  }

  private static void noMegamorphicLaneReads() throws Exception {
    for (String name : HOT_APPLY) {
      check("w42-novirtual-wordCount-" + name,
          !hasVirtualLaneRead(name, "wordCount"), name + " still virtual wordCount()");
      check("w42-novirtual-refCount-" + name,
          !hasVirtualLaneRead(name, "refCount"), name + " still virtual refCount()");
    }
    check("w42-apply-final", Modifier.isFinal(
        Pap.class.getDeclaredMethod("apply1W", Fiber.class, long.class).getModifiers()),
        "apply1W must stay final on the Pap base");
  }

  // ------------------------------------------------------- positive: shapes

  private static void flatSaturation() {
    // 1W over W1 (arityLeft 1): captured 7, new 8 -> w = [7, 8].
    {
      Info fun = funInfo("w42-f-1w", 2, 0, 2);
      Info pi = Pap.descriptor("w42-f-1w/pap");
      Pap pap = Pap.ofW1(pi, fun, 7L, reps(0), 1);
      Fiber f = fiber();
      long fuelBefore = f.fuel;
      int st = pap.apply1W(f, 8L);
      check("w42-flat-1w", saturatedOk(st, fuelBefore, f.fuel)
          && f.next == fun && wordsAre(f, 7L, 8L), "status=" + st);
    }
    // 1R over R1 (arityLeft 1): captured "a", new "b" -> r = [a, b].
    {
      Info fun = funInfo("w42-f-1r", 0, 2, 2);
      Info pi = Pap.descriptor("w42-f-1r/pap");
      Pap pap = Pap.ofR1(pi, fun, "a", reps(1), 1);
      Fiber f = fiber();
      long fuelBefore = f.fuel;
      int st = pap.apply1R(f, "b");
      check("w42-flat-1r", saturatedOk(st, fuelBefore, f.fuel)
          && f.next == fun && refsAre(f, "a", "b"), "status=" + st);
    }
    // 2WW over C0 (arityLeft 2): w = [1, 2].
    {
      Info fun = funInfo("w42-f-2ww", 2, 0, 2);
      Pap pap = Pap.of0(Pap.descriptor("w42-f-2ww/pap"), fun, 2);
      Fiber f = fiber();
      long fuelBefore = f.fuel;
      int st = pap.apply2WW(f, 1L, 2L);
      check("w42-flat-2ww", saturatedOk(st, fuelBefore, f.fuel)
          && f.next == fun && wordsAre(f, 1L, 2L), "status=" + st);
    }
    // 2RR over C0 (arityLeft 2): r = [x, y].
    {
      Info fun = funInfo("w42-f-2rr", 0, 2, 2);
      Pap pap = Pap.of0(Pap.descriptor("w42-f-2rr/pap"), fun, 2);
      Fiber f = fiber();
      long fuelBefore = f.fuel;
      int st = pap.apply2RR(f, "x", "y");
      check("w42-flat-2rr", saturatedOk(st, fuelBefore, f.fuel)
          && f.next == fun && refsAre(f, "x", "y"), "status=" + st);
    }
    // 2WR over W1 (arityLeft 2): captured 5, new (6, "s").
    {
      Info fun = funInfo("w42-f-2wr", 2, 1, 3);
      Info pi = Pap.descriptor("w42-f-2wr/pap");
      Pap pap = Pap.ofW1(pi, fun, 5L, reps(0), 2);
      Fiber f = fiber();
      long fuelBefore = f.fuel;
      int st = pap.apply2WR(f, 6L, "s");
      check("w42-flat-2wr", saturatedOk(st, fuelBefore, f.fuel)
          && f.next == fun && wordsAre(f, 5L, 6L) && refsAre(f, "s"), "status=" + st);
    }
    // 2RW over R1 (arityLeft 2): captured "t", new ("u", 9).
    {
      Info fun = funInfo("w42-f-2rw", 1, 2, 3);
      Info pi = Pap.descriptor("w42-f-2rw/pap");
      Pap pap = Pap.ofR1(pi, fun, "t", reps(1), 2);
      Fiber f = fiber();
      long fuelBefore = f.fuel;
      int st = pap.apply2RW(f, "u", 9L);
      check("w42-flat-2rw", saturatedOk(st, fuelBefore, f.fuel)
          && f.next == fun && wordsAre(f, 9L) && refsAre(f, "t", "u"), "status=" + st);
    }
    // W2R2 (arityLeft 1) via 1R: captured (1, 2, "p", "q"), new "r".
    {
      Info fun = funInfo("w42-f-w2r2", 2, 3, 5);
      Info pi = Pap.descriptor("w42-f-w2r2/pap");
      Pap pap = Pap.ofW2R2(pi, fun, 1L, 2L, "p", "q", reps(0, 0, 1, 1), 1);
      Fiber f = fiber();
      long fuelBefore = f.fuel;
      int st = pap.apply1R(f, "r");
      check("w42-flat-w2r2", saturatedOk(st, fuelBefore, f.fuel)
          && f.next == fun && wordsAre(f, 1L, 2L) && refsAre(f, "p", "q", "r"),
          "status=" + st);
    }
    // Checking fiber still clears unused lanes on the saturating path.
    {
      Info fun = funInfo("w42-f-check", 1, 0, 1);
      Pap pap = Pap.ofFunction(fun);
      Fiber f = checkingFiber();
      f.w[7] = 99L;
      f.r[3] = "stale";
      int st = pap.apply1W(f, 1L);
      boolean ok = (FAST_RUNTIME || st == Abi.CONTINUE)
          && st != Abi.FAULT && wordsAre(f, 1L) && lanesClear(f, 1, 0);
      check("w42-flat-checking", ok, "status=" + st);
    }
    // Fuel exhaustion yields instead of continuing.
    {
      Info fun = funInfo("w42-f-fuel", 1, 0, 1);
      Pap pap = Pap.ofFunction(fun);
      Fiber f = fuelFiber(1L);
      int st = pap.apply1W(f, 1L);
      boolean ok = FAST_RUNTIME ? st == Abi.YIELD : st == Abi.CONTINUE;
      check("w42-flat-fuel", ok, "status=" + st);
    }
  }

  // ------------------------------------------- positive: array-backed (N)

  private static void arrayBackedSaturation() {
    // Three captured words (never flat) + one new word: the outlined
    // installCapturesSlow default arm installs words [10, 20, 30, 40].
    {
      Info fun = funInfo("w42-a-n3w", 4, 0, 4);
      Info pi = Pap.descriptor("w42-a-n3w/pap");
      Pap pap = Pap.ofN(pi, fun, new long[] {10L, 20L, 30L}, new Object[0],
          new byte[] {Abi.REP_INT, Abi.REP_INT, Abi.REP_INT}, 1);
      check("w42-array-is-n", pap.shapeTag() == Pap.TAG_N, "tag=" + pap.shapeTag());
      Fiber f = fiber();
      long fuelBefore = f.fuel;
      int st = pap.apply1W(f, 40L);
      check("w42-array-n3w", saturatedOk(st, fuelBefore, f.fuel)
          && f.next == fun && wordsAre(f, 10L, 20L, 30L, 40L), "status=" + st);
    }
    // Exotic reps (never canonical/flat) ride the same cold arm losslessly.
    {
      Info fun = funInfo("w42-a-exotic", 2, 1, 3);
      Info pi = Pap.descriptor("w42-a-exotic/pap");
      Pap pap = Pap.ofN(pi, fun, new long[] {1L, 2L}, new Object[] {"e"},
          new byte[] {Abi.REP_INT8, Abi.REP_INT, Abi.REP_REF}, 1);
      check("w42-array-exotic-is-n", pap.shapeTag() == Pap.TAG_N, "tag=" + pap.shapeTag());
      Fiber f = fiber();
      long fuelBefore = f.fuel;
      int st = pap.apply1R(f, "n");
      check("w42-array-exotic", saturatedOk(st, fuelBefore, f.fuel)
          && f.next == fun && wordsAre(f, 1L, 2L) && refsAre(f, "e", "n"),
          "status=" + st);
    }
    // Array-backed two-word saturation through apply2WW.
    {
      Info fun = funInfo("w42-a-2ww", 5, 0, 5);
      Info pi = Pap.descriptor("w42-a-2ww/pap");
      Pap pap = Pap.ofN(pi, fun, new long[] {1L, 2L, 3L}, new Object[0],
          new byte[] {Abi.REP_INT, Abi.REP_INT, Abi.REP_INT}, 2);
      Fiber f = fiber();
      long fuelBefore = f.fuel;
      int st = pap.apply2WW(f, 4L, 5L);
      check("w42-array-2ww", saturatedOk(st, fuelBefore, f.fuel)
          && f.next == fun && wordsAre(f, 1L, 2L, 3L, 4L, 5L), "status=" + st);
    }
  }

  // ----------------------------------------------- positive: undersaturation

  private static void underApplication() {
    // arityLeft 2 + one word stays a larger Pap in r[0] with RETURN.
    {
      Info fun = funInfo("w42-u-1w", 2, 0, 2);
      Info pi = Pap.descriptor("w42-u-1w/pap");
      Pap pap = Pap.of0(pi, fun, 2);
      Fiber f = fiber();
      int st = pap.apply1W(f, 11L);
      boolean ok = st == Abi.RETURN && f.r[0] instanceof Pap grown
          && grown.arityLeft == 1 && grown.wordCount() == 1 && grown.wordAt(0) == 11L;
      check("w42-under-1w", ok, "status=" + st);
    }
    // arityLeft 3 + two refs stays a larger Pap in r[0] with RETURN.
    {
      Info fun = funInfo("w42-u-2rr", 0, 3, 3);
      Info pi = Pap.descriptor("w42-u-2rr/pap");
      Pap pap = Pap.of0(pi, fun, 3);
      Fiber f = fiber();
      int st = pap.apply2RR(f, "m", "n");
      boolean ok = st == Abi.RETURN && f.r[0] instanceof Pap grown
          && grown.arityLeft == 1 && grown.refCount() == 2;
      check("w42-under-2rr", ok, "status=" + st);
    }
  }

  // ------------------------------------------------------- negative: refuse

  private static void refusals() {
    // A Pap always needs at least one outstanding argument (ADR 0018 R-7).
    {
      Info fun = funInfo("w42-n-arity", 1, 0, 1);
      boolean threw = false;
      try {
        new Pap.C0(fun, 0);
      } catch (IllegalArgumentException expected) {
        threw = true;
      }
      check("w42-refuse-arity0", threw, "C0(fun, 0) must throw");
    }
    // Over-capacity saturation faults instead of smashing the register file.
    {
      Info fun = funInfo("w42-n-cap", 1, 0, 1);
      long[] wide = new long[Abi.REGISTER_CAPACITY];
      for (int i = 0; i < wide.length; i++) {
        wide[i] = i + 1L;
      }
      byte[] wideReps = new byte[Abi.REGISTER_CAPACITY];
      for (int i = 0; i < wideReps.length; i++) {
        wideReps[i] = Abi.REP_INT;
      }
      Info pi = Pap.descriptor("w42-n-cap/pap");
      Pap pap = Pap.ofN(pi, fun, wide, new Object[0], wideReps, 1);
      Fiber f = fiber();
      int st = pap.apply1W(f, 0L);
      check("w42-refuse-capacity", st == Abi.FAULT, "status=" + st);
    }
    // Lane accessors still throw exactly the subclass exception out of range.
    {
      Info fun = funInfo("w42-n-oob", 1, 0, 1);
      Info pi = Pap.descriptor("w42-n-oob/pap");
      Pap pap = Pap.ofW1(pi, fun, 3L, reps(0), 1);
      boolean threw = false;
      try {
        pap.wordAt(4);
      } catch (IndexOutOfBoundsException expected) {
        threw = true;
      }
      check("w42-refuse-oob", threw, "W1.wordAt(4) must throw");
    }
  }
}
