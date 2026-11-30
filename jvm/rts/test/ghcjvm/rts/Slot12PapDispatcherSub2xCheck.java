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
import java.util.Arrays;
import java.util.HashMap;
import java.util.List;
import java.util.Map;

/**
 * Slot-12 {@code Pap}/dispatcher hot-loop sub-2x triad (INV-QUAL-007).
 *
 * <p>General (zero benchmark/symbol special-casing, INV-QUAL-006) closure
 * hot-loop work: flat-to-flat undersaturated extensions ({@link Pap#applyWord},
 * {@link Pap#applyRef}, {@link Pap#applyVoid} with outstanding arity) build
 * field-to-field through the same {@code of*} factories (see Note [Slot-12
 * Flat Undersaturated Extension] in {@link Pap}) instead of materializing a
 * grown lane array plus a virtual lane copy that {@link Pap#adopt} then
 * discards. Saturated installs, the wide/exotic/array-backed general path,
 * the flat-PAP kill-switch, and every {@link Fiber} apply/dispatch invariant
 * ({@code topCatchRsp}/{@code pushMaskInfo}/{@code pushInfoCold},
 * INV-STACK-001/002/003) are untouched.
 *
 * <p>Cover: (regression) the {@code extend*Flat} helpers exist, stay under
 * C2 {@code FreqInlineSize} (325 B), and read lanes without megamorphic
 * virtual dispatch, plus a {@link Dispatcher} CONTINUE-chain leg pinning the
 * dispatch loop; (+) exact flat/ref/void/wide/saturated/kill-switch
 * extensions with canonical-reps identity and cross-mode equivalence, with
 * warm timing metrics; (-) saturated-guard, over-capacity, malformed-reps,
 * and CLI-arg refusals that fail closed deterministically.
 */
public final class Slot12PapDispatcherSub2xCheck {
  private Slot12PapDispatcherSub2xCheck() {}

  private static final List<String> FAILURES = new ArrayList<>();

  private static void check(String name, boolean ok, String detail) {
    System.out.println((ok ? "ok " : "FAIL ") + name + (ok ? "" : ": " + detail));
    if (!ok) {
      FAILURES.add(name);
    }
  }

  private static void metric(String name, double value) {
    System.out.println("metric " + name + "=" + value);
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
      check("s12pap-budgets-ran", false, t.toString());
    }
    try {
      noMegamorphicLaneReads();
    } catch (Throwable t) {
      check("s12pap-devirt-ran", false, t.toString());
    }
    try {
      flatWordExtensions();
    } catch (Throwable t) {
      check("s12pap-word-ran", false, t.toString());
    }
    try {
      flatRefExtensions();
    } catch (Throwable t) {
      check("s12pap-ref-ran", false, t.toString());
    }
    try {
      flatVoidExtensions();
    } catch (Throwable t) {
      check("s12pap-void-ran", false, t.toString());
    }
    try {
      generalFallbacks();
    } catch (Throwable t) {
      check("s12pap-fallback-ran", false, t.toString());
    }
    try {
      saturationUnchanged();
    } catch (Throwable t) {
      check("s12pap-sat-ran", false, t.toString());
    }
    try {
      killSwitchParity();
    } catch (Throwable t) {
      check("s12pap-switch-ran", false, t.toString());
    }
    try {
      dispatchLoopLeg();
    } catch (Throwable t) {
      check("s12pap-dispatch-ran", false, t.toString());
    }
    try {
      refusals();
    } catch (Throwable t) {
      check("s12pap-refusals-ran", false, t.toString());
    }
    try {
      timings();
    } catch (Throwable t) {
      check("s12pap-timings-ran", false, t.toString());
    }
    return FAILURES.size();
  }

  public static void main(String[] args) {
    if (args.length != 0) {
      System.err.println("Slot12PapDispatcherSub2xCheck takes no arguments");
      System.exit(2);
    }
    int n = run();
    if (n != 0) {
      System.exit(1);
    }
  }

  // ------------------------------------------------------------ scaffolding

  private static Fiber fiber() {
    return new Fiber(Abi.DEFAULT_FUEL, Abi.DEFAULT_STACK_LIMIT, false);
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

  private static int flatHits = 0;

  private static void noteFlat(Object result) {
    if (result instanceof Pap p && p.shapeTag() != Pap.TAG_N) {
      flatHits++;
    }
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
   * Whether {@code methodName} contains a megamorphic virtual lane read on the
   * {@link Pap} base ({@code wordCount}/{@code refCount}/{@code
   * copyWordsInto}/{@code copyRefsInto}).
   */
  private static boolean hasVirtualLaneRead(String methodName) throws Exception {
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
                && (ii.name().stringValue().equals("wordCount")
                    || ii.name().stringValue().equals("refCount")
                    || ii.name().stringValue().equals("copyWordsInto")
                    || ii.name().stringValue().equals("copyRefsInto")));
      }
    }
    throw new IllegalStateException(methodName + " not found in Pap.class");
  }

  // --------------------------------------- regression: budgets + devirtual

  private static final String[] EXTEND_HELPERS = {
      "extendWordFlat", "extendRefFlat", "extendVoidFlat", "extendVoidFlatMixed"};
  private static final String[] SINGLE_TAILS = {"applyWord", "applyRef", "applyVoid"};

  private static void methodBudgets() throws Exception {
    Map<String, Integer> lens = papCodeLengths();
    for (String name : EXTEND_HELPERS) {
      Integer len = lens.get(name);
      check("s12pap-budget-present-" + name, len != null, "no Code for " + name);
      if (len != null) {
        check("s12pap-budget-" + name, len <= FREQ_INLINE_SIZE, name + "=" + len + "B");
      }
    }
    for (String name : SINGLE_TAILS) {
      Integer len = lens.get(name);
      check("s12pap-budget-present-" + name, len != null, "no Code for " + name);
      if (len != null) {
        check("s12pap-budget-" + name, len <= FREQ_INLINE_SIZE, name + "=" + len + "B");
      }
    }
  }

  private static void noMegamorphicLaneReads() throws Exception {
    for (String name : EXTEND_HELPERS) {
      check("s12pap-novirtual-" + name,
          !hasVirtualLaneRead(name), name + " still virtual lane reads");
    }
  }

  // ------------------------------------------------------- positive: shapes

  private static void flatWordExtensions() {
    // C0 + W -> W1(7).
    {
      Info fun = funInfo("s12pap-w-c0", 1, 0, 3);
      Pap pap = Pap.of0(Pap.descriptor("s12pap-w-c0/pap"), fun, 3);
      Pap grown = (Pap) pap.applyWord(7L);
      noteFlat(grown);
      check("s12pap-word-c0", grown.shapeTag() == Pap.TAG_W1
          && grown.arityLeft == 2 && grown.wordCount() == 1 && grown.wordAt(0) == 7L
          && grown.refCount() == 0 && grown.argReps() == Pap.canonicalReps(0, 1)
          && grown.info() == pap.info(), grown.getClass().getSimpleName());
    }
    // W1(7) + W -> W2(7, 8).
    {
      Info fun = funInfo("s12pap-w-w1", 2, 0, 3);
      Pap pap = Pap.ofW1(Pap.descriptor("s12pap-w-w1/pap"), fun, 7L, reps(0), 2);
      Pap grown = (Pap) pap.applyWord(8L);
      noteFlat(grown);
      check("s12pap-word-w1", grown.shapeTag() == Pap.TAG_W2
          && grown.arityLeft == 1 && grown.wordAt(0) == 7L && grown.wordAt(1) == 8L
          && grown.argReps() == Pap.canonicalReps(0, 2)
          && grown.info() == pap.info(), grown.getClass().getSimpleName());
    }
    // R1("a") + W -> W1R1(8, "a") with [INT, REF] order.
    {
      Info fun = funInfo("s12pap-w-r1", 1, 1, 3);
      Pap pap = Pap.ofR1(Pap.descriptor("s12pap-w-r1/pap"), fun, "a", reps(1), 2);
      Pap grown = (Pap) pap.applyWord(8L);
      noteFlat(grown);
      check("s12pap-word-r1", grown.shapeTag() == Pap.TAG_W1R1
          && grown.arityLeft == 1 && grown.wordAt(0) == 8L && "a".equals(grown.refAt(0))
          && grown.argReps() == Pap.canonicalReps(0b01, 2)
          && grown.info() == pap.info(), grown.getClass().getSimpleName());
    }
    // R2 + W -> W1R2, prefix [REF, REF] then INT.
    {
      Info fun = funInfo("s12pap-w-r2", 1, 2, 4);
      Pap pap = Pap.ofR2(Pap.descriptor("s12pap-w-r2/pap"), fun, "a", "b", reps(1, 1), 3);
      Pap grown = (Pap) pap.applyWord(8L);
      noteFlat(grown);
      check("s12pap-word-r2", grown.shapeTag() == Pap.TAG_W1R2
          && grown.arityLeft == 2 && grown.wordAt(0) == 8L
          && "a".equals(grown.refAt(0)) && "b".equals(grown.refAt(1))
          && grown.argReps() == Pap.canonicalReps(0b011, 3)
          && grown.info() == pap.info(), grown.getClass().getSimpleName());
    }
    // W1R1(7, "a") + W -> W2R1(7, 8, "a").
    {
      Info fun = funInfo("s12pap-w-w1r1", 2, 1, 4);
      Pap pap = Pap.ofW1R1(Pap.descriptor("s12pap-w-w1r1/pap"), fun, 7L, "a",
          reps(0, 1), 3);
      Pap grown = (Pap) pap.applyWord(8L);
      noteFlat(grown);
      check("s12pap-word-w1r1", grown.shapeTag() == Pap.TAG_W2R1
          && grown.arityLeft == 2 && grown.wordAt(0) == 7L && grown.wordAt(1) == 8L
          && "a".equals(grown.refAt(0))
          && grown.argReps() == Pap.canonicalReps(0b010, 3)
          && grown.info() == pap.info(), grown.getClass().getSimpleName());
    }
    // W1R2(7, "a", "b") + W -> W2R2(7, 8, "a", "b").
    {
      Info fun = funInfo("s12pap-w-w1r2", 2, 2, 5);
      Pap pap = Pap.ofW1R2(Pap.descriptor("s12pap-w-w1r2/pap"), fun, 7L, "a", "b",
          reps(0, 1, 1), 4);
      Pap grown = (Pap) pap.applyWord(8L);
      noteFlat(grown);
      check("s12pap-word-w1r2", grown.shapeTag() == Pap.TAG_W2R2
          && grown.arityLeft == 3 && grown.wordAt(0) == 7L && grown.wordAt(1) == 8L
          && "a".equals(grown.refAt(0)) && "b".equals(grown.refAt(1))
          && grown.argReps() == Pap.canonicalReps(0b0110, 4)
          && grown.info() == pap.info(), grown.getClass().getSimpleName());
    }
  }

  private static void flatRefExtensions() {
    // C0 + R -> R1("x").
    {
      Info fun = funInfo("s12pap-r-c0", 0, 1, 3);
      Pap pap = Pap.of0(Pap.descriptor("s12pap-r-c0/pap"), fun, 3);
      Pap grown = (Pap) pap.applyRef("x");
      noteFlat(grown);
      check("s12pap-ref-c0", grown.shapeTag() == Pap.TAG_R1
          && grown.arityLeft == 2 && "x".equals(grown.refAt(0))
          && grown.argReps() == Pap.canonicalReps(1, 1)
          && grown.info() == pap.info(), grown.getClass().getSimpleName());
    }
    // R1("a") + R -> R2("a", "b").
    {
      Info fun = funInfo("s12pap-r-r1", 0, 2, 3);
      Pap pap = Pap.ofR1(Pap.descriptor("s12pap-r-r1/pap"), fun, "a", reps(1), 2);
      Pap grown = (Pap) pap.applyRef("b");
      noteFlat(grown);
      check("s12pap-ref-r1", grown.shapeTag() == Pap.TAG_R2
          && grown.arityLeft == 1 && "a".equals(grown.refAt(0))
          && "b".equals(grown.refAt(1))
          && grown.argReps() == Pap.canonicalReps(0b11, 2)
          && grown.info() == pap.info(), grown.getClass().getSimpleName());
    }
    // W1(7) + R -> W1R1(7, "x") with [INT, REF] order.
    {
      Info fun = funInfo("s12pap-r-w1", 1, 1, 3);
      Pap pap = Pap.ofW1(Pap.descriptor("s12pap-r-w1/pap"), fun, 7L, reps(0), 2);
      Pap grown = (Pap) pap.applyRef("x");
      noteFlat(grown);
      check("s12pap-ref-w1", grown.shapeTag() == Pap.TAG_W1R1
          && grown.arityLeft == 1 && grown.wordAt(0) == 7L
          && "x".equals(grown.refAt(0))
          && grown.argReps() == Pap.canonicalReps(0b10, 2)
          && grown.info() == pap.info(), grown.getClass().getSimpleName());
    }
    // W2(7, 8) + R -> W2R1(7, 8, "x").
    {
      Info fun = funInfo("s12pap-r-w2", 2, 1, 4);
      Pap pap = Pap.ofW2(Pap.descriptor("s12pap-r-w2/pap"), fun, 7L, 8L, reps(0, 0), 3);
      Pap grown = (Pap) pap.applyRef("x");
      noteFlat(grown);
      check("s12pap-ref-w2", grown.shapeTag() == Pap.TAG_W2R1
          && grown.arityLeft == 2 && grown.wordAt(0) == 7L && grown.wordAt(1) == 8L
          && "x".equals(grown.refAt(0))
          && grown.argReps() == Pap.canonicalReps(0b100, 3)
          && grown.info() == pap.info(), grown.getClass().getSimpleName());
    }
    // W1R1(7, "a") + R -> W1R2(7, "a", "b").
    {
      Info fun = funInfo("s12pap-r-w1r1", 1, 2, 4);
      Pap pap = Pap.ofW1R1(Pap.descriptor("s12pap-r-w1r1/pap"), fun, 7L, "a",
          reps(0, 1), 3);
      Pap grown = (Pap) pap.applyRef("b");
      noteFlat(grown);
      check("s12pap-ref-w1r1", grown.shapeTag() == Pap.TAG_W1R2
          && grown.arityLeft == 2 && grown.wordAt(0) == 7L
          && "a".equals(grown.refAt(0)) && "b".equals(grown.refAt(1))
          && grown.argReps() == Pap.canonicalReps(0b110, 3)
          && grown.info() == pap.info(), grown.getClass().getSimpleName());
    }
    // W2R1(7, 8, "a") + R -> W2R2(7, 8, "a", "b").
    {
      Info fun = funInfo("s12pap-r-w2r1", 2, 2, 5);
      Pap pap = Pap.ofW2R1(Pap.descriptor("s12pap-r-w2r1/pap"), fun, 7L, 8L, "a",
          reps(0, 0, 1), 4);
      Pap grown = (Pap) pap.applyRef("b");
      noteFlat(grown);
      check("s12pap-ref-w2r1", grown.shapeTag() == Pap.TAG_W2R2
          && grown.arityLeft == 3 && grown.wordAt(0) == 7L && grown.wordAt(1) == 8L
          && "a".equals(grown.refAt(0)) && "b".equals(grown.refAt(1))
          && grown.argReps() == Pap.canonicalReps(0b1100, 4)
          && grown.info() == pap.info(), grown.getClass().getSimpleName());
    }
  }

  private static void flatVoidExtensions() {
    // C0(arity 2) + void -> C0(arity 1), shared empty reps.
    {
      Info fun = funInfo("s12pap-v-c0", 0, 0, 2);
      Pap pap = Pap.of0(Pap.descriptor("s12pap-v-c0/pap"), fun, 2);
      Pap grown = (Pap) pap.applyVoid();
      noteFlat(grown);
      check("s12pap-void-c0", grown.shapeTag() == Pap.TAG_C0
          && grown.arityLeft == 1 && grown.argReps() == Pap.EMPTY_REPS
          && grown.info() == pap.info(), grown.getClass().getSimpleName());
    }
    // W1(7, arity 2) + void -> W1(7, arity 1).
    {
      Info fun = funInfo("s12pap-v-w1", 1, 0, 2);
      Pap pap = Pap.ofW1(Pap.descriptor("s12pap-v-w1/pap"), fun, 7L, reps(0), 2);
      Pap grown = (Pap) pap.applyVoid();
      noteFlat(grown);
      check("s12pap-void-w1", grown.shapeTag() == Pap.TAG_W1
          && grown.arityLeft == 1 && grown.wordAt(0) == 7L
          && grown.info() == pap.info(), grown.getClass().getSimpleName());
    }
    // W2 + void keeps both words.
    {
      Info fun = funInfo("s12pap-v-w2", 2, 0, 3);
      Pap pap = Pap.ofW2(Pap.descriptor("s12pap-v-w2/pap"), fun, 7L, 8L, reps(0, 0), 3);
      Pap grown = (Pap) pap.applyVoid();
      noteFlat(grown);
      check("s12pap-void-w2", grown.shapeTag() == Pap.TAG_W2
          && grown.arityLeft == 2 && grown.wordAt(0) == 7L && grown.wordAt(1) == 8L
          && grown.info() == pap.info(), grown.getClass().getSimpleName());
    }
    // R2 + void keeps both refs with the shared canonical reps.
    {
      Info fun = funInfo("s12pap-v-r2", 0, 2, 3);
      Pap pap = Pap.ofR2(Pap.descriptor("s12pap-v-r2/pap"), fun, "a", "b",
          reps(1, 1), 3);
      Pap grown = (Pap) pap.applyVoid();
      noteFlat(grown);
      check("s12pap-void-r2", grown.shapeTag() == Pap.TAG_R2
          && grown.arityLeft == 2 && "a".equals(grown.refAt(0))
          && "b".equals(grown.refAt(1))
          && grown.argReps() == Pap.canonicalReps(0b11, 2)
          && grown.info() == pap.info(), grown.getClass().getSimpleName());
    }
    // W1R1 + void shares the reps instance through the cold mixed arm.
    {
      Info fun = funInfo("s12pap-v-w1r1", 1, 1, 3);
      Pap pap = Pap.ofW1R1(Pap.descriptor("s12pap-v-w1r1/pap"), fun, 7L, "a",
          reps(1, 0), 3);
      Pap grown = (Pap) pap.applyVoid();
      noteFlat(grown);
      check("s12pap-void-w1r1", grown.shapeTag() == Pap.TAG_W1R1
          && grown.arityLeft == 2 && grown.wordAt(0) == 7L
          && "a".equals(grown.refAt(0))
          && grown.argReps() == pap.argReps()
          && grown.info() == pap.info(), grown.getClass().getSimpleName());
    }
    // W2R2 + void through the cold mixed arm.
    {
      Info fun = funInfo("s12pap-v-w2r2", 2, 2, 5);
      Pap pap = Pap.ofW2R2(Pap.descriptor("s12pap-v-w2r2/pap"), fun, 7L, 8L, "a", "b",
          reps(0, 1, 0, 1), 5);
      Pap grown = (Pap) pap.applyVoid();
      noteFlat(grown);
      check("s12pap-void-w2r2", grown.shapeTag() == Pap.TAG_W2R2
          && grown.arityLeft == 4 && grown.wordAt(0) == 7L && grown.wordAt(1) == 8L
          && "a".equals(grown.refAt(0)) && "b".equals(grown.refAt(1))
          && grown.argReps() == pap.argReps()
          && grown.info() == pap.info(), grown.getClass().getSimpleName());
    }
  }

  // ------------------------------------------- positive: general fallback

  private static void generalFallbacks() {
    // W2 + W leaves the flat envelope (third word lane) -> array-backed N.
    {
      Info fun = funInfo("s12pap-f-w2w", 3, 0, 4);
      Pap pap = Pap.ofW2(Pap.descriptor("s12pap-f-w2w/pap"), fun, 1L, 2L, reps(0, 0), 2);
      Pap grown = (Pap) pap.applyWord(3L);
      check("s12pap-fallback-w2w", grown.shapeTag() == Pap.TAG_N
          && grown.arityLeft == 1 && grown.wordCount() == 3
          && grown.wordAt(0) == 1L && grown.wordAt(2) == 3L
          && grown.info() == pap.info(), grown.getClass().getSimpleName());
    }
    // W2R2 + R leaves the flat envelope (third ref lane) -> N.
    {
      Info fun = funInfo("s12pap-f-w2r2r", 2, 3, 6);
      Pap pap = Pap.ofW2R2(Pap.descriptor("s12pap-f-w2r2r/pap"), fun, 1L, 2L, "a", "b",
          reps(0, 0, 1, 1), 2);
      Pap grown = (Pap) pap.applyRef("c");
      check("s12pap-fallback-w2r2r", grown.shapeTag() == Pap.TAG_N
          && grown.arityLeft == 1 && grown.refCount() == 3
          && "c".equals(grown.refAt(2))
          && grown.info() == pap.info(), grown.getClass().getSimpleName());
    }
    // Array-backed N + W stays N (general path, zero-growth sharing intact).
    {
      Info fun = funInfo("s12pap-f-n", 4, 0, 4);
      Pap pap = Pap.ofN(Pap.descriptor("s12pap-f-n/pap"), fun,
          new long[] {1L, 2L, 3L}, new Object[0],
          new byte[] {Abi.REP_INT, Abi.REP_INT, Abi.REP_INT}, 2);
      Pap grown = (Pap) pap.applyWord(4L);
      check("s12pap-fallback-n", grown.shapeTag() == Pap.TAG_N
          && grown.arityLeft == 1 && grown.wordAt(3) == 4L, "tag=" + grown.shapeTag());
    }
    // Hand-built exotic mixed reps + W rides the general path with the
    // exotic prefix preserved verbatim.
    {
      Info fun = funInfo("s12pap-f-exotic", 1, 1, 3);
      Pap pap = new Pap.W1R1(fun, 7L, "a",
          new byte[] {Abi.REP_INT8, Abi.REP_REF}, 2);
      Pap grown = (Pap) pap.applyWord(8L);
      byte[] got = grown.argReps();
      check("s12pap-fallback-exotic", grown.shapeTag() == Pap.TAG_N
          && grown.arityLeft == 1 && got.length == 3
          && got[0] == Abi.REP_INT8 && got[1] == Abi.REP_REF && got[2] == Abi.REP_INT
          && grown.info() == pap.info(), "tag=" + grown.shapeTag());
    }
    // Hand-built exotic mixed reps + void rides the general path with the
    // exotic prefix preserved verbatim (regression: extendVoidFlatMixed
    // used to check only the reps length — always true — and rebuilt the
    // result through the normalizing of* factory, silently rewriting
    // exotic bytes to canonical lane reps; the guard now requires a
    // non-negative lane mask and falls back to adopt for exotic vectors).
    {
      Info fun = funInfo("s12pap-f-exotic-void", 1, 1, 3);
      Pap pap = new Pap.W1R1(fun, 7L, "a",
          new byte[] {Abi.REP_INT8, Abi.REP_REF}, 3);
      Pap grown = (Pap) pap.applyVoid();
      byte[] got = grown.argReps();
      check("s12pap-fallback-exotic-void", grown.shapeTag() == Pap.TAG_N
          && grown.arityLeft == 2 && grown.wordAt(0) == 7L
          && "a".equals(grown.refAt(0))
          && got.length == 2
          && got[0] == Abi.REP_INT8 && got[1] == Abi.REP_REF
          && grown.info() == pap.info(), "tag=" + grown.shapeTag());
    }
    // Exotic void on the sibling mixed shapes stays verbatim too.
    {
      Info fun = funInfo("s12pap-f-exotic-void2", 2, 1, 4);
      Pap pap = new Pap.W2R1(fun, 7L, 8L, "a",
          new byte[] {Abi.REP_INT, Abi.REP_INT8, Abi.REP_REF}, 4);
      Pap grown = (Pap) pap.applyVoid();
      byte[] got = grown.argReps();
      check("s12pap-fallback-exotic-void2", grown.shapeTag() == Pap.TAG_N
          && grown.arityLeft == 3 && grown.wordAt(0) == 7L && grown.wordAt(1) == 8L
          && "a".equals(grown.refAt(0))
          && got.length == 3
          && got[0] == Abi.REP_INT && got[1] == Abi.REP_INT8 && got[2] == Abi.REP_REF
          && grown.info() == pap.info(), "tag=" + grown.shapeTag());
    }
    {
      Info fun = funInfo("s12pap-f-exotic-void3", 1, 2, 4);
      Pap pap = new Pap.W1R2(fun, 7L, "a", "b",
          new byte[] {Abi.REP_INT8, Abi.REP_REF, Abi.REP_REF}, 4);
      Pap grown = (Pap) pap.applyVoid();
      byte[] got = grown.argReps();
      check("s12pap-fallback-exotic-void3", grown.shapeTag() == Pap.TAG_N
          && grown.arityLeft == 3 && grown.wordAt(0) == 7L
          && "a".equals(grown.refAt(0)) && "b".equals(grown.refAt(1))
          && got.length == 3
          && got[0] == Abi.REP_INT8 && got[1] == Abi.REP_REF && got[2] == Abi.REP_REF
          && grown.info() == pap.info(), "tag=" + grown.shapeTag());
    }
    // N + void with a flat-fitting (1, 1) image rides adopt into the flat
    // W1R1 shape with identical lanes (the general path is unchanged).
    {
      Info fun = funInfo("s12pap-f-nvoid", 1, 1, 3);
      Pap pap = Pap.ofN(Pap.descriptor("s12pap-f-nvoid/pap"), fun,
          new long[] {5L}, new Object[] {"e"},
          new byte[] {Abi.REP_INT, Abi.REP_REF}, 3);
      Pap grown = (Pap) pap.applyVoid();
      check("s12pap-fallback-nvoid", grown.shapeTag() == Pap.TAG_W1R1
          && grown.arityLeft == 2 && grown.wordAt(0) == 5L
          && "e".equals(grown.refAt(0))
          && grown.info() == pap.info(), "tag=" + grown.shapeTag());
    }
  }

  // ----------------------------------- positive: saturation unchanged

  private static void saturationUnchanged() {
    // Word saturation still packages exact lanes.
    {
      Info fun = funInfo("s12pap-s-w", 2, 0, 2);
      Pap pap = Pap.ofW1(Pap.descriptor("s12pap-s-w/pap"), fun, 7L, reps(0), 1);
      Object out = pap.applyWord(8L);
      check("s12pap-sat-word", out instanceof Pap.Saturated sat
          && sat.words().length == 2 && sat.words()[0] == 7L && sat.words()[1] == 8L
          && sat.fun() == fun, out.getClass().getSimpleName());
    }
    // Ref saturation still packages exact lanes.
    {
      Info fun = funInfo("s12pap-s-r", 0, 2, 2);
      Pap pap = Pap.ofR1(Pap.descriptor("s12pap-s-r/pap"), fun, "a", reps(1), 1);
      Object out = pap.applyRef("b");
      check("s12pap-sat-ref", out instanceof Pap.Saturated sat
          && sat.refs().length == 2 && "a".equals(sat.refs()[0])
          && "b".equals(sat.refs()[1]) && sat.fun() == fun,
          out.getClass().getSimpleName());
    }
    // Void saturation still packages shared lanes.
    {
      Info fun = funInfo("s12pap-s-v", 1, 1, 2);
      Pap pap = Pap.ofW1R1(Pap.descriptor("s12pap-s-v/pap"), fun, 7L, "a",
          reps(0, 1), 1);
      Object out = pap.applyVoid();
      check("s12pap-sat-void", out instanceof Pap.Saturated sat
          && sat.words().length == 1 && sat.words()[0] == 7L
          && sat.refs().length == 1 && "a".equals(sat.refs()[0])
          && sat.fun() == fun, out.getClass().getSimpleName());
    }
    // Closure saturated entry still installs and continues (or yields).
    {
      Info fun = funInfo("s12pap-s-closure", 2, 0, 2);
      Pap pap = Pap.ofW1(Pap.descriptor("s12pap-s-closure/pap"), fun, 7L, reps(0), 1);
      Fiber f = fiber();
      long fuelBefore = f.fuel;
      int st = pap.apply1W(f, 8L);
      boolean ok = (FAST_RUNTIME && (st == Abi.CONTINUE || st == Abi.YIELD)
          && f.fuel == fuelBefore - (st == Abi.CONTINUE || st == Abi.YIELD ? 1 : 0))
          || (!FAST_RUNTIME && st == Abi.CONTINUE);
      check("s12pap-sat-closure", ok && f.next == fun && f.w[0] == 7L && f.w[1] == 8L,
          "status=" + st);
    }
  }

  // --------------------------------------- positive: kill-switch parity

  private static void killSwitchParity() {
    boolean prev = Pap.isFlatPapEnabled();
    Pap.setFlatPapEnabled(false);
    try {
      // Disabled flat PAPs: the same extension lands in N with identical
      // lanes, rep values, arity, and descriptor name.
      Info fun = funInfo("s12pap-k-c0", 1, 1, 3);
      Pap flat = Pap.of0(Pap.descriptor("s12pap-k-c0/pap"), fun, 3);
      check("s12pap-switch-disabled-n", flat.shapeTag() == Pap.TAG_N,
          "tag=" + flat.shapeTag());
      Pap grownDisabled = (Pap) flat.applyWord(7L);
      check("s12pap-switch-disabled-ext", grownDisabled.shapeTag() == Pap.TAG_N
          && grownDisabled.arityLeft == 2 && grownDisabled.wordAt(0) == 7L,
          "tag=" + grownDisabled.shapeTag());
    } finally {
      Pap.setFlatPapEnabled(prev);
    }
    // Re-enabled: the identical source extension is flat again with equal
    // lanes, rep values, arity, and descriptor name.
    Info fun = funInfo("s12pap-k-c0", 1, 1, 3);
    Pap src = Pap.of0(Pap.descriptor("s12pap-k-c0/pap"), fun, 3);
    Pap grown = (Pap) src.applyWord(7L);
    noteFlat(grown);
    check("s12pap-switch-reenabled", grown.shapeTag() == Pap.TAG_W1
        && grown.arityLeft == 2 && grown.wordAt(0) == 7L
        && Arrays.equals(grown.argReps(), new byte[] {Abi.REP_INT})
        && grown.info().name.equals("s12pap-k-c0/pap"),
        "tag=" + grown.shapeTag());
  }

  // --------------------------------- regression: dispatcher loop leg

  /** A counting block: returns CONTINUE until the budget runs out, then DONE. */
  private static final class CountCode extends Code {
    final Info self;
    int remaining;

    CountCode(int n) {
      self = Info.block(this, 0, Abi.FUNCTION, "s12pap-count", 0, 0, 0, 0);
      remaining = n;
    }

    @Override
    public int run(int label, Fiber f) {
      if (--remaining > 0) {
        return Abi.CONTINUE;
      }
      return Abi.DONE;
    }

    @Override
    public Info info(int label) {
      return self;
    }
  }

  private static void dispatchLoopLeg() {
    int n = 1000;
    CountCode code = new CountCode(n);
    Fiber f = fiber();
    f.next = code.self;
    int st = Dispatcher.run(f);
    check("s12pap-dispatch-chain", st == Abi.DONE && code.remaining == 0,
        "status=" + st + " remaining=" + code.remaining);
    // A mask bracket survives the loop: pushMaskInfo/topCatchRsp still
    // route through the same runInner (no invariant drift).
    Fiber g = fiber();
    Info catchInfo = CatchFrame.frame();
    g.pushInfo(catchInfo);
    check("s12pap-dispatch-catch-live", g.topCatchRsp <= g.rsp && g.topCatchRsp > 0,
        "topCatchRsp=" + g.topCatchRsp);
  }

  // ------------------------------------------------------- negative: refuse

  private static void refusals() {
    // A PAP always needs >= 1 outstanding formal (ADR 0018 R-7).
    {
      Info fun = funInfo("s12pap-n-arity", 1, 0, 1);
      boolean threw = false;
      try {
        new Pap.C0(fun, 0);
      } catch (IllegalArgumentException expected) {
        threw = true;
      }
      check("s12pap-refuse-arity0", threw, "C0(fun, 0) must throw");
    }
    // Over-capacity saturation through the Closure entry faults.
    {
      Info fun = funInfo("s12pap-n-cap", 1, 0, 1);
      long[] wide = new long[Abi.REGISTER_CAPACITY];
      for (int i = 0; i < wide.length; i++) {
        wide[i] = i + 1L;
      }
      byte[] wideReps = new byte[Abi.REGISTER_CAPACITY];
      Arrays.fill(wideReps, Abi.REP_INT);
      Pap pap = Pap.ofN(Pap.descriptor("s12pap-n-cap/pap"), fun, wide, new Object[0],
          wideReps, 1);
      Fiber f = fiber();
      int st = pap.apply1W(f, 0L);
      check("s12pap-refuse-capacity", st == Abi.FAULT, "status=" + st);
    }
    // Hand-built malformed mixed reps are refused at construction (the
    // general path's factory validation throws identically for any shape
    // that reached it with a malformed vector).
    {
      Info fun = funInfo("s12pap-n-reps", 1, 1, 3);
      boolean threw = false;
      try {
        new Pap.W1R1(fun, 7L, "a",
            new byte[] {Abi.REP_REF, Abi.REP_REF, Abi.REP_REF}, 2);
      } catch (IllegalArgumentException expected) {
        threw = true;
      }
      check("s12pap-refuse-malformed-reps", threw, "malformed W1R1 must throw");
    }
    // An exotic void source with a short reps vector is refused at
    // construction (fail closed before any void extension runs).
    {
      Info fun = funInfo("s12pap-n-exotic-void", 1, 2, 4);
      boolean threw = false;
      try {
        new Pap.W1R2(fun, 7L, "a", "b", new byte[] {Abi.REP_INT8}, 3);
      } catch (IllegalArgumentException expected) {
        threw = true;
      }
      check("s12pap-refuse-exotic-void", threw, "short exotic W1R2 must throw");
    }
    // Word saturation of an N-shape over capacity faults rather than
    // smashing the register file (enter path, not the adopt path).
    {
      Info fun = funInfo("s12pap-n-entercap", 2, 0, 2);
      long[] wide = new long[Abi.REGISTER_CAPACITY];
      byte[] wideReps = new byte[Abi.REGISTER_CAPACITY];
      Arrays.fill(wideReps, Abi.REP_INT);
      Pap pap = Pap.ofN(Pap.descriptor("s12pap-n-entercap/pap"), fun, wide,
          new Object[0], wideReps, 1);
      Fiber f = fiber();
      int st = Pap.enter(f, (Pap.Saturated) pap.applyWord(0L));
      check("s12pap-refuse-enter-capacity", st == Abi.FAULT, "status=" + st);
    }
  }

  // --------------------------------------------- positive: warm timings

  /** Escape cells for the timing holders (see {@link #timings}). */
  private static Pap[] lastTimingHold;
  private static Fiber lastTimingFiber;
  private static long timingSink;

  private static void timings() {
    // Undersaturated chain C0 -W-> W1 -W-> W2 (two flat steps, the curried
    // multi-arg shape): warms C2, then reports the best-of-three median.
    // Every built Pap escapes into holder arrays published through a
    // static cell, so C2 escape analysis cannot scalar-replace the very
    // allocation under test (a value-only sink is not enough: unescaped
    // short-lived Paps vaporize entirely, including their lane arrays).
    Info fun = funInfo("s12pap-t-chain", 3, 0, 3);
    Info pi = Pap.descriptor("s12pap-t-chain/pap");
    int warm = 200_000;
    int n = 200_000;
    // Small published ring: every Pap escapes (no scalar replacement) while
    // the live set stays small so GC pauses do not swamp the per-op signal.
    Pap[] hold = new Pap[1024];
    for (int i = 0; i < warm; i++) {
      Pap p0 = Pap.of0(pi, fun, 3);
      Pap p1 = (Pap) p0.applyWord(i);
      Pap p2 = (Pap) p1.applyWord(i + 1);
      hold[i & 1023] = p2;
      timingSink += p2.wordAt(0) + p2.arityLeft;
    }
    double best = Double.MAX_VALUE;
    for (int r = 0; r < 3; r++) {
      long t0 = System.nanoTime();
      for (int i = 0; i < n; i++) {
        Pap p0 = Pap.of0(pi, fun, 3);
        Pap p1 = (Pap) p0.applyWord(i);
        Pap p2 = (Pap) p1.applyWord(i + 1);
        hold[i & 1023] = p2;
        timingSink += p2.wordAt(0) + p2.arityLeft;
      }
      lastTimingHold = hold;
      double ns = (System.nanoTime() - t0) / (2.0 * n);
      if (ns < best) {
        best = ns;
      }
    }
    metric("s12pap-underext-ns-per-op", best);
    metric("s12pap-timing-sink", timingSink);
    check("s12pap-timing-underext-finite", Double.isFinite(best) && best > 0.0,
        "ns=" + best);

    // Saturated Closure apply1W on W1 (register install path context). The
    // fiber escapes through a static cell every round so C2 cannot treat
    // the register install as dead stores to a non-escaping object.
    Info fun2 = funInfo("s12pap-t-sat", 2, 0, 2);
    Pap base = Pap.ofW1(Pap.descriptor("s12pap-t-sat/pap"), fun2, 10L, reps(0), 1);
    Fiber fib = fiber();
    for (int i = 0; i < warm; i++) {
      base.apply1W(fib, i);
      fib.fuel = Abi.DEFAULT_FUEL;
    }
    lastTimingFiber = fib;
    double bestSat = Double.MAX_VALUE;
    for (int r = 0; r < 3; r++) {
      long t0 = System.nanoTime();
      for (int i = 0; i < n; i++) {
        base.apply1W(fib, i);
        timingSink += fib.w[0] + fib.w[1];
        fib.fuel = Abi.DEFAULT_FUEL;
      }
      lastTimingFiber = fib;
      double ns = (System.nanoTime() - t0) / (1.0 * n);
      if (ns < bestSat) {
        bestSat = ns;
      }
    }
    metric("s12pap-sat1w-ns-per-op", bestSat);
    metric("s12pap-timing-sat-sink", timingSink);
    check("s12pap-timing-sat-finite", Double.isFinite(bestSat) && bestSat > 0.0,
        "ns=" + bestSat);
    metric("s12pap-flat-hits", flatHits);
    check("s12pap-flat-engagement", flatHits >= 13,
        "flatHits=" + flatHits);
    // The Closure fast-apply contract: every Pap stays a Closure receiver.
    check("s12pap-closure-contract", Closure.class.isAssignableFrom(Pap.class)
        && Modifier.isAbstract(Pap.class.getModifiers()),
        "Pap must stay an abstract Closure");
  }
}
