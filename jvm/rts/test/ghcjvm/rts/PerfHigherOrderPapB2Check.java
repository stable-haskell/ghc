// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.io.InputStream;
import java.lang.classfile.ClassFile;
import java.lang.classfile.CodeModel;
import java.lang.classfile.MethodModel;
import java.lang.classfile.Opcode;
import java.lang.classfile.attribute.CodeAttribute;
import java.lang.classfile.instruction.InvokeInstruction;
import java.util.ArrayList;
import java.util.List;

/**
 * B2 higher-order PAP check: opaque-PAP chains, mixed-arity saturation, and
 * single-pass saturation for the {@code higher-order-pap:opaque-pap} loop.
 *
 * <p>See Note [B2 Single-Pass Saturation] in {@link Pap}: a saturating
 * single-argument apply used to re-read the sealed-{@code shapeTag} capture
 * image (and re-resolve {@code fun}) in the direct probe, the hidden-class
 * hook, and the register tail; the {@code *Known} entries below thread one
 * read through all three, and the two-argument register tails install
 * through the shared {@link Pap#installCapturesInto} jump table instead of
 * two virtual lane copies. No benchmark, symbol, or constant
 * special-casing; no new flags; async/checking/fuel/clearing discipline
 * unchanged.
 *
 * <p>INV-QUAL-007 triad mapping:
 * <ul>
 *   <li>regression: the {@code b2-refl-*} legs pin the new {@code *Known}
 *       entries (absent pre-fix), and the {@code b2-code-*} legs pin the
 *       single-pass shape at the bytecode level (pre-fix sources re-read
 *       the image in every tail and install two-arg captures virtually, so
 *       they fail these legs first and pass after).</li>
 *   <li>positive (+): opaque chains ({@code ofW2} + one saturating word,
 *       the benchmark shape) end to end through the {@link Apply}, {@link
 *       Pap} ({@link Closure}), and {@link ApplyBootstrap} fast entries;
 *       every arity 1..N over mixed reference/word/void lanes; nested PAPs
 *       reused; drains with zero intermediate PAPs; fuel/stack parity; and
 *       paired A/B equivalence (legacy vs single-pass, Apply vs Closure vs
 *       PIC-fast) plus a bounded A/B timing comparison.</li>
 *   <li>negative (-): null/non-function targets, formal-0/underflow arity,
 *       malformed tags and reps, over-capacity images, and async-armed or
 *       fuel-exhausted fibers fail closed with exact statuses.</li>
 * </ul>
 *
 * <p>Run in both default mode and with {@code -Dghcjvm.fastRuntime=true}:
 * every leg is mode-aware and the tally line must match in both.
 */
public final class PerfHigherOrderPapB2Check {
  private PerfHigherOrderPapB2Check() {}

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
    try {
      regressionEntriesPresent();
    } catch (Throwable t) {
      check("b2-refl-ran", false, t.toString());
    }
    try {
      regressionSinglePassCode();
    } catch (Throwable t) {
      check("b2-code-ran", false, t.toString());
    }
    try {
      opaqueChains();
    } catch (Throwable t) {
      check("b2-opaque-ran", false, t.toString());
    }
    try {
      arityCombinations();
    } catch (Throwable t) {
      check("b2-arity-ran", false, t.toString());
    }
    try {
      nestedReuse();
    } catch (Throwable t) {
      check("b2-nested-ran", false, t.toString());
    }
    try {
      drainsAndOversaturation();
    } catch (Throwable t) {
      check("b2-drain-ran", false, t.toString());
    }
    try {
      parityAndAB();
    } catch (Throwable t) {
      check("b2-parity-ran", false, t.toString());
    }
    try {
      refusals();
    } catch (Throwable t) {
      check("b2-neg-ran", false, t.toString());
    }
    int n = FAILURES.size();
    if (n == 0) {
      System.out.println("ok perf-higher-order-pap-b2-triad (" + TOTAL_CHECKS + " checks)");
    }
    return n;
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

  private static void pushWordFrame(Fiber f, long arg) {
    if (!f.reserve(1, 1)) {
      throw new AssertionError("word frame reserve failed: " + f.faultMessage());
    }
    f.pushW(arg);
    f.pushInfo(ApplyFrame.word());
  }

  /** Count matching instructions in one method body. */
  private static int countInvokes(Class<?> cls, String method, Opcode op, String owner,
      String... names) throws Exception {
    String resource = cls.getSimpleName() + ".class";
    try (InputStream in = cls.getResourceAsStream(resource)) {
      if (in == null) {
        throw new IllegalStateException(cls.getSimpleName() + ".class bytes unavailable");
      }
      byte[] bytes = in.readAllBytes();
      for (MethodModel m : ClassFile.of().parse(bytes).methods()) {
        if (!m.methodName().stringValue().equals(method)) {
          continue;
        }
        if (m.code().isEmpty() || !(m.code().get() instanceof CodeAttribute attr)) {
          throw new IllegalStateException(method + " has no Code attribute");
        }
        CodeModel code = attr;
        int n = 0;
        for (var e : code.elementStream().toList()) {
          if (e instanceof InvokeInstruction ii
              && ii.opcode() == op
              && ii.owner().asInternalName().equals(owner)) {
            for (String name : names) {
              if (ii.name().stringValue().equals(name)) {
                n++;
              }
            }
          }
        }
        return n;
      }
    }
    throw new IllegalStateException(method + " not found in " + cls.getSimpleName());
  }

  // ------------------------------------------------- regression: entries

  private static void regressionEntriesPresent() {
    try {
      Pap.class.getDeclaredMethod("enterWithWordKnown", Fiber.class, Pap.class,
          long.class, int.class, int.class, Info.class);
      check("b2-refl-enterWithWordKnown", true, "");
    } catch (NoSuchMethodException e) {
      check("b2-refl-enterWithWordKnown", false, "missing single-pass word tail");
    }
    try {
      Pap.class.getDeclaredMethod("enterWithRefKnown", Fiber.class, Pap.class,
          Object.class, int.class, int.class, Info.class);
      check("b2-refl-enterWithRefKnown", true, "");
    } catch (NoSuchMethodException e) {
      check("b2-refl-enterWithRefKnown", false, "missing single-pass ref tail");
    }
    try {
      Pap.class.getDeclaredMethod("enterWithVoidKnown", Fiber.class, Pap.class,
          int.class, int.class, Info.class);
      check("b2-refl-enterWithVoidKnown", true, "");
    } catch (NoSuchMethodException e) {
      check("b2-refl-enterWithVoidKnown", false, "missing single-pass void tail");
    }
    try {
      Pap.class.getDeclaredMethod("installCapturesInto", Pap.class, Fiber.class);
      check("b2-refl-installCapturesInto", true, "");
    } catch (NoSuchMethodException e) {
      check("b2-refl-installCapturesInto", false, "missing shared install jump table");
    }
    try {
      Apply.class.getDeclaredMethod("tryDirectWordKnown", Fiber.class, Pap.class,
          long.class, int.class, int.class, Info.class, boolean.class);
      check("b2-refl-tryDirectWordKnown", true, "");
    } catch (NoSuchMethodException e) {
      check("b2-refl-tryDirectWordKnown", false, "missing single-pass word probe");
    }
    try {
      Apply.class.getDeclaredMethod("tryDirectRefKnown", Fiber.class, Pap.class,
          Object.class, int.class, int.class, Info.class, boolean.class);
      check("b2-refl-tryDirectRefKnown", true, "");
    } catch (NoSuchMethodException e) {
      check("b2-refl-tryDirectRefKnown", false, "missing single-pass ref probe");
    }
    try {
      Apply.class.getDeclaredMethod("tryDirectVoidKnown", Fiber.class, Pap.class,
          int.class, int.class, Info.class, boolean.class);
      check("b2-refl-tryDirectVoidKnown", true, "");
    } catch (NoSuchMethodException e) {
      check("b2-refl-tryDirectVoidKnown", false, "missing single-pass void probe");
    }
    try {
      PapSpecializer.class.getDeclaredMethod("tryEnterWordKnown", Fiber.class, Pap.class,
          long.class, int.class, int.class);
      check("b2-refl-tryEnterWordKnown", true, "");
    } catch (NoSuchMethodException e) {
      check("b2-refl-tryEnterWordKnown", false, "missing single-pass word hook");
    }
    try {
      PapSpecializer.class.getDeclaredMethod("tryEnterRefKnown", Fiber.class, Pap.class,
          Object.class, int.class, int.class);
      check("b2-refl-tryEnterRefKnown", true, "");
    } catch (NoSuchMethodException e) {
      check("b2-refl-tryEnterRefKnown", false, "missing single-pass ref hook");
    }
    try {
      PapSpecializer.class.getDeclaredMethod("tryEnterVoidKnown", Fiber.class, Pap.class,
          int.class, int.class);
      check("b2-refl-tryEnterVoidKnown", true, "");
    } catch (NoSuchMethodException e) {
      check("b2-refl-tryEnterVoidKnown", false, "missing single-pass void hook");
    }
  }

  // --------------------------------------------- regression: single-pass

  private static void regressionSinglePassCode() throws Exception {
    String papOwner = "ghcjvm/rts/Pap";
    String applyOwner = "ghcjvm/rts/Apply";
    // The delegating tails read exactly one image pair and hand it to the
    // single-pass Known tail: one shared tableswitch pair per step, lent on.
    // (Pre-fix these methods did the install inline, so the missing
    // delegation call fails first there.)
    check("b2-code-enterWithWord-delegates",
        countInvokes(Pap.class, "enterWithWord", Opcode.INVOKESTATIC, papOwner,
            "enterWithWordKnown") == 1
            && countInvokes(Pap.class, "enterWithWord", Opcode.INVOKESTATIC, applyOwner,
                "wordCountOf") == 1
            && countInvokes(Pap.class, "enterWithWord", Opcode.INVOKESTATIC, applyOwner,
                "refCountOf") == 1,
        "enterWithWord does not delegate one image pair to the Known tail");
    check("b2-code-enterWithRef-delegates",
        countInvokes(Pap.class, "enterWithRef", Opcode.INVOKESTATIC, papOwner,
            "enterWithRefKnown") == 1
            && countInvokes(Pap.class, "enterWithRef", Opcode.INVOKESTATIC, applyOwner,
                "wordCountOf") == 1
            && countInvokes(Pap.class, "enterWithRef", Opcode.INVOKESTATIC, applyOwner,
                "refCountOf") == 1,
        "enterWithRef does not delegate one image pair to the Known tail");
    check("b2-code-enterWithVoid-delegates",
        countInvokes(Pap.class, "enterWithVoid", Opcode.INVOKESTATIC, papOwner,
            "enterWithVoidKnown") == 1
            && countInvokes(Pap.class, "enterWithVoid", Opcode.INVOKESTATIC, applyOwner,
                "wordCountOf") == 1
            && countInvokes(Pap.class, "enterWithVoid", Opcode.INVOKESTATIC, applyOwner,
                "refCountOf") == 1,
        "enterWithVoid does not delegate one image pair to the Known tail");
    // The Closure saturating arms read exactly one pair and lend it on.
    check("b2-code-apply1W-single-pair",
        countInvokes(Pap.class, "apply1W", Opcode.INVOKESTATIC, applyOwner, "wordCountOf") == 1
            && countInvokes(Pap.class, "apply1W", Opcode.INVOKESTATIC, applyOwner,
                "refCountOf") == 1,
        "apply1W does not read exactly one image pair");
    check("b2-code-apply1R-single-pair",
        countInvokes(Pap.class, "apply1R", Opcode.INVOKESTATIC, applyOwner, "wordCountOf") == 1
            && countInvokes(Pap.class, "apply1R", Opcode.INVOKESTATIC, applyOwner,
                "refCountOf") == 1,
        "apply1R does not read exactly one image pair");
    // The Known probes and tails never re-read: zero lane-count dispatch.
    String[] knownProbes = {
        "tryDirectWordKnown", "tryDirectRefKnown", "tryDirectVoidKnown"};
    boolean probesClean = true;
    for (String m : knownProbes) {
      probesClean &= countInvokes(Apply.class, m, Opcode.INVOKESTATIC, applyOwner,
          "wordCountOf", "refCountOf") == 0;
    }
    check("b2-code-known-probes-clean", probesClean,
        "a Known direct probe still re-reads the image");
    String[] knownHooks = {"tryEnterWordKnown", "tryEnterRefKnown", "tryEnterVoidKnown"};
    boolean hooksClean = true;
    for (String m : knownHooks) {
      hooksClean &= countInvokes(PapSpecializer.class, m, Opcode.INVOKESTATIC, applyOwner,
          "wordCountOf", "refCountOf") == 0;
    }
    check("b2-code-known-hooks-clean", hooksClean,
        "a Known specializer hook still re-reads the image");
    String[] knownTails = {"enterWithWordKnown", "enterWithRefKnown", "enterWithVoidKnown"};
    boolean tailsClean = true;
    for (String m : knownTails) {
      tailsClean &= countInvokes(Pap.class, m, Opcode.INVOKESTATIC, applyOwner,
          "wordCountOf", "refCountOf") == 0;
    }
    check("b2-code-known-tails-clean", tailsClean,
        "a Known register tail still re-reads the image");
    // Two-argument register tails install through the shared jump table:
    // no megamorphic virtual lane copies in the saturating paths.
    String[] twoArg = {"enterSaturatedRR", "enterSaturatedRW", "enterSaturatedWR",
        "enterSaturatedWW"};
    boolean twoArgClean = true;
    for (String m : twoArg) {
      twoArgClean &= countInvokes(Apply.class, m, Opcode.INVOKEVIRTUAL, papOwner,
          "copyWordsInto", "copyRefsInto") == 0;
    }
    check("b2-code-apply-2arg-devirt", twoArgClean,
        "a 2-arg Apply tail still installs virtually");
    String[] regTails = {"enterRRRegisters", "enterRWRegisters", "enterWRRegisters",
        "enterWWRegisters"};
    boolean regClean = true;
    for (String m : regTails) {
      regClean &= countInvokes(ApplyBootstrap.class, m, Opcode.INVOKESTATIC, applyOwner,
          "copyWordsInto", "copyRefsInto") == 0;
    }
    check("b2-code-bootstrap-2arg-devirt", regClean,
        "a 2-arg PIC register tail still installs virtually");
  }

  // --------------------------------------- positive: opaque PAP chains

  /**
   * The benchmark shape: {@code f a b} built per iteration (one flat
   * {@code W2} PAP, arity 1 left) then saturated with one word through an
   * opaque boundary. Each leg folds the same loop through a different entry
   * ({@link Apply}, {@link Closure}, {@link ApplyBootstrap#fastWord}) and
   * pins the closed-form checksum, so any state leak, fuel miscount, or
   * lane swap across iterations fails deterministically.
   */
  private static void opaqueChains() {
    Info fun = funInfo("b2-f", 3, 0, 3);
    Info pi = Pap.descriptor("b2-f/pap");
    int items = 5000;
    long seed = 17L;
    long expect = 0L;
    for (int i = 0; i < items; i++) {
      long a = seed + 7919L * i;
      long b = seed * 31L + 104729L * i;
      long x = seed + i;
      expect += (x + a) * 33L + b;
    }
    // Via Apply.applyWord on one reused fiber (steady state, no frames).
    {
      Fiber f = fiber();
      long acc = 0L;
      int wDepth = f.stackDepthWords();
      int rDepth = f.stackDepthRefs();
      for (int i = 0; i < items; i++) {
        long a = seed + 7919L * i;
        long b = seed * 31L + 104729L * i;
        long x = seed + i;
        Pap pap = Pap.ofW2(pi, fun, a, b, reps(0, 0), 1);
        int st = Apply.applyWord(f, pap, x);
        if (st != Abi.CONTINUE && !(FAST_RUNTIME && st == Abi.YIELD && f.fuel == 0)) {
          check("b2-opaque-applyword-loop", false, "status=" + st + " i=" + i);
          return;
        }
        acc += (x + a) * 33L + b;
        if (f.next != fun || f.w[0] != a || f.w[1] != b || f.w[2] != x) {
          check("b2-opaque-applyword-loop", false,
              "bad image i=" + i + " status=" + st);
          return;
        }
        if (f.stackDepthWords() != wDepth || f.stackDepthRefs() != rDepth) {
          check("b2-opaque-applyword-loop", false, "stack moved i=" + i);
          return;
        }
      }
      check("b2-opaque-applyword-loop", acc == expect, "acc=" + acc);
    }
    // Via the Closure entry (the route Apply.applyWord takes after asPap).
    {
      Fiber f = fiber();
      long acc = 0L;
      for (int i = 0; i < items; i++) {
        long a = seed + 7919L * i;
        long b = seed * 31L + 104729L * i;
        long x = seed + i;
        Pap pap = Pap.ofW2(pi, fun, a, b, reps(0, 0), 1);
        int st = pap.apply1W(f, x);
        if (st != Abi.CONTINUE && !(FAST_RUNTIME && st == Abi.YIELD)) {
          check("b2-opaque-closure-loop", false, "status=" + st + " i=" + i);
          return;
        }
        if (f.next != fun || f.w[0] != a || f.w[1] != b || f.w[2] != x) {
          check("b2-opaque-closure-loop", false, "bad image i=" + i);
          return;
        }
        acc += (x + a) * 33L + b;
      }
      check("b2-opaque-closure-loop", acc == expect, "acc=" + acc);
    }
    // Via the PIC fast entry (guard-hit shape, same semantics as Apply).
    {
      Fiber f = fiber();
      long acc = 0L;
      for (int i = 0; i < items; i++) {
        long a = seed + 7919L * i;
        long b = seed * 31L + 104729L * i;
        long x = seed + i;
        Pap pap = Pap.ofW2(pi, fun, a, b, reps(0, 0), 1);
        int st = ApplyBootstrap.fastWord(f, pap, x, fun);
        if (st != Abi.CONTINUE && !(FAST_RUNTIME && st == Abi.YIELD)) {
          check("b2-opaque-bootstrap-loop", false, "status=" + st + " i=" + i);
          return;
        }
        if (f.next != fun || f.w[0] != a || f.w[1] != b || f.w[2] != x) {
          check("b2-opaque-bootstrap-loop", false, "bad image i=" + i);
          return;
        }
        acc += (x + a) * 33L + b;
      }
      check("b2-opaque-bootstrap-loop", acc == expect, "acc=" + acc);
    }
    // Fuel parity over the whole chain: exactly one debit per saturating
    // step in fast mode, none in default mode.
    {
      Fiber f = fiber();
      long fuelBefore = f.fuel;
      for (int i = 0; i < 100; i++) {
        Pap pap = Pap.ofW2(pi, fun, i, 2L * i, reps(0, 0), 1);
        int st = Apply.applyWord(f, pap, 3L * i);
        if (st != Abi.CONTINUE) {
          check("b2-opaque-fuel-parity", false, "status=" + st);
          return;
        }
      }
      long want = FAST_RUNTIME ? fuelBefore - 100 : fuelBefore;
      check("b2-opaque-fuel-parity", f.fuel == want, "fuel=" + f.fuel);
    }
  }

  // --------------------------------------- positive: arity combinations

  private static void arityCombinations() {
    // 1W over a bare function value (C0, the mkPAP seed shape).
    {
      Info fun = funInfo("b2-1w-c0", 1, 0, 1);
      Pap pap = Pap.ofFunction(fun);
      Fiber f = fiber();
      long fuelBefore = f.fuel;
      int st = Apply.applyWord(f, pap, 11L);
      check("b2-arity-1w-c0", saturatedOk(st, fuelBefore, f.fuel)
          && f.next == fun && wordsAre(f, 11L), "status=" + st);
    }
    // 1W over W2 (opaque saturation through the Closure entry).
    {
      Info fun = funInfo("b2-1w-w2", 3, 0, 3);
      Pap pap = Pap.ofW2(Pap.descriptor("b2-1w-w2/pap"), fun, 1L, 2L, reps(0, 0), 1);
      Fiber f = fiber();
      long fuelBefore = f.fuel;
      int st = pap.apply1W(f, 3L);
      check("b2-arity-1w-w2", saturatedOk(st, fuelBefore, f.fuel)
          && f.next == fun && wordsAre(f, 1L, 2L, 3L), "status=" + st);
    }
    // 1R over R1.
    {
      Info fun = funInfo("b2-1r-r1", 0, 2, 2);
      Pap pap = Pap.ofR1(Pap.descriptor("b2-1r-r1/pap"), fun, "a", reps(1), 1);
      Fiber f = fiber();
      long fuelBefore = f.fuel;
      int st = Apply.applyRef(f, pap, "b");
      check("b2-arity-1r-r1", saturatedOk(st, fuelBefore, f.fuel)
          && f.next == fun && refsAre(f, "a", "b"), "status=" + st);
    }
    // 1R over W2R2 (mixed capture, reference lane completes).
    {
      Info fun = funInfo("b2-1r-w2r2", 2, 3, 5);
      Pap pap = Pap.ofW2R2(Pap.descriptor("b2-1r-w2r2/pap"), fun,
          1L, 2L, "p", "q", reps(0, 0, 1, 1), 1);
      Fiber f = fiber();
      long fuelBefore = f.fuel;
      int st = pap.apply1R(f, "r");
      check("b2-arity-1r-w2r2", saturatedOk(st, fuelBefore, f.fuel)
          && f.next == fun && wordsAre(f, 1L, 2L) && refsAre(f, "p", "q", "r"),
          "status=" + st);
    }
    // 1V over C0 (IO-action shape).
    {
      Info fun = funInfo("b2-1v-c0", 0, 0, 1);
      Pap pap = Pap.ofFunction(fun);
      Fiber f = fiber();
      long fuelBefore = f.fuel;
      int st = Apply.applyVoid(f, pap);
      check("b2-arity-1v-c0", saturatedOk(st, fuelBefore, f.fuel)
          && f.next == fun && f.r[0] == null, "status=" + st);
    }
    // 1V over W1 (one captured word, built through the fiber path).
    {
      Info fun = funInfo("b2-1v-w1", 1, 0, 2);
      Fiber f = fiber();
      if (Apply.applyWord(f, Pap.ofFunction(fun), 0x5A5AL) != Abi.RETURN) {
        check("b2-arity-1v-w1", false, "word capture failed");
      } else {
        Pap p1 = (Pap) f.r[0];
        Fiber g = fiber();
        long fuelBefore = g.fuel;
        int st = Apply.applyVoid(g, p1);
        check("b2-arity-1v-w1", saturatedOk(st, fuelBefore, g.fuel)
            && g.next == fun && g.w[0] == 0x5A5AL, "status=" + st);
      }
    }
    // 2WW over C0 through Apply (saturating pair).
    {
      Info fun = funInfo("b2-2ww", 2, 0, 2);
      Pap pap = Pap.of0(Pap.descriptor("b2-2ww/pap"), fun, 2);
      Fiber f = fiber();
      long fuelBefore = f.fuel;
      int st = Apply.applyWW(f, pap, 1L, 2L);
      check("b2-arity-2ww", saturatedOk(st, fuelBefore, f.fuel)
          && f.next == fun && wordsAre(f, 1L, 2L), "status=" + st);
    }
    // 2RR over C0 through the Closure entry.
    {
      Info fun = funInfo("b2-2rr", 0, 2, 2);
      Pap pap = Pap.of0(Pap.descriptor("b2-2rr/pap"), fun, 2);
      Fiber f = fiber();
      long fuelBefore = f.fuel;
      int st = pap.apply2RR(f, "x", "y");
      check("b2-arity-2rr", saturatedOk(st, fuelBefore, f.fuel)
          && f.next == fun && refsAre(f, "x", "y"), "status=" + st);
    }
    // 2WR over W1 (captured word plus the pair completes).
    {
      Info fun = funInfo("b2-2wr", 2, 1, 3);
      Pap pap = Pap.ofW1(Pap.descriptor("b2-2wr/pap"), fun, 5L, reps(0), 2);
      Fiber f = fiber();
      long fuelBefore = f.fuel;
      int st = Apply.applyWR(f, pap, 6L, "s");
      check("b2-arity-2wr", saturatedOk(st, fuelBefore, f.fuel)
          && f.next == fun && wordsAre(f, 5L, 6L) && refsAre(f, "s"),
          "status=" + st);
    }
    // 2RW over R1 through the Closure entry.
    {
      Info fun = funInfo("b2-2rw", 1, 2, 3);
      Pap pap = Pap.ofR1(Pap.descriptor("b2-2rw/pap"), fun, "t", reps(1), 2);
      Fiber f = fiber();
      long fuelBefore = f.fuel;
      int st = pap.apply2RW(f, "u", 9L);
      check("b2-arity-2rw", saturatedOk(st, fuelBefore, f.fuel)
          && f.next == fun && wordsAre(f, 9L) && refsAre(f, "t", "u"),
          "status=" + st);
    }
    // 2WW over C0 through the PIC fast entry.
    {
      Info fun = funInfo("b2-2ww-bs", 2, 0, 2);
      Pap pap = Pap.of0(Pap.descriptor("b2-2ww-bs/pap"), fun, 2);
      Fiber f = fiber();
      long fuelBefore = f.fuel;
      int st = ApplyBootstrap.fastWW(f, pap, 7L, 8L, fun);
      check("b2-arity-2ww-bootstrap", saturatedOk(st, fuelBefore, f.fuel)
          && f.next == fun && wordsAre(f, 7L, 8L), "status=" + st);
    }
    // 2RR over R1 (one captured ref) through the PIC fast entry.
    {
      Info fun = funInfo("b2-2rr-bs", 0, 3, 3);
      Pap pap = Pap.ofR1(Pap.descriptor("b2-2rr-bs/pap"), fun, "k", reps(1), 2);
      Fiber f = fiber();
      long fuelBefore = f.fuel;
      int st = ApplyBootstrap.fastRR(f, pap, "m", "n", fun);
      check("b2-arity-2rr-bootstrap", saturatedOk(st, fuelBefore, f.fuel)
          && f.next == fun && refsAre(f, "k", "m", "n"), "status=" + st);
    }
    // Wide (array-backed) captures: 3 words plus the saturating word.
    {
      Info fun = funInfo("b2-wide-word", 4, 0, 4);
      Pap pap = Pap.ofN(Pap.descriptor("b2-wide-word/pap"), fun,
          new long[] {10L, 20L, 30L}, new Object[0],
          new byte[] {Abi.REP_INT, Abi.REP_INT, Abi.REP_INT}, 1);
      check("b2-arity-wide-is-n", pap.shapeTag() == Pap.TAG_N, "tag=" + pap.shapeTag());
      Fiber f = fiber();
      long fuelBefore = f.fuel;
      int st = pap.apply1W(f, 40L);
      check("b2-arity-wide-word", saturatedOk(st, fuelBefore, f.fuel)
          && f.next == fun && wordsAre(f, 10L, 20L, 30L, 40L), "status=" + st);
    }
    // Wide mixed capture (1 word, 2 refs) plus the saturating ref.
    {
      Info fun = funInfo("b2-wide-ref", 1, 3, 4);
      Pap pap = Pap.ofN(Pap.descriptor("b2-wide-ref/pap"), fun,
          new long[] {1L}, new Object[] {"e1", "e2"},
          new byte[] {Abi.REP_INT, Abi.REP_REF, Abi.REP_REF}, 1);
      Fiber f = fiber();
      long fuelBefore = f.fuel;
      int st = Apply.applyRef(f, pap, "e3");
      check("b2-arity-wide-ref", saturatedOk(st, fuelBefore, f.fuel)
          && f.next == fun && wordsAre(f, 1L) && refsAre(f, "e1", "e2", "e3"),
          "status=" + st);
    }
    // Ref+void exact pair (stg_ap_pv shape): two formals, ref completes.
    {
      Info fun = funInfo("b2-rv", 0, 1, 2);
      Pap pap = Pap.ofFunction(fun);
      Fiber f = fiber();
      long fuelBefore = f.fuel;
      int st = Apply.applyRefVoid(f, pap, "rv");
      check("b2-arity-rv", saturatedOk(st, fuelBefore, f.fuel)
          && f.next == fun && refsAre(f, "rv"), "status=" + st);
    }
    // Word+void exact pair: two formals, word completes.
    {
      Info fun = funInfo("b2-wv", 1, 0, 2);
      Pap pap = Pap.ofFunction(fun);
      Fiber f = fiber();
      long fuelBefore = f.fuel;
      int st = Apply.applyWordVoid(f, pap, 13L);
      check("b2-arity-wv", saturatedOk(st, fuelBefore, f.fuel)
          && f.next == fun && wordsAre(f, 13L), "status=" + st);
    }
    // Undersaturation: C0 plus one word stays a W1 PAP with RETURN.
    {
      Info fun = funInfo("b2-under-1w", 2, 0, 2);
      Pap pap = Pap.of0(Pap.descriptor("b2-under-1w/pap"), fun, 2);
      Fiber f = fiber();
      int st = Apply.applyWord(f, pap, 11L);
      boolean ok = st == Abi.RETURN && f.r[0] instanceof Pap grown
          && grown.arityLeft == 1 && grown.wordCount() == 1 && grown.wordAt(0) == 11L;
      check("b2-arity-undersat-1w", ok, "status=" + st);
    }
    // Undersaturation: C0 plus two refs stays an R2 PAP with RETURN.
    {
      Info fun = funInfo("b2-under-2rr", 0, 3, 3);
      Pap pap = Pap.of0(Pap.descriptor("b2-under-2rr/pap"), fun, 3);
      Fiber f = fiber();
      int st = Apply.applyRR(f, pap, "m", "n");
      boolean ok = st == Abi.RETURN && f.r[0] instanceof Pap grown
          && grown.arityLeft == 1 && grown.refCount() == 2;
      check("b2-arity-undersat-2rr", ok, "status=" + st);
    }
    // Undersaturation: W1 plus a void stays the same shape, one less formal.
    {
      Info fun = funInfo("b2-under-void", 1, 0, 3);
      Fiber f = fiber();
      if (Apply.applyWord(f, Pap.ofFunction(fun), 3L) != Abi.RETURN) {
        check("b2-arity-undersat-void", false, "word capture failed");
      } else {
        Pap p1 = (Pap) f.r[0];
        Fiber g = fiber();
        int st = Apply.applyVoid(g, p1);
        boolean ok = st == Abi.RETURN && g.r[0] instanceof Pap grown
            && grown.arityLeft == 1 && grown.wordCount() == 1 && grown.wordAt(0) == 3L;
        check("b2-arity-undersat-void", ok, "status=" + st);
      }
    }
  }

  // --------------------------------------- positive: nested PAP reuse

  private static void nestedReuse() {
    // One W1 base extended twice: two distinct W2s, base untouched.
    {
      Info fun = funInfo("b2-reuse", 3, 0, 3);
      Info pi = Pap.descriptor("b2-reuse/pap");
      Pap base = Pap.ofW1(pi, fun, 7L, reps(0), 2);
      Fiber f = fiber();
      if (Apply.applyWord(f, base, 8L) != Abi.RETURN
          || !(f.r[0] instanceof Pap p1)) {
        check("b2-nested-reuse", false, "first extension failed");
      } else {
        Fiber g = fiber();
        if (Apply.applyWord(g, base, 9L) != Abi.RETURN
            || !(g.r[0] instanceof Pap p2)) {
          check("b2-nested-reuse", false, "second extension failed");
        } else {
          boolean ok = base.arityLeft == 2 && base.wordCount() == 1 && base.wordAt(0) == 7L
              && p1.arityLeft == 1 && p1.wordAt(0) == 7L && p1.wordAt(1) == 8L
              && p2.arityLeft == 1 && p2.wordAt(0) == 7L && p2.wordAt(1) == 9L
              && p1 != p2;
          check("b2-nested-reuse", ok, "base or extensions wrong");
        }
      }
    }
    // C0 -> W1 -> W2 -> saturate, all through the fiber path.
    {
      Info fun = funInfo("b2-chain", 3, 0, 3);
      Info pi = Pap.descriptor("b2-chain/pap");
      Fiber f = fiber();
      Pap p2 = null;
      boolean ok = Apply.applyWord(f, Pap.of0(pi, fun, 3), 1L) == Abi.RETURN
          && f.r[0] instanceof Pap p1 && p1.arityLeft == 2
          && Apply.applyWord(f, p1, 2L) == Abi.RETURN
          && f.r[0] instanceof Pap q && q.arityLeft == 1;
      if (ok) {
        p2 = (Pap) f.r[0];
      }
      if (!ok || p2 == null) {
        check("b2-nested-chain", false, "chain build failed");
      } else {
        Fiber g = fiber();
        long fuelBefore = g.fuel;
        int st = Apply.applyWord(g, p2, 3L);
        check("b2-nested-chain", saturatedOk(st, fuelBefore, g.fuel)
            && g.next == fun && wordsAre(g, 1L, 2L, 3L), "status=" + st);
      }
    }
    // Mixed-lane nesting: W1 + ref -> W1R1, R1 + word -> W1R1, reps exact.
    {
      Info fun = funInfo("b2-mixed", 1, 2, 4);
      Info pi = Pap.descriptor("b2-mixed/pap");
      Pap w1 = Pap.ofW1(pi, fun, 4L, reps(0), 3);
      Fiber f = fiber();
      Pap grown = null;
      boolean ok = Apply.applyRef(f, w1, "s") == Abi.RETURN
          && f.r[0] instanceof Pap g && g.wordCount() == 1 && g.refCount() == 1
          && g.wordAt(0) == 4L && "s".equals(g.refAt(0));
      if (ok) {
        grown = (Pap) f.r[0];
        byte[] r = grown.argReps();
        ok = r.length == 2 && r[0] == Abi.REP_INT && r[1] == Abi.REP_REF;
      }
      Pap r1 = Pap.ofR1(pi, fun, "t", reps(1), 3);
      Fiber g = fiber();
      ok = ok && Apply.applyWord(g, r1, 6L) == Abi.RETURN
          && g.r[0] instanceof Pap grown2
          && grown2.wordCount() == 1 && grown2.refCount() == 1
          && grown2.wordAt(0) == 6L && "t".equals(grown2.refAt(0));
      check("b2-nested-mixed", ok, "mixed nesting wrong");
    }
  }

  // --------------------------------------- positive: drains + oversaturation

  private static void drainsAndOversaturation() {
    // Saturating drain: two stacked word frames plus the head enter in
    // place with zero intermediate PAPs (fast mode); the default mode
    // takes the single-step fallback to the same combined PAP.
    {
      Info fun = funInfo("b2-drain-sat", 3, 0, 3);
      Info pi = Pap.descriptor("b2-drain-sat/pap");
      Pap pap = Pap.of0(pi, fun, 3);
      Fiber f = fiber();
      pushWordFrame(f, 3L);
      pushWordFrame(f, 2L);
      long fuelBefore = f.fuel;
      int st = pap.apply1W(f, 1L);
      if (FAST_RUNTIME) {
        check("b2-drain-saturate", saturatedOk(st, fuelBefore, f.fuel)
            && f.next == fun && wordsAre(f, 1L, 2L, 3L)
            && f.stackDepthWords() == 0 && f.stackDepthRefs() == 0,
            "status=" + st);
      } else {
        boolean ok = st == Abi.RETURN && f.r[0] instanceof Pap grown
            && grown.arityLeft == 2 && grown.wordCount() == 1 && grown.wordAt(0) == 1L;
        check("b2-drain-saturate", ok, "status=" + st);
      }
    }
    // Short drain: one stacked frame plus the head folds to one combined
    // PAP (fast mode); default mode extends by the head alone.
    {
      Info fun = funInfo("b2-drain-comb", 4, 0, 4);
      Info pi = Pap.descriptor("b2-drain-comb/pap");
      Pap pap = Pap.of0(pi, fun, 4);
      Fiber f = fiber();
      pushWordFrame(f, 2L);
      int st = pap.apply1W(f, 1L);
      if (FAST_RUNTIME) {
        boolean ok = st == Abi.RETURN && f.r[0] instanceof Pap grown
            && grown.arityLeft == 2 && grown.wordCount() == 2
            && grown.wordAt(0) == 1L && grown.wordAt(1) == 2L
            && f.stackDepthWords() == 0 && f.stackDepthRefs() == 0;
        check("b2-drain-combine", ok, "status=" + st);
      } else {
        boolean ok = st == Abi.RETURN && f.r[0] instanceof Pap grown
            && grown.arityLeft == 3 && grown.wordCount() == 1;
        check("b2-drain-combine", ok, "status=" + st);
      }
    }
    // Oversaturation: W2 with one formal left plus two words pushes the
    // second frame and enters with the head (the frame protocol).
    {
      Info fun = funInfo("b2-over-ww", 3, 0, 3);
      Pap pap = Pap.ofW2(Pap.descriptor("b2-over-ww/pap"), fun, 1L, 2L, reps(0, 0), 1);
      Fiber f = fiber();
      long fuelBefore = f.fuel;
      int st = pap.apply2WW(f, 3L, 4L);
      check("b2-oversat-2ww", saturatedOk(st, fuelBefore, f.fuel)
          && f.next == fun && wordsAre(f, 1L, 2L, 3L)
          && f.stackDepthWords() == 1 && f.stackDepthRefs() == 1,
          "status=" + st);
    }
    // Oversaturation: R1 with one formal left plus two refs pushes the
    // second frame and enters with the head.
    {
      Info fun = funInfo("b2-over-rr", 0, 3, 3);
      Pap pap = Pap.ofR1(Pap.descriptor("b2-over-rr/pap"), fun, "a", reps(1), 1);
      Fiber f = fiber();
      long fuelBefore = f.fuel;
      int st = pap.apply2RR(f, "b", "c");
      check("b2-oversat-2rr", saturatedOk(st, fuelBefore, f.fuel)
          && f.next == fun && refsAre(f, "a", "b")
          && f.stackDepthWords() == 0 && f.stackDepthRefs() == 2,
          "status=" + st);
    }
  }

  // --------------------------------------- positive: parity + paired A/B

  private static void parityAndAB() {
    // A/B: Apply.applyWord vs Closure apply1W reach identical end states.
    {
      Info fun = funInfo("b2-ab-ac", 3, 0, 3);
      Info pi = Pap.descriptor("b2-ab-ac/pap");
      Fiber fa = fiber();
      Fiber fb = fiber();
      Pap pa = Pap.ofW2(pi, fun, 1L, 2L, reps(0, 0), 1);
      Pap pb = Pap.ofW2(pi, fun, 1L, 2L, reps(0, 0), 1);
      int sta = Apply.applyWord(fa, pa, 3L);
      int stb = pb.apply1W(fb, 3L);
      check("b2-ab-apply-vs-closure", sta == stb && fa.next == fb.next
          && wordsAre(fa, 1L, 2L, 3L) && wordsAre(fb, 1L, 2L, 3L)
          && fa.fuel == fb.fuel, "a=" + sta + " b=" + stb);
    }
    // A/B: the PIC fast entry vs Apply reach identical end states.
    {
      Info fun = funInfo("b2-ab-bs", 3, 0, 3);
      Info pi = Pap.descriptor("b2-ab-bs/pap");
      Fiber fa = fiber();
      Fiber fb = fiber();
      Pap pa = Pap.ofW2(pi, fun, 4L, 5L, reps(0, 0), 1);
      Pap pb = Pap.ofW2(pi, fun, 4L, 5L, reps(0, 0), 1);
      int sta = ApplyBootstrap.fastWord(fa, pa, 6L, fun);
      int stb = Apply.applyWord(fb, pb, 6L);
      check("b2-ab-bootstrap-vs-apply", sta == stb && fa.next == fb.next
          && wordsAre(fa, 4L, 5L, 6L) && wordsAre(fb, 4L, 5L, 6L)
          && fa.fuel == fb.fuel, "a=" + sta + " b=" + stb);
    }
    // A/B: legacy tails vs single-pass Known tails, all flat shapes.
    {
      boolean ok = true;
      Info fun = funInfo("b2-ab-known", 3, 0, 3);
      Info pi = Pap.descriptor("b2-ab-known/pap");
      Fiber fa = fiber();
      Fiber fb = fiber();
      Pap pa = Pap.ofW2(pi, fun, 1L, 2L, reps(0, 0), 1);
      Pap pb = Pap.ofW2(pi, fun, 1L, 2L, reps(0, 0), 1);
      int sta = Pap.enterWithWord(fa, pa, 3L);
      int stb = Pap.enterWithWordKnown(fb, pb, 3L,
          Apply.wordCountOf(pb), Apply.refCountOf(pb), pb.resolvedFun());
      ok &= sta == stb && fa.next == fb.next && wordsAre(fa, 1L, 2L, 3L)
          && wordsAre(fb, 1L, 2L, 3L) && fa.fuel == fb.fuel;
      Info funR = funInfo("b2-ab-known-r", 1, 2, 3);
      Info pir = Pap.descriptor("b2-ab-known-r/pap");
      Fiber fc = fiber();
      Fiber fd = fiber();
      Pap pc = Pap.ofW1R1(pir, funR, 9L, "s", reps(0, 1), 1);
      Pap pd = Pap.ofW1R1(pir, funR, 9L, "s", reps(0, 1), 1);
      int stc = Pap.enterWithRef(fc, pc, "t");
      int std = Pap.enterWithRefKnown(fd, pd, "t",
          Apply.wordCountOf(pd), Apply.refCountOf(pd), pd.resolvedFun());
      ok &= stc == std && fc.next == fd.next && wordsAre(fc, 9L) && wordsAre(fd, 9L)
          && refsAre(fc, "s", "t") && refsAre(fd, "s", "t") && fc.fuel == fd.fuel;
      Info funV = funInfo("b2-ab-known-v", 1, 1, 3);
      Info piv = Pap.descriptor("b2-ab-known-v/pap");
      Pap pe = Pap.ofW1R1(piv, funV, 5L, "u", reps(0, 1), 1);
      Fiber fe = fiber();
      Fiber ff = fiber();
      int ste = Pap.enterWithVoid(fe, pe);
      int stf = Pap.enterWithVoidKnown(ff, pe,
          Apply.wordCountOf(pe), Apply.refCountOf(pe), pe.resolvedFun());
      ok &= ste == stf && fe.next == ff.next && wordsAre(fe, 5L) && wordsAre(ff, 5L)
          && refsAre(fe, "u") && refsAre(ff, "u") && fe.fuel == ff.fuel;
      check("b2-ab-known-vs-legacy", ok, "Known/legacy divergence");
    }
    // Checking fibers clear unused lanes on the single-pass path too.
    {
      Info fun = funInfo("b2-checking", 1, 0, 1);
      Pap pap = Pap.ofFunction(fun);
      Fiber f = checkingFiber();
      f.w[7] = 99L;
      f.r[3] = "stale";
      long fuelBefore = f.fuel;
      int st = pap.apply1W(f, 1L);
      boolean ok = saturatedOk(st, fuelBefore, f.fuel) && wordsAre(f, 1L);
      for (int i = 1; i < Abi.REGISTER_CAPACITY && ok; i++) {
        ok &= f.w[i] == 0L;
      }
      for (int i = 0; i < Abi.REGISTER_CAPACITY && ok; i++) {
        ok &= f.r[i] == null;
      }
      check("b2-parity-checking", ok, "status=" + st);
    }
    // Saturating applies push no ApplyFrames: stack parity with the entry.
    {
      Info fun = funInfo("b2-stack", 2, 1, 3);
      Info pi = Pap.descriptor("b2-stack/pap");
      Pap pap = Pap.ofW1R1(pi, fun, 1L, "a", reps(0, 1), 1);
      Fiber f = fiber();
      int wd = f.stackDepthWords();
      int rd = f.stackDepthRefs();
      long fuelBefore = f.fuel;
      int st = pap.apply1R(f, "b");
      check("b2-fuel-stack-parity", saturatedOk(st, fuelBefore, f.fuel)
          && f.stackDepthWords() == wd && f.stackDepthRefs() == rd
          && wordsAre(f, 1L) && refsAre(f, "a", "b"), "status=" + st);
    }
    // Paired A/B timing: opaque iterations through the single-pass Closure
    // entry vs the legacy composed tails (same probes, old order). Both legs
    // warm up first (hidden-class synthesis at 512 observations plus C2),
    // then timed rounds interleave so profile and code-cache state cannot
    // favor either side. Deterministic equivalence is pinned above; here the
    // single-pass leg must stay within a tight bound of the legacy leg (min
    // of interleaved rounds) and under an absolute ceiling, so a real
    // blowup fails while noise passes.
    {
      Info fun = funInfo("b2-timing", 3, 0, 3);
      Info pi = Pap.descriptor("b2-timing/pap");
      int warmup = 30000;
      int rounds = 5;
      int iters = 20000;
      boolean ok = true;
      Fiber warm = fiber();
      for (int i = 0; i < warmup; i++) {
        Pap pap = Pap.ofW2(pi, fun, i, 2L * i, reps(0, 0), 1);
        int st = pap.apply1W(warm, 3L * i);
        if (st != Abi.CONTINUE && st != Abi.YIELD) {
          ok = false;
        }
      }
      for (int i = 0; i < warmup && ok; i++) {
        Pap pap = Pap.ofW2(pi, fun, i, 2L * i, reps(0, 0), 1);
        int direct = Apply.tryDirectWord(warm, pap, 3L * i);
        int st;
        if (direct != Integer.MIN_VALUE) {
          st = direct;
        } else {
          int spec = PapSpecializer.tryEnterWord(warm, pap, 3L * i);
          st = spec != PapSpecializer.MISS ? spec : Pap.enterWithWord(warm, pap, 3L * i);
        }
        if (st != Abi.CONTINUE && st != Abi.YIELD) {
          ok = false;
        }
      }
      long bestNew = Long.MAX_VALUE;
      long bestOld = Long.MAX_VALUE;
      for (int r = 0; r < rounds && ok; r++) {
        Fiber f = fiber();
        long t0 = System.nanoTime();
        for (int i = 0; i < iters; i++) {
          Pap pap = Pap.ofW2(pi, fun, i, 2L * i, reps(0, 0), 1);
          int st = pap.apply1W(f, 3L * i);
          if (st != Abi.CONTINUE && st != Abi.YIELD) {
            ok = false;
            break;
          }
        }
        bestNew = Math.min(bestNew, System.nanoTime() - t0);
        Fiber g = fiber();
        long t1 = System.nanoTime();
        for (int i = 0; i < iters; i++) {
          Pap pap = Pap.ofW2(pi, fun, i, 2L * i, reps(0, 0), 1);
          int direct = Apply.tryDirectWord(g, pap, 3L * i);
          int st;
          if (direct != Integer.MIN_VALUE) {
            st = direct;
          } else {
            int spec = PapSpecializer.tryEnterWord(g, pap, 3L * i);
            st = spec != PapSpecializer.MISS ? spec : Pap.enterWithWord(g, pap, 3L * i);
          }
          if (st != Abi.CONTINUE && st != Abi.YIELD) {
            ok = false;
            break;
          }
        }
        bestOld = Math.min(bestOld, System.nanoTime() - t1);
      }
      double newNs = bestNew / (double) iters;
      double oldNs = bestOld / (double) iters;
      System.out.println("b2-timing-opaque-ns-per-op new=" + String.format("%.1f", newNs)
          + " old=" + String.format("%.1f", oldNs));
      check("b2-timing-opaque", ok && newNs <= oldNs * 1.5 && newNs <= 5000.0,
          "new=" + newNs + "ns old=" + oldNs + "ns");
    }
  }

  // ------------------------------------------------- negative: fail closed

  private static void refusals() {
    // Null closure targets fault (never NPE out of the RTS).
    {
      Fiber f = fiber();
      check("b2-neg-null-word", Apply.applyWord(f, null, 1L) == Abi.FAULT, "no fault");
    }
    {
      Fiber f = fiber();
      check("b2-neg-null-ref", Apply.applyRef(f, null, "x") == Abi.FAULT, "no fault");
    }
    {
      Fiber f = fiber();
      check("b2-neg-null-void", Apply.applyVoid(f, null) == Abi.FAULT, "no fault");
    }
    // Non-function values fault with the offending class named.
    {
      Fiber f = fiber();
      check("b2-neg-nonfunction-word",
          Apply.applyWord(f, "not-a-closure", 1L) == Abi.FAULT, "no fault");
    }
    {
      Fiber f = fiber();
      check("b2-neg-nonfunction-void",
          Apply.applyVoid(f, "not-a-closure") == Abi.FAULT, "no fault");
    }
    // Formal-0 functions are entered, never values: fiber apply faults,
    // and ofFunction refuses at construction.
    {
      Info fun0 = funInfo("b2-formal0", 0, 0, 0);
      Fiber f = fiber();
      boolean faulted = Apply.applyWord(f, fun0, 1L) == Abi.FAULT;
      boolean threw = false;
      try {
        Pap.ofFunction(fun0);
      } catch (IllegalArgumentException expected) {
        threw = true;
      }
      check("b2-neg-formal0", faulted && threw, "formal-0 accepted as a value");
    }
    // Invalid arity tags fault at construction (ADR 0018 R-7).
    {
      Info fun = funInfo("b2-arity0", 1, 0, 1);
      boolean threwCtor = false;
      try {
        new Pap.C0(fun, 0);
      } catch (IllegalArgumentException expected) {
        threwCtor = true;
      }
      boolean threwFactory = false;
      try {
        Pap.of0(Pap.descriptor("b2-arity0/pap"), fun, 0);
      } catch (IllegalArgumentException expected) {
        threwFactory = true;
      }
      check("b2-neg-arity0", threwCtor && threwFactory, "arityLeft 0 accepted");
    }
    // Over-capacity saturation faults instead of smashing registers.
    {
      Info fun = funInfo("b2-cap", 1, 0, 1);
      long[] wide = new long[Abi.REGISTER_CAPACITY];
      byte[] wideReps = new byte[Abi.REGISTER_CAPACITY];
      for (int i = 0; i < wide.length; i++) {
        wide[i] = i + 1L;
        wideReps[i] = Abi.REP_INT;
      }
      Pap pap = Pap.ofN(Pap.descriptor("b2-cap/pap"), fun, wide, new Object[0], wideReps, 1);
      Fiber f = fiber();
      check("b2-neg-overflow-word", pap.apply1W(f, 0L) == Abi.FAULT, "no fault");
    }
    // Malformed reps refuse at construction.
    {
      Info fun = funInfo("b2-reps", 1, 1, 2);
      boolean threwMixed = false;
      try {
        Pap.ofW1R1(Pap.descriptor("b2-reps/pap"), fun, 1L, "r", new byte[] {Abi.REP_INT}, 1);
      } catch (IllegalArgumentException expected) {
        threwMixed = true;
      }
      boolean threwWide = false;
      try {
        Pap.ofN(Pap.descriptor("b2-reps/pap"), fun, new long[] {1L}, new Object[0],
            new byte[] {Abi.REP_INT, Abi.REP_INT}, 1);
      } catch (IllegalArgumentException expected) {
        threwWide = true;
      }
      check("b2-neg-bad-reps", threwMixed && threwWide, "malformed reps accepted");
    }
    // Async-armed fibers decline the direct/entry fast path but run the
    // exact register path (fail closed, same Haskell semantics).
    {
      Info fun = funInfo("b2-interrupted", 3, 0, 3);
      Pap pap = Pap.ofW2(Pap.descriptor("b2-interrupted/pap"), fun, 1L, 2L, reps(0, 0), 1);
      Fiber f = fiber();
      f.deliveringAsync = true;
      long fuelBefore = f.fuel;
      int st = pap.apply1W(f, 3L);
      check("b2-neg-interrupted", saturatedOk(st, fuelBefore, f.fuel)
          && f.next == fun && wordsAre(f, 1L, 2L, 3L), "status=" + st);
    }
    // Fuel exhaustion bounces with YIELD (fast) instead of entering past
    // budget; default mode runs the same image with no debit.
    {
      Info fun = funInfo("b2-fuel", 1, 0, 1);
      Pap pap = Pap.ofFunction(fun);
      Fiber f = fuelFiber(1L);
      int st = pap.apply1W(f, 1L);
      boolean ok = FAST_RUNTIME ? st == Abi.YIELD : st == Abi.CONTINUE;
      check("b2-neg-fuel", ok && f.next == fun && wordsAre(f, 1L), "status=" + st);
    }
    // Lane accessors still throw exactly the subclass exception out of range.
    {
      Info fun = funInfo("b2-oob", 1, 0, 1);
      Pap pap = Pap.ofW1(Pap.descriptor("b2-oob/pap"), fun, 3L, reps(0), 1);
      boolean threw = false;
      try {
        pap.wordAt(4);
      } catch (IndexOutOfBoundsException expected) {
        threw = true;
      }
      check("b2-neg-oob", threw, "W1.wordAt(4) did not throw");
    }
  }

  private static final int TOTAL_CHECKS = 69;
}
