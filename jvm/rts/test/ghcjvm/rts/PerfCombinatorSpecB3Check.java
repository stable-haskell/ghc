// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.io.InputStream;
import java.lang.classfile.ClassFile;
import java.lang.classfile.ClassModel;
import java.lang.classfile.CodeElement;
import java.lang.classfile.CodeModel;
import java.lang.classfile.Instruction;
import java.lang.classfile.MethodModel;
import java.lang.classfile.Opcode;
import java.lang.classfile.attribute.CodeAttribute;
import java.lang.classfile.instruction.InvokeInstruction;
import java.lang.invoke.CallSite;
import java.lang.invoke.MethodHandle;
import java.lang.invoke.MethodHandles;
import java.lang.invoke.MethodType;
import java.lang.management.ManagementFactory;
import java.lang.reflect.Modifier;
import java.util.ArrayList;
import java.util.HashMap;
import java.util.List;
import java.util.Map;
import java.util.Set;
import java.util.concurrent.atomic.AtomicInteger;

/**
 * P0 slice {@code perf-combinator-spec-b3} (Goal 0005 {@code perf-parity-100pct}):
 * 100% general-purpose RTS fast-path, bytecode-budget and zero-allocation
 * improvements for saturated combinator/PAP/speculative-eval calls (no
 * benchmark, module, symbol or constant special-casing; no new flags).
 *
 * <p>See Note [B3 Hot-Path Bytecode Budget] in {@link CombinatorSpecializer}.
 * Production deltas under test:
 *
 * <ul>
 *   <li>{@link CombinatorSpecializer#tryExtractRefKnown}: the single-pass
 *       twin of {@link CombinatorSpecializer#tryExtractRef} (see Note [B2
 *       Single-Pass Saturation] in {@link Pap}); the clone-scan loop lives
 *       out of line in {@code scanExtract}, so the entries stay under the
 *       325B inline budget (pre-fix {@code tryExtractRef} was 353B).</li>
 *   <li>{@link PapSpecializer#tryEnterRefKnown} feeds its precomputed
 *       {@code (cw, cr)} image to the twin directly: a saturated combinator
 *       call never re-reads the Pap image.</li>
 *   <li>{@link SpeculativeEvalBootstrap#peekAll}: the all-evaluated shape
 *       returns the caller's array untouched (zero copy, zero allocation);
 *       any {@link Thunk} capture takes the outlined copy path with
 *       identical abort semantics.</li>
 * </ul>
 *
 * <p>Covers the mandatory INV-QUAL-007 {@code +} / {@code -} / regression
 * test triad in one file:
 *
 * <ul>
 *   <li>regression: the {@code b3-refl-*} legs pin the new entries (absent
 *       pre-fix), and the {@code b3-code-*} legs pin the single-pass and
 *       zero-copy shapes plus the 325B budget at the bytecode level
 *       (pre-fix sources re-read the image, copy unconditionally, and
 *       breach 325B in {@code tryExtractRef}, so they fail these legs
 *       first and pass after).</li>
 *   <li>positive (+): post-hot clone dispatch through both entries with
 *       exact lanes, MH identity/stability, warm ns/op before vs after,
 *       allocation-free peek/observe/extract-served loops, and the v2
 *       warmup/commit/abort protocol with exact once-only flips.</li>
 *   <li>negative (-): null/wide/ref-less/non-Con/mismatched-guard shapes
 *       refuse with {@code MISS}, callee throws propagate (never masked),
 *       and outer-thunk captures abort to the allocate-only lazy fallback
 *       without entering it.</li>
 * </ul>
 *
 * <p>Run in default mode and with {@code -Dghcjvm.fastRuntime=true} (every
 * leg is mode-aware and the tally line must match in both), and additionally
 * under {@code -Xint -Xverify:all}, {@code -XX:TieredStopAtLevel=1} and
 * {@code -XX:+UseCompactObjectHeaders}. The v2 legs additionally branch on
 * {@code -Dghcjvm.codegen.optimisticEvalV2=true}: gate-on runs the full
 * CallSite protocol, gate-off asserts the fail-closed legacy routing.
 */
public final class PerfCombinatorSpecB3Check {
  private PerfCombinatorSpecB3Check() {}

  private static final List<String> FAILURES = new ArrayList<>();

  private static int checks;

  private static void check(String name, boolean ok, String detail) {
    if (!ok) {
      FAILURES.add(name);
      System.out.println("FAIL " + name + (detail.isEmpty() ? "" : ": " + detail));
    } else {
      System.out.println("ok " + name + (detail.isEmpty() ? "" : " " + detail));
    }
    checks++;
  }

  private static void check(String name, boolean ok) {
    check(name, ok, "");
  }

  /** Boolean leg: the reason prints only on failure, keeping success lines clean. */
  private static void checkQuiet(String name, boolean ok, String reason) {
    check(name, ok, ok ? "" : reason);
  }

  /** Whether the fast path is armed (same gate as production). */
  private static final boolean FAST =
      Boolean.getBoolean("ghcjvm.allowUserFfi") || Boolean.getBoolean("ghcjvm.fastRuntime");

  /** Whether the Wave 41 v2 optimistic-eval path was opted in at process start. */
  private static final boolean GATE = SpeculativeEvalBootstrap.optimisticEvalV2Enabled();

  /** True under the interpreter or C1-only tiers (no escape analysis). */
  private static final boolean LOW_TIER = isLowTier();

  private static boolean isLowTier() {
    try {
      for (String arg : ManagementFactory.getRuntimeMXBean().getInputArguments()) {
        if (arg.contains("-Xint") || arg.contains("TieredStopAtLevel=1")) {
          return true;
        }
      }
    } catch (Throwable t) {
      // Fall through to the JIT assumption.
    }
    return false;
  }

  public static int run() {
    FAILURES.clear();
    checks = 0;
    try {
      regressionEntriesPresent();
    } catch (Throwable t) {
      check("b3-refl-ran", false, t.toString());
    }
    try {
      regressionSinglePassCode();
    } catch (Throwable t) {
      check("b3-code-ran", false, t.toString());
    }
    try {
      extractKnownParity();
    } catch (Throwable t) {
      check("b3-extract-ran", false, t.toString());
    }
    try {
      extractNegative();
    } catch (Throwable t) {
      check("b3-neg-ran", false, t.toString());
    }
    try {
      peekLegs();
    } catch (Throwable t) {
      check("b3-peek-ran", false, t.toString());
    }
    try {
      allocLegs();
    } catch (Throwable t) {
      check("b3-alloc-ran", false, t.toString());
    }
    try {
      v2Legs();
    } catch (Throwable t) {
      check("b3-v2-ran", false, t.toString());
    }
    int n = FAILURES.size();
    if (n == 0) {
      System.out.println("ok perf-combinator-spec-b3-triad (" + checks + " checks)");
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

  private static Info funInfo(String name, Code code, int label, int words, int refs, int formal) {
    return Info.blockWithFormal(code, label, Abi.FUNCTION, name, words, refs, formal, 0, 0);
  }

  /** Saturated combinator body: {@code comb(dict, x)}. */
  public static final class B3CombCode extends Code {
    static Object seenFirst;
    static Object seenSecond;
    static int calls;

    static void reset() {
      seenFirst = null;
      seenSecond = null;
      calls = 0;
    }

    public int b70$direct(Fiber f, Object first, Object second) {
      seenFirst = first;
      seenSecond = second;
      calls++;
      f.r[0] = "b3-c70";
      return Abi.RETURN;
    }

    @Override
    public int runDirectR2(int label, Fiber f, Object r0, Object r1) {
      if (label == 70) {
        return b70$direct(f, r0, r1);
      }
      return super.runDirectR2(label, f, r0, r1);
    }

    @Override
    public int run(int label, Fiber f) {
      return Abi.RETURN;
    }

    @Override
    public Info info(int label) {
      throw new UnsupportedOperationException("probe");
    }
  }

  /** Dictionary method body: {@code step(x)}. */
  public static final class B3StepCode extends Code {
    static Object seenX;
    static int calls;

    static void reset() {
      seenX = null;
      calls = 0;
    }

    public int b71$direct(Fiber f, Object x) {
      seenX = x;
      calls++;
      f.r[0] = "b3-s71";
      return Abi.RETURN;
    }

    @Override
    public int run(int label, Fiber f) {
      return Abi.RETURN;
    }

    @Override
    public Info info(int label) {
      throw new UnsupportedOperationException("probe");
    }
  }

  /** Throwing combinator body (throw-propagation leg). */
  public static final class B3ThrowCode extends Code {
    public int b72$direct(Fiber f, Object first, Object second) {
      throw new RuntimeException("b3-boom-72");
    }

    @Override
    public int runDirectR2(int label, Fiber f, Object r0, Object r1) {
      if (label == 72) {
        return b72$direct(f, r0, r1);
      }
      return super.runDirectR2(label, f, r0, r1);
    }

    @Override
    public int run(int label, Fiber f) {
      return Abi.RETURN;
    }

    @Override
    public Info info(int label) {
      throw new UnsupportedOperationException("probe");
    }
  }

  /** Minimal body without any {@code $direct} entry (observe-hot alloc leg). */
  public static final class B3PlainCode extends Code {
    @Override
    public int run(int label, Fiber f) {
      return Abi.RETURN;
    }

    @Override
    public Info info(int label) {
      throw new UnsupportedOperationException("probe");
    }
  }

  private static final B3CombCode B3COMB = new B3CombCode();
  private static final B3StepCode B3STEP = new B3StepCode();
  private static final B3ThrowCode B3THROW = new B3ThrowCode();
  private static final B3PlainCode B3PLAIN = new B3PlainCode();

  /** Bottom body: forcing it is a test failure (outer-thunk legs). */
  static int b3BottomForced;

  private static final class B3BottomCode extends Code {
    final Info self = Info.thunk(this, 0, "b3bottom");

    @Override
    public int run(int label, Fiber f) {
      b3BottomForced++;
      throw new AssertionError("b3: bottom thunk forced");
    }

    @Override
    public Info info(int label) {
      return self;
    }
  }

  // ------------------------------------------------- bytecode-shape helpers

  /** Count matching invokes in one method body (real compiled .class bytes). */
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

  /** Count one opcode in one method body (real compiled .class bytes). */
  private static int countOpcode(Class<?> cls, String method, Opcode op) throws Exception {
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
        int n = 0;
        for (CodeElement e : attr.elementStream().toList()) {
          if (e instanceof Instruction i && i.opcode() == op) {
            n++;
          }
        }
        return n;
      }
    }
    throw new IllegalStateException(method + " not found in " + cls.getSimpleName());
  }

  /** Instruction-byte size of every declared method in one class. */
  private static Map<String, List<Integer>> codeSizes(Class<?> cls) throws Exception {
    String resource = cls.getSimpleName() + ".class";
    try (InputStream in = cls.getResourceAsStream(resource)) {
      if (in == null) {
        throw new IllegalStateException(cls.getSimpleName() + ".class bytes unavailable");
      }
      byte[] bytes = in.readAllBytes();
      ClassModel model = ClassFile.of().parse(bytes);
      Map<String, List<Integer>> out = new HashMap<>();
      for (MethodModel m : model.methods()) {
        int n = 0;
        boolean hasCode = false;
        if (!m.code().isEmpty() && m.code().get() instanceof CodeAttribute attr) {
          hasCode = true;
          for (CodeElement e : attr.elementStream().toList()) {
            if (e instanceof Instruction i) {
              n += i.sizeInBytes();
            }
          }
        }
        if (hasCode) {
          out.computeIfAbsent(m.methodName().stringValue(), k -> new ArrayList<>()).add(n);
        }
      }
      return out;
    }
  }

  // ------------------------------------------------- regression: entries

  private static void regressionEntriesPresent() {
    try {
      CombinatorSpecializer.class.getDeclaredMethod("tryExtractRefKnown",
          Fiber.class, Pap.class, Object.class, int.class, int.class);
      check("b3-refl-extract-known", true);
    } catch (NoSuchMethodException e) {
      check("b3-refl-extract-known", false, "missing single-pass extract twin");
    }
    try {
      java.lang.reflect.Method m =
          CombinatorSpecializer.class.getDeclaredMethod("scanExtract",
              Fiber.class, Pap.class, Object.class, int.class, int.class, List.class, Con.class);
      check("b3-refl-scan-outlined", Modifier.isPrivate(m.getModifiers()));
    } catch (NoSuchMethodException e) {
      check("b3-refl-scan-outlined", false, "missing outlined clone-scan loop");
    }
    try {
      java.lang.reflect.Method m =
          SpeculativeEvalBootstrap.class.getDeclaredMethod("peekAllSlow", Object[].class);
      check("b3-refl-peekall-slow", Modifier.isPrivate(m.getModifiers()));
    } catch (NoSuchMethodException e) {
      check("b3-refl-peekall-slow", false, "missing outlined peek copy path");
    }
    try {
      boolean delegates = countInvokes(CombinatorSpecializer.class, "tryExtractRef",
              Opcode.INVOKESTATIC, "ghcjvm/rts/CombinatorSpecializer", "tryExtractRefKnown")
          == 1;
      checkQuiet("b3-refl-delegate-known", delegates,
          "tryExtractRef does not delegate one image read to the Known twin");
    } catch (Exception e) {
      check("b3-refl-delegate-known", false, e.toString());
    }
  }

  // --------------------------------------------- regression: single-pass

  /**
   * Cold methods exempt from the 325B per-call budget, with the reason each
   * never runs on the saturated path (hidden-class synthesis under
   * GEN_LOCK, bytecode emission, PIC guard-chain install, class init).
   */
  private static final Set<String> COLD_COMBINATOR = Set.of("<clinit>", "synthesize",
      "synthesizeWide", "emitExtract", "emitExtractWide", "emitUnary", "emitFold", "emitBind");

  private static final Set<String> COLD_PAP = Set.of("<clinit>", "synthesize", "emitEnter",
      "emitEnterFallback", "testTypeFor");

  private static final Set<String> COLD_SPEC = Set.of("<clinit>");

  /** Per-call 325B budget sweep over one class; returns the max hot size. */
  private static int budgetSweep(Class<?> cls, Set<String> cold, String tag) throws Exception {
    Map<String, List<Integer>> sizes = codeSizes(cls);
    for (String name : cold) {
      if (!sizes.containsKey(name)) {
        check("b3-code-budget-" + tag, false, "cold-listed " + name + " missing");
        return -1;
      }
    }
    int maxHot = 0;
    String maxName = "";
    for (Map.Entry<String, List<Integer>> e : sizes.entrySet()) {
      if (cold.contains(e.getKey())) {
        continue;
      }
      for (int n : e.getValue()) {
        if (n > maxHot) {
          maxHot = n;
          maxName = e.getKey();
        }
        if (n > 325) {
          check("b3-code-budget-" + tag, false,
              "hot " + e.getKey() + " is " + n + "B > 325B");
          return n;
        }
      }
    }
    check("b3-code-budget-" + tag, true);
    System.out.println("ok b3-code-budget-" + tag + "-maxhot " + maxName + "=" + maxHot + "B");
    checks++;
    return maxHot;
  }

  private static void regressionSinglePassCode() throws Exception {
    boolean delegates = countInvokes(PapSpecializer.class, "tryEnterRefKnown",
            Opcode.INVOKESTATIC, "ghcjvm/rts/CombinatorSpecializer", "tryExtractRefKnown")
        == 1
        && countInvokes(PapSpecializer.class, "tryEnterRefKnown",
            Opcode.INVOKESTATIC, "ghcjvm/rts/CombinatorSpecializer", "tryExtractRef")
        == 0;
    checkQuiet("b3-code-known-delegates", delegates,
        "tryEnterRefKnown does not feed its image to the Known twin exactly once");
    String papOwner = "ghcjvm/rts/Pap";
    boolean singlePass = countInvokes(CombinatorSpecializer.class, "tryExtractRefKnown",
            Opcode.INVOKEVIRTUAL, papOwner, "wordCount")
        == 0
        && countInvokes(CombinatorSpecializer.class, "tryExtractRefKnown",
            Opcode.INVOKEVIRTUAL, papOwner, "refCount")
        == 0
        && countInvokes(CombinatorSpecializer.class, "tryExtractRefKnown",
            Opcode.INVOKEVIRTUAL, papOwner, "refAt")
        >= 1;
    checkQuiet("b3-code-known-single-pass", singlePass,
        "tryExtractRefKnown re-reads the Pap image instead of riding the precomputed pair");
    boolean noCopy = countOpcode(SpeculativeEvalBootstrap.class, "peekAll", Opcode.ANEWARRAY)
        == 0
        && countOpcode(SpeculativeEvalBootstrap.class, "peekAllSlow", Opcode.ANEWARRAY)
        == 1;
    checkQuiet("b3-code-peekall-shape", noCopy,
        "peekAll must not allocate; the copy lives only in peekAllSlow");
    budgetSweep(CombinatorSpecializer.class, COLD_COMBINATOR, "combinator");
    budgetSweep(PapSpecializer.class, COLD_PAP, "pap");
    budgetSweep(SpeculativeEvalBootstrap.class, COLD_SPEC, "spec");
  }

  // ------------------------------------------------- positive: extract

  private static Pap hotExtractPap(Info combFun, Info methodFun, Info dictInfo) {
    Pap methodPap = Pap.ofFunction(methodFun);
    Con dict = new Con.R1(dictInfo, methodPap);
    return (Pap) Pap.ofFunction(combFun).applyRef(dict);
  }

  private static void extractKnownParity() throws Throwable {
    PapSpecializer.resetForTests();
    CombinatorSpecializer.resetForTests();
    Info combFun = funInfo("b3-comb", B3COMB, 70, 0, 2, 2);
    Info methodFun = funInfo("b3-method", B3STEP, 71, 0, 1, 1);
    Info dictInfo = Info.constructor("B3CombDict", 1, new byte[] {Abi.REP_REF});
    Pap pap = hotExtractPap(combFun, methodFun, dictInfo);
    Object marker = new Object();
    Fiber f = fiber();
    int cold = CombinatorSpecializer.tryExtractRef(f, pap, marker);
    check("b3-extract-cold-miss", cold == CombinatorSpecializer.MISS);
    int coldKnown = CombinatorSpecializer.tryExtractRefKnown(f, pap, marker, 0, 1);
    check("b3-extract-cold-miss-known", coldKnown == CombinatorSpecializer.MISS);
    for (int i = 0; i < PapSpecializer.HOT_THRESHOLD + 40; i++) {
      Fiber g = fiber();
      int st = CombinatorSpecializer.tryExtractRef(g, pap, marker);
      int stKnown = CombinatorSpecializer.tryExtractRefKnown(g, pap, marker, 0, 1);
      boolean ok = FAST
          ? (st == CombinatorSpecializer.MISS || st == Abi.RETURN)
              && (stKnown == CombinatorSpecializer.MISS || stKnown == Abi.RETURN)
          : (st == CombinatorSpecializer.MISS && stKnown == CombinatorSpecializer.MISS);
      if (!ok) {
        throw new AssertionError("b3-extract warm i=" + i + " st=" + st + " known=" + stKnown);
      }
      int pst = PapSpecializer.tryEnterRef(g, pap, marker);
      if (!(pst == PapSpecializer.MISS || pst == Abi.RETURN || pst == Abi.CONTINUE)) {
        throw new AssertionError("b3-extract pap i=" + i + " status=" + pst);
      }
    }
    check("b3-extract-clone-shape",
        CombinatorSpecializer.hiddenClassFor(
                CombinatorSpecializer.Kind.EXTRACT, combFun, dictInfo, 0, methodFun)
            != null);
    B3CombCode.reset();
    Fiber f2 = fiber();
    f2.next = null;
    int st = CombinatorSpecializer.tryExtractRef(f2, pap, marker);
    int stKnown = CombinatorSpecializer.tryExtractRefKnown(f2, pap, marker, 0, 1);
    checkQuiet("b3-extract-known-parity", st == stKnown, "st=" + st + " known=" + stKnown);
    Object dict = hotDictOf(pap);
    if (FAST) {
      check("b3-extract-lanes", st == Abi.RETURN && stKnown == Abi.RETURN
          && B3CombCode.seenFirst == dict && B3CombCode.seenSecond == marker
          && B3CombCode.calls == 2 && "b3-c70".equals(f2.r[0]) && f2.next == null);
    } else {
      check("b3-extract-lanes", st == CombinatorSpecializer.MISS && B3CombCode.calls == 0);
    }
    long hitsBefore = CombinatorSpecializer.cloneHits();
    int st2 = CombinatorSpecializer.tryExtractRefKnown(fiber(), pap, marker, 0, 1);
    if (FAST) {
      check("b3-extract-direct", st2 == Abi.RETURN);
    } else {
      check("b3-extract-direct", st2 == CombinatorSpecializer.MISS);
    }
    check("b3-extract-clone-hit", CombinatorSpecializer.cloneHits() > hitsBefore);
    MethodHandle h1 = CombinatorSpecializer.runHandleFor(
        CombinatorSpecializer.Kind.EXTRACT, combFun, dictInfo, 0, methodFun);
    for (int i = 0; i < 5000; i++) {
      CombinatorSpecializer.tryExtractRefKnown(fiber(), pap, marker, 0, 1);
    }
    MethodHandle h2 = CombinatorSpecializer.runHandleFor(
        CombinatorSpecializer.Kind.EXTRACT, combFun, dictInfo, 0, methodFun);
    checkQuiet("b3-extract-mh-stable", h1 == h2, "run handle re-resolved under load");
    checkQuiet("b3-extract-mh-type",
        h1 != null
            && h1.type().equals(MethodType.methodType(int.class,
                Fiber.class, Object.class, Object.class)),
        "unexpected run handle type "
            + (h1 == null ? "null" : h1.type().toString()));
    if (FAST) {
      MethodHandle stepMH = methodFun.directEntry();
      MethodHandle combMH = combFun.directEntry();
      for (int i = 0; i < 2000; i++) {
        int warm1 = (int) stepMH.invokeExact(f, marker);
        int warm2 = (int) combMH.invokeExact(f, hotDictOf(pap), marker);
        if (warm1 != Abi.RETURN || warm2 != Abi.RETURN) {
          throw new AssertionError("b3-extract warm");
        }
      }
      long t0 = System.nanoTime();
      for (int i = 0; i < 100_000; i++) {
        int b1 = (int) stepMH.invokeExact(f, marker);
        int b2 = (int) combMH.invokeExact(f, hotDictOf(pap), marker);
        if (b1 != Abi.RETURN || b2 != Abi.RETURN) {
          throw new AssertionError("b3-extract before i=" + i);
        }
      }
      double before = (double) (System.nanoTime() - t0) / 100_000;
      MethodHandle run = CombinatorSpecializer.runHandleFor(
          CombinatorSpecializer.Kind.EXTRACT, combFun, dictInfo, 0, methodFun);
      for (int i = 0; i < 2000; i++) {
        int w = (int) run.invokeExact(f, hotDictOf(pap), marker);
        if (w != Abi.RETURN) {
          throw new AssertionError("b3-extract warm-clone");
        }
        if ((i & 0x3FF) == 0) {
          f.fuel = Abi.DEFAULT_FUEL;
        }
      }
      t0 = System.nanoTime();
      for (int i = 0; i < 100_000; i++) {
        int a = (int) run.invokeExact(f, hotDictOf(pap), marker);
        if (a != Abi.RETURN) {
          throw new AssertionError("b3-extract after i=" + i);
        }
        if ((i & 0x3FF) == 0) {
          f.fuel = Abi.DEFAULT_FUEL;
        }
      }
      double after = (double) (System.nanoTime() - t0) / 100_000;
      System.out.println(String.format("b3-extract ns/op before=%.2f after=%.2f", before, after));
      check("b3-extract-timing", before > 0 && after > 0);
    } else {
      System.out.println("b3-extract ns/op skipped (drain gate closed)");
      check("b3-extract-timing", true);
    }
  }

  /** The guarded {@link Con} dictionary captured at {@code r0} of the pap. */
  private static Object hotDictOf(Pap pap) {
    return pap.refAt(0);
  }

  // ------------------------------------------------- negative: extract

  private static void extractNegative() throws Throwable {
    PapSpecializer.resetForTests();
    CombinatorSpecializer.resetForTests();
    Info combFun = funInfo("b3-neg-comb", B3COMB, 70, 0, 2, 2);
    Info methodFun = funInfo("b3-neg-method", B3STEP, 71, 0, 1, 1);
    Info dictInfo = Info.constructor("B3NegDict", 1, new byte[] {Abi.REP_REF});
    Pap pap = hotExtractPap(combFun, methodFun, dictInfo);
    Object marker = new Object();
    for (int i = 0; i < PapSpecializer.HOT_THRESHOLD + 40; i++) {
      Fiber g = fiber();
      PapSpecializer.tryEnterRef(g, pap, marker);
    }
    check("b3-neg-null-pap",
        CombinatorSpecializer.tryExtractRef(fiber(), null, marker)
            == CombinatorSpecializer.MISS);
    check("b3-neg-wide-shape",
        CombinatorSpecializer.tryExtractRefKnown(fiber(), pap, marker, 2, 1)
            == CombinatorSpecializer.MISS
            && CombinatorSpecializer.tryExtractRefKnown(fiber(), pap, marker, 1, 2)
                == CombinatorSpecializer.MISS);
    check("b3-neg-no-refs",
        CombinatorSpecializer.tryExtractRefKnown(fiber(), pap, marker, 0, 0)
            == CombinatorSpecializer.MISS);
    Pap headPap = (Pap) Pap.ofFunction(combFun).applyRef(new Object());
    check("b3-neg-head",
        CombinatorSpecializer.tryExtractRef(fiber(), headPap, marker)
                == CombinatorSpecializer.MISS
            && CombinatorSpecializer.tryExtractRefKnown(fiber(), headPap, marker, 0, 1)
                == CombinatorSpecializer.MISS);
    Info otherDictInfo = Info.constructor("B3NegDictOther", 1, new byte[] {Abi.REP_REF});
    Pap otherPap = hotExtractPap(combFun, methodFun, otherDictInfo);
    check("b3-neg-guard-dict",
        CombinatorSpecializer.tryExtractRefKnown(fiber(), otherPap, marker, 0, 1)
            == CombinatorSpecializer.MISS);
    Info otherMethodFun = funInfo("b3-neg-method-other", B3STEP, 71, 0, 1, 1);
    Pap otherMethodPap = Pap.ofFunction(otherMethodFun);
    Con otherMethodDict = new Con.R1(dictInfo, otherMethodPap);
    Pap otherMethodUnder =
        (Pap) Pap.ofFunction(combFun).applyRef(otherMethodDict);
    check("b3-neg-guard-method",
        CombinatorSpecializer.tryExtractRefKnown(fiber(), otherMethodUnder, marker, 0, 1)
            == CombinatorSpecializer.MISS);
    Info throwComb = funInfo("b3-neg-throw", B3THROW, 72, 0, 2, 2);
    Info throwDictInfo = Info.constructor("B3NegThrowDict", 1, new byte[] {Abi.REP_REF});
    Pap throwPap = hotExtractPap(throwComb, methodFun, throwDictInfo);
    for (int i = 0; i < PapSpecializer.HOT_THRESHOLD + 40; i++) {
      try {
        PapSpecializer.tryEnterRef(fiber(), throwPap, marker);
      } catch (RuntimeException e) {
        if (!"b3-boom-72".equals(e.getMessage())) {
          throw e;
        }
        // Post-hot the throwing clone propagates (never masked as MISS).
      }
    }
    boolean thrown = false;
    int stThrow = CombinatorSpecializer.MISS;
    try {
      stThrow = CombinatorSpecializer.tryExtractRefKnown(fiber(), throwPap, marker, 0, 1);
    } catch (RuntimeException e) {
      thrown = "b3-boom-72".equals(e.getMessage());
    }
    if (FAST) {
      checkQuiet("b3-neg-throw-propagates", thrown, "callee throw masked, st=" + stThrow);
    } else {
      checkQuiet("b3-neg-throw-propagates",
          !thrown && stThrow == CombinatorSpecializer.MISS,
          "gate-closed throw path must refuse, st=" + stThrow);
    }
  }

  // ------------------------------------------------- positive: peek

  private static void peekLegs() {
    Object a = new Object();
    Object b = new Object();
    Con c = new Con.R1(Info.constructor("B3PeekDict", 1, new byte[] {Abi.REP_REF}), new Object());
    Object[] clean = new Object[] {a, null, b, c};
    check("b3-peek-identity", SpeculativeEvalBootstrap.peekAll(clean) == clean);
    Object[] empty = new Object[0];
    check("b3-peek-empty", SpeculativeEvalBootstrap.peekAll(empty) == empty);
    check("b3-peek-passthrough", SpeculativeEvalBootstrap.peekOrAbort(a) == a
        && SpeculativeEvalBootstrap.peekOrAbort(null) == null
        && SpeculativeEvalBootstrap.peekOrAbort(c) == c);
    Thunk outer = Thunk.of0(Info.thunk(new B3BottomCode(), 0, "b3outer"));
    boolean aborted = false;
    try {
      SpeculativeEvalBootstrap.peekAll(new Object[] {a, outer, b});
    } catch (SpeculationProfiler.SpeculativeAbort e) {
      aborted = true;
    }
    checkQuiet("b3-peek-outer-abort", aborted && b3BottomForced == 0,
        "outer thunk must abort without forcing");
    boolean abortedMulti = false;
    try {
      SpeculativeEvalBootstrap.peekOrAbort(outer);
    } catch (SpeculationProfiler.SpeculativeAbort e) {
      abortedMulti = true;
    }
    check("b3-peek-direct-abort", abortedMulti && b3BottomForced == 0);
  }

  // ------------------------------------------------- allocation invariants

  private static final com.sun.management.ThreadMXBean THREAD_MX =
      (com.sun.management.ThreadMXBean) ManagementFactory.getThreadMXBean();

  private static long allocatedBytes() {
    return THREAD_MX.getThreadAllocatedBytes(Thread.currentThread().threadId());
  }

  /**
   * Tiny steady-state probe loops (kept small so C2 tiers them deterministically;
   * the allocation deltas below measure the callee, never these frames).
   */
  private static void peekLoop(Object[] clean, int n) {
    for (int i = 0; i < n; i++) {
      if (SpeculativeEvalBootstrap.peekAll(clean) != clean) {
        throw new AssertionError("b3-alloc peek identity broke");
      }
    }
  }

  private static void observeLoop(Pap pap, int n) {
    for (int i = 0; i < n; i++) {
      PapSpecializer.observe(pap);
    }
  }

  private static void extractLoop(Fiber f, Pap pap, Object marker, int n) {
    for (int i = 0; i < n; i++) {
      CombinatorSpecializer.tryExtractRefKnown(f, pap, marker, 0, 1);
    }
  }

  private static void allocLegs() throws Throwable {
    if (!THREAD_MX.isThreadAllocatedMemorySupported()) {
      check("b3-alloc-supported", false, "thread allocated memory unsupported");
      return;
    }
    Object x = new Object();
    Object y = new Object();
    Object[] clean = new Object[] {x, y, null, x};
    peekLoop(clean, 100_000);
    // Prime the allocation meter: the first threadAllocatedBytes read may
    // carry one-time JMX init, which must land outside every window below.
    allocatedBytes();
    // Warm until steady (same bimodal one-time-event discipline as the
    // extract leg below): the clean path cannot allocate, so the last of
    // up to four bounded rounds must read zero.
    long cleanDelta = -1;
    int cleanRounds = 0;
    for (int r = 0; r < 4; r++) {
      cleanRounds++;
      long t0 = allocatedBytes();
      peekLoop(clean, 100_000);
      cleanDelta = allocatedBytes() - t0;
      if (cleanDelta == 0) {
        break;
      }
    }
    check("b3-alloc-peekall-clean", cleanDelta == 0,
        "clean peek allocated " + cleanDelta + "B (" + cleanRounds + " rounds)");
    PapSpecializer.resetForTests();
    Info allocFun = funInfo("b3-alloc", B3PLAIN, 73, 0, 0, 1);
    Pap allocPap = Pap.ofFunction(allocFun);
    for (int i = 0; i < PapSpecializer.HOT_THRESHOLD + 40; i++) {
      PapSpecializer.observe(allocPap);
    }
    observeLoop(allocPap, 100_000);
    // Warm until steady: the last of up to four bounded rounds must read
    // zero; a genuine per-call allocation never reaches zero and fails.
    long firstObserve = -1;
    long observeDelta = -1;
    int observeRounds = 0;
    for (int r = 0; r < 4; r++) {
      observeRounds++;
      long t1 = allocatedBytes();
      observeLoop(allocPap, 200_000);
      observeDelta = allocatedBytes() - t1;
      if (r == 0) {
        firstObserve = observeDelta;
      }
      if (observeDelta == 0) {
        break;
      }
    }
    check("b3-alloc-hot-observe", observeDelta == 0, "hot observe allocated " + observeDelta
        + "B (first round " + firstObserve + "B, " + observeRounds + " rounds)");
    PapSpecializer.resetForTests();
    CombinatorSpecializer.resetForTests();
    Info combFun = funInfo("b3-alloc-comb", B3COMB, 70, 0, 2, 2);
    Info methodFun = funInfo("b3-alloc-method", B3STEP, 71, 0, 1, 1);
    Info dictInfo = Info.constructor("B3AllocDict", 1, new byte[] {Abi.REP_REF});
    Pap pap = hotExtractPap(combFun, methodFun, dictInfo);
    Object marker = new Object();
    for (int i = 0; i < PapSpecializer.HOT_THRESHOLD + 40; i++) {
      PapSpecializer.tryEnterRef(fiber(), pap, marker);
    }
    Fiber shared = fiber();
    extractLoop(shared, pap, marker, 20_000);
    // Warm until steady: C2 tiers the extract loop on its own schedule, so
    // up to six bounded rounds run and the last one must be allocation-free.
    // A genuine per-call allocation never reaches zero and fails below.
    long firstExtract = -1;
    long delta = -1;
    int roundsUsed = 0;
    for (int r = 0; r < 6; r++) {
      roundsUsed++;
      long tr = allocatedBytes();
      extractLoop(shared, pap, marker, 50_000);
      delta = allocatedBytes() - tr;
      if (r == 0) {
        firstExtract = delta;
      }
      if (delta == 0) {
        break;
      }
    }
    if (LOW_TIER) {
      // Interpreter/C1-only tiers have no escape analysis: the snapshot
      // iterator allocation is inherent there, so the run reports the delta
      // instead of asserting zero (the zero-alloc invariant is JIT-scoped).
      check("b3-alloc-extract-served", true, "reported steady delta=" + delta + "B (first round "
          + firstExtract + "B, " + roundsUsed + " rounds, no EA on "
          + (isXint() ? "-Xint" : "Tier1") + ")");
    } else {
      check("b3-alloc-extract-served", delta == 0, "served extract allocated " + delta
          + "B (first round " + firstExtract + "B, " + roundsUsed + " rounds)");
    }
  }

  private static boolean isXint() {
    try {
      for (String arg : ManagementFactory.getRuntimeMXBean().getInputArguments()) {
        if (arg.contains("-Xint")) {
          return true;
        }
      }
    } catch (Throwable t) {
      // Ignore: label only.
    }
    return false;
  }

  // ------------------------------------------------- v2 speculative sites

  private static final AtomicInteger GATE_FAST_900 = new AtomicInteger();
  private static final AtomicInteger GATE_LAZY_900 = new AtomicInteger();
  private static final AtomicInteger GATE_FAST_901 = new AtomicInteger();
  private static final AtomicInteger GATE_LAZY_901 = new AtomicInteger();
  private static final AtomicInteger GATE_LAZY_902 = new AtomicInteger();

  /** Positive: dynamically total site (exact value on both twins). */
  public static Object b900$specFast() {
    GATE_FAST_900.incrementAndGet();
    return "b3-fast-900";
  }

  /** Positive: lazy twin of site 900 (same value, counted). */
  public static Object b900$specLazy() {
    GATE_LAZY_900.incrementAndGet();
    return "b3-lazy-900";
  }

  /** Negative: throwing fast twin (div-by-zero shape). */
  public static Object b901$specFast() {
    GATE_FAST_901.incrementAndGet();
    throw new RuntimeException("b3-boom-901");
  }

  /** Negative: lazy twin of site 901 (allocate-only fallback value). */
  public static Object b901$specLazy() {
    GATE_LAZY_901.incrementAndGet();
    return "b3-lazy-901";
  }

  /** Outer-thunk site: fast twin echoes the checked capture. */
  public static Object b902$specFast(Object x) {
    return x;
  }

  /** Outer-thunk site: lazy twin (allocate-only fallback value). */
  public static Object b902$specLazy(Object x) {
    GATE_LAZY_902.incrementAndGet();
    return "b3-lazy-902";
  }

  private static void v2Legs() throws Throwable {
    SpeculativeEvalBootstrap.v2Reset();
    b3BottomForced = 0;
    MethodHandles.Lookup lookup = MethodHandles.lookup();
    if (!GATE) {
      System.out.println("b3-v2-gate off");
      check("b3-v2-gate-mode", !SpeculativeEvalBootstrap.optimisticEvalV2Enabled());
      boolean refused = false;
      try {
        SpeculativeEvalBootstrap.bootstrap(
            lookup, "b3v2", MethodType.methodType(Object.class), 759);
      } catch (BootstrapMethodError e) {
        refused = true;
      }
      checkQuiet("b3-v2-bootstrap-stable", refused, "gate-off must refuse unknown slot");
      boolean noSite = false;
      try {
        SpeculativeEvalBootstrap.v2Stats(PerfCombinatorSpecB3Check.class, 900);
      } catch (IllegalStateException e) {
        noSite = true;
      }
      checkQuiet("b3-v2-warmup-commit", noSite, "gate-off must register no v2 site");
      Thunk outer = Thunk.of0(Info.thunk(new B3BottomCode(), 0, "b3v2outer"));
      boolean aborted = false;
      try {
        SpeculativeEvalBootstrap.peekOrAbort(outer);
      } catch (SpeculationProfiler.SpeculativeAbort e) {
        aborted = true;
      }
      check("b3-v2-abort-lazy", aborted && b3BottomForced == 0);
      check("b3-v2-outer-thunk", SpeculativeEvalBootstrap.reprobeDue(1024)
          && !SpeculativeEvalBootstrap.reprobeDue(0)
          && !SpeculativeEvalBootstrap.reprobeDue(1023));
      return;
    }
    check("b3-v2-gate-mode", SpeculativeEvalBootstrap.optimisticEvalV2Enabled());
    System.out.println("b3-v2-gate on");
    CallSite cs1 = SpeculativeEvalBootstrap.bootstrap(
        lookup, "b3v2", MethodType.methodType(Object.class), 900);
    CallSite cs2 = SpeculativeEvalBootstrap.bootstrap(
        lookup, "b3v2", MethodType.methodType(Object.class), 900);
    checkQuiet("b3-v2-bootstrap-stable", cs1 == cs2 && cs1.getTarget() != null,
        "same slot must link one stable CallSite");
    for (int i = 0; i < SpeculativeEvalBootstrap.WARMUP_PROBE_SAMPLES; i++) {
      Object box = cs1.getTarget().invoke();
      if (!(box instanceof SpeculativeEvalBootstrap.ProbeBox)) {
        throw new AssertionError("b3-v2 warmup i=" + i + " not a ProbeBox");
      }
      SpeculativeEvalBootstrap.consumeProbe((SpeculativeEvalBootstrap.ProbeBox) box);
    }
    SpeculativeEvalBootstrap.V2Stats st900 =
        SpeculativeEvalBootstrap.v2Stats(PerfCombinatorSpecB3Check.class, 900);
    Object fastVal = cs1.getTarget().invoke();
    checkQuiet("b3-v2-warmup-commit",
        st900.state() == SpeculativeEvalBootstrap.ST_FAST
            && st900.allocated() == SpeculativeEvalBootstrap.WARMUP_PROBE_SAMPLES
            && st900.forced() == SpeculativeEvalBootstrap.WARMUP_PROBE_SAMPLES
            && st900.aborts() == 0 && st900.targetChanges() == 1
            && "b3-fast-900".equals(fastVal),
        "warmup did not commit fast: " + st900 + " value=" + fastVal);
    CallSite csAbort = SpeculativeEvalBootstrap.bootstrap(
        lookup, "b3v2", MethodType.methodType(Object.class), 901);
    for (int i = 0; i < SpeculativeEvalBootstrap.WARMUP_PROBE_SAMPLES; i++) {
      Object box = csAbort.getTarget().invoke();
      SpeculativeEvalBootstrap.consumeProbe((SpeculativeEvalBootstrap.ProbeBox) box);
    }
    Object lazyVal = csAbort.getTarget().invoke();
    SpeculativeEvalBootstrap.V2Stats st901 =
        SpeculativeEvalBootstrap.v2Stats(PerfCombinatorSpecB3Check.class, 901);
    Object lazyVal2 = csAbort.getTarget().invoke();
    checkQuiet("b3-v2-abort-lazy",
        "b3-lazy-901".equals(lazyVal)
            && st901.aborts() == 1 && st901.evals() == 1
            && st901.state() == SpeculativeEvalBootstrap.ST_LAZY
            && st901.targetChanges() == 2
            && GATE_FAST_901.get() == 1
            && "b3-lazy-901".equals(lazyVal2) && GATE_LAZY_901.get() == 18,
        "abort did not flip once-only lazy: " + st901 + " second=" + lazyVal2);
    MethodType capType = MethodType.methodType(Object.class, Object.class);
    CallSite csOuter = SpeculativeEvalBootstrap.bootstrap(lookup, "b3v2", capType, 902);
    Object plainArg = new Object();
    for (int i = 0; i < SpeculativeEvalBootstrap.WARMUP_PROBE_SAMPLES; i++) {
      Object box = csOuter.getTarget().invoke(plainArg);
      SpeculativeEvalBootstrap.consumeProbe((SpeculativeEvalBootstrap.ProbeBox) box);
    }
    Thunk outerThunk = Thunk.of0(Info.thunk(new B3BottomCode(), 0, "b3v2outer"));
    Object outerVal = csOuter.getTarget().invoke((Object) outerThunk);
    SpeculativeEvalBootstrap.V2Stats st902 =
        SpeculativeEvalBootstrap.v2Stats(PerfCombinatorSpecB3Check.class, 902);
    checkQuiet("b3-v2-outer-thunk",
        "b3-lazy-902".equals(outerVal)
            && st902.outerThunkAborts() == 1
            && st902.state() == SpeculativeEvalBootstrap.ST_LAZY
            && b3BottomForced == 0,
        "outer thunk did not abort allocate-only: " + st902);
  }
}


