// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.io.InputStream;
import java.lang.classfile.ClassFile;
import java.lang.classfile.CodeModel;
import java.lang.classfile.MethodModel;
import java.lang.classfile.Opcode;
import java.lang.classfile.attribute.CodeAttribute;
import java.lang.classfile.instruction.InvokeInstruction;
import java.lang.invoke.MethodHandle;
import java.lang.invoke.MethodHandles;
import java.lang.invoke.MethodType;
import java.util.ArrayList;
import java.util.List;

/**
 * B3 higher-order apply check: cold-path outlining for C2/Graal saturation
 * parity on the {@code higher-order-pap}, {@code parser-comb}, {@code
 * digits-of-e}, and {@code nqueens} shapes.
 *
 * <p>See Note [B3 Cold-Path Outlining for C2/Graal] in {@link Apply}: the
 * hot saturated and known-arity {@code ap_1}..{@code ap_k} paths used to
 * exceed C2 {@code FreqInlineSize} (325 B) in {@link ApplyBootstrap#directVoid}
 * (497 B), {@code directWord}/{@code directRef} (379-382 B), {@code
 * tryDirectVoid} (368 B), the settled {@code directThunk*} heads (702-813 B),
 * and {@link Apply#foldDrained} (413 B), with the array-backed ({@code N})
 * and virtual fallback arms bloating every lane reader. The fix outlines
 * the cold arms (the {@code *Slow} lane twins, the shared {@code
 * recheckDirectThunk} torn-read probe, the per-site kind-split cascades,
 * the {@code forceDirectThunk*} evaluation blocks, and the {@code
 * storeDrained*}/{@code drainedSuffixReps} fill phases) with identical
 * order, values, faults, fuel, and explicit-stack discipline. No benchmark,
 * symbol, or constant special-casing; no new flags; async/checking/fuel/
 * clearing discipline unchanged (INV-STACK-001..005, INV-RTS-002).
 *
 * <p>INV-QUAL-007 triad mapping:
 * <ul>
 *   <li>regression: the {@code b3-refl-*} legs pin the new cold helpers
 *       (absent pre-fix), and the {@code b3-code-*} legs pin the hot
 *       methods at or under 325 B with the cold calls outlined (pre-fix
 *       sources keep the cold arms inline, so they fail these legs first
 *       and pass after).</li>
 *   <li>positive (+): exact 1..6 argument chains over word, reference, and
 *       mixed lanes (including double/float bit patterns carried on the
 *       word lane); over-saturated frame protocol; under-saturated
 *       thunk-returning PAPs (1-hop and chained indirections, slow-path
 *       oracle parity); {@code k = 2..4} drain combines (the split {@code
 *       foldDrained} path); paired A/B equivalence across the {@link
 *       Apply}, {@link Pap} ({@link Closure}), and {@link ApplyBootstrap}
 *       fast entries plus a bounded A/B timing comparison; zero heap
 *       allocation on every saturated/exact apply step; and the retained
 *       neighbor battery stays green.</li>
 *   <li>negative (-): null closures/frames, arity mismatch (oversaturated
 *       extension refused), truncated/corrupt stack frames (the drain walk
 *       stops fail-closed), illegal underflow (reserve exhaustion faults,
 *       never {@link StackOverflowError}), double-enter and malformed
 *       resume snaps, and direct-entry guard mismatches declining to the
 *       exact slow path.</li>
 * </ul>
 *
 * <p>Run in both default mode and with the fastRuntime system property
 * enabled: every leg is mode-aware and the tally line must match in both.
 */
public final class PerfPapApplyB3Check {
  private PerfPapApplyB3Check() {}

  private static final List<String> FAILURES = new ArrayList<>();

  private static void check(String name, boolean ok, String detail) {
    System.out.println((ok ? "ok " : "FAIL ") + name + (ok ? "" : ": " + detail));
    if (!ok) {
      FAILURES.add(name);
    }
  }

  private static final boolean FAST_RUNTIME =
      Boolean.getBoolean("ghcjvm.allowUserFfi") || Boolean.getBoolean("ghcjvm.fastRuntime");

  /** C2 default {@code FreqInlineSize}: the hot-path inlining budget. */
  private static final int INLINE_BUDGET = 325;

  public static int run() {
    FAILURES.clear();
    try {
      regressionHelpersPresent();
    } catch (Throwable t) {
      check("b3-refl-ran", false, t.toString());
    }
    try {
      regressionCodeBudget();
    } catch (Throwable t) {
      check("b3-code-ran", false, t.toString());
    }
    try {
      regressionColdOutlined();
    } catch (Throwable t) {
      check("b3-code-outline-ran", false, t.toString());
    }
    try {
      chainsOneToSix();
    } catch (Throwable t) {
      check("b3-chain-ran", false, t.toString());
    }
    try {
      overAndUnder();
    } catch (Throwable t) {
      check("b3-overunder-ran", false, t.toString());
    }
    try {
      carriers();
    } catch (Throwable t) {
      check("b3-carrier-ran", false, t.toString());
    }
    try {
      allocAndAB();
    } catch (Throwable t) {
      check("b3-alloc-ran", false, t.toString());
    }
    try {
      frameLayout();
    } catch (Throwable t) {
      check("b3-frame-ran", false, t.toString());
    }
    try {
      refusals();
    } catch (Throwable t) {
      check("b3-neg-ran", false, t.toString());
    }
    int n = FAILURES.size();
    if (n == 0) {
      System.out.println("ok perf-pap-apply-b3-triad (" + TOTAL_CHECKS + " checks)");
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

  /**
   * P0 probe-dispatch callee: a hand-built zero-lane function whose body
   * records entry and returns {@code CONTINUE}, so the {@code fastVoid}
   * direct probe has a real dispatch target through {@code invokeDirect0}
   * while the register path stays comparable lane by lane.
   */
  private static final class Probe0Code extends Code {
    private final Info self;

    Probe0Code(String name) {
      self = Info.block(this, 0, Abi.FUNCTION, name, 0, 0, 0, 0);
    }

    @Override
    public int run(int label, Fiber f) {
      directCalls++;
      return Abi.CONTINUE;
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
      if (!java.util.Objects.equals(f.r[i], want[i])) {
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

  private static void pushRefFrame(Fiber f, Object arg) {
    if (!f.reserve(0, 2)) {
      throw new AssertionError("ref frame reserve failed: " + f.faultMessage());
    }
    f.pushR(arg);
    f.pushInfo(ApplyFrame.ref());
  }

  private static void pushVoidFrame(Fiber f) {
    if (!f.reserve(0, 1)) {
      throw new AssertionError("void frame reserve failed: " + f.faultMessage());
    }
    f.pushInfo(ApplyFrame.voidFrame());
  }

  private static boolean isApplyFrame(Info info) {
    return info == ApplyFrame.word() || info == ApplyFrame.ref()
        || info == ApplyFrame.voidFrame();
  }

  /** True when running under the bytecode interpreter ({@code -Xint}). */
  private static boolean isInterpreted() {
    try {
      for (String arg :
          java.lang.management.ManagementFactory.getRuntimeMXBean().getInputArguments()) {
        if (arg.equals("-Xint")) {
          return true;
        }
      }
    } catch (SecurityException ignored) {
      // Fall through to the vm.info probe below.
    }
    return System.getProperty("java.vm.info", "").contains("interpreted");
  }

  /** Thunk already evaluated to {@code pap} (single hop). */
  private static Thunk evaluatedTo(String name, Pap pap) {
    Thunk t = new Thunk(thunkInfo(name));
    t.publish(pap);
    return t;
  }

  // --------------------------------- constant direct-entry probes
  //
  // These stand in for a callee's compiled {@code $direct} entry: the
  // kind-split dispatch must deliver exactly the captured lanes through
  // {@code invokeExact}. Single-threaded test use only.

  private static long seenW0;
  private static long seenW1;
  private static Object seenR0;
  private static Object seenR1;
  private static int directCalls;

  private static void resetDirectSeen() {
    seenW0 = 0L;
    seenW1 = 0L;
    seenR0 = null;
    seenR1 = null;
    directCalls = 0;
  }

  static int fakeDirectWW(Fiber f, long w0, long w1) {
    seenW0 = w0;
    seenW1 = w1;
    directCalls++;
    return Abi.CONTINUE;
  }

  static int fakeDirectWWR(Fiber f, long w0, long w1, Object r0) {
    seenW0 = w0;
    seenW1 = w1;
    seenR0 = r0;
    directCalls++;
    return Abi.CONTINUE;
  }

  static int fakeDirectRR(Fiber f, Object r0, Object r1) {
    seenR0 = r0;
    seenR1 = r1;
    directCalls++;
    return Abi.CONTINUE;
  }

  static int fakeDirect0(Fiber f) {
    directCalls++;
    return Abi.CONTINUE;
  }

  // ------------------------------------------ bytecode inspection helpers

  private static byte[] classBytes(Class<?> cls) throws Exception {
    String resource = cls.getName().replace('.', '/') + ".class";
    try (InputStream in = cls.getClassLoader().getResourceAsStream(resource)) {
      if (in == null) {
        throw new IllegalStateException(cls.getName() + " bytes unavailable");
      }
      return in.readAllBytes();
    }
  }

  /** Bytecode size (the {@code Code.code_length}) of one named method. */
  private static int codeSizeOf(Class<?> cls, String method) throws Exception {
    return codeLengthOf(classBytes(cls), method);
  }

  /** Max bytecode size across same-name overloads (e.g. the callDirects). */
  private static int maxCodeSizeOf(Class<?> cls, String method) throws Exception {
    byte[] bytes = classBytes(cls);
    int best = -1;
    for (MethodModel m : ClassFile.of().parse(bytes).methods()) {
      if (!m.methodName().stringValue().equals(method)) {
        continue;
      }
      if (m.code().isEmpty() || !(m.code().get() instanceof CodeAttribute)) {
        continue;
      }
      best = Math.max(best, codeLengthOf(bytes, m.methodName().stringValue(),
          m.methodType().stringValue()));
    }
    if (best < 0) {
      throw new IllegalStateException(method + " not found in " + cls.getSimpleName());
    }
    return best;
  }

  /**
   * Authoritative {@code Code.code_length} for one method, parsed straight
   * from the class file (constant pool + method table walk). When {@code
   * descriptor} is null the first same-name method wins; otherwise the
   * overload with the exact descriptor wins.
   */
  private static int codeLengthOf(byte[] d, String name) throws Exception {
    return codeLengthOf(d, name, null);
  }

  private static int codeLengthOf(byte[] d, String name, String descriptor) throws Exception {
    if (d[0] != (byte) 0xCA || d[1] != (byte) 0xFE
        || d[2] != (byte) 0xBA || d[3] != (byte) 0xBE) {
      throw new IllegalStateException("not a class file");
    }
    int pos = 8;
    int n = u2(d, pos);
    pos += 2;
    String[] cp = new String[n];
    int i = 1;
    while (i < n) {
      int tag = d[pos++] & 0xFF;
      switch (tag) {
        case 1 -> {
          int ln = u2(d, pos);
          pos += 2;
          cp[i] = new String(d, pos, ln, java.nio.charset.StandardCharsets.UTF_8);
          pos += ln;
        }
        case 7, 8, 16, 19, 20 -> pos += 2;
        case 3, 4, 9, 10, 11, 12, 17, 18 -> pos += 4;
        case 5, 6 -> {
          pos += 8;
          i++;
        }
        case 15 -> pos += 3;
        default -> throw new IllegalStateException("bad cp tag " + tag);
      }
      i++;
    }
    pos += 6;
    pos += 2 * u2(d, pos);
    pos += 2;
    int nf = u2(d, pos);
    pos += 2;
    for (int k = 0; k < nf; k++) {
      pos += 6;
      int na = u2(d, pos);
      pos += 2;
      for (int a = 0; a < na; a++) {
        pos += 2;
        pos += 4 + u4(d, pos);
      }
    }
    int nm = u2(d, pos);
    pos += 2;
    for (int k = 0; k < nm; k++) {
      pos += 2;
      String mName = cp[u2(d, pos)];
      pos += 2;
      String mDesc = cp[u2(d, pos)];
      pos += 2;
      int na = u2(d, pos);
      pos += 2;
      boolean match = mName.equals(name) && (descriptor == null || mDesc.equals(descriptor));
      int found = -1;
      for (int a = 0; a < na; a++) {
        String aName = cp[u2(d, pos)];
        pos += 2;
        int ln = u4(d, pos);
        pos += 4;
        if (match && found < 0 && aName.equals("Code")) {
          found = u4(d, pos + 4);
        }
        pos += ln;
      }
      if (match && found >= 0) {
        return found;
      }
    }
    throw new IllegalStateException(name + " has no Code attribute");
  }

  private static int u2(byte[] d, int p) {
    return ((d[p] & 0xFF) << 8) | (d[p + 1] & 0xFF);
  }

  private static int u4(byte[] d, int p) {
    return ((d[p] & 0xFF) << 24) | ((d[p + 1] & 0xFF) << 16)
        | ((d[p + 2] & 0xFF) << 8) | (d[p + 3] & 0xFF);
  }

  /**
   * Position of the first matching invocation in one method body (element
   * index over the code stream), or {@code -1} when absent. Orders
   * guard probes without pinning exact bytecode offsets.
   */
  private static int firstInvokeIndex(Class<?> cls, String method, Opcode op, String owner,
      String name) throws Exception {
    byte[] bytes = classBytes(cls);
    for (MethodModel m : ClassFile.of().parse(bytes).methods()) {
      if (!m.methodName().stringValue().equals(method)) {
        continue;
      }
      if (m.code().isEmpty() || !(m.code().get() instanceof CodeAttribute attr)) {
        throw new IllegalStateException(method + " has no Code attribute");
      }
      CodeModel code = attr;
      int idx = 0;
      for (var e : code.elementStream().toList()) {
        if (e instanceof InvokeInstruction ii
            && ii.opcode() == op
            && ii.owner().asInternalName().equals(owner)
            && ii.name().stringValue().equals(name)) {
          return idx;
        }
        idx++;
      }
      return -1;
    }
    throw new IllegalStateException(method + " not found in " + cls.getSimpleName());
  }

  /**
   * Wait for the JIT to go quiet (bounded) after the settle passes.
   * Settle counts trip C2 for the timing roots, but on a loaded box the
   * C2 thread may still be queued behind them when the measured rounds
   * begin; a C1-compiled timing root measures ~2-3x slower than its C2
   * twin, which a one-sided min-of gate reads as a fast-path regression.
   * Polling the compiler's total time until it stops growing ensures both
   * roots are compiled before round 0. Never hangs: vacated when the
   * bean is unsupported and capped at ten seconds either way. Untimed
   * warmup only; the measured kernels, rounds, and bounds are unchanged.
   */
  private static void awaitJitQuiescence() {
    java.lang.management.CompilationMXBean bean;
    try {
      bean = java.lang.management.ManagementFactory.getCompilationMXBean();
    } catch (Throwable t) {
      return;
    }
    if (bean == null || !bean.isCompilationTimeMonitoringSupported()) {
      return;
    }
    long deadline = System.nanoTime() + 10_000_000_000L;
    long last = Long.MIN_VALUE;
    int stable = 0;
    while (System.nanoTime() < deadline) {
      long total;
      try {
        total = bean.getTotalCompilationTime();
      } catch (Throwable t) {
        return;
      }
      if (total < 0) {
        return;
      }
      if (total == last) {
        if (++stable >= 3) {
          return;
        }
      } else {
        stable = 0;
        last = total;
      }
      try {
        Thread.sleep(50);
      } catch (InterruptedException ie) {
        Thread.currentThread().interrupt();
        return;
      }
    }
  }

  /** Count matching invocations in one method body. */
  private static int countInvokes(Class<?> cls, String method, Opcode op, String owner,
      String... names) throws Exception {
    byte[] bytes = classBytes(cls);
    for (MethodModel m : ClassFile.of().parse(bytes).methods()) {
      if (!m.methodName().stringValue().equals(method)) {
        continue;
      }
      if (m.code().isEmpty() || !(m.code().get() instanceof CodeAttribute attr)) {
        throw new IllegalStateException(method + " has no Code attribute");
      }
      CodeModel code = attr;
      int count = 0;
      for (var e : code.elementStream().toList()) {
        if (e instanceof InvokeInstruction ii
            && ii.opcode() == op
            && ii.owner().asInternalName().equals(owner)) {
          for (String target : names) {
            if (ii.name().stringValue().equals(target)) {
              count++;
            }
          }
        }
      }
      return count;
    }
    throw new IllegalStateException(method + " not found in " + cls.getSimpleName());
  }

  // ------------------------------------------------- regression: helpers

  private static void refl(Class<?> cls, String name, Class<?>... params) {
    try {
      cls.getDeclaredMethod(name, params);
      check("b3-refl-" + name, true, "");
    } catch (NoSuchMethodException e) {
      check("b3-refl-" + name, false, "missing cold-path helper");
    }
  }

  private static void regressionHelpersPresent() {
    // Apply lane-reader twins and drain fill phases.
    refl(Apply.class, "wordAtSlow", Pap.class, int.class);
    refl(Apply.class, "refAtSlow", Pap.class, int.class);
    refl(Apply.class, "copyWordsIntoSlow", Pap.class, long[].class, int.class);
    refl(Apply.class, "copyRefsIntoSlow", Pap.class, Object[].class, int.class);
    refl(Apply.class, "storeDrainedWords", long[].class, int.class,
        int.class, long.class, int.class, long.class, int.class, long.class,
        int.class, long.class);
    refl(Apply.class, "storeDrainedRefs", Object[].class, int.class,
        int.class, Object.class, int.class, Object.class, int.class, Object.class,
        int.class, Object.class);
    refl(Apply.class, "drainedSuffixReps", byte[].class,
        int.class, int.class, int.class, int.class);
    // Bootstrap shared recheck, kind splits, and force arms.
    refl(ApplyBootstrap.class, "recheckDirectThunk",
        Fiber.class, Object.class, Pap.class, int.class, int.class);
    refl(ApplyBootstrap.class, "tryDirectVoidWords", Fiber.class, Info.class, Pap.class, int.class);
    refl(ApplyBootstrap.class, "tryDirectVoidRefs", Fiber.class, Info.class, Pap.class, int.class);
    refl(ApplyBootstrap.class, "tryDirectVoidMixed",
        Fiber.class, Info.class, Pap.class, int.class, int.class);
    refl(ApplyBootstrap.class, "directVoidWords",
        Fiber.class, Pap.class, MethodHandle.class, int.class);
    refl(ApplyBootstrap.class, "directVoidRefs",
        Fiber.class, Pap.class, MethodHandle.class, int.class);
    refl(ApplyBootstrap.class, "directVoidMixed",
        Fiber.class, Pap.class, MethodHandle.class, int.class, int.class);
    refl(ApplyBootstrap.class, "directRefCaptured",
        Fiber.class, Pap.class, Object.class, MethodHandle.class, int.class, int.class);
    refl(ApplyBootstrap.class, "directWordCaptured",
        Fiber.class, Pap.class, long.class, MethodHandle.class, int.class, int.class);
    refl(ApplyBootstrap.class, "directRVCaptured",
        Fiber.class, Pap.class, Object.class, MethodHandle.class, int.class, int.class);
    refl(ApplyBootstrap.class, "directWVCaptured",
        Fiber.class, Pap.class, long.class, MethodHandle.class, int.class, int.class);
    refl(ApplyBootstrap.class, "forceDirectThunkRef", Fiber.class, Thunk.class, Object.class,
        MethodHandle.class, Info.class, int.class, int.class, MethodHandle.class);
    refl(ApplyBootstrap.class, "forceDirectThunkWord", Fiber.class, Thunk.class, long.class,
        MethodHandle.class, Info.class, int.class, int.class, MethodHandle.class);
    refl(ApplyBootstrap.class, "forceDirectThunkVoid", Fiber.class, Thunk.class,
        MethodHandle.class, Info.class, int.class, int.class, MethodHandle.class);
  }

  // ------------------------------------------------- regression: code budget

  /** Count matching checkcast/instanceof checks in one method body. */
  private static int countTypeChecks(Class<?> cls, String method, Opcode op, String internalName)
      throws Exception {
    byte[] bytes = classBytes(cls);
    for (MethodModel m : ClassFile.of().parse(bytes).methods()) {
      if (!m.methodName().stringValue().equals(method)) {
        continue;
      }
      if (m.code().isEmpty() || !(m.code().get() instanceof CodeAttribute attr)) {
        throw new IllegalStateException(method + " has no Code attribute");
      }
      int count = 0;
      for (var e : ((CodeModel) attr).elementStream().toList()) {
        if (e instanceof java.lang.classfile.instruction.TypeCheckInstruction t
            && t.opcode() == op
            && t.type().asInternalName().equals(internalName)) {
          count++;
        }
      }
      return count;
    }
    throw new IllegalStateException(method + " not found in " + cls.getSimpleName());
  }

  /** Assert every named method of a class fits the C2 inline budget. */
  private static int checkBudget(String[] names, Class<?> cls, String... methods) {
    int worst = 0;
    String worstName = "";
    for (String method : methods) {
      int size;
      try {
        size = codeLengthOf(classBytes(cls), method);
      } catch (Exception e) {
        check(names[0], false, method + ": " + e);
        return -1;
      }
      if (size > worst) {
        worst = size;
        worstName = method;
      }
      if (size > INLINE_BUDGET) {
        check(names[0], false, method + " is " + size + "B > " + INLINE_BUDGET + "B");
        return -1;
      }
    }
    check(names[0], true, "");
    System.out.println(names[1] + " max=" + worst + "B (" + worstName + ")");
    return worst;
  }

  private static void regressionCodeBudget() {
    String applyOwner = "ghcjvm/rts/Apply";
    // The fourteen unknown-function entries (generic + typed pairs).
    checkBudget(new String[] {"b3-code-apply-entry-budget", "b3-entry"},
        Apply.class, "applyWord", "applyRef", "applyRR", "applyRW", "applyWR", "applyWW",
        "apply1W", "apply1R", "apply2WW", "apply2RR", "apply2WR", "apply2RW",
        "applyVoid", "applyRefVoid", "applyWordVoid");
    // In-place drain + undersaturated combines (the foldDrained split path).
    checkBudget(new String[] {"b3-code-apply-drain-budget", "b3-drain"},
        Apply.class, "drainApply", "combineDrained", "combineDrained1", "combineDrained2",
        "combineDrained3", "combineDrained4", "foldDrained", "foldOneMore",
        "storeDrainedWords", "storeDrainedRefs", "drainedSuffixReps");
    // Lane readers and growers (the *Slow twins carry N/virtual).
    checkBudget(new String[] {"b3-code-apply-readers-budget", "b3-readers"},
        Apply.class, "wordAt", "refAt", "copyWordsInto", "copyRefsInto",
        "wordCountOf", "refCountOf", "argRepsOf", "infoOf", "grownWords", "grownRefs",
        "appendWordsTo", "appendRefsTo", "wordAtSlow", "refAtSlow",
        "copyWordsIntoSlow", "copyRefsIntoSlow");
    // Speculative probes, saturated installers, and faults.
    checkBudget(new String[] {"b3-code-apply-probes-budget", "b3-probes"},
        Apply.class, "tryDirectVoidKnown", "tryDirectWordKnown", "tryDirectRefKnown",
        "tryDirectRR", "tryDirectRW", "tryDirectWR", "tryDirectWW",
        "directGuard", "directGuardKnown", "directReturn",
        "enterSaturatedRR", "enterSaturatedRW", "enterSaturatedWR", "enterSaturatedWW",
        "enterSaturatedRef", "enterSaturatedWord", "enterOrDrainVoid",
        "enterThenApplyWord", "enterThenApplyRef", "enterThenApplyVoid",
        "resolveIndirectionPap", "peekIndirectionPap", "asPap", "finish");
    // PIC guards (bound checks only, no dispatch).
    checkBudget(new String[] {"b3-code-bootstrap-tests-budget", "b3-tests"},
        ApplyBootstrap.class, "testVoid", "testRef", "testWord", "testRR", "testRW",
        "testWR", "testWW", "testRV", "testWV",
        "testExactPap", "testExactVoid", "testExactRef", "testExactWord",
        "testThunkVoid", "testThunkRef", "testThunkWord");
    // PIC fast entries (guard-hit saturation, no entry handles).
    checkBudget(new String[] {"b3-code-bootstrap-fast-budget", "b3-fast"},
        ApplyBootstrap.class, "fastVoid", "fastRef", "fastWord", "fastRR", "fastRW",
        "fastWR", "fastWW", "fastRV", "fastWV");
    // PIC direct probes (scalar $direct dispatch).
    checkBudget(new String[] {"b3-code-bootstrap-try-budget", "b3-try"},
        ApplyBootstrap.class, "tryDirectVoid", "tryDirectRef", "tryDirectWord",
        "tryDirectRR", "tryDirectRW", "tryDirectWR", "tryDirectWW",
        "tryDirectVoidWords", "tryDirectVoidRefs", "tryDirectVoidMixed");
    // PIC bound-entry saturation targets (the kind-split methods).
    checkBudget(new String[] {"b3-code-bootstrap-direct-budget", "b3-direct"},
        ApplyBootstrap.class, "directVoid", "directRef", "directWord",
        "directRR", "directRW", "directWR", "directWW", "directRV", "directWV",
        "directVoidWords", "directVoidRefs", "directVoidMixed",
        "directRefCaptured", "directWordCaptured", "directRVCaptured", "directWVCaptured",
        "directThunkVoid", "directThunkRef", "directThunkWord", "recheckDirectThunk");
    // PIC register tails, guard target selection, and lane readers.
    checkBudget(new String[] {"b3-code-bootstrap-tails-budget", "b3-tails"},
        ApplyBootstrap.class, "enterRRRegisters", "enterRWRegisters",
        "enterWRRegisters", "enterWWRegisters", "directTargetFor", "guardPap",
        "matchesCounts", "noteShape", "hasDirectTarget");
    // Explicit-stack frames: ApplyFrame and the ApStack enter paths.
    try {
      Class<?> enter = Class.forName("ghcjvm.rts.ApStack$Enter");
      Class<?> marker = Class.forName("ghcjvm.rts.ApStack$ResumeMarker");
      checkBudget(new String[] {"b3-code-frame-budget", "b3-frame"},
          ApplyFrame.class, "run");
      int ew = codeLengthOf(classBytes(enter), "run");
      int mw = codeLengthOf(classBytes(marker), "run");
      int mu = codeLengthOf(classBytes(marker), "unwind");
      boolean ok = ew <= INLINE_BUDGET && mw <= INLINE_BUDGET && mu <= INLINE_BUDGET;
      check("b3-code-apstack-budget", ok,
          ok ? "" : ("enter=" + ew + " marker=" + mw + " unwind=" + mu));
    } catch (Exception e) {
      check("b3-code-apstack-budget", false, e.toString());
    }
    // Every bound-entry invokeExact stays a trivial forwarder.
    try {
      int worst = maxCodeSizeOf(ApplyBootstrap.class, "callDirect");
      check("b3-code-calldirect-budget", worst <= 64, "max=" + worst + "B");
    } catch (Exception e) {
      check("b3-code-calldirect-budget", false, e.toString());
    }
  }

  // ------------------------------------------------- regression: outlining

  private static void regressionColdOutlined() throws Exception {
    String applyOwner = "ghcjvm/rts/Apply";
    String bootstrapOwner = "ghcjvm/rts/ApplyBootstrap";
    // Lane readers keep no N cast and no bulk arraycopy inline.
    check("b3-code-wordat-outlined",
        countTypeChecks(Apply.class, "wordAt", Opcode.CHECKCAST, "ghcjvm/rts/Pap$N") == 0
            && countTypeChecks(Apply.class, "wordAtSlow", Opcode.CHECKCAST,
                "ghcjvm/rts/Pap$N") == 1,
        "N arm still inline in wordAt");
    check("b3-code-refat-outlined",
        countTypeChecks(Apply.class, "refAt", Opcode.CHECKCAST, "ghcjvm/rts/Pap$N") == 0
            && countTypeChecks(Apply.class, "refAtSlow", Opcode.CHECKCAST,
                "ghcjvm/rts/Pap$N") == 1,
        "N arm still inline in refAt");
    check("b3-code-copy-outlined",
        countInvokes(Apply.class, "copyWordsInto", Opcode.INVOKESTATIC,
                "java/lang/System", "arraycopy") == 0
            && countInvokes(Apply.class, "copyWordsIntoSlow", Opcode.INVOKESTATIC,
                "java/lang/System", "arraycopy") == 1
            && countInvokes(Apply.class, "copyRefsInto", Opcode.INVOKESTATIC,
                "java/lang/System", "arraycopy") == 0
            && countInvokes(Apply.class, "copyRefsIntoSlow", Opcode.INVOKESTATIC,
                "java/lang/System", "arraycopy") == 1,
        "bulk copy still inline");
    // Bound-entry targets route the torn-read recheck through one call.
    boolean recheckOk = true;
    for (String m : new String[] {"directVoid", "directRef", "directWord", "directRV",
        "directWV"}) {
      recheckOk &= countInvokes(ApplyBootstrap.class, m, Opcode.INVOKESTATIC,
              bootstrapOwner, "recheckDirectThunk") == 1
          && countInvokes(ApplyBootstrap.class, m, Opcode.INVOKESTATIC,
              applyOwner, "resolveIndirectionPap") == 0;
    }
    check("b3-code-direct-recheck-outlined", recheckOk, "recheck still inline");
    // Kind-split dispatches ride single-purpose helpers.
    check("b3-code-direct-split",
        countInvokes(ApplyBootstrap.class, "directVoid", Opcode.INVOKESTATIC,
                bootstrapOwner, "directVoidWords") == 1
            && countInvokes(ApplyBootstrap.class, "directVoid", Opcode.INVOKESTATIC,
                bootstrapOwner, "directVoidRefs") == 1
            && countInvokes(ApplyBootstrap.class, "directVoid", Opcode.INVOKESTATIC,
                bootstrapOwner, "directVoidMixed") == 1
            && countInvokes(ApplyBootstrap.class, "directRef", Opcode.INVOKESTATIC,
                bootstrapOwner, "directRefCaptured") == 1
            && countInvokes(ApplyBootstrap.class, "directWord", Opcode.INVOKESTATIC,
                bootstrapOwner, "directWordCaptured") == 1
            && countInvokes(ApplyBootstrap.class, "directRV", Opcode.INVOKESTATIC,
                bootstrapOwner, "directRVCaptured") == 1
            && countInvokes(ApplyBootstrap.class, "directWV", Opcode.INVOKESTATIC,
                bootstrapOwner, "directWVCaptured") == 1
            && countInvokes(ApplyBootstrap.class, "tryDirectVoid", Opcode.INVOKESTATIC,
                bootstrapOwner, "tryDirectVoidWords") == 1
            && countInvokes(ApplyBootstrap.class, "tryDirectVoid", Opcode.INVOKESTATIC,
                bootstrapOwner, "tryDirectVoidRefs") == 1
            && countInvokes(ApplyBootstrap.class, "tryDirectVoid", Opcode.INVOKESTATIC,
                bootstrapOwner, "tryDirectVoidMixed") == 1
            && countInvokes(ApplyBootstrap.class, "tryDirectVoid", Opcode.INVOKESTATIC,
                applyOwner, "wordAt") == 0
            && countInvokes(ApplyBootstrap.class, "tryDirectVoid", Opcode.INVOKESTATIC,
                applyOwner, "refAt") == 0
            && countInvokes(ApplyBootstrap.class, "tryDirectVoid", Opcode.INVOKEVIRTUAL,
                "ghcjvm/rts/Info", "invokeDirectW1R1") == 0
            && countInvokes(ApplyBootstrap.class, "tryDirectVoid", Opcode.INVOKEVIRTUAL,
                "ghcjvm/rts/Info", "invokeDirectW2R1") == 0
            && countInvokes(ApplyBootstrap.class, "tryDirectVoid", Opcode.INVOKEVIRTUAL,
                "ghcjvm/rts/Info", "invokeDirectW1R2") == 0
            && countInvokes(ApplyBootstrap.class, "tryDirectVoid", Opcode.INVOKEVIRTUAL,
                "ghcjvm/rts/Info", "invokeDirect0") == 1,
        "kind dispatch still inline");
    // P0 perf(pap-apply-b3sat-void-fix) regression: the null-entry decline
    // leads in tryDirectVoid (the entry probe precedes the shape and gate
    // probes in bytecode order), so entry-less callees decline before the
    // shape tableswitch pair and the fiber-gate loads run.
    int entryFirst = firstInvokeIndex(ApplyBootstrap.class, "tryDirectVoid",
        Opcode.INVOKEVIRTUAL, "ghcjvm/rts/Info", "directEntry");
    int shapeFirst = firstInvokeIndex(ApplyBootstrap.class, "tryDirectVoid",
        Opcode.INVOKESTATIC, bootstrapOwner, "isDirectShape");
    int gateFirst = firstInvokeIndex(ApplyBootstrap.class, "tryDirectVoid",
        Opcode.INVOKESTATIC, applyOwner, "drainGateOpen");
    check("b3-code-tryvoid-first",
        entryFirst >= 0 && shapeFirst >= 0 && gateFirst >= 0
            && entryFirst < shapeFirst && entryFirst < gateFirst,
        "entry=" + entryFirst + " shape=" + shapeFirst + " gate=" + gateFirst);
    // Drain fills and thunk evaluation ride out-of-line phases.
    check("b3-code-drain-split",
        countInvokes(Apply.class, "foldDrained", Opcode.INVOKESTATIC,
                applyOwner, "storeDrainedWords") == 1
            && countInvokes(Apply.class, "foldDrained", Opcode.INVOKESTATIC,
                applyOwner, "storeDrainedRefs") == 1
            && countInvokes(Apply.class, "foldDrained", Opcode.INVOKESTATIC,
                applyOwner, "drainedSuffixReps") == 1,
        "fill phases still inline in foldDrained");
    boolean forceOk = true;
    forceOk &= countInvokes(ApplyBootstrap.class, "directThunkRef", Opcode.INVOKESTATIC,
            bootstrapOwner, "forceDirectThunkRef") == 1;
    forceOk &= countInvokes(ApplyBootstrap.class, "directThunkWord", Opcode.INVOKESTATIC,
            bootstrapOwner, "forceDirectThunkWord") == 1;
    forceOk &= countInvokes(ApplyBootstrap.class, "directThunkVoid", Opcode.INVOKESTATIC,
            bootstrapOwner, "forceDirectThunkVoid") == 1;
    check("b3-code-thunk-split", forceOk, "force block still inline");
    // B3Sat single-pass fast entries: the guard-hit line performs one
    // inline Pap/identity/arity check (no guardPap call, no second thunk
    // probe), one shared (cw, cr) read lent to the probe below, and the
    // historical drainGateOpen-gated direct probe, specialization hook,
    // and Known register tail in the historical order — so default-mode
    // slowDirectEligible behavior is unchanged (see the dio-pic-fast*
    // legs) and C1 always inlines the small guard-hit line. Thunk/Info/
    // Con targets ride the Apply fallback with identical semantics.
    String specOwner = "ghcjvm/rts/PapSpecializer";
    String papOwner = "ghcjvm/rts/Pap";
    boolean singlePass = true;
    singlePass &= countInvokes(ApplyBootstrap.class, "fastVoid", Opcode.INVOKESTATIC,
            bootstrapOwner, "tryDirectVoid") == 1;
    singlePass &= countInvokes(ApplyBootstrap.class, "fastRef", Opcode.INVOKESTATIC,
            bootstrapOwner, "tryDirectRef") == 1;
    singlePass &= countInvokes(ApplyBootstrap.class, "fastWord", Opcode.INVOKESTATIC,
            bootstrapOwner, "tryDirectWord") == 1;
    singlePass &= countInvokes(ApplyBootstrap.class, "fastVoid", Opcode.INVOKESTATIC,
            specOwner, "tryEnterVoidKnown") == 1
        && countInvokes(ApplyBootstrap.class, "fastVoid", Opcode.INVOKESTATIC,
            papOwner, "enterWithVoidKnown") == 1;
    singlePass &= countInvokes(ApplyBootstrap.class, "fastRef", Opcode.INVOKESTATIC,
            specOwner, "tryEnterRefKnown") == 1
        && countInvokes(ApplyBootstrap.class, "fastRef", Opcode.INVOKESTATIC,
            papOwner, "enterWithRefKnown") == 1;
    singlePass &= countInvokes(ApplyBootstrap.class, "fastWord", Opcode.INVOKESTATIC,
            specOwner, "tryEnterWordKnown") == 1
        && countInvokes(ApplyBootstrap.class, "fastWord", Opcode.INVOKESTATIC,
            papOwner, "enterWithWordKnown") == 1;
    for (String m : new String[] {"fastVoid", "fastRef", "fastWord"}) {
      singlePass &= countInvokes(ApplyBootstrap.class, m, Opcode.INVOKESTATIC,
              bootstrapOwner, "guardPap") == 0
          && countInvokes(ApplyBootstrap.class, m, Opcode.INVOKESTATIC,
              applyOwner, "wordCountOf") == 1
          && countInvokes(ApplyBootstrap.class, m, Opcode.INVOKESTATIC,
              applyOwner, "refCountOf") == 1
          && countInvokes(ApplyBootstrap.class, m, Opcode.INVOKESTATIC,
              applyOwner, "directGateOpen") == 0
          && countInvokes(ApplyBootstrap.class, m, Opcode.INVOKESTATIC,
              applyOwner, "resolveIndirectionPap") == 0
          && countInvokes(ApplyBootstrap.class, m, Opcode.INVOKEVIRTUAL,
              papOwner, "resolvedFun") == 1;
    }
    // Each fast entry calls exactly its own lane probe (no cross-lane
    // dispatch on the guard-hit line).
    singlePass &= countInvokes(ApplyBootstrap.class, "fastVoid", Opcode.INVOKESTATIC,
            bootstrapOwner, "tryDirectRef") == 0
        && countInvokes(ApplyBootstrap.class, "fastVoid", Opcode.INVOKESTATIC,
            bootstrapOwner, "tryDirectWord") == 0
        && countInvokes(ApplyBootstrap.class, "fastRef", Opcode.INVOKESTATIC,
            bootstrapOwner, "tryDirectVoid") == 0
        && countInvokes(ApplyBootstrap.class, "fastRef", Opcode.INVOKESTATIC,
            bootstrapOwner, "tryDirectWord") == 0
        && countInvokes(ApplyBootstrap.class, "fastWord", Opcode.INVOKESTATIC,
            bootstrapOwner, "tryDirectVoid") == 0
        && countInvokes(ApplyBootstrap.class, "fastWord", Opcode.INVOKESTATIC,
            bootstrapOwner, "tryDirectRef") == 0;
    check("b3-fast-single-pass", singlePass, "fast entry re-reads the gate");
  }

  // --------------------------------------- positive: exact 1..6 chains

  private static void chainsOneToSix() {
    // Six-word chain: five undersaturated extensions then saturation.
    {
      Info fun = funInfo("b3-6w", 6, 0, 6);
      Info pi = Pap.descriptor("b3-6w/pap");
      Pap pap = Pap.of0(pi, fun, 6);
      Fiber f = fiber();
      boolean ok = true;
      for (int s = 0; s < 5 && ok; s++) {
        int st = Apply.applyWord(f, pap, 10L + s);
        ok = st == Abi.RETURN && f.r[0] instanceof Pap grown
            && grown.arityLeft == 5 - s;
        if (ok) {
          pap = (Pap) f.r[0];
        }
      }
      if (ok) {
        long fuelBefore = f.fuel;
        int st = Apply.applyWord(f, pap, 15L);
        ok = saturatedOk(st, fuelBefore, f.fuel) && f.next == fun
            && wordsAre(f, 10L, 11L, 12L, 13L, 14L, 15L);
      }
      check("b3-chain-6w", ok, "chain broke");
    }
    // Six-reference chain through the reference lane (N-backed past W2R2).
    {
      Info fun = funInfo("b3-6r", 0, 6, 6);
      Info pi = Pap.descriptor("b3-6r/pap");
      Pap pap = Pap.of0(pi, fun, 6);
      Fiber f = fiber();
      boolean ok = true;
      for (int s = 0; s < 5 && ok; s++) {
        int st = Apply.applyRef(f, pap, "vr" + s);
        ok = st == Abi.RETURN && f.r[0] instanceof Pap grown
            && grown.arityLeft == 5 - s;
        if (ok) {
          pap = (Pap) f.r[0];
        }
      }
      if (ok) {
        // The five-deep image exercises the array-backed lane twins.
        boolean wide = pap.shapeTag() == Pap.TAG_N;
        long fuelBefore = f.fuel;
        int st = Apply.applyRef(f, pap, "vr5");
        ok = wide && saturatedOk(st, fuelBefore, f.fuel) && f.next == fun
            && refsAre(f, "vr0", "vr1", "vr2", "vr3", "vr4", "vr5");
      }
      check("b3-chain-6r", ok, "chain broke");
    }
    // Mixed three-word/three-reference chain through alternating lanes.
    {
      Info fun = funInfo("b3-mixed", 3, 3, 6);
      Info pi = Pap.descriptor("b3-mixed/pap");
      Pap pap = Pap.of0(pi, fun, 6);
      Fiber f = fiber();
      boolean ok = Apply.applyWord(f, pap, 1L) == Abi.RETURN
          && f.r[0] instanceof Pap p1 && p1.arityLeft == 5
          && Apply.applyRef(f, p1, "a") == Abi.RETURN
          && f.r[0] instanceof Pap p2 && p2.arityLeft == 4
          && Apply.applyWord(f, p2, 2L) == Abi.RETURN
          && f.r[0] instanceof Pap p3 && p3.arityLeft == 3
          && Apply.applyRef(f, p3, "b") == Abi.RETURN
          && f.r[0] instanceof Pap p4 && p4.arityLeft == 2
          && Apply.applyWord(f, p4, 3L) == Abi.RETURN
          && f.r[0] instanceof Pap p5 && p5.arityLeft == 1;
      if (ok) {
        Fiber g = fiber();
        long fuelBefore = g.fuel;
        int st = Apply.applyRef(g, (Pap) f.r[0], "c");
        ok = saturatedOk(st, fuelBefore, g.fuel) && g.next == fun
            && wordsAre(g, 1L, 2L, 3L) && refsAre(g, "a", "b", "c");
      }
      check("b3-chain-mixed-3w3r", ok, "mixed chain broke");
    }
    // The same six-word chain through the Closure entry (post-asPap route).
    {
      Info fun = funInfo("b3-6w-cl", 6, 0, 6);
      Info pi = Pap.descriptor("b3-6w-cl/pap");
      Pap pap = Pap.of0(pi, fun, 6);
      Fiber f = fiber();
      boolean ok = true;
      for (int s = 0; s < 5 && ok; s++) {
        int st = pap.apply1W(f, 20L + s);
        ok = st == Abi.RETURN && f.r[0] instanceof Pap grown
            && grown.arityLeft == 5 - s;
        if (ok) {
          pap = (Pap) f.r[0];
        }
      }
      if (ok) {
        long fuelBefore = f.fuel;
        int st = pap.apply1W(f, 25L);
        ok = saturatedOk(st, fuelBefore, f.fuel) && f.next == fun
            && wordsAre(f, 20L, 21L, 22L, 23L, 24L, 25L);
      }
      check("b3-chain-closure", ok, "closure chain broke");
    }
    // The same six-word chain through the PIC fast entry (guard-hit route).
    {
      Info fun = funInfo("b3-6w-bs", 6, 0, 6);
      Info pi = Pap.descriptor("b3-6w-bs/pap");
      Pap pap = Pap.of0(pi, fun, 6);
      Fiber f = fiber();
      boolean ok = true;
      for (int s = 0; s < 5 && ok; s++) {
        int st = ApplyBootstrap.fastWord(f, pap, 30L + s, fun);
        ok = st == Abi.RETURN && f.r[0] instanceof Pap grown
            && grown.arityLeft == 5 - s;
        if (ok) {
          pap = (Pap) f.r[0];
        }
      }
      if (ok) {
        long fuelBefore = f.fuel;
        int st = ApplyBootstrap.fastWord(f, pap, 35L, fun);
        ok = saturatedOk(st, fuelBefore, f.fuel) && f.next == fun
            && wordsAre(f, 30L, 31L, 32L, 33L, 34L, 35L);
      }
      check("b3-chain-bootstrap", ok, "bootstrap chain broke");
    }
  }

  // --------------------------------------- positive: over/under saturation

  private static void overAndUnder() {
    // Oversaturation: two words onto an arity-1 PAP pushes one frame.
    {
      Info fun = funInfo("b3-over-ww", 3, 0, 3);
      Pap pap = Pap.ofW2(Pap.descriptor("b3-over-ww/pap"), fun, 1L, 2L, reps(0, 0), 1);
      Fiber f = fiber();
      long fuelBefore = f.fuel;
      int st = Apply.applyWW(f, pap, 3L, 4L);
      check("b3-over-2ww", saturatedOk(st, fuelBefore, f.fuel)
          && f.next == fun && wordsAre(f, 1L, 2L, 3L)
          && f.stackDepthWords() == 1 && f.stackDepthRefs() == 1,
          "status=" + st);
    }
    // Oversaturation: two refs onto an arity-1 PAP pushes one frame.
    {
      Info fun = funInfo("b3-over-rr", 0, 3, 3);
      Pap pap = Pap.ofR1(Pap.descriptor("b3-over-rr/pap"), fun, "a", reps(1), 1);
      Fiber f = fiber();
      long fuelBefore = f.fuel;
      int st = Apply.applyRR(f, pap, "b", "c");
      check("b3-over-2rr", saturatedOk(st, fuelBefore, f.fuel)
          && f.next == fun && refsAre(f, "a", "b")
          && f.stackDepthWords() == 0 && f.stackDepthRefs() == 2,
          "status=" + st);
    }
    // Ref saturation under a pending void frame: the marker frame stays.
    {
      Info fun = funInfo("b3-over-rv", 0, 2, 2);
      Pap pap = Pap.ofR1(Pap.descriptor("b3-over-rv/pap"), fun, "q", reps(1), 1);
      Fiber f = fiber();
      long fuelBefore = f.fuel;
      int st = Apply.applyRefVoid(f, pap, "z");
      check("b3-over-rv", saturatedOk(st, fuelBefore, f.fuel)
          && f.next == fun && refsAre(f, "q", "z")
          && f.stackDepthRefs() == 1,
          "status=" + st);
    }
    // Under-saturation through a 1-hop evaluated thunk (shortcut in fast
    // mode, enter-then-apply in default mode): same end states.
    {
      Info fun = funInfo("b3-thunk-1hop", 3, 0, 3);
      Info pi = Pap.descriptor("b3-thunk-1hop/pap");
      Pap pap = Pap.ofW2(pi, fun, 1L, 2L, reps(0, 0), 1);
      Fiber g = fiber();
      Thunk target = evaluatedTo("b3-t1", pap);
      int st = Apply.applyWord(g, target, 3L);
      // The fast shortcut saturates in place; the default path ENTERs with
      // the thunk on top (it must be entered before it can be applied).
      // Fuel is the resolver-plus-tail emergent debit (one per hop plus the
      // saturating tail), so these legs pin status, image, and entry only.
      boolean ok;
      if (FAST_RUNTIME) {
        ok = (st == Abi.CONTINUE || st == Abi.YIELD) && g.next == fun
            && wordsAre(g, 1L, 2L, 3L);
      } else {
        ok = st == Abi.ENTER && g.r[0] == target;
      }
      check("b3-under-thunk-1hop", ok, "status=" + st);
    }
    // Slow-path oracle parity for an unevaluated thunk: ENTER plus frames,
    // publish the PAP (its first evaluation's value), enter it, and run
    // each stacked ApplyFrame exactly as the dispatcher would.
    {
      Info fun = funInfo("b3-thunk-slow", 3, 0, 3);
      Info pi = Pap.descriptor("b3-thunk-slow/pap");
      Pap pap = Pap.ofW2(pi, fun, 4L, 5L, reps(0, 0), 1);
      Fiber f = fiber();
      Thunk thunk = new Thunk(thunkInfo("b3-slow"));
      int st = Apply.applyWord(f, thunk, 6L);
      boolean ok = st == Abi.ENTER;
      if (ok) {
        thunk.publish(pap);
        st = thunk.enter(f);
        while (st == Abi.RETURN && f.stackDepthRefs() > 0 && isApplyFrame(f.topInfo())) {
          st = f.topInfo().code.run(0, f);
        }
        ok = (FAST_RUNTIME ? st == Abi.CONTINUE || st == Abi.YIELD : st == Abi.CONTINUE)
            && f.next == fun && wordsAre(f, 4L, 5L, 6L);
      }
      check("b3-under-thunk-slow", ok, "status=" + st);
    }
    // Chained 2-hop indirection saturates through the shortcut (fast) or
    // the re-enter slow path (default) with identical lanes.
    {
      Info fun = funInfo("b3-thunk-2hop", 0, 2, 2);
      Info pi = Pap.descriptor("b3-thunk-2hop/pap");
      Pap pap = Pap.ofR1(pi, fun, "m", reps(1), 1);
      Thunk inner = new Thunk(thunkInfo("b3-inner"));
      inner.publish(pap);
      Thunk outer = new Thunk(thunkInfo("b3-outer"));
      outer.publish(inner);
      Fiber f = fiber();
      int st = Apply.applyRef(f, outer, "n");
      // The fast shortcut chases both hops; the default path ENTERs with
      // the outer thunk on top. Fuel is the resolver-plus-tail emergent
      // debit (see the 1-hop leg), so this leg pins status, image, and
      // entry only.
      boolean ok;
      if (st == Abi.ENTER) {
        ok = f.r[0] == outer;
      } else {
        ok = (FAST_RUNTIME ? st == Abi.CONTINUE || st == Abi.YIELD : st == Abi.CONTINUE)
            && f.next == fun && refsAre(f, "m", "n");
      }
      check("b3-under-thunk-2hop", ok, "status=" + st);
    }
    // k = 2 drain combine through the split foldDrained path.
    {
      Info fun = funInfo("b3-comb-k2", 4, 0, 4);
      Info pi = Pap.descriptor("b3-comb-k2/pap");
      Pap pap = Pap.of0(pi, fun, 4);
      Fiber f = fiber();
      pushWordFrame(f, 3L);
      pushWordFrame(f, 2L);
      int st = pap.apply1W(f, 1L);
      boolean ok;
      if (FAST_RUNTIME) {
        ok = st == Abi.RETURN && f.r[0] instanceof Pap grown
            && grown.arityLeft == 1 && grown.wordCount() == 3
            && grown.wordAt(0) == 1L && grown.wordAt(1) == 2L && grown.wordAt(2) == 3L
            && f.stackDepthWords() == 0 && f.stackDepthRefs() == 0;
      } else {
        ok = st == Abi.RETURN && f.r[0] instanceof Pap grown
            && grown.arityLeft == 3 && grown.wordCount() == 1;
      }
      check("b3-under-combine-k2", ok, "status=" + st);
    }
    // k = 3 drain combine through foldDrained plus the rep-suffix helper.
    {
      Info fun = funInfo("b3-comb-k3", 5, 0, 5);
      Info pi = Pap.descriptor("b3-comb-k3/pap");
      Pap pap = Pap.of0(pi, fun, 5);
      Fiber f = fiber();
      pushWordFrame(f, 4L);
      pushWordFrame(f, 3L);
      pushWordFrame(f, 2L);
      int st = pap.apply1W(f, 1L);
      boolean ok;
      if (FAST_RUNTIME) {
        ok = st == Abi.RETURN && f.r[0] instanceof Pap grown
            && grown.arityLeft == 1 && grown.wordCount() == 4
            && grown.wordAt(0) == 1L && grown.wordAt(1) == 2L
            && grown.wordAt(2) == 3L && grown.wordAt(3) == 4L
            && f.stackDepthWords() == 0 && f.stackDepthRefs() == 0;
      } else {
        ok = st == Abi.RETURN && f.r[0] instanceof Pap grown
            && grown.arityLeft == 4 && grown.wordCount() == 1;
      }
      check("b3-under-combine-k3", ok, "status=" + st);
    }
  }

  // --------------------------------------- positive: mixed carriers

  private static void carriers() {
    // Doubles ride the word lane as bit patterns (GHC Double#): exact.
    {
      Info fun = funInfo("b3-double", 2, 0, 2);
      Info pi = Pap.descriptor("b3-double/pap");
      Pap pap = Pap.ofFunction(fun);
      Fiber f = fiber();
      long bits = Double.doubleToLongBits(0.1);
      int st = Apply.applyWord(f, pap, bits);
      boolean ok = st == Abi.RETURN && f.r[0] instanceof Pap grown
          && grown.arityLeft == 1 && grown.wordAt(0) == bits;
      if (ok) {
        Fiber g = fiber();
        long fuelBefore = g.fuel;
        int st2 = Apply.applyWord(g, (Pap) f.r[0], Double.doubleToLongBits(0.2));
        ok = saturatedOk(st2, fuelBefore, g.fuel) && g.next == fun
            && Double.longBitsToDouble(g.w[0]) == 0.1
            && Double.longBitsToDouble(g.w[1]) == 0.2;
      }
      check("b3-carrier-double-bits", ok, "status=" + st);
    }
    // Floats ride the word lane as 32-bit patterns: exact.
    {
      Info fun = funInfo("b3-float", 1, 0, 1);
      long bits = Float.floatToIntBits(1.5f) & 0xFFFFFFFFL;
      Pap pap = Pap.ofFunction(fun);
      Fiber f = fiber();
      long fuelBefore = f.fuel;
      int st = Apply.applyWord(f, pap, bits);
      boolean ok = saturatedOk(st, fuelBefore, f.fuel) && f.next == fun
          && (Float.intBitsToFloat((int) f.w[0]) == 1.5f);
      check("b3-carrier-float-bits", ok, "status=" + st);
    }
    // Mixed word+reference pair through the WR entry on a capture.
    {
      Info fun = funInfo("b3-wr", 2, 1, 3);
      Pap pap = Pap.ofW1(Pap.descriptor("b3-wr/pap"), fun, 5L, reps(0), 2);
      Fiber f = fiber();
      long fuelBefore = f.fuel;
      int st = Apply.applyWR(f, pap, 6L, "s");
      check("b3-carrier-2wr", saturatedOk(st, fuelBefore, f.fuel)
          && f.next == fun && wordsAre(f, 5L, 6L) && refsAre(f, "s"),
          "status=" + st);
    }
    // Mixed reference+word pair through the RW entry on a capture.
    {
      Info fun = funInfo("b3-rw", 1, 2, 3);
      Pap pap = Pap.ofR1(Pap.descriptor("b3-rw/pap"), fun, "t", reps(1), 2);
      Fiber f = fiber();
      long fuelBefore = f.fuel;
      int st = pap.apply2RW(f, "u", 9L);
      check("b3-carrier-2rw", saturatedOk(st, fuelBefore, f.fuel)
          && f.next == fun && wordsAre(f, 9L) && refsAre(f, "t", "u"),
          "status=" + st);
    }
    // Word+void exact pair: two formals, the word completes.
    {
      Info fun = funInfo("b3-wv", 1, 0, 2);
      Pap pap = Pap.ofFunction(fun);
      Fiber f = fiber();
      long fuelBefore = f.fuel;
      int st = Apply.applyWordVoid(f, pap, 13L);
      check("b3-carrier-wv", saturatedOk(st, fuelBefore, f.fuel)
          && f.next == fun && wordsAre(f, 13L), "status=" + st);
    }
    // Ref+void exact pair: two formals, the reference completes.
    {
      Info fun = funInfo("b3-rv", 0, 1, 2);
      Pap pap = Pap.ofFunction(fun);
      Fiber f = fiber();
      long fuelBefore = f.fuel;
      int st = Apply.applyRefVoid(f, pap, "rv");
      check("b3-carrier-rv", saturatedOk(st, fuelBefore, f.fuel)
          && f.next == fun && refsAre(f, "rv"), "status=" + st);
    }
  }

  // --------------------------------------- positive: zero-alloc + A/B

  /**
   * Thread-allocated bytes deltas over a warmed body: two consecutive
   * measurement windows. A per-apply leak contaminates every window, while
   * a one-time JVM event (specializer bake, JFR chunk rotation,
   * first-touch init) can land in at most one; the legs therefore fail
   * only when both windows are nonzero, and always report both deltas.
   */
  private static long[] allocatedDeltaWindows(Runnable body, int warmup, int rounds) {
    com.sun.management.ThreadMXBean mx =
        (com.sun.management.ThreadMXBean)
            java.lang.management.ManagementFactory.getThreadMXBean();
    long tid = Thread.currentThread().threadId();
    for (int i = 0; i < warmup; i++) {
      body.run();
    }
    System.gc();
    long[] delta = new long[2];
    for (int w = 0; w < 2; w++) {
      long before = mx.getThreadAllocatedBytes(tid);
      for (int i = 0; i < rounds; i++) {
        body.run();
      }
      delta[w] = mx.getThreadAllocatedBytes(tid) - before;
    }
    return delta;
  }

  private static boolean bothAllocated(long[] delta) {
    return delta[0] != 0 && delta[1] != 0;
  }

  private static String deltaText(long[] delta) {
    return delta[0] + "/" + delta[1] + " bytes";
  }

  /** Thread CPU clock for the paired timings. */
  private static final java.lang.management.ThreadMXBean CPU_BEAN =
      java.lang.management.ManagementFactory.getThreadMXBean();

  /** Whether per-thread CPU time is usable for the paired timings (probed once). */
  private static final boolean CPU_OK = cpuTimeUsable();

  private static boolean cpuTimeUsable() {
    try {
      return CPU_BEAN.isThreadCpuTimeSupported() && CPU_BEAN.isThreadCpuTimeEnabled();
    } catch (SecurityException e) {
      return false;
    }
  }

  /**
   * Current-thread CPU nanos when supported, else wall nanos. CPU time
   * excludes descheduled (preempted) intervals and stop-the-world pauses,
   * so a shared-box neighbor cannot inflate one side of a paired round;
   * the measured work (the apply kernel) is identical either way.
   */
  private static long now() {
    return CPU_OK ? CPU_BEAN.getCurrentThreadCpuTime() : System.nanoTime();
  }

  /**
   * Opaque timing sink: every batch pass folds its per-step statuses and
   * fuel debits here so C2 cannot prove the loop body dead and collapse
   * one side's kernel further than the other's. Identical on both sides
   * of every paired comparison; never read back.
   */
  private static volatile long TIMING_SINK;

  /**
   * Time one batch pass over pre-built inputs; {@code -1} when any step
   * leaves {@code CONTINUE}/{@code YIELD}. One tiny monomorphic helper
   * per side and lane (direct static calls, zero interface dispatch) so
   * C1 and C2 inline the whole loop identically on both sides; the batch
   * is built once outside the timed region so the loop measures the
   * apply kernel, not allocator/GC pauses, with identical inputs for
   * both sides of every paired comparison.
   */
  private static long timeApplyWord(Pap[] batch, long[] args, int iters) {
    Fiber f = fiber();
    long t0 = now();
    long sink = 0;
    for (int i = 0; i < iters; i++) {
      int st = Apply.applyWord(f, batch[i], args[i]);
      if (st != Abi.CONTINUE && st != Abi.YIELD) {
        return -1L;
      }
      sink += st + f.fuel;
    }
    TIMING_SINK = sink;
    return now() - t0;
  }

  /** See {@link #timeApplyWord}: the fast-word side. */
  private static long timeFastWord(Pap[] batch, long[] args, int iters, Info fun) {
    Fiber f = fiber();
    long t0 = now();
    long sink = 0;
    for (int i = 0; i < iters; i++) {
      int st = ApplyBootstrap.fastWord(f, batch[i], args[i], fun);
      if (st != Abi.CONTINUE && st != Abi.YIELD) {
        return -1L;
      }
      sink += st + f.fuel;
    }
    TIMING_SINK = sink;
    return now() - t0;
  }

  /** See {@link #timeApplyWord}: the apply-ref side. */
  private static long timeApplyRef(Pap[] batch, Object[] args, int iters) {
    Fiber f = fiber();
    long t0 = now();
    long sink = 0;
    for (int i = 0; i < iters; i++) {
      int st = Apply.applyRef(f, batch[i], args[i]);
      if (st != Abi.CONTINUE && st != Abi.YIELD) {
        return -1L;
      }
      sink += st + f.fuel;
    }
    TIMING_SINK = sink;
    return now() - t0;
  }

  /** See {@link #timeApplyWord}: the fast-ref side. */
  private static long timeFastRef(Pap[] batch, Object[] args, int iters, Info fun) {
    Fiber f = fiber();
    long t0 = now();
    long sink = 0;
    for (int i = 0; i < iters; i++) {
      int st = ApplyBootstrap.fastRef(f, batch[i], args[i], fun);
      if (st != Abi.CONTINUE && st != Abi.YIELD) {
        return -1L;
      }
      sink += st + f.fuel;
    }
    TIMING_SINK = sink;
    return now() - t0;
  }

  /** See {@link #timeApplyWord}: the apply-void side. */
  private static long timeApplyVoid(Pap[] batch, int iters) {
    Fiber f = fiber();
    long t0 = now();
    long sink = 0;
    for (int i = 0; i < iters; i++) {
      int st = Apply.applyVoid(f, batch[i]);
      if (st != Abi.CONTINUE && st != Abi.YIELD) {
        return -1L;
      }
      sink += st + f.fuel;
    }
    TIMING_SINK = sink;
    return now() - t0;
  }

  /** See {@link #timeApplyWord}: the fast-void side. */
  private static long timeFastVoid(Pap[] batch, int iters, Info fun) {
    Fiber f = fiber();
    long t0 = now();
    long sink = 0;
    for (int i = 0; i < iters; i++) {
      int st = ApplyBootstrap.fastVoid(f, batch[i], fun);
      if (st != Abi.CONTINUE && st != Abi.YIELD) {
        return -1L;
      }
      sink += st + f.fuel;
    }
    TIMING_SINK = sink;
    return now() - t0;
  }

  private static void allocAndAB() {
    // Zero allocation on every saturated/exact apply step: the PAP is
    // built once outside the measured loop; only the saturating step runs.
    {
      Info fun = funInfo("b3-alloc-w", 3, 0, 3);
      Info pi = Pap.descriptor("b3-alloc-w/pap");
      Fiber f = fiber();
      Pap pap = Pap.ofW2(pi, fun, 1L, 2L, reps(0, 0), 1);
      long[] delta = allocatedDeltaWindows(() -> {
        int st = Apply.applyWord(f, pap, 3L);
        if (st != Abi.CONTINUE && st != Abi.YIELD) {
          throw new AssertionError("status=" + st);
        }
      }, 20000, 20000);
      check("b3-alloc-sat-word", !bothAllocated(delta), deltaText(delta));
    }
    {
      Info fun = funInfo("b3-alloc-r", 0, 2, 2);
      Info pi = Pap.descriptor("b3-alloc-r/pap");
      Fiber f = fiber();
      Pap pap = Pap.ofR1(pi, fun, "a", reps(1), 1);
      long[] delta = allocatedDeltaWindows(() -> {
        int st = Apply.applyRef(f, pap, "b");
        if (st != Abi.CONTINUE && st != Abi.YIELD) {
          throw new AssertionError("status=" + st);
        }
      }, 20000, 20000);
      check("b3-alloc-sat-ref", !bothAllocated(delta), deltaText(delta));
    }
    {
      Info fun = funInfo("b3-alloc-v", 0, 0, 1);
      Fiber f = fiber();
      Pap pap = Pap.ofFunction(fun);
      long[] delta = allocatedDeltaWindows(() -> {
        int st = Apply.applyVoid(f, pap);
        if (st != Abi.CONTINUE && st != Abi.YIELD) {
          throw new AssertionError("status=" + st);
        }
      }, 20000, 20000);
      check("b3-alloc-sat-void", !bothAllocated(delta), deltaText(delta));
    }
    {
      Info fun = funInfo("b3-alloc-rr", 0, 2, 2);
      Info pi = Pap.descriptor("b3-alloc-rr/pap");
      Fiber f = fiber();
      Pap pap = Pap.of0(pi, fun, 2);
      long[] delta = allocatedDeltaWindows(() -> {
        int st = Apply.applyRR(f, pap, "x", "y");
        if (st != Abi.CONTINUE && st != Abi.YIELD) {
          throw new AssertionError("status=" + st);
        }
      }, 20000, 20000);
      check("b3-alloc-sat-rr", !bothAllocated(delta), deltaText(delta));
    }
    {
      Info fun = funInfo("b3-alloc-ww", 2, 0, 2);
      Info pi = Pap.descriptor("b3-alloc-ww/pap");
      Fiber f = fiber();
      Pap pap = Pap.of0(pi, fun, 2);
      long[] delta = allocatedDeltaWindows(() -> {
        int st = Apply.applyWW(f, pap, 1L, 2L);
        if (st != Abi.CONTINUE && st != Abi.YIELD) {
          throw new AssertionError("status=" + st);
        }
      }, 20000, 20000);
      check("b3-alloc-sat-ww", !bothAllocated(delta), deltaText(delta));
    }
    // A/B: Apply.applyWord vs Closure apply1W reach identical end states.
    {
      Info fun = funInfo("b3-ab-ac", 3, 0, 3);
      Info pi = Pap.descriptor("b3-ab-ac/pap");
      Fiber fa = fiber();
      Fiber fb = fiber();
      Pap pa = Pap.ofW2(pi, fun, 1L, 2L, reps(0, 0), 1);
      Pap pb = Pap.ofW2(pi, fun, 1L, 2L, reps(0, 0), 1);
      int sta = Apply.applyWord(fa, pa, 3L);
      int stb = pb.apply1W(fb, 3L);
      check("b3-ab-apply-vs-closure", sta == stb && fa.next == fb.next
          && wordsAre(fa, 1L, 2L, 3L) && wordsAre(fb, 1L, 2L, 3L)
          && fa.fuel == fb.fuel, "a=" + sta + " b=" + stb);
    }
    // A/B: the PIC fast entry vs Apply reach identical end states.
    {
      Info fun = funInfo("b3-ab-bs", 3, 0, 3);
      Info pi = Pap.descriptor("b3-ab-bs/pap");
      Fiber fa = fiber();
      Fiber fb = fiber();
      Pap pa = Pap.ofW2(pi, fun, 4L, 5L, reps(0, 0), 1);
      Pap pb = Pap.ofW2(pi, fun, 4L, 5L, reps(0, 0), 1);
      int sta = ApplyBootstrap.fastWord(fa, pa, 6L, fun);
      int stb = Apply.applyWord(fb, pb, 6L);
      check("b3-ab-bootstrap-vs-apply", sta == stb && fa.next == fb.next
          && wordsAre(fa, 4L, 5L, 6L) && wordsAre(fb, 4L, 5L, 6L)
          && fa.fuel == fb.fuel, "a=" + sta + " b=" + stb);
    }
    // A/B: the kind-split direct dispatch vs the register path, same PAP.
    // A constant entry handle proves the exact captured lanes arrive; the
    // default mode takes the register path with the identical image.
    {
      Info fun = funInfo("b3-ab-words", 2, 0, 3);
      Info pi = Pap.descriptor("b3-ab-words/pap");
      Pap pap = Pap.ofW2(pi, fun, 1L, 2L, reps(0, 0), 1);
      boolean ok;
      if (FAST_RUNTIME) {
        Fiber f = fiber();
        resetDirectSeen();
        try {
          MethodHandle entry = MethodHandles.lookup().findStatic(
              PerfPapApplyB3Check.class, "fakeDirectWW",
              MethodType.methodType(int.class, Fiber.class, long.class, long.class));
          int st = ApplyBootstrap.directVoid(f, pap, fun, 2, 0, entry);
          ok = st == Abi.CONTINUE && directCalls == 1 && seenW0 == 1L && seenW1 == 2L;
        } catch (Throwable t) {
          ok = false;
        }
      } else {
        Fiber f = fiber();
        long fuelBefore = f.fuel;
        int st;
        try {
          st = ApplyBootstrap.directVoid(f, pap, fun, 2, 0, null);
        } catch (Throwable t) {
          st = Abi.FAULT;
        }
        ok = st == Abi.CONTINUE && f.fuel == fuelBefore && f.next == fun
            && wordsAre(f, 1L, 2L);
      }
      check("b3-ab-direct-words", ok, "dispatch diverged");
    }
    {
      Info fun = funInfo("b3-ab-mixed", 2, 1, 4);
      Info pi = Pap.descriptor("b3-ab-mixed/pap");
      Pap pap = Pap.ofW2R1(pi, fun, 7L, 8L, "k", reps(0, 0, 1), 1);
      boolean ok;
      if (FAST_RUNTIME) {
        Fiber f = fiber();
        resetDirectSeen();
        try {
          MethodHandle entry = MethodHandles.lookup().findStatic(
              PerfPapApplyB3Check.class, "fakeDirectWWR",
              MethodType.methodType(int.class, Fiber.class, long.class, long.class,
                  Object.class));
          int st = ApplyBootstrap.directVoid(f, pap, fun, 2, 1, entry);
          ok = st == Abi.CONTINUE && directCalls == 1 && seenW0 == 7L && seenW1 == 8L
              && "k".equals(seenR0);
        } catch (Throwable t) {
          ok = false;
        }
      } else {
        Fiber f = fiber();
        long fuelBefore = f.fuel;
        int st;
        try {
          st = ApplyBootstrap.directVoid(f, pap, fun, 2, 1, null);
        } catch (Throwable t) {
          st = Abi.FAULT;
        }
        ok = st == Abi.CONTINUE && f.fuel == fuelBefore && f.next == fun
            && wordsAre(f, 7L, 8L) && refsAre(f, "k");
      }
      check("b3-ab-direct-mixed", ok, "dispatch diverged");
    }
    {
      Info fun = funInfo("b3-ab-capt", 0, 2, 3);
      Info pi = Pap.descriptor("b3-ab-capt/pap");
      Pap pap = Pap.ofR1(pi, fun, "m", reps(1), 1);
      boolean ok;
      if (FAST_RUNTIME) {
        Fiber f = fiber();
        resetDirectSeen();
        try {
          MethodHandle entry = MethodHandles.lookup().findStatic(
              PerfPapApplyB3Check.class, "fakeDirectRR",
              MethodType.methodType(int.class, Fiber.class, Object.class, Object.class));
          int st = ApplyBootstrap.directRef(f, pap, "n", fun, 0, 1, entry);
          ok = st == Abi.CONTINUE && directCalls == 1 && "m".equals(seenR0)
              && "n".equals(seenR1);
        } catch (Throwable t) {
          ok = false;
        }
      } else {
        Fiber f = fiber();
        long fuelBefore = f.fuel;
        int st;
        try {
          st = ApplyBootstrap.directRef(f, pap, "n", fun, 0, 1, null);
        } catch (Throwable t) {
          st = Abi.FAULT;
        }
        ok = st == Abi.CONTINUE && f.fuel == fuelBefore && f.next == fun
            && refsAre(f, "m", "n");
      }
      check("b3-ab-direct-captured", ok, "dispatch diverged");
    }
    // P0: the fastVoid direct probe still dispatches after the entry-first
    // reorder. An entry-bearing zero-lane fun runs its direct body through
    // fastVoid in fast mode; in default mode the gate stays closed and the
    // probe declines to the register path with the identical end state.
    {
      Info fun = Info.blockWithFormal(new Probe0Code("b3-probe-v"), 0, Abi.FUNCTION,
          "b3-probe-v", 0, 0, 1, 0, 0);
      Info pi = Pap.descriptor("b3-probe-v/pap");
      boolean ok;
      if (FAST_RUNTIME) {
        Fiber f = fiber();
        resetDirectSeen();
        try {
          MethodHandle entry = MethodHandles.lookup().findStatic(
              PerfPapApplyB3Check.class, "fakeDirect0",
              MethodType.methodType(int.class, Fiber.class));
          fun.attachDirectEntry(entry);
          Pap pap = Pap.of0(pi, fun, 1);
          int st = ApplyBootstrap.fastVoid(f, pap, fun);
          ok = st == Abi.CONTINUE && directCalls == 1;
        } catch (Throwable t) {
          ok = false;
        }
      } else {
        Fiber f = fiber();
        resetDirectSeen();
        Pap pap = Pap.of0(pi, fun, 1);
        long fuelBefore = f.fuel;
        int st = ApplyBootstrap.fastVoid(f, pap, fun);
        ok = st == Abi.CONTINUE && directCalls == 0 && f.next == fun
            && f.fuel == fuelBefore;
      }
      check("b3-ab-direct-void-probe", ok, "probe dispatch diverged");
    }
    // Paired A/B timing: the PIC fast entry must stay within a tight bound
    // of the generic Apply entry on the saturated kernel (min of
    // interleaved rounds), and both must stay under an absolute ceiling,
    // so a real blowup fails while noise passes.
    {
      Info fun = funInfo("b3-timing", 3, 0, 3);
      Info pi = Pap.descriptor("b3-timing/pap");
      int warmup = 60000;
      int rounds = 7;
      int iters = 20000;
      boolean ok = true;
      // Fair A/B warmup: the saturating apply and the PIC fast entry
      // interleave with alternating lead (same 2 x warmup calls, same
      // checks), so neither side systematically claims the C1/C2 compile
      // queue first on a loaded box; a one-sided min-of gate must not
      // measure one side pre-compile while the other runs compiled.
      Fiber warm = fiber();
      for (int i = 0; i < warmup && ok; i++) {
        Pap papA = Pap.ofW2(pi, fun, i, 2L * i, reps(0, 0), 1);
        Pap papB = Pap.ofW2(pi, fun, i, 2L * i, reps(0, 0), 1);
        int sa;
        int sb;
        if ((i & 1) == 0) {
          sa = papA.apply1W(warm, 3L * i);
          sb = ApplyBootstrap.fastWord(warm, papB, 3L * i, fun);
        } else {
          sb = ApplyBootstrap.fastWord(warm, papB, 3L * i, fun);
          sa = papA.apply1W(warm, 3L * i);
        }
        if ((sa != Abi.CONTINUE && sa != Abi.YIELD)
            || (sb != Abi.CONTINUE && sb != Abi.YIELD)) {
          ok = false;
        }
      }
      Pap[] batch = new Pap[iters];
      long[] batchArgs = new long[iters];
      for (int i = 0; i < iters; i++) {
        batch[i] = Pap.ofW2(pi, fun, i, 2L * i, reps(0, 0), 1);
        batchArgs[i] = 3L * i;
      }
      // Settle C2 through the real timed call graph (the helpers below
      // run only a handful of measured times, so without these untimed
      // passes one side can be measured while its probe chain is still
      // compiling on a loaded box); the lead alternates for the same
      // fairness reason as the warmup above.
      // 6000 root invocations trip C2 for the timing roots
      // deterministically (past tier-4 thresholds); the quiescence wait
      // below then absorbs C2 queue latency on loaded boxes.
      for (int k = 0; k < 6000 && ok; k++) {
        boolean bad;
        if ((k & 1) == 0) {
          bad = timeApplyWord(batch, batchArgs, 64) < 0
              || timeFastWord(batch, batchArgs, 64, fun) < 0;
        } else {
          bad = timeFastWord(batch, batchArgs, 64, fun) < 0
              || timeApplyWord(batch, batchArgs, 64) < 0;
        }
        if (bad) {
          ok = false;
        }
      }
      awaitJitQuiescence();
      long bestApply = Long.MAX_VALUE;
      long bestFast = Long.MAX_VALUE;
      for (int r = 0; r < rounds && ok; r++) {
        long a;
        long b;
        if ((r & 1) == 0) {
          a = timeApplyWord(batch, batchArgs, iters);
          b = timeFastWord(batch, batchArgs, iters, fun);
        } else {
          b = timeFastWord(batch, batchArgs, iters, fun);
          a = timeApplyWord(batch, batchArgs, iters);
        }
        if (a < 0 || b < 0) {
          ok = false;
        } else {
          bestApply = Math.min(bestApply, a);
          bestFast = Math.min(bestFast, b);
        }
      }
      double applyNs = bestApply / (double) iters;
      double fastNs = bestFast / (double) iters;
      System.out.println("b3-timing-sat-ns-per-op apply=" + String.format("%.1f", applyNs)
          + " fast=" + String.format("%.1f", fastNs));
      // The absolute ceiling only binds JIT-compiled runs; the interpreter
      // (-Xint) is orders of magnitude slower by design, where only the
      // paired ratio still binds.
      boolean ceiling = isInterpreted() || fastNs <= 5000.0;
      check("b3-timing-sat", ok && fastNs <= applyNs * 1.5 && ceiling,
          "apply=" + applyNs + "ns fast=" + fastNs + "ns");
    }
    // Paired A/B timing on the reference lane: the shared-tail fastRef
    // guard-hit line must stay within the same bound of Apply.applyRef.
    {
      Info fun = funInfo("b3-timing-r", 0, 3, 3);
      Info pi = Pap.descriptor("b3-timing-r/pap");
      int warmup = 60000;
      int rounds = 7;
      int iters = 20000;
      boolean ok = true;
      // Fair A/B warmup (see the word lane): interleaved with alternating
      // lead, same 2 x warmup calls, same checks.
      Fiber warm = fiber();
      for (int i = 0; i < warmup && ok; i++) {
        Pap papA = Pap.ofR2(pi, fun, "a" + i, "b" + i, reps(1, 1), 1);
        Pap papB = Pap.ofR2(pi, fun, "a" + i, "b" + i, reps(1, 1), 1);
        int sa;
        int sb;
        if ((i & 1) == 0) {
          sa = papA.apply1R(warm, "c" + i);
          sb = ApplyBootstrap.fastRef(warm, papB, "c" + i, fun);
        } else {
          sb = ApplyBootstrap.fastRef(warm, papB, "c" + i, fun);
          sa = papA.apply1R(warm, "c" + i);
        }
        if ((sa != Abi.CONTINUE && sa != Abi.YIELD)
            || (sb != Abi.CONTINUE && sb != Abi.YIELD)) {
          ok = false;
        }
      }
      Pap[] batch = new Pap[iters];
      Object[] batchArgs = new Object[iters];
      for (int i = 0; i < iters; i++) {
        batch[i] = Pap.ofR2(pi, fun, "a" + i, "b" + i, reps(1, 1), 1);
        batchArgs[i] = "c" + i;
      }
      // Settle C2 through the real timed call graph (see the word lane);
      // the lead alternates for the same fairness reason.
      // 6000 root invocations trip C2 for the timing roots
      // deterministically (past tier-4 thresholds); the quiescence wait
      // below then absorbs C2 queue latency on loaded boxes.
      for (int k = 0; k < 6000 && ok; k++) {
        boolean bad;
        if ((k & 1) == 0) {
          bad = timeApplyRef(batch, batchArgs, 64) < 0
              || timeFastRef(batch, batchArgs, 64, fun) < 0;
        } else {
          bad = timeFastRef(batch, batchArgs, 64, fun) < 0
              || timeApplyRef(batch, batchArgs, 64) < 0;
        }
        if (bad) {
          ok = false;
        }
      }
      awaitJitQuiescence();
      long bestApply = Long.MAX_VALUE;
      long bestFast = Long.MAX_VALUE;
      for (int r = 0; r < rounds && ok; r++) {
        long a;
        long b;
        if ((r & 1) == 0) {
          a = timeApplyRef(batch, batchArgs, iters);
          b = timeFastRef(batch, batchArgs, iters, fun);
        } else {
          b = timeFastRef(batch, batchArgs, iters, fun);
          a = timeApplyRef(batch, batchArgs, iters);
        }
        if (a < 0 || b < 0) {
          ok = false;
        } else {
          bestApply = Math.min(bestApply, a);
          bestFast = Math.min(bestFast, b);
        }
      }
      double applyNs = bestApply / (double) iters;
      double fastNs = bestFast / (double) iters;
      System.out.println("b3-timing-sat-ref-ns-per-op apply=" + String.format("%.1f", applyNs)
          + " fast=" + String.format("%.1f", fastNs));
      boolean ceiling = isInterpreted() || fastNs <= 5000.0;
      check("b3-timing-sat-ref", ok && fastNs <= applyNs * 1.5 && ceiling,
          "apply=" + applyNs + "ns fast=" + fastNs + "ns");
    }
    // Paired A/B timing on the void lane: fastVoid against Apply.applyVoid.
    {
      Info fun = funInfo("b3-timing-v", 0, 0, 1);
      Info pi = Pap.descriptor("b3-timing-v/pap");
      int warmup = 60000;
      int rounds = 7;
      int iters = 20000;
      boolean ok = true;
      // Fair A/B warmup (see the word lane): interleaved with alternating
      // lead, same 2 x warmup calls, same checks.
      Fiber warm = fiber();
      for (int i = 0; i < warmup && ok; i++) {
        Pap papA = Pap.of0(pi, fun, 1);
        Pap papB = Pap.of0(pi, fun, 1);
        int sa;
        int sb;
        if ((i & 1) == 0) {
          sa = Apply.applyVoid(warm, papA);
          sb = ApplyBootstrap.fastVoid(warm, papB, fun);
        } else {
          sb = ApplyBootstrap.fastVoid(warm, papB, fun);
          sa = Apply.applyVoid(warm, papA);
        }
        if ((sa != Abi.CONTINUE && sa != Abi.YIELD)
            || (sb != Abi.CONTINUE && sb != Abi.YIELD)) {
          ok = false;
        }
      }
      Pap[] batch = new Pap[iters];
      for (int i = 0; i < iters; i++) {
        batch[i] = Pap.of0(pi, fun, 1);
      }
      // Settle C2 through the real timed call graph (see the word lane);
      // the lead alternates for the same fairness reason.
      // 6000 root invocations trip C2 for the timing roots
      // deterministically (past tier-4 thresholds); the quiescence wait
      // below then absorbs C2 queue latency on loaded boxes.
      for (int k = 0; k < 6000 && ok; k++) {
        boolean bad;
        if ((k & 1) == 0) {
          bad = timeApplyVoid(batch, 64) < 0 || timeFastVoid(batch, 64, fun) < 0;
        } else {
          bad = timeFastVoid(batch, 64, fun) < 0 || timeApplyVoid(batch, 64) < 0;
        }
        if (bad) {
          ok = false;
        }
      }
      awaitJitQuiescence();
      long bestApply = Long.MAX_VALUE;
      long bestFast = Long.MAX_VALUE;
      double[] ratios = new double[rounds];
      int nrat = 0;
      for (int r = 0; r < rounds && ok; r++) {
        long a;
        long b;
        if ((r & 1) == 0) {
          a = timeApplyVoid(batch, iters);
          b = timeFastVoid(batch, iters, fun);
        } else {
          b = timeFastVoid(batch, iters, fun);
          a = timeApplyVoid(batch, iters);
        }
        if (a < 0 || b < 0) {
          ok = false;
        } else {
          bestApply = Math.min(bestApply, a);
          bestFast = Math.min(bestFast, b);
          ratios[nrat++] = b / (double) a;
        }
      }
      double applyNs = bestApply / (double) iters;
      double fastNs = bestFast / (double) iters;
      System.out.println("b3-timing-sat-void-ns-per-op apply=" + String.format("%.1f", applyNs)
          + " fast=" + String.format("%.1f", fastNs));
      boolean ceiling = isInterpreted() || fastNs <= 5000.0;
      check("b3-timing-sat-void", ok && fastNs <= applyNs * 1.5 && ceiling,
          "apply=" + applyNs + "ns fast=" + fastNs + "ns");
      // P0 perf(pap-apply-b3sat-void-fix) multi-round stability: the median
      // steady round must also hold the 1.5x bound, so a usually-slow
      // fastVoid cannot hide behind one lucky round the way the min-of can.
      // Rounds 0-1 are excluded as tier-transition warmup (C1->C2 compiles
      // landing mid-measurement on loaded boxes spike either side); the
      // median over the five steady rounds is robust to single-round
      // spikes, while a systematic C1/C2 dispatch regression fails it
      // outright. The 1.5x bound itself is unchanged.
      double[] steady = new double[Math.max(0, nrat - 2)];
      for (int i = 0; i < steady.length; i++) {
        steady[i] = ratios[i + 2];
      }
      java.util.Arrays.sort(ratios, 0, nrat);
      java.util.Arrays.sort(steady);
      double median = steady.length > 0 ? steady[steady.length / 2] : Double.NaN;
      double spread = nrat > 0 ? ratios[nrat - 1] / ratios[0] : Double.NaN;
      System.out.println("b3-timing-sat-void-stability median=" + String.format("%.3f", median)
          + "x spread=" + String.format("%.3f", spread) + "x");
      boolean medCeil = isInterpreted() || fastNs <= 5000.0;
      check("b3-timing-sat-void-stability", ok && nrat == rounds && median <= 1.5 && medCeil,
          "median=" + median + "x apply=" + applyNs + "ns fast=" + fastNs + "ns");
    }
  }

  // --------------------------------------- positive: frame layout

  private static void frameLayout() {
    // Word APPLY frame: pop the Info, pop the lane, saturate in place.
    {
      Info fun = funInfo("b3-frame-w", 1, 0, 1);
      Pap pap = Pap.ofFunction(fun);
      Fiber f = fiber();
      if (!f.reserve(1, 1)) {
        check("b3-frame-word", false, "reserve failed");
      } else {
        int wd = f.stackDepthWords();
        int rd = f.stackDepthRefs();
        f.pushW(42L);
        f.pushInfo(ApplyFrame.word());
        f.r[0] = pap;
        long fuelBefore = f.fuel;
        int st = ApplyFrame.word().code.run(0, f);
        check("b3-frame-word", saturatedOk(st, fuelBefore, f.fuel) && f.next == fun
            && wordsAre(f, 42L) && f.stackDepthWords() == wd && f.stackDepthRefs() == rd,
            "status=" + st);
      }
    }
    // Reference APPLY frame: same protocol on the reference lane.
    {
      Info fun = funInfo("b3-frame-r", 0, 1, 1);
      Pap pap = Pap.ofFunction(fun);
      Fiber f = fiber();
      if (!f.reserve(0, 2)) {
        check("b3-frame-ref", false, "reserve failed");
      } else {
        int wd = f.stackDepthWords();
        int rd = f.stackDepthRefs();
        f.pushR("fr");
        f.pushInfo(ApplyFrame.ref());
        f.r[0] = pap;
        long fuelBefore = f.fuel;
        int st = ApplyFrame.ref().code.run(0, f);
        check("b3-frame-ref", saturatedOk(st, fuelBefore, f.fuel) && f.next == fun
            && refsAre(f, "fr") && f.stackDepthWords() == wd && f.stackDepthRefs() == rd,
            "status=" + st);
      }
    }
    // Marker-only void frame: no lane pops, same saturation.
    {
      Info fun = funInfo("b3-frame-v", 0, 0, 1);
      Pap pap = Pap.ofFunction(fun);
      Fiber f = fiber();
      if (!f.reserve(0, 1)) {
        check("b3-frame-void", false, "reserve failed");
      } else {
        int wd = f.stackDepthWords();
        int rd = f.stackDepthRefs();
        f.pushInfo(ApplyFrame.voidFrame());
        f.r[0] = pap;
        long fuelBefore = f.fuel;
        int st = ApplyFrame.voidFrame().code.run(0, f);
        check("b3-frame-void", saturatedOk(st, fuelBefore, f.fuel) && f.next == fun
            && f.stackDepthWords() == wd && f.stackDepthRefs() == rd,
            "status=" + st);
      }
    }
    // Void frame ABI: the marker carries no slots (unlike ref/word).
    {
      boolean ok = ApplyFrame.word() != ApplyFrame.ref()
          && ApplyFrame.ref() != ApplyFrame.voidFrame()
          && ApplyFrame.word() != ApplyFrame.voidFrame()
          && ApplyFrame.word() == ApplyFrame.word()
          && ApplyFrame.ref() == ApplyFrame.ref()
          && ApplyFrame.voidFrame() == ApplyFrame.voidFrame();
      check("b3-frame-void-abi", ok, "frame singletons aliased");
    }
    // ApStack capture restores the register image and returns.
    {
      long[] words = new long[Abi.REGISTER_CAPACITY];
      for (int i = 0; i < words.length; i++) {
        words[i] = 5000L + i;
      }
      Object[] refs = new Object[Abi.REGISTER_CAPACITY + 1];
      refs[Abi.REGISTER_CAPACITY] = funInfo("b3-apstack-recv", 0, 0, 1);
      ApStack ap = new ApStack(
          List.of(new ApStack.FrameSnap(AsyncResume.frame(), words, refs)));
      Fiber f = fiber();
      int st = ap.entry().code.run(0, f);
      Info recv = (Info) refs[Abi.REGISTER_CAPACITY];
      boolean ok = st == Abi.RETURN && f.next == recv && f.w[0] == 5000L;
      check("b3-apstack-restore", ok, "status=" + st);
    }
    // A capture entered twice faults (header logically whiteholed).
    {
      long[] words = new long[Abi.REGISTER_CAPACITY];
      Object[] refs = new Object[Abi.REGISTER_CAPACITY + 1];
      refs[Abi.REGISTER_CAPACITY] = funInfo("b3-apstack-recv2", 0, 0, 1);
      ApStack ap = new ApStack(
          List.of(new ApStack.FrameSnap(AsyncResume.frame(), words, refs)));
      Fiber f = fiber();
      int first = ap.entry().code.run(0, f);
      Fiber g = fiber();
      int second = ap.entry().code.run(0, g);
      check("b3-apstack-double-enter", first == Abi.RETURN && second == Abi.FAULT,
          "first=" + first + " second=" + second);
    }
    // A resume snap that is not the top frame faults loudly.
    {
      long[] words = new long[Abi.REGISTER_CAPACITY];
      Object[] refs = new Object[Abi.REGISTER_CAPACITY + 1];
      refs[Abi.REGISTER_CAPACITY] = funInfo("b3-apstack-recv3", 0, 0, 1);
      ApStack.FrameSnap resume = new ApStack.FrameSnap(AsyncResume.frame(), words, refs);
      ApStack.FrameSnap plain = new ApStack.FrameSnap(
          funInfo("b3-apstack-plain", 0, 0, 1), new long[0], new Object[0]);
      ApStack ap = new ApStack(List.of(resume, plain));
      Fiber f = fiber();
      int st = ap.entry().code.run(0, f);
      check("b3-apstack-resume-not-top", st == Abi.FAULT, "status=" + st);
    }
    // A null Info is refused at construction (never a half-pushed capture).
    {
      boolean threw = false;
      try {
        new ApStack.FrameSnap(null, new long[0], new Object[0]);
      } catch (NullPointerException expected) {
        threw = true;
      }
      check("b3-apstack-null-info", threw, "null Info accepted");
    }
  }

  // ------------------------------------------------- negative: fail closed

  private static void refusals() {
    // Null closure targets fault (never NPE out of the RTS).
    {
      Fiber f = fiber();
      check("b3-neg-null-word", Apply.applyWord(f, null, 1L) == Abi.FAULT, "no fault");
    }
    {
      Fiber f = fiber();
      check("b3-neg-null-ref", Apply.applyRef(f, null, "x") == Abi.FAULT, "no fault");
    }
    {
      Fiber f = fiber();
      check("b3-neg-null-void", Apply.applyVoid(f, null) == Abi.FAULT, "no fault");
    }
    {
      Fiber f = fiber();
      check("b3-neg-null-rr", Apply.applyRR(f, null, "x", "y") == Abi.FAULT, "no fault");
    }
    {
      Fiber f = fiber();
      check("b3-neg-null-rw", Apply.applyRW(f, null, "x", 1L) == Abi.FAULT, "no fault");
    }
    {
      Fiber f = fiber();
      check("b3-neg-null-wr", Apply.applyWR(f, null, 1L, "x") == Abi.FAULT, "no fault");
    }
    {
      Fiber f = fiber();
      check("b3-neg-null-ww", Apply.applyWW(f, null, 1L, 2L) == Abi.FAULT, "no fault");
    }
    // A null closure under an APPLY frame faults instead of entering.
    {
      Fiber f = fiber();
      if (!f.reserve(1, 1)) {
        check("b3-neg-null-frame", false, "reserve failed");
      } else {
        f.pushW(9L);
        f.pushInfo(ApplyFrame.word());
        f.r[0] = null;
        check("b3-neg-null-frame", ApplyFrame.word().code.run(0, f) == Abi.FAULT,
            "no fault");
      }
    }
    // Oversaturated extension is refused with IllegalStateException.
    {
      Info fun = funInfo("b3-oversat", 1, 0, 1);
      Pap pap = Pap.ofW1(Pap.descriptor("b3-oversat/pap"), fun, 1L, reps(0), 1);
      boolean threwRR = false;
      try {
        Apply.papExtendRR(pap, "a", "b");
      } catch (IllegalStateException expected) {
        threwRR = true;
      }
      boolean threwWW = false;
      try {
        Apply.papExtendWW(pap, 1L, 2L);
      } catch (IllegalStateException expected) {
        threwWW = true;
      }
      check("b3-neg-arity-mismatch", threwRR && threwWW, "oversaturation accepted");
    }
    // A slot-missing ref frame stops the drain walk: single-arg fallback.
    {
      Info fun = funInfo("b3-trunc", 3, 0, 3);
      Pap pap = Pap.of0(Pap.descriptor("b3-trunc/pap"), fun, 3);
      Fiber f = fiber();
      if (!f.reserve(0, 1)) {
        check("b3-neg-truncated-frame", false, "reserve failed");
      } else {
        f.pushInfo(ApplyFrame.ref());
        int st = pap.apply1W(f, 1L);
        boolean ok = st == Abi.RETURN && f.r[0] instanceof Pap grown
            && grown.arityLeft == 2 && grown.wordCount() == 1 && grown.wordAt(0) == 1L
            && f.stackDepthRefs() == 1 && f.topInfo() == ApplyFrame.ref();
        check("b3-neg-truncated-frame", ok, "status=" + st);
      }
    }
    // A non-apply top frame stops the drain walk the same way.
    {
      Info fun = funInfo("b3-corrupt", 3, 0, 3);
      Pap pap = Pap.of0(Pap.descriptor("b3-corrupt/pap"), fun, 3);
      Fiber f = fiber();
      if (!f.reserve(0, 1)) {
        check("b3-neg-corrupt-frame", false, "reserve failed");
      } else {
        f.pushInfo(funInfo("b3-corrupt-top", 0, 0, 1));
        int st = pap.apply1W(f, 1L);
        boolean ok = st == Abi.RETURN && f.r[0] instanceof Pap grown
            && grown.arityLeft == 2 && f.stackDepthRefs() == 1;
        check("b3-neg-corrupt-frame", ok, "status=" + st);
      }
    }
    // popFrame underflow throws instead of smashing the stack.
    {
      Fiber f = fiber();
      boolean threw = false;
      try {
        f.popFrame(ApplyFrame.ref());
      } catch (IllegalStateException expected) {
        threw = expected.getMessage() != null
            && expected.getMessage().contains("underflow");
      }
      check("b3-neg-underflow", threw, "underflow not refused");
    }
    // popFrame with a null Info is refused outright.
    {
      Fiber f = fiber();
      boolean threw = false;
      try {
        f.popFrame(null);
      } catch (NullPointerException expected) {
        threw = true;
      }
      check("b3-neg-popframe-null", threw, "null Info accepted");
    }
    // Formal-0 functions are entered, never values.
    {
      Info fun0 = funInfo("b3-formal0", 0, 0, 0);
      Fiber f = fiber();
      boolean faulted = Apply.applyWord(f, fun0, 1L) == Abi.FAULT;
      boolean threw = false;
      try {
        Pap.ofFunction(fun0);
      } catch (IllegalArgumentException expected) {
        threw = true;
      }
      check("b3-neg-formal0", faulted && threw, "formal-0 accepted as a value");
    }
    // Over-capacity saturation faults instead of smashing registers.
    {
      Info fun = funInfo("b3-cap", 1, 0, 1);
      long[] wide = new long[Abi.REGISTER_CAPACITY];
      byte[] wideReps = new byte[Abi.REGISTER_CAPACITY];
      for (int i = 0; i < wide.length; i++) {
        wide[i] = i + 1L;
        wideReps[i] = Abi.REP_INT;
      }
      Pap pap = Pap.ofN(Pap.descriptor("b3-cap/pap"), fun, wide, new Object[0], wideReps, 1);
      Fiber f = fiber();
      check("b3-neg-overflow-word", pap.apply1W(f, 0L) == Abi.FAULT, "no fault");
    }
    // Direct-entry guard mismatches decline to the exact slow path.
    {
      Info funF = funInfo("b3-mismatch-f", 2, 0, 3);
      Info funG = funInfo("b3-mismatch-g", 2, 0, 3);
      Pap pap = Pap.ofW2(Pap.descriptor("b3-mismatch/pap"), funG, 1L, 2L, reps(0, 0), 1);
      Fiber f = fiber();
      long fuelBefore = f.fuel;
      int st;
      try {
        st = ApplyBootstrap.directVoid(f, pap, funF, 2, 0, null);
      } catch (Throwable t) {
        st = Abi.FAULT;
      }
      check("b3-neg-direct-fun-mismatch",
          saturatedOk(st, fuelBefore, f.fuel) && f.next == funG
              && wordsAre(f, 1L, 2L),
          "status=" + st);
    }
    // A direct target on an undersaturated PAP takes the undersat path.
    {
      Info fun = funInfo("b3-direct-under", 3, 0, 3);
      Pap pap = Pap.ofW2(Pap.descriptor("b3-direct-under/pap"), fun, 1L, 2L, reps(0, 0), 2);
      Fiber f = fiber();
      int st;
      try {
        st = ApplyBootstrap.directWord(f, pap, 3L, fun, 2, 0, null);
      } catch (Throwable t) {
        st = Abi.FAULT;
      }
      check("b3-neg-direct-arity-mismatch",
          st == Abi.RETURN && f.r[0] instanceof Pap grown
              && grown.arityLeft == 1 && grown.wordCount() == 3,
          "status=" + st);
    }
    // P0 perf(pap-apply-b3sat-void-fix) decline parity: the reordered probe
    // (entry first) still declines to the exact register path — never
    // dispatching, faulting, blocking, or throwing — across the entry, gate,
    // shape, and grant matrix, agreeing with Apply.applyVoid outcome by
    // outcome (status, entry, lanes, fuel).
    {
      String detail = null;
      // (i) Null entry, open gate: the benchmark shape declines to registers.
      {
        Info fun = funInfo("b3-decline-null", 0, 0, 1);
        Pap pap = Pap.of0(Pap.descriptor("b3-decline-null/pap"), fun, 1);
        Fiber fa = fiber();
        Fiber fb = fiber();
        int sta = Abi.FAULT;
        int stb = Abi.FAULT;
        try {
          sta = ApplyBootstrap.fastVoid(fa, pap, fun);
          stb = Apply.applyVoid(fb, pap);
        } catch (Throwable t) {
          detail = "null-entry threw " + t;
        }
        if (detail == null && !(sta == stb && fa.next == fb.next
            && fa.fuel == fb.fuel && sta != Abi.FAULT && sta != Abi.BLOCK)) {
          detail = "null-entry diverged a=" + sta + " b=" + stb;
        }
      }
      // (ii) Entry present, gate closed (checking fiber): decline holds.
      if (detail == null) {
        Info fun = Info.blockWithFormal(new Probe0Code("b3-decline-gate"), 0, Abi.FUNCTION,
            "b3-decline-gate", 0, 0, 1, 0, 0);
        try {
          fun.attachDirectEntry(MethodHandles.lookup().findStatic(
              PerfPapApplyB3Check.class, "fakeDirect0",
              MethodType.methodType(int.class, Fiber.class)));
        } catch (Throwable t) {
          detail = "gate attach threw " + t;
        }
        if (detail == null) {
          Pap pap = Pap.of0(Pap.descriptor("b3-decline-gate/pap"), fun, 1);
          Fiber fa = checkingFiber();
          Fiber fb = checkingFiber();
          int sta = Abi.FAULT;
          int stb = Abi.FAULT;
          try {
            sta = ApplyBootstrap.fastVoid(fa, pap, fun);
            stb = Apply.applyVoid(fb, pap);
          } catch (Throwable t) {
            detail = "gate-closed threw " + t;
          }
          if (detail == null && !(sta == stb && fa.next == fb.next
              && fa.fuel == fb.fuel && sta != Abi.FAULT && sta != Abi.BLOCK)) {
            detail = "gate-closed diverged a=" + sta + " b=" + stb;
          }
        }
      }
      // (iii) Entry present, grant refused (fuel exhausted): decline holds.
      if (detail == null) {
        Info fun = Info.blockWithFormal(new Probe0Code("b3-decline-grant"), 0, Abi.FUNCTION,
            "b3-decline-grant", 0, 0, 1, 0, 0);
        try {
          fun.attachDirectEntry(MethodHandles.lookup().findStatic(
              PerfPapApplyB3Check.class, "fakeDirect0",
              MethodType.methodType(int.class, Fiber.class)));
        } catch (Throwable t) {
          detail = "grant attach threw " + t;
        }
        if (detail == null) {
          Pap pap = Pap.of0(Pap.descriptor("b3-decline-grant/pap"), fun, 1);
          Fiber fa = new Fiber(1, Abi.DEFAULT_STACK_LIMIT, false);
          Fiber fb = new Fiber(1, Abi.DEFAULT_STACK_LIMIT, false);
          int sta = Abi.FAULT;
          int stb = Abi.FAULT;
          try {
            sta = ApplyBootstrap.fastVoid(fa, pap, fun);
            stb = Apply.applyVoid(fb, pap);
          } catch (Throwable t) {
            detail = "grant-refused threw " + t;
          }
          if (detail == null && !(sta == stb && fa.next == fb.next
              && fa.fuel == fb.fuel && sta != Abi.FAULT && sta != Abi.BLOCK)) {
            detail = "grant-refused diverged a=" + sta + " b=" + stb;
          }
        }
      }
      // (iv) Entry present, non-direct shape (four words): decline holds and
      // the register path installs every captured lane.
      if (detail == null) {
        Info fun = funInfo("b3-decline-4w", 4, 0, 5);
        try {
          fun.attachDirectEntry(MethodHandles.lookup().findStatic(
              PerfPapApplyB3Check.class, "fakeDirect0",
              MethodType.methodType(int.class, Fiber.class)));
        } catch (Throwable t) {
          detail = "shape attach threw " + t;
        }
        if (detail == null) {
          byte[] wideReps = new byte[] {Abi.REP_INT, Abi.REP_INT, Abi.REP_INT, Abi.REP_INT};
          Pap pap = Pap.ofN(Pap.descriptor("b3-decline-4w/pap"), fun,
              new long[] {1L, 2L, 3L, 4L}, new Object[0], wideReps, 1);
          Fiber fa = fiber();
          Fiber fb = fiber();
          int sta = Abi.FAULT;
          int stb = Abi.FAULT;
          try {
            sta = ApplyBootstrap.fastVoid(fa, pap, fun);
            stb = Apply.applyVoid(fb, pap);
          } catch (Throwable t) {
            detail = "shape threw " + t;
          }
          if (detail == null && !(sta == stb && fa.next == fb.next
              && fa.fuel == fb.fuel && wordsAre(fa, 1L, 2L, 3L, 4L)
              && wordsAre(fb, 1L, 2L, 3L, 4L)
              && sta != Abi.FAULT && sta != Abi.BLOCK)) {
            detail = "shape diverged a=" + sta + " b=" + stb;
          }
        }
      }
      check("b3-neg-direct-void-decline", detail == null,
          detail == null ? "" : detail);
    }
  }

  private static final int TOTAL_CHECKS = 102;
}
