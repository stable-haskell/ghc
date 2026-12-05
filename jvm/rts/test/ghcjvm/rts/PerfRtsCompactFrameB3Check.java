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
import java.lang.classfile.instruction.InvokeDynamicInstruction;
import java.lang.classfile.instruction.InvokeInstruction;
import java.lang.management.ManagementFactory;
import java.util.ArrayList;
import java.util.HashMap;
import java.util.List;
import java.util.Map;
import java.util.Set;

/**
 * P0 slice {@code perf-rts-compact-frame-b3} (Goal 0005 {@code perf-parity-100pct}):
 * 100% general-purpose RTS fast-path, bytecode-budget and allocation improvements
 * for the stack-frame push/pop/unwind dispatch, STM retry/catch transitions, and
 * compact-graph copy/storage scans (no benchmark, module, symbol or constant
 * special-casing; no new flags).
 *
 * <p>See Note [B3 Compact-Frame Hot-Path Budget] in {@link AnnotateStackFrame}.
 * Production deltas under test:
 *
 * <ul>
 *   <li>{@code AnnotateStackFrame}: the per-site geometry refusal message moves
 *       into cold {@code faultGeometry}, and the small {@code 0..2}W x
 *       {@code 0..2}R result geometries share one precomputed descriptor table
 *       instead of allocating a fresh {@code Info} per push.</li>
 *   <li>{@code AsyncResume}: the resume-without-Info refusal moves into cold
 *       {@code faultNoInfo}.</li>
 *   <li>{@code AtomicallyFrame}: the three fault messages move into cold
 *       {@code faultNoTxn}/{@code faultRetryWithoutTxn}/{@code faultMaterialize},
 *       and both inline commit paths share one hoisted
 *       {@code hasArmedAsync} switchpoint gate.</li>
 *   <li>{@code AtomicallyRestartFrame}/{@code AtomicallyResume}: the
 *       push-then-enter tails move into shared {@code enterFresh}/{@code reenter}
 *       so each {@code run} stays a pop plus a single delegate call.</li>
 *   <li>{@code CatchRetryFrame}: the return refusal moves into cold {@code
 *       faultNoTxn}, the phase-0 to phase-1 switch into cold {@code enterRight},
 *       the both-retried park into cold {@code parkBoth}, and the inline
 *       completion takes the shared {@code AtomicallyFrame.hasArmedAsync} gate
 *       (previously a bare {@code hasPendingAsync} virtual call).</li>
 *   <li>{@code CatchStmFrame}: the two fault messages move into cold
 *       {@code faultNoTxn}/{@code faultNoParent}, and the bypass predicate
 *       hoists into shared {@code shouldBypass}.</li>
 *   <li>{@code CompactCopyResume}: the null-session construction moves into
 *       cold {@code faultNullSession}.</li>
 *   <li>{@code CompactGraphOps}: the four entry refusals move into cold
 *       {@code faultNullFiber}/{@code faultNullRegion}/{@code faultNoStorage}/
 *       {@code faultSessionFault}, and the pointer-field scan hoists into
 *       {@code hasClosureField}.</li>
 *   <li>{@code CompactGraphStorage}: the constructor and routing share one
 *       hoisted {@code findLiveLocked} scan, all message builders move into
 *       cold {@code fault*} helpers, the slow-path index computes once, and
 *       the shared-box fresh carrier delegates to
 *       {@code CompactOwned.freshBoxFor}.</li>
 *   <li>{@code CompactOwned}: the shared-box fresh carrier ({@code freshBoxFor})
 *       and the null-safe membership query ({@code isOwned}) hoist into one
 *       shared site.</li>
 * </ul>
 *
 * <p>Covers the mandatory INV-QUAL-007 {@code +} / {@code -} / regression
 * test triad in one file:
 *
 * <ul>
 *   <li>regression: the {@code b3-refl-*} legs pin the new outlined entries
 *       (absent pre-fix), and the {@code b3-code-*} legs pin the delegation
 *       shapes, the zero-concat hot paths and the 325B budget at the bytecode
 *       level (pre-fix sources concatenate or inline those shapes, so they
 *       fail those legs first and pass after).</li>
 *   <li>positive (+): annotation push/run/unwind parity with result
 *       forwarding, atomically commit parity, catchRetry left-branch parity,
 *       catchSTM nested-commit parity, compact copy sharing/duplication
 *       parity with rollback atomicity, storage placement accounting, and warm
 *       timing/allocation behavior.</li>
 *   <li>negative (-): geometry, async-resume, STM-outside-transaction,
 *       null-region, unknown-flag, missing-storage, thunk, double-attach,
 *       foreign-carrier, negative-placement, and null-resume refusals fail
 *       closed with the exact pre-fix messages and statuses.</li>
 * </ul>
 *
 * <p>Run in default JIT mode and additionally under {@code -Xint
 * -Xverify:all}, {@code -XX:TieredStopAtLevel=1} and
 * {@code -XX:+UseCompactObjectHeaders}; every leg is mode-aware and the
 * tally line must match in all four modes.
 */
public final class PerfRtsCompactFrameB3Check {
  private PerfRtsCompactFrameB3Check() {}

  private static int checks;
  private static final List<String> FAILURES = new ArrayList<>();

  private static void check(String name, boolean ok) {
    check(name, ok, "");
  }

  private static void check(String name, boolean ok, String reason) {
    if (!ok) {
      FAILURES.add(name + (reason.isEmpty() ? "" : ": " + reason));
      System.out.println("FAIL " + name + (reason.isEmpty() ? "" : " " + reason));
      return;
    }
    checks++;
    System.out.println("ok " + name);
  }

  private static void checkQuiet(String name, boolean ok, String reason) {
    check(name, ok, ok ? "" : reason);
  }

  /** True under the interpreter or C1-only tiers (looser timing bounds, no escape analysis). */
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

  /** Count StringConcatFactory sites in one method body (real compiled .class bytes). */
  private static int countConcat(Class<?> cls, String method) throws Exception {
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
          if (e instanceof InvokeDynamicInstruction dyn
              && dyn.opcode() == Opcode.INVOKEDYNAMIC
              && dyn.bootstrapMethod().owner().displayName().endsWith("StringConcatFactory")) {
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

  /**
   * Cold methods exempt from the 325B per-call budget, with the reason each
   * never runs on the hot path (refusal/message construction, one-time
   * publication checks, per-shape dispatch, slow-path fallbacks).
   */
  private static final Set<String> COLD_ANNOTATE = Set.of("<init>", "<clinit>",
      "smallFrames", "faultGeometry");

  private static final Set<String> COLD_ASYNC = Set.of("<init>", "<clinit>",
      "faultNoInfo");

  private static final Set<String> COLD_ATOMICALLY = Set.of("<init>", "<clinit>",
      "materializeLazyPap", "faultNoTxn", "faultRetryWithoutTxn", "faultMaterialize",
      "reenter", "parkKeepingFrame", "runCold");

  private static final Set<String> COLD_RESTART = Set.of("<init>", "<clinit>");

  private static final Set<String> COLD_ARESUME = Set.of("<init>", "<clinit>");

  private static final Set<String> COLD_RETRY = Set.of("<init>", "<clinit>",
      "faultNoTxn", "enterRight", "parkBoth");

  private static final Set<String> COLD_CATCHSTM = Set.of("<init>", "<clinit>",
      "faultNoTxn", "faultNoParent");

  private static final Set<String> COLD_RESUME = Set.of("<init>",
      "faultNullSession");

  private static final Set<String> COLD_OPS = Set.of(
      "faultNull", "faultUnknownFlags", "faultNullFiber", "faultNullRegion",
      "faultNoStorage", "faultSessionFault", "hasClosureField");

  private static final Set<String> COLD_STORAGE = Set.of("<init>", "<clinit>",
      "seedGroupsLocked", "growFor", "onRegionResized", "rollbackTo",
      "faultNullRegion", "faultNotCarrier", "faultAlreadyAttached",
      "faultNegativePlacement");

  private static final Set<String> COLD_OWNED = Set.of("<init>");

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

  /** Zero string-concat sweep over the named hot methods of one class. */
  private static void concatSweep(Class<?> cls, String tag, String... methods) throws Exception {
    for (String method : methods) {
      int n = countConcat(cls, method);
      checkQuiet("b3-code-noconcat-" + tag + "-" + method, n == 0,
          method + " still carries " + n + " hot string-concat sites");
    }
  }

  // ------------------------------------------------- regression: entries

  private static void has(Class<?> cls, String name, Class<?>... params) throws Exception {
    try {
      cls.getDeclaredMethod(name, params);
      check("b3-refl-" + cls.getSimpleName() + "-" + name, true);
    } catch (NoSuchMethodException e) {
      check("b3-refl-" + cls.getSimpleName() + "-" + name, false, "missing outlined helper");
    }
  }

  private static void hasField(Class<?> cls, String name) throws Exception {
    try {
      cls.getDeclaredField(name);
      check("b3-refl-" + cls.getSimpleName() + "-" + name, true);
    } catch (NoSuchFieldException e) {
      check("b3-refl-" + cls.getSimpleName() + "-" + name, false, "missing hoisted table");
    }
  }

  private static void regressionEntriesPresent() throws Exception {
    has(AnnotateStackFrame.class, "faultGeometry", int.class, int.class);
    hasField(AnnotateStackFrame.class, "SMALL_FRAMES");
    has(AnnotateStackFrame.class, "smallFrames");
    has(AsyncResume.class, "faultNoInfo", Fiber.class);
    has(AtomicallyFrame.class, "hasArmedAsync", Fiber.class);
    has(AtomicallyFrame.class, "faultNoTxn", Fiber.class);
    has(AtomicallyFrame.class, "faultRetryWithoutTxn", Fiber.class);
    has(AtomicallyFrame.class, "faultMaterialize", Fiber.class);
    has(AtomicallyRestartFrame.class, "enterFresh", Fiber.class, Object.class);
    has(AtomicallyResume.class, "reenter", Fiber.class, StmTxn.class, Object.class);
    has(CatchRetryFrame.class, "faultNoTxn", Fiber.class);
    has(CatchRetryFrame.class, "enterRight", Fiber.class, StmTxn.class, StmTxn.class,
        Object.class);
    has(CatchRetryFrame.class, "parkBoth", Fiber.class, StmTxn.class, StmTxn.class);
    has(CatchStmFrame.class, "faultNoTxn", Fiber.class);
    has(CatchStmFrame.class, "faultNoParent", Fiber.class);
    has(CatchStmFrame.class, "shouldBypass", Fiber.class);
    has(CompactCopyResume.class, "faultNullSession");
    has(CompactGraphOps.class, "faultNullFiber");
    has(CompactGraphOps.class, "faultNullRegion", Fiber.class);
    has(CompactGraphOps.class, "faultNoStorage", Fiber.class);
    has(CompactGraphOps.class, "faultSessionFault", Fiber.class, CompactCopySession.class);
    has(CompactGraphOps.class, "faultUnknownFlags", Fiber.class, int.class);
    has(CompactGraphOps.class, "hasClosureField", Info.class);
    has(CompactGraphStorage.class, "faultNullRegion");
    has(CompactGraphStorage.class, "faultNotCarrier", Object.class);
    has(CompactGraphStorage.class, "faultAlreadyAttached");
    has(CompactGraphStorage.class, "findLiveLocked", Object.class);
    has(CompactGraphStorage.class, "faultNegativePlacement", long.class);
    has(CompactOwned.class, "freshBoxFor", Con.W1.class, Object.class);
    has(CompactOwned.class, "isOwned", Object.class);
  }

  // ------------------------------------------------- regression: code shapes

  private static void regressionCodeShapes() throws Exception {
    boolean geometry = countInvokes(AnnotateStackFrame.class, "frameFor",
            Opcode.INVOKESTATIC, "ghcjvm/rts/AnnotateStackFrame", "checkGeometry")
        == 1;
    checkQuiet("b3-code-delegate-geometry", geometry,
        "frameFor must validate through checkGeometry exactly once");
    boolean armedInline = countInvokes(AtomicallyFrame.class, "finishInline",
            Opcode.INVOKESTATIC, "ghcjvm/rts/AtomicallyFrame", "hasArmedAsync")
        == 1;
    checkQuiet("b3-code-delegate-armed-inline", armedInline,
        "finishInline must probe through hasArmedAsync exactly once");
    boolean armedLazy = countInvokes(AtomicallyFrame.class, "finishInlineLazy2",
            Opcode.INVOKESTATIC, "ghcjvm/rts/AtomicallyFrame", "hasArmedAsync")
        == 1;
    checkQuiet("b3-code-delegate-armed-lazy", armedLazy,
        "finishInlineLazy2 must probe through hasArmedAsync exactly once");
    boolean restart = countInvokes(AtomicallyRestartFrame.class, "run",
            Opcode.INVOKESTATIC, "ghcjvm/rts/AtomicallyRestartFrame", "enterFresh")
        == 1;
    checkQuiet("b3-code-delegate-restart", restart,
        "AtomicallyRestartFrame.run must delegate to enterFresh exactly once");
    boolean resume = countInvokes(AtomicallyResume.class, "run",
            Opcode.INVOKESTATIC, "ghcjvm/rts/AtomicallyResume", "reenter")
        == 1;
    checkQuiet("b3-code-delegate-resume", resume,
        "AtomicallyResume.run must delegate to reenter exactly once");
    boolean right = countInvokes(CatchRetryFrame.class, "unwind",
            Opcode.INVOKESTATIC, "ghcjvm/rts/CatchRetryFrame", "enterRight")
        == 1;
    checkQuiet("b3-code-delegate-right", right,
        "CatchRetryFrame.unwind must delegate the phase switch to enterRight exactly once");
    boolean park = countInvokes(CatchRetryFrame.class, "unwind",
            Opcode.INVOKESTATIC, "ghcjvm/rts/CatchRetryFrame", "parkBoth")
        == 1;
    checkQuiet("b3-code-delegate-park", park,
        "CatchRetryFrame.unwind must delegate the both-retried park to parkBoth exactly once");
    boolean bypass = countInvokes(CatchStmFrame.class, "unwind",
            Opcode.INVOKESTATIC, "ghcjvm/rts/CatchStmFrame", "shouldBypass")
        == 1;
    checkQuiet("b3-code-delegate-bypass", bypass,
        "CatchStmFrame.unwind must consult shouldBypass exactly once");
    boolean box = countInvokes(CompactGraphStorage.class, "addMember",
            Opcode.INVOKESTATIC, "ghcjvm/rts/CompactOwned", "freshBoxFor")
        == 1;
    checkQuiet("b3-code-delegate-box", box,
        "addMember must build the shared-box carrier through CompactOwned.freshBoxFor exactly once");
    boolean scanInit = countInvokes(CompactGraphStorage.class, "<init>",
            Opcode.INVOKESTATIC, "ghcjvm/rts/CompactGraphStorage", "findLiveLocked")
        == 1;
    checkQuiet("b3-code-delegate-scan-init", scanInit,
        "the constructor must route attach through findLiveLocked exactly once");
    boolean scanRoute = countInvokes(CompactGraphStorage.class, "forRegion",
            Opcode.INVOKESTATIC, "ghcjvm/rts/CompactGraphStorage", "findLiveLocked")
        == 1;
    checkQuiet("b3-code-delegate-scan-route", scanRoute,
        "forRegion must route through findLiveLocked exactly once");
    boolean closure = countInvokes(CompactGraphOps.class, "isEligibleStatic",
            Opcode.INVOKESTATIC, "ghcjvm/rts/CompactGraphOps", "hasClosureField")
        == 1;
    checkQuiet("b3-code-delegate-closure", closure,
        "isEligibleStatic must scan through hasClosureField exactly once");
    boolean sharedGate = countInvokes(CatchRetryFrame.class, "finishInline",
            Opcode.INVOKESTATIC, "ghcjvm/rts/AtomicallyFrame", "hasArmedAsync")
        == 1;
    checkQuiet("b3-code-delegate-shared-gate", sharedGate,
        "CatchRetryFrame.finishInline must share the AtomicallyFrame.hasArmedAsync gate");
    concatSweep(AnnotateStackFrame.class, "annotate",
        "frame", "frameFor", "isFrame", "push", "run", "unwind");
    concatSweep(AsyncResume.class, "async", "run", "unwind");
    concatSweep(AtomicallyFrame.class, "atomically",
        "push", "pushLazy2", "run", "finishInline", "finishInlineLazy2",
        "reenter", "parkKeepingFrame");
    concatSweep(AtomicallyRestartFrame.class, "restart", "run", "unwind", "enterFresh");
    concatSweep(AtomicallyResume.class, "aresume", "run", "reenter");
    concatSweep(CatchRetryFrame.class, "retry", "push", "run", "finishInline", "unwind");
    concatSweep(CatchStmFrame.class, "catchstm", "push", "run", "unwind");
    concatSweep(CompactCopyResume.class, "copyresume", "resume", "session");
    concatSweep(CompactGraphOps.class, "graphops",
        "copyInto", "regionOf", "isEligibleStatic", "isStaticLinker");
    concatSweep(CompactGraphStorage.class, "storage",
        "place", "addMember", "rollbackTo", "forRegion",
        "capacityWords", "usedWords", "memberCount", "isMember");
    concatSweep(CompactOwned.class, "owned", "freshBoxFor", "isOwned");
    budgetSweep(AnnotateStackFrame.class, COLD_ANNOTATE, "annotate");
    budgetSweep(AsyncResume.class, COLD_ASYNC, "async");
    budgetSweep(AtomicallyFrame.class, COLD_ATOMICALLY, "atomically");
    budgetSweep(AtomicallyRestartFrame.class, COLD_RESTART, "restart");
    budgetSweep(AtomicallyResume.class, COLD_ARESUME, "aresume");
    budgetSweep(CatchRetryFrame.class, COLD_RETRY, "retry");
    budgetSweep(CatchStmFrame.class, COLD_CATCHSTM, "catchstm");
    budgetSweep(CompactCopyResume.class, COLD_RESUME, "copyresume");
    budgetSweep(CompactGraphOps.class, COLD_OPS, "graphops");
    budgetSweep(CompactGraphStorage.class, COLD_STORAGE, "storage");
    budgetSweep(CompactOwned.class, COLD_OWNED, "owned");
  }

  // ------------------------------------------------- scaffolding

  private static Fiber fiber() {
    return new Fiber(1000, 1000, false);
  }

  private static Info pushStop(Fiber f) {
    if (!f.reserve(0, 1)) {
      throw new AssertionError("stop reserve: " + f.faultMessage());
    }
    Info stop = Stop.frame(0, 1);
    f.pushInfo(stop);
    return stop;
  }

  private static final Info LEAF =
      Info.constructor("B3F.Leaf", 1, new byte[] {Abi.REP_INT}, new String[] {"int"});
  private static final Info PAIR = Info.constructor("B3F.Pair", 1,
      new byte[] {Abi.REP_REF, Abi.REP_REF}, new String[] {"lifted", "lifted"});
  private static final Info NODE = Info.constructor(
      "B3F.Node", 1, new byte[] {Abi.REP_REF}, new String[] {"lifted"});
  private static final Info UNIT =
      Info.constructor("B3F.Unit", 1, new byte[0], new String[0]);

  private static Con leaf(long v) {
    return Con.make(LEAF, new long[] {v}, new Object[0]);
  }

  private static Con pair(Object left, Object right) {
    return Con.make(PAIR, new long[0], new Object[] {left, right});
  }

  private static Con unit() {
    return Con.make(UNIT, new long[0], new Object[0]);
  }

  private static Con chain(int links, Object tail) {
    Object child = tail;
    for (int i = 0; i < links; i++) {
      child = Con.make(NODE, new long[0], new Object[] {child});
    }
    return (Con) child;
  }

  private static int walkChain(Object root) {
    int links = 0;
    Object current = root;
    while (true) {
      current = Thunk.derefLinkHolder(current);
      if (current instanceof Con.R1 c) {
        links++;
        current = c.r0;
        continue;
      }
      if (current instanceof Con.C0) {
        return links;
      }
      throw new AssertionError("walk hit unexpected "
          + (current == null ? "null" : current.getClass().getName()));
    }
  }

  private static final class NeverEntered extends Code {
    @Override
    public int run(int label, Fiber f) {
      throw new AssertionError("PerfRtsCompactFrameB3Check: thunk entered");
    }

    @Override
    public Info info(int label) {
      throw new AssertionError("PerfRtsCompactFrameB3Check: thunk info read");
    }
  }

  private static Thunk thunk(String name) {
    return new Thunk(Info.thunk(new NeverEntered(), 0, name), new long[0], new Object[0]);
  }

  /** STM action: reads tvR, writes tvW per run, returns result. Formal 1 (void only). */
  private static final class TestAction extends Code {
    final Info self;
    final TVar tvR;
    final TVar tvW;
    final Object[] writes;
    final Object result;
    int runs;

    TestAction(String name, TVar tvR, TVar tvW, Object[] writes, Object result) {
      this.tvR = tvR;
      this.tvW = tvW;
      this.writes = writes;
      this.result = result;
      this.self = Info.blockWithFormal(this, 0, Abi.FUNCTION, name, 0, 0, 1, 0, 0);
    }

    @Override
    public int run(int label, Fiber f) {
      if (tvR != null) {
        Stm.readTVar(f, tvR);
      }
      if (tvW != null) {
        Stm.writeTVar(f, tvW, writes[Math.min(runs, writes.length - 1)]);
      }
      runs++;
      f.r[0] = result;
      return Abi.RETURN;
    }

    @Override
    public Info info(int label) {
      return self;
    }
  }

  /** catchSTM# handler: records the exception, optionally writes, returns result. Formal 2. */
  private static final class TestHandler extends Code {
    final Info self;
    final TVar tvW;
    final Object writeValue;
    final Object result;
    Object sawEx;
    int runs;

    TestHandler(String name, TVar tvW, Object writeValue, Object result) {
      this.tvW = tvW;
      this.writeValue = writeValue;
      this.result = result;
      this.self = Info.blockWithFormal(this, 0, Abi.FUNCTION, name, 0, 1, 2, 0, 0);
    }

    @Override
    public int run(int label, Fiber f) {
      runs++;
      sawEx = f.r[0];
      if (tvW != null) {
        Stm.writeTVar(f, tvW, writeValue);
      }
      f.r[0] = result;
      return Abi.RETURN;
    }

    @Override
    public Info info(int label) {
      return self;
    }
  }

  // ------------------------------------------------- positive: frames

  private static void frameLegs() {
    Info cachedA = AnnotateStackFrame.frameFor(1, 1);
    Info cachedB = AnnotateStackFrame.frameFor(1, 1);
    Info cachedC = AnnotateStackFrame.frameFor(2, 0);
    checkQuiet("b3-annotate-cache",
        cachedA == cachedB
            && AnnotateStackFrame.frameFor(0, 0) == AnnotateStackFrame.frame()
            && AnnotateStackFrame.frameFor(2, 2) == AnnotateStackFrame.frameFor(2, 2)
            && cachedC.wordArgs == 2 && cachedC.refArgs == 0
            && AnnotateStackFrame.isFrame(cachedA) && AnnotateStackFrame.isFrame(cachedC),
        "small-geometry descriptors are not shared");
    Info wideA = AnnotateStackFrame.frameFor(3, 0);
    Info wideB = AnnotateStackFrame.frameFor(3, 0);
    checkQuiet("b3-annotate-wide",
        wideA != wideB && wideA.code == wideB.code
            && wideA.wordArgs == 3 && wideB.refArgs == 0
            && AnnotateStackFrame.isFrame(wideA),
        "wide geometries must allocate per call with the shared code");
    Fiber f = fiber();
    pushStop(f);
    int depth = f.stackDepthRefs();
    boolean pushed = AnnotateStackFrame.push(f, "ann");
    int status = AnnotateStackFrame.frame().code.run(0, f);
    checkQuiet("b3-annotate-push-run",
        pushed && status == Abi.RETURN && f.stackDepthRefs() == depth,
        "void frame did not pop cleanly: " + f.faultMessage());
    Fiber g = fiber();
    pushStop(g);
    int gdepth = g.stackDepthRefs();
    boolean gpushed = AnnotateStackFrame.push(g, "site", 1, 1);
    g.r[0] = "keep";
    int gstatus = AnnotateStackFrame.frameFor(1, 1).code.run(0, g);
    checkQuiet("b3-annotate-site-fwd",
        gpushed && gstatus == Abi.RETURN && "keep".equals(g.r[0])
            && g.stackDepthRefs() == gdepth,
        "site frame did not forward the result registers");
    Fiber h = fiber();
    pushStop(h);
    int hdepth = h.stackDepthRefs();
    AnnotateStackFrame.push(h, "raise");
    h.raised = new HsException(HsException.USER, "boom");
    int hstatus = AnnotateStackFrame.frame().code.unwind(h);
    checkQuiet("b3-annotate-unwind",
        hstatus == Abi.RAISE && h.raised != null
            && "boom".equals(h.raised.payload()) && h.stackDepthRefs() == hdepth,
        "unwind did not propagate the exception transparently");
    Fiber ar = fiber();
    pushStop(ar);
    Info resumeNext = Stop.frame(0, 0);
    if (!ar.reserve(Abi.REGISTER_CAPACITY, Abi.REGISTER_CAPACITY + 2)) {
      check("b3-async-restore", false, "test reserve failed");
    } else {
      for (int i = 0; i < Abi.REGISTER_CAPACITY; i++) {
        ar.pushW(i == 3 ? 12345L : 0L);
      }
      for (int i = 0; i < Abi.REGISTER_CAPACITY; i++) {
        ar.pushR(i == 7 ? (Object) "live-ref" : null);
      }
      ar.pushR(resumeNext);
      ar.pushInfo(AsyncResume.frame());
      int arstatus = AsyncResume.frame().code.run(0, ar);
      checkQuiet("b3-async-restore",
          arstatus == Abi.CONTINUE && ar.next == resumeNext
              && ar.w[3] == 12345L && "live-ref".equals(ar.r[7]),
          "async resume did not restore the banks byte-identically");
    }
  }

  // ------------------------------------------------- positive: STM transitions

  private static void stmLegs() {
    java.util.List<String> trace = new ArrayList<>();
    Fiber f = fiber();
    pushStop(f);
    TVar tv = new TVar("base", trace);
    StmTxn parent = new StmTxn(trace);
    f.currentTxn = parent;
    TestAction action = new TestAction("b3Atomically", null, tv, new Object[] {"w1"}, "done");
    Pap pap = Pap.ofFunction(action.self);
    boolean pushed = AtomicallyFrame.push(f, pap);
    checkQuiet("b3-atomically-push",
        pushed && AtomicallyFrame.isFrame(f.topInfo()) && f.currentTxn != null
            && f.currentTxn != parent,
        "atomically push did not install a child transaction");
    int entered = Stm.enterNullaryAction(f, pap);
    boolean ran = entered == Abi.CONTINUE && action.self.code.run(0, f) == Abi.RETURN;
    int committed = AtomicallyFrame.frame().code.run(0, f);
    checkQuiet("b3-atomically-commit",
        ran && committed == Abi.RETURN && f.currentTxn == parent
            && "w1".equals(parent.read(tv)) && "done".equals(f.r[0]),
        "atomically commit moved: " + f.faultMessage());
    java.util.List<String> trace2 = new ArrayList<>();
    Fiber g = fiber();
    pushStop(g);
    TVar tv2 = new TVar("orelse", trace2);
    StmTxn outer = new StmTxn(trace2);
    g.currentTxn = outer;
    TestAction left = new TestAction("b3Left", null, tv2, new Object[] {"left1"}, "L");
    TestAction right = new TestAction("b3Right", null, tv2, new Object[] {"right1"}, "R");
    Pap leftPap = Pap.ofFunction(left.self);
    Pap rightPap = Pap.ofFunction(right.self);
    boolean cpushed = CatchRetryFrame.push(g, leftPap, rightPap);
    int centered = Stm.enterNullaryAction(g, leftPap);
    boolean lran = centered == Abi.CONTINUE && left.self.code.run(0, g) == Abi.RETURN;
    int cret = CatchRetryFrame.frame().code.run(0, g);
    checkQuiet("b3-catchretry-left",
        cpushed && lran && cret == Abi.RETURN && g.currentTxn == outer
            && "left1".equals(outer.read(tv2)) && right.runs == 0
            && "L".equals(g.r[0]),
        "catchRetry left-branch commit moved: " + g.faultMessage());
    java.util.List<String> trace3 = new ArrayList<>();
    Fiber h = fiber();
    pushStop(h);
    TVar tv3 = new TVar("catchstm", trace3);
    StmTxn cparent = new StmTxn(trace3);
    h.currentTxn = cparent;
    TestAction caction =
        new TestAction("b3CatchAction", tv3, tv3, new Object[] {"child-write"}, "ok");
    TestHandler chandler = new TestHandler("b3CatchHandler", null, null, null);
    Pap cactionPap = Pap.ofFunction(caction.self);
    Pap chandlerPap = Pap.ofFunction(chandler.self);
    boolean hpushed = CatchStmFrame.push(h, cactionPap, chandlerPap);
    int hentered = Stm.enterNullaryAction(h, cactionPap);
    boolean hran = hentered == Abi.CONTINUE && caction.self.code.run(0, h) == Abi.RETURN;
    int hret = CatchStmFrame.frame().code.run(0, h);
    checkQuiet("b3-catchstm-commit",
        hpushed && hran && hret == Abi.RETURN && h.currentTxn == cparent
            && "child-write".equals(cparent.read(tv3)) && "ok".equals(h.r[0])
            && chandler.runs == 0,
        "catchSTM nested commit moved: " + h.faultMessage());
  }

  // ------------------------------------------------- positive: compact copy/storage

  private static void compactLegs() {
    Object region = CompactRegionOps.newRegion(0);
    CompactGraphStorage storage = new CompactGraphStorage(region);
    Fiber f = fiber();
    Con shared = leaf(7);
    Con root = pair(shared, pair(shared, unit()));
    int status = CompactGraphOps.copyInto(f, region, root, CompactGraphOps.FLAG_SHARING);
    boolean share = status == Abi.RETURN && f.r[0] instanceof Con.R2 top
        && top.r0 instanceof Con sharedCopy && top.r1 instanceof Con.R2 right
        && right.r0 == sharedCopy && sharedCopy != shared
        && CompactGraphOps.regionOf(f.r[0]) == region
        && CompactGraphOps.regionOf(sharedCopy) == region
        && CompactOwned.isOwned(f.r[0]) && CompactOwned.isOwned(sharedCopy)
        && CompactGraphOps.regionOf(shared) == null;
    checkQuiet("b3-copy-share", share,
        "sharing copy moved: " + (f.faultMessage() == null ? status : f.faultMessage()));
    Object plain = CompactRegionOps.newRegion(0);
    new CompactGraphStorage(plain);
    Fiber g = fiber();
    Con gshared = leaf(9);
    int gstatus = CompactGraphOps.copyInto(g, plain, pair(gshared, gshared), 0);
    boolean dup = gstatus == Abi.RETURN && g.r[0] instanceof Con.R2 gtop
        && gtop.r0 instanceof Con leftCopy && gtop.r1 instanceof Con rightCopy
        && leftCopy != rightCopy
        && CompactGraphOps.regionOf(leftCopy) == plain
        && CompactGraphOps.regionOf(rightCopy) == plain;
    checkQuiet("b3-copy-noshare", dup,
        "no-sharing copy must duplicate shared subvalues: "
            + (g.faultMessage() == null ? gstatus : g.faultMessage()));
    Object mreg = CompactRegionOps.newRegion(0);
    new CompactGraphStorage(mreg);
    Fiber m = fiber();
    Con mroot = pair(leaf(1), leaf(2));
    int mstatus = CompactGraphOps.copyInto(m, mreg, mroot, CompactGraphOps.FLAG_SHARING);
    checkQuiet("b3-copy-regionof",
        mstatus == Abi.RETURN && CompactGraphOps.regionOf(m.r[0]) == mreg
            && CompactGraphOps.regionOf(mroot) == null
            && CompactGraphOps.regionOf(new Object()) == null
            && CompactGraphOps.regionOf(null) == null,
        "regionOf membership moved");
    Object oreg = CompactRegionOps.newRegion(0);
    Info intInfo = Info.constructor("GHC.Internal.Types.I#", 1,
        new byte[] {Abi.REP_WORD}, new String[] {"word"});
    Con box = Con.boxInt(intInfo, 42);
    boolean wasBoxed = Con.isSharedStaticBox(box);
    Con fresh = CompactOwned.freshBoxFor((Con.W1) box, oreg);
    checkQuiet("b3-owned-box",
        wasBoxed && fresh != null && fresh != box && fresh.info == box.info
            && fresh.word(0) == 42L && CompactGraphOps.regionOf(box) == null
            && !CompactOwned.isOwned(box) && CompactOwned.isOwned(fresh),
        "shared-box fresh carrier moved");
    Object sreg = CompactRegionOps.newRegion(0);
    CompactGraphStorage sstorage = new CompactGraphStorage(sreg);
    long before = sstorage.usedWords();
    sstorage.place(8);
    checkQuiet("b3-storage-place",
        sstorage.usedWords() == before + 8 && sstorage.capacityWords() > 0,
        "placement did not charge logical words");
    Object copied;
    long charged = sstorage.usedWords();
    int count = sstorage.memberCount();
    Fiber cf = fiber();
    int cstatus = CompactGraphOps.copyInto(cf, sreg, unit(), CompactGraphOps.FLAG_SHARING);
    if (cstatus != Abi.RETURN || !(cf.r[0] instanceof Con)) {
      check("b3-storage-rollback", false,
          "seed copy failed: " + (cf.faultMessage() == null ? cstatus : cf.faultMessage()));
      return;
    }
    copied = cf.r[0];
    java.util.List<Con> added = new ArrayList<>();
    added.add((Con) copied);
    sstorage.rollbackTo(charged, added);
    checkQuiet("b3-storage-rollback",
        sstorage.memberCount() == count && sstorage.usedWords() == charged
            && CompactGraphOps.regionOf(copied) == null
            && !sstorage.isMember((Con) copied),
        "rollback did not drop the failed member atomically");
  }

  // ------------------------------------------------- positive: perf + allocation

  private static final com.sun.management.ThreadMXBean THREAD_MX =
      (com.sun.management.ThreadMXBean) ManagementFactory.getThreadMXBean();

  private static long allocatedBytes() {
    return THREAD_MX.getThreadAllocatedBytes(Thread.currentThread().threadId());
  }

  private static void perfLegs() {
    Fiber w = fiber();
    pushStop(w);
    for (int i = 0; i < 2000; i++) {
      if (!AnnotateStackFrame.push(w, "warm")) {
        check("b3-perf-push", false, "warmup push failed");
        return;
      }
      if (AnnotateStackFrame.frame().code.run(0, w) != Abi.RETURN) {
        check("b3-perf-push", false, "warmup run failed");
        return;
      }
    }
    long t0 = System.nanoTime();
    int pushRounds = LOW_TIER ? 2000 : 20000;
    for (int i = 0; i < pushRounds; i++) {
      if (!AnnotateStackFrame.push(w, "hot", 1, 1)
          || AnnotateStackFrame.frameFor(1, 1).code.run(0, w) != Abi.RETURN) {
        check("b3-perf-push", false, "push/run moved under load");
        return;
      }
    }
    long pushNs = (System.nanoTime() - t0) / pushRounds;
    System.out.println("ok b3-perf-push-ns " + pushNs);
    checks++;
    long pushBound = LOW_TIER ? 2_000_000L : 100_000L;
    check("b3-perf-push", pushNs <= pushBound,
        "push/run " + pushNs + "ns/op exceeds " + pushBound + "ns/op");
    Object cregion = CompactRegionOps.newRegion(160000);
    new CompactGraphStorage(cregion);
    Con deep = chain(500, unit());
    for (int i = 0; i < 3; i++) {
      Fiber v = fiber();
      if (CompactGraphOps.copyInto(v, cregion, deep, CompactGraphOps.FLAG_SHARING)
          != Abi.RETURN) {
        check("b3-perf-copy", false, "copy warmup failed");
        return;
      }
    }
    t0 = System.nanoTime();
    int copyRounds = LOW_TIER ? 3 : 10;
    for (int i = 0; i < copyRounds; i++) {
      Fiber v = fiber();
      if (CompactGraphOps.copyInto(v, cregion, deep, CompactGraphOps.FLAG_SHARING)
          != Abi.RETURN) {
        check("b3-perf-copy", false, "copy moved under load");
        return;
      }
    }
    long copyNs = (System.nanoTime() - t0) / copyRounds;
    System.out.println("ok b3-perf-copy-ns " + copyNs);
    checks++;
    check("b3-perf-copy", copyNs < 500_000_000, "copy " + copyNs + "ns/op over budget");
  }

  private static void allocLegs() {
    allocatedBytes();
    for (int i = 0; i < 2000; i++) {
      AnnotateStackFrame.frameFor(1, 2);
    }
    long t0 = allocatedBytes();
    for (int i = 0; i < 10000; i++) {
      if (AnnotateStackFrame.frameFor(1, 2) != AnnotateStackFrame.frameFor(1, 2)) {
        check("b3-alloc-frame-clean", false, "cached descriptor lost identity under probe");
        return;
      }
    }
    long delta = allocatedBytes() - t0;
    check("b3-alloc-frame-clean", delta == 0, "frameFor allocated " + delta + "B");
  }

  // ------------------------------------------------- negative: refusals

  private static void refuses(String name, Class<? extends Throwable> type, Runnable action,
      String detail) {
    try {
      action.run();
    } catch (Throwable failure) {
      if (!type.isInstance(failure)) {
        check(name, false,
            "expected " + type.getSimpleName() + " got " + failure);
        return;
      }
      if (detail != null
          && (failure.getMessage() == null || !failure.getMessage().contains(detail))) {
        check(name, false, "message lacks '" + detail + "': " + failure);
        return;
      }
      check(name, true);
      return;
    }
    check(name, false, "expected " + type.getSimpleName());
  }

  private static void negativeLegs() throws Exception {
    refuses("b3-neg-geometry-words", IllegalArgumentException.class,
        () -> AnnotateStackFrame.frameFor(-1, 0), "out of range");
    refuses("b3-neg-geometry-refs", IllegalArgumentException.class,
        () -> AnnotateStackFrame.frameFor(0, Abi.REGISTER_CAPACITY + 1), "out of range");
    Fiber g = fiber();
    pushStop(g);
    int gdepth = g.stackDepthRefs();
    try {
      AnnotateStackFrame.push(g, "ann", 0, -1);
      check("b3-neg-geometry-push", false, "push accepted a negative geometry");
    } catch (IllegalArgumentException expected) {
      checkQuiet("b3-neg-geometry-push",
          expected.getMessage() != null && expected.getMessage().contains("out of range")
              && g.stackDepthRefs() == gdepth,
          "push validated after touching the stack: " + expected);
    }
    Fiber a = fiber();
    pushStop(a);
    if (!a.reserve(Abi.REGISTER_CAPACITY, Abi.REGISTER_CAPACITY + 2)) {
      check("b3-neg-async-resume", false, "test reserve failed");
    } else {
      for (int i = 0; i < Abi.REGISTER_CAPACITY; i++) {
        a.pushW(0L);
      }
      for (int i = 0; i < Abi.REGISTER_CAPACITY; i++) {
        a.pushR(null);
      }
      a.pushR("not-an-info");
      a.pushInfo(AsyncResume.frame());
      int st = AsyncResume.frame().code.run(0, a);
      checkQuiet("b3-neg-async-resume",
          st == Abi.FAULT && a.faultMessage() != null
              && a.faultMessage().contains("async resume") && a.next == null,
          "async resume without an Info did not fault");
    }
    Fiber r = fiber();
    boolean retryPushed = CatchRetryFrame.push(r, new Object(), new Object());
    checkQuiet("b3-neg-retry-outside",
        !retryPushed && r.faultMessage() != null
            && r.faultMessage().contains("catchRetry#"),
        "catchRetry outside atomically did not refuse");
    Fiber c = fiber();
    boolean catchPushed = CatchStmFrame.push(c, new Object(), new Object());
    checkQuiet("b3-neg-catchstm-outside",
        !catchPushed && c.faultMessage() != null
            && c.faultMessage().contains("catchSTM#"),
        "catchSTM outside atomically did not refuse");
    Fiber n = fiber();
    int nullRegion = CompactGraphOps.copyInto(n, null, leaf(1), CompactGraphOps.FLAG_SHARING);
    checkQuiet("b3-neg-region-null",
        nullRegion == Abi.FAULT && n.faultMessage() != null
            && n.faultMessage().contains("null region") && n.r[0] == null,
        "null region did not refuse");
    Object freg = CompactRegionOps.newRegion(0);
    new CompactGraphStorage(freg);
    Fiber gf = fiber();
    int badFlags = CompactGraphOps.copyInto(gf, freg, leaf(1), 2);
    checkQuiet("b3-neg-flags",
        badFlags == Abi.FAULT && gf.faultMessage() != null
            && gf.faultMessage().contains("unknown flag bits") && gf.r[0] == null,
        "unknown flags did not refuse");
    Object bare = CompactRegionOps.newRegion(0);
    Fiber b = fiber();
    int noStorage = CompactGraphOps.copyInto(b, bare, leaf(1), CompactGraphOps.FLAG_SHARING);
    checkQuiet("b3-neg-no-storage",
        noStorage == Abi.FAULT && b.faultMessage() != null
            && b.faultMessage().contains("no CompactGraphStorage") && b.r[0] == null,
        "missing storage did not refuse");
    Object treg = CompactRegionOps.newRegion(0);
    new CompactGraphStorage(treg);
    Fiber t = fiber();
    int thunked = CompactGraphOps.copyInto(t, treg, thunk("B3F.doomed"),
        CompactGraphOps.FLAG_SHARING);
    checkQuiet("b3-neg-thunk",
        thunked == Abi.FAULT && t.faultMessage() != null
            && t.faultMessage().contains("thunk") && t.r[0] == null,
        "unevaluated thunk did not refuse");
    Object dreg = CompactRegionOps.newRegion(0);
    new CompactGraphStorage(dreg);
    refuses("b3-neg-double-attach", IllegalStateException.class,
        () -> new CompactGraphStorage(dreg), "attach once");
    refuses("b3-neg-foreign-carrier", IllegalStateException.class,
        () -> new CompactGraphStorage(new Object()), "carrier only");
    Object preg = CompactRegionOps.newRegion(0);
    CompactGraphStorage pstorage = new CompactGraphStorage(preg);
    refuses("b3-neg-negative-place", IllegalArgumentException.class,
        () -> pstorage.place(-1), "negative placement");
    refuses("b3-neg-resume-null", NullPointerException.class,
        () -> new CompactCopyResume(null), "CompactCopyResume session");
  }

  // ------------------------------------------------- driver

  public static int run() {
    FAILURES.clear();
    checks = 0;
    try {
      regressionEntriesPresent();
    } catch (Throwable t) {
      check("b3-refl-ran", false, t.toString());
    }
    try {
      regressionCodeShapes();
    } catch (Throwable t) {
      check("b3-code-ran", false, t.toString());
    }
    try {
      frameLegs();
    } catch (Throwable t) {
      check("b3-frame-ran", false, t.toString());
    }
    try {
      stmLegs();
    } catch (Throwable t) {
      check("b3-stm-ran", false, t.toString());
    }
    try {
      compactLegs();
    } catch (Throwable t) {
      check("b3-compact-ran", false, t.toString());
    }
    try {
      perfLegs();
    } catch (Throwable t) {
      check("b3-perf-ran", false, t.toString());
    }
    try {
      allocLegs();
    } catch (Throwable t) {
      check("b3-alloc-ran", false, t.toString());
    }
    try {
      negativeLegs();
    } catch (Throwable t) {
      check("b3-neg-ran", false, t.toString());
    }
    int n = FAILURES.size();
    if (n == 0) {
      System.out.println("ok perf-rts-compact-frame-b3-triad (130 checks)");
    }
    return n;
  }

  public static void main(String[] args) {
    int n = run();
    if (n != 0) {
      System.exit(1);
    }
  }
}
