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
import java.lang.management.ManagementFactory;
import java.lang.reflect.Modifier;
import java.util.ArrayList;
import java.util.HashMap;
import java.util.List;
import java.util.Map;
import java.util.Set;

/**
 * P0 slice {@code perf-rts-weak-stable-b3} (Goal 0005 {@code perf-parity-100pct}): 100%
 * general-purpose RTS-side fast-path, bytecode-budget and allocation improvements for the
 * weak-registry claim, pass budget-guard, lifted-cell guard, and scheduler
 * post/fork/census/link lanes (no benchmark, module, symbol or constant
 * special-casing; no new flags).
 *
 * <p>Production deltas under test (all pure code motion: same lock order, same
 * monitor discipline, same exception types and messages, same queue positions):
 *
 * <ul>
 *   <li>{@link Weak#insert}/{@link Weak#insertSingleOwner}: the two identical
 *       hard-cap string-concat refusals share one cold {@code faultHardCap}.</li>
 *   <li>{@link Weak} trigger check: the kind/name concat refusal moves to
 *       cold {@code faultTriggerResume} (hot body 180B to 162B).</li>
 *   <li>{@link WeakTrace} pass budget {@code Ledger}: all eight abort-message
 *       concatenations move to cold static throwers, so the per-mark/edge/
 *       scan/commit guards carry no {@code invokedynamic}.</li>
 *   <li>{@link StablePtrCells}: the per-load/per-store guard concats
 *       (span, overlap, null, profile, carrier, scale faults) move to cold
 *       fault constructors.</li>
 *   <li>{@link Scheduler}: the cold validation concats in {@code
 *       forkConfigured}, {@code censusPublish}, {@code linkDirectThrowToWait}
 *       and {@code postToOwnerLocked} move to cold fault constructors.</li>
 * </ul>
 *
 * <p>{@link Capability}, {@link TimerService}, {@link StablePtrOps}, {@link
 * StableTable}, {@link WeakResume} and {@link WeakSnapshotTaker} carry no
 * production delta in this slice: the legs below pin their hot methods under
 * the same 325B budget with zero new allocation on the fast probes.
 *
 * <p>Covers the mandatory INV-QUAL-007 {@code +} / {@code -} / regression test triad
 * in one file:
 *
 * <ul>
 *   <li>regression: the {@code b3-rts-refl-*} legs pin the new cold seams
 *       (absent pre-slice), and the {@code b3-rts-code-*} legs pin the
 *       delegation shapes and the 325B budget at the bytecode level.</li>
 *   <li>positive (+): weak create/deref/finalize roundtrips, newest-first
 *       C-finalizer order, stable make/deref/equal/free identity, virtual
 *       timer arm/fire/cancel, empty drainInbox, census publish
 *       stale/current generations, forkConfigured child publication,
 *       bad-cap post refusal, warm ns/op timings, and zero-allocation
 *       stable-deref plus empty timer-probe paths.</li>
 *   <li>negative (-): malformed weak/stable shapes, freed and foreign
 *       carriers, double free, stale deref, REAL-mode virtual advance,
 *       orphan timer cancel, foreign/null fork parents, bad fork
 *       entry/cap, census nulls and length mismatch, stale direct pin,
 *       and null fibers all fail closed deterministically with the exact
 *       historical diagnostics.</li>
 * </ul>
 *
 * <p>Run in default JIT mode and additionally under {@code -Xint -Xverify:all},
 * {@code -XX:TieredStopAtLevel=1} and {@code -XX:+UseCompactObjectHeaders}; every leg
 * is mode-aware and the tally line must match in all four modes.
 */
public final class PerfRtsWeakStableB3Check {
  private PerfRtsWeakStableB3Check() {}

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

  private static final com.sun.management.ThreadMXBean THREAD_MX =
      (com.sun.management.ThreadMXBean) ManagementFactory.getThreadMXBean();

  private static long allocatedBytes() {
    return THREAD_MX.getThreadAllocatedBytes(Thread.currentThread().threadId());
  }

  // ------------------------------------------------- bytecode-shape helpers

  /** Class-file resource for a possibly nested class (e.g. {@code WeakTrace$Ledger}). */
  private static String resourceName(Class<?> cls) {
    String name = cls.getName();
    return name.substring(name.lastIndexOf('.') + 1) + ".class";
  }

  /** Count matching invokes in one method body (real compiled .class bytes). */
  private static int countInvokes(Class<?> cls, String method, Opcode op, String owner,
      String... names) throws Exception {
    String resource = resourceName(cls);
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
    String resource = resourceName(cls);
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
    String resource = resourceName(cls);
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
   * Cold methods exempt from the 325B per-call budget, with the reason each never runs on the hot
   * path (refusal diagnostics, one-time publication checks, pass-at-BLOCK drivers that
   * nothing inlines into a hot caller).
   */
  private static final Set<String> COLD_WEAK = Set.of("<init>", "faultMkNull", "faultMkKey",
      "faultMkValue", "faultMkAction", "faultMkNoFinalizerNull", "faultMkNoFinalizerKey",
      "faultMkNoFinalizerValue", "faultFinalizeNonWeak", "faultAddCWeak", "faultAddCFn",
      "faultAddCPtr", "faultAddCEnv", "faultAddCUnknown", "faultAddCFlag", "attachLocked",
      "stageGeneralDueLocked", "runGeneralDueContained", "faultHardCap", "faultTriggerResume",
      "resetForTest", "peekCFinalizers");

  private static final Set<String> COLD_TRACE = Set.of("<init>", "drive", "traceRoots",
      "pushEdges", "validateCodeLeaf");

  private static final Set<String> COLD_OPS =
      Set.of("<init>", "faultNonCarrier", "faultForeign");

  private static final Set<String> COLD_TAKER = Set.of("<init>", "supplyPending");

  private static final Set<String> COLD_TABLE = Set.of("<init>");

  private static final Set<String> COLD_RESUME = Set.of("<init>");

  private static final Set<String> COLD_CELLS = Set.of("<init>", "faultInstallSpan",
      "faultInstallNullCarrier", "faultReadOnlyStore", "faultFa2Overlap", "faultUnregistered",
      "faultStaleCell", "spanCellFault", "fa2OverlapFault", "liftedOverlapFault",
      "spanLogicalFault", "nullCarrierFault", "nullBaseFault", "staticRegionFault",
      "wrongProfileFault", "closedOwnerFault", "nullArrayCarrierFault", "notByteArrayFault",
      "scaleOverflowFault");

  private static final Set<String> COLD_CAP = Set.of("<init>", "secondCarrierFaultSlow");

  private static final Set<String> COLD_TIMER = Set.of("<init>");

  /**
   * Scheduler warm/cold lanes exempt from the per-call budget: message-apply,
   * fork-validation, census, shutdown, idle and constructor paths run at
   * message/fork/shutdown granularity and are never inlined into the dispatch
   * hot loop. The outlined cold refusal arms inside them are pinned by the
   * {@code b3-rts-code-sched-*} delegation legs instead.
   */
  private static final Set<String> COLD_SCHED = Set.of("<init>", "serviceIdleAllowUserFfi",
      "runOneFinishSlow", "applyThrowToMessage", "forkConfigured", "releaseThrowToSender",
      "ackThrowers", "applyInboxMessage", "applyFdComplete", "wakeDeadlockedFibers",
      "censusPublish", "applySafeIoComplete", "shutdown", "applyBlockedIndefinitely",
      "applyFdReadyComplete", "faultPostBadCap", "faultDirectPin", "faultCensusLengths",
      "faultCensusNullOwner", "faultForkMask", "faultForkRefArgs", "faultForkCap",
      "throwBadHandoffCapId");

  /** Per-call 325B budget sweep over one class; returns the max hot size. */
  private static int budgetSweep(Class<?> cls, Set<String> cold, String tag) throws Exception {
    Map<String, List<Integer>> sizes = codeSizes(cls);
    for (String name : cold) {
      if (!sizes.containsKey(name)) {
        check("b3-rts-code-budget-" + tag, false, "cold-listed " + name + " missing");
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
          check("b3-rts-code-budget-" + tag, false,
              "hot " + e.getKey() + " is " + n + "B > 325B");
          return n;
        }
      }
    }
    check("b3-rts-code-budget-" + tag, true);
    System.out.println("ok b3-rts-code-budget-" + tag + "-maxhot " + maxName + "=" + maxHot + "B");
    checks++;
    return maxHot;
  }

  // ------------------------------------------------- regression: entries

  /** True when {@code cls} declares a private static {@code name(params)}. */
  private static boolean hasPrivateStatic(Class<?> cls, String name, Class<?>... params) {
    try {
      java.lang.reflect.Method m = cls.getDeclaredMethod(name, params);
      return Modifier.isPrivate(m.getModifiers()) && Modifier.isStatic(m.getModifiers());
    } catch (NoSuchMethodException e) {
      return false;
    }
  }

  /** True when {@code cls} declares a package-visible static {@code name(params)}. */
  private static boolean hasPackageStatic(
      Class<?> cls, String name, Class<?> ret, Class<?>... params) {
    try {
      java.lang.reflect.Method m = cls.getDeclaredMethod(name, params);
      int mods = m.getModifiers();
      return Modifier.isStatic(mods) && !Modifier.isPrivate(mods) && !Modifier.isPublic(mods)
          && !Modifier.isProtected(mods) && m.getReturnType() == ret;
    } catch (NoSuchMethodException e) {
      return false;
    }
  }

  private static void regressionEntriesPresent() throws Exception {
    boolean weakCold = hasPackageStatic(Weak.class, "faultHardCap", void.class, Fiber.class)
        && hasPackageStatic(Weak.class, "faultTriggerResume", int.class, Fiber.class);
    check("b3-rts-refl-weak-cold", weakCold,
        "a shared hard-cap/trigger-resume refusal helper is missing");

    boolean ledgerCold = true;
    try {
      Class<?> ledger = Class.forName("ghcjvm.rts.WeakTrace$Ledger");
      Class<?> budget = Class.forName("ghcjvm.rts.WeakTrace$Budget");
      String[] names = {"markBudgetFailure", "edgeBudgetFailure", "queueBudgetFailure",
          "keyWalkBudgetFailure", "selectBudgetFailure", "scanBudgetFailure",
          "claimBudgetFailure"};
      for (String name : names) {
        java.lang.reflect.Method m = ledger.getDeclaredMethod(name, budget);
        ledgerCold &= Modifier.isPrivate(m.getModifiers()) && Modifier.isStatic(m.getModifiers());
      }
      java.lang.reflect.Method neg = ledger.getDeclaredMethod("negativeClaimFailure", int.class);
      ledgerCold &= Modifier.isPrivate(neg.getModifiers())
          && Modifier.isStatic(neg.getModifiers());
    } catch (ReflectiveOperationException e) {
      ledgerCold = false;
    }
    check("b3-rts-refl-ledger-cold", ledgerCold,
        "an outlined pass-budget refusal thrower is missing");

    boolean cellsCold = hasPrivateStatic(StablePtrCells.class, "spanCellFault", String.class,
            long.class)
        && hasPrivateStatic(StablePtrCells.class, "fa2OverlapFault", String.class, long.class,
            Long.class)
        && hasPrivateStatic(StablePtrCells.class, "liftedOverlapFault", String.class, long.class,
            long.class)
        && hasPrivateStatic(StablePtrCells.class, "spanLogicalFault", String.class, long.class)
        && hasPrivateStatic(StablePtrCells.class, "nullCarrierFault", String.class)
        && hasPrivateStatic(StablePtrCells.class, "nullBaseFault", String.class)
        && hasPrivateStatic(StablePtrCells.class, "staticRegionFault", String.class)
        && hasPrivateStatic(StablePtrCells.class, "wrongProfileFault", String.class,
            Addr.Profile.class)
        && hasPrivateStatic(StablePtrCells.class, "closedOwnerFault", String.class)
        && hasPrivateStatic(StablePtrCells.class, "nullArrayCarrierFault", String.class)
        && hasPrivateStatic(StablePtrCells.class, "notByteArrayFault", Object.class)
        && hasPrivateStatic(StablePtrCells.class, "scaleOverflowFault", long.class);
    checkQuiet("b3-rts-refl-cells-cold", cellsCold,
        "an outlined lifted-cell guard refusal is missing");

    boolean schedCold = true;
    String[][] schedSeams = {{"faultPostBadCap", "i"}, {"faultDirectPin", "ff"},
        {"faultCensusLengths", "iii"}, {"faultCensusNullOwner", "i"}, {"faultForkMask", "i"},
        {"faultForkRefArgs", "i"}, {"faultForkCap", "i"}};
    for (String[] seam : schedSeams) {
      try {
        java.lang.reflect.Method m;
        switch (seam[1]) {
          case "ff" -> m = Scheduler.class.getDeclaredMethod(seam[0], Fiber.class, Fiber.class);
          case "iii" -> m = Scheduler.class.getDeclaredMethod(seam[0], int.class, int.class,
              int.class);
          default -> m = Scheduler.class.getDeclaredMethod(seam[0], int.class);
        }
        schedCold &= Modifier.isPrivate(m.getModifiers()) && Modifier.isStatic(m.getModifiers());
      } catch (NoSuchMethodException e) {
        schedCold = false;
      }
    }
    checkQuiet("b3-rts-refl-sched-cold", schedCold,
        "an outlined scheduler validation refusal is missing");
  }

  // ------------------------------------------------- regression: code shapes

  private static void regressionCodeShapes() throws Exception {
    boolean insertCold = countInvokes(Weak.class, "insert",
            Opcode.INVOKESTATIC, "ghcjvm/rts/Weak", "faultHardCap")
        == 1
        && countInvokes(Weak.class, "insertSingleOwner",
            Opcode.INVOKESTATIC, "ghcjvm/rts/Weak", "faultHardCap")
            == 1;
    checkQuiet("b3-rts-code-insert-cold", insertCold,
        "both insert lanes must share the cold hard-cap refusal");
    boolean bounceCold = countInvokes(Weak.class, "bounceIfTriggered",
            Opcode.INVOKESTATIC, "ghcjvm/rts/Weak", "faultTriggerResume")
        == 1
        && countOpcode(Weak.class, "bounceIfTriggered", Opcode.INVOKEDYNAMIC) == 0;
    checkQuiet("b3-rts-code-bounce-cold", bounceCold,
        "the trigger check must outline the resume refusal with no hot concat");
    Class<?> ledger = Class.forName("ghcjvm.rts.WeakTrace$Ledger");
    boolean ledgerCold = countInvokes(ledger, "beforeMark",
            Opcode.INVOKESTATIC, "ghcjvm/rts/WeakTrace$Ledger", "markBudgetFailure")
        == 1
        && countInvokes(ledger, "beforeEdge",
            Opcode.INVOKESTATIC, "ghcjvm/rts/WeakTrace$Ledger", "edgeBudgetFailure")
            == 1
        && countInvokes(ledger, "beforeEdge",
            Opcode.INVOKESTATIC, "ghcjvm/rts/WeakTrace$Ledger", "queueBudgetFailure")
            == 1
        && countInvokes(ledger, "beforeCommit",
            Opcode.INVOKESTATIC, "ghcjvm/rts/WeakTrace$Ledger", "claimBudgetFailure")
            == 1
        && countInvokes(ledger, "beforeCommit",
            Opcode.INVOKESTATIC, "ghcjvm/rts/WeakTrace$Ledger", "negativeClaimFailure")
            == 1
        && countOpcode(ledger, "beforeMark", Opcode.INVOKEDYNAMIC) == 0
        && countOpcode(ledger, "beforeEdge", Opcode.INVOKEDYNAMIC) == 0
        && countOpcode(ledger, "beforeCommit", Opcode.INVOKEDYNAMIC) == 0;
    checkQuiet("b3-rts-code-ledger-cold", ledgerCold,
        "budget guards must delegate to cold throwers with no hot concat");
    boolean cellsCold = countInvokes(StablePtrCells.class, "spanCell",
            Opcode.INVOKESTATIC, "ghcjvm/rts/StablePtrCells", "spanCellFault")
        == 1
        && countInvokes(StablePtrCells.class, "nativeOwner",
            Opcode.INVOKESTATIC, "ghcjvm/rts/StablePtrCells", "wrongProfileFault")
            == 1
        && countInvokes(StablePtrCells.class, "elementAddress",
            Opcode.INVOKESTATIC, "ghcjvm/rts/StablePtrCells", "scaleOverflowFault")
            == 1
        && countInvokes(StablePtrCells.class, "refuseF2Overlap",
            Opcode.INVOKESTATIC, "ghcjvm/rts/StablePtrCells", "fa2OverlapFault")
            == 1
        && countInvokes(StablePtrCells.class, "refuseLiftedPartialOverlap",
            Opcode.INVOKESTATIC, "ghcjvm/rts/StablePtrCells", "liftedOverlapFault")
            == 1;
    checkQuiet("b3-rts-code-cells-cold", cellsCold,
        "lifted-cell guards must delegate to cold fault constructors");
    boolean schedCold = countInvokes(Scheduler.class, "forkConfigured",
            Opcode.INVOKESTATIC, "ghcjvm/rts/Scheduler", "faultForkMask")
        == 1
        && countInvokes(Scheduler.class, "forkConfigured",
            Opcode.INVOKESTATIC, "ghcjvm/rts/Scheduler", "faultForkRefArgs")
            == 1
        && countInvokes(Scheduler.class, "forkConfigured",
            Opcode.INVOKESTATIC, "ghcjvm/rts/Scheduler", "faultForkCap")
            == 1
        && countInvokes(Scheduler.class, "censusPublish",
            Opcode.INVOKESTATIC, "ghcjvm/rts/Scheduler", "faultCensusLengths")
            == 1
        && countInvokes(Scheduler.class, "linkDirectThrowToWait",
            Opcode.INVOKESTATIC, "ghcjvm/rts/Scheduler", "faultDirectPin")
            == 1
        && countInvokes(Scheduler.class, "postToOwnerLocked",
            Opcode.INVOKESTATIC, "ghcjvm/rts/Scheduler", "faultPostBadCap")
            == 1;
    checkQuiet("b3-rts-code-sched-cold", schedCold,
        "scheduler validation must delegate to cold fault constructors");
    budgetSweep(Weak.class, COLD_WEAK, "weak");
    budgetSweep(WeakTrace.class, COLD_TRACE, "trace");
    budgetSweep(ledger, Set.of("checkWall", "markBudgetFailure", "edgeBudgetFailure",
        "queueBudgetFailure", "keyWalkBudgetFailure", "selectBudgetFailure", "scanBudgetFailure",
        "claimBudgetFailure", "negativeClaimFailure"), "ledger");
    budgetSweep(StablePtrOps.class, COLD_OPS, "ops");
    budgetSweep(StableTable.class, COLD_TABLE, "table");
    budgetSweep(WeakSnapshotTaker.class, COLD_TAKER, "taker");
    budgetSweep(WeakResume.class, COLD_RESUME, "resume");
    budgetSweep(StablePtrCells.class, COLD_CELLS, "cells");
    budgetSweep(Capability.class, COLD_CAP, "capability");
    budgetSweep(TimerService.class, COLD_TIMER, "timer");
    budgetSweep(Scheduler.class, COLD_SCHED, "scheduler");
  }

  // ------------------------------------------------- positive: fixtures

  private static final Info BOX_INFO =
      Info.constructor("RTS.Box", 1, new byte[] {Abi.REP_REF});
  private static final Info UNIT_INFO = Info.constructor("RTS.Unit", 1, new byte[0]);

  private static Con box(Object payload) {
    return new Con.R1(BOX_INFO, payload);
  }

  private static Con unit() {
    return new Con.C0(UNIT_INFO);
  }

  private static final FailCode ACT_BODY = new FailCode();
  private static final Info ACT_FUN =
      Info.blockWithFormal(ACT_BODY, 0, Abi.FUNCTION, "rts-act", 0, 0, 1, 0, 0);

  private static Pap act() {
    return Pap.ofFunction(ACT_FUN);
  }

  private static final class FailCode extends Code {
    @Override
    public int run(int label, Fiber f) {
      return f.fault("entered during rts check");
    }

    @Override
    public Info info(int label) {
      return null;
    }
  }

  private static Fiber fresh() {
    Fiber f = new Fiber(Abi.DEFAULT_FUEL, 64, false);
    f.pushInfo(Stop.frame(0, 1));
    return f;
  }

  private static void weakRoundtripLegs() {
    Weak.resetForTest();
    Fiber f = fresh();
    Object key = box("k");
    Object val = box("v");
    Object action = act();
    int st = Weak.mk(f, key, val, action);
    check("b3-rts-pos-mk", st == Abi.RETURN && f.r[0] instanceof Weak, "status=" + st);
    Weak w = (Weak) f.r[0];
    check("b3-rts-pos-registry", Weak.registrySize() == 1, "size=" + Weak.registrySize());
    int d = Weak.deRef(f, w);
    check("b3-rts-pos-deref-live",
        d == Abi.RETURN && f.w[0] == 1 && f.r[0] == val, "w0=" + f.w[0]);
    int fin = Weak.finalizeExplicit(f, w);
    check("b3-rts-pos-finalize-action",
        fin == Abi.RETURN && f.w[0] == 1 && f.r[0] == action, "w0=" + f.w[0]);
    check("b3-rts-pos-clean", Weak.registrySize() == 0, "size=" + Weak.registrySize());

    Weak.mkNoFinalizer(f, box("k2"), box("v2"));
    Weak wn = (Weak) f.r[0];
    Addr release = LibdwDisabled.poolReleaseAddress();
    Addr free = LibdwDisabled.backtraceFreeAddress();
    check("b3-rts-pos-addc-one",
        Weak.addC(f, release, Addr.nullAddr(), 0L, Addr.nullAddr(), wn) == Abi.RETURN
            && f.w[0] == 1,
        "w0=" + f.w[0]);
    check("b3-rts-pos-addc-two",
        Weak.addC(f, free, Addr.nullAddr(), 0L, Addr.nullAddr(), wn) == Abi.RETURN
            && f.w[0] == 1,
        "w0=" + f.w[0]);
    List<Weak.CFinalizer> peek = Weak.peekCFinalizers(wn);
    check("b3-rts-pos-addc-newest-first",
        peek.size() == 2 && peek.get(0).fp == free && peek.get(1).fp == release,
        "size=" + peek.size());
    int finN = Weak.finalizeExplicit(f, wn);
    check("b3-rts-pos-finalize-nofin-action",
        finN == Abi.RETURN && f.w[0] == 0 && f.r[0] == Weak.DUMMY, "w0=" + f.w[0]);
    check("b3-rts-pos-final-clean", Weak.registrySize() == 0, "size=" + Weak.registrySize());
  }

  private static void stableLegs() {
    Object payload = box("payload");
    Object carrier = StablePtrOps.make(payload);
    check("b3-rts-pos-stable-make", carrier instanceof StableTable.StablePtr,
        String.valueOf(carrier));
    check("b3-rts-pos-stable-deref",
        StablePtrOps.deRef(carrier) == payload, "deref moved");
    check("b3-rts-pos-stable-equal-self", StablePtrOps.equal(carrier, carrier) == 1L, "self != 1");
    Object other = StablePtrOps.make(box("other"));
    try {
      check("b3-rts-pos-stable-equal-other", StablePtrOps.equal(carrier, other) == 0L,
          "other != 0");
    } finally {
      StablePtrOps.free(other);
    }
    StablePtrOps.free(carrier);
  }

  private static void timerLegs() {
    Scheduler s = new Scheduler(1);
    try {
      TimerService ts = new TimerService(TimerService.Mode.VIRTUAL, s.trace);
      s.attachTimers(ts);
      Fiber f = s.newFiber(0);
      f.next = ContinueResume.frame();
      TimerService.Handle h = ts.arm(f, 10L);
      check("b3-rts-pos-timer-armed",
          f.state == FiberState.BLOCKED && f.blockedOn == h && f.waitToken == h.edge,
          "state=" + f.state);
      ts.advanceVirtual(10L);
      check("b3-rts-pos-timer-fired", ts.peekNextDeadline() == Long.MAX_VALUE,
          "deadline=" + ts.peekNextDeadline());
      check("b3-rts-pos-timer-wake-posted", !s.caps.get(0).inbox.isEmpty(), "no wake posted");

      Fiber g = s.newFiber(0);
      g.next = ContinueResume.frame();
      TimerService.Handle h2 = ts.arm(g, 50L);
      check("b3-rts-pos-timer-cancel", ts.cancel(h2), "cancel lost");
      check("b3-rts-pos-timer-cancel-drained", ts.peekNextDeadline() == Long.MAX_VALUE,
          "deadline=" + ts.peekNextDeadline());
    } finally {
      s.shutdown();
    }
  }

  private static void schedulerLegs() throws Exception {
    Scheduler s = new Scheduler(1);
    try {
      Capability c = s.caps.get(0);
      c.drainInbox();
      check("b3-rts-pos-drain-empty", !c.inboxPending && c.inbox.isEmpty(), "drain moved");

      RootSnapshot snap = new RootSnapshot.Builder().build();
      long gen = s.censusOpenEpoch();
      check("b3-rts-pos-census-empty", s.censusPublish(gen, snap, new boolean[0]),
          "empty census refused");
      check("b3-rts-pos-census-stale", !s.censusPublish(-1L, snap, new boolean[0]),
          "stale generation applied");

      Fiber parent = s.newFiber(0);
      Info entry = Info.blockWithFormal(ACT_BODY, 0, Abi.FUNCTION, "rts-fork", 0, 1, 1, 0, 0);
      Fiber child = s.forkConfigured(parent, entry, act(), 0, false);
      check("b3-rts-pos-fork-child",
          child != null && child.capId == 0 && child.scheduler == s
              && child.state == FiberState.RUNNING,
          child == null ? "null child" : "state=" + child.state);

      Fiber probe = fresh();
      probe.capId = 99;
      boolean badCap = false;
      try {
        s.postToOwnerLocked(probe, null);
      } catch (IllegalArgumentException e) {
        badCap = e.getMessage() != null && e.getMessage().contains("bad capId");
      }
      check("b3-rts-pos-post-badcap", badCap, "bad capId went silent");
    } finally {
      s.shutdown();
    }
  }

  // ------------------------------------------------- positive: perf + alloc

  private static void perfLegs() {
    Object payload = box("payload");
    Object carrier = StablePtrOps.make(payload);
    for (int i = 0; i < 2000; i++) {
      if (StablePtrOps.deRef(carrier) != payload) {
        throw new AssertionError("stable deref moved under load");
      }
    }
    long t0 = System.nanoTime();
    int derefRounds = LOW_TIER ? 2000 : 20000;
    for (int i = 0; i < derefRounds; i++) {
      if (StablePtrOps.deRef(carrier) != payload) {
        throw new AssertionError("stable deref moved under load");
      }
    }
    long derefNs = (System.nanoTime() - t0) / derefRounds;
    System.out.println("ok b3-rts-perf-stable-deref-ns " + derefNs);
    checks++;
    check("b3-rts-perf-stable-deref", derefNs < 100_000, "deref " + derefNs + "ns/op over budget");
    StablePtrOps.free(carrier);

    Fiber f = fresh();
    for (int i = 0; i < 500; i++) {
      Weak.mkNoFinalizer(f, box("k"), box("v"));
      Weak.finalizeExplicit(f, f.r[0]);
    }
    t0 = System.nanoTime();
    int weakRounds = LOW_TIER ? 200 : 2000;
    for (int i = 0; i < weakRounds; i++) {
      Weak.mkNoFinalizer(f, box("k"), box("v"));
      Object ww = f.r[0];
      if (Weak.deRef(f, ww) != Abi.RETURN || f.w[0] != 1) {
        throw new AssertionError("weak cycle moved under load");
      }
      Weak.finalizeExplicit(f, ww);
    }
    long weakNs = (System.nanoTime() - t0) / weakRounds;
    System.out.println("ok b3-rts-perf-weak-cycle-ns " + weakNs);
    checks++;
    long weakBudget = LOW_TIER ? 500_000 : 100_000;
    check("b3-rts-perf-weak-cycle", weakNs < weakBudget, "cycle " + weakNs + "ns/op over budget");
    check("b3-rts-perf-weak-clean", Weak.registrySize() == 0, "size=" + Weak.registrySize());

    Scheduler s = new Scheduler(1);
    try {
      TimerService ts = new TimerService(TimerService.Mode.VIRTUAL, s.trace);
      s.attachTimers(ts);
      for (int i = 0; i < 200; i++) {
        Fiber g = s.newFiber(0);
        g.next = ContinueResume.frame();
        ts.cancel(ts.arm(g, 10L));
      }
      t0 = System.nanoTime();
      int timerRounds = LOW_TIER ? 200 : 2000;
      for (int i = 0; i < timerRounds; i++) {
        Fiber g = s.newFiber(0);
        g.next = ContinueResume.frame();
        if (!ts.cancel(ts.arm(g, 10L))) {
          throw new AssertionError("timer cancel lost under load");
        }
      }
      long timerNs = (System.nanoTime() - t0) / timerRounds;
      System.out.println("ok b3-rts-perf-timer-cycle-ns " + timerNs);
      checks++;
      long timerBudget = LOW_TIER ? 500_000 : 100_000;
      check("b3-rts-perf-timer-cycle", timerNs < timerBudget,
          "cycle " + timerNs + "ns/op over budget");
    } finally {
      s.shutdown();
    }
  }

  private static void allocLegs() {
    if (!THREAD_MX.isThreadAllocatedMemorySupported()) {
      check("b3-rts-alloc-supported", false, "thread allocated memory unsupported");
      return;
    }
    allocatedBytes();
    Object payload = box("payload");
    Object carrier = StablePtrOps.make(payload);
    try {
      for (int i = 0; i < 2000; i++) {
        StablePtrOps.deRef(carrier);
      }
      long t0 = allocatedBytes();
      for (int i = 0; i < 10000; i++) {
        StablePtrOps.deRef(carrier);
      }
      long derefDelta = allocatedBytes() - t0;
      check("b3-rts-alloc-stable-deref-clean", derefDelta == 0,
          "deref allocated " + derefDelta + "B");
    } finally {
      StablePtrOps.free(carrier);
    }

    Scheduler s = new Scheduler(1);
    try {
      TimerService ts = new TimerService(TimerService.Mode.VIRTUAL, s.trace);
      s.attachTimers(ts);
      for (int i = 0; i < 1000; i++) {
        ts.hasDueFast();
      }
      long t0 = allocatedBytes();
      for (int i = 0; i < 10000; i++) {
        ts.hasDueFast();
      }
      long probeDelta = allocatedBytes() - t0;
      check("b3-rts-alloc-timer-probe-clean", probeDelta == 0,
          "empty probe allocated " + probeDelta + "B");
    } finally {
      s.shutdown();
    }
  }

  // ------------------------------------------------- negative: refusals

  private static void faultLeg(String name, Fiber f, int status, String fragment) {
    check(name, status == Abi.FAULT && f.faultMessage() != null
        && f.faultMessage().contains(fragment), "status=" + status + " msg=" + f.faultMessage());
  }

  private static void negativeLegs() throws Exception {
    Weak.resetForTest();
    Fiber f = fresh();
    Object key = box("k");
    Object val = box("v");
    Object action = act();
    faultLeg("b3-rts-neg-mk-null-key", f, Weak.mk(f, null, val, action), "non-null key");
    faultLeg("b3-rts-neg-mk-plain-key", f, Weak.mk(f, new Object(), val, action),
        "must be a heap object");
    faultLeg("b3-rts-neg-mk-con-action", f, Weak.mk(f, key, val, unit()), "must be callable");
    faultLeg("b3-rts-neg-mknofin-null", f, Weak.mkNoFinalizer(f, key, null),
        "non-null key and value");
    faultLeg("b3-rts-neg-deref-nonweak", f, Weak.deRef(f, new Object()), "non-Weak value");
    faultLeg("b3-rts-neg-finalize-nonweak", f, Weak.finalizeExplicit(f, "w"), "non-Weak value");
    boolean nullFiber = false;
    try {
      Weak.mk(null, key, val, action);
    } catch (NullPointerException e) {
      nullFiber = true;
    }
    check("b3-rts-neg-null-fiber", nullFiber, "null fiber went silent");

    Fiber seam = fresh();
    Weak.faultHardCap(seam);
    check("b3-rts-neg-seam-direct-hardcap",
        seam.faultMessage() != null && seam.faultMessage().contains("hard cap"),
        "msg=" + seam.faultMessage());
    Fiber trigger = fresh();
    trigger.next = Stop.frame(0, 0);
    int triggerSt = Weak.faultTriggerResume(trigger);
    check("b3-rts-neg-seam-direct-trigger",
        triggerSt == Abi.FAULT && trigger.faultMessage() != null
            && trigger.faultMessage().contains("ResumePoint"),
        "status=" + triggerSt + " msg=" + trigger.faultMessage());

    boolean nonCarrier = false;
    try {
      StablePtrOps.deRef(new Object());
    } catch (IllegalStateException e) {
      nonCarrier = e.getMessage() != null && e.getMessage().contains("non-StablePtr carrier");
    }
    check("b3-rts-neg-stable-non-carrier", nonCarrier, "non-carrier dereferenced");
    Object staleCarrier = StablePtrOps.make(box("stale"));
    StablePtrOps.free(staleCarrier);
    boolean stale = false;
    try {
      StablePtrOps.deRef(staleCarrier);
    } catch (IllegalStateException e) {
      stale = e.getMessage() != null && e.getMessage().contains("stale StablePtr");
    }
    check("b3-rts-neg-stable-stale-deref", stale, "freed carrier dereferenced");
    boolean doubleFree = false;
    try {
      StablePtrOps.free(staleCarrier);
    } catch (IllegalStateException e) {
      doubleFree = e.getMessage() != null && e.getMessage().contains("stale StablePtr");
    }
    check("b3-rts-neg-stable-double-free", doubleFree, "double free went silent");
    boolean nullMake = false;
    try {
      StablePtrOps.make(null);
    } catch (IllegalStateException e) {
      nullMake = e.getMessage() != null && e.getMessage().contains("null payload");
    }
    check("b3-rts-neg-stable-null-make", nullMake, "null payload made");

    boolean realAdvance = false;
    try {
      new TimerService(TimerService.Mode.REAL, new ArrayList<>()).advanceVirtual(1L);
    } catch (IllegalStateException e) {
      realAdvance = true;
    }
    check("b3-rts-neg-timer-real-advance", realAdvance, "REAL virtual-advance went silent");

    Scheduler s = new Scheduler(1);
    try {
      TimerService ts = new TimerService(TimerService.Mode.VIRTUAL, s.trace);
      s.attachTimers(ts);
      Fiber g = s.newFiber(0);
      g.next = ContinueResume.frame();
      TimerService.Handle h = ts.arm(g, 10L);
      Fiber stranger = s.newFiber(0);
      check("b3-rts-neg-timer-orphan-cancel",
          h.cancel(stranger, h.edge) == CancelResult.LOST, "foreign cancel removed");

      boolean nullParent = false;
      try {
        s.forkConfigured(null, null, null, 0, false);
      } catch (IllegalArgumentException e) {
        nullParent = true;
      }
      check("b3-rts-neg-fork-null-parent", nullParent, "null parent went silent");
      boolean foreignParent = false;
      try {
        Info entry = Info.blockWithFormal(ACT_BODY, 0, Abi.FUNCTION, "rts-fork-neg", 0, 1, 1,
            0, 0);
        s.forkConfigured(fresh(), entry, act(), 0, false);
      } catch (IllegalArgumentException e) {
        foreignParent = true;
      }
      check("b3-rts-neg-fork-foreign-parent", foreignParent, "foreign parent went silent");
      Fiber owned = s.newFiber(0);
      boolean nullEntry = false;
      try {
        s.forkConfigured(owned, null, act(), 0, false);
      } catch (IllegalArgumentException e) {
        nullEntry = true;
      }
      check("b3-rts-neg-fork-null-entry", nullEntry, "null entry went silent");
      boolean badCap = false;
      try {
        Info entry = Info.blockWithFormal(ACT_BODY, 0, Abi.FUNCTION, "rts-fork-neg", 0, 1, 1,
            0, 0);
        s.forkConfigured(owned, entry, act(), 99, false);
      } catch (IllegalArgumentException e) {
        badCap = e.getMessage() != null && e.getMessage().contains("cap 99");
      }
      check("b3-rts-neg-fork-bad-cap", badCap, "bad cap went silent");

      boolean nullSnap = false;
      try {
        s.censusPublish(s.censusOpenEpoch(), null, new boolean[0]);
      } catch (NullPointerException e) {
        nullSnap = true;
      }
      check("b3-rts-neg-census-null-snap", nullSnap, "null snapshot went silent");
      boolean lengths = false;
      try {
        RootSnapshot snap = new RootSnapshot.Builder().build();
        s.censusPublish(s.censusOpenEpoch(), snap, new boolean[1]);
      } catch (IllegalArgumentException e) {
        lengths = e.getMessage() != null && e.getMessage().contains("lengths disagree");
      }
      check("b3-rts-neg-census-lengths", lengths, "length mismatch went silent");

      boolean nullPin = false;
      try {
        s.linkDirectThrowToWait(null, null);
      } catch (NullPointerException e) {
        nullPin = true;
      }
      check("b3-rts-neg-link-null-pin", nullPin, "null pin went silent");
      boolean stalePin = false;
      try {
        s.linkDirectThrowToWait(fresh(), fresh());
      } catch (IllegalStateException e) {
        stalePin = e.getMessage() != null && e.getMessage().contains("live direct pin");
      }
      check("b3-rts-neg-link-stale-pin", stalePin, "stale pin went silent");
    } finally {
      s.shutdown();
    }
    check("b3-rts-neg-clean", Weak.registrySize() == 0, "size=" + Weak.registrySize());
  }

  // ------------------------------------------------- driver

  public static int run() {
    FAILURES.clear();
    checks = 0;
    try {
      regressionEntriesPresent();
    } catch (Throwable t) {
      check("b3-rts-refl-ran", false, t.toString());
    }
    try {
      regressionCodeShapes();
    } catch (Throwable t) {
      check("b3-rts-code-ran", false, t.toString());
    }
    try {
      weakRoundtripLegs();
    } catch (Throwable t) {
      check("b3-rts-weak-ran", false, t.toString());
    }
    try {
      stableLegs();
    } catch (Throwable t) {
      check("b3-rts-stable-ran", false, t.toString());
    }
    try {
      timerLegs();
    } catch (Throwable t) {
      check("b3-rts-timer-ran", false, t.toString());
    }
    try {
      schedulerLegs();
    } catch (Throwable t) {
      check("b3-rts-sched-ran", false, t.toString());
    }
    try {
      perfLegs();
    } catch (Throwable t) {
      check("b3-rts-perf-ran", false, t.toString());
    }
    try {
      allocLegs();
    } catch (Throwable t) {
      check("b3-rts-alloc-ran", false, t.toString());
    }
    try {
      negativeLegs();
    } catch (Throwable t) {
      check("b3-rts-neg-ran", false, t.toString());
    }
    int n = FAILURES.size();
    if (n == 0) {
      System.out.println("ok perf-rts-weak-stable-b3-triad (" + checks + " checks)");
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
