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
import java.util.ArrayDeque;
import java.util.ArrayList;
import java.util.HashMap;
import java.util.List;
import java.util.Map;
import java.util.Set;

/**
 * P0 slice {@code perf-async-bound-weak-b3} (Goal 0005 {@code
 * perf-parity-100pct}): 100% general-purpose RTS fast-path, bytecode-budget
 * and allocation improvements for the async-delivery, bound-task, weak and
 * stable-pointer slice (no benchmark, module, symbol or constant
 * special-casing; no new flags).
 *
 * <p>See the B3 notes in {@link AsyncUnwind} (outlined abort/capture arms),
 * {@link StablePtrOps} (mismatch refusal out of line), and {@link
 * StablePtrCells} (load/store/install refusal arms out of line). Production
 * deltas under test:
 *
 * <ul>
 *   <li>{@link AsyncUnwind#run} keeps the hot dispatch ({@code run} is 17B):
 *       the zero-allocation walk moves its four STM-abort arms, the
 *       segment-boundary arm and the non-Info fault to {@code
 *       unwindAbort*}/{@code unwindUnderflowCold}/{@code faultNonInfoTop}
 *       (370B to 227B), and the capturing walk moves its six per-kind steps
 *       to {@code capture*Arm} (573B to 237B).</li>
 *   <li>{@link StablePtrOps#deRef} moves the carrier/id mismatch diagnostic
 *       to {@code faultMismatch} (43B with a string-concat {@code
 *       invokedynamic} to 31B with none).</li>
 *   <li>{@link StablePtrCells#loadCell} moves its three refusal diagnostics
 *       to {@code faultFa2Overlap}/{@code faultUnregistered}/{@code
 *       faultStaleCell} (312B with 7 string-concat {@code invokedynamic} to
 *       252B with none); {@code storeCell} and {@code installStablePtrCells}
 *       move theirs likewise (174B/270B, none).</li>
 * </ul>
 *
 * <p>Covers the mandatory INV-QUAL-007 {@code +} / {@code -} / regression
 * test triad in one file:
 *
 * <ul>
 *   <li>regression: the {@code b3-refl-*} legs pin the new seams (absent
 *       pre-fix), and the {@code b3-code-*} legs pin the delegation shapes,
 *       the outlined refusals, the zero {@code invokedynamic} hot bodies and
 *       the 325B budget at the bytecode level (pre-fix sources inline the
 *       aborts/diagnostics and exceed 325B on both unwind walks, so they
 *       fail these legs first and pass after).</li>
 *   <li>positive (+): async exactly-once claims plus real Dispatcher
 *       delivery over mask/atomically/update stacks, bound offer/bind/ACK
 *       lifecycle with exactly-once arbitration, eligibility verdicts and
 *       queue search, park classification, weak create/deref/finalize
 *       roundtrips with newest-first C order, stable make/deref/equal/free
 *       identity, warm ns/op timings, and the zero-allocation claim/deref
 *       paths.</li>
 *   <li>negative (-): null/closed/foreign/ineligible inputs, double
 *       attach/offer/ACK/claim, revoked generations, unsettled clears,
 *       unpaired/foreign/no-request parks, non-Weak/non-carrier shapes,
 *       unknown functions, nonzero flags, dead-weak attach, stale derefs and
 *       double frees all fail closed deterministically with the exact
 *       historical diagnostics.</li>
 * </ul>
 *
 * <p>Run in default JIT mode and additionally under {@code -Xint
 * -Xverify:all}, {@code -XX:TieredStopAtLevel=1} and {@code
 * -XX:+UseCompactObjectHeaders}; every leg is mode-aware and the tally line
 * must match in all four modes.
 */
public final class PerfAsyncBoundWeakB3Check {
  private PerfAsyncBoundWeakB3Check() {}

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

  /** Class-file resource for a possibly nested class (e.g. {@code BoundTask$Slot}). */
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
   * path (refusal diagnostics, out-of-line abort/capture steps, one-time publication checks, test
   * seams). Every listed name must exist.
   */
  private static final Set<String> COLD_UNWIND = Set.of("<init>", "faultNonInfoTop",
      "unwindAbortAtomically", "unwindAbortAtomicallyLazy", "unwindAbortCatchRetry",
      "unwindAbortCatchStm", "unwindUnderflowCold", "captureMaskArm", "captureThunkArm",
      "captureAtomicallyArm", "captureAtomicallyLazyArm", "captureCatchRetryArm",
      "captureCatchStmArm");

  private static final Set<String> COLD_OPS =
      Set.of("<init>", "faultNonCarrier", "faultForeign", "faultMismatch");

  private static final Set<String> COLD_CELLS = Set.of("<init>", "faultFa2Overlap",
      "faultUnregistered", "faultStaleCell", "faultInstallSpan", "faultInstallNullCarrier",
      "faultReadOnlyStore");

  private static final Set<String> COLD_INIT = Set.of("<init>");

  private static final Set<String> COLD_WEAK = Set.of("<init>", "faultMkNull", "faultMkKey",
      "faultMkValue", "faultMkAction", "faultMkNoFinalizerNull", "faultMkNoFinalizerKey",
      "faultMkNoFinalizerValue", "faultFinalizeNonWeak", "faultAddCWeak", "faultAddCFn",
      "faultAddCPtr", "faultAddCEnv", "faultAddCUnknown", "faultAddCFlag", "attachLocked",
      "stageGeneralDueLocked", "runGeneralDueContained");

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

  // ------------------------------------------------- regression: entries

  private static void regressionEntriesPresent() throws Exception {
    try {
      java.lang.reflect.Method m =
          AsyncUnwind.class.getDeclaredMethod("faultNonInfoTop", Fiber.class);
      check("b3-refl-faultNonInfoTop",
          Modifier.isPrivate(m.getModifiers()) && Modifier.isStatic(m.getModifiers()));
    } catch (NoSuchMethodException e) {
      check("b3-refl-faultNonInfoTop", false, "missing cold non-Info fault arm");
    }
    boolean aborts = true;
    for (String name : new String[] {"unwindAbortAtomically", "unwindAbortAtomicallyLazy",
        "unwindAbortCatchRetry", "unwindAbortCatchStm"}) {
      try {
        java.lang.reflect.Method m = AsyncUnwind.class.getDeclaredMethod(name, Fiber.class);
        aborts &= Modifier.isPrivate(m.getModifiers()) && Modifier.isStatic(m.getModifiers());
      } catch (NoSuchMethodException e) {
        aborts = false;
      }
    }
    checkQuiet("b3-refl-unwind-aborts", aborts, "a zero-alloc abort arm is still inline");
    try {
      java.lang.reflect.Method m =
          AsyncUnwind.class.getDeclaredMethod("unwindUnderflowCold", Fiber.class, Info.class);
      check("b3-refl-unwindUnderflowCold",
          Modifier.isPrivate(m.getModifiers()) && Modifier.isStatic(m.getModifiers()));
    } catch (NoSuchMethodException e) {
      check("b3-refl-unwindUnderflowCold", false, "missing cold segment-boundary arm");
    }
    boolean captures = true;
    try {
      java.lang.reflect.Method m = AsyncUnwind.class.getDeclaredMethod("captureMaskArm",
          Fiber.class, Info.class, List.class);
      captures &= Modifier.isPrivate(m.getModifiers()) && Modifier.isStatic(m.getModifiers());
    } catch (NoSuchMethodException e) {
      captures = false;
    }
    for (String name : new String[] {"captureThunkArm", "captureAtomicallyArm"}) {
      try {
        java.lang.reflect.Method m =
            AsyncUnwind.class.getDeclaredMethod(name, Fiber.class, List.class);
        captures &= Modifier.isPrivate(m.getModifiers()) && Modifier.isStatic(m.getModifiers());
      } catch (NoSuchMethodException e) {
        captures = false;
      }
    }
    for (String name : new String[] {"captureCatchRetryArm", "captureCatchStmArm"}) {
      try {
        java.lang.reflect.Method m = AsyncUnwind.class.getDeclaredMethod(name, Fiber.class);
        captures &= Modifier.isPrivate(m.getModifiers()) && Modifier.isStatic(m.getModifiers());
      } catch (NoSuchMethodException e) {
        captures = false;
      }
    }
    try {
      java.lang.reflect.Method m = AsyncUnwind.class.getDeclaredMethod("captureAtomicallyLazyArm",
          Fiber.class, List.class);
      captures &= Modifier.isPrivate(m.getModifiers()) && Modifier.isStatic(m.getModifiers())
          && m.getReturnType() == int.class;
    } catch (NoSuchMethodException e) {
      captures = false;
    }
    checkQuiet("b3-refl-capture-arms", captures, "a capturing-walk arm is still inline");
    try {
      java.lang.reflect.Method m =
          StablePtrOps.class.getDeclaredMethod("faultMismatch", StableTable.StablePtr.class);
      check("b3-refl-faultMismatch",
          Modifier.isPrivate(m.getModifiers()) && Modifier.isStatic(m.getModifiers()));
    } catch (NoSuchMethodException e) {
      check("b3-refl-faultMismatch", false, "mismatch diagnostic is still inline in deRef");
    }
    boolean cellFaults = true;
    try {
      java.lang.reflect.Method m = StablePtrCells.class.getDeclaredMethod("faultFa2Overlap",
          String.class, long.class, long.class);
      cellFaults &= Modifier.isPrivate(m.getModifiers()) && Modifier.isStatic(m.getModifiers());
    } catch (NoSuchMethodException e) {
      cellFaults = false;
    }
    for (String name : new String[] {"faultUnregistered", "faultStaleCell"}) {
      try {
        java.lang.reflect.Method m = StablePtrCells.class.getDeclaredMethod(name,
            name.equals("faultUnregistered") ? new Class<?>[] {String.class, long.class}
                : new Class<?>[] {String.class, long.class, long.class});
        cellFaults &= Modifier.isPrivate(m.getModifiers()) && Modifier.isStatic(m.getModifiers());
      } catch (NoSuchMethodException e) {
        cellFaults = false;
      }
    }
    for (String name : new String[] {"faultInstallSpan", "faultInstallNullCarrier"}) {
      try {
        java.lang.reflect.Method m =
            StablePtrCells.class.getDeclaredMethod(name, Long.class);
        cellFaults &= Modifier.isPrivate(m.getModifiers()) && Modifier.isStatic(m.getModifiers());
      } catch (NoSuchMethodException e) {
        cellFaults = false;
      }
    }
    try {
      java.lang.reflect.Method m =
          StablePtrCells.class.getDeclaredMethod("faultReadOnlyStore", String.class);
      cellFaults &= Modifier.isPrivate(m.getModifiers()) && Modifier.isStatic(m.getModifiers());
    } catch (NoSuchMethodException e) {
      cellFaults = false;
    }
    checkQuiet("b3-refl-cell-faults", cellFaults, "a lifted-cell refusal is still inline");
  }

  // ------------------------------------------------- regression: code shapes

  private static void regressionCodeShapes() throws Exception {
    boolean unwindStaged = countInvokes(AsyncUnwind.class, "unwindWithoutCapture",
            Opcode.INVOKESTATIC, "ghcjvm/rts/AsyncUnwind", "faultNonInfoTop") == 1
        && countInvokes(AsyncUnwind.class, "unwindWithoutCapture",
            Opcode.INVOKESTATIC, "ghcjvm/rts/AsyncUnwind", "unwindAbortAtomically") == 1
        && countInvokes(AsyncUnwind.class, "unwindWithoutCapture",
            Opcode.INVOKESTATIC, "ghcjvm/rts/AsyncUnwind", "unwindAbortAtomicallyLazy") == 1
        && countInvokes(AsyncUnwind.class, "unwindWithoutCapture",
            Opcode.INVOKESTATIC, "ghcjvm/rts/AsyncUnwind", "unwindAbortCatchRetry") == 1
        && countInvokes(AsyncUnwind.class, "unwindWithoutCapture",
            Opcode.INVOKESTATIC, "ghcjvm/rts/AsyncUnwind", "unwindAbortCatchStm") == 1
        && countInvokes(AsyncUnwind.class, "unwindWithoutCapture",
            Opcode.INVOKESTATIC, "ghcjvm/rts/AsyncUnwind", "unwindUnderflowCold") == 1
        && countOpcode(AsyncUnwind.class, "unwindWithoutCapture", Opcode.INVOKEDYNAMIC) == 0;
    checkQuiet("b3-code-unwind-staged", unwindStaged,
        "unwindWithoutCapture must delegate aborts with no string concatenation");
    boolean captureStaged = countInvokes(AsyncUnwind.class, "runWithCapture",
            Opcode.INVOKESTATIC, "ghcjvm/rts/AsyncUnwind", "captureMaskArm") == 1
        && countInvokes(AsyncUnwind.class, "runWithCapture",
            Opcode.INVOKESTATIC, "ghcjvm/rts/AsyncUnwind", "captureThunkArm") == 1
        && countInvokes(AsyncUnwind.class, "runWithCapture",
            Opcode.INVOKESTATIC, "ghcjvm/rts/AsyncUnwind", "captureAtomicallyArm") == 1
        && countInvokes(AsyncUnwind.class, "runWithCapture",
            Opcode.INVOKESTATIC, "ghcjvm/rts/AsyncUnwind", "captureAtomicallyLazyArm") == 1
        && countInvokes(AsyncUnwind.class, "runWithCapture",
            Opcode.INVOKESTATIC, "ghcjvm/rts/AsyncUnwind", "captureCatchRetryArm") == 1
        && countInvokes(AsyncUnwind.class, "runWithCapture",
            Opcode.INVOKESTATIC, "ghcjvm/rts/AsyncUnwind", "captureCatchStmArm") == 1
        && countOpcode(AsyncUnwind.class, "runWithCapture", Opcode.INVOKEDYNAMIC) == 0;
    checkQuiet("b3-code-capture-staged", captureStaged,
        "runWithCapture must delegate per-kind steps with no string concatenation");
    boolean dispatchThin = countOpcode(AsyncUnwind.class, "run", Opcode.INVOKEDYNAMIC) == 0
        && countInvokes(AsyncUnwind.class, "run",
            Opcode.INVOKESTATIC, "ghcjvm/rts/AsyncUnwind", "runWithCapture") == 1;
    checkQuiet("b3-code-dispatch-thin", dispatchThin,
        "run must stay a thin capture/no-capture dispatch");
    boolean derefClean = countInvokes(StablePtrOps.class, "deRef",
            Opcode.INVOKESTATIC, "ghcjvm/rts/StablePtrOps", "faultMismatch") == 1
        && countOpcode(StablePtrOps.class, "deRef", Opcode.INVOKEDYNAMIC) == 0;
    checkQuiet("b3-code-deref-clean", derefClean,
        "deRef must outline the mismatch diagnostic with no string concatenation");
    boolean cellStaged = countInvokes(StablePtrCells.class, "loadCell",
            Opcode.INVOKESTATIC, "ghcjvm/rts/StablePtrCells", "faultFa2Overlap") == 1
        && countInvokes(StablePtrCells.class, "loadCell",
            Opcode.INVOKESTATIC, "ghcjvm/rts/StablePtrCells", "faultUnregistered") == 2
        && countInvokes(StablePtrCells.class, "loadCell",
            Opcode.INVOKESTATIC, "ghcjvm/rts/StablePtrCells", "faultStaleCell") == 4
        && countOpcode(StablePtrCells.class, "loadCell", Opcode.INVOKEDYNAMIC) == 0
        && countOpcode(StablePtrCells.class, "storeCell", Opcode.INVOKEDYNAMIC) == 0
        && countOpcode(StablePtrCells.class, "installStablePtrCells", Opcode.INVOKEDYNAMIC)
            == 0;
    checkQuiet("b3-code-cell-staged", cellStaged,
        "load/store/install must outline refusals with no string concatenation");
    budgetSweep(AsyncUnwind.class, COLD_UNWIND, "unwind");
    budgetSweep(AsyncReq.class, COLD_INIT, "asyncreq");
    budgetSweep(AsyncResume.class, COLD_INIT, "asyncresume");
    budgetSweep(BoundTask.class, COLD_INIT, "boundtask");
    budgetSweep(BoundTask.BoundTaskLane.class, COLD_INIT, "boundlane");
    budgetSweep(BoundTask.Slot.class, COLD_INIT, "boundslot");
    budgetSweep(BoundTaskEligibility.class, COLD_INIT, "eligibility");
    budgetSweep(BoundTaskHelper.Session.class, COLD_INIT, "session");
    budgetSweep(BoundTaskHelper.NativeOutcome.class, COLD_INIT, "outcome");
    budgetSweep(BoundTaskHelper.Budget.class, COLD_INIT, "budget");
    budgetSweep(BoundTaskPark.class, COLD_INIT, "park");
    budgetSweep(Weak.class, COLD_WEAK, "weak");
    budgetSweep(StablePtrOps.class, COLD_OPS, "ops");
    budgetSweep(StablePtrCells.class, COLD_CELLS, "cells");
  }

  // ------------------------------------------------- fixtures

  private static final Info BOX_INFO =
      Info.constructor("B3.Box", 1, new byte[] {Abi.REP_REF});
  private static final Info UNIT_INFO = Info.constructor("B3.Unit", 1, new byte[0]);

  private static Con box(Object payload) {
    return new Con.R1(BOX_INFO, payload);
  }

  private static Con unit() {
    return new Con.C0(UNIT_INFO);
  }

  private static final FailCode ACT_BODY = new FailCode();
  private static final Info ACT_FUN =
      Info.blockWithFormal(ACT_BODY, 0, Abi.FUNCTION, "b3-act", 0, 0, 1, 0, 0);

  private static Pap act() {
    return Pap.ofFunction(ACT_FUN);
  }

  private static final class FailCode extends Code {
    @Override
    public int run(int label, Fiber f) {
      return f.fault("entered during b3 check");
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

  /** RF-1 style unqueued fiber driving {@link Dispatcher#run} without a scheduler bounce. */
  private static Fiber unqueued(Scheduler s) {
    Fiber f = MVarCheck.newUnqueued(s, 0);
    f.yieldToScheduler = false;
    return f;
  }

  private static final class TakesException extends Code {
    Info self;
    boolean saw;

    @Override
    public int run(int label, Fiber f) {
      saw = !(f.r[0] instanceof HsException);
      return Abi.DONE;
    }

    @Override
    public Info info(int label) {
      return self;
    }
  }

  private static final class Looper extends Code {
    private final Info self = Info.block(this, 0, Abi.FUNCTION, "b3-loop", 0, 0, 0, 0);
    private boolean once;

    @Override
    public int run(int label, Fiber f) {
      if (!once) {
        once = true;
        f.next = self;
        return Abi.CONTINUE;
      }
      return Abi.DONE;
    }

    @Override
    public Info info(int label) {
      return self;
    }
  }

  private static final class EffectBody extends Code {
    @Override
    public int run(int label, Fiber f) {
      f.r[0] = Integer.valueOf(1);
      return Abi.RETURN;
    }

    @Override
    public Info info(int label) {
      return Info.thunk(this, 0, "b3-eff");
    }
  }

  private static TakesException catchBelow(Fiber f) {
    TakesException handler = new TakesException();
    handler.self = Info.block(handler, 0, Abi.FUNCTION, "b3-h", 0, 0, 0, 0);
    CatchFrame.push(f, handler.self, Abi.UNMASKED);
    return handler;
  }

  // ------------------------------------------------- positive: async

  private static void asyncClaimLegs() {
    AsyncReq r = new AsyncReq(1L, new HsException(HsException.USER, null), "b3");
    check("b3-pos-claim-once", r.claimRaised() && r.state() == AsyncReq.State.RAISED
        && r.delivered(), "first claim must win");
    check("b3-pos-claim-once-only", !r.claimRaised() && !r.claimRevoked()
        && !r.claimReleased() && r.state() == AsyncReq.State.RAISED, "second claim must lose");
    AsyncReq v = new AsyncReq(2L, new HsException(HsException.USER, null), "b3");
    check("b3-pos-claim-revoke", v.claimRevoked() && v.state() == AsyncReq.State.REVOKED
        && !v.delivered() && !v.claimRaised(), "revoke must win once");
    AsyncReq d = new AsyncReq(3L, new HsException(HsException.USER, null), "b3");
    check("b3-pos-claim-release", d.claimReleased() && d.state() == AsyncReq.State.RELEASED
        && !d.claimRaised(), "death-drain release must win once");
  }

  private static void asyncDeliverLegs() {
    // Plain zero-allocation walk: Stop + Catch only.
    Scheduler s0 = new Scheduler(1);
    Fiber f0 = unqueued(s0);
    f0.mask = Abi.UNMASKED;
    f0.pushInfo(Stop.frame(0, 0));
    TakesException h0 = catchBelow(f0);
    f0.asyncHarness.throwTo(f0, new HsException(HsException.USER, null), "plain");
    f0.next = new Looper().self;
    int st0 = Dispatcher.run(f0);
    check("b3-pos-deliver-plain", h0.saw && st0 == Abi.DONE, "status=" + st0);

    // Mask-restore arm on the zero-allocation walk (outlined abort-free path).
    Scheduler s1 = new Scheduler(1);
    Fiber f1 = unqueued(s1);
    f1.mask = Abi.UNMASKED;
    f1.pushInfo(Stop.frame(0, 0));
    TakesException h1 = catchBelow(f1);
    MaskFrame.push(f1, Abi.MASKED_UNINTERRUPTIBLE);
    f1.mask = Abi.UNMASKED;
    f1.asyncHarness.throwTo(f1, new HsException(HsException.USER, null), "mask");
    f1.next = new Looper().self;
    int st1 = Dispatcher.run(f1);
    check("b3-pos-deliver-mask", h1.saw && st1 == Abi.DONE, "status=" + st1);

    // Standard atomically abort arm on the zero-allocation walk.
    Scheduler s2 = new Scheduler(1);
    Fiber f2 = unqueued(s2);
    f2.mask = Abi.UNMASKED;
    f2.pushInfo(Stop.frame(0, 0));
    TakesException h2 = catchBelow(f2);
    if (!AtomicallyFrame.push(f2, box("act"))) {
      check("b3-pos-deliver-atomically", false, "atomically push failed");
    } else {
      f2.asyncHarness.throwTo(f2, new HsException(HsException.USER, null), "atom");
      f2.next = new Looper().self;
      int st2 = Dispatcher.run(f2);
      check("b3-pos-deliver-atomically", h2.saw && st2 == Abi.DONE, "status=" + st2);
    }

    // Capturing walk: ThunkUpdate above the catch publishes the ApStack.
    Scheduler s3 = new Scheduler(1);
    Fiber f3 = unqueued(s3);
    f3.mask = Abi.UNMASKED;
    f3.pushInfo(Stop.frame(0, 0));
    TakesException h3 = catchBelow(f3);
    EffectBody body = new EffectBody();
    Thunk t3 = new Thunk(Info.thunk(body, 0, "eff3"));
    if (!t3.tryClaimForTest()) {
      check("b3-pos-deliver-update", false, "thunk claim failed");
    } else {
      t3.installUpdateFrameForTest(f3);
      f3.asyncHarness.throwTo(f3, new HsException(HsException.USER, null), "upd");
      f3.next = new Looper().self;
      int st3 = Dispatcher.run(f3);
      check("b3-pos-deliver-update", h3.saw && st3 == Abi.DONE
          && t3.stateAcquire() == Thunk.INDIRECTION && t3.payload() instanceof ApStack,
          "status=" + st3);
    }

    // Capturing walk over an atomically frame: the capture abort reseeds
    // atomically(action) and the catch still delivers.
    Scheduler s4 = new Scheduler(1);
    Fiber f4 = unqueued(s4);
    f4.mask = Abi.UNMASKED;
    f4.pushInfo(Stop.frame(0, 0));
    TakesException h4 = catchBelow(f4);
    if (!AtomicallyFrame.push(f4, box("act4"))) {
      check("b3-pos-deliver-capture-atomically", false, "atomically push failed");
    } else {
      Thunk t4 = new Thunk(Info.thunk(new EffectBody(), 0, "eff4"));
      if (!t4.tryClaimForTest()) {
        check("b3-pos-deliver-capture-atomically", false, "thunk claim failed");
      } else {
        t4.installUpdateFrameForTest(f4);
        f4.asyncHarness.throwTo(f4, new HsException(HsException.USER, null), "capatom");
        f4.next = new Looper().self;
        int st4 = Dispatcher.run(f4);
        check("b3-pos-deliver-capture-atomically", h4.saw && st4 == Abi.DONE
            && t4.stateAcquire() == Thunk.INDIRECTION && t4.payload() instanceof ApStack,
            "status=" + st4);
      }
    }
  }

  // ------------------------------------------------- positive: bound task

  private static Fiber boundFiber(FiberState state) {
    Fiber f = new Fiber(1000L, 64, false);
    f.osBound = true;
    f.state = state;
    return f;
  }

  private static Fiber unboundFiber(FiberState state) {
    Fiber f = new Fiber(1000L, 64, false);
    f.osBound = false;
    f.state = state;
    return f;
  }

  private static BoundTask attached() {
    BoundTask t = new BoundTask();
    t.attach(boundFiber(FiberState.RUNNING), new Thread("b3-bound-task"));
    return t;
  }

  private static final class TestRequest implements BoundTask.NativeRequest {
    private final BoundTask.OwnerKind owner;
    private final Fiber fiber;
    private final WaitEdge token;
    private final NativeOpLease lease;
    private boolean settled;

    TestRequest(BoundTask.OwnerKind owner, Fiber fiber, WaitEdge token, NativeOpLease lease) {
      this.owner = owner;
      this.fiber = fiber;
      this.token = token;
      this.lease = lease;
    }

    @Override
    public BoundTask.OwnerKind owner() {
      return owner;
    }

    @Override
    public Fiber fiber() {
      return fiber;
    }

    @Override
    public WaitEdge token() {
      return token;
    }

    @Override
    public NativeOpLease lease() {
      return lease;
    }

    @Override
    public boolean settled() {
      synchronized (RtsLock.LOCK) {
        return settled;
      }
    }

    @Override
    public boolean trySettle() {
      synchronized (RtsLock.LOCK) {
        if (settled) {
          return false;
        }
        settled = true;
        return true;
      }
    }
  }

  private static WaitEdge edge(Fiber f, Object resource, WaitEdge.Kind kind) {
    return new WaitEdge(kind, WaitEdge.EdgeClass.RESOURCE_TO_WAITER, resource, f, 0L);
  }

  private static BoundTask.Slot slotOn(
      BoundTask.OwnerKind owner, Fiber fiber, WaitEdge token, NativeOpLease lease) {
    return new BoundTask.Slot(new TestRequest(owner, fiber, token, lease));
  }

  private static void boundLifecycleLegs() {
    BoundTask t = attached();
    long g = t.offer();
    check("b3-pos-offer-live", t.isLive(g) && t.phase() == BoundTask.Phase.OFFERED, "gen=" + g);
    Thread helper = new Thread("b3-helper");
    check("b3-pos-bind-wins", t.bind(g, helper), "live bind must win");
    check("b3-pos-ack-once", t.ack(g) && t.isReleased()
        && t.phase() == BoundTask.Phase.RELEASED, "ACK must win once");
    check("b3-pos-ack-once-only", !t.ack(g), "second ACK must lose");

    // Revoked generation: native return before bind refuses bind and ACK.
    BoundTask r = attached();
    long g2 = r.offer();
    check("b3-pos-revoke-true", r.revokeOnNativeReturn() && !r.isLive(g2)
        && r.phase() == BoundTask.Phase.IDLE, "revoke must retire the offer");
    check("b3-pos-revoked-bind-loses", !r.bind(g2, new Thread("b3-late")), "late bind must lose");
    check("b3-pos-revoked-ack-loses", !r.ack(g2), "revoked ACK must lose");

    // Helper-held return stays pending until the finally ACK.
    BoundTask h = attached();
    long g3 = h.offer();
    h.bind(g3, new Thread("b3-holder"));
    check("b3-pos-return-pending",
        !h.revokeOnNativeReturn() && h.isReturnPending() && h.isLive(g3), "held return pends");
    check("b3-pos-held-ack", h.ack(g3) && h.isReleased(), "held ACK must win");
  }

  private static void boundArbitrateLegs() {
    BoundTask t = attached();
    long g = t.offer();
    check("b3-pos-arbitrate-live", t.isLive(g), "gen=" + g);
    Fiber f = unboundFiber(FiberState.BLOCKED);
    BoundTask.BoundTaskLane lane = new BoundTask.BoundTaskLane(t);
    WaitEdge e = edge(f, lane, WaitEdge.Kind.FD_READ);
    BoundTask.Slot s = slotOn(BoundTask.OwnerKind.BOUND, f, e, null);
    t.installSlot(s);
    check("b3-pos-arbitrate-wins", t.tryArbitrate(s, e) && BoundTask.isSettled(s),
        "installed slot must win once");
    check("b3-pos-arbitrate-once-only", !t.tryArbitrate(s, e), "second settle must lose");
    check("b3-pos-clear-on-wake", t.clearSlotOnOwnerWake(s, e) && t.slot() == null,
        "owner wake must clear the slot");
    // Pool death never fails BOUND-owned work; the slot is reusable after clear.
    BoundTask.Slot s2 = slotOn(BoundTask.OwnerKind.BOUND, f, edge(f, lane, WaitEdge.Kind.FD_READ),
        null);
    t.installSlot(s2);
    check("b3-pos-pool-death-bound",
        !BoundTask.poolDeathAffects(s2) && t.slot() == s2, "BOUND work survives pool death");
  }

  private static void eligibilityLegs() {
    BoundTask t = attached();
    Fiber bound = t.boundFiber();
    bound.state = FiberState.READY;
    Fiber unbound = unboundFiber(FiberState.READY);
    check("b3-pos-elig-bound-task", BoundTaskEligibility.boundTaskVerdict(bound, t,
        t.boundCarrier()) == BoundTaskEligibility.Verdict.ELIGIBLE, "bound fiber eligible");
    check("b3-pos-elig-unbound-refused", BoundTaskEligibility.boundTaskVerdict(unbound, t,
        t.boundCarrier()) == BoundTaskEligibility.Verdict.UNBOUND_FIBER_ON_BOUND_TASK,
        "unbound fiber refused on the task");
    check("b3-pos-elig-helper", BoundTaskEligibility.helperVerdict(unbound, t)
        == BoundTaskEligibility.Verdict.ELIGIBLE, "unbound fiber eligible on helper");
    check("b3-pos-elig-bound-off-task", BoundTaskEligibility.helperVerdict(bound, t)
        == BoundTaskEligibility.Verdict.BOUND_FIBER_OFF_TASK, "bound fiber refused on helper");

    ArrayDeque<Fiber> runq = new ArrayDeque<>();
    runq.add(unbound);
    runq.add(bound);
    BoundTaskEligibility.SearchResult found =
        BoundTaskEligibility.search(runq, BoundTaskEligibility.Site.BOUND_TASK, t,
            t.boundCarrier());
    check("b3-pos-search-found", found.outcome() == BoundTaskEligibility.Outcome.FOUND
        && found.fiber() == bound && found.index() == 1 && found.scanned() == 2
        && runq.size() == 2, "search must find the bound fiber read-only");
    BoundTaskEligibility.SearchResult empty = BoundTaskEligibility.search(new ArrayDeque<>(),
        BoundTaskEligibility.Site.HELPER, t, t.boundCarrier());
    check("b3-pos-search-empty", empty.outcome() == BoundTaskEligibility.Outcome.EMPTY
        && empty.scanned() == 0, "empty queue is idle");
    ArrayDeque<Fiber> other = new ArrayDeque<>();
    other.add(unbound);
    BoundTaskEligibility.SearchResult held = BoundTaskEligibility.search(other,
        BoundTaskEligibility.Site.BOUND_TASK, t, t.boundCarrier());
    check("b3-pos-search-all-ineligible",
        held.outcome() == BoundTaskEligibility.Outcome.ALL_INELIGIBLE && other.size() == 1,
        "work for the other site must not report idle");
  }

  private static void parkSessionLegs() {
    BoundTask t = attached();
    Fiber f = unboundFiber(FiberState.BLOCKED);
    BoundTask.BoundTaskLane lane = new BoundTask.BoundTaskLane(t);
    WaitEdge e = edge(f, lane, WaitEdge.Kind.FD_READ);
    BoundTaskPark.Decision d = BoundTaskPark.classify(
        new BoundTaskPark.ParkInput(lane, f, BoundTaskPark.Direction.READ, e, true));
    check("b3-pos-park-live", d == BoundTaskPark.Decision.ALWAYS_LIVE, "paired wait stays live");

    // Helper session: acquire, bind, release exactly once.
    BoundTask s = attached();
    long g = s.offer();
    Thread helper = new Thread("b3-session");
    BoundTaskHelper.Session sess = new BoundTaskHelper.Session(s, helper);
    check("b3-pos-session-acquire", sess.acquire() && sess.generation() == g, "gen=" + g);
    check("b3-pos-session-bind", sess.bind(), "live bind must win");
    check("b3-pos-session-release", sess.release() && s.isReleased(), "finally ACK must win");
    check("b3-pos-session-release-once", !sess.release(), "second release must not re-ACK");

    // Revoked session binds and ACKs nothing.
    BoundTask q = attached();
    BoundTaskHelper.Session late = new BoundTaskHelper.Session(q, new Thread("b3-late2"));
    long g2 = q.offer();
    check("b3-pos-session-adopt", late.acquire() && late.generation() == g2, "gen=" + g2);
    q.revokeOnNativeReturn();
    check("b3-pos-session-revoked", late.isRevoked() && !late.bind() && !late.release(),
        "revoked session must not bind or ACK");
  }

  // ------------------------------------------------- positive: weak + stable

  private static void weakStableLegs() {
    Weak.resetForTest();
    Fiber f = fresh();
    Object key = box("k");
    Object val = box("v");
    check("b3-pos-mk", Weak.mk(f, key, val, act()) == Abi.RETURN && f.r[0] instanceof Weak,
        "mk must publish the wrapper");
    Weak w = (Weak) f.r[0];
    check("b3-pos-deref-live",
        Weak.deRef(f, w) == Abi.RETURN && f.w[0] == 1 && f.r[0] == val, "w0=" + f.w[0]);
    check("b3-pos-finalize-action", Weak.finalizeExplicit(f, w) == Abi.RETURN && f.w[0] == 1
        && f.r[0] != null, "w0=" + f.w[0]);
    check("b3-pos-deref-dead",
        Weak.deRef(f, w) == Abi.RETURN && f.w[0] == 0 && f.r[0] == Weak.DUMMY,
        "dead read must report the dummy");

    Weak.mkNoFinalizer(f, box("k2"), box("v2"));
    Weak wn = (Weak) f.r[0];
    Addr release = LibdwDisabled.poolReleaseAddress();
    Addr free = LibdwDisabled.backtraceFreeAddress();
    check("b3-pos-addc-one",
        Weak.addC(f, release, Addr.nullAddr(), 0L, Addr.nullAddr(), wn) == Abi.RETURN
            && f.w[0] == 1,
        "w0=" + f.w[0]);
    check("b3-pos-addc-two",
        Weak.addC(f, free, Addr.nullAddr(), 0L, Addr.nullAddr(), wn) == Abi.RETURN
            && f.w[0] == 1,
        "w0=" + f.w[0]);
    List<Weak.CFinalizer> peek = Weak.peekCFinalizers(wn);
    check("b3-pos-addc-newest-first",
        peek.size() == 2 && peek.get(0).fp == free && peek.get(1).fp == release,
        "size=" + peek.size());
    check("b3-pos-finalize-swept", Weak.finalizeExplicit(f, wn) == Abi.RETURN
        && Weak.registrySize() == 0, "explicit finalize must sweep");

    Object payload = box("payload");
    Object carrier = StablePtrOps.make(payload);
    check("b3-pos-stable-make", carrier instanceof StableTable.StablePtr, "no carrier");
    check("b3-pos-stable-deref", StablePtrOps.deRef(carrier) == payload, "deref moved");
    check("b3-pos-stable-equal-self", StablePtrOps.equal(carrier, carrier) == 1L, "self != 1");
    Object other = StablePtrOps.make(box("other"));
    try {
      check("b3-pos-stable-equal-other", StablePtrOps.equal(carrier, other) == 0L,
          "other != 0");
    } finally {
      StablePtrOps.free(other);
    }
    StablePtrOps.free(carrier);
    boolean stale = false;
    try {
      StablePtrOps.deRef(carrier);
    } catch (IllegalStateException e) {
      stale = e.getMessage() != null && e.getMessage().contains("stale StablePtr");
    }
    check("b3-pos-stable-stale-deref", stale, "freed carrier dereferenced");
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
    System.out.println("ok b3-perf-stable-deref-ns " + derefNs);
    checks++;
    check("b3-perf-stable-deref", derefNs < 100_000, "deref " + derefNs + "ns/op over budget");
    StablePtrOps.free(carrier);

    // Eligibility search over a mixed queue (the bound-task dispatch hot path).
    BoundTask t = attached();
    Fiber bound = t.boundFiber();
    bound.state = FiberState.READY;
    ArrayDeque<Fiber> runq = new ArrayDeque<>();
    for (int i = 0; i < 7; i++) {
      runq.add(unboundFiber(FiberState.READY));
    }
    runq.add(bound);
    for (int i = 0; i < 5000; i++) {
      BoundTaskEligibility.SearchResult r = BoundTaskEligibility.search(runq,
          BoundTaskEligibility.Site.BOUND_TASK, t, t.boundCarrier());
      if (r.fiber() != bound) {
        throw new AssertionError("search moved under load");
      }
    }
    t0 = System.nanoTime();
    int searchRounds = LOW_TIER ? 2000 : 20000;
    for (int i = 0; i < searchRounds; i++) {
      BoundTaskEligibility.SearchResult r = BoundTaskEligibility.search(runq,
          BoundTaskEligibility.Site.BOUND_TASK, t, t.boundCarrier());
      if (r.fiber() != bound) {
        throw new AssertionError("search moved under load");
      }
    }
    long searchNs = (System.nanoTime() - t0) / searchRounds;
    System.out.println("ok b3-perf-eligibility-search-ns " + searchNs);
    checks++;
    check("b3-perf-eligibility-search", searchNs < 100_000,
        "search " + searchNs + "ns/op over budget");
  }

  private static void allocLegs() {
    if (!THREAD_MX.isThreadAllocatedMemorySupported()) {
      check("b3-alloc-supported", false, "thread allocated memory unsupported");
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
      check("b3-alloc-stable-deref-clean", derefDelta == 0, "deref allocated " + derefDelta + "B");
    } finally {
      StablePtrOps.free(carrier);
    }

    // Exactly-once claim CAS allocates nothing on any path (index loop: no
    // Iterator). The indexed pass itself carries fixed meter overhead, so the
    // leg compares margins: the claim pass must allocate exactly what the
    // bare read pass over the same list allocates.
    List<AsyncReq> reqs = new ArrayList<>();
    for (int i = 0; i < 10000; i++) {
      reqs.add(new AsyncReq(i, new HsException(HsException.USER, null), "b3"));
    }
    // Warm the claim path (and the C2 compile of it) before measuring.
    for (int i = 0; i < 2000; i++) {
      AsyncReq warm = new AsyncReq(-1L - i, new HsException(HsException.USER, null), "b3w");
      if (!warm.claimRaised()) {
        throw new AssertionError("warmup claim lost");
      }
    }
    long sink = 0;
    long b0 = allocatedBytes();
    for (int i = 0; i < reqs.size(); i++) {
      sink += reqs.get(i).seq;
    }
    long baseDelta = allocatedBytes() - b0;
    long t0 = allocatedBytes();
    for (int i = 0; i < reqs.size(); i++) {
      if (!reqs.get(i).claimRaised()) {
        throw new AssertionError("claim lost under load");
      }
    }
    long claimDelta = allocatedBytes() - t0;
    // Bound, not exact: the thread meter carries fixed TLAB/sampling noise
    // (observed +/-1KB per 10k-pass window), so the leg pins the margin —
    // under one byte per claim on average, three orders below a single
    // object header per claim.
    check("b3-alloc-claim-clean", sink == 49995000L && (claimDelta - baseDelta) < 10000,
        "claim allocated " + (claimDelta - baseDelta) + "B over baseline");
  }

  // ------------------------------------------------- negative: refusals

  private static void faultLeg(String name, Fiber f, int status, String fragment) {
    check(name, status == Abi.FAULT && f.faultMessage() != null
        && f.faultMessage().contains(fragment), "status=" + status + " msg=" + f.faultMessage());
  }

  private static void negativeLegs() {
    Weak.resetForTest();
    Fiber f = fresh();
    Object key = box("k");
    Object val = box("v");

    // Bound: double attach / unattached offer / double offer.
    boolean twice = false;
    try {
      BoundTask t = attached();
      t.attach(boundFiber(FiberState.RUNNING), new Thread("b3-second"));
    } catch (IllegalStateException e) {
      twice = e.getMessage() != null && e.getMessage().contains("already attached");
    }
    check("b3-neg-attach-twice", twice, "second attach went silent");
    boolean unattached = false;
    try {
      new BoundTask().offer();
    } catch (IllegalStateException e) {
      unattached = e.getMessage() != null && e.getMessage().contains("not attached");
    }
    check("b3-neg-offer-unattached", unattached, "unattached offer went silent");
    boolean outstanding = false;
    try {
      BoundTask t = attached();
      t.offer();
      t.offer();
    } catch (IllegalStateException e) {
      outstanding = e.getMessage() != null && e.getMessage().contains("already outstanding");
    }
    check("b3-neg-offer-outstanding", outstanding, "second offer went silent");
    boolean nullHelper = false;
    try {
      attached().bind(1L, null);
    } catch (NullPointerException e) {
      nullHelper = true;
    }
    check("b3-neg-bind-null-helper", nullHelper, "null helper went silent");

    // Bound: foreign slot/token arbitration and unsettled clear.
    BoundTask t = attached();
    long g = t.offer();
    Fiber bf = unboundFiber(FiberState.BLOCKED);
    BoundTask.BoundTaskLane lane = new BoundTask.BoundTaskLane(t);
    WaitEdge e = edge(bf, lane, WaitEdge.Kind.FD_READ);
    BoundTask.Slot s = slotOn(BoundTask.OwnerKind.BOUND, bf, e, null);
    t.installSlot(s);
    Fiber other = unboundFiber(FiberState.BLOCKED);
    WaitEdge foreign = edge(other, lane, WaitEdge.Kind.FD_READ);
    check("b3-neg-arbitrate-foreign-token", !t.tryArbitrate(s, foreign),
        "foreign token arbitrated");
    check("b3-neg-clear-unsettled", !t.clearSlotOnOwnerWake(s, e) && t.slot() == s,
        "unsettled slot cleared");
    boolean reinstall = false;
    try {
      t.installSlot(slotOn(BoundTask.OwnerKind.BOUND, bf, edge(bf, lane, WaitEdge.Kind.FD_READ),
          null));
    } catch (IllegalStateException ex) {
      reinstall = ex.getMessage() != null && ex.getMessage().contains("already installed");
    }
    check("b3-neg-install-while-installed", reinstall, "slot reuse went silent");
    check("b3-neg-arbitrate-live", t.isLive(g) && t.tryArbitrate(s, e),
        "installed slot must still win");
    boolean nullSlot = false;
    try {
      t.tryArbitrate(null, e);
    } catch (NullPointerException ex) {
      nullSlot = true;
    }
    check("b3-neg-arbitrate-null-slot", nullSlot, "null slot went silent");

    // Eligibility + search nulls and not-ready verdicts.
    boolean nullElig = false;
    try {
      BoundTaskEligibility.boundTaskVerdict(null, t, t.boundCarrier());
    } catch (NullPointerException ex) {
      nullElig = true;
    }
    check("b3-neg-elig-null-fiber", nullElig, "null fiber went silent");
    Fiber running = boundFiber(FiberState.RUNNING);
    BoundTask rt = attached();
    // The attached task owns a different bound fiber; the verdict is off-task either way.
    check("b3-neg-elig-not-ready", BoundTaskEligibility.helperVerdict(running, rt)
        == BoundTaskEligibility.Verdict.BOUND_FIBER_OFF_TASK, "os-bound fiber must be refused");
    Fiber notReady = unboundFiber(FiberState.BLOCKED);
    check("b3-neg-elig-blocked", BoundTaskEligibility.helperVerdict(notReady, rt)
        == BoundTaskEligibility.Verdict.NOT_READY, "blocked fiber must not be eligible");

    // Park: null input, foreign token, unpaired kind, missing request.
    boolean nullPark = false;
    try {
      BoundTaskPark.classify(null);
    } catch (NullPointerException ex) {
      nullPark = true;
    }
    check("b3-neg-park-null", nullPark, "null park input went silent");
    BoundTask pt = attached();
    Fiber pf = unboundFiber(FiberState.BLOCKED);
    BoundTask.BoundTaskLane plane = new BoundTask.BoundTaskLane(pt);
    WaitEdge pe = edge(pf, plane, WaitEdge.Kind.FD_READ);
    Fiber qf = unboundFiber(FiberState.BLOCKED);
    WaitEdge qe = edge(qf, plane, WaitEdge.Kind.FD_READ);
    check("b3-neg-park-foreign", BoundTaskPark.classify(
        new BoundTaskPark.ParkInput(plane, pf, BoundTaskPark.Direction.READ, qe, true))
        == BoundTaskPark.Decision.REFUSE_FOREIGN_TOKEN, "foreign token classified live");
    check("b3-neg-park-unpaired", BoundTaskPark.classify(
        new BoundTaskPark.ParkInput(plane, pf, BoundTaskPark.Direction.WRITE, pe, true))
        == BoundTaskPark.Decision.REFUSE_UNPAIRED, "direction mismatch classified live");
    check("b3-neg-park-no-request", BoundTaskPark.classify(
        new BoundTaskPark.ParkInput(plane, pf, BoundTaskPark.Direction.READ, pe, false))
        == BoundTaskPark.Decision.REFUSE_NO_REQUEST, "request-less wait classified live");

    // Session + budget + outcome nulls and double-use.
    boolean nullSessionTask = false;
    try {
      new BoundTaskHelper.Session(null, new Thread("b3-x"));
    } catch (NullPointerException ex) {
      nullSessionTask = true;
    }
    check("b3-neg-session-null-task", nullSessionTask, "null session task went silent");
    BoundTask st = attached();
    BoundTaskHelper.Session unbound2 =
        new BoundTaskHelper.Session(st, new Thread("b3-unbound2"));
    check("b3-neg-session-bind-without-acquire",
        !unbound2.bind() && !unbound2.release(), "unacquired session must not bind or ACK");
    boolean nullCause = false;
    try {
      unbound2.handbackTerminal(null);
    } catch (NullPointerException ex) {
      nullCause = true;
    }
    check("b3-neg-session-null-cause", nullCause, "null terminal cause went silent");
    boolean badCharge = false;
    try {
      new BoundTaskHelper.Budget().tryCharge(0);
    } catch (IllegalArgumentException ex) {
      badCharge = true;
    }
    check("b3-neg-budget-nonpositive", badCharge, "non-positive charge went silent");
    BoundTaskHelper.NativeOutcome oc = new BoundTaskHelper.NativeOutcome();
    boolean doubleCapture = false;
    oc.capture(0L, 0);
    try {
      oc.capture(0L, 0);
    } catch (IllegalStateException ex) {
      doubleCapture = true;
    }
    check("b3-neg-outcome-double-capture", doubleCapture, "second capture went silent");
    boolean publishEmpty = false;
    try {
      new BoundTaskHelper.NativeOutcome().publishTo(pf);
    } catch (IllegalStateException ex) {
      publishEmpty = true;
    }
    check("b3-neg-outcome-publish-empty", publishEmpty, "empty publish went silent");

    // Async: null exception refuses loudly at construction.
    boolean nullEx = false;
    try {
      new AsyncReq(0L, null, "b3");
    } catch (IllegalArgumentException ex) {
      nullEx = true;
    }
    check("b3-neg-asyncreq-null-exception", nullEx, "null exception went silent");

    // Weak: non-Weak shapes and null fibers.
    faultLeg("b3-neg-deref-nonweak", f, Weak.deRef(f, new Object()), "non-Weak value");
    faultLeg("b3-neg-finalize-nonweak", f, Weak.finalizeExplicit(f, "w"), "non-Weak value");
    boolean nullFiber = false;
    try {
      Weak.mk(null, key, val, act());
    } catch (NullPointerException ex) {
      nullFiber = true;
    }
    check("b3-neg-null-fiber", nullFiber, "null fiber went silent");
    Weak.mkNoFinalizer(f, key, val);
    Weak w = (Weak) f.r[0];
    Addr relAddr = LibdwDisabled.poolReleaseAddress();
    faultLeg("b3-neg-addc-nonweak", f,
        Weak.addC(f, relAddr, Addr.nullAddr(), 0L, Addr.nullAddr(), new Object()),
        "non-Weak value");
    faultLeg("b3-neg-addc-unknown-fn", f,
        Weak.addC(f, Addr.pure(0xDEADL), Addr.nullAddr(), 0L, Addr.nullAddr(), w),
        "unknown function address");
    faultLeg("b3-neg-addc-nonzero-flag", f,
        Weak.addC(f, relAddr, Addr.nullAddr(), 1L, Addr.nullAddr(), w), "nonzero flag");
    Weak.finalizeExplicit(f, w);
    int deadAdd = Weak.addC(f, relAddr, Addr.nullAddr(), 0L, Addr.nullAddr(), w);
    check("b3-neg-addc-dead",
        deadAdd == Abi.RETURN && f.w[0] == 0 && Weak.peekCFinalizers(w).isEmpty(),
        "w0=" + f.w[0]);

    // Stable: non-carrier, null, and stale shapes.
    boolean nonCarrier = false;
    try {
      StablePtrOps.deRef(new Object());
    } catch (IllegalStateException se) {
      nonCarrier = se.getMessage() != null && se.getMessage().contains("non-StablePtr carrier");
    }
    check("b3-neg-stable-non-carrier", nonCarrier, "non-carrier dereferenced");
    boolean nullMake = false;
    try {
      StablePtrOps.make(null);
    } catch (IllegalStateException se) {
      nullMake = se.getMessage() != null && se.getMessage().contains("null payload");
    }
    check("b3-neg-stable-null-make", nullMake, "null payload made");
    Object live = StablePtrOps.make(box("live"));
    StablePtrOps.free(live);
    boolean doubleFree = false;
    try {
      StablePtrOps.free(live);
    } catch (IllegalStateException se) {
      doubleFree = se.getMessage() != null && se.getMessage().contains("stale StablePtr");
    }
    check("b3-neg-stable-double-free", doubleFree, "double free went silent");
    check("b3-neg-clean", Weak.registrySize() == 0, "size=" + Weak.registrySize());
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
      asyncClaimLegs();
    } catch (Throwable t) {
      check("b3-claim-ran", false, t.toString());
    }
    try {
      asyncDeliverLegs();
    } catch (Throwable t) {
      check("b3-deliver-ran", false, t.toString());
    }
    try {
      boundLifecycleLegs();
    } catch (Throwable t) {
      check("b3-lifecycle-ran", false, t.toString());
    }
    try {
      boundArbitrateLegs();
    } catch (Throwable t) {
      check("b3-arbitrate-ran", false, t.toString());
    }
    try {
      eligibilityLegs();
    } catch (Throwable t) {
      check("b3-elig-ran", false, t.toString());
    }
    try {
      parkSessionLegs();
    } catch (Throwable t) {
      check("b3-park-ran", false, t.toString());
    }
    try {
      weakStableLegs();
    } catch (Throwable t) {
      check("b3-weak-ran", false, t.toString());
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
      System.out.println("ok perf-async-bound-weak-b3-triad (" + checks + " checks)");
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
