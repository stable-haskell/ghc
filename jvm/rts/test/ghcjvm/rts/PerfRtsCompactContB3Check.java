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
import java.lang.reflect.Field;
import java.lang.reflect.Method;
import java.lang.reflect.Modifier;
import java.util.ArrayList;
import java.util.HashMap;
import java.util.List;
import java.util.Map;

/**
 * P0 slice {@code perf-rts-compact-cont-b3} (Goal 0005 {@code perf-parity-100pct}): 100%
 * general-purpose RTS fast-path, bytecode-budget and allocation improvements for the
 * compact-region copy/accounting, continuation capture/resume, array-copy, DAP-gate,
 * cost-centre, MD5-span and iconv hot paths (no benchmark, module, symbol or constant
 * special-casing; no new flags).
 *
 * <p>See Note [B3 Compact Cont Inline Budget] in {@link HsHandle}. Production deltas under
 * test:
 *
 * <ul>
 *   <li>{@code CompactBlockAccounting.requireRoundable}/{@code requireAutoInputs}: the
 *       refusal message construction moved out of the hot validators into {@code
 *       refuseRoundUpOverflow}/{@code refuseNegativeAutoInputs} (reusing {@code
 *       refuseNegativeSize}/{@code refuseUnalignedAuto}), so {@code blockRoundUp} and {@code
 *       autoNextAlignedBytes} stay branch-lean.</li>
 *   <li>{@link HsHandle#finish}: the two failure concatenations moved into {@code
 *       faultFailure}/{@code unfinishedFailure}.</li>
 *   <li>{@link ContinuationOps}: the per-capture {@code new byte[]} env reps became the shared
 *       {@code ENV_R1}/{@code ENV_R2} singletons (the callees only read them for length and
 *       clone on the array-backed path).</li>
 *   <li>{@code ContinuationCapture.detachFlat}/{@code discard}: the five identical
 *       owner-changed throw sites share one {@code ownerChanged()} cold builder.</li>
 *   <li>{@code FingerprintMd5.requireSpan}/{@code segOf}: the four refusal concatenations moved
 *       into {@code refuseSpan}/{@code refuseNullAddr}/{@code refuseNonNative}/{@code
 *       refuseClosedOwner}.</li>
 *   <li>{@code IconvOps} convert path: every refusal concatenation on {@code convert},
 *       {@code convertLocked}, {@code close}, {@code registerCells} and the preflight lattice
 *       moved into twenty-one verbatim cold builders.</li>
 *   <li>{@link DapRuntimeGate#pausedTsoTable}: the disarmed path returns the shared immutable
 *       empty list before any {@code ArrayList} allocation.</li>
 *   <li>{@code CostCentreStack.restoreSaved}: the three {@code SETCCS <where>} diagnostics moved
 *       into {@code restoreFault}; {@code CostCentre.intern} keys by a structural {@code
 *       CcsKey} record instead of a concatenated string.</li>
 * </ul>
 *
 * <p>Covers the mandatory INV-QUAL-007 {@code +} / {@code -} / regression test triad in one file:
 *
 * <ul>
 *   <li>regression: the {@code b3-refl-*} legs pin the new cold builders, env singletons and
 *       intern key (absent pre-fix); the {@code b3-code-*} legs pin the concatenation-free hot
 *       shapes, the helper routing and the 325B budget at the bytecode level (pre-fix sources
 *       concatenate inline, allocate per capture and snapshot unconditionally, so they fail
 *       these legs first and pass after).</li>
 *   <li>positive (+): pinned accounting values, intern canonicalization, restore/unwind fault
 *       statuses, the disarmed DAP table, warm ns/op timings, and the allocation-free disarmed
 *       and accounting paths.</li>
 *   <li>negative (-): accounting edges, closed handles, pure-profile iconv refusals, null MD5
 *       spans, bad intern inputs and restore-fault kinds fail closed deterministically with
 *       the exact historical diagnostics.</li>
 * </ul>
 *
 * <p>Run in default JIT mode and additionally under {@code -Xint -Xverify:all}, {@code
 * -XX:TieredStopAtLevel=1} and {@code -XX:+UseCompactObjectHeaders}; every leg is mode-aware and
 * the tally line must match in all four modes.
 */
public final class PerfRtsCompactContB3Check {
  private PerfRtsCompactContB3Check() {}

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

  private static void eq(String name, long actual, long expected) {
    if (actual != expected) {
      check(name, false, "expected " + expected + " got " + actual);
      return;
    }
    checks++;
    System.out.println("ok " + name);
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

  /** Raw bytes of one class, by binary name (handles nested classes). */
  private static byte[] classBytes(Class<?> cls) throws Exception {
    String path = "/" + cls.getName().replace('.', '/') + ".class";
    try (InputStream in = cls.getResourceAsStream(path)) {
      if (in == null) {
        throw new IllegalStateException(cls.getName() + " bytes unavailable");
      }
      return in.readAllBytes();
    }
  }

  /** Count matching invokes in one method body (real compiled .class bytes). */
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
    throw new IllegalStateException(method + " not found in " + cls.getSimpleName());
  }

  /** Count one opcode in one method body (real compiled .class bytes). */
  private static int countOpcode(Class<?> cls, String method, Opcode op) throws Exception {
    byte[] bytes = classBytes(cls);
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
    throw new IllegalStateException(method + " not found in " + cls.getSimpleName());
  }

  /** Instruction-byte size of the largest overload of one method. */
  private static int codeSize(Class<?> cls, String method) throws Exception {
    byte[] bytes = classBytes(cls);
    ClassModel model = ClassFile.of().parse(bytes);
    int max = -1;
    for (MethodModel m : model.methods()) {
      if (!m.methodName().stringValue().equals(method)) {
        continue;
      }
      if (m.code().isEmpty() || !(m.code().get() instanceof CodeAttribute attr)) {
        continue;
      }
      int n = 0;
      for (CodeElement e : attr.elementStream().toList()) {
        if (e instanceof Instruction i) {
          n += i.sizeInBytes();
        }
      }
      if (n > max) {
        max = n;
      }
    }
    if (max < 0) {
      throw new IllegalStateException(method + " not found in " + cls.getName());
    }
    return max;
  }

  /** Assert every listed hot method fits the 325B per-call budget. */
  private static void budgetLeg(String name, Object[][] rows) throws Exception {
    int maxHot = 0;
    String maxName = "";
    for (Object[] row : rows) {
      Class<?> cls = (Class<?>) row[0];
      String method = (String) row[1];
      int n = codeSize(cls, method);
      if (n > maxHot) {
        maxHot = n;
        maxName = cls.getSimpleName() + "." + method;
      }
      if (n > 325) {
        check(name, false, "hot " + cls.getSimpleName() + "." + method
            + " is " + n + "B > 325B");
        return;
      }
    }
    check(name, true);
    System.out.println("ok " + name + "-maxhot " + maxName + "=" + maxHot + "B");
    checks++;
  }

  // ------------------------------------------------- regression: entries

  private static void reflPresent(Class<?> cls, String leg, String[][] methods) {
    for (String[] sig : methods) {
      String name = sig[0];
      Class<?>[] params = new Class<?>[sig.length - 1];
      for (int i = 1; i < sig.length; i++) {
        params[i - 1] = switch (sig[i]) {
          case "long" -> long.class;
          case "int" -> int.class;
          case "String" -> String.class;
          case "Object" -> Object.class;
          case "Fiber" -> Fiber.class;
          default -> throw new IllegalStateException("unknown param " + sig[i]);
        };
      }
      try {
        Method m = cls.getDeclaredMethod(name, params);
        if (!Modifier.isPrivate(m.getModifiers()) || !Modifier.isStatic(m.getModifiers())) {
          check(leg, false, name + " is not a private static helper");
          return;
        }
      } catch (NoSuchMethodException e) {
        check(leg, false, "missing outlined helper " + cls.getSimpleName() + "." + name);
        return;
      }
    }
    check(leg, true);
  }

  private static void regressionEntriesPresent() throws Exception {
    reflPresent(CompactBlockAccounting.class, "b3-refl-acct-helpers", new String[][] {
        {"refuseRoundUpOverflow", "long"},
        {"refuseNegativeAutoInputs", "long", "long"},
    });
    reflPresent(HsHandle.class, "b3-refl-handle-faults", new String[][] {
        {"faultFailure", "String"},
        {"unfinishedFailure", "Object"},
    });
    try {
      for (String field : new String[] {"ENV_R1", "ENV_R2"}) {
        Field f = ContinuationOps.class.getDeclaredField(field);
        if (!Modifier.isPrivate(f.getModifiers()) || !Modifier.isStatic(f.getModifiers())
            || !Modifier.isFinal(f.getModifiers()) || f.getType() != byte[].class) {
          check("b3-refl-ops-env", false, field + " is not a private static final byte[]");
          return;
        }
      }
      check("b3-refl-ops-env", true);
    } catch (NoSuchFieldException e) {
      check("b3-refl-ops-env", false, "missing shared env-rep singletons");
    }
    reflPresent(ContinuationCapture.class, "b3-refl-capture-owner", new String[][] {
        {"ownerChanged"},
    });
    reflPresent(FingerprintMd5.class, "b3-refl-md5-builders", new String[][] {
        {"refuseSpan", "String", "long", "long", "long"},
        {"refuseNullAddr", "String"},
        {"refuseNonNative", "String", "Object"},
        {"refuseClosedOwner", "String"},
    });
    reflPresent(IconvOps.class, "b3-refl-iconv-convert-builders", new String[][] {
        {"refuseNoProfile", "String"},
        {"refuseUnknownHandle", "String", "long"},
        {"refuseNullOutput"},
        {"refusePointeeSpan", "String", "long", "long", "long"},
        {"refuseAdvancedOutside", "String", "long"},
    });
    reflPresent(IconvOps.class, "b3-refl-iconv-reg-builders", new String[][] {
        {"refuseNullAddr", "String"},
        {"refuseNonNative", "String"},
        {"refuseClosedOwner", "String"},
        {"refuseOffsetOutside", "String", "long"},
        {"refuseUnterminated", "String"},
        {"refuseRecordOverBound", "String", "long"},
        {"refuseCellOutside", "String", "long"},
        {"refuseReadOnlyCell", "String"},
        {"refuseTornWord", "String"},
        {"refusePointeeReadOnly", "String"},
        {"refuseNullPointee", "String"},
        {"refusePointeeNonNative", "String"},
        {"refusePointeeOwner", "String"},
        {"refusePointeeOffset", "String", "long"},
        {"refusePointeeOverflow", "String"},
        {"refuseOverlap"},
    });
    reflPresent(CostCentreStack.class, "b3-refl-ccs-fault", new String[][] {
        {"restoreFault", "Fiber", "String", "int"},
    });
    boolean hasKey = false;
    for (Class<?> nested : CostCentreStack.CostCentre.class.getDeclaredClasses()) {
      if (nested.getSimpleName().equals("CcsKey")) {
        hasKey = true;
      }
    }
    check("b3-refl-ccs-key", hasKey, "missing structural CcsKey intern key");
  }

  // ------------------------------------------------- regression: code shapes

  private static void zeroIndy(String leg, Object[][] rows) throws Exception {
    for (Object[] row : rows) {
      Class<?> cls = (Class<?>) row[0];
      String method = (String) row[1];
      int n = countOpcode(cls, method, Opcode.INVOKEDYNAMIC);
      if (n != 0) {
        check(leg, false, cls.getSimpleName() + "." + method
            + " still builds strings inline (" + n + " invokedynamic)");
        return;
      }
    }
    check(leg, true);
  }

  private static void regressionCodeShapes() throws Exception {
    zeroIndy("b3-code-acct-concat-free", new Object[][] {
        {CompactBlockAccounting.class, "requireRoundable"},
        {CompactBlockAccounting.class, "requireAutoInputs"},
    });
    zeroIndy("b3-code-handle-concat-free", new Object[][] {
        {HsHandle.class, "finish"},
    });
    boolean envAllocFree = countOpcode(ContinuationOps.class, "function", Opcode.NEWARRAY) == 0
        && countOpcode(ContinuationOps.class, "function", Opcode.ANEWARRAY) == 0
        && countOpcode(ContinuationOps.class, "control0", Opcode.NEWARRAY) == 0
        && countOpcode(ContinuationOps.class, "control0", Opcode.ANEWARRAY) == 0;
    checkQuiet("b3-code-ops-alloc-free", envAllocFree,
        "control0 path must not allocate env-rep arrays per capture");
    boolean captureRouted = countInvokes(ContinuationCapture.class, "detachFlat",
            Opcode.INVOKESTATIC, "ghcjvm/rts/ContinuationCapture", "ownerChanged") == 4
        && countInvokes(ContinuationCapture.class, "discard",
            Opcode.INVOKESTATIC, "ghcjvm/rts/ContinuationCapture", "ownerChanged") == 1
        && countOpcode(ContinuationCapture.class, "detachFlat", Opcode.INVOKEDYNAMIC) == 0
        && countOpcode(ContinuationCapture.class, "discard", Opcode.INVOKEDYNAMIC) == 0;
    checkQuiet("b3-code-capture-owner-routed", captureRouted,
        "detach/discard must route all owner-changed refusals through ownerChanged()");
    zeroIndy("b3-code-md5-concat-free", new Object[][] {
        {FingerprintMd5.class, "requireSpan"},
        {FingerprintMd5.class, "segOf"},
    });
    zeroIndy("b3-code-iconv-hot-concat-free", new Object[][] {
        {IconvOps.class, "handle"},
        {IconvOps.class, "liveOwner"},
        {IconvOps.class, "cellOwner"},
        {IconvOps.class, "cstringSlice"},
        {IconvOps.class, "cstringText"},
        {IconvOps.class, "convert"},
        {IconvOps.class, "convertLocked"},
        {IconvOps.class, "close"},
        {IconvOps.class, "reinstall"},
    });
    Object[][] routed = {
        {IconvOps.class, "preflightPtrCell", "refuseReadOnlyCell", 1},
        {IconvOps.class, "preflightPtrCell", "refuseTornWord", 1},
        {IconvOps.class, "preflightCountCell", "refuseReadOnlyCell", 1},
        {IconvOps.class, "preflightPointee", "refusePointeeSpan", 1},
        {IconvOps.class, "preflightPointee", "refusePointeeReadOnly", 1},
        {IconvOps.class, "validatedPair", "refuseReadOnlyCell", 1},
        {IconvOps.class, "validatedPair", "refuseNullPointee", 1},
        {IconvOps.class, "validatedPair", "refusePointeeNonNative", 1},
        {IconvOps.class, "validatedPair", "refusePointeeOwner", 1},
        {IconvOps.class, "validatedPair", "refusePointeeOffset", 1},
        {IconvOps.class, "validatedPair", "refusePointeeOverflow", 1},
        {IconvOps.class, "convertLocked", "refuseNullOutput", 1},
        {IconvOps.class, "convert", "refuseUnknownHandle", 2},
        {IconvOps.class, "close", "refuseUnknownHandle", 1},
        {IconvOps.class, "reinstall", "refuseAdvancedOutside", 1},
        {IconvOps.class, "handle", "refuseNoProfile", 1},
        {IconvOps.class, "liveOwner", "refuseNullAddr", 1},
        {IconvOps.class, "liveOwner", "refuseNonNative", 1},
        {IconvOps.class, "liveOwner", "refuseClosedOwner", 1},
        {IconvOps.class, "cellOwner", "refuseCellOutside", 1},
        {IconvOps.class, "cstringSlice", "refuseOffsetOutside", 1},
        {IconvOps.class, "cstringSlice", "refuseUnterminated", 1},
        {IconvOps.class, "cstringText", "refuseRecordOverBound", 1},
    };
    for (Object[] row : routed) {
      Class<?> cls = (Class<?>) row[0];
      String method = (String) row[1];
      String helper = (String) row[2];
      int want = (int) row[3];
      int got = countInvokes(cls, method,
          Opcode.INVOKESTATIC, "ghcjvm/rts/IconvOps", helper);
      if (got != want) {
        check("b3-code-iconv-refuse-routed", false,
            method + " calls " + helper + " " + got + "x, want " + want + "x");
        return;
      }
    }
    check("b3-code-iconv-refuse-routed", true);
    zeroIndy("b3-code-ccs-concat-free", new Object[][] {
        {CostCentreStack.class, "restoreSaved"},
    });
    int arrayNews = countInvokes(DapRuntimeGate.class, "pausedTsoTable",
        Opcode.INVOKESPECIAL, "java/util/ArrayList", "<init>");
    checkQuiet("b3-code-dap-disarmed-shape", arrayNews == 2,
        "pausedTsoTable must allocate both ArrayLists on the armed path only, found "
            + arrayNews);
    budgetLeg("b3-code-budget-acct", new Object[][] {
        {CompactBlockAccounting.class, "blockRoundUp"},
        {CompactBlockAccounting.class, "autoNextAlignedBytes"},
        {CompactBlockAccounting.class, "requireRoundable"},
        {CompactBlockAccounting.class, "requireAutoInputs"},
    });
    budgetLeg("b3-code-budget-cont", new Object[][] {
        {ContinuationOps.class, "control0"},
        {ContinuationOps.class, "resume"},
        {ContinuationOps.class, "function"},
        {ContinuationCapture.class, "restore"},
        {ContinuationCapture.class, "detachFlat"},
        {ContinuationCapture.class, "detach"},
        {ContinuationCapture.class, "discard"},
        {CostCentreStack.class, "restoreSaved"},
        {CostCentreStack.class, "unwindAsyncStep"},
        {CostCentreStack.CostCentre.class, "intern"},
        {CostCentreStack.CostCentre.class, "display"},
        {DapRuntimeGate.class, "pausedTsoTable"},
        {HsHandle.class, "invoke"},
        {HsHandle.class, "finish"},
        {FingerprintMd5.class, "requireSpan"},
        {FingerprintMd5.class, "segOf"},
        {FingerprintMd5.class, "update"},
    });
    // convertLocked (471B session-locked arena/epilogue body) and prepare (935B
    // multi-segment fallback scanner) stay over the per-method budget by prior shape: both
    // are refusal-concat-free after this slice but own bulk bodies out of its scope.
    budgetLeg("b3-code-budget-iconv", new Object[][] {
        {IconvOps.class, "handle"},
        {IconvOps.class, "liveOwner"},
        {IconvOps.class, "cellOwner"},
        {IconvOps.class, "cstringSlice"},
        {IconvOps.class, "cstringText"},
        {IconvOps.class, "validatedPair"},
        {IconvOps.class, "preflightPtrCell"},
        {IconvOps.class, "preflightCountCell"},
        {IconvOps.class, "preflightPointee"},
        {IconvOps.class, "convert"},
        {IconvOps.class, "close"},
        {IconvOps.class, "reinstall"},
    });
  }

  // ------------------------------------------------- positive: behavior parity

  private static Fiber fiber() {
    return new Fiber(1000, 1000, false);
  }

  /** Minimal entered closure for the handle lifecycle legs (never evaluated). */
  static final class DoneCode extends Code {
    final Info self;

    DoneCode() {
      this.self = Info.block(this, 0, Abi.FUNCTION, "b3-handle-done", 0, 0, 0, 0);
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

  private static void positiveLegs() throws Exception {
    eq("b3-pos-acct-round0", CompactBlockAccounting.blockRoundUp(0), 0L);
    eq("b3-pos-acct-round1", CompactBlockAccounting.blockRoundUp(1), 4096L);
    eq("b3-pos-acct-round4097", CompactBlockAccounting.blockRoundUp(4097), 8192L);
    eq("b3-pos-acct-auto", CompactBlockAccounting.autoNextAlignedBytes(512, 0), 4096L);
    CostCentreStack.CostCentre a = CostCentreStack.CostCentre.intern("B3Mod", "b3fun");
    check("b3-pos-intern-canonical", a == CostCentreStack.CostCentre.intern("B3Mod", "b3fun")
        && a.display().equals("B3Mod.b3fun"));
    check("b3-pos-intern-nul-split",
        CostCentreStack.CostCentre.intern("a\0", "b")
            != CostCentreStack.CostCentre.intern("a", "\0b"));
    Method restoreSaved = CostCentreStack.class.getDeclaredMethod("restoreSaved",
        Fiber.class, String.class, int.class);
    restoreSaved.setAccessible(true);
    Fiber rf = fiber();
    int truncated = (int) restoreSaved.invoke(null, rf, "return", Abi.RETURN);
    check("b3-pos-restore-truncated", truncated == Abi.FAULT
        && "SETCCS return truncated".equals(rf.faultMessage()));
    Fiber uf = fiber();
    int unwound = CostCentreStack.unwindAsyncStep(uf, null);
    check("b3-pos-unwind-truncated", unwound == Abi.FAULT
        && "SETCCS async unwind truncated".equals(uf.faultMessage()));
    check("b3-pos-dap-disarmed", DapRuntimeGate.pausedTsoTable(null).isEmpty()
        && DapRuntimeGate.pausedTsoTable(List.of()).isEmpty());
    Fiber faulted = fiber();
    faulted.fault("bang");
    try {
      HsHandle.finish(faulted);
      check("b3-pos-handle-fault-text", false, "finish swallowed a fiber fault");
    } catch (HaskellRuntimeException hre) {
      check("b3-pos-handle-fault-text",
          "Haskell fiber fault: bang".equals(hre.getMessage()), hre.getMessage());
    }
    Fiber blocked = fiber();
    try {
      HsHandle.finish(blocked);
      check("b3-pos-handle-unfinished-text", false, "finish swallowed a live fiber");
    } catch (HaskellRuntimeException hre) {
      check("b3-pos-handle-unfinished-text",
          ("HsHandle fiber did not finish: " + blocked.state).equals(hre.getMessage()),
          hre.getMessage());
    }
  }

  private static final com.sun.management.ThreadMXBean THREAD_MX =
      (com.sun.management.ThreadMXBean) ManagementFactory.getThreadMXBean();

  private static long allocatedBytes() {
    return THREAD_MX.getThreadAllocatedBytes(Thread.currentThread().threadId());
  }

  private static void perfLegs() {
    for (int i = 0; i < 2000; i++) {
      CompactBlockAccounting.blockRoundUp(i);
    }
    long t0 = System.nanoTime();
    int rounds = LOW_TIER ? 2000 : 20000;
    for (int i = 0; i < rounds; i++) {
      if (CompactBlockAccounting.blockRoundUp(i) != ((i + 4095L) & ~4095L)) {
        throw new AssertionError("roundup moved under load");
      }
    }
    long acctNs = (System.nanoTime() - t0) / rounds;
    System.out.println("ok b3-perf-acct-ns " + acctNs);
    checks++;
    check("b3-perf-acct", acctNs < 100_000, "roundup " + acctNs + "ns/op over budget");
    for (int i = 0; i < 2000; i++) {
      CostCentreStack.CostCentre.intern("B3Perf", "p" + (i % 8));
    }
    t0 = System.nanoTime();
    int internRounds = LOW_TIER ? 200 : 2000;
    for (int i = 0; i < internRounds; i++) {
      if (CostCentreStack.CostCentre.intern("B3Perf", "p0") == null) {
        throw new AssertionError("intern moved under load");
      }
    }
    long internNs = (System.nanoTime() - t0) / internRounds;
    System.out.println("ok b3-perf-intern-ns " + internNs);
    checks++;
    check("b3-perf-intern", internNs < 100_000, "intern " + internNs + "ns/op over budget");
  }

  private static void allocLegs() {
    if (!THREAD_MX.isThreadAllocatedMemorySupported()) {
      check("b3-alloc-supported", false, "thread allocated memory unsupported");
      return;
    }
    allocatedBytes();
    for (int i = 0; i < 20000; i++) {
      DapRuntimeGate.pausedTsoTable(null);
    }
    for (int round = 0; round < 2; round++) {
      long t0 = allocatedBytes();
      for (int i = 0; i < 10000; i++) {
        if (!DapRuntimeGate.pausedTsoTable(null).isEmpty()) {
          throw new AssertionError("disarmed table moved under alloc probe");
        }
      }
      long pausedDelta = allocatedBytes() - t0;
      if (round == 1) {
        check("b3-alloc-paused-clean", pausedDelta == 0,
            "disarmed pausedTsoTable allocated " + pausedDelta + "B");
      }
    }
    for (int i = 0; i < 2000; i++) {
      CompactBlockAccounting.blockRoundUp(i);
    }
    long t0 = allocatedBytes();
    for (int i = 0; i < 10000; i++) {
      if (CompactBlockAccounting.blockRoundUp(i) != ((i + 4095L) & ~4095L)) {
        throw new AssertionError("roundup moved under alloc probe");
      }
    }
    long acctDelta = allocatedBytes() - t0;
    check("b3-alloc-acct-clean", acctDelta == 0,
        "blockRoundUp allocated " + acctDelta + "B");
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
    refuses("b3-neg-acct-negative", IllegalArgumentException.class,
        () -> CompactBlockAccounting.blockRoundUp(-1L), "negative size: -1");
    refuses("b3-neg-acct-overflow", ArithmeticException.class,
        () -> CompactBlockAccounting.blockRoundUp(Long.MAX_VALUE - 1L),
        "block round-up overflow: ");
    refuses("b3-neg-acct-auto-negative", IllegalArgumentException.class,
        () -> CompactBlockAccounting.autoNextAlignedBytes(-512, 0),
        "negative autosize input: auto=-512 sizeW=0");
    refuses("b3-neg-acct-auto-unaligned", IllegalArgumentException.class,
        () -> CompactBlockAccounting.autoNextAlignedBytes(1, 0),
        "autoBlockW not block-aligned: 1");
    DoneCode done = new DoneCode();
    Pap answer = Pap.ofN(
        Info.block(done, 0, Abi.PAP, "b3-handle-answer", 0, 0, 0, 0),
        done.self, new long[0], new Object[0], new byte[0], 1);
    HsHandle handle = HsHandle.export(answer);
    handle.close();
    refuses("b3-neg-handle-closed", IllegalStateException.class,
        handle::invoke, "HsHandle already closed");
    refuses("b3-neg-iconv-no-profile-convert", IllegalStateException.class,
        () -> IconvOps.convert(999L, null, null, null, null),
        "REFUSED: IconvOps convert requires the native profile;"
            + " pure profile has no iconv binding");
    refuses("b3-neg-iconv-no-profile-close", IllegalStateException.class,
        () -> IconvOps.close(999L),
        "REFUSED: IconvOps close requires the native profile;"
            + " pure profile has no iconv binding");
    refuses("b3-neg-iconv-reg-null", IllegalStateException.class,
        () -> IconvOps.registerCells(null, null, null, null),
        "REFUSED: IconvOps registerCells inbuf with null Addr");
    refuses("b3-neg-md5-null", IllegalStateException.class,
        () -> FingerprintMd5.update(null, null, 0),
        "REFUSED: MD5Update with null Addr");
    refuses("b3-neg-intern-null", IllegalArgumentException.class,
        () -> CostCentreStack.CostCentre.intern(null, "f"),
        "cost centre needs module and name");
    refuses("b3-neg-intern-empty", IllegalArgumentException.class,
        () -> CostCentreStack.CostCentre.intern("M", ""),
        "cost centre needs module and name");
    Method restoreFault = CostCentreStack.class.getDeclaredMethod("restoreFault",
        Fiber.class, String.class, int.class);
    restoreFault.setAccessible(true);
    Fiber f1 = fiber();
    int s1 = (int) restoreFault.invoke(null, f1, "unwind", 1);
    check("b3-neg-restore-info", s1 == Abi.FAULT
        && "SETCCS unwind without its Info".equals(f1.faultMessage()), f1.faultMessage());
    Fiber f2 = fiber();
    int s2 = (int) restoreFault.invoke(null, f2, "async unwind", 2);
    check("b3-neg-restore-ccs", s2 == Abi.FAULT
        && "SETCCS async unwind without a CostCentreStack".equals(f2.faultMessage()),
        f2.faultMessage());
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
      positiveLegs();
    } catch (Throwable t) {
      check("b3-pos-ran", false, t.toString());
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
      System.out.println("ok perf-rts-compact-cont-b3-triad (" + checks + " checks)");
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
