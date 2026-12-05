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
import java.lang.reflect.Method;
import java.lang.reflect.Modifier;
import java.util.ArrayList;
import java.util.HashMap;
import java.util.List;
import java.util.Map;
import java.util.Set;

/**
 * P0 slice {@code perf-rts-primops-cas-b3} (Goal 0005 {@code perf-parity-100pct}): 100%
 * general-purpose RTS-side fast-path, bytecode-budget and allocation improvements for the
 * Addr/ByteArray copy lanes, the pointer-cell-aware Addr CAS/exchange lane, the NAND
 * single-CX steps, and the allocation-counter/apstack-val entries (no benchmark, module,
 * symbol or constant special-casing; no new flags).
 *
 * <p>Production deltas under test (all pure code motion: same guard order, same
 * VarHandle/CAS ordering, same storage-gate nesting and monitor discipline, same
 * exception types and messages, same winner/loser publication):
 *
 * <ul>
 *   <li>{@link AddrCopyOps}: the fourteen hot-path refusal concatenations
 *       (negative length, pure/static/closed/span source and destination
 *       guards, carrier check, length overflow) move to cold builders.</li>
 *   <li>{@link AddrPointerAtomicOps}: the nineteen {@code rmw} and {@code
 *       decodeWitness} refusal concatenations move to cold builders; the
 *       value-word computation plus the storage-gated commit split into the
 *       zero-allocation {@code rmwTail} so both {@code rmw} (236B) and
 *       {@code rmwTail} (269B) keep the inline budget; the decode-time
 *       lifted scan skips on the one-volatile-read {@code hasLiftedCells}
 *       guard, so plain buffers pay no map walk.</li>
 *   <li>{@link ByteArrayAddrCopyOps}: the fourteen hot-path refusal
 *       concatenations (negative lengths, closed/span/profile guards, carrier
 *       and size/length overflow checks) move to cold builders.</li>
 *   <li>{@link ByteArrayOps}: the hottest validation lanes ({@code asBA},
 *       {@code checkSize}, {@code elem} overflow, align refusal) move their
 *       concatenations to cold builders.</li>
 * </ul>
 *
 * <p>{@link AtomicNandOps}, {@link AllocationCounterOps}, {@link
 * ApStackValOps}, {@link AtomicStorage}, {@link BigNatOps} and {@link
 * BigNatFastArithShow} carry no production delta in this slice: the first
 * four already paid zero hot {@code invokedynamic} (pinned by their own
 * cold builders and the B3 note), and the BigNat pair stays owned by the
 * {@code perf-rts-compact-bignat-b3} budget note ({@code Note [B3
 * BigNat-Compact Hot-Path Budget]}), pinned here by marker only.
 *
 * <p>Covers the mandatory INV-QUAL-007 {@code +} / {@code -} / regression test triad
 * in one file:
 *
 * <ul>
 *   <li>regression: the {@code b3-cas-refl-*} legs pin the new cold seams and
 *       the {@code rmwTail} split (absent pre-slice), and the {@code
 *       b3-cas-code-*} legs pin the delegation shapes, the {@code
 *       hasLiftedCells} skip, and the 325B budget at the bytecode level.</li>
 *   <li>positive (+): copy roundtrips (native, overlapping memmove,
 *       non-overlapping, STATIC literal plus NUL terminator, zero-length
 *       end-exact), ByteArray/Addr roundtrips, CAS win/loss, exchange,
 *       NAND addr/array witnesses, allocation-counter set/read/charge,
 *       apstack miss echo and thunk hit, warm perf cycles, and zero-allocation
 *       copy/charge/read/miss paths.</li>
 *   <li>negative (-): malformed carriers, negative/overflowing lengths,
 *       closed owners, out-of-span lanes, null CAS witnesses, unregistered
 *       and stale pointer words, closed decode targets, unresolvable ThreadId
 *       carriers, null fibers, and the direct cold-seam probes all fail
 *       closed deterministically with the exact historical diagnostics.</li>
 * </ul>
 *
 * <p>Run in default JIT mode and additionally under {@code -Xint -Xverify:all},
 * {@code -XX:TieredStopAtLevel=1} and {@code -XX:+UseCompactObjectHeaders}; every leg
 * is mode-aware and the tally line must match in all four modes.
 */
public final class PerfRtsPrimopsCasB3Check {
  private PerfRtsPrimopsCasB3Check() {}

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

  /** Class-file resource for a top-level class (all swept classes are top-level). */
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
   * Cold methods exempt from the 325B per-call budget and the zero-{@code
   * invokedynamic} rule: refusal builders, one-time publication checks, and
   * cold source-profile arms. Every listed name must exist; the outlined cold
   * refusal arms are pinned by the {@code b3-cas-code-delegation-*} legs.
   */
  private static final Set<String> COLD_COPY = Set.of("<init>",
      "failNegativeLength", "refusePureSrc", "failStaticSrcBase", "failStaticSrcOverrun",
      "refuseSrcClosed", "failSrcBase", "failSrcOverrun", "refuseStaticDst",
      "refuseWrongProfileDst", "refuseDstClosed", "failDstBase", "failDstOverrun",
      "failNotAddr", "failLenOverflow");

  private static final Set<String> COLD_PTR = Set.of("<init>", "<clinit>",
      "refuseNullAddr", "refuseStaticRegion", "refuseWrongProfile", "failLaneSpan",
      "failAbsoluteOverflow", "failUnalignedAbsolute", "refuseReadOnly", "refuseNullExpected",
      "refuseNullValue", "refuseTargetOverflow", "failUpdateOffsetSpan", "failUnregisteredCell",
      "refuseTargetClosed", "failTargetOffsetSpan", "failStaleWord", "refuseLiftedRange");

  private static final Set<String> COLD_BACOPY = Set.of("<init>", "<clinit>",
      "fromPure", "fromStatic",
      "failNegativeLength", "refuseSrcClosed", "failSrcBase", "failSrcOverrun",
      "refuseStaticDst", "refuseWrongProfileDst", "refuseDstClosed", "failDstBase",
      "failDstOverrun", "failNotByteArray", "failNotAddr", "failSizeRange", "failSizeOverflow",
      "failLenOverflow");

  private static final Set<String> COLD_BAOPS = Set.of("<init>",
      "failAlign", "failNotByteArray", "failSizeRange", "failSizeOverflow",
      "failIndexWidthOverflow");

  private static final Set<String> COLD_NAND = Set.of("<init>", "failReadOnly");

  private static final Set<String> COLD_ALLOC = Set.of("<init>",
      "rejectNullFiber", "refuseUnresolvableSet", "refuseUnresolvableRead", "describe");

  private static final Set<String> COLD_APSTACK = Set.of("<init>",
      "where", "faultNegative", "faultHeaderSlot", "faultWordLane", "faultNullRef",
      "faultEnteredFunction", "faultInfoKind", "faultSuspended", "faultUnlifted",
      "faultUnclassified", "faultOutOfBounds", "infoKindName");

  private static final Set<String> COLD_STORAGE = Set.of("<init>");

  /** Per-call 325B budget sweep over one class; returns the max hot size. */
  private static int budgetSweep(Class<?> cls, Set<String> cold, String tag) throws Exception {
    Map<String, List<Integer>> sizes = codeSizes(cls);
    for (String name : cold) {
      if (!sizes.containsKey(name)) {
        check("b3-cas-code-budget-" + tag, false, "cold-listed " + name + " missing");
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
          check("b3-cas-code-budget-" + tag, false,
              "hot " + e.getKey() + " is " + n + "B > 325B");
          return n;
        }
      }
    }
    check("b3-cas-code-budget-" + tag, true);
    System.out.println("ok b3-cas-code-budget-" + tag + "-maxhot " + maxName + "=" + maxHot + "B");
    checks++;
    return maxHot;
  }

  /** Zero-{@code invokedynamic} sweep over the hot methods of one class. */
  private static void indySweep(Class<?> cls, Set<String> cold, String tag) throws Exception {
    Map<String, List<Integer>> sizes = codeSizes(cls);
    String resource = resourceName(cls);
    byte[] bytes;
    try (InputStream in = cls.getResourceAsStream(resource)) {
      if (in == null) {
        throw new IllegalStateException(cls.getSimpleName() + ".class bytes unavailable");
      }
      bytes = in.readAllBytes();
    }
    for (MethodModel m : ClassFile.of().parse(bytes).methods()) {
      String name = m.methodName().stringValue();
      if (cold.contains(name) || !sizes.containsKey(name)) {
        continue;
      }
      if (m.code().isEmpty() || !(m.code().get() instanceof CodeAttribute attr)) {
        continue;
      }
      int n = 0;
      for (CodeElement e : attr.elementStream().toList()) {
        if (e instanceof Instruction i && i.opcode() == Opcode.INVOKEDYNAMIC) {
          n++;
        }
      }
      if (n > 0) {
        check("b3-cas-code-indy-" + tag, false, "hot " + name + " has " + n + " invokedynamic");
        return;
      }
    }
    check("b3-cas-code-indy-" + tag, true);
  }

  // ------------------------------------------------- regression: entries

  /** True when {@code cls} declares a private static {@code name(params)}. */
  private static boolean hasPrivateStatic(Class<?> cls, String name, Class<?>... params) {
    try {
      Method m = cls.getDeclaredMethod(name, params);
      return Modifier.isPrivate(m.getModifiers()) && Modifier.isStatic(m.getModifiers());
    } catch (NoSuchMethodException e) {
      return false;
    }
  }

  /** True when {@code cls} declares a package-visible static {@code name(params)}. */
  private static boolean hasPackageStatic(
      Class<?> cls, String name, Class<?> ret, Class<?>... params) {
    try {
      Method m = cls.getDeclaredMethod(name, params);
      int mods = m.getModifiers();
      return Modifier.isStatic(mods) && !Modifier.isPrivate(mods) && !Modifier.isPublic(mods)
          && !Modifier.isProtected(mods) && m.getReturnType() == ret;
    } catch (NoSuchMethodException e) {
      return false;
    }
  }

  /** Invoke a private static cold builder that returns its refusal (never throws). */
  private static Throwable invokeSeam(Class<?> cls, String name, Class<?>[] params, Object[] args)
      throws Exception {
    Method m = cls.getDeclaredMethod(name, params);
    m.setAccessible(true);
    Object out = m.invoke(null, args);
    if (!(out instanceof Throwable t)) {
      throw new IllegalStateException(name + " did not return a Throwable");
    }
    return t;
  }

  /** Assert a public entry throws exactly {@code type} with exactly {@code message}. */
  private static void expectRefusal(String leg, Runnable entry,
      Class<? extends Throwable> type, String message) {
    try {
      entry.run();
    } catch (Throwable t) {
      check(leg + "-type", type.isInstance(t),
          "got " + t.getClass().getName() + ": " + t.getMessage());
      check(leg + "-message", message.equals(t.getMessage()),
          "got [" + t.getMessage() + "] want [" + message + "]");
      return;
    }
    check(leg + "-type", false, "admitted, want " + type.getSimpleName());
    check(leg + "-message", false, "admitted, want [" + message + "]");
  }

  private static Fiber fiber() {
    return new Fiber(1000, 1000, false);
  }

  /** Write the raw word first, then release-publish the single-cell table (F-A2 order). */
  private static void install(NativeSegment src, long cell,
      NativeSegment target, long targetOff) {
    src.setLong(cell, target.baseAddress() + targetOff);
    Addr.installPointerCells(src, Map.of(cell, new Addr.PointerTarget(target, targetOff)));
  }

  // ------------------------------------------------- regression: cold seams

  private static void regressionSeams() {
    check("b3-cas-refl-copy-cold",
        hasPrivateStatic(AddrCopyOps.class, "failNegativeLength", String.class, long.class)
            && hasPrivateStatic(AddrCopyOps.class, "refusePureSrc", String.class)
            && hasPrivateStatic(AddrCopyOps.class, "failStaticSrcBase", String.class, long.class)
            && hasPackageStatic(AddrCopyOps.class, "failStaticSrcOverrun",
                IndexOutOfBoundsException.class, String.class)
            && hasPrivateStatic(AddrCopyOps.class, "refuseSrcClosed", String.class)
            && hasPrivateStatic(AddrCopyOps.class, "failSrcBase", String.class, long.class)
            && hasPrivateStatic(AddrCopyOps.class, "failSrcOverrun", String.class)
            && hasPrivateStatic(AddrCopyOps.class, "refuseStaticDst", String.class)
            && hasPrivateStatic(AddrCopyOps.class, "refuseWrongProfileDst", String.class,
                Addr.Profile.class)
            && hasPrivateStatic(AddrCopyOps.class, "refuseDstClosed", String.class)
            && hasPrivateStatic(AddrCopyOps.class, "failDstBase", String.class, long.class)
            && hasPrivateStatic(AddrCopyOps.class, "failDstOverrun", String.class)
            && hasPrivateStatic(AddrCopyOps.class, "failNotAddr", String.class, String.class,
                Object.class)
            && hasPrivateStatic(AddrCopyOps.class, "failLenOverflow", String.class, long.class));
    check("b3-cas-refl-ptr-cold",
        hasPrivateStatic(AddrPointerAtomicOps.class, "refuseNullAddr", String.class)
            && hasPrivateStatic(AddrPointerAtomicOps.class, "refuseStaticRegion", String.class)
            && hasPrivateStatic(AddrPointerAtomicOps.class, "refuseWrongProfile", String.class,
                Addr.Profile.class)
            && hasPrivateStatic(AddrPointerAtomicOps.class, "failLaneSpan", String.class,
                long.class)
            && hasPrivateStatic(AddrPointerAtomicOps.class, "failAbsoluteOverflow", String.class)
            && hasPrivateStatic(AddrPointerAtomicOps.class, "failUnalignedAbsolute", String.class)
            && hasPrivateStatic(AddrPointerAtomicOps.class, "refuseReadOnly", String.class)
            && hasPrivateStatic(AddrPointerAtomicOps.class, "refuseNullExpected", String.class)
            && hasPrivateStatic(AddrPointerAtomicOps.class, "refuseNullValue", String.class)
            && hasPrivateStatic(AddrPointerAtomicOps.class, "refuseTargetOverflow", String.class)
            && hasPrivateStatic(AddrPointerAtomicOps.class, "failUpdateOffsetSpan", String.class,
                long.class)
            && hasPrivateStatic(AddrPointerAtomicOps.class, "failUnregisteredCell", String.class,
                long.class)
            && hasPrivateStatic(AddrPointerAtomicOps.class, "refuseTargetClosed", String.class)
            && hasPrivateStatic(AddrPointerAtomicOps.class, "failTargetOffsetSpan", String.class,
                long.class)
            && hasPrivateStatic(AddrPointerAtomicOps.class, "failStaleWord", String.class,
                long.class)
            && hasPrivateStatic(AddrPointerAtomicOps.class, "refuseLiftedRange", String.class,
                long.class));
    check("b3-cas-refl-tail-split",
        hasPrivateStatic(AddrPointerAtomicOps.class, "rmwTail", NativeSegment.class,
            java.lang.foreign.MemorySegment.class, long.class, Addr.class, Addr.class, Addr.class,
            String.class, boolean.class));
    check("b3-cas-refl-bacopy-cold",
        hasPrivateStatic(ByteArrayAddrCopyOps.class, "failNegativeLength", String.class, long.class)
            && hasPrivateStatic(ByteArrayAddrCopyOps.class, "refuseSrcClosed")
            && hasPrivateStatic(ByteArrayAddrCopyOps.class, "failSrcBase", long.class)
            && hasPrivateStatic(ByteArrayAddrCopyOps.class, "failSrcOverrun")
            && hasPrivateStatic(ByteArrayAddrCopyOps.class, "refuseStaticDst")
            && hasPrivateStatic(ByteArrayAddrCopyOps.class, "refuseWrongProfileDst",
                Addr.Profile.class)
            && hasPrivateStatic(ByteArrayAddrCopyOps.class, "refuseDstClosed")
            && hasPrivateStatic(ByteArrayAddrCopyOps.class, "failDstBase", long.class)
            && hasPrivateStatic(ByteArrayAddrCopyOps.class, "failDstOverrun")
            && hasPrivateStatic(ByteArrayAddrCopyOps.class, "failNotByteArray", Object.class)
            && hasPrivateStatic(ByteArrayAddrCopyOps.class, "failNotAddr", Object.class)
            && hasPrivateStatic(ByteArrayAddrCopyOps.class, "failSizeRange", long.class)
            && hasPrivateStatic(ByteArrayAddrCopyOps.class, "failSizeOverflow", long.class)
            && hasPrivateStatic(ByteArrayAddrCopyOps.class, "failLenOverflow", long.class));
    check("b3-cas-refl-baops-cold",
        hasPrivateStatic(ByteArrayOps.class, "failAlign", long.class)
            && hasPrivateStatic(ByteArrayOps.class, "failNotByteArray", Object.class)
            && hasPrivateStatic(ByteArrayOps.class, "failSizeRange", long.class)
            && hasPrivateStatic(ByteArrayOps.class, "failSizeOverflow", long.class)
            && hasPrivateStatic(ByteArrayOps.class, "failIndexWidthOverflow", long.class,
                int.class));
    check("b3-cas-refl-bignat-noted",
        sourceContains("jvm/rts/src/ghcjvm/rts/BigNatOps.java",
            "Note [B3 BigNat-Compact Hot-Path Budget]")
            && sourceContains("jvm/rts/src/ghcjvm/rts/BigNatFastArithShow.java",
                "Note [Single-guard div/mod operand snapshot]"));
  }

  /**
   * Read a source file relative to the process working directory (best
   * effort; absent file fails). The harness runs with the repository root
   * as the working directory, so a relative {@link java.io.File} resolves
   * against the checkout without any property read (zero new flags).
   */
  private static boolean sourceContains(String rel, String needle) {
    try {
      java.io.File f = new java.io.File(rel);
      if (!f.isFile()) {
        return false;
      }
      String text = java.nio.file.Files.readString(f.toPath());
      return text.contains(needle);
    } catch (Exception e) {
      return false;
    }
  }

  // ------------------------------------------------- code shape: budgets

  private static void codeBudgets() throws Exception {
    budgetSweep(AddrCopyOps.class, COLD_COPY, "copy");
    budgetSweep(AddrPointerAtomicOps.class, COLD_PTR, "ptr");
    budgetSweep(ByteArrayAddrCopyOps.class, COLD_BACOPY, "bacopy");
    budgetSweep(ByteArrayOps.class, COLD_BAOPS, "baops");
    budgetSweep(AtomicNandOps.class, COLD_NAND, "nand");
    budgetSweep(AllocationCounterOps.class, COLD_ALLOC, "alloc");
    budgetSweep(ApStackValOps.class, COLD_APSTACK, "apstack");
    budgetSweep(AtomicStorage.class, COLD_STORAGE, "storage");
    indySweep(AddrCopyOps.class, COLD_COPY, "copy");
    indySweep(AddrPointerAtomicOps.class, COLD_PTR, "ptr");
    indySweep(ByteArrayAddrCopyOps.class, COLD_BACOPY, "bacopy");
    indySweep(ByteArrayOps.class, COLD_BAOPS, "baops");
    indySweep(AtomicNandOps.class, COLD_NAND, "nand");
    indySweep(AllocationCounterOps.class, COLD_ALLOC, "alloc");
    indySweep(ApStackValOps.class, COLD_APSTACK, "apstack");
    indySweep(AtomicStorage.class, COLD_STORAGE, "storage");
  }

  // ------------------------------------------------- positive: copy lanes

  private static void positiveCopy() {
    try (NativeSegment src = new NativeSegment(64);
        NativeSegment dst = new NativeSegment(64)) {
      for (int i = 0; i < 64; i++) {
        src.setByte(i, (byte) (i * 3 + 1));
        dst.setByte(i, (byte) 0);
      }
      AddrCopyOps.copy(src.addr(0), dst.addr(0), 64);
      boolean same = true;
      for (int i = 0; i < 64; i++) {
        same &= dst.getByte(i) == (byte) (i * 3 + 1);
      }
      check("b3-cas-pos-copy-basic", same);
    }
    // Overlapping same-owner copy keeps memmove semantics.
    try (NativeSegment both = new NativeSegment(16)) {
      for (int i = 0; i < 16; i++) {
        both.setByte(i, (byte) i);
      }
      AddrCopyOps.copy(both.addr(0), both.addr(4), 8);
      boolean same = true;
      for (int i = 0; i < 8; i++) {
        same &= both.getByte(4 + i) == (byte) i;
      }
      check("b3-cas-pos-copy-overlap", same);
    }
    try (NativeSegment src = new NativeSegment(32);
        NativeSegment dst = new NativeSegment(32)) {
      for (int i = 0; i < 32; i++) {
        src.setByte(i, (byte) (i + 9));
      }
      AddrCopyOps.copyNonOverlapping(src.addr(0), dst.addr(0), 32);
      boolean same = true;
      for (int i = 0; i < 32; i++) {
        same &= dst.getByte(i) == (byte) (i + 9);
      }
      check("b3-cas-pos-copy-nonoverlap", same);
    }
    // STATIC source copies the literal plus the NUL terminator when covered.
    try (NativeSegment dst = new NativeSegment(8)) {
      Addr lit = Addr.staticBytes(new byte[] {97, 98});
      AddrCopyOps.copy(lit, dst.addr(0), 3);
      check("b3-cas-pos-copy-static-nul",
          dst.getByte(0) == 97 && dst.getByte(1) == 98 && dst.getByte(2) == 0);
    }
    // Zero-length at end-exact base is lawful and writes nothing.
    try (NativeSegment src = new NativeSegment(8);
        NativeSegment dst = new NativeSegment(8)) {
      dst.setByte(0, (byte) 7);
      AddrCopyOps.copy(src.addr(8), dst.addr(8), 0);
      check("b3-cas-pos-copy-zero-end-exact", dst.getByte(0) == 7);
    }
  }

  private static void positiveByteArrayCopy() {
    ByteArray src = new ByteArray(32);
    for (int i = 0; i < 32; i++) {
      src.writeInt8(i, (byte) (i * 5 + 2));
    }
    try (NativeSegment dst = new NativeSegment(32)) {
      ByteArrayAddrCopyOps.toAddr(src, 0, dst.addr(0), 32);
      boolean same = true;
      for (int i = 0; i < 32; i++) {
        same &= dst.getByte(i) == (byte) (i * 5 + 2);
      }
      check("b3-cas-pos-bacopy-toaddr", same);
    }
    try (NativeSegment srcSeg = new NativeSegment(32)) {
      for (int i = 0; i < 32; i++) {
        srcSeg.setByte(i, (byte) (31 - i));
      }
      ByteArray dst = new ByteArray(32);
      ByteArrayAddrCopyOps.fromAddr(srcSeg.addr(0), dst, 0, 32);
      boolean same = true;
      for (int i = 0; i < 32; i++) {
        same &= dst.readInt8(i) == (byte) (31 - i);
      }
      check("b3-cas-pos-bacopy-fromaddr", same);
    }
    // STATIC literal through fromAddr carries the NUL terminator when covered.
    {
      ByteArray dst = new ByteArray(4);
      ByteArrayAddrCopyOps.fromAddr(Addr.staticBytes(new byte[] {65}), dst, 0, 2);
      check("b3-cas-pos-bacopy-static-nul",
          dst.readInt8(0) == 65 && dst.readInt8(1) == 0);
    }
  }

  // ------------------------------------------------- positive: CAS lanes

  private static void positiveCas() {
    try (NativeSegment src = new NativeSegment(8);
        NativeSegment t0 = new NativeSegment(8);
        NativeSegment t1 = new NativeSegment(8)) {
      install(src, 0, t0, 0);
      Addr base = src.addr(0);
      Addr witness = AddrPointerAtomicOps.casAddr(base, t0.addr(0), t1.addr(0));
      check("b3-cas-pos-cas-win",
          witness.profile() == Addr.Profile.NATIVE && witness.token == 0 && witness.owner == t0
              && src.getLong(0) == t1.baseAddress());
    }
    // Raw mismatch loses store-free and publishes nothing.
    try (NativeSegment src = new NativeSegment(8);
        NativeSegment t0 = new NativeSegment(8);
        NativeSegment t1 = new NativeSegment(8)) {
      install(src, 0, t0, 0);
      Addr base = src.addr(0);
      Addr witness = AddrPointerAtomicOps.casAddr(base, t1.addr(0), t1.addr(0));
      check("b3-cas-pos-cas-loss",
          witness.profile() == Addr.Profile.NATIVE && witness.owner == t0
              && src.getLong(0) == t0.baseAddress());
    }
    try (NativeSegment src = new NativeSegment(8);
        NativeSegment t1 = new NativeSegment(8)) {
      Addr prior = AddrPointerAtomicOps.exchangeAddr(src.addr(0), t1.addr(0));
      check("b3-cas-pos-exchange",
          prior.profile() == Addr.Profile.PURE && prior.token == 0
              && src.getLong(0) == t1.baseAddress());
    }
    // NAND single-CX: new = ~(old & operand), witness is OLD.
    try (NativeSegment seg = new NativeSegment(8)) {
      Addr cell = seg.addr(0);
      cell.casWord(0L, 0xFF00FF00FF00FF00L);
      long witness = AtomicNandOps.addr(cell, 0x0F0F0F0F0F0F0F0FL, 0xFF00FF00FF00FF00L);
      check("b3-cas-pos-nand-addr",
          witness == 0xFF00FF00FF00FF00L
              && seg.getLong(0) == ~(0xFF00FF00FF00FF00L & 0x0F0F0F0F0F0F0F0FL));
    }
    {
      ByteArray ba = new ByteArray(8);
      ByteArrayOps.writeWord64(ba, 0, 0xAAAAAAAAAAAAAAAAL);
      long witness = AtomicNandOps.array(ba, 0, 0x5555555555555555L, 0xAAAAAAAAAAAAAAAAL);
      check("b3-cas-pos-nand-array",
          witness == 0xAAAAAAAAAAAAAAAAL
              && ByteArrayOps.indexWord64(ba, 0) == ~(0xAAAAAAAAAAAAAAAAL & 0x5555555555555555L));
    }
  }

  // ------------------------------------------------- positive: counters, apstack

  private static final class NeverCode extends Code {
    @Override
    public int run(int label, Fiber f) {
      return f.fault("entered during primops-cas check");
    }

    @Override
    public Info info(int label) {
      return null;
    }
  }

  private static final NeverCode NEVER = new NeverCode();

  private static void positiveCounters() {
    Fiber f = fiber();
    check("b3-cas-pos-alloc-initial", AllocationCounterOps.readCurrent(f) == 0L);
    check("b3-cas-pos-alloc-set",
        AllocationCounterOps.setCurrent(f, 100L) == Abi.RETURN
            && AllocationCounterOps.readCurrent(f) == 100L);
    AllocationCounterOps.chargeCurrent(f, 40L);
    check("b3-cas-pos-alloc-charge", AllocationCounterOps.readCurrent(f) == 60L);
    // Two's-complement wrap mirrors native accountAllocation.
    AllocationCounterOps.setCurrent(f, Long.MIN_VALUE);
    AllocationCounterOps.chargeCurrent(f, Long.MIN_VALUE);
    check("b3-cas-pos-alloc-wrap", AllocationCounterOps.readCurrent(f) == 0L);
    // Other-thread raw write through a resolving holder.
    Scheduler s = new Scheduler(1);
    Fiber current = s.newRoot(0, 1000, 64, false,
        Info.blockWithFormal(NEVER, 0, Abi.FUNCTION, "primops-cas-check", 0, 0, 0, 0, 0), false);
    Fiber other = s.newRoot(0, 1000, 64, false,
        Info.blockWithFormal(NEVER, 0, Abi.FUNCTION, "primops-cas-check", 0, 0, 0, 0, 0), false);
    ThreadId peer = ThreadId.forFiber(other);
    check("b3-cas-pos-alloc-other",
        AllocationCounterOps.setOther(current, 42L, peer) == Abi.RETURN
            && AllocationCounterOps.readOther(current, peer) == 42L
            && AllocationCounterOps.readCurrent(current) == 0L);
  }

  private static ApStack singlePayload(Object payload) {
    return new ApStack(List.of(
        new ApStack.FrameSnap(ApplyFrame.ref(), new long[0], new Object[] {payload})));
  }

  private static void positiveApStack() {
    Fiber f = fiber();
    Object echoed = new Object();
    int status = ApStackValOps.get(f, echoed, 5);
    check("b3-cas-pos-apstack-miss",
        status == Abi.RETURN && f.w[0] == 0 && f.r[0] == echoed);
    // A fresh thunk reads as itself without forcing.
    Thunk fresh = new Thunk(Info.thunk(NEVER, 0, "primops-cas-payload"));
    Fiber g = fiber();
    int hit = ApStackValOps.get(g, singlePayload(fresh), 1);
    check("b3-cas-pos-apstack-hit", hit == Abi.RETURN && g.w[0] == 1 && g.r[0] == fresh);
  }

  private static void perfCycles() {
    // Warm steady-state cycles: completion is the asserted outcome; the
    // medians print for humans (host noise dominates, budgets are the gate).
    try (NativeSegment src = new NativeSegment(64);
        NativeSegment dst = new NativeSegment(64)) {
      for (int i = 0; i < 64; i++) {
        src.setByte(i, (byte) i);
      }
      int rounds = LOW_TIER ? 200 : 2000;
      long start = System.nanoTime();
      for (int r = 0; r < rounds; r++) {
        AddrCopyOps.copy(src.addr(0), dst.addr(0), 64);
      }
      long nanos = System.nanoTime() - start;
      boolean same = true;
      for (int i = 0; i < 64; i++) {
        same &= dst.getByte(i) == (byte) i;
      }
      check("b3-cas-perf-copy-cycle", same);
      System.out.println("info b3-cas-perf-copy-ns-per-op=" + (nanos / rounds));
    }
    try (NativeSegment src = new NativeSegment(8);
        NativeSegment t0 = new NativeSegment(8);
        NativeSegment t1 = new NativeSegment(8)) {
      install(src, 0, t0, 0);
      int rounds = LOW_TIER ? 200 : 2000;
      long start = System.nanoTime();
      for (int r = 0; r < rounds; r++) {
        AddrPointerAtomicOps.casAddr(src.addr(0), (r & 1) == 0 ? t0.addr(0) : t1.addr(0),
            (r & 1) == 0 ? t1.addr(0) : t0.addr(0));
      }
      long nanos = System.nanoTime() - start;
      check("b3-cas-perf-cas-cycle", true);
      System.out.println("info b3-cas-perf-cas-ns-per-op=" + (nanos / rounds));
    }
  }

  private static void allocClean() {
    // Handles are hoisted out of the window (addr() allocates the carrier);
    // a warm loop runs first so lazy init settles outside the window (the
    // first ~100 copies link path classes, ~67KB once, then steady zero);
    // and both counter reads bind to locals before the verdict — an inline
    // counter read inside the check arguments mismeasures on an otherwise
    // allocation-free path (observed), while the local-bound form reports
    // the true steady state. The window asserts exactly that steady state.
    try (NativeSegment src = new NativeSegment(64);
        NativeSegment dst = new NativeSegment(64)) {
      Addr s = src.addr(0);
      Addr d = dst.addr(0);
      for (int i = 0; i < 500; i++) {
        AddrCopyOps.copy(s, d, 64);
      }
      long before = allocatedBytes();
      AddrCopyOps.copy(s, d, 64);
      long after = allocatedBytes();
      check("b3-cas-alloc-copy-clean", after - before == 0,
          "allocated " + (after - before));
    }
    ByteArray ba = new ByteArray(64);
    try (NativeSegment seg = new NativeSegment(64)) {
      Addr a = seg.addr(0);
      for (int i = 0; i < 500; i++) {
        ByteArrayAddrCopyOps.toAddr(ba, 0, a, 64);
        ByteArrayAddrCopyOps.fromAddr(a, ba, 0, 64);
      }
      long before = allocatedBytes();
      ByteArrayAddrCopyOps.toAddr(ba, 0, a, 64);
      ByteArrayAddrCopyOps.fromAddr(a, ba, 0, 64);
      long after = allocatedBytes();
      check("b3-cas-alloc-bacopy-clean", after - before == 0,
          "allocated " + (after - before));
    }
    Fiber f = fiber();
    AllocationCounterOps.setCurrent(f, 1000L);
    for (int i = 0; i < 500; i++) {
      AllocationCounterOps.chargeCurrent(f, 8L);
      AllocationCounterOps.readCurrent(f);
    }
    long before = allocatedBytes();
    AllocationCounterOps.chargeCurrent(f, 8L);
    AllocationCounterOps.readCurrent(f);
    long after = allocatedBytes();
    check("b3-cas-alloc-charge-clean", after - before == 0,
        "allocated " + (after - before));
    Fiber g = fiber();
    Object echoed = new Object();
    for (int i = 0; i < 500; i++) {
      ApStackValOps.get(g, echoed, 5);
    }
    long missBefore = allocatedBytes();
    int status = ApStackValOps.get(g, echoed, 5);
    long missAfter = allocatedBytes();
    check("b3-cas-alloc-apstack-miss-clean",
        status == Abi.RETURN && missAfter - missBefore == 0,
        "allocated " + (missAfter - missBefore));
  }

  // ------------------------------------------------- negative: copy lanes

  private static void negativeCopy() {
    try (NativeSegment src = new NativeSegment(8);
        NativeSegment dst = new NativeSegment(8)) {
      Addr s = src.addr(0);
      Addr d = dst.addr(0);
      expectRefusal("b3-cas-neg-copy-neglen", () -> AddrCopyOps.copy(s, d, -1),
          IndexOutOfBoundsException.class, "copyAddrToAddr# negative length: -1");
      expectRefusal("b3-cas-neg-copy-nonoverlap-neglen",
          () -> AddrCopyOps.copyNonOverlapping(s, d, -1),
          IndexOutOfBoundsException.class, "copyAddrToAddrNonOverlapping# negative length: -1");
      expectRefusal("b3-cas-neg-copy-lenoverflow",
          () -> AddrCopyOps.copy(s, d, (long) Integer.MAX_VALUE + 1),
          ArithmeticException.class, "copyAddrToAddr# length 2147483648");
      expectRefusal("b3-cas-neg-copy-pure-src",
          () -> AddrCopyOps.copy(Addr.pure(7L), d, 1),
          IllegalStateException.class, "REFUSED: copyAddrToAddr# on a pure Addr# token");
      // Wrong-carrier message carries the value; pin the stable prefix only.
      try {
        AddrCopyOps.copy("nope", d, 1);
        check("b3-cas-neg-copy-carrier-type", false, "admitted");
      } catch (IllegalArgumentException t) {
        check("b3-cas-neg-copy-carrier-type", true);
        check("b3-cas-neg-copy-carrier-message",
            t.getMessage() != null
                && t.getMessage().startsWith("copyAddrToAddr# src is not an Addr: "),
            "got [" + t.getMessage() + "]");
      }
    }
    NativeSegment closed = new NativeSegment(8);
    NativeSegment open = new NativeSegment(8);
    // Handles are captured while open (addr() itself requires openness);
    // the refusal under test fires inside the copy entry.
    Addr shut = closed.addr(0);
    Addr live = open.addr(0);
    try {
      closed.close();
      expectRefusal("b3-cas-neg-copy-src-closed",
          () -> AddrCopyOps.copy(shut, live, 1),
          IllegalStateException.class, "REFUSED: copyAddrToAddr# src owner closed or missing");
      expectRefusal("b3-cas-neg-copy-dst-closed",
          () -> AddrCopyOps.copy(live, shut, 1),
          IllegalStateException.class, "REFUSED: copyAddrToAddr# dst owner closed or missing");
    } finally {
      open.close();
    }
  }

  private static void negativeByteArrayCopy() {
    ByteArray ba = new ByteArray(8);
    try (NativeSegment seg = new NativeSegment(8)) {
      Addr d = seg.addr(0);
      expectRefusal("b3-cas-neg-bacopy-toaddr-neglen", () -> ByteArrayAddrCopyOps.toAddr(ba, 0, d, -1),
          IndexOutOfBoundsException.class, "toAddr negative length: -1");
      expectRefusal("b3-cas-neg-bacopy-fromaddr-neglen",
          () -> ByteArrayAddrCopyOps.fromAddr(seg.addr(0), ba, 0, -1),
          IndexOutOfBoundsException.class, "fromAddr negative length: -1");
      expectRefusal("b3-cas-neg-bacopy-size", () -> ByteArrayAddrCopyOps.toAddr(ba, -1, d, 1),
          IndexOutOfBoundsException.class, "size -1");
      expectRefusal("b3-cas-neg-bacopy-static-dst",
          () -> ByteArrayAddrCopyOps.toAddr(ba, 0, Addr.staticBytes(new byte[] {1}), 1),
          IllegalStateException.class, "REFUSED: toAddr on a static Addr# byte region");
      expectRefusal("b3-cas-neg-bacopy-pure-src",
          () -> ByteArrayAddrCopyOps.fromAddr(Addr.pure(0L), ba, 0, 1),
          IllegalStateException.class, "REFUSED: fromAddr on a pure Addr# token");
    }
    NativeSegment closed = new NativeSegment(8);
    Addr shut = closed.addr(0);
    try {
      closed.close();
      expectRefusal("b3-cas-neg-bacopy-src-closed",
          () -> ByteArrayAddrCopyOps.fromAddr(shut, new ByteArray(8), 0, 1),
          IllegalStateException.class, "REFUSED: fromAddr src owner closed or missing");
    } finally {
      closed.close();
    }
  }

  private static void negativeBaOps() {
    ByteArray ba = new ByteArray(8);
    expectRefusal("b3-cas-neg-baops-elem-overflow",
        () -> ByteArrayOps.casInt64(ba, Long.MAX_VALUE, 0L, 0L),
        IndexOutOfBoundsException.class, "index*width overflow: 9223372036854775807*8");
    expectRefusal("b3-cas-neg-baops-align",
        () -> ByteArrayOps.newAlignedPinnedByteArray(8, 3),
        IllegalArgumentException.class, "align 3");
    try {
      ByteArrayOps.indexWord8(new Object(), 0);
      check("b3-cas-neg-baops-carrier-type", false, "admitted");
    } catch (IllegalArgumentException t) {
      check("b3-cas-neg-baops-carrier-type", true);
      check("b3-cas-neg-baops-carrier-message",
          t.getMessage() != null && t.getMessage().startsWith("not a ByteArray: "),
          "got [" + t.getMessage() + "]");
    }
  }

  // ------------------------------------------------- negative: CAS lanes

  private static void negativePtr() {
    try (NativeSegment src = new NativeSegment(8);
        NativeSegment t0 = new NativeSegment(8);
        NativeSegment t1 = new NativeSegment(8)) {
      Addr base = src.addr(0);
      Addr e = t0.addr(0);
      Addr u = t1.addr(0);
      expectRefusal("b3-cas-neg-ptr-null", () -> AddrPointerAtomicOps.casAddr(null, e, u),
          IllegalStateException.class, "REFUSED: atomicCasAddrAddr# on null Addr");
      expectRefusal("b3-cas-neg-ptr-expected-null", () -> AddrPointerAtomicOps.casAddr(base, null, u),
          IllegalStateException.class, "REFUSED: atomicCasAddrAddr# with null expected Addr");
      expectRefusal("b3-cas-neg-ptr-value-null", () -> AddrPointerAtomicOps.casAddr(base, e, null),
          IllegalStateException.class, "REFUSED: atomicCasAddrAddr# with null value Addr");
      expectRefusal("b3-cas-neg-ptr-lane-oob", () -> AddrPointerAtomicOps.casAddr(
              src.addr(8), e, u),
          IndexOutOfBoundsException.class, "atomicCasAddrAddr# lane out of span: 8");
      // Garbage word with no registered cell: commit lands, decode refuses.
      src.setLong(0, 0x1234L);
      expectRefusal("b3-cas-neg-ptr-unregistered",
          () -> AddrPointerAtomicOps.exchangeAddr(base, u),
          IllegalStateException.class,
          "REFUSED: atomicExchangeAddrAddr# unregistered pointer cell at 0");
    }
    // Stale word: raw no longer matches the registered bits.
    try (NativeSegment src = new NativeSegment(8);
        NativeSegment t0 = new NativeSegment(8);
        NativeSegment t1 = new NativeSegment(8)) {
      install(src, 0, t0, 0);
      src.setLong(0, t1.baseAddress());
      expectRefusal("b3-cas-neg-ptr-stale",
          () -> AddrPointerAtomicOps.exchangeAddr(src.addr(0), t1.addr(0)),
          IllegalStateException.class,
          "REFUSED: atomicExchangeAddrAddr# stale or unregistered pointer word at 0");
    }
    // Closed decode target: raw wins (pure expectation matches the installed
    // word, so the value computation never touches the closed owner), then
    // the witness decode refuses against the pre-RMW table.
    NativeSegment target = new NativeSegment(8);
    try (NativeSegment src = new NativeSegment(8)) {
      install(src, 0, target, 0);
      long raw = target.baseAddress();
      target.close();
      expectRefusal("b3-cas-neg-ptr-target-closed",
          () -> AddrPointerAtomicOps.casAddr(src.addr(0), Addr.pure(raw), Addr.pure(1L)),
          IllegalStateException.class, "REFUSED: atomicCasAddrAddr# target closed");
      // The committed update word and publication stay honest: the lane now
      // carries the pure release (record dropped), matching the plain store.
      check("b3-cas-neg-ptr-target-closed-word", src.getLong(0) == 1L);
    } finally {
      target.close();
    }
  }

  // ------------------------------------------------- negative: misc lanes

  private static void negativeMisc() {
    Scheduler s = new Scheduler(1);
    Fiber current = s.newRoot(0, 1000, 64, false,
        Info.blockWithFormal(NEVER, 0, Abi.FUNCTION, "primops-cas-check", 0, 0, 0, 0, 0), false);
    int status = AllocationCounterOps.setOther(current, 1234L, new Object());
    check("b3-cas-neg-alloc-unresolvable-status", status == Abi.FAULT);
    check("b3-cas-neg-alloc-unresolvable-message",
        ("REFUSED: setOtherThreadAllocationCounter# of unresolvable ThreadId#"
            + " carrier java.lang.Object").equals(current.faultMessage()),
        "got [" + current.faultMessage() + "]");
    expectRefusal("b3-cas-neg-alloc-null-fiber", () -> AllocationCounterOps.setCurrent(null, 1L),
        NullPointerException.class, "AllocationCounterOps.setCurrent fiber");
    expectRefusal("b3-cas-neg-apstack-null-fiber", () -> ApStackValOps.get(null, new Object(), 0),
        NullPointerException.class, "getApStackVal# fiber");
    expectRefusal("b3-cas-neg-apstack-null-closure", () -> ApStackValOps.get(fiber(), null, 0),
        NullPointerException.class, "getApStackVal# closure");
    Fiber f = fiber();
    int neg = ApStackValOps.get(f, new ApStack(List.of()), -1);
    check("b3-cas-neg-apstack-negative-status", neg == Abi.FAULT);
    check("b3-cas-neg-apstack-negative-message",
        "REFUSED: getApStackVal# offset -1 is negative (flat index space starts at 0)"
            .equals(f.faultMessage()),
        "got [" + f.faultMessage() + "]");
    Fiber g = fiber();
    int oob = ApStackValOps.get(g, new ApStack(List.of()), 0);
    check("b3-cas-neg-apstack-oob-status", oob == Abi.FAULT);
    check("b3-cas-neg-apstack-oob-message",
        "REFUSED: getApStackVal# offset 0 out of bounds (capture extent 0 slots)"
            .equals(g.faultMessage()),
        "got [" + g.faultMessage() + "]");
    expectRefusal("b3-cas-neg-nand-null", () -> AtomicNandOps.addr(null, 0L, 0L),
        IllegalStateException.class, "REFUSED: fetchNandWordAddr# on null Addr");
  }

  private static void negativeSeams() throws Exception {
    // Direct failing-first seam: the package-visible cold builder is named
    // by this check, so the pre-slice tree cannot compile it.
    Throwable copy = AddrCopyOps.failStaticSrcOverrun("copyAddrToAddr#");
    check("b3-cas-neg-seam-direct-copy",
        copy instanceof IndexOutOfBoundsException
            && "copyAddrToAddr# static src range overruns span".equals(copy.getMessage()),
        "got [" + copy + "]");
    Throwable ptr = invokeSeam(AddrPointerAtomicOps.class, "refuseLiftedRange",
        new Class<?>[] {String.class, long.class}, new Object[] {"atomicCasAddrAddr#", 7L});
    check("b3-cas-neg-seam-direct-ptr",
        ptr instanceof IllegalStateException
            && "REFUSED: atomicCasAddrAddr# intersecting a lifted StablePtr cell at 7"
                .equals(ptr.getMessage()),
        "got [" + ptr + "]");
    Throwable bacopy = invokeSeam(ByteArrayAddrCopyOps.class, "failSizeRange",
        new Class<?>[] {long.class}, new Object[] {-1L});
    check("b3-cas-neg-seam-direct-bacopy",
        bacopy instanceof IndexOutOfBoundsException && "size -1".equals(bacopy.getMessage()),
        "got [" + bacopy + "]");
    Throwable baops = invokeSeam(ByteArrayOps.class, "failIndexWidthOverflow",
        new Class<?>[] {long.class, int.class}, new Object[] {Long.MAX_VALUE, 8});
    check("b3-cas-neg-seam-direct-baops",
        baops instanceof IndexOutOfBoundsException
            && "index*width overflow: 9223372036854775807*8".equals(baops.getMessage()),
        "got [" + baops + "]");
  }

  // ------------------------------------------------- main

  /**
   * Run every leg. Prints one {@code ok} line per leg plus the tally line;
   * exits non-zero on any failure.
   */
  public static void main(String[] args) throws Exception {
    regressionSeams();
    codeBudgets();
    codeDelegation();
    positiveCopy();
    positiveByteArrayCopy();
    positiveCas();
    positiveCounters();
    positiveApStack();
    perfCycles();
    allocClean();
    negativeCopy();
    negativeByteArrayCopy();
    negativeBaOps();
    negativePtr();
    negativeMisc();
    negativeSeams();
    if (!FAILURES.isEmpty()) {
      System.out.println("FAILURES=" + FAILURES.size());
      System.exit(1);
    }
    System.out.println("ok perf-rts-primops-cas-b3-triad (" + checks + " checks)");
  }

  private static void codeDelegation() throws Exception {
    String owner = "ghcjvm/rts/AddrPointerAtomicOps";
    check("b3-cas-code-rmw-delegation",
        countInvokes(AddrPointerAtomicOps.class, "rmw", Opcode.INVOKESTATIC, owner, "rmwTail")
            == 1);
    String copyOwner = "ghcjvm/rts/AddrCopyOps";
    check("b3-cas-code-copy-delegation",
        countInvokes(AddrCopyOps.class, "copy", Opcode.INVOKESTATIC, copyOwner, "copyImpl") == 1
            && countInvokes(AddrCopyOps.class, "copyNonOverlapping", Opcode.INVOKESTATIC,
                copyOwner, "copyImpl") == 1);
    String baOwner = "ghcjvm/rts/ByteArrayAddrCopyOps";
    check("b3-cas-code-bacopy-delegation",
        countInvokes(ByteArrayAddrCopyOps.class, "fromAddr", Opcode.INVOKESTATIC, baOwner,
            "fromPure") == 1
            && countInvokes(ByteArrayAddrCopyOps.class, "fromAddr", Opcode.INVOKESTATIC, baOwner,
                "fromStatic") == 1);
    check("b3-cas-code-decode-skip",
        countInvokes(AddrPointerAtomicOps.class, "decodeWitness", Opcode.INVOKEVIRTUAL,
            "ghcjvm/rts/NativeSegment", "hasLiftedCells") == 1);
    check("b3-cas-code-no-hot-indy-copy",
        countOpcode(AddrCopyOps.class, "copyImpl", Opcode.INVOKEDYNAMIC) == 0
            && countOpcode(AddrCopyOps.class, "asAddr", Opcode.INVOKEDYNAMIC) == 0
            && countOpcode(AddrCopyOps.class, "checkedLen", Opcode.INVOKEDYNAMIC) == 0);
    check("b3-cas-code-no-hot-indy-ptr",
        countOpcode(AddrPointerAtomicOps.class, "rmw", Opcode.INVOKEDYNAMIC) == 0
            && countOpcode(AddrPointerAtomicOps.class, "rmwTail", Opcode.INVOKEDYNAMIC) == 0
            && countOpcode(AddrPointerAtomicOps.class, "decodeWitness",
                Opcode.INVOKEDYNAMIC) == 0);
  }
}
