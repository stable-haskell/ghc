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
 * P0 slice {@code perf-compact-region-b3} (Goal 0005 {@code perf-parity-100pct}): 100%
 * general-purpose RTS fast-path, bytecode-budget and allocation improvements for the
 * compact-region slice (no benchmark, module, symbol or constant special-casing; no new flags).
 *
 * <p>See Note [B3 Compact-Region Hot-Path Budget] in {@link CompactRegionOps}. Production deltas
 * under test:
 *
 * <ul>
 *   <li>{@link CompactRegion#allocatorBytes}: the size query rides a direct multiply under the
 *       monitor instead of materializing an accounting record (one allocation removed per {@code
 *       compactSize#}).</li>
 *   <li>{@link CompactRegionOps#normalizeSize}: the single-pass normalization twin of {@code
 *       compactNew#}/{@code compactResize#}; the zero-block message construction lives out of line
 *       in {@code refuseZeroBlock}.</li>
 *   <li>{@code CompactBlockAccounting.appended}: the single-pass append twin of {@code resize} and
 *       {@code autoAppend}; one validation and one megablock query instead of re-validating and
 *       re-inflating in {@code allocatedGroupBlocks} plus {@code inventoryBlocks} separately.</li>
 *   <li>{@link CompactRegion#notifyResized}: the listener snapshot is skipped when no listener is
 *       registered (no {@code ArrayList} copy on listener-less resizes); the copy-entry flag
 *       refusal lives out of line in {@link CompactGraphOps#faultUnknownFlags}.</li>
 * </ul>
 *
 * <p>Covers the mandatory INV-QUAL-007 {@code +} / {@code -} / regression test triad in one file:
 *
 * <ul>
 *   <li>regression: the {@code b3-refl-*} legs pin the new entries (absent pre-fix), and the
 *       {@code b3-code-*} legs pin the single-pass delegation, the allocation-free size shape, the
 *       outlined flag refusal, the listener fast path and the 325B budget at the bytecode level
 *       (pre-fix sources duplicate the normalization, allocate per size query, concatenate in the
 *       copy entry and snapshot unconditionally, so they fail these legs first and pass
 *       after).</li>
 *   <li>positive (+): the pinned empty-region chain, allocator-not-used reporting, unsigned
 *       wrap/clamp, scripted helper agreement, sharing/cycle/static copy behavior, autogrow
 *       placement, warm ns/op timings, and the zero-allocation size path plus the
 *       single-reservation steady-state resize path.</li>
 *   <li>negative (-): null/foreign carriers, zero-block edges, unknown flag bits, null regions,
 *       unevaluated thunks, double attach, and malformed accounting inputs all fail closed
 *       deterministically with the exact historical diagnostics.</li>
 * </ul>
 *
 * <p>Run in default JIT mode and additionally under {@code -Xint -Xverify:all}, {@code
 * -XX:TieredStopAtLevel=1} and {@code -XX:+UseCompactObjectHeaders}; every leg is mode-aware and
 * the tally line must match in all four modes.
 */
public final class PerfCompactRegionB3Check {
  private PerfCompactRegionB3Check() {}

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

  /**
   * Cold methods exempt from the 325B per-call budget, with the reason each never runs on the hot
   * path (refusal/message construction, one-time publication checks, listener-snapshot details).
   */
  private static final Set<String> COLD_REGION = Set.of("<init>", "requirePublication",
      "requireAppendable", "requireGrowthAppendable");

  private static final Set<String> COLD_OPS = Set.of("<init>", "refuseReservation",
      "refuseZeroBlock", "refuseCarrier");

  private static final Set<String> COLD_GRAPH = Set.of("<init>", "faultNull", "faultUnknownFlags");

  private static final Set<String> COLD_ACCT = Set.of("<init>", "requireRoundable",
      "requireAutoInputs", "requirePositiveBlocks");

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
          CompactRegion.class.getDeclaredMethod("allocatorBytes");
      check("b3-refl-size-path", m.getReturnType() == long.class);
    } catch (NoSuchMethodException e) {
      check("b3-refl-size-path", false, "missing direct allocator-bytes path");
    }
    try {
      java.lang.reflect.Method m = CompactRegionOps.class.getDeclaredMethod("normalizeSize",
          long.class, long.class, String.class);
      check("b3-refl-normalize-twin", Modifier.isPrivate(m.getModifiers()));
    } catch (NoSuchMethodException e) {
      check("b3-refl-normalize-twin", false, "missing single-pass normalization twin");
    }
    try {
      java.lang.reflect.Method m = CompactBlockAccounting.class.getDeclaredMethod("appended",
          CompactBlockAccounting.Region.class, long.class, long.class);
      check("b3-refl-appended", Modifier.isPrivate(m.getModifiers()));
    } catch (NoSuchMethodException e) {
      check("b3-refl-appended", false, "missing single-pass append twin");
    }
    try {
      java.lang.reflect.Method m =
          CompactGraphOps.class.getDeclaredMethod("faultUnknownFlags", Fiber.class, int.class);
      check("b3-refl-copy-flags", Modifier.isPrivate(m.getModifiers()));
    } catch (NoSuchMethodException e) {
      check("b3-refl-copy-flags", false, "missing outlined copy flag refusal");
    }
    boolean cold = true;
    for (String name : new String[] {"requirePublication", "requireAppendable",
        "requireGrowthAppendable"}) {
      try {
        CompactRegion.class.getDeclaredMethod(name,
            name.equals("requirePublication")
                ? new Class<?>[] {byte[].class, CompactBlockAccounting.Region.class}
                : name.equals("requireAppendable")
                    ? new Class<?>[] {byte[].class, long.class, long.class, long.class}
                    : new Class<?>[] {byte[].class, long.class, long.class});
      } catch (NoSuchMethodException e) {
        cold = false;
      }
    }
    for (String name : new String[] {"requireRoundable", "requireAutoInputs",
        "requirePositiveBlocks"}) {
      try {
        if (name.equals("requireRoundable")) {
          CompactBlockAccounting.class.getDeclaredMethod(name, long.class);
        } else if (name.equals("requireAutoInputs")) {
          CompactBlockAccounting.class.getDeclaredMethod(name, long.class, long.class);
        } else {
          CompactBlockAccounting.class.getDeclaredMethod(name, long.class);
        }
      } catch (NoSuchMethodException e) {
        cold = false;
      }
    }
    for (String name : new String[] {"refuseReservation", "refuseZeroBlock", "refuseCarrier"}) {
      try {
        if (name.equals("refuseReservation")) {
          CompactRegionOps.class.getDeclaredMethod(name, String.class, long.class);
        } else if (name.equals("refuseZeroBlock")) {
          CompactRegionOps.class.getDeclaredMethod(name, String.class, long.class);
        } else {
          CompactRegionOps.class.getDeclaredMethod(name, String.class, Object.class);
        }
      } catch (NoSuchMethodException e) {
        cold = false;
      }
    }
    checkQuiet("b3-refl-cold-outlined", cold, "a cold refusal/validation helper is missing");
  }

  // ------------------------------------------------- regression: code shapes

  private static void regressionCodeShapes() throws Exception {
    boolean sizeDirect = countInvokes(CompactRegionOps.class, "size",
            Opcode.INVOKEVIRTUAL, "ghcjvm/rts/CompactRegion", "allocatorBytes")
        == 1
        && countInvokes(CompactRegionOps.class, "size",
            Opcode.INVOKEVIRTUAL, "ghcjvm/rts/CompactRegion", "accounting")
        == 0;
    checkQuiet("b3-code-size-shape", sizeDirect,
        "size must ride allocatorBytes with no accounting record");
    boolean twins = countInvokes(CompactRegionOps.class, "normalizeNewSize",
            Opcode.INVOKESTATIC, "ghcjvm/rts/CompactRegionOps", "normalizeSize")
        == 1
        && countInvokes(CompactRegionOps.class, "normalizeResizeSize",
            Opcode.INVOKESTATIC, "ghcjvm/rts/CompactRegionOps", "normalizeSize")
        == 1
        && countInvokes(CompactRegionOps.class, "normalizeSize",
            Opcode.INVOKESTATIC, "ghcjvm/rts/CompactRegionOps", "refuseZeroBlock")
        == 1;
    checkQuiet("b3-code-normalize-twins", twins,
        "both normalization entries must delegate to the single-pass twin");
    boolean singlePass = countInvokes(CompactBlockAccounting.class, "appended",
            Opcode.INVOKESTATIC, "ghcjvm/rts/CompactBlockAccounting", "mblocksForBlocks")
        == 1
        && countInvokes(CompactBlockAccounting.class, "appended",
            Opcode.INVOKESTATIC, "ghcjvm/rts/CompactBlockAccounting", "allocatedGroupBlocks")
        == 0
        && countInvokes(CompactBlockAccounting.class, "appended",
            Opcode.INVOKESTATIC, "ghcjvm/rts/CompactBlockAccounting", "inventoryBlocks")
        == 0
        && countInvokes(CompactBlockAccounting.class, "resize",
            Opcode.INVOKESTATIC, "ghcjvm/rts/CompactBlockAccounting", "allocatedGroupBlocks")
        == 0
        && countInvokes(CompactBlockAccounting.class, "autoAppend",
            Opcode.INVOKESTATIC, "ghcjvm/rts/CompactBlockAccounting", "inventoryBlocks")
        == 0;
    checkQuiet("b3-code-appended-single-pass", singlePass,
        "resize/autoAppend must share one validation and one megablock query");
    boolean flagsOutlined = countInvokes(CompactGraphOps.class, "copyInto",
            Opcode.INVOKESTATIC, "ghcjvm/rts/CompactGraphOps", "faultUnknownFlags")
        == 1
        && countOpcode(CompactGraphOps.class, "copyInto", Opcode.INVOKEDYNAMIC)
        == 0;
    checkQuiet("b3-code-copy-flags-outlined", flagsOutlined,
        "copyInto must outline the flag refusal with no hot string concatenation");
    boolean notifyFast = countInvokes(CompactRegion.class, "notifyResized",
            Opcode.INVOKEVIRTUAL, "java/util/ArrayList", "isEmpty")
        == 1;
    checkQuiet("b3-code-notify-fastpath", notifyFast,
        "notifyResized must skip the listener snapshot when no listener is registered");
    budgetSweep(CompactRegion.class, COLD_REGION, "region");
    budgetSweep(CompactRegionOps.class, COLD_OPS, "ops");
    budgetSweep(CompactGraphOps.class, COLD_GRAPH, "graph");
    budgetSweep(CompactBlockAccounting.class, COLD_ACCT, "acct");
  }

  // ------------------------------------------------- positive: regions

  private static Fiber fiber() {
    return new Fiber(1000, 1000, false);
  }

  private static void regionLegs() {
    Object region = CompactRegionOps.newRegion(0);
    eq("b3-new0", CompactRegionOps.size(region), 4096L);
    CompactRegionOps.resize(region, 0);
    eq("b3-resize0", CompactRegionOps.size(region), 8192L);
    CompactRegionOps.resize(region, 0);
    eq("b3-resize0-again", CompactRegionOps.size(region), 12288L);
    boolean distinct = true;
    CompactRegion carrier = null;
    if (region instanceof CompactRegion c) {
      carrier = c;
      distinct = c.groupCount() == 3 && c.ownedBytes() == 12288L
          && c.reservation(0) != c.reservation(1) && c.reservation(1) != c.reservation(2);
    } else {
      distinct = false;
    }
    check("b3-size-allocator", distinct && carrier != null);
    eq("b3-new-exact-fill", CompactRegionOps.size(CompactRegionOps.newRegion(3992)), 4096L);
    eq("b3-new-exact-fill-plus1", CompactRegionOps.size(CompactRegionOps.newRegion(3993)), 8192L);
    Object big = CompactRegionOps.newRegion(10_000_000);
    eq("b3-clamp-new", CompactRegionOps.size(big), 1032192L);
    Object wrap = CompactRegionOps.newRegion(-1L);
    eq("b3-wrap-new", CompactRegionOps.size(wrap), 4096L);
    Object clampMax = CompactRegionOps.newRegion(Long.MAX_VALUE);
    eq("b3-clamp-max", CompactRegionOps.size(clampMax), 1032192L);
    Object rw = CompactRegionOps.newRegion(0);
    CompactRegionOps.resize(rw, -1L);
    eq("b3-wrap-resize", CompactRegionOps.size(rw), 8192L);
    Object shrink = CompactRegionOps.newRegion(10_000_000);
    CompactRegionOps.resize(shrink, 0);
    eq("b3-shrink-appends", CompactRegionOps.size(shrink), 1036288L);
  }

  private static void accountingLegs() {
    Object scripted = CompactRegionOps.newRegion(3993);
    CompactBlockAccounting.Region expect = CompactBlockAccounting.newRegion(3993);
    long[] script = {4073, 10_000_000, 0, 100};
    for (long requested : script) {
      CompactRegionOps.resize(scripted, requested);
      expect = CompactBlockAccounting.resize(expect, requested);
    }
    boolean agreed = false;
    if (scripted instanceof CompactRegion c) {
      agreed = c.accounting().equals(expect)
          && CompactRegionOps.size(scripted) == expect.totalGroupAllocatorBytes()
          && c.groupCount() == 1 + script.length;
    }
    check("b3-accounting-parity", agreed);
    CompactBlockAccounting.Region zero = CompactBlockAccounting.newRegion(0);
    CompactBlockAccounting.Region grown = CompactBlockAccounting.resize(zero, 4073);
    check("b3-accounting-grow", grown.totalGroupBlocks() == 3L
        && grown.totalInventoryBlocks() == 3L && grown.totalGroupAllocatorBytes() == 12288L);
    CompactBlockAccounting.Region autoSmall = CompactBlockAccounting.autoAppend(zero, 1000);
    check("b3-accounting-auto-small", autoSmall.totalGroupBlocks() == 3L
        && autoSmall.totalInventoryBlocks() == 3L && autoSmall.autoBlockWords() == 512L);
    CompactBlockAccounting.Region autoLarge = CompactBlockAccounting.autoAppend(zero, 200000);
    check("b3-accounting-auto-large", autoLarge.totalGroupBlocks() == 509L
        && autoLarge.totalInventoryBlocks() == 505L && autoLarge.autoBlockWords() == 512L);
    eq("b3-mblocks-small", CompactBlockAccounting.mblocksForBlocks(252), 1L);
    eq("b3-allocated-inflates", CompactBlockAccounting.allocatedGroupBlocks(253), 508L);
    eq("b3-inventory-inflates", CompactBlockAccounting.inventoryBlocks(253), 504L);
  }

  // ------------------------------------------------- positive: copies

  private static final Info LEAF =
      Info.constructor("B3.Leaf", 1, new byte[] {Abi.REP_INT}, new String[] {"int"});
  private static final Info PAIR = Info.constructor("B3.Pair", 1,
      new byte[] {Abi.REP_REF, Abi.REP_REF}, new String[] {"lifted", "lifted"});
  private static final Info NODE = Info.constructor(
      "B3.Node", 1, new byte[] {Abi.REP_REF}, new String[] {"lifted"});
  private static final Info UNIT =
      Info.constructor("B3.Unit", 1, new byte[0], new String[0]);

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
      throw new AssertionError("PerfCompactRegionB3Check: thunk entered");
    }

    @Override
    public Info info(int label) {
      throw new AssertionError("PerfCompactRegionB3Check: thunk info read");
    }
  }

  private static Thunk thunk(String name) {
    return new Thunk(Info.thunk(new NeverEntered(), 0, name), new long[0], new Object[0]);
  }

  private static void copyLegs() {
    Object region = CompactRegionOps.newRegion(0);
    new CompactGraphStorage(region);
    Con shared = leaf(11);
    Con root = pair(pair(shared, leaf(1)), pair(shared, leaf(2)));
    Fiber f = fiber();
    int status = CompactGraphOps.copyInto(f, region, root, CompactGraphOps.FLAG_SHARING);
    boolean sharing = status == Abi.RETURN && f.r[0] instanceof Con.R2 top
        && top.r0 instanceof Con.R2 left && top.r1 instanceof Con.R2 right
        && left.r0 == right.r0 && left.r0 != shared
        && CompactGraphOps.regionOf(f.r[0]) == region
        && CompactGraphOps.regionOf(shared) == null;
    check("b3-copy-sharing", sharing);
    Object plain = CompactRegionOps.newRegion(0);
    new CompactGraphStorage(plain);
    Fiber g = fiber();
    int dup = CompactGraphOps.copyInto(g, plain, root, 0);
    boolean duplicated = dup == Abi.RETURN && g.r[0] instanceof Con.R2 top2
        && top2.r0 instanceof Con.R2 left2 && top2.r1 instanceof Con.R2 right2
        && left2.r0 != right2.r0;
    check("b3-copy-no-sharing", duplicated);
    Object cycled = CompactRegionOps.newRegion(0);
    new CompactGraphStorage(cycled);
    Thunk back = Thunk.linkHolder();
    Con self = Con.make(NODE, new long[0], new Object[] {back});
    back.publish(self);
    Fiber h = fiber();
    int cyc = CompactGraphOps.copyInto(h, cycled, self, CompactGraphOps.FLAG_SHARING);
    boolean cycle = cyc == Abi.RETURN && h.r[0] instanceof Con.R1 copy
        && Thunk.derefLinkHolder(copy.r0) == copy
        && CompactGraphOps.regionOf(copy) == cycled;
    check("b3-copy-cycle", cycle);
    Object div = CompactRegionOps.newRegion(0);
    CompactGraphStorage divStorage = new CompactGraphStorage(div);
    Thunk toB = Thunk.linkHolder();
    Thunk toA = Thunk.linkHolder();
    Con a = Con.make(NODE, new long[0], new Object[] {toB});
    Con b = Con.make(NODE, new long[0], new Object[] {toA});
    toB.publish(b);
    toA.publish(a);
    Fiber d = fiber();
    int divStatus = CompactGraphOps.copyInto(d, div, a, 0);
    check("b3-copy-diverge", divStatus == Abi.FAULT
        && d.faultMessage() != null && d.faultMessage().contains("cycle")
        && d.r[0] == null && divStorage.usedWords() == 0);
    Object statik = CompactRegionOps.newRegion(0);
    CompactGraphStorage statikStorage = new CompactGraphStorage(statik);
    Con scalar = leaf(7);
    scalar.markGuestStatic();
    Fiber s = fiber();
    int elided = CompactGraphOps.copyInto(s, statik, scalar, CompactGraphOps.FLAG_SHARING);
    check("b3-copy-static-elision", elided == Abi.RETURN && s.r[0] == scalar
        && CompactGraphOps.regionOf(scalar) == null && statikStorage.usedWords() == 0);
    Object grown = CompactRegionOps.newRegion(0);
    CompactGraphStorage grownStorage = new CompactGraphStorage(grown);
    Fiber gf = fiber();
    int grew = CompactGraphOps.copyInto(gf, grown, chain(300, unit()),
        CompactGraphOps.FLAG_SHARING);
    check("b3-copy-growth", grew == Abi.RETURN
        && CompactRegionOps.size(grown) == 8192 && grownStorage.capacityWords() == 1024
        && walkChain(gf.r[0]) == 300);
  }

  // ------------------------------------------------- positive: perf + allocation

  private static final com.sun.management.ThreadMXBean THREAD_MX =
      (com.sun.management.ThreadMXBean) ManagementFactory.getThreadMXBean();

  private static long allocatedBytes() {
    return THREAD_MX.getThreadAllocatedBytes(Thread.currentThread().threadId());
  }

  private static void perfLegs() {
    Object region = CompactRegionOps.newRegion(0);
    for (int i = 0; i < 2000; i++) {
      CompactRegionOps.size(region);
    }
    long t0 = System.nanoTime();
    int sizeRounds = LOW_TIER ? 2000 : 20000;
    for (int i = 0; i < sizeRounds; i++) {
      if (CompactRegionOps.size(region) != 4096L) {
        throw new AssertionError("size moved under load");
      }
    }
    long sizeNs = (System.nanoTime() - t0) / sizeRounds;
    System.out.println("ok b3-perf-size-ns " + sizeNs);
    checks++;
    check("b3-perf-size", sizeNs < 100_000, "size " + sizeNs + "ns/op over budget");
    Object fresh = CompactRegionOps.newRegion(0);
    for (int i = 0; i < 50; i++) {
      CompactRegionOps.resize(fresh, 0);
    }
    t0 = System.nanoTime();
    int pairRounds = LOW_TIER ? 100 : 500;
    for (int i = 0; i < pairRounds; i++) {
      Object r = CompactRegionOps.newRegion(0);
      CompactRegionOps.resize(r, 0);
      if (CompactRegionOps.size(r) != 8192L) {
        throw new AssertionError("pair moved under load");
      }
    }
    long pairNs = (System.nanoTime() - t0) / pairRounds;
    System.out.println("ok b3-perf-new-resize-ns " + pairNs);
    checks++;
    check("b3-perf-new-resize", pairNs < 2_000_000,
        "new+resize " + pairNs + "ns/op over budget");
    Object cregion = CompactRegionOps.newRegion(160000);
    new CompactGraphStorage(cregion);
    Con deep = chain(500, unit());
    for (int i = 0; i < 3; i++) {
      Fiber w = fiber();
      if (CompactGraphOps.copyInto(w, cregion, deep, CompactGraphOps.FLAG_SHARING)
          != Abi.RETURN) {
        throw new AssertionError("copy warmup failed");
      }
    }
    t0 = System.nanoTime();
    int copyRounds = LOW_TIER ? 3 : 10;
    for (int i = 0; i < copyRounds; i++) {
      Fiber w = fiber();
      if (CompactGraphOps.copyInto(w, cregion, deep, CompactGraphOps.FLAG_SHARING)
          != Abi.RETURN) {
        throw new AssertionError("copy moved under load");
      }
    }
    long copyNs = (System.nanoTime() - t0) / copyRounds;
    System.out.println("ok b3-perf-copy-ns " + copyNs);
    checks++;
    check("b3-perf-copy", copyNs < 500_000_000, "copy " + copyNs + "ns/op over budget");
  }

  private static void allocLegs() {
    if (!THREAD_MX.isThreadAllocatedMemorySupported()) {
      check("b3-alloc-supported", false, "thread allocated memory unsupported");
      return;
    }
    allocatedBytes();
    Object region = CompactRegionOps.newRegion(0);
    for (int i = 0; i < 2000; i++) {
      CompactRegionOps.size(region);
    }
    long t0 = allocatedBytes();
    for (int i = 0; i < 10000; i++) {
      if (CompactRegionOps.size(region) != 4096L) {
        throw new AssertionError("size moved under alloc probe");
      }
    }
    long sizeDelta = allocatedBytes() - t0;
    check("b3-alloc-size-clean", sizeDelta == 0, "size allocated " + sizeDelta + "B");
    Object steady = CompactRegionOps.newRegion(0);
    for (int i = 0; i < 400; i++) {
      CompactRegionOps.resize(steady, 0);
    }
    byte[] probe = new byte[4096];
    long r0 = allocatedBytes();
    probe = new byte[4096];
    long refUnit = allocatedBytes() - r0;
    if (probe.length != 4096) {
      throw new AssertionError("probe lost");
    }
    long s0 = allocatedBytes();
    CompactRegionOps.resize(steady, 0);
    long gotUnit = allocatedBytes() - s0;
    check("b3-alloc-resize-clean", gotUnit == refUnit,
        "steady resize allocated " + gotUnit + "B vs single-reservation " + refUnit + "B");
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

  private static void negativeLegs() {
    refuses("b3-neg-null-carrier", IllegalStateException.class,
        () -> CompactRegionOps.size(null), "non-CompactRegion");
    refuses("b3-neg-foreign-carrier", IllegalStateException.class,
        () -> CompactRegionOps.size(new Object()), "non-CompactRegion");
    refuses("b3-neg-resize-foreign", IllegalStateException.class,
        () -> CompactRegionOps.resize("compact", 0), "non-CompactRegion");
    refuses("b3-neg-zero-block-new-lo", IllegalStateException.class,
        () -> CompactRegionOps.newRegion(-4199L), "zero-block");
    refuses("b3-neg-zero-block-new-hi", IllegalStateException.class,
        () -> CompactRegionOps.newRegion(-104L), "zero-block");
    Object zeroResize = CompactRegionOps.newRegion(0);
    refuses("b3-neg-zero-block-resize-lo", IllegalStateException.class,
        () -> CompactRegionOps.resize(zeroResize, -4119L), "zero-block");
    refuses("b3-neg-zero-block-resize-hi", IllegalStateException.class,
        () -> CompactRegionOps.resize(zeroResize, -24L), "zero-block");
    check("b3-neg-failed-resize-unchanged",
        CompactRegionOps.size(zeroResize) == 4096L);
    Object flagRegion = CompactRegionOps.newRegion(0);
    new CompactGraphStorage(flagRegion);
    Fiber f = fiber();
    int badFlags = CompactGraphOps.copyInto(f, flagRegion, leaf(1), 2);
    check("b3-neg-unknown-flags", badFlags == Abi.FAULT
        && f.faultMessage() != null && f.faultMessage().contains("unknown flag bits")
        && f.r[0] == null);
    Fiber n = fiber();
    int nullRegion = CompactGraphOps.copyInto(n, null, leaf(1), CompactGraphOps.FLAG_SHARING);
    check("b3-neg-null-region", nullRegion == Abi.FAULT
        && n.faultMessage() != null && n.faultMessage().contains("null region")
        && n.r[0] == null);
    Object thunkRegion = CompactRegionOps.newRegion(0);
    new CompactGraphStorage(thunkRegion);
    Fiber t = fiber();
    int thunked = CompactGraphOps.copyInto(t, thunkRegion, thunk("B3.doomed"),
        CompactGraphOps.FLAG_SHARING);
    check("b3-neg-thunk", thunked == Abi.FAULT
        && t.faultMessage() != null && t.faultMessage().contains("thunk")
        && t.r[0] == null);
    Object attached = CompactRegionOps.newRegion(0);
    new CompactGraphStorage(attached);
    boolean doubleAttach = false;
    try {
      new CompactGraphStorage(attached);
    } catch (IllegalStateException e) {
      doubleAttach = e.getMessage() != null && e.getMessage().contains("attach once");
    }
    check("b3-neg-double-attach", doubleAttach);
    refuses("b3-neg-auto-unaligned", IllegalArgumentException.class,
        () -> CompactBlockAccounting.autoNextAlignedBytes(1, 0), "block-aligned");
    refuses("b3-neg-auto-negative", IllegalArgumentException.class,
        () -> CompactBlockAccounting.autoNextAlignedBytes(0, -1), "negative");
    refuses("b3-neg-mblocks-zero", IllegalArgumentException.class,
        () -> CompactBlockAccounting.mblocksForBlocks(0), "zero blocks");
    refuses("b3-neg-mblocks-heap", ArithmeticException.class,
        () -> CompactBlockAccounting.mblocksForBlocks(2147483647L), "heap overflow");
    refuses("b3-neg-region-unaligned", IllegalArgumentException.class,
        () -> new CompactBlockAccounting.Region(0, 0, 1), "block-aligned");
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
      regionLegs();
    } catch (Throwable t) {
      check("b3-region-ran", false, t.toString());
    }
    try {
      accountingLegs();
    } catch (Throwable t) {
      check("b3-acct-ran", false, t.toString());
    }
    try {
      copyLegs();
    } catch (Throwable t) {
      check("b3-copy-ran", false, t.toString());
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
      System.out.println("ok perf-compact-region-b3-triad (" + checks + " checks)");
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
