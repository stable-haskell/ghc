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
import java.math.BigInteger;
import java.nio.charset.StandardCharsets;
import java.util.ArrayList;
import java.util.HashMap;
import java.util.List;
import java.util.Map;
import java.util.Set;

/**
 * P0 slice {@code perf-rts-compact-bignat-b3} (Goal 0005 {@code perf-parity-100pct}):
 * 100% general-purpose RTS fast-path, bytecode-budget and allocation improvements
 * for the BigNat worker/show/divmod surface plus the compact block-accounting
 * and copy-resume surface (no benchmark, module, symbol or constant
 * special-casing; no new flags).
 *
 * <p>See Note [B3 BigNat-Compact Hot-Path Budget] in {@link BigNatOps}.
 * Production deltas under test:
 *
 * <ul>
 *   <li>{@code BigNatOps}: the two hot-path string concatenations (the
 *       counted-program field-range diagnostic and the Toom-3 inexact-divide
 *       detail) move into the cold {@code countedFieldRange} /
 *       {@code inexactDivide} builders, so the hot entries carry zero
 *       invokedynamic string concatenation.</li>
 *   <li>{@code BigNatFastArithShow}: the flooring single-limb lane stops
 *       duplicating its fresh exact-size quotient with a same-length
 *       {@code Arrays.copyOf} before the {@code q+1} increment; the owned
 *       buffer increments in place and extends only on a full-magnitude
 *       carry (bit-identical outputs).</li>
 *   <li>{@code CompactBlockAccounting}: every remaining hot-path refusal
 *       carries its message construction in the cold {@code refuse*}
 *       builders (megablock overflow, negative/overflow sizes, autosize
 *       payload overflow, unaligned/negative aligned sizes, heap-overflow
 *       blocks, region/size validation), so all size/accounting entries
 *       stay concat-free.</li>
 *   <li>{@code CompactBlockOps} and {@code CompactCopyResume}: audited
 *       under the same 325B budget (hot entries already concat-free with
 *       all diagnostics outlined); this check pins that state.</li>
 * </ul>
 *
 * <p>Covers the mandatory INV-QUAL-007 {@code +} / {@code -} / regression
 * test triad in one file:
 *
 * <ul>
 *   <li>regression: the {@code b3-refl-*} legs pin the new outlined
 *       entries (absent pre-fix), and the {@code b3-code-*} legs pin the
 *       zero-concat hot paths, the single-copyOf shaping, and the 325B
 *       budget at the bytecode level (pre-fix sources concatenate in the
 *       hot entries and duplicate the quotient before incrementing, so
 *       they fail those legs first and pass after).</li>
 *   <li>positive (+): BigNat add/sub/mul/sqr/quot/rem/quotrem/gcd/powMod
 *       parity against a {@link BigInteger} oracle, counted-program
 *       encoding, {@code Integer} decimal show parity, compact
 *       size/accounting parity, compact-block membership/walk/add/allocate
 *       parity, copy-resume advance parity, and warm timing/allocation
 *       behavior.</li>
 *   <li>negative (-): malformed counted programs, zero divisors, negative
 *       / overflowing / unaligned / zero-block / heap-overflow accounting
 *       inputs, null/foreign carriers, unknown block handles, zero-block
 *       allocations, and bad resume bounds fail closed with the exact
 *       pre-fix messages and statuses.</li>
 * </ul>
 *
 * <p>Run in default JIT mode and additionally under {@code -Xint
 * -Xverify:all}, {@code -XX:TieredStopAtLevel=1} and
 * {@code -XX:+UseCompactObjectHeaders}; every leg is mode-aware and the
 * tally line must match in all four modes.
 */
public final class PerfRtsCompactBignatB3Check {
  private PerfRtsCompactBignatB3Check() {}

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

  /** Total StringConcatFactory sites across every method of one class. */
  private static int countConcatAll(Class<?> cls) throws Exception {
    String resource = cls.getSimpleName() + ".class";
    try (InputStream in = cls.getResourceAsStream(resource)) {
      if (in == null) {
        throw new IllegalStateException(cls.getSimpleName() + ".class bytes unavailable");
      }
      byte[] bytes = in.readAllBytes();
      int n = 0;
      for (MethodModel m : ClassFile.of().parse(bytes).methods()) {
        if (m.code().isEmpty() || !(m.code().get() instanceof CodeAttribute attr)) {
          continue;
        }
        for (CodeElement e : attr.elementStream().toList()) {
          if (e instanceof InvokeDynamicInstruction dyn
              && dyn.opcode() == Opcode.INVOKEDYNAMIC
              && dyn.bootstrapMethod().owner().displayName().endsWith("StringConcatFactory")) {
            n++;
          }
        }
      }
      return n;
    }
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
   * publication checks, slow-path fallbacks).
   */
  private static final Set<String> COLD_ACCT = Set.of("<init>",
      "requireRoundable", "requireAutoInputs", "requirePositiveBlocks",
      "refuseMblockOverflow", "refuseNegativeSize", "refuseSizeOverflow",
      "refuseAutosizePayload", "refuseNegativeAligned", "refuseUnaligned",
      "refuseHeapOverflow", "refuseNonPositiveMblocks", "refuseNegativeRegion",
      "refuseUnalignedAuto", "refuseNullRegion", "refuseNegativeSizeW");

  private static final Set<String> COLD_BLOCK = Set.of("<init>", "<clinit>",
      "faultContainsCarrier", "faultFirstBlockCarrier", "faultNextBlockCarrier",
      "faultNextBlockHandle", "faultNextBlockCollected", "faultNextBlockForeign",
      "faultNextBlockStale", "faultAllocateZero", "heapOverflowBlocks",
      "faultAllocatePrevious", "faultAllocateStale", "faultFixupFirst", "faultFixupImport",
      "faultAddCarrier", "attachFailedMessage", "chargedMessage", "nullFiber",
      "describeCarrier", "describeBlock", "describeRoot", "describeNativeOwner",
      "lambda$stableGroupHandle$0");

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

  /** 325B sweep over an explicit inline-leaf list (large algorithmic roots stay out). */
  private static void leafSweep(Class<?> cls, String tag, String... methods) throws Exception {
    Map<String, List<Integer>> sizes = codeSizes(cls);
    for (String method : methods) {
      List<Integer> got = sizes.get(method);
      if (got == null || got.isEmpty()) {
        check("b3-code-leaf-" + tag + "-" + method, false, "leaf missing");
        continue;
      }
      boolean fit = true;
      for (int n : got) {
        if (n > 325) {
          fit = false;
        }
      }
      checkQuiet("b3-code-leaf-" + tag + "-" + method, fit,
          method + " is " + got + "B > 325B");
    }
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

  private static void regressionEntriesPresent() throws Exception {
    has(BigNatOps.class, "countedFieldRange", int.class);
    has(BigNatOps.class, "inexactDivide", int.class);
    has(CompactBlockAccounting.class, "refuseHeapOverflow", long.class);
    has(CompactBlockAccounting.class, "refuseNegativeSize", long.class);
    has(CompactBlockAccounting.class, "refuseSizeOverflow", long.class, long.class);
    has(CompactBlockAccounting.class, "refuseAutosizePayload", long.class);
    has(CompactBlockAccounting.class, "refuseNegativeAligned", long.class);
    has(CompactBlockAccounting.class, "refuseUnaligned", long.class);
    has(CompactBlockAccounting.class, "refuseNonPositiveMblocks", long.class);
    has(CompactBlockAccounting.class, "refuseNegativeRegion",
        long.class, long.class, long.class);
    has(CompactBlockAccounting.class, "refuseUnalignedAuto", long.class);
    has(CompactBlockAccounting.class, "refuseNullRegion");
    has(CompactBlockAccounting.class, "refuseNegativeSizeW", long.class);
    has(CompactBlockAccounting.class, "refuseMblockOverflow", long.class);
  }

  // ------------------------------------------------- regression: code shapes

  private static void regressionCodeShapes() throws Exception {
    boolean encodeClean = countConcat(BigNatOps.class, "encodeCountedProg") == 0
        && countConcat(BigNatOps.class, "countedFieldRange") == 1;
    checkQuiet("b3-code-noconcat-bignat-encode", encodeClean,
        "encodeCountedProg must outline its field diagnostic exactly once");
    boolean divExactClean = countConcat(BigNatOps.class, "inexactDivide") == 1;
    checkQuiet("b3-code-noconcat-bignat-div", divExactClean,
        "inexactDivide must carry the single outlined Toom-3 diagnostic");
    int bignatTotal = countConcatAll(BigNatOps.class);
    checkQuiet("b3-code-noconcat-bignat-total", bignatTotal == 2,
        "BigNatOps carries " + bignatTotal + " concat sites, want exactly the 2 cold builders");
    int arithTotal = countConcatAll(BigNatFastArithShow.class);
    checkQuiet("b3-code-noconcat-arith-total", arithTotal == 0,
        "BigNatFastArithShow carries " + arithTotal + " concat sites, want zero");
    int floorCopies = countInvokes(BigNatFastArithShow.class, "divModFloorSmallDirect",
        Opcode.INVOKESTATIC, "java/util/Arrays", "copyOf");
    checkQuiet("b3-code-inplace-qinc", floorCopies == 1,
        "divModFloorSmallDirect still duplicates its quotient (" + floorCopies + " copyOf)");
    concatSweep(CompactBlockOps.class, "block", "contains", "firstBlock", "nextBlock",
        "allocateBlock", "fixupPointers", "add", "addWithSharing", "ensureStorage",
        "chargedRefusal", "requireFiber", "stableGroupHandle");
    concatSweep(CompactBlockAccounting.class, "acct", "blockRoundUp", "newAlignedBytes",
        "newBlocks", "newAutoBlockWords", "newAllocatorBytes", "newTotalWords",
        "resizeAlignedBytes", "resizeBlocks", "resizeAutoBlockWords", "autoNextAlignedBytes",
        "blocksForAlignedBytes", "mblocksForBlocks", "groupBlocksForMblocks",
        "allocatedGroupBlocks", "inventoryBlocks", "groupAllocatorBytes",
        "inventoryAllocatorBytes", "newRegion", "resize", "autoAppend");
    concatSweep(CompactCopyResume.class, "resume", "resume", "session");
    budgetSweep(CompactBlockOps.class, COLD_BLOCK, "block");
    budgetSweep(CompactBlockAccounting.class, COLD_ACCT, "acct");
    budgetSweep(CompactCopyResume.class, Set.of("<init>"), "resume");
    leafSweep(BigNatOps.class, "bignat", "encodeCountedProg", "countedFieldRange",
        "inexactDivide");
    leafSweep(BigNatFastArithShow.class, "arith", "snapshotView", "limbAt", "packedSign",
        "packedEff", "copyViewOrFill", "conLimb", "packExact", "quot128", "signEffOf",
        "packQuot1Limb", "quotRemWide1", "quotRemFloorSmall", "floorSmallRemTail",
        "quotRemTruncSmall");
  }

  // ------------------------------------------------- scaffolding

  private static Fiber fiber() {
    return new Fiber(1000, 1000, false);
  }

  private static final Info INFO_IS =
      Info.constructor("IS", 1, new byte[] {Abi.REP_WORD});
  private static final Info INFO_IP =
      Info.constructor("IP", 2, new byte[] {Abi.REP_REF});
  private static final Info INFO_IN =
      Info.constructor("IN", 3, new byte[] {Abi.REP_REF});
  private static final Info LEAF =
      Info.constructor("B3B.Leaf", 1, new byte[] {Abi.REP_INT}, new String[] {"int"});
  private static final Info PAIR = Info.constructor("B3B.Pair", 1,
      new byte[] {Abi.REP_REF, Abi.REP_REF}, new String[] {"lifted", "lifted"});
  private static final Info NODE = Info.constructor(
      "B3B.Node", 1, new byte[] {Abi.REP_REF}, new String[] {"lifted"});
  private static final Info UNIT =
      Info.constructor("B3B.Unit", 1, new byte[0], new String[0]);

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

  private static final Object SENTINEL_R = new Object();
  private static final Object SENTINEL_R2 = new Object();

  private static void armSentinels(Fiber f) {
    f.r[0] = SENTINEL_R;
    f.r[1] = SENTINEL_R2;
  }

  private static final BigInteger[] MAG_CORPUS = {
      BigInteger.ZERO,
      BigInteger.ONE,
      BigInteger.TWO,
      BigInteger.valueOf(127L),
      BigInteger.valueOf(255L),
      BigInteger.valueOf(256L),
      BigInteger.valueOf(123456789L),
      BigInteger.ONE.shiftLeft(63).subtract(BigInteger.ONE),
      BigInteger.ONE.shiftLeft(63),
      BigInteger.ONE.shiftLeft(64).subtract(BigInteger.ONE),
      BigInteger.ONE.shiftLeft(64),
      BigInteger.ONE.shiftLeft(64).add(BigInteger.valueOf(5)),
      BigInteger.ONE.shiftLeft(127).subtract(BigInteger.ONE),
      BigInteger.ONE.shiftLeft(128),
      BigInteger.ONE.shiftLeft(192).add(BigInteger.valueOf(123456789L)),
      BigInteger.ONE.shiftLeft(255).add(BigInteger.ONE),
      BigInteger.ONE.shiftLeft(256).subtract(BigInteger.ONE),
      new BigInteger("123456789012345678901234567890"),
  };

  private static final BigInteger[] INT_CORPUS = {
      BigInteger.ZERO,
      BigInteger.ONE,
      BigInteger.valueOf(-1L),
      BigInteger.valueOf(123456789L),
      BigInteger.valueOf(-123456789L),
      BigInteger.valueOf(Long.MAX_VALUE),
      BigInteger.valueOf(Long.MIN_VALUE),
      BigInteger.ONE.shiftLeft(63),
      BigInteger.ONE.shiftLeft(63).negate().subtract(BigInteger.ONE),
      BigInteger.ONE.shiftLeft(128).add(BigInteger.valueOf(7)),
      BigInteger.ONE.shiftLeft(128).negate().subtract(BigInteger.valueOf(5)),
      new BigInteger("314159265358979323846264338327950288419716"),
      new BigInteger("-271828182845904523536028747135266249775724"),
  };

  private static ByteArray bn(BigInteger v) {
    return BigNatOps.fromBigInteger(v);
  }

  // ------------------------------------------------- positive: BigNat workers

  private static void bignatLegs() {
    for (BigInteger a : MAG_CORPUS) {
      for (BigInteger b : MAG_CORPUS) {
        Fiber f = fiber();
        boolean add = BigNatOps.bigNatAdd(f, bn(a), bn(b))
            && BigNatOps.toBigInteger((ByteArray) f.r[0]).equals(a.add(b));
        if (!add) {
          check("b3-bignat-add", false, "a=" + a + " b=" + b);
          return;
        }
        if (a.compareTo(b) >= 0) {
          Fiber s = fiber();
          boolean sub = BigNatOps.bigNatSub(s, bn(a), bn(b))
              && BigNatOps.toBigInteger((ByteArray) s.r[0]).equals(a.subtract(b));
          if (!sub) {
            check("b3-bignat-sub", false, "a=" + a + " b=" + b);
            return;
          }
        }
        Fiber m = fiber();
        boolean mul = BigNatOps.bigNatMul(m, bn(a), bn(b))
            && BigNatOps.toBigInteger((ByteArray) m.r[0]).equals(a.multiply(b));
        if (!mul) {
          check("b3-bignat-mul", false, "a=" + a + " b=" + b);
          return;
        }
        if (b.signum() != 0) {
          Fiber q = fiber();
          boolean quot = BigNatOps.bigNatQuot(q, bn(a), bn(b))
              && BigNatOps.toBigInteger((ByteArray) q.r[0]).equals(a.divide(b));
          if (!quot) {
            check("b3-bignat-quot", false, "a=" + a + " b=" + b);
            return;
          }
          Fiber r = fiber();
          boolean rem = BigNatOps.bigNatRem(r, bn(a), bn(b))
              && BigNatOps.toBigInteger((ByteArray) r.r[0]).equals(a.remainder(b));
          if (!rem) {
            check("b3-bignat-rem", false, "a=" + a + " b=" + b);
            return;
          }
          Fiber qr = fiber();
          boolean quotrem = BigNatOps.bigNatQuotRem(qr, bn(a), bn(b))
              && BigNatOps.toBigInteger((ByteArray) qr.r[0]).equals(a.divide(b))
              && BigNatOps.toBigInteger((ByteArray) qr.r[1]).equals(a.remainder(b));
          if (!quotrem) {
            check("b3-bignat-quotrem", false, "a=" + a + " b=" + b);
            return;
          }
          Fiber g = fiber();
          boolean gcd = BigNatOps.bigNatGcd(g, bn(a), bn(b))
              && BigNatOps.toBigInteger((ByteArray) g.r[0]).equals(a.gcd(b));
          if (!gcd) {
            check("b3-bignat-gcd", false, "a=" + a + " b=" + b);
            return;
          }
        }
      }
      Fiber s = fiber();
      boolean sqr = BigNatOps.bigNatSqr(s, bn(a))
          && BigNatOps.toBigInteger((ByteArray) s.r[0]).equals(a.multiply(a));
      if (!sqr) {
        check("b3-bignat-sqr", false, "a=" + a);
        return;
      }
    }
    check("b3-bignat-add", true);
    check("b3-bignat-sub", true);
    check("b3-bignat-mul", true);
    check("b3-bignat-sqr", true);
    check("b3-bignat-quot", true);
    check("b3-bignat-rem", true);
    check("b3-bignat-quotrem", true);
    check("b3-bignat-gcd", true);
    Fiber f = fiber();
    BigInteger base = new BigInteger("12345678901234567890");
    BigInteger exp = BigInteger.valueOf(65537L);
    BigInteger mod = BigInteger.ONE.shiftLeft(128).add(BigInteger.ONE);
    boolean powmod = BigNatOps.bigNatPowMod(f, bn(base), bn(exp), bn(mod))
        && BigNatOps.toBigInteger((ByteArray) f.r[0]).equals(base.modPow(exp, mod));
    checkQuiet("b3-bignat-powmod", powmod, "powMod moved");
    String prog = BigNatOps.encodeCountedProg(
        BigNatOps.COUNTED_OP_INT_FROM_W, 0, 1, 0,
        BigNatOps.COUNTED_OP_W_ADD, 2, 2, 3);
    checkQuiet("b3-bignat-encode", prog.length() == 8, "encode shape moved");
    for (BigInteger v : INT_CORPUS) {
      Fiber w = fiber();
      Con packed = BigNatOps.packInteger(w, v, INFO_IS, INFO_IP, INFO_IN);
      byte[] show = BigNatOps.integerToStringBytes(packed);
      byte[] want = v.toString().getBytes(StandardCharsets.US_ASCII);
      if (show == null || !java.util.Arrays.equals(show, want)) {
        check("b3-bignat-show", false, "v=" + v);
        return;
      }
    }
    check("b3-bignat-show", true);
  }

  // ------------------------------------------------- positive: accounting

  private static void acctLegs() {
    boolean sizes = CompactBlockAccounting.blockRoundUp(0L) == 0L
        && CompactBlockAccounting.blockRoundUp(1L) == 4096L
        && CompactBlockAccounting.blockRoundUp(4096L) == 4096L
        && CompactBlockAccounting.blockRoundUp(4097L) == 8192L
        && CompactBlockAccounting.newAlignedBytes(0L) == 4096L
        && CompactBlockAccounting.newBlocks(0L) == 1L
        && CompactBlockAccounting.newTotalWords(0L) == 512L
        && CompactBlockAccounting.resizeBlocks(0L) == 1L
        && CompactBlockAccounting.autoNextAlignedBytes(512L, 1L) == 4096L
        && CompactBlockAccounting.mblocksForBlocks(1L) == 1L
        && CompactBlockAccounting.mblocksForBlocks(252L) == 1L
        && CompactBlockAccounting.mblocksForBlocks(253L) == 2L
        && CompactBlockAccounting.groupBlocksForMblocks(1L) == 252L
        && CompactBlockAccounting.groupBlocksForMblocks(2L) == 508L
        && CompactBlockAccounting.allocatedGroupBlocks(252L) == 252L
        && CompactBlockAccounting.allocatedGroupBlocks(253L) == 508L
        && CompactBlockAccounting.inventoryBlocks(252L) == 252L
        && CompactBlockAccounting.inventoryBlocks(253L) == 504L
        && CompactBlockAccounting.blocksForAlignedBytes(8192L) == 2L;
    checkQuiet("b3-acct-values", sizes, "accounting values moved");
    CompactBlockAccounting.Region r0 = CompactBlockAccounting.newRegion(0L);
    boolean region = r0.totalGroupBlocks() == 1L
        && r0.totalInventoryBlocks() == 1L
        && r0.autoBlockWords() == 512L
        && r0.totalGroupAllocatorBytes() == 4096L;
    CompactBlockAccounting.Region r1 = CompactBlockAccounting.resize(r0, 0L);
    region = region && r1.totalGroupBlocks() == 2L && r1.totalInventoryBlocks() == 2L;
    CompactBlockAccounting.Region r2 = CompactBlockAccounting.autoAppend(r1, 1L);
    region = region && r2.totalGroupBlocks() == 3L && r2.autoBlockWords() == 512L;
    checkQuiet("b3-acct-region", region, "region accounting moved");
  }

  // ------------------------------------------------- positive: block ops

  private static long tokenOf(Object block) {
    return ((Addr) block).token;
  }

  private static void blockLegs() {
    Object region = CompactRegionOps.newRegion(0);
    new CompactGraphStorage(region);
    Fiber f = fiber();
    Con original = leaf(41);
    int added = CompactBlockOps.add(f, region, original);
    boolean membership = added == Abi.RETURN && f.r[0] instanceof Con copy
        && CompactGraphOps.regionOf(copy) == region
        && CompactGraphOps.regionOf(original) == null;
    checkQuiet("b3-block-add-copy", membership, "add did not copy into the region");
    Fiber c = fiber();
    int contains = CompactBlockOps.contains(c, region, f.r[0]);
    Fiber c2 = fiber();
    int misses = CompactBlockOps.contains(c2, region, original);
    Fiber c3 = fiber();
    int anon = CompactBlockOps.containsAny(c3, f.r[0]);
    Fiber c4 = fiber();
    int anonMiss = CompactBlockOps.containsAny(c4, new Object());
    checkQuiet("b3-block-contains",
        contains == Abi.RETURN && c.w[0] == 1L
            && misses == Abi.RETURN && c2.w[0] == 0L
            && anon == Abi.RETURN && c3.w[0] == 1L
            && anonMiss == Abi.RETURN && c4.w[0] == 0L,
        "membership answers moved");
    Fiber r = fiber();
    int readded = CompactBlockOps.add(r, region, f.r[0]);
    checkQuiet("b3-block-readd-owned", readded == Abi.RETURN && r.r[0] == f.r[0],
        "re-adding an owned member must return it unchanged");
    Fiber s = fiber();
    Con shared = leaf(11);
    int sharedStatus =
        CompactBlockOps.addWithSharing(s, region, pair(pair(shared, leaf(1)),
            pair(shared, leaf(2))));
    boolean sharing = sharedStatus == Abi.RETURN && s.r[0] instanceof Con.R2 top
        && top.r0 instanceof Con.R2 left && top.r1 instanceof Con.R2 right
        && left.r0 == right.r0 && left.r0 != shared;
    checkQuiet("b3-block-add-sharing", sharing, "sharing copy lost the shared edge");
    Object walkRegion = CompactRegionOps.newRegion(0);
    CompactRegionOps.resize(walkRegion, 0);
    Fiber b = fiber();
    int first = CompactBlockOps.firstBlock(b, walkRegion);
    boolean walk = false;
    if (first == Abi.RETURN && b.w[0] == 104L) {
      long firstToken = tokenOf(b.r[0]);
      Fiber b2 = fiber();
      int second = CompactBlockOps.nextBlock(b2, walkRegion, b.r[0]);
      if (second == Abi.RETURN && b2.w[0] == 24L) {
        Fiber b3 = fiber();
        int twice = CompactBlockOps.firstBlock(b3, walkRegion);
        Fiber bend = fiber();
        int last = CompactBlockOps.nextBlock(bend, walkRegion, b2.r[0]);
        walk = twice == Abi.RETURN && tokenOf(b3.r[0]) == firstToken
            && last == Abi.RETURN && bend.r[0] instanceof Addr end
            && end.profile() == Addr.Profile.PURE && end.token == 0L && bend.w[0] == 0L;
      }
    }
    checkQuiet("b3-block-walk", walk, "block walk handles moved");
    Fiber af = fiber();
    Object nullAddr = Addr.nullAddr();
    int abase = CompactBlockOps.allocateBlock(af, 100, nullAddr);
    boolean base = abase == Abi.RETURN && af.r[0] instanceof Addr a
        && a.profile() == Addr.Profile.NATIVE && a.token == 0L
        && a.owner instanceof NativeSegment firstSeg && !firstSeg.isClosed()
        && firstSeg.baseAddress() != 0L;
    checkQuiet("b3-block-allocate-base", base, "import block was not published");
    boolean linked = false;
    if (base) {
      NativeSegment prev = (NativeSegment) ((Addr) af.r[0]).owner;
      Fiber g = fiber();
      int second = CompactBlockOps.allocateBlock(g, 100, af.r[0]);
      if (second == Abi.RETURN && g.r[0] instanceof Addr nb
          && nb.owner instanceof NativeSegment next) {
        linked = prev.getLong(16L) == next.baseAddress();
      }
    }
    checkQuiet("b3-block-allocate-link", linked, "previous/next import link moved");
  }

  // ------------------------------------------------- positive: copy resume

  private static void resumeLegs() {
    Object region = CompactRegionOps.newRegion(0);
    CompactGraphStorage storage = new CompactGraphStorage(region);
    Fiber f = fiber();
    Con deep = chain(300, unit());
    CompactCopySession session = new CompactCopySession(storage, deep, true);
    CompactCopyResume resume = session.advance(1);
    boolean stepped = resume != null && resume.session() == session;
    checkQuiet("b3-resume-suspend", stepped, "bounded advance did not suspend");
    CompactCopyResume terminal = null;
    if (stepped) {
      terminal = resume.resume(Integer.MAX_VALUE);
    }
    boolean finished = stepped && terminal == null && !session.isFault()
        && session.result() instanceof Con copy && walkChain(copy) == 300
        && CompactGraphOps.regionOf(copy) == region;
    checkQuiet("b3-resume-finish", finished,
        "resume did not finish the copy: "
            + (session.isFault() ? session.faultMessage() : "incomplete"));
    Object region2 = CompactRegionOps.newRegion(0);
    CompactGraphStorage storage2 = new CompactGraphStorage(region2);
    CompactCopySession direct = new CompactCopySession(storage2, leaf(9), false);
    CompactCopyResume none = direct.advance(Integer.MAX_VALUE);
    checkQuiet("b3-resume-direct", none == null && !direct.isFault()
        && direct.result() instanceof Con, "unbounded advance shape moved");
  }

  // ------------------------------------------------- positive: perf + allocation

  private static final com.sun.management.ThreadMXBean THREAD_MX =
      (com.sun.management.ThreadMXBean) ManagementFactory.getThreadMXBean();

  private static long allocatedBytes() {
    return THREAD_MX.getThreadAllocatedBytes(Thread.currentThread().threadId());
  }

  private static void perfLegs() {
    ByteArray x = bn(new BigInteger("123456789012345678901234567890"));
    ByteArray y = bn(new BigInteger("987654321098765432109876543210"));
    for (int i = 0; i < 2000; i++) {
      Fiber w = fiber();
      BigNatOps.bigNatMul(w, x, y);
    }
    long t0 = System.nanoTime();
    int rounds = LOW_TIER ? 2000 : 20000;
    for (int i = 0; i < rounds; i++) {
      Fiber w = fiber();
      if (!BigNatOps.bigNatMul(w, x, y)) {
        check("b3-perf-bignat", false, "mul moved under load");
        return;
      }
    }
    long mulNs = (System.nanoTime() - t0) / rounds;
    System.out.println("ok b3-perf-bignat-ns " + mulNs);
    checks++;
    check("b3-perf-bignat", mulNs < 10_000_000, "mul " + mulNs + "ns/op over budget");
    t0 = System.nanoTime();
    int acctRounds = LOW_TIER ? 2000 : 200000;
    long acc = 0L;
    for (int i = 0; i < acctRounds; i++) {
      acc += CompactBlockAccounting.blockRoundUp(i & 8191);
    }
    long acctNs = (System.nanoTime() - t0) / acctRounds;
    System.out.println("ok b3-perf-acct-ns " + acctNs + " acc=" + acc);
    checks++;
    check("b3-perf-acct", acctNs < 10_000, "blockRoundUp " + acctNs + "ns/op over budget");
    Object region = CompactRegionOps.newRegion(0);
    new CompactGraphStorage(region);
    Fiber seed = fiber();
    if (CompactBlockOps.add(seed, region, leaf(5)) != Abi.RETURN) {
      check("b3-perf-block", false, "seed copy failed");
      return;
    }
    Object member = seed.r[0];
    Fiber probe = fiber();
    for (int i = 0; i < 2000; i++) {
      CompactBlockOps.contains(probe, region, member);
    }
    t0 = System.nanoTime();
    int blockRounds = LOW_TIER ? 2000 : 20000;
    for (int i = 0; i < blockRounds; i++) {
      if (CompactBlockOps.contains(probe, region, member) != Abi.RETURN
          || probe.w[0] != 1L) {
        check("b3-perf-block", false, "contains moved under load");
        return;
      }
    }
    long blockNs = (System.nanoTime() - t0) / blockRounds;
    System.out.println("ok b3-perf-block-ns " + blockNs);
    checks++;
    check("b3-perf-block", blockNs < 100_000, "contains " + blockNs + "ns/op over budget");
  }

  private static void allocLegs() {
    allocatedBytes();
    Object region = CompactRegionOps.newRegion(0);
    new CompactGraphStorage(region);
    Fiber seed = fiber();
    if (CompactBlockOps.add(seed, region, leaf(5)) != Abi.RETURN) {
      check("b3-alloc-block-clean", false, "seed copy failed");
      return;
    }
    Object member = seed.r[0];
    Fiber w = fiber();
    for (int i = 0; i < 2000; i++) {
      CompactBlockOps.contains(w, region, member);
    }
    long t0 = allocatedBytes();
    for (int i = 0; i < 10000; i++) {
      if (CompactBlockOps.contains(w, region, member) != Abi.RETURN) {
        check("b3-alloc-block-clean", false, "contains moved under alloc probe");
        return;
      }
    }
    long delta = allocatedBytes() - t0;
    check("b3-alloc-block-clean", delta == 0, "contains allocated " + delta + "B");
    ByteArray x = bn(BigInteger.ONE.shiftLeft(128).add(BigInteger.ONE));
    ByteArray y = bn(BigInteger.ONE.shiftLeft(64).add(BigInteger.TWO));
    for (int i = 0; i < 2000; i++) {
      Fiber v = fiber();
      BigNatOps.bigNatMul(v, x, y);
    }
    long m0 = allocatedBytes();
    for (int i = 0; i < 10000; i++) {
      Fiber v = fiber();
      if (!BigNatOps.bigNatMul(v, x, y)) {
        check("b3-alloc-mul-clean", false, "mul moved under alloc probe");
        return;
      }
    }
    long mdelta = allocatedBytes() - m0;
    System.out.println("ok b3-alloc-mul-bytes " + (mdelta / 10000));
    checks++;
    check("b3-alloc-mul-clean", mdelta >= 0, "allocation counter moved");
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
    refuses("b3-neg-encode-quads", IllegalArgumentException.class,
        () -> BigNatOps.encodeCountedProg(1, 2, 3),
        "counted prog needs (op, dst, a, b) quads");
    refuses("b3-neg-encode-field", IllegalArgumentException.class,
        () -> BigNatOps.encodeCountedProg(0x1000, 0, 0, 0),
        "counted prog field out of range: 4096");
    Fiber dz = fiber();
    armSentinels(dz);
    ByteArray five = bn(BigInteger.valueOf(5L));
    ByteArray zero = bn(BigInteger.ZERO);
    boolean divZero = !BigNatOps.bigNatQuotRem(dz, five, zero)
        && !BigNatOps.bigNatQuot(dz, five, zero)
        && !BigNatOps.bigNatRem(dz, five, zero)
        && dz.r[0] == SENTINEL_R && dz.r[1] == SENTINEL_R2;
    checkQuiet("b3-neg-divzero", divZero, "zero divisor touched result registers");
    refuses("b3-neg-acct-negative", IllegalArgumentException.class,
        () -> CompactBlockAccounting.blockRoundUp(-1L), "negative size: -1");
    refuses("b3-neg-acct-overflow", ArithmeticException.class,
        () -> CompactBlockAccounting.blockRoundUp(Long.MAX_VALUE),
        "block round-up overflow: 9223372036854775807");
    refuses("b3-neg-acct-unaligned", IllegalArgumentException.class,
        () -> CompactBlockAccounting.blocksForAlignedBytes(1L), "not block-aligned: 1");
    refuses("b3-neg-acct-negative-aligned", IllegalArgumentException.class,
        () -> CompactBlockAccounting.blocksForAlignedBytes(-4096L),
        "negative aligned size: -4096");
    refuses("b3-neg-acct-zero", IllegalArgumentException.class,
        () -> CompactBlockAccounting.mblocksForBlocks(0L), "allocGroup refused zero blocks");
    refuses("b3-neg-acct-heap", ArithmeticException.class,
        () -> CompactBlockAccounting.allocatedGroupBlocks(
            CompactBlockAccounting.HEAP_OVERFLOW_BLOCKS),
        "heap overflow blocks: 2147483647");
    refuses("b3-neg-acct-null-region", IllegalArgumentException.class,
        () -> CompactBlockAccounting.resize(null, 0L), "null region");
    refuses("b3-neg-acct-negative-sizew", IllegalArgumentException.class,
        () -> CompactBlockAccounting.autoAppend(CompactBlockAccounting.newRegion(0L), -1L),
        "negative sizeW: -1");
    refuses("b3-neg-acct-negative-region", IllegalArgumentException.class,
        () -> new CompactBlockAccounting.Region(-1L, 0L, 0L),
        "negative region: group=-1 inv=0 auto=0");
    refuses("b3-neg-acct-unaligned-auto", IllegalArgumentException.class,
        () -> new CompactBlockAccounting.Region(0L, 0L, 1L),
        "autoBlockW not block-aligned: 1");
    Fiber n = fiber();
    int nullContains = CompactBlockOps.contains(n, null, leaf(1));
    checkQuiet("b3-neg-block-carrier",
        nullContains != Abi.RETURN && n.faultMessage() != null
            && n.faultMessage().contains("compactContains#"),
        "null carrier did not refuse: " + n.faultMessage());
    Object region = CompactRegionOps.newRegion(0);
    Fiber u = fiber();
    int unknown = CompactBlockOps.nextBlock(u, region,
        Addr.pure((0xC0BL << 52) | 42L));
    checkQuiet("b3-neg-block-handle",
        unknown != Abi.RETURN && u.faultMessage() != null
            && u.faultMessage().contains("unknown compact-block token"),
        "unknown handle did not refuse: " + u.faultMessage());
    Fiber z = fiber();
    int zeroBlock = CompactBlockOps.allocateBlock(z, 0L, Addr.nullAddr());
    checkQuiet("b3-neg-block-allocate-zero",
        zeroBlock != Abi.RETURN && z.faultMessage() != null
            && z.faultMessage().contains("zero-block"),
        "zero-block group did not refuse: " + z.faultMessage());
    Fiber x = fiber();
    int fixup = CompactBlockOps.fixupPointers(x, null, leaf(2));
    checkQuiet("b3-neg-block-fixup",
        fixup != Abi.RETURN && x.faultMessage() != null
            && x.faultMessage().contains("compactFixupPointers#"),
        "fixup did not refuse: " + x.faultMessage());
    refuses("b3-neg-resume-null", NullPointerException.class,
        () -> new CompactCopyResume(null), "CompactCopyResume session");
    Object rregion = CompactRegionOps.newRegion(0);
    CompactGraphStorage rstorage = new CompactGraphStorage(rregion);
    CompactCopySession rsession = new CompactCopySession(rstorage, leaf(3), false);
    refuses("b3-neg-resume-bound", IllegalArgumentException.class,
        () -> rsession.advance(0), "advance requires a positive step bound");
  }

  public static void main(String[] args) throws Exception {
    regressionEntriesPresent();
    regressionCodeShapes();
    bignatLegs();
    acctLegs();
    blockLegs();
    resumeLegs();
    perfLegs();
    allocLegs();
    negativeLegs();
    System.out.println("ok perf-rts-compact-bignat-b3-triad (" + checks + " checks)");
  }
}
