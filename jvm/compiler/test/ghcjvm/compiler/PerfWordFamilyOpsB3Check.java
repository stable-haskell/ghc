// SPDX-License-Identifier: Apache-2.0
package ghcjvm.compiler;

import java.lang.classfile.ClassFile;
import java.lang.classfile.ClassModel;
import java.lang.classfile.CodeElement;
import java.lang.classfile.Instruction;
import java.lang.classfile.MethodModel;
import java.lang.classfile.Opcode;
import java.lang.classfile.instruction.BranchInstruction;
import java.lang.constant.ClassDesc;
import java.lang.constant.ConstantDescs;
import java.lang.constant.MethodTypeDesc;
import java.lang.invoke.MethodHandle;
import java.lang.invoke.MethodHandles;
import java.lang.invoke.MethodType;
import java.math.BigInteger;
import java.util.ArrayList;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;
import java.util.Set;

/**
 * B3 slice check: Word/Sized-word arithmetic, division, bitops and inline
 * compactness for the four owned families ({@link WordFamily},
 * {@link WordArithmeticFamily}, {@link WordQuotRem2Family},
 * {@link SizedFamily}).
 *
 * <p>What is proven here, and how:
 *
 * <ul>
 *   <li>Regression: the branch-free carry ({@code addWordC#}/{@code subWordC#}/
 *   {@code plusWord2#} emit zero branches), the constant-pool-free
 *   {@code not#}/{@code not64#} (zero {@code ldc}), the single-{@code ldc}
 *   narrow {@code notWord8#/16#/32#} (width mask only), the single-division
 *   narrow {@code quotRem} pairs (one {@code ldiv}, zero {@code lrem}) and
 *   the small-constant {@code pushBit} unrolled loops ({@code pdep#} and
 *   {@code quotRemWord2#} carry 61 {@code ldc2_w} sites, not 64) all fail on
 *   the pre-fix emitters and pass post-fix. Every emitted class passes
 *   {@link ClassFile#verify} with zero errors before it is defined.</li>
 *   <li>Positive (+): every owned arithmetic/division/bitop/shift/conversion
 *   lane evaluates exactly like an independent oracle (unsigned
 *   {@link BigInteger} for division, carry, wide multiply and double-word
 *   divide; bit-loop references for counts, swaps, reversals and
 *   deposit/extract; masked long arithmetic for narrow lanes, including
 *   signed {@code MIN / -1}) over edge and fixed-seed corpora; linked
 *   wrapper-adjacent 64-bit rows ({@code popCnt64#} et al) agree; every small
 *   emitter's probe method stays under C2 {@code FreqInlineSize} (325 B)
 *   while the inherently unrolled deposit/extract and double-word divide
 *   loops pin exact no-worse ceilings.</li>
 *   <li>Negative (-): division by zero raises {@link ArithmeticException}
 *   on every owned quotient/remainder lane (never a value, never
 *   {@code StackOverflowError}); {@code quotRemWord2#} refuses a zero
 *   divisor with {@code "/ by zero"} and a {@code high >= divisor} domain
 *   with the {@code "high word"} overflow guard; phantom narrow names
 *   resolve to {@code null} in every owned family map and in
 *   {@link Primops#specOrNull}; CLI misuse exits {@code 2}.</li>
 * </ul>
 *
 * <p>No timing assertions: this check pins the mechanism (emitted bytecode
 * shape, linked outputs, size budgets), not wall-clock ratios. No workload,
 * module, or benchmark recognition participates: every oracle is a pure
 * function of the lane and its inputs.
 */
public final class PerfWordFamilyOpsB3Check {
  private PerfWordFamilyOpsB3Check() {}

  private static final List<String> FAILURES = new ArrayList<>();
  private static int cases;

  private static void require(boolean ok, String detail) {
    if (!ok) {
      throw new AssertionError(detail);
    }
  }

  private static void check(String name, boolean ok, String detail) {
    System.out.println((ok ? "ok " : "FAIL ") + name + (ok ? "" : ": " + detail));
    if (!ok) {
      FAILURES.add(name);
    }
  }

  // ---------------------------------------------------------- emitter setup

  private static final Map<String, Primops.Emitter> FAMILY = buildFamily();

  private static Map<String, Primops.Emitter> buildFamily() {
    Map<String, Primops.Emitter> all = new LinkedHashMap<>();
    all.putAll(new WordFamily().emitters());
    all.putAll(new WordArithmeticFamily().emitters());
    all.putAll(new WordQuotRem2Family().emitters());
    all.putAll(new SizedFamily().emitters());
    return Map.copyOf(all);
  }

  private static Primops.Emitter emitterOf(String name, boolean integrated) {
    if (integrated) {
      return Primops.spec(name).emitter();
    }
    Primops.Emitter emitter = FAMILY.get(name);
    require(emitter != null, "missing family emitter: " + name);
    return emitter;
  }

  // ---------------------------------------------------------- probe emission

  private record Probe(byte[] bytes, MethodHandle handle) {}

  private static MethodHandle link(byte[] bytes, String name, MethodType type) throws Throwable {
    MethodHandles.Lookup lookup = MethodHandles.lookup().defineHiddenClass(bytes, true);
    return lookup.findStatic(lookup.lookupClass(), "op", type);
  }

  private static void verified(String name, byte[] bytes) {
    require(ClassFile.of().verify(bytes).isEmpty(),
        "classfile verification failed: " + name);
  }

  /** One word-lane operand, one word-lane result. */
  private static Probe emit1(String name, Primops.Emitter emitter) throws Throwable {
    byte[] bytes = ClassFile.of().build(
        ClassDesc.of("ghcjvm.compiler.WordFamilyOpsB3U"), clb ->
          clb.withMethodBody("op", MethodTypeDesc.of(ConstantDescs.CD_long,
              ConstantDescs.CD_long),
              ClassFile.ACC_PUBLIC | ClassFile.ACC_STATIC, cb -> {
                emitter.emit(cb, new int[] {0}, new int[] {4});
                cb.lload(4);
                cb.lreturn();
              }));
    verified(name, bytes);
    return new Probe(bytes,
        link(bytes, name, MethodType.methodType(long.class, long.class)));
  }

  /** Two word-lane operands, one word-lane result. */
  private static Probe emit2(String name, Primops.Emitter emitter) throws Throwable {
    byte[] bytes = ClassFile.of().build(
        ClassDesc.of("ghcjvm.compiler.WordFamilyOpsB3B"), clb ->
          clb.withMethodBody("op", MethodTypeDesc.of(ConstantDescs.CD_long,
              ConstantDescs.CD_long, ConstantDescs.CD_long),
              ClassFile.ACC_PUBLIC | ClassFile.ACC_STATIC, cb -> {
                emitter.emit(cb, new int[] {0, 2}, new int[] {4});
                cb.lload(4);
                cb.lreturn();
              }));
    verified(name, bytes);
    return new Probe(bytes, link(bytes, name,
        MethodType.methodType(long.class, long.class, long.class)));
  }

  /** Two word-lane operands, two word-lane results. */
  private static Probe emitPair(String name, Primops.Emitter emitter) throws Throwable {
    byte[] bytes = ClassFile.of().build(
        ClassDesc.of("ghcjvm.compiler.WordFamilyOpsB3P"), clb ->
          clb.withMethodBody("op",
              MethodTypeDesc.of(ClassDesc.ofDescriptor("[J"),
                  ConstantDescs.CD_long, ConstantDescs.CD_long),
              ClassFile.ACC_PUBLIC | ClassFile.ACC_STATIC, cb -> {
                emitter.emit(cb, new int[] {0, 2}, new int[] {4, 6});
                cb.bipush(2);
                cb.newarray(java.lang.classfile.TypeKind.LONG);
                cb.dup();
                cb.iconst_0();
                cb.lload(4);
                cb.lastore();
                cb.dup();
                cb.iconst_1();
                cb.lload(6);
                cb.lastore();
                cb.areturn();
              }));
    verified(name, bytes);
    return new Probe(bytes, link(bytes, name,
        MethodType.methodType(long[].class, long.class, long.class)));
  }

  /** Three word-lane operands, two word-lane results. */
  private static Probe emitTriple(String name, Primops.Emitter emitter) throws Throwable {
    byte[] bytes = ClassFile.of().build(
        ClassDesc.of("ghcjvm.compiler.WordFamilyOpsB3T"), clb ->
          clb.withMethodBody("op",
              MethodTypeDesc.of(ClassDesc.ofDescriptor("[J"),
                  ConstantDescs.CD_long, ConstantDescs.CD_long, ConstantDescs.CD_long),
              ClassFile.ACC_PUBLIC | ClassFile.ACC_STATIC, cb -> {
                emitter.emit(cb, new int[] {0, 2, 4}, new int[] {6, 8});
                cb.bipush(2);
                cb.newarray(java.lang.classfile.TypeKind.LONG);
                cb.dup();
                cb.iconst_0();
                cb.lload(6);
                cb.lastore();
                cb.dup();
                cb.iconst_1();
                cb.lload(8);
                cb.lastore();
                cb.areturn();
              }));
    verified(name, bytes);
    return new Probe(bytes, link(bytes, name, MethodType.methodType(long[].class,
        long.class, long.class, long.class)));
  }

  // ---------------------------------------------------------- bytecode scans

  private static List<CodeElement> elements(byte[] bytes, String method) {
    ClassModel cm = ClassFile.of().parse(bytes);
    for (MethodModel m : cm.methods()) {
      if (m.methodName().equalsString(method) && m.code().isPresent()) {
        return m.code().get().elementList();
      }
    }
    throw new AssertionError("no code: " + method);
  }

  private static int countOpcodes(byte[] bytes, String method, Opcode... ops) {
    Set<Opcode> want = Set.of(ops);
    int n = 0;
    for (CodeElement el : elements(bytes, method)) {
      if (el instanceof Instruction in && want.contains(in.opcode())) {
        n++;
      }
    }
    return n;
  }

  private static int countBranches(byte[] bytes, String method) {
    int n = 0;
    for (CodeElement el : elements(bytes, method)) {
      if (el instanceof BranchInstruction) {
        n++;
      }
    }
    return n;
  }

  // ---------------------------------------------------------- oracles/corpora

  private static final BigInteger TWO64 = BigInteger.ONE.shiftLeft(64);

  private static final long[] W = {
    0L, 1L, 2L, 3L, 7L, 127L, 128L, 255L, 256L, 32767L, 32768L, 65535L, 65536L,
    4294967295L, 4294967296L, 4294967297L, Long.MAX_VALUE, Long.MIN_VALUE,
    Long.MIN_VALUE + 1, -3L, -2L, -1L, 0x0123456789ABCDEFL, 0xFEDCBA9876543210L,
    0x8000000000000000L, 0x5555555555555555L, 0xAAAAAAAAAAAAAAAAL
  };

  private static final long[] NONZERO = {
    1L, 2L, 3L, 4L, 5L, 6L, 7L, 8L, 9L, 15L, 16L, 17L, 255L, 256L, 65535L, 65536L,
    4294967295L, 4294967296L, 4294967297L, Long.MAX_VALUE, Long.MIN_VALUE,
    Long.MIN_VALUE + 1, -3L, -2L, -1L, 0x0123456789ABCDEFL, 0xFEDCBA9876543210L
  };

  private static final long[] COUNTS = {
    0L, 1L, 2L, 31L, 32L, 63L, 64L, 65L, 127L, 128L, -1L, -2L,
    4294967295L, 4294967296L, Long.MIN_VALUE, Long.MAX_VALUE
  };

  private static long nextSeed(long seed) {
    seed ^= seed << 13;
    seed ^= seed >>> 7;
    seed ^= seed << 17;
    return seed;
  }

  private static BigInteger unsigned(long value) {
    return new BigInteger(Long.toUnsignedString(value));
  }

  /** Canonical N-bit carrier: sign-extended when signed, masked otherwise. */
  private static long canonical(long value, int bits, boolean signed) {
    if (bits == 64) {
      return value;
    }
    if (signed) {
      return bits == 8 ? (byte) value : bits == 16 ? (short) value : (int) value;
    }
    return value & ((1L << bits) - 1);
  }

  // Deliberately independent of the Long helpers used by production emitters.
  private static long wantCount(String name, long w) {
    int width = name.endsWith("8#") ? 8 : name.endsWith("16#") ? 16
        : name.endsWith("32#") ? 32 : 64;
    long v = width == 64 ? w : w & ((1L << width) - 1);
    if (name.startsWith("popCnt")) {
      long n = 0;
      for (int b = 0; b < width; b++) {
        n += (v >>> b) & 1L;
      }
      return n;
    }
    if (name.startsWith("clz")) {
      int n = 0;
      while (n < width && ((v >>> (width - 1 - n)) & 1L) == 0) {
        n++;
      }
      return n;
    }
    int n = 0;
    while (n < width && ((v >>> n) & 1L) == 0) {
      n++;
    }
    return n;
  }

  private static long wantSwap(String name, long w) {
    int bytes = name.equals("byteSwap16#") ? 2 : name.equals("byteSwap32#") ? 4 : 8;
    long r = 0;
    for (int i = 0; i < bytes; i++) {
      r = (r << 8) | ((w >>> (i * 8)) & 255L);
    }
    return r;
  }

  private static long wantReverse(String name, long w) {
    int width = name.equals("bitReverse8#") ? 8 : name.equals("bitReverse16#") ? 16
        : name.equals("bitReverse32#") ? 32 : 64;
    if (width < 64) {
      w &= (1L << width) - 1;
    }
    long r = 0;
    for (int b = 0; b < width; b++) {
      r = (r << 1) | ((w >>> b) & 1L);
    }
    return r;
  }

  private static long wantPdep(long src, long mask, int width) {
    long r = 0;
    int bit = 0;
    for (int i = 0; i < width; i++) {
      if (((mask >>> i) & 1L) != 0) {
        if (((src >>> bit) & 1L) != 0) {
          r |= 1L << i;
        }
        bit++;
      }
    }
    return r;
  }

  private static long wantPext(long src, long mask, int width) {
    long r = 0;
    int bit = 0;
    for (int i = 0; i < width; i++) {
      if (((mask >>> i) & 1L) != 0) {
        if (((src >>> i) & 1L) != 0) {
          r |= 1L << bit;
        }
        bit++;
      }
    }
    return r;
  }

  private static int pdepWidth(String name) {
    return name.equals("pdep8#") || name.equals("pext8#") ? 8
        : name.equals("pdep16#") || name.equals("pext16#") ? 16
        : name.equals("pdep32#") || name.equals("pext32#") ? 32 : 64;
  }

  // ---------------------------------------------------------- regression legs

  /** Branch-free carry, pool-free not, single-division quotRem, pushBit loops. */
  private static void regression(boolean integrated) throws Throwable {
    for (String op : new String[] {"addWordC#", "subWordC#", "plusWord2#"}) {
      Probe probe = emitPair(op, emitterOf(op, integrated));
      int branches = countBranches(probe.bytes(), "op");
      check("regression branch-free " + op, branches == 0,
          "saw " + branches + " branches");
    }
    for (String op : new String[] {"not#", "not64#"}) {
      Probe probe = emit1(op, emitterOf(op, integrated));
      int ldc = countOpcodes(probe.bytes(), "op",
          Opcode.LDC, Opcode.LDC_W, Opcode.LDC2_W);
      check("regression pool-free " + op, ldc == 0, "saw " + ldc + " ldc");
    }
    for (String op : new String[] {"notWord8#", "notWord16#", "notWord32#"}) {
      Probe probe = emit1(op, emitterOf(op, integrated));
      int ldc = countOpcodes(probe.bytes(), "op",
          Opcode.LDC, Opcode.LDC_W, Opcode.LDC2_W);
      check("regression single-ldc " + op, ldc == 1,
          "saw " + ldc + " ldc (want the width mask only)");
    }
    for (String op : new String[] {"quotRemInt8#", "quotRemWord8#", "quotRemInt16#",
        "quotRemWord16#", "quotRemInt32#", "quotRemWord32#"}) {
      Probe probe = emitPair(op, emitterOf(op, integrated));
      int div = countOpcodes(probe.bytes(), "op", Opcode.LDIV);
      int rem = countOpcodes(probe.bytes(), "op", Opcode.LREM);
      check("regression single-division " + op, div == 1 && rem == 0,
          "ldiv=" + div + " lrem=" + rem);
    }
    {
      Probe pdep = emit2("pdep#", emitterOf("pdep#", integrated));
      int ldc = countOpcodes(pdep.bytes(), "op", Opcode.LDC2_W);
      check("regression pushBit pdep#", ldc == 61, "ldc2_w=" + ldc);
    }
    {
      Probe qr2 = emitTriple("quotRemWord2#", emitterOf("quotRemWord2#", integrated));
      int ldc = countOpcodes(qr2.bytes(), "op", Opcode.LDC2_W);
      check("regression pushBit quotRemWord2#", ldc == 61, "ldc2_w=" + ldc);
    }
  }

  // ---------------------------------------------------------- positive legs

  private static void positiveArith(boolean integrated) throws Throwable {
    Probe plus = emit2("plusWord#", emitterOf("plusWord#", integrated));
    Probe minus = emit2("minusWord#", emitterOf("minusWord#", integrated));
    Probe times = emit2("timesWord#", emitterOf("timesWord#", integrated));
    for (int i = 0; i < 16; i++) {
      for (int j = 0; j < 16; j++) {
        long a = W[i];
        long b = W[j];
        require((long) plus.handle().invokeExact(a, b) == a + b, "plusWord#");
        require((long) minus.handle().invokeExact(a, b) == a - b, "minusWord#");
        require((long) times.handle().invokeExact(a, b) == a * b, "timesWord#");
        cases += 3;
      }
    }
    long seed = 0x574F524441524954L;
    for (int n = 0; n < 512; n++) {
      seed = nextSeed(seed);
      long a = seed;
      seed = nextSeed(seed);
      long b = seed;
      require((long) plus.handle().invokeExact(a, b) == a + b, "plusWord# sample");
      require((long) minus.handle().invokeExact(a, b) == a - b, "minusWord# sample");
      require((long) times.handle().invokeExact(a, b) == a * b, "timesWord# sample");
      cases += 3;
    }
    System.out.println("ok positive arith exact");
  }

  private static void positiveDivide(boolean integrated) throws Throwable {
    Probe quot = emit2("quotWord#", emitterOf("quotWord#", integrated));
    Probe rem = emit2("remWord#", emitterOf("remWord#", integrated));
    Probe both = emitPair("quotRemWord#", emitterOf("quotRemWord#", integrated));
    for (long a : W) {
      for (long d : NONZERO) {
        BigInteger[] qr = unsigned(a).divideAndRemainder(unsigned(d));
        long wantQ = qr[0].longValue();
        long wantR = qr[1].longValue();
        require((long) quot.handle().invokeExact(a, d) == wantQ, "quotWord#");
        require((long) rem.handle().invokeExact(a, d) == wantR, "remWord#");
        long[] got = (long[]) both.handle().invokeExact(a, d);
        require(got[0] == wantQ && got[1] == wantR, "quotRemWord#");
        cases += 3;
      }
    }
    long seed = 0x51554F54574F5244L;
    for (int n = 0; n < 512; n++) {
      seed = nextSeed(seed);
      long a = seed;
      seed = nextSeed(seed);
      long d = seed == 0 ? 1 : seed;
      BigInteger[] qr = unsigned(a).divideAndRemainder(unsigned(d));
      require((long) quot.handle().invokeExact(a, d) == qr[0].longValue(), "quot sample");
      require((long) rem.handle().invokeExact(a, d) == qr[1].longValue(), "rem sample");
      cases += 2;
    }
    System.out.println("ok positive divide exact");
  }

  private static void positiveCarry(boolean integrated) throws Throwable {
    Probe add = emitPair("addWordC#", emitterOf("addWordC#", integrated));
    Probe sub = emitPair("subWordC#", emitterOf("subWordC#", integrated));
    Probe wide = emitPair("plusWord2#", emitterOf("plusWord2#", integrated));
    for (int i = 0; i < 16; i++) {
      for (int j = 0; j < 16; j++) {
        long a = W[i];
        long b = W[j];
        BigInteger sum = unsigned(a).add(unsigned(b));
        long carry = sum.compareTo(TWO64) >= 0 ? 1 : 0;
        require(Long.compareUnsigned(sum.longValue(), a) < 0 == (carry == 1),
            "carry rule mismatch");
        long[] gotAdd = (long[]) add.handle().invokeExact(a, b);
        require(gotAdd[0] == sum.longValue() && gotAdd[1] == carry, "addWordC#");
        long borrow = Long.compareUnsigned(a, b) < 0 ? 1 : 0;
        long[] gotSub = (long[]) sub.handle().invokeExact(a, b);
        require(gotSub[0] == unsigned(a).subtract(unsigned(b)).longValue()
            && gotSub[1] == borrow, "subWordC#");
        long[] gotWide = (long[]) wide.handle().invokeExact(a, b);
        require(gotWide[0] == sum.shiftRight(64).longValueExact()
            && gotWide[1] == sum.longValue(), "plusWord2#");
        cases += 3;
      }
    }
    long seed = 0x4341525259574944L;
    for (int n = 0; n < 512; n++) {
      seed = nextSeed(seed);
      long a = seed;
      seed = nextSeed(seed);
      long b = seed;
      BigInteger sum = unsigned(a).add(unsigned(b));
      long[] gotAdd = (long[]) add.handle().invokeExact(a, b);
      long[] gotWide = (long[]) wide.handle().invokeExact(a, b);
      require(gotAdd[0] == sum.longValue()
          && gotAdd[1] == (sum.compareTo(TWO64) >= 0 ? 1 : 0), "addWordC# sample");
      require(gotWide[0] == sum.shiftRight(64).longValueExact()
          && gotWide[1] == sum.longValue(), "plusWord2# sample");
      cases += 2;
    }
    System.out.println("ok positive carry exact");
  }

  private static void positiveTimesWord2(boolean integrated) throws Throwable {
    Probe op = emitPair("timesWord2#", emitterOf("timesWord2#", integrated));
    for (int i = 0; i < 16; i++) {
      for (int j = 0; j < 16; j++) {
        long a = W[i];
        long b = W[j];
        BigInteger p = unsigned(a).multiply(unsigned(b));
        long[] got = (long[]) op.handle().invokeExact(a, b);
        require(got[0] == p.shiftRight(64).longValue()
            && got[1] == p.longValue(), "timesWord2#");
        cases++;
      }
    }
    long seed = 0x54494D4553573232L;
    for (int n = 0; n < 512; n++) {
      seed = nextSeed(seed);
      long a = seed;
      seed = nextSeed(seed);
      long b = seed;
      BigInteger p = unsigned(a).multiply(unsigned(b));
      long[] got = (long[]) op.handle().invokeExact(a, b);
      require(got[0] == p.shiftRight(64).longValue()
          && got[1] == p.longValue(), "timesWord2# sample");
      cases++;
    }
    System.out.println("ok positive timesWord2 exact");
  }

  private static void positiveQuotRem2(boolean integrated) throws Throwable {
    Probe probe = emitTriple("quotRemWord2#", emitterOf("quotRemWord2#", integrated));
    MethodHandle op = probe.handle();
    for (long d : NONZERO) {
      long[] highs = {0, 1, d - 1, d >>> 1, d >>> 2};
      for (long h : highs) {
        if (Long.compareUnsigned(h, d) >= 0) {
          continue;
        }
        for (long l : W) {
          BigInteger dividend = unsigned(h).multiply(TWO64).add(unsigned(l));
          BigInteger[] qr = dividend.divideAndRemainder(unsigned(d));
          require(qr[0].compareTo(TWO64) < 0, "quotient overflows");
          long[] got = (long[]) op.invokeExact(h, l, d);
          require(got[0] == qr[0].longValue() && got[1] == qr[1].longValue(),
              "quotRemWord2#");
          cases++;
        }
      }
    }
    long seed = 0x515552454D324242L;
    for (int n = 0; n < 256; n++) {
      seed = nextSeed(seed);
      long d = (n % 8 == 1) ? 1 + (seed & 0xFF) : seed;
      if (d == 0) {
        d = 1;
      }
      seed = nextSeed(seed);
      long h = (n % 8 == 0) ? d - 1 : Long.remainderUnsigned(seed, d);
      seed = nextSeed(seed);
      BigInteger dividend = unsigned(h).multiply(TWO64).add(unsigned(seed));
      BigInteger[] qr = dividend.divideAndRemainder(unsigned(d));
      long[] got = (long[]) op.invokeExact(h, seed, d);
      require(got[0] == qr[0].longValue() && got[1] == qr[1].longValue(),
          "quotRemWord2# sample");
      cases++;
    }
    System.out.println("ok positive quotRemWord2 exact");
  }

  private static void positiveBitwise64(boolean integrated) throws Throwable {
    Probe and = emit2("and#", emitterOf("and#", integrated));
    Probe or = emit2("or#", emitterOf("or#", integrated));
    Probe xor = emit2("xor#", emitterOf("xor#", integrated));
    Probe not = emit1("not#", emitterOf("not#", integrated));
    Probe shl = emit2("uncheckedShiftL#", emitterOf("uncheckedShiftL#", integrated));
    Probe shr = emit2("uncheckedShiftRL#", emitterOf("uncheckedShiftRL#", integrated));
    Probe id = emit1("word2Int#", emitterOf("word2Int#", integrated));
    for (int i = 0; i < 16; i++) {
      for (int j = 0; j < 16; j++) {
        long a = W[i];
        long b = W[j];
        require((long) and.handle().invokeExact(a, b) == (a & b), "and#");
        require((long) or.handle().invokeExact(a, b) == (a | b), "or#");
        require((long) xor.handle().invokeExact(a, b) == (a ^ b), "xor#");
        cases += 3;
      }
    }
    for (long a : W) {
      require((long) not.handle().invokeExact(a) == ~a, "not#");
      require((long) id.handle().invokeExact(a) == a, "word2Int#");
      cases += 2;
      for (long c : COUNTS) {
        require((long) shl.handle().invokeExact(a, c) == (a << c), "uncheckedShiftL#");
        require((long) shr.handle().invokeExact(a, c) == (a >>> c), "uncheckedShiftRL#");
        cases += 2;
      }
    }
    for (String cmp : new String[] {"eqWord#", "neWord#", "ltWord#",
        "leWord#", "gtWord#", "geWord#"}) {
      Probe p = emit2(cmp, emitterOf(cmp, integrated));
      for (int i = 0; i < 16; i++) {
        for (int j = 0; j < 16; j++) {
          long a = W[i];
          long b = W[j];
          int c = Long.compareUnsigned(a, b);
          long want = switch (cmp) {
            case "eqWord#" -> c == 0 ? 1 : 0;
            case "neWord#" -> c != 0 ? 1 : 0;
            case "ltWord#" -> c < 0 ? 1 : 0;
            case "leWord#" -> c <= 0 ? 1 : 0;
            case "gtWord#" -> c > 0 ? 1 : 0;
            default -> c >= 0 ? 1 : 0;
          };
          require((long) p.handle().invokeExact(a, b) == want, cmp);
          cases++;
        }
      }
    }
    System.out.println("ok positive bitwise64 exact");
  }

  private static void positiveCounts(boolean integrated) throws Throwable {
    String[] names = {"popCnt#", "clz#", "ctz#", "byteSwap#", "bitReverse#",
      "popCnt8#", "popCnt16#", "popCnt32#",
      "clz8#", "clz16#", "clz32#", "ctz8#", "ctz16#", "ctz32#",
      "byteSwap16#", "byteSwap32#", "bitReverse8#", "bitReverse16#", "bitReverse32#"};
    for (String name : names) {
      Probe p = emit1(name, emitterOf(name, integrated));
      for (long w : W) {
        long want = name.startsWith("popCnt") || name.startsWith("clz")
            || name.startsWith("ctz") ? wantCount(name, w)
            : name.startsWith("byteSwap") ? wantSwap(name, w) : wantReverse(name, w);
        require((long) p.handle().invokeExact(w) == want, name + " " + w);
        cases++;
      }
    }
    // The 8-bit space is small enough to sweep, contaminated highs included.
    for (String name : new String[] {"popCnt8#", "clz8#", "ctz8#",
        "byteSwap16#", "bitReverse8#"}) {
      Probe p = emit1(name, emitterOf(name, integrated));
      long high = name.equals("byteSwap16#") ? ~0xFFFFL : ~0xFFL;
      for (long w = 0; w < 256; w++) {
        long want = name.startsWith("popCnt") || name.startsWith("clz")
            || name.startsWith("ctz") ? wantCount(name, w)
            : name.startsWith("byteSwap") ? wantSwap(name, w) : wantReverse(name, w);
        require((long) p.handle().invokeExact(w) == want, name + " sweep " + w);
        long dirty = w | high;
        long wantDirty = name.startsWith("popCnt") || name.startsWith("clz")
            || name.startsWith("ctz") ? wantCount(name, dirty)
            : name.startsWith("byteSwap") ? wantSwap(name, dirty)
            : wantReverse(name, dirty);
        require((long) p.handle().invokeExact(dirty) == wantDirty,
            name + " contaminated " + dirty);
        cases += 2;
      }
    }
    long seed = 0x424954434F554E54L;
    for (String name : names) {
      Probe p = emit1(name, emitterOf(name, integrated));
      long s = seed;
      for (int n = 0; n < 256; n++) {
        s = nextSeed(s);
        long want = name.startsWith("popCnt") || name.startsWith("clz")
            || name.startsWith("ctz") ? wantCount(name, s)
            : name.startsWith("byteSwap") ? wantSwap(name, s) : wantReverse(name, s);
        require((long) p.handle().invokeExact(s) == want, name + " sample");
        cases++;
      }
    }
    System.out.println("ok positive counts exact");
  }

  private static void positivePdepPext(boolean integrated) throws Throwable {
    String[] names = {"pdep#", "pext#", "pdep8#", "pdep16#", "pdep32#",
      "pext8#", "pext16#", "pext32#"};
    long[] masks = {0L, 1L, 3L, 0xFFL, 0xFFFFL, 0xFFFFFFFFL, Long.MAX_VALUE,
      Long.MIN_VALUE, -1L, 0x0123456789ABCDEFL, 0x5555555555555555L, 0xAAAAAAAAAAAAAAAAL};
    for (String name : names) {
      Probe p = emit2(name, emitterOf(name, integrated));
      int width = pdepWidth(name);
      boolean deposit = name.startsWith("pdep");
      for (long src : masks) {
        for (long mask : masks) {
          long want = deposit ? wantPdep(src, mask, width) : wantPext(src, mask, width);
          require((long) p.handle().invokeExact(src, mask) == want, name);
          cases++;
        }
      }
    }
    // Adjacent Word64Ops shard rows agree bit-for-bit on a compact corpus.
    for (String name : new String[] {"pdep64#", "pext64#"}) {
      Probe p = emit2(name, emitterOf(name, integrated));
      for (long src : masks) {
        for (long mask : masks) {
          long want = name.equals("pdep64#") ? wantPdep(src, mask, 64)
              : wantPext(src, mask, 64);
          require((long) p.handle().invokeExact(src, mask) == want, name);
          cases++;
        }
      }
    }
    long seed = 0x5044455050585435L;
    for (String name : new String[] {"pdep#", "pext#"}) {
      Probe p = emit2(name, emitterOf(name, integrated));
      boolean deposit = name.startsWith("pdep");
      long s = seed;
      for (int n = 0; n < 256; n++) {
        s = nextSeed(s);
        long src = s;
        s = nextSeed(s);
        long want = deposit ? wantPdep(src, s, 64) : wantPext(src, s, 64);
        require((long) p.handle().invokeExact(src, s) == want, name + " sample");
        cases++;
      }
    }
    System.out.println("ok positive pdep/pext exact");
  }

  private record Lane(int bits, boolean signed) {
    String base() {
      return (signed ? "Int" : "Word") + bits;
    }

    String lower() {
      return signed ? "int" : "word";
    }
  }

  private static final Lane[] LANES = {
    new Lane(8, true), new Lane(8, false),
    new Lane(16, true), new Lane(16, false),
    new Lane(32, true), new Lane(32, false),
    new Lane(64, true), new Lane(64, false)
  };

  private static long[] laneEdges(Lane lane) {
    if (lane.bits() == 64) {
      return new long[] {0, 1, 2, 3, 7, 0xFFFFFFFFL, 0x100000000L, Long.MAX_VALUE,
        Long.MIN_VALUE, Long.MIN_VALUE + 1, -3, -2, -1,
        0x0123456789ABCDEFL, 0xFEDCBA9876543210L};
    }
    long min = lane.signed() ? -(1L << (lane.bits() - 1)) : 0;
    long max = lane.signed() ? (1L << (lane.bits() - 1)) - 1 : (1L << lane.bits()) - 1;
    return lane.signed()
        ? new long[] {min, min + 1, -7, -3, -1, 0, 1, 3, 7, max - 1, max}
        : new long[] {0, 1, 3, 7, (1L << (lane.bits() - 1)) - 1,
            1L << (lane.bits() - 1), max - 1, max};
  }

  private static void positiveSizedArith(boolean integrated) throws Throwable {
    for (Lane lane : LANES) {
      String base = lane.base();
      Probe plus = emit2("plus" + base + "#", emitterOf("plus" + base + "#", integrated));
      Probe sub = emit2("sub" + base + "#", emitterOf("sub" + base + "#", integrated));
      Probe times = emit2("times" + base + "#",
          emitterOf("times" + base + "#", integrated));
      long[] edges = laneEdges(lane);
      for (long a : edges) {
        for (long b : edges) {
          require((long) plus.handle().invokeExact(a, b)
              == canonical(a + b, lane.bits(), lane.signed()), "plus" + base + "#");
          require((long) sub.handle().invokeExact(a, b)
              == canonical(a - b, lane.bits(), lane.signed()), "sub" + base + "#");
          require((long) times.handle().invokeExact(a, b)
              == canonical(a * b, lane.bits(), lane.signed()), "times" + base + "#");
          cases += 3;
        }
      }
      long seed = 0x53495A4544415249L ^ lane.bits() ^ (lane.signed() ? 1 : 0);
      for (int n = 0; n < 512; n++) {
        seed = nextSeed(seed);
        long a = canonical(seed, lane.bits(), lane.signed());
        seed = nextSeed(seed);
        long b = canonical(seed, lane.bits(), lane.signed());
        require((long) plus.handle().invokeExact(a, b)
            == canonical(a + b, lane.bits(), lane.signed()), "plus" + base + "# sample");
        require((long) times.handle().invokeExact(a, b)
            == canonical(a * b, lane.bits(), lane.signed()), "times" + base + "# sample");
        cases += 2;
      }
      if (lane.signed()) {
        Probe negate = emit1("negate" + base + "#",
            emitterOf("negate" + base + "#", integrated));
        for (long a : edges) {
          require((long) negate.handle().invokeExact(a)
              == canonical(-a, lane.bits(), true), "negate" + base + "#");
          cases++;
        }
      }
    }
    System.out.println("ok positive sized arith exact");
  }

  private static void positiveSizedQuotRem(boolean integrated) throws Throwable {
    for (Lane lane : LANES) {
      String base = lane.base();
      Probe quot = emit2("quot" + base + "#", emitterOf("quot" + base + "#", integrated));
      Probe rem = emit2("rem" + base + "#", emitterOf("rem" + base + "#", integrated));
      long[] edges = laneEdges(lane);
      for (long a : edges) {
        for (long b : edges) {
          if (b == 0) {
            continue;
          }
          BigInteger[] qr;
          if (lane.signed()) {
            qr = BigInteger.valueOf(a).divideAndRemainder(BigInteger.valueOf(b));
          } else {
            qr = unsigned(a).divideAndRemainder(unsigned(b));
          }
          long wantQ = canonical(qr[0].longValue(), lane.bits(), lane.signed());
          long wantR = canonical(qr[1].longValue(), lane.bits(), lane.signed());
          require((long) quot.handle().invokeExact(a, b) == wantQ, "quot" + base + "#");
          require((long) rem.handle().invokeExact(a, b) == wantR, "rem" + base + "#");
          cases += 2;
        }
      }
      if (lane.bits() < 64) {
        // The single-division pair must agree with both singles, including
        // signed MIN / -1 where the quotient lane wraps.
        Probe pair = emitPair("quotRem" + base + "#",
            emitterOf("quotRem" + base + "#", integrated));
        for (long a : edges) {
          for (long b : edges) {
            if (b == 0) {
              continue;
            }
            long[] got = (long[]) pair.handle().invokeExact(a, b);
            require(got[0] == (long) quot.handle().invokeExact(a, b)
                && got[1] == (long) rem.handle().invokeExact(a, b),
                "quotRem" + base + "# pair-vs-single");
            cases++;
          }
        }
        // The 8-bit space is small enough to sweep against BigInteger.
        if (lane.bits() == 8) {
          Probe sweepPair = emitPair("quotRem" + base + "#",
              emitterOf("quotRem" + base + "#", integrated));
          long min = lane.signed() ? -128 : 0;
          long max = lane.signed() ? 127 : 255;
          for (long a = min; a <= max; a++) {
            for (long b = min; b <= max; b++) {
              if (b == 0) {
                continue;
              }
              BigInteger[] qr = lane.signed()
                  ? BigInteger.valueOf(a).divideAndRemainder(BigInteger.valueOf(b))
                  : unsigned(a).divideAndRemainder(unsigned(b));
              long wantQ = canonical(qr[0].longValue(), 8, lane.signed());
              long wantR = canonical(qr[1].longValue(), 8, lane.signed());
              long[] got = (long[]) sweepPair.handle().invokeExact(a, b);
              require(got[0] == wantQ && got[1] == wantR,
                  "quotRem" + base + "# sweep");
              cases++;
            }
          }
        } else {
          Probe samplePair = emitPair("quotRem" + base + "#",
              emitterOf("quotRem" + base + "#", integrated));
          long seed = 0x51524D53495A4544L ^ lane.bits() ^ (lane.signed() ? 1 : 0);
          int sampled = 0;
          while (sampled < 2048) {
            seed = nextSeed(seed);
            long a = canonical(seed, lane.bits(), lane.signed());
            seed = nextSeed(seed);
            long b = canonical(seed, lane.bits(), lane.signed());
            if (b == 0) {
              continue;
            }
            BigInteger[] qr = lane.signed()
                ? BigInteger.valueOf(a).divideAndRemainder(BigInteger.valueOf(b))
                : unsigned(a).divideAndRemainder(unsigned(b));
            long[] got = (long[]) samplePair.handle().invokeExact(a, b);
            require(got[0] == canonical(qr[0].longValue(), lane.bits(), lane.signed())
                && got[1] == canonical(qr[1].longValue(), lane.bits(), lane.signed()),
                "quotRem" + base + "# sample");
            cases++;
            sampled++;
          }
        }
      }
    }
    System.out.println("ok positive sized quotrem exact");
  }

  private static void positiveSizedShiftsBitops(boolean integrated) throws Throwable {
    long[] counts = {0, 1, 2, 7, 8, 15, 16, 31, 32, 33, 63, 64, 65, -1, -2};
    long[] vals = {0, 1, 3, 0xFFL, 0xFFFFL, 0xFFFFFFFFL, Long.MAX_VALUE,
      Long.MIN_VALUE, -1L, 0x0123456789ABCDEFL};
    for (Lane lane : LANES) {
      String base = lane.base();
      int bits = lane.bits();
      long mask = bits == 64 ? -1L : (1L << bits) - 1;
      if (bits == 64) {
        String prefix = lane.signed() ? "uncheckedIShift" : "uncheckedShift";
        Probe shl = emit2(prefix + "L64#", emitterOf(prefix + "L64#", integrated));
        Probe shr = emit2(prefix + "RL64#", emitterOf(prefix + "RL64#", integrated));
        for (long a : vals) {
          for (long c : counts) {
            require((long) shl.handle().invokeExact(a, c) == (a << c), prefix + "L64#");
            require((long) shr.handle().invokeExact(a, c) == (a >>> c), prefix + "RL64#");
            cases += 2;
          }
        }
        if (lane.signed()) {
          Probe ra = emit2("uncheckedIShiftRA64#",
              emitterOf("uncheckedIShiftRA64#", integrated));
          for (long a : vals) {
            for (long c : counts) {
              require((long) ra.handle().invokeExact(a, c) == (a >> c),
                  "uncheckedIShiftRA64#");
              cases++;
            }
          }
        } else {
          Probe and = emit2("and64#", emitterOf("and64#", integrated));
          Probe or = emit2("or64#", emitterOf("or64#", integrated));
          Probe xor = emit2("xor64#", emitterOf("xor64#", integrated));
          Probe not = emit1("not64#", emitterOf("not64#", integrated));
          for (long a : vals) {
            require((long) not.handle().invokeExact(a) == ~a, "not64#");
            cases++;
            for (long b : vals) {
              require((long) and.handle().invokeExact(a, b) == (a & b), "and64#");
              require((long) or.handle().invokeExact(a, b) == (a | b), "or64#");
              require((long) xor.handle().invokeExact(a, b) == (a ^ b), "xor64#");
              cases += 3;
            }
          }
        }
        continue;
      }
      Probe shl = emit2("uncheckedShiftL" + base + "#",
          emitterOf("uncheckedShiftL" + base + "#", integrated));
      for (long a : vals) {
        long v = canonical(a, bits, lane.signed());
        for (long c : counts) {
          require((long) shl.handle().invokeExact(v, c)
              == canonical(v << (c & 63), bits, lane.signed()),
              "uncheckedShiftL" + base + "#");
          cases++;
        }
      }
      if (lane.signed()) {
        Probe ra = emit2("uncheckedShiftRA" + base + "#",
            emitterOf("uncheckedShiftRA" + base + "#", integrated));
        Probe rl = emit2("uncheckedShiftRL" + base + "#",
            emitterOf("uncheckedShiftRL" + base + "#", integrated));
        for (long a : vals) {
          long v = canonical(a, bits, true);
          for (long c : counts) {
            require((long) ra.handle().invokeExact(v, c) == (v >> (c & 63)),
                "uncheckedShiftRA" + base + "#");
            // The logical lane zero-extends, shifts as a long, and
            // sign-extends: the emitter math is the oracle here.
            long want = canonical((v & mask) >>> (c & 63), bits, true);
            require((long) rl.handle().invokeExact(v, c) == want,
                "uncheckedShiftRL" + base + "#");
            cases += 2;
          }
        }
      } else {
        Probe rl = emit2("uncheckedShiftRL" + base + "#",
            emitterOf("uncheckedShiftRL" + base + "#", integrated));
        Probe and = emit2("and" + base + "#", emitterOf("and" + base + "#", integrated));
        Probe or = emit2("or" + base + "#", emitterOf("or" + base + "#", integrated));
        Probe xor = emit2("xor" + base + "#", emitterOf("xor" + base + "#", integrated));
        Probe not = emit1("not" + base + "#", emitterOf("not" + base + "#", integrated));
        for (long a : vals) {
          long v = canonical(a, bits, false);
          for (long c : counts) {
            require((long) rl.handle().invokeExact(v, c) == ((v >>> (c & 63)) & mask),
                "uncheckedShiftRL" + base + "#");
            cases++;
          }
          require((long) not.handle().invokeExact(v) == (~v & mask), "not" + base + "#");
          cases++;
          for (long b : vals) {
            long u = canonical(b, bits, false);
            require((long) and.handle().invokeExact(v, u) == (v & u), "and" + base + "#");
            require((long) or.handle().invokeExact(v, u) == (v | u), "or" + base + "#");
            require((long) xor.handle().invokeExact(v, u) == (v ^ u), "xor" + base + "#");
            cases += 3;
          }
        }
      }
    }
    System.out.println("ok positive sized shifts bitops exact");
  }

  private static void positiveSizedConvCmp(boolean integrated) throws Throwable {
    for (Lane lane : LANES) {
      String base = lane.base();
      String lower = lane.lower();
      int bits = lane.bits();
      // Narrowing conversion: canonical output for canonical and raw inputs.
      Probe narrow = emit1(lower + "To" + base + "#",
          emitterOf(lower + "To" + base + "#", integrated));
      for (long w : W) {
        require((long) narrow.handle().invokeExact(w) == canonical(w, bits, lane.signed()),
            lower + "To" + base + "#");
        cases++;
      }
      // Widening conversion: identity on canonical carriers.
      Probe widen = emit1(lower + bits + "To" + (lane.signed() ? "Int" : "Word") + "#",
          emitterOf(lower + bits + "To" + (lane.signed() ? "Int" : "Word") + "#",
              integrated));
      // Cross conversion: mask for unsigned targets, sign-extend for signed.
      Probe cross = emit1(
          lower + bits + "To" + (lane.signed() ? "Word" : "Int") + bits + "#",
          emitterOf(lower + bits + "To" + (lane.signed() ? "Word" : "Int") + bits + "#",
              integrated));
      for (long a : laneEdges(lane)) {
        require((long) widen.handle().invokeExact(a) == a,
            lower + bits + "To" + (lane.signed() ? "Int" : "Word") + "#");
        require((long) cross.handle().invokeExact(a)
            == canonical(a, bits, !lane.signed()), "cross" + base + "#");
        cases += 2;
      }
      if (bits < 64) {
        Probe narrowLane = emit1("narrow" + bits + (lane.signed() ? "Int" : "Word") + "#",
            emitterOf("narrow" + bits + (lane.signed() ? "Int" : "Word") + "#", integrated));
        for (long w : W) {
          require((long) narrowLane.handle().invokeExact(w)
              == canonical(w, bits, lane.signed()), "narrow" + bits + base + "#");
          cases++;
        }
      }
      // Owned 64-bit compares agree with the unsigned/signed long order.
      if (bits == 64) {
        for (String rel : new String[] {"eq", "ne", "lt", "le", "gt", "ge"}) {
          String cmp = rel + base + "#";
          Probe p = emit2(cmp, emitterOf(cmp, integrated));
          for (int i = 0; i < 12; i++) {
            for (int j = 0; j < 12; j++) {
              long a = W[i];
              long b = W[j];
              int c = lane.signed() ? Long.compare(a, b) : Long.compareUnsigned(a, b);
              long want = switch (rel) {
                case "eq" -> c == 0 ? 1 : 0;
                case "ne" -> c != 0 ? 1 : 0;
                case "lt" -> c < 0 ? 1 : 0;
                case "le" -> c <= 0 ? 1 : 0;
                case "gt" -> c > 0 ? 1 : 0;
                default -> c >= 0 ? 1 : 0;
              };
              require((long) p.handle().invokeExact(a, b) == want, cmp);
              cases++;
            }
          }
        }
      }
    }
    // Adjacent 64-bit count rows from the merged Word64Ops shard agree.
    for (String name : new String[] {"popCnt64#", "clz64#", "ctz64#",
        "byteSwap64#", "bitReverse64#"}) {
      Probe p = emit1(name, emitterOf(name, integrated));
      for (long w : W) {
        long want = name.startsWith("popCnt") || name.startsWith("clz")
            || name.startsWith("ctz") ? wantCount(name, w)
            : name.startsWith("byteSwap") ? wantSwap(name, w) : wantReverse(name, w);
        require((long) p.handle().invokeExact(w) == want, name);
        cases++;
      }
    }
    System.out.println("ok positive sized conv cmp exact");
  }

  // ---------------------------------------------------------- compactness

  /** HotSpot C2 default {@code FreqInlineSize} (pinned by C2FreqInlineAuditCheck). */
  private static final int FREQ_INLINE_SIZE = HotMethodOutliner.FREQ_INLINE_SIZE;

  /**
   * Unrolled emitters that cannot fit the inline budget; pinned no-worse at
   * the measured post-fix probe sizes (the narrow {@code pext8#} loop is
   * small enough to stay under budget, so it is asserted there instead).
   * {@code pdep64#}/{@code pext64#} belong to the merged Word64Ops shard and
   * are pinned here as adjacent no-worse ceilings.
   */
  private static final Map<String, Integer> BIG_CEILINGS = Map.of(
      "pdep#", 2822,
      "pext#", 1542,
      "pdep8#", 358,
      "pdep16#", 710,
      "pdep32#", 1414,
      "pext16#", 390,
      "pext32#", 774,
      "pdep64#", 2826,
      "pext64#", 1542,
      "quotRemWord2#", 3087);

  private static Probe probeFor(String name, Primops.Emitter emitter) throws Throwable {
    Primops.Spec spec = Primops.spec(name);
    int arity = spec.arity();
    int results = spec.results();
    if (arity == 1 && results == 1) {
      return emit1(name, emitter);
    }
    if (arity == 2 && results == 1) {
      return emit2(name, emitter);
    }
    if (arity == 2 && results == 2) {
      return emitPair(name, emitter);
    }
    if (arity == 3 && results == 2) {
      return emitTriple(name, emitter);
    }
    throw new AssertionError("unexpected registered shape: " + name);
  }

  private static void compactness(boolean integrated) throws Throwable {
    check("compactness FreqInlineSize == 325", FREQ_INLINE_SIZE == 325,
        "got " + FREQ_INLINE_SIZE);
    List<String> names = new ArrayList<>(FAMILY.keySet());
    names.sort(String::compareTo);
    for (String name : names) {
      Probe probe = probeFor(name, emitterOf(name, integrated));
      int size = HotMethodOutliner.codeBytes(probe.bytes(), "op");
      System.out.println("size " + name + " = " + size + "B");
      if (BIG_CEILINGS.containsKey(name)) {
        int ceiling = BIG_CEILINGS.get(name);
        check("compactness ceiling " + name, size <= ceiling,
            size + "B > ceiling " + ceiling + "B");
        check("compactness over-budget " + name + " (non-vacuous)", size > 325,
            size + "B unexpectedly under budget; re-audit");
      } else {
        check("compactness under-budget " + name, size < 325,
            size + "B >= FreqInlineSize 325B");
      }
    }
  }

  // ---------------------------------------------------------- negative legs

  private static void mustThrowArith(String tag, MethodHandle op, long... args) {
    try {
      Object ignored;
      if (args.length == 1) {
        ignored = op.invoke(args[0]);
      } else if (args.length == 2) {
        ignored = op.invoke(args[0], args[1]);
      } else {
        ignored = op.invoke(args[0], args[1], args[2]);
      }
      throw new AssertionError(tag + " returned " + ignored + " instead of throwing");
    } catch (ArithmeticException expected) {
      cases++;
    } catch (Throwable t) {
      throw new AssertionError(tag + " threw " + t + " instead of ArithmeticException", t);
    }
  }

  private static void negative(boolean integrated) throws Throwable {
    // Every quotient/remainder lane raises on a zero divisor: never a value,
    // never StackOverflowError, exactly like the established scalar emitters.
    String[] singles = {"quotWord#", "remWord#", "quotWord64#", "remWord64#",
      "quotInt64#", "remInt64#", "quotInt8#", "remInt8#", "quotWord8#", "remWord8#",
      "quotInt16#", "remInt16#", "quotWord16#", "remWord16#",
      "quotInt32#", "remInt32#", "quotWord32#", "remWord32#"};
    for (String name : singles) {
      Probe probe = emit2(name, emitterOf(name, integrated));
      mustThrowArith("negative zero-divisor " + name, probe.handle(), 1L, 0L);
      mustThrowArith("negative zero-divisor " + name, probe.handle(), Long.MIN_VALUE, 0L);
    }
    String[] pairs = {"quotRemWord#", "quotRemInt8#", "quotRemWord8#",
      "quotRemInt16#", "quotRemWord16#", "quotRemInt32#", "quotRemWord32#"};
    for (String name : pairs) {
      Probe probe = emitPair(name, emitterOf(name, integrated));
      mustThrowArith("negative zero-divisor " + name, probe.handle(), 1L, 0L);
      mustThrowArith("negative zero-divisor " + name, probe.handle(), Long.MIN_VALUE, 0L);
    }
    // Zero-divisor parity with Long.divideUnsigned behind quotWord#/remWord#.
    for (String name : new String[] {"quotWord#", "remWord#",
        "quotWord64#", "remWord64#"}) {
      Probe probe = emit2(name, emitterOf(name, integrated));
      try {
        probe.handle().invoke(7L, 0L);
        throw new AssertionError(name + " zero divisor returned");
      } catch (ArithmeticException expected) {
        check("negative message " + name, "/ by zero".equals(expected.getMessage()),
            "message drift: " + expected.getMessage());
      }
    }
    // Double-word divide: zero divisor refuses like the scalar lanes, and a
    // high word at or above the divisor (quotient overflow) refuses with the
    // "high word" guard instead of defining a result.
    Probe qr2 = emitTriple("quotRemWord2#", emitterOf("quotRemWord2#", integrated));
    for (long h : new long[] {0, 1, 7, Long.MAX_VALUE, Long.MIN_VALUE, -1L}) {
      for (long l : new long[] {0, 1, 7, -1L}) {
        mustThrowArith("negative quotRemWord2# zero-divisor", qr2.handle(), h, l, 0L);
      }
    }
    try {
      qr2.handle().invoke(3L, 5L, 0L);
      throw new AssertionError("quotRemWord2# zero divisor returned");
    } catch (ArithmeticException expected) {
      check("negative message quotRemWord2# zero-divisor",
          "/ by zero".equals(expected.getMessage()),
          "message drift: " + expected.getMessage());
    }
    for (long d : new long[] {1, 2, 3, 7, 0xFFFFFFFFL, 0x100000000L, Long.MAX_VALUE,
        Long.MIN_VALUE, -1L}) {
      try {
        qr2.handle().invoke(d, 0L, d);
        throw new AssertionError("quotRemWord2# high>=divisor returned");
      } catch (ArithmeticException expected) {
        require(expected.getMessage() != null
            && expected.getMessage().contains("high word"),
            "overflow message drift: " + expected.getMessage());
        cases++;
      }
    }
    // Phantom narrow widths resolve nowhere and can never emit.
    for (String phantom : new String[] {"eqWord9#", "notWord9#", "quotWord9#",
        "addWordC9#", "quotRemWord9#", "plusWord9#"}) {
      check("negative phantom " + phantom,
          FAMILY.get(phantom) == null && Primops.specOrNull(phantom) == null,
          "phantom resolves");
    }
  }

  // ---------------------------------------------------------- main

  public static void main(String[] args) throws Throwable {
    boolean integrated;
    if (args.length == 0) {
      integrated = false;
    } else if (args.length == 1 && args[0].equals("--registered")) {
      integrated = true;
    } else {
      System.err.println("usage: PerfWordFamilyOpsB3Check [--registered]");
      System.exit(2);
      return;
    }
    regression(integrated);
    positiveArith(integrated);
    positiveDivide(integrated);
    positiveCarry(integrated);
    positiveTimesWord2(integrated);
    positiveQuotRem2(integrated);
    positiveBitwise64(integrated);
    positiveCounts(integrated);
    positivePdepPext(integrated);
    positiveSizedArith(integrated);
    positiveSizedQuotRem(integrated);
    positiveSizedShiftsBitops(integrated);
    positiveSizedConvCmp(integrated);
    negative(integrated);
    compactness(integrated);
    if (!FAILURES.isEmpty()) {
      System.out.println("FAILURES " + FAILURES);
      System.exit(1);
    }
    System.out.println("PerfWordFamilyOpsB3Check: PASS (" + cases + " cases"
        + (integrated ? ", registered specs" : ", family emitters")
        + ", every class verified)");
    System.out.println("perf-wordfamily-ops-b3-cases ok");
  }
}
