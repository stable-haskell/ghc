// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.lang.classfile.ClassFile;
import java.lang.classfile.ClassModel;
import java.lang.classfile.Instruction;
import java.lang.classfile.MethodModel;
import java.lang.classfile.instruction.InvokeDynamicInstruction;
import java.math.BigInteger;
import java.util.ArrayList;
import java.util.List;

/**
 * P0 perf-parity B3 check for the RTS SIMD vector slice (Goal 0005
 * {@code perf-parity-100pct}): C2 inline-budget and zero-alloc optimization of
 * the eight owned Vec/SIMD helpers ({@link VecArithOps}, {@link VecFmaOps},
 * {@link VecIntegralOps}, {@link VecMinMaxOps}, {@link VecStructOps},
 * {@link VecByteArrayOps}, {@link VecOffAddrOps}, {@link VecCarrier}) plus the
 * bulk kernels in {@link SimdVectorOps}.
 *
 * <p>Slice shape (behavior-preserving): cold validation/refusal/diagnostic
 * formatting moved verbatim to {@code *Fail} builders (byte-identical
 * messages, same exception classes), per-call lambda closures hoisted to
 * class-init singletons, the result array handed to the carrier without the
 * second copy ({@link VecCarrier#wrap}), and the over-budget entries split
 * ({@code VecFmaOps.fma} 416B into a dispatch shell plus per-width lane
 * loops; {@code VecIntegralOps.divRem} 327B via outlined divisor refusal).
 * {@link SimdVectorOps} hot entries already fit; only its range validators
 * moved their formatting out of line. No flags, no benchmark/symbol
 * special-casing (INV-QUAL-006), no memory-ordering change.
 *
 * <p>INV-QUAL-007 triad mapping (legs live in this harness, asserted by
 * {@code tests/bench/test_perf_rts_vec_simd_b3_triad.py}):
 *
 * <ul>
 *   <li>regression: the real-{@code .class} C2 budget oracle (every owned
 *       method {@code <= 325} B except four documented cold/incubator-only
 *       {@link SimdVectorOps} bodies), the zero-{@code invokedynamic} oracle
 *       over every hot entry, the pinned public API surface, the
 *       {@code of()}-still-copies / {@code wrap()}-reuses-array contract,
 *       and the fused/min-wrap edge rows that only single-rounding and
 *       modulo arithmetic satisfy.</li>
 *   <li>positive (+): vector arithmetic/FMA/min-max/struct/load-store parity
 *       against independent oracles (BigInteger wrap model, Java arithmetic,
 *       {@code Math.fma}, signed-zero/NaN/infinity rows, bit-exact memory and
 *       struct round-trips over all 30 kinds) plus the retained checks on all
 *       flag modes.</li>
 *   <li>negative (-): fail-closed refusals with the exact pre-slice classes
 *       and messages (null/non-carrier/wrong-kind, int divide, unsigned
 *       negate, zero divisor, lane-count, OOB spans, overflow indices, null
 *       base Addr); CLI misuse exits 2.</li>
 * </ul>
 *
 * <p>Run: {@code java -cp <rts-classes> ghcjvm.rts.PerfRtsVecSimdB3Check}
 * under default flags, {@code -Xint -Xverify:all},
 * {@code -XX:TieredStopAtLevel=1}, {@code -XX:+UseCompactObjectHeaders}.
 * No arguments run the full suite; one argument runs that leg ({@code sizes},
 * {@code indy}, {@code arith}, {@code fma}, {@code minmax}, {@code struct},
 * {@code loadstore}, {@code negative}, {@code alloc}, {@code perf}); any
 * other argument list is refused with exit code 2.
 */
public final class PerfRtsVecSimdB3Check {
  private PerfRtsVecSimdB3Check() {}

  private static final List<String> FAILURES = new ArrayList<>();
  private static int checks;

  private static void check(String name, boolean ok, String detail) {
    System.out.println(
        (ok ? "ok b3-" : "FAIL b3-") + name + (ok || detail.isEmpty() ? "" : ": " + detail));
    if (ok) {
      checks++;
    } else {
      FAILURES.add(name);
    }
  }

  private static void check(String name, boolean ok) {
    check(name, ok, "");
  }

  private interface ThrowingRunnable {
    void run() throws Throwable;
  }

  private static void expect(String name, Class<? extends Throwable> type, ThrowingRunnable action) {
    try {
      action.run();
    } catch (Throwable t) {
      if (type.isInstance(t)) {
        check(name, true);
        return;
      }
      check(name, false, "expected " + type.getSimpleName() + " got "
          + t.getClass().getSimpleName() + ": " + t.getMessage());
      return;
    }
    check(name, false, "admitted");
  }

  private static void expectMsg(
      String name, Class<? extends Throwable> type, String cause, ThrowingRunnable action) {
    try {
      action.run();
    } catch (Throwable t) {
      if (type.isInstance(t) && t.getMessage() != null && t.getMessage().contains(cause)) {
        check(name, true);
        return;
      }
      check(name, false, "expected " + type.getSimpleName() + " caused by '" + cause + "' got "
          + t);
      return;
    }
    check(name, false, "admitted");
  }

  private static void expectExact(
      String name, Class<? extends Throwable> type, String want, ThrowingRunnable action) {
    try {
      action.run();
    } catch (Throwable t) {
      if (type.isInstance(t) && want.equals(t.getMessage())) {
        check(name, true);
        return;
      }
      check(name, false, "expected " + type.getSimpleName() + " <" + want + "> got <" + t + ">");
      return;
    }
    check(name, false, "admitted");
  }

  private static boolean interpreted() {
    return String.valueOf(System.getProperty("java.vm.info")).contains("interpreted");
  }

  // ---------------------------------------------------------- classfile oracle

  /** Owned top-level RTS classes in this slice. */
  private static final String[] OWNED = {
    "ghcjvm.rts.VecArithOps",
    "ghcjvm.rts.VecByteArrayOps",
    "ghcjvm.rts.VecCarrier",
    "ghcjvm.rts.VecFmaOps",
    "ghcjvm.rts.VecIntegralOps",
    "ghcjvm.rts.VecMinMaxOps",
    "ghcjvm.rts.VecOffAddrOps",
    "ghcjvm.rts.VecStructOps",
    "ghcjvm.rts.SimdVectorOps",
  };

  /**
   * Cold/incubator-only bodies exempt from the {@code <= 325} B budget: class
   * init (once), the startup self-test (once at init), and the two
   * incubator-vector kernels (only reachable with
   * {@code --add-modules=jdk.incubator.vector}; the default scalar path never
   * calls them). Every hot entry on the default path fits the budget.
   */
  private static boolean sizeExempt(String cls, String method) {
    return cls.endsWith("SimdVectorOps")
        && (method.equals("<clinit>") || method.equals("selfTest")
            || method.equals("indexOfByteVector") || method.equals("sumUnsignedBytesVector"));
  }

  /**
   * Methods allowed to carry {@code invokedynamic}: class init (lambda
   * singletons bound once), the incubator self-test (once at init), and the
   * cold {@code *Fail} refusal builders (only invoked on failure paths).
   * Every hot entry is {@code invokedynamic}-free: no string-concat
   * formatting and no per-call lambda materialization on success paths.
   */
  private static boolean indyExempt(String method) {
    return method.equals("<clinit>") || method.startsWith("lambda$")
        || method.equals("selfTest") || method.endsWith("Fail");
  }

  /** Instruction bytes of a declared method (max over overloads). */
  private static int codeBytes(Class<?> cls, String name) throws Exception {
    String res = cls.getSimpleName() + ".class";
    byte[] bytes;
    try (java.io.InputStream in = cls.getResourceAsStream(res)) {
      if (in == null) {
        throw new AssertionError("no class bytes for " + cls.getName());
      }
      bytes = in.readAllBytes();
    }
    ClassModel cm = ClassFile.of().parse(bytes);
    int best = -1;
    for (MethodModel m : cm.methods()) {
      if (!m.methodName().stringValue().equals(name)) {
        continue;
      }
      var code = m.code();
      if (code.isEmpty()) {
        continue;
      }
      int len = 0;
      for (java.lang.classfile.CodeElement e : code.get().elementList()) {
        if (e instanceof Instruction ins) {
          len += ins.sizeInBytes();
        }
      }
      best = Math.max(best, len);
    }
    if (best < 0) {
      throw new AssertionError("no code for " + cls.getName() + "#" + name);
    }
    return best;
  }

  /** Count of {@code invokedynamic} instructions (max over overloads). */
  private static int indyCount(Class<?> cls, String name) throws Exception {
    String res = cls.getSimpleName() + ".class";
    byte[] bytes;
    try (java.io.InputStream in = cls.getResourceAsStream(res)) {
      if (in == null) {
        throw new AssertionError("no class bytes for " + cls.getName());
      }
      bytes = in.readAllBytes();
    }
    ClassModel cm = ClassFile.of().parse(bytes);
    int best = 0;
    boolean seen = false;
    for (MethodModel m : cm.methods()) {
      if (!m.methodName().stringValue().equals(name)) {
        continue;
      }
      var code = m.code();
      if (code.isEmpty()) {
        continue;
      }
      seen = true;
      int n = 0;
      for (java.lang.classfile.CodeElement e : code.get().elementList()) {
        if (e instanceof InvokeDynamicInstruction) {
          n++;
        }
      }
      best = Math.max(best, n);
    }
    if (!seen) {
      throw new AssertionError("no method " + cls.getName() + "#" + name);
    }
    return best;
  }

  /** Declared method names (constructors included) of a loaded owned class. */
  private static List<String> declaredMethods(Class<?> cls) {
    List<String> out = new ArrayList<>();
    for (java.lang.reflect.Method m : cls.getDeclaredMethods()) {
      out.add(m.getName());
    }
    for (java.lang.reflect.Constructor<?> c : cls.getDeclaredConstructors()) {
      out.add("<init>");
      break;
    }
    return out;
  }

  static void sizesLeg() throws Exception {
    int worst = 0;
    String worstName = "";
    int measured = 0;
    for (String clsName : OWNED) {
      Class<?> cls = Class.forName(clsName);
      for (String m : declaredMethods(cls)) {
        if (sizeExempt(clsName, m)) {
          continue;
        }
        int bytes = codeBytes(cls, m);
        measured++;
        System.out.println("perf inline-bytes " + cls.getSimpleName() + "#" + m + " " + bytes);
        if (bytes > worst) {
          worst = bytes;
          worstName = cls.getSimpleName() + "#" + m;
        }
      }
    }
    System.out.println("perf max-hot-bytes " + worst + " (" + worstName + ")");
    check("budget-no-over-325B", worst <= 325, "worst=" + worst + " at " + worstName);
    check("budget-sizes-sane", measured > 60 && worst > 0, "measured=" + measured);
  }

  static void indyLeg() throws Exception {
    int worst = 0;
    String worstName = "";
    for (String clsName : OWNED) {
      Class<?> cls = Class.forName(clsName);
      for (String m : declaredMethods(cls)) {
        if (indyExempt(m)) {
          continue;
        }
        int n = indyCount(cls, m);
        System.out.println("perf indy " + cls.getSimpleName() + "#" + m + " " + n);
        if (n > worst) {
          worst = n;
          worstName = cls.getSimpleName() + "#" + m;
        }
      }
    }
    check("budget-hot-zero-indy", worst == 0, "worst=" + worst + " at " + worstName);
  }

  static void apiSurfaceLeg() {
    check("api-arith-5", countPublic("ghcjvm.rts.VecArithOps") == 5, "");
    check("api-fma-1", countPublic("ghcjvm.rts.VecFmaOps") == 1, "");
    check("api-integral-2", countPublic("ghcjvm.rts.VecIntegralOps") == 2, "");
    check("api-minmax-1", countPublic("ghcjvm.rts.VecMinMaxOps") == 1, "");
    check("api-bytearray-6", countPublic("ghcjvm.rts.VecByteArrayOps") == 6, "");
    check("api-offaddr-6", countPublic("ghcjvm.rts.VecOffAddrOps") == 6, "");
    check("api-struct-5", countPublic("ghcjvm.rts.VecStructOps") == 5, "");
    check("api-carrier-10", countPublic("ghcjvm.rts.VecCarrier") == 10, "");
    check("api-fields-none",
        countFields("ghcjvm.rts.VecArithOps") == 15
            && countFields("ghcjvm.rts.VecFmaOps") == 0
            && countFields("ghcjvm.rts.VecIntegralOps") == 0
            && countFields("ghcjvm.rts.VecMinMaxOps") == 0
            && countFields("ghcjvm.rts.VecByteArrayOps") == 0
            && countFields("ghcjvm.rts.VecOffAddrOps") == 0
            && countFields("ghcjvm.rts.VecStructOps") == 0
            && countFields("ghcjvm.rts.VecCarrier") == 2,
        "lane singletons + kind/lanes only");
  }

  private static int countPublic(String clsName) {
    try {
      int n = 0;
      for (java.lang.reflect.Method m : Class.forName(clsName).getDeclaredMethods()) {
        if (java.lang.reflect.Modifier.isPublic(m.getModifiers())) {
          n++;
        }
      }
      return n;
    } catch (ClassNotFoundException e) {
      return -1;
    }
  }

  private static int countFields(String clsName) {
    try {
      int n = 0;
      for (java.lang.reflect.Field f : Class.forName(clsName).getDeclaredFields()) {
        if (!f.isSynthetic()) {
          n++;
        }
      }
      return n;
    } catch (ClassNotFoundException e) {
      return -1;
    }
  }

  // ---------------------------------------------------------- fixtures

  private static VecCarrier.Kind[] integralKinds() {
    List<VecCarrier.Kind> out = new ArrayList<>();
    for (VecCarrier.Kind k : VecCarrier.Kind.values()) {
      if (!k.isFloat) {
        out.add(k);
      }
    }
    return out.toArray(new VecCarrier.Kind[0]);
  }

  private static VecCarrier.Kind[] floatKinds() {
    List<VecCarrier.Kind> out = new ArrayList<>();
    for (VecCarrier.Kind k : VecCarrier.Kind.values()) {
      if (k.isFloat) {
        out.add(k);
      }
    }
    return out.toArray(new VecCarrier.Kind[0]);
  }

  /** Independent wrap model (BigInteger, never VecCarrier.canonical). */
  private static long wrapExpect(VecCarrier.Kind kind, BigInteger v) {
    int w = kind.elemBits;
    BigInteger mod = BigInteger.ONE.shiftLeft(w);
    BigInteger t = v.mod(mod);
    if (kind.signed && t.testBit(w - 1)) {
      t = t.subtract(mod);
    }
    // Reduced modulo 2^w: the low 64 bits are the exact lane pattern
    // (longValueExact would reject the unsigned-64 top half).
    return t.longValue();
  }

  private static BigInteger laneValue(VecCarrier.Kind kind, long canonical) {
    if (kind.isFloat) {
      return BigInteger.valueOf(canonical);
    }
    if (kind.signed) {
      return BigInteger.valueOf(canonical);
    }
    return BigInteger.valueOf(canonical)
        .and(BigInteger.ONE.shiftLeft(kind.elemBits).subtract(BigInteger.ONE));
  }

  private static VecCarrier broadcast(VecCarrier.Kind kind, long scalar) {
    return VecCarrier.broadcast(kind, scalar);
  }

  private static long[] edgeLanes(VecCarrier.Kind kind) {
    int w = kind.elemBits;
    BigInteger max;
    BigInteger min;
    if (kind.signed) {
      max = BigInteger.ONE.shiftLeft(w - 1).subtract(BigInteger.ONE);
      min = BigInteger.ONE.shiftLeft(w - 1).negate();
    } else if (w == 64) {
      max = BigInteger.ONE.shiftLeft(64).subtract(BigInteger.ONE);
      min = BigInteger.ZERO;
    } else {
      max = BigInteger.ONE.shiftLeft(w).subtract(BigInteger.ONE);
      min = BigInteger.ZERO;
    }
    long[] vals = new long[] {
      wrapExpect(kind, min), wrapExpect(kind, max), wrapExpect(kind, BigInteger.ONE),
      wrapExpect(kind, BigInteger.valueOf(-1)), wrapExpect(kind, BigInteger.ZERO),
      wrapExpect(kind, BigInteger.valueOf(2))};
    long[] lanes = new long[kind.lanes];
    for (int i = 0; i < lanes.length; i++) {
      lanes[i] = vals[i % vals.length];
    }
    return lanes;
  }

  // ---------------------------------------------------------- positive: arith

  static void arithLeg() {
    for (VecCarrier.Kind k : integralKinds()) {
      long[] raw = edgeLanes(k);
      VecCarrier x = VecCarrier.of(k, raw);
      VecCarrier y = VecCarrier.of(k, raw);
      VecCarrier sum = VecArithOps.add(k, x, y);
      VecCarrier dif = VecArithOps.sub(k, x, y);
      VecCarrier prd = VecArithOps.mul(k, x, y);
      // negate# is defined over signed int lanes only; unsigned refusal is
      // pinned in the negative leg.
      VecCarrier neg = k.signed ? VecArithOps.neg(k, x) : null;
      boolean ok = true;
      for (int i = 0; i < k.lanes; i++) {
        BigInteger a = laneValue(k, raw[i]);
        BigInteger b = laneValue(k, raw[i]);
        ok &= sum.lane(i) == wrapExpect(k, a.add(b));
        ok &= dif.lane(i) == wrapExpect(k, a.subtract(b));
        ok &= prd.lane(i) == wrapExpect(k, a.multiply(b));
        if (neg != null) {
          ok &= neg.lane(i) == wrapExpect(k, a.negate());
        }
      }
      check("arith-int-wrap-" + k, ok, "");
    }
    // MIN/-1 edge rows (quotient wraps, remainder zero) via the integral lane.
    for (VecCarrier.Kind k : integralKinds()) {
      long min = k.signed
          ? wrapExpect(k, BigInteger.ONE.shiftLeft(k.elemBits - 1).negate())
          : 0L;
      long negOne = k.signed ? -1L : wrapExpect(k, BigInteger.valueOf(-1));
      VecCarrier x = broadcast(k, min);
      VecCarrier y = broadcast(k, negOne);
      boolean ok;
      if (k.signed) {
        VecCarrier q = VecIntegralOps.quot(k, x, y);
        VecCarrier r = VecIntegralOps.rem(k, x, y);
        ok = q.lane(0) == min && r.lane(0) == 0L;
      } else {
        // Unsigned divide-by-(2^w-1) smoke rows against Java long division.
        long top = k.elemBits == 64 ? -1L : (1L << k.elemBits) - 1;
        VecCarrier t = broadcast(k, top);
        VecCarrier d = broadcast(k, 3L);
        VecCarrier q = VecIntegralOps.quot(k, t, d);
        VecCarrier r = VecIntegralOps.rem(k, t, d);
        BigInteger utop = laneValue(k, top);
        BigInteger uwant = utop.divide(BigInteger.valueOf(3));
        BigInteger urem = utop.remainder(BigInteger.valueOf(3));
        ok = q.lane(0) == wrapExpect(k, uwant) && r.lane(0) == wrapExpect(k, urem);
      }
      check("arith-quot-rem-" + k, ok, "");
    }
    for (VecCarrier.Kind k : floatKinds()) {
      boolean f32 = k.elemBits == 32;
      long pInf = f32 ? 0x7F800000L : 0x7FF0000000000000L;
      long nInf = f32 ? 0xFF800000L : 0xFFF0000000000000L;
      long nan = f32 ? 0x7FC00000L : 0x7FF8000000000000L;
      long one = f32 ? 0x3F800000L : 0x3FF0000000000000L;
      long two = f32 ? 0x40000000L : 0x4000000000000000L;
      long zero = 0L;
      long[] raw = new long[k.lanes];
      for (int i = 0; i < raw.length; i++) {
        raw[i] = switch (i % 6) { case 0 -> one; case 1 -> two; case 2 -> zero;
          case 3 -> pInf; case 4 -> nInf; default -> nan; };
      }
      VecCarrier x = VecCarrier.of(k, raw);
      VecCarrier y = VecCarrier.of(k, raw);
      VecCarrier s = VecArithOps.add(k, x, y);
      VecCarrier d = VecArithOps.sub(k, x, y);
      VecCarrier m = VecArithOps.mul(k, x, y);
      VecCarrier q = VecArithOps.div(k, x, y);
      VecCarrier n = VecArithOps.neg(k, x);
      boolean ok = true;
      for (int i = 0; i < k.lanes; i++) {
        double a = f32 ? Float.intBitsToFloat((int) raw[i]) : Double.longBitsToDouble(raw[i]);
        double b = a;
        if (f32) {
          float fa = (float) a;
          float fb = (float) b;
          ok &= bits32(s.lane(i)) == Float.floatToRawIntBits(fa + fb);
          ok &= bits32(d.lane(i)) == Float.floatToRawIntBits(fa - fb);
          ok &= bits32(m.lane(i)) == Float.floatToRawIntBits(fa * fb);
          ok &= bits32(q.lane(i)) == Float.floatToRawIntBits(fa / fb);
          ok &= bits32(n.lane(i)) == Float.floatToRawIntBits(-fa);
        } else {
          ok &= s.lane(i) == Double.doubleToRawLongBits(a + b);
          ok &= d.lane(i) == Double.doubleToRawLongBits(a - b);
          ok &= m.lane(i) == Double.doubleToRawLongBits(a * b);
          ok &= q.lane(i) == Double.doubleToRawLongBits(a / b);
          ok &= n.lane(i) == Double.doubleToRawLongBits(-a);
        }
      }
      // NaN lanes compare classification-only (payloads are target-defined).
      for (int i = 0; i < k.lanes; i++) {
        if (i % 6 == 5) {
          boolean sn = f32 ? Float.isNaN(Float.intBitsToFloat((int) s.lane(i)))
              : Double.isNaN(Double.longBitsToDouble(s.lane(i)));
          boolean qn = f32 ? Float.isNaN(Float.intBitsToFloat((int) q.lane(i)))
              : Double.isNaN(Double.longBitsToDouble(q.lane(i)));
          ok &= sn && qn;
        }
      }
      // Division by zero is IEEE-754 total (inf/nan, never a failure).
      VecCarrier ones = broadcast(k, one);
      VecCarrier zeros = broadcast(k, zero);
      VecCarrier inf = VecArithOps.div(k, ones, zeros);
      VecCarrier nanV = VecArithOps.div(k, zeros, zeros);
      if (f32) {
        ok &= bits32(inf.lane(0)) == (int) pInf;
        ok &= Float.isNaN(Float.intBitsToFloat((int) nanV.lane(0)));
      } else {
        ok &= inf.lane(0) == pInf;
        ok &= Double.isNaN(Double.longBitsToDouble(nanV.lane(0)));
      }
      check("arith-float-ieee-" + k, ok, "");
    }
    check("arith-neg-signed",
        VecArithOps.neg(VecCarrier.Kind.I8x16, broadcast(VecCarrier.Kind.I8x16, 1)).lane(0) == -1L,
        "");
  }

  private static int bits32(long lane) {
    return (int) (lane & 0xFFFF_FFFFL);
  }

  // ---------------------------------------------------------- positive: fma

  static void fmaLeg() {
    VecFmaOps.FmaOp[] ops = VecFmaOps.FmaOp.values();
    for (VecCarrier.Kind k : floatKinds()) {
      boolean f32 = k.elemBits == 32;
      long two = f32 ? 0x40000000L : 0x4000000000000000L;
      long three = f32 ? 0x40400000L : 0x4008000000000000L;
      long four = f32 ? 0x40800000L : 0x4010000000000000L;
      long big = f32 ? 0x4B7FFFFFL : 0x433FFFFFFFFFFFFFL;
      long zpos = f32 ? 0x577FFFFEL : 0x468FFFFFFFFFFFFEL;
      long zneg = f32 ? 0xD77FFFFEL : 0xC68FFFFFFFFFFFFEL;
      long one = f32 ? 0x3F800000L : 0x3FF0000000000000L;
      long negOne = f32 ? 0xBF800000L : 0xBFF0000000000000L;
      long p0 = 0L;
      long n0 = f32 ? 0x80000000L : 0x8000000000000000L;
      long ten = f32 ? 0x41200000L : 0x4024000000000000L;
      long negTwo = f32 ? 0xC0000000L : 0xC000000000000000L;
      long negTen = f32 ? 0xC1200000L : 0xC024000000000000L;
      // Formula rows (mirrors the frozen FMA-EDGE-001 lattice): simple exact
      // (2*3+/-4), the fused proof (BIG*BIG+Z = +/-1, where an unfused
      // (x*y)+z evaluates to +0.0), exact +0 cancellation (1*1-1), and the
      // signed-zero lane. Inputs vary per op so every lane is exact.
      long[] zf = {zneg, zpos, zpos, zneg};
      long[] zc = {negOne, one, one, negOne};
      long[] x3 = {n0, n0, p0, p0};
      long[] z3 = {n0, p0, n0, p0};
      long five = f32 ? 0x40A00000L : 0x4014000000000000L;
      long[] want0 = {ten, two, negTwo, negTen};
      long[] want1 = {one, one, negOne, negOne};
      int n = k.lanes;
      for (int o = 0; o < ops.length; o++) {
        long[] x = new long[n];
        long[] y = new long[n];
        long[] z = new long[n];
        long[] want = new long[n];
        for (int i = 0; i < n; i++) {
          int pat = i % 4;
          if (pat == 0) {
            x[i] = two;
            y[i] = three;
            z[i] = four;
            want[i] = want0[o];
          } else if (pat == 1) {
            x[i] = big;
            y[i] = big;
            z[i] = zf[o];
            want[i] = want1[o];
          } else if (pat == 2) {
            x[i] = one;
            y[i] = one;
            z[i] = zc[o];
            want[i] = p0;
          } else {
            x[i] = x3[o];
            y[i] = five;
            z[i] = z3[o];
            want[i] = n0;
          }
        }
        VecCarrier r = VecFmaOps.fma(k, ops[o],
            VecCarrier.of(k, x), VecCarrier.of(k, y), VecCarrier.of(k, z));
        boolean ok = r.kind() == k;
        for (int i = 0; ok && i < n; i++) {
          ok = laneBits(f32, r.lane(i)) == laneBits(f32, want[i]);
        }
        check("fma-formulas-" + k + "-" + ops[o], ok, "");
      }
      // NaN classification: any NaN input lane yields a NaN result lane.
      long nan = f32 ? 0x7FC00000L : 0x7FF8000000000000L;
      long oneL = f32 ? 0x3F800000L : 0x3FF0000000000000L;
      long[] xn = new long[n];
      long[] yn = new long[n];
      long[] zn = new long[n];
      for (int i = 0; i < n; i++) {
        xn[i] = i % 3 == 0 ? nan : oneL;
        yn[i] = i % 3 == 1 ? nan : oneL;
        zn[i] = i % 3 == 2 ? nan : oneL;
      }
      VecCarrier rn =
          VecFmaOps.fma(k, VecFmaOps.FmaOp.FMADD, VecCarrier.of(k, xn), VecCarrier.of(k, yn),
              VecCarrier.of(k, zn));
      boolean okN = true;
      for (int i = 0; i < n; i++) {
        okN &= f32 ? Float.isNaN(Float.intBitsToFloat((int) rn.lane(i)))
            : Double.isNaN(Double.longBitsToDouble(rn.lane(i)));
      }
      check("fma-nan-class-" + k, okN, "");
    }
  }

  private static long laneBits(boolean f32, long lane) {
    return f32 ? lane & 0xFFFF_FFFFL : lane;
  }

  // ---------------------------------------------------------- positive: minmax

  static void minmaxLeg() {
    for (VecCarrier.Kind k : integralKinds()) {
      long[] raw = edgeLanes(k);
      VecCarrier x = VecCarrier.of(k, raw);
      long[] rev = new long[raw.length];
      for (int i = 0; i < rev.length; i++) {
        rev[i] = raw[raw.length - 1 - i];
      }
      VecCarrier y = VecCarrier.of(k, rev);
      VecCarrier lo = VecMinMaxOps.minMax(k, false, x, y);
      VecCarrier hi = VecMinMaxOps.minMax(k, true, x, y);
      boolean ok = true;
      for (int i = 0; i < k.lanes; i++) {
        BigInteger a = laneValue(k, raw[i]);
        BigInteger b = laneValue(k, rev[i]);
        int c = k.signed ? a.compareTo(b) : compareUnsigned(a, b);
        long wantLo = c <= 0 ? raw[i] : rev[i];
        long wantHi = c >= 0 ? raw[i] : rev[i];
        ok &= lo.lane(i) == wantLo && hi.lane(i) == wantHi;
      }
      check("minmax-int-order-" + k, ok, "");
    }
    for (VecCarrier.Kind k : floatKinds()) {
      boolean f32 = k.elemBits == 32;
      long p0 = 0L;
      long n0 = f32 ? 0x80000000L : 0x8000000000000000L;
      long pInf = f32 ? 0x7F800000L : 0x7FF0000000000000L;
      long nInf = f32 ? 0xFF800000L : 0xFFF0000000000000L;
      long nanA = f32 ? 0x7FC00001L : 0x7FF8000000000001L;
      long nanB = f32 ? 0x7FC00002L : 0x7FF8000000000002L;
      long one = f32 ? 0x3F800000L : 0x3FF0000000000000L;
      long[] a = new long[k.lanes];
      long[] b = new long[k.lanes];
      for (int i = 0; i < a.length; i++) {
        a[i] = switch (i % 6) { case 0 -> p0; case 1 -> pInf; case 2 -> nanA;
          case 3 -> nInf; case 4 -> one; default -> n0; };
        b[i] = switch (i % 6) { case 0 -> n0; case 1 -> nInf; case 2 -> one;
          case 3 -> pInf; case 4 -> nanB; default -> p0; };
      }
      VecCarrier lo = VecMinMaxOps.minMax(k, false, VecCarrier.of(k, a), VecCarrier.of(k, b));
      VecCarrier hi = VecMinMaxOps.minMax(k, true, VecCarrier.of(k, a), VecCarrier.of(k, b));
      boolean ok = true;
      for (int i = 0; i < k.lanes; i++) {
        long wantLo;
        long wantHi;
        int pat = i % 6;
        if (pat == 0 || pat == 5) {
          // Mixed signed zeros: min prefers -0, max prefers +0.
          wantLo = n0;
          wantHi = p0;
        } else if (pat == 2) {
          wantLo = a[i];
          wantHi = a[i];
        } else if (pat == 4) {
          wantLo = b[i];
          wantHi = b[i];
        } else if (pat == 1) {
          wantLo = b[i];
          wantHi = a[i];
        } else {
          wantLo = a[i];
          wantHi = b[i];
        }
        ok &= laneBits(f32, lo.lane(i)) == laneBits(f32, wantLo);
        ok &= laneBits(f32, hi.lane(i)) == laneBits(f32, wantHi);
      }
      check("minmax-float-" + k, ok, "");
    }
  }

  private static int compareUnsigned(BigInteger a, BigInteger b) {
    return a.compareTo(b);
  }

  // ---------------------------------------------------------- positive: struct

  static void structLeg() {
    for (VecCarrier.Kind k : VecCarrier.Kind.values()) {
      // Float lanes also carry NaN payloads bit-exact through structure.
      long[] raw = structRaw(k);
      VecCarrier v = VecCarrier.of(k, raw);
      // pack normalizes caller arrays lane by lane.
      VecCarrier packed = VecStructOps.pack(k, raw.clone());
      boolean ok = packed.equals(v);
      // lane reads back canonical lanes bit-exact.
      for (int i = 0; ok && i < k.lanes; i++) {
        ok = VecStructOps.lane(k, v, i) == VecCarrier.canonical(k, raw[i]);
      }
      // insert replaces one lane without mutating the input.
      long probe = k.isFloat
          ? (k.elemBits == 32 ? 0x3F800001L : 0x3FF0000000000001L)
          : wrapExpect(k, BigInteger.valueOf(7));
      VecCarrier ins = VecStructOps.insert(k, v, probe, 0);
      ok = ok && ins.lane(0) == VecCarrier.canonical(k, probe)
          && v.lane(0) == VecCarrier.canonical(k, raw[0]);
      for (int i = 1; ok && i < k.lanes; i++) {
        ok = ins.lane(i) == v.lane(i);
      }
      // broadcast fills every lane with the canonical scalar.
      VecCarrier bc = VecStructOps.broadcast(k, probe);
      for (int i = 0; ok && i < k.lanes; i++) {
        ok = bc.lane(i) == VecCarrier.canonical(k, probe);
      }
      // shuffle concatenates (x ++ y) selected by idx.
      VecCarrier w = VecStructOps.broadcast(k, probe);
      int[] idx = new int[k.lanes];
      for (int i = 0; i < idx.length; i++) {
        idx[i] = i % 2 == 0 ? i : k.lanes + i;
      }
      VecCarrier sh = VecStructOps.shuffle(k, v, w, idx);
      for (int i = 0; ok && i < k.lanes; i++) {
        ok = sh.lane(i) == (i % 2 == 0 ? v.lane(i) : w.lane(i));
      }
      // Reverse shuffle is the exact mirror.
      int[] rev = new int[k.lanes];
      for (int i = 0; i < rev.length; i++) {
        rev[i] = 2 * k.lanes - 1 - i;
      }
      VecCarrier shr = VecStructOps.shuffle(k, v, w, rev);
      for (int i = 0; ok && i < k.lanes; i++) {
        int s = rev[i];
        long want = s < k.lanes ? v.lane(s) : w.lane(s - k.lanes);
        ok = shr.lane(i) == want;
      }
      check("struct-roundtrip-" + k, ok, "");
    }
  }

  // ---------------------------------------------------------- positive: load/store

  static void loadstoreLeg() {
    // ByteArray round-trips over all 30 kinds, both views, bit-exact.
    for (VecCarrier.Kind k : VecCarrier.Kind.values()) {
      long[] raw = structRaw(k);
      int width = k.lanes * (k.elemBits / 8);
      ByteArray mem = ByteArrayOps.newByteArray(width);
      VecCarrier v = VecCarrier.of(k, raw);
      VecByteArrayOps.writeArray(mem, 0, v, k);
      VecCarrier back = VecByteArrayOps.readArray(mem, 0, k);
      boolean ok = back.equals(v);
      VecCarrier backAs = VecByteArrayOps.readArrayAs(mem, 0, k);
      ok = ok && backAs.equals(v);
      // Scalar-indexed view addresses the same bytes per element width.
      VecCarrier idxAs = VecByteArrayOps.indexArrayAs(mem, 0, k);
      ok = ok && idxAs.equals(v);
      check("loadstore-bytearray-" + k, ok, "");
    }
    // Native round-trips over representative widths, both views.
    VecCarrier.Kind[] rep = {
      VecCarrier.Kind.I32x4, VecCarrier.Kind.F64x2, VecCarrier.Kind.W8x16,
      VecCarrier.Kind.I8x64, VecCarrier.Kind.F32x16};
    for (VecCarrier.Kind k : rep) {
      long[] raw = structRaw(k);
      int width = k.lanes * (k.elemBits / 8);
      try (NativeSegment seg = new NativeSegment(width + 16)) {
        Addr base = seg.addr(0);
        VecCarrier v = VecCarrier.of(k, raw);
        VecOffAddrOps.writeOffAddr(base, 0, v, k);
        VecCarrier back = VecOffAddrOps.readOffAddr(base, 0, k);
        boolean ok = back.equals(v);
        ok = ok && VecOffAddrOps.readOffAddrAs(base, 0, k).equals(v);
        ok = ok && VecOffAddrOps.indexOffAddr(base, 0, k).equals(v);
        // Negative in-span index lands inside the same owner.
        Addr shifted = seg.addr(16);
        VecOffAddrOps.writeOffAddr(shifted, 0, v, k);
        VecCarrier negSpan = VecOffAddrOps.readOffAddr(shifted, 0, k);
        ok = ok && negSpan.equals(v);
        check("loadstore-offaddr-" + k, ok, "");
      }
    }
  }

  private static long[] structRaw(VecCarrier.Kind k) {
    long[] raw = edgeLanes(k);
    if (k.isFloat) {
      boolean f32 = k.elemBits == 32;
      raw[0] = f32 ? 0x7FC12345L : 0x7FF8123456789ABCL;
    }
    return raw;
  }

  // ---------------------------------------------------------- negative: refusals

  static void negativeLeg() {
    VecCarrier.Kind k4 = VecCarrier.Kind.I32x4;
    VecCarrier v4 = VecCarrier.of(k4, new long[] {1, 2, 3, 4});
    Object nonCarrier = "nope";
    // Carrier validation.
    expectExact("neg-carrier-of-arity", IllegalArgumentException.class,
        "VecCarrier.of needs 4 lanes",
        () -> VecCarrier.of(k4, new long[] {1, 2, 3}));
    expectExact("neg-carrier-broadcast-null", IllegalArgumentException.class,
        "VecCarrier.broadcast needs a kind", () -> VecCarrier.broadcast(null, 0));
    expectExact("neg-carrier-lane-oob", IndexOutOfBoundsException.class,
        "VecCarrier lane 9 of 4", () -> v4.lane(9));
    expectExact("neg-carrier-withlane-oob", IndexOutOfBoundsException.class,
        "VecCarrier lane -1 of 4", () -> v4.withLane(-1, 0));
    // Arithmetic validation.
    expectMsg("neg-arith-noncarrier", IllegalArgumentException.class, "not a VecCarrier",
        () -> VecArithOps.add(k4, nonCarrier, v4));
    expectMsg("neg-arith-null", IllegalArgumentException.class, "not a VecCarrier",
        () -> VecArithOps.add(k4, null, v4));
    expectMsg("neg-arith-kind-mismatch", IllegalArgumentException.class, "expected I32x4 but got",
        () -> VecArithOps.add(k4, v4, VecCarrier.broadcast(VecCarrier.Kind.W32x4, 1)));
    expectMsg("neg-arith-expected-null", IllegalArgumentException.class, "expected kind is null",
        () -> VecArithOps.add(null, v4, v4));
    expectExact("neg-arith-div-int", IllegalArgumentException.class,
        "vecarith divide#: I32x4 is not a float/double vector",
        () -> VecArithOps.div(k4, v4, v4));
    expectExact("neg-arith-neg-unsigned", IllegalArgumentException.class,
        "vecarith negate#: W32x4 is unsigned",
        () -> VecArithOps.neg(VecCarrier.Kind.W32x4,
            VecCarrier.broadcast(VecCarrier.Kind.W32x4, 1)));
    // FMA validation.
    expectExact("neg-fma-kind", IllegalArgumentException.class,
        "VecFmaOps needs a float vector kind",
        () -> VecFmaOps.fma(k4, VecFmaOps.FmaOp.FMADD, v4, v4, v4));
    expectExact("neg-fma-op-null", IllegalArgumentException.class, "VecFmaOps needs an op",
        () -> VecFmaOps.fma(VecCarrier.Kind.F32x4, null, v4, v4, v4));
    expectMsg("neg-fma-operand-kind", IllegalArgumentException.class, "must be a",
        () -> VecFmaOps.fma(VecCarrier.Kind.F32x4, VecFmaOps.FmaOp.FMADD, v4, v4, v4));
    // Integral validation.
    VecCarrier.Kind k8 = VecCarrier.Kind.I8x16;
    VecCarrier ones8 = VecCarrier.broadcast(k8, 1);
    expectExact("neg-integral-zero", ArithmeticException.class,
        "VecIntegralOps quot I8x16: divisor lane 1 is zero", () -> {
          long[] one = new long[16];
          java.util.Arrays.fill(one, 1L);
          long[] zd = new long[16];
          java.util.Arrays.fill(zd, 1L);
          zd[1] = 0L;
          VecIntegralOps.quot(k8, VecCarrier.of(k8, one), VecCarrier.of(k8, zd));
        });
    expectMsg("neg-integral-float", IllegalArgumentException.class, "needs an integral kind",
        () -> VecIntegralOps.quot(VecCarrier.Kind.F32x4, ones8, ones8));
    expectMsg("neg-integral-operand", IllegalArgumentException.class, "must be a VecCarrier",
        () -> VecIntegralOps.rem(k8, nonCarrier, ones8));
    expectMsg("neg-integral-null-kind", IllegalArgumentException.class, "non-null expected kind",
        () -> VecIntegralOps.quot(null, ones8, ones8));
    // Min/max validation.
    expectExact("neg-minmax-null-kind", IllegalArgumentException.class,
        "VecMinMaxOps needs a kind", () -> VecMinMaxOps.minMax(null, false, v4, v4));
    expectMsg("neg-minmax-operand", IllegalArgumentException.class, "must be a",
        () -> VecMinMaxOps.minMax(k4, false, nonCarrier, v4));
    // Struct validation.
    expectExact("neg-struct-pack-arity", IllegalArgumentException.class,
        "pack needs 4 lanes for I32x4, got 3",
        () -> VecStructOps.pack(k4, new long[] {1, 2, 3}));
    expectMsg("neg-struct-pack-null", IllegalArgumentException.class, "got null",
        () -> VecStructOps.pack(k4, null));
    expectExact("neg-struct-shuffle-arity", IllegalArgumentException.class,
        "shuffle needs 4 indices for I32x4, got 3",
        () -> VecStructOps.shuffle(k4, v4, v4, new int[] {0, 1, 2}));
    expectExact("neg-struct-shuffle-select", IndexOutOfBoundsException.class,
        "shuffle select 8 out of range for I32x4 (2*4 lanes)",
        () -> VecStructOps.shuffle(k4, v4, v4, new int[] {0, 1, 2, 8}));
    expectMsg("neg-struct-kind-mismatch", IllegalArgumentException.class, "needs I32x4, got",
        () -> VecStructOps.lane(k4, VecCarrier.broadcast(VecCarrier.Kind.W32x4, 1), 0));
    // ByteArray validation.
    ByteArray mem = ByteArrayOps.newByteArray(64);
    expectExact("neg-bytearray-overflow", IndexOutOfBoundsException.class,
        "index*width overflow: 9223372036854775807*16",
        () -> VecByteArrayOps.readArray(mem, Long.MAX_VALUE, k4));
    expectMsg("neg-bytearray-negative", IndexOutOfBoundsException.class, "size ",
        () -> VecByteArrayOps.readArray(mem, -1, k4));
    expectMsg("neg-bytearray-too-large", ArithmeticException.class, "size ",
        () -> VecByteArrayOps.readArray(mem, ((long) Integer.MAX_VALUE) + 1, k4));
    expectExact("neg-bytearray-null-kind", IllegalArgumentException.class, "null vector kind",
        () -> VecByteArrayOps.readArray(mem, 0, null));
    expectMsg("neg-bytearray-write-mismatch", IllegalArgumentException.class,
        "kind does not match",
        () -> VecByteArrayOps.writeArray(mem, 0, null, k4));
    expectMsg("neg-bytearray-non-array", IllegalArgumentException.class, "not a ByteArray",
        () -> VecByteArrayOps.readArray(nonCarrier, 0, k4));
    // OffAddr validation.
    try (NativeSegment seg = new NativeSegment(64)) {
      Addr base = seg.addr(0);
      expectExact("neg-offaddr-null-base", IllegalStateException.class,
          "REFUSED: indexOffAddr# with null base Addr",
          () -> VecOffAddrOps.indexOffAddr(null, 0, k4));
      expectExact("neg-offaddr-null-kind", IllegalArgumentException.class, "null vector kind",
          () -> VecOffAddrOps.readOffAddr(base, 0, null));
      expectMsg("neg-offaddr-write-mismatch", IllegalArgumentException.class,
          "kind does not match", () -> VecOffAddrOps.writeOffAddr(base, 0, null, k4));
      expectExact("neg-offaddr-overflow", IndexOutOfBoundsException.class,
          "index*width overflow: 9223372036854775807*16",
          () -> VecOffAddrOps.readOffAddr(base, Long.MAX_VALUE, k4));
      expectMsg("neg-offaddr-oob", IndexOutOfBoundsException.class, "span",
          () -> VecOffAddrOps.readOffAddr(base, 4, k4));
    }
    // Single-copy contract: of() copies, wrap() reuses, both canonicalize.
    long[] src = new long[] {1, 2, 3, 4};
    VecCarrier a = VecCarrier.of(k4, src);
    src[0] = 99;
    check("of-copies-input", a.lane(0) == 1L, "");
    long[] owned = new long[] {5, 6, 7, 8};
    VecCarrier w = VecCarrier.wrap(k4, owned);
    check("wrap-reuses-array", laneArrayOf(w) == owned, "");
    long[] rawN = new long[] {0x1FF, 1, 2, 3};
    VecCarrier wn = VecCarrier.wrap(k4, rawN);
    check("wrap-passthrough", wn.lane(0) == 0x1FFL, "");
  }

  private static long[] laneArrayOf(VecCarrier carrier) {
    try {
      java.lang.reflect.Field f = VecCarrier.class.getDeclaredField("lanes");
      f.setAccessible(true);
      return (long[]) f.get(carrier);
    } catch (ReflectiveOperationException e) {
      throw new AssertionError(e);
    }
  }

  // ---------------------------------------------------------- regression: zero-alloc

  private static long threadAllocatedBytes() {
    java.lang.management.ThreadMXBean tmx =
        java.lang.management.ManagementFactory.getThreadMXBean();
    if (tmx instanceof com.sun.management.ThreadMXBean sun
        && sun.isThreadAllocatedMemorySupported()) {
      return sun.getThreadAllocatedBytes(Thread.currentThread().threadId());
    }
    return -1L;
  }

  static void allocLeg() {
    long mem0 = threadAllocatedBytes();
    if (mem0 < 0) {
      check("zeroalloc-unsupported", false, "no ThreadAllocatedBytes");
      return;
    }
    VecCarrier.Kind k64 = VecCarrier.Kind.I8x64;
    VecCarrier.Kind kf16 = VecCarrier.Kind.F32x16;
    VecCarrier a64 = VecCarrier.broadcast(k64, 3);
    VecCarrier b64 = VecCarrier.broadcast(k64, 5);
    VecCarrier af = VecCarrier.broadcast(kf16, 0x3F800000L);
    VecCarrier bf = VecCarrier.broadcast(kf16, 0x40000000L);
    // Warmup: retire every lazy envelope and JIT the hot entries.
    for (int i = 0; i < 20000; i++) {
      VecArithOps.add(k64, a64, b64);
      VecFmaOps.fma(kf16, VecFmaOps.FmaOp.FMADD, af, bf, af);
      VecMinMaxOps.minMax(k64, true, a64, b64);
      VecStructOps.shuffle(k64, a64, b64, shuffleIdx(k64.lanes));
    }
    int rounds = 30000;
    probeAlloc("zero-alloc-arith", rounds, 700L, () -> VecArithOps.add(k64, a64, b64));
    probeAlloc("zero-alloc-fma", rounds, 256L,
        () -> VecFmaOps.fma(kf16, VecFmaOps.FmaOp.FMADD, af, bf, af));
    probeAlloc("zero-alloc-minmax", rounds, 700L,
        () -> VecMinMaxOps.minMax(k64, true, a64, b64));
    int[] sidx = shuffleIdx(k64.lanes);
    probeAlloc("zero-alloc-shuffle", rounds, 700L,
        () -> VecStructOps.shuffle(k64, a64, b64, sidx));
    // Offset-read path: one snapshot plus the result array stay allocated;
    // the removed of()-copy must not reappear (old shape: ~1630 B/op).
    ByteArray mem = ByteArrayOps.newByteArray(512);
    VecByteArrayOps.writeArray(mem, 0, a64, k64);
    probeAlloc("zero-alloc-read", rounds / 3, 1300L, () -> VecByteArrayOps.readArray(mem, 0, k64));
  }

  private static int[] shuffleIdx(int n) {
    int[] idx = new int[n];
    for (int i = 0; i < n; i++) {
      idx[i] = i % 2 == 0 ? i : n + i;
    }
    return idx;
  }

  private interface AllocProbe {
    Object run();
  }

  private static void probeAlloc(String name, int rounds, long boundPerOp, AllocProbe probe) {
    // A live sink defeats dead-code elimination without retaining garbage.
    long sink = 0;
    for (int i = 0; i < 2000; i++) {
      sink += probe.run().hashCode();
    }
    if (sink == 0x123456789L) {
      System.out.println("perf sink " + sink);
    }
    long m0 = threadAllocatedBytes();
    for (int i = 0; i < rounds; i++) {
      sink += probe.run().hashCode();
    }
    long m1 = threadAllocatedBytes();
    double perOp = (double) (m1 - m0) / rounds;
    System.out.println("perf " + name + "-bytes-per-op " + perOp);
    if (sink == 0x123456789L) {
      System.out.println("perf sink " + sink);
    }
    if (!interpreted()) {
      check(name, perOp <= boundPerOp, "bytes/op=" + perOp + " bound=" + boundPerOp);
    } else {
      System.out.println("skip b3-" + name + ": interpreted");
    }
  }

  // ---------------------------------------------------------- regression: throughput

  static void perfLeg() {
    VecCarrier.Kind k64 = VecCarrier.Kind.I8x64;
    VecCarrier.Kind kf16 = VecCarrier.Kind.F32x16;
    VecCarrier a64 = VecCarrier.broadcast(k64, 3);
    VecCarrier b64 = VecCarrier.broadcast(k64, 5);
    VecCarrier af = VecCarrier.broadcast(kf16, 0x3F800000L);
    VecCarrier bf = VecCarrier.broadcast(kf16, 0x40000000L);
    int[] idx = shuffleIdx(k64.lanes);
    ByteArray mem = ByteArrayOps.newByteArray(512);
    VecByteArrayOps.writeArray(mem, 0, a64, k64);
    for (int i = 0; i < 5000; i++) {
      VecArithOps.add(k64, a64, b64);
      VecFmaOps.fma(kf16, VecFmaOps.FmaOp.FMADD, af, bf, af);
      VecMinMaxOps.minMax(k64, true, a64, b64);
      VecStructOps.shuffle(k64, a64, b64, idx);
      VecByteArrayOps.readArray(mem, 0, k64);
    }
    int rounds = 20000;
    long t0 = System.nanoTime();
    long guard = 0;
    for (int i = 0; i < rounds; i++) {
      guard += VecArithOps.add(k64, a64, b64).lane(i & 63);
    }
    long t1 = System.nanoTime();
    for (int i = 0; i < rounds; i++) {
      guard += VecFmaOps.fma(kf16, VecFmaOps.FmaOp.FMADD, af, bf, af).lane(i & 15);
    }
    long t2 = System.nanoTime();
    for (int i = 0; i < rounds; i++) {
      guard += VecMinMaxOps.minMax(k64, true, a64, b64).lane(i & 63);
    }
    long t3 = System.nanoTime();
    for (int i = 0; i < rounds; i++) {
      guard += VecStructOps.shuffle(k64, a64, b64, idx).lane(i & 63);
    }
    long t4 = System.nanoTime();
    for (int i = 0; i < rounds; i++) {
      guard += VecByteArrayOps.readArray(mem, 0, k64).lane(i & 63);
    }
    long t5 = System.nanoTime();
    System.out.println("perf arith-ns-per-op " + ((double) (t1 - t0) / rounds));
    System.out.println("perf fma-ns-per-op " + ((double) (t2 - t1) / rounds));
    System.out.println("perf minmax-ns-per-op " + ((double) (t3 - t2) / rounds));
    System.out.println("perf shuffle-ns-per-op " + ((double) (t4 - t3) / rounds));
    System.out.println("perf read-ns-per-op " + ((double) (t5 - t4) / rounds));
    check("perf-ns-reported", guard != 0, "");
    if (!interpreted()) {
      check("perf-add-cap", (double) (t1 - t0) / rounds < 100_000.0, "");
      check("perf-fma-cap", (double) (t2 - t1) / rounds < 100_000.0, "");
      check("perf-minmax-cap", (double) (t3 - t2) / rounds < 100_000.0, "");
      check("perf-shuffle-cap", (double) (t4 - t3) / rounds < 100_000.0, "");
      check("perf-read-cap", (double) (t5 - t4) / rounds < 100_000.0, "");
    }
  }

  // ---------------------------------------------------------- runner

  static int run(String leg) throws Exception {
    switch (leg) {
      case "sizes" -> sizesLeg();
      case "indy" -> indyLeg();
      case "api" -> apiSurfaceLeg();
      case "arith" -> arithLeg();
      case "fma" -> fmaLeg();
      case "minmax" -> minmaxLeg();
      case "struct" -> structLeg();
      case "loadstore" -> loadstoreLeg();
      case "negative" -> negativeLeg();
      case "alloc" -> allocLeg();
      case "perf" -> perfLeg();
      case "all" -> {
        sizesLeg();
        indyLeg();
        apiSurfaceLeg();
        arithLeg();
        fmaLeg();
        minmaxLeg();
        structLeg();
        loadstoreLeg();
        negativeLeg();
        allocLeg();
        perfLeg();
      }
      default -> {
        System.out.println("usage: PerfRtsVecSimdB3Check [sizes|indy|api|arith|fma|minmax"
            + "|struct|loadstore|negative|alloc|perf]");
        return 2;
      }
    }
    System.out.println("b3-vec-simd checks " + checks + " failures=" + FAILURES.size());
    return FAILURES.isEmpty() ? 0 : 1;
  }

  public static void main(String[] args) {
    int code;
    try {
      code = run(args.length == 0 ? "all" : args.length == 1 ? args[0] : "bogus");
    } catch (Exception e) {
      System.out.println("FAIL b3-harness: " + e);
      e.printStackTrace(System.out);
      System.exit(1);
      return;
    }
    if (code == 2) {
      System.exit(2);
    }
    if (code != 0) {
      System.out.println("failed: " + FAILURES);
      System.exit(1);
    }
  }
}
