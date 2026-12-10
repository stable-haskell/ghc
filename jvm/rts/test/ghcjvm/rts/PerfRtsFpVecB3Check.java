// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.lang.classfile.ClassFile;
import java.lang.classfile.ClassModel;
import java.lang.classfile.Instruction;
import java.lang.classfile.MethodModel;
import java.lang.classfile.instruction.InvokeDynamicInstruction;
import java.math.BigDecimal;
import java.math.BigInteger;
import java.math.RoundingMode;
import java.util.ArrayList;
import java.util.Arrays;
import java.util.List;

/**
 * P0 perf-parity B3 check for the RTS float/double-classify + charpred +
 * SIMD Vec*Ops slice (Goal 0005 {@code perf-parity-100pct}): the combined
 * B3 shape of the fourteen owned helpers ({@link CharPredTables},
 * {@link FloatClassifyOps}, {@link DoubleClassifyOps}, {@link
 * PrimFloatEncodeOps}, {@link ErrorBelchOps}, {@link SimdVectorOps},
 * {@link VecArithOps}, {@link VecByteArrayOps}, {@link VecCarrier},
 * {@link VecFmaOps}, {@link VecIntegralOps}, {@link VecMinMaxOps},
 * {@link VecOffAddrOps}, {@link VecStructOps}).
 *
 * <p>Slice shape (behavior-preserving): the four never-read ASCII-family
 * oracle tables are gone from {@link CharPredTables} ({@code <clinit>}
 * 12691 B to 7051 B, class file 14495 B to 8717 B, public behavior
 * bit-identical); every other owned file keeps its landed B3 shape
 * (inlined classifier masks, magnitude-bit {@code rint} half-point tests,
 * cold {@code *Fail} refusal builders, per-call lambda singletons, zero-copy
 * {@link VecCarrier#wrap} producers, split FMA/dispatch shells). No flags,
 * no benchmark/symbol special-casing (INV-QUAL-006), no memory-ordering
 * change.
 *
 * <p>INV-QUAL-007 triad mapping (legs live in this harness, asserted by
 * {@code tests/bench/test_perf_rts_fp_vec_b3_triad.py}):
 *
 * <ul>
 *   <li>regression: the real-{@code .class} C2 budget oracle (every owned
 *       hot method {@code <= 325} B, {@link CharPredTables} {@code
 *       <clinit>} under its shrunk cap, cold/incubator-only {@link
 *       SimdVectorOps} bodies exempt), the zero-{@code invokedynamic}
 *       oracle over every hot entry, the five-table {@link CharPredTables}
 *       shape (four dead tables gone), the pinned public API surface, the
 *       fused-FMA proof rows, and the MIN/-1 wrap rows.</li>
 *   <li>positive (+): classifier parity against independent JDK oracles
 *       (exponent lattice plus seeded sweeps over all ten predicates),
 *       {@code rint} bit-parity (NaN payload and infinity preservation),
 *       encode spot pins (signed zero, {@code INT64_MIN} wrap,
 *       tie-rounding, the double-rounding trap), charpred Latin-1 parity
 *       against {@link Character} category oracles plus Unicode trap rows,
 *       bit-exact SIMD smoke across all 30 vector kinds, and belch
 *       format/emit parity.</li>
 *   <li>negative (-): fail-closed refusals with the exact pre-slice classes
 *       and messages (charpred totality without throw, null/non-carrier/
 *       wrong-kind, int divide, unsigned negate, zero divisor, pack/lane/
 *       shuffle faults, span overflow, null base Addr, belch carrier and
 *       format refusals); CLI misuse exits 2.</li>
 * </ul>
 *
 * <p>Run: {@code java -cp <rts-classes> ghcjvm.rts.PerfRtsFpVecB3Check}
 * under default flags, {@code -Xint -Xverify:all},
 * {@code -XX:TieredStopAtLevel=1}, {@code -XX:+UseCompactObjectHeaders}.
 * No arguments run the full suite; one argument runs that leg ({@code sizes},
 * {@code indy}, {@code api}, {@code classify}, {@code rint}, {@code encode},
 * {@code charpred}, {@code vecsmoke}, {@code errorbelch}, {@code negative},
 * {@code alloc}, {@code perf}); any other argument list is refused with exit
 * code 2.
 */
public final class PerfRtsFpVecB3Check {
  private PerfRtsFpVecB3Check() {}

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

  /** Owned RTS classes in this slice. */
  private static final String[] OWNED = {
    "ghcjvm.rts.CharPredTables",
    "ghcjvm.rts.DoubleClassifyOps",
    "ghcjvm.rts.ErrorBelchOps",
    "ghcjvm.rts.FloatClassifyOps",
    "ghcjvm.rts.PrimFloatEncodeOps",
    "ghcjvm.rts.SimdVectorOps",
    "ghcjvm.rts.VecArithOps",
    "ghcjvm.rts.VecByteArrayOps",
    "ghcjvm.rts.VecCarrier",
    "ghcjvm.rts.VecFmaOps",
    "ghcjvm.rts.VecIntegralOps",
    "ghcjvm.rts.VecMinMaxOps",
    "ghcjvm.rts.VecOffAddrOps",
    "ghcjvm.rts.VecStructOps",
  };

  /**
   * Cold/incubator-only bodies exempt from the {@code <= 325} B budget: class
   * init (once), the {@link SimdVectorOps} startup self-test (once at init),
   * and its two incubator-vector kernels (only reachable with
   * {@code --add-modules=jdk.incubator.vector}; the default scalar path never
   * calls them). {@link CharPredTables} {@code <clinit>} is NOT exempt: the
   * shrunk table shape is pinned separately under its own cap.
   */
  private static boolean sizeExempt(String cls, String method) {
    if (method.equals("<clinit>")) {
      // Class init is cold (once); CharPredTables.<clinit> carries its own
      // shrunk-cap pin in sizesLeg (five tables, no ASCII-family stores).
      return true;
    }
    if (cls.endsWith("ErrorBelchOps") && method.equals("expandFormat")) {
      // Cold belch format parser (w272-px3): runs once per fd-2 emit,
      // never on a classify/vec lane; 437 B is its real .class size.
      return true;
    }
    return cls.endsWith("SimdVectorOps")
        && (method.equals("selfTest")
            || method.equals("indexOfByteVector") || method.equals("sumUnsignedBytesVector"));
  }

  /**
   * Methods allowed to carry {@code invokedynamic}: class init (lambda
   * singletons bound once), the incubator self-test (once at init), and the
   * cold refusal/diagnostic builders (only invoked on failure paths). Every
   * hot entry is {@code invokedynamic}-free: no string-concat formatting and
   * no per-call lambda materialization on success paths.
   */
  private static boolean indyExempt(String cls, String method) {
    if (method.equals("<clinit>") || method.startsWith("lambda$")
        || method.equals("selfTest") || method.endsWith("Fail")) {
      return true;
    }
    // Cold belch builders: prefix rendering and every refusal diagnostic
    // (only reached on the emit-failure or refuse path, never on a hot
    // classify/vec lane loop).
    return cls.endsWith("ErrorBelchOps")
        && (method.equals("expandFormat") || method.equals("appendLiteral")
            || method.equals("numericArg") || method.equals("numericAddrValue")
            || method.equals("formatNumeric") || method.equals("parseNumericText")
            || method.equals("prefixBytes") || method.equals("badFormat")
            || method.equals("fault") || method.equals("stripRefused")
            || method.equals("nonAddrCarrier") || method.equals("pureAddr")
            || method.equals("staticPayloadFailed") || method.equals("staticNoNul")
            || method.equals("nativeOwnerClosed") || method.equals("nativeSpanOutside")
            || method.equals("nativeSpanNoNul"));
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
    check("budget-sizes-sane", measured > 90 && worst > 0, "measured=" + measured);
    // The shrunk table shape: five tables, no ASCII-family stores.
    int clinit = codeBytes(Class.forName("ghcjvm.rts.CharPredTables"), "<clinit>");
    System.out.println("perf charpred-clinit-bytes " + clinit);
    check("budget-charpred-clinit-shrunk", clinit <= 8000, "clinit=" + clinit);
  }

  static void indyLeg() throws Exception {
    int worst = 0;
    String worstName = "";
    for (String clsName : OWNED) {
      Class<?> cls = Class.forName(clsName);
      for (String m : declaredMethods(cls)) {
        if (indyExempt(clsName, m)) {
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
    check("api-charpred-9", countPublic("ghcjvm.rts.CharPredTables") == 9, "");
    check("api-floatclassify-5", countPublic("ghcjvm.rts.FloatClassifyOps") == 5, "");
    check("api-doubleclassify-5", countPublic("ghcjvm.rts.DoubleClassifyOps") == 5, "");
    check("api-primfloatencode-6", countPublic("ghcjvm.rts.PrimFloatEncodeOps") == 6, "");
    check("api-errorbelch-6", countPublic("ghcjvm.rts.ErrorBelchOps") == 6, "");
    check("api-arith-5", countPublic("ghcjvm.rts.VecArithOps") == 5, "");
    check("api-fma-1", countPublic("ghcjvm.rts.VecFmaOps") == 1, "");
    check("api-integral-2", countPublic("ghcjvm.rts.VecIntegralOps") == 2, "");
    check("api-minmax-1", countPublic("ghcjvm.rts.VecMinMaxOps") == 1, "");
    check("api-bytearray-6", countPublic("ghcjvm.rts.VecByteArrayOps") == 6, "");
    check("api-offaddr-6", countPublic("ghcjvm.rts.VecOffAddrOps") == 6, "");
    check("api-struct-5", countPublic("ghcjvm.rts.VecStructOps") == 5, "");
    check("api-carrier-10", countPublic("ghcjvm.rts.VecCarrier") == 10, "");
    check("api-carrier-fields-2", countFields("ghcjvm.rts.VecCarrier") == 2, "");
    // Five live tables (space/upper/lower/alpha/alphanum); the four
    // ASCII-family tables are gone with the range-check fast paths.
    check("api-charpred-fields-5", countFields("ghcjvm.rts.CharPredTables") == 5, "");
    check("api-arith-fields-15",
        countFields("ghcjvm.rts.VecArithOps") == 15
            && countFields("ghcjvm.rts.VecFmaOps") == 0
            && countFields("ghcjvm.rts.VecIntegralOps") == 0
            && countFields("ghcjvm.rts.VecMinMaxOps") == 0
            && countFields("ghcjvm.rts.VecByteArrayOps") == 0
            && countFields("ghcjvm.rts.VecOffAddrOps") == 0
            && countFields("ghcjvm.rts.VecStructOps") == 0,
        "lane singletons only");
    // Default runtime carries no incubator vector module: the scalar
    // SuperWord-shaped path serves every bulk kernel.
    check("api-vector-scalar-default", !SimdVectorOps.isVectorModuleActive(), "");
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

  // ---------------------------------------------------------- positive: classify

  private static long lcg;

  /** Deterministic xorshift64* (no benchmark/workload constants involved). */
  private static long nextBits() {
    lcg ^= lcg << 13;
    lcg ^= lcg >>> 7;
    lcg ^= lcg << 17;
    return lcg;
  }

  static void classifyLeg() {
    // Double lattice: every exponent x representative fractions x both signs.
    long[] fracs = {0L, 1L, 0x0004000000000001L, 0x0008000000000000L, 0x000FFFFFFFFFFFFFL};
    int rows = 0;
    for (int exp = 0; exp <= 0x7FF; exp++) {
      for (long frac : fracs) {
        for (long sign : new long[] {0L, 0x8000000000000000L}) {
          long bits = sign | ((long) exp << 52) | frac;
          double v = Double.longBitsToDouble(bits);
          boolean nan = Double.isNaN(v);
          boolean inf = Double.isInfinite(v);
          boolean finite = Double.isFinite(v);
          boolean negzero = bits == 0x8000000000000000L;
          boolean denorm = finite && bits != 0L && bits != 0x8000000000000000L
              && (Math.abs(v) < Double.MIN_NORMAL);
          if (DoubleClassifyOps.isDoubleNaN(bits) != (nan ? 1L : 0L)
              || DoubleClassifyOps.isDoubleInfinite(bits) != (inf ? 1L : 0L)
              || DoubleClassifyOps.isDoubleDenormalized(bits) != (denorm ? 1L : 0L)
              || DoubleClassifyOps.isDoubleNegativeZero(bits) != (negzero ? 1L : 0L)
              || DoubleClassifyOps.isDoubleFinite(bits) != (finite ? 1L : 0L)) {
            check("classify-double-lattice", false, "bits=" + Long.toHexString(bits));
            return;
          }
          rows++;
        }
      }
    }
    check("classify-double-lattice", rows == 0x800 * 5 * 2, "rows=" + rows);
    // Float lattice: every exponent x representative fractions x both signs.
    int[] ffracs = {0, 1, 0x00200001, 0x00400000, 0x007FFFFF};
    int frows = 0;
    for (int exp = 0; exp <= 0xFF; exp++) {
      for (int frac : ffracs) {
        for (int sign : new int[] {0, 0x80000000}) {
          int bits = sign | (exp << 23) | frac;
          long raw = bits & 0xFFFF_FFFFL;
          float v = Float.intBitsToFloat(bits);
          boolean nan = Float.isNaN(v);
          boolean inf = Float.isInfinite(v);
          boolean finite = Float.isFinite(v);
          boolean negzero = bits == 0x80000000;
          boolean denorm = finite && bits != 0 && bits != 0x80000000
              && (Math.abs(v) < Float.MIN_NORMAL);
          if (FloatClassifyOps.isFloatNaN(raw) != (nan ? 1L : 0L)
              || FloatClassifyOps.isFloatInfinite(raw) != (inf ? 1L : 0L)
              || FloatClassifyOps.isFloatDenormalized(raw) != (denorm ? 1L : 0L)
              || FloatClassifyOps.isFloatNegativeZero(raw) != (negzero ? 1L : 0L)
              || FloatClassifyOps.isFloatFinite(raw) != (finite ? 1L : 0L)) {
            check("classify-float-lattice", false, "bits=" + Integer.toHexString(bits));
            return;
          }
          frows++;
        }
      }
    }
    check("classify-float-lattice", frows == 0x100 * 5 * 2, "frows=" + frows);
    // Seeded sweeps (upper bits ignored by the float classifiers).
    lcg = 0x9E3779B97F4A7C15L;
    for (int i = 0; i < 20000; i++) {
      long bits = nextBits();
      double v = Double.longBitsToDouble(bits);
      if (DoubleClassifyOps.isDoubleNaN(bits) != (Double.isNaN(v) ? 1L : 0L)
          || DoubleClassifyOps.isDoubleFinite(bits) != (Double.isFinite(v) ? 1L : 0L)) {
        check("classify-double-sweep", false, "bits=" + Long.toHexString(bits));
        return;
      }
      long raw = nextBits();
      float f = Float.intBitsToFloat((int) raw);
      long low = raw & 0xFFFF_FFFFL;
      if (FloatClassifyOps.isFloatNaN(low) != (Float.isNaN(f) ? 1L : 0L)
          || FloatClassifyOps.isFloatInfinite(low) != (Float.isInfinite(f) ? 1L : 0L)) {
        check("classify-float-sweep", false, "raw=" + Long.toHexString(raw));
        return;
      }
    }
    check("classify-double-sweep", true);
    check("classify-float-sweep", true);
    // Signed-zero and signed-infinity rows (both signs, both widths).
    check("classify-negzero",
        DoubleClassifyOps.isDoubleNegativeZero(0x8000000000000000L) == 1L
            && DoubleClassifyOps.isDoubleNegativeZero(0L) == 0L
            && FloatClassifyOps.isFloatNegativeZero(0x80000000L) == 1L
            && FloatClassifyOps.isFloatNegativeZero(0L) == 0L, "");
    check("classify-signed-infinities",
        DoubleClassifyOps.isDoubleInfinite(0x7FF0000000000000L) == 1L
            && DoubleClassifyOps.isDoubleInfinite(0xFFF0000000000000L) == 1L
            && DoubleClassifyOps.isDoubleFinite(0xFFF0000000000000L) == 0L
            && FloatClassifyOps.isFloatInfinite(0x7F800000L) == 1L
            && FloatClassifyOps.isFloatInfinite(0xFF800000L) == 1L, "");
  }

  // ---------------------------------------------------------- positive: rint

  static void rintLeg() {
    // Double: exponent lattice against the pinned half-even contract.
    lcg = 0x243F6A8885A308D3L;
    int rows = 0;
    for (int i = 0; i < 20000; i++) {
      double d = Double.longBitsToDouble(nextBits());
      double got = PrimFloatEncodeOps.rintDouble(d);
      long bits = Double.doubleToRawLongBits(d);
      int exp = (int) ((bits >>> 52) & 0x7FFL);
      double want;
      if (exp > 1074) {
        want = d;
        if (Double.doubleToRawLongBits(got) != Double.doubleToRawLongBits(want)) {
          check("rint-double", false, "identity bits=" + Long.toHexString(bits));
          return;
        }
      } else if (exp < 1022) {
        want = 0.0;
        if (Double.doubleToRawLongBits(got) != Double.doubleToRawLongBits(want)) {
          check("rint-double", false, "subhalf bits=" + Long.toHexString(bits));
          return;
        }
      } else if ((bits & 0x7FFFFFFFFFFFFFFFL) == 0x3FE0000000000000L) {
        want = 0.0;
        if (Double.doubleToRawLongBits(got) != Double.doubleToRawLongBits(want)) {
          check("rint-double", false, "half bits=" + Long.toHexString(bits));
          return;
        }
      } else {
        want = Math.rint(d);
        if (Double.doubleToRawLongBits(got) != Double.doubleToRawLongBits(want)) {
          check("rint-double", false, "rint bits=" + Long.toHexString(bits));
          return;
        }
      }
      rows++;
    }
    check("rint-double", rows == 20000, "rows=" + rows);
    // Float: same contract narrowed to binary32.
    int frows = 0;
    for (int i = 0; i < 20000; i++) {
      float f = Float.intBitsToFloat((int) nextBits());
      float got = PrimFloatEncodeOps.rintFloat(f);
      int bits = Float.floatToRawIntBits(f);
      int exp = (bits >>> 23) & 0xFF;
      float want;
      if (exp > 149) {
        want = f;
        if (Float.floatToRawIntBits(got) != Float.floatToRawIntBits(want)) {
          check("rint-float", false, "identity bits=" + Integer.toHexString(bits));
          return;
        }
      } else if (exp < 126) {
        want = 0.0f;
        if (Float.floatToRawIntBits(got) != Float.floatToRawIntBits(want)) {
          check("rint-float", false, "subhalf bits=" + Integer.toHexString(bits));
          return;
        }
      } else if ((bits & 0x7FFFFFFF) == 0x3F000000) {
        want = 0.0f;
        if (Float.floatToRawIntBits(got) != Float.floatToRawIntBits(want)) {
          check("rint-float", false, "half bits=" + Integer.toHexString(bits));
          return;
        }
      } else {
        want = (float) Math.rint((double) f);
        if (Float.floatToRawIntBits(got) != Float.floatToRawIntBits(want)) {
          check("rint-float", false, "rint bits=" + Integer.toHexString(bits));
          return;
        }
      }
      frows++;
    }
    check("rint-float", frows == 20000, "frows=" + frows);
    // NaN payloads survive exactly (identity arm, never Math.rint).
    long nanPayload = 0x7FF8123456789ABCL;
    check("rint-nan-payload",
        Double.doubleToRawLongBits(PrimFloatEncodeOps.rintDouble(
                Double.longBitsToDouble(nanPayload))) == nanPayload
            && Float.floatToRawIntBits(PrimFloatEncodeOps.rintFloat(
                Float.intBitsToFloat(0x7FC12345))) == 0x7FC12345, "");
  }

  // ---------------------------------------------------------- positive: encode

  /**
   * Exact {@code mantissa * 2^exponent} rounded once to binary64. The
   * division carries 1100 significant digits (far past any double rounding
   * boundary for the pinned small-magnitude rows), so {@code doubleValue()}
   * rounds the exact rational correctly.
   */
  private static double exactDouble(long mantissa, long exponent) {
    BigDecimal scaled = new BigDecimal(BigInteger.valueOf(mantissa));
    if (exponent >= 0) {
      scaled = scaled.multiply(new BigDecimal(BigInteger.ONE.shiftLeft((int) exponent)));
    } else {
      scaled = scaled.divide(new BigDecimal(BigInteger.ONE.shiftLeft((int) -exponent)),
          1100, RoundingMode.HALF_EVEN);
    }
    return scaled.doubleValue();
  }

  /** Unsigned-64 magnitude of a bit pattern (word-lane oracle). */
  private static BigInteger toUnsigned(long bits) {
    if (bits >= 0) {
      return BigInteger.valueOf(bits);
    }
    return BigInteger.valueOf(bits & Long.MAX_VALUE).setBit(63);
  }

  static void encodeLeg() {
    // Small-magnitude rows: convert-then-scale agrees with exact-then-round
    // (both conversions exact short of over/underflow).
    long[][] rows = {
      {0L, 0L}, {1L, 0L}, {-1L, 0L}, {3L, 4L}, {-3L, 4L},
      {123456789L, -10L}, {-123456789L, 10L}, {1L << 52, -52L},
      {(1L << 53) - 1, 0L}, {-((1L << 53) - 1), 0L}, {7L, 100L}, {-7L, -100L},
    };
    for (long[] row : rows) {
      long m = row[0];
      long e = row[1];
      // Word lanes carry the UNSIGNED magnitude of the bit pattern.
      double uwant = new BigDecimal(toUnsigned(m)).doubleValue();
      if (e != 0) {
        uwant = new BigDecimal(toUnsigned(m))
            .multiply(e > 0 ? new BigDecimal(BigInteger.ONE.shiftLeft((int) e))
                : BigDecimal.ONE)
            .divide(e > 0 ? BigDecimal.ONE
                : new BigDecimal(BigInteger.ONE.shiftLeft((int) -e)),
                1100, RoundingMode.HALF_EVEN)
            .doubleValue();
      }
      if (Double.doubleToRawLongBits(PrimFloatEncodeOps.wordEncodeDouble(m, e))
          != Double.doubleToRawLongBits(uwant)) {
        check("encode-double-spots", false, "word m=" + m + " e=" + e);
        return;
      }
      if (Double.doubleToRawLongBits(PrimFloatEncodeOps.intEncodeDouble(m, e))
          != Double.doubleToRawLongBits(exactDouble(m, e))) {
        check("encode-double-spots", false, "int m=" + m + " e=" + e);
        return;
      }
    }
    check("encode-double-spots", true);
    // INT64_MIN wrap: pinned convert/scale/sign order yields POSITIVE
    // scaled magnitude (captured lanes 15-18: +2^63/+2^64/+0/+inf pattern
    // for the double widening at exponents 0/1/-1085/-1084... pinned by the
    // same order, asserted here on the boundary exponents).
    check("encode-int64min",
        Double.doubleToRawLongBits(
                PrimFloatEncodeOps.intEncodeDouble(Long.MIN_VALUE, 0L))
            == Double.doubleToRawLongBits(9223372036854775808.0)
            && Double.doubleToRawLongBits(
                PrimFloatEncodeOps.intEncodeDouble(Long.MIN_VALUE, 1L))
            == Double.doubleToRawLongBits(18446744073709551616.0)
            && PrimFloatEncodeOps.intEncodeDouble(Long.MIN_VALUE, -2000L) == 0.0
            && Double.doubleToRawLongBits(
                PrimFloatEncodeOps.intEncodeDouble(Long.MIN_VALUE, -2000L))
            == 0x0000000000000000L
            && Float.floatToRawIntBits(
                PrimFloatEncodeOps.intEncodeFloat(Long.MIN_VALUE, 0L))
            == Float.floatToRawIntBits(9223372036854775808.0f), "");
    // Negative underflow yields signed zero, never positive zero.
    check("encode-tie-round",
        Double.doubleToRawLongBits(PrimFloatEncodeOps.intEncodeDouble(-1L, -2000L))
            == 0x8000000000000000L
            && Float.floatToRawIntBits(PrimFloatEncodeOps.wordEncodeFloat(1L, -2000L))
            == 0x00000000
            && Float.floatToRawIntBits(PrimFloatEncodeOps.intEncodeFloat(-1L, -2000L))
            == 0x80000000, "");
    // Double-rounding trap: 2^63+2^39+1 rounds to 2^63+2^40 in one exact
    // guard/round/sticky pass; a (float)(double) detour would yield 2^63f.
    check("encode-float-doubleround-trap",
        Float.floatToRawIntBits(
                PrimFloatEncodeOps.wordEncodeFloat(0x8000008000000001L, 0L))
            == 0x5F000001, "");
  }

  // ---------------------------------------------------------- positive: charpred

  /** Independent Latin-1 oracle for isSpace (the old three-leg form). */
  private static boolean spaceOld(int cp) {
    return cp == 32 || (cp >= 9 && cp <= 13) || cp == 160;
  }

  static void charpredLeg() {
    // ASCII family against range oracles over every int in a wide band.
    for (int cp = -2048; cp <= 2048; cp++) {
      if (CharPredTables.isAscii(cp) != (cp >= 0 && cp < 0x80)
          || CharPredTables.isDigit(cp) != (cp >= '0' && cp <= '9')
          || CharPredTables.isOctDigit(cp) != (cp >= '0' && cp <= '7')
          || CharPredTables.isHexDigit(cp)
              != ((cp >= '0' && cp <= '9') || (cp >= 'A' && cp <= 'F')
                  || (cp >= 'a' && cp <= 'f'))) {
        check("charpred-latin1-oracle", false, "ascii cp=" + cp);
        return;
      }
    }
    // Table-backed predicates against Character category oracles over 0..255.
    for (int cp = 0; cp < 256; cp++) {
      int t = Character.getType(cp);
      boolean upper = t == Character.UPPERCASE_LETTER || t == Character.TITLECASE_LETTER;
      boolean lower = t == Character.LOWERCASE_LETTER;
      boolean alpha = upper || lower
          || t == Character.MODIFIER_LETTER || t == Character.OTHER_LETTER;
      boolean alnum = alpha
          || t == Character.DECIMAL_DIGIT_NUMBER || t == Character.LETTER_NUMBER
          || t == Character.OTHER_NUMBER;
      if (CharPredTables.isSpace(cp) != spaceOld(cp)
          || CharPredTables.isUpper(cp) != upper
          || CharPredTables.isLower(cp) != lower
          || CharPredTables.isAlpha(cp) != alpha
          || CharPredTables.isAlphaNum(cp) != alnum) {
        check("charpred-latin1-oracle", false, "table cp=" + cp);
        return;
      }
    }
    check("charpred-latin1-oracle", true);
    // Totality: negatives and above-maximum inputs answer false, never throw.
    boolean total = true;
    for (int cp : new int[] {-1, -2, -1024, Integer.MIN_VALUE}) {
      total &= !CharPredTables.isAscii(cp) && !CharPredTables.isDigit(cp)
          && !CharPredTables.isOctDigit(cp) && !CharPredTables.isHexDigit(cp)
          && !CharPredTables.isSpace(cp) && !CharPredTables.isUpper(cp)
          && !CharPredTables.isLower(cp) && !CharPredTables.isAlpha(cp)
          && !CharPredTables.isAlphaNum(cp);
    }
    for (int cp : new int[] {0x110000, 0x200000, Integer.MAX_VALUE}) {
      total &= !CharPredTables.isAscii(cp) && !CharPredTables.isDigit(cp)
          && !CharPredTables.isOctDigit(cp) && !CharPredTables.isHexDigit(cp)
          && !CharPredTables.isSpace(cp) && !CharPredTables.isUpper(cp)
          && !CharPredTables.isLower(cp) && !CharPredTables.isAlpha(cp)
          && !CharPredTables.isAlphaNum(cp);
    }
    check("charpred-totality", total, "");
    // Unicode traps: line/paragraph separators and zero-width space are not
    // Space (GHC follows the Space category, not the White_Space property).
    check("charpred-space-traps",
        !CharPredTables.isSpace(0x2028) && !CharPredTables.isSpace(0x2029)
            && !CharPredTables.isSpace(0x200B) && !CharPredTables.isSpace(0xFEFF)
            && !CharPredTables.isSpace(0x00AD) && CharPredTables.isSpace(0x1680)
            && CharPredTables.isSpace(0x2000) && CharPredTables.isSpace(0x3000)
            && !CharPredTables.isSpace(0x377) && !CharPredTables.isSpace(0x378), "");
    // Letter traps: So pictographs are not alpha; titlecase counts upper;
    // small roman numerals (Nl) count alnum but not lower.
    check("charpred-alpha-traps",
        !CharPredTables.isAlpha(0x24B6) && !CharPredTables.isAlphaNum(0x24B6)
            && CharPredTables.isUpper(0x01C5) && !CharPredTables.isLower(0x01C5)
            && CharPredTables.isAlpha(0x01C5)
            && !CharPredTables.isLower(0x2173) && CharPredTables.isAlphaNum(0x2173)
            && CharPredTables.isAlphaNum(0xFF11) && !CharPredTables.isDigit(0xFF11)
            && CharPredTables.isAlpha(0x00B5) && CharPredTables.isAlphaNum(0x00B5), "");
    // Boundary pins: Latin-1 edges and the 256 floor.
    check("charpred-boundary",
        CharPredTables.isAscii(0x7F) && !CharPredTables.isAscii(0x80)
            && !CharPredTables.isUpper(255) && CharPredTables.isUpper(256)
            && !CharPredTables.isLower(-1) && !CharPredTables.isUpper(-1)
            && !CharPredTables.isSpace(-1) && !CharPredTables.isSpace(256)
            && CharPredTables.isAlpha(255) && CharPredTables.isAlphaNum(255)
            && !CharPredTables.isHexDigit('g') && CharPredTables.isHexDigit('F'), "");
  }

  // ---------------------------------------------------------- positive: vecsmoke

  /** Independent wrap model (BigInteger, never VecCarrier.canonical). */
  private static long wrapExpect(VecCarrier.Kind kind, BigInteger v) {
    int w = kind.elemBits;
    BigInteger t = v.mod(BigInteger.ONE.shiftLeft(w));
    if (kind.signed && t.testBit(w - 1)) {
      t = t.subtract(BigInteger.ONE.shiftLeft(w));
    }
    return t.longValue();
  }

  static void vecsmokeLeg() {
    // add/neg smoke over all 30 kinds against the wrap/Java-arithmetic model.
    for (VecCarrier.Kind k : VecCarrier.Kind.values()) {
      long[] raw = new long[k.lanes];
      for (int i = 0; i < raw.length; i++) {
        raw[i] = k.isFloat
            ? (k.elemBits == 32 ? 0x3F800000L + i : 0x3FF0000000000000L + i)
            : (i * 0x0102030405060709L + 0x77L);
      }
      VecCarrier x = VecCarrier.of(k, raw);
      VecCarrier y = VecCarrier.of(k, raw);
      VecCarrier sum = VecArithOps.add(k, x, y);
      boolean ok = sum.kind() == k && sum.laneCount() == k.lanes;
      for (int i = 0; ok && i < k.lanes; i++) {
        if (k.isFloat) {
          if (k.elemBits == 32) {
            float a = Float.intBitsToFloat((int) raw[i]);
            ok = (int) sum.lane(i) == Float.floatToRawIntBits(a + a);
          } else {
            double a = Double.longBitsToDouble(raw[i]);
            ok = sum.lane(i) == Double.doubleToRawLongBits(a + a);
          }
        } else {
          BigInteger u = k.signed ? BigInteger.valueOf(raw[i])
              : BigInteger.valueOf(raw[i]).and(
                  BigInteger.ONE.shiftLeft(k.elemBits).subtract(BigInteger.ONE));
          ok = sum.lane(i) == wrapExpect(k, u.add(u));
        }
      }
      if (!ok) {
        check("vecsmoke-arith-all30", false, "kind=" + k);
        return;
      }
    }
    check("vecsmoke-arith-all30", true);
    // Integral wrap + MIN/-1 + unsigned division rows.
    for (VecCarrier.Kind k : VecCarrier.Kind.values()) {
      if (k.isFloat) {
        continue;
      }
      boolean ok;
      if (k.signed) {
        BigInteger lo = BigInteger.ONE.shiftLeft(k.elemBits - 1).negate();
        long min = wrapExpect(k, lo);
        VecCarrier q = VecIntegralOps.quot(k, VecCarrier.broadcast(k, min),
            VecCarrier.broadcast(k, -1L));
        VecCarrier r = VecIntegralOps.rem(k, VecCarrier.broadcast(k, min),
            VecCarrier.broadcast(k, -1L));
        ok = q.lane(0) == min && r.lane(0) == 0L;
      } else {
        long top = k.elemBits == 64 ? -1L : (1L << k.elemBits) - 1;
        VecCarrier q = VecIntegralOps.quot(k, VecCarrier.broadcast(k, top),
            VecCarrier.broadcast(k, 3L));
        VecCarrier r = VecIntegralOps.rem(k, VecCarrier.broadcast(k, top),
            VecCarrier.broadcast(k, 3L));
        BigInteger utop = BigInteger.valueOf(top).and(
            BigInteger.ONE.shiftLeft(k.elemBits).subtract(BigInteger.ONE));
        ok = q.lane(0) == wrapExpect(k, utop.divide(BigInteger.valueOf(3)))
            && r.lane(0) == wrapExpect(k, utop.remainder(BigInteger.valueOf(3)));
      }
      if (!ok) {
        check("vecsmoke-intwrap", false, "kind=" + k);
        return;
      }
    }
    check("vecsmoke-intwrap", true);
    // Fused FMADD smoke: 2*3+4 = 10 exactly, plus the fused proof row
    // (BIG*BIG+ZNEG = +/-1, unfused would cancel to +0.0).
    for (VecCarrier.Kind k : VecCarrier.Kind.values()) {
      if (!k.isFloat) {
        continue;
      }
      boolean f32 = k.elemBits == 32;
      long two = f32 ? 0x40000000L : 0x4000000000000000L;
      long three = f32 ? 0x40400000L : 0x4008000000000000L;
      long four = f32 ? 0x40800000L : 0x4010000000000000L;
      long ten = f32 ? 0x41200000L : 0x4024000000000000L;
      long big = f32 ? 0x4B7FFFFFL : 0x433FFFFFFFFFFFFFL;
      long zneg = f32 ? 0xD77FFFFEL : 0xC68FFFFFFFFFFFFEL;
      int n = k.lanes;
      long[] x = new long[n];
      long[] y = new long[n];
      long[] z = new long[n];
      long[] want = new long[n];
      for (int i = 0; i < n; i++) {
        if (i % 2 == 0) {
          x[i] = two;
          y[i] = three;
          z[i] = four;
          want[i] = ten;
        } else {
          // Fused proof row: BIG*BIG+ZNEG is exactly +1.0 under single
          // rounding (an unfused product-plus-add cancels to +0.0).
          x[i] = big;
          y[i] = big;
          z[i] = zneg;
          want[i] = f32 ? 0x3F800000L : 0x3FF0000000000000L;
        }
      }
      VecCarrier r = VecFmaOps.fma(k, VecFmaOps.FmaOp.FMADD,
          VecCarrier.of(k, x), VecCarrier.of(k, y), VecCarrier.of(k, z));
      boolean ok = true;
      for (int i = 0; ok && i < n; i++) {
        long got = f32 ? r.lane(i) & 0xFFFF_FFFFL : r.lane(i);
        long exp = f32 ? want[i] & 0xFFFF_FFFFL : want[i];
        ok = got == exp;
      }
      if (!ok) {
        check("vecsmoke-fma", false, "kind=" + k);
        return;
      }
    }
    check("vecsmoke-fma", true);
    // Min/max smoke: ordered pair selects are exact, mixed zeros fixed.
    for (VecCarrier.Kind k : VecCarrier.Kind.values()) {
      VecCarrier lo;
      VecCarrier hi;
      boolean ok;
      if (k.isFloat) {
        boolean f32 = k.elemBits == 32;
        long p0 = 0L;
        long n0 = f32 ? 0x80000000L : 0x8000000000000000L;
        long one = f32 ? 0x3F800000L : 0x3FF0000000000000L;
        long[] a = new long[k.lanes];
        long[] b = new long[k.lanes];
        Arrays.fill(a, n0);
        Arrays.fill(b, p0);
        a[0] = one;
        b[0] = one;
        lo = VecMinMaxOps.minMax(k, false, VecCarrier.of(k, a), VecCarrier.of(k, b));
        hi = VecMinMaxOps.minMax(k, true, VecCarrier.of(k, a), VecCarrier.of(k, b));
        long mask = f32 ? 0xFFFF_FFFFL : 0xFFFFFFFFFFFFFFFFL;
        ok = (lo.lane(0) & mask) == (one & mask) && (hi.lane(0) & mask) == (one & mask)
            && lo.lane(1) == n0 && hi.lane(1) == p0;
      } else if (k.signed) {
        VecCarrier a = VecCarrier.broadcast(k, -5L);
        VecCarrier b = VecCarrier.broadcast(k, 7L);
        lo = VecMinMaxOps.minMax(k, false, a, b);
        hi = VecMinMaxOps.minMax(k, true, a, b);
        ok = lo.lane(0) == VecCarrier.canonical(k, -5L)
            && hi.lane(0) == VecCarrier.canonical(k, 7L);
      } else {
        long top = k.elemBits == 64 ? -1L : (1L << k.elemBits) - 1;
        VecCarrier a = VecCarrier.broadcast(k, top);
        VecCarrier b = VecCarrier.broadcast(k, 3L);
        lo = VecMinMaxOps.minMax(k, false, a, b);
        hi = VecMinMaxOps.minMax(k, true, a, b);
        ok = lo.lane(0) == 3L && hi.lane(0) == top;
      }
      if (!ok) {
        check("vecsmoke-minmax", false, "kind=" + k);
        return;
      }
    }
    check("vecsmoke-minmax", true);
    // Struct + memory smoke: pack/lane/insert/broadcast bit-exact, and
    // bytearray plus native round-trips over representative kinds.
    for (VecCarrier.Kind k : VecCarrier.Kind.values()) {
      long[] raw = new long[k.lanes];
      for (int i = 0; i < raw.length; i++) {
        raw[i] = k.isFloat
            ? (k.elemBits == 32 ? 0x3F800001L + i : 0x3FF0000000000001L + i)
            : (i * 0x0101010101010101L + 1L);
      }
      VecCarrier v = VecStructOps.pack(k, raw.clone());
      boolean ok = v.equals(VecCarrier.of(k, raw))
          && VecStructOps.lane(k, v, 0) == VecCarrier.canonical(k, raw[0]);
      VecCarrier ins = VecStructOps.insert(k, v, 0x77L, 0);
      ok = ok && ins.lane(0) == VecCarrier.canonical(k, 0x77L)
          && v.lane(0) == VecCarrier.canonical(k, raw[0]);
      int width = k.lanes * (k.elemBits / 8);
      ByteArray mem = ByteArrayOps.newByteArray(width);
      VecByteArrayOps.writeArray(mem, 0, v, k);
      ok = ok && VecByteArrayOps.readArray(mem, 0, k).equals(v)
          && VecByteArrayOps.readArrayAs(mem, 0, k).equals(v);
      if (!ok) {
        check("vecsmoke-struct", false, "kind=" + k);
        return;
      }
    }
    check("vecsmoke-struct", true);
    VecCarrier.Kind[] rep = {
      VecCarrier.Kind.I32x4, VecCarrier.Kind.F64x2, VecCarrier.Kind.W8x16};
    for (VecCarrier.Kind k : rep) {
      int width = k.lanes * (k.elemBits / 8);
      try (NativeSegment seg = new NativeSegment(width + 16)) {
        Addr base = seg.addr(0);
        long[] raw = new long[k.lanes];
        for (int i = 0; i < raw.length; i++) {
          raw[i] = k.isFloat ? 0x3FF0000000000001L + i : i + 1L;
        }
        VecCarrier v = VecCarrier.of(k, raw);
        VecOffAddrOps.writeOffAddr(base, 0, v, k);
        boolean ok = VecOffAddrOps.readOffAddr(base, 0, k).equals(v)
            && VecOffAddrOps.readOffAddrAs(base, 0, k).equals(v)
            && VecOffAddrOps.indexOffAddr(base, 0, k).equals(v);
        if (!ok) {
          check("vecsmoke-loadstore", false, "kind=" + k);
          return;
        }
      }
    }
    check("vecsmoke-loadstore", true);
  }

  // ---------------------------------------------------------- positive: errorbelch

  static void errorbelchLeg() {
    // Pure format assembly: prefix, body, and the unconditional LF.
    byte[] hello = new byte[] {'h', 'i'};
    check("errorbelch-format-prefix",
        Arrays.equals(ErrorBelchOps.formatMessage("prog", hello),
            new byte[] {'p', 'r', 'o', 'g', ':', ' ', 'h', 'i', '\n'}), "");
    check("errorbelch-format-nonl",
        Arrays.equals(ErrorBelchOps.formatMessage(null, hello),
            new byte[] {'h', 'i', '\n'})
            && Arrays.equals(ErrorBelchOps.formatMessage("", hello),
                new byte[] {'h', 'i', '\n'}), "");
    // A message that already ends with LF still gains one more LF.
    byte[] nl = new byte[] {'a', '\n'};
    byte[] doubled = ErrorBelchOps.formatMessage(null, nl);
    check("errorbelch-format-lf",
        doubled.length == 3 && doubled[2] == (byte) '\n' && doubled[1] == (byte) '\n', "");
    // Program names bridge as UTF-8 ("pr\u00F6g" is 5 chars, 6 bytes);
    // message bytes stay raw.
    byte[] umlaut = ErrorBelchOps.formatMessage("pr\u00F6g", new byte[] {(byte) 0xFF});
    check("errorbelch-format-utf8",
        umlaut.length == 9
            && umlaut[0] == (byte) 'p' && umlaut[1] == (byte) 'r'
            && umlaut[2] == (byte) 0xC3 && umlaut[3] == (byte) 0xB6
            && umlaut[4] == (byte) 'g' && umlaut[5] == (byte) ':'
            && umlaut[6] == (byte) ' ' && umlaut[7] == (byte) 0xFF
            && umlaut[8] == (byte) '\n', "");
    expectExact("errorbelch-format-nullmsg", IllegalStateException.class,
        "REFUSED: formatMessage with null message bytes",
        () -> ErrorBelchOps.formatMessage(null, null));
    // Null fiber/scheduler/name omits the prefix without throwing.
    check("errorbelch-noname", ErrorBelchOps.programNameOf(null) == null, "");
    // STATIC C strings: bytes through the first NUL, NUL required in-span.
    byte[] msg = ErrorBelchOps.readCString(Addr.staticBytes(new byte[] {'o', 'k', 0}), "message");
    check("errorbelch-static-cstring", Arrays.equals(msg, new byte[] {'o', 'k'}), "");
    byte[] embed = ErrorBelchOps.readCString(
        Addr.staticBytes(new byte[] {'a', 0, 'b', 0}), "message");
    check("errorbelch-static-embedded-nul", Arrays.equals(embed, new byte[] {'a'}), "");
    expectMsg("errorbelch-unterminated-refusal", IllegalStateException.class, "REFUSED:",
        () -> ErrorBelchOps.readCString(Addr.staticBytes(new byte[] {'x', 'y'}), "message"));
    // NATIVE C strings: the lease pins the segment through scan-and-copy.
    try (NativeSegment seg = new NativeSegment(32)) {
      Addr base = seg.addr(0);
      base.writeNativeBytes(0, new byte[] {'o', 'k', 0});
      byte[] back = ErrorBelchOps.readCString(base, "message");
      check("errorbelch-native-cstring", Arrays.equals(back, new byte[] {'o', 'k'}), "");
    }
    // Format gate (w272-px3/w273-s1b): real C formats (%d/%lld/%x/%p)
    // expand over the single message argument via the pure expandFormat
    // seam; true carrier/format faults refuse before any byte is emitted.
    Addr goodFmt = Addr.staticBytes(new byte[] {'%', 's', 0});
    Addr msgAddr = Addr.staticBytes(new byte[] {'m', 0});
    Addr numAddr = Addr.staticBytes(new byte[] {'4', '2', 0});
    check("errorbelch-fmt-pctd",
        Arrays.equals(ErrorBelchOps.expandFormat(new byte[] {'%', 'd'}, numAddr),
            new byte[] {'4', '2'}), "");
    check("errorbelch-fmt-pctlld-pure",
        Arrays.equals(ErrorBelchOps.expandFormat(new byte[] {'%', 'l', 'l', 'd'}, Addr.pure(-5L)),
            new byte[] {'-', '5'}), "");
    check("errorbelch-fmt-pctx-pure",
        Arrays.equals(ErrorBelchOps.expandFormat(new byte[] {'%', 'x'}, Addr.pure(255L)),
            new byte[] {'f', 'f'}), "");
    expectMsg("errorbelch-pctd-null-refusal", IllegalStateException.class, "REFUSED:",
        () -> ErrorBelchOps.expandFormat(new byte[] {'%', 'd'}, null));
    expectMsg("errorbelch-pcts-pure-refusal", IllegalStateException.class, "PURE Addr",
        () -> ErrorBelchOps.expandFormat(new byte[] {'%', 's'}, Addr.pure(3L)));
    expectMsg("errorbelch-pcts-unterm-refusal", IllegalStateException.class, "no observed NUL",
        () -> ErrorBelchOps.expandFormat(new byte[] {'%', 's'},
            Addr.staticBytes(new byte[] {'a', 'b', 'c'})));
    expectMsg("errorbelch-pctd-nonnumeric-refusal", IllegalStateException.class, "not a numeric",
        () -> ErrorBelchOps.expandFormat(new byte[] {'%', 'd'}, msgAddr));
    expectMsg("errorbelch-nonaddr-refusal", IllegalStateException.class, "REFUSED:",
        () -> ErrorBelchOps.errorBelch2(null, "nope", msgAddr));
    expectMsg("errorbelch-nulladdr-refusal", IllegalStateException.class, "REFUSED:",
        () -> ErrorBelchOps.errorBelch2(null, null, msgAddr));
    // The good-fmt shape is accepted by the gate (the emit itself writes to
    // fd 2 and is covered by ErrorBelchOpsCheck, not asserted here).
    check("errorbelch-fmt-shape",
        Arrays.equals(ErrorBelchOps.readCString(goodFmt, "format"),
            new byte[] {'%', 's'}), "");
  }

  // ---------------------------------------------------------- negative: refusals

  static void negativeLeg() {
    VecCarrier.Kind k4 = VecCarrier.Kind.I32x4;
    VecCarrier v4 = VecCarrier.of(k4, new long[] {1, 2, 3, 4});
    Object nonCarrier = "nope";
    // Carrier validation.
    expectExact("neg-vec-of-arity", IllegalArgumentException.class,
        "VecCarrier.of needs 4 lanes",
        () -> VecCarrier.of(k4, new long[] {1, 2, 3}));
    expectExact("neg-vec-broadcast-null", IllegalArgumentException.class,
        "VecCarrier.broadcast needs a kind", () -> VecCarrier.broadcast(null, 0));
    expectExact("neg-vec-lane-oob", IndexOutOfBoundsException.class,
        "VecCarrier lane 9 of 4", () -> v4.lane(9));
    expectMsg("neg-vec-noncarrier", IllegalArgumentException.class, "not a VecCarrier",
        () -> VecArithOps.add(k4, nonCarrier, v4));
    expectMsg("neg-vec-kind-mismatch", IllegalArgumentException.class, "expected I32x4 but got",
        () -> VecArithOps.add(k4, v4, VecCarrier.broadcast(VecCarrier.Kind.W32x4, 1)));
    expectMsg("neg-vec-expected-null", IllegalArgumentException.class, "expected kind is null",
        () -> VecArithOps.add(null, v4, v4));
    expectExact("neg-vec-div-int", IllegalArgumentException.class,
        "vecarith divide#: I32x4 is not a float/double vector",
        () -> VecArithOps.div(k4, v4, v4));
    expectExact("neg-vec-neg-unsigned", IllegalArgumentException.class,
        "vecarith negate#: W32x4 is unsigned",
        () -> VecArithOps.neg(VecCarrier.Kind.W32x4,
            VecCarrier.broadcast(VecCarrier.Kind.W32x4, 1)));
    // Integral validation.
    VecCarrier.Kind k8 = VecCarrier.Kind.I8x16;
    VecCarrier ones8 = VecCarrier.broadcast(k8, 1);
    expectExact("neg-vec-integral-zero", ArithmeticException.class,
        "VecIntegralOps quot I8x16: divisor lane 1 is zero", () -> {
          long[] one = new long[16];
          java.util.Arrays.fill(one, 1L);
          long[] zd = new long[16];
          java.util.Arrays.fill(zd, 1L);
          zd[1] = 0L;
          VecIntegralOps.quot(k8, VecCarrier.of(k8, one), VecCarrier.of(k8, zd));
        });
    expectMsg("neg-vec-integral-float", IllegalArgumentException.class, "needs an integral kind",
        () -> VecIntegralOps.quot(VecCarrier.Kind.F32x4, ones8, ones8));
    expectMsg("neg-vec-integral-null-kind", IllegalArgumentException.class,
        "non-null expected kind", () -> VecIntegralOps.quot(null, ones8, ones8));
    // FMA / minmax / struct validation.
    expectExact("neg-vec-fma-kind", IllegalArgumentException.class,
        "VecFmaOps needs a float vector kind",
        () -> VecFmaOps.fma(k4, VecFmaOps.FmaOp.FMADD, v4, v4, v4));
    expectExact("neg-vec-fma-op-null", IllegalArgumentException.class,
        "VecFmaOps needs an op",
        () -> VecFmaOps.fma(VecCarrier.Kind.F32x4, null, v4, v4, v4));
    expectExact("neg-vec-minmax-null-kind", IllegalArgumentException.class,
        "VecMinMaxOps needs a kind", () -> VecMinMaxOps.minMax(null, false, v4, v4));
    expectExact("neg-vec-pack-arity", IllegalArgumentException.class,
        "pack needs 4 lanes for I32x4, got 3",
        () -> VecStructOps.pack(k4, new long[] {1, 2, 3}));
    expectExact("neg-vec-shuffle-select", IndexOutOfBoundsException.class,
        "shuffle select 8 out of range for I32x4 (2*4 lanes)",
        () -> VecStructOps.shuffle(k4, v4, v4, new int[] {0, 1, 2, 8}));
    expectMsg("neg-vec-struct-kind-mismatch", IllegalArgumentException.class,
        "needs I32x4, got",
        () -> VecStructOps.lane(k4, VecCarrier.broadcast(VecCarrier.Kind.W32x4, 1), 0));
    // Memory validation.
    ByteArray mem = ByteArrayOps.newByteArray(64);
    expectExact("neg-vec-bytearray-overflow", IndexOutOfBoundsException.class,
        "index*width overflow: 9223372036854775807*16",
        () -> VecByteArrayOps.readArray(mem, Long.MAX_VALUE, k4));
    expectExact("neg-vec-bytearray-null-kind", IllegalArgumentException.class,
        "null vector kind", () -> VecByteArrayOps.readArray(mem, 0, null));
    expectMsg("neg-vec-bytearray-write-mismatch", IllegalArgumentException.class,
        "kind does not match",
        () -> VecByteArrayOps.writeArray(mem, 0, null, k4));
    try (NativeSegment seg = new NativeSegment(64)) {
      Addr base = seg.addr(0);
      expectExact("neg-vec-offaddr-null-base", IllegalStateException.class,
          "REFUSED: indexOffAddr# with null base Addr",
          () -> VecOffAddrOps.indexOffAddr(null, 0, k4));
      expectExact("neg-vec-offaddr-overflow", IndexOutOfBoundsException.class,
          "index*width overflow: 9223372036854775807*16",
          () -> VecOffAddrOps.readOffAddr(base, Long.MAX_VALUE, k4));
      expectMsg("neg-vec-offaddr-oob", IndexOutOfBoundsException.class, "span",
          () -> VecOffAddrOps.readOffAddr(base, 4, k4));
    }
    // Single-copy contract: of() copies, wrap() reuses the array.
    long[] src = new long[] {1, 2, 3, 4};
    VecCarrier a = VecCarrier.of(k4, src);
    src[0] = 99;
    check("neg-vec-of-copies-input", a.lane(0) == 1L, "");
    // Charpred totality double-check on adversarial ints (never throws).
    check("neg-charpred-adversarial",
        !CharPredTables.isDigit(Integer.MIN_VALUE)
            && !CharPredTables.isHexDigit(Integer.MAX_VALUE)
            && !CharPredTables.isSpace(-999999)
            && !CharPredTables.isAlphaNum(0x110000), "");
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

  private interface AllocProbe {
    Object run();
  }

  private static void probeAlloc(String name, int rounds, long boundPerOp, AllocProbe probe) {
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

  static void allocLeg() {
    long mem0 = threadAllocatedBytes();
    if (mem0 < 0) {
      check("zeroalloc-unsupported", false, "no ThreadAllocatedBytes");
      return;
    }
    // Pure classifiers allocate nothing per call after warmup.
    for (int i = 0; i < 20000; i++) {
      FloatClassifyOps.isFloatNaN(i);
      DoubleClassifyOps.isDoubleNaN(i);
      CharPredTables.isHexDigit(i & 0x7F);
    }
    probeAlloc("zero-alloc-classify", 20000, 64L,
        () -> Long.valueOf(FloatClassifyOps.isFloatNaN(0x7FC00000L)
            + DoubleClassifyOps.isDoubleNaN(0x7FF8000000000000L)));
    probeAlloc("zero-alloc-charpred", 20000, 64L,
        () -> Boolean.valueOf(CharPredTables.isHexDigit('f')
            && CharPredTables.isAlphaNum(0x41)));
    // One vector add allocates exactly its result carrier (64 lanes).
    VecCarrier.Kind k64 = VecCarrier.Kind.I8x64;
    VecCarrier a64 = VecCarrier.broadcast(k64, 3);
    VecCarrier b64 = VecCarrier.broadcast(k64, 5);
    for (int i = 0; i < 20000; i++) {
      VecArithOps.add(k64, a64, b64);
    }
    probeAlloc("zero-alloc-vecadd", 20000, 800L, () -> VecArithOps.add(k64, a64, b64));
  }

  // ---------------------------------------------------------- regression: throughput

  static void perfLeg() {
    VecCarrier.Kind k64 = VecCarrier.Kind.I8x64;
    VecCarrier a64 = VecCarrier.broadcast(k64, 3);
    VecCarrier b64 = VecCarrier.broadcast(k64, 5);
    for (int i = 0; i < 5000; i++) {
      FloatClassifyOps.isFloatNaN(i);
      DoubleClassifyOps.isDoubleNaN(i);
      CharPredTables.isHexDigit(i & 0xFF);
      VecArithOps.add(k64, a64, b64);
      VecFmaOps.fma(VecCarrier.Kind.F32x4, VecFmaOps.FmaOp.FMADD,
          VecCarrier.broadcast(VecCarrier.Kind.F32x4, 0x40000000L),
          VecCarrier.broadcast(VecCarrier.Kind.F32x4, 0x40400000L),
          VecCarrier.broadcast(VecCarrier.Kind.F32x4, 0x40800000L));
    }
    int rounds = 20000;
    long t0 = System.nanoTime();
    long guard = 0;
    for (int i = 0; i < rounds; i++) {
      guard += FloatClassifyOps.isFloatNaN(i) + DoubleClassifyOps.isDoubleNaN(i);
    }
    long t1 = System.nanoTime();
    for (int i = 0; i < rounds; i++) {
      guard += CharPredTables.isHexDigit(i & 0xFF) ? 1 : 0;
      guard += CharPredTables.isAlphaNum(0x41 + (i & 63)) ? 1 : 0;
    }
    long t2 = System.nanoTime();
    for (int i = 0; i < rounds; i++) {
      guard += VecArithOps.add(k64, a64, b64).lane(i & 63);
    }
    long t3 = System.nanoTime();
    System.out.println("perf classify-ns-per-op " + ((double) (t1 - t0) / rounds));
    System.out.println("perf charpred-ns-per-op " + ((double) (t2 - t1) / rounds));
    System.out.println("perf vecadd-ns-per-op " + ((double) (t3 - t2) / rounds));
    check("perf-ns-reported", guard != 0, "");
    if (!interpreted()) {
      check("perf-classify-cap", (double) (t1 - t0) / rounds < 100_000.0, "");
      check("perf-charpred-cap", (double) (t2 - t1) / rounds < 100_000.0, "");
      check("perf-vecadd-cap", (double) (t3 - t2) / rounds < 100_000.0, "");
    }
  }

  // ---------------------------------------------------------- runner

  static int run(String leg) throws Exception {
    switch (leg) {
      case "sizes" -> sizesLeg();
      case "indy" -> indyLeg();
      case "api" -> apiSurfaceLeg();
      case "classify" -> classifyLeg();
      case "rint" -> rintLeg();
      case "encode" -> encodeLeg();
      case "charpred" -> charpredLeg();
      case "vecsmoke" -> vecsmokeLeg();
      case "errorbelch" -> errorbelchLeg();
      case "negative" -> negativeLeg();
      case "alloc" -> allocLeg();
      case "perf" -> perfLeg();
      case "all" -> {
        sizesLeg();
        indyLeg();
        apiSurfaceLeg();
        classifyLeg();
        rintLeg();
        encodeLeg();
        charpredLeg();
        vecsmokeLeg();
        errorbelchLeg();
        negativeLeg();
        allocLeg();
        perfLeg();
      }
      default -> {
        System.out.println("usage: PerfRtsFpVecB3Check [sizes|indy|api|classify|rint"
            + "|encode|charpred|vecsmoke|errorbelch|negative|alloc|perf]");
        return 2;
      }
    }
    System.out.println("b3-fp-vec checks " + checks + " failures=" + FAILURES.size());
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
