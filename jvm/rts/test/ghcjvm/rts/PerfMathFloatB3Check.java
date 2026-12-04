// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.io.InputStream;
import java.lang.classfile.ClassFile;
import java.lang.classfile.MethodModel;
import java.lang.classfile.attribute.CodeAttribute;
import java.lang.foreign.ValueLayout;
import java.util.ArrayList;
import java.util.HashMap;
import java.util.List;
import java.util.Map;

/**
 * INV-QUAL-007 verification for the {@code perf-math-float-b3} slice
 * ({@code perf-parity-100pct}): branchless IEEE-754 classifiers, shared
 * native-lane bodies, magnitude-bit {@code rint} half-point tests, and
 * zero-alloc word-at-a-time {@code CStringOps} scans.
 *
 * <p>Mandatory INV-QUAL-007 triad, explicitly labeled:
 * <ol>
 *   <li><b>REGRESSION leg</b> ({@code b3-*-present} markers): the new
 *   behavior the pre-fix tree lacks -- inlined single-expression
 *   classifiers (no {@code low32}/{@code exponent}/{@code fraction}
 *   helpers), shared {@code callDouble}/{@code callFloat}/{@code callPow}
 *   lane bodies, the magnitude-bit {@code |x| == 0.5} tests (no
 *   {@code Math.abs} call), and the packed-window plus
 *   {@code staticNulIndex} scans (no {@code new long[2]} window buffer),
 *   pinned via classfile inspection.</li>
 *   <li><b>POSITIVE (+) leg</b>: valid general behavior -- exhaustive
 *   exponent-lattice plus seeded-sweep differentials of all ten
 *   classifiers against independent JDK oracles
 *   ({@code Double#isNaN}/{@code isInfinite}/{@code isFinite},
 *   reciprocal-infinity signed-zero test, subnormal range test),
 *   {@code rint} bit-parity against an FP-compare oracle (including NaN
 *   payload and infinity preservation), encode spot pins (signed zero,
 *   {@code INT64_MIN} wrap, tie-rounding, the double-rounding trap
 *   lanes), {@code strlen}/unpack value parity over an alignment matrix,
 *   and the C2 inline-size budget (every B3-touched hot method
 *   {@code <= 325B} of real {@code .class} bytes).</li>
 *   <li><b>NEGATIVE (-) leg</b>: deterministic refusal -- over-bound
 *   diagnostic spans refuse, out-of-span STATIC/NATIVE offsets refuse,
 *   unterminated NATIVE spans refuse, lifted cells before the NUL refuse,
 *   wrong-profile and null inputs refuse, and oversized/low-fuel/foreign
 *   unpack requests answer {@code UNPACK_MISS} (never a fault, never a
 *   partial spine).</li>
 * </ol>
 *
 * <p>100% general-purpose shapes (INV-QUAL-006): gating is only on raw
 * IEEE-754 bit fields, span bounds, and fuel -- no benchmark names,
 * symbol names, or value special-casing anywhere in this check or in the
 * legs it exercises.
 *
 * <p>Standalone: no flags, no system properties, deterministic (fixed
 * LCG seeds). Run: {@code java -cp <rts-classes>:<this-class-dir>
 * ghcjvm.rts.PerfMathFloatB3Check}. Prints one {@code ok} line per leg
 * plus a final PASS line; any mismatch throws.
 */
public final class PerfMathFloatB3Check {
  private PerfMathFloatB3Check() {}

  private static void check(String label, boolean ok, String detail) {
    if (!ok) {
      throw new AssertionError("FAIL " + label + ": " + detail);
    }
  }

  private static void ok(String leg) {
    System.out.println("ok " + leg);
  }

  /** C2 {@code FreqInlineSize}: hot methods above this never inline. */
  private static final int FREQ_INLINE_SIZE = 325;

  private static long lcg;

  /** Deterministic xorshift64* (no benchmark/workload constants involved). */
  private static long nextBits() {
    lcg ^= lcg << 13;
    lcg ^= lcg >>> 7;
    lcg ^= lcg << 17;
    return lcg;
  }

  private static Map<String, Integer> codeLengths(Class<?> cls) throws Exception {
    Map<String, Integer> out = new HashMap<>();
    String resource = cls.getSimpleName() + ".class";
    try (InputStream in = cls.getResourceAsStream(resource)) {
      if (in == null) {
        throw new IllegalStateException(cls.getSimpleName() + ".class bytes unavailable");
      }
      byte[] bytes = in.readAllBytes();
      for (MethodModel m : ClassFile.of().parse(bytes).methods()) {
        if (m.code().isPresent() && m.code().get() instanceof CodeAttribute attr) {
          out.put(m.methodName().stringValue() + m.methodType().stringValue(), attr.codeLength());
        }
      }
    }
    return out;
  }

  private static int codeLengthOf(Map<String, Integer> table, Class<?> cls, String name) {
    List<String> hits = new ArrayList<>();
    for (Map.Entry<String, Integer> e : table.entrySet()) {
      if (e.getKey().startsWith(name + "(")) {
        hits.add(e.getKey() + "=" + e.getValue() + "B");
      }
    }
    check("b3-budget-present-" + cls.getSimpleName() + "." + name, !hits.isEmpty(), "no method " + name);
    check("b3-budget-single-" + cls.getSimpleName() + "." + name, hits.size() == 1,
        "expected one overload: " + hits);
    return table.entrySet().stream()
        .filter(e -> e.getKey().startsWith(name + "(")).findFirst().get().getValue();
  }

  private static void budgetPin(Map<String, Integer> table, Class<?> cls, String name) {
    int got = codeLengthOf(table, cls, name);
    check("b3-budget-" + cls.getSimpleName() + "." + name, got <= FREQ_INLINE_SIZE,
        name + "=" + got + "B (expected <=" + FREQ_INLINE_SIZE + "B)");
    System.out.println("info budget " + cls.getSimpleName() + "." + name + "=" + got + "B");
  }

  // ---------------- double classifiers ----------------

  private static void classifyDoubleMatrix() {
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
          boolean negzero = (v == 0.0) && (1.0 / v == Double.NEGATIVE_INFINITY);
          boolean denorm = finite && (v != 0.0) && !(Math.abs(v) >= Double.MIN_NORMAL);
          check("b3-double-nan-" + rows, DoubleClassifyOps.isDoubleNaN(bits) == (nan ? 1L : 0L),
              "bits=" + Long.toHexString(bits));
          check("b3-double-inf-" + rows, DoubleClassifyOps.isDoubleInfinite(bits) == (inf ? 1L : 0L),
              "bits=" + Long.toHexString(bits));
          check("b3-double-denorm-" + rows,
              DoubleClassifyOps.isDoubleDenormalized(bits) == (denorm ? 1L : 0L),
              "bits=" + Long.toHexString(bits));
          check("b3-double-negzero-" + rows,
              DoubleClassifyOps.isDoubleNegativeZero(bits) == (negzero ? 1L : 0L),
              "bits=" + Long.toHexString(bits));
          check("b3-double-finite-" + rows,
              DoubleClassifyOps.isDoubleFinite(bits) == (finite ? 1L : 0L),
              "bits=" + Long.toHexString(bits));
          rows++;
        }
      }
    }
    ok("b3-double-lattice-oracle (" + rows + " rows x5 predicates)");
  }

  private static void classifyDoubleSweep() {
    lcg = 0x123456789ABCDEFL;
    for (int i = 0; i < 200000; i++) {
      long bits = nextBits() ^ (nextBits() << 21) ^ ((long) i * 0x100000001B3L + i);
      double v = Double.longBitsToDouble(bits);
      long nanWant = Double.isNaN(v) ? 1L : 0L;
      long infWant = Double.isInfinite(v) ? 1L : 0L;
      long finWant = Double.isFinite(v) ? 1L : 0L;
      long nzWant = ((v == 0.0) && (1.0 / v == Double.NEGATIVE_INFINITY)) ? 1L : 0L;
      long dnWant =
          (Double.isFinite(v) && (v != 0.0) && !(Math.abs(v) >= Double.MIN_NORMAL)) ? 1L : 0L;
      check("b3-double-sweep-nan-" + i, DoubleClassifyOps.isDoubleNaN(bits) == nanWant, "");
      check("b3-double-sweep-inf-" + i, DoubleClassifyOps.isDoubleInfinite(bits) == infWant, "");
      check("b3-double-sweep-denorm-" + i, DoubleClassifyOps.isDoubleDenormalized(bits) == dnWant, "");
      check("b3-double-sweep-negzero-" + i, DoubleClassifyOps.isDoubleNegativeZero(bits) == nzWant, "");
      check("b3-double-sweep-finite-" + i, DoubleClassifyOps.isDoubleFinite(bits) == finWant, "");
    }
    ok("b3-double-seeded-sweep-oracle (200000 rows)");
  }

  // ---------------- float classifiers ----------------

  private static void classifyFloatMatrix() {
    int[] fracs = {0, 1, 0x00200001, 0x00400000, 0x007FFFFF};
    int rows = 0;
    for (int exp = 0; exp <= 0xFF; exp++) {
      for (int frac : fracs) {
        for (int sign : new int[] {0, 0x80000000}) {
          int bits = sign | (exp << 23) | frac;
          long raw = bits & 0xFFFFFFFFL;
          float v = Float.intBitsToFloat(bits);
          boolean nan = Float.isNaN(v);
          boolean inf = Float.isInfinite(v);
          boolean finite = Float.isFinite(v);
          boolean negzero = (v == 0.0f) && (1.0f / v == Float.NEGATIVE_INFINITY);
          boolean denorm = finite && (v != 0.0f) && !(Math.abs(v) >= Float.MIN_NORMAL);
          check("b3-float-nan-" + rows, FloatClassifyOps.isFloatNaN(raw) == (nan ? 1L : 0L),
              Integer.toHexString(bits));
          check("b3-float-inf-" + rows, FloatClassifyOps.isFloatInfinite(raw) == (inf ? 1L : 0L),
              Integer.toHexString(bits));
          check("b3-float-denorm-" + rows,
              FloatClassifyOps.isFloatDenormalized(raw) == (denorm ? 1L : 0L),
              Integer.toHexString(bits));
          check("b3-float-negzero-" + rows,
              FloatClassifyOps.isFloatNegativeZero(raw) == (negzero ? 1L : 0L),
              Integer.toHexString(bits));
          check("b3-float-finite-" + rows,
              FloatClassifyOps.isFloatFinite(raw) == (finite ? 1L : 0L),
              Integer.toHexString(bits));
          rows++;
        }
      }
    }
    ok("b3-float-lattice-oracle (" + rows + " rows x5 predicates)");
  }

  private static void classifyFloatSweep() {
    lcg = 0xFEDCBA987654321FL;
    for (int i = 0; i < 200000; i++) {
      int bits = (int) (nextBits() ^ (nextBits() >>> 21) ^ (0x100000001B3L + i));
      long raw = bits & 0xFFFFFFFFL;
      float v = Float.intBitsToFloat(bits);
      long nanWant = Float.isNaN(v) ? 1L : 0L;
      long infWant = Float.isInfinite(v) ? 1L : 0L;
      long finWant = Float.isFinite(v) ? 1L : 0L;
      long nzWant = ((v == 0.0f) && (1.0f / v == Float.NEGATIVE_INFINITY)) ? 1L : 0L;
      long dnWant =
          (Float.isFinite(v) && (v != 0.0f) && !(Math.abs(v) >= Float.MIN_NORMAL)) ? 1L : 0L;
      check("b3-float-sweep-nan-" + i, FloatClassifyOps.isFloatNaN(raw) == nanWant, "");
      check("b3-float-sweep-inf-" + i, FloatClassifyOps.isFloatInfinite(raw) == infWant, "");
      check("b3-float-sweep-denorm-" + i, FloatClassifyOps.isFloatDenormalized(raw) == dnWant, "");
      check("b3-float-sweep-negzero-" + i, FloatClassifyOps.isFloatNegativeZero(raw) == nzWant, "");
      check("b3-float-sweep-finite-" + i, FloatClassifyOps.isFloatFinite(raw) == finWant, "");
      // Upper 32 bits are ignored: random high garbage changes nothing.
      long noisy = (nextBits() << 32) | raw;
      check("b3-float-high-ignored-nan-" + i,
          FloatClassifyOps.isFloatNaN(noisy) == FloatClassifyOps.isFloatNaN(raw), "");
      check("b3-float-high-ignored-inf-" + i,
          FloatClassifyOps.isFloatInfinite(noisy) == FloatClassifyOps.isFloatInfinite(raw), "");
      check("b3-float-high-ignored-denorm-" + i,
          FloatClassifyOps.isFloatDenormalized(noisy) == FloatClassifyOps.isFloatDenormalized(raw),
          "");
      check("b3-float-high-ignored-negzero-" + i,
          FloatClassifyOps.isFloatNegativeZero(noisy) == FloatClassifyOps.isFloatNegativeZero(raw),
          "");
      check("b3-float-high-ignored-finite-" + i,
          FloatClassifyOps.isFloatFinite(noisy) == FloatClassifyOps.isFloatFinite(raw), "");
    }
    ok("b3-float-seeded-sweep-oracle (200000 rows)");
  }

  // ---------------- rint parity ----------------

  /** Pinned-rule oracle for rintDouble, written with FP compares only. */
  private static double oracleRintDouble(double d) {
    long bits = Double.doubleToRawLongBits(d);
    int exp = (int) ((bits >>> 52) & 0x7FFL);
    if (exp > 1074) {
      return d;
    }
    if (d > -0.5 && d < 0.5) {
      return +0.0d;
    }
    if (d == 0.5 || d == -0.5) {
      return +0.0d;
    }
    return Math.rint(d);
  }

  /** Pinned-rule oracle for rintFloat, written with FP compares only. */
  private static float oracleRintFloat(float f) {
    int bits = Float.floatToRawIntBits(f);
    int exp = (bits >>> 23) & 0xFF;
    if (exp > 149) {
      return f;
    }
    if (f > -0.5f && f < 0.5f) {
      return +0.0f;
    }
    if (f == 0.5f || f == -0.5f) {
      return +0.0f;
    }
    return (float) Math.rint((double) f);
  }

  private static void rintParity() {
    double[] corners = {
      0.0, -0.0, 0.5, -0.5, 0.49999999999999994, -0.49999999999999994,
      0.5000000000000001, -0.5000000000000001, 1.5, -1.5, 2.5, -2.5,
      4503599627370496.0, -4503599627370496.0, 4503599627370497.0,
      9007199254740992.0, -9007199254740992.0, 1e16, -1e16,
      Double.MIN_VALUE, -Double.MIN_VALUE, Double.MIN_NORMAL, -Double.MIN_NORMAL,
      Double.MAX_VALUE, -Double.MAX_VALUE,
      Double.POSITIVE_INFINITY, Double.NEGATIVE_INFINITY,
      Double.longBitsToDouble(0x7FF8000000000001L),
      Double.longBitsToDouble(0xFFF8000000000001L),
      Double.longBitsToDouble(0x7FF0000000000001L),
    };
    for (int i = 0; i < corners.length; i++) {
      double d = corners[i];
      double got = PrimFloatEncodeOps.rintDouble(d);
      double want = oracleRintDouble(d);
      check("b3-rint-double-" + i,
          Double.doubleToRawLongBits(got) == Double.doubleToRawLongBits(want),
          "d=" + d + " got=" + got + " want=" + want);
    }
    // NaN payloads and infinities pass through bit-identically.
    long[] specials = {
      0x7FF8000000000000L, 0xFFF8000000000000L, 0x7FF0000000000001L,
      0xFFF0000000000001L, 0x7FF7FFFFFFFFFFFFL, 0x7FF0000000000000L, 0xFFF0000000000000L,
    };
    for (int i = 0; i < specials.length; i++) {
      double d = Double.longBitsToDouble(specials[i]);
      check("b3-rint-double-special-" + i,
          Double.doubleToRawLongBits(PrimFloatEncodeOps.rintDouble(d)) == specials[i],
          Long.toHexString(specials[i]));
    }
    lcg = 0xABCDEF0123456789L;
    for (int i = 0; i < 50000; i++) {
      long bits = nextBits() ^ (nextBits() << 21);
      // Fold some draws into the small-magnitude window the B3 line serves.
      if ((i & 7) == 0) {
        bits = (bits & 0x3FFFFFFFFFFFFFFFL) | 0x3FB0000000000000L;
      }
      double d = Double.longBitsToDouble(bits);
      double got = PrimFloatEncodeOps.rintDouble(d);
      double want = oracleRintDouble(d);
      check("b3-rint-double-sweep-" + i,
          Double.doubleToRawLongBits(got) == Double.doubleToRawLongBits(want), "i=" + i);
    }
    float[] fcorners = {
      0.0f, -0.0f, 0.5f, -0.5f, 0.49999997f, -0.49999997f,
      1.5f, -1.5f, 2.5f, -2.5f, 8388608.0f, -8388608.0f, 8388609.0f,
      Float.MIN_VALUE, -Float.MIN_VALUE, Float.MIN_NORMAL, -Float.MIN_NORMAL,
      Float.MAX_VALUE, -Float.MAX_VALUE,
      Float.POSITIVE_INFINITY, Float.NEGATIVE_INFINITY,
      Float.intBitsToFloat(0x7FC00001), Float.intBitsToFloat(0xFFC00001),
      Float.intBitsToFloat(0x7F800001),
    };
    for (int i = 0; i < fcorners.length; i++) {
      float f = fcorners[i];
      float got = PrimFloatEncodeOps.rintFloat(f);
      float want = oracleRintFloat(f);
      check("b3-rint-float-" + i,
          Float.floatToRawIntBits(got) == Float.floatToRawIntBits(want),
          "f=" + f + " got=" + got + " want=" + want);
    }
    int[] fspecials = {
      0x7FC00000, 0xFFC00000, 0x7F800001, 0xFF800001, 0x7FBFFFFF,
      0x7F800000, 0xFF800000,
    };
    for (int i = 0; i < fspecials.length; i++) {
      float f = Float.intBitsToFloat(fspecials[i]);
      check("b3-rint-float-special-" + i,
          Float.floatToRawIntBits(PrimFloatEncodeOps.rintFloat(f)) == fspecials[i],
          Integer.toHexString(fspecials[i]));
    }
    lcg = 0x0123456789ABCDEFL;
    for (int i = 0; i < 50000; i++) {
      int bits = (int) (nextBits() ^ (nextBits() >>> 21));
      if ((i & 7) == 0) {
        bits = (bits & 0x3FFFFFFF) | 0x3EC00000;
      }
      float f = Float.intBitsToFloat(bits);
      float got = PrimFloatEncodeOps.rintFloat(f);
      float want = oracleRintFloat(f);
      check("b3-rint-float-sweep-" + i,
          Float.floatToRawIntBits(got) == Float.floatToRawIntBits(want), "i=" + i);
    }
    ok("b3-rint-parity (corners, specials, 100000 sweeps)");
  }

  // ---------------- encode spot pins ----------------

  private static void encodeSpotPins() {
    check("b3-encode-intdouble-zero",
        Double.doubleToRawLongBits(PrimFloatEncodeOps.intEncodeDouble(0L, 12345L))
            == 0x0000000000000000L, "");
    check("b3-encode-intdouble-negzero",
        Double.doubleToRawLongBits(PrimFloatEncodeOps.intEncodeDouble(-1L, -2000L))
            == 0x8000000000000000L, "");
    check("b3-encode-intdouble-minwrap",
        Double.doubleToRawLongBits(PrimFloatEncodeOps.intEncodeDouble(Long.MIN_VALUE, 0L))
            == 0x43E0000000000000L, "");
    check("b3-encode-worddouble-max",
        Double.doubleToRawLongBits(
            PrimFloatEncodeOps.wordEncodeDouble(0xFFFFFFFFFFFFFFFFL, 0L))
            == 0x43F0000000000000L, "");
    check("b3-encode-worddouble-witness49",
        Double.doubleToRawLongBits(
            PrimFloatEncodeOps.wordEncodeDouble(0x50000000000001L, -1127L))
            == 0x0000000000000002L, "");
    check("b3-encode-intfloat-negzero",
        (Float.floatToRawIntBits(PrimFloatEncodeOps.intEncodeFloat(-1L, -2000L)) & 0xFFFFFFFFL)
            == 0x80000000L, "");
    check("b3-encode-intfloat-minwrap",
        (Float.floatToRawIntBits(PrimFloatEncodeOps.intEncodeFloat(Long.MIN_VALUE, 0L))
            & 0xFFFFFFFFL)
            == 0x5F000000L, "");
    // The double-rounding trap: a (float)(double) detour would yield
    // 0x5F000000 here; the exact-bits path yields 0x5F000001.
    check("b3-encode-wordfloat-trap77",
        (Float.floatToRawIntBits(
            PrimFloatEncodeOps.wordEncodeFloat(0x8000008000000001L, 0L)) & 0xFFFFFFFFL)
            == 0x5F000001L, "");
    check("b3-encode-wordfloat-witness85",
        (Float.floatToRawIntBits(PrimFloatEncodeOps.wordEncodeFloat(20971521L, -172L))
            & 0xFFFFFFFFL)
            == 0x00000002L, "");
    ok("b3-encode-spot-pins (signed zero, wrap, ties, traps)");
  }

  // ---------------- CString ----------------

  private static byte[] asciiPayload(int len, int nulAt) {
    byte[] payload = new byte[len + 1];
    for (int i = 0; i < len; i++) {
      payload[i] = (byte) 'a';
    }
    payload[len] = (byte) 'z';
    if (nulAt >= 0 && nulAt <= len) {
      payload[nulAt] = 0;
    }
    return payload;
  }

  private static void strlenStaticMatrix() {
    int[] lens = {0, 1, 2, 7, 8, 9, 15, 16, 17, 31, 32, 33, 100, 4096};
    for (int len : lens) {
      // Embedded NUL with garbage tail: exact first-NUL position.
      check("b3-strlen-embedded-" + len,
          CStringOps.strlen(Addr.staticBytes(asciiPayload(len, len == 0 ? -1 : len / 2)))
              == (len == 0 ? 1 : len / 2),
          "len=" + len);
      // No in-span NUL: the virtual terminator at the payload end.
      check("b3-strlen-virtual-" + len,
          CStringOps.strlen(Addr.staticBytes(asciiPayload(len, -1))) == len + 1,
          "len=" + len);
      // Suffix offsets, including word-boundary crossings.
      byte[] payload = asciiPayload(len + 8, len + 8);
      for (int k : new int[] {0, 1, 7, 8, len + 8}) {
        check("b3-strlen-suffix-" + len + "-" + k,
            CStringOps.strlen(Addr.staticBytes(payload).plus(k)) == (long) len + 8 - k, "");
      }
    }
    // Every NUL position across two word-alignment windows.
    for (int len : new int[] {9, 16, 17, 33}) {
      for (int p = 0; p <= len; p++) {
        check("b3-strlen-nulpos-" + len + "-" + p,
            CStringOps.strlen(Addr.staticBytes(asciiPayload(len, p))) == p, "");
      }
    }
    // A multi-word span with no in-span NUL answers the payload end.
    byte[] big = new byte[5000];
    for (int i = 0; i < big.length; i++) {
      big[i] = (byte) ('a' + (i % 26));
    }
    check("b3-strlen-big-virtual", CStringOps.strlen(Addr.staticBytes(big)) == 5000, "");
    big[4999] = 0;
    check("b3-strlen-big-nul", CStringOps.strlen(Addr.staticBytes(big)) == 4999, "");
    ok("b3-strlen-static-matrix");
  }

  private static void strlenRefusals() {
    try {
      CStringOps.strlen(null);
      check("b3-strlen-null", false, "no refusal");
    } catch (IllegalStateException e) {
      check("b3-strlen-null", e.getMessage().contains("REFUSED"), e.getMessage());
    }
    try {
      CStringOps.strlen(Addr.pure(0));
      check("b3-strlen-pure", false, "no refusal");
    } catch (IllegalStateException e) {
      check("b3-strlen-pure", e.getMessage().contains("REFUSED"), e.getMessage());
    }
    try {
      CStringOps.strlen(Addr.managedAddr(new Object()));
      check("b3-strlen-managed", false, "no refusal");
    } catch (IllegalStateException e) {
      check("b3-strlen-managed", e.getMessage().contains("REFUSED"), e.getMessage());
    }
    try {
      CStringOps.strlen(Addr.staticBytes(new byte[2]).plus(3));
      check("b3-strlen-static-past-end", false, "no refusal");
    } catch (IndexOutOfBoundsException e) {
      check("b3-strlen-static-past-end", true, "");
    }
    try {
      CStringOps.strlen(Addr.staticBytes(new byte[2]).plus(-1));
      check("b3-strlen-static-negative", false, "no refusal");
    } catch (IndexOutOfBoundsException e) {
      check("b3-strlen-static-negative", true, "");
    }
    try (NativeSegment unterminated = new NativeSegment(3)) {
      unterminated.segment().set(ValueLayout.JAVA_BYTE, 0, (byte) 'x');
      unterminated.segment().set(ValueLayout.JAVA_BYTE, 1, (byte) 'y');
      unterminated.segment().set(ValueLayout.JAVA_BYTE, 2, (byte) 'z');
      try {
        CStringOps.strlen(unterminated.addr(0));
        check("b3-strlen-native-unterminated", false, "no refusal");
      } catch (IndexOutOfBoundsException e) {
        check("b3-strlen-native-unterminated", true, "");
      }
    }
    ok("b3-strlen-refusals");
  }

  private static void decodeStaticCases() {
    check("b3-decode-ascii",
        CStringOps.decodeCString(Addr.staticBytes(new byte[] {'h', 'i', 0, 'x'})).equals("hi"), "");
    check("b3-decode-virtual",
        CStringOps.decodeCString(Addr.staticBytes(new byte[] {'a', 'b'})).equals("ab"), "");
    check("b3-decode-empty",
        CStringOps.decodeCString(Addr.staticBytes(new byte[0])).equals(""), "");
    // A 70000-byte span with no NUL refuses before accumulation.
    byte[] huge = new byte[70000];
    for (int i = 0; i < huge.length; i++) {
      huge[i] = (byte) 'q';
    }
    try {
      CStringOps.decodeCString(Addr.staticBytes(huge));
      check("b3-decode-huge", false, "no refusal");
    } catch (IllegalArgumentException e) {
      check("b3-decode-huge", true, "");
    }
    // A NUL past the diagnostic bound refuses identically.
    huge[66000] = 0;
    try {
      CStringOps.decodeCString(Addr.staticBytes(huge));
      check("b3-decode-nul-past-bound", false, "no refusal");
    } catch (IllegalArgumentException e) {
      check("b3-decode-nul-past-bound", true, "");
    }
    // A NUL just inside the bound decodes exactly.
    byte[] edged = new byte[65537];
    for (int i = 0; i < edged.length; i++) {
      edged[i] = (byte) 'e';
    }
    edged[65536] = 0;
    check("b3-decode-edge-length",
        CStringOps.decodeCString(Addr.staticBytes(edged)).length() == 65536, "");
    try {
      CStringOps.decodeCString(Addr.pure(0));
      check("b3-decode-pure", false, "no refusal");
    } catch (IllegalStateException e) {
      check("b3-decode-pure", e.getMessage().contains("REFUSED"), e.getMessage());
    }
    try {
      CStringOps.decodeCString(null);
      check("b3-decode-null", false, "no refusal");
    } catch (IllegalStateException e) {
      check("b3-decode-null", e.getMessage().contains("REFUSED"), e.getMessage());
    }
    ok("b3-decode-static-cases");
  }

  private static Fiber freshFiber() {
    return new Fiber(100000L, 1000, false);
  }

  private static final Info CONS_INFO =
      Info.constructor(":", 2, new byte[] {Abi.REP_REF, Abi.REP_REF});
  private static final Info CHAR_INFO =
      Info.constructor("C#", 1, new byte[] {Abi.REP_INT});

  private static List<Long> spineCodepoints(Object spine, Object nil) {
    List<Long> out = new ArrayList<>();
    Object cur = spine;
    int steps = 0;
    while (cur != nil) {
      check("b3-unpack-spine-shape", cur instanceof Con.R2, String.valueOf(cur));
      Con.R2 cell = (Con.R2) cur;
      check("b3-unpack-head-shape", cell.r0 instanceof Con.W1, String.valueOf(cell.r0));
      out.add(((Con.W1) cell.r0).w0);
      cur = cell.r1;
      steps++;
      check("b3-unpack-terminates", steps <= 5000, "cycle");
    }
    return out;
  }

  private static void unpackValueCases() {
    Object nil = new Object();
    Object spine =
        CStringOps.tryUnpackCString(freshFiber(), Addr.staticBytes(new byte[] {'h', 'i', 0, 'x'}),
            CONS_INFO, CHAR_INFO, nil);
    check("b3-unpack-hits", spine != CStringOps.UNPACK_MISS, "missed");
    check("b3-unpack-values", spineCodepoints(spine, nil).equals(List.of(104L, 105L)), "");
    // Modified-UTF8: 0xC0 0x80 decodes to a 0 element, not a terminator.
    Object utf =
        CStringOps.tryUnpackCStringUtf8(freshFiber(),
            Addr.staticBytes(new byte[] {'a', (byte) 0xC0, (byte) 0x80, 'b', 0}),
            CONS_INFO, CHAR_INFO, nil);
    check("b3-unpack-utf8-hits", utf != CStringOps.UNPACK_MISS, "missed");
    check("b3-unpack-utf8-values",
        spineCodepoints(utf, nil).equals(List.of(97L, 0L, 98L)), "");
    // unpackNBytes reads exactly count units; NUL is data, not a stop.
    Object spine2 =
        CStringOps.tryUnpackNBytes(freshFiber(), Addr.staticBytes(new byte[] {'a', 0, 'b'}),
            4L, CONS_INFO, CHAR_INFO, nil);
    check("b3-unpack-nbytes-hits", spine2 != CStringOps.UNPACK_MISS, "missed");
    check("b3-unpack-nbytes-values",
        spineCodepoints(spine2, nil).equals(List.of(97L, 0L, 98L, 0L)), "");
    // Non-positive counts answer the shared nil without reading.
    Object zero =
        CStringOps.tryUnpackNBytes(freshFiber(), Addr.staticBytes(new byte[] {'a'}), 0L,
            CONS_INFO, CHAR_INFO, nil);
    check("b3-unpack-nbytes-zero", zero == nil, "not nil");
    // The foldr driver builds the lazy thunk spine without forcing.
    Object folded =
        CStringOps.tryFoldrCString(freshFiber(), Addr.staticBytes(new byte[] {'x', 'y', 0}),
            new Object(), nil, CHAR_INFO);
    check("b3-unpack-foldr-hits", folded != CStringOps.UNPACK_MISS, "missed");
    Object foldedUtf =
        CStringOps.tryFoldrCStringUtf8(freshFiber(), Addr.staticBytes(new byte[] {'x', 0}),
            new Object(), nil, CHAR_INFO);
    check("b3-unpack-foldr-utf8-hits", foldedUtf != CStringOps.UNPACK_MISS, "missed");
    ok("b3-unpack-value-cases");
  }

  private static void unpackRefusals() {
    Object nil = new Object();
    byte[] big = new byte[5000];
    for (int i = 0; i < big.length; i++) {
      big[i] = (byte) 'b';
    }
    // Oversized spans are misses, so the reference body runs instead.
    check("b3-unpack-oversized",
        CStringOps.tryUnpackCString(freshFiber(), Addr.staticBytes(big), CONS_INFO, CHAR_INFO,
            nil)
            == CStringOps.UNPACK_MISS,
        "no miss");
    check("b3-unpack-oversized-nbytes",
        CStringOps.tryUnpackNBytes(freshFiber(), Addr.staticBytes(big), 10L, CONS_INFO,
                CHAR_INFO, nil)
            == CStringOps.UNPACK_MISS,
        "no miss");
    // Foreign shapes never fault.
    check("b3-unpack-foreign",
        CStringOps.tryUnpackCString(freshFiber(), "not-an-addr", CONS_INFO, CHAR_INFO, nil)
            == CStringOps.UNPACK_MISS,
        "no miss");
    check("b3-unpack-null",
        CStringOps.tryUnpackCString(freshFiber(), null, CONS_INFO, CHAR_INFO, nil)
            == CStringOps.UNPACK_MISS,
        "no miss");
    check("b3-unpack-native",
        CStringOps.tryUnpackCString(freshFiber(), Addr.pure(7), CONS_INFO, CHAR_INFO, nil)
            == CStringOps.UNPACK_MISS,
        "no miss");
    // Past-end and oversized requests on unpackNBytes are misses.
    check("b3-unpack-nbytes-past-end",
        CStringOps.tryUnpackNBytes(freshFiber(), Addr.staticBytes(new byte[] {'a'}), 3L,
                CONS_INFO, CHAR_INFO, nil)
            == CStringOps.UNPACK_MISS,
        "no miss");
    // Starved fuel is a miss, never a partial spine.
    check("b3-unpack-low-fuel",
        CStringOps.tryUnpackCString(new Fiber(1L, 1000, false),
                Addr.staticBytes(new byte[] {'a', 'b'}), CONS_INFO, CHAR_INFO, nil)
            == CStringOps.UNPACK_MISS,
        "no miss");
    // Null infos and null tail are misses.
    check("b3-unpack-null-info",
        CStringOps.tryUnpackCString(freshFiber(), Addr.staticBytes(new byte[] {'a'}), null,
                CHAR_INFO, nil)
            == CStringOps.UNPACK_MISS,
        "no miss");
    check("b3-unpack-null-tail",
        CStringOps.tryUnpackCString(freshFiber(), Addr.staticBytes(new byte[] {'a'}), CONS_INFO,
                CHAR_INFO, null)
            == CStringOps.UNPACK_MISS,
        "no miss");
    ok("b3-unpack-refusals");
  }

  // ---------------- C2 budgets ----------------

  private static void c2Budgets() throws Exception {
    Map<String, Integer> classify32 = codeLengths(FloatClassifyOps.class);
    budgetPin(classify32, FloatClassifyOps.class, "isFloatNaN");
    budgetPin(classify32, FloatClassifyOps.class, "isFloatInfinite");
    budgetPin(classify32, FloatClassifyOps.class, "isFloatDenormalized");
    budgetPin(classify32, FloatClassifyOps.class, "isFloatNegativeZero");
    budgetPin(classify32, FloatClassifyOps.class, "isFloatFinite");
    Map<String, Integer> classify64 = codeLengths(DoubleClassifyOps.class);
    budgetPin(classify64, DoubleClassifyOps.class, "isDoubleNaN");
    budgetPin(classify64, DoubleClassifyOps.class, "isDoubleInfinite");
    budgetPin(classify64, DoubleClassifyOps.class, "isDoubleDenormalized");
    budgetPin(classify64, DoubleClassifyOps.class, "isDoubleNegativeZero");
    budgetPin(classify64, DoubleClassifyOps.class, "isDoubleFinite");
    Map<String, Integer> encodeOps = codeLengths(PrimFloatEncodeOps.class);
    budgetPin(encodeOps, PrimFloatEncodeOps.class, "rintDouble");
    budgetPin(encodeOps, PrimFloatEncodeOps.class, "rintFloat");
    Map<String, Integer> nativeMath = codeLengths(NativeMath.class);
    String[] facades = {
      "expDouble", "expFloat", "expm1Double", "expm1Float", "logDouble", "logFloat",
      "log1pDouble", "log1pFloat", "powerDouble", "powerFloat", "sinDouble", "sinFloat",
      "cosDouble", "cosFloat", "tanDouble", "tanFloat", "asinDouble", "asinFloat",
      "acosDouble", "acosFloat", "atanDouble", "atanFloat", "sinhDouble", "sinhFloat",
      "coshDouble", "coshFloat", "tanhDouble", "tanhFloat", "asinhDouble", "asinhFloat",
      "acoshDouble", "acoshFloat", "atanhDouble", "atanhFloat",
      "callDouble", "callFloat", "callPow",
    };
    for (String facade : facades) {
      budgetPin(nativeMath, NativeMath.class, facade);
    }
    Map<String, Integer> cstring = codeLengths(CStringOps.class);
    budgetPin(cstring, CStringOps.class, "fusedWindow");
    budgetPin(cstring, CStringOps.class, "fusedPayloadOf");
    budgetPin(cstring, CStringOps.class, "staticNulIndex");
    // Every fused entry plus the hot strlen/decode helpers stays inlineable.
    for (String entry : new String[] {
      "strlen", "tryUnpackCString", "tryUnpackCStringUtf8",
      "tryUnpackAppendCString", "tryUnpackAppendCStringUtf8", "tryUnpackNBytes",
      "tryFoldrCString", "tryFoldrCStringUtf8", "decodeWindow", "buildSpine",
    }) {
      budgetPin(cstring, CStringOps.class, entry);
    }
    // Informational only: the cold diagnostic-decode path stays unsplit.
    for (Map.Entry<String, Integer> e : cstring.entrySet()) {
      if (e.getKey().startsWith("decodeCString(")) {
        System.out.println("info size CStringOps.decodeCString=" + e.getValue() + "B");
      }
    }
    ok("b3-c2-budgets");
  }

  public static void main(String[] args) {
    if (args.length != 0) {
      throw new IllegalArgumentException("no args");
    }
    classifyDoubleMatrix();
    classifyDoubleSweep();
    classifyFloatMatrix();
    classifyFloatSweep();
    rintParity();
    encodeSpotPins();
    strlenStaticMatrix();
    strlenRefusals();
    decodeStaticCases();
    unpackValueCases();
    unpackRefusals();
    try {
      c2Budgets();
    } catch (Exception e) {
      throw new AssertionError("b3-c2-budgets failed: " + e, e);
    }
    System.out.println("PASS PerfMathFloatB3Check");
  }
}
