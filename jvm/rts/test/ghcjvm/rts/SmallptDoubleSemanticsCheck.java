// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

/**
 * Smallpt-class Double/Word64 differential semantics (Goal 0005 P0).
 *
 * <p>Covers the exact RTS lanes {@code real/smallpt} rides, with fixed
 * oracles captured from native GHC 9.14 (Stable Haskell Edition) on
 * aarch64-darwin: Word64 RNG core ({@code concatWord}/{@code rand48_step}),
 * {@code castWord64ToDouble#} roundtrips, Double arithmetic bits
 * ({@code +,-,*,/,sqrt,sin,cos,pow}, negZero/Infinity/NaN predicates),
 * {@code readDoubleArray#}/{@code writeDoubleArray#} element lanes,
 * {@code Word8ArrayAsDouble#} byte-offset lanes, Word64 element lanes, and
 * the {@code Data.STRef.Unboxed} state-machine shape
 * ({@code newByteArray(8)} + index-0 Word64 read/write + LCG step).
 *
 * <p>All expectations are 100% general IEEE-754 / wraparound-integer facts:
 * no benchmark, symbol, or constant special-casing (INV-QUAL-006). NaN
 * expectations are predicates ({@code isNaN}), never payloads. The
 * {@code NativeMath} legs verify bit-identity against libm when the native
 * profile is granted ({@code --enable-native-access=ALL-UNNAMED} on a host
 * providing {@code /usr/lib/libSystem.B.dylib}); under the pure profile
 * they verify fail-closed refusal ({@code REFUSED} prefix) instead.
 *
 * <p>Run: {@code java -Xverify:all -cp <classes> ghcjvm.rts.SmallptDoubleSemanticsCheck}.
 * Any argument other than none fails closed with exit 2.
 */
public final class SmallptDoubleSemanticsCheck {
  private SmallptDoubleSemanticsCheck() {}

  private static void check(String name, boolean ok) {
    if (!ok) {
      throw new AssertionError(name);
    }
  }

  private static String hex(long w) {
    return Long.toHexString(w);
  }

  private static void expectBits(String name, long actual, long expected) {
    check(name + ": expected=" + hex(expected) + " actual=" + hex(actual),
        actual == expected);
    System.out.println("ok dbl:" + name + "=" + hex(actual));
  }

  private static void expectNaN(String name, long bits) {
    check(name + ": expected NaN, got=" + hex(bits),
        Double.isNaN(Double.longBitsToDouble(bits)));
    System.out.println("ok dbl:" + name + "=NaN");
  }

  public static void main(String[] args) {
    if (args.length != 0) {
      System.err.println("usage: SmallptDoubleSemanticsCheck (no arguments)");
      System.exit(2);
      throw new AssertionError("unreachable");
    }
    word64RngCore();
    castRoundtrips();
    doubleArithmetic();
    nanComparisons();
    byteArrayWord64();
    byteArrayDoubleElement();
    byteArrayDoubleByteOffset();
    strefUSequence();
    nativeMathLegs();
    refusalLegs();
    System.out.println("smallpt-double-semantics checks passed");
  }

  /** Word64 LCG core: concatWord + rand48_step (native oracle). */
  private static void word64RngCore() {
    long lc0 = 0xe66dL, lc1 = 0xdeecL, lc2 = 0x5L, lc3 = 0xbL;
    long a = lc0 | (lc1 << 16) | (lc2 << 32);
    check("rng:a", a == 0x5deece66dL);
    System.out.println("ok rng:a=" + hex(a));
    check("rng:step0", a * 0L + lc3 == 0xbL);
    System.out.println("ok rng:step0=b");
    check("rng:step1", a * 1L + lc3 == 0x5deece678L);
    System.out.println("ok rng:step1=5deece678");
    check("rng:stepMax", a * (-1L) + lc3 == 0xfffffffa2113199eL);
    System.out.println("ok rng:stepMax=fffffffa2113199e");
  }

  /** castWord64ToDouble# / castDoubleToWord64# are raw-bit identities. */
  private static void castRoundtrips() {
    long[] vals = {
      0x3ff0000000000000L, 0x8000000000000000L, 0x0L, 0x7ff8000000000001L,
      0x3ff0000000000001L, 0x1L, 0x7ff0000000000000L, 0xfff0000000000000L,
    };
    for (long w : vals) {
      double d = Double.longBitsToDouble(w);
      long back = Double.doubleToRawLongBits(d);
      check("cast:" + hex(w), back == w);
    }
    System.out.println("ok cast:8-roundtrips");
  }

  /** Double arithmetic bits (native GHC oracle, aarch64-darwin). */
  private static void doubleArithmetic() {
    expectBits("add", Double.doubleToRawLongBits(0.1 + 0.2), 0x3fd3333333333334L);
    expectBits("sub", Double.doubleToRawLongBits(1.0 - 0.9), 0x3fb9999999999998L);
    expectBits("mul", Double.doubleToRawLongBits(0.1 * 0.3), 0x3f9eb851eb851eb8L);
    expectBits("div", Double.doubleToRawLongBits(1.0 / 3.0), 0x3fd5555555555555L);
    long div2 = Double.doubleToRawLongBits(0.30000000000000004 / 2.0);
    long mul05 = Double.doubleToRawLongBits(0.30000000000000004 * 0.5);
    expectBits("div2", div2, 0x3fc3333333333334L);
    check("div2==mul05", div2 == mul05);
    System.out.println("ok dbl:div2==mul05");
    expectBits("sqrt2", Double.doubleToRawLongBits(Math.sqrt(2.0)), 0x3ff6a09e667f3bcdL);
    expectNaN("sqrtNeg", Double.doubleToRawLongBits(Math.sqrt(-1.0)));
    expectBits("sin1", Double.doubleToRawLongBits(Math.sin(1.0)), 0x3feaed548f090ceeL);
    expectBits("cos1", Double.doubleToRawLongBits(Math.cos(1.0)), 0x3fe14a280fb5068cL);
    expectBits("pow", Double.doubleToRawLongBits(Math.pow(0.5, 1 / 2.2)), 0x3fe75a07cfb107edL);
    expectBits("pow2", Double.doubleToRawLongBits(Math.pow(2.0, 0.5)), 0x3ff6a09e667f3bcdL);
    expectBits("negZero", Double.doubleToRawLongBits(-0.0), 0x8000000000000000L);
    expectBits("negNegZero", Double.doubleToRawLongBits(-(-0.0)), 0x0L);
    expectBits("inf", Double.doubleToRawLongBits(1.0 / 0.0), 0x7ff0000000000000L);
    expectBits("negInf", Double.doubleToRawLongBits(-1.0 / 0.0), 0xfff0000000000000L);
    expectNaN("nan", Double.doubleToRawLongBits(0.0 / 0.0));
    expectNaN("infMinusInf",
        Double.doubleToRawLongBits((1.0 / 0.0) - (1.0 / 0.0)));
  }

  /** NaN compares false except under /=; infinities compare equal. */
  private static void nanComparisons() {
    double nan = 0.0 / 0.0;
    double inf = 1.0 / 0.0;
    check("nanEq", !(nan == nan));
    check("nanNe", nan != nan);
    check("nanLt", !(nan < 1.0));
    check("infEq", inf == inf);
    System.out.println("ok dbl:nan-comparisons");
  }

  /** Word64 element lanes (STRefU backing). */
  private static void byteArrayWord64() {
    ByteArray ba = ByteArrayOps.newByteArray(8);
    ByteArrayOps.writeWord64(ba, 0, 0x123456789abcdef0L);
    check("word64", ByteArrayOps.indexWord64(ba, 0) == 0x123456789abcdef0L);
    System.out.println("ok ba:word64=123456789abcdef0");
    ByteArrayOps.writeWord64(ba, 0, 0xffffffffffffffffL);
    check("word64max", ByteArrayOps.indexWord64(ba, 0) == 0xffffffffffffffffL);
    System.out.println("ok ba:word64max");
  }

  /** Double element lanes (readDoubleArray#/writeDoubleArray#). */
  private static void byteArrayDoubleElement() {
    ByteArray ba = ByteArrayOps.newByteArray(16);
    ByteArrayOps.writeDoubleBits(ba, 0, 0x3ff0000000000001L);
    check("dblElem0", ByteArrayOps.indexDoubleBits(ba, 0) == 0x3ff0000000000001L);
    ByteArrayOps.writeDoubleBits(ba, 1, 0x4000000000000000L);
    check("dblElem1", ByteArrayOps.indexDoubleBits(ba, 1) == 0x4000000000000000L);
    check("dblElem0stable",
        ByteArrayOps.indexDoubleBits(ba, 0) == 0x3ff0000000000001L);
    System.out.println("ok ba:double-element");
  }

  /** Double byte-offset lanes (Word8ArrayAsDouble#). */
  private static void byteArrayDoubleByteOffset() {
    ByteArray ba = ByteArrayOps.newByteArray(16);
    ByteArrayOps.writeAsDoubleBits(ba, 8, 0x4000000000000000L);
    check("dblOff8", ByteArrayOps.asDoubleBits(ba, 8) == 0x4000000000000000L);
    ByteArrayOps.writeAsDoubleBits(ba, 0, 0x8000000000000000L);
    check("dblOff0negZero",
        ByteArrayOps.asDoubleBits(ba, 0) == 0x8000000000000000L);
    ByteArrayOps.writeAsDoubleBits(ba, 1, 0x3ff0000000000001L);
    check("dblOff1unaligned",
        ByteArrayOps.asDoubleBits(ba, 1) == 0x3ff0000000000001L);
    System.out.println("ok ba:double-byte-offset");
  }

  /** STRefU state machine: seed y^3, two LCG steps with exact words. */
  private static void strefUSequence() {
    long yw = 3L;
    long seed = yw * yw * yw;
    check("stref:seed", seed == 27L);
    ByteArray cell = ByteArrayOps.newByteArray(8);
    ByteArrayOps.writeWord64(cell, 0, seed);
    long lc0 = 0xe66dL, lc1 = 0xdeecL, lc2 = 0x5L, lc3 = 0xbL;
    long a = lc0 | (lc1 << 16) | (lc2 << 32);
    long r = ByteArrayOps.indexWord64(cell, 0);
    long r1 = a * r + lc3;
    ByteArrayOps.writeWord64(cell, 0, r1);
    check("stref:step1", ByteArrayOps.indexWord64(cell, 0) == r1);
    long out1 = r1 & 0xffffffffffffL;
    long dWord1 = 0x3ff0000000000000L | (out1 << 4);
    double d1 = Double.longBitsToDouble(dWord1) - 1.0;
    check("stref:d1finite", Double.isFinite(d1) && d1 >= 0.0 && d1 < 1.0);
    long r2 = a * r1 + lc3;
    ByteArrayOps.writeWord64(cell, 0, r2);
    check("stref:step2", ByteArrayOps.indexWord64(cell, 0) == r2);
    System.out.println("ok stref:u64-sequence d1=" + hex(Double.doubleToRawLongBits(d1)));
  }

  /** NativeMath bit-identity when granted; else fail-closed refusal. */
  private static void nativeMathLegs() {
    boolean granted;
    try {
      java.lang.reflect.Method m =
          NativeMath.class.getDeclaredMethod("selectNativeProfile");
      m.setAccessible(true);
      m.invoke(null);
      granted = true;
    } catch (Exception e) {
      granted = false;
    }
    if (!granted) {
      expectRefused("sin", () -> NativeMath.sinDouble(0x3ff0000000000000L));
      expectRefused("cos", () -> NativeMath.cosDouble(0x3ff0000000000000L));
      expectRefused("pow", () -> NativeMath.powerDouble(
          0x3fe0000000000000L, 0x3ff0000000000000L));
      System.out.println("ok nativemath:skip-native (pure-profile refusal)");
      return;
    }
    check("nm:sin1",
        NativeMath.sinDouble(0x3ff0000000000000L) == 0x3feaed548f090ceeL);
    check("nm:cos1",
        NativeMath.cosDouble(0x3ff0000000000000L) == 0x3fe14a280fb5068cL);
    long yBits = Double.doubleToRawLongBits(1.0 / 2.2);
    check("nm:pow",
        NativeMath.powerDouble(0x3fe0000000000000L, yBits)
            == 0x3fe75a07cfb107edL);
    System.out.println("ok nativemath:bits");
  }

  private interface LongThunk {
    long run();
  }

  private static void expectRefused(String name, LongThunk thunk) {
    try {
      thunk.run();
    } catch (IllegalStateException e) {
      check("refused:" + name,
          e.getMessage() != null && e.getMessage().startsWith("REFUSED"));
      System.out.println("ok nativemath:neg-" + name + "-refuses");
      return;
    }
    throw new AssertionError("expected REFUSED for " + name);
  }

  /** Fail-closed bounds/type legs (negative). */
  private static void refusalLegs() {
    expectIllegalArgument("neg-null-ba", () -> ByteArrayOps.indexWord64(null, 0));
    expectIndexOutOfBounds("neg-neg-index", () -> {
      ByteArray ba = ByteArrayOps.newByteArray(8);
      return ByteArrayOps.indexWord64(ba, -1);
    });
    expectIndexOutOfBounds("neg-oob-double", () -> {
      ByteArray ba = ByteArrayOps.newByteArray(8);
      return ByteArrayOps.indexDoubleBits(ba, 1);
    });
    expectIndexOutOfBounds("neg-oob-byteoff", () -> {
      ByteArray ba = ByteArrayOps.newByteArray(8);
      return ByteArrayOps.asDoubleBits(ba, 1);
    });
    System.out.println("ok ba:neg-refusals");
  }

  private static void expectIllegalArgument(String name, LongThunk thunk) {
    try {
      thunk.run();
    } catch (IllegalArgumentException e) {
      System.out.println("ok ba:" + name);
      return;
    }
    throw new AssertionError("expected IllegalArgumentException for " + name);
  }

  private static void expectIndexOutOfBounds(String name, LongThunk thunk) {
    try {
      thunk.run();
    } catch (IndexOutOfBoundsException | ArithmeticException e) {
      System.out.println("ok ba:" + name);
      return;
    }
    throw new AssertionError("expected bounds refusal for " + name);
  }
}
