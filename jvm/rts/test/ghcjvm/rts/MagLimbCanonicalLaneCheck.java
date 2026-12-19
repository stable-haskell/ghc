// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.math.BigInteger;
import java.util.Arrays;

/**
 * Behavioral triad for the canonical validated lane in
 * {@code BigNatOps.magLimbOfValidWide}: a validated wide operand whose
 * backing is canonical (non-null unpinned {@code words[]} view, logical
 * length still equal to the final capacity, exact limb-multiple shape)
 * answers every limb read directly from the live view, with no per-limb
 * {@code length()} / capacity / switchpoint re-derivation, while every
 * other backing shape keeps the exact legacy per-limb lane.
 *
 * <p>INV-QUAL-007 triad: (regression) the per-limb kernels that read a
 * validated operand limb-by-limb and read {@code 0} past its effective
 * end answer with exact {@link BigInteger} oracle values for canonical
 * operands; (positive) padded canonical backings, raw unpinned
 * capacity-shaped backings, negative canonical operands, and a wide
 * quotient/remainder pair exercise the lane end to end, and canonical
 * operand backings are byte-identical afterwards (the lane borrows no
 * alias and mutates nothing); (negative) pinned and shrunk backings
 * take the exact legacy lane to the same oracle values, and ragged,
 * empty, and zero-divisor shapes decline with {@code f.r[0]} preserved.
 *
 * <p>Run: {@code java -cp <classes> ghcjvm.rts.MagLimbCanonicalLaneCheck}.
 * Prints {@code ok <leg>} lines; any failure throws.
 */
public final class MagLimbCanonicalLaneCheck {
  private MagLimbCanonicalLaneCheck() {}

  private static void ok(String leg) {
    System.out.println("ok " + leg);
  }

  private static void check(String name, boolean cond) {
    if (!cond) {
      throw new AssertionError("MagLimbCanonicalLaneCheck: " + name);
    }
  }

  private static Fiber fiber() {
    return new Fiber(1000, 1000, false);
  }

  private static final Info INFO_IS =
      linkedInfo("IS", 1, new byte[] {Abi.REP_INT}, new String[] {"int"});
  private static final Info INFO_IP =
      linkedInfo("IP", 2, new byte[] {Abi.REP_REF}, new String[] {"unlifted"});
  private static final Info INFO_IN =
      linkedInfo("IN", 3, new byte[] {Abi.REP_REF}, new String[] {"unlifted"});

  private static Info linkedInfo(String name, int tag, byte[] reps, String[] sems) {
    Info info = Info.constructor(name, tag, reps, sems);
    int ptrs = 0;
    for (String s : sems) {
      if (s.equals("lifted") || s.equals("unlifted") || s.equals("boxed")) {
        ptrs++;
      }
    }
    int sizeWords = HeapClosureOps.constructorSizeWords(info);
    int nonptrWords = sizeWords - HeapClosureOps.HEADER_WORDS - ptrs;
    info.attachHeapInfo(new Info.HeapInfo(Addr.nullAddr(), Addr.nullAddr(),
        Info.constrNativeType(ptrs, nonptrWords), tag - 1, ptrs, nonptrWords,
        HeapClosureOps.fieldOffsets(info)));
    return info;
  }

  /** Canonical wrapWords carrier over the given limbs (may be padded). */
  private static Object carrier(int sign, long... limbs) {
    ByteArray ba = ByteArray.wrapWords(Arrays.copyOf(limbs, limbs.length), limbs.length << 3);
    return new Con.R1(sign > 0 ? INFO_IP : INFO_IN, ba);
  }

  /** Raw unpinned capacity-shaped carrier (allocated, then written). */
  private static Object rawCarrier(int sign, long... limbs) {
    ByteArray ba = new ByteArray(limbs.length << 3);
    for (int i = 0; i < limbs.length; i++) {
      ba.writeInt64(i << 3, limbs[i]);
    }
    return new Con.R1(sign > 0 ? INFO_IP : INFO_IN, ba);
  }

  /** Pinned carrier: must take the exact legacy per-limb lane. */
  private static Object pinnedCarrier(int sign, long... limbs) {
    ByteArray ba = new ByteArray(limbs.length << 3, true);
    for (int i = 0; i < limbs.length; i++) {
      ba.writeInt64(i << 3, limbs[i]);
    }
    return new Con.R1(sign > 0 ? INFO_IP : INFO_IN, ba);
  }

  private static Object isCon(long v) {
    return new Con.W1(INFO_IS, v);
  }

  private static BigInteger magOf(long... limbs) {
    BigInteger mag = BigInteger.ZERO;
    for (int i = limbs.length - 1; i >= 0; i--) {
      mag = mag.shiftLeft(64).add(new BigInteger(Long.toUnsignedString(limbs[i])));
    }
    return mag;
  }

  private static BigInteger signed(int sign, long... limbs) {
    BigInteger mag = magOf(limbs);
    return sign > 0 ? mag : mag.negate();
  }

  private static BigInteger decodeInteger(Object o) {
    Con c = BigNatOps.unwrapEvaluatedCon(o);
    check("decode-evaluated", c != null);
    if (c instanceof Con.W1 w && c.info != null && c.info.tag == 1) {
      return BigInteger.valueOf(w.w0);
    }
    if (c instanceof Con.R1 r && c.info != null && r.r0 instanceof ByteArray ba) {
      BigInteger mag = BigNatOps.toBigInteger(ba);
      if (c.info.tag == 2) {
        return mag;
      }
      if (c.info.tag == 3) {
        return mag.negate();
      }
    }
    throw new AssertionError("MagLimbCanonicalLaneCheck: undecodable con");
  }

  /** Deterministic patterned limbs with a non-zero top limb. */
  private static long[] patterned(int n, long seed) {
    long[] la = new long[n];
    for (int i = 0; i < n; i++) {
      long x = seed * 0x9E3779B97F4A7C15L + (long) i * 0xBF58476D1CE4E5B9L;
      x ^= x >>> 29;
      x *= 0xBF58476D1CE4E5B9L;
      la[i] = x | 1L;
    }
    return la;
  }

  private static long[] snapshotWords(Object carrierObj) {
    Con c = BigNatOps.unwrapEvaluatedCon(carrierObj);
    ByteArray ba = (ByteArray) ((Con.R1) c).r0;
    long[] w = ba.wordsIfUnpinned();
    return w == null ? null : Arrays.copyOf(w, w.length);
  }

  private static void mulCase(String tag, Object a, Object b, BigInteger want) {
    Fiber f = fiber();
    check(tag + "-runs", BigNatOps.integerMul(f, a, b, INFO_IS, INFO_IP, INFO_IN));
    check(tag + "-val", decodeInteger(f.r[0]).equals(want));
    ok(tag);
  }

  private static final Object SENTINEL_R = new Object();

  public static void main(String[] args) {
    // REGRESSION: per-limb kernels over canonical validated operands.
    // IS-by-wide multiply loops over every wide limb through the limb
    // reader; the oracle is the exact unsigned magnitude product.
    long[] five = patterned(5, 11L);
    Object wideFive = carrier(1, five);
    long[] wideFiveBefore = snapshotWords(wideFive);
    mulCase("reg-is-times-wide5", isCon(3L), wideFive,
        BigInteger.valueOf(3).multiply(magOf(five)));
    check("reg-wide5-untouched", Arrays.equals(wideFiveBefore, snapshotWords(wideFive)));

    // 2x2-class kernels read limb 1 of a 1-effective-limb operand as 0
    // past its end; Long.MIN_VALUE is the unsigned magnitude 2^63.
    mulCase("reg-minvalue-times-wide2",
        carrier(1, Long.MIN_VALUE), carrier(-1, 7L, 1L),
        signed(1, Long.MIN_VALUE).multiply(signed(-1, 7L, 1L)));

    // Wide quotient/remainder loops read divisor limbs per limb.
    long[] num = patterned(6, 23L);
    long[] den = patterned(3, 37L);
    {
      Fiber f = fiber();
      check("reg-quotrem-runs", BigNatOps.integerQuotRem(
          f, carrier(1, num), carrier(1, den), INFO_IS, INFO_IP, INFO_IN));
      BigInteger[] qr = magOf(num).divideAndRemainder(magOf(den));
      check("reg-quotrem-q", decodeInteger(f.r[0]).equals(qr[0]));
      check("reg-quotrem-r", decodeInteger(f.r[1]).equals(qr[1]));
      ok("reg-quotrem-wide");
    }

    // POSITIVE: padded canonical backing (effective limbs below raw).
    {
      Fiber f = fiber();
      Object padded = carrier(1, 5L, 0L, 0L, 0L);
      check("pos-padded-add-runs", BigNatOps.integerAdd(
          f, padded, isCon(37L), INFO_IS, INFO_IP, INFO_IN));
      check("pos-padded-add-val", decodeInteger(f.r[0]).equals(BigInteger.valueOf(42)));
      ok("pos-padded-add");
    }
    mulCase("pos-padded-mul", carrier(1, 5L, 0L, 0L, 0L), isCon(3L), BigInteger.valueOf(15));
    {
      Fiber f = fiber();
      check("pos-negative-padded-runs", BigNatOps.integerAdd(
          f, carrier(-1, 5L, 0L, 0L), isCon(5L), INFO_IS, INFO_IP, INFO_IN));
      check("pos-negative-padded-val", decodeInteger(f.r[0]).equals(BigInteger.ZERO));
      ok("pos-negative-padded-add");
    }

    // POSITIVE: raw unpinned capacity-shaped carrier (not wrapWords).
    long[] rawThree = patterned(3, 41L);
    mulCase("pos-raw-unpinned-mul", rawCarrier(1, rawThree), carrier(-1, 9L, 2L),
        magOf(rawThree).multiply(signed(-1, 9L, 2L)));

    // POSITIVE: negative canonical wide/wide multiply, mixed widths.
    long[] a512 = patterned(8, 53L);
    long[] b256 = patterned(4, 67L);
    mulCase("pos-neg-wide-mul", carrier(-1, a512), carrier(1, b256),
        signed(-1, a512).multiply(magOf(b256)));

    // NEGATIVE lanes: pinned backing answers through the legacy lane.
    long[] pinnedLimbs = patterned(4, 71L);
    mulCase("neg-pinned-mul", pinnedCarrier(1, pinnedLimbs), isCon(-7L),
        magOf(pinnedLimbs).multiply(BigInteger.valueOf(-7)));

    // NEGATIVE lanes: shrunk backing's logical value only (limbs past
    // the shrunk logical length contribute nothing).
    {
      ByteArray ba = new ByteArray(24);
      ba.writeInt64(0, 5L);
      ba.writeInt64(8, 777L);
      ba.writeInt64(16, 999L);
      ba.shrink(8);
      Object shrunk = new Con.R1(INFO_IP, ba);
      mulCase("neg-shrunk-mul", shrunk, carrier(1, 7L, 1L),
          BigInteger.valueOf(5).multiply(signed(1, 7L, 1L)));
    }

    // NEGATIVE: ragged wide payload declines, registers preserved.
    {
      ByteArray ragged = new ByteArray(12);
      ragged.writeInt64(0, 5L);
      Object bad = new Con.R1(INFO_IP, ragged);
      Fiber f = fiber();
      f.r[0] = SENTINEL_R;
      check("neg-ragged-declines", !BigNatOps.integerMul(
          f, bad, isCon(3L), INFO_IS, INFO_IP, INFO_IN));
      check("neg-ragged-r0-preserved", f.r[0] == SENTINEL_R);
      ok("neg-ragged-declines");
    }

    // NEGATIVE: empty wide payload declines, registers preserved.
    {
      Object empty = carrier(1);
      Fiber f = fiber();
      f.r[0] = SENTINEL_R;
      check("neg-empty-declines", !BigNatOps.integerMul(
          f, empty, isCon(3L), INFO_IS, INFO_IP, INFO_IN));
      check("neg-empty-r0-preserved", f.r[0] == SENTINEL_R);
      ok("neg-empty-declines");
    }

    // NEGATIVE: zero divisor declines, registers preserved.
    {
      Fiber f = fiber();
      f.r[0] = SENTINEL_R;
      check("neg-zero-divisor-declines", !BigNatOps.integerQuotRem(
          f, carrier(1, 5L, 1L), isCon(0L), INFO_IS, INFO_IP, INFO_IN));
      check("neg-zero-divisor-r0-preserved", f.r[0] == SENTINEL_R);
      ok("neg-zero-divisor-declines");
    }

    System.out.println("ok all");
  }
}
