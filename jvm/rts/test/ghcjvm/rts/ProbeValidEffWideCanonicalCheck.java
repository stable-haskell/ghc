// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.math.BigInteger;
import java.nio.ByteOrder;
import java.util.Arrays;

/**
 * Behavioral triad for the canonical lane in
 * {@code BigNatOps.probeValidEffWide}: probing a validated wide operand
 * whose backing is canonical (non-null unpinned {@code words[]} view,
 * logical length still equal to the final capacity, exact limb-multiple
 * shape) answers the trimmed effective count from the proven view with
 * no {@code length()} call, while every other backing shape keeps the
 * exact legacy probe lane.
 *
 * <p>INV-QUAL-007 triad: (regression) with the no-pin-or-shrink
 * speculation retired by an unrelated pin (forced non-birth-fast mode),
 * canonical single-effective-limb operands answer exactly through
 * {@code integerAdd} and an all-zero canonical operand declines exactly,
 * while {@code isPinnedPlain()} stays false on the operand backing --
 * pre-fix the probe called {@code length()} first and installed a Pin
 * monitor on the virgin backing; (positive) padded, multi-limb,
 * negative, raw, and oversized-raw canonical shapes answer with exact
 * {@link BigInteger} oracle values end to end, backings unmutated;
 * (negative) pinned, shrunk, capacity-mismatched backings answer their
 * logical value through the legacy lane, and ragged, empty, all-zero,
 * foreign-payload, non-Con, and zero-divisor shapes decline with
 * {@code f.r[0]} preserved.
 *
 * <p>Run: {@code java -cp <classes> ghcjvm.rts.ProbeValidEffWideCanonicalCheck}.
 * Prints {@code ok <leg>} lines; any failure throws.
 */
public final class ProbeValidEffWideCanonicalCheck {
  private ProbeValidEffWideCanonicalCheck() {}

  private static final boolean LE = ByteOrder.nativeOrder() == ByteOrder.LITTLE_ENDIAN;
  private static final Object SENTINEL = new Object();

  private static void ok(String leg) {
    System.out.println("ok " + leg);
  }

  private static void check(String name, boolean cond) {
    if (!cond) {
      throw new AssertionError("ProbeValidEffWideCanonicalCheck: " + name);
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
  private static Con carrier(int sign, long... limbs) {
    ByteArray ba = ByteArray.wrapWords(Arrays.copyOf(limbs, limbs.length), limbs.length << 3);
    return new Con.R1(sign > 0 ? INFO_IP : INFO_IN, ba);
  }

  /** Raw allocated carrier, written limb by limb. */
  private static Con rawCarrier(int sign, long... limbs) {
    ByteArray ba = new ByteArray(limbs.length << 3);
    for (int i = 0; i < limbs.length; i++) {
      ba.writeInt64(i << 3, limbs[i]);
    }
    return new Con.R1(sign > 0 ? INFO_IP : INFO_IN, ba);
  }

  /** Pinned carrier: must take the exact legacy probe lane. */
  private static Con pinnedCarrier(int sign, long... limbs) {
    ByteArray ba = new ByteArray(limbs.length << 3, true);
    for (int i = 0; i < limbs.length; i++) {
      ba.writeInt64(i << 3, limbs[i]);
    }
    return new Con.R1(sign > 0 ? INFO_IP : INFO_IN, ba);
  }

  private static ByteArray backing(Con c) {
    return (ByteArray) ((Con.R1) c).r0;
  }

  private static Con isCon(long v) {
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
    throw new AssertionError("ProbeValidEffWideCanonicalCheck: undecodable con");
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

  private static long[] snapshotWords(Con c) {
    long[] w = backing(c).wordsIfUnpinned();
    return w == null ? null : Arrays.copyOf(w, w.length);
  }

  private static void addCase(String tag, Con a, Con b, BigInteger want) {
    Fiber f = fiber();
    check(tag + "-runs", BigNatOps.integerAdd(f, a, b, INFO_IS, INFO_IP, INFO_IN));
    check(tag + "-val", decodeInteger(f.r[0]).equals(want));
    ok(tag);
  }

  private static void mulCase(String tag, Con a, Con b, BigInteger want) {
    Fiber f = fiber();
    check(tag + "-runs", BigNatOps.integerMul(f, a, b, INFO_IS, INFO_IP, INFO_IN));
    check(tag + "-val", decodeInteger(f.r[0]).equals(want));
    ok(tag);
  }

  private static void declineAdd(String tag, Object a, Object b) {
    Fiber f = fiber();
    f.r[0] = SENTINEL;
    check(tag + "-declines", !BigNatOps.integerAdd(f, a, b, INFO_IS, INFO_IP, INFO_IN));
    check(tag + "-r0-preserved", f.r[0] == SENTINEL);
    ok(tag);
  }

  public static void main(String[] args) {
    // Raw carrier is written before the speculation is retired below.
    long[] rawThree = patterned(3, 41L);
    Con rawWide = rawCarrier(1, rawThree);

    // Force non-birth-fast mode: retire the single-capability
    // no-pin-or-shrink speculation with an unrelated pin, so a plain
    // length() read on a virgin backing takes the synchronized lane
    // and installs a Pin monitor -- the profiled environment.
    // Canonical operands created afterwards are monitor-virgin.
    ByteArray dummy = new ByteArray(8);
    dummy.pin();
    dummy.unpin();

    // REGRESSION: a canonical single-effective-limb operand answers
    // exactly through the probe-driven add and installs no Pin.
    {
      Con ip = carrier(1, 5L, 0L, 0L);
      check("reg-virgin-before", !backing(ip).isPinnedPlain());
      long[] before = snapshotWords(ip);
      Fiber f = fiber();
      check("reg-add-runs", BigNatOps.integerAdd(f, ip, isCon(37L), INFO_IS, INFO_IP, INFO_IN));
      if (LE) {
        check("reg-no-pin-created", !backing(ip).isPinnedPlain());
      }
      check("reg-add-val", decodeInteger(f.r[0]).equals(BigInteger.valueOf(42)));
      check("reg-backing-unmutated", Arrays.equals(before, snapshotWords(ip)));
      ok("reg-canonical-add-no-pin");
    }
    // REGRESSION: negative canonical operand, same no-pin contract.
    {
      Con in = carrier(-1, 9L, 0L);
      check("reg-neg-virgin-before", !backing(in).isPinnedPlain());
      Fiber f = fiber();
      check("reg-neg-add-runs", BigNatOps.integerAdd(f, in, isCon(4L), INFO_IS, INFO_IP, INFO_IN));
      if (LE) {
        check("reg-neg-no-pin-created", !backing(in).isPinnedPlain());
      }
      check("reg-neg-add-val", decodeInteger(f.r[0]).equals(BigInteger.valueOf(-5)));
      ok("reg-canonical-neg-add-no-pin");
    }
    // REGRESSION: an all-zero canonical operand declines through the
    // probe alone and installs no Pin on the way out.
    {
      Con zeroWide = carrier(1, 0L, 0L, 0L);
      check("reg-zero-virgin-before", !backing(zeroWide).isPinnedPlain());
      declineAdd("reg-all-zero-declines", zeroWide, isCon(1L));
      if (LE) {
        check("reg-all-zero-no-pin-created", !backing(zeroWide).isPinnedPlain());
      }
    }

    // POSITIVE: multi-limb canonical wide/wide multiply and add,
    // padded shapes trimming to the exact effective count.
    long[] five = patterned(5, 11L);
    mulCase("pos-wide-mul", carrier(1, five), carrier(-1, 7L, 1L),
        magOf(five).multiply(signed(-1, 7L, 1L)));
    addCase("pos-padded-add", carrier(1, 5L, 1L, 0L, 0L), carrier(1, 7L, 0L),
        signed(1, 5L, 1L).add(BigInteger.valueOf(7)));
    mulCase("pos-raw-mul", rawWide, carrier(-1, 9L, 2L),
        magOf(rawThree).multiply(signed(-1, 9L, 2L)));

    // POSITIVE: wide quotient/remainder over canonical operands.
    {
      long[] num = patterned(6, 23L);
      long[] den = patterned(3, 37L);
      Fiber f = fiber();
      check("pos-quotrem-runs", BigNatOps.integerQuotRem(
          f, carrier(1, num), carrier(1, den), INFO_IS, INFO_IP, INFO_IN));
      BigInteger[] qr = magOf(num).divideAndRemainder(magOf(den));
      check("pos-quotrem-q", decodeInteger(f.r[0]).equals(qr[0]));
      check("pos-quotrem-r", decodeInteger(f.r[1]).equals(qr[1]));
      ok("pos-quotrem-wide");
    }

    // POSITIVE: oversized raw backing whose effective count is one
    // limb: the probe trims over the raw count and answers exactly.
    {
      long[] huge = new long[1025];
      huge[0] = 5L;
      addCase("pos-oversized-raw-padded-add", carrier(1, huge), isCon(37L),
          BigInteger.valueOf(42));
    }

    // NEGATIVE lanes: pinned backing answers through the legacy lane.
    long[] pinnedLimbs = {5L, 1L, 0L, 0L};
    addCase("neg-pinned-add", pinnedCarrier(1, pinnedLimbs), isCon(1L),
        signed(1, 5L, 1L).add(BigInteger.ONE));

    // NEGATIVE lanes: shrunk backing answers its logical value only.
    {
      ByteArray ba = ByteArray.wrapWords(new long[] {5L, 777L, 999L}, 24);
      ba.shrink(8);
      addCase("neg-shrunk-add", new Con.R1(INFO_IP, ba), isCon(37L), BigInteger.valueOf(42));
      check("neg-shrunk-took-general-lane", ba.isPinnedPlain());
    }

    // NEGATIVE lanes: capacity-mismatched backing (words longer than
    // capacity) misses the canonical lane and answers logically.
    {
      Con mismatched = new Con.R1(INFO_IP, ByteArray.wrapWords(new long[] {5L, 1L, 0L, 0L}, 8));
      addCase("neg-capacity-mismatched-add", mismatched, isCon(37L), BigInteger.valueOf(42));
    }

    // NEGATIVE: ragged wide payload declines, registers preserved.
    {
      ByteArray ragged = new ByteArray(12);
      ragged.writeInt64(0, 5L);
      declineAdd("neg-ragged-declines", new Con.R1(INFO_IP, ragged), isCon(3L));
    }

    // NEGATIVE: empty wide payload declines, no Pin created (LE).
    {
      Con empty = carrier(1);
      declineAdd("neg-empty-declines", empty, isCon(3L));
      if (LE) {
        check("neg-empty-no-pin-created", !backing(empty).isPinnedPlain());
      }
    }

    // NEGATIVE: all-zero IN payload and foreign shapes decline.
    declineAdd("neg-all-zero-in-declines", carrier(-1, 0L, 0L), isCon(3L));
    declineAdd("neg-foreign-payload-declines", new Con.R1(INFO_IP, new Object()), isCon(3L));
    declineAdd("neg-non-con-declines", new Object(), isCon(3L));

    // NEGATIVE: zero divisor declines through the division probe.
    {
      Fiber f = fiber();
      f.r[0] = SENTINEL;
      check("neg-zero-divisor-declines", !BigNatOps.integerQuotRem(
          f, carrier(1, 5L, 1L), isCon(0L), INFO_IS, INFO_IP, INFO_IN));
      check("neg-zero-divisor-r0-preserved", f.r[0] == SENTINEL);
      ok("neg-zero-divisor-declines");
    }

    System.out.println("ok all");
  }
}
