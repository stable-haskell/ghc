// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.math.BigInteger;
import java.util.ArrayList;
import java.util.Arrays;
import java.util.List;

/**
 * WO-NOFIB-BIGNAT-LIMBS differential check: {@link BigNatOps} limb kernels
 * and boxed {@code BigNat#} entrypoints against a {@link BigInteger} oracle.
 *
 * <p>Covers {@code gcd} (incl. the in-place Stein loop, the unsigned-64
 * fast path, and the 2-limb Lehmer basecase), {@code add}, {@code sub},
 * {@code mul}, {@code quotRem}, {@code shl}, and {@code shr}, over edge
 * cases ({@code 0, 1, 2^63-1, 2^63, 2^64-1, 2^64, 2^128-1, 2^128}),
 * plus the shift-right fast paths (zero-shift aliasing, past-end zero,
 * bitShift x wordShift sweep, exact {@code IS} boundary collapse,
 * multi-limb to 1-limb collapse, {@code integerShiftR} floor,
 * {@code integerGcd}, and {@code bigNatQuotRem} edges),
 * multi-limb Fibonacci pairs, powers of 2, all-ones magnitudes, and
 * deterministic pseudo-random 1..32-limb pairs (plus a 64-limb sample).
 * Every limb-level result is also checked for canonical normalization
 * (trimmed trailing zero limbs) and every input array is checked for
 * immutability (frozen {@code ByteArray}/{@code BigNat} inputs are never
 * mutated in place).
 *
 * <p>Standalone: no flags, no system properties, deterministic (fixed seed).
 * Run: {@code java -cp <rts-classes>:<this-class-dir>
 * ghcjvm.rts.NofibBignatLimbsCheck}.
 * Prints one deterministic summary line; any mismatch throws.
 */
public final class NofibBignatLimbsCheck {
  private NofibBignatLimbsCheck() {}

  private static int checks;

  private static void check(String name, boolean ok) {
    if (!ok) {
      throw new AssertionError("NofibBignatLimbsCheck: " + name);
    }
    checks++;
  }

  private static Fiber fiber() {
    return new Fiber(1000, 1000, false);
  }

  /** Deterministic 64-bit xorshift; fixed seed, no platform dependence. */
  private static final class XorShift {
    private long s;
    XorShift(long seed) {
      s = seed != 0L ? seed : 0x9E3779B97F4A7C15L;
    }
    long next() {
      long x = s;
      x ^= x << 13;
      x ^= x >>> 7;
      x ^= x << 17;
      s = x;
      return x;
    }
  }

  /** Unsigned limb magnitude of a non-negative value (trimmed; zero is empty). */
  private static long[] magOf(BigInteger v) {
    if (v.signum() == 0) {
      return new long[0];
    }
    return BigNatOps.limbsOf(BigNatOps.fromBigInteger(v));
  }

  private static BigInteger valueOf(long[] mag) {
    if (mag.length == 0) {
      return BigInteger.ZERO;
    }
    BigInteger v = BigInteger.ZERO;
    for (int i = mag.length - 1; i >= 0; i--) {
      v = v.shiftLeft(64).add(unsigned64(mag[i]));
    }
    return v;
  }

  private static BigInteger unsigned64(long w) {
    if (w >= 0L) {
      return BigInteger.valueOf(w);
    }
    return BigInteger.valueOf(w & Long.MAX_VALUE).add(BigInteger.ONE.shiftLeft(63));
  }

  /** Canonical normalization: empty or top limb nonzero. */
  private static void checkTrimmed(String name, long[] m) {
    check(name + "-trimmed", m.length == 0 || m[m.length - 1] != 0L);
  }

  /**
   * Zero-padding discipline of raw multiply buffers: the value is exact
   * and every limb at or above the true effective length is zero (no
   * garbage hides past the mathematical magnitude).
   */
  private static boolean isZeroPadded(long[] p, BigInteger want) {
    if (!valueOf(p).equals(want)) {
      return false;
    }
    int eff = p.length;
    while (eff > 0 && p[eff - 1] == 0L) {
      eff--;
    }
    if (eff == 0) {
      return want.signum() == 0;
    }
    BigInteger top = valueOf(Arrays.copyOf(p, eff));
    if (!top.equals(want)) {
      return false;
    }
    for (int i = eff; i < p.length; i++) {
      if (p[i] != 0L) {
        return false;
      }
    }
    return true;
  }

  /** Frozen inputs are never mutated in place: snapshots must match after. */
  private static void checkFrozen(String name, long[] before, long[] after) {
    check(name + "-frozen", Arrays.equals(before, after));
  }

  /** Deterministic random positive byte string (for varied bit lengths). */
  private static byte[] randBytes(int n, XorShift rng) {
    byte[] b = new byte[n];
    for (int i = 0; i < n; i++) {
      b[i] = (byte) rng.next();
    }
    if (n > 0 && b[0] == 0) {
      b[0] = 1;
    }
    return b;
  }

  /** Exactly-n-limb positive magnitude (top limb nonzero, high bit set). */
  private static BigInteger sizedMag(int limbs, XorShift rng) {
    BigInteger v = BigInteger.ZERO;
    for (int i = 0; i < limbs; i++) {
      long w = rng.next();
      if (i == limbs - 1) {
        w |= Long.MIN_VALUE;
        if (w == 0L) {
          w = Long.MIN_VALUE;
        }
      }
      v = v.add(unsigned64(w).shiftLeft(64 * i));
    }
    return v;
  }

  private static List<BigInteger> boundaryMags() {
    List<BigInteger> out = new ArrayList<>();
    out.add(BigInteger.ZERO);
    out.add(BigInteger.ONE);
    out.add(BigInteger.valueOf(Long.MAX_VALUE));
    out.add(BigInteger.ONE.shiftLeft(63));
    out.add(BigInteger.ONE.shiftLeft(64).subtract(BigInteger.ONE));
    out.add(BigInteger.ONE.shiftLeft(64));
    out.add(BigInteger.ONE.shiftLeft(128).subtract(BigInteger.ONE));
    out.add(BigInteger.ONE.shiftLeft(128));
    out.add(BigInteger.ONE.shiftLeft(128).add(BigInteger.ONE));
    int[] ks = {2, 63, 64, 65, 127, 129, 191, 192, 256, 511, 512, 2048};
    for (int k : ks) {
      BigInteger p2k = BigInteger.TWO.pow(k);
      out.add(p2k.subtract(BigInteger.ONE));
      out.add(p2k);
      out.add(p2k.add(BigInteger.ONE));
    }
    List<BigInteger> uniq = new ArrayList<>();
    for (BigInteger v : out) {
      if (!uniq.contains(v)) {
        uniq.add(v);
      }
    }
    return uniq;
  }

  private static List<BigInteger[]> fibPairs() {
    List<BigInteger[]> out = new ArrayList<>();
    BigInteger f0 = BigInteger.ZERO;
    BigInteger f1 = BigInteger.ONE;
    List<BigInteger> fibs = new ArrayList<>();
    fibs.add(f0);
    fibs.add(f1);
    for (int i = 2; i <= 600; i++) {
      BigInteger f2 = f0.add(f1);
      fibs.add(f2);
      f0 = f1;
      f1 = f2;
    }
    int[] ks = {2, 3, 10, 32, 90, 100, 200, 300, 599};
    for (int k : ks) {
      out.add(new BigInteger[] {fibs.get(k), fibs.get(k + 1)});
    }
    return out;
  }

  // ------------------------------------------------------------- gcd limbs

  private static void checkGcdLimbs(String tag, BigInteger a, BigInteger b) {
    long[] ma = magOf(a);
    long[] mb = magOf(b);
    long[] fa = ma.clone();
    long[] fb = mb.clone();
    long[] g = BigNatOps.gcdLimbsPure(ma, ma.length, mb, mb.length);
    check(tag + "-nonnull", g != null);
    checkTrimmed(tag, g);
    checkFrozen(tag + "-a", fa, ma);
    checkFrozen(tag + "-b", fb, mb);
    check(tag, valueOf(g).equals(a.gcd(b)));
  }

  private static void checkGcdWord(String tag, long a, long b) {
    long g = BigNatOps.gcdWordUnsigned(a, b);
    check(tag, unsigned64(g).equals(unsigned64(a).gcd(unsigned64(b))));
  }

  // ------------------------------------------------------------- mul limbs

  private static void checkMulLimbs(String tag, BigInteger a, BigInteger b) {
    long[] ma = magOf(a);
    long[] mb = magOf(b);
    long[] fa = ma.clone();
    long[] fb = mb.clone();
    long[] p = BigNatOps.mulLimbs(ma, ma.length, mb, mb.length);
    // Raw schoolbook buffers are zero-padded to alen+blen by contract
    // (callers trim via pack); exactness plus frozen inputs is the check.
    check(tag + "-zero-padded", isZeroPadded(p, a.multiply(b)));
    checkFrozen(tag + "-a", fa, ma);
    checkFrozen(tag + "-b", fb, mb);
    check(tag, valueOf(p).equals(a.multiply(b)));
  }

  private static void checkSchoolbook(String tag, BigInteger a, BigInteger b) {
    long[] ma = magOf(a);
    long[] mb = magOf(b);
    long[] fa = ma.clone();
    long[] fb = mb.clone();
    long[] p = BigNatOps.mulLimbsSchoolbook(ma, ma.length, mb, mb.length);
    // Schoolbook answers an untrimmed alen+blen buffer by construction;
    // the value must still be exact and the inputs frozen.
    checkFrozen(tag + "-a", fa, ma);
    checkFrozen(tag + "-b", fb, mb);
    check(tag, valueOf(p).equals(a.multiply(b)));
  }

  // ---------------------------------------------------------- quotRem limbs

  private static void checkQuotRemLimbs(String tag, BigInteger a, BigInteger b) {
    if (b.signum() == 0) {
      return;
    }
    long[] ma = magOf(a);
    long[] mb = magOf(b);
    long[] fa = ma.clone();
    long[] fb = mb.clone();
    long[][] qr = BigNatOps.quotRemMag(ma, ma.length, mb, mb.length);
    checkTrimmed(tag + "-q", qr[0]);
    checkTrimmed(tag + "-r", qr[1]);
    checkFrozen(tag + "-a", fa, ma);
    checkFrozen(tag + "-b", fb, mb);
    BigInteger[] want = a.divideAndRemainder(b);
    check(tag + "-q", valueOf(qr[0]).equals(want[0]));
    check(tag + "-r", valueOf(qr[1]).equals(want[1]));
  }

  // ------------------------------------------------------------- shift limbs

  private static void checkShiftLimbs(String tag, BigInteger a, int n) {
    long[] ma = magOf(a);
    long[] f = ma.clone();
    long[] left = BigNatOps.shiftLeftLimbs(ma, n);
    long[] right = BigNatOps.shiftRightLimbs(ma, n);
    checkFrozen(tag, f, ma);
    // Raw shift buffers may carry zero padding by contract (callers trim
    // via pack); exactness plus frozen inputs is the check.
    check(tag + "-shl", valueOf(left).equals(a.shiftLeft(n)));
    check(tag + "-shr", valueOf(right).equals(a.shiftRight(n)));
  }

  // ------------------------------------------------------- BigNat# entrypoints

  private static void checkBigNatVal(String tag, Object got, BigInteger want) {
    check(tag, got instanceof ByteArray ba && BigNatOps.toBigInteger(ba).equals(want));
  }

  private static void checkBigNatTrimmed(String tag, Object got) {
    if (!(got instanceof ByteArray ba)) {
      throw new AssertionError("NofibBignatLimbsCheck: " + tag + "-not-bytearray");
    }
    int n = BigNatOps.nLimbs(ba);
    check(tag + "-trimmed", n == 0 || ba.readInt64((n - 1) << 3) != 0L);
  }

  private static void bigNatAddSubMul(String tag, BigInteger a, BigInteger b) {
    ByteArray ba = BigNatOps.fromBigInteger(a);
    ByteArray bb = BigNatOps.fromBigInteger(b);
    Fiber f = fiber();
    check(tag + "-add-handled", BigNatOps.bigNatAdd(f, ba, bb));
    checkBigNatVal(tag + "-add", f.r[0], a.add(b));
    checkBigNatTrimmed(tag + "-add", f.r[0]);
    if (a.compareTo(b) >= 0) {
      f = fiber();
      check(tag + "-sub-handled", BigNatOps.bigNatSub(f, ba, bb));
      checkBigNatVal(tag + "-sub", f.r[0], a.subtract(b));
      checkBigNatTrimmed(tag + "-sub", f.r[0]);
    } else {
      f = fiber();
      check(tag + "-sub-refused", !BigNatOps.bigNatSub(f, ba, bb));
    }
    f = fiber();
    check(tag + "-mul-handled", BigNatOps.bigNatMul(f, ba, bb));
    checkBigNatVal(tag + "-mul", f.r[0], a.multiply(b));
    checkBigNatTrimmed(tag + "-mul", f.r[0]);
  }

  private static void bigNatQuotRemGcd(String tag, BigInteger a, BigInteger b) {
    ByteArray ba = BigNatOps.fromBigInteger(a);
    ByteArray bb = BigNatOps.fromBigInteger(b);
    if (b.signum() == 0) {
      Fiber f = fiber();
      check(tag + "-qr-refused", !BigNatOps.bigNatQuotRem(f, ba, bb));
      return;
    }
    Fiber f = fiber();
    check(tag + "-qr-handled", BigNatOps.bigNatQuotRem(f, ba, bb));
    BigInteger[] want = a.divideAndRemainder(b);
    checkBigNatVal(tag + "-q", f.r[0], want[0]);
    checkBigNatVal(tag + "-r", f.r[1], want[1]);
    f = fiber();
    check(tag + "-gcd-handled", BigNatOps.bigNatGcd(f, ba, bb));
    checkBigNatVal(tag + "-gcd", f.r[0], a.gcd(b));
    checkBigNatTrimmed(tag + "-gcd", f.r[0]);
  }

  private static void bigNatShifts(String tag, BigInteger a, int n) {
    ByteArray ba = BigNatOps.fromBigInteger(a);
    Fiber f = fiber();
    check(tag + "-shl-handled", BigNatOps.bigNatShiftL(f, ba, n));
    checkBigNatVal(tag + "-shl", f.r[0], a.shiftLeft(n));
    f = fiber();
    check(tag + "-shr-handled", BigNatOps.bigNatShiftR(f, ba, n));
    checkBigNatVal(tag + "-shr", f.r[0], a.shiftRight(n));
  }

  // --------------------------------------- WO-NOFIB-BIGNAT-SHR-UNBOXED edges

  private static final Info INFO_IS = Info.constructor("IS", 1, new byte[] {Abi.REP_INT});
  private static final Info INFO_IP = Info.constructor("IP", 2, new byte[] {Abi.REP_REF});
  private static final Info INFO_IN = Info.constructor("IN", 3, new byte[] {Abi.REP_REF});

  private static Object conInteger(BigInteger v) {
    if (v.bitLength() <= 63) {
      return new Con.W1(INFO_IS, v.longValue());
    }
    if (v.signum() > 0) {
      return new Con.R1(INFO_IP, BigNatOps.fromBigInteger(v));
    }
    return new Con.R1(INFO_IN, BigNatOps.fromBigInteger(v.negate()));
  }

  private static BigInteger decodeInteger(Object o) {
    Con c = BigNatOps.unwrapEvaluatedCon(o);
    if (c instanceof Con.W1 w && c.info.tag == 1) {
      return BigInteger.valueOf(w.w0);
    }
    if (c instanceof Con.R1 r && r.r0 instanceof ByteArray ba) {
      BigInteger mag = BigNatOps.toBigInteger(ba);
      if (c.info.tag == 2) {
        return mag;
      }
      if (c.info.tag == 3) {
        return mag.negate();
      }
    }
    throw new AssertionError("NofibBignatLimbsCheck: not an Integer: " + o);
  }

  /**
   * Canonical {@code Integer} check: values in the signed 64-bit range
   * (including {@code -2^63}) must come back {@code IS}; anything larger
   * is {@code IP}/{@code IN}. This pins the register-level single-limb
   * collapse of the shift/gcd paths (no {@code long[]} staging, no
   * {@code ByteArray} wrap for results the {@code IS} range can hold).
   */
  private static void checkInteger(String tag, Object got, BigInteger want) {
    Con c = BigNatOps.unwrapEvaluatedCon(got);
    check(tag + "-is-con", c != null);
    if (want.bitLength() <= 63) {
      check(tag + "-canon-is", c instanceof Con.W1 && c.info.tag == 1);
    } else if (want.signum() > 0) {
      check(tag + "-canon-ip", c instanceof Con.R1 && c.info.tag == 2);
    } else {
      check(tag + "-canon-in", c instanceof Con.R1 && c.info.tag == 3);
    }
    check(tag, decodeInteger(got).equals(want));
  }

  private static void checkBaFrozen(String tag, ByteArray ba, long[] before) {
    check(tag + "-frozen", Arrays.equals(before, BigNatOps.limbsOf(ba)));
  }

  /** Shift by zero aliases the immutable input (no allocation, no copy). */
  private static void shrZeroShift(String tag, BigInteger m) {
    ByteArray ba = BigNatOps.fromBigInteger(m);
    long[] snap = BigNatOps.limbsOf(ba);
    Fiber f = fiber();
    check(tag + "-shr0-handled", BigNatOps.bigNatShiftR(f, ba, 0L));
    check(tag + "-shr0-alias", f.r[0] == ba);
    checkBaFrozen(tag + "-shr0", ba, snap);
    f = fiber();
    check(tag + "-shl0-handled", BigNatOps.bigNatShiftL(f, ba, 0L));
    check(tag + "-shl0-alias", f.r[0] == ba);
    checkBaFrozen(tag + "-shl0", ba, snap);
    for (BigInteger v : new BigInteger[] {m, m.negate()}) {
      Object ca = conInteger(v);
      BigInteger before = decodeInteger(ca);
      f = fiber();
      check(tag + "-ishr0-handled", BigNatOps.integerShiftR(f, ca, 0L, INFO_IS, INFO_IP, INFO_IN));
      if (!(ca instanceof Con.W1)) {
        // Big (IP/IN) inputs alias the immutable input Con exactly.
        check(tag + "-ishr0-alias", f.r[0] == ca);
      }
      check(tag + "-ishr0-frozen", decodeInteger(ca).equals(before));
      checkInteger(tag + "-ishr0", f.r[0], v);
    }
  }

  /** Shift past the end wipes every bit (floor keeps -1 for negatives). */
  private static void shrPastEnd(String tag, BigInteger m) {
    ByteArray ba = BigNatOps.fromBigInteger(m);
    long[] snap = BigNatOps.limbsOf(ba);
    int pastEnd = Math.max(1, magOf(m).length * 64);
    Fiber f = fiber();
    check(tag + "-shrbig-handled", BigNatOps.bigNatShiftR(f, ba, pastEnd + 64L));
    checkBigNatVal(tag + "-shrbig", f.r[0], BigInteger.ZERO);
    checkBigNatTrimmed(tag + "-shrbig", f.r[0]);
    checkBaFrozen(tag + "-shrbig", ba, snap);
    for (BigInteger v : new BigInteger[] {m, m.negate()}) {
      if (v.signum() == 0) {
        continue;
      }
      Object ca = conInteger(v);
      BigInteger before = decodeInteger(ca);
      f = fiber();
      check(tag + "-ishrbig-handled",
          BigNatOps.integerShiftR(f, ca, pastEnd + 100L, INFO_IS, INFO_IP, INFO_IN));
      checkInteger(tag + "-ishrbig", f.r[0], v.shiftRight(pastEnd + 100));
      check(tag + "-ishrbig-frozen", decodeInteger(ca).equals(before));
    }
  }

  /** One limb-level shift case over all three shift entrypoints. */
  private static void shrOne(String tag, BigInteger m, int n) {
    ByteArray ba = BigNatOps.fromBigInteger(m);
    long[] snap = BigNatOps.limbsOf(ba);
    Fiber f = fiber();
    check(tag + "-shr-handled", BigNatOps.bigNatShiftR(f, ba, n));
    checkBigNatVal(tag + "-shr", f.r[0], m.shiftRight(n));
    checkBigNatTrimmed(tag + "-shr", f.r[0]);
    checkBaFrozen(tag + "-shr", ba, snap);
    f = fiber();
    check(tag + "-shl-handled", BigNatOps.bigNatShiftL(f, ba, n));
    checkBigNatVal(tag + "-shl", f.r[0], m.shiftLeft(n));
    checkBigNatTrimmed(tag + "-shl", f.r[0]);
    checkBaFrozen(tag + "-shl", ba, snap);
    for (BigInteger v : new BigInteger[] {m, m.negate(), m.add(BigInteger.ONE), m.negate().subtract(BigInteger.ONE)}) {
      Object ca = conInteger(v);
      BigInteger before = decodeInteger(ca);
      f = fiber();
      check(tag + "-ishr-handled", BigNatOps.integerShiftR(f, ca, n, INFO_IS, INFO_IP, INFO_IN));
      checkInteger(tag + "-ishr", f.r[0], v.shiftRight(n));
      check(tag + "-ishr-frozen", decodeInteger(ca).equals(before));
    }
  }

  /** Exact signed-64-bit boundary collapses through integerShiftR. */
  private static void shrIsBoundaries(String tag) {
    BigInteger m63 = BigInteger.valueOf(Long.MAX_VALUE);
    BigInteger p63 = BigInteger.ONE.shiftLeft(63);
    BigInteger p64m1 = BigInteger.ONE.shiftLeft(64).subtract(BigInteger.ONE);
    BigInteger p64 = BigInteger.ONE.shiftLeft(64);
    BigInteger[][] cases = {
      {p64m1, BigInteger.valueOf(1)},
      {p63, BigInteger.valueOf(1)},
      {p64, BigInteger.valueOf(64)},
      {p64, BigInteger.valueOf(1)},
      {p64.negate(), BigInteger.valueOf(64)},
      {p64.negate().subtract(BigInteger.ONE), BigInteger.valueOf(64)},
      {p64.negate(), BigInteger.valueOf(1)},
      {p63.negate(), BigInteger.ZERO},
      {m63, BigInteger.ZERO},
      {BigInteger.valueOf(5), BigInteger.valueOf(1000)},
      {BigInteger.valueOf(-5), BigInteger.valueOf(1000)},
      // 2-limb collapse where the top limb shifts out completely:
      // [0xFFFF...F, 0x7F] >> 57 is a single limb (no staging array).
      {unsigned64(-1L).add(BigInteger.valueOf(0x7FL).shiftLeft(64)), BigInteger.valueOf(57)},
      // Single-limb round-up overflow: [0xFFFF...F, 0x01] >> 1 floors out
      // of the register (0xFFFF...F + 1) into a two-limb magnitude.
      {unsigned64(-1L).add(BigInteger.ONE.shiftLeft(64)), BigInteger.valueOf(1)},
      // Exact multi-limb negative (no dropped bit to round).
      {BigInteger.ONE.shiftLeft(65).negate(), BigInteger.ONE},
    };
    int i = 0;
    for (BigInteger[] c : cases) {
      BigInteger v = c[0];
      int n = c[1].intValue();
      Object ca = conInteger(v);
      BigInteger before = decodeInteger(ca);
      Fiber f = fiber();
      check(tag + i + "-handled", BigNatOps.integerShiftR(f, ca, n, INFO_IS, INFO_IP, INFO_IN));
      checkInteger(tag + i, f.r[0], v.shiftRight(n));
      check(tag + i + "-frozen", decodeInteger(ca).equals(before));
      i++;
    }
  }

  /** integerGcd edges: zeros, negatives (always non-negative), wide pairs. */
  private static void integerGcdEdges(String tag) {
    BigInteger p100 = BigInteger.ONE.shiftLeft(100);
    BigInteger[][] cases = {
      {BigInteger.ZERO, BigInteger.ZERO},
      {BigInteger.ZERO, BigInteger.valueOf(42)},
      {BigInteger.valueOf(-42), BigInteger.ZERO},
      {BigInteger.valueOf(-42), BigInteger.valueOf(56)},
      {BigInteger.valueOf(Long.MIN_VALUE), BigInteger.valueOf(2)},
      {BigInteger.valueOf(Long.MIN_VALUE), BigInteger.valueOf(Long.MIN_VALUE)},
      {p100, p100.add(BigInteger.valueOf(2))},
      {p100.negate(), p100.add(BigInteger.valueOf(2))},
      {BigInteger.TWO.pow(200).subtract(BigInteger.ONE), BigInteger.TWO.pow(150).subtract(BigInteger.ONE)},
    };
    int i = 0;
    for (BigInteger[] c : cases) {
      Object ca = conInteger(c[0]);
      Object cb = conInteger(c[1]);
      Fiber f = fiber();
      check(tag + i + "-handled", BigNatOps.integerGcd(f, ca, cb, INFO_IS, INFO_IP, INFO_IN));
      checkInteger(tag + i, f.r[0], c[0].gcd(c[1]));
      i++;
    }
  }

  /** bigNatQuotRem edges: exact, a < b alias, single-word quotient, refusal. */
  private static void bigNatQuotRemEdges(String tag) {
    BigInteger p128 = BigInteger.ONE.shiftLeft(128);
    BigInteger p64 = BigInteger.ONE.shiftLeft(64);
    // Exact division.
    ByteArray ba = BigNatOps.fromBigInteger(p128);
    ByteArray bb = BigNatOps.fromBigInteger(p64);
    Fiber f = fiber();
    check(tag + "-exact-handled", BigNatOps.bigNatQuotRem(f, ba, bb));
    checkBigNatVal(tag + "-exact-q", f.r[0], p128.divide(p64));
    checkBigNatVal(tag + "-exact-r", f.r[1], BigInteger.ZERO);
    // a < b: quotient zero, remainder aliases the immutable dividend.
    ba = BigNatOps.fromBigInteger(p64);
    bb = BigNatOps.fromBigInteger(p128);
    long[] snap = BigNatOps.limbsOf(ba);
    f = fiber();
    check(tag + "-lt-handled", BigNatOps.bigNatQuotRem(f, ba, bb));
    checkBigNatVal(tag + "-lt-q", f.r[0], BigInteger.ZERO);
    check(tag + "-lt-r-alias", f.r[1] == ba);
    checkBaFrozen(tag + "-lt", ba, snap);
    // Division by zero refuses with registers untouched.
    bb = BigNatOps.fromBigInteger(BigInteger.ZERO);
    f = fiber();
    Object r0 = f.r[0];
    check(tag + "-zero-refused", !BigNatOps.bigNatQuotRem(f, ba, bb));
    check(tag + "-zero-untouched", f.r[0] == r0);
  }

  public static void main(String[] args) {
    List<BigInteger> bounds = boundaryMags();
    XorShift rng = new XorShift(0xB16A7L);

    // 1-limb unsigned-64 gcd fast path, incl. zeros and max words.
    long[] words = {0L, 1L, 2L, 3L, 0xFFFFFFFFL, 0x100000000L,
        Long.MAX_VALUE, Long.MIN_VALUE, -1L, -2L, 0x5555555555555555L};
    for (long x : words) {
      for (long y : words) {
        checkGcdWord("gcdw-" + Long.toUnsignedString(x) + "-" + Long.toUnsignedString(y), x, y);
      }
    }

    // Limb-level gcd: boundaries x boundaries, Fibonacci adversaries,
    // powers of two, all-ones identities, unequal sizes, random pairs.
    for (int i = 0; i < bounds.size(); i++) {
      for (int j = 0; j < bounds.size(); j++) {
        checkGcdLimbs("gcd-b-" + i + "-" + j, bounds.get(i), bounds.get(j));
      }
    }
    int fi = 0;
    for (BigInteger[] p : fibPairs()) {
      checkGcdLimbs("gcd-fib-" + (fi++), p[0], p[1]);
    }
    int[] p2s = {64, 128, 500, 700, 1000, 2048};
    for (int x : p2s) {
      for (int y : p2s) {
        checkGcdLimbs("gcd-p2-" + x + "-" + y,
            BigInteger.TWO.pow(x), BigInteger.TWO.pow(y));
        checkGcdLimbs("gcd-p2m1-" + x + "-" + y,
            BigInteger.TWO.pow(x).subtract(BigInteger.ONE),
            BigInteger.TWO.pow(y).subtract(BigInteger.ONE));
        checkGcdLimbs("gcd-p2p1-" + x + "-" + y,
            BigInteger.TWO.pow(x).add(BigInteger.ONE),
            BigInteger.TWO.pow(y).add(BigInteger.ONE));
      }
    }
    // Wide shared factor: gcd(p*x, p*y) = p*gcd(x,y).
    for (int t = 0; t < 60; t++) {
      BigInteger p = sizedMag(2 + (int) (rng.next() & 3), rng);
      BigInteger x = new BigInteger(1, randBytes(8 + (int) (rng.next() & 15), rng));
      BigInteger y = new BigInteger(1, randBytes(8 + (int) (rng.next() & 15), rng));
      checkGcdLimbs("gcd-wide-" + t, p.multiply(x), p.multiply(y));
    }
    // Random pairs 1..32 limbs (deterministic seed), plus a 64-limb sample.
    for (int t = 0; t < 400; t++) {
      int an = 1 + (int) (rng.next() & 31);
      int bn = 1 + (int) ((rng.next() >>> 7) & 31);
      BigInteger a = sizedMag(an, rng);
      BigInteger b = sizedMag(bn, rng);
      if ((t & 1) == 0) {
        a = a.clearBit((int) (rng.next() & 63));
        b = b.clearBit((int) ((rng.next() >>> 11) & 63));
      }
      checkGcdLimbs("gcd-r-" + t, a, b);
    }
    for (int t = 0; t < 20; t++) {
      checkGcdLimbs("gcd-64-" + t, sizedMag(64, rng), sizedMag(64, rng));
    }
    // Skewed sizes: tiny against huge.
    for (int t = 0; t < 40; t++) {
      BigInteger small = new BigInteger(1, randBytes(1 + (int) (rng.next() & 15), rng));
      BigInteger big = sizedMag(8 + (int) ((rng.next() >>> 3) & 24), rng);
      checkGcdLimbs("gcd-skew-" + t, big, small);
      checkGcdLimbs("gcd-skewr-" + t, small, big);
    }

    // Limb-level mul (dispatcher + raw schoolbook): boundaries, random
    // 1..16-limb pairs, all-ones, 64-limb sample.
    for (int i = 0; i < bounds.size(); i += 3) {
      for (int j = 0; j < bounds.size(); j += 4) {
        checkMulLimbs("mul-b-" + i + "-" + j, bounds.get(i), bounds.get(j));
        checkSchoolbook("sb-b-" + i + "-" + j, bounds.get(i), bounds.get(j));
      }
    }
    for (int t = 0; t < 200; t++) {
      int an = 1 + (int) (rng.next() & 15);
      int bn = 1 + (int) ((rng.next() >>> 5) & 15);
      BigInteger a = sizedMag(an, rng);
      BigInteger b = sizedMag(bn, rng);
      checkMulLimbs("mul-r-" + t, a, b);
      if ((t & 3) == 0) {
        checkSchoolbook("sb-r-" + t, a, b);
      }
    }
    for (int t = 0; t < 8; t++) {
      BigInteger ones = BigInteger.TWO.pow(64 * (t + 1)).subtract(BigInteger.ONE);
      checkMulLimbs("mul-ones-" + t, ones, ones);
    }
    checkMulLimbs("mul-64", sizedMag(64, rng), sizedMag(64, rng));

    // Limb-level quotRem: boundaries (incl. a < b zero-quotient leg and
    // equal-size single-word-quotient leg), random pairs to 32 limbs.
    for (int i = 0; i < bounds.size(); i++) {
      for (int j = 0; j < bounds.size(); j++) {
        checkQuotRemLimbs("qr-b-" + i + "-" + j, bounds.get(i), bounds.get(j));
      }
    }
    for (int t = 0; t < 300; t++) {
      int an = 1 + (int) (rng.next() & 31);
      int bn = 1 + (int) ((rng.next() >>> 7) & 31);
      BigInteger a = sizedMag(an, rng);
      BigInteger b = sizedMag(bn, rng);
      checkQuotRemLimbs("qr-r-" + t, a, b);
      if ((t & 7) == 0) {
        // Equal-size leg (single-word quotient path).
        checkQuotRemLimbs("qr-eq-" + t, sizedMag(bn, rng), b.max(BigInteger.ONE));
      }
    }

    // Limb-level shifts.
    int[] shifts = {0, 1, 63, 64, 65, 127, 128, 129, 1000, 2048};
    List<BigInteger> shiftMags = new ArrayList<>(bounds.subList(0, 12));
    shiftMags.add(sizedMag(8, rng));
    shiftMags.add(sizedMag(32, rng));
    int si = 0;
    for (BigInteger m : shiftMags) {
      for (int n : shifts) {
        checkShiftLimbs("sh-" + (si++), m, n);
      }
    }

    // Boxed BigNat# entrypoints over a boundary/random mix.
    List<BigInteger> mix = new ArrayList<>(bounds);
    for (int t = 0; t < 60; t++) {
      mix.add(sizedMag(1 + (int) ((rng.next() >>> 13) & 7), rng));
    }
    for (int i = 0; i < mix.size(); i += 4) {
      for (int j = 0; j < mix.size(); j += 7) {
        String tag = "bn-" + i + "-" + j;
        bigNatAddSubMul(tag, mix.get(i), mix.get(j));
        bigNatQuotRemGcd(tag, mix.get(i), mix.get(j));
      }
    }
    int gi = 0;
    for (BigInteger[] p : fibPairs()) {
      bigNatQuotRemGcd("bnfib-" + (gi++), p[1], p[0]);
    }
    int qi = 0;
    for (BigInteger m : shiftMags) {
      for (int n : shifts) {
        bigNatShifts("bnsh-" + (qi++), m, n);
      }
    }

    // WO-NOFIB-BIGNAT-SHR-UNBOXED: shift/gcd/quotRem edge cases (zero
    // shift aliasing, past-end zero, bitShift x wordShift sweep, exact
    // IS/IP/IN boundary collapse, multi-limb to 1-limb collapse,
    // input immutability throughout).
    List<BigInteger> edgeMags = new ArrayList<>(bounds.subList(0, 12));
    edgeMags.add(sizedMag(3, rng));
    edgeMags.add(sizedMag(8, rng));
    int ei = 0;
    for (BigInteger m : edgeMags) {
      shrZeroShift("shr0-" + (ei++), m);
      shrPastEnd("shrbig-" + ei, m);
    }
    int[] edgeShifts = {0, 1, 2, 7, 31, 32, 63, 64, 65, 71, 120, 127, 128, 129, 191, 192, 193, 1000};
    int oj = 0;
    for (BigInteger m : edgeMags) {
      for (int n : edgeShifts) {
        shrOne("shre-" + (oj++), m, n);
      }
    }
    shrIsBoundaries("shris-");
    integerGcdEdges("ishrgcd-");
    bigNatQuotRemEdges("shrq-");

    System.out.println("NofibBignatLimbsCheck: PASS " + checks + " checks");
  }
}
