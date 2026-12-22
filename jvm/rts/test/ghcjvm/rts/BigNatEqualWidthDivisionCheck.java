// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.math.BigInteger;
import java.util.Random;

/**
 * Triad for the threaded-probe, register-packed equal-width
 * {@code integerQuotRem}/{@code integerDivMod} lane in {@link BigNatOps}
 * (see Note [Threaded equal-width pair division] there).
 *
 * <p>Outcome legs are constructed deterministically and their shapes
 * self-checked in-test (effective limb counts, sign relations, and the
 * {@code |a| - |b|} versus {@code |b|} relation), so a construction
 * mistake fails here instead of silently missing its leg:
 * equal magnitudes, strictly-less magnitudes (truncating and same-sign
 * flooring answers, plus the opposite-sign flooring adjust), the
 * single-subtract window {@code |b| <= |a| < 2|b|} (truncating and
 * opposite-sign flooring adjust), and the decline boundary
 * {@code |a| >= 2|b|} at equal effective width, which is reachable
 * only for a divisor whose top limb is below half range (a normalized
 * top-bit-set divisor at equal width always has {@code |a| < 2|b|}).
 * Flooring legs always run on freshly built operand {@code Con}s:
 * {@code integerDivMod} derives its answer in O(1) from a cached
 * {@code integerQuotRem} on the identical object pair, so reusing the
 * truncating call's objects would never enter the flooring lane.
 * Canonical operands check the dividend-alias remainder by identity;
 * untrimmed (extra zero limbs) and pinned-at-birth operands check the
 * repack and per-limb fallback legs, with pinned limbs verified
 * unmutated afterwards.
 *
 * <ul>
 * <li>regression: all-ones borrow chains and the exact
 * {@code |a| = 2|b| - 1} / {@code |a| = 2|b|} boundaries at widths
 * 1..5 and 8, all sign combinations, against the oracle.
 * <li>positive (+): the deterministic outcome legs above at widths
 * 1..5 and 8 (register kernel at <=4 limbs, array body wider),
 * seeded randomized differentials (widths 1..9, 16, 17, differing
 * widths, IS/IP boundary), untrimmed backings, canonical aliasing,
 * pinned shapes; reconstruction law checked throughout. Exact
 * allocation charges under semantic Infos: each fresh output Con
 * charged once (16 bytes here), an aliased remainder charged zero.
 * <li>negative (-): zero divisors (small, wide, pinned wide),
 * unevaluated thunk (never forced), null, wrong tag, ragged and
 * empty backings refuse fail-closed (false, registers untouched,
 * allocation counter unchanged).
 * </ul>
 *
 * <p>Run: {@code java -cp <classes> ghcjvm.rts.BigNatEqualWidthDivisionCheck}.
 * Any failure throws.
 */
public final class BigNatEqualWidthDivisionCheck {
  private BigNatEqualWidthDivisionCheck() {}

  private static final Info INFO_IS = Info.constructor("IS", 1, new byte[] {Abi.REP_INT});
  private static final Info INFO_IP = Info.constructor("IP", 2, new byte[] {Abi.REP_REF});
  private static final Info INFO_IN = Info.constructor("IN", 3, new byte[] {Abi.REP_REF});
  // Semantic-tagged twins for the allocation-charge legs: legacy
  // descriptors charge zero (see BigNatOps.chargeCon), so only these
  // make fresh-vs-aliased charging observable. Each charges 16 bytes
  // (one header word plus one payload word).
  private static final Info INFO_CIS =
      Info.constructor("IS", 1, new byte[] {Abi.REP_INT}, new String[] {"int"});
  private static final Info INFO_CIP =
      Info.constructor("IP", 2, new byte[] {Abi.REP_REF}, new String[] {"unlifted"});
  private static final Info INFO_CIN =
      Info.constructor("IN", 3, new byte[] {Abi.REP_REF}, new String[] {"unlifted"});

  private static final Object SENTINEL_R = new Object();
  private static final Object SENTINEL_R2 = new Object();
  private static int checks = 0;

  private static void check(String name, boolean cond) {
    checks++;
    if (!cond) {
      throw new AssertionError("BigNatEqualWidthDivisionCheck: " + name);
    }
  }

  private static Fiber fiber() {
    return new Fiber(1000, 1000, false);
  }

  /** Never-entered thunk code: entering it fails the run. */
  private static final class NeverRun extends Code {
    private final Info self = Info.thunk(this, 0, "equalwidth-neverrun");

    Info entry() {
      return self;
    }

    @Override
    public int run(int label, Fiber f) {
      throw new AssertionError("BigNatEqualWidthDivisionCheck: thunk entered");
    }

    @Override
    public Info info(int label) {
      throw new AssertionError("BigNatEqualWidthDivisionCheck: thunk info read");
    }
  }

  private static Object conInteger(BigInteger v) {
    if (v.bitLength() <= 63) {
      return new Con.W1(INFO_IS, v.longValue());
    }
    if (v.signum() > 0) {
      return new Con.R1(INFO_IP, BigNatOps.fromBigInteger(v));
    }
    return new Con.R1(INFO_IN, BigNatOps.fromBigInteger(v.negate()));
  }

  /** Effective (trimmed) limb count of a nonzero magnitude. */
  private static int effOf(BigInteger mag) {
    return (mag.abs().bitLength() + 63) / 64;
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
    throw new AssertionError("BigNatEqualWidthDivisionCheck: undecodable con");
  }

  private static BigInteger[] oracleFloor(BigInteger a, BigInteger b) {
    BigInteger[] t = a.divideAndRemainder(b);
    if (t[1].signum() != 0 && (t[1].signum() < 0) != (b.signum() < 0)) {
      return new BigInteger[] {t[0].subtract(BigInteger.ONE), t[1].add(b)};
    }
    return t;
  }

  /** Truncating pair on the given operand objects vs oracle + laws. */
  private static void checkTrunc(String name, Object ca, Object cb, BigInteger a, BigInteger b) {
    BigInteger[] tq = a.divideAndRemainder(b);
    Fiber f = fiber();
    check(name + "-quotrem-runs", BigNatOps.integerQuotRem(f, ca, cb, INFO_IS, INFO_IP, INFO_IN));
    BigInteger q = decodeInteger(f.r[0]);
    BigInteger r = decodeInteger(f.r[1]);
    check(name + "-quotrem", q.equals(tq[0]) && r.equals(tq[1]));
    check(name + "-quotrem-recon", q.multiply(b).add(r).equals(a));
    check(name + "-quotrem-bound", r.abs().compareTo(b.abs()) < 0);
  }

  /** Flooring pair on the given operand objects vs oracle + laws. */
  private static void checkFloor(String name, Object ca, Object cb, BigInteger a, BigInteger b) {
    BigInteger[] fl = oracleFloor(a, b);
    Fiber f = fiber();
    check(name + "-divmod-runs", BigNatOps.integerDivMod(f, ca, cb, INFO_IS, INFO_IP, INFO_IN));
    BigInteger q = decodeInteger(f.r[0]);
    BigInteger r = decodeInteger(f.r[1]);
    check(name + "-divmod", q.equals(fl[0]) && r.equals(fl[1]));
    check(name + "-divmod-recon", q.multiply(b).add(r).equals(a));
    check(name + "-divmod-bound", r.abs().compareTo(b.abs()) < 0);
    check(name + "-divmod-sign", r.signum() == 0 || r.signum() == b.signum());
  }

  /**
   * Both pair entries vs oracle, fresh fiber per call, reconstruction
   * law. The flooring entry gets freshly built operand objects: a
   * flooring call on the truncating call's identical pair is answered
   * from the cached truncating pair and never enters the lane.
   */
  private static void checkPair(String name, BigInteger a, BigInteger b) {
    check(name + "-nonzero-divisor", b.signum() != 0);
    checkTrunc(name, conInteger(a), conInteger(b), a, b);
    checkFloor(name, conInteger(a), conInteger(b), a, b);
  }

  /** Truncating-only pair on fresh operands (flooring lane stays cold). */
  private static void checkTruncPair(String name, BigInteger a, BigInteger b) {
    check(name + "-nonzero-divisor", b.signum() != 0);
    checkTrunc(name, conInteger(a), conInteger(b), a, b);
  }

  /** Flooring-only pair on fresh operands (no cached truncating pair). */
  private static void checkFloorPair(String name, BigInteger a, BigInteger b) {
    check(name + "-nonzero-divisor", b.signum() != 0);
    checkFloor(name, conInteger(a), conInteger(b), a, b);
  }

  /** Magnitude with exactly {@code e} effective limbs (top bit set). */
  private static BigInteger magEff(Random rnd, int e) {
    BigInteger m = new BigInteger(64 * e, rnd);
    return m.setBit(64 * e - 1).setBit(64 * (e - 1));
  }

  private static BigInteger signed(BigInteger m, int s) {
    return s < 0 ? m.negate() : m;
  }

  /** R1 Con with {@code extra} trailing zero limbs in the raw backing. */
  private static Con rawCon(BigInteger mag, int sign, int extra) {
    int eff = effOf(mag);
    long[] limbs = new long[eff + extra];
    BigInteger rest = mag;
    for (int i = 0; i < eff; i++) {
      limbs[i] = rest.longValue();
      rest = rest.shiftRight(64);
    }
    Info use = sign > 0 ? INFO_IP : INFO_IN;
    return new Con.R1(use, ByteArray.wrapWords(limbs, limbs.length << 3));
  }

  /** R1 Con on a pinned-at-birth backing holding exactly {@code e} limbs. */
  private static Con pinnedCon(BigInteger mag, int sign, int e) {
    ByteArray ba = new ByteArray(e << 3, true);
    BigInteger rest = mag;
    for (int i = 0; i < e; i++) {
      ba.writeInt64(i << 3, rest.longValue());
      rest = rest.shiftRight(64);
    }
    Info use = sign > 0 ? INFO_IP : INFO_IN;
    return new Con.R1(use, ba);
  }

  private static void checkPinnedUnmutated(String name, Con c, BigInteger mag, int e) {
    ByteArray ba = (ByteArray) ((Con.R1) c).r0;
    BigInteger rest = mag;
    for (int i = 0; i < e; i++) {
      check(name + "-limb" + i, ba.readInt64(i << 3) == rest.longValue());
      rest = rest.shiftRight(64);
    }
  }

  // ------------------------------------------------------------ regression

  private static void boundaryRegressions() {
    // All-ones borrow chains at widths 1..5 and 8, all sign mixes.
    for (int e : new int[] {1, 2, 3, 4, 5, 8}) {
      BigInteger allOnes = BigInteger.ONE.shiftLeft(64 * e).subtract(BigInteger.ONE);
      BigInteger topBit = BigInteger.ONE.shiftLeft(64 * e - 1);
      for (int[] s : new int[][] {{1, 1}, {1, -1}, {-1, 1}, {-1, -1}}) {
        // |a| = 2|b| - 1 with |b| normalized: |a| has eff e+1, so this
        // is the differing-width dispatch, not the same-width lane.
        checkPair("eqwidth-bound-" + e + "-wide2w-" + s[0] + s[1],
            signed(topBit.shiftLeft(1).subtract(BigInteger.ONE), s[0]),
            signed(topBit, s[1]));
        checkPair("eqwidth-bound-" + e + "-borrow-" + s[0] + s[1],
            signed(allOnes, s[0]), signed(topBit.add(BigInteger.ONE), s[1]));
        checkPair("eqwidth-bound-" + e + "-eq-" + s[0] + s[1],
            signed(allOnes, s[0]), signed(allOnes, s[1]));
      }
    }
  }

  // ------------------------------------------------------- outcome legs

  private static void shapeCheck(String name, BigInteger am, BigInteger bm, int e) {
    check(name + "-shape-eff", effOf(am) == e && effOf(bm) == e);
  }

  private static void outcomeLegs() {
    int[][] signs = {{1, 1}, {1, -1}, {-1, 1}, {-1, -1}};
    for (int e : new int[] {1, 2, 3, 4, 5, 8}) {
      // Low limbs all-ones below the top two limbs (empty when e == 1),
      // so +/-1 steps propagate borrows/carries across limbs.
      BigInteger low = e > 1
          ? BigInteger.ONE.shiftLeft(64 * (e - 1)).subtract(BigInteger.ONE)
          : BigInteger.ZERO;
      // Normalized divisor: top limb has its top bit set.
      BigInteger bmN = BigInteger.ONE.shiftLeft(64 * e - 1).add(low).add(BigInteger.valueOf(3));
      BigInteger amLess = bmN.subtract(BigInteger.ONE);
      BigInteger amQ1 = bmN.add(BigInteger.ONE);
      // Half-range divisor: top limb in [2^62, 2^63), so |a| >= 2|b|
      // still fits e effective limbs (same-width decline shapes).
      BigInteger bmU = BigInteger.ONE.shiftLeft(64 * e - 2).add(low)
          .add(BigInteger.valueOf(3));
      BigInteger amJustBelow = bmU.shiftLeft(1).subtract(BigInteger.ONE); // d = bmU - 1
      BigInteger amDeclineEq = bmU.shiftLeft(1); // d = bmU
      BigInteger amDeclineGt = bmU.multiply(BigInteger.valueOf(3))
          .subtract(BigInteger.ONE); // d = 2*bmU - 1 > bmU

      shapeCheck("eqwidth-out-eq-" + e, bmN, bmN, e);
      shapeCheck("eqwidth-out-less-" + e, amLess, bmN, e);
      check("eqwidth-out-less-rel-" + e, amLess.compareTo(bmN) < 0);
      shapeCheck("eqwidth-out-q1-" + e, amQ1, bmN, e);
      check("eqwidth-out-q1-rel-" + e,
          amQ1.compareTo(bmN) >= 0 && amQ1.subtract(bmN).compareTo(bmN) < 0);
      shapeCheck("eqwidth-out-below-" + e, amJustBelow, bmU, e);
      check("eqwidth-out-below-rel-" + e,
          amJustBelow.subtract(bmU).compareTo(bmU) < 0);
      shapeCheck("eqwidth-out-declineeq-" + e, amDeclineEq, bmU, e);
      check("eqwidth-out-declineeq-rel-" + e,
          amDeclineEq.subtract(bmU).compareTo(bmU) == 0);
      shapeCheck("eqwidth-out-declinegt-" + e, amDeclineGt, bmU, e);
      check("eqwidth-out-declinegt-rel-" + e,
          amDeclineGt.subtract(bmU).compareTo(bmU) > 0);

      for (int[] s : signs) {
        String tag = "-" + e + "-" + s[0] + s[1];
        // Equal magnitudes: q = +-1, r = 0 (both entries).
        checkPair("eqwidth-out-eq" + tag, signed(bmN, s[0]), signed(bmN, s[1]));
        // Strictly-less magnitudes: truncating (0, a); flooring same-sign
        // (0, a), opposite-sign (-1, b - a) adjust.
        checkTruncPair("eqwidth-out-less" + tag, signed(amLess, s[0]), signed(bmN, s[1]));
        checkFloorPair("eqwidth-out-less" + tag, signed(amLess, s[0]), signed(bmN, s[1]));
        // Single-subtract window: truncating +-1; flooring opposite-sign
        // (-2, -(b - d)) adjust.
        checkTruncPair("eqwidth-out-q1" + tag, signed(amQ1, s[0]), signed(bmN, s[1]));
        checkFloorPair("eqwidth-out-q1" + tag, signed(amQ1, s[0]), signed(bmN, s[1]));
        // Just below decline: d = b - 1 still answers in-lane.
        checkTruncPair("eqwidth-out-below" + tag, signed(amJustBelow, s[0]), signed(bmU, s[1]));
        checkFloorPair("eqwidth-out-below" + tag, signed(amJustBelow, s[0]), signed(bmU, s[1]));
        // Decline boundary and beyond at equal width: d >= b declines
        // to the general leg; answers must stay exact for both entries.
        checkPair("eqwidth-out-declineeq" + tag, signed(amDeclineEq, s[0]), signed(bmU, s[1]));
        checkPair("eqwidth-out-declinegt" + tag, signed(amDeclineGt, s[0]), signed(bmU, s[1]));
      }
    }
  }

  // --------------------------------------------------- canonical legs

  private static void canonicalLegs() {
    for (int e : new int[] {2, 3, 5, 8}) {
      BigInteger low = BigInteger.ONE.shiftLeft(64 * (e - 1)).subtract(BigInteger.ONE);
      BigInteger magB = BigInteger.ONE.shiftLeft(64 * e - 1).add(low)
          .add(BigInteger.valueOf(3));
      BigInteger magA = magB.subtract(BigInteger.ONE); // strictly-less shape
      shapeCheck("eqwidth-canon-" + e, magA, magB, e);
      for (int s : new int[] {1, -1}) {
        // Canonical dividend, same-sign less: remainder aliases the
        // dividend Con itself (identity), quotient zero. Both entries.
        Con caT = (Con) conInteger(signed(magA, s));
        Con cbT = (Con) conInteger(signed(magB, s));
        Fiber f1 = fiber();
        check("eqwidth-canon-alias-trunc-" + e + "-" + s,
            BigNatOps.integerQuotRem(f1, caT, cbT, INFO_IS, INFO_IP, INFO_IN));
        check("eqwidth-canon-alias-trunc-id-" + e + "-" + s,
            f1.r[1] == caT && decodeInteger(f1.r[0]).signum() == 0);
        Con caF = (Con) conInteger(signed(magA, s));
        Con cbF = (Con) conInteger(signed(magB, s));
        Fiber f2 = fiber();
        check("eqwidth-canon-alias-floor-" + e + "-" + s,
            BigNatOps.integerDivMod(f2, caF, cbF, INFO_IS, INFO_IP, INFO_IN));
        check("eqwidth-canon-alias-floor-id-" + e + "-" + s,
            f2.r[1] == caF && decodeInteger(f2.r[0]).signum() == 0);
        // Opposite-sign flooring on a canonical dividend must NOT
        // alias: q = -1, r = sb * (|b| - |a|) is a fresh pack.
        int os = -s;
        Con caO = (Con) conInteger(signed(magA, s));
        Con cbO = (Con) conInteger(signed(magB, os));
        Fiber f3 = fiber();
        check("eqwidth-canon-oppfloor-" + e + "-" + s,
            BigNatOps.integerDivMod(f3, caO, cbO, INFO_IS, INFO_IP, INFO_IN));
        check("eqwidth-canon-oppfloor-fresh-" + e + "-" + s,
            f3.r[1] != caO && decodeInteger(f3.r[0]).equals(BigInteger.valueOf(-1))
                && decodeInteger(f3.r[1]).equals(signed(BigInteger.ONE, os)));
        // Non-canonical dividend (extra zero limbs), same-sign less:
        // remainder is a fresh trimmed pack of |a|, never the alias.
        Con caRaw = rawCon(magA, s, 2);
        Con cbRaw = (Con) conInteger(signed(magB, s));
        Fiber f4 = fiber();
        check("eqwidth-canon-raw-trunc-" + e + "-" + s,
            BigNatOps.integerQuotRem(f4, caRaw, cbRaw, INFO_IS, INFO_IP, INFO_IN));
        check("eqwidth-canon-raw-trunc-fresh-" + e + "-" + s,
            f4.r[1] != caRaw && decodeInteger(f4.r[1]).equals(signed(magA, s))
                && decodeInteger(f4.r[0]).signum() == 0);
        Con caRawF = rawCon(magA, s, 1);
        Con cbRawF = (Con) conInteger(signed(magB, s));
        Fiber f5 = fiber();
        check("eqwidth-canon-raw-floor-" + e + "-" + s,
            BigNatOps.integerDivMod(f5, caRawF, cbRawF, INFO_IS, INFO_IP, INFO_IN));
        check("eqwidth-canon-raw-floor-fresh-" + e + "-" + s,
            f5.r[1] != caRawF && decodeInteger(f5.r[1]).equals(signed(magA, s)));
      }
    }
  }

  // --------------------------------------------- allocation charges

  /**
   * One pair call under the semantic Infos asserting the exact
   * allocation-counter delta: {@code expectedCharge} bytes, cross-checked
   * against the fresh outputs' own charges (aliased remainder: zero).
   * Callers pass fresh operand objects per call so a flooring call never
   * answers from a cached truncating pair instead of the lane.
   */
  private static void expectPairCharge(String name, boolean floor, Object ca, Object cb,
      BigInteger a, BigInteger b, boolean aliased, long expectedCharge) {
    Fiber f = fiber();
    long before = AllocationCounterOps.readCurrent(f);
    boolean runs = floor
        ? BigNatOps.integerDivMod(f, ca, cb, INFO_CIS, INFO_CIP, INFO_CIN)
        : BigNatOps.integerQuotRem(f, ca, cb, INFO_CIS, INFO_CIP, INFO_CIN);
    check(name + "-runs", runs);
    Con q = (Con) f.r[0];
    Con r = (Con) f.r[1];
    BigInteger[] exp = floor ? oracleFloor(a, b) : a.divideAndRemainder(b);
    check(name + "-values", decodeInteger(q).equals(exp[0])
        && decodeInteger(r).equals(exp[1]));
    check(name + "-alias", aliased ? r == ca : r != ca);
    check(name + "-charge", before - AllocationCounterOps.readCurrent(f) == expectedCharge);
    check(name + "-charge-shape", expectedCharge
        == q.info.chargeBytes + (r == ca ? 0L : r.info.chargeBytes));
  }

  /** Refusal under the semantic Infos: false, registers and counter untouched. */
  private static void expectChargeRefusal(String name, Object a, Object b) {
    Fiber f1 = fiber();
    f1.r[0] = SENTINEL_R;
    f1.r[1] = SENTINEL_R2;
    long before1 = AllocationCounterOps.readCurrent(f1);
    check(name + "-quotrem-refuses",
        !BigNatOps.integerQuotRem(f1, a, b, INFO_CIS, INFO_CIP, INFO_CIN)
            && f1.r[0] == SENTINEL_R && f1.r[1] == SENTINEL_R2
            && AllocationCounterOps.readCurrent(f1) == before1);
    Fiber f2 = fiber();
    f2.r[0] = SENTINEL_R;
    f2.r[1] = SENTINEL_R2;
    long before2 = AllocationCounterOps.readCurrent(f2);
    check(name + "-divmod-refuses",
        !BigNatOps.integerDivMod(f2, a, b, INFO_CIS, INFO_CIP, INFO_CIN)
            && f2.r[0] == SENTINEL_R && f2.r[1] == SENTINEL_R2
            && AllocationCounterOps.readCurrent(f2) == before2);
  }

  private static void allocationChargeLegs() {
    check("eqwidth-charge-fixture-is", INFO_CIS.chargeBytes == 16L);
    check("eqwidth-charge-fixture-ip", INFO_CIP.chargeBytes == 16L);
    check("eqwidth-charge-fixture-in", INFO_CIN.chargeBytes == 16L);
    check("eqwidth-charge-fixture-legacy-zero",
        INFO_IS.chargeBytes >= 0L && !INFO_IS.hasSemanticFieldReps());
    for (int e : new int[] {2, 5}) {
      BigInteger low = BigInteger.ONE.shiftLeft(64 * (e - 1)).subtract(BigInteger.ONE);
      BigInteger magB = BigInteger.ONE.shiftLeft(64 * e - 1).add(low)
          .add(BigInteger.valueOf(3));
      BigInteger magA = magB.subtract(BigInteger.ONE); // strictly-less shape
      BigInteger magQ1 = magB.add(magB.shiftRight(1)); // q1, remainder >= 2^63
      shapeCheck("eqwidth-charge-" + e, magA, magB, e);
      check("eqwidth-charge-q1-shape-" + e,
          effOf(magQ1) == e && magQ1.subtract(magB).compareTo(magB) < 0
              && magQ1.subtract(magB).bitLength() > 63);
      String tag = "-" + e;
      // Aliased remainder (canonical, same-sign less): only the fresh
      // IS zero quotient is charged (16), both entries, fresh objects.
      expectPairCharge("eqwidth-charge-alias-trunc" + tag, false,
          conInteger(magA), conInteger(magB), magA, magB, true, 16L);
      expectPairCharge("eqwidth-charge-alias-floor" + tag, true,
          conInteger(magA), conInteger(magB), magA, magB, true, 16L);
      // Same magnitudes, opposite sign: flooring remainder is a fresh
      // pack, so both outputs charge (32) and nothing aliases.
      expectPairCharge("eqwidth-charge-oppfloor-less" + tag, true,
          conInteger(magA), conInteger(magB.negate()), magA, magB.negate(), false, 32L);
      // Non-canonical (untrimmed) dividend, same values as the alias
      // legs: remainder repacked fresh (IP), so both outputs charge.
      expectPairCharge("eqwidth-charge-raw-trunc" + tag, false,
          rawCon(magA, 1, 2), conInteger(magB), magA, magB, false, 32L);
      expectPairCharge("eqwidth-charge-raw-floor" + tag, true,
          rawCon(magA, 1, 2), conInteger(magB), magA, magB, false, 32L);
      // Equal magnitudes: fresh IS quotient and IS zero remainder (32).
      expectPairCharge("eqwidth-charge-equal" + tag, false,
          conInteger(magB), conInteger(magB.negate()), magB, magB.negate(), false, 32L);
      // Single-subtract with a wide remainder: fresh IS quotient and
      // fresh IP remainder (32), truncating then flooring-adjust legs.
      expectPairCharge("eqwidth-charge-q1-trunc" + tag, false,
          conInteger(magQ1), conInteger(magB), magQ1, magB, false, 32L);
      expectPairCharge("eqwidth-charge-q1-oppfloor" + tag, true,
          conInteger(magQ1.negate()), conInteger(magB), magQ1.negate(), magB, false, 32L);
    }
    // Refusals charge exactly zero under the semantic Infos.
    Object seven = conInteger(BigInteger.valueOf(7));
    expectChargeRefusal("eqwidth-charge-refuse-zero-small", seven,
        conInteger(BigInteger.ZERO));
    expectChargeRefusal("eqwidth-charge-refuse-zero-wide", seven,
        new Con.R1(INFO_IP, ByteArray.wrapWords(new long[] {0L, 0L}, 16)));
    expectChargeRefusal("eqwidth-charge-refuse-thunk",
        new Thunk(new NeverRun().entry()), seven);
    expectChargeRefusal("eqwidth-charge-refuse-null-den", seven, null);
    expectChargeRefusal("eqwidth-charge-refuse-ragged",
        new Con.R1(INFO_IP, new ByteArray(12)), seven);
  }

  // ------------------------------------------------------- pinned legs

  private static void pinnedLegs() {
    for (int e : new int[] {2, 3, 5}) {
      BigInteger low = BigInteger.ONE.shiftLeft(64 * (e - 1)).subtract(BigInteger.ONE);
      BigInteger magB = BigInteger.ONE.shiftLeft(64 * e - 1).add(low)
          .add(BigInteger.valueOf(3));
      BigInteger magLess = magB.subtract(BigInteger.ONE);
      BigInteger magQ1 = magB.add(BigInteger.ONE);
      BigInteger magU = BigInteger.ONE.shiftLeft(64 * e - 2).add(low)
          .add(BigInteger.valueOf(3));
      BigInteger magDecline = magU.shiftLeft(1); // d == |b|: decline shape
      shapeCheck("eqwidth-pin-decline-" + e, magDecline, magU, e);

      // Equal pinned magnitudes, opposite signs: q = -1, r = 0.
      Con eqA = pinnedCon(magB, 1, e);
      Con eqB = pinnedCon(magB, -1, e);
      checkFloor("eqwidth-pin-eq", eqA, eqB, magB, magB.negate());
      checkPinnedUnmutated("eqwidth-pin-eq-a", eqA, magB, e);
      checkPinnedUnmutated("eqwidth-pin-eq-b", eqB, magB, e);
      // Strictly-less pinned dividend, opposite-sign flooring adjust.
      Con ltA = pinnedCon(magLess, 1, e);
      Con ltB = pinnedCon(magB, -1, e);
      checkFloor("eqwidth-pin-less-opp", ltA, ltB, magLess, magB.negate());
      checkPinnedUnmutated("eqwidth-pin-less-a", ltA, magLess, e);
      checkPinnedUnmutated("eqwidth-pin-less-b", ltB, magB, e);
      // Single-subtract pinned dividend, opposite-sign flooring adjust.
      Con q1A = pinnedCon(magQ1, -1, e);
      Con q1B = pinnedCon(magB, 1, e);
      checkFloor("eqwidth-pin-q1-opp", q1A, q1B, magQ1.negate(), magB);
      checkPinnedUnmutated("eqwidth-pin-q1-a", q1A, magQ1, e);
      checkPinnedUnmutated("eqwidth-pin-q1-b", q1B, magB, e);
      // Mixed pinned dividend / unpinned divisor, truncating q1.
      Con mixA = pinnedCon(magQ1, 1, e);
      checkTrunc("eqwidth-pin-mixed-trunc", mixA, conInteger(magB), magQ1, magB);
      checkPinnedUnmutated("eqwidth-pin-mixed-a", mixA, magQ1, e);
      // Decline shape on pinned operands, both entries (fresh pins).
      Con dA = pinnedCon(magDecline, 1, e);
      Con dB = pinnedCon(magU, -1, e);
      checkTrunc("eqwidth-pin-decline", dA, dB, magDecline, magU.negate());
      checkPinnedUnmutated("eqwidth-pin-decline-a", dA, magDecline, e);
      Con dA2 = pinnedCon(magDecline, 1, e);
      Con dB2 = pinnedCon(magU, -1, e);
      checkFloor("eqwidth-pin-decline", dA2, dB2, magDecline, magU.negate());
      checkPinnedUnmutated("eqwidth-pin-decline2-a", dA2, magDecline, e);
      // Pinned dividend with one trailing zero limb (untrimmed raw
      // width e+1, effective width e), strictly-less truncating.
      Con rawA = pinnedCon(magLess, 1, e + 1);
      checkTrunc("eqwidth-pin-raw-less", rawA, conInteger(magB), magLess, magB);
      checkPinnedUnmutated("eqwidth-pin-raw-a", rawA, magLess, e + 1);
    }
  }

  // ------------------------------------------------------------ positive

  private static void untrimmedBackingLegs() {
    Random rnd = new Random(424242);
    for (int e : new int[] {2, 3, 4}) {
      for (int extra = 1; extra <= 2; extra++) {
        BigInteger mb = magEff(rnd, e);
        BigInteger ma = mb.add(BigInteger.ONE); // q1 shape, borrow-light
        BigInteger a = ma;
        BigInteger b = mb.negate();
        checkTrunc("eqwidth-raw-trunc-" + e + "-" + extra,
            rawCon(ma, 1, extra), rawCon(mb, -1, extra), a, b);
        checkFloor("eqwidth-raw-floor-" + e + "-" + extra,
            rawCon(ma, 1, extra), rawCon(mb, -1, extra), a, b);
      }
    }
  }

  private static void randomizedDifferentials() {
    Random rnd = new Random(0x5EED1234L);
    int[] widths = {1, 2, 3, 4, 5, 6, 7, 8, 9, 16, 17};
    int[][] signs = {{1, 1}, {1, -1}, {-1, 1}, {-1, -1}};
    int iter = 0;
    for (int e : widths) {
      int reps = e <= 8 ? 60 : 12;
      for (int i = 0; i < reps; i++) {
        BigInteger bm = magEff(rnd, e);
        BigInteger am;
        switch (iter % 5) {
          case 0 -> am = bm; // equal
          case 1 -> am = bm.subtract(BigInteger.ONE).max(BigInteger.ONE); // less/q1 edge
          case 2 -> am = bm.add(new BigInteger(64 * e, rnd).mod(bm)); // q1: [b, 2b)
          // q>=2 at normalized width spills to eff e+1: differing-width
          // dispatch, not the same-width decline (see outcomeLegs).
          case 3 -> am = bm.shiftLeft(1).add(BigInteger.valueOf(rnd.nextInt(1024)));
          default -> am = magEff(rnd, e); // arbitrary equal width
        }
        int[] s = signs[iter % 4];
        checkPair("eqwidth-rand-" + e + "-" + iter, signed(am, s[0]), signed(bm, s[1]));
        iter++;
      }
    }
    // Differing widths through the same public entries (dispatch parity).
    for (int i = 0; i < 120; i++) {
      int ea = 1 + rnd.nextInt(9);
      int eb = 1 + rnd.nextInt(9);
      BigInteger bm = magEff(rnd, eb);
      BigInteger am = new BigInteger(64 * ea, rnd).setBit(64 * ea - 1);
      int[] s = signs[i % 4];
      checkPair("eqwidth-diffwidth-" + i, signed(am, s[0]), signed(bm, s[1]));
    }
    // Small-word mixes around the IS/IP boundary.
    BigInteger two63 = BigInteger.ONE.shiftLeft(63);
    checkPair("eqwidth-boundary-is", two63.negate(), BigInteger.valueOf(-1));
    checkPair("eqwidth-boundary-is2", two63, two63.add(BigInteger.ONE));
    checkPair("eqwidth-boundary-is3",
        two63.add(BigInteger.ONE), two63.negate());
  }

  // ------------------------------------------------------------ negative

  private static void expectRefusal(String name, Object a, Object b) {
    Fiber f1 = fiber();
    f1.r[0] = SENTINEL_R;
    f1.r[1] = SENTINEL_R2;
    check(name + "-quotrem-refuses",
        !BigNatOps.integerQuotRem(f1, a, b, INFO_IS, INFO_IP, INFO_IN)
            && f1.r[0] == SENTINEL_R && f1.r[1] == SENTINEL_R2);
    Fiber f2 = fiber();
    f2.r[0] = SENTINEL_R;
    f2.r[1] = SENTINEL_R2;
    check(name + "-divmod-refuses",
        !BigNatOps.integerDivMod(f2, a, b, INFO_IS, INFO_IP, INFO_IN)
            && f2.r[0] == SENTINEL_R && f2.r[1] == SENTINEL_R2);
  }

  private static void refusals() {
    Object seven = conInteger(BigInteger.valueOf(7));
    Object wide = conInteger(BigInteger.ONE.shiftLeft(200).add(BigInteger.valueOf(3)));
    // Zero divisors: small IS(0), wide all-zero, and pinned all-zero.
    expectRefusal("eqwidth-neg-zero-small", seven, conInteger(BigInteger.ZERO));
    expectRefusal("eqwidth-neg-zero-wide", wide,
        new Con.R1(INFO_IP, ByteArray.wrapWords(new long[] {0L, 0L}, 16)));
    expectRefusal("eqwidth-neg-zero-wide-neg", wide,
        new Con.R1(INFO_IN, ByteArray.wrapWords(new long[] {0L}, 8)));
    expectRefusal("eqwidth-neg-zero-pinned", wide, pinnedCon(BigInteger.ZERO, 1, 2));
    // Unevaluated operands never force and leave registers untouched.
    Object ut = new Thunk(new NeverRun().entry());
    expectRefusal("eqwidth-neg-thunk-num", ut, seven);
    expectRefusal("eqwidth-neg-thunk-den", seven, ut);
    // Null and wrong-tag operands.
    expectRefusal("eqwidth-neg-null", null, seven);
    expectRefusal("eqwidth-neg-null-den", seven, null);
    Info bad = Info.constructor("BAD", 9, new byte[] {Abi.REP_REF});
    expectRefusal("eqwidth-neg-badtag", new Con.W1(bad, 5L), seven);
    expectRefusal("eqwidth-neg-badtag-wide",
        new Con.R1(bad, ByteArray.wrapWords(new long[] {5L}, 8)), seven);
    // Ragged backing (12 bytes, not a whole limb count), unpinned and pinned.
    expectRefusal("eqwidth-neg-ragged",
        new Con.R1(INFO_IP, new ByteArray(12)), seven);
    expectRefusal("eqwidth-neg-ragged-pinned",
        new Con.R1(INFO_IP, new ByteArray(12, true)), seven);
    // Empty backing on a wide tag.
    expectRefusal("eqwidth-neg-empty",
        new Con.R1(INFO_IP, new ByteArray(0)), seven);
  }

  public static void main(String[] args) {
    boundaryRegressions();
    System.out.println("ok eqwidth-boundary-regressions");
    outcomeLegs();
    System.out.println("ok eqwidth-outcome-legs");
    canonicalLegs();
    System.out.println("ok eqwidth-canonical-legs");
    allocationChargeLegs();
    System.out.println("ok eqwidth-allocation-charges");
    pinnedLegs();
    System.out.println("ok eqwidth-pinned-legs");
    untrimmedBackingLegs();
    System.out.println("ok eqwidth-untrimmed-backings");
    randomizedDifferentials();
    System.out.println("ok eqwidth-randomized-differentials");
    refusals();
    System.out.println("ok eqwidth-refusals");
    System.out.println("ok eqwidth-all (" + checks + " checks)");
    System.out.println("PASS BigNatEqualWidthDivisionCheck");
  }
}
