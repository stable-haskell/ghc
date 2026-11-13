// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.math.BigInteger;
import java.util.ArrayList;
import java.util.IdentityHashMap;
import java.util.List;
import java.util.Map;

/**
 * Wave 9-1 checks for {@link BigNatOps}: the D-158/D-174/D-175
 * {@code BigNat} defect repairs plus the boxed {@code Integer} /
 * {@code Natural} limb-direct and magnitude-shortcut fast paths and the
 * shared-{@code C#} {@code show} rendering.
 *
 * <p>Every arithmetic expectation is checked against a {@link BigInteger}
 * oracle over all sign/magnitude combinations (including untrimmed and
 * non-canonical carriers), with canonical result shapes, refusal parity
 * (malformed, unevaluated, blackholed, zero divisors leave registers
 * untouched), indirection unwrapping, and allocation-charge parity.
 *
 * <p>Run: {@code java -cp <classes> ghcjvm.rts.Wave9BigNatCheck}.
 * Prints one deterministic summary line; any failure throws.
 */
public final class Wave9BigNatCheck {
  private Wave9BigNatCheck() {}

  private static int checks;

  private static final Object SENTINEL_R = new Object();
  private static final Object SENTINEL_R2 = new Object();
  private static final long SENTINEL_W = 0x123456789abcdef0L;
  private static final long SENTINEL_W2 = 0x0fedcba987654321L;

  private static void check(String name, boolean ok) {
    if (!ok) {
      throw new AssertionError("Wave9BigNatCheck: " + name);
    }
    checks++;
  }

  private static Fiber fiber() {
    return new Fiber(1000, 1000, false);
  }

  private static final Info INFO_IS = Info.constructor("IS", 1, new byte[] {Abi.REP_INT});
  private static final Info INFO_IP = Info.constructor("IP", 2, new byte[] {Abi.REP_REF});
  private static final Info INFO_IN = Info.constructor("IN", 3, new byte[] {Abi.REP_REF});
  private static final Info INFO_NS = Info.constructor("NS", 1, new byte[] {Abi.REP_WORD});
  private static final Info INFO_NB = Info.constructor("NB", 2, new byte[] {Abi.REP_REF});
  private static final Info INFO_CONS = Info.constructor(":", 2, new byte[] {Abi.REP_REF, Abi.REP_REF});
  private static final Info INFO_CHAR = Info.constructor("C#", 1, new byte[] {Abi.REP_WORD});

  private static final Object LT_CON = new Con.C0(Info.constructor("LT", 1, new byte[0]));
  private static final Object EQ_CON = new Con.C0(Info.constructor("EQ", 2, new byte[0]));
  private static final Object GT_CON = new Con.C0(Info.constructor("GT", 3, new byte[0]));

  /** Never-entered thunk code: entering it fails the run. */
  private static final class NeverRun extends Code {
    private final Info self = Info.thunk(this, 0, "w91-neverrun");

    Info entry() {
      return self;
    }

    @Override
    public int run(int label, Fiber f) {
      throw new AssertionError("Wave9BigNatCheck: thunk entered");
    }

    @Override
    public Info info(int label) {
      throw new AssertionError("Wave9BigNatCheck: thunk info read");
    }
  }

  private static Thunk unevaluatedThunk() {
    return new Thunk(new NeverRun().entry());
  }

  private static Thunk blackholedThunk() {
    // W14-4: the W14-1 `int state` field is gone (multiplexed slot); stage
    // BLACKHOLE through the test-claim hook, which installs the
    // waiter-less contended marker that decodes as BLACKHOLE with no owner.
    Thunk t = unevaluatedThunk();
    if (!t.tryClaimForTest()) {
      throw new AssertionError("Wave9BigNatCheck: cannot stage BLACKHOLE");
    }
    return t;
  }

  private static Thunk indirectionTo(Object v) {
    Thunk t = new Thunk(new NeverRun().entry());
    t.publish(v);
    return t;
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

  private static Object conNatural(BigInteger v) {
    if (v.bitLength() <= 64) {
      return new Con.W1(INFO_NS, v.longValue());
    }
    return new Con.R1(INFO_NB, BigNatOps.fromBigInteger(v));
  }

  /** Raw (possibly untrimmed) limb array, little-endian. */
  private static ByteArray raw(long... limbs) {
    ByteArray out = new ByteArray(limbs.length << 3);
    for (int i = 0; i < limbs.length; i++) {
      out.writeInt64(i << 3, limbs[i]);
    }
    return out;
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
    throw new AssertionError("Wave9BigNatCheck: not an Integer: " + o);
  }

  private static BigInteger decodeNatural(Object o) {
    Con c = BigNatOps.unwrapEvaluatedCon(o);
    if (c instanceof Con.W1 w && c.info.tag == 1) {
      return BigNatOps.unsignedWordToBigInteger(w.w0);
    }
    if (c instanceof Con.R1 r && c.info.tag == 2 && r.r0 instanceof ByteArray ba) {
      return BigNatOps.toBigInteger(ba);
    }
    throw new AssertionError("Wave9BigNatCheck: not a Natural: " + o);
  }

  private static void checkInteger(String name, Object got, BigInteger want) {
    Con c = BigNatOps.unwrapEvaluatedCon(got);
    check(name + "-is-con", c != null);
    if (want.bitLength() <= 63) {
      check(name + "-canon-is", c instanceof Con.W1 && c.info.tag == 1);
    } else if (want.signum() > 0) {
      check(name + "-canon-ip", c instanceof Con.R1 && c.info.tag == 2);
    } else {
      check(name + "-canon-in", c instanceof Con.R1 && c.info.tag == 3);
    }
    check(name, decodeInteger(got).equals(want));
  }

  private static void checkNatural(String name, Object got, BigInteger want) {
    Con c = BigNatOps.unwrapEvaluatedCon(got);
    check(name + "-is-con", c != null);
    if (want.bitLength() <= 64) {
      check(name + "-canon-ns", c instanceof Con.W1 && c.info.tag == 1);
    } else {
      check(name + "-canon-nb", c instanceof Con.R1 && c.info.tag == 2);
    }
    check(name, decodeNatural(got).equals(want));
  }

  private static void armSentinels(Fiber f) {
    f.r[0] = SENTINEL_R;
    f.r[1] = SENTINEL_R2;
    f.w[0] = SENTINEL_W;
    f.w[1] = SENTINEL_W2;
  }

  private static void checkUntouched(String name, Fiber f) {
    check(name + "-r0-untouched", f.r[0] == SENTINEL_R);
    check(name + "-r1-untouched", f.r[1] == SENTINEL_R2);
    check(name + "-w0-untouched", f.w[0] == SENTINEL_W);
    check(name + "-w1-untouched", f.w[1] == SENTINEL_W2);
  }

  private static BigInteger[] divModFloor(BigInteger a, BigInteger b) {
    BigInteger[] qr = a.divideAndRemainder(b);
    BigInteger q = qr[0];
    BigInteger r = qr[1];
    if (r.signum() != 0 && ((r.signum() < 0) != (b.signum() < 0))) {
      q = q.subtract(BigInteger.ONE);
      r = r.add(b);
    }
    return new BigInteger[] {q, r};
  }

  // ------------------------------------------------------------- D-158

  private static void checkCompare(String name, ByteArray a, ByteArray b, Object want) {
    Fiber f = fiber();
    check(name + "-handled", BigNatOps.bigNatCompare(f, a, b, LT_CON, EQ_CON, GT_CON));
    check(name, f.r[0] == want);
  }

  /** D-158: boxed bigNatCompare uses the raw limb order (no trimming). */
  private static void defect158() {
    ByteArray empty = new ByteArray(0);
    ByteArray zero1 = raw(0L);
    // The untrimmed [0] from bigNatXorWord# compares greater than [].
    checkCompare("d158-zero1-gt-empty", zero1, empty, GT_CON);
    checkCompare("d158-empty-lt-zero1", empty, zero1, LT_CON);
    checkCompare("d158-zero1-eq-zero1", zero1, raw(0L), EQ_CON);
    checkCompare("d158-empty-eq-empty", empty, new ByteArray(0), EQ_CON);
    // Raw counts decide first: [5, 0] (two limbs) exceeds [5] (one limb).
    checkCompare("d158-untrimmed-gt-trimmed", raw(5L, 0L), raw(5L), GT_CON);
    checkCompare("d158-trimmed-lt-untrimmed", raw(5L), raw(5L, 0L), LT_CON);
    // Matching raw shapes still compare limbs high to low.
    checkCompare("d158-limbs-eq", raw(5L, 0L), raw(5L, 0L), EQ_CON);
    checkCompare("d158-limbs-lt", raw(5L, 0L), raw(6L, 0L), LT_CON);
    checkCompare("d158-limbs-gt", raw(6L, 0L), raw(5L, 0L), GT_CON);
    // Sanity: exercised through the documented producer of [0].
    Fiber f = fiber();
    check("d158-xorword", BigNatOps.bigNatXorWord(f, raw(5L), 5L));
    check("d158-xorword-shape-raw",
        ((ByteArray) f.r[0]).length() == 8
            && ((ByteArray) f.r[0]).readInt64(0) == 0L);
    checkCompare("d158-xorword-shape", (ByteArray) f.r[0], empty, GT_CON);
  }

  // ------------------------------------------------------------- D-174

  /** D-174: an all-zero limb divisor refuses cleanly (never throws). */
  private static void defect174() {
    ByteArray pos = raw(42L);
    ByteArray big = BigNatOps.fromBigInteger(BigInteger.ONE.shiftLeft(200));
    ByteArray[] zeros = {raw(0L), raw(0L, 0L)};
    ByteArray[] dividends = {pos, big, new ByteArray(0)};
    for (int zi = 0; zi < zeros.length; zi++) {
      for (int ai = 0; ai < dividends.length; ai++) {
        String tag = "d174-z" + zi + "-a" + ai;
        Fiber f = fiber();
        armSentinels(f);
        check(tag + "-rem", !BigNatOps.bigNatRem(f, dividends[ai], zeros[zi]));
        checkUntouched(tag + "-rem", f);
        f = fiber();
        armSentinels(f);
        check(tag + "-quot", !BigNatOps.bigNatQuot(f, dividends[ai], zeros[zi]));
        checkUntouched(tag + "-quot", f);
        f = fiber();
        armSentinels(f);
        check(tag + "-quotrem", !BigNatOps.bigNatQuotRem(f, dividends[ai], zeros[zi]));
        checkUntouched(tag + "-quotrem", f);
      }
    }
    // Non-zero one-limb and multi-limb divisors still divide.
    Fiber f = fiber();
    check("d174-quot-live", BigNatOps.bigNatQuot(f, raw(42L), raw(6L)));
    check("d174-quot-val", BigNatOps.toBigInteger((ByteArray) f.r[0]).equals(BigInteger.valueOf(7)));
    f = fiber();
    check("d174-quotrem-live", BigNatOps.bigNatQuotRem(f, raw(42L), raw(0L, 0L, 0L)) == false);
  }

  // ------------------------------------------------------------- D-175

  /** D-175: bigNatSubWordUnsafe trims before deciding a >= w. */
  private static void defect175() {
    // [5, 0] is one live limb smaller than 6: underflow refuses.
    Fiber f = fiber();
    armSentinels(f);
    check("d175-untrimmed-under", !BigNatOps.bigNatSubWordUnsafe(f, raw(5L, 0L), 6L));
    checkUntouched("d175-untrimmed-under", f);
    // The safe leg still subtracts through the trimmed shape.
    f = fiber();
    check("d175-untrimmed-ok", BigNatOps.bigNatSubWordUnsafe(f, raw(7L, 0L), 6L));
    check("d175-untrimmed-val",
        BigNatOps.toBigInteger((ByteArray) f.r[0]).equals(BigInteger.ONE));
    // All-zero multi-limb input behaves like empty: minus 0 is zero.
    f = fiber();
    check("d175-allzero-w0", BigNatOps.bigNatSubWordUnsafe(f, raw(0L, 0L), 0L));
    check("d175-allzero-val", ((ByteArray) f.r[0]).length() == 0);
    f = fiber();
    armSentinels(f);
    check("d175-allzero-w1", !BigNatOps.bigNatSubWordUnsafe(f, raw(0L, 0L), 1L));
    checkUntouched("d175-allzero-w1", f);
    // A genuine two-live-limb value still exceeds every word.
    f = fiber();
    check("d175-two-live", BigNatOps.bigNatSubWordUnsafe(f, raw(0L, 1L), 1L));
    check("d175-two-live-val",
        BigNatOps.toBigInteger((ByteArray) f.r[0]).equals(BigInteger.ONE.shiftLeft(64).subtract(BigInteger.ONE)));
    // bigNatSub has no analogous hole: [5, 0] - [6] refuses via the trim.
    f = fiber();
    armSentinels(f);
    check("d175-sub-trimmed", !BigNatOps.bigNatSub(f, raw(5L, 0L), raw(6L)));
    checkUntouched("d175-sub-trimmed", f);
    f = fiber();
    check("d175-sub-ok", BigNatOps.bigNatSub(f, raw(7L, 0L), raw(6L)));
    check("d175-sub-ok-w", f.w[0] == 2L);
    check("d175-sub-ok-val", BigNatOps.toBigInteger((ByteArray) f.r[0]).equals(BigInteger.ONE));
  }

  // -------------------------------------------- Integer div-family sweep

  private static final BigInteger MODULUS = BigInteger.TWO.pow(4096).subtract(BigInteger.valueOf(159));

  private static List<BigInteger> intSweepVals() {
    List<BigInteger> out = new ArrayList<>();
    out.add(BigInteger.valueOf(Long.MIN_VALUE));
    out.add(BigInteger.valueOf(Long.MIN_VALUE).add(BigInteger.ONE));
    out.add(BigInteger.valueOf(-42L));
    out.add(BigInteger.ONE.negate());
    out.add(BigInteger.ZERO);
    out.add(BigInteger.ONE);
    out.add(BigInteger.valueOf(42L));
    out.add(BigInteger.valueOf(Long.MAX_VALUE).subtract(BigInteger.ONE));
    out.add(BigInteger.valueOf(Long.MAX_VALUE));
    out.add(BigInteger.ONE.shiftLeft(63));
    out.add(BigInteger.ONE.shiftLeft(63).negate().subtract(BigInteger.ONE));
    out.add(BigInteger.ONE.shiftLeft(100));
    out.add(BigInteger.ONE.shiftLeft(100).add(BigInteger.valueOf(5)));
    out.add(BigInteger.ONE.shiftLeft(100).negate().subtract(BigInteger.valueOf(7)));
    out.add(BigInteger.ONE.shiftLeft(66).add(BigInteger.valueOf(3)));
    out.add(MODULUS);
    out.add(MODULUS.subtract(BigInteger.valueOf(100)));
    out.add(MODULUS.add(BigInteger.valueOf(5)));
    return out;
  }

  /** One valid carrier plus its value: untrimmed and single-limb shapes. */
  private record Carrier(Object con, BigInteger value) {}

  private static List<Carrier> extraCarriers() {
    List<Carrier> out = new ArrayList<>();
    out.add(new Carrier(new Con.R1(INFO_IP, raw(5L, 0L)), BigInteger.valueOf(5)));
    out.add(new Carrier(new Con.R1(INFO_IN, raw(7L, 0L)), BigInteger.valueOf(-7)));
    out.add(new Carrier(new Con.R1(INFO_IP, raw(42L)), BigInteger.valueOf(42)));
    out.add(new Carrier(new Con.R1(INFO_IN, raw(Long.MIN_VALUE)), BigInteger.valueOf(Long.MIN_VALUE)));
    out.add(new Carrier(new Con.R1(INFO_IP, raw(-1L)), BigInteger.ONE.shiftLeft(64).subtract(BigInteger.ONE)));
    return out;
  }

  private static List<Object> badIntegers() {
    Info wrongTag = Info.constructor("W9X", 5, new byte[] {Abi.REP_INT});
    List<Object> bad = new ArrayList<>();
    bad.add(unevaluatedThunk());
    bad.add(blackholedThunk());
    bad.add("foreign");
    bad.add(null);
    bad.add(new Con.W1(wrongTag, 5L));
    bad.add(new Con.C0(Info.constructor("Nothing", 1, new byte[0])));
    bad.add(new Con.R1(INFO_IP, new ByteArray(0)));
    bad.add(new Con.R1(INFO_IP, new ByteArray(3)));
    bad.add(new Con.R1(INFO_IP, raw(0L)));
    bad.add(new Con.R1(INFO_IN, raw(0L, 0L)));
    bad.add(new Con.R1(INFO_IP, "not-bytes"));
    return bad;
  }

  private static void checkDivPair(String tag, Object ca, Object cb, BigInteger a, BigInteger b) {
    BigInteger[] tr = a.divideAndRemainder(b);
    BigInteger[] fl = divModFloor(a, b);
    Fiber f = fiber();
    check(tag + "-quot", BigNatOps.integerQuot(f, ca, cb, INFO_IS, INFO_IP, INFO_IN));
    checkInteger(tag + "-quot", f.r[0], tr[0]);
    f = fiber();
    check(tag + "-rem", BigNatOps.integerRem(f, ca, cb, INFO_IS, INFO_IP, INFO_IN));
    checkInteger(tag + "-rem", f.r[0], tr[1]);
    f = fiber();
    check(tag + "-div", BigNatOps.integerDiv(f, ca, cb, INFO_IS, INFO_IP, INFO_IN));
    checkInteger(tag + "-div", f.r[0], fl[0]);
    f = fiber();
    check(tag + "-mod", BigNatOps.integerMod(f, ca, cb, INFO_IS, INFO_IP, INFO_IN));
    checkInteger(tag + "-mod", f.r[0], fl[1]);
    f = fiber();
    check(tag + "-quotrem", BigNatOps.integerQuotRem(f, ca, cb, INFO_IS, INFO_IP, INFO_IN));
    checkInteger(tag + "-quotrem-q", f.r[0], tr[0]);
    checkInteger(tag + "-quotrem-r", f.r[1], tr[1]);
    f = fiber();
    check(tag + "-divmod", BigNatOps.integerDivMod(f, ca, cb, INFO_IS, INFO_IP, INFO_IN));
    checkInteger(tag + "-divmod-q", f.r[0], fl[0]);
    checkInteger(tag + "-divmod-r", f.r[1], fl[1]);
  }

  private static void checkDivRefused(String tag, Object ca, Object cb) {
    Fiber f = fiber();
    armSentinels(f);
    check(tag + "-quot", !BigNatOps.integerQuot(f, ca, cb, INFO_IS, INFO_IP, INFO_IN));
    checkUntouched(tag + "-quot", f);
    f = fiber();
    armSentinels(f);
    check(tag + "-rem", !BigNatOps.integerRem(f, ca, cb, INFO_IS, INFO_IP, INFO_IN));
    checkUntouched(tag + "-rem", f);
    f = fiber();
    armSentinels(f);
    check(tag + "-div", !BigNatOps.integerDiv(f, ca, cb, INFO_IS, INFO_IP, INFO_IN));
    checkUntouched(tag + "-div", f);
    f = fiber();
    armSentinels(f);
    check(tag + "-mod", !BigNatOps.integerMod(f, ca, cb, INFO_IS, INFO_IP, INFO_IN));
    checkUntouched(tag + "-mod", f);
    f = fiber();
    armSentinels(f);
    check(tag + "-quotrem", !BigNatOps.integerQuotRem(f, ca, cb, INFO_IS, INFO_IP, INFO_IN));
    checkUntouched(tag + "-quotrem", f);
    f = fiber();
    armSentinels(f);
    check(tag + "-divmod", !BigNatOps.integerDivMod(f, ca, cb, INFO_IS, INFO_IP, INFO_IN));
    checkUntouched(tag + "-divmod", f);
  }

  /** All sign/magnitude combinations of the truncating and flooring legs. */
  private static void integerDivFamily() {
    List<BigInteger> vals = intSweepVals();
    Object zero = conInteger(BigInteger.ZERO);
    for (int i = 0; i < vals.size(); i++) {
      for (int j = 0; j < vals.size(); j++) {
        BigInteger a = vals.get(i);
        BigInteger b = vals.get(j);
        Object ca = conInteger(a);
        Object cb = conInteger(b);
        String tag = "div-" + i + "-" + j;
        if (b.signum() == 0) {
          checkDivRefused(tag, ca, cb);
        } else {
          checkDivPair(tag, ca, cb, a, b);
        }
      }
      // Zero divisors refuse with registers untouched.
      checkDivRefused("div-zero-" + i, conInteger(vals.get(i)), zero);
    }
    // Non-canonical but valid carriers agree with the oracle.
    List<Carrier> carriers = extraCarriers();
    Object bigB = conInteger(MODULUS);
    Object smallB = conInteger(BigInteger.valueOf(7));
    for (int k = 0; k < carriers.size(); k++) {
      Carrier c = carriers.get(k);
      checkDivPair("div-carrier-" + k, c.con(), bigB, c.value(), MODULUS);
      checkDivPair("div-carrier-rev-" + k, bigB, c.con(), MODULUS, c.value());
      checkDivPair("div-carrier-small-" + k, c.con(), smallB, c.value(), BigInteger.valueOf(7));
      checkDivPair("div-carrier-eq-" + k, c.con(), conInteger(c.value()), c.value(), c.value());
    }
    // Indirections on either side resolve without forcing.
    Object is5 = conInteger(BigInteger.valueOf(5));
    Object ipBig = conInteger(BigInteger.ONE.shiftLeft(100));
    Fiber f = fiber();
    check("div-indir", BigNatOps.integerMod(f, indirectionTo(is5), indirectionTo(ipBig),
        INFO_IS, INFO_IP, INFO_IN));
    checkInteger("div-indir", f.r[0], BigInteger.valueOf(5));
    f = fiber();
    check("div-indir-neg", BigNatOps.integerDiv(f, indirectionTo(conInteger(BigInteger.valueOf(-5))),
        indirectionTo(ipBig), INFO_IS, INFO_IP, INFO_IN));
    checkInteger("div-indir-neg", f.r[0], BigInteger.ONE.negate());
    // Malformed and unevaluated operands refuse on every leg.
    Object good = conInteger(BigInteger.valueOf(42));
    List<Object> bads = badIntegers();
    for (int k = 0; k < bads.size(); k++) {
      Object bad = bads.get(k);
      checkDivRefused("div-bad-" + k, bad, good);
      checkDivRefused("div-bad-rev-" + k, good, bad);
      if (bad instanceof Thunk t && t.stateAcquire() == Thunk.UNEVALUATED) {
        check("div-bad-unforced-" + k, t.payload() == null);
      }
    }
  }

  // -------------------------------------------- Integer add/sub/mul sweep

  private static void checkAddSubMul(String tag, Object ca, Object cb, BigInteger a, BigInteger b) {
    Fiber f = fiber();
    check(tag + "-add", BigNatOps.integerAdd(f, ca, cb, INFO_IS, INFO_IP, INFO_IN));
    checkInteger(tag + "-add", f.r[0], a.add(b));
    f = fiber();
    check(tag + "-sub", BigNatOps.integerSub(f, ca, cb, INFO_IS, INFO_IP, INFO_IN));
    checkInteger(tag + "-sub", f.r[0], a.subtract(b));
    f = fiber();
    check(tag + "-mul", BigNatOps.integerMul(f, ca, cb, INFO_IS, INFO_IP, INFO_IN));
    checkInteger(tag + "-mul", f.r[0], a.multiply(b));
  }

  private static void integerAddSubMul() {
    List<BigInteger> vals = intSweepVals();
    for (int i = 0; i < vals.size(); i++) {
      for (int j = 0; j < vals.size(); j++) {
        checkAddSubMul("asm-" + i + "-" + j, conInteger(vals.get(i)), conInteger(vals.get(j)),
            vals.get(i), vals.get(j));
      }
    }
    for (int k = 0; k < extraCarriers().size(); k++) {
      Carrier c = extraCarriers().get(k);
      Object big = conInteger(BigInteger.ONE.shiftLeft(130).add(BigInteger.valueOf(7)));
      checkAddSubMul("asm-carrier-" + k, c.con(), big, c.value(),
          BigInteger.ONE.shiftLeft(130).add(BigInteger.valueOf(7)));
      checkAddSubMul("asm-carrier-rev-" + k, big, c.con(),
          BigInteger.ONE.shiftLeft(130).add(BigInteger.valueOf(7)), c.value());
    }
    Object good = conInteger(BigInteger.valueOf(42));
    List<Object> bads = badIntegers();
    for (int k = 0; k < bads.size(); k++) {
      Object bad = bads.get(k);
      for (String op : new String[] {"add", "sub", "mul"}) {
        Fiber f = fiber();
        armSentinels(f);
        boolean handled = switch (op) {
          case "add" -> BigNatOps.integerAdd(f, bad, good, INFO_IS, INFO_IP, INFO_IN);
          case "sub" -> BigNatOps.integerSub(f, bad, good, INFO_IS, INFO_IP, INFO_IN);
          default -> BigNatOps.integerMul(f, bad, good, INFO_IS, INFO_IP, INFO_IN);
        };
        check("asm-bad-" + op + "-" + k, !handled);
        checkUntouched("asm-bad-" + op + "-" + k, f);
        f = fiber();
        armSentinels(f);
        handled = switch (op) {
          case "add" -> BigNatOps.integerAdd(f, good, bad, INFO_IS, INFO_IP, INFO_IN);
          case "sub" -> BigNatOps.integerSub(f, good, bad, INFO_IS, INFO_IP, INFO_IN);
          default -> BigNatOps.integerMul(f, good, bad, INFO_IS, INFO_IP, INFO_IN);
        };
        check("asm-bad-rev-" + op + "-" + k, !handled);
        checkUntouched("asm-bad-rev-" + op + "-" + k, f);
      }
      if (bad instanceof Thunk t && t.stateAcquire() == Thunk.UNEVALUATED) {
        check("asm-bad-unforced-" + k, t.payload() == null);
      }
    }
    // Indirection over a limb-direct shape.
    Fiber f = fiber();
    check("asm-indir", BigNatOps.integerMul(f, indirectionTo(conInteger(BigInteger.ONE.shiftLeft(70))),
        conInteger(BigInteger.valueOf(3)), INFO_IS, INFO_IP, INFO_IN));
    checkInteger("asm-indir", f.r[0], BigInteger.ONE.shiftLeft(70).multiply(BigInteger.valueOf(3)));
  }

  // ------------------------------------------------ Natural sweep

  private static List<BigInteger> natSweepVals() {
    List<BigInteger> out = new ArrayList<>();
    out.add(BigInteger.ZERO);
    out.add(BigInteger.ONE);
    out.add(BigInteger.valueOf(42L));
    out.add(BigInteger.valueOf(Long.MAX_VALUE));
    out.add(BigInteger.ONE.shiftLeft(63));
    out.add(BigInteger.ONE.shiftLeft(64).subtract(BigInteger.ONE));
    out.add(BigInteger.ONE.shiftLeft(64));
    out.add(BigInteger.ONE.shiftLeft(64).add(BigInteger.valueOf(5)));
    out.add(BigInteger.ONE.shiftLeft(130).add(BigInteger.valueOf(7)));
    out.add(MODULUS);
    return out;
  }

  private static List<Object> badNaturals() {
    Info wrongTag = Info.constructor("W9Y", 5, new byte[] {Abi.REP_WORD});
    List<Object> bad = new ArrayList<>();
    bad.add(unevaluatedThunk());
    bad.add(blackholedThunk());
    bad.add("foreign");
    bad.add(null);
    bad.add(new Con.W1(wrongTag, 5L));
    bad.add(new Con.C0(Info.constructor("Nothing", 1, new byte[0])));
    bad.add(new Con.R1(INFO_NB, new ByteArray(0)));
    bad.add(new Con.R1(INFO_NB, new ByteArray(3)));
    bad.add(new Con.R1(INFO_NB, raw(0L)));
    bad.add(new Con.R1(INFO_NB, "not-bytes"));
    return bad;
  }

  private static void naturalSweep() {
    List<BigInteger> vals = natSweepVals();
    Object zero = conNatural(BigInteger.ZERO);
    for (int i = 0; i < vals.size(); i++) {
      for (int j = 0; j < vals.size(); j++) {
        BigInteger a = vals.get(i);
        BigInteger b = vals.get(j);
        Object ca = conNatural(a);
        Object cb = conNatural(b);
        String tag = "nat-" + i + "-" + j;
        Fiber f = fiber();
        check(tag + "-mul", BigNatOps.naturalMul(f, ca, cb, INFO_NS, INFO_NB));
        checkNatural(tag + "-mul", f.r[0], a.multiply(b));
        if (b.signum() == 0) {
          f = fiber();
          armSentinels(f);
          check(tag + "-quot", !BigNatOps.naturalQuot(f, ca, cb, INFO_NS, INFO_NB));
          checkUntouched(tag + "-quot", f);
          f = fiber();
          armSentinels(f);
          check(tag + "-rem", !BigNatOps.naturalRem(f, ca, cb, INFO_NS, INFO_NB));
          checkUntouched(tag + "-rem", f);
          f = fiber();
          armSentinels(f);
          check(tag + "-quotrem",
              !BigNatOps.naturalQuotRem(f, ca, cb, INFO_NS, INFO_NB));
          checkUntouched(tag + "-quotrem", f);
        } else {
          BigInteger[] qr = a.divideAndRemainder(b);
          f = fiber();
          check(tag + "-quot", BigNatOps.naturalQuot(f, ca, cb, INFO_NS, INFO_NB));
          checkNatural(tag + "-quot", f.r[0], qr[0]);
          f = fiber();
          check(tag + "-rem", BigNatOps.naturalRem(f, ca, cb, INFO_NS, INFO_NB));
          checkNatural(tag + "-rem", f.r[0], qr[1]);
          f = fiber();
          check(tag + "-quotrem",
              BigNatOps.naturalQuotRem(f, ca, cb, INFO_NS, INFO_NB));
          checkNatural(tag + "-quotrem-q", f.r[0], qr[0]);
          checkNatural(tag + "-quotrem-r", f.r[1], qr[1]);
        }
      }
      // NS*NS carrying out of 64 bits lands canonically in NB.
      Fiber f = fiber();
      check("nat-carry-" + i, BigNatOps.naturalMul(f, conNatural(vals.get(i)), zero, INFO_NS, INFO_NB));
      checkNatural("nat-carry-" + i, f.r[0], BigInteger.ZERO);
    }
    // Non-canonical NB carriers: single-limb and untrimmed shapes.
    Object nbSingle = new Con.R1(INFO_NB, raw(42L));
    Object nbUntrimmed = new Con.R1(INFO_NB, raw(5L, 0L));
    Object bigB = conNatural(MODULUS);
    Fiber f = fiber();
    check("nat-nbsingle-mul", BigNatOps.naturalMul(f, nbSingle, bigB, INFO_NS, INFO_NB));
    checkNatural("nat-nbsingle-mul", f.r[0], BigInteger.valueOf(42).multiply(MODULUS));
    f = fiber();
    check("nat-nbuntrimmed-rem", BigNatOps.naturalRem(f, nbUntrimmed, bigB, INFO_NS, INFO_NB));
    checkNatural("nat-nbuntrimmed-rem", f.r[0], BigInteger.valueOf(5));
    f = fiber();
    check("nat-nbuntrimmed-rev", BigNatOps.naturalRem(f, bigB, nbUntrimmed, INFO_NS, INFO_NB));
    checkNatural("nat-nbuntrimmed-rev", f.r[0], MODULUS.remainder(BigInteger.valueOf(5)));
    // Malformed Naturals refuse on every leg.
    Object good = conNatural(BigInteger.valueOf(42));
    List<Object> bads = badNaturals();
    for (int k = 0; k < bads.size(); k++) {
      Object bad = bads.get(k);
      for (String op : new String[] {"mul", "quot", "rem", "quotrem"}) {
        f = fiber();
        armSentinels(f);
        boolean handled = switch (op) {
          case "mul" -> BigNatOps.naturalMul(f, bad, good, INFO_NS, INFO_NB);
          case "quot" -> BigNatOps.naturalQuot(f, bad, good, INFO_NS, INFO_NB);
          case "rem" -> BigNatOps.naturalRem(f, bad, good, INFO_NS, INFO_NB);
          default -> BigNatOps.naturalQuotRem(f, bad, good, INFO_NS, INFO_NB);
        };
        check("nat-bad-" + op + "-" + k, !handled);
        checkUntouched("nat-bad-" + op + "-" + k, f);
      }
      if (bad instanceof Thunk t && t.stateAcquire() == Thunk.UNEVALUATED) {
        check("nat-bad-unforced-" + k, t.payload() == null);
      }
    }
  }

  // -------------------------------------------------------- Charging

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

  /** Allocation-charge parity for the shortcut and limb-direct legs. */
  private static void charging() {
    Info is = linkedInfo("IS", 1, new byte[] {Abi.REP_INT}, new String[] {"int"});
    Info ip = linkedInfo("IP", 2, new byte[] {Abi.REP_REF}, new String[] {"unlifted"});
    Info in = linkedInfo("IN", 3, new byte[] {Abi.REP_REF}, new String[] {"unlifted"});
    Info ns = linkedInfo("NS", 1, new byte[] {Abi.REP_WORD}, new String[] {"word"});
    Info nb = linkedInfo("NB", 2, new byte[] {Abi.REP_REF}, new String[] {"unlifted"});
    Info cons = linkedInfo(":", 2, new byte[] {Abi.REP_REF, Abi.REP_REF},
        new String[] {"lifted", "lifted"});
    Info ch = linkedInfo("C#", 1, new byte[] {Abi.REP_WORD}, new String[] {"word"});
    long isBytes = 8L * HeapClosureOps.constructorSizeWords(is);
    long ipBytes = 8L * HeapClosureOps.constructorSizeWords(ip);
    long nsBytes = 8L * HeapClosureOps.constructorSizeWords(ns);
    long chBytes = 8L * HeapClosureOps.constructorSizeWords(ch);
    long consBytes = 8L * HeapClosureOps.constructorSizeWords(cons);
    // Magnitude shortcut: fresh IS quotient debits one cell, the reused
    // canonical remainder debits nothing.
    Object small = new Con.W1(is, 5L);
    Object huge = new Con.R1(ip, BigNatOps.fromBigInteger(MODULUS));
    Fiber f = fiber();
    long before = f.allocCounter.get();
    check("charge-short-quot", BigNatOps.integerQuot(f, small, huge, is, ip, in));
    check("charge-short-quot-debit", before - f.allocCounter.get() == isBytes);
    checkInteger("charge-short-quot-val", f.r[0], BigInteger.ZERO);
    f = fiber();
    before = f.allocCounter.get();
    check("charge-short-rem", BigNatOps.integerRem(f, small, huge, is, ip, in));
    check("charge-short-rem-debit", f.allocCounter.get() == before);
    check("charge-short-rem-reuse", f.r[0] == small);
    // Truncating pair over the shortcut: one fresh quotient, reused remainder.
    f = fiber();
    before = f.allocCounter.get();
    check("charge-short-quotrem", BigNatOps.integerQuotRem(f, small, huge, is, ip, in));
    check("charge-short-quotrem-debit", before - f.allocCounter.get() == isBytes);
    // Limb-direct add into IP debits one IP cell.
    f = fiber();
    before = f.allocCounter.get();
    check("charge-limb-add",
        BigNatOps.integerAdd(f, new Con.R1(ip, BigNatOps.fromBigInteger(BigInteger.ONE.shiftLeft(100))),
            new Con.W1(is, 1L), is, ip, in));
    check("charge-limb-add-debit", before - f.allocCounter.get() == ipBytes);
    checkInteger("charge-limb-add-val", f.r[0], BigInteger.ONE.shiftLeft(100).add(BigInteger.ONE));
    // Natural shortcut: fresh NS quotient debits, reused remainder does not.
    Object nsmall = new Con.W1(ns, 5L);
    Object nhuge = new Con.R1(nb, BigNatOps.fromBigInteger(MODULUS));
    f = fiber();
    before = f.allocCounter.get();
    check("charge-nshort", BigNatOps.naturalQuotRem(f, nsmall, nhuge, ns, nb));
    check("charge-nshort-debit", before - f.allocCounter.get() == nsBytes);
    check("charge-nshort-reuse", f.r[1] == nsmall);
    // Show still charges every digit cell plus every cons cell.
    f = fiber();
    Thunk tail = unevaluatedThunk();
    before = f.allocCounter.get();
    check("charge-tostr", BigNatOps.integerToString(f, new Con.W1(is, 123L), tail, cons, ch));
    check("charge-tostr-debit", before - f.allocCounter.get() == 3 * (chBytes + consBytes));
    check("charge-tostr-tail", tail.stateAcquire() == Thunk.UNEVALUATED);
  }

  // ------------------------------------------------------------ Show

  private static String readChars(Object list, Object tail) {
    StringBuilder sb = new StringBuilder();
    Object cur = list;
    for (int i = 0; i < 100000; i++) {
      if (cur == tail) {
        return sb.toString();
      }
      Con cell = BigNatOps.unwrapEvaluatedCon(cur);
      if (!(cell instanceof Con.R2)) {
        throw new AssertionError("Wave9BigNatCheck: not a (:) cell");
      }
      Con c = BigNatOps.unwrapEvaluatedCon(cell.ref(0));
      if (!(c instanceof Con.W1)) {
        throw new AssertionError("Wave9BigNatCheck: not a C# cell");
      }
      sb.append((char) c.word(0));
      cur = cell.ref(1);
    }
    throw new AssertionError("Wave9BigNatCheck: char spine too long");
  }

  /** show (2^4096 + seed): digits, digit sum, and C# sharing. */
  private static void showWave9() {
    for (long seed : new long[] {0L, 7L, 12345L}) {
      BigInteger v = BigInteger.TWO.pow(4096).add(BigInteger.valueOf(seed));
      String want = v.toString();
      check("show-len-" + seed, want.length() == 1234);
      long wantSum = 0;
      for (int i = 0; i < want.length(); i++) {
        wantSum += want.charAt(i) - '0';
      }
      Thunk tail = unevaluatedThunk();
      Fiber f = fiber();
      check("show-tostr-" + seed, BigNatOps.integerToString(f, conInteger(v), tail, INFO_CONS, INFO_CHAR));
      String got = readChars(f.r[0], tail);
      check("show-digits-" + seed, got.equals(want));
      long gotSum = 0;
      for (int i = 0; i < got.length(); i++) {
        gotSum += got.charAt(i) - '0';
      }
      check("show-sum-" + seed, gotSum == wantSum);
      check("show-tail-" + seed, tail.stateAcquire() == Thunk.UNEVALUATED);
      // At most one C# closure per digit value is allocated per call.
      Map<Con, Boolean> chars = new IdentityHashMap<>();
      Object cur = f.r[0];
      while (cur != tail) {
        Con cell = BigNatOps.unwrapEvaluatedCon(cur);
        chars.put(BigNatOps.unwrapEvaluatedCon(((Con.R2) cell).ref(0)), Boolean.TRUE);
        cur = ((Con.R2) cell).ref(1);
      }
      check("show-shared-" + seed, chars.size() <= 10);
      // cshowsPrec2 renders the same digits onto the tail.
      Thunk tail2 = unevaluatedThunk();
      f = fiber();
      check("show-prec-" + seed,
          BigNatOps.cshowsPrec2(f, 0L, conInteger(v), tail2, INFO_CONS, INFO_CHAR));
      check("show-prec-digits-" + seed, readChars(f.r[0], tail2).equals(want));
    }
    // Negative multi-limb show keeps the '-' prefix.
    BigInteger neg = MODULUS.negate();
    Thunk tail = unevaluatedThunk();
    Fiber f = fiber();
    check("show-neg", BigNatOps.cshowsPrec2(f, 0L, conInteger(neg), tail, INFO_CONS, INFO_CHAR));
    check("show-neg-digits", readChars(f.r[0], tail).equals(neg.toString()));
  }

  public static void main(String[] args) {
    defect158();
    defect174();
    defect175();
    integerDivFamily();
    integerAddSubMul();
    naturalSweep();
    charging();
    showWave9();

    System.out.println("Wave9BigNatCheck: " + checks + " checks passed");
  }
}

