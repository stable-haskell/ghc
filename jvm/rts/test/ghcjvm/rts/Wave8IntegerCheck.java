// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.math.BigInteger;
import java.util.List;

/**
 * Focused checks for the W8-2 unboxed small-{@code Integer}/{@code Natural}
 * fast paths in {@link BigNatOps}: every fast-pathed worker over
 * {@code IS}/{@code NS} values against a {@link BigInteger} oracle, evaluated
 * {@link Thunk} indirection unwrapping (+), unevaluated-thunk / malformed /
 * non-{@code ByteArray} refusal (-) without forcing, canonical
 * {@code negate}/{@code abs} of {@code IS(Long.MIN_VALUE)} into {@code IP},
 * and {@code chargeCon} allocation parity.
 *
 * <p>Run: {@code java -cp <classes> ghcjvm.rts.Wave8IntegerCheck}.
 * Prints one deterministic summary line; any failure throws.
 */
public final class Wave8IntegerCheck {
  private Wave8IntegerCheck() {}

  private static int checks;

  private static final Object SENTINEL_R = new Object();
  private static final Object SENTINEL_R2 = new Object();
  private static final long SENTINEL_W = 0x123456789abcdef0L;
  private static final long SENTINEL_W2 = 0x0fedcba987654321L;

  private static void check(String name, boolean ok) {
    if (!ok) {
      throw new AssertionError("Wave8IntegerCheck: " + name);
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

  private static final Object FALSE_CON = new Con.C0(Info.constructor("False", 1, new byte[0]));
  private static final Object TRUE_CON = new Con.C0(Info.constructor("True", 2, new byte[0]));
  private static final Object LT_CON = new Con.C0(Info.constructor("LT", 1, new byte[0]));
  private static final Object EQ_CON = new Con.C0(Info.constructor("EQ", 2, new byte[0]));
  private static final Object GT_CON = new Con.C0(Info.constructor("GT", 3, new byte[0]));

  /** Never-entered thunk code: entering it fails the run. */
  private static final class NeverRun extends Code {
    private final Info self = Info.thunk(this, 0, "w82-neverrun");

    Info entry() {
      return self;
    }

    @Override
    public int run(int label, Fiber f) {
      throw new AssertionError("Wave8IntegerCheck: thunk entered");
    }

    @Override
    public Info info(int label) {
      throw new AssertionError("Wave8IntegerCheck: thunk info read");
    }
  }

  private static Thunk unevaluatedThunk() {
    return new Thunk(new NeverRun().entry());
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
    throw new AssertionError("Wave8IntegerCheck: not an Integer: " + o);
  }

  private static BigInteger decodeNatural(Object o) {
    Con c = BigNatOps.unwrapEvaluatedCon(o);
    if (c instanceof Con.W1 w && c.info.tag == 1) {
      return BigNatOps.unsignedWordToBigInteger(w.w0);
    }
    if (c instanceof Con.R1 r && c.info.tag == 2 && r.r0 instanceof ByteArray ba) {
      return BigNatOps.toBigInteger(ba);
    }
    throw new AssertionError("Wave8IntegerCheck: not a Natural: " + o);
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

  private static List<BigInteger> isVals() {
    return List.of(
        BigInteger.valueOf(Long.MIN_VALUE),
        BigInteger.valueOf(Long.MIN_VALUE).add(BigInteger.ONE),
        BigInteger.valueOf(-42L),
        BigInteger.ONE.negate(),
        BigInteger.ZERO,
        BigInteger.ONE,
        BigInteger.valueOf(42L),
        BigInteger.valueOf(Long.MAX_VALUE).subtract(BigInteger.ONE),
        BigInteger.valueOf(Long.MAX_VALUE));
  }

  private static List<BigInteger> bigVals() {
    BigInteger p63 = BigInteger.ONE.shiftLeft(63);
    return List.of(
        p63,
        p63.negate().subtract(BigInteger.ONE),
        BigInteger.ONE.shiftLeft(100),
        BigInteger.ONE.shiftLeft(100).negate().subtract(BigInteger.valueOf(7)));
  }

  private static List<BigInteger> nsVals() {
    return List.of(
        BigInteger.ZERO,
        BigInteger.ONE,
        BigInteger.valueOf(42L),
        BigInteger.valueOf(Long.MAX_VALUE),
        BigInteger.ONE.shiftLeft(63),
        BigInteger.ONE.shiftLeft(64).subtract(BigInteger.ONE));
  }

  private static List<BigInteger> nbVals() {
    return List.of(
        BigInteger.ONE.shiftLeft(64),
        BigInteger.ONE.shiftLeft(64).add(BigInteger.valueOf(5)),
        BigInteger.ONE.shiftLeft(130).add(BigInteger.valueOf(7)));
  }

  // ------------------------------------------------- Integer pair workers

  private static void integerPairs() {
    List<BigInteger> vals = isVals();
    for (int i = 0; i < vals.size(); i++) {
      for (int j = 0; j < vals.size(); j++) {
        BigInteger a = vals.get(i);
        BigInteger b = vals.get(j);
        Object ca = conInteger(a);
        Object cb = conInteger(b);
        Fiber f = fiber();
        check("iadd-handled", BigNatOps.integerAdd(f, ca, cb, INFO_IS, INFO_IP, INFO_IN));
        checkInteger("iadd", f.r[0], a.add(b));
        f = fiber();
        check("isub-handled", BigNatOps.integerSub(f, ca, cb, INFO_IS, INFO_IP, INFO_IN));
        checkInteger("isub", f.r[0], a.subtract(b));
        f = fiber();
        check("imul-handled", BigNatOps.integerMul(f, ca, cb, INFO_IS, INFO_IP, INFO_IN));
        checkInteger("imul", f.r[0], a.multiply(b));
        f = fiber();
        check("iand-handled", BigNatOps.integerAnd(f, ca, cb, INFO_IS, INFO_IP, INFO_IN));
        checkInteger("iand", f.r[0], a.and(b));
        f = fiber();
        check("ior-handled", BigNatOps.integerOr(f, ca, cb, INFO_IS, INFO_IP, INFO_IN));
        checkInteger("ior", f.r[0], a.or(b));
        f = fiber();
        check("ixor-handled", BigNatOps.integerXor(f, ca, cb, INFO_IS, INFO_IP, INFO_IN));
        checkInteger("ixor", f.r[0], a.xor(b));
        // Truncating and flooring division legs, with zero-divisor refusal.
        if (b.signum() == 0) {
          f = fiber();
          armSentinels(f);
          check("iquot-zero", !BigNatOps.integerQuot(f, ca, cb, INFO_IS, INFO_IP, INFO_IN));
          checkUntouched("iquot-zero", f);
          f = fiber();
          armSentinels(f);
          check("irem-zero", !BigNatOps.integerRem(f, ca, cb, INFO_IS, INFO_IP, INFO_IN));
          checkUntouched("irem-zero", f);
          f = fiber();
          armSentinels(f);
          check("idiv-zero", !BigNatOps.integerDiv(f, ca, cb, INFO_IS, INFO_IP, INFO_IN));
          checkUntouched("idiv-zero", f);
          f = fiber();
          armSentinels(f);
          check("imod-zero", !BigNatOps.integerMod(f, ca, cb, INFO_IS, INFO_IP, INFO_IN));
          checkUntouched("imod-zero", f);
          f = fiber();
          armSentinels(f);
          check("iquotrem-zero",
              !BigNatOps.integerQuotRem(f, ca, cb, INFO_IS, INFO_IP, INFO_IN));
          checkUntouched("iquotrem-zero", f);
          f = fiber();
          armSentinels(f);
          check("idivmod-zero",
              !BigNatOps.integerDivMod(f, ca, cb, INFO_IS, INFO_IP, INFO_IN));
          checkUntouched("idivmod-zero", f);
        } else {
          BigInteger[] tr = a.divideAndRemainder(b);
          BigInteger[] fl = divModFloor(a, b);
          f = fiber();
          check("iquot-handled", BigNatOps.integerQuot(f, ca, cb, INFO_IS, INFO_IP, INFO_IN));
          checkInteger("iquot", f.r[0], tr[0]);
          f = fiber();
          check("irem-handled", BigNatOps.integerRem(f, ca, cb, INFO_IS, INFO_IP, INFO_IN));
          checkInteger("irem", f.r[0], tr[1]);
          f = fiber();
          check("idiv-handled", BigNatOps.integerDiv(f, ca, cb, INFO_IS, INFO_IP, INFO_IN));
          checkInteger("idiv", f.r[0], fl[0]);
          f = fiber();
          check("imod-handled", BigNatOps.integerMod(f, ca, cb, INFO_IS, INFO_IP, INFO_IN));
          checkInteger("imod", f.r[0], fl[1]);
          f = fiber();
          check("iquotrem-handled",
              BigNatOps.integerQuotRem(f, ca, cb, INFO_IS, INFO_IP, INFO_IN));
          checkInteger("iquotrem-q", f.r[0], tr[0]);
          checkInteger("iquotrem-r", f.r[1], tr[1]);
          f = fiber();
          check("idivmod-handled",
              BigNatOps.integerDivMod(f, ca, cb, INFO_IS, INFO_IP, INFO_IN));
          checkInteger("idivmod-q", f.r[0], fl[0]);
          checkInteger("idivmod-r", f.r[1], fl[1]);
        }
        // Unboxed and boxed comparisons plus Ordering.
        int c = a.compareTo(b);
        f = fiber();
        check("ieq-handled", BigNatOps.integerEq(f, ca, cb));
        check("ieq", (f.w[0] == 1L) == (c == 0));
        f = fiber();
        check("ine-handled", BigNatOps.integerNe(f, ca, cb));
        check("ine", (f.w[0] == 1L) == (c != 0));
        f = fiber();
        check("ilt-handled", BigNatOps.integerLt(f, ca, cb));
        check("ilt", (f.w[0] == 1L) == (c < 0));
        f = fiber();
        check("ile-handled", BigNatOps.integerLe(f, ca, cb));
        check("ile", (f.w[0] == 1L) == (c <= 0));
        f = fiber();
        check("igt-handled", BigNatOps.integerGt(f, ca, cb));
        check("igt", (f.w[0] == 1L) == (c > 0));
        f = fiber();
        check("ige-handled", BigNatOps.integerGe(f, ca, cb));
        check("ige", (f.w[0] == 1L) == (c >= 0));
        f = fiber();
        check("ieqb-handled", BigNatOps.integerEqBoxed(f, ca, cb, FALSE_CON, TRUE_CON));
        check("ieqb", f.r[0] == ((c == 0) ? TRUE_CON : FALSE_CON));
        f = fiber();
        check("ineb-handled", BigNatOps.integerNeBoxed(f, ca, cb, FALSE_CON, TRUE_CON));
        check("ineb", f.r[0] == ((c != 0) ? TRUE_CON : FALSE_CON));
        f = fiber();
        check("iltb-handled", BigNatOps.integerLtBoxed(f, ca, cb, FALSE_CON, TRUE_CON));
        check("iltb", f.r[0] == ((c < 0) ? TRUE_CON : FALSE_CON));
        f = fiber();
        check("ileb-handled", BigNatOps.integerLeBoxed(f, ca, cb, FALSE_CON, TRUE_CON));
        check("ileb", f.r[0] == ((c <= 0) ? TRUE_CON : FALSE_CON));
        f = fiber();
        check("igtb-handled", BigNatOps.integerGtBoxed(f, ca, cb, FALSE_CON, TRUE_CON));
        check("igtb", f.r[0] == ((c > 0) ? TRUE_CON : FALSE_CON));
        f = fiber();
        check("igeb-handled", BigNatOps.integerGeBoxed(f, ca, cb, FALSE_CON, TRUE_CON));
        check("igeb", f.r[0] == ((c >= 0) ? TRUE_CON : FALSE_CON));
        f = fiber();
        check("icmp-handled",
            BigNatOps.integerCompare(f, ca, cb, LT_CON, EQ_CON, GT_CON));
        check("icmp", f.r[0] == (c < 0 ? LT_CON : (c == 0 ? EQ_CON : GT_CON)));
      }
    }
    // Mixed IS x big and big x big legs exercise the BigInteger fall-through
    // with identical oracles (validation stays exact off the fast path).
    for (BigInteger a : isVals()) {
      for (BigInteger b : bigVals()) {
        Object ca = conInteger(a);
        Object cb = conInteger(b);
        Fiber f = fiber();
        check("mix-xor-handled", BigNatOps.integerXor(f, ca, cb, INFO_IS, INFO_IP, INFO_IN));
        checkInteger("mix-xor", f.r[0], a.xor(b));
        f = fiber();
        check("mix-xor-rev", BigNatOps.integerXor(f, cb, ca, INFO_IS, INFO_IP, INFO_IN));
        checkInteger("mix-xor-rev", f.r[0], b.xor(a));
        f = fiber();
        check("mix-add", BigNatOps.integerAdd(f, ca, cb, INFO_IS, INFO_IP, INFO_IN));
        checkInteger("mix-add", f.r[0], a.add(b));
        f = fiber();
        int c = a.compareTo(b);
        check("mix-ltb",
            BigNatOps.integerLtBoxed(f, ca, cb, FALSE_CON, TRUE_CON)
                && f.r[0] == ((c < 0) ? TRUE_CON : FALSE_CON));
        f = fiber();
        check("mix-gtb-rev",
            BigNatOps.integerGtBoxed(f, cb, ca, FALSE_CON, TRUE_CON)
                && f.r[0] == ((c < 0) ? TRUE_CON : FALSE_CON));
      }
    }
    for (int i = 0; i < bigVals().size(); i++) {
      BigInteger a = bigVals().get(i);
      BigInteger b = bigVals().get((i + 1) % bigVals().size());
      Fiber f = fiber();
      check("big-and", BigNatOps.integerAnd(f, conInteger(a), conInteger(b),
          INFO_IS, INFO_IP, INFO_IN));
      checkInteger("big-and", f.r[0], a.and(b));
    }
  }

  // ------------------------------------------------ Integer unary and shifts

  private static void integerUnary() {
    List<BigInteger> vals = isVals();
    vals = new java.util.ArrayList<>(vals);
    vals.addAll(bigVals());
    for (BigInteger a : vals) {
      Object ca = conInteger(a);
      Fiber f = fiber();
      check("ineg-handled", BigNatOps.integerNegate(f, ca, INFO_IS, INFO_IP, INFO_IN));
      checkInteger("ineg", f.r[0], a.negate());
      f = fiber();
      check("iabs-handled", BigNatOps.integerAbs(f, ca, INFO_IS, INFO_IP, INFO_IN));
      checkInteger("iabs", f.r[0], a.abs());
      f = fiber();
      check("isignum-handled", BigNatOps.integerSignum(f, ca, INFO_IS, INFO_IP, INFO_IN));
      checkInteger("isignum", f.r[0], BigInteger.valueOf(a.signum()));
      f = fiber();
      check("icompl-handled", BigNatOps.integerComplement(f, ca, INFO_IS, INFO_IP, INFO_IN));
      checkInteger("icompl", f.r[0], a.not());
      f = fiber();
      check("isqr-handled", BigNatOps.integerSqr(f, ca, INFO_IS, INFO_IP, INFO_IN));
      checkInteger("isqr", f.r[0], a.multiply(a));
      f = fiber();
      check("itoint-handled", BigNatOps.integerToInt(f, ca));
      check("itoint", f.w[0] == a.longValue());
      f = fiber();
      check("itoword-handled", BigNatOps.integerToWord(f, ca));
      check("itoword", f.w[0] == a.longValue());
    }
  }

  private static void integerShifts() {
    long[] amounts = {0L, 1L, 31L, 32L, 62L, 63L, 64L, 65L, 1000L, 65536L};
    List<BigInteger> vals = new java.util.ArrayList<>(isVals());
    vals.addAll(bigVals());
    for (BigInteger a : vals) {
      Object ca = conInteger(a);
      for (long n : amounts) {
        Fiber f = fiber();
        check("ishl-handled", BigNatOps.integerShiftL(f, ca, n, INFO_IS, INFO_IP, INFO_IN));
        checkInteger("ishl", f.r[0], a.shiftLeft((int) n));
        f = fiber();
        check("ishr-handled", BigNatOps.integerShiftR(f, ca, n, INFO_IS, INFO_IP, INFO_IN));
        checkInteger("ishr", f.r[0], a.shiftRight((int) n));
      }
      for (long n : new long[] {65537L, -1L, Long.MIN_VALUE}) {
        Fiber f = fiber();
        armSentinels(f);
        check("ishl-refuse-" + n, !BigNatOps.integerShiftL(f, ca, n, INFO_IS, INFO_IP, INFO_IN));
        checkUntouched("ishl-refuse-" + n, f);
        f = fiber();
        armSentinels(f);
        check("ishr-refuse-" + n, !BigNatOps.integerShiftR(f, ca, n, INFO_IS, INFO_IP, INFO_IN));
        checkUntouched("ishr-refuse-" + n, f);
      }
    }
  }

  /** MIN_VALUE negation/abs/quot promote canonically to IP, never IS. */
  private static void canonicalMin() {
    Object min = conInteger(BigInteger.valueOf(Long.MIN_VALUE));
    Object neg1 = conInteger(BigInteger.ONE.negate());
    Fiber f = fiber();
    check("min-neg", BigNatOps.integerNegate(f, min, INFO_IS, INFO_IP, INFO_IN));
    Con c = BigNatOps.unwrapEvaluatedCon(f.r[0]);
    check("min-neg-ip", c instanceof Con.R1 && c.info.tag == 2);
    check("min-neg-val", decodeInteger(f.r[0]).equals(BigInteger.ONE.shiftLeft(63)));
    f = fiber();
    check("min-abs", BigNatOps.integerAbs(f, min, INFO_IS, INFO_IP, INFO_IN));
    c = BigNatOps.unwrapEvaluatedCon(f.r[0]);
    check("min-abs-ip", c instanceof Con.R1 && c.info.tag == 2);
    check("min-abs-val", decodeInteger(f.r[0]).equals(BigInteger.ONE.shiftLeft(63)));
    f = fiber();
    check("min-quot", BigNatOps.integerQuot(f, min, neg1, INFO_IS, INFO_IP, INFO_IN));
    c = BigNatOps.unwrapEvaluatedCon(f.r[0]);
    check("min-quot-ip", c instanceof Con.R1 && c.info.tag == 2);
    check("min-quot-val", decodeInteger(f.r[0]).equals(BigInteger.ONE.shiftLeft(63)));
    f = fiber();
    check("min-rem", BigNatOps.integerRem(f, min, neg1, INFO_IS, INFO_IP, INFO_IN));
    c = BigNatOps.unwrapEvaluatedCon(f.r[0]);
    check("min-rem-is0", c instanceof Con.W1 && c.info.tag == 1);
    check("min-rem-val", decodeInteger(f.r[0]).equals(BigInteger.ZERO));
  }

  // ---------------------------------------------------------------- Natural

  private static void naturalPairs() {
    List<BigInteger> vals = new java.util.ArrayList<>(nsVals());
    vals.addAll(nbVals());
    for (int i = 0; i < vals.size(); i++) {
      for (int j = 0; j < vals.size(); j++) {
        BigInteger a = vals.get(i);
        BigInteger b = vals.get(j);
        Object ca = conNatural(a);
        Object cb = conNatural(b);
        Fiber f = fiber();
        check("nadd-handled", BigNatOps.naturalAdd(f, ca, cb, INFO_NS, INFO_NB));
        checkNatural("nadd", f.r[0], a.add(b));
        f = fiber();
        if (a.compareTo(b) >= 0) {
          check("nsubu-handled", BigNatOps.naturalSubUnsafe(f, ca, cb, INFO_NS, INFO_NB));
          checkNatural("nsubu", f.r[0], a.subtract(b));
          f = fiber();
          check("nsubt-handled", BigNatOps.naturalSubThrow(f, ca, cb, INFO_NS, INFO_NB));
          checkNatural("nsubt", f.r[0], a.subtract(b));
        } else {
          armSentinels(f);
          check("nsubu-under", !BigNatOps.naturalSubUnsafe(f, ca, cb, INFO_NS, INFO_NB));
          checkUntouched("nsubu-under", f);
          f = fiber();
          armSentinels(f);
          check("nsubt-under", !BigNatOps.naturalSubThrow(f, ca, cb, INFO_NS, INFO_NB));
          checkUntouched("nsubt-under", f);
        }
        f = fiber();
        check("nand-handled", BigNatOps.naturalAnd(f, ca, cb, INFO_NS, INFO_NB));
        checkNatural("nand", f.r[0], a.and(b));
        f = fiber();
        check("nor-handled", BigNatOps.naturalOr(f, ca, cb, INFO_NS, INFO_NB));
        checkNatural("nor", f.r[0], a.or(b));
        f = fiber();
        check("nxor-handled", BigNatOps.naturalXor(f, ca, cb, INFO_NS, INFO_NB));
        checkNatural("nxor", f.r[0], a.xor(b));
        int c = a.compareTo(b);
        f = fiber();
        check("neq-handled", BigNatOps.naturalEq(f, ca, cb));
        check("neq", (f.w[0] == 1L) == (c == 0));
        f = fiber();
        check("nne-handled", BigNatOps.naturalNe(f, ca, cb));
        check("nne", (f.w[0] == 1L) == (c != 0));
        f = fiber();
        check("nlt-handled", BigNatOps.naturalLt(f, ca, cb));
        check("nlt", (f.w[0] == 1L) == (c < 0));
        f = fiber();
        check("nle-handled", BigNatOps.naturalLe(f, ca, cb));
        check("nle", (f.w[0] == 1L) == (c <= 0));
        f = fiber();
        check("ngt-handled", BigNatOps.naturalGt(f, ca, cb));
        check("ngt", (f.w[0] == 1L) == (c > 0));
        f = fiber();
        check("nge-handled", BigNatOps.naturalGe(f, ca, cb));
        check("nge", (f.w[0] == 1L) == (c >= 0));
        f = fiber();
        check("neqb-handled", BigNatOps.naturalEqBoxed(f, ca, cb, FALSE_CON, TRUE_CON));
        check("neqb", f.r[0] == ((c == 0) ? TRUE_CON : FALSE_CON));
        f = fiber();
        check("nneb-handled", BigNatOps.naturalNeBoxed(f, ca, cb, FALSE_CON, TRUE_CON));
        check("nneb", f.r[0] == ((c != 0) ? TRUE_CON : FALSE_CON));
        f = fiber();
        check("nltb-handled", BigNatOps.naturalLtBoxed(f, ca, cb, FALSE_CON, TRUE_CON));
        check("nltb", f.r[0] == ((c < 0) ? TRUE_CON : FALSE_CON));
        f = fiber();
        check("nleb-handled", BigNatOps.naturalLeBoxed(f, ca, cb, FALSE_CON, TRUE_CON));
        check("nleb", f.r[0] == ((c <= 0) ? TRUE_CON : FALSE_CON));
        f = fiber();
        check("ngtb-handled", BigNatOps.naturalGtBoxed(f, ca, cb, FALSE_CON, TRUE_CON));
        check("ngtb", f.r[0] == ((c > 0) ? TRUE_CON : FALSE_CON));
        f = fiber();
        check("ngeb-handled", BigNatOps.naturalGeBoxed(f, ca, cb, FALSE_CON, TRUE_CON));
        check("ngeb", f.r[0] == ((c >= 0) ? TRUE_CON : FALSE_CON));
      }
    }
    // Unsigned high-bit coverage: NS(-1L) is 2^64 - 1, never -1.
    Object top = conNatural(BigInteger.ONE.shiftLeft(64).subtract(BigInteger.ONE));
    Fiber f = fiber();
    check("ntoword-top", BigNatOps.naturalToWord(f, top) && f.w[0] == -1L);
    Object nb = conNatural(BigInteger.ONE.shiftLeft(130).add(BigInteger.valueOf(7)));
    f = fiber();
    check("ntoword-nb",
        BigNatOps.naturalToWord(f, nb)
            && f.w[0] == BigInteger.ONE.shiftLeft(130).add(BigInteger.valueOf(7)).longValue());
    // Unsigned carry-out of NS addition lands canonically in NB.
    Object maxNS = conNatural(BigInteger.ONE.shiftLeft(64).subtract(BigInteger.ONE));
    Object oneNS = conNatural(BigInteger.ONE);
    f = fiber();
    check("nadd-carry", BigNatOps.naturalAdd(f, maxNS, oneNS, INFO_NS, INFO_NB));
    checkNatural("nadd-carry", f.r[0], BigInteger.ONE.shiftLeft(64));
    // High-bit ordering is unsigned: 2^63 - 1 < 2^63 <= 2^64 - 1.
    Object half = conNatural(BigInteger.ONE.shiftLeft(63));
    Object small = conNatural(BigInteger.valueOf(Long.MAX_VALUE));
    f = fiber();
    check("nlt-unsigned", BigNatOps.naturalLt(f, small, half) && f.w[0] == 1L);
    f = fiber();
    check("ngt-unsigned", BigNatOps.naturalGt(f, top, half) && f.w[0] == 1L);
    f = fiber();
    check("nltb-unsigned",
        BigNatOps.naturalLtBoxed(f, half, top, FALSE_CON, TRUE_CON) && f.r[0] == TRUE_CON);
  }

  // ------------------------------------------------------------ Indirection

  private static void indirection() {
    Object is5 = conInteger(BigInteger.valueOf(5));
    Object is7 = conInteger(BigInteger.valueOf(7));
    // One- and three-hop INDIRECTION chains resolve without entering.
    Thunk one = indirectionTo(is5);
    check("unwrap-one", BigNatOps.unwrapEvaluatedCon(one) == is5);
    Thunk three = indirectionTo(indirectionTo(indirectionTo(is7)));
    check("unwrap-three", BigNatOps.unwrapEvaluatedCon(three) == is7);
    // Fast paths accept indirections on either side.
    Fiber f = fiber();
    check("indir-xor",
        BigNatOps.integerXor(f, one, three, INFO_IS, INFO_IP, INFO_IN));
    checkInteger("indir-xor", f.r[0], BigInteger.valueOf(5 ^ 7));
    Thunk addArg = indirectionTo(indirectionTo(conInteger(BigInteger.valueOf(40))));
    f = fiber();
    check("indir-iadd",
        BigNatOps.integerAdd(f, addArg, conInteger(BigInteger.valueOf(2)),
            INFO_IS, INFO_IP, INFO_IN));
    checkInteger("indir-iadd", f.r[0], BigInteger.valueOf(42));
    f = fiber();
    check("indir-ltb",
        BigNatOps.integerLtBoxed(f, addArg, three, FALSE_CON, TRUE_CON)
            && f.r[0] == FALSE_CON);
    f = fiber();
    check("indir-toword",
        BigNatOps.integerToWord(f, three) && f.w[0] == 7L);
    f = fiber();
    check("indir-shr",
        BigNatOps.integerShiftR(f, three, 1L, INFO_IS, INFO_IP, INFO_IN));
    checkInteger("indir-shr", f.r[0], BigInteger.valueOf(3));
    Thunk natArg = indirectionTo(conNatural(BigInteger.ONE.shiftLeft(70)));
    f = fiber();
    check("indir-nand",
        BigNatOps.naturalAnd(f, natArg, conNatural(BigInteger.valueOf(15)),
            INFO_NS, INFO_NB));
    checkNatural("indir-nand", f.r[0], BigInteger.ONE.shiftLeft(70).and(BigInteger.valueOf(15)));
    f = fiber();
    check("indir-nlt",
        BigNatOps.naturalLt(f, conNatural(BigInteger.valueOf(3)), natArg)
            && f.w[0] == 1L);
  }

  // ---------------------------------------------------------------- Refusal

  /** Malformed Integer/Natural shapes that must refuse with registers intact. */
  private static List<Object> badIntegers() {
    Info wrongTag = Info.constructor("W8X", 5, new byte[] {Abi.REP_INT});
    // ArrayList (not List.of): the null case below is a deliberate probe.
    List<Object> bad = new java.util.ArrayList<>();
    bad.add(unevaluatedThunk());
    bad.add("foreign");
    bad.add(null);
    bad.add(new Con.W1(wrongTag, 5L));
    bad.add(new Con.C0(Info.constructor("Nothing", 1, new byte[0])));
    bad.add(new Con.R1(INFO_IP, new ByteArray(0)));
    bad.add(new Con.R1(INFO_IP, new ByteArray(3)));
    bad.add(new Con.R1(INFO_IP, new ByteArray(8)));
    bad.add(new Con.R1(INFO_IN, new ByteArray(0)));
    bad.add(new Con.R1(INFO_IP, "not-bytes"));
    return bad;
  }

  private static List<Object> badNaturals() {
    Info wrongTag = Info.constructor("W8Y", 5, new byte[] {Abi.REP_WORD});
    List<Object> bad = new java.util.ArrayList<>();
    bad.add(unevaluatedThunk());
    bad.add("foreign");
    bad.add(null);
    bad.add(new Con.W1(wrongTag, 5L));
    bad.add(new Con.C0(Info.constructor("Nothing", 1, new byte[0])));
    bad.add(new Con.R1(INFO_NB, new ByteArray(0)));
    bad.add(new Con.R1(INFO_NB, new ByteArray(3)));
    bad.add(new Con.R1(INFO_NB, new ByteArray(8)));
    bad.add(new Con.R1(INFO_NB, "not-bytes"));
    return bad;
  }

  private static void refusal() {
    Object goodI = conInteger(BigInteger.valueOf(42));
    Object goodN = conNatural(BigInteger.valueOf(42));
    for (Object bad : badIntegers()) {
      Fiber f = fiber();
      armSentinels(f);
      check("rxor-bad", !BigNatOps.integerXor(f, bad, goodI, INFO_IS, INFO_IP, INFO_IN));
      checkUntouched("rxor-bad", f);
      f = fiber();
      armSentinels(f);
      check("radd-bad-rev", !BigNatOps.integerAdd(f, goodI, bad, INFO_IS, INFO_IP, INFO_IN));
      checkUntouched("radd-bad-rev", f);
      f = fiber();
      armSentinels(f);
      check("reqb-bad",
          !BigNatOps.integerEqBoxed(f, bad, goodI, FALSE_CON, TRUE_CON));
      checkUntouched("reqb-bad", f);
      f = fiber();
      armSentinels(f);
      check("rtoint-bad", !BigNatOps.integerToInt(f, bad));
      checkUntouched("rtoint-bad", f);
      f = fiber();
      armSentinels(f);
      check("rneg-bad", !BigNatOps.integerNegate(f, bad, INFO_IS, INFO_IP, INFO_IN));
      checkUntouched("rneg-bad", f);
      f = fiber();
      armSentinels(f);
      check("rshl-bad", !BigNatOps.integerShiftL(f, bad, 3L, INFO_IS, INFO_IP, INFO_IN));
      checkUntouched("rshl-bad", f);
      f = fiber();
      armSentinels(f);
      check("rcmp-bad",
          !BigNatOps.integerCompare(f, bad, goodI, LT_CON, EQ_CON, GT_CON));
      checkUntouched("rcmp-bad", f);
      if (bad instanceof Thunk t) {
        check("rxor-noforce",
            t.stateAcquire() == Thunk.UNEVALUATED && t.payload() == null);
      }
    }
    for (Object bad : badNaturals()) {
      Fiber f = fiber();
      armSentinels(f);
      check("rnadd-bad", !BigNatOps.naturalAdd(f, bad, goodN, INFO_NS, INFO_NB));
      checkUntouched("rnadd-bad", f);
      f = fiber();
      armSentinels(f);
      check("rnxor-bad", !BigNatOps.naturalXor(f, goodN, bad, INFO_NS, INFO_NB));
      checkUntouched("rnxor-bad", f);
      f = fiber();
      armSentinels(f);
      check("rneqb-bad", !BigNatOps.naturalEqBoxed(f, bad, goodN, FALSE_CON, TRUE_CON));
      checkUntouched("rneqb-bad", f);
      f = fiber();
      armSentinels(f);
      check("rneq-bad", !BigNatOps.naturalEq(f, bad, goodN));
      checkUntouched("rneq-bad", f);
      f = fiber();
      armSentinels(f);
      check("rntoword-bad", !BigNatOps.naturalToWord(f, bad));
      checkUntouched("rntoword-bad", f);
      f = fiber();
      armSentinels(f);
      check("rnsub-bad", !BigNatOps.naturalSubUnsafe(f, bad, goodN, INFO_NS, INFO_NB));
      checkUntouched("rnsub-bad", f);
      if (bad instanceof Thunk t) {
        check("rnadd-noforce",
            t.stateAcquire() == Thunk.UNEVALUATED && t.payload() == null);
      }
    }
  }

  // ---------------------------------------------------------------- Charging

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

  private static void chargeParity() {
    Info is = linkedInfo("IS", 1, new byte[] {Abi.REP_INT}, new String[] {"int"});
    Info ip = linkedInfo("IP", 2, new byte[] {Abi.REP_REF}, new String[] {"unlifted"});
    Info in = linkedInfo("IN", 3, new byte[] {Abi.REP_REF}, new String[] {"unlifted"});
    Info ns = linkedInfo("NS", 1, new byte[] {Abi.REP_WORD}, new String[] {"word"});
    Info nb = linkedInfo("NB", 2, new byte[] {Abi.REP_REF}, new String[] {"unlifted"});
    long isBytes = 8L * HeapClosureOps.constructorSizeWords(is);
    long ipBytes = 8L * HeapClosureOps.constructorSizeWords(ip);
    long nsBytes = 8L * HeapClosureOps.constructorSizeWords(ns);
    long nbBytes = 8L * HeapClosureOps.constructorSizeWords(nb);
    // IS xor debits exactly one IS cell.
    Fiber f = fiber();
    long before = f.allocCounter.get();
    check("charge-xor",
        BigNatOps.integerXor(f, new Con.W1(is, 5L), new Con.W1(is, 7L), is, ip, in));
    check("charge-xor-debit", before - f.allocCounter.get() == isBytes);
    // IS add overflowing to IP debits one IP cell.
    f = fiber();
    before = f.allocCounter.get();
    check("charge-addov",
        BigNatOps.integerAdd(f, new Con.W1(is, Long.MAX_VALUE), new Con.W1(is, 1L),
            is, ip, in));
    check("charge-addov-debit", before - f.allocCounter.get() == ipBytes);
    checkInteger("charge-addov-val", f.r[0], BigInteger.ONE.shiftLeft(63));
    // Boxed comparison and conversions debit nothing.
    f = fiber();
    before = f.allocCounter.get();
    check("charge-eqb",
        BigNatOps.integerEqBoxed(f, new Con.W1(is, 1L), new Con.W1(is, 2L),
            FALSE_CON, TRUE_CON));
    check("charge-eqb-zero", f.allocCounter.get() == before);
    f = fiber();
    before = f.allocCounter.get();
    check("charge-toint", BigNatOps.integerToInt(f, new Con.W1(is, -42L)));
    check("charge-toint-zero", f.allocCounter.get() == before);
    // IS shiftR debits one IS cell; IS quotRem on the MIN/-1 edge debits
    // one IP (quotient 2^63) plus one IS (remainder 0).
    f = fiber();
    before = f.allocCounter.get();
    check("charge-shr",
        BigNatOps.integerShiftR(f, new Con.W1(is, -42L), 65L, is, ip, in));
    check("charge-shr-debit", before - f.allocCounter.get() == isBytes);
    f = fiber();
    before = f.allocCounter.get();
    check("charge-quotrem",
        BigNatOps.integerQuotRem(f, new Con.W1(is, Long.MIN_VALUE), new Con.W1(is, -1L),
            is, ip, in));
    check("charge-quotrem-debit", before - f.allocCounter.get() == ipBytes + isBytes);
    // NS add carrying out of 64 bits debits one NB cell; plain NS sub one NS.
    f = fiber();
    before = f.allocCounter.get();
    check("charge-nadd",
        BigNatOps.naturalAdd(f, new Con.W1(ns, -1L), new Con.W1(ns, 1L), ns, nb));
    check("charge-nadd-debit", before - f.allocCounter.get() == nbBytes);
    f = fiber();
    before = f.allocCounter.get();
    check("charge-nsub",
        BigNatOps.naturalSubUnsafe(f, new Con.W1(ns, 9L), new Con.W1(ns, 4L), ns, nb));
    check("charge-nsub-debit", before - f.allocCounter.get() == nsBytes);
  }

  public static void main(String[] args) {
    integerPairs();
    integerUnary();
    integerShifts();
    canonicalMin();
    naturalPairs();
    indirection();
    refusal();
    chargeParity();

    System.out.println("Wave8IntegerCheck: " + checks + " checks passed");
  }
}
