// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.math.BigInteger;
import java.util.ArrayList;
import java.util.IdentityHashMap;
import java.util.List;
import java.util.Map;
import java.util.Random;

/**
 * Wave 11-2 checks for {@link BigNatOps}: zero-box {@code Integer} dispatch
 * (no {@code IntView} heap allocs), pure-limb Stein binary GCD with a single-limb
 * fast finish, and divide-and-conquer {@code show} ({@code DIGIT_PAIRS} +
 * {@code 10^(19*2^k)} + per-call digit cache + single batched charge).
 *
 * <p>Every arithmetic expectation is checked against a {@link BigInteger}
 * oracle. Refusals (malformed carriers, unevaluated/blackholed thunks, zero
 * divisors, oversized show backings) leave registers and the allocation
 * counter untouched and never force lazy tails.
 *
 * <p>Run: {@code java -cp <classes> ghcjvm.rts.Wave11BigNatPerfCheck}.
 * Prints one deterministic summary line; any failure throws.
 */
public final class Wave11BigNatPerfCheck {
  private Wave11BigNatPerfCheck() {}

  private static int checks;

  private static final Object SENTINEL_R = new Object();
  private static final Object SENTINEL_R2 = new Object();
  private static final long SENTINEL_W = 0x123456789abcdef0L;
  private static final long SENTINEL_W2 = 0x0fedcba987654321L;

  private static void check(String name, boolean ok) {
    if (!ok) {
      throw new AssertionError("Wave11BigNatPerfCheck: " + name);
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
  private static final Object FALSE_CON = new Object();
  private static final Object TRUE_CON = new Object();

  private static final class NeverRun extends Code {
    private final Info self = Info.thunk(this, 0, "w11-neverrun");

    Info entry() {
      return self;
    }

    @Override
    public int run(int label, Fiber f) {
      throw new AssertionError("Wave11BigNatPerfCheck: thunk entered");
    }

    @Override
    public Info info(int label) {
      throw new AssertionError("Wave11BigNatPerfCheck: thunk info read");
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
      throw new AssertionError("Wave11BigNatPerfCheck: cannot stage BLACKHOLE");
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
    throw new AssertionError("Wave11BigNatPerfCheck: not an Integer: " + o);
  }

  private static BigInteger decodeNatural(Object o) {
    Con c = BigNatOps.unwrapEvaluatedCon(o);
    if (c instanceof Con.W1 w && c.info.tag == 1) {
      return BigNatOps.unsignedWordToBigInteger(w.w0);
    }
    if (c instanceof Con.R1 r && c.info.tag == 2 && r.r0 instanceof ByteArray ba) {
      return BigNatOps.toBigInteger(ba);
    }
    throw new AssertionError("Wave11BigNatPerfCheck: not a Natural: " + o);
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
    check(name + "-alloc-untouched", f.allocCounter.get() == 0L);
  }

  private static String readChars(Object list, Object tail) {
    StringBuilder sb = new StringBuilder();
    Object cur = list;
    for (int i = 0; i < 400000; i++) {
      if (cur == tail) {
        return sb.toString();
      }
      Con cell = BigNatOps.unwrapEvaluatedCon(cur);
      if (!(cell instanceof Con.R2)) {
        throw new AssertionError("Wave11BigNatPerfCheck: not a (:) cell");
      }
      Con c = BigNatOps.unwrapEvaluatedCon(((Con.R2) cell).ref(0));
      if (!(c instanceof Con.W1)) {
        throw new AssertionError("Wave11BigNatPerfCheck: not a C# cell");
      }
      sb.append((char) c.word(0));
      cur = ((Con.R2) cell).ref(1);
    }
    throw new AssertionError("Wave11BigNatPerfCheck: char spine too long");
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

  // -------------------------------------------- zero-box Integer differential

  private static List<BigInteger> integerCorpus(Random rnd) {
    List<BigInteger> out = new ArrayList<>();
    out.add(BigInteger.ZERO);
    out.add(BigInteger.ONE);
    out.add(BigInteger.ONE.negate());
    out.add(BigInteger.valueOf(Long.MAX_VALUE));
    out.add(BigInteger.valueOf(Long.MIN_VALUE));
    out.add(BigInteger.ONE.shiftLeft(63));
    out.add(BigInteger.ONE.shiftLeft(63).negate());
    out.add(BigInteger.ONE.shiftLeft(64).subtract(BigInteger.ONE));
    out.add(BigInteger.ONE.shiftLeft(64));
    out.add(BigInteger.ONE.shiftLeft(64).negate());
    out.add(BigInteger.ONE.shiftLeft(100).add(BigInteger.valueOf(3)));
    out.add(BigInteger.ONE.shiftLeft(128).add(BigInteger.valueOf(7)));
    out.add(BigInteger.TWO.pow(4096).subtract(BigInteger.valueOf(159)));
    for (int i = 0; i < 24; i++) {
      int bits = 1 + rnd.nextInt(520);
      BigInteger v = new BigInteger(bits, rnd);
      if (rnd.nextBoolean()) {
        v = v.negate();
      }
      out.add(v);
      // Single-limb boundary shapes around 2^63/2^64.
      long w = rnd.nextLong();
      out.add(BigInteger.valueOf(w));
      out.add(BigNatOps.unsignedWordToBigInteger(w));
      out.add(BigNatOps.unsignedWordToBigInteger(w).negate());
    }
    return out;
  }

  private static void checkArithPair(String tag, Object ca, Object cb, BigInteger a, BigInteger b) {
    Fiber f = fiber();
    check(tag + "-add", BigNatOps.integerAdd(f, ca, cb, INFO_IS, INFO_IP, INFO_IN));
    checkInteger(tag + "-add", f.r[0], a.add(b));
    f = fiber();
    check(tag + "-sub", BigNatOps.integerSub(f, ca, cb, INFO_IS, INFO_IP, INFO_IN));
    checkInteger(tag + "-sub", f.r[0], a.subtract(b));
    f = fiber();
    check(tag + "-mul", BigNatOps.integerMul(f, ca, cb, INFO_IS, INFO_IP, INFO_IN));
    checkInteger(tag + "-mul", f.r[0], a.multiply(b));
    // Division family only when divisor != 0.
    if (!b.equals(BigInteger.ZERO)) {
      BigInteger[] tr = a.divideAndRemainder(b);
      BigInteger[] fl = divModFloor(a, b);
      f = fiber();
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
    // Compare family (always defined).
    f = fiber();
    check(tag + "-eq", BigNatOps.integerEq(f, ca, cb));
    check(tag + "-eq-v", (f.w[0] == 1L) == a.equals(b));
    f = fiber();
    check(tag + "-lt", BigNatOps.integerLt(f, ca, cb));
    check(tag + "-lt-v", (f.w[0] == 1L) == (a.compareTo(b) < 0));
    f = fiber();
    check(tag + "-cmp", BigNatOps.integerCompare(f, ca, cb, LT_CON, EQ_CON, GT_CON));
    Object wantOrd = a.compareTo(b) < 0 ? LT_CON : (a.equals(b) ? EQ_CON : GT_CON);
    check(tag + "-cmp-v", f.r[0] == wantOrd);
    // Bitwise (two's complement infinite).
    f = fiber();
    check(tag + "-and", BigNatOps.integerAnd(f, ca, cb, INFO_IS, INFO_IP, INFO_IN));
    checkInteger(tag + "-and", f.r[0], a.and(b));
    f = fiber();
    check(tag + "-or", BigNatOps.integerOr(f, ca, cb, INFO_IS, INFO_IP, INFO_IN));
    checkInteger(tag + "-or", f.r[0], a.or(b));
    f = fiber();
    check(tag + "-xor", BigNatOps.integerXor(f, ca, cb, INFO_IS, INFO_IP, INFO_IN));
    checkInteger(tag + "-xor", f.r[0], a.xor(b));
    // Unary.
    f = fiber();
    check(tag + "-neg", BigNatOps.integerNegate(f, ca, INFO_IS, INFO_IP, INFO_IN));
    checkInteger(tag + "-neg", f.r[0], a.negate());
    f = fiber();
    check(tag + "-abs", BigNatOps.integerAbs(f, ca, INFO_IS, INFO_IP, INFO_IN));
    checkInteger(tag + "-abs", f.r[0], a.abs());
    f = fiber();
    check(tag + "-sqr", BigNatOps.integerSqr(f, ca, INFO_IS, INFO_IP, INFO_IN));
    checkInteger(tag + "-sqr", f.r[0], a.multiply(a));
    // Low bits.
    f = fiber();
    check(tag + "-toint", BigNatOps.integerToInt(f, ca));
    check(tag + "-toint-v", f.w[0] == a.longValue());
    // GCD/LCM differential (lcm defined; gcd always).
    f = fiber();
    check(tag + "-gcd", BigNatOps.integerGcd(f, ca, cb, INFO_IS, INFO_IP, INFO_IN));
    checkInteger(tag + "-gcd", f.r[0], a.gcd(b));
    f = fiber();
    check(tag + "-lcm", BigNatOps.integerLcm(f, ca, cb, INFO_IS, INFO_IP, INFO_IN));
    BigInteger wantLcm = (a.signum() == 0 || b.signum() == 0)
        ? BigInteger.ZERO : a.abs().divide(a.gcd(b)).multiply(b.abs());
    checkInteger(tag + "-lcm", f.r[0], wantLcm);
  }

  private static void zeroBoxArith() {
    Random rnd = new Random(0x11B16ADL);
    List<BigInteger> vals = integerCorpus(rnd);
    for (int i = 0; i < 40; i++) {
      BigInteger a = vals.get(rnd.nextInt(vals.size()));
      BigInteger b = vals.get(rnd.nextInt(vals.size()));
      checkArithPair("zbox-" + i, conInteger(a), conInteger(b), a, b);
      // Indirection traversal still unwraps.
      checkArithPair("zbox-ind-" + i, indirectionTo(conInteger(a)), indirectionTo(conInteger(b)), a, b);
    }
    // Overflowing IS+IS / IS*IS stay limb-direct (65-bit sums/products).
    checkArithPair("zbox-ovf-max1",
        conInteger(BigInteger.valueOf(Long.MAX_VALUE)), conInteger(BigInteger.ONE),
        BigInteger.valueOf(Long.MAX_VALUE), BigInteger.ONE);
    checkArithPair("zbox-ovf-minmin",
        conInteger(BigInteger.valueOf(Long.MIN_VALUE)), conInteger(BigInteger.valueOf(Long.MIN_VALUE)),
        BigInteger.valueOf(Long.MIN_VALUE), BigInteger.valueOf(Long.MIN_VALUE));
  }

  // -------------------------------------------- pure-limb GCD edges

  private static ByteArray bn(BigInteger v) {
    return BigNatOps.fromBigInteger(v.abs());
  }

  private static void checkBigNatGcd(String tag, BigInteger a, BigInteger b) {
    Fiber f = fiber();
    check(tag, BigNatOps.bigNatGcd(f, bn(a), bn(b)));
    ByteArray got = (ByteArray) f.r[0];
    BigInteger want = a.abs().gcd(b.abs());
    check(tag + "-bytes", (got.length() & 7) == 0);
    if (want.signum() == 0) {
      check(tag + "-empty", got.length() == 0);
    } else {
      int n = got.length() >>> 3;
      check(tag + "-top", n > 0 && got.readInt64((n - 1) << 3) != 0L);
    }
    check(tag + "-val", BigNatOps.toBigInteger(got).equals(want));
  }

  private static void gcdEdges() {
    BigInteger two = BigInteger.valueOf(2);
    // 0/1 edges.
    checkBigNatGcd("gcd-0-0", BigInteger.ZERO, BigInteger.ZERO);
    checkBigNatGcd("gcd-0-1", BigInteger.ZERO, BigInteger.ONE);
    checkBigNatGcd("gcd-1-0", BigInteger.ONE, BigInteger.ZERO);
    checkBigNatGcd("gcd-1-1", BigInteger.ONE, BigInteger.ONE);
    checkBigNatGcd("gcd-min-0", BigInteger.valueOf(Long.MIN_VALUE), BigInteger.ZERO);
    // Powers of two (including limb-boundary 64/128/192 and odd shifts).
    for (int k : new int[] {0, 1, 63, 64, 65, 127, 128, 129, 191, 192, 193, 256, 511, 512, 1024, 4096}) {
      BigInteger p = BigInteger.ONE.shiftLeft(k);
      checkBigNatGcd("gcd-pow2-" + k, p, p);
      checkBigNatGcd("gcd-pow2m1-" + k, p.subtract(BigInteger.ONE).max(BigInteger.ZERO), p);
      checkBigNatGcd("gcd-pow2-3-" + k, p.multiply(BigInteger.valueOf(3)), p.multiply(BigInteger.valueOf(5)));
    }
    // Carry across limb boundaries on the final left shift:
    // gcd(3*2^64, 6*2^64) = 3*2^64 = [0,3] (shift carries into limb 1).
    checkBigNatGcd("gcd-carry64",
        BigInteger.valueOf(3).shiftLeft(64), BigInteger.valueOf(6).shiftLeft(64));
    checkBigNatGcd("gcd-carry128",
        BigInteger.valueOf(7).shiftLeft(128), BigInteger.valueOf(21).shiftLeft(128));
    // Multi-limb coprimes: consecutive => gcd 1 (2^512, 2^512+1; 2^1024, 2^1024+1).
    checkBigNatGcd("gcd-coprime512",
        BigInteger.ONE.shiftLeft(512), BigInteger.ONE.shiftLeft(512).add(BigInteger.ONE));
    checkBigNatGcd("gcd-coprime1024",
        BigInteger.ONE.shiftLeft(1024), BigInteger.ONE.shiftLeft(1024).add(BigInteger.valueOf(12345)));
    // Shared large factor: MODULUS * s, MODULUS * t.
    BigInteger mod = BigInteger.TWO.pow(4096).subtract(BigInteger.valueOf(159));
    checkBigNatGcd("gcd-shared",
        mod.multiply(BigInteger.valueOf(12)), mod.multiply(BigInteger.valueOf(18)));
    checkBigNatGcd("gcd-shared2",
        mod.multiply(BigInteger.valueOf(123456789L)), mod.add(BigInteger.ONE));
    // Randomized multi-limb differential (seeded).
    Random rnd = new Random(0x60CDL);
    for (int i = 0; i < 30; i++) {
      int ab = 64 + rnd.nextInt(1800);
      int bb = 64 + rnd.nextInt(1800);
      BigInteger a = new BigInteger(ab, rnd);
      BigInteger b = new BigInteger(bb, rnd);
      // Sprinkle factors of two and MIN_VALUE patterns.
      if (rnd.nextBoolean()) {
        a = a.shiftLeft(rnd.nextInt(130));
      }
      if (rnd.nextBoolean()) {
        b = b.shiftLeft(rnd.nextInt(130));
      }
      checkBigNatGcd("gcd-rnd-" + i, a, b);
    }
    // Integer/Natural GCD + LCM differential (signs included for Integer).
    Random rnd2 = new Random(0x9E3779B9L);
    for (int i = 0; i < 20; i++) {
      BigInteger a = new BigInteger(1 + rnd2.nextInt(900), rnd2);
      BigInteger b = new BigInteger(1 + rnd2.nextInt(900), rnd2);
      if (rnd2.nextBoolean()) {
        a = a.negate();
      }
      if (rnd2.nextBoolean()) {
        b = b.negate();
      }
      if (rnd2.nextInt(8) == 0) {
        a = BigInteger.ZERO;
      }
      if (rnd2.nextInt(8) == 0) {
        b = BigInteger.ZERO;
      }
      Fiber f = fiber();
      check("igcd-" + i, BigNatOps.integerGcd(f, conInteger(a), conInteger(b), INFO_IS, INFO_IP, INFO_IN));
      checkInteger("igcd-" + i, f.r[0], a.gcd(b));
      f = fiber();
      check("ilcm-" + i, BigNatOps.integerLcm(f, conInteger(a), conInteger(b), INFO_IS, INFO_IP, INFO_IN));
      BigInteger wantLcm = (a.signum() == 0 || b.signum() == 0)
          ? BigInteger.ZERO : a.abs().divide(a.gcd(b)).multiply(b.abs());
      checkInteger("ilcm-" + i, f.r[0], wantLcm);
      BigInteger na = a.abs();
      BigInteger nb = b.abs();
      f = fiber();
      check("ngcd-" + i, BigNatOps.naturalGcd(f, conNatural(na), conNatural(nb), INFO_NS, INFO_NB));
      checkNatural("ngcd-" + i, f.r[0], na.gcd(nb));
      f = fiber();
      check("nlcm-" + i, BigNatOps.naturalLcm(f, conNatural(na), conNatural(nb), INFO_NS, INFO_NB));
      BigInteger wantNLcm = (na.signum() == 0 || nb.signum() == 0)
          ? BigInteger.ZERO : na.divide(na.gcd(nb)).multiply(nb);
      checkNatural("nlcm-" + i, f.r[0], wantNLcm);
    }
    // Long.MIN_VALUE word GCD tail.
    {
      Fiber f = fiber();
      check("gcdword-min",
          BigNatOps.bigNatGcdWord(f, BigNatOps.fromBigInteger(BigNatOps.unsignedWordToBigInteger(Long.MIN_VALUE)), Long.MIN_VALUE));
      long want = BigNatOps.gcdWordUnsigned(Long.MIN_VALUE, Long.MIN_VALUE);
      check("gcdword-min-v", f.w[0] == want);
    }
  }

  // -------------------------------------------- D&C show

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

  private static void checkShow(String tag, BigInteger v) {
    String want = v.toString();
    Thunk tail = unevaluatedThunk();
    Fiber f = fiber();
    if (v.signum() >= 0) {
      check(tag + "-tostr", BigNatOps.integerToString(f, conInteger(v), tail, INFO_CONS, INFO_CHAR));
      check(tag + "-tostr-digits", readChars(f.r[0], tail).equals(want));
      check(tag + "-tostr-tail", tail.stateAcquire() == Thunk.UNEVALUATED);
    } else {
      f = fiber();
      armSentinels(f);
      check(tag + "-tostr-neg", !BigNatOps.integerToString(f, conInteger(v), tail,
          INFO_CONS, INFO_CHAR));
      checkUntouched(tag + "-tostr-neg", f);
    }
    for (long p : new long[] {0L, 6L, 7L, 100L}) {
      Thunk tail2 = unevaluatedThunk();
      f = fiber();
      check(tag + "-prec-" + p,
          BigNatOps.cshowsPrec2(f, p, conInteger(v), tail2, INFO_CONS, INFO_CHAR));
      String got = readChars(f.r[0], tail2);
      boolean paren = v.signum() < 0 && p > 6;
      String wantP = paren ? "(" + want + ")" : want;
      check(tag + "-prec-digits-" + p, got.equals(wantP));
      check(tag + "-prec-tail-" + p, tail2.stateAcquire() == Thunk.UNEVALUATED);
    }
    // Per-call C# sharing: digits (+ '-' when negative, p=0 has no parens).
    Thunk tail3 = unevaluatedThunk();
    f = fiber();
    check(tag + "-shared", BigNatOps.cshowsPrec2(f, 0L, conInteger(v), tail3,
        INFO_CONS, INFO_CHAR));
    Map<Con, Boolean> chars = new IdentityHashMap<>();
    Object cur = f.r[0];
    while (cur != tail3) {
      Con cell = BigNatOps.unwrapEvaluatedCon(cur);
      chars.put(BigNatOps.unwrapEvaluatedCon(((Con.R2) cell).ref(0)), Boolean.TRUE);
      cur = ((Con.R2) cell).ref(1);
    }
    int cap = v.signum() < 0 ? 11 : 10;
    check(tag + "-shared-n", chars.size() <= cap);
    check(tag + "-shared-tail", tail3.stateAcquire() == Thunk.UNEVALUATED);
  }

  private static void showDC() {
    checkShow("show-zero", BigInteger.ZERO);
    checkShow("show-one", BigInteger.ONE);
    checkShow("show-negone", BigInteger.ONE.negate());
    // 1..256 limbs: powers of two boundaries plus random n-limb values.
    Random rnd = new Random(0x5A0L);
    int[] limbs = {1, 2, 3, 7, 8, 15, 16, 17, 31, 32, 33, 64, 65, 127, 128, 129, 130, 200, 255, 256};
    for (int n : limbs) {
      BigInteger base = BigInteger.ONE.shiftLeft(64 * n - 1).add(BigInteger.valueOf(n));
      checkShow("show-dc-" + n, base);
      checkShow("show-dc-neg-" + n, base.negate());
      // Random n-limb magnitude (top limb non-zero).
      byte[] bytes = new byte[8 * n];
      rnd.nextBytes(bytes);
      bytes[bytes.length - 1] |= 0x40;
      bytes[bytes.length - 1] &= 0x7F;
      if (n > 0) {
        BigInteger rv = new BigInteger(1, bytes);
        checkShow("show-rnd-" + n, rv);
      }
    }
    // Exact charge: 123 is 3 digits => 3*(char+cons) with semantic descriptors.
    {
      Info is = linkedInfo("IS", 1, new byte[] {Abi.REP_INT}, new String[] {"int"});
      Info cons = linkedInfo(":", 2, new byte[] {Abi.REP_REF, Abi.REP_REF},
          new String[] {"lifted", "lifted"});
      Info ch = linkedInfo("C#", 1, new byte[] {Abi.REP_WORD}, new String[] {"word"});
      long chBytes = 8L * HeapClosureOps.constructorSizeWords(ch);
      long consBytes = 8L * HeapClosureOps.constructorSizeWords(cons);
      Fiber f = fiber();
      Thunk tail = unevaluatedThunk();
      long before = f.allocCounter.get();
      check("charge-tostr", BigNatOps.integerToString(f, new Con.W1(is, 123L), tail, cons, ch));
      check("charge-tostr-debit", before - f.allocCounter.get() == 3 * (chBytes + consBytes));
      check("charge-tostr-tail", tail.stateAcquire() == Thunk.UNEVALUATED);
      // Parenthesized negative: "(-42)" is 5 chars => 5*(char+cons).
      Fiber f2 = fiber();
      Thunk tail2 = unevaluatedThunk();
      long before2 = f2.allocCounter.get();
      check("charge-prec-paren",
          BigNatOps.cshowsPrec2(f2, 7L, new Con.W1(is, -42L), tail2, cons, ch));
      check("charge-prec-paren-debit", before2 - f2.allocCounter.get() == 5 * (chBytes + consBytes));
      check("charge-prec-paren-digits", readChars(f2.r[0], tail2).equals("(-42)"));
    }
    // 2048-byte refusal boundary: backing > 2048 refuses untouched.
    {
      BigInteger huge = BigInteger.ONE.shiftLeft(20000).add(BigInteger.ONE);
      Object chuge = conInteger(huge);
      Thunk tail = unevaluatedThunk();
      Fiber f = fiber();
      armSentinels(f);
      check("show-huge-tostr", !BigNatOps.integerToString(f, chuge, tail, INFO_CONS, INFO_CHAR));
      checkUntouched("show-huge-tostr", f);
      check("show-huge-tail", tail.stateAcquire() == Thunk.UNEVALUATED);
      f = fiber();
      armSentinels(f);
      check("show-huge-prec", !BigNatOps.cshowsPrec2(f, 0L, chuge, tail, INFO_CONS, INFO_CHAR));
      checkUntouched("show-huge-prec", f);
      // Non-canonical 257-limb padded (raw 2056 bytes, eff 1) refuses.
      long[] paddedLimbs = new long[257];
      paddedLimbs[0] = 1L;
      Object[] paddedCons = {
          new Con.R1(INFO_IP, raw(paddedLimbs)),
          new Con.R1(INFO_IN, raw(paddedLimbs)),
      };
      String[] tags = {"show-pad-ip", "show-pad-in"};
      for (int i = 0; i < paddedCons.length; i++) {
        Thunk ptail = unevaluatedThunk();
        f = fiber();
        armSentinels(f);
        check(tags[i] + "-tostr", !BigNatOps.integerToString(f, paddedCons[i], ptail, INFO_CONS, INFO_CHAR));
        checkUntouched(tags[i] + "-tostr", f);
        check(tags[i] + "-tostr-tail", ptail.stateAcquire() == Thunk.UNEVALUATED);
        for (long p : new long[] {0L, 7L}) {
          Thunk ptail2 = unevaluatedThunk();
          f = fiber();
          armSentinels(f);
          check(tags[i] + "-prec-" + p,
              !BigNatOps.cshowsPrec2(f, p, paddedCons[i], ptail2, INFO_CONS, INFO_CHAR));
          checkUntouched(tags[i] + "-prec-" + p, f);
          check(tags[i] + "-prec-tail-" + p, ptail2.stateAcquire() == Thunk.UNEVALUATED);
        }
      }
    }
  }

  // -------------------------------------------- refusal parity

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

  private static void refusalParity() {
    Object good = conInteger(BigInteger.valueOf(42));
    Object big = conInteger(BigInteger.TWO.pow(4096).subtract(BigInteger.valueOf(159)));
    Object zero = conInteger(BigInteger.ZERO);
    checkDivRefused("rdiv-is", good, zero);
    // Malformed Integer carriers refuse with registers/counter untouched.
    Info badTag = Info.constructor("BAD", 9, new byte[] {Abi.REP_INT});
    Object[] bads = {
        new Con.W1(badTag, 5L),
        new Con.R1(INFO_IP, new Object()),
        new Con.R1(INFO_IP, new ByteArray(7)),
        new Con.R1(INFO_IP, new ByteArray(0)),
        new Con.R1(INFO_IP, raw(0L)),
        new Con.R1(INFO_IP, raw(0L, 0L)),
        new Con.C0(Info.constructor("X", 1, new byte[0])),
    };
    for (int i = 0; i < bads.length; i++) {
      Object bad = bads[i];
      Fiber f = fiber();
      armSentinels(f);
      check("bad-add-" + i, !BigNatOps.integerAdd(f, bad, good, INFO_IS, INFO_IP, INFO_IN));
      checkUntouched("bad-add-" + i, f);
      f = fiber();
      armSentinels(f);
      check("bad-gcd-" + i, !BigNatOps.integerGcd(f, bad, good, INFO_IS, INFO_IP, INFO_IN));
      checkUntouched("bad-gcd-" + i, f);
      f = fiber();
      armSentinels(f);
      check("bad-eq-" + i, !BigNatOps.integerEq(f, bad, good));
      checkUntouched("bad-eq-" + i, f);
      f = fiber();
      armSentinels(f);
      check("bad-show-" + i, !BigNatOps.cshowsPrec2(f, 0L, bad, new Object(), INFO_CONS, INFO_CHAR));
      checkUntouched("bad-show-" + i, f);
      checkDivRefused("bad-div-" + i, bad, good);
      checkDivRefused("bad-div-rev-" + i, good, bad);
    }
    // Lazy/blackholed thunks refuse unforced.
    Object[] lazies = {unevaluatedThunk(), blackholedThunk()};
    for (int k = 0; k < lazies.length; k++) {
      Object bad = lazies[k];
      checkDivRefused("lazy-" + k, bad, good);
      checkDivRefused("lazy-rev-" + k, good, bad);
      checkDivRefused("lazy-big-" + k, bad, big);
      Fiber f = fiber();
      armSentinels(f);
      check("lazy-gcd-" + k, !BigNatOps.integerGcd(f, bad, good, INFO_IS, INFO_IP, INFO_IN));
      checkUntouched("lazy-gcd-" + k, f);
      f = fiber();
      armSentinels(f);
      check("lazy-show-" + k, !BigNatOps.cshowsPrec2(f, 0L, bad, new Object(), INFO_CONS, INFO_CHAR));
      checkUntouched("lazy-show-" + k, f);
      if (bad instanceof Thunk t && t.stateAcquire() == Thunk.UNEVALUATED) {
        check("lazy-unforced-" + k, t.payload() == null);
      }
    }
  }

  public static void main(String[] args) {
    zeroBoxArith();
    gcdEdges();
    showDC();
    refusalParity();
    System.out.println("Wave11BigNatPerfCheck: " + checks + " checks passed");
  }
}


