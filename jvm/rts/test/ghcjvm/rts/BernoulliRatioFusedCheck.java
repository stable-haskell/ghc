// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.io.InputStream;
import java.lang.classfile.ClassFile;
import java.lang.classfile.MethodModel;
import java.lang.classfile.attribute.CodeAttribute;
import java.math.BigInteger;
import java.util.HashMap;
import java.util.Map;
import java.util.Random;

/**
 * Check for {@code Note [Fused Exact-Ratio Reduce and Add]} in {@link
 * BigNatOps}: the fused limb-direct {@code reduce} and denominator-cancelled
 * {@code +} legs that serve every exact-`Ratio` normalization (and every
 * dense exact-recurrence sum) with exactly the two final packs instead of
 * one pack per intermediate multiply/add/gcd/quotient.
 *
 * <p>Mandatory INV-QUAL-007 triad, explicitly labeled:
 * <ol>
 *   <li><b>REGRESSION leg</b> ({@code fused-reduce-present}, {@code
 *   fused-plus-present}, {@code fused-wired-*} markers): the new behavior
 *   the pre-fix tree lacks -- the fused helpers exist in {@link BigNatOps}
 *   and both {@link RealFastOps} entries call them, pinned via classfile
 *   inspection plus behavioral differentials against the {@link BigInteger}
 *   oracle.</li>
 *   <li><b>POSITIVE (+) leg</b>: valid general behavior -- {@link BigInteger}
 *   reduce/plus differentials over {@code IS} edges, mixed {@code IS} /
 *   single-limb / multi-limb shapes, all sign combinations, a seeded
 *   patterned corpus, the plus laws (commutativity, zero, self-cancellation),
 *   canonical-form pins, and an iterative dense-recurrence parity sum that
 *   grows magnitudes the way exact-`Rational` recurrences do.</li>
 *   <li><b>NEGATIVE (-) leg</b>: deterministic refusal -- unevaluated thunks
 *   and malformed (wrong-tag, zero-magnitude, null-backing, null) inputs
 *   decline ({@code false}) with registers untouched; zero denominators
 *   decline; the fused plus declines (but the {@link RealFastOps} entry
 *   still answers through its exact fallback) on non-positive denominators;
 *   every answer keeps canonical form.</li>
 * </ol>
 *
 * <p>100% general-purpose shapes (INV-QUAL-006): gating is only on probed
 * signs, validity, and exact-division success -- no benchmark names, symbol
 * names, or value special-casing anywhere in this check or in the legs it
 * exercises.
 *
 * <p>Standalone: no flags, no system properties, deterministic (fixed
 * seeds). Run: {@code java -cp <rts-classes>:<this-class-dir>
 * ghcjvm.rts.BernoulliRatioFusedCheck}. Prints one {@code ok} line per leg
 * plus a final PASS line; any mismatch throws.
 */
public final class BernoulliRatioFusedCheck {
  private BernoulliRatioFusedCheck() {}

  private static void check(String label, boolean ok, String detail) {
    if (!ok) {
      throw new AssertionError("FAIL " + label + ": " + detail);
    }
  }

  private static void ok(String leg) {
    System.out.println("ok " + leg);
  }

  private static Fiber fiber() {
    return new Fiber(1000, 1000, false);
  }

  private static final Info INFO_IS = Info.constructor("IS", 1, new byte[] {Abi.REP_INT});
  private static final Info INFO_IP = Info.constructor("IP", 2, new byte[] {Abi.REP_REF});
  private static final Info INFO_IN = Info.constructor("IN", 3, new byte[] {Abi.REP_REF});

  private static final Object SENTINEL_R = new Object();

  /** C2 {@code FreqInlineSize}: methods above this never inline when hot. */
  private static final int FREQ_INLINE_SIZE = 325;

  /** Never-entered thunk code: entering it fails the run. */
  private static final class NeverRun extends Code {
    private final Info self = Info.thunk(this, 0, "fused-neverrun");

    Info entry() {
      return self;
    }

    @Override
    public int run(int label, Fiber f) {
      throw new AssertionError("BernoulliRatioFusedCheck: thunk entered");
    }

    @Override
    public Info info(int label) {
      throw new AssertionError("BernoulliRatioFusedCheck: thunk info read");
    }
  }

  private static Thunk unevaluatedThunk() {
    return new Thunk(new NeverRun().entry());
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

  private static BigInteger decodeInteger(Object o) {
    Con c = BigNatOps.unwrapEvaluatedCon(o);
    check("decode-evaluated", c != null, "null con");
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
    throw new AssertionError("BernoulliRatioFusedCheck: undecodable con");
  }

  /** Canonical-form pin: IS exactly when the value fits signed 64 bits. */
  private static void checkCanonical(String label, Object o, BigInteger v) {
    Con c = BigNatOps.unwrapEvaluatedCon(o);
    check(label + "-evaluated", c != null, "v=" + v);
    boolean fits = v.bitLength() <= 63;
    boolean isSmall = c instanceof Con.W1 && c.info != null && c.info.tag == 1;
    check(label + "-canonical", fits == isSmall, "v=" + v + " fits=" + fits);
  }

  private static BigInteger[] evalReduce(BigInteger x, BigInteger y) {
    Fiber f = fiber();
    boolean okRun = RealFastOps.reducePairToScratch(f, conInteger(x), conInteger(y),
        INFO_IS, INFO_IP, INFO_IN);
    check("reduce-answers", okRun, "x=" + x + " y=" + y);
    BigInteger[] got = new BigInteger[] {decodeInteger(f.r[0]), decodeInteger(f.r[1])};
    checkCanonical("reduce-num", f.r[0], got[0]);
    checkCanonical("reduce-den", f.r[1], got[1]);
    return got;
  }

  private static BigInteger[] reduceOracle(BigInteger x, BigInteger y) {
    BigInteger g = x.gcd(y);
    return new BigInteger[] {x.divide(g), y.divide(g)};
  }

  private static BigInteger[] evalPlus(BigInteger a, BigInteger b, BigInteger c, BigInteger d) {
    Fiber f = fiber();
    boolean okRun = RealFastOps.plusPairToScratch(f,
        conInteger(a), conInteger(b), conInteger(c), conInteger(d),
        INFO_IS, INFO_IP, INFO_IN);
    check("plus-answers", okRun, a + "/" + b + " + " + c + "/" + d);
    BigInteger[] got = new BigInteger[] {decodeInteger(f.r[0]), decodeInteger(f.r[1])};
    checkCanonical("plus-num", f.r[0], got[0]);
    checkCanonical("plus-den", f.r[1], got[1]);
    return got;
  }

  private static BigInteger[] plusOracle(BigInteger a, BigInteger b, BigInteger c, BigInteger d) {
    BigInteger n = a.multiply(d).add(c.multiply(b));
    BigInteger dd = b.multiply(d);
    if (n.equals(BigInteger.ZERO)) {
      return new BigInteger[] {BigInteger.ZERO, BigInteger.ONE};
    }
    BigInteger g = n.gcd(dd);
    return new BigInteger[] {n.divide(g), dd.divide(g)};
  }

  /** Deterministic patterned magnitude with the top bit set. */
  private static BigInteger patterned(int seed, int limbs) {
    BigInteger v = BigInteger.ZERO;
    for (int i = 0; i < limbs; i++) {
      long x = (long) seed * 0x9E3779B97F4A7C15L + (long) i * 0xBF58476D1CE4E5B9L;
      x ^= x >>> 29;
      x *= 0xBF58476D1CE4E5B9L;
      x ^= x >>> 32;
      BigInteger part = BigInteger.valueOf(x >>> 32).shiftLeft(32)
          .or(BigInteger.valueOf(x & 0xFFFFFFFFL));
      v = v.or(part.shiftLeft(64 * i));
    }
    if (limbs > 0) {
      v = v.setBit(64 * limbs - 1);
    }
    return v;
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

  private static int countInvokes(Class<?> cls, String methodName, String owner, String name)
      throws Exception {
    String resource = cls.getSimpleName() + ".class";
    try (InputStream in = cls.getResourceAsStream(resource)) {
      if (in == null) {
        throw new IllegalStateException(cls.getSimpleName() + ".class bytes unavailable");
      }
      byte[] bytes = in.readAllBytes();
      for (MethodModel m : ClassFile.of().parse(bytes).methods()) {
        if (!m.methodName().stringValue().equals(methodName)) {
          continue;
        }
        if (m.code().isEmpty() || !(m.code().get() instanceof CodeAttribute)) {
          throw new IllegalStateException(methodName + " has no Code attribute");
        }
        int n = 0;
        for (var e : m.code().get().elementStream().toList()) {
          if (e instanceof java.lang.classfile.instruction.InvokeInstruction ii
              && ii.owner().asInternalName().equals(owner)
              && ii.name().stringValue().equals(name)) {
            n++;
          }
        }
        return n;
      }
    }
    throw new IllegalStateException(methodName + " not found in " + cls.getSimpleName());
  }

  public static void main(String[] args) throws Exception {
    // ---------------- REGRESSION: fused legs present and wired ----------------
    Map<String, Integer> limbCode = codeLengths(BigNatOps.class);
    check("fused-reduce-present", limbCode.keySet().stream()
        .anyMatch(k -> k.startsWith("integerReduceFused(")), "no integerReduceFused");
    check("fused-plus-present", limbCode.keySet().stream()
        .anyMatch(k -> k.startsWith("ratioPlusFused(")), "no ratioPlusFused");
    check("fused-divExact-present", limbCode.keySet().stream()
        .anyMatch(k -> k.startsWith("divExactLimbs(")), "no divExactLimbs");
    int wiredReduce = countInvokes(RealFastOps.class, "reducePairToScratch",
        "ghcjvm/rts/BigNatOps", "integerReduceFused");
    check("fused-wired-reduce", wiredReduce >= 1, "reduce wires " + wiredReduce);
    int wiredPlus = countInvokes(RealFastOps.class, "plusPairToScratch",
        "ghcjvm/rts/BigNatOps", "ratioPlusFused");
    check("fused-wired-plus", wiredPlus >= 1, "plus wires " + wiredPlus);
    ok("fused-reduce-present");
    ok("fused-plus-present");
    ok("fused-wired-reduce");
    ok("fused-wired-plus");

    BigInteger[] edges = {
        BigInteger.ZERO, BigInteger.ONE, BigInteger.ONE.negate(),
        BigInteger.valueOf(2), BigInteger.valueOf(-2),
        BigInteger.valueOf(6), BigInteger.valueOf(8),
        BigInteger.valueOf(97), BigInteger.valueOf(-97),
        BigInteger.valueOf(1000000007L),
        BigInteger.valueOf(Long.MAX_VALUE), BigInteger.valueOf(Long.MIN_VALUE),
        BigInteger.ONE.shiftLeft(63), BigInteger.ONE.shiftLeft(63).negate(),
        BigInteger.ONE.shiftLeft(64).subtract(BigInteger.ONE),
        BigInteger.ONE.shiftLeft(64), BigInteger.ONE.shiftLeft(64).negate(),
        BigInteger.ONE.shiftLeft(65).add(BigInteger.valueOf(7)),
        BigInteger.ONE.shiftLeft(128), BigInteger.ONE.shiftLeft(128).negate(),
        BigInteger.ONE.shiftLeft(130).add(BigInteger.valueOf(999)),
        BigInteger.ONE.shiftLeft(200).add(BigInteger.valueOf(3)),
    };
    // ---------------- POSITIVE (+): reduce oracle over edges ----------------
    for (BigInteger x : edges) {
      for (BigInteger y : edges) {
        if (y.equals(BigInteger.ZERO)) {
          continue;
        }
        BigInteger[] expect = reduceOracle(x, y);
        BigInteger[] got = evalReduce(x, y);
        check("fused-reduce-oracle-edges",
            got[0].equals(expect[0]) && got[1].equals(expect[1]),
            "x=" + x + " y=" + y);
        check("fused-reduce-coprime",
            got[0].gcd(got[1]).equals(BigInteger.ONE) || got[0].equals(BigInteger.ZERO),
            "x=" + x + " y=" + y);
      }
    }
    ok("fused-reduce-oracle-edges");
    Random rnd = new Random(0xF05ED);
    for (int i = 0; i < 40; i++) {
      int lx = 1 + rnd.nextInt(5);
      int ly = 1 + rnd.nextInt(5);
      BigInteger x = patterned(500 + i, lx);
      BigInteger y = patterned(900 + i, ly);
      if (rnd.nextBoolean()) {
        x = x.negate();
      }
      if (rnd.nextBoolean()) {
        y = y.negate();
      }
      if (y.equals(BigInteger.ZERO)) {
        y = BigInteger.ONE;
      }
      BigInteger[] expect = reduceOracle(x, y);
      BigInteger[] got = evalReduce(x, y);
      check("fused-reduce-oracle-corpus",
          got[0].equals(expect[0]) && got[1].equals(expect[1]),
          "x=" + x + " y=" + y);
    }
    ok("fused-reduce-oracle-corpus");
    // ---------------- POSITIVE (+): plus oracle, shared-factor dens ----------------
    BigInteger[][] numDen = {
        {BigInteger.valueOf(1), BigInteger.valueOf(2)},
        {BigInteger.valueOf(1), BigInteger.valueOf(3)},
        {BigInteger.valueOf(1), BigInteger.valueOf(6)},
        {BigInteger.valueOf(2), BigInteger.valueOf(4)},
        {BigInteger.valueOf(-3), BigInteger.valueOf(97)},
        {BigInteger.ONE.shiftLeft(64), BigInteger.valueOf(97)},
        {BigInteger.valueOf(1000000007L), BigInteger.ONE.shiftLeft(64)},
        {patterned(7, 3), patterned(8, 2).abs().add(BigInteger.ONE)},
        {patterned(9, 2).negate(), patterned(10, 3).abs().add(BigInteger.ONE)},
        {patterned(11, 4), patterned(12, 4).abs().add(BigInteger.ONE)},
    };
    for (int i = 0; i < numDen.length; i++) {
      BigInteger a = numDen[i][0];
      BigInteger b = numDen[i][1].abs().add(BigInteger.ONE);
      BigInteger c = numDen[(i + 1) % numDen.length][0];
      BigInteger d = numDen[(i + 1) % numDen.length][1].abs().add(BigInteger.ONE);
      BigInteger[] expect = plusOracle(a, b, c, d);
      BigInteger[] got = evalPlus(a, b, c, d);
      check("fused-plus-oracle",
          got[0].equals(expect[0]) && got[1].equals(expect[1]),
          a + "/" + b + " + " + c + "/" + d);
      // Commutativity through the worker.
      BigInteger[] gotComm = evalPlus(c, d, a, b);
      check("fused-plus-comm",
          gotComm[0].equals(expect[0]) && gotComm[1].equals(expect[1]),
          a + "/" + b + " + " + c + "/" + d);
      // Self-cancellation: a/b + (-a)/b == 0/1.
      BigInteger[] zero = evalPlus(a, b, a.negate(), b);
      check("fused-plus-self-cancel",
          zero[0].equals(BigInteger.ZERO) && zero[1].equals(BigInteger.ONE),
          a + "/" + b);
      // Zero absorption: 0/1 + c/d == reduce(c, d).
      BigInteger[] ab = evalPlus(BigInteger.ZERO, BigInteger.ONE, c, d);
      BigInteger[] cd = reduceOracle(c, d);
      check("fused-plus-zero",
          ab[0].equals(cd[0]) && ab[1].equals(cd[1]),
          "0 + " + c + "/" + d);
    }
    ok("fused-plus-oracle");
    ok("fused-plus-laws");
    // ---------------- POSITIVE (+): iterative dense-recurrence parity ----------------
    // Ten-term exact sum with growing multi-limb denominators, reduced at
    // every step both by the worker and by the oracle: the accumulator must
    // match after every addition, proving the fused legs compose.
    BigInteger accN = BigInteger.ZERO;
    BigInteger accD = BigInteger.ONE;
    Object accNCon = conInteger(accN);
    Object accDCon = conInteger(accD);
    for (int k = 1; k <= 10; k++) {
      BigInteger tk = patterned(300 + k, 1 + (k % 3)).abs();
      BigInteger bk = patterned(700 + k, 2 + (k % 2)).abs().add(BigInteger.ONE);
      BigInteger on = accN.multiply(bk).add(tk.multiply(accD));
      BigInteger od = accD.multiply(bk);
      BigInteger g = on.gcd(od);
      if (on.equals(BigInteger.ZERO)) {
        accN = BigInteger.ZERO;
        accD = BigInteger.ONE;
      } else {
        accN = on.divide(g);
        accD = od.divide(g);
      }
      Fiber f = fiber();
      boolean okRun = RealFastOps.plusPairToScratch(f,
          accNCon, accDCon, conInteger(tk), conInteger(bk),
          INFO_IS, INFO_IP, INFO_IN);
      check("fused-recurrence-runs", okRun, "k=" + k);
      BigInteger gotN = decodeInteger(f.r[0]);
      BigInteger gotD = decodeInteger(f.r[1]);
      check("fused-recurrence-parity",
          gotN.equals(accN) && gotD.equals(accD), "k=" + k);
      accNCon = f.r[0];
      accDCon = f.r[1];
    }
    ok("fused-recurrence-parity");
    ok("fused-canonical-form");
    // ---------------- NEGATIVE (-): decline fail-closed ----------------
    Object seven = conInteger(BigInteger.valueOf(7));
    Object[] badSides = {unevaluatedThunk(), null};
    for (Object badSide : badSides) {
      Fiber f1 = fiber();
      f1.r[0] = SENTINEL_R;
      f1.r[1] = SENTINEL_R;
      boolean declined;
      try {
        declined = !BigNatOps.integerReduceFused(f1, badSide, seven,
            INFO_IS, INFO_IP, INFO_IN)
            && f1.r[0] == SENTINEL_R && f1.r[1] == SENTINEL_R;
      } catch (RuntimeException ex) {
        declined = false;
      }
      check("fused-thunk-declines", declined, "bad=" + badSide);
      Fiber f2 = fiber();
      f2.r[0] = SENTINEL_R;
      f2.r[1] = SENTINEL_R;
      try {
        declined = !BigNatOps.ratioPlusFused(f2, badSide, seven, seven, seven,
            INFO_IS, INFO_IP, INFO_IN)
            && f2.r[0] == SENTINEL_R && f2.r[1] == SENTINEL_R;
      } catch (RuntimeException ex) {
        declined = false;
      }
      check("fused-thunk-declines-plus", declined, "bad=" + badSide);
    }
    ok("fused-thunk-declines");
    Info bad = Info.constructor("FUSEDBAD", 9, new byte[] {Abi.REP_REF});
    Object badTag = new Con.W1(bad, 5L);
    Object zeroMagIp = new Con.R1(INFO_IP, ByteArray.wrapWords(new long[2], 16));
    Object nullBacking = new Con.R1(INFO_IP, null);
    for (Object malformed : new Object[] {badTag, zeroMagIp, nullBacking}) {
      Fiber h1 = fiber();
      h1.r[0] = SENTINEL_R;
      h1.r[1] = SENTINEL_R;
      check("fused-malformed-declines",
          !BigNatOps.integerReduceFused(h1, malformed, seven, INFO_IS, INFO_IP, INFO_IN)
              && h1.r[0] == SENTINEL_R && h1.r[1] == SENTINEL_R, "malformed");
      Fiber h2 = fiber();
      h2.r[0] = SENTINEL_R;
      h2.r[1] = SENTINEL_R;
      check("fused-malformed-declines-plus",
          !BigNatOps.ratioPlusFused(h2, seven, seven, malformed, seven,
              INFO_IS, INFO_IP, INFO_IN)
              && h2.r[0] == SENTINEL_R && h2.r[1] == SENTINEL_R, "malformed");
    }
    ok("fused-malformed-declines");
    Object zero = conInteger(BigInteger.ZERO);
    Fiber z1 = fiber();
    z1.r[0] = SENTINEL_R;
    z1.r[1] = SENTINEL_R;
    check("fused-zero-den-declines",
        !RealFastOps.reducePairToScratch(z1, seven, zero, INFO_IS, INFO_IP, INFO_IN)
            && z1.r[0] == SENTINEL_R, "reduce-zero-den");
    Fiber z2 = fiber();
    // The multi-step plus worker overwrites f.r while building
    // intermediates, so only the refusal itself is pinned here (the
    // single-shot reduce leg above pins registers-untouched).
    check("fused-plus-zero-den-declines",
        !RealFastOps.plusPairToScratch(z2, seven, zero, seven, seven,
            INFO_IS, INFO_IP, INFO_IN), "plus-zero-den");
    ok("fused-zero-den-declines");
    // Non-positive denominators decline the fused plus but still answer
    // through the exact fallback with identical values.
    Object negDen = conInteger(BigInteger.valueOf(-4));
    Fiber nf = fiber();
    nf.r[0] = SENTINEL_R;
    nf.r[1] = SENTINEL_R;
    check("fused-neg-den-fused-declines",
        !BigNatOps.ratioPlusFused(nf, seven, negDen, seven, seven,
            INFO_IS, INFO_IP, INFO_IN)
            && nf.r[0] == SENTINEL_R && nf.r[1] == SENTINEL_R, "neg-den fused");
    BigInteger[] negGot = evalPlus(BigInteger.valueOf(7), BigInteger.valueOf(-4),
        BigInteger.valueOf(7), BigInteger.valueOf(7));
    BigInteger[] negWant = plusOracle(BigInteger.valueOf(7), BigInteger.valueOf(-4),
        BigInteger.valueOf(7), BigInteger.valueOf(7));
    check("fused-neg-den-fallback",
        negGot[0].equals(negWant[0]) && negGot[1].equals(negWant[1]), "neg-den");
    ok("fused-neg-den-fallback");
    // ---------------- C2 budgets: hot entries stay under FreqInlineSize ----------------
    for (String key : limbCode.keySet()) {
      if (key.startsWith("integerReduceFused(") || key.startsWith("ratioPlusFused(")
          || key.startsWith("divExactLimbs(")) {
        int got = limbCode.get(key);
        check("fused-c2-budget", got <= FREQ_INLINE_SIZE, key + "=" + got + "B");
      }
    }
    // The outlined cancel body stays cold out-of-line by design (exactly
    // like the re-fused Wave-42 slow helper): it must exist so the hot
    // entry above stays inlinable, and it must stay over budget so C2 never
    // inlines it back into a hot caller.
    Integer coldBody = null;
    for (Map.Entry<String, Integer> e : limbCode.entrySet()) {
      if (e.getKey().startsWith("ratioPlusCancelFused(")) {
        coldBody = e.getValue();
      }
    }
    check("fused-c2-cold-present", coldBody != null, "no ratioPlusCancelFused");
    if (coldBody != null) {
      check("fused-c2-cold", coldBody > FREQ_INLINE_SIZE,
          "ratioPlusCancelFused=" + coldBody + "B (expected cold fused >325B)");
    }
    ok("fused-c2-cold");
    Map<String, Integer> realCode = codeLengths(RealFastOps.class);
    for (String key : realCode.keySet()) {
      if (key.startsWith("reducePairToScratch(") || key.startsWith("plusPairToScratch(")
          || key.startsWith("percentPairToScratch(")) {
        int got = realCode.get(key);
        check("fused-c2-budget-real", got <= FREQ_INLINE_SIZE, key + "=" + got + "B");
      }
    }
    ok("fused-c2-budget");
    System.out.println("PASS BernoulliRatioFusedCheck");
  }
}
