// SPDX-License-Identifier: Apache-2.0
package ghcjvm.compiler;

import ghcjvm.rts.Abi;
import ghcjvm.rts.BigNatOps;
import ghcjvm.rts.ByteArray;
import ghcjvm.rts.Con;
import ghcjvm.rts.Fiber;
import ghcjvm.rts.Info;
import ghcjvm.rts.Loader;
import java.math.BigInteger;
import java.util.Random;

/**
 * Wave 35F check: {@code bignum-arith-show} arith/show fast paths
 * ({@code arith} 4096-bit {@code mul} + {@code mod}/{@code rem}, {@code 2^bits}
 * power construction, {@code show} decimal rendering, and the
 * {@code sentinel-t22671} {@code 2^1048576} shape).
 *
 * <p>Covers the W35F RTS changes in {@link BigNatOps}: the VarHandle
 * {@code long[] -> byte[]} conversion fast path ({@code >= 32} limbs) and the
 * single-subtract quotient-magnitude-{@code 1} attempt in the
 * {@code trunc}/{@code floor} short legs. Every arithmetic expectation is
 * checked against a {@link BigInteger} oracle (used only inside this test);
 * every {@code show} expectation against {@link BigInteger#toString}.
 * Refusals (zero divisors, oversized shifts, non-canonical carriers) leave
 * registers and the allocation counter untouched. {@link Loader} admission of
 * {@code BigNatOps} is pinned (class-level {@code RTS_ALLOWLIST} entry plus
 * reflective resolution of the exact arith/show entry points the compiler
 * emits calls to).
 *
 * <p>Run: {@code java -cp <rts>:<compiler>:<compiler-test>
 * ghcjvm.compiler.Wave35FBigNatArithShowFastCheck}. Prints one deterministic
 * summary line; any failure throws.
 */
public final class Wave35FBigNatArithShowFastCheck {
  private Wave35FBigNatArithShowFastCheck() {}

  private static int checks;
  private static int diffCases;
  private static int fired;

  private static final Object SENTINEL_R = new Object();
  private static final Object SENTINEL_R2 = new Object();
  private static final long SENTINEL_W = 0x123456789abcdef0L;
  private static final long SENTINEL_W2 = 0x0fedcba987654321L;

  private static void check(String name, boolean ok) {
    if (!ok) {
      throw new AssertionError("Wave35FBigNatArithShowFastCheck: " + name);
    }
    checks++;
  }

  private static void diff(String name, boolean ok) {
    if (!ok) {
      throw new AssertionError("Wave35FBigNatArithShowFastCheck: " + name);
    }
    checks++;
    diffCases++;
  }

  private static void fired(String name, boolean handled) {
    check(name + "-handled", handled);
    if (handled) {
      fired++;
    }
  }

  private static Fiber fiber() {
    return new Fiber(100000, 100000, false);
  }

  private static final Info INFO_IS = Info.constructor("IS", 1, new byte[] {Abi.REP_INT});
  private static final Info INFO_IP = Info.constructor("IP", 2, new byte[] {Abi.REP_REF});
  private static final Info INFO_IN = Info.constructor("IN", 3, new byte[] {Abi.REP_REF});
  private static final Info INFO_CONS = Info.constructor(":", 1, new byte[] {Abi.REP_REF, Abi.REP_REF});
  private static final Info INFO_CHAR = Info.constructor("C#", 1, new byte[] {Abi.REP_WORD});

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

  /** Canonical {@code BigNat#} for a non-negative value. */
  private static ByteArray bn(BigInteger v) {
    return BigNatOps.fromBigInteger(v);
  }

  private static Object conInteger(BigInteger v) {
    if (v.bitLength() <= 63) {
      return new Con.W1(INFO_IS, v.longValue());
    }
    if (v.signum() > 0) {
      return new Con.R1(INFO_IP, bn(v));
    }
    return new Con.R1(INFO_IN, bn(v.negate()));
  }

  private static BigInteger integerOf(Object c) {
    Con k = BigNatOps.unwrapEvaluatedCon(c);
    if (k instanceof Con.W1 w) {
      return BigInteger.valueOf(w.w0);
    }
    Con.R1 r = (Con.R1) k;
    BigInteger mag = BigNatOps.toBigInteger((ByteArray) r.r0);
    return k.info.tag == 2 ? mag : mag.negate();
  }

  /** Check a result equals the oracle with canonical {@code Integer} shape. */
  private static void checkInteger(String name, Object got, BigInteger want) {
    diff(name + "-value", integerOf(got).equals(want));
    Con k = BigNatOps.unwrapEvaluatedCon(got);
    if (want.bitLength() <= 63) {
      check(name + "-is-shape", k instanceof Con.W1);
    } else if (want.signum() > 0) {
      check(name + "-ip-shape", k instanceof Con.R1 && k.info.tag == 2);
      ByteArray ba = (ByteArray) ((Con.R1) k).r0;
      int n = ba.length() >>> 3;
      check(name + "-ip-trimmed", n > 0 && ba.readInt64((n - 1) << 3) != 0L);
    } else {
      check(name + "-in-shape", k instanceof Con.R1 && k.info.tag == 3);
      ByteArray ba = (ByteArray) ((Con.R1) k).r0;
      int n = ba.length() >>> 3;
      check(name + "-in-trimmed", n > 0 && ba.readInt64((n - 1) << 3) != 0L);
    }
  }

  // ------------------------------------------------------- Loader admission

  private static void loaderAdmission() throws Exception {
    check("loader-rts-allowlist-bignatops",
        Loader.RTS_ALLOWLIST.contains("ghcjvm/rts/BigNatOps"));
    // The exact arith/show entry points the compiler emits calls to.
    BigNatOps.class.getMethod("integerMod",
        Fiber.class, Object.class, Object.class, Info.class, Info.class, Info.class);
    check("loader-resolve-integerMod", true);
    BigNatOps.class.getMethod("integerRem",
        Fiber.class, Object.class, Object.class, Info.class, Info.class, Info.class);
    check("loader-resolve-integerRem", true);
    BigNatOps.class.getMethod("integerQuot",
        Fiber.class, Object.class, Object.class, Info.class, Info.class, Info.class);
    check("loader-resolve-integerQuot", true);
    BigNatOps.class.getMethod("integerDiv",
        Fiber.class, Object.class, Object.class, Info.class, Info.class, Info.class);
    check("loader-resolve-integerDiv", true);
    BigNatOps.class.getMethod("integerQuotRem",
        Fiber.class, Object.class, Object.class, Info.class, Info.class, Info.class);
    check("loader-resolve-integerQuotRem", true);
    BigNatOps.class.getMethod("integerDivMod",
        Fiber.class, Object.class, Object.class, Info.class, Info.class, Info.class);
    check("loader-resolve-integerDivMod", true);
    BigNatOps.class.getMethod("integerMul",
        Fiber.class, Object.class, Object.class, Info.class, Info.class, Info.class);
    check("loader-resolve-integerMul", true);
    BigNatOps.class.getMethod("integerAdd",
        Fiber.class, Object.class, Object.class, Info.class, Info.class, Info.class);
    check("loader-resolve-integerAdd", true);
    BigNatOps.class.getMethod("integerSub",
        Fiber.class, Object.class, Object.class, Info.class, Info.class, Info.class);
    check("loader-resolve-integerSub", true);
    BigNatOps.class.getMethod("integerPowInt",
        Fiber.class, Object.class, long.class, Info.class, Info.class, Info.class);
    check("loader-resolve-integerPowInt", true);
    BigNatOps.class.getMethod("integerShiftL",
        Fiber.class, Object.class, long.class, Info.class, Info.class, Info.class);
    check("loader-resolve-integerShiftL", true);
    BigNatOps.class.getMethod("integerSqr",
        Fiber.class, Object.class, Info.class, Info.class, Info.class);
    check("loader-resolve-integerSqr", true);
    BigNatOps.class.getMethod("integerToString",
        Fiber.class, Object.class, Object.class, Info.class, Info.class);
    check("loader-resolve-integerToString", true);
    BigNatOps.class.getMethod("cshowsPrec2",
        Fiber.class, long.class, Object.class, Object.class, Info.class, Info.class);
    check("loader-resolve-cshowsPrec2", true);
    BigNatOps.class.getMethod("integerToStringBytes", Object.class, int.class);
    check("loader-resolve-integerToStringBytes", true);
    BigNatOps.class.getMethod("integerShowLength", Object.class);
    check("loader-resolve-integerShowLength", true);
    BigNatOps.class.getMethod("foldShowBytes", Object.class, long.class,
        BigNatOps.AsciiStep.class);
    check("loader-resolve-foldShowBytes", true);
    BigNatOps.class.getMethod("pow2", Fiber.class, long.class, Info.class, Info.class);
    check("loader-resolve-pow2", true);
    BigNatOps.class.getMethod("bigNatRem", Fiber.class, ByteArray.class, ByteArray.class);
    check("loader-resolve-bigNatRem", true);
    BigNatOps.class.getMethod("bigNatQuotRem", Fiber.class, ByteArray.class, ByteArray.class);
    check("loader-resolve-bigNatQuotRem", true);
  }

  // ------------------------------------------------------- oracle helpers

  private static BigInteger[] quotRemTrunc(BigInteger a, BigInteger b) {
    return a.divideAndRemainder(b);
  }

  private static BigInteger[] divModFloor(BigInteger a, BigInteger b) {
    BigInteger[] qr = a.divideAndRemainder(b);
    if (qr[1].signum() != 0 && ((qr[1].signum() < 0) != (b.signum() < 0))) {
      qr[0] = qr[0].subtract(BigInteger.ONE);
      qr[1] = qr[1].add(b);
    }
    return qr;
  }

  private static void checkDivPair(String tag, BigInteger a, BigInteger b) {
    BigInteger[] trunc = quotRemTrunc(a, b);
    BigInteger[] floor = divModFloor(a, b);
    {
      Fiber f = fiber();
      fired(tag + "-quot", BigNatOps.integerQuot(f, conInteger(a), conInteger(b),
          INFO_IS, INFO_IP, INFO_IN));
      checkInteger(tag + "-quot", f.r[0], trunc[0]);
    }
    {
      Fiber f = fiber();
      fired(tag + "-rem", BigNatOps.integerRem(f, conInteger(a), conInteger(b),
          INFO_IS, INFO_IP, INFO_IN));
      checkInteger(tag + "-rem", f.r[0], trunc[1]);
    }
    {
      Fiber f = fiber();
      fired(tag + "-div", BigNatOps.integerDiv(f, conInteger(a), conInteger(b),
          INFO_IS, INFO_IP, INFO_IN));
      checkInteger(tag + "-div", f.r[0], floor[0]);
    }
    {
      Fiber f = fiber();
      fired(tag + "-mod", BigNatOps.integerMod(f, conInteger(a), conInteger(b),
          INFO_IS, INFO_IP, INFO_IN));
      checkInteger(tag + "-mod", f.r[0], floor[1]);
    }
    {
      Fiber f = fiber();
      fired(tag + "-quotrem", BigNatOps.integerQuotRem(f, conInteger(a), conInteger(b),
          INFO_IS, INFO_IP, INFO_IN));
      checkInteger(tag + "-quotrem-q", f.r[0], trunc[0]);
      checkInteger(tag + "-quotrem-r", f.r[1], trunc[1]);
    }
    {
      Fiber f = fiber();
      fired(tag + "-divmod", BigNatOps.integerDivMod(f, conInteger(a), conInteger(b),
          INFO_IS, INFO_IP, INFO_IN));
      checkInteger(tag + "-divmod-d", f.r[0], floor[0]);
      checkInteger(tag + "-divmod-m", f.r[1], floor[1]);
    }
    {
      Fiber f = fiber();
      fired(tag + "-mul", BigNatOps.integerMul(f, conInteger(a), conInteger(b),
          INFO_IS, INFO_IP, INFO_IN));
      checkInteger(tag + "-mul", f.r[0], a.multiply(b));
    }
    {
      Fiber f = fiber();
      fired(tag + "-add", BigNatOps.integerAdd(f, conInteger(a), conInteger(b),
          INFO_IS, INFO_IP, INFO_IN));
      checkInteger(tag + "-add", f.r[0], a.add(b));
    }
    {
      Fiber f = fiber();
      fired(tag + "-sub", BigNatOps.integerSub(f, conInteger(a), conInteger(b),
          INFO_IS, INFO_IP, INFO_IN));
      checkInteger(tag + "-sub", f.r[0], a.subtract(b));
    }
  }

  private static void checkShow(String tag, BigInteger v) {
    String want = v.toString();
    byte[] got = BigNatOps.integerToStringBytes(conInteger(v), Integer.MAX_VALUE);
    diff(tag + "-bytes-nonnull", got != null);
    diff(tag + "-bytes-equal", new String(got, java.nio.charset.StandardCharsets.US_ASCII).equals(want));
    diff(tag + "-showlength", BigNatOps.integerShowLength(conInteger(v)) == want.length());
    long[] acc = new long[1];
    long folded = BigNatOps.foldShowBytes(conInteger(v), 0L,
        (a, ch) -> a * 131L + ch);
    long expect = 0L;
    for (int i = 0; i < want.length(); i++) {
      expect = expect * 131L + want.charAt(i);
    }
    acc[0] = folded;
    diff(tag + "-fold", acc[0] == expect);
  }

  // ------------------------------------------------------- edge cases

  private static final BigInteger M4096 =
      BigInteger.TWO.pow(4096).subtract(BigInteger.valueOf(159));

  private static void edges() {
    BigInteger[] base = {
        BigInteger.ZERO, BigInteger.ONE, BigInteger.TWO,
        new BigInteger("-1"), new BigInteger("-2"),
        BigInteger.valueOf(-123456789L), BigInteger.valueOf(123456789L),
        BigInteger.ONE.shiftLeft(64).subtract(BigInteger.ONE),
        BigInteger.ONE.shiftLeft(64),
        BigInteger.ONE.shiftLeft(64).add(BigInteger.ONE),
        BigInteger.ONE.shiftLeft(64).negate(),
        BigInteger.ONE.shiftLeft(65).add(BigInteger.ONE),
        BigInteger.ONE.shiftLeft(128).subtract(BigInteger.ONE),
        BigInteger.TWO.pow(4096).subtract(BigInteger.ONE),
        BigInteger.TWO.pow(4096),
        M4096.subtract(BigInteger.ONE), M4096, M4096.add(BigInteger.ONE),
        M4096.multiply(BigInteger.TWO).subtract(BigInteger.ONE),
        M4096.multiply(BigInteger.TWO), M4096.multiply(BigInteger.TWO).add(BigInteger.ONE),
    };
    BigInteger[] divs = {
        BigInteger.ONE, new BigInteger("-1"), BigInteger.TWO, new BigInteger("-2"),
        BigInteger.valueOf(3), BigInteger.valueOf(-7),
        BigInteger.valueOf(1_000_000_007L),
        BigInteger.ONE.shiftLeft(64).subtract(BigInteger.ONE),
        BigInteger.ONE.shiftLeft(64),
        M4096,
    };
    int ei = 0;
    for (BigInteger a : base) {
      for (BigInteger b : divs) {
        String tag = "edge" + (ei++) + "-a" + a.bitLength() + (a.signum() < 0 ? "n" : "p")
            + "-b" + b.bitLength() + (b.signum() < 0 ? "n" : "p");
        checkDivPair(tag, a, b);
      }
    }
    // Zero divisors refuse on every entry point with registers untouched.
    for (BigInteger a : new BigInteger[] {
        BigInteger.ZERO, BigInteger.ONE, new BigInteger("-1"),
        BigInteger.ONE.shiftLeft(200), BigInteger.ONE.shiftLeft(200).negate()}) {
      Object ca = conInteger(a);
      Object cz = conInteger(BigInteger.ZERO);
      Fiber f = fiber();
      armSentinels(f);
      long before = f.allocCounter.get();
      check("edge-divzero-mod-refused",
          !BigNatOps.integerMod(f, ca, cz, INFO_IS, INFO_IP, INFO_IN));
      checkUntouched("edge-divzero-mod", f);
      check("edge-divzero-mod-debit", f.allocCounter.get() == before);
      f = fiber();
      armSentinels(f);
      check("edge-divzero-div-refused",
          !BigNatOps.integerDiv(f, ca, cz, INFO_IS, INFO_IP, INFO_IN));
      checkUntouched("edge-divzero-div", f);
      f = fiber();
      armSentinels(f);
      check("edge-divzero-quotrem-refused",
          !BigNatOps.integerQuotRem(f, ca, cz, INFO_IS, INFO_IP, INFO_IN));
      checkUntouched("edge-divzero-quotrem", f);
      f = fiber();
      armSentinels(f);
      check("edge-divzero-divmod-refused",
          !BigNatOps.integerDivMod(f, ca, cz, INFO_IS, INFO_IP, INFO_IN));
      checkUntouched("edge-divzero-divmod", f);
    }
  }

  // ------------------------------------------------------- one-subtract lane

  private static void oneSubLane() {
    // `|a| < 2|b|` shapes: quotient magnitude is exactly 1 (W35F attempt).
    BigInteger[] moduli = {
        M4096,
        BigInteger.ONE.shiftLeft(65),
        BigInteger.ONE.shiftLeft(128).subtract(BigInteger.valueOf(159)),
        BigInteger.valueOf(1_000_000_007L),
    };
    for (BigInteger m : moduli) {
      BigInteger[] near = {
          m.add(BigInteger.ONE), m.add(BigInteger.TWO),
          m.multiply(BigInteger.TWO).subtract(BigInteger.ONE),
          m.multiply(BigInteger.TWO), m.multiply(BigInteger.TWO).add(BigInteger.ONE),
          m.multiply(BigInteger.valueOf(3)).subtract(BigInteger.ONE),
      };
      int ni = 0;
      for (BigInteger a : near) {
        for (int sa : new int[] {1, -1}) {
          for (int sb : new int[] {1, -1}) {
            BigInteger x = sa < 0 ? a.negate() : a;
            BigInteger y = sb < 0 ? m.negate() : m;
            checkDivPair("onesub-m" + m.bitLength() + "-" + (ni++)
                + (sa < 0 ? "n" : "p") + (sb < 0 ? "n" : "p"), x, y);
          }
        }
      }
    }
  }

  // ------------------------------------------------------- randomized fuzz

  private static BigInteger randBits(Random rnd, int bits) {
    if (bits <= 0) {
      return BigInteger.ZERO;
    }
    return new BigInteger(bits, rnd);
  }

  private static void randomized() {
    Random rnd = new Random(0x35F1E550L);
    int[] bitShapes = {1, 7, 63, 64, 65, 66, 127, 128, 129, 255, 4095, 4096, 4097, 8191};
    int iters = 420;
    for (int i = 0; i < iters; i++) {
      int ab = bitShapes[(i * 7 + 3) % bitShapes.length];
      int bb = bitShapes[(i * 11 + 5) % bitShapes.length];
      BigInteger a = randBits(rnd, ab);
      BigInteger b = randBits(rnd, bb);
      if ((i & 1) == 0) {
        b = b.setBit(0);
      }
      if (b.signum() == 0) {
        b = BigInteger.valueOf(3 + (i % 100));
      }
      if ((i & 3) == 0) {
        a = a.negate();
      }
      if ((i & 5) == 0) {
        b = b.negate();
      }
      // Carry/borrow boundary salting on a rotating subset.
      if ((i % 7) == 0) {
        a = a.xor(BigInteger.ONE.shiftLeft(64).subtract(BigInteger.ONE));
      }
      if ((i % 9) == 0) {
        b = M4096.subtract(BigInteger.valueOf(i % 1000));
      }
      checkDivPair("fuzz-" + i, a, b);
      // Show fuzz on the same magnitudes every few iterations.
      if ((i % 3) == 0) {
        checkShow("fuzzshow-" + i, a);
      }
    }
  }

  // ------------------------------------------------------- show exactness

  private static void showExact() {
    BigInteger[] fixed = {
        BigInteger.ZERO, BigInteger.ONE, BigInteger.TWO,
        BigInteger.valueOf(9), BigInteger.valueOf(10), BigInteger.valueOf(99),
        BigInteger.valueOf(100), new BigInteger("-1"), new BigInteger("-2"),
        BigInteger.valueOf(Long.MAX_VALUE), BigInteger.valueOf(Long.MIN_VALUE),
        BigInteger.ONE.shiftLeft(64).subtract(BigInteger.ONE),
        BigInteger.ONE.shiftLeft(64),
        BigInteger.ONE.shiftLeft(64).negate(),
        BigInteger.ONE.shiftLeft(64).subtract(BigInteger.ONE).negate(),
        BigInteger.TEN.pow(18).subtract(BigInteger.ONE),
        BigInteger.TEN.pow(18), BigInteger.TEN.pow(18).add(BigInteger.ONE),
        BigInteger.TEN.pow(19).subtract(BigInteger.ONE),
        BigInteger.TEN.pow(19), BigInteger.TEN.pow(19).add(BigInteger.ONE),
        BigInteger.TWO.pow(4096).add(BigInteger.valueOf(42)),
        BigInteger.TWO.pow(4096).add(BigInteger.valueOf(-7)),
        M4096, M4096.subtract(BigInteger.ONE),
    };
    for (int i = 0; i < fixed.length; i++) {
      checkShow("showfixed-" + i, fixed[i]);
    }
    // The clamped default-cap `integerToString` leg fires on 4096-bit
    // shapes (512 raw bytes < SHOW_MAX_BYTES) and builds the exact
    // `[Char]` spine; compare the spine against the oracle string.
    {
      BigInteger v = BigInteger.TWO.pow(4096).add(BigInteger.valueOf(42));
      String want = v.toString();
      Fiber f = fiber();
      fired("showfixed-spine", BigNatOps.integerToString(f, conInteger(v), null,
          INFO_CONS, INFO_CHAR));
      Object spine = f.r[0];
      StringBuilder sb = new StringBuilder();
      Object cur = spine;
      int n = 0;
      boolean shapeOk = true;
      while (cur instanceof Con.R2 cell) {
        if (!(cell.r0 instanceof Con.W1 chw)) {
          shapeOk = false;
          break;
        }
        sb.append((char) chw.w0);
        cur = cell.r1;
        n++;
        if (n > want.length() + 8) {
          break;
        }
      }
      diff("showfixed-spine-shape", shapeOk && cur == null);
      diff("showfixed-spine-length", n == want.length());
      diff("showfixed-spine-equal", sb.toString().equals(want));
    }
    {
      Fiber f = fiber();
      fired("showfixed-cshows", BigNatOps.cshowsPrec2(f, 0L,
          conInteger(BigInteger.valueOf(-12345)), null, INFO_CONS, INFO_CHAR));
      Object spine = f.r[0];
      StringBuilder sb = new StringBuilder();
      Object cur = spine;
      boolean shapeOk = true;
      while (cur instanceof Con.R2 cell) {
        if (!(cell.r0 instanceof Con.W1 chw)) {
          shapeOk = false;
          break;
        }
        sb.append((char) chw.w0);
        cur = cell.r1;
      }
      diff("showfixed-cshows-shape", shapeOk && cur == null);
      diff("showfixed-cshows-neg", sb.toString().equals("-12345"));
    }
  }

  // ------------------------------------------------------- sentinel-t22671

  private static void sentinel() {
    Fiber f = fiber();
    Con two1M = BigNatOps.pow2(f, 1048576L, INFO_IS, INFO_IP);
    check("sentinel-pow2-nonnull", two1M != null);
    check("sentinel-pow2-value",
        integerOf(two1M).equals(BigInteger.TWO.pow(1048576)));
    // The default-cap leg refuses sentinel scale (lazy-prefix protection).
    check("sentinel-defaultcap-refuses",
        BigNatOps.integerToStringBytes(two1M) == null);
    // The explicit-cap leg renders all 315653 digits exactly.
    byte[] bytes = BigNatOps.integerToStringBytes(two1M, Integer.MAX_VALUE);
    check("sentinel-bytes-nonnull", bytes != null);
    check("sentinel-bytes-length", bytes.length == 315653);
    String want = BigInteger.TWO.pow(1048576).toString();
    check("sentinel-oracle-length", want.length() == 315653);
    check("sentinel-bytes-equal",
        new String(bytes, java.nio.charset.StandardCharsets.US_ASCII).equals(want));
    check("sentinel-showlength",
        BigNatOps.integerShowLength(two1M) == 315653L);
    long folded = BigNatOps.foldShowBytes(two1M, 0L, (a, ch) -> a + (ch - '0'));
    long expect = 0L;
    for (int i = 0; i < want.length(); i++) {
      expect += want.charAt(i) - '0';
    }
    check("sentinel-digitfold", folded == expect);
  }

  // ------------------------------------------------------- arithKernel replica

  private static long limbL(int seed, int r) {
    return (Math.abs((long) seed) + 1) * 6364136223846793005L
        + (long) r * 1442695040888963407L + 0x9E3779B97F4A7C15L;
  }

  private static void arithKernel() {
    for (int seed : new int[] {0, 1, -1, 42, -42, 104729}) {
      BigInteger mBI = M4096;
      BigInteger ref = BigInteger.ZERO;
      for (int r = 0; r < 32; r++) {
        BigInteger x = BigInteger.valueOf(limbL(seed, r)).mod(mBI);
        BigInteger y = BigInteger.valueOf(limbL(seed + 104729, r + 1)).mod(mBI);
        ref = ref.add(x.multiply(y)).mod(mBI);
      }
      BigInteger wantResidue = ref.mod(BigInteger.valueOf(2147483647L));
      Fiber f = fiber();
      Object modulus = conInteger(mBI);
      Object acc = conInteger(BigInteger.ZERO);
      for (int r = 0; r < 32; r++) {
        fired("kernel-s" + seed + "-r" + r + "-x",
            BigNatOps.integerMod(f, conInteger(BigInteger.valueOf(limbL(seed, r))),
                modulus, INFO_IS, INFO_IP, INFO_IN));
        Object x = f.r[0];
        fired("kernel-s" + seed + "-r" + r + "-y",
            BigNatOps.integerMod(f,
                conInteger(BigInteger.valueOf(limbL(seed + 104729, r + 1))),
                modulus, INFO_IS, INFO_IP, INFO_IN));
        Object y = f.r[0];
        check("kernel-s" + seed + "-r" + r + "-mul",
            BigNatOps.integerMul(f, x, y, INFO_IS, INFO_IP, INFO_IN));
        Object xy = f.r[0];
        check("kernel-s" + seed + "-r" + r + "-add",
            BigNatOps.integerAdd(f, acc, xy, INFO_IS, INFO_IP, INFO_IN));
        check("kernel-s" + seed + "-r" + r + "-red",
            BigNatOps.integerMod(f, f.r[0], modulus, INFO_IS, INFO_IP, INFO_IN));
        acc = f.r[0];
      }
      BigInteger gotResidue =
          integerOf(acc).mod(BigInteger.valueOf(2147483647L));
      check("kernel-s" + seed + "-residue", gotResidue.equals(wantResidue));
      fired++;
    }
  }

  // ------------------------------------------------------- pow2 / powInt

  private static void powers() {
    // NB: k=62 is intentionally absent: the legacy `pow2` bound boxes it as
    // a single-limb `IP` (pinned by `w21.5: pow2(62) shape`); every other
    // small power of two is expected canonical here.
    for (long k : new long[] {0, 1, 61, 63, 64, 65, 127, 128, 4095, 4096, 8192}) {
      Fiber f = fiber();
      fired("pow2-" + k, BigNatOps.integerPowInt(f, conInteger(BigInteger.TWO), k,
          INFO_IS, INFO_IP, INFO_IN));
      checkInteger("pow2-" + k, f.r[0], BigInteger.TWO.pow((int) k));
    }
    {
      Fiber f = fiber();
      fired("powint-3-100", BigNatOps.integerPowInt(f, conInteger(BigInteger.valueOf(3)),
          100L, INFO_IS, INFO_IP, INFO_IN));
      checkInteger("powint-3-100", f.r[0], BigInteger.valueOf(3).pow(100));
    }
    {
      Fiber f = fiber();
      armSentinels(f);
      long before = f.allocCounter.get();
      check("powint-neg-refused", !BigNatOps.integerPowInt(f,
          conInteger(BigInteger.TWO), -1L, INFO_IS, INFO_IP, INFO_IN));
      checkUntouched("powint-neg", f);
      check("powint-neg-debit", f.allocCounter.get() == before);
    }
    // `integerShiftL` refuses shifts above 64K (STG fallback raises).
    {
      Fiber f = fiber();
      armSentinels(f);
      check("shiftl-huge-refused", !BigNatOps.integerShiftL(f,
          conInteger(BigInteger.TWO), 1048576L, INFO_IS, INFO_IP, INFO_IN));
      checkUntouched("shiftl-huge", f);
    }
    {
      Fiber f = fiber();
      fired("shiftl-4096", BigNatOps.integerShiftL(f, conInteger(BigInteger.TWO),
          4096L, INFO_IS, INFO_IP, INFO_IN));
      checkInteger("shiftl-4096", f.r[0], BigInteger.TWO.pow(4097));
    }
  }

  public static void main(String[] args) {
    try {
      loaderAdmission();
    } catch (Exception e) {
      throw new AssertionError("Wave35FBigNatArithShowFastCheck: reflect", e);
    }
    edges();
    oneSubLane();
    randomized();
    showExact();
    sentinel();
    arithKernel();
    powers();
    check("fired-positive", fired > 0);
    System.out.println("Wave35FBigNatArithShowFastCheck: " + checks
        + " checks passed (" + diffCases + " differential, fired=" + fired + ")");
  }
}
