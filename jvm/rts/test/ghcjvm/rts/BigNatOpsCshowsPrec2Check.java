// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.math.BigInteger;

/**
 * Dedicated behavioral triplet for the linked-identity decimal entry
 * {@link BigNatOps#cshowsPrec2(Fiber,long,Object,Object,Info,Info,Info,Info,Info)}
 * (Note [Fast decimal rendering at $w$cshowsPrec2]): every expectation is
 * an independent {@link BigInteger} oracle rendering (parenthesize a
 * negative iff {@code p > 6} as a full signed {@code long}), never a
 * source-text assertion.
 *
 * <p>(R) regression: null {@code infoCons}/{@code infoChar} returned
 * {@code true} with a null-info spine before the fail-closed guard, so
 * the emitted trial reported success (and charged fuel) instead of
 * falling through to the guest body. (+) positive: linked {@code IS}/
 * {@code IP}/{@code IN} values render exactly at the raw-backing cap,
 * under indirection, with a null suffix, and with full-{@code long}
 * precedence edges; the exact allocation debit lands on success.
 * (-) negative: tag/shape spoofs, oversize and non-canonical backings,
 * unevaluated inputs, null descriptors, and inconsistent linked-info
 * parameters all decline with registers, allocation counter, and the
 * lazy suffix untouched.
 *
 * <p>Run: {@code java -cp <rts>:<rts-test> ghcjvm.rts.BigNatOpsCshowsPrec2Check}.
 */
public final class BigNatOpsCshowsPrec2Check {
  private BigNatOpsCshowsPrec2Check() {}

  private static int passed = 0;

  private static void check(String label, boolean cond) {
    if (!cond) {
      throw new AssertionError("FAIL " + label);
    }
    passed++;
  }

  private static void check(String label, boolean cond, String detail) {
    if (!cond) {
      throw new AssertionError("FAIL " + label + ": " + detail);
    }
    passed++;
  }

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

  private static final Info IS = linkedInfo("IS", 1, new byte[] {Abi.REP_INT}, new String[] {"int"});
  private static final Info IP = linkedInfo("IP", 2, new byte[] {Abi.REP_REF}, new String[] {"unlifted"});
  private static final Info IN = linkedInfo("IN", 3, new byte[] {Abi.REP_REF}, new String[] {"unlifted"});
  private static final Info CONS =
      linkedInfo(":", 2, new byte[] {Abi.REP_REF, Abi.REP_REF}, new String[] {"lifted", "lifted"});
  private static final Info CHAR =
      linkedInfo("C#", 1, new byte[] {Abi.REP_WORD}, new String[] {"word"});

  private static final Object SENTINEL_R = new Object();
  private static final Object SENTINEL_R2 = new Object();
  private static final long SENTINEL_W = 0x123456789abcdef0L;
  private static final long SENTINEL_W2 = 0x0fedcba987654321L;

  private static final class NeverRun extends Code {
    private final Info self = Info.thunk(this, 0, "decshow-neverrun");

    Info entry() {
      return self;
    }

    @Override
    public int run(int label, Fiber f) {
      throw new AssertionError("BigNatOpsCshowsPrec2Check: thunk entered");
    }

    @Override
    public Info info(int label) {
      throw new AssertionError("BigNatOpsCshowsPrec2Check: thunk info read");
    }
  }

  private static Thunk unevaluatedThunk() {
    return new Thunk(new NeverRun().entry());
  }

  private static Thunk indirectionTo(Object v) {
    Thunk t = unevaluatedThunk();
    t.publish(v);
    return t;
  }

  private static Fiber fiber() {
    return new Fiber(1000, 1000, false);
  }

  private static void arm(Fiber f) {
    f.r[0] = SENTINEL_R;
    f.r[1] = SENTINEL_R2;
    f.w[0] = SENTINEL_W;
    f.w[1] = SENTINEL_W2;
  }

  private static void checkUntouched(String label, Fiber f) {
    check(label + "-r0", f.r[0] == SENTINEL_R);
    check(label + "-r1", f.r[1] == SENTINEL_R2);
    check(label + "-w0", f.w[0] == SENTINEL_W);
    check(label + "-w1", f.w[1] == SENTINEL_W2);
    check(label + "-alloc", f.allocCounter.get() == 0L);
  }

  private static Con wide(long[] limbs, Info info) {
    return new Con.R1(info, ByteArray.wrapWords(limbs, limbs.length << 3));
  }

  private static Object conInteger(BigInteger v) {
    if (v.bitLength() <= 63) {
      return new Con.W1(IS, v.longValue());
    }
    return v.signum() >= 0
        ? new Con.R1(IP, BigNatOps.fromBigInteger(v))
        : new Con.R1(IN, BigNatOps.fromBigInteger(v.negate()));
  }

  /** Deterministic patterned limbs with a non-zero top limb (canonical). */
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

  /** Independent oracle: Haskell showsPrec parenthesization at prec p. */
  private static String wantShow(BigInteger v, long p) {
    String s = v.toString();
    return v.signum() < 0 && p > 6 ? "(" + s + ")" : s;
  }

  /** Reads the spine, requires identity termination at tail and exact cell infos. */
  private static String readChars(Object list, Object tail, Info cons, Info chr) {
    StringBuilder sb = new StringBuilder();
    Object cur = list;
    for (int i = 0; i < 400000; i++) {
      if (cur == tail) {
        return sb.toString();
      }
      Con cell = BigNatOps.unwrapEvaluatedCon(cur);
      check("spine-cell-info", cell instanceof Con.R2 && cell.info == cons);
      Con c = BigNatOps.unwrapEvaluatedCon(((Con.R2) cell).ref(0));
      check("spine-char-info", c instanceof Con.W1 && c.info == chr);
      sb.append((char) ((Con.W1) c).word(0));
      cur = ((Con.R2) cell).ref(1);
    }
    throw new AssertionError("FAIL spine too long");
  }

  private static void lazyTail(String label, Object tail) {
    if (tail instanceof Thunk t) {
      check(label + "-tail-lazy", t.stateAcquire() == Thunk.UNEVALUATED);
    }
  }

  private static Fiber expectRender(String label, long p, Object n, String want,
      Info cons, Info chr, Info is, Info ip, Info in, Object tail) {
    Fiber f = fiber();
    arm(f);
    check(label + "-renders", BigNatOps.cshowsPrec2(f, p, n, tail, cons, chr, is, ip, in),
        "canonical linked value declined");
    check(label + "-digits", readChars(f.r[0], tail, cons, chr).equals(want),
        "want=" + want);
    lazyTail(label, tail);
    return f;
  }

  private static Fiber expectRender(String label, long p, Object n, String want) {
    return expectRender(label, p, n, want, CONS, CHAR, IS, IP, IN, unevaluatedThunk());
  }

  private static void expectDecline(String label, long p, Object n, Object tail,
      Info cons, Info chr, Info is, Info ip, Info in) {
    Fiber f = fiber();
    arm(f);
    check(label + "-declines", !BigNatOps.cshowsPrec2(f, p, n, tail, cons, chr, is, ip, in),
        "invalid/oversized input was rendered");
    checkUntouched(label, f);
    lazyTail(label, tail);
  }

  private static void expectDecline(String label, long p, Object n) {
    expectDecline(label, p, n, unevaluatedThunk(), CONS, CHAR, IS, IP, IN);
  }

  public static void main(String[] args) {
    // REGRESSION: null output descriptors decline; before the guard they
    // returned true with a null-info spine (fuel charged on success).
    expectDecline("null-cons-is", 0L, new Con.W1(IS, 7L), unevaluatedThunk(), null, CHAR, IS, IP, IN);
    expectDecline("null-char-ip", 7L, wide(new long[] {1L, 1L}, IP), unevaluatedThunk(), CONS, null, IS, IP, IN);
    expectDecline("null-both-in", 7L, wide(new long[] {1L, 1L}, IN), unevaluatedThunk(), null, null, IS, IP, IN);

    // POSITIVE: exact oracle rendering across shapes and precedences.
    BigInteger[] vals = {
      BigInteger.ZERO, BigInteger.ONE, BigInteger.ONE.negate(),
      BigInteger.valueOf(42), BigInteger.valueOf(-42),
      BigInteger.valueOf(Long.MAX_VALUE), BigInteger.valueOf(Long.MIN_VALUE),
      BigInteger.ONE.shiftLeft(64).add(BigInteger.valueOf(12345)),
      BigInteger.ONE.shiftLeft(70).add(BigInteger.valueOf(12345)).negate(),
      BigInteger.TEN.pow(40).add(BigInteger.valueOf(12345)),
      BigInteger.TEN.pow(40).add(BigInteger.valueOf(12345)).negate(),
    };
    for (BigInteger v : vals) {
      for (long p : new long[] {0L, 6L, 7L}) {
        expectRender("val-" + v + "-p" + p, p, conInteger(v), wantShow(v, p));
      }
    }

    // POSITIVE: precedence is the full signed long, never a truncated int.
    BigInteger neg42 = BigInteger.valueOf(-42);
    for (long p : new long[] {7L, (1L << 32) + 6, 1L << 32, Long.MAX_VALUE, (long) Integer.MAX_VALUE}) {
      expectRender("prec-paren-" + p, p, new Con.W1(IS, -42L), wantShow(neg42, p));
    }
    for (long p : new long[] {-1L, Long.MIN_VALUE, (long) Integer.MIN_VALUE, -(1L << 32)}) {
      expectRender("prec-plain-" + p, p, new Con.W1(IS, -42L), wantShow(neg42, p));
    }

    // POSITIVE: exactly at the default 2048-byte raw-backing cap.
    long[] capLimbs = patterned(256, 9001L);
    ByteArray capBa = ByteArray.wrapWords(capLimbs, capLimbs.length << 3);
    BigInteger capVal = BigNatOps.toBigInteger(capBa);
    expectRender("at-cap-ip", 0L, new Con.R1(IP, capBa), wantShow(capVal, 0L));
    expectRender("at-cap-in", 7L, new Con.R1(IN, capBa), wantShow(capVal.negate(), 7L));

    // POSITIVE: indirection unwrap, null suffix, parameter-pair order.
    expectRender("indirection-ip", 0L, indirectionTo(wide(new long[] {5L}, IP)), "5");
    expectRender("null-suffix", 0L, new Con.W1(IS, 123L), "123", CONS, CHAR, IS, IP, IN, null);
    expectRender("swapped-ip-in", 0L, wide(new long[] {9L}, IP), "9",
        CONS, CHAR, IS, IN, IP, unevaluatedThunk());

    // POSITIVE: exact allocation debit on success (budget unchanged).
    long perChar = 8L * HeapClosureOps.constructorSizeWords(CHAR)
        + 8L * HeapClosureOps.constructorSizeWords(CONS);
    Fiber chargedParen = expectRender("charge-paren", 7L, new Con.W1(IS, -42L), "(-42)");
    check("charge-paren-debit", -chargedParen.allocCounter.get() == 5 * perChar);
    Fiber chargedWide = expectRender("charge-wide", 0L, wide(new long[] {12345L}, IP), "12345");
    check("charge-wide-debit", -chargedWide.allocCounter.get() == 5 * perChar);

    // NEGATIVE: tag/shape spoofs and inconsistent linked parameters.
    Info foreign2 = Info.constructor("Other", 2, new byte[] {Abi.REP_REF});
    Info foreign1 = Info.constructor("Other1", 1, new byte[] {Abi.REP_WORD});
    expectDecline("foreign-wide", 7L, wide(new long[] {1L, 1L}, foreign2));
    expectDecline("foreign-small", 7L, new Con.W1(foreign1, 7L));
    expectDecline("ip-info-on-w1", 0L, new Con.W1(IP, 7L));
    expectDecline("is-info-on-r1", 0L, wide(new long[] {7L}, IS));
    expectDecline("r2-with-ip", 0L, new Con.R2(IP, new Object(), new Object()));
    expectDecline("nonbytearray-r1", 0L, new Con.R1(IP, new Object()));
    expectDecline("spoof-is-param-ip-info", 0L, new Con.W1(IP, 7L),
        unevaluatedThunk(), CONS, CHAR, IP, IP, IN);
    expectDecline("spoof-ip-param-is-info", 0L, wide(new long[] {7L}, IS),
        unevaluatedThunk(), CONS, CHAR, IS, IS, IN);

    // NEGATIVE: unevaluated / malformed inputs and null descriptors.
    expectDecline("unevaluated-n", 0L, unevaluatedThunk());
    expectDecline("null-n", 0L, null);
    expectDecline("plain-object-n", 0L, new Object());
    expectDecline("null-info-w1", 0L, new Con.W1(null, 7L));
    expectDecline("null-info-r1", 0L, wide(new long[] {7L}, null));
    expectDecline("null-is-param", 0L, new Con.W1(IS, 7L), unevaluatedThunk(), CONS, CHAR, null, IP, IN);
    expectDecline("null-ip-in-params", 0L, wide(new long[] {7L}, IP),
        unevaluatedThunk(), CONS, CHAR, IS, null, null);

    // NEGATIVE: oversize (raw length, either sign) and non-canonical forms.
    expectDecline("oversize-ip", 0L, wide(patterned(257, 4242L), IP));
    expectDecline("oversize-in", 7L, wide(patterned(257, 777L), IN));
    long[] padded = new long[300];
    padded[0] = 5L;
    expectDecline("oversize-padded-ip", 0L, wide(padded, IP));
    expectDecline("padded-in-cap-ip", 0L, wide(new long[] {5L, 0L}, IP));
    expectDecline("padded-in-cap-in", 7L, wide(new long[] {5L, 0L}, IN));
    expectDecline("zero-wide-ip", 0L, new Con.R1(IP, new ByteArray(0)));
    Thunk heldSuffix = unevaluatedThunk();
    expectDecline("held-suffix-oversize", 0L, wide(patterned(257, 5L), IP),
        heldSuffix, CONS, CHAR, IS, IP, IN);
    check("held-suffix-still-lazy", heldSuffix.stateAcquire() == Thunk.UNEVALUATED);

    System.out.println("bignatops-cshows-prec2 ok (" + passed + " checks)");
  }
}
