// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.math.BigInteger;
import java.util.ArrayList;
import java.util.Arrays;
import java.util.List;
import java.util.Random;

/**
 * Wave 34AO check: push {@code json-parse-render} and {@code integer-divmod}
 * below {@code 1.8x} and pin the sub-{@code 2x} lanes.
 *
 * <ul>
 * <li>Exhaustive 1..5-limb {@code quotRem}/{@code divMod} (eager {@code
 *     integerQuotRem}/{@code integerDivMod} plus {@code $jvmDirect}
 *     {@code integerQuotRemDirect}/{@code integerDivModDirect}) across all
 *     sign combinations, high-bit normalization boundaries, and Knuth-D
 *     {@code qhat} add-back corners ({@code 2^128 - 1}, {@code 2^64 + 1},
 *     sparse/dense top limbs) against {@link BigInteger}, with the exact
 *     {@code checkPair} reconstruction, bound, and sign laws.</li>
 * <li>{@link ThreadObserveOps} value checks for {@code ++}, {@code reverse} /
 *     {@code reverse1}, {@code $wspan}, {@code eqString}, and {@code $wlenAcc},
 *     plus {@code charEscapeSink}, {@code replacePrefix}, separator join, and
 *     {@link ThreadObserveOps#materializeTmcSlab} value checks.</li>
 * <li>Allocation-charge parity: every builder lane charges exactly
 *     {@code cells * infoCons.chargeBytes} (plus separator/escape bytes
 *     through {@code charInfo.chargeBytes} when the test descriptor is not
 *     char-like) in one post-success debit with zero charge on the
 *     identity-reuse lanes.</li>
 * </ul>
 *
 * <p>Run: {@code java -cp <rts>:<rts-test>
 * ghcjvm.rts.Wave34AOJsonAndDivModSub2xCheck}.
 * Prints one deterministic summary line; any failure throws.
 */
public final class Wave34AOJsonAndDivModSub2xCheck {
  private Wave34AOJsonAndDivModSub2xCheck() {}

  private static int passed = 0;

  private static void check(String label, boolean cond, String detail) {
    if (!cond) {
      throw new AssertionError("FAIL " + label + ": " + detail);
    }
    passed++;
  }

  // ---------------------------------------------------------- BigNat part

  private static BigInteger decode(Con c, Info isInfo, Info ipInfo, Info inInfo) {
    if (c == null) {
      throw new AssertionError("unexpected null Con");
    }
    if (c.info == isInfo) {
      return BigInteger.valueOf(((Con.W1) c).w0);
    }
    if (c.info == ipInfo) {
      return BigNatOps.toBigInteger((ByteArray) ((Con.R1) c).r0);
    }
    if (c.info == inInfo) {
      return BigNatOps.toBigInteger((ByteArray) ((Con.R1) c).r0).negate();
    }
    throw new AssertionError("unexpected Info: " + c.info);
  }

  private static boolean isCanonicalShape(Con c, Info isInfo, Info ipInfo, Info inInfo) {
    if (c.info == isInfo) {
      return c instanceof Con.W1;
    }
    if (c.info != ipInfo && c.info != inInfo) {
      return false;
    }
    if (!(c instanceof Con.R1)) {
      return false;
    }
    BigInteger v = decode(c, isInfo, ipInfo, inInfo);
    if (v.compareTo(BigInteger.valueOf(Long.MIN_VALUE)) >= 0
        && v.compareTo(BigInteger.valueOf(Long.MAX_VALUE)) <= 0) {
      return false;
    }
    ByteArray ba = (ByteArray) ((Con.R1) c).r0;
    int len = ba.length();
    if (len == 0 || (len & 7) != 0) {
      return false;
    }
    return ba.readInt64(len - 8) != 0L;
  }

  private static BigInteger[] refFloor(BigInteger a, BigInteger b) {
    BigInteger[] qr = a.divideAndRemainder(b);
    BigInteger q = qr[0];
    BigInteger r = qr[1];
    if (r.signum() != 0 && ((r.signum() < 0) != (b.signum() < 0))) {
      q = q.subtract(BigInteger.ONE);
      r = r.add(b);
    }
    return new BigInteger[]{q, r};
  }

  private static BigInteger fromUnsignedLimbs(long... limbs) {
    byte[] be = new byte[limbs.length * 8 + 1];
    for (int i = 0; i < limbs.length; i++) {
      long w = limbs[limbs.length - 1 - i];
      int off = 1 + i * 8;
      be[off] = (byte) (w >>> 56);
      be[off + 1] = (byte) (w >>> 48);
      be[off + 2] = (byte) (w >>> 40);
      be[off + 3] = (byte) (w >>> 32);
      be[off + 4] = (byte) (w >>> 24);
      be[off + 5] = (byte) (w >>> 16);
      be[off + 6] = (byte) (w >>> 8);
      be[off + 7] = (byte) w;
    }
    return new BigInteger(be);
  }

  private static void verifyTruncLaws(String tag, BigInteger n, BigInteger d,
      BigInteger q, BigInteger r) {
    check(tag + ":truncRecon", q.multiply(d).add(r).equals(n),
        "q*d+r=" + q.multiply(d).add(r) + " n=" + n);
    if (d.signum() == 0) {
      return;
    }
    check(tag + ":truncBound", r.abs().compareTo(d.abs()) < 0,
        "|r|=" + r.abs() + " |d|=" + d.abs());
    check(tag + ":truncSign", r.signum() == 0 || r.signum() == n.signum(),
        "signum r=" + r.signum() + " signum n=" + n.signum());
  }

  private static void verifyFloorLaws(String tag, BigInteger n, BigInteger d,
      BigInteger q, BigInteger m) {
    check(tag + ":floorRecon", q.multiply(d).add(m).equals(n),
        "q*d+m=" + q.multiply(d).add(m) + " n=" + n);
    if (d.signum() == 0) {
      return;
    }
    check(tag + ":floorBound", m.abs().compareTo(d.abs()) < 0,
        "|m|=" + m.abs() + " |d|=" + d.abs());
    check(tag + ":floorSign", m.signum() == 0 || m.signum() == d.signum(),
        "signum m=" + m.signum() + " signum d=" + d.signum());
  }

  private static void verifyDivModPair(
      Fiber f, Con ca, Con cb, BigInteger a, BigInteger b,
      Info isInfo, Info ipInfo, Info inInfo, String tag) {
    if (b.signum() == 0) {
      check(tag + ":quotRemZero", !BigNatOps.integerQuotRem(f, ca, cb, isInfo, ipInfo, inInfo),
          "expected refusal");
      check(tag + ":divModZero", !BigNatOps.integerDivMod(f, ca, cb, isInfo, ipInfo, inInfo),
          "expected refusal");
      check(tag + ":quotRemDirectZero",
          BigNatOps.integerQuotRemDirect(f, ca, cb) == null, "expected null");
      check(tag + ":divModDirectZero",
          BigNatOps.integerDivModDirect(f, ca, cb) == null, "expected null");
      return;
    }
    BigInteger[] tExp = a.divideAndRemainder(b);
    BigInteger[] fExp = refFloor(a, b);

    check(tag + ":quotRem",
        BigNatOps.integerQuotRem(f, ca, cb, isInfo, ipInfo, inInfo)
            && decode((Con) f.r[0], isInfo, ipInfo, inInfo).equals(tExp[0])
            && decode((Con) f.r[1], isInfo, ipInfo, inInfo).equals(tExp[1])
            && isCanonicalShape((Con) f.r[0], isInfo, ipInfo, inInfo)
            && isCanonicalShape((Con) f.r[1], isInfo, ipInfo, inInfo),
        "a=" + a + " b=" + b);
    verifyTruncLaws(tag + ":qr", a, b,
        decode((Con) f.r[0], isInfo, ipInfo, inInfo),
        decode((Con) f.r[1], isInfo, ipInfo, inInfo));

    check(tag + ":divMod",
        BigNatOps.integerDivMod(f, ca, cb, isInfo, ipInfo, inInfo)
            && decode((Con) f.r[0], isInfo, ipInfo, inInfo).equals(fExp[0])
            && decode((Con) f.r[1], isInfo, ipInfo, inInfo).equals(fExp[1])
            && isCanonicalShape((Con) f.r[0], isInfo, ipInfo, inInfo)
            && isCanonicalShape((Con) f.r[1], isInfo, ipInfo, inInfo),
        "a=" + a + " b=" + b);
    verifyFloorLaws(tag + ":dm", a, b,
        decode((Con) f.r[0], isInfo, ipInfo, inInfo),
        decode((Con) f.r[1], isInfo, ipInfo, inInfo));

    UnboxedRet.RetRR dqr = BigNatOps.integerQuotRemDirect(f, ca, cb);
    check(tag + ":quotRemDirect", dqr != null
        && decode((Con) dqr.r0, isInfo, ipInfo, inInfo).equals(tExp[0])
        && decode((Con) dqr.r1, isInfo, ipInfo, inInfo).equals(tExp[1]),
        "dqr mismatch a=" + a + " b=" + b);
    verifyTruncLaws(tag + ":dqr", a, b,
        decode((Con) dqr.r0, isInfo, ipInfo, inInfo),
        decode((Con) dqr.r1, isInfo, ipInfo, inInfo));
    UnboxedRet.RetRR ddm = BigNatOps.integerDivModDirect(f, ca, cb);
    check(tag + ":divModDirect", ddm != null
        && decode((Con) ddm.r0, isInfo, ipInfo, inInfo).equals(fExp[0])
        && decode((Con) ddm.r1, isInfo, ipInfo, inInfo).equals(fExp[1]),
        "ddm mismatch a=" + a + " b=" + b);
    verifyFloorLaws(tag + ":ddm", a, b,
        decode((Con) ddm.r0, isInfo, ipInfo, inInfo),
        decode((Con) ddm.r1, isInfo, ipInfo, inInfo));
  }

  // ---------------------------------------------------------- List part

  private static final Info CONS_INFO = Info.constructor("w34ao-:", 1, new byte[0]);
  private static final Info NIL_INFO = Info.constructor("w34ao-[]", 0, new byte[0]);
  private static final Object NIL_CON = new Con.C0(NIL_INFO);
  private static final Info CHAR_INFO = Info.constructor("w34ao-C#", 1, new byte[0]);
  private static final Object TRUE_CON = new Object();
  private static final Object FALSE_CON = new Object();

  private static Object charList(String s) {
    Object acc = NIL_CON;
    for (int i = s.length() - 1; i >= 0; i--) {
      acc = new Con.R2(CONS_INFO, new Con.W1(CHAR_INFO, (long) s.charAt(i)), acc);
    }
    return acc;
  }

  private static String javaString(Object list) {
    StringBuilder sb = new StringBuilder();
    Object cur = list;
    while (cur instanceof Con.R2 c && c.info == CONS_INFO) {
      Object h = c.r0;
      if (!(h instanceof Con.W1 w) || w.info != CHAR_INFO) {
        throw new AssertionError("non-Char head: " + h);
      }
      sb.append((char) w.w0);
      cur = c.r1;
    }
    if (!(cur instanceof Con.C0)) {
      throw new AssertionError("ragged tail: " + cur);
    }
    return sb.toString();
  }

  private static final class NeverCode extends Code {
    static final NeverCode CODE = new NeverCode();
    static final Info ENTRY = Info.thunk(CODE, 0, "w34ao-never");

    @Override
    public int run(int label, Fiber f) {
      return f.fault("w34ao never-body ran");
    }

    @Override
    public Info info(int label) {
      return ENTRY;
    }
  }

  private static Pap isDigitPap() {
    Info fun = Info.block(
        NeverCode.CODE, 0, Abi.FUNCTION, "GHC.Internal.Unicode.isDigit", 0, 1, 0, 0);
    return Pap.of0(Pap.descriptor("w34ao-isDigit/pap"), fun, 1);
  }

  private static Fiber chargedFiber() {
    Fiber f = new Fiber(Abi.DEFAULT_FUEL, 1 << 20, false);
    AllocationCounterOps.enterNurseryBuffering(f);
    return f;
  }

  private static void checkWlenAcc() {
    Object list = charList("hello");
    Object nil = NIL_CON;
    Fiber f = chargedFiber();
    long before = f.unchargedAllocBytes;
    check("wlen-five",
        ThreadObserveOps.wlenAcc(f, list, 10L, CONS_INFO, NIL_INFO, nil) == ListOps.DONE
            && f.w[0] == 15L,
        "w0=" + f.w[0]);
    check("wlen-charge", f.unchargedAllocBytes == before, "wlenAcc must not charge");
    f = chargedFiber();
    check("wlen-empty",
        ThreadObserveOps.wlenAcc(f, nil, 7L, CONS_INFO, NIL_INFO, nil) == ListOps.DONE
            && f.w[0] == 7L,
        "w0=" + f.w[0]);
  }

  // See Note [Sharing append tails] in ListOps.
  private static void checkAppendSharing() {
    Object xs = charList("a");
    Object ys = charList("b");
    Thunk once = Thunk.singleEntryOfRef1(NeverCode.ENTRY, xs);
    Fiber f = chargedFiber();
    f.r[0] = NIL_CON;
    long fuel = f.fuel;
    long charges = f.unchargedAllocBytes;
    int result = ThreadObserveOps.appendEvaluated(f, xs, once, CONS_INFO, NIL_INFO, NIL_CON);
    if (result == ListOps.DONE) {
      // Two demands on the same returned tail must not read cleared captures.
      Thunk tail = (Thunk) ((Con.R2) f.r[0]).r1;
      tail.enter(f);
      tail.enter(f);
      check("append-shared-tail-captures", f.r[0] == xs,
          "second demand read a cleared single-entry environment");
    }
    check("append-single-entry-declines", result == ListOps.NO_PROGRESS
        && f.r[0] == NIL_CON && f.fuel == fuel && f.unchargedAllocBytes == charges,
        "single-entry tail must keep its updating wrapper");
    Thunk two = Thunk.singleEntryOfRef2(NeverCode.ENTRY, xs, ys);
    check("append-long-single-entry-declines",
        ThreadObserveOps.appendEvaluated(f, charList("abc"), two, CONS_INFO, NIL_INFO,
            NIL_CON) == ListOps.NO_PROGRESS && f.r[0] == NIL_CON && f.fuel == fuel
            && f.unchargedAllocBytes == charges, "long copy exposed a single-entry tail");
    check("append-decline-preserves-environment",
        once.enter(f) == Abi.CONTINUE && f.r[0] == xs,
        "declining append consumed its right operand");

    Fiber g = chargedFiber();
    Thunk lazy = Thunk.ofRef2(NeverCode.ENTRY, xs, ys);
    check("append-lazy-updatable-tail",
        ThreadObserveOps.appendEvaluated(g, xs, lazy, CONS_INFO, NIL_INFO, NIL_CON)
            == ListOps.DONE && ((Con.R2) g.r[0]).r1 == lazy
            && lazy.stateAcquire() == Thunk.UNEVALUATED, "updating tail must stay lazy");
  }

  private static void checkAppend() {
    Object nil = NIL_CON;
    Object xs = charList("ab");
    Object ys = charList("cd");
    Fiber f = chargedFiber();
    long before = f.unchargedAllocBytes;
    check("append-done",
        ThreadObserveOps.appendEvaluated(f, xs, ys, CONS_INFO, NIL_INFO, nil)
            == ListOps.DONE,
        "status");
    check("append-value", javaString(f.r[0]).equals("abcd"), "got=" + javaString(f.r[0]));
    check("append-charge",
        f.unchargedAllocBytes - before == 2L * CONS_INFO.chargeBytes,
        "delta=" + (f.unchargedAllocBytes - before));
    // `[] ++ ys` reuses `ys` identically with zero charge; `xs ++ []` copies
    // the evaluated `xs` spine with exact `|xs| * chargeBytes` parity.
    Object xs2 = charList("ab");
    Fiber g = chargedFiber();
    long gbefore = g.unchargedAllocBytes;
    check("append-nil-left-done",
        ThreadObserveOps.appendEvaluated(g, nil, xs2, CONS_INFO, NIL_INFO, nil)
            == ListOps.DONE,
        "status");
    check("append-nil-left-shape", g.r[0] == xs2, "expected identity reuse");
    check("append-nil-left-charge", g.unchargedAllocBytes == gbefore, "must not charge");
    Fiber h = chargedFiber();
    long hbefore = h.unchargedAllocBytes;
    check("append-nil-right-done",
        ThreadObserveOps.appendEvaluated(h, xs2, nil, CONS_INFO, NIL_INFO, nil)
            == ListOps.DONE,
        "status");
    check("append-nil-right-shape", h.r[0] == xs2, "expected identity reuse");
    check("append-nil-right-charge", h.unchargedAllocBytes == hbefore, "must not charge");
  }

  private static void checkReverse() {
    Object nil = NIL_CON;
    Object xs = charList("abc");
    Fiber f = chargedFiber();
    long before = f.unchargedAllocBytes;
    check("reverse-done",
        ThreadObserveOps.reverseEvaluated(f, xs, CONS_INFO, NIL_INFO, nil) == ListOps.DONE,
        "status");
    check("reverse-value", javaString(f.r[0]).equals("cba"), "got=" + javaString(f.r[0]));
    check("reverse-charge",
        f.unchargedAllocBytes - before == 3L * CONS_INFO.chargeBytes,
        "delta=" + (f.unchargedAllocBytes - before));
    // reverse1: `reverse1 "ab" "XY" == "baXY"`.
    Object acc = charList("XY");
    Fiber g = chargedFiber();
    long gbefore = g.unchargedAllocBytes;
    check("reverse1-done",
        ThreadObserveOps.reverse1Evaluated(g, charList("ab"), acc, CONS_INFO, NIL_INFO, nil)
            == ListOps.DONE,
        "status");
    check("reverse1-value", javaString(g.r[0]).equals("baXY"), "got=" + javaString(g.r[0]));
    check("reverse1-charge",
        g.unchargedAllocBytes - gbefore == 2L * CONS_INFO.chargeBytes,
        "delta=" + (g.unchargedAllocBytes - gbefore));
  }

  private static void checkWspan() {
    Object nil = NIL_CON;
    Pap pred = isDigitPap();
    Object xs = charList("12x");
    Fiber f = chargedFiber();
    long before = f.unchargedAllocBytes;
    check("wspan-done",
        ThreadObserveOps.wspanEvaluated(f, pred, xs, CONS_INFO, NIL_INFO, nil, CHAR_INFO)
            == ListOps.DONE,
        "status");
    check("wspan-prefix", javaString(f.r[0]).equals("12"), "prefix");
    check("wspan-suffix", javaString(f.r[1]).equals("x"), "suffix");
    check("wspan-charge",
        f.unchargedAllocBytes - before == 2L * CONS_INFO.chargeBytes,
        "delta=" + (f.unchargedAllocBytes - before));
    // All-digits to `[]` over clean links reuses the spine with zero charge.
    Object all = charList("123");
    Fiber g = chargedFiber();
    long gbefore = g.unchargedAllocBytes;
    check("wspan-all-done",
        ThreadObserveOps.wspanEvaluated(g, pred, all, CONS_INFO, NIL_INFO, nil, CHAR_INFO)
            == ListOps.DONE,
        "status");
    check("wspan-all-shape", g.r[0] == all && g.r[1] == nil, "identity reuse");
    check("wspan-all-charge", g.unchargedAllocBytes == gbefore, "must not charge");
    // Null `C#` descriptor resolves through the test-explicit cache path.
    Fiber h = chargedFiber();
    check("wspan-explicit-char",
        ThreadObserveOps.wspanEvaluated(h, pred, charList("7"), CONS_INFO, NIL_INFO, nil,
            CHAR_INFO) == ListOps.DONE
            && javaString(h.r[0]).equals("7"),
        "explicit charInfo");
  }

  private static void checkEqString() {
    Object nil = NIL_CON;
    Fiber f = chargedFiber();
    long before = f.unchargedAllocBytes;
    check("eq-true",
        ThreadObserveOps.eqStringEvaluated(f, charList("ab"), charList("ab"),
            CONS_INFO, NIL_INFO, nil, TRUE_CON, FALSE_CON, CHAR_INFO) == ListOps.DONE
            && f.r[0] == TRUE_CON,
        "r0=" + f.r[0]);
    check("eq-false",
        ThreadObserveOps.eqStringEvaluated(f, charList("ab"), charList("ac"),
            CONS_INFO, NIL_INFO, nil, TRUE_CON, FALSE_CON, CHAR_INFO) == ListOps.DONE
            && f.r[0] == FALSE_CON,
        "r0=" + f.r[0]);
    check("eq-empty",
        ThreadObserveOps.eqStringEvaluated(f, nil, nil,
            CONS_INFO, NIL_INFO, nil, TRUE_CON, FALSE_CON, CHAR_INFO) == ListOps.DONE
            && f.r[0] == TRUE_CON,
        "r0=" + f.r[0]);
    check("eq-length",
        ThreadObserveOps.eqStringEvaluated(f, charList("a"), nil,
            CONS_INFO, NIL_INFO, nil, TRUE_CON, FALSE_CON, CHAR_INFO) == ListOps.DONE
            && f.r[0] == FALSE_CON,
        "r0=" + f.r[0]);
    check("eq-charge", f.unchargedAllocBytes == before, "eqString must not charge");
  }

  private static void checkJoinSep(boolean w34qOff) {
    Object nil = NIL_CON;
    Object acc = charList("a");
    Object e1 = charList("bc");
    Object e2 = charList("d");
    Object xs = new Con.R2(CONS_INFO, e1, new Con.R2(CONS_INFO, e2, nil));
    Fiber f = chargedFiber();
    long before = f.unchargedAllocBytes;
    int st = ThreadObserveOps.joinSepEvaluated(f, acc, xs, ",", CONS_INFO, NIL_INFO, nil,
        CHAR_INFO);
    if (w34qOff) {
      check("joinsep-gated", st == ListOps.NO_PROGRESS, "st=" + st);
      return;
    }
    check("joinsep-done", st == ListOps.DONE, "st=" + st);
    check("joinsep-value", javaString(f.r[0]).equals("a,bc,d"), "got=" + javaString(f.r[0]));
    long sepChars = 2L;
    long expected = 6L * CONS_INFO.chargeBytes
        + (CHAR_INFO.isCharLikeCon ? 0L : sepChars * CHAR_INFO.chargeBytes);
    check("joinsep-charge", f.unchargedAllocBytes - before == expected,
        "delta=" + (f.unchargedAllocBytes - before) + " expected=" + expected);
  }

  private static void checkEscapeSink() {
    Object nil = NIL_CON;
    // Identity lane: no rules, `[]` tail, clean links — `xs` itself, zero charge.
    Object xs = charList("ab");
    Fiber f = chargedFiber();
    long before = f.unchargedAllocBytes;
    check("escape-ident-done",
        ThreadObserveOps.charEscapeSinkEvaluated(f, xs, nil, "v1;nil=;",
            CONS_INFO, NIL_INFO, nil, CHAR_INFO) == ListOps.DONE
            && f.r[0] == xs,
        "r0=" + f.r[0]);
    check("escape-ident-charge", f.unchargedAllocBytes == before, "must not charge");
    // Escape lane: `A` (65) expands to two backslashes; `a` passes through.
    Fiber g = chargedFiber();
    long gbefore = g.unchargedAllocBytes;
    check("escape-done",
        ThreadObserveOps.charEscapeSinkEvaluated(g, charList("aA"), nil, "v1;nil=;65=5C5C;",
            CONS_INFO, NIL_INFO, nil, CHAR_INFO) == ListOps.DONE,
        "status");
    check("escape-value", javaString(g.r[0]).equals("a\\\\"), "got=" + javaString(g.r[0]));
    long expected = 3L * CONS_INFO.chargeBytes
        + (CHAR_INFO.isCharLikeCon ? 0L : 2L * CHAR_INFO.chargeBytes);
    check("escape-charge", g.unchargedAllocBytes - gbefore == expected,
        "delta=" + (g.unchargedAllocBytes - gbefore) + " expected=" + expected);
  }

  private static void checkReplacePrefix() {
    Object nil = NIL_CON;
    // Zero-match lane reuses the first cons cell with zero charge.
    Object ds = charList("abcd");
    Object first = ds;
    Fiber f = chargedFiber();
    long before = f.unchargedAllocBytes;
    check("replace-nomatch-done",
        ThreadObserveOps.replacePrefixEvaluated(f, 2L, charList("qq"), charList("ZZ"), ds,
            CONS_INFO, NIL_INFO, nil, CHAR_INFO) == ListOps.DONE
            && f.r[0] == first,
        "r0=" + f.r[0]);
    check("replace-nomatch-charge", f.unchargedAllocBytes == before, "must not charge");
    // Match lane: `bc` -> `ZZ` over `abcd` is `aZZd` with 3 fresh cells.
    Fiber g = chargedFiber();
    long gbefore = g.unchargedAllocBytes;
    check("replace-done",
        ThreadObserveOps.replacePrefixEvaluated(g, 2L, charList("bc"), charList("ZZ"),
            charList("abcd"), CONS_INFO, NIL_INFO, nil, CHAR_INFO) == ListOps.DONE,
        "status");
    check("replace-value", javaString(g.r[0]).equals("aZZd"), "got=" + javaString(g.r[0]));
    check("replace-charge",
        g.unchargedAllocBytes - gbefore == 3L * CONS_INFO.chargeBytes,
        "delta=" + (g.unchargedAllocBytes - gbefore));
  }

  private static void checkMaterializeTmcSlab() {
    Object nil = NIL_CON;
    // Empty accumulator publishes itself with zero charge.
    Fiber f = chargedFiber();
    long before = f.unchargedAllocBytes;
    check("slab-empty-done",
        ThreadObserveOps.materializeTmcSlab(f, nil, CONS_INFO, NIL_INFO, nil)
            == ListOps.DONE
            && f.r[0] == nil,
        "r0=" + f.r[0]);
    check("slab-empty-charge", f.unchargedAllocBytes == before, "must not charge");
    // One element: the prepend fast-path cell is already the exact spine.
    Object one = new Con.R2(CONS_INFO, new Con.W1(CHAR_INFO, (long) 'q'), nil);
    Fiber g = chargedFiber();
    long gbefore = g.unchargedAllocBytes;
    check("slab-one-done",
        ThreadObserveOps.materializeTmcSlab(g, one, CONS_INFO, NIL_INFO, nil)
            == ListOps.DONE
            && g.r[0] == one,
        "r0=" + g.r[0]);
    check("slab-one-charge", g.unchargedAllocBytes == gbefore, "must not charge");
    // Five elements through the worker-private slab chain.
    Object acc = nil;
    String elems = "vwxyz";
    for (int i = 0; i < elems.length(); i++) {
      acc = Con.tmcSlabPrepend(CONS_INFO, new Con.W1(CHAR_INFO, (long) elems.charAt(i)), acc);
    }
    Fiber h = chargedFiber();
    long hbefore = h.unchargedAllocBytes;
    check("slab-done",
        ThreadObserveOps.materializeTmcSlab(h, acc, CONS_INFO, NIL_INFO, nil)
            == ListOps.DONE,
        "status");
    check("slab-value", javaString(h.r[0]).equals("vwxyz"), "got=" + javaString(h.r[0]));
    check("slab-charge",
        h.unchargedAllocBytes - hbefore == 5L * CONS_INFO.chargeBytes,
        "delta=" + (h.unchargedAllocBytes - hbefore));
  }

  private static List<BigInteger> divModMagnitudes() {
    List<BigInteger> mags = new ArrayList<>();
    mags.add(BigInteger.ZERO);
    mags.add(BigInteger.ONE);
    mags.add(BigInteger.TWO);
    // High-bit normalization boundaries and qhat add-back corners per width.
    for (int limbs = 1; limbs <= 5; limbs++) {
      int top = 64 * limbs;
      for (int k : new int[]{top - 1, top}) {
        if (k <= 0) {
          continue;
        }
        BigInteger p = BigInteger.ONE.shiftLeft(k);
        mags.add(p.subtract(BigInteger.ONE));
        mags.add(p);
        mags.add(p.add(BigInteger.ONE));
      }
      // Sparse top limb (e.g. 2^64 + 1, 2^128 + 1) and dense top limb.
      mags.add(BigInteger.ONE.shiftLeft(64 * (limbs - 1)).add(BigInteger.ONE));
      mags.add(fromUnsignedLimbs(denseTop(limbs)));
    }
    // The named qhat corners: (2^128 - 1) / (2^64 + 1) both ways.
    mags.add(fromUnsignedLimbs(-1L, -1L));
    mags.add(fromUnsignedLimbs(1L, 1L));
    mags.add(BigInteger.valueOf(Long.MAX_VALUE));
    mags.add(BigInteger.ONE.shiftLeft(63));
    mags.add(fromUnsignedLimbs(0L, Long.MIN_VALUE));
    mags.add(fromUnsignedLimbs(-1L, Long.MIN_VALUE));
    return mags;
  }

  private static long[] denseTop(int limbs) {
    long[] out = new long[limbs];
    Arrays.fill(out, -1L);
    return out;
  }

  private static void checkDivModExhaustive(
      Fiber f, Info isInfo, Info ipInfo, Info inInfo, List<BigInteger> mags) {
    for (int i = 0; i < mags.size(); i++) {
      for (int j = 0; j < mags.size(); j++) {
        BigInteger m = mags.get(i);
        BigInteger n = mags.get(j);
        for (int sa : new int[]{1, -1}) {
          if (m.signum() == 0 && sa < 0) {
            continue;
          }
          BigInteger a = sa < 0 ? m.negate() : m;
          Con ca = BigNatOps.packInteger(f, a, isInfo, ipInfo, inInfo);
          for (int sb : new int[]{1, -1}) {
            if (n.signum() == 0 && sb < 0) {
              continue;
            }
            BigInteger b = sb < 0 ? n.negate() : n;
            Con cb = BigNatOps.packInteger(f, b, isInfo, ipInfo, inInfo);
            verifyDivModPair(f, ca, cb, a, b, isInfo, ipInfo, inInfo,
                "mag[" + i + "," + j + "]");
          }
        }
      }
    }
  }

  private static void checkDivModFuzz(
      Fiber f, Info isInfo, Info ipInfo, Info inInfo) {
    Random rng = new Random(0x34A0D10DL);
    for (int iter = 0; iter < 400; iter++) {
      int bitsA = 1 + rng.nextInt(320);
      int bitsB = 1 + rng.nextInt(320);
      BigInteger a = new BigInteger(bitsA, rng);
      BigInteger b = new BigInteger(bitsB, rng);
      if (rng.nextBoolean()) {
        a = a.negate();
      }
      if (rng.nextBoolean()) {
        b = b.negate();
      }
      if (b.signum() == 0) {
        b = BigInteger.ONE;
      }
      Con ca = BigNatOps.packInteger(f, a, isInfo, ipInfo, inInfo);
      Con cb = BigNatOps.packInteger(f, b, isInfo, ipInfo, inInfo);
      verifyDivModPair(f, ca, cb, a, b, isInfo, ipInfo, inInfo, "fuzz[" + iter + "]");
    }
  }

  public static void main(String[] args) {
    boolean w34qOff = "true".equalsIgnoreCase(
        System.getProperty("ghcjvm.w34q.disable", "false"));

    Info isInfo = Info.constructor("IS", 1, new byte[]{Abi.REP_WORD});
    Info ipInfo = Info.constructor("IP", 2, new byte[]{Abi.REP_REF});
    Info inInfo = Info.constructor("IN", 3, new byte[]{Abi.REP_REF});
    Fiber f = new Fiber(Abi.DEFAULT_FUEL, 1 << 22, false);

    checkDivModExhaustive(f, isInfo, ipInfo, inInfo, divModMagnitudes());
    checkDivModFuzz(f, isInfo, ipInfo, inInfo);

    checkWlenAcc();
    checkAppendSharing();
    checkAppend();
    checkReverse();
    checkWspan();
    checkEqString();
    checkJoinSep(w34qOff);
    checkEscapeSink();
    checkReplacePrefix();
    checkMaterializeTmcSlab();

    System.out.println("Wave34AOJsonAndDivModSub2xCheck: " + passed + " checks passed");
  }
}
