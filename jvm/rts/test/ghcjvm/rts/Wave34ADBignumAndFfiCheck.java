// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.lang.invoke.MethodType;
import java.math.BigInteger;
import java.nio.charset.StandardCharsets;
import java.util.ArrayList;
import java.util.List;

/**
 * Wave 34AD gate: warm sub-2x fast paths for Bignum ({@code show} /
 * {@code arith} / {@code divmod}) and FFI ({@code unsafe-downcall} /
 * {@code foreignptr-finalize}).
 *
 * <p>Covers the W34AD combined 1-2 limb division ({@link
 * BigNatOps#quotRemMagSmall} plus the need-gated {@code trunc/floor/nat}
 * scalar legs): every pair below is verified differentially against {@link
 * BigInteger} for all six {@code Integer} entries, the three {@code Natural}
 * entries, and the two {@code UnboxedRet} direct paths, including
 * sentinel-T22671 edges ({@code Long.MIN_VALUE}, carry/borrow across
 * {@code Word64} boundaries, negative {@code quotRem} vs {@code divMod}
 * signs, zero, 1-limb/2-limb/3-limb/4-limb/multi-limb Knuth D). The decimal
 * engine behind {@code show} is pinned on 4096-bit shapes, and the {@code
 * Weak} / C-finalizer semantics behind {@code foreignptr-finalize}
 * (promptness, reachability, double-finalize, refusal paths) are pinned
 * without any native library.
 */
public final class Wave34ADBignumAndFfiCheck {
  private Wave34ADBignumAndFfiCheck() {}

  private static int passed = 0;

  private static void check(String label, boolean cond, String detail) {
    if (!cond) {
      throw new AssertionError("FAIL " + label + ": " + detail);
    }
    passed++;
  }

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

  private static BigInteger decodeNatural(Object o, Info nsInfo, Info nbInfo) {
    Con c = BigNatOps.unwrapEvaluatedCon(o);
    if (c instanceof Con.W1 w && c.info == nsInfo) {
      return new BigInteger(Long.toUnsignedString(w.w0));
    }
    if (c instanceof Con.R1 r && c.info == nbInfo && r.r0 instanceof ByteArray ba) {
      return BigNatOps.toBigInteger(ba);
    }
    throw new AssertionError("not a Natural: " + o);
  }

  private static boolean isCanonicalShape(Con c, Info isInfo, Info ipInfo, Info inInfo) {
    if (c.info == isInfo) {
      return c instanceof Con.W1;
    }
    if (c.info != ipInfo && c.info != inInfo) {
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

  private static Con conInteger(Fiber f, BigInteger v, Info isInfo, Info ipInfo, Info inInfo) {
    return BigNatOps.packInteger(f, v, isInfo, ipInfo, inInfo);
  }

  private static Object conNatural(BigInteger v, Info nsInfo, Info nbInfo) {
    if (v.signum() < 0) {
      throw new AssertionError("negative Natural: " + v);
    }
    if (v.bitLength() <= 64) {
      return new Con.W1(nsInfo, v.longValue());
    }
    return new Con.R1(nbInfo, BigNatOps.fromBigInteger(v));
  }

  private static BigInteger[] refFloor(BigInteger a, BigInteger b) {
    BigInteger[] qr = a.divideAndRemainder(b);
    BigInteger q = qr[0];
    BigInteger r = qr[1];
    if (r.signum() != 0 && ((r.signum() < 0) != (b.signum() < 0))) {
      q = q.subtract(BigInteger.ONE);
      r = r.add(b);
    }
    return new BigInteger[] {q, r};
  }

  private static void verifyPair(
      Fiber f, Con ca, Con cb, BigInteger a, BigInteger b,
      Info isInfo, Info ipInfo, Info inInfo, String tag) {
    BigInteger[] tExp = a.divideAndRemainder(b);
    BigInteger[] fExp = refFloor(a, b);

    boolean okQR = BigNatOps.integerQuotRem(f, ca, cb, isInfo, ipInfo, inInfo);
    Con tq = (Con) f.r[0];
    Con tr = (Con) f.r[1];
    check(tag + ":quotRem", okQR
        && decode(tq, isInfo, ipInfo, inInfo).equals(tExp[0])
        && decode(tr, isInfo, ipInfo, inInfo).equals(tExp[1])
        && isCanonicalShape(tq, isInfo, ipInfo, inInfo)
        && isCanonicalShape(tr, isInfo, ipInfo, inInfo),
        "a=" + a + " b=" + b);

    boolean okDM = BigNatOps.integerDivMod(f, ca, cb, isInfo, ipInfo, inInfo);
    Con dq = (Con) f.r[0];
    Con dm = (Con) f.r[1];
    check(tag + ":divMod", okDM
        && decode(dq, isInfo, ipInfo, inInfo).equals(fExp[0])
        && decode(dm, isInfo, ipInfo, inInfo).equals(fExp[1])
        && isCanonicalShape(dq, isInfo, ipInfo, inInfo)
        && isCanonicalShape(dm, isInfo, ipInfo, inInfo),
        "a=" + a + " b=" + b);
    // Reconstruction + remainder bound/sign laws (the integer-divmod checkPair shape).
    check(tag + ":trunc-recon",
        decode(tq, isInfo, ipInfo, inInfo).multiply(b)
            .add(decode(tr, isInfo, ipInfo, inInfo)).equals(a),
        "a=" + a + " b=" + b);
    check(tag + ":floor-recon",
        decode(dq, isInfo, ipInfo, inInfo).multiply(b)
            .add(decode(dm, isInfo, ipInfo, inInfo)).equals(a),
        "a=" + a + " b=" + b);

    boolean okQ = BigNatOps.integerQuot(f, ca, cb, isInfo, ipInfo, inInfo);
    check(tag + ":quot", okQ
        && decode((Con) f.r[0], isInfo, ipInfo, inInfo).equals(tExp[0]),
        "a=" + a + " b=" + b);
    boolean okR = BigNatOps.integerRem(f, ca, cb, isInfo, ipInfo, inInfo);
    check(tag + ":rem", okR
        && decode((Con) f.r[0], isInfo, ipInfo, inInfo).equals(tExp[1]),
        "a=" + a + " b=" + b);
    boolean okD = BigNatOps.integerDiv(f, ca, cb, isInfo, ipInfo, inInfo);
    check(tag + ":div", okD
        && decode((Con) f.r[0], isInfo, ipInfo, inInfo).equals(fExp[0]),
        "a=" + a + " b=" + b);
    boolean okM = BigNatOps.integerMod(f, ca, cb, isInfo, ipInfo, inInfo);
    check(tag + ":mod", okM
        && decode((Con) f.r[0], isInfo, ipInfo, inInfo).equals(fExp[1]),
        "a=" + a + " b=" + b);

    UnboxedRet.RetRR dqr = BigNatOps.integerQuotRemDirect(f, ca, cb);
    check(tag + ":quotRemDirect", dqr != null
        && decode((Con) dqr.r0, isInfo, ipInfo, inInfo).equals(tExp[0])
        && decode((Con) dqr.r1, isInfo, ipInfo, inInfo).equals(tExp[1]),
        "a=" + a + " b=" + b);
    UnboxedRet.RetRR ddm = BigNatOps.integerDivModDirect(f, ca, cb);
    check(tag + ":divModDirect", ddm != null
        && decode((Con) ddm.r0, isInfo, ipInfo, inInfo).equals(fExp[0])
        && decode((Con) ddm.r1, isInfo, ipInfo, inInfo).equals(fExp[1]),
        "a=" + a + " b=" + b);
  }

  private static void verifyNaturalPair(
      Fiber f, Object ca, Object cb, BigInteger a, BigInteger b,
      Info nsInfo, Info nbInfo, String tag) {
    BigInteger[] exp = a.divideAndRemainder(b);
    boolean okQ = BigNatOps.naturalQuot(f, ca, cb, nsInfo, nbInfo);
    check(tag + ":natQuot", okQ && decodeNatural(f.r[0], nsInfo, nbInfo).equals(exp[0]),
        "a=" + a + " b=" + b);
    boolean okR = BigNatOps.naturalRem(f, ca, cb, nsInfo, nbInfo);
    check(tag + ":natRem", okR && decodeNatural(f.r[0], nsInfo, nbInfo).equals(exp[1]),
        "a=" + a + " b=" + b);
    boolean okQR = BigNatOps.naturalQuotRem(f, ca, cb, nsInfo, nbInfo);
    check(tag + ":natQuotRem", okQR
        && decodeNatural(f.r[0], nsInfo, nbInfo).equals(exp[0])
        && decodeNatural(f.r[1], nsInfo, nbInfo).equals(exp[1]),
        "a=" + a + " b=" + b);
  }

  public static void main(String[] args) {
    Info isInfo = Info.constructor("IS", 1, new byte[] {Abi.REP_WORD});
    Info ipInfo = Info.constructor("IP", 2, new byte[] {Abi.REP_REF});
    Info inInfo = Info.constructor("IN", 3, new byte[] {Abi.REP_REF});
    Info nsInfo = Info.constructor("NS", 1, new byte[] {Abi.REP_WORD});
    Info nbInfo = Info.constructor("NB", 2, new byte[] {Abi.REP_REF});
    Fiber f = new Fiber(Abi.DEFAULT_FUEL, 1 << 22, false);

    // A. Exhaustive 1-2 limb combined-division differential: adversarial
    // magnitudes (Word64 carry/borrow boundaries, 2^32/2^64/2^128 edges)
    // across all four sign combinations.
    BigInteger[] mags = {
      BigInteger.ONE,
      BigInteger.valueOf(2L),
      BigInteger.valueOf(0xFFFFFFFFL),
      BigInteger.ONE.shiftLeft(32),
      BigInteger.ONE.shiftLeft(32).subtract(BigInteger.ONE),
      BigInteger.ONE.shiftLeft(64).subtract(BigInteger.ONE),
      BigInteger.ONE.shiftLeft(64),
      BigInteger.ONE.shiftLeft(64).add(BigInteger.ONE),
      BigInteger.ONE.shiftLeft(65).subtract(BigInteger.ONE),
      BigInteger.ONE.shiftLeft(100).add(BigInteger.valueOf(12345L)),
      BigInteger.ONE.shiftLeft(127),
      BigInteger.ONE.shiftLeft(128).subtract(BigInteger.ONE),
      new BigInteger("2654435761"),
      new BigInteger("1013904223"),
    };
    int[] signs = {1, -1};
    for (BigInteger ma : mags) {
      for (BigInteger mb : mags) {
        for (int sa : signs) {
          for (int sb : signs) {
            BigInteger a = sa > 0 ? ma : ma.negate();
            BigInteger b = sb > 0 ? mb : mb.negate();
            Con ca = conInteger(f, a, isInfo, ipInfo, inInfo);
            Con cb = conInteger(f, b, isInfo, ipInfo, inInfo);
            verifyPair(f, ca, cb, a, b, isInfo, ipInfo, inInfo,
                "pair:" + ma.toString(16) + "x" + mb.toString(16) + ":" + sa + sb);
          }
        }
      }
    }

    // B. Multi-limb div (3/4/5/8/64 limbs, modulus-like shapes, mixed signs):
    // the arith 2^bits-159 shape plus Knuth D coverage.
    BigInteger mod4096 = BigInteger.ONE.shiftLeft(4096).subtract(BigInteger.valueOf(159L));
    BigInteger showBase = BigInteger.ONE.shiftLeft(4096).add(BigInteger.valueOf(83617L));
    BigInteger[] wide = {
      BigInteger.ONE.shiftLeft(192).add(BigInteger.ONE),
      BigInteger.ONE.shiftLeft(192).subtract(BigInteger.ONE),
      BigInteger.ONE.shiftLeft(200).add(new BigInteger("987654321")),
      BigInteger.ONE.shiftLeft(256).subtract(BigInteger.ONE),
      BigInteger.ONE.shiftLeft(320).add(BigInteger.ONE.shiftLeft(77)),
      BigInteger.ONE.shiftLeft(512).subtract(new BigInteger("123456789")),
      mod4096,
      mod4096.subtract(BigInteger.ONE),
      showBase,
      showBase.multiply(BigInteger.valueOf(3L)).add(BigInteger.ONE),
      mod4096.subtract(BigInteger.ONE).multiply(mod4096.subtract(BigInteger.ONE)),
    };
    for (int i = 0; i < wide.length; i++) {
      for (int j = 0; j < wide.length; j++) {
        BigInteger a = (i & 1) == 0 ? wide[i] : wide[i].negate();
        BigInteger b = (j & 1) == 0 ? wide[j] : wide[j].negate();
        Con ca = conInteger(f, a, isInfo, ipInfo, inInfo);
        Con cb = conInteger(f, b, isInfo, ipInfo, inInfo);
        verifyPair(f, ca, cb, a, b, isInfo, ipInfo, inInfo, "wide:" + i + "x" + j);
      }
    }

    // C. Sentinel edges: MIN_VALUE family, zero, refusal, sign laws.
    BigInteger minV = BigInteger.valueOf(Long.MIN_VALUE);
    BigInteger maxV = BigInteger.valueOf(Long.MAX_VALUE);
    verifyPair(f, conInteger(f, minV, isInfo, ipInfo, inInfo),
        conInteger(f, BigInteger.valueOf(-1L), isInfo, ipInfo, inInfo),
        minV, BigInteger.valueOf(-1L), isInfo, ipInfo, inInfo, "minV/-1");
    verifyPair(f, conInteger(f, minV, isInfo, ipInfo, inInfo),
        conInteger(f, BigInteger.valueOf(3L), isInfo, ipInfo, inInfo),
        minV, BigInteger.valueOf(3L), isInfo, ipInfo, inInfo, "minV/3");
    verifyPair(f, conInteger(f, maxV, isInfo, ipInfo, inInfo),
        conInteger(f, minV, isInfo, ipInfo, inInfo),
        maxV, minV, isInfo, ipInfo, inInfo, "maxV/minV");
    verifyPair(f, conInteger(f, BigInteger.valueOf(-7L), isInfo, ipInfo, inInfo),
        conInteger(f, BigInteger.valueOf(3L), isInfo, ipInfo, inInfo),
        BigInteger.valueOf(-7L), BigInteger.valueOf(3L), isInfo, ipInfo, inInfo, "neg-quotRem-sign");
    verifyPair(f, conInteger(f, BigInteger.valueOf(7L), isInfo, ipInfo, inInfo),
        conInteger(f, BigInteger.valueOf(-3L), isInfo, ipInfo, inInfo),
        BigInteger.valueOf(7L), BigInteger.valueOf(-3L), isInfo, ipInfo, inInfo, "neg-divMod-sign");
    // Zero dividend pairs (q = 0, r = 0/magnitude identity).
    verifyPair(f, conInteger(f, BigInteger.ZERO, isInfo, ipInfo, inInfo),
        conInteger(f, new BigInteger("123456789"), isInfo, ipInfo, inInfo),
        BigInteger.ZERO, new BigInteger("123456789"), isInfo, ipInfo, inInfo, "zero/pos");
    // Divide-by-zero refuses on every entry (registers untouched contract).
    Con seven = conInteger(f, BigInteger.valueOf(7L), isInfo, ipInfo, inInfo);
    Con zero = conInteger(f, BigInteger.ZERO, isInfo, ipInfo, inInfo);
    check("divZero:quotRem", !BigNatOps.integerQuotRem(f, seven, zero, isInfo, ipInfo, inInfo), "refused");
    check("divZero:divMod", !BigNatOps.integerDivMod(f, seven, zero, isInfo, ipInfo, inInfo), "refused");
    check("divZero:quot", !BigNatOps.integerQuot(f, seven, zero, isInfo, ipInfo, inInfo), "refused");
    check("divZero:rem", !BigNatOps.integerRem(f, seven, zero, isInfo, ipInfo, inInfo), "refused");
    check("divZero:div", !BigNatOps.integerDiv(f, seven, zero, isInfo, ipInfo, inInfo), "refused");
    check("divZero:mod", !BigNatOps.integerMod(f, seven, zero, isInfo, ipInfo, inInfo), "refused");
    check("divZero:directQR", BigNatOps.integerQuotRemDirect(f, seven, zero) == null, "declined");
    check("divZero:directDM", BigNatOps.integerDivModDirect(f, seven, zero) == null, "declined");
    check("divZero:natQuot", !BigNatOps.naturalQuot(f,
        conNatural(BigInteger.valueOf(7L), nsInfo, nbInfo),
        conNatural(BigInteger.ZERO, nsInfo, nbInfo), nsInfo, nbInfo), "refused");

    // D. Natural legs over 1-3 limb magnitudes (natKnuthScalarCon need gating).
    BigInteger[] nmags = {
      BigInteger.ONE,
      BigInteger.valueOf(0xFFFFFFFFL),
      BigInteger.ONE.shiftLeft(64).subtract(BigInteger.ONE),
      BigInteger.ONE.shiftLeft(64),
      BigInteger.ONE.shiftLeft(65).add(BigInteger.ONE),
      BigInteger.ONE.shiftLeft(100).subtract(BigInteger.ONE),
      BigInteger.ONE.shiftLeft(128).subtract(BigInteger.ONE),
      BigInteger.ONE.shiftLeft(129).add(BigInteger.valueOf(7L)),
    };
    for (BigInteger na : nmags) {
      for (BigInteger nb : nmags) {
        verifyNaturalPair(f, conNatural(na, nsInfo, nbInfo), conNatural(nb, nsInfo, nbInfo),
            na, nb, nsInfo, nbInfo, "nat:" + na.bitLength() + "x" + nb.bitLength());
      }
    }

    // E. Show decimal engine on 4096-bit shapes (the show benchmark fold).
    BigInteger[] showVals = {
      BigInteger.ZERO,
      BigInteger.valueOf(5L),
      BigInteger.valueOf(-5L),
      minV,
      BigInteger.ONE.shiftLeft(64),
      showBase,
      showBase.negate(),
      BigInteger.ONE.shiftLeft(4096).subtract(BigInteger.valueOf(159L)),
      BigInteger.ONE.shiftLeft(1048576 / 1024),
    };
    for (BigInteger v : showVals) {
      String tag = "show:" + v.bitLength() + (v.signum() < 0 ? "n" : "p");
      Con c = conInteger(f, v, isInfo, ipInfo, inInfo);
      byte[] bytes = BigNatOps.integerToStringBytes(c);
      String got = new String(bytes, StandardCharsets.US_ASCII);
      check(tag, got.equals(v.toString()), "got=" + got + " exp=" + v);
      // Fold checksum identical to the showKernel digit fold.
      long fold = 0L;
      for (int i = 0; i < got.length(); i++) {
        fold += got.charAt(i) - '0';
      }
      long ref = 0L;
      String s = v.toString();
      for (int i = 0; i < s.length(); i++) {
        ref += s.charAt(i) - '0';
      }
      check(tag + ":fold", fold == ref, "fold=" + fold + " ref=" + ref);
    }

    // F. Weak / C-finalizer semantics behind foreignptr-finalize.
    int baseSize = Weak.registrySize();
    Con.W1 wkey = new Con.W1(isInfo, 42L);
    ByteArray wval = ByteArray.wrapWords(new long[] {1L, 2L}, 16);
    int mkSt = Weak.mkNoFinalizer(f, wkey, wval);
    check("weak:mk", mkSt == Abi.RETURN && f.r[0] instanceof Weak, "st=" + mkSt);
    Weak w = (Weak) f.r[0];
    check("weak:registry+1", Weak.registrySize() == baseSize + 1,
        "size=" + Weak.registrySize() + " base=" + baseSize);
    check("weak:noCFin", !w.hasAnyFinalizer(), "pure no-finalizer weak carries no deque");
    int deRefSt = Weak.deRef(f, w);
    check("weak:deRefLive", deRefSt == Abi.RETURN && f.w[0] == 1L && f.r[0] == wval,
        "st=" + deRefSt);
    int finSt = Weak.finalizeExplicit(f, w);
    check("weak:finalize", finSt == Abi.RETURN && f.w[0] == 0L && f.r[0] == Weak.DUMMY,
        "st=" + finSt);
    check("weak:promptUnlink", Weak.registrySize() == baseSize,
        "size=" + Weak.registrySize() + " base=" + baseSize);
    int finAgain = Weak.finalizeExplicit(f, w);
    check("weak:finalizeIdem", finAgain == Abi.RETURN && f.w[0] == 0L && f.r[0] == Weak.DUMMY,
        "st=" + finAgain);
    int deRefDead = Weak.deRef(f, w);
    check("weak:deRefDead", deRefDead == Abi.RETURN && f.w[0] == 0L && f.r[0] == Weak.DUMMY,
        "st=" + deRefDead);
    // addC with an unknown PURE function address refuses (no C call).
    Addr fp = Addr.pure(0x1234L);
    Addr ptr = Addr.pure(0L);
    Addr env = Addr.pure(0L);
    int addSt = Weak.addC(f, fp, ptr, 1L, env, w);
    check("weak:addCRefused", addSt == Abi.FAULT, "st=" + addSt);
    int deRefNonWeak = Weak.deRef(f, seven);
    check("weak:deRefNonWeak", deRefNonWeak == Abi.FAULT, "st=" + deRefNonWeak);

    // G. FFI downcall bootstrap shape classification (pure logic, no native lib).
    check("ffi:scalar-1", "scalar-1".equals(FfiDowncallBootstrap.adapterShapeForTest(
        MethodType.methodType(int.class, int.class))), "int->int");
    check("ffi:scalar-2", "scalar-2".equals(FfiDowncallBootstrap.adapterShapeForTest(
        MethodType.methodType(long.class, long.class, long.class))), "ll->l");
    check("ffi:boxed", "boxed".equals(FfiDowncallBootstrap.adapterShapeForTest(
        MethodType.methodType(Object.class, Object.class))), "obj->obj");
    check("ffi:voidRet", "scalar-1".equals(FfiDowncallBootstrap.adapterShapeForTest(
        MethodType.methodType(void.class, long.class))), "l->void");

    // H. Deterministic integer-divmod workload sample (seeded pairs around
    // powers of two, both quotRem and divMod with reconstruction + laws).
    long lcg = 0x9E3779B97F4A7C15L;
    List<BigInteger[]> pairs = new ArrayList<>();
    for (int i = 0; i < 64; i++) {
      lcg = lcg * 6364136223846793005L + 1442695040888963407L;
      int k = 1 + (i % 256);
      BigInteger mag = BigInteger.ONE.shiftLeft(k);
      BigInteger span = mag.shiftLeft(1).add(BigInteger.ONE);
      BigInteger n = new BigInteger(span.bitLength(), new java.util.Random(i))
          .mod(span).subtract(mag);
      BigInteger d = new BigInteger(span.bitLength(), new java.util.Random(i * 3 + 1))
          .mod(span).subtract(mag);
      if (d.signum() == 0) {
        d = BigInteger.ONE;
      }
      pairs.add(new BigInteger[] {n, d});
    }
    BigInteger accQ = BigInteger.ZERO;
    BigInteger accR = BigInteger.ZERO;
    for (BigInteger[] p : pairs) {
      Con ca = conInteger(f, p[0], isInfo, ipInfo, inInfo);
      Con cb = conInteger(f, p[1], isInfo, ipInfo, inInfo);
      boolean okQR = BigNatOps.integerQuotRem(f, ca, cb, isInfo, ipInfo, inInfo);
      BigInteger q = decode((Con) f.r[0], isInfo, ipInfo, inInfo);
      BigInteger r = decode((Con) f.r[1], isInfo, ipInfo, inInfo);
      boolean okDM = BigNatOps.integerDivMod(f, ca, cb, isInfo, ipInfo, inInfo);
      BigInteger q2 = decode((Con) f.r[0], isInfo, ipInfo, inInfo);
      BigInteger m = decode((Con) f.r[1], isInfo, ipInfo, inInfo);
      BigInteger[] tExp = p[0].divideAndRemainder(p[1]);
      BigInteger[] fExp = refFloor(p[0], p[1]);
      check("divmodwork", okQR && okDM
          && q.equals(tExp[0]) && r.equals(tExp[1])
          && q2.equals(fExp[0]) && m.equals(fExp[1])
          && q.multiply(p[1]).add(r).equals(p[0])
          && q2.multiply(p[1]).add(m).equals(p[0])
          && (m.signum() == 0 || m.abs().compareTo(p[1].abs()) < 0)
          && (r.signum() == 0 || r.abs().compareTo(p[1].abs()) < 0),
          "n=" + p[0] + " d=" + p[1]);
      accQ = accQ.add(q).add(q2);
      accR = accR.add(r).add(m);
    }
    check("divmodwork:nontrivial", !accQ.equals(BigInteger.ZERO) || !accR.equals(BigInteger.ZERO),
        "workload folded to zero");

    System.out.println("Wave34ADBignumAndFfiCheck: " + passed + " checks passed");
  }
}
