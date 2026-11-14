// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.lang.reflect.Field;
import java.math.BigInteger;
import java.util.Arrays;

/**
 * Wave 20-1 checks: zero-volatile {@code ByteArray} word fast path, direct
 * {@code ba.words[]} {@code BigNatOps}, zero-copy {@code pack()}, $O(1)$
 * {@code integerMod}, $2^n$ shift, unrolled {@code quotRemMag} + Toom-3, large
 * {@code show}, {@code integerFromInt}, IS bitwise/mod speculation semantics,
 * speculative loop accumulators, and ASCII show consumer fusion.
 *
 * <p>Run: {@code java --enable-native-access=ALL-UNNAMED -cp <rts>:<rts-test>
 * ghcjvm.rts.Wave20ByteArrayAndBigNatCheck}. Any failure throws.
 */
public final class Wave20ByteArrayAndBigNatCheck {
  private Wave20ByteArrayAndBigNatCheck() {}

  private static int checks;

  private static void check(String name, boolean ok) {
    if (!ok) {
      throw new AssertionError("Wave20ByteArrayAndBigNatCheck: " + name);
    }
    checks++;
    System.out.println("ok wave20 " + name);
  }

  private static Fiber fiber() {
    return new Fiber(1000, 1000, false);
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

  private static final Info INFO_IS =
      linkedInfo("IS", 1, new byte[] {Abi.REP_INT}, new String[] {"int"});
  private static final Info INFO_IP =
      linkedInfo("IP", 2, new byte[] {Abi.REP_REF}, new String[] {"unlifted"});
  private static final Info INFO_IN =
      linkedInfo("IN", 3, new byte[] {Abi.REP_REF}, new String[] {"unlifted"});
  private static final Info INFO_CONS = linkedInfo(":", 2,
      new byte[] {Abi.REP_REF, Abi.REP_REF}, new String[] {"lifted", "lifted"});
  private static final Info INFO_CHAR = linkedInfo("GHC.Internal.Types.C#", 1,
      new byte[] {Abi.REP_WORD}, new String[] {"word"});

  private static Object conInteger(BigInteger v) {
    if (v.bitLength() <= 63) {
      return new Con.W1(INFO_IS, v.longValue());
    }
    if (v.signum() > 0) {
      return new Con.R1(INFO_IP, BigNatOps.fromBigInteger(v));
    }
    return new Con.R1(INFO_IN, BigNatOps.fromBigInteger(v.negate()));
  }

  private static BigInteger integerOf(Object c) {
    Con k = BigNatOps.unwrapEvaluatedCon(c);
    if (k instanceof Con.W1 w) {
      return BigInteger.valueOf(w.w0);
    }
    Con.R1 r = (Con.R1) k;
    BigInteger mag = BigNatOps.toBigInteger((ByteArray) r.r0);
    return k.info == INFO_IN ? mag.negate() : mag;
  }

  private static String listToString(Object list, Object tail) {
    StringBuilder sb = new StringBuilder();
    Object cur = list;
    int guard = 0;
    while (cur != tail) {
      Con.R2 cell = (Con.R2) cur;
      sb.append((char) ((Con.W1) cell.r0).w0);
      cur = cell.r1;
      if (++guard > 50_000_000) {
        throw new AssertionError("spine cycle");
      }
    }
    return sb.toString();
  }

  public static void main(String[] args) throws Throwable {
    RtsSwitchPoints.resetForTests();
    byteArrayWordsLane();
    countedLoopHoist();
    limbsDirectAndPackZeroCopy();
    integerModFastPath();
    pow2FastPath();
    integerFromIntPath();
    isBitwiseModSemantics();
    quotRemUnrolledAndToom3();
    largeShowRouting();
    showFusion();
    speculativeLoop();
    System.out.println("wave20-bytearray-bignat " + checks);
  }

  private static void byteArrayWordsLane() throws Throwable {
    ByteArray ba = new ByteArray(64);
    // Scalar fill via words[] lane; exercises 8/16/32/64 + float/double.
    for (int i = 0; i < 64; i++) {
      ba.writeInt8(i, (byte) (i * 3 + 1));
    }
    long sum = 0;
    for (int i = 0; i < 64; i++) {
      sum += ba.readInt8(i);
    }
    check("words-i8-roundtrip", sum != 0);
    for (int i = 0; i < 32; i++) {
      ba.writeInt16(2 * i, (short) (i * 257 + 5));
    }
    boolean ok16 = true;
    for (int i = 0; i < 32; i++) {
      ok16 &= ba.readInt16(2 * i) == (short) (i * 257 + 5);
    }
    check("words-i16-roundtrip", ok16);
    // Aligned lanes plus unaligned/straddling spot checks on fresh arrays.
    for (int i = 0; i < 16; i++) {
      ba.writeInt32(4 * i, 0x12345678 + i);
    }
    boolean ok32 = true;
    for (int i = 0; i < 16; i++) {
      ok32 &= ba.readInt32(4 * i) == 0x12345678 + i;
    }
    check("words-i32-aligned", ok32);
    boolean ok32u = true;
    for (int off : new int[] {1, 3, 5, 7, 9, 13, 29, 45, 59}) {
      ByteArray tmp = new ByteArray(64);
      tmp.writeInt32(off, 0x12345678 + off);
      ok32u &= tmp.readInt32(off) == 0x12345678 + off;
    }
    check("words-i32-unaligned", ok32u);
    for (int i = 0; i < 8; i++) {
      ba.writeInt64(i * 8, 0x0102030405060708L + i);
    }
    boolean ok64 = true;
    for (int i = 0; i < 8; i++) {
      ok64 &= ba.readInt64(i * 8) == 0x0102030405060708L + i;
    }
    check("words-i64-aligned", ok64);
    ba.writeInt64(3, 0xAABBCCDDEEFF0011L);
    check("words-i64-unaligned", ba.readInt64(3) == 0xAABBCCDDEEFF0011L);
    ba.writeFloat(0, 1.5f);
    ba.writeDouble(8, -2.25);
    check("words-float-double", ba.readFloat(0) == 1.5f && ba.readDouble(8) == -2.25);
    // setRange via words[] fill.
    ba.setRange(0, 64, (byte) 0x5A);
    boolean fillOk = true;
    for (int i = 0; i < 64; i++) {
      fillOk &= ba.readInt8(i) == (byte) 0x5A;
    }
    check("words-setRange", fillOk);
    ba.setRange(3, 10, (byte) 0x7E);
    check("words-setRange-edge",
        ba.readInt8(2) == (byte) 0x5A && ba.readInt8(3) == (byte) 0x7E
            && ba.readInt8(12) == (byte) 0x7E && ba.readInt8(13) == (byte) 0x5A);
    // elemIndex via words[] SWAR.
    ba.setRange(0, 64, (byte) 0);
    ba.writeInt8(37, (byte) 0x7F);
    check("words-elemIndex", ba.elemIndex(0, 64, (byte) 0x7F) == 37 - 0);
    check("words-elemIndex-miss", ba.elemIndex(0, 37, (byte) 0x7F) == -1);
    // Pin stays null after scalar loop: heapView lazily allocated only.
    Field pin = ByteArray.class.getDeclaredField("pin");
    pin.setAccessible(true);
    check("words-pin-virgin", pin.get(ba) == null);
    check("words-not-pinned", !ba.isPinnedPlain());
    check("words-singlecap-gate", RtsSwitchPoints.isSingleCapabilityAndNoPinOrShrink());
  }

  private static void countedLoopHoist() {
    ByteArray ba = new ByteArray(32);
    for (int i = 0; i < 32; i++) {
      ba.writeInt8(i, (byte) i);
    }
    ByteArray.CountedLoopView v = ByteArray.countedLoopView(ba);
    check("hoist-unpinned", v.unpinned && v.length == 32 && v.words != null);
    check("hoist-singlecap", ByteArray.countedLoopSingleCap(v));
    check("hoist-words", ByteArray.countedLoopWords(ba, v) != null);
    // Hoisted scan matches scalar reads.
    long acc = 0;
    long[] w = ByteArray.countedLoopWords(ba, v);
    for (int i = 0; i < v.length; i++) {
      acc += (w[i >>> 3] >>> ((i & 7) << 3)) & 0xFFL;
    }
    long want = 0;
    for (int i = 0; i < 32; i++) {
      want += i;
    }
    check("hoist-scan", acc == want);
  }

  private static void limbsDirectAndPackZeroCopy() throws Throwable {
    long[] mag = new long[] {1L, 2L, 0xFFFFFFFFFFFFFFFFL, 4L};
    ByteArray packed = BigNatOps.pack(mag, mag.length);
    check("pack-shape", packed.length() == 32);
    long[] limbs = BigNatOps.limbsOf(packed);
    check("limbs-direct-value", Arrays.equals(limbs, mag));
    // Zero-copy: exact-size input array is wrapped, not recopied.
    long[] trimmed = new long[] {9L, 8L, 7L};
    ByteArray w = BigNatOps.pack(trimmed, 3);
    Field wf = ByteArray.class.getDeclaredField("words");
    wf.setAccessible(true);
    check("pack-zero-copy", wf.get(w) == trimmed);
    // Trimming copy path.
    long[] padded = new long[] {5L, 6L, 0L, 0L};
    ByteArray t = BigNatOps.pack(padded, 4);
    check("pack-trim", t.length() == 16 && t.readInt64(0) == 5L && t.readInt64(8) == 6L);
    check("pack-zero", BigNatOps.pack(new long[] {0L, 0L}, 2).length() == 0);
  }

  private static void integerModFastPath() {
    // 0 <= a < m with canonical limb counts: a(2 limbs) < m(3 limbs).
    BigInteger a = BigInteger.ONE.shiftLeft(65).add(BigInteger.valueOf(12345));
    BigInteger m = BigInteger.ONE.shiftLeft(130).add(BigInteger.valueOf(7));
    Object ca = conInteger(a);
    Object cm = conInteger(m);
    Fiber f = fiber();
    check("mod-fast-fires", BigNatOps.integerMod(f, ca, cm, INFO_IS, INFO_IP, INFO_IN));
    check("mod-fast-identity", f.r[0] == ca);
    check("mod-fast-value", integerOf(f.r[0]).equals(a.mod(m)));
    // Equal limb count, top limb unsigned less.
    BigInteger a2 = BigInteger.ONE.shiftLeft(128).add(BigInteger.ONE);
    BigInteger m2 = BigInteger.ONE.shiftLeft(128).add(BigInteger.valueOf(2).shiftLeft(64));
    Object ca2 = conInteger(a2);
    Object cm2 = conInteger(m2);
    Fiber f2 = fiber();
    check("mod-fast-top-fires", BigNatOps.integerMod(f2, ca2, cm2, INFO_IS, INFO_IP, INFO_IN));
    check("mod-fast-top-identity", f2.r[0] == ca2);
    // rem + quotRem/divMod O(1) legs.
    Fiber fr = fiber();
    check("rem-fast-fires", BigNatOps.integerRem(fr, ca, cm, INFO_IS, INFO_IP, INFO_IN));
    check("rem-fast-value", integerOf(fr.r[0]).equals(a));
    Fiber fq = fiber();
    check("quotrem-fast-fires",
        BigNatOps.integerQuotRem(fq, ca, cm, INFO_IS, INFO_IP, INFO_IN));
    check("quotrem-fast-r", integerOf(fq.r[1]).equals(a));
    check("quotrem-fast-q", integerOf(fq.r[0]).equals(BigInteger.ZERO));
    Fiber fd = fiber();
    check("divmod-fast-fires",
        BigNatOps.integerDivMod(fd, ca, cm, INFO_IS, INFO_IP, INFO_IN));
    check("divmod-fast-r", integerOf(fd.r[1]).equals(a));
  }

  private static void pow2FastPath() {
    Fiber f = fiber();
    check("pow2-62-IS", ((Con.W1) BigNatOps.pow2Integer(f, 2L, 61L, INFO_IS, INFO_IP)).w0 == (1L << 61));
    Con big = BigNatOps.pow2Integer(f, 2L, 130L, INFO_IS, INFO_IP);
    check("pow2-130-shape", big instanceof Con.R1);
    ByteArray ba = (ByteArray) ((Con.R1) big).r0;
    check("pow2-130-value", BigNatOps.toBigInteger(ba).equals(BigInteger.ONE.shiftLeft(130)));
    ByteArray bn = BigNatOps.pow2BigNat(200L);
    check("pow2-bignat", BigNatOps.toBigInteger(bn).equals(BigInteger.ONE.shiftLeft(200)));
    check("pow2-bad", BigNatOps.pow2Integer(f, 3L, 10L, INFO_IS, INFO_IP) == null);
  }

  private static void integerFromIntPath() {
    Fiber f = fiber();
    check("fromInt-fires", BigNatOps.integerFromInt(f, -42L, INFO_IS, INFO_IP));
    check("fromInt-value", ((Con.W1) f.r[0]).w0 == -42L);
    Fiber g = fiber();
    check("fromInt3-fires", BigNatOps.integerFromInt(g, Long.MIN_VALUE, INFO_IS, INFO_IP, INFO_IN));
    check("fromInt3-value", ((Con.W1) g.r[0]).w0 == Long.MIN_VALUE);
  }

  private static void isBitwiseModSemantics() {
    long[] pairs = new long[] {0L, 1L, -1L, 0x123456789ABCDEFL, Long.MIN_VALUE, Long.MAX_VALUE};
    for (long x : pairs) {
      for (long y : new long[] {1L, -1L, 7L, Long.MAX_VALUE}) {
        Object cx = conInteger(BigInteger.valueOf(x));
        Object cy = conInteger(BigInteger.valueOf(y));
        Fiber f = fiber();
        check("and-" + x + "-" + y,
            BigNatOps.integerAnd(f, cx, cy, INFO_IS, INFO_IP, INFO_IN)
                && integerOf(f.r[0]).equals(BigInteger.valueOf(x).and(BigInteger.valueOf(y))));
        Fiber g = fiber();
        check("or-" + x + "-" + y,
            BigNatOps.integerOr(g, cx, cy, INFO_IS, INFO_IP, INFO_IN)
                && integerOf(g.r[0]).equals(BigInteger.valueOf(x).or(BigInteger.valueOf(y))));
        Fiber h = fiber();
        check("xor-" + x + "-" + y,
            BigNatOps.integerXor(h, cx, cy, INFO_IS, INFO_IP, INFO_IN)
                && integerOf(h.r[0]).equals(BigInteger.valueOf(x).xor(BigInteger.valueOf(y))));
        if (y != 0L) {
          Fiber fm = fiber();
          BigInteger bx = BigInteger.valueOf(x);
          BigInteger by = BigInteger.valueOf(y);
          BigInteger q = bx.divideAndRemainder(by)[1];
          BigInteger mod = q.signum() != 0 && ((q.signum() < 0) != (by.signum() < 0))
              ? q.add(by) : q;
          check("mod-" + x + "-" + y,
              BigNatOps.integerMod(fm, cx, cy, INFO_IS, INFO_IP, INFO_IN)
                  && integerOf(fm.r[0]).equals(mod));
          Fiber fr = fiber();
          check("rem-" + x + "-" + y,
              BigNatOps.integerRem(fr, cx, cy, INFO_IS, INFO_IP, INFO_IN)
                  && integerOf(fr.r[0]).equals(bx.remainder(by)));
        }
      }
    }
  }

  private static void quotRemUnrolledAndToom3() {
    java.util.Random rnd = new java.util.Random(0xC0FFEE);
    // Medium-large multiply: Karatsuba window (40 limbs) + Toom-3 window (70 limbs).
    for (int n : new int[] {40, 70, 100}) {
      long[] a = new long[n];
      long[] b = new long[n];
      for (int i = 0; i < n; i++) {
        a[i] = rnd.nextLong();
        b[i] = rnd.nextLong();
      }
      a[n - 1] |= Long.MIN_VALUE;
      b[n - 1] |= 1L;
      long[] got = BigNatOps.mulLimbs(a, n, b, n);
      BigInteger want = limbsToBig(a, n).multiply(limbsToBig(b, n));
      check("mul-toom3-" + n, limbsToBig(got, got.length).equals(want));
    }
    // quotRemMag unrolled 4x parity vs BigInteger.
    for (int t = 0; t < 8; t++) {
      int un = 5 + rnd.nextInt(20);
      int vn = 2 + rnd.nextInt(un - 1);
      long[] u = new long[un];
      long[] v = new long[vn];
      for (int i = 0; i < un; i++) {
        u[i] = rnd.nextLong();
      }
      for (int i = 0; i < vn; i++) {
        v[i] = rnd.nextLong();
      }
      u[un - 1] |= Long.MIN_VALUE;
      v[vn - 1] |= Long.MIN_VALUE;
      if (limbsToBig(v, vn).signum() == 0) {
        v[0] = 1L;
      }
      long[][] qr = BigNatOps.quotRemMag(u, un, v, vn);
      BigInteger bu = limbsToBig(u, un);
      BigInteger bv = limbsToBig(v, vn);
      BigInteger[] want = bu.divideAndRemainder(bv);
      check("qr-" + t, limbsToBig(qr[0], qr[0].length).equals(want[0])
          && limbsToBig(qr[1], qr[1].length).equals(want[1]));
    }
  }

  private static BigInteger limbsToBig(long[] limbs, int n) {
    BigInteger out = BigInteger.ZERO;
    for (int i = n - 1; i >= 0; i--) {
      out = out.shiftLeft(64).add(BigInteger.valueOf(limbs[i]).and(BigInteger.ONE.shiftLeft(64).subtract(BigInteger.ONE)));
    }
    return out;
  }

  private static void largeShowRouting() {
    // 10k-digit sentinel scale through the explicit-cap D&C overload.
    BigInteger big = BigInteger.TEN.pow(10_000).subtract(BigInteger.ONE);
    Fiber f = fiber();
    Object tail = new Object();
    check("show-10k-fires",
        BigNatOps.integerToString(f, conInteger(big), tail, INFO_CONS, INFO_CHAR, 8 << 20));
    check("show-10k-value", listToString(f.r[0], tail).equals(big.toString()));
    // 257-limb boundary through the same overload.
    BigInteger limb257 = BigInteger.ONE.shiftLeft(257 * 64 - 1).add(BigInteger.valueOf(12345));
    Fiber f2 = fiber();
    Object tail2 = new Object();
    check("show-257-fires",
        BigNatOps.integerToString(f2, conInteger(limb257), tail2, INFO_CONS, INFO_CHAR, 8 << 20));
    check("show-257-value", listToString(f2.r[0], tail2).equals(limb257.toString()));
    // ASCII bytes agree with the [Char] spine.
    byte[] bytes = BigNatOps.integerToStringBytes(conInteger(big), 8 << 20);
    check("show-bytes", new String(bytes, java.nio.charset.StandardCharsets.ISO_8859_1).equals(big.toString()));
  }

  private static void showFusion() {
    BigInteger v = BigInteger.TEN.pow(300).subtract(BigInteger.ONE);
    Object n = conInteger(v);
    String s = v.toString();
    // length (show n) without cells.
    check("fusion-length", BigNatOps.integerShowLength(n) == s.length());
    // foldl' (+) 0 over show bytes == digit sum.
    long digitSum = 0;
    for (int i = 0; i < s.length(); i++) {
      digitSum += s.charAt(i);
    }
    long folded = BigNatOps.foldShowBytes(n, 0L, (acc, b) -> acc + b);
    check("fusion-fold", folded == digitSum);
    // Negative fusion keeps '-'.
    Object neg = conInteger(BigInteger.valueOf(-90210L));
    check("fusion-neg-len", BigNatOps.integerShowLength(neg) == 6);
    check("fusion-neg-fold",
        BigNatOps.foldShowBytes(neg, 0L, (acc, b) -> acc * 31 + b)
            == foldString("-90210", 0L));
  }

  private static long foldString(String s, long z) {
    long acc = z;
    for (int i = 0; i < s.length(); i++) {
      acc = acc * 31 + s.charAt(i);
    }
    return acc;
  }

  private static void speculativeLoop() {
    // IS-closed loop: acc += (fromInt(k) xor key); no overflow.
    long[] steps = new long[100];
    for (int i = 0; i < steps.length; i++) {
      steps[i] = i;
    }
    Fiber f = fiber();
    Con got = BigNatOps.speculativeLoopSum(f, 0L, steps, 0x9EL, INFO_IS, INFO_IP, INFO_IN);
    long want = 0;
    for (long k : steps) {
      want = Math.addExact(want, k ^ 0x9EL);
    }
    check("loop-fast", ((Con.W1) got).w0 == want);
    // Overflow deopts to heap Integer with identical value.
    long[] big = new long[] {Long.MAX_VALUE, 1L};
    Fiber g = fiber();
    Con got2 = BigNatOps.speculativeLoopSum(g, 0L, big, 0L, INFO_IS, INFO_IP, INFO_IN);
    check("loop-deopt",
        integerOf(got2).equals(BigInteger.valueOf(Long.MAX_VALUE).add(BigInteger.ONE)));
  }
}
