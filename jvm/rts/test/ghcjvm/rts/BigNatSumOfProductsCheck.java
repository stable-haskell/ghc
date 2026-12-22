// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.math.BigInteger;
import java.util.Random;

/**
 * Triad check for {@link BigNatOps#evalTwoProductsOrNull}
 * ({@code (x1*b1 + x2*b2) + bias} for raw signed {@code x1}/{@code x2},
 * settled canonical {@code IS} multipliers, and a settled canonical
 * {@code IS} or one-limb {@code IP}/{@code IN} bias): positive
 * boundary/real-shape vectors and a seeded randomized differential
 * against {@link BigInteger}, exact per-op charge parity (strict, no
 * sentinel allowance) against the sequential {@link IntegerFastOps}
 * {@code MUL MUL ADD ADD} path on both linked-semantic and bare
 * descriptor rows, and negative declines (foreign/wrong-tag/wrong-carrier
 * descriptors, padded/ragged/non-canonical wide bias, unevaluated or
 * settled-to-junk operands, signed-128 sum/bias overflow) proving the
 * return, registers, fuel, direct ledger, and allocation counter stay
 * untouched. Regression: {@code pos-two63} (fused 0 vs sequential -48 on
 * the pre-fix entry, whose discarded intermediates charged
 * {@code chargeCon} bytes instead of the small leg's fixed 48-byte
 * wide pack) and {@code MIN*MIN + MIN*MIN} signed-128 overflow.
 */
public final class BigNatSumOfProductsCheck {
  private BigNatSumOfProductsCheck() {}

  private static int passed = 0;

  private static final BigInteger S128_MIN = BigInteger.ONE.shiftLeft(127).negate();
  private static final BigInteger S128_MAX =
      BigInteger.ONE.shiftLeft(127).subtract(BigInteger.ONE);
  private static final BigInteger U64_MAX =
      BigInteger.ONE.shiftLeft(64).subtract(BigInteger.ONE);
  private static final long SEQ_DECLINED = Long.MIN_VALUE;

  /** One descriptor row: linked-semantic (chargeable) or bare (chargeCon-free). */
  private static final class Row {
    final Info is;
    final Info ip;
    final Info in;

    Row(Info is, Info ip, Info in) {
      this.is = is;
      this.ip = ip;
      this.in = in;
    }
  }

  private static Info linked(String name, int tag, byte[] reps, String[] sems) {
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

  private static Row linkedRow() {
    return new Row(
        linked("IS", 1, new byte[] {Abi.REP_INT}, new String[] {"int"}),
        linked("IP", 2, new byte[] {Abi.REP_REF}, new String[] {"unlifted"}),
        linked("IN", 3, new byte[] {Abi.REP_REF}, new String[] {"unlifted"}));
  }

  private static Row bareRow() {
    return new Row(
        Info.constructor("IS", 1, new byte[] {Abi.REP_WORD}),
        Info.constructor("IP", 2, new byte[] {Abi.REP_REF}),
        Info.constructor("IN", 3, new byte[] {Abi.REP_REF}));
  }

  private static final Row LINKED = linkedRow();
  private static final Row BARE = bareRow();

  private static void check(String label, boolean cond, String detail) {
    if (!cond) {
      throw new AssertionError("FAIL " + label + ": " + detail);
    }
    passed++;
  }

  private static BigInteger decode(Row row, Con c) {
    if (c == null) {
      throw new AssertionError("unexpected null Con");
    }
    if (c.info == row.is) {
      return BigInteger.valueOf(((Con.W1) c).w0);
    }
    if (c.info == row.ip) {
      return BigNatOps.toBigInteger((ByteArray) ((Con.R1) c).r0);
    }
    if (c.info == row.in) {
      return BigNatOps.toBigInteger((ByteArray) ((Con.R1) c).r0).negate();
    }
    throw new AssertionError("unexpected Info: " + c.info);
  }

  private static Fiber fiber() {
    return new Fiber(Abi.DEFAULT_FUEL, 1 << 20, false);
  }

  private static Con pack(Row row, Fiber f, BigInteger v) {
    return BigNatOps.packInteger(f, v, row.is, row.ip, row.in);
  }

  private static Con packLong(Row row, Fiber f, long v) {
    return pack(row, f, BigInteger.valueOf(v));
  }

  /** Sequential per-op charge total on a fresh counter, or SEQ_DECLINED if a leg declines. */
  private static long sequentialCharge(Row row, Fiber f,
      Con a1, Con b1, Con a2, Con b2, Con bias) {
    AllocationCounterOps.setCurrent(f, 0L);
    Con p1 = IntegerFastOps.evalBinaryOrNull(f, IntegerFastOps.MUL, a1, b1, row.is, row.ip, row.in);
    Con p2 = IntegerFastOps.evalBinaryOrNull(f, IntegerFastOps.MUL, a2, b2, row.is, row.ip, row.in);
    if (p1 == null || p2 == null) {
      return SEQ_DECLINED;
    }
    Con s = IntegerFastOps.evalBinaryOrNull(f, IntegerFastOps.ADD, p2, p1, row.is, row.ip, row.in);
    if (s == null) {
      return SEQ_DECLINED;
    }
    Con r = IntegerFastOps.evalBinaryOrNull(f, IntegerFastOps.ADD, s, bias, row.is, row.ip, row.in);
    if (r == null) {
      return SEQ_DECLINED;
    }
    return AllocationCounterOps.readCurrent(f);
  }

  /** Fused hit: value/shape, strict charge parity, registers/fuel/direct ledger untouched. */
  private static void hit(Row row, String label, Fiber f, Fiber seq,
      long x1, Object b1, long x2, Object b2, Object bias,
      Con sa1, Con sb1, Con sa2, Con sb2, Con sbias,
      BigInteger want, Info wantInfo) {
    Object sentinel = new Object();
    AllocationCounterOps.setCurrent(f, 0L);
    f.r[0] = sentinel;
    long fuel = f.fuel;
    long direct = f.jvmDirectCharge;
    Con got = BigNatOps.evalTwoProductsOrNull(
        f, x1, b1, x2, b2, bias, row.is, row.ip, row.in);
    check(label + "-accept", got != null, "declined on in-range input");
    check(label + "-value", decode(row, got).equals(want),
        "got " + decode(row, got) + " want " + want);
    if (wantInfo != null) {
      check(label + "-shape", got.info == wantInfo,
          "got " + got.info + " want " + wantInfo);
    }
    check(label + "-untouched", f.r[0] == sentinel && f.fuel == fuel
        && f.jvmDirectCharge == direct, "register/fuel/direct-ledger moved on hit");
    // A wide bias survives 0 + bias by identity. An equal-looking
    // replacement would have a different object and backing array.
    if (sbias.info != row.is) {
      boolean zeroSum = want.equals(decode(row, sbias));
      check(label + "-wide-bias-alias", (got == sbias) == zeroSum,
          "did not preserve the sequential zero-add alias");
    }
    long fusedCharge = AllocationCounterOps.readCurrent(f);
    long seqCharge = sequentialCharge(row, seq, sa1, sb1, sa2, sb2, sbias);
    check(label + "-charge", seqCharge != SEQ_DECLINED && fusedCharge == seqCharge,
        "fused " + fusedCharge + " sequential " + seqCharge);
  }

  private static void fusedOk(Row row, String label, Fiber f, Fiber seq,
      long x1, long y1, long x2, long y2, BigInteger bias, Info wantInfo) {
    Con a1 = packLong(row, f, x1);
    Con b1 = packLong(row, f, y1);
    Con a2 = packLong(row, f, x2);
    Con b2 = packLong(row, f, y2);
    Con bb = pack(row, f, bias);
    BigInteger want = BigInteger.valueOf(x1).multiply(BigInteger.valueOf(y1))
        .add(BigInteger.valueOf(x2).multiply(BigInteger.valueOf(y2)))
        .add(bias);
    hit(row, label, f, seq, x1, b1, x2, b2, bb, a1, b1, a2, b2, bb, want, wantInfo);
  }

  private static void declinesInfos(String label, Fiber f,
      long x1, Object b1, long x2, Object b2, Object bias,
      Info is, Info ip, Info in) {
    Object sentinel = new Object();
    AllocationCounterOps.setCurrent(f, 0L);
    f.r[0] = sentinel;
    long fuel = f.fuel;
    long direct = f.jvmDirectCharge;
    Con got = BigNatOps.evalTwoProductsOrNull(f, x1, b1, x2, b2, bias, is, ip, in);
    check(label + "-declines", got == null, "accepted out-of-contract input");
    check(label + "-registers", f.r[0] == sentinel, "f.r[0] clobbered on decline");
    check(label + "-counter", AllocationCounterOps.readCurrent(f) == 0L,
        "counter moved on decline: " + AllocationCounterOps.readCurrent(f));
    check(label + "-fuel-direct", f.fuel == fuel && f.jvmDirectCharge == direct,
        "fuel or direct ledger moved on decline");
  }

  private static void declines(Row row, String label, Fiber f,
      long x1, Object b1, long x2, Object b2, Object bias) {
    declinesInfos(label, f, x1, b1, x2, b2, bias, row.is, row.ip, row.in);
  }

  /** Never-entered thunk code: entering it fails the run. */
  private static final class NeverRun extends Code {
    private final Info self = Info.thunk(this, 0, "two-products-neverrun");

    Info entry() {
      return self;
    }

    @Override
    public int run(int label, Fiber f) {
      throw new AssertionError("two-products thunk entered");
    }

    @Override
    public Info info(int label) {
      throw new AssertionError("two-products thunk info read");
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

  private static void positives(Row row, String tag) {
    Fiber f = fiber();
    Fiber seq = fiber();
    String p = tag + "-";
    fusedOk(row, p + "pos-small", f, seq, 3, 4, -5, 7, BigInteger.valueOf(11), row.is);
    fusedOk(row, p + "pos-zero", f, seq, 1, 1, 1, 1, BigInteger.valueOf(-2), row.is);
    fusedOk(row, p + "pos-all-zero", f, seq, 0, 0, 0, 0, BigInteger.ZERO, row.is);
    fusedOk(row, p + "pos-is-min", f, seq, Long.MIN_VALUE, 1, 0, 0, BigInteger.ZERO, row.is);
    // Regression: strict charge parity (pre-fix fused 0, sequential -48).
    fusedOk(row, p + "pos-two63", f, seq, 0, Long.MAX_VALUE, Long.MIN_VALUE, -1,
        BigInteger.ZERO, row.ip);
    fusedOk(row, p + "pos-in-1limb", f, seq, Long.MIN_VALUE, 1, 0, 5, BigInteger.valueOf(-1), row.in);
    fusedOk(row, p + "pos-in-2limb", f, seq, -4611686018427387904L, 4, 1, 1, BigInteger.ZERO, row.in);
    fusedOk(row, p + "pos-ip-2limb", f, seq, Long.MAX_VALUE, 2, 0, 0, U64_MAX, row.ip);
    fusedOk(row, p + "pos-neg-bias-is", f, seq, 2, 3, 4, 5, BigInteger.valueOf(-30), row.is);
    fusedOk(row, p + "pos-borrow", f, seq, Long.MIN_VALUE, Long.MAX_VALUE,
        Long.MIN_VALUE, Long.MAX_VALUE, U64_MAX.negate(), row.in);
    // Wide-plus-zero final ADD alias (zero charge) and zero-sum wide bias.
    fusedOk(row, p + "pos-wide-zero-bias", f, seq, Long.MIN_VALUE, -1, 0, 0,
        BigInteger.ZERO, row.ip);
    fusedOk(row, p + "pos-zero-sum-wide-bias", f, seq, 5, 3, -3, 5,
        U64_MAX, row.ip);
    fusedOk(row, p + "pos-zero-sum-neg-wide-bias", f, seq, 5, 3, -3, 5,
        U64_MAX.negate(), row.in);
    // IS/IS ADD overflow inside the region (fixed 48-byte wide pack).
    fusedOk(row, p + "pos-add-overflow", f, seq, Long.MAX_VALUE, 1, Long.MAX_VALUE, 1,
        BigInteger.ZERO, row.ip);
    fusedOk(row, p + "pos-add-overflow-neg", f, seq, Long.MIN_VALUE, 1, Long.MIN_VALUE, 1,
        BigInteger.ZERO, row.in);
    // Settled thunk indirections for multipliers and bias hit identically.
    {
      Con a1 = packLong(row, f, 6);
      Con b1 = packLong(row, f, -7);
      Con a2 = packLong(row, f, 2);
      Con b2 = packLong(row, f, 9);
      Con bb = pack(row, f, BigInteger.valueOf(-5));
      BigInteger want = BigInteger.valueOf(6).multiply(BigInteger.valueOf(-7))
          .add(BigInteger.valueOf(2).multiply(BigInteger.valueOf(9)))
          .add(BigInteger.valueOf(-5));
      hit(row, p + "pos-settled-thunks", f, seq, 6, indirectionTo(b1), 2,
          indirectionTo(b2), indirectionTo(bb), a1, b1, a2, b2, bb, want, row.is);
    }
    // Real-shape magnitudes: a1 in {x+1} extremes (incl. the wrap corner),
    // large positive IS multipliers, and a one-limb magnitude bias.
    long b1 = 6364136223846793005L;
    long b2 = 1442695040888963407L;
    BigInteger bias = new BigInteger("157c4a7fb979379e", 16);
    long[] a1s = {1L, 2L, 123456789L, Long.MIN_VALUE + 1, Long.MAX_VALUE, Long.MIN_VALUE};
    long[] a2s = {0L, -1L, 987654321L, Long.MIN_VALUE, Long.MAX_VALUE};
    for (long a1 : a1s) {
      for (long a2 : a2s) {
        fusedOk(row, p + "pos-shape-" + a1 + "-" + a2, f, seq, a1, b1, a2, b2, bias, null);
      }
    }
  }

  private static void negatives(Row row, String tag) {
    Fiber f = fiber();
    String p = tag + "-";
    Con min = packLong(row, f, Long.MIN_VALUE);
    Con one = packLong(row, f, 1);
    Con zero = packLong(row, f, 0);
    Con wide = pack(row, f, BigInteger.ONE.shiftLeft(63));
    Con bias64 = pack(row, f, BigInteger.ONE.shiftLeft(64));
    Con biasMax = pack(row, f, U64_MAX);
    // Regression: signed-128 product-sum overflow declines before effect.
    declines(row, p + "neg-sum-overflow", f, Long.MIN_VALUE, min, Long.MIN_VALUE, min, zero);
    // Regression (late): product sum fits, bias add overflows signed-128.
    declines(row, p + "neg-bias-overflow", f, Long.MIN_VALUE, min,
        Long.MIN_VALUE, packLong(row, f, Long.MIN_VALUE + 1), biasMax);
    declines(row, p + "neg-factor-wide-b1", f, 1, wide, 1, one, zero);
    declines(row, p + "neg-factor-wide-b2", f, 1, one, 1, wide, zero);
    declines(row, p + "neg-bias-wide", f, 1, one, 1, one, bias64);
    declines(row, p + "neg-noncon-b1", f, 1, new Object(), 1, one, zero);
    declines(row, p + "neg-noncon-b2", f, 1, one, 1, new Object(), zero);
    declines(row, p + "neg-noncon-bias", f, 1, one, 1, one, new Object());
    declines(row, p + "neg-null-b1", f, 1, null, 1, one, zero);
    declines(row, p + "neg-null-b2", f, 1, one, 1, null, zero);
    declines(row, p + "neg-null-bias", f, 1, one, 1, one, null);
    // Exact-carrier / canonicality rows for the one-limb bias.
    declines(row, p + "neg-bias-wrongtag-w1", f, 1, one, 1, one, new Con.W1(row.ip, 5L));
    declines(row, p + "neg-bias-wrongcarrier-r1is", f, 1, one, 1, one,
        new Con.R1(row.is, ByteArray.wrapWords(new long[] {-1L}, 8)));
    declines(row, p + "neg-b1-wrongcarrier-r1is", f, 1,
        new Con.R1(row.is, ByteArray.wrapWords(new long[] {5L}, 8)), 1, one, zero);
    declines(row, p + "neg-b1-wrongtag-w1ip", f, 1, new Con.W1(row.ip, 5L), 1, one, zero);
    declines(row, p + "neg-bias-nonba", f, 1, one, 1, one, new Con.R1(row.ip, new Object()));
    declines(row, p + "neg-bias-ragged", f, 1, one, 1, one, new Con.R1(row.ip, new ByteArray(12)));
    declines(row, p + "neg-bias-padded", f, 1, one, 1, one,
        new Con.R1(row.ip, ByteArray.wrapWords(new long[] {-1L, 0L}, 16)));
    declines(row, p + "neg-bias-2limb", f, 1, one, 1, one,
        new Con.R1(row.ip, ByteArray.wrapWords(new long[] {0L, 1L}, 16)));
    declines(row, p + "neg-bias-zerowide-ip", f, 1, one, 1, one,
        new Con.R1(row.ip, ByteArray.wrapWords(new long[] {0L}, 8)));
    declines(row, p + "neg-bias-zerowide-in", f, 1, one, 1, one,
        new Con.R1(row.in, ByteArray.wrapWords(new long[] {0L}, 8)));
    declines(row, p + "neg-bias-ip-small", f, 1, one, 1, one,
        new Con.R1(row.ip, ByteArray.wrapWords(new long[] {5L}, 8)));
    declines(row, p + "neg-bias-in-small", f, 1, one, 1, one,
        new Con.R1(row.in, ByteArray.wrapWords(new long[] {5L}, 8)));
    declines(row, p + "neg-bias-in-minmag", f, 1, one, 1, one,
        new Con.R1(row.in, ByteArray.wrapWords(new long[] {Long.MIN_VALUE}, 8)));
    // Identity rows: foreign descriptors, swapped/equal/null/alt-tag rows.
    Info foreignIp = Info.constructor("IP", 2, new byte[] {Abi.REP_REF});
    Info foreignIs = Info.constructor("IS", 1, new byte[] {Abi.REP_WORD});
    declines(row, p + "neg-bias-foreign-ip", f, 1, one, 1, one,
        new Con.R1(foreignIp, ByteArray.wrapWords(new long[] {-1L}, 8)));
    declines(row, p + "neg-b1-foreign-is", f, 1, new Con.W1(foreignIs, 1L), 1, one, zero);
    declinesInfos(p + "neg-infos-swapped", f, 1, one, 1, one, biasMax,
        row.ip, row.is, row.in);
    declinesInfos(p + "neg-infos-equal", f, 1, one, 1, one, biasMax,
        row.is, row.is, row.in);
    declinesInfos(p + "neg-infos-null-is", f, 1, one, 1, one, zero,
        null, row.ip, row.in);
    declinesInfos(p + "neg-infos-null-ip", f, 1, one, 1, one, biasMax,
        row.is, null, row.in);
    Info ipAlt = Info.constructor("IP", 20, new byte[] {Abi.REP_REF});
    declinesInfos(p + "neg-infos-alttag", f, 1, one, 1, one, biasMax,
        row.is, ipAlt, row.in);
    // Unentered operands decline and are never entered; settled-to-junk declines.
    Thunk tb1 = unevaluatedThunk();
    declines(row, p + "neg-thunk-b1", f, 1, tb1, 1, one, zero);
    check(p + "neg-thunk-b1-unentered", tb1.stateAcquire() == Thunk.UNEVALUATED,
        "b1 thunk state moved");
    Thunk tb2 = unevaluatedThunk();
    declines(row, p + "neg-thunk-b2", f, 1, one, 1, tb2, zero);
    check(p + "neg-thunk-b2-unentered", tb2.stateAcquire() == Thunk.UNEVALUATED,
        "b2 thunk state moved");
    Thunk tbias = unevaluatedThunk();
    declines(row, p + "neg-thunk-bias", f, 1, one, 1, one, tbias);
    check(p + "neg-thunk-bias-unentered", tbias.stateAcquire() == Thunk.UNEVALUATED,
        "bias thunk state moved");
    declines(row, p + "neg-settled-wide-b1", f, 1, indirectionTo(wide), 1, one, zero);
    declines(row, p + "neg-settled-noncon-bias", f, 1, one, 1, one,
        indirectionTo(new Object()));
    declines(row, p + "neg-settled-junk-bias", f, 1, one, 1, one,
        indirectionTo(new Con.R1(row.ip, ByteArray.wrapWords(new long[] {5L}, 8))));
  }

  private static void randomized(Row row, String tag, long seed, int iterations,
      int minSuccess, int minDeclines) {
    Random rnd = new Random(seed);
    Fiber f = fiber();
    Fiber seq = fiber();
    long[] pool = {0L, 1L, -1L, 2L, -2L, Long.MAX_VALUE, Long.MIN_VALUE,
        Long.MIN_VALUE + 1, Long.MAX_VALUE - 1, 3037000500L, -3037000500L,
        6364136223846793005L, -1442695040888963407L};
    BigInteger[] biasPool = {BigInteger.ZERO, BigInteger.ONE, BigInteger.valueOf(-1),
        BigInteger.valueOf(Long.MAX_VALUE), BigInteger.valueOf(Long.MIN_VALUE),
        BigInteger.ONE.shiftLeft(63), U64_MAX, U64_MAX.negate(),
        new BigInteger("157c4a7fb979379e", 16)};
    int successes = 0;
    int declinesOk = 0;
    for (int i = 0; i < iterations + 96; i++) {
      long x1 = rnd.nextBoolean() ? pool[rnd.nextInt(pool.length)] : rnd.nextLong();
      long y1 = rnd.nextBoolean() ? pool[rnd.nextInt(pool.length)] : rnd.nextLong();
      long x2 = rnd.nextBoolean() ? pool[rnd.nextInt(pool.length)] : rnd.nextLong();
      long y2 = rnd.nextBoolean() ? pool[rnd.nextInt(pool.length)] : rnd.nextLong();
      BigInteger bias = rnd.nextBoolean()
          ? biasPool[rnd.nextInt(biasPool.length)]
          : BigInteger.valueOf(rnd.nextLong());
      // Random 64-bit factors almost never overflow the sum of two
      // signed products. Append boundary samples to the full random grid.
      if (i >= iterations) {
        x1 = y1 = x2 = Long.MIN_VALUE;
        y2 = Long.MIN_VALUE + (i & 1);
        bias = BigInteger.ONE.shiftLeft(63).add(BigInteger.valueOf(rnd.nextInt(8192)));
      }
      BigInteger pSum = BigInteger.valueOf(x1).multiply(BigInteger.valueOf(y1))
          .add(BigInteger.valueOf(x2).multiply(BigInteger.valueOf(y2)));
      BigInteger total = pSum.add(bias);
      boolean expectAccept = pSum.compareTo(S128_MIN) >= 0 && pSum.compareTo(S128_MAX) <= 0
          && total.compareTo(S128_MIN) >= 0 && total.compareTo(S128_MAX) <= 0;
      Con a1 = packLong(row, f, x1);
      Con b1 = packLong(row, f, y1);
      Con a2 = packLong(row, f, x2);
      Con b2 = packLong(row, f, y2);
      Con bb = pack(row, f, bias);
      Object sentinel = new Object();
      AllocationCounterOps.setCurrent(f, 0L);
      f.r[0] = sentinel;
      long fuel = f.fuel;
      long direct = f.jvmDirectCharge;
      Con got = BigNatOps.evalTwoProductsOrNull(
          f, x1, b1, x2, b2, bb, row.is, row.ip, row.in);
      if (!expectAccept) {
        check(tag + "-rand-decline-" + i, got == null && f.r[0] == sentinel
            && f.fuel == fuel && f.jvmDirectCharge == direct
            && AllocationCounterOps.readCurrent(f) == 0L,
            "expected untouched decline for total " + total);
        declinesOk++;
        continue;
      }
      check(tag + "-rand-accept-" + i, got != null, "declined in-range total " + total);
      successes++;
      check(tag + "-rand-value-" + i, decode(row, got).equals(total),
          "got " + decode(row, got));
      check(tag + "-rand-untouched-" + i, f.r[0] == sentinel && f.fuel == fuel
          && f.jvmDirectCharge == direct, "register/fuel/direct moved on hit");
      long fusedCharge = AllocationCounterOps.readCurrent(f);
      long seqCharge = sequentialCharge(row, seq, a1, b1, a2, b2, bb);
      check(tag + "-rand-charge-" + i, seqCharge != SEQ_DECLINED && fusedCharge == seqCharge,
          "fused " + fusedCharge + " sequential " + seqCharge);
    }
    check(tag + "-rand-coverage", successes >= minSuccess && declinesOk >= minDeclines,
        "successes=" + successes + " declines=" + declinesOk);
  }

  public static void main(String[] args) {
    positives(LINKED, "linked");
    negatives(LINKED, "linked");
    randomized(LINKED, "linked", 20261222L, 1500, 800, 50);
    positives(BARE, "bare");
    negatives(BARE, "bare");
    randomized(BARE, "bare", 20261223L, 500, 150, 10);
    System.out.println("bignat-sum-of-products ok (" + passed + " checks)");
  }
}
