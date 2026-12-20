// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.math.BigInteger;
import java.util.concurrent.CyclicBarrier;
import java.util.concurrent.TimeUnit;

/**
 * Behavioral check for the {@code QuotRemPair} cache hazards in
 * {@link BigNatOps#deriveDivModFromQuotRem}: (regression) a mixed
 * non-standard family (standard IS, alt-tag IP/IN) must decline the
 * derive before {@code integerSub} can charge/write, and concurrent
 * threads must never observe a torn pair; (positive) standard and
 * consistently non-standard cached derives still answer; (negative)
 * foreign-family cached outputs and identity misses decline untouched.
 * The barrier and direct legs use uncached outputs (canonical {@code IP}
 * magnitudes {@code >= 2^63}, never the shared {@code -128..255} {@code W1}
 * cache), so a recompute on a cache miss cannot masquerade as a hit. Run
 * {@code barrier} or {@code direct} alone to exercise one leg.
 */
public final class QuotRemCacheSafetyCheck {
  private QuotRemCacheSafetyCheck() {}
  private static final Info IS = info("IS", 1, Abi.REP_INT, "int");
  private static final Info IP = info("IP", 2, Abi.REP_REF, "unlifted");
  private static final Info IN = info("IN", 3, Abi.REP_REF, "unlifted");
  private static final Info ISB = info("IS", 1, Abi.REP_INT, "int");
  private static final Info IPB = info("IP", 2, Abi.REP_REF, "unlifted");
  private static final Info INB = info("IN", 3, Abi.REP_REF, "unlifted");
  private static final Info IPA = info("IP", 20, Abi.REP_REF, "unlifted");
  private static final Info INA = info("IN", 21, Abi.REP_REF, "unlifted");
  private static int passed = 0;

  private static Info info(String n, int tag, byte rep, String sem) {
    return Info.constructor(n, tag, new byte[] {rep}, new String[] {sem});
  }
  private static void check(String label, boolean cond, String detail) {
    if (!cond) {
      throw new AssertionError("FAIL " + label + ": " + detail);
    }
    passed++;
  }
  private static Fiber fiber() {
    Fiber f = new Fiber(1000, 1000, false);
    AllocationCounterOps.setCurrent(f, 1_000_000L);
    return f;
  }
  private static Con wide(long[] limbs, Info info) {
    return new Con.R1(info, ByteArray.wrapWords(limbs, limbs.length << 3));
  }
  private static Con wideMag(BigInteger mag, Info info) {
    return new Con.R1(info, BigNatOps.fromBigInteger(mag));
  }
  // {a, d, q, r} with 0 <= r < d and q, r, d all >= 2^63: every output
  // packs as a fresh canonical IP, never a shared cached W1.
  private static BigInteger[] largeCase(int k) {
    BigInteger q = BigInteger.ONE.shiftLeft(63)
        .add(BigInteger.valueOf(1_234_567L + 1_000_003L * k));
    BigInteger r = BigInteger.ONE.shiftLeft(63).add(BigInteger.valueOf(765_432L + 999_983L * k));
    BigInteger d = BigInteger.ONE.shiftLeft(64 + k).add(BigInteger.valueOf(9L + 7L * k));
    return new BigInteger[] {d.multiply(q).add(r), d, q, r};
  }
  private static BigInteger value(Con c, Info in) {
    if (c instanceof Con.W1 w) {
      return BigInteger.valueOf(w.w0);
    }
    BigInteger mag = BigNatOps.toBigInteger((ByteArray) ((Con.R1) c).r0);
    return c.info == in ? mag.negate() : mag;
  }
  private static boolean pair(Fiber f, boolean bounded, int op, Object a, Object b,
      Info is, Info ip, Info in) {
    return bounded ? IntegerFastOps.evalPairBoundedToScratch(f, op, a, b, is, ip, in)
        : IntegerFastOps.evalPairToScratch(f, op, a, b, is, ip, in);
  }
  private static Fiber prime(Object a, Object b, Info is, Info ip, Info in) {
    Fiber f = fiber();
    check("prime-runs", pair(f, false, IntegerFastOps.QUOT_REM, a, b, is, ip, in),
        "QUOT_REM declined");
    return f;
  }
  private static void expectDeriveDecline(String label, Con ca, Con cb, Info is, Info ip, Info in) {
    Fiber f = fiber();
    Object s0 = new Object();
    Object s1 = new Object();
    f.r[0] = s0;
    f.r[1] = s1;
    long before = AllocationCounterOps.readCurrent(f);
    check(label + "-declines", !BigNatOps.deriveDivModFromQuotRem(f, ca, cb, is, ip, in),
        "derive answered instead of declining");
    check(label + "-regs-unchanged", f.r[0] == s0 && f.r[1] == s1, "registers clobbered");
    check(label + "-alloc-unchanged", AllocationCounterOps.readCurrent(f) == before, "charged");
  }
  private static void barrierTest() throws Exception {
    // Deterministic missed-cache leg: never primed on this thread, so the
    // direct derive must decline untouched rather than recompute a pair
    // that could alias the cached W1 objects.
    BigInteger[] miss = largeCase(9);
    expectDeriveDecline("large-miss", wideMag(miss[0], IP), wideMag(miss[1], IP), IS, IP, IN);
    CyclicBarrier barrier = new CyclicBarrier(2);
    BigInteger[][] cases = {largeCase(0), largeCase(1)};
    Con[] dividends = {wideMag(cases[0][0], IP), wideMag(cases[1][0], IP)};
    Con[] divisors = {wideMag(cases[0][1], IP), wideMag(cases[1][1], IP)};
    boolean[] hit = new boolean[2];
    boolean[] vals = new boolean[2];
    boolean[] uncached = new boolean[2];
    Throwable[] err = new Throwable[2];
    Thread[] threads = new Thread[2];
    for (int i = 0; i < 2; i++) {
      final int idx = i;
      threads[i] = new Thread(() -> {
        try {
          Fiber pf = fiber();
          if (!pair(pf, false, IntegerFastOps.QUOT_REM, dividends[idx], divisors[idx], IS, IP, IN)) {
            throw new AssertionError("prime declined");
          }
          Object pq = pf.r[0];
          Object pr = pf.r[1];
          // Both outputs >= 2^63 pack as fresh IP: no shared W1 cache object
          // exists for a recompute to alias.
          uncached[idx] = pq instanceof Con.R1 && pr instanceof Con.R1
              && ((Con) pq).info == IP && ((Con) pr).info == IP;
          barrier.await(10, TimeUnit.SECONDS);
          Fiber f = fiber();
          // Direct derive only: a miss returns false here with no fallback
          // recompute, so identity below can only pass on a real cache hit.
          boolean ok = BigNatOps.deriveDivModFromQuotRem(f, dividends[idx], divisors[idx],
              IS, IP, IN);
          hit[idx] = ok && f.r[0] == pq && f.r[1] == pr;
          vals[idx] = ok && value((Con) f.r[0], IN).equals(cases[idx][2])
              && value((Con) f.r[1], IN).equals(cases[idx][3]);
        } catch (Throwable t) {
          err[idx] = t;
        }
      }, "quotrem-barrier-" + idx);
    }
    for (Thread t : threads) {
      t.start();
    }
    for (Thread t : threads) {
      t.join(15_000L);
    }
    for (int i = 0; i < 2; i++) {
      check("barrier-done-" + i, !threads[i].isAlive() && err[i] == null, "err: " + err[i]);
      check("barrier-uncached-" + i, uncached[i], "primed output hit the shared W1 cache");
      check("barrier-no-torn-hit-" + i, hit[i], "derive missed own primed pair (torn cache)");
      check("barrier-values-" + i, vals[i], "wrong floor pair");
    }
  }
  private static void directCrossThreadTest() throws Exception {
    // Narrow GHC Infos (tags 1/2/3) must be published for the direct path:
    // operands cover IS/IP, IN comes from the link-current cache.
    BigNatOps.cacheIntegerInfos(IS, IP, IN);
    // NEGATIVE: a fresh worker thread never primed this pair, so its
    // divMod must recompute fresh outputs (correct values, identity
    // differs) instead of hitting the main thread's primed pair.
    BigInteger[] c0 = largeCase(0);
    Con a0 = wideMag(c0[0], IP);
    Con b0 = wideMag(c0[1], IP);
    UnboxedRet.RetRR primed = BigNatOps.integerQuotRemDirect(fiber(), a0, b0);
    check("direct-prime-runs", primed != null, "direct QUOT_REM declined");
    check("direct-prime-uncached", primed.r0 instanceof Con.R1 && primed.r1 instanceof Con.R1,
        "direct primed output hit the shared W1 cache");
    Object[] dm = new Object[2];
    Throwable[] err = new Throwable[1];
    Thread worker = new Thread(() -> {
      try {
        UnboxedRet.RetRR r = BigNatOps.integerDivModDirect(fiber(), a0, b0);
        if (r != null) {
          dm[0] = r.r0;
          dm[1] = r.r1;
        }
      } catch (Throwable t) {
        err[0] = t;
      }
    }, "quotrem-direct-worker");
    worker.start();
    worker.join(15_000L);
    check("direct-worker-done", !worker.isAlive() && err[0] == null, "err: " + err[0]);
    check("direct-no-cross-thread-hit", primed != null && dm[0] != null
        && dm[0] != primed.r0 && dm[1] != primed.r1, "foreign thread aliased primed pair");
    check("direct-recompute-values", dm[0] != null
        && value((Con) dm[0], IN).equals(c0[2]) && value((Con) dm[1], IN).equals(c0[3]),
        "wrong recomputed pair");
    // POSITIVE: the priming thread still hits its own pair afterwards.
    UnboxedRet.RetRR own = BigNatOps.integerDivModDirect(fiber(), a0, b0);
    check("direct-own-hit", own != null && own.r0 == primed.r0 && own.r1 == primed.r1,
        "priming thread missed its own direct pair");
    // REGRESSION: both threads prime distinct pairs before either derives;
    // a shared static slot would let only the last storer hit.
    CyclicBarrier barrier = new CyclicBarrier(2);
    BigInteger[][] cases = {largeCase(1), largeCase(2)};
    Con[] dividends = {wideMag(cases[0][0], IP), wideMag(cases[1][0], IP)};
    Con[] divisors = {wideMag(cases[0][1], IP), wideMag(cases[1][1], IP)};
    boolean[] hit = new boolean[2];
    boolean[] vals = new boolean[2];
    boolean[] uncached = new boolean[2];
    Throwable[] errs = new Throwable[2];
    Thread[] threads = new Thread[2];
    for (int i = 0; i < 2; i++) {
      final int idx = i;
      threads[i] = new Thread(() -> {
        try {
          UnboxedRet.RetRR qr =
              BigNatOps.integerQuotRemDirect(fiber(), dividends[idx], divisors[idx]);
          if (qr == null) {
            throw new AssertionError("direct prime declined");
          }
          uncached[idx] = qr.r0 instanceof Con.R1 && qr.r1 instanceof Con.R1;
          barrier.await(10, TimeUnit.SECONDS);
          UnboxedRet.RetRR r =
              BigNatOps.integerDivModDirect(fiber(), dividends[idx], divisors[idx]);
          hit[idx] = r != null && r.r0 == qr.r0 && r.r1 == qr.r1;
          vals[idx] = r != null && value((Con) r.r0, IN).equals(cases[idx][2])
              && value((Con) r.r1, IN).equals(cases[idx][3]);
        } catch (Throwable t) {
          errs[idx] = t;
        }
      }, "quotrem-direct-" + idx);
    }
    for (Thread t : threads) {
      t.start();
    }
    for (Thread t : threads) {
      t.join(15_000L);
    }
    for (int i = 0; i < 2; i++) {
      check("direct-done-" + i, !threads[i].isAlive() && errs[i] == null, "err: " + errs[i]);
      check("direct-uncached-" + i, uncached[i], "direct primed output hit the W1 cache");
      check("direct-own-hit-" + i, hit[i], "derive missed own primed pair (shared slot)");
      check("direct-values-" + i, vals[i], "wrong floor pair");
    }
  }
  public static void main(String[] args) throws Exception {
    // Independently runnable legs: `barrier` / `direct` run alone so a
    // failure in an earlier leg cannot mask either regression.
    if (args.length > 0 && args[0].equals("barrier")) {
      barrierTest();
      System.out.println("quotrem-barrier ok (" + passed + " checks)");
      return;
    }
    if (args.length > 0 && args[0].equals("direct")) {
      directCrossThreadTest();
      System.out.println("quotrem-direct ok (" + passed + " checks)");
      return;
    }
    check("charge-fixture", IS.chargeBytes > 0L, "IS fixture charges nothing");
    // REGRESSION (mixed-tag phantom charge): -37 / alt-IP 5 primes
    // q=-7, r=-2; the derive must decline before integerSub charges.
    Con aNeg = new Con.W1(IS, -37L);
    Con bAlt = wide(new long[] {5L}, IPA);
    prime(aNeg, bAlt, IS, IPA, INA);
    expectDeriveDecline("mixed-derive", aNeg, bAlt, IS, IPA, INA);
    Fiber mf = fiber();
    long mBefore = AllocationCounterOps.readCurrent(mf);
    check("mixed-divmod-runs", pair(mf, true, IntegerFastOps.DIV_MOD, aNeg, bAlt, IS, IPA, INA),
        "bounded DIV_MOD declined");
    long mixedDelta = mBefore - AllocationCounterOps.readCurrent(mf);
    check("mixed-divmod-q", value((Con) mf.r[0], INA).equals(BigInteger.valueOf(-8L)), "q");
    check("mixed-divmod-r", value((Con) mf.r[1], INA).equals(BigInteger.valueOf(3L)), "r");
    prime(new Con.W1(IS, 91L), new Con.W1(IS, 7L), IS, IP, IN); // evict cache
    Fiber uf = fiber();
    long uBefore = AllocationCounterOps.readCurrent(uf);
    check("mixed-unprimed-runs", pair(uf, true, IntegerFastOps.DIV_MOD, aNeg, bAlt, IS, IPA, INA),
        "unprimed DIV_MOD declined");
    long unprimedDelta = uBefore - AllocationCounterOps.readCurrent(uf);
    check("mixed-no-phantom-charge", mixedDelta == unprimedDelta && mixedDelta > 0L,
        "primed=" + mixedDelta + " unprimed=" + unprimedDelta);
    // NEGATIVE (foreign family): primed under A, must miss under B.
    Con ca = wide(new long[] {37L}, IP);
    Con cb = new Con.W1(IS, 5L);
    Object cachedQ = prime(ca, cb, IS, IP, IN).r[0];
    expectDeriveDecline("cross-family-derive", ca, cb, ISB, IPB, INB);
    Fiber bf = fiber();
    check("cross-divmod-runs", BigNatOps.integerDivMod(bf, ca, cb, ISB, IPB, INB), "declined");
    check("cross-divmod-family", bf.r[0] != cachedQ && ((Con) bf.r[0]).info == ISB
        && ((Con) bf.r[1]).info == ISB, "foreign-family Con aliased");
    check("cross-divmod-values", value((Con) bf.r[0], INB).equals(BigInteger.valueOf(7L))
        && value((Con) bf.r[1], INB).equals(BigInteger.valueOf(2L)), "wrong pair");
    expectDeriveDecline("identity-miss", wide(new long[] {11L}, IP), new Con.W1(IS, 3L), IS, IP, IN);
    // POSITIVE: canonical opposite-sign bounded derive still answers.
    Con negWide = wide(new long[] {5L, 1L}, IN);
    Con posWide = wide(new long[] {1L, 1L}, IP);
    BigInteger nVal = BigInteger.ONE.shiftLeft(64).add(BigInteger.valueOf(5)).negate();
    BigInteger dVal = BigInteger.ONE.shiftLeft(64).add(BigInteger.ONE);
    check("standard-prime-runs", pair(fiber(), true, IntegerFastOps.QUOT_REM, negWide, posWide,
        IS, IP, IN), "prime declined");
    BigInteger[] qr = nVal.divideAndRemainder(dVal);
    Fiber df = fiber();
    check("standard-derive-runs", pair(df, true, IntegerFastOps.DIV_MOD, negWide, posWide, IS, IP, IN),
        "derive declined");
    check("standard-derive-q", value((Con) df.r[0], IN).equals(qr[0].subtract(BigInteger.ONE)), "q");
    check("standard-derive-r", value((Con) df.r[1], IN).equals(qr[1].add(dVal)), "r");
    // POSITIVE: consistently non-standard family alias still hits.
    Con bAltNeg = wide(new long[] {5L}, INA);
    Fiber af = prime(aNeg, bAltNeg, IS, IPA, INA);
    Fiber vf = fiber();
    check("alt-alias-runs", pair(vf, true, IntegerFastOps.DIV_MOD, aNeg, bAltNeg, IS, IPA, INA),
        "alias declined");
    check("alt-alias-identity", vf.r[0] == af.r[0] && vf.r[1] == af.r[1], "alias miss");
    check("alt-alias-values", value((Con) vf.r[0], INA).equals(BigInteger.valueOf(7L))
        && value((Con) vf.r[1], INA).equals(BigInteger.valueOf(-2L)), "wrong pair");
    // REGRESSION (torn pair): both threads prime before either derives.
    barrierTest();
    // REGRESSION (direct shared slot): cross-thread direct reuse must
    // never alias another thread's primed pair.
    directCrossThreadTest();
    System.out.println("quotrem-cache-safety ok (" + passed + " checks)");
  }
}
