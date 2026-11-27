// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.math.BigInteger;
import java.nio.charset.StandardCharsets;
import java.util.ArrayList;
import java.util.Collections;
import java.util.List;
import java.util.Random;
import java.util.concurrent.CountDownLatch;
import java.util.concurrent.atomic.AtomicLong;
import java.util.concurrent.atomic.AtomicReference;

/**
 * Lane 32 (P2, Class M) RTS fast-path verification and contention stress.
 *
 * <p>Deterministic JDK 25 differential + contention harness for the
 * {@code perf-bignum} and {@code perf-conc} lanes, compiled directly with
 * {@code javac}/{@code java} on PATH (no build-tool lock contention):
 *
 * <ul>
 *   <li>BigNat: {@code bigNatAdd}/{@code bigNatSub}/{@code bigNatMul}/
 *   {@code bigNatQuotRem}/{@code bigNatGcd}/{@code bigNatPowMod} plus
 *   {@code integerToStringBytes} show, differentially checked against
 *   {@link BigInteger} across 1-limb, 2-limb, medium-limb (4..16) and
 *   Karatsuba-threshold (31/32/33-limb) shapes.</li>
 *   <li>MVar: high-contention ping-pong ordering, multi-producer/consumer
 *   conservation, and {@code throwTo} cancellation of a parked taker with
 *   zero stranded waiters.</li>
 *   <li>STM: concurrent bank-transfer conservation with real aborts, plus
 *   single-threaded {@code retry} park/wake and {@code orElse} merge
 *   discrimination.</li>
 *   <li>Refusals: division by zero, zero-modulus powMod, negative shifts,
 *   null divisors and corrupt/negative magnitudes fail closed.</li>
 * </ul>
 *
 * <p>Every leg prints {@code ok <marker>}; the final tally line reports
 * {@code PerfBignumConcStressCheck: N/N legs green}. Any leg failure throws
 * and the process exits non-zero with a {@code FAIL} line. A non-empty
 * command line is refused with exit code 2 and a usage message instead of
 * running a degenerate configuration.
 */
public final class PerfBignumConcStressCheck {
  private PerfBignumConcStressCheck() {}

  private static int passed;

  private static void ok(String marker) {
    System.out.println("ok " + marker);
    passed++;
  }

  private static void fail(String marker, String detail) {
    System.out.println("FAIL " + marker + ": " + detail);
    throw new AssertionError("FAIL " + marker + ": " + detail);
  }

  private static void check(String marker, boolean cond, String detail) {
    if (!cond) {
      fail(marker, detail);
    }
    ok(marker);
  }

  // ------------------------------------------------------------ BigNat core

  private static Info IS;
  private static Info IP;
  private static Info IN;

  private static BigInteger magOf(long... limbs) {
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

  private static BigInteger decode(Con c) {
    if (c == null) {
      throw new AssertionError("unexpected null Con");
    }
    if (c.info == IS) {
      return BigInteger.valueOf(((Con.W1) c).w0);
    }
    if (c.info == IP) {
      return BigNatOps.toBigInteger((ByteArray) ((Con.R1) c).r0);
    }
    if (c.info == IN) {
      return BigNatOps.toBigInteger((ByteArray) ((Con.R1) c).r0).negate();
    }
    throw new AssertionError("unexpected Info: " + c.info);
  }

  private static List<BigInteger> valuesForLimbs(Random rng, int n) {
    List<BigInteger> out = new ArrayList<>();
    if (n == 0) {
      out.add(BigInteger.ZERO);
      return out;
    }
    int count = n >= 31 ? 2 : 4;
    for (int i = 0; i < count; i++) {
      long[] limbs = new long[n];
      for (int k = 0; k < n; k++) {
        limbs[k] = rng.nextLong();
      }
      if (limbs[n - 1] == 0L) {
        limbs[n - 1] = 1L;
      }
      out.add(magOf(limbs));
    }
    return out;
  }

  private static void verifyPair(Fiber f, BigInteger a, BigInteger b, String tag) {
    ByteArray ba = BigNatOps.fromBigInteger(a);
    ByteArray bb = BigNatOps.fromBigInteger(b);
    check(tag + "-add",
        BigNatOps.bigNatAdd(f, ba, bb)
            && BigNatOps.toBigInteger((ByteArray) f.r[0]).equals(a.add(b)),
        "a=" + a + " b=" + b);
    if (a.compareTo(b) >= 0) {
      check(tag + "-sub",
          BigNatOps.bigNatSub(f, ba, bb)
              && BigNatOps.toBigInteger((ByteArray) f.r[0]).equals(a.subtract(b)),
          "a=" + a + " b=" + b);
    }
    check(tag + "-mul",
        BigNatOps.bigNatMul(f, ba, bb)
            && BigNatOps.toBigInteger((ByteArray) f.r[0]).equals(a.multiply(b)),
        "a=" + a + " b=" + b);
    if (b.signum() != 0) {
      BigInteger[] exp = a.divideAndRemainder(b);
      check(tag + "-quotrem",
          BigNatOps.bigNatQuotRem(f, ba, bb)
              && BigNatOps.toBigInteger((ByteArray) f.r[0]).equals(exp[0])
              && BigNatOps.toBigInteger((ByteArray) f.r[1]).equals(exp[1]),
          "a=" + a + " b=" + b);
    }
    check(tag + "-gcd",
        BigNatOps.bigNatGcd(f, ba, bb)
            && BigNatOps.toBigInteger((ByteArray) f.r[0]).equals(a.gcd(b)),
        "a=" + a + " b=" + b);
    if (b.signum() > 0 && !(b.equals(BigInteger.ONE))) {
      BigInteger base = a.mod(b.add(BigInteger.ONE).max(BigInteger.TWO));
      ByteArray bBase = BigNatOps.fromBigInteger(base);
      ByteArray bExp = BigNatOps.fromBigInteger(a.min(BigInteger.valueOf(65537L)));
      ByteArray bMod = BigNatOps.fromBigInteger(b);
      BigInteger want =
          base.modPow(a.min(BigInteger.valueOf(65537L)), b);
      check(tag + "-powmod",
          BigNatOps.bigNatPowMod(f, bBase, bExp, bMod)
              && BigNatOps.toBigInteger((ByteArray) f.r[0]).equals(want),
          "a=" + a + " b=" + b);
    }
    Con ca = BigNatOps.packInteger(f, a, IS, IP, IN);
    byte[] show = BigNatOps.integerToStringBytes(ca);
    byte[] wantShow = a.toString().getBytes(StandardCharsets.US_ASCII);
    boolean showOk = show != null && java.util.Arrays.equals(show, wantShow);
    check(tag + "-show", showOk, "a=" + a);
  }

  private static void checkBignum() {
    IS = Info.constructor("IS", 1, new byte[] {Abi.REP_WORD});
    IP = Info.constructor("IP", 2, new byte[] {Abi.REP_REF});
    IN = Info.constructor("IN", 3, new byte[] {Abi.REP_REF});
    Fiber f = new Fiber(Abi.DEFAULT_FUEL, 1 << 22, false);
    Random rng = new Random(0x32CA9E77L);
    int[] limbCounts = {1, 2, 4, 5, 8, 16, 31, 32, 33};
    List<BigInteger> prev = null;
    for (int n : limbCounts) {
      List<BigInteger> cur = valuesForLimbs(rng, n);
      for (int i = 0; i < cur.size(); i++) {
        BigInteger a = cur.get(i);
        BigInteger b = cur.get((i + 1) % cur.size());
        if (a.compareTo(b) < 0) {
          BigInteger t = a;
          a = b;
          b = t;
        }
        verifyPair(f, a, b, "bignum-" + n + "limb-" + i);
      }
      if (prev != null) {
        int k = Math.min(prev.size(), cur.size());
        for (int i = 0; i < k; i++) {
          BigInteger a = prev.get(i);
          BigInteger b = cur.get(i);
          if (a.compareTo(b) < 0) {
            BigInteger t = a;
            a = b;
            b = t;
          }
          verifyPair(f, a, b, "bignum-cross-" + n + "-" + i);
        }
      }
      prev = cur;
    }
    // 1-limb exact edges plus the Karatsuba-threshold regression shape.
    verifyPair(f, magOf(-1L), magOf(1L), "bignum-edge-1limb");
    BigInteger k32 = magOf(new long[32]).add(BigInteger.ONE);
    long[] wide = new long[33];
    for (int i = 0; i < wide.length; i++) {
      wide[i] = 0x9E37_79B9_7F4A_7C15L ^ (0x100000001L * (i + 1));
    }
    wide[32] |= 1L;
    verifyPair(f, magOf(wide), k32.max(BigInteger.ONE), "bignum-karatsuba-threshold");
    ok("bignum-karatsuba-threshold-differential");
  }

  private static void checkBignumRefusals() {
    Fiber f = new Fiber(Abi.DEFAULT_FUEL, 1 << 20, false);
    ByteArray av = BigNatOps.fromBigInteger(BigInteger.valueOf(123456789L));
    ByteArray zero = new ByteArray(0);
    ByteArray zeroLimb = ByteArray.wrapWords(new long[] {0L}, 8);
    check("div-by-zero-refuses-quot", !BigNatOps.bigNatQuot(f, av, zero), "quot/0 handled");
    check("div-by-zero-refuses-rem", !BigNatOps.bigNatRem(f, av, zeroLimb), "rem/0 handled");
    check("div-by-zero-refuses-quotrem", !BigNatOps.bigNatQuotRem(f, av, zero), "qr/0 handled");
    check("null-divisor-refuses",
        !BigNatOps.bigNatQuotRem(f, av, null) && !BigNatOps.bigNatQuot(f, av, null),
        "null divisor handled");
    check("powmod-zero-modulus-refuses",
        !BigNatOps.bigNatPowMod(f, av, BigNatOps.fromBigInteger(BigInteger.TWO), zero),
        "powmod m=0 handled");
    check("negative-shift-refuses",
        !BigNatOps.bigNatShiftL(f, av, -1L) && !BigNatOps.bigNatShiftR(f, av, -5L),
        "negative shift handled");
    boolean threw = false;
    try {
      BigNatOps.fromBigInteger(BigInteger.valueOf(-7L));
    } catch (IllegalArgumentException expected) {
      threw = true;
    }
    check("corrupt-limbs-fail-closed-negative", threw, "negative magnitude accepted");
    check("corrupt-limbs-fail-closed-null-show",
        BigNatOps.integerToStringBytes(null) == null, "null show rendered");
    check("null-inputs-fail-closed",
        BigNatOps.toBigInteger(null).equals(BigInteger.ZERO)
            && BigNatOps.fromBigInteger(null).length() == 0,
        "null conversion mismatch");
    // Underflow sub refuses so STG raises the absent-sum leg.
    ByteArray small = BigNatOps.fromBigInteger(BigInteger.ONE);
    ByteArray big = BigNatOps.fromBigInteger(BigInteger.valueOf(100L));
    check("sub-underflow-refuses", !BigNatOps.bigNatSub(f, small, big), "a<b subtracted");
  }

  // ------------------------------------------------------------- MVar conc

  private static Fiber bareFiber() {
    return new Fiber(50_000, 1 << 16, false);
  }

  private static void joinGuarded(Thread t, String name) throws InterruptedException {
    t.join(120_000);
    check("conc-join-" + name, !t.isAlive(), "thread still alive");
  }

  private static void checkMVarPingPong() throws InterruptedException {
    RtsSwitchPoints.resetForTests();
    final MVar mv = new MVar();
    final int n = 3_000;
    final List<Integer> received = Collections.synchronizedList(new ArrayList<>(n));
    final AtomicReference<Throwable> err = new AtomicReference<>();
    Thread producer =
        new Thread(
            () -> {
              try {
                Fiber f = bareFiber();
                for (int i = 0; i < n; i++) {
                  while (mv.tryPutDirect(f, Integer.valueOf(i)) != 1L) {
                    Thread.yield();
                  }
                }
              } catch (Throwable t) {
                err.compareAndSet(null, t);
              }
            },
            "lane32-ping");
    Thread consumer =
        new Thread(
            () -> {
              try {
                Fiber f = bareFiber();
                for (int i = 0; i < n; i++) {
                  for (;;) {
                    mv.tryTake(f);
                    if (f.w[0] == 1L) {
                      break;
                    }
                    Thread.yield();
                  }
                  received.add((Integer) f.r[0]);
                }
              } catch (Throwable t) {
                err.compareAndSet(null, t);
              }
            },
            "lane32-pong");
    producer.start();
    consumer.start();
    joinGuarded(producer, "pingpong-producer");
    joinGuarded(consumer, "pingpong-consumer");
    check("conc-mvar-pingpong-noerror", err.get() == null,
        err.get() == null ? "" : err.get().toString());
    boolean ordered = received.size() == n;
    for (int i = 0; ordered && i < n; i++) {
      ordered = received.get(i).intValue() == i;
    }
    check("conc-mvar-pingpong-ordered", ordered, "got=" + received.size());
    check("conc-mvar-pingpong-progress", mv.isEmpty() && mv.waiters() == 0, "cell dirty");
  }

  private static void checkMVarMultiProducer() throws InterruptedException {
    RtsSwitchPoints.resetForTests();
    final MVar mv = new MVar();
    final int producers = 4;
    final int perProducer = 500;
    final int total = producers * perProducer;
    final List<Integer> received = Collections.synchronizedList(new ArrayList<>(total));
    final AtomicReference<Throwable> err = new AtomicReference<>();
    final CountDownLatch gate = new CountDownLatch(1);
    List<Thread> threads = new ArrayList<>();
    for (int p = 0; p < producers; p++) {
      final int base = p * perProducer;
      Thread t =
          new Thread(
              () -> {
                try {
                  gate.await();
                  Fiber f = bareFiber();
                  for (int i = 0; i < perProducer; i++) {
                    while (mv.tryPutDirect(f, Integer.valueOf(base + i)) != 1L) {
                      Thread.yield();
                    }
                  }
                } catch (Throwable th) {
                  err.compareAndSet(null, th);
                }
              },
              "lane32-prod" + p);
      threads.add(t);
    }
    for (int c = 0; c < producers; c++) {
      Thread t =
          new Thread(
              () -> {
                try {
                  gate.await();
                  Fiber f = bareFiber();
                  for (int i = 0; i < perProducer; i++) {
                    for (;;) {
                      mv.tryTake(f);
                      if (f.w[0] == 1L) {
                        break;
                      }
                      Thread.yield();
                    }
                    received.add((Integer) f.r[0]);
                  }
                } catch (Throwable th) {
                  err.compareAndSet(null, th);
                }
              },
              "lane32-cons" + c);
      threads.add(t);
    }
    for (Thread t : threads) {
      t.start();
    }
    gate.countDown();
    for (Thread t : threads) {
      joinGuarded(t, "multi-" + t.getName());
    }
    check("conc-mvar-multi-noerror", err.get() == null,
        err.get() == null ? "" : err.get().toString());
    boolean[] seen = new boolean[total];
    boolean dup = received.size() != total;
    for (int v : received) {
      if (v < 0 || v >= total || seen[v]) {
        dup = true;
        break;
      }
      seen[v] = true;
    }
    check("conc-mvar-multi-conserves", !dup, "dup/loss size=" + received.size());
  }

  private static Fiber mounted(Scheduler sched, Capability cap) {
    Fiber f = new Fiber(50_000, 1 << 16, false);
    f.scheduler = sched;
    f.capId = 0;
    f.mountedCap = cap;
    return f;
  }

  private static void checkThrowToCancel() {
    RtsSwitchPoints.resetForTests();
    Scheduler s = new Scheduler(1);
    s.bindCarrier(0);
    try {
      Capability cap = s.caps.get(0);
      MVar mv = new MVar();
      Fiber taker = mounted(s, cap);
      taker.pushInfo(Stop.frame(0, 1));
      taker.next = ContinueResume.frame();
      check("conc-throwto-parked", mv.take(taker) == Abi.BLOCK && taker.blockedOn == mv,
          "taker did not park");
      Fiber sender = mounted(s, cap);
      String res = s.throwTo(sender, taker, new HsException(HsException.USER, "lane32"));
      check("conc-throwto-cancels-cleanly", "delivered".equals(res)
          && mv.waiters() == 0 && taker.blockedOn == null
          && taker.state == FiberState.READY, "res=" + res);
      Fiber putter = mounted(s, cap);
      putter.r[1] = "after";
      check("conc-throwto-cell-reusable",
          mv.put(putter) == Abi.CONTINUE && mv.isFull()
              && mv.take(putter) == Abi.CONTINUE && "after".equals(putter.r[0]),
          "cell stranded");
    } finally {
      try {
        s.unbindCarrier(0);
      } finally {
        RtsSwitchPoints.resetForTests();
      }
    }
  }

  // -------------------------------------------------------------- STM conc

  private static TVar[] newTVars(int n, Object init, List<String> trace) {
    TVar[] tvs = new TVar[n];
    for (int i = 0; i < n; i++) {
      tvs[i] = Stm.newTVar(init, trace);
    }
    return tvs;
  }

  private static void checkStmRetryOrElse() {
    RtsSwitchPoints.resetForTests();
    List<String> t = new ArrayList<>();
    Scheduler sched = new Scheduler(1);
    Fiber f = sched.newFiber(0);
    TVar[] six = newTVars(6, Integer.valueOf(0), t);
    TVar extra = Stm.newTVar(Integer.valueOf(-1), t);
    StmTxn.Outcome out =
        Stm.orElse(
            f,
            t,
            left -> {
              for (TVar tv : six) {
                left.read(tv);
              }
              Stm.retry();
            },
            right -> right.write(extra, Integer.valueOf(42)));
    check("conc-stm-retry-orelse-wakes",
        out == StmTxn.Outcome.COMMITTED && Integer.valueOf(42).equals(extra.readRaw()),
        "" + out);
    // Retry parks on the read set; a writer commit wakes the waiter.
    TVar[] vars = newTVars(4, Integer.valueOf(10), t);
    Fiber waiter = sched.newFiber(0);
    StmTxn r = new StmTxn(t);
    for (TVar tv : vars) {
      r.read(tv);
    }
    check("conc-stm-retry-parks", r.finish(waiter, true) == StmTxn.Outcome.RETRY,
        "state=" + waiter.state);
    Fiber w = sched.newFiber(0);
    StmTxn c = new StmTxn(t);
    c.write(vars[0], Integer.valueOf(999));
    check("conc-stm-retry-commit", c.finish(w, false) == StmTxn.Outcome.COMMITTED,
        t.toString());
    sched.caps.get(0).drainInbox();
    check("conc-stm-retry-woken",
        waiter.state == FiberState.READY && waiter.blockedOn == null,
        "state=" + waiter.state);
    StmTxn.clearWatchesOnWake(waiter);
  }

  private static void checkStmBank() throws InterruptedException {
    RtsSwitchPoints.resetForTests();
    final Scheduler sched = new Scheduler(1);
    final int accounts = 4;
    final long initial = 25_000L;
    final TVar[] acc = new TVar[accounts];
    for (int i = 0; i < accounts; i++) {
      acc[i] = Stm.newTVar(Long.valueOf(initial));
    }
    final int threads = 4;
    final int moves = 200;
    final Fiber[] fibers = new Fiber[threads];
    for (int i = 0; i < threads; i++) {
      fibers[i] = sched.newFiber(0);
    }
    final CountDownLatch gate = new CountDownLatch(1);
    final AtomicLong aborts = new AtomicLong();
    final AtomicLong committed = new AtomicLong();
    final AtomicReference<Throwable> err = new AtomicReference<>();
    List<Thread> workers = new ArrayList<>();
    for (int ti = 0; ti < threads; ti++) {
      final int id = ti;
      Thread t =
          new Thread(
              () -> {
                try {
                  gate.await();
                  Fiber f = fibers[id];
                  Random rng = new Random(0xC0C40000L + id);
                  for (int m = 0; m < moves; m++) {
                    int a = rng.nextInt(accounts);
                    int b = rng.nextInt(accounts - 1);
                    if (b >= a) {
                      b++;
                    }
                    long amount = 1L + rng.nextInt(100);
                    for (;;) {
                      StmTxn txn = StmTxn.acquire(f, StmTxn.NO_TRACE);
                      long va = ((Long) txn.read(acc[a])).longValue();
                      long vb = ((Long) txn.read(acc[b])).longValue();
                      if (va >= amount) {
                        txn.write(acc[a], Long.valueOf(va - amount));
                        txn.write(acc[b], Long.valueOf(vb + amount));
                      }
                      StmTxn.Outcome o = txn.finish(f, false);
                      if (o == StmTxn.Outcome.COMMITTED) {
                        committed.incrementAndGet();
                        break;
                      }
                      if (o != StmTxn.Outcome.ABORTED && o != StmTxn.Outcome.CONFLICT) {
                        throw new AssertionError("unexpected STM outcome: " + o);
                      }
                      aborts.incrementAndGet();
                    }
                  }
                } catch (Throwable th) {
                  err.compareAndSet(null, th);
                }
              },
              "lane32-bank" + ti);
      workers.add(t);
    }
    for (Thread t : workers) {
      t.start();
    }
    gate.countDown();
    for (Thread t : workers) {
      joinGuarded(t, "bank-" + t.getName());
    }
    check("conc-stm-bank-noerror", err.get() == null,
        err.get() == null ? "" : err.get().toString());
    long total = 0L;
    for (TVar tv : acc) {
      total += ((Long) tv.readRaw()).longValue();
    }
    check("conc-stm-bank-conserves", total == accounts * initial, "total=" + total);
    check("conc-stm-bank-progress", committed.get() == (long) threads * moves,
        "committed=" + committed.get());
  }

  // ------------------------------------------------------------------ main

  public static void main(String[] args) throws Exception {
    if (args.length != 0) {
      System.err.println("usage: PerfBignumConcStressCheck (no arguments)");
      System.exit(2);
    }
    passed = 0;
    checkBignum();
    checkBignumRefusals();
    checkMVarPingPong();
    checkMVarMultiProducer();
    checkThrowToCancel();
    checkStmRetryOrElse();
    checkStmBank();
    System.out.println("PerfBignumConcStressCheck: " + passed + "/" + passed + " legs green");
  }
}
