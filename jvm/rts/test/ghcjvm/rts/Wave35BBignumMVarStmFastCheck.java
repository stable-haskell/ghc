// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.math.BigInteger;
import java.nio.charset.StandardCharsets;
import java.util.ArrayList;
import java.util.Arrays;
import java.util.Collections;
import java.util.List;
import java.util.Random;
import java.util.concurrent.CountDownLatch;
import java.util.concurrent.atomic.AtomicLong;
import java.util.concurrent.atomic.AtomicReference;

/**
 * Wave 35B Gate-1 check: differential + concurrency coverage for the three
 * Wave 35B fast paths ({@link BigNatOps} counted-loop native-repr cache,
 * VarHandle {@code >= 32}-limb conversions, and 3-4 limb
 * {@code quotRemSmallCon}; {@code MVar} volatile-gated monitor pre-claims
 * and the allocation-free {@code postWake} direct handoff; {@link StmTxn}
 * optimistic pre-lock validation and the 5-8 TVar flat commit).
 *
 * <ul>
 *   <li>BigNat: randomized differential checks of {@code integerAdd/Sub/Mul},
 *   {@code integerQuot/Rem/Div/Mod}, {@code integerQuotRem/DivMod} and
 *   {@code integerToStringBytes} against {@link BigInteger} across
 *   {@code 0, 1, 2, 3, 4, 8, 16, 32, 64, 128} limbs and both signs, plus
 *   {@code toBigInteger}/{@code fromBigInteger} round-trips and one
 *   {@code runCountedIntegerLoop} power loop (accumulator-chain cache).</li>
 *   <li>MVar: concurrent 2-thread ping-pong and 4+4 producer/consumer
 *   multiset checks over the lock-free CAS legs; single-capability FIFO
 *   fairness across four parked takers; {@code postWake} direct-vs-inbox
 *   behavior in both runtime modes; async-cancel waiter scrubbing.</li>
 *   <li>STM: concurrent multi-thread bank-transfer conservation of funds
 *   with real aborts; single-threaded retry/wake; 6-TVar flat commit and
 *   9-TVar general-path commit.</li>
 *   <li>Timing: short in-JVM warmup {@code ns/op} sanity prints.</li>
 * </ul>
 */
public final class Wave35BBignumMVarStmFastCheck {
  private Wave35BBignumMVarStmFastCheck() {}

  private static int passed;

  private static void check(String label, boolean cond, String detail) {
    if (!cond) {
      throw new AssertionError("FAIL " + label + ": " + detail);
    }
    passed++;
  }

  // ---------------------------------------------------------- BigNat shape

  private static Info IS;
  private static Info IP;
  private static Info IN;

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

  private static boolean isCanonicalShape(Con c) {
    if (c.info == IS) {
      return true;
    }
    if (c.info != IP && c.info != IN) {
      return false;
    }
    BigInteger v = decode(c);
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
    return new BigInteger[] {q, r};
  }

  /** Unsigned magnitude of little-endian limbs. */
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

  private static void verifyArithPair(Fiber f, BigInteger a, BigInteger b, String tag) {
    Con ca = BigNatOps.packInteger(f, a, IS, IP, IN);
    Con cb = BigNatOps.packInteger(f, b, IS, IP, IN);
    check(tag + ":packA", decode(ca).equals(a), "a=" + a);
    check(tag + ":packB", decode(cb).equals(b), "b=" + b);

    check(tag + ":add",
        BigNatOps.integerAdd(f, ca, cb, IS, IP, IN)
            && decode((Con) f.r[0]).equals(a.add(b))
            && isCanonicalShape((Con) f.r[0]),
        "a=" + a + " b=" + b);
    check(tag + ":sub",
        BigNatOps.integerSub(f, ca, cb, IS, IP, IN)
            && decode((Con) f.r[0]).equals(a.subtract(b))
            && isCanonicalShape((Con) f.r[0]),
        "a=" + a + " b=" + b);
    check(tag + ":mul",
        BigNatOps.integerMul(f, ca, cb, IS, IP, IN)
            && decode((Con) f.r[0]).equals(a.multiply(b))
            && isCanonicalShape((Con) f.r[0]),
        "a=" + a + " b=" + b);

    if (b.signum() != 0) {
      BigInteger[] tExp = a.divideAndRemainder(b);
      BigInteger[] fExp = refFloor(a, b);
      check(tag + ":quot",
          BigNatOps.integerQuot(f, ca, cb, IS, IP, IN)
              && decode((Con) f.r[0]).equals(tExp[0])
              && isCanonicalShape((Con) f.r[0]),
          "a=" + a + " b=" + b);
      check(tag + ":rem",
          BigNatOps.integerRem(f, ca, cb, IS, IP, IN)
              && decode((Con) f.r[0]).equals(tExp[1]),
          "a=" + a + " b=" + b);
      check(tag + ":div",
          BigNatOps.integerDiv(f, ca, cb, IS, IP, IN)
              && decode((Con) f.r[0]).equals(fExp[0])
              && isCanonicalShape((Con) f.r[0]),
          "a=" + a + " b=" + b);
      check(tag + ":mod",
          BigNatOps.integerMod(f, ca, cb, IS, IP, IN)
              && decode((Con) f.r[0]).equals(fExp[1]),
          "a=" + a + " b=" + b);
      boolean okQR = BigNatOps.integerQuotRem(f, ca, cb, IS, IP, IN);
      Con tq = (Con) f.r[0];
      Con tr = (Con) f.r[1];
      check(tag + ":quotRem",
          okQR && decode(tq).equals(tExp[0]) && decode(tr).equals(tExp[1])
              && isCanonicalShape(tq),
          "a=" + a + " b=" + b);
      boolean okDM = BigNatOps.integerDivMod(f, ca, cb, IS, IP, IN);
      Con fq = (Con) f.r[0];
      Con fr = (Con) f.r[1];
      check(tag + ":divMod",
          okDM && decode(fq).equals(fExp[0]) && decode(fr).equals(fExp[1])
              && isCanonicalShape(fq),
          "a=" + a + " b=" + b);
    }

    byte[] show = BigNatOps.integerToStringBytes(ca);
    byte[] want = a.toString().getBytes(StandardCharsets.US_ASCII);
    check(tag + ":show", show != null && Arrays.equals(show, want),
        "a=" + a + " got=" + (show == null ? "null" : new String(show, StandardCharsets.US_ASCII)));
    check(tag + ":showLen", BigNatOps.integerShowLength(ca) == want.length, "a=" + a);

    BigInteger mag = a.abs();
    ByteArray rt = BigNatOps.fromBigInteger(mag);
    check(tag + ":convRoundTrip", BigNatOps.toBigInteger(rt).equals(mag), "a=" + a);
  }

  private static List<BigInteger> valuesForLimbs(Random rng, int n) {
    List<BigInteger> out = new ArrayList<>();
    if (n == 0) {
      out.add(BigInteger.ZERO);
      return out;
    }
    for (int i = 0; i < 5; i++) {
      long[] limbs = new long[n];
      for (int k = 0; k < n; k++) {
        limbs[k] = rng.nextLong();
      }
      if (limbs[n - 1] == 0L) {
        limbs[n - 1] = 1L;
      }
      if (n == 1 && (i & 1) == 0) {
        // Keep some 1-limb magnitudes in the signed-long range (IS shape).
        limbs[0] = Math.abs(rng.nextLong()) >>> 1;
      }
      BigInteger m = magOf(limbs);
      out.add(m);
      if (m.signum() != 0) {
        out.add(m.negate());
      }
    }
    return out;
  }

  private static void checkBignum() {
    IS = Info.constructor("IS", 1, new byte[] {Abi.REP_WORD});
    IP = Info.constructor("IP", 2, new byte[] {Abi.REP_REF});
    IN = Info.constructor("IN", 3, new byte[] {Abi.REP_REF});
    Fiber f = new Fiber(Abi.DEFAULT_FUEL, 1 << 22, false);
    Random rng = new Random(0x35B35B1L);
    int[] limbCounts = {0, 1, 2, 3, 4, 8, 16, 32, 64, 128};

    // Targeted edges: zero, one, word boundaries, exact-limb tops.
    List<BigInteger> edges = new ArrayList<>(Arrays.asList(
        BigInteger.ZERO, BigInteger.ONE, BigInteger.ONE.negate(),
        BigInteger.valueOf(Long.MAX_VALUE), BigInteger.valueOf(Long.MIN_VALUE),
        magOf(-1L), magOf(-1L).negate(),
        magOf(0L, 1L), magOf(-1L, -1L),
        magOf(0L, 0L, 1L), magOf(-1L, -1L, -1L),
        magOf(0L, 0L, 0L, 1L), magOf(-1L, -1L, -1L, -1L)));
    for (int i = 0; i < edges.size(); i++) {
      BigInteger a = edges.get(i);
      BigInteger b = edges.get((i + 1) % edges.size());
      verifyArithPair(f, a, b, "w35b:edge[" + i + "]");
    }
    // Explicit zero-divisor arithmetic legs (add/sub/mul/show only).
    verifyArithPair(f, magOf(1L, 2L, 3L, 4L), BigInteger.ZERO, "w35b:divZero");
    verifyArithPair(f, BigInteger.ZERO, BigInteger.ZERO, "w35b:zeroZero");

    // Randomized differential across every listed limb count and both signs.
    List<BigInteger> prev = null;
    for (int n : limbCounts) {
      List<BigInteger> cur = valuesForLimbs(rng, n);
      for (int i = 0; i < cur.size(); i++) {
        verifyArithPair(f, cur.get(i), cur.get((i + 1) % cur.size()), "w35b:limb" + n + "[" + i + "]");
      }
      if (prev != null) {
        int k = Math.min(prev.size(), cur.size());
        for (int i = 0; i < k; i++) {
          verifyArithPair(f, prev.get(i), cur.get(i), "w35b:cross" + n + "[" + i + "]");
          verifyArithPair(f, cur.get(i), prev.get(i), "w35b:crossR" + n + "[" + i + "]");
        }
      }
      prev = cur;
    }
  }

  private static void checkCountedLoopPower() {
    Fiber f = new Fiber(Abi.DEFAULT_FUEL, 1 << 20, false);
    // 3-limb invariant: every round multiplies wide limbs through the W35B
    // native-repr cache (the invariant converts once; the accumulator chain
    // reuses the previous round's product with zero re-conversion).
    BigInteger inv = magOf(0x1234_5678_9ABCL, 0xFEDC_BA98_7654_3210L, 0x1357_9BDF_2468_ACE0L);
    int rounds = 6;
    Con accInit = BigNatOps.packInteger(f, BigInteger.ONE, IS, IP, IN);
    Con invCon = BigNatOps.packInteger(f, inv, IS, IP, IN);
    long[] words = {0L, (long) rounds, 1L};
    String body = BigNatOps.encodeCountedProg(
        BigNatOps.COUNTED_OP_INT_MUL, 0, 0, 1,
        BigNatOps.COUNTED_OP_W_ADD, 0, 0, 2);
    Con out =
        BigNatOps.runCountedIntegerLoop(
            f, BigNatOps.COUNTED_CMP_GE, accInit, new Object[] {invCon}, words, "", body);
    check("w35b:countedLoop", out != null && decode(out).equals(inv.pow(rounds)),
        "got=" + (out == null ? "null(deopt)" : decode(out)));
    // Zero-trip exit still returns the identity.
    long[] wordsZero = {0L, 0L, 1L};
    Con outZero =
        BigNatOps.runCountedIntegerLoop(
            f, BigNatOps.COUNTED_CMP_GE, accInit, new Object[] {invCon}, wordsZero, "", body);
    check("w35b:countedLoopZeroTrip", outZero != null && decode(outZero).equals(BigInteger.ONE),
        "got=" + (outZero == null ? "null(deopt)" : decode(outZero)));
  }

  /**
   * Accumulator add/sub loops that outgrow the 8-limb scratch register on an
   * aliased update ({@code dst == a}): the operand snapshot fix keeps the
   * pre-growth limbs alive. A wiped operand would surface as a wrong sum.
   */
  private static void checkCountedAddSubGrowth() {
    Fiber f = new Fiber(Abi.DEFAULT_FUEL, 1 << 20, false);
    BigInteger acc0 = magOf(11L, 22L, 33L, 44L, 55L, 66L, 77L, 88L);
    BigInteger inc = magOf(1L, 2L, 3L, 4L, 5L, 6L, 7L, 8L);
    int rounds = 3;
    Con accInit = BigNatOps.packInteger(f, acc0, IS, IP, IN);
    Con incCon = BigNatOps.packInteger(f, inc, IS, IP, IN);
    long[] words = {0L, (long) rounds, 1L};
    String addBody = BigNatOps.encodeCountedProg(
        BigNatOps.COUNTED_OP_INT_ADD, 0, 0, 1,
        BigNatOps.COUNTED_OP_W_ADD, 0, 0, 2);
    Con outAdd =
        BigNatOps.runCountedIntegerLoop(
            f, BigNatOps.COUNTED_CMP_GE, accInit, new Object[] {incCon}, words.clone(), "", addBody);
    BigInteger expAdd = acc0.add(inc.multiply(BigInteger.valueOf(rounds)));
    check("w35b:countedAddGrowth", outAdd != null && decode(outAdd).equals(expAdd),
        "got=" + (outAdd == null ? "null(deopt)" : decode(outAdd)));

    // Subtraction where the accumulator is the smaller operand: the first
    // round borrows across a 17-limb invariant, growing the aliased register.
    BigInteger small = magOf(2L, 3L, 4L, 5L, 6L, 7L, 8L, 9L, 10L);
    BigInteger big =
        magOf(1L, 2L, 3L, 4L, 5L, 6L, 7L, 8L, 9L, 10L, 11L, 12L, 13L, 14L, 15L, 16L, 17L);
    Con smallInit = BigNatOps.packInteger(f, small, IS, IP, IN);
    Con bigCon = BigNatOps.packInteger(f, big, IS, IP, IN);
    long[] wordsSub = {0L, 1L, 1L};
    String subBody = BigNatOps.encodeCountedProg(
        BigNatOps.COUNTED_OP_INT_SUB, 0, 0, 1,
        BigNatOps.COUNTED_OP_W_ADD, 0, 0, 2);
    Con outSub =
        BigNatOps.runCountedIntegerLoop(
            f, BigNatOps.COUNTED_CMP_GE, smallInit, new Object[] {bigCon}, wordsSub, "", subBody);
    check("w35b:countedSubGrowth", outSub != null && decode(outSub).equals(small.subtract(big)),
        "got=" + (outSub == null ? "null(deopt)" : decode(outSub)));
  }

  // ------------------------------------------------------------ MVar shape

  /** Unmounted fiber: tryPutDirect/tryTake take the cross-thread CAS legs. */
  private static Fiber bareFiber() {
    return new Fiber(50_000, 1 << 16, false);
  }

  private static Fiber mounted(Scheduler sched, Capability cap) {
    Fiber f = new Fiber(50_000, 1 << 16, false);
    f.scheduler = sched;
    f.capId = 0;
    f.mountedCap = cap;
    return f;
  }

  private static Fiber parkedTaker(Scheduler sched, Capability cap) {
    Fiber t = mounted(sched, cap);
    t.pushInfo(Stop.frame(0, 1));
    t.next = ContinueResume.frame();
    return t;
  }

  private static void joinGuarded(Thread t, String name) throws InterruptedException {
    t.join(120_000);
    check("w35b:" + name + "-joins", !t.isAlive(), "thread still alive after 120s");
  }

  /** Two-thread ping-pong over the lock-free CAS legs; order is preserved. */
  private static void checkMVarPingPong() throws InterruptedException {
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
                  Integer v = Integer.valueOf(i);
                  while (mv.tryPutDirect(f, v) != 1L) {
                    Thread.yield();
                  }
                }
              } catch (Throwable t) {
                err.compareAndSet(null, t);
              }
            },
            "w35b-ping");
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
            "w35b-pong");
    producer.start();
    consumer.start();
    joinGuarded(producer, "pingPong-producer");
    joinGuarded(consumer, "pingPong-consumer");
    check("w35b:pingPong-noError", err.get() == null,
        err.get() == null ? "" : err.get().toString());
    check("w35b:pingPong-count", received.size() == n, "got=" + received.size());
    boolean ordered = received.size() == n;
    for (int i = 0; ordered && i < n; i++) {
      ordered = received.get(i).intValue() == i;
    }
    check("w35b:pingPong-ordered", ordered, "first mismatch");
    check("w35b:pingPong-empty", mv.isEmpty(), "");
  }

  /** Four producers and four takers: every value delivered exactly once. */
  private static void checkMVarMultiProducer() throws InterruptedException {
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
                    Integer v = Integer.valueOf(base + i);
                    while (mv.tryPutDirect(f, v) != 1L) {
                      Thread.yield();
                    }
                  }
                } catch (Throwable th) {
                  err.compareAndSet(null, th);
                }
              },
              "w35b-prod" + p);
      threads.add(t);
    }
    for (int c = 0; c < producers; c++) {
      final int takes = total / producers;
      Thread t =
          new Thread(
              () -> {
                try {
                  gate.await();
                  Fiber f = bareFiber();
                  for (int i = 0; i < takes; i++) {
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
              "w35b-cons" + c);
      threads.add(t);
    }
    for (Thread t : threads) {
      t.start();
    }
    gate.countDown();
    for (Thread t : threads) {
      joinGuarded(t, "multi-" + t.getName());
    }
    check("w35b:multi-noError", err.get() == null,
        err.get() == null ? "" : err.get().toString());
    check("w35b:multi-count", received.size() == total, "got=" + received.size());
    List<Integer> sorted = new ArrayList<>(received);
    Collections.sort(sorted);
    boolean exact = sorted.size() == total;
    for (int i = 0; exact && i < total; i++) {
      exact = sorted.get(i).intValue() == i;
    }
    check("w35b:multi-exactlyOnce", exact, "multiset mismatch");
    check("w35b:multi-empty", mv.isEmpty(), "");
  }

  /** Four parked takers are served strictly FIFO across four puts. */
  private static void checkMVarFifoFairness() {
    RtsSwitchPoints.resetForTests();
    Scheduler sched = new Scheduler(1);
    Capability cap = sched.caps.get(0);
    MVar mv = new MVar();
    Fiber[] takers = new Fiber[4];
    for (int i = 0; i < takers.length; i++) {
      takers[i] = parkedTaker(sched, cap);
      check("w35b:fifo-park[" + i + "]", mv.take(takers[i]) == Abi.BLOCK, "");
    }
    Fiber putter = mounted(sched, cap);
    String[] vals = {"v1", "v2", "v3", "v4"};
    for (int i = 0; i < vals.length; i++) {
      putter.r[1] = vals[i];
      check("w35b:fifo-put[" + i + "]", mv.put(putter) == Abi.CONTINUE, "");
      check("w35b:fifo-order[" + i + "]", vals[i].equals(takers[i].readHandoffRef(0)),
          "got=" + takers[i].readHandoffRef(0));
    }
    check("w35b:fifo-drained", mv.waiters() == 0 && mv.isEmpty(), "waiters=" + mv.waiters());
  }

  /**
   * {@code postWake} direct-vs-inbox: in fast-runtime mode with the carrier
   * dispatching, the wake applies synchronously with an empty inbox (no
   * allocation, no round-trip); otherwise the payload is published and the
   * wake flows through the inbox.
   */
  private static void checkMVarPostWake() {
    RtsSwitchPoints.resetForTests();
    boolean fast = Scheduler.isFastRuntime();
    Scheduler sched = new Scheduler(1);
    Capability cap = sched.caps.get(0);
    MVar mv = new MVar();
    Fiber taker = parkedTaker(sched, cap);
    check("w35b:postWake-park", mv.take(taker) == Abi.BLOCK, "");
    Fiber putter = mounted(sched, cap);
    if (fast) {
      cap.carrier = Thread.currentThread();
      cap.dispatchingFiber = putter;
      try {
        putter.r[1] = "direct";
        check("w35b:postWake-put", mv.put(putter) == Abi.CONTINUE, "");
        check("w35b:postWake-directReady",
            taker.state == FiberState.READY && taker.blockedOn == null && taker.waitToken == null,
            "state=" + taker.state);
        check("w35b:postWake-directPayload", "direct".equals(taker.readHandoffRef(0)),
            "r0=" + taker.readHandoffRef(0));
        check("w35b:postWake-inboxEmpty", cap.inbox.isEmpty(), "size=" + cap.inbox.size());
      } finally {
        cap.dispatchingFiber = null;
        cap.carrier = null;
      }
    } else {
      putter.r[1] = "inbox";
      check("w35b:postWake-put", mv.put(putter) == Abi.CONTINUE, "");
      check("w35b:postWake-payloadPublished", "inbox".equals(taker.readHandoffRef(0)),
          "r0=" + taker.readHandoffRef(0));
      check("w35b:postWake-inboxPending", !cap.inbox.isEmpty(), "inbox empty");
      check("w35b:postWake-stillBlocked", taker.state == FiberState.BLOCKED,
          "state=" + taker.state);
      cap.drainInbox();
      check("w35b:postWake-readyAfterDrain",
          taker.state == FiberState.READY && taker.blockedOn == null,
          "state=" + taker.state);
    }
  }

  /** Async cancel unlinks the middle waiter; later puts skip it exactly. */
  private static void checkMVarCancelScrub() {
    RtsSwitchPoints.resetForTests();
    Scheduler sched = new Scheduler(1);
    Capability cap = sched.caps.get(0);
    MVar mv = new MVar();
    Fiber t1 = parkedTaker(sched, cap);
    Fiber t2 = parkedTaker(sched, cap);
    Fiber t3 = parkedTaker(sched, cap);
    check("w35b:cancel-park1", mv.take(t1) == Abi.BLOCK, "");
    check("w35b:cancel-park2", mv.take(t2) == Abi.BLOCK, "");
    check("w35b:cancel-park3", mv.take(t3) == Abi.BLOCK, "");
    check("w35b:cancel-middle", mv.cancel(t2), "");
    check("w35b:cancel-again", !mv.cancel(t2), "");
    check("w35b:cancel-stranger", !mv.cancel(mounted(sched, cap)), "");
    check("w35b:cancel-unblocked",
        t2.state == FiberState.READY && t2.blockedOn == null && t2.waitToken == null,
        "state=" + t2.state);
    Fiber putter = mounted(sched, cap);
    putter.r[1] = "first";
    check("w35b:cancel-put1", mv.put(putter) == Abi.CONTINUE, "");
    check("w35b:cancel-t1gets", "first".equals(t1.readHandoffRef(0)),
        "r0=" + t1.readHandoffRef(0));
    putter.r[1] = "second";
    check("w35b:cancel-put2", mv.put(putter) == Abi.CONTINUE, "");
    check("w35b:cancel-t3gets", "second".equals(t3.readHandoffRef(0)),
        "r0=" + t3.readHandoffRef(0));
    check("w35b:cancel-t2untouched", t2.readHandoffRef(0) == null,
        "r0=" + t2.readHandoffRef(0));
    check("w35b:cancel-drained", mv.waiters() == 0 && mv.isEmpty(), "waiters=" + mv.waiters());
  }

  // ------------------------------------------------------------ STM shape

  /** Concurrent bank transfers: conservation of funds under real aborts. */
  private static void checkStmBankTransfer() throws InterruptedException {
    RtsSwitchPoints.resetForTests();
    final Scheduler sched = new Scheduler(1);
    final int accounts = 4;
    final long initial = 25_000L;
    final TVar[] acc = new TVar[accounts];
    for (int i = 0; i < accounts; i++) {
      acc[i] = Stm.newTVar(Long.valueOf(initial));
    }
    final int threads = 4;
    final int moves = 2_000;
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
                  Random rng = new Random(0xB4A5_0000L + id);
                  for (int m = 0; m < moves; m++) {
                    int a = rng.nextInt(accounts);
                    int b = rng.nextInt(accounts - 1);
                    if (b >= a) {
                      b++;
                    }
                    long amount = 1L + rng.nextInt(100);
                    for (;;) {
                      StmTxn txn = new StmTxn(StmTxn.NO_TRACE);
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
              "w35b-bank" + ti);
      workers.add(t);
    }
    for (Thread t : workers) {
      t.start();
    }
    gate.countDown();
    for (Thread t : workers) {
      joinGuarded(t, "bank-" + t.getName());
    }
    check("w35b:bank-noError", err.get() == null,
        err.get() == null ? "" : err.get().toString());
    check("w35b:bank-allCommitted", committed.get() == (long) threads * moves,
        "committed=" + committed.get());
    // Four threads over four accounts must have collided: the W35B optimistic
    // pre-lock validation only fires under genuine contention.
    check("w35b:bank-contended", aborts.get() > 0, "aborts=0 (no contention?)");
    Fiber reader = sched.newFiber(0);
    StmTxn audit = new StmTxn(StmTxn.NO_TRACE);
    long sum = 0L;
    for (int i = 0; i < accounts; i++) {
      long v = ((Long) audit.read(acc[i])).longValue();
      check("w35b:bank-nonNegative[" + i + "]", v >= 0L, "v=" + v);
      sum += v;
    }
    check("w35b:bank-auditCommits", audit.finish(reader, false) == StmTxn.Outcome.COMMITTED, "");
    check("w35b:bank-conservation", sum == (long) accounts * initial, "sum=" + sum);
  }

  /** Retry parks and a later commit wakes exactly once. */
  private static void checkStmRetryWake() {
    RtsSwitchPoints.resetForTests();
    List<String> t = new ArrayList<>();
    Scheduler sched = new Scheduler(1);
    TVar a = Stm.newTVar(0, t);
    Fiber f = sched.newFiber(0);
    StmTxn txn = new StmTxn(t);
    txn.read(a);
    check("w35b:retry-parks", txn.finish(f, true) == StmTxn.Outcome.RETRY, "f=" + f.state);
    check("w35b:retry-blocked", f.state == FiberState.BLOCKED, "state=" + f.state);
    Fiber w = sched.newFiber(0);
    StmTxn txn2 = new StmTxn(t);
    txn2.write(a, 1);
    check("w35b:retry-commit", txn2.finish(w, false) == StmTxn.Outcome.COMMITTED, t.toString());
    sched.caps.get(0).drainInbox();
    check("w35b:retry-ready",
        f.state == FiberState.READY && f.blockedOn == null && f.waitToken == null,
        "state=" + f.state);
  }

  /** Six TVars in one transaction ride the W35B flat commit; nine ride the general path. */
  private static void checkStmFlatAndGeneralCommit() {
    RtsSwitchPoints.resetForTests();
    Scheduler sched = new Scheduler(1);
    Fiber f = sched.newFiber(0);
    TVar[] six = new TVar[6];
    for (int i = 0; i < six.length; i++) {
      six[i] = Stm.newTVar(0, StmTxn.NO_TRACE);
    }
    StmTxn txn = new StmTxn(StmTxn.NO_TRACE);
    for (int i = 0; i < six.length; i++) {
      txn.read(six[i]);
      txn.write(six[i], Integer.valueOf(100 + i));
    }
    check("w35b:flat6-commits", txn.finish(f, false) == StmTxn.Outcome.COMMITTED, "");
    StmTxn audit = new StmTxn(StmTxn.NO_TRACE);
    for (int i = 0; i < six.length; i++) {
      check("w35b:flat6-value[" + i + "]",
          Integer.valueOf(100 + i).equals(audit.read(six[i])), "");
    }
    check("w35b:flat6-audit", audit.finish(f, false) == StmTxn.Outcome.COMMITTED, "");

    TVar[] nine = new TVar[9];
    for (int i = 0; i < nine.length; i++) {
      nine[i] = Stm.newTVar(0, StmTxn.NO_TRACE);
    }
    StmTxn txn9 = new StmTxn(StmTxn.NO_TRACE);
    for (int i = 0; i < nine.length; i++) {
      txn9.read(nine[i]);
      txn9.write(nine[i], Integer.valueOf(200 + i));
    }
    check("w35b:general9-commits", txn9.finish(f, false) == StmTxn.Outcome.COMMITTED, "");
    StmTxn audit9 = new StmTxn(StmTxn.NO_TRACE);
    for (int i = 0; i < nine.length; i++) {
      check("w35b:general9-value[" + i + "]",
          Integer.valueOf(200 + i).equals(audit9.read(nine[i])), "");
    }
    check("w35b:general9-audit", audit9.finish(f, false) == StmTxn.Outcome.COMMITTED, "");
  }

  // ------------------------------------------------------------ timings

  private static double timeNsPerOp(Runnable warm, Runnable op, long ops) {
    warm.run();
    long t0 = System.nanoTime();
    for (long i = 0; i < ops; i++) {
      op.run();
    }
    long dt = System.nanoTime() - t0;
    return (double) dt / (double) ops;
  }

  private static void checkTimings() {
    // MVar uncontended round-trip.
    final MVar mv = new MVar();
    final Fiber f = bareFiber();
    final Integer tok = Integer.valueOf(7);
    double mvarNs =
        timeNsPerOp(
            () -> {
              for (int i = 0; i < 1_000; i++) {
                while (mv.tryPutDirect(f, tok) != 1L) {
                  Thread.yield();
                }
                mv.tryTake(f);
              }
            },
            () -> {
              while (mv.tryPutDirect(f, tok) != 1L) {
                Thread.yield();
              }
              mv.tryTake(f);
            },
            20_000);
    System.out.println("w35b: mvar round-trip ns/op=" + mvarNs);
    check("w35b:time-mvar", mvarNs > 0.0 && mvarNs < 1_000_000.0, "ns/op=" + mvarNs);

    // BigNat 4-limb add.
    final Con ca4 = BigNatOps.packInteger(f, magOf(11L, 22L, 33L, 44L), IS, IP, IN);
    final Con cb4 = BigNatOps.packInteger(f, magOf(3L, 4L, 5L, 6L), IS, IP, IN);
    final Fiber fb = new Fiber(Abi.DEFAULT_FUEL, 1 << 20, false);
    double addNs =
        timeNsPerOp(
            () -> {
              for (int i = 0; i < 500; i++) {
                BigNatOps.integerAdd(fb, ca4, cb4, IS, IP, IN);
              }
            },
            () -> BigNatOps.integerAdd(fb, ca4, cb4, IS, IP, IN),
            5_000);
    System.out.println("w35b: integerAdd 4-limb ns/op=" + addNs);
    check("w35b:time-add", addNs > 0.0 && addNs < 1_000_000.0, "ns/op=" + addNs);

    // STM single-TVar write commit.
    final Scheduler sched = new Scheduler(1);
    final TVar tv = Stm.newTVar(0, StmTxn.NO_TRACE);
    final Fiber fs = sched.newFiber(0);
    final long[] counter = {0L};
    double stmNs =
        timeNsPerOp(
            () -> {
              for (int i = 0; i < 500; i++) {
                StmTxn txn = new StmTxn(StmTxn.NO_TRACE);
                txn.write(tv, Long.valueOf(i));
                txn.finish(fs, false);
              }
            },
            () -> {
              StmTxn txn = new StmTxn(StmTxn.NO_TRACE);
              txn.write(tv, Long.valueOf(counter[0]++));
              txn.finish(fs, false);
            },
            5_000);
    System.out.println("w35b: stm single-write commit ns/op=" + stmNs);
    check("w35b:time-stm", stmNs > 0.0 && stmNs < 1_000_000.0, "ns/op=" + stmNs);
  }

  public static void main(String[] args) throws Exception {
    passed = 0;
    checkBignum();
    checkCountedLoopPower();
    checkCountedAddSubGrowth();
    checkMVarPingPong();
    checkMVarMultiProducer();
    checkMVarFifoFairness();
    checkMVarPostWake();
    checkMVarCancelScrub();
    checkStmBankTransfer();
    checkStmRetryWake();
    checkStmFlatAndGeneralCommit();
    checkTimings();
    System.out.println("PASS Wave35BBignumMVarStmFastCheck (" + passed + " checks)");
  }
}
