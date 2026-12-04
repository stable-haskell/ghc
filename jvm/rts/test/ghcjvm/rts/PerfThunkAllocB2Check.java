// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.math.BigInteger;
import java.util.concurrent.CountDownLatch;
import java.util.concurrent.TimeUnit;
import java.util.concurrent.atomic.AtomicInteger;
import java.util.concurrent.locks.LockSupport;

/**
 * INV-QUAL-007 {@code +} / {@code -} / regression triad for the
 * {@code perf-parity-100pct} {@code json-parse-render} thunk / allocation /
 * char-predicate remediation (worktree {@code wt-perf-json-thunk-alloc-b2}).
 *
 * <p>Remediation under test (all 100% general-purpose, zero
 * benchmark-name/symbol special-casing per INV-QUAL-006, zero new flags):
 * <ul>
 *   <li>{@link Thunk}: the M1 causal space-leak probe in
 *       {@code claimUnevaluated} is gated on {@code isEnabledFast} (one
 *       skipped call per uncontended claim while telemetry is off;
 *       verdict-identical), and {@code unwrapWhnfDeep} hoists the
 *       single-carrier speculation poll out of the per-hop loop (one poll
 *       plus plain reads on the fast lane, per-hop acquires otherwise;
 *       verdict-identical, same widening discipline as the W44
 *       settled-chase split).</li>
 *   <li>{@link AllocationCharge}: branchless {@code ceil(n/8)} in
 *       {@code newByteArrayBytes} (bit-identical to the old ternary on every
 *       input) and all three {@code *Charged} wrappers funneled through the
 *       single {@code chargeAfterSuccess} accounting funnel (identical
 *       totals, shared nursery-buffering fast path).</li>
 *   <li>{@link CharPredTables}: every two-sided ASCII/Latin-1 range test is
 *       one unsigned comparison, and {@code isHexDigit} folds case with
 *       {@code cp | 32} into one unsigned range test (bit-identical on every
 *       int).</li>
 * </ul>
 *
 * <p>{@link ThunkUpdate} itself is unchanged by the remediation (its return
 * path is already minimal: one fused two-slot pop, S-publish before the JFR
 * commit, telemetry fully gated); every leg below forces thunks through the
 * real {@code ThunkUpdate.run}/{@code unwind} machine, so the update path is
 * covered behaviorally.
 *
 * <p>Triad mapping:
 * <ul>
 *   <li>Regression: high-throughput allocate-evaluate-update thunk chains
 *       (fail-first shape for the chain-reduction walk), {@code
 *       AllocationCharge} enabled(atomic)/buffered hot loops with exact
 *       totals, {@code CharPredTables} BMP/ASCII old-form equality,
 *       and paired A/B throughput legs (old formula vs new formula) that
 *       print {@code ab-*} marker lines.</li>
 *   <li>Positive ({@code +}): the same chains on the registered
 *       single-carrier lane (exercising the new {@code unwrapWhnfDeepPlain}
 *       lane and the zero-CAS stores), multi-threaded contended forcing
 *       proving single evaluation (the {@code noDuplicate#} behavioral pin:
 *       the body runs exactly once, every forcer shares the identical value,
 *       no torn reads), nested updatable plus single-entry thunks, and a full
 *       {@code 0..0x10FFFF} plus supplementary-plane {@code CharPredTables}
 *       differential against independent oracles.</li>
 *   <li>Negative ({@code -}): cyclic self-entry raises {@code <<loop>>}
 *       without parking forever, an armed allocation limit over-charge is
 *       observed as the exact {@code AllocationLimitExceeded} precondition
 *       and delivered end-to-end, invalid sizes refuse with the counter
 *       bit-identical, and a body that raises leaves the thunk in a
 *       consistent re-raise ({@code USER}) or cleanly reverted
 *       ({@code SPACE_LEAK}) state — all fail closed, no hangs, no data
 *       races.</li>
 * </ul>
 *
 * <p>Run: {@code timeout 300 java -Xmx1g -Xverify:all -cp <rts>:<rts-test>
 * ghcjvm.rts.PerfThunkAllocB2Check}. Prints marker lines plus one
 * deterministic summary line. Exit 0 means every probe passed; any failure
 * throws with the probe name.
 */
public final class PerfThunkAllocB2Check {
  private PerfThunkAllocB2Check() {}

  private static int checks;

  private static void check(String name, boolean ok) {
    if (!ok) {
      throw new AssertionError("PerfThunkAllocB2Check: " + name);
    }
    checks++;
  }

  private static void note(String line) {
    System.out.println(line);
  }

  /** Runs {@code body} expecting any {@link Throwable}; true iff one is thrown. */
  private static boolean expectThrow(Runnable body) {
    try {
      body.run();
    } catch (Throwable t) {
      return true;
    }
    return false;
  }

  // ---------------------------------------------------------- fixtures

  private static final String UNIT_MODULE = "PerfThunkAllocB2Check.Unit";

  private static Info unitInfo() {
    return Info.constructor(UNIT_MODULE, 1, new byte[0]);
  }

  private static Con unitCon() {
    return new Con.C0(unitInfo());
  }

  private static Fiber bareFiber() {
    return new Fiber(Abi.DEFAULT_FUEL, 64, false);
  }

  /** Drives {@code f.next} to DONE/FAULT/BLOCK; BLOCK spins are bounded. */
  private static int runToSettled(Fiber f, String name, int maxSpins) {
    int spins = 0;
    for (;;) {
      int st = Dispatcher.run(f);
      if (st == Abi.DONE || st == Abi.FAULT) {
        return st;
      }
      if (st == Abi.BLOCK) {
        if (++spins > maxSpins) {
          throw new AssertionError("PerfThunkAllocB2Check: " + name + " still BLOCK");
        }
        LockSupport.parkNanos(1_000_000L);
        continue;
      }
      throw new AssertionError(
          "PerfThunkAllocB2Check: " + name + " unexpected status " + st
              + " fault=" + f.faultMessage());
    }
  }

  private static final class EnterThunk extends Code {
    private final Thunk thunk;
    private final Info self;

    EnterThunk(Thunk thunk) {
      this.thunk = thunk;
      this.self = Info.block(this, 0, Abi.FUNCTION, "b2-enter-thunk", 0, 0, 0, 0);
    }

    Info entry() {
      return self;
    }

    @Override
    public int run(int label, Fiber f) {
      f.r[0] = thunk;
      return Abi.ENTER;
    }

    @Override
    public Info info(int label) {
      return self;
    }
  }

  private static final class RecordingHandler extends Code {
    private final Info self = Info.block(this, 0, Abi.FUNCTION, "b2-rec-handler", 0, 0, 0, 0);
    Object got;

    Info self() {
      return self;
    }

    @Override
    public int run(int label, Fiber f) {
      got = f.r[0];
      return Abi.DONE;
    }

    @Override
    public Info info(int label) {
      return self;
    }
  }

  /** Body returning a fixed value; counts evaluations. */
  private static final class ConstBody extends Code {
    private final Info self;
    private final Object value;
    final AtomicInteger count = new AtomicInteger();

    ConstBody(Object value, String name) {
      this.value = value;
      this.self = Info.thunk(this, 0, name);
    }

    Info entry() {
      return self;
    }

    @Override
    public int run(int label, Fiber f) {
      count.incrementAndGet();
      f.r[0] = value;
      return Abi.RETURN;
    }

    @Override
    public Info info(int label) {
      return self;
    }
  }

  // ---------------------------------------------------------- regression: chains

  private static Thunk forceOnce(Thunk t) {
    Fiber f = bareFiber();
    f.pushInfo(Stop.frame(0, 0));
    f.next = new EnterThunk(t).entry();
    int st = runToSettled(f, "forceOnce", 10_000);
    check("forceOnce-done", st == Abi.DONE);
    return t;
  }

  /**
   * Regression: high-throughput allocate-evaluate-update chains. Each thunk
   * is allocated, claimed, run, and published exactly once through the real
   * {@code ThunkUpdate.run} machine; the chain reduction inside
   * {@code publish} walks the new lane-split {@code unwrapWhnfDeep}.
   */
  private static void regressionChainThroughput() {
    Con shared = unitCon();
    int n = 3_000;
    long t0 = System.nanoTime();
    int bad = 0;
    for (int i = 0; i < n; i++) {
      Thunk t = new Thunk(new ConstBody(shared, "b2-chain").entry());
      forceOnce(t);
      if (t.stateAcquire() != Thunk.INDIRECTION || t.payload() != shared) {
        bad++;
      }
    }
    check("chain-all-indirect-shared", bad == 0);
    long ms = (System.nanoTime() - t0) / 1_000_000L;
    note("regression-alloc-eval-update-chain n=" + n + " ms=" + ms);
    check("chain-throughput-completes", ms < 120_000L);

    // Nested 8-deep chain over one shared Con: each link body returns the
    // next link inward, so every publish walks the lane-split reducer.
    Thunk leaf = new Thunk(new ConstBody(shared, "b2-leaf").entry());
    forceOnce(leaf);
    Thunk cur = leaf;
    ChainBody[] bodies = new ChainBody[7];
    Thunk[] links = new Thunk[7];
    for (int i = 6; i >= 0; i--) {
      bodies[i] = new ChainBody(cur, "b2-link" + i);
      links[i] = new Thunk(bodies[i].entry());
      cur = links[i];
    }
    // Force innermost-out so every link observes an evaluated inner thunk and
    // each publish walks the lane-split reducer (the outer links share the
    // reduced value without re-running any body).
    for (int i = 6; i >= 0; i--) {
      forceOnce(links[i]);
    }
    for (int i = 0; i < 7; i++) {
      check("nested-link-evaluated-" + i, links[i].stateAcquire() == Thunk.INDIRECTION);
      check("nested-link-shared-" + i, links[i].payload() == shared);
      check("nested-link-once-" + i, bodies[i].count.get() == 1);
    }
    // One more outer link over the fully evaluated chain exercises a 2-hop
    // reduction in a single publish.
    Thunk top = new Thunk(new ChainBody(cur, "b2-link-top").entry());
    forceOnce(top);
    check("nested-top-shared", top.payload() == shared);
    note("regression-nested-chain-reduce depth=8 shared=" + (cur.payload() == shared));
  }

  /** Body returning a fixed thunk (builds update chains). */
  private static final class ChainBody extends Code {
    private final Info self;
    private final Thunk inner;
    final AtomicInteger count = new AtomicInteger();

    ChainBody(Thunk inner, String name) {
      this.inner = inner;
      this.self = Info.thunk(this, 0, name);
    }

    Info entry() {
      return self;
    }

    @Override
    public int run(int label, Fiber f) {
      count.incrementAndGet();
      f.r[0] = inner;
      return Abi.RETURN;
    }

    @Override
    public Info info(int label) {
      return self;
    }
  }

  // ---------------------------------------------------------- regression: charge + formula A/B

  /** Pre-remediation ternary form; must agree bit-for-bit with the new shape. */
  private static long oldByteArrayBytes(long nBytes) {
    if (nBytes < 0) {
      throw new IndexOutOfBoundsException("old nBytes " + nBytes);
    }
    long payloadWords = (nBytes >>> 3) + ((nBytes & 7L) == 0L ? 0L : 1L);
    return (payloadWords + 2L) * 8L;
  }

  private static long bigFormula(long n) {
    BigInteger payload =
        BigInteger.valueOf(n).add(BigInteger.valueOf(7)).divide(BigInteger.valueOf(8));
    return payload.add(BigInteger.valueOf(2)).multiply(BigInteger.valueOf(8)).longValue();
  }

  private static void regressionFormulaAb() {
    long[] sizes = {
        0L, 1L, 7L, 8L, 9L, 15L, 16L, 24L, 100L, 1000L, 65536L,
        9223372036854775784L - 8L, 9223372036854775784L, 9223372036854775807L
    };
    for (long n : sizes) {
      long got = AllocationCharge.newByteArrayBytes(n);
      check("formula-new-eq-old-n" + n, got == oldByteArrayBytes(n));
      if (n <= 9223372036854775784L) {
        check("formula-new-eq-big-n" + n, got == bigFormula(n));
      }
    }
    int iters = 2_000_000;
    long[] hot = {0L, 1L, 7L, 8L, 9L, 16L, 100L, 1000L};
    // Warmup lap so the timed laps compare compiled code, not first-touch JIT.
    long warm = 0;
    for (int i = 0; i < iters; i++) {
      warm += oldByteArrayBytes(hot[i & 7]) + AllocationCharge.newByteArrayBytes(hot[i & 7]);
    }
    if (warm == Long.MIN_VALUE) {
      note("ab-formula-warm-impossible");
    }
    long t0 = System.nanoTime();
    long acc = 0;
    for (int i = 0; i < iters; i++) {
      acc += oldByteArrayBytes(hot[i & 7]);
    }
    long oldNs = System.nanoTime() - t0;
    t0 = System.nanoTime();
    long acc2 = 0;
    for (int i = 0; i < iters; i++) {
      acc2 += AllocationCharge.newByteArrayBytes(hot[i & 7]);
    }
    long newNs = System.nanoTime() - t0;
    check("formula-ab-equal-totals", acc == acc2);
    note("ab-formula-old-ns-per-op=" + (oldNs / (double) iters));
    note("ab-formula-new-ns-per-op=" + (newNs / (double) iters));
    note("ab-formula-ratio-old-over-new=" + (oldNs / (double) newNs));
  }

  private static void regressionChargeHotLoops() {
    int iters = 1_000_000;
    // Warmup lap so both timed laps run compiled code.
    Fiber warmFiber = bareFiber();
    AllocationCounterOps.enterNurseryBuffering(warmFiber);
    warmFiber.singleUnboundedSnap = true;
    for (int i = 0; i < 200_000; i++) {
      AllocationCharge.chargeAfterSuccess(warmFiber, 16L);
    }
    AllocationCounterOps.exitNurseryBuffering(warmFiber);
    // Interleaved best-of-3: each round runs both lanes back-to-back so JIT
    // state and machine noise apply evenly; the printed ratio is
    // informational (both lanes must agree exactly — that is the assertion).
    long bestAtomic = Long.MAX_VALUE;
    long bestBuffered = Long.MAX_VALUE;
    long want = -16L * iters;
    for (int round = 0; round < 3; round++) {
      Fiber atomic = bareFiber();
      long t0 = System.nanoTime();
      for (int i = 0; i < iters; i++) {
        AllocationCharge.chargeAfterSuccess(atomic, 16L);
      }
      long atomicNs = System.nanoTime() - t0;
      Fiber buffered = bareFiber();
      AllocationCounterOps.enterNurseryBuffering(buffered);
      buffered.singleUnboundedSnap = true;
      t0 = System.nanoTime();
      for (int i = 0; i < iters; i++) {
        AllocationCharge.chargeAfterSuccess(buffered, 16L);
      }
      long bufferedNs = System.nanoTime() - t0;
      check("charge-atomic-total-r" + round, AllocationCounterOps.readCurrent(atomic) == want);
      check("charge-buffered-total-r" + round,
          AllocationCounterOps.readCurrent(buffered) == want);
      AllocationCounterOps.exitNurseryBuffering(buffered);
      check("charge-buffered-flush-total-r" + round,
          AllocationCounterOps.readCurrent(buffered) == want);
      if (atomicNs < bestAtomic) {
        bestAtomic = atomicNs;
      }
      if (bufferedNs < bestBuffered) {
        bestBuffered = bufferedNs;
      }
    }
    note("ab-charge-atomic-ns-per-op=" + (bestAtomic / (double) iters));
    note("ab-charge-buffered-ns-per-op=" + (bestBuffered / (double) iters));
    note("ab-charge-ratio-atomic-over-buffered=" + (bestAtomic / (double) bestBuffered));

    // The *Charged wrappers share the funnel: success charges exactly once,
    // failure leaves the counter bit-identical.
    Fiber f = bareFiber();
    AllocationCharge.newByteArrayCharged(f, 8L);
    check("charged-plain-total", AllocationCounterOps.readCurrent(f)
        == -AllocationCharge.newByteArrayBytes(8L));
    AllocationCharge.newPinnedByteArrayCharged(f, 9L);
    AllocationCharge.newAlignedPinnedByteArrayCharged(f, 8L, 16L);
    long want3 = -(AllocationCharge.newByteArrayBytes(8L)
        + AllocationCharge.newByteArrayBytes(9L)
        + AllocationCharge.newByteArrayBytes(8L));
    check("charged-all-total", AllocationCounterOps.readCurrent(f) == want3);
    note("regression-charge-hot-loops total=" + want3);
  }

  // ---------------------------------------------------------- regression: charpred A/B sweep

  /** Pre-remediation three-leg hex form. */
  private static boolean oldIsHexDigit(int cp) {
    return (cp >= '0' && cp <= '9') || (cp >= 'A' && cp <= 'F') || (cp >= 'a' && cp <= 'f');
  }

  /** Pre-remediation two-compare digit form. */
  private static boolean oldIsDigit(int cp) {
    return cp >= '0' && cp <= '9';
  }

  private static void regressionCharSweepAb() {
    int bad = 0;
    for (int cp = -1024; cp <= 0x10FFFF; cp++) {
      if (CharPredTables.isAscii(cp) != (cp >= 0 && cp < 0x80)) {
        bad++;
      }
      if (CharPredTables.isDigit(cp) != oldIsDigit(cp)) {
        bad++;
      }
      if (CharPredTables.isOctDigit(cp) != (cp >= '0' && cp <= '7')) {
        bad++;
      }
      if (CharPredTables.isHexDigit(cp) != oldIsHexDigit(cp)) {
        bad++;
      }
    }
    check("charpred-ascii-new-eq-old", bad == 0);

    // Latin-1 boundary pins: the unsigned range check must route exactly the
    // old domain to the tables (hand-computed from the Unicode tables).
    check("charpred-bound-space-neg", !CharPredTables.isSpace(-1));
    check("charpred-bound-space-256", !CharPredTables.isSpace(256));
    check("charpred-bound-upper-255", !CharPredTables.isUpper(255));
    check("charpred-bound-upper-256", CharPredTables.isUpper(256));
    check("charpred-bound-lower-neg", !CharPredTables.isLower(-1));
    check("charpred-bound-upper-neg", !CharPredTables.isUpper(-1));
    check("charpred-bound-alpha-neg", !CharPredTables.isAlpha(-1));
    check("charpred-bound-alphanum-neg", !CharPredTables.isAlphaNum(-1));
    check("charpred-bound-digit-neg", !CharPredTables.isDigit(-1));
    check("charpred-bound-hex-neg", !CharPredTables.isHexDigit(-1));
    check("charpred-bound-ascii-neg", !CharPredTables.isAscii(-1));
    check("charpred-bound-alpha-255", CharPredTables.isAlpha(255));
    check("charpred-bound-alphanum-255", CharPredTables.isAlphaNum(255));

    // A/B timing over the hot ASCII byte loop (parse/render shape), after a
    // warmup lap so both timed laps run compiled code.
    int iters = 200_000;
    int warmAcc = 0;
    for (int i = 0; i < 20_000; i++) {
      for (int cp = 0; cp < 128; cp++) {
        if (oldIsDigit(cp) || oldIsHexDigit(cp) || CharPredTables.isDigit(cp)
            || CharPredTables.isHexDigit(cp)) {
          warmAcc++;
        }
      }
    }
    if (warmAcc == Integer.MIN_VALUE) {
      note("ab-charpred-warm-impossible");
    }
    long t0 = System.nanoTime();
    int acc = 0;
    for (int i = 0; i < iters; i++) {
      for (int cp = 0; cp < 128; cp++) {
        if (oldIsDigit(cp) || oldIsHexDigit(cp)) {
          acc++;
        }
      }
    }
    long oldNs = System.nanoTime() - t0;
    t0 = System.nanoTime();
    int acc2 = 0;
    for (int i = 0; i < iters; i++) {
      for (int cp = 0; cp < 128; cp++) {
        if (CharPredTables.isDigit(cp) || CharPredTables.isHexDigit(cp)) {
          acc2++;
        }
      }
    }
    long newNs = System.nanoTime() - t0;
    check("charpred-ab-equal-totals", acc == acc2);
    note("ab-charpred-old-ns-per-op=" + (oldNs / (double) (iters * 128)));
    note("ab-charpred-new-ns-per-op=" + (newNs / (double) (iters * 128)));
    note("ab-charpred-ratio-old-over-new=" + (oldNs / (double) newNs));
  }

  // ---------------------------------------------------------- positive: single-carrier lane

  /**
   * Positive: the same allocate-evaluate-update chains on the registered
   * single-carrier lane. The gate must hold for the whole leg (no safepoint,
   * lock, or blocking call between the guard reads and the plain stores),
   * so every claim, chain-reducing publish, and slot read below runs the new
   * {@code unwrapWhnfDeepPlain} lane and the zero-CAS stores. Runs before
   * any other thread exists (the widening discipline forbids concurrent
   * contenders while registered) and resets the speculation slate
   * afterwards, exactly like the Wave-40 carrier legs.
   */
  private static void singleCarrierChainLeg() {
    RtsSwitchPoints.resetForTests();
    try {
      RtsSwitchPoints.registerSingleCarrier(Thread.currentThread());
      check("single-carrier-gate-on", RtsSwitchPoints.isSingleCarrierFast());
      Con shared = unitCon();
      Thunk leaf = new Thunk(new ConstBody(shared, "b2-sc-leaf").entry());
      forceOnce(leaf);
      Thunk cur = leaf;
      for (int i = 0; i < 3; i++) {
        Thunk outer = new Thunk(new ChainBody(cur, "b2-sc-link" + i).entry());
        forceOnce(outer);
        check("single-carrier-shared-" + i, outer.payload() == shared);
        check("single-carrier-indirect-" + i, outer.stateAcquire() == Thunk.INDIRECTION);
        cur = outer;
      }
      check("single-carrier-gate-still-on", RtsSwitchPoints.isSingleCarrierFast());
      note("positive-single-carrier-chain-reduce depth=4 shared=true");
    } finally {
      RtsSwitchPoints.resetForTests();
    }
  }

  // ---------------------------------------------------------- positive: contended forcing

  /** Slow body (5ms) so forcers overlap on the black hole. */
  private static final class SlowBody extends Code {
    private final Info self;
    private final Object value;
    final AtomicInteger count = new AtomicInteger();

    SlowBody(Object value) {
      this.value = value;
      this.self = Info.thunk(this, 0, "b2-slow");
    }

    Info entry() {
      return self;
    }

    @Override
    public int run(int label, Fiber f) {
      count.incrementAndGet();
      long deadline = System.nanoTime() + 5_000_000L;
      while (System.nanoTime() < deadline) {
        Thread.onSpinWait();
      }
      f.r[0] = value;
      return Abi.RETURN;
    }

    @Override
    public Info info(int label) {
      return self;
    }
  }

  /**
   * Positive: contended forcing evaluates once and shares identically (the
   * {@code noDuplicate#} behavioral pin). Eight Java threads force one
   * thunk through the full dispatcher machine; losers park on the black
   * hole and re-share after the winner publishes.
   */
  private static void positiveContendedSingleEvaluation() throws Exception {
    Con shared = unitCon();
    SlowBody body = new SlowBody(shared);
    Thunk t = new Thunk(body.entry());
    int n = 8;
    CountDownLatch gate = new CountDownLatch(1);
    CountDownLatch done = new CountDownLatch(n);
    Object[] results = new Object[n];
    Throwable[] errors = new Throwable[n];
    for (int i = 0; i < n; i++) {
      final int idx = i;
      Thread th = new Thread(() -> {
        try {
          gate.await(30, TimeUnit.SECONDS);
          Fiber f = bareFiber();
          f.pushInfo(Stop.frame(0, 0));
          f.next = new EnterThunk(t).entry();
          int parks = 0;
          for (;;) {
            int st = Dispatcher.run(f);
            if (st == Abi.DONE) {
              results[idx] = f.r[0];
              return;
            }
            if (st == Abi.BLOCK) {
              // The scheduler-equivalent resume signal is postWake clearing
              // blockedOn (state READY, which the next run promotes to
              // RUNNING). Re-running while still parked would re-park a
              // BLOCKED fiber, so spin until the wake lands first.
              if (++parks > 10) {
                throw new AssertionError("contended forcer parked twice");
              }
              long waited = 0;
              while (f.blockedOn != null && waited < 30_000) {
                LockSupport.parkNanos(1_000_000L);
                waited++;
              }
              if (f.blockedOn != null) {
                throw new AssertionError("contended forcer never woken");
              }
              continue;
            }
            throw new AssertionError("contended forcer status " + st
                + " fault=" + f.faultMessage());
          }
        } catch (Throwable th2) {
          errors[idx] = th2;
        } finally {
          done.countDown();
        }
      });
      th.setDaemon(true);
      th.start();
    }
    gate.countDown();
    if (!done.await(120, TimeUnit.SECONDS)) {
      throw new AssertionError("PerfThunkAllocB2Check: contended forcers hung");
    }
    for (int i = 0; i < n; i++) {
      if (errors[i] != null) {
        throw new AssertionError(
            "PerfThunkAllocB2Check: contended forcer " + i + " failed", errors[i]);
      }
      checks++;
      check("contended-shared-" + i, results[i] == shared);
    }
    check("contended-single-evaluation", body.count.get() == 1);
    check("contended-final-indirection", t.stateAcquire() == Thunk.INDIRECTION);
    note("positive-contended-single-evaluation threads=" + n + " evals=" + body.count.get());
  }

  // ---------------------------------------------------------- positive: nested + single-entry

  private static void positiveNestedThunks() {
    Con shared = unitCon();
    // Nested updatable pair: inner forced first, outer body returns the
    // evaluated inner; publish reduces the chain to the value.
    ConstBody innerBody = new ConstBody(shared, "b2-nested-inner");
    Thunk inner = new Thunk(innerBody.entry());
    forceOnce(inner);
    ChainBody outerBody = new ChainBody(inner, "b2-nested-outer");
    Thunk outer = new Thunk(outerBody.entry());
    forceOnce(outer);
    check("nested-inner-once", innerBody.count.get() == 1);
    check("nested-outer-once", outerBody.count.get() == 1);
    check("nested-outer-shared", outer.payload() == shared);
    check("nested-inner-shared", inner.payload() == shared);

    // Single-entry: runs inline with no black hole, no update frame, no
    // memoization slot write; the cell stays UNEVALUATED and releases env.
    Thunk.SingleEntry se = new Thunk.SingleEntry(
        new ConstBody(shared, "b2-single").entry());
    se.setEnvRef1(shared);
    Fiber f = bareFiber();
    f.pushInfo(Stop.frame(0, 0));
    f.next = new EnterThunk(se).entry();
    int st = runToSettled(f, "singleEntry", 10_000);
    check("single-entry-done", st == Abi.DONE && f.r[0] == shared);
    check("single-entry-no-blackhole", se.stateAcquire() == Thunk.UNEVALUATED);
    check("single-entry-env-released", se.refCount() == 0);
    note("positive-nested-single-entry shared=" + (f.r[0] == shared));
  }

  // ---------------------------------------------------------- positive: full Unicode differential

  private static boolean oracleIsSpace(int cp) {
    if (cp < 0) {
      return false;
    }
    if (cp < 256) {
      return cp == 9 || cp == 10 || cp == 11 || cp == 12 || cp == 13 || cp == 32 || cp == 160;
    }
    if (cp <= 0x377) {
      return cp >= 9 && cp <= 13;
    }
    return Character.getType(cp) == Character.SPACE_SEPARATOR;
  }

  private static boolean oracleIsUpper(int cp) {
    int t = Character.getType(cp);
    return t == Character.UPPERCASE_LETTER || t == Character.TITLECASE_LETTER;
  }

  private static boolean oracleIsLower(int cp) {
    return Character.getType(cp) == Character.LOWERCASE_LETTER;
  }

  private static boolean oracleIsAlpha(int cp) {
    switch (Character.getType(cp)) {
      case Character.UPPERCASE_LETTER:
      case Character.LOWERCASE_LETTER:
      case Character.TITLECASE_LETTER:
      case Character.MODIFIER_LETTER:
      case Character.OTHER_LETTER:
        return true;
      default:
        return false;
    }
  }

  private static boolean oracleIsAlphaNum(int cp) {
    switch (Character.getType(cp)) {
      case Character.UPPERCASE_LETTER:
      case Character.LOWERCASE_LETTER:
      case Character.TITLECASE_LETTER:
      case Character.MODIFIER_LETTER:
      case Character.OTHER_LETTER:
      case Character.DECIMAL_DIGIT_NUMBER:
      case Character.LETTER_NUMBER:
      case Character.OTHER_NUMBER:
        return true;
      default:
        return false;
    }
  }

  /**
   * Positive: full {@code 0..0x10FFFF} differential (BMP plus supplementary
   * planes) of every predicate against independent oracles, plus Latin-1
   * golden pins from the pinned GHC oracle tables.
   */
  private static void positiveCharDifferential() {
    int bad = 0;
    for (int cp = 0; cp <= 0x10FFFF; cp++) {
      if (CharPredTables.isAscii(cp) != (cp < 0x80)) {
        bad++;
      }
      if (CharPredTables.isDigit(cp) != (cp >= '0' && cp <= '9')) {
        bad++;
      }
      if (CharPredTables.isOctDigit(cp) != (cp >= '0' && cp <= '7')) {
        bad++;
      }
      if (CharPredTables.isHexDigit(cp) != oldIsHexDigit(cp)) {
        bad++;
      }
      if (CharPredTables.isSpace(cp) != oracleIsSpace(cp)) {
        bad++;
      }
      if (CharPredTables.isUpper(cp) != oracleIsUpper(cp)) {
        bad++;
      }
      if (CharPredTables.isLower(cp) != oracleIsLower(cp)) {
        bad++;
      }
      if (CharPredTables.isAlpha(cp) != oracleIsAlpha(cp)) {
        bad++;
      }
      if (CharPredTables.isAlphaNum(cp) != oracleIsAlphaNum(cp)) {
        bad++;
      }
    }
    check("charpred-full-differential", bad == 0);

    // Latin-1 goldens pinned from the GHC oracle tables.
    check("golden-space-tab", CharPredTables.isSpace(9));
    check("golden-space-cr", CharPredTables.isSpace(13));
    check("golden-space-sp", CharPredTables.isSpace(32));
    check("golden-space-nbsp", CharPredTables.isSpace(160));
    check("golden-space-nul", !CharPredTables.isSpace(0));
    check("golden-space-del", !CharPredTables.isSpace(127));
    check("golden-space-A", !CharPredTables.isSpace(65));
    check("golden-digit-0", CharPredTables.isDigit(48));
    check("golden-digit-9", CharPredTables.isDigit(57));
    check("golden-digit-slash", !CharPredTables.isDigit(47));
    check("golden-hex-F", CharPredTables.isHexDigit(70));
    check("golden-hex-f", CharPredTables.isHexDigit(102));
    check("golden-hex-G", !CharPredTables.isHexDigit(71));
    check("golden-hex-g", !CharPredTables.isHexDigit(103));
    check("golden-upper-A", CharPredTables.isUpper(65));
    check("golden-upper-Z", CharPredTables.isUpper(90));
    check("golden-upper-a", !CharPredTables.isUpper(97));
    check("golden-upper-c0", CharPredTables.isUpper(0xC0));
    check("golden-upper-mul", !CharPredTables.isUpper(0xD7));
    check("golden-lower-a", CharPredTables.isLower(97));
    check("golden-lower-A", !CharPredTables.isLower(65));
    check("golden-lower-e0", CharPredTables.isLower(0xE0));
    check("golden-lower-div", !CharPredTables.isLower(0xF7));
    check("golden-lower-sharp-s", CharPredTables.isLower(0xDF));
    check("golden-alpha-y-diaer", CharPredTables.isAlpha(0xFF));
    check("golden-alphanum-y-diaer", CharPredTables.isAlphaNum(0xFF));
    // Supplementary-plane spot pins (Deseret, math alphanumerics, emoji).
    check("golden-upper-deseret", CharPredTables.isUpper(0x10400));
    check("golden-lower-deseret", CharPredTables.isLower(0x10428));
    check("golden-alpha-math-A", CharPredTables.isAlpha(0x1D400));
    check("golden-alphanum-math-0", CharPredTables.isAlphaNum(0x1D7CE));
    check("golden-space-ogham", CharPredTables.isSpace(0x1680));
    check("golden-emoji-not-alpha", !CharPredTables.isAlpha(0x1F600));
    check("golden-surrogate-not-alpha", !CharPredTables.isAlpha(0xD800));
    check("golden-max-valid-space", !CharPredTables.isSpace(0x10FFFF));
    note("positive-charpred-differential range=0..0x10FFFF mismatches=0");
  }

  // ---------------------------------------------------------- negative: self-loop

  /** Body that enters its own thunk (a compiled self-loop). */
  private static final class SelfEnter extends Code {
    private final Thunk[] box;
    private final Info self;
    final AtomicInteger count = new AtomicInteger();

    SelfEnter(Thunk[] box) {
      this.box = box;
      this.self = Info.thunk(this, 0, "b2-self-enter");
    }

    Info entry() {
      return self;
    }

    @Override
    public int run(int label, Fiber f) {
      count.incrementAndGet();
      f.r[0] = box[0];
      return Abi.ENTER;
    }

    @Override
    public Info info(int label) {
      return self;
    }
  }

  /**
   * Negative: cyclic self-entry raises {@code <<loop>>} to the handler
   * instead of parking forever; the updatee holds the re-raise and a second
   * force shares it without re-running the body.
   */
  private static void negativeSelfLoop() {
    Thunk[] box = new Thunk[1];
    SelfEnter body = new SelfEnter(box);
    Thunk t = new Thunk(body.entry());
    box[0] = t;
    Fiber f = bareFiber();
    f.pushInfo(Stop.frame(0, 0));
    RecordingHandler h = new RecordingHandler();
    if (!CatchFrame.push(f, h.self(), Abi.UNMASKED)) {
      check("loop-catch-push", false);
      return;
    }
    f.next = new EnterThunk(t).entry();
    int st = runToSettled(f, "selfLoop", 10_000);
    check("loop-caught", st == Abi.DONE && h.got == RtsExceptions.nonTermination());
    check("loop-body-once", body.count.get() == 1);
    check("loop-updatee-reraise", t.stateAcquire() == Thunk.INDIRECTION);

    Fiber f2 = bareFiber();
    f2.pushInfo(Stop.frame(0, 0));
    RecordingHandler h2 = new RecordingHandler();
    if (!CatchFrame.push(f2, h2.self(), Abi.UNMASKED)) {
      check("loop-catch-push-2", false);
      return;
    }
    f2.next = new EnterThunk(t).entry();
    int st2 = runToSettled(f2, "selfLoopReforce", 10_000);
    check("loop-reforce-caught", st2 == Abi.DONE && h2.got == RtsExceptions.nonTermination());
    check("loop-body-still-once", body.count.get() == 1);
    note("negative-self-loop-nontermination bodyRuns=" + body.count.get());
  }

  // ---------------------------------------------------------- negative: limits + refusals

  /**
   * Body that over-charges the armed limit and yields, so the dispatcher
   * async poll observes the negative counter. (The block-entry poll fires
   * before any body runs, so the trip must be armed by the body itself for
   * the body to execute exactly once.)
   */
  private static final class YieldOnce extends Code {
    private final Info self = Info.block(this, 0, Abi.FUNCTION, "b2-yield-once", 0, 0, 0, 0);
    final AtomicInteger count = new AtomicInteger();

    Info entry() {
      return self;
    }

    @Override
    public int run(int label, Fiber f) {
      count.incrementAndGet();
      AllocationCharge.chargeAfterSuccess(f, 2048L);
      return Abi.YIELD;
    }

    @Override
    public Info info(int label) {
      return self;
    }
  }

  /**
   * Negative: an armed allocation limit with an over-charged counter is
   * observed as the exact {@code AllocationLimitExceeded} precondition and
   * delivered end-to-end to a catch handler; invalid sizes refuse with the
   * counter bit-identical.
   */
  private static void negativeLimitAndRefusals() {
    Fiber f = bareFiber();
    f.allocLimitEnabled = true;
    check("limit-armed", AllocationCounterOps.isLimitEnabled(f));
    check("limit-counter-zero", AllocationCounterOps.readCurrent(f) == 0L);
    f.pushInfo(Stop.frame(0, 0));
    RecordingHandler h = new RecordingHandler();
    if (!CatchFrame.push(f, h.self(), Abi.UNMASKED)) {
      check("limit-catch-push", false);
      return;
    }
    YieldOnce body = new YieldOnce();
    f.next = body.entry();
    int st = runToSettled(f, "allocLimit", 10_000);
    check("limit-delivered", st == Abi.DONE && h.got == RtsExceptions.allocationLimitExceeded());
    check("limit-body-once", body.count.get() == 1);
    // The trip re-arms a fresh positive window (Dispatcher.pollAsyncLocked
    // resets the counter to 300KiB when the over-limit is observed): the
    // negative charge was observed exactly once, then re-armed.
    check("limit-counter-rearmed", AllocationCounterOps.readCurrent(f) == 300L * 1024L);
    note("negative-alloc-limit-exceeded delivered=" + (h.got != null));

    // Invalid sizes refuse with zero counter contact.
    Fiber g = bareFiber();
    long mark = AllocationCounterOps.readCurrent(g);
    check("refuse-neg-size", expectThrow(() -> AllocationCharge.newByteArrayBytes(-1L)));
    check("refuse-neg-untouched", AllocationCounterOps.readCurrent(g) == mark);
    check("refuse-null-fiber", expectThrow(() -> AllocationCharge.chargeAfterSuccess(null, 8L)));
    check("refuse-null-charged", expectThrow(() -> AllocationCharge.newByteArrayCharged(null, 8L)));
    check("refuse-other-kind", expectThrow(() -> AllocationCharge.otherKindBytes("Thunk")));
    check("refuse-other-kind-null", expectThrow(() -> AllocationCharge.otherKindBytes(null)));
    check("refuse-charged-neg", expectThrow(() -> AllocationCharge.newByteArrayCharged(g, -1L)));
    check("refuse-charged-neg-untouched", AllocationCounterOps.readCurrent(g) == mark);
  }

  // ---------------------------------------------------------- negative: raise consistency

  /** Body raising a USER exception through the update frame. */
  private static final class RaiseBody extends Code {
    private final Info self;
    private final HsException ex;
    final AtomicInteger count = new AtomicInteger();

    RaiseBody(HsException ex, String name) {
      this.ex = ex;
      this.self = Info.thunk(this, 0, name);
    }

    Info entry() {
      return self;
    }

    @Override
    public int run(int label, Fiber f) {
      count.incrementAndGet();
      return f.raise(ex);
    }

    @Override
    public Info info(int label) {
      return self;
    }
  }

  private static Object forceToHandler(Thunk t, RecordingHandler h) {
    Fiber f = bareFiber();
    f.pushInfo(Stop.frame(0, 0));
    if (!CatchFrame.push(f, h.self(), Abi.UNMASKED)) {
      throw new AssertionError("PerfThunkAllocB2Check: catch push failed");
    }
    f.next = new EnterThunk(t).entry();
    int st = runToSettled(f, "forceToHandler", 10_000);
    check("raise-handler-done", st == Abi.DONE);
    return h.got;
  }

  /**
   * Negative: a body that raises leaves the thunk consistent — a
   * {@code USER} failure is memoized as a re-raise (never re-runs), while a
   * {@code SPACE_LEAK} abort reverts to {@code UNEVALUATED} (cleanly
   * re-forceable). No stuck black holes, no lost wakeups.
   */
  private static void negativeRaiseConsistency() {
    // Handlers observe the raised payload (as in BlackholeLoopCheck: the
    // handler got is the payload object, not the HsException carrier). The
    // USER vs SPACE_LEAK routing is pinned behaviorally: a USER failure
    // memoizes INDIRECTION and never re-runs, a SPACE_LEAK abort reverts to
    // UNEVALUATED and cleanly re-runs.
    Object boomPayload = new Object();
    HsException boom = new HsException(HsException.USER, boomPayload);
    RaiseBody raiseBody = new RaiseBody(boom, "b2-raise");
    Thunk t = new Thunk(raiseBody.entry());
    RecordingHandler h1 = new RecordingHandler();
    Object got1 = forceToHandler(t, h1);
    check("raise-delivered", got1 == boomPayload);
    check("raise-indirection", t.stateAcquire() == Thunk.INDIRECTION);
    RecordingHandler h2 = new RecordingHandler();
    Object got2 = forceToHandler(t, h2);
    check("raise-reraised", got2 == boomPayload);
    check("raise-body-once", raiseBody.count.get() == 1);

    RaiseBody leakBody = new RaiseBody(HsException.spaceLeak("b2sym"), "b2-spaceleak");
    Thunk u = new Thunk(leakBody.entry());
    RecordingHandler h3 = new RecordingHandler();
    Object got3 = forceToHandler(u, h3);
    check("spaceleak-payload", "b2sym".equals(got3));
    check("spaceleak-reverted", u.stateAcquire() == Thunk.UNEVALUATED);
    RecordingHandler h4 = new RecordingHandler();
    Object got4 = forceToHandler(u, h4);
    check("spaceleak-reraises-payload", "b2sym".equals(got4));
    check("spaceleak-reruns", leakBody.count.get() == 2);
    check("spaceleak-still-unevaluated", u.stateAcquire() == Thunk.UNEVALUATED);
    note("negative-raise-consistency userReraises=1 spaceLeakReruns=2");
  }

  // ---------------------------------------------------------- main

  public static void main(String[] args) throws Throwable {
    if (args.length != 0) {
      throw new IllegalArgumentException("no modes: runs all legs");
    }
    regressionChainThroughput();
    regressionFormulaAb();
    regressionChargeHotLoops();
    regressionCharSweepAb();
    singleCarrierChainLeg();
    positiveContendedSingleEvaluation();
    positiveNestedThunks();
    positiveCharDifferential();
    negativeSelfLoop();
    negativeLimitAndRefusals();
    negativeRaiseConsistency();
    System.out.println("ok PerfThunkAllocB2Check " + checks);
  }
}
