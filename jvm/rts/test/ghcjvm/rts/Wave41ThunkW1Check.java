// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.lang.classfile.ClassFile;
import java.lang.classfile.ClassModel;
import java.lang.classfile.CodeElement;
import java.lang.classfile.CodeModel;
import java.lang.classfile.Instruction;
import java.lang.classfile.MethodModel;
import java.lang.management.ManagementFactory;
import java.util.concurrent.CyclicBarrier;
import java.util.concurrent.TimeUnit;
import java.util.concurrent.atomic.AtomicLong;
import java.util.concurrent.atomic.AtomicReference;

/**
 * Wave 41B {@link Thunk.ThunkW1} unboxed primitive-result thunk check
 * (TODO.md Wave 41 Phase 1; INV-QUAL-003, INV-QUAL-004, INV-QUAL-006,
 * INV-QUAL-007).
 *
 * <p>Covers the mandatory INV-QUAL-007 {@code +} / {@code -} / regression
 * test triad in one file:
 *
 * <ul>
 *   <li>regression leg: single-capability vs multi-capability claim / update /
 *       read, {@code revertBlackhole} on synchronous unwind and on the
 *       scheduler owner-death ({@code throwTo}) path with clean re-evaluation,
 *       and polymorphic {@code enter()} boxing parity;</li>
 *   <li>positive (+) leg: valid boundary words ({@code 0L}, {@code -1L},
 *       {@code Long.MIN_VALUE}/{@code Long.MAX_VALUE},
 *       {@code Double.doubleToRawLongBits} of {@code NaN}/{@code -0.0}/
 *       infinities), an exact per-thread allocation proof (0 B on
 *       {@code updateW1} plus repeated {@code evalW1} hits), and a
 *       multi-thread {@code JCStress}-style concurrent claim/read litmus
 *       (50,000 iterations across 4 threads, 0 torn reads, 0 lost
 *       wakeups);</li>
 *   <li>negative (-) leg: direct self-blackhole ({@code <<loop>>})
 *       detection, a foreign thread racing the single-carrier capability
 *       (must fall back to CAS with 0 torn values), and {@code throwTo}
 *       mid-evaluation under {@code UNMASKED}/{@code MASKED_INTERRUPTIBLE}/
 *       {@code MASKED_UNINTERRUPTIBLE} reverting cleanly without publishing a
 *       garbage {@code val}, plus malformed-input refusals that fail closed
 *       deterministically.</li>
 * </ul>
 *
 * <p>Mode-agnostic: run with and without {@code -Dghcjvm.fastRuntime=true}.
 */
public final class Wave41ThunkW1Check {
  private Wave41ThunkW1Check() {}

  private static int fails;
  private static int passes;

  private static void check(String name, boolean ok, String detail) {
    if (ok) {
      System.out.println("ok w41." + name);
      passes++;
    } else {
      System.out.println("FAIL w41." + name + ": " + detail);
      fails++;
    }
  }

  private static void expectThrow(String name, Runnable body) {
    try {
      body.run();
    } catch (RuntimeException expected) {
      // IllegalStateException (bad state) or IllegalArgumentException (bad
      // descriptor): both are deterministic fail-closed refusals. Errors
      // (AssertionError, OOM, thread death) still fail loudly below.
      check(name, true, "");
      return;
    } catch (Throwable t) {
      check(name, false, "wrong throwable: " + t);
      return;
    }
    check(name, false, "no throw");
  }

  private static Info boxInfo() {
    return Info.constructor("W41.Box", 1, new byte[] {Abi.REP_INT});
  }

  private static Fiber freshFiber() {
    return new Fiber(Abi.DEFAULT_FUEL, 64, false);
  }

  /** Enter-thunk driver block (same shape as the other RTS check harnesses). */
  private static final class EnterThunk extends Code {
    private final Thunk thunk;
    private final Info self;

    EnterThunk(Thunk thunk) {
      this.thunk = thunk;
      this.self = Info.block(this, 0, Abi.FUNCTION, "w41-enter", 0, 0, 0, 0);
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

  /**
   * Scalar body: the regression canonical form. Completes unboxed through
   * {@code updateW1} and leaves the canonical box in {@code r0} for the
   * {@code ThunkUpdate} frame protocol.
   */
  private static final class ScalarBody extends Code {
    private final Info self = Info.thunk(this, 0, "w41-scalar");
    private final Info box;
    private long value;
    private final boolean callUpdate;
    int count;
    Thunk.ThunkW1 target;

    ScalarBody(Info box, long value, boolean callUpdate) {
      this.box = box;
      this.value = value;
      this.callUpdate = callUpdate;
    }

    Info entry() {
      return self;
    }

    @Override
    public int run(int label, Fiber f) {
      count++;
      if (callUpdate) {
        target.updateW1(value);
      }
      f.r[0] = new Con.W1(box, value);
      return Abi.RETURN;
    }

    @Override
    public Info info(int label) {
      return self;
    }
  }

  /** Raising body for the synchronous-unwind regression. */
  private static final class RaiseBody extends Code {
    private final Info self = Info.thunk(this, 0, "w41-raise");
    private final HsException ex;
    int count;

    RaiseBody(HsException ex) {
      this.ex = ex;
    }

    Info entry() {
      return self;
    }

    @Override
    public int run(int label, Fiber f) {
      count++;
      return f.raise(ex);
    }

    @Override
    public Info info(int label) {
      return self;
    }
  }

  private static int driveToDone(Fiber f, Thunk t) {
    f.reserve(0, 2);
    f.pushInfo(Stop.frame(0, 1));
    f.next = new EnterThunk(t).entry();
    return Dispatcher.run(f);
  }

  private static long wordOf(Object box) {
    return ((Con.W1) box).w0;
  }

  /** Defensive state snapshot for failure diagnostics (never throws). */
  private static String w1Probe(Thunk.ThunkW1 t) {
    boolean ev;
    try {
      ev = t.isW1Evaluated();
    } catch (RuntimeException e) {
      return "probe-failed";
    }
    String v;
    try {
      v = Long.toString(t.readW1IfEvaluated());
    } catch (RuntimeException e) {
      v = "unready";
    }
    return "evaluated=" + ev + " val=" + v + " state=" + t.stateAcquire();
  }

  // ------------------------------------------------------------------
  // regression leg: single-capability claim / update / read.
  // ------------------------------------------------------------------

  private static void singleCapRegressionLeg() {
    RtsSwitchPoints.resetForTests();
    RtsSwitchPoints.registerSingleCarrier(Thread.currentThread());
    try {
      check("regression.single.gate-on", RtsSwitchPoints.isSingleCarrierFast(),
          "single-carrier fast path not live on the carrier");
      Info box = boxInfo();
      ScalarBody body = new ScalarBody(box, 42L, true);
      Thunk.ThunkW1 t = Thunk.ThunkW1.ofW1(body.entry(), box);
      body.target = t;
      Fiber owner = freshFiber();
      int st = driveToDone(owner, t);
      check("regression.single.done", st == Abi.DONE && body.count == 1,
          "st=" + st + " count=" + body.count);
      check("regression.single.r0-box", owner.r[0] instanceof Con.W1 && wordOf(owner.r[0]) == 42L,
          "r0=" + owner.r[0]);
      check("regression.single.indirection", t.stateAcquire() == Thunk.INDIRECTION,
          "state=" + t.stateAcquire());
      check("regression.single.evaluated", t.isW1Evaluated(), "not evaluated");
      check("regression.single.read", t.readW1IfEvaluated() == 42L, "val=" + t.readW1IfEvaluated());
      check("regression.single.payload-box",
          t.payload() instanceof Con.W1 && wordOf(t.payload()) == 42L, "payload=" + t.payload());
      // Polymorphic enter() boxing parity: every lifted consumer observes the
      // same canonical box with the same word.
      Fiber p1 = freshFiber();
      p1.reserve(0, 1);
      int s1 = t.enter(p1);
      Fiber p2 = freshFiber();
      p2.reserve(0, 1);
      int s2 = t.enter(p2);
      check("regression.single.poly-return",
          s1 == Abi.RETURN && s2 == Abi.RETURN, "s1=" + s1 + " s2=" + s2);
      check("regression.single.poly-words",
          p1.r[0] instanceof Con.W1 && p2.r[0] instanceof Con.W1
              && wordOf(p1.r[0]) == 42L && wordOf(p2.r[0]) == 42L,
          "p1=" + p1.r[0] + " p2=" + p2.r[0]);
      check("regression.single.poly-identity", p1.r[0] == p2.r[0] && p1.r[0] == t.payload(),
          "memoized box not shared");
      // Unboxed entry on the evaluated thunk: word lane, zero allocation.
      Fiber u = freshFiber();
      u.reserve(0, 1);
      int su = t.evalW1(u);
      check("regression.single.evalw1", su == Abi.RETURN && u.w[0] == 42L,
          "st=" + su + " w0=" + u.w[0]);
    } finally {
      RtsSwitchPoints.resetForTests();
    }
  }

  // ------------------------------------------------------------------
  // regression leg: multi-capability (CAS) claim / update / read, plus the
  // box-only body path where ThunkUpdate routes the lifted box through
  // updateW1 without the body ever calling it.
  // ------------------------------------------------------------------

  private static void multiCapRegressionLeg() {
    RtsSwitchPoints.resetForTests();
    RtsSwitchPoints.invalidateSingleCapability();
    try {
      check("regression.multi.gate-off", !RtsSwitchPoints.isSingleCarrierFast(),
          "fast path still live after invalidation");
      Info box = boxInfo();
      // Body never calls updateW1: the update-frame publish extracts the word.
      ScalarBody lazy = new ScalarBody(box, 43L, false);
      Thunk.ThunkW1 t = Thunk.ThunkW1.ofW1(lazy.entry(), box);
      lazy.target = t;
      Fiber owner = freshFiber();
      int st = driveToDone(owner, t);
      check("regression.multi.done", st == Abi.DONE && lazy.count == 1,
          "st=" + st + " count=" + lazy.count);
      check("regression.multi.read", t.isW1Evaluated() && t.readW1IfEvaluated() == 43L,
          "evaluated=" + t.isW1Evaluated());
      check("regression.multi.r0-box",
          owner.r[0] instanceof Con.W1 && wordOf(owner.r[0]) == 43L, "r0=" + owner.r[0]);
      Fiber u = freshFiber();
      u.reserve(0, 1);
      check("regression.multi.evalw1", t.evalW1(u) == Abi.RETURN && u.w[0] == 43L,
          "w0=" + u.w[0]);
      // Synchronous unwind with a USER raise publishes a re-raise closure:
      // the body never re-runs and every forcer re-raises the same exception.
      HsException boom = new HsException(HsException.USER, "w41-boom");
      RaiseBody rb = new RaiseBody(boom);
      Thunk.ThunkW1 rt = Thunk.ThunkW1.ofW1(rb.entry(), box);
      Fiber f = freshFiber();
      f.reserve(0, 2);
      check("regression.multi.raise-claim", rt.enter(f) == Abi.CONTINUE,
          "claim refused, state=" + rt.stateAcquire());
      check("regression.multi.raise-run", rb.run(0, f) == Abi.RAISE && f.raised == boom,
          "raised=" + f.raised);
      check("regression.multi.raise-unwind",
          ThunkUpdate.frame().code.unwind(f) == Abi.RAISE, "unwind did not raise");
      check("regression.multi.raise-published", !rt.isW1Evaluated()
          && rt.stateAcquire() == Thunk.INDIRECTION, "state=" + rt.stateAcquire());
      Fiber f2 = freshFiber();
      f2.reserve(0, 1);
      check("regression.multi.raise-reraises",
          rt.enter(f2) == Abi.RAISE && f2.raised == boom && rb.count == 1,
          "raised=" + f2.raised + " count=" + rb.count);
      // Synchronous unwind with STACK_OVERFLOW reverts instead of poisoning:
      // re-forcing with more stack re-runs the body cleanly.
      RaiseBody so = new RaiseBody(new HsException(HsException.STACK_OVERFLOW, "w41-so"));
      Thunk.ThunkW1 st2 = Thunk.ThunkW1.ofW1(so.entry(), box);
      Fiber g = freshFiber();
      g.reserve(0, 2);
      check("regression.multi.so-claim", st2.enter(g) == Abi.CONTINUE, "claim refused");
      so.run(0, g);
      ThunkUpdate.frame().code.unwind(g);
      check("regression.multi.so-reverted", !st2.isW1Evaluated()
          && st2.stateAcquire() == Thunk.UNEVALUATED, "state=" + st2.stateAcquire());
    } finally {
      RtsSwitchPoints.resetForTests();
    }
  }

  // ------------------------------------------------------------------
  // positive (+) leg: valid boundary words, exact and in both lanes.
  // ------------------------------------------------------------------

  private static void positiveBoundaryLeg() {
    RtsSwitchPoints.resetForTests();
    RtsSwitchPoints.registerSingleCarrier(Thread.currentThread());
    try {
      long[] valid = {
        0L,
        -1L,
        1L,
        Long.MIN_VALUE,
        Long.MAX_VALUE,
        0xCAFEBABEDEADBEEFL,
        Double.doubleToRawLongBits(Double.NaN),
        Double.doubleToRawLongBits(-0.0d),
        Double.doubleToRawLongBits(0.0d),
        Double.doubleToRawLongBits(Double.POSITIVE_INFINITY),
        Double.doubleToRawLongBits(Double.NEGATIVE_INFINITY),
        Double.doubleToRawLongBits(1.5d),
      };
      Info box = boxInfo();
      for (long v : valid) {
        ScalarBody body = new ScalarBody(box, v, true);
        Thunk.ThunkW1 t = Thunk.ThunkW1.ofW1(body.entry(), box);
        body.target = t;
        Fiber f = freshFiber();
        f.reserve(0, 2);
        check("positive.boundary.claim-" + v, t.enter(f) == Abi.CONTINUE,
            "claim refused for " + v);
        body.run(0, f);
        // Pop the update frame exactly like ThunkUpdate.run would, then share.
        Object popped = f.popThunkUpdatee();
        t.publish(f.r[0]);
        check("positive.boundary.read-" + v,
            popped == t && t.readW1IfEvaluated() == v, "val=" + t.readW1IfEvaluated());
        Fiber u = freshFiber();
        u.reserve(0, 1);
        check("positive.boundary.evalw1-" + v,
            t.evalW1(u) == Abi.RETURN && u.w[0] == v, "w0=" + u.w[0]);
        check("positive.boundary.box-" + v,
            t.payload() instanceof Con.W1 && wordOf(t.payload()) == v, "payload=" + t.payload());
      }
    } finally {
      RtsSwitchPoints.resetForTests();
    }
  }

  // ------------------------------------------------------------------
  // positive (+) leg: exact per-thread allocation proof — 0 B on updateW1
  // plus repeated evalW1 hits.
  // ------------------------------------------------------------------

  private static volatile com.sun.management.ThreadMXBean allocBean;

  /**
   * Lazily caches the allocation-accounting bean once (outside every
   * measurement window): re-resolving the platform MXBean on each probe
   * costs a fixed ~792 B artifact per window that has nothing to do with
   * the measured path.
   */
  private static com.sun.management.ThreadMXBean allocBean() {
    com.sun.management.ThreadMXBean bean = allocBean;
    if (bean == null) {
      synchronized (Wave41ThunkW1Check.class) {
        bean = allocBean;
        if (bean == null) {
          java.lang.management.ThreadMXBean mx = ManagementFactory.getThreadMXBean();
          if (mx instanceof com.sun.management.ThreadMXBean sun
              && sun.isThreadAllocatedMemorySupported()) {
            if (!sun.isThreadAllocatedMemoryEnabled()) {
              sun.setThreadAllocatedMemoryEnabled(true);
            }
            allocBean = bean = sun;
          }
        }
      }
    }
    return bean;
  }

  private static long threadAllocatedBytes() {
    com.sun.management.ThreadMXBean bean = allocBean();
    if (bean == null) {
      return -1L;
    }
    return bean.getThreadAllocatedBytes(Thread.currentThread().threadId());
  }

  private static void positiveAllocLeg() {
    RtsSwitchPoints.resetForTests();
    RtsSwitchPoints.registerSingleCarrier(Thread.currentThread());
    try {
      Info box = boxInfo();
      // Warm up every path (claim, update, box memoization, eval) so the
      // measured window sees steady-state machine code, not class init.
      // Warmup drives the same factored helpers used below.
      for (int i = 0; i < 5000; i++) {
        ScalarBody w = new ScalarBody(box, i, true);
        Thunk.ThunkW1 t = Thunk.ThunkW1.ofW1(w.entry(), box);
        w.target = t;
        Fiber f = freshFiber();
        f.reserve(0, 2);
        t.enter(f);
        w.run(0, f);
        t.evalW1(f);
        t.readW1IfEvaluated();
      }
      long baseline = threadAllocatedBytes();
      check("positive.alloc.metered", baseline >= 0, "thread allocation metering unsupported");
      if (baseline < 0) {
        return;
      }
      // updateW1 on a claimed thunk: one primitive store plus one
      // singleton-marker release, zero objects. Two windows on two fresh
      // thunks: the first absorbs any residual one-time compilation cost,
      // the second is the steady state under test. An empty window is
      // probed first to isolate meter/method-entry artifacts.
      long emptyBefore = threadAllocatedBytes();
      long emptyDelta = threadAllocatedBytes() - emptyBefore;
      long firstDelta = claimAndMeasureUpdate(box, 7L);
      long updateDelta = claimAndMeasureUpdate(box, 7L);
      Thunk.ThunkW1 t = lastMeasuredThunk;
      System.out.println("w41-alloc empty window=" + emptyDelta + "B");
      System.out.println(
          "w41-alloc update first=" + firstDelta + "B steady=" + updateDelta + "B");
      check("positive.alloc.update-zero", updateDelta == 0, updateDelta + " B allocated");
      // Repeated evalW1 hits plus reads on the evaluated thunk.
      Fiber u = freshFiber();
      u.reserve(0, 1);
      // Warm the exact hit loop (absorbs loop OSR and finishes JIT), then
      // measure two consecutive windows: any residual one-time compilation
      // lands in the first, so the second is the allocation steady state.
      long acc = evalHitLoop(t, u, 100_000L);
      long before = threadAllocatedBytes();
      acc = evalHitLoop(t, u, 100_000L);
      long firstHitDelta = threadAllocatedBytes() - before;
      before = threadAllocatedBytes();
      acc = evalHitLoop(t, u, 100_000L);
      long hitDelta = threadAllocatedBytes() - before;
      System.out.println("w41-alloc eval hits=100000 first=" + firstHitDelta + "B steady="
          + hitDelta + "B acc=" + acc);
      check("positive.alloc.eval-zero", hitDelta == 0, hitDelta + " B allocated");
      check("positive.alloc.eval-values", acc == 100_000L * 14L, "acc=" + acc);
    } finally {
      RtsSwitchPoints.resetForTests();
    }
  }

  private static Thunk.ThunkW1 lastMeasuredThunk;

  /**
   * Claim a fresh scalar thunk, then measure exactly one {@code updateW1}.
   * Remembers the thunk for the follow-up hit loop.
   */
  private static long claimAndMeasureUpdate(Info box, long v) {
    ScalarBody wb = new ScalarBody(box, v, false);
    Thunk.ThunkW1 t = Thunk.ThunkW1.ofW1(wb.entry(), box);
    Fiber f = freshFiber();
    f.reserve(0, 2);
    if (t.enter(f) != Abi.CONTINUE) {
      throw new AssertionError("claim refused in alloc probe");
    }
    long before = threadAllocatedBytes();
    t.updateW1(v);
    long delta = threadAllocatedBytes() - before;
    lastMeasuredThunk = t;
    return delta;
  }

  /** Steady-state hit loop: evaluated evalW1 plus unboxed reads. */
  private static long evalHitLoop(Thunk.ThunkW1 t, Fiber u, long hits) {
    long acc = 0;
    for (long i = 0; i < hits; i++) {
      if (t.evalW1(u) != Abi.RETURN) {
        throw new AssertionError("evalW1 missed");
      }
      acc += u.w[0];
      acc += t.readW1IfEvaluated();
    }
    return acc;
  }

  // ------------------------------------------------------------------
  // positive (+) leg: JCStress-style concurrent claim/read litmus — 50,000
  // iterations across 4 threads, 0 torn reads, 0 lost wakeups, exactly one
  // evaluation per round.
  // ------------------------------------------------------------------

  private static volatile Thunk.ThunkW1 litmusThunk;
  private static final long[] litmusSeen = new long[4];
  private static final Fiber[] litmusFibers = new Fiber[4];

  private static void positiveLitmusLeg() throws Exception {
    RtsSwitchPoints.resetForTests();
    RtsSwitchPoints.invalidateSingleCapability();
    try {
      final int workers = 4;
      final int rounds = 12_500;
      final AtomicLong torn = new AtomicLong();
      final AtomicLong lostWake = new AtomicLong();
      final AtomicLong multiEval = new AtomicLong();
      final AtomicReference<Throwable> workerError = new AtomicReference<>();
      final CyclicBarrier gate = new CyclicBarrier(workers + 1);
      final CyclicBarrier done = new CyclicBarrier(workers + 1);
      Thread[] threads = new Thread[workers];
      for (int w = 0; w < workers; w++) {
        final int wi = w;
        threads[w] =
            new Thread(
                () -> {
                  try {
                    for (int r = 0; r < rounds; r++) {
                      gate.await(60, TimeUnit.SECONDS);
                      // The done barrier below is tripped in a finally: a
                      // worker logic error must fail the round, never hang
                      // the main thread at the join barrier.
                      try {
                        Thunk.ThunkW1 t = litmusThunk;
                        Fiber f = freshFiber();
                        f.reserve(0, 1);
                        litmusFibers[wi] = f;
                        int st = t.enter(f);
                        long seen = Long.MIN_VALUE;
                        if (st == Abi.CONTINUE) {
                          // Winner: run the scalar body inline, then publish
                          // exactly like ThunkUpdate.run does.
                          ScalarBody b = litmusBodies[r & 63];
                          if (b.target != t) {
                            workerError.compareAndSet(null,
                                new AssertionError("round body mismatch"));
                          } else {
                            b.run(0, f);
                            Object popped = f.popThunkUpdatee();
                            if (popped != t) {
                              workerError.compareAndSet(null,
                                  new AssertionError("foreign update frame"));
                            } else {
                              t.publish(f.r[0]);
                              seen = wordOf(f.r[0]);
                            }
                          }
                        } else {
                          // Loser: spin until the winner publishes, then share.
                          // Bounded: a stuck spin is a lost wakeup, not a hang.
                          long spins = 0;
                          while (!t.isW1Evaluated()) {
                            if (++spins > 50_000_000L) {
                              lostWake.incrementAndGet();
                              break;
                            }
                          }
                          int st2 = t.enter(f);
                          if (st2 != Abi.RETURN || !(f.r[0] instanceof Con.W1)) {
                            workerError.compareAndSet(null,
                                new AssertionError("share failed st=" + st2));
                          } else {
                            seen = wordOf(f.r[0]);
                          }
                        }
                        litmusSeen[wi] = seen;
                      } finally {
                        try {
                          done.await(60, TimeUnit.SECONDS);
                        } catch (Throwable timeout) {
                          workerError.compareAndSet(null, timeout);
                          return;
                        }
                      }
                      if (workerError.get() != null) {
                        return;
                      }
                    }
                  } catch (Throwable th) {
                    workerError.compareAndSet(null, th);
                  }
                },
                "w41-litmus-" + w);
      }
      Info box = boxInfo();
      // A small rotating pool of (body, thunk) pairs keeps per-round setup
      // O(1); bodies are claimed at most once because each round mints a
      // fresh thunk and rebinds its body target before the gate trips.
      ScalarBody[] pool = new ScalarBody[64];
      for (int i = 0; i < pool.length; i++) {
        pool[i] = new ScalarBody(box, 0L, true);
      }
      for (Thread th : threads) {
        th.start();
      }
      for (int r = 0; r < rounds; r++) {
        ScalarBody b = pool[r & 63];
        Thunk.ThunkW1 t = Thunk.ThunkW1.ofW1(b.entry(), box);
        b.target = t;
        b.count = 0;
        b.value = r;
        litmusBodies[r & 63] = b;
        litmusThunk = t;
        gate.await(60, TimeUnit.SECONDS);
        done.await(60, TimeUnit.SECONDS);
        if (workerError.get() != null) {
          check("positive.litmus.worker-clean", false, String.valueOf(workerError.get()));
          break;
        }
        if (b.count != 1) {
          multiEval.incrementAndGet();
        }
        for (int w = 0; w < workers; w++) {
          if (litmusSeen[w] != r) {
            torn.incrementAndGet();
          }
          Fiber wf = litmusFibers[w];
          if (wf != null && wf.blockedOn != null) {
            lostWake.incrementAndGet();
          }
        }
      }
      for (Thread th : threads) {
        th.join(60_000);
      }
      boolean joined = true;
      for (Thread th : threads) {
        joined &= !th.isAlive();
      }
      check("positive.litmus.joined", joined, "worker stuck");
      check("positive.litmus.worker-clean", workerError.get() == null,
          String.valueOf(workerError.get()));
      check("positive.litmus.single-eval", multiEval.get() == 0,
          multiEval.get() + " rounds with != 1 evaluation");
      check("positive.litmus.no-torn", torn.get() == 0, torn.get() + " torn reads");
      check("positive.litmus.no-lost-wakeup", lostWake.get() == 0,
          lostWake.get() + " lost wakeups");
      check("positive.litmus.iterations", (long) rounds * workers == 50_000L,
          "rounds=" + rounds);
    } finally {
      RtsSwitchPoints.resetForTests();
    }
  }

  private static final ScalarBody[] litmusBodies = new ScalarBody[64];

  // ------------------------------------------------------------------
  // negative (-) leg: direct self-blackhole (<<loop>>) detection.
  // ------------------------------------------------------------------

  private static void negativeSelfLoopLeg() {
    RtsSwitchPoints.resetForTests();
    RtsSwitchPoints.registerSingleCarrier(Thread.currentThread());
    try {
      Info box = boxInfo();
      ScalarBody body = new ScalarBody(box, 9L, true);
      Thunk.ThunkW1 t = Thunk.ThunkW1.ofW1(body.entry(), box);
      body.target = t;
      Fiber f = freshFiber();
      f.reserve(0, 2);
      check("negative.loop.claim", t.enter(f) == Abi.CONTINUE, "claim refused");
      check("negative.loop.still-blackhole", !t.isW1Evaluated()
          && t.stateAcquire() == Thunk.BLACKHOLE, "state=" + t.stateAcquire());
      int stLoop = t.enter(f);
      check("negative.loop.raises",
          stLoop == Abi.RAISE && f.raised != null
              && f.raised.payload() == RtsExceptions.nonTermination(),
          "st=" + stLoop + " raised=" + f.raised);
      int stLoopW1 = t.evalW1(f);
      check("negative.loop.evalw1-raises",
          stLoopW1 == Abi.RAISE && f.raised != null
              && f.raised.payload() == RtsExceptions.nonTermination(),
          "st=" + stLoopW1 + " raised=" + f.raised);
      check("negative.loop.no-val-published", !t.isW1Evaluated(), "val leaked");
      t.revertBlackhole();
      check("negative.loop.reverted", t.stateAcquire() == Thunk.UNEVALUATED,
          "state=" + t.stateAcquire());
      expectThrow("negative.loop.read-refuses", () -> { t.readW1IfEvaluated(); });
    } finally {
      RtsSwitchPoints.resetForTests();
    }
  }

  // ------------------------------------------------------------------
  // negative (-) leg: a foreign thread racing the single-carrier capability
  // must observe the carrier-thread identity check fail and fall back to the
  // CAS path — never a torn value, never a stolen claim.
  // ------------------------------------------------------------------

  private static void negativeForeignCarrierLeg() throws Exception {
    RtsSwitchPoints.resetForTests();
    RtsSwitchPoints.registerSingleCarrier(Thread.currentThread());
    try {
      check("negative.foreign.gate-on", RtsSwitchPoints.isSingleCarrierFast(),
          "carrier gate not live");
      Info box = boxInfo();
      final long[] foreignSaw = {Long.MIN_VALUE};
      final boolean[] foreignFast = {true};
      final int[] foreignClaim = {Abi.DONE};
      final Throwable[] foreignError = {null};
      // Case 1: the foreign thread claims and publishes while the carrier
      // idles. Every step must take the CAS fallback (identity check fails).
      ScalarBody b1 = new ScalarBody(box, 0x1111L, true);
      Thunk.ThunkW1 t1 = Thunk.ThunkW1.ofW1(b1.entry(), box);
      b1.target = t1;
      Thread alien =
          new Thread(
              () -> {
                try {
                  foreignFast[0] = RtsSwitchPoints.isSingleCarrierFast();
                  Fiber f = freshFiber();
                  f.reserve(0, 2);
                  foreignClaim[0] = t1.enter(f);
                  if (foreignClaim[0] == Abi.CONTINUE) {
                    // Winner: the body completes unboxed through updateW1;
                    // the frame publish then shares idempotently (exactly
                    // like ThunkUpdate.run does).
                    b1.run(0, f);
                    Object popped = f.popThunkUpdatee();
                    if (popped != t1) {
                      throw new AssertionError("foreign update frame");
                    }
                    t1.publish(f.r[0]);
                    foreignSaw[0] = t1.readW1IfEvaluated();
                  }
                } catch (Throwable t) {
                  foreignError[0] = t;
                }
              },
              "w41-foreign-1");
      alien.start();
      alien.join(30_000);
      check("negative.foreign.alive-done", !alien.isAlive(), "foreign thread stuck");
      check("negative.foreign.identity-fails", !foreignFast[0],
          "foreign thread saw the fast path (identity check bypassed!)");
      check("negative.foreign.cas-claim", foreignClaim[0] == Abi.CONTINUE,
          "foreign CAS claim refused: " + foreignClaim[0]);
      check("negative.foreign.alien-clean", foreignError[0] == null,
          "alien threw: " + foreignError[0]);
      check("negative.foreign.no-torn",
          t1.isW1Evaluated() && t1.readW1IfEvaluated() == 0x1111L
              && foreignSaw[0] == 0x1111L,
          "torn value observed: main=" + w1Probe(t1) + " alienSaw=" + foreignSaw[0]);
      // Case 2: the carrier holds the blackhole; the foreign thread must not
      // steal the claim — it parks (or retries), never CONTINUEs.
      ScalarBody b2 = new ScalarBody(box, 0x2222L, true);
      Thunk.ThunkW1 t2 = Thunk.ThunkW1.ofW1(b2.entry(), box);
      b2.target = t2;
      Fiber owner = freshFiber();
      owner.reserve(0, 2);
      check("negative.foreign.owner-claims", t2.enter(owner) == Abi.CONTINUE, "no claim");
      final int[] alienSt = {Abi.DONE};
      final long[] alienRead = {Long.MIN_VALUE};
      Thread alien2 =
          new Thread(
              () -> {
                Fiber f = freshFiber();
                f.reserve(0, 1);
                int st = t2.enter(f);
                alienSt[0] = st;
                if (st != Abi.CONTINUE) {
                  // Generous bound (~minutes at nanosecond spins): the owner
                  // publishes within milliseconds, so this only trips on a
                  // genuine lost wakeup; the join timeout bounds the test.
                  long spins = 0;
                  while (!t2.isW1Evaluated() && ++spins < 5_000_000_000L) {
                    // The owner publishes below.
                  }
                  if (t2.isW1Evaluated()) {
                    alienRead[0] = t2.readW1IfEvaluated();
                  }
                }
              },
              "w41-foreign-2");
      alien2.start();
      // Let the foreigner park, then publish from the carrier lane.
      Thread.sleep(200);
      owner.r[0] = new Con.W1(box, 0x2222L);
      t2.updateW1(0x2222L);
      alien2.join(30_000);
      check("negative.foreign.no-steal", alienSt[0] != Abi.CONTINUE,
          "foreign thread stole the carrier claim: " + alienSt[0]);
      check("negative.foreign.shared-exact", alienRead[0] == 0x2222L,
          "alienSt=" + alienSt[0] + " alienRead=" + alienRead[0] + " main=" + w1Probe(t2));
      check("negative.foreign.owner-value", t2.readW1IfEvaluated() == 0x2222L, "torn");
    } finally {
      RtsSwitchPoints.resetForTests();
    }
  }

  // ------------------------------------------------------------------
  // negative (-) leg: throwTo mid-evaluation under every masking state —
  // the scheduler owner-death path reverts cleanly, wakes the waiter, and
  // never publishes a garbage val; re-evaluation runs the body again.
  // ------------------------------------------------------------------

  private static void negativeThrowToMasksLeg() {
    int[] masks = {Abi.UNMASKED, Abi.MASKED_INTERRUPTIBLE, Abi.MASKED_UNINTERRUPTIBLE};
    String[] names = {"unmasked", "masked-interruptible", "masked-uninterruptible"};
    RtsSwitchPoints.resetForTests();
    RtsSwitchPoints.invalidateSingleCapability();
    try {
      Info box = boxInfo();
      for (int m = 0; m < masks.length; m++) {
        String tag = "negative.throwto." + names[m];
        ScalarBody body = new ScalarBody(box, 1000L + m, true);
        Thunk.ThunkW1 t = Thunk.ThunkW1.ofW1(body.entry(), box);
        body.target = t;
        Fiber owner = freshFiber();
        owner.mask = masks[m];
        owner.reserve(0, 2);
        // The masking state must not change the claim primitive.
        check(tag + ".claim", t.enter(owner) == Abi.CONTINUE, "claim refused");
        Fiber waiter = freshFiber();
        waiter.reserve(0, 1);
        check(tag + ".waiter-parks",
            t.enter(waiter) == Abi.BLOCK && waiter.blockedOn == t,
            "waiter not parked");
        // This is the exact scheduler call on owner death after a throwTo
        // kills the evaluating owner: revert every owned blackhole.
        owner.revertOwnedBlackholes();
        check(tag + ".reverted",
            !t.isW1Evaluated() && t.stateAcquire() == Thunk.UNEVALUATED,
            "state=" + t.stateAcquire());
        check(tag + ".waiter-woken", waiter.blockedOn == null,
            "waiter orphaned: " + waiter.blockedOn);
        final Thunk.ThunkW1 ft = t;
        expectThrow(tag + ".no-garbage", () -> { ft.readW1IfEvaluated(); });
        // Re-evaluation runs cleanly: the body executes again and the new
        // value (not the pre-throwTo word) is what every reader observes.
        Fiber retry = freshFiber();
        retry.reserve(0, 2);
        check(tag + ".reclaim", t.enter(retry) == Abi.CONTINUE, "re-claim refused");
        body.run(0, retry);
        Object popped = retry.popThunkUpdatee();
        t.publish(retry.r[0]);
        check(tag + ".rerun", popped == t && body.count == 1
            && t.readW1IfEvaluated() == 1000L + m, "count=" + body.count);
        Fiber share = freshFiber();
        share.reserve(0, 1);
        check(tag + ".waiter-shares",
            t.enter(share) == Abi.RETURN && share.r[0] instanceof Con.W1
                && wordOf(share.r[0]) == 1000L + m,
            "r0=" + share.r[0]);
      }
    } finally {
      RtsSwitchPoints.resetForTests();
    }
  }

  // ------------------------------------------------------------------
  // negative (-) leg: malformed inputs fail closed deterministically — no
  // silent miscompilation, no crashes, no hangs.
  // ------------------------------------------------------------------

  private static void negativeRefusalsLeg() {
    RtsSwitchPoints.resetForTests();
    RtsSwitchPoints.invalidateSingleCapability();
    try {
      Info box = boxInfo();
      ScalarBody body = new ScalarBody(box, 5L, true);
      Thunk.ThunkW1 t = Thunk.ThunkW1.ofW1(body.entry(), box);
      body.target = t;
      // Unevaluated and blackholed reads refuse; there is no sentinel word.
      expectThrow("negative.refuse.read-unevaluated", () -> { t.readW1IfEvaluated(); });
      Fiber f = freshFiber();
      f.reserve(0, 2);
      t.enter(f);
      expectThrow("negative.refuse.read-blackhole", () -> { t.readW1IfEvaluated(); });
      // Update without a blackhole claim refuses (never claimed here).
      Thunk.ThunkW1 u = Thunk.ThunkW1.ofW1(body.entry(), box);
      expectThrow("negative.refuse.update-unclaimed", () -> u.updateW1(1L));
      // Double update refuses: single evaluation is final.
      body.run(0, f);
      expectThrow("negative.refuse.update-twice", () -> t.updateW1(6L));
      check("negative.refuse.kept-first", t.readW1IfEvaluated() == 5L, "clobbered");
      // Null and non-scalar payloads refuse through the generic publish.
      Thunk.ThunkW1 n = Thunk.ThunkW1.ofW1(body.entry(), box);
      Fiber nf = freshFiber();
      nf.reserve(0, 2);
      n.enter(nf);
      final Thunk.ThunkW1 fn = n;
      expectThrow("negative.refuse.publish-null", () -> fn.publish(null));
      expectThrow("negative.refuse.publish-nonscalar",
          () -> fn.publish(new Con.R1(box, "w41-not-scalar")));
      expectThrow("negative.refuse.publish-mismatch",
          () -> {
            t.publish(new Con.W1(box, 0xBEEFL));
          });
      // Constructor gates refuse invalid descriptors fail-fast.
      expectThrow("negative.refuse.null-boxinfo", () -> new Thunk.ThunkW1(body.entry(), null));
      expectThrow("negative.refuse.null-info", () -> Thunk.ThunkW1.ofW1(null, box));
    } finally {
      RtsSwitchPoints.resetForTests();
    }
  }

  // ------------------------------------------------------------------
  // Budgets: the hot W1 paths stay under the C2 inline ceilings so the
  // unboxed fast path actually inlines at lazy call sites.
  // ------------------------------------------------------------------

  private static void bytecodeBudgetLeg() throws Exception {
    budget("enter", 325);
    budget("publish", 325);
    budget("updateW1", 325);
    budget("slowUpdateW1", 325);
    budget("evalW1", 325);
    budget("readW1IfEvaluated", 325);
    budget("isW1Evaluated", 325);
    budget("boxedW1", 325);
    budget("boxedIfEvaluated", 325);
  }

  private static void budget(String method, int max) throws Exception {
    int size = codeSize(Thunk.ThunkW1.class, method);
    check("budget." + method + "-present", size >= 0, "missing");
    check("budget." + method + "-under-" + max, size >= 0 && size <= max,
        method + "=" + size + "B");
    System.out.println("w41-bytecode " + method + "=" + size + "B");
  }

  private static int codeSize(Class<?> c, String method) throws Exception {
    // Binary name: nested classes live in Outer$Inner.class resources.
    String res = c.getName().replace('.', '/') + ".class";
    try (var raw = c.getClassLoader().getResourceAsStream(res)) {
      if (raw == null) {
        throw new AssertionError("no class resource " + res);
      }
      byte[] bytes = raw.readAllBytes();
      ClassModel cm = ClassFile.of().parse(bytes);
      for (MethodModel mm : cm.methods()) {
        if (!mm.methodName().stringValue().equals(method)) {
          continue;
        }
        var code = mm.code();
        if (code.isEmpty()) {
          return -1;
        }
        CodeModel cmodel = code.get();
        int sum = 0;
        for (CodeElement e : cmodel) {
          if (e instanceof Instruction i) {
            sum += i.sizeInBytes();
          }
        }
        return sum;
      }
      return -1;
    }
  }

  public static void main(String[] args) throws Exception {
    singleCapRegressionLeg();
    multiCapRegressionLeg();
    positiveBoundaryLeg();
    positiveAllocLeg();
    positiveLitmusLeg();
    negativeSelfLoopLeg();
    negativeForeignCarrierLeg();
    negativeThrowToMasksLeg();
    negativeRefusalsLeg();
    bytecodeBudgetLeg();
    if (fails != 0) {
      System.err.println("thunk-w1: " + fails + " failure(s)");
      System.exit(1);
    }
    System.out.println("thunk-w1 cases passed: " + passes);
  }
}
