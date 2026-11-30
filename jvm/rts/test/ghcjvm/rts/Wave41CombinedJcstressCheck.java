// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.lang.invoke.MethodHandle;
import java.lang.invoke.MethodHandles;
import java.lang.invoke.MethodType;
import java.util.ArrayList;
import java.util.Arrays;
import java.util.List;
import java.util.concurrent.CountDownLatch;
import java.util.concurrent.CyclicBarrier;
import java.util.concurrent.TimeUnit;
import java.util.concurrent.atomic.AtomicInteger;
import java.util.concurrent.atomic.AtomicIntegerArray;
import java.util.concurrent.atomic.AtomicLong;
import java.util.concurrent.atomic.AtomicReference;

/**
 * Wave 41 combined {@code JCStress}-style weak-memory and {@code throwTo}
 * schedule-permutation suite across all three new Wave 41 RTS mechanisms
 * ({@code w41-02} {@link Thunk.PrimResult}, {@code w41-04} top-down
 * {@code evalWhnf} spill window, {@code w41-07} speculative-eval v2)
 * (INV-QUAL-003, INV-QUAL-004, INV-QUAL-007).
 *
 * <p>Note [Wave 41 Combined Weak-Memory and Schedule Permutations]
 * ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
 * The three Wave 41 mechanisms interact only through shared scheduler
 * state (carrier identity, {@link DapRuntimeGate}, poll flags, the
 * {@link RtsLock} waiter lists), never through each other's fast paths,
 * so the combined storm permutes their schedules against each other:
 * PrimResult claim/publish/read races run under multi-carrier CAS while a
 * foreign OS thread races the registered single-carrier lane; spill-window
 * staging runs while a churn thread toggles the DAP gate and prompt
 * validity and the carrier thread delivers {@code throwTo} to MVar-parked
 * victims; and v2 sites warm up, abort, flip, and batch-sync under an
 * 8-thread hammer. Every leg asserts fail-closed determinism: at most one
 * publisher per cell, zero torn 64-bit reads, zero leaked
 * {@code SETTLED_PRIM} markers, zero lost waiter wakeups, zero corrupted
 * or retained staged frames, zero leaked {@code stageThunk[]} roots, zero
 * lost async exceptions, zero forced bottoms, zero lost counter updates,
 * and at most two v2 target transitions per site (decide-once plus at
 * most one abort-rate flip, never oscillating).
 *
 * <p>Covers the mandatory INV-QUAL-007 {@code +} / {@code -} / regression
 * test triad in one file:
 *
 * <ul>
 *   <li>regression leg: single-threaded claim/publish/read parity for
 *       every scalar lane (INTLIKE/CHARLIKE identity sharing, WORD/DOUBLE/
 *       FLOAT bit-exactness), the 16-deep mixed-chain spill materialization
 *       order matching the baseline nested-enter push order bit-for-bit,
 *       and single-threaded v2 warmup decisions (16 probes decide exactly
 *       once with exact allocated/forced counters);</li>
 *   <li>positive (+) leg: valid boundary words across all lanes, a 6-thread
 *       x 10,000-trial concurrent claim/publish/read litmus with rotating
 *       descriptors and capture shapes, spill chains at valid boundary
 *       depths ({@code 0..16..64}) with an exact allocation-reduction and
 *       zero-retention proof, MVar handoff and {@code catch#} unwind over
 *       materialized mixed chains, and hammered v2 consumption with exact
 *       counter fidelity and batched {@code MutableCallSite.syncAll}
 *       drains;</li>
 *   <li>negative (-) leg: adversarial refusals (direct self-blackhole
 *       {@code <<loop>>}, foreign-carrier claim races, malformed
 *       descriptors, unclaimed/double updates, null/non-scalar publishes),
 *       {@code throwTo} mid-evaluation under every masking state with
 *       {@code revertBlackhole} and clean re-evaluation, DAP/prompt/poll
 *       guard refusals at every spill depth, masked-uninterruptible
 *       deferral with the park intact, v2 abort storms ({@code 1 div 0},
 *       outer-thunk) that flip permanently lazy, and malformed bootstrap
 *       shapes that fail closed with {@code BootstrapMethodError}.</li>
 * </ul>
 *
 * <p>Mode-agnostic: green with and without
 * {@code -Dghcjvm.fastRuntime=true} and with and without
 * {@code -Dghcjvm.lazySpillWindow=true}. Leg C is additionally
 * WO-W41-07-GATE mode-agnostic: gate-off
 * (no {@code -Dghcjvm.codegen.optimisticEvalV2=true}, the default) fails
 * closed deterministically (unknown slot, refused capture signatures, no
 * registered site), while gate-on runs the full v2 warmup/abort/hammer
 * triad; the negative refusals run in both modes.
 */
public final class Wave41CombinedJcstressCheck {
  private Wave41CombinedJcstressCheck() {}

  private static int fails;
  private static int passes;

  private static void check(String name, boolean ok, String detail) {
    if (ok) {
      System.out.println("ok q3b." + name);
      passes++;
    } else {
      System.out.println("FAIL q3b." + name + ": " + detail);
      fails++;
    }
  }

  private static void expectThrow(String name, Runnable body) {
    try {
      body.run();
    } catch (RuntimeException expected) {
      check(name, true, "");
      return;
    } catch (Throwable t) {
      check(name, false, "wrong throwable: " + t);
      return;
    }
    check(name, false, "no throw");
  }

  // ------------------------------------------------------------------
  // Shared descriptors and bodies.
  // ------------------------------------------------------------------

  // Note [Wave 41 Combined Weak-Memory and Schedule Permutations]:
  // the box descriptors must carry the canonical GHC names so
  // Con.boxInt/boxChar route through the per-descriptor INTLIKE/CHARLIKE
  // static caches (Info.isIntLikeCon/isCharLikeCon match only
  // "GHC.Internal.Types.I#"/"GHC.Internal.Types.C#"); a synthetic name
  // mints a fresh box per call and breaks identity sharing.
  private static Info intBoxInfo() {
    return Info.constructor("GHC.Internal.Types.I#", 1, new byte[] {Abi.REP_INT});
  }

  private static Info charBoxInfo() {
    return Info.constructor("GHC.Internal.Types.C#", 1, new byte[] {Abi.REP_INT});
  }

  private static Info wordBoxInfo() {
    return Info.constructor("Q3B.Prim.W#", 1, new byte[] {Abi.REP_INT});
  }

  private static Info doubleBoxInfo() {
    return Info.constructor("Q3B.Prim.D#", 1, new byte[] {Abi.REP_INT});
  }

  private static Info floatBoxInfo() {
    return Info.constructor("Q3B.Prim.F#", 1, new byte[] {Abi.REP_INT});
  }

  /** Never-entered body: staging tests never run thunk bodies. */
  private static final class NopBody extends Code {
    private final Info self = Info.thunk(this, 0, "q3b-nop");

    Info entry() {
      return self;
    }

    @Override
    public int run(int label, Fiber f) {
      return f.fault("q3b-nop entered");
    }

    @Override
    public Info info(int label) {
      return self;
    }
  }

  private static final NopBody NOP = new NopBody();

  private static Info primEntry(Code body, Info box, byte kind) {
    return Info.thunk(body, 0, "q3b-prim").withPrimResult(box, kind);
  }

  private static Fiber freshFiber(int stackLimit) {
    return new Fiber(50_000, stackLimit, false);
  }

  private static Capability freshCap() {
    return new Capability(0);
  }

  /** Enter-thunk driver block (same shape as the other RTS check harnesses). */
  private static final class EnterThunk extends Code {
    private final Thunk thunk;
    private final Info self;

    EnterThunk(Thunk thunk) {
      this.thunk = thunk;
      this.self = Info.block(this, 0, Abi.FUNCTION, "q3b-enter", 0, 0, 0, 0);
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

  /** Counting scalar body for the throwTo/re-evaluation leg. */
  private static final class CountingBody extends Code {
    private final Info self;
    private final Info box;
    private final long value;
    int count;

    CountingBody(Info box, long value) {
      this.box = box;
      this.value = value;
      this.self = Info.thunk(this, 0, "q3b-counting");
    }

    Info entry() {
      return self;
    }

    @Override
    public int run(int label, Fiber f) {
      count++;
      f.r[0] = new Con.W1(box, value);
      return Abi.RETURN;
    }

    @Override
    public Info info(int label) {
      return self;
    }
  }

  /** Raising body for the synchronous-unwind legs. */
  private static final class RaiseBody extends Code {
    private final Info self = Info.thunk(this, 0, "q3b-raise");
    private final Object payload;

    RaiseBody(Object payload) {
      this.payload = payload;
    }

    Info entry() {
      return self;
    }

    @Override
    public int run(int label, Fiber f) {
      return f.raiseUser(payload);
    }

    @Override
    public Info info(int label) {
      return self;
    }
  }

  /** Catch# probe handler: records the delivered payload, then DONE. */
  private static final class CatchProbe extends Code {
    private final Info self =
        Info.block(this, 0, Abi.FUNCTION, "q3b-catch", 0, 1, 0, 0);
    Object caught;
    int runs;

    Info entry() {
      return self;
    }

    @Override
    public int run(int label, Fiber f) {
      caught = f.r[0];
      runs++;
      return Abi.DONE;
    }

    @Override
    public Info info(int label) {
      return self;
    }
  }

  private static long wordOf(Object box) {
    return ((Con.W1) box).w0;
  }

  private static boolean stagedIsClear(Capability cap) {
    for (int i = 0; i < Dispatcher.SPILL_WINDOW_MAX; i++) {
      if (cap.stageThunk[i] != null || cap.stageInfo[i] != null) {
        return false;
      }
    }
    return true;
  }

  private static Fiber mounted(Scheduler sched, Capability cap) {
    Fiber f = new Fiber(50_000, 1 << 16, false);
    f.scheduler = sched;
    f.capId = 0;
    f.mountedCap = cap;
    return f;
  }

  private static void joinGuarded(Thread t, String name) throws InterruptedException {
    joinGuarded(t, name, 120_000);
  }

  // The 6 x 10,000-trial prim-race storm keeps a larger join budget on
  // loaded hosts: all workers can be making progress (full trial
  // accounting) while the first sequential join still exceeds 120 s.
  private static void joinGuarded(Thread t, String name, long timeoutMs)
      throws InterruptedException {
    t.join(timeoutMs);
    check("join." + name, !t.isAlive(),
        "thread still alive after " + (timeoutMs / 1000) + "s");
  }

  // ------------------------------------------------------------------
  // Leg A regression: single-threaded lane parity, polymorphic enter
  // identity, and the no-marker-leak shape for every scalar lane.
  // ------------------------------------------------------------------

  private static void primRegressionLanes() {
    RtsSwitchPoints.resetForTests();
    RtsSwitchPoints.registerSingleCarrier(Thread.currentThread());
    try {
      Info box = intBoxInfo();
      CountingBody body = new CountingBody(box, 42L);
      Thunk.PrimResult t = Thunk.PrimResult.ofWord1(
          primEntry(body, box, Info.BOX_INT_CACHE), 5L);
      body.run(0, freshFiber(64));
      Fiber owner = freshFiber(64);
      owner.reserve(0, 2);
      check("prim.regression.claim", t.enter(owner) == Abi.CONTINUE, "claim refused");
      body.run(0, owner);
      Object popped = owner.popThunkUpdatee();
      t.publish(owner.r[0]);
      check("prim.regression.publish", popped == t && t.readPrimIfEvaluated() == 42L,
          "val wrong");
      check("prim.regression.env-cleared", t.refCount() == 0 && t.wordCount() == 0,
          "capture retained");
      Fiber p1 = freshFiber(64);
      p1.reserve(0, 1);
      Fiber p2 = freshFiber(64);
      p2.reserve(0, 1);
      check("prim.regression.poly-return",
          t.enter(p1) == Abi.RETURN && t.enter(p2) == Abi.RETURN, "enter failed");
      check("prim.regression.intlike-shared", p1.r[0] == p2.r[0]
          && p1.r[0] == Con.boxInt(box, 42L), "INTLIKE cache not shared");
      check("prim.regression.no-marker-leak",
          Thunk.unwrapIfCon(t) instanceof Con
              && t.unwrapWhnfOrNull() instanceof Con
              && t.payload() instanceof Con.W1 && wordOf(t.payload()) == 42L,
          "marker leaked");
      check("prim.regression.forcelong", t.forceLong(freshFiber(64)) == 42L, "torn");
      // CHARLIKE shares its per-descriptor static entry at 0 B.
      Info cbox = charBoxInfo();
      CountingBody cb = new CountingBody(cbox, 65L);
      Thunk.PrimResult ct = Thunk.PrimResult.ofWord1(
          primEntry(cb, cbox, Info.BOX_CHAR_CACHE), 0L);
      Fiber cf = freshFiber(64);
      cf.reserve(0, 2);
      check("prim.regression.char-claim", ct.enter(cf) == Abi.CONTINUE, "refused");
      cb.run(0, cf);
      cf.popThunkUpdatee();
      ct.publish(cf.r[0]);
      Fiber q1 = freshFiber(64);
      q1.reserve(0, 1);
      Fiber q2 = freshFiber(64);
      q2.reserve(0, 1);
      check("prim.regression.char-enter",
          ct.enter(q1) == Abi.RETURN && ct.enter(q2) == Abi.RETURN, "enter failed");
      check("prim.regression.char-shared", q1.r[0] == q2.r[0]
          && q1.r[0] == Con.boxChar(cbox, 65L), "CHARLIKE cache not shared");
      // WORD lane: fresh box per call, exact bits (all-ones boundary).
      Info wbox = wordBoxInfo();
      CountingBody wb = new CountingBody(wbox, -1L);
      Thunk.PrimResult wt = Thunk.PrimResult.ofWord1(
          primEntry(wb, wbox, Info.BOX_WORD), 0L);
      Fiber wf = freshFiber(64);
      wf.reserve(0, 2);
      check("prim.regression.word-claim", wt.enter(wf) == Abi.CONTINUE, "refused");
      wb.run(0, wf);
      wf.popThunkUpdatee();
      wt.publish(wf.r[0]);
      check("prim.regression.word-bits", wt.readPrimIfEvaluated() == -1L, "torn");
      Fiber wq = freshFiber(64);
      wq.reserve(0, 1);
      check("prim.regression.word-fresh-box", wt.enter(wq) == Abi.RETURN
          && wq.r[0] instanceof Con.W1 && wq.r[0] != Con.boxInt(box, -1L),
          "r0=" + wq.r[0]);
      // DOUBLE lane: NaN bits survive bit-identically; FLOAT: low-32 round trip.
      Info dbox = doubleBoxInfo();
      long nanBits = Double.doubleToRawLongBits(Double.NaN);
      CountingBody db = new CountingBody(dbox, nanBits);
      Thunk.PrimResult dt = Thunk.PrimResult.ofWord1(
          primEntry(db, dbox, Info.BOX_DOUBLE), 0L);
      Fiber df = freshFiber(64);
      df.reserve(0, 2);
      check("prim.regression.double-claim", dt.enter(df) == Abi.CONTINUE, "refused");
      db.run(0, df);
      df.popThunkUpdatee();
      dt.publish(df.r[0]);
      check("prim.regression.double-bits", dt.readPrimIfEvaluated() == nanBits, "torn");
      Info fbox = floatBoxInfo();
      long fbits = Float.floatToRawIntBits(-0.5f) & 0xFFFFFFFFL;
      CountingBody fb = new CountingBody(fbox, fbits);
      Thunk.PrimResult ft = Thunk.PrimResult.ofWord1(
          primEntry(fb, fbox, Info.BOX_FLOAT), 0L);
      Fiber ff = freshFiber(64);
      ff.reserve(0, 2);
      check("prim.regression.float-claim", ft.enter(ff) == Abi.CONTINUE, "refused");
      fb.run(0, ff);
      ff.popThunkUpdatee();
      ft.publish(ff.r[0]);
      check("prim.regression.float-bits",
          (int) ft.readPrimIfEvaluated() == (int) fbits, "torn");
      // Direct self-blackhole (<<loop>>) raises instead of parking.
      CountingBody lb = new CountingBody(box, 9L);
      Thunk.PrimResult lt = Thunk.PrimResult.ofWord1(
          primEntry(lb, box, Info.BOX_INT_CACHE), 0L);
      Fiber lf = freshFiber(64);
      lf.reserve(0, 2);
      check("prim.regression.loop-claim", lt.enter(lf) == Abi.CONTINUE, "refused");
      check("prim.regression.loop-blackhole", lt.stateAcquire() == Thunk.BLACKHOLE,
          "state=" + lt.stateAcquire());
      int stLoop = lt.enter(lf);
      check("prim.regression.loop-raises", stLoop == Abi.RAISE && lf.raised != null
          && lf.raised.payload() == RtsExceptions.nonTermination(),
          "st=" + stLoop + " raised=" + lf.raised);
      lt.revertBlackhole();
      check("prim.regression.loop-reverted",
          lt.stateAcquire() == Thunk.UNEVALUATED, "state=" + lt.stateAcquire());
    } finally {
      RtsSwitchPoints.resetForTests();
    }
  }

  // ------------------------------------------------------------------
  // Leg A positive (+): 4-to-8-thread concurrent claim/publish/read
  // litmus over >= 10,000 trials with rotating descriptors and capture
  // shapes. Exactly one publisher per trial, 0 torn 64-bit reads,
  // 0 leaked SETTLED_PRIM markers, 0 lost wakeups.
  //
  // Note [Prim-Race Wall-Time Bound (WO-Q3B-PRIM-RACE regression)]:
  // the storm used to run 50,000 lockstepped trials (one
  // CyclicBarrier rendezvous per trial). Live jstacks of the hung run
  // showed all six workers parked in the test's own
  // CyclicBarrier.await with the main thread in joinGuarded and zero
  // threads in Thunk/Fiber/RtsLock code: a test-harness wall-time
  // liveness failure under host load, not an RTS lost-wakeup or
  // blackhole deadlock (the one-publisher / no-torn / no-leak /
  // no-lost-wakeup assertions stayed green). 10,000 trials keeps the
  // identical per-trial contention (same lanes, shapes, boundary
  // words, winner yield, park/spin discipline, exact accounting and
  // the parked-overlap positive check) at ~1/5 the wall time so all
  // four RTS modes finish well inside the harness timeouts.
  // ------------------------------------------------------------------

  private static final int RACE_THREADS = 6;
  private static final int RACE_TRIALS = 10_000;
  private static final long SPIN_BOUND = 100_000_000L;
  private static final Object SHARED_REF = new Object();

  private static void primRaceLitmus() throws Exception {
    RtsSwitchPoints.resetForTests();
    RtsSwitchPoints.invalidateSingleCapability();
    Info intBox = intBoxInfo();
    Info charBox = charBoxInfo();
    Info wordBox = wordBoxInfo();
    Info[] laneEntry = {
      primEntry(NOP, intBox, Info.BOX_INT_CACHE),
      primEntry(NOP, charBox, Info.BOX_CHAR_CACHE),
      primEntry(NOP, wordBox, Info.BOX_WORD),
    };
    final Thunk.PrimResult[] cells = new Thunk.PrimResult[RACE_TRIALS];
    final long[] expect = new long[RACE_TRIALS];
    final long GOLDEN = 0x9E3779B97F4A7C15L;
    for (int i = 0; i < RACE_TRIALS; i++) {
      int lane = i % 3;
      long bits;
      if (lane == 1) {
        bits = i % 0x110000; // valid Unicode scalar range for CHARLIKE
      } else {
        bits = i * GOLDEN + 0x12345L;
      }
      if (i == 0) {
        bits = 0L;
      } else if (i == 1) {
        bits = -1L;
      } else if (i == 2) {
        bits = Long.MIN_VALUE;
      } else if (i == 3) {
        bits = Long.MAX_VALUE;
      } else if (i == 4) {
        bits = Double.doubleToRawLongBits(Double.NaN);
      } else if (i == 5) {
        bits = Double.doubleToRawLongBits(-0.0d);
      }
      expect[i] = bits;
      int shape = (i / 3) % 3;
      if (shape == 0) {
        cells[i] = Thunk.PrimResult.of(laneEntry[lane]);
      } else if (shape == 1) {
        cells[i] = Thunk.PrimResult.ofWord1(laneEntry[lane], (long) i);
      } else {
        cells[i] = Thunk.PrimResult.ofRef1(laneEntry[lane], SHARED_REF);
      }
    }
    final AtomicIntegerArray claims = new AtomicIntegerArray(RACE_TRIALS);
    final AtomicLong torn = new AtomicLong();
    final AtomicLong lostWakeups = new AtomicLong();
    final AtomicLong leakedMarker = new AtomicLong();
    final AtomicLong parked = new AtomicLong();
    final AtomicLong late = new AtomicLong();
    final AtomicLong badStatus = new AtomicLong();
    final AtomicReference<Throwable> error = new AtomicReference<>();
    final CyclicBarrier barrier = new CyclicBarrier(RACE_THREADS);
    final CountDownLatch gate = new CountDownLatch(1);
    List<Thread> threads = new ArrayList<>();
    for (int j = 0; j < RACE_THREADS; j++) {
      Thread th = new Thread(() -> {
        try {
          gate.await();
          Fiber f = null;
          for (int i = 0; i < RACE_TRIALS; i++) {
            Thunk.PrimResult t = cells[i];
            long bits = expect[i];
            // One RUNNING, unparked fiber per enter (same discipline as
            // the per-round fresh fibers in Wave41PrimResultThunkCheck):
            // a BLOCK parks the fiber (RUNNING -> BLOCKED -> READY via
            // postWake, blockedOn set, ReEnter in next), and re-entering
            // that parked fiber on the next trial trips Fiber.park's
            // RUNNING precondition, kills the worker, and strands its
            // peers at the per-trial barrier until the join times out.
            // Non-parking trials leave the fiber clean, so reuse it and
            // only mint a fresh one after a park (or any disturbance).
            if (f == null || f.state != FiberState.RUNNING || f.blockedOn != null) {
              f = freshFiber(256);
              f.reserve(0, 2);
            }
            int rsp0 = f.rsp;
            for (;;) {
              int st = t.enter(f);
              if (st == Abi.CONTINUE) {
                // Widen the claim window so rendezvoused losers observe
                // the blackhole before the publish: without a yield the
                // winner routinely publishes before its peers even leave
                // the barrier, and the storm proves no park/wake overlap.
                Thread.yield();
                t.updatePrim(bits);
                Object popped = f.popThunkUpdatee();
                if (popped != t) {
                  badStatus.incrementAndGet();
                }
                // The settled cell must box on demand through the owning
                // thunk: the private marker never escapes as a value.
                Object box = t.payload();
                if (!(box instanceof Con) || box.getClass().getName().contains("PrimResult")) {
                  leakedMarker.incrementAndGet();
                }
                claims.getAndIncrement(i);
                break;
              } else if (st == Abi.ENTER) {
                continue; // lost CAS race: retry the claim
              } else if (st == Abi.BLOCK) {
                long spins = 0;
                while (!t.isPrimEvaluated()) {
                  if (++spins > SPIN_BOUND) {
                    lostWakeups.incrementAndGet();
                    break;
                  }
                  Thread.onSpinWait();
                }
                if (spins <= SPIN_BOUND) {
                  // The release store precedes the waiter wake by nanoseconds:
                  // settle briefly before calling a still-set blocker lost.
                  long ws = 0;
                  while (f.blockedOn != null && ++ws < SPIN_BOUND) {
                    Thread.onSpinWait();
                  }
                  if (f.blockedOn != null) {
                    lostWakeups.incrementAndGet();
                  }
                  long v = t.readPrimIfEvaluated();
                  if (v != bits) {
                    torn.incrementAndGet();
                  } else {
                    parked.incrementAndGet();
                  }
                }
                break;
              } else if (st == Abi.RETURN) {
                Object r0 = f.r[0];
                if (!(r0 instanceof Con.W1) || wordOf(r0) != bits) {
                  torn.incrementAndGet();
                } else {
                  late.incrementAndGet();
                }
                if (t.payload() == null
                    || t.payload().getClass().getName().contains("PrimResult")) {
                  leakedMarker.incrementAndGet();
                }
                break;
              } else {
                badStatus.incrementAndGet();
                break;
              }
            }
            if (f.rsp != rsp0) {
              badStatus.incrementAndGet();
              f = null;
            }
            // A worker logic error must fail the round, never hang its
            // peers at the join: timed await plus a reset that releases
            // already-waiting peers with BrokenBarrierException (handled
            // below as a loud error, not a 120 s join timeout).
            try {
              barrier.await(60, TimeUnit.SECONDS);
            } catch (Throwable b) {
              error.compareAndSet(null, b);
              barrier.reset();
              return;
            }
          }
        } catch (Throwable th2) {
          error.compareAndSet(null, th2);
          barrier.reset();
        }
      }, "q3b-prim-race");
      threads.add(th);
      th.start();
    }
    gate.countDown();
    for (Thread th : threads) {
      joinGuarded(th, "prim-race", 600_000);
    }
    check("prim.race.no-thread-error", error.get() == null, String.valueOf(error.get()));
    boolean onePublisher = true;
    for (int i = 0; i < RACE_TRIALS; i++) {
      if (claims.get(i) != 1) {
        onePublisher = false;
        break;
      }
    }
    check("prim.race.one-publisher", onePublisher, "double publish or lost claim");
    check("prim.race.no-torn", torn.get() == 0, "torn=" + torn.get());
    check("prim.race.no-leaked-marker", leakedMarker.get() == 0,
        "leaked=" + leakedMarker.get());
    check("prim.race.no-lost-wakeups", lostWakeups.get() == 0,
        "lost=" + lostWakeups.get());
    check("prim.race.no-bad-status", badStatus.get() == 0, "bad=" + badStatus.get());
    long observed = parked.get() + late.get();
    check("prim.race.accounted", observed == (long) RACE_TRIALS * (RACE_THREADS - 1),
        "observed=" + observed);
    check("prim.race.overlapped", parked.get() > 0,
        "no parked-before-publish overlap observed");
    System.out.println("q3b prim-race trials=" + RACE_TRIALS + " threads=" + RACE_THREADS
        + " parked=" + parked.get() + " late=" + late.get());
    RtsSwitchPoints.resetForTests();
  }

  // ------------------------------------------------------------------
  // Leg A negative (-): foreign-carrier races, throwTo under every mask
  // with revert + re-evaluation, and malformed-input refusals.
  // ------------------------------------------------------------------

  private static void primForeignCarrier() throws Exception {
    RtsSwitchPoints.resetForTests();
    RtsSwitchPoints.registerSingleCarrier(Thread.currentThread());
    final AtomicLong torn = new AtomicLong();
    final AtomicLong stolen = new AtomicLong();
    final AtomicLong threadError = new AtomicLong();
    try {
      check("prim.foreign.gate-on", RtsSwitchPoints.isSingleCarrierFast(),
          "carrier gate not live");
      Info box = intBoxInfo();
      // Case 1: the foreign thread claims and publishes via the CAS
      // fallback while the carrier idles; identity check must fail there.
      CountingBody b1 = new CountingBody(box, 0x1111L);
      Thunk.PrimResult t1 = Thunk.PrimResult.ofWord1(
          primEntry(b1, box, Info.BOX_INT_CACHE), 0L);
      final boolean[] foreignFast = {true};
      final int[] foreignClaim = {Abi.DONE};
      final long[] foreignSaw = {Long.MIN_VALUE};
      Thread alien = new Thread(() -> {
        try {
          foreignFast[0] = RtsSwitchPoints.isSingleCarrierFast();
          Fiber f = freshFiber(64);
          f.reserve(0, 2);
          foreignClaim[0] = t1.enter(f);
          if (foreignClaim[0] == Abi.CONTINUE) {
            b1.run(0, f);
            Object popped = f.popThunkUpdatee();
            if (popped != t1) {
              threadError.incrementAndGet();
            }
            t1.publish(f.r[0]);
            foreignSaw[0] = t1.readPrimIfEvaluated();
          }
        } catch (Throwable t) {
          threadError.incrementAndGet();
        }
      }, "q3b-prim-foreign-1");
      alien.start();
      joinGuarded(alien, "prim-foreign-1");
      check("prim.foreign.identity-fails", !foreignFast[0], "fast path bypassed");
      check("prim.foreign.cas-claim", foreignClaim[0] == Abi.CONTINUE,
          "st=" + foreignClaim[0]);
      check("prim.foreign.no-torn",
          t1.isPrimEvaluated() && t1.readPrimIfEvaluated() == 0x1111L
              && foreignSaw[0] == 0x1111L,
          "torn");
      // Case 2 (looped): the carrier holds the blackhole; the foreign
      // thread parks or retries but never steals the claim.
      for (int k = 0; k < 50; k++) {
        final long bits = 0x2222L + k;
        CountingBody b2 = new CountingBody(box, bits);
        final Thunk.PrimResult t2 = Thunk.PrimResult.ofWord1(
            primEntry(b2, box, Info.BOX_INT_CACHE), 0L);
        Fiber owner = freshFiber(64);
        owner.reserve(0, 2);
        if (t2.enter(owner) != Abi.CONTINUE) {
          check("prim.foreign.owner-claim-" + k, false, "no claim");
          return;
        }
        final AtomicInteger alienSt = new AtomicInteger(Abi.DONE);
        final AtomicLong alienRead = new AtomicLong(Long.MIN_VALUE);
        Thread alien2 = new Thread(() -> {
          try {
            Fiber f = freshFiber(64);
            f.reserve(0, 1);
            for (int n = 0; n < 1_000_000; n++) {
              int st = t2.enter(f);
              if (st == Abi.CONTINUE) {
                stolen.incrementAndGet();
                return;
              }
              if (st == Abi.BLOCK) {
                alienSt.set(Abi.BLOCK);
                long spins = 0;
                while (!t2.isPrimEvaluated() && ++spins < SPIN_BOUND) {
                  Thread.onSpinWait();
                }
                if (t2.isPrimEvaluated()) {
                  alienRead.set(t2.readPrimIfEvaluated());
                } else {
                  lostWakeupBump();
                }
                return;
              }
              if (st == Abi.RETURN) {
                alienSt.set(Abi.RETURN);
                alienRead.set(wordOf(f.r[0]));
                return;
              }
              // Abi.ENTER: lost the claim race, retry.
            }
            alienSt.set(Abi.DONE);
          } catch (Throwable t) {
            threadError.incrementAndGet();
          }
        }, "q3b-prim-foreign-2");
        alien2.start();
        long spins = 0;
        while (alienSt.get() == Abi.DONE && ++spins < SPIN_BOUND) {
          Thread.onSpinWait();
        }
        if (alienSt.get() == Abi.DONE) {
          check("prim.foreign.parked-" + k, false, "foreigner never entered");
          owner.popThunkUpdatee();
          return;
        }
        owner.r[0] = new Con.W1(box, bits);
        b2.run(0, owner);
        owner.popThunkUpdatee();
        t2.updatePrim(bits);
        alien2.join(30_000);
        if (alienRead.get() != bits) {
          torn.incrementAndGet();
        }
        if (t2.readPrimIfEvaluated() != bits) {
          torn.incrementAndGet();
        }
      }
      check("prim.foreign.no-steal", stolen.get() == 0, "stolen=" + stolen.get());
      check("prim.foreign.shared-exact", torn.get() == 0, "torn=" + torn.get());
      check("prim.foreign.alien-clean", threadError.get() == 0, "errors");
      check("prim.foreign.no-lost-wakeups", LOST_WAKEUPS.get() == 0,
          "lost=" + LOST_WAKEUPS.get());
    } finally {
      RtsSwitchPoints.resetForTests();
    }
  }

  // ------------------------------------------------------------------
  // Leg B: Capability top-down evalWhnf spill-window combined stress.
  // Nested PrimResult + standard Thunk chains at depths 0..16..64 run
  // inside spillDrainChain under -Dghcjvm.lazySpillWindow=true while a
  // churn thread toggles DapRuntimeGate + prompt validity, the carrier
  // thread delivers throwTo to MVar-parked victims, and further legs park
  // on MVar and unwind catch# over materialized mixed chains.
  // See Note [Wave 41 Combined Weak-Memory and Schedule Permutations].
  // 0 corrupted frames, 0 leaked stageThunk[] roots, 0 lost asyncs.
  // ------------------------------------------------------------------

  private static final boolean W41 = Dispatcher.spillWindowEnabled();

  private static final int[] SPILL_DEPTHS = {0, 1, 5, 15, 16, 17, 24, 32, 48, 64};
  private static final int SPILL_ROUNDS = 25;
  private static final int SPILL_WORKERS = 4;

  private static volatile boolean churnRunning;

  /** Build a mixed chain: standard nop / unsettled PrimResult / settled PrimResult. */
  private static Thunk[] mixedChain(int n, int round, Fiber scratch) {
    Info intBox = intBoxInfo();
    Info entry = primEntry(NOP, intBox, Info.BOX_INT_CACHE);
    Thunk[] ts = new Thunk[n];
    for (int i = 0; i < n; i++) {
      int kind = (i + round) % 3;
      if (kind == 0) {
        ts[i] = Thunk.of0(NOP.entry());
      } else if (kind == 1) {
        ts[i] = Thunk.PrimResult.ofWord1(entry, (long) (i * 7 + round));
      } else {
        Thunk.PrimResult settled = Thunk.PrimResult.ofWord1(entry, 0L);
        Fiber f = scratch;
        f.reserve(0, 2);
        int st = settled.enter(f);
        if (st == Abi.CONTINUE) {
          settled.updatePrim((long) (i * 131 + round));
          f.popThunkUpdatee();
        }
        ts[i] = settled;
      }
    }
    return ts;
  }

  /** Structural frame check: (thunk, ThunkUpdate) pairs for chain[0..m). */
  private static boolean framesMatchPrefix(Fiber f, int rsp0, Thunk[] chain, int m) {
    if (f.rsp - rsp0 != 2 * m) {
      return false;
    }
    for (int i = 0; i < m; i++) {
      if (f.rs[rsp0 + 2 * i] != chain[i]
          || f.rs[rsp0 + 2 * i + 1] != ThunkUpdate.frame()) {
        return false;
      }
    }
    return true;
  }

  private static void spillWorkerStorm() throws Exception {
    RtsSwitchPoints.resetForTests();
    RtsSwitchPoints.invalidateSingleCapability();
    final AtomicLong corrupted = new AtomicLong();
    final AtomicLong leakedRoots = new AtomicLong();
    final AtomicLong stagedCount = new AtomicLong();
    final AtomicLong bounceCount = new AtomicLong();
    final AtomicReference<Throwable> error = new AtomicReference<>();
    final CountDownLatch gate = new CountDownLatch(1);
    churnRunning = true;
    Thread churn = new Thread(() -> {
      try {
        while (churnRunning) {
          DapRuntimeGate.setArmed(true);
          DapRuntimeGate.setArmed(false);
          RtsSwitchPoints.invalidateNoPrompts();
          RtsSwitchPoints.resetForTests();
          Thread.yield();
        }
      } catch (Throwable t) {
        error.compareAndSet(null, t);
      } finally {
        try {
          DapRuntimeGate.setArmed(false);
        } catch (Throwable t) {
          error.compareAndSet(null, t);
        }
        RtsSwitchPoints.resetForTests();
      }
    }, "q3b-spill-churn");
    churn.setDaemon(true);
    churn.start();
    List<Thread> workers = new ArrayList<>();
    try {
      for (int w = 0; w < SPILL_WORKERS; w++) {
        final int round0 = w;
        Thread th = new Thread(() -> {
          try {
            Capability cap = freshCap();
            Fiber scratch = freshFiber(256);
            gate.await();
            for (int r = 0; r < SPILL_ROUNDS; r++) {
              for (int d : SPILL_DEPTHS) {
                Thunk[] chain = mixedChain(d, round0 + r, scratch);
                Fiber f = freshFiber(1 << 16);
                int rsp0 = f.rsp;
                Object out;
                try {
                  out = Dispatcher.spillDrainChain(f, cap, chain, d);
                } catch (StackOverflowError soe) {
                  corrupted.incrementAndGet();
                  break;
                }
                if (!W41) {
                  Object wantOut = d == 0 ? null : Dispatcher.BOUNCE_SENTINEL;
                  if (out != wantOut || f.rsp != rsp0 || !stagedIsClear(cap)) {
                    corrupted.incrementAndGet();
                  }
                  continue;
                }
                if (out == null) {
                  // Fully staged with the window still open: the staged
                  // prefix must be exactly chain[0..d), top-down.
                  boolean topDown = true;
                  for (int i = 0; i < d && topDown; i++) {
                    topDown = cap.stageThunk[i] == chain[i];
                  }
                  if (!topDown) {
                    corrupted.incrementAndGet();
                  } else {
                    stagedCount.incrementAndGet();
                  }
                  Dispatcher.spillCommit(cap, d, null);
                  if (f.rsp != rsp0 || !stagedIsClear(cap)) {
                    leakedRoots.incrementAndGet();
                  }
                } else if (out == Dispatcher.BOUNCE_SENTINEL) {
                  bounceCount.incrementAndGet();
                  int m = (f.rsp - rsp0) / 2;
                  if ((f.rsp - rsp0) % 2 != 0 || m < 0 || m > d
                      || !framesMatchPrefix(f, rsp0, chain, m)
                      || !stagedIsClear(cap)) {
                    corrupted.incrementAndGet();
                  }
                } else {
                  corrupted.incrementAndGet();
                }
              }
            }
          } catch (Throwable t) {
            error.compareAndSet(null, t);
          }
        }, "q3b-spill-worker");
        workers.add(th);
        th.start();
      }
      gate.countDown();
      for (Thread th : workers) {
        joinGuarded(th, "spill-worker");
      }
    } finally {
      churnRunning = false;
      churn.join(30_000);
      DapRuntimeGate.setArmed(false);
      RtsSwitchPoints.resetForTests();
    }
    check("spill.storm.no-thread-error", error.get() == null,
        String.valueOf(error.get()));
    check("spill.storm.no-corrupted-frames", corrupted.get() == 0,
        "corrupted=" + corrupted.get());
    check("spill.storm.no-leaked-roots", leakedRoots.get() == 0,
        "leaked=" + leakedRoots.get());
    System.out.println("q3b spill-storm window=" + (W41 ? "enabled" : "disabled")
        + " staged=" + stagedCount.get() + " bounced=" + bounceCount.get());
  }

  private static Fiber parkedTaker(Scheduler sched, Capability cap, MVar mv) {
    Fiber f = mounted(sched, cap);
    f.pushInfo(Stop.frame(0, 1));
    f.next = ContinueResume.frame();
    int st = mv.take(f);
    if (st != Abi.BLOCK) {
      throw new IllegalStateException("take did not park: " + st);
    }
    return f;
  }

  // ThrowTo storm on the carrier thread while the spill churn overlaps:
  // UNMASKED/MASKED_INTERRUPTIBLE deliver with the waiter unlinked and the
  // async exception observable; MASKED_UNINTERRUPTIBLE defers ("blocked")
  // with the park intact; unmasking then delivers. 0 lost asyncs.
  private static void spillThrowToStorm() {
    RtsSwitchPoints.resetForTests();
    int[] masks = {Abi.UNMASKED, Abi.MASKED_INTERRUPTIBLE, Abi.MASKED_UNINTERRUPTIBLE};
    String[] names = {"unmasked", "masked-interruptible", "masked-uninterruptible"};
    final AtomicLong lostAsync = new AtomicLong();
    final AtomicLong delivered = new AtomicLong();
    final AtomicLong deferred = new AtomicLong();
    Scheduler s = new Scheduler(1);
    s.bindCarrier(0);
    churnRunning = true;
    Thread churn = new Thread(() -> {
      while (churnRunning) {
        DapRuntimeGate.setArmed(true);
        DapRuntimeGate.setArmed(false);
        Thread.yield();
      }
      DapRuntimeGate.setArmed(false);
    }, "q3b-throwto-churn");
    churn.setDaemon(true);
    churn.start();
    try {
      Capability cap = s.caps.get(0);
      for (int r = 0; r < SPILL_ROUNDS; r++) {
        for (int mi = 0; mi < masks.length; mi++) {
          MVar mv = new MVar();
          // The victim must take from the EMPTY MVar so the take parks
          // (BLOCK) with a linked waiter for throwTo: filling first lets
          // the take succeed inline (CONTINUE) and parkedTaker rightly
          // refuses.
          Fiber victim = parkedTaker(s, cap, mv);
          victim.mask = masks[mi];
          Fiber sender = mounted(s, cap);
          String res = s.throwTo(sender, victim,
              new HsException(HsException.USER, "q3b-" + r + "-" + mi));
          if (masks[mi] == Abi.MASKED_UNINTERRUPTIBLE) {
            if (!"blocked".equals(res)) {
              check("spill.throwto.defer", false,
                  "round " + r + " res=" + res);
              return;
            }
            if (victim.blockedOn != mv || victim.state != FiberState.BLOCKED
                || mv.waiters() != 1) {
              check("spill.throwto.park-intact", false,
                  "round " + r + " blockedOn=" + victim.blockedOn);
              return;
            }
            deferred.incrementAndGet();
            // Lifting the mask delivers on the next throwTo: no async lost.
            victim.mask = Abi.UNMASKED;
            Fiber sender2 = mounted(s, cap);
            String res2 = s.throwTo(sender2, victim,
                new HsException(HsException.USER, "q3b-lift-" + r));
            if (!"delivered".equals(res2)) {
              check("spill.throwto.lift", false, "round " + r + " res=" + res2);
              return;
            }
            if (victim.raised == null && !victim.deliveringAsync) {
              lostAsync.incrementAndGet();
            } else {
              delivered.incrementAndGet();
            }
          } else {
            if (!"delivered".equals(res)) {
              check("spill.throwto.deliver", false,
                  "round " + r + " mask " + names[mi] + " res=" + res);
              return;
            }
            if (mv.waiters() != 0 || victim.blockedOn != null) {
              check("spill.throwto.unlinked", false, "round " + r);
              return;
            }
            if (victim.raised == null && !victim.deliveringAsync) {
              lostAsync.incrementAndGet();
            } else {
              delivered.incrementAndGet();
            }
          }
        }
      }
      check("spill.throwto.delivered", delivered.get() == 2L * SPILL_ROUNDS + SPILL_ROUNDS,
          "delivered=" + delivered.get());
      check("spill.throwto.deferred", deferred.get() == SPILL_ROUNDS,
          "deferred=" + deferred.get());
      check("spill.throwto.no-lost-async", lostAsync.get() == 0,
          "lost=" + lostAsync.get());
    } finally {
      churnRunning = false;
      try {
        churn.join(30_000);
      } catch (InterruptedException ie) {
        Thread.currentThread().interrupt();
      }
      DapRuntimeGate.setArmed(false);
      try {
        s.unbindCarrier(0);
      } finally {
        RtsSwitchPoints.resetForTests();
      }
    }
  }

  // MVar park + catch# unwind over materialized mixed chains (deterministic
  // driver; the DAP/prompt churn above supplies the schedule permutation).
  private static void spillMvarCatchLeg() {
    RtsSwitchPoints.resetForTests();
    try {
      int[] depths = {6, 17};
      int[] masks = {Abi.UNMASKED, Abi.MASKED_INTERRUPTIBLE};
      for (int d : depths) {
        for (int mask : masks) {
          // MVar park: bounce a mixed chain, park the materialized fiber,
          // fill from a second fiber, observe the synchronous handoff.
          {
            Capability cap = freshCap();
            Fiber scratch = freshFiber(256);
            Thunk[] chain = mixedChain(d, 11, scratch);
            Fiber f = freshFiber(1 << 16);
            int rsp0 = f.rsp;
            if (W41) {
              Object out = Dispatcher.spillDrainChain(f, cap, chain, d);
              if (out == null) {
                // Short chain fully staged with the window still open (the
                // documented staged-null contract, exercised the same way
                // by the storm leg and the catch leg below): materialize
                // to the fiber stack before parking on it.
                out = Dispatcher.spillBounce(f, cap, d);
              }
              if (out != Dispatcher.BOUNCE_SENTINEL) {
                check("spill.mvar.bounce" + d, false, "out=" + out);
                return;
              }
            } else {
              if (!f.reserve(0, 2 * d)) {
                check("spill.mvar.reserve" + d, false, f.faultMessage());
                return;
              }
              for (int i = 0; i < d; i++) {
                f.pushR(chain[i]);
                f.pushInfo(ThunkUpdate.frame());
              }
            }
            f.mask = mask;
            f.next = ContinueResume.frame();
            MVar m = new MVar();
            int st = m.take(f);
            if (st != Abi.BLOCK || f.state != FiberState.BLOCKED) {
              check("spill.mvar.blocks" + d + "." + mask, false, "st=" + st);
              return;
            }
            if (!framesMatchPrefix(f, rsp0, chain, d) || !stagedIsClear(cap)) {
              check("spill.mvar.frames" + d + "." + mask, false, "corrupted");
              return;
            }
            Fiber filler = freshFiber(1 << 16);
            filler.pushInfo(Stop.frame(0, 1));
            filler.next = ContinueResume.frame();
            filler.r[1] = "handoff-" + d;
            if (m.put(filler) != Abi.CONTINUE) {
              check("spill.mvar.fill" + d + "." + mask, false, "put refused");
              return;
            }
            if (!("handoff-" + d).equals(f.readHandoffRef(0)) || m.waiters() != 0) {
              check("spill.mvar.handoff" + d + "." + mask, false, "lost handoff");
              return;
            }
          }
          // Catch# unwind: raising innermost above mixed siblings; the
          // payload reaches the handler with no stranded blackhole and the
          // sibling frames intact.
          {
            Capability cap = freshCap();
            Fiber scratch = freshFiber(256);
            Thunk[] chain = mixedChain(4, 7, scratch);
            Object payload = new Object();
            Thunk raising = Thunk.of0(new RaiseBody(payload).entry());
            Thunk[] mixed = Arrays.copyOf(chain, 5);
            mixed[4] = raising;
            Fiber f = freshFiber(1 << 16);
            CatchProbe probe = new CatchProbe();
            if (!f.reserve(0, 1)) {
              check("spill.catch.reserve" + mask, false, f.faultMessage());
              return;
            }
            f.pushInfo(Stop.frame(0, 1));
            if (!CatchFrame.push(f, probe.entry(), Abi.UNMASKED)) {
              check("spill.catch.push" + mask, false, f.faultMessage());
              return;
            }
            int rsp0 = f.rsp;
            if (W41) {
              for (int i = 0; i < 5; i++) {
                if (!Dispatcher.spillTryStage(f, cap, mixed[i], null, i)) {
                  check("spill.catch.stage" + mask, false, "refused at " + i);
                  return;
                }
              }
              Object bounced = Dispatcher.spillBounce(f, cap, 5);
              if (bounced != Dispatcher.BOUNCE_SENTINEL || !stagedIsClear(cap)) {
                check("spill.catch.bounce" + mask, false, "got " + bounced);
                return;
              }
            } else {
              if (!f.reserve(0, 10)) {
                check("spill.catch.reserve2" + mask, false, f.faultMessage());
                return;
              }
              for (int i = 0; i < 5; i++) {
                f.pushR(mixed[i]);
                f.pushInfo(ThunkUpdate.frame());
              }
            }
            f.mask = mask;
            f.next = new EnterThunk(raising).entry();
            int st = Dispatcher.run(f);
            if (st != Abi.DONE || probe.runs != 1 || probe.caught != payload) {
              check("spill.catch.delivery" + mask, false,
                  "st=" + st + " runs=" + probe.runs + " fault=" + f.faultMessage());
              return;
            }
            if (raising.stateAcquire() == Thunk.BLACKHOLE) {
              check("spill.catch.stranded" + mask, false, "BLACKHOLE stranded");
              return;
            }
            // The raise unwinds to the catch handler, popping the raising
            // frame and its never-entered siblings (Fiber.popR/popFrame
            // null popped slots per INV-HEAP-002, so live reads above the
            // restored rsp can never show them). The exact sibling-frame
            // integrity proof is therefore that all five pushed update
            // frames were popped and cleared, the stack sits back at or
            // below the catch point, and no never-entered sibling is left
            // a stranded blackhole.
            boolean siblingsOk = f.rsp <= rsp0;
            for (int i = 0; i < 5 && siblingsOk; i++) {
              siblingsOk = f.rs[rsp0 + 2 * i] == null
                  && f.rs[rsp0 + 2 * i + 1] == null;
            }
            for (int i = 0; i < 4 && siblingsOk; i++) {
              siblingsOk = mixed[i].stateAcquire() != Thunk.BLACKHOLE;
            }
            if (!siblingsOk || !stagedIsClear(cap)) {
              check("spill.catch.siblings" + mask, false,
                  "rsp=" + f.rsp + " rsp0=" + rsp0);
              return;
            }
          }
        }
      }
      check("spill.mvar-catch.all", true, "");
    } finally {
      RtsSwitchPoints.resetForTests();
    }
  }

  // Compact guard permuations: DAP / prompts / poll / malformed inputs
  // fail closed at every depth under every mask (both modes).
  private static void spillNegativeGuards() {
    int[] masks = {Abi.UNMASKED, Abi.MASKED_INTERRUPTIBLE, Abi.MASKED_UNINTERRUPTIBLE};
    int[] depths = {0, 5, 15};
    try {
      for (int mask : masks) {
        for (int d : depths) {
          Fiber f = freshFiber(2048);
          Capability cap = freshCap();
          f.mask = mask;
          Thunk[] ts = new Thunk[Math.max(d, 1)];
          for (int i = 0; i < ts.length; i++) {
            ts[i] = Thunk.of0(NOP.entry());
          }
          boolean staged = true;
          for (int i = 0; i < d; i++) {
            boolean one = W41 && Dispatcher.spillTryStage(f, cap, ts[i], null, i);
            if (W41 && !one) {
              check("spill.guards.stage" + mask + "." + d, false, "refused at " + i);
              return;
            }
            if (!W41 && one) {
              check("spill.guards.disabled" + mask + "." + d, false, "engaged");
              return;
            }
            staged &= one;
          }
          if (W41 && d > 0 && !staged) {
            check("spill.guards.staged" + mask + "." + d, false, "refused");
            return;
          }
          DapRuntimeGate.setArmed(true);
          boolean dapRefused;
          try {
            dapRefused = !Dispatcher.spillTryStage(f, cap, ts[0], null, d % 16)
                && !Dispatcher.spillWindowEligible(f);
          } finally {
            DapRuntimeGate.setArmed(false);
          }
          if (W41 && !dapRefused) {
            check("spill.guards.dap" + mask + "." + d, false, "engaged under DAP");
            return;
          }
          RtsSwitchPoints.invalidateNoPrompts();
          boolean promptRefused;
          try {
            promptRefused = !Dispatcher.spillTryStage(f, cap, ts[0], null, d % 16)
                && !Dispatcher.spillWindowEligible(f);
          } finally {
            RtsSwitchPoints.resetForTests();
          }
          if (W41 && !promptRefused) {
            check("spill.guards.prompt" + mask + "." + d, false, "engaged with prompts");
            return;
          }
          f.pollFlags = Fiber.POLL_QUEUED_BIT;
          boolean pollRefused =
              !Dispatcher.spillTryStage(f, cap, ts[0], null, d % 16);
          if (W41 && !pollRefused) {
            check("spill.guards.poll" + mask + "." + d, false, "staged over pending async");
            return;
          }
          Object bounced = W41
              ? Dispatcher.spillBounce(f, cap, d)
              : Dispatcher.spillBounce(f, cap, 0);
          if (bounced != Dispatcher.BOUNCE_SENTINEL) {
            check("spill.guards.bounce" + mask + "." + d, false, "got " + bounced);
            return;
          }
          if (W41 && (f.rsp != 2 * d || !stagedIsClear(cap) || f.pollFlags == 0)) {
            check("spill.guards.clean" + mask + "." + d, false, "order/poll wrong");
            return;
          }
          f.refreshPollFlags();
        }
      }
      // Malformed inputs refuse deterministically without mutation.
      Fiber f = freshFiber(64);
      Capability cap = freshCap();
      int rsp0 = f.rsp;
      Thunk t = Thunk.of0(NOP.entry());
      check("spill.malformed.depth-neg", !Dispatcher.spillTryStage(f, cap, t, null, -1),
          "staged");
      check("spill.malformed.depth16", !Dispatcher.spillTryStage(f, cap, t, null, 16),
          "staged");
      check("spill.malformed.null-thunk", !Dispatcher.spillTryStage(f, cap, null, null, 0),
          "staged");
      check("spill.malformed.null-fiber", !Dispatcher.spillTryStage(null, cap, t, null, 0),
          "staged");
      check("spill.malformed.null-cap", !Dispatcher.spillTryStage(f, null, t, null, 0),
          "staged");
      check("spill.malformed.null-drain",
          Dispatcher.spillDrainChain(null, cap, null, 0) == null, "drained");
      Dispatcher.spillClear(null, 16);
      Dispatcher.spillClear(cap, -5);
      check("spill.malformed.clear-safe", stagedIsClear(cap), "retained");
      check("spill.malformed.unmutated", f.rsp == rsp0 && stagedIsClear(cap), "mutated");
      check("spill.guards.all",
          !DapRuntimeGate.isArmedFast() && RtsSwitchPoints.isNoPrompts(), "gate armed");
    } finally {
      DapRuntimeGate.setArmed(false);
      RtsSwitchPoints.resetForTests();
    }
  }

  // ------------------------------------------------------------------
  // Leg C: SpeculativeEvalBootstrap v2 concurrent warmup/abort/batch
  // litmus. 16 v2 sites (0-9 nullary, 10-15 unary) hammered by 8 threads
  // across N=16 warmupProbe decisions, mixed consumption, abort storms
  // (1 div 0, outer-thunk aborts), and batched MutableCallSite.syncAll.
  // 0 forced bottoms, 0 lost updates, <= 2 transitions per site.
  // ------------------------------------------------------------------

  private static final int V2_SITES = 16;
  private static final int V2_HAMMER_THREADS = 8;
  private static final int V2_HAMMER_ROUNDS = 400;

  // --- v2 host helpers (resolved by name b<slot>$specFast / $specLazy) ---

  private static Object v2LazyAlloc() {
    return Thunk.of0(NOP.entry());
  }

  private static int oneDiv(int d) {
    return 1 / d;
  }

  public static Object b0$specFast() {
    return "v2-fast-0";
  }

  public static Object b0$specLazy() {
    return v2LazyAlloc();
  }

  public static Object b1$specFast() {
    return "v2-fast-1";
  }

  public static Object b1$specLazy() {
    return v2LazyAlloc();
  }

  public static Object b2$specFast() {
    return "v2-fast-2";
  }

  public static Object b2$specLazy() {
    return v2LazyAlloc();
  }

  public static Object b3$specFast() {
    return "v2-fast-3";
  }

  public static Object b3$specLazy() {
    return v2LazyAlloc();
  }

  public static Object b4$specFast() {
    return "v2-fast-4";
  }

  public static Object b4$specLazy() {
    return v2LazyAlloc();
  }

  public static Object b5$specFast() {
    return "v2-fast-5";
  }

  public static Object b5$specLazy() {
    return v2LazyAlloc();
  }

  public static Object b6$specFast() {
    return "v2-unreached-" + oneDiv(0);
  }

  public static Object b6$specLazy() {
    return v2LazyAlloc();
  }

  public static Object b7$specFast() {
    return "v2-unreached-" + oneDiv(0);
  }

  public static Object b7$specLazy() {
    return v2LazyAlloc();
  }

  public static Object b8$specFast() {
    return "v2-unreached-" + oneDiv(0);
  }

  public static Object b8$specLazy() {
    return v2LazyAlloc();
  }

  public static Object b9$specFast() {
    return "v2-unreached-" + oneDiv(0);
  }

  public static Object b9$specLazy() {
    return v2LazyAlloc();
  }

  public static Object b10$specFast(Object x) {
    return x;
  }

  public static Object b10$specLazy(Object x) {
    return v2LazyAlloc();
  }

  public static Object b11$specFast(Object x) {
    return x;
  }

  public static Object b11$specLazy(Object x) {
    return v2LazyAlloc();
  }

  public static Object b12$specFast(Object x) {
    return x;
  }

  public static Object b12$specLazy(Object x) {
    return v2LazyAlloc();
  }

  public static Object b13$specFast(Object x) {
    return x;
  }

  public static Object b13$specLazy(Object x) {
    return v2LazyAlloc();
  }

  public static Object b14$specFast(Object x) {
    return x;
  }

  public static Object b14$specLazy(Object x) {
    return v2LazyAlloc();
  }

  public static Object b15$specFast(Object x) {
    return x;
  }

  public static Object b15$specLazy(Object x) {
    return v2LazyAlloc();
  }

  private static final Thunk V2_OUTER_THUNK = Thunk.of0(NOP.entry());

  private static final String[] V2_FAST_CONST = {
    "v2-fast-0", "v2-fast-1", "v2-fast-2", "v2-fast-3",
  };

  private static final boolean[] V2_CONSUME = {
    true, true, true, true, false, false,
    true, true, true, true,
    true, true, true, false, false, false,
  };

  private static final int[] V2_WANT_STATE = {
    SpeculativeEvalBootstrap.ST_FAST, SpeculativeEvalBootstrap.ST_FAST,
    SpeculativeEvalBootstrap.ST_FAST, SpeculativeEvalBootstrap.ST_FAST,
    SpeculativeEvalBootstrap.ST_LAZY, SpeculativeEvalBootstrap.ST_LAZY,
    SpeculativeEvalBootstrap.ST_FAST, SpeculativeEvalBootstrap.ST_FAST,
    SpeculativeEvalBootstrap.ST_FAST, SpeculativeEvalBootstrap.ST_FAST,
    SpeculativeEvalBootstrap.ST_FAST, SpeculativeEvalBootstrap.ST_FAST,
    SpeculativeEvalBootstrap.ST_FAST, SpeculativeEvalBootstrap.ST_LAZY,
    SpeculativeEvalBootstrap.ST_LAZY, SpeculativeEvalBootstrap.ST_LAZY,
  };

  private static MethodHandle[] v2Invokers;

  private static void v2RegressionDecide() throws Throwable {
    SpeculativeEvalBootstrap.v2Reset();
    MethodHandles.Lookup lk = MethodHandles.lookup();
    v2Invokers = new MethodHandle[V2_SITES];
    for (int s = 0; s < V2_SITES; s++) {
      MethodType type = s < 10
          ? MethodType.methodType(Object.class)
          : MethodType.methodType(Object.class, Object.class);
      java.lang.invoke.CallSite cs =
          SpeculativeEvalBootstrap.bootstrap(lk, "q3b-v2", type, s);
      v2Invokers[s] = cs.dynamicInvoker();
    }
    List<SpeculativeEvalBootstrap.ProbeBox> retained = new ArrayList<>();
    for (int s = 0; s < V2_SITES; s++) {
      for (int k = 0; k < SpeculativeEvalBootstrap.WARMUP_PROBE_SAMPLES; k++) {
        Object r = s < 10
            ? v2Invokers[s].invoke()
            : v2Invokers[s].invoke((Object) V2_OUTER_THUNK);
        if (!(r instanceof SpeculativeEvalBootstrap.ProbeBox box)) {
          check("v2.regression.warmup-box" + s, false, "got " + r);
          return;
        }
        retained.add(box);
        if (V2_CONSUME[s]) {
          SpeculativeEvalBootstrap.consumeProbe(box);
          if (s < 4) {
            // First-consumption latches exactly once: double consumption
            // never double-counts (0 lost/double updates on forced).
            SpeculativeEvalBootstrap.consumeProbe(box);
          }
        }
      }
    }
    boolean statesOk = true;
    boolean countersOk = true;
    for (int s = 0; s < V2_SITES; s++) {
      SpeculativeEvalBootstrap.V2Stats st =
          SpeculativeEvalBootstrap.v2Stats(Wave41CombinedJcstressCheck.class, s);
      int wantForced = V2_CONSUME[s]
          ? SpeculativeEvalBootstrap.WARMUP_PROBE_SAMPLES : 0;
      if (st.state() != V2_WANT_STATE[s] || st.targetChanges() != 1) {
        statesOk = false;
      }
      if (st.allocated() != SpeculativeEvalBootstrap.WARMUP_PROBE_SAMPLES
          || st.forced() != wantForced || st.aborts() != 0) {
        countersOk = false;
      }
    }
    check("v2.regression.states", statesOk, "bad decide-once state");
    check("v2.regression.counters", countersOk, "allocated/forced/aborts wrong");
    // The sampler never forces: every warmup payload is still an
    // unevaluated thunk (C-12), as is the shared outer-thunk argument.
    boolean neverForced = V2_OUTER_THUNK.stateAcquire() == Thunk.UNEVALUATED;
    for (SpeculativeEvalBootstrap.ProbeBox b : retained) {
      neverForced &= b.payload() instanceof Thunk t
          && t.stateAcquire() == Thunk.UNEVALUATED;
    }
    check("v2.regression.never-forced", neverForced, "sampler forced a value");
  }

  private static void v2Hammer() throws Throwable {
    final AtomicLong bottoms = new AtomicLong();
    final AtomicLong wrongValue = new AtomicLong();
    final AtomicLong escaped = new AtomicLong();
    final AtomicReference<Throwable> error = new AtomicReference<>();
    final AtomicIntegerArray hammerCalls = new AtomicIntegerArray(V2_SITES);
    final CountDownLatch gate = new CountDownLatch(1);
    List<Thread> threads = new ArrayList<>();
    for (int j = 0; j < V2_HAMMER_THREADS; j++) {
      final int off = j;
      Thread th = new Thread(() -> {
        try {
          gate.await();
          for (int r = 0; r < V2_HAMMER_ROUNDS; r++) {
            for (int k = 0; k < V2_SITES; k++) {
              int s = (k + off) % V2_SITES;
              Object result;
              try {
                result = s < 10
                    ? v2Invokers[s].invoke()
                    : v2Invokers[s].invoke((Object) V2_OUTER_THUNK);
              } catch (Throwable t) {
                escaped.incrementAndGet();
                continue;
              }
              hammerCalls.getAndIncrement(s);
              // 0 forced bottoms: every call returns a usable value, never
              // null and never a half-baked warmup probe.
              if (result == null
                  || result instanceof SpeculativeEvalBootstrap.ProbeBox) {
                bottoms.incrementAndGet();
                continue;
              }
              if (s < 4) {
                if (!V2_FAST_CONST[s].equals(result)) {
                  wrongValue.incrementAndGet();
                }
              } else if (!(result instanceof Thunk t)
                  || t.stateAcquire() != Thunk.UNEVALUATED) {
                wrongValue.incrementAndGet();
              }
            }
          }
        } catch (Throwable t) {
          error.compareAndSet(null, t);
        }
      }, "q3b-v2-hammer");
      threads.add(th);
      th.start();
    }
    gate.countDown();
    for (Thread th : threads) {
      joinGuarded(th, "v2-hammer");
    }
    check("v2.hammer.no-thread-error", error.get() == null,
        String.valueOf(error.get()));
    check("v2.hammer.no-escape", escaped.get() == 0, "escaped=" + escaped.get());
    check("v2.hammer.no-bottoms", bottoms.get() == 0, "bottoms=" + bottoms.get());
    check("v2.hammer.values", wrongValue.get() == 0, "wrong=" + wrongValue.get());
    boolean countersOk = true;
    boolean transitionsOk = true;
    for (int s = 0; s < V2_SITES; s++) {
      SpeculativeEvalBootstrap.V2Stats st =
          SpeculativeEvalBootstrap.v2Stats(Wave41CombinedJcstressCheck.class, s);
      int calls = hammerCalls.get(s);
      if (st.targetChanges() > 2) {
        transitionsOk = false;
      }
      if (s < 4) {
        // Pure-fast sites: every hammer call ran bounded-eager exactly
        // once (0 lost counter updates under the 8-thread hammer).
        if (st.state() != SpeculativeEvalBootstrap.ST_FAST
            || st.evals() != calls || st.aborts() != 0
            || st.targetChanges() != 1) {
          countersOk = false;
        }
      } else if (s < 6) {
        if (st.state() != SpeculativeEvalBootstrap.ST_LAZY
            || st.allocated() != SpeculativeEvalBootstrap.WARMUP_PROBE_SAMPLES
            || st.targetChanges() != 1) {
          countersOk = false;
        }
      } else if (s < 10) {
        // Div-by-zero abort storm: every eager call aborted exactly once,
        // then the site flipped permanently lazy (2 transitions total).
        if (st.state() != SpeculativeEvalBootstrap.ST_LAZY
            || st.aborts() <= 0 || st.aborts() != st.evals()
            || st.targetChanges() != 2) {
          countersOk = false;
        }
      } else if (s < 13) {
        // Outer-thunk abort storm: same ceiling via the C-11 path.
        if (st.state() != SpeculativeEvalBootstrap.ST_LAZY
            || st.outerThunkAborts() <= 0
            || st.outerThunkAborts() != st.aborts()
            || st.aborts() != st.evals()
            || st.targetChanges() != 2) {
          countersOk = false;
        }
      } else {
        if (st.state() != SpeculativeEvalBootstrap.ST_LAZY
            || st.evals() != 0 || st.targetChanges() != 1) {
          countersOk = false;
        }
      }
      if (calls != V2_HAMMER_THREADS * V2_HAMMER_ROUNDS) {
        countersOk = false;
      }
    }
    check("v2.hammer.counters", countersOk, "counter mismatch");
    check("v2.hammer.transitions", transitionsOk, "oscillating site");
    // Non-oscillation storm: hammering the flipped sites further never
    // adds a third transition.
    for (int r = 0; r < 200; r++) {
      for (int s = 6; s < 13; s++) {
        Object result = s < 10
            ? v2Invokers[s].invoke()
            : v2Invokers[s].invoke((Object) V2_OUTER_THUNK);
        if (!(result instanceof Thunk)) {
          check("v2.hammer.settled-fallback", false, "got " + result);
          return;
        }
      }
    }
    boolean stillCapped = true;
    for (int s = 6; s < 13; s++) {
      SpeculativeEvalBootstrap.V2Stats st =
          SpeculativeEvalBootstrap.v2Stats(Wave41CombinedJcstressCheck.class, s);
      stillCapped &= st.targetChanges() == 2
          && st.state() == SpeculativeEvalBootstrap.ST_LAZY;
    }
    check("v2.hammer.no-oscillation", stillCapped, "site re-flipped");
    int flushed = SpeculativeEvalBootstrap.flushSyncBatch();
    int flushed2 = SpeculativeEvalBootstrap.flushSyncBatch();
    check("v2.hammer.sync-batch", flushed > 0 && flushed2 == 0
        && SpeculativeEvalBootstrap.syncBatches() >= 1,
        "flushed=" + flushed + "/" + flushed2
            + " batches=" + SpeculativeEvalBootstrap.syncBatches());
    SpeculativeEvalBootstrap.v2Reset();
  }

  /**
   * WO-W41-07-GATE: gate-off fails closed. A v2 host pair never links
   * without {@code -Dghcjvm.codegen.optimisticEvalV2=true}: the ()Object
   * site falls through to the Wave 32E path (unknown slot), the general
   * capture signature is refused, and no v2 site registers. Mirrors the
   * gate-off leg of {@code Wave41OptimisticEvalV2Check}.
   */
  private static void v2GateOffFailClosed() {
    SpeculativeEvalBootstrap.v2Reset();
    try {
      SpeculativeEvalBootstrap.bootstrap(MethodHandles.lookup(), "q3b-v2",
          MethodType.methodType(Object.class), 0);
      check("v2.gateoff.refuses-pair", false, "linked without the flag");
    } catch (BootstrapMethodError expected) {
      check("v2.gateoff.refuses-pair",
          String.valueOf(expected.getMessage()).contains("unknown speculation slot"),
          String.valueOf(expected.getMessage()));
    } catch (Throwable t) {
      check("v2.gateoff.refuses-pair", false, "wrong fault: " + t);
    }
    try {
      SpeculativeEvalBootstrap.bootstrap(MethodHandles.lookup(), "q3b-v2",
          MethodType.methodType(Object.class, Object.class), 0);
      check("v2.gateoff.refuses-capture", false, "linked without the flag");
    } catch (BootstrapMethodError expected) {
      check("v2.gateoff.refuses-capture",
          String.valueOf(expected.getMessage()).contains("()Object"),
          String.valueOf(expected.getMessage()));
    } catch (Throwable t) {
      check("v2.gateoff.refuses-capture", false, "wrong fault: " + t);
    }
    try {
      SpeculativeEvalBootstrap.v2Stats(Wave41CombinedJcstressCheck.class, 0);
      check("v2.gateoff.no-site", false, "site exists without the flag");
    } catch (IllegalStateException expected) {
      check("v2.gateoff.no-site", true, "");
    } catch (Throwable t) {
      check("v2.gateoff.no-site", false, "wrong fault: " + t);
    }
    check("v2.gateoff.default-off",
        !SpeculativeEvalBootstrap.optimisticEvalV2Enabled(), "gate on without the flag");
  }

  private static void v2Negative() {
    // Malformed bootstrap shapes refuse fail-closed.
    try {
      SpeculativeEvalBootstrap.bootstrap(MethodHandles.lookup(), "q3b-v2-bad",
          MethodType.methodType(String.class), 99);
      check("v2.negative.bad-return-type", false, "linked with String return");
    } catch (BootstrapMethodError expected) {
      check("v2.negative.bad-return-type", true, "");
    } catch (Throwable t) {
      check("v2.negative.bad-return-type", false, "wrong throwable: " + t);
    }
    try {
      SpeculativeEvalBootstrap.bootstrap(MethodHandles.lookup(), "q3b-v2-unknown",
          MethodType.methodType(Object.class), 99);
      check("v2.negative.unknown-slot", false, "linked unknown slot 99");
    } catch (BootstrapMethodError expected) {
      check("v2.negative.unknown-slot", true, "");
    } catch (Throwable t) {
      check("v2.negative.unknown-slot", false, "wrong throwable: " + t);
    }
    // Unknown-site stats refuse instead of inventing counters.
    SpeculativeEvalBootstrap.v2Reset();
    try {
      SpeculativeEvalBootstrap.v2Stats(Wave41CombinedJcstressCheck.class, 7);
      check("v2.negative.unknown-stats", false, "invented stats");
    } catch (IllegalStateException expected) {
      check("v2.negative.unknown-stats", true, "");
    } catch (Throwable t) {
      check("v2.negative.unknown-stats", false, "wrong throwable: " + t);
    }
  }

  public static void main(String[] args) throws Exception {
    // Leg A: PrimResult weak-memory + throwTo schedule permutations.
    primRegressionLanes();
    primRaceLitmus();
    primForeignCarrier();
    primThrowToMasks();
    primMalformedRefusals();
    // Leg B: spill-window combined stress under DAP/throwTo/MVar/catch.
    spillWorkerStorm();
    spillThrowToStorm();
    spillMvarCatchLeg();
    spillNegativeGuards();
    // Leg C: WO-W41-07-GATE mode-agnostic. Gate-off (the default) fails
    // closed like Wave 32E (unknown slot, general signatures refused, no
    // site registers). Gate-on runs the full v2 + / - / regression triad
    // below. Either way the negative refusals run in both modes.
    if (!SpeculativeEvalBootstrap.optimisticEvalV2Enabled()) {
      v2GateOffFailClosed();
    } else {
      try {
        v2RegressionDecide();
        v2Hammer();
      } catch (Throwable t) {
        check("v2.throws", false, "threw: " + t);
      }
    }
    v2Negative();
    if (fails != 0) {
      System.err.println("wave41-combined-jcstress: " + fails + " failure(s)");
      System.exit(1);
    }
    System.out.println("wave41-combined-jcstress cases passed: " + passes
        + " (v2gate="
        + (SpeculativeEvalBootstrap.optimisticEvalV2Enabled() ? "on" : "off") + ")");
  }

  private static final AtomicLong LOST_WAKEUPS = new AtomicLong();

  private static void lostWakeupBump() {
    LOST_WAKEUPS.incrementAndGet();
  }

  private static void primThrowToMasks() {
    int[] masks = {Abi.UNMASKED, Abi.MASKED_INTERRUPTIBLE, Abi.MASKED_UNINTERRUPTIBLE};
    String[] names = {"unmasked", "masked-interruptible", "masked-uninterruptible"};
    RtsSwitchPoints.resetForTests();
    RtsSwitchPoints.invalidateSingleCapability();
    final AtomicLong wakeups = new AtomicLong();
    final AtomicLong revals = new AtomicLong();
    final AtomicLong garbage = new AtomicLong();
    try {
      Info box = intBoxInfo();
      for (int m = 0; m < masks.length; m++) {
        for (int k = 0; k < 200; k++) {
          long bits = 1000L * (m + 1) + k;
          CountingBody body = new CountingBody(box, bits);
          Thunk.PrimResult t = Thunk.PrimResult.ofWord1(
              primEntry(body, box, Info.BOX_INT_CACHE), 0L);
          Fiber owner = freshFiber(64);
          owner.mask = masks[m];
          owner.reserve(0, 2);
          if (t.enter(owner) != Abi.CONTINUE) {
            check("prim.throwto." + names[m] + ".claim", false, "refused at " + k);
            return;
          }
          Fiber waiter = freshFiber(64);
          waiter.reserve(0, 1);
          if (t.enter(waiter) != Abi.BLOCK || waiter.blockedOn != t) {
            check("prim.throwto." + names[m] + ".park", false, "no park at " + k);
            return;
          }
          // The exact scheduler owner-death call: revert every owned hole.
          owner.revertOwnedBlackholes();
          if (t.isPrimEvaluated() || t.stateAcquire() != Thunk.UNEVALUATED
              || waiter.blockedOn != null) {
            check("prim.throwto." + names[m] + ".reverted", false,
                "state=" + t.stateAcquire() + " at " + k);
            return;
          }
          wakeups.incrementAndGet();
          boolean threw = false;
          try {
            t.readPrimIfEvaluated();
          } catch (IllegalStateException expected) {
            threw = true;
          }
          if (!threw) {
            garbage.incrementAndGet();
          }
          // Re-evaluation runs the body again; the new value (never the
          // pre-throwTo word) is what every reader observes.
          Fiber retry = freshFiber(64);
          retry.reserve(0, 2);
          if (t.enter(retry) != Abi.CONTINUE) {
            check("prim.throwto." + names[m] + ".reclaim", false, "refused at " + k);
            return;
          }
          body.run(0, retry);
          Object popped = retry.popThunkUpdatee();
          t.publish(retry.r[0]);
          if (popped != t || body.count != 1 || t.readPrimIfEvaluated() != bits) {
            check("prim.throwto." + names[m] + ".rerun", false, "count=" + body.count);
            return;
          }
          revals.incrementAndGet();
          Fiber share = freshFiber(64);
          share.reserve(0, 1);
          if (t.enter(share) != Abi.RETURN || !(share.r[0] instanceof Con.W1)
              || wordOf(share.r[0]) != bits) {
            check("prim.throwto." + names[m] + ".share", false, "r0=" + share.r[0]);
            return;
          }
        }
      }
      check("prim.throwto.wakeups", wakeups.get() == 600, "wakeups=" + wakeups.get());
      check("prim.throwto.revals", revals.get() == 600, "revals=" + revals.get());
      check("prim.throwto.no-garbage", garbage.get() == 0, "garbage=" + garbage.get());
    } finally {
      RtsSwitchPoints.resetForTests();
    }
  }

  private static void primMalformedRefusals() {
    RtsSwitchPoints.resetForTests();
    RtsSwitchPoints.invalidateSingleCapability();
    try {
      Info box = intBoxInfo();
      CountingBody body = new CountingBody(box, 5L);
      Info entry = primEntry(body, box, Info.BOX_INT_CACHE);
      Thunk.PrimResult t = Thunk.PrimResult.ofWord1(entry, 0L);
      // Read before evaluation refuses: no sentinel word exists.
      expectThrow("prim.refuse.read-unevaluated", t::readPrimIfEvaluated);
      Fiber f = freshFiber(64);
      f.reserve(0, 2);
      check("prim.refuse.claim", t.enter(f) == Abi.CONTINUE, "claim refused");
      expectThrow("prim.refuse.read-blackhole", t::readPrimIfEvaluated);
      // Update without a blackhole claim refuses.
      Thunk.PrimResult u = Thunk.PrimResult.ofWord1(entry, 0L);
      expectThrow("prim.refuse.update-unclaimed", () -> u.updatePrim(1L));
      body.run(0, f);
      f.popThunkUpdatee();
      t.publish(f.r[0]);
      // Double update refuses: single evaluation is final.
      expectThrow("prim.refuse.update-twice", () -> t.updatePrim(6L));
      check("prim.refuse.kept-first", t.readPrimIfEvaluated() == 5L, "clobbered");
      // Null and non-scalar payloads refuse through the generic publish.
      Thunk.PrimResult n = Thunk.PrimResult.ofWord1(entry, 0L);
      Fiber nf = freshFiber(64);
      nf.reserve(0, 2);
      check("prim.refuse.claim2", n.enter(nf) == Abi.CONTINUE, "claim refused");
      final Thunk.PrimResult fn = n;
      expectThrow("prim.refuse.publish-null", () -> fn.publish(null));
      expectThrow("prim.refuse.publish-nonscalar",
          () -> fn.publish(new Con.R1(box, "q3b-not-scalar")));
      // Corrupt descriptors refuse fail-fast at construction.
      expectThrow("prim.refuse.null-info", () -> Thunk.PrimResult.of(null));
      Info nonThunk = Info.constructor("Q3B.Box", 1, new byte[] {Abi.REP_INT});
      expectThrow("prim.refuse.non-thunk-info", () -> Thunk.PrimResult.of(nonThunk));
      expectThrow("prim.refuse.null-resultcon",
          () -> Info.thunk(body, 0, "q3b-bad").withPrimResult(null, Info.BOX_INT_CACHE));
      expectThrow("prim.refuse.bad-kind",
          () -> Info.thunk(body, 0, "q3b-bad").withPrimResult(box, (byte) 99));
      final Info bare = Info.thunk(body, 0, "q3b-bare");
      expectThrow("prim.refuse.boxprim-no-lane", () -> bare.boxPrim(1L));
    } finally {
      RtsSwitchPoints.resetForTests();
    }
  }
}
