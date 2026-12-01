// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.util.ArrayList;
import java.util.Collections;
import java.util.List;
import java.util.Set;
import java.util.concurrent.ConcurrentHashMap;
import java.util.concurrent.CountDownLatch;
import java.util.concurrent.TimeUnit;
import java.util.concurrent.atomic.AtomicBoolean;
import java.util.concurrent.atomic.AtomicInteger;
import java.util.concurrent.atomic.AtomicReference;

/**
 * Lane 17 (ghcd-jcstress, INV-QUAL-003): deterministic weak-memory and
 * safe-point stress for the {@code ghcd --dap} debug path.
 *
 * <p>Exercises three obligations concurrently:
 *
 * <ol>
 *   <li>Pause/resume/step transitions across N worker threads plus a debugger
 *   controller thread: every pause is observed by every worker (zero lost
 *   wakeups), every resume clears every stepping mark with no stale
 *   {@code POLL_DEBUG_BIT} (zero stale visibility), and every round completes
 *   inside a bounded deadline (zero livelocks).</li>
 *   <li>{@link ShadowEvalContext} read-only snapshot isolation under mutating
 *   host capabilities: shadow readers never mutate the host heap (pinned
 *   unevaluated thunks stay {@code UNEVALUATED} with a null blackhole owner)
 *   and never hang on blackholed thunks.</li>
 *   <li>Async {@code throwTo} / cancellation delivery at safe points while
 *   paused or resuming: delivery raises while paused, revocation cancels
 *   before delivery, and a masked-uninterruptible target defers until it
 *   unmasks.</li>
 * </ol>
 *
 * <p>Bounded and seed-free: fixed parties, rounds, and iteration counts, no
 * randomness, no wall-clock dependence for correctness. Every wait carries a
 * fail-closed deadline: a missed wakeup or a hang fails the leg instead of
 * hanging the suite.
 *
 * <p>Run: {@code java -ea -Xmx2g -cp &lt;classes&gt;
 * ghcjvm.rts.GhcdConcurrencyLitmusCheck [scale]}. {@code scale} is an optional
 * integer 1..4 multiplying the stress counts. Any other argument shape is
 * refused with exit code 2. Exits non-zero on any failure.
 */
public final class GhcdConcurrencyLitmusCheck {
  private GhcdConcurrencyLitmusCheck() {}

  private static final List<String> FAILURES = new ArrayList<>();
  private static int passed;

  private static void check(String name, boolean ok, String detail) {
    System.out.println((ok ? "ok " : "FAIL ") + name + (ok ? "" : ": " + detail));
    if (ok) {
      passed++;
    } else {
      FAILURES.add(name);
    }
  }

  private static long deadlineSecs(long secs) {
    return System.nanoTime() + secs * 1_000_000_000L;
  }

  // ---------------------------------------------------------------- scaffolds

  /** Minimal thunk body block for shadow-heap probes. */
  private static final class Probe extends Code {
    final Info self;

    Probe(String name) {
      self = Info.thunk(this, 0, name);
    }

    @Override
    public int run(int label, Fiber f) {
      f.r[0] = null;
      return Abi.RETURN;
    }

    @Override
    public Info info(int label) {
      return self;
    }
  }

  /** Catch handler recording the delivered payload. */
  private static final class TakePayload extends Code {
    final AtomicBoolean saw = new AtomicBoolean();
    final AtomicBoolean payloadOk = new AtomicBoolean();
    final Object expected;
    Info self;

    TakePayload(Object expected) {
      this.expected = expected;
    }

    @Override
    public int run(int label, Fiber f) {
      saw.set(true);
      payloadOk.set(expected.equals(f.r[0]));
      return Abi.RETURN;
    }

    @Override
    public Info info(int label) {
      return self;
    }
  }

  /** Body that must run exactly to completion (or never, per leg). */
  private static final class DoneBody extends Code {
    final AtomicInteger runs = new AtomicInteger();
    final Info self = Info.block(this, 0, Abi.FUNCTION, "litmus-done", 0, 0, 0, 0);

    @Override
    public int run(int label, Fiber f) {
      runs.incrementAndGet();
      return Abi.DONE;
    }

    @Override
    public Info info(int label) {
      return self;
    }
  }

  private static Fiber freshFiber() {
    return new Fiber(Abi.DEFAULT_FUEL, 1_000_000, false);
  }

  // ------------------------------------------------------- pause/step control

  /**
   * Test-scoped pause/resume/step state machine modelling the debugger
   * controller side of a {@code ghcd --dap} all-stop episode. The gate owns
   * the per-fiber stepping marks; this controller owns the episode protocol:
   * {@code RUNNING -> PAUSE_REQUESTED -> PAUSED <-> STEPPING -> RUNNING}.
   *
   * <p>JMM discipline: {@code state} and {@code generation} are volatile, so
   * workers observe every transition without locking on the fast path; every
   * transition and every acknowledgement happens under {@code mon} with
   * {@code notifyAll}, so no wakeup is ever lost (generation counting plus
   * condition loops, never a bare {@code wait}). Illegal transitions
   * (double-pause, step-while-running, resume-while-running, double-resume)
   * are refused with {@code false} instead of corrupting the episode.
   */
  private static final class PauseControl {
    static final int RUNNING = 0;
    static final int PAUSE_REQUESTED = 1;
    static final int PAUSED = 2;
    static final int STEPPING = 3;

    private final Object mon = new Object();
    private volatile int state = RUNNING;
    private volatile long generation = 0;
    private final int parties;
    private int acked = 0;
    private boolean stepDone = false;
    private Fiber stepTarget = null;

    PauseControl(int parties) {
      this.parties = parties;
    }

    /** Debugger thread: request an all-stop. False when not running. */
    boolean requestPause() {
      synchronized (mon) {
        if (state != RUNNING) {
          return false;
        }
        state = PAUSE_REQUESTED;
        acked = 0;
        stepDone = false;
        stepTarget = null;
        generation++;
        mon.notifyAll();
        return true;
      }
    }

    /** Debugger thread: single-step one parked fiber. False unless paused. */
    boolean stepOne(Fiber f) {
      synchronized (mon) {
        if (state != PAUSED || f == null) {
          return false;
        }
        state = STEPPING;
        stepTarget = f;
        stepDone = false;
        generation++;
        mon.notifyAll();
        return true;
      }
    }

    /** Debugger thread: resume the episode. False unless paused. */
    boolean resume() {
      synchronized (mon) {
        if (state != PAUSED) {
          return false;
        }
        state = RUNNING;
        stepTarget = null;
        generation++;
        mon.notifyAll();
        return true;
      }
    }

    /**
     * Worker safe-point hook. Returns false on deadline expiry (the livelock
     * signal) or interruption. The step release performs its own safe-point
     * gate poll synchronously, so the controller's {@link #awaitStepDone}
     * implies the debug trap already fired for the stepped fiber.
     *
     * <p>Note [Resume-then-repause acknowledgement]: every generation
     * transition ({@link #requestPause}, {@link #stepOne}, {@link #resume},
     * {@link #shutdown}) bumps {@code generation} under {@code mon} and the
     * acknowledgement cursor ({@code slot.seen} vs {@code generation}) is
     * re-evaluated on EVERY wakeup inside the wait loop, never once before
     * it. A worker parked in an older generation's {@code wait()} may miss
     * the whole intermediate {@code RUNNING} window when the controller runs
     * {@code resume(); requestPause();} back-to-back before the worker
     * re-acquires {@code mon}: it must then acknowledge the NEW
     * {@code PAUSE_REQUESTED} generation from inside the same loop iteration
     * instead of parking forever without acking. The single-shot
     * acknowledge-before-the-loop shape deadlocks exactly that interleaving
     * ({@code resume-restores-running} times out with {@code acked == 0} on
     * the new generation). The per-iteration cursor keeps the at-most-once
     * property ({@code slot.seen != g} claims each generation once per
     * worker) while closing the missed-window hole. JMM: {@code state} and
     * {@code generation} are volatile for the unlocked fast path; every
     * transition and every ack holds {@code mon} with {@code notifyAll}, so
     * no wakeup is lost.
     */
    boolean onSafePoint(Fiber f, AckSlot slot, long deadlineNanos) {
      if (state == RUNNING) {
        return true;
      }
      synchronized (mon) {
        while (true) {
          long g = generation;
          if (slot.seen != g) {
            slot.seen = g;
            if (state == PAUSE_REQUESTED) {
              acked++;
              slot.acks++;
              if (acked >= parties) {
                state = PAUSED;
              }
              mon.notifyAll();
            }
          }
          int s = state;
          if (s == RUNNING) {
            return true;
          }
          if (s == STEPPING && f == stepTarget) {
            DapRuntimeGate.onSafePointPoll(f);
            stepDone = true;
            state = PAUSED;
            stepTarget = null;
            mon.notifyAll();
            return true;
          }
          long remaining = deadlineNanos - System.nanoTime();
          if (remaining <= 0) {
            return false;
          }
          try {
            mon.wait(remaining / 1_000_000L, (int) (remaining % 1_000_000L));
          } catch (InterruptedException ie) {
            Thread.currentThread().interrupt();
            return false;
          }
        }
      }
    }

    /** Debugger thread: wait for every worker to acknowledge the pause. */
    boolean awaitPaused(long deadlineNanos) {
      synchronized (mon) {
        while (state != PAUSED) {
          if (state == RUNNING || state == STEPPING) {
            return false;
          }
          if (!waitUntil(deadlineNanos)) {
            return false;
          }
        }
        return acked == parties;
      }
    }

    /**
     * Test-harness shutdown: release every parked worker unconditionally so a
     * failed round still joins inside its deadline. Never used on the
     * behaviour under test, only in cleanup.
     */
    void shutdown() {
      synchronized (mon) {
        state = RUNNING;
        stepTarget = null;
        generation++;
        mon.notifyAll();
      }
    }

    /** Debugger thread: wait for the stepped fiber to take its step. */
    boolean awaitStepDone(long deadlineNanos) {
      synchronized (mon) {
        while (!stepDone) {
          if (state == RUNNING) {
            return false;
          }
          if (!waitUntil(deadlineNanos)) {
            return false;
          }
        }
        return state == PAUSED;
      }
    }

    private boolean waitUntil(long deadlineNanos) {
      long remaining = deadlineNanos - System.nanoTime();
      if (remaining <= 0) {
        return false;
      }
      try {
        mon.wait(remaining / 1_000_000L, (int) (remaining % 1_000_000L));
      } catch (InterruptedException ie) {
        Thread.currentThread().interrupt();
        return false;
      }
      return true;
    }
  }

  /** Per-worker acknowledgement cursor (one generation claimed once). */
  private static final class AckSlot {
    long seen = -1;
    /**
     * Test observable: number of {@code PAUSE_REQUESTED} generations this
     * worker acknowledged. Incremented under {@code mon} next to the shared
     * {@code acked} count, so a green all-stop round implies every live
     * worker's count advanced exactly once for that generation.
     */
    int acks = 0;
  }

  // ------------------------------------------------- leg A: pause/step/resume

  private static final int LEG_A_PARTIES = 4;
  private static final int LEG_A_ROUNDS = 6;

  /**
   * Concurrent pause/resume/step across N workers plus the controller thread.
   * Each round: all-stop, single-step fiber 0 with exact trap isolation, then
   * resume with no stale stepping marks. Any lost wakeup, stale bit, or
   * deadline expiry fails the leg.
   */
  private static void pauseResumeStepStress(int scale) {
    final PauseControl ctl = new PauseControl(LEG_A_PARTIES);
    final Fiber[] fibers = new Fiber[LEG_A_PARTIES];
    for (int i = 0; i < LEG_A_PARTIES; i++) {
      fibers[i] = freshFiber();
    }
    final AtomicInteger trapCount = new AtomicInteger();
    final Set<Fiber> trapSeen =
        Collections.newSetFromMap(new ConcurrentHashMap<>());
    final AtomicReference<Throwable> workerError = new AtomicReference<>();
    final AtomicBoolean stop = new AtomicBoolean();
    final AtomicInteger[] polls = new AtomicInteger[LEG_A_PARTIES];
    for (int i = 0; i < LEG_A_PARTIES; i++) {
      polls[i] = new AtomicInteger();
    }
    final CountDownLatch done = new CountDownLatch(LEG_A_PARTIES);
    final long workerDeadline = deadlineSecs(120);
    final long workerPollBound = 500_000L * scale;

    DapRuntimeGate.setArmed(false);
    DapRuntimeGate.untrapAll();
    DapRuntimeGate.setTrapHandler(
        (f, info) -> {
          trapCount.incrementAndGet();
          if (f != null) {
            trapSeen.add(f);
          }
        });
    List<Thread> workers = new ArrayList<>();
    try {
      for (int i = 0; i < LEG_A_PARTIES; i++) {
        final int idx = i;
        Thread t =
            new Thread(
                () -> {
                  AckSlot slot = new AckSlot();
                  try {
                    for (;;) {
                      DapRuntimeGate.onSafePointPoll(fibers[idx]);
                      if (!ctl.onSafePoint(fibers[idx], slot, workerDeadline)) {
                        workerError.compareAndSet(
                            null, new IllegalStateException("worker-" + idx + " safe-point deadline"));
                        break;
                      }
                      if (stop.get()) {
                        break;
                      }
                      if (polls[idx].incrementAndGet() >= workerPollBound) {
                        break;
                      }
                    }
                  } catch (RuntimeException e) {
                    workerError.compareAndSet(null, e);
                  } finally {
                    done.countDown();
                  }
                },
                "ghcd-litmus-worker-" + i);
        t.setDaemon(true);
        workers.add(t);
        t.start();
      }

      boolean roundsOk = true;
      String roundsDetail = "";
      for (int round = 0; round < LEG_A_ROUNDS && roundsOk; round++) {
        DapRuntimeGate.setArmed(true);
        for (Fiber f : fibers) {
          DapRuntimeGate.markStepping(f);
        }
        if (!ctl.requestPause()) {
          roundsOk = false;
          roundsDetail = "round " + round + ": pause refused while running";
          break;
        }
        if (!ctl.awaitPaused(deadlineSecs(60))) {
          roundsOk = false;
          roundsDetail = "round " + round + ": pause not acknowledged by all workers";
          break;
        }
        // All workers are parked past their last safe-point poll: reset the
        // trap observation so the step below is exactly attributable.
        trapCount.set(0);
        trapSeen.clear();
        if (!ctl.stepOne(fibers[0])) {
          roundsOk = false;
          roundsDetail = "round " + round + ": step refused while paused";
          break;
        }
        if (!ctl.awaitStepDone(deadlineSecs(60))) {
          roundsOk = false;
          roundsDetail = "round " + round + ": stepped fiber never took its step";
          break;
        }
        if (trapCount.get() < 1 || !trapSeen.equals(Set.of(fibers[0]))) {
          roundsOk = false;
          roundsDetail =
              "round " + round + ": step trap not isolated to fiber 0"
                  + " count=" + trapCount.get() + " seen=" + trapSeen.size();
          break;
        }
        // Non-stepped fibers stay parked with their marks intact.
        for (int i = 1; i < LEG_A_PARTIES; i++) {
          if (!DapRuntimeGate.isStepping(fibers[i])) {
            roundsOk = false;
            roundsDetail = "round " + round + ": parked fiber " + i + " lost its mark";
            break;
          }
        }
        if (!roundsOk) {
          break;
        }
        if (!ctl.resume()) {
          roundsOk = false;
          roundsDetail = "round " + round + ": resume refused while paused";
          break;
        }
        for (Fiber f : fibers) {
          DapRuntimeGate.clearStepping(f);
        }
        DapRuntimeGate.setArmed(false);
        for (int i = 0; i < LEG_A_PARTIES; i++) {
          if (DapRuntimeGate.isStepping(fibers[i])
              || (fibers[i].pollFlags & DapRuntimeGate.POLL_DEBUG_BIT) != 0) {
            roundsOk = false;
            roundsDetail = "round " + round + ": stale stepping state after resume";
            break;
          }
        }
        if (!roundsOk) {
          break;
        }
        try {
          Thread.sleep(5);
        } catch (InterruptedException ie) {
          Thread.currentThread().interrupt();
          roundsOk = false;
          roundsDetail = "round " + round + ": controller interrupted";
          break;
        }
      }
      check("pause-resume-step-rounds", roundsOk, roundsDetail);
      stop.set(true);
      // Release any worker parked across a failed round so the join is bounded.
      ctl.shutdown();
      boolean joined;
      try {
        joined = done.await(60, TimeUnit.SECONDS);
      } catch (InterruptedException ie) {
        Thread.currentThread().interrupt();
        joined = false;
      }
      check("pause-resume-step-no-livelock", joined, "workers did not terminate in 60s");
      check(
          "pause-resume-step-no-worker-error",
          workerError.get() == null,
          String.valueOf(workerError.get()));
      boolean progress = true;
      for (int i = 0; i < LEG_A_PARTIES; i++) {
        if (polls[i].get() == 0) {
          progress = false;
        }
      }
      check("pause-resume-step-progress", progress, "a worker never polled");
    } finally {
      stop.set(true);
      DapRuntimeGate.setTrapHandler(null);
      DapRuntimeGate.untrapAll();
      DapRuntimeGate.setArmed(false);
      for (Fiber f : fibers) {
        DapRuntimeGate.clearStepping(f);
      }
    }
  }

  /** Illegal controller transitions refuse deterministically. */
  private static void illegalTransitionsRefuse() {
    PauseControl ctl = new PauseControl(2);
    Fiber f = freshFiber();
    check("illegal-resume-while-running-refuses", !ctl.resume(), "resume accepted while running");
    check("illegal-step-while-running-refuses", !ctl.stepOne(f), "step accepted while running");
    check("illegal-null-step-refuses", !ctl.stepOne(null), "null step target accepted");
    ctl.requestPause();
    // parties=2 with no workers: the episode sits at PAUSE_REQUESTED, so a
    // second pause must refuse rather than reset the acknowledgement count.
    check("illegal-double-pause-refuses", !ctl.requestPause(), "second pause accepted mid-episode");
    ctl.shutdown();

    // Double-resume: drive a 1-party episode through one looping worker.
    PauseControl ctl3 = new PauseControl(1);
    Fiber g = freshFiber();
    AckSlot slot = new AckSlot();
    AtomicBoolean scratchStop = new AtomicBoolean();
    long scratchDeadline = deadlineSecs(30);
    Thread t =
        new Thread(
            () -> {
              while (!scratchStop.get()) {
                DapRuntimeGate.onSafePointPoll(g);
                if (!ctl3.onSafePoint(g, slot, scratchDeadline)) {
                  break;
                }
              }
            },
            "ghcd-litmus-scratch-parker");
    t.setDaemon(true);
    t.start();
    boolean paused = ctl3.requestPause() && ctl3.awaitPaused(deadlineSecs(30));
    check("scratch-episode-pauses", paused, "worker never acknowledged the pause");
    if (paused) {
      check("double-resume-first-accepts", ctl3.resume(), "valid resume refused");
      check("double-resume-second-refuses", !ctl3.resume(), "second resume accepted");
      boolean repause = ctl3.requestPause() && ctl3.awaitPaused(deadlineSecs(30));
      boolean reresume = repause && ctl3.resume();
      check("resume-restores-running", repause && reresume, "episode not reusable after resume");
    } else {
      check("double-resume-first-accepts", false, "no paused episode to resume");
      check("double-resume-second-refuses", true, "vacuous: never paused");
      check("resume-restores-running", false, "no episode to reuse");
    }
    scratchStop.set(true);
    ctl3.shutdown();
    try {
      t.join(35_000);
    } catch (InterruptedException ie) {
      Thread.currentThread().interrupt();
    }
    check("illegal-scratch-parker-reaped", !t.isAlive(), "scratch worker stuck");
  }

  // --------------------------------- leg B2: resume-then-repause race triad
  //
  // INV-QUAL-007 triad for the resume-then-repause lost-ack race (see Note
  // [Resume-then-repause acknowledgement] on {@link PauseControl#onSafePoint}):
  // a worker parked in generation N's wait() that misses the whole RUNNING
  // window of a back-to-back resume(); requestPause(); pair must acknowledge
  // generation N+1 from inside the same loop instead of parking without an
  // ack. The single-shot acknowledge-before-the-loop shape fails the tight
  // loop below on its first immediate repause (awaitPaused times out); the
  // per-iteration cursor passes every round.

  /**
   * Regression: single-party rapid {@code pause -> resume -> requestPause}
   * with zero delay between resume and repause. Fails before the fix (the
   * immediate repause is never acknowledged) and passes 100% after it.
   */
  private static void pauseResumeRepauseTightLoop(int scale) {
    PauseControl ctl = new PauseControl(1);
    Fiber g = freshFiber();
    AckSlot slot = new AckSlot();
    AtomicBoolean stop = new AtomicBoolean();
    AtomicReference<Throwable> workerError = new AtomicReference<>();
    long workerDeadline = deadlineSecs(180);
    Thread t =
        new Thread(
            () -> {
              try {
                while (!stop.get()) {
                  if (!ctl.onSafePoint(g, slot, workerDeadline)) {
                    break;
                  }
                }
              } catch (RuntimeException e) {
                workerError.compareAndSet(null, e);
              }
            },
            "ghcd-litmus-tight-repause-parker");
    t.setDaemon(true);
    t.start();
    boolean ok = true;
    String detail = "";
    int rounds = 60 * scale;
    for (int i = 0; i < rounds && ok; i++) {
      if (!ctl.requestPause()) {
        ok = false;
        detail = "round " + i + ": pause refused while running";
        break;
      }
      if (!ctl.awaitPaused(deadlineSecs(10))) {
        ok = false;
        detail = "round " + i + ": pause not acknowledged";
        break;
      }
      if (!ctl.resume()) {
        ok = false;
        detail = "round " + i + ": resume refused while paused";
        break;
      }
      // No sleep: the worker must acknowledge a repause it never saw
      // preceded by a RUNNING window.
      if (!ctl.requestPause()) {
        ok = false;
        detail = "round " + i + ": immediate repause refused while running";
        break;
      }
      if (!ctl.awaitPaused(deadlineSecs(10))) {
        ok = false;
        detail = "round " + i + ": immediate repause not acknowledged (lost ack)";
        break;
      }
      if (!ctl.resume()) {
        ok = false;
        detail = "round " + i + ": second resume refused while paused";
        break;
      }
    }
    check("pause-resume-repause-tight-loop", ok, detail);
    stop.set(true);
    ctl.shutdown();
    boolean joined;
    try {
      t.join(35_000);
      joined = !t.isAlive();
    } catch (InterruptedException ie) {
      Thread.currentThread().interrupt();
      joined = false;
    }
    check("pause-resume-repause-tight-loop-no-livelock", joined, "tight parker stuck");
    check(
        "pause-resume-repause-tight-loop-no-worker-error",
        workerError.get() == null,
        String.valueOf(workerError.get()));
    check(
        "pause-resume-repause-tight-loop-all-acked",
        !ok || slot.acks == 2 * rounds,
        "worker acked " + slot.acks + " of " + (2 * rounds));
  }

  /**
   * Positive (+): multi-party rapid pause/resume/repause cycles. All four
   * workers must acknowledge every generation, including generations whose
   * RUNNING window they never observed, with forward progress throughout.
   */
  private static void pauseResumeRepauseMultiparty(int scale) {
    final int parties = 4;
    PauseControl ctl = new PauseControl(parties);
    Fiber[] fibers = new Fiber[parties];
    for (int i = 0; i < parties; i++) {
      fibers[i] = freshFiber();
    }
    AtomicBoolean stop = new AtomicBoolean();
    AtomicReference<Throwable> workerError = new AtomicReference<>();
    AckSlot[] slots = new AckSlot[parties];
    for (int i = 0; i < parties; i++) {
      slots[i] = new AckSlot();
    }
    CountDownLatch done = new CountDownLatch(parties);
    long workerDeadline = deadlineSecs(180);
    List<Thread> workers = new ArrayList<>();
    for (int i = 0; i < parties; i++) {
      final int idx = i;
      Thread t =
          new Thread(
              () -> {
                AckSlot slot = slots[idx];
                try {
                  for (;;) {
                    if (!ctl.onSafePoint(fibers[idx], slot, workerDeadline)) {
                      workerError.compareAndSet(
                          null, new IllegalStateException("mp-worker-" + idx + " deadline"));
                      break;
                    }
                    if (stop.get()) {
                      break;
                    }
                  }
                } catch (RuntimeException e) {
                  workerError.compareAndSet(null, e);
                } finally {
                  done.countDown();
                }
              },
              "ghcd-litmus-mp-repause-" + i);
      t.setDaemon(true);
      workers.add(t);
      t.start();
    }
    boolean ok = true;
    String detail = "";
    int rounds = 12 * scale;
    try {
      for (int i = 0; i < rounds && ok; i++) {
        if (!ctl.requestPause()) {
          ok = false;
          detail = "round " + i + ": pause refused";
          break;
        }
        if (!ctl.awaitPaused(deadlineSecs(30))) {
          ok = false;
          detail = "round " + i + ": pause not acknowledged by all parties";
          break;
        }
        if (!ctl.resume()) {
          ok = false;
          detail = "round " + i + ": resume refused";
          break;
        }
        if (!ctl.requestPause()) {
          ok = false;
          detail = "round " + i + ": immediate repause refused";
          break;
        }
        if (!ctl.awaitPaused(deadlineSecs(30))) {
          ok = false;
          detail = "round " + i + ": immediate repause not acknowledged by all";
          break;
        }
        if (!ctl.resume()) {
          ok = false;
          detail = "round " + i + ": second resume refused";
          break;
        }
      }
    } finally {
      stop.set(true);
      ctl.shutdown();
    }
    check("pause-resume-repause-multiparty-rounds", ok, detail);
    boolean joined;
    try {
      joined = done.await(60, TimeUnit.SECONDS);
    } catch (InterruptedException ie) {
      Thread.currentThread().interrupt();
      joined = false;
    }
    check("pause-resume-repause-multiparty-no-livelock", joined, "mp workers stuck");
    check(
        "pause-resume-repause-multiparty-no-worker-error",
        workerError.get() == null,
        String.valueOf(workerError.get()));
    // Exact ack accounting: two all-stops per round, and every green round
    // implies every worker acknowledged that generation exactly once — even
    // workers that never observed an intermediate RUNNING window. This is
    // load-independent, unlike observing a RUNNING return per worker.
    int wantAcks = 2 * rounds;
    boolean allAcked = true;
    String ackDetail = "";
    for (int i = 0; i < parties; i++) {
      if (slots[i].acks != wantAcks) {
        allAcked = false;
        ackDetail = "worker " + i + " acked " + slots[i].acks + " of " + wantAcks;
      }
    }
    check("pause-resume-repause-multiparty-all-acked", !ok || allAcked, ackDetail);
  }

  /**
   * Positive (+): step-then-resume-then-immediate-repause. The stepped fiber
   * takes exactly one step, the episode resumes, and the very next generation
   * re-parks every worker without a lost ack.
   */
  private static void stepThenResumeRepause(int scale) {
    PauseControl ctl = new PauseControl(1);
    Fiber g = freshFiber();
    AckSlot slot = new AckSlot();
    AtomicBoolean stop = new AtomicBoolean();
    AtomicInteger trapCount = new AtomicInteger();
    DapRuntimeGate.setArmed(true);
    DapRuntimeGate.markStepping(g);
    DapRuntimeGate.setTrapHandler((f, info) -> trapCount.incrementAndGet());
    long workerDeadline = deadlineSecs(180);
    Thread t =
        new Thread(
            () -> {
              try {
                while (!stop.get()) {
                  DapRuntimeGate.onSafePointPoll(g);
                  if (!ctl.onSafePoint(g, slot, workerDeadline)) {
                    break;
                  }
                }
              } catch (RuntimeException e) {
                // Fail-closed below via the join and trap checks.
              }
            },
            "ghcd-litmus-step-repause-parker");
    t.setDaemon(true);
    try {
      t.start();
      boolean ok = true;
      String detail = "";
      int rounds = 12 * scale;
      for (int i = 0; i < rounds && ok; i++) {
        if (!ctl.requestPause()) {
          ok = false;
          detail = "round " + i + ": pause refused";
          break;
        }
        if (!ctl.awaitPaused(deadlineSecs(30))) {
          ok = false;
          detail = "round " + i + ": pause not acknowledged";
          break;
        }
        trapCount.set(0);
        if (!ctl.stepOne(g)) {
          ok = false;
          detail = "round " + i + ": step refused while paused";
          break;
        }
        if (!ctl.awaitStepDone(deadlineSecs(30))) {
          ok = false;
          detail = "round " + i + ": stepped fiber never took its step";
          break;
        }
        if (trapCount.get() < 1) {
          ok = false;
          detail = "round " + i + ": step trap never fired";
          break;
        }
        if (!ctl.resume()) {
          ok = false;
          detail = "round " + i + ": resume refused after step";
          break;
        }
        if (!ctl.requestPause()) {
          ok = false;
          detail = "round " + i + ": immediate repause refused";
          break;
        }
        if (!ctl.awaitPaused(deadlineSecs(30))) {
          ok = false;
          detail = "round " + i + ": immediate post-step repause not acknowledged";
          break;
        }
        if (!ctl.resume()) {
          ok = false;
          detail = "round " + i + ": final resume refused";
          break;
        }
      }
      check("step-resume-repause-rounds", ok, detail);
      check(
          "step-resume-repause-all-acked",
          !ok || slot.acks == 2 * rounds,
          "worker acked " + slot.acks + " of " + (2 * rounds));
    } finally {
      stop.set(true);
      ctl.shutdown();
      DapRuntimeGate.setTrapHandler(null);
      DapRuntimeGate.clearStepping(g);
      DapRuntimeGate.setArmed(false);
      try {
        t.join(35_000);
      } catch (InterruptedException ie) {
        Thread.currentThread().interrupt();
      }
      check("step-resume-repause-no-livelock", !t.isAlive(), "step parker stuck");
    }
  }

  /**
   * Negative (-): illegal transitions around the stepping state refuse
   * deterministically, and expired/deadlined waits fail closed without
   * hanging.
   */
  private static void resumeRepauseRefusals() {
    // One parked worker (fiber g) plus a step target no worker ever polls
    // (fiber other): the episode reaches STEPPING and stays there, so every
    // refusal below is exercised against the live stepping state.
    PauseControl ctl = new PauseControl(1);
    Fiber g = freshFiber();
    Fiber other = freshFiber();
    AckSlot slot = new AckSlot();
    AtomicBoolean stop = new AtomicBoolean();
    long workerDeadline = deadlineSecs(120);
    Thread t =
        new Thread(
            () -> {
              try {
                while (!stop.get()) {
                  if (!ctl.onSafePoint(g, slot, workerDeadline)) {
                    break;
                  }
                }
              } catch (RuntimeException e) {
                // Joined and reported below via the livelock check.
              }
            },
            "ghcd-litmus-refusal-parker");
    t.setDaemon(true);
    t.start();
    boolean paused = ctl.requestPause() && ctl.awaitPaused(deadlineSecs(30));
    check("refusal-episode-pauses", paused, "parked worker never acknowledged the pause");
    if (!paused) {
      stop.set(true);
      ctl.shutdown();
      try {
        t.join(35_000);
      } catch (InterruptedException ie) {
        Thread.currentThread().interrupt();
      }
      check("resume-while-stepping-refuses", true, "vacuous: never paused");
      check("repause-while-stepping-refuses", true, "vacuous: never paused");
      check("second-step-while-stepping-refuses", true, "vacuous: never paused");
      check("await-paused-while-running-refuses", true, "vacuous: never paused");
      check("expired-safe-point-fails-closed", true, "vacuous: never paused");
      check("step-done-without-step-times-out", true, "vacuous: never paused");
      return;
    }
    check("refusal-step-accepted", ctl.stepOne(other), "valid step refused while paused");
    // The episode is STEPPING with an untaken target: resume, repause, and a
    // second step must all refuse while the parked worker stays parked.
    check("resume-while-stepping-refuses", !ctl.resume(), "resume accepted while stepping");
    check(
        "repause-while-stepping-refuses",
        !ctl.requestPause(),
        "pause accepted while stepping");
    check(
        "second-step-while-stepping-refuses",
        !ctl.stepOne(g),
        "second step accepted while stepping");
    // Nobody takes the step, so the step-done wait must time out instead of
    // hanging; use a short deadline so the refusal is prompt.
    check(
        "step-done-without-step-times-out",
        !ctl.awaitStepDone(System.nanoTime() + 50_000_000L),
        "step-done returned true with no step taken");
    stop.set(true);
    ctl.shutdown();
    try {
      t.join(35_000);
    } catch (InterruptedException ie) {
      Thread.currentThread().interrupt();
    }
    check("refusal-parker-reaped", !t.isAlive(), "refusal worker stuck");
    // Fresh RUNNING episode: awaitPaused must refuse rather than claim a pause.
    PauseControl idle = new PauseControl(1);
    check(
        "await-paused-while-running-refuses",
        !idle.awaitPaused(System.nanoTime() + 50_000_000L),
        "awaitPaused accepted while running");

    // Expired safe-point deadline fails closed promptly, even mid-episode.
    PauseControl ctl2 = new PauseControl(1);
    Fiber h = freshFiber();
    AckSlot slot2 = new AckSlot();
    ctl2.requestPause();
    long past = System.nanoTime() - 1L;
    long enter = System.nanoTime();
    boolean expired = !ctl2.onSafePoint(h, slot2, past);
    long elapsedMs = (System.nanoTime() - enter) / 1_000_000L;
    check("expired-safe-point-fails-closed", expired, "expired deadline returned true");
    check(
        "expired-safe-point-prompt",
        elapsedMs < 5_000L,
        "expired deadline blocked for " + elapsedMs + "ms");
    ctl2.shutdown();
  }

  // ------------------------------------------ leg C: shadow snapshot isolation

  private static final int LEG_C_PINNED = 8;
  private static final int LEG_C_POOL = 6;

  /**
   * Shadow readers run private watch episodes over shared pre-existing thunks
   * while host mutators claim, publish, and revert a neighbouring pool.
   * Afterwards every pinned thunk is still untouched, the blackholed thunk
   * still names its paused owner, and every reader memo discards cleanly.
   */
  private static void shadowSnapshotIsolation(int scale) {
    Probe probe = new Probe("litmus-probe");
    Probe blackholedProbe = new Probe("litmus-blackholed");
    final Thunk[] pinned = new Thunk[LEG_C_PINNED];
    for (int i = 0; i < LEG_C_PINNED; i++) {
      pinned[i] = Thunk.of(probe.self, new long[] {i}, new Object[0]);
    }
    final Thunk blackholed = new Thunk(blackholedProbe.self);
    final Fiber pausedOwner = freshFiber();
    if (!blackholed.tryClaimUnevaluated(pausedOwner)) {
      check("shadow-setup-blackhole", false, "test claim failed");
      return;
    }
    check("shadow-setup-blackhole", true, "");
    final Set<Fiber> pausedSet = Set.of(pausedOwner);

    final Thunk[] pool = new Thunk[LEG_C_POOL];
    for (int i = 0; i < LEG_C_POOL; i++) {
      pool[i] = new Thunk(probe.self);
    }
    final AtomicReference<Throwable> failure = new AtomicReference<>();
    final int readerRounds = 1_200 * scale;
    final int mutatorRounds = 3_000 * scale;
    final int readers = 2;
    final int mutators = 2;
    final CountDownLatch done = new CountDownLatch(readers + mutators);
    final ShadowEvalContext[] contexts = new ShadowEvalContext[readers];
    final int[] memoAtEnd = new int[readers];

    List<Thread> threads = new ArrayList<>();
    for (int r = 0; r < readers; r++) {
      final int idx = r;
      final ShadowEvalContext ctx = new ShadowEvalContext(100L + idx);
      contexts[idx] = ctx;
      ctx.addPausedFiber(pausedOwner, 7);
      Thread t =
          new Thread(
              () -> {
                try {
                  for (int n = 0; n < readerRounds; n++) {
                    for (Thunk p : pinned) {
                      if (ctx.resolveShadow(p) != p) {
                        failure.compareAndSet(
                            null, new IllegalStateException("shadow mis-resolved pinned thunk"));
                        return;
                      }
                      String s = ctx.peek(p);
                      if (!s.startsWith("<thunk: litmus-probe")) {
                        failure.compareAndSet(
                            null, new IllegalStateException("shadow mis-rendered: " + s));
                        return;
                      }
                    }
                    String bh = ctx.peek(blackholed);
                    if (!"<blackholed by paused Fiber #7>".equals(bh)) {
                      failure.compareAndSet(
                          null, new IllegalStateException("blackhole mislabelled: " + bh));
                      return;
                    }
                    if (!ShadowEvalContext.isBlackholedByPaused(blackholed, pausedSet)) {
                      failure.compareAndSet(
                          null, new IllegalStateException("paused-owner not detected"));
                      return;
                    }
                  }
                  memoAtEnd[idx] = ctx.memoSize();
                } catch (RuntimeException e) {
                  failure.compareAndSet(null, e);
                } finally {
                  done.countDown();
                }
              },
              "ghcd-litmus-shadow-reader-" + r);
      threads.add(t);
    }
    for (int m = 0; m < mutators; m++) {
      final int idx = m;
      Thread t =
          new Thread(
              () -> {
                Fiber mf = freshFiber();
                try {
                  for (int n = 0; n < mutatorRounds; n++) {
                    Thunk target = pool[(n + idx) % LEG_C_POOL];
                    if (target.tryClaimUnevaluated(mf)) {
                      if ((n & 1) == 0) {
                        target.publish("host-value-" + n);
                      } else {
                        target.revertBlackhole();
                      }
                    }
                  }
                } catch (RuntimeException e) {
                  failure.compareAndSet(null, e);
                } finally {
                  done.countDown();
                }
              },
              "ghcd-litmus-host-mutator-" + m);
      threads.add(t);
    }
    for (Thread t : threads) {
      t.setDaemon(true);
      t.start();
    }
    boolean joined;
    try {
      joined = done.await(120, TimeUnit.SECONDS);
    } catch (InterruptedException ie) {
      Thread.currentThread().interrupt();
      joined = false;
    }
    check("shadow-no-hang", joined, "readers/mutators did not finish in 120s");
    check(
        "shadow-no-thread-error",
        failure.get() == null,
        String.valueOf(failure.get()));
    boolean pinnedIntact = true;
    for (Thunk p : pinned) {
      if (p.stateAcquire() != Thunk.UNEVALUATED || p.blackholeOwnerAcquire() != null) {
        pinnedIntact = false;
      }
    }
    check("shadow-host-heap-untouched", pinnedIntact, "a pinned thunk was claimed or blackholed");
    check(
        "shadow-blackhole-undisturbed",
        blackholed.stateAcquire() == Thunk.BLACKHOLE
            && blackholed.blackholeOwnerAcquire() == pausedOwner,
        "blackhole owner disturbed by shadow readers");
    // Only resolveShadow memos (peek never does): one entry per pinned thunk.
    // The blackholed thunk is peeked but never resolveShadowed, so it stays
    // out of the memo by construction.
    boolean memosPrivate = true;
    for (int r = 0; r < readers; r++) {
      if (memoAtEnd[r] != LEG_C_PINNED) {
        memosPrivate = false;
      }
    }
    check(
        "shadow-memo-private",
        memosPrivate,
        "reader memo size unexpected (want " + LEG_C_PINNED + ")");
    for (ShadowEvalContext ctx : contexts) {
      ctx.discard();
    }
    boolean drained = true;
    for (ShadowEvalContext ctx : contexts) {
      if (ctx.memoSize() != 0 || ctx.pausedCountForTests() != 0) {
        drained = false;
      }
    }
    check("shadow-discard-drains", drained, "discard leaked memo or paused table");
    blackholed.revertBlackhole();
    check(
        "shadow-blackhole-reverted",
        blackholed.stateAcquire() == Thunk.UNEVALUATED,
        "state=" + blackholed.stateAcquire());

    // Pure-fence: effectful watches abort deterministically, even after discard.
    ShadowEvalContext fence = new ShadowEvalContext(999L);
    String[] prims = {"writeMutVar#", "takeMVar#", "putMVar#", "retry#", "ffiCall"};
    for (String prim : prims) {
      boolean aborted = false;
      String rendered = "";
      try {
        fence.fenceMutating(prim, "Watch.hs:1:1");
      } catch (ShadowEvalContext.PureFenceAbort a) {
        aborted = true;
        rendered = a.render();
      }
      check("shadow-fence-" + prim, aborted, "no abort for " + prim);
      if (aborted) {
        check(
            "shadow-fence-render-" + prim,
            rendered.contains(prim) && rendered.contains("Force In-Place"),
            "render: " + rendered);
      }
    }
    fence.discard();
    boolean stillAborts = false;
    try {
      fence.fenceMutating("writeMutVar#", "Watch.hs:1:1");
    } catch (ShadowEvalContext.PureFenceAbort a) {
      stillAborts = true;
    }
    check("shadow-fence-after-discard", stillAborts, "discarded context stopped fencing");
  }

  // ------------------------------------------------ leg G: gate visibility hammer

  /**
   * Weak-memory hammer over the gate marks: N threads drive
   * mark/clear/shouldBounce concurrently, first armed then disarmed. Final
   * state is exact: no stepping mark, no debug poll bit, disarmed, no traps.
   */
  private static void gateVisibilityHammer(int scale) {
    final int parties = 4;
    final int iters = 4_000 * scale;
    final AtomicReference<Throwable> failure = new AtomicReference<>();
    final Fiber[] fibers = new Fiber[parties];
    for (int i = 0; i < parties; i++) {
      fibers[i] = freshFiber();
    }

    DapRuntimeGate.setArmed(true);
    runHammerPhase(fibers, parties, iters, true, failure, "armed");
    for (Fiber f : fibers) {
      DapRuntimeGate.clearStepping(f);
    }
    DapRuntimeGate.setArmed(false);
    runHammerPhase(fibers, parties, iters, false, failure, "disarmed");

    DapRuntimeGate.untrapAll();
    DapRuntimeGate.setArmed(false);
    for (Fiber f : fibers) {
      DapRuntimeGate.clearStepping(f);
    }
    check(
        "gate-hammer-no-thread-error",
        failure.get() == null,
        String.valueOf(failure.get()));
    boolean clean = !DapRuntimeGate.isArmedFast() && !DapRuntimeGate.hasTraps();
    for (Fiber f : fibers) {
      f.refreshPollFlags();
      if (DapRuntimeGate.isStepping(f) || (f.pollFlags & DapRuntimeGate.POLL_DEBUG_BIT) != 0) {
        clean = false;
      }
    }
    check("gate-hammer-final-clean", clean, "stale gate state survived the hammer");
    check(
        "gate-hammer-null-inputs",
        DapRuntimeGate.trapFlagsOf(null) == 0 && !DapRuntimeGate.isStepping(null),
        "null inputs misbehave");
  }

  private static void runHammerPhase(
      Fiber[] fibers,
      int parties,
      int iters,
      boolean armed,
      AtomicReference<Throwable> failure,
      String phase) {
    CountDownLatch done = new CountDownLatch(parties);
    for (int i = 0; i < parties; i++) {
      final int idx = i;
      Thread t =
          new Thread(
              () -> {
                try {
                  for (int n = 0; n < iters; n++) {
                    DapRuntimeGate.markStepping(fibers[idx]);
                    if (!DapRuntimeGate.isStepping(fibers[idx])) {
                      throw new IllegalStateException(phase + ": mark lost");
                    }
                    boolean bounce = DapRuntimeGate.shouldBounce(fibers[idx], 0L, null);
                    if (bounce != armed) {
                      throw new IllegalStateException(
                          phase + ": bounce=" + bounce + " while stepping");
                    }
                    DapRuntimeGate.clearStepping(fibers[idx]);
                    if (DapRuntimeGate.isStepping(fibers[idx])) {
                      throw new IllegalStateException(phase + ": clear lost");
                    }
                    if (DapRuntimeGate.shouldBounce(fibers[idx], 0L, null)) {
                      throw new IllegalStateException(phase + ": cleared fiber bounces");
                    }
                  }
                } catch (RuntimeException e) {
                  failure.compareAndSet(null, e);
                } finally {
                  done.countDown();
                }
              },
              "ghcd-litmus-hammer-" + phase + "-" + i);
      t.setDaemon(true);
      t.start();
    }
    boolean joined;
    try {
      joined = done.await(120, TimeUnit.SECONDS);
    } catch (InterruptedException ie) {
      Thread.currentThread().interrupt();
      joined = false;
    }
    check("gate-hammer-" + phase + "-joins", joined, phase + " phase hung");
  }

  // --------------------------------- leg D: throwTo/cancel at paused safe points

  /**
   * Async delivery while the target is paused under the debug gate: the throw
   * raises at the next safe point and the debug trap fires there too. Then
   * revocation-before-delivery cancels cleanly, and a masked-uninterruptible
   * target defers until it unmasks.
   */
  private static void throwToWhilePaused() {
    AsyncHarness ah = new AsyncHarness();
    Fiber f = new Fiber(Abi.DEFAULT_FUEL, 64, false);
    f.asyncHarness = ah;
    f.mask = Abi.UNMASKED;
    f.pushInfo(Stop.frame(0, 0));
    TakePayload handler = new TakePayload("litmus-throw");
    handler.self = Info.block(handler, 0, Abi.FUNCTION, "litmus-h", 0, 0, 0, 0);
    if (!CatchFrame.push(f, handler.self, Abi.UNMASKED)) {
      check("throwto-paused-catch-push", false, "reserve failed");
      return;
    }
    check("throwto-paused-catch-push", true, "");
    DoneBody body = new DoneBody();
    f.next = Info.block(body, 0, Abi.FUNCTION, "litmus-body", 0, 0, 0, 0);

    AtomicInteger trapCount = new AtomicInteger();
    DapRuntimeGate.setArmed(true);
    DapRuntimeGate.markStepping(f);
    DapRuntimeGate.setTrapHandler((tf, info) -> trapCount.incrementAndGet());
    try {
      HsException ex = new HsException(HsException.USER, "litmus-throw");
      ah.throwTo(f, ex, "litmus-paused");
      int st = ah.tryDeliver(f, "litmus-paused-site");
      check(
          "throwto-paused-delivers-at-safe-point",
          st == Abi.RAISE && f.raised == ex && f.deliveringAsync,
          "status=" + st + " raised=" + f.raised + " delivering=" + f.deliveringAsync);
      // The paused safe-point poll fires the debug trap without adding an
      // async delivery point (INV-RTS-002): delivery already happened above.
      DapRuntimeGate.onSafePointPoll(f);
      check("throwto-paused-trap-fires", trapCount.get() >= 1, "count=" + trapCount.get());
      int end = Dispatcher.run(f);
      check(
          "throwto-paused-handler-runs",
          handler.saw.get() && handler.payloadOk.get() && body.runs.get() == 0,
          "saw=" + handler.saw.get() + " payloadOk=" + handler.payloadOk.get()
              + " bodyRuns=" + body.runs.get());
      // Note: FiberState.DONE is published by the owning Scheduler on
      // requeue, not by Dispatcher.run on a standalone fiber; DONE here is
      // the dispatch status plus a cleared raise.
      check(
          "throwto-paused-fiber-done",
          end == Abi.DONE && f.raised == null,
          "end=" + end + " raised=" + f.raised);
    } finally {
      DapRuntimeGate.setTrapHandler(null);
      DapRuntimeGate.clearStepping(f);
      DapRuntimeGate.setArmed(false);
      DapRuntimeGate.untrapAll();
    }
  }

  /** Revocation before delivery cancels the throw: the fiber runs normally. */
  private static void throwToCancelledBeforeDelivery() {
    AsyncHarness ah = new AsyncHarness();
    Fiber f = new Fiber(Abi.DEFAULT_FUEL, 64, false);
    f.asyncHarness = ah;
    f.mask = Abi.UNMASKED;
    HsException ex = new HsException(HsException.USER, "litmus-cancel");
    AsyncReq req = ah.throwTo(f, ex, "litmus-cancel");
    check("throwto-cancel-revokes", req.claimRevoked(), "revoke refused");
    int st = ah.tryDeliver(f, "litmus-cancel-site");
    check(
        "throwto-cancel-delivers-nothing",
        st != Abi.RAISE && f.raised == null && !f.deliveringAsync,
        "status=" + st + " raised=" + f.raised);
    f.pushInfo(Stop.frame(0, 0));
    DoneBody body = new DoneBody();
    f.next = Info.block(body, 0, Abi.FUNCTION, "litmus-cancel-body", 0, 0, 0, 0);
    int end = Dispatcher.run(f);
    check(
        "throwto-cancel-runs-on",
        end == Abi.DONE && body.runs.get() == 1,
        "end=" + end + " bodyRuns=" + body.runs.get() + " state=" + f.state);
  }

  /** A masked-uninterruptible target defers the throw until it unmasks. */
  private static void throwToMaskedDefersUntilUnmask() {
    AsyncHarness ah = new AsyncHarness();
    Fiber f = new Fiber(Abi.DEFAULT_FUEL, 64, false);
    f.asyncHarness = ah;
    f.mask = Abi.MASKED_UNINTERRUPTIBLE;
    HsException ex = new HsException(HsException.USER, "litmus-masked");
    ah.throwTo(f, ex, "litmus-masked");
    int st = ah.tryDeliver(f, "litmus-masked-site");
    check(
        "throwto-masked-defers",
        st != Abi.RAISE && f.raised == null,
        "masked target raised: status=" + st + " raised=" + f.raised);
    // Resume/unmask at the next safe point: the deferred throw now raises.
    f.mask = Abi.UNMASKED;
    int st2 = ah.tryDeliver(f, "litmus-unmasked-site");
    check(
        "throwto-unmasked-delivers",
        st2 == Abi.RAISE && f.raised == ex && f.deliveringAsync,
        "status=" + st2 + " raised=" + f.raised);
    f.pushInfo(Stop.frame(0, 0));
    TakePayload handler = new TakePayload("litmus-masked");
    handler.self = Info.block(handler, 0, Abi.FUNCTION, "litmus-mh", 0, 0, 0, 0);
    if (!CatchFrame.push(f, handler.self, Abi.UNMASKED)) {
      check("throwto-masked-catch-push", false, "reserve failed");
      return;
    }
    check("throwto-masked-catch-push", true, "");
    DoneBody body = new DoneBody();
    f.next = Info.block(body, 0, Abi.FUNCTION, "litmus-masked-body", 0, 0, 0, 0);
    int end = Dispatcher.run(f);
    check(
        "throwto-masked-handler-runs",
        handler.saw.get() && handler.payloadOk.get() && end == Abi.DONE,
        "saw=" + handler.saw.get() + " end=" + end);
  }

  // ------------------------------------------------- leg F: null/closed refuse

  /** Null fibers, null closures, and discarded contexts fail closed, never throw. */
  private static void nullAndClosedRefuse() {
    DapRuntimeGate.setArmed(false);
    DapRuntimeGate.untrapAll();
    // Disarmed: every inspection string is the constant fast-path sentinel and
    // no fiber or closure field is read.
    boolean quiet = true;
    try {
      DapRuntimeGate.markStepping(null);
      DapRuntimeGate.clearStepping(null);
      quiet =
          !DapRuntimeGate.isStepping(null)
              && !DapRuntimeGate.shouldBounce(null, 0L, null)
              && DapRuntimeGate.INSPECT_DISARMED.equals(DapRuntimeGate.tsoStateOf(null))
              && DapRuntimeGate.INSPECT_DISARMED.equals(DapRuntimeGate.costCentreTraceOf(null))
              && DapRuntimeGate.INSPECT_DISARMED.equals(DapRuntimeGate.evalTraceOf(null))
              && DapRuntimeGate.INSPECT_DISARMED.equals(DapRuntimeGate.closureDescribe(null))
              && DapRuntimeGate.pausedTsoTable(null).isEmpty()
              && "null".equals(ShadowEvalContext.peekStatic(null))
              && new ShadowEvalContext(1L).resolveShadow(null) == null;
    } catch (RuntimeException e) {
      quiet = false;
    }
    check("null-inputs-fail-closed", quiet, "null input threw or mis-rendered");

    // Armed: null fibers and closures report the fail-closed sentinels.
    DapRuntimeGate.setArmed(true);
    boolean armedQuiet = true;
    try {
      armedQuiet =
          DapRuntimeGate.INSPECT_NO_FIBER.equals(DapRuntimeGate.tsoStateOf(null))
              && DapRuntimeGate.INSPECT_NO_FIBER.equals(DapRuntimeGate.costCentreTraceOf(null))
              && DapRuntimeGate.INSPECT_NO_FIBER.equals(DapRuntimeGate.evalTraceOf(null))
              && "<unknown var null>".equals(DapRuntimeGate.closureDescribe(null))
              && DapRuntimeGate.pausedTsoTable(null).isEmpty();
    } catch (RuntimeException e) {
      armedQuiet = false;
    } finally {
      DapRuntimeGate.setArmed(false);
      DapRuntimeGate.untrapAll();
    }
    check("null-inputs-armed-fail-closed", armedQuiet, "armed null input threw");

    // A discarded (closed) episode stays usable and keeps fencing.
    ShadowEvalContext ctx = new ShadowEvalContext(7L);
    Probe probe = new Probe("litmus-closed");
    Thunk t = new Thunk(probe.self);
    ctx.addPausedFiber(freshFiber(), 1);
    ctx.resolveShadow(t);
    ctx.discard();
    ctx.discard();
    boolean closedOk = ctx.memoSize() == 0 && ctx.pausedCountForTests() == 0;
    try {
      closedOk = closedOk && ctx.resolveShadow(t) == t && ctx.memoSize() == 1;
      closedOk = closedOk && ctx.peek(t).startsWith("<thunk: litmus-closed");
      try {
        ctx.fenceMutating("writeMutVar#", "Watch.hs:1:1");
        closedOk = false;
      } catch (ShadowEvalContext.PureFenceAbort a) {
        closedOk = closedOk && a.render().contains("Force In-Place");
      }
    } catch (RuntimeException e) {
      closedOk = false;
    }
    check("closed-context-refuses-cleanly", closedOk, "discarded context misbehaved");
  }

  // ------------------------------------------------------------------ driver

  /**
   * Optional scale argument multiplies the stress counts (1..4, default 1).
   * Anything else is refused with exit code 2.
   */
  public static void main(String[] args) {
    int scale = 1;
    if (args.length > 1) {
      System.err.println("usage: GhcdConcurrencyLitmusCheck [scale 1..4]");
      System.exit(2);
      return;
    }
    if (args.length == 1) {
      try {
        scale = Integer.parseInt(args[0]);
      } catch (NumberFormatException e) {
        System.err.println("usage: GhcdConcurrencyLitmusCheck [scale 1..4]");
        System.exit(2);
        return;
      }
      if (scale < 1 || scale > 4) {
        System.err.println("usage: GhcdConcurrencyLitmusCheck [scale 1..4]");
        System.exit(2);
        return;
      }
    }

    pauseResumeStepStress(scale);
    illegalTransitionsRefuse();
    pauseResumeRepauseTightLoop(scale);
    pauseResumeRepauseMultiparty(scale);
    stepThenResumeRepause(scale);
    resumeRepauseRefusals();
    shadowSnapshotIsolation(scale);
    gateVisibilityHammer(scale);
    throwToWhilePaused();
    throwToCancelledBeforeDelivery();
    throwToMaskedDefersUntilUnmask();
    nullAndClosedRefuse();

    if (!FAILURES.isEmpty()) {
      System.out.println("failed: " + FAILURES);
      System.exit(1);
    }
    System.out.println("ghcd-concurrency-litmus-cases " + passed);
    System.out.println("GhcdConcurrencyLitmusCheck: " + passed + "/" + passed + " legs green");
  }
}
