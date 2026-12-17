// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

/**
 * Helper session, native-outcome capture, and shared step budget (Goal 0028
 * bound-task slice; adopted seam in Goal 0024).
 *
 * <p>{@link Session} is the helper-side shape of one {@link BoundTask}
 * transfer generation: bind the live offer, run eligible work (see {@link
 * BoundTaskEligibility}), and post the RELEASED ACK in {@code finally}. A
 * helper failure records a terminal handback (first cause wins) in the same
 * {@code finally}; the integrator's Main/Scheduler wiring consumes the cause
 * and the ACK. A session whose generation was revoked (native return before
 * bind) binds nothing, runs nothing, and ACKs nothing.
 *
 * <p>{@link NativeOutcome} is the errno capture discipline: the native
 * boundary captures (result, errno) AFTER the downcall unwinds, holding no
 * capability, RTS, segment, or task lock; {@link NativeOutcome#publishTo}
 * then applies the captured pair to the fiber under {@link RtsLock#LOCK}
 * with C errno semantics (errno recorded if and only if the result is -1;
 * success preserves the cell, exactly like the scheduler's safe-io apply).
 *
 * <p>{@link Budget} is the shared Main-loop step cap (SR1: exactly 100000
 * successful steps): the Main loop and every helper charge the SAME budget
 * instance, so helper steps count against the cap. Charging is atomic
 * all-or-nothing: a refused charge executes nothing and mutates nothing, and
 * no step ever executes past the cap.
 *
 * <p>Note [B3 Helper Cold Outlining]
 * ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
 * Session acquire/bind/release, outcome capture/publish, and budget charge
 * are the hot handoff entries: every refusal constructor lives in the cold
 * {@code failNull} / {@code failState} / {@code failArg} builders out of line,
 * so the hot entries keep zero string concatenation and stay under the C2
 * 325B inline budget. Messages, verdicts, and atomicity are byte-identical.
 */
public final class BoundTaskHelper {
  private BoundTaskHelper() {}

  /**
   * One helper's session on one transfer generation. Single-helper-thread
   * confined except {@link #terminalCause}, which the integrator reads after
   * the helper finished. Usage:
   *
   * <pre>
   * BoundTaskHelper.Session s = new BoundTaskHelper.Session(task, Thread.currentThread());
   * if (s.acquire()) {
   *   try {
   *     if (s.bind()) {
   *       ... run eligible work, charging the shared budget ...
   *     }
   *   } catch (Throwable t) {
   *     s.handbackTerminal(String.valueOf(t));
   *     throw t;
   *   } finally {
   *     s.release();
   *   }
   * }
   * </pre>
   */
  public static final class Session {
    private final BoundTask task;
    private final Thread helper;
    private long generation = -1;
    private boolean bound;
    private boolean released;
    private volatile String terminalCause;

    /**
     * @param task the bound task offering its capability (non-null)
     * @param helper the helper carrier identity (non-null; never started here)
     */
    public Session(BoundTask task, Thread helper) {
      if (task == null) {
        throw failNull("BoundTaskHelper.Session task");
      }
      if (helper == null) {
        throw failNull("BoundTaskHelper.Session helper");
      }
      this.task = task;
      this.helper = helper;
    }

    /**
     * Adopt the currently offered generation. Returns true with the live
     * OFFERED generation adopted, false when no offer is outstanding (the
     * owner is live: no stealing). One-shot: a second call returns whether
     * the adopted generation is still the live one without re-adopting.
     */
    public synchronized boolean acquire() {
      if (generation >= 0) {
        return task.isLive(generation);
      }
      // Atomic adopt (single task-monitor section in BoundTask): a HELD,
      // revoked, or freshly re-offered generation can never be adopted
      // through a phase/epoch/isLive read race.
      long g = task.adoptOfferedGeneration();
      if (g < 0) {
        return false;
      }
      generation = g;
      return true;
    }

    /** The adopted generation, or -1 before {@link #acquire} succeeds. */
    public synchronized long generation() {
      return generation;
    }

    /** True when the adopted generation is still live. False before acquire. */
    public boolean isRevoked() {
      long g;
      synchronized (this) {
        g = generation;
      }
      return g < 0 || !task.isLive(g);
    }

    /**
     * Bind this helper to the adopted generation (HELD). Refuses (false)
     * without mutation when no generation was adopted or it is no longer
     * live (native return revoked it). Never steals: binding requires the
     * live OFFERED phase the bound task published.
     */
    public synchronized boolean bind() {
      if (generation < 0 || bound) {
        return false;
      }
      bound = task.bind(generation, helper);
      return bound;
    }

    /**
     * Helper-finally RELEASED ACK for the adopted generation. Idempotent
     * once bound: the first bound call ACKs (returns the ACK outcome) and
     * latches; every later call returns false without touching the task. An
     * unbound session (nothing adopted, or bind refused) ACKs nothing,
     * returns false, and does NOT latch, so a later acquire/bind can still
     * complete the session.
     */
    public synchronized boolean release() {
      if (released) {
        return false;
      }
      if (!bound || generation < 0) {
        return false;
      }
      released = true;
      return task.ack(generation);
    }

    /**
     * Record a terminal helper failure for the integrator handback. First
     * cause wins; later causes are dropped (returns false). Null causes
     * refuse loudly (a handback always names its failure).
     */
    public boolean handbackTerminal(String cause) {
      if (cause == null) {
        throw failNull("BoundTaskHelper.Session cause");
      }
      synchronized (this) {
        if (terminalCause != null) {
          return false;
        }
        terminalCause = cause;
        return true;
      }
    }

    /** The recorded terminal cause, or null when the session did not fail. */
    public String terminalCause() {
      return terminalCause;
    }
  }

  /**
   * Captured native (result, errno) pair. The native boundary calls {@link
   * #capture} AFTER the downcall unwinds, holding no capability, RTS,
   * segment, or task lock; {@link #publishTo} applies the pair later under
   * {@link RtsLock#LOCK}. One-shot: a second capture refuses.
   */
  public static final class NativeOutcome {
    private boolean captured;
    private long result;
    private int errno;

    /** Capture the downcall outcome. Call outside every RTS lock, after unwind. */
    public synchronized void capture(long rc, int err) {
      if (captured) {
        throw failState("BoundTaskHelper.NativeOutcome: already captured");
      }
      captured = true;
      result = rc;
      errno = err;
    }

    /** True once {@link #capture} ran. */
    public synchronized boolean isCaptured() {
      return captured;
    }

    /**
     * Apply the captured pair to {@code f} under {@link RtsLock#LOCK}: {@code
     * w[0]} takes the result always; the device errno cell takes the captured
     * errno if and only if the result is -1 (success preserves the cell,
     * exactly like C and the scheduler's safe-io apply).
     *
     * @throws IllegalStateException when nothing was captured
     */
    public void publishTo(Fiber f) {
      if (f == null) {
        throw failNull("BoundTaskHelper.NativeOutcome fiber");
      }
      long rc;
      int err;
      synchronized (this) {
        if (!captured) {
          throw failState("BoundTaskHelper.NativeOutcome: nothing captured");
        }
        rc = result;
        err = errno;
      }
      synchronized (RtsLock.LOCK) {
        // W14-2 WE-2: f may be parked (unmounted); stage through the
        // handoff slot so the dispatch mount restores it to w[0].
        f.writeHandoffWord0(rc);
        if (rc == -1L) {
          f.deviceErrno = err;
        }
      }
    }
  }

  /**
   * The shared SR1 step budget: exactly {@value #SHARED_CAP} successful steps
   * across the Main loop and every helper. One instance is shared by all
   * chargers; helper steps count against the same cap as Main steps.
   */
  public static final class Budget {
    /** The frozen shared cap (Main SR1): exactly 100000 successful steps. */
    public static final int SHARED_CAP = 100000;

    private int remaining = SHARED_CAP;
    private long charged;

    /** Steps still available. */
    public synchronized int remaining() {
      return remaining;
    }

    /** Steps charged so far. */
    public synchronized long charged() {
      return charged;
    }

    /**
     * Charge {@code steps} against the cap. All-or-nothing: returns true and
     * deducts when {@code steps} are available, returns false without
     * mutation when they are not (the caller must not execute). Non-positive
     * charges refuse loudly (caller bug).
     */
    public synchronized boolean tryCharge(int steps) {
      if (steps <= 0) {
        throw failArg("BoundTaskHelper.Budget: steps must be positive");
      }
      if (steps > remaining) {
        return false;
      }
      remaining -= steps;
      charged += steps;
      return true;
    }
  }

  /** Cold null-refusal builder (See Note [B3 Helper Cold Outlining]). */
  private static NullPointerException failNull(String message) {
    return new NullPointerException(message);
  }

  /** Cold state-refusal builder (See Note [B3 Helper Cold Outlining]). */
  private static IllegalStateException failState(String message) {
    return new IllegalStateException(message);
  }

  /** Cold argument-refusal builder (See Note [B3 Helper Cold Outlining]). */
  private static IllegalArgumentException failArg(String message) {
    return new IllegalArgumentException(message);
  }
}
