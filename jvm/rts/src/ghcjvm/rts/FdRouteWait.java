// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.util.Map;
import java.util.Objects;
import java.util.Set;

/**
 * Disjoint root-drive and fd-routing guards (ROOTDRIVE-FDROUTING lane).
 *
 * <p>New file only: references {@link Main}'s frozen root loop shape and
 * {@link Scheduler}'s step contract without editing either. Two guards:
 *
 * <ol>
 *   <li>Bounded root driving that distinguishes <em>pending completion</em>
 *       (run queue empty but completions outstanding: keep pumping, never
 *       shut down) from <em>terminal quiescence</em> (run queue empty and
 *       nothing pending: safe to snapshot and shut down).</li>
 *   <li>Write-fd routing with closed guards that admits explicitly configured
 *       dup descriptors by descriptor number. Internal table description IDs
 *       are never valid inputs: unadmitted values fail closed to EBADF.</li>
 * </ol>
 *
 * <p><b>Root drive.</b> {@link #driveRoot} mirrors {@code Main} lines 287-289:
 * {@code while (steps < cap && (more = step())) steps++;}. One
 * {@link Stepper#step} call is one {@link Scheduler#stepCapability} call: true
 * when a fiber was dispatched or a pending STM retry reblocked, false when
 * the run queue was empty ({@code Scheduler} lines 877-879) or the scheduler
 * is stopped. The helper itself never parks, sleeps, polls ingress, drains,
 * snapshots, or shuts down; the caller supplies those effects around it.
 *
 * <ul>
 *   <li>{@link RootOutcome#QUIESCENT}: the last step returned false and the
 *       {@link PendingProbe} reports nothing pending. Terminal: the Main
 *       sequence (snapshot before cleanup, drain, shutdown, unbind) applies.</li>
 *   <li>{@link RootOutcome#PENDING}: the last step returned false but the
 *       probe reports outstanding completions (undrained inbox, armed timers,
 *       NIO registrations, BLOCKED fibers with live tokens). Not terminal:
 *       the caller must pump ingress or wait for completions and drive again.
 *       Shutting down here would settle live fibers DONE (see
 *       {@link Scheduler#shutdown}).</li>
 *   <li>{@link RootOutcome#GUARD_BREACH}: the cap was reached with
 *       {@code more == true} and the {@link RunnableProbe} still non-empty.
 *       Breach without executing step {@code cap + 1}, mirroring the SR1
 *       condition ({@code Main} line 290: cap reached, more, run queue
 *       non-empty). A drained run queue at the cap boundary is not a breach:
 *       the outcome falls through to the pending/quiescent classification.</li>
 *   <li>{@link RootOutcome#FAULT}: the stepper threw. The cause is preserved
 *       and wins, as {@code Main}'s loop cause wins; probes are not queried
 *       after a fault.</li>
 * </ul>
 *
 * <p><b>Fd routing.</b> {@link #route} answers by descriptor number, the value
 * C {@code write(2)} takes:
 *
 * <ul>
 *   <li>1 routes to {@link FdLane#OUT}, 2 to {@link FdLane#ERR} (the
 *       {@link DeviceWrite} v3 rows: per-fd caller monitor plus the lane
 *       worker thread; see {@link DeviceWorker}).</li>
 *   <li>An admitted dup (an entry in {@code dupToStd} mapping the presented
 *       descriptor to exactly 1 or 2) routes to its target's lane and reuses
 *       that lane's channel, lock, and worker. No new lanes, threads, locks,
 *       or channels are created per dup.</li>
 *   <li>Anything else -- fd 0 (a v3 boundary: {@link DeviceWrite} answers
 *       EBADF even where a native write to a writable fd 0 may succeed),
 *       unadmitted descriptors, negatives, and foreign description IDs --
 *       is rejected for EBADF, matching {@link DeviceWrite} lines 82-84.</li>
 * </ul>
 *
 * <p>Closed guards are per descriptor: {@code closed} holds descriptor numbers
 * whose own close was observed. Closing 1 does not close an admitted dup 3
 * onto 1 (dup descriptors share the open file description independently, as
 * in C). A std channel closed through its own channel (the
 * {@link DeviceTty} DV3F3-4 shape) is a separate layer observed at write time:
 * the host failure maps to EBADF via {@link DeviceWrite#errnoFor}. This helper
 * never closes a channel: closing the shared OUT/ERR channel would close the
 * descriptor process-wide.
 *
 * <p>Misconfiguration is loud, unadmitted input is EBADF: a dup entry whose
 * target is not 1 or 2 throws {@link IllegalArgumentException} when presented
 * (fail loud on a corrupt admission table, never silently reroute), while an
 * unlisted descriptor simply fails closed. {@link #validateDupMap} pins the
 * admission table once at config time (std fds and negatives are never dup
 * keys); {@link #route} itself stays O(1) for the write path.
 *
 * <p><b>FFI boundary notes (review).</b> The fd check runs before any payload
 * handling, as in {@link DeviceWrite}: a bad fd reports EBADF without touching
 * the {@link Addr}. Success preserves the device errno (including short
 * counts); only a host-accepted-nothing call reports -1/EAGAIN for the Haskell
 * retry layer. Host failures map via {@link DeviceWrite#errnoFor}: only
 * "Broken pipe" is EPIPE (GHC's silent-exit rule needs exactly this), closed
 * streams are EBADF, and anything unrecognized is EIO, never EPIPE. The errno
 * cell is per fiber ({@link DeviceErrno}): {@link #routeOrSetErrno} sets EBADF
 * on reject and preserves on admit, touching no interrupt API, no charset, no
 * {@code System.out}/{@code System.err}, and no channel. Payload rules stay
 * with {@link DeviceWrite}: STATIC exact-count copy (contrast {@link FdWrite}
 * v2, fd 1 only with its NUL-terminator rule), NATIVE via a live
 * {@link NativeSegment} owner with loud faults for a closed/missing owner or
 * an overrun count. Polling stays with {@link DevicePoll} (other fds are a
 * loud fault there, not EBADF): do not route poll fds through this helper.
 *
 * <p>Thread safety: this class is stateless. The {@code dupToStd} and
 * {@code closed} collections are caller-owned; publish the admission table
 * before first use (unmodifiable, or guarded) and use a concurrent set for
 * closes observed at runtime. No defensive copies are taken on the route path.
 */
public final class FdRouteWait {
  private FdRouteWait() {}

  /** Frozen root-step cap, mirroring {@code Main}'s 100000-step guard (SR1). */
  public static final int ROOT_STEP_CAP = 100000;

  /** Standard output descriptor. */
  public static final long STDOUT_FD = 1L;

  /** Standard error descriptor. */
  public static final long STDERR_FD = 2L;

  // ---- root drive ----

  /**
   * One bounded root step: exactly one {@link Scheduler#stepCapability}
   * call's boolean contract (true dispatched/reblocked, false run queue
   * empty or stopped). Throws whatever the step throws.
   */
  @FunctionalInterface
  public interface Stepper {
    boolean step() throws Throwable;
  }

  /**
   * Pure pending-completion query: true when outstanding completions could
   * re-enqueue work (undrained inbox, armed timers, NIO registrations,
   * BLOCKED fibers with live tokens). No stepping, no parking, no waiting.
   */
  @FunctionalInterface
  public interface PendingProbe {
    boolean hasPending();
  }

  /**
   * Pure run-queue query for the SR1 cap boundary only (e.g. {@code
   * !caps.get(0).runq.isEmpty()} under {@link RtsLock#LOCK}). Never queried
   * off the boundary or after a fault.
   */
  @FunctionalInterface
  public interface RunnableProbe {
    boolean runnableNonEmpty();
  }

  /** Terminal classification of one bounded {@link #driveRoot} pass. */
  public enum RootOutcome {
    /** Run queue empty and nothing pending: snapshot/shutdown applies. */
    QUIESCENT,
    /** Run queue empty but completions outstanding: pump/wait, drive again. */
    PENDING,
    /** Cap reached with more work and a non-empty run queue (SR1 breach). */
    GUARD_BREACH,
    /** The stepper threw; {@link RootWait#cause} wins. */
    FAULT
  }

  /**
   * One bounded drive pass.
   *
   * @param steps number of successful steps executed (at most {@code stepCap})
   * @param more last stepper value; true on {@link RootOutcome#GUARD_BREACH}
   *     and (conservatively non-terminal) on {@link RootOutcome#FAULT}
   * @param pending pending-probe value read for this outcome; false on
   *     {@link RootOutcome#FAULT} (probes are not queried after a fault)
   * @param outcome the classification
   * @param cause the stepper failure, or null unless {@code outcome} is
   *     {@link RootOutcome#FAULT}
   */
  public record RootWait(int steps, boolean more, boolean pending, RootOutcome outcome, Throwable cause) {}

  /**
   * Drive one bounded root pass with the frozen cap ({@link #ROOT_STEP_CAP}).
   *
   * @see #driveRoot(Stepper, PendingProbe, RunnableProbe, int)
   */
  public static RootWait driveRoot(Stepper stepper, PendingProbe pending, RunnableProbe runnable) {
    return driveRoot(stepper, pending, runnable, ROOT_STEP_CAP);
  }

  /**
   * Drive at most {@code stepCap} steps, then classify.
   *
   * <p>Loop shape mirrors {@code Main} lines 287-289 exactly: count only
   * successful steps, stop at the cap or the first false, breach only with
   * {@code more} still true and the run queue still non-empty (SR1).
   *
   * @param stepper one scheduler step per call
   * @param pending pending-completion probe, read once per pass (never after
   *     a fault)
   * @param runnable run-queue probe, read only when the cap is reached with
   *     {@code more == true}
   * @param stepCap bound on successful steps; must be positive (unbounded
   *     waiting is refused, as is a zero cap that would report quiescence
   *     without stepping)
   * @return the pass outcome
   * @throws NullPointerException when any probe is null
   * @throws IllegalArgumentException when {@code stepCap} is not positive
   */
  public static RootWait driveRoot(
      Stepper stepper, PendingProbe pending, RunnableProbe runnable, int stepCap) {
    Objects.requireNonNull(stepper, "stepper");
    Objects.requireNonNull(pending, "pending");
    Objects.requireNonNull(runnable, "runnable");
    if (stepCap <= 0) {
      throw new IllegalArgumentException("stepCap must be positive");
    }
    int steps = 0;
    boolean more = false;
    try {
      while (steps < stepCap && (more = stepper.step())) {
        steps++;
      }
    } catch (Throwable t) {
      return new RootWait(steps, true, false, RootOutcome.FAULT, t);
    }
    if (steps >= stepCap && more) {
      if (runnable.runnableNonEmpty()) {
        return new RootWait(steps, true, pending.hasPending(), RootOutcome.GUARD_BREACH, null);
      }
      // Cap reached with a drained run queue: not an SR1 breach. Classify
      // by pending state like any other drained pass.
    }
    if (!more) {
      boolean p = pending.hasPending();
      return new RootWait(steps, false, p, p ? RootOutcome.PENDING : RootOutcome.QUIESCENT, null);
    }
    boolean p = pending.hasPending();
    return new RootWait(steps, true, p, p ? RootOutcome.PENDING : RootOutcome.QUIESCENT, null);
  }

  // ---- fd routing ----

  /** Write lane for an admitted descriptor: std target 1 or 2. */
  public enum FdLane {
    /** Descriptor 1 and its admitted dups (OUT channel, OUT lock, OUT lane). */
    OUT,
    /** Descriptor 2 and its admitted dups (ERR channel, ERR lock, ERR lane). */
    ERR
  }

  /**
   * One routing answer.
   *
   * @param admitted true when the descriptor may write; false means reject
   *     with EBADF (errno set by {@link #routeOrSetErrno}, preserved here)
   * @param lane the write lane, or null when rejected
   */
  public record FdRoute(boolean admitted, FdLane lane) {
    /** Reject with EBADF. */
    public static FdRoute reject() {
      return new FdRoute(false, null);
    }
  }

  /**
   * Whether {@code fd} is a std write descriptor (1 or 2). Admitted dups are
   * not std descriptors; test them with {@link #route}.
   */
  public static boolean isStdWriteFd(long fd) {
    return fd == STDOUT_FD || fd == STDERR_FD;
  }

  /**
   * B3 I/O hot-path cold outlining: cold misconfiguration refusal for
   * {@link #route} (a dup entry whose target is not 1 or 2). Same
   * message as the inline throw it replaces.
   */
  private static IllegalArgumentException refuseBadDupTarget(long t) {
    return new IllegalArgumentException("dup target is not 1 or 2: " + t);
  }

  /**
   * Map a write lane to its {@link DeviceWorker} lane. The tty probe lane is
   * never a write target and is never returned.
   *
   * @throws IllegalArgumentException when {@code lane} is null
   */
  public static DeviceWorker.Lane workerLane(FdLane lane) {
    if (lane == null) {
      throw new IllegalArgumentException("lane");
    }
    return lane == FdLane.OUT ? DeviceWorker.Lane.OUT : DeviceWorker.Lane.ERR;
  }

  /**
   * Validate an admission table once at config time.
   *
   * @param dupToStd admitted dup descriptor to std target (1 or 2), or null
   *     for no dups
   * @throws IllegalArgumentException on a null key/value, a std fd (0, 1, 2)
   *     or negative key, or a target that is not 1 or 2
   */
  public static void validateDupMap(Map<Long, Long> dupToStd) {
    if (dupToStd == null || dupToStd.isEmpty()) {
      return;
    }
    for (Map.Entry<Long, Long> e : dupToStd.entrySet()) {
      Long key = e.getKey();
      Long target = e.getValue();
      if (key == null || target == null) {
        throw new IllegalArgumentException("dup table has null key or target");
      }
      long fd = key.longValue();
      if (fd == 0L || fd == STDOUT_FD || fd == STDERR_FD) {
        throw new IllegalArgumentException("dup table key is a std fd: " + fd);
      }
      if (fd < 0L) {
        throw new IllegalArgumentException("dup table key is negative: " + fd);
      }
      long t = target.longValue();
      if (t != STDOUT_FD && t != STDERR_FD) {
        throw new IllegalArgumentException("dup table target is not 1 or 2: " + t);
      }
    }
  }

  /**
   * Route a write descriptor by number (pure: sets no errno).
   *
   * <p>Std descriptors route first (a dup entry keyed by 0, 1, or 2 is never
   * consulted; reject such tables with {@link #validateDupMap} at admission
   * time). A presented dup with a target other than 1 or 2 is a loud
   * misconfiguration fault, not EBADF. Closed membership is per descriptor:
   * closing a std target does not close its admitted dups.
   *
   * @param fd presented descriptor number (never a description ID)
   * @param dupToStd admitted dup descriptor to std target (1 or 2), or null
   * @param closed descriptors whose own close was observed, or null
   * @return the routing answer; rejected means EBADF
   * @throws IllegalArgumentException when the presented dup's target is not
   *     1 or 2
   */
  public static FdRoute route(long fd, Map<Long, Long> dupToStd, Set<Long> closed) {
    // B3 Posix-IO (See Note [B3 Posix IO Inline Budget] in {@link
    // PosixFdOps}): std descriptors return before any boxing; the dup leg
    // shares one box for the table get and the closed-set probe.
    // w307: fd 0 and negative descriptors are never write targets, even
    // when a corrupt admission table keys them to a std target (the
    // dup leg below must never consult them); reject before any lookup.
    if (fd <= 0L) {
      return FdRoute.reject();
    }
    if (fd == STDOUT_FD) {
      return closed != null && closed.contains(Long.valueOf(fd))
          ? FdRoute.reject()
          : new FdRoute(true, FdLane.OUT);
    }
    if (fd == STDERR_FD) {
      return closed != null && closed.contains(Long.valueOf(fd))
          ? FdRoute.reject()
          : new FdRoute(true, FdLane.ERR);
    }
    if (dupToStd != null && !dupToStd.isEmpty()) {
      // B3 event-IO hot-path: one boxing shared by the table get and the
      // closed-set probe below (was two per dup-path call).
      Long key = Long.valueOf(fd);
      Long target = dupToStd.get(key);
      if (target != null) {
        long t = target.longValue();
        if (t != STDOUT_FD && t != STDERR_FD) {
          // B3 I/O hot-path cold outlining: cold misconfiguration
          // refusal, zero concatenation here.
          throw refuseBadDupTarget(t);
        }
        if (closed != null && closed.contains(key)) {
          return FdRoute.reject();
        }
        return new FdRoute(true, t == STDOUT_FD ? FdLane.OUT : FdLane.ERR);
      }
    }
    return FdRoute.reject();
  }

  /**
   * Route a write descriptor, recording EBADF on reject and preserving errno
   * on admit (the {@link DeviceWrite} errno contract). Byte-free: performs no
   * write, touches no channel, no interrupt API, and never closes anything.
   *
   * @see #route(long, Map, Set)
   */
  public static FdRoute routeOrSetErrno(long fd, Map<Long, Long> dupToStd, Set<Long> closed) {
    FdRoute r = route(fd, dupToStd, closed);
    if (!r.admitted()) {
      DeviceErrno.set(DeviceErrno.EBADF);
    }
    return r;
  }
}
