// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.util.Objects;
import java.util.concurrent.ConcurrentLinkedQueue;
import java.util.concurrent.Semaphore;
import java.util.concurrent.TimeUnit;
import java.util.concurrent.locks.LockSupport;

/**
 * Disjoint safe-call helper for the scalar {@code fdReady} row.
 *
 * <p>One entry with the same scalar shape as {@link DevicePoll#ready}: {@link
 * #ready} is a drop-in that applies the transferred errno to the caller's own
 * cell, while {@link #call} returns the explicit {@link Outcome} without
 * touching the caller's cell (diagnostics/tests). The availability probe runs
 * on this class's private poll lane, never on the caller and never on a
 * {@link DeviceWorker} lane; this file shares no queue, thread, or counter
 * with any other lane.
 *
 * <h2>Explicit return and native state</h2>
 * <table>
 *   <caption>Answer by errno action</caption>
 *   <tr><th>Answer</th><th>Meaning</th><th>Caller errno</th><th>{@link Outcome#errno}</th></tr>
 *   <tr><td>1</td><td>ready</td><td>preserved</td><td>0 (placeholder, never applied)</td></tr>
 *   <tr><td>0</td><td>not ready</td><td>preserved</td><td>0 (placeholder, never applied)</td></tr>
 *   <tr><td>-1</td><td>native failure</td><td>set to the transferred value</td><td>the worker-captured errno</td></tr>
 * </table>
 * A loud {@code IllegalStateException} ({@code REFUSED: ...}) carries the exact
 * message {@link DevicePoll#ready} would throw inline; caller errno is
 * preserved across a fault. The only Haskell-visible errno write is the
 * caller's own {@code DeviceErrno.set} inside {@link #ready} on a {@code -1}
 * answer.
 *
 * <h2>Rooted owners</h2>
 * <ul>
 *   <li>The signature is scalar-only (four {@code long}s). No {@link Addr}, no
 *       {@link NativeSegment}, no {@code byte[]} crosses the hop, so no FFM
 *       scope must be retained, no closed-owner check applies, and there is no
 *       use-after-close surface (contrast the native leg of {@code
 *       DeviceWrite}).</li>
 *   <li>Each task is rooted by the caller's stack slot, then the lane queue,
 *       then the worker's {@code current} field, until the gate release. Inputs
 *       travel caller-to-worker via the lock-free queue; results travel
 *       worker-to-caller via the gate release/acquire edge.</li>
 *   <li>The fd-0 availability stream stays owned statically by {@link
 *       DevicePoll}; this helper holds no stream, channel, or fd reference and
 *       closes nothing.</li>
 *   <li>The worker thread binds no {@link Fiber}, so its host errno cell is
 *       per-task scratch: the worker reads it only immediately after its own
 *       {@code -1} answer (every {@code -1} path in {@link DevicePoll#ready}
 *       sets first), and a stale value from an earlier task is never observed.
 *       </li>
 * </ul>
 *
 * <h2>Worker result and errno transfer</h2>
 * <p>The caller enqueues one {@code PollTask} and waits flag-agnostically on
 * its zero-permit gate ({@code acquireUninterruptibly}: parked, never
 * spinning). The worker runs {@link DevicePoll#ready}, captures the answer
 * and, on {@code -1} only, the worker host errno, then releases the gate. The
 * caller rethrows a transferred fault as-is and otherwise applies the errno
 * rule from the table above. This class touches no interrupt API (no {@code
 * interrupt}, {@code interrupted}, {@code isInterrupted}, {@code stop}/{@code
 * suspend}/{@code resume}, {@code join}/{@code sleep}/{@code wait}, no
 * blocking queue, no {@code InterruptedException}): the caller's flag value at
 * return is unchanged in every case, including faults. Inside the JDK, the
 * uninterruptible wait may briefly clear a set flag and re-assert it before
 * returning, so a concurrent peer observer could see the caller's flag clear
 * mid-wait; no production or RTS path polls a peer's flag.
 *
 * <p>A dead lane fails its callers loudly: the worker's uncaught handler marks
 * the lane dead and fails the in-flight task plus everything still queued with
 * an {@code IllegalStateException} ("fdready worker died"), and later callers
 * fail at submit. Only a VM error outside the task try block can kill the
 * worker; task failures stay on the task. Callers never hang on a dead lane.
 * One lane is also one head-of-line domain: the unbounded {@code msecs < 0}
 * wait on a {@code POLLHUP}-only (e.g. {@code /dev/null}) stdin blocks later
 * polls behind it (a closed-pipe EOF is ready at once; see {@link
 * DevicePoll}). {@link #tryAwait} gives such a waiter a timed wakeup
 * without consuming its handle. Hello uses bounded probes.
 *
 * <h2>Deferred async delivery</h2>
 * <p>No Haskell-side suspension is involved: the call parks only the carrier
 * and keeps no continuation, and the worker observes, binds, and delivers no
 * {@link Fiber} state. Asynchronous delivery ({@code throwTo}, masking,
 * black-hole update) is scheduler business at the next safe point after
 * return, never on the poll lane. Consequence: the inline row's
 * EINTR-on-caller-flag leg does not fire through this helper — a set caller
 * flag yields a normal {@code 1}/{@code 0} answer with the flag still set and
 * errno preserved. The flag is opaque data here, never consumed or reported.
 *
 * <h2>Split submit/take and carrier parking</h2>
 * <p>{@link #submitPoll} enqueues without waiting and returns a {@link
 * PollHandle}; {@link #tryTake} polls without waiting (null until complete)
 * and {@link #awaitPermit} parks the caller until the permit arrives. {@link
 * #call} is {@code awaitPermit(submitPoll(...))}.
 * <p>Carrier parking is <em>not</em> Haskell suspension: {@link #awaitPermit}
 * (and hence {@link #call} and {@link #ready}) parks the calling carrier
 * thread, holds no Haskell continuation, yields no capability, and runs no
 * scheduler. A future fiber-suspension seam must suspend through the
 * scheduler and re-poll with {@link #tryTake}; it must never treat parking
 * the carrier as suspending the fiber.
 * <p>Submit closes the death window with a post-enqueue recheck: if the lane
 * died between the pre-check and the enqueue, the submitter removes its own
 * task when still queued and fails loudly; when already taken, the task was
 * released with the death error and the take observes it. No submitter hangs
 * on a dead lane.
 */
public final class FdReadySafe {
  private FdReadySafe() {}

  /**
   * The explicit native outcome of one poll: the {@code 1}/{@code 0}/{@code
   * -1} answer plus the worker-captured errno, meaningful only when the
   * answer is {@code -1} (otherwise 0 and never applied).
   */
  public record Outcome(long answer, int errno) {}

  /**
   * Opaque handle for one split poll submitted with {@link #submitPoll}.
   *
   * <p>Single-shot: after {@link #tryTake} returns non-null or {@link
   * #awaitPermit} returns or throws, the handle is consumed and must not be
   * reused. Null takes (incomplete) may be retried freely. Handles are owned
   * by their submitter until taken; sharing a handle across threads needs
   * external coordination.
   */
  public static final class PollHandle {
    private final PollTask task;

    /** Package-visible for deterministic tests; production uses {@link FdReadySafe#submitPoll}. */
    PollHandle(PollTask task) {
      this.task = task;
    }
  }

  /**
   * W185-06: true only for a stdio fd (the only numbers this row answers)
   * with a recorded close. Two unboxed comparisons, then one shared table
   * probe (cached box for 0/1/2, no transient allocation); non-stdio fds
   * never consult the table and keep their loud worker fault.
   */
  private static boolean isKnownClosedStd(long fd) {
    if (fd != 0L && fd != 1L && fd != 2L) {
      return false;
    }
    return PosixFdTable.isKnownClosed((int) fd);
  }

  /**
   * Enqueue one scalar poll without waiting.
   *
   * <p>Non-blocking: never parks. The returned handle completes when the lane
   * worker releases its permit; poll it with {@link #tryTake} or wait with
   * {@link #awaitPermit}. A negative fd (w287-p01) or a recorded-closed
   * stdio fd (w309) instead completes inline with {@code -1}/{@code EBADF},
   * permit already released. A post-enqueue
   * recheck closes the submit-vs-death
   * window: a death landing between the pre-check and the enqueue removes the
   * task when still queued (throwing below) or leaves an already-released
   * task whose take observes the death error. No submitter hangs.
   *
   * @param fd file descriptor; only 0, 1 and 2 are this row
   * @param write nonzero to poll for writing, zero to poll for reading
   * @param msecs wait budget; 0 polls once, negative waits until ready
   * @param isSock ignored (the POSIX C branch ignores it too)
   * @return the handle for {@link #tryTake}/{@link #awaitPermit}
   * @throws IllegalStateException("fdready worker died") when the lane is
   *     dead at submit or a raced death removed the task
   */
  public static PollHandle submitPoll(long fd, long write, long msecs, long isSock) {
    PollTask t = new PollTask(fd, write, msecs, isSock);
    if (fd < 0L) {
      // w287-p01: a negative scalar fd fails closed immediately (mirrors
      // DevicePoll and the recorded-closed stdio shape in call()/ready()):
      // the task completes inline with -1/EBADF and never hops the lane,
      // so tryTake/awaitPermit/tryAwait all observe the same outcome.
      t.answer = -1L;
      t.errno = DeviceErrno.EBADF;
      t.gate.release();
      return new PollHandle(t);
    }
    if (isKnownClosedStd(fd)) {
      // w309: a recorded-closed stdio fd fails closed here too, not only in
      // call()/ready(). The split entry previously hopped the lane, where
      // DevicePoll's POLLNVAL-only probe is never ready: a zero-budget poll
      // answered a false 0 and an unbounded (msecs < 0) poll parked the
      // lane forever behind the closed stdin. Completing inline with
      // -1/EBADF matches the C POLLNVAL shape and every other entry.
      t.answer = -1L;
      t.errno = DeviceErrno.EBADF;
      t.gate.release();
      return new PollHandle(t);
    }
    POLL_LANE.submitTask(t);
    return new PollHandle(t);
  }

  /**
   * Poll one handle without waiting.
   *
   * <p>Non-blocking: never parks. Returns the explicit outcome when the
   * permit has arrived (throwing transferred faults loudly), else null; the
   * caller retains the handle and may retry or {@link #awaitPermit}. Null
   * takes preserve caller errno and the interrupt flag.
   *
   * @param h the handle from {@link #submitPoll}
   * @return the outcome when complete, else null
   * @throws IllegalStateException with the inline row's {@code REFUSED}
   *     message or {@code fdready worker died} when the task failed
   */
  public static Outcome tryTake(PollHandle h) {
    Objects.requireNonNull(h, "poll handle");
    PollTask t = h.task;
    if (!t.gate.tryAcquire()) {
      return null;
    }
    return outcomeOf(t);
  }

  /**
   * Wait parked for one handle's permit, then take its outcome.
   *
   * <p>Carrier parking is <em>not</em> Haskell suspension: this parks the
   * calling carrier thread (uninterruptibly, never spinning), holds no
   * Haskell continuation, yields no capability, and runs no scheduler. A
   * future fiber-suspension seam must suspend through the scheduler and
   * re-poll with {@link #tryTake}; it must never treat parking the carrier
   * as suspending the fiber.
   *
   * @param h the handle from {@link #submitPoll}
   * @return the answer and, on {@code -1} only, the transferred errno
   * @throws IllegalStateException with the inline row's {@code REFUSED}
   *     message or {@code fdready worker died} when the task failed
   */
  public static Outcome awaitPermit(PollHandle h) {
    Objects.requireNonNull(h, "poll handle");
    PollTask t = h.task;
    t.gate.acquireUninterruptibly();
    return outcomeOf(t);
  }

  /**
   * Timed wait for one handle's permit ({@code fdReady} timeout wakeup):
   * parks flag-agnostically up to {@code timeoutMillis}, then returns
   * {@code null} with the handle unconsumed so the caller may re-poll —
   * the split seam a scheduler uses to wake on its own clock instead of
   * parking forever behind the lane. An interrupt during the wait
   * restores the caller's flag and likewise returns {@code null} (handle
   * retained); an arrived permit throws transferred faults exactly like
   * {@link #awaitPermit}. Zero is a single non-blocking probe.
   *
   * @param h the handle from {@link #submitPoll}
   * @param timeoutMillis non-negative budget in milliseconds
   * @return the outcome when complete within the budget, else null
   * @throws IllegalArgumentException when {@code timeoutMillis < 0}
   *     (use {@link #awaitPermit} for an unbounded wait)
   */
  public static Outcome tryAwait(PollHandle h, long timeoutMillis) {
    Objects.requireNonNull(h, "poll handle");
    if (timeoutMillis < 0L) {
      throw new IllegalArgumentException("poll timeout must be non-negative: " + timeoutMillis);
    }
    PollTask t = h.task;
    boolean arrived;
    try {
      arrived = t.gate.tryAcquire(timeoutMillis, TimeUnit.MILLISECONDS);
    } catch (InterruptedException e) {
      Thread.currentThread().interrupt();
      return null;
    }
    return arrived ? outcomeOf(t) : null;
  }

  /** Checked outcome: rethrow a task failure, else the answer plus errno on {@code -1} only. */
  private static Outcome outcomeOf(PollTask t) {
    checked(t);
    return new Outcome(t.answer, t.answer == -1L ? t.errno : 0);
  }

  /**
   * One scalar poll through the private poll lane, without touching the
   * caller's errno cell.
   *
   * <p>Implemented on the split API ({@link #submitPoll} plus {@link
   * #awaitPermit}); it parks the carrier, which is not Haskell suspension.
   *
   * @param fd file descriptor; only 0, 1 and 2 are this row
   * @param write nonzero to poll for writing, zero to poll for reading
   * @param msecs wait budget; 0 polls once, negative waits until ready
   * @param isSock ignored (the POSIX C branch ignores it too)
   * @return the answer and, on {@code -1} only, the transferred errno
   * @throws IllegalStateException with the inline row's {@code REFUSED}
   *     message when the cell is not this row
   */
  public static Outcome call(long fd, long write, long msecs, long isSock) {
    // w287-p01: a negative scalar fd fails closed with EBADF without
    // touching the caller's errno cell (explicit-Outcome contract) and
    // without a lane hop, exactly like the recorded-closed shape below.
    if (fd < 0L) {
      return new Outcome(-1L, DeviceErrno.EBADF);
    }
    // W185-06: a recorded close of a stdio fd fails closed here, like C's
    // POLLNVAL on a closed descriptor, without touching the caller's
    // errno cell (explicit-Outcome contract) and without a lane hop.
    // Unknown and non-stdio fds still fault loudly in the worker, and
    // unrecorded reuse stays a kernel question (see PosixFdTable).
    if (isKnownClosedStd(fd)) {
      return new Outcome(-1L, DeviceErrno.EBADF);
    }
    return awaitPermit(submitPoll(fd, write, msecs, isSock));
  }

  /**
   * One scalar poll through the private poll lane, applying the transferred
   * errno to the calling Haskell thread's cell on a {@code -1} answer and
   * preserving it otherwise. Drop-in for {@link DevicePoll#ready} except for
   * the documented EINTR-on-caller-flag boundary (see the class note).
   *
   * @param fd file descriptor; only 0, 1 and 2 are this row
   * @param write nonzero to poll for writing, zero to poll for reading
   * @param msecs wait budget; 0 polls once, negative waits until ready
   * @param isSock ignored (the POSIX C branch ignores it too)
   * @return 1 ready, 0 not ready, or -1 with the transferred errno recorded
   * @throws IllegalStateException with the inline row's {@code REFUSED}
   *     message when the cell is not this row
   */
  public static long ready(long fd, long write, long msecs, long isSock) {
    // B3 Device-IO: skip the Outcome/PollHandle records (two small allocs
    // per safe poll). Same enqueue (with the death recheck), same parked
    // wait, same fault rethrow, same -1-only errno rule as
    // call()/outcomeOf() above.
    // B3 Posix-IO (See Note [B3 Posix IO Inline Budget] in {@link PosixFdOps}).
    // w287-p01: a negative scalar fd fails closed with EBADF before the
    // lane submit, mirroring DevicePoll and call() above.
    if (fd < 0L) {
      DeviceErrno.set(DeviceErrno.EBADF);
      return -1L;
    }
    // W185-06: recorded-closed stdio fails closed with EBADF before the
    // lane submit (C-identical POLLNVAL shape for this stdio-only row).
    if (isKnownClosedStd(fd)) {
      DeviceErrno.set(DeviceErrno.EBADF);
      return -1L;
    }
    PollTask t = new PollTask(fd, write, msecs, isSock);
    POLL_LANE.submitTask(t);
    t.gate.acquireUninterruptibly();
    checked(t);
    if (t.answer == -1L) {
      DeviceErrno.set(t.errno);
    }
    return t.answer;
  }

  /** The private poll lane: one FIFO plus one daemon worker. */
  private static final WorkerLane POLL_LANE = new WorkerLane("device-fdready-poll");

  /** A lane's FIFO queue and its owning daemon worker. Package-visible for deterministic tests. */
  static final class WorkerLane {
    /** Lock-free FIFO of pending tasks for this lane. */
    final ConcurrentLinkedQueue<PollTask> queue = new ConcurrentLinkedQueue<>();

    /** The lane's daemon worker, never interrupted, owning its poll calls. */
    final Thread worker;

    /** The dequeued task whose outcome is not yet released, if any. */
    volatile PollTask current;

    /** Non-null once the lane is dead; read by every submitter. */
    volatile Throwable death;

    WorkerLane(String name) {
      this(name, true);
    }

    /**
     * Test seam: with {@code startWorker} false the worker is an alive
     * daemon that parks forever and never dequeues, so an injected death
     * plus enqueue plus recheck is deterministic with no sleeps. Production
     * always passes true.
     */
    WorkerLane(String name, boolean startWorker) {
      if (!startWorker) {
        Thread w = new Thread(() -> {
          while (true) {
            LockSupport.park();
          }
        }, name);
        w.setDaemon(true);
        w.setUncaughtExceptionHandler((t, e) -> workerDied(e));
        w.start();
        worker = w;
        return;
      }
      Thread w = new Thread(this::loop, name);
      w.setDaemon(true);
      w.setUncaughtExceptionHandler((t, e) -> workerDied(e));
      w.start();
      worker = w;
    }

    /**
     * Mark the lane dead and fail every outstanding caller loudly. Runs as
     * the worker's uncaught handler when the thread dies outside its task
     * try block; fails the in-flight task plus everything still queued, each
     * with the named error and a released permit, so no waiter hangs. Later
     * callers fail at submit on {@link #death}.
     */
    void workerDied(Throwable cause) {
      death = cause;
      PollTask c = current;
      if (c != null) {
        failTask(c, cause);
      }
      PollTask q;
      while ((q = queue.poll()) != null) {
        failTask(q, cause);
      }
    }

    /** Fail one task with the named death error and release its caller. */
    void failTask(PollTask t, Throwable cause) {
      t.error = new IllegalStateException("fdready worker died", cause);
      t.gate.release();
    }

    /**
     * Post-enqueue recheck closing the submit-vs-death window. When the lane
     * died between the pre-check and the enqueue, remove the task when still
     * queued and fail loudly; when already taken, the task was released with
     * the death error and the take (or await) observes it. No path hangs.
     *
     * @throws IllegalStateException("fdready worker died") when the task was
     *     still queued and removed
     */
    void recheckAfterEnqueue(PollTask t) {
      if (death != null || !worker.isAlive()) {
        if (queue.remove(t)) {
          throw new IllegalStateException("fdready worker died");
        }
      }
    }

    /** Enqueue a task without waiting. */
    void submitTask(PollTask t) {
      submitTask(t, null);
    }

    /**
     * Enqueue a task without waiting. The hook, when non-null, runs on the
     * submitter between the pre-check and the enqueue; tests use it to inject
     * a death and force the window deterministically with no sleeps.
     */
    void submitTask(PollTask t, Runnable betweenCheckAndEnqueue) {
      if (death != null || !worker.isAlive()) {
        throw new IllegalStateException("fdready worker died");
      }
      if (Thread.currentThread() == worker) {
        // Defensive: the worker never submits, but running inline avoids a
        // self-deadlock if it ever does; the released permit marks the split
        // handle done and the flag is still pristine here.
        try {
          t.runOnWorker();
        } catch (Throwable th) {
          t.error = th;
        } finally {
          t.gate.release();
        }
        return;
      }
      if (betweenCheckAndEnqueue != null) {
        betweenCheckAndEnqueue.run();
      }
      queue.add(t);
      LockSupport.unpark(worker);
      recheckAfterEnqueue(t);
    }

    /** Enqueue a task and wait parked (never spinning) for its permit. */
    void submitAndAwait(PollTask t) {
      submitAndAwait(t, null);
    }

    /**
     * Enqueue a task and wait parked (never spinning) for its permit. The
     * hook, when non-null, runs between the pre-check and the enqueue (see
     * {@link #submitTask(PollTask, Runnable)}). The post-enqueue recheck
     * removes a still-queued task on a raced death; otherwise the await below
     * takes the released task.
     */
    void submitAndAwait(PollTask t, Runnable betweenCheckAndEnqueue) {
      submitTask(t, betweenCheckAndEnqueue);
      t.gate.acquireUninterruptibly();
    }

    /**
     * The worker loop: poll, run one task, release the caller's permit. The
     * idle wait is an untimed park: submit always unparks after enqueueing,
     * the park permit makes an early unpark safe, and the loop re-polls
     * after every park, so no wakeup is lost.
     */
    void loop() {
      while (true) {
        PollTask t = queue.poll();
        if (t == null) {
          LockSupport.park();
          continue;
        }
        current = t;
        try {
          t.runOnWorker();
        } catch (Throwable th) {
          t.error = th;
        } finally {
          // Release before clearing: a death racing here re-fails an
          // already-released task (a benign extra permit), while the
          // reverse order could miss a caller and hang it.
          t.gate.release();
          current = null;
        }
      }
    }
  }

  /** One scalar poll task: inputs from the caller, answer plus errno back. Package-visible for tests. */
  static final class PollTask {
    /** Zero permits; the worker releases one after {@link #runOnWorker}. */
    final Semaphore gate = new Semaphore(0);
    /** A worker-side failure, including the inline row's REFUSED faults. */
    Throwable error;

    final long fd;
    final long write;
    final long msecs;
    final long isSock;

    /** The {@code 1}/{@code 0}/{@code -1} answer, set by the worker. */
    long answer;
    /** The worker host errno, captured only when the answer is {@code -1}. */
    int errno;

    PollTask(long fd, long write, long msecs, long isSock) {
      this.fd = fd;
      this.write = write;
      this.msecs = msecs;
      this.isSock = isSock;
    }

    /** Runs on the worker thread; failures are captured, not thrown. */
    void runOnWorker() {
      long a = DevicePoll.ready(fd, write, msecs, isSock);
      answer = a;
      if (a == -1L) {
        // The worker binds no fiber, so this is the worker host scratch
        // cell holding exactly this task's native errno (every -1 path in
        // the inline row sets first). The caller applies it to its own
        // Haskell-thread cell after the gate.
        errno = DeviceErrno.get();
      }
    }
  }

  /** Rethrow a worker-side failure loudly on the caller. */
  private static void checked(PollTask t) {
    Throwable th = t.error;
    if (th == null) {
      return;
    }
    if (th instanceof RuntimeException re) {
      throw re;
    }
    if (th instanceof Error err) {
      throw err;
    }
    throw new IllegalStateException("fdready worker failed", th);
  }
}
