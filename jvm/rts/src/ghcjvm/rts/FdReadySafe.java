// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.util.concurrent.ConcurrentLinkedQueue;
import java.util.concurrent.Semaphore;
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
 * wait on an EOF stdin blocks later polls behind it (the same unbounded
 * boundary {@link DevicePoll} documents, now lane-scoped). Hello uses bounded
 * probes.
 *
 * <h2>Deferred async delivery</h2>
 * <p>No Haskell-side suspension is involved: the call performs no park and
 * keeps no continuation, and the worker observes, binds, and delivers no
 * {@link Fiber} state. Asynchronous delivery ({@code throwTo}, masking,
 * black-hole update) is scheduler business at the next safe point after
 * return, never on the poll lane. Consequence: the inline row's
 * EINTR-on-caller-flag leg does not fire through this helper — a set caller
 * flag yields a normal {@code 1}/{@code 0} answer with the flag still set and
 * errno preserved. The flag is opaque data here, never consumed or reported.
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
   * One scalar poll through the private poll lane, without touching the
   * caller's errno cell.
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
    PollTask t = new PollTask(fd, write, msecs, isSock);
    POLL_LANE.submitAndAwait(t);
    checked(t);
    return new Outcome(t.answer, t.answer == -1L ? t.errno : 0);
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
    Outcome o = call(fd, write, msecs, isSock);
    if (o.answer() == -1L) {
      DeviceErrno.set(o.errno());
    }
    return o.answer();
  }

  /** The private poll lane: one FIFO plus one daemon worker. */
  private static final WorkerLane POLL_LANE = new WorkerLane("device-fdready-poll");

  /** A lane's FIFO queue and its owning daemon worker. */
  private static final class WorkerLane {
    /** Lock-free FIFO of pending tasks for this lane. */
    final ConcurrentLinkedQueue<PollTask> queue = new ConcurrentLinkedQueue<>();

    /** The lane's daemon worker, never interrupted, owning its poll calls. */
    final Thread worker;

    /** The dequeued task whose outcome is not yet released, if any. */
    volatile PollTask current;

    /** Non-null once the lane is dead; read by every submitter. */
    volatile Throwable death;

    WorkerLane(String name) {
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

    /** Enqueue a task and wait parked (never spinning) for its permit. */
    void submitAndAwait(PollTask t) {
      if (death != null || !worker.isAlive()) {
        throw new IllegalStateException("fdready worker died");
      }
      if (Thread.currentThread() == worker) {
        // Defensive: the worker never submits, but running inline avoids a
        // self-deadlock if it ever does; the flag is still pristine here.
        try {
          t.runOnWorker();
        } catch (Throwable th) {
          t.error = th;
        }
        return;
      }
      queue.add(t);
      LockSupport.unpark(worker);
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

  /** One scalar poll task: inputs from the caller, answer plus errno back. */
  private static final class PollTask {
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
