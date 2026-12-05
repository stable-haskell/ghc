// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.io.IOException;
import java.nio.ByteBuffer;
import java.nio.channels.FileChannel;
import java.util.concurrent.ConcurrentLinkedQueue;
import java.util.concurrent.Semaphore;
import java.util.concurrent.atomic.AtomicBoolean;
import java.util.concurrent.locks.LockSupport;

/**
 * ADR 0015 allowlist version 3: the device I/O workers (DV5-1, DV5-4, DV6-1).
 *
 * <p>One long-lived daemon thread per lane owns the interrupt-sensitive channel
 * syscalls (one {@code FileChannel.write} per {@link DeviceWrite} call, one
 * {@code position()} probe per {@link DeviceTty} query). The lanes are fd-1
 * writes, fd-2 writes, and the tty probe: a write to a blocked stdout no
 * longer head-of-line-blocks stderr writes or isatty queries behind the same
 * queue (DV6-1). Three daemon threads is still O(1), and fd-1/fd-2 writes
 * keep their per-fd caller monitors, so same-fd whole-call serialization is
 * unchanged.
 *
 * <p>Each worker thread is never interrupted: no reference escapes except this
 * class's own handles, no code interrupts them, and they never call an
 * interrupt-sensitive wait, so their flags stay clear and their channel calls
 * can neither throw {@code ClosedByInterruptException} nor close the fd.
 * Callers keep their own flag untouched (never cleared, never reported) and
 * wait flag-agnostically.
 *
 * <p>Callers submit through their lane's lock-free queue and wait on a
 * per-task zero-permit semaphore: a bounded 2048-iteration spin precedes
 * the uninterruptible park, so back-to-back submissions skip the kernel
 * round trip while a blocked write still parks with zero CPU burn (DV6-2;
 * the old yield loop burned ~1.8 s of CPU over a 3 s blocked write). The
 * lane worker releases the
 * permit after its task, which also carries the result fields across
 * (release/acquire is the happens-before edge). Whole-call
 * serialization for writes still comes from the caller's monitor (see
 * {@link DeviceWrite}); the queue is then at most one deep per fd, and
 * a thread arriving behind a blocking pipe still shows BLOCKED on
 * entry (DV3F3-1).
 *
 * <p>A dead lane fails its callers loudly (DV6-4): the worker's
 * uncaught handler marks the lane dead and fails the in-flight task
 * plus everything still queued with an {@code IllegalStateException}
 * ("device worker died"), and later callers fail at submit on the
 * death flag (or on a dead thread, belt and braces). Only an
 * asynchronous VM error outside the task try block can kill a worker;
 * task failures stay on the task. A caller parked on a task is failed
 * exactly once once the death is published, so no waiter hangs after
 * the death handler finishes: the dequeue keeps the head task in the
 * queue, in the published slot, or in both at every step (peek,
 * publish, then poll), so a racing death drain cannot miss it, and
 * task completion is exactly-once, so the drain can neither duplicate
 * a permit nor report a completed write as failed. The guarantee
 * needs the publication itself to run to completion; a fatal error
 * raised while publishing is not crash-proof.
 *
 * <p>This class touches no interrupt API and never even queries the
 * caller's flag: no {@code interrupt}, no {@code interrupted}, no
 * {@code stop}/{@code suspend}/{@code resume}, no {@code join}/
 * {@code sleep}/{@code wait}, no blocking queue, no
 * {@code InterruptedException}. The flag value at return is unchanged
 * in every case. Recorded for the ADR row (DV6-5): inside the JDK, an
 * uninterruptible wait briefly clears a set flag and re-asserts it
 * before returning, so a concurrent observer could see the caller's
 * flag clear mid-wait; no production or RTS path polls a peer's flag.
 */
public final class DeviceWorker {
  private DeviceWorker() {}

  /** Which daemon worker owns a task: fd-1 writes, fd-2 writes, or the tty probe. */
  public enum Lane {
    /** The fd-1 write worker. */
    OUT,
    /** The fd-2 write worker. */
    ERR,
    /** The tty position-probe worker. */
    TTY
  }

  /** One FIFO plus one daemon worker per lane; see the class note. */
  private static final WorkerLane OUT_LANE = new WorkerLane("device-io-worker-out");

  private static final WorkerLane ERR_LANE = new WorkerLane("device-io-worker-err");

  private static final WorkerLane TTY_LANE = new WorkerLane("device-io-worker-tty");

  private static WorkerLane laneFor(Lane lane) {
    return switch (lane) {
      case OUT -> OUT_LANE;
      case ERR -> ERR_LANE;
      case TTY -> TTY_LANE;
    };
  }

  /**
   * Whether the fd-1 lane can still take work (W19-2: the stdout buffer
   * bypasses coalescing onto the direct path when the lane is dead, so a
   * small write fails promptly with the named error instead of buffering
   * a byte that can never drain — DV6-4). Mirrors {@code submitAndAwait}'s
   * pre-check exactly.
   */
  static boolean isOutLaneDead() {
    WorkerLane lane = OUT_LANE;
    return lane.death != null || !lane.worker.isAlive();
  }

  /** A lane's FIFO queue and its owning daemon worker. */
  private static final class WorkerLane {
    /** Lock-free FIFO of pending tasks for this lane. */
    final ConcurrentLinkedQueue<Task> queue = new ConcurrentLinkedQueue<>();

    /** The lane's daemon worker, never interrupted, owning its channel syscalls. */
    final Thread worker;

    /** The dequeued task whose outcome is not yet released, if any. */
    volatile Task current;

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
     * Mark the lane dead and fail every outstanding caller loudly. Runs
     * as the worker's uncaught handler when the thread dies outside its
     * task try block; fails the in-flight task plus everything still
     * queued. Each task completes exactly once with the named error
     * and one released permit, so once this handler finishes, no
     * waiter hangs and none is woken twice. Later callers fail at
     * submit on {@link #death}.
     */
    void workerDied(Throwable cause) {
      death = cause;
      Task c = current;
      if (c != null) {
        failTask(c, cause);
      }
      Task q;
      while ((q = queue.poll()) != null) {
        failTask(q, cause);
      }
    }

    /**
     * Fail one task with the named death error and release its caller.
     * Exactly-once (FD1R-5): only the CAS winner publishes the error
     * and releases the permit. A loser — the second drain of a task
     * visible in both the queue and the published slot, or a death
     * racing an already-completed task — changes nothing, so a
     * completed write never reports "device worker died".
     */
    void failTask(Task t, Throwable cause) {
      if (t.done.compareAndSet(false, true)) {
        t.error = new IllegalStateException("device worker died", cause);
        t.gate.release();
      }
    }

    /**
     * Enqueue a task and wait for its permit. A brief spin precedes the
     * uninterruptible park: back-to-back submissions (T23071's tight
     * write loop) usually complete within microseconds, and skipping the
     * kernel round trip per call removes the ~60 us context-switch pair.
     * {@code Semaphore.tryAcquire} never touches the caller's interrupt
     * flag; over a blocked write the spin expires in under 2 us and the
     * wait parks uninterruptibly with zero CPU burn (DV6-2, DV6-3, DV6-5).
     */
    void submitAndAwait(Task t) {
      if (death != null || !worker.isAlive()) {
        throw new IllegalStateException("device worker died");
      }
      if (Thread.currentThread() == worker) {
        // Defensive: a worker never submits, but running inline avoids a
        // self-deadlock if it ever does; the flag is still pristine here.
        try {
          t.runOnWorker();
        } catch (Throwable th) {
          t.error = th;
        }
        return;
      }
      queue.add(t);
      // DV6R-1: the lane may have died between the pre-check and the add,
      // after the death drain already ran. Re-check: if the lane is dead
      // and our task is still queued, withdraw it and fail loudly instead
      // of parking forever. If the removal fails, the drain already took
      // the task and released its permit, so the wait below returns
      // without parking and the caller still fails loudly.
      if (death != null && queue.remove(t)) {
        throw new IllegalStateException("device worker died");
      }
      LockSupport.unpark(worker);
      for (int i = 0; i < 2048; i++) {
        if (t.gate.tryAcquire()) {
          return;
        }
        Thread.onSpinWait();
      }
      t.gate.acquireUninterruptibly();
    }

    /**
     * The worker loop: poll, run one task, release the caller's permit.
     * The idle wait is an untimed park (DV6-3: no 1 ms wake-ups): submit
     * always unparks after enqueueing, the park permit makes an early
     * unpark safe, and the loop re-polls after every park, so no wakeup
     * is lost.
     */
    void loop() {
      while (true) {
        // FD1R-4: peek before publishing, so at every bytecode the head
        // task sits in the queue, in `current`, or in both: a death
        // drain racing the dequeue fails it from one place or the
        // other, never misses it. The worker is the only consumer
        // while alive, so the poll below removes exactly the peeked
        // task. A task transiently in both places still completes
        // exactly once (FD1R-5), so the double drain is harmless.
        Task t = queue.peek();
        if (t == null) {
          // Brief spin before parking: a tight submit loop (T23071)
          // usually enqueues the next task within nanoseconds, and
          // skipping the park/unpark round trip removes one kernel
          // context switch per call. Bounded and CPU-cheap when idle.
          boolean arrived = false;
          for (int i = 0; i < 2048; i++) {
            Thread.onSpinWait();
            if (queue.peek() != null) {
              arrived = true;
              break;
            }
          }
          if (arrived) {
            continue;
          }
          LockSupport.park();
          continue;
        }
        current = t;
        queue.poll();
        try {
          t.runOnWorker();
        } catch (Throwable th) {
          t.error = th;
        } finally {
          // Exactly-once completion (FD1R-5): only the CAS winner
          // releases the caller. A death drain racing this window
          // either already won (its error stands; this release is
          // skipped) or loses (this outcome stands; its fail is a
          // no-op). Release stays before the slot clear; the CAS, not
          // the order, gives the single outcome and the single permit
          // once the winner's publication finishes.
          if (t.done.compareAndSet(false, true)) {
            t.gate.release();
          }
          current = null;
        }
      }
    }
  }

  /** A unit of worker-owned channel work, awaited by its caller. */
  private abstract static class Task {
    /** Zero permits; the worker releases one after {@link #runOnWorker}. */
    final Semaphore gate = new Semaphore(0);
    /** An unexpected worker failure (never a host errno). */
    Throwable error;
    /**
     * Completion latch (FD1R-5): exactly one of the worker release and
     * a death-drain fail wins the CAS and publishes this task's
     * outcome. Only the winner writes {@link #error} and releases
     * {@link #gate}, so the release/acquire edge carries exactly one
     * outcome to the caller.
     */
    final AtomicBoolean done = new AtomicBoolean(false);

    /** Runs on the worker thread; host failures are captured, not thrown. */
    abstract void runOnWorker();
  }

  /** One write task: a single channel write, exactly like C. */
  private static final class WriteTask extends Task {
    final FileChannel dst;
    final byte[] bytes;
    final int off;
    final int len;
    int written;
    IOException failure;

    WriteTask(FileChannel dst, byte[] bytes, int off, int len) {
      this.dst = dst;
      this.bytes = bytes;
      this.off = off;
      this.len = len;
    }

    @Override
    void runOnWorker() {
      try {
        // B3 I/O hot-path: the slice wraps in place (no copyOfRange
        // temporary); the caller awaits completion before reuse.
        written = dst.write(ByteBuffer.wrap(bytes, off, len));
      } catch (IOException ex) {
        failure = ex;
      }
    }
  }

  /** One seekability task: a side-effect-free position query. */
  private static final class SeekTask extends Task {
    final FileChannel ch;
    boolean answer;

    SeekTask(FileChannel ch) {
      this.ch = ch;
    }

    @Override
    void runOnWorker() {
      try {
        ch.position();
        answer = true;
      } catch (IOException ex) {
        answer = false;
      }
    }
  }

  /** The outcome of one worker write: an accepted count or a host failure. */
  public record WriteOutcome(int written, IOException failure) {}

  /**
   * One {@code FileChannel.write} on the lane's worker thread.
   *
   * @param lane the owning worker ({@link Lane#OUT} for fd 1, {@link Lane#ERR}
   *     for fd 2); the tty probe never calls this
   * @param dst the shared never-closed channel for fd 1 or 2
   * @param bytes the bytes to write (non-empty; ownership stays with caller)
   * @return the accepted count and/or the host failure, exactly as the single
   *     {@code write(2)} reported (a zero count means the host took nothing)
   * @throws IllegalArgumentException when {@code lane} is null
   * @throws IllegalStateException with a {@code REFUSED} prefix on a null
   *     channel or null bytes (refused at the call site, never enqueued)
   */
  public static WriteOutcome write(Lane lane, FileChannel dst, byte[] bytes) {
    if (bytes == null) {
      throw new IllegalStateException("REFUSED: DeviceWorker write with null bytes");
    }
    return write(lane, dst, bytes, 0, bytes.length);
  }

  /**
   * B3 I/O hot-path: slice write without a copy temporary. The slice must
   * stay unmutated until this call returns (the lane await covers the
   * worker's read); same channel, lane, and outcome contract as {@link
   * #write(Lane, FileChannel, byte[])}.
   *
   * @param off start offset in {@code bytes}
   * @param len bytes to write from {@code off}
   */
  public static WriteOutcome write(Lane lane, FileChannel dst, byte[] bytes, int off, int len) {
    // B3 Posix-IO (See Note [B3 Posix IO Inline Budget] in {@link
    // PosixFdOps}): one fused range probe (off/len/length together) with
    // cold refusal builders; the slice rides the task with no copy.
    if (lane == null) {
      throw new IllegalArgumentException("lane");
    }
    if (dst == null) {
      throw new IllegalStateException("REFUSED: DeviceWorker write with null channel");
    }
    if (bytes == null) {
      throw new IllegalStateException("REFUSED: DeviceWorker write with null bytes");
    }
    if (off < 0 || len < 0 || off > bytes.length || len > bytes.length - off) {
      throw new IllegalStateException("REFUSED: DeviceWorker write with out-of-range slice");
    }
    WriteTask t = new WriteTask(dst, bytes, off, len);
    laneFor(lane).submitAndAwait(t);
    checked(t);
    return new WriteOutcome(t.written, t.failure);
  }

  /**
   * One {@code position()} probe on the tty lane's worker thread.
   *
   * @param ch the shared never-closed channel for fd 0, 1 or 2
   * @return true when the descriptor supports a position query
   */
  public static boolean seekable(FileChannel ch) {
    if (ch == null) {
      throw new IllegalStateException("REFUSED: DeviceWorker seekable with null channel");
    }
    SeekTask t = new SeekTask(ch);
    TTY_LANE.submitAndAwait(t);
    checked(t);
    return t.answer;
  }

  /** Rethrow an unexpected worker failure loudly on the caller. */
  private static void checked(Task t) {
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
    throw new IllegalStateException("device worker failed", th);
  }
}
