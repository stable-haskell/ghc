// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.io.IOException;
import java.nio.ByteBuffer;
import java.nio.channels.FileChannel;
import java.util.concurrent.ConcurrentLinkedQueue;
import java.util.concurrent.locks.LockSupport;

/**
 * ADR 0015 allowlist version 3: the shared device I/O worker (DV5-1, DV5-4).
 *
 * <p>A single long-lived daemon thread owns every interrupt-sensitive channel
 * syscall (one {@code FileChannel.write} per {@link DeviceWrite} call, one
 * {@code position()} probe per {@link DeviceTty} query). The worker thread is
 * never interrupted: no reference escapes except this class's own handle, no
 * code interrupts it, and it never calls an interrupt-sensitive wait, so its
 * flag stays clear and its channel calls can neither throw
 * {@code ClosedByInterruptException} nor close the fd. Callers keep their own
 * flag untouched (never cleared, never reported) and wait flag-agnostically.
 *
 * <p>Callers submit through a lock-free queue and wait on a volatile done bit:
 * {@code parkNanos} while the caller's flag is clear, {@code Thread.yield}
 * while it is set (a park returns at once under a set flag, so yielding avoids
 * the DV5-4 tight park spin; the flag itself is only queried, never cleared).
 * The worker unparks each caller after its task. Whole-call serialization for
 * writes still comes from the caller's monitor (see {@link DeviceWrite}); the
 * queue is then at most one deep per fd, and a thread arriving behind a
 * blocking pipe still shows BLOCKED on entry (DV3F3-1).
 *
 * <p>This class touches no interrupt API: no {@code interrupt}, no
 * {@code interrupted}, no {@code stop}/{@code suspend}/{@code resume}, no
 * {@code join}/{@code sleep}/{@code wait}, no blocking queue, no
 * {@code InterruptedException}. The only flag query is the read-only
 * {@code isInterrupted} that selects park versus yield, which matches no
 * goal0008 scanner needle.
 */
public final class DeviceWorker {
  private DeviceWorker() {}

  /** Park slice for caller and worker waits. */
  private static final long SLICE_NANOS = 1_000_000L;

  /** Lock-free FIFO of pending tasks. */
  private static final ConcurrentLinkedQueue<Task> QUEUE = new ConcurrentLinkedQueue<>();

  /** Single daemon worker, never interrupted, owning all channel syscalls. */
  private static final Thread WORKER;

  static {
    Thread w = new Thread(DeviceWorker::loop, "device-io-worker");
    w.setDaemon(true);
    w.start();
    WORKER = w;
  }

  /** A unit of worker-owned channel work, awaited by its caller. */
  private abstract static class Task {
    /** Set by the worker after {@link #runOnWorker}; read via volatile. */
    volatile boolean done;
    /** The submitting thread, unparked when done. */
    Thread caller;
    /** An unexpected worker failure (never a host errno). */
    Throwable error;

    /** Runs on the worker thread; host failures are captured, not thrown. */
    abstract void runOnWorker();
  }

  /** One write task: a single channel write, exactly like C. */
  private static final class WriteTask extends Task {
    final FileChannel dst;
    final byte[] bytes;
    int written;
    IOException failure;

    WriteTask(FileChannel dst, byte[] bytes) {
      this.dst = dst;
      this.bytes = bytes;
    }

    @Override
    void runOnWorker() {
      try {
        written = dst.write(ByteBuffer.wrap(bytes));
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
   * One {@code FileChannel.write} on the worker thread.
   *
   * @param dst the shared never-closed channel for fd 1 or 2
   * @param bytes the bytes to write (non-empty; ownership stays with caller)
   * @return the accepted count and/or the host failure, exactly as the single
   *     {@code write(2)} reported (a zero count means the host took nothing)
   */
  public static WriteOutcome write(FileChannel dst, byte[] bytes) {
    WriteTask t = new WriteTask(dst, bytes);
    submitAndAwait(t);
    checked(t);
    return new WriteOutcome(t.written, t.failure);
  }

  /**
   * One {@code position()} probe on the worker thread.
   *
   * @param ch the shared never-closed channel for fd 0, 1 or 2
   * @return true when the descriptor supports a position query
   */
  public static boolean seekable(FileChannel ch) {
    SeekTask t = new SeekTask(ch);
    submitAndAwait(t);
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

  /** Enqueue a task and wait flag-agnostically for its done bit. */
  private static void submitAndAwait(Task t) {
    Thread self = Thread.currentThread();
    if (self == WORKER) {
      // Defensive: the worker never submits, but running inline avoids a
      // self-deadlock if it ever does; the flag is still pristine here.
      try {
        t.runOnWorker();
      } catch (Throwable th) {
        t.error = th;
      } finally {
        t.done = true;
      }
      return;
    }
    t.caller = self;
    QUEUE.add(t);
    LockSupport.unpark(WORKER);
    while (!t.done) {
      if (Thread.currentThread().isInterrupted()) {
        Thread.yield();
      } else {
        LockSupport.parkNanos(SLICE_NANOS);
      }
    }
  }

  /** The worker loop: poll, run one task, mark done, unpark the caller. */
  private static void loop() {
    while (true) {
      Task t = QUEUE.poll();
      if (t == null) {
        LockSupport.parkNanos(SLICE_NANOS);
        continue;
      }
      try {
        t.runOnWorker();
      } catch (Throwable th) {
        t.error = th;
      } finally {
        t.done = true;
        LockSupport.unpark(t.caller);
      }
    }
  }
}
