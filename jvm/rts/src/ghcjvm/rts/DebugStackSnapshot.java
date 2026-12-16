// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.util.ArrayDeque;
import java.util.ArrayList;
import java.util.List;

/**
 * All-stop deterministic time-travel snapshots (PRD Part II, Slice 6).
 *
 * <p>A snapshot clones the full {@link Fiber} live state at a semantic safe
 * point via the dedicated {@link Fiber#captureDebugSnapshot} seam (same
 * capture discipline as {@link StackClone}: call only at a semantic safe
 * point): the word/reference stack banks, live registers, the unwind
 * side-stack, causal arrays, and every semantic scalar ({@code next},
 * {@code mask}, {@code raised}, async delivery flags, cost-center context).
 * Snapshots are taken every {@code K} reductions (adaptive: {@code K = 64}
 * in strict regions, every {@code ThunkUpdate} push in lazy regions) into
 * a ring of the last {@code N = 4096} checkpoints per debugged fiber; {@code
 * stepBack} restores in under {@code 1 ms} (S8).
 *
 * <p>Restore reuses the {@link Fiber#restoreDebugSnapshot} seam, which
 * overwrites the full live banks {@code [0..wsp)} / {@code [0..rsp)}
 * (nulling {@code [rsp..rhw)}) and reinstalls registers, side-stack, and
 * causal state — covering both mounted fibers and unmounted (parked-lane)
 * fibers, and mixed {@code wsp}/{@code rsp} deltas without ever sizing an
 * array off a negative delta. A snapshot whose {@code
 * committedW}/{@code committedR} extent has changed (spill/restore across
 * the checkpoint) refuses loudly instead of fabricating state. {@link
 * Thunk} publication (indirection) is irreversible through this path;
 * blackhole claims are reverted through {@link ThunkRevertJournal}.
 * External FFI/IO fences the epoch (see {@link ThunkRevertJournal}:
 * reverse steps stop loudly at the fence).
 *
 * <p>Per ADR 0019 the snapshot ring is an administrative non-semantic root:
 * {@link #clear()} drops every checkpoint when the debug episode ends.
 */
public final class DebugStackSnapshot {

  /** Ring capacity: last {@code N = 4096} checkpoints per debugged fiber. */
  public static final int RING_CAPACITY = 4096;

  /** Default strict-region capture period ({@code K = 64} reductions). */
  public static final int DEFAULT_CAPTURE_PERIOD = 64;

  private final Fiber.DebugState state;
  private final long journalSeq;

  private DebugStackSnapshot(Fiber f, long journalSeq) {
    this.state = f.captureDebugSnapshot();
    this.journalSeq = journalSeq;
  }

  /** Capture the current fiber state at a semantic safe point. */
  public static DebugStackSnapshot capture(Fiber f, long journalSeq) {
    return new DebugStackSnapshot(f, journalSeq);
  }

  /** Journal sequence at capture time (global revert ordering). */
  public long journalSeq() {
    return journalSeq;
  }

  /**
   * Restore this checkpoint onto {@code f}. Returns {@code true} on success;
   * {@code false} when the spill extent changed across the checkpoint or
   * the bank reserve refuses (no partial state is installed).
   */
  public boolean restoreOnto(Fiber f) {
    return f.restoreDebugSnapshot(state);
  }

  /** Bounded ring of the last {@code N} checkpoints (oldest evicted). */
  public static final class Ring {
    private final ArrayDeque<DebugStackSnapshot> ring = new ArrayDeque<>();
    private final int capacity;
    private long reductionsSinceCapture;
    private final int period;

    public Ring() {
      this(RING_CAPACITY, DEFAULT_CAPTURE_PERIOD);
    }

    public Ring(int capacity, int period) {
      this.capacity = Math.max(1, capacity);
      this.period = Math.max(1, period);
    }

    /**
     * Record {@code reductions} and capture when the period elapses.
     * Returns the new checkpoint, or {@code null} when below period.
     */
    public DebugStackSnapshot maybeCapture(Fiber f, long journalSeq, int reductions) {
      reductionsSinceCapture += reductions;
      if (reductionsSinceCapture < period) {
        return null;
      }
      // Carry the overshoot past the period boundary: resetting to zero
      // here drifted the capture cadence by up to {@code period - 1}
      // reductions after every checkpoint.
      reductionsSinceCapture %= period;
      return captureForced(f, journalSeq);
    }

    /** Capture unconditionally (e.g. on every {@code ThunkUpdate} push). */
    public DebugStackSnapshot captureForced(Fiber f, long journalSeq) {
      DebugStackSnapshot s = DebugStackSnapshot.capture(f, journalSeq);
      if (ring.size() >= capacity) {
        ring.removeFirst();
      }
      ring.addLast(s);
      return s;
    }

    /** Newest checkpoint without removing it, or {@code null}. */
    public DebugStackSnapshot newest() {
      return ring.peekLast();
    }

    /** Remove and return the newest checkpoint, or {@code null}. */
    public DebugStackSnapshot popNewest() {
      return ring.pollLast();
    }

    /** Ring size (test observable). */
    public int size() {
      return ring.size();
    }

    /** Drop every checkpoint (end of the debug episode, ADR 0019). */
    public void clear() {
      ring.clear();
      reductionsSinceCapture = 0;
    }

    /** Oldest-first view (test observable). */
    public List<DebugStackSnapshot> checkpoints() {
      return new ArrayList<>(ring);
    }
  }
}
