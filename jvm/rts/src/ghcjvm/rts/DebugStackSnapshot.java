// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.util.ArrayDeque;
import java.util.ArrayList;
import java.util.List;

/**
 * All-stop deterministic time-travel snapshots (PRD Part II, Slice 6).
 *
 * <p>A snapshot clones the full {@link Fiber} frame + pointer/primitive
 * stack arrays <em>including</em> {@code ThunkUpdate}, {@code CatchFrame},
 * and {@code MaskFrame} frames, plus live registers and causal arrays, via
 * the existing {@link Fiber#exportForClone} seam (same capture discipline as
 * {@link StackClone}: call only at a semantic safe point). Snapshots are
 * taken every {@code K} reductions (adaptive: {@code K = 64} in strict
 * regions, every {@code ThunkUpdate} push in lazy regions) into a ring of
 * the last {@code N = 4096} checkpoints per debugged fiber; {@code stepBack}
 * restores in under {@code 1 ms} (S8).
 *
 * <p>Restore reuses the {@link Fiber#detachTopSlice} / {@link
 * Fiber#restoreTopSlice} seams and therefore covers the attached top segment
 * only: a snapshot whose {@code committedW/committedR} extent has changed
 * (spill/restore across the checkpoint) refuses loudly instead of
 * fabricating state. {@link Thunk} publication (indirection) is
 * irreversible through this path; blackhole claims are reverted through
 * {@link ThunkRevertJournal}. External FFI/IO fences the epoch (see {@link
 * ThunkRevertJournal}: reverse steps stop loudly at the fence).
 *
 * <p>Per ADR 0019 the snapshot ring is an administrative non-semantic root:
 * {@link #clear()} drops every checkpoint when the debug episode ends.
 */
public final class DebugStackSnapshot {

  /** Ring capacity: last {@code N = 4096} checkpoints per debugged fiber. */
  public static final int RING_CAPACITY = 4096;

  /** Default strict-region capture period ({@code K = 64} reductions). */
  public static final int DEFAULT_CAPTURE_PERIOD = 64;

  private final long[] ws;
  private final Object[] rs;
  private final int wsp;
  private final int rsp;
  private final int committedW;
  private final int committedR;
  private final long[] wRegs;
  private final Object[] rRegs;
  private final int pollFlags;
  private final long fuel;
  private final long journalSeq;

  private DebugStackSnapshot(Fiber f, long journalSeq) {
    Fiber.StackView v = f.exportForClone();
    this.ws = new long[v.wsp];
    System.arraycopy(v.ws, 0, this.ws, 0, v.wsp);
    this.rs = new Object[v.rsp];
    System.arraycopy(v.rs, 0, this.rs, 0, v.rsp);
    this.wsp = v.wsp;
    this.rsp = v.rsp;
    this.committedW = v.committedW;
    this.committedR = v.committedR;
    this.wRegs = f.w == null ? new long[0] : f.w.clone();
    this.rRegs = f.r == null ? new Object[0] : f.r.clone();
    this.pollFlags = f.pollFlags;
    this.fuel = f.fuel;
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
    Fiber.StackView v = f.exportForClone();
    if (v.committedW != committedW || v.committedR != committedR) {
      return false;
    }
    if (v.wsp == wsp && v.rsp == rsp) {
      installRegisters(f);
      f.pollFlags = pollFlags;
      f.fuel = fuel;
      return true;
    }
    if (v.wsp >= wsp && v.rsp >= rsp) {
      f.detachTopSlice(v.wsp, v.rsp, v.wsp - wsp, v.rsp - rsp);
      installRegisters(f);
      f.pollFlags = pollFlags;
      f.fuel = fuel;
      return true;
    }
    long[] wsSuffix = new long[wsp - v.wsp];
    System.arraycopy(ws, v.wsp, wsSuffix, 0, wsSuffix.length);
    Object[] rsSuffix = new Object[rsp - v.rsp];
    System.arraycopy(rs, v.rsp, rsSuffix, 0, rsSuffix.length);
    if (!f.restoreTopSlice(wsSuffix, rsSuffix, 0, -1, 0L)) {
      return false;
    }
    installRegisters(f);
    f.pollFlags = pollFlags;
    f.fuel = fuel;
    return true;
  }

  private void installRegisters(Fiber f) {
    if (f.w != null && wRegs.length == f.w.length) {
      System.arraycopy(wRegs, 0, f.w, 0, wRegs.length);
    }
    if (f.r != null && rRegs.length == f.r.length) {
      System.arraycopy(rRegs, 0, f.r, 0, rRegs.length);
    }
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
      reductionsSinceCapture = 0;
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
