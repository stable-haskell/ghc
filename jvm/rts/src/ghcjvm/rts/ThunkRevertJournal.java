// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.util.ArrayDeque;
import java.util.Deque;

/**
 * Revert log for lazy-thunk claims across time-travel steps (PRD Part II,
 * Slice 6).
 *
 * <p>Logged {@code (thunkRef, prevState, blackholeOwner)} <em>before</em>
 * {@link Thunk} claim / {@code SingleEntry} {@code clearEnv} whenever
 * time-travel recording is enabled, so {@code stepBack} restores both the
 * {@link Fiber} stacks (via {@link DebugStackSnapshot}) <em>and</em> reverts
 * {@code UNEVAL_SENTINEL} thunk environments cleanly: no false {@code
 * <<loop>>} (orphaned blackhole on re-entry) and no {@code
 * NullPointerException} (cleared env replayed).
 *
 * <p>Revert semantics are honest about irreversibility: a checkpointed
 * {@code UNEVALUATED} thunk that is still {@code BLACKHOLE} reverts via
 * owner-death revert (keeping its captured environment intact — the env
 * rides in {@code slot0}, which only a final non-revert publish clears).
 * A checkpointed thunk that has since <em>published</em> an indirection is
 * irreversible through this path and is counted as a fence instead of
 * silently un-publishing a shared value.
 *
 * <p>Per ADR 0019 the journal is an administrative non-semantic root: {@link
 * #clear()} drops every entry when the debug episode ends.
 */
public final class ThunkRevertJournal {

  /** One pre-claim checkpoint. */
  public static final class Entry {
    /** The checkpointed thunk (strong only while journaled). */
    public final Thunk thunk;
    /** {@link Thunk#stateAcquire()} at checkpoint time. */
    public final int prevState;
    /** Blackhole owner at checkpoint time (usually {@code null}). */
    public final Fiber prevOwner;

    Entry(Thunk thunk, int prevState, Fiber prevOwner) {
      this.thunk = thunk;
      this.prevState = prevState;
      this.prevOwner = prevOwner;
    }
  }

  /** Outcome of a {@link #revertTo} / {@link #revertAll} pass. */
  public static final class RevertOutcome {
    /** Entries reverted to {@code UNEVALUATED}. */
    public int reverted;
    /** Entries already settled/in place (nothing to do). */
    public int alreadySettled;
    /** Published indirections: irreversible, counted as fences. */
    public int irreversibleFences;
  }

  private final Deque<Entry> entries = new ArrayDeque<>();
  private long sequence;

  /** Monotonic journal sequence (global revert ordering with snapshots). */
  public long sequence() {
    return sequence;
  }

  /** Journal size (test observable). */
  public int size() {
    return entries.size();
  }

  /**
   * Checkpoint {@code t} <em>before</em> claiming or clearing its
   * environment. Returns the assigned sequence number.
   */
  public long checkpoint(Thunk t) {
    if (t == null) {
      return sequence;
    }
    entries.addLast(new Entry(t, t.stateAcquire(), t.blackholeOwner()));
    return ++sequence;
  }

  /**
   * Revert every entry newer than {@code seq} (exclusive), newest first.
   * Entries at or below {@code seq} stay journaled.
   */
  public RevertOutcome revertTo(long seq) {
    RevertOutcome out = new RevertOutcome();
    while (!entries.isEmpty() && sequence > seq) {
      Entry e = entries.removeLast();
      sequence--;
      revertOne(e, out);
    }
    return out;
  }

  /** Revert the whole journal (full {@code stepBack} to episode start). */
  public RevertOutcome revertAll() {
    return revertTo(0);
  }

  private static void revertOne(Entry e, RevertOutcome out) {
    int cur = e.thunk.stateAcquire();
    if (e.prevState == Thunk.UNEVALUATED && cur == Thunk.BLACKHOLE) {
      e.thunk.revertBlackhole();
      out.reverted++;
    } else if (cur == Thunk.INDIRECTION && e.prevState == Thunk.UNEVALUATED) {
      out.irreversibleFences++;
    } else {
      out.alreadySettled++;
    }
  }

  /** Drop every entry (end of the debug episode, ADR 0019). */
  public void clear() {
    entries.clear();
    sequence = 0;
  }
}
