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
 * rides in {@code slot0}, which only a final non-revert publish clears,
 * and {@code SingleEntry} environments are snapshotted below). A
 * checkpointed thunk that has since <em>published</em> an indirection is
 * irreversible through this path and is counted as a fence instead of
 * silently un-publishing a shared value. A checkpointed {@code
 * INDIRECTION} that was re-claimed into a {@code BLACKHOLE} (the {@link
 * ApStack} suspension resume path) reverts the black hole, restoring the
 * intact suspension. A checkpoint taken while {@code BLACKHOLE} reverts
 * only under the same owner's witness (W189-05 duplicate-work guard); a
 * foreign worker's live duplicate claim is preserved fail-closed.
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
    /**
     * P7-3: live-environment snapshot for {@link Thunk.SingleEntry} thunks
     * (whose {@code enter} clears the env while staying {@code
     * UNEVALUATED}). Null for non-{@code SingleEntry} thunks (their claim
     * never clears the env) and for {@code SingleEntry} cells checkpointed
     * with an already-empty env (nothing to restore).
     */
    final long[] words;
    /** Reference-lane half of the {@code SingleEntry} env snapshot. */
    final Object[] refs;
    /** True when {@link #words}/{@link #refs} hold a live env to restore. */
    final boolean envLive;

    Entry(Thunk thunk, int prevState, Fiber prevOwner) {
      this.thunk = thunk;
      this.prevState = prevState;
      this.prevOwner = prevOwner;
      if (thunk instanceof Thunk.SingleEntry) {
        // words()/refs() are defensive on every SingleEntry shape (fresh
        // arrays on the flat shapes; shared-but-never-mutated lanes on the
        // general shape — cloned here so the snapshot owns its copy).
        // The live bit cannot be read off content (a live null ref is
        // legitimate): refCount/wordCount are live-gated on every shape,
        // so a nonzero lane count proves liveness.
        //
        // B3 (See Note [B3 Thunk CAF Cold-Format Outlining] in Thunk):
        // the live-gated counts prove emptiness without touching the
        // lanes (counts mirror lane lengths on every SingleEntry shape,
        // cleared cells read 0/0), so an empty cell snapshots nothing:
        // no fresh lane arrays and no clones. A nonzero lane count takes
        // the exact old snapshot path below.
        if (thunk.wordCount() + thunk.refCount() == 0) {
          this.words = null;
          this.refs = null;
          this.envLive = false;
        } else {
          long[] w = thunk.words().clone();
          Object[] r = thunk.refs().clone();
          this.words = w;
          this.refs = r;
          this.envLive = w.length + r.length > 0;
        }
      } else {
        this.words = null;
        this.refs = null;
        this.envLive = false;
      }
    }
  }

  /** Outcome of a {@link #revertTo} / {@link #revertAll} pass. */
  public static final class RevertOutcome {
    /** Entries reverted to {@code UNEVALUATED} (or env-restored). */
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
    entries.addLast(new Entry(t, t.stateAcquire(), t.blackholeOwnerAcquire()));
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
    if (e.thunk instanceof Thunk.SingleEntry) {
      revertSingleEntry(e, out);
      return;
    }
    int cur = e.thunk.stateAcquire();
    if (e.prevState == Thunk.UNEVALUATED && cur == Thunk.BLACKHOLE) {
      e.thunk.revertBlackhole();
      out.reverted++;
    } else if (e.prevState == Thunk.INDIRECTION && cur == Thunk.BLACKHOLE) {
      // Re-claimed ApStack suspension: revertBlackhole restores the
      // INDIRECTION over the intact displaced suspension (never a bare
      // UNEVALUATED over a published value — only the suspension path can
      // put a BLACKHOLE over an INDIRECTION).
      e.thunk.revertBlackhole();
      out.reverted++;
    } else if (e.prevState == Thunk.BLACKHOLE && cur == Thunk.BLACKHOLE) {
      // W189-05: duplicate-work witness (INV-RTS-002/004). A checkpoint
      // taken mid-claim reverts only while the same owner's claim still
      // stands (time travel over a live claim); a different worker's live
      // duplicate claim is preserved fail-closed instead of yanked. The
      // owning fiber's update frame is restored by the paired stack
      // snapshot; a foreign frame keeps running undisturbed.
      if (e.thunk.revertBlackholeIfOwner(e.prevOwner)) {
        out.reverted++;
      } else {
        out.alreadySettled++;
      }
    } else if (cur == Thunk.INDIRECTION && e.prevState == Thunk.UNEVALUATED) {
      out.irreversibleFences++;
    } else {
      out.alreadySettled++;
    }
  }

  /**
   * P7-3: revert a {@link Thunk.SingleEntry} cell. Single-entry thunks
   * never blackhole; their {@code enter} clears the captured env while
   * staying {@code UNEVALUATED}. A cell whose env was live at checkpoint
   * time and is now empty gets its snapshot restored through the
   * shape-matching setter (each flat shape accepts exactly its own shape;
   * the general shape takes the base {@code setEnv}); anything else is
   * already in place. Restoring through the setters (never raw field
   * writes) keeps the per-shape {@code live} bit and lane invariants
   * exact, so replay never hits wiped {@code null}/{@code 0} free
   * variables.
   */
  private static void revertSingleEntry(Entry e, RevertOutcome out) {
    if (!e.envLive) {
      out.alreadySettled++;
      return;
    }
    if (e.thunk.refCount() + e.thunk.wordCount() > 0) {
      out.alreadySettled++;
      return;
    }
    Thunk t = e.thunk;
    try {
      if (t instanceof Thunk.SingleEntry.R2 s) {
        s.setEnv(e.words, e.refs);
      } else if (t instanceof Thunk.SingleEntry.R3 s) {
        s.setEnv(e.words, e.refs);
      } else if (t instanceof Thunk.SingleEntry.W1 s) {
        s.setEnv(e.words, e.refs);
      } else if (t instanceof Thunk.SingleEntry.W2 s) {
        s.setEnv(e.words, e.refs);
      } else if (t instanceof Thunk.SingleEntry.W1R1 s) {
        s.setEnv(e.words, e.refs);
      } else if (t instanceof Thunk.SingleEntry.W1R2 s) {
        s.setEnv(e.words, e.refs);
      } else if (t instanceof Thunk.SingleEntry.W2R1 s) {
        s.setEnv(e.words, e.refs);
      } else if (t instanceof Thunk.SingleEntry.W2R2 s) {
        s.setEnv(e.words, e.refs);
      } else {
        t.setEnv(e.words, e.refs);
      }
    } catch (RuntimeException ex) {
      out.alreadySettled++;
      return;
    }
    out.reverted++;
  }

  /** Drop every entry (end of the debug episode, ADR 0019). */
  public void clear() {
    entries.clear();
    sequence = 0;
  }
}
