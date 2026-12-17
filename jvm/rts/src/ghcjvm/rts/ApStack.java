// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.util.ArrayList;
import java.util.List;
import java.util.Objects;

/**
 * Suspended computation packaged by asynchronous UPDATE unwind (raiseAsync).
 *
 * <p>Entering an {@code ApStack} restores the captured explicit frames and
 * resumes; it does not re-run the thunk body (noDuplicate / non-replay).
 *
 * <p>See Note [B3 RTS Scheduler Core Perf] in {@link Apply}: the geometry
 * readers ({@link #wordsToRestore}, {@link #refsToRestore}) stay under the
 * C2 inline budget with zero string-concat {@code invokedynamic}.
 */
public final class ApStack {
  /** Captured frames, bottom-first (restored in order). */
  private final List<FrameSnap> frames;
  private final Info entry;
  /**
   * Logical header state (native AP_STACK header: live until entry
   * overwrites it with WHITEHOLE/BLACKHOLE). Volatile for
   * acquire/release observation: writers publish entry once (second
   * entry faults), readers such as {@code ApStackValOps} observe the
   * post-entry miss. See {@link #isEntered}.
   */
  private volatile boolean entered;

  /**
   * True once this capture has been entered (header logically
   * whiteholed/blackholed). Package-private runtime observation for
   * header-sensitive readers; the volatile read is the acquire side
   * of the single entry publication.
   */
  boolean isEntered() {
    return entered;
  }

  public ApStack(List<FrameSnap> frames) {
    this.frames = List.copyOf(frames);
    this.entry = Info.block(new Enter(), 0, Abi.FUNCTION, "<ap_stack>", 0, 0, 0, 0);
  }

  public Info entry() {
    return entry;
  }

  public int frameCount() {
    return frames.size();
  }

  /**
   * GC-trace accessor (Goal 0024 weak family, U-APSTACK). The frame
   * list is an immutable {@code List.copyOf} snapshot, safe to share
   * with the trace without copying.
   */
  public List<FrameSnap> frames() {
    return frames;
  }

  /**
   * Total word slots needed to restore every captured frame (R3F-7: the
   * whole chunk is reserved before the blackholing claim, GHC
   * {@code Apply.cmm:683}).
   *
   * <p>S1-VT: the trailing resume snap replays through a two-slot marker
   * (see {@link Enter#run}) instead of round-tripping its 64 words + 65
   * refs through the slot-counted stack, which no 64-slot fiber could
   * hold. The capture format is unchanged (the snap still holds the full
   * register image on the heap); only the replay mechanism changed. Every
   * other frame is counted exactly as pushed (R3FU-2).
   */
  int wordsToRestore() {
    int total = 0;
    for (FrameSnap snap : frames) {
      if (snap.info != AsyncResume.frame()) {
        total += snap.words.length;
      }
    }
    return total;
  }

  /**
   * Total reference slots needed to restore every captured frame, including
   * one Info slot per frame (R3F-7).
   *
   * <p>S1-VT: the trailing resume snap replays as a two-slot marker (the
   * receiver plus its Info), so it contributes exactly 2 here.
   */
  int refsToRestore() {
    int total = 0;
    for (FrameSnap snap : frames) {
      if (snap.info == AsyncResume.frame()) {
        total += 2;
      } else {
        total += snap.refs.length + 1;
      }
    }
    return total;
  }

  /** One explicit frame's slots under its Info. */
  public static final class FrameSnap {
    public final Info info;
    public final long[] words;
    public final Object[] refs;

    public FrameSnap(Info info, long[] words, Object[] refs) {
      this(info, words, refs, true);
    }

    private FrameSnap(Info info, long[] words, Object[] refs, boolean cloneArrays) {
      // See Note [Fail-Closed Carrier Guards]: refuse a null Info where the
      // snapshot is built; every restore path dereferences it (a mid-restore
      // null would strand a half-pushed capture under the fault).
      this.info = Objects.requireNonNull(info, "ApStack FrameSnap requires an Info");
      this.words = cloneArrays ? words.clone() : words;
      this.refs = cloneArrays ? refs.clone() : refs;
    }

    /**
     * W7-3 package-private adopting construction for callers that just
     * allocated fresh {@code words}/{@code refs} arrays which never escape
     * (e.g. fiber snapshot-restore paths that bulk-copy each lane exactly
     * once). Stores the arrays by reference instead of cloning them a
     * second time; the public constructor keeps its defensive clones.
     * Captured snapshots stay immutable: resume paths only bulk-copy out
     * of these arrays (see {@code Enter}), never write into them.
     */
    static FrameSnap adopt(Info info, long[] words, Object[] refs) {
      return new FrameSnap(info, words, refs, false);
    }
  }

  /**
   * S1-VT: the two-slot frame a replayed resume snap leaves behind. The
   * register image travels directly into the banks (see {@link Enter});
   * this frame carries only the receiver under its Info so the restore
   * still returns into a resume frame and a nested unwind still sees a
   * well-formed top frame (re-captured by declared slots like any other
   * frame). Structurally identical to {@link Thunk.EnterUpdatee}: one ref
   * slot, popped on run and on unwind.
   */
  private static final class ResumeMarker extends Code {
    private ResumeMarker() {}

    private static final ResumeMarker CODE = new ResumeMarker();
    // Full-bank args: the marker runs with the whole installed register
    // image live (ReEnter precedent), so checking-mode live-extent accepts
    // it and the snapshot live-prefix covers every installed root.
    private static final Info FRAME = Info.block(CODE, 0, Abi.RETURN_POINT, "<apstack-resume>",
        Abi.REGISTER_CAPACITY, Abi.REGISTER_CAPACITY, 0, 1);

    static Info frame() {
      return FRAME;
    }

    @Override
    public int run(int label, Fiber f) {
      f.popR();
      Object raw = f.popR();
      if (!(raw instanceof Info receiver)) {
        return f.fault("async resume without an Info");
      }
      f.next = receiver;
      return Abi.CONTINUE;
    }

    @Override
    public int unwind(Fiber f) {
      f.popR();
      f.popR();
      return Abi.RAISE;
    }

    @Override
    public Info info(int label) {
      return FRAME;
    }
  }

  private final class Enter extends Code {
    @Override
    public int run(int label, Fiber f) {
      if (entered) {
        return f.fault("ApStack entered twice");
      }
      // W307: validate the whole capture before claiming entry or pushing
      // anything (INV-STACK-002). A snap whose arrays disagree with its
      // Info's declared slots would restore a frame the unwind/recapture
      // geometry then misreads, and claiming `entered` first would mask
      // the refusal as "entered twice" on any retry. Genuine captures
      // (snapAndPop, the AsyncUnwind chunk builders) always match their
      // declared geometry; the resume image keeps installResume's exact
      // diagnostics, now raised before any mutation.
      int refusal = validateCapture(f);
      if (refusal != Abi.RETURN) {
        return refusal;
      }
      entered = true;
      for (int i = 0; i < frames.size(); i++) {
        FrameSnap snap = frames.get(i);
        if (snap.info == AsyncResume.frame()) {
          int st = installResume(snap, i, f);
          if (st != Abi.RETURN) {
            return st;
          }
          continue;
        }
        if (!f.reserve(snap.words.length, snap.refs.length + 1)) {
          return f.reserveFailed();
        }
        for (long w : snap.words) {
          f.pushW(w);
        }
        for (Object r : snap.refs) {
          f.pushR(r);
        }
        f.pushInfo(snap.info);
        // Slice 3: re-attach the causal edge when a restored frame is a
        // live update (the updatee slot names its producer; the resuming
        // context is the caller). Pure-resume slices never hit this.
        CausalJfrTelemetry.onFrameRestored(
            f, snap.info, snap.refs.length == 0 ? null : snap.refs[0]);
      }
      return Abi.RETURN;
    }

    /** Pre-entry capture validation (W307); {@link Abi#RETURN} when sound. */
    private int validateCapture(Fiber f) {
      for (int i = 0; i < frames.size(); i++) {
        FrameSnap snap = frames.get(i);
        if (snap.info == AsyncResume.frame()) {
          if (i != frames.size() - 1) {
            return f.fault("ApStack resume snap is not the top frame");
          }
          if (snap.words == null || snap.refs == null
              || snap.words.length != Abi.REGISTER_CAPACITY
              || snap.refs.length != Abi.REGISTER_CAPACITY + 1) {
            return f.fault("ApStack resume snap has a bad register image");
          }
          if (!(snap.refs[Abi.REGISTER_CAPACITY] instanceof Info)) {
            return f.fault("async resume without an Info");
          }
          continue;
        }
        if (snap.words == null || snap.refs == null
            || snap.words.length != snap.info.wordSlots
            || snap.refs.length != snap.info.refSlots) {
          return refuseGeometry(f, snap);
        }
      }
      return Abi.RETURN;
    }

    /** Cold geometry refusal (W307): names the offending frame and shapes. */
    private int refuseGeometry(Fiber f, FrameSnap snap) {
      return f.fault("ApStack frame geometry mismatch: " + snap.info.name
          + " declares " + snap.info.wordSlots + "W/" + snap.info.refSlots + "R but snap holds "
          + (snap.words == null ? -1 : snap.words.length) + "W/"
          + (snap.refs == null ? -1 : snap.refs.length) + "R");
    }

    /**
     * S1-VT: replay a captured resume snap without round-tripping its 64
     * words + 65 refs through the slot-counted stack, which no 64-slot
     * fiber could hold (every re-force of an async-suspended innermost
     * thunk overflowed deterministically at the R3F-7 pre-reserve, and
     * again at the per-frame restore). The register image is installed
     * directly into the banks and a two-slot {@link ResumeMarker} carrying
     * the receiver is pushed in the frame's place, so the restore still
     * returns into a resume frame ({@link Abi#RETURN}) and a nested unwind
     * still sees — and can re-capture — a well-formed top frame. The net
     * effect is exactly {@link AsyncResume#run}: same banks, same {@code
     * next}, {@link Abi#CONTINUE} at the receiver once the marker runs.
     * The capture always places the snap last (top); anything else, or a
     * register image of the wrong shape, is malformed and faults loudly.
     */
    private int installResume(FrameSnap snap, int index, Fiber f) {
      if (index != frames.size() - 1) {
        return f.fault("ApStack resume snap is not the top frame");
      }
      if (snap.words.length != Abi.REGISTER_CAPACITY
          || snap.refs.length != Abi.REGISTER_CAPACITY + 1) {
        return f.fault("ApStack resume snap has a bad register image");
      }
      Object receiver = snap.refs[Abi.REGISTER_CAPACITY];
      if (!(receiver instanceof Info)) {
        return f.fault("async resume without an Info");
      }
      if (!f.reserve(0, 2)) {
        return f.reserveFailed();
      }
      System.arraycopy(snap.words, 0, f.w, 0, Abi.REGISTER_CAPACITY);
      System.arraycopy(snap.refs, 0, f.r, 0, Abi.REGISTER_CAPACITY);
      f.next = (Info) receiver;
      f.pushR(receiver);
      f.pushInfo(ResumeMarker.frame());
      return Abi.RETURN;
    }

    @Override
    public Info info(int label) {
      return entry;
    }
  }
}
