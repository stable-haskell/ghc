// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.util.ArrayList;
import java.util.Arrays;
import java.util.IdentityHashMap;
import java.util.List;

/**
 * Owner-local, non-destructive, cold clone of the live explicit fiber stack.
 *
 * <p>Seam: {@code primcall stg_cloneMyStackzh} (unit {@code ghc-internal}),
 * ABI {@code [VOID State# actual] -> [UNLIFTED managed reference]}. Pinned
 * semantics: {@code CloneStack.cmm:3-12} (current-thread TSO read) plus
 * {@code CloneStack.c:29-69} (copy every chunk, adjust the cloned pointer,
 * clear dirty state, rewire underflow links to cloned chunks; never deep-copy
 * referenced closures) plus {@code CloneStack.hs:30-85} (GC-managed
 * cold/offline snapshot, shared payload identities, never resumes).
 *
 * <p>Capture discipline (INV-STACK-003): the caller must spill the clone
 * call's continuation and every live continuation value onto the explicit
 * stack first, or bounce through a fully materialized capture block, and call
 * {@link #snapshot} only at a semantic safe point. This method reads explicit
 * fiber storage only; state held uniquely in Java locals is out of scope by
 * construction and is never fabricated into the clone.
 *
 * <p>The snapshot copies every live word/reference slot and frame descriptor
 * across every segment in order (APPLY/VOID, UPDATE, catch/mask, profiling
 * labels, terminal frames), copies structural segment links rewired to the
 * cloned chunks, and excludes stale capacity (only the live extent is
 * copied). Snapshot storage is private, final, and immutable after
 * publication. Payload edges are strong references (semantic roots while the
 * snapshot is live); payload object identities are shared, never deep-copied,
 * frozen, or resumed. The snapshot never retains the live Fiber, scheduler,
 * carrier, registers, or mutable live segment arrays.
 *
 * <p>Failure is clean: corrupt extents, malformed/cyclic segment links, and
 * allocation failure raise {@link CloneFailedException} without mutating the
 * owner and without fabricating an empty successful result. Budget/cap
 * refusals report {@link FailReason#ALLOC_FAILED}; genuine heap exhaustion
 * anywhere on the capture path reports the preallocated
 * {@link FailReason#OUT_OF_MEMORY} fault (see {@link #translateOom}), so a
 * caller catching CloneFailedException observes a typed fault in both cases.
 *
 * <p>Out of scope: the 13-primop decode chain, Backtrace rendering,
 * other-thread {@code stg_sendCloneStackMessagezh}, arbitrary primcalls,
 * foreign-call routing, and Addr# reinterpretation.
 */
public final class StackClone {
  private StackClone() {}

  /** Exact primitive label bound by Admission (coordinator wiring). */
  public static final String PRIM_LABEL = "stg_cloneMyStackzh";
  /** Exact primitive unit bound by Admission (coordinator wiring). */
  public static final String PRIM_UNIT = "ghc-internal";
  /** The single physical result representation: one UNLIFTED managed reference. */
  public static final String RESULT_REP_UNLIFTED = "unlifted";

  /** Hard cap on cloned segments; traversal always terminates. */
  static final int MAX_SEGMENTS = 1 << 20;

  /** Why a clone (or primcall bind) failed. */
  public enum FailReason {
    WRONG_LABEL,
    WRONG_UNIT,
    BAD_STATE_ACTUAL,
    BAD_RESULT_REPS,
    CORRUPT_EXTENT,
    MALFORMED_LINK,
    CYCLIC_LINK,
    ALLOC_FAILED,
    /**
     * Genuine heap exhaustion during capture. Distinct from ALLOC_FAILED
     * (slot-budget/segment-cap refusal): the owner is untouched, but the
     * fault reports resource exhaustion rather than a bounded refusal.
     */
    OUT_OF_MEMORY,
  }

  /** Clean clone/bind failure. The owner stack is never mutated on this path. */
  public static final class CloneFailedException extends Exception {
    private static final long serialVersionUID = 1L;
    private final FailReason reason;

    public CloneFailedException(FailReason reason, String detail) {
      super(reason + (detail == null ? "" : ": " + detail));
      this.reason = reason;
    }

    private CloneFailedException(FailReason reason, String detail, boolean stackTrace) {
      super(reason + ": " + detail, null, false, stackTrace);
      this.reason = reason;
    }

    public FailReason reason() {
      return reason;
    }
  }

  /**
   * Preallocated heap-exhaustion fault. The OOME translation handler must not
   * allocate (the heap just proved exhausted), so it throws this shared,
   * stack-trace-free instance. It converts to a Fiber fault message at the
   * single generated catch site; a trace is never surfaced.
   */
  private static final CloneFailedException OOM_FAULT =
      new CloneFailedException(FailReason.OUT_OF_MEMORY, "heap exhausted during capture", false);

  /** The shared heap-exhaustion fault thrown by {@link #translateOom}. */
  static CloneFailedException outOfMemoryFault() {
    return OOM_FAULT;
  }

  /** Capture body for {@link #translateOom}: allocation sites stay inside the OOME catch. */
  interface SnapshotBody {
    Snapshot run() throws CloneFailedException;
  }

  /**
   * Runs one capture, translating genuine heap exhaustion into the shared
   * {@link FailReason#OUT_OF_MEMORY} typed fault. Every capture allocation
   * (owner view, maps and their growth, raw segments, frame walk, publish)
   * runs inside this catch; only CloneFailedException-typed failures leave
   * it. Residual bound: the single capturing call-site allocation and the
   * pre-capture validation throws sit outside by construction; nothing else
   * on the capture path allocates outside this catch.
   */
  static Snapshot translateOom(SnapshotBody body) throws CloneFailedException {
    try {
      return body.run();
    } catch (OutOfMemoryError oom) {
      throw outOfMemoryFault();
    }
  }

  /**
   * Validates the exact primcall bind for coordinator Admission wiring:
   * label {@code stg_cloneMyStackzh}, unit {@code ghc-internal}, exactly one
   * zero-width VOID State# actual, exactly one UNLIFTED managed-reference
   * result. Anything else fails closed.
   *
   * @param label primitive label from the op
   * @param unit primitive unit from the op
   * @param stateActualIsVoid true when the single actual is zero-width VOID State#
   * @param resultReps physical result representations in order
   */
  public static void checkPrimcall(
      String label, String unit, boolean stateActualIsVoid, List<String> resultReps)
      throws CloneFailedException {
    // B3: the bind gate carries no string-concat or exception-construction
    // sites; every refusal shape is outlined cold below (messages
    // byte-identical).
    // See Note [B3 RTS Stack-Ops Inline Budget] in StackOverflowReportOps.
    if (!PRIM_LABEL.equals(label)) {
      throw failWrongLabel(label);
    }
    if (!PRIM_UNIT.equals(unit)) {
      throw failWrongUnit(unit);
    }
    if (!stateActualIsVoid) {
      throw failBadStateActual();
    }
    if (resultReps == null
        || resultReps.size() != 1
        || !RESULT_REP_UNLIFTED.equals(resultReps.get(0))) {
      throw failBadResultReps(resultReps);
    }
  }

  /**
   * Cold primcall-bind refusal constructors, outlined (See Note [B3 RTS
   * Stack-Ops Inline Budget] in {@link StackOverflowReportOps}): the hot
   * bind gate keeps only the comparisons, with byte-identical diagnostics.
   */
  private static CloneFailedException failWrongLabel(String label) {
    return new CloneFailedException(FailReason.WRONG_LABEL, String.valueOf(label));
  }

  /** Cold wrong-unit refusal, outlined (see {@link #failWrongLabel}). */
  private static CloneFailedException failWrongUnit(String unit) {
    return new CloneFailedException(FailReason.WRONG_UNIT, String.valueOf(unit));
  }

  /** Cold bad-actual refusal, outlined (see {@link #failWrongLabel}). */
  private static CloneFailedException failBadStateActual() {
    return new CloneFailedException(
        FailReason.BAD_STATE_ACTUAL, "State# actual must be zero-width VOID");
  }

  /** Cold bad-result refusal, outlined (see {@link #failWrongLabel}). */
  private static CloneFailedException failBadResultReps(List<String> resultReps) {
    return new CloneFailedException(
        FailReason.BAD_RESULT_REPS, "expected exactly [unlifted], got " + resultReps);
  }

  /** One cloned segment, bottom-up structural copy of the live extent only. */
  public static final class Segment {
    private final long[] words;
    private final Object[] refs;
    /**
     * Rewired underflow target: the cloned child segment when slot 0 of
     * {@link #refs} is a structural link, else null. The live SavedSegment is
     * never retained; the link slot holds this cloned segment instead.
     */
    private final Segment child;

    private Segment(long[] words, Object[] refs, Segment child) {
      this.words = words;
      this.refs = refs;
      this.child = child;
    }

    /** Live word slots of this segment, bottom-first. Defensive copy. */
    public long[] words() {
      return words.clone();
    }

    /**
     * Live reference slots of this segment, bottom-first. Defensive copy.
     * When this segment was spilled, slot 0 is the rewired cloned child
     * segment (never the live SavedSegment).
     */
    public Object[] refs() {
      return refs.clone();
    }

    /** Live word lanes without copying; caller must not mutate or retain. */
    long[] wordsInternal() {
      return words;
    }

    /** Live reference lanes without copying; caller must not mutate or retain. */
    Object[] refsInternal() {
      return refs;
    }

    /** Cloned child segment for a spilled segment, else null. */
    public Segment child() {
      return child;
    }

    int wordCount() {
      return words.length;
    }

    int refCount() {
      return refs.length;
    }
  }

  /** One decoded frame over cloned storage. Cold: no enter/restore API. */
  public static final class Frame {
    private final Info info;
    private final long[] words;
    private final Object[] refs;
    private final int segmentIndex;
    private final Segment linkTarget;

    private Frame(Info info, long[] words, Object[] refs, int segmentIndex, Segment linkTarget) {
      this.info = info;
      this.words = words;
      this.refs = refs;
      this.segmentIndex = segmentIndex;
      this.linkTarget = linkTarget;
    }

    /** Frame descriptor (immutable, shared admin reference). */
    public Info info() {
      return info;
    }

    /** Copied word payload, bottom-first. Defensive copy. */
    public long[] words() {
      return words.clone();
    }

    /** Word payload without copying; caller must not mutate or retain. */
    long[] wordsInternal() {
      return words;
    }

    /**
     * Copied reference payload, bottom-first, original identities shared.
     * Defensive copy of the array; elements are shared. Empty for an
     * underflow link frame (its only slot is structural; see
     * {@link #linkTarget()}).
     */
    public Object[] refs() {
      return refs.clone();
    }

    /** Reference payload without copying; caller must not mutate or retain. */
    Object[] refsInternal() {
      return refs;
    }

    /** Index into {@link Snapshot#segment(int)}, bottom-first. */
    public int segmentIndex() {
      return segmentIndex;
    }

    /** True for the UNDERFLOW segment-link frame. */
    public boolean isUnderflowLink() {
      return linkTarget != null;
    }

    /** Rewired cloned child segment for an underflow link frame, else null. */
    public Segment linkTarget() {
      return linkTarget;
    }
  }

  /**
   * Laziness holder for {@link Snapshot#framesBottom()}: every Snapshot
   * field stays final while the mutable decode cache lives here.
   */
  private static final class FrameStore {
    Frame[] bottomFirst;
  }

  /**
   * Immutable cold snapshot of one explicit stack. No resume, restore, or
   * enter operation exists by design (offline clone, never resumes).
   */
  public static final class Snapshot {
    private final Segment[] segments;
    private final FrameStore frameStore;
    private final int totalWords;
    private final int totalRefs;

    private Snapshot(Segment[] segments, int totalWords, int totalRefs) {
      this.segments = segments;
      this.frameStore = new FrameStore();
      this.totalWords = totalWords;
      this.totalRefs = totalRefs;
    }

    /**
     * Decoded frames, bottom-first, materialized once from the immutable
     * segments on first access. Every Snapshot field stays final (the
     * laziness lives in the separate {@link FrameStore} holder).
     */
    private Frame[] framesBottom() {
      Frame[] f = frameStore.bottomFirst;
      if (f == null) {
        synchronized (frameStore) {
          f = frameStore.bottomFirst;
          if (f == null) {
            try {
              f = decodeFrames(segments);
            } catch (CloneFailedException e) {
              throw new IllegalStateException("validated snapshot no longer decodes", e);
            }
            frameStore.bottomFirst = f;
          }
        }
      }
      return f;
    }

    /** Cloned segments, bottom-first. */
    public int segmentCount() {
      return segments.length;
    }

    /** Cloned segment {@code i}, bottom-first. */
    public Segment segment(int i) {
      return segments[i];
    }

    /** Decoded frames, bottom-first (underflow links included in order). */
    public List<Frame> framesBottomFirst() {
      return List.of(framesBottom());
    }

    /** Decoded frames, top-first (underflow links included in order). */
    public List<Frame> framesTopFirst() {
      Frame[] frames = framesBottom();
      ArrayList<Frame> out = new ArrayList<>(frames.length);
      for (int i = frames.length - 1; i >= 0; i--) {
        out.add(frames[i]);
      }
      return List.copyOf(out);
    }

    /** Total live word slots cloned (payload only, no capacity). */
    public int totalWords() {
      return totalWords;
    }

    /** Total live reference slots cloned (payload plus Info slots, no capacity). */
    public int totalRefs() {
      return totalRefs;
    }
  }

  /**
   * Clones the owner's live explicit stack. Read-only on the owner.
   *
   * @param owner live fiber captured at a materialized safe point
   * @return immutable cold snapshot
   */
  public static Snapshot snapshot(Fiber owner) throws CloneFailedException {
    return snapshot(owner, Integer.MAX_VALUE);
  }

  /**
   * Bounded clone. At most {@code maxSlots} live slots (words plus refs, Info
   * slots included) are copied; exceeding the budget fails clean with
   * {@link FailReason#ALLOC_FAILED} and never mutates the owner.
   */
  public static Snapshot snapshot(Fiber owner, int maxSlots) throws CloneFailedException {
    if (owner == null) {
      throw new CloneFailedException(FailReason.CORRUPT_EXTENT, "null owner");
    }
    if (maxSlots < 0) {
      throw new CloneFailedException(FailReason.ALLOC_FAILED, "negative budget");
    }
    if (owner.isTopSegmentOnly()) {
      Snapshot fast = tryFastSingleSegment(owner, maxSlots);
      if (fast != null) {
        return fast;
      }
    }
    return translateOom(() -> capture(owner, maxSlots));
  }

  /** Shared empty lanes for zero-live-slot segments on the fast path. Never mutated. */
  private static final long[] EMPTY_WORDS = new long[0];

  /** Shared empty lanes for zero-live-slot segments on the fast path. Never mutated. */
  private static final Object[] EMPTY_REFS = new Object[0];

  /**
   * Single-segment fast path: validates with int-only locals, then copies
   * only the live slice ({@link Arrays#copyOf}) into one new Segment plus one
   * new Snapshot. No FiberView, lambda, ArrayList, or IdentityHashMap is
   * allocated; the one {@link Fiber.StackView} comes from the frozen
   * {@link Fiber#exportForClone} seam (Fiber itself is owned by another track
   * and cannot grow a zero-alloc lane here). Frame decoding stays lazy.
   *
   * @return the snapshot, or null when the stack is not single-segment (the
   *     caller falls back to {@link #capture}, which reproduces the exact
   *     slow-path contracts for linked stacks).
   */
  private static Snapshot tryFastSingleSegment(Fiber owner, int maxSlots)
      throws CloneFailedException {
    try {
      Fiber.StackView v = owner.exportForClone();
      if (v.ws == null || v.rs == null) {
        throw new CloneFailedException(FailReason.CORRUPT_EXTENT, "null owner lanes");
      }
      if (v.wsp < 0 || v.wsp > v.ws.length || v.rsp < 0 || v.rsp > v.rs.length) {
        throw failOwnerExtents(v.wsp, v.ws.length, v.rsp, v.rs.length);
      }
      if (v.committedW != 0 || v.committedR != 0 || baseIsUnderflow(v.rs, v.rsp)) {
        return null;
      }
      if ((long) v.wsp + v.rsp > maxSlots) {
        throw failSlotBudget(maxSlots);
      }
      validateSegmentFrames(v.ws, v.rs, v.wsp, v.rsp);
      long[] wCopy = v.wsp == 0 ? EMPTY_WORDS : Arrays.copyOf(v.ws, v.wsp);
      Object[] rCopy = v.rsp == 0 ? EMPTY_REFS : Arrays.copyOf(v.rs, v.rsp);
      return new Snapshot(new Segment[] {new Segment(wCopy, rCopy, null)}, v.wsp, v.rsp);
    } catch (OutOfMemoryError oom) {
      throw outOfMemoryFault();
    }
  }

  /**
   * Cold failure constructors for the fast single-segment path and the zero-allocation
   * frame validator below. Hot methods stay free of string concatenation and
   * exception-construction sites; only the failure detail assembly lives here.
   * See Note [B3 Stack-Continuation Inline Budget] in {@link StackCapture}.
   */
  private static CloneFailedException failOwnerExtents(int wsp, int wsLen, int rsp, int rsLen) {
    return new CloneFailedException(
        FailReason.CORRUPT_EXTENT,
        "owner wsp=" + wsp + "/" + wsLen + " rsp=" + rsp + "/" + rsLen);
  }

  private static CloneFailedException failSlotBudget(int maxSlots) {
    return new CloneFailedException(FailReason.ALLOC_FAILED, "slot budget " + maxSlots);
  }

  private static CloneFailedException failNonInfoTop(int r) {
    return new CloneFailedException(FailReason.CORRUPT_EXTENT, "non-Info frame top at " + (r - 1));
  }

  private static CloneFailedException failNegativeExtents(String name) {
    return new CloneFailedException(
        FailReason.CORRUPT_EXTENT, "negative extents " + name);
  }

  private static CloneFailedException failFrameNeeds(String name, int wn, int rn, int w, int r) {
    return new CloneFailedException(
        FailReason.CORRUPT_EXTENT,
        "frame " + name + " needs " + wn + "w/" + rn + "r, has " + w + "w/" + r + "r");
  }

  private static CloneFailedException failDanglingWords(int w) {
    return new CloneFailedException(FailReason.CORRUPT_EXTENT, "dangling word slots: " + w);
  }

  private static CloneFailedException failOwnerViewExtents(int wsp, int wsLen, int rsp, int rsLen) {
    return new CloneFailedException(
        FailReason.CORRUPT_EXTENT, "owner wsp=" + wsp + "/" + wsLen + " rsp=" + rsp + "/" + rsLen);
  }

  /** Capture body: every allocation below runs under {@link #translateOom}. */
  private static Snapshot capture(Fiber owner, int maxSlots) throws CloneFailedException {
    FiberView tip = FiberView.read(owner);
    tip.checkExtents();

    // Walk tip-first, mirroring cloneStack: copy every chunk, then rewire
    // underflow links to the cloned chunks.
    ArrayList<RawSegment> raw = new ArrayList<>();
    IdentityHashMap<Object, Boolean> seenArrays = new IdentityHashMap<>();
    IdentityHashMap<Fiber.SavedSegment, Boolean> seenLinks = new IdentityHashMap<>();
    long[] words = tip.ws;
    Object[] refs = tip.rs;
    int wsp = tip.wsp;
    int rsp = tip.rsp;
    long copied = 0;
    int sumW = 0;
    int sumR = 0;
    while (true) {
      if (raw.size() >= MAX_SEGMENTS) {
        throw new CloneFailedException(FailReason.ALLOC_FAILED, "segment cap");
      }
      if (words == null || refs == null) {
        throw new CloneFailedException(FailReason.CORRUPT_EXTENT, "null lanes");
      }
      if (wsp < 0 || wsp > words.length || rsp < 0 || rsp > refs.length) {
        throw new CloneFailedException(
            FailReason.CORRUPT_EXTENT, "wsp=" + wsp + "/" + words.length + " rsp=" + rsp + "/" + refs.length);
      }
      if (seenArrays.put(refs, Boolean.TRUE) != null || seenArrays.put(words, Boolean.TRUE) != null) {
        throw new CloneFailedException(FailReason.CYCLIC_LINK, "segment arrays revisited");
      }
      copied += (long) wsp + rsp;
      if (copied > maxSlots) {
        throw new CloneFailedException(FailReason.ALLOC_FAILED, "slot budget " + maxSlots);
      }
      sumW += wsp;
      sumR += rsp;
      List<RawFrame> frames = walkFrames(words, refs, wsp, rsp);
      RawSegment seg = new RawSegment(words, refs, wsp, rsp, frames);
      raw.add(seg);
      // Base link has the canonical spill layout: slot 0 SavedSegment, slot 1 UNDERFLOW.
      if (rsp >= 2 && refs[rsp - 1] instanceof Info && baseIsUnderflow(refs, rsp)) {
        Object slot = refs[0];
        if (!(slot instanceof Fiber.SavedSegment prev)) {
          throw new CloneFailedException(FailReason.MALFORMED_LINK, "underflow without SavedSegment");
        }
        if (seenLinks.put(prev, Boolean.TRUE) != null) {
          throw new CloneFailedException(FailReason.CYCLIC_LINK, "SavedSegment revisited");
        }
        if (prev.ws == null || prev.rs == null) {
          throw new CloneFailedException(FailReason.MALFORMED_LINK, "saved null lanes");
        }
        words = prev.ws;
        refs = prev.rs;
        wsp = prev.wsp;
        rsp = prev.rsp;
        continue;
      }
      break;
    }
    if (sumW != tip.committedW + tip.wsp || sumR != tip.committedR + tip.rsp) {
      throw new CloneFailedException(
          FailReason.CORRUPT_EXTENT,
          "segment sum w=" + sumW + "/r=" + sumR + " vs owner "
              + (tip.committedW + tip.wsp) + "/" + (tip.committedR + tip.rsp));
    }

    // Publish bottom-first with underflow links rewired to cloned chunks.
    // Only the live extent is copied; stale capacity above the pointers is
    // excluded so it cannot become a semantic root. Frame decoding stays
    // lazy (see Snapshot#framesBottom): the publish pass copies lanes only,
    // never per-frame payloads a second time.
    Segment[] segments = new Segment[raw.size()];
    Segment child = null;
    // Raw list is tip-first; publish bottom-first (raw index size-1 is the bottom).
    for (int r = raw.size() - 1, s = 0; r >= 0; r--, s++) {
      RawSegment seg = raw.get(r);
      long[] wCopy = new long[seg.wsp];
      System.arraycopy(seg.words, 0, wCopy, 0, seg.wsp);
      Object[] rCopy = new Object[seg.rsp];
      System.arraycopy(seg.refs, 0, rCopy, 0, seg.rsp);
      Segment built;
      if (seg.hasBaseLink) {
        if (child == null) {
          throw new CloneFailedException(FailReason.MALFORMED_LINK, "link without cloned child");
        }
        rCopy[0] = child;
        built = new Segment(wCopy, rCopy, child);
      } else {
        built = new Segment(wCopy, rCopy, null);
      }
      segments[s] = built;
      child = built;
    }
    return new Snapshot(segments, sumW, sumR);
  }

  /**
   * Decodes frames bottom-first across immutable cloned segments (segment 0
   * first, frames within a segment bottom-first), matching the previous eager
   * publish order. The per-frame payload arrays come straight from the walk,
   * so no second copy is made. Underflow link frames carry an empty payload
   * with the rewired cloned child as their target. Materializes the lazy
   * frame view exactly once per snapshot.
   */
  private static Frame[] decodeFrames(Segment[] segments) throws CloneFailedException {
    ArrayList<Frame> out = new ArrayList<>();
    // B3: hoist the canonical underflow singleton out of the per-frame
    // decode so the loop compares references with no repeated static
    // loads (same identity, same accepted/rejected language).
    // See Note [B3 RTS Stack-Ops Inline Budget] in StackOverflowReportOps.
    Info underflow = UnderflowFrame.frame();
    for (int s = 0; s < segments.length; s++) {
      Segment seg = segments[s];
      List<RawFrame> topFirst =
          walkFrames(seg.wordsInternal(), seg.refsInternal(), seg.wordCount(), seg.refCount());
      for (int i = topFirst.size() - 1; i >= 0; i--) {
        RawFrame rf = topFirst.get(i);
        Object[] fr;
        Segment target = null;
        if (rf.info == underflow) {
          fr = new Object[0];
          target = seg.child();
        } else {
          fr = rf.refs;
        }
        out.add(new Frame(rf.info, rf.words, fr, s, target));
      }
    }
    return out.toArray(new Frame[0]);
  }

  private static boolean baseIsUnderflow(Object[] refs, int rsp) {
    return rsp >= 2 && refs[1] == UnderflowFrame.frame() && refs[0] instanceof Fiber.SavedSegment;
  }

  /** One walked frame over live storage (copies happen at publish). */
  private static final class RawFrame {
    final Info info;
    final long[] words;
    final Object[] refs;

    RawFrame(Info info, long[] words, Object[] refs) {
      this.info = info;
      this.words = words;
      this.refs = refs;
    }
  }

  private static final class RawSegment {
    final long[] words;
    final Object[] refs;
    final int wsp;
    final int rsp;
    final List<RawFrame> frames;
    final boolean hasBaseLink;

    RawSegment(long[] words, Object[] refs, int wsp, int rsp, List<RawFrame> frames) {
      this.words = words;
      this.refs = refs;
      this.wsp = wsp;
      this.rsp = rsp;
      this.frames = frames;
      this.hasBaseLink = baseIsUnderflow(refs, rsp);
    }
  }

  /**
   * Zero-allocation validation of one segment's frames, enforcing exactly the
   * checks {@link #walkFrames} enforces, with pure int locals and no frame or
   * payload allocation. Stale slots above the pointers are never read. Any
   * malformed shape fails clean; the stack summary's permissive stop is not a
   * clone ABI.
   */
  static void validateSegmentFrames(long[] words, Object[] refs, int wsp, int rsp)
      throws CloneFailedException {
    int w = wsp;
    int r = rsp;
    // B3: hoist the canonical underflow singleton out of the per-frame
    // validation (see {@link #decodeFrames}).
    Info underflowFrame = UnderflowFrame.frame();
    while (r > 0) {
      Object top = refs[r - 1];
      if (!(top instanceof Info info) || info.code == null) {
        throw failNonInfoTop(r);
      }
      if (info.wordSlots < 0 || info.refSlots < 0) {
        throw failNegativeExtents(info.name);
      }
      r--;
      if (r < info.refSlots || w < info.wordSlots) {
        throw failFrameNeeds(info.name, info.wordSlots, info.refSlots, w, r);
      }
      boolean underflow = info == underflowFrame;
      if (underflow) {
        if (r - info.refSlots != 0) {
          throw new CloneFailedException(FailReason.MALFORMED_LINK, "underflow mid-segment");
        }
        // Live links hold the SavedSegment; cloned links hold the rewired
        // cloned child segment (publish rewires slot 0), so the lazy decode
        // over immutable snapshots must accept both representations.
        Object link = refs[r - info.refSlots];
        if (!(link instanceof Fiber.SavedSegment) && !(link instanceof Segment)) {
          throw new CloneFailedException(FailReason.MALFORMED_LINK, "underflow slot is not a link");
        }
      }
      r -= info.refSlots;
      w -= info.wordSlots;
    }
    if (w != 0) {
      throw failDanglingWords(w);
    }
  }

  /**
   * Validates and decodes one segment's frames top-first. Validation is
   * exactly {@link #validateSegmentFrames}; the decode pass itself cannot
   * fail after it.
   */
  private static List<RawFrame> walkFrames(long[] words, Object[] refs, int wsp, int rsp)
      throws CloneFailedException {
    validateSegmentFrames(words, refs, wsp, rsp);
    ArrayList<RawFrame> out = new ArrayList<>();
    int w = wsp;
    int r = rsp;
    while (r > 0) {
      Info info = (Info) refs[r - 1];
      r--;
      long[] fw = new long[info.wordSlots];
      System.arraycopy(words, w - info.wordSlots, fw, 0, info.wordSlots);
      Object[] fr = new Object[info.refSlots];
      System.arraycopy(refs, r - info.refSlots, fr, 0, info.refSlots);
      out.add(new RawFrame(info, fw, fr));
      r -= info.refSlots;
      w -= info.wordSlots;
    }
    return out;
  }

  /**
   * Read-only view of the owner's stack fields, via
   * {@link Fiber#exportForClone()}. No reflection, no writes; SavedSegment
   * fields are package-visible and read directly.
   */
  private static final class FiberView {
    final long[] ws;
    final Object[] rs;
    final int wsp;
    final int rsp;
    final int committedW;
    final int committedR;

    private FiberView(long[] ws, Object[] rs, int wsp, int rsp, int committedW, int committedR) {
      this.ws = ws;
      this.rs = rs;
      this.wsp = wsp;
      this.rsp = rsp;
      this.committedW = committedW;
      this.committedR = committedR;
    }

    static FiberView read(Fiber owner) {
      Fiber.StackView v = owner.exportForClone();
      return new FiberView(v.ws, v.rs, v.wsp, v.rsp, v.committedW, v.committedR);
    }

    void checkExtents() throws CloneFailedException {
      if (ws == null || rs == null) {
        throw new CloneFailedException(FailReason.CORRUPT_EXTENT, "null owner lanes");
      }
      if (wsp < 0 || wsp > ws.length || rsp < 0 || rsp > rs.length) {
        throw failOwnerViewExtents(wsp, ws.length, rsp, rs.length);
      }
      if (committedW < 0 || committedR < 0) {
        throw new CloneFailedException(FailReason.CORRUPT_EXTENT, "negative committed extent");
      }
    }
  }
}
