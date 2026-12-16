// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.lang.invoke.MethodHandles;
import java.lang.invoke.VarHandle;
import java.util.ArrayList;
import java.util.Arrays;
import java.util.IdentityHashMap;
import java.util.Objects;
import java.util.concurrent.atomic.AtomicLong;
import java.util.function.Consumer;

/**
 * Immutable reusable continuation payload, not an ApStack or a live stack view.
 *
 * <p>Private arrays own copies of only the frames above a matching prompt.
 * Descriptor and guest payload identities are shared; structural segment links
 * are flattened. No owner Fiber, scheduler, live segment, matching prompt or
 * unrelated outer frame is stored. Main must adopt exact saved-reference
 * tracing before this unregistered preparation can become a production value.
 *
 * <p>W11-4: when the matching prompt sits in the active top segment, the
 * capture uses a contiguous flat-slice representation ({@code wsSlice} plus
 * {@code rsSlice}, exactly two allocations) with no per-frame objects. The
 * multi-segment {@code Frame[]} path is retained as the underflow fallback.
 *
 * <p>W15-3: prompt-segmented copy-on-write sub-segments. A flat slice is
 * proven {@link #isPureFramesOnly() pure} at capture time: the capture scan
 * rejects every mutable or structural frame ({@code ThunkUpdate},
 * {@code AtomicallyFrame}, {@code CatchRetryFrame}, {@code CatchStmFrame},
 * {@code STOP}, non-{@code RETURN_POINT} kinds, segment links) before it can
 * enter the slice, so the only resident frames are pure {@code RETURN_POINT}
 * frames ({@code ApplyFrame}, {@code MaskFrame}, {@code CatchFrame},
 * {@code PromptFrame}, compiled code frames). A pure slice carries a linear
 * one-shot claim ({@code consumed} {@code 0 -> 1} via {@link VarHandle}):
 * the first resumption splices the immutable backing slices straight onto
 * the target fiber with one bulk copy per lane and zero intermediate object
 * cloning; every later (multi-shot) resumption copy-on-writes, cloning both
 * slices so the retained backing stays bit-identical. Capture buffers come
 * from a one-slot carrier-local exact-size pool; {@link #tryRecycle} returns
 * a linearly consumed capture's buffers to the pool (owner-local quiescence
 * required; a recycled capture faults loudly on any later restore instead of
 * resuming garbage). Full bank adoption without any copy would need a
 * dedicated {@code Fiber} seam and stays out of scope: the linear path is one
 * {@code System.arraycopy} per lane, which is the minimum the current
 * {@code Fiber} API admits.
 *
 * <p>Slice 3 causal contract (S5): a captured slice provably never holds a
 * live {@code ThunkUpdate} frame — the capture scan rejects {@code
 * ThunkUpdate} (and other mutable/structural frames) above the matching
 * prompt, so a captured slice carries zero causal entries and {@code
 * frameRsp} monotonicity has nothing to rebase. Outer entries below the
 * prompt stay on the fiber untouched: detach drops only slots above the
 * prompt and truncates causal state to the new top (never touching entries
 * at or below it). Restore re-attaches causal edges for any update frames
 * in the replayed slice via {@code Fiber.attachCausalForRestoredSlice}
 * (bottom-up, strictly increasing {@code frameRsp}); pure slices no-op
 * there exactly. Rejection preserves the full outer causal stack —
 * {@code captureBarrierAboveUpdates} in {@code
 * WaveCasSlice3CausalJfrCheck} pins that behavior.
 */
public final class ContinuationCapture {
  // See Note [B3 Compact-Comb-Continuation Hot-Path Budget] in
  // CompactBlockOps: the per-capture/resume entries (tryFlatTopSlice,
  // detachFlat, restore) stay under the 325B C2 inline budget with zero
  // hot string concatenation; the slice materialization, per-frame
  // validation gates, and the legacy multi-frame restore path live out
  // of line below. The multi-segment prepare fallback stays untouched.
  /** A target guard, not a portable native result for an invalid capture. */
  static final class Rejected extends Exception {
    private static final long serialVersionUID = 1L;

    Rejected(String reason) {
      super(reason);
    }
  }

  /** Arrays are freshly allocated by prepare and never exposed or mutated. */
  private static final class Frame {
    private final Info info;
    private final long[] words;
    private final Object[] refs;

    Frame(Info info, long[] words, Object[] refs) {
      this.info = info;
      this.words = words;
      this.refs = refs;
    }
  }

  private static final long[] EMPTY_WORDS = new long[0];
  private static final Object[] EMPTY_REFS = new Object[0];

  /**
   * W15-3 linear one-shot claim: {@code 0} while no resumption has happened,
   * {@code 1} once the linear fast path (or any legacy restore) has been
   * claimed. Updated only by {@link VarHandle} {@code compareAndExchange},
   * so two racing first resumptions deterministically split into one linear
   * winner and copy-on-write losers.
   */
  private volatile int consumed;
  /**
   * W15-3 pool lifecycle: {@code 0} while the backing slices are live,
   * {@code 1} once {@link #tryRecycle} has handed them to the slice pool.
   * A recycled capture never resumes again: {@link #restore} faults loudly.
   */
  private volatile int recycled;

  private static final VarHandle CONSUMED;
  private static final VarHandle RECYCLED;

  static {
    try {
      MethodHandles.Lookup lookup = MethodHandles.lookup();
      CONSUMED = lookup.findVarHandle(ContinuationCapture.class, "consumed", int.class);
      RECYCLED = lookup.findVarHandle(ContinuationCapture.class, "recycled", int.class);
    } catch (ReflectiveOperationException e) {
      throw new ExceptionInInitializerError(e);
    }
  }

  /**
   * W15-3 one-slot carrier-local slice handoff. The {@code eff/*} state loops
   * alternate capture and linear resume at a fixed handler depth, so the
   * slice sizes repeat exactly; an exact-size-only cache turns the steady
   * state into zero allocations per transition. Oversized or mismatched
   * buffers bypass the pool instead of pinning garbage.
   */
  private static final int MAX_POOLED_SLOTS = 512;
  private static final AtomicLong POOL_HITS = new AtomicLong();
  private static final AtomicLong POOL_MISSES = new AtomicLong();

  private static final class SliceSlot {
    long[] ws;
    Object[] rs;
  }

  private static final ThreadLocal<SliceSlot> SLICE_SLOT =
      ThreadLocal.withInitial(SliceSlot::new);

  private static long[] takePooledWords(int need) {
    if (need <= 0 || need > MAX_POOLED_SLOTS) {
      return null;
    }
    SliceSlot slot = SLICE_SLOT.get();
    long[] buf = slot.ws;
    if (buf != null && buf.length == need) {
      slot.ws = null;
      POOL_HITS.incrementAndGet();
      return buf;
    }
    POOL_MISSES.incrementAndGet();
    return null;
  }

  private static Object[] takePooledRefs(int need) {
    if (need <= 0 || need > MAX_POOLED_SLOTS) {
      return null;
    }
    SliceSlot slot = SLICE_SLOT.get();
    Object[] buf = slot.rs;
    if (buf != null && buf.length == need) {
      slot.rs = null;
      POOL_HITS.incrementAndGet();
      return buf;
    }
    POOL_MISSES.incrementAndGet();
    return null;
  }

  private static void offerPooled(long[] ws, Object[] rs) {
    SliceSlot slot = SLICE_SLOT.get();
    if (ws != null && ws.length > 0 && ws.length <= MAX_POOLED_SLOTS && slot.ws == null) {
      slot.ws = ws;
    }
    if (rs != null && rs.length > 0 && rs.length <= MAX_POOLED_SLOTS && slot.rs == null) {
      slot.rs = rs;
    }
  }

  /** W15-3 pool telemetry for the {@code eff/VS}-style benchmark. */
  public static long slicePoolHits() {
    return POOL_HITS.get();
  }

  /** W15-3 pool telemetry for the {@code eff/VS}-style benchmark. */
  public static long slicePoolMisses() {
    return POOL_MISSES.get();
  }

  /** Test-only: drop this carrier's pooled buffers for deterministic deltas. */
  static void clearSlicePoolForTest() {
    SliceSlot slot = SLICE_SLOT.get();
    slot.ws = null;
    slot.rs = null;
  }

  private final Frame[] frames; // null when the flat slice is active; top first otherwise
  private final long[] flatWs; // null unless the flat slice is active; never mutated after capture
  private final Object[] flatRs; // null unless the flat slice is active; nulled only by tryRecycle
  /**
   * W15-3 capture-time proof: true when the slice provably holds no mutable
   * or structural frames (no {@code ThunkUpdate} blackhole-reclaim slots, no
   * atomically/retry barriers, no {@code STOP}, no segment links). Flat
   * slices are always pure: the capture scan rejects every such frame before
   * it can enter. The legacy {@code Frame[]} fallback stays conservative
   * ({@code false}) and always resumes through the copying path.
   */
  private final boolean pureFramesOnly;
  private final int words;
  private final int refs; // includes one Info per frame
  private final int outer; // top-first frame index; -1 means no mask change (legacy path)
  private final int flatOuterOff; // word offset inside flatWs; -1 means no mask change (flat path)
  private final int flatCount; // captured frame count when flat
  private final int expectedWsp; // live depths at prepare when flat; -1 otherwise
  private final int expectedRsp; // live depths at prepare when flat; -1 otherwise
  private final int capturedMask;
  private final int abortMask;

  private ContinuationCapture(Frame[] frames, int words, int refs, int outer,
      int capturedMask, int abortMask) {
    this.frames = frames;
    this.flatWs = null;
    this.flatRs = null;
    this.pureFramesOnly = false; // conservative: the fallback always copies per frame
    this.words = words;
    this.refs = refs;
    this.outer = outer;
    this.flatOuterOff = -1;
    this.flatCount = frames.length;
    this.expectedWsp = -1;
    this.expectedRsp = -1;
    this.capturedMask = capturedMask;
    this.abortMask = abortMask;
  }

  private ContinuationCapture(long[] flatWs, Object[] flatRs, int words, int refs,
      int flatCount, int flatOuterOff, int expectedWsp, int expectedRsp,
      int capturedMask, int abortMask, boolean pureFramesOnly) {
    this.frames = null;
    this.flatWs = flatWs;
    this.flatRs = flatRs;
    this.pureFramesOnly = pureFramesOnly;
    this.words = words;
    this.refs = refs;
    this.outer = -1;
    this.flatOuterOff = flatOuterOff;
    this.flatCount = flatCount;
    this.expectedWsp = expectedWsp;
    this.expectedRsp = expectedRsp;
    this.capturedMask = capturedMask;
    this.abortMask = abortMask;
  }

  /**
   * W15-3 capture-time purity proof for this slice. When true, the slice
   * holds only pure {@code RETURN_POINT} frames and the first resumption may
   * take the linear zero-clone fast path; later resumptions copy-on-write.
   */
  public boolean isPureFramesOnly() {
    return pureFramesOnly;
  }

  /** W15-3: true while no resumption has claimed the linear one-shot path. */
  public boolean isLinearUnconsumed() {
    return consumed == 0;
  }

  /** W15-3: true once {@link #tryRecycle} has handed the slices to the pool. */
  public boolean isRecycled() {
    return recycled != 0;
  }

  /**
   * W15-3: claim the linear one-shot resumption ({@code 0 -> 1}). The winner
   * splices the immutable backing slices directly; every loser (and every
   * later resumption) copy-on-writes. Racy first claims split deterministically.
   */
  boolean tryClaimLinear() {
    return ((int) CONSUMED.compareAndExchange(this, 0, 1)) == 0;
  }

  /**
   * W15-3: return this capture's slice buffers to the carrier-local pool.
   * Only succeeds after the linear one-shot resumption was claimed (so the
   * alternating capture/resume state loops recycle exactly the captures they
   * provably used once) and only once. The reference lane is nulled before
   * pooling so the cache never becomes a semantic heap root
   * ({@code INV-HEAP-002}); a recycled capture faults on any later
   * {@link #restore} instead of resuming pooled garbage.
   *
   * <p>Caller contract: only call when no concurrent or future restore can
   * observe this capture (owner-local quiescence). Multi-shot continuations
   * must never be recycled.
   */
  public boolean tryRecycle() {
    if (((int) CONSUMED.get(this)) != 1
        || ((int) RECYCLED.compareAndExchange(this, 0, 1)) != 0) {
      return false;
    }
    if (frames == null && flatRs != null) {
      Arrays.fill(flatRs, null);
      offerPooled(flatWs, flatRs);
    }
    return true;
  }

  /** True when this capture uses the contiguous flat-slice representation. */
  boolean isFlatSlice() {
    return frames == null;
  }

  static boolean validMask(long mask) {
    return mask == Abi.UNMASKED || mask == Abi.MASKED_INTERRUPTIBLE
        || mask == Abi.MASKED_UNINTERRUPTIBLE;
  }

  /** Owner-local read/copy phase; every rejection leaves the live stack alone. */
  static ContinuationCapture prepare(Fiber f, PromptTag tag) throws Rejected {
    Objects.requireNonNull(f, "capture fiber");
    if (tag == null || !validMask(f.mask)) {
      throw new Rejected("invalid tag or masking state");
    }
    // W13-0: attempting the first continuation capture ends no-prompts
    // speculation at a global safepoint (idempotent; conservative on
    // later Rejected outcomes, which are rare and never revalidate).
    RtsSwitchPoints.invalidateNoPrompts();
    Fiber.StackView view = f.exportForClone();
    ContinuationCapture flat = tryFlatTopSlice(view, f.mask, tag);
    if (flat != null) {
      return flat;
    }
    long[] ws = view.ws;
    Object[] rs = view.rs;
    int w = view.wsp;
    int r = view.rsp;
    ArrayList<Frame> found = new ArrayList<>();
    IdentityHashMap<Object[], Boolean> seen = new IdentityHashMap<>();
    long totalW = 0;
    long totalR = 0;
    int outer = -1;
    int outerSavedMask = -1;
    for (;;) {
      if (ws == null || rs == null || w < 0 || w > ws.length || r < 0 || r > rs.length
          || seen.put(rs, Boolean.TRUE) != null) {
        throw new Rejected("corrupt or cyclic stack segment");
      }
      while (r > 0) {
        if (!(rs[r - 1] instanceof Info info) || info.code == null
            || info.wordSlots < 0 || info.refSlots < 0
            || info.wordSlots > w || info.refSlots >= r
            || info.wordArgs < 0 || info.wordArgs > Abi.REGISTER_CAPACITY
            || info.refArgs < 0 || info.refArgs > Abi.REGISTER_CAPACITY) {
          throw new Rejected("corrupt frame geometry");
        }
        if (info == UnderflowFrame.frame()) {
          if (r != 2 || w != 0 || !(rs[0] instanceof Fiber.SavedSegment saved)) {
            throw new Rejected("malformed structural underflow");
          }
          // Read the next live segment only during this call. Neither its
          // arrays nor the SavedSegment become part of the captured payload.
          ws = saved.ws;
          rs = saved.rs;
          w = saved.wsp;
          r = saved.rsp;
          break;
        }
        if (info == PromptFrame.frame()) {
          if (!(rs[r - 2] instanceof PromptTag)) {
            throw new Rejected("malformed prompt tag payload");
          }
          if (rs[r - 2] == tag) {
            return new ContinuationCapture(found.toArray(Frame[]::new), (int) totalW,
                (int) totalR, outer, outer < 0 ? -1 : f.mask, outerSavedMask);
          }
        }
        if (info.kind == Abi.STOP || info == ThunkUpdate.frame()
            || info == AtomicallyFrame.frame() || info == CatchRetryFrame.frame()
            || info == CatchStmFrame.frame()) {
          throw new Rejected("capture barrier before matching prompt");
        }
        // CatchStmFrame is a RETURN_POINT with 3REF; its exact identity above
        // is the CATCH_STM barrier (pinned Continuation.c:95-102). Names are
        // not semantic frame identities. See Note [Non-return frames are
        // capture barriers] below.
        if (info.kind != Abi.RETURN_POINT) {
          throw new Rejected("capture barrier before matching prompt");
        }
        int firstR = r - 1 - info.refSlots;
        int firstW = w - info.wordSlots;
        long[] frameW = Arrays.copyOfRange(ws, firstW, w);
        Object[] frameR = Arrays.copyOfRange(rs, firstR, r - 1);
        for (Object ref : frameR) {
          if (ref instanceof Fiber.SavedSegment || ref instanceof Fiber || ref instanceof Scheduler) {
            throw new Rejected("administrative owner/link in frame payload");
          }
        }
        if (info == MaskFrame.frame()) {
          if (frameW.length != 1 || frameR.length != 0 || !validMask(frameW[0])) {
            throw new Rejected("malformed mask restore frame");
          }
          outer = found.size(); // the last seen mask is the outermost one
          outerSavedMask = (int) frameW[0];
        }
        if (CatchFrame.isFrame(info)) {
          // Exact catch geometry only (all four CatchFrame identities;
          // see catchPayloadOk). The saved word is capture-time storage
          // (retry propagation reads it) — it is NEVER rebased as a
          // MaskFrame: the outer mask bookkeeping above is untouched, so a
          // captured catch keeps adjustsMask() false and restore preserves
          // the word verbatim.
          if (!catchPayloadOk(info, frameW.length == 0 ? 0 : frameW[0], frameR, 0,
              frameR.length)) {
            throw new Rejected("malformed catch frame payload");
          }
        }
        totalW += frameW.length;
        totalR += 1L + frameR.length;
        // The detach commit drops refs plus the matching prompt's two ref
        // slots in one int addition, so the capture margin keeps refs + 2 in
        // int range instead of letting detachTopSlice see a wrapped negative.
        if (totalW > Integer.MAX_VALUE || totalR > (long) Integer.MAX_VALUE - 2) {
          throw new Rejected("captured stack geometry exceeds int range");
        }
        found.add(new Frame(info, frameW, frameR));
        w = firstW;
        r = firstR;
      }
      if (r == 0) {
        throw new Rejected(w == 0 ? "no matching prompt" : "dangling stack word payload");
      }
    }
  }

  /*
   * Note [Non-return frames are capture barriers]
   * ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
   * Native `captureContinuationAndAbort` (Continuation.c) copies only
   * RET_BCO/RET_SMALL/RET_BIG return frames; its default case returns NULL
   * for every other frame, and `stg_control0zh_ll` raises
   * NoMatchingContinuationPrompt on NULL. A well-formed frame here whose
   * kind is not RETURN_POINT (geometry corruption has already been
   * rejected above in both walks) is exactly that default case: the walk
   * cannot copy past it, so no matching prompt is reachable and the
   * rejection must carry the barrier text that PromptTagOps converts into
   * the GHC raise. Reporting a distinct engine fault instead left such
   * stacks at exit 4, invisible to `catch#` (the w296 cont_missing_prompt_err
   * burn-down). STOP, ThunkUpdate, Atomically, CatchRetry and CatchStm
   * frames keep their exact barrier identity above; this note only widens
   * the same verdict to the remaining non-return kinds.
   */

  /**
   * Zero-allocation backward validation over the initial top segment. On a
   * match, copies exactly two slices and returns the flat capture. On a
   * well-formed {@link UnderflowFrame} before any match, returns null so the
   * caller falls back to the multi-segment path. Every other invalid shape
   * throws the same {@link Rejected} the slow path would throw.
   */
  private static ContinuationCapture tryFlatTopSlice(
      Fiber.StackView view, int currentMask, PromptTag tag) throws Rejected {
    long[] ws = view.ws;
    Object[] rs = view.rs;
    int w = view.wsp;
    int r = view.rsp;
    if (ws == null || rs == null || w < 0 || w > ws.length || r < 0 || r > rs.length) {
      throw new Rejected("corrupt or cyclic stack segment");
    }
    long totalW = 0;
    long totalR = 0;
    int frameCount = 0;
    int absOuterW = -1;
    int outerSavedMask = -1;
    while (r > 0) {
      Info info = guardFlatFrame(rs, r, w);
      if (info == UnderflowFrame.frame()) {
        checkFlatUnderflow(rs, r, w);
        return null;
      }
      if (info == PromptFrame.frame()) {
        ContinuationCapture hit = promptFlatHit(view, ws, rs, w, r, tag,
            totalW, totalR, frameCount, absOuterW, outerSavedMask, currentMask);
        if (hit != null) {
          return hit;
        }
      }
      checkFlatBarrier(info);
      int firstR = r - 1 - info.refSlots;
      int firstW = w - info.wordSlots;
      checkFlatPayload(rs, firstR, r);
      if (info == MaskFrame.frame()) {
        outerSavedMask = checkFlatMask(info, ws, firstW);
        absOuterW = firstW; // the last seen mask is the outermost one
      }
      if (CatchFrame.isFrame(info)) {
        checkFlatCatch(info, ws, firstW, rs, firstR);
      }
      totalW += info.wordSlots;
      totalR += 1L + info.refSlots;
      // Same refs + 2 margin as the legacy path above: the flat detach drops
      // the slice plus the prompt's two ref slots in one int addition.
      if (totalW > Integer.MAX_VALUE || totalR > (long) Integer.MAX_VALUE - 2) {
        throw new Rejected("captured stack geometry exceeds int range");
      }
      frameCount++;
      w = firstW;
      r = firstR;
    }
    throw new Rejected(w == 0 ? "no matching prompt" : "dangling stack word payload");
  }

  /**
   * Cold per-frame validation gates for {@link #tryFlatTopSlice} (See Note
   * [B3 Compact-Comb-Continuation Hot-Path Budget]): geometry, barrier,
   * payload, mask/catch, and underflow checks plus the prompt-match
   * materialization all live out of line, so the single-pass walk stays
   * branch-lean with zero string concatenation. Every rejection matches
   * the historical inline arm exactly.
   */
  private static Info guardFlatFrame(Object[] rs, int r, int w) throws Rejected {
    if (!(rs[r - 1] instanceof Info info) || info.code == null
        || info.wordSlots < 0 || info.refSlots < 0
        || info.wordSlots > w || info.refSlots >= r
        || info.wordArgs < 0 || info.wordArgs > Abi.REGISTER_CAPACITY
        || info.refArgs < 0 || info.refArgs > Abi.REGISTER_CAPACITY) {
      throw new Rejected("corrupt frame geometry");
    }
    return info;
  }

  private static void checkFlatUnderflow(Object[] rs, int r, int w) throws Rejected {
    if (r != 2 || w != 0 || !(rs[0] instanceof Fiber.SavedSegment)) {
      throw new Rejected("malformed structural underflow");
    }
  }

  private static ContinuationCapture promptFlatHit(Fiber.StackView view, long[] ws, Object[] rs,
      int w, int r, PromptTag tag, long totalW, long totalR, int frameCount,
      int absOuterW, int outerSavedMask, int currentMask) throws Rejected {
    if (r < 2 || !(rs[r - 2] instanceof PromptTag)) {
      throw new Rejected("malformed prompt tag payload");
    }
    if (rs[r - 2] != tag) {
      return null;
    }
    return finishFlatSlice(view, ws, rs, w, r, totalW, totalR, frameCount,
        absOuterW, outerSavedMask, currentMask);
  }

  private static void checkFlatBarrier(Info info) throws Rejected {
    if (info.kind == Abi.STOP || info == ThunkUpdate.frame()
        || info == AtomicallyFrame.frame() || info == CatchRetryFrame.frame()
        || info == CatchStmFrame.frame()) {
      throw new Rejected("capture barrier before matching prompt");
    }
    // CatchStmFrame is a RETURN_POINT with 3REF; its exact identity above
    // is the CATCH_STM barrier (pinned Continuation.c:95-102). Names are
    // not semantic frame identities. See Note [Non-return frames are
    // capture barriers] in prepare.
    if (info.kind != Abi.RETURN_POINT) {
      throw new Rejected("capture barrier before matching prompt");
    }
  }

  private static void checkFlatPayload(Object[] rs, int firstR, int r) throws Rejected {
    for (int i = firstR; i < r - 1; i++) {
      Object ref = rs[i];
      if (ref instanceof Fiber.SavedSegment || ref instanceof Fiber || ref instanceof Scheduler) {
        throw new Rejected("administrative owner/link in frame payload");
      }
    }
  }

  private static int checkFlatMask(Info info, long[] ws, int firstW) throws Rejected {
    if (info.wordSlots != 1 || info.refSlots != 0 || !validMask(ws[firstW])) {
      throw new Rejected("malformed mask restore frame");
    }
    return (int) ws[firstW];
  }

  private static void checkFlatCatch(Info info, long[] ws, int firstW, Object[] rs, int firstR)
      throws Rejected {
    if (!catchPayloadOk(info, ws[firstW], rs, firstR, info.refSlots)) {
      throw new Rejected("malformed catch frame payload");
    }
  }

  /*
   * All four catch geometries are ordinary RETURN_POINT frames native
   * capture copies verbatim, so the scan must not stop at a well-formed
   * lazy-handler catch below the prompt: direct is 1W1REF (Info handler),
   * compiled is 1W2REF (closure under a trampoline Info), lazy narrow is
   * 1W3REF (c0/c1 captured lanes, null below the lane count, under the
   * handler-entry Info; packed word = savedMask | freeCount<<8), and lazy
   * wide is 3W5REF (packed word0, then w0/w1, c0..c3 with nulls under the
   * handler-entry Info). For the lazy shapes only the packed word's low
   * byte is the saved mask (bits 8+ carry counts / folded nested-mask
   * bits); the word is preserved verbatim on restore either way. Rejecting
   * the lazy shapes read as corruption and left cont_missing_prompt_err
   * (compiled catch# below the unmatched prompt) at FAULT/exit 4 instead
   * of the NoMatchingContinuationPrompt raise (w302).
   */
  private static boolean catchPayloadOk(Info info, long word0, Object[] refs, int off,
      int len) {
    if (info == CatchFrame.frame()) {
      return info.wordSlots == 1 && len == 1 && validMask(word0)
          && refs[off] instanceof Info;
    }
    if (info == CatchFrame.compiledFrame()) {
      return info.wordSlots == 1 && len == 2 && validMask(word0)
          && refs[off] != null && refs[off + 1] instanceof Info;
    }
    if (info == CatchFrame.compiledLazyFrame()) {
      return info.wordSlots == 1 && len == 3 && validMask(word0 & 0xFFL)
          && refs[off + 2] instanceof Info;
    }
    if (info == CatchFrame.compiledLazyWideFrame()) {
      return info.wordSlots == 3 && len == 5 && validMask(word0 & 0xFFL)
          && refs[off + 4] instanceof Info;
    }
    return false;
  }

  /**
   * Outlined slice materialization for {@link #tryFlatTopSlice} (See Note
   * [B3 Compact-Comb-Continuation Hot-Path Budget]): the two pool-take (or
   * allocate) plus bulk-copy lanes run once per successful capture, never
   * in the per-frame walk. Every loop iteration above either rejected a
   * mutable or structural frame or skipped a pure RETURN_POINT frame,
   * which is exactly the pureFramesOnly proof the linear fast path
   * requires.
   */
  private static ContinuationCapture finishFlatSlice(Fiber.StackView view, long[] ws, Object[] rs,
      int wStart, int rStart, long totalW, long totalR, int frameCount,
      int absOuterW, int outerSavedMask, int currentMask) throws Rejected {
    // The outermost mask word must land inside the copied slice: a negative
    // or past-the-end offset would make restore write outside the slice
    // bounds (or throw out of restoreTopSlice), so fail closed here.
    if (absOuterW >= 0
        && ((long) absOuterW - (long) wStart < 0 || (long) absOuterW - (long) wStart >= totalW)) {
      throw new Rejected("captured mask offset outside slice");
    }
    int outerOff = absOuterW < 0 ? -1 : absOuterW - wStart;
    long[] wsSlice;
    if (totalW == 0) {
      wsSlice = EMPTY_WORDS;
    } else {
      wsSlice = takePooledWords((int) totalW);
      if (wsSlice == null) {
        wsSlice = new long[(int) totalW];
      }
      System.arraycopy(ws, wStart, wsSlice, 0, (int) totalW);
    }
    Object[] rsSlice;
    if (totalR == 0) {
      rsSlice = EMPTY_REFS;
    } else {
      rsSlice = takePooledRefs((int) totalR);
      if (rsSlice == null) {
        rsSlice = new Object[(int) totalR];
      }
      System.arraycopy(rs, rStart, rsSlice, 0, (int) totalR);
    }
    return new ContinuationCapture(wsSlice, rsSlice, (int) totalW, (int) totalR,
        frameCount, outerOff, view.wsp, view.rsp,
        outerOff < 0 ? -1 : currentMask, outerSavedMask, true);
  }

  /**
   * Commit only after the capture and its Pap wrapper are fully allocated.
   * No unwind callbacks, mask changes, allocations or dispatcher entries occur.
   * The executing owner must not mutate/yield between prepare and this commit.
   */
  void detach(Fiber f) {
    if (frames == null) {
      detachFlat(f);
      return;
    }
    for (Frame frame : frames) {
      skipLinks(f);
      discard(f, frame.info);
    }
    skipLinks(f);
    discard(f, PromptFrame.frame()); // matching prompt is removed, not copied
  }

  /**
   * Outlined detach/discard refusal (See Note [B3 Compact Cont Inline Budget] in {@link
   * HsHandle}): the five identical owner-changed throw sites in the hot detach path share one
   * cold builder, so `detachFlat`/`discard` pay one call and no message construction per site.
   */
  private static IllegalStateException ownerChanged() {
    return new IllegalStateException("continuation owner changed stack after prepare");
  }

  /** Flat-slice detach: zero-allocation header validation, then one bulk drop. */
  private void detachFlat(Fiber f) {
    Fiber.StackView live = f.exportForClone();
    if (live.wsp != expectedWsp || live.rsp != expectedRsp) {
      throw ownerChanged();
    }
    int liveR = live.rsp;
    int liveW = live.wsp;
    int idx = flatRs.length;
    while (idx > 0) {
      Object headerSlot = flatRs[idx - 1];
      if (!(headerSlot instanceof Info header)) {
        throw ownerChanged();
      }
      if (liveR <= 0 || live.rs[liveR - 1] != header
          || header.refSlots < 0 || header.wordSlots < 0
          || header.refSlots >= liveR || header.wordSlots > liveW) {
        throw ownerChanged();
      }
      liveR = liveR - 1 - header.refSlots;
      liveW = liveW - header.wordSlots;
      idx = idx - 1 - header.refSlots;
    }
    if (liveR != expectedRsp - refs || liveW != expectedWsp - words
        || liveR < 2 || live.rs[liveR - 1] != PromptFrame.frame()) {
      throw ownerChanged();
    }
    // PromptFrame.frame() is 0W, and refSlots + 1 == 2: the matching prompt
    // occupies exactly the two ref slots below the flat slice. The capture
    // margin keeps refs <= Integer.MAX_VALUE - 2, so refs + 2 cannot wrap.
    f.detachTopSlice(expectedWsp, expectedRsp, words, refs + 2);
  }

  private static void skipLinks(Fiber f) {
    while (f.topInfo() == UnderflowFrame.frame()) {
      f.popR();
      Fiber.SavedSegment previous = (Fiber.SavedSegment) f.popR();
      f.restoreSegment(previous);
    }
  }

  private static void discard(Fiber f, Info expected) {
    if (f.topInfo() != expected) {
      throw ownerChanged();
    }
    f.popR();
    for (int i = 0; i < expected.wordSlots; i++) {
      f.popW();
    }
    for (int i = 0; i < expected.refSlots; i++) {
      f.popR();
    }
  }

  /**
   * Reserve the entire geometry once; no captured frame is installed on failure.
   *
   * <p>W15-3: a pure slice whose linear claim wins ({@code 0 -> 1}) splices
   * the immutable backing slices straight onto the fiber — one bulk copy per
   * lane, zero intermediate object cloning. Every other resumption (a lost
   * linear race, or any second resumption of the same capture)
   * copy-on-writes: both lanes are cloned first, so the retained backing
   * stays bit-identical no matter how the resumed stacks are later mutated.
   * A recycled capture faults instead of resuming pooled garbage.
   */
  int restore(Fiber f) {
    if (isRecycled()) {
      return f.fault("continuation slice recycled after linear one-shot");
    }
    if (frames == null) {
      if ((long) f.stackDepthWords() + words > Integer.MAX_VALUE
          || (long) f.stackDepthRefs() + refs > Integer.MAX_VALUE) {
        return f.fault("continuation restore geometry exceeds int range");
      }
      // Fail closed before restoreTopSlice: a null lane or a mask offset at
      // or past the word lane would otherwise escape as a NullPointer or
      // IllegalStateException instead of a target FAULT guard.
      if (flatWs == null || flatRs == null || flatCount < 0
          || flatOuterOff >= flatWs.length) {
        return f.fault("continuation slice has invalid restored bounds");
      }
      int invokerMask = f.mask;
      if (!validMask(invokerMask)) {
        return f.fault("continuation invoker has invalid masking state");
      }
      long[] ws = flatWs;
      Object[] rs = flatRs;
      if (!(pureFramesOnly && tryClaimLinear())) {
        ws = ws.clone();
        rs = rs.clone();
      }
      if (!f.restoreTopSlice(ws, rs, flatCount, flatOuterOff, invokerMask)) {
        return f.reserveFailed();
      }
      return Abi.CONTINUE;
    }
    return restoreLegacy(f);
  }

  /**
   * Outlined legacy multi-frame restore for {@link #restore} (See Note [B3
   * Compact-Comb-Continuation Hot-Path Budget]): the per-frame push loop
   * runs only for pre-flat captures, never in the flat-slice fast path.
   */
  private int restoreLegacy(Fiber f) {
    if ((long) f.stackDepthWords() + words > Integer.MAX_VALUE
        || (long) f.stackDepthRefs() + refs > Integer.MAX_VALUE) {
      return f.fault("continuation restore geometry exceeds int range");
    }
    int invokerMask = f.mask;
    if (!validMask(invokerMask)) {
      return f.fault("continuation invoker has invalid masking state");
    }
    // Legacy fallback: per-frame pushes already copy, but still record the
    // claim so the pool protocol (and tryRecycle) observes every resumption.
    CONSUMED.compareAndExchange(this, 0, 1);
    if (!f.reserve(words, refs)) {
      return f.reserveFailed();
    }
    for (int i = frames.length - 1; i >= 0; i--) {
      Frame frame = frames[i];
      for (int j = 0; j < frame.words.length; j++) {
        f.pushW(i == outer && j == 0 ? invokerMask : frame.words[j]);
      }
      for (Object ref : frame.refs) {
        f.pushR(ref);
      }
      f.pushInfo(frame.info);
      // Slice 3: re-attach the causal edge when a restored frame is a
      // live update (legacy captures never hold one — the capture barrier
      // rejects them — but the hook keeps restore exact if one arrives).
      CausalJfrTelemetry.onFrameRestored(
          f, frame.info, frame.refs.length == 0 ? null : frame.refs[0]);
    }
    return Abi.CONTINUE;
  }

  int frameCount() { return frames == null ? flatCount : frames.length; }
  int wordSlots() { return words; }
  int refSlots() { return refs; }
  boolean adjustsMask() { return frames == null ? flatOuterOff >= 0 : outer >= 0; }
  int maskOnAbort() { return abortMask; }
  int maskOnResume() { return capturedMask; }

  /**
   * Exact saved payload edges for future Main-owned WeakTrace adoption.
   * Providing this walker does not register this class with the semantic heap.
   * Descriptor/code administration follows the existing stack Info contract.
   */
  void forEachSavedReference(Consumer<Object> visit) {
    Objects.requireNonNull(visit, "saved-reference visitor");
    if (isRecycled()) {
      // Pooled buffers were nulled on recycle and may already serve another
      // capture: a recycled capture retains nothing and visits nothing.
      return;
    }
    if (frames == null) {
      int r = flatRs.length;
      while (r > 0) {
        Info header = (Info) flatRs[r - 1];
        int firstR = r - 1 - header.refSlots;
        for (int i = firstR; i < r - 1; i++) {
          visit.accept(flatRs[i]);
        }
        r = firstR;
      }
      return;
    }
    for (Frame frame : frames) {
      for (Object ref : frame.refs) {
        visit.accept(ref);
      }
    }
  }
}
