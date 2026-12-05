// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.util.Objects;

/** Deterministic explicit-stack summary. Two walks of the same frames compare equal. */
public final class StackCapture {
  private StackCapture() {}

  public static String format(Fiber f) {
    return f.stackSummary();
  }

  /**
   * W15-3: an O(1)-space prompt-boundary sub-segment descriptor. Words and
   * refs use exactly the {@link ContinuationCapture} flat-slice accounting
   * (one word slot per word, one slot per frame Info plus one per reference
   * slot), so a segment above a prompt predicts the capture extents without
   * copying anything.
   */
  public record Segment(int words, int refs, int frames) {}

  // Note [B3 Stack-Continuation Inline Budget]
  // ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
  // B3 keeps the hot prompt-boundary walk ({@link #topSegmentAbove}) under
  // the 325B HotSpot FreqInlineSize budget so the prompt/continuation fast
  // paths inline at every call site (verified from real `.class` bytes by
  // `PerfStackContB3Check`). The walk itself stays a single tight loop with
  // int/long locals and zero allocation on every path; every failure arm
  // (corrupt geometry, malformed prompts, barriers, administrative payload,
  // range overflow, missing prompts) is outlined into the cold `fail*`,
  // `topFrame`, `promptHit`, `checkReturnBarrier` and `checkPayloadClear`
  // helpers below. The helpers enforce exactly the pre-B3 checks in exactly
  // the pre-B3 order with byte-identical messages, so outlining changes
  // only code layout, never the accepted/rejected language. The same
  // discipline applies to the `StackClone` fast single-segment path and the
  // `ContinuationOps` fault arms: hot methods hold no string-concat or
  // exception-construction sites; cold helpers own them.

  /**
   * W15-3: measure the top-segment frames above the matching prompt without
   * copying them. Read-only: the live stack is untouched. Throws
   * {@link IllegalArgumentException} with the same reason a
   * {@link ContinuationCapture} capture would be rejected (no matching
   * prompt, a capture barrier such as {@code ThunkUpdate} or {@code STOP},
   * an administrative payload, or a segment link below the top segment,
   * which a zero-copy sub-segment cannot span).
   *
   * <p>See Note [B3 Stack-Continuation Inline Budget]: the loop below is
   * the hot shape (single pass, no allocation); every failure arm is cold.
   */
  public static Segment topSegmentAbove(Fiber f, PromptTag tag) {
    Objects.requireNonNull(f, "segment fiber");
    Objects.requireNonNull(tag, "segment prompt");
    Fiber.StackView view = f.exportForClone();
    long[] ws = view.ws;
    Object[] rs = view.rs;
    int w = view.wsp;
    int r = view.rsp;
    if (ws == null || rs == null || w < 0 || w > ws.length || r < 0 || r > rs.length) {
      throw failCorruptSegment();
    }
    // B3: hoist the two canonical singletons out of the per-frame walk so
    // the loop compares references with no repeated static loads (same
    // identities, same accepted/rejected language).
    // See Note [B3 RTS Stack-Ops Inline Budget] in StackOverflowReportOps.
    Info underflow = UnderflowFrame.frame();
    Info prompt = PromptFrame.frame();
    long totalW = 0;
    long totalR = 0;
    int frames = 0;
    while (r > 0) {
      Info info = topFrame(rs, r, w);
      if (info == underflow) {
        throw failSegmentLink();
      }
      if (info == prompt) {
        Segment hit = promptHit(rs, r, tag, totalW, totalR, frames);
        if (hit != null) {
          return hit;
        }
      } else {
        checkReturnBarrier(info);
      }
      checkPayloadClear(rs, r - 1 - info.refSlots, r - 1);
      totalW += info.wordSlots;
      totalR += 1L + info.refSlots;
      if (totalW > Integer.MAX_VALUE || totalR > Integer.MAX_VALUE) {
        throw failGeometryRange();
      }
      frames++;
      w = w - info.wordSlots;
      r = r - 1 - info.refSlots;
    }
    throw failNoMatch(w);
  }

  /** W15-3: deterministic one-line summary of {@link #topSegmentAbove}. */
  public static String formatSegment(Fiber f, PromptTag tag) {
    Segment segment = topSegmentAbove(f, tag);
    return "Segment(words=" + segment.words() + ", refs=" + segment.refs()
        + ", frames=" + segment.frames() + ")";
  }

  /**
   * Cold: validate the frame head at the top of the unvisited suffix.
   * Exactly the pre-B3 geometry gate, so the walk rejects the same stacks
   * with the same reason; only the throw site moved out of line.
   */
  private static Info topFrame(Object[] rs, int r, int w) {
    Object top = rs[r - 1];
    if (!(top instanceof Info info) || info.code == null
        || info.wordSlots < 0 || info.refSlots < 0
        || info.wordSlots > w || info.refSlots >= r
        || info.wordArgs < 0 || info.wordArgs > Abi.REGISTER_CAPACITY
        || info.refArgs < 0 || info.refArgs > Abi.REGISTER_CAPACITY) {
      throw failCorruptFrame();
    }
    return info;
  }

  /**
   * Cold: prompt-delimiter gate. Malformed delimiters fail exactly as
   * before; the matching prompt returns its sub-segment extents (which
   * exclude the delimiter itself), and any other prompt yields null so the
   * caller accumulates it as an ordinary frame.
   */
  private static Segment promptHit(
      Object[] rs, int r, PromptTag tag, long totalW, long totalR, int frames) {
    if (r < 2 || !(rs[r - 2] instanceof PromptTag)) {
      throw failMalformedPrompt();
    }
    if (rs[r - 2] == tag) {
      if (totalW > Integer.MAX_VALUE || totalR > Integer.MAX_VALUE) {
        throw failGeometryRange();
      }
      return new Segment((int) totalW, (int) totalR, frames);
    }
    return null;
  }

  /**
   * Cold: capture-barrier and return-point gates, in pre-B3 order. Prompt
   * delimiters never reach the barrier arm from the hot loop (they take the
   * {@link #promptHit} branch), but the gate stays total over every frame
   * kind so direct callers cannot smuggle a barrier through.
   */
  private static void checkReturnBarrier(Info info) {
    if (info.kind == Abi.STOP || info == ThunkUpdate.frame()
        || info == AtomicallyFrame.frame() || info == CatchRetryFrame.frame()
        || info == CatchStmFrame.frame()) {
      throw failBarrier();
    }
    if (info.kind != Abi.RETURN_POINT) {
      throw failNonReturn();
    }
  }

  /**
   * Cold: reject administrative references in one frame payload. The pooled
   * bank arrays above the live high-water mark are never visited (the hot
   * loop passes exactly the live slice), so pooled pairs keep their
   * zero-stale-reference post-state.
   */
  private static void checkPayloadClear(Object[] rs, int from, int to) {
    for (int i = from; i < to; i++) {
      Object ref = rs[i];
      if (ref instanceof Fiber.SavedSegment || ref instanceof Fiber || ref instanceof Scheduler) {
        throw failAdminPayload();
      }
    }
  }

  private static IllegalArgumentException failCorruptSegment() {
    return new IllegalArgumentException("corrupt stack segment");
  }

  private static IllegalArgumentException failCorruptFrame() {
    return new IllegalArgumentException("corrupt frame geometry");
  }

  private static IllegalArgumentException failSegmentLink() {
    return new IllegalArgumentException("sub-segment crosses a segment link");
  }

  private static IllegalArgumentException failMalformedPrompt() {
    return new IllegalArgumentException("malformed prompt tag payload");
  }

  private static IllegalArgumentException failGeometryRange() {
    return new IllegalArgumentException("sub-segment geometry exceeds int range");
  }

  private static IllegalArgumentException failBarrier() {
    return new IllegalArgumentException("capture barrier before matching prompt");
  }

  private static IllegalArgumentException failNonReturn() {
    return new IllegalArgumentException("non-return frame in sub-segment");
  }

  private static IllegalArgumentException failAdminPayload() {
    return new IllegalArgumentException("administrative owner/link in frame payload");
  }

  private static IllegalArgumentException failNoMatch(int w) {
    return new IllegalArgumentException(w == 0 ? "no matching prompt" : "dangling stack word payload");
  }
}
