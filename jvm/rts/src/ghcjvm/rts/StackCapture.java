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

  /**
   * W15-3: measure the top-segment frames above the matching prompt without
   * copying them. Read-only: the live stack is untouched. Throws
   * {@link IllegalArgumentException} with the same reason a
   * {@link ContinuationCapture} capture would be rejected (no matching
   * prompt, a capture barrier such as {@code ThunkUpdate} or {@code STOP},
   * an administrative payload, or a segment link below the top segment,
   * which a zero-copy sub-segment cannot span).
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
      throw new IllegalArgumentException("corrupt stack segment");
    }
    long totalW = 0;
    long totalR = 0;
    int frames = 0;
    while (r > 0) {
      if (!(rs[r - 1] instanceof Info info) || info.code == null
          || info.wordSlots < 0 || info.refSlots < 0
          || info.wordSlots > w || info.refSlots >= r
          || info.wordArgs < 0 || info.wordArgs > Abi.REGISTER_CAPACITY
          || info.refArgs < 0 || info.refArgs > Abi.REGISTER_CAPACITY) {
        throw new IllegalArgumentException("corrupt frame geometry");
      }
      if (info == UnderflowFrame.frame()) {
        throw new IllegalArgumentException("sub-segment crosses a segment link");
      }
      if (info == PromptFrame.frame()) {
        if (r < 2 || !(rs[r - 2] instanceof PromptTag)) {
          throw new IllegalArgumentException("malformed prompt tag payload");
        }
        if (rs[r - 2] == tag) {
          if (totalW > Integer.MAX_VALUE || totalR > Integer.MAX_VALUE) {
            throw new IllegalArgumentException("sub-segment geometry exceeds int range");
          }
          return new Segment((int) totalW, (int) totalR, frames);
        }
      }
      if (info.kind == Abi.STOP || info == ThunkUpdate.frame()
          || info == AtomicallyFrame.frame() || info == CatchRetryFrame.frame()
          || info == CatchStmFrame.frame()) {
        throw new IllegalArgumentException("capture barrier before matching prompt");
      }
      if (info.kind != Abi.RETURN_POINT) {
        throw new IllegalArgumentException("non-return frame in sub-segment");
      }
      for (int i = r - 1 - info.refSlots; i < r - 1; i++) {
        Object ref = rs[i];
        if (ref instanceof Fiber.SavedSegment || ref instanceof Fiber || ref instanceof Scheduler) {
          throw new IllegalArgumentException("administrative owner/link in frame payload");
        }
      }
      totalW += info.wordSlots;
      totalR += 1L + info.refSlots;
      if (totalW > Integer.MAX_VALUE || totalR > Integer.MAX_VALUE) {
        throw new IllegalArgumentException("sub-segment geometry exceeds int range");
      }
      frames++;
      w = w - info.wordSlots;
      r = r - 1 - info.refSlots;
    }
    throw new IllegalArgumentException(w == 0 ? "no matching prompt" : "dangling stack word payload");
  }

  /** W15-3: deterministic one-line summary of {@link #topSegmentAbove}. */
  public static String formatSegment(Fiber f, PromptTag tag) {
    Segment segment = topSegmentAbove(f, tag);
    return "Segment(words=" + segment.words() + ", refs=" + segment.refs()
        + ", frames=" + segment.frames() + ")";
  }
}
