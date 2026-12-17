// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.util.List;

/**
 * Read-only virtual stack walking over a {@link StackClone.Snapshot}.
 *
 * <p>See Note [B3 BCO Decode Inline Budget] in {@link StackDecodeLayout}:
 * the advance below walks the snapshot's cached decode once over a single
 * immutable-list view (no per-step {@code FrameView} wrapper, no repeat
 * chunk-size/boundary traversals) while keeping the exact published banks
 * and refusal language.
 */
public final class StackDecodeWalk {
  private StackDecodeWalk() {}

  /** Virtual allocated chunk words (Word32 zero-extended); this is not native capacity. */
  public static long getStackFields(Object carrier) throws StackClone.CloneFailedException {
    return StackDecodeLayout.fields(carrier);
  }

  /**
   * Exact copied guest reference at a reference-lane word offset. Structural underflow links are
   * exposed only through {@link #getUnderflowFrameNextChunk(Object, long)}.
   */
  public static Object getStackClosure(Object carrier, long offset)
      throws StackClone.CloneFailedException {
    return StackDecodeLayout.closure(carrier, offset);
  }

  /** Exact copied primitive word at a virtual word offset. */
  public static long getWord(Object carrier, long offset)
      throws StackClone.CloneFailedException {
    return StackDecodeLayout.word(carrier, offset);
  }

  /** The cloned lower-chunk cursor named by an underflow frame. */
  public static Object getUnderflowFrameNextChunk(Object carrier, long offset)
      throws StackClone.CloneFailedException {
    StackDecodeCursor next = StackDecodeLayout.nextChunk(carrier, offset);
    return next;
  }

  /** Advances to the following frame or follows a cloned underflow link. */
  public static void advanceStackFrameLocation(Fiber result, Object carrier, long offset)
      throws StackClone.CloneFailedException {
    if (result == null) {
      throw failNullResult();
    }
    // W313: refuse short/unmounted result lanes before the walk publishes
    // any bank (never r[0]/w[0] stores followed by a raw AIOOBE on w[1]).
    if (result.r == null || result.r.length < 1 || result.w == null || result.w.length < 2) {
      throw failShortLanes();
    }
    StackDecodeCursor cursor = StackDecodeCursor.resolve(carrier);
    if (offset < 0) {
      throw failNegativeOffset();
    }
    // One pass over a single decode view: locate the frame opening at
    // {@code offset}, sum the chunk size, and require a frame boundary at
    // the next start, in the same top-down order (and with the same fault
    // language) as the three fused traversals did before.
    List<StackClone.Frame> frames = cursor.snapshot().framesBottomFirst();
    int segment = cursor.segmentIndex();
    long start = 0;
    StackClone.Frame at = null;
    long after = 0;
    boolean boundary = false;
    for (int i = frames.size() - 1; i >= 0; i--) {
      StackClone.Frame frame = frames.get(i);
      if (frame.segmentIndex() != segment) {
        continue;
      }
      long size = StackDecodeLayout.frameWords(frame);
      if (at == null && start == offset) {
        at = frame;
        after = StackDecodeLayout.checkedAdd(offset, size, "frame offset overflow");
      } else if (at != null && start == after) {
        boundary = true;
      }
      start = StackDecodeLayout.checkedAdd(start, size, "frame offset overflow");
    }
    if (at == null) {
      throw failNotStart();
    }
    long chunkSize = start;
    if (chunkSize > 0xffff_ffffL) {
      throw failChunkTooBig();
    }
    finishAdvance(result, carrier, cursor, at, after, chunkSize, boundary);
  }

  /**
   * Cold tail of the advance above (terminal/underflow/boundary decision
   * plus bank publication): runs once per step with the located frame, so
   * the hot walk above stays well inside the inline budget.
   */
  private static void finishAdvance(Fiber result, Object carrier, StackDecodeCursor cursor,
      StackClone.Frame at, long after, long chunkSize, boolean boundary)
      throws StackClone.CloneFailedException {
    Object nextCarrier = carrier;
    long nextOffset = after;
    long hasNext = 1;
    if (after == chunkSize) {
      if (at.info() == UnderflowFrame.frame()) {
        if (!at.isUnderflowLink()) {
          throw failNotLinkedUnderflow();
        }
        // Same target the old re-resolving nextChunk lane validated.
        nextCarrier = StackDecodeLayout.cursorForChild(cursor, at.linkTarget());
        nextOffset = 0;
      } else if (at.info() != null && at.info().kind == Abi.STOP) {
        nextCarrier = null;
        nextOffset = 0;
        hasNext = 0;
      } else {
        throw failDanglingEnd();
      }
    } else if (after > chunkSize) {
      throw failExceedsChunk();
    } else if (!boundary) {
      throw failNotStart();
    }
    result.r[0] = nextCarrier;
    result.w[0] = nextOffset;
    result.w[1] = hasNext;
  }

  /** Cold fault constructors for the advance above: identical diagnostics, outlined. */
  private static StackClone.CloneFailedException failNullResult() {
    return StackDecodeCursor.fault("null result fiber");
  }

  private static StackClone.CloneFailedException failShortLanes() {
    return StackDecodeCursor.fault("result fiber lanes too short");
  }

  private static StackClone.CloneFailedException failNegativeOffset() {
    return StackDecodeCursor.fault("negative frame offset");
  }

  private static StackClone.CloneFailedException failNotStart() {
    return StackDecodeCursor.fault("offset is not a frame start in this chunk");
  }

  private static StackClone.CloneFailedException failChunkTooBig() {
    return StackDecodeCursor.fault("virtual chunk size exceeds Word32");
  }

  private static StackClone.CloneFailedException failNotLinkedUnderflow() {
    return StackDecodeCursor.fault("frame is not a linked underflow");
  }

  private static StackClone.CloneFailedException failDanglingEnd() {
    return StackDecodeCursor.fault("chunk ends without terminal underflow frame");
  }

  private static StackClone.CloneFailedException failExceedsChunk() {
    return StackDecodeCursor.fault("frame exceeds virtual chunk");
  }
}
