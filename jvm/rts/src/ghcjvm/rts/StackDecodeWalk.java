// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

/**
 * Read-only virtual stack walking over a {@link StackClone.Snapshot}.
 *
 * <p>See Note [B3 BCO Decode Inline Budget] in {@link StackDecodeLayout}:
 * the advance below locates frames through the allocation-free
 * {@code frameRefAt} entry (no {@code FrameView} wrapper per step) while
 * keeping the exact published banks and refusal language.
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
      throw StackDecodeCursor.fault("null result fiber");
    }
    StackDecodeCursor cursor = StackDecodeCursor.resolve(carrier);
    StackClone.Frame at = StackDecodeLayout.frameRefAt(cursor, offset);
    long after = StackDecodeLayout.checkedAdd(
        offset, StackDecodeLayout.frameWords(at), "frame offset overflow");
    long chunkSize = StackDecodeLayout.chunkWords(cursor);
    Object nextCarrier = carrier;
    long nextOffset = after;
    long hasNext = 1;
    if (after == chunkSize) {
      if (at.info() == UnderflowFrame.frame()) {
        StackDecodeCursor next = StackDecodeLayout.nextChunk(cursor, offset);
        if (next == null) {
          nextCarrier = null;
          nextOffset = 0;
          hasNext = 0;
        } else {
          nextCarrier = next;
          nextOffset = 0;
        }
      } else if (at.info().kind == Abi.STOP) {
        nextCarrier = null;
        nextOffset = 0;
        hasNext = 0;
      } else {
        throw StackDecodeCursor.fault("chunk ends without terminal underflow frame");
      }
    } else if (after > chunkSize) {
      throw StackDecodeCursor.fault("frame exceeds virtual chunk");
    } else {
      StackDecodeLayout.frameRefAt(cursor, after); // Require a frame boundary before publishing.
    }
    result.r[0] = nextCarrier;
    result.w[0] = nextOffset;
    result.w[1] = hasNext;
  }
}
