// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

/**
 * Hello-critical composition of the frozen D-STACK first-slice helpers (Goal 0024, W7).
 *
 * <p>The nine entries below are pure delegation with one uniform carrier adaptation and no
 * other logic: no scheduling, polling, capture, caching, or global state. Every fault from a
 * frozen helper propagates as {@link StackClone.CloneFailedException} without remap.
 *
 * <p>Uniform carrier: a {@link StackClone.Snapshot} denotes its top chunk and a
 * {@link StackDecodeCursor} denotes one lower chunk. Walker entries
 * ({@link StackDecodeWalk}, {@link StackDecodeSmallBitmap}) take that carrier directly;
 * image entries ({@link StackDecodeItbl}, {@link StackDecodeBitmapPool}) take the same
 * carrier, which the facade adapts to the addressed {@link StackClone.Segment} before
 * delegating. A bare {@code Segment} is rejected at the facade: walker entries cannot
 * resolve one to a snapshot, and the token flow ({@code advance} /
 * {@code getUnderflowFrameNextChunk}) only ever yields {@code Snapshot} / {@code Cursor} /
 * {@code null}. Tuple entries fill only their specified result banks and publish only
 * after every check succeeds, so a fault leaves all banks unsullied.
 *
 * <p>Out of scope (coordinator remainder): the BCO/RET_FUN getters (#7/#8/#11/#13).
 */
public final class StackDecodeFacade {
  private StackDecodeFacade() {}

  /** Virtual allocated chunk words, zero-extended Word32. */
  public static long getStackFields(Object carrier) throws StackClone.CloneFailedException {
    return StackDecodeWalk.getStackFields(carrier);
  }

  /** Exact copied guest reference at a reference-lane word offset (absolute, in-chunk). */
  public static Object getStackClosure(Object carrier, long offset)
      throws StackClone.CloneFailedException {
    return StackDecodeWalk.getStackClosure(carrier, offset);
  }

  /** Exact copied primitive word at an absolute in-chunk word offset. */
  public static long getWord(Object carrier, long offset) throws StackClone.CloneFailedException {
    return StackDecodeWalk.getWord(carrier, offset);
  }

  /** The cloned lower-chunk cursor named by an underflow frame. */
  public static Object getUnderflowFrameNextChunk(Object carrier, long offset)
      throws StackClone.CloneFailedException {
    return StackDecodeWalk.getUnderflowFrameNextChunk(carrier, offset);
  }

  /**
   * Advances to the following frame or follows a cloned underflow link. Fills only
   * {@code r[0]} (next token), {@code w[0]} (next offset), {@code w[1]} (has-next).
   * In-chunk advance keeps the input token; a terminal underflow yields the cloned-target
   * cursor at 0/1; the bottom yields null/0/0.
   */
  public static void advanceStackFrameLocation(Fiber result, Object carrier, long offset)
      throws StackClone.CloneFailedException {
    StackDecodeWalk.advanceStackFrameLocation(result, carrier, offset);
  }

  /**
   * Unpacked small-bitmap bits and payload size for a frame of at most 58 slots.
   * Fills only {@code w[0]} (bits) and {@code w[1]} (size).
   */
  public static void getSmallBitmap(Fiber result, Object carrier, long offset)
      throws StackClone.CloneFailedException {
    StackDecodeSmallBitmap.getSmallBitmap(result, carrier, offset);
  }

  /**
   * Canonical native info-table image pair for one frame. Fills only {@code r[0]}
   * (struct Addr) and {@code r[1]} (key Addr).
   */
  public static void getInfoTableAddrs(Fiber result, Object carrier, long offset)
      throws StackClone.CloneFailedException {
    StackDecodeItbl.getInfoTableAddrs(result, segmentOf(carrier), offset);
  }

  /** The chunk's own info-table struct Addr (tag STACK). */
  public static Addr getStackInfoTableAddr(Object carrier) throws StackClone.CloneFailedException {
    return StackDecodeItbl.getStackInfoTableAddr(segmentOf(carrier));
  }

  /**
   * Large-bitmap image for a bitmap frame above 58 slots. Fills only {@code r[0]}
   * (bitmap-words Addr) and {@code w[0]} (payload size in bits).
   */
  public static void getLargeBitmap(Fiber result, Object carrier, long offset)
      throws StackClone.CloneFailedException {
    StackDecodeBitmapPool.getLargeBitmap(result, segmentOf(carrier), offset);
  }

  /**
   * Adapts the uniform facade carrier to the frozen image-lane carrier. Resolving
   * touches no result bank, so a carrier fault leaves every bank unsullied.
   */
  private static StackClone.Segment segmentOf(Object carrier)
      throws StackClone.CloneFailedException {
    StackDecodeCursor cursor = StackDecodeCursor.resolve(carrier);
    return cursor.snapshot().segment(cursor.segmentIndex());
  }
}
