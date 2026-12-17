// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

/**
 * Small return-frame bitmap decoder for the virtual JVM stack layout.
 *
 * <p>See Note [B3 BCO Decode Inline Budget] in {@link StackDecodeLayout}:
 * the bitmap bits below come straight from the frame's word-lane count
 * (no transient bitmap-words array per read) while keeping the exact
 * published banks and refusal language.
 */
public final class StackDecodeSmallBitmap {
  private StackDecodeSmallBitmap() {}

  /** Writes non-pointer flags and payload size to the Fiber word result lane. */
  public static void getSmallBitmap(Fiber result, Object carrier, long offset)
      throws StackClone.CloneFailedException {
    if (result == null) {
      throw failNullResult();
    }
    // W313: an unmounted/short result lane must refuse before any bank is
    // published (never a partial w[0] store followed by a raw AIOOBE).
    if (result.w == null || result.w.length < 2) {
      throw failShortLanes();
    }
    StackDecodeCursor cursor = StackDecodeCursor.resolve(carrier);
    StackClone.Frame frame = StackDecodeLayout.frameRefAt(cursor, offset);
    int words = frame.wordsInternal().length;
    int refs = frame.refsInternal().length;
    long payload = (long) words + refs;
    if (payload > 58) {
      throw failLargePayload();
    }
    // One payload word holds the whole bitmap here (payload <= 58 < 64):
    // bit i is set exactly for the word-lane slots, matching FrameView
    // bitmapWords element 0 (0 when the frame has no word lanes).
    result.w[0] = words == 0 ? 0L : (1L << words) - 1;
    // Publish only after all checks and descriptor reads succeeded.
    result.w[1] = payload;
  }

  /** Cold fault constructors for the lane above: identical diagnostics, outlined. */
  private static StackClone.CloneFailedException failNullResult() {
    return StackDecodeCursor.fault("null result fiber");
  }

  private static StackClone.CloneFailedException failShortLanes() {
    return StackDecodeCursor.fault("result fiber word lanes too short");
  }

  private static StackClone.CloneFailedException failLargePayload() {
    return StackDecodeCursor.fault("payload requires large bitmap path");
  }
}
