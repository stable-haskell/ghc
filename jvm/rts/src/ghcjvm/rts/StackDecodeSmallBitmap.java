// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

/** Small return-frame bitmap decoder for the virtual JVM stack layout. */
public final class StackDecodeSmallBitmap {
  private StackDecodeSmallBitmap() {}

  /** Writes non-pointer flags and payload size to the Fiber word result lane. */
  public static void getSmallBitmap(Fiber result, Object carrier, long offset)
      throws StackClone.CloneFailedException {
    if (result == null) {
      throw StackDecodeCursor.fault("null result fiber");
    }
    StackDecodeLayout.FrameView view = StackDecodeLayout.frame(carrier, offset);
    long payload = (long) view.wordCount() + view.refCount();
    if (payload > 58) {
      throw StackDecodeCursor.fault("payload requires large bitmap path");
    }
    long[] bitmap = view.bitmapWords();
    // Publish only after all checks and descriptor reads succeeded.
    result.w[0] = bitmap.length == 0 ? 0 : bitmap[0];
    result.w[1] = payload;
  }
}
