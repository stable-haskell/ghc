// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.util.ArrayList;
import java.util.List;

/** Shared virtual chunk layout over immutable cloned stack frames. */
public final class StackDecodeLayout {
  /** A virtual frame header occupies one word, matching the stack decoder cursor convention. */
  public static final long FRAME_HEADER_WORDS = 1L;
  private static final long UINT32_MASK = 0xffff_ffffL;

  private StackDecodeLayout() {}

  /** Virtual stack-size field: allocated words in this cloned chunk, including virtual headers. */
  public static long fields(Object carrier) throws StackClone.CloneFailedException {
    return chunkWords(carrier) & UINT32_MASK;
  }

  /** Virtual capacity in words for this chunk, including one word per frame header. */
  public static long chunkWords(Object carrier) throws StackClone.CloneFailedException {
    StackDecodeCursor cursor = StackDecodeCursor.resolve(carrier);
    long size = 0;
    for (StackClone.Frame frame : frames(cursor)) {
      size = checkedAdd(size, frameWords(frame), "virtual chunk size overflow");
    }
    if (size > UINT32_MASK) {
      throw StackDecodeCursor.fault("virtual chunk size exceeds Word32");
    }
    return size;
  }

  /** Exact copied guest reference at a reference-lane word offset. */
  public static Object closure(Object carrier, long offset)
      throws StackClone.CloneFailedException {
    StackDecodeCursor cursor = StackDecodeCursor.resolve(carrier);
    StackClone.Frame frame = frameContaining(cursor, offset);
    long start = frameStart(cursor, frame);
    if (offset == start) {
      throw StackDecodeCursor.fault("frame header is metadata, not a guest closure");
    }
    long rel = offset - start - FRAME_HEADER_WORDS;
    long[] words = frame.words();
    if (rel < words.length) {
      throw StackDecodeCursor.fault("word lane requested as closure");
    }
    long refIndex = rel - words.length;
    Object[] refs = frame.refs();
    if (refIndex < 0 || refIndex >= refs.length) {
      throw StackDecodeCursor.fault("offset is outside reference payload");
    }
    return refs[(int) refIndex];
  }

  /** Exact copied word at a payload-relative word offset. */
  public static long word(Object carrier, long offset)
      throws StackClone.CloneFailedException {
    StackDecodeCursor cursor = StackDecodeCursor.resolve(carrier);
    StackClone.Frame frame = frameContaining(cursor, offset);
    long rel = offset - frameStart(cursor, frame) - FRAME_HEADER_WORDS;
    if (rel < 0 || rel >= frame.words().length) {
      throw StackDecodeCursor.fault("offset is outside word payload");
    }
    return frame.words()[(int) rel];
  }

  private static StackClone.Frame frameContaining(StackDecodeCursor cursor, long offset)
      throws StackClone.CloneFailedException {
    if (offset < 0) {
      throw StackDecodeCursor.fault("negative payload offset");
    }
    long start = 0;
    for (StackClone.Frame frame : frames(cursor)) {
      long end = checkedAdd(start, frameWords(frame), "frame offset overflow");
      if (offset >= start && offset < end) {
        return frame;
      }
      start = end;
    }
    throw StackDecodeCursor.fault("offset is outside this chunk");
  }

  /** Locate an exact virtual frame start. Mid-frame and overflow navigation is rejected. */
  public static StackClone.Frame frameAt(Object carrier, long offset)
      throws StackClone.CloneFailedException {
    StackDecodeCursor cursor = StackDecodeCursor.resolve(carrier);
    if (offset < 0) {
      throw StackDecodeCursor.fault("negative frame offset");
    }
    long start = 0;
    for (StackClone.Frame frame : frames(cursor)) {
      if (offset == start) {
        return frame;
      }
      start = checkedAdd(start, frameWords(frame), "frame offset overflow");
    }
    throw StackDecodeCursor.fault("offset is not a frame start in this chunk");
  }

  /** Immutable descriptor of one frame at an exact virtual header offset. */
  public static FrameView frame(Object carrier, long headerOffset)
      throws StackClone.CloneFailedException {
    StackDecodeCursor cursor = StackDecodeCursor.resolve(carrier);
    StackClone.Frame frame = frameAt(cursor, headerOffset);
    return new FrameView(cursor.snapshot(), frame, headerOffset);
  }

  /** Defensive virtual frame descriptor shared with native image adapters. */
  public static final class FrameView {
    private final StackClone.Snapshot snapshot;
    private final StackClone.Frame frame;
    private final long start;

    private FrameView(StackClone.Snapshot snapshot, StackClone.Frame frame, long start) {
      this.snapshot = snapshot;
      this.frame = frame;
      this.start = start;
    }

    public Info info() { return frame.info(); }
    public long start() { return start; }
    public long size() throws StackClone.CloneFailedException { return frameWords(frame); }
    public int wordCount() { return frame.words().length; }
    public int refCount() { return frame.refs().length; }
    public long[] words() { return frame.words(); }
    public Object[] refs() { return frame.refs(); }
    public long[] bitmapWords() throws StackClone.CloneFailedException {
      long payload = (long) wordCount() + refCount();
      int count = (int) ((payload + Long.SIZE - 1) / Long.SIZE);
      long[] bits = new long[count];
      int words = wordCount();
      for (int i = 0; i < words; i++) {
        bits[i / Long.SIZE] |= 1L << (i % Long.SIZE);
      }
      return bits;
    }
    public StackDecodeCursor nextChunk() throws StackClone.CloneFailedException {
      return StackDecodeLayout.nextChunk(StackDecodeCursor.at(snapshot, frame.segmentIndex()), start);
    }
  }

  /** Next cloned chunk for an underflow frame, or null at the bottom. */
  public static StackDecodeCursor nextChunk(Object carrier, long offset)
      throws StackClone.CloneFailedException {
    StackDecodeCursor cursor = StackDecodeCursor.resolve(carrier);
    StackClone.Frame frame = frameAt(cursor, offset);
    if (frame.info() != UnderflowFrame.frame() || !frame.isUnderflowLink()) {
      throw StackDecodeCursor.fault("frame is not a linked underflow");
    }
    return cursorForChild(cursor, frame.linkTarget());
  }

  /** Resolves and validates a cloned underflow target without treating corruption as bottom. */
  static StackDecodeCursor cursorForChild(StackDecodeCursor cursor, StackClone.Segment target)
      throws StackClone.CloneFailedException {
    if (cursor == null || target == null) {
      throw StackDecodeCursor.fault("underflow has a null cloned target");
    }
    int child = segmentIndex(cursor.snapshot(), target);
    if (child < 0) {
      throw StackDecodeCursor.fault("underflow target is absent from snapshot");
    }
    if (child >= cursor.segmentIndex()) {
      throw StackDecodeCursor.fault("underflow target is not a lower chunk");
    }
    return StackDecodeCursor.at(cursor.snapshot(), child);
  }

  /** Word count occupied by one virtual frame. */
  public static long frameWords(StackClone.Frame frame) throws StackClone.CloneFailedException {
    if (frame == null) {
      throw StackDecodeCursor.fault("null frame");
    }
    if (frame.info() == UnderflowFrame.frame()) {
      if (!frame.isUnderflowLink()) {
        throw StackDecodeCursor.fault("underflow frame has no cloned target");
      }
      return FRAME_HEADER_WORDS + 1L; // Info header plus the structural target slot.
    }
    return checkedAdd(FRAME_HEADER_WORDS,
        checkedAdd(frame.words().length, frame.refs().length, "frame payload overflow"),
        "frame size overflow");
  }

  static List<StackClone.Frame> frames(StackDecodeCursor cursor) {
    List<StackClone.Frame> out = new ArrayList<>();
    for (StackClone.Frame frame : cursor.snapshot().framesTopFirst()) {
      if (frame.segmentIndex() == cursor.segmentIndex()) {
        out.add(frame);
      }
    }
    return List.copyOf(out);
  }

  static long frameStart(Object carrier, StackClone.Frame target)
      throws StackClone.CloneFailedException {
    return frameStart(StackDecodeCursor.resolve(carrier), target);
  }

  static long frameStart(StackDecodeCursor cursor, StackClone.Frame target)
      throws StackClone.CloneFailedException {
    long start = 0;
    for (StackClone.Frame frame : frames(cursor)) {
      if (frame == target) {
        return start;
      }
      start = checkedAdd(start, frameWords(frame), "frame offset overflow");
    }
    throw StackDecodeCursor.fault("frame is not in carrier chunk");
  }

  static int segmentIndex(StackClone.Snapshot snapshot, StackClone.Segment target) {
    if (target == null) {
      return -1;
    }
    for (int i = 0; i < snapshot.segmentCount(); i++) {
      if (snapshot.segment(i) == target) {
        return i;
      }
    }
    return -1;
  }

  static long checkedAdd(long left, long right, String detail)
      throws StackClone.CloneFailedException {
    if (left < 0 || right < 0 || left > Long.MAX_VALUE - right) {
      throw StackDecodeCursor.fault(detail);
    }
    return left + right;
  }
}
