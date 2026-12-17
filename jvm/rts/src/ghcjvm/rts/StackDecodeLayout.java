// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.util.List;

/**
 * Shared virtual chunk layout over immutable cloned stack frames.
 *
 * <p>Note [B3 BCO Decode Inline Budget]
 * ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
 * P0 perf lane ({@code perf-parity-100pct}): every hot BCO/stack-decode
 * method stays within the HotSpot C2 {@code FreqInlineSize} budget (325B of
 * instruction bytes per method, measured from the compiled class bytes).
 * Two shapes used to breach it. First, every layout walk built a filtered
 * {@code ArrayList} plus {@code List.copyOf} snapshot per call (two
 * allocations per traversal, and {@code closure} paid two traversals per
 * read), while {@code frameWords} cloned both payload lanes just to read
 * their lengths. Every walk below is now a single allocation-free pass over
 * the snapshot's cached bottom-first decode (one immutable-list view per
 * public entry, shared by that entry's whole read), lengths come from the
 * no-copy internal lanes, and only cold fault construction allocates.
 * Second, {@code StackDecodeItbl.resolveFrame} carried 521B with twelve
 * inline {@code NEW} sites (defensive lane copies, one list plus one
 * descriptor per frame, string-concat fault detail on every arm); it is now
 * two allocation-free passes over the internal lanes (validate, then locate
 * a single {@code ResolvedFrame}) with every fault detail outlined into
 * cold constructors (See Note [B3 BCO Decode Inline Budget] in
 * {@code StackDecodeItbl}). Failure messages, accepted/rejected languages,
 * and traversal orders are unchanged; the public {@code FrameView} shape is
 * untouched (its bitmap math now reads the same no-copy lengths).
 *
 * <p>B3 follow-up (same budget, same contract): {@code FrameView}
 * word/ref counts read the no-copy internal lanes (the defensive copies
 * stay on {@code words()}/{@code refs()} only); the underflow-target
 * lookup probes the immediate-lower slot by identity before the full
 * segment scan; {@link StackDecodeWalk#advanceStackFrameLocation} fuses
 * its three traversals into one pass over a single decode view; {@link
 * StackDecodeItbl#imageFor} hits a benign-race direct-mapped shape cache
 * before allocating a map key; and the last string-assembling entry
 * guards move to cold helpers with byte-identical diagnostics.
 */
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
    return chunkWords(StackDecodeCursor.resolve(carrier));
  }

  /** Chunk size over one resolved cursor: a single allocation-free pass. */
  static long chunkWords(StackDecodeCursor cursor) throws StackClone.CloneFailedException {
    List<StackClone.Frame> frames = cursor.snapshot().framesBottomFirst();
    int segment = cursor.segmentIndex();
    long size = 0;
    for (int i = frames.size() - 1; i >= 0; i--) {
      StackClone.Frame frame = frames.get(i);
      if (frame.segmentIndex() == segment) {
        size = checkedAdd(size, frameWords(frame), "virtual chunk size overflow");
      }
    }
    if (size > UINT32_MASK) {
      throw StackDecodeCursor.fault("virtual chunk size exceeds Word32");
    }
    return size;
  }

  /**
   * Exact copied guest reference at a word offset.
   *
   * <p>Note [Native fixed offsets for special frames]
   * ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
   * Bitmap frames are read through the synthesized bitmap, so their
   * words-then-refs virtual order is self-consistent. Fixed-layout
   * frames are different: {@code GHC.Internal.Stack.Decode} reads them
   * at pinned DerivedConstants offsets (header word 0; CATCH handler,
   * CATCH_STM code/handler, ATOMICALLY code, UPDATE updatee and ANN ann
   * at 1, CATCH_STM handler at 2), and the compiler passes those word
   * offsets to this facade untranslated. Serving those slots from the
   * raw virtual lanes faults the catch handler (the saved-mask word
   * occupies virtual offset 1) and returns the parent-transaction slot
   * as the STM code. The native slots therefore map to their physical
   * payload references below; every other offset keeps the virtual
   * words-then-refs reading (including the catch saved-mask word and
   * handler at virtual offsets 1 and 2 for direct frames).
   */
  public static Object closure(Object carrier, long offset)
      throws StackClone.CloneFailedException {
    StackDecodeCursor cursor = StackDecodeCursor.resolve(carrier);
    if (offset < 0) {
      throw StackDecodeCursor.fault("negative payload offset");
    }
    List<StackClone.Frame> frames = cursor.snapshot().framesBottomFirst();
    int segment = cursor.segmentIndex();
    long start = 0;
    for (int i = frames.size() - 1; i >= 0; i--) {
      StackClone.Frame frame = frames.get(i);
      if (frame.segmentIndex() != segment) {
        continue;
      }
      long end = checkedAdd(start, frameWords(frame), "frame offset overflow");
      if (offset >= start && offset < end) {
        if (offset == start) {
          throw StackDecodeCursor.fault("frame header is metadata, not a guest closure");
        }
        int nativeRef = nativeRefIndex(frame.info(), offset - start, frame.refsInternal().length);
        if (nativeRef >= 0) {
          return frame.refsInternal()[nativeRef];
        }
        long rel = offset - start - FRAME_HEADER_WORDS;
        long[] words = frame.wordsInternal();
        if (rel < words.length) {
          throw StackDecodeCursor.fault("word lane requested as closure");
        }
        long refIndex = rel - words.length;
        Object[] refs = frame.refsInternal();
        if (refIndex < 0 || refIndex >= refs.length) {
          throw StackDecodeCursor.fault("offset is outside reference payload");
        }
        return refs[(int) refIndex];
      }
      start = end;
    }
    throw StackDecodeCursor.fault("offset is outside this chunk");
  }

  /**
   * Physical reference index for a native fixed-offset slot (See Note
   * [Native fixed offsets for special frames] above), or -1 when the
   * offset keeps the virtual words-then-refs reading. Physical payload
   * order is bottom-first per lane: catch frames store the saved-mask
   * word, then handler references; STM frames store the parent
   * transaction below the code/action references the native struct
   * names. ANN and UPDATE need no mapping (their single reference is
   * already the virtual slot at offset 1).
   */
  private static int nativeRefIndex(Info info, long relOffset, int refCount)
      throws StackClone.CloneFailedException {
    if (relOffset == 1) {
      if (CatchFrame.isFrame(info)) {
        int idx = info == CatchFrame.frame() || info == CatchFrame.compiledFrame()
            ? 0 : refCount - 1;
        if (idx < 0 || idx >= refCount) {
          throw StackDecodeCursor.fault("offset is outside reference payload");
        }
        return idx;
      }
      if (info == CatchStmFrame.frame() || info == AtomicallyFrame.frame()) {
        if (refCount < 2) {
          throw StackDecodeCursor.fault("offset is outside reference payload");
        }
        return 1;
      }
      if (info == AtomicallyFrame.lazy2Frame()) {
        if (refCount < 1) {
          throw StackDecodeCursor.fault("offset is outside reference payload");
        }
        return refCount - 1;
      }
      return -1;
    }
    if (relOffset == 2 && info == CatchStmFrame.frame()) {
      if (refCount < 3) {
        throw StackDecodeCursor.fault("offset is outside reference payload");
      }
      return 2;
    }
    return -1;
  }

  /** Exact copied word at a payload-relative word offset. */
  public static long word(Object carrier, long offset)
      throws StackClone.CloneFailedException {
    StackDecodeCursor cursor = StackDecodeCursor.resolve(carrier);
    if (offset < 0) {
      throw StackDecodeCursor.fault("negative payload offset");
    }
    List<StackClone.Frame> frames = cursor.snapshot().framesBottomFirst();
    int segment = cursor.segmentIndex();
    long start = 0;
    for (int i = frames.size() - 1; i >= 0; i--) {
      StackClone.Frame frame = frames.get(i);
      if (frame.segmentIndex() != segment) {
        continue;
      }
      long end = checkedAdd(start, frameWords(frame), "frame offset overflow");
      if (offset >= start && offset < end) {
        long rel = offset - start - FRAME_HEADER_WORDS;
        long[] words = frame.wordsInternal();
        if (rel < 0 || rel >= words.length) {
          throw StackDecodeCursor.fault("offset is outside word payload");
        }
        return words[(int) rel];
      }
      start = end;
    }
    throw StackDecodeCursor.fault("offset is outside this chunk");
  }

  /**
   * Live frame opening at an exact virtual start. The returned frame is the
   * snapshot's own decode entry: read it immediately, never mutate or retain
   * it. Hot entries use this instead of the {@link FrameView} wrapper so
   * cursor advance and the small-bitmap lane allocate nothing per read.
   */
  static StackClone.Frame frameRefAt(StackDecodeCursor cursor, long offset)
      throws StackClone.CloneFailedException {
    if (offset < 0) {
      throw StackDecodeCursor.fault("negative frame offset");
    }
    List<StackClone.Frame> frames = cursor.snapshot().framesBottomFirst();
    int segment = cursor.segmentIndex();
    long start = 0;
    for (int i = frames.size() - 1; i >= 0; i--) {
      StackClone.Frame frame = frames.get(i);
      if (frame.segmentIndex() != segment) {
        continue;
      }
      if (offset == start) {
        return frame;
      }
      start = checkedAdd(start, frameWords(frame), "frame offset overflow");
    }
    throw StackDecodeCursor.fault("offset is not a frame start in this chunk");
  }

  /** Locate an exact virtual frame start. Mid-frame and overflow navigation is rejected. */
  public static StackClone.Frame frameAt(Object carrier, long offset)
      throws StackClone.CloneFailedException {
    return frameRefAt(StackDecodeCursor.resolve(carrier), offset);
  }

  /** Immutable descriptor of one frame at an exact virtual header offset. */
  public static FrameView frame(Object carrier, long headerOffset)
      throws StackClone.CloneFailedException {
    StackDecodeCursor cursor = StackDecodeCursor.resolve(carrier);
    StackClone.Frame frame = frameRefAt(cursor, headerOffset);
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
    public int wordCount() { return frame.wordsInternal().length; }
    public int refCount() { return frame.refsInternal().length; }
    public long[] words() { return frame.words(); }
    public Object[] refs() { return frame.refs(); }
    public long[] bitmapWords() throws StackClone.CloneFailedException {
      int words = frame.wordsInternal().length;
      int refs = frame.refsInternal().length;
      long payload = (long) words + refs;
      int count = (int) ((payload + Long.SIZE - 1) / Long.SIZE);
      long[] bits = new long[count];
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
    StackClone.Frame frame = frameRefAt(cursor, offset);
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
    // Fast path: a spill chain links each chunk to its immediate lower
    // neighbor, so probe that slot by identity before the full scan.
    int self = cursor.segmentIndex();
    if (self > 0 && cursor.snapshot().segment(self - 1) == target) {
      return StackDecodeCursor.at(cursor.snapshot(), self - 1);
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
        checkedAdd(frame.wordsInternal().length, frame.refsInternal().length,
            "frame payload overflow"),
        "frame size overflow");
  }

  static long frameStart(Object carrier, StackClone.Frame target)
      throws StackClone.CloneFailedException {
    return frameStart(StackDecodeCursor.resolve(carrier), target);
  }

  static long frameStart(StackDecodeCursor cursor, StackClone.Frame target)
      throws StackClone.CloneFailedException {
    List<StackClone.Frame> frames = cursor.snapshot().framesBottomFirst();
    int segment = cursor.segmentIndex();
    long start = 0;
    for (int i = frames.size() - 1; i >= 0; i--) {
      StackClone.Frame frame = frames.get(i);
      if (frame.segmentIndex() != segment) {
        continue;
      }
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
