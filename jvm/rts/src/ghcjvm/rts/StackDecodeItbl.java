// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.nio.charset.StandardCharsets;
import java.util.Arrays;
import java.util.Objects;
import java.util.concurrent.ConcurrentHashMap;
import java.util.concurrent.atomic.AtomicReferenceArray;

/**
 * Native info-table images for D-STACK first-slice decoding (Goal 0024).
 *
 * <p>Frozen seam (report 6270377b, adopted): generated entries take an opaque
 * Object carrier plus a long word offset; tuple entries fill the Fiber result
 * banks ({@code r}/{@code w}) without scheduling, polling, or capture. The
 * carrier here is one immutable {@link StackClone.Segment} (the direct analog
 * of native {@code StgStack*} in {@code Stack.cmm}); the offset is an in-chunk
 * word offset, top-first, with 0 at the top frame start. A bare
 * {@link StackClone.Snapshot} is never accepted as a carrier: chunks are
 * addressed explicitly so lower chunks stay reachable after a spill.
 *
 * <p>Owned entries (exact descriptors):
 *
 * <ul>
 *   <li>{@link #getInfoTableAddrs(Fiber, Object, long)}: {@code r[0]} is the
 *       standard-struct image Addr, {@code r[1]} the IPE-key Addr, frozen as
 *       {@code (standardStructAddr, standardStructAddr.plus(16))} with one
 *       shared owner. The registry ({@link #lookupImageByKey}) is keyed by the
 *       second address only.
 *   <li>{@link #getStackInfoTableAddr(Object)}: the chunk's own info-table
 *       struct Addr (native {@code %GET_STD_INFO}, peeked with
 *       {@code peekItbl}, so the struct base, not the key).
 * </ul>
 *
 * <p>Native ground truth (pinned rev
 * {@code 2c2ebfa8a18a017f023d3681efc98e6731281abd}): standard
 * {@code StgInfoTable_} is 16 bytes on this profile (layout word at 0, type
 * half-word at 8, srt half-word at 12, {@code code[]} at 16;
 * {@code InfoTables.h}, {@code InfoTable.hsc peekItbl}); closure-type tags
 * follow {@code ClosureTypes.hs} order; small bitmaps pack as
 * {@code (bits << 6) | size} with at most 58 payload bits ({@code
 * Constants.h}: 6 size bits on 64-bit). Prefix-free frame/THUNK key
 * Addrs are end-exact: reads there fault via FFM span checks rather
 * than observe fabricated code. Constructor images instead carry the
 * tables-next-to-code surroundings ghc-heap reads (see Note
 * [Constructor TNTC Surroundings] at {@code imageForConstructor}).
 *
 * <p>Info mapping (corrections 1-4): exact Info identities discriminate
 * before the generic {@code RETURN_POINT} kind, never names. APPLY maps to
 * RET_SMALL with the real argument bitmap (never RET_FUN: the only native
 * RET_FUN is {@code stg_gc_fun} and our apply frames carry no function).
 * MASK maps to info-only RET_SMALL with its one saved-mask word. PROFILE
 * maps to a generic return carrying one reference (never ANN: there is no
 * genuine Haskell annotation to coerce). ANNOTATE frames map to their
 * native ANN_FRAME type (65) with the one annotation-closure payload.
 * STM frames (ATOMICALLY, CATCH_RETRY,
 * CATCH_STM) map to their native frame types with no fabricated code/result
 * fields. There is no RET_BCO or
 * RET_FUN arm: the never-emit invariant is tested, and any frame outside the
 * mapped set faults closed.
 *
 * <p>Pool rule (correction 5): every image is backed by storage-only
 * automatic memory through the existing pinned-ByteArray contents bridge
 * ({@code ByteArray.immutableContents} over
 * {@code NativeSegment.borrowPinnedBuffer}), with size and bounds checks. A
 * returned Addr retains its storage without referencing any guest closure or
 * snapshot. Canonical itable images (one per {@code (Info, words, refs)}
 * shape) live in forward/reverse maps whose values are storage-only; no
 * global strong snapshot map exists.
 *
 * <p>Out of scope for this slice: the walker (cursor/layout/walk/small
 * bitmap, disjoint owner), the IPE producer/materializer, F-A2, the
 * RET_BCO/RET_FUN getter entries, and all facade/Admission/Codegen/Loader
 * wiring (coordinator-owned).
 *
 * <p>Note [B3 BCO Decode Inline Budget]
 * ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
 * P0 perf lane ({@code perf-parity-100pct}): every hot method in this file
 * stays within the HotSpot C2 {@code FreqInlineSize} budget (325B of
 * instruction bytes per method, measured from the compiled class bytes).
 * {@code resolveFrame} carried 521B with twelve inline {@code NEW} sites:
 * defensive lane copies on every call, one {@code ArrayList} plus one
 * {@code ResolvedFrame} per frame, and string-concat fault detail on every
 * validation arm. It is now two allocation-free passes over the segment's
 * no-copy internal lanes (validate the whole chunk first, then locate the
 * single returned descriptor), with every fault detail outlined into a cold
 * constructor below. {@code nativeTypeFor}, {@code imageForConstructor},
 * and {@code smallLayout} keep their exact accepted/refused languages with
 * their own outlined fault arms. Segment lanes are immutable after the
 * snapshot seals them, so the internal reads observe the same bytes the
 * defensive copies did. No benchmark, symbol, or workload special-casing;
 * no new flags.
 */
public final class StackDecodeItbl {
  private StackDecodeItbl() {}

  // Native closure-type tags: ClosureTypes.hs declaration order, 0-based.
  // Only mapped tags plus the never-emit pair (tested absent) are named.
  /** Native RET_BCO tag. Never emitted (no JVM BCO representation). */
  public static final int TAG_RET_BCO = 29;
  /** Native RET_SMALL tag: bitmap-encoded return, size 0..58. */
  public static final int TAG_RET_SMALL = 30;
  /** Native RET_BIG tag: large-bitmap return, size 59+. */
  public static final int TAG_RET_BIG = 31;
  /** Native RET_FUN tag. Never emitted (only stg_gc_fun; no RET_FUN payload). */
  public static final int TAG_RET_FUN = 32;
  /** Native UPDATE_FRAME tag. */
  public static final int TAG_UPDATE_FRAME = 33;
  /** Native CATCH_FRAME tag. */
  public static final int TAG_CATCH_FRAME = 34;
  /** Native UNDERFLOW_FRAME tag. */
  public static final int TAG_UNDERFLOW_FRAME = 35;
  /** Native STOP_FRAME tag. */
  public static final int TAG_STOP_FRAME = 36;
  /** Native STACK tag: a chunk's own info table. */
  public static final int TAG_STACK = 53;
  /** Native ATOMICALLY_FRAME tag. */
  public static final int TAG_ATOMICALLY_FRAME = 55;
  /** Native CATCH_RETRY_FRAME tag. */
  public static final int TAG_CATCH_RETRY_FRAME = 56;
  /** Native CATCH_STM_FRAME tag (follows CATCH_RETRY_FRAME in declaration order). */
  public static final int TAG_CATCH_STM_FRAME = 57;
  /**
   * Native ANN_FRAME tag: annotation frames pushed by {@code annotateStack#}
   * carry one annotation closure payload and decode through the dedicated
   * {@code AnnFrame} arm in GHC 9.14 {@code GHC.Internal.Stack.Decode},
   * never through a bitmap return. Declaration order in
   * {@code ClosureTypes.hs} (CONTINUATION then ANN_FRAME) pins 65.
   */
  public static final int TAG_ANN_FRAME = 65;

  /** Largest small-bitmap payload in bits (64-bit profile, 6 size bits). */
  public static final int SMALL_BITMAP_MAX = 58;

  /** Pinned native constructor closure types (Goal 0028 heap seam). */
  public static final int TAG_CONSTR = 1;
  public static final int TAG_CONSTR_1_0 = 2;
  public static final int TAG_CONSTR_0_1 = 3;
  public static final int TAG_CONSTR_2_0 = 4;
  public static final int TAG_CONSTR_1_1 = 5;
  public static final int TAG_CONSTR_0_2 = 6;
  public static final int TAG_CONSTR_NOCAF = 7;
  /** Bitmap shift in {@code MK_SMALL_BITMAP} ({@code Constants.h}). */
  public static final int BITMAP_BITS_SHIFT = 6;
  /** Standard info-table struct size in bytes (layout/type/srt, no code). */
  public static final int STD_ITBL_BYTES = 16;
  /** Key offset from the struct base (info pointer at {@code code[]}). */
  public static final int KEY_OFFSET_BYTES = 16;
  /**
   * Tables-next-to-code prefix width before a CONSTRUCTOR struct base:
   * one word holding the Int32 con_desc string offset ghc-heap's
   * {@code dataConNames} (Utils.hsc, TNTC arm) peeks at {@code ptr - 8}.
   * Frame/THUNK images carry no prefix (struct token 0); constructor
   * images mirror the DEAD_WEAK surroundings in {@link UnpackClosureOps}.
   */
  public static final int TNTC_PREFIX_BYTES = 8;

  /**
   * One canonical itable image: struct Addr plus key Addr at struct+16,
   * sharing one borrowed owner, with the native type tag the struct
   * carries at byte 8. Constructor structs sit at token
   * {@link #TNTC_PREFIX_BYTES} behind their prefix word.
   */
  public static final class ImagePair {
    /**
     * Struct-base Addr (token 0 for frame/THUNK images, token
     * {@link #TNTC_PREFIX_BYTES} for constructor images);
     * {@code peekItbl} reads 0/4/8/12 here.
     */
    public final Addr structAddr;
    /**
     * IPE-key Addr at {@code struct + KEY_OFFSET_BYTES}; the registry
     * key. End-exact only for prefix-free frame/THUNK images.
     */
    public final Addr keyAddr;
    /** Native closure-type tag stored at struct byte 8. */
    public final int nativeTag;

    private ImagePair(Addr structAddr, Addr keyAddr, int nativeTag) {
      this.structAddr = structAddr;
      this.keyAddr = keyAddr;
      this.nativeTag = nativeTag;
    }
  }

  /**
   * One frame resolved from a chunk carrier: its exact Info plus validated
   * payload extents. Counts always equal the Info extents; the walk faults
   * before producing anything else.
   */
  public static final class ResolvedFrame {
    /** The frame's exact Info identity. */
    public final Info info;
    /** Word payload slots (equal to {@code info.wordSlots}). */
    public final int words;
    /** Reference payload slots (equal to {@code info.refSlots}). */
    public final int refs;

    ResolvedFrame(Info info, int words, int refs) {
      this.info = info;
      this.words = words;
      this.refs = refs;
    }
  }

  /**
   * Canonical-image key. Info uses identity equality (no override), so
   * distinct shapes never alias even when their names match. Frame keys
   * carry a null {@code conDesc}; constructor keys carry the resolved
   * descriptor, so one Info/shape materialized under two descriptors
   * keeps two distinct images instead of the first silently winning.
   */
  private record ShapeKey(Info info, int words, int refs, String conDesc) {}

  /** Canonical images by shape. Values are storage-only (no guest edges). */
  private static final ConcurrentHashMap<ShapeKey, ImagePair> FORWARD = new ConcurrentHashMap<>();

  /**
   * Structural registry keyed by the second address: image owner to pair.
   * Each image segment hosts exactly one pair with the key at token 16, so
   * the owner identifies the entry after the token/profile checks.
   */
  private static final ConcurrentHashMap<NativeSegment, ImagePair> BY_OWNER = new ConcurrentHashMap<>();

  private static final Object STACK_LOCK = new Object();
  private static ImagePair stackImage;

  /**
   * Native {@code getInfoTableAddrszh}: resolves {@code (carrier,
   * wordOffset)} to one frame and fills {@code fiber.r[0]} with the
   * struct Addr and {@code fiber.r[1]} with the key Addr. No other fiber
   * state is touched; on any fault both banks keep their prior values.
   */
  public static void getInfoTableAddrs(Fiber fiber, Object carrier, long wordOffset)
      throws StackClone.CloneFailedException {
    if (fiber == null) {
      throw failNullFiber();
    }
    ResolvedFrame resolved = resolveFrame(carrier, wordOffset);
    ImagePair pair = imageFor(resolved);
    fiber.r[0] = pair.structAddr;
    fiber.r[1] = pair.keyAddr;
  }

  /**
   * Native {@code getStackInfoTableAddrzh}: the chunk's own info-table
   * struct Addr (tag STACK). All chunks share one canonical image: chunks
   * carry no distinguishing native identity.
   */
  public static Addr getStackInfoTableAddr(Object carrier) throws StackClone.CloneFailedException {
    if (!(carrier instanceof StackClone.Segment)) {
      throw failStackCarrier(carrier);
    }
    synchronized (STACK_LOCK) {
      if (stackImage == null) {
        ImagePair fresh = materialize(TAG_STACK, 0L);
        BY_OWNER.put(ownerOf(fresh), fresh);
        stackImage = fresh;
      }
      return stackImage.structAddr;
    }
  }

  /** Cold fault constructors for the entry guards above: identical diagnostics, outlined. */
  private static StackClone.CloneFailedException failNullFiber() {
    return new StackClone.CloneFailedException(
        StackClone.FailReason.CORRUPT_EXTENT, "null fiber");
  }

  private static StackClone.CloneFailedException failStackCarrier(Object carrier) {
    return new StackClone.CloneFailedException(
        StackClone.FailReason.CORRUPT_EXTENT, "wrong carrier: " + describeCarrier(carrier));
  }

  /**
   * Structural registry lookup by the second (key) address. Returns the
   * pair when {@code key} exactly equals the registered pair's key Addr
   * over a registered image owner, else null (miss, never a fault):
   * foreign profiles, the struct token, the TNTC prefix word, the other
   * layout's key offset, closed owners, and unknown owners all miss,
   * matching the cross-profile inequality rule for {@code eqAddr#}.
   */
  public static ImagePair lookupImageByKey(Addr key) {
    Objects.requireNonNull(key, "null IPE key");
    if (key.profile() != Addr.Profile.NATIVE) {
      return null;
    }
    if (!(key.owner instanceof NativeSegment seg) || seg.isClosed()) {
      return null;
    }
    // Exact-key match: frame/THUNK keys sit at token KEY_OFFSET_BYTES,
    // constructor keys at TNTC_PREFIX_BYTES + KEY_OFFSET_BYTES. The
    // registered pair's own key decides, so a struct token, a
    // prefix-word address, or the other layout's key offset misses.
    ImagePair pair = BY_OWNER.get(seg);
    if (pair == null || !pair.keyAddr.eq(key)) {
      return null;
    }
    return pair;
  }

  /**
   * Standard UTF-8 plus NUL C string encoding for InfoProv fields (native
   * {@code peekCString utf8}). U+0000 encodes as a single 0x00 byte: never
   * modified UTF-8, so an embedded NUL stays visible and native peek
   * truncates there by faithful C semantics. Unpaired surrogates are
   * refused: the JDK encoder would silently substitute {@code '?'}, which
   * must never reach native peek. Null is refused.
   */
  public static byte[] encodeCString(String value) {
    Objects.requireNonNull(value, "null CString");
    for (int i = 0; i < value.length(); i++) {
      char c = value.charAt(i);
      if (Character.isHighSurrogate(c)) {
        if (i + 1 >= value.length() || !Character.isLowSurrogate(value.charAt(i + 1))) {
          throw new IllegalArgumentException("unpaired high surrogate at " + i);
        }
        i++;
      } else if (Character.isLowSurrogate(c)) {
        throw new IllegalArgumentException("unpaired low surrogate at " + i);
      }
    }
    byte[] utf8 = value.getBytes(StandardCharsets.UTF_8);
    return Arrays.copyOf(utf8, utf8.length + 1);
  }

  /**
   * Resolves {@code (carrier, wordOffset)} to the frame starting at that
   * in-chunk word offset. Frame sizes follow the frozen virtual space:
   * one header word plus payload, so STOP is 1, UNDERFLOW is 2, and a
   * generic frame is {@code 1 + words + refs}, laid top-first from 0.
   * Wrong carriers, negative/out-of-range offsets, mid-frame offsets, and
   * malformed lanes or links fault; nothing is resolved past a fault.
   */
  public static ResolvedFrame resolveFrame(Object carrier, long wordOffset)
      throws StackClone.CloneFailedException {
    if (!(carrier instanceof StackClone.Segment seg)) {
      throw failWrongCarrier(carrier);
    }
    if (wordOffset < 0) {
      throw failNegativeOffset(wordOffset);
    }
    // Segment lanes are immutable once the snapshot seals them, so these
    // no-copy internal reads observe exactly the bytes the old defensive
    // copies did, without allocating per call (See Note [B3 BCO Decode
    // Inline Budget] above).
    long[] words = seg.wordsInternal();
    Object[] refs = seg.refsInternal();
    validateLanes(words, refs);
    return locateFrame(refs, wordOffset);
  }

  /**
   * First pass: validate every frame top-down exactly as before (same order,
   * same extents, same underflow-link rules), allocating nothing. Nothing
   * is resolved until this pass accepts the whole chunk.
   */
  private static void validateLanes(long[] words, Object[] refs)
      throws StackClone.CloneFailedException {
    int w = words.length;
    int r = refs.length;
    while (r > 0) {
      Object top = refs[r - 1];
      if (!(top instanceof Info info) || info.code == null) {
        throw failNonInfoTop(r - 1);
      }
      if (info.wordSlots < 0 || info.refSlots < 0) {
        throw failNegativeExtents(info);
      }
      r--;
      if (r < info.refSlots || w < info.wordSlots) {
        throw failFrameNeeds(info, w, r);
      }
      if (info == UnderflowFrame.frame()) {
        if (r - info.refSlots != 0) {
          throw failUnderflowMid();
        }
        // Cloned lanes rewire the link slot to the child segment itself,
        // never the live SavedSegment.
        if (!(refs[r - info.refSlots] instanceof StackClone.Segment)) {
          throw failUnderflowLink();
        }
      }
      r -= info.refSlots;
      w -= info.wordSlots;
    }
    if (w != 0) {
      throw failDanglingWords(w);
    }
  }

  /**
   * Second pass: locate the frame opening at {@code wordOffset} over the
   * validated lanes. Starts are sums of int extents plus one header each:
   * long arithmetic cannot overflow here; caller-supplied offsets are
   * range-checked below. The single returned descriptor is the only
   * allocation on the success path.
   */
  private static ResolvedFrame locateFrame(Object[] refs, long wordOffset)
      throws StackClone.CloneFailedException {
    int r = refs.length;
    long start = 0;
    while (r > 0) {
      Info info = (Info) refs[r - 1];
      long size = 1L + info.wordSlots + info.refSlots;
      if (wordOffset == start) {
        return new ResolvedFrame(info, info.wordSlots, info.refSlots);
      }
      if (wordOffset > start && wordOffset < start + size) {
        throw failMidFrame(wordOffset, info);
      }
      start += size;
      r -= info.refSlots + 1;
    }
    if (wordOffset == start) {
      throw failEndOfChunk(start);
    }
    throw failOutOfBounds(wordOffset, start);
  }

  /** Cold fault constructors for the resolve path: identical diagnostics, outlined. */
  private static StackClone.CloneFailedException failWrongCarrier(Object carrier) {
    return new StackClone.CloneFailedException(
        StackClone.FailReason.CORRUPT_EXTENT, "wrong carrier: " + describeCarrier(carrier));
  }

  private static StackClone.CloneFailedException failNegativeOffset(long wordOffset) {
    return new StackClone.CloneFailedException(
        StackClone.FailReason.CORRUPT_EXTENT, "negative offset " + wordOffset);
  }

  private static StackClone.CloneFailedException failNonInfoTop(int index) {
    return new StackClone.CloneFailedException(
        StackClone.FailReason.CORRUPT_EXTENT, "non-Info frame top at " + index);
  }

  private static StackClone.CloneFailedException failNegativeExtents(Info info) {
    return new StackClone.CloneFailedException(
        StackClone.FailReason.CORRUPT_EXTENT, "negative extents " + info.name);
  }

  private static StackClone.CloneFailedException failFrameNeeds(Info info, int w, int r) {
    return new StackClone.CloneFailedException(
        StackClone.FailReason.CORRUPT_EXTENT,
        "frame " + info.name + " needs " + info.wordSlots + "w/" + info.refSlots + "r, has "
            + w + "w/" + r + "r");
  }

  private static StackClone.CloneFailedException failUnderflowMid() {
    return new StackClone.CloneFailedException(
        StackClone.FailReason.MALFORMED_LINK, "underflow mid-segment");
  }

  private static StackClone.CloneFailedException failUnderflowLink() {
    return new StackClone.CloneFailedException(
        StackClone.FailReason.MALFORMED_LINK, "underflow slot is not a link");
  }

  private static StackClone.CloneFailedException failDanglingWords(int w) {
    return new StackClone.CloneFailedException(
        StackClone.FailReason.CORRUPT_EXTENT, "dangling word slots: " + w);
  }

  private static StackClone.CloneFailedException failMidFrame(long wordOffset, Info info) {
    return new StackClone.CloneFailedException(
        StackClone.FailReason.CORRUPT_EXTENT,
        "mid-frame offset " + wordOffset + " in " + info.name);
  }

  private static StackClone.CloneFailedException failEndOfChunk(long start) {
    return new StackClone.CloneFailedException(
        StackClone.FailReason.CORRUPT_EXTENT, "offset at end of chunk (" + start + ")");
  }

  private static StackClone.CloneFailedException failOutOfBounds(long wordOffset, long start) {
    return new StackClone.CloneFailedException(
        StackClone.FailReason.CORRUPT_EXTENT,
        "offset " + wordOffset + " out of bounds (chunk words " + start + ")");
  }

  /**
   * Native closure-type tag for one resolved frame shape. Exact Info
   * identities discriminate before the generic kind fallback; anything
   * outside the mapped set (including constructor/thunk/function kinds
   * pushed as frames) faults closed. There is deliberately no RET_BCO or
   * RET_FUN arm.
   */
  public static int nativeTypeFor(Info info, int words, int refs)
      throws StackClone.CloneFailedException {
    if (info == null) {
      throw failNullInfo();
    }
    if (words != info.wordSlots || refs != info.refSlots) {
      throw failShapeMismatch(info, words, refs);
    }
    if (info == UnderflowFrame.frame()) {
      return TAG_UNDERFLOW_FRAME;
    }
    if (info == ThunkUpdate.frame()) {
      return TAG_UPDATE_FRAME;
    }
    if (CatchFrame.isFrame(info)) {
      return TAG_CATCH_FRAME;
    }
    if (info == CatchRetryFrame.frame()) {
      return TAG_CATCH_RETRY_FRAME;
    }
    if (info == CatchStmFrame.frame()) {
      return TAG_CATCH_STM_FRAME;
    }
    if (info == AtomicallyFrame.frame() || info == AtomicallyFrame.lazy2Frame()) {
      // The Pap-free lazy sibling is the same ATOMICALLY_FRAME shape to a
      // decoder (see Note [Slice-B Pap-Free Lazy Atomically Frame] in
      // AtomicallyFrame): without this arm its RETURN_POINT kind falls
      // through to RET_SMALL and a cloned stack inside atomically# decodes
      // with the wrong closure type.
      return TAG_ATOMICALLY_FRAME;
    }
    if (AnnotateStackFrame.isFrame(info)) {
      // ANN_FRAME (65), never a bitmap return: GHC 9.14
      // GHC.Internal.Stack.Decode decodes this arm as AnnFrame{annotation}
      // with the single annotation closure at offsetStgAnnFrameAnn, and
      // ann_frame001..004 / decodeMyStack / T26507 key on that type. The
      // per-site result geometry rides the Info args, not the payload:
      // every descriptor carries the same 0W/1R annotation slot.
      return TAG_ANN_FRAME;
    }
    if (info == MaskFrame.frame()) {
      return TAG_RET_SMALL;
    }
    if (info == ApplyFrame.word() || info == ApplyFrame.ref() || info == ApplyFrame.voidFrame()) {
      return TAG_RET_SMALL;
    }
    if (info == ProfileFrame.frame()) {
      return TAG_RET_SMALL;
    }
    if (info.kind == Abi.STOP) {
      return TAG_STOP_FRAME;
    }
    if (info.kind == Abi.RETURN_POINT) {
      long size = (long) words + refs;
      return size <= SMALL_BITMAP_MAX ? TAG_RET_SMALL : TAG_RET_BIG;
    }
    throw failUnmappedKind(info);
  }

  /** Cold fault constructors for the type lane: identical diagnostics, outlined. */
  private static StackClone.CloneFailedException failNullInfo() {
    return new StackClone.CloneFailedException(
        StackClone.FailReason.CORRUPT_EXTENT, "null info");
  }

  private static StackClone.CloneFailedException failShapeMismatch(Info info, int words, int refs) {
    return new StackClone.CloneFailedException(
        StackClone.FailReason.CORRUPT_EXTENT,
        "shape mismatch for " + info.name + ": observed " + words + "w/" + refs + "r");
  }

  private static StackClone.CloneFailedException failUnmappedKind(Info info) {
    return new StackClone.CloneFailedException(
        StackClone.FailReason.CORRUPT_EXTENT,
        "unmapped info kind " + info.kind + " (" + info.name + ")");
  }

  /**
   * Benign-race direct-mapped shape cache in front of {@link #FORWARD}.
   * A hit returns the canonical pair with no {@link ShapeKey} record
   * allocation; a miss falls through to the map path below and publishes
   * the winner. Entries are immutable and the array carries volatile
   * element semantics, so a torn or stale read only costs a slow-path
   * re-resolve: the canonical maps stay the single source of truth and
   * the accepted/refused shape language is unchanged. The index mixes the
   * {@link Info} identity with the validated extents only (no names,
   * symbols, or workload constants).
   */
  private static final int SHAPE_CACHE_MASK = 31;

  private static final AtomicReferenceArray<CacheEntry> SHAPE_CACHE =
      new AtomicReferenceArray<>(SHAPE_CACHE_MASK + 1);

  /** One immutable cached shape resolution; never mutated after publication. */
  private static final class CacheEntry {
    final Info info;
    final int words;
    final int refs;
    final ImagePair pair;

    CacheEntry(Info info, int words, int refs, ImagePair pair) {
      this.info = info;
      this.words = words;
      this.refs = refs;
      this.pair = pair;
    }
  }

  private static int shapeCacheSlot(Info info, int words, int refs) {
    int h = System.identityHashCode(info);
    h ^= (words + 1) * 0x9E3779B1;
    h ^= (refs + 1) * 0x85EBCA6B;
    h ^= h >>> 16;
    return h & SHAPE_CACHE_MASK;
  }

  /**
   * Canonical image for one resolved shape. Races materialize
   * independently and the loser is discarded unregistered, so nothing
   * unreachable is ever retained.
   */
  static ImagePair imageFor(ResolvedFrame resolved) throws StackClone.CloneFailedException {
    int slot = shapeCacheSlot(resolved.info, resolved.words, resolved.refs);
    CacheEntry cached = SHAPE_CACHE.get(slot);
    if (cached != null
        && cached.info == resolved.info
        && cached.words == resolved.words
        && cached.refs == resolved.refs) {
      return cached.pair;
    }
    int tag = nativeTypeFor(resolved.info, resolved.words, resolved.refs);
    ShapeKey key = new ShapeKey(resolved.info, resolved.words, resolved.refs, null);
    ImagePair hit = FORWARD.get(key);
    if (hit != null) {
      SHAPE_CACHE.set(slot, new CacheEntry(resolved.info, resolved.words, resolved.refs, hit));
      return hit;
    }
    long layout =
        tag == TAG_RET_SMALL ? smallLayout(resolved.words, (long) resolved.words + resolved.refs) : 0L;
    ImagePair fresh = materialize(tag, layout);
    ImagePair raced = FORWARD.putIfAbsent(key, fresh);
    ImagePair winner = raced != null ? raced : fresh;
    if (raced == null) {
      BY_OWNER.put(ownerOf(fresh), fresh);
    }
    SHAPE_CACHE.set(slot, new CacheEntry(resolved.info, resolved.words, resolved.refs, winner));
    return winner;
  }

  /**
   * Packed small-bitmap layout word: {@code (bits << 6) | size} with bit
   * {@code i} set exactly for word-lane slots under the frozen
   * words-then-refs payload order (0 is a pointer, 1 a non-pointer).
   */
  private static long smallLayout(int wordSlots, long size) throws StackClone.CloneFailedException {
    if (wordSlots < 0 || wordSlots > SMALL_BITMAP_MAX || size < 0 || size > SMALL_BITMAP_MAX) {
      throw failSmallLayout(wordSlots, size);
    }
    long bits = (1L << wordSlots) - 1;
    return (bits << BITMAP_BITS_SHIFT) | size;
  }

  /** Cold fault constructors for the constructor/small-layout lanes: identical diagnostics. */
  private static StackClone.CloneFailedException failConstrRange(int ptrs, int nonptrs, int tag) {
    return new StackClone.CloneFailedException(
        StackClone.FailReason.CORRUPT_EXTENT,
        "constructor image out of range: ptrs " + ptrs + " nonptrs " + nonptrs + " tag " + tag);
  }

  private static StackClone.CloneFailedException failConstrType(int nativeType, int ptrs, int nptrs) {
    return new StackClone.CloneFailedException(
        StackClone.FailReason.CORRUPT_EXTENT,
        "constructor image type " + nativeType + " mismatches shape " + ptrs + "p/" + nptrs + "n");
  }

  private static StackClone.CloneFailedException failSmallLayout(int wordSlots, long size) {
    return new StackClone.CloneFailedException(
        StackClone.FailReason.CORRUPT_EXTENT,
        "small layout out of range: words " + wordSlots + " size " + size);
  }

  /**
   * Canonical image for one constructor shape (Goal 0028 heap seam).
   * The standard struct carries ptrs u32@0, nptrs u32@4, the pinned
   * native constructor type u32@8, and the zero-based constructor tag
   * u32@12 (pinned {@code StgInfoTable}: {@code layout.payload} half
   * words are u32 on 64-bit; a CONSTR's tag field is zero-based).
   * Canonical per {@code (Info, ptrs, nonptrs, descriptor)} in the
   * same forward map (constructor and frame Infos never alias by
   * identity; the 5-arg form derives the descriptor, see below) and
   * registered in the same storage-owner reverse registry — no new
   * global roots. Races materialize independently and the loser is
   * discarded unregistered. {@code nonptrs} counts PACKED payload
   * words (narrow lanes share words; nullary padding counts).
   *
   * @param constrTag zero-based constructor tag ({@code Info.tag - 1})
   */
  static ImagePair imageForConstructor(
      Info info, int ptrs, int nonptrs, int constrTag, int nativeType)
      throws StackClone.CloneFailedException {
    return imageForConstructor(info, ptrs, nonptrs, constrTag, nativeType, null);
  }

  /**
   * As {@link #imageForConstructor(Info, int, int, int, int)} but with an
   * explicit native con_desc descriptor ({@code pkg:Module.Name}, the
   * fully-qualified identity the linker manifest carries) stored at
   * {@code struct + 16} in the tables-next-to-code surroundings (see
   * Note [Constructor TNTC Surroundings] below). A null descriptor
   * derives from the Info's own {@link Info#name} with only a trailing
   * {@code #<digits>} ord suffix stripped — no unit is fabricated for
   * unqualified (test) infos, so a derived descriptor may be the
   * colon-less {@code Module.Name} its name actually carries.
   *
   * <p>Canonicality is per {@code (Info, ptrs, nonptrs, descriptor)}:
   * the same Info/shape under two different descriptors yields two
   * distinct registered images, in either call order, instead of the
   * first materialization silently discarding the later descriptor.
   * The resolved descriptor is validated before any cache or registry
   * entry exists (see {@link #validateConstructorDescriptor}); a
   * malformed descriptor refuses deterministically with {@code
   * CORRUPT_EXTENT}, registers nothing, and poisons nothing — a later
   * call with a valid descriptor for the same Info/shape succeeds.
   */
  static ImagePair imageForConstructor(
      Info info, int ptrs, int nonptrs, int constrTag, int nativeType, String conDesc)
      throws StackClone.CloneFailedException {
    if (info == null || info.kind != Abi.CONSTRUCTOR) {
      throw new StackClone.CloneFailedException(
          StackClone.FailReason.CORRUPT_EXTENT, "constructor image needs a CONSTRUCTOR info");
    }
    if (ptrs < 0 || nonptrs < 0 || constrTag < 0) {
      throw failConstrRange(ptrs, nonptrs, constrTag);
    }
    if (nativeType != infoTagForShape(ptrs, nonptrs)) {
      throw failConstrType(nativeType, ptrs, nonptrs);
    }
    String descriptor = conDesc != null ? conDesc : deriveConDesc(info);
    byte[] desc = validateConstructorDescriptor(descriptor);
    ShapeKey key = new ShapeKey(info, ptrs, nonptrs, descriptor);
    ImagePair hit = FORWARD.get(key);
    if (hit != null) {
      return hit;
    }
    ImagePair fresh = materializeConstructorWords(ptrs, nonptrs, nativeType, constrTag, desc);
    ImagePair raced = FORWARD.putIfAbsent(key, fresh);
    if (raced != null) {
      return raced;
    }
    BY_OWNER.put(ownerOf(fresh), fresh);
    return fresh;
  }

  /** Pinned constructor type for a shape; delegates to {@link Info#constrNativeType}. */
  private static int infoTagForShape(int ptrs, int nonptrs) {
    return Info.constrNativeType(ptrs, nonptrs);
  }

  /**
   * Materializes one 16-byte standard-struct image through the pinned
   * ByteArray contents bridge and pairs it with its end-exact key. The
   * frozen ByteArray wrapper is dropped on return; the Addrs retain their
   * storage (automatic scope, no close) with no guest edges.
   */
  private static ImagePair materialize(int tag, long layout) throws StackClone.CloneFailedException {
    return materializeWords(
        (int) (layout & 0xFFFF_FFFFL), (int) (layout >>> 32), tag, 0);
  }

  /** Four-word standard-struct materialization shared by frames and constructors. */
  private static ImagePair materializeWords(int w0, int w1, int w2, int w3)
      throws StackClone.CloneFailedException {
    int tag = w2;
    try {
      ByteArray img = new ByteArray(STD_ITBL_BYTES, true);
      img.writeInt32(0, w0);
      img.writeInt32(4, w1);
      img.writeInt32(8, w2);
      img.writeInt32(12, w3);
      Addr structAddr = img.freeze().immutableContents();
      if (!(structAddr.owner instanceof NativeSegment seg)
          || seg.isClosed()
          || structAddr.token != 0
          || seg.byteSize() != STD_ITBL_BYTES) {
        throw new StackClone.CloneFailedException(
            StackClone.FailReason.ALLOC_FAILED, "itable bridge span");
      }
      return new ImagePair(structAddr, structAddr.plus(KEY_OFFSET_BYTES), tag);
    } catch (OutOfMemoryError oom) {
      throw StackClone.outOfMemoryFault();
    }
  }

  // Note [Constructor TNTC Surroundings]
  // ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
  // The JVM target advertises tables-next-to-code (the testsuite adapter
  // probes Tables next to code = yes), so guest ghc-heap code runs the
  // TNTC arms: `peekItbl` reads the standard struct at the returned
  // address, and `dataConNames` (Utils.hsc) additionally peeks an Int32
  // at `ptr - wORD_SIZE` and reads the con_desc C string at
  // `ptr + stdInfoTableSizeB(16) + that offset`. A bare 16-byte struct
  // segment faults that peek (offset -8 on a 16-byte segment, T19156):
  // natively the word before a constructor info table holds exactly
  // that offset and the string follows the struct in the code area.
  // Constructor images therefore mirror the pinned DEAD_WEAK layout in
  // UnpackClosureOps: [Int32 offset=0 word][16-byte struct][descriptor
  // bytes + NUL], struct token TNTC_PREFIX_BYTES, key at struct+16
  // (on the descriptor, as natively on code[]). The offset is 0 because
  // the descriptor starts immediately at struct+16 by construction —
  // no address is reinterpreted and no bytes are invented beyond the
  // descriptor's own identity. Frame/THUNK images keep the bare
  // 16-byte layout: ghc-heap never calls dataConNames outside the
  // CONSTR range, and their keys stay token-16 end-exact.
  /**
   * Resource bound on one encoded descriptor (UTF-8 bytes plus NUL).
   * Retained from the original TNTC materialization: a descriptor is a
   * short {@code pkg:Module.Name} identity, so anything past this bound
   * is malformed provenance, not a longer legitimate name.
   */
  private static final int MAX_CON_DESC_BYTES = 8192;

  /**
   * Validates one resolved constructor descriptor and returns its
   * {@code encodeCString} bytes (UTF-8 plus trailing NUL), encoded
   * exactly once for the materialization that follows. Refusals are
   * deterministic {@code CORRUPT_EXTENT} faults raised before any
   * image, cache entry, or registry entry exists: empty descriptor,
   * embedded NUL (which would silently truncate at a native C-string
   * peek), unpaired surrogates (never {@code '?'}-substituted), and
   * encoded length over {@value #MAX_CON_DESC_BYTES}. Package-private
   * so the linker can prevalidate a manifest descriptor at attach
   * time without materializing an image.
   */
  static byte[] validateConstructorDescriptor(String descriptor)
      throws StackClone.CloneFailedException {
    if (descriptor == null || descriptor.isEmpty()) {
      throw new StackClone.CloneFailedException(
          StackClone.FailReason.CORRUPT_EXTENT, "constructor descriptor empty");
    }
    if (descriptor.indexOf('\0') >= 0) {
      throw new StackClone.CloneFailedException(
          StackClone.FailReason.CORRUPT_EXTENT, "constructor descriptor contains NUL");
    }
    final byte[] desc;
    try {
      desc = encodeCString(descriptor);
    } catch (IllegalArgumentException unencodable) {
      throw new StackClone.CloneFailedException(
          StackClone.FailReason.CORRUPT_EXTENT,
          "constructor descriptor unencodable: " + unencodable.getMessage());
    }
    if (desc.length > MAX_CON_DESC_BYTES) {
      throw new StackClone.CloneFailedException(
          StackClone.FailReason.CORRUPT_EXTENT, "constructor descriptor too long");
    }
    return desc;
  }

  private static ImagePair materializeConstructorWords(
      int ptrs, int nonptrs, int nativeType, int constrTag, byte[] desc)
      throws StackClone.CloneFailedException {
    int total = TNTC_PREFIX_BYTES + STD_ITBL_BYTES + desc.length;
    try {
      ByteArray img = new ByteArray(total, true);
      img.writeInt32(0, 0);
      img.writeInt32(TNTC_PREFIX_BYTES, ptrs);
      img.writeInt32(TNTC_PREFIX_BYTES + 4, nonptrs);
      img.writeInt32(TNTC_PREFIX_BYTES + 8, nativeType);
      img.writeInt32(TNTC_PREFIX_BYTES + 12, constrTag);
      for (int i = 0; i < desc.length; i++) {
        img.writeInt8(TNTC_PREFIX_BYTES + STD_ITBL_BYTES + i, desc[i]);
      }
      Addr structAddr = img.freeze().immutableContents().plus(TNTC_PREFIX_BYTES);
      if (!(structAddr.owner instanceof NativeSegment seg)
          || seg.isClosed()
          || structAddr.token != TNTC_PREFIX_BYTES
          || seg.byteSize() != total) {
        throw new StackClone.CloneFailedException(
            StackClone.FailReason.ALLOC_FAILED, "constructor itable bridge span");
      }
      return new ImagePair(structAddr, structAddr.plus(KEY_OFFSET_BYTES), nativeType);
    } catch (OutOfMemoryError oom) {
      throw StackClone.outOfMemoryFault();
    }
  }

  /**
   * Descriptor from the Info's own name, with only a trailing {@code
   * #<digits>} ord suffix stripped (the shape {@code pretty(id)}
   * appends). Constructor names legitimately containing {@code #} —
   * tuples {@code (,#)}, unboxed {@code (##)}, primops {@code I#} —
   * survive verbatim unless a digit ord actually follows; e.g. {@code
   * M.(,#)#2} derives to {@code M.(,#)} and {@code GHC.Types.I##3} to
   * {@code GHC.Types.I#}. No unit is fabricated: the result is exactly
   * the (possibly colon-less) name the Info carries.
   */
  private static String deriveConDesc(Info info) {
    String name = info == null || info.name == null ? "" : info.name;
    int hash = name.lastIndexOf('#');
    if (hash < 0 || hash == name.length() - 1) {
      return name;
    }
    for (int i = hash + 1; i < name.length(); i++) {
      char c = name.charAt(i);
      if (c < '0' || c > '9') {
        return name;
      }
    }
    return name.substring(0, hash);
  }

  private static NativeSegment ownerOf(ImagePair pair) {
    return (NativeSegment) pair.structAddr.owner;
  }

  private static String describeCarrier(Object carrier) {
    return carrier == null ? "null" : carrier.getClass().getName();
  }

  // ============================================================ THUNK/PAP seam
  // No-force THUNK/PAP observation gates (Goal 0024 contract §1-9). The
  // WhereFrom/Unpack gates validate through {@link #validateThunk} (every
  // check before any image/record allocation), then attach lazily via
  // {@link #attachThunkInfo} or share via {@link #papKeyAddr}. Nothing here
  // enters, forces, publishes, reverts, reads payloads, or chases.

  /** Guard for the lazy PAP image and the THUNK attach-once discipline. */
  private static final Object THUNKPAP_LOCK = new Object();

  /**
   * The ONE canonical shared PAP image (contract §2, mirrors native's single
   * {@code stg_PAP_info}; PAP descriptors are per-value so per-Info images
   * would leak). Struct {@code 0/0/25/0}: zero shape (no per-PAP shape
   * claim; PAP unpack is refused), type 25, reserved tag slot 0.
   */
  private static ImagePair papImage;

  /** A named gate refusal: the message is the full fiber-fault diagnostic. */
  static final class ThunkGateRefusal extends Exception {
    @java.io.Serial private static final long serialVersionUID = 1L;

    ThunkGateRefusal(String message) {
      super(message);
    }
  }

  /**
   * A validated THUNK observation: the copied env snapshots plus the
   * classified counts. Snapshots are captured ONCE from the live carrier
   * and copied; every length below comes from the copies.
   */
  static final class ThunkObservation {
    final long[] words;
    final Object[] refs;
    final int ptrs;
    final int nonptrs;

    ThunkObservation(long[] words, Object[] refs, int ptrs, int nonptrs) {
      this.words = words;
      this.refs = refs;
      this.ptrs = ptrs;
      this.nonptrs = nonptrs;
    }
  }

  /**
   * Canonical image for one THUNK shape (contract §2 as corrected by
   * RO-HIGH-3: NO {@code FORWARD} entry). The standard struct carries ptrs
   * u32@0, nptrs u32@4, the THUNK shape-rule native type u32@8, and the
   * reserved 0 tag u32@12. THUNK canonicality lives in {@link
   * Info#heapInfo} under {@link #THUNKPAP_LOCK} (attach-once per {@code
   * Info}; the caller rechecks there): a static strong {@code ShapeKey}
   * entry would pin {@code Info.code} and the generated {@code Code}'s
   * statics indefinitely with no lifecycle clear, violating the
   * no-guest-globals invariant. Only the storage-owner reverse registry
   * ({@link #BY_OWNER}, address-keyed, storage-only values) is updated
   * here, so key lookups still roundtrip.
   */
  static ImagePair imageForThunk(Info info, int ptrs, int nonptrs, int nativeType)
      throws StackClone.CloneFailedException {
    if (info == null || info.kind != Abi.THUNK) {
      throw new StackClone.CloneFailedException(
          StackClone.FailReason.CORRUPT_EXTENT, "thunk image needs a THUNK info");
    }
    if (ptrs < 0 || nonptrs < 0) {
      throw new StackClone.CloneFailedException(
          StackClone.FailReason.CORRUPT_EXTENT,
          "thunk image out of range: ptrs " + ptrs + " nonptrs " + nonptrs);
    }
    if (nativeType != ThunkPapLayout.thunkNativeType(ptrs, nonptrs)) {
      throw new StackClone.CloneFailedException(
          StackClone.FailReason.CORRUPT_EXTENT,
          "thunk image type " + nativeType + " mismatches shape " + ptrs + "p/" + nonptrs + "n");
    }
    ImagePair fresh =
        materializeWords(ptrs, nonptrs, nativeType, ThunkPapLayout.IMAGE_TAG_SLOT);
    BY_OWNER.put(ownerOf(fresh), fresh);
    return fresh;
  }

  /**
   * Check seam: whether the static forward map retains any entry keyed by
   * {@code info} identity. THUNK attaches must never register there
   * (RO-HIGH-3); constructor/frame canonicality keeps its existing path.
   * Package-private for the focused retention check; not primop ABI.
   */
  static boolean forwardRetains(Info info) {
    if (info == null) {
      return false;
    }
    for (ShapeKey key : FORWARD.keySet()) {
      if (key.info() == info) {
        return true;
      }
    }
    return false;
  }

  /**
   * The ONE canonical shared PAP image, published lazily under the seam
   * lock on first PAP observation. Repeated calls return the same pair.
   */
  static ImagePair imageForPap() throws StackClone.CloneFailedException {
    synchronized (THUNKPAP_LOCK) {
      if (papImage == null) {
        ImagePair fresh =
            materializeWords(0, 0, ThunkPapLayout.TAG_PAP, ThunkPapLayout.IMAGE_TAG_SLOT);
        BY_OWNER.put(ownerOf(fresh), fresh);
        papImage = fresh;
      }
      return papImage;
    }
  }

  /**
   * Lazy per-Info THUNK attach (contract §5). The caller has FULLY
   * validated the observation ({@link #validateThunk}); this method only
   * runs the attach-once discipline under the seam lock with a recheck,
   * so repeats reuse and a first malformed value (refused by the caller
   * before this call) can never choose a shape. Materializes the image,
   * publishes the entry, then attaches the heap record, exactly once;
   * the record (not a static forward entry) is the THUNK canonicality
   * point, so no global map pins the descriptor (RO-HIGH-3).
   */
  static Info.HeapInfo attachThunkInfo(Info info, int ptrs, int nonptrs)
      throws StackClone.CloneFailedException {
    Info.HeapInfo hit = info.heapInfo();
    if (hit != null) {
      return hit;
    }
    synchronized (THUNKPAP_LOCK) {
      Info.HeapInfo raced = info.heapInfo();
      if (raced != null) {
        return raced;
      }
      // Malformed-metadata prevalidation (RO-MED): the descriptor name
      // must be IPE-encodable BEFORE any image is registered, so hostile
      // retries cannot grow storage owners one orphan image per attempt.
      // The transient encoding below is validation garbage only: it is
      // discarded, registers nothing, and keys nothing strongly.
      if (info.name == null) {
        throw new StackClone.CloneFailedException(
            StackClone.FailReason.CORRUPT_EXTENT, "THUNK descriptor name is null");
      }
      try {
        encodeCString(info.name);
      } catch (IllegalArgumentException badName) {
        throw new StackClone.CloneFailedException(
            StackClone.FailReason.CORRUPT_EXTENT,
            "THUNK descriptor name not IPE-encodable: " + badName.getMessage());
      }
      int nativeType = ThunkPapLayout.thunkNativeType(ptrs, nonptrs);
      ImagePair image = imageForThunk(info, ptrs, nonptrs, nativeType);
      // Publish-before-attach (RO-HIGH): the IPE entry must be ready BEFORE
      // the volatile heapInfo release below, so any observer that sees a
      // heap record also hits the registry. A failed publish throws here,
      // leaving no record behind and therefore no permanent miss shortcut;
      // a later retry re-materializes (malformed names never reach this
      // far, so hostile retries register no images).
      IpeOps.publishThunkPapIpe(image.keyAddr, Abi.THUNK, info.name, nativeType);
      Info.HeapInfo heap =
          new Info.HeapInfo(
              image.structAddr,
              image.keyAddr,
              nativeType,
              ThunkPapLayout.NON_CONSTRUCTOR_TAG,
              ptrs,
              nonptrs,
              ThunkPapLayout.offsetsFor(ptrs, nonptrs));
      info.attachHeapInfo(heap);
      return heap;
    }
  }

  /**
   * The shared PAP key, publishing the ONE fixed generic entry lazily on
   * first PAP observation. {@link IpeRegistry#publish} is idempotent for
   * equal entries, so concurrent first observations are race-safe.
   */
  static Addr papKeyAddr() throws StackClone.CloneFailedException {
    ImagePair image = imageForPap();
    IpeOps.publishThunkPapIpe(image.keyAddr, Abi.PAP, null, ThunkPapLayout.TAG_PAP);
    return image.keyAddr;
  }

  /**
   * Full no-force validation of one THUNK observation (contract §1, §4,
   * §5). Straight-line, cheapest checks first; the volatile trust mark is
   * read before the virtual self-lookup so unmarked code is refused
   * without ever executing (RO-MED). Every refusal carries a named
   * diagnostic; NO image, record, or entry is allocated on any refusal
   * path (the env copies below are validation inputs, not published
   * state). Never reads the payload, never enters, never chases: the
   * state legs pin payload/owner identity across.
   *
   * @param primop the calling primop name for diagnostics
   *     ({@code whereFrom#} or {@code unpackClosure#})
   */
  static ThunkObservation validateThunk(Thunk t, String primop) throws ThunkGateRefusal {
    Info info = t.info;
    if (info == null || info.kind != Abi.THUNK) {
      throw new ThunkGateRefusal("REFUSED: " + primop + " on a THUNK carrier without a THUNK info");
    }
    int state = t.stateAcquire();
    if (state == Thunk.BLACKHOLE) {
      throw new ThunkGateRefusal(
          "REFUSED: " + primop + " on a THUNK in BLACKHOLE state (no entry, no wait)");
    }
    if (state == Thunk.INDIRECTION) {
      throw new ThunkGateRefusal(
          "REFUSED: " + primop + " on a THUNK in INDIRECTION state (no chase)");
    }
    if (state != Thunk.UNEVALUATED) {
      throw new ThunkGateRefusal(
          "REFUSED: " + primop + " on a THUNK in unknown state " + state);
    }
    if (t.caf) {
      throw new ThunkGateRefusal(
          "REFUSED: "
              + primop
              + " on a CAF/static thunk: THUNK_STATIC semantics outstanding");
    }
    Code code = info.code;
    if (code == null) {
      throw new ThunkGateRefusal(
          "REFUSED: " + primop + " on a THUNK with null code (" + info.name + ")");
    }
    long[] words = t.words().clone();
    Object[] refs = t.refs().clone();
    if (words.length != info.wordArgs || refs.length != info.refArgs) {
      throw new ThunkGateRefusal(
          "REFUSED: "
              + primop
              + " on a THUNK with env drift: captured "
              + words.length
              + "w/"
              + refs.length
              + "r but Info "
              + info.name
              + " declares "
              + info.wordArgs
              + "w/"
              + info.refArgs
              + "r");
    }
    if (!ThunkPapLayout.widthGateSatisfied(words.length, info.captureWordsFullWidth)) {
      throw new ThunkGateRefusal(
          "REFUSED: "
              + primop
              + " on a THUNK with "
              + words.length
              + " word lane(s) of unproven width"
              + " (per-site full-width proof missing for "
              + info.name
              + ")");
    }
    for (int i = 0; i < refs.length; i++) {
      Object slot = refs[i];
      if (!ThunkPapLayout.isGuestPointer(slot)) {
        throw new ThunkGateRefusal(
            "REFUSED: "
                + primop
                + " on a THUNK with a non-pointer env slot "
                + i
                + " ("
                + (slot == null ? "null" : slot.getClass().getName())
                + ")");
      }
    }
    // Trust-before-lookup (RO-MED): the volatile mark is read FIRST so
    // unmarked (untrusted) code is refused WITHOUT invoking its virtual
    // info() — untrusted code must never execute as a side effect of
    // observation. Only marked code reaches the canonical self-lookup,
    // and only RuntimeException there refuses (Errors propagate: never
    // invoked on unmarked code, never hidden on marked code).
    if (!code.isTrusted()) {
      throw new ThunkGateRefusal(
          "REFUSED: "
              + primop
              + " on a THUNK whose code is unmarked (Linker never trusted "
              + info.name
              + ")");
    }
    Info seen;
    try {
      seen = code.info(info.label);
    } catch (RuntimeException lookupFailed) {
      throw new ThunkGateRefusal(
          "REFUSED: "
              + primop
              + " on a THUNK whose info self-lookup failed ("
              + info.name
              + "): "
              + lookupFailed);
    }
    if (seen == null) {
      throw new ThunkGateRefusal(
          "REFUSED: "
              + primop
              + " on a THUNK with unregistered info "
              + info.name
              + " (label "
              + info.label
              + " resolves to no descriptor)");
    }
    if (seen != info) {
      throw new ThunkGateRefusal(
          "REFUSED: "
              + primop
              + " on a THUNK with info self-lookup mismatch ("
              + info.name
              + " label "
              + info.label
              + " resolves to a different descriptor)");
    }
    return new ThunkObservation(words, refs, ThunkPapLayout.ptrCount(refs), words.length);
  }
}
