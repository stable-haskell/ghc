// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.lang.foreign.MemorySegment;
import java.lang.reflect.Field;
import java.util.Map;

/**
 * S3 ByteArray↔Addr copies (Goal 0024 W5): {@code copyByteArrayToAddr#},
 * {@code copyMutableByteArrayToAddr#}, and {@code copyAddrToByteArray#} over
 * the frozen S2/S3 copy-profile binding: native destinations; STATIC source
 * including the NUL terminator lawful; PURE refused; closed/bounds refused;
 * zero-length end-exact OK and past-end refused; cross-owner lawful; ByteArray
 * sources snapshot under the Pin monitor; no unlocked destination writes.
 *
 * <p>Pinned vendor shapes ({@code primops/vendor/primops.txt.pp}:2164-2198):
 * {@code ByteArray# -> Int# -> Addr# -> Int# -> State# s -> State# s},
 * {@code MutableByteArray# s -> Int# -> Addr# -> Int# -> State# s -> State# s},
 * and {@code Addr# -> MutableByteArray# s -> Int# -> Int# -> State# s ->
 * State# s}. Each Spec has five args and one {@code VOID} result; no poly;
 * ordinary emitters; no control effect; parks false (source keeps its
 * {@code ReadWriteEffect}).
 *
 * <p>{@link #toAddr(Object, long, Object, long)} serves both frozen and
 * mutable source rows: it bulk-copies the requested source range straight
 * into checked native storage, which validates the span against the
 * logical length and moves the bytes under ONE source-Pin acquisition
 * (ADR 0022 D2: no separate {@code payload()} + {@code length()}
 * acquisitions, whose bound could cover a different state than the copy).
 * {@link #fromAddr(Object, Object, long, long)} bulk-copies the checked
 * native/STATIC snapshot into the destination through the {@code ByteArray}
 * bulk helper, so destination bounds, the mutable-only rule (frozen
 * destinations refuse), and the Pin discipline stay owned by {@code
 * ByteArray}. No staging {@code ByteArray}, no per-byte loops, no shared
 * {@code ByteArray} edit or ordering change; direct unlocked
 * destination-segment writes are never performed. Both spans are
 * validated before any mutation. The vendor "Addr must not point into
 * the ByteArray" precondition stays unchecked, per vendor.
 *
 * <p>Bounds follow the S2/F-B1 precedent: negative offsets and lengths
 * refuse, zero-length ranges accept end-exact bases and refuse past-end
 * ones, arithmetic is overflow-checked, and overruns refuse before any
 * write. FFM span faults surface as {@code IndexOutOfBoundsException};
 * profile/carrier/closed violations surface as loud {@code REFUSED}
 * diagnostics ({@code IllegalStateException}, wrong carrier type as {@code
 * IllegalArgumentException}).
 *
 * <p>Note [B3 Primops-CAS Inline Budget]: every refusal diagnostic
 * concatenation in the hot {@link #toAddr}/{@link #fromAddr} entries and
 * their span guards lives in the cold builders at the bottom of this file,
 * so the hot bulk-copy entries carry zero {@code invokedynamic} string
 * concatenation and stay within HotSpot C2's {@code FreqInlineSize} budget.
 * Messages are byte-identical to the pre-B3 inline strings; refusal order,
 * span checks, and the Pin discipline are untouched.
 */
public final class ByteArrayAddrCopyOps {
  private ByteArrayAddrCopyOps() {}

  /**
   * Note [Empty-copy probe segment]
   * ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
   * Both empty-copy probes below ({@code copyAddrToByteArray#} on a pure
   * null token with length zero, and the zero-length STATIC validation
   * probe) run the destination through the real {@link ByteArray}
   * bulk path with {@code n == 0} so frozen, bounds, and lifted-cell
   * refusals behave exactly as a one-byte copy would. The source span is
   * never read (the bulk path returns before touching it), so every probe
   * shares this single zero-length segment instead of wrapping a fresh
   * {@code byte[0]} per call. Sharing is sound across threads: the
   * segment is never read, written, or closed, and zero-length slices
   * carry no mutable state. This is a pure allocation saving on an
   * already-validated path (INV-QUAL-006: no benchmark, symbol, or
   * constant special-casing; the fast path is taken by every empty
   * copy regardless of caller).
   */
  private static final MemorySegment EMPTY_PROBE_SEGMENT =
      MemorySegment.ofArray(new byte[0]);

  /**
   * Note [Pinned-Contents Word Lane] (Wave 302)
   * ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
   * {@code NativeSegment} carries no borrowed-pinned predicate: arena-owned
   * segments hold a non-null {@code Arena}, every borrowed direct-buffer
   * owner holds null (see the {@code arena} field contract there). The
   * pinned-{@code ByteArray} contents owners are exactly the non-external,
   * non-libc borrows, so this one cached field lookup distinguishes them
   * from arena-owned segments without a new {@code NativeSegment} surface.
   * A lookup failure fails closed: the probe reports not-applicable and
   * the caller keeps the strict F-A2 refusal.
   */
  private static final Field ARENA_FIELD = arenaField();

  private static Field arenaField() {
    try {
      Field f = NativeSegment.class.getDeclaredField("arena");
      f.setAccessible(true);
      return f;
    } catch (ReflectiveOperationException | RuntimeException e) {
      return null;
    }
  }

  /**
   * Pinned-contents pointer-word probe for {@link OffAddrPointerOps}
   * ({@code index}/{@code readWord8OffAddrAsAddr#} over a
   * {@code mutableByteArrayContents#} / {@code byteArrayContents#} base):
   * returns the resolved word when {@code base} sits on borrowed pinned
   * {@code ByteArray} storage, else {@code null} (not applicable; the
   * caller keeps its exact strict refusal).
   *
   * <p>The resolution mirrors the {@link ByteArrayPointerOps} logical
   * lane through {@link Addr#resolveByteArrayWord}: lifted intersections
   * and partial registered-cell overlaps refuse, an exactly registered
   * cell keeps native provenance, and an unregistered nonzero word
   * reinterprets as the pure token it was written from (the native
   * {@code UnalignedAddrPrimOps} {@code Addr#} arm writes
   * {@code nullPtr + int} bits and reads them back equal). A zero word
   * reports not-applicable so shape checks precede the zero rule exactly
   * as on the strict lane. Out-of-span, overflow, closed, external/libc
   * and arena-owned bases likewise report not-applicable.
   */
  static Addr readPinnedContentsWord(Addr base, long byteOffset) {
    if (!(base.owner instanceof NativeSegment seg)
        || seg.isExternalBorrow()
        || seg.isLibcHeapBorrow()
        || seg.isClosed()
        || ARENA_FIELD == null) {
      return null;
    }
    final Object arena;
    try {
      arena = ARENA_FIELD.get(seg);
    } catch (ReflectiveOperationException | RuntimeException e) {
      return null;
    }
    // Typed-store participation gate: the lane applies only after a typed
    // pointer store through OffAddrPointerOps installed the empty-table
    // marker (or a real registered cell) on this owner. Numeric-only
    // storage (writeInt64OffAddr# and kin) keeps the strict pointer-lane
    // refusal; its reinterpretation lane is ByteArrayPointerOps.
    if (arena != null || seg.pointerCells() == null) {
      return null;
    }
    final long at;
    try {
      at = Math.addExact(base.token, byteOffset);
    } catch (ArithmeticException e) {
      return null;
    }
    if (at < 0 || at > seg.byteSize() - 8L) {
      return null;
    }
    Addr resolved = Addr.resolveByteArrayWord(seg, at, 0L);
    if (resolved.profile() != Addr.Profile.NATIVE) {
      return resolved.token == 0L ? null : Addr.pure(resolved.token);
    }
    return resolved;
  }

  /**
   * Typed-store participation marker for {@link #readPinnedContentsWord}:
   * after a successful typed pointer store through {@link
   * OffAddrPointerOps} on a pinned-contents base whose table the store
   * left null (pure/zero words register no cell), publish the empty
   * table from {@code fromValidatedMap} so later reads on this owner
   * take the pinned-contents lane. Arena-owned, external/libc, closed
   * and already-tabled owners are untouched; a failed store never
   * reaches this call. The empty table registers no cells: every
   * consumer observes the same empty cell set as the null table.
   */
  static void markPinnedContentsTypedStore(Addr base) {
    if (!(base.owner instanceof NativeSegment seg)
        || seg.isExternalBorrow()
        || seg.isLibcHeapBorrow()
        || seg.isClosed()
        || seg.pointerCells() != null
        || ARENA_FIELD == null) {
      return;
    }
    final Object arena;
    try {
      arena = ARENA_FIELD.get(seg);
    } catch (ReflectiveOperationException | RuntimeException e) {
      return;
    }
    if (arena == null) {
      seg.setPointerCells(NativeSegment.PointerCellTable.fromValidatedMap(Map.of()));
    }
  }

  /**
   * {@code copyByteArrayToAddr#} / {@code copyMutableByteArrayToAddr#}: copy
   * {@code len} bytes from {@code src[srcOff, srcOff+len)} to the native
   * span at {@code dst} (JVM descriptor
   * {@code (Ljava/lang/Object;JLjava/lang/Object;J)V}).
   */
  public static void toAddr(Object src, long srcOff, Object dst, long len) {
    ByteArray s = asBA(src);
    Addr d = asAddr(dst);
    // D-141: no zero-length early return: the destination profile/span
    // refusal below still runs on empty ranges (end-exact OK, past-end
    // refused), matching AddrCopyOps.copyImpl.
    if (Boolean.getBoolean("ghcjvm.checkPrimBounds")) {
      if (len > 0 && s.sharesNativeOwner(d)
          && Math.max(srcOff, d.token) < Math.min(srcOff + len, d.token + len)) {
        throw new IndexOutOfBoundsException("memcpy range overlap");
      }
    }
    int off = checkedSize(srcOff);
    if (len < 0) {
      throw failNegativeLength("toAddr", len);
    }
    int n = checkedLen(len);
    NativeSegment seg = checkedNativeDst(d, n);
    // D-108: refuse a destination span intersecting a registered lifted
    // cell before writing, like AddrCopyOps.copyImpl.
    d.refuseIfLiftedIntersect("copyByteArrayToAddr#", d.token, n);
    // Capacity pre-refusal (no Pin needed: capacity is final and always
    // covers the logical length, so off+n past capacity is definitely out
    // of span). This only ever refuses; the authoritative logical-length
    // bound stays inside the bulk copy below. It keeps absurd lengths
    // from sizing anything before the span is proven.
    if (n > s.capacity() - off) {
      throw new IndexOutOfBoundsException("toAddr src range overruns span");
    }
    // ADR 0022 D2: the bulk copy binds the source span bound and the
    // source bytes under ONE source-Pin acquisition, straight into the
    // checked native span — no staging array, no temporary ByteArray.
    // The zero-length range still validates under the Pin.
    // B3-BULK: the destination owner was validated open in this same
    // operation (checkedNativeDst), so the transfer folds the live segment
    // directly instead of re-checking openness per call (same-operation
    // W8-4 contract); FFM span faults stay as backstop.
    s.copyRangeToSegment(off, seg.segmentOpen(), d.token, n);
  }

  /**
   * {@code copyAddrToByteArray#}: copy {@code len} bytes from the native or
   * STATIC span at {@code src} to {@code dst[dstOff, dstOff+len)} (JVM
   * descriptor {@code (Ljava/lang/Object;Ljava/lang/Object;JJ)V}).
   */
  public static void fromAddr(Object src, Object dst, long dstOff, long len) {
    Addr s = asAddr(src);
    ByteArray d = asBA(dst);
    // D-141: no zero-length early return: source profile/span validation
    // below still runs on empty ranges (end-exact OK, past-end refused),
    // matching AddrCopyOps.copyImpl.
    if (Boolean.getBoolean("ghcjvm.checkPrimBounds")) {
      if (len > 0 && d.sharesNativeOwner(s)
          && Math.max(s.token, dstOff) < Math.min(s.token + len, dstOff + len)) {
        throw new IndexOutOfBoundsException("memcpy range overlap");
      }
    }
    int off = checkedSize(dstOff);
    if (len < 0) {
      throw failNegativeLength("fromAddr", len);
    }
    int n = checkedLen(len);
    if (s.profile() == Addr.Profile.PURE) {
      // B3-BULK: the pure-token arm lives in fromPure so the hot native
      // tail stays within the C2 inline budget; refusal order and
      // diagnostics are unchanged (PURE still precedes STATIC/NATIVE).
      fromPure(s, d, off, n);
      return;
    }
    if (s.profile() == Addr.Profile.STATIC) {
      // B3-BULK: the literal/NUL arm lives in fromStatic so the hot
      // native tail above stays within the C2 inline budget; refusal order
      // and diagnostics are unchanged (STATIC still precedes NATIVE).
      fromStatic(s, d, off, n);
      return;
    }
    if (!(s.owner instanceof NativeSegment seg) || seg.isClosed()) {
      throw refuseSrcClosed();
    }
    long size = seg.byteSize();
    if (s.token < 0 || s.token > size) {
      throw failSrcBase(s.token);
    }
    if ((long) n > size - s.token) {
      throw failSrcOverrun();
    }
    // No staging: bulk transfer straight into the destination ByteArray.
    // B3-BULK: the source owner was validated open in this same operation
    // above, so the transfer folds the live segment directly instead of
    // re-checking openness per call (same-operation W8-4 contract); FFM
    // span faults stay as backstop.
    d.copyFromSegment(off, seg.segmentOpen(), s.token, n);
  }

  /**
   * B3-BULK: cold pure-token arm of {@link #fromAddr}, outlined so the hot
   * native tail fits the C2 inline budget. Runs at exactly the same point
   * in the refusal order (before STATIC/NATIVE) with identical diagnostics;
   * the D-141/D-157 empty-copy probe semantics are unchanged.
   */
  private static void fromPure(Addr s, ByteArray d, int off, int n) {
    if (s.token == 0L && n == 0) {
      // Data.ByteString.empty is BS nullAddr# Dummy 0: BS.concat / BS.append
      // issues copyAddrToByteArray# nullAddr# dst dstOff 0# for empty chunks.
      // Still validate destination bounds and frozen mutability (D-141/D-157).
      if ((long) off > (long) d.length()) {
        throw new IndexOutOfBoundsException("fromAddr dst range overruns span");
      }
      // See Note [Empty-copy probe segment].
      d.copyFromSegment(off, EMPTY_PROBE_SEGMENT, 0, 0);
      return;
    }
    throw new IllegalStateException("REFUSED: fromAddr on a pure Addr# token");
  }

  /**
   * B3-BULK: cold STATIC-source arm of {@link #fromAddr}, outlined so the
   * hot native tail fits the C2 inline budget. Runs at exactly the same
   * point in the refusal order (after PURE, before NATIVE) with identical
   * diagnostics; the no-staging bulk transfer, the D-157 full-range
   * pre-validation, and the D-141 terminator rule are unchanged.
   */
  private static void fromStatic(Addr s, ByteArray d, int off, int n) {
    // No staging: bulk-copy the literal part straight into the
    // destination, then the single NUL terminator when covered.
    // B3-BULK: the literal length and its array wrapper are each read once
    // into locals shared by the span check, the head split, and both bulk
    // transfers below — no recomputed payload.length and no second
    // MemorySegment wrapper on the terminator-only arm.
    byte[] payload = (byte[]) s.owner;
    long start = s.token;
    if (start < 0) {
      throw coldStaticBase(start);
    }
    int payloadLen = payload.length;
    long end;
    try {
      end = Math.addExact(start, (long) n);
    } catch (ArithmeticException e) {
      throw new IndexOutOfBoundsException("fromAddr static src range overruns span");
    }
    if (end > (long) payloadLen + 1) {
      throw new IndexOutOfBoundsException("fromAddr static src range overruns span");
    }
    // D-157: pre-validate the FULL destination range — including the NUL
    // terminator byte when covered — and the frozen/mutability refusal
    // BEFORE any payload byte is stored (overflow-safe: off/n are
    // non-negative ints, summed as longs). A destination that fits the
    // literal but not the NUL must be left completely unchanged.
    long fullEnd = (long) off + (long) n;
    if (fullEnd > (long) d.length()) {
      throw new IndexOutOfBoundsException("fromAddr dst range overruns span");
    }
    // Zero-length probe through the real bulk path: runs mutate() (frozen
    // refusal) and the destination-base bound with no store.
    // See Note [Empty-copy probe segment].
    d.copyFromSegment(off, EMPTY_PROBE_SEGMENT, 0, 0);
    int head = (int) Math.max(0L, Math.min((long) n, (long) payloadLen - start));
    if (n == 0) {
      // D-141: zero-length copies validate the destination but never write
      // a NUL byte (end-exact after the terminator must not write at off-1).
      return;
    }
    MemorySegment payloadSeg = MemorySegment.ofArray(payload);
    if (head > 0) {
      d.copyFromSegment(off, payloadSeg, start, head);
    } else {
      // Terminator-only: still validate the destination.
      d.copyFromSegment(off, payloadSeg, start, 0);
    }
    if (head < n) {
      d.writeInt8(off + head, (byte) 0);
    }
  }

  // See Note [B3 Gc Memory Inline Budget]: cold static-source base
  // refusal, outlined so the hot literal/NUL transfer carries zero
  // invokedynamic string concatenation. Message byte-identical.
  private static IndexOutOfBoundsException coldStaticBase(long start) {
    return new IndexOutOfBoundsException(
        "fromAddr static src base out of span: ".concat(Long.toString(start)));
  }

  /** NATIVE-only destination span check (STATIC/PURE/closed/bounds refused). */
  private static NativeSegment checkedNativeDst(Addr d, int n) {
    if (d.profile() == Addr.Profile.STATIC) {
      throw refuseStaticDst();
    }
    if (d.profile() != Addr.Profile.NATIVE) {
      throw refuseWrongProfileDst(d.profile());
    }
    if (!(d.owner instanceof NativeSegment seg) || seg.isClosed()) {
      throw refuseDstClosed();
    }
    long size = seg.byteSize();
    if (d.token < 0 || d.token > size) {
      throw failDstBase(d.token);
    }
    if ((long) n > size - d.token) {
      throw failDstOverrun();
    }
    return seg;
  }

  private static ByteArray asBA(Object o) {
    if (!(o instanceof ByteArray ba)) {
      throw failNotByteArray(o);
    }
    return ba;
  }

  private static Addr asAddr(Object o) {
    if (!(o instanceof Addr a)) {
      throw failNotAddr(o);
    }
    return a;
  }

  /** Int-sized offsets ({@code ByteArrayOps.checkSize} precedent). */
  private static int checkedSize(long n) {
    if (n < 0) {
      throw failSizeRange(n);
    }
    try {
      return Math.toIntExact(n);
    } catch (ArithmeticException e) {
      throw failSizeOverflow(n);
    }
  }

  /** Snapshot lengths are int-sized ({@code ByteArrayOps.checkSize} precedent). */
  private static int checkedLen(long len) {
    try {
      return Math.toIntExact(len);
    } catch (ArithmeticException e) {
      throw failLenOverflow(len);
    }
  }

  // See Note [B3 Primops-CAS Inline Budget]: cold refusal builders. Each is
  // a single throw site reached only on refusal, so the hot bulk-copy
  // entries above carry zero invokedynamic string concatenation. Messages
  // byte-identical to the pre-B3 inline strings (fixed op names included).

  private static IndexOutOfBoundsException failNegativeLength(String op, long len) {
    return new IndexOutOfBoundsException(op + " negative length: " + len);
  }

  private static IllegalStateException refuseSrcClosed() {
    return new IllegalStateException("REFUSED: fromAddr src owner closed or missing");
  }

  private static IndexOutOfBoundsException failSrcBase(long token) {
    return new IndexOutOfBoundsException("fromAddr src base out of span: " + token);
  }

  private static IndexOutOfBoundsException failSrcOverrun() {
    return new IndexOutOfBoundsException("fromAddr src range overruns span");
  }

  private static IllegalStateException refuseStaticDst() {
    return new IllegalStateException("REFUSED: toAddr on a static Addr# byte region");
  }

  private static IllegalStateException refuseWrongProfileDst(Addr.Profile have) {
    return new IllegalStateException(
        "REFUSED: wrong-profile Addr op: have " + have + " want NATIVE");
  }

  private static IllegalStateException refuseDstClosed() {
    return new IllegalStateException("REFUSED: toAddr dst owner closed or missing");
  }

  private static IndexOutOfBoundsException failDstBase(long token) {
    return new IndexOutOfBoundsException("toAddr dst base out of span: " + token);
  }

  private static IndexOutOfBoundsException failDstOverrun() {
    return new IndexOutOfBoundsException("toAddr dst range overruns span");
  }

  private static IllegalArgumentException failNotByteArray(Object o) {
    return new IllegalArgumentException("not a ByteArray: " + o);
  }

  private static IllegalArgumentException failNotAddr(Object o) {
    return new IllegalArgumentException("not an Addr: " + o);
  }

  private static IndexOutOfBoundsException failSizeRange(long n) {
    return new IndexOutOfBoundsException("size " + n);
  }

  private static ArithmeticException failSizeOverflow(long n) {
    return new ArithmeticException("size " + n);
  }

  private static ArithmeticException failLenOverflow(long len) {
    return new ArithmeticException("length " + len);
  }
}
