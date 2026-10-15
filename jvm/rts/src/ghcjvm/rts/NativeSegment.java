// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.lang.foreign.Arena;
import java.lang.foreign.MemorySegment;
import java.lang.foreign.ValueLayout;
import java.nio.ByteBuffer;
import java.nio.ByteOrder;
import java.util.Map;
import java.util.concurrent.atomic.AtomicBoolean;

/**
 * Native storage through JDK FFM (Goal 0011 / ADR 0005). Allocated segments
 * own their arena; ByteArray's borrowed direct-buffer views retain storage
 * through an automatic FFM scope and cannot be explicitly closed. No Unsafe.
 * Arena/segment references are storage-only leaf edges (ADR 0019), with no
 * ByteArray, Pin or guest-closure backreference.
 */
public final class NativeSegment implements AutoCloseable {
  private final Arena arena; // null for borrowed direct-buffer storage
  private final MemorySegment segment;
  /** CAS close: concurrent closers must not double-close the arena (MM-6). */
  private final AtomicBoolean closed = new AtomicBoolean(false);

  public NativeSegment(long bytes) {
    // Shared arena: BoundThread / foreign carriers must observe the same segment
    // (W1.14 / MM-6). Confined arenas throw WrongThreadException off-creator.
    this.arena = Arena.ofShared();
    this.segment = arena.allocate(bytes);
  }

  private NativeSegment(MemorySegment borrowed) {
    this.arena = null;
    this.segment = borrowed;
  }

  /**
   * Trusted package-private bridge for ByteArray's allocateDirect storage
   * only; not an adapter for externally scoped/mapped buffers. A duplicate
   * normalized to the full direct capacity fixes the span independently of
   * logical length and later buffer-position/limit changes. ofBuffer aliases
   * the bytes without copying, and its automatic scope keeps the buffer/storage
   * reachable while this segment or its slices remain reachable.
   */
  static NativeSegment borrowPinnedBuffer(ByteBuffer buffer) {
    if (!buffer.isDirect() || buffer.isReadOnly()) {
      throw new IllegalArgumentException("borrowed pinned storage must be a writable direct buffer");
    }
    return new NativeSegment(MemorySegment.ofBuffer(buffer.duplicate().clear()));
  }

  /**
   * Trusted narrow factory (F-A2): a private automatic-lifetime native
   * copy of {@code bytes}, exposed only through the public FFM read-only
   * view. The trusted in-package producer passes finished CString bytes
   * (typically NUL-terminated UTF-8); the copy keeps this owner
   * independent of the caller's array. Automatic scope means no
   * manual close (close refuses, as for borrowed storage) and no
   * close-leak; guest stores fail closed through the FFM read-only
   * guard. There is no guest-closure, ByteArray, Pin, snapshot, or
   * guest-identity metadata on this owner.
   */
  static NativeSegment readOnlyBytes(byte[] bytes) {
    if (bytes == null) {
      throw new IllegalArgumentException("read-only bytes must not be null");
    }
    Arena arena = Arena.ofAuto();
    MemorySegment mem = arena.allocate(bytes.length, 1);
    if (bytes.length > 0) {
      mem.asSlice(0, bytes.length).copyFrom(MemorySegment.ofArray(bytes));
    }
    return new NativeSegment(mem.asReadOnly());
  }

  static NativeSegment readOnlyCString(byte[] bytes) {
    if (bytes == null) {
      throw new IllegalArgumentException("read-only CString bytes must not be null");
    }
    return readOnlyBytes(bytes);
  }

  /** One immutable registered cell: target storage, offset, expected raw bits. */
  static record PointerCell(NativeSegment target, long targetOffset, long expectedBits) {}

  /** Immutable completed table for one source owner, keyed by cell byte offset. */
  static record PointerCellTable(Map<Long, PointerCell> cells) {}

  /**
   * F-A2 source-owner-scoped immutable pointer-cell table (null when none
   * installed). The table lives ON this source owner — never in a static
   * registry — so self-pointer and cross-owner cycles are ordinary unrooted
   * object graphs that collect once the owners are dropped; there is no
   * global strong raw-pointer map and no weak-key map whose strong values
   * could retain their own keys. The volatile reference is the
   * release/acquire publication edge: the trusted producer release-publishes
   * a completed immutable table after writing the raw words, and the load
   * path acquires it before the raw load on every path (including the zero
   * path), so the load observes the registered words. Entries hold only
   * target segments, offsets, and expected bits — never guest closures,
   * ByteArrays, Pins, snapshots, or guest Addr identity objects.
   */
  private volatile PointerCellTable pointerCells;

  /** Acquire the published table (null when none installed). */
  PointerCellTable pointerCells() {
    return pointerCells;
  }

  /** Release-publish a completed immutable table for this source owner. */
  void setPointerCells(PointerCellTable table) {
    pointerCells = table;
  }

  /** One immutable registered lifted cell: the stored StablePtr carrier. */
  static record StablePtrCell(StableTable.StablePtr carrier) {}

  /** Immutable completed lifted table for one source owner, keyed by cell byte offset. */
  static record StablePtrCellTable(Map<Long, StablePtrCell> cells) {}

  /**
   * F-STAB source-owner-scoped immutable lifted-cell table (null when none
   * installed). Separate from {@link #pointerCells} (Option B): the F-A2
   * table stays storage-only while this table's cell-to-carrier edges are
   * classified SEMANTIC-ROOT (Goal 0027 reachability enumerates them).
   * Same publication discipline: the trusted producer release-publishes a
   * completed immutable table, and lifted loads acquire it before
   * observing. Cross-kind reads refuse structurally (each load consults
   * only its own table). No static registry: dropping the source releases
   * the cell retention.
   */
  private volatile StablePtrCellTable liftedCells;

  /** Acquire the published lifted table (null when none installed). */
  StablePtrCellTable liftedCells() {
    return liftedCells;
  }

  /** Release-publish a completed immutable lifted table for this source owner. */
  void setLiftedCells(StablePtrCellTable table) {
    liftedCells = table;
  }

  public MemorySegment segment() {
    requireOpen();
    return segment;
  }

  /** Absolute FFM address of offset 0 (open owner only). */
  public long baseAddress() {
    requireOpen();
    return segment.address();
  }

  public long byteSize() {
    return segment.byteSize();
  }

  public void setByte(long offset, byte v) {
    requireOpen();
    segment.set(ValueLayout.JAVA_BYTE, offset, v);
  }

  /**
   * Fill {@code [offset, offset+len)} with {@code v} ({@code setAddrRange#}
   * range fill). Bounds refuse before any write ({@link IndexOutOfBoundsException});
   * the FFM slice fill is additionally span-checked. Byte fill is endian-free.
   */
  public void fill(long offset, long len, byte v) {
    requireOpen();
    long size = segment.byteSize();
    if (offset < 0 || len < 0 || offset > size || len > size - offset) {
      throw new IndexOutOfBoundsException("fill " + offset + "+" + len + " over " + size);
    }
    segment.asSlice(offset, len).fill(v);
  }

  public byte getByte(long offset) {
    requireOpen();
    return segment.get(ValueLayout.JAVA_BYTE, offset);
  }

  /**
   * 32-bit accesses use the ByteArray native order (little-endian) with no
   * alignment requirement, matching the host loads GHC emits for
   * {@code readWideCharOffAddr#} on LE platforms (pinned-oracle
   * differential, HELLO-WIDECHAR).
   */
  private static final ValueLayout.OfInt INT_LE_UNALIGNED =
      ValueLayout.JAVA_INT_UNALIGNED.withOrder(ByteOrder.LITTLE_ENDIAN);

  private static final ValueLayout.OfShort SHORT_LE_UNALIGNED =
      ValueLayout.JAVA_SHORT_UNALIGNED.withOrder(ByteOrder.LITTLE_ENDIAN);

  private static final ValueLayout.OfLong LONG_LE_UNALIGNED =
      ValueLayout.JAVA_LONG_UNALIGNED.withOrder(ByteOrder.LITTLE_ENDIAN);

  /**
   * 32-bit little-endian load at a byte offset (open owner only).
   * Out-of-span offsets fault via FFM ({@link IndexOutOfBoundsException});
   * misaligned offsets read (host x86-64/AArch64 semantics).
   */
  public int getInt(long offset) {
    requireOpen();
    return segment.get(INT_LE_UNALIGNED, offset);
  }

  /** Plain 32-bit LE store at an unaligned byte offset; FFM checks the span. */
  public void setInt(long offset, int bits) {
    requireOpen();
    if (segment.isReadOnly()) {
      throw new IllegalStateException("REFUSED: word32 store over a read-only NATIVE segment");
    }
    segment.set(INT_LE_UNALIGNED, offset, bits);
  }

  /** Signed 16-bit LE load at an unaligned byte offset; FFM checks the span. */
  public short getShort(long offset) {
    requireOpen();
    return segment.get(SHORT_LE_UNALIGNED, offset);
  }

  /** Plain 16-bit LE store at an unaligned byte offset; FFM checks the span. */
  public void setShort(long offset, short bits) {
    requireOpen();
    segment.set(SHORT_LE_UNALIGNED, offset, bits);
  }

  /** 64-bit LE load at an unaligned byte offset; FFM checks the span. */
  public long getLong(long offset) {
    requireOpen();
    return segment.get(LONG_LE_UNALIGNED, offset);
  }

  /** Plain 64-bit LE store at an unaligned byte offset; FFM checks the span. */
  public void setLong(long offset, long bits) {
    requireOpen();
    segment.set(LONG_LE_UNALIGNED, offset, bits);
  }

  public Addr addr(long offset) {
    requireOpen();
    return Addr.nativeAddr(this, offset);
  }

  public boolean isClosed() {
    return closed.get();
  }

  private void requireOpen() {
    if (closed.get()) {
      throw new IllegalStateException("use-after-close");
    }
  }

  @Override
  public synchronized void close() {
    // Refuse before CAS: a failed borrowed close must not revoke existing Addr
    // values or pretend that the automatic FFM scope has been closed.
    if (arena == null) {
      throw new IllegalStateException("REFUSED: borrowed pinned storage cannot be closed");
    }
    // Safe-io lifetime hook (frozen protocol): the lease consult and the
    // CAS below are atomic under this monitor against acquire's
    // closed-check-then-increment, so storage with an in-flight (queued or
    // worker-claimed) safe-io request can never close. A leaked lease fails
    // closed loudly; it never silently unpins storage.
    int leased = NativeOpLease.leasedCount(this);
    if (leased > 0) {
      throw new IllegalStateException(
          "REFUSED: NativeSegment close with " + leased + " in-flight safe-io leases");
    }
    if (closed.compareAndSet(false, true)) {
      try {
        arena.close();
      } catch (RuntimeException | Error failure) {
        // Shared FFM arenas refuse to close while a downcall is accessing a
        // segment. Restore the logical owner state when the scope stayed live,
        // so access and a later close retry remain possible. If close invalidated
        // the scope before a cleanup failure, keep the owner revoked.
        if (arena.scope().isAlive()) {
          closed.set(false);
        }
        throw failure;
      }
    }
  }
}
