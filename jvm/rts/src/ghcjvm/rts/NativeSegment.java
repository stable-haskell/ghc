// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.lang.foreign.Arena;
import java.lang.foreign.MemorySegment;
import java.lang.foreign.ValueLayout;
import java.lang.invoke.MethodHandles;
import java.lang.invoke.VarHandle;
import java.nio.ByteBuffer;
import java.nio.ByteOrder;
import java.util.Map;

/**
 * Native storage through JDK FFM (Goal 0011 / ADR 0005). Allocated segments
 * own their arena; ByteArray's borrowed direct-buffer views retain storage
 * through an automatic FFM scope and cannot be explicitly closed. No Unsafe.
 * Arena/segment references are storage-only leaf edges (ADR 0019), with no
 * ByteArray, Pin or guest-closure backreference.
 *
 * <p>Goal 0024 narrow-Addr gate: every owner carries one {@link AtomicStorage}
 * — a proven aligned physical envelope plus the dedicated storage-only gate
 * for its allocation. Direct owners allocate a {@code roundUp4} envelope with
 * a proven 8-aligned base and expose the exact logical span as a prefix slice,
 * so public extents ({@link #byteSize}, FFM span checks) stay exact while
 * every in-span narrow lane's cover lies inside the envelope. Trusted
 * {@code ByteArray} borrowing passes the proven envelope with the identical
 * allocation gate; raw one-argument borrows keep the exact span as their own
 * unpadded envelope. Participating guest atomics synchronize on the gate
 * (Pin/source-owner monitor {@code ->} gate, never reversed); see {@link
 * AtomicStorage} for the ordering contract.
 */
public final class NativeSegment implements AutoCloseable {
  private final Arena arena; // null for borrowed direct-buffer storage
  private final MemorySegment segment;
  private final boolean externalBorrow;
  /** D-069/D-083: libc-heap borrow (calloc/malloc/realloc/...) — freeable via libc free. */
  private final boolean libcHeapBorrow;
  /** D-109/D-137: set when C may have written through this owner (downcall arg or external borrow). */
  private volatile boolean nativeTouched;
  /**
   * W13-3 slim close flag: a plain volatile int (0 open, 1 closed) with a
   * static VarHandle CAS, replacing the separate AtomicBoolean heap object
   * (JFR 11.9% isClosed hotspot). One volatile read on the hot path, no
   * extra object or pointer chase per byte read/write.
   */
  private volatile int closed;
  /**
   * W20-5 plain liveness mirror of {@link #closed} for the
   * {@code SP_SINGLE_CAPABILITY} scalar fast path. Written on every
   * close-claim path and cleared on the close-restore path, always under
   * this segment's monitor or on the single capability thread that also
   * owns the guest loop, so a same-thread plain read agrees with the
   * volatile flag. Multi-threaded callers must keep using
   * {@link #isClosed()}: a racing {@code free()} from another thread is
   * outside the single-capability guest contract.
   */
  private boolean closedPlain;
  private static final VarHandle VH_CLOSED;
  static {
    try {
      VH_CLOSED =
          MethodHandles.lookup().findVarHandle(NativeSegment.class, "closed", int.class);
    } catch (ReflectiveOperationException e) {
      throw new ExceptionInInitializerError(e);
    }
  }
  /** Storage-only atomic envelope + gate for this owner's allocation. */
  private final AtomicStorage atomicStorage;

  public NativeSegment(long bytes) {
    // Shared arena: BoundThread / foreign carriers must observe the same segment
    // (W1.14 / MM-6). Confined arenas throw WrongThreadException off-creator.
    this.arena = Arena.ofShared();
    this.externalBorrow = false;
    this.libcHeapBorrow = false;
    MemorySegment envelope = arena.allocate(paddedBytes(bytes), 8);
    if ((envelope.address() & 7L) != 0L) {
      throw new AssertionError("native segment envelope misaligned");
    }
    this.segment = bytes == envelope.byteSize() ? envelope : envelope.asSlice(0, bytes);
    this.atomicStorage = new AtomicStorage(envelope, new Object());
  }

  private NativeSegment(MemorySegment borrowed) {
    this(borrowed, false);
  }

  private NativeSegment(MemorySegment borrowed, boolean externalBorrow) {
    this(borrowed, externalBorrow, false);
  }

  private NativeSegment(MemorySegment borrowed, boolean externalBorrow, boolean libcHeapBorrow) {
    this.arena = null;
    this.segment = borrowed;
    this.externalBorrow = externalBorrow;
    this.libcHeapBorrow = libcHeapBorrow;
    if (externalBorrow) {
      this.nativeTouched = true;
    }
    // Unpadded raw borrow: the exact span is its own envelope (narrow tails
    // whose cover would overhang stay held), with a dedicated fresh gate.
    this.atomicStorage = new AtomicStorage(borrowed, new Object());
  }

  private NativeSegment(MemorySegment exact, AtomicStorage storage) {
    this.arena = null;
    this.segment = exact;
    this.externalBorrow = false;
    this.libcHeapBorrow = false;
    this.atomicStorage = storage;
  }

  /**
   * Checked {@code roundUp4}: padded envelope capacity covering every narrow
   * cover of a {@code bytes} logical span. Overflow-safe: padding past {@link
   * Long#MAX_VALUE} names an unallocatable envelope ({@link OutOfMemoryError},
   * the ByteArray {@code roundUp4} sibling cap including padding); negative
   * sizes refuse ({@link IllegalArgumentException}, matching FFM).
   */
  private static long paddedBytes(long bytes) {
    if (bytes < 0) {
      throw new IllegalArgumentException("native segment bytes " + bytes);
    }
    if (bytes > Long.MAX_VALUE - 3) {
      throw new OutOfMemoryError("native segment backing " + bytes);
    }
    return (bytes + 3) & ~3L;
  }

  /**
   * The storage-only atomic envelope + gate for this owner's physical
   * allocation (Goal 0024 narrow-Addr gate). Package-private: participating
   * guest atomics synchronize on the gate and form narrow covers on the
   * envelope; generated code never names it.
   */
  AtomicStorage atomicStorage() {
    return atomicStorage;
  }

  /**
   * Trusted package-private bridge for raw direct-buffer storage; not an
   * adapter for externally scoped/mapped buffers. A duplicate normalized to
   * the full direct capacity fixes the span independently of logical length
   * and later buffer-position/limit changes. ofBuffer aliases the bytes
   * without copying, and its automatic scope keeps the buffer/storage
   * reachable while this segment or its slices remain reachable. The exact
   * span is its own unpadded envelope (see the two-argument bridge for the
   * padded trusted-{@code ByteArray} form); the gate is dedicated and fresh.
   */
  static NativeSegment borrowPinnedBuffer(ByteBuffer buffer) {
    if (!buffer.isDirect() || buffer.isReadOnly()) {
      throw new IllegalArgumentException("borrowed pinned storage must be a writable direct buffer");
    }
    return new NativeSegment(MemorySegment.ofBuffer(buffer.duplicate().clear()), false);
  }

  /**
   * Package-private bridge for external C symbol/pointer segments resolved or
   * returned by FFM downcalls (`INV-FFI-001`).
   */
  static NativeSegment borrowExternal(MemorySegment external) {
    if (external == null) {
      throw new IllegalArgumentException("borrowed external segment must not be null");
    }
    return new NativeSegment(external, true, false);
  }

  /**
   * D-069/D-083: libc-heap borrow for pointers returned by C heap allocators
   * ({@code calloc}/{@code realloc}/{@code malloc}/{@code strdup}/{@code strndup}/
   * {@code aligned_alloc}/{@code valloc}/{@code realpath}). Distinct from
   * {@link #borrowExternal}: {@code libcHeapBorrow} is true, so
   * {@link MallocOps#free} routes it to libc {@code free} instead of the
   * borrowed-storage refusal.
   */
  static NativeSegment borrowLibcHeap(MemorySegment external) {
    if (external == null) {
      throw new IllegalArgumentException("borrowed libc-heap segment must not be null");
    }
    return new NativeSegment(external, true, true);
  }

  boolean isExternalBorrow() {
    return externalBorrow;
  }

  boolean isLibcHeapBorrow() {
    return libcHeapBorrow;
  }

  boolean markClosedExternal() {
    boolean claimed = externalBorrow && VH_CLOSED.compareAndSet(this, 0, 1);
    if (claimed) {
      closedPlain = true;
    }
    return claimed;
  }

  boolean markClosedLibcHeap() {
    boolean claimed = libcHeapBorrow && VH_CLOSED.compareAndSet(this, 0, 1);
    if (claimed) {
      closedPlain = true;
    }
    return claimed;
  }

  /** D-111/D-137: mark the old realloc input closed without freeing (C already handled it). */
  boolean markClosedForRealloc() {
    boolean claimed = VH_CLOSED.compareAndSet(this, 0, 1);
    if (claimed) {
      closedPlain = true;
    }
    return claimed;
  }

  /**
   * D-124: libc-heap close claim for {@link MallocOps#free}. Under this
   * segment's monitor (the frozen lifetime lock shared with {@link #close}
   * and the {@link NativeOpLease} acquire/release paths, so the lease
   * consult and the close claim are atomic against acquire's
   * closed-check-then-increment): an active lease refuses loudly, an
   * already-closed segment reports {@code false} (idempotent double-free
   * no-op: the caller must NOT invoke libc {@code free} again).
   *
   * @return {@code true} when this call claimed the close (the caller must
   *     now invoke libc {@code free} exactly once), {@code false} when
   *     already closed
   * @throws IllegalStateException when a {@link NativeOpLease} is active
   */
  boolean claimCloseForLibcFree() {
    synchronized (this) {
      if (closed != 0) {
        return false;
      }
      int leased = NativeOpLease.leasedCount(this);
      if (leased > 0) {
        throw new IllegalStateException(
            "NativeSegment.close while NativeOpLease active (" + leased + " leases)");
      }
      boolean claimed = VH_CLOSED.compareAndSet(this, 0, 1);
      if (claimed) {
        closedPlain = true;
      }
      return claimed;
    }
  }

  /** Raw segment without the open check (libc-free path captures before marking closed). */
  MemorySegment rawSegment() {
    return segment;
  }

  /** D-109/D-137: C may have written through this owner. */
  void markNativeTouched() {
    nativeTouched = true;
  }

  /** D-109/D-137: whether this owner was ever passed to C or borrowed from C. */
  boolean isNativeTouched() {
    return nativeTouched;
  }

  /**
   * Trusted package-private bridge for {@code ByteArray}'s pinned storage:
   * {@code exactView} is the exact-capacity logical slice and {@code storage}
   * the proven envelope with the identical allocation gate from the same
   * trusted allocation. Checked at the boundary: a writable direct view, a
   * writable envelope, matching view/envelope bases, a proven 8-aligned base,
   * and sufficient envelope cover ({@code roundUp4} of the view capacity,
   * overflow-safe; the existing int-capacity cap including padding). The
   * borrowed owner shares storage only — no {@code Pin}/{@code ByteArray}
   * backreference — so replacement/unpin (fresh allocation state) leave it on
   * the exact old storage with the exact old gate. Public logical extents stay
   * exact: {@link #byteSize} is the view capacity, never the padded envelope.
   */
  static NativeSegment borrowPinnedBuffer(ByteBuffer exactView, AtomicStorage storage) {
    if (!exactView.isDirect() || exactView.isReadOnly()) {
      throw new IllegalArgumentException("borrowed pinned storage must be a writable direct buffer");
    }
    if (storage == null) {
      throw new IllegalArgumentException("borrowed pinned storage must carry atomic storage");
    }
    MemorySegment envelope = storage.envelope();
    if (envelope.isReadOnly()) {
      throw new IllegalArgumentException("borrowed pinned envelope must be writable");
    }
    MemorySegment view = MemorySegment.ofBuffer(exactView.duplicate().clear());
    long base = view.address();
    if (base != envelope.address()) {
      throw new IllegalArgumentException("borrowed pinned view and envelope bases must match");
    }
    if ((base & 7L) != 0L) {
      throw new IllegalArgumentException("borrowed pinned envelope base is not 8-byte aligned");
    }
    long viewSize = view.byteSize();
    long coverNeed = (viewSize + 3) & ~3L; // int-range view capacity: overflow-free
    if (envelope.byteSize() < coverNeed) {
      throw new IllegalArgumentException("borrowed pinned envelope does not cover the view");
    }
    return new NativeSegment(view, storage);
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

  /**
   * W13-3 inlineable fast guard: whether a pointer-cell table is installed
   * (one volatile read of {@code pointerCells == null}). Normal byte/word
   * buffers with zero stored lifted pointers skip method/table work.
   */
  boolean hasPointerCells() {
    return pointerCells != null;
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

  /**
   * W20-5 monotonic plain mirror: true once a lifted-cell table has ever
   * been installed on this owner. Set before the volatile
   * {@link #liftedCells} release, so a same-thread plain read under
   * {@code SP_SINGLE_CAPABILITY} agrees with {@link #hasLiftedCells()}.
   * Installing a lifted table while guest code runs on another thread is
   * outside the single-capability guest contract (same discipline as
   * pin/shrink lifecycle ops).
   */
  private boolean liftedEverInstalled;

  /** Acquire the published lifted table (null when none installed). */
  StablePtrCellTable liftedCells() {
    return liftedCells;
  }

  /**
   * W13-3 inlineable fast guard: whether a lifted-cell table is installed
   * (one volatile read of {@code liftedCells == null}). Normal byte/word
   * buffers skip the lifted scan in one instruction.
   */
  boolean hasLiftedCells() {
    return liftedCells != null;
  }

  /** Release-publish a completed immutable lifted table for this source owner. */
  void setLiftedCells(StablePtrCellTable table) {
    if (table != null) {
      liftedEverInstalled = true;
    }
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
   * W8-4 consolidated scalar fast path: the exact span-checked load/store of
   * the {@code get*} / {@code set*} sibling without a second open check. The
   * caller (an {@code Addr} scalar lane) validated the open owner in this same
   * operation via {@code openNative}; the FFM span check and (for arena-owned
   * storage) the FFM scope-liveness guard still apply per access. Nothing is
   * cached across operations: every scalar access re-validates the owner.
   */
  byte getByteOpen(long offset) {
    return segment.get(ValueLayout.JAVA_BYTE, offset);
  }

  /** W8-4: {@link #setByte} without the second open check; see {@link #getByteOpen}. */
  void setByteOpen(long offset, byte v) {
    segment.set(ValueLayout.JAVA_BYTE, offset, v);
  }

  /** W8-4: {@link #getShort} without the second open check; see {@link #getByteOpen}. */
  short getShortOpen(long offset) {
    return segment.get(SHORT_LE_UNALIGNED, offset);
  }

  /** W8-4: {@link #setShort} without the second open check; see {@link #getByteOpen}. */
  void setShortOpen(long offset, short bits) {
    segment.set(SHORT_LE_UNALIGNED, offset, bits);
  }

  /** W8-4: {@link #getInt} without the second open check; see {@link #getByteOpen}. */
  int getIntOpen(long offset) {
    return segment.get(INT_LE_UNALIGNED, offset);
  }

  /**
   * W8-4: {@link #setInt} without the second open check; see {@link
   * #getByteOpen}. The read-only refusal is preserved exactly.
   */
  void setIntOpen(long offset, int bits) {
    if (segment.isReadOnly()) {
      throw new IllegalStateException("REFUSED: word32 store over a read-only NATIVE segment");
    }
    segment.set(INT_LE_UNALIGNED, offset, bits);
  }

  /** W8-4: {@link #getLong} without the second open check; see {@link #getByteOpen}. */
  long getLongOpen(long offset) {
    return segment.get(LONG_LE_UNALIGNED, offset);
  }

  /** W8-4: {@link #setLong} without the second open check; see {@link #getByteOpen}. */
  void setLongOpen(long offset, long bits) {
    segment.set(LONG_LE_UNALIGNED, offset, bits);
  }

  /**
   * W8-4: the live segment without a second open check for callers that
   * validated the open owner in this same operation (atomic lanes,
   * whole-span transfers). FFM span/scope checks still apply per access.
   */
  MemorySegment segmentOpen() {
    return segment;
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
    return closed != 0;
  }

  /**
   * W20-5 plain liveness read for the {@code SP_SINGLE_CAPABILITY} scalar
   * fast path. The caller must already hold the single-capability
   * speculation; every other caller uses {@link #isClosed()}.
   */
  boolean closedPlain() {
    return closedPlain;
  }

  /**
   * W20-5 plain lifted-table read for the {@code SP_SINGLE_CAPABILITY}
   * scalar fast path. True once a table was ever installed; false means no
   * table can be installed on this thread's observation. Same contract as
   * {@link #closedPlain()}.
   */
  boolean liftedEverPlain() {
    return liftedEverInstalled;
  }

  private void requireOpen() {
    if (closed != 0) {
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
    if (VH_CLOSED.compareAndSet(this, 0, 1)) {
      closedPlain = true;
      try {
        arena.close();
      } catch (RuntimeException | Error failure) {
        // Shared FFM arenas refuse to close while a downcall is accessing a
        // segment. Restore the logical owner state when the scope stayed live,
        // so access and a later close retry remain possible. If close invalidated
        // the scope before a cleanup failure, keep the owner revoked.
        if (arena.scope().isAlive()) {
          VH_CLOSED.setRelease(this, 0);
          closedPlain = false;
        }
        throw failure;
      }
    }
  }
}
