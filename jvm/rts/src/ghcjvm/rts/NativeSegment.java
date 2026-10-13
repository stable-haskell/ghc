// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.lang.foreign.Arena;
import java.lang.foreign.MemorySegment;
import java.lang.foreign.ValueLayout;
import java.nio.ByteBuffer;
import java.nio.ByteOrder;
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
  public void close() {
    // Refuse before CAS: a failed borrowed close must not revoke existing Addr
    // values or pretend that the automatic FFM scope has been closed.
    if (arena == null) {
      throw new IllegalStateException("REFUSED: borrowed pinned storage cannot be closed");
    }
    if (closed.compareAndSet(false, true)) {
      arena.close();
    }
  }
}
