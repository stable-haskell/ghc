// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.lang.foreign.Arena;
import java.lang.foreign.MemorySegment;
import java.lang.foreign.ValueLayout;
import java.nio.ByteOrder;
import java.util.concurrent.atomic.AtomicBoolean;

/**
 * Native segment owner scope via JDK FFM (Goal 0011 / ADR 0005). No Unsafe.
 */
public final class NativeSegment implements AutoCloseable {
  private final Arena arena;
  private final MemorySegment segment;
  /** CAS close: concurrent closers must not double-close the arena (MM-6). */
  private final AtomicBoolean closed = new AtomicBoolean(false);

  public NativeSegment(long bytes) {
    // Shared arena: BoundThread / foreign carriers must observe the same segment
    // (W1.14 / MM-6). Confined arenas throw WrongThreadException off-creator.
    this.arena = Arena.ofShared();
    this.segment = arena.allocate(bytes);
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

  public byte getByte(long offset) {
    requireOpen();
    return segment.get(ValueLayout.JAVA_BYTE, offset);
  }

  /**
   * 32-bit loads use the ByteArray native order (little-endian) with no
   * alignment requirement, matching the host loads GHC emits for
   * {@code readWideCharOffAddr#} on LE platforms (pinned-oracle
   * differential, HELLO-WIDECHAR).
   */
  private static final ValueLayout.OfInt INT_LE_UNALIGNED =
      ValueLayout.JAVA_INT_UNALIGNED.withOrder(ByteOrder.LITTLE_ENDIAN);

  /**
   * 32-bit little-endian load at a byte offset (open owner only).
   * Out-of-span offsets fault via FFM ({@link IndexOutOfBoundsException});
   * misaligned offsets read (host x86-64/AArch64 semantics).
   */
  public int getInt(long offset) {
    requireOpen();
    return segment.get(INT_LE_UNALIGNED, offset);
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
    if (closed.compareAndSet(false, true)) {
      arena.close();
    }
  }
}
