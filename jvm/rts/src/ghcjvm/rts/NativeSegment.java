// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.lang.foreign.Arena;
import java.lang.foreign.MemorySegment;
import java.lang.foreign.ValueLayout;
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
