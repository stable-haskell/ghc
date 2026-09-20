// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.lang.foreign.Arena;
import java.lang.foreign.MemorySegment;
import java.lang.foreign.ValueLayout;

/**
 * Native segment owner scope via JDK FFM (Goal 0011 / ADR 0005). No Unsafe.
 */
public final class NativeSegment implements AutoCloseable {
  private final Arena arena;
  private final MemorySegment segment;
  private boolean closed;

  public NativeSegment(long bytes) {
    this.arena = Arena.ofConfined();
    this.segment = arena.allocate(bytes);
  }

  public MemorySegment segment() {
    requireOpen();
    return segment;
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
    return closed;
  }

  private void requireOpen() {
    if (closed) {
      throw new IllegalStateException("use-after-close");
    }
  }

  @Override
  public void close() {
    if (!closed) {
      closed = true;
      arena.close();
    }
  }
}
