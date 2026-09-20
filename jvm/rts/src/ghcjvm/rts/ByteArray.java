// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.nio.ByteBuffer;
import java.nio.ByteOrder;
import java.util.Arrays;

/**
 * Byte array with logical length/capacity and pin state (Goal 0011).
 * Freeze/shrink never change the underlying Java array length.
 */
public final class ByteArray {
  private final byte[] payload;
  private int logical;
  private final boolean frozen;
  private boolean pinned;
  private ByteBuffer nativeView; // non-null when pinned to a direct buffer

  public ByteArray(int capacity) {
    this.payload = new byte[capacity];
    this.logical = capacity;
    this.frozen = false;
  }

  private ByteArray(byte[] payload, int logical, boolean frozen, boolean pinned, ByteBuffer nativeView) {
    this.payload = payload;
    this.logical = logical;
    this.frozen = frozen;
    this.pinned = pinned;
    this.nativeView = nativeView;
  }

  public int length() {
    return logical;
  }

  public int capacity() {
    return payload.length;
  }

  public boolean isFrozen() {
    return frozen;
  }

  public boolean isPinned() {
    return pinned;
  }

  public byte readInt8(int i) {
    bounds(i, 1);
    return payload[i];
  }

  public void writeInt8(int i, byte v) {
    mutate();
    bounds(i, 1);
    payload[i] = v;
  }

  public int readInt32(int i, ByteOrder order) {
    bounds(i, 4);
    return ByteBuffer.wrap(payload, i, 4).order(order).getInt();
  }

  public void writeInt32(int i, int v, ByteOrder order) {
    mutate();
    bounds(i, 4);
    ByteBuffer.wrap(payload, i, 4).order(order).putInt(v);
  }

  public long readInt64(int i, ByteOrder order) {
    bounds(i, 8);
    return ByteBuffer.wrap(payload, i, 8).order(order).getLong();
  }

  public void writeInt64(int i, long v, ByteOrder order) {
    mutate();
    bounds(i, 8);
    ByteBuffer.wrap(payload, i, 8).order(order).putLong(v);
  }

  public void shrink(int newLogical) {
    mutate();
    if (newLogical < 0 || newLogical > payload.length) {
      throw new IndexOutOfBoundsException("shrink " + newLogical);
    }
    logical = newLogical;
  }

  public ByteArray freeze() {
    return new ByteArray(payload, logical, true, pinned, nativeView);
  }

  public ByteArray freezeCopy() {
    return new ByteArray(Arrays.copyOf(payload, logical), logical, true, false, null);
  }

  /**
   * Pin: expose a direct {@link ByteBuffer} copy for native address profiles.
   * Aliases observe the copied storage; further host writes do not migrate
   * automatically (explicit {@link #migrateFromPin()}).
   */
  public ByteBuffer pin() {
    mutate();
    ByteBuffer direct = ByteBuffer.allocateDirect(logical);
    direct.put(payload, 0, logical);
    direct.flip();
    nativeView = direct;
    pinned = true;
    return direct;
  }

  public void migrateFromPin() {
    if (!pinned || nativeView == null) {
      throw new IllegalStateException("not pinned");
    }
    nativeView.rewind();
    nativeView.get(payload, 0, Math.min(logical, nativeView.remaining()));
  }

  public void unpin() {
    pinned = false;
    nativeView = null;
  }

  private void mutate() {
    if (frozen) {
      throw new IllegalStateException("frozen");
    }
  }

  private void bounds(int i, int width) {
    if (i < 0 || i + width > logical) {
      throw new IndexOutOfBoundsException(i + "+" + width + " of " + logical);
    }
  }
}
