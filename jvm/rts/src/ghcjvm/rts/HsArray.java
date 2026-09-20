// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.util.Arrays;

/**
 * Object array with logical length (Goal 0011). Freeze yields an immutable
 * view; shrink changes logical length only — never {@code Object[].length}.
 */
public final class HsArray {
  private final Object[] payload;
  private int logical;
  private final boolean frozen;

  public HsArray(int capacity) {
    this.payload = new Object[capacity];
    this.logical = capacity;
    this.frozen = false;
  }

  private HsArray(Object[] payload, int logical, boolean frozen) {
    this.payload = payload;
    this.logical = logical;
    this.frozen = frozen;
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

  public Object read(int i) {
    bounds(i);
    return payload[i];
  }

  public void write(int i, Object v) {
    if (frozen) {
      throw new IllegalStateException("frozen");
    }
    bounds(i);
    payload[i] = v;
  }

  public void shrink(int newLogical) {
    if (frozen) {
      throw new IllegalStateException("frozen");
    }
    if (newLogical < 0 || newLogical > payload.length) {
      throw new IndexOutOfBoundsException("shrink " + newLogical);
    }
    logical = newLogical;
  }

  /** Immutable view sharing the same payload (identity of payload preserved). */
  public HsArray freeze() {
    return new HsArray(payload, logical, true);
  }

  /** Defensive copy freeze. */
  public HsArray freezeCopy() {
    return new HsArray(Arrays.copyOf(payload, logical), logical, true);
  }

  public HsArray cloneArray() {
    return new HsArray(Arrays.copyOf(payload, payload.length), logical, false);
  }

  private void bounds(int i) {
    if (i < 0 || i >= logical) {
      throw new IndexOutOfBoundsException(i + " of " + logical);
    }
  }
}
