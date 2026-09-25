// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.lang.invoke.MethodHandles;
import java.lang.invoke.VarHandle;
import java.nio.ByteBuffer;
import java.nio.ByteOrder;
import java.util.Arrays;

/**
 * Byte array with logical length/capacity and pin state (Goal 0011 / W1.13).
 *
 * <p>Machine-model byte order is little-endian (aarch64/x86-64 {@code jvm64}
 * profile). Primop accessors use {@link #NATIVE_ORDER}; explicit-order methods
 * remain for tests. Freeze/shrink never change the underlying Java array
 * length. {@link #freeze()} aliases payload and logical length so a later
 * {@link #shrink(int)} is visible through the frozen view (GHC {@code
 * unsafeFreezeByteArray#}).
 *
 * <p>R-11 / MM-4/5/8/12/13: shrink refuses grow and zeros the dropped tail;
 * {@link #pin()} heap-wraps so host writes alias the view (no orphaning second
 * pin); freeze shares {@link Length} and {@link Pin}; {@link #migrateFromPin()}
 * / {@link #unpin()} refuse frozen; bounds use overflow-safe end checks.
 */
public final class ByteArray {
  /** Pinned machine-model endianness (INV-COMP-003 / MM-7). */
  public static final ByteOrder NATIVE_ORDER = ByteOrder.LITTLE_ENDIAN;

  private static final VarHandle VH_SHORT =
      MethodHandles.byteArrayViewVarHandle(short[].class, NATIVE_ORDER);
  private static final VarHandle VH_INT =
      MethodHandles.byteArrayViewVarHandle(int[].class, NATIVE_ORDER);
  private static final VarHandle VH_LONG =
      MethodHandles.byteArrayViewVarHandle(long[].class, NATIVE_ORDER);
  private static final VarHandle VH_FLOAT =
      MethodHandles.byteArrayViewVarHandle(float[].class, NATIVE_ORDER);
  private static final VarHandle VH_DOUBLE =
      MethodHandles.byteArrayViewVarHandle(double[].class, NATIVE_ORDER);

  /** Shared logical length so freeze aliases observe shrink (MM-8). */
  private static final class Length {
    int value;

    Length(int v) {
      this.value = v;
    }
  }

  /** Shared pin slot so freeze cannot fork pin ownership (MM-13). */
  private static final class Pin {
    boolean pinned;
    ByteBuffer nativeView;

    Pin(boolean pinned) {
      this.pinned = pinned;
      this.nativeView = null;
    }
  }

  private final byte[] payload;
  private final Length logical;
  private final boolean frozen;
  private final Pin pin;

  public ByteArray(int capacity) {
    this(capacity, false);
  }

  public ByteArray(int capacity, boolean pinned) {
    if (capacity < 0) {
      throw new IllegalArgumentException("capacity " + capacity);
    }
    this.payload = new byte[capacity];
    this.logical = new Length(capacity);
    this.frozen = false;
    this.pin = new Pin(pinned);
  }

  private ByteArray(byte[] payload, Length logical, boolean frozen, Pin pin) {
    this.payload = payload;
    this.logical = logical;
    this.frozen = frozen;
    this.pin = pin;
  }

  public int length() {
    return logical.value;
  }

  public int capacity() {
    return payload.length;
  }

  public boolean isFrozen() {
    return frozen;
  }

  public boolean isPinned() {
    return pin.pinned;
  }

  /** Weakly-pinned matches pinned on this host (no moving GC of Java arrays). */
  public boolean isWeaklyPinned() {
    return pin.pinned;
  }

  public byte[] payload() {
    return payload;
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

  public short readInt16(int i) {
    bounds(i, 2);
    return (short) VH_SHORT.get(payload, i);
  }

  public void writeInt16(int i, short v) {
    mutate();
    bounds(i, 2);
    VH_SHORT.set(payload, i, v);
  }

  public int readInt32(int i) {
    bounds(i, 4);
    return (int) VH_INT.get(payload, i);
  }

  public void writeInt32(int i, int v) {
    mutate();
    bounds(i, 4);
    VH_INT.set(payload, i, v);
  }

  public long readInt64(int i) {
    bounds(i, 8);
    return (long) VH_LONG.get(payload, i);
  }

  public void writeInt64(int i, long v) {
    mutate();
    bounds(i, 8);
    VH_LONG.set(payload, i, v);
  }

  public float readFloat(int i) {
    bounds(i, 4);
    return (float) VH_FLOAT.get(payload, i);
  }

  public void writeFloat(int i, float v) {
    mutate();
    bounds(i, 4);
    VH_FLOAT.set(payload, i, v);
  }

  public double readDouble(int i) {
    bounds(i, 8);
    return (double) VH_DOUBLE.get(payload, i);
  }

  public void writeDouble(int i, double v) {
    mutate();
    bounds(i, 8);
    VH_DOUBLE.set(payload, i, v);
  }

  /** Explicit-order accessors (tests / non-primop). */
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

  /**
   * R-11: refuse sizes above the current logical length (no resurrect); zero
   * the dropped tail through capacity.
   */
  public void shrink(int newLogical) {
    mutate();
    if (newLogical < 0 || newLogical > logical.value) {
      throw new IndexOutOfBoundsException(
          "shrink " + newLogical + " of " + logical.value);
    }
    Arrays.fill(payload, newLogical, payload.length, (byte) 0);
    logical.value = newLogical;
  }

  /**
   * GHC {@code resizeMutableByteArray#}: grow may allocate a fresh array;
   * shrink of logical size may reuse this object.
   */
  public ByteArray resize(int newLogical) {
    mutate();
    if (newLogical < 0) {
      throw new IndexOutOfBoundsException("resize " + newLogical);
    }
    if (newLogical <= payload.length) {
      if (newLogical < logical.value) {
        Arrays.fill(payload, newLogical, payload.length, (byte) 0);
      }
      logical.value = newLogical;
      return this;
    }
    ByteArray grown = new ByteArray(newLogical, pin.pinned);
    System.arraycopy(payload, 0, grown.payload, 0, logical.value);
    grown.logical.value = newLogical;
    return grown;
  }

  public void setRange(int offset, int len, byte value) {
    mutate();
    bounds(offset, len == 0 ? 0 : 1);
    if (len < 0 || offset > logical.value - len) {
      throw new IndexOutOfBoundsException("set " + offset + "+" + len);
    }
    Arrays.fill(payload, offset, offset + len, value);
  }

  public static void copy(
      ByteArray src, int srcOff, ByteArray dst, int dstOff, int n) {
    if (n < 0) {
      throw new IndexOutOfBoundsException("copy n=" + n);
    }
    src.bounds(srcOff, n == 0 ? 0 : 1);
    dst.mutate();
    dst.bounds(dstOff, n == 0 ? 0 : 1);
    if (srcOff > src.logical.value - n || dstOff > dst.logical.value - n) {
      throw new IndexOutOfBoundsException("copy range");
    }
    System.arraycopy(src.payload, srcOff, dst.payload, dstOff, n);
  }

  /** memcmp-style: negative / zero / positive Int# (GHC compareByteArrays#). */
  public static int compare(
      ByteArray a, int aOff, ByteArray b, int bOff, int n) {
    if (n < 0) {
      throw new IndexOutOfBoundsException("compare n=" + n);
    }
    a.bounds(aOff, n == 0 ? 0 : 1);
    b.bounds(bOff, n == 0 ? 0 : 1);
    if (aOff > a.logical.value - n || bOff > b.logical.value - n) {
      throw new IndexOutOfBoundsException("compare range");
    }
    for (int i = 0; i < n; i++) {
      int d = (a.payload[aOff + i] & 0xff) - (b.payload[bOff + i] & 0xff);
      if (d != 0) {
        return d;
      }
    }
    return 0;
  }

  public ByteArray freeze() {
    return new ByteArray(payload, logical, true, pin);
  }

  public ByteArray thaw() {
    // GHC unsafeThaw: same payload, mutable view.
    return new ByteArray(payload, logical, false, pin);
  }

  public ByteArray freezeCopy() {
    return new ByteArray(
        Arrays.copyOf(payload, logical.value),
        new Length(logical.value),
        true,
        new Pin(false));
  }

  /**
   * Pin: expose a heap-aliased {@link ByteBuffer} over {@code payload} (MM-5).
   * Host writes are visible through the view; a second {@code pin()} returns the
   * same underlying buffer. Legal on a frozen array ({@code byteArrayContents#}).
   * When a prior path left a distinct direct buffer, {@link #migrateFromPin()}
   * copies it back into {@code payload}.
   */
  public ByteBuffer pin() {
    if (pin.pinned && pin.nativeView != null) {
      return pin.nativeView.duplicate().clear().limit(logical.value);
    }
    ByteBuffer view = ByteBuffer.wrap(payload, 0, payload.length).order(NATIVE_ORDER);
    view.limit(logical.value);
    pin.nativeView = view;
    pin.pinned = true;
    return view;
  }

  public void migrateFromPin() {
    mutate(); // MM-4: refuse frozen
    if (!pin.pinned || pin.nativeView == null) {
      throw new IllegalStateException("not pinned");
    }
    ByteBuffer view = pin.nativeView;
    if (view.hasArray() && view.array() == payload) {
      return; // already aliased (MM-5 heap wrap)
    }
    view.rewind();
    view.get(payload, 0, Math.min(logical.value, view.remaining()));
  }

  public void unpin() {
    mutate(); // MM-4: refuse frozen
    pin.pinned = false;
    pin.nativeView = null;
  }

  private void mutate() {
    if (frozen) {
      throw new IllegalStateException("frozen");
    }
  }

  private void bounds(int i, int width) {
    // MM-12: refuse overflow before i+width wraps; i > logical - width.
    long end = (long) i + (long) width;
    if (i < 0 || width < 0 || end > logical.value) {
      throw new IndexOutOfBoundsException(i + "+" + width + " of " + logical.value);
    }
  }
}
