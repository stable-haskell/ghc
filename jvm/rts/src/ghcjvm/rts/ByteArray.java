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
 * {@link #pin()} returns a <em>native</em> (direct) buffer ({@code isNative}
 * true). While pinned with a live view, Haskell R/W route to that buffer so
 * host and guest share one copy; {@link #migrateFromPin()} / {@link #unpin()}
 * copy back to the heap payload. Freeze shares {@link Length} and {@link Pin};
 * {@link #migrateFromPin()} / {@link #unpin()} refuse frozen; bounds use
 * overflow-safe end checks. {@code pin()} on a frozen unpinned alias returns
 * an ephemeral native snapshot and does <em>not</em> mutate shared pin state.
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

  /**
   * Shared pin slot so freeze cannot fork pin ownership (MM-13). Lifecycle
   * transitions and contents-owner installation hold this slot's monitor;
   * ordinary payload accesses retain their existing ordering contract.
   */
  private static final class Pin {
    boolean pinned;
    ByteBuffer nativeView;
    /**
     * Storage-only leaf reference (ADR 0019), not a guest ByteArray/closure
     * edge. The owner belongs to this exact nativeView allocation, never a
     * duplicate returned by pin(). Replacing/dropping the view clears it.
     */
    NativeSegment nativeOwner;

    Pin(boolean pinned) {
      this.pinned = pinned;
      this.nativeView = null;
    }

    /** Requires this Pin's monitor. Old owners remain usable through Addr. */
    void installNativeView(ByteBuffer view) {
      nativeView = view;
      nativeOwner = null;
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
    return load8(i);
  }

  public void writeInt8(int i, byte v) {
    mutate();
    bounds(i, 1);
    store8(i, v);
  }

  public short readInt16(int i) {
    bounds(i, 2);
    if (usePinView()) {
      return pin.nativeView.getShort(i);
    }
    return (short) VH_SHORT.get(payload, i);
  }

  public void writeInt16(int i, short v) {
    mutate();
    bounds(i, 2);
    if (usePinView()) {
      pin.nativeView.putShort(i, v);
      return;
    }
    VH_SHORT.set(payload, i, v);
  }

  public int readInt32(int i) {
    bounds(i, 4);
    if (usePinView()) {
      return pin.nativeView.getInt(i);
    }
    return (int) VH_INT.get(payload, i);
  }

  public void writeInt32(int i, int v) {
    mutate();
    bounds(i, 4);
    if (usePinView()) {
      pin.nativeView.putInt(i, v);
      return;
    }
    VH_INT.set(payload, i, v);
  }

  public long readInt64(int i) {
    bounds(i, 8);
    if (usePinView()) {
      return pin.nativeView.getLong(i);
    }
    return (long) VH_LONG.get(payload, i);
  }

  public void writeInt64(int i, long v) {
    mutate();
    bounds(i, 8);
    if (usePinView()) {
      pin.nativeView.putLong(i, v);
      return;
    }
    VH_LONG.set(payload, i, v);
  }

  public float readFloat(int i) {
    bounds(i, 4);
    if (usePinView()) {
      return pin.nativeView.getFloat(i);
    }
    return (float) VH_FLOAT.get(payload, i);
  }

  public void writeFloat(int i, float v) {
    mutate();
    bounds(i, 4);
    if (usePinView()) {
      pin.nativeView.putFloat(i, v);
      return;
    }
    VH_FLOAT.set(payload, i, v);
  }

  public double readDouble(int i) {
    bounds(i, 8);
    if (usePinView()) {
      return pin.nativeView.getDouble(i);
    }
    return (double) VH_DOUBLE.get(payload, i);
  }

  public void writeDouble(int i, double v) {
    mutate();
    bounds(i, 8);
    if (usePinView()) {
      pin.nativeView.putDouble(i, v);
      return;
    }
    VH_DOUBLE.set(payload, i, v);
  }

  /** Explicit-order accessors (tests / non-primop). */
  public int readInt32(int i, ByteOrder order) {
    bounds(i, 4);
    if (usePinView()) {
      return pin.nativeView.duplicate().order(order).getInt(i);
    }
    return ByteBuffer.wrap(payload, i, 4).order(order).getInt();
  }

  public void writeInt32(int i, int v, ByteOrder order) {
    mutate();
    bounds(i, 4);
    if (usePinView()) {
      pin.nativeView.duplicate().order(order).putInt(i, v);
      return;
    }
    ByteBuffer.wrap(payload, i, 4).order(order).putInt(v);
  }

  public long readInt64(int i, ByteOrder order) {
    bounds(i, 8);
    if (usePinView()) {
      return pin.nativeView.duplicate().order(order).getLong(i);
    }
    return ByteBuffer.wrap(payload, i, 8).order(order).getLong();
  }

  public void writeInt64(int i, long v, ByteOrder order) {
    mutate();
    bounds(i, 8);
    if (usePinView()) {
      pin.nativeView.duplicate().order(order).putLong(i, v);
      return;
    }
    ByteBuffer.wrap(payload, i, 8).order(order).putLong(v);
  }

  /**
   * R-11: refuse sizes above the current logical length (no resurrect); zero
   * the dropped tail through capacity.
   */
  public void shrink(int newLogical) {
    synchronized (pin) {
      shrinkLocked(newLogical);
    }
  }

  private void shrinkLocked(int newLogical) {
    mutate();
    if (newLogical < 0 || newLogical > logical.value) {
      throw new IndexOutOfBoundsException(
          "shrink " + newLogical + " of " + logical.value);
    }
    Arrays.fill(payload, newLogical, payload.length, (byte) 0);
    if (usePinView()) {
      int end = Math.min(pin.nativeView.capacity(), pin.nativeView.limit());
      for (int i = newLogical; i < end; i++) {
        pin.nativeView.put(i, (byte) 0);
      }
    }
    logical.value = newLogical;
  }

  /**
   * GHC {@code resizeMutableByteArray#}: grow may allocate a fresh array;
   * shrink of logical size may reuse this object.
   */
  public ByteArray resize(int newLogical) {
    synchronized (pin) {
      return resizeLocked(newLogical);
    }
  }

  private ByteArray resizeLocked(int newLogical) {
    mutate();
    if (newLogical < 0) {
      throw new IndexOutOfBoundsException("resize " + newLogical);
    }
    if (newLogical <= payload.length) {
      if (newLogical < logical.value) {
        Arrays.fill(payload, newLogical, payload.length, (byte) 0);
        if (usePinView()) {
          int end = Math.min(pin.nativeView.capacity(), pin.nativeView.limit());
          for (int i = newLogical; i < end; i++) {
            pin.nativeView.put(i, (byte) 0);
          }
        }
      }
      // TB-3: pin() sized the native view to the (possibly shrunk) logical
      // length; in-place grow must enlarge capacity/limit or absolute R/W
      // and a later pin() throw.
      if (usePinView()) {
        ensureNativeViewCapacity(newLogical);
      }
      logical.value = newLogical;
      return this;
    }
    ByteArray grown = new ByteArray(newLogical, pin.pinned);
    copyBytes(this, 0, grown, 0, logical.value);
    grown.logical.value = newLogical;
    return grown;
  }

  public void setRange(int offset, int len, byte value) {
    mutate();
    bounds(offset, len == 0 ? 0 : 1);
    if (len < 0 || offset > logical.value - len) {
      throw new IndexOutOfBoundsException("set " + offset + "+" + len);
    }
    if (usePinView()) {
      for (int i = 0; i < len; i++) {
        pin.nativeView.put(offset + i, value);
      }
      return;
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
    copyBytes(src, srcOff, dst, dstOff, n);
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
      int d = (a.load8(aOff + i) & 0xff) - (b.load8(bOff + i) & 0xff);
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
    byte[] copy = new byte[logical.value];
    copyBytes(this, 0, copy, 0, logical.value);
    return new ByteArray(copy, new Length(logical.value), true, new Pin(false));
  }

  /**
   * Pin: expose a <em>native</em> (direct) {@link ByteBuffer} for FFI address
   * profiles (INV-FFI-001). While a live native view is installed, Haskell R/W
   * route to that buffer (MM-5: one copy); {@link #migrateFromPin()} copies
   * back to the heap payload. A second {@code pin()} returns a
   * {@link ByteBuffer#duplicate()} re-ordered to {@link #NATIVE_ORDER} (TA-1).
   *
   * <p>On a frozen unpinned alias, returns an ephemeral native snapshot and
   * does <strong>not</strong> set shared {@code isPinned()} (TA-2 /
   * {@code byteArrayContents#} does not pin). On a frozen already-pinned
   * alias, materializes the shared canonical storage if needed and returns a
   * NATIVE-ordered duplicate of that view, including when freeze came first.
   */
  public ByteBuffer pin() {
    synchronized (pin) {
      return pinLocked();
    }
  }

  private ByteBuffer pinLocked() {
    if (frozen && !pin.pinned) {
      // Ephemeral contents# snapshot; shared Pin state unchanged.
      ByteBuffer ephemeral = ByteBuffer.allocateDirect(Math.max(logical.value, 0)).order(NATIVE_ORDER);
      if (logical.value > 0) {
        ephemeral.put(payload, 0, logical.value);
      }
      ephemeral.flip();
      return ephemeral;
    }
    materializeNativeViewLocked();
    pin.pinned = true;
    return pin.nativeView.duplicate().order(NATIVE_ORDER).clear().limit(logical.value);
  }

  /** Representation change only; requires the shared Pin monitor. */
  private void materializeNativeViewLocked() {
    if (pin.nativeView != null) {
      return;
    }
    ByteBuffer direct = ByteBuffer.allocateDirect(Math.max(logical.value, 0)).order(NATIVE_ORDER);
    if (logical.value > 0) {
      direct.put(payload, 0, logical.value);
    }
    direct.flip();
    pin.installNativeView(direct);
  }

  /**
   * Mutable, declared-pinned contents only. Refuse before materialization can
   * allocate or change shared state. Materialization and canonical owner
   * installation use the shared Pin monitor, including across mutable aliases.
   * The span is the actual direct allocation's capacity, not heap capacity or
   * logical length. Shrink/limit changes retain that allocation and owner.
   *
   * <p>An Addr retains storage only, without a backreference to this ByteArray
   * or Pin (ADR 0019 leaf/key kinds). Replacement/unpin leave old addresses
   * attached to their old storage, not retargeted or closed. Reads/writes of
   * that detached storage are target-defined safety behavior, not GHC lifetime
   * compatibility after resize/unpin. Payload races and alignment are unchanged.
   */
  Addr mutableContents() {
    synchronized (pin) {
      mutate();
      if (!pin.pinned) {
        throw new IllegalStateException("REFUSED: mutableByteArrayContents# on unpinned ByteArray");
      }
      return contentsAddressLocked();
    }
  }

  /**
   * Frozen, declared-pinned contents only. Freezing before materialization
   * still shares the same canonical storage with mutable/thawed aliases. This
   * representation change never calls mutate(); ordinary frozen guest writes
   * remain refused. Addr is writable, as required by pinned alloca's action.
   */
  Addr immutableContents() {
    synchronized (pin) {
      if (!frozen) {
        throw new IllegalStateException("REFUSED: byteArrayContents# on mutable ByteArray");
      }
      if (!pin.pinned) {
        throw new IllegalStateException("REFUSED: byteArrayContents# on unpinned ByteArray");
      }
      return contentsAddressLocked();
    }
  }

  /** Validated contents path only; requires the shared Pin monitor. */
  private Addr contentsAddressLocked() {
    materializeNativeViewLocked();
    if (pin.nativeOwner == null) {
      pin.nativeOwner = NativeSegment.borrowPinnedBuffer(pin.nativeView);
    }
    return pin.nativeOwner.addr(0);
  }

  public void migrateFromPin() {
    synchronized (pin) {
      mutate(); // MM-4: refuse frozen
      if (!pin.pinned || pin.nativeView == null) {
        throw new IllegalStateException("not pinned");
      }
      copyNativeViewToPayload();
    }
  }

  /**
   * Drop the native view after copying Haskell writes back to {@code payload}
   * (TB-2 / MM-5: no lost writes while pinned).
   */
  public void unpin() {
    synchronized (pin) {
      mutate(); // MM-4: refuse frozen
      if (pin.pinned && pin.nativeView != null) {
        copyNativeViewToPayload();
      }
      pin.pinned = false;
      // Do not close the borrowed owner: existing Addr values retain the exact
      // old buffer, while this wrapper returns to its copied-back heap payload.
      pin.installNativeView(null);
    }
  }

  private void copyNativeViewToPayload() {
    ByteBuffer view = pin.nativeView.duplicate().order(NATIVE_ORDER);
    int n = Math.min(logical.value, view.capacity());
    view.clear().limit(n);
    view.get(payload, 0, n);
  }

  /**
   * Ensure the pinned native view can address {@code [0, need)} for absolute
   * R/W and {@link #pin()} limit. Reallocates and copies when capacity is
   * too small (shrink → pin → in-place grow). Requires the Pin monitor.
   */
  private void ensureNativeViewCapacity(int need) {
    ByteBuffer cur = pin.nativeView;
    if (need <= cur.capacity()) {
      cur.clear().limit(need);
      return;
    }
    ByteBuffer grown = ByteBuffer.allocateDirect(need).order(NATIVE_ORDER);
    int n = Math.min(logical.value, cur.capacity());
    for (int i = 0; i < n; i++) {
      grown.put(i, cur.get(i));
    }
    grown.clear().limit(need);
    pin.installNativeView(grown);
  }

  private boolean usePinView() {
    return pin.pinned && pin.nativeView != null;
  }

  private byte load8(int i) {
    if (usePinView()) {
      return pin.nativeView.get(i);
    }
    return payload[i];
  }

  private void store8(int i, byte v) {
    if (usePinView()) {
      pin.nativeView.put(i, v);
      return;
    }
    payload[i] = v;
  }

  private static void copyBytes(
      ByteArray src, int srcOff, ByteArray dst, int dstOff, int n) {
    if (n == 0) {
      return;
    }
    if (!src.usePinView() && !dst.usePinView()) {
      System.arraycopy(src.payload, srcOff, dst.payload, dstOff, n);
      return;
    }
    for (int i = 0; i < n; i++) {
      dst.store8(dstOff + i, src.load8(srcOff + i));
    }
  }

  private static void copyBytes(
      ByteArray src, int srcOff, byte[] dst, int dstOff, int n) {
    if (n == 0) {
      return;
    }
    if (!src.usePinView()) {
      System.arraycopy(src.payload, srcOff, dst, dstOff, n);
      return;
    }
    for (int i = 0; i < n; i++) {
      dst[dstOff + i] = src.load8(srcOff + i);
    }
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
