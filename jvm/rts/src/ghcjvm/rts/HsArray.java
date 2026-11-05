// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.lang.invoke.MethodHandles;
import java.lang.invoke.VarHandle;
import java.util.Arrays;

/**
 * Object array with logical length (Goal 0011 / W1.12). Covers {@code Array#},
 * {@code MutableArray#}, {@code SmallArray#}, and {@code SmallMutableArray#}.
 *
 * <p>MM-8: {@link #unsafeFreeze()} returns {@code this} (same closure). The
 * {@code frozen} flag is informational for {@link #isFrozen()} / unsafeThaw
 * round-trips; it does <em>not</em> trap later writes or shrinks through the
 * mutable name — matching native GHC, where {@code unsafeFreezeArray#} only
 * changes the info pointer. {@link #freezeCopy()} / {@link #freezeSlice(int,int)}
 * are the copying {@code freezeArray#} paths.
 *
 * <p>{@link #copyTo} uses {@link System#arraycopy} (memmove overlap semantics)
 * for same-array copies required by {@code copyMutableArray#}.
 *
 * <p>Element access uses {@link VarHandle} array-element modes (plain get/set /
 * compareAndExchange for the single-capability harness).
 */
public final class HsArray {
  private static final VarHandle ELEM;

  static {
    try {
      ELEM = MethodHandles.arrayElementVarHandle(Object[].class);
    } catch (Exception e) {
      throw new ExceptionInInitializerError(e);
    }
  }

  private final Object[] payload;
  private int logical;
  private boolean frozen;

  public HsArray(int capacity) {
    if (capacity < 0) {
      throw new IllegalArgumentException("capacity " + capacity);
    }
    this.payload = new Object[capacity];
    this.logical = capacity;
    this.frozen = false;
  }

  private HsArray(Object[] payload, int logical, boolean frozen) {
    this.payload = payload;
    this.logical = logical;
    this.frozen = frozen;
  }

  /** {@code newArray#} / {@code newSmallArray#}: allocate and fill with {@code init}. */
  public static HsArray newFilled(int n, Object init) {
    HsArray a = new HsArray(n);
    // Bulk fill (plain stores, same as the VarHandle loop): one intrinsic
    // instead of N element stores.
    Arrays.fill(a.payload, init);
    return a;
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
    return ELEM.get(payload, i);
  }

  /**
   * Write element. Not guarded by {@link #frozen}: after {@link #unsafeFreeze()}
   * the mutable name still refers to this closure (MM-8 / GHC).
   */
  public void write(int i, Object v) {
    bounds(i);
    ELEM.set(payload, i, v);
  }

  /**
   * Shrink logical length. Not guarded by {@link #frozen} (MM-8): a shrink
   * after {@link #unsafeFreeze()} is visible through the same closure.
   *
   * <p>R-11: refuses sizes above the current logical length (no resurrect);
   * nulls the dropped tail through capacity so stale slots cannot reappear.
   */
  public void shrink(int newLogical) {
    if (newLogical < 0 || newLogical > logical) {
      throw new IndexOutOfBoundsException("shrink " + newLogical + " of " + logical);
    }
    Arrays.fill(payload, newLogical, payload.length, null);
    logical = newLogical;
  }

  /**
   * {@code unsafeFreezeArray#} / {@code unsafeFreezeSmallArray#}: same closure
   * (MM-8 alias). Sets the informational frozen flag; does not trap later writes.
   */
  public HsArray unsafeFreeze() {
    frozen = true;
    return this;
  }

  /**
   * {@code unsafeThawArray#} / {@code unsafeThawSmallArray#}: clear informational
   * frozen flag on the same closure.
   */
  public HsArray unsafeThaw() {
    frozen = false;
    return this;
  }

  /**
   * Full defensive copy freeze ({@code freezeArray#} over the whole logical
   * range). Prefer {@link #freezeSlice(int, int)} for the primop shape.
   */
  public HsArray freezeCopy() {
    return new HsArray(Arrays.copyOf(payload, logical), logical, true);
  }

  /**
   * {@code freezeArray#} / {@code freezeSmallArray#}: copy {@code [offset, offset+n)}
   * into a fresh frozen array.
   */
  public HsArray freezeSlice(int offset, int n) {
    HsArray c = cloneSlice(offset, n);
    c.frozen = true;
    return c;
  }

  public HsArray cloneArray() {
    return new HsArray(Arrays.copyOf(payload, payload.length), logical, false);
  }

  /** Slice clone into a fresh mutable array ({@code cloneMutableArray#} shape). */
  public HsArray cloneSlice(int offset, int n) {
    if (offset < 0 || n < 0 || offset > logical || n > logical - offset) {
      throw new IndexOutOfBoundsException("cloneSlice " + offset + "," + n);
    }
    Object[] copy = new Object[n];
    System.arraycopy(payload, offset, copy, 0, n);
    return new HsArray(copy, n, false);
  }

  /**
   * {@code copyMutableArray#} / {@code copyArray#} helper. Same-array regions may
   * overlap; {@link System#arraycopy} supplies memmove semantics.
   */
  public void copyTo(HsArray dest, int srcOff, int destOff, int n) {
    if (Boolean.getBoolean("ghcjvm.checkPrimBounds") && n == 0) {
      return;
    }
    if (srcOff < 0 || destOff < 0 || n < 0
        || srcOff > logical || n > logical - srcOff
        || destOff > dest.logical || n > dest.logical - destOff) {
      throw new IndexOutOfBoundsException("copyTo");
    }
    System.arraycopy(payload, srcOff, dest.payload, destOff, n);
  }

  /**
   * {@code casArray#} / {@code casSmallArray#}: pointer-equality CAS at index.
   * Returns the previous value (VarHandle compareAndExchange).
   *
   * <p>XS-OD-4: the comparison sees through link holders via {@link Thunk#derefLinkHolder}, like
   * {@link MutVar#compareAndExchange}. Stored and returned values stay raw; only the match is transparent. Ordering:
   * an acquire read decides the match, then a volatile compare-and-exchange commits the swap; a lost race retries.
   */
  public Object compareAndExchange(int i, Object expect, Object update) {
    bounds(i);
    Object exp = Thunk.derefLinkHolder(expect);
    for (;;) {
      Object cur = ELEM.getAcquire(payload, i);
      if (Thunk.derefLinkHolder(cur) != exp) {
        return cur;
      }
      Object witness = ELEM.compareAndExchange(payload, i, cur, update);
      if (witness == cur) {
        return witness;
      }
    }
  }

  private void bounds(int i) {
    if (i < 0 || i >= logical) {
      throw new IndexOutOfBoundsException(i + " of " + logical);
    }
  }
}
