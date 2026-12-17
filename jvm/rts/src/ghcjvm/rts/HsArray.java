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
 * compareAndExchange for the single-capability harness), except that
 * {@link #read} on a proven-frozen array uses a plain {@code payload[i]}
 * load (W21-4): once {@code frozen} is observed set, the contents are
 * immutable for that observer and C2 can hoist bounds checks across
 * stencil loops. The frozen flag itself is volatile plus an explicit
 * release fence on every freeze path, so the freeze publishes all prior
 * writes (INV-RTS-004: mutable arrays keep full {@code VarHandle} ordering).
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
  /**
   * W21-4: volatile so observing {@code true} in {@link #read} acquires
   * every write published before the freezing store, which licenses the
   * plain {@code payload[i]} load on the frozen path (INV-RTS-004).
   */
  private volatile boolean frozen;

  public HsArray(int capacity) {
    if (capacity < 0) {
      throw capacityFailure(capacity);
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

  /**
   * W29B: wrap a freshly-cloned element array as a frozen {@code HsArray}
   * with no fill and no per-element writes (one intrinsic {@code clone}
   * arraycopy at the call site). Takes ownership of {@code freshElements}
   * without copying: the caller must pass an unaliased array (e.g. a
   * {@code clone} of a scheduler-owned snapshot) that no mutable name can
   * reach afterwards, so the frozen flag matches {@code Array#}
   * immutability exactly like {@link #unsafeFreeze} on an unaliased array.
   */
  static HsArray wrapFrozen(Object[] freshElements) {
    if (freshElements == null) {
      throw new NullPointerException("wrapFrozen elements");
    }
    Object[] backing =
        freshElements.getClass() == Object[].class
            ? freshElements
            : Arrays.copyOf(freshElements, freshElements.length, Object[].class);
    HsArray a = new HsArray(backing, backing.length, false);
    VarHandle.releaseFence();
    a.frozen = true;
    return a;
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
    // W21-4: frozen/immutable contents use a plain load (bounds checks
    // hoist); mutable arrays keep VarHandle ordering (INV-RTS-004).
    if (frozen) {
      return payload[i];
    }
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
      throw shrinkFailure(newLogical, logical);
    }
    Arrays.fill(payload, newLogical, payload.length, null);
    logical = newLogical;
  }

  /**
   * {@code unsafeFreezeArray#} / {@code unsafeFreezeSmallArray#}: same closure
   * (MM-8 alias). Sets the informational frozen flag; does not trap later writes.
   *
   * <p>W21-4: the release fence plus the volatile {@code frozen} store
   * publishes every prior element write (including plain bulk fills) to any
   * thread that subsequently observes the frozen flag, so frozen
   * {@link #read} plain loads are JMM-sound (INV-RTS-004).
   */
  public HsArray unsafeFreeze() {
    VarHandle.releaseFence();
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
   *
   * <p>W21-4: the release fence publishes the copy to any thread that
   * observes the frozen array through a synchronizing edge (same pairing
   * as {@link #unsafeFreeze}).
   */
  public HsArray freezeCopy() {
    // W278: reuse the cloneSlice copy shape (one alloc + one arraycopy)
    // instead of the generic Arrays.copyOf machinery.
    HsArray c = cloneSlice(0, logical);
    VarHandle.releaseFence();
    c.frozen = true;
    return c;
  }

  /**
   * {@code freezeArray#} / {@code freezeSmallArray#}: copy {@code [offset, offset+n)}
   * into a fresh frozen array.
   */
  public HsArray freezeSlice(int offset, int n) {
    HsArray c = cloneSlice(offset, n);
    VarHandle.releaseFence();
    c.frozen = true;
    return c;
  }

  public HsArray cloneArray() {
    // W305: cloneMutableArray# clones the logical size only. The full-capacity
    // payload.clone() form leaked the pre-shrink capacity into the clone
    // (capacity() > length() after a shrink, plus a dead-tail copy), so route
    // through cloneSlice: one alloc + one arraycopy over [0, logical).
    return cloneSlice(0, logical);
  }

  /** Slice clone into a fresh mutable array ({@code cloneMutableArray#} shape). */
  public HsArray cloneSlice(int offset, int n) {
    if (offset < 0 || n < 0 || offset > logical || n > logical - offset) {
      throw cloneSliceFailure(offset, n);
    }
    Object[] copy = new Object[n];
    System.arraycopy(payload, offset, copy, 0, n);
    return new HsArray(copy, n, false);
  }

  /**
   * {@code copyMutableArray#} / {@code copyArray#} helper. Same-array regions may
   * overlap; {@link System#arraycopy} supplies memmove semantics.
   *
   * <p>Note [Empty-copy validation parity]: every copy validates its ranges,
   * including {@code n == 0} (end-exact offsets pass, negative and past-end
   * offsets refuse), on every flag setting. There is no zero-length shortcut:
   * the checking lane must observe the same refusal a one-element copy would
   * (the D-141 house rule pinned for the byte-array copies in {@link
   * ByteArrayOps}: an empty range still validates), and the production lane
   * keeps its fail-closed bounds. The verdict for an in-range empty copy is
   * still a silent no-op by construction ({@link System#arraycopy} with
   * length zero), so valid programs observe no behavior change on any flag
   * setting; only out-of-range empty copies change verdict (fail-closed
   * instead of silently accepted under the flag). Zero new flags, zero
   * workload identity (INV-QUAL-006).
   */
  public void copyTo(HsArray dest, int srcOff, int destOff, int n) {
    // See Note [Empty-copy validation parity].
    if (srcOff < 0 || destOff < 0 || n < 0
        || srcOff > logical || n > logical - srcOff
        || destOff > dest.logical || n > dest.logical - destOff) {
      throw copyToFailure();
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
      // Raw-identity fast path (same shape as MutVar.compareAndExchange):
      // a raw hit already proves the holder-transparent match with zero
      // static calls; only a raw miss pays the resolve. The volatile
      // compare-and-exchange still commits every match, so the
      // acquire-read/volatile-commit linearization of INV-RTS-004 is unchanged.
      if (cur != exp && Thunk.derefLinkHolder(cur) != exp) {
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
      throw boundsFailure(i, logical);
    }
  }

  /*
   * Note [B3 Heap Cold Refusal Outlines]
   * ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
   * C2/3.4.2 per-compilation inline budgets treat every string
   * concatenation in a hot entry as live bytecode: one `invokedynamic`
   * `makeConcatWithConstants` keeps `read`/`write`/`compareAndExchange`
   * (via `bounds`) and the `shrink`/`cloneSlice`/constructor guards above
   * their hot-inline threshold on tight stencil loops. Each helper below
   * builds byte-identically the same exception the inline concat built
   * (same class, same message), runs at most once per refusal, and adds
   * and removes no barrier, lock, or root edge (INV-RTS-004 JMM ordering,
   * INV-STACK-001..005, INV-HEAP-002 unchanged). Zero new flags, zero
   * workload identity (INV-QUAL-006).
   */

  private static IllegalArgumentException capacityFailure(int capacity) {
    return new IllegalArgumentException("capacity " + capacity);
  }

  private static IndexOutOfBoundsException boundsFailure(int i, int logical) {
    return new IndexOutOfBoundsException(i + " of " + logical);
  }

  private static IndexOutOfBoundsException shrinkFailure(int n, int logical) {
    return new IndexOutOfBoundsException("shrink " + n + " of " + logical);
  }

  /** Cold copyTo refusal (see Note [B3 Heap Cold Refusal Outlines]). */
  private static IndexOutOfBoundsException copyToFailure() {
    return new IndexOutOfBoundsException("copyTo");
  }

  private static IndexOutOfBoundsException cloneSliceFailure(int offset, int n) {
    return new IndexOutOfBoundsException("cloneSlice " + offset + "," + n);
  }
}
