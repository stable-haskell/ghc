// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.lang.foreign.MemorySegment;
import java.lang.foreign.ValueLayout;
import java.lang.invoke.VarHandle;
import java.nio.ByteBuffer;
import java.nio.ByteOrder;

/**
 * Byte array with logical length/capacity and pin state (Goal 0011 / W1.13;
 * word/32/64 atomics Goal 0024 / ADR 0022).
 *
 * <p>Machine-model byte order is little-endian (aarch64/x86-64 {@code jvm64}
 * profile). Primop accessors use {@link #NATIVE_ORDER}; explicit-order methods
 * remain for tests. Freeze/shrink never change the underlying storage
 * capacity. {@link #freeze()} aliases storage and logical length so a later
 * {@link #shrink(int)} is visible through the frozen view (GHC {@code
 * unsafeFreezeByteArray#}).
 *
 * <p>R-11 / MM-4/5/8/12/13: shrink refuses grow and zeros the dropped tail;
 * {@link #pin()} returns a <em>native</em> (direct) buffer ({@code isNative}
 * true). While pinned with a live view, Haskell R/W route to that buffer so
 * host and guest share one copy; {@link #migrateFromPin()} / {@link #unpin()}
 * copy back to the heap words. Freeze shares {@link Length} and {@link Pin};
 * {@link #migrateFromPin()} / {@link #unpin()} refuse frozen; bounds use
 * overflow-safe end checks. {@code pin()} on a frozen unpinned alias returns
 * an ephemeral native snapshot and does <em>not</em> mutate shared pin state.
 *
 * <p>ADR 0022 storage (D1): canonical heap backing is an aligned {@code
 * long[]} of checked {@code ceil(byteCapacity/8)} elements with exact byte
 * capacity, plus an automatic all-thread {@link MemorySegment} sliced to that
 * capacity; padding stays inaccessible. Plain byte/unaligned little-endian
 * accesses use the segment. Both representations use aligned {@code JAVA_INT}
 * / {@code JAVA_LONG} little-endian handles for atomics. Direct storage is
 * aligned to its pinned allocation's requested boundary (at least 8 bytes);
 * its logical slice keeps exact capacity inside the padded envelope.
 *
 * <p>ADR 0022 ordering (D2): the shared {@link Pin} monitor encloses the
 * frozen guard, logical bounds, representation selection, and one VarHandle
 * op on every lifecycle transition, atomic, and slow path (explicit
 * monitor-HB strengthening; INV-RTS-004). The overwhelmingly common case —
 * an unpinned array that has never shrunk ({@code !pinned},
 * {@code !shrunkEver}, no lifted owner) — additionally serves plain guest
 * R/W, {@code setRange}, {@code length}/{@code isPinned} observations, and
 * heap-heap copy/compare through a W4-3 optimistic fast path: snapshot the
 * epoch ({@link Pin#seq}), pinned/owner/length state, perform exactly-sized
 * segment accesses (byte granularity, never a wider read-modify-write, so
 * disjoint sub-word lanes cannot tear), then re-validate and redo the whole
 * operation under {@code synchronized (pin)} on any mismatch. Transitions
 * bump the epoch under the monitor <em>before</em> mutating, so a concurrent
 * {@code pin()}, {@code unpin()}, {@code migrateFromPin()}, {@code shrink()},
 * or in-place {@code resize()} can neither lose a validated write nor admit
 * an out-of-bounds access: the loser redoes its work against the new
 * representation. Distinct-array copy/compare take both Pin monitors nested
 * in a fixed identity-hash order (tie-breaker for equal hashes), so
 * concurrent opposite-direction copies/compares cannot deadlock. Private helpers
 * suffixed or documented "Locked" require the caller to hold this array's
 * Pin monitor (both monitors for two-array helpers).
 *
 * <p>ADR 0022 seam (D4): ten atomic entrypoints take int BYTE offsets and
 * refuse frozen arrays (including reads), unaligned lanes, and out-of-logical
 * lanes. CAS returns the single volatile witness, never a later get; no
 * retries. Fetch-subtract is {@code getAndAdd(-operand)} modulo 2^64.
 *
 * <p>ADR 0022 limits (D5): Nand stays refused on both representations.
 * Narrow 8/16-bit CAS succeeds via the W5 padded envelope (heap {@code
 * roundUp8}, pinned {@code roundUp4}); the full-width cover CX stores padding.
 * Concurrent native-pointer (Addr/plain-native) sharing against guest
 * atomics/lifecycle is UNQUALIFIED, explicitly not language UB.
 *
 * <p>Goal 0024 narrow-Addr gate: every guest atomic above additionally takes
 * the allocation's storage-only gate under the Pin monitor (Pin {@code ->}
 * gate, never reversed; see {@link AtomicStorage} for the ordering contract).
 * Pinned atomics share that gate object with borrowed {@code Addr} atomics on
 * the same envelope, so overlapping widths cohere across entrypoints; heap
 * atomics re-enter the Pin monitor as their own gate (heap storage is never
 * borrowed). Replacement and unpin install a fresh gate with the fresh view.
 */
public final class ByteArray {
  /** Pinned machine-model endianness (INV-COMP-003 / MM-7). */
  public static final ByteOrder NATIVE_ORDER = ByteOrder.LITTLE_ENDIAN;

  /** Aligned little-endian int handle: int32 atomics (ADR 0022 D1). */
  private static final VarHandle VH_I32_ATOMIC =
      ValueLayout.JAVA_INT.withOrder(NATIVE_ORDER).varHandle();
  /** Aligned little-endian long handle: word/int64 atomics (ADR 0022 D1). */
  private static final VarHandle VH_I64_ATOMIC =
      ValueLayout.JAVA_LONG.withOrder(NATIVE_ORDER).varHandle();

  /** Plain little-endian lanes; unaligned offsets are legal for plain use. */
  private static final VarHandle VH_I16_PLAIN =
      ValueLayout.JAVA_SHORT_UNALIGNED.withOrder(NATIVE_ORDER).varHandle();
  private static final VarHandle VH_I32_PLAIN =
      ValueLayout.JAVA_INT_UNALIGNED.withOrder(NATIVE_ORDER).varHandle();
  private static final VarHandle VH_I64_PLAIN =
      ValueLayout.JAVA_LONG_UNALIGNED.withOrder(NATIVE_ORDER).varHandle();
  private static final VarHandle VH_F32_PLAIN =
      ValueLayout.JAVA_FLOAT_UNALIGNED.withOrder(NATIVE_ORDER).varHandle();
  private static final VarHandle VH_F64_PLAIN =
      ValueLayout.JAVA_DOUBLE_UNALIGNED.withOrder(NATIVE_ORDER).varHandle();

  /** Shared logical length so freeze aliases observe shrink (MM-8). */
  private static final class Length {
    volatile int value;

    Length(int v) {
      this.value = v;
    }
  }

  /**
   * Shared pin slot so freeze cannot fork pin ownership (MM-13). Lifecycle
   * transitions, contents-owner installation, guest accesses, and atomic ops
   * hold this slot's monitor (ADR 0022 D2 monitor-HB strengthening).
   */
  private static final class Pin {
    volatile boolean pinned;
    /**
     * W4-3 optimistic-concurrency epoch: bumped (under this monitor, before
     * the mutation) by every heap/native-view or logical-length transition
     * ({@code pin}, {@code unpin}, {@code migrateFromPin}, {@code shrink},
     * in-place {@code resize}, view materialization/capacity fixups). Lock-free
     * heap accesses snapshot this epoch plus the pinned/owner/length state,
     * perform exactly-sized segment accesses, then re-validate; any mismatch
     * redoes the operation under this monitor. Only equality is ever tested,
     * so wrapping is harmless.
     */
    volatile int seq;
    /**
     * W4-3 sticky shrink flag: set (under this monitor) the first time the
     * logical length drops below capacity and never cleared. Arrays that have
     * shrunk stay on the monitor path forever, so the fast path only ever
     * observes {@code logical.value == capacity}.
     */
    volatile boolean shrunkEver;
    /** Effective alignment shared by freeze/thaw aliases of this allocation. */
    final long alignment;
    volatile ByteBuffer nativeView;
    /**
     * Canonical FFM view of {@link #nativeView} (same exact-capacity span),
     * for aligned atomic ops on pinned storage. Null iff no live view.
     */
    MemorySegment atomicView;
    /**
     * Padded physical envelope for narrow 8/16-bit CAS covers (W5): capacity
     * {@code roundUp4(allocLogical)}, allocation-aligned base (at least 8),
     * aliasing {@link #nativeView} over {@code [0, viewCapacity)}. The
     * full-width cover CX stores all four bytes including preserved padding.
     * Null iff no view.
     */
    ByteBuffer nativeEnvelope;
    /**
     * Canonical FFM view of {@link #nativeEnvelope} (padded span), for narrow
     * cover CX only. Null iff no live view.
     */
    MemorySegment atomicEnvelope;
    /**
     * Storage-only leaf reference (ADR 0019), not a guest ByteArray/closure
     * edge. The owner belongs to this exact nativeView allocation (exact
     * logical span), never a duplicate returned by pin() nor the padded
     * CAS-only envelope. Replacing/dropping the view clears it.
     */
    volatile NativeSegment nativeOwner;
    /**
     * D-125: armed by {@link ByteArray#markNativeTouched} when C may write
     * through the pinned view before the canonical owner exists (a fresh
     * pinned array has no owner until the contents path runs). The validated
     * contents path propagates it to the lazily created owner. Cleared
     * whenever the view is replaced or dropped (fresh/dropped storage was
     * never visible to C).
     */
    boolean nativeTouched;
    /**
     * Dedicated storage-only gate for the current native allocation (Goal
     * 0024 narrow-Addr gate; fresh identity per install). Pinned guest
     * atomics take this gate under the Pin monitor (Pin {@code ->} gate,
     * never reversed); borrowed {@code Addr} atomics take the same gate
     * object through the shared {@link AtomicStorage}, so overlapping
     * widths cohere across entrypoints. Null iff no live view. A bare
     * monitor, never a guest/backreference edge.
     */
    Object atomicGate;

    Pin(boolean pinned, long alignment) {
      this.pinned = pinned;
      this.alignment = alignment;
      this.nativeView = null;
      this.atomicView = null;
      this.nativeEnvelope = null;
      this.atomicEnvelope = null;
      this.atomicGate = null;
    }

    /** Requires this Pin's monitor. Old owners remain usable through Addr. */
    void installNativeView(ByteBuffer view, ByteBuffer envelope) {
      // D-125: a pending downcall mark belongs to the pre-existing
      // allocation. The first materialization (null to view) creates the
      // very storage C will write through, so the mark survives it;
      // replacing (view to view) or dropping (view to null) storage was
      // never visible to C, so the mark is cleared.
      boolean firstMaterialization = nativeView == null && view != null;
      nativeView = view;
      atomicView = view == null ? null : MemorySegment.ofBuffer(view.duplicate().clear());
      nativeEnvelope = envelope;
      atomicEnvelope =
          envelope == null ? null : MemorySegment.ofBuffer(envelope.duplicate().clear());
      atomicGate = view == null ? null : new Object();
      nativeOwner = null;
      if (!firstMaterialization) {
        nativeTouched = false;
      }
    }
  }

  /** Canonical heap backing (ADR 0022 D1); shared by freeze/thaw aliases. */
  private final long[] words;
  /**
   * Padded heap envelope: full {@code long[]} segment ({@code words.length*8}
   * bytes) retaining real padding for narrow cover CX. Shared by aliases.
   */
  private volatile MemorySegment heapEnvelope;
  /** Exact-capacity heap view of {@link #words}; padding inaccessible. */
  private volatile MemorySegment heapView;
  /** Exact byte capacity; never changes (freeze/shrink keep storage). */
  private final int capacity;
  private final Length logical;
  private final boolean frozen;
  private final Pin pin;

  public ByteArray(int capacity) {
    this(capacity, false, 8L);
  }

  public ByteArray(int capacity, boolean pinned) {
    this(capacity, pinned, 8L);
  }

  /** Package-private aligned allocation seam used by {@link ByteArrayOps}. */
  ByteArray(int capacity, boolean pinned, long alignment) {
    if (capacity < 0) {
      throw new IllegalArgumentException("capacity " + capacity);
    }
    if (pinned && (alignment < 8L || (alignment & (alignment - 1L)) != 0L)) {
      throw new IllegalArgumentException("alignment " + alignment);
    }
    this.words = new long[ceilWords(capacity)];
    this.capacity = capacity;
    this.logical = new Length(capacity);
    this.frozen = false;
    this.pin = new Pin(pinned, pinned ? alignment : 8L);
  }

  private ByteArray(
      long[] words, MemorySegment heapEnvelope, MemorySegment heapView, int capacity,
      Length logical, boolean frozen, Pin pin) {
    this.words = words;
    this.heapEnvelope = heapEnvelope;
    this.heapView = heapView;
    this.capacity = capacity;
    this.logical = logical;
    this.frozen = frozen;
    this.pin = pin;
  }

  private MemorySegment heapEnvelope() {
    MemorySegment env = heapEnvelope;
    if (env == null) {
      env = MemorySegment.ofArray(words);
      heapEnvelope = env;
    }
    return env;
  }

  /**
   * Cached heap view (the {@code cachedHeapView} role): lazily initialized
   * once, then reused by every unaligned heap access under {@code
   * synchronized (pin)} so no {@code MemorySegment.ofArray(words)} wrapper
   * is allocated per call. Volatile publication; callers always hold the Pin
   * monitor, so at most one view is installed.
   */
  private MemorySegment heapView() {
    MemorySegment view = heapView;
    if (view == null) {
      view = heapEnvelope().asSlice(0, capacity);
      heapView = view;
    }
    return view;
  }

  /** Checked {@code ceil(byteCapacity/8)} element count (ADR 0022 D1). */
  private static int ceilWords(int byteCapacity) {
    return (int) (((long) byteCapacity + 7) / 8);
  }

  /**
   * W4-3: open a heap/native-view or logical-length transition. Requires the
   * shared Pin monitor; call BEFORE mutating. Bumps the optimistic epoch so
   * a concurrent lock-free fast path observes a different epoch on
   * re-validation and redoes its operation under the monitor against the new
   * representation. Only equality is ever tested, so wrapping is harmless.
   */
  private void beginTransitionLocked() {
    pin.seq++;
  }

  /**
   * W4-3 fast-path entry test: mutable, unpinned, never-shrunk. Reads only
   * volatile/final state, never the monitor. A {@code true} result authorizes
   * exactly-sized lock-free heap accesses followed by {@link
   * #fastHeapStable}; any concurrent transition fails either this test or
   * the post-validation, and the operation is redone under the monitor.
   */
  private boolean fastHeapEligible() {
    return !frozen && !pin.pinned && !pin.shrunkEver;
  }

  /**
   * W4-3 post-validation for one optimistic heap access: no transition was
   * in flight at entry ({@code s1} is still current), the array stayed
   * unpinned with no lifted owner, and the logical length did not move.
   * Requires no monitor; every field read is volatile.
   */
  private boolean fastHeapStable(int s1, int len) {
    return !pin.pinned
        && pin.nativeOwner == null
        && s1 == pin.seq
        && len == logical.value;
  }

  public int length() {
    // W4-3: single volatile read; transitions publish the length under the
    // Pin monitor before/after the epoch bump, and every mutating transition
    // holds the monitor, so this observes a published value either way.
    return logical.value;
  }

  public int capacity() {
    return capacity;
  }

  public boolean isFrozen() {
    return frozen;
  }

  boolean sharesStorageWith(ByteArray other) {
    return other != null && this.words == other.words;
  }

  boolean sharesNativeOwner(Addr addr) {
    if (addr == null || addr.profile != Addr.Profile.NATIVE) {
      return false;
    }
    synchronized (pin) {
      return pin.nativeOwner != null && pin.nativeOwner == addr.owner;
    }
  }

  /**
   * D-125: the canonical native owner backing pinned contents (installed by
   * the validated contents path), or {@code null} when contents were never
   * taken. A downcall through the pinned view may write through this owner,
   * so downcall paths call {@link #markNativeTouched()} instead of marking
   * the owner directly: a fresh pinned array has no owner yet, and the
   * sticky mark propagates when the contents path lazily creates it.
   * Requires the shared Pin monitor.
   */
  NativeSegment nativeSegment() {
    synchronized (pin) {
      return pin.nativeOwner;
    }
  }

  /**
   * D-125: record that C may write through this pinned array's canonical
   * native owner during a downcall (D-109/D-137). When the owner already
   * exists it is marked immediately; when the native view exists but the
   * owner was never installed ({@code pin()} without the contents path),
   * the canonical owner is installed and marked now, so a later contents
   * address observes the same already-touched owner; otherwise the sticky
   * {@code nativeTouched} flag is armed and the validated contents path
   * propagates it to the lazily created owner, so a later {@code
   * readAddrOff} observes the C-written cells. No-op on unpinned arrays.
   * Requires the shared Pin monitor.
   */
  void markNativeTouched() {
    synchronized (pin) {
      if (!pin.pinned) {
        return;
      }
      if (pin.nativeOwner != null) {
        pin.nativeOwner.markNativeTouched();
        return;
      }
      if (pin.nativeView != null) {
        try {
          pin.nativeOwner = NativeSegment.borrowPinnedBuffer(
              pin.nativeView, new AtomicStorage(pin.atomicEnvelope, pin.atomicGate));
          pin.nativeOwner.markNativeTouched();
          return;
        } catch (RuntimeException ignored) {
          // Fall through to the sticky flag.
        }
      }
      pin.nativeTouched = true;
    }
  }

  public boolean isPinned() {
    // W4-3: single volatile read of the shared pin flag.
    return pin.pinned;
  }

  /** Weakly-pinned matches pinned on this host (no moving GC of Java arrays). */
  public boolean isWeaklyPinned() {
    // W4-3: single volatile read of the shared pin flag.
    return pin.pinned;
  }

  /**
   * Snapshot of the live bytes at call time (ADR 0022 D3, authorized API
   * change): bytes {@code [0, length())} agree with the logical contents;
   * bytes {@code [length(), capacity())} are physical (heap) or zero
   * (live-pinned view). The returned array is a copy; writes through it are
   * unsupported and never reach this array. Taken under the Pin monitor.
   */
  public byte[] payload() {
    synchronized (pin) {
      byte[] out = new byte[capacity];
      int n = Math.min(logical.value, capacity);
      if (n == 0) {
        return out;
      }
      if (usePinViewLocked()) {
        ByteBuffer view = pin.nativeView;
        int m = Math.min(n, view.capacity());
        for (int i = 0; i < m; i++) {
          out[i] = view.get(i);
        }
        return out;
      }
      MemorySegment.copy(heapView(), 0, MemorySegment.ofArray(out), 0, capacity);
      return out;
    }
  }

  public byte readInt8(int i) {
    // W4-3: optimistic fast path (exactly-sized byte access, no RMW).
    int s1 = pin.seq;
    if (fastHeapEligible()) {
      int len = logical.value;
      if (i >= 0 && (long) i + 1 <= len) {
        byte v = heapView().get(ValueLayout.JAVA_BYTE, (long) i);
        if (fastHeapStable(s1, len)) {
          return v;
        }
      }
    }
    synchronized (pin) {
      bounds(i, 1);
      return load8Locked(i);
    }
  }

  public void writeInt8(int i, byte v) {
    // W4-3: optimistic fast path; redo under the monitor when unstable.
    int s1 = pin.seq;
    if (fastHeapEligible()) {
      int len = logical.value;
      if (i >= 0 && (long) i + 1 <= len) {
        heapView().set(ValueLayout.JAVA_BYTE, (long) i, v);
        if (fastHeapStable(s1, len)) {
          return;
        }
      }
    }
    synchronized (pin) {
      mutate();
      bounds(i, 1);
      refuseIfLiftedIntersect("writeInt8", i, 1);
      store8Locked(i, v);
    }
  }

  public short readInt16(int i) {
    // W4-3: optimistic fast path (exactly-sized 2-byte access, no RMW).
    int s1 = pin.seq;
    if (fastHeapEligible()) {
      int len = logical.value;
      if (i >= 0 && (long) i + 2 <= len) {
        short v = (short) VH_I16_PLAIN.get(heapView(), (long) i);
        if (fastHeapStable(s1, len)) {
          return v;
        }
      }
    }
    synchronized (pin) {
      bounds(i, 2);
      if (usePinViewLocked()) {
        return pin.nativeView.getShort(i);
      }
      return (short) VH_I16_PLAIN.get(heapView(), (long) i);
    }
  }

  public void writeInt16(int i, short v) {
    // W4-3: optimistic fast path; redo under the monitor when unstable.
    int s1 = pin.seq;
    if (fastHeapEligible()) {
      int len = logical.value;
      if (i >= 0 && (long) i + 2 <= len) {
        VH_I16_PLAIN.set(heapView(), (long) i, v);
        if (fastHeapStable(s1, len)) {
          return;
        }
      }
    }
    synchronized (pin) {
      mutate();
      bounds(i, 2);
      refuseIfLiftedIntersect("writeInt16", i, 2);
      if (usePinViewLocked()) {
        pin.nativeView.putShort(i, v);
        return;
      }
      VH_I16_PLAIN.set(heapView(), (long) i, v);
    }
  }

  public int readInt32(int i) {
    // W4-3: optimistic fast path (exactly-sized 4-byte access, no RMW).
    int s1 = pin.seq;
    if (fastHeapEligible()) {
      int len = logical.value;
      if (i >= 0 && (long) i + 4 <= len) {
        int v = (int) VH_I32_PLAIN.get(heapView(), (long) i);
        if (fastHeapStable(s1, len)) {
          return v;
        }
      }
    }
    synchronized (pin) {
      bounds(i, 4);
      if (usePinViewLocked()) {
        return pin.nativeView.getInt(i);
      }
      if ((i & 3) == 0) {
        return (int) (words[i >>> 3] >>> ((i & 7) << 3));
      }
      return (int) VH_I32_PLAIN.get(heapView(), (long) i);
    }
  }

  public void writeInt32(int i, int v) {
    // W4-3: optimistic fast path; redo under the monitor when unstable.
    int s1 = pin.seq;
    if (fastHeapEligible()) {
      int len = logical.value;
      if (i >= 0 && (long) i + 4 <= len) {
        VH_I32_PLAIN.set(heapView(), (long) i, v);
        if (fastHeapStable(s1, len)) {
          return;
        }
      }
    }
    synchronized (pin) {
      mutate();
      bounds(i, 4);
      refuseIfLiftedIntersect("writeInt32", i, 4);
      if (usePinViewLocked()) {
        pin.nativeView.putInt(i, v);
        return;
      }
      if ((i & 3) == 0) {
        int shift = (i & 7) << 3;
        words[i >>> 3] =
            (words[i >>> 3] & ~(0xFFFFFFFFL << shift)) | ((v & 0xFFFFFFFFL) << shift);
        return;
      }
      VH_I32_PLAIN.set(heapView(), (long) i, v);
    }
  }

  public long readInt64(int i) {
    // W4-3: optimistic fast path (exactly-sized 8-byte access, no RMW).
    int s1 = pin.seq;
    if (fastHeapEligible()) {
      int len = logical.value;
      if (i >= 0 && (long) i + 8 <= len) {
        long v = (long) VH_I64_PLAIN.get(heapView(), (long) i);
        if (fastHeapStable(s1, len)) {
          return v;
        }
      }
    }
    synchronized (pin) {
      bounds(i, 8);
      if (usePinViewLocked()) {
        return pin.nativeView.getLong(i);
      }
      if ((i & 7) == 0) {
        return words[i >>> 3];
      }
      return (long) VH_I64_PLAIN.get(heapView(), (long) i);
    }
  }

  public void writeInt64(int i, long v) {
    // W4-3: optimistic fast path; redo under the monitor when unstable.
    int s1 = pin.seq;
    if (fastHeapEligible()) {
      int len = logical.value;
      if (i >= 0 && (long) i + 8 <= len) {
        VH_I64_PLAIN.set(heapView(), (long) i, v);
        if (fastHeapStable(s1, len)) {
          return;
        }
      }
    }
    synchronized (pin) {
      mutate();
      bounds(i, 8);
      refuseIfLiftedIntersect("writeInt64", i, 8);
      if (usePinViewLocked()) {
        pin.nativeView.putLong(i, v);
        return;
      }
      if ((i & 7) == 0) {
        words[i >>> 3] = v;
        return;
      }
      VH_I64_PLAIN.set(heapView(), (long) i, v);
    }
  }

  public float readFloat(int i) {
    // W4-3: optimistic fast path (exactly-sized 4-byte access, no RMW).
    int s1 = pin.seq;
    if (fastHeapEligible()) {
      int len = logical.value;
      if (i >= 0 && (long) i + 4 <= len) {
        float v = (float) VH_F32_PLAIN.get(heapView(), (long) i);
        if (fastHeapStable(s1, len)) {
          return v;
        }
      }
    }
    synchronized (pin) {
      bounds(i, 4);
      if (usePinViewLocked()) {
        return pin.nativeView.getFloat(i);
      }
      if ((i & 3) == 0) {
        return Float.intBitsToFloat((int) (words[i >>> 3] >>> ((i & 7) << 3)));
      }
      return (float) VH_F32_PLAIN.get(heapView(), (long) i);
    }
  }

  public void writeFloat(int i, float v) {
    // W4-3: optimistic fast path; redo under the monitor when unstable.
    int s1 = pin.seq;
    if (fastHeapEligible()) {
      int len = logical.value;
      if (i >= 0 && (long) i + 4 <= len) {
        VH_F32_PLAIN.set(heapView(), (long) i, v);
        if (fastHeapStable(s1, len)) {
          return;
        }
      }
    }
    synchronized (pin) {
      mutate();
      bounds(i, 4);
      refuseIfLiftedIntersect("writeFloat", i, 4);
      if (usePinViewLocked()) {
        pin.nativeView.putFloat(i, v);
        return;
      }
      if ((i & 3) == 0) {
        int bits = Float.floatToRawIntBits(v);
        int shift = (i & 7) << 3;
        words[i >>> 3] =
            (words[i >>> 3] & ~(0xFFFFFFFFL << shift)) | ((bits & 0xFFFFFFFFL) << shift);
        return;
      }
      VH_F32_PLAIN.set(heapView(), (long) i, v);
    }
  }

  public double readDouble(int i) {
    // W4-3: optimistic fast path (exactly-sized 8-byte access, no RMW).
    int s1 = pin.seq;
    if (fastHeapEligible()) {
      int len = logical.value;
      if (i >= 0 && (long) i + 8 <= len) {
        double v = (double) VH_F64_PLAIN.get(heapView(), (long) i);
        if (fastHeapStable(s1, len)) {
          return v;
        }
      }
    }
    synchronized (pin) {
      bounds(i, 8);
      if (usePinViewLocked()) {
        return pin.nativeView.getDouble(i);
      }
      if ((i & 7) == 0) {
        return Double.longBitsToDouble(words[i >>> 3]);
      }
      return (double) VH_F64_PLAIN.get(heapView(), (long) i);
    }
  }

  public void writeDouble(int i, double v) {
    // W4-3: optimistic fast path; redo under the monitor when unstable.
    int s1 = pin.seq;
    if (fastHeapEligible()) {
      int len = logical.value;
      if (i >= 0 && (long) i + 8 <= len) {
        VH_F64_PLAIN.set(heapView(), (long) i, v);
        if (fastHeapStable(s1, len)) {
          return;
        }
      }
    }
    synchronized (pin) {
      mutate();
      bounds(i, 8);
      refuseIfLiftedIntersect("writeDouble", i, 8);
      if (usePinViewLocked()) {
        pin.nativeView.putDouble(i, v);
        return;
      }
      if ((i & 7) == 0) {
        words[i >>> 3] = Double.doubleToRawLongBits(v);
        return;
      }
      VH_F64_PLAIN.set(heapView(), (long) i, v);
    }
  }

  /** Explicit-order accessors (tests / non-primop). */
  public int readInt32(int i, ByteOrder order) {
    synchronized (pin) {
      bounds(i, 4);
      if (usePinViewLocked()) {
        return pin.nativeView.duplicate().order(order).getInt(i);
      }
      byte[] cell = new byte[4];
      MemorySegment.copy(heapView(), i, MemorySegment.ofArray(cell), 0, 4);
      return ByteBuffer.wrap(cell).order(order).getInt();
    }
  }

  public void writeInt32(int i, int v, ByteOrder order) {
    synchronized (pin) {
      mutate();
      bounds(i, 4);
      refuseIfLiftedIntersect("writeInt32", i, 4);
      if (usePinViewLocked()) {
        pin.nativeView.duplicate().order(order).putInt(i, v);
        return;
      }
      byte[] cell = new byte[4];
      ByteBuffer.wrap(cell).order(order).putInt(v);
      MemorySegment.copy(MemorySegment.ofArray(cell), 0, heapView(), i, 4);
    }
  }

  public long readInt64(int i, ByteOrder order) {
    synchronized (pin) {
      bounds(i, 8);
      if (usePinViewLocked()) {
        return pin.nativeView.duplicate().order(order).getLong(i);
      }
      byte[] cell = new byte[8];
      MemorySegment.copy(heapView(), i, MemorySegment.ofArray(cell), 0, 8);
      return ByteBuffer.wrap(cell).order(order).getLong();
    }
  }

  public void writeInt64(int i, long v, ByteOrder order) {
    synchronized (pin) {
      mutate();
      bounds(i, 8);
      refuseIfLiftedIntersect("writeInt64", i, 8);
      if (usePinViewLocked()) {
        pin.nativeView.duplicate().order(order).putLong(i, v);
        return;
      }
      byte[] cell = new byte[8];
      ByteBuffer.wrap(cell).order(order).putLong(v);
      MemorySegment.copy(MemorySegment.ofArray(cell), 0, heapView(), i, 8);
    }
  }

  /**
   * SIMD ByteArray memory seam, coordinator-frozen (Goal 0024 MEM): a
   * whole-span byte snapshot under one Pin hold. Validates the entire
   * logical span with {@link #bounds} before copying, then copies with
   * {@link #load8Locked} into a fresh array, so representation selection
   * stays inside the existing Pin discipline and a late failure cannot
   * leave a partial result. Uses logical length, never capacity. Reads
   * overlapping lifted-cell bytes return the stored bytes without any
   * lifted-cell interpretation (UNQUALIFIED, carried from F-STAB).
   * Package-private: callable only by the vector helper in this package.
   */
  byte[] snapshotBytes(int byteOffset, int byteLength) {
    synchronized (pin) {
      bounds(byteOffset, byteLength);
      byte[] out = new byte[byteLength];
      for (int i = 0; i < byteLength; i++) {
        out[i] = load8Locked(byteOffset + i);
      }
      return out;
    }
  }

  /**
   * SIMD ByteArray memory seam, coordinator-frozen (Goal 0024 MEM): a
   * whole-span byte write under one Pin hold. Defensively copies the
   * input, then under the monitor runs {@link #mutate}, validates the
   * entire logical span, refuses a whole-span lifted-cell intersection
   * (scalar {@code writeInt8/16/32/64} intersect-only rule; disjoint
   * cells pass — the {@link #copy} any-cell restructuring restriction
   * is deliberately NOT imported), and only then writes through {@link
   * #store8Locked}. No validation failure occurs after the first
   * destination byte changes. Uses logical length, never
   * capacity/padding. Mutual exclusion is the Pin monitor only; this
   * makes no hardware atomic vector-access claim. Package-private:
   * callable only by the vector helper in this package.
   */
  void writeBytes(int byteOffset, byte[] encoded) {
    if (encoded == null) {
      throw new NullPointerException("null SIMD vector encoding");
    }
    byte[] staged = encoded.clone();
    synchronized (pin) {
      mutate();
      bounds(byteOffset, staged.length);
      refuseIfLiftedIntersect("writeBytes", byteOffset, staged.length);
      for (int i = 0; i < staged.length; i++) {
        store8Locked(byteOffset + i, staged[i]);
      }
    }
  }

  /**
   * Goal 0031 S0 managed-span capture seam (source-side, plain-span only).
   *
   * <p>Copies at most {@code maxSnapshot} bytes of the logical span
   * {@code [byteOffset, byteOffset + byteLength)} into an isolated
   * {@code byte[]} owned by the caller. Returns {@code null} (documented
   * generic refusal) on any bad span: negative inputs, over-capacity length,
   * narrowing above {@link Integer#MAX_VALUE}, out-of-logical bounds, or a
   * registered lifted-cell intersection. Takes and releases the SourcePin
   * inside this call; callers must release it before taking any snapshot
   * table monitor (Goal 0031 lock ordering).
   *
   * <p>Representation note: this tree carries heap and pinned views behind
   * one shared Pin monitor with lifted cells on the pin owner (no
   * {@code seg}/{@code liftedCells} fields), so the copy goes through the
   * canonical {@link #load8Locked} selector and the lifted scan goes through
   * the owner table. The refusal contract matches the Goal 0031 candidate:
   * any lifted cell intersecting {@code [off, off + len)} refuses; an empty
   * span refuses only when a cell strictly covers {@code off}
   * ({@code at < off < at + 8}, so an empty span abutting a cell start
   * passes).
   */
  byte[] s0CapturePlainSpan(long byteOffset, long byteLength, int maxSnapshot) {
    if (maxSnapshot < 0 || byteOffset < 0 || byteLength < 0 || byteLength > maxSnapshot
        || byteOffset > Integer.MAX_VALUE) {
      return null;
    }
    int off = (int) byteOffset;
    int len = (int) byteLength;
    synchronized (pin) {
      if (byteOffset > logical.value || byteLength > (long) logical.value - byteOffset) {
        return null;
      }
      if (s0LiftedIntersectsLocked(off, len)) {
        return null;
      }
      byte[] out = new byte[len];
      for (int i = 0; i < len; i++) {
        out[i] = load8Locked(off + i);
      }
      return out;
    }
  }

  /**
   * Goal 0031 S0 managed-span writeback seam (destination-side, plain-span
   * only). Copies {@code snapshot} into the logical span {@code [byteOffset,
   * byteOffset + byteLength)} and returns a status code: {@code 0} success,
   * {@code -1} length mismatch ({@code S0BadLength}), {@code -2}
   * offset/bounds/narrowing ({@code S0BadBounds}), {@code -3} frozen
   * destination ({@code S0FrozenDest}), {@code -4} registered lifted cells in
   * the destination span ({@code S0LiftedSpan}). The whole preflight runs
   * before the first store; takes and releases the DestPin inside this call.
   * Same representation note as {@link #s0CapturePlainSpan}.
   */
  int s0WritebackPlainSpan(long byteOffset, long byteLength, byte[] snapshot) {
    synchronized (pin) {
      if (snapshot == null) {
        return -1;
      }
      if (byteLength < 0 || byteLength != snapshot.length) {
        return -1;
      }
      if (byteOffset < 0 || byteOffset > Integer.MAX_VALUE) {
        return -2;
      }
      int off = (int) byteOffset;
      int len = snapshot.length;
      if (byteOffset > logical.value || byteLength > (long) logical.value - byteOffset) {
        return -2;
      }
      if (frozen) {
        return -3;
      }
      if (s0LiftedIntersectsLocked(off, len)) {
        return -4;
      }
      for (int i = 0; i < len; i++) {
        store8Locked(off + i, snapshot[i]);
      }
      return 0;
    }
  }

  /**
   * Goal 0031 S0 plain-span lifted-cell intersection probe (no throw).
   * Requires the shared Pin monitor. Any cell overlapping {@code [off, off +
   * len)} intersects; an empty span intersects only a cell strictly covering
   * {@code off}. A null or empty owner table never intersects.
   */
  private boolean s0LiftedIntersectsLocked(int off, int len) {
    NativeSegment.StablePtrCellTable t = liftedLocked();
    if (t == null || t.cells().isEmpty()) {
      return false;
    }
    if (len > 0) {
      long end = (long) off + (long) len;
      for (long at : t.cells().keySet()) {
        if (at < end && (long) off < at + 8) {
          return true;
        }
      }
      return false;
    }
    for (long at : t.cells().keySet()) {
      if (at < off && (long) off < at + 8) {
        return true;
      }
    }
    return false;
  }

  // --- Word/32/64 atomics (ADR 0022 D4; int BYTE offsets, SC + Pin). ---

  /**
   * Volatile word read. Refuses frozen arrays (native takes {@code
   * MutableByteArray#}; frozen reachability is aliasing only).
   */
  public long atomicReadWord(int i) {
    synchronized (pin) {
      mutate();
      bounds(i, 8);
      align(i, 8);
      MemorySegment view = selectAtomicLocked();
      synchronized (selectGateLocked()) {
        return (long) VH_I64_ATOMIC.getVolatile(view, (long) i);
      }
    }
  }

  /** Volatile word write. */
  public void atomicWriteWord(int i, long v) {
    synchronized (pin) {
      mutate();
      bounds(i, 8);
      align(i, 8);
      refuseIfLiftedIntersect("atomicWriteWord", i, 8);
      MemorySegment view = selectAtomicLocked();
      synchronized (selectGateLocked()) {
        VH_I64_ATOMIC.setVolatile(view, (long) i, v);
      }
    }
  }

  /**
   * Word compare-and-exchange. Returns the single volatile witness (never a
   * later get); no retries.
   */
  public long casWord(int i, long expected, long desired) {
    synchronized (pin) {
      mutate();
      bounds(i, 8);
      align(i, 8);
      refuseIfLiftedIntersect("casWord", i, 8);
      MemorySegment view = selectAtomicLocked();
      synchronized (selectGateLocked()) {
        return (long) VH_I64_ATOMIC.compareAndExchange(view, (long) i, expected, desired);
      }
    }
  }

  /** 32-bit compare-and-exchange on the exact int lane. */
  public int casInt32(int i, int expected, int desired) {
    synchronized (pin) {
      mutate();
      bounds(i, 4);
      align(i, 4);
      refuseIfLiftedIntersect("casInt32", i, 4);
      MemorySegment view = selectAtomicLocked();
      synchronized (selectGateLocked()) {
        return (int) VH_I32_ATOMIC.compareAndExchange(view, (long) i, expected, desired);
      }
    }
  }

  /** 64-bit compare-and-exchange. */
  public long casInt64(int i, long expected, long desired) {
    synchronized (pin) {
      mutate();
      bounds(i, 8);
      align(i, 8);
      refuseIfLiftedIntersect("casInt64", i, 8);
      MemorySegment view = selectAtomicLocked();
      synchronized (selectGateLocked()) {
        return (long) VH_I64_ATOMIC.compareAndExchange(view, (long) i, expected, desired);
      }
    }
  }

  /** Atomic fetch-and-add; returns the old value. */
  public long fetchAddWord(int i, long operand) {
    synchronized (pin) {
      mutate();
      bounds(i, 8);
      align(i, 8);
      refuseIfLiftedIntersect("fetchAddWord", i, 8);
      MemorySegment view = selectAtomicLocked();
      synchronized (selectGateLocked()) {
        return (long) VH_I64_ATOMIC.getAndAdd(view, (long) i, operand);
      }
    }
  }

  /**
   * Atomic fetch-and-subtract via {@code getAndAdd(-operand)}, modulo 2^64
   * including {@link Long#MIN_VALUE}; returns the old value.
   */
  public long fetchSubWord(int i, long operand) {
    synchronized (pin) {
      mutate();
      bounds(i, 8);
      align(i, 8);
      refuseIfLiftedIntersect("fetchSubWord", i, 8);
      MemorySegment view = selectAtomicLocked();
      synchronized (selectGateLocked()) {
        return (long) VH_I64_ATOMIC.getAndAdd(view, (long) i, -operand);
      }
    }
  }

  /** Atomic fetch-and-AND; returns the old value. */
  public long fetchAndWord(int i, long operand) {
    synchronized (pin) {
      mutate();
      bounds(i, 8);
      align(i, 8);
      refuseIfLiftedIntersect("fetchAndWord", i, 8);
      MemorySegment view = selectAtomicLocked();
      synchronized (selectGateLocked()) {
        return (long) VH_I64_ATOMIC.getAndBitwiseAnd(view, (long) i, operand);
      }
    }
  }

  /** Atomic fetch-and-OR; returns the old value. */
  public long fetchOrWord(int i, long operand) {
    synchronized (pin) {
      mutate();
      bounds(i, 8);
      align(i, 8);
      refuseIfLiftedIntersect("fetchOrWord", i, 8);
      MemorySegment view = selectAtomicLocked();
      synchronized (selectGateLocked()) {
        return (long) VH_I64_ATOMIC.getAndBitwiseOr(view, (long) i, operand);
      }
    }
  }

  /** Atomic fetch-and-XOR; returns the old value. */
  public long fetchXorWord(int i, long operand) {
    synchronized (pin) {
      mutate();
      bounds(i, 8);
      align(i, 8);
      refuseIfLiftedIntersect("fetchXorWord", i, 8);
      MemorySegment view = selectAtomicLocked();
      synchronized (selectGateLocked()) {
        return (long) VH_I64_ATOMIC.getAndBitwiseXor(view, (long) i, operand);
      }
    }
  }

  // --- Narrow 8/16-bit cover CX (W5; package-private pin-serialized seam). ---

  /**
   * One pin-serialized 8-bit cover step at byte offset {@code o}: logical
   * bounds ({@code o > len-1} refuses), frozen refusal, then ONE volatile
   * 32-bit cover CX on the padded envelope. The RMW mask preserves neighbors
   * and padding; the full-width CX stores all four bytes. Returns the single
   * volatile cover witness. Cover contention retries in the caller, never a
   * false narrow-mismatch witness.
   */
  int caxInt8(int o, int guess, int expected, int desired) {
    synchronized (pin) {
      mutate();
      bounds(o, 1);
      int cover = o & ~3;
      refuseIfLiftedIntersect("caxInt8", cover, 4);
      int shift = (o & 3) * 8;
      int mask = 0xFF << shift;
      int e = expected & 0xFF;
      int d = desired & 0xFF;
      int desiredCover =
          (((guess >>> shift) & 0xFF) == e) ? ((guess & ~mask) | (d << shift)) : guess;
      MemorySegment envelope = selectEnvelopeLocked();
      synchronized (selectGateLocked()) {
        return (int) VH_I32_ATOMIC.compareAndExchange(envelope, (long) cover, guess, desiredCover);
      }
    }
  }

  /**
   * One pin-serialized 16-bit cover step at byte offset {@code o} (even by
   * construction): logical bounds ({@code o > len-2} refuses), frozen refusal,
   * then ONE volatile 32-bit cover CX on the padded envelope. Neighbor and
   * padding preservation and caller-retry discipline match {@link #caxInt8}.
   * Returns the single volatile cover witness.
   */
  int caxInt16(int o, int guess, int expected, int desired) {
    synchronized (pin) {
      mutate();
      bounds(o, 2);
      int cover = o & ~3;
      refuseIfLiftedIntersect("caxInt16", cover, 4);
      int shift = (o & 2) * 8;
      int mask = 0xFFFF << shift;
      int e = expected & 0xFFFF;
      int d = desired & 0xFFFF;
      int desiredCover =
          (((guess >>> shift) & 0xFFFF) == e) ? ((guess & ~mask) | (d << shift)) : guess;
      MemorySegment envelope = selectEnvelopeLocked();
      synchronized (selectGateLocked()) {
        return (int) VH_I32_ATOMIC.compareAndExchange(envelope, (long) cover, guess, desiredCover);
      }
    }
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
    refuseIfLiftedCells("shrinkByteArray#");
    beginTransitionLocked(); // W4-3: length and tail bytes change below.
    pin.shrunkEver = true;
    if (newLogical < 0 || newLogical > logical.value) {
      throw new IndexOutOfBoundsException(
          "shrink " + newLogical + " of " + logical.value);
    }
    heapView().asSlice(newLogical, capacity - newLogical).fill((byte) 0);
    if (usePinViewLocked()) {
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
    refuseIfLiftedCells("resizeMutableByteArray#");
    beginTransitionLocked(); // W4-3: length (and maybe the view) change below.
    if (newLogical < logical.value) {
      pin.shrunkEver = true;
    }
    if (newLogical < 0) {
      throw new IndexOutOfBoundsException("resize " + newLogical);
    }
    if (newLogical <= capacity) {
      if (newLogical < logical.value) {
        heapView().asSlice(newLogical, capacity - newLogical).fill((byte) 0);
        if (usePinViewLocked()) {
          int end = Math.min(pin.nativeView.capacity(), pin.nativeView.limit());
          for (int i = newLogical; i < end; i++) {
            pin.nativeView.put(i, (byte) 0);
          }
        }
      }
      // TB-3: pin() sized the native view to the (possibly shrunk) logical
      // length; in-place grow must enlarge capacity/limit or absolute R/W
      // and a later pin() throw.
      if (usePinViewLocked()) {
        ensureNativeViewCapacity(newLogical);
      }
      logical.value = newLogical;
      return this;
    }
    // GHC permits resize to return a fresh unpinned array when growth cannot
    // happen in place. Keep this fresh-allocation path at the ordinary
    // minimum alignment; only replacement of the same live pinned view
    // retains the requested alignment.
    ByteArray grown = new ByteArray(newLogical, pin.pinned);
    copyBytesLocked(this, 0, grown, 0, logical.value);
    grown.logical.value = newLogical;
    return grown;
  }

  public void setRange(int offset, int len, byte value) {
    // W4-3: optimistic fast path (one bulk fill, validated); redo on instability.
    int s1 = pin.seq;
    if (fastHeapEligible()) {
      int snapLen = logical.value;
      if (len >= 0 && offset >= 0 && (long) offset + len <= snapLen) {
        if (len > 0) {
          heapView().asSlice(offset, len).fill(value);
        }
        if (fastHeapStable(s1, snapLen)) {
          return;
        }
      }
    }
    synchronized (pin) {
      mutate();
      bounds(offset, len == 0 ? 0 : 1);
      if (len < 0 || offset > logical.value - len) {
        throw new IndexOutOfBoundsException("set " + offset + "+" + len);
      }
      refuseIfLiftedIntersect("setByteArray#", offset, len);
      if (usePinViewLocked()) {
        for (int i = 0; i < len; i++) {
          pin.nativeView.put(offset + i, value);
        }
        return;
      }
      if (len > 0) {
        heapView().asSlice(offset, len).fill(value);
      }
    }
  }

  /** Tie-breaker for the rare equal identity-hash ordered Pin pair. */
  private static final Object PIN_ORDER_TIE = new Object();

  /**
   * Copy under the Pin discipline (ADR 0022 D2): every bounds, mutability,
   * lifted-cell, and store step runs under {@code synchronized (pin)}. The
   * shared-Pin case holds the one monitor once and preserves memmove.
   * Distinct arrays hold both Pin monitors nested in a fixed identity-hash
   * order (tie-breaker under {@link #PIN_ORDER_TIE}), so concurrent
   * opposite-direction copies cannot deadlock. Heap-backed pairs use the
   * allocation-free fast paths inside the monitors: word multiples move
   * through the JVM arraycopy intrinsic (memmove semantics, same-array
   * overlap included); mixed spans use one bulk segment transfer between
   * the cached heap views.
   */
  public static void copy(
      ByteArray src, int srcOff, ByteArray dst, int dstOff, int n) {
    if (n < 0) {
      throw new IndexOutOfBoundsException("copy n=" + n);
    }
    // W4-3: optimistic heap-heap fast path (one bulk transfer, no monitors,
    // no deadlock ordering needed); redo under the monitors on instability.
    // The destination must be mutable; a frozen source reads fine.
    if (!dst.frozen) {
      Pin sp = src.pin;
      Pin dp = dst.pin;
      int s1 = sp.seq;
      int d1 = dp.seq;
      if (!sp.pinned && !dp.pinned && !sp.shrunkEver && !dp.shrunkEver) {
        int sLen = src.logical.value;
        int dLen = dst.logical.value;
        if (srcOff >= 0 && dstOff >= 0
            && (long) srcOff + n <= sLen && (long) dstOff + n <= dLen) {
          if (n > 0) {
            MemorySegment.copy(src.heapView(), srcOff, dst.heapView(), dstOff, n);
          }
          if (!sp.pinned && !dp.pinned
              && sp.nativeOwner == null && dp.nativeOwner == null
              && s1 == sp.seq && d1 == dp.seq
              && sLen == src.logical.value && dLen == dst.logical.value) {
            return;
          }
        }
      }
    }
    if (src.pin == dst.pin) {
      synchronized (src.pin) {
        copyBothLocked(src, srcOff, dst, dstOff, n);
      }
      return;
    }
    Pin p1 = src.pin;
    Pin p2 = dst.pin;
    int h1 = System.identityHashCode(p1);
    int h2 = System.identityHashCode(p2);
    if (h1 != h2) {
      Pin first = h1 < h2 ? p1 : p2;
      Pin second = h1 < h2 ? p2 : p1;
      synchronized (first) {
        synchronized (second) {
          copyBothLocked(src, srcOff, dst, dstOff, n);
        }
      }
      return;
    }
    synchronized (PIN_ORDER_TIE) {
      synchronized (p1) {
        synchronized (p2) {
          copyBothLocked(src, srcOff, dst, dstOff, n);
        }
      }
    }
  }

  /**
   * Bulk copy with both (or the shared) Pin monitors held. Heap-backed pairs
   * stay allocation-free: aligned word multiples via {@code System.arraycopy},
   * mixed spans via one transfer between the cached heap views. Anything
   * touching a live pinned view uses one bulk transfer between the live
   * segments. Requires the caller to hold the source and destination Pins
   * (one hold when shared).
   */
  private static void copyBothLocked(
      ByteArray src, int srcOff, ByteArray dst, int dstOff, int n) {
    src.checkCopyRange(srcOff, n);
    src.refuseIfLiftedCells("copyByteArray#");
    dst.mutate();
    dst.checkCopyRange(dstOff, n);
    dst.refuseIfLiftedCells("copyByteArray#");
    if (n == 0) {
      return;
    }
    if (!src.usePinViewLocked() && !dst.usePinViewLocked()) {
      if ((srcOff & 7) == 0 && (dstOff & 7) == 0 && (n & 7) == 0) {
        System.arraycopy(src.words, srcOff >>> 3, dst.words, dstOff >>> 3, n >>> 3);
        return;
      }
      MemorySegment.copy(src.heapView(), srcOff, dst.heapView(), dstOff, n);
      return;
    }
    // One bulk transfer with memmove semantics: same-buffer overlap
    // copies correctly with no staging allocation.
    MemorySegment.copy(
        src.liveSegmentLocked(), srcOff, dst.liveSegmentLocked(), dstOff, n);
  }

  /**
   * Bulk copy of {@code [srcOff, srcOff+n)} to a native segment. Takes the
   * source Pin only; no staging allocation. The caller validates the
   * destination span (and the vendor overlap precondition) before calling;
   * source bounds and lifted-cell checks run here under the Pin.
   */
  void copyRangeToSegment(int srcOff, MemorySegment dstSeg, long dstOff, int n) {
    synchronized (pin) {
      checkCopyRange(srcOff, n);
      refuseIfLiftedCells("copyByteArray#");
      if (n == 0) {
        return;
      }
      MemorySegment.copy(liveSegmentLocked(), srcOff, dstSeg, dstOff, n);
    }
  }

  /**
   * Bulk copy of {@code [srcOff, srcOff+n)} from a native segment into
   * {@code [dstOff, dstOff+n)}. Takes the destination Pin only; no staging
   * allocation. The caller validates the source span before calling;
   * destination bounds, mutability, and lifted-cell checks run here under
   * the Pin.
   */
  void copyFromSegment(int dstOff, MemorySegment srcSeg, long srcOff, int n) {
    synchronized (pin) {
      mutate();
      checkCopyRange(dstOff, n);
      refuseIfLiftedCells("copyByteArray#");
      if (n == 0) {
        return;
      }
      MemorySegment.copy(srcSeg, srcOff, liveSegmentLocked(), dstOff, n);
    }
  }

  /** Requires this array's Pin monitor. */
  private void checkCopyRange(int off, int n) {
    bounds(off, n == 0 ? 0 : 1);
    if (off > logical.value - n) {
      throw new IndexOutOfBoundsException("copy range");
    }
  }

  /**
   * memcmp-style: negative / zero / positive Int# (GHC compareByteArrays#).
   * Every bounds step runs under {@code synchronized (pin)}. The shared-Pin
   * case holds the one monitor once; distinct arrays hold both Pin monitors
   * nested in a fixed identity-hash order (tie-breaker under {@link
   * #PIN_ORDER_TIE}). Heap-backed pairs use the allocation-free fast paths
   * inside the monitors: word-aligned spans compare 64-bit words directly
   * (little-endian words compare as unsigned byte-reversed magnitudes);
   * anything else falls back to the vectorized mismatch over the cached heap
   * envelopes.
   */
  public static int compare(
      ByteArray a, int aOff, ByteArray b, int bOff, int n) {
    if (n < 0) {
      throw new IndexOutOfBoundsException("compare n=" + n);
    }
    // W4-3: optimistic heap-heap fast path (bulk mismatch, no monitors);
    // redo under the monitors on instability. Reads need no mutability.
    {
      Pin ap = a.pin;
      Pin bp = b.pin;
      int s1 = ap.seq;
      int s2 = bp.seq;
      if (!ap.pinned && !bp.pinned && !ap.shrunkEver && !bp.shrunkEver) {
        int aLen = a.logical.value;
        int bLen = b.logical.value;
        if (aOff >= 0 && bOff >= 0
            && (long) aOff + n <= aLen && (long) bOff + n <= bLen) {
          int d;
          if (n == 0) {
            d = 0;
          } else {
            MemorySegment av = a.heapView();
            MemorySegment bv = b.heapView();
            long diff = MemorySegment.mismatch(
                av, aOff, (long) aOff + n, bv, bOff, (long) bOff + n);
            if (diff < 0) {
              d = 0;
            } else {
              int ai = aOff + (int) diff;
              int bi = bOff + (int) diff;
              d = (av.get(ValueLayout.JAVA_BYTE, (long) ai) & 0xff)
                  - (bv.get(ValueLayout.JAVA_BYTE, (long) bi) & 0xff);
            }
          }
          if (!ap.pinned && !bp.pinned
              && ap.nativeOwner == null && bp.nativeOwner == null
              && s1 == ap.seq && s2 == bp.seq
              && aLen == a.logical.value && bLen == b.logical.value) {
            return d;
          }
        }
      }
    }
    if (a.pin == b.pin) {
      synchronized (a.pin) {
        return compareBothLocked(a, aOff, b, bOff, n);
      }
    }
    Pin p1 = a.pin;
    Pin p2 = b.pin;
    int h1 = System.identityHashCode(p1);
    int h2 = System.identityHashCode(p2);
    if (h1 != h2) {
      Pin first = h1 < h2 ? p1 : p2;
      Pin second = h1 < h2 ? p2 : p1;
      synchronized (first) {
        synchronized (second) {
          return compareBothLocked(a, aOff, b, bOff, n);
        }
      }
    }
    synchronized (PIN_ORDER_TIE) {
      synchronized (p1) {
        synchronized (p2) {
          return compareBothLocked(a, aOff, b, bOff, n);
        }
      }
    }
  }

  /**
   * memcmp with both (or the shared) Pin monitors held. Requires the caller
   * to hold array {@code a}'s and array {@code b}'s Pins (one hold when
   * shared).
   */
  private static int compareBothLocked(
      ByteArray a, int aOff, ByteArray b, int bOff, int n) {
    a.checkCompareRange(aOff, n);
    b.checkCompareRange(bOff, n);
    if (n == 0) {
      return 0;
    }
    if (a == b && aOff == bOff) {
      return 0;
    }
    if (!a.usePinViewLocked() && !b.usePinViewLocked()) {
      if ((aOff & 7) == 0 && (bOff & 7) == 0) {
        int aw = aOff >>> 3;
        int bw = bOff >>> 3;
        int fullWords = n >>> 3;
        for (int k = 0; k < fullWords; k++) {
          long wa = a.words[aw + k];
          long wb = b.words[bw + k];
          if (wa != wb) {
            return Long.compareUnsigned(Long.reverseBytes(wa), Long.reverseBytes(wb));
          }
        }
        int tail = n & 7;
        if (tail != 0) {
          long wa = a.words[aw + fullWords];
          long wb = b.words[bw + fullWords];
          for (int j = 0; j < tail; j++) {
            int ba = (int) ((wa >>> (j << 3)) & 0xff);
            int bb = (int) ((wb >>> (j << 3)) & 0xff);
            if (ba != bb) {
              return ba - bb;
            }
          }
        }
        return 0;
      }
      long diff = MemorySegment.mismatch(
          a.heapEnvelope(), aOff, (long) aOff + n,
          b.heapEnvelope(), bOff, (long) bOff + n);
      if (diff < 0) {
        return 0;
      }
      int ai = aOff + (int) diff;
      int bi = bOff + (int) diff;
      int ba = (int) (a.words[ai >>> 3] >>> ((ai & 7) << 3)) & 0xff;
      int bb = (int) (b.words[bi >>> 3] >>> ((bi & 7) << 3)) & 0xff;
      return ba - bb;
    }
    for (int i = 0; i < n; i++) {
      int d = (a.load8Locked(aOff + i) & 0xff) - (b.load8Locked(bOff + i) & 0xff);
      if (d != 0) {
        return d;
      }
    }
    return 0;
  }

  /** Requires this array's Pin monitor. */
  private void checkCompareRange(int off, int n) {
    bounds(off, n == 0 ? 0 : 1);
    if (off > logical.value - n) {
      throw new IndexOutOfBoundsException("compare range");
    }
  }

  public ByteArray freeze() {
    return new ByteArray(words, heapEnvelope, heapView, capacity, logical, true, pin);
  }

  public ByteArray thaw() {
    // GHC unsafeThaw: same storage, mutable view.
    return new ByteArray(words, heapEnvelope, heapView, capacity, logical, false, pin);
  }

  public ByteArray freezeCopy() {
    synchronized (pin) {
      refuseIfLiftedCells("cloneByteArray#");
      int len = logical.value;
      ByteArray out = new ByteArray(len);
      if (len > 0) {
        if (usePinViewLocked()) {
          MemorySegment.copy(pin.atomicView, 0, out.heapView(), 0, len);
        } else {
          MemorySegment.copy(heapView(), 0, out.heapView(), 0, len);
        }
      }
      return new ByteArray(
          out.words, out.heapEnvelope, out.heapView, out.capacity,
          new Length(len), true, new Pin(false, 8L));
    }
  }

  /**
   * Pin: expose a <em>native</em> (direct) {@link ByteBuffer} for FFI address
   * profiles (INV-FFI-001). While a live native view is installed, Haskell R/W
   * route to that buffer (MM-5: one copy); {@link #migrateFromPin()} copies
   * back to the heap words. A second {@code pin()} returns a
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
    // W4-3: the heap-to-native transition below mutates shared representation;
    // bump first so concurrent optimistic fast paths redo under the monitor.
    // (The frozen-ephemeral branch that follows mutates nothing shared.)
    if (!pin.pinned) {
      beginTransitionLocked();
    }
    if (frozen && !pin.pinned) {
      // Ephemeral contents# snapshot; shared Pin state unchanged. Detached
      // storage is never an atomic target, so no base-8 alignment is owed.
      ByteBuffer ephemeral = ByteBuffer.allocateDirect(Math.max(logical.value, 0)).order(NATIVE_ORDER);
      if (logical.value > 0) {
        MemorySegment.copy(
            heapView(), 0, MemorySegment.ofBuffer(ephemeral), 0, logical.value);
      }
      // Segment copy leaves the buffer position at 0; advance it so flip()
      // sets the readable limit exactly as the old relative put() did.
      ephemeral.position(logical.value);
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
    beginTransitionLocked();
    int need = logical.value;
    ByteBuffer envelope = allocateAlignedNative(roundUp4(need), pin.alignment);
    ByteBuffer view = sliceExact(envelope, need);
    if (need > 0) {
      MemorySegment.copy(
          heapView(), 0, MemorySegment.ofBuffer(view.duplicate().clear()), 0, need);
    }
    pin.installNativeView(view, envelope);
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
      if (!frozen && !Boolean.getBoolean("ghcjvm.allowUserFfi")) {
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
    // D-125: capture the sticky downcall mark BEFORE materialization: the
    // install below clears it (fresh storage was never visible to C), and
    // the flag belongs to the pre-existing allocation, not the new view.
    boolean armed = pin.nativeTouched;
    materializeNativeViewLocked();
    if (pin.nativeOwner == null) {
      // Exact logical/allocation-capacity view span; the padded envelope stays
      // private to narrow cover CX (atomicEnvelope) and never leaks via Addr.
      // The proven envelope plus the identical allocation gate pass through,
      // so borrowed Addr atomics cohere with pinned guest atomics; no
      // Pin/ByteArray backreference crosses (storage-only leaf edges).
      pin.nativeOwner = NativeSegment.borrowPinnedBuffer(
          pin.nativeView, new AtomicStorage(pin.atomicEnvelope, pin.atomicGate));
    }
    if (armed) {
      pin.nativeOwner.markNativeTouched();
    }
    return pin.nativeOwner.addr(0);
  }

  public void migrateFromPin() {
    synchronized (pin) {
      mutate(); // MM-4: refuse frozen
      if (!pin.pinned || pin.nativeView == null) {
        throw new IllegalStateException("not pinned");
      }
      beginTransitionLocked(); // W4-3: heap bytes change below.
      copyNativeViewToHeapLocked();
    }
  }

  /**
   * Drop the native view after copying Haskell writes back to the heap words
   * (TB-2 / MM-5: no lost writes while pinned).
   */
  public void unpin() {
    synchronized (pin) {
      mutate(); // MM-4: refuse frozen
      beginTransitionLocked(); // W4-3: heap bytes and the live view change below.
      if (pin.pinned && pin.nativeView != null) {
        copyNativeViewToHeapLocked();
      }
      pin.pinned = false;
      // Do not close the borrowed owner: existing Addr values retain the exact
      // old view allocation, while this wrapper returns to heap words.
      pin.installNativeView(null, null);
    }
  }

  /** Requires the shared Pin monitor. */
  private void copyNativeViewToHeapLocked() {
    int n = Math.min(logical.value, pin.nativeView.capacity());
    if (n > 0) {
      MemorySegment.copy(
          MemorySegment.ofBuffer(pin.nativeView.duplicate().clear()), 0,
          heapView(), 0, n);
    }
  }

  /**
   * Ensure the pinned native view can address {@code [0, need)} for absolute
   * R/W and {@link #pin()} limit. Reallocates and copies when the public
   * view capacity is too small (shrink → pin → in-place grow), binding a
   * new padded envelope plus exact logical view and detaching the old
   * owner; hidden envelope padding never extends the public view.
   * Requires the Pin monitor.
   */
  private void ensureNativeViewCapacity(int need) {
    // W4-3: pinned-only path (fast paths never run pinned), bumped for uniformity.
    beginTransitionLocked();
    ByteBuffer cur = pin.nativeView;
    if (need <= cur.capacity()) {
      cur.clear().limit(need);
      return;
    }
    ByteBuffer grownEnv = allocateAlignedNative(roundUp4(need), pin.alignment);
    ByteBuffer grown = sliceExact(grownEnv, need);
    int n = Math.min(logical.value, cur.capacity());
    for (int i = 0; i < n; i++) {
      grown.put(i, cur.get(i));
    }
    grown.clear().limit(need);
    pin.installNativeView(grown, grownEnv);
  }

  /** Checked {@code roundUp4}: padded envelope capacity covering one cover. */
  private static int roundUp4(int need) {
    if (need < 0) {
      throw new IllegalArgumentException("native backing " + need);
    }
    long padded = ((long) need + 3) & ~3L;
    if (padded > Integer.MAX_VALUE) {
      throw new OutOfMemoryError("pinned ByteArray backing " + need);
    }
    return (int) padded;
  }

  /**
   * Exact-capacity logical slice sharing {@code envelope[0, need)}. Requires
   * {@code 0 <= need <= envelope.capacity()}. The slice keeps the envelope's
   * requested-alignment base and native order; writes alias the prefix.
   */
  private static ByteBuffer sliceExact(ByteBuffer envelope, int need) {
    if (need < 0 || need > envelope.capacity()) {
      throw new IllegalArgumentException("slice " + need + " of " + envelope.capacity());
    }
    ByteBuffer dup = envelope.duplicate();
    dup.position(0);
    dup.limit(need);
    ByteBuffer view = dup.slice().order(NATIVE_ORDER);
    if (view.capacity() != need) {
      throw new AssertionError("pinned view capacity " + view.capacity() + " != " + need);
    }
    return view;
  }

  /**
   * Allocate a writable direct buffer with {@code need} bytes available from
   * an address divisible by {@code alignment}. Over-allocate by at most
   * {@code alignment - 1} bytes, skip the misalignment pad, and slice. Checked
   * arithmetic and an address check prevent returning a misaligned
   * envelope. Callers make the exact logical view from its prefix.
   */
  private static ByteBuffer allocateAlignedNative(int need, long alignment) {
    if (need < 0) {
      throw new IllegalArgumentException("native backing " + need);
    }
    if (alignment < 8L || (alignment & (alignment - 1L)) != 0L) {
      throw new IllegalArgumentException("native alignment " + alignment);
    }
    long mask = alignment - 1L;
    long rawLen = (long) need + mask;
    if (rawLen > Integer.MAX_VALUE) {
      throw new OutOfMemoryError("pinned ByteArray backing " + need);
    }
    ByteBuffer raw = ByteBuffer.allocateDirect((int) rawLen).order(NATIVE_ORDER);
    long base = MemorySegment.ofBuffer(raw).address();
    int pad = (int) ((alignment - (base & mask)) & mask);
    long end = (long) pad + (long) need;
    if (end > rawLen || end > Integer.MAX_VALUE) {
      throw new OutOfMemoryError("pinned ByteArray aligned backing " + need);
    }
    raw.position(pad);
    raw.limit((int) end);
    ByteBuffer slice = raw.slice().order(NATIVE_ORDER);
    if (slice.capacity() != need) {
      throw new AssertionError("pinned slice capacity " + slice.capacity() + " != " + need);
    }
    if ((MemorySegment.ofBuffer(slice).address() & mask) != 0L) {
      throw new AssertionError("pinned slice misaligned for " + alignment);
    }
    return slice;
  }

  /**
   * Canonical atomic segment for one op (ADR 0022 D2): pinned arrays
   * materialize under Pin before use (no live-pinned heap redirection);
   * unpinned arrays use the heap view. Requires the Pin monitor.
   */
  private MemorySegment selectAtomicLocked() {
    if (pin.pinned) {
      materializeNativeViewLocked();
      return pin.atomicView;
    }
    return heapView();
  }

  /**
   * Padded envelope for one narrow cover CX (W5): pinned arrays materialize
   * under Pin before use; unpinned arrays use the heap envelope. The envelope
   * always spans the final partial cover ({@code roundUp4} pinned, {@code
   * roundUp8} heap). Requires the Pin monitor.
   */
  private MemorySegment selectEnvelopeLocked() {
    if (pin.pinned) {
      materializeNativeViewLocked();
      return pin.atomicEnvelope;
    }
    return heapEnvelope();
  }

  /**
   * Storage gate for one atomic op (Goal 0024 narrow-Addr gate). Requires the
   * Pin monitor, after {@link #selectAtomicLocked} / {@link
   * #selectEnvelopeLocked} materialized the view. Pinned storage returns the
   * envelope's dedicated gate, shared with borrowed {@code Addr} atomics
   * through {@link AtomicStorage}; heap storage is Pin-private (never
   * borrowed), so the Pin monitor is its own gate — re-entering it nests
   * trivially and no cross-entrypoint exclusion is owed.
   */
  private Object selectGateLocked() {
    if (!pin.pinned) {
      return pin;
    }
    Object gate = pin.atomicGate;
    if (gate == null) {
      throw new AssertionError("pinned atomic view without a storage gate");
    }
    return gate;
  }

  /** Requires the shared Pin monitor. */
  private boolean usePinViewLocked() {
    return pin.pinned && pin.nativeView != null;
  }

  /**
   * The live exact-capacity segment for bulk transfers. Requires the shared
   * Pin monitor: the pinned FFM view when a live native view exists, else
   * the heap view.
   */
  private MemorySegment liveSegmentLocked() {
    return usePinViewLocked() ? pin.atomicView : heapView();
  }

  /** Requires the shared Pin monitor. */
  private byte load8Locked(int i) {
    if (usePinViewLocked()) {
      return pin.nativeView.get(i);
    }
    return (byte) (words[i >>> 3] >>> ((i & 7) << 3));
  }

  /** Requires the shared Pin monitor. */
  private void store8Locked(int i, byte v) {
    if (usePinViewLocked()) {
      pin.nativeView.put(i, v);
      return;
    }
    int wi = i >>> 3;
    int shift = (i & 7) << 3;
    words[wi] = (words[wi] & ~(0xFFL << shift)) | ((v & 0xFFL) << shift);
  }

  /**
   * Bulk copy between live storages. Requires the caller to hold the source
   * Pin monitor and either the destination Pin monitor or exclusive (freshly
   * allocated, unpublished) ownership of the destination.
   */
  private static void copyBytesLocked(
      ByteArray src, int srcOff, ByteArray dst, int dstOff, int n) {
    if (n == 0) {
      return;
    }
    // Every representation pair moves in one bulk transfer with memmove
    // semantics (same-buffer overlap copies correctly); the caller holds
    // the source Pin and owns the destination (or its Pin).
    MemorySegment.copy(
        src.liveSegmentLocked(), srcOff, dst.liveSegmentLocked(), dstOff, n);
  }

  private void mutate() {
    if (frozen) {
      throw new IllegalStateException("frozen");
    }
  }

  /**
   * F-STAB: the pinned owner's lifted table, or null when unpinned or no
   * table installed. Requires the Pin monitor. Unpinned storage carries no
   * cells (cells live only on pinned segments), so heap-only arrays pass
   * every lifted guard trivially.
   */
  private NativeSegment.StablePtrCellTable liftedLocked() {
    NativeSegment owner = pin.nativeOwner;
    return owner == null ? null : owner.liftedCells();
  }

  /**
   * F-STAB: refuse restructuring storage that carries lifted cells
   * (fail-closed; never silently release semantic roots or drop
   * GHC-visible words). Requires the Pin monitor.
   */
  private void refuseIfLiftedCells(String op) {
    NativeSegment.StablePtrCellTable t = liftedLocked();
    if (t != null && !t.cells().isEmpty()) {
      throw new IllegalStateException(
          "REFUSED: " + op + " over a ByteArray with registered lifted cells");
    }
  }

  /**
   * F-STAB: refuse a byte write whose range intersects a registered lifted
   * cell (the cell's bytes are non-authoritative, so an overlapping write
   * would leave a ghost carrier where GHC observes the new bytes).
   * Requires the Pin monitor. Empty ranges touch nothing and pass; a null
   * or empty table is one volatile read on the fast path.
   */
  private void refuseIfLiftedIntersect(String op, int offset, int len) {
    if (len <= 0) {
      return;
    }
    NativeSegment.StablePtrCellTable t = liftedLocked();
    if (t == null || t.cells().isEmpty()) {
      return;
    }
    long end = (long) offset + (long) len;
    for (long at : t.cells().keySet()) {
      if (at < end && (long) offset < at + 8) {
        throw new IllegalStateException(
            "REFUSED: " + op + " range intersects a registered lifted cell at " + at);
      }
    }
  }

  /** Requires the shared Pin monitor (reads shared logical length). */
  private void bounds(int i, int width) {
    // MM-12: refuse overflow before i+width wraps; i > logical - width.
    long end = (long) i + (long) width;
    if (i < 0 || width < 0 || end > logical.value) {
      throw new IndexOutOfBoundsException(i + "+" + width + " of " + logical.value);
    }
  }

  /**
   * Refuse unaligned atomic lanes loudly (no valid lane can reach FFM with a
   * misalignment fault; ADR 0022 A3.3). Pure function of its arguments.
   */
  private static void align(int i, int width) {
    if ((i & (width - 1)) != 0) {
      throw new IndexOutOfBoundsException("unaligned atomic lane " + i + " width " + width);
    }
  }
}
