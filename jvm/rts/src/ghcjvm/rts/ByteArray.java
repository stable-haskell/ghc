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
 * frozen guard, logical bounds, representation selection, and every guest
 * R/W, bulk, lifecycle, atomic, and contents step on this array (explicit
 * monitor-HB strengthening; INV-RTS-004). No guest access runs outside
 * {@code synchronized (pin)}: {@code pin()}, {@code shrink()}, zero-tail
 * preservation, and overlapping self-copy are atomic under the monitor and
 * therefore race-free by construction. The W4-3 performance win lives
 * <em>inside</em> the monitor: scalar lanes use direct {@link MemorySegment}
 * exact-width layouts on the live segment, {@code setRange} uses a slice
 * {@code fill}, {@code copy} uses one bulk {@link MemorySegment#copy}, and
 * {@code compare} uses the {@link MemorySegment#mismatch} intrinsic.
 * Distinct-array copy/compare take both Pin monitors nested in a fixed
 * identity-hash order (tie-breaker for equal hashes), so concurrent
 * opposite-direction copies/compares cannot deadlock. Private helpers
 * suffixed or documented "Locked" require the caller to hold this array's
 * Pin monitor (both monitors for two-array helpers).
 *
 * <p>ADR 0022 D2a (SP_NO_PIN_OR_SHRINK speculative unpinned fast path): while
 * {@link RtsSwitchPoints#isNoPinOrShrink()} holds, no initially-unpinned
 * mutable array has ever been pinned and no array has ever been shrunk, so an
 * unpinned heap array's representation is stable: scalar R/W, {@link
 * #length()}, {@link #setRange} and unpinned {@link #copy}/{@link #compare}
 * run lock-free on the cached heap segment with single-width exact lanes
 * (never {@code words[]} read-modify-write, so disjoint lanes stay clean).
 * Every fast op enters the striped {@code EPOCH} first and re-checks the
 * guard; {@link #pin()}, {@link #shrink(int)}, {@link #resize(int)} and the
 * first heap narrow-cover step ({@link #caxInt8}/{@link #caxInt16}) call
 * {@link RtsSwitchPoints#invalidateNoPinOrShrink()} and then drain the epoch
 * ({@link #awaitFastQuiescence}) <em>before</em> taking {@code synchronized
 * (pin)}, so no fast store can land after the pin-copy/shrink-zero it raced
 * (a bare {@code SwitchPoint.invalidateAll} does not retire in-flight
 * straight-line stores; the epoch wait does). Late entrants see the dead
 * guard and take D2. Fast paths never throw: any doubt falls through to the
 * exact D2 locked body (frozen/bounds/lifted precedence unchanged).
 * Already-pinned allocations never fast-path ({@code !pin.pinned} check);
 * the ten D4 word/32/64 atomics stay on their exact volatile/locked seam.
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
  /**
   * Exact-capacity heap view of {@link #words}; padding inaccessible.
   * Volatile (W7-3): {@link #freeze()}/{@link #thaw()} read it outside the
   * shared Pin monitor, so publication must stay volatile even though the
   * scalar fast paths below bypass it entirely while holding the monitor.
   */
  private volatile MemorySegment heapView;
  /**
   * W7-3 heap-words fast-path gate (folded per platform): the direct {@code
   * words[]} bit lanes below interpret heap bytes little-endian, exactly as
   * the {@link #NATIVE_ORDER} VarHandles and {@link #load8Locked} do. True
   * exactly when the host order matches the machine model, so a non-LE host
   * transparently keeps the segment path with identical semantics.
   */
  private static final boolean HEAP_WORDS_LE =
      ByteOrder.nativeOrder() == ByteOrder.LITTLE_ENDIAN;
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

  /**
   * D2a epoch: striped count of threads inside a lock-free unpinned op.
   * Lifecycle ops ({@link #pin}, {@link #shrink}, {@link #resize}, heap
   * {@link #caxInt8}/{@link #caxInt16}) invalidate the guard and then wait
   * for quiescence ({@link #awaitFastQuiescence}) BEFORE taking {@code
   * synchronized (pin)}, so a fast store can never land after the
   * pin-copy/shrink-zero it raced: every guard-true op entered its slot
   * before the guard died and drains before the mutation begins. Slots are
   * counters (collisions only wait longer); enter/exit are volatile RMWs,
   * so a scan that observes zero happens-after every drained store.
   */
  private static final int EPOCH_SLOTS = 64;
  private static final java.util.concurrent.atomic.AtomicIntegerArray EPOCH =
      new java.util.concurrent.atomic.AtomicIntegerArray(EPOCH_SLOTS);

  /** D2a: spread threads over epoch slots (odd multiplier is a bijection). */
  private static int epochSlot() {
    int h = System.identityHashCode(Thread.currentThread());
    return (h * 0x9E3779B1) >>> 26;
  }

  /**
   * D2a quiescence: spin until no thread is inside a fast unpinned op.
   * Called by lifecycle ops after invalidation and before {@code
   * synchronized (pin)}. Fast ops are bounded straight-line/bulk segment
   * transfers that never block, so the wait ends when preempted entrants
   * resume and exit (liveness equivalent to waiting for a descheduled lock
   * holder). Lifecycle ops are rare; the 64 volatile reads are negligible
   * next to the safepoint and memcpy they guard.
   */
  private static void awaitFastQuiescence() {
    outer:
    for (;;) {
      for (int i = 0; i < EPOCH_SLOTS; i++) {
        if (EPOCH.get(i) != 0) {
          Thread.onSpinWait();
          continue outer;
        }
      }
      return;
    }
  }

  /**
   * D2a fast-path view: the cached exact-capacity heap segment when this
   * array may be served without the Pin monitor, else {@code null}. Call
   * only inside the epoch (after the post-enter guard re-check). Never
   * throws; every doubt (pinned allocation, possible lifted-cell owner)
   * returns {@code null} so the caller falls through to the D2 body.
   */
  private MemorySegment heapViewFast() {
    if (pin.pinned) {
      return null;
    }
    // Lifted cells live only on pinned owners; a non-null owner means the
    // precise intersect scan (slow path) is owed.
    if (pin.nativeOwner != null) {
      return null;
    }
    MemorySegment view = heapView;
    if (view == null) {
      // Benign lock-free install of the same exact-capacity span the D2
      // body installs under the monitor (equal spans are interchangeable, so
      // a lost install race is harmless). Scalar-only loops must also go
      // fast: the W8-4 words[] slow lane never initializes this cache.
      MemorySegment env = heapEnvelope;
      if (env == null) {
        env = MemorySegment.ofArray(words);
        heapEnvelope = env;
      }
      view = env.asSlice(0, capacity);
      heapView = view;
    }
    return view;
  }

  /** Checked {@code ceil(byteCapacity/8)} element count (ADR 0022 D1). */
  private static int ceilWords(int byteCapacity) {
    return (int) (((long) byteCapacity + 7) / 8);
  }

  public int length() {
    // D2a: the logical length is immutable for in-epoch readers (only
    // shrink/resize mutate it, and both invalidate and drain the epoch
    // first); the post-enter re-check rejects late entrants.
    if (RtsSwitchPoints.isNoPinOrShrink()) {
      int slot = epochSlot();
      EPOCH.getAndIncrement(slot);
      try {
        if (RtsSwitchPoints.isNoPinOrShrink() && !pin.pinned) {
          return logical.value;
        }
      } finally {
        EPOCH.getAndDecrement(slot);
      }
    }
    synchronized (pin) {
      return logical.value;
    }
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
    if (addr == null || addr.profile() != Addr.Profile.NATIVE) {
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
    synchronized (pin) {
      return pin.pinned;
    }
  }

  /** Weakly-pinned matches pinned on this host (no moving GC of Java arrays). */
  public boolean isWeaklyPinned() {
    synchronized (pin) {
      return pin.pinned;
    }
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

  /**
   * W7-3: unpinned-heap scalar lanes read {@link #words} directly (single
   * word bit-shift; exact element for aligned 8-byte lanes), bypassing the
   * volatile {@link #heapView} read, the {@code MemorySegment} dispatch and
   * the {@code VarHandle} polymorphism. Guards ({@code mutate}, {@code
   * bounds}, lifted-cell refusal), the Pin monitor, pinned representation
   * selection and the straddling/unaligned fallbacks are unchanged: a frozen
   * alias shares its Pin with mutable aliases whose {@code pin()} flips
   * representation, so every access stays inside {@code synchronized (pin)}
   * and re-checks {@link #usePinViewLocked()}.
   */
  public byte readInt8(int i) {
    // W13-4 Tier-0: on the registered single-carrier thread with both
    // speculations live, no other thread can pin()/shrink()/resize() this
    // array mid-op (same-thread sequentiality plus the guest RTS
    // carrier-only lifecycle contract), so the two epoch barriers are dead
    // weight: serve the fast view directly. Everywhere else (registration
    // null, multi-carrier, post-invalidation) the epoch path below applies
    // unchanged; misses fall through to the guarded slow path identically.
    if (RtsSwitchPoints.isSingleCarrierFast()) {
      MemorySegment fast = heapViewFast();
      if (fast != null) {
        int len = logical.value;
        if (i >= 0 && (long) i + 1 <= len) {
          return fast.get(ValueLayout.JAVA_BYTE, (long) i);
        }
      }
    } else if (RtsSwitchPoints.isNoPinOrShrink()) {
      // D2a: single-byte segment load inside the epoch (lifecycle quiescence
      // drains in-epoch ops before any pin-copy/shrink-zero, so the access
      // cannot land late; the post-enter re-check rejects late entrants).
      int slot = epochSlot();
      EPOCH.getAndIncrement(slot);
      try {
        if (RtsSwitchPoints.isNoPinOrShrink()) {
          MemorySegment fast = heapViewFast();
          if (fast != null) {
            int len = logical.value;
            if (i >= 0 && (long) i + 1 <= len) {
              return fast.get(ValueLayout.JAVA_BYTE, (long) i);
            }
          }
        }
      } finally {
        EPOCH.getAndDecrement(slot);
      }
    }
    synchronized (pin) {
      bounds(i, 1);
      if (HEAP_WORDS_LE && !usePinViewLocked()) {
        // Byte i never straddles words; matches load8Locked/LE layout.
        return (byte) (words[i >>> 3] >>> ((i & 7) << 3));
      }
      return liveSegmentLocked().get(ValueLayout.JAVA_BYTE, (long) i);
    }
  }

  public void writeInt8(int i, byte v) {
    // W13-4 Tier-0: same single-carrier reasoning as readInt8 above; the
    // frozen check is preserved (a frozen alias never takes the Tier-0 store
    // lane, exactly like the epoch lane below).
    if (RtsSwitchPoints.isSingleCarrierFast()) {
      MemorySegment fast = heapViewFast();
      if (fast != null && !frozen) {
        int len = logical.value;
        if (i >= 0 && (long) i + 1 <= len) {
          fast.set(ValueLayout.JAVA_BYTE, (long) i, v);
          return;
        }
      }
    } else if (RtsSwitchPoints.isNoPinOrShrink()) {
      // D2a: single-byte segment store inside the epoch (quiescence-drained
      // before any pin-copy/shrink-zero, so the store cannot land late).
      int slot = epochSlot();
      EPOCH.getAndIncrement(slot);
      try {
        if (RtsSwitchPoints.isNoPinOrShrink()) {
          MemorySegment fast = heapViewFast();
          if (fast != null && !frozen) {
            int len = logical.value;
            if (i >= 0 && (long) i + 1 <= len) {
              fast.set(ValueLayout.JAVA_BYTE, (long) i, v);
              return;
            }
          }
        }
      } finally {
        EPOCH.getAndDecrement(slot);
      }
    }
    synchronized (pin) {
      mutate();
      bounds(i, 1);
      if (HEAP_WORDS_LE && !usePinViewLocked()) {
        // W8-4: lifted cells live only on pin.nativeOwner, so a null owner
        // proves the intersect scan vacuous and the store goes straight to
        // the heap words. A non-null owner still runs the scan below.
        if (pin.nativeOwner != null) {
          refuseIfLiftedIntersect("writeInt8", i, 1);
        }
        store8Heap(words, i, v);
        return;
      }
      refuseIfLiftedIntersect("writeInt8", i, 1);
      liveSegmentLocked().set(ValueLayout.JAVA_BYTE, (long) i, v);
    }
  }

  public short readInt16(int i) {
    // D2a: single 16-bit lane load (any alignment) inside the epoch.
    if (RtsSwitchPoints.isNoPinOrShrink()) {
      int slot = epochSlot();
      EPOCH.getAndIncrement(slot);
      try {
        if (RtsSwitchPoints.isNoPinOrShrink()) {
          MemorySegment fast = heapViewFast();
          if (fast != null) {
            int len = logical.value;
            if (i >= 0 && (long) i + 2 <= len) {
              return (short) VH_I16_PLAIN.get(fast, (long) i);
            }
          }
        }
      } finally {
        EPOCH.getAndDecrement(slot);
      }
    }
    synchronized (pin) {
      bounds(i, 2);
      if (HEAP_WORDS_LE && !usePinViewLocked()) {
        // W8-4: every alignment (including straddling) via heap words.
        return load16Heap(words, i);
      }
      return (short) VH_I16_PLAIN.get(liveSegmentLocked(), (long) i);
    }
  }

  public void writeInt16(int i, short v) {
    // D2a: single 16-bit lane store (any alignment) inside the epoch.
    if (RtsSwitchPoints.isNoPinOrShrink()) {
      int slot = epochSlot();
      EPOCH.getAndIncrement(slot);
      try {
        if (RtsSwitchPoints.isNoPinOrShrink()) {
          MemorySegment fast = heapViewFast();
          if (fast != null && !frozen) {
            int len = logical.value;
            if (i >= 0 && (long) i + 2 <= len) {
              VH_I16_PLAIN.set(fast, (long) i, v);
              return;
            }
          }
        }
      } finally {
        EPOCH.getAndDecrement(slot);
      }
    }
    synchronized (pin) {
      mutate();
      bounds(i, 2);
      if (HEAP_WORDS_LE && !usePinViewLocked()) {
        // W8-4: lifted cells live only on pin.nativeOwner, so a null owner
        // proves the intersect scan vacuous. Heap words serve every alignment.
        if (pin.nativeOwner != null) {
          refuseIfLiftedIntersect("writeInt16", i, 2);
        }
        store16Heap(words, i, v);
        return;
      }
      refuseIfLiftedIntersect("writeInt16", i, 2);
      VH_I16_PLAIN.set(liveSegmentLocked(), (long) i, v);
    }
  }

  public int readInt32(int i) {
    // D2a: single 32-bit lane load (any alignment) inside the epoch.
    if (RtsSwitchPoints.isNoPinOrShrink()) {
      int slot = epochSlot();
      EPOCH.getAndIncrement(slot);
      try {
        if (RtsSwitchPoints.isNoPinOrShrink()) {
          MemorySegment fast = heapViewFast();
          if (fast != null) {
            int len = logical.value;
            if (i >= 0 && (long) i + 4 <= len) {
              return (int) VH_I32_PLAIN.get(fast, (long) i);
            }
          }
        }
      } finally {
        EPOCH.getAndDecrement(slot);
      }
    }
    synchronized (pin) {
      bounds(i, 4);
      if (HEAP_WORDS_LE && !usePinViewLocked()) {
        // W8-4: every alignment (including straddling) via heap words.
        return load32Heap(words, i);
      }
      return (int) VH_I32_PLAIN.get(liveSegmentLocked(), (long) i);
    }
  }

  public void writeInt32(int i, int v) {
    // D2a: single 32-bit lane store (any alignment) inside the epoch.
    if (RtsSwitchPoints.isNoPinOrShrink()) {
      int slot = epochSlot();
      EPOCH.getAndIncrement(slot);
      try {
        if (RtsSwitchPoints.isNoPinOrShrink()) {
          MemorySegment fast = heapViewFast();
          if (fast != null && !frozen) {
            int len = logical.value;
            if (i >= 0 && (long) i + 4 <= len) {
              VH_I32_PLAIN.set(fast, (long) i, v);
              return;
            }
          }
        }
      } finally {
        EPOCH.getAndDecrement(slot);
      }
    }
    synchronized (pin) {
      mutate();
      bounds(i, 4);
      if (HEAP_WORDS_LE && !usePinViewLocked()) {
        // W8-4: lifted cells live only on pin.nativeOwner, so a null owner
        // proves the intersect scan vacuous. Heap words serve every alignment.
        if (pin.nativeOwner != null) {
          refuseIfLiftedIntersect("writeInt32", i, 4);
        }
        store32Heap(words, i, v);
        return;
      }
      refuseIfLiftedIntersect("writeInt32", i, 4);
      VH_I32_PLAIN.set(liveSegmentLocked(), (long) i, v);
    }
  }

  public long readInt64(int i) {
    // D2a: single 64-bit lane load (any alignment) inside the epoch.
    if (RtsSwitchPoints.isNoPinOrShrink()) {
      int slot = epochSlot();
      EPOCH.getAndIncrement(slot);
      try {
        if (RtsSwitchPoints.isNoPinOrShrink()) {
          MemorySegment fast = heapViewFast();
          if (fast != null) {
            int len = logical.value;
            if (i >= 0 && (long) i + 8 <= len) {
              return (long) VH_I64_PLAIN.get(fast, (long) i);
            }
          }
        }
      } finally {
        EPOCH.getAndDecrement(slot);
      }
    }
    synchronized (pin) {
      bounds(i, 8);
      if (HEAP_WORDS_LE && !usePinViewLocked()) {
        // W8-4: every alignment (including straddling) via heap words.
        return load64Heap(words, i);
      }
      return (long) VH_I64_PLAIN.get(liveSegmentLocked(), (long) i);
    }
  }

  public void writeInt64(int i, long v) {
    // D2a: single 64-bit lane store (any alignment) inside the epoch.
    if (RtsSwitchPoints.isNoPinOrShrink()) {
      int slot = epochSlot();
      EPOCH.getAndIncrement(slot);
      try {
        if (RtsSwitchPoints.isNoPinOrShrink()) {
          MemorySegment fast = heapViewFast();
          if (fast != null && !frozen) {
            int len = logical.value;
            if (i >= 0 && (long) i + 8 <= len) {
              VH_I64_PLAIN.set(fast, (long) i, v);
              return;
            }
          }
        }
      } finally {
        EPOCH.getAndDecrement(slot);
      }
    }
    synchronized (pin) {
      mutate();
      bounds(i, 8);
      if (HEAP_WORDS_LE && !usePinViewLocked()) {
        // W8-4: lifted cells live only on pin.nativeOwner, so a null owner
        // proves the intersect scan vacuous. Heap words serve every alignment.
        if (pin.nativeOwner != null) {
          refuseIfLiftedIntersect("writeInt64", i, 8);
        }
        store64Heap(words, i, v);
        return;
      }
      refuseIfLiftedIntersect("writeInt64", i, 8);
      VH_I64_PLAIN.set(liveSegmentLocked(), (long) i, v);
    }
  }

  public float readFloat(int i) {
    // D2a: single float lane load inside the epoch (raw bits preserved).
    if (RtsSwitchPoints.isNoPinOrShrink()) {
      int slot = epochSlot();
      EPOCH.getAndIncrement(slot);
      try {
        if (RtsSwitchPoints.isNoPinOrShrink()) {
          MemorySegment fast = heapViewFast();
          if (fast != null) {
            int len = logical.value;
            if (i >= 0 && (long) i + 4 <= len) {
              return (float) VH_F32_PLAIN.get(fast, (long) i);
            }
          }
        }
      } finally {
        EPOCH.getAndDecrement(slot);
      }
    }
    synchronized (pin) {
      bounds(i, 4);
      if (HEAP_WORDS_LE && !usePinViewLocked()) {
        // Raw bits: preserves NaN payloads exactly like the LE VarHandle.
        return Float.intBitsToFloat(load32Heap(words, i));
      }
      return (float) VH_F32_PLAIN.get(liveSegmentLocked(), (long) i);
    }
  }

  public void writeFloat(int i, float v) {
    // D2a: single float lane store inside the epoch (raw bits preserved).
    if (RtsSwitchPoints.isNoPinOrShrink()) {
      int slot = epochSlot();
      EPOCH.getAndIncrement(slot);
      try {
        if (RtsSwitchPoints.isNoPinOrShrink()) {
          MemorySegment fast = heapViewFast();
          if (fast != null && !frozen) {
            int len = logical.value;
            if (i >= 0 && (long) i + 4 <= len) {
              VH_F32_PLAIN.set(fast, (long) i, v);
              return;
            }
          }
        }
      } finally {
        EPOCH.getAndDecrement(slot);
      }
    }
    synchronized (pin) {
      mutate();
      bounds(i, 4);
      if (HEAP_WORDS_LE && !usePinViewLocked()) {
        // W8-4: lifted cells live only on pin.nativeOwner, so a null owner
        // proves the intersect scan vacuous. Heap words serve every alignment.
        if (pin.nativeOwner != null) {
          refuseIfLiftedIntersect("writeFloat", i, 4);
        }
        store32Heap(words, i, Float.floatToRawIntBits(v));
        return;
      }
      refuseIfLiftedIntersect("writeFloat", i, 4);
      VH_F32_PLAIN.set(liveSegmentLocked(), (long) i, v);
    }
  }

  public double readDouble(int i) {
    // D2a: single double lane load inside the epoch (raw bits preserved).
    if (RtsSwitchPoints.isNoPinOrShrink()) {
      int slot = epochSlot();
      EPOCH.getAndIncrement(slot);
      try {
        if (RtsSwitchPoints.isNoPinOrShrink()) {
          MemorySegment fast = heapViewFast();
          if (fast != null) {
            int len = logical.value;
            if (i >= 0 && (long) i + 8 <= len) {
              return (double) VH_F64_PLAIN.get(fast, (long) i);
            }
          }
        }
      } finally {
        EPOCH.getAndDecrement(slot);
      }
    }
    synchronized (pin) {
      bounds(i, 8);
      if (HEAP_WORDS_LE && !usePinViewLocked()) {
        // Raw bits: preserves NaN payloads exactly like the LE VarHandle.
        return Double.longBitsToDouble(load64Heap(words, i));
      }
      return (double) VH_F64_PLAIN.get(liveSegmentLocked(), (long) i);
    }
  }

  public void writeDouble(int i, double v) {
    // D2a: single double lane store inside the epoch (raw bits preserved).
    if (RtsSwitchPoints.isNoPinOrShrink()) {
      int slot = epochSlot();
      EPOCH.getAndIncrement(slot);
      try {
        if (RtsSwitchPoints.isNoPinOrShrink()) {
          MemorySegment fast = heapViewFast();
          if (fast != null && !frozen) {
            int len = logical.value;
            if (i >= 0 && (long) i + 8 <= len) {
              VH_F64_PLAIN.set(fast, (long) i, v);
              return;
            }
          }
        }
      } finally {
        EPOCH.getAndDecrement(slot);
      }
    }
    synchronized (pin) {
      mutate();
      bounds(i, 8);
      if (HEAP_WORDS_LE && !usePinViewLocked()) {
        // W8-4: lifted cells live only on pin.nativeOwner, so a null owner
        // proves the intersect scan vacuous. Heap words serve every alignment.
        if (pin.nativeOwner != null) {
          refuseIfLiftedIntersect("writeDouble", i, 8);
        }
        store64Heap(words, i, Double.doubleToRawLongBits(v));
        return;
      }
      refuseIfLiftedIntersect("writeDouble", i, 8);
      VH_F64_PLAIN.set(liveSegmentLocked(), (long) i, v);
    }
  }

  /** Explicit-order accessors (tests / non-primop). */
  public int readInt32(int i, ByteOrder order) {
    // D2a: the machine-model order rides the plain fast lane.
    if (order == NATIVE_ORDER) {
      return readInt32(i);
    }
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
    // D2a: the machine-model order rides the plain fast lane.
    if (order == NATIVE_ORDER) {
      writeInt32(i, v);
      return;
    }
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
    // D2a: the machine-model order rides the plain fast lane.
    if (order == NATIVE_ORDER) {
      return readInt64(i);
    }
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
    // D2a: the machine-model order rides the plain fast lane.
    if (order == NATIVE_ORDER) {
      writeInt64(i, v);
      return;
    }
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
    // D2a (B4): the first heap narrow-cover CX ends speculation before the
    // Pin is taken and drains in-epoch plain stores, so a racing plain fast
    // write can never share the cover mid-CX. Transition-only: a racing
    // straggler past the transition merely fails the cover CX and retries
    // (atomic RMW, never a lost update), so steady-state CX loops skip the
    // scan.
    if (!frozen && !pin.pinned && RtsSwitchPoints.isNoPinOrShrink()) {
      RtsSwitchPoints.invalidateNoPinOrShrink();
      awaitFastQuiescence();
    }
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
    // D2a (B4): the first heap narrow-cover CX ends speculation before the
    // Pin is taken and drains in-epoch plain stores, so a racing plain fast
    // write can never share the cover mid-CX. Transition-only: a racing
    // straggler past the transition merely fails the cover CX and retries
    // (atomic RMW, never a lost update), so steady-state CX loops skip the
    // scan.
    if (!frozen && !pin.pinned && RtsSwitchPoints.isNoPinOrShrink()) {
      RtsSwitchPoints.invalidateNoPinOrShrink();
      awaitFastQuiescence();
    }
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
    // D2a (B3): end speculation and drain in-epoch fast stores before the
    // Pin is taken, so no fast store can land after the tail is zeroed
    // (SwitchPoint.invalidateAll alone does not retire in-flight
    // straight-line stores; the epoch wait does). Unconditional: concurrent
    // lifecycle ops on other arrays share the global guard and epoch.
    RtsSwitchPoints.invalidateNoPinOrShrink();
    awaitFastQuiescence();
    synchronized (pin) {
      shrinkLocked(newLogical);
    }
  }

  private void shrinkLocked(int newLogical) {
    mutate();
    refuseIfLiftedCells("shrinkByteArray#");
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
    // D2a: resizeLocked carries the same shrinkLocked-equivalent zeroing and
    // logical-length mutation on its in-place path (plus a native-view
    // capacity change while pinned), so it ends speculation and drains the
    // epoch exactly like shrink(int) before the Pin is taken.
    RtsSwitchPoints.invalidateNoPinOrShrink();
    awaitFastQuiescence();
    synchronized (pin) {
      return resizeLocked(newLogical);
    }
  }

  private ByteArray resizeLocked(int newLogical) {
    mutate();
    refuseIfLiftedCells("resizeMutableByteArray#");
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
    // D2a: vectorized slice fill on the cached heap segment inside the
    // epoch (lifecycle quiescence drains in-epoch fills before any
    // shrink-zero, so the fill cannot land late).
    if (RtsSwitchPoints.isNoPinOrShrink()) {
      int slot = epochSlot();
      EPOCH.getAndIncrement(slot);
      try {
        if (RtsSwitchPoints.isNoPinOrShrink()) {
          MemorySegment fast = heapViewFast();
          if (fast != null && !frozen) {
            int cur = logical.value;
            int w = len == 0 ? 0 : 1;
            if (offset >= 0 && (long) offset + w <= cur && len >= 0 && offset <= cur - len) {
              if (len > 0) {
                fast.asSlice(offset, len).fill(value);
              }
              return;
            }
          }
        }
      } finally {
        EPOCH.getAndDecrement(slot);
      }
    }
    synchronized (pin) {
      mutate();
      bounds(offset, len == 0 ? 0 : 1);
      if (len < 0 || offset > logical.value - len) {
        throw new IndexOutOfBoundsException("set " + offset + "+" + len);
      }
      refuseIfLiftedIntersect("setByteArray#", offset, len);
      // W4-3: one vectorized slice fill on the live segment (heap or pinned).
      if (len > 0) {
        liveSegmentLocked().asSlice(offset, len).fill(value);
      }
    }
  }

  /** Tie-breaker for the rare equal identity-hash ordered Pin pair. */
  private static final Object PIN_ORDER_TIE = new Object();

  /**
   * Copy under the Pin discipline (ADR 0022 D2): every bounds, mutability,
   * lifted-cell, and store step runs under {@code synchronized (pin)}. The
   * shared-Pin case holds the one monitor once and preserves memmove
   * (self-overlap is applied exactly once). Distinct arrays hold both Pin
   * monitors nested in a fixed identity-hash order (tie-breaker under {@link
   * #PIN_ORDER_TIE}), so concurrent opposite-direction copies cannot
   * deadlock. Every representation pair moves in one bulk {@link
   * MemorySegment#copy} between the live segments inside the monitors
   * (W4-3: vectorized inside the existing lock acquisition).
   */
  public static void copy(
      ByteArray src, int srcOff, ByteArray dst, int dstOff, int n) {
    if (n < 0) {
      throw new IndexOutOfBoundsException("copy n=" + n);
    }
    // D2a: one bulk transfer between cached heap segments (memmove for
    // same-buffer overlap) inside the epoch; doubt runs under D2.
    if (tryCopyFast(src, srcOff, dst, dstOff, n)) {
      return;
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
   * D2a lock-free copy probe: {@code true} iff the transfer completed on the
   * cached heap segments inside the epoch. Never throws; any doubt (guard
   * dead, either side pinned/lifted, frozen destination, range doubt)
   * returns {@code false} so the caller runs the op under the D2 monitor
   * discipline (which also owns frozen-vs-bounds precedence).
   */
  private static boolean tryCopyFast(
      ByteArray src, int srcOff, ByteArray dst, int dstOff, int n) {
    if (!RtsSwitchPoints.isNoPinOrShrink()) {
      return false;
    }
    int slot = epochSlot();
    EPOCH.getAndIncrement(slot);
    try {
      if (!RtsSwitchPoints.isNoPinOrShrink()) {
        return false;
      }
      MemorySegment sv = src.heapViewFast();
      MemorySegment dv = dst.heapViewFast();
      if (sv == null || dv == null) {
        return false;
      }
      if (dst.frozen) {
        return false;
      }
      if (!copyRangeFast(src.logical.value, srcOff, n)
          || !copyRangeFast(dst.logical.value, dstOff, n)) {
        return false;
      }
      if (n > 0) {
        MemorySegment.copy(sv, srcOff, dv, dstOff, n);
      }
      return true;
    } finally {
      EPOCH.getAndDecrement(slot);
    }
  }

  /**
   * Lock-free copy of {@link #checkCopyRange}: {@code true} iff the D2 body
   * would not throw for {@code (off, n)} against a {@link Length} snapshot.
   * Same integer arithmetic as the locked path, so the verdict agrees; the
   * caller treats {@code false} as "take D2", never as a throw.
   */
  private static boolean copyRangeFast(int len, int off, int n) {
    int w = n == 0 ? 0 : 1;
    if (off < 0 || (long) off + w > len) {
      return false;
    }
    return off <= len - n;
  }

  /**
   * Bulk copy with both (or the shared) Pin monitors held. Every
   * representation pair moves in one bulk {@link MemorySegment#copy} between
   * the live segments (W4-3: vectorized inside the existing lock
   * acquisition). One transfer has memmove semantics: same-buffer overlap
   * copies correctly with no staging allocation, and the copy is applied
   * exactly once. Requires the caller to hold the source and destination
   * Pins (one hold when shared).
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
   * Every bounds and compare step runs under {@code synchronized (pin)}. The
   * shared-Pin case holds the one monitor once; distinct arrays hold both Pin
   * monitors nested in a fixed identity-hash order (tie-breaker under {@link
   * #PIN_ORDER_TIE}). Inside the monitors, spans compare through the
   * vectorized {@link MemorySegment#mismatch} intrinsic (W4-3: C2 SIMD inside
   * the existing lock acquisition): {@code -1} means equal, otherwise the
   * first mismatching bytes compare unsigned.
   */
  public static int compare(
      ByteArray a, int aOff, ByteArray b, int bOff, int n) {
    if (n < 0) {
      throw new IndexOutOfBoundsException("compare n=" + n);
    }
    // D2a: vectorized mismatch between cached heap segments inside the
    // epoch; doubt runs under D2.
    Integer fast = tryCompareFast(a, aOff, b, bOff, n);
    if (fast != null) {
      return fast;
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
   * D2a lock-free compare probe: the memcmp verdict iff the whole compare
   * completed on the cached heap segments inside the epoch, else {@code
   * null} so the caller runs the op under D2. Never throws; frozen sources
   * compare identically on either path, and range doubts return {@code null}
   * (the D2 body owns the throw).
   */
  private static Integer tryCompareFast(
      ByteArray a, int aOff, ByteArray b, int bOff, int n) {
    if (!RtsSwitchPoints.isNoPinOrShrink()) {
      return null;
    }
    int slot = epochSlot();
    EPOCH.getAndIncrement(slot);
    try {
      if (!RtsSwitchPoints.isNoPinOrShrink()) {
        return null;
      }
      MemorySegment segA = a.heapViewFast();
      MemorySegment segB = b.heapViewFast();
      if (segA == null || segB == null) {
        return null;
      }
      if (!copyRangeFast(a.logical.value, aOff, n)
          || !copyRangeFast(b.logical.value, bOff, n)) {
        return null;
      }
      if (n == 0) {
        return 0;
      }
      if (a == b && aOff == bOff) {
        return 0;
      }
      long mm = MemorySegment.mismatch(
          segA, aOff, (long) aOff + n, segB, bOff, (long) bOff + n);
      int verdict;
      if (mm == -1L) {
        verdict = 0;
      } else {
        verdict = Byte.toUnsignedInt(segA.get(ValueLayout.JAVA_BYTE, (long) aOff + mm))
            - Byte.toUnsignedInt(segB.get(ValueLayout.JAVA_BYTE, (long) bOff + mm));
      }
      return verdict;
    } finally {
      EPOCH.getAndDecrement(slot);
    }
  }

  /**
   * memcmp with both (or the shared) Pin monitors held. Runs the vectorized
   * {@link MemorySegment#mismatch} intrinsic over the live segments (W4-3:
   * C2 SIMD inside the existing lock acquisition): {@code -1} means the spans
   * are equal, otherwise the first mismatching bytes compare unsigned.
   * Requires the caller to hold array {@code a}'s and array {@code b}'s Pins
   * (one hold when shared).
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
    MemorySegment segA = a.liveSegmentLocked();
    MemorySegment segB = b.liveSegmentLocked();
    long mm = MemorySegment.mismatch(
        segA, aOff, (long) aOff + n, segB, bOff, (long) bOff + n);
    if (mm == -1L) {
      return 0;
    }
    return Byte.toUnsignedInt(segA.get(ValueLayout.JAVA_BYTE, (long) aOff + mm))
        - Byte.toUnsignedInt(segB.get(ValueLayout.JAVA_BYTE, (long) bOff + mm));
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
    // D2a (B2): the first pin of an initially-unpinned mutable array ends
    // speculation before the Pin is taken and drains in-epoch fast stores,
    // so no acknowledged fast write is lost when the heap words are copied
    // into the native view. The wait is unconditional (concurrent lifecycle
    // ops on other arrays share the global guard and epoch).
    if (!frozen && !pin.pinned) {
      RtsSwitchPoints.invalidateNoPinOrShrink();
    }
    awaitFastQuiescence();
    synchronized (pin) {
      return pinLocked();
    }
  }

  private ByteBuffer pinLocked() {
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
    store8Heap(words, i, v);
  }

  /**
   * W8-4 heap-words little-endian lanes (any alignment): the single-word bit
   * lane when the field fits, two-word composition for straddling lanes.
   * Pure functions of their arguments; callers hold the Pin monitor with
   * validated bounds on the heap representation, so {@code words[wi+1]}
   * provably exists whenever a lane straddles (every lane byte is below the
   * logical length, hence below capacity). Float/Double lanes reuse the
   * int/long lanes through raw-bit conversion, preserving NaN payloads
   * exactly like the little-endian VarHandles.
   */
  private static void store8Heap(long[] words, int i, int v) {
    int wi = i >>> 3;
    int shift = (i & 7) << 3;
    words[wi] = (words[wi] & ~(0xFFL << shift)) | ((v & 0xFFL) << shift);
  }

  private static short load16Heap(long[] words, int i) {
    int wi = i >>> 3;
    int shift = (i & 7) << 3;
    if (shift + 16 <= 64) {
      return (short) (words[wi] >>> shift);
    }
    // Straddling (offset % 8 == 7): low byte at the top of words[wi], high
    // byte at the bottom of words[wi+1]; little-endian composition.
    return (short) ((words[wi] >>> 56) | (words[wi + 1] << 8));
  }

  private static void store16Heap(long[] words, int i, int v) {
    int wi = i >>> 3;
    int shift = (i & 7) << 3;
    if (shift + 16 <= 64) {
      words[wi] = (words[wi] & ~(0xFFFFL << shift)) | ((v & 0xFFFFL) << shift);
      return;
    }
    words[wi] = (words[wi] & ~(0xFFL << 56)) | ((v & 0xFFL) << 56);
    words[wi + 1] = (words[wi + 1] & ~0xFFL) | ((v >>> 8) & 0xFFL);
  }

  private static int load32Heap(long[] words, int i) {
    int wi = i >>> 3;
    int shift = (i & 7) << 3;
    if (shift + 32 <= 64) {
      return (int) (words[wi] >>> shift);
    }
    return (int) ((words[wi] >>> shift) | (words[wi + 1] << (64 - shift)));
  }

  private static void store32Heap(long[] words, int i, int v) {
    int wi = i >>> 3;
    int shift = (i & 7) << 3;
    if (shift + 32 <= 64) {
      words[wi] = (words[wi] & ~(0xFFFFFFFFL << shift)) | ((v & 0xFFFFFFFFL) << shift);
      return;
    }
    // Low (64-shift) bits into the top of words[wi], remaining (shift-32)
    // bits into the bottom of words[wi+1]; shift is 40, 48, or 56 here.
    words[wi] = (words[wi] & ((1L << shift) - 1)) | ((v & 0xFFFFFFFFL) << shift);
    int hi = shift - 32;
    long mask = (1L << hi) - 1;
    words[wi + 1] = (words[wi + 1] & ~mask) | ((((v & 0xFFFFFFFFL) >>> (64 - shift))) & mask);
  }

  private static long load64Heap(long[] words, int i) {
    int wi = i >>> 3;
    int shift = (i & 7) << 3;
    if (shift == 0) {
      return words[wi];
    }
    return (words[wi] >>> shift) | (words[wi + 1] << (64 - shift));
  }

  private static void store64Heap(long[] words, int i, long v) {
    int wi = i >>> 3;
    int shift = (i & 7) << 3;
    if (shift == 0) {
      words[wi] = v;
      return;
    }
    words[wi] = (words[wi] & ((1L << shift) - 1)) | (v << shift);
    words[wi + 1] = (words[wi + 1] & ~((1L << shift) - 1)) | (v >>> (64 - shift));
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
   * or empty table passes on a single volatile owner read.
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

  /** W12-0/W12-2 package-private Pin monitor accessor for FFM critical(true) heap views. */
  Object pinMonitor() {
    return pin;
  }

  /** W12-0/W12-2 global tie-breaker monitor matching {@link #copy}/{@link #compare} lock order. */
  static Object pinOrderTie() {
    return PIN_ORDER_TIE;
  }

  /**
   * W12-0/W12-2 zero-copy heap {@link MemorySegment} over {@link #words} for
   * bounded {@code Linker.Option.critical(true)} leaf calls, or {@code null}
   * when pinned, frozen (unless {@code allowFrozen}), or outside {@code [0, maxBytes]}.
   * Caller MUST hold {@code synchronized (pinMonitor())}.
   */
  MemorySegment criticalHeapViewLocked(int maxBytes, boolean allowFrozen) {
    if (pin.pinned || pin.nativeView != null) {
      return null;
    }
    if (!allowFrozen && frozen) {
      return null;
    }
    int len = logical.value;
    if (len < 0 || len > maxBytes) {
      return null;
    }
    MemorySegment view = heapView;
    return len == capacity ? view : view.asSlice(0, len);
  }
}
