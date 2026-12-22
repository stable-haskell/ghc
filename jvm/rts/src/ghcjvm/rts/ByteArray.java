// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.lang.foreign.MemorySegment;
import java.lang.foreign.ValueLayout;
import java.lang.invoke.MethodHandles;
import java.lang.invoke.VarHandle;
import java.nio.ByteBuffer;
import java.nio.ByteOrder;
import java.util.Arrays;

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
 * {@code synchronized (ensurePin())}: {@code pin()}, {@code shrink()}, zero-tail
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
 * Already-pinned allocations never fast-path ({@code Pin.pinned} check);
 * the ten D4 word/32/64 atomics and the narrow covers run the Note [Atomic
 * seqlock fast lane] lanes: pure reads validate optimistically against the
 * per-allocation odd/even sequence (locked re-read on doubt) while every
 * mutating store and RMW enrolls in the striped {@code EPOCH} (locked
 * body on doubt, never a replay), so no fast mutation can double-apply
 * or reorder across a lifecycle transition.
 *
 * <p>ADR 0022 D2b (W16-3): three sound extensions. (1) Zero-fence
 * single-capability direct path: exact-width lanes need no sub-word RMW, so
 * while {@code SP_SINGLE_CAPABILITY && SP_NO_PIN_OR_SHRINK} both hold, a
 * monitor-virgin unpinned array ({@code lengthOwner.pin == null}) runs
 * scalar, {@link #length}, bulk, {@link #compare} and {@link #elemIndex}
 * reads straight on the heap segment with zero striped {@code EPOCH} fences.
 * Stores (scalar, {@code setRange}, {@code copy}) always enroll in the
 * striped epoch first (W13-fix: an unenrolled store checked before a
 * concurrent {@code pin()}/{@code shrink()} could land after the
 * pin-copy/shrink-zero, and concurrent same-word {@code words[]} RMWs tear;
 * the enrolled exact-width lanes keep disjoint lanes clean). (2)
 * Pinned-at-birth isolation: arrays allocated
 * already pinned never entered the unpinned fast path, so still-pinned
 * {@link #shrink(int)} / {@link #resize(int)} mutate under the monitor with
 * no JVM-wide invalidation. (3) Loop/region-coalesced {@code EPOCH}
 * bracketing ({@link #enterFastEpoch}/{@link #exitFastEpoch}) amortizes the
 * two fences across a non-parking region under {@code -N > 1} while {@link
 * #awaitFastQuiescence} still drains every in-flight region first.
 * Allocation shape is 2 objects for unpinned birth ({@code ByteArray} +
 * {@code long[] words}): the logical length is an inline {@code volatile
 * int} on the owner and the {@code Pin} installs lazily via CAS.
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
  /**
   * W21-3 direct words[] atomic handle (8-byte aligned Int64/word ops on
   * unpinned heap arrays). Little-endian host only (gated by {@link
   * #HEAP_WORDS_LE}, mirroring the D2 scalar words[] lanes): on an LE host
   * a {@code long} array element IS the LE 64-bit lane, so volatile array
   * ops coincide exactly with the {@link #VH_I64_ATOMIC} segment lane.
   */
  private static final VarHandle VH_WORDS_ATOMIC =
      MethodHandles.arrayElementVarHandle(long[].class);
  private static final VarHandle VH_F32_PLAIN =
      ValueLayout.JAVA_FLOAT_UNALIGNED.withOrder(NATIVE_ORDER).varHandle();
  private static final VarHandle VH_F64_PLAIN =
      ValueLayout.JAVA_DOUBLE_UNALIGNED.withOrder(NATIVE_ORDER).varHandle();

  /**
   * Shared pin slot so freeze cannot fork pin ownership (MM-13). Lifecycle
   * transitions, contents-owner installation, guest accesses, and atomic ops
   * hold this slot's monitor (ADR 0022 D2 monitor-HB strengthening).
   */
  private static final class Pin {
    volatile boolean pinned;
    /**
     * D2b: true when this allocation was pinned from construction
     * ({@code newPinned} / {@code newAlignedPinned}). Such arrays never
     * entered the unpinned {@code heapSeg} fast path, so {@code shrink} /
     * {@code resize} while still pinned mutate under the monitor without
     * invalidating {@code SP_NO_PIN_OR_SHRINK} JVM-wide.
     */
    final boolean pinnedAtBirth;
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
      this(pinned, alignment, false);
    }

    Pin(boolean pinned, long alignment, boolean pinnedAtBirth) {
      this.pinned = pinned;
      this.alignment = alignment;
      this.pinnedAtBirth = pinnedAtBirth;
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
  /**
   * D2b: inline logical length (2-object allocation: no {@code Length} box).
   * Only meaningful on the {@link #lengthOwner}; aliases delegate every
   * length observation and mutation to the owner, so {@code freeze()} aliases
   * still observe subsequent {@code shrink()} mutations identically to MM-8.
   */
  private volatile int inlineLength;
  /**
   * Per-allocation lifecycle sequence for the lock-free word/narrow atomic
   * fast lanes. See Note [Atomic seqlock fast lane]. Only meaningful on the
   * {@link #lengthOwner}; aliases delegate to the owner exactly like {@link
   * #inlineLength}. Parity encodes fast eligibility: even means the heap
   * words are canonical (unpinned, or monitor-touched but viewless and
   * ownerless), odd means a transition is in flight or the canonical
   * storage is (or may become) native. Pinned-at-birth allocations start
   * odd; every lifecycle bracket restores the steady-state parity on exit.
   */
  private volatile long atomicSeq;
  /**
   * D2b: allocation that owns {@link #inlineLength} and the shared lazy
   * {@link #pin} slot ({@code this} on fresh allocations; the frozen/thawed
   * source on aliases, preserving MM-8/MM-13 alias sharing).
   */
  private final ByteArray lengthOwner;
  private final boolean frozen;
  /**
   * W21-5: true for ordinary unpinned allocations, false when allocated
   * pinned (freeze/thaw aliases copy the owner's value). Final, so compiled
   * scalar loops observe it with a plain (non-volatile) load. While {@link
   * RtsSwitchPoints#fastSingleCapNoPinOrShrink()} holds, an
   * unpinned-at-birth array's {@code lengthOwner.pin} is provably still
   * {@code null} (every {@code pin()} retires the folded MCS guard via
   * {@code MutableCallSite.syncAll} <em>before</em> installing the Pin) and
   * {@code lengthOwner.inlineLength == capacity} (only {@code shrink()} /
   * {@code resize()} mutate the length, and both retire the guard first), so
   * scalar ops skip all four volatile reads ({@code pin}, the two folded
   * guard flags, {@code inlineLength}) and bound against the final {@code
   * capacity} instead: per-byte volatile reads drop from {@code 4 -> 0}.
   */
  private final boolean unpinnedAtBirth;
  /**
   * D2b: lazily installed shared monitor slot ({@code null} on unpinned
   * birth until the first {@code pin()} / monitor use, CAS-installed on the
   * {@link #lengthOwner} so {@code freeze()} aliases always synchronize on
   * the exact same {@code Pin}, preserving MM-13 and the ADR 0022 D2
   * monitor-HB). Pinned allocations install eagerly at construction.
   */
  private volatile Pin pin;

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
    this.lengthOwner = this;
    this.inlineLength = capacity;
    this.frozen = false;
    // W21-5: ordinary unpinned allocations are unpinned at birth.
    this.unpinnedAtBirth = !pinned;
    // D2b: unpinned birth installs no Pin (2-object allocation); pinned
    // birth installs eagerly with pinnedAtBirth isolation.
    this.pin = pinned ? new Pin(true, alignment, true) : null;
    // See Note [Atomic seqlock fast lane]: pinned birth starts ineligible.
    this.atomicSeq = pinned ? 1L : 0L;
  }

  private ByteArray(
      long[] words, MemorySegment heapEnvelope, MemorySegment heapView, int capacity,
      ByteArray lengthOwner, boolean frozen) {
    this.words = words;
    this.heapEnvelope = heapEnvelope;
    this.heapView = heapView;
    this.capacity = capacity;
    this.lengthOwner = lengthOwner;
    this.frozen = frozen;
    // W21-5: aliases share the owner's birth state (the fast lane reads the
    // local final copy, which permanently equals lengthOwner.unpinnedAtBirth).
    this.unpinnedAtBirth = lengthOwner.unpinnedAtBirth;
    // Shared lazily on lengthOwner via ensurePin(); never installed here.
    this.pin = null;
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
   * synchronized (ensurePin())} so no {@code MemorySegment.ofArray(words)} wrapper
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
   * synchronized (ensurePin())}, so a fast store can never land after the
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
   * D2b: VarHandle for the lazy shared {@link #pin} slot. Installed once via
   * {@link #ensurePin} on the {@link #lengthOwner}; the {@code Pin} identity
   * is then stable for the allocation's lifetime (only its fields mutate
   * under the monitor), so cached reads stay valid.
   */
  private static final VarHandle VH_PIN;

  static {
    try {
      VH_PIN = MethodHandles.lookup().findVarHandle(ByteArray.class, "pin", Pin.class);
    } catch (ReflectiveOperationException e) {
      throw new ExceptionInInitializerError(e);
    }
  }

  /**
   * D2b: the shared monitor slot, installing it on the {@link #lengthOwner}
   * on first use. Freeze/thaw aliases delegate here, so every alias of one
   * allocation always synchronizes on the exact same {@code Pin} (MM-13, D2
   * monitor-HB). Idempotent; lock-free fast paths never call this (they only
   * peek at {@code lengthOwner.pin}).
   */
  private Pin ensurePin() {
    ByteArray o = lengthOwner;
    Pin p = o.pin;
    if (p != null) {
      return p;
    }
    Pin fresh = new Pin(false, 8L, false);
    Object won = VH_PIN.compareAndExchange(o, (Pin) null, fresh);
    return won == null ? fresh : (Pin) won;
  }

  /**
   * D2b: the shared slot for monitor-held bodies. Non-null whenever the
   * caller holds the monitor returned by {@link #ensurePin}; null-tolerant
   * (returns null) for defensive probes on paths whose contract already
   * guarantees the monitor.
   */
  private Pin sharedPin() {
    return lengthOwner.pin;
  }

  /**
   * D2b zero-fence gate: true only for an array that has never touched a
   * monitor or {@code pin()} ({@code lengthOwner.pin == null}) while both
   * the single-capability and the no-pin-or-shrink speculations hold. A
   * single capability thread cannot concurrently {@code pin()} / {@code
   * shrink()} / {@code resize()} against its own straight-line byte op, and
   * {@code SP_SINGLE_CAPABILITY} invalidates at a safepoint before any
   * second capability or foreign callback thread starts, so the direct
   * {@code heapSeg} access below needs zero striped {@code EPOCH} fences.
   * With a null pin there is also no native owner, hence no lifted cells to
   * scan. Any lifecycle doubt (late entrant, pinned, frozen destination on
   * writes) falls through to the epoch or the exact D2 locked body.
   */
  private boolean zeroFence() {
    // W29R: birth-fast leg first (1 plain final load + 0-instruction folded
    // MCS, zero lengthOwner chase, zero volatiles); the pin-chase leg is the
    // exact legacy gate via the single folded conjunction.
    return unpinnedBirthFast()
        || (lengthOwner.pin == null && RtsSwitchPoints.isSingleCapabilityAndNoPinOrShrink());
  }

  /**
   * W20-1: single-capability zero-volatile word fast-path gate. True while
   * {@link RtsSwitchPoints#isSingleCapabilityAndNoPinOrShrink()} holds and
   * this allocation never touched a monitor ({@code lengthOwner.pin == null}).
   * Under {@code SP_SINGLE_CAPABILITY && SP_NO_PIN_OR_SHRINK} there is exactly
   * one capability thread and zero concurrent readers/writers/pinners/shrinkers
   * of {@code words[]}, so sub-word RMW on {@code words[]} is race-free,
   * zero-volatile, and C2 vectorizable/loop-unrollable. Heap {@code heapView}
   * stays lazily allocated only for multi-capability / unaligned / FFM callers.
   */
  private boolean singleCapWords() {
    // W29R: intentionally the same gate as zeroFence (birth-fast leg, else
    // the exact legacy pin-chase leg). Callers differ (words[] RMW lanes vs
    // segment lanes) but the lifecycle predicate is identical: born pinned
    // (pin != null) or a fallen SP_NO_PIN_OR_SHRINK both read false here.
    return unpinnedBirthFast()
        || (lengthOwner.pin == null && RtsSwitchPoints.isSingleCapabilityAndNoPinOrShrink());
  }

  /**
   * W21-5: zero-volatile-read fast-lane predicate. True when this allocation
   * was born unpinned (final flag, plain load) and the folded
   * single-capability + no-pin-or-shrink speculation still holds (true
   * {@code static final} MCS invoker, C2/Graal-folded to a constant). Then
   * {@code lengthOwner.pin} is provably still {@code null} and {@code
   * lengthOwner.inlineLength == capacity} (final), so scalar ops skip all
   * four volatile reads and bound against {@code capacity} directly.
   */
  private boolean unpinnedBirthFast() {
    // W29R: local final load + folded MCS only. Zero lengthOwner chase, zero
    // volatile loads. Sound: unpinnedAtBirth is final and aliases copy the
    // owner's value at construction, so this == lengthOwner.unpinnedAtBirth.
    return unpinnedAtBirth && RtsSwitchPoints.fastSingleCapNoPinOrShrink();
  }

  /** W21-5: test-visible birth flag (aliases report the owner's value). */
  boolean isUnpinnedAtBirth() {
    return unpinnedAtBirth;
  }

  /** W20-1: plain pin check for hoisted counted loops (1 volatile read). */
  public boolean isPinnedPlain() {
    return lengthOwner.pin != null;
  }

  /**
   * W20-1: direct {@code long[]} view for unpinned heaps, or {@code null}
   * when pinned (the caller takes the segment/locked path). Package-private
   * so {@code BigNatOps} reads immutable limbs via {@code laload} without
   * per-limb {@code readInt64} volatile/FFM traffic.
   */
  long[] wordsIfUnpinned() {
    // W29R: the birth-fast leg implies lengthOwner.pin is provably null, so
    // skip the volatile pin load and the lengthOwner chase on hot BigNat paths.
    return (unpinnedBirthFast() || lengthOwner.pin == null) ? words : null;
  }

  /**
   * W28F-3E: zero-volatile canonical limb view for {@code BigNat#} values:
   * the raw {@code words[]} when this array is an unpinned-birth array on a
   * little-endian host with a whole number of 64-bit limbs whose backing
   * length exactly matches the capacity (the canonical {@code BigNat#}
   * shape {@link #wrapWords} produces), else {@code null} (pinned, ragged,
   * or capacity-mismatched backings take the exact per-limb fallback).
   * Additive package-private helper: existing {@code SP_NO_PIN_OR_SHRINK} /
   * {@code unpinnedBirthFast} / {@code Pin} / {@code shrink} invariants are
   * untouched.
   */
  long[] canonicalBigNatWordsOrNull() {
    if (HEAP_WORDS_LE && unpinnedBirthFast() && (capacity & 7) == 0) {
      long[] w = words;
      if (w.length == (capacity >>> 3)) {
        return w;
      }
    }
    return null;
  }

  /**
   * Bounded immutable snapshot of the logical {@code BigNat#} limbs of this
   * read-only operand, or {@code null} to refuse without touching the fiber
   * or installing a monitor. The returned {@code long[]} is a private copy
   * of exactly the logical limbs ({@code long[].length} is the limb count,
   * never the backing capacity), so no later pin/shrink/resize/native
   * transition or alias write on the live backing can tear or alter a
   * result already computed from it; {@code words[]} is never read outside
   * the owner Pin monitor or the virgin revalidation below.
   *
   * <p>Admission (every refusal is pristine and pre-copy): little-endian
   * heap words only; a thawed alias ({@code lengthOwner != this} and not
   * frozen) refuses, while the owner itself and a frozen alias are
   * admitted. The logical length ({@code lengthOwner.inlineLength}, shared
   * with aliases) must be limb-aligned with a limb-aligned capacity whose
   * backing length matches exactly; the owner itself must be exact-capacity
   * ({@code inlineLength == capacity}, so an unfrozen shrink-trimmed shape
   * refuses), while a frozen alias may be a shrink-trimmed logical prefix
   * ({@code inlineLength <= capacity}). The top logical limb must be
   * non-zero (zero is the empty snapshot). The limb count must be at most
   * {@code maxFrozenLimbs} for a frozen alias or {@code maxOrdinaryLimbs}
   * for the owner, checked before any copy, so over-cap shapes allocate
   * nothing.
   *
   * <p>Monitor-touched operands ({@code lengthOwner.pin != null}) copy under
   * the existing owner Pin monitor after re-checking, under it, real pinned
   * storage, a live native view or owner (lifted cells live on the owner),
   * a native-touched mark, and an even atomic sequence. Monitor-virgin
   * operands never install a monitor: the copy runs inside the fast epoch
   * when {@link #enterFastEpoch} enrolls (lifecycle transitions drain the
   * epoch before mutating, so no pin/shrink/resize can interleave), and is
   * published only if the post-copy revalidation still observes the same
   * pin-null state, logical length, and atomic sequence (the seqlock
   * bracket a lifecycle transition cannot forge: installing the monitor
   * and bracketing a length move both move these volatile stamps). A
   * failed revalidation discards the private copy and refuses. Additive
   * package-private helper: existing {@code SP_NO_PIN_OR_SHRINK} /
   * {@code Pin} / {@code shrink} invariants and every general array op are
   * untouched.
   */
  long[] bigNatLimbSnapshotOrNull(int maxOrdinaryLimbs, int maxFrozenLimbs) {
    if (!HEAP_WORDS_LE) {
      return null;
    }
    ByteArray o = lengthOwner;
    boolean frozenAlias = frozen && o != this;
    if (o != this && !frozen) {
      return null;
    }
    int capLimbs = frozenAlias ? maxFrozenLimbs : maxOrdinaryLimbs;
    long[] w = words;
    if (capLimbs < 0 || (capacity & 7) != 0 || w.length != (capacity >>> 3)) {
      return null;
    }
    Pin p = o.pin;
    if (p == null) {
      long seq = o.atomicSeq;
      if ((seq & 1L) != 0L) {
        return null;
      }
      int len = o.inlineLength;
      int n = bigNatSnapshotLimbsOrNeg(len, frozenAlias, capLimbs, w);
      if (n < 0) {
        return null;
      }
      long[] copy = new long[n];
      int slot = enterFastEpoch();
      try {
        System.arraycopy(w, 0, copy, 0, n);
        if (o.pin != null || o.inlineLength != len || o.atomicSeq != seq) {
          return null;
        }
      } finally {
        exitFastEpoch(slot);
      }
      return copy;
    }
    synchronized (p) {
      if (p.pinned || p.nativeView != null || p.nativeOwner != null
          || p.nativeTouched || (o.atomicSeq & 1L) != 0L) {
        return null;
      }
      int n = bigNatSnapshotLimbsOrNeg(o.inlineLength, frozenAlias, capLimbs, w);
      if (n < 0) {
        return null;
      }
      long[] copy = new long[n];
      System.arraycopy(w, 0, copy, 0, n);
      return copy;
    }
  }

  /** Shape leg of {@link #bigNatLimbSnapshotOrNull}; caller holds any monitor (virgin leg: revalidated after the copy). */
  private int bigNatSnapshotLimbsOrNeg(int len, boolean frozenAlias, int capLimbs, long[] w) {
    if (len < 0 || (len & 7) != 0 || (frozenAlias ? len > capacity : len != capacity)) {
      return -1;
    }
    int n = len >>> 3;
    if (n > capLimbs || (n > 0 && w[n - 1] == 0L)) {
      return -1;
    }
    return n;
  }

  /**
   * W28F: fast effective-limb count scanned directly over {@code words[]},
   * or {@code -1} when the caller must take the exact {@code readInt64}
   * loop. Gated on {@link #HEAP_WORDS_LE} plus an unpinned fast lane
   * (allocation-born-unpinned, or the single-capability zero-volatile
   * lane), and on {@code rawLimbs} fitting the live byte bound
   * ({@code capacity} for birth-fast arrays, the owner's inline length
   * otherwise). BigNat limbs are immutable once published, so the direct
   * scan agrees with the per-limb loop exactly.
   */
  int unpinnedEffLimbsOrNeg(int rawLimbs) {
    // W29R: single-pass bound selection (one unpinnedBirthFast evaluation,
    // no second chase). Birth-fast arrays bound against the final capacity
    // (no shrink/resize ever ran); other single-capability arrays bound
    // against the owner's live inline length.
    if (!HEAP_WORDS_LE || rawLimbs < 0) {
      return -1;
    }
    int bound;
    if (unpinnedBirthFast()) {
      bound = capacity;
    } else if (singleCapWords()) {
      bound = lengthOwner.inlineLength;
    } else {
      return -1;
    }
    if (((long) rawLimbs << 3) > (long) bound) {
      return -1;
    }
    long[] w = words;
    int n = Math.min(rawLimbs, w.length);
    while (n > 0 && w[n - 1] == 0L) {
      n--;
    }
    return n;
  }

  /**
   * W28F: direct {@code words[]} copy of the first {@code effLimbs} limbs,
   * or {@code null} when the caller must take the per-limb
   * {@code readInt64} loop. Same gating and bounds as
   * {@link #unpinnedEffLimbsOrNeg}; the copy keeps the immutable-limb
   * snapshot semantics of the loop.
   */
  long[] copyUnpinnedLimbsOrNull(int effLimbs) {
    if (effLimbs <= 0 || !HEAP_WORDS_LE || !(unpinnedBirthFast() || singleCapWords())) {
      return null;
    }
    int bound = unpinnedBirthFast() ? capacity : lengthOwner.inlineLength;
    if (((long) effLimbs << 3) > (long) bound || effLimbs > words.length) {
      return null;
    }
    return Arrays.copyOf(words, effLimbs);
  }

  /**
   * W20-1: zero-copy factory wrapping an already-trimmed little-endian
   * {@code long[]} in a single allocation. No second {@code new long[]}, no
   * {@code MemorySegment.ofArray}, no per-limb {@code writeInt64} loop;
   * {@code heapEnvelope}/{@code heapView} materialize lazily on first
   * multi-capability / FFM use. Zero becomes the canonical empty array.
   */
  static ByteArray wrapWords(long[] trimmedWords, int byteLen) {
    if (trimmedWords == null || trimmedWords.length == 0 || byteLen <= 0) {
      return new ByteArray(0);
    }
    if (byteLen > (long) trimmedWords.length * 8L) {
      throw new IllegalArgumentException("wrapWords byteLen " + byteLen);
    }
    if ((byteLen & 7) != 0) {
      throw new IllegalArgumentException("wrapWords ragged byteLen " + byteLen);
    }
    return new ByteArray(trimmedWords, byteLen);
  }

  /** W20-1: zero-copy owner constructor for {@link #wrapWords}. */
  private ByteArray(long[] trimmedWords, int byteLen) {
    this.words = trimmedWords;
    this.heapEnvelope = null;
    this.heapView = null;
    this.capacity = byteLen;
    this.lengthOwner = this;
    this.inlineLength = byteLen;
    this.frozen = false;
    // W21-5: wrapped limbs are ordinary unpinned heap allocations.
    this.unpinnedAtBirth = true;
    this.pin = null;
  }

  /**
   * Fix-1: bulk ASCII-bytes box. Wraps an already-rendered ASCII {@code
   * byte[]} in a single ordinary unpinned allocation: one {@code long[]},
   * one bulk {@link MemorySegment#copy} on little-endian hosts, one scalar
   * LE shift-or lane per byte otherwise. {@code heapEnvelope}/{@code
   * heapView} materialize lazily like {@link #wrapWords}. Null or empty
   * input becomes the canonical empty array. Construction-only: touches no
   * locking, switchpoint, Pin, or shrink state.
   */
  static ByteArray fromAsciiBytes(byte[] b) {
    if (b == null || b.length == 0) {
      return new ByteArray(0);
    }
    long[] w = new long[ceilWords(b.length)];
    if (HEAP_WORDS_LE) {
      MemorySegment.copy(MemorySegment.ofArray(b), 0, MemorySegment.ofArray(w), 0, b.length);
    } else {
      for (int i = 0; i < b.length; i++) {
        w[i >>> 3] |= ((long) (b[i] & 0xFF)) << ((i & 7) << 3);
      }
    }
    return new ByteArray(w, b.length);
  }

  /** Fix-1: plain final capacity read (no lock, no epoch, no switchpoint). */
  int capacityPlain() {
    return capacity;
  }

  /**
   * W20-1: counted-loop / basic-block hoisted view. One call hoists the
   * three loop invariants ({@code words}, plain {@code length}, and
   * {@code pin == null}) so tight scalar byte loops keep them in registers
   * across iterations instead of reloading volatiles per byte.
   */
  public static final class CountedLoopView {
    public final long[] words;
    public final int length;
    public final boolean unpinned;

    CountedLoopView(long[] words, int length, boolean unpinned) {
      this.words = words;
      this.length = length;
      this.unpinned = unpinned;
    }
  }

  /** W20-1: hoist {@code words}/{@code length}/{@code pin == null} once per loop. */
  public CountedLoopView viewForCountedLoop() {
    ByteArray o = lengthOwner;
    return new CountedLoopView(words, o.inlineLength, o.pin == null);
  }

  /** W20-1: static hoist helper for loops holding only a {@code ByteArray} ref. */
  public static CountedLoopView countedLoopView(ByteArray ba) {
    return ba.viewForCountedLoop();
  }

  /** W20-1: hoisted unpinned-words lane, or {@code null} when pinned. */
  public static long[] countedLoopWords(ByteArray ba, CountedLoopView v) {
    return v.unpinned ? v.words : null;
  }

  /** W20-1: single-capability counted-loop gate over a hoisted view. */
  public static boolean countedLoopSingleCap(CountedLoopView v) {
    // W21-5: folded single-invoker guard (C2/Graal-constant while valid).
    return v.unpinned && RtsSwitchPoints.fastSingleCapNoPinOrShrink();
  }

  /**
   * D2b loop/region-coalesced {@code EPOCH} bracketing for non-parking
   * straight-line regions under {@code -N > 1}. Enters one striped slot and
   * re-checks the guard (the same enter/re-check protocol as every per-access
   * fast path); a lifecycle op's {@link #awaitFastQuiescence} still drains
   * every in-flight region before {@code pin()} / {@code shrink()} mutates
   * state (zero {@code B2}/{@code B3} window) while the two fences amortize
   * across the whole region instead of per access. Returns the slot to pass
   * to {@link #exitFastEpoch}, or {@code -1} when the guard is already dead
   * (caller takes the exact D2 locked body).
   */
  public static int enterFastEpoch() {
    if (!RtsSwitchPoints.isNoPinOrShrink()) {
      return -1;
    }
    int slot = epochSlot();
    EPOCH.getAndIncrement(slot);
    if (!RtsSwitchPoints.isNoPinOrShrink()) {
      EPOCH.getAndDecrement(slot);
      return -1;
    }
    return slot;
  }

  /**
   * D2b: exits a region entered via {@link #enterFastEpoch}. Ignores
   * negative slots (guard-dead probes), so {@code try/finally} bracketing is
   * unconditional.
   */
  public static void exitFastEpoch(int slot) {
    if (slot >= 0 && slot < EPOCH_SLOTS) {
      EPOCH.getAndDecrement(slot);
    }
  }

  /**
   * D2a quiescence: spin until no thread is inside a fast unpinned op.
   * Called by lifecycle ops after invalidation and before {@code
   * synchronized (ensurePin())}. Fast ops are bounded straight-line/bulk segment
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
    // D2b: null pin means unpinned birth with no monitor history (hence no
    // native owner and no lifted cells). A present pin must be unpinned with
    // no borrowed owner to serve the lock-free path.
    Pin p = lengthOwner.pin;
    if (p != null) {
      if (p.pinned) {
        return null;
      }
      // Lifted cells live only on pinned owners; a non-null owner means the
      // precise intersect scan (slow path) is owed.
      if (p.nativeOwner != null) {
        return null;
      }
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

  /** Finite chunk cap for {@link #writeWord8StripChunk}: one epoch section
   * stores at most this many elements, then returns status 3 so the
   * eager body resumes (and a later $direct entry strips the next
   * chunk), bounding the section against concurrent drains. */
  private static final long WRITE_WORD8_STRIP_CAP = 4096L;

  /** Finite chunk cap for {@link #sumWord8Strip}: one epoch section
   * commits at most this many elements (max sum {@code 4096*255}, so the
   * packed low word cannot overflow), then returns so the eager body
   * resumes at the first uncommitted byte. */
  private static final long SUM_WORD8_STRIP_CAP = 4096L;

  /**
   * Exact euclidean residue of {@code t} modulo a positive {@code divisor},
   * in {@code [0, divisor)}: the single-{@code %} form of the eager strip
   * body. For {@code divisor > 0}, {@code -1L &amp; divisor == divisor}, and
   * the truncated remainder lies in {@code (-divisor, divisor)}, so adding
   * {@code divisor} exactly when the remainder is negative lands in range
   * with no overflow (including {@code divisor == Long.MAX_VALUE}).
   * Caller guarantees {@code divisor > 0}.
   */
  private static long euclideanResidue(long t, long divisor) {
    long r = t % divisor;
    return r < 0L ? r + divisor : r;
  }

  /**
   * Counted byte-store strip section: stores the per-element body
   * {@code ds = euclideanMod(i + seedWord, divisor)} (positive divisor
   * only) for {@code i} in {@code [lo, min(hi, lo + cap))} inside one
   * fast epoch, paying the exact eager gates per element (see
   * {@link ByteArrayOps#writeWord8Strip} for the status contract; this
   * method returns the same 0/1/2/3 statuses). Package-private solely
   * for that entrypoint: the raw segment view never leaves this class.
   *
   * <p>The caller has already validated the span shape, the evaluated
   * {@code I#} seed and the full {@code directForceGateClosed} gate
   * before entry. Inside the epoch nothing parks: the length is the
   * owner's volatile {@code inlineLength} read directly (immutable
   * for in-epoch readers; {@link #length()} would take the pin monitor
   * on its fallback lane), the pre-store gate re-reads only lock-free
   * legs ({@link Thunk#directForceGateClosedNoLock}, failing closed
   * whenever the lock-backed pending-async probe would be owed), and
   * the post-store grant asks {@code tryEnterBoundedTail} last, after
   * every read-only leg, so a refusal debits nothing and hands off
   * with status 2 at the next index exactly like the eager bail. The
   * loop is a plain iteration (no added Java stack depth) and the
   * epoch is released in {@code finally} on every path.
   *
   * <p>Note [Rolling euclidean residue in writeWord8StripChunk]
   * The stored residue is {@code euclideanMod(t, divisor)} for
   * {@code t = i + seedWord} (signed, wrapping), {@code divisor > 0}
   * (validated by the caller). Only the first element pays a division:
   * {@link #euclideanResidue} computes its exact residue, and each later
   * element increments it by one, resetting to zero when it reaches
   * {@code divisor} (so the residue stays in {@code [0, divisor)} for
   * every positive divisor, including {@code 1} and
   * {@code Long.MAX_VALUE}, with no overflow of the residue itself).
   * The one step where incrementing is not exact is the signed wrap
   * {@code Long.MAX_VALUE -> Long.MIN_VALUE} of {@code t}: there
   * {@code euclideanMod} jumps by {@code 1 - 2^64 mod divisor}, so the
   * residue is recomputed exactly (at most once per chunk, since the
   * span is bounded by the array length). The per-element gates, their
   * order, and the one-grant-per-element accounting are unchanged.
   * Every store remains an exact-width segment store inside the epoch.
   * The single-capability gate alone does not exclude an independent
   * writer updating an adjacent byte of the same heap word.
   */
  long writeWord8StripChunk(Fiber f, long lo, long hi, long divisor,
      long seedWord, long[] out) {
    int slot = enterFastEpoch();
    if (slot < 0) {
      return 0L;
    }
    try {
      MemorySegment seg = heapViewFast();
      // The whole span must fit the logical length up front; a span past
      // the end declines untouched so the eager per-element body owns the
      // partial stores and the exact bounds fault.
      if (seg == null || hi > (long) lengthOwner.inlineLength) {
        return 0L;
      }
      // One epoch section stores at most WRITE_WORD8_STRIP_CAP elements;
      // hi <= length (an int) here, so lo + cap cannot overflow.
      long end = Math.min(hi, lo + WRITE_WORD8_STRIP_CAP);
      // Rolling euclidean residue (see Note [Rolling euclidean residue in writeWord8StripChunk]):
      // exact for the first element, then +1 mod divisor per element,
      // with an exact recompute only at the signed t wrap.
      long t = lo + seedWord;
      long residue = euclideanResidue(t, divisor);
      for (long i = lo; i < end; i++) {
        // Pre-store evaluated-Con gate legs, in the emitted order. A
        // refusal before the first store declines untouched (status 0);
        // a refusal after completed stores stops before storing i
        // (status 3) so the eager body owns this element's exact
        // force/bounce -- distinct from a failed post-store gate.
        if (f.raised != null || f.debugStepping || f.pollFlags != 0
            || Thunk.directForceGateClosedNoLock(f)) {
          if (i == lo) {
            return 0L;
          }
          out[0] = i;
          return 3L;
        }
        seg.set(ValueLayout.JAVA_BYTE, i, (byte) residue);
        // Post-store bounded-tail legs, in the emitted order; the grant
        // is asked only when every read-only leg is clear.
        if (!(f.fuel > 1L && !f.checking && f.pollFlags == 0 && f.raised == null
            && !f.deliveringAsync && !f.allocLimitEnabled && !f.debugStepping
            && f.tryEnterBoundedTail())) {
          out[0] = i + 1L;
          return 2L;
        }
        // Advance the rolling residue to the next element (only reached
        // when this element's store was granted; a refusal returns above
        // and the eager body recomputes its own residue there).
        if (t == Long.MAX_VALUE) {
          t = Long.MIN_VALUE;
          residue = euclideanResidue(t, divisor);
        } else {
          t += 1L;
          residue += 1L;
          if (residue == divisor) {
            residue = 0L;
          }
        }
      }
      if (end < hi) {
        // Chunk cap reached with every store granted: resume the eager
        // body at the first unstored element (status 3).
        out[0] = end;
        return 3L;
      }
      out[0] = hi;
      return 1L;
    } finally {
      exitFastEpoch(slot);
    }
  }

  /**
   * Horizontal unsigned-byte sum of one masked word lane by masked
   * partial adds: three rounds merge lanes into 16-, 32- and finally
   * 64-bit fields (maxima 510, 1020 and 2040 respectively, so no round
   * carries across a field boundary), leaving the exact total in the
   * low 32 bits with the high 32 bits zero. Plain {@code long}
   * arithmetic only; cannot throw.
   */
  private static long swarUnsignedByteSum(long w) {
    w = (w & 0x00FF00FF00FF00FFL) + ((w >>> 8) & 0x00FF00FF00FF00FFL);
    w = (w & 0x0000FFFF0000FFFFL) + ((w >>> 16) & 0x0000FFFF0000FFFFL);
    w = (w & 0x00000000FFFFFFFFL) + ((w >>> 32) & 0x00000000FFFFFFFFL);
    return w;
  }

  /**
   * Note [Guarded Word8 sum strip]: finite read-only strip summing
   * unsigned bytes over {@code [lo, hi)} of a frozen heap {@code
   * ByteArray} inside one fast epoch, paying the exact bounded-tail
   * guards per committed element (the {@code tailGuardOps} legs in
   * order: {@code fuel > 1}, {@code checking} off, {@code pollFlags}
   * zero, {@code raised} null, {@code deliveringAsync} clear,
   * {@code allocLimitEnabled} clear, {@code debugStepping} clear, then
   * {@code Fiber.tryEnterBoundedTail()}), up to {@link
   * #SUM_WORD8_STRIP_CAP} elements. Returns the packed result: low 32
   * bits the unsigned byte sum of the granted prefix, high 32 bits the
   * number of committed iterations; {@code 0} declines with no gate
   * debited and nothing mutated, so the caller commits {@code acc +=
   * (packed & 0xffffffffL)}, {@code idx += (packed >>> 32)} and falls
   * through to the untouched eager body at the first uncommitted byte
   * (a {@code 0} packed result is that same fallthrough with no
   * progress). The caller never loops on this method.
   *
   * <p>Admission declines before any debit unless every leg is proved:
   * a non-null fiber, a real frozen {@code ByteArray} carrier,
   * {@code 0 <= lo < hi <=} logical length (no signed-overflow span:
   * {@code hi - lo} is computed only after {@code 0 <= lo < hi}), a
   * little-endian heap-words lane, {@code singleCapWords()} (single
   * capability valid, hence heap-backed and unpinned: the birth-fast
   * leg proves the shared pin slot still null under the folded
   * speculation and the pin-chase leg reads it null), and the backing
   * word count covering {@code hi}. The epoch is then entered and
   * every leg revalidated inside it before the first debit (pin state:
   * no pinned storage, live native view, or native owner; logical
   * length; single-capability gate), so a late {@code pin()} /
   * {@code shrink()} / speculation invalidation landing between the
   * pre-checks and the epoch still declines pristine; lifecycle
   * transitions drain the epoch before mutating, so the length and
   * heap words are stable for the section. Inside the epoch nothing
   * parks and no pending lock/gate/poll probe is called: only the
   * lock-free {@code tailGuardOps} fields and {@code
   * tryEnterBoundedTail()} run per element, exactly like the emitted
   * guards. The grant loop runs first and only counts; the SWAR sum
   * then runs over the already granted immutable prefix, so the only
   * work skipped for a granted byte is the immutable read inside
   * already proven bounds plus pure total arithmetic. Nothing after a
   * debit can throw: the granted byte range lies within the logical
   * length, the final {@code words[]} length covers it (checked
   * pre-debit), edge words are masked to the granted span (no byte
   * outside {@code [lo, lo+granted)} contributes, including padding
   * past a ragged capacity), and the sum is plain masking/addition.
   * The lazy SIMD unsigned-byte helpers are deliberately not used
   * here, so no module-load or vector-width fault can land after a
   * grant debit. The epoch is released in {@code finally} on every
   * path; the method mutates nothing but the fiber/capability debits
   * {@code tryEnterBoundedTail()} itself performs on grant.
   */
  public static long sumWord8Strip(Fiber f, Object array, long lo, long hi) {
    if (f == null || !(array instanceof ByteArray a) || !a.frozen || !HEAP_WORDS_LE) {
      return 0L;
    }
    if (lo < 0L || hi <= lo) {
      return 0L;
    }
    if (!a.singleCapWords()) {
      return 0L;
    }
    if (hi > (long) a.lengthOwner.inlineLength || hi > (long) a.capacity) {
      return 0L;
    }
    long[] words = a.words;
    if (words.length == 0 || ((hi - 1L) >>> 3) >= (long) words.length) {
      return 0L;
    }
    int slot = enterFastEpoch();
    if (slot < 0) {
      return 0L;
    }
    try {
      Pin p = a.lengthOwner.pin;
      if (!a.singleCapWords() || hi > (long) a.lengthOwner.inlineLength
          || (p != null && (p.pinned || p.nativeView != null || p.nativeOwner != null))) {
        return 0L;
      }
      long end = lo + Math.min(SUM_WORD8_STRIP_CAP, hi - lo);
      long granted = 0L;
      for (long i = lo; i < end; i++) {
        if (!(f.fuel > 1L && !f.checking && f.pollFlags == 0 && f.raised == null
            && !f.deliveringAsync && !f.allocLimitEnabled && !f.debugStepping
            && f.tryEnterBoundedTail())) {
          break;
        }
        granted++;
      }
      if (granted == 0L) {
        return 0L;
      }
      int loI = (int) lo;
      int endI = (int) (lo + granted);
      long sum = 0L;
      int firstWord = loI >>> 3;
      int lastWord = (endI - 1) >>> 3;
      for (int wi = firstWord; wi <= lastWord; wi++) {
        long w = words[wi];
        if (wi == firstWord && (loI & 7) != 0) {
          w &= -1L << ((loI & 7) << 3);
        }
        if (wi == lastWord && (endI & 7) != 0) {
          w &= (1L << ((endI & 7) << 3)) - 1L;
        }
        sum += swarUnsignedByteSum(w);
      }
      return (granted << 32) | (sum & 0xFFFFFFFFL);
    } finally {
      exitFastEpoch(slot);
    }
  }

  /** Checked {@code ceil(byteCapacity/8)} element count (ADR 0022 D1). */
  private static int ceilWords(int byteCapacity) {
    return (int) (((long) byteCapacity + 7) / 8);
  }

  public int length() {
    // D2b: zero-fence single-capability read (one volatile int load, no
    // striped EPOCH RMWs). D2a epoch path below stays for -N > 1.
    if (zeroFence()) {
      return lengthOwner.inlineLength;
    }
    // Note [Virgin length lane]
    // Every owner starts at its exact byte capacity, even when wrapWords
    // has spare backing limbs. Aliases share the same owner. In-place
    // shrink and resize install its permanent Pin via ensurePin() before
    // changing inlineLength under the monitor. Growth into a new owner
    // initializes that owner before publication.
    //
    // A null volatile read therefore linearizes before the first length
    // change. Return the final capacity without installing a monitor or
    // reading mutable payload bytes. A non-null read keeps the usual
    // synchronization, including for arrays born pinned.
    if (lengthOwner.pin == null) {
      return lengthOwner.capacity;
    }
    // D2a: the logical length is immutable for in-epoch readers (only
    // shrink/resize mutate it, and both invalidate and drain the epoch
    // first); the post-enter re-check rejects late entrants.
    if (RtsSwitchPoints.isNoPinOrShrink()) {
      int slot = epochSlot();
      EPOCH.getAndIncrement(slot);
      try {
        if (RtsSwitchPoints.isNoPinOrShrink()) {
          MemorySegment fast = heapViewFast();
          if (fast != null) {
            return lengthOwner.inlineLength;
          }
        }
      } finally {
        EPOCH.getAndDecrement(slot);
      }
    }
    synchronized (ensurePin()) {
      return lengthOwner.inlineLength;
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
    synchronized (ensurePin()) {
      return sharedPin().nativeOwner != null && sharedPin().nativeOwner == addr.owner;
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
    synchronized (ensurePin()) {
      return sharedPin().nativeOwner;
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
    synchronized (ensurePin()) {
      if (!sharedPin().pinned) {
        return;
      }
      if (sharedPin().nativeOwner != null) {
        sharedPin().nativeOwner.markNativeTouched();
        return;
      }
      if (sharedPin().nativeView != null) {
        try {
          sharedPin().nativeOwner = NativeSegment.borrowPinnedBuffer(
              sharedPin().nativeView, new AtomicStorage(sharedPin().atomicEnvelope, sharedPin().atomicGate));
          sharedPin().nativeOwner.markNativeTouched();
          return;
        } catch (RuntimeException ignored) {
          // Fall through to the sticky flag.
        }
      }
      sharedPin().nativeTouched = true;
    }
  }

  public boolean isPinned() {
    synchronized (ensurePin()) {
      return sharedPin().pinned;
    }
  }

  /**
   * Large-object threshold mirroring GHC's RTS (rts/include/rts/storage/Block.h
   * {@code LARGE_OBJECT_THRESHOLD = BLOCK_SIZE * 8 / 10}; {@code BLOCK_SHIFT} is
   * 12 on the 64-bit machine model, so objects at/above 3276 bytes live in
   * their own blocks). Used by {@link #isWeaklyPinned}.
   */
  static final int LARGE_OBJECT_THRESHOLD_BYTES = (4096 * 8) / 10;

  /**
   * GHC RTS rule mirror (rts/PrimOps.cmm {@code stg_isByteArrayWeaklyPinnedzh},
   * #22255): weakly-pinned = pinned | compact | large. Large objects live in
   * their own blocks and are never moved, so a large unpinned array is weakly
   * pinned but NOT pinned (the pinned query stays {@code BF_PINNED}-only).
   * The lane tracks no per-array compact-region membership, so only the large
   * disjunct is mirrored here; smaller unpinned arrays stay weakly-false.
   * Upstream oracle: the rts weak-pinning test (1 MiB unpinned array).
   */
  public boolean isWeaklyPinned() {
    synchronized (ensurePin()) {
      if (sharedPin().pinned) {
        return true;
      }
      return capacity >= LARGE_OBJECT_THRESHOLD_BYTES;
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
    synchronized (ensurePin()) {
      byte[] out = new byte[capacity];
      int n = Math.min(lengthOwner.inlineLength, capacity);
      if (n == 0) {
        return out;
      }
      if (usePinViewLocked()) {
        ByteBuffer view = sharedPin().nativeView;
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
   * representation, so every access stays inside {@code synchronized (ensurePin())}
   * and re-checks {@link #usePinViewLocked()}.
   *
   * <p>Note [W43 Int8 Inline Budget]: Wave 43 keeps the three hottest
   * zero-volatile/zero-fence lanes inline and delegates the rest verbatim
   * to {@link #readInt8Slow} (the D2a epoch fallback lane plus the exact D2
   * locked tail: same gate order, same {@code synchronized (ensurePin())}
   * monitor, same epoch enter/re-check/drain discipline, same
   * frozen/bounds/lifted precedence), so this accessor sits under HotSpot C2
   * {@code FreqInlineSize} (325 B; was 328 B). General lane dispatch only,
   * no benchmark or symbol special-casing (INV-QUAL-006).
   */
  public byte readInt8(int i) {
    // W21-5: unpinned-at-birth zero-volatile lane (0 ldar): the final
    // unpinnedAtBirth flag plus the folded MCS guard prove pin == null and
    // inlineLength == capacity, so bounds use the final capacity field and
    // no volatile state is read on this path.
    if (HEAP_WORDS_LE && unpinnedBirthFast()) {
      int len = capacity;
      if (i >= 0 && (long) i + 1 <= len) {
        return (byte) (words[i >>> 3] >>> ((i & 7) << 3));
      }
    }
    // W20-1: single-capability zero-volatile words[] lane (no heapView
    // volatiles, no MemorySegment dispatch; pure shift/mask, C2 vectorizable).
    if (HEAP_WORDS_LE && singleCapWords()) {
      int len = lengthOwner.inlineLength;
      if (i >= 0 && (long) i + 1 <= len) {
        return (byte) (words[i >>> 3] >>> ((i & 7) << 3));
      }
    }
    // D2b: zero-fence single-capability direct lane (no EPOCH RMWs).
    // Late entrants fall through to the epoch/D2 paths, which own bounds
    // precedence.
    if (zeroFence()) {
      MemorySegment seg = heapViewFast();
      if (seg != null) {
        int len = lengthOwner.inlineLength;
        if (i >= 0 && (long) i + 1 <= len) {
          return seg.get(ValueLayout.JAVA_BYTE, (long) i);
        }
      }
    }
    // See Note [W43 Int8 Inline Budget]: epoch fallback + locked tail.
    return readInt8Slow(i);
  }

  /**
   * See Note [W43 Int8 Inline Budget]: the epoch fallback lane plus the exact
   * D2 locked tail of {@link #readInt8}, verbatim out of line.
   */
  private byte readInt8Slow(int i) {
    // W13-fix: no Tier-0 epoch bypass. Every lock-free unpinned fast path
    // enrolls in the striped epoch first and re-checks the guard: after a
    // carrier passes the single-capability gate, an off-carrier FFM callback
    // or external Java thread can still invalidate SP_SINGLE_CAPABILITY and
    // pin or shrink this array, and only the epoch drain in pin()/shrink()/
    // resize() retires the in-flight store before the copy/zero runs.
    if (RtsSwitchPoints.isNoPinOrShrink()) {
      // D2a: single-byte segment load inside the epoch (lifecycle quiescence
      // drains in-epoch ops before any pin-copy/shrink-zero, so the access
      // cannot land late; the post-enter re-check rejects late entrants).
      int slot = epochSlot();
      EPOCH.getAndIncrement(slot);
      try {
        if (RtsSwitchPoints.isNoPinOrShrink()) {
          MemorySegment fast = heapViewFast();
          if (fast != null) {
            int len = lengthOwner.inlineLength;
            if (i >= 0 && (long) i + 1 <= len) {
              return fast.get(ValueLayout.JAVA_BYTE, (long) i);
            }
          }
        }
      } finally {
        EPOCH.getAndDecrement(slot);
      }
    }
    synchronized (ensurePin()) {
      bounds(i, 1);
      if (HEAP_WORDS_LE && !usePinViewLocked()) {
        // Byte i never straddles words; matches load8Locked/LE layout.
        return (byte) (words[i >>> 3] >>> ((i & 7) << 3));
      }
      return liveSegmentLocked().get(ValueLayout.JAVA_BYTE, (long) i);
    }
  }

  public void writeInt8(int i, byte v) {
    // W13-fix: no unenrolled store lane. The retired zero-volatile/zero-fence
    // lanes skipped the striped epoch, so a store checked before a concurrent
    // pin()/shrink() could land after the pin-copy/shrink-zero (lost update,
    // tail resurrection), and concurrent same-word words[] RMWs could tear
    // each other (B2 acked-write loss). Every fast store enrolls in the epoch
    // and uses an exact-width segment lane; the lifecycle drain in pin()/
    // shrink()/resize() retires in-flight stores first. Single-threaded
    // verdicts are unchanged (same gate order, bounds, frozen/lifted
    // precedence in writeInt8Slow).
    writeInt8Slow(i, v);
  }

  /**
   * See Note [W43 Int8 Inline Budget]: the epoch fallback lane plus the exact
   * D2 locked tail of {@link #writeInt8}, verbatim out of line.
   */
  private void writeInt8Slow(int i, byte v) {
    // W13-fix: no Tier-0 epoch bypass (see readInt8 above). The frozen check
    // is preserved (a frozen alias never takes the fast store lane).
    if (RtsSwitchPoints.isNoPinOrShrink()) {
      // D2a: single-byte segment store inside the epoch (quiescence-drained
      // before any pin-copy/shrink-zero, so the store cannot land late).
      int slot = epochSlot();
      EPOCH.getAndIncrement(slot);
      try {
        if (RtsSwitchPoints.isNoPinOrShrink()) {
          MemorySegment fast = heapViewFast();
          if (fast != null && !frozen) {
            int len = lengthOwner.inlineLength;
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
    synchronized (ensurePin()) {
      mutate();
      bounds(i, 1);
      if (HEAP_WORDS_LE && !usePinViewLocked()) {
        // W8-4: lifted cells live only on sharedPin().nativeOwner, so a null owner
        // proves the intersect scan vacuous and the store goes straight to
        // the heap segment. A non-null owner still runs the scan below.
        if (sharedPin().nativeOwner != null) {
          refuseIfLiftedIntersect("writeInt8", i, 1);
        }
        // W13-fix: exact-width single-byte segment store, never a whole-word
        // words[] RMW, so a concurrent lock-free fast-path store to a
        // neighboring byte in the same word cannot be clobbered.
        heapView().set(ValueLayout.JAVA_BYTE, (long) i, v);
        return;
      }
      refuseIfLiftedIntersect("writeInt8", i, 1);
      liveSegmentLocked().set(ValueLayout.JAVA_BYTE, (long) i, v);
    }
  }

  /**
   * 16-bit scalar load (any alignment; ADR 0022 D1/D2/D2a).
   *
   * <p>Note [W43 Int16 Inline Budget]: Wave 43 keeps the three hottest
   * zero-volatile/zero-fence lanes inline and delegates the rest verbatim
   * to {@link #readInt16Slow} (the D2a epoch fallback lane plus the exact D2
   * locked tail: same gate order, same {@code synchronized (ensurePin())}
   * monitor, same epoch enter/re-check/drain discipline, same
   * frozen/bounds/lifted precedence), so this accessor sits under HotSpot C2
   * {@code FreqInlineSize} (325 B; was 303 B). General lane dispatch only,
   * no benchmark or symbol special-casing (INV-QUAL-006).
   */
  public short readInt16(int i) {
    // W21-5: unpinned-at-birth zero-volatile lane (0 ldar; see readInt8).
    if (HEAP_WORDS_LE && unpinnedBirthFast()) {
      int len = capacity;
      if (i >= 0 && (long) i + 2 <= len) {
        return load16Heap(words, i);
      }
    }
    // W20-1: single-capability zero-volatile words[] lane.
    if (HEAP_WORDS_LE && singleCapWords()) {
      int len = lengthOwner.inlineLength;
      if (i >= 0 && (long) i + 2 <= len) {
        return load16Heap(words, i);
      }
    }
    // D2b: zero-fence single-capability direct lane (no EPOCH RMWs).
    // Late entrants fall through to the epoch/D2 paths, which own bounds
    // precedence.
    if (zeroFence()) {
      MemorySegment seg = heapViewFast();
      if (seg != null) {
        int len = lengthOwner.inlineLength;
        if (i >= 0 && (long) i + 2 <= len) {
          return (short) VH_I16_PLAIN.get(seg, (long) i);
        }
      }
    }
    // See Note [W43 Int16 Inline Budget]: epoch fallback + locked tail.
    return readInt16Slow(i);
  }

  /**
   * See Note [W43 Int16 Inline Budget]: the epoch fallback lane plus the exact
   * D2 locked tail of {@link #readInt16}, verbatim out of line.
   */
  private short readInt16Slow(int i) {
    // D2a: single 16-bit lane load (any alignment) inside the epoch.
    if (RtsSwitchPoints.isNoPinOrShrink()) {
      int slot = epochSlot();
      EPOCH.getAndIncrement(slot);
      try {
        if (RtsSwitchPoints.isNoPinOrShrink()) {
          MemorySegment fast = heapViewFast();
          if (fast != null) {
            int len = lengthOwner.inlineLength;
            if (i >= 0 && (long) i + 2 <= len) {
              return (short) VH_I16_PLAIN.get(fast, (long) i);
            }
          }
        }
      } finally {
        EPOCH.getAndDecrement(slot);
      }
    }
    synchronized (ensurePin()) {
      bounds(i, 2);
      if (HEAP_WORDS_LE && !usePinViewLocked()) {
        // W8-4: every alignment (including straddling) via heap words.
        return load16Heap(words, i);
      }
      return (short) VH_I16_PLAIN.get(liveSegmentLocked(), (long) i);
    }
  }

  /**
   * 16-bit scalar store (any alignment; ADR 0022 D1/D2/D2a).
   *
   * <p>Note [W43 Int16 Inline Budget]: Wave 43 delegates to
   * {@link #writeInt16Slow} (W13-fix: every fast store enrolls in the striped
   * epoch with an exact-width segment lane; the D2a epoch lane plus the exact D2
   * locked tail: same gate order, same {@code synchronized (ensurePin())}
   * monitor, same epoch enter/re-check/drain discipline, same
   * frozen/bounds/lifted precedence), so this accessor sits under HotSpot C2
   * {@code FreqInlineSize} (325 B; was 377 B). General lane dispatch only,
   * no benchmark or symbol special-casing (INV-QUAL-006).
   */
  public void writeInt16(int i, short v) {
    // W13-fix: no unenrolled store lane (same defect as writeInt8: late
    // stores vs pin-copy/shrink-zero, same-word RMW tearing between
    // concurrent writers). Every fast store enrolls in the epoch and uses
    // the exact-width 16-bit lane in writeInt16Slow.
    writeInt16Slow(i, v);
  }

  /**
   * See Note [W43 Int16 Inline Budget]: the epoch fallback lane plus the exact
   * D2 locked tail of {@link #writeInt16}, verbatim out of line.
   */
  private void writeInt16Slow(int i, short v) {
    // D2a: single 16-bit lane store (any alignment) inside the epoch.
    if (RtsSwitchPoints.isNoPinOrShrink()) {
      int slot = epochSlot();
      EPOCH.getAndIncrement(slot);
      try {
        if (RtsSwitchPoints.isNoPinOrShrink()) {
          MemorySegment fast = heapViewFast();
          if (fast != null && !frozen) {
            int len = lengthOwner.inlineLength;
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
    synchronized (ensurePin()) {
      mutate();
      bounds(i, 2);
      if (HEAP_WORDS_LE && !usePinViewLocked()) {
        // W8-4: lifted cells live only on sharedPin().nativeOwner, so a null owner
        // proves the intersect scan vacuous. Heap segment serves every alignment.
        if (sharedPin().nativeOwner != null) {
          refuseIfLiftedIntersect("writeInt16", i, 2);
        }
        // W13-fix: exact-width 16-bit lane store, never a whole-word RMW.
        VH_I16_PLAIN.set(heapView(), (long) i, v);
        return;
      }
      refuseIfLiftedIntersect("writeInt16", i, 2);
      VH_I16_PLAIN.set(liveSegmentLocked(), (long) i, v);
    }
  }

  /**
   * 32-bit scalar load (any alignment; ADR 0022 D1/D2/D2a).
   *
   * <p>Note [W43 Int32 Inline Budget]: Wave 43 keeps the three hottest
   * zero-volatile/zero-fence lanes inline and delegates the rest verbatim
   * to {@link #readInt32Slow} (the D2a epoch fallback lane plus the exact D2
   * locked tail: same gate order, same {@code synchronized (ensurePin())}
   * monitor, same epoch enter/re-check/drain discipline, same
   * frozen/bounds/lifted precedence), so this accessor sits under HotSpot C2
   * {@code FreqInlineSize} (325 B; write lane was 377 B). General lane
   * dispatch only, no benchmark or symbol special-casing (INV-QUAL-006).
   */
  public int readInt32(int i) {
    // W21-5: unpinned-at-birth zero-volatile lane (0 ldar; see readInt8).
    if (HEAP_WORDS_LE && unpinnedBirthFast()) {
      int len = capacity;
      if (i >= 0 && (long) i + 4 <= len) {
        return load32Heap(words, i);
      }
    }
    // W20-1: single-capability zero-volatile words[] lane.
    if (HEAP_WORDS_LE && singleCapWords()) {
      int len = lengthOwner.inlineLength;
      if (i >= 0 && (long) i + 4 <= len) {
        return load32Heap(words, i);
      }
    }
    // D2b: zero-fence single-capability direct lane (no EPOCH RMWs).
    // Late entrants fall through to the epoch/D2 paths, which own bounds
    // precedence.
    if (zeroFence()) {
      MemorySegment seg = heapViewFast();
      if (seg != null) {
        int len = lengthOwner.inlineLength;
        if (i >= 0 && (long) i + 4 <= len) {
          return (int) VH_I32_PLAIN.get(seg, (long) i);
        }
      }
    }
    // See Note [W43 Int32 Inline Budget]: epoch fallback + locked tail.
    return readInt32Slow(i);
  }

  /**
   * See Note [W43 Int32 Inline Budget]: the epoch fallback lane plus the exact
   * D2 locked tail of {@link #readInt32}, verbatim out of line.
   */
  private int readInt32Slow(int i) {
    // D2a: single 32-bit lane load (any alignment) inside the epoch.
    if (RtsSwitchPoints.isNoPinOrShrink()) {
      int slot = epochSlot();
      EPOCH.getAndIncrement(slot);
      try {
        if (RtsSwitchPoints.isNoPinOrShrink()) {
          MemorySegment fast = heapViewFast();
          if (fast != null) {
            int len = lengthOwner.inlineLength;
            if (i >= 0 && (long) i + 4 <= len) {
              return (int) VH_I32_PLAIN.get(fast, (long) i);
            }
          }
        }
      } finally {
        EPOCH.getAndDecrement(slot);
      }
    }
    synchronized (ensurePin()) {
      bounds(i, 4);
      if (HEAP_WORDS_LE && !usePinViewLocked()) {
        // W8-4: every alignment (including straddling) via heap words.
        return load32Heap(words, i);
      }
      return (int) VH_I32_PLAIN.get(liveSegmentLocked(), (long) i);
    }
  }

  /**
   * 32-bit scalar store (any alignment; ADR 0022 D1/D2/D2a).
   *
   * <p>Note [W43 Int32 Inline Budget]: Wave 43 delegates to
   * {@link #writeInt32Slow} (W13-fix: every fast store enrolls in the striped
   * epoch with an exact-width segment lane; the D2a epoch lane plus the exact D2
   * locked tail: same gate order, same {@code synchronized (ensurePin())}
   * monitor, same epoch enter/re-check/drain discipline, same
   * frozen/bounds/lifted precedence), so this accessor sits under HotSpot C2
   * {@code FreqInlineSize} (325 B; was 377 B). General lane dispatch only,
   * no benchmark or symbol special-casing (INV-QUAL-006).
   */
  public void writeInt32(int i, int v) {
    // W13-fix: no unenrolled store lane (same defect as writeInt8: late
    // stores vs pin-copy/shrink-zero, same-word RMW tearing between
    // concurrent writers). Every fast store enrolls in the epoch and uses
    // the exact-width 32-bit lane in writeInt32Slow.
    writeInt32Slow(i, v);
  }

  /**
   * See Note [W43 Int32 Inline Budget]: the epoch fallback lane plus the exact
   * D2 locked tail of {@link #writeInt32}, verbatim out of line.
   */
  private void writeInt32Slow(int i, int v) {
    // D2a: single 32-bit lane store (any alignment) inside the epoch.
    if (RtsSwitchPoints.isNoPinOrShrink()) {
      int slot = epochSlot();
      EPOCH.getAndIncrement(slot);
      try {
        if (RtsSwitchPoints.isNoPinOrShrink()) {
          MemorySegment fast = heapViewFast();
          if (fast != null && !frozen) {
            int len = lengthOwner.inlineLength;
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
    synchronized (ensurePin()) {
      mutate();
      bounds(i, 4);
      if (HEAP_WORDS_LE && !usePinViewLocked()) {
        // W8-4: lifted cells live only on sharedPin().nativeOwner, so a null owner
        // proves the intersect scan vacuous. Heap segment serves every alignment.
        if (sharedPin().nativeOwner != null) {
          refuseIfLiftedIntersect("writeInt32", i, 4);
        }
        // W13-fix: exact-width 32-bit lane store, never a whole-word RMW.
        VH_I32_PLAIN.set(heapView(), (long) i, v);
        return;
      }
      refuseIfLiftedIntersect("writeInt32", i, 4);
      VH_I32_PLAIN.set(liveSegmentLocked(), (long) i, v);
    }
  }

  /**
   * 64-bit scalar load (any alignment; ADR 0022 D1/D2/D2a).
   *
   * <p>Note [W43 Int64 Inline Budget]: Wave 43 keeps the three hottest
   * zero-volatile/zero-fence lanes inline and delegates the rest verbatim
   * to {@link #readInt64Slow} (the D2a epoch fallback lane plus the exact D2
   * locked tail: same gate order, same {@code synchronized (ensurePin())}
   * monitor, same epoch enter/re-check/drain discipline, same
   * frozen/bounds/lifted precedence), so this accessor sits under HotSpot C2
   * {@code FreqInlineSize} (325 B; was 336 B). General lane dispatch only,
   * no benchmark or symbol special-casing (INV-QUAL-006).
   */
  public long readInt64(int i) {
    // W21-5: unpinned-at-birth zero-volatile lane (0 ldar; see readInt8).
    if (HEAP_WORDS_LE && unpinnedBirthFast()) {
      int len = capacity;
      if (i >= 0 && (long) i + 8 <= len) {
        if ((i & 7) == 0) {
          return words[i >>> 3];
        }
        return load64Heap(words, i);
      }
    }
    // W20-1: single-capability zero-volatile words[] lane: direct laload
    // for 8-byte aligned Int64/Word64, words[] composition otherwise.
    if (HEAP_WORDS_LE && singleCapWords()) {
      int len = lengthOwner.inlineLength;
      if (i >= 0 && (long) i + 8 <= len) {
        if ((i & 7) == 0) {
          return words[i >>> 3];
        }
        return load64Heap(words, i);
      }
    }
    // D2b: zero-fence single-capability direct lane (no EPOCH RMWs).
    // Late entrants fall through to the epoch/D2 paths, which own bounds
    // precedence.
    if (zeroFence()) {
      MemorySegment seg = heapViewFast();
      if (seg != null) {
        int len = lengthOwner.inlineLength;
        if (i >= 0 && (long) i + 8 <= len) {
          return (long) VH_I64_PLAIN.get(seg, (long) i);
        }
      }
    }
    // See Note [W43 Int64 Inline Budget]: epoch fallback + locked tail.
    return readInt64Slow(i);
  }

  /**
   * See Note [W43 Int64 Inline Budget]: the epoch fallback lane plus the exact
   * D2 locked tail of {@link #readInt64}, verbatim out of line.
   */
  private long readInt64Slow(int i) {
    // D2a: single 64-bit lane load (any alignment) inside the epoch.
    if (RtsSwitchPoints.isNoPinOrShrink()) {
      int slot = epochSlot();
      EPOCH.getAndIncrement(slot);
      try {
        if (RtsSwitchPoints.isNoPinOrShrink()) {
          MemorySegment fast = heapViewFast();
          if (fast != null) {
            int len = lengthOwner.inlineLength;
            if (i >= 0 && (long) i + 8 <= len) {
              return (long) VH_I64_PLAIN.get(fast, (long) i);
            }
          }
        }
      } finally {
        EPOCH.getAndDecrement(slot);
      }
    }
    synchronized (ensurePin()) {
      bounds(i, 8);
      if (HEAP_WORDS_LE && !usePinViewLocked()) {
        // W8-4: every alignment (including straddling) via heap words.
        return load64Heap(words, i);
      }
      return (long) VH_I64_PLAIN.get(liveSegmentLocked(), (long) i);
    }
  }

  public void writeInt64(int i, long v) {
    // W13-fix: no unenrolled store lane (same defect as writeInt8: late
    // stores vs pin-copy/shrink-zero, straddling words[] RMW tearing between
    // concurrent writers). Every fast store enrolls in the epoch and uses
    // the exact-width 64-bit lane in writeInt64Slow.
    writeInt64Slow(i, v);
  }

  /**
   * See Note [W43 Int64 Inline Budget]: the epoch fallback lane plus the exact
   * D2 locked tail of {@link #writeInt64}, verbatim out of line.
   */
  private void writeInt64Slow(int i, long v) {
    // D2a: single 64-bit lane store (any alignment) inside the epoch.
    if (RtsSwitchPoints.isNoPinOrShrink()) {
      int slot = epochSlot();
      EPOCH.getAndIncrement(slot);
      try {
        if (RtsSwitchPoints.isNoPinOrShrink()) {
          MemorySegment fast = heapViewFast();
          if (fast != null && !frozen) {
            int len = lengthOwner.inlineLength;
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
    synchronized (ensurePin()) {
      mutate();
      bounds(i, 8);
      if (HEAP_WORDS_LE && !usePinViewLocked()) {
        // W8-4: lifted cells live only on sharedPin().nativeOwner, so a null owner
        // proves the intersect scan vacuous. Heap segment serves every alignment.
        if (sharedPin().nativeOwner != null) {
          refuseIfLiftedIntersect("writeInt64", i, 8);
        }
        // word30: aligned full-word lane. bounds(i, 8) above proves
        // i+8 <= logical length <= capacity, so words[i >>> 3] exists and
        // covers exactly [i, i+8) -- the same bytes the aligned segment
        // lane below stores (HEAP_WORDS_LE makes the element's bytes the
        // little-endian lane; the segment aliases this same array).
        // A plain full-element store is not a read-modify-write, so no
        // byte outside [i, i+8) can be clobbered, and under this monitor
        // the store happens-before every later locked access exactly as
        // the segment store did. Unaligned lanes keep the segment store.
        if ((i & 7) == 0) {
          words[i >>> 3] = v;
          return;
        }
        // W13-fix: exact-width 64-bit lane store, never a words[] RMW that
        // could clobber a concurrent fast-path byte in an adjacent word.
        VH_I64_PLAIN.set(heapView(), (long) i, v);
        return;
      }
      refuseIfLiftedIntersect("writeInt64", i, 8);
      VH_I64_PLAIN.set(liveSegmentLocked(), (long) i, v);
    }
  }

  /**
   * 32-bit float scalar load (any alignment; ADR 0022 D1/D2/D2a).
   *
   * <p>Note [W43 Float Inline Budget]: Wave 43 keeps the three hottest
   * zero-volatile/zero-fence lanes inline and delegates the rest verbatim
   * to {@link #readFloatSlow} (the D2a epoch fallback lane plus the exact D2
   * locked tail: same gate order, same {@code synchronized (ensurePin())}
   * monitor, same epoch enter/re-check/drain discipline, same
   * frozen/bounds/lifted precedence, same raw-bit NaN preservation, aligned
   * {@code words[]} lane plus straddling {@code load32Heap} composition
   * preserved), so this accessor sits under HotSpot C2
   * {@code FreqInlineSize} (325 B; was 312 B). General lane dispatch only,
   * no benchmark or symbol special-casing (INV-QUAL-006).
   */
  public float readFloat(int i) {
    // W21-5: unpinned-at-birth zero-volatile lane (0 ldar; see readInt8).
    if (HEAP_WORDS_LE && unpinnedBirthFast()) {
      int len = capacity;
      if (i >= 0 && (long) i + 4 <= len) {
        return Float.intBitsToFloat(load32Heap(words, i));
      }
    }
    // W20-1: single-capability zero-volatile words[] lane (raw bits).
    if (HEAP_WORDS_LE && singleCapWords()) {
      int len = lengthOwner.inlineLength;
      if (i >= 0 && (long) i + 4 <= len) {
        return Float.intBitsToFloat(load32Heap(words, i));
      }
    }
    // D2b: zero-fence single-capability direct lane (no EPOCH RMWs).
    // Late entrants fall through to the epoch/D2 paths, which own bounds
    // precedence.
    if (zeroFence()) {
      MemorySegment seg = heapViewFast();
      if (seg != null) {
        int len = lengthOwner.inlineLength;
        if (i >= 0 && (long) i + 4 <= len) {
          return (float) VH_F32_PLAIN.get(seg, (long) i);
        }
      }
    }
    // See Note [W43 Float Inline Budget]: epoch fallback + locked tail.
    return readFloatSlow(i);
  }

  /**
   * See Note [W43 Float Inline Budget]: the epoch fallback lane plus the exact
   * D2 locked tail of {@link #readFloat}, verbatim out of line.
   */
  private float readFloatSlow(int i) {
    // D2a: single float lane load inside the epoch (raw bits preserved).
    if (RtsSwitchPoints.isNoPinOrShrink()) {
      int slot = epochSlot();
      EPOCH.getAndIncrement(slot);
      try {
        if (RtsSwitchPoints.isNoPinOrShrink()) {
          MemorySegment fast = heapViewFast();
          if (fast != null) {
            int len = lengthOwner.inlineLength;
            if (i >= 0 && (long) i + 4 <= len) {
              return (float) VH_F32_PLAIN.get(fast, (long) i);
            }
          }
        }
      } finally {
        EPOCH.getAndDecrement(slot);
      }
    }
    synchronized (ensurePin()) {
      bounds(i, 4);
      if (HEAP_WORDS_LE && !usePinViewLocked()) {
        // Raw bits: preserves NaN payloads exactly like the LE VarHandle.
        return Float.intBitsToFloat(load32Heap(words, i));
      }
      return (float) VH_F32_PLAIN.get(liveSegmentLocked(), (long) i);
    }
  }

  /**
   * 32-bit float scalar store (any alignment; ADR 0022 D1/D2/D2a).
   *
   * <p>Note [W43 Float Inline Budget]: Wave 43 delegates to
   * {@link #writeFloatSlow} (W13-fix: every fast store enrolls in the striped
   * epoch with an exact-width segment lane; the D2a epoch lane plus the exact D2
   * locked tail: same gate order, same {@code synchronized (ensurePin())}
   * monitor, same epoch enter/re-check/drain discipline, same
   * frozen/bounds/lifted precedence, same raw-bit NaN preservation, aligned
   * {@code words[]} lane plus straddling {@code store32Heap} composition
   * preserved), so this accessor sits under HotSpot C2
   * {@code FreqInlineSize} (325 B; was 383 B). General lane dispatch only,
   * no benchmark or symbol special-casing (INV-QUAL-006).
   */
  public void writeFloat(int i, float v) {
    // W13-fix: no unenrolled store lane (same defect as writeInt8: late
    // stores vs pin-copy/shrink-zero, same-word RMW tearing between
    // concurrent writers; raw bits preserved by the enrolled lane).
    // Every fast store enrolls in the epoch via writeFloatSlow.
    writeFloatSlow(i, v);
  }

  /**
   * See Note [W43 Float Inline Budget]: the epoch fallback lane plus the exact
   * D2 locked tail of {@link #writeFloat}, verbatim out of line.
   */
  private void writeFloatSlow(int i, float v) {
    // D2a: single float lane store inside the epoch (raw bits preserved).
    if (RtsSwitchPoints.isNoPinOrShrink()) {
      int slot = epochSlot();
      EPOCH.getAndIncrement(slot);
      try {
        if (RtsSwitchPoints.isNoPinOrShrink()) {
          MemorySegment fast = heapViewFast();
          if (fast != null && !frozen) {
            int len = lengthOwner.inlineLength;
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
    synchronized (ensurePin()) {
      mutate();
      bounds(i, 4);
      if (HEAP_WORDS_LE && !usePinViewLocked()) {
        // W8-4: lifted cells live only on sharedPin().nativeOwner, so a null owner
        // proves the intersect scan vacuous. Heap segment serves every alignment.
        if (sharedPin().nativeOwner != null) {
          refuseIfLiftedIntersect("writeFloat", i, 4);
        }
        // W13-fix: exact-width float lane store, never a whole-word RMW.
        VH_F32_PLAIN.set(heapView(), (long) i, v);
        return;
      }
      refuseIfLiftedIntersect("writeFloat", i, 4);
      VH_F32_PLAIN.set(liveSegmentLocked(), (long) i, v);
    }
  }

  /**
   * 64-bit float scalar load (any alignment; ADR 0022 D1/D2/D2a).
   *
   * <p>Note [W43 Double Inline Budget]: Wave 43 keeps the three hottest
   * zero-volatile/zero-fence lanes inline and delegates the rest verbatim
   * to {@link #readDoubleSlow} (the D2a epoch fallback lane plus the exact D2
   * locked tail: same gate order, same {@code synchronized (ensurePin())}
   * monitor, same epoch enter/re-check/drain discipline, same
   * frozen/bounds/lifted precedence, same raw-bit NaN preservation, aligned
   * {@code words[]} lane plus straddling {@code load64Heap} composition
   * preserved), so this accessor sits under HotSpot C2
   * {@code FreqInlineSize} (325 B; was 351 B). General lane dispatch only,
   * no benchmark or symbol special-casing (INV-QUAL-006).
   */
  public double readDouble(int i) {
    // W21-5: unpinned-at-birth zero-volatile lane (0 ldar; see readInt8).
    if (HEAP_WORDS_LE && unpinnedBirthFast()) {
      int len = capacity;
      if (i >= 0 && (long) i + 8 <= len) {
        if ((i & 7) == 0) {
          return Double.longBitsToDouble(words[i >>> 3]);
        }
        return Double.longBitsToDouble(load64Heap(words, i));
      }
    }
    // W20-1: single-capability zero-volatile words[] lane (raw bits).
    if (HEAP_WORDS_LE && singleCapWords()) {
      int len = lengthOwner.inlineLength;
      if (i >= 0 && (long) i + 8 <= len) {
        if ((i & 7) == 0) {
          return Double.longBitsToDouble(words[i >>> 3]);
        }
        return Double.longBitsToDouble(load64Heap(words, i));
      }
    }
    // D2b: zero-fence single-capability direct lane (no EPOCH RMWs).
    // Late entrants fall through to the epoch/D2 paths, which own bounds
    // precedence.
    if (zeroFence()) {
      MemorySegment seg = heapViewFast();
      if (seg != null) {
        int len = lengthOwner.inlineLength;
        if (i >= 0 && (long) i + 8 <= len) {
          return (double) VH_F64_PLAIN.get(seg, (long) i);
        }
      }
    }
    // See Note [W43 Double Inline Budget]: epoch fallback + locked tail.
    return readDoubleSlow(i);
  }

  /**
   * See Note [W43 Double Inline Budget]: the epoch fallback lane plus the exact
   * D2 locked tail of {@link #readDouble}, verbatim out of line.
   */
  private double readDoubleSlow(int i) {
    // D2a: single double lane load inside the epoch (raw bits preserved).
    if (RtsSwitchPoints.isNoPinOrShrink()) {
      int slot = epochSlot();
      EPOCH.getAndIncrement(slot);
      try {
        if (RtsSwitchPoints.isNoPinOrShrink()) {
          MemorySegment fast = heapViewFast();
          if (fast != null) {
            int len = lengthOwner.inlineLength;
            if (i >= 0 && (long) i + 8 <= len) {
              return (double) VH_F64_PLAIN.get(fast, (long) i);
            }
          }
        }
      } finally {
        EPOCH.getAndDecrement(slot);
      }
    }
    synchronized (ensurePin()) {
      bounds(i, 8);
      if (HEAP_WORDS_LE && !usePinViewLocked()) {
        // Raw bits: preserves NaN payloads exactly like the LE VarHandle.
        return Double.longBitsToDouble(load64Heap(words, i));
      }
      return (double) VH_F64_PLAIN.get(liveSegmentLocked(), (long) i);
    }
  }

  /**
   * 64-bit float scalar store (any alignment; ADR 0022 D1/D2/D2a).
   *
   * <p>Note [W43 Double Inline Budget]: Wave 43 delegates to
   * {@link #writeDoubleSlow} (W13-fix: every fast store enrolls in the
   * striped epoch with an exact-width segment lane; the D2a epoch lane plus the exact D2
   * locked tail: same gate order, same {@code synchronized (ensurePin())}
   * monitor, same epoch enter/re-check/drain discipline, same
   * frozen/bounds/lifted precedence, same raw-bit NaN preservation, aligned
   * {@code words[]} lane plus straddling {@code store64Heap} composition
   * preserved), so this accessor sits under HotSpot C2
   * {@code FreqInlineSize} (325 B; was 450 B). General lane dispatch only,
   * no benchmark or symbol special-casing (INV-QUAL-006).
   */
  public void writeDouble(int i, double v) {
    // W13-fix: no unenrolled store lane (same defect as writeInt8: late
    // stores vs pin-copy/shrink-zero, straddling words[] RMW tearing between
    // concurrent writers; raw bits preserved by the enrolled lane).
    // Every fast store enrolls in the epoch via writeDoubleSlow.
    writeDoubleSlow(i, v);
  }

  /**
   * See Note [W43 Double Inline Budget]: the epoch fallback lane plus the exact
   * D2 locked tail of {@link #writeDouble}, verbatim out of line.
   */
  private void writeDoubleSlow(int i, double v) {
    // D2a: single double lane store inside the epoch (raw bits preserved).
    if (RtsSwitchPoints.isNoPinOrShrink()) {
      int slot = epochSlot();
      EPOCH.getAndIncrement(slot);
      try {
        if (RtsSwitchPoints.isNoPinOrShrink()) {
          MemorySegment fast = heapViewFast();
          if (fast != null && !frozen) {
            int len = lengthOwner.inlineLength;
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
    synchronized (ensurePin()) {
      mutate();
      bounds(i, 8);
      if (HEAP_WORDS_LE && !usePinViewLocked()) {
        // W8-4: lifted cells live only on sharedPin().nativeOwner, so a null owner
        // proves the intersect scan vacuous. Heap segment serves every alignment.
        if (sharedPin().nativeOwner != null) {
          refuseIfLiftedIntersect("writeDouble", i, 8);
        }
        // W13-fix: exact-width double lane store, never a words[] RMW.
        VH_F64_PLAIN.set(heapView(), (long) i, v);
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
    synchronized (ensurePin()) {
      bounds(i, 4);
      if (usePinViewLocked()) {
        return sharedPin().nativeView.duplicate().order(order).getInt(i);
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
    synchronized (ensurePin()) {
      mutate();
      bounds(i, 4);
      refuseIfLiftedIntersect("writeInt32", i, 4);
      if (usePinViewLocked()) {
        sharedPin().nativeView.duplicate().order(order).putInt(i, v);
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
    synchronized (ensurePin()) {
      bounds(i, 8);
      if (usePinViewLocked()) {
        return sharedPin().nativeView.duplicate().order(order).getLong(i);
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
    synchronized (ensurePin()) {
      mutate();
      bounds(i, 8);
      refuseIfLiftedIntersect("writeInt64", i, 8);
      if (usePinViewLocked()) {
        sharedPin().nativeView.duplicate().order(order).putLong(i, v);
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
    synchronized (ensurePin()) {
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
    synchronized (ensurePin()) {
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
    synchronized (ensurePin()) {
      if (byteOffset > lengthOwner.inlineLength || byteLength > (long) lengthOwner.inlineLength - byteOffset) {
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
    synchronized (ensurePin()) {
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
      if (byteOffset > lengthOwner.inlineLength || byteLength > (long) lengthOwner.inlineLength - byteOffset) {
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
   * Note [Atomic seqlock fast lane]
   * ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
   * Pure word reads ({@link #atomicReadWord}) run one of three lanes. The
   * zero-fence lane ({@code -2L}) is unchanged: under
   * {@link #unpinnedBirthFast()} a single capability thread cannot race a
   * lifecycle transition against its own straight-line op, so the volatile
   * word load runs with zero volatile guard reads and no validation. The
   * seqlock lane (an even {@link #atomicSeq} stamp) covers every other
   * fast read, including multi-capability contention: entry samples the
   * owner's sequence first, then checks bounds (the "data" inside the
   * bracket; pin eligibility rides the sequence parity, so no pin read is
   * owed here), performs exactly one volatile {@code words[]} load, and
   * re-samples. A mismatch means a lifecycle transition ({@link #pin},
   * {@link #shrink}, {@link #resize}, {@link #migrateFromPin}, {@link
   * #unpin}) overlapped, so the read re-reads on the exact D2 locked path,
   * which serializes behind the transition. The locked lane
   * ({@code -1L}) owns frozen, bounds, alignment, and lifted-cell
   * precedence bit-for-bit, so entry never throws and every refusal stays
   * fail-closed and deterministic. Reads are idempotent, so optimistic
   * validation plus a locked re-read is linearizable.
   *
   * <p>Every mutating store and RMW below ({@link #atomicWriteWord},
   * {@link #casWord}, {@link #casInt64}, {@link #fetchAddWord}, {@link
   * #fetchSubWord}, {@link #fetchAndWord}, {@link #fetchOrWord}, {@link
   * #fetchXorWord}, {@link #casInt32Cover}, {@link #caxInt8Cover}, {@link
   * #caxInt16Cover}) NEVER replays after a failed validation: a stale
   * effect cannot be told apart from a preserved effect plus concurrent
   * progress (BA-L6 double-apply), a replayed CAS lies about its witness,
   * and a replayed store reorders acknowledged writes. Mutations run the
   * asymmetric active-op barrier instead: the zero-fence single-capability
   * lane goes straight through (no lifecycle can race it), every other
   * fast mutation enrolls in the striped {@code EPOCH} ({@link
   * #enterAtomicMutFast}/{@link #exitAtomicMutFast}), re-checks the guard
   * inside the enrollment, performs exactly one volatile {@code words[]}
   * RMW, and exits. Lifecycle transitions ({@link #pin}, {@link #shrink},
   * {@link #resize}, the first heap narrow-cover step) invalidate the guard
   * and drain the epoch ({@link #awaitFastQuiescence}) before taking the
   * shared Pin monitor, so no fast mutation lands after the transition it
   * raced. Steady state costs the op itself plus two volatile slot RMWs
   * (zero locked RMWs, zero {@code MutableCallSite} invoker calls), so
   * HotSpot C2 and Graal still compile each op to a single lock-free
   * {@code ldaxr}/{@code stlxr}/{@code casal}/{@code ldaddal} class
   * instruction with zero heap allocation per op.
   *
   * <p>Ordering (INV-RTS-004): both lanes keep the exact volatile
   * VarHandle discipline ({@code getVolatile}, {@code
   * compareAndExchange}, {@code getAndAdd}, never {@code getOpaque} or
   * weak CAS), so the BA-L1/L2/L3/L5 litmus behavior is unchanged.
   * Sequence parity doubles as the read pin-eligibility gate: even means
   * the heap words are canonical (unpinned, or monitor-touched but
   * viewless and ownerless, hence with no lifted cells and no native
   * twin), odd means a transition is in flight or the canonical storage
   * is (or may become) native. Lifecycle brackets run under the shared
   * Pin monitor (transitions on one allocation exclude each other there):
   * {@link #seqBegin} moves an even sequence to odd, {@link #seqEnd}
   * restores the steady-state parity from the live pin state, so viewless
   * lazy pin installs (no storage change) stay silent without breaking
   * the bracket; the odd entry check closes the
   * sample-before-transition race a single pre-bump cannot. The striped
   * {@code EPOCH} and its drain are shared with the scalar lanes: a
   * lifecycle drain retires every in-flight fast mutation from every
   * lane before mutating.
   */
  private static final long ATOMIC_SEQ_LOCKED = -1L;
  private static final long ATOMIC_SEQ_ZERO_FENCE = -2L;

  /**
   * W21-3/W29R seqlock entry for 8-byte word lanes (BA-L1..BA-L8 intact).
   * Returns {@link #ATOMIC_SEQ_ZERO_FENCE} for the zero-fence
   * single-capability direct lane, an even {@link #atomicSeq} stamp for the
   * seqlock lane, or {@link #ATOMIC_SEQ_LOCKED} on any doubt (caller takes
   * the exact D2 locked body). Never throws. Stamps are always even and
   * never collide with the two sentinels (the sequence starts at zero and
   * advances by exactly two per lifecycle transition).
   */
  private long enterAtomicSeq(int i) {
    // Zero-fence leg first (tiny, always inlinable): under
    // unpinnedBirthFast() the pin is provably null and inlineLength
    // provably equals the final capacity, so bound against capacity with
    // zero volatile reads and zero lengthOwner chase.
    if (!HEAP_WORDS_LE || frozen) {
      return ATOMIC_SEQ_LOCKED;
    }
    if (unpinnedBirthFast()) {
      if (i < 0 || (i & 7) != 0 || (long) i + 8L > (long) capacity) {
        return ATOMIC_SEQ_LOCKED;
      }
      return ATOMIC_SEQ_ZERO_FENCE;
    }
    // Seqlock leg: sample the sequence BEFORE the bounds read (classic
    // seqlock bracket; the odd check closes the sample-before-transition
    // race and doubles as the pin-eligibility gate). Two volatile reads,
    // no RMW, no SwitchPoint invoker calls.
    long s0 = lengthOwner.atomicSeq;
    if ((s0 & 1L) != 0L) {
      return ATOMIC_SEQ_LOCKED;
    }
    int len = lengthOwner.inlineLength;
    if (i < 0 || (i & 7) != 0 || (long) i + 8L > (long) len) {
      return ATOMIC_SEQ_LOCKED;
    }
    return s0;
  }

  /**
   * Seqlock validation for a stamp from {@link #enterAtomicSeq}: true when
   * no lifecycle transition overlapped the fast word op. One volatile
   * read. Pin state need neither enter nor re-check: the parity gate
   * already excluded pinned/materialized storage, and every mapping
   * change brackets the sequence.
   */
  private boolean validateAtomicSeq(long stamp) {
    return lengthOwner.atomicSeq == stamp;
  }

  /**
   * Opens a lifecycle bracket. Requires the shared Pin monitor (callers
   * hold it, so transitions on one allocation exclude each other and the
   * plain volatile update below is race-free). Moves an even sequence to
   * odd; an already-odd sequence (nested transition on pinned storage)
   * stays odd.
   */
  private void seqBegin() {
    long s = lengthOwner.atomicSeq;
    if ((s & 1L) == 0L) {
      lengthOwner.atomicSeq = s + 1;
    }
  }

  /**
   * Closes a lifecycle bracket. Requires the shared Pin monitor (same
   * exclusion as {@link #seqBegin}). Advances the sequence by exactly two
   * and sets the low bit from the live pin state: even when the heap words
   * are canonical again, odd while the canonical storage stays native. The
   * +2 advance (never net-zero) keeps every bracket detectable: a fast op
   * bracketing a full transition always observes a changed stamp. Always
   * runs (use {@code try/finally}): a refused transition still reports the
   * truthful steady state instead of wedging every later fast lane.
   */
  private void seqEnd() {
    Pin p = lengthOwner.pin;
    boolean eligible =
        p == null || (!p.pinned && p.nativeView == null && p.nativeOwner == null);
    long s = lengthOwner.atomicSeq;
    lengthOwner.atomicSeq = ((s & ~1L) + 2L) | (eligible ? 0L : 1L);
  }

  /**
   * Mutating-lane entry for 8-byte word stores and RMWs (See Note [Atomic
   * seqlock fast lane]). Returns {@code -2} for the zero-fence
   * single-capability direct lane (no enrollment: no lifecycle can race
   * it), a non-negative striped-epoch slot for the enrolled multi-capability
   * lane, or {@code -1} on any doubt (caller takes the exact D2 locked
   * body, which owns frozen/bounds/alignment/lifted precedence). Never
   * throws. Enrolled callers MUST pair every {@code >= 0} return with
   * {@link #exitAtomicMutFast} (try/finally): lifecycle transitions drain
   * the epoch before mutating, so the slot is the linearizability
   * enrollment, not a validation stamp — there is intentionally no replay
   * after the single volatile op.
   */
  private int enterAtomicMutFast(int i) {
    // Zero-fence leg first (tiny, always inlinable): same gate as the read
    // seqlock entry — unpinned birth plus folded single-capability guard.
    if (!HEAP_WORDS_LE || frozen) {
      return -1;
    }
    if (unpinnedBirthFast()) {
      if (i < 0 || (i & 7) != 0 || (long) i + 8L > (long) capacity) {
        return -1;
      }
      return -2;
    }
    return enterAtomicMutSlow(i);
  }

  /**
   * Cold outline of {@link #enterAtomicMutFast}: the volatile
   * {@code inlineLength} bound check, pin-chase gate, and multi-capability
   * {@code EPOCH} enrollment leg. Kept out of line so the hot entry above
   * stays tiny and C2-inlinable at every mutation call site.
   */
  private int enterAtomicMutSlow(int i) {
    int len = lengthOwner.inlineLength;
    if (i < 0 || (i & 7) != 0 || (long) i + 8L > (long) len) {
      return -1;
    }
    if (lengthOwner.pin != null || !RtsSwitchPoints.isNoPinOrShrink()) {
      return -1;
    }
    int slot = epochSlot();
    EPOCH.getAndIncrement(slot);
    if (!RtsSwitchPoints.isNoPinOrShrink() || lengthOwner.pin != null || frozen) {
      EPOCH.getAndDecrement(slot);
      return -1;
    }
    int cur = lengthOwner.inlineLength;
    if (i < 0 || (i & 7) != 0 || (long) i + 8L > (long) cur) {
      EPOCH.getAndDecrement(slot);
      return -1;
    }
    return slot;
  }

  /** Exits a lane entered via {@link #enterAtomicMutFast}. */
  private static void exitAtomicMutFast(int slot) {
    if (slot >= 0) {
      EPOCH.getAndDecrement(slot);
    }
  }

  /**
   * Cold outline of the enrolled narrow-cover entry: volatile {@code
   * inlineLength} bound checks (lane width plus the 8-byte word cover),
   * pin-chase gate, and multi-capability {@code EPOCH} enrollment with a
   * re-checked bound inside the enrollment. Returns the slot, or {@code
   * -1} on any doubt (caller throws {@link CoverDoubt}). Shared by {@link
   * #caxInt8Cover} and {@link #caxInt16Cover} so both stay under the C2
   * {@code FreqInlineSize} budget.
   */
  private int enterAtomicCoverSlow(int o, int laneWidth, int cover) {
    int len = lengthOwner.inlineLength;
    if (o < 0 || (long) o + (long) laneWidth > (long) len) {
      return -1;
    }
    if ((long) cover + 8L > (long) len) {
      // Tail partial word: the padded-envelope path owns the padding.
      return -1;
    }
    if (lengthOwner.pin != null || !RtsSwitchPoints.isNoPinOrShrink()) {
      return -1;
    }
    int slot = epochSlot();
    EPOCH.getAndIncrement(slot);
    if (!RtsSwitchPoints.isNoPinOrShrink() || lengthOwner.pin != null || frozen) {
      EPOCH.getAndDecrement(slot);
      return -1;
    }
    int cur = lengthOwner.inlineLength;
    if (o < 0 || (long) o + (long) laneWidth > (long) cur
        || (long) cover + 8L > (long) cur) {
      EPOCH.getAndDecrement(slot);
      return -1;
    }
    return slot;
  }

  /**
   * W29R reflection-compatible entry probe (see
   * Wave29RByteArrayFastLanesCheck): {@code -2} for the zero-fence lane,
   * {@code -1} whenever the exact locked body decides (including the
   * multi-capability seqlock lane, which has no small-int ticket). Never
   * throws; production word lanes call {@link #enterAtomicSeq} directly.
   */
  private int enterAtomicWordsFast(int i) {
    long e = enterAtomicSeq(i);
    return e == ATOMIC_SEQ_ZERO_FENCE ? -2 : -1;
  }

  /**
   * Volatile word read. Refuses frozen arrays (native takes {@code
   * MutableByteArray#}; frozen reachability is aliasing only).
   */
  public long atomicReadWord(int i) {
    // See Note [Atomic seqlock fast lane].
    long e = enterAtomicSeq(i);
    if (e == ATOMIC_SEQ_LOCKED) {
      return atomicReadWordLocked(i);
    }
    long v = (long) VH_WORDS_ATOMIC.getVolatile(words, i >>> 3);
    if (e == ATOMIC_SEQ_ZERO_FENCE || validateAtomicSeq(e)) {
      return v;
    }
    return atomicReadWordLocked(i);
  }

  /** Exact D2 locked body of {@link #atomicReadWord} (cold outline). */
  private long atomicReadWordLocked(int i) {
    synchronized (ensurePin()) {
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
    // See Note [Atomic seqlock fast lane]: mutations never replay — the
    // epoch enrollment is the linearizability point (no validation stamp).
    int fast = enterAtomicMutFast(i);
    if (fast != -1) {
      try {
        VH_WORDS_ATOMIC.setVolatile(words, i >>> 3, v);
        return;
      } finally {
        exitAtomicMutFast(fast);
      }
    }
    atomicWriteWordLocked(i, v);
  }

  /** Exact D2 locked body of {@link #atomicWriteWord} (cold outline). */
  private void atomicWriteWordLocked(int i, long v) {
    synchronized (ensurePin()) {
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
    // See Note [Atomic seqlock fast lane]: never replay — the witness
    // belongs to exactly one volatile CX.
    int fast = enterAtomicMutFast(i);
    if (fast != -1) {
      try {
        return (long) VH_WORDS_ATOMIC.compareAndExchange(words, i >>> 3, expected, desired);
      } finally {
        exitAtomicMutFast(fast);
      }
    }
    return casWordLocked(i, expected, desired);
  }

  /** Exact D2 locked body of {@link #casWord} (cold outline). */
  private long casWordLocked(int i, long expected, long desired) {
    synchronized (ensurePin()) {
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
    synchronized (ensurePin()) {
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

  /**
   * Control signal for the single-guard int32 cover (See Note [Single-guard
   * int32 cover]): the cover takes the exact locked path. A stateless
   * singleton with no stack trace; thrown only on doubt, never on a decided
   * lane outcome, so catching it never masks a real refusal (the exact path
   * reproduces every precise fault).
   */
  static final class CoverDoubt extends RuntimeException {
    @java.io.Serial
    private static final long serialVersionUID = 1L;

    private static final CoverDoubt INSTANCE = new CoverDoubt();

    private CoverDoubt() {
      super(null, null, false, false);
    }
  }

  /**
   * Note [Single-guard int32 cover]
   *
   * <p>Monitor-free 32-bit CAS cover with ONE fast-guard entry for the whole
   * spin loop. The legacy shape paid two full lane traversals per spin (one
   * {@code atomicReadWord} plus one {@code casWord}, each with its own
   * virtual dispatch, fast-guard entry/exit, bounds, and alignment checks);
   * under high-half contention every spin re-validated what the previous
   * spin already proved. This helper enrolls in the striped {@code EPOCH}
   * once for the aligned 64-bit cover word (See Note [Atomic seqlock fast
   * lane]: mutations never replay) and spins on the raw volatile word
   * VarHandle, preserving the exact legacy outcomes: a lane mismatch
   * returns the current lane witness without storing (sign-extended), a
   * winning cover CAS is the lane's linearization point (neighbors preserved
   * bit-for-bit), and any doubt throws {@link CoverDoubt} so the caller
   * falls back to the exact locked path, which owns frozen, bounds,
   * alignment, and lifted-cell precedence and reproduces every precise
   * fault.
   *
   * <p>Cover-span refusals (a sub-word array whose 8-byte cover overhangs
   * the capacity, a frozen array, a pinned array, a big-endian host) fail
   * the single entry exactly like the legacy first traversal did, so the
   * fallback observes identical inputs. Mid-cover invalidation exits within
   * one spin: the zero-fence lane ({@code -2}) re-checks the folded
   * single-capability plus no-pin-or-shrink lifeline every spin (zero
   * volatile traffic while valid, so no thread can spin on after the
   * mutation it guards against), while the enrolled lane ({@code >= 0})
   * holds its striped epoch slot across the bounded spins, so a racing
   * lifecycle transition drains only after the cover exits. The spin bound
   * is the caller's (the legacy {@code CAS_INT32_COVER_SPIN} shape), so
   * lock-freedom is unchanged.
   *
   * <p>INV-RTS-004: the cover uses the same volatile word VarHandles as the
   * word lanes (the same linearization points as two traversals, minus the
   * re-validation). Coherence with borrowed {@code Addr} atomics holds for
   * the same reason the word lanes hold: the monitor-free cover applies
   * only when no native view exists (fast guard implies {@code pin} is
   * null), and any pinned or aliased cell runs the exact gated path here
   * or inside the cover word ops.
   *
   * @return the sign-extended lane witness (match-win or mismatch).
   * @throws CoverDoubt on any doubt (guard, span, frozen, invalidation).
   */
  long casInt32Cover(int o, int expected, int desired, int spins) {
    int w = o & ~7;
    int shift = (o & 7) * 8;
    // See Note [Atomic seqlock fast lane]: one epoch enrollment for the
    // whole spin loop (the legacy shape); the enrolled slot drains behind
    // any racing lifecycle transition, so decided returns need no repair.
    int fast = enterAtomicMutFast(w);
    if (fast == -1) {
      throw CoverDoubt.INSTANCE;
    }
    try {
      long mask = 0xFFFFFFFFL << shift;
      long insert = ((long) desired & 0xFFFFFFFFL) << shift;
      for (int attempt = 0; ; attempt++) {
        // Per-spin lifeline on the zero-fence lane only: the enrolled lane
        // holds its epoch slot across the bounded spins (a racing lifecycle
        // transition drains after the exit), while the unenrolled lane must
        // observe a mid-cover single-capability loss within one spin.
        if (fast == -2 && !unpinnedBirthFast()) {
          throw CoverDoubt.INSTANCE;
        }
        long cur64 = (long) VH_WORDS_ATOMIC.getVolatile(words, w >>> 3);
        int cur32 = (int) (cur64 >>> shift);
        if (cur32 != expected) {
          return cur32;
        }
        long next64 = (cur64 & ~mask) | insert;
        if ((long) VH_WORDS_ATOMIC.compareAndExchange(words, w >>> 3, cur64, next64)
            == cur64) {
          return expected;
        }
        if (attempt >= spins) {
          break;
        }
      }
    } finally {
      exitAtomicMutFast(fast);
    }
    throw CoverDoubt.INSTANCE;
  }

  /** 64-bit compare-and-exchange. */
  public long casInt64(int i, long expected, long desired) {
    // See Note [Atomic seqlock fast lane]: same no-replay protocol as casWord.
    int fast = enterAtomicMutFast(i);
    if (fast != -1) {
      try {
        return (long) VH_WORDS_ATOMIC.compareAndExchange(words, i >>> 3, expected, desired);
      } finally {
        exitAtomicMutFast(fast);
      }
    }
    return casInt64Locked(i, expected, desired);
  }

  /** Exact D2 locked body of {@link #casInt64} (cold outline). */
  private long casInt64Locked(int i, long expected, long desired) {
    synchronized (ensurePin()) {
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
    // See Note [Atomic seqlock fast lane]: enrolled epoch lane, never a
    // replay — the single volatile getAndAdd is the linearization point.
    int fast = enterAtomicMutFast(i);
    if (fast != -1) {
      try {
        return (long) VH_WORDS_ATOMIC.getAndAdd(words, i >>> 3, operand);
      } finally {
        exitAtomicMutFast(fast);
      }
    }
    return fetchAddWordLocked(i, operand);
  }

  /** Exact D2 locked body of {@link #fetchAddWord} (cold outline). */
  private long fetchAddWordLocked(int i, long operand) {
    synchronized (ensurePin()) {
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
    // See Note [Atomic seqlock fast lane]: enrolled epoch lane, as above.
    int fast = enterAtomicMutFast(i);
    if (fast != -1) {
      try {
        return (long) VH_WORDS_ATOMIC.getAndAdd(words, i >>> 3, -operand);
      } finally {
        exitAtomicMutFast(fast);
      }
    }
    return fetchSubWordLocked(i, operand);
  }

  /** Exact D2 locked body of {@link #fetchSubWord} (cold outline). */
  private long fetchSubWordLocked(int i, long operand) {
    synchronized (ensurePin()) {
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
    // See Note [Atomic seqlock fast lane]: enrolled epoch lane, as above.
    int fast = enterAtomicMutFast(i);
    if (fast != -1) {
      try {
        return (long) VH_WORDS_ATOMIC.getAndBitwiseAnd(words, i >>> 3, operand);
      } finally {
        exitAtomicMutFast(fast);
      }
    }
    return fetchAndWordLocked(i, operand);
  }

  /** Exact D2 locked body of {@link #fetchAndWord} (cold outline). */
  private long fetchAndWordLocked(int i, long operand) {
    synchronized (ensurePin()) {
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
    // See Note [Atomic seqlock fast lane]: enrolled epoch lane, as above.
    int fast = enterAtomicMutFast(i);
    if (fast != -1) {
      try {
        return (long) VH_WORDS_ATOMIC.getAndBitwiseOr(words, i >>> 3, operand);
      } finally {
        exitAtomicMutFast(fast);
      }
    }
    return fetchOrWordLocked(i, operand);
  }

  /** Exact D2 locked body of {@link #fetchOrWord} (cold outline). */
  private long fetchOrWordLocked(int i, long operand) {
    synchronized (ensurePin()) {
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
    // See Note [Atomic seqlock fast lane]: enrolled epoch lane, as above.
    int fast = enterAtomicMutFast(i);
    if (fast != -1) {
      try {
        return (long) VH_WORDS_ATOMIC.getAndBitwiseXor(words, i >>> 3, operand);
      } finally {
        exitAtomicMutFast(fast);
      }
    }
    return fetchXorWordLocked(i, operand);
  }

  /** Exact D2 locked body of {@link #fetchXorWord} (cold outline). */
  private long fetchXorWordLocked(int i, long operand) {
    synchronized (ensurePin()) {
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

  /**
   * Atomic fetch-and-NAND ({@code new = ~(old & operand)}); returns the old
   * value. No single-instruction VarHandle NAND exists, so this loops on
   * {@link #casWord}: each attempt recomputes from a fresh {@link
   * #atomicReadWord} witness and linearizes at the winning CX (lock-free:
   * an attempt fails only when a concurrent store changes the cell).
   * Bounds/frozen/lifted refusals are inherited from both legs.
   */
  public long fetchNandWord(int i, long operand) {
    for (;;) {
      long old = atomicReadWord(i);
      if (casWord(i, old, ~(old & operand)) == old) {
        return old;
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
    Pin p0 = lengthOwner.pin;
    if (!frozen && (p0 == null || !p0.pinned) && RtsSwitchPoints.isNoPinOrShrink()) {
      RtsSwitchPoints.invalidateNoPinOrShrink();
      awaitFastQuiescence();
    }
    synchronized (ensurePin()) {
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
    Pin p0 = lengthOwner.pin;
    if (!frozen && (p0 == null || !p0.pinned) && RtsSwitchPoints.isNoPinOrShrink()) {
      RtsSwitchPoints.invalidateNoPinOrShrink();
      awaitFastQuiescence();
    }
    synchronized (ensurePin()) {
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
   * Lock-free 8-bit CAS cover over the containing 64-bit word. See Note
   * [Atomic seqlock fast lane]. Returns the lane witness ({@code expected}
   * on a winning CAS, the current lane value otherwise, low 8 bits); throws
   * {@link CoverDoubt} on any doubt (live no-pin-or-shrink speculation for
   * the B4 first-step transition, frozen, out-of-logical lane, tail
   * partial word, pinned/materialized storage, mid-cover lifecycle
   * transition, or exhausted neighbor-contention spins), so the caller
   * falls back to the exact {@link #caxInt8} step, which owns every precise
   * fault and serializes contention under the monitor. Neighbor and padding
   * bits are preserved bit-for-bit by the word RMW; the lane index mirrors
   * {@link #caxInt8} exactly.
   */
  int caxInt8Cover(int o, int expected, int desired) {
    // ADR 0022 D2a (B4): a live SP_NO_PIN_OR_SHRINK means the one-time
    // invalidateNoPinOrShrink + awaitFastQuiescence transition has not run
    // yet, so refuse the lock-free cover and let the very first heap
    // narrow CAS fall through to caxInt8 exactly once.
    if (RtsSwitchPoints.isNoPinOrShrink()) {
      throw CoverDoubt.INSTANCE;
    }
    // See Note [Atomic seqlock fast lane]: mutations never replay — the
    // enrolled epoch slot (not a validation stamp) is the linearizability
    // enrollment for the whole bounded spin.
    if (!HEAP_WORDS_LE || frozen) {
      throw CoverDoubt.INSTANCE;
    }
    int cover = o & ~3;
    int w8 = cover & ~7;
    int fast;
    if (unpinnedBirthFast()) {
      if (o < 0 || (long) o + 1L > (long) capacity) {
        throw CoverDoubt.INSTANCE;
      }
      if ((long) cover + 8L > (long) capacity) {
        // Tail partial word: the padded-envelope path owns the padding.
        throw CoverDoubt.INSTANCE;
      }
      fast = -2;
    } else {
      fast = enterAtomicCoverSlow(o, 1, cover);
      if (fast == -1) {
        throw CoverDoubt.INSTANCE;
      }
    }
    try {
      int wordShift = (o & 7) * 8;
      long laneMask = 0xFFL << wordShift;
      int e = expected & 0xFF;
      int d = desired & 0xFF;
      for (int attempt = 0; attempt < 8; attempt++) {
        if (fast == -2 && !unpinnedBirthFast()) {
          throw CoverDoubt.INSTANCE;
        }
        long cur64 = (long) VH_WORDS_ATOMIC.getVolatile(words, w8 >>> 3);
        int lane = (int) ((cur64 >>> wordShift) & 0xFFL);
        if (lane != e) {
          return lane;
        }
        long next64 = (cur64 & ~laneMask) | ((long) d << wordShift);
        if ((long) VH_WORDS_ATOMIC.compareAndExchange(words, w8 >>> 3, cur64, next64)
            == cur64) {
          return e;
        }
      }
    } finally {
      exitAtomicMutFast(fast);
    }
    throw CoverDoubt.INSTANCE;
  }

  /**
   * Lock-free 16-bit CAS cover over the containing 64-bit word. See Note
   * [Atomic seqlock fast lane]. Returns the lane witness ({@code expected}
   * on a winning CAS, the current lane value otherwise, low 16 bits);
   * throws {@link CoverDoubt} exactly like {@link #caxInt8Cover}, falling
   * back to the exact {@link #caxInt16} step. The lane index mirrors {@link
   * #caxInt16} exactly ({@code o} is even by construction).
   */
  int caxInt16Cover(int o, int expected, int desired) {
    // ADR 0022 D2a (B4): a live SP_NO_PIN_OR_SHRINK means the one-time
    // invalidateNoPinOrShrink + awaitFastQuiescence transition has not run
    // yet, so refuse the lock-free cover and let the very first heap
    // narrow CAS fall through to caxInt16 exactly once.
    if (RtsSwitchPoints.isNoPinOrShrink()) {
      throw CoverDoubt.INSTANCE;
    }
    // See Note [Atomic seqlock fast lane]: mutations never replay — the
    // enrolled epoch slot (not a validation stamp) is the linearizability
    // enrollment for the whole bounded spin.
    if (!HEAP_WORDS_LE || frozen) {
      throw CoverDoubt.INSTANCE;
    }
    int cover = o & ~3;
    int w8 = cover & ~7;
    int fast;
    if (unpinnedBirthFast()) {
      if (o < 0 || (long) o + 2L > (long) capacity) {
        throw CoverDoubt.INSTANCE;
      }
      if ((long) cover + 8L > (long) capacity) {
        // Tail partial word: the padded-envelope path owns the padding.
        throw CoverDoubt.INSTANCE;
      }
      fast = -2;
    } else {
      fast = enterAtomicCoverSlow(o, 2, cover);
      if (fast == -1) {
        throw CoverDoubt.INSTANCE;
      }
    }
    try {
      int wordShift = (o & 7) * 8;
      long laneMask = 0xFFFFL << wordShift;
      int e = expected & 0xFFFF;
      int d = desired & 0xFFFF;
      for (int attempt = 0; attempt < 8; attempt++) {
        if (fast == -2 && !unpinnedBirthFast()) {
          throw CoverDoubt.INSTANCE;
        }
        long cur64 = (long) VH_WORDS_ATOMIC.getVolatile(words, w8 >>> 3);
        int lane = (int) ((cur64 >>> wordShift) & 0xFFFFL);
        if (lane != e) {
          return lane;
        }
        long next64 = (cur64 & ~laneMask) | ((long) d << wordShift);
        if ((long) VH_WORDS_ATOMIC.compareAndExchange(words, w8 >>> 3, cur64, next64)
            == cur64) {
          return e;
        }
      }
    } finally {
      exitAtomicMutFast(fast);
    }
    throw CoverDoubt.INSTANCE;
  }

  /**
   * R-11: refuse sizes above the current logical length (no resurrect); zero
   * the dropped tail through capacity.
   */
  public void shrink(int newLogical) {
    // D2b pinned-at-birth isolation: an array allocated already pinned
    // (newPinned/newAlignedPinned, e.g. ByteString.createAndTrim) never
    // entered the unpinned heapSeg fast path, so while it is still pinned no
    // fast store can reference its segments: mutate under the monitor with
    // no JVM-wide invalidation and no epoch drain. Unpinned arrays (and
    // unpinned-after-unpin arrays) keep the D2a (B3) end-speculation drain:
    // end speculation and drain in-epoch fast stores before the Pin is
    // taken, so no fast store can land after the tail is zeroed
    // (SwitchPoint.invalidateAll alone does not retire in-flight
    // straight-line stores; the epoch wait does).
    Pin p0 = lengthOwner.pin;
    if (p0 != null && p0.pinnedAtBirth && p0.pinned) {
      synchronized (ensurePin()) {
        seqBegin(); // See Note [Atomic seqlock fast lane].
        try {
          shrinkLocked(newLogical);
        } finally {
          seqEnd();
        }
      }
      return;
    }
    RtsSwitchPoints.invalidateNoPinOrShrink();
    awaitFastQuiescence();
    synchronized (ensurePin()) {
      seqBegin(); // See Note [Atomic seqlock fast lane].
      try {
        shrinkLocked(newLogical);
      } finally {
        seqEnd();
      }
    }
  }

  /**
   * Note [Shrink tail zero without segment materialization]: a shrink tail
   * on an array whose heap segment was never materialized (both {@code
   * heapEnvelope} and {@code heapView} still null, e.g. a {@link
   * #wrapWords} bignum trim) pays a first {@code MemorySegment.ofArray} plus
   * slice wrapper per short-lived instance only to zero bytes through the
   * segment. When additionally no pin view is live ({@code
   * !usePinViewLocked()}) the {@code words[]} array is canonical, so on a
   * little-endian host the same bytes can be zeroed directly in {@code
   * words[]} under the caller's existing Pin monitor / seq bracket (see
   * {@link #shrink(int)} / {@link #resize(int)}: epoch drained before the
   * monitor is taken, so no fast store can land after the zero). Any doubt
   * -- segment already exposed, pin view live, non-LE host -- falls back to
   * the general segment fill plus native-view zero, unchanged. Bytes at or
   * above {@code capacity} (the preserved padding in the final partial
   * word) are never touched. Requires the shared Pin monitor.
   */
  private void zeroShrinkTailLocked(int newLogical) {
    if (newLogical >= capacity) {
      return;
    }
    if (HEAP_WORDS_LE && heapView == null && heapEnvelope == null
        && !usePinViewLocked()) {
      zeroWordsRangeLocked(newLogical, capacity);
      return;
    }
    heapView().asSlice(newLogical, capacity - newLogical).fill((byte) 0);
    if (usePinViewLocked()) {
      int end = Math.min(sharedPin().nativeView.capacity(), sharedPin().nativeView.limit());
      for (int i = newLogical; i < end; i++) {
        sharedPin().nativeView.put(i, (byte) 0);
      }
    }
  }

  /**
   * Zeroes {@code words[]} bytes {@code [from, to)} in place (little-endian
   * bit lanes, matching {@link #HEAP_WORDS_LE}). Whole words strictly inside
   * the range are stored as zero; the at most two partial edge words are
   * masked byte-exactly, preserving bytes outside {@code [from, to)} --
   * including padding bytes at or above {@code capacity} in the final
   * partial word. Requires the shared Pin monitor and {@code !usePinViewLocked()}.
   *
   * <p>Note [Shrink tail word mask overflow]: the final word of a capacity
   * in {@code [2147483641, Integer.MAX_VALUE]} starts at or above
   * {@code Integer.MAX_VALUE - 7}, so an {@code int} {@code wordStart + 8}
   * wraps negative -- spuriously satisfying a {@code <= to} whole-word
   * guard (zeroing the padding lane) and collapsing the partial-word
   * {@code hi} bound below {@code lo} (silently clearing nothing). All
   * endpoint arithmetic therefore goes through {@link
   * #shrinkTailWordZeroMask} in {@code long}.
   */
  private void zeroWordsRangeLocked(int from, int to) {
    int firstWord = from >>> 3;
    int lastWord = (to - 1) >>> 3;
    for (int wi = firstWord; wi <= lastWord; wi++) {
      long zeroMask = shrinkTailWordZeroMask(from, to, wi);
      if (zeroMask == -1L) {
        words[wi] = 0L;
      } else if (zeroMask != 0L) {
        words[wi] &= ~zeroMask;
      }
    }
  }

  /**
   * Bytes of word {@code wordIndex} lying in {@code [from, to)} as a
   * little-endian {@code long} clear mask ({@code -1L} for a whole word,
   * {@code 0L} for a disjoint word). Endpoints are computed in {@code
   * long} so capacities near {@code Integer.MAX_VALUE} cannot wrap (see
   * Note [Shrink tail word mask overflow]). Pure and package-private so
   * the high-range boundary can be regression-tested arithmetically
   * without allocating a near-2GiB array.
   *
   * @throws IllegalArgumentException if {@code from < 0}, {@code to < from},
   *     or {@code wordIndex < 0}
   */
  static long shrinkTailWordZeroMask(int from, int to, int wordIndex) {
    if (from < 0 || to < from || wordIndex < 0) {
      throw new IllegalArgumentException(
          "shrinkTailWordZeroMask from=" + from + " to=" + to + " wordIndex=" + wordIndex);
    }
    long wordStart = ((long) wordIndex) << 3;
    long lo = Math.max((long) from, wordStart);
    long hi = Math.min((long) to, wordStart + 8L);
    if (hi <= lo) {
      return 0L;
    }
    int loOff = (int) (lo - wordStart);
    int hiOff = (int) (hi - wordStart);
    long mask = -1L >>> ((8 - hiOff) << 3);
    return mask & (-1L << (loOff << 3));
  }

  private void shrinkLocked(int newLogical) {
    mutate();
    refuseIfLiftedCells("shrinkByteArray#");
    if (newLogical < 0 || newLogical > lengthOwner.inlineLength) {
      throw coldShrink(newLogical, lengthOwner.inlineLength);
    }
    // See Note [Shrink tail zero without segment materialization].
    zeroShrinkTailLocked(newLogical);
    lengthOwner.inlineLength = newLogical;
  }

  /**
   * GHC {@code resizeMutableByteArray#}: grow may allocate a fresh array;
   * shrink of logical size may reuse this object.
   */
  public ByteArray resize(int newLogical) {
    // D2b pinned-at-birth isolation (same argument as shrink(int)): a still-
    // pinned pinned-at-birth array never served fast ops on its segments, so
    // the in-place length/view mutation runs straight under the monitor.
    Pin p0 = lengthOwner.pin;
    if (p0 != null && p0.pinnedAtBirth && p0.pinned) {
      synchronized (ensurePin()) {
        seqBegin(); // See Note [Atomic seqlock fast lane].
        try {
          return resizeLocked(newLogical);
        } finally {
          seqEnd();
        }
      }
    }
    // D2a: resizeLocked carries the same shrinkLocked-equivalent zeroing and
    // logical-length mutation on its in-place path (plus a native-view
    // capacity change while pinned), so it ends speculation and drains the
    // epoch exactly like shrink(int) before the Pin is taken.
    RtsSwitchPoints.invalidateNoPinOrShrink();
    awaitFastQuiescence();
    synchronized (ensurePin()) {
      seqBegin(); // See Note [Atomic seqlock fast lane].
      try {
        return resizeLocked(newLogical);
      } finally {
        seqEnd();
      }
    }
  }

  // See Note [B3 Gc Memory Inline Budget]: cold negative-size refusal
  // for the in-place resize lane; the hot grow/shrink body carries no
  // invokedynamic string concatenation.
  private static IndexOutOfBoundsException coldResize(int newLogical) {
    return new IndexOutOfBoundsException("resize " + newLogical);
  }

  private ByteArray resizeLocked(int newLogical) {
    mutate();
    refuseIfLiftedCells("resizeMutableByteArray#");
    if (newLogical < 0) {
      throw coldResize(newLogical);
    }
    if (newLogical <= capacity) {
      if (newLogical < lengthOwner.inlineLength) {
        // See Note [Shrink tail zero without segment materialization].
        zeroShrinkTailLocked(newLogical);
      }
      // TB-3: pin() sized the native view to the (possibly shrunk) logical
      // length; in-place grow must enlarge capacity/limit or absolute R/W
      // and a later pin() throw.
      if (usePinViewLocked()) {
        ensureNativeViewCapacity(newLogical);
      }
      lengthOwner.inlineLength = newLogical;
      return this;
    }
    // GHC permits resize to return a fresh unpinned array when growth cannot
    // happen in place. Keep this fresh-allocation path at the ordinary
    // minimum alignment; only replacement of the same live pinned view
    // retains the requested alignment.
    ByteArray grown = new ByteArray(newLogical, sharedPin().pinned);
    copyBytesLocked(this, 0, grown, 0, lengthOwner.inlineLength);
    grown.lengthOwner.inlineLength = newLogical;
    return grown;
  }

  /**
   * Range fill ({@code setByteArray#} seam): {@code len} bytes at {@code
   * [offset, offset + len)} become {@code value}. Out-of-logical ranges
   * throw exactly like the other range-checked ops; frozen destinations
   * refuse on every tier; lifted-cell intersections refuse on the exact D2
   * tail. Three tiers: W20-1 single-capability {@code words[]} fill, the
   * D2b zero-fence direct slice fill, the D2a epoch-guarded slice fill
   * under {@code -N > 1}, and the exact D2 locked fill otherwise.
   *
   * <p>Note [W43 SetRange Inline Budget]: Wave 43 delegates to
   * {@link #setRangeSlow} (W13-fix: every fill enrolls in the striped epoch;
   * the D2a epoch-guarded slice-fill lane plus the
   * exact D2 locked tail: same gate order, same {@code synchronized
   * (ensurePin())} monitor, same epoch enter/re-check/drain discipline, same
   * bounds-throw precedence, same frozen/lifted refusal order), so this
   * accessor sits under HotSpot C2 {@code FreqInlineSize} (325 B; was 438 B).
   * General lane dispatch only, no benchmark or symbol special-casing
   * (INV-QUAL-006).
   */
  public void setRange(int offset, int len, byte value) {
    // W13-fix: no unenrolled fill lane. The retired words[] fill tore
    // against concurrent same-word stores, and the retired zero-fence slice
    // fill could land after a concurrent shrink-zero. Every fill enrolls in
    // the epoch via setRangeSlow (same gate order, bounds, frozen/lifted
    // precedence).
    setRangeSlow(offset, len, value);
  }

  /**
   * See Note [W43 SetRange Inline Budget]: the epoch-guarded slice-fill lane plus the exact
   * D2 locked tail of {@link #setRange}, verbatim out of line.
   */
  private void setRangeSlow(int offset, int len, byte value) {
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
            int cur = lengthOwner.inlineLength;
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
    synchronized (ensurePin()) {
      mutate();
      bounds(offset, len == 0 ? 0 : 1);
      if (len < 0 || offset > lengthOwner.inlineLength - len) {
        throw coldSetRange(offset, len);
      }
      refuseIfLiftedIntersect("setByteArray#", offset, len);
      // W4-3: one vectorized slice fill on the live segment (heap or pinned).
      if (len > 0) {
        liveSegmentLocked().asSlice(offset, len).fill(value);
      }
    }
  }

  /**
   * Byte search ({@code scanByte} / {@code elemIndex} seam): offset of the
   * first {@code needle} byte in {@code [off, off + len)}, or {@code -1}
   * when absent. Out-of-logical ranges throw exactly like the other
   * range-checked ops; frozen sources read identically (no mutation, so no
   * refusal); overlapping lifted-cell bytes read as stored bytes, matching
   * the scalar readers. Three tiers: D2b zero-fence SWAR scan under {@code
   * SP_SINGLE_CAPABILITY && SP_NO_PIN_OR_SHRINK}, the D2a epoch-guarded SWAR
   * scan under {@code -N > 1}, and the exact D2 locked scan otherwise. Pure
   * stock JDK 25 (no Vector API): 64-bit unaligned little-endian SWAR at 8
   * bytes per cycle plus a scalar tail.
   *
   * <p>Note [W43 ElemIndex Inline Budget]: Wave 43 keeps the two hottest
   * zero-volatile/zero-fence SWAR lanes inline and delegates the rest verbatim
   * to {@link #elemIndexSlow} (the D2a epoch-guarded SWAR lane plus the exact D2
   * locked tail: same gate order, same {@code synchronized (ensurePin())}
   * monitor, same epoch enter/re-check/drain discipline, same bounds-throw
   * precedence, frozen sources reading identically on every tier), so this
   * accessor sits under HotSpot C2 {@code FreqInlineSize} (325 B; was 331 B).
   * General lane dispatch only, no benchmark or symbol special-casing
   * (INV-QUAL-006).
   */
  public int elemIndex(int off, int len, byte needle) {
    // W20-1: single-capability zero-volatile words[] SWAR (no heapView, no FFM).
    // W31: large slices route through the dual-mode SimdVectorOps byte scan
    // (explicit Vector API when the incubator module is present, C2
    // SuperWord-shaped scalar otherwise); bounds precedence is unchanged
    // (the range check below runs before either scan reads a word).
    if (HEAP_WORDS_LE && singleCapWords()) {
      int cur = lengthOwner.inlineLength;
      if (off >= 0 && len >= 0 && (long) off + len <= cur) {
        if (len >= SimdVectorOps.VECTOR_THRESHOLD_BYTES) {
          // SimdVectorOps returns the absolute byte index; every other
          // tier here (scanSwarWords/scanSwar) returns the offset relative
          // to off, so translate to keep the convention exact across the
          // threshold boundary.
          int hit = SimdVectorOps.indexOfByte(words, off, len, needle);
          return hit < 0 ? -1 : hit - off;
        }
        return scanSwarWords(words, off, len, needle);
      }
    }
    // Reads serve frozen sources identically on every tier (no mutation).
    if (zeroFence()) {
      MemorySegment seg = heapViewFast();
      if (seg != null) {
        int cur = lengthOwner.inlineLength;
        if (off >= 0 && len >= 0 && (long) off + len <= cur) {
          return scanSwar(seg, off, len, needle);
        }
      }
    }
    // See Note [W43 ElemIndex Inline Budget]: epoch fallback + locked tail.
    return elemIndexSlow(off, len, needle);
  }

  /**
   * See Note [W43 ElemIndex Inline Budget]: the epoch-guarded SWAR lane plus the exact
   * D2 locked tail of {@link #elemIndex}, verbatim out of line.
   */
  private int elemIndexSlow(int off, int len, byte needle) {
    if (RtsSwitchPoints.isNoPinOrShrink()) {
      int slot = epochSlot();
      EPOCH.getAndIncrement(slot);
      try {
        if (RtsSwitchPoints.isNoPinOrShrink()) {
          MemorySegment fast = heapViewFast();
          if (fast != null) {
            int cur = lengthOwner.inlineLength;
            if (off >= 0 && len >= 0 && (long) off + len <= cur) {
              return scanSwar(fast, off, len, needle);
            }
          }
        }
      } finally {
        EPOCH.getAndDecrement(slot);
      }
    }
    synchronized (ensurePin()) {
      int cur = lengthOwner.inlineLength;
      if (len < 0 || off < 0 || (long) off + len > cur) {
        throw coldElemIndex(off, len, cur);
      }
      return scanSwar(liveSegmentLocked(), off, len, needle);
    }
  }

  /**
   * D2b SWAR byte scan: 8 bytes per cycle over the fully covered words,
   * scalar tail for the remainder. The broadcast-XOR zero-byte trick
   * ({@code ((w ^ p) - LO) & ~(w ^ p) & HI}}) flags every matching lane;
   * {@link Long#numberOfTrailingZeros} selects the lowest matching address
   * (little-endian lane order, matching the segment layout). Never reads
   * outside {@code [off, off + len)}: only whole words inside the span load
   * as 64-bit units.
   */
  private static int scanSwar(MemorySegment seg, int off, int len, byte needle) {
    if (len <= 0) {
      return -1;
    }
    long pat = ((long) (needle & 0xFF)) * 0x0101010101010101L;
    int end = off + len;
    int wordEnd = off + ((len >>> 3) << 3);
    for (int p = off; p < wordEnd; p += 8) {
      long w = (long) VH_I64_PLAIN.get(seg, (long) p);
      long d = w ^ pat;
      long t = (d - 0x0101010101010101L) & ~d & 0x8080808080808080L;
      if (t != 0) {
        return (p + (Long.numberOfTrailingZeros(t) >>> 3)) - off;
      }
    }
    for (int p = wordEnd; p < end; p++) {
      if (seg.get(ValueLayout.JAVA_BYTE, (long) p) == needle) {
        return p - off;
      }
    }
    return -1;
  }

  /**
   * W20-1: words[] SWAR byte scan (single-capability, zero FFM). Same
   * broadcast-XOR zero-byte trick over {@code long[]} with scalar tail.
   */
  private static int scanSwarWords(long[] words, int off, int len, byte needle) {
    if (len <= 0) {
      return -1;
    }
    long pat = ((long) (needle & 0xFF)) * 0x0101010101010101L;
    int end = off + len;
    int wordEnd = off + ((len >>> 3) << 3);
    for (int p = off; p < wordEnd; p += 8) {
      long w = load64Heap(words, p);
      long d = w ^ pat;
      long t = (d - 0x0101010101010101L) & ~d & 0x8080808080808080L;
      if (t != 0) {
        return (p + (Long.numberOfTrailingZeros(t) >>> 3)) - off;
      }
    }
    for (int p = wordEnd; p < end; p++) {
      if ((byte) (words[p >>> 3] >>> ((p & 7) << 3)) == needle) {
        return p - off;
      }
    }
    return -1;
  }

  /**
   * W31: bulk unsigned-byte checksum over a raw word lane. Pure array
   * function (no pin state, no allocation): bounds faults precede any read
   * via {@link SimdVectorOps}. Large slices ({@code >= 64} bytes) run the
   * dual-mode SIMD kernel (explicit {@code jdk.incubator.vector} when the
   * module is present, C2 {@code SuperWord}-shaped 4-accumulator scalar
   * otherwise); short slices take the same kernel's scalar tail.
   */
  public static long sumUnsignedBytes(long[] words, int byteOffset, int length) {
    return SimdVectorOps.sumUnsignedBytes(words, byteOffset, length);
  }

  /**
   * W31: bulk population count over raw word lanes. Pure array function
   * with the same dual-mode contract as {@link #sumUnsignedBytes}.
   */
  public static long popCountWords(long[] words, int wordOffset, int wordCount) {
    return SimdVectorOps.popCountLongs(words, wordOffset, wordCount);
  }

  /**
   * W31: lane-wise bulk {@code dst = a ^ b} over raw word lanes. Pure
   * array function with the same dual-mode contract as {@link
   * #sumUnsignedBytes}; overlapping {@code dst}/{@code a}/{@code b} windows
   * behave lane-by-lane in index order (same as the scalar loop).
   */
  public static void xorWords(long[] dst, int dstOff,
      long[] a, int aOff, long[] b, int bOff, int wordCount) {
    SimdVectorOps.xorLongs(dst, dstOff, a, aOff, b, bOff, wordCount);
  }

  /**
   * W31: lane-wise bulk {@code dst = a & b}. Same contract as {@link
   * #xorWords}.
   */
  public static void andWords(long[] dst, int dstOff,
      long[] a, int aOff, long[] b, int bOff, int wordCount) {
    SimdVectorOps.andLongs(dst, dstOff, a, aOff, b, bOff, wordCount);
  }

  /**
   * W31: lane-wise bulk {@code dst = a | b}. Same contract as {@link
   * #xorWords}.
   */
  public static void orWords(long[] dst, int dstOff,
      long[] a, int aOff, long[] b, int bOff, int wordCount) {
    SimdVectorOps.orLongs(dst, dstOff, a, aOff, b, bOff, wordCount);
  }

  /**
   * W31: bulk byte search over a raw word lane: index of the first {@code
   * needle} byte in {@code [byteOffset, byteOffset + length)}, or {@code -1}.
   * Pure array function with the same dual-mode contract as {@link
   * #sumUnsignedBytes}.
   */
  public static int scanByte(long[] words, int byteOffset, int length, byte needle) {
    return SimdVectorOps.indexOfByte(words, byteOffset, length, needle);
  }

  /**
   * W20-1: words[] range fill (single-capability, zero FFM). Edge bytes via
   * masked RMW, whole words via {@code Arrays.fill} of the broadcast pattern.
   */
  private static void fillWords(long[] words, int offset, int len, byte value) {
    long pat = ((value & 0xFFL) * 0x0101010101010101L);
    int end = offset + len;
    int p = offset;
    while (p < end && (p & 7) != 0) {
      int wi = p >>> 3;
      int sh = (p & 7) << 3;
      words[wi] = (words[wi] & ~(0xFFL << sh)) | (((value & 0xFFL)) << sh);
      p++;
    }
    int wordEnd = p + (((end - p) >>> 3) << 3);
    if (wordEnd > end) {
      wordEnd = end;
    }
    int wi = p >>> 3;
    int wEnd = wordEnd >>> 3;
    if (wi < wEnd) {
      java.util.Arrays.fill(words, wi, wEnd, pat);
      p = wordEnd;
    }
    while (p < end) {
      int wii = p >>> 3;
      int sh = (p & 7) << 3;
      words[wii] = (words[wii] & ~(0xFFL << sh)) | (((value & 0xFFL)) << sh);
      p++;
    }
  }

  /** Tie-breaker for the rare equal identity-hash ordered Pin pair. */
  private static final Object PIN_ORDER_TIE = new Object();

  /**
   * Copy under the Pin discipline (ADR 0022 D2): every bounds, mutability,
   * lifted-cell, and store step runs under {@code synchronized (ensurePin())}. The
   * shared-Pin case holds the one monitor once and preserves memmove
   * (self-overlap is applied exactly once). Distinct arrays hold both Pin
   * monitors nested in a fixed identity-hash order (tie-breaker under {@link
   * #PIN_ORDER_TIE}), so concurrent opposite-direction copies cannot
   * deadlock. Every representation pair moves in one bulk {@link
   * MemorySegment#copy} between the live segments inside the monitors
   * (W4-3: vectorized inside the existing lock acquisition).
   */
  // ---------------------------------------------------------- P0 perf-parity
  // B3: cold diagnostic builders for the byte-array fast path. The hot
  // bulk entries (copy/compare/setRange/elemIndex) delegate their refusal
  // formatting here, so the hot bodies carry zero invokedynamic string
  // concatenation and stay under the C2 325-byte inline budget. Messages
  // are byte-identical to the pre-B3 inline throws; no memory-ordering
  // change (exception construction only).
  private static IndexOutOfBoundsException coldCopyCount(int n) {
    return new IndexOutOfBoundsException("copy n=" + n);
  }

  private static IndexOutOfBoundsException coldCompareCount(int n) {
    return new IndexOutOfBoundsException("compare n=" + n);
  }

  private static IndexOutOfBoundsException coldSetRange(int offset, int len) {
    return new IndexOutOfBoundsException("set " + offset + "+" + len);
  }

  private static IndexOutOfBoundsException coldElemIndex(int off, int len, int cur) {
    return new IndexOutOfBoundsException("elemIndex " + off + "+" + len + " of " + cur);
  }

  // See Note [B3 Gc Memory Inline Budget]: cold diagnostic builders for the
  // lifted-cell/bounds/alignment/shrink guards. Every hot scalar and atomic
  // lane above calls bounds/align/refuseIfLifted* per access, so their
  // refusal string assembly lives here: the hot guards carry zero
  // invokedynamic string concatenation and stay under the C2 325-byte
  // inline budget. Messages are byte-identical to the pre-B3 inline throws;
  // refusal order, monitor discipline, and VarHandle/JMM ordering are
  // untouched (exception construction only).
  private static IllegalStateException coldLiftedCells(String op) {
    return new IllegalStateException(
        "REFUSED: " + op + " over a ByteArray with registered lifted cells");
  }

  private static IllegalStateException coldLiftedIntersect(String op, long at) {
    return new IllegalStateException(
        "REFUSED: " + op + " range intersects a registered lifted cell at " + at);
  }

  private static IndexOutOfBoundsException coldBounds(int i, int width, int len) {
    return new IndexOutOfBoundsException(i + "+" + width + " of " + len);
  }

  private static IndexOutOfBoundsException coldUnaligned(int i, int width) {
    return new IndexOutOfBoundsException("unaligned atomic lane " + i + " width " + width);
  }

  private static IndexOutOfBoundsException coldShrink(int newLogical, int len) {
    return new IndexOutOfBoundsException("shrink " + newLogical + " of " + len);
  }

  private static IllegalArgumentException coldSliceSpan(int need, int capacity) {
    return new IllegalArgumentException("slice " + need + " of " + capacity);
  }

  private static AssertionError coldViewCapacity(int viewCapacity, int need) {
    return new AssertionError("pinned view capacity " + viewCapacity + " != " + need);
  }

  public static void copy(
      ByteArray src, int srcOff, ByteArray dst, int dstOff, int n) {
    if (n < 0) {
      throw coldCopyCount(n);
    }
    // D2a: one bulk transfer between cached heap segments (memmove for
    // same-buffer overlap) inside the epoch; doubt runs under D2.
    if (tryCopyFast(src, srcOff, dst, dstOff, n)) {
      return;
    }
    // D2b: shared allocation (same owner, hence same shared Pin slot —
    // freeze/thaw aliases included) holds the one monitor once.
    if (src.lengthOwner == dst.lengthOwner) {
      synchronized (src.ensurePin()) {
        copyBothLocked(src, srcOff, dst, dstOff, n);
      }
      return;
    }
    Pin p1 = src.ensurePin();
    Pin p2 = dst.ensurePin();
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
    // W13-fix: no zero-fence bulk lane. An unenrolled bulk transfer checked
    // before a concurrent pin()/shrink() could land after the pin-copy/
    // shrink-zero it raced, so every fast copy enrolls one striped slot
    // exactly as D2a (the lifecycle drain retires it first); a transition
    // between the gate and the re-check still falls through to D2.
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
      if (!copyRangeFast(src.lengthOwner.inlineLength, srcOff, n)
          || !copyRangeFast(dst.lengthOwner.inlineLength, dstOff, n)) {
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
    synchronized (ensurePin()) {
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
    synchronized (ensurePin()) {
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
    if (off > lengthOwner.inlineLength - n) {
      throw new IndexOutOfBoundsException("copy range");
    }
  }

  /**
   * memcmp-style: negative / zero / positive Int# (GHC compareByteArrays#).
   * Every bounds and compare step runs under {@code synchronized (ensurePin())}. The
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
      throw coldCompareCount(n);
    }
    // D2a: vectorized mismatch between cached heap segments inside the
    // epoch; doubt runs under D2.
    Integer fast = tryCompareFast(a, aOff, b, bOff, n);
    if (fast != null) {
      return fast;
    }
    // D2b: shared allocation (same owner) holds the one monitor once.
    if (a.lengthOwner == b.lengthOwner) {
      synchronized (a.ensurePin()) {
        return compareBothLocked(a, aOff, b, bOff, n);
      }
    }
    Pin p1 = a.ensurePin();
    Pin p2 = b.ensurePin();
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
   *
   * <p>Note [W43 Compare Inline Budget]: Wave 43 keeps the zero-fence lane
   * inline and delegates the rest verbatim to {@link #tryCompareFastEnrolledSlow}
   * (the D2a enrolled-epoch lane: same gate order, same slot enroll /
   * re-check / drain discipline, same segment verdict via the shared {@link
   * #compareSegmentsFast} core), so this probe sits under HotSpot C2 {@code
   * FreqInlineSize} (325 B; was 417 B). General lane dispatch only, no
   * benchmark or symbol special-casing (INV-QUAL-006). No VarHandle ordering
   * changes (INV-RTS-004): the volatile {@code heapView} reads, the {@code
   * inlineLength} snapshots and the EPOCH enter/re-check/drain move
   * verbatim into the shared core and the enrolled lane.
   */
  private static Integer tryCompareFast(
      ByteArray a, int aOff, ByteArray b, int bOff, int n) {
    if (!RtsSwitchPoints.isNoPinOrShrink()) {
      return null;
    }
    // D2b zero-fence shape mirrors tryCopyFast: skip the striped EPOCH
    // fences only while both sides are monitor-virgin under the
    // single-capability speculation; a transition between gate and re-check
    // refutes the verdict and falls through to D2.
    boolean zf = RtsSwitchPoints.isSingleCapability()
        && a.lengthOwner.pin == null && b.lengthOwner.pin == null;
    if (!zf) {
      // See Note [W43 Compare Inline Budget]: enrolled-epoch lane out of line.
      return tryCompareFastEnrolledSlow(a, aOff, b, bOff, n);
    }
    if (a.lengthOwner.pin != null || b.lengthOwner.pin != null) {
      return null;
    }
    return compareSegmentsFast(a, aOff, b, bOff, n);
  }

  /**
   * See Note [W43 Compare Inline Budget]: the enrolled-epoch lane of {@link
   * #tryCompareFast}, verbatim out of line. Enrolls one striped slot, runs
   * the entry gate re-check and the shared segment verdict, then drains in
   * {@code finally}; exceptions drain before propagating exactly as before.
   */
  private static Integer tryCompareFastEnrolledSlow(
      ByteArray a, int aOff, ByteArray b, int bOff, int n) {
    int slot = epochSlot();
    EPOCH.getAndIncrement(slot);
    try {
      if (!RtsSwitchPoints.isNoPinOrShrink()) {
        return null;
      }
      return compareSegmentsFast(a, aOff, b, bOff, n);
    } finally {
      EPOCH.getAndDecrement(slot);
    }
  }

  /**
   * See Note [W43 Compare Inline Budget]: the shared segment verdict of
   * {@link #tryCompareFast}, verbatim out of line. Fetches the cached heap
   * views, runs the range doubts, then the vectorized {@link
   * MemorySegment#mismatch} verdict ({@code -1} means equal, otherwise the
   * first mismatching bytes compare unsigned). Never throws on doubt; every
   * doubt returns {@code null} so the caller falls through to D2.
   */
  private static Integer compareSegmentsFast(
      ByteArray a, int aOff, ByteArray b, int bOff, int n) {
    MemorySegment segA = a.heapViewFast();
    MemorySegment segB = b.heapViewFast();
    if (segA == null || segB == null) {
      return null;
    }
    if (!copyRangeFast(a.lengthOwner.inlineLength, aOff, n)
        || !copyRangeFast(b.lengthOwner.inlineLength, bOff, n)) {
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
    if (off > lengthOwner.inlineLength - n) {
      throw new IndexOutOfBoundsException("compare range");
    }
  }

  public ByteArray freeze() {
    // D2b: alias shares the owner (inline length + lazy Pin slot), so the
    // frozen view observes subsequent shrink() mutations identically to MM-8
    // and synchronizes on the exact same Pin (MM-13, D2 monitor-HB).
    return new ByteArray(words, heapEnvelope, heapView, capacity, lengthOwner, true);
  }

  public ByteArray thaw() {
    // GHC unsafeThaw: same storage, mutable view.
    return new ByteArray(words, heapEnvelope, heapView, capacity, lengthOwner, false);
  }

  public ByteArray freezeCopy() {
    synchronized (ensurePin()) {
      refuseIfLiftedCells("cloneByteArray#");
      int len = lengthOwner.inlineLength;
      ByteArray out = new ByteArray(len);
      if (len > 0) {
        if (usePinViewLocked()) {
          MemorySegment.copy(sharedPin().atomicView, 0, out.heapView(), 0, len);
        } else {
          MemorySegment.copy(heapView(), 0, out.heapView(), 0, len);
        }
      }
      // D2b: frozen alias over the fresh owner (same storage, stable length).
      return out.freeze();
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
    // ops on other arrays share the global guard and epoch). D2b: a
    // monitor-virgin array (pin == null) is definitionally unpinned.
    Pin p0 = lengthOwner.pin;
    if (!frozen && (p0 == null || !p0.pinned)) {
      RtsSwitchPoints.invalidateNoPinOrShrink();
    }
    awaitFastQuiescence();
    synchronized (ensurePin()) {
      seqBegin(); // See Note [Atomic seqlock fast lane].
      try {
        return pinLocked();
      } finally {
        seqEnd();
      }
    }
  }

  private ByteBuffer pinLocked() {
    if (frozen && !sharedPin().pinned) {
      // Ephemeral contents# snapshot; shared Pin state unchanged. Detached
      // storage is never an atomic target, so no base-8 alignment is owed.
      ByteBuffer ephemeral = ByteBuffer.allocateDirect(Math.max(lengthOwner.inlineLength, 0)).order(NATIVE_ORDER);
      if (lengthOwner.inlineLength > 0) {
        MemorySegment.copy(
            heapView(), 0, MemorySegment.ofBuffer(ephemeral), 0, lengthOwner.inlineLength);
      }
      // Segment copy leaves the buffer position at 0; advance it so flip()
      // sets the readable limit exactly as the old relative put() did.
      ephemeral.position(lengthOwner.inlineLength);
      ephemeral.flip();
      return ephemeral;
    }
    materializeNativeViewLocked();
    sharedPin().pinned = true;
    return sharedPin().nativeView.duplicate().order(NATIVE_ORDER).clear().limit(lengthOwner.inlineLength);
  }

  /** Representation change only; requires the shared Pin monitor. */
  private void materializeNativeViewLocked() {
    if (sharedPin().nativeView != null) {
      return;
    }
    int need = lengthOwner.inlineLength;
    ByteBuffer envelope = allocateAlignedNative(roundUp4(need), sharedPin().alignment);
    ByteBuffer view = sliceExact(envelope, need);
    if (need > 0) {
      MemorySegment.copy(
          heapView(), 0, MemorySegment.ofBuffer(view.duplicate().clear()), 0, need);
    }
    sharedPin().installNativeView(view, envelope);
  }

  /**
   * Mutable contents address; pins on demand when not yet pinned. See Note
   * [W292 Pin-on-Demand Contents]: real GHC {@code mutableByteArrayContents#}
   * returns the payload {@code Addr#} unconditionally — pinnedness is a
   * declared allocation property whose GC hazard belongs to the caller, and
   * libraries such as primitive apply the primop to plain {@code
   * newByteArray} arrays (NoFib {@code real/ben-raytrace}). Pinning here is
   * the ordinary {@link #pin()} transition — speculation drained, native
   * view materialized and {@code pinned} set under the shared Pin monitor —
   * so the returned Addr aliases the canonical storage exactly as a
   * declared-pinned array's does. The frozen refusal ({@link #mutate()})
   * runs before any pinning side effect, and the pinned re-check under the
   * monitor stays fail-closed against a racing unpin. Materialization and
   * canonical owner installation use the shared Pin monitor, including
   * across mutable aliases; the span is the actual direct allocation's
   * capacity, not heap capacity or logical length. Shrink/limit changes
   * retain that allocation and owner.
   *
   * <p>An Addr retains storage only, without a backreference to this ByteArray
   * or Pin (ADR 0019 leaf/key kinds). Replacement/unpin leave old addresses
   * attached to their old storage, not retargeted or closed. Reads/writes of
   * that detached storage are target-defined safety behavior, not GHC lifetime
   * compatibility after resize/unpin. Payload races and alignment are unchanged.
   */
  Addr mutableContents() {
    Pin p0 = lengthOwner.pin;
    if (p0 == null || !p0.pinned) {
      mutate(); // frozen refusal precedes any pinning side effect
      pin(); // epoch drain + materialize + pinned=true (mutable here)
    }
    synchronized (ensurePin()) {
      mutate();
      if (!sharedPin().pinned) {
        // Racing unpin between pin() and the monitor: fail closed rather
        // than hand out an Addr over storage that just went heap-canonical.
        throw new IllegalStateException(
            "REFUSED: mutableByteArrayContents# on unpinned ByteArray");
      }
      return contentsAddressLocked();
    }
  }

  /**
   * Frozen contents address; pins on demand when not yet pinned. See Note
   * [W294 Pin-on-Demand Immutable Contents]: real GHC {@code
   * byteArrayContents#} returns the payload {@code Addr#} of an immutable
   * ByteArray# unconditionally — pinnedness is a declared allocation
   * property whose hazard belongs to the caller, and libraries (primitive;
   * NoFib {@code real/ben-raytrace}) apply it to frozen {@code newByteArray}
   * arrays never declared pinned. The mutable refusal runs before any
   * pinning side effect and this path never calls {@code mutate()}, so
   * frozen guest writes stay refused while the returned Addr stays
   * writable, as pinned alloca's action requires. Pinning is the ordinary
   * transition — speculation invalidated and the fast epoch drained before
   * the heap-to-native materialization copy, {@code pinned} set under the
   * seq bracket and the shared Pin monitor — so the Addr aliases canonical
   * storage and no post-transition fast lane reads stale heap words.
   * Freezing before materialization still shares that storage with
   * mutable/thawed aliases, frozen arrays can never unpin (the transition
   * is permanent here), and a racing unpin on the mutable {@code
   * allowUserFfi} arm fails closed under the monitor exactly as in {@link
   * #mutableContents}. Addr lifetime rules are unchanged: storage-only
   * leaf owner, no backreference, shrink retains the allocation.
   */
  Addr immutableContents() {
    Pin p0 = lengthOwner.pin;
    // See Note [W297 Pinned Mutable Contents]: a PINNED mutable array is
    // admitted here exactly like a frozen one (its storage is already the
    // canonical native view the returned Addr aliases, and the monitor
    // re-check below fails closed against a racing unpin); an UNPINNED
    // mutable array stays refused, as before, so pin-on-demand remains
    // the frozen-only transition.
    boolean pinned0 = p0 != null && p0.pinned;
    if (!frozen && !pinned0 && !Boolean.getBoolean("ghcjvm.allowUserFfi")) {
      throw new IllegalStateException("REFUSED: byteArrayContents# on mutable ByteArray");
    }
    if (p0 == null || !p0.pinned) {
      // Mirror pin(): retire fast-path speculation and drain in-epoch
      // stores BEFORE the materialization copy inside the monitor, so no
      // acknowledged fast write is lost to the native view.
      RtsSwitchPoints.invalidateNoPinOrShrink();
      awaitFastQuiescence();
      synchronized (ensurePin()) {
        seqBegin(); // See Note [Atomic seqlock fast lane].
        try {
          materializeNativeViewLocked();
          sharedPin().pinned = true;
        } finally {
          seqEnd();
        }
      }
    }
    synchronized (ensurePin()) {
      if (!sharedPin().pinned) {
        // Racing unpin between the transition and the monitor: fail
        // closed rather than hand out an Addr over heap-canonical storage.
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
    boolean armed = sharedPin().nativeTouched;
    materializeNativeViewLocked();
    if (sharedPin().nativeOwner == null) {
      // Exact logical/allocation-capacity view span; the padded envelope stays
      // private to narrow cover CX (atomicEnvelope) and never leaks via Addr.
      // The proven envelope plus the identical allocation gate pass through,
      // so borrowed Addr atomics cohere with pinned guest atomics; no
      // Pin/ByteArray backreference crosses (storage-only leaf edges).
      sharedPin().nativeOwner = NativeSegment.borrowPinnedBuffer(
          sharedPin().nativeView, new AtomicStorage(sharedPin().atomicEnvelope, sharedPin().atomicGate));
    }
    if (armed) {
      sharedPin().nativeOwner.markNativeTouched();
    }
    return sharedPin().nativeOwner.addr(0);
  }

  public void migrateFromPin() {
    synchronized (ensurePin()) {
      seqBegin(); // See Note [Atomic seqlock fast lane].
      try {
        mutate(); // MM-4: refuse frozen
        if (!sharedPin().pinned || sharedPin().nativeView == null) {
          throw new IllegalStateException("not pinned");
        }
        copyNativeViewToHeapLocked();
      } finally {
        seqEnd();
      }
    }
  }

  /**
   * Drop the native view after copying Haskell writes back to the heap words
   * (TB-2 / MM-5: no lost writes while pinned).
   */
  public void unpin() {
    synchronized (ensurePin()) {
      seqBegin(); // See Note [Atomic seqlock fast lane].
      try {
        mutate(); // MM-4: refuse frozen
        if (sharedPin().pinned && sharedPin().nativeView != null) {
          copyNativeViewToHeapLocked();
        }
        sharedPin().pinned = false;
        // Do not close the borrowed owner: existing Addr values retain the exact
        // old view allocation, while this wrapper returns to heap words.
        sharedPin().installNativeView(null, null);
      } finally {
        seqEnd();
      }
    }
  }

  /** Requires the shared Pin monitor. */
  private void copyNativeViewToHeapLocked() {
    int n = Math.min(lengthOwner.inlineLength, sharedPin().nativeView.capacity());
    if (n > 0) {
      MemorySegment.copy(
          MemorySegment.ofBuffer(sharedPin().nativeView.duplicate().clear()), 0,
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
    ByteBuffer cur = sharedPin().nativeView;
    if (need <= cur.capacity()) {
      cur.clear().limit(need);
      return;
    }
    ByteBuffer grownEnv = allocateAlignedNative(roundUp4(need), sharedPin().alignment);
    ByteBuffer grown = sliceExact(grownEnv, need);
    int n = Math.min(lengthOwner.inlineLength, cur.capacity());
    for (int i = 0; i < n; i++) {
      grown.put(i, cur.get(i));
    }
    grown.clear().limit(need);
    sharedPin().installNativeView(grown, grownEnv);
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
    // Single capacity read: the bound check and the cold refusal share one
    // local instead of re-reading the envelope capacity.
    int capacity = envelope.capacity();
    if (need < 0 || need > capacity) {
      throw coldSliceSpan(need, capacity);
    }
    ByteBuffer dup = envelope.duplicate();
    dup.position(0);
    dup.limit(need);
    ByteBuffer view = dup.slice().order(NATIVE_ORDER);
    if (view.capacity() != need) {
      throw coldViewCapacity(view.capacity(), need);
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
    if (sharedPin().pinned) {
      materializeNativeViewLocked();
      return sharedPin().atomicView;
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
    if (sharedPin().pinned) {
      materializeNativeViewLocked();
      return sharedPin().atomicEnvelope;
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
    if (!sharedPin().pinned) {
      // D2b: the shared owner slot (aliases never install their own field).
      return sharedPin();
    }
    Object gate = sharedPin().atomicGate;
    if (gate == null) {
      throw new AssertionError("pinned atomic view without a storage gate");
    }
    return gate;
  }

  /** Requires the shared Pin monitor. Null pin means unpinned heap (no view). */
  private boolean usePinViewLocked() {
    Pin q = sharedPin();
    return q != null && q.pinned && q.nativeView != null;
  }

  /**
   * The live exact-capacity segment for bulk transfers. Requires the shared
   * Pin monitor: the pinned FFM view when a live native view exists, else
   * the heap view (a monitor-virgin destination, e.g. a resize-grown array,
   * is definitionally heap).
   */
  private MemorySegment liveSegmentLocked() {
    Pin q = sharedPin();
    return q != null && q.pinned && q.nativeView != null ? q.atomicView : heapView();
  }

  /** Requires the shared Pin monitor. */
  private byte load8Locked(int i) {
    if (usePinViewLocked()) {
      return sharedPin().nativeView.get(i);
    }
    return (byte) (words[i >>> 3] >>> ((i & 7) << 3));
  }

  /**
   * Requires the shared Pin monitor. Heap stores are exact-width single-byte
   * segment stores (never a whole-word {@code words[]} RMW), so a concurrent
   * lock-free fast-path store to a neighboring byte cannot be clobbered.
   */
  private void store8Locked(int i, byte v) {
    if (usePinViewLocked()) {
      sharedPin().nativeView.put(i, v);
      return;
    }
    heapView().set(ValueLayout.JAVA_BYTE, (long) i, v);
  }

  /**
   * W8-4 heap-words little-endian read lanes (any alignment): the single-word
   * bit lane when the field fits, two-word composition for straddling lanes.
   * Pure functions of their arguments; callers hold the Pin monitor with
   * validated bounds on the heap representation, so {@code words[wi+1]}
   * provably exists whenever a lane straddles (every lane byte is below the
   * logical length, hence below capacity). Float/Double lanes reuse the
   * int/long lanes through raw-bit conversion, preserving NaN payloads
   * exactly like the little-endian VarHandles. Reads never mutate, so the
   * {@code words[]} bit lanes stay race-clean next to exact-width segment
   * stores. (W13-fix: heap <em>stores</em> never use sub-word whole-word RMW
   * lanes; every heap-backed store goes through an exact-width {@link
   * #heapView()} lane, so disjoint bytes in one word cannot clobber each
   * other. Sole exception: the aligned 64-bit full-element store in
   * {@code writeInt64Slow}, which covers its whole word and read-modifies
   * nothing.)
   */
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

  private static int load32Heap(long[] words, int i) {
    int wi = i >>> 3;
    int shift = (i & 7) << 3;
    if (shift + 32 <= 64) {
      return (int) (words[wi] >>> shift);
    }
    return (int) ((words[wi] >>> shift) | (words[wi + 1] << (64 - shift)));
  }

  private static long load64Heap(long[] words, int i) {
    int wi = i >>> 3;
    int shift = (i & 7) << 3;
    if (shift == 0) {
      return words[wi];
    }
    return (words[wi] >>> shift) | (words[wi + 1] << (64 - shift));
  }

  /**
   * W20-1 single-capability heap-words store lanes. Exact mirror of the
   * {@code load*Heap} readers, safe only while {@link #singleCapWords()}
   * holds (one capability thread, zero concurrent readers/writers/pinners,
   * so whole-word RMW cannot tear). Multi-capability stores stay on the
   * exact-width {@code heapView()} lanes and never use these.
   */
  private static void store16Heap(long[] words, int i, short v) {
    int wi = i >>> 3;
    int shift = (i & 7) << 3;
    if (shift + 16 <= 64) {
      long mask = 0xFFFFL << shift;
      words[wi] = (words[wi] & ~mask) | ((v & 0xFFFFL) << shift);
      return;
    }
    long hi = words[wi + 1] & ~0xFFL;
    words[wi] = (words[wi] & 0x00FFFFFFFFFFFFFFL) | ((v & 0xFFL) << 56);
    words[wi + 1] = hi | ((v >>> 8) & 0xFFL);
  }

  private static void store32Heap(long[] words, int i, int v) {
    int wi = i >>> 3;
    int shift = (i & 7) << 3;
    if (shift + 32 <= 64) {
      long mask = 0xFFFFFFFFL << shift;
      words[wi] = (words[wi] & ~mask) | ((v & 0xFFFFFFFFL) << shift);
      return;
    }
    words[wi] = (words[wi] & ((1L << shift) - 1L)) | ((v & 0xFFFFFFFFL) << shift);
    int done = 64 - shift;
    words[wi + 1] = (words[wi + 1] >>> (32 - done) << (32 - done)) | ((v & 0xFFFFFFFFL) >>> done);
  }

  private static void store64Heap(long[] words, int i, long v) {
    int wi = i >>> 3;
    int shift = (i & 7) << 3;
    if (shift == 0) {
      words[wi] = v;
      return;
    }
    words[wi] = (words[wi] & ((1L << shift) - 1L)) | (v << shift);
    // W43 slice 11: the second word keeps only its top `shift` bits (stream
    // bytes past the 8-byte window); the OR value spans the low `shift` bits
    // (`v >>> (64 - shift)`). Masking by `64 - shift` instead merged stale
    // high-word bytes with the stored value for (i & 7) > 4 and zeroed live
    // neighbors for (i & 7) < 4. The 32-bit sibling already uses the exact
    // complementary mask (see `store32Heap` above).
    words[wi + 1] = (words[wi + 1] >>> shift << shift) | (v >>> (64 - shift));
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
    Pin q = sharedPin();
    // Null pin (unpinned birth, no monitor history) implies no native owner
    // and hence no lifted cells.
    NativeSegment owner = q == null ? null : q.nativeOwner;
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
      throw coldLiftedCells(op);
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
        throw coldLiftedIntersect(op, at);
      }
    }
  }

  /**
   * PrimitiveFillOps whole-span preflight (package-private seam):
   * REQUIRES the shared Pin monitor (the caller holds it across this
   * check AND the mutation, so no pin/unpin/shrink or registration
   * through this carrier can interleave between them). Refuses a frozen
   * carrier and a span outside the logical length (never the physical
   * capacity/pad) before the caller stores a single byte. Registered-cell
   * traversals are not done here: with a native owner present they run
   * under the owner monitor (Pin -&gt; owner, this class's established
   * order) in the caller, because owner-monitor registrations through
   * the Addr lane do not take the Pin monitor.
   */
  void requireFillSpanLocked(String op, long byteOffset, long byteLen) {
    mutate();
    int len = lengthOwner.inlineLength;
    if (byteOffset < 0 || byteLen < 0 || byteOffset > len || byteLen > len - byteOffset) {
      throw new IndexOutOfBoundsException(
          op + " fill span [" + byteOffset + ", +" + byteLen + ") over logical length " + len);
    }
  }

  /** Requires the shared Pin monitor (reads shared logical length). */
  private void bounds(int i, int width) {
    // MM-12: refuse overflow before i+width wraps; i > logical - width.
    // The shared logical length is read once into a local (single volatile
    // read): the bound check and the cold refusal observe the same value, so
    // no recomputation and no second volatile load on the hot lane.
    int len = lengthOwner.inlineLength;
    long end = (long) i + (long) width;
    if (i < 0 || width < 0 || end > len) {
      throw coldBounds(i, width, len);
    }
  }

  /**
   * Refuse unaligned atomic lanes loudly (no valid lane can reach FFM with a
   * misalignment fault; ADR 0022 A3.3). Pure function of its arguments.
   */
  private static void align(int i, int width) {
    if ((i & (width - 1)) != 0) {
      throw coldUnaligned(i, width);
    }
  }

  /** W12-0/W12-2 package-private Pin monitor accessor for FFM critical(true) heap views. */
  Object pinMonitor() {
    // D2b: install the shared slot on first use so external holders always
    // lock the exact same monitor the D2 bodies use.
    return ensurePin();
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
    Pin q = sharedPin();
    if (q == null || q.pinned || q.nativeView != null) {
      return null;
    }
    if (!allowFrozen && frozen) {
      return null;
    }
    int len = lengthOwner.inlineLength;
    if (len < 0 || len > maxBytes) {
      return null;
    }
    MemorySegment view = heapView;
    return len == capacity ? view : view.asSlice(0, len);
  }
}
