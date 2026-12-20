// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

/**
 * Guest allocation charging: pure byte counts plus charge-after-success apply
 * helpers over the frozen {@link Fiber#allocCounter} seam.
 *
 * <p>Lineage continuation of the allocation-counter setter slice ({@link
 * AllocationCounterOps}, {@code AllocationCounterCheck}): charges land on the
 * same per-{@link Fiber} guest logical counter (signed Int64 bytes, initially
 * 0, downward from 0) through wrap-identical legs (W290: the buffered
 * accumulation and the direct {@code getAndAdd} RMW {@link
 * AllocationCounterOps#chargeCurrent} performs, inlined here so the hot
 * charge pays no repeated null/nursery probes). This class adds the
 * <em>how many bytes</em> half
 * (byte-count formulas) and the <em>when</em> half (apply only after a
 * successful allocation).
 *
 * <p>Contract (explicit, no invention):
 * <ul>
 *   <li>Guest logical allocation is counted in signed Int64 bytes, downward
 *       from 0, with two's-complement wrap on overflow.</li>
 *   <li>The {@code newByteArray} wrapper charges {@code 8*(2+ceil(n/8))} bytes
 *       (2 header words + payload words, times 8) <em>only after</em> a
 *       successful allocation. A failed allocation (negative or
 *       beyond-capacity size) throws from the allocating call before any
 *       charge executes, so failure implies zero counter contact, by
 *       construction.</li>
 *   <li>No synchronous throw, yield, park, or fault at charge time: applying a
 *       charge is one atomic counter read-modify-write. It never touches
 *       registers, the explicit stack, the scheduler, masking, or fault
 *       state.</li>
 *   <li>Allocation <em>limits</em>: charges here never trip synchronously.
 *       Limit enable/disable and safe-point breach delivery live outside
 *       this class ({@code MallocOps} arming over {@code allocLimitEnabled};
 *       {@code Dispatcher} flush-then-check resetting to the grace and
 *       queueing {@code AllocationLimitExceeded}); the owned boundary
 *       statement is {@link AllocationCounterOps#allocLimitBreached}
 *       (enabled && logical counter {@code < 0}). Driving a counter
 *       arbitrarily negative through charges alone trips nothing until a
 *       dispatcher safe point observes it.</li>
 *   <li>No Java-thread-allocation surrogate and no heap/RSS proxy: the only
 *       observation is the guest counter on the explicit {@link Fiber}.</li>
 *   <li>Codegen callsite insertion stays integrator-owned: this class is the
 *       pure helper plus the wrappers callsites invoke. It never touches
 *       codegen, spec, admission, or the loader.</li>
 * </ul>
 *
 * <p>Formula evaluation order (bit-deterministic, wrap-explicit): for {@code
 * nBytes >= 0}, {@code payloadWords = (nBytes >>> 3) + (((nBytes & 7) + 7) >>>
 * 3)} computes {@code ceil(nBytes/8)} exactly with no intermediate overflow
 * and no branch (the low-bits term is {@code 0} for aligned sizes and {@code
 * 1} otherwise: {@code (k + 7) >>> 3} maps {@code k} in {@code [0, 7]} to
 * {@code 0, 1, 1, 1, 1, 1, 1, 1}, so the shift result is bit-identical to the
 * old ternary on every input and C2 folds it branch-free), then {@code bytes
 * = (payloadWords + 2) * 8} in Java {@code long} arithmetic (wraps mod
 * 2^64). For {@code nBytes} in {@code [0, 9223372036854775784]} the result is
 * exact with no wrap; above that it wraps mod 2^64 (target-defined total
 * extension: unreachable through the wrappers, whose allocation fails first
 * on {@code int} capacity, so the wrap edge is exercised only as a
 * pure-function pin).
 *
 * <p>Pinned and aligned-pinned byte arrays share the exact same count:
 * pinning and requested alignment affect storage placement, not the
 * guest-logical closure shape. The guest-logical closure is {@code
 * 8*(2+ceil(n/8))} regardless of pin state or alignment; any direct-buffer
 * padding is target storage, not guest-visible size. Native differential
 * equality of any row is Root-owned and claimed nowhere here.
 *
 * <p>Negative sizes have no count: {@code newByteArrayBytes} refuses {@code
 * nBytes < 0} with {@link IndexOutOfBoundsException}, mirroring the {@link
 * ByteArrayOps} size refusal for the allocation it would follow. Every
 * non-bytearray kind refuses through {@link #otherKindBytes}: no pinned
 * formula exists, so no fake count is produced.
 *
 * <p>Note [B3 Alloc-Counters Inline Budget]
 * ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
 * Perf Wave B3 keeps every hot accounting method in the allocation-counter
 * lane (this class, {@link AllocationCounterOps}, {@link CausalJfrTelemetry}
 * claim gates, {@link RtsCounters} bumps, {@link ThunkClosureSizeOps}) at
 * most 325 bytes of HotSpot C2 {@code FreqInlineSize} bytecode, verified
 * from the compiled class bytes by {@code PerfAllocCountersB3Check}. Hot
 * entries keep only their loads, the folded disabled gate, and the single
 * accounting step: every cold arm (null-fiber and negative-size refusals,
 * OWED-kind errors, unresolvable-carrier faults, depth-abort emission,
 * periodic dictionary flushes) lives in an outlined private helper, and
 * the three {@code *Charged} wrappers share one accounting funnel.
 * Totals, wrap, ordering, and refusal messages are unchanged
 * (INV-STACK-001..005, INV-RTS-001/002).
 */
public final class AllocationCharge {
  private AllocationCharge() {}

  /**
   * Exact guest-logical byte count for a {@code nBytes}-byte byte array:
   * {@code 8*(2+ceil(nBytes/8))}. Pure and total on {@code nBytes >= 0};
   * wraps mod 2^64 past {@code nBytes 9223372036854775784} (see the class
   * note).
   *
   * @param nBytes the requested payload size in bytes; must be {@code >= 0}
   * @return the signed Int64 byte charge
   * @throws IndexOutOfBoundsException when {@code nBytes < 0} (no count
   *     exists for a size that can never allocate)
   */
  public static long newByteArrayBytes(long nBytes) {
    if (nBytes < 0) {
      return rejectNegativeSize(nBytes);
    }
    long payloadWords = (nBytes >>> 3) + ((((nBytes & 7L) + 7L) >>> 3));
    return (payloadWords + 2L) * 8L;
  }

  /**
   * Cold negative-size refusal, outlined (See Note [B3 Alloc-Counters Inline Budget]): keeps the string assembly off the hot formula entry.
   * Never returns normally.
   */
  private static long rejectNegativeSize(long nBytes) {
    throw new IndexOutOfBoundsException(
        "AllocationCharge.newByteArrayBytes nBytes ".concat(Long.toString(nBytes)));
  }

  /**
   * Explicit refuse/owed point for every non-bytearray allocation kind. No
   * pinned formula exists for any other kind, so this always throws rather
   * than produce a fake count.
   *
   * @param kindName the kind asking for a count (naming only, for the
   *     diagnostic); non-null
   * @return never returns normally
   * @throws NullPointerException when {@code kindName} is null
   * @throws UnsupportedOperationException always, with an {@code OWED}
   *     diagnostic naming the kind
   */
  public static long otherKindBytes(String kindName) {
    if (kindName == null) {
      rejectNullKind();
    }
    return rejectOtherKind(kindName);
  }

  /**
   * Cold null-kind refusal, outlined (See Note [B3 Alloc-Counters Inline Budget]). Never returns normally.
   */
  private static void rejectNullKind() {
    throw new NullPointerException("AllocationCharge.otherKindBytes kind");
  }

  /**
   * Cold OWED-kind refusal, outlined (See Note [B3 Alloc-Counters Inline Budget]): keeps the string assembly off the refusal entry.
   * Never returns normally.
   */
  private static long rejectOtherKind(String kindName) {
    throw new UnsupportedOperationException(
        "OWED: no pinned allocation-charge formula for kind ".concat(kindName));
  }

  /**
   * Cold null-fiber refusal, outlined (See Note [B3 Alloc-Counters Inline Budget]). Never returns normally; the message names the refused
   * entry so the fault still identifies its callsite.
   */
  private static void rejectNullFiber(String entry) {
    throw new NullPointerException(entry);
  }

  /**
   * Shared accounting funnel for the three {@code *Charged} wrappers (see
   * the B3 Inline Budget note in this file): the formula plus the
   * charge-after-success step in one place, so every wrapper lands the
   * identical total through the same nursery-buffering fast path.
   * Callers invoke this only after a successful allocation.
   */
  private static ByteArray chargeCounted(Fiber f, long nBytes, ByteArray allocated) {
    // W290 fused leg: every *Charged wrapper has already null-checked f
    // before allocating, so this funnel lands the charge with no second
    // null/nursery probe pair and no nested funnel call. The two legs are
    // exactly chargeAfterSuccess's: owner-local accumulation while nursery
    // buffering is active, otherwise the single atomic RMW. Totals and
    // wrap are bit-identical; no limit check runs here (the class
    // contract), so no limit check is added or removed.
    //
    // W291: the byte formula is inlined here instead of re-entering
    // {@link #newByteArrayBytes}, whose negative-size refusal is dead on
    // this path — every wrapper reaches this funnel only after
    // {@code ByteArrayOps} checkSize accepted the size (it throws on
    // negative and over-capacity sizes before any allocation), so
    // {@code nBytes >= 0} is proven by the successful allocation that
    // precedes the charge. The inlined arithmetic is the identical
    // branch-free ceil formula (same shifts, same wrap), so charged
    // totals stay bit-identical while the per-charge call and refusal
    // branch disappear. The public {@code newByteArrayBytes} entry keeps
    // its negative-size refusal for direct callers.
    long bytes = (((nBytes >>> 3) + (((nBytes & 7L) + 7L) >>> 3)) + 2L) * 8L;
    if (f.nurseryBufferingActive) {
      f.unchargedAllocBytes += bytes;
    } else {
      f.allocCounter.getAndAdd(-bytes);
    }
    return allocated;
  }

  /**
   * Raw charge primitive for integrator callsites: subtract {@code bytes} from
   * {@code f}'s counter with wrap. Callsites must invoke this only after a
   * successful allocation; the combined {@code *Charged} wrappers enforce
   * that ordering by construction.
   *
   * <p>Never throws (except fail-fast on a null fiber), never yields, parks,
   * faults, or touches registers, the explicit stack, or the scheduler: one
   * atomic counter read-modify-write (the same {@code getAndAdd} RMW {@link
   * AllocationCounterOps#chargeCurrent} issues on its non-buffered leg).
   *
   * <p>Wave 19 Track 4: while {@link
   * RtsSwitchPoints#isSingleFiberUnbounded()} holds and nursery buffering is
   * active (the fiber is owned and executing in {@link Dispatcher#run}, so no
   * concurrent writer exists), the charge accumulates in the owner-local
   * {@code unchargedAllocBytes} lane with no atomic RMW and no limit-trip
   * check — the limit check lives in {@link Dispatcher}'s safe-point poll,
   * which is unreachable while the guard holds (arming a limit invalidates
   * the guard first). The store itself is NEVER elided: {@code
   * AllocationCounterOps#readCurrent} subtracts the buffered lane, so
   * skipping the accumulation would make {@code getAllocationCounter}
   * blind to prior allocations (pinned by
   * AllocationChargeCheck.afterSuccessOnly/isolation, which read without a
   * prior set). Fibers without active buffering keep the atomic path, so
   * concurrent charges on one fiber still linearize exactly.
   *
   * @param f the fiber to charge; non-null
   * @param bytes the signed Int64 byte charge (usually from {@link
   *     #newByteArrayBytes})
   * @throws NullPointerException when {@code f} is null
   */
  public static void chargeAfterSuccess(Fiber f, long bytes) {
    if (f == null) {
      rejectNullFiber("AllocationCharge.chargeAfterSuccess fiber");
    }
    // W289: the buffered leg accumulates directly whatever the snapshot
    // bit: AllocationCounterOps.chargeCurrent's active leg is this same
    // plain accumulation (wraps mod 2^64, identical totals — see the
    // Wave 19 Track 4 note above), so the snapshot load plus funnel call
    // bought nothing on the multi-fiber buffered path that dominates
    // spawn/park churn. The snapshot field still serves BigNatOps' own
    // direct-charge leg; no limit check runs here either way.
    // W290: the non-buffered leg issues the identical getAndAdd RMW
    // inline instead of re-entering AllocationCounterOps.chargeCurrent,
    // which repeated this method's null and nursery-buffering probes
    // (f is already non-null here). Concurrent charges still linearize
    // through the one atomic RMW (D-112); totals and wrap are unchanged.
    if (f.nurseryBufferingActive) {
      f.unchargedAllocBytes += bytes;
      return;
    }
    f.allocCounter.getAndAdd(-bytes);
  }

  /**
   * Allocate {@code nBytes} via {@link ByteArrayOps#newByteArray} and, only
   * after that allocation succeeds, charge {@link
   * #newByteArrayBytes(long)} against {@code f}. An allocation throw leaves
   * the counter bit-identical (the charge is textually after the allocating
   * call). Touches nothing on {@code f} besides the counter.
   *
   * @param f the fiber to charge; non-null (validated before allocating)
   * @param nBytes the requested payload size in bytes
   * @return the allocated array
   * @throws NullPointerException when {@code f} is null
   * @throws IndexOutOfBoundsException when {@code nBytes < 0} (from
   *     allocation; no charge)
   * @throws HeapOverflowExit when {@code nBytes} exceeds the guest
   *     capacity bound, refused before any allocation is attempted (no
   *     charge). The signal is an {@link ArithmeticException} carrying the
   *     identical {@code "size " + n} message; the process boundary maps it
   *     to the native heap-overflow report and exit 251 (see
   *     {@link HeapOverflowExit}). A host {@link OutOfMemoryError} from the
   *     backing reservation propagates untranslated.
   */
  public static ByteArray newByteArrayCharged(Fiber f, long nBytes) {
    if (f == null) {
      rejectNullFiber("AllocationCharge.newByteArrayCharged fiber");
    }
    return chargeCounted(f, nBytes, allocatePlain(f, nBytes));
  }

  /**
   * Plain allocating call behind {@link #newByteArrayCharged}, outlined so
   * the measured hot wrapper keeps only its null check, this call, and the
   * charge funnel (See Note [B3 Alloc-Counters Inline Budget]). Only the
   * guest capacity refusal (see {@link #refuseIfOverCapacity}) is
   * translated, before any allocation; every other refusal (negative
   * size, alignment, host {@link OutOfMemoryError} from the backing
   * reservation) propagates unchanged, and no charge has been applied on
   * any refusal path.
   */
  private static ByteArray allocatePlain(Fiber f, long nBytes) {
    refuseIfOverCapacity(f, nBytes);
    return ByteArrayOps.newByteArray(nBytes);
  }

  /**
   * Guest capacity refusal behind the three charged allocation lanes: the
   * {@link ByteArrayOps} capacity bound is {@code Integer.MAX_VALUE}
   * ({@code checkSize}), so a larger request can never be satisfied and
   * is refused <em>before allocation</em> as {@link HeapOverflowExit}
   * carrying the identical {@code "size " + n} {@link ArithmeticException}
   * as its cause. Negative sizes fall through to the allocating lane's
   * {@link IndexOutOfBoundsException} refusal, and a host
   * {@link OutOfMemoryError} from an in-capacity backing reservation is
   * never caught or translated here.
   */
  private static void refuseIfOverCapacity(Fiber f, long nBytes) {
    if (nBytes > Integer.MAX_VALUE) {
      throw new HeapOverflowExit(f, nBytes, new ArithmeticException("size " + nBytes));
    }
  }

  /**
   * Pinned variant of {@link #newByteArrayCharged}: allocates via {@link
   * ByteArrayOps#newPinnedByteArray} and charges the same shape count (see
   * the class note on pin state).
   *
   * @throws NullPointerException when {@code f} is null
   * @throws IndexOutOfBoundsException when {@code nBytes < 0} (from
   *     allocation; no charge)
   * @throws HeapOverflowExit when {@code nBytes} exceeds the guest
   *     capacity bound, refused before any allocation is attempted (no
   *     charge); see {@link #newByteArrayCharged}.
   */
  public static ByteArray newPinnedByteArrayCharged(Fiber f, long nBytes) {
    if (f == null) {
      rejectNullFiber("AllocationCharge.newPinnedByteArrayCharged fiber");
    }
    return chargeCounted(f, nBytes, allocatePinned(f, nBytes));
  }

  /** Pinned allocating call behind {@link #newPinnedByteArrayCharged}; see {@link #allocatePlain}. */
  private static ByteArray allocatePinned(Fiber f, long nBytes) {
    refuseIfOverCapacity(f, nBytes);
    return ByteArrayOps.newPinnedByteArray(nBytes);
  }

  /**
   * Aligned-pinned variant of {@link #newByteArrayCharged}: allocates via
   * {@link ByteArrayOps#newAlignedPinnedByteArray} and charges the same shape
   * count (alignment padding changes only target storage, not the
   * guest-logical closure).
   *
   * @throws NullPointerException when {@code f} is null
   * @throws IllegalArgumentException when {@code align} is not a positive
   *     power of two (from allocation; no charge)
   * @throws IndexOutOfBoundsException when {@code nBytes < 0} (from
   *     allocation; no charge)
   * @throws HeapOverflowExit when {@code nBytes} exceeds the guest
   *     capacity bound, refused before any allocation is attempted (no
   *     charge); see {@link #newByteArrayCharged}.
   */
  public static ByteArray newAlignedPinnedByteArrayCharged(Fiber f, long nBytes, long align) {
    if (f == null) {
      rejectNullFiber("AllocationCharge.newAlignedPinnedByteArrayCharged fiber");
    }
    return chargeCounted(f, nBytes, allocateAlignedPinned(f, nBytes, align));
  }

  /**
   * Aligned-pinned allocating call behind
   * {@link #newAlignedPinnedByteArrayCharged}; see {@link #allocatePlain}.
   * The alignment validation runs first (mirroring
   * {@link ByteArrayOps#newAlignedPinnedByteArray}, whose refusal stays
   * {@link IllegalArgumentException} and precedes any capacity refusal),
   * then the pre-allocation capacity guard.
   */
  private static ByteArray allocateAlignedPinned(Fiber f, long nBytes, long align) {
    if (align <= 0 || (align & (align - 1L)) != 0L) {
      throw new IllegalArgumentException("align " + align);
    }
    refuseIfOverCapacity(f, nBytes);
    return ByteArrayOps.newAlignedPinnedByteArray(nBytes, align);
  }
}
