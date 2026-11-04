// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

/**
 * Thread allocation-counter entries: {@code setThreadAllocationCounter#} and
 * {@code setOtherThreadAllocationCounter#} over the frozen {@link
 * Fiber#allocCounter} seam.
 *
 * <p>Pinned shapes ({@code compiler/GHC/Builtin/primops.txt.pp:4039-4053}):
 * {@code setThreadAllocationCounter# :: Int64# -> State# RealWorld -> State#
 * RealWorld} and {@code setOtherThreadAllocationCounter# :: Int64# ->
 * ThreadId# -> State# RealWorld -> State# RealWorld}, both {@code
 * ReadWriteEffect} and out of line. The native carrier is {@code StgInt64
 * alloc_limit} in bytes ({@code rts/include/rts/storage/TSO.h:172}, doc
 * :158-167: updated as the thread allocates, stays negative until checked),
 * initialised to 0 ({@code rts/Threads.c:115}).
 *
 * <p>Pinned update rules ({@code rts/PrimOps.cmm:2631-2660}):
 * <ul>
 *   <li>Current-thread set <em>adds</em> the live nursery offset ({@code
 *       counter + (Hp - bdescr_start(CurrentNursery))}, :2650-2652), because
 *       the current getter subtracts it back (:2631-2637).</li>
 *   <li>Other-thread set writes the raw TSO limit (:2656-2660), as does the
 *       other getter (:2639-2642).</li>
 *   <li>Charges subtract bytes ({@code alloc_limit -= n*sizeof(W_)}, {@code
 *       rts/sm/Storage.c:996-999}) with two's-complement wrap.</li>
 * </ul>
 *
 * <p>This RTS has no nursery, so the offset is target-defined as 0 (see
 * {@link #currentOffset}): {@link #setCurrent} stores {@code value + 0} with
 * wrapping {@code +} (bit-identical to the native {@code counter +
 * TO_I64(offset)}), {@link #setOther} stores {@code value} raw, and the read
 * helpers mirror the getters ({@code get() - offset} for current, raw {@code
 * get()} for other). The offset lives in one private method so a future
 * nursery changes exactly that method. Getter primops themselves are
 * integrator-owned foreign prims, not entries here.
 *
 * <p>Ordering (documented, not incidental): {@code AtomicLong.set} is a
 * release store, {@code get} an acquire load, and {@code getAndAdd} a volatile
 * read-modify-write. A cross-thread set-then-read synchronizes via that
 * release/acquire pair, and concurrent charges linearize through the atomic
 * RMW. No RTS lock is taken (native reads/writes the plain TSO field
 * likewise); the pinned accuracy caveat applies unchanged ({@code
 * primops.txt.pp:4048-4050}): an other-thread value is only accurate if that
 * thread is not currently running.
 *
 * <p>Refusal order is pure: every leg validates (null fiber, carrier
 * resolution) <em>before</em> touching any counter, so a refusal leaves all
 * counters bit-identical. A null fiber is a codegen-contract violation and
 * fails fast with {@link NullPointerException} (the {@link HeapClosureOps}
 * precedent: the running fiber is never null). An unresolvable {@code
 * ThreadId#} carrier (null, non-{@link ThreadId}, or a holder naming no
 * fiber) is a guest-visible refusal: the status entries record {@code
 * REFUSED} via {@link Fiber#fault} (loud, through the dispatcher), while the
 * value-returning {@link #readOther} throws {@link IllegalStateException}
 * {@code REFUSED} (the {@code CompactRegionOps.size} precedent: no status
 * channel exists). No {@code checkcast} is used anywhere on this path: the
 * kind gates refuse precisely.
 *
 * <p>Out of scope (stays refused; no entry points here): allocation <em>limit</em>
 * enable/disable and limit-breach async delivery ({@code TSO_ALLOC_LIMIT} at
 * {@code rts/Schedule.c:1135} / {@code rts/HeapStackCheck.cmm:138}) — no
 * materialized-safe-point async delivery exists on this RTS, so no limit
 * behavior is claimed.
 */
public final class AllocationCounterOps {
  private AllocationCounterOps() {}

  /**
   * Live-nursery allocation offset for {@code f}, in bytes.
   *
   * <p>Target-defined 0: this RTS has no nursery, so there is no {@code Hp -
   * bdescr_start(CurrentNursery)} to add on the current-thread set or
   * subtract on the current-thread read (native: {@code
   * rts/PrimOps.cmm:2631-2660}). The parameter is reserved: a future nursery
   * implements the offset in exactly this method and every entry follows.
   */
  private static long currentOffset(Fiber f) {
    return 0L;
  }

  /**
   * {@code setThreadAllocationCounter#}: replace the running fiber's counter.
   *
   * @param f the running fiber; non-null
   * @param value the signed Int64 byte value to install
   * @return {@link Abi#RETURN} (stale reference registers cleared: the
   *     {@code VOID}-only result carries no refs)
   * @throws NullPointerException when {@code f} is null
   */
  public static int setCurrent(Fiber f, long value) {
    if (f == null) {
      throw new NullPointerException("AllocationCounterOps.setCurrent fiber");
    }
    f.allocCounter.set(value + currentOffset(f));
    clearStaleRefs(f);
    return Abi.RETURN;
  }

  /**
   * {@code setOtherThreadAllocationCounter#}: replace another fiber's counter
   * with the raw value.
   *
   * @param current the running fiber; non-null (validated first)
   * @param value the signed Int64 byte value to install
   * @param tidCarrier the {@code ThreadId#} holder; must resolve to a fiber
   * @return {@link Abi#RETURN} (stale reference registers of the running
   *     fiber cleared: the {@code VOID}-only result carries no refs; the
   *     target fiber is untouched apart from its counter), or {@link
   *     Abi#FAULT} with a {@code REFUSED} diagnostic when the carrier is
   *     unresolvable (no counter touched, registers preserved)
   * @throws NullPointerException when {@code current} is null
   */
  public static int setOther(Fiber current, long value, Object tidCarrier) {
    if (current == null) {
      throw new NullPointerException("AllocationCounterOps.setOther fiber");
    }
    Fiber target = resolve(tidCarrier);
    if (target == null) {
      return current.fault("REFUSED: setOtherThreadAllocationCounter# of unresolvable ThreadId#"
          + " carrier " + describe(tidCarrier));
    }
    target.allocCounter.set(value);
    clearStaleRefs(current);
    return Abi.RETURN;
  }

  /**
   * Current-thread counter read (setter-slice helper; the getter primops are
   * integrator-owned foreign prims). Mirrors the native getter shape {@code
   * limit - offset} ({@code rts/PrimOps.cmm:2631-2637}).
   *
   * @throws NullPointerException when {@code f} is null
   */
  public static long readCurrent(Fiber f) {
    if (f == null) {
      throw new NullPointerException("AllocationCounterOps.readCurrent fiber");
    }
    return f.allocCounter.get() - currentOffset(f);
  }

  /**
   * Other-thread counter read (setter-slice helper). Mirrors the native raw
   * getter ({@code rts/PrimOps.cmm:2639-2642}).
   *
   * @throws NullPointerException when {@code current} is null
   * @throws IllegalStateException {@code REFUSED} when the carrier is
   *     unresolvable (no status channel exists on a value return)
   */
  public static long readOther(Fiber current, Object tidCarrier) {
    if (current == null) {
      throw new NullPointerException("AllocationCounterOps.readOther fiber");
    }
    Fiber target = resolve(tidCarrier);
    if (target == null) {
      throw new IllegalStateException("REFUSED: allocation-counter read of unresolvable ThreadId#"
          + " carrier " + describe(tidCarrier));
    }
    return target.allocCounter.get();
  }

  /**
   * Charge {@code bytes} against the running fiber's counter (callsite
   * primitive for integrator wiring): subtracts with two's-complement wrap,
   * mirroring native {@code accountAllocation} ({@code
   * rts/sm/Storage.c:990-1000}). Java {@code long} negation/addition wraps
   * mod 2^64 exactly like the native word arithmetic, so extreme values
   * (including {@code Long.MIN_VALUE}) follow the native wrap path
   * bit-for-bit. A negative {@code bytes} adds (target-defined: native never
   * passes one; the primitive stays branchless).
   *
   * @throws NullPointerException when {@code f} is null
   */
  private static final boolean ALLOW_USER_FFI = Boolean.getBoolean("ghcjvm.allowUserFfi");

  public static void chargeCurrent(Fiber f, long bytes) {
    if (f == null) {
      throw new NullPointerException("AllocationCounterOps.chargeCurrent fiber");
    }
    if (ALLOW_USER_FFI) {
      f.allocCounter.setOpaque(f.allocCounter.getOpaque() - bytes);
    } else {
      f.allocCounter.getAndAdd(-bytes);
    }
  }

  /**
   * Resolve a {@code ThreadId#} carrier to its fiber, or null when
   * unresolvable. Pure: touches no counter.
   */
  private static Fiber resolve(Object tidCarrier) {
    if (!(tidCarrier instanceof ThreadId holder)) {
      return null;
    }
    return holder.fiber;
  }

  /** Carrier description for refusal diagnostics (never null, never a value read). */
  private static String describe(Object tidCarrier) {
    return tidCarrier == null ? "null" : tidCarrier.getClass().getName();
  }

  /**
   * The result carries no refs: stale reference registers are cleared on the
   * success path (the {@link HeapClosureOps} precedent; the fault path never
   * reaches here and preserves registers).
   */
  private static void clearStaleRefs(Fiber f) {
    for (int i = 0; i < f.r.length; i++) {
      f.r[i] = null;
    }
  }
}
