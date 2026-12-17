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
 * <p>W12-4 nursery buffering: while a fiber is owned and executing inside
 * {@link Dispatcher#run}, charges accumulate in {@link Fiber#unchargedAllocBytes}
 * instead of touching {@link Fiber#allocCounter}. The live-nursery offset
 * ({@link #currentOffset}) is that buffered byte count: {@link #setCurrent}
 * zeroes the buffer and stores the raw value, {@link #readCurrent} mirrors
 * the native getter shape ({@code get() - offset}), and the other-thread
 * entries flush the buffer first when the target is the running fiber so the
 * raw read/write observes every charge. {@link Dispatcher} enters buffering
 * on dispatch entry and before running Haskell code, flushes before the
 * allocation-limit check, and exits (flush + deactivate) on every terminal
 * non-{@link Abi#BLOCK} return; {@link Fiber#park} and {@link
 * Fiber#releaseDoneStorage} flush and deactivate. The offset lives in one
 * private method so a future nursery changes exactly that method. Getter
 * primops themselves are integrator-owned foreign prims, not entries here.
 *
 * <p>Ordering (documented, not incidental): {@code AtomicLong.set} is a
 * release store, {@code get} an acquire load, and {@code getAndAdd} a volatile
 * read-modify-write. A cross-thread set-then-read synchronizes via that
 * release/acquire pair, and concurrent charges linearize through the atomic
 * RMW. Buffered charges are owner-local (only the executing carrier touches
 * {@code unchargedAllocBytes} while buffering is active), so the plain
 * {@code long} accumulation needs no atomicity. No RTS lock is taken (native
 * reads/writes the plain TSO field likewise); the pinned accuracy caveat
 * applies unchanged ({@code primops.txt.pp:4048-4050}): an other-thread value
 * is only accurate if that thread is not currently running.
 *
 * <p>Refusal order is pure: every leg validates (null fiber, carrier
 * resolution) <em>before</em> touching any counter or buffer, so a refusal
 * leaves all counters bit-identical. A null fiber is a codegen-contract
 * violation and fails fast with {@link NullPointerException} (the {@link
 * HeapClosureOps} precedent: the running fiber is never null). An unresolvable
 * {@code ThreadId#} carrier (null, non-{@link ThreadId}, or a holder naming no
 * fiber) is a guest-visible refusal: the status entries record {@code
 * REFUSED} via {@link Fiber#fault} (loud, through the dispatcher), while the
 * value-returning {@link #readOther} throws {@link IllegalStateException}
 * {@code REFUSED} (the {@code CompactRegionOps.size} precedent: no status
 * channel exists). No {@code checkcast} is used anywhere on this path: the
 * kind gates refuse precisely.
 *
 * <p>Allocation <em>limits</em>: enable/disable lands in {@code MallocOps}
 * ({@code rts_enableThreadAllocationLimit}/{@code
 * rts_disableThreadAllocationLimit} over {@link Fiber#allocLimitEnabled});
 * breach <em>delivery</em> is safe-point work owned by {@link Dispatcher}
 * (flush buffered charges, then the {@code < 0} boundary below resets the
 * counter to the scheduler grace and queues {@code AllocationLimitExceeded},
 * mirroring {@code TSO_ALLOC_LIMIT} at {@code rts/Schedule.c:1135} /
 * {@code rts/HeapStackCheck.cmm:138}). Charges themselves never trip,
 * yield, or park synchronously (INV-RTS-002: {@code allocLimit3} masked
 * delivery completes the masked action first). {@link #allocLimitBreached}
 * is the pure owned statement of that boundary over the logical counter.
 *
 * <p>See Note [B3 Alloc-Counters Inline Budget] in {@link AllocationCharge}:
 * every hot entry keeps only its gate and the single accounting step; cold
 * null-fiber and unresolvable-carrier refusals live in outlined helpers.
 */
public final class AllocationCounterOps {
  private AllocationCounterOps() {}

  /**
   * Cold null-fiber refusal, outlined (See Note [B3 Alloc-Counters Inline Budget] in {@link AllocationCharge}). Never returns normally.
   */
  private static void rejectNullFiber(String entry) {
    throw new NullPointerException(entry);
  }

  /**
   * Cold unresolvable-carrier refusal for the status-returning other-thread
   * set, outlined (See Note [B3 Alloc-Counters Inline Budget] in {@link
   * AllocationCharge}): records {@code REFUSED} via {@link Fiber#fault}
   * with the exact pre-existing diagnostic. No counter is touched.
   */
  private static int refuseUnresolvableSet(Fiber current, Object tidCarrier) {
    return current.fault(
        "REFUSED: setOtherThreadAllocationCounter# of unresolvable ThreadId# carrier "
            .concat(String.valueOf(describe(tidCarrier))));
  }

  /**
   * Cold unresolvable-carrier refusal for the value-returning other-thread
   * read, outlined (See Note [B3 Alloc-Counters Inline Budget] in {@link
   * AllocationCharge}): builds the exact pre-existing {@code REFUSED}
   * diagnostic. No counter is touched.
   */
  private static IllegalStateException refuseUnresolvableRead(Object tidCarrier) {
    return new IllegalStateException(
        "REFUSED: allocation-counter read of unresolvable ThreadId# carrier "
            .concat(String.valueOf(describe(tidCarrier))));
  }

  /**
   * Live-nursery allocation offset for {@code f}, in bytes.
   *
   * <p>W12-4: the buffered, not-yet-flushed charge count ({@code
   * f.unchargedAllocBytes}). The current-thread set zeroes it and stores the
   * raw value while the current-thread read subtracts it back (native: {@code
   * rts/PrimOps.cmm:2631-2660}). The parameter is reserved: a future nursery
   * implements the offset in exactly this method and every entry follows.
   */
  private static long currentOffset(Fiber f) {
    return f.unchargedAllocBytes;
  }

  /**
   * Enter nursery buffering for the owned, executing fiber (idempotent).
   * Dispatcher calls this on dispatch entry and before running Haskell code.
   * On the {@code false -> true} transition the per-fiber charge snapshot
   * is refreshed from the live speculation (See Note [Charge speculation
   * snapshot] in Fiber); re-entrant calls while already active keep the
   * existing snapshot, so steady execution pays no handle probe per block.
   *
   * @throws NullPointerException when {@code f} is null
   */
  public static void enterNurseryBuffering(Fiber f) {
    if (f == null) {
      rejectNullFiber("AllocationCounterOps.enterNurseryBuffering fiber");
    }
    if (!f.nurseryBufferingActive) {
      f.singleUnboundedSnap = RtsSwitchPoints.isSingleFiberUnbounded();
      f.nurseryBufferingActive = true;
    }
  }

  /**
   * Flush buffered nursery charges into {@link Fiber#allocCounter} while
   * owned. Preserves the logical value ({@code get() - offset} is unchanged:
   * the buffer moves into the counter). No-op when nothing is buffered.
   *
   * @throws NullPointerException when {@code f} is null
   */
  public static void flushBuffered(Fiber f) {
    if (f == null) {
      rejectNullFiber("AllocationCounterOps.flushBuffered fiber");
    }
    f.flushNurseryAlloc();
  }

  /**
   * Exit nursery buffering for the owned fiber: flush then deactivate, so no
   * buffered charge is lost. Dispatcher calls this on every terminal
   * non-{@link Abi#BLOCK} return; never on the {@link Abi#BLOCK} path (the
   * parking carrier owns the WE-1 window; {@link Fiber#park} already flushed
   * and deactivated).
   *
   * @throws NullPointerException when {@code f} is null
   */
  public static void exitNurseryBuffering(Fiber f) {
    if (f == null) {
      rejectNullFiber("AllocationCounterOps.exitNurseryBuffering fiber");
    }
    f.flushNurseryAlloc();
    f.nurseryBufferingActive = false;
  }

  /**
   * {@code setThreadAllocationCounter#}: replace the running fiber's counter.
   *
   * <p>W12-4: zeroes the nursery buffer, then stores the raw value (the
   * native {@code value + offset} with the offset discarded: the buffer is
   * part of the replaced counter value, so it is dropped rather than
   * carried).
   *
   * @param f the running fiber; non-null
   * @param value the signed Int64 byte value to install
   * @return {@link Abi#RETURN} (stale reference registers cleared: the
   *     {@code VOID}-only result carries no refs)
   * @throws NullPointerException when {@code f} is null
   */
  public static int setCurrent(Fiber f, long value) {
    if (f == null) {
      rejectNullFiber("AllocationCounterOps.setCurrent fiber");
    }
    // Wave 19 Track 4: installing an allocation counter arms observation of
    // every future charge, so the unbounded charge fast path ends BEFORE the
    // buffer is dropped and the raw value stored.
    RtsSwitchPoints.invalidateSingleFiberUnbounded();
    f.unchargedAllocBytes = 0L;
    f.allocCounter.set(value);
    clearStaleRefs(f);
    return Abi.RETURN;
  }

  /**
   * {@code setOtherThreadAllocationCounter#}: replace another fiber's counter
   * with the raw value.
   *
   * <p>W12-4: when the target is the running fiber, its nursery buffer is
   * flushed first so the raw write observes every charge (then stores {@code
   * value} raw with an empty buffer, matching the native raw shape).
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
      rejectNullFiber("AllocationCounterOps.setOther fiber");
    }
    if (resolve(tidCarrier) == null) {
      return refuseUnresolvableSet(current, tidCarrier);
    }
    // Wave 19 Track 4: same arming contract as {@link #setCurrent}: the
    // unbounded charge fast path ends before the raw write lands. The
    // unlocked pre-check above preserves the refusal purity (no arming,
    // no counter touch) for the settled cases; a recycle racing between
    // pre-check and the locked write is caught by the locked revalidation
    // in {@link #setOtherLocked} (the arming flip is global and idempotent,
    // so racing it into a refusal is harmless).
    RtsSwitchPoints.invalidateSingleFiberUnbounded();
    if (setOtherLocked(current, value, tidCarrier)) {
      return Abi.RETURN;
    }
    return refuseUnresolvableSet(current, tidCarrier);
  }

  /**
   * Locked write leg (See Note [ThreadId Holder Check/Use Atomicity] in
   * {@link ThreadLabelOps}): carrier resolution and the counter write are
   * one {@link RtsLock#LOCK} section, so a retirement/checkout cannot
   * interleave and redirect the write onto the replacement generation.
   * The section is a flush (plain fields plus at most one atomic RMW) and
   * one atomic store; the fault refusal path stays outside the lock.
   *
   * @return true when the write landed; false when the carrier is
   *     unresolvable (including any retired holder: writes never touch a
   *     frozen terminal counter's fiber)
   */
  private static boolean setOtherLocked(Fiber current, long value, Object tidCarrier) {
    synchronized (RtsLock.LOCK) {
      Fiber target = resolve(tidCarrier);
      if (target == null) {
        return false;
      }
      if (target == current) {
        target.flushNurseryAlloc();
      }
      target.allocCounter.set(value);
      clearStaleRefs(current);
      return true;
    }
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
      rejectNullFiber("AllocationCounterOps.readCurrent fiber");
    }
    return f.allocCounter.get() - currentOffset(f);
  }

  /**
   * Other-thread counter read (setter-slice helper). Mirrors the native raw
   * getter ({@code rts/PrimOps.cmm:2639-2642}).
   *
   * <p>W12-4: when the target is the running fiber, its nursery buffer is
   * flushed first so the raw read observes every charge. An
   * authentic-retired holder instead reads its frozen terminal counter
   * snapshot (See Note [ThreadId Lifetime Retirement] in {@link ThreadId});
   * the write leg above still refuses retired holders.
   *
   * @throws NullPointerException when {@code current} is null
   * @throws IllegalStateException {@code REFUSED} when the carrier is
   *     unresolvable (no status channel exists on a value return)
   */
  public static long readOther(Fiber current, Object tidCarrier) {
    if (current == null) {
      rejectNullFiber("AllocationCounterOps.readOther fiber");
    }
    if (!(tidCarrier instanceof ThreadId holder) || holder.fiber == null) {
      throw refuseUnresolvableRead(tidCarrier);
    }
    return readOtherLocked(current, holder, tidCarrier);
  }

  /**
   * Locked read leg (See Note [ThreadId Holder Check/Use Atomicity] in
   * {@link ThreadLabelOps}): the authentic-retired verdict and the counter
   * read are one {@link RtsLock#LOCK} section. An authentic-retired holder
   * reads its frozen {@link ThreadId#terminalAllocCounter} snapshot (never
   * the replacement generation's counter, and never flushing the
   * replacement's nursery buffer when the shell is the running fiber); a
   * retired holder outside its fiber's watermark is forged and refuses
   * exactly like an unresolvable carrier; a live holder reads the raw
   * counter (flushing first when it names the running fiber).
   */
  private static long readOtherLocked(Fiber current, ThreadId holder, Object tidCarrier) {
    Fiber target = holder.fiber;
    synchronized (RtsLock.LOCK) {
      if (holder.isAuthenticRetiredFor(target)) {
        return holder.terminalAllocCounter;
      }
      if (holder.retired) {
        throw refuseUnresolvableRead(tidCarrier);
      }
      if (target == current) {
        target.flushNurseryAlloc();
      }
      return target.allocCounter.get();
    }
  }

  /**
   * W24: whether allocation-limit delivery is armed for {@code f}. A {@code
   * $jvmDirect} worker must not speculate while a limit is armed: pure
   * {@code Con} allocations would otherwise charge (or trip) outside the
   * explicit-stack machine that owns limit delivery (INV-RTS-002). The
   * entry bridge reads this gate; inside the worker, charges still run
   * through {@link AllocationCharge#chargeAfterSuccess} so accounting
   * stays exact on paths that do commit.
   */
  public static boolean isLimitEnabled(Fiber f) {
    return f != null && f.allocLimitEnabled;
  }

  /**
   * Whether {@code f}'s allocation limit is breached right now: limit
   * enabled AND the logical counter ({@code get() - offset}, exactly {@link
   * #readCurrent}'s value) strictly negative. Boundary is exact: counter
   * {@code 0} does not breach, {@code -1} does (native {@code alloc_limit <
   * 0} check, {@code rts/HeapStackCheck.cmm}); two's-complement wrap means
   * {@code MIN_VALUE} breaches and a wrap to a positive value does not.
   *
   * <p>Pure and side-effect free: it never flushes the nursery buffer of a
   * null or foreign fiber and never delivers. {@link Dispatcher}'s
   * safe-point poll flushes first and then reads the raw counter, which is
   * the same value this predicate computes pre-flush (flush preserves
   * {@code get() - offset} bit-for-bit, including at {@code MIN_VALUE}), so
   * both routes observe the identical boundary on every fiber state —
   * notably a nursery-buffered fiber whose raw counter is still positive
   * while its logical counter is already negative. Null fibers never
   * breach (the {@link #isLimitEnabled} precedent for poll predicates;
   * value entries above still fail fast on null).
   *
   * @param f the fiber to test; null yields {@code false}
   */
  public static boolean allocLimitBreached(Fiber f) {
    return f != null && f.allocLimitEnabled && (f.allocCounter.get() - currentOffset(f)) < 0L;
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
   * <p>W12-4: while nursery buffering is active (owned and executing inside
   * {@link Dispatcher#run}), the charge accumulates in {@code
   * unchargedAllocBytes} with the same wrap instead of touching the atomic;
   * otherwise it subtracts through the atomic RMW. Buffered charges are
   * owner-local; concurrent charges on a non-buffering fiber still linearize
   * through {@code getAndAdd} (D-112).
   *
   * @throws NullPointerException when {@code f} is null
   */
  public static void chargeCurrent(Fiber f, long bytes) {
    if (f == null) {
      rejectNullFiber("AllocationCounterOps.chargeCurrent fiber");
    }
    if (f.nurseryBufferingActive) {
      // Owner-local fast path: no atomic needed, wraps mod 2^64 like the RMW.
      f.unchargedAllocBytes += bytes;
    } else {
      // D-112: concurrent charges linearize through getAndAdd on every
      // profile; the split read/write lost a subtraction under races.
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
    if (holder.retired) {
      // Authentic-retired stale generation (See Note [ThreadId Lifetime
      // Retirement] in ThreadId): its counter is frozen in the holder;
      // resolving would read/write the replacement generation's counter.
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
   *
   * <p>Wave 19 Track 4: scheduled-but-unmounted fibers stage their registers
   * in the parked slots / overflow banks (where {@code f.r} is the shared
   * zero-length sentinel), so the clearing contract covers those lanes as
   * well — otherwise a stale parked reference survives a setter entry on an
   * undispatched fiber (AllocationCounterCheck.other-clears-current-refs).
   * Word lanes are preserved exactly as before.
   */
  private static void clearStaleRefs(Fiber f) {
    for (int i = 0; i < f.r.length; i++) {
      f.r[i] = null;
    }
    f.parkR0 = null;
    f.parkR1 = null;
    f.savedR = null;
  }
}
