// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

/**
 * {@code par#} / {@code spark#} / {@code getSpark#} / {@code numSparks#} seam
 * (Parallelism section): speculative-evaluation sparks over an explicit
 * {@link SparkPool}.
 *
 * <p>Pinned contracts (stable-ghc-9.14 rev {@code 2c2ebfa8},
 * {@code compiler/GHC/Builtin/primops.txt.pp} section "Parallelism" plus
 * {@code rts/Sparks.c}, {@code rts/Sparks.h}, {@code rts/Capability.c},
 * {@code rts/PrimOps.cmm}):
 *
 * <ul>
 *   <li>{@code par# :: a -> Int#} creates a spark for its argument and always
 *       returns 1, including for duds and pool overflows ({@code newSpark}
 *       {@code return 1}). It is lazy in its argument: the sparked closure
 *       must not be evaluated strictly.
 *   <li>{@code spark# :: a -> State# s -> (# State# s, a #)} sparks like
 *       {@code par#} and returns its argument.
 *   <li>{@code getSpark# :: State# s -> (# State# s, Int#, a #)} returns
 *       {@code (1, spark)} for the next live spark and {@code (0, False)}
 *       when no pool holds one ({@code stg_getSparkzh}); it never blocks.
 *   <li>{@code numSparks# :: State# s -> (# State# s, Int# #)} returns the
 *       local pool element count ({@code stg_numSparkszh}).
 * </ul>
 *
 * <p>Fizzle rule (pinned {@code rts/Sparks.h fizzledSpark}: tag {@code != 0}
 * or {@code !SHOULD_SPARK}): sparkable is exactly a {@link Thunk} in
 * {@link Thunk#UNEVALUATED} state. Every other payload — a value, a
 * {@link Thunk#BLACKHOLE} under evaluation, an {@link Thunk#INDIRECTION} —
 * is a dud. Creation filters duds without pushing ({@code newSpark} dud
 * path, still returning 1); {@link #getSpark} discards turn-time fizzles
 * and continues, mirroring the {@code findSpark} consume-classify-discard
 * loop, including the victim sweep order (local pool first, then pools
 * {@code 0..n-1} skipping self).
 *
 * <p>Future emitter recipe (coordinator wiring; this prep ships no
 * {@code *Family} and touches no shared file): {@code par#} /
 * {@code spark#} / {@code numSparks#} lower straight-line onto
 * {@link #par}, {@link #spark}, {@link #numSparks}; {@code getSpark#}
 * lowers onto {@link #getSpark} and maps a non-null result to status
 * {@link #SPARK_AVAILABLE} with the spark payload, a null result to
 * status {@link #SPARK_EMPTY} with a {@code False} closure payload (the
 * empty payload is pinned {@code False}, never null — the emitter
 * materializes it, as the op has no access to Bool-lowering
 * machinery). Suggested family claims: codegen-owned none,
 * control-effect none, parks none — {@code getSpark#} returns empty
 * instead of blocking, exactly like the {@code tryTakeMVar#} shape seam
 * ({@code (# State#, Int#, a #)} with a 1/0 flag). {@code par#}
 * laziness is a compiler property: the emitter must not force the
 * argument (pinned "Note that Par is lazy").
 *
 * <p>No Java-stack-held Haskell state at safe points (INV-STACK-001..004):
 * the pool travels explicitly as an argument; these helpers park nothing,
 * hold no continuation, and use the pool's shared RTS lock followed by
 * its per-deque monitors for publication and accounting. Snapshotting the
 * weak spark payloads remains a per-deque operation at the GC safe point.
 *
 * <p>Loud refusals: a null pool or payload fails with
 * {@link NullPointerException} naming the primop (a null reaching a
 * Haskell-level primop is a host bug, never a value); an out-of-range
 * capability fails with {@link IndexOutOfBoundsException} — eagerly in
 * {@link #getSpark}, which already knows the pool count for its sweep,
 * and via the pool lane itself on the push/count paths, which stay
 * allocation-free (the dud path returns before touching the pool, in
 * pinned {@code newSpark} order, so a bad capability with a dud payload
 * still returns 1).
 *
 * <p>Documented residuals and target-profile limits for the coordinator
 * (no exact-parity claim): the pool exposes no dud/overflow counters,
 * so creation duds go unrecorded; native capacity can affect {@code
 * numSparks}, and existing pool scheduling/carrier-subset behavior are
 * target profile limits, not grounds for scheduler redesign here. A
 * steal-then-fizzle leaves the pool's {@code stolen} count incremented
 * (pinned counts neither steal nor convert for discards — the convert
 * count is repaired, the steal is not distinguishable post-hoc); the
 * pool logs {@code spark-convert} at turn time and the reclassification
 * is trace-silent (the trace is append-only from inside {@code turn}),
 * so a turn-time fizzle leaves a lone {@code spark-convert} entry with
 * no {@code spark-fizzle} entry. A pool peek/classify-before-log API
 * would eliminate the accounting residuals; none is added here. The
 * future emitter must use the calling fiber's shared scheduler pool
 * and capability, call {@code getSpark} once and return {@code
 * .thunk} (not the administrative {@code Spark}), with canonical
 * {@code False} on empty. The sequential 52-check suite does not prove
 * concurrent accounting/reachability or Haskell execution; those stay
 * open.
 */
public final class SparkPrimopOps {
  private SparkPrimopOps() {}

  /** Pinned {@code par#} result, returned on every path including duds. */
  public static final long PAR_OK = 1L;

  /** Pinned {@code getSpark#} status: a live spark payload follows. */
  public static final long SPARK_AVAILABLE = 1L;

  /** Pinned {@code getSpark#} status: every pool is empty (payload is False). */
  public static final long SPARK_EMPTY = 0L;

  /**
   * The dud predicate: true unless {@code thunk} is a sparkable unevaluated
   * suspension. Null is not sparkable. A single acquire read; races resolve
   * like pinned (the creation-time check is advisory, the turn-time
   * discard in {@link #getSpark} is the backstop).
   */
  public static boolean fizzled(Object thunk) {
    return !(thunk instanceof Thunk live) || live.stateAcquire() != Thunk.UNEVALUATED;
  }

  /**
   * {@code par#}: spark {@code thunk} on capability {@code cap} unless it
   * is a dud; always returns {@link #PAR_OK}.
   */
  public static long par(SparkPool pool, int cap, Object thunk) {
    if (pool == null) {
      throw new NullPointerException("par#: SparkPool");
    }
    if (thunk == null) {
      throw new NullPointerException("par#: spark payload");
    }
    if (!fizzled(thunk)) {
      pool.create(cap, thunk);
    }
    return PAR_OK;
  }

  /**
   * {@code spark#}: spark {@code thunk} on capability {@code cap} unless
   * it is a dud; returns the argument itself.
   */
  public static Object spark(SparkPool pool, int cap, Object thunk) {
    if (pool == null) {
      throw new NullPointerException("spark#: SparkPool");
    }
    if (thunk == null) {
      throw new NullPointerException("spark#: spark payload");
    }
    if (!fizzled(thunk)) {
      pool.create(cap, thunk);
    }
    return thunk;
  }

  /**
   * {@code getSpark#} primitive: the next live spark on capability
   * {@code cap}'s pool, else the next live spark on pools
   * {@code 0..n-1} in sequence skipping {@code cap} (pinned
   * {@code findSpark} order), else null. Turn-time fizzles are
   * discarded with the pool's converted count repaired and the
   * fizzled count and spark status set; the steal-count and
   * convert-before-classify trace residuals are documented above.
   * The emitter maps null to {@code (0, False)}.
   */
  /*
   * Note [B3 Sched MVar Inline Budget]
   * ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
   * C2 `FreqInlineSize` (325 B) budget on the hot scheduler/MVar/spark
   * paths: every hot entry below (`par`, `spark`, `getSpark`,
   * `numSparks`, plus the `MVar` take/put/tryTake/tryPut family, the
   * `MutVar` read/write/cas/compareAndExchange/casStatus/getAndSet cells,
   * the `Capability` bind/unbind/drain paths, and the `SparkPool`
   * push/pop/count paths) keeps its hot trajectory free of `NEW` (other
   * than the pushed `Spark` product itself and refusal throws, which
   * never execute on the hot trajectory), free of `invokedynamic`
   * string concatenation, and under 325 B of bytecode, so C2 can still
   * inline the uncontended trajectories. Every contention, blocking,
   * trace-format, and refusal-message construction lives in an outlined
   * cold tail (`getSparkCapRefuseSlow` here; the `MVar` slow/park/spill
   * tails; the `StrictResume` label refusal in `MutVar`) with byte-identical
   * exception types and messages. Pure code motion under the same locks
   * and VarHandle/JMM ordering (INV-RTS-001..004, INV-STACK-001..005);
   * zero new flags and zero workload identity anywhere on these paths
   * (INV-QUAL-006).
   */
  public static SparkPool.Spark getSpark(SparkPool pool, int cap) {
    if (pool == null) {
      throw new NullPointerException("getSpark#: SparkPool");
    }
    // See Notes [B3 RTS Spark/Spec Inline Budget] in {@link UnpackClosureOps}
    // and [B3 Sched MVar Inline Budget] above: the pool count is
    // allocation-free here; the boxing snapshot stays on the diagnostic path
    // only, and the bounds refusal below stays outlined.
    int ncaps = pool.capCount();
    if (cap < 0 || cap >= ncaps) {
      throw getSparkCapRefuseSlow(cap, ncaps);
    }
    SparkPool.Spark live = drainLive(pool, cap, cap);
    if (live != null) {
      return live;
    }
    for (int victim = 0; victim < ncaps; victim++) {
      if (victim == cap) {
        continue;
      }
      live = drainLive(pool, cap, victim);
      if (live != null) {
        return live;
      }
    }
    return null;
  }

  /**
   * Cold bounds refusal of {@link #getSpark} (See Note [B3 Sched MVar Inline
   * Budget]): the string-concat diagnostic lives out of line so the hot
   * sweep keeps zero {@code invokedynamic} concatenation. Same type and
   * message as the inline shape.
   */
  private static IndexOutOfBoundsException getSparkCapRefuseSlow(int cap, int ncaps) {
    return new IndexOutOfBoundsException("getSpark# cap " + cap + " over " + ncaps);
  }

  /**
   * {@code numSparks#}: the local pool element count on capability
   * {@code cap} (pinned {@code dequeElements} of the local pool).
   */
  public static long numSparks(SparkPool pool, int cap) {
    if (pool == null) {
      throw new NullPointerException("numSparks#: SparkPool");
    }
    // W313: name the primop in the bad-capability refusal (same outlined
    // IOOBE shape as getSpark) instead of leaking the deque list's index
    // message; a negative cap must never read as a count.
    int ncaps = pool.capCount();
    if (cap < 0 || cap >= ncaps) {
      throw numSparksCapRefuseSlow(cap, ncaps);
    }
    return pool.pending(cap);
  }

  /** Cold bounds refusal of {@link #numSparks} (See Note [B3 Sched MVar Inline Budget]). */
  private static IndexOutOfBoundsException numSparksCapRefuseSlow(int cap, int ncaps) {
    return new IndexOutOfBoundsException("numSparks# cap " + cap + " over " + ncaps);
  }

  /**
   * One pinned local/victim phase: pop until a live spark or an empty
   * lane, discarding turn-time fizzles. Each iteration consumes a
   * spark, so the loop ends when pushes stop — the same liveness as
   * the pinned steal loop (which additionally retries on steal
   * conflicts; synchronized deques never report a spurious empty,
   * so no retry is needed here).
   */
  private static SparkPool.Spark drainLive(SparkPool pool, int cap, int victim) {
    for (;;) {
      SparkPool.Spark current = pool.turn(cap, victim, false);
      if (current == null) {
        return null;
      }
      if (!fizzled(current.thunk)) {
        return current;
      }
      pool.reclassifyFizzled(current);
    }
  }
}
