// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.util.Arrays;

/**
 * Generic apply of one argument to an unknown function value (Goal 0006).
 *
 * <p>The target is a {@link Pap} (including a zero-capture function value). A
 * thunk must be entered before apply. Undersaturation leaves a larger PAP in
 * {@code f.r[0]} and returns {@link Abi#RETURN}; saturation installs arguments
 * and returns {@link Abi#CONTINUE} with {@code f.next} set to the function
 * entry. Oversaturation and apply-of-thunk push an {@link ApplyFrame} on the
 * explicit stack (ADR 0013 §4) then ENTER or continue as needed.
 *
 * <p>W3-4: when the caller's remaining arguments already sit on the fiber as
 * contiguous {@link ApplyFrame}s (the shape {@code Codegen.genericApply}
 * pushes), a {@link Pap} with {@code arityLeft > 1} drains them in place:
 * exact saturation enters the function with zero intermediate PAPs and zero
 * dispatcher bounces, and a shorter run folds head plus frames into one
 * combined PAP instead of one PAP per frame.
 */
public final class Apply {
  private Apply() {}

  /**
   * W9-4: pure-performance fast paths (in-place stack drain, register-lane
   * fill elision, fuel-decrement YIELD/CONTINUE, and the evaluated-thunk
   * indirection shortcut below). The fast paths are committed permanently
   * (w263b-02 retired the startup property that used to gate them; the
   * packaged runtime always ran with them armed): no property lookup
   * remains on any apply path. Every {@code f.checking} guard stays
   * intact: checking fibers always clear unused register lanes and never
   * take the shortcut.
   */
  private static final boolean FAST_RUNTIME = true;

  /** Bounded hops chased when resolving evaluated-thunk indirections. */
  private static final int INDIRECTION_HOPS = 8;

  /** Head-lane kinds for {@link #drainApply}: word, reference, void. */
  static final int HEAD_WORD = 0;
  static final int HEAD_REF = 1;
  static final int HEAD_VOID = 2;

  /**
   * Whether the in-place stack drain may run: the same async/checking
   * discipline as the old saturating fast path. Draining crosses no safe
   * point (frames become PAP arguments, one status returns), so it neither
   * consumes nor violates any of these guards; it simply stays out of the
   * way while any of them is armed.
   */
  static boolean drainGateOpen(Fiber f) {
    return FAST_RUNTIME && directGateOpen(f);
  }

  /**
   * Non-parking twin of {@link #drainGateOpen} for callers inside a
   * {@code ByteArray} fast epoch, whose region must never block (the
   * epoch lifecycle drains it before taking the pin monitor; a lock
   * taken inside could strand the region). Identical field legs; the
   * lock-backed pending-async probe ({@code mayHavePendingAsync},
   * which synchronizes on {@code RtsLock.LOCK} via
   * {@code Fiber.hasPendingAsync}) is replaced by the raw
   * {@code noAsyncThrow} flag: {@code true} proves the queue empty
   * without the lock, {@code false} fails closed so the exact eager
   * body rechecks with the lock outside the epoch.
   */
  static boolean drainGateOpenNoLock(Fiber f) {
    return FAST_RUNTIME
        && !f.checking
        && !f.deliveringAsync
        && !f.allocLimitEnabled
        && !f.skipAsyncPoll
        && f.deferredAsync == null
        && RtsSwitchPoints.noAsyncThrowRaw();
  }

  /**
   * Wave 34AJ: gates for the speculative compiled-{@code $direct} entry
   * probes ({@link #directGuard} and its seven {@code tryDirect*} callers),
   * minus the {@code FAST_RUNTIME} packaging flag. The same
   * async/checking/alloc-limit discipline as {@link #drainGateOpen} stays:
   * checking fibers always clear unused lanes and never take the shortcut.
   * Fill elision, fuel-decrement YIELD/CONTINUE, the in-place stack drain,
   * and the evaluated-thunk indirection shortcut stay behind {@link
   * #drainGateOpen} unchanged.
   */
  static boolean directGateOpen(Fiber f) {
    return !f.checking
        && !f.deliveringAsync
        && !f.allocLimitEnabled
        && !f.skipAsyncPoll
        && f.deferredAsync == null
        && !RtsSwitchPoints.mayHavePendingAsync(f);
  }

  /**
   * {@code tableswitch (pap.shapeTag)} lane readers: a single jump table
   * over the dense {@code 0..9} tags instead of megamorphic virtual
   * dispatch across the 10 sealed {@code Pap} subclasses (HotSpot C2 {@code
   * TypeProfileWidth=2} vtable cliff on {@code wordAt}/{@code refAt}/{@code
   * argReps}/{@code copyWordsInto} and friends). The {@code default} arms
   * keep the virtual fallback for forward compatibility; they are
   * unreachable for the sealed hierarchy.
   *
   * <p>W42: the two count readers are package-visible so the {@link Pap}
   * saturating arms reuse this exact jump table instead of megamorphic
   * virtual dispatch (see Note [W42 Pap Saturation Fast Path] in
   * {@link Pap}); behavior is identical to the accessors. W43: the
   * {@link ApplyBootstrap} PIC fast paths reuse this table too (same
   * single canonical copy per lane for C2 to inline and profile).
   *
   * <p>B3: the two lane-value readers and the two lane bulk copiers below
   * keep only the flat-shape arms inline; the array-backed ({@code N}) and
   * forward-compat virtual arms ride the {@code *Slow} out-of-line twins
   * (see the B3 note below). Same values, same
   * subclass out-of-range throws, smaller inline footprint so C2 keeps the
   * readers inlined at every hot call site.
   *
   * <p>Note [B3 Cold-Path Outlining for C2/Graal]
   * ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
   * The hot apply path (saturated and known-arity {@code ap_1}..{@code
   * ap_k} chains in {@link Apply}, {@link Pap}, and the {@link
   * ApplyBootstrap} PIC guard-hit targets) must compile to a small,
   * allocation-free straight line so C2 ({@code FreqInlineSize <= 325B})
   * and GraalVM inline it completely: no {@code > 325B} bytecode method on
   * the path, no {@code invokeExact} megamorphism, no temporary {@code
   * Object[]}/{@code ApplyFrame}/{@code Pap} on arity-matched chains, no
   * {@code Stack} push/pop churn on saturation. The cold arms that used to
   * bloat those methods — array-backed ({@code N}) lane traffic, virtual
   * forward-compat fallbacks, torn-read thunk rechecks, thunk-evaluation
   * force blocks, and multi-shape lane cascades past the site's dominant
   * shapes — move to out-of-line helpers with identical order, values,
   * faults, fuel, and explicit-stack discipline (INV-STACK-001..005,
   * INV-RTS-002 unchanged: no safe point, VarHandle ordering, or
   * black-hole state sits between the outlined boundary and its inline
   * twin). Hot callers keep one call per cold event (never taken at steady
   * state, so C2 keeps it outlined) and straight-line hot bodies. No new
   * flags; no benchmark, symbol, or constant special-casing (INV-QUAL-006).
   *
   * <p>Note [B3 RTS Scheduler Core Perf]
   * ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
   * Perf Wave B3 keeps every hot entry in the RTS apply/capability/park/
   * counter core ({@link Apply}, {@link ApplyFrame}, {@link ApStack},
   * {@link ApStackValOps}, {@link AllocationCharge}, {@link
   * AllocationCounterOps}, {@link AnnotateStackOps}, {@link Blocker},
   * {@link BoundTaskPark}, {@link BoundThread}, {@link CancelResult},
   * {@link Capability}, {@link CaptureFrame}, {@link CausalJfrTelemetry})
   * at most 325 bytes of HotSpot C2 {@code FreqInlineSize} bytecode, with
   * zero {@code invokedynamic} string concatenation on every hot entry and
   * every checked helper: all fault/throw/diagnostic rendering is outlined
   * into cold helpers built with zero-indy {@code String.concat} chains
   * (never {@code +}), hot scratch allocations are pre-sized or hoisted,
   * and refusal classes/messages plus JMM/safe-point/INV-STACK-001
   * discipline are byte-identical.
   */
  static int wordCountOf(Pap pap) {
    // W294: flat arms only (see Note [W294 Lane-Table Slimming] below).
    return switch (pap.shapeTag) {
      case Pap.TAG_C0, Pap.TAG_R1, Pap.TAG_R2 -> 0;
      case Pap.TAG_W1, Pap.TAG_W1R1, Pap.TAG_W1R2 -> 1;
      case Pap.TAG_W2, Pap.TAG_W2R1, Pap.TAG_W2R2 -> 2;
      default -> wordCountSlow(pap);
    };
  }

  /** W294 cold arm of {@link #wordCountOf}: array-backed length or virtual fallback. */
  private static int wordCountSlow(Pap pap) {
    return pap.shapeTag == Pap.TAG_N ? ((Pap.N) pap).words.length : pap.wordCount();
  }

  /**
   * W42: reference-lane twin of {@link #wordCountOf}; see Note [W42 Pap
   * Saturation Fast Path] in {@link Pap}.
   */
  static int refCountOf(Pap pap) {
    // W294: flat arms only (see Note [W294 Lane-Table Slimming] below).
    return switch (pap.shapeTag) {
      case Pap.TAG_C0, Pap.TAG_W1, Pap.TAG_W2 -> 0;
      case Pap.TAG_R1, Pap.TAG_W1R1, Pap.TAG_W2R1 -> 1;
      case Pap.TAG_R2, Pap.TAG_W1R2, Pap.TAG_W2R2 -> 2;
      default -> refCountSlow(pap);
    };
  }

  /** W294 cold arm of {@link #refCountOf}: array-backed length or virtual fallback. */
  private static int refCountSlow(Pap pap) {
    return pap.shapeTag == Pap.TAG_N ? ((Pap.N) pap).refs.length : pap.refCount();
  }

  /*
   * Note [W294 Lane-Table Slimming and Shared Saturation Tail]
   * ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
   * The count/reps/descriptor tables above carried their array-backed
   * (TAG_N) and the descriptor table its nine flat arms inline (88/155/71B),
   * and the four two-argument enterSaturated* tails each repeated the
   * checking-fill + next-upgrade + fuel tail. The N arms now ride
   * wordCountSlow/refCountSlow/argRepsSlow twins, infoOf is one unsigned
   * tag-range test (flat tags are exactly 0..8; TAG_N and every forward tag
   * keep the virtual info() fallback, corrupt negative tags mask above 8
   * and also fall back), and the four tails share finishSaturated
   * (clearR0 preserves enterSaturatedWW's fast-lane r[0] clear exactly).
   * Same values, same order, same fills, same fuel debit: pure code-shape
   * motion so the hot tables and saturation entries stay comfortably
   * under Graal/C2 inline thresholds at the higher-order-PAP call sites
   * (INV-STACK-001..005, INV-QUAL-004/006 unchanged; no new flags).
   */

  /**
   * Out-of-range indices fall back to the virtual accessor so the thrown
   * {@link IndexOutOfBoundsException} is exactly the subclass one; every
   * in-repo call site passes an in-range index (guarded by the counts above).
   *
   * <p>W43: package-visible (like the count readers above) so the
   * {@link ApplyBootstrap} PIC fast paths read this exact jump table instead
   * of a second inline copy; behavior is identical to the accessors.
   */
  static long wordAt(Pap pap, int index) {
    // See Note [B3 Cold-Path Outlining for C2/Graal]: flat arms only.
    return switch (pap.shapeTag) {
      case Pap.TAG_W1 -> index == 0 ? ((Pap.W1) pap).w0 : wordAtSlow(pap, index);
      case Pap.TAG_W2 ->
          index == 0 ? ((Pap.W2) pap).w0 : index == 1 ? ((Pap.W2) pap).w1 : wordAtSlow(pap, index);
      case Pap.TAG_W1R1 -> index == 0 ? ((Pap.W1R1) pap).w0 : wordAtSlow(pap, index);
      case Pap.TAG_W1R2 -> index == 0 ? ((Pap.W1R2) pap).w0 : wordAtSlow(pap, index);
      case Pap.TAG_W2R1 ->
          index == 0 ? ((Pap.W2R1) pap).w0 : index == 1 ? ((Pap.W2R1) pap).w1 : wordAtSlow(pap, index);
      case Pap.TAG_W2R2 ->
          index == 0 ? ((Pap.W2R2) pap).w0 : index == 1 ? ((Pap.W2R2) pap).w1 : wordAtSlow(pap, index);
      default -> wordAtSlow(pap, index);
    };
  }

  /**
   * B3 cold arm of {@link #wordAt}: the array-backed ({@code N}) read and
   * the virtual fallback for forward-compat tags and every out-of-range
   * index (which throws exactly the subclass exception, as before). Never
   * taken for flat in-range reads, so C2 keeps it out of the hot line.
   */
  private static long wordAtSlow(Pap pap, int index) {
    if (pap.shapeTag == Pap.TAG_N) {
      return ((Pap.N) pap).words[index];
    }
    return pap.wordAt(index);
  }

  /** W43: shared with {@link ApplyBootstrap}; see {@link #wordAt}. */
  static Object refAt(Pap pap, int index) {
    // See Note [B3 Cold-Path Outlining for C2/Graal]: flat arms only.
    return switch (pap.shapeTag) {
      case Pap.TAG_R1 -> index == 0 ? ((Pap.R1) pap).r0 : refAtSlow(pap, index);
      case Pap.TAG_R2 ->
          index == 0 ? ((Pap.R2) pap).r0 : index == 1 ? ((Pap.R2) pap).r1 : refAtSlow(pap, index);
      case Pap.TAG_W1R1 -> index == 0 ? ((Pap.W1R1) pap).r0 : refAtSlow(pap, index);
      case Pap.TAG_W2R1 -> index == 0 ? ((Pap.W2R1) pap).r0 : refAtSlow(pap, index);
      case Pap.TAG_W1R2 ->
          index == 0 ? ((Pap.W1R2) pap).r0 : index == 1 ? ((Pap.W1R2) pap).r1 : refAtSlow(pap, index);
      case Pap.TAG_W2R2 ->
          index == 0 ? ((Pap.W2R2) pap).r0 : index == 1 ? ((Pap.W2R2) pap).r1 : refAtSlow(pap, index);
      default -> refAtSlow(pap, index);
    };
  }

  /**
   * B3 cold arm of {@link #refAt}: the array-backed ({@code N}) read and
   * the virtual fallback for forward-compat tags and every out-of-range
   * index (which throws exactly the subclass exception, as before). Never
   * taken for flat in-range reads, so C2 keeps it out of the hot line.
   */
  private static Object refAtSlow(Pap pap, int index) {
    if (pap.shapeTag == Pap.TAG_N) {
      return ((Pap.N) pap).refs[index];
    }
    return pap.refAt(index);
  }

  /** W289: package-visible so {@link Pap} tails reuse this tableswitch. */
  static byte[] argRepsOf(Pap pap) {
    return switch (pap.shapeTag) {
      case Pap.TAG_C0 -> Pap.canonicalReps(0, 0);
      case Pap.TAG_W1 -> Pap.canonicalReps(0, 1);
      case Pap.TAG_W2 -> Pap.canonicalReps(0, 2);
      case Pap.TAG_R1 -> Pap.canonicalReps(1, 1);
      case Pap.TAG_R2 -> Pap.canonicalReps(0b11, 2);
      case Pap.TAG_W1R1 -> ((Pap.W1R1) pap).reps;
      case Pap.TAG_W1R2 -> ((Pap.W1R2) pap).reps;
      case Pap.TAG_W2R1 -> ((Pap.W2R1) pap).reps;
      case Pap.TAG_W2R2 -> ((Pap.W2R2) pap).reps;
      default -> argRepsSlow(pap);
    };
  }

  /** W294 cold arm of {@link #argRepsOf} (See Note [W294 Lane-Table Slimming]). */
  private static byte[] argRepsSlow(Pap pap) {
    return pap.shapeTag == Pap.TAG_N ? ((Pap.N) pap).argReps() : pap.argReps();
  }

  /** W43: shared with {@link ApplyBootstrap}; see {@link #wordAt}. */
  static void copyWordsInto(Pap pap, long[] dst, int dstPos) {
    // See Note [B3 Cold-Path Outlining for C2/Graal]: flat arms only.
    switch (pap.shapeTag) {
      case Pap.TAG_C0, Pap.TAG_R1, Pap.TAG_R2 -> {}
      case Pap.TAG_W1 -> dst[dstPos] = ((Pap.W1) pap).w0;
      case Pap.TAG_W2 -> {
        Pap.W2 w = (Pap.W2) pap;
        dst[dstPos] = w.w0;
        dst[dstPos + 1] = w.w1;
      }
      case Pap.TAG_W1R1 -> dst[dstPos] = ((Pap.W1R1) pap).w0;
      case Pap.TAG_W1R2 -> dst[dstPos] = ((Pap.W1R2) pap).w0;
      case Pap.TAG_W2R1 -> {
        Pap.W2R1 w = (Pap.W2R1) pap;
        dst[dstPos] = w.w0;
        dst[dstPos + 1] = w.w1;
      }
      case Pap.TAG_W2R2 -> {
        Pap.W2R2 w = (Pap.W2R2) pap;
        dst[dstPos] = w.w0;
        dst[dstPos + 1] = w.w1;
      }
      default -> copyWordsIntoSlow(pap, dst, dstPos);
    }
  }

  /**
   * B3 cold arm of {@link #copyWordsInto}: the array-backed ({@code N})
   * bulk copy and the virtual fallback for forward-compat tags. Same bytes,
   * same order, same no-op on empty lanes.
   */
  private static void copyWordsIntoSlow(Pap pap, long[] dst, int dstPos) {
    if (pap.shapeTag == Pap.TAG_N) {
      long[] w = ((Pap.N) pap).words;
      if (w.length > 0) {
        System.arraycopy(w, 0, dst, dstPos, w.length);
      }
      return;
    }
    pap.copyWordsInto(dst, dstPos);
  }

  /** W43: shared with {@link ApplyBootstrap}; see {@link #wordAt}. */
  static void copyRefsInto(Pap pap, Object[] dst, int dstPos) {
    // See Note [B3 Cold-Path Outlining for C2/Graal]: flat arms only.
    switch (pap.shapeTag) {
      case Pap.TAG_C0, Pap.TAG_W1, Pap.TAG_W2 -> {}
      case Pap.TAG_R1 -> dst[dstPos] = ((Pap.R1) pap).r0;
      case Pap.TAG_R2 -> {
        Pap.R2 r = (Pap.R2) pap;
        dst[dstPos] = r.r0;
        dst[dstPos + 1] = r.r1;
      }
      case Pap.TAG_W1R1 -> dst[dstPos] = ((Pap.W1R1) pap).r0;
      case Pap.TAG_W2R1 -> dst[dstPos] = ((Pap.W2R1) pap).r0;
      case Pap.TAG_W1R2 -> {
        Pap.W1R2 r = (Pap.W1R2) pap;
        dst[dstPos] = r.r0;
        dst[dstPos + 1] = r.r1;
      }
      case Pap.TAG_W2R2 -> {
        Pap.W2R2 r = (Pap.W2R2) pap;
        dst[dstPos] = r.r0;
        dst[dstPos + 1] = r.r1;
      }
      default -> copyRefsIntoSlow(pap, dst, dstPos);
    }
  }

  /**
   * B3 cold arm of {@link #copyRefsInto}: the array-backed ({@code N})
   * bulk copy and the virtual fallback for forward-compat tags. Same bytes,
   * same order, same no-op on empty lanes.
   */
  private static void copyRefsIntoSlow(Pap pap, Object[] dst, int dstPos) {
    if (pap.shapeTag == Pap.TAG_N) {
      Object[] r = ((Pap.N) pap).refs;
      if (r.length > 0) {
        System.arraycopy(r, 0, dst, dstPos, r.length);
      }
      return;
    }
    pap.copyRefsInto(dst, dstPos);
  }

  /** W289: package-visible so {@link Pap} tails reuse this tableswitch. */
  static Info infoOf(Pap pap) {
    // W294: flat tags are exactly 0..8 (TAG_W2R2); the unsigned mask keeps
    // TAG_N, forward tags, and corrupt negative tags on the virtual fallback.
    return (pap.shapeTag & 0xFF) <= Pap.TAG_W2R2 ? Pap.derivedInfo(pap.fun) : pap.info();
  }

  /**
   * Resolve an evaluated-thunk target to its {@link Pap} without pushing
   * frames (W9-4 {@code INDIRECTION -> Pap} shortcut). Walks a bounded chain
   * of evaluated ({@link Thunk#INDIRECTION}) thunks with acquire reads (the
   * writer's release pair in {@link Thunk#publish}), stopping at the first
   * non-thunk payload: a {@link Pap} resolves, anything else ({@link Con},
   * {@link ApStack}, a raise closure, a torn plant read) falls back to the
   * slow path. Unevaluated and black-holed thunks never resolve here. The
   * hop bound also caps cyclic indirection chains; they fall back cleanly.
   *
   * <p>Requires the same async/checking discipline as {@link #drainGateOpen}
   * plus non-mutating headroom for the slow path's <em>peak</em> reserve
   * across every hop: {@code wNeed}/{@code rNeed} is the maximum, over hop 0
   * (the multi-argument push) and every later hop (one popped apply frame
   * plus the unary {@code enterThenApply*} reserve), of the additional slots
   * each reserve needs beyond the entry depths. Both the current segment and
   * the logical limit must hold the peak. When the peak fits the current
   * banks, every slow-path reserve along the chain finds its need inside
   * those banks: either the banks already exceed one segment (spilling is
   * then disabled outright) or the need sits inside the segment too (so the
   * spill trigger is false). The shared reserve path hence returns before
   * spilling, and with a spill impossible the limit check charges no link
   * pair — the plain depth-plus-peak check is exactly the slow path's worst
   * case. A taken shortcut therefore implies the slow path would have
   * reached the same {@link Pap} with no spill and no overflow; near the
   * boundary we simply fall back (zero cost in normal execution, where
   * segments hold at least 1024 slots). Each resolved hop debits one fuel
   * unit so repeated shortcuts cannot spin without yielding.
   *
   * <p>Per-entry peaks (words, refs) beyond the entry depths, derived from
   * the {@code f.reserve} calls in the two-argument push sites and in {@link
   * #enterThenApplyWord}, {@link #enterThenApplyRef} and {@link
   * #enterThenApplyVoid} (the final {@code Pap} steps reserve nothing):
   * <ul>
   *   <li>{@code applyWord} (1, 2): hop 0 reserves (1, 2); each later hop
   *       pops its frame back to the entry depths and reserves (1, 2).</li>
   *   <li>{@code applyRef} (0, 3): hop 0 reserves (0, 3); each later hop
   *       pops its frame back to the entry depths and reserves (0, 3).</li>
   *   <li>{@code applyVoid} (0, 1): hop 0 reserves (0, 1); each later hop
   *       pops its frame back to the entry depths and reserves (0, 1).</li>
   *   <li>{@code applyRR} (0, 5): hop 0 reserves (0, 4); each later hop
   *       sits 2 refs above entry (one un-popped frame) and reserves
   *       (0, 3).</li>
   *   <li>{@code applyRW} (1, 4): hop 0 reserves (1, 3); each later hop
   *       sits at words +1 / refs +1 and reserves (0, 3).</li>
   *   <li>{@code applyWR} (1, 4): hop 0 reserves (1, 3); each later hop
   *       sits at words +0 / refs +2 and reserves (1, 2).</li>
   *   <li>{@code applyWW} (2, 3): hop 0 reserves (2, 2); each later hop
   *       sits at words +1 / refs +1 and reserves (1, 2).</li>
   * </ul>
   *
   * @return the resolved {@link Pap}, or {@code null} to take the slow path
   */
  static Pap resolveIndirectionPap(Fiber f, Thunk thunk, int wNeed, int rNeed) {
    if (!drainGateOpen(f)) {
      return null;
    }
    // Non-mutating peak headroom for the whole slow path (fused probe, see
    // Note [W278 Fused Indirection Headroom Probe] in Fiber): the logical
    // limit must hold depth plus peak, and the current segment banks must
    // hold the peak outright (then no hop can spill or grow; see above).
    if (!f.indirectionHeadroom(wNeed, rNeed)) {
      return null;
    }
    // W281: one poll per chase, plain fast lane / acquire slow lane
    // (See Note [W281 Poll-Hoisted Pap Chase] in Thunk); the (i + 1)
    // fuel debit on a Pap hit is unchanged.
    return Thunk.chasePapPayload(thunk, f, true, INDIRECTION_HOPS);
  }

  /**
   * Wave 30E: non-mutating settled-{@code Thunk} indirection peek for the
   * {@link ApplyBootstrap} {@code invokedynamic} PIC guards. Checks the exact
   * same preconditions as {@link #resolveIndirectionPap} and walks up to
   * {@link #INDIRECTION_HOPS} settled {@code t.stateAcquire() == Thunk.INDIRECTION}
   * hops, returning the {@link Pap} payload (or continuing through a {@link
   * Thunk} payload), else {@code null}. Never mutates {@code f.fuel}: {@code
   * MethodHandles.guardWithTest} predicates must not consume fuel when a
   * guard misses.
   */
  static Pap peekIndirectionPap(Fiber f, Thunk thunk, int wNeed, int rNeed) {
    if (!drainGateOpen(f)) {
      return null;
    }
    if (!f.indirectionHeadroom(wNeed, rNeed)) {
      return null;
    }
    // W281: same fused chase as resolve, without the fuel debit
    // (See Note [W281 Poll-Hoisted Pap Chase] in Thunk).
    return Thunk.chasePapPayload(thunk, f, false, INDIRECTION_HOPS);
  }

  /**
   * Drain contiguous {@link ApplyFrame}s on top of {@code f} for a
   * {@link Pap} with {@code arityLeft > 1} plus one head argument of the
   * given lane kind.
   *
   * <ul>
   *   <li>Enough frames to saturate: pop them and enter the function in
   *       place (the old {@code enterFromStack} path).</li>
   *   <li>A shorter run of {@code k >= 1} frames: pop them and return one
   *       combined PAP holding head plus all {@code k} arguments.</li>
   *   <li>No drainable frames, or the gate closed: {@code -1} (caller falls
   *       back to the single-argument path).</li>
   * </ul>
   *
   * <p>Saturating enters with {@link Abi#CONTINUE} (or {@link Abi#YIELD} on
   * fuel exhaustion); the combined PAP returns {@link Abi#RETURN} with the
   * PAP in {@code f.r[0]}, exactly as sequential single-argument applies
   * would after the same frames drain one bounce at a time.
   */
  static int drainApply(Fiber f, Pap pap, int headKind, long headW, Object headR) {
    int need = pap.arityLeft - 1;
    if (need <= 0 || !drainGateOpen(f)) {
      return -1;
    }
    int bad = checkPapApply(f, pap);
    if (bad >= 0) {
      return bad;
    }
    int k = f.contiguousApplyFrameCount(need);
    if (k >= need) {
      if (!drainedImageFits(f, pap, headKind, need)) {
        return faultMalformedPap(f, pap);
      }
      int st = Pap.enterFromStack(f, pap, headKind, headW, headR);
      // A negative status means the saturated image overflows the register
      // file: keep the legacy single-step fallback (unchanged behavior),
      // never a partial fold (it would demand arityLeft 0).
      return st;
    }
    if (k >= 1) {
      f.r[0] = combineDrained(f, pap, headKind, headW, headR, k);
      return Abi.RETURN;
    }
    return -1;
  }

  /**
   * Exact saturated-image proof for the drain arm (See Note [W305 Malformed
   * Pap Saturation Guard]): walks the top {@code need} apply frames without
   * mutating (the same top-down walk {@code Pap.enterFromStack} pops with:
   * ref frames carry one ref lane, word frames one word lane, void/other
   * marker frames none) and requires captures plus head plus frame lanes
   * to land exactly on the resolved function's physical lane totals.
   */
  private static boolean drainedImageFits(Fiber f, Pap pap, int headKind, int need) {
    Info eff = pap.resolvedFun();
    int w = wordCountOf(pap) + (headKind == HEAD_WORD ? 1 : 0);
    int r = refCountOf(pap) + (headKind == HEAD_REF ? 1 : 0);
    Info refFrame = ApplyFrame.ref();
    Info wordFrame = ApplyFrame.word();
    int p = f.rsp;
    Object[] stackR = f.rs;
    for (int i = 0; i < need; i++) {
      if (p < 1) {
        return false;
      }
      Object top = stackR[p - 1];
      if (top == refFrame) {
        if (p < 2) {
          return false;
        }
        r++;
        p -= 2;
      } else if (top == wordFrame) {
        w++;
        p -= 1;
      } else {
        p -= 1;
      }
    }
    return w == eff.wordArgs && r == eff.refArgs;
  }

  /**
   * Pop {@code k} contiguous {@link ApplyFrame}s (top first) and fold them
   * with the head argument into one combined PAP. Requires {@code
   * 1 <= k <= pap.arityLeft - 2}, so the result stays undersaturated.
   * Argument order (head, then top-down pops) and lane/rep correspondence
   * match sequential {@link Pap#applyWord}/{@link Pap#applyRef}/{@link
   * Pap#applyVoid} exactly: word lanes append in pop order, ref lanes append
   * in pop order, and the rep vector interleaves them in application order
   * (marker-only void frames consume a formal with no lane and no rep).
   */
  static Pap combineDrained(Fiber f, Pap pap, int headKind, long headW, Object headR, int k) {
    // W9-4: the dominant undersaturated shapes fold with plain stack locals
    // and allocate only the final lanes (zero scratch arrays). Order (head,
    // then top-down pops) and lane/rep correspondence match the general loop.
    if (k == 1) {
      return combineDrained1(f, pap, headKind, headW, headR);
    }
    if (k == 2) {
      return combineDrained2(f, pap, headKind, headW, headR);
    }
    // W10-2: unrolled zero-scratch folds for the next two depths; k >= 5
    // keeps the general loop (rare deep stacks).
    if (k == 3) {
      return combineDrained3(f, pap, headKind, headW, headR);
    }
    if (k == 4) {
      return combineDrained4(f, pap, headKind, headW, headR);
    }
    // W43-7: rare deep stacks (k >= 5) ride the out-of-line general loop so
    // the hot 1..4 dispatch stays under C2 FreqInlineSize (325 B) and keeps
    // its inline budget for drainApply. Same pop order, same lane/rep order,
    // same adopt contract as the inline body it replaces.
    return combineDrainedGeneral(f, pap, headKind, headW, headR, k);
  }

  /**
   * W289 cold refusal for {@link #combineDrainedGeneral}: a drained frame run
   * whose shape or depth does not match {@code k} (corrupt or hand-built
   * stack). Thrown from the non-mutating pre-pass, before any pop, so the
   * explicit stack is left exactly as found (INV-STACK-001/002/003).
   */
  private static IllegalStateException drainedFrameFault() {
    return new IllegalStateException("drained ApplyFrame run is malformed or under-depth");
  }

  /**
   * W43-7 out-of-line general fold for {@link #combineDrained} deep stacks
   * ({@code k >= 5}, rare); W289 makes it zero-scratch (see the body note).
   * Byte-identical semantics to the former scratch-array tail: pops
   * {@code k} contiguous {@link ApplyFrame}s top-down, appends word/ref
   * lanes in pop order with the head argument first, replays the rep
   * suffix in application order (canonical table for short totals, grown
   * array past it; the unbounded suffix is never packed into an int
   * bitmask), and adopts the fresh lanes. Explicit-stack traffic only
   * ({@code topInfo}/{@code popR}/{@code popW} after the read-only
   * pre-pass); no VarHandle ordering, safepoint, or black-hole state
   * involved (INV-STACK-001/002/003 unchanged).
   */
  private static Pap combineDrainedGeneral(
      Fiber f, Pap pap, int headKind, long headW, Object headR, int k) {
    // W289 zero-scratch fold: a non-mutating pre-pass over the current
    // segment's ref bank classifies the k frames top-down (the pop order),
    // counts both lanes, and accumulates the rep suffix. Only the exact
    // final lanes are then allocated and the pops store straight into
    // them: no kinds/wVals/rVals scratch arrays (the former k>=5 tail
    // allocated three). Bounds are proven before the first pop: every
    // frame must sit inside the segment (ref frames need their argument
    // slot) and the logical depths must cover the run, so a malformed
    // stack refuses fail-closed with the stack untouched instead of
    // faulting half-drained. Application order (head, then top-down
    // pops), lane/rep correspondence, canonical reps for total <= 8, and
    // the unbounded-suffix element fill past it are unchanged.
    Info refFrame = ApplyFrame.ref();
    Info wordFrame = ApplyFrame.word();
    Info voidFrame = ApplyFrame.voidFrame();
    Object[] stackR = f.rs;
    int p = f.rsp;
    int wNew = 0;
    int rNew = 0;
    int suffixMask = headKind == HEAD_REF ? 1 : 0;
    int suffixBit = headKind == HEAD_VOID ? 0 : 1;
    int addLen = suffixBit;
    for (int i = 0; i < k; i++) {
      if (p < 1) {
        throw drainedFrameFault();
      }
      Object top = stackR[p - 1];
      if (top == refFrame) {
        if (p < 2) {
          throw drainedFrameFault();
        }
        p -= 2;
        rNew++;
        suffixMask |= 1 << suffixBit;
        suffixBit++;
        addLen++;
      } else if (top == wordFrame) {
        p -= 1;
        wNew++;
        suffixBit++;
        addLen++;
      } else if (top == voidFrame) {
        p -= 1;
      } else {
        throw drainedFrameFault();
      }
    }
    if (f.depthRefs() < rNew + k || f.depthWords() < wNew) {
      throw drainedFrameFault();
    }
    // Flat-preserving lanes; adopt keeps flat shapes flat (see grownWords).
    byte[] pa = argRepsOf(pap);
    long[] nw = grownWords(pap, wNew + (headKind == HEAD_WORD ? 1 : 0));
    Object[] nr = grownRefs(pap, rNew + (headKind == HEAD_REF ? 1 : 0));
    // W10-2: canonical reps (zero byte[] allocation for total <= 8). The
    // unbounded suffix (k >= 5, total > 8) is never packed into an int
    // bitmask: Java int shifts wrap mod 32, so lane 32+ would decode to
    // the wrong rep; longer totals fill the fresh array element-by-element
    // during the pop loop below (suffixMask is only read on the short arm).
    boolean canonical = pa.length + addLen <= Pap.CANONICAL_REPS_MAX_LEN;
    byte[] na = canonical ? Pap.concatReps(pa, suffixMask, addLen) : growReps(pa, addLen);
    int wi = wordCountOf(pap);
    int ri = refCountOf(pap);
    int np = pa.length;
    if (headKind == HEAD_WORD) {
      nw[wi++] = headW;
      if (!canonical) {
        na[np++] = Abi.REP_INT;
      }
    } else if (headKind == HEAD_REF) {
      nr[ri++] = headR;
      if (!canonical) {
        na[np++] = Abi.REP_REF;
      }
    }
    for (int i = 0; i < k; i++) {
      Info top = f.topInfo();
      f.popR();
      if (top == refFrame) {
        nr[ri++] = f.popR();
        if (!canonical) {
          na[np++] = Abi.REP_REF;
        }
      } else if (top == wordFrame) {
        nw[wi++] = f.popW();
        if (!canonical) {
          na[np++] = Abi.REP_INT;
        }
      }
    }
    // W7-3: nw/nr/na are freshly allocated above and never escape: adopt.
    // W9-4: zero-growth lanes are shared, never cloned (adopt stores them by
    // reference; post-seal PAP payloads are never mutated).
    return Pap.adopt(infoOf(pap), pap.fun, nw, nr, na, pap.arityLeft - 1 - k);
  }

  /**
   * W9-4 zero-scratch fold of head plus one stacked frame. Allocates only
   * the final lanes; a lane with zero added arguments shares the source
   * array (canonicalized to the shared empty instance when empty) instead
   * of cloning it.
   */
  private static Pap combineDrained1(Fiber f, Pap pap, int headKind, long headW, Object headR) {
    Info refFrame = ApplyFrame.ref();
    Info wordFrame = ApplyFrame.word();
    Info top = f.topInfo();
    f.popR();
    int k0;
    long w0 = 0L;
    Object r0 = null;
    if (top == refFrame) {
      r0 = f.popR();
      k0 = HEAD_REF;
    } else if (top == wordFrame) {
      w0 = f.popW();
      k0 = HEAD_WORD;
    } else {
      k0 = HEAD_VOID;
    }
    // W280: the lane/rep tail rides the shared foldDrained with void
    // second/third lanes (they append nothing and extend no rep), exactly
    // as combineDrained2 does. aritySub 2 consumes head plus k0, so the
    // folded image, lane sharing, canonical reps, and adopt arity are
    // identical to the former inline tail, while this hot entry drops
    // comfortably under C2/Graal FreqInlineSize (325 B). Explicit-stack
    // pops above are unchanged (INV-STACK-001/002/003).
    return foldDrained(
        f, pap, headKind, headW, headR, k0, w0, r0, HEAD_VOID, 0L, null, HEAD_VOID, 0L, null, 2);
  }

  /**
   * W9-4 zero-scratch fold of head plus two stacked frames (top-down
   * {@code k0} then {@code k1}). Lane sharing matches {@link
   * #combineDrained1}.
   */
  private static Pap combineDrained2(Fiber f, Pap pap, int headKind, long headW, Object headR) {
    // W43-28: the two frame pops stay inline (the hot essence); the
    // four-argument lane/rep tail rides the shared foldDrained with a void
    // fourth lane, exactly as combineDrained3 does with a live one. A void
    // lane appends nothing and extends no rep, and aritySub 3 consumes
    // head plus k0/k1, so the result is identical to the former inline
    // tail while the hot entry stays under C2 FreqInlineSize (325 B).
    Info refFrame = ApplyFrame.ref();
    Info wordFrame = ApplyFrame.word();
    Info top0 = f.topInfo();
    f.popR();
    int k0;
    long w0 = 0L;
    Object r0 = null;
    if (top0 == refFrame) {
      r0 = f.popR();
      k0 = HEAD_REF;
    } else if (top0 == wordFrame) {
      w0 = f.popW();
      k0 = HEAD_WORD;
    } else {
      k0 = HEAD_VOID;
    }
    Info top1 = f.topInfo();
    f.popR();
    int k1;
    long w1 = 0L;
    Object r1 = null;
    if (top1 == refFrame) {
      r1 = f.popR();
      k1 = HEAD_REF;
    } else if (top1 == wordFrame) {
      w1 = f.popW();
      k1 = HEAD_WORD;
    } else {
      k1 = HEAD_VOID;
    }
    return foldDrained(f, pap, headKind, headW, headR, k0, w0, r0, k1, w1, r1, HEAD_VOID, 0L, null, 3);
  }

  /**
   * W10-2 zero-scratch fold of head plus three stacked frames (top-down
   * {@code k0}, {@code k1}, {@code k2}). Lane sharing and application order
   * match {@link #combineDrained1}; reps are canonical (zero allocation for
   * total {@code <= 8}).
   */
  private static Pap combineDrained3(Fiber f, Pap pap, int headKind, long headW, Object headR) {
    Info refFrame = ApplyFrame.ref();
    Info wordFrame = ApplyFrame.word();
    long w0 = 0L;
    long w1 = 0L;
    long w2 = 0L;
    Object r0 = null;
    Object r1 = null;
    Object r2 = null;
    Info top0 = f.topInfo();
    f.popR();
    int k0;
    if (top0 == refFrame) {
      r0 = f.popR();
      k0 = HEAD_REF;
    } else if (top0 == wordFrame) {
      w0 = f.popW();
      k0 = HEAD_WORD;
    } else {
      k0 = HEAD_VOID;
    }
    Info top1 = f.topInfo();
    f.popR();
    int k1;
    if (top1 == refFrame) {
      r1 = f.popR();
      k1 = HEAD_REF;
    } else if (top1 == wordFrame) {
      w1 = f.popW();
      k1 = HEAD_WORD;
    } else {
      k1 = HEAD_VOID;
    }
    Info top2 = f.topInfo();
    f.popR();
    int k2;
    if (top2 == refFrame) {
      r2 = f.popR();
      k2 = HEAD_REF;
    } else if (top2 == wordFrame) {
      w2 = f.popW();
      k2 = HEAD_WORD;
    } else {
      k2 = HEAD_VOID;
    }
    return foldDrained(f, pap, headKind, headW, headR, k0, w0, r0, k1, w1, r1, k2, w2, r2, 4);
  }

  /**
   * W10-2 zero-scratch fold of head plus four stacked frames (top-down
   * {@code k0}..{@code k3}). Same order, sharing and canonical-reps
   * discipline as {@link #combineDrained3}.
   */
  private static Pap combineDrained4(Fiber f, Pap pap, int headKind, long headW, Object headR) {
    // W280: the four frame pops ride one shared helper (non-escaping
    // holder, scalarized by escape analysis) so this hot entry stays
    // comfortably under C2/Graal FreqInlineSize (325 B). Pop order, lane
    // decode, and the foldDrained/foldOneMore tail are unchanged
    // (INV-STACK-001/002/003).
    Info refFrame = ApplyFrame.ref();
    Info wordFrame = ApplyFrame.word();
    PoppedFrame p0 = popDrainedFrame(f, refFrame, wordFrame);
    PoppedFrame p1 = popDrainedFrame(f, refFrame, wordFrame);
    PoppedFrame p2 = popDrainedFrame(f, refFrame, wordFrame);
    PoppedFrame p3 = popDrainedFrame(f, refFrame, wordFrame);
    Pap folded =
        foldDrained(
            f, pap, headKind, headW, headR,
            p0.kind, p0.w, p0.r, p1.kind, p1.w, p1.r, p2.kind, p2.w, p2.r, 4);
    return foldOneMore(folded, p3.kind, p3.w, p3.r);
  }

  /** One popped drained frame (W280 holder for {@link #popDrainedFrame}). */
  private static final class PoppedFrame {
    int kind = HEAD_VOID;
    long w;
    Object r;
  }

  /**
   * Pop one {@link ApplyFrame} (top first) and decode its lane, exactly as
   * the former inline pop blocks in {@link #combineDrained4} did: the Info
   * on top is discarded, then the ref/word lane below it is read (void
   * frames carry no lane). Explicit-stack traffic only.
   */
  private static PoppedFrame popDrainedFrame(Fiber f, Info refFrame, Info wordFrame) {
    Info top = f.topInfo();
    f.popR();
    PoppedFrame out = new PoppedFrame();
    if (top == refFrame) {
      out.r = f.popR();
      out.kind = HEAD_REF;
    } else if (top == wordFrame) {
      out.w = f.popW();
      out.kind = HEAD_WORD;
    }
    return out;
  }

  /**
   * Shared tail of the unrolled {@code k = 3} / {@code k = 4} folds: appends
   * head plus {@code k0..k2} to fresh lanes with canonical reps. {@code
   * aritySub} is the total arity consumed including the head (4 for {@code
   * k = 3}). The {@code k = 4} path folds the first four of its five
   * arguments here and appends the last via {@link #foldOneMore}.
   */
  private static Pap foldDrained(
      Fiber f,
      Pap pap,
      int headKind,
      long headW,
      Object headR,
      int k0,
      long w0,
      Object r0,
      int k1,
      long w1,
      Object r1,
      int k2,
      long w2,
      Object r2,
      int aritySub) {
    // Flat-preserving lanes; adopt keeps flat shapes flat (see grownWords).
    byte[] pa = argRepsOf(pap);
    long[] nw =
        grownWords(
            pap,
            (headKind == HEAD_WORD ? 1 : 0) + (k0 == HEAD_WORD ? 1 : 0) + (k1 == HEAD_WORD ? 1 : 0)
                + (k2 == HEAD_WORD ? 1 : 0));
    Object[] nr =
        grownRefs(
            pap,
            (headKind == HEAD_REF ? 1 : 0) + (k0 == HEAD_REF ? 1 : 0) + (k1 == HEAD_REF ? 1 : 0)
                + (k2 == HEAD_REF ? 1 : 0));
    // See Note [B3 Cold-Path Outlining for C2/Graal]: the rep suffix rides
    // a small single-purpose helper so this shared tail stays well under
    // C2 FreqInlineSize and inlines at every combineDrainedN site.
    byte[] na = drainedSuffixReps(pa, headKind, k0, k1, k2);
    int wi = wordCountOf(pap);
    int ri = refCountOf(pap);
    // See Note [B3 Cold-Path Outlining for C2/Graal]: the two fill phases
    // ride small single-purpose helpers so this shared tail stays well
    // under C2 FreqInlineSize and inlines at every combineDrainedN site.
    storeDrainedWords(nw, wi, headKind, headW, k0, w0, k1, w1, k2, w2);
    storeDrainedRefs(nr, ri, headKind, headR, k0, r0, k1, r1, k2, r2);
    return Pap.adopt(infoOf(pap), pap.fun, nw, nr, na, pap.arityLeft - aritySub);
  }

  /**
   * B3 rep-suffix phase of {@link #foldDrained}: replays the application
   * order (head first, then top-down {@code k0..k2}) as a canonical rep
   * suffix over the source prefix. Marker-only void lanes consume a formal
   * with no lane and no rep, exactly as the inline sequence did; short
   * totals stay canonical (zero {@code byte[]} allocation past the result).
   */
  private static byte[] drainedSuffixReps(byte[] pa, int headKind, int k0, int k1, int k2) {
    int headLane = headKind == HEAD_VOID ? 0 : 1;
    int k0Lane = k0 == HEAD_VOID ? 0 : 1;
    int k1Lane = k1 == HEAD_VOID ? 0 : 1;
    int suffixMask =
        (headKind == HEAD_REF ? 1 : 0)
            | (k0 == HEAD_REF ? (1 << headLane) : 0)
            | (k1 == HEAD_REF ? (1 << (headLane + k0Lane)) : 0)
            | (k2 == HEAD_REF ? (1 << (headLane + k0Lane + k1Lane)) : 0);
    int suffixLen = headLane + k0Lane + k1Lane + (k2 == HEAD_VOID ? 0 : 1);
    return Pap.concatReps(pa, suffixMask, suffixLen);
  }

  /**
   * B3 word-lane phase of {@link #foldDrained}: appends the head plus
   * {@code k0..k2} word arguments to the freshly allocated {@code nw} in
   * pop order (head first, then top-down). Writes disjoint indices of a
   * caller-owned fresh array in the same order as the inline sequence it
   * replaces, so the folded image is identical and C2 inlines this small
   * helper at the single call site.
   */
  private static void storeDrainedWords(
      long[] nw, int wi, int headKind, long headW,
      int k0, long w0, int k1, long w1, int k2, long w2) {
    if (headKind == HEAD_WORD) {
      nw[wi++] = headW;
    }
    if (k0 == HEAD_WORD) {
      nw[wi++] = w0;
    }
    if (k1 == HEAD_WORD) {
      nw[wi++] = w1;
    }
    if (k2 == HEAD_WORD) {
      nw[wi] = w2;
    }
  }

  /**
   * B3 reference-lane phase of {@link #foldDrained}: the mirror of {@link
   * #storeDrainedWords} for the {@code nr} lane. Same order, same indices,
   * same identical image.
   */
  private static void storeDrainedRefs(
      Object[] nr, int ri, int headKind, Object headR,
      int k0, Object r0, int k1, Object r1, int k2, Object r2) {
    if (headKind == HEAD_REF) {
      nr[ri++] = headR;
    }
    if (k0 == HEAD_REF) {
      nr[ri++] = r0;
    }
    if (k1 == HEAD_REF) {
      nr[ri++] = r1;
    }
    if (k2 == HEAD_REF) {
      nr[ri] = r2;
    }
  }

  /**
   * Append one more drained frame argument to an already-folded PAP without
   * scratch arrays. The folded PAP's lanes are freshly allocated above and
   * never escape, so extending them in place by exactly one element is
   * sound; reps stay canonical for total {@code <= 8} via {@link
   * Pap#concatReps}.
   */
  private static Pap foldOneMore(Pap folded, int k, long w, Object r) {
    // Tableswitch reads (folded is N in practice, but the switch
    // keeps this correct for any source shape); adopt keeps flat shapes flat.
    if (k == HEAD_VOID) {
      return Pap.adopt(
          infoOf(folded),
          folded.fun,
          grownWords(folded, 0),
          grownRefs(folded, 0),
          argRepsOf(folded).length == 0 ? Pap.EMPTY_REPS : argRepsOf(folded),
          folded.arityLeft - 1);
    }
    if (k == HEAD_WORD) {
      long[] nw = grownWords(folded, 1);
      nw[wordCountOf(folded)] = w;
      byte[] na = Pap.concatReps(argRepsOf(folded), 0, 1);
      Object[] sharedRefs = grownRefs(folded, 0);
      return Pap.adopt(infoOf(folded), folded.fun, nw, sharedRefs, na, folded.arityLeft - 1);
    }
    Object[] nr = grownRefs(folded, 1);
    nr[refCountOf(folded)] = r;
    byte[] na = Pap.concatReps(argRepsOf(folded), 1, 1);
    long[] sharedWords = grownWords(folded, 0);
    return Pap.adopt(infoOf(folded), folded.fun, sharedWords, nr, na, folded.arityLeft - 1);
  }

  /**
   * Pap-aware lane growth for undersaturated folds: array-backed
   * sources keep the exact W9-4 zero-growth sharing identity (pinned by the
   * {@code w9-share-*} checks); flat sources have no backing array, so an
   * unchanged non-empty lane materializes one fresh array while an empty
   * lane still shares the singleton. Flat-fitting results adopt flat shapes.
   */
  private static long[] grownWords(Pap pap, int added) {
    int n = wordCountOf(pap);
    if (added == 0) {
      if (n == 0) {
        return Pap.EMPTY_WORDS;
      }
      long[] backing = pap.arrayWordsOrNull();
      if (backing != null && backing.length == n) {
        return backing;
      }
    }
    long[] out = new long[n + added];
    copyWordsInto(pap, out, 0);
    return out;
  }

  private static Object[] grownRefs(Pap pap, int added) {
    int n = refCountOf(pap);
    if (added == 0) {
      if (n == 0) {
        return Pap.EMPTY_REFS;
      }
      Object[] backing = pap.arrayRefsOrNull();
      if (backing != null && backing.length == n) {
        return backing;
      }
    }
    Object[] out = new Object[n + added];
    copyRefsInto(pap, out, 0);
    return out;
  }

  /**
   * Pap-aware append: fresh array holding the source lanes (via the
   * {@code tableswitch} readers above) plus {@code more} appended in order.
   * The caller passes the result to {@link Pap#adopt}, which keeps
   * flat-fitting shapes flat.
   */
  private static long[] appendWordsTo(Pap pap, long... more) {
    int n = wordCountOf(pap);
    long[] out = new long[n + more.length];
    copyWordsInto(pap, out, 0);
    System.arraycopy(more, 0, out, n, more.length);
    return out;
  }

  private static Object[] appendRefsTo(Pap pap, Object... more) {
    int n = refCountOf(pap);
    Object[] out = new Object[n + more.length];
    copyRefsInto(pap, out, 0);
    System.arraycopy(more, 0, out, n, more.length);
    return out;
  }

  /**
   * Slot-12 fused-path fixed-arity appends: the varargs overload above
   * allocates a hidden {@code Object[]} / {@code long[]} carrier on every
   * fused {@code papExtend*} call (24 B for two refs), cancelling the very
   * saving the fused path exists to deliver. These overloads copy
   * field-to-field with no carrier array; the varargs forms stay for
   * generality but the fused path must call these.
   */
  private static long[] appendWordsTo(Pap pap, long a0) {
    int n = wordCountOf(pap);
    long[] out = new long[n + 1];
    copyWordsInto(pap, out, 0);
    out[n] = a0;
    return out;
  }

  private static long[] appendWordsTo(Pap pap, long a0, long a1) {
    int n = wordCountOf(pap);
    long[] out = new long[n + 2];
    copyWordsInto(pap, out, 0);
    out[n] = a0;
    out[n + 1] = a1;
    return out;
  }

  private static long[] appendWordsTo(Pap pap, long a0, long a1, long a2) {
    int n = wordCountOf(pap);
    long[] out = new long[n + 3];
    copyWordsInto(pap, out, 0);
    out[n] = a0;
    out[n + 1] = a1;
    out[n + 2] = a2;
    return out;
  }

  private static Object[] appendRefsTo(Pap pap, Object a0) {
    int n = refCountOf(pap);
    Object[] out = new Object[n + 1];
    copyRefsInto(pap, out, 0);
    out[n] = a0;
    return out;
  }

  private static Object[] appendRefsTo(Pap pap, Object a0, Object a1) {
    int n = refCountOf(pap);
    Object[] out = new Object[n + 2];
    copyRefsInto(pap, out, 0);
    out[n] = a0;
    out[n + 1] = a1;
    return out;
  }

  private static Object[] appendRefsTo(Pap pap, Object a0, Object a1, Object a2) {
    int n = refCountOf(pap);
    Object[] out = new Object[n + 3];
    copyRefsInto(pap, out, 0);
    out[n] = a0;
    out[n + 1] = a1;
    out[n + 2] = a2;
    return out;
  }

  /**
   * W10-2 P2 lane sharing for rep arrays: like {@link #growWords}, a zero
   * addition shares the source (canonicalized to the shared empty instance
   * when empty); otherwise a fresh copy with room for {@code added} lanes.
   */
  private static byte[] growReps(byte[] base, int added) {
    if (added == 0) {
      return base.length == 0 ? Pap.EMPTY_REPS : base;
    }
    return Arrays.copyOf(base, base.length + added);
  }

  /**
   * W20-6 combined two-argument extensions: the runtime counterpart of the
   * {@code Codegen} curried-{@code Pap} fusion. Each builds the extension in
   * a single pass over the source lanes (one allocation per lane, canonical
   * reps) with no intermediate single-argument {@link Pap}: extending {@code
   * pap} by two arguments sequentially would materialize a throwaway middle
   * {@code Pap} plus its lane array and then copy both lanes again. With
   * {@code arityLeft == 2} the extension saturates and returns a {@link
   * Pap.Saturated} package (the fused {@code (f a) b} shape that saturates
   * on the very next instruction); with fewer outstanding arguments the
   * extension would oversaturate and is refused. Lane order and {@code
   * argReps} match sequential single-argument extension exactly.
   */
  static Object papExtendRR(Pap pap, Object a0, Object a1) {
    if (pap.arityLeft < 2) {
      rejectOversaturated(pap.arityLeft);
    }
    // W7-3: appended lanes are fresh; pap.words is post-seal immutable: adopt.
    // W10-2: canonical reps, zero byte[] allocation for total <= 8.
    // grownWords preserves the zero-growth sharing identity for
    // array-backed sources and materializes flat ones; adopt keeps flat shapes flat.
    long[] words = grownWords(pap, 0);
    Object[] refs = appendRefsTo(pap, a0, a1);
    if (pap.arityLeft == 2) {
      // Wave 34AJ: carry the real entry (see tryDirectVoid).
      return new Pap.Saturated(pap.resolvedFun(), words, refs);
    }
    return Pap.adopt(infoOf(pap), pap.fun, words, refs,
        Pap.concatReps(argRepsOf(pap), 0b11, 2), pap.arityLeft - 2);
  }

  /** W20-6 combined reference+word extension; see {@link #papExtendRR}. */
  static Object papExtendRW(Pap pap, Object a0, long a1) {
    if (pap.arityLeft < 2) {
      rejectOversaturated(pap.arityLeft);
    }
    // W7-3: appended lanes are fresh: adopt instead of cloning them again.
    // W10-2: canonical reps ([REF, INT] in application order), zero byte[]
    // allocation for total <= 8.
    // W11-5: Pap-aware appends (see appendRefsTo); results stay array-backed.
    long[] words = appendWordsTo(pap, a1);
    Object[] refs = appendRefsTo(pap, a0);
    if (pap.arityLeft == 2) {
      // Wave 34AJ: carry the real entry (see tryDirectVoid).
      return new Pap.Saturated(pap.resolvedFun(), words, refs);
    }
    return Pap.adopt(infoOf(pap), pap.fun, words, refs,
        Pap.concatReps(argRepsOf(pap), 0b01, 2), pap.arityLeft - 2);
  }

  /** W20-6 combined word+reference extension; see {@link #papExtendRR}. */
  static Object papExtendWR(Pap pap, long a0, Object a1) {
    if (pap.arityLeft < 2) {
      rejectOversaturated(pap.arityLeft);
    }
    // W7-3: appended lanes are fresh: adopt instead of cloning them again.
    // W10-2: canonical reps ([INT, REF] in application order), zero byte[]
    // allocation for total <= 8.
    // W11-5: Pap-aware appends (see appendRefsTo); results stay array-backed.
    long[] words = appendWordsTo(pap, a0);
    Object[] refs = appendRefsTo(pap, a1);
    if (pap.arityLeft == 2) {
      // Wave 34AJ: carry the real entry (see tryDirectVoid).
      return new Pap.Saturated(pap.resolvedFun(), words, refs);
    }
    return Pap.adopt(infoOf(pap), pap.fun, words, refs,
        Pap.concatReps(argRepsOf(pap), 0b10, 2), pap.arityLeft - 2);
  }

  /** W20-6 combined two-word extension; see {@link #papExtendRR}. */
  static Object papExtendWW(Pap pap, long a0, long a1) {
    if (pap.arityLeft < 2) {
      rejectOversaturated(pap.arityLeft);
    }
    // W7-3: appended lanes are fresh; pap.refs is post-seal immutable: adopt.
    // W10-2: canonical reps, zero byte[] allocation for total <= 8.
    // grownRefs preserves the zero-growth sharing identity for
    // array-backed sources and materializes flat ones; adopt keeps flat shapes flat.
    long[] words = appendWordsTo(pap, a0, a1);
    Object[] refs = grownRefs(pap, 0);
    if (pap.arityLeft == 2) {
      // Wave 34AJ: carry the real entry (see tryDirectVoid).
      return new Pap.Saturated(pap.resolvedFun(), words, refs);
    }
    return Pap.adopt(infoOf(pap), pap.fun, words, refs,
        Pap.concatReps(argRepsOf(pap), 0b00, 2), pap.arityLeft - 2);
  }

  /**
   * B3 cold arm of the four {@code papExtend*} guards above: the oversaturation
   * refusal (see Note [B3 Cold-Path Outlining for C2/Graal]). Never returns
   * normally; the message is byte-identical to the inline throw it replaces.
   */
  private static void rejectOversaturated(int arityLeft) {
    throw new IllegalStateException(
        "Pap extension oversaturates: arityLeft ".concat(Integer.toString(arityLeft)));
  }

  /**
   * W43-28 shared speculative-entry guard for the seven {@code tryDirect*}
   * probes below: the six gates every saturated direct-entry speculation
   * must pass, in the exact historical order (async/checking discipline
   * via {@link #directGateOpen}, stale-proxy entry resolution,
   * lane-count/arity match, scalar-shape gate, scalar-entry presence,
   * bounded-nesting grant). Returns the real
   * entry on success and {@code null} on any decline; callers fall back
   * to the register path with identical semantics. Only a callee with a
   * compiled scalar {@code $direct} entry may run now: the base {@code
   * Code.runDirect*} fallback runs the block immediately (register
   * materialization plus run), which answers the block's own status
   * instead of entering it with CONTINUE/next/fuel-1 like the {@code
   * Pap.enter} contract the saturated-apply checks pin. Hand-built and
   * wider-lane callees keep the register path with identical semantics.
   * One canonical copy keeps every probe under C2 {@code FreqInlineSize}
   * (325 B) so their callers can inline them; C2 re-inlines this small
   * pure guard at each hot site. No VarHandle ordering is involved (plain
   * reads plus the fiber-local depth grant at the same program point),
   * so INV-RTS-004 is unchanged.
   *
   * <p>Note [Saturated Direct-Entry Single-Pass Counts]: the captured
   * lane image {@code (cw, cr)} arrives precomputed from the caller
   * (every {@code tryDirect*} probe reads it once for its own lane-shape
   * dispatch anyway), so this guard derives the saturated image with two
   * integer adds instead of re-reading the sealed-{@code shapeTag}
   * tableswitch pair a second time. Likewise the async/checking gate
   * evaluates {@link #directGateOpen} once (the slow path reuses the
   * value instead of probing the pending-async deque and the inbox
   * volatile a second time). Callers keep the same probe order — the
   * counts are pure Pap-image reads with no safe point between the
   * caller read and this guard — so saturated, undersaturated, and
   * mismatched shapes take exactly the historical branches with
   * identical fuel, register, explicit-stack, and BLOCK/leaveDirect
   * discipline (INV-STACK-001..005, INV-RTS-001..004 unchanged). One
   * fail-closed hardening rides along: a null fiber used to decline
   * through the slow path in the default mode while throwing in the fast
   * mode; the single gate evaluation now throws uniformly (fail-closed
   * either way — no production path passes a null fiber).
   */
  private static Info directGuard(Fiber f, Pap pap, int cw, int cr, int addW, int addR) {
    boolean gateOpen = directGateOpen(f);
    // Wave 34AJ: resolve a stale proxy Pap so the direct-entry gate below
    // tests the real entry (upgrades pap.fun in place on the first call).
    Info eff = pap.resolvedFun();
    return directGuardKnown(f, pap, eff, cw, cr, addW, addR, gateOpen);
  }

  /**
   * See Note [B2 Single-Pass Saturation] in {@link Pap}: the caller lends
   * the precomputed async gate, the resolved entry, and the capture image,
   * so this probe performs no second {@code tableswitch} pair and no second
   * upgrade. Gate evaluation order matches {@link #directGuard} exactly
   * (gate first, then the lent resolution the caller performed right after).
   */
  static Info directGuardKnown(
      Fiber f, Pap pap, Info eff, int cw, int cr, int addW, int addR, boolean gateOpen) {
    boolean fast = FAST_RUNTIME && gateOpen;
    // Wave 34AJ: the caller resolved a stale proxy Pap so the direct-entry
    // gate below tests the real entry (upgraded pap.fun in place on call).
    Info fun = eff;
    if (fun == null) {
      return null;
    }
    if (!fast) {
      // Outside the fast configuration only a materialized lazy-import
      // entry may use the compiled direct handle (the Wave 34AJ unwrap
      // contract). Ordinary entries keep the legacy slow register path
      // (CONTINUE with f.next set) with identical lanes — see the
      // w10-sat-direct default-mode legs.
      if (!fun.slowDirectEligible() || !gateOpen) {
        return null;
      }
    }
    // See Note [Saturated Direct-Entry Single-Pass Counts]: single-pass
    // image, no second tableswitch pair.
    int nw = cw + addW;
    int nr = cr + addR;
    if (nw != fun.wordArgs || nr != fun.refArgs) {
      return null;
    }
    if (!isDirectShape(nw, nr)) {
      return null;
    }
    if (fun.directEntry() == null) {
      return null;
    }
    if (!f.tryEnterApplyDirect()) {
      return null;
    }
    return fun;
  }

  /**
   * W43-28 shared direct-entry epilogue: a parked ({@link Abi#BLOCK})
   * direct call returns immediately (the park already zeroed the depth,
   * so unwinding must not call {@code leaveDirect}); every other status
   * leaves the bounded-nesting grant first. Matches the inline sequence
   * it replaces instruction for instruction.
   */
  private static int directReturn(Fiber f, int st) {
    if (st == Abi.BLOCK) {
      return Abi.BLOCK;
    }
    f.leaveDirect();
    return st;
  }

  /**
   * W12-4/W13-fix: try entering a saturated {@link Pap} through the callee's
   * scalar direct entry instead of the register file. Captured lanes are read
   * with {@link Pap#wordAt}/{@link Pap#refAt} (flat PAPs serve these from
   * fields with no array traffic) and passed as JVM arguments to the matching
   * {@code Info.invokeDirect*} trampoline (which switches into the callee's
   * public {@code b<N>$direct} method, or falls back to the register path
   * when the callee has no scalar entry of that shape), so saturation costs
   * no register traffic, no dispatcher bounce, and ZERO {@code long[]} or
   * {@code Object[]} allocation: the gates ({@link #drainGateOpen}, arity,
   * shape, {@code directEntry}, grant) are all checked before any lane is
   * read. The explicit stack is untouched (a saturating apply pushes nothing)
   * and no unique live Haskell state sits only in JVM arguments
   * (INV-STACK-001/002/003); the {@link Fiber#tryEnterApplyDirect} grant bounds
   * Java nesting and consumes one fuel unit exactly like the codegen
   * direct-call path, and {@link Abi#BLOCK} returns immediately without
   * touching the fiber (park already zeroed the depth).
   *
   * @return the block status, or {@link Integer#MIN_VALUE} when the shape
   *     has no scalar trampoline or the grant is refused (the caller falls
   *     back to the register path with identical semantics)
   */
  private static int tryDirectVoid(Fiber f, Pap pap) {
    // W43-28: the six speculative-entry gates ride the shared guard; the
    // only inline remainder is the hot lane-shape dispatch below.
    // See Note [Saturated Direct-Entry Single-Pass Counts]: one tableswitch
    // pair per probe, shared by the guard and the dispatch below.
    // See Note [B2 Single-Pass Saturation] in Pap: lent image, no re-read.
    int cw = wordCountOf(pap);
    int cr = refCountOf(pap);
    boolean gateOpen = directGateOpen(f);
    Info eff = pap.resolvedFun();
    return tryDirectVoidKnown(f, pap, cw, cr, eff, gateOpen);
  }

  /**
   * See Note [B2 Single-Pass Saturation] in {@link Pap}: the single-pass
   * twin of {@link #tryDirectVoid}; the capture image, the real entry, and
   * the async gate arrive precomputed from the caller.
   */
  static int tryDirectVoidKnown(Fiber f, Pap pap, int cw, int cr, Info eff, boolean gateOpen) {
    // W43-28: the six speculative-entry gates ride the shared guard; the
    // only inline remainder is the hot lane-shape dispatch below.
    // See Note [Saturated Direct-Entry Single-Pass Counts]: the image
    // arrives precomputed, so this probe performs no tableswitch pair.
    int nw = cw;
    int nr = cr;
    Info fun = directGuardKnown(f, pap, eff, nw, nr, 0, 0, gateOpen);
    if (fun == null) {
      return Integer.MIN_VALUE;
    }
    int st;
    if (nw == 0 && nr == 0) {
      st = fun.invokeDirect0(f);
    } else if (nr == 0 && nw >= 1 && nw <= 3) {
      return tryDirectVoidWords(f, pap, fun, nw);
    } else if (nw == 0 && nr >= 1 && nr <= 3) {
      return tryDirectVoidRefs(f, pap, fun, nr);
    } else if (nw == 1 && nr == 1) {
      st = fun.invokeDirectW1R1(f, wordAt(pap, 0), refAt(pap, 0));
    } else if (nw == 2 && nr == 1) {
      st = fun.invokeDirectW2R1(f, wordAt(pap, 0), wordAt(pap, 1), refAt(pap, 0));
    } else if (nw == 1 && nr == 2) {
      st = fun.invokeDirectW1R2(f, wordAt(pap, 0), refAt(pap, 0), refAt(pap, 1));
    } else {
      f.leaveDirect();
      return Integer.MIN_VALUE;
    }
    return directReturn(f, st);
  }

  /**
   * W43-28 word-lane family of the saturated void-entry dispatch (see
   * {@link #tryDirectVoid}). Requires {@code 1 <= nw <= 3} with zero ref
   * lanes (established by the caller); the {@code invokeDirectW*} call
   * runs under the caller's bounded-nesting grant and the shared {@link
   * #directReturn} epilogue keeps the BLOCK/leave discipline identical.
   * A separately inlinable helper so the entry probe stays under C2
   * {@code FreqInlineSize} (325 B); C2 re-inlines it on the hot path.
   */
  private static int tryDirectVoidWords(Fiber f, Pap pap, Info fun, int nw) {
    int st;
    if (nw == 1) {
      st = fun.invokeDirectW1(f, wordAt(pap, 0));
    } else if (nw == 2) {
      st = fun.invokeDirectW2(f, wordAt(pap, 0), wordAt(pap, 1));
    } else {
      st = fun.invokeDirectW3(f, wordAt(pap, 0), wordAt(pap, 1), wordAt(pap, 2));
    }
    return directReturn(f, st);
  }

  /**
   * W43-28 reference-lane family of the saturated void-entry dispatch;
   * the mirror of {@link #tryDirectVoidWords} for {@code 1 <= nr <= 3}
   * with zero word lanes. Same grant, epilogue, and inlining contract.
   */
  private static int tryDirectVoidRefs(Fiber f, Pap pap, Info fun, int nr) {
    int st;
    if (nr == 1) {
      st = fun.invokeDirectR1(f, refAt(pap, 0));
    } else if (nr == 2) {
      st = fun.invokeDirectR2(f, refAt(pap, 0), refAt(pap, 1));
    } else {
      st = fun.invokeDirectR3(f, refAt(pap, 0), refAt(pap, 1), refAt(pap, 2));
    }
    return directReturn(f, st);
  }

  /** W13-fix: saturating word apply through the callee's direct entry (zero alloc). */
  static int tryDirectWord(Fiber f, Pap pap, long w) {
    // W43-28: shared speculative-entry guard (see tryDirectVoid).
    // See Note [Saturated Direct-Entry Single-Pass Counts].
    // See Note [B2 Single-Pass Saturation] in Pap: lent image, no re-read.
    int cw = wordCountOf(pap);
    int cr = refCountOf(pap);
    boolean gateOpen = directGateOpen(f);
    Info eff = pap.resolvedFun();
    return tryDirectWordKnown(f, pap, w, cw, cr, eff, gateOpen);
  }

  /**
   * See Note [B2 Single-Pass Saturation] in {@link Pap}: the single-pass
   * twin of {@link #tryDirectWord}; the capture image, the real entry, and
   * the async gate arrive precomputed from the caller.
   */
  static int tryDirectWordKnown(
      Fiber f, Pap pap, long w, int cw, int cr, Info eff, boolean gateOpen) {
    // W43-28: shared speculative-entry guard (see tryDirectVoid).
    // See Note [Saturated Direct-Entry Single-Pass Counts]: the image
    // arrives precomputed, so this probe performs no tableswitch pair.
    Info fun = directGuardKnown(f, pap, eff, cw, cr, 1, 0, gateOpen);
    if (fun == null) {
      return Integer.MIN_VALUE;
    }
    int nw = cw + 1;
    int st;
    if (cr == 0 && nw == 1) {
      st = fun.invokeDirectW1(f, w);
    } else if (cr == 0 && nw == 2) {
      st = fun.invokeDirectW2(f, wordAt(pap, 0), w);
    } else if (cr == 0 && nw == 3) {
      st = fun.invokeDirectW3(f, wordAt(pap, 0), wordAt(pap, 1), w);
    } else if (nw == 1 && cr == 1) {
      st = fun.invokeDirectW1R1(f, w, refAt(pap, 0));
    } else if (nw == 2 && cr == 1) {
      st = fun.invokeDirectW2R1(f, wordAt(pap, 0), w, refAt(pap, 0));
    } else if (nw == 1 && cr == 2) {
      st = fun.invokeDirectW1R2(f, w, refAt(pap, 0), refAt(pap, 1));
    } else {
      f.leaveDirect();
      return Integer.MIN_VALUE;
    }
    return directReturn(f, st);
  }

  /** W13-fix: saturating reference apply through the callee's direct entry (zero alloc). */
  static int tryDirectRef(Fiber f, Pap pap, Object r) {
    // W43-28: shared speculative-entry guard (see tryDirectVoid).
    // See Note [Saturated Direct-Entry Single-Pass Counts].
    // See Note [B2 Single-Pass Saturation] in Pap: lent image, no re-read.
    int cw = wordCountOf(pap);
    int cr = refCountOf(pap);
    boolean gateOpen = directGateOpen(f);
    Info eff = pap.resolvedFun();
    return tryDirectRefKnown(f, pap, r, cw, cr, eff, gateOpen);
  }

  /**
   * See Note [B2 Single-Pass Saturation] in {@link Pap}: the single-pass
   * twin of {@link #tryDirectRef}; the capture image, the real entry, and
   * the async gate arrive precomputed from the caller.
   */
  static int tryDirectRefKnown(
      Fiber f, Pap pap, Object r, int cw, int cr, Info eff, boolean gateOpen) {
    // W43-28: shared speculative-entry guard (see tryDirectVoid).
    // See Note [Saturated Direct-Entry Single-Pass Counts]: the image
    // arrives precomputed, so this probe performs no tableswitch pair.
    Info fun = directGuardKnown(f, pap, eff, cw, cr, 0, 1, gateOpen);
    if (fun == null) {
      return Integer.MIN_VALUE;
    }
    int nr = cr + 1;
    int st;
    if (cw == 0 && nr == 1) {
      st = fun.invokeDirectR1(f, r);
    } else if (cw == 0 && nr == 2) {
      // Saturation (nr == cr + 1) pins cr == 1: captured ref first, new second.
      st = fun.invokeDirectR2(f, refAt(pap, 0), r);
    } else if (cw == 0 && nr == 3) {
      st = fun.invokeDirectR3(f, refAt(pap, 0), refAt(pap, 1), r);
    } else if (cw == 1 && nr == 1) {
      st = fun.invokeDirectW1R1(f, wordAt(pap, 0), r);
    } else if (cw == 1 && nr == 2) {
      st = fun.invokeDirectW1R2(f, wordAt(pap, 0), refAt(pap, 0), r);
    } else if (cw == 2 && nr == 1) {
      st = fun.invokeDirectW2R1(f, wordAt(pap, 0), wordAt(pap, 1), r);
    } else {
      f.leaveDirect();
      return Integer.MIN_VALUE;
    }
    return directReturn(f, st);
  }

  /** W13-fix: saturating two-word apply through the callee's direct entry (zero alloc). */
  static int tryDirectWW(Fiber f, Pap pap, long w0, long w1) {
    // W43-28: shared speculative-entry guard (see tryDirectVoid).
    // See Note [Saturated Direct-Entry Single-Pass Counts].
    int cw = wordCountOf(pap);
    int cr = refCountOf(pap);
    Info fun = directGuard(f, pap, cw, cr, 2, 0);
    if (fun == null) {
      return Integer.MIN_VALUE;
    }
    int nw = cw + 2;
    int st;
    if (cr == 0 && nw == 2) {
      st = fun.invokeDirectW2(f, w0, w1);
    } else if (cr == 0 && nw == 3) {
      st = fun.invokeDirectW3(f, wordAt(pap, 0), w0, w1);
    } else if (nw == 2 && cr == 1) {
      st = fun.invokeDirectW2R1(f, w0, w1, refAt(pap, 0));
    } else {
      f.leaveDirect();
      return Integer.MIN_VALUE;
    }
    return directReturn(f, st);
  }

  /** W13-fix: saturating word+reference apply through the callee's direct entry (zero alloc). */
  static int tryDirectWR(Fiber f, Pap pap, long w0, Object r0) {
    // W43-28: shared speculative-entry guard (see tryDirectVoid).
    // See Note [Saturated Direct-Entry Single-Pass Counts].
    int cw = wordCountOf(pap);
    int cr = refCountOf(pap);
    Info fun = directGuard(f, pap, cw, cr, 1, 1);
    if (fun == null) {
      return Integer.MIN_VALUE;
    }
    int nw = cw + 1;
    int nr = cr + 1;
    int st;
    if (nw == 1 && nr == 1) {
      st = fun.invokeDirectW1R1(f, w0, r0);
    } else if (nw == 2 && nr == 1) {
      st = fun.invokeDirectW2R1(f, wordAt(pap, 0), w0, r0);
    } else if (nw == 1 && nr == 2) {
      st = fun.invokeDirectW1R2(f, w0, refAt(pap, 0), r0);
    } else {
      f.leaveDirect();
      return Integer.MIN_VALUE;
    }
    return directReturn(f, st);
  }

  /** W13-fix: saturating reference+word apply through the callee's direct entry (zero alloc). */
  static int tryDirectRW(Fiber f, Pap pap, Object r0, long w0) {
    // W43-28: shared speculative-entry guard (see tryDirectVoid).
    // See Note [Saturated Direct-Entry Single-Pass Counts].
    int cw = wordCountOf(pap);
    int cr = refCountOf(pap);
    Info fun = directGuard(f, pap, cw, cr, 1, 1);
    if (fun == null) {
      return Integer.MIN_VALUE;
    }
    int nw = cw + 1;
    int nr = cr + 1;
    int st;
    if (nw == 1 && nr == 1) {
      st = fun.invokeDirectW1R1(f, w0, r0);
    } else if (nw == 2 && nr == 1) {
      st = fun.invokeDirectW2R1(f, wordAt(pap, 0), w0, r0);
    } else if (nw == 1 && nr == 2) {
      st = fun.invokeDirectW1R2(f, w0, refAt(pap, 0), r0);
    } else {
      f.leaveDirect();
      return Integer.MIN_VALUE;
    }
    return directReturn(f, st);
  }

  /** W13-fix: saturating two-reference apply through the callee's direct entry (zero alloc). */
  static int tryDirectRR(Fiber f, Pap pap, Object r0, Object r1) {
    // W43-28: shared speculative-entry guard (see tryDirectVoid).
    // See Note [Saturated Direct-Entry Single-Pass Counts].
    int cw = wordCountOf(pap);
    int cr = refCountOf(pap);
    Info fun = directGuard(f, pap, cw, cr, 0, 2);
    if (fun == null) {
      return Integer.MIN_VALUE;
    }
    int nr = cr + 2;
    int st;
    if (cw == 0 && nr == 2) {
      st = fun.invokeDirectR2(f, r0, r1);
    } else if (cw == 0 && nr == 3) {
      st = fun.invokeDirectR3(f, refAt(pap, 0), r0, r1);
    } else if (cw == 1 && nr == 2) {
      st = fun.invokeDirectW1R2(f, wordAt(pap, 0), r0, r1);
    } else {
      f.leaveDirect();
      return Integer.MIN_VALUE;
    }
    return directReturn(f, st);
  }

  /** Whether a lane image has a scalar {@code invokeDirect*} trampoline. */
  private static boolean isDirectShape(int words, int refs) {
    if (words == 0 && refs == 0) {
      return true;
    }
    if (refs == 0 && words >= 1 && words <= 3) {
      return true;
    }
    if (words == 0 && refs >= 1 && refs <= 3) {
      return true;
    }
    return (words == 1 && refs == 1) || (words == 2 && refs == 1) || (words == 1 && refs == 2);
  }

  /*
   * Note [W285 Flattened Monomorphic Apply Entries]
   * ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
   * The one-lane apply entries are the innermost invokedynamic targets,
   * so the settled-Pap shape (monomorphic at steady-state sites) is
   * tested first and dispatches straight to the flat {@code Pap}
   * saturating arm with no {@link #asPap} fault machinery on the hot
   * line. The Thunk-indirection and bare-Info arms (bimorphic at most)
   * ride the cold twins below with identical order, fuel debits
   * ({@link #resolveIndirectionPap}), headroom peaks, and explicit-stack
   * effects (INV-STACK-001..005, INV-RTS-004 unchanged: the acquire
   * chase the cold twin runs pairs with the publisher's release store
   * exactly as before). Each hot entry is a Pap test plus one virtual
   * call plus one cold call, under HotSpot's 35-byte inline budget;
   * {@code apply1W}/{@code apply1R} delegate to the same bodies they
   * duplicated verbatim, so there is one canonical copy per lane.
   *
   * <p>Note [W287 Pap-First Two-Argument Entries]
   * ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
   * The four untyped two-argument entries ({@link #applyRR}, {@link
   * #applyRW}, {@link #applyWR}, {@link #applyWW}) used to test {@link
   * Thunk} first and then re-test {@link Pap} inside {@link #asPap} on every
   * settled-Pap call. They now follow the W285 shape above: one {@code
   * instanceof Pap} test dispatches straight to the flat {@code
   * apply2**} arm, and the Thunk-indirection resolve (identical headroom
   * peaks), single upfront reserve, fused frame pushes, and {@code asPap}
   * faults ride the {@code *Cold} twins verbatim. {@code Pap} and {@code
   * Thunk} are disjoint receiver classes, so the reordering cannot change
   * any verdict, status, stack depth, or fault; the typed {@code apply2**}
   * wrappers keep their existing bodies. No safe point moves
   * (INV-STACK-001..005, INV-RTS-001/002/004 unchanged).
   */
  /** Apply one word-lane argument to {@code target}. */
  public static int applyWord(Fiber f, Object target, long w) {
    if (target instanceof Pap pap) {
      int bad = checkPapApply(f, pap);
      return bad >= 0 ? bad : pap.apply1W(f, w);
    }
    return applyWordCold(f, target, w);
  }

  /** Cold Thunk/bare-Info arms of {@link #applyWord} (See Note [W285]). */
  private static int applyWordCold(Fiber f, Object target, long w) {
    if (target instanceof Thunk thunk) {
      Pap ind = resolveIndirectionPap(f, thunk, 1, 2);
      if (ind == null) {
        return enterThenApplyWord(f, thunk, w);
      }
      int bad = checkPapApply(f, ind);
      return bad >= 0 ? bad : ind.apply1W(f, w);
    }
    Pap pap = asPap(f, target);
    if (pap == null) {
      return Abi.FAULT;
    }
    int bad = checkPapApply(f, pap);
    return bad >= 0 ? bad : pap.apply1W(f, w);
  }

  /** Apply one reference-lane argument to {@code target}. */
  public static int applyRef(Fiber f, Object target, Object arg) {
    if (target instanceof Pap pap) {
      int bad = checkPapApply(f, pap);
      return bad >= 0 ? bad : pap.apply1R(f, arg);
    }
    return applyRefCold(f, target, arg);
  }

  /** Cold Thunk/bare-Info arms of {@link #applyRef} (See Note [W285]). */
  private static int applyRefCold(Fiber f, Object target, Object arg) {
    if (target instanceof Thunk thunk) {
      Pap ind = resolveIndirectionPap(f, thunk, 0, 3);
      if (ind == null) {
        return enterThenApplyRef(f, thunk, arg);
      }
      int bad = checkPapApply(f, ind);
      return bad >= 0 ? bad : ind.apply1R(f, arg);
    }
    Pap pap = asPap(f, target);
    if (pap == null) {
      return Abi.FAULT;
    }
    int bad = checkPapApply(f, pap);
    return bad >= 0 ? bad : pap.apply1R(f, arg);
  }

  /**
   * Apply two reference-lane arguments to an unknown function value (W3-4,
   * the {@code stg_ap_pp} analogue).
   *
   * <ul>
   *   <li>Arity 2 (saturated): install both arguments and enter, exactly as
   *       two sequential {@link #applyRef} calls that find their frames.</li>
   *   <li>Arity &gt; 2: one combined PAP holding both arguments (no
   *       intermediate PAP); returns {@link Abi#RETURN}.</li>
   *   <li>Arity 1 (oversaturated): push {@code a1}'s frame, then enter with
   *       {@code a0}, exactly as the frame protocol would.</li>
   *   <li>Thunk: push both frames ({@code a0}'s on top, so it applies first)
   *       and {@link Abi#ENTER}.</li>
   * </ul>
   *
   * <p>Reserve failures report via {@link Fiber#reserveFailed} with no stack
   * mutation (single upfront reserve).
   */
  public static int applyRR(Fiber f, Object fn, Object a0, Object a1) {
    // W287: Pap-first flattening (See Note [W285] for the one-lane form):
    // the settled-Pap target dispatches straight to the flat saturating
    // arm with no Thunk test and no asPap re-test on the hot line.
    if (fn instanceof Pap pap) {
      int bad = checkPapApply(f, pap);
      return bad >= 0 ? bad : pap.apply2RR(f, a0, a1);
    }
    return applyRRCold(f, fn, a0, a1);
  }

  /** Cold Thunk/bare-Info arms of {@link #applyRR} (See Note [W287]). */
  private static int applyRRCold(Fiber f, Object fn, Object a0, Object a1) {
    if (fn instanceof Thunk thunk) {
      Pap ind = resolveIndirectionPap(f, thunk, 0, 5);
      if (ind == null) {
        // W291: one exact pair reserve (0, 4) inside the guarded helper.
        if (!f.tryPushTwoRefFrames(a1, ApplyFrame.ref(), a0, ApplyFrame.ref())) {
          return f.reserveFailed();
        }
        f.r[0] = thunk;
        return Abi.ENTER;
      }
      fn = ind;
    }
    Pap pap = asPap(f, fn);
    if (pap == null) {
      return Abi.FAULT;
    }
    int bad = checkPapApply(f, pap);
    return bad >= 0 ? bad : pap.apply2RR(f, a0, a1);
  }

  /**
   * Apply a reference-lane then a word-lane argument (W3-4, {@code stg_ap_pv}
   * analogue for a word actual). Arity/thunk/oversaturation rules match
   * {@link #applyRR}.
   */
  public static int applyRW(Fiber f, Object fn, Object a0, long a1) {
    // W287: Pap-first flattening (see applyRR).
    if (fn instanceof Pap pap) {
      int bad = checkPapApply(f, pap);
      return bad >= 0 ? bad : pap.apply2RW(f, a0, a1);
    }
    return applyRWCold(f, fn, a0, a1);
  }

  /** Cold Thunk/bare-Info arms of {@link #applyRW} (See Note [W287]). */
  private static int applyRWCold(Fiber f, Object fn, Object a0, long a1) {
    if (fn instanceof Thunk thunk) {
      Pap ind = resolveIndirectionPap(f, thunk, 1, 4);
      if (ind == null) {
        // W291: one exact pair reserve (1, 3) inside the guarded helper.
        if (!f.tryPushWordRefFrames(a1, ApplyFrame.word(), a0, ApplyFrame.ref())) {
          return f.reserveFailed();
        }
        f.r[0] = thunk;
        return Abi.ENTER;
      }
      fn = ind;
    }
    Pap pap = asPap(f, fn);
    if (pap == null) {
      return Abi.FAULT;
    }
    int bad = checkPapApply(f, pap);
    return bad >= 0 ? bad : pap.apply2RW(f, a0, a1);
  }

  /**
   * Apply a word-lane then a reference-lane argument (W3-4). Arity/thunk/
   * oversaturation rules match {@link #applyRR}.
   */
  public static int applyWR(Fiber f, Object fn, long a0, Object a1) {
    // W287: Pap-first flattening (see applyRR).
    if (fn instanceof Pap pap) {
      int bad = checkPapApply(f, pap);
      return bad >= 0 ? bad : pap.apply2WR(f, a0, a1);
    }
    return applyWRCold(f, fn, a0, a1);
  }

  /** Cold Thunk/bare-Info arms of {@link #applyWR} (See Note [W287]). */
  private static int applyWRCold(Fiber f, Object fn, long a0, Object a1) {
    if (fn instanceof Thunk thunk) {
      Pap ind = resolveIndirectionPap(f, thunk, 1, 4);
      if (ind == null) {
        // W291: one exact pair reserve (1, 3) inside the guarded helper.
        if (!f.tryPushRefWordFrames(a1, ApplyFrame.ref(), a0, ApplyFrame.word())) {
          return f.reserveFailed();
        }
        f.r[0] = thunk;
        return Abi.ENTER;
      }
      fn = ind;
    }
    Pap pap = asPap(f, fn);
    if (pap == null) {
      return Abi.FAULT;
    }
    int bad = checkPapApply(f, pap);
    return bad >= 0 ? bad : pap.apply2WR(f, a0, a1);
  }

  /**
   * Apply two word-lane arguments (W3-4). Arity/thunk/oversaturation rules
   * match {@link #applyRR}.
   */
  public static int applyWW(Fiber f, Object fn, long a0, long a1) {
    // W287: Pap-first flattening (see applyRR).
    if (fn instanceof Pap pap) {
      int bad = checkPapApply(f, pap);
      return bad >= 0 ? bad : pap.apply2WW(f, a0, a1);
    }
    return applyWWCold(f, fn, a0, a1);
  }

  /** Cold Thunk/bare-Info arms of {@link #applyWW} (See Note [W287]). */
  private static int applyWWCold(Fiber f, Object fn, long a0, long a1) {
    if (fn instanceof Thunk thunk) {
      Pap ind = resolveIndirectionPap(f, thunk, 2, 3);
      if (ind == null) {
        // W291: one exact pair reserve (2, 2) inside the guarded helper.
        if (!f.tryPushTwoWordFrames(a1, ApplyFrame.word(), a0, ApplyFrame.word())) {
          return f.reserveFailed();
        }
        f.r[0] = thunk;
        return Abi.ENTER;
      }
      fn = ind;
    }
    Pap pap = asPap(f, fn);
    if (pap == null) {
      return Abi.FAULT;
    }
    int bad = checkPapApply(f, pap);
    return bad >= 0 ? bad : pap.apply2WW(f, a0, a1);
  }

  // ------------------------------------------------- W28 typed fast-apply
  //
  // Typed entrypoints for unknown higher-order call sites (TODO.md Wave 28).
  // Each resolves thunk/Info targets exactly like its untyped sibling
  // below, then dispatches through the virtual {@link Closure} fast-apply
  // method. The receiver at every site is the single final {@link Pap}
  // class, so C2 sees a monomorphic call (well within {@code
  // TypeProfileWidth = 2}) and inlines the target in registers; polymorphic
  // capture shapes switch on {@link Pap#shapeTag} inside, never across
  // subclasses (ISO-05). No {@code Fiber.w}/{@code Fiber.r} traffic and no
  // {@code EvalBootstrap} PIC is consulted to dispatch.

  /** W28 typed one-word apply: the {@link #applyWord} body verbatim (W285). */
  public static int apply1W(Fiber f, Object target, long w) {
    return applyWord(f, target, w);
  }

  /** W28 typed one-reference apply: the {@link #applyRef} body verbatim (W285). */
  public static int apply1R(Fiber f, Object target, Object arg) {
    return applyRef(f, target, arg);
  }

  /**
   * W28 typed two-word apply (cf. {@link #applyWW}). W290: delegates to the
   * untyped body verbatim, so the typed entry rides the same Pap-first
   * shortcut and the same single-reserve cold framing instead of carrying
   * a second Thunk-test/asPap copy that missed the Pap-first fast path.
   */
  public static int apply2WW(Fiber f, Object fn, long w0, long w1) {
    return applyWW(f, fn, w0, w1);
  }

  /** W28 typed two-reference apply (cf. {@link #applyRR}); see {@link #apply2WW}. */
  public static int apply2RR(Fiber f, Object fn, Object r0, Object r1) {
    return applyRR(f, fn, r0, r1);
  }

  /** W28 typed word-then-reference apply (cf. {@link #applyWR}); see {@link #apply2WW}. */
  public static int apply2WR(Fiber f, Object fn, long w0, Object r1) {
    return applyWR(f, fn, w0, r1);
  }

  /** W28 typed reference-then-word apply (cf. {@link #applyRW}); see {@link #apply2WW}. */
  public static int apply2RW(Fiber f, Object fn, Object r0, long w1) {
    return applyRW(f, fn, r0, w1);
  }

  /**
   * B3 cold arm of the four {@code enterSaturated*} register tails below:
   * the over-register-capacity fault. One shared copy keeps the constant
   * out of each hot tail so all four stay under C2 {@code FreqInlineSize}
   * (325 B); the message is byte-identical to the inline fault it replaces.
   */
  private static int faultSaturationCapacity(Fiber f) {
    return f.fault("PAP saturation exceeds register capacity");
  }

  /*
   * Note [W290 One Saturation Cascade]
   * ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
   * The four register tails below are package-visible (not private) since
   * W290: Pap.apply2** arity==2 arms delegate here instead of carrying a
   * second copy of the direct-probe -> hidden-class specialization ->
   * register-install cascade. One cascade, one capacity guard
   * (faultSaturationCapacity), one lane-clearing/fuel tail; the Pap arms
   * they replace were byte-identical in verdict, status, and fault text.
   * The typed Apply.apply2** entries likewise delegate to the untyped
   * Pap-first bodies above, so slow-to-fast framing (Pap shortcut, thunk
   * indirection resolve, single upfront reserve, fused pushes) exists
   * exactly once per lane combination (INV-STACK-001..005 unchanged).
   */

  static int enterSaturatedRR(Fiber f, Pap pap, Object a0, Object a1) {
    int direct = tryDirectRR(f, pap, a0, a1);
    if (direct != Integer.MIN_VALUE) {
      return direct;
    }
    // W15-1: hot-shape hidden-class specialization (refusal-free fallback below).
    int specialized = PapSpecializer.tryEnterRR(f, pap, a0, a1);
    if (specialized != Integer.MIN_VALUE) {
      return specialized;
    }
    // W11-5: sealed-shapeTag counts; flat captures install via the shared
    // jump table (See Note [B2 Single-Pass Saturation] in Pap).
    int wLen = wordCountOf(pap);
    int nr = refCountOf(pap);
    int rLen = nr + 2;
    if (wLen > Abi.REGISTER_CAPACITY || rLen > Abi.REGISTER_CAPACITY) {
      return faultSaturationCapacity(f);
    }
    Pap.installCapturesInto(pap, f);
    f.r[nr] = a0;
    f.r[nr + 1] = a1;
    return finishSaturated(f, pap, wLen, rLen, false);
  }

  /**
   * W294 shared saturation tail of the four two-argument {@code
   * enterSaturated*} arms (See Note [W294 Lane-Table Slimming]): checking
   * lane fills, the Wave 34AJ real-entry upgrade, and the fuel debit are
   * verbatim the tails they replace; {@code clearR0} preserves
   * {@code enterSaturatedWW}'s fast-lane {@code r[0]} clear at {@code rLen
   * == 0} (the checking fill covers it in that branch, as before).
   */
  private static int finishSaturated(Fiber f, Pap pap, int wLen, int rLen, boolean clearR0) {
    if (!FAST_RUNTIME || f.checking) {
      Arrays.fill(f.w, wLen, Abi.REGISTER_CAPACITY, 0L);
      Arrays.fill(f.r, rLen, Abi.REGISTER_CAPACITY, null);
    } else if (clearR0 && rLen == 0) {
      f.r[0] = null;
    }
    // Wave 34AJ: enter the real entry (see tryDirectVoid).
    f.next = pap.resolvedFun();
    return FAST_RUNTIME && --f.fuel <= 0 ? Abi.YIELD : Abi.CONTINUE;
  }

  static int enterSaturatedRW(Fiber f, Pap pap, Object a0, long a1) {
    int direct = tryDirectRW(f, pap, a0, a1);
    if (direct != Integer.MIN_VALUE) {
      return direct;
    }
    // W15-1: hot-shape hidden-class specialization (refusal-free fallback below).
    int specialized = PapSpecializer.tryEnterRW(f, pap, a0, a1);
    if (specialized != Integer.MIN_VALUE) {
      return specialized;
    }
    // W11-5: sealed-shapeTag counts; flat captures install via the shared
    // jump table (See Note [B2 Single-Pass Saturation] in Pap).
    int nw = wordCountOf(pap);
    int nr = refCountOf(pap);
    int wLen = nw + 1;
    int rLen = nr + 1;
    if (wLen > Abi.REGISTER_CAPACITY || rLen > Abi.REGISTER_CAPACITY) {
      return faultSaturationCapacity(f);
    }
    Pap.installCapturesInto(pap, f);
    f.w[nw] = a1;
    f.r[nr] = a0;
    return finishSaturated(f, pap, wLen, rLen, false);
  }

  static int enterSaturatedWR(Fiber f, Pap pap, long a0, Object a1) {
    int direct = tryDirectWR(f, pap, a0, a1);
    if (direct != Integer.MIN_VALUE) {
      return direct;
    }
    // W15-1: hot-shape hidden-class specialization (refusal-free fallback below).
    int specialized = PapSpecializer.tryEnterWR(f, pap, a0, a1);
    if (specialized != Integer.MIN_VALUE) {
      return specialized;
    }
    // W11-5: sealed-shapeTag counts; flat captures install via the shared
    // jump table (See Note [B2 Single-Pass Saturation] in Pap).
    int nw = wordCountOf(pap);
    int nr = refCountOf(pap);
    int wLen = nw + 1;
    int rLen = nr + 1;
    if (wLen > Abi.REGISTER_CAPACITY || rLen > Abi.REGISTER_CAPACITY) {
      return faultSaturationCapacity(f);
    }
    Pap.installCapturesInto(pap, f);
    f.w[nw] = a0;
    f.r[nr] = a1;
    return finishSaturated(f, pap, wLen, rLen, false);
  }

  static int enterSaturatedWW(Fiber f, Pap pap, long a0, long a1) {
    int direct = tryDirectWW(f, pap, a0, a1);
    if (direct != Integer.MIN_VALUE) {
      return direct;
    }
    // W15-1: hot-shape hidden-class specialization (refusal-free fallback below).
    int specialized = PapSpecializer.tryEnterWW(f, pap, a0, a1);
    if (specialized != Integer.MIN_VALUE) {
      return specialized;
    }
    // W11-5: sealed-shapeTag counts; flat captures install via the shared
    // jump table (See Note [B2 Single-Pass Saturation] in Pap).
    int nw = wordCountOf(pap);
    int rLen = refCountOf(pap);
    int wLen = nw + 2;
    if (wLen > Abi.REGISTER_CAPACITY || rLen > Abi.REGISTER_CAPACITY) {
      return faultSaturationCapacity(f);
    }
    Pap.installCapturesInto(pap, f);
    f.w[nw] = a0;
    f.w[nw + 1] = a1;
    return finishSaturated(f, pap, wLen, rLen, true);
  }

  /*
   * Note [Check direct-call shape before polling]
   * ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
   * A saturated PAP can have more arguments than any scalar entry
   * accepts. In that case directGuardKnown always declines before
   * acquiring a grant. Pass a closed gate without taking RtsLock to
   * read the pending exception queue. That read only decides whether
   * to allow a direct call. The dispatcher still owns delivery.
   *
   * Use the counts after adding the last physical argument. A void
   * argument contributes no lane. For every supported shape, keep
   * the poll before resolving a lazy import. The specialization and
   * register paths retain their existing fuel and lane checks.
   */
  /**
   * W32B-2a: saturate a two-formal (reference lane plus void) call with the
   * lane argument, consuming the void with zero void-frame push/pop. The
   * lane image is exactly the {@link #tryDirectRef} saturation image (the
   * void takes no lane), so the direct entry runs first; on refusal the
   * register install ({@link Pap#enterWithRef}) enters with identical
   * semantics. No hidden-class probe: SITE_REF requires arityLeft 1
   * (usableSite) and this cascade only runs at arityLeft 2, so the probe
   * could only MISS after spec lookup and profiler observation.
   */
  private static int enterSaturatedRef(Fiber f, Pap pap, Object arg) {
    // See Note [B2 Single-Pass Saturation] in Pap: one tableswitch pair
    // and one upgrade per saturating step, lent to every probe below.
    int cw = wordCountOf(pap);
    int cr = refCountOf(pap);
    // See Note [Check direct-call shape before polling].
    boolean gateOpen = isDirectShape(cw, cr + 1) && directGateOpen(f);
    Info eff = pap.resolvedFun();
    int direct = tryDirectRefKnown(f, pap, arg, cw, cr, eff, gateOpen);
    if (direct != Integer.MIN_VALUE) {
      return direct;
    }
    return Pap.enterWithRefKnown(f, pap, arg, cw, cr, eff);
  }

  /**
   * W32B-2a: saturate a two-formal (word lane plus void) call with the lane
   * argument; the direct/register cascade mirrors {@link
   * #enterSaturatedRef} (SITE_WORD likewise requires arityLeft 1).
   */
  private static int enterSaturatedWord(Fiber f, Pap pap, long arg) {
    // See Note [B2 Single-Pass Saturation] in Pap: one tableswitch pair
    // and one upgrade per saturating step, lent to every probe below.
    int cw = wordCountOf(pap);
    int cr = refCountOf(pap);
    // See Note [Check direct-call shape before polling].
    boolean gateOpen = isDirectShape(cw + 1, cr) && directGateOpen(f);
    Info eff = pap.resolvedFun();
    int direct = tryDirectWordKnown(f, pap, arg, cw, cr, eff, gateOpen);
    if (direct != Integer.MIN_VALUE) {
      return direct;
    }
    return Pap.enterWithWordKnown(f, pap, arg, cw, cr, eff);
  }

  /**
   * Deliver one void actual to {@code target} (ADR 0018 §1/§3, the
   * {@code stg_ap_v} analogue with the thunk path).
   *
   * <ul>
   *   <li>PAP or FUNCTION with formal arity ≥ 1: decrement by exactly one;
   *       enter at 0.
   *   <li>THUNK (any state; blackhole behaviour belongs to {@link Thunk#enter})
   *       or FUNCTION with formal arity 0: push the marker-only void frame,
   *       then ENTER.
   *   <li>Anything else: the named fault (target-defined, unreachable from
   *       admitted GHC output).
   * </ul>
   */
  public static int applyVoid(Fiber f, Object target) {
    if (target instanceof Thunk thunk) {
      Pap ind = resolveIndirectionPap(f, thunk, 0, 1);
      if (ind == null) {
        return enterThenApplyVoid(f, thunk);
      }
      target = ind;
    }
    // D-089: an ApStack action (e.g. a suspended mkWeak# finalizer) enters
    // like a thunk instead of faulting: push the void frame, then ENTER,
    // which runs the suspended computation via the Dispatcher ApStack arm.
    if (target instanceof ApStack ap) {
      // W290: guarded fused push (See Note [W290 Guarded Fused Frame Pushes]
      // in Stack): the exact-fit reserve and the push are one operation.
      if (!f.tryPushContinuation(ApplyFrame.voidFrame())) {
        return f.reserveFailed();
      }
      f.r[0] = ap;
      return Abi.ENTER;
    }
    if (target instanceof Pap pap) {
      return enterOrDrainVoid(f, pap);
    }
    if (target instanceof Info info && info.kind == Abi.FUNCTION) {
      if (info.formalArity == 0) {
        // W290: guarded fused push (see the ApStack arm above).
        if (!f.tryPushContinuation(ApplyFrame.voidFrame())) {
          return f.reserveFailed();
        }
        // Wave 34AJ: a bare formal-0 proxy Info enters its real entry directly.
        f.next = Linker.resolvedImportTarget(info);
        return Abi.CONTINUE;
      }
      return enterOrDrainVoid(f, Pap.ofFunction(info));
    }
    return faultNonFunctionVoid(f, target);
  }

  /**
   * W43-28 shared saturated-or-drain void tail for {@link #applyVoid}: a
   * one-formal PAP speculates through the scalar direct entry, the
   * hidden-class specialization, then the register path; a longer PAP
   * drains contiguous apply frames in place and otherwise extends by one
   * void (a fresh PAP or a saturated enter). The {@code Pap}-target and
   * bare-{@code Info}-target arms of {@link #applyVoid} share this one
   * copy so the hot entry stays under C2 {@code FreqInlineSize} (325 B).
   */
  private static int enterOrDrainVoid(Fiber f, Pap pap) {
    int bad = checkPapApply(f, pap);
    if (bad >= 0) {
      return bad;
    }
    if (pap.arityLeft == 1) {
      // See Note [B2 Single-Pass Saturation] in Pap: one tableswitch pair
      // and one upgrade per saturating step, lent to every probe below.
      int cw = wordCountOf(pap);
      int cr = refCountOf(pap);
      boolean gateOpen = directGateOpen(f);
      Info eff = pap.resolvedFun();
      int direct = tryDirectVoidKnown(f, pap, cw, cr, eff, gateOpen);
      if (direct != Integer.MIN_VALUE) {
        return direct;
      }
      // W15-1: hot-shape hidden-class specialization (refusal-free fallback below).
      int specialized = PapSpecializer.tryEnterVoidKnown(f, pap, cw, cr);
      if (specialized != Integer.MIN_VALUE) {
        return specialized;
      }
      return Pap.enterWithVoidKnown(f, pap, cw, cr, eff);
    }
    int drained = drainApply(f, pap, HEAD_VOID, 0L, null);
    if (drained >= 0) {
      return drained;
    }
    Object result = pap.applyVoid();
    return finish(f, result);
  }

  /**
   * W43-28 out-of-line fault for {@link #applyVoid}: applying void to a
   * non-function value (including {@code null}) faults deterministically
   * with the offending class name; never reached on the hot PAP paths.
   */
  private static int faultNonFunctionVoid(Fiber f, Object target) {
    f.fault(
        "apply of void# to a non-function value: "
            .concat(target == null ? "null" : target.getClass().getName()));
    return Abi.FAULT;
  }

  /**
   * W281: shared saturation-shape guard of {@link #applyRefVoid} (Pap arm
   * passes {@code pap.fun}, bare-Info arm passes its own {@code info}):
   * the verbatim pre-W281 conjunction in its original short-circuit
   * order, outlined as one copy so both hot void entries stay under C2
   * {@code FreqInlineSize} (325 B) with headroom. Pure probe: no stack
   * mutation, no safe point (INV-STACK-001/002/003 unchanged).
   */
  private static boolean fitsRefVoidShape(Fiber f, Pap pap, Info fun) {
    // W291: exact-arity saturation pushes ZERO stack slots (the void takes
    // no lane and no frame), so no stack headroom is sized here at all.
    // The former depth+1 <= limit clause excluded fibers sitting exactly
    // at their limit, whose fallback void-frame push then failed reserve:
    // a saturation that needs nothing was refused for want of one slot.
    return fun != null
        && pap.arityLeft == 2
        && wordCountOf(pap) == fun.wordArgs
        && refCountOf(pap) + 1 == fun.refArgs;
  }

  /** W281 word-lane twin of {@link #fitsRefVoidShape} for {@link #applyWordVoid}. */
  private static boolean fitsWordVoidShape(Fiber f, Pap pap, Info fun) {
    // W291: zero-slot saturation, zero headroom demand (see fitsRefVoidShape).
    return fun != null
        && pap.arityLeft == 2
        && wordCountOf(pap) + 1 == fun.wordArgs
        && refCountOf(pap) == fun.refArgs;
  }

  /**
   * W305: fallback targets that may receive the marker-only void frame in
   * {@link #applyRefVoid}/{@link #applyWordVoid} before the lane apply:
   * thunks (entered by the lane apply) and formal>=1 FUNCTION infos
   * (wrapped by it). Everything else faults in the plain lane apply with
   * no frame pushed, matching {@link #asPap}'s acceptance set.
   */
  private static boolean isRefVoidFallbackTarget(Object target) {
    return target instanceof Thunk
        || (target instanceof Info info && info.kind == Abi.FUNCTION && info.formalArity >= 1);
  }

  /**
   * W32B-2a: apply a reference-lane argument plus a void actual to an
   * unknown function value (the {@code stg_ap_pv} analogue for a void
   * second actual). A {@link Pap} with exactly two formals left whose lane
   * image the reference argument completes saturates in place with zero
   * void-frame push/pop; a bare two-formal {@link Info} function value
   * wraps via {@link Pap#ofFunction} and saturates identically. Every other
   * shape pushes the marker-only void frame and continues through {@link
   * #applyRef}, exactly the sequential protocol.
   */
  public static int applyRefVoid(Fiber f, Object target, Object arg) {
    if (target instanceof Thunk thunk) {
      Pap ind = resolveIndirectionPap(f, thunk, 0, 4);
      if (ind != null) {
        target = ind;
      }
    }
    // W281: both saturation-shape guards ride one shared helper (the
    // bare-Info arm still compares against the caller's own Info, so a
    // lazy-import proxy keeps its pre-W281 verdict); identical order.
    if (target instanceof Pap pap && fitsRefVoidShape(f, pap, pap.fun)) {
      return enterSaturatedRef(f, pap, arg);
    }
    if (target instanceof Info info && info.kind == Abi.FUNCTION && info.formalArity == 2) {
      Pap fn = Pap.ofFunction(info);
      if (fn.arityLeft == 2 && fitsRefVoidShape(f, fn, info)) {
        return enterSaturatedRef(f, fn, arg);
      }
    }
    // W305: validate before the push. The void frame used to be pushed
    // first, so a non-function or malformed-Pap target faulted inside
    // applyRef with the marker frame leaked onto the explicit stack
    // (depth +1 at FAULT). Invalid targets now take the plain applyRef
    // arm, which faults with zero stack mutation; valid targets keep the
    // identical push-then-apply protocol.
    if (target instanceof Pap pap) {
      int bad = checkPapApply(f, pap);
      if (bad >= 0) {
        return bad;
      }
    } else if (!isRefVoidFallbackTarget(target)) {
      return applyRef(f, target, arg);
    }
    // W290: guarded fused push (see the ApStack arm of applyVoid).
    if (!f.tryPushContinuation(ApplyFrame.voidFrame())) {
      return f.reserveFailed();
    }
    return applyRef(f, target, arg);
  }

  /**
   * W32B-2a: apply a word-lane argument plus a void actual (the {@code
   * stg_ap_vv} analogue for a word first actual). Fast-path, bare-function
   * and fallback rules mirror {@link #applyRefVoid}.
   */
  public static int applyWordVoid(Fiber f, Object target, long arg) {
    if (target instanceof Thunk thunk) {
      Pap ind = resolveIndirectionPap(f, thunk, 1, 3);
      if (ind != null) {
        target = ind;
      }
    }
    // W281: word-lane twin of the applyRefVoid guard trim above.
    if (target instanceof Pap pap && fitsWordVoidShape(f, pap, pap.fun)) {
      return enterSaturatedWord(f, pap, arg);
    }
    if (target instanceof Info info && info.kind == Abi.FUNCTION && info.formalArity == 2) {
      Pap fn = Pap.ofFunction(info);
      if (fn.arityLeft == 2 && fitsWordVoidShape(f, fn, info)) {
        return enterSaturatedWord(f, fn, arg);
      }
    }
    // W305: validate before the push (see applyRefVoid).
    if (target instanceof Pap pap) {
      int bad = checkPapApply(f, pap);
      if (bad >= 0) {
        return bad;
      }
    } else if (!isRefVoidFallbackTarget(target)) {
      return applyWord(f, target, arg);
    }
    // W290: guarded fused push (see the ApStack arm of applyVoid).
    if (!f.tryPushContinuation(ApplyFrame.voidFrame())) {
      return f.reserveFailed();
    }
    return applyWord(f, target, arg);
  }

  /** Force {@code thunk}, then apply the word argument to the result. */
  private static int enterThenApplyWord(Fiber f, Thunk thunk, long w) {
    if (!f.reserve(1, 2)) {
      return f.reserveFailed();
    }
    f.pushWordFrame(w, ApplyFrame.word());
    f.r[0] = thunk;
    // Wave 32C: bounded synchronous Thunk -> Pap/Info force (covers applyWord,
    // apply1W, and the applyWordVoid fallback which routes through here).
    int forced = Thunk.forceForApplyDirect(f, thunk, ApplyFrame.word(), f.stackDepthRefs());
    if (forced == Integer.MIN_VALUE) {
      Object fn = f.r[0];
      long a = f.popWordFrame();
      f.r[0] = fn;
      return applyWord(f, fn, a);
    }
    return forced;
  }

  /** Force {@code thunk}, then apply the reference argument to the result. */
  private static int enterThenApplyRef(Fiber f, Thunk thunk, Object arg) {
    if (!f.reserve(0, 3)) {
      return f.reserveFailed();
    }
    f.pushRefFrame(arg, ApplyFrame.ref());
    f.r[0] = thunk;
    // Wave 32C: bounded synchronous Thunk -> Pap/Info force (covers applyRef,
    // apply1R, applyRR/RW oversaturation tails, and the applyRefVoid fallback
    // which routes through here).
    int forced = Thunk.forceForApplyDirect(f, thunk, ApplyFrame.ref(), f.stackDepthRefs());
    if (forced == Integer.MIN_VALUE) {
      Object fn = f.r[0];
      Object a = f.popRefFrame();
      f.r[0] = fn;
      return applyRef(f, fn, a);
    }
    return forced;
  }

  /** Force {@code thunk}, then deliver the void to the forced function (VD-2 case (a)). */
  private static int enterThenApplyVoid(Fiber f, Thunk thunk) {
    // W291: guarded fused push (exact (0, 1) reserve inside the helper).
    if (!f.tryPushContinuation(ApplyFrame.voidFrame())) {
      return f.reserveFailed();
    }
    f.r[0] = thunk;
    // Wave 32C: bounded synchronous Thunk -> Pap/Info force (covers
    // applyVoid, e.g. bracket_'s catch# (Thunk io) path, letting
    // tryUnwindSyncRaiseInline run without bouncing).
    int forced = Thunk.forceForApplyDirect(f, thunk, ApplyFrame.voidFrame(), f.stackDepthRefs());
    if (forced == Integer.MIN_VALUE) {
      Object fn = f.r[0];
      f.popFrame(ApplyFrame.voidFrame());
      f.r[0] = fn;
      return applyVoid(f, fn);
    }
    return forced;
  }

  /**
   * B3 cold arm of {@link #asPap}: the formal-0 function fault (see Note [B3
   * Cold-Path Outlining for C2/Graal]). Never returns non-null; the message is
   * byte-identical to the inline fault it replaces.
   */
  private static Pap faultFormalZero(Fiber f, String name) {
    f.fault(
        "apply of lane argument to formal-0 function (entered, never a value): "
            .concat(String.valueOf(name)));
    return null;
  }

  /**
   * B3 cold arm of {@link #asPap}: the non-function fault (see Note [B3
   * Cold-Path Outlining for C2/Graal]). Never returns non-null; the message is
   * byte-identical to the inline fault it replaces.
   */
  private static Pap faultNonFunction(Fiber f, Object target) {
    f.fault(
        "apply of non-function: "
            .concat(target == null ? "null" : target.getClass().getName()));
    return null;
  }

  /**
   * B3 cold arm of {@link #finish}: the unexpected-result fault (see Note [B3
   * Cold-Path Outlining for C2/Graal]). Never taken on the Pap/Saturated
   * paths; the message is byte-identical to the inline fault it replaces.
   */
  private static int faultUnexpectedResult(Fiber f, Object result) {
    return f.fault("PAP apply returned unexpected ".concat(result.getClass().getName()));
  }

  /*
   * Note [W305 Malformed Pap Saturation Guard]
   * ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
   * Pap constructors validate fun/arityLeft/reps-length but never the
   * captured lane counts against the function's physical lanes, and the
   * saturating enter paths install only the captured lanes (capacity
   * check only, see the malformed-PAP discussion in CafEntryOps): a Pap
   * capturing fewer lanes than its function declares silently mis-entered
   * with stale/zeroed register lanes instead of faulting. Every generic
   * apply entrypoint now proves the shape before delegating: captured
   * lanes never exceed the resolved function's lanes and remaining lanes
   * never exceed remaining formals (each formal consumes at most one
   * lane; void formals consume none) — a shape no remaining-formal
   * assignment can realize. Lane-kind fidelity of a saturating actual
   * (e.g. a void supplied to a lane formal, the committed Wave9 vsat
   * shape) stays the caller's contract and still enters; the drain arm
   * additionally proves its assembled lane image lands exactly on the
   * physical totals (drainedImageFits). Violations fault deterministically
   * (faultMalformedPap)
   * before any Pap extension, drain pop, or enter. The PIC fallbacks in
   * ApplyBootstrap cache a shape only after a successful apply, so a
   * malformed shape can never poison a direct-entry guard chain.
   */

  /** Shape proof of Note [W305 Malformed Pap Saturation Guard]; pure probe. */
  static boolean papShapeOk(Pap pap) {
    Info eff = pap.resolvedFun();
    int cw = wordCountOf(pap);
    int cr = refCountOf(pap);
    if (cw > eff.wordArgs || cr > eff.refArgs) {
      return false;
    }
    return (eff.wordArgs - cw) + (eff.refArgs - cr) <= pap.arityLeft;
  }

  /** Cold malformed-PAP fault (See Note [W305 Malformed Pap Saturation Guard]). */
  private static int faultMalformedPap(Fiber f, Pap pap) {
    Info eff = pap.resolvedFun();
    f.fault(
        "apply to malformed PAP: function "
            .concat(eff.name)
            .concat(" declares ")
            .concat(String.valueOf(eff.wordArgs))
            .concat(" word + ")
            .concat(String.valueOf(eff.refArgs))
            .concat(" ref lanes, PAP captured ")
            .concat(String.valueOf(wordCountOf(pap)))
            .concat(" word + ")
            .concat(String.valueOf(refCountOf(pap)))
            .concat(" ref with arityLeft ")
            .concat(String.valueOf(pap.arityLeft)));
    return Abi.FAULT;
  }

  /** -1 when the shape proof passes, else the malformed-PAP fault status. */
  private static int checkPapApply(Fiber f, Pap pap) {
    return papShapeOk(pap) ? -1 : faultMalformedPap(f, pap);
  }

  private static Pap asPap(Fiber f, Object target) {
    if (target instanceof Pap pap) {
      if (!papShapeOk(pap)) {
        faultMalformedPap(f, pap);
        return null;
      }
      return pap;
    }
    if (target instanceof Info info && info.kind == Abi.FUNCTION) {
      if (info.formalArity < 1) {
        return faultFormalZero(f, info.name);
      }
      return Pap.ofFunction(info);
    }
    return faultNonFunction(f, target);
  }

  private static int finish(Fiber f, Object result) {
    if (result instanceof Pap pap) {
      f.r[0] = pap;
      return Abi.RETURN;
    }
    if (result instanceof Pap.Saturated sat) {
      return Pap.enter(f, sat);
    }
    return faultUnexpectedResult(f, result);
  }
}
