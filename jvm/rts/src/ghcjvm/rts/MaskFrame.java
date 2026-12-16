// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

/**
 * MASK_RESTORE frame. The word under the Info is the mask to restore on
 * return and on unwind.
 *
 * <p>The frame is transparent to the in-flight result: it consumes no
 * registers itself ({@code wordArgs}/{@code refArgs} are exactly zero),
 * and the checking live extent resolves through it to the opaque frame
 * below ({@link Fiber}'s opaque-receiver rule), which declares the exact
 * live result geometry. A blanket full-bank arity would make that
 * validation vacuous and mislabel stale registers as snapshot roots.
 *
 * <p>Retention note (pre-existing baseline, not this delta's): a mask
 * entry contributes an empty direct register prefix, so the in-flight
 * result is not a direct root; it stays reachable through the baseline
 * whole-bank copies (the snapshot's {@code rRegs} clone plus
 * {@code Fiber.resumeSnap}, which already copies and traces the whole
 * register bank).
 */
public final class MaskFrame extends Code {
  private MaskFrame() {}

  /**
   * Wave 29AY: fast-runtime gate, decoupled from the {@code
   * ghcjvm.allowUserFfi} FFI capability gate (same rule as {@link
   * CatchFrame#isFastRuntime}: {@code allowUserFfi} is an FFI permission,
   * never a speed toggle and never consulted here). The inline unmask path
   * goes fast whenever {@code -Dghcjvm.fastRuntime} is unset-but-profiled
   * or {@code "true"}: an explicit {@code -Dghcjvm.fastRuntime=false}
   * disables it, and a both-unset JVM keeps the legacy slow default. A
   * startup grant ({@code fastRuntime=true} or {@code allowUserFfi=true},
   * including class-load under a live harness grant as the Wave 35A suite
   * relies on) freezes the grant with zero property lookup, otherwise
   * live reads per guard honor mid-JVM toggles. The live rule tests only
   * the FFI flag's presence, never its value. {@code f.checking} stays a
   * call-site conjunct.
   */
  private static final boolean FAST_RUNTIME_STARTUP_ON =
      "true".equalsIgnoreCase(System.getProperty("ghcjvm.fastRuntime"))
          || "true".equalsIgnoreCase(System.getProperty("ghcjvm.allowUserFfi"));

  /**
   * Wave 29AY: decoupled fast-runtime gate for the inline unmask path.
   * B3: the startup grant stays inline (one folded static load); the live
   * property probe rides outlined in {@link #isFastRuntimeLiveCold} so the
   * unmask entries keep no synchronized map lookups in their inline bodies
   * (See Note [B3 Hot-Cold Inline Splits] in MVar). Same reads, same
   * order, same verdicts: the grant short-circuits first exactly as
   * before, otherwise the live probe honors mid-JVM toggles.
   */
  private static boolean isFastRuntime() {
    return FAST_RUNTIME_STARTUP_ON || isFastRuntimeLiveCold();
  }

  /** B3 cold tail of {@link #isFastRuntime}: the live property probe. */
  private static boolean isFastRuntimeLiveCold() {
    String fastRuntime = System.getProperty("ghcjvm.fastRuntime");
    if (fastRuntime != null) {
      return !"false".equalsIgnoreCase(fastRuntime);
    }
    // fastRuntime unset: any explicit profile flag (pure or native) opts
    // into the fast runtime; both-unset keeps the legacy slow default.
    return System.getProperty("ghcjvm.allowUserFfi") != null;
  }

  private static final MaskFrame CODE = new MaskFrame();
  private static final Info FRAME = Info.block(CODE, 0, Abi.RETURN_POINT, "<mask>", 0, 0, 1, 0);

  public static Info frame() {
    return FRAME;
  }

  /**
   * Returns false when reserve fails (raised is set). The record uses the
   * narrowed {@link Fiber#pushMaskInfo} (identical verdict to the generic
   * {@code pushInfo} for a mask frame, minus the kind dispatch, so this
   * per-{@code mask_} push stays under HotSpot C2's inline budget).
   */
  public static boolean push(Fiber f, int previousMask) {
    if (!f.reserve(1, 1)) {
      return false;
    }
    f.pushW(previousMask);
    f.pushMaskInfo();
    return true;
  }

  /**
   * Cold pending-async probe of {@link #finishInline} (WO-W29AR): the unmask
   * boundary must bounce the dispatcher (zero {@code f.fuel}, return false)
   * whenever a delivery could be due, so a pending {@code throwTo} is
   * delivered at exactly this boundary (INV-RTS-002). Outlined so the hot
   * clean-fiber path stays straight-line for C2.
   *
   * <p>Wave 29AY (P1/P3 unmask half): the static {@code isNoAsyncThrow}
   * speculation is tested first with a single volatile {@code pollFlags}
   * bank load on the clean path (the switchpoint folds in the JIT, so the
   * steady state is one static read plus one volatile read, and the virtual
   * {@code hasPendingAsync} probe still runs only after the switchpoint
   * falls). Verdict-identical to the replaced condition.
   *
   * <p>Wave 290-e15: both call sites now test the poll word inline
   * before reaching this probe (the B2 poll-first leg moved to {@link
   * #finishInline}/{@link #finishNestedInline}), so the cold tail drops
   * its own poll re-read: entered only with {@code pollFlags == 0}
   * observed, the verdict is the switchpoint/queue decision alone,
   * bit-identical at both sites (INV-RTS-002 unchanged).
   */
  private static boolean hasPendingDelivery(Fiber f) {
    if (RtsSwitchPoints.isNoAsyncThrow()) {
      return false;
    }
    return f.hasPendingAsync();
  }

  /**
   * Wave 30G: unified inline fast-path completion when the masked/unmasked
   * action returned {@link Abi#RETURN} directly across {@code applyVoid}.
   *
   * <ul>
   *   <li>When {@code signedDepth > 0}, a {@code MaskFrame} was pushed at
   *       exact ref-depth {@code signedDepth}; if the action returned to an
   *       inner frame above {@code FRAME} (e.g. {@code ApplyFrame} or
   *       {@code UnderflowFrame}), leaves {@code FRAME} on the stack for
   *       {@code Dispatcher.runInner} and returns false. Otherwise pops
   *       {@code FRAME} and restores {@code f.mask}.</li>
   *   <li>When {@code signedDepth <= 0}, {@code f.mask == newMask} skipped
   *       pushing a {@code MaskFrame}; if {@code expectedSkipTop != null}
   *       (non-tail continuation frame pushed at {@code -signedDepth}),
   *       verifies {@code expectedSkipTop} is still at the top of the stack
   *       before granting inline continuation resume.</li>
   * </ul>
   *
   * <p>Zeroes {@code f.fuel} whenever {@code pollFlags != 0} or
   * {@code hasPendingAsync()} is armed so even a {@code Tail} unmask inside
   * a {@code directCall} forces an immediate {@code Dispatcher} bounce and
   * delivers pending async {@code throwTo} at the exact unmask boundary
   * (INV-RTS-002).
   */
  public static boolean finishInline(Fiber f, int signedDepth, Info expectedSkipTop) {
    if (signedDepth > 0) {
      // Wave 289-e15: direct committedR+rsp / rs-top reads (the W286
      // ExceptionFamily precedent) instead of the depth/topInfo hops;
      // the rsp<1 guard declines fail-closed where the old cast read
      // threw on a coincidentally depth-matching empty stack. The fused
      // popWordFrame replaces the popR/popW pair (identical final
      // rsp/wsp and single causal truncate).
      if (f.rsp < 1 || f.committedR + f.rsp != signedDepth || f.rs[f.rsp - 1] != FRAME) {
        return false;
      }
      f.mask = (int) f.popWordFrame();
      // W35G: zero side-stack entries means FRAME cannot be referenced above
      // the top, so the scan is a proven no-op (identical to the callee's
      // early-out, minus the call and the bank loads).
      if (f.specialTop != 0) {
        f.dropTopSpecialIf(FRAME);
      }
    } else if (expectedSkipTop != null) {
      int expectedDepth = -signedDepth;
      // Wave 289-e15: direct depth/top reads, same rsp<1 fail-closed
      // guard as the pushed leg above.
      if (f.rsp < 1 || f.committedR + f.rsp != expectedDepth || f.rs[f.rsp - 1] != expectedSkipTop) {
        return false;
      }
    }
    // W35G: every production async enqueue retires the no-async-throw
    // speculation first (Fiber.enqueueAsync), so a pending queue implies a
    // flipped switchpoint; skip the queue probe while it still holds (the
    // pollFlags word stays authoritative either way). INV-RTS-002 intact:
    // any live throwTo flips the switchpoint and re-arms this check.
    // Outlined cold (WO-W29AR); see hasPendingDelivery for the identical
    // condition. Wave 290-e15: the poll word is tested inline first, so
    // the delivery-due bounce leg (exactly the async throwTo crossing
    // INV-RTS-002 exists for) skips the outlined probe call; the helper
    // re-reads the word on the clean leg, verdict bit-identical.
    if (f.pollFlags != 0 || hasPendingDelivery(f)) {
      f.fuel = 0L;
      return false;
    }
    // Wave 29AY: decoupled fast-runtime gate (NOT the FFI snapshot): the
    // unmask stays inline under --profile pure.
    // B2: checking first. The verdict is identical (pure && chain, fuel
    // decrement still last), but checking fibers skip the live
    // fast-runtime property probes entirely.
    return !f.checking
        && isFastRuntime()
        && --f.fuel > 0;
  }

  /**
   * Wave 293: async/fuel verdict tail of {@link #finishNestedInline},
   * factored out so the nested entry keeps only its fail-closed mask
   * guards inline. Poll word first: the delivery-due bounce leg skips the
   * outlined {@link #hasPendingDelivery} probe exactly as before (W35G:
   * every production enqueue retires the no-async-throw speculation
   * first, so a pending queue implies a flipped switchpoint and the poll
   * word stays authoritative while it holds; INV-RTS-002 intact). Then
   * the Wave 29AY decoupled fast-runtime gate with checking first (B2:
   * identical pure {@code &&} verdict, fuel decrement still last).
   * {@link #finishInline} keeps its own inline poll-first leg (the
   * Wave 290-e15 shape pinned by its triad); the two tails are
   * verdict-identical by construction.
   */
  private static boolean finishVerdict(Fiber f) {
    if (f.pollFlags != 0 || hasPendingDelivery(f)) {
      f.fuel = 0L;
      return false;
    }
    return !f.checking
        && isFastRuntime()
        && --f.fuel > 0;
  }

  /**
   * Wave 29AY (P1): inline normal-path completion for a statically-folded
   * nested mask (no {@code MaskFrame} was pushed; the nested mask rides in
   * the enclosing lazy catch frame's packed word, see {@link
   * CatchFrame#withNestedMask}).
   *
   * <p>Fail-closed with zero mutation before the verdict: {@code packedWord}
   * must carry the fold and {@code f.mask} must still hold the folded value
   * (any clobber — an inner restore, an intervening catch, a word spill —
   * declines and the caller takes the dispatcher path). On success restores
   * the pre-mask {@code f.mask} from the word's low byte and runs the exact
   * {@link #finishInline} async/fuel verdict, so a pending {@code throwTo}
   * is still delivered at exactly this unmask boundary (INV-RTS-002) and
   * every semantic safe point keeps its mask on the explicit {@link Fiber}
   * stack (INV-STACK-002/003).
   *
   * @param f the running fiber
   * @param packedWord the enclosing lazy catch frame's packed word
   * @return true when the folded mask exited inline (mask restored)
   */
  public static boolean finishNestedInline(Fiber f, long packedWord) {
    // Wave 289-e15: single-pass bit tests inline (the hasNestedMask and
    // nestedMaskValue calls each re-tested the packed word): bit 30
    // gates the fold, bit 31 selects the folded value, the low byte is
    // the saved pre-mask mask. Verdict-identical, zero mutation on decline.
    if ((packedWord & CatchFrame.NESTED_MASK_ACTIVE_BIT) == 0) {
      return false;
    }
    int folded =
        (packedWord & CatchFrame.NESTED_MASK_UNINTERRUPTIBLE_BIT) != 0
            ? Abi.MASKED_UNINTERRUPTIBLE
            : Abi.MASKED_INTERRUPTIBLE;
    if (f.mask != folded) {
      return false;
    }
    int restored = ((int) packedWord) & 0xFF;
    // Fail closed on a corrupt packed word: the only legal saved masks
    // are the three Abi encodings (cf. ContinuationCapture.validMask).
    // Installing any other value would poison getMaskingState# and
    // every later delivery/mask verdict on this fiber.
    if (restored != Abi.UNMASKED
        && restored != Abi.MASKED_UNINTERRUPTIBLE
        && restored != Abi.MASKED_INTERRUPTIBLE) {
      return false;
    }
    f.mask = restored;
    // Wave 293: shared poll-first verdict tail (see finishVerdict).
    return finishVerdict(f);
  }

  @Override
  public int run(int label, Fiber f) {
    // Wave 289-e15: fused popWordFrame (see finishInline): one call, one
    // causal truncate check on this per-unwind mask crossing.
    f.mask = (int) f.popWordFrame();
    return Abi.RETURN;
  }

  @Override
  public int unwind(Fiber f) {
    // Wave 289-e15: fused popWordFrame — the raise trajectory crosses
    // one mask frame per level, so this halves the per-level pop calls.
    f.mask = (int) f.popWordFrame();
    return Abi.RAISE;
  }

  @Override
  public Info info(int label) {
    return FRAME;
  }
}
