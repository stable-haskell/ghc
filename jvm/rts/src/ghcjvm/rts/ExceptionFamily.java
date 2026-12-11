// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

/**
 * W279 (Phase-2 perf, {@code exception:sync}): allocation-free
 * no-exception fast-path pops for the compiled catch and mask frame
 * families.
 *
 * <p>Note [ExceptionFamily zero-mutation declines]: the existing inline
 * pops ({@link CatchFrame#popCompiledInline} siblings,
 * {@link MaskFrame#finishInline}) pop the frame first and only then run
 * the async/fuel/fast-runtime verdict, so a decline strands a
 * half-popped frame the dispatcher must repair. The entries here run
 * every verdict <em>before</em> any mutation — checking, poll word,
 * fuel headroom, exact fused geometry (return point, catch Info below
 * it), pending-async probe, and finally {@link CatchFrame#isFastRuntime}
 * (the same decoupled gate the inline pops use, consulted last exactly
 * as {@link MaskFrame#finishInline}'s B2 shape consults it) — so a
 * decline is one predictable branch with the stack, mask, and fuel
 * bit-identical, and the caller falls back to the existing inline pop
 * unchanged. On success the ref slots are bulk-nulled under one
 * {@code rsp} store with a single causal truncate (the
 * {@link Fiber#popRefFrame} monotonicity argument), the word lane(s)
 * go through the existing {@link Fiber#popW} (the word bank is
 * private), a folded nested mask (Wave 29AY P1 bits in the packed
 * word) restores the pre-catch mask from the word's low byte, and
 * exactly one fuel unit is charged. No object, array, or string is
 * allocated on either leg (INV-STACK-002/003: all state stays on the
 * explicit Fiber stack).
 *
 * <p>Geometries accepted by {@link #popCatchNoExc} are exactly the
 * fused pushes: compiled {@code (4 refs, 1 word)}, lazy2 {@code (5, 1)},
 * lazy-wide {@code (7, 3)}; every other shape declines before mutation.
 */
public final class ExceptionFamily {
  private ExceptionFamily() {}

  /**
   * Shared verdict, consulted before any mutation: no checking fiber,
   * no delivery due, fuel headroom for the single charge, and the
   * decoupled fast-runtime gate (last, so checking/poll/fuel declines
   * skip the property probe entirely).
   *
   * <p>Wave 290-e15: the delivery test folds inline (the outlined
   * {@code deliveryDue} helper it replaces cost one invoke per verdict
   * on every catch/mask pop). The conjunct order is the old helper's
   * exact De Morgan dual, short-circuit for short-circuit: poll word
   * first, folded no-async-throw switchpoint second, the {@code
   * hasPendingAsync} queue probe only once the switchpoint has fallen
   * (INV-RTS-002: a live {@code throwTo} flips the switchpoint and
   * re-arms this probe), fast-runtime gate last.
   */
  private static boolean verdictOk(Fiber f) {
    return !f.checking && f.fuel > 1 && f.pollFlags == 0
        && (RtsSwitchPoints.isNoAsyncThrow() || !f.hasPendingAsync())
        && CatchFrame.isFastRuntime();
  }

  /**
   * Bulk no-exception pop of a fused catch frame whose guarded action
   * returned normally into {@code expectedPop} at
   * {@code expectedDepthRefs}. The catch-slot identity
   * ({@code rs[rsp-2] == catchInfo}) is exact, never name-based.
   * Returns false with zero mutation on any decline.
   */
  public static boolean popCatchNoExc(
      Fiber f, Info expectedPop, int expectedDepthRefs, Info catchInfo,
      int refSlots, int wordSlots) {
    boolean shape = (refSlots == 4 && wordSlots == 1) || (refSlots == 5 && wordSlots == 1)
        || (refSlots == 7 && wordSlots == 3);
    if (f == null || expectedPop == null || catchInfo == null || !shape) {
      return false;
    }
    int p = f.rsp;
    // Wave 286-e12: direct committedR+rsp read (the shape CatchFrame's own
    // inline legs already use) instead of the virtual stackDepthRefs() hop,
    // plus a word-floor guard: without it a word-stolen frame reached the
    // popW loop below and threw ArrayIndexOutOfBoundsException AFTER the
    // ref slots were already nulled (partial mutation on a decline path).
    // stackDepthWords() < wordSlots now declines here with zero mutation.
    if (p < refSlots || f.committedR + p != expectedDepthRefs
        || f.stackDepthWords() < wordSlots) {
      return false;
    }
    Object[] rs = f.rs;
    if (rs[p - 1] != expectedPop || rs[p - 2] != catchInfo) {
      return false;
    }
    if (!verdictOk(f)) {
      return false;
    }
    int base = p - refSlots;
    // Wave 289-e15: per-geometry unrolled bulk nulling (the W288
    // CatchFrame precedent): straight-line stores under the one rsp
    // store + single causal truncate, no loop counter on the hot
    // catch-pop trajectory. Slot identities were verdict-checked above.
    if (wordSlots == 1) {
      rs[base] = null;
      rs[base + 1] = null;
      rs[base + 2] = null;
      rs[base + 3] = null;
      if (refSlots == 5) {
        rs[base + 4] = null;
      }
    } else {
      rs[base] = null;
      rs[base + 1] = null;
      rs[base + 2] = null;
      rs[base + 3] = null;
      rs[base + 4] = null;
      rs[base + 5] = null;
      rs[base + 6] = null;
    }
    f.rsp = base;
    if (f.activeThunkUpdateDepth != 0) {
      f.truncateCausalToRsp(f.committedR + base);
    }
    // Wave 286-e12 / 289-e15: the packed word is the FIRST word pushed
    // (bottom of the word span), hence the last popW result in every
    // geometry; the wide leg unrolls its three pops explicitly.
    long packed;
    if (wordSlots == 1) {
      packed = f.popW();
    } else {
      f.popW();
      f.popW();
      packed = f.popW();
    }
    // Folded nested mask (lazy geometries): no MaskFrame exists to
    // restore, so the pre-catch mask rides in the packed word's low
    // byte. Plain savedMask words never carry bit 30: one branch.
    // Wave 290-e15: the bit test is inlined here (the
    // CatchFrame.restoreNestedMaskIfFolded/hasNestedMask pair it calls
    // costs two invokes per catch pop on the sync trajectory); the
    // verdict is bit-identical — bit 30 gates, low byte restores —
    // exactly the MaskFrame.finishNestedInline single-pass shape.
    if ((packed & CatchFrame.NESTED_MASK_ACTIVE_BIT) != 0) {
      f.mask = (int) packed & 0xFF;
    }
    if (f.specialTop != 0) {
      f.dropTopSpecialIf(catchInfo);
    }
    --f.fuel;
    return true;
  }

  /**
   * No-exception completion of a pushed {@link MaskFrame} at exact
   * ref-depth {@code expectedDepthRefs}: restores {@code f.mask} from
   * the popped word. Returns false with zero mutation on any decline
   * (the caller then takes {@link MaskFrame#finishInline}).
   */
  public static boolean finishMaskNoExc(Fiber f, int expectedDepthRefs) {
    // Wave 286-e12: direct depth read (see popCatchNoExc) and a word-floor
    // guard so a word-stolen mask frame declines with zero mutation instead
    // of throwing from popW() after popR() already dropped the frame ref.
    // Wave 290-e15: the frame identity is read once into a local (the
    // identity check and the special-stack drop below each spelled
    // MaskFrame.frame(), two invokes for one static-final read).
    Info frame = MaskFrame.frame();
    if (f == null || f.rsp < 1 || f.committedR + f.rsp != expectedDepthRefs
        || f.stackDepthWords() < 1
        || f.rs[f.rsp - 1] != frame || !verdictOk(f)) {
      return false;
    }
    // Wave 289-e15: one fused popWordFrame (nulls the ref slot, pops the
    // saved-mask word, single causal truncate) replaces the popR/popW
    // pair: identical final rsp/wsp and truncate argument on success.
    f.mask = (int) f.popWordFrame();
    if (f.specialTop != 0) {
      f.dropTopSpecialIf(frame);
    }
    --f.fuel;
    return true;
  }

  /**
   * No-exception verdict for the skipped-push leg of
   * {@link MaskFrame#finishInline} ({@code signedDepth <= 0}): when
   * {@code expectedSkipTop} names the non-tail continuation pushed at
   * {@code -signedDepth} it must still be on top; a null top skips the
   * geometry check. Charges one fuel unit on success; zero mutation
   * on decline.
   */
  public static boolean finishMaskSkippedNoExc(Fiber f, int signedDepth, Info expectedSkipTop) {
    if (f == null || signedDepth > 0) {
      return false;
    }
    if (expectedSkipTop != null
        && (f.rsp < 1 || f.committedR + f.rsp != -signedDepth || f.rs[f.rsp - 1] != expectedSkipTop)) {
      return false;
    }
    if (!verdictOk(f)) {
      return false;
    }
    --f.fuel;
    return true;
  }
}
