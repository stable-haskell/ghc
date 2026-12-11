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
   * Cold pending-delivery tail of the verdict (Wave 29AR shape, same
   * order as {@link MaskFrame#finishInline}): outlined so the hot
   * clean-fiber verdict stays on the poll word plus the folded
   * no-async-throw switchpoint.
   */
  private static boolean deliveryDue(Fiber f) {
    return f.pollFlags != 0
        || (!RtsSwitchPoints.isNoAsyncThrow() && f.hasPendingAsync());
  }

  /**
   * Shared verdict, consulted before any mutation: no checking fiber,
   * no delivery due, fuel headroom for the single charge, and the
   * decoupled fast-runtime gate (last, so checking/poll/fuel declines
   * skip the property probe entirely).
   */
  private static boolean verdictOk(Fiber f) {
    return !f.checking && f.fuel > 1 && !deliveryDue(f) && CatchFrame.isFastRuntime();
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
    if (p < refSlots || f.stackDepthRefs() != expectedDepthRefs) {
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
    for (int i = base; i < p; i++) {
      rs[i] = null;
    }
    f.rsp = base;
    if (f.activeThunkUpdateDepth != 0) {
      f.truncateCausalToRsp(f.committedR + base);
    }
    long packed = 0;
    for (int i = 0; i < wordSlots; i++) {
      packed = f.popW();
    }
    // Folded nested mask (lazy geometries): no MaskFrame exists to
    // restore, so the pre-catch mask rides in the packed word's low
    // byte. Plain savedMask words never carry bit 30: one branch.
    CatchFrame.restoreNestedMaskIfFolded(f, packed);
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
    if (f == null || f.rsp < 1 || f.stackDepthRefs() != expectedDepthRefs
        || f.rs[f.rsp - 1] != MaskFrame.frame() || !verdictOk(f)) {
      return false;
    }
    f.popR();
    f.mask = (int) f.popW();
    if (f.specialTop != 0) {
      f.dropTopSpecialIf(MaskFrame.frame());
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
        && (f.rsp < 1 || f.stackDepthRefs() != -signedDepth || f.rs[f.rsp - 1] != expectedSkipTop)) {
      return false;
    }
    if (!verdictOk(f)) {
      return false;
    }
    --f.fuel;
    return true;
  }
}
