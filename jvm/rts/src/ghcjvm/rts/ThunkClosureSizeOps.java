// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

/**
 * Dynamic-THUNK {@code closureSize#} measurement (Goal 0024
 * THUNK-CLOSURE-SIZE-ADOPTED narrow extension).
 *
 * <p>Admitted input is exactly: a dynamic (non-CAF) {@link Thunk} in
 * {@link Thunk#UNEVALUATED} state whose captured environment passes the
 * existing package-private count seam {@code
 * StackDecodeItbl.validateThunk(t, "closureSize#")}. The size is the
 * pinned native shape {@code 2 + ptrs + nonptrs} machine words: the
 * two-word {@code StgThunk} header ({@code StgHeader + smp}) plus one
 * word per classified guest pointer plus one word per full-width
 * non-pointer word lane. It is the OBSERVED shape, never a max-payload
 * bound: minimum total 2, and a zero-payload THUNK measures 2.
 *
 * <p>Seam discipline: exactly ONE {@code validateThunk} call per
 * measurement, reading only {@code ThunkObservation.ptrs/nonptrs}.
 * This path never attaches heap metadata, never materializes images,
 * and never touches IPE/ordinals/caches: {@code attachThunkInfo},
 * {@code imageForThunk}, and every ordinal helper are never called
 * here. The pure constructor seam ({@link
 * HeapClosureOps#constructorSizeWords}) is untouched and unreimplemented.
 *
 * <p>Fault mapping (mirrors {@link
 * HeapClosureOps#constructorSizeWords}): every gate refusal becomes an
 * {@link IllegalStateException} carrying the EXACT refusal message
 * text, so the integrator's {@code HeapClosureOps} branch can map it to
 * its own fault channel verbatim. A null subject throws {@link
 * IllegalStateException} with the exact {@code closureSize#} refusal
 * text below — never {@link NullPointerException}. This method never
 * enters, never forces, never chases, and never parks.
 *
 * <p>See Note [B3 Alloc-Counters Inline Budget] in {@link AllocationCharge}:
 * the hot entry keeps only the single gate call and the word sum; the
 * null-carrier and gate-refusal throws live in outlined helpers.
 */
public final class ThunkClosureSizeOps {
  private ThunkClosureSizeOps() {}

  /** Two-word nonprofiling 64-bit {@code StgThunk} header, in machine words. */
  public static final int THUNK_HEADER_WORDS = 2;

  /**
   * Pure logical THUNK size in machine words: {@code 2 + ptrs +
   * nonptrs} over the gate-classified observation.
   *
   * @param t the THUNK to measure; dynamic UNEVALUATED full-width only
   * @return the pinned native closure extent in machine words (minimum 2)
   * @throws IllegalStateException with the exact {@code closureSize#}
   *     refusal text when the gate refuses (including a null subject)
   */
  public static int thunkSizeWords(Thunk t) {
    if (t == null) {
      return rejectNullCarrier();
    }
    final StackDecodeItbl.ThunkObservation obs;
    try {
      obs = StackDecodeItbl.validateThunk(t, "closureSize#");
    } catch (StackDecodeItbl.ThunkGateRefusal refused) {
      return rethrowRefusal(refused);
    }
    return THUNK_HEADER_WORDS + obs.ptrs + obs.nonptrs;
  }

  /**
   * Cold null-carrier refusal, outlined (See Note [B3 Alloc-Counters Inline Budget] in {@link AllocationCharge}): the exact {@code closureSize#}
   * diagnostic, still never {@link NullPointerException}.
   * Never returns normally.
   */
  private static int rejectNullCarrier() {
    throw new IllegalStateException("REFUSED: closureSize# on a null THUNK carrier");
  }

  /**
   * Cold gate-refusal mapping, outlined (See Note [B3 Alloc-Counters Inline Budget] in {@link AllocationCharge}): carries the EXACT refusal message
   * text, so the integrator maps it verbatim. Never returns normally.
   */
  private static int rethrowRefusal(StackDecodeItbl.ThunkGateRefusal refused) {
    throw new IllegalStateException(refused.getMessage());
  }
}
