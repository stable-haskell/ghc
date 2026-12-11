// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

/**
 * Explicit Haskell stack SPI (W0.7 / ADR 0012).
 *
 * <p>{@link Fiber} implements this interface. Segment restore and
 * {@link UnderflowFrame} collaboration stay package-private on {@code Fiber};
 * async packaging ({@code resumeSnap}, {@code snapAndPop}) is not part of this
 * freeze.
 */
public interface Stack {
  /**
   * Make room for {@code words} word slots and {@code refs} reference slots.
   * Returns false when the logical stack limit would be exceeded.
   */
  boolean reserve(int words, int refs);

  void pushW(long v);

  void pushR(Object o);

  /** Push a frame's return {@link Info}, which is always on top of its slots. */
  void pushInfo(Info i);

  /**
   * Push a normal (non-special) continuation {@link Info} on top of its
   * slots; checking stacks refuse special frames. {@code Fiber} is the sole
   * implementor, so this completes the SPI the fused defaults compose over.
   */
  void pushContinuation(Info i);

  /**
   * W289 cold underflow refusal for the fused-pop defaults below: thrown
   * before either slot is popped, so a short stack is left exactly as
   * found instead of half-popped (INV-STACK-001/002/003).
   */
  static IllegalStateException fusedPopUnderflow() {
    return new IllegalStateException("fused frame pop exceeds stack depth");
  }

  /**
   * W279 fused frame pushes: argument slot plus its {@link Info} on top, in
   * one call (one pointer/rhw update, one {@code framesPushed} increment).
   * The defaults compose the paired {@code pushR}/{@code pushW} +
   * {@link #pushContinuation} sequence; {@code Fiber} overrides both with a
   * straight-line body so hot apply paths pay no second dispatch. Checking
   * fibers refuse special frames before any mutation (the paired sequence
   * could leave the argument slot pushed when the Info push refused).
   */
  default void pushRefFrame(Object o, Info i) {
    pushR(o);
    pushContinuation(i);
  }

  /** Word-lane twin of {@link #pushRefFrame}. */
  default void pushWordFrame(long v, Info i) {
    pushW(v);
    pushContinuation(i);
  }

  /*
   * Note [W290 Guarded Fused Frame Pushes]
   * ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
   * The fused pushes above assume the caller already reserved the frame's
   * slots; a caller that forgets (or reserves for a larger slow-path peak
   * than the frame actually needs) either overflows the bank or refuses
   * late. The three {@code tryPush*} defaults fold the exact-fit reserve
   * into the push itself: one {@link #reserve} for precisely the frame's
   * slots (ref frame: 2 refs; word frame: 1 word + 1 ref; bare
   * continuation: 1 ref) and only then the fused push, so a refused reserve
   * returns {@code false} with zero slots written and a taken push is
   * guaranteed bank- and limit-safe. {@code Fiber} overrides the inner
   * pushes but not these defaults, so its fused single-truncate bodies run
   * unchanged behind the same reserve. Single-frame slow-to-fast sites
   * (the void-frame fallbacks in Apply) route through here instead of
   * repeating the reserve/push pair; Pap oversaturation arms and the
   * multi-frame cold arms keep their explicit upfront reserve plus fused
   * push, which stays the atomic gate. No safe point sits inside a tryPush
   * (INV-STACK-001..005 unchanged).
   */

  /**
   * Guarded {@link #pushRefFrame}: reserves (0, 2) first; on refusal no
   * slot is written and the caller reports via {@code reserveFailed()}.
   */
  default boolean tryPushRefFrame(Object o, Info i) {
    if (!reserve(0, 2)) {
      return false;
    }
    pushRefFrame(o, i);
    return true;
  }

  /** Guarded {@link #pushWordFrame}: reserves (1, 1) first; see {@link #tryPushRefFrame}. */
  default boolean tryPushWordFrame(long v, Info i) {
    if (!reserve(1, 1)) {
      return false;
    }
    pushWordFrame(v, i);
    return true;
  }

  /** Guarded bare continuation push: reserves (0, 1) first; see {@link #tryPushRefFrame}. */
  default boolean tryPushContinuation(Info i) {
    if (!reserve(0, 1)) {
      return false;
    }
    pushContinuation(i);
    return true;
  }

  /**
   * W279 fused frame pops: discard the {@link Info} on top, return the
   * argument slot below it, nulling both reference slots. Defaults compose
   * two {@link #popR} calls (one causal truncate each); {@code Fiber}
   * overrides with one truncate to the final depth (monotonic trim, same
   * end state). Word slots are never nulled: they pin no GC root.
   *
   * <p>W287 contract: the fused pushes refuse a special frame (checking
   * fibers) before either slot is written, and the fused pops truncate
   * causally exactly once on {@code Fiber}; paired-slot callers (Pap
   * oversaturation arms, the saturation drain) rely on both halves and
   * keep their single upfront {@link #reserve} as the sole overflow gate.
   * No safepoint sits inside any fused push/pop (INV-STACK-001..005).
   */
  default Object popRefFrame() {
    // W289: prove both slots exist before the first pop (one depth read
    // per lane; Fiber's override keeps its single-truncate fast lane).
    if (depthRefs() < 2) {
      throw fusedPopUnderflow();
    }
    popR();
    return popR();
  }

  /** Word-lane twin of {@link #popRefFrame}: pops the Info, returns the word. */
  default long popWordFrame() {
    if (depthRefs() < 1 || depthWords() < 1) {
      throw fusedPopUnderflow();
    }
    popR();
    return popW();
  }

  /**
   * W284 fused underflow pop: discard the underflow {@link Info} on top and
   * return the segment link below it, in one call. The default delegates to
   * {@link #popRefFrame} (one causal truncate, both slots nulled — the same
   * end state as the two {@code popR} calls it replaces, INV-STACK-002/003);
   * {@code Fiber} is final, so the JIT devirtualizes and inlines the pair.
   * Link validation stays with {@link UnderflowFrame} (fail-closed note).
   */
  default Object popUnderflowLink() {
    return popRefFrame();
  }

  long popW();

  Object popR();

  /** The return {@link Info} on top of the stack. */
  Info topInfo();

  /** Logical word-lane depth across segments. */
  int depthWords();

  /** Logical reference-lane depth across segments. */
  int depthRefs();

  /** Deterministic frame trace; top first. */
  String summary();
}
