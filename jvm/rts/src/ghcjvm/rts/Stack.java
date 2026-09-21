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
