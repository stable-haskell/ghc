// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

/**
 * Opaque managed host reference (ADR 0032 §2 / INV-HEAP-002).
 *
 * <p>A {@code HostRef} wraps one host object ({@link #target}) as an
 * opaque handle for Haskell closures. It is deliberately <em>not</em>
 * a {@link Closure}: Haskell-semantic reachability (the
 * {@code Weak#} graph walked by {@link WeakTrace}) must never traverse
 * arbitrary host object graphs, so {@link WeakTrace} treats every
 * {@code HostRef} as a leaf with zero Haskell-semantic outgoing
 * edges. The physical reference keeps the target alive exactly as
 * long as the handle is alive; the semantic trace simply does not
 * look through it.
 *
 * <p>Raw Haskell closure references can never cross into untyped host
 * code (INV-HEAP-005): hosts receive {@code HostRef} handles and
 * {@code HsHandle} roots only.
 */
public final class HostRef {
  /** The wrapped host object. Never a {@link Closure}. */
  public final Object target;

  /** Wrap one host object. Null targets are rejected. */
  public HostRef(Object target) {
    if (target == null) {
      throw new NullPointerException("HostRef target");
    }
    this.target = target;
  }

  /**
   * Haskell-semantic root marker for the reachability trace: always
   * {@code false}. A {@code HostRef} is a foreign payload, never a
   * Haskell-semantic root (INV-HEAP-002).
   */
  public static boolean isSemanticHaskellRoot() {
    return false;
  }
}
