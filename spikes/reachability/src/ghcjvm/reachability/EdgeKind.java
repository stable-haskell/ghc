// SPDX-License-Identifier: Apache-2.0
package ghcjvm.reachability;

/**
 * Closed classification of a heap-object reference field.
 * UNCLASSIFIED is fatal (HRP-010). Not {@link java.lang.ref.Reference}.
 */
public enum EdgeKind {
  /** Ordinary strong closure edge; followed by traceStrong. */
  STRONG,
  /** Physical Java field that must not justify semantic liveness. */
  ADMIN_ONLY,
  /** Missing classification; SemanticPass must fail closed. */
  UNCLASSIFIED
}
