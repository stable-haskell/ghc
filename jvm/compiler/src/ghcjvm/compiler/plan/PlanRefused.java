// SPDX-License-Identifier: Apache-2.0
package ghcjvm.compiler.plan;

/**
 * Fail-closed refusal for whole-method plan v1 (ADR 0026).
 *
 * <p>Every malformed shape, binding mismatch, verification failure, and
 * replay misuse surfaces as this exception. Mirrors the refusal style of
 * {@code ghcjvm.compiler.ir.IrV0.Refused}: callers catch one type.
 */
public final class PlanRefused extends IllegalArgumentException {
  private static final long serialVersionUID = 1L;

  /** Refuses with a reason; never a null, raw-format, or index exception. */
  public PlanRefused(String reason) {
    super("plan-v1 refused: " + reason);
  }
}
