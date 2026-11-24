// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

/**
 * Uncaught Haskell exception surfaced through an outward host call
 * (ADR 0032 §2.2): the Haskell side raises structured
 * {@link HsException} values, which are not {@link Throwable}s, so
 * the outward trampoline ({@link HsHandle}) converts them here.
 * Carries the Haskell exception tag and payload for host-side
 * diagnosis; never a raw {@link Closure}.
 */
public final class HaskellRuntimeException extends RuntimeException {
  private static final long serialVersionUID = 1L;
  private final String hsTag;
  private final transient Object hsPayload;

  /** Structured failure converted from an {@link HsException}. */
  public HaskellRuntimeException(String hsTag, Object hsPayload) {
    super("uncaught Haskell exception tag=" + hsTag);
    this.hsTag = hsTag;
    this.hsPayload = hsPayload;
  }

  /** Unstructured trampoline failure (fault string, blocked fiber). */
  public HaskellRuntimeException(String message) {
    super(message);
    this.hsTag = "HaskellRuntimeException";
    this.hsPayload = message;
  }

  /** The Haskell exception tag. */
  public String hsTag() {
    return hsTag;
  }

  /** The Haskell exception payload (never a raw closure). */
  public Object hsPayload() {
    return hsPayload;
  }
}
