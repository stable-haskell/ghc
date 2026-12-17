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

  /**
   * Structured failure converted from an {@link HsException}. Fail-closed
   * like the {@link HsException} tag contract: a null or empty tag throws
   * instead of publishing a tagless failure (INV-RTS-002 null-safety).
   */
  public HaskellRuntimeException(String hsTag, Object hsPayload) {
    super(messageForTagCold(hsTag));
    this.hsTag = hsTag;
    this.hsPayload = hsPayload;
  }

  /*
   * Note [B3 Exception Async Inline Budget]
   * ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
   * The uncaught-path message concat rides outlined here so both
   * constructors carry zero `invokedynamic` builders (See Note
   * [B3 Exception Async Inline Budget] in `CatchFrame`). The rendered
   * text and the fail-closed tag validation are byte-identical.
   */

  /** B3 cold message builder for {@link #HaskellRuntimeException(String, Object)}. */
  private static String messageForTagCold(String hsTag) {
    return "uncaught Haskell exception tag=" + requireTag(hsTag);
  }

  /**
   * Unstructured trampoline failure (fault string, blocked fiber). A null
   * fault string is a caller bug and throws instead of publishing a
   * messageless failure.
   */
  public HaskellRuntimeException(String message) {
    super(requireMessage(message));
    this.hsTag = "HaskellRuntimeException";
    this.hsPayload = message;
  }

  private static String requireTag(String hsTag) {
    if (hsTag == null) {
      throw new NullPointerException("hsTag");
    }
    if (hsTag.isEmpty()) {
      throw new IllegalArgumentException("hsTag");
    }
    return hsTag;
  }

  private static String requireMessage(String message) {
    if (message == null) {
      throw new NullPointerException("message");
    }
    // W304: mirror requireTag/HsException fail-closed contract — an empty
    // fault string is a caller bug, not a publishable tagless failure.
    if (message.isEmpty()) {
      throw new IllegalArgumentException("message");
    }
    return message;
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
