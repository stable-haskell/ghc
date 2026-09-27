// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

/**
 * A Haskell exception value (Goal 0007). Not a {@link Throwable}.
 *
 * <p>The payload is a closure reference. {@link #STACK_OVERFLOW} carries
 * {@link RtsExceptions#stackOverflow()}. {@link #USER} carries the thrown
 * Haskell value, including the RTS placeholders in {@link RtsExceptions}.
 */
public final class HsException {
  public static final String STACK_OVERFLOW = "stackOverflow";
  public static final String USER = "user";
  /**
   * Close/shutdown outcome for a fiber parked on TimerService or NioWait when
   * the resource is torn down (W1.2 Decision 2). Delivered via
   * {@link MessageBlockedIndefinitely}; GHC analogue is a closed-handle /
   * blocked-indefinitely class exception.
   */
  public static final String RESOURCE_CLOSED = "resourceClosed";
  /**
   * STM {@code retry#} control transfer (W1.4). Not a Haskell user exception:
   * {@link CatchFrame} propagates it; {@link AtomicallyFrame} /
   * {@link CatchRetryFrame} handle it.
   */
  public static final String STM_RETRY = "stmRetry";

  private final String tag;
  private final Object payload;

  public HsException(String tag, Object payload) {
    if (tag == null || tag.isEmpty()) {
      throw new IllegalArgumentException("exception tag");
    }
    this.tag = tag;
    this.payload = payload;
  }

  public String tag() {
    return tag;
  }

  public Object payload() {
    return payload;
  }
}
