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
  /**
   * Deterministic space-leak abort (Slice 3 causal laziness oracle): raised
   * by {@link CausalJfrTelemetry} when a fiber's live {@code ThunkUpdate}
   * nesting exceeds the configured {@code maxAllowedThunkDepth}. The
   * payload is the offending producer's resolved symbol string. Catchable
   * by {@code catch#} like any synchronous exception; the over-limit claim
   * is reverted before the raise, so no wedged blackhole remains.
   */
  public static final String SPACE_LEAK = "spaceLeak";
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

  /**
   * Wave 29AF shared STM-retry control carrier: every {@code retry#} raises
   * this instance instead of allocating a fresh wrapper per retry (the
   * contended-bank worker retries under contention on every transfer).
   * Safe to share: the carrier is immutable (final tag, null payload),
   * handlers never observe it (it propagates past {@code catch#}), every
   * consumer matches on the tag only, and no {@code AsyncReq} ever carries
   * it (all async requests carry {@code USER} payloads), so the
   * {@code raised != req.exception} identity checks keep their verdicts.
   */
  public static final HsException STM_RETRY_SHARED = new HsException(STM_RETRY, null);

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

  /**
   * Deterministic space-leak abort (Slice 3 causal laziness oracle): raised
   * when a fiber's live {@code ThunkUpdate} nesting exceeds the configured
   * {@code maxAllowedThunkDepth}. The payload is the offending producer's
   * resolved symbol string. Catchable by {@code catch#} like any synchronous
   * exception; the over-limit claim never publishes a blackhole, and the
   * unwind reverts every enclosing update frame, so no wedged blackhole
   * remains and every thunk stays cleanly re-forceable.
   */
  public static HsException spaceLeak(Object producerSymbol) {
    return new HsException(SPACE_LEAK, producerSymbol);
  }

  public Object payload() {
    return payload;
  }
}
