// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

/**
 * A Haskell exception value (Goal 0007). Not a {@link Throwable}.
 *
 * <p>The payload is a closure reference. {@link #STACK_OVERFLOW} carries
 * {@link RtsExceptions#stackOverflow()}. {@link #USER} carries the thrown
 * Haskell value, including the RTS placeholders in {@link RtsExceptions}.
 *
 * <p>See Note [Raise-carrier reuse identity] for the wrapper-reuse contract
 * the {@code raise#} family relies on.
 *
 * <p>Note [Raise-carrier reuse identity]
 * ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
 * A carrier's identity is unobservable: handlers receive {@link #payload()},
 * never the wrapper, so the {@code raise#} family may reuse the fiber-private
 * cached {@code USER} wrapper when it already wraps the identical payload
 * object ({@code ==}), instead of allocating one carrier per raise. The
 * {@link RtsExceptions} arithmetic placeholders are singletons, so repeated
 * identical arithmetic raises hit the cell and allocate zero wrappers in the
 * steady state. A re-raise re-stamps the site (the latest site wins); the
 * shared {@link #STM_RETRY_SHARED} control carrier is never stamped, and
 * reuse never crosses fiber termination (the cell is scrubbed there), so no
 * dead payload is retained and no per-fiber site leaks across fibers
 * (INV-HEAP-002). The re-stamp overwrites the carrier's raise cells, never
 * Java locals or frames (INV-STACK-003).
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

  /**
   * @return the thrown Haskell value, or null for control carriers (the
   *     {@link #STM_RETRY} family and {@link #RESOURCE_CLOSED}) that match
   *     on the tag only. Consumers must tolerate null.
   */
  public Object payload() {
    return payload;
  }

  /**
   * Slice-4 raise-site attribution for {@code +RTS -xc}
   * (See Note [Cost-Centre Stacks and -xc Exception Traces] in
   * {@link CostCentreStack}).
   *
   * <p>Upstream GHC prints the CCS at raise time (before unwinding); the
   * Slice-1 carrier only knew the fiber's <em>current</em> CCS, which the
   * exceptional unwind restores frame by frame, so an uncaught exception
   * reported the enclosing (or empty) CCS instead of the raise site. The
   * single choke point ({@link CostCentreStack#stampRaiseSite}, called from
   * {@link Fiber#raise} and the async delivery sites) snapshots the raising
   * fiber's CCS plus the live Haskell frame names here, once per raise, so
   * {@code -xc} renders where the exception was raised even after a full
   * unwind. A re-raise stamps again (the latest site wins, matching the
   * raise-time print on every {@code raise#}); a caught-and-kept carrier
   * keeps the earlier snapshot until it is raised again.
   *
   * <p>Both cells are null until the first gated raise: unstamped carriers
   * (direct construction in tests, the shared {@link #STM_RETRY_SHARED}
   * control carrier, raises with profiling and {@code -xc} both OFF) behave
   * exactly as before. The cells are volatile so an async delivery stamped
   * on the target fiber is visible to whichever fiber later renders the
   * uncaught report; raises are cold, so the release costs nothing
   * measurable. Never a Java stack element (INV-STACK-003): the snapshot is
   * a value on the carrier, restored from it, never from Java locals.
   */
  private volatile CostCentreStack raiseCcs;

  /**
   * Live Haskell frame names ({@link ProfReportEmitter#liveFrameNames}
   * shape, innermost-first) captured alongside {@link #raiseCcs}. Null until
   * the first gated stamp; an immutable copy, never the fiber's live lane.
   */
  private volatile java.util.List<String> raiseFrames;

  /**
   * The CCS snapshot taken at raise time, or null when this carrier was
   * never stamped (see {@link #raiseCcs}). Renderers fall back to the
   * fiber's current CCS for unstamped carriers.
   */
  public CostCentreStack raiseCcs() {
    return raiseCcs;
  }

  /**
   * The frame-name snapshot taken at raise time, or null when this carrier
   * was never stamped. Renderers fall back to the fiber's live frames for
   * unstamped carriers.
   */
  public java.util.List<String> raiseFrames() {
    return raiseFrames;
  }

  /**
   * Record one raise site: the raising fiber's CCS plus its live frame
   * names. Package-private: only {@link CostCentreStack#stampRaiseSite}
   * calls this, once per raise, behind the profiling/{@code -xc} gate.
   * A null CCS stamps the empty stack; a null frame list stamps no frames.
   */
  void stampRaiseSite(CostCentreStack ccs, java.util.List<String> frames) {
    raiseCcs = ccs == null ? CostCentreStack.EMPTY : ccs;
    // W306: List.copyOf throws NullPointerException on a null element,
    // which would crash the raise path itself (bogus fault exit instead
    // of the exception's own uncaught exit). A frame list carrying a
    // null name stamps no frames (the renderer's live-frame fallback).
    boolean hasNullFrame = false;
    if (frames != null) {
      for (String frame : frames) {
        if (frame == null) {
          hasNullFrame = true;
          break;
        }
      }
    }
    raiseFrames = frames == null || hasNullFrame ? null : java.util.List.copyOf(frames);
  }
}
