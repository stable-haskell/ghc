// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

/**
 * RTS-owned placeholder closures, delivered until cross-unit linking can
 * name base's real CAFs.
 *
 * <p>Each value is a nullary constructor at WHNF. {@code seq} observes it.
 * A {@code SomeException} pattern match faults ({@code Con.C0} is not base's
 * constructor). CP-2 is not met. The info names are
 * {@code rts-placeholder:stackOverflow},
 * {@code rts-placeholder:blockedIndefinitelyOnSTM},
 * {@code rts-placeholder:blockedIndefinitelyOnMVar}, and
 * {@code rts-placeholder:nonTermination}.
 *
 * <p>Caught stack overflow and empty-read-set {@code retry#} deliver the first
 * two. The MVar and {@code nonTermination} stand-ins have no raise site here.
 *
 * <p>Target-defined timing: GHC raises the MVar and {@code <<loop>>} closures
 * when GC finds a thread blocked on an unreachable MVar or black hole. This
 * runtime does not scan those threads, and {@code Thunk} black-hole detection
 * stays with W1.7.
 */
public final class RtsExceptions {
  private RtsExceptions() {}

  private static final Info STACK_OVERFLOW_INFO =
      Info.constructor("rts-placeholder:stackOverflow", 1, new byte[0]);

  private static final Con STACK_OVERFLOW = new Con.C0(STACK_OVERFLOW_INFO);

  private static final Info BLOCKED_STM_INFO =
      Info.constructor(
          "rts-placeholder:blockedIndefinitelyOnSTM", 1, new byte[0]);

  private static final Con BLOCKED_STM = new Con.C0(BLOCKED_STM_INFO);

  /** Placeholder at WHNF. {@code seq} observes it. A SomeException pattern match faults. */
  public static Con stackOverflow() {
    return STACK_OVERFLOW;
  }

  /** Placeholder at WHNF. {@code seq} observes it. A SomeException pattern match faults. */
  public static Con blockedIndefinitelyOnSTM() {
    return BLOCKED_STM;
  }

  private static final Info BLOCKED_MVAR_INFO =
      Info.constructor(
          "rts-placeholder:blockedIndefinitelyOnMVar", 1, new byte[0]);

  private static final Con BLOCKED_MVAR = new Con.C0(BLOCKED_MVAR_INFO);

  private static final Info NON_TERMINATION_INFO =
      Info.constructor(
          "rts-placeholder:nonTermination", 1, new byte[0]);

  private static final Con NON_TERMINATION = new Con.C0(NON_TERMINATION_INFO);

  /** Placeholder at WHNF. {@code seq} observes it. A SomeException pattern match faults. */
  public static Con blockedIndefinitelyOnMVar() {
    return BLOCKED_MVAR;
  }

  /** Placeholder at WHNF ({@code <<loop>>}). {@code seq} observes it. A SomeException pattern match faults. */
  public static Con nonTermination() {
    return NON_TERMINATION;
  }
}
