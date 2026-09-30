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
 * {@code tagToEnumOutOfRange} is raised by {@code tagToEnum#} lowering for a
 * tag outside its type constructor (ADR 0017 D6). Scope is the root file +
 * roots gate over the disclosed placeholder; CP-2 retirement is pending
 * X-statics / X-cycle and linked ghc-internal. TC-R2 and Goal 0026 AC4
 * stay open; all five stand-ins keep their disclosed interim status.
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

  private static final Info TAG_TO_ENUM_OUT_OF_RANGE_INFO =
      Info.constructor(
          "rts-placeholder:tagToEnumOutOfRange", 1, new byte[0]);

  private static final Con TAG_TO_ENUM_OUT_OF_RANGE = new Con.C0(TAG_TO_ENUM_OUT_OF_RANGE_INFO);

  /**
   * Placeholder at WHNF for a {@code tagToEnum#} tag outside 0 &le; t &lt; n
   * (ADR 0017 D6). {@code seq} observes it. An {@code ErrorCall} pattern match
   * faults: the profile's {@code target_defined.tagtoenum_out_of_range} entry
   * records the class and message the top handler renders instead. Caught by
   * {@code catch#}; a handler that ignores its argument observes "caught".
   *
   * <p>Interim (EF-1 revert to the disclosed CP-2 placeholder): until the
   * exception-roots slice retires the CP-2 placeholders (XU-D5), this stays
   * a placeholder {@code Con}, not a real {@code ErrorCall}; only the
   * top-handler rendering carries the exact native text. The
   * exception-roots slice owns the switch to a real {@code
   * SomeException}-wrapped {@code ErrorCall} catchable by a typed handler.
   * No typed catchability is claimed until then.
   */
  public static Con tagToEnumOutOfRange() {
    return TAG_TO_ENUM_OUT_OF_RANGE;
  }
}
