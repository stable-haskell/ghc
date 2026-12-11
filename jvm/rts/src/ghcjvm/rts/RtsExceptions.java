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
 * tag outside its type constructor (ADR 0017 D6). The raise-trio stand-ins
 * ({@code underflow}, {@code overflow}, {@code divZero}) are raised by
 * {@code raiseUnderflow#}/{@code raiseOverflow#}/{@code raiseDivZero#}
 * lowering (Goal 0024 P4, C4) via the {@code raise#} protocol. Scope is the
 * root file + roots gate over the disclosed placeholder; CP-2 retirement is
 * pending X-statics / X-cycle and linked ghc-internal. TC-R2 and Goal 0026
 * AC4 stay open; typed {@code ArithException} matching is HELD for XU-D5;
 * all eight stand-ins keep their disclosed interim status.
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

  private static final Info UNDERFLOW_INFO =
      Info.constructor(
          "rts-placeholder:underflow", 1, new byte[0]);

  private static final Con UNDERFLOW = new Con.C0(UNDERFLOW_INFO);

  /**
   * Placeholder at WHNF for a {@code raiseUnderflow#} site (Goal 0024 P4,
   * C4). {@code seq} observes it. Typed elimination of the payload
   * (constructor matching, {@code fromException}) is HELD (XU-D5): this
   * tag-1 placeholder is not a real {@code ArithException}, and no
   * unconditional fault is asserted (a nullary tag-1 alternative may
   * select; a raw ascription misinterprets the carrier on both paths).
   * The top handler renders the PINNED Show text "arithmetic
   * underflow" instead. Caught by {@code catch#}; a handler that ignores
   * its argument observes "caught".
   *
   * <p>Interim (CP-2 placeholder): until the exception-roots slice retires
   * the CP-2 placeholders (XU-D5), this stays a placeholder {@code Con},
   * not a real {@code SomeException}-wrapped {@code ArithException}; only
   * the top-handler rendering carries the exact native text. The
   * exception-roots slice owns the switch to a real {@code SomeException}-
   * wrapped {@code ArithException} catchable by a typed handler. No typed
   * catchability is claimed until then.
   */
  public static Con underflow() {
    return UNDERFLOW;
  }

  private static final Info OVERFLOW_INFO =
      Info.constructor(
          "rts-placeholder:overflow", 1, new byte[0]);

  private static final Con OVERFLOW = new Con.C0(OVERFLOW_INFO);

  /**
   * Placeholder at WHNF for a {@code raiseOverflow#} site (Goal 0024 P4,
   * C4). {@code seq} observes it. Typed elimination of the payload
   * (constructor matching, {@code fromException}) is HELD (XU-D5): this
   * tag-1 placeholder is not a real {@code ArithException}, and no
   * unconditional fault is asserted (a nullary tag-1 alternative may
   * select; a raw ascription misinterprets the carrier on both paths).
   * The top handler renders the PINNED Show text "arithmetic
   * overflow" instead. Caught by {@code catch#}; a handler that ignores
   * its argument observes "caught".
   *
   * <p>Interim (CP-2 placeholder): until the exception-roots slice retires
   * the CP-2 placeholders (XU-D5), this stays a placeholder {@code Con},
   * not a real {@code SomeException}-wrapped {@code ArithException}; only
   * the top-handler rendering carries the exact native text. The
   * exception-roots slice owns the switch to a real {@code SomeException}-
   * wrapped {@code ArithException} catchable by a typed handler. No typed
   * catchability is claimed until then.
   */
  public static Con overflow() {
    return OVERFLOW;
  }

  private static final Info DIV_ZERO_INFO =
      Info.constructor(
          "rts-placeholder:divZero", 1, new byte[0]);

  private static final Con DIV_ZERO = new Con.C0(DIV_ZERO_INFO);

  /**
   * Placeholder at WHNF for a {@code raiseDivZero#} site (Goal 0024 P4,
   * C4). {@code seq} observes it. Typed elimination of the payload
   * (constructor matching, {@code fromException}) is HELD (XU-D5): this
   * tag-1 placeholder is not a real {@code ArithException}, and no
   * unconditional fault is asserted (a nullary tag-1 alternative may
   * select; a raw ascription misinterprets the carrier on both paths).
   * The top handler renders the PINNED Show text "divide by zero"
   * instead. Caught by {@code catch#}; a handler that ignores its argument
   * observes "caught".
   *
   * <p>Interim (CP-2 placeholder): until the exception-roots slice retires
   * the CP-2 placeholders (XU-D5), this stays a placeholder {@code Con},
   * not a real {@code SomeException}-wrapped {@code ArithException}; only
   * the top-handler rendering carries the exact native text. The
   * exception-roots slice owns the switch to a real {@code SomeException}-
   * wrapped {@code ArithException} catchable by a typed handler. No typed
   * catchability is claimed until then.
   */
  public static Con divZero() {
    return DIV_ZERO;
  }

  private static final Info AWAIT_EVENT_BAD_FD_INFO =
      Info.constructor("rts-placeholder:awaitEventBadFd", 1, new byte[0]);

  private static final Con AWAIT_EVENT_BAD_FD = new Con.C0(AWAIT_EVENT_BAD_FD_INFO);

  /**
   * Placeholder at WHNF for a {@code waitRead#}/{@code waitWrite#} on an
   * invalid fd (Goal 0024 fd-wait row; pinned native text {@code
   * awaitEvent: invalid argument (Bad file descriptor)}). Interim CP-2
   * placeholder like its siblings: only the top-handler rendering
   * carries the exact native text; a typed {@code SomeException}/
   * {@code IOError} match faults until the exception-roots slice
   * retires the placeholders (XU-D5). No typed catchability claimed.
   */
  public static Con awaitEventBadFd() {
    return AWAIT_EVENT_BAD_FD;
  }

  private static final Info ALLOCATION_LIMIT_EXCEEDED_INFO =
      Info.constructor("rts-placeholder:allocationLimitExceeded", 1, new byte[0]);

  private static final Con ALLOCATION_LIMIT_EXCEEDED =
      new Con.C0(ALLOCATION_LIMIT_EXCEEDED_INFO);

  public static Con allocationLimitExceeded() {
    return ALLOCATION_LIMIT_EXCEEDED;
  }

  private static final Info NESTED_ATOMICALLY_INFO =
      Info.constructor("rts-placeholder:nestedAtomically", 1, new byte[0]);

  private static final Con NESTED_ATOMICALLY = new Con.C0(NESTED_ATOMICALLY_INFO);

  /**
   * Placeholder at WHNF for a nested {@code atomically#} (pinned
   * {@code rts/PrimOps.cmm} {@code stg_atomicallyzh} raises
   * {@code HsIface_nestedAtomically} when a transaction is already live).
   * Interim CP-2 placeholder like its siblings: only the top-handler
   * rendering carries the exact native text
   * ({@code Control.Concurrent.STM.atomically was nested}); a typed
   * {@code NestedAtomically} match faults until the exception-roots slice
   * retires the placeholders (XU-D5). No typed catchability claimed.
   */
  public static Con nestedAtomically() {
    return NESTED_ATOMICALLY;
  }

  private static final Info CANNOT_COMPACT_FUNCTION_INFO =
      Info.constructor("rts-placeholder:cannotCompactFunction", 1, new byte[0]);

  private static final Con CANNOT_COMPACT_FUNCTION =
      new Con.C0(CANNOT_COMPACT_FUNCTION_INFO);

  /**
   * Placeholder at WHNF for a function closure met by the compact copy
   * (pinned {@code rts/Compact.cmm} raises {@code HsIface_cannotCompactFunction}
   * for FUN/PAP/BCO shapes). Interim CP-2 placeholder like its siblings:
   * only the top-handler rendering carries the exact native text
   * ({@code compaction failed: cannot compact functions}); a typed
   * {@code CompactionFailed} match faults until the exception-roots slice
   * retires the placeholders (XU-D5). No typed catchability claimed.
   */
  public static Con cannotCompactFunction() {
    return CANNOT_COMPACT_FUNCTION;
  }

  /**
   * Bounds-failure carrier for the text C-helper lowerings (W279):
   * emitted module code names only this allowlisted factory
   * ({@code RtsExceptions} is on {@link Loader}'s runtime allowlist),
   * never {@code java/lang/IndexOutOfBoundsException} directly.
   * The return type is the allowlisted {@link ArithmeticException}
   * JVM fault carrier (same carrier as divide-by-zero; see the
   * {@code Loader} java.lang allowlist note): an IOOB- or
   * RuntimeException-typed descriptor return is itself refused by
   * Loader's descriptor scan, and an Object return fails
   * verification at {@code athrow} (both verified empirically
   * against {@code Loader.check}, w279). Callers keep the exact
   * message text and the {@code athrow} termination; only the
   * carrier type differs from the pre-fix direct construction,
   * which no generated class could ever load.
   */
  public static ArithmeticException indexOutOfBounds(String message) {
    return new ArithmeticException(message);
  }
}
