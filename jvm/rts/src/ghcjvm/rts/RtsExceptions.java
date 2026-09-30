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
 * roots gate (a TC-R2 shape step); CP-2 retirement is pending X-statics /
 * X-cycle and linked ghc-internal. TC-R2 and Goal 0026 AC4 stay open; the
 * four stand-ins above keep their disclosed interim status.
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

  /**
   * ADR 0017 D6 message, byte-equal to the profile's
   * {@code target_defined.tagtoenum_out_of_range.message}.
   */
  private static final String TAG_TO_ENUM_MESSAGE = "tagToEnum: Argument out of range";

  private static final Info ERROR_CALL_INFO =
      Info.constructor("GHC.Internal.Exception.ErrorCall", 1, new byte[] {Abi.REP_REF});

  private static final Info CONS_INFO =
      Info.constructor("GHC.Internal.Types.:", 2, new byte[] {Abi.REP_REF, Abi.REP_REF});

  private static final Info NIL_INFO =
      Info.constructor("GHC.Internal.Types.[]", 1, new byte[0]);

  private static final Info CHAR_INFO =
      Info.constructor("GHC.Internal.Types.C#", 1, new byte[] {Abi.REP_WORD});

  private static final Con TAG_TO_ENUM_OUT_OF_RANGE =
      new Con.R1(ERROR_CALL_INFO, string(TAG_TO_ENUM_MESSAGE));

  /**
   * The message as a Haskell {@code String}: {@code (:)} cells holding
   * {@code C#} codepoints, terminated by {@code []}. Every cell is a WHNF
   * {@code Con}, so the graph is observable exactly as a compiler-built
   * string literal.
   */
  private static Con string(String message) {
    Con tail = new Con.C0(NIL_INFO);
    for (int i = message.length() - 1; i >= 0; i--) {
      tail = new Con.R2(CONS_INFO, new Con.W1(CHAR_INFO, message.charAt(i)), tail);
    }
    return tail;
  }

  /**
   * Interim {@code ErrorCall} graph for a {@code tagToEnum#} tag outside
   * 0 &le; t &lt; n (ADR 0017 D6), rooted in {@code rts-roots.json} under
   * {@code tagtoenum-errorcall}. Scope is the root file + roots gate (a
   * TC-R2 shape step); CP-2 retirement is pending X-statics/X-cycle and
   * linked ghc-internal. TC-R2 and Goal 0026 AC4 stay open.
   *
   * <p>LOUD DISCLOSURE (ER-1): native GHC raises {@code errorCallException
   * = toException (ErrorCall msg)}, a {@code SomeException} wrapping {@code
   * ErrorCall}: a {@code SomeException} handler works natively (prints 7)
   * but faults on the JVM today. The real {@code SomeException} closure is
   * not linkable yet, so NO {@code SomeException}-shaped payload is
   * fabricated here; only the direct bare-{@code ErrorCall} field read
   * observes this graph. Raised through the {@code raise#} protocol (a
   * {@code "user"} {@link HsException} via {@code Fiber.raise}), so {@code
   * catch#} observes it; a handler that ignores its argument still observes
   * "caught", and the top handler renders the profile's {@code
   * target_defined.tagtoenum_out_of_range} class and message byte-equal to
   * the native literal path. The singleton identity is preserved.
   *
   * <p>The graph itself is {@code ErrorCall "tagToEnum: Argument out of
   * range"}: tag 1 with one lifted field holding the message {@code String}
   * built from the rooted {@code :} / {@code []} / {@code C#} rows.
   */
  public static Con tagToEnumOutOfRange() {
    return TAG_TO_ENUM_OUT_OF_RANGE;
  }
}
