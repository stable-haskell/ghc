// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

/**
 * RTS-owned Haskell exception closures, the JVM stand-in for GHC's
 * {@code ghc_hs_iface} CAFs.
 *
 * <p>{@link #stackOverflow()} is {@code stackOverflow = toException StackOverflow}
 * ({@code GHC/Internal/IO/Exception.hs}), the closure {@code throwToSelf} raises
 * from {@code rts/Threads.c}. {@link #blockedIndefinitelyOnSTM()} is
 * {@code blockedIndefinitelyOnSTM = toException BlockedIndefinitelyOnSTM}.
 * {@link #blockedIndefinitelyOnMVar()} and {@link #nonTermination()} are the
 * closures {@code resurrectThreads} passes to {@code throwToSingleThreaded}
 * ({@code rts/Schedule.c}).
 *
 * <p>Each value is an evaluated constructor, so {@code seq} reaches WHNF.
 * Compiled {@code base} dictionaries are not linked here; a handler that only
 * forces the value observes these closures.
 *
 * <p>Target-defined timing: GHC raises the MVar and {@code <<loop>>} closures
 * when GC finds a thread blocked on an unreachable MVar or black hole. This
 * runtime does not scan those threads, and {@code Thunk} black-hole detection
 * stays with W1.7. The closures are the values that delivery uses.
 */
public final class RtsExceptions {
  private RtsExceptions() {}

  private static final Info STACK_OVERFLOW_INFO =
      Info.constructor("ghc-internal:GHC.Internal.IO.Exception.stackOverflow", 1, new byte[0]);

  private static final Con STACK_OVERFLOW = new Con.C0(STACK_OVERFLOW_INFO);

  private static final Info BLOCKED_STM_INFO =
      Info.constructor(
          "ghc-internal:GHC.Internal.IO.Exception.blockedIndefinitelyOnSTM", 1, new byte[0]);

  private static final Con BLOCKED_STM = new Con.C0(BLOCKED_STM_INFO);

  /** {@code stackOverflow :: SomeException}. */
  public static Con stackOverflow() {
    return STACK_OVERFLOW;
  }

  /** {@code blockedIndefinitelyOnSTM :: SomeException}. */
  public static Con blockedIndefinitelyOnSTM() {
    return BLOCKED_STM;
  }

  private static final Info BLOCKED_MVAR_INFO =
      Info.constructor(
          "ghc-internal:GHC.Internal.IO.Exception.blockedIndefinitelyOnMVar", 1, new byte[0]);

  private static final Con BLOCKED_MVAR = new Con.C0(BLOCKED_MVAR_INFO);

  private static final Info NON_TERMINATION_INFO =
      Info.constructor(
          "ghc-internal:GHC.Internal.Control.Exception.Base.nonTermination", 1, new byte[0]);

  private static final Con NON_TERMINATION = new Con.C0(NON_TERMINATION_INFO);

  /** {@code blockedIndefinitelyOnMVar :: SomeException}. */
  public static Con blockedIndefinitelyOnMVar() {
    return BLOCKED_MVAR;
  }

  /** {@code nonTermination :: SomeException} ({@code <<loop>>}). */
  public static Con nonTermination() {
    return NON_TERMINATION;
  }
}
