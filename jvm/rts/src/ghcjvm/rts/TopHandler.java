// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

/**
 * The launcher's stand-in for {@code GHC.Internal.TopHandler.real_handler}.
 *
 * <p>An uncaught {@link HsException#USER} value is a Haskell exception: stderr
 * gets {@code errorBelch}'s {@code prog: Uncaught exception ...} line and the
 * process exits 1. A genuine RTS fault stays {@link Abi#EXIT_FAULT}.
 *
 * <p>Known RTS closures use {@code displayExceptionWithInfo}'s type line and
 * {@code Show} text. Target-defined: there is no {@code HasCallStack}. GHC
 * adds that backtrace only when Haskell {@code throwIO} builds the context;
 * these closures are the RTS values themselves. A payload that is not one of
 * those closures is still reported on this path (a bare {@code raiseIO#} is
 * not a {@code SomeException}, so native GHC does not produce a message).
 *
 * <p>Uncaught {@link HsException#STACK_OVERFLOW} stays the stack-limit fault.
 * GHC's handler would exit 2 after {@code reportStackOverflow}; this launcher
 * already uses exit 2 for usage errors.
 */
public final class TopHandler {
  private TopHandler() {}

  /** {@code real_handler}'s {@code exit 1} after {@code reportError}. */
  public static final int EXIT_UNCAUGHT = Abi.EXIT_UNCAUGHT;

  /** True when the fiber died with a Haskell {@link HsException#USER} value. */
  public static boolean isUncaughtHaskell(Fiber f) {
    return f != null && f.raised != null && HsException.USER.equals(f.raised.tag());
  }

  /**
   * The process exit code when {@code payload} is an uncaught
   * {@code ExitSuccess} / {@code ExitFailure n} (native
   * {@code real_handler} exits silently with {@code n}), else null.
   * Settles thunks/indirections and looks through {@code SomeException}
   * layers on {@code sched} (null settles indirections only), exactly
   * as the C-callback exit path in {@code MallocOps} already did; the
   * main path previously missed this and reported exit 1 instead.
   */
  public static Integer exitCode(Object payload, Scheduler sched) {
    Object cur = payload;
    for (int round = 0; round < 3; round++) {
      Object next = MallocOps.unwrapSomeException(MallocOps.settleExitPayload(cur, sched));
      if (next == cur) {
        break;
      }
      cur = next;
    }
    if (!(cur instanceof Con con) || con.info == null || con.info.name == null) {
      return null;
    }
    String name = con.info.name;
    if ("GHC.Internal.IO.Exception.ExitSuccess".equals(name)
        || name.endsWith(":GHC.Internal.IO.Exception.ExitSuccess")) {
      return 0;
    }
    if ("GHC.Internal.IO.Exception.ExitFailure".equals(name)
        || name.endsWith(":GHC.Internal.IO.Exception.ExitFailure")) {
      return MallocOps.exitFailureCode(con);
    }
    return null;
  }

  /** {@link #exitCode(Object, Scheduler)} without a scheduler to settle thunks on. */
  public static Integer exitCode(Object payload) {
    return exitCode(payload, null);
  }

  /**
   * One stderr record, including the trailing newline {@code errorBelch} adds.
   */
  public static String report(String prog, Object payload) {
    String name = prog == null || prog.isEmpty() ? "ghc-jvm" : prog;
    // B3: the single rendering concat lives in a cold builder so the hot
    // entry carries zero invokedynamic string concats.
    return uncaughtLine(name, display(payload));
  }

  /** Cold rendering of the {@code prog: Uncaught exception ...} record. */
  private static String uncaughtLine(String name, String display) {
    return name + ": Uncaught exception " + display + "\n";
  }

  static String display(Object payload) {
    if (payload == RtsExceptions.blockedIndefinitelyOnSTM()) {
      return "ghc-internal:GHC.Internal.IO.Exception.BlockedIndefinitelyOnSTM:\n\n"
          + "thread blocked indefinitely in an STM transaction";
    }
    if (payload == RtsExceptions.blockedIndefinitelyOnMVar()) {
      return "ghc-internal:GHC.Internal.IO.Exception.BlockedIndefinitelyOnMVar:\n\n"
          + "thread blocked indefinitely in an MVar operation";
    }
    if (payload == RtsExceptions.nonTermination()) {
      return "ghc-internal:GHC.Internal.Control.Exception.Base.NonTermination:\n\n<<loop>>";
    }
    if (payload == RtsExceptions.stackOverflow()) {
      return "ghc-internal:GHC.Internal.IO.Exception.SomeAsyncException:\n\nstack overflow";
    }
    if (payload == RtsExceptions.tagToEnumOutOfRange()) {
      // ADR 0017 D6/OD-1: byte-equal to the native literal path at -O0 and
      // -O1 (ghc-internal:GHC.Internal.Exception.ErrorCall, no HasCallStack;
      // measured on the pinned 9.14 oracle), whose class and message the
      // profile's target_defined.tagtoenum_out_of_range entry records.
      // Re-scoped (EF-1): the payload is the disclosed CP-2 placeholder;
      // CP-2 retirement pending X-statics/X-cycle and linked ghc-internal.
      // TC-R2 and Goal 0026 AC4 stay open. The rendering stays byte-equal
      // to the native literal path.
      return "ghc-internal:GHC.Internal.Exception.ErrorCall:\n\n"
          + "tagToEnum: Argument out of range";
    }
    if (payload == RtsExceptions.underflow()) {
      // Goal 0024 P4 (C4 §7f): PINNED Show text "arithmetic underflow"
      // (pinned GHC Exception/Type.hs:323). Type line is the defining-module
      // TypeRep (ghc-internal:GHC.Internal.Exception.Type.ArithException);
      // coordinator verifies byte-equality differentially vs pinned oracle.
      // Interim CP-2 placeholder; typed ArithException matching HELD for
      // XU-D5 (same interim as tagToEnum TC-R2). No typed catchability.
      return "ghc-internal:GHC.Internal.Exception.Type.ArithException:\n\n"
          + "arithmetic underflow";
    }
    if (payload == RtsExceptions.overflow()) {
      // Goal 0024 P4 (C4 §7f): PINNED Show text "arithmetic overflow"
      // (pinned GHC Exception/Type.hs:322). Type line as above; coordinator
      // verifies differentially. Interim CP-2 placeholder; typed matching
      // HELD for XU-D5. No typed catchability claimed.
      return "ghc-internal:GHC.Internal.Exception.Type.ArithException:\n\n"
          + "arithmetic overflow";
    }
    if (payload == RtsExceptions.divZero()) {
      // Goal 0024 P4 (C4 §7f): PINNED Show text "divide by zero" (pinned
      // GHC Exception/Type.hs:325). Type line as above; coordinator verifies
      // differentially. Interim CP-2 placeholder; typed matching HELD for
      // XU-D5. No typed catchability claimed.
      return "ghc-internal:GHC.Internal.Exception.Type.ArithException:\n\n"
          + "divide by zero";
    }
    if (payload == RtsExceptions.awaitEventBadFd()) {
      // Goal 0024 fd-wait row: PINNED Show text "awaitEvent: invalid
      // argument (Bad file descriptor)" (pinned GHC 9.14 non-threaded
      // oracle probe, /tmp/badfd-probe). Type line is the defining
      // IOError module; coordinator verifies the full uncaught top
      // rendering differentially. Interim CP-2 placeholder; typed
      // IOError matching HELD for XU-D5. No typed catchability.
      return "ghc-internal:GHC.Internal.IO.Exception.IOError:\n\n"
          + "awaitEvent: invalid argument (Bad file descriptor)";
    }
    if (payload == RtsExceptions.allocationLimitExceeded()) {
      return "ghc-internal:GHC.Internal.IO.Exception.SomeAsyncException:\n\n"
          + "allocation limit exceeded";
    }
    if (payload == RtsExceptions.nestedAtomically()) {
      // Pinned stg_atomicallyzh nested-transaction raise (rts/PrimOps.cmm:
      // HsIface_nestedAtomically); Show text verbatim from
      // GHC.Internal.Control.Exception.Base.NestedAtomically. Interim CP-2
      // placeholder; typed matching HELD for XU-D5.
      return "ghc-internal:GHC.Internal.Control.Exception.Base.NestedAtomically:\n\n"
          + "Control.Concurrent.STM.atomically was nested";
    }
    if (payload == RtsExceptions.cannotCompactFunction()) {
      // Pinned compact-copy function raise (rts/Compact.cmm:
      // HsIface_cannotCompactFunction); Show text verbatim from
      // GHC.Internal.IO.Exception.CompactionFailed. Interim CP-2
      // placeholder; typed matching HELD for XU-D5.
      return "ghc-internal:GHC.Internal.IO.Exception.CompactionFailed:\n\n"
          + "compaction failed: cannot compact functions";
    }
    if (payload instanceof Con con) {
      return con.info.name;
    }
    if (payload == null) {
      return "null";
    }
    return payload.getClass().getName();
  }
}
