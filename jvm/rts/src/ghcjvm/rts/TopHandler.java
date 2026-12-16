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
 * <p>Note [ErrorCall rendering]: a genuine {@code ErrorCall} constructor
 * (upstream {@code data ErrorCall = ErrorCall String}, {@code Show} is the
 * message verbatim) renders as {@code <typeRep>:\n\n<message>}, exactly the
 * {@code displayExceptionWithInfo} shape the RTS placeholder closures above
 * already use. The message is read here only when the {@code [Char]} spine
 * is already materialized (indirection chase only, never forcing): an
 * unevaluated/blackholed cell yields the type line alone. Scheduled forcing
 * of a lazy message belongs to the terminal handler that owns the fiber
 * ({@code MallocOps.AdjustorTerminalCode#run} ENTERs cells under its frame);
 * it accumulates with {@link #appendHsChar} / {@link #isConsCell} /
 * {@link #isNilCell} and finishes through {@link #report(String, Object,
 * String)}. The {@code Main} outcome path cannot do that recursively
 * without blocking dispatch, so it needs the same scheduled interface (a
 * driver-owned cell-by-cell ENTER loop ending in that overload) before lazy
 * messages there render in full; until then it renders materialized ones.
 *
 * <p>Note [Haskell-rendered uncaught text]: when the terminal handler in
 * {@code MallocOps} retains the outer {@code SomeException} and schedules
 * the linked {@code displayExceptionWithInfo} itself, the forced
 * {@code String} already is the full display text (type line, message,
 * and any non-empty exception context the Haskell code chose to add).
 * It is published verbatim through {@link #reportRendered(String,
 * String)} under the same {@code errorBelch} prefix; this class never
 * synthesizes, extends, or re-renders Haskell context in Java.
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

  /**
   * Uncaught record for an {@code ErrorCall} whose message was already
   * forced by the owning terminal handler (scheduled cell-by-cell ENTERs,
   * never recursive dispatch from here). Any other payload renders exactly
   * as {@link #report(String, Object)}.
   */
  public static String report(String prog, Object payload, String forcedMessage) {
    if (forcedMessage != null) {
      Con con = resolveDisplayCon(payload);
      if (con != null && isErrorCallName(con.info.name)) {
        String name = prog == null || prog.isEmpty() ? "ghc-jvm" : prog;
        return uncaughtLine(name, errorCallDisplay(con.info.name, forcedMessage));
      }
    }
    return report(prog, payload);
  }

  /**
   * Uncaught record for text already rendered by Haskell itself
   * ({@code displayExceptionWithInfo} on the retained outer
   * {@code SomeException}, scheduled and forced by the terminal handler
   * in {@code MallocOps}): the rendered string is published verbatim
   * under the one existing {@code errorBelch} prefix. No type line or
   * context is added here; synthesising either in Java would duplicate
   * what the Haskell renderer already emitted.
   */
  public static String reportRendered(String prog, String rendered) {
    String name = prog == null || prog.isEmpty() ? "ghc-jvm" : prog;
    // B3: the single rendering concat lives in the same cold builder the
    // payload path uses; the rendered text itself is never rebuilt.
    return uncaughtLine(name, rendered);
  }

  /** Display constructor behind a payload: evaluated thunks and {@code SomeException} layers looked through (bounded). */
  private static Con resolveDisplayCon(Object payload) {
    Object cur = chaseEvaluatedThunk(payload);
    for (int layer = 0; layer < 4; layer++) {
      Object next = chaseEvaluatedThunk(MallocOps.unwrapSomeException(cur));
      if (next == cur) {
        break;
      }
      cur = next;
    }
    return cur instanceof Con con && con.info != null && con.info.name != null ? con : null;
  }

  /** Chase evaluated thunks only (published payloads, carriers included); unevaluated/blackholed thunks pass through. */
  static Object chaseEvaluatedThunk(Object value) {
    Object cur = value;
    for (int hops = 0; hops < 64 && cur instanceof Thunk t && t.isEvaluatedAcquire(); hops++) {
      Object next = t.payload();
      if (next == null) {
        return cur;
      }
      cur = next;
    }
    return cur;
  }

  /** True for the plain or unit-prefixed {@code ErrorCall} constructor name (same dual form as {@code ExitFailure}). */
  static boolean isErrorCallName(String name) {
    return name != null
        && ("GHC.Internal.Exception.ErrorCall".equals(name)
            || name.endsWith(":GHC.Internal.Exception.ErrorCall"));
  }

  /** First reference field of an {@code ErrorCall} con (its {@code String} field), or null when unreadable. */
  static Object errorCallField(Con con) {
    try {
      return con != null && con.refCount() >= 1 ? con.ref(0) : null;
    } catch (RuntimeException unreadable) {
      return null;
    }
  }

  // Note [Secondary IOException during exception reporting]
  // GHC.Internal.TopHandler.real_handler catches IOException around
  // reportError. Its disasterHandler prints a fixed diagnostic through
  // errorBelch, without asking the failing renderer to format a second
  // message. ExitCode has already been handled by the terminal. A nested
  // ErrorCall instead goes back through the ordinary exception handler.
  // The pinned ghc-internal constructor has tag 1 and six lifted fields.
  // Linker.pretty omits the unit, while qualified descriptors can include it.
  static boolean isIOException(Object settled) {
    if (!(settled instanceof Con con) || con.info == null || con.info.tag != 1
        || con.refCount() != 6 || con.wordCount() != 0) {
      return false;
    }
    String name = con.info.name;
    return "GHC.Internal.IO.Exception.IOError".equals(name)
        || "ghc-internal:GHC.Internal.IO.Exception.IOError".equals(name);
  }

  static String reportingFailure(String prog) {
    return prog + ": encountered an exception while trying to report an exception.\n"
        + "One possible reason for this is that we failed while trying to encode an error "
        + "message. Check that your locale is configured properly.\n";
  }

  private static boolean nameIs(String name, String plain) {
    return plain.equals(name) || (name != null && name.endsWith(":" + plain));
  }

  // Note [IOError Show rendering (W303)]
  // Native displayExceptionWithInfo renders an uncaught IOException as
  // "<package:module.IOError>:\n\n<Show>", where Show (pinned ghc-internal
  // Exception.hs) is [filename ": "] [loc ": "] <ioe_type text>
  // [" (" <description> ")"]. Rendering only the bare type name (the prior
  // fallback for every non-ErrorCall con) made topHandler01-class uncaught
  // IOErrors lose their message entirely (bad stdout). The full shape is
  // rendered only when every field it needs is already materialized:
  // handle Nothing (a Just Handle has no Java-side Show here), a known
  // IOErrorType constructor, and materialized loc/description/filename
  // strings. Any other shape falls back to the bare type name, never a
  // guessed partial message. Fields are the pinned six-ref IOException
  // constructor (type, location, description, errno, filename after the
  // handle); the errno field never reaches Show and is not read.
  private static String ioErrorDisplay(Con con) {
    String name = con.info.name;
    if (!nameIs(name, "GHC.Internal.IO.Exception.IOError")
        && !nameIs(name, "GHC.Internal.IO.Exception.IOException")) {
      return null;
    }
    if (con.refCount() < 6) {
      return null;
    }
    try {
      if (!isNothingCell(con.ref(0))) {
        return null;
      }
      String typeText = ioErrorTypeText(con.ref(1));
      String loc = materializedHsString(con.ref(2));
      String desc = materializedHsString(con.ref(3));
      if (typeText == null || loc == null || desc == null) {
        return null;
      }
      Object fn = con.ref(5);
      String filePrefix = "";
      if (isNothingCell(fn)) {
        filePrefix = "";
      } else if (fn instanceof Con fnCon && fnCon.refCount() >= 1
          && isJustName(fnCon.info == null ? null : fnCon.info.name)) {
        String file = materializedHsString(chaseEvaluatedThunk(fnCon.ref(0)));
        if (file == null) {
          return null;
        }
        filePrefix = file + ": ";
      } else {
        return null;
      }
      StringBuilder show = new StringBuilder();
      show.append(filePrefix);
      if (!loc.isEmpty()) {
        show.append(loc).append(": ");
      }
      show.append(typeText);
      if (!desc.isEmpty()) {
        show.append(" (").append(desc).append(')');
      }
      String typeLine = name.indexOf(':') >= 0 ? name : "ghc-internal:" + name;
      return typeLine + ":\n\n" + show;
    } catch (RuntimeException unreadable) {
      return null;
    }
  }

  private static boolean isNothingCell(Object value) {
    Object cell = chaseEvaluatedThunk(value);
    return cell instanceof Con con && con.info != null && con.info.name != null
        && (con.info.name.endsWith(".Nothing") || con.info.name.endsWith(":Nothing"))
        && con.refCount() == 0;
  }

  private static boolean isJustName(String name) {
    return name != null && (name.endsWith(".Just") || name.endsWith(":Just"));
  }

  /** Pinned {@code Show IOErrorType} texts, keyed by the constructor suffix. */
  private static String ioErrorTypeText(Object value) {
    Object cell = chaseEvaluatedThunk(value);
    if (!(cell instanceof Con con) || con.info == null || con.info.name == null) {
      return null;
    }
    String name = con.info.name;
    int dot = name.lastIndexOf('.');
    String tail = dot >= 0 ? name.substring(dot + 1) : name;
    return switch (tail) {
      case "AlreadyExists" -> "already exists";
      case "NoSuchThing" -> "does not exist";
      case "ResourceBusy" -> "resource busy";
      case "ResourceExhausted" -> "resource exhausted";
      case "EOF" -> "end of file";
      case "IllegalOperation" -> "illegal operation";
      case "PermissionDenied" -> "permission denied";
      case "UserError" -> "user error";
      case "HardwareFault" -> "hardware fault";
      case "InappropriateType" -> "inappropriate type";
      case "Interrupted" -> "interrupted";
      case "InvalidArgument" -> "invalid argument";
      case "OtherError" -> "failed";
      case "ProtocolError" -> "protocol error";
      case "ResourceVanished" -> "resource vanished";
      case "SystemError" -> "system error";
      case "TimeExpired" -> "timeout";
      case "UnsatisfiedConstraints" -> "unsatisfied constraints";
      case "UnsupportedOperation" -> "unsupported operation";
      default -> null;
    };
  }

  /** Upstream {@code TypeRep} line for {@code ErrorCall}: plain names lack the package, whose TyCon here is {@code ghc-internal}. */
  static String errorCallTypeLine(String name) {
    return name.indexOf(':') >= 0 ? name : "ghc-internal:" + name;
  }

  /** {@code displayExceptionWithInfo} shape: type line, blank line, verbatim {@code Show} text (absent when unmaterialized). */
  static String errorCallDisplay(String name, String message) {
    String typeLine = errorCallTypeLine(name);
    return message == null ? typeLine : typeLine + ":\n\n" + message;
  }

  /** True exactly for the {@code []} cell (nullary {@code GHC.Internal.Types.[]} shape). */
  static boolean isNilCell(Con con) {
    return con != null && con.info != null && nameIs(con.info.name, "GHC.Internal.Types.[]")
        && con.refCount() == 0;
  }

  /** True exactly for a {@code (:)} cons cell in either sealed two-reference shape. */
  static boolean isConsCell(Con con) {
    return con != null && con.info != null && nameIs(con.info.name, "GHC.Internal.Types.:")
        && (con instanceof Con.R2 || con instanceof Con.TmcR2);
  }

  /** Append one already-evaluated {@code C#} head; false (nothing appended) for any other shape or invalid codepoint. */
  static boolean appendHsChar(StringBuilder out, Object head) {
    if (!(head instanceof Con.W1 w1) || w1.info == null
        || !nameIs(w1.info.name, "GHC.Internal.Types.C#")) {
      return false;
    }
    long cp = w1.w0;
    if (cp < 0 || cp > 0x10FFFFL || (cp >= 0xD800L && cp <= 0xDFFFL)) {
      return false;
    }
    out.appendCodePoint((int) cp);
    return true;
  }

  /**
   * The {@code [Char]} message when its whole spine is already materialized
   * (indirections chased, cycle-checked); null when any cell or head still
   * needs forcing, which is the scheduled-forcing caller's cue, never a cue
   * to force from here.
   */
  static String materializedHsString(Object field) {
    if (field instanceof String s) {
      return s;
    }
    StringBuilder out = new StringBuilder();
    java.util.Set<Object> seen = java.util.Collections.newSetFromMap(new java.util.IdentityHashMap<>());
    Object cur = field;
    while (true) {
      Object cell = chaseEvaluatedThunk(cur);
      if (cell instanceof String s) {
        out.append(s);
        return out.toString();
      }
      if (!(cell instanceof Con con)) {
        return null;
      }
      if (isNilCell(con)) {
        return out.toString();
      }
      if (!isConsCell(con) || !seen.add(con)) {
        return null;
      }
      if (!appendHsChar(out, chaseEvaluatedThunk(ListOps.consHead(con)))) {
        return null;
      }
      cur = ListOps.consTail(con);
    }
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
    Con displayCon = resolveDisplayCon(payload);
    if (displayCon != null) {
      if (isErrorCallName(displayCon.info.name)) {
        return errorCallDisplay(
            displayCon.info.name, materializedHsString(errorCallField(displayCon)));
      }
      String ioDisplay = ioErrorDisplay(displayCon);
      if (ioDisplay != null) {
        return ioDisplay;
      }
      return displayCon.info.name;
    }
    if (payload instanceof Con con && con.info != null && con.info.name != null) {
      return con.info.name;
    }
    if (payload == null) {
      return "null";
    }
    return payload.getClass().getName();
  }
}
