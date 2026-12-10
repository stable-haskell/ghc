// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.lang.foreign.ValueLayout;
import java.nio.charset.StandardCharsets;
import java.util.Arrays;
import java.util.HexFormat;

/**
 * The {@code errorBelch2} stderr leg (Goal 0028 production-link blocker).
 *
 * <p>Ground truth is pinned GHC 9.14 revision
 * {@code 2c2ebfa8a18a017f023d3681efc98e6731281abd}: {@code
 * libraries/ghc-internal/cbits/PrelIOUtils.c:12-15} defines {@code void
 * errorBelch2(const char *s, char *t) { errorBelch(s,t); }} (a non-varargs
 * wrapper, because the FFI cannot call varargs functions: {@code
 * libraries/ghc-internal/src/GHC/Internal/TopHandler.hs:217}). Every
 * observed Haskell call site passes exactly {@code "%s"} as the format:
 * {@code TopHandler.hs:218-226} ({@code withCAString}) and {@code
 * GHC/Internal/Conc/Sync.hs:959-963} ({@code withCString}). The default
 * hook ({@code rts/RtsMessages.c}, {@code rtsErrorMsgFn}) emits the
 * program prefix, the formatted message, and a single unconditional LF:
 * {@code if (prog_name != NULL) fprintf(stderr, "%s: ", prog_name);
 * vfprintf(stderr, s, ap); fprintf(stderr, "\n");}. With a {@code "%s"}
 * format the message bytes pass through literally. The Admission/Codegen/
 * Loader mapping of the {@code errorBelch2} FFI import onto this leg is
 * integrator-owned; this class is the emission helper only.
 *
 * <p>Frozen API: {@link #errorBelch2(Fiber, Object, Object)}. The two
 * address operands are NUL-terminated C strings over two carrier kinds:
 *
 * <ul>
 *   <li>STATIC literals: bytes are read with {@link Addr#staticPayload},
 *   so the token offset is honoured (the suffix {@code [token, len)},
 *   exactly as native {@code write(2)} from {@code plusAddr#} observes
 *   it). An embedded NUL truncates, per C.</li>
 *   <li>NATIVE segments, mutable <em>and</em> read-only: {@code
 *   withCString}/{@code withCAString} produce mutable {@code malloc}'d
 *   memory, so {@link Addr#readCharOff} (which refuses mutable carriers)
 *   is the wrong rule here. Instead the owner and span are validated, a
 *   {@link NativeOpLease} span lease pins the segment through the
 *   scan-and-copy, and the lease is released afterwards; no guest
 *   reference is retained. An embedded NUL truncates, per C.</li>
 * </ul>
 *
 * <p>The terminator must be <em>observed</em> within the known carrier
 * span (STATIC {@code bytes.length}, NATIVE {@code byteSize}); the scan
 * has no invented length cap. A carrier with no NUL inside its span is
 * refused: past the carrier end nothing can be observed honestly, so the
 * leg refuses rather than silently truncating. This deliberately differs
 * from {@link Addr#readCharOff}, whose <em>synthesized</em> terminator at
 * exactly {@code len}/{@code size} is not accepted here. PURE addresses,
 * closed or missing NATIVE owners, out-of-range tokens, Java null, and
 * non-Addr carriers are refused loudly. Only the exact two format bytes
 * {@code "%s"} are accepted; anything else is refused loudly (there is no
 * printf engine). Message bytes are copied raw through the first NUL:
 * never decoded, never re-encoded, never formatted, so guest {@code %}
 * sequences and non-ASCII bytes stay literal.
 *
 * <p>The program prefix is scheduler-owned metadata, never a mutable
 * global and never {@code System.err}: {@code f.scheduler.programName}
 * (volatile, set once by {@link Main} at startup from the program jar
 * basename). A null fiber, a null scheduler, or a null/empty program
 * name omits the prefix and the body is still emitted; otherwise the leg
 * emits {@code "<name>: "} (the Java {@link String} bridged as UTF-8)
 * before the body. Target-defined edge: native prints {@code ": "} for
 * an <em>empty</em> {@code prog_name} (its guard is {@code != NULL}),
 * while this leg omits the prefix for empty names per the {@link
 * Scheduler} contract; jar basenames are never empty in practice.
 *
 * <p>Emission writes the message bytes plus a single unconditional LF to
 * fd 2 through {@link DeviceWrite#write} with a bounded full-write loop
 * (short writes retry the remainder; every iteration advances by at
 * least one byte or returns). Host write failures are best-effort
 * fire-and-forget like native {@code errorBelch}: the leg returns
 * silently (the errno {@code DeviceWrite} recorded stays in {@link
 * DeviceErrno}), never throws, never exits.
 *
 * <p>Failure policy in three tiers: memory/contract violations (bad
 * carriers, missing terminator, wrong format) refuse loudly with {@link
 * IllegalStateException} ({@code REFUSED:}); missing prefix metadata
 * degrades to prefix omission with the body still emitted; host stderr
 * failures return silently.
 */
public final class ErrorBelchOps {
  private ErrorBelchOps() {}

  /** The only accepted format bytes: {@code "%s"}. */
  private static final byte[] FMT_PCT_S = new byte[] {'%', 's'};

  /** Format bytes shown in a refusal diagnostic before elision. */
  private static final int FMT_SHOW_MAX = 64;

  /**
   * Reports a message on fd 2: {@code [<programName>: ]<msg bytes><LF>}.
   *
   * @param f the calling fiber, read for scheduler program-name metadata
   *     only; null omits the prefix
   * @param fmtAddr a STATIC or NATIVE {@link Addr} holding exactly the
   *     two bytes {@code "%s"} plus a NUL terminator
   * @param msgAddr a STATIC or NATIVE {@link Addr} holding the message
   *     plus a NUL terminator
   * @throws IllegalStateException with a {@code REFUSED:}-prefixed
   *     message on any carrier or format violation; host write failures
   *     never throw
   */
  public static void errorBelch2(Fiber f, Object fmtAddr, Object msgAddr) {
    MallocOps.flushCStdioIfNeeded();
    requirePctS(readCString(fmtAddr, "format"));
    byte[] msg = readCString(msgAddr, "message");
    emit(formatMessage(programNameOf(f), msg));
  }

  /**
   * P2-4: the {@code debugBelch2} stderr leg. Same contract as {@link
   * #errorBelch2}: the two address operands are NUL-terminated C strings
   * over STATIC or NATIVE carriers, only the exact format bytes {@code "%s"}
   * are accepted, and the body is the raw message bytes plus a single
   * unconditional LF on fd 2. Buffered C stdio drains FIRST (via {@link
   * MallocOps#flushCStdioIfNeeded}), so C output before a debug belch stays
   * ordered ahead of the belch bytes.
   *
   * @param f the calling fiber, read for scheduler program-name metadata
   *     only; null omits the prefix
   * @param fmtAddr a STATIC or NATIVE {@link Addr} holding exactly the
   *     two bytes {@code "%s"} plus a NUL terminator
   * @param msgAddr a STATIC or NATIVE {@link Addr} holding the message
   *     plus a NUL terminator
   */
  public static void debugBelch2(Fiber f, Object fmtAddr, Object msgAddr) {
    MallocOps.markCStdioDirty();
    MallocOps.flushCStdioIfNeeded();
    requirePctS(readCString(fmtAddr, "format"));
    byte[] msg = readCString(msgAddr, "message");
    emit(formatMessage(programNameOf(f), msg));
  }

  /**
   * Decodes NUL-terminated UTF-8 payload bytes and delegates to {@link
   * RtsErrorAndMonadOps#debugBelch2} so generated Haskell classes never need
   * direct constant-pool references to {@code java/nio/charset/StandardCharsets}.
   */
  public static void debugErrLn(byte[] payload) {
    if (payload == null) {
      throw new NullPointerException("payload");
    }
    int nul = 0;
    while (nul < payload.length && payload[nul] != 0) {
      nul++;
    }
    String msg = new String(payload, 0, nul, StandardCharsets.UTF_8);
    RtsErrorAndMonadOps.debugBelch2(msg, "");
  }

  /**
   * The {@code GHC.Internal.Prim.Panic.absentSumFieldError} bottom leg
   * (w268 rc=3 closure): faults the fiber with GHC's static message
   * {@code "entered absent sum field!"} (the {@code lvl} string of
   * {@code GHC.Internal.Prim.Panic}, reached natively via {@code
   * stg_paniczh}) and returns {@link Abi#FAULT}, exactly like {@code
   * CStringOps.panic}. Codegen emits this leg inline only for the
   * synthetic-bottom shape (defining module absent from the program);
   * module-present programs keep the ordinary Panic-module call path.
   *
   * @param f the running fiber; null refuses loudly
   * @return {@link Abi#FAULT}
   */
  public static int absentSumFieldError(Fiber f) {
    if (f == null) {
      throw new IllegalStateException("REFUSED: absentSumFieldError with null Fiber");
    }
    return f.fault("entered absent sum field!");
  }

  /**
   * The scheduler-owned program-name metadata for the {@code "prog: "}
   * prefix, or null when the prefix must be omitted: a null fiber, a
   * null scheduler, or a null/empty program name all omit. Package
   * seam for exact unit assertion.
   */
  static String programNameOf(Fiber f) {
    if (f == null) {
      return null;
    }
    Scheduler s = f.scheduler;
    if (s == null) {
      return null;
    }
    String name = s.programName;
    return name == null || name.isEmpty() ? null : name;
  }

  /**
   * Reads one NUL-terminated C string out of a STATIC or NATIVE carrier:
   * the raw bytes before the first observed NUL (no decoding, no
   * re-encoding, no formatting). The NATIVE scan (mutable or read-only)
   * holds a {@link NativeOpLease} span lease from validation through the
   * copy and releases it before returning. Package seam for exact unit
   * assertion; the emit leg never calls this without going through {@link
   * #errorBelch2}.
   *
   * @param addr the carrier; Java null, non-Addr, and PURE carriers
   *     refuse loudly
   * @param which caller label for diagnostics ({@code "format"} or
   *     {@code "message"})
   * @return a fresh array with the bytes before the first NUL
   * @throws IllegalStateException with a {@code REFUSED:}-prefixed
   *     message when the carrier is unusable or no NUL is observed
   *     within its known span
   */
  static byte[] readCString(Object addr, String which) {
    if (!(addr instanceof Addr a)) {
      throw nonAddrCarrier(addr, which);
    }
    if (a.profile() == Addr.Profile.STATIC) {
      return readStatic(a, which);
    }
    if (a.profile() == Addr.Profile.NATIVE) {
      return readNative(a, which);
    }
    throw pureAddr(which);
  }

  /**
   * The exact stderr body for a message without prefix metadata: the
   * message bytes plus a single unconditional LF.
   *
   * @throws IllegalStateException with a {@code REFUSED:}-prefixed
   *     message on a null message
   */
  public static byte[] formatMessage(byte[] msg) {
    return formatMessage(null, msg);
  }

  /**
   * The exact stderr body: {@code [<programName>: ]<msg bytes><LF>}. A
   * null or empty program name omits the prefix; otherwise the name is
   * bridged as UTF-8 (the message bytes themselves stay raw). The LF is
   * appended unconditionally, matching the native hook, so a message
   * that already ends with LF emits two trailing LFs.
   *
   * @throws IllegalStateException with a {@code REFUSED:}-prefixed
   *     message on a null message
   */
  public static byte[] formatMessage(String programName, byte[] msg) {
    if (msg == null) {
      throw fault("formatMessage with null message bytes");
    }
    // B3: the prefix rendering concat lives in a cold builder, and the
    // no-prefix case allocates no empty prefix array (a single exact body).
    byte[] prefix = prefixBytes(programName);
    int preLen = prefix == null ? 0 : prefix.length;
    byte[] out = new byte[preLen + msg.length + 1];
    if (preLen != 0) {
      System.arraycopy(prefix, 0, out, 0, preLen);
    }
    System.arraycopy(msg, 0, out, preLen, msg.length);
    out[out.length - 1] = (byte) '\n';
    return out;
  }

  /** Cold prefix rendering: null when the prefix is omitted. */
  private static byte[] prefixBytes(String programName) {
    if (programName == null || programName.isEmpty()) {
      return null;
    }
    return (programName + ": ").getBytes(StandardCharsets.UTF_8);
  }

  private static void requirePctS(byte[] fmt) {
    if (!Arrays.equals(fmt, FMT_PCT_S)) {
      // B3: the format diagnostic lives in a cold builder.
      throw badFormat(fmt);
    }
  }

  /** Cold format diagnostic: byte-identical to the pre-B3 message. */
  private static IllegalStateException badFormat(byte[] fmt) {
    int shown = Math.min(fmt.length, FMT_SHOW_MAX);
    return fault("errorBelch2 format is " + fmt.length + " bytes ("
        + HexFormat.of().formatHex(fmt, 0, shown)
        + (fmt.length > shown ? "..." : "")
        + "); only \"%s\" is supported (no printf engine)");
  }

  private static byte[] readStatic(Addr a, String which) {
    byte[] suffix;
    try {
      suffix = a.staticPayload();
    } catch (IllegalStateException e) {
      throw staticPayloadFailed(which, e);
    }
    for (int i = 0; i < suffix.length; i++) {
      if (suffix[i] == 0) {
        return Arrays.copyOf(suffix, i);
      }
    }
    throw staticNoNul(which, suffix.length);
  }

  private static byte[] readNative(Addr a, String which) {
    if (!(a.owner instanceof NativeSegment seg) || seg.isClosed()) {
      throw nativeOwnerClosed(which);
    }
    long offset = a.token;
    long size = seg.byteSize();
    if (offset < 0L || Long.compareUnsigned(offset, size) > 0) {
      throw nativeSpanOutside(which, offset, size);
    }
    // The span lease pins the segment against close from here through
    // the copy; its in-monitor closed check is authoritative against a
    // racing close, and the lifted-cell check refuses guest-lifted spans.
    NativeOpLease lease = NativeOpLease.acquireSpan(a, size - offset);
    try {
      // B3: scan for the terminator first, then one exact-size bulk copy
      // instead of the former growable buffer plus copy. Identical bytes
      // and refusals; the lease pins the segment through both.
      long end = offset;
      while (end < size && seg.getByte(end) != 0) {
        end++;
      }
      if (end == size) {
        throw nativeSpanNoNul(which, size);
      }
      return seg.segment().asSlice(offset, end - offset).toArray(ValueLayout.JAVA_BYTE);
    } finally {
      lease.release();
    }
  }

  /**
   * B3 cold refusal builders: every carrier diagnostic concat lives here so
   * the hot entries carry zero invokedynamic string concats. All messages
   * are byte-identical to pre-B3.
   */
  private static IllegalStateException nonAddrCarrier(Object addr, String which) {
    return fault("errorBelch2 " + which + " is "
        + (addr == null ? "null" : "a " + addr.getClass().getName())
        + " (a STATIC or NATIVE Addr is required)");
  }

  private static IllegalStateException pureAddr(String which) {
    return fault("errorBelch2 " + which + " is a PURE Addr (no observable bytes)");
  }

  private static IllegalStateException staticPayloadFailed(String which, IllegalStateException e) {
    return fault("errorBelch2 " + which + ": " + stripRefused(e.getMessage()), e);
  }

  private static IllegalStateException staticNoNul(String which, int length) {
    return fault("errorBelch2 " + which + " static literal of " + length
        + " bytes has no observed NUL terminator");
  }

  private static IllegalStateException nativeOwnerClosed(String which) {
    return fault("errorBelch2 " + which + " native Addr owner closed or missing");
  }

  private static IllegalStateException nativeSpanOutside(String which, long offset, long size) {
    return fault("errorBelch2 " + which + " native offset " + offset
        + " outside [0," + size + "]");
  }

  private static IllegalStateException nativeSpanNoNul(String which, long size) {
    return fault("errorBelch2 " + which + " native span of " + size
        + " bytes has no observed NUL terminator");
  }

  /**
   * Best-effort fire-and-forget emission of one formatted body to fd 2.
   * Short writes retry the remainder; every iteration advances by at
   * least one byte or returns, so the loop is bounded by the body
   * length. Any host failure (a -1 return, a worker fault rethrown by
   * {@code DeviceWorker}, or an allocation failure on this cold path)
   * returns silently; this leg never throws and never exits. No {@code
   * ThreadDeath} carve-out is needed: {@code Thread.stop()} throws {@code
   * UnsupportedOperationException} unconditionally on the pinned JDK 25,
   * so that object is unthrowable.
   */
  private static void emit(byte[] out) {
    MallocOps.flushCStdioIfNeeded();
    Addr buf;
    try {
      buf = Addr.staticBytes(out);
    } catch (Throwable ignored) {
      return;
    }
    int remaining = out.length;
    long off = 0L;
    while (remaining > 0) {
      long n;
      try {
        n = DeviceWrite.write(2L, buf.plus(off), remaining);
      } catch (Throwable ignored) {
        return;
      }
      if (n <= 0) {
        return;
      }
      long step = Math.min(n, remaining);
      off += step;
      remaining -= (int) step;
    }
  }

  private static String stripRefused(String message) {
    if (message != null && message.startsWith("REFUSED: ")) {
      return message.substring("REFUSED: ".length());
    }
    return String.valueOf(message);
  }

  private static IllegalStateException fault(String why) {
    return new IllegalStateException("REFUSED: " + why);
  }

  private static IllegalStateException fault(String why, Throwable cause) {
    return new IllegalStateException("REFUSED: " + why, cause);
  }
}
