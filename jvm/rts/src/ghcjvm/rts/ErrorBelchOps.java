// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.io.ByteArrayOutputStream;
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
 * libraries/ghc-internal/src/GHC/Internal/TopHandler.hs:217}). The
 * originally observed Haskell call sites pass exactly {@code "%s"}:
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
 * exactly {@code len}/{@code size} is not accepted here. For a {@code %s}
 * conversion, PURE addresses, closed or missing NATIVE owners,
 * out-of-range tokens, Java null, and non-Addr carriers are refused
 * loudly.
 *
 * <p>Format handling (w272-px3, Pixel job-1782..1784 refusals
 * {@code REFUSED: errorBelch2 format is 2 bytes (2564)} = {@code "%d"}):
 * GHC 9.14 {@code base}/{@code ghc-internal} call sites pass real C
 * formats beyond the {@code "%s"} stub. The format is literal text
 * (with {@code %%} for a literal percent) containing <em>at most one</em>
 * argument-consuming conversion over the single message operand
 * (w276-s3d adds {@code %c} — the raw low byte, space-padded — and
 * {@code %o} — octal, {@code #} forcing a leading zero):
 * {@code %s} (the message CString, copied raw through the first NUL:
 * never decoded, never re-encoded, so guest {@code %} sequences and
 * non-ASCII bytes stay literal), or a numeric/pointer conversion
 * {@code %d %i %u %x %X %p} with optional {@code l}/{@code ll} length
 * (e.g. {@code %lld}, {@code %lu}, {@code %llx}), optionally carrying C
 * flags/width/precision ({@code %5d}, {@code %04x}, {@code %-5s},
 * {@code %+d}, {@code %#x}, {@code %.3s}; fields cap at 4096, w275-s3d).
 * Trailing or leading
 * literal text (including {@code %s\n}) is emitted around the converted
 * argument, and the unconditional LF of {@link #formatMessage} still
 * follows. A numeric argument is taken from a boxed {@link Number}, a
 * PURE token ({@code int2Addr#}-style), or a STATIC/NATIVE CString
 * holding decimal/hex text ({@code %p} over a live NATIVE carrier
 * falls back to its machine word); a {@code %s} over the PURE zero token
 * (C {@code NULL}) renders the libc literal {@code (null)} (W305); a
 * non-numeric CString for a numeric conversion refuses loudly, as do
 * Java null (any conversion),
 * MANAGED carriers, unknown or dangling specifiers ({@code %q},
 * {@code %f}, a trailing {@code %}), multiple conversions (only one
 * operand exists), and the empty format. A conversion-free literal
 * format emits its literal bytes; its message operand is unused by C
 * printf semantics but must still be non-null.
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
 * <p>Emission on the error leg writes the message bytes plus a single
 * unconditional LF to fd 2 through {@link DeviceWrite#write} with a
 * bounded full-write loop; the debug leg ({@link #debugBelch2}) writes
 * the expanded format verbatim with no prefix and no added LF, matching
 * native {@code rtsDebugMsgFn} versus {@code rtsErrorMsgFn}. Both legs
 * share the bounded full-write loop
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

  /** Format bytes shown in a refusal diagnostic before elision. */
  private static final int FMT_SHOW_MAX = 64;

  /**
   * Reports a message on fd 2: {@code [<programName>: ]<msg bytes><LF>}.
   *
   * @param f the calling fiber, read for scheduler program-name metadata
   *     only; null omits the prefix
   * @param fmtAddr a STATIC or NATIVE {@link Addr} holding the C format
   *     plus a NUL terminator (see class notes for the supported grammar)
   * @param msgAddr the single format argument: a STATIC or NATIVE
   *     {@link Addr} CString for {@code %s} (or numeric text for a
   *     numeric conversion), a PURE token or boxed {@link Number} for a
   *     numeric conversion
   * @throws IllegalStateException with a {@code REFUSED:}-prefixed
   *     message on any carrier or format violation; host write failures
   *     never throw
   */
  public static void errorBelch2(Fiber f, Object fmtAddr, Object msgAddr) {
    MallocOps.flushCStdioIfNeeded();
    byte[] fmt = readCString(fmtAddr, "format");
    emit(formatMessage(programNameOf(f), expandFormat(fmt, msgAddr)));
  }

  /**
   * P2-4: the {@code debugBelch2} stderr leg. Native ground truth
   * (pinned GHC 9.14 {@code rts/RtsMessages.c}): {@code debugBelch}
   * routes to {@code rtsDebugMsgFn}, which emits the formatted text
   * <em>verbatim</em> to stderr: no program prefix and no added LF
   * (unlike {@code rtsErrorMsgFn} behind {@link #errorBelch2}). The
   * format grammar and single-argument rule are otherwise identical,
   * so a caller such as {@code Trace.traceIO} passing {@code "%s\n"}
   * yields exactly one trailing LF. Buffered C stdio drains FIRST
   * (via {@link MallocOps#flushCStdioIfNeeded}), so C output before a
   * debug belch stays ordered ahead of the belch bytes.
   *
   * @param f the calling fiber (unused: the debug hook has no prefix;
   *     kept for the frozen FFI-leg signature)
   * @param fmtAddr a STATIC or NATIVE {@link Addr} holding the C format
   *     plus a NUL terminator
   * @param msgAddr the single format argument (as {@link #errorBelch2})
   */
  public static void debugBelch2(Fiber f, Object fmtAddr, Object msgAddr) {
    MallocOps.markCStdioDirty();
    MallocOps.flushCStdioIfNeeded();
    byte[] fmt = readCString(fmtAddr, "format");
    emit(expandFormat(fmt, msgAddr));
  }

  /**
   * Expands one belch format over its single message argument: literal
   * text ({@code %%} unescapes to {@code %}) around at most one {@code %s}
   * or numeric/pointer conversion. Package seam for exact unit assertion;
   * the emit legs never call this without going through {@link
   * #errorBelch2}/{@link #debugBelch2}.
   *
   * @throws IllegalStateException with a {@code REFUSED:}-prefixed
   *     message on an empty/unknown/multi-conversion format or an
   *     unusable message carrier
   */
  static byte[] expandFormat(byte[] fmt, Object msgAddr) {
    if (fmt == null || fmt.length == 0) {
      throw badFormat(fmt == null ? new byte[0] : fmt);
    }
    int convAt = -1;
    int convEnd = -1;
    int lenMod = 0;
    int flags = 0;
    int width = 0;
    int prec = -1;
    char spec = 0;
    for (int i = 0; i < fmt.length; i++) {
      if (fmt[i] != '%') {
        continue;
      }
      if (i + 1 >= fmt.length) {
        throw badFormat(fmt);
      }
      char next = (char) fmt[i + 1];
      if (next == '%') {
        i++;
        continue;
      }
      int j = i + 1;
      int fl = 0;
      while (j < fmt.length) {
        char fc = (char) fmt[j];
        if (fc == '-') {
          fl |= FMT_LEFT;
        } else if (fc == '+') {
          fl |= FMT_PLUS;
        } else if (fc == ' ') {
          fl |= FMT_SPACE;
        } else if (fc == '0') {
          fl |= FMT_ZERO;
        } else if (fc == '#') {
          fl |= FMT_HASH;
        } else {
          break;
        }
        j++;
      }
      int wd = 0;
      while (j < fmt.length && fmt[j] >= '0' && fmt[j] <= '9') {
        wd = wd * 10 + (fmt[j] - '0');
        if (wd > FMT_FIELD_MAX) {
          throw badFormat(fmt);
        }
        j++;
      }
      int pr = -1;
      if (j < fmt.length && fmt[j] == '.') {
        pr = 0;
        j++;
        while (j < fmt.length && fmt[j] >= '0' && fmt[j] <= '9') {
          pr = pr * 10 + (fmt[j] - '0');
          if (pr > FMT_FIELD_MAX) {
            throw badFormat(fmt);
          }
          j++;
        }
      }
      int lm = 0;
      if (j < fmt.length && fmt[j] == 'l') {
        if (j + 1 < fmt.length && fmt[j + 1] == 'l') {
          lm = 2;
          j += 2;
        } else {
          lm = 1;
          j += 1;
        }
      }
      if (j >= fmt.length) {
        throw badFormat(fmt);
      }
      char sp = (char) fmt[j];
      boolean ok = lm == 0
          ? (sp == 's' || sp == 'c' || sp == 'd' || sp == 'i' || sp == 'u' || sp == 'o'
              || sp == 'x' || sp == 'X' || sp == 'p')
          : (sp == 'd' || sp == 'i' || sp == 'u' || sp == 'o' || sp == 'x' || sp == 'X');
      if (!ok) {
        throw badFormat(fmt);
      }
      if (convAt >= 0) {
        throw badFormat(fmt);
      }
      convAt = i;
      convEnd = j + 1;
      lenMod = lm;
      flags = fl;
      width = wd;
      prec = pr;
      spec = sp;
      i = j;
    }
    if (convAt < 0) {
      if (msgAddr == null) {
        throw fault("errorBelch2 message is null (a STATIC or NATIVE Addr is required)");
      }
      ByteArrayOutputStream lit = new ByteArrayOutputStream(fmt.length);
      appendLiteral(lit, fmt, 0, fmt.length);
      return lit.toByteArray();
    }
    byte[] arg = spec == 's' && lenMod == 0
        ? padStringArg(stringArgBytes(msgAddr), flags, width, prec)
        : spec == 'c'
            ? charArg(msgAddr, flags, width)
            : numericArg(msgAddr, spec, lenMod, flags, width, prec);
    ByteArrayOutputStream out = new ByteArrayOutputStream(fmt.length + arg.length);
    appendLiteral(out, fmt, 0, convAt);
    out.write(arg, 0, arg.length);
    appendLiteral(out, fmt, convEnd, fmt.length);
    return out.toByteArray();
  }

  /**
   * The {@code %s} argument bytes: a PURE zero token is the C {@code NULL}
   * pointer, which glibc/musl printf renders as the literal {@code (null)}
   * (W305) instead of refusing — a guest debug belch must not crash on a
   * null message. Every other carrier still goes through {@link #readCString}
   * (Java null, PURE nonzero, and unterminated carriers refuse loudly), and
   * {@code %} sequences inside the message stay literal data, never a format.
   */
  private static byte[] stringArgBytes(Object msgAddr) {
    if (msgAddr instanceof Addr a
        && a.profile() == Addr.Profile.PURE
        && a.token == 0L) {
      return "(null)".getBytes(StandardCharsets.UTF_8);
    }
    return readCString(msgAddr, "message");
  }

  /** Copies a literal span, unescaping {@code %%} to one {@code %}. */
  private static void appendLiteral(ByteArrayOutputStream out, byte[] fmt, int from, int to) {
    for (int i = from; i < to; i++) {
      if (fmt[i] == '%' && i + 1 < to && fmt[i + 1] == '%') {
        out.write('%');
        i++;
      } else {
        out.write(fmt[i]);
      }
    }
  }

  /** C format flag bits parsed by {@link #expandFormat} (w275-s3d). */
  private static final int FMT_LEFT = 1;
  private static final int FMT_PLUS = 2;
  private static final int FMT_SPACE = 4;
  private static final int FMT_ZERO = 8;
  private static final int FMT_HASH = 16;
  /** Width/precision cap: a wider field refuses instead of allocating. */
  private static final int FMT_FIELD_MAX = 4096;

  /** Truncate a {@code %s} argument to precision, then pad to width. */
  private static byte[] padStringArg(byte[] raw, int flags, int width, int prec) {
    byte[] body = prec >= 0 && prec < raw.length ? Arrays.copyOf(raw, prec) : raw;
    if (body.length >= width || width == 0) {
      return body;
    }
    byte[] out = new byte[width];
    int pad = width - body.length;
    if ((flags & FMT_LEFT) != 0) {
      System.arraycopy(body, 0, out, 0, body.length);
      Arrays.fill(out, body.length, width, (byte) ' ');
    } else {
      Arrays.fill(out, 0, pad, (byte) ' ');
      System.arraycopy(body, 0, out, pad, body.length);
    }
    return out;
  }

  /**
   * The {@code %c} argument byte (w276-s3d): the low byte of the numeric
   * argument, raw (never UTF-8-expanded), space-padded to width (the
   * {@code 0} flag is ignored for {@code %c}, per C). Precision is
   * ignored, as in C.
   */
  private static byte[] charArg(Object msgAddr, int flags, int width) {
    long v;
    if (msgAddr instanceof Number n) {
      v = n.longValue();
    } else if (msgAddr instanceof Addr a) {
      v = numericAddrValue(a, 'c');
    } else {
      throw nonAddrCarrier(msgAddr, "message");
    }
    byte[] body = {(byte) v};
    if (body.length >= width || width == 0) {
      return body;
    }
    byte[] out = new byte[width];
    if ((flags & FMT_LEFT) != 0) {
      out[0] = body[0];
      Arrays.fill(out, 1, width, (byte) ' ');
    } else {
      Arrays.fill(out, 0, width - 1, (byte) ' ');
      out[width - 1] = body[0];
    }
    return out;
  }

  /** The numeric/pointer argument bytes for one conversion. */
  private static byte[] numericArg(Object msgAddr, char spec, int lenMod, int flags, int width, int prec) {
    long v;
    if (msgAddr instanceof Number n) {
      v = n.longValue();
    } else if (msgAddr instanceof Addr a) {
      v = numericAddrValue(a, spec);
    } else {
      throw nonAddrCarrier(msgAddr, "message");
    }
    return formatNumeric(v, spec, lenMod, flags, width, prec).getBytes(StandardCharsets.UTF_8);
  }

  private static long numericAddrValue(Addr a, char spec) {
    switch (a.profile()) {
      case PURE:
        return a.token;
      case MANAGED:
        throw fault("errorBelch2 message is a MANAGED Addr (no machine word)");
      default:
        break;
    }
    byte[] text = readCString(a, "message");
    Long parsed = parseNumericText(text, spec);
    if (parsed != null) {
      return parsed;
    }
    if (spec == 'p' && a.profile() == Addr.Profile.NATIVE) {
      return a.wordBits();
    }
    throw fault("errorBelch2 message \"" + new String(text, StandardCharsets.UTF_8)
        + "\" is not a numeric argument for %" + spec);
  }

  /** Parses full decimal/hex CString text as a 64-bit pattern, or null. */
  private static Long parseNumericText(byte[] text, char spec) {
    String s = new String(text, StandardCharsets.US_ASCII);
    if (s.isEmpty()) {
      return null;
    }
    try {
      if (spec == 'o') {
        boolean neg = s.startsWith("-");
        String rest = neg ? s.substring(1) : s;
        if (rest.isEmpty()) {
          return null;
        }
        long mag = Long.parseUnsignedLong(rest, 8);
        return neg ? -mag : mag;
      }
      if (spec == 'x' || spec == 'X' || spec == 'p') {
        boolean neg = s.startsWith("-");
        String rest = neg ? s.substring(1) : s;
        String digits = (rest.startsWith("0x") || rest.startsWith("0X")) ? rest.substring(2) : rest;
        if (digits.isEmpty()) {
          return null;
        }
        long mag = Long.parseUnsignedLong(digits, 16);
        return neg ? -mag : mag;
      }
      try {
        return Long.parseLong(s);
      } catch (NumberFormatException overflow) {
        return Long.parseUnsignedLong(s);
      }
    } catch (NumberFormatException e) {
      return null;
    }
  }

  private static String formatNumeric(long v, char spec, int lenMod) {
    return formatNumeric(v, spec, lenMod, 0, 0, -1);
  }

  /**
   * C-printf rendering of one numeric conversion (w275-s3d): sign/prefix,
   * precision minimum digits, then width padding ({@code 0} pads after
   * the sign/prefix unless precision or {@code -} governs, per C).
   */
  private static String formatNumeric(long v, char spec, int lenMod, int flags, int width, int prec) {
    String sign = "";
    String prefix = "";
    boolean nilPtr = false;
    String digits;
    switch (spec) {
      case 'd':
      case 'i': {
        long sv = lenMod == 0 ? (int) v : v;
        String raw = Long.toString(sv);
        if (sv < 0) {
          sign = "-";
          digits = raw.substring(1);
        } else {
          sign = (flags & FMT_PLUS) != 0 ? "+" : (flags & FMT_SPACE) != 0 ? " " : "";
          digits = raw;
        }
        break;
      }
      case 'u':
        digits = lenMod == 0 ? Integer.toUnsignedString((int) v) : Long.toUnsignedString(v);
        break;
      case 'o':
        digits = lenMod == 0 ? Integer.toOctalString((int) v) : Long.toOctalString(v);
        break;
      case 'x':
      case 'X': {
        long uv = lenMod == 0 ? (int) v : v;
        digits = lenMod == 0 ? Integer.toHexString((int) uv) : Long.toHexString(uv);
        if (spec == 'X') {
          digits = digits.toUpperCase(java.util.Locale.ROOT);
        }
        if ((flags & FMT_HASH) != 0 && uv != 0) {
          prefix = spec == 'X' ? "0X" : "0x";
        }
        break;
      }
      default: // 'p'
        if (v == 0L && isLinuxHost()) {
          // glibc/musl print "(nil)" for a null %p (Darwin prints "0x0",
          // verified against the host libc). Precision/width below pad
          // around the substituted text like any other digit string.
          digits = "(nil)";
          prefix = "";
          nilPtr = true;
        } else {
          digits = Long.toHexString(v);
          prefix = "0x";
        }
        break;
    }
    boolean zeroValue = digits.equals("0");
    if (prec == 0 && zeroValue) {
      // C: %#.0o of 0 prints "0"; plain %.0o prints nothing; %.0p of
      // null keeps the "0x" prefix with empty digits (host-verified).
      digits = spec == 'o' && (flags & FMT_HASH) != 0 ? "0" : "";
    } else if (prec > digits.length() && !nilPtr) {
      digits = "0".repeat(prec - digits.length()) + digits;
    }
    if (spec == 'o' && (flags & FMT_HASH) != 0 && !digits.startsWith("0")) {
      prefix = "0"; // C: '#' forces a leading zero digit for %o.
    }
    String head = sign + prefix;
    int total = head.length() + digits.length();
    StringBuilder out = new StringBuilder(Math.max(total, width));
    boolean left = (flags & FMT_LEFT) != 0;
    boolean zeroPad = (flags & FMT_ZERO) != 0 && !left && prec < 0 && !nilPtr;
    if (!left && !zeroPad && width > total) {
      out.append(" ".repeat(width - total));
    }
    out.append(head);
    if (!left && zeroPad && width > total) {
      out.append("0".repeat(width - total));
    }
    out.append(digits);
    if (left && width > total) {
      out.append(" ".repeat(width - total));
    }
    return out.toString();
  }

  /** True on Linux hosts, where libc renders a null {@code %p} as {@code (nil)}. */
  private static boolean isLinuxHost() {
    String os = System.getProperty("os.name", "");
    return os.toLowerCase(java.util.Locale.ROOT).contains("linux");
  }

  /**
   * The {@code debugErrLn} stderr leg: native
   * {@code fprintf(stderr, "%s\n", s)} over the bytes before the first
   * NUL, emitted raw on fd 2 (no decode/re-encode, no format scan), so
   * generated Haskell classes never need direct constant-pool references
   * to {@code java/nio/charset/StandardCharsets}.
   */
  public static void debugErrLn(byte[] payload) {
    if (payload == null) {
      throw new NullPointerException("payload");
    }
    int nul = 0;
    while (nul < payload.length && payload[nul] != 0) {
      nul++;
    }
    byte[] line = Arrays.copyOf(payload, nul + 1);
    line[nul] = (byte) '\n';
    emit(line);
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

  /** Cold format diagnostic: keeps the byte-count/hex shape of the old stub. */
  private static IllegalStateException badFormat(byte[] fmt) {
    int shown = Math.min(fmt.length, FMT_SHOW_MAX);
    return fault("errorBelch2 format is " + fmt.length + " bytes ("
        + HexFormat.of().formatHex(fmt, 0, shown)
        + (fmt.length > shown ? "..." : "")
        + "); unsupported format (supported: literal text with at most one of"
        + " %s %c %d %i %u %o %x %X %p %ld %lld %lu %llu %lo %lx %llx %% over the single"
        + " message argument, with optional C flags/width/precision up to "
        + FMT_FIELD_MAX + ")");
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
