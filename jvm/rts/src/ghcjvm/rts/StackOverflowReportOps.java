// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

/**
 * Stack-overflow report leg: the JVM counterpart of the native overflow
 * report path (Goal 0028 production-link blocker).
 *
 * <p>Pinned native contract: the report names the <em>passed</em> thread's
 * allocated stack size ({@code RtsUtils.c:191-193} reads {@code
 * tot_stack_size} from the passed TSO, not the executing carrier and not
 * the configured maximum; {@code Rts.h:273}, {@code
 * hooks/StackOverflow.c}, {@code Sync.hs:929-935}, {@code
 * TopHandler.hs:192}). Accordingly {@link #reportOverflow(Fiber, Object)}
 * resolves the <em>target</em> fiber through the {@link ThreadId} carrier
 * and reports the target's allocated size; the {@code Fiber} parameter
 * stays for the call shape only.
 *
 * <p>Size source: the adopted all-chunks mapping, {@link
 * Fiber#allocatedStackBytes} — a volatile slot counter maintained at the
 * existing mutation points only (reserve growth adds new-minus-old per
 * lane, spill adds the combined new banks, underflow restore subtracts
 * the departing banks; failed reserves mutate nothing). The single
 * integration point is the seam {@code targetStackBytes(ThreadId)} below.
 *
 * <p>The report is one line on file descriptor 2: {@code Stack space
 * overflow: current size <size> bytes.\n} with {@code %d} substituted
 * (ASCII, one LF), optionally preceded by the default-hook program prefix
 * {@code <name>: } from the running fiber's scheduler metadata ({@code
 * Scheduler.programName}, Main-set jar basename; null or empty omits).
 * The native {@code +RTS} suggestion lines are OMITTED:
 * documented target-defined gap — no {@code +RTS} size policy exists on
 * the JVM, so there is nothing truthful to suggest.
 *
 * <p>Delivery is best-effort fire-and-forget like {@code errorBelch}: a
 * bounded full-write loop retries short writes to completion, while a
 * host failure drops the remainder without throwing and without exiting.
 * This leg NEVER exits: natively the Haskell caller exits 2 after the
 * report, and that division is preserved.
 *
 * <p>INV-STACK-005: this leg is only the stderr report. The guest-visible
 * async {@code StackOverflow} exception is the explicit-stack {@code
 * HsException} raised by {@code Fiber}'s stack-limit fault; no JVM {@code
 * StackOverflowError} is ever substituted for it, and this leg's carrier
 * refusals are {@link IllegalStateException} only (never a host stack
 * error).
 *
 * <p>Pure-profile safe: bytes leave through the {@code FileChannel} path
 * ({@link DeviceWrite}), with no FFM, no platform selection, and no
 * charset API (the message is ASCII by construction).
 */
public final class StackOverflowReportOps {
  private StackOverflowReportOps() {}

  // Note [B3 RTS Stack-Ops Inline Budget]
  // ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
  // B3 keeps the hot stack/continuation, underflow-handoff, thunk-update,
  // lookup, and report paths under the 325B HotSpot FreqInlineSize budget
  // (verified from real `.class` bytes by `PerfRtsStackOpsB3Check`):
  //
  // * hot loops carry only int/long locals and reference comparisons —
  //   canonical frame singletons are hoisted to loop locals, reference
  //   lanes are cached out of repeated field loads, and per-iteration
  //   temporaries (tail slices, intermediate buffers, boxed digits) are
  //   gone: the overflow report rides one shared STATIC base plus
  //   `plusAddr` steps, and the message renders in a single pass;
  // * hot methods hold no string-concat or exception-construction sites —
  //   every failure arm (bad carriers, corrupt geometry, malformed tags,
  //   barrier/non-return gates, overruns, bad flags) is outlined into
  //   cold `fail*`/`refuse*` helpers with byte-identical diagnostics, so
  //   outlining changes only code layout, never the accepted/rejected
  //   language.
  //
  // The discipline is 100% general-purpose: no workload, symbol, or
  // constant special-casing, no new flags, and identical bytes/statuses
  // on every path.

  /** Report prefix; ASCII by construction (see {@link #asciiBytes}). */
  private static final byte[] PREFIX = asciiBytes("Stack space overflow: current size ");

  /** Report suffix; ASCII by construction, single trailing LF. */
  private static final byte[] SUFFIX = asciiBytes(" bytes.\n");

  /**
   * Report a stack overflow for the thread named by {@code tid} on fd 2.
   *
   * @param f the running fiber; supplies the program-name prefix from
   *     its scheduler metadata — never the size, which comes from the
   *     target. A null fiber or null scheduler yields the unprefixed line.
   * @param tid the target thread; must be a {@link ThreadId} carrier
   * @throws IllegalStateException (REFUSED, naming {@code tid}) when
   *     {@code tid} is Java null or any other object, or when the
   *     scheduler program name is non-ASCII (strict ASCII message)
   */
  public static void reportOverflow(Fiber f, Object tid) {
    if (!(tid instanceof ThreadId target)) {
      throw refuseBadTid(tid);
    }
    String programName = null;
    if (f != null && f.scheduler != null) {
      programName = f.scheduler.programName;
    }
    byte[] msg = formatMessage(programName, targetStackBytes(target));
    // B3: one shared STATIC base plus `plusAddr` steps — no per-iteration
    // tail slice and no per-write re-wrap (one small Addr per short write,
    // zero on the first, which rides the base itself).
    // See Note [B3 RTS Stack-Ops Inline Budget].
    Addr base = Addr.staticBytes(msg);
    int off = 0;
    int attempts = 0;
    while (off < msg.length) {
      if (attempts > msg.length) {
        // Unreachable: every continuing iteration advances off by at
        // least one. Belt-and-braces bound; best-effort return.
        return;
      }
      attempts++;
      int remaining = msg.length - off;
      long accepted = DeviceWrite.write(2L, base.plus(off), (long) remaining);
      if (accepted <= 0) {
        // Host failure (-1 with errno set) or no-progress (0, only from
        // an empty write, excluded here): drop the remainder.
        // Best-effort like errorBelch: never throw, never exit.
        return;
      }
      off += (int) Math.min(accepted, (long) remaining);
    }
  }

  /**
   * Cold bad-carrier refusal, outlined (See Note [B3 RTS Stack-Ops Inline
   * Budget]): the hot report entry carries no string-concat site.
   */
  private static IllegalStateException refuseBadTid(Object tid) {
    return new IllegalStateException(
        "REFUSED: reportOverflow tid is not a ThreadId carrier: " + tid);
  }

  /**
   * Size-source seam: the reported size for the target thread named by
   * {@code target}. Resolves the target fiber through the carrier's
   * package field (same package; the holder's fiber is never null) and
   * reads the adopted all-chunks counter ({@link
   * Fiber#allocatedStackBytes}). The id number itself is not printed:
   * natively the size comes from the passed TSO's {@code tot_stack_size}.
   */
  private static long targetStackBytes(ThreadId target) {
    Fiber fiber = target.fiber;
    // Check-and-use atomicity (See Note [ThreadId Holder Check/Use
    // Atomicity] in ThreadLabelOps): the authentic-retired verdict and the
    // size read are one short RtsLock section (a volatile-counter load), so
    // a recycle cannot interleave between verdict and read.
    synchronized (RtsLock.LOCK) {
      if (target.isAuthenticRetiredFor(fiber)) {
        // Frozen terminal size (See Note [ThreadId Lifetime Retirement] in
        // ThreadId): never report the replacement generation's stack.
        return target.terminalStackBytes;
      }
      if (target.retired) {
        throw refuseUnauthenticRetired();
      }
      return fiber.allocatedStackBytes();
    }
  }

  /** Cold unauthentic-retired refusal; see {@link #targetStackBytes}. */
  private static IllegalStateException refuseUnauthenticRetired() {
    return new IllegalStateException(
        "StackOverflowReportOps: retired ThreadId# holder is not authentic-retired for its fiber");
  }

  /**
   * The exact report bytes for {@code sizeBytes} with the default-hook
   * program prefix: {@code [<name>: ]Stack space overflow: current size
   * <size> bytes.\n} (ASCII, one LF). A null or empty {@code programName}
   * omits the prefix. Pure: no I/O, no clock, no allocation beyond the
   * returned array. Package-visible for exact unit assertion.
   */
  static byte[] formatMessage(String programName, long sizeBytes) {
    // B3: single-pass render straight into the result — no intermediate
    // prefix buffer and no digit buffer (one shared Long.toString, encoded
    // inline). Byte-identical to the three-copy assembly.
    // See Note [B3 RTS Stack-Ops Inline Budget].
    String digits = Long.toString(sizeBytes);
    int head = programName == null || programName.isEmpty() ? 0 : programName.length() + 2;
    byte[] out = new byte[head + PREFIX.length + digits.length() + SUFFIX.length];
    int at = 0;
    if (head != 0) {
      for (int i = 0; i < programName.length(); i++) {
        char c = programName.charAt(i);
        if (c > 127) {
          throw failNonAscii(c);
        }
        out[at++] = (byte) c;
      }
      out[at++] = (byte) ':';
      out[at++] = (byte) ' ';
    }
    System.arraycopy(PREFIX, 0, out, at, PREFIX.length);
    at += PREFIX.length;
    for (int i = 0; i < digits.length(); i++) {
      out[at++] = (byte) digits.charAt(i);
    }
    System.arraycopy(SUFFIX, 0, out, at, SUFFIX.length);
    return out;
  }

  /**
   * Cold non-ASCII refusal, outlined (See Note [B3 RTS Stack-Ops Inline
   * Budget]): the single-pass render carries no string-concat site.
   */
  private static IllegalStateException failNonAscii(char c) {
    return new IllegalStateException(
        "REFUSED: non-ASCII overflow message char: " + (int) c);
  }

  /**
   * Strict ASCII encoder: no charset API on this path (pure-profile
   * rule). Refuses loudly rather than replacing an unrepresentable
   * char; all call sites pass literals and {@link Long#toString} output.
   */
  private static byte[] asciiBytes(String s) {
    byte[] b = new byte[s.length()];
    for (int i = 0; i < s.length(); i++) {
      char c = s.charAt(i);
      if (c > 127) {
        throw new IllegalStateException(
            "REFUSED: non-ASCII overflow message char: " + (int) c);
      }
      b[i] = (byte) c;
    }
    return b;
  }
}
