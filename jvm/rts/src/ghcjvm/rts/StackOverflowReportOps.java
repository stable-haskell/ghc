// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.util.Arrays;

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
 * <p>Pure-profile safe: bytes leave through the {@code FileChannel} path
 * ({@link DeviceWrite}), with no FFM, no platform selection, and no
 * charset API (the message is ASCII by construction).
 */
public final class StackOverflowReportOps {
  private StackOverflowReportOps() {}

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
      throw new IllegalStateException(
          "REFUSED: reportOverflow tid is not a ThreadId carrier: " + tid);
    }
    String programName = null;
    if (f != null && f.scheduler != null) {
      programName = f.scheduler.programName;
    }
    byte[] msg = formatMessage(programName, targetStackBytes(target));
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
      byte[] tail = Arrays.copyOfRange(msg, off, msg.length);
      long accepted = DeviceWrite.write(2L, Addr.staticBytes(tail), (long) remaining);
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
   * Size-source seam: the reported size for the target thread named by
   * {@code target}. Resolves the target fiber through the carrier's
   * package field (same package; the holder's fiber is never null) and
   * reads the adopted all-chunks counter ({@link
   * Fiber#allocatedStackBytes}). The id number itself is not printed:
   * natively the size comes from the passed TSO's {@code tot_stack_size}.
   */
  private static long targetStackBytes(ThreadId target) {
    Fiber fiber = target.fiber;
    return fiber.allocatedStackBytes();
  }

  /**
   * The exact report bytes for {@code sizeBytes} with the default-hook
   * program prefix: {@code [<name>: ]Stack space overflow: current size
   * <size> bytes.\n} (ASCII, one LF). A null or empty {@code programName}
   * omits the prefix. Pure: no I/O, no clock, no allocation beyond the
   * returned array. Package-visible for exact unit assertion.
   */
  static byte[] formatMessage(String programName, long sizeBytes) {
    byte[] belch =
        programName == null || programName.isEmpty() ? new byte[0] : asciiBytes(programName + ": ");
    byte[] digits = asciiBytes(Long.toString(sizeBytes));
    byte[] out = new byte[belch.length + PREFIX.length + digits.length + SUFFIX.length];
    int at = 0;
    System.arraycopy(belch, 0, out, at, belch.length);
    at += belch.length;
    System.arraycopy(PREFIX, 0, out, at, PREFIX.length);
    at += PREFIX.length;
    System.arraycopy(digits, 0, out, at, digits.length);
    at += digits.length;
    System.arraycopy(SUFFIX, 0, out, at, SUFFIX.length);
    return out;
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
