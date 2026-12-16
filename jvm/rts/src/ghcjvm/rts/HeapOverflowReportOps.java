// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.nio.charset.StandardCharsets;

/**
 * Heap-overflow (out-of-heap) report leg (Goal 0028, production-link blocker).
 *
 * <p>Frozen API: {@link #reportOverflow(Fiber)}. The Haskell caller exits 251;
 * this leg only emits the report bytes and returns. It never throws, never
 * exits, and never flushes: every failure below is best-effort and silent.
 *
 * <p>Native shape (pinned GHC RTS): {@code reportHeapOverflow()} calls
 * {@code outOfHeapHook(0, maxHeapSize*BLOCK_SIZE)}
 * ({@code rts/RtsUtils.c:204-209}), and the default {@code maxHeapSize} is 0
 * ({@code rts/RtsFlags.c:162}). The JVM has no guest max-heap setting, so
 * {@code heap_size == 0} by construction: this leg is ALWAYS the
 * default-native (no {@code -M}) branch. The host JVM {@code -Xmx} is host
 * configuration, not the guest {@code maxHeapSize}; this leg never consults
 * it (pinned by the two-{@code -Xmx} probe in
 * {@code HeapOverflowReportCheck}, which asserts identical bodies).
 *
 * <p>Emitted bytes: {@code [<name>: ]Out of memory\n\n}. The body is the
 * {@code vfprintf} text {@code "Out of memory\n"}
 * ({@code rts/OutOfHeap.c:30}) plus the single LF the default
 * {@code rtsErrorMsgFn} appends ({@code rts/RtsMessages.c:203-233}); the
 * trailing blank line is native behavior and is reproduced exactly. The
 * optional prefix is the scheduler program name
 * ({@code f.scheduler.programName}, volatile, set by {@code Main} after
 * link): null or empty omits it, otherwise the bytes are {@code <name>}
 * encoded in UTF-8 (target-defined; ASCII names are byte-equal to native)
 * followed by {@code ": "}.
 *
 * <p>Emission goes to file descriptor 2 through
 * {@link DeviceWrite#write(long, Object, long)} over a STATIC {@link Addr},
 * in a bounded full-write loop (at most {@code len + 1} iterations: every
 * iteration either advances at least one byte or stops). A host shortfall
 * ({@code -1}, {@code 0}, or a host exception) ends the loop silently.
 */
public final class HeapOverflowReportOps {
  private HeapOverflowReportOps() {}

  /**
   * Report body: {@code Out of memory\n\n} as explicit bytes (no charset
   * lookup; ASCII by construction).
   */
  private static final byte[] BODY = new byte[] {
      (byte) 'O', (byte) 'u', (byte) 't', (byte) ' ',
      (byte) 'o', (byte) 'f', (byte) ' ',
      (byte) 'm', (byte) 'e', (byte) 'm', (byte) 'o',
      (byte) 'r', (byte) 'y', (byte) '\n', (byte) '\n',
  };

  /**
   * Pure report bytes for {@code programName}: the bare body when
   * {@code programName} is null or empty, else {@code <name>: } (UTF-8,
   * target-defined) followed by the body. Returns a fresh array on every
   * call. This is the exact unit-assertion seam.
   */
  public static byte[] reportBytes(String programName) {
    if (programName == null || programName.isEmpty()) {
      return BODY.clone();
    }
    byte[] name = programName.getBytes(StandardCharsets.UTF_8);
    byte[] out = new byte[name.length + 2 + BODY.length];
    System.arraycopy(name, 0, out, 0, name.length);
    out[name.length] = (byte) ':';
    out[name.length + 1] = (byte) ' ';
    System.arraycopy(BODY, 0, out, name.length + 2, BODY.length);
    return out;
  }

  /**
   * Emit the heap-overflow report for the overflowing fiber's scheduler
   * program name ({@code f.scheduler.programName}; a null fiber, a null
   * scheduler, or a null/empty name reports the bare body). Always the
   * {@code heap_size == 0} branch; never consults the host {@code -Xmx}.
   * Returns to the caller in all cases.
   */
  public static void reportOverflow(Fiber f) {
    String name = null;
    try {
      Scheduler s = f == null ? null : f.scheduler;
      name = s == null ? null : s.programName;
    } catch (Throwable ignored) {
      // A scheduler read that cannot complete still reports the bare body.
      name = null;
    }
    final byte[] bytes;
    try {
      bytes = reportBytes(name);
    } catch (Throwable ignored) {
      return;
    }
    try {
      Addr base = Addr.staticBytes(bytes);
      long off = 0L;
      for (int i = 0; i <= bytes.length && off < bytes.length; i++) {
        long n = DeviceWrite.write(2, base.plus(off), (long) bytes.length - off);
        if (n <= 0L) {
          // Best-effort: the host took nothing (-1) or reported an empty
          // write (0, impossible for count > 0); stop silently.
          break;
        }
        // Clamp to the remaining count (parity with
        // {@code StackOverflowReportOps}): a host reporting more than
        // requested must not overshoot {@code off} past the buffer.
        off += Math.min(n, (long) bytes.length - off);
      }
    } catch (Throwable ignored) {
      // Best-effort: the report must never throw, exit, or flush.
    }
  }
}
