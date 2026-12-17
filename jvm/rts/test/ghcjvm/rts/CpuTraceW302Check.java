// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.math.BigInteger;
import java.nio.charset.StandardCharsets;
import java.time.Duration;
import java.util.ArrayList;
import java.util.Arrays;
import java.util.List;

/**
 * Wave-302 triad for traceEvent/traceBinaryEvent/CPUTime001
 * (upstream testsuite rts/traceEvent.hs, rts/traceBinaryEvent.hs,
 * base CPUTime001.hs).
 *
 * <p>Regression: (a) a zero-length binary emit faulted on a null/PURE
 * address although a zero-byte copy never dereferences it (native
 * parity, and the sink's own documented empty-copy rule);
 * (b) {@code cpuTimePicos} wrapped negative past
 * {@code Long.MAX_VALUE/1000} ns and an overflowing
 * {@code Duration.toNanos()} demoted the reading to the fallback
 * tier; (c) that fallback measured the <em>current thread</em>, not
 * process CPU time, so thread switches between a start/end pair
 * corrupted {@code getCPUTime} differences (CPUTime001 inversion).
 * Positive: {@code "%s"}-family payloads post verbatim (#3874),
 * {@code maxSize+1} string/binary payloads reject without crashing,
 * cap-exact payloads post whole, CPU picos are monotonic across
 * threads and advance under load, precision is
 * {@code round-half-even(1e12/clk_tck)}. Negative: nonzero-length
 * emits on null/PURE addresses still refuse, negative/oversize
 * binary lengths reject with no event.
 */
public final class CpuTraceW302Check {
  private CpuTraceW302Check() {}

  private static final List<String> FAILURES = new ArrayList<>();
  private static int passed;

  private static void check(String name, boolean ok, String detail) {
    System.out.println((ok ? "ok " : "FAIL ") + name + (ok ? "" : ": " + detail));
    if (ok) {
      passed++;
    } else {
      FAILURES.add(name);
    }
  }

  private static Fiber fiber() {
    Fiber f = new Fiber(1000, 1 << 20, true);
    f.capId = 0;
    return f;
  }

  private static Addr stat(String s) {
    return Addr.staticBytes(s.getBytes(StandardCharsets.UTF_8));
  }

  private static boolean refused(Runnable r) {
    try {
      r.run();
      return false;
    } catch (IllegalStateException e) {
      return e.getMessage() != null && e.getMessage().startsWith("REFUSED");
    }
  }

  public static void main(String[] args) throws Exception {
    regressionLegs();
    positiveTraceLegs();
    negativeLegs();
    cpuLegs();
    clockLegs();
    TraceSink.resetForTest();
    if (!FAILURES.isEmpty()) {
      System.out.println("failed: " + FAILURES);
      System.exit(1);
    }
    System.out.println("CpuTraceW302Check: " + passed + " checks passed");
  }

  private static void regressionLegs() {
    // (a) Zero-length binary: no Addr contact, posts empty.
    TraceSink.resetForTest();
    TraceSink.setEnabled(true);
    TraceSink.traceBinaryEvent(fiber(), Addr.pure(7), 0);
    TraceSink.traceBinaryEvent(fiber(), null, 0);
    List<TraceSink.Event> got = TraceSink.drain();
    check("reg-binary-zero-no-contact", got.size() == 2
        && got.get(0).kind() == TraceSink.Kind.BINARY && got.get(0).bytes().length == 0
        && got.get(1).bytes().length == 0, got.toString());
    check("reg-binary-zero-no-reject", TraceSink.rejectedOversize() == 0,
        "rejects=" + TraceSink.rejectedOversize());

    // (b) Picosecond conversion saturates, never wraps negative.
    check("reg-picos-saturates-max",
        CpuTimeOps.nanosToPicos(Long.MAX_VALUE) == Long.MAX_VALUE,
        "got=" + CpuTimeOps.nanosToPicos(Long.MAX_VALUE));
    check("reg-picos-saturates-boundary",
        CpuTimeOps.nanosToPicos(Long.MAX_VALUE / 1000L + 1L) == Long.MAX_VALUE
            && CpuTimeOps.nanosToPicos(Long.MAX_VALUE / 1000L)
                == (Long.MAX_VALUE / 1000L) * 1000L,
        "boundary wrapped");
    check("reg-picos-sentinel", CpuTimeOps.nanosToPicos(-1L) == -1L
        && CpuTimeOps.nanosToPicos(5L) == 5000L, "sentinel/scale");
    check("reg-duration-saturates",
        CpuTimeOps.durationToNanosSaturating(Duration.ofSeconds(Long.MAX_VALUE))
            == Long.MAX_VALUE
            && CpuTimeOps.durationToNanosSaturating(Duration.ofSeconds(2L, 5L)) == 2_000_000_005L
            && CpuTimeOps.durationToNanosSaturating(Duration.ofSeconds(-1L)) == -1L,
        "duration saturation");
    TraceSink.resetForTest();
  }

  private static void positiveTraceLegs() {
    TraceSink.resetForTest();
    TraceSink.setEnabled(true);
    Fiber f = fiber();
    // traceEvent.hs: "%s" must post verbatim, never printf-interpreted (#3874).
    TraceSink.traceEvent(f, stat("testing"));
    TraceSink.traceEvent(f, stat("%s"));
    TraceSink.traceEvent(f, stat("%n%x%% %!"));
    // traceBinaryEvent.hs: plain payload and embedded zeros post whole.
    TraceSink.traceBinaryEvent(f, stat("0123456789"), 10);
    TraceSink.traceBinaryEvent(f, Addr.staticBytes(new byte[10]), 10);
    List<TraceSink.Event> got = TraceSink.drain();
    boolean verbatim = got.size() == 5
        && Arrays.equals(got.get(1).bytes(), "%s".getBytes(StandardCharsets.UTF_8))
        && Arrays.equals(got.get(2).bytes(), "%n%x%% %!".getBytes(StandardCharsets.UTF_8))
        && Arrays.equals(got.get(4).bytes(), new byte[10]);
    check("pos-format-verbatim", verbatim, got.toString());

    // traceEvent.hs / traceBinaryEvent.hs: maxSize+1 payloads reject, no crash.
    byte[] bigA = new byte[65536];
    Arrays.fill(bigA, (byte) 'A');
    TraceSink.traceEvent(f, Addr.staticBytes(bigA));
    TraceSink.traceBinaryEvent(f, Addr.staticBytes(new byte[65536]), 65536L);
    check("pos-oversize-no-event-crash-free", TraceSink.drain().isEmpty(), "event leaked");
    check("pos-oversize-rejects", TraceSink.rejectedOversize() == 2,
        "rejects=" + TraceSink.rejectedOversize());

    // Cap-exact string (65535 bytes + virtual terminator) posts whole.
    byte[] capExact = new byte[65535];
    Arrays.fill(capExact, (byte) 'e');
    TraceSink.traceEvent(f, Addr.staticBytes(capExact));
    List<TraceSink.Event> cap = TraceSink.drain();
    check("pos-string-cap-exact", cap.size() == 1 && cap.get(0).bytes().length == 65535
        && cap.get(0).bytes()[65534] == 'e', cap.toString());
    TraceSink.resetForTest();
  }

  private static void negativeLegs() {
    TraceSink.resetForTest();
    TraceSink.setEnabled(true);
    Fiber f = fiber();
    check("neg-binary-null-len3-refused",
        refused(() -> TraceSink.traceBinaryEvent(f, null, 3)), "silent/no refusal");
    check("neg-binary-pure-len3-refused",
        refused(() -> TraceSink.traceBinaryEvent(f, Addr.pure(7), 3)), "silent/no refusal");
    check("neg-event-pure-refused",
        refused(() -> TraceSink.traceEvent(f, Addr.pure(7))), "silent/no refusal");
    // Out-of-range binary lengths reject (no event, no Addr contact) even on null.
    TraceSink.traceBinaryEvent(f, null, -1L);
    TraceSink.traceBinaryEvent(f, null, Long.MIN_VALUE);
    check("neg-binary-negative-rejects", TraceSink.drain().isEmpty()
        && TraceSink.rejectedOversize() == 2, "rejects=" + TraceSink.rejectedOversize());
    // Disabled sink: zero-length binary on null stays silent.
    TraceSink.resetForTest();
    TraceSink.traceBinaryEvent(f, null, 0);
    check("neg-disabled-zero-silent", TraceSink.drain().isEmpty(), "event leaked");
    TraceSink.resetForTest();
  }

  private static void cpuLegs() throws Exception {
    // CPUTime001 shape: start/end differences from a monotonic process clock.
    long p0 = CpuTimeOps.cpuTimePicos();
    long x = 0;
    for (long i = 0; i < 20_000_000L; i++) {
      x += i * 31L;
    }
    long p1 = CpuTimeOps.cpuTimePicos();
    check("pos-cpu-monotonic-advance", p0 >= 0 && p1 >= p0 && x > 0,
        "p0=" + p0 + " p1=" + p1);
    // Cross-thread monotonicity (the clamp must hide source switches).
    long[] other = new long[1];
    Thread t = new Thread(() -> other[0] = CpuTimeOps.cpuTimePicos());
    t.start();
    t.join();
    check("pos-cpu-cross-thread-monotonic", other[0] >= p0,
        "other=" + other[0] + " p0=" + p0);
    // Fallback tier is process-wide too: sum over all threads >= 0.
    check("pos-thread-sum-nonnegative", CpuTimeOps.sumThreadCpuNanos() >= 0, "sum<0");
    // Precision: half-even(1e12 / clk_tck), computed independently here.
    long ticks = CpuTimeOps.clockTicks();
    long precision = CpuTimeOps.cpuTimePrecisionPicos();
    BigInteger num = BigInteger.valueOf(1_000_000_000_000L);
    BigInteger den = BigInteger.valueOf(ticks);
    BigInteger[] qr = num.divideAndRemainder(den);
    BigInteger expected = qr[0];
    int cmp = qr[1].shiftLeft(1).compareTo(den);
    if (cmp > 0 || (cmp == 0 && qr[0].testBit(0))) {
      expected = expected.add(BigInteger.ONE);
    }
    check("pos-precision-half-even", ticks > 0
        && precision == expected.longValueExact(),
        "ticks=" + ticks + " precision=" + precision + " expected=" + expected);
  }

  private static void clockLegs() {
    try (NativeSegment seg = new NativeSegment(64)) {
      Addr base = seg.addr(0);
      int rcT = TimeClockOps.clockGettime(TimeClockOps.hsClockRealtime(), base);
      long sec = seg.getLong(0);
      long nsec = seg.getLong(8);
      check("pos-clockgettime-realtime", rcT == 0 && sec > 0 && nsec >= 0
          && nsec < 1_000_000_000L, "rc=" + rcT + " sec=" + sec + " nsec=" + nsec);
      int rcR = TimeClockOps.clockGetres(TimeClockOps.hsClockRealtime(), base);
      check("pos-clockgetres-realtime", rcR == 0 && seg.getLong(0) >= 0
          && seg.getLong(8) >= 0, "rc=" + rcR);
      check("pos-clocks-per-sec", PosixTimesOps.clocksPerSecond() == 1_000_000L,
          "cps=" + PosixTimesOps.clocksPerSecond());
    }
    check("neg-clockgettime-null-refused",
        refused(() -> TimeClockOps.clockGettime(0, null)), "silent/no refusal");
  }
}
