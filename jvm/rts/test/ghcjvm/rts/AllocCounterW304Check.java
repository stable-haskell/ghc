// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.nio.charset.StandardCharsets;
import java.util.Arrays;

/**
 * W304 triad for allocation counters, limits, and overflow reporting.
 *
 * <p>Regression: the limit-breach boundary had no owned predicate (the raw
 * {@code allocCounter < 0} shape inline in {@code Dispatcher} misreads a
 * nursery-buffered fiber whose raw counter is still positive while its
 * logical counter {@code get() - offset} is negative); stale docs in {@link
 * AllocationCharge}/{@link AllocationCounterOps} still claimed limits were
 * refused outright although {@code Dispatcher} delivers {@code
 * AllocationLimitExceeded} at safe points after flushing.
 *
 * <p>Positive (+): boundary table (0 not breached, -1/MIN breached when
 * enabled, wrap via negative charge), buffered-only-negative breached,
 * cross-entry read consistency, heap/stack report bytes exact (incl.
 * {@code Long.MIN_VALUE} size).
 *
 * <p>Negative (-): disabled limit never breaches even at MIN, null fiber
 * never breaches, non-ASCII stack-report prefix refuses with {@link
 * IllegalStateException} (never JVM {@code StackOverflowError},
 * INV-STACK-005), bad stack-report carriers refuse.
 *
 * <p>Run: {@code timeout 300 java -Xmx1g -Xverify:all
 * --enable-native-access=ALL-UNNAMED -cp <rts>:<rts-test>
 * ghcjvm.rts.AllocCounterW304Check}.
 */
public final class AllocCounterW304Check {
  private AllocCounterW304Check() {}

  private static int checks;
  private static int failures;

  private static void check(String name, boolean ok, String detail) {
    checks++;
    System.out.println((ok ? "ok " : "FAIL ") + name + (ok ? "" : ": " + detail));
    if (!ok) {
      failures++;
    }
  }

  private static Fiber fiber() {
    return new Fiber(1000, 1000, false);
  }

  private static boolean breached(Fiber f) {
    return AllocationCounterOps.allocLimitBreached(f);
  }

  /** Regression: buffered-only-negative logical counter must breach. */
  private static void regressionBufferedBoundary() {
    Fiber f = fiber();
    AllocationCounterOps.setCurrent(f, 10L);
    AllocationCounterOps.enterNurseryBuffering(f);
    AllocationCounterOps.chargeCurrent(f, 20L);
    long raw = f.allocCounter.get();
    check("reg-buffered-raw-positive", raw == 10L, "raw=" + raw);
    check("reg-buffered-logical-negative", AllocationCounterOps.readCurrent(f) == -10L,
        "logical=" + AllocationCounterOps.readCurrent(f));
    f.allocLimitEnabled = true;
    check("reg-buffered-only-negative-breached", breached(f), "breached=false");
    f.allocLimitEnabled = false;
    check("reg-buffered-disabled-not-breached", !breached(f), "breached=true");
    AllocationCounterOps.exitNurseryBuffering(f);
    check("reg-after-exit-bill-preserved", AllocationCounterOps.readCurrent(f) == -10L,
        "logical=" + AllocationCounterOps.readCurrent(f));
  }

  /** Positive: exact boundary table under an enabled limit. */
  private static void positiveBoundary() {
    Fiber f = fiber();
    f.allocLimitEnabled = true;
    AllocationCounterOps.setCurrent(f, 0L);
    check("pos-zero-not-breached", !breached(f), "breached=true");
    AllocationCounterOps.chargeCurrent(f, 1L);
    check("pos-minus1-breached", breached(f) && AllocationCounterOps.readCurrent(f) == -1L,
        "logical=" + AllocationCounterOps.readCurrent(f));
    AllocationCounterOps.setCurrent(f, Long.MAX_VALUE);
    check("pos-max-not-breached", !breached(f), "breached=true");
    // Negative charge adds (wrap): MAX + 1 == MIN, breached.
    AllocationCounterOps.chargeCurrent(f, -1L);
    check("pos-wrap-to-min-breached",
        breached(f) && AllocationCounterOps.readCurrent(f) == Long.MIN_VALUE,
        "logical=" + AllocationCounterOps.readCurrent(f));
    AllocationCounterOps.setCurrent(f, Long.MIN_VALUE);
    check("pos-min-breached", breached(f), "breached=false");
    // allocLimit1 shape: set 10KiB, enable, small charges stay unbreached.
    AllocationCounterOps.setCurrent(f, 10L * 1024L);
    AllocationCounterOps.chargeCurrent(f, 1024L);
    check("pos-alloclimit1-shape", !breached(f)
        && AllocationCounterOps.readCurrent(f) == 9L * 1024L,
        "logical=" + AllocationCounterOps.readCurrent(f));
    check("pos-isLimitEnabled-agrees", AllocationCounterOps.isLimitEnabled(f), "false");
  }

  /** Positive: heap/stack report bytes exact, incl. MIN_VALUE size. */
  private static void positiveReportBytes() {
    byte[] heapWant = "Out of memory\n\n".getBytes(StandardCharsets.US_ASCII);
    check("pos-heap-bytes", Arrays.equals(HeapOverflowReportOps.reportBytes(null), heapWant),
        "mismatch");
    check("pos-heap-prefixed",
        new String(HeapOverflowReportOps.reportBytes("prog"), StandardCharsets.UTF_8)
            .equals("prog: Out of memory\n\n"), "mismatch");
    byte[] mutated = HeapOverflowReportOps.reportBytes(null);
    mutated[0] = (byte) 'X';
    check("pos-heap-clone-isolation", HeapOverflowReportOps.reportBytes(null)[0] == (byte) 'O',
        "shared BODY mutated");
    String stackWant = "Stack space overflow: current size -9223372036854775808 bytes.\n";
    byte[] got = StackOverflowReportOps.formatMessage(null, Long.MIN_VALUE);
    check("pos-stack-min-size",
        new String(got, StandardCharsets.US_ASCII).equals(stackWant),
        "got=" + new String(got, StandardCharsets.US_ASCII));
  }

  /** Negative: disabled/null never breach; report refusals stay Java-clean. */
  private static void negativeLegs() {
    Fiber f = fiber();
    AllocationCounterOps.setCurrent(f, Long.MIN_VALUE);
    check("neg-disabled-min-not-breached", !breached(f), "breached=true");
    check("neg-null-not-breached", !breached(null), "breached=true");
    check("neg-null-isLimitEnabled", !AllocationCounterOps.isLimitEnabled(null), "true");
    try {
      StackOverflowReportOps.formatMessage("café", 512L);
      check("neg-nonascii-refuses", false, "no refusal");
    } catch (StackOverflowError e) {
      check("neg-nonascii-refuses", false, "JVM StackOverflowError leaked");
    } catch (IllegalStateException e) {
      check("neg-nonascii-refuses",
          String.valueOf(e.getMessage()).contains("REFUSED"), "msg=" + e.getMessage());
    }
    try {
      StackOverflowReportOps.reportOverflow(f, "ThreadId 1");
      check("neg-bad-tid-refuses", false, "no refusal");
    } catch (StackOverflowError e) {
      check("neg-bad-tid-refuses", false, "JVM StackOverflowError leaked");
    } catch (IllegalStateException e) {
      check("neg-bad-tid-refuses",
          String.valueOf(e.getMessage()).contains("REFUSED"), "msg=" + e.getMessage());
    }
  }

  public static void main(String[] args) {
    regressionBufferedBoundary();
    positiveBoundary();
    positiveReportBytes();
    negativeLegs();
    System.out.println("alloc-counter-w304-checks " + checks + " failures " + failures);
    if (failures != 0) {
      System.exit(1);
    }
  }
}
