// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.util.Arrays;
import java.util.concurrent.locks.LockSupport;

/**
 * {@code void->int64} checked-companion checks: the one pinned nullary
 * value shape (zero parameters, {@code int64} result, e.g. upstream
 * {@code ffi018} {@code HsInt64 f(void)}) rides the existing checked
 * value entry with an empty {@code long[]} -- no fake argument and no
 * {@code void} parameter lane. The {@code ccall safe} / Haskell-default
 * door is {@code MallocOps.invokeCheckedCValueSafe}; the synchronous
 * checked value leg is {@code CheckedCompanion.invokeValue}; the legacy
 * unsafe void door ({@code MallocOps.invokeCheckedC}) keeps refusing
 * every non-void result, this shape included.
 *
 * <p>Regression: before this admission the value grammar required
 * 1..10 parameters, so {@code void->int64} faulted synchronously at
 * the boundary ({@code unsupported parameter type 'void'}) and never
 * parked. Positives run against the pinned Nix manifest named by
 * {@code GHC_JVM_TEST_C_INDEX}; the coordinator supplies the
 * provisioned library coordinates as system properties (no fixture
 * identity is hardcoded here):
 *
 * <pre>
 * -Dcheckedcnullaryint64.sha256=&lt;64 lowercase hex&gt;
 * -Dcheckedcnullaryint64.symbol=&lt;C identifier&gt; (a void-&gt;int64 export)
 * -Dcheckedcnullaryint64.expected=&lt;C result as a signed long&gt;
 * </pre>
 *
 * <p>Each case prints one {@code checkedcnullaryint64 <name> PASS|FAIL}
 * line; the run exits nonzero while any case fails.
 */
public final class CheckedCNullaryInt64SafeCheck {
  private CheckedCNullaryInt64SafeCheck() {}

  private static int passed = 0;
  private static int failed = 0;
  private static Scheduler s;

  private interface Case {
    String run();
  }

  public static void main(String[] args) {
    if (args.length != 0) {
      throw new IllegalArgumentException("usage: CheckedCNullaryInt64SafeCheck");
    }
    s = new Scheduler(1);
    try {
      // Boundary refusals (no park, no worker, no manifest, no mutation).
      run("negative.other-nullary-results", CheckedCNullaryInt64SafeCheck::otherNullaryResults);
      run("negative.empty-params-spelling", CheckedCNullaryInt64SafeCheck::emptyParamsSpelling);
      run("negative.void-mixed-param", CheckedCNullaryInt64SafeCheck::voidMixedParam);
      run("negative.fake-arg", CheckedCNullaryInt64SafeCheck::fakeArg);
      run("negative.missing-arg", CheckedCNullaryInt64SafeCheck::missingArg);
      run("negative.null-args", CheckedCNullaryInt64SafeCheck::nullArgs);
      run("negative.bad-sha", CheckedCNullaryInt64SafeCheck::badSha);
      run("negative.bad-symbol", CheckedCNullaryInt64SafeCheck::badSymbol);
      run("negative.spaces", CheckedCNullaryInt64SafeCheck::spaces);
      run("negative.legacy-unsafe-void-door", CheckedCNullaryInt64SafeCheck::legacyUnsafeRefuses);
      // Regression: boundary-valid nullary int64 parks on the safe lane
      // (pre-fix it faulted synchronously at submit).
      run("regression.safe-nullary-int64-parks", CheckedCNullaryInt64SafeCheck::safeParks);
      // Positives through real scheduling and the synchronous value leg.
      run("positive.safe-returns-int64", CheckedCNullaryInt64SafeCheck::safeReturns);
      run("positive.sync-invokeValue-returns", CheckedCNullaryInt64SafeCheck::syncReturns);
    } finally {
      SafeIoOps.detach(s);
      s.shutdown();
    }
    System.out.println(
        "checkedcnullaryint64-cases "
            + (passed + failed)
            + " passed="
            + passed
            + " failed="
            + failed);
    if (failed != 0) {
      System.exit(1);
    }
  }

  private static void run(String name, Case body) {
    try {
      String evidence = body.run();
      passed++;
      System.out.println("checkedcnullaryint64 " + name + " PASS " + evidence);
    } catch (Throwable t) {
      failed++;
      System.out.println("checkedcnullaryint64 " + name + " FAIL " + t);
    }
  }

  // ---- boundary refusals (no park, no worker, no mutation) -------------

  private static final String DUMMY_SHA =
      "0000000000000000000000000000000000000000000000000000000000000000";
  private static final int SENTINEL_ERRNO = 12345;
  private static final String SIG = "void->int64";

  private static String refused(String detail, String sha, String symbol, String sig, long[] args) {
    Fiber f = parkable();
    f.deviceErrno = SENTINEL_ERRNO;
    long[] before = args == null ? null : args.clone();
    int rc = MallocOps.invokeCheckedCValueSafe(f, sha, symbol, sig, args);
    require(rc == Abi.FAULT, detail + ": rc=" + rc + " fault=" + f.faultMessage());
    require(
        f.faultMessage() != null && f.faultMessage().startsWith("REFUSED:"),
        detail + ": fault=" + f.faultMessage());
    require(f.state != FiberState.BLOCKED, detail + ": fiber parked on refusal");
    require(f.deviceErrno == SENTINEL_ERRNO, detail + ": errno cell mutated on refusal");
    require(args == null ? before == null : Arrays.equals(before, args),
        detail + ": caller argument array mutated on refusal");
    synchronized (RtsLock.LOCK) {
      require(SafeIoOps.LANE.requests.isEmpty(), detail + ": lane-linked on refusal");
    }
    return detail + " refused fault=" + f.faultMessage();
  }

  private static String otherNullaryResults() {
    // No other nullary expansion: only exactly void->int64 is admitted.
    String a = refused("void->int8", DUMMY_SHA, "probe_fn", "void->int8", new long[0]);
    String b = refused("void->int32", DUMMY_SHA, "probe_fn", "void->int32", new long[0]);
    String c = refused("void->uint32", DUMMY_SHA, "probe_fn", "void->uint32", new long[0]);
    String d = refused("void->uint64", DUMMY_SHA, "probe_fn", "void->uint64", new long[0]);
    String e = refused("void->void", DUMMY_SHA, "probe_fn", "void->void", new long[0]);
    return a + " | " + b + " | " + c + " | " + d + " | " + e;
  }

  private static String emptyParamsSpelling() {
    return refused("->int64", DUMMY_SHA, "probe_fn", "->int64", new long[0]);
  }

  private static String voidMixedParam() {
    return refused("void,int64", DUMMY_SHA, "probe_fn", "void,int64->int64", new long[] {1, 2});
  }

  private static String fakeArg() {
    // A real nullary call carries an EMPTY array; a filler argument refuses.
    return refused("void->int64+arg", DUMMY_SHA, "probe_fn", SIG, new long[] {0L});
  }

  private static String missingArg() {
    // The nonempty shape still requires its argument: no zero-fill.
    return refused("int64->int64-empty", DUMMY_SHA, "probe_fn", "int64->int64", new long[0]);
  }

  private static String nullArgs() {
    return refused("null-args", DUMMY_SHA, "probe_fn", SIG, null);
  }

  private static String badSha() {
    String upper =
        refused(
            "sha-upper",
            DUMMY_SHA.toUpperCase(java.util.Locale.ROOT).replace('0', 'A'),
            "probe_fn",
            SIG,
            new long[0]);
    String shortSha = refused("sha-short", "abc", "probe_fn", SIG, new long[0]);
    return upper + " | " + shortSha;
  }

  private static String badSymbol() {
    String digit = refused("symbol-digit", DUMMY_SHA, "9probe", SIG, new long[0]);
    String dash = refused("symbol-dash", DUMMY_SHA, "probe-fn", SIG, new long[0]);
    return digit + " | " + dash;
  }

  private static String spaces() {
    String a = refused("space-before-arrow", DUMMY_SHA, "probe_fn", "void ->int64", new long[0]);
    String b = refused("space-after-arrow", DUMMY_SHA, "probe_fn", "void-> int64", new long[0]);
    return a + " | " + b;
  }

  /** The legacy unsafe (synchronous void) door still refuses value results. */
  private static String legacyUnsafeRefuses() {
    try {
      MallocOps.invokeCheckedC(DUMMY_SHA, "probe_fn", SIG, new long[0]);
    } catch (IllegalStateException e) {
      require(
          e.getMessage() != null && e.getMessage().startsWith("REFUSED:"),
          "legacy-unsafe: message=" + e.getMessage());
      return "legacy-unsafe refused=" + e.getMessage();
    }
    throw new AssertionError("legacy-unsafe: unexpectedly accepted void->int64");
  }

  // ---- regression + positives ------------------------------------------------

  /**
   * Regression: with a dummy digest no manifest library is selected, so
   * a boundary-valid call parks and the worker refusal faults the fiber.
   * Pre-fix this shape faulted synchronously at submit and never parked.
   */
  private static String safeParks() {
    Fiber f = parkable();
    f.deviceErrno = SENTINEL_ERRNO;
    int rc = MallocOps.invokeCheckedCValueSafe(f, DUMMY_SHA, "probe_fn", SIG, new long[0]);
    require(
        rc == Abi.BLOCK && f.state == FiberState.BLOCKED && f.blockedOn == SafeIoOps.LANE,
        "safe-nullary-int64: rc=" + rc + " state=" + f.state + " fault=" + f.faultMessage());
    driveToSettled(f, "safe-nullary-int64");
    require(
        f.faultMessage() != null
            && f.faultMessage().contains("worker native job failed")
            && f.faultMessage().contains("REFUSED"),
        "safe-nullary-int64: fault=" + f.faultMessage());
    require(f.deviceErrno == SENTINEL_ERRNO, "safe-nullary-int64: errno cell mutated");
    return "boundary-valid parked, worker refused dummy digest fault=" + f.faultMessage();
  }

  private static String safeReturns() {
    long expected = parseLong(prop("checkedcnullaryint64.expected"));
    Fiber f = parkable();
    f.deviceErrno = SENTINEL_ERRNO;
    int rc =
        MallocOps.invokeCheckedCValueSafe(
            f, prop("checkedcnullaryint64.sha256"), prop("checkedcnullaryint64.symbol"),
            SIG, new long[0]);
    require(
        rc == Abi.BLOCK && f.state == FiberState.BLOCKED && f.blockedOn == SafeIoOps.LANE,
        "safe-int64: rc=" + rc + " state=" + f.state + " fault=" + f.faultMessage());
    driveToSettled(f, "safe-int64");
    require(f.faultMessage() == null, "safe-int64: fiber faulted: " + f.faultMessage());
    require(
        f.readHandoffWord0() == expected,
        "safe-int64: w0=" + f.readHandoffWord0() + " expected=" + expected);
    require(f.deviceErrno == SENTINEL_ERRNO, "safe-int64: errno cell not preserved");
    return "safe-int64 w0=" + expected + " errnoPreserved=" + SENTINEL_ERRNO;
  }

  /** The synchronous checked value leg runs the real pinned export. */
  private static String syncReturns() {
    long expected = parseLong(prop("checkedcnullaryint64.expected"));
    long actual =
        CheckedCompanion.invokeValue(
            prop("checkedcnullaryint64.sha256"),
            prop("checkedcnullaryint64.symbol"),
            SIG,
            new long[0]);
    require(actual == expected, "sync-int64: actual=" + actual + " expected=" + expected);
    return "sync-int64 returned=" + actual;
  }

  // ---- plumbing ---------------------------------------------------------------

  private static void driveToSettled(Fiber f, String label) {
    long deadline = System.nanoTime() + 10_000_000_000L;
    while (f.state == FiberState.BLOCKED) {
      require(System.nanoTime() - deadline < 0, label + ": scheduler never applied");
      s.caps.get(0).drainInbox();
      if (f.state == FiberState.BLOCKED) {
        LockSupport.parkNanos(5_000_000L);
      }
    }
    SafeIoOps.detach(s);
    synchronized (RtsLock.LOCK) {
      s.caps.get(0).inbox.removeIf(m -> m instanceof MessageSafeIoComplete);
    }
  }

  private static Fiber parkable() {
    Fiber f = s.newFiber(0);
    f.next = ContinueResume.frame();
    return f;
  }

  private static String prop(String name) {
    String v = System.getProperty(name);
    require(v != null && !v.isEmpty(), "missing system property -D" + name);
    return v;
  }

  private static long parseLong(String v) {
    try {
      return Long.parseLong(v);
    } catch (NumberFormatException e) {
      throw new AssertionError("not a signed long: " + v, e);
    }
  }

  private static void require(boolean condition, String message) {
    if (!condition) {
      throw new AssertionError(message);
    }
  }
}
