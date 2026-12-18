// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.util.Arrays;
import java.util.concurrent.locks.LockSupport;

/**
 * {@code MallocOps.invokeCheckedCNullaryVoidSafe} scheduling checks: the
 * default-safe ({@code ccall safe}) canonical nullary {@code void->void}
 * checked-C door rides the safe-io lane, the C call runs on a worker
 * through real scheduler apply, and the caller's device-errno cell is
 * preserved exactly (the job returns {@code 0}, never {@code -1}, so no
 * completion errno is ever written).
 *
 * <p>Regression: before this door, a {@code void->void} checked call
 * under {@code safe} had no legal route (the synchronous void door is
 * {@code unsafe} only). Boundary refusals are deterministic {@code
 * FAULT} returns before any park or worker leg and mutate nothing. The
 * positive cases use the pinned Nix manifest named by {@code
 * GHC_JVM_TEST_C_INDEX}; the coordinator supplies the provisioned
 * library coordinates as system properties (no fixture identity is
 * hardcoded here):
 *
 * <pre>
 * -Dcheckedcnullary.sha256=&lt;64 lowercase hex&gt;
 * -Dcheckedcnullary.symbol=&lt;C identifier&gt;   (a void-&gt;void export)
 * -Dcheckedcnullary.signature=void-&gt;void
 * </pre>
 *
 * <p>Each case prints one {@code checkedcnullary-safe <name> PASS|FAIL}
 * line; the run exits nonzero while any case fails.
 */
public final class CheckedCNullaryVoidSafeCheck {
  private CheckedCNullaryVoidSafeCheck() {}

  private static int passed = 0;
  private static int failed = 0;
  private static Scheduler s;

  private interface Case {
    String run();
  }

  public static void main(String[] args) {
    if (args.length != 0) {
      throw new IllegalArgumentException("usage: CheckedCNullaryVoidSafeCheck");
    }
    s = new Scheduler(1);
    try {
      // Boundary refusals (no park, no worker, no manifest, no mutation).
      run("negative.nonnullary-void-grammar", CheckedCNullaryVoidSafeCheck::nonnullaryVoid);
      run("negative.value-shape", CheckedCNullaryVoidSafeCheck::valueShape);
      run("negative.empty-params", CheckedCNullaryVoidSafeCheck::emptyParams);
      run("negative.nullary-with-arg", CheckedCNullaryVoidSafeCheck::nullaryWithArg);
      run("negative.null-args", CheckedCNullaryVoidSafeCheck::nullArgs);
      run("negative.bad-sha", CheckedCNullaryVoidSafeCheck::badSha);
      run("negative.bad-symbol", CheckedCNullaryVoidSafeCheck::badSymbol);
      run("negative.spaces", CheckedCNullaryVoidSafeCheck::spaces);
      // Positives through real fiber scheduling (worker + owner apply),
      // plus the unchanged synchronous unsafe door on the same export.
      run("regression.safe-nullary-parks", CheckedCNullaryVoidSafeCheck::safeNullaryParks);
      run("positive.sync-unsafe-unchanged", CheckedCNullaryVoidSafeCheck::syncUnsafeUnchanged);
      run("negative.sync-bad-sha-refuses", CheckedCNullaryVoidSafeCheck::syncBadSha);
      run("negative.worker-refusal-faults", CheckedCNullaryVoidSafeCheck::workerRefusalFaults);
    } finally {
      SafeIoOps.detach(s);
      s.shutdown();
    }
    System.out.println(
        "checkedcnullary-safe-cases " + (passed + failed) + " passed=" + passed + " failed=" + failed);
    if (failed != 0) {
      System.exit(1);
    }
  }

  private static void run(String name, Case body) {
    try {
      String evidence = body.run();
      passed++;
      System.out.println("checkedcnullary-safe " + name + " PASS " + evidence);
    } catch (Throwable t) {
      failed++;
      System.out.println("checkedcnullary-safe " + name + " FAIL " + t);
    }
  }

  // ---- boundary refusals (no park, no worker, no mutation) -------------

  private static final String DUMMY_SHA =
      "0000000000000000000000000000000000000000000000000000000000000000";
  private static final int SENTINEL_ERRNO = 12345;

  private static String refused(String detail, String sha, String symbol, String sig, long[] args) {
    Fiber f = parkable();
    f.deviceErrno = SENTINEL_ERRNO;
    long[] before = args == null ? null : args.clone();
    int rc = MallocOps.invokeCheckedCNullaryVoidSafe(f, sha, symbol, sig, args);
    require(rc == Abi.FAULT, detail + ": rc=" + rc + " fault=" + f.faultMessage());
    require(f.faultMessage() != null && f.faultMessage().startsWith("REFUSED:"),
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

  private static String nonnullaryVoid() {
    // The wider synchronous void grammar must never enter the safe door.
    return refused("int8->void", DUMMY_SHA, "probe_fn", "int8->void", new long[] {1});
  }

  private static String valueShape() {
    return refused("int8->int8", DUMMY_SHA, "probe_fn", "int8->int8", new long[] {1});
  }

  private static String emptyParams() {
    return refused("->void", DUMMY_SHA, "probe_fn", "->void", new long[0]);
  }

  private static String nullaryWithArg() {
    return refused("void->void+arg", DUMMY_SHA, "probe_fn", "void->void", new long[] {7});
  }

  private static String nullArgs() {
    return refused("null-args", DUMMY_SHA, "probe_fn", "void->void", null);
  }

  private static String badSha() {
    String upper = refused("sha-upper", DUMMY_SHA.toUpperCase(java.util.Locale.ROOT).replace('0', 'A'),
        "probe_fn", "void->void", new long[0]);
    String shortSha = refused("sha-short", "abc", "probe_fn", "void->void", new long[0]);
    return upper + " | " + shortSha;
  }

  private static String badSymbol() {
    String digit = refused("symbol-digit", DUMMY_SHA, "9probe", "void->void", new long[0]);
    String dash = refused("symbol-dash", DUMMY_SHA, "probe-fn", "void->void", new long[0]);
    return digit + " | " + dash;
  }

  private static String spaces() {
    return refused("spaces", DUMMY_SHA, "probe_fn", "void ->void", new long[0]);
  }

  // ---- positives through real fiber scheduling ---------------------------

  private static String safeNullaryParks() {
    String sha = prop("checkedcnullary.sha256");
    String symbol = prop("checkedcnullary.symbol");
    String signature = prop("checkedcnullary.signature");
    require(signature.equals("void->void"), "signature prop must be void->void: " + signature);
    Fiber f = parkable();
    f.deviceErrno = SENTINEL_ERRNO;
    int rc = MallocOps.invokeCheckedCNullaryVoidSafe(f, sha, symbol, signature, new long[0]);
    require(rc == Abi.BLOCK && f.state == FiberState.BLOCKED && f.blockedOn == SafeIoOps.LANE,
        "safe-nullary: rc=" + rc + " state=" + f.state + " fault=" + f.faultMessage());
    long deadline = System.nanoTime() + 10_000_000_000L;
    while (f.state == FiberState.BLOCKED) {
      require(System.nanoTime() - deadline < 0,
          "safe-nullary: scheduler never applied, state=" + f.state);
      s.caps.get(0).drainInbox();
      if (f.state == FiberState.BLOCKED) {
        LockSupport.parkNanos(5_000_000L);
      }
    }
    require(f.faultMessage() == null, "safe-nullary: fiber faulted: " + f.faultMessage());
    require(f.readHandoffWord0() == 0L, "safe-nullary: w0=" + f.readHandoffWord0());
    require(f.deviceErrno == SENTINEL_ERRNO,
        "safe-nullary: errno cell not preserved, got " + f.deviceErrno);
    SafeIoOps.detach(s);
    synchronized (RtsLock.LOCK) {
      s.caps.get(0).inbox.removeIf(m -> m instanceof MessageSafeIoComplete);
    }
    return "safe-nullary w0=0 errnoPreserved=" + SENTINEL_ERRNO;
  }

  /** The pre-existing synchronous unsafe door still runs the same export. */
  private static String syncUnsafeUnchanged() {
    String sha = prop("checkedcnullary.sha256");
    String symbol = prop("checkedcnullary.symbol");
    MallocOps.invokeCheckedC(sha, symbol, "void->void", new long[0]);
    return "sync-unsafe invokeCheckedC returned normally";
  }

  /** The synchronous door still refuses an unpinned digest deterministically. */
  private static String syncBadSha() {
    try {
      MallocOps.invokeCheckedC(DUMMY_SHA, "probe_fn", "void->void", new long[0]);
    } catch (IllegalStateException e) {
      require(e.getMessage() != null && e.getMessage().startsWith("REFUSED:"),
          "sync-bad-sha: message=" + e.getMessage());
      return "sync-bad-sha refused=" + e.getMessage();
    }
    throw new AssertionError("sync-bad-sha: unexpectedly accepted");
  }

  /** Boundary-valid shape whose digest selects no library: the worker refusal faults the fiber. */
  private static String workerRefusalFaults() {
    Fiber f = parkable();
    f.deviceErrno = SENTINEL_ERRNO;
    int rc = MallocOps.invokeCheckedCNullaryVoidSafe(
        f, DUMMY_SHA, "checked_nullary_probe", "void->void", new long[0]);
    require(rc == Abi.BLOCK && f.state == FiberState.BLOCKED,
        "worker-refusal: rc=" + rc + " fault=" + f.faultMessage());
    long deadline = System.nanoTime() + 10_000_000_000L;
    while (f.state == FiberState.BLOCKED) {
      require(System.nanoTime() - deadline < 0,
          "worker-refusal: scheduler never applied, state=" + f.state);
      s.caps.get(0).drainInbox();
      if (f.state == FiberState.BLOCKED) {
        LockSupport.parkNanos(5_000_000L);
      }
    }
    require(f.faultMessage() != null
            && f.faultMessage().contains("worker native job failed")
            && f.faultMessage().contains("REFUSED"),
        "worker-refusal: fault=" + f.faultMessage());
    require(f.deviceErrno == SENTINEL_ERRNO,
        "worker-refusal: errno cell mutated, got " + f.deviceErrno);
    SafeIoOps.detach(s);
    synchronized (RtsLock.LOCK) {
      s.caps.get(0).inbox.removeIf(m -> m instanceof MessageSafeIoComplete);
    }
    return "worker-refusal faulted=" + f.faultMessage();
  }

  // ---- plumbing -----------------------------------------------------------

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

  private static void require(boolean condition, String message) {
    if (!condition) {
      throw new AssertionError(message);
    }
  }

}
