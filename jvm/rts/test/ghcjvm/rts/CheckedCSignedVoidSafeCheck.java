// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.util.Arrays;
import java.util.concurrent.locks.LockSupport;

/**
 * {@code MallocOps.invokeCheckedCVoidSafe} scheduling checks: the safe
 * ({@code ccall safe}) door for the nonempty signed void grammar (1..8
 * signed scalar and/or pointer-sized integer parameters,
 * {@code void} result) rides the safe-io
 * lane, the C call runs on a worker through real scheduler apply, and
 * the caller's device-errno cell is preserved exactly (the job returns
 * {@code 0}, never {@code -1}, so no completion errno is ever written).
 *
 * <p>Regression: before this door, a nonempty signed-void checked call
 * under {@code safe} had no legal route (the synchronous void door is
 * {@code unsafe} only, and the safe void door admitted only the
 * nullary {@code void->void} shape). Boundary refusals are
 * deterministic {@code FAULT} returns before any park or worker leg
 * and mutate nothing. The positive cases use the pinned Nix manifest
 * named by {@code GHC_JVM_TEST_C_INDEX}; the coordinator supplies the
 * provisioned library coordinates as system properties (no fixture
 * identity is hardcoded here):
 *
 * <pre>
 * -Dcheckedcvoid.sha256=&lt;64 lowercase hex&gt;
 * -Dcheckedcvoid.symbol=&lt;C identifier&gt;   (a 1..8 signed-scalar -&gt;void export)
 * -Dcheckedcvoid.signature=&lt;p1,...,pn-&gt;void canonical signed text, 1..8 params&gt;
 * -Dcheckedcvoid.args=&lt;comma-separated longs, one per parameter&gt;
 * </pre>
 *
 * <p>Each case prints one {@code checkedcvoid-safe <name> PASS|FAIL}
 * line; the run exits nonzero while any case fails.
 */
public final class CheckedCSignedVoidSafeCheck {
  private CheckedCSignedVoidSafeCheck() {}

  private static int passed = 0;
  private static int failed = 0;
  private static Scheduler s;

  private interface Case {
    String run();
  }

  public static void main(String[] args) {
    if (args.length != 0) {
      throw new IllegalArgumentException("usage: CheckedCSignedVoidSafeCheck");
    }
    s = new Scheduler(1);
    try {
      // Boundary refusals (no park, no worker, no manifest, no mutation).
      run("negative.nullary-shape", CheckedCSignedVoidSafeCheck::nullaryShape);
      run("negative.empty-args", CheckedCSignedVoidSafeCheck::emptyArgs);
      run("negative.null-args", CheckedCSignedVoidSafeCheck::nullArgs);
      run("negative.nine-params", CheckedCSignedVoidSafeCheck::nineParams);
      run("negative.value-result", CheckedCSignedVoidSafeCheck::valueResult);
      run("negative.unsigned-param", CheckedCSignedVoidSafeCheck::unsignedParam);
      run("negative.uint64-param", CheckedCSignedVoidSafeCheck::uint64Param);
      run("negative.pointer-shapes", CheckedCSignedVoidSafeCheck::pointerShapes);
      run("negative.spaces", CheckedCSignedVoidSafeCheck::spaces);
      run("negative.trailing-comma", CheckedCSignedVoidSafeCheck::trailingComma);
      run("negative.empty-params", CheckedCSignedVoidSafeCheck::emptyParams);
      run("negative.arg-count", CheckedCSignedVoidSafeCheck::argCount);
      run("negative.int8-arg-range", CheckedCSignedVoidSafeCheck::int8ArgRange);
      run("negative.int16-arg-range", CheckedCSignedVoidSafeCheck::int16ArgRange);
      run("negative.int32-arg-range", CheckedCSignedVoidSafeCheck::int32ArgRange);
      run("negative.bad-sha", CheckedCSignedVoidSafeCheck::badSha);
      run("negative.bad-symbol", CheckedCSignedVoidSafeCheck::badSymbol);
      run("negative.nullary-door-still-strict", CheckedCSignedVoidSafeCheck::nullaryDoorStrict);
      // Positives through real fiber scheduling (worker + owner apply),
      // plus the unchanged synchronous unsafe door on the same export.
      run("negative.intptr-value-result", CheckedCSignedVoidSafeCheck::intptrValueResult);
      run("negative.uintptr-value-param", CheckedCSignedVoidSafeCheck::uintptrValueParam);
      run("positive.pointersized-worker-boundary",
          CheckedCSignedVoidSafeCheck::pointerSizedWorkerBoundary);
      run("regression.safe-signed-void-parks", CheckedCSignedVoidSafeCheck::safeSignedVoidParks);
      run("positive.lane-extremes", CheckedCSignedVoidSafeCheck::laneExtremes);
      run("positive.one-and-eight-worker-boundary",
          CheckedCSignedVoidSafeCheck::oneAndEightWorkerBoundary);
      run("negative.worker-refusal-faults", CheckedCSignedVoidSafeCheck::workerRefusalFaults);
      run("positive.sync-unsafe-unchanged", CheckedCSignedVoidSafeCheck::syncUnsafeUnchanged);
      run("negative.sync-bad-sha-refuses", CheckedCSignedVoidSafeCheck::syncBadSha);
    } finally {
      SafeIoOps.detach(s);
      s.shutdown();
    }
    System.out.println(
        "checkedcvoid-safe-cases " + (passed + failed) + " passed=" + passed + " failed=" + failed);
    if (failed != 0) {
      System.exit(1);
    }
  }

  private static void run(String name, Case body) {
    try {
      String evidence = body.run();
      passed++;
      System.out.println("checkedcvoid-safe " + name + " PASS " + evidence);
    } catch (Throwable t) {
      failed++;
      System.out.println("checkedcvoid-safe " + name + " FAIL " + t);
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
    int rc = MallocOps.invokeCheckedCVoidSafe(f, sha, symbol, sig, args);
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

  private static String nullaryShape() {
    // The nullary shape belongs to the nullary safe door, never this one.
    return refused("void->void", DUMMY_SHA, "probe_fn", "void->void", new long[0]);
  }

  private static String emptyArgs() {
    return refused("int8->void-empty", DUMMY_SHA, "probe_fn", "int8->void", new long[0]);
  }

  private static String nullArgs() {
    return refused("null-args", DUMMY_SHA, "probe_fn", "int8->void", null);
  }

  private static String nineParams() {
    return refused("arity9", DUMMY_SHA, "probe_fn",
        "int8,int8,int8,int8,int8,int8,int8,int8,int8->void",
        new long[] {1, 2, 3, 4, 5, 6, 7, 8, 9});
  }

  private static String valueResult() {
    return refused("int8->int8", DUMMY_SHA, "probe_fn", "int8->int8", new long[] {1});
  }

  private static String unsignedParam() {
    return refused("uint8->void", DUMMY_SHA, "probe_fn", "uint8->void", new long[] {1});
  }

  private static String uint64Param() {
    return refused("uint64->void", DUMMY_SHA, "probe_fn", "uint64->void", new long[] {1});
  }

  private static String pointerShapes() {
    String a = refused("uint8*->uint8", DUMMY_SHA, "probe_fn", "uint8*->uint8", new long[] {1});
    String b = refused("void**->uint8", DUMMY_SHA, "probe_fn", "void**->uint8", new long[] {1});
    return a + " | " + b;
  }

  private static String spaces() {
    return refused("spaces", DUMMY_SHA, "probe_fn", "int8, int16->void", new long[] {1, 2});
  }

  private static String trailingComma() {
    return refused("trailing-comma", DUMMY_SHA, "probe_fn", "int8,->void", new long[] {1});
  }

  private static String emptyParams() {
    return refused("->void", DUMMY_SHA, "probe_fn", "->void", new long[0]);
  }

  private static String argCount() {
    return refused("arg-count", DUMMY_SHA, "probe_fn", "int8,int16->void", new long[] {1});
  }

  private static String int8ArgRange() {
    String hi = refused("int8-128", DUMMY_SHA, "probe_fn", "int8->void", new long[] {128});
    String lo = refused("int8-neg129", DUMMY_SHA, "probe_fn", "int8->void", new long[] {-129});
    return hi + " | " + lo;
  }

  private static String int16ArgRange() {
    return refused("int16-32768", DUMMY_SHA, "probe_fn", "int16->void", new long[] {32768});
  }

  private static String int32ArgRange() {
    return refused("int32-overflow", DUMMY_SHA, "probe_fn", "int32->void",
        new long[] {2147483648L});
  }

  private static String badSha() {
    String upper = refused("sha-upper",
        DUMMY_SHA.toUpperCase(java.util.Locale.ROOT).replace('0', 'A'),
        "probe_fn", "int8->void", new long[] {1});
    String shortSha = refused("sha-short", "abc", "probe_fn", "int8->void", new long[] {1});
    return upper + " | " + shortSha;
  }

  private static String badSymbol() {
    String digit = refused("symbol-digit", DUMMY_SHA, "9probe", "int8->void", new long[] {1});
    String dash = refused("symbol-dash", DUMMY_SHA, "probe-fn", "int8->void", new long[] {1});
    return digit + " | " + dash;
  }

  /** The pre-existing safe-nullary door still refuses nonempty shapes. */
  private static String nullaryDoorStrict() {
    Fiber f = parkable();
    f.deviceErrno = SENTINEL_ERRNO;
    int rc = MallocOps.invokeCheckedCNullaryVoidSafe(f, DUMMY_SHA, "probe_fn", "int8->void",
        new long[] {1});
    require(rc == Abi.FAULT, "nullary-door: rc=" + rc + " fault=" + f.faultMessage());
    require(f.faultMessage() != null && f.faultMessage().startsWith("REFUSED:"),
        "nullary-door: fault=" + f.faultMessage());
    require(f.state != FiberState.BLOCKED, "nullary-door: fiber parked on refusal");
    require(f.deviceErrno == SENTINEL_ERRNO, "nullary-door: errno cell mutated on refusal");
    return "nullary-door still refuses int8->void fault=" + f.faultMessage();
  }

  private static String intptrValueResult() {
    // intptr is params-only for a void result: a value result refuses.
    return refused("intptr->uint8", DUMMY_SHA, "probe_fn", "intptr->uint8", new long[] {1});
  }

  private static String uintptrValueParam() {
    // uintptr never rides the value grammar, in any position.
    return refused("uintptr->uint8", DUMMY_SHA, "probe_fn", "uintptr->uint8", new long[] {1});
  }

  /**
   * Pointer-sized integer values at full {@code long} range (and mixed
   * with signed lanes) pass the boundary and reach the worker leg,
   * exactly like the signed extremes: with the dummy digest the worker
   * revalidation refuses and faults the fiber.
   */
  private static String pointerSizedWorkerBoundary() {
    String a = workerRefusal("intptr-min", "intptr->void", new long[] {Long.MIN_VALUE});
    String b = workerRefusal("uintptr-max", "uintptr->void", new long[] {Long.MAX_VALUE});
    String c = workerRefusal("mixed-pointersized", "intptr,uintptr,int32->void",
        new long[] {Long.MIN_VALUE, Long.MAX_VALUE, Integer.MIN_VALUE});
    return a + " | " + b + " | " + c;
  }

  // ---- positives through real fiber scheduling ---------------------------

  private static String safeSignedVoidParks() {
    String sha = prop("checkedcvoid.sha256");
    String symbol = prop("checkedcvoid.symbol");
    String signature = prop("checkedcvoid.signature");
    long[] args = parseArgs(prop("checkedcvoid.args"));
    requireSignedVoidShape(signature, args.length);
    return driveToApply(sha, symbol, signature, args, "safe-signed-void");
  }

  /** Both range extremes of every signed lane of the provisioned shape downcall for real. */
  private static String laneExtremes() {
    String sha = prop("checkedcvoid.sha256");
    String symbol = prop("checkedcvoid.symbol");
    String signature = prop("checkedcvoid.signature");
    String params = signature.substring(0, signature.indexOf("->"));
    String[] lanes = params.split(",", -1);
    long[] mins = new long[lanes.length];
    long[] maxs = new long[lanes.length];
    for (int i = 0; i < lanes.length; i++) {
      switch (lanes[i]) {
        case "int8" -> { mins[i] = Byte.MIN_VALUE; maxs[i] = Byte.MAX_VALUE; }
        case "int16" -> { mins[i] = Short.MIN_VALUE; maxs[i] = Short.MAX_VALUE; }
        case "int32" -> { mins[i] = Integer.MIN_VALUE; maxs[i] = Integer.MAX_VALUE; }
        case "int64", "intptr", "uintptr" -> { mins[i] = Long.MIN_VALUE; maxs[i] = Long.MAX_VALUE; }
        default -> throw new AssertionError("signature prop is not signed-void: " + signature);
      }
    }
    String a = driveToApply(sha, symbol, signature, mins, "lane-mins");
    String b = driveToApply(sha, symbol, signature, maxs, "lane-maxs");
    return a + " | " + b;
  }

  /**
   * Arity 1 and arity 8 are both boundary-valid: each parks on the
   * safe-io lane (never a submit-time FAULT), and with the dummy
   * digest the worker revalidation refuses and faults the fiber --
   * reaching the worker leg proves the grammar, arity and ranges
   * passed the boundary.
   */
  private static String oneAndEightWorkerBoundary() {
    String one = workerRefusal("arity1", "int8->void", new long[] {-128});
    String eight = workerRefusal("arity8",
        "int8,int16,int32,int64,int64,int32,int16,int8->void",
        new long[] {Byte.MIN_VALUE, Short.MIN_VALUE, Integer.MIN_VALUE, Long.MIN_VALUE,
            Long.MAX_VALUE, Integer.MAX_VALUE, Short.MAX_VALUE, Byte.MAX_VALUE});
    return one + " | " + eight;
  }

  /** Boundary-valid shape whose digest selects no library: the worker refusal faults the fiber. */
  private static String workerRefusalFaults() {
    return workerRefusal("worker-refusal", "int64,int32,int16,int8->void",
        new long[] {1, 2, 3, 4});
  }

  private static String workerRefusal(String label, String signature, long[] args) {
    Fiber f = parkable();
    f.deviceErrno = SENTINEL_ERRNO;
    int rc = MallocOps.invokeCheckedCVoidSafe(f, DUMMY_SHA, "checked_void_probe", signature, args);
    require(rc == Abi.BLOCK && f.state == FiberState.BLOCKED && f.blockedOn == SafeIoOps.LANE,
        label + ": rc=" + rc + " state=" + f.state + " fault=" + f.faultMessage());
    drainToApply(f, label);
    require(f.faultMessage() != null
            && f.faultMessage().contains("worker native job failed")
            && f.faultMessage().contains("REFUSED"),
        label + ": fault=" + f.faultMessage());
    require(f.deviceErrno == SENTINEL_ERRNO,
        label + ": errno cell mutated, got " + f.deviceErrno);
    cleanupAfterApply();
    return label + " faulted=" + f.faultMessage();
  }

  /** The pre-existing synchronous unsafe door still runs the same export. */
  private static String syncUnsafeUnchanged() {
    String sha = prop("checkedcvoid.sha256");
    String symbol = prop("checkedcvoid.symbol");
    String signature = prop("checkedcvoid.signature");
    long[] args = parseArgs(prop("checkedcvoid.args"));
    requireSignedVoidShape(signature, args.length);
    MallocOps.invokeCheckedC(sha, symbol, signature, args);
    return "sync-unsafe invokeCheckedC returned normally";
  }

  /** The synchronous door still refuses an unpinned digest deterministically. */
  private static String syncBadSha() {
    try {
      MallocOps.invokeCheckedC(DUMMY_SHA, "probe_fn", "int8->void", new long[] {1});
    } catch (IllegalStateException e) {
      require(e.getMessage() != null && e.getMessage().startsWith("REFUSED:"),
          "sync-bad-sha: message=" + e.getMessage());
      return "sync-bad-sha refused=" + e.getMessage();
    }
    throw new AssertionError("sync-bad-sha: unexpectedly accepted");
  }

  // ---- plumbing -----------------------------------------------------------

  /**
   * Submit one boundary-valid call, mutate the caller's array after
   * submit (the job snapshot must be unaffected), drive the real
   * scheduler until owner apply, and require {@code 0} in the word
   * handoff lane with the pre-call errno sentinel preserved exactly.
   */
  private static String driveToApply(
      String sha, String symbol, String signature, long[] args, String label) {
    Fiber f = parkable();
    f.deviceErrno = SENTINEL_ERRNO;
    int rc = MallocOps.invokeCheckedCVoidSafe(f, sha, symbol, signature, args);
    require(rc == Abi.BLOCK && f.state == FiberState.BLOCKED && f.blockedOn == SafeIoOps.LANE,
        label + ": rc=" + rc + " state=" + f.state + " fault=" + f.faultMessage());
    if (args.length > 0) {
      args[0] = args[0] + 777L;
    }
    drainToApply(f, label);
    require(f.faultMessage() == null, label + ": fiber faulted: " + f.faultMessage());
    require(f.readHandoffWord0() == 0L, label + ": w0=" + f.readHandoffWord0());
    require(f.deviceErrno == SENTINEL_ERRNO,
        label + ": errno cell not preserved, got " + f.deviceErrno);
    cleanupAfterApply();
    return label + " w0=0 errnoPreserved=" + SENTINEL_ERRNO + " snapshot=true";
  }

  private static void drainToApply(Fiber f, String label) {
    long deadline = System.nanoTime() + 10_000_000_000L;
    while (f.state == FiberState.BLOCKED) {
      require(System.nanoTime() - deadline < 0,
          label + ": scheduler never applied, state=" + f.state);
      s.caps.get(0).drainInbox();
      if (f.state == FiberState.BLOCKED) {
        LockSupport.parkNanos(5_000_000L);
      }
    }
  }

  private static void cleanupAfterApply() {
    SafeIoOps.detach(s);
    synchronized (RtsLock.LOCK) {
      s.caps.get(0).inbox.removeIf(m -> m instanceof MessageSafeIoComplete);
    }
  }

  private static void requireSignedVoidShape(String signature, int argCount) {
    require(signature.endsWith("->void"), "signature prop must end ->void: " + signature);
    String params = signature.substring(0, signature.indexOf("->"));
    String[] lanes = params.split(",", -1);
    require(lanes.length >= 1 && lanes.length <= 8,
        "signature prop must have 1..8 parameters: " + signature);
    require(lanes.length == argCount,
        "args prop count " + argCount + " != signature arity: " + signature);
    for (String lane : lanes) {
      require(lane.equals("int8") || lane.equals("int16") || lane.equals("int32")
          || lane.equals("int64") || lane.equals("intptr") || lane.equals("uintptr"),
          "signature prop must be signed-scalar or pointer-sized integer: " + signature);
    }
  }

  private static long[] parseArgs(String text) {
    String trimmed = text.trim();
    if (trimmed.isEmpty()) {
      return new long[0];
    }
    String[] parts = trimmed.split(",", -1);
    long[] out = new long[parts.length];
    for (int i = 0; i < parts.length; i++) {
      out[i] = Long.parseLong(parts[i].trim());
    }
    return out;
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

  private static void require(boolean condition, String message) {
    if (!condition) {
      throw new AssertionError(message);
    }
  }
}
