// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.util.ArrayList;
import java.util.HashSet;
import java.util.Set;
import java.util.concurrent.CountDownLatch;
import java.util.concurrent.TimeUnit;
import java.util.concurrent.atomic.AtomicInteger;
import java.util.concurrent.locks.LockSupport;

/**
 * {@code MallocOps.invokeCheckedCValueSafe} scheduling checks: the
 * value-returning checked-C safe door rides the safe-io lane
 * ({@code SafeIoOps.submitNative}), the answer lands in the worker word
 * return lane ({@code w[0]} handoff) through real scheduler apply, and a
 * legitimate negative C result is data (never an errno failure) with the
 * caller's device-errno cell preserved.
 *
 * <p>Boundary refusals (grammar, ranges, lengths, sha/symbol shape) are
 * deterministic {@code FAULT} returns before any park or worker leg, so
 * they need no manifest. The positive cases call the real
 * {@code CheckedCompanion.invokeValue} on a safeio worker against the
 * pinned Nix manifest named by {@code GHC_JVM_TEST_C_INDEX}; the
 * coordinator supplies the provisioned library coordinates as system
 * properties (no fixture identity is hardcoded here):
 *
 * <pre>
 * -Dcheckedcvalue.sha256=&lt;64 lowercase hex&gt;
 * -Dcheckedcvalue.symbol=&lt;C identifier&gt;
 * -Dcheckedcvalue.signature=&lt;p1,...,pn-&gt;r canonical text&gt;
 * -Dcheckedcvalue.args=&lt;comma-separated longs&gt;
 * -Dcheckedcvalue.expected=&lt;C result for args&gt;
 * -Dcheckedcvalue.negArgs=&lt;comma-separated longs whose C result is negative&gt;
 * -Dcheckedcvalue.negExpected=&lt;that negative C result, sign/zero-extended&gt;
 * </pre>
 *
 * <p>The final case ({@code regression.queued-worker-death}) runs last
 * because {@code SafeIoOps.dieForTest} kills the process-global pool:
 * gated blocker jobs occupy every worker deterministically (started
 * latch), so the boundary-valid checked job submitted behind them is
 * conclusively QUEUED (lane request unclaimed and unsettled). Its park
 * token is captured from that lane request under {@code RtsLock} before
 * any apply, and no fiber field is read while the fiber is parked;
 * queued cancel must refuse {@code NOT_INTERRUPTIBLE}, and pool death
 * must then settle the never-run job synchronously with the worker-died
 * failure while the ACTIVE blockers stay silent until released.
 *
 * <p>Each case prints one {@code checkedcvalue-safe <name> PASS|FAIL}
 * line; the run exits nonzero while any case fails.
 */
public final class CheckedCValueSafeCheck {
  private CheckedCValueSafeCheck() {}

  private static int passed = 0;
  private static int failed = 0;
  private static Scheduler s;

  private interface Case {
    String run();
  }

  public static void main(String[] args) {
    if (args.length != 0) {
      throw new IllegalArgumentException("usage: CheckedCValueSafeCheck");
    }
    s = new Scheduler(1);
    try {
      // Regression: at the base revision none of these shapes was admitted
      // (void-only grammar, arity 1..8, no value lane at all).
      run("negative.eleven-params", CheckedCValueSafeCheck::elevenParams);
      run("negative.void-result-old-grammar", CheckedCValueSafeCheck::voidResult);
      run("negative.int64-param", CheckedCValueSafeCheck::int64Param);
      run("negative.result-int64", CheckedCValueSafeCheck::resultInt64);
      run("negative.spaces", CheckedCValueSafeCheck::spaces);
      run("negative.empty-params", CheckedCValueSafeCheck::emptyParams);
      run("negative.trailing-comma", CheckedCValueSafeCheck::trailingComma);
      run("negative.uint8-arg-range", CheckedCValueSafeCheck::uint8ArgRange);
      run("negative.int8-arg-range", CheckedCValueSafeCheck::int8ArgRange);
      run("negative.arg-count", CheckedCValueSafeCheck::argCount);
      run("negative.null-args", CheckedCValueSafeCheck::nullArgs);
      run("negative.bad-sha", CheckedCValueSafeCheck::badSha);
      run("negative.bad-symbol", CheckedCValueSafeCheck::badSymbol);
      // Positives through real fiber scheduling (worker + owner apply).
      run("positive.real-return", CheckedCValueSafeCheck::realReturn);
      run("regression.negative-result-is-data", CheckedCValueSafeCheck::negativeResultIsData);
      run("negative.worker-refusal-faults", CheckedCValueSafeCheck::workerRefusalFaults);
      // Last: dieForTest kills the process-global pool irreversibly.
      run("regression.queued-worker-death", CheckedCValueSafeCheck::queuedWorkerDeath);
    } finally {
      SafeIoOps.detach(s);
      s.shutdown();
    }
    System.out.println(
        "checkedcvalue-safe-cases " + (passed + failed) + " passed=" + passed + " failed=" + failed);
    if (failed != 0) {
      System.exit(1);
    }
  }

  private static void run(String name, Case body) {
    try {
      String evidence = body.run();
      passed++;
      System.out.println("checkedcvalue-safe " + name + " PASS " + evidence);
    } catch (Throwable t) {
      failed++;
      System.out.println("checkedcvalue-safe " + name + " FAIL " + t);
    }
  }

  // ---- boundary refusals (no park, no worker, no manifest) --------------

  private static final String DUMMY_SHA =
      "0000000000000000000000000000000000000000000000000000000000000000";
  private static final int SENTINEL_ERRNO = 12345;

  private static String refused(String detail, String sha, String symbol, String sig, long[] args) {
    Fiber f = parkable();
    int rc = MallocOps.invokeCheckedCValueSafe(f, sha, symbol, sig, args);
    require(rc == Abi.FAULT, detail + ": rc=" + rc + " fault=" + f.faultMessage());
    require(f.faultMessage() != null && f.faultMessage().startsWith("REFUSED:"),
        detail + ": fault=" + f.faultMessage());
    require(f.state != FiberState.BLOCKED, detail + ": fiber parked on refusal");
    synchronized (RtsLock.LOCK) {
      require(SafeIoOps.LANE.requests.isEmpty(), detail + ": lane-linked on refusal");
    }
    return detail + " refused fault=" + f.faultMessage();
  }

  private static String elevenParams() {
    return refused("arity11", DUMMY_SHA, "probe_fn",
        "int8,int8,int8,int8,int8,int8,int8,int8,int8,int8,int8->int8",
        new long[] {1, 2, 3, 4, 5, 6, 7, 8, 9, 10, 11});
  }

  private static String voidResult() {
    return refused("void-result", DUMMY_SHA, "probe_fn", "int8->void", new long[] {1});
  }

  private static String int64Param() {
    return refused("int64-param", DUMMY_SHA, "probe_fn", "int64->int8", new long[] {1});
  }

  private static String resultInt64() {
    return refused("int64-result", DUMMY_SHA, "probe_fn", "int8->int64", new long[] {1});
  }

  private static String spaces() {
    return refused("spaces", DUMMY_SHA, "probe_fn", "int8, int8->int8", new long[] {1, 2});
  }

  private static String emptyParams() {
    return refused("empty-params", DUMMY_SHA, "probe_fn", "->int8", new long[0]);
  }

  private static String trailingComma() {
    return refused("trailing-comma", DUMMY_SHA, "probe_fn", "int8,->int8", new long[] {1});
  }

  private static String uint8ArgRange() {
    String hi = refused("uint8-256", DUMMY_SHA, "probe_fn", "uint8->uint8", new long[] {256});
    String lo = refused("uint8-neg", DUMMY_SHA, "probe_fn", "uint8->uint8", new long[] {-1});
    return hi + " | " + lo;
  }

  private static String int8ArgRange() {
    return refused("int8-128", DUMMY_SHA, "probe_fn", "int8->int8", new long[] {128});
  }

  private static String argCount() {
    return refused("arg-count", DUMMY_SHA, "probe_fn", "int8,int8->int8", new long[] {1});
  }

  private static String nullArgs() {
    return refused("null-args", DUMMY_SHA, "probe_fn", "int8->int8", null);
  }

  private static String badSha() {
    String upper = refused("sha-upper", DUMMY_SHA.toUpperCase(java.util.Locale.ROOT).replace('0', 'A'),
        "probe_fn", "int8->int8", new long[] {1});
    String shortSha = refused("sha-short", "abc", "probe_fn", "int8->int8", new long[] {1});
    return upper + " | " + shortSha;
  }

  private static String badSymbol() {
    String digit = refused("symbol-digit", DUMMY_SHA, "9probe", "int8->int8", new long[] {1});
    String dash = refused("symbol-dash", DUMMY_SHA, "probe-fn", "int8->int8", new long[] {1});
    return digit + " | " + dash;
  }

  // ---- positives through real fiber scheduling ---------------------------

  private static String realReturn() {
    long[] args = parseArgs(prop("checkedcvalue.args"), "checkedcvalue.args");
    long expected = parseLong(prop("checkedcvalue.expected"), "checkedcvalue.expected");
    return driveToApply(args, expected, "positive");
  }

  private static String negativeResultIsData() {
    long[] args = parseArgs(prop("checkedcvalue.negArgs"), "checkedcvalue.negArgs");
    long expected = parseLong(prop("checkedcvalue.negExpected"), "checkedcvalue.negExpected");
    require(expected < 0, "negExpected must be negative, got " + expected);
    return driveToApply(args, expected, "negative-data");
  }

  /**
   * Submit one boundary-valid call, mutate the caller's array after submit
   * (the job snapshot must be unaffected), drive the real scheduler until
   * owner apply, and require the C answer in the word handoff lane with
   * the pre-call errno sentinel preserved exactly.
   */
  private static String driveToApply(long[] args, long expected, String label) {
    String sha = prop("checkedcvalue.sha256");
    String symbol = prop("checkedcvalue.symbol");
    String signature = prop("checkedcvalue.signature");
    Fiber f = parkable();
    f.deviceErrno = SENTINEL_ERRNO;
    int rc = MallocOps.invokeCheckedCValueSafe(f, sha, symbol, signature, args);
    require(rc == Abi.BLOCK && f.state == FiberState.BLOCKED && f.blockedOn == SafeIoOps.LANE,
        label + ": rc=" + rc + " state=" + f.state + " fault=" + f.faultMessage());
    // Caller-side mutation after submit must not reach the queued job.
    if (args.length > 0) {
      args[0] = args[0] + 777L;
    }
    long deadline = System.nanoTime() + 10_000_000_000L;
    while (f.state == FiberState.BLOCKED) {
      require(System.nanoTime() - deadline < 0,
          label + ": scheduler never applied, state=" + f.state);
      s.caps.get(0).drainInbox();
      if (f.state == FiberState.BLOCKED) {
        LockSupport.parkNanos(5_000_000L);
      }
    }
    require(f.faultMessage() == null, label + ": fiber faulted: " + f.faultMessage());
    require(f.readHandoffWord0() == expected,
        label + ": w0=" + f.readHandoffWord0() + " expected=" + expected);
    require(f.deviceErrno == SENTINEL_ERRNO,
        label + ": errno cell not preserved, got " + f.deviceErrno);
    SafeIoOps.detach(s);
    synchronized (RtsLock.LOCK) {
      s.caps.get(0).inbox.removeIf(m -> m instanceof MessageSafeIoComplete);
    }
    return label + " w0=" + expected + " errnoPreserved=" + SENTINEL_ERRNO + " snapshot=true";
  }

  /** Boundary-valid shape whose digest selects no library: the worker refusal faults the fiber. */
  private static String workerRefusalFaults() {
    Fiber f = parkable();
    f.deviceErrno = SENTINEL_ERRNO;
    int rc = MallocOps.invokeCheckedCValueSafe(
        f, DUMMY_SHA, "checked_value_probe", "int8->int8", new long[] {1});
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
    SafeIoOps.detach(s);
    synchronized (RtsLock.LOCK) {
      s.caps.get(0).inbox.removeIf(m -> m instanceof MessageSafeIoComplete);
    }
    return "worker-refusal faulted=" + f.faultMessage();
  }

  // ---- queued cancel + worker death (last; pool-global death) ------------

  /** Gated blocker job: signals {@code started}, then parks on {@code gate}. */
  private static final class GateJob implements SafeIoOps.NativeJob {
    private final CountDownLatch started;
    private final CountDownLatch gate;
    private final long result;
    final AtomicInteger releases = new AtomicInteger();

    GateJob(CountDownLatch started, CountDownLatch gate, long result) {
      this.started = started;
      this.gate = gate;
      this.result = result;
    }

    @Override
    public long run() {
      started.countDown();
      try {
        if (!gate.await(30L, TimeUnit.SECONDS)) {
          throw new IllegalStateException("gate timeout");
        }
      } catch (InterruptedException e) {
        Thread.currentThread().interrupt();
        throw new IllegalStateException(e);
      }
      return result;
    }

    @Override
    public void release() {
      releases.incrementAndGet();
    }
  }

  private static SafeIoOps.Request requestFor(Fiber f) {
    synchronized (RtsLock.LOCK) {
      for (SafeIoOps.Request r : SafeIoOps.LANE.requests) {
        if (r.fiber == f) {
          return r;
        }
      }
      return null;
    }
  }

  private static MessageSafeIoComplete completionFor(Fiber f) {
    synchronized (RtsLock.LOCK) {
      for (Message m : s.caps.get(0).inbox) {
        if (m instanceof MessageSafeIoComplete c && c.target() == f) {
          return c;
        }
      }
      return null;
    }
  }

  private static int completionCountFor(Fiber f) {
    int n = 0;
    synchronized (RtsLock.LOCK) {
      for (Message m : s.caps.get(0).inbox) {
        if (m instanceof MessageSafeIoComplete c && c.target() == f) {
          n++;
        }
      }
    }
    return n;
  }

  /**
   * Saturate every safeio worker with a gated job (started latch: no
   * timing assumption), then submit the real boundary-valid checked call
   * behind them. The lane request itself proves QUEUED
   * ({@code !claimed && !settled} under {@code RtsLock}) and supplies the
   * park token; no fiber field is read while parked. Cancel must refuse
   * {@code NOT_INTERRUPTIBLE} and leave the request queued. Pool death
   * then settles the never-run job synchronously (its failure completion
   * is already posted while the ACTIVE blockers are still gated, and
   * exactly one such completion exists). Only after that proof are the
   * gates released: the ACTIVE blockers settle with their true results,
   * exactly once each. Fiber fields are read only after the drain has
   * applied every completion (seen in the inbox, then gone), on the
   * draining thread.
   */
  private static String queuedWorkerDeath() {
    int workers = SafeIoOps.workersForTest().length;
    CountDownLatch started = new CountDownLatch(workers);
    CountDownLatch gate = new CountDownLatch(1);
    ArrayList<GateJob> blockers = new ArrayList<>();
    ArrayList<Fiber> blockerFibers = new ArrayList<>();
    try {
      for (int i = 0; i < workers; i++) {
        GateJob job = new GateJob(started, gate, 9100L + i);
        Fiber bf = parkable();
        int brc = SafeIoOps.submitNative(bf, job);
        require(brc == Abi.BLOCK, "queued-death blocker submit rc=" + brc);
        blockers.add(job);
        blockerFibers.add(bf);
      }
      boolean occupied;
      try {
        occupied = started.await(10L, TimeUnit.SECONDS);
      } catch (InterruptedException e) {
        Thread.currentThread().interrupt();
        throw new AssertionError("queued-death interrupted awaiting workers", e);
      }
      require(occupied, "queued-death: workers never occupied, started left="
          + started.getCount());

      String sha = prop("checkedcvalue.sha256");
      String symbol = prop("checkedcvalue.symbol");
      String signature = prop("checkedcvalue.signature");
      long[] args = parseArgs(prop("checkedcvalue.args"), "checkedcvalue.args");
      Fiber f = parkable();
      f.deviceErrno = SENTINEL_ERRNO;
      int rc = MallocOps.invokeCheckedCValueSafe(f, sha, symbol, signature, args);
      require(rc == Abi.BLOCK, "queued-death checked submit rc=" + rc);

      Object token;
      synchronized (RtsLock.LOCK) {
        SafeIoOps.Request r = requestFor(f);
        require(r != null, "queued-death: checked request not lane-linked");
        require(!r.claimed && !r.settled,
            "queued-death: checked job not conclusively QUEUED claimed=" + r.claimed
                + " settled=" + r.settled);
        token = r.edge;
      }
      CancelResult cr = SafeIoOps.LANE.cancel(f, token);
      require(cr == CancelResult.NOT_INTERRUPTIBLE,
          "queued-death: queued cancel cr=" + cr);
      synchronized (RtsLock.LOCK) {
        SafeIoOps.Request r = requestFor(f);
        require(r != null && r.edge == token && !r.claimed && !r.settled,
            "queued-death: cancel disturbed the queued request");
      }

      SafeIoOps.dieForTest(new IllegalStateException("checkedcvalue-safe queued death"));
      MessageSafeIoComplete death = completionFor(f);
      require(death != null, "queued-death: no synchronous death completion");
      require(death.token() == token, "queued-death: death token mismatch");
      require(death.result() == -1L && death.errno() == 0,
          "queued-death: death shape result=" + death.result() + " errno=" + death.errno());
      require(death.failureText() != null && death.failureText().contains("worker died"),
          "queued-death: failure=" + death.failureText());
      require(completionCountFor(f) == 1,
          "queued-death: completions=" + completionCountFor(f));
      for (Fiber bf : blockerFibers) {
        require(completionFor(bf) == null, "queued-death: ACTIVE blocker settled by death");
      }

      gate.countDown();
      Set<Fiber> seen = new HashSet<>();
      long deadline = System.nanoTime() + 10_000_000_000L;
      for (;;) {
        synchronized (RtsLock.LOCK) {
          for (Message m : s.caps.get(0).inbox) {
            if (m instanceof MessageSafeIoComplete c && blockerFibers.contains(c.target())) {
              seen.add(c.target());
            }
          }
        }
        s.caps.get(0).drainInbox();
        boolean blockersApplied = seen.containsAll(blockerFibers)
            && completionFor(f) == null;
        if (blockersApplied) {
          boolean anyLeft = false;
          for (Fiber bf : blockerFibers) {
            anyLeft |= completionFor(bf) != null;
          }
          if (!anyLeft) {
            break;
          }
        }
        require(System.nanoTime() - deadline < 0,
            "queued-death: scheduler never applied all completions seen=" + seen.size());
        LockSupport.parkNanos(5_000_000L);
      }
      require(f.faultMessage() != null && f.faultMessage().contains("worker died"),
          "queued-death: applied fault=" + f.faultMessage());
      for (int i = 0; i < workers; i++) {
        require(blockers.get(i).releases.get() == 1,
            "queued-death: blocker release count=" + blockers.get(i).releases.get());
        require(blockerFibers.get(i).readHandoffWord0() == 9100L + i,
            "queued-death: blocker w0=" + blockerFibers.get(i).readHandoffWord0());
        require(blockerFibers.get(i).faultMessage() == null,
            "queued-death: blocker faulted " + blockerFibers.get(i).faultMessage());
      }
      return "queued-cancel=NOT_INTERRUPTIBLE death-before-release=true"
          + " fault=" + f.faultMessage() + " blockers=" + workers;
    } finally {
      gate.countDown();
    }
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

  private static long parseLong(String v, String name) {
    try {
      return Long.parseLong(v.trim());
    } catch (NumberFormatException e) {
      throw new AssertionError(name + " is not a long: " + v);
    }
  }

  private static long[] parseArgs(String v, String name) {
    String[] parts = v.split(",", -1);
    long[] out = new long[parts.length];
    for (int i = 0; i < parts.length; i++) {
      out[i] = parseLong(parts[i], name + "[" + i + "]");
    }
    return out;
  }

  private static void require(boolean condition, String message) {
    if (!condition) {
      throw new AssertionError(message);
    }
  }
}
