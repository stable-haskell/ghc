// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.util.List;
import java.util.Map;

/**
 * W304 triad for the {@code -B} GC bell (testsuite {@code rtsflags002}).
 *
 * <p>Pinned ground truth (GHC 9.14 {@code rts/Stats.c} {@code stat_startGC},
 * {@code rtsflags002} with {@code -with-rtsopts="-B -B -B"}): exactly one
 * BEL byte ({@code \007}) on stderr per real GC, no stdout. This driver
 * runs one scenario per JVM invocation (argument 0) so the caller can
 * assert the exact fd-2 bytes beside the stdout leg markers: every
 * service goes through the production BLOCK-boundary route
 * ({@code Scheduler.serviceBlockBoundaryPass} -&gt; {@code
 * Weak.servicePassIfOwed} -&gt; {@code ThreadCensus.collectRuntime}) on a
 * real single-cap scheduler with a program attached — never a fake GC
 * call. The snapshot-refusal scenario attaches no program, so the
 * snapshot fails before any pass (and any bell) can run. Every service
 * binds the current carrier first: {@code tryAcquireBoundaryPermit}
 * requires {@code caps.get(0).carrier == currentThread}, so an unbound
 * call skips service entirely (null result, no pass, no bell).
 *
 * <p>Run: {@code timeout 300 java -Xmx1g -Xverify:all
 * --enable-native-access=ALL-UNNAMED -cp <rts>:<rts-test>
 * ghcjvm.rts.GcBellW304Check <scenario>}.
 */
public final class GcBellW304Check {
  private GcBellW304Check() {}

  private static int checks;
  private static int failures;

  private static void check(String name, boolean ok, String detail) {
    checks++;
    System.out.println((ok ? "ok " : "FAIL ") + name + (ok ? "" : ": " + detail));
    if (!ok) {
      failures++;
    }
  }

  private static Scheduler collectingScheduler() {
    Scheduler s = new Scheduler(1);
    try {
      s.attachProgram(new Linker(Map.of()));
    } catch (Linker.Refused | Json.Refused e) {
      throw new AssertionError(e);
    }
    Weak.resetForTest();
    return s;
  }

  /** Pass-gate fiber: BLOCKED with a resume descriptor (the runPass gate). */
  private static Fiber gateFiber() {
    Fiber gate = new Fiber(Abi.DEFAULT_FUEL, 64, false);
    gate.pushInfo(Stop.frame(0, 1));
    gate.state = FiberState.BLOCKED;
    gate.next = ReEnter.frame();
    return gate;
  }

  /**
   * Service at the production BLOCK boundary on a bound carrier.
   * {@code tryAcquireBoundaryPermit} only admits the thread bound as
   * capability 0's carrier, so bind before servicing and unbind in
   * {@code finally} on every path (owed, skipped, snapshot refusal).
   */
  private static ThreadCensus.CollectResult serviceBound(Scheduler s, boolean owed) {
    s.bindCarrier(0);
    try {
      if (owed) {
        Weak.requestPass();
      }
      return s.serviceBlockBoundaryPass(gateFiber());
    } finally {
      s.unbindCarrier(0);
    }
  }

  /** One real owed collection serviced at the production BLOCK boundary. */
  private static ThreadCensus.CollectResult serviceOnce(Scheduler s) {
    return serviceBound(s, true);
  }

  private static void checkPublished(String leg, ThreadCensus.CollectResult r) {
    check(leg + "-published", r != null && r.published(), String.valueOf(r));
    check(leg + "-pass-ran", r != null && r.pass != null && !r.pass.aborted,
        String.valueOf(r == null ? null : r.pass));
  }

  private static void parseBell(String... toks) {
    RtsFlags.resetForTest();
    RtsFlags.parse(List.of(toks));
  }

  /** No {@code -B}: a real service runs, and (asserted by the caller) no BEL. */
  private static void scenarioNone() {
    parseBell("+RTS", "-RTS");
    check("none-flag-off", !RtsFlags.ringBell(), "ringBell set without -B");
    checkPublished("none", serviceOnce(collectingScheduler()));
  }

  /** One {@code -B}: one real service, exactly one BEL. */
  private static void scenarioOne() {
    parseBell("+RTS", "-B", "-RTS");
    check("one-flag-on", RtsFlags.ringBell(), "ringBell clear after -B");
    checkPublished("one", serviceOnce(collectingScheduler()));
  }

  /** Upstream rtsflags002 shape {@code -B -B -B}: still one BEL per GC. */
  private static void scenarioRepeat() {
    parseBell("+RTS", "-B", "-B", "-B", "-RTS");
    check("repeat-flag-on", RtsFlags.ringBell(), "ringBell clear after -B -B -B");
    checkPublished("repeat", serviceOnce(collectingScheduler()));
  }

  /** Two real services under {@code -B}: exactly two BELs, in order. */
  private static void scenarioMulti() {
    parseBell("+RTS", "-B", "-RTS");
    Scheduler s = collectingScheduler();
    checkPublished("multi-first", serviceOnce(s));
    checkPublished("multi-second", serviceOnce(s));
  }

  /** {@code -B} set but no pass owed: the boundary services nothing. */
  private static void scenarioNoService() {
    parseBell("+RTS", "-B", "-RTS");
    Scheduler s = collectingScheduler();
    ThreadCensus.CollectResult r = serviceBound(s, false);
    check("noservice-skipped", r == null, String.valueOf(r));
  }

  /**
   * {@code -B} set, pass owed, but no program attached: the snapshot
   * refuses before any pass, so no bell (and the failure stays a
   * SNAPSHOT_FAILED result, never a thrown crash).
   */
  private static void scenarioSnapshotRefusal() {
    parseBell("+RTS", "-B", "-RTS");
    Scheduler s = new Scheduler(1);
    Weak.resetForTest();
    ThreadCensus.CollectResult r = serviceOnce(s);
    check("snapfail-outcome",
        r != null && r.outcome == ThreadCensus.Outcome.SNAPSHOT_FAILED,
        String.valueOf(r == null ? null : r.outcome));
    check("snapfail-no-pass", r != null && r.pass == null, String.valueOf(r));
  }

  /**
   * Attached arguments, including a second B, refuse at parse (no state
   * change, no service, no bell); a later real service under the
   * unchanged flags still rings nothing.
   */
  private static void scenarioMalformed() {
    RtsFlags.resetForTest();
    for (String bad : List.of("-Bfoo", "-BB", "-BBB")) {
      String refused = null;
      try {
        RtsFlags.parse(List.of("+RTS", bad, "-RTS"));
      } catch (IllegalStateException e) {
        refused = e.getMessage();
      }
      check("malformed-refused",
          refused != null && refused.startsWith("REFUSED:"), bad + ": " + refused);
      check("malformed-flag-off", !RtsFlags.ringBell(), bad + " set the flag");
    }
    checkPublished("malformed", serviceOnce(collectingScheduler()));
  }

  public static void main(String[] args) {
    String scenario = args.length == 1 ? args[0] : "";
    switch (scenario) {
      case "none" -> scenarioNone();
      case "one" -> scenarioOne();
      case "repeat" -> scenarioRepeat();
      case "multi" -> scenarioMulti();
      case "noservice" -> scenarioNoService();
      case "snapfail" -> scenarioSnapshotRefusal();
      case "malformed" -> scenarioMalformed();
      default -> check("scenario-known", false, "unknown scenario: " + scenario);
    }
    System.out.println("gc-bell-w304-cases " + checks + " failures " + failures);
    if (failures > 0) {
      System.exit(1);
    }
  }
}
