// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.util.ArrayList;
import java.util.List;

/**
 * Focused {@link RuntimeExitOps} proof (Goal 0028 Hello production path).
 *
 * <p>Covers the exact exit-code mapping (including 0/7/255), the fast flag
 * (nonzero variants {@code 1}, {@code -1}, {@code 0x1_0000_0000L} select fast;
 * {@code 0} selects safe), the signed C-int boundary ({@link Integer#MAX_VALUE}
 * / {@link Integer#MIN_VALUE} pass; {@code MAX+1}, {@code MIN-1}, and huge
 * longs refuse with no narrowing and no publication), overtake ordering (a
 * later publish replaces an earlier one, observable via {@link
 * Scheduler#exitRequest}, within and across kinds), SIGNAL kind preservation
 * with the exact signal number (never {@code 128+sig}), null-fiber and
 * null-scheduler refusals on both entry points, and the valid-path return of
 * {@link Abi#EXIT_REQUEST} with no exit performed (this process keeps running
 * to print its own summary).
 *
 * <p>Run: {@code timeout 120 java -Xmx1g -cp <classes> ghcjvm.rts.RuntimeExitOpsCheck}.
 */
public final class RuntimeExitOpsCheck {
  private RuntimeExitOpsCheck() {}

  private static final List<String> FAILURES = new ArrayList<>();
  private static int passed;

  private static void check(String name, boolean ok, String detail) {
    if (ok) {
      passed++;
      System.out.println("ok " + name);
    } else {
      System.out.println("FAIL " + name + ": " + detail);
      FAILURES.add(name);
    }
  }

  private static Fiber boundFiber(Scheduler s) {
    Fiber f = s.newFiber(0);
    if (f.scheduler != s) {
      throw new IllegalStateException("check setup: fiber not bound to scheduler");
    }
    return f;
  }

  private static void expectRefused(String name, Runnable call, String arg) {
    try {
      call.run();
      check(name, false, "no refusal thrown");
    } catch (IllegalStateException e) {
      boolean loud = e.getMessage() != null && e.getMessage().contains("REFUSED");
      boolean namesArg = e.getMessage() != null && e.getMessage().contains(arg);
      check(name, loud && namesArg, "message was: " + e.getMessage());
    } catch (RuntimeException e) {
      check(name, false, "wrong exception: " + e);
    }
  }

  private static void exitCodeMapping() {
    long[] codes = {0L, 1L, 2L, 7L, 42L, 128L, 255L};
    for (long code : codes) {
      Scheduler s = new Scheduler(1);
      Fiber f = boundFiber(s);
      int st = RuntimeExitOps.shutdownAndExit(f, code, 0L);
      RuntimeExitControl.Request req = s.exitRequest;
      boolean ok = st == Abi.EXIT_REQUEST
          && req != null
          && req.kind() == RuntimeExitControl.Kind.EXIT
          && req.value() == (int) code
          && !req.fast();
      check("exit-code-" + code, ok,
          "st=" + st + " req=" + req + " want EXIT_REQUEST/" + code + "/safe");
    }
  }

  private static void fastFlag() {
    long[] fastFlags = {1L, -1L, 0x1_0000_0000L};
    for (long flag : fastFlags) {
      Scheduler s = new Scheduler(1);
      Fiber f = boundFiber(s);
      int st = RuntimeExitOps.shutdownAndExit(f, 7L, flag);
      RuntimeExitControl.Request req = s.exitRequest;
      boolean ok = st == Abi.EXIT_REQUEST && req != null && req.fast()
          && req.value() == 7 && req.kind() == RuntimeExitControl.Kind.EXIT;
      check("exit-fast-" + flag, ok, "st=" + st + " req=" + req);
    }
    Scheduler s = new Scheduler(1);
    Fiber f = boundFiber(s);
    int st = RuntimeExitOps.shutdownAndSignal(f, 15L, 1L);
    RuntimeExitControl.Request req = s.exitRequest;
    check("signal-fast-1",
        st == Abi.EXIT_REQUEST && req != null && req.fast()
            && req.value() == 15 && req.kind() == RuntimeExitControl.Kind.SIGNAL,
        "st=" + st + " req=" + req);
    Scheduler s2 = new Scheduler(1);
    Fiber f2 = boundFiber(s2);
    int st2 = RuntimeExitOps.shutdownAndSignal(f2, 15L, 0L);
    RuntimeExitControl.Request req2 = s2.exitRequest;
    check("signal-safe-0",
        st2 == Abi.EXIT_REQUEST && req2 != null && !req2.fast()
            && req2.value() == 15 && req2.kind() == RuntimeExitControl.Kind.SIGNAL,
        "st=" + st2 + " req=" + req2);
  }

  private static void cintBoundary() {
    long[] pass = {(long) Integer.MAX_VALUE, (long) Integer.MIN_VALUE};
    for (long v : pass) {
      Scheduler s = new Scheduler(1);
      Fiber f = boundFiber(s);
      int st = RuntimeExitOps.shutdownAndExit(f, v, 0L);
      RuntimeExitControl.Request req = s.exitRequest;
      check("exit-cint-pass-" + v,
          st == Abi.EXIT_REQUEST && req != null && req.value() == (int) v,
          "st=" + st + " req=" + req);
      Scheduler s2 = new Scheduler(1);
      Fiber f2 = boundFiber(s2);
      int st2 = RuntimeExitOps.shutdownAndSignal(f2, v, 0L);
      RuntimeExitControl.Request req2 = s2.exitRequest;
      check("signal-cint-pass-" + v,
          st2 == Abi.EXIT_REQUEST && req2 != null && req2.value() == (int) v,
          "st=" + st2 + " req=" + req2);
    }
    long[] refuse = {
      (long) Integer.MAX_VALUE + 1L,
      (long) Integer.MIN_VALUE - 1L,
      1L << 40,
      -(1L << 40),
      Long.MAX_VALUE,
      Long.MIN_VALUE,
    };
    for (long v : refuse) {
      Scheduler se = new Scheduler(1);
      Fiber fe = boundFiber(se);
      expectRefused("exit-cint-refuse-" + v,
          () -> RuntimeExitOps.shutdownAndExit(fe, v, 0L), "code");
      check("exit-cint-refuse-" + v + "-unpublished", se.exitRequest == null,
          "refused publish still published: " + se.exitRequest);
      Scheduler ss = new Scheduler(1);
      Fiber fs = boundFiber(ss);
      expectRefused("signal-cint-refuse-" + v,
          () -> RuntimeExitOps.shutdownAndSignal(fs, v, 0L), "sig");
      check("signal-cint-refuse-" + v + "-unpublished", ss.exitRequest == null,
          "refused publish still published: " + ss.exitRequest);
    }
  }

  private static void overtake() {
    Scheduler s = new Scheduler(1);
    Fiber f = boundFiber(s);
    RuntimeExitOps.shutdownAndExit(f, 7L, 0L);
    RuntimeExitOps.shutdownAndExit(f, 9L, 1L);
    RuntimeExitControl.Request req = s.exitRequest;
    check("overtake-same-kind",
        req != null && req.value() == 9 && req.fast()
            && req.kind() == RuntimeExitControl.Kind.EXIT,
        "req=" + req + " want later EXIT(9,fast)");

    Scheduler s2 = new Scheduler(1);
    Fiber f2 = boundFiber(s2);
    RuntimeExitOps.shutdownAndExit(f2, 3L, 0L);
    RuntimeExitOps.shutdownAndSignal(f2, 15L, 0L);
    RuntimeExitControl.Request req2 = s2.exitRequest;
    check("overtake-exit-then-signal",
        req2 != null && req2.value() == 15 && !req2.fast()
            && req2.kind() == RuntimeExitControl.Kind.SIGNAL,
        "req=" + req2 + " want later SIGNAL(15,safe)");

    Scheduler s3 = new Scheduler(1);
    Fiber f3 = boundFiber(s3);
    RuntimeExitOps.shutdownAndSignal(f3, 2L, 1L);
    RuntimeExitOps.shutdownAndExit(f3, 0L, 0L);
    RuntimeExitControl.Request req3 = s3.exitRequest;
    check("overtake-signal-then-exit",
        req3 != null && req3.value() == 0 && !req3.fast()
            && req3.kind() == RuntimeExitControl.Kind.EXIT,
        "req=" + req3 + " want later EXIT(0,safe)");
  }

  private static void signalKind() {
    long[] sigs = {1L, 2L, 9L, 15L};
    for (long sig : sigs) {
      Scheduler s = new Scheduler(1);
      Fiber f = boundFiber(s);
      int st = RuntimeExitOps.shutdownAndSignal(f, sig, 0L);
      RuntimeExitControl.Request req = s.exitRequest;
      boolean exact = req != null && req.value() == (int) sig;
      boolean noSynth = req == null || req.value() != 128 + (int) sig;
      check("signal-" + sig,
          st == Abi.EXIT_REQUEST && exact && noSynth
              && req.kind() == RuntimeExitControl.Kind.SIGNAL,
          "st=" + st + " req=" + req + " want SIGNAL(" + sig + ") exactly");
    }
  }

  private static void nullOwners() {
    expectRefused("exit-null-fiber",
        () -> RuntimeExitOps.shutdownAndExit(null, 0L, 0L), "fiber");
    expectRefused("signal-null-fiber",
        () -> RuntimeExitOps.shutdownAndSignal(null, 15L, 0L), "fiber");
    Fiber bareExit = new Fiber(Abi.DEFAULT_FUEL, 64, false);
    if (bareExit.scheduler != null) {
      throw new IllegalStateException("check setup: bare fiber unexpectedly bound");
    }
    final Fiber fe = bareExit;
    expectRefused("exit-null-scheduler",
        () -> RuntimeExitOps.shutdownAndExit(fe, 0L, 0L), "scheduler");
    Fiber bareSignal = new Fiber(Abi.DEFAULT_FUEL, 64, false);
    if (bareSignal.scheduler != null) {
      throw new IllegalStateException("check setup: bare fiber unexpectedly bound");
    }
    final Fiber fs = bareSignal;
    expectRefused("signal-null-scheduler",
        () -> RuntimeExitOps.shutdownAndSignal(fs, 15L, 0L), "scheduler");
  }

  public static void main(String[] args) {
    exitCodeMapping();
    fastFlag();
    cintBoundary();
    overtake();
    signalKind();
    nullOwners();
    System.out.println(
        "RuntimeExitOpsCheck: passed=" + passed + " failed=" + FAILURES.size()
            + " (no exit performed; still alive)");
    if (!FAILURES.isEmpty()) {
      System.out.println("failures: " + FAILURES);
      System.exit(1);
    }
  }
}
