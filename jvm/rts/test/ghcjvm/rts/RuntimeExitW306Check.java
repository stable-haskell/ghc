// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.io.ByteArrayOutputStream;
import java.io.PrintStream;
import java.nio.charset.StandardCharsets;
import java.util.ArrayList;
import java.util.List;
import java.util.concurrent.atomic.AtomicBoolean;
import java.util.concurrent.atomic.AtomicInteger;

/**
 * W306 slot-07 triad for RuntimeExit / TopHandler exit parity.
 *
 * <p>Regression legs (fail pre-fix): (1) TopHandlerOps read racing an
 * install/release churn must never surface a stale-root REFUSED for a
 * snapshot that was merely superseded; (2) RtsErrorAndMonadOps
 * debugBelch must degrade to the literal format when an argument's
 * rendering throws, never crash the diagnostic path; (3) HsException
 * stampRaiseSite must tolerate a frame list containing null instead of
 * throwing from List.copyOf on the raise path. RuntimeExitOps refusal
 * precedence (range before shape) is the frozen byte-exact contract
 * pinned by PerfRtsRuntimeMiscB3Check and is asserted as a positive.
 *
 * <p>Run: {@code java -cp <rts-classes> ghcjvm.rts.RuntimeExitW306Check}.
 */
public final class RuntimeExitW306Check {
  private RuntimeExitW306Check() {}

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

  private static Scheduler sched() {
    return new Scheduler(1);
  }

  private static Weak weakOf(Scheduler s, Fiber owner) {
    Fiber f = s.newFiber(0);
    ThreadId tid = ThreadId.forFiber(f);
    int st = Weak.mkNoFinalizer(owner, tid, tid);
    if (st == Abi.FAULT || owner.r[0] == null) {
      throw new IllegalStateException("check setup: mkNoFinalizer st=" + st);
    }
    return (Weak) owner.r[0];
  }

  private static String refusedMsg(Runnable r) {
    try {
      r.run();
      return "<no-throw>";
    } catch (RuntimeException e) {
      return String.valueOf(e.getMessage());
    }
  }

  private static void exitParity() {
    Scheduler s = sched();
    Fiber f = s.newFiber(0);
    int st = RuntimeExitOps.shutdownAndExit(f, 42L, 0L);
    check("pos-exit-42", st == Abi.EXIT_REQUEST && s.exitRequest != null
        && s.exitRequest.value() == 42 && s.exitRequest.kind() == RuntimeExitControl.Kind.EXIT
        && !s.exitRequest.fast(), "req=" + s.exitRequest);
    Scheduler s2 = sched();
    Fiber f2 = s2.newFiber(0);
    int st2 = RuntimeExitOps.shutdownAndSignal(f2, 15L, -1L);
    check("pos-signal-15-fast", st2 == Abi.EXIT_REQUEST && s2.exitRequest != null
        && s2.exitRequest.value() == 15 && s2.exitRequest.fast()
        && s2.exitRequest.kind() == RuntimeExitControl.Kind.SIGNAL, "req=" + s2.exitRequest);
    // Frozen refusal precedence (pinned byte-exact by PerfRtsRuntimeMiscB3Check):
    // the C-int range refusal fires before the fiber/scheduler shape.
    Fiber bare = new Fiber(Abi.DEFAULT_FUEL, 64, false);
    String m1 = refusedMsg(() -> RuntimeExitOps.shutdownAndExit(bare, (long) Integer.MAX_VALUE + 1L, 0L));
    check("pos-exit-range-first", m1.equals("REFUSED shutdownHaskellAndExit: code out of signed C int range: 2147483648"),
        "msg=" + m1);
    String m2 = refusedMsg(() -> RuntimeExitOps.shutdownAndSignal(bare, 9L, 0L));
    check("pos-exit-nullsched", m2.contains("null scheduler"), "msg=" + m2);
    // Negative: range refusal still fires (and publishes nothing) on a bound fiber.
    Scheduler s3 = sched();
    Fiber f3 = s3.newFiber(0);
    String m3 = refusedMsg(() -> RuntimeExitOps.shutdownAndExit(f3, 1L << 40, 0L));
    check("neg-exit-range-unpublished", m3.contains("code") && s3.exitRequest == null, "msg=" + m3);
    String m4 = refusedMsg(() -> new RuntimeExitControl.Request(1, false, null));
    check("neg-request-null-kind", m4.contains("kind"), "msg=" + m4);
  }

  private static void topHandlerRoot() throws Exception {
    TopHandlerOps.resetForTest();
    check("pos-top-empty-null", TopHandlerOps.readMainThread() == null, "root set");
    Scheduler s = sched();
    Fiber owner = s.newFiber(0);
    Weak w = weakOf(s, owner);
    TopHandlerOps.installMainThread(w);
    check("pos-top-install-read", TopHandlerOps.readMainThread() != null
        && TopHandlerOps.hasMainThreadRoot(), "root=" + TopHandlerOps.readMainThread());
    String m = refusedMsg(() -> TopHandlerOps.installMainThread("not-a-weak"));
    check("neg-top-nonweak", m.contains("non-Weak") && TopHandlerOps.readMainThread() != null,
        "msg=" + m);
    // Regression: readers racing install/release churn never see stale REFUSED.
    AtomicBoolean done = new AtomicBoolean(false);
    AtomicInteger stale = new AtomicInteger();
    AtomicInteger reads = new AtomicInteger();
    Weak w2 = weakOf(s, owner);
    Thread writer = new Thread(() -> {
      for (int i = 0; i < 4000; i++) {
        TopHandlerOps.installMainThread(i % 2 == 0 ? w : w2);
        TopHandlerOps.releaseMainThread();
      }
      // Ensure the reader actually raced the churn on a loaded host
      // (the writer can otherwise finish before the reader is scheduled).
      while (reads.get() < 200) {
        Thread.yield();
      }
      TopHandlerOps.installMainThread(w);
      done.set(true);
    });
    Thread reader = new Thread(() -> {
      while (!done.get()) {
        try {
          TopHandlerOps.readMainThread();
          reads.incrementAndGet();
        } catch (IllegalStateException e) {
          if (String.valueOf(e.getMessage()).contains("stale")) {
            stale.incrementAndGet();
          }
        }
      }
    });
    writer.start();
    reader.start();
    writer.join(60000);
    reader.join(60000);
    check("reg-top-read-race", !writer.isAlive() && !reader.isAlive() && stale.get() == 0
        && reads.get() > 100, "stale=" + stale.get() + " reads=" + reads.get());
    TopHandlerOps.releaseMainThread();
    TopHandlerOps.releaseMainThread();
    check("neg-top-release-idem", TopHandlerOps.readMainThread() == null
        && !TopHandlerOps.hasMainThreadRoot(), "root set after release");
    String m2 = refusedMsg(() -> TopHandlerOps.replaceMainThread(w));
    check("neg-top-replace-empty", m2.contains("no main-thread root"), "msg=" + m2);
  }

  private static final class Thrower {
    @Override public String toString() {
      throw new IllegalStateException("boom-render");
    }
  }

  private static void diagnosticsAndCarriers() {
    PrintStream origErr = System.err;
    ByteArrayOutputStream cap = new ByteArrayOutputStream();
    System.setErr(new PrintStream(cap, true, StandardCharsets.UTF_8));
    String belchMsg;
    try {
      RtsErrorAndMonadOps.debugBelch("val=%s end", new Thrower());
      belchMsg = "<no-throw>";
    } catch (RuntimeException e) {
      belchMsg = "threw:" + e.getMessage();
    } finally {
      System.setErr(origErr);
    }
    String got = cap.toString(StandardCharsets.UTF_8);
    check("reg-belch-throwing-arg", belchMsg.equals("<no-throw>") && got.contains("val=%s end"),
        "msg=" + belchMsg + " out=[" + got + "]");
    String m = refusedMsg(() -> RtsErrorAndMonadOps.debugBelch(null));
    check("neg-belch-null-fmt", m.equals("fmt"), "msg=" + m);

    HsException ex = new HsException(HsException.USER, "p");
    List<String> frames = new ArrayList<>();
    frames.add("main");
    frames.add(null);
    String stampMsg;
    try {
      ex.stampRaiseSite(null, frames);
      stampMsg = "<no-throw>";
    } catch (RuntimeException e) {
      stampMsg = "threw:" + e;
    }
    check("reg-stamp-null-frame", stampMsg.equals("<no-throw>") && ex.raiseFrames() == null
        && ex.raiseCcs() == CostCentreStack.EMPTY, "msg=" + stampMsg + " frames=" + ex.raiseFrames());
    HsException ex2 = new HsException(HsException.USER, "p");
    ex2.stampRaiseSite(null, List.of("a", "b"));
    check("pos-stamp-frames", List.of("a", "b").equals(ex2.raiseFrames()), "frames=" + ex2.raiseFrames());

    check("pos-placeholders-identity", RtsExceptions.stackOverflow() == RtsExceptions.stackOverflow()
        && RtsExceptions.divZero() == RtsExceptions.divZero()
        && RtsExceptions.stackOverflow() != RtsExceptions.divZero(), "identity drift");
    String rep = TopHandler.report("prog", RtsExceptions.stackOverflow());
    check("pos-top-report-stackoverflow",
        rep.equals("prog: Uncaught exception "
            + "ghc-internal:GHC.Internal.IO.Exception.SomeAsyncException:\n\nstack overflow\n"),
        "rep=[" + rep + "]");
    check("pos-hsexception-tags", HsException.STACK_OVERFLOW.equals(new HsException(
        HsException.STACK_OVERFLOW, RtsExceptions.stackOverflow()).tag()), "tag drift");
  }

  public static void main(String[] args) throws Exception {
    exitParity();
    topHandlerRoot();
    diagnosticsAndCarriers();
    System.out.println("RuntimeExitW306Check: passed=" + passed + " failed=" + FAILURES.size());
    if (!FAILURES.isEmpty()) {
      System.out.println("failures: " + FAILURES);
      System.exit(1);
    }
  }
}
