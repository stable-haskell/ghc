// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.util.concurrent.CountDownLatch;
import java.util.concurrent.TimeUnit;
import java.util.concurrent.atomic.AtomicInteger;
import java.util.concurrent.atomic.AtomicReference;

/**
 * Old-API-only executing-migration witness for D-015, factored from
 * {@code MigrationOwnershipCheck} leg (a).
 *
 * <p>This file deliberately uses only pre-6ade RTS APIs (no deferred-migration
 * token or queue APIs): the parent RED step builds ONLY this reproducer against the
 * old RTS sources, where it must FAIL (the old immediate-commit
 * {@code migrate} moves the fiber mid-dispatch, so the still-on-source
 * assertions go red). Against the corrected sources the same witness PASSES
 * (the request defers to the owner boundary). New-API legs stay inapplicable
 * on old sources; that inapplicability is labeled here and is NOT claimed as
 * a semantic RED.
 *
 * <p>Callable both from {@code MigrationOwnershipCheck.main} (via
 * {@link #checkExecutingMigration}) and standalone ({@link #main}).
 */
public final class MigrationExecutingRepro {
  private MigrationExecutingRepro() {}

  static final long WAIT_MILLIS = 10_000L;

  private static int checks;

  static void check(String name, boolean condition, String detail) {
    checks++;
    if (!condition) {
      throw new AssertionError(name + ": " + detail);
    }
    System.out.println("PASS " + name);
  }

  /** Stays inside dispatch until released (latch variant, bounded wait). */
  static final class GateBody extends Code {
    final AtomicInteger executions = new AtomicInteger();
    final CountDownLatch entered = new CountDownLatch(1);
    final CountDownLatch release = new CountDownLatch(1);
    final Info self = Info.thunk(this, 0, "mig-exec-gate");

    @Override
    public int run(int label, Fiber f) {
      executions.incrementAndGet();
      entered.countDown();
      try {
        if (!release.await(WAIT_MILLIS, TimeUnit.MILLISECONDS)) {
          return f.fault("mig-exec-gate: release timeout");
        }
      } catch (InterruptedException interrupted) {
        Thread.currentThread().interrupt();
        return f.fault("mig-exec-gate: interrupted");
      }
      return Abi.DONE;
    }

    @Override
    public Info info(int label) {
      return self;
    }
  }

  static void joinBounded(Thread worker) throws InterruptedException {
    worker.join(WAIT_MILLIS);
    if (worker.isAlive()) {
      worker.interrupt();
      throw new AssertionError(worker.getName() + " exceeded bounded join");
    }
  }

  static int runqOccurrences(Scheduler s, int cap, Fiber f) {
    synchronized (RtsLock.LOCK) {
      int n = 0;
      for (Fiber g : s.caps.get(cap).runq) {
        if (g == f) {
          n++;
        }
      }
      return n;
    }
  }

  static void unbindQuietly(Scheduler s, int cap) {
    try {
      s.unbindCarrier(cap);
    } catch (RuntimeException ignored) {
      // Already unbound; bindings stay clean either way.
    }
  }

  /**
   * Executing-code migrate: while the body runs inside dispatch on cap0, a
   * migrate request must leave cap and both run queues unchanged until the
   * owner boundary; the destination must never execute or duplicate the
   * fiber. Old sources commit immediately and go RED here; corrected sources
   * defer and pass.
   */
  public static void checkExecutingMigration() throws InterruptedException {
    checks = 0;
    Scheduler s = new Scheduler(2);
    Fiber f = s.newFiber(0);
    GateBody body = new GateBody();
    f.next = body.self;
    AtomicReference<Throwable> failure = new AtomicReference<>();
    Thread stepper = new Thread(() -> {
      try {
        s.stepCapability(0);
      } catch (Throwable thrown) {
        failure.set(thrown);
      } finally {
        unbindQuietly(s, 0);
      }
    }, "mig-exec-stepper");
    stepper.setDaemon(true);
    stepper.start();
    // The entered-await, pre asserts, migrate call, and post asserts ALL sit
    // inside one gate try whose OUTER finally unconditionally releases the
    // stepper gate: a failure/timeout/assertion/interruption at ANY
    // post-start point still releases. The bounded join below runs OUTSIDE
    // any lock with cleanup suppressed under the primary gate failure.
    Throwable gateFailure = null;
    try {
      check("body entered dispatch",
          body.entered.await(WAIT_MILLIS, TimeUnit.MILLISECONDS), "latch");
      synchronized (RtsLock.LOCK) {
        check("executing cap still 0", f.capId == 0, "capId=" + f.capId);
        check("executing off dest runq", runqOccurrences(s, 1, f) == 0, "duplicated");
      }
      s.migrate(f, 1);
      synchronized (RtsLock.LOCK) {
        check("migrate during dispatch leaves cap", f.capId == 0,
            "capId=" + f.capId);
        check("migrate during dispatch leaves source runq",
            runqOccurrences(s, 0, f) == 0, "requeued on source");
        check("migrate during dispatch leaves dest runq",
            runqOccurrences(s, 1, f) == 0, "executed/duplicated on dest");
      }
    } catch (RuntimeException | Error | InterruptedException gateThrown) {
      gateFailure = gateThrown;
    } finally {
      body.release.countDown();
    }
    try {
      joinBounded(stepper);
    } catch (RuntimeException | Error | InterruptedException cleanupThrown) {
      if (gateFailure != null) {
        gateFailure.addSuppressed(cleanupThrown);
      } else {
        gateFailure = cleanupThrown;
      }
    } finally {
      unbindQuietly(s, 1);
    }
    if (gateFailure instanceof InterruptedException interrupted) {
      throw interrupted;
    }
    if (gateFailure instanceof RuntimeException gateRuntime) {
      throw gateRuntime;
    }
    if (gateFailure instanceof Error gateError) {
      throw gateError;
    }
    check("stepper clean", failure.get() == null, String.valueOf(failure.get()));
    check("single execution", body.executions.get() == 1, "n=" + body.executions.get());
    check("fiber DONE", f.state == FiberState.DONE, "state=" + f.state);
    check("no destination dispatch", !s.stepCapability(1), "dispatched after DONE");
    unbindQuietly(s, 1);
    check("still single execution", body.executions.get() == 1, "n=" + body.executions.get());
  }

  /** Standalone entry: runs only the old-API witness, fails loud on red. */
  public static void main(String[] args) throws Exception {
    try {
      checkExecutingMigration();
    } catch (AssertionError | RuntimeException failed) {
      System.err.println("MIGRATION EXECUTING REPRO FAILED: " + failed.getMessage());
      System.exit(1);
      return;
    }
    System.out.println("ok migration-executing-repro (" + checks + " checks)");
  }
}
