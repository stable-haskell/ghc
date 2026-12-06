// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import com.sun.management.ThreadMXBean;
import java.lang.management.ManagementFactory;
import java.util.ArrayList;
import java.util.List;

/**
 * W164 P2 remediation pin (Class L, P2): steady-state allocation and O(1)
 * verdicts on the {@code catch#} / {@code throwTo} / {@code StmTxn} unwinding
 * and {@code Mask} / catch-frame push-pop fast paths.
 *
 * <p>Every leg below is a characterization of the audited optimal shape
 * (INV-QUAL-006 general, no benchmark or workload identity anywhere):
 *
 * <ul>
 *   <li>Uncontended {@code Mask} push/pop, {@code MVar} put/take, and the
 *   2-{@code TVar} {@code StmTxn} transfer commit allocate exactly zero
 *   bytes at steady state (first-touch banks/episodes/roots are warmed
 *   up; pooled roots, sticky episodes, and side-stack bundles absorb
 *   them in production).</li>
 *   <li>A 16-level {@code catch#}+{@code mask#} tower unwinds through the
 *   O(1) zero-update direct path ({@code unwindZeroUpdateFast == 1}) with
 *   the handler installed exactly once — no frame-by-frame walk, no
 *   scan+walk fallback.</li>
 *   <li>An {@code MVar} park cancelled the {@code throwTo} way settles
 *   {@code READY} with zero waiter residue and the sticky episode
 *   retained (no re-install per round).</li>
 *   <li>Negative legs: an empty-read-set retry aborts instead of parking
 *   (M9), and null {@code TVar} reads/writes refuse fail-closed.</li>
 * </ul>
 *
 * <p>See Note [W164 Catch-Unwind Fast-Path Envelope] in Fiber.
 *
 * <p>Run: {@code java -cp <rts>:<rts-test> ghcjvm.rts.W164CatchUnwindFastPathCheck}.
 */
public final class W164CatchUnwindFastPathCheck {
  private W164CatchUnwindFastPathCheck() {}

  private static final List<String> FAILURES = new ArrayList<>();
  private static int passed;

  private static final ThreadMXBean MX =
      (ThreadMXBean) ManagementFactory.getThreadMXBean();

  private static void check(String name, boolean ok, String detail) {
    System.out.println((ok ? "ok " : "FAIL ") + name + (ok ? "" : ": " + detail));
    if (ok) {
      passed++;
    } else {
      FAILURES.add(name);
    }
  }

  private static long allocatedNow() {
    return MX.getThreadAllocatedBytes(Thread.currentThread().threadId());
  }

  /**
   * Run {@code shape} until it stops allocating, then verify a measured
   * window allocates nothing. Early JVM warmup (class init, property
   * probes, first-touch pools) settles to an exact-zero steady state on
   * every fast path below; quiescence detection (two consecutive
   * zero-delta windows, bounded) keeps the pin deterministic without
   * hard-coding a warmup count. Fails when the shape never settles
   * (a genuine per-iteration leak) or the measured window allocates.
   */
  private static void checkZeroSteadyAlloc(String name, Runnable shape) {
    try {
      int quiet = 0;
      for (int b = 0; b < 50 && quiet < 2; b++) {
        long before = allocatedNow();
        for (int i = 0; i < 5_000; i++) {
          shape.run();
        }
        quiet = allocatedNow() - before == 0L ? quiet + 1 : 0;
      }
      if (quiet < 2) {
        check("w164: steady " + name + " settles", false, "never reached zero");
        return;
      }
      long before = allocatedNow();
      for (int i = 0; i < 20_000; i++) {
        shape.run();
      }
      long delta = allocatedNow() - before;
      check("w164: steady " + name + " zero-alloc", delta == 0L, "allocated=" + delta);
    } catch (AssertionError | RuntimeException problem) {
      check("w164: steady " + name, false, String.valueOf(problem));
    }
  }

  /** Handler that finishes: the tower unwind installs it exactly once. */
  private static final class DoneHandler extends Code {
    private final Info self = Info.block(this, 0, Abi.FUNCTION, "w164-handler", 0, 0, 0, 0);

    Info self() {
      return self;
    }

    @Override
    public int run(int label, Fiber f) {
      return Abi.DONE;
    }

    @Override
    public Info info(int label) {
      return self;
    }
  }

  /** Raises a fixed payload through the installed tower. */
  private static final class Raiser extends Code {
    private final Info self = Info.block(this, 0, Abi.FUNCTION, "w164-raiser", 0, 0, 0, 0);
    private final Object payload = new Object();

    Info self() {
      return self;
    }

    @Override
    public int run(int label, Fiber f) {
      return f.raiseUser(payload);
    }

    @Override
    public Info info(int label) {
      return self;
    }
  }

  private static final DoneHandler HANDLER = new DoneHandler();
  private static final Raiser RAISER = new Raiser();

  private static Fiber runningFiber() {
    Fiber f = new Fiber(Abi.DEFAULT_FUEL, 64, false);
    f.next = ContinueResume.frame();
    f.state = FiberState.RUNNING;
    return f;
  }

  // ------------------------------------------------------------ + positive

  /** Mask push/pop allocates nothing at steady state and restores the mask. */
  private static void maskPushPopZeroAlloc() {
    Fiber f = new Fiber(Abi.DEFAULT_FUEL, 1 << 20, false);
    checkZeroSteadyAlloc("mask push-pop", () -> {
      if (!MaskFrame.push(f, Abi.UNMASKED)) {
        throw new AssertionError("reserve failed");
      }
      f.mask = Abi.MASKED_INTERRUPTIBLE;
      MaskFrame.finishInline(f, f.stackDepthRefs(), null);
      if (f.mask != Abi.UNMASKED) {
        throw new AssertionError("mask=" + f.mask);
      }
    });
  }

  /** Uncontended MVar put/take allocates nothing at steady state. */
  private static void mvarPutTakeZeroAlloc() {
    MVar m = new MVar(StmTxn.NO_TRACE);
    Fiber f = runningFiber();
    Object v = new Object();
    checkZeroSteadyAlloc("mvar put-take", () -> {
      f.r[1] = v;
      if (m.put(f) != Abi.CONTINUE) {
        throw new AssertionError("put blocked");
      }
      if (m.take(f) != Abi.CONTINUE || f.r[0] != v) {
        throw new AssertionError("take blocked or value lost");
      }
    });
  }

  /** The 2-TVar bank transfer commits with zero steady-state allocation. */
  private static void stmPairZeroAlloc() {
    TVar a = new TVar(1000L, StmTxn.NO_TRACE);
    TVar b = new TVar(0L, StmTxn.NO_TRACE);
    Long minusOne = 999L;
    Long plusOne = 1L;
    Fiber f = runningFiber();
    checkZeroSteadyAlloc("stm pair", () -> {
      StmTxn txn = StmTxn.acquire(f, StmTxn.NO_TRACE);
      txn.read(a);
      txn.read(b);
      txn.write(a, minusOne);
      txn.write(b, plusOne);
      if (txn.finish(f, false) != StmTxn.Outcome.COMMITTED) {
        throw new AssertionError("abort");
      }
    });
  }

  /** A 16-level catch+mask tower unwinds through the O(1) direct path. */
  private static void towerTakesZeroUpdateFast() {
    Fiber f = new Fiber(Abi.DEFAULT_FUEL, 1 << 20, false);
    f.pushInfo(Stop.frame(0, 0));
    for (int i = 0; i < 16; i++) {
      if (!CatchFrame.push(f, HANDLER.self(), Abi.UNMASKED)) {
        check("w164: tower catch push", false, "reserve failed at " + i);
        return;
      }
      if (!MaskFrame.push(f, Abi.UNMASKED)) {
        check("w164: tower mask push", false, "reserve failed at " + i);
        return;
      }
    }
    f.mask = Abi.UNMASKED;
    f.next = RAISER.self();
    long fastBefore = f.unwindZeroUpdateFast;
    int st = Dispatcher.run(f);
    check("w164: tower unwinds to handler",
        st == Abi.DONE && f.faultMessage() == null,
        "st=" + st + " fault=" + f.faultMessage());
    check("w164: tower takes zero-update fast path",
        f.unwindZeroUpdateFast == fastBefore + 1,
        "fast=" + f.unwindZeroUpdateFast);
  }

  /** A throwTo-cancelled MVar park settles READY with zero residue. */
  private static void parkCancelSettlesClean() {
    MVar m = new MVar(StmTxn.NO_TRACE);
    Fiber taker = runningFiber();
    if (m.take(taker) != Abi.BLOCK || taker.state != FiberState.BLOCKED) {
      check("w164: take parks", false, "state=" + taker.state);
      return;
    }
    CancelResult out = taker.clearBlockForAsync();
    check("w164: throwTo cancel removes park",
        out == CancelResult.REMOVED, "result=" + out);
    check("w164: cancelled fiber ready with no residue",
        taker.state == FiberState.READY
            && taker.blockedOn == null
            && taker.waitToken == null
            && m.waiters() == 0,
        "state=" + taker.state + " blockedOn=" + taker.blockedOn);
  }

  // ------------------------------------------------------------ - negative

  /** An empty-read-set retry aborts instead of parking forever (M9). */
  private static void emptyRetryAborts() {
    StmTxn txn = new StmTxn(StmTxn.NO_TRACE);
    check("w164: neg empty retry aborts",
        txn.finish(runningFiber(), true) == StmTxn.Outcome.ABORTED,
        "empty retry parked");
  }

  /** Null TVar reads and writes refuse fail-closed with no log mutation. */
  private static void nullTvarRefuses() {
    StmTxn txn = new StmTxn(StmTxn.NO_TRACE);
    boolean readRefused = false;
    try {
      txn.read(null);
    } catch (NullPointerException expected) {
      readRefused = true;
    }
    boolean writeRefused = false;
    try {
      txn.write(null, new Object());
    } catch (NullPointerException expected) {
      writeRefused = true;
    }
    check("w164: neg null tvar refuses",
        readRefused && writeRefused,
        "readRefused=" + readRefused + " writeRefused=" + writeRefused);
  }

  public static void main(String[] args) {
    maskPushPopZeroAlloc();
    mvarPutTakeZeroAlloc();
    stmPairZeroAlloc();
    towerTakesZeroUpdateFast();
    parkCancelSettlesClean();
    emptyRetryAborts();
    nullTvarRefuses();
    if (!FAILURES.isEmpty()) {
      System.out.println("failed: " + FAILURES);
      System.exit(1);
    }
    System.out.println("w164-catch-unwind-fastpath-cases " + passed);
  }
}
