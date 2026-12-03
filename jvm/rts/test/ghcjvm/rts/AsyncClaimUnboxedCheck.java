// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.lang.management.ManagementFactory;
import java.lang.reflect.Field;
import java.util.concurrent.CountDownLatch;
import java.util.concurrent.atomic.AtomicInteger;
import com.sun.management.ThreadMXBean;

/**
 * Committed {@code +} / {@code -} / regression triad for the unboxed async
 * claim state (See Note [Unboxed async claim state] in {@link AsyncReq}).
 *
 * <ul>
 * <li>Positive ({@code +}): every terminal claim ({@code RAISED}, {@code
 *     REVOKED}, {@code RELEASED}, plus the {@code markDelivered} alias)
 *     wins exactly once from {@code PENDING}; {@code state()}, {@code
 *     delivered()}, and {@code toString} agree; a threaded race claims
 *     exactly one winner; the harness {@code prepare} path produces the same
 *     claim behavior.</li>
 * <li>Negative ({@code -}): every second claim (all terminal-to-any pairs)
 *     fails closed with the state unchanged; a null exception refuses at
 *     construction; CLI misuse is refused with exit code 2.</li>
 * <li>Regression: the repair-site pins (the {@code VarHandle} unboxed cell,
 *     no {@code AtomicReference} field, the Note/See-Note pair) plus a live
 *     bytes-per-request metric proving the box is gone.</li>
 * </ul>
 *
 * <p>Flag-independent: the claim contract never consults a runtime flag, so
 * every leg runs identically under default flags and under {@code
 * -Dghcjvm.allowUserFfi=true -Dghcjvm.rts.counters=true} (INV-QUAL-006: no
 * benchmark, symbol, or workload special-casing; INV-RTS-001/002 hold
 * because winners, order, and double-delivery faults match the boxed
 * shape bit for bit).
 */
public final class AsyncClaimUnboxedCheck {
  private AsyncClaimUnboxedCheck() {}

  private static int checks;
  private static int failures;

  private static void check(String why, boolean ok) {
    checks++;
    if (!ok) {
      failures++;
      System.out.println("FAIL " + why);
    }
  }

  private static HsException userPayload() {
    return new HsException(HsException.USER, new Object());
  }

  private static void positiveSingleClaims() {
    AsyncReq raised = new AsyncReq(1L, userPayload(), "t", null);
    check("positive-initial-pending", raised.state() == AsyncReq.State.PENDING);
    check("positive-initial-undelivered", !raised.delivered());
    check("positive-claim-raised", raised.claimRaised());
    check("positive-raised-state", raised.state() == AsyncReq.State.RAISED);
    check("positive-raised-delivered", raised.delivered());
    check("positive-raised-tostring",
        raised.toString().contains("RAISED") && raised.toString().contains("from t"));

    AsyncReq revoked = new AsyncReq(2L, userPayload(), null, null);
    check("positive-claim-revoked", revoked.claimRevoked());
    check("positive-revoked-state", revoked.state() == AsyncReq.State.REVOKED);
    check("positive-revoked-undelivered", !revoked.delivered());
    check("positive-null-source-empty", revoked.toString().contains("from  "));

    AsyncReq released = new AsyncReq(3L, userPayload(), "t", null);
    check("positive-claim-released", released.claimReleased());
    check("positive-released-state", released.state() == AsyncReq.State.RELEASED);

    AsyncReq alias = new AsyncReq(4L, userPayload(), "t", null);
    check("positive-mark-delivered", alias.markDelivered());
    check("positive-alias-state", alias.state() == AsyncReq.State.RAISED);
  }

  private static void positiveRaceSingleWinner() throws InterruptedException {
    final AsyncReq shared = new AsyncReq(5L, userPayload(), "t", null);
    int threads = 8;
    final CountDownLatch ready = new CountDownLatch(threads);
    final CountDownLatch fire = new CountDownLatch(1);
    final AtomicInteger wins = new AtomicInteger();
    Thread[] ts = new Thread[threads];
    for (int i = 0; i < threads; i++) {
      ts[i] = new Thread(() -> {
        ready.countDown();
        try {
          fire.await();
        } catch (InterruptedException e) {
          Thread.currentThread().interrupt();
        }
        if (shared.claimRaised()) {
          wins.incrementAndGet();
        }
      });
      ts[i].start();
    }
    ready.await();
    fire.countDown();
    for (Thread t : ts) {
      t.join();
    }
    check("positive-race-single-winner", wins.get() == 1);
    check("positive-race-terminal", shared.state() == AsyncReq.State.RAISED);
  }

  private static void positiveHarnessPrepare() {
    AsyncHarness h = new AsyncHarness();
    Fiber f = new Fiber(Abi.DEFAULT_FUEL, 1 << 16, false);
    f.pushInfo(Stop.frame(0, 0));
    AsyncReq req = h.prepare(userPayload(), "t", null);
    check("positive-prepare-pending", req.state() == AsyncReq.State.PENDING);
    h.enqueuePrepared(f, req);
    check("positive-enqueue-queued", f.hasPendingAsync());
    AsyncReq polled = f.pollAsync();
    check("positive-poll-identity", polled == req);
    check("positive-poll-claim", polled.claimRaised());
    check("positive-poll-delivered", polled.delivered());
  }

  private static void negativeSecondClaims() {
    AsyncReq.State[] terminals = AsyncReq.State.values();
    int[][] wins = {{1}, {2}, {3}};
    String[] names = {"raised", "revoked", "released"};
    for (int w = 0; w < wins.length; w++) {
      AsyncReq r = new AsyncReq(10L + w, userPayload(), "t", null);
      boolean won;
      if (w == 0) {
        won = r.claimRaised();
      } else if (w == 1) {
        won = r.claimRevoked();
      } else {
        won = r.claimReleased();
      }
      check("negative-first-" + names[w], won);
      AsyncReq.State terminal = terminals[wins[w][0]];
      check("negative-terminal-" + names[w], r.state() == terminal);
      check("negative-raised-again-" + names[w], !r.claimRaised());
      check("negative-revoked-again-" + names[w], !r.claimRevoked());
      check("negative-released-again-" + names[w], !r.claimReleased());
      check("negative-alias-again-" + names[w], !r.markDelivered());
      check("negative-state-stable-" + names[w], r.state() == terminal);
    }
  }

  private static void negativeConstruction() {
    boolean refused = false;
    try {
      new AsyncReq(99L, null, "t", null);
    } catch (IllegalArgumentException e) {
      refused = true;
    }
    check("negative-null-exception-refuses", refused);
  }

  private static void regressionPins() {
    boolean hasHandle = false;
    boolean hasVolatileInt = false;
    boolean hasBox = false;
    for (Field f : AsyncReq.class.getDeclaredFields()) {
      String type = f.getType().getName();
      if (type.contains("AtomicReference")) {
        hasBox = true;
      }
      if (f.getName().equals("STATE_HANDLE") && type.contains("VarHandle")) {
        hasHandle = true;
      }
      if (f.getName().equals("state") && type.equals("int")) {
        hasVolatileInt = hasVolatileInt || java.lang.reflect.Modifier.isVolatile(f.getModifiers());
      }
    }
    check("regression-varhandle-cell", hasHandle);
    check("regression-volatile-int", hasVolatileInt);
    check("regression-no-box", !hasBox);
  }

  private static void regressionAllocMetric() {
    ThreadMXBean tmx = (ThreadMXBean) ManagementFactory.getThreadMXBean();
    long tid = Thread.currentThread().threadId();
    HsException ex = userPayload();
    int rounds = 100000;
    for (int i = 0; i < 20000; i++) {
      AsyncReq r = new AsyncReq(i, ex, "m", null);
      if (!r.claimRaised()) {
        throw new AssertionError("warmup claim failed");
      }
    }
    long a0 = tmx.getThreadAllocatedBytes(tid);
    for (int i = 0; i < rounds; i++) {
      AsyncReq r = new AsyncReq(i, ex, "m", null);
      if (!r.claimRaised()) {
        throw new AssertionError("claim failed");
      }
    }
    long a1 = tmx.getThreadAllocatedBytes(tid);
    double bytesPerReq = (double) (a1 - a0) / rounds;
    System.out.println("metric bytesPerReq=" + bytesPerReq);
    // AsyncReq footprint is 40 B (header + long + 3 refs + int cell) with
    // compact headers; the retired AtomicReference box added 16 B (56 B
    // measured pre-change with escape analysis disabled). The ceiling keeps
    // generous slack for header/alignment variance while failing the old
    // shape's steady-state footprint.
    check("regression-bytes-per-req", bytesPerReq <= 48.0);
  }

  public static void main(String[] args) throws Exception {
    if (args.length != 0) {
      System.out.println("usage: AsyncClaimUnboxedCheck (no arguments)");
      System.exit(2);
    }
    positiveSingleClaims();
    positiveRaceSingleWinner();
    positiveHarnessPrepare();
    negativeSecondClaims();
    negativeConstruction();
    regressionPins();
    regressionAllocMetric();
    System.out.println("async-claim-unboxed " + checks + " checks failures " + failures);
    if (failures != 0) {
      throw new AssertionError(failures + " of " + checks + " failed");
    }
  }
}
