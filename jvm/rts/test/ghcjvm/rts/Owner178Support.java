// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import static ghcjvm.rts.AdjWake129Support.req;

import java.util.concurrent.CountDownLatch;
import java.util.concurrent.TimeUnit;

/** Thread/latch helpers for the own178 owner-poll schedule checks. */
final class Owner178Support {
  private Owner178Support() {}

  /** Start a case body on its own thread, capturing any failure. */
  static Thread spawn(AdjWake129Support.Case body, Throwable[] err) {
    Thread t = new Thread(() -> {
      try {
        body.run();
      } catch (Throwable e) {
        err[0] = e;
      }
    });
    t.start();
    return t;
  }

  /** Join with a hard bound; a live thread or captured failure refuses. */
  static void joinOk(Thread t, Throwable[] err, String what) throws Throwable {
    t.join(10000L);
    req(!t.isAlive() && err[0] == null, what + " err=" + err[0]);
  }

  /** Bounded latch await used as a deterministic schedule barrier. */
  static void await(CountDownLatch latch, String what) throws Throwable {
    req(latch.await(10L, TimeUnit.SECONDS), what);
  }
}
