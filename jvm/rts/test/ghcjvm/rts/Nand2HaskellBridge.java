// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.util.ArrayList;
import java.util.List;

/**
 * Test-only owned-Scheduler driver for the compiled fetchNand entry.
 *
 * <p>STATUS: blocked-on-nand-adoption. NAND registration (Specs, handler,
 * Loader rows, inventory, Make leaf, memory-order row) is Main-owned and
 * still pending; this consumer routes strictly through the normal linked
 * {@code Nand2Entry.entry} closure, so it qualifies unmodified once the
 * coordinator-owned D5 NAND integration lands.
 *
 * <p>Worker shape (bound from {@code Nand2Entry.hs} / {@code Nand2Slice.hs},
 * nothing invented): the linked entry is {@code entry :: Int# -> Int#}
 * (arity 1, {@code [int] -> [int]}); each arm takes one {@code Int#}
 * selector, and the fold for that arm is the single {@code Int#} result.
 * Selectors 0-24 dispatch to the 25 slice workers (heap/pinned/nonzero-index
 * array singles, live pinned Addr singles, sequential doubles, sentinel
 * workers); selector 25 exercises the {@code 987654321#} default probe.
 * Rows are {@code "<selector> <fold>"} to match {@code Nand2NativeMain.hs}
 * ({@code mapM_ observe [0 .. 25]}) byte for byte.
 */
public final class Nand2HaskellBridge {
  private Nand2HaskellBridge() {}

  /** Oracle row count: selectors 0-25 (25 arms plus the default-arm probe). */
  private static final int ARM_COUNT = 26;

  private static void driveToDone(Scheduler scheduler, Fiber fiber, int selector) {
    for (int round = 0; round < 500; round++) {
      scheduler.stepCapability(0);
      if (fiber.state == FiberState.DONE) {
        return;
      }
    }
    throw new AssertionError("nand2 arm " + selector + " exceeded 500 scheduler rounds: "
        + fiber.summary());
  }

  private static void releaseCarriersAndShutdown(Scheduler scheduler, Throwable primary) {
    for (int cap = 0; cap < scheduler.caps.size(); cap++) {
      scheduler.unbindCarrier(cap);
    }
    try {
      scheduler.shutdown();
    } catch (RuntimeException | Error cleanup) {
      if (primary != null) {
        primary.addSuppressed(cleanup);
      } else {
        throw cleanup;
      }
    }
  }

  /**
   * Run the actual linked entry closure once per selector on an owned
   * checking Scheduler and return the 26 oracle-shaped rows.
   *
   * <p>Each arm runs on a fresh checking root fiber ({@code checking=true});
   * the scheduler's DONE arm preserves the result register, so the fold is
   * read from {@code w[0]} exactly as the direct-Dispatcher Stop-frame idiom
   * does, after asserting a clean finish (no fault, no raise).
   */
  public static List<String> run(Info nand2Entry) {
    if (nand2Entry == null) {
      throw new IllegalArgumentException("entry");
    }
    Scheduler scheduler = new Scheduler(1);
    Throwable primary = null;
    try {
      List<String> rows = new ArrayList<>(ARM_COUNT);
      for (int selector = 0; selector < ARM_COUNT; selector++) {
        Fiber fiber = scheduler.newRoot(0, 100_000, 1000, true, nand2Entry, false);
        fiber.popR();
        fiber.pushInfo(Stop.frame(1, 0));
        fiber.writeHandoffWord(0, selector);
        driveToDone(scheduler, fiber, selector);
        if (fiber.faultMessage() != null || fiber.raised != null) {
          throw new AssertionError("nand2 arm " + selector + " did not finish cleanly: "
              + fiber.summary());
        }
        rows.add(selector + " " + fiber.readHandoffWord(0));
      }
      return List.copyOf(rows);
    } catch (RuntimeException | Error failure) {
      primary = failure;
      throw failure;
    } finally {
      releaseCarriersAndShutdown(scheduler, primary);
    }
  }
}
