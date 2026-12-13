// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.util.concurrent.TimeUnit;

/** Test-only owner that runs the compiled safe-call entry on the production scheduler. */
public final class StrerrorHaskellBridge {
  private StrerrorHaskellBridge() {}

  public record Result(int status, boolean sameReference, long word, boolean nonempty,
      boolean terminated) {}

  private static final class Capture extends Code {
    private final Object live;
    private final int input;
    private boolean ran;
    private Result result;

    Capture(Object live, int input) {
      this.live = live;
      this.input = input;
    }

    Info frame() {
      return Info.block(this, 0, Abi.RETURN_POINT, "<strerror-haskell-capture>",
          2, 1, 2, 1);
    }

    @Override public int run(int label, Fiber f) {
      if (ran) throw new IllegalStateException("capture frame ran twice");
      ran = true;
      if (f.r[0] != live || f.w[0] != (long) input + 7L) {
        throw new AssertionError("compiled continuation lost live ref/word");
      }
      int status = (int) f.w[1];
      f.popR();
      f.popW();
      f.popW();
      f.popR();
      result = new Result(status, f.r[0] == live, f.w[0], false, false);
      return Abi.RETURN;
    }

    @Override public Info info(int label) { return frame(); }
  }

  public static Result run(Info entry, int errno, int input, NativeSegment buffer, Object live)
      throws Exception {
    if (entry == null || buffer == null || live == null) throw new IllegalArgumentException("inputs");
    Scheduler scheduler = new Scheduler(1);
    boolean bound = false;
    try {
      Fiber fiber = scheduler.newRoot(0, 100_000, 1024, true, entry, false);
      fiber.writeHandoffWord(0, errno);
      fiber.writeHandoffWord(1, input);
      fiber.writeHandoffRef(0, Addr.nativeAddr(buffer, 0));
      fiber.writeHandoffRef(1, live);
      Capture capture = new Capture(live, input);
      if (!fiber.reserve(2, 2)) throw new AssertionError("capture frame reserve failed");
      fiber.pushW(0);
      fiber.pushW(0);
      fiber.pushR(live);
      fiber.pushInfo(capture.frame());

      long deadline = System.nanoTime() + TimeUnit.SECONDS.toNanos(10);
      int steps = 0;
      boolean sawSafeBlock = false;
      while (fiber.state != FiberState.DONE && System.nanoTime() < deadline && steps < 100_000) {
        boolean dispatched = scheduler.stepCapability(0);
        bound = true;
        if (dispatched) {
          steps++;
          if (scheduler.rootDispatchStatus(fiber) == Abi.BLOCK) {
            // The worker is this compiled entry, whose sole blocking operation
            // is the registered SAFE strerror call. The scheduler records BLOCK
            // before it drains ingress, so this remains reliable if the lane
            // completes before control returns here.
            sawSafeBlock = true;
            if (fiber.state == FiberState.BLOCKED) {
              if (!(fiber.blockedOn instanceof StrerrorOps.StrerrorLane)) {
                throw new AssertionError("compiled SAFE call blocked on an unexpected resource");
              }
              RootSnapshot snapshot = new RootSnapshot.Builder().addFiber(fiber).build();
              if (snapshot.fibers().size() != 1
                  || snapshot.fibers().get(0).park != RootSnapshot.ParkClass.ALWAYS_LIVE) {
                throw new AssertionError("SAFE strerror roots were not ALWAYS_LIVE");
              }
            }
          }
        }
        if (!dispatched) Thread.sleep(1);
      }
      if (fiber.state != FiberState.DONE) throw new AssertionError("compiled safe call did not finish");
      if (!sawSafeBlock) throw new AssertionError("compiled safe call never returned BLOCK");
      if (fiber.faultMessage() != null) throw new AssertionError("compiled safe call fault: " + fiber.faultMessage());
      if (!capture.ran || capture.result == null) throw new AssertionError("return continuation missing");
      int status = capture.result.status();
      int first = buffer.getByte(0) & 0xff;
      boolean nonempty = first != 0 && first != 0xa5;
      boolean terminated = false;
      for (int i = 0; i < 512; i++) {
        if (buffer.getByte(i) == 0) { terminated = true; break; }
      }
      return new Result(status, capture.result.sameReference(), capture.result.word(), nonempty, terminated);
    } finally {
      if (bound) scheduler.unbindCarrier(0);
      scheduler.shutdown();
    }
  }
}
