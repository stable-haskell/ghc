// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

/**
 * Test-only bridge to a real linked pure Int# -> Int# entry.
 *
 * <p>Every call owns a fresh checking Scheduler and root. Scheduler retains
 * DONE roots; each call closes its own owner, with no retained register banks
 * or explicit stacks between the six prompt observations.
 * No compiler/runtime execution has yet qualified this source preparation.
 */
public final class PromptHaskellBridge implements AutoCloseable {
  private static final long FUEL = 100_000;
  private static final int STACK_LIMIT = 1000;
  private static final int MAX_DISPATCHES = 500;
  private boolean closed;

  public PromptHaskellBridge() {}

  /** A real one-word, zero-reference bottom return frame, not an entry mock. */
  private static final class ResultFrame extends Code {
    private final Info frame = Info.block(this, 0, Abi.STOP, "<prompt-result>", 1, 0, 0, 0);
    private boolean returned;
    private long value;

    @Override public int run(int label, Fiber fiber) {
      if (label != 0 || returned || fiber.topInfo() != frame
          || fiber.stackDepthWords() != 0 || fiber.stackDepthRefs() != 1) {
        return fiber.fault("invalid or repeated prompt result frame");
      }
      value = fiber.w[0];
      returned = true;
      fiber.popR();
      return Abi.DONE;
    }

    @Override public int unwind(Fiber fiber) {
      fiber.popR();
      return fiber.uncaught();
    }

    @Override public Info info(int label) {
      if (label != 0) {
        throw new IllegalArgumentException("result-frame label " + label);
      }
      return frame;
    }
  }

  private static AssertionError failure(long selector, String message) {
    return new AssertionError("FAIL prompt selector=" + selector + " " + message);
  }

  private static void cleanup(Scheduler scheduler, Throwable primary) {
    Throwable pending = primary;
    try {
      scheduler.unbindCarrier(0);
    } catch (RuntimeException | Error problem) {
      if (pending == null) {
        pending = problem;
      } else if (pending != problem) {
        pending.addSuppressed(problem);
      }
    }
    try {
      scheduler.shutdown();
    } catch (RuntimeException | Error problem) {
      if (pending == null) {
        pending = problem;
      } else if (pending != problem) {
        pending.addSuppressed(problem);
      }
    }
    if (primary == null && pending != null) {
      if (pending instanceof RuntimeException runtime) {
        throw runtime;
      }
      throw (Error) pending;
    }
  }

  /** Capture exactly one returned word through the ordinary dispatcher protocol. */
  public long run(Info entry, long selector, boolean expectYield) {
    if (closed) {
      throw new IllegalStateException("bridge closed");
    }
    if (entry == null || entry.code == null || entry.kind != Abi.FUNCTION
        || entry.formalArity != 1 || entry.wordArgs != 1 || entry.refArgs != 0) {
      throw new IllegalArgumentException("need linked Int# -> Int# entry");
    }
    Scheduler scheduler = new Scheduler(1);
    Throwable primary = null;
    try {
      ResultFrame result = new ResultFrame();
      Fiber root = scheduler.newRoot(0, FUEL, STACK_LIMIT, true, entry, false);
      // Fresh Fiber construction zeroes both banks and creates a fresh stack.
      // Replace the startup lifted-result stop with our exact Int# receiver.
      root.popR();
      root.pushInfo(result.frame);
      root.writeHandoffWord(0, selector);
      for (int round = 0; round < MAX_DISPATCHES; round++) {
        if (!scheduler.stepCapability(0)) {
          throw failure(selector, "no runnable root before receiving a result");
        }
        int status = scheduler.rootDispatchStatus(root);
        if (root.faultMessage() != null || root.raised != null
            || scheduler.exitStatus() != Abi.EXIT_OK || status == Abi.FAULT) {
          throw failure(selector, "status=" + status + " fault=" + root.faultMessage()
              + " raised=" + (root.raised != null) + ": " + root.summary());
        }
        if (status == Abi.BLOCK || root.state == FiberState.BLOCKED) {
          throw failure(selector, "pure entry blocked");
        }
        if (status == Abi.DONE) {
          if (root.state != FiberState.DONE || !result.returned
              || root.stackDepthWords() != 0 || root.stackDepthRefs() != 0) {
            throw failure(selector, "DONE without exactly one clean returned word");
          }
          if (expectYield && root.yields < 1) {
            throw failure(selector, "yielding prompt action completed without an observed YIELD");
          }
          return result.value;
        }
        if (status != Abi.YIELD
            || (root.state != FiberState.RUNNING && root.state != FiberState.READY)
            || root.blockedOn != null || root.waitToken != null) {
          throw failure(selector, "unexpected dispatch status " + status + ": " + root.summary());
        }
        // Ordinary YIELD resets fuel and re-enqueues in Scheduler.runOne;
        // ready() may preserve RUNNING, so READY alone is not the contract.
        // Resume through stepCapability; do not synthesize completion or next.
      }
      throw failure(selector, "exceeded " + MAX_DISPATCHES + " dispatches");
    } catch (RuntimeException | Error problem) {
      primary = problem;
      throw problem;
    } finally {
      cleanup(scheduler, primary);
    }
  }

  /** Calls retain no scheduler; each run closes its owner even on failure. */
  @Override public void close() {
    closed = true;
  }
}
