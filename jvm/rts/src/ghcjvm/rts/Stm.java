// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.util.List;
import java.util.function.Consumer;
import java.util.function.Function;

/**
 * STM entry points (Goal 0010). Deterministic one-capability mode first;
 * multi-capability stress reuses the same validate/commit path.
 *
 * <p>On {@code retry}, the body is retained on the fiber and re-entered after
 * wake via {@link #resumeIfPending(Fiber)} (adversarial H7 harness resume).
 */
public final class Stm {
  private Stm() {}

  public static TVar newTVar(Object initial, List<String> trace) {
    trace.add("stm-new");
    return new TVar(initial, trace);
  }

  /**
   * Run {@code body} inside a fresh transaction. On conflict, abort and return
   * {@link StmTxn.Outcome#ABORTED} without parking. On retry, park the fiber and
   * retain {@code body} for {@link #resumeIfPending}.
   */
  public static StmTxn.Outcome atomically(Fiber fiber, List<String> trace, Consumer<StmTxn> body) {
    StmTxn txn = new StmTxn(trace);
    try {
      body.accept(txn);
    } catch (RetrySignal r) {
      txn.requestRetry();
    }
    StmTxn.Outcome out = txn.finish(fiber, txn.retryRequested());
    if (out == StmTxn.Outcome.RETRY) {
      fiber.stmResumeBody = body;
      fiber.stmResumeTrace = trace;
      trace.add("stm-resume-armed");
    } else {
      clearResume(fiber);
    }
    return out;
  }

  /**
   * If this fiber was woken from STM retry, re-run the retained body once.
   * Called from {@link Scheduler#step} before {@link Dispatcher#run}.
   */
  public static StmTxn.Outcome resumeIfPending(Fiber fiber) {
    Consumer<StmTxn> body = fiber.stmResumeBody;
    List<String> trace = fiber.stmResumeTrace;
    if (body == null || trace == null) {
      return null;
    }
    if (fiber.blockedOn != null) {
      return null; // still parked
    }
    trace.add("stm-resume");
    return atomically(fiber, trace, body);
  }

  static void clearResume(Fiber fiber) {
    fiber.stmResumeBody = null;
    fiber.stmResumeTrace = null;
  }

  /** Same as {@link #atomically} but returns a value produced by the body. */
  public static <T> Result<T> atomicallyValue(
      Fiber fiber, List<String> trace, Function<StmTxn, T> body) {
    StmTxn txn = new StmTxn(trace);
    T value;
    try {
      value = body.apply(txn);
    } catch (RetrySignal r) {
      txn.requestRetry();
      StmTxn.Outcome out = txn.finish(fiber, true);
      if (out == StmTxn.Outcome.RETRY) {
        fiber.stmResumeBody = t -> body.apply(t);
        fiber.stmResumeTrace = trace;
        trace.add("stm-resume-armed");
      }
      return new Result<>(out, null);
    }
    StmTxn.Outcome out = txn.finish(fiber, txn.retryRequested());
    if (out == StmTxn.Outcome.RETRY) {
      fiber.stmResumeBody = t -> body.apply(t);
      fiber.stmResumeTrace = trace;
      trace.add("stm-resume-armed");
    } else {
      clearResume(fiber);
    }
    return new Result<>(out, out == StmTxn.Outcome.COMMITTED ? value : null);
  }

  public static StmTxn.Outcome orElse(
      Fiber fiber, List<String> trace, Consumer<StmTxn> left, Consumer<StmTxn> right) {
    StmTxn outer = new StmTxn(trace);
    StmTxn l = outer.beginOrElse();
    try {
      left.accept(l);
    } catch (RetrySignal r) {
      l.requestRetry();
    }
    if (!l.retryRequested()) {
      outer.mergeChild(l);
      StmTxn.Outcome out = finishMerged(fiber, trace, outer);
      clearResume(fiber);
      return out;
    }
    trace.add("stm-orelse");
    StmTxn rTxn = outer.beginOrElse();
    try {
      right.accept(rTxn);
    } catch (RetrySignal r) {
      rTxn.requestRetry();
    }
    if (!rTxn.retryRequested()) {
      outer.mergeChild(rTxn);
      StmTxn.Outcome out = finishMerged(fiber, trace, outer);
      clearResume(fiber);
      return out;
    }
    outer.mergeReads(l);
    outer.mergeReads(rTxn);
    outer.requestRetry();
    StmTxn.Outcome out = outer.finish(fiber, true);
    if (out == StmTxn.Outcome.RETRY) {
      fiber.stmResumeBody =
          t -> {
            orElse(fiber, trace, left, right);
          };
      fiber.stmResumeTrace = trace;
      trace.add("stm-resume-armed");
    }
    return out;
  }

  private static StmTxn.Outcome finishMerged(Fiber fiber, List<String> trace, StmTxn outer) {
    return outer.finish(fiber, false);
  }

  public static void retry() {
    throw RetrySignal.INSTANCE;
  }

  /** Cancel STM watches after async delivery or explicit cancel. */
  public static void cancel(Fiber fiber) {
    StmTxn.cancelWatches(fiber);
    clearResume(fiber);
  }

  public static final class Result<T> {
    public final StmTxn.Outcome outcome;
    public final T value;

    public Result(StmTxn.Outcome outcome, T value) {
      this.outcome = outcome;
      this.value = value;
    }
  }

  public static final class RetrySignal extends RuntimeException {
    private static final long serialVersionUID = 1L;
    static final RetrySignal INSTANCE = new RetrySignal();

    private RetrySignal() {
      super(null, null, false, false);
    }
  }
}
