// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.util.List;
import java.util.function.Consumer;
import java.util.function.Function;

/**
 * STM entry points (Goal 0010). Deterministic one-capability mode first;
 * multi-capability stress reuses the same validate/commit path.
 */
public final class Stm {
  private Stm() {}

  public static TVar newTVar(Object initial, List<String> trace) {
    trace.add("stm-new");
    return new TVar(initial, trace);
  }

  /**
   * Run {@code body} inside a fresh transaction. On conflict, abort and return
   * {@link StmTxn.Outcome#ABORTED} without parking. On retry, park the fiber.
   */
  public static StmTxn.Outcome atomically(Fiber fiber, List<String> trace, Consumer<StmTxn> body) {
    StmTxn txn = new StmTxn(trace);
    try {
      body.accept(txn);
    } catch (RetrySignal r) {
      txn.requestRetry();
    }
    return txn.finish(fiber, txn.retryRequested());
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
      return new Result<>(txn.finish(fiber, true), null);
    }
    StmTxn.Outcome out = txn.finish(fiber, txn.retryRequested());
    return new Result<>(out, out == StmTxn.Outcome.COMMITTED ? value : null);
  }

  /**
   * {@code orElse}: run left; if it retries, discard left effects and run
   * right. If right also retries, park with the union of both read sets
   * (implemented by running right after left retry without committing left).
   */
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
      // finish via a synthetic path: merge writes into outer and commit
      return finishMerged(fiber, trace, outer);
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
      return finishMerged(fiber, trace, outer);
    }
    // Both retry: union read sets into outer then park (discard both write sets).
    outer.mergeReads(l);
    outer.mergeReads(rTxn);
    outer.requestRetry();
    return outer.finish(fiber, true);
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
  }

  public static final class Result<T> {
    public final StmTxn.Outcome outcome;
    public final T value;

    public Result(StmTxn.Outcome outcome, T value) {
      this.outcome = outcome;
      this.value = value;
    }
  }

  /** Control token for {@link #retry()}. Not a Haskell exception. */
  public static final class RetrySignal extends RuntimeException {
    private static final long serialVersionUID = 1L;
    static final RetrySignal INSTANCE = new RetrySignal();

    private RetrySignal() {
      super(null, null, false, false);
    }
  }
}
