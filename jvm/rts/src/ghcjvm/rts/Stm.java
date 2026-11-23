// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.util.List;
import java.util.function.Consumer;
import java.util.function.Function;
import java.util.function.Supplier;

/**
 * STM entry points (Goal 0010). Deterministic one-capability mode first;
 * multi-capability stress reuses the same validate/commit path.
 *
 * <p>On {@code retry}, the body is retained on the fiber and re-entered after
 * wake via {@link #resumeIfPending(Fiber)} (adversarial H7 harness resume).
 */
public final class Stm {
  private Stm() {}

  /**
   * Production / compiled path: unobserved trace sink. The cell logs over the
   * shared {@link StmTxn#NO_TRACE} singleton instead of a per-cell {@code
   * ArrayList}, so unobserved production cells allocate and format nothing.
   */
  public static TVar newTVar(Object initial) {
    return new TVar(initial, StmTxn.NO_TRACE);
  }

  public static TVar newTVar(Object initial, List<String> trace) {
    note(trace, "stm-new");
    return new TVar(initial, trace);
  }

  /**
   * Append one trace event unless the caller runs over {@link StmTxn#NO_TRACE}.
   * The armed marker ({@link Fiber#stmResumeTrace} non-null) is never derived
   * from this: arming stays a non-null trace reference, tracing stays the
   * appends.
   */
  private static void note(List<String> trace, String event) {
    if (StmTxn.isTracing(trace)) {
      trace.add(event);
    }
  }

  /** {@code readTVarIO#}: acquire-read without a transaction. */
  public static Object readTVarIO(TVar tv) {
    return tv.readRaw();
  }

  /** {@code readTVar#} against {@link Fiber#currentTxn}. */
  public static Object readTVar(Fiber fiber, TVar tv) {
    StmTxn txn = fiber.currentTxn;
    if (txn == null) {
      throw new IllegalStateException("readTVar# outside atomically#");
    }
    return txn.read(tv);
  }

  /** {@code writeTVar#} against {@link Fiber#currentTxn}. */
  public static void writeTVar(Fiber fiber, TVar tv, Object value) {
    StmTxn txn = fiber.currentTxn;
    if (txn == null) {
      throw new IllegalStateException("writeTVar# outside atomically#");
    }
    txn.write(tv, value);
  }

  /**
   * {@code retry#}: mark txn and raise {@link HsException#STM_RETRY}. Wave
   * 29AF: raises the shared {@link HsException#STM_RETRY_SHARED} carrier
   * instead of allocating a fresh wrapper per retry (identical tag, null
   * payload, immutable — every consumer matches on the tag only).
   */
  public static int retry(Fiber fiber) {
    StmTxn txn = fiber.currentTxn;
    if (txn != null) {
      txn.requestRetry();
    }
    return fiber.raise(HsException.STM_RETRY_SHARED);
  }

  /**
   * Run an STM action by delivering the void step (ADR 0018 §4), matching
   * Codegen {@code enterNullary}. The action is a 1-void PAP, a thunk (forced
   * with the void frame pushed, VD-2 case (a)), or a bare FUNCTION {@link Info}
   * (formal 1 takes the void step; formal 0 is entered with the void frame
   * pushed, like THUNK).
   */
  public static int enterNullaryAction(Fiber f, Object action) {
    if (action instanceof Thunk || action instanceof Pap
        || (action instanceof Info info && info.kind == Abi.FUNCTION)) {
      return Apply.applyVoid(f, action);
    }
    return f.fault("STM action is not a function value");
  }

  /**
   * Run {@code body} inside a fresh transaction. On conflict, abort and re-run
   * until commit, park, or empty-read abort. On retry, park the fiber and
   * retain {@code body} for {@link #resumeIfPending}.
   */
  public static StmTxn.Outcome atomically(Fiber fiber, List<String> trace, Consumer<StmTxn> body) {
    while (true) {
      StmTxn txn = StmTxn.acquire(fiber, trace);
      try {
        body.accept(txn);
      } catch (RetrySignal r) {
        txn.requestRetry();
      }
      StmTxn.Outcome out = txn.finish(fiber, txn.retryRequested());
      if (out == StmTxn.Outcome.CONFLICT) {
        continue;
      }
      if (out == StmTxn.Outcome.RETRY) {
        fiber.stmResumeBody = () -> atomically(fiber, trace, body);
        fiber.stmResumeTrace = trace;
        note(trace, "stm-resume-armed");
      } else {
        clearResume(fiber);
      }
      return out;
    }
  }

  /**
   * If this fiber was woken from STM retry, re-run the retained body once.
   * Called from {@link Scheduler#step} before {@link Dispatcher#run}.
   * The owner enters RUNNING here so a second retry can park again.
   */
  public static StmTxn.Outcome resumeIfPending(Fiber fiber) {
    Supplier<StmTxn.Outcome> operation;
    List<String> trace;
    synchronized (RtsLock.LOCK) {
      operation = fiber.stmResumeBody;
      trace = fiber.stmResumeTrace;
      if (operation == null || trace == null || fiber.blockedOn != null) {
        return null; // unarmed or still parked
      }
      // Scheduler invokes this arm before Dispatcher performs its ordinary
      // owner-entry transition. TVar.link can re-park only a RUNNING fiber.
      if (fiber.state == FiberState.READY) {
        fiber.state = FiberState.RUNNING;
      } else if (fiber.state != FiberState.RUNNING) {
        return null; // never revive a terminal or still-blocked fiber
      }
    }
    // The operation may acquire TVar commit locks, which precede RtsLock.
    // Retain only the paired callback/trace here; never invoke it under LOCK.
    // The armed marker is the non-null trace reference above, never this append.
    note(trace, "stm-resume");
    return operation.get();
  }

  static void clearResume(Fiber fiber) {
    fiber.stmResumeBody = null;
    fiber.stmResumeTrace = null;
  }

  /** Same as {@link #atomically} but returns a value produced by the body. */
  public static <T> Result<T> atomicallyValue(
      Fiber fiber, List<String> trace, Function<StmTxn, T> body) {
    while (true) {
      StmTxn txn = StmTxn.acquire(fiber, trace);
      T value;
      try {
        value = body.apply(txn);
      } catch (RetrySignal r) {
        txn.requestRetry();
        StmTxn.Outcome out = txn.finish(fiber, true);
        if (out == StmTxn.Outcome.CONFLICT) {
          continue;
        }
        if (out == StmTxn.Outcome.RETRY) {
          fiber.stmResumeBody = () -> atomicallyValue(fiber, trace, body).outcome;
          fiber.stmResumeTrace = trace;
          note(trace, "stm-resume-armed");
        } else {
          clearResume(fiber);
        }
        return new Result<>(out, null);
      }
      StmTxn.Outcome out = txn.finish(fiber, txn.retryRequested());
      if (out == StmTxn.Outcome.CONFLICT) {
        continue;
      }
      if (out == StmTxn.Outcome.RETRY) {
        fiber.stmResumeBody = () -> atomicallyValue(fiber, trace, body).outcome;
        fiber.stmResumeTrace = trace;
        note(trace, "stm-resume-armed");
      } else {
        clearResume(fiber);
      }
      return new Result<>(out, out == StmTxn.Outcome.COMMITTED ? value : null);
    }
  }

  public static StmTxn.Outcome orElse(
      Fiber fiber, List<String> trace, Consumer<StmTxn> left, Consumer<StmTxn> right) {
    StmTxn outer = StmTxn.acquire(fiber, trace);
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
    note(trace, "stm-orelse");
    // ST4-4: left-branch reads must validate on the outer commit.
    outer.mergeReads(l);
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
    outer.mergeReads(rTxn);
    outer.requestRetry();
    StmTxn.Outcome out = outer.finish(fiber, true);
    if (out == StmTxn.Outcome.RETRY) {
      fiber.stmResumeBody = () -> orElse(fiber, trace, left, right);
      fiber.stmResumeTrace = trace;
      note(trace, "stm-resume-armed");
    } else {
      clearResume(fiber);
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
