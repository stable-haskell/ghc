// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.util.List;
import java.util.Objects;
import java.util.function.Consumer;
import java.util.function.Function;
import java.util.function.Supplier;

/**
 * STM entry points (Goal 0010). Deterministic one-capability mode first;
 * multi-capability stress reuses the same validate/commit path.
 *
 * <p>On {@code retry}, the body is retained on the fiber and re-entered after
 * wake via {@link #resumeIfPending(Fiber)} (adversarial H7 harness resume).
 *
 * <p>Note [B3 ThrowTo-Stm Inline Budget]
 * ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
 * Perf Wave B3 keeps every hot handoff method in the STM-retry / throwTo /
 * thread-observe lane at most 325 bytes of HotSpot C2 {@code FreqInlineSize}
 * bytecode, verified from the compiled class bytes by {@code
 * PerfRtsThrowToStmB3Check}. Hot entries keep only loads, the fast-path
 * verdict, and the single state publish; every cold diagnostic (exception
 * allocation, fault-string assembly, stale-shape faults) lives in a private
 * cold helper the hot entry calls, and the four identical retry-arm
 * sequences funnel through the one shared {@link #armResume} helper. No new
 * locks, no new JMM modes, no workload, symbol, or benchmark identity
 * anywhere on these paths (INV-QUAL-006): every verdict and message is
 * identical for every caller. Locking, fences, delivery, masking,
 * interruptibility, black-hole update, and STM validate/commit semantics
 * are unchanged (INV-RTS-001/002/004, INV-STACK-001..005).
 */
public final class Stm {
  private Stm() {}

  /**
   * Production / compiled path: unobserved trace sink. The cell logs over the
   * shared {@link StmTxn#NO_TRACE} singleton instead of a per-cell {@code
   * ArrayList}, so unobserved production cells allocate and format nothing.
   */
  public static TVar newTVar(Object initial) {
    // W266-10: a Java null is never a Haskell value (bottom is a Thunk,
    // unlifted payloads have no bottom); refuse at the primop entry instead
    // of publishing a null cell that faults far from the write site.
    Objects.requireNonNull(initial, "newTVar# of null value");
    return new TVar(initial, StmTxn.NO_TRACE);
  }

  public static TVar newTVar(Object initial, List<String> trace) {
    Objects.requireNonNull(initial, "newTVar# of null value");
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
    Objects.requireNonNull(tv, "readTVarIO# of null TVar");
    return tv.readRaw();
  }

  /**
   * Cold refusal builder (See Note [B3 ThrowTo-Stm Inline Budget]): the
   * exception object lives out of line so the hot entry pays zero {@code
   * new} on the success path. Message verbatim.
   */
  private static IllegalStateException failOutsideTxn(String prim) {
    String msg = switch (prim) {
      case "readTVar#" -> "readTVar# outside atomically#";
      case "writeTVar#" -> "writeTVar# outside atomically#";
      default -> String.valueOf(prim).concat(" outside atomically#");
    };
    return new IllegalStateException(msg);
  }

  /** {@code readTVar#} against {@link Fiber#currentTxn}. */
  public static Object readTVar(Fiber fiber, TVar tv) {
    Objects.requireNonNull(fiber, "readTVar# of null Fiber");
    StmTxn txn = fiber.currentTxn;
    if (txn == null) {
      throw failOutsideTxn("readTVar#");
    }
    Objects.requireNonNull(tv, "readTVar# of null TVar");
    return txn.read(tv);
  }

  /** {@code writeTVar#} against {@link Fiber#currentTxn}. */
  public static void writeTVar(Fiber fiber, TVar tv, Object value) {
    Objects.requireNonNull(fiber, "writeTVar# of null Fiber");
    StmTxn txn = fiber.currentTxn;
    if (txn == null) {
      throw failOutsideTxn("writeTVar#");
    }
    Objects.requireNonNull(tv, "writeTVar# of null TVar");
    Objects.requireNonNull(value, "writeTVar# of null value");
    txn.write(tv, value);
  }

  /**
   * {@code retry#}: mark txn and raise {@link HsException#STM_RETRY}. Wave
   * 29AF: raises the shared {@link HsException#STM_RETRY_SHARED} carrier
   * instead of allocating a fresh wrapper per retry (identical tag, null
   * payload, immutable — every consumer matches on the tag only).
   */
  public static int retry(Fiber fiber) {
    Objects.requireNonNull(fiber, "retry# of null Fiber");
    StmTxn txn = fiber.currentTxn;
    if (txn == null) {
      // Fail closed: retry# outside atomically# faults here instead of
      // raising STM_RETRY into a stack with no transaction to park (mirrors
      // the readTVar# / writeTVar# / catchRetry# / catchSTM# faults). A live
      // nested transaction (orElse / catchStm child) still marks and raises:
      // the enclosing frame owns the retry alternative / bypass arm.
      return fiber.fault("retry# outside atomically#");
    }
    txn.requestRetry();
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
    return faultNotFunction(f);
  }

  /**
   * Cold fault builder (See Note [B3 ThrowTo-Stm Inline Budget]): the fault
   * string assembly lives out of line so the hot entry stays inline-small.
   * Message verbatim.
   */
  private static int faultNotFunction(Fiber f) {
    return f.fault("STM action is not a function value");
  }

  /**
   * B3 shared arming (See Note [B3 ThrowTo-Stm Inline Budget]): the four
   * identical retry-arm sequences ({@link #atomically}, {@link
   * #atomicallyValue} twice, {@link #orElse}) funnel through this one
   * helper so every hot entry carries it once. Same stores, same order, no
   * new allocation shape: the retained body is still the caller's capture.
   */
  private static void armResume(
      Fiber fiber, List<String> trace, Supplier<StmTxn.Outcome> operation) {
    fiber.stmResumeBody = operation;
    fiber.stmResumeTrace = trace;
    note(trace, "stm-resume-armed");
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
        armResume(fiber, trace, () -> atomically(fiber, trace, body));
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
      if (operation == null || trace == null) {
        // Fail closed on a half-armed resume (body without trace or vice
        // versa): drop the orphan instead of leaving the fiber
        // armed-but-never-resumable. Production arm/clear always pair both.
        if (operation != null || trace != null) {
          clearResume(fiber);
        }
        return null; // unarmed
      }
      if (fiber.blockedOn != null) {
        return null; // still parked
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
          armResume(fiber, trace, () -> atomicallyValue(fiber, trace, body).outcome);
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
        armResume(fiber, trace, () -> atomicallyValue(fiber, trace, body).outcome);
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
    // See Note [Nested Retry Never Parks] in StmTxn: this outer is a
    // parentless root, so the finish below owns the single park; a nested
    // retry never parks and instead propagates as CONFLICT.
    StmTxn.Outcome out = outer.finish(fiber, true);
    if (out == StmTxn.Outcome.RETRY) {
      armResume(fiber, trace, () -> orElse(fiber, trace, left, right));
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
    if (fiber == null) {
      return;
    }
    // w294-p07: every async-delivery commit shape funnels through this
    // cancel (clearBlockForAsync's tail and the direct-unblocked
    // replication both call it), so a fiber handed an MVar take value
    // that has not resumed yet gets its value restored to the cell
    // here instead of losing it to the unwind. No record (already
    // resumed, or never handed off) is a no-op.
    MVar.recoverHandedOff(fiber);
    StmTxn.cancelWatches(fiber);
    // w308: the watch-less timeout park (empty read set, blockedOn is
    // the StmRetryGroup itself) registers no TVar watches, so the drain
    // above returns on its empty-list guard without settling the group
    // or its canonical edge — a zombie BLOCKED edge. Settle exactly
    // once here: a WAKE_CLAIMED group refuses the cancel and its AWAKE
    // canonical edge survives, mirroring the D-028 cancel boundary.
    synchronized (RtsLock.LOCK) {
      if (fiber.blockedOn instanceof StmRetryGroup group && group.tryCancelUnderLock()) {
        group.canonical().tryCancel();
      }
    }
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
