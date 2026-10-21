// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

/**
 * Focused D-002 reproducer for an async exception inside {@code atomically#}
 * while an enclosing thunk owns an UPDATE frame. The next force must restart
 * the saved atomically action under a fresh transaction; it must never resume
 * an inner program counter with {@code currentTxn == null}.
 *
 * <p>This source is intentionally failing-first on the current implementation.
 * It uses the real {@link Thunk#enter}, {@link AtomicallyFrame#push},
 * {@link Dispatcher#run}, {@link AsyncUnwind}, and UPDATE paths. It does not
 * manufacture an {@link ApStack} or define a replacement runtime path.
 */
public final class AsyncStmThunkRecoveryCheck {
  private static int passed;
  private static int failed;

  private AsyncStmThunkRecoveryCheck() {}

  private static void check(String label, boolean ok, Object detail) {
    System.out.println((ok ? "ok " : "FAIL ") + label + (ok ? "" : ": " + detail));
    if (ok) {
      passed++;
    } else {
      failed++;
    }
  }

  private static Fiber fiber() {
    Fiber f = new Fiber(Abi.DEFAULT_FUEL, 64, false);
    f.pushInfo(Stop.frame(0, 0));
    return f;
  }

  private static final class TransactionAction extends Code {
    private final TVar tv;
    private final boolean interruptFirstEntry;
    private final Object payload;
    private final Info self;
    int runs;
    int transactionEntries;
    StmTxn interruptedTransaction;
    StmTxn successfulTransaction;
    boolean sawNullTransaction;
    String nullTransactionFailure;
    Object result;

    TransactionAction(TVar tv, boolean interruptFirstEntry, Object payload) {
      this.tv = tv;
      this.interruptFirstEntry = interruptFirstEntry;
      this.payload = payload;
      self = Info.blockWithFormal(
          this, 0, Abi.FUNCTION, "d002-transaction-action", 0, 0, 1, 0, 0);
    }

    @Override
    public int run(int label, Fiber f) {
      runs++;
      if (interruptFirstEntry && runs == 1) {
        if (f.currentTxn != null) {
          transactionEntries++;
          interruptedTransaction = f.currentTxn;
          Stm.writeTVar(f, tv, "uncommitted-value");
        }
        f.raised = new HsException(HsException.USER, payload);
        f.deliveringAsync = true;
        return Abi.RAISE;
      }
      if (f.currentTxn == null) {
        sawNullTransaction = true;
        try {
          Stm.readTVar(f, tv);
        } catch (IllegalStateException e) {
          nullTransactionFailure = e.getMessage();
        }
        return f.fault("D-002 witness: resumed TVar action without transaction");
      }
      transactionEntries++;
      successfulTransaction = f.currentTxn;
      if (interruptFirstEntry) {
        Stm.writeTVar(f, tv, "committed-value");
      }
      result = Stm.readTVar(f, tv);
      f.r[0] = result;
      return Abi.RETURN;
    }

    @Override
    public Info info(int label) {
      return self;
    }
  }

  private static final class AtomicallyBody extends Code {
    private final TransactionAction action;
    private final OuterSuffix suffix;
    private final Info self;
    int runs;

    AtomicallyBody(TransactionAction action, OuterSuffix suffix) {
      this.action = action;
      this.suffix = suffix;
      self = Info.thunk(this, 0, "d002-outer-thunk");
    }

    @Override
    public int run(int label, Fiber f) {
      runs++;
      if (suffix != null) {
        if (!f.reserve(0, 1)) {
          return f.reserveFailed();
        }
        f.pushInfo(suffix.self);
      }
      if (!AtomicallyFrame.push(f, action.self)) {
        return f.reserveFailed();
      }
      return Stm.enterNullaryAction(f, action.self);
    }

    @Override
    public Info info(int label) {
      return self;
    }
  }

  private static final class OuterSuffix extends Code {
    private final Info self = Info.block(this, 0, Abi.RETURN_POINT, "d002-suffix", 0, 0, 0, 0);
    int calls;
    Object observed;

    @Override
    public int run(int label, Fiber f) {
      f.popR();
      calls++;
      observed = f.r[0];
      return Abi.RETURN;
    }

    @Override
    public Info info(int label) {
      return self;
    }
  }

  private static final class CatchPayload extends Code {
    private final Info self = Info.block(this, 0, Abi.FUNCTION, "d002-catch", 0, 0, 0, 0);
    Object observed;
    int calls;

    @Override
    public int run(int label, Fiber f) {
      calls++;
      observed = f.r[0];
      return Abi.DONE;
    }

    @Override
    public Info info(int label) {
      return self;
    }
  }

  private static final class ForceThunk extends Code {
    private final Thunk thunk;
    private final Info self = Info.block(this, 0, Abi.FUNCTION, "d002-force", 0, 0, 0, 0);

    ForceThunk(Thunk thunk) {
      this.thunk = thunk;
    }

    @Override
    public int run(int label, Fiber f) {
      f.r[0] = thunk;
      return Abi.ENTER;
    }

    @Override
    public Info info(int label) {
      return self;
    }
  }

  private static void interruptedThunkRestartsAtomically() {
    Object payload = new Object();
    TVar tv = Stm.newTVar("initial-value");
    TransactionAction action = new TransactionAction(tv, true, payload);
    OuterSuffix suffix = new OuterSuffix();
    AtomicallyBody body = new AtomicallyBody(action, suffix);
    Thunk thunk = new Thunk(body.self);

    Fiber interrupted = fiber();
    CatchPayload firstCatch = new CatchPayload();
    check("D002 setup: outer catch installed",
        CatchFrame.push(interrupted, firstCatch.self, Abi.UNMASKED), interrupted.faultMessage());
    interrupted.r[0] = thunk;
    int firstEnter = thunk.enter(interrupted);
    check("D002 setup: real thunk claim pushes UPDATE",
        firstEnter == Abi.CONTINUE && thunk.stateAcquire() == Thunk.BLACKHOLE
            && interrupted.topInfo() == ThunkUpdate.frame(),
        "status=" + firstEnter + " state=" + thunk.stateAcquire()
            + " top=" + interrupted.topInfo());
    int interruptedStatus = Dispatcher.run(interrupted);
    check("D002 async reaches the outer handler",
        interruptedStatus == Abi.DONE && firstCatch.calls == 1 && firstCatch.observed == payload,
        "status=" + interruptedStatus + " calls=" + firstCatch.calls
            + " payloadIdentity=" + (firstCatch.observed == payload));
    check("D002 interrupt began inside a live transaction",
        action.transactionEntries == 1 && action.runs == 1,
        "runs=" + action.runs + " transactional=" + action.transactionEntries);
    check("D002 updatee retains an AP_STACK and remains forceable",
        thunk.stateAcquire() == Thunk.INDIRECTION && thunk.payload() instanceof ApStack,
        "state=" + thunk.stateAcquire());
    check("D002 async abort restores the outer transaction",
        interrupted.currentTxn == null,
        "currentTxn=" + interrupted.currentTxn);
    check("D002 aborted transaction did not publish its write",
        "initial-value".equals(Stm.readTVarIO(tv)),
        "value=" + Stm.readTVarIO(tv));
    check("D002 outer continuation is suspended until the re-force",
        body.runs == 1 && suffix.calls == 0,
        "bodyRuns=" + body.runs + " suffixCalls=" + suffix.calls);

    Fiber resumed = fiber();
    resumed.next = new ForceThunk(thunk).self;
    int resumedStatus = Dispatcher.run(resumed);
    check("D002 re-force runs the saved TVar action under a fresh transaction",
        resumedStatus == Abi.DONE && action.runs == 2 && action.transactionEntries == 2
            && interrupted.currentTxn == null && action.interruptedTransaction != null
            && action.successfulTransaction != null
            && action.interruptedTransaction != action.successfulTransaction
            && !action.sawNullTransaction && "committed-value".equals(action.result)
            && "committed-value".equals(Stm.readTVarIO(tv)),
        "status=" + resumedStatus + " runs=" + action.runs
            + " transactional=" + action.transactionEntries
            + " nullTxn=" + action.sawNullTransaction
            + " failure=" + action.nullTransactionFailure
            + " distinctTxn=" + (action.interruptedTransaction != action.successfulTransaction)
            + " result=" + action.result + " stored=" + Stm.readTVarIO(tv)
            + " state=" + thunk.stateAcquire());
    check("D002 continuation suffix runs once after restart, not the thunk prefix",
        body.runs == 1 && suffix.calls == 1 && suffix.observed == action.result,
        "bodyRuns=" + body.runs + " suffixCalls=" + suffix.calls
            + " suffixResult=" + suffix.observed);
    check("D002 re-force publishes the completed action result",
        thunk.stateAcquire() == Thunk.INDIRECTION
            && "committed-value".equals(thunk.payload()),
        "state=" + thunk.stateAcquire() + " payload=" + thunk.payload());
    Fiber shared = fiber();
    shared.next = new ForceThunk(thunk).self;
    int sharedStatus = Dispatcher.run(shared);
    check("D002 later force shares result without replaying action or suffix",
        sharedStatus == Abi.DONE && "committed-value".equals(shared.r[0])
            && action.runs == 2 && body.runs == 1 && suffix.calls == 1,
        "status=" + sharedStatus + " result=" + shared.r[0]
            + " actionRuns=" + action.runs + " bodyRuns=" + body.runs
            + " suffixCalls=" + suffix.calls);
  }

  private static void ordinaryTransactionalThunkStillUpdates() {
    TVar tv = Stm.newTVar("positive-control");
    TransactionAction action = new TransactionAction(tv, false, new Object());
    AtomicallyBody body = new AtomicallyBody(action, null);
    Thunk thunk = new Thunk(body.self);
    Fiber f = fiber();
    f.next = new ForceThunk(thunk).self;
    int status = Dispatcher.run(f);
    check("positive: ordinary atomically thunk commits once",
        status == Abi.DONE && action.runs == 1 && action.transactionEntries == 1
            && !action.sawNullTransaction && body.runs == 1,
        "status=" + status + " runs=" + action.runs
            + " transactional=" + action.transactionEntries
            + " nullTxn=" + action.sawNullTransaction);
    check("positive: UPDATE publishes the TVar result",
        thunk.stateAcquire() == Thunk.INDIRECTION && "positive-control".equals(thunk.payload()),
        "state=" + thunk.stateAcquire() + " payload=" + thunk.payload());
  }

  public static void main(String[] args) {
    interruptedThunkRestartsAtomically();
    ordinaryTransactionalThunkStillUpdates();
    System.out.println("async-stm-thunk-recovery " + passed + "/" + (passed + failed));
    if (failed != 0) {
      System.exit(1);
    }
  }
}
