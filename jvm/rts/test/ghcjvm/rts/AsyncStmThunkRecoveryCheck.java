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
    private final Info self;

    AtomicallyBody(TransactionAction action) {
      this.action = action;
      self = Info.thunk(this, 0, "d002-outer-thunk");
    }

    @Override
    public int run(int label, Fiber f) {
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
    TVar tv = Stm.newTVar("stable-value");
    TransactionAction action = new TransactionAction(tv, true, payload);
    Thunk thunk = new Thunk(new AtomicallyBody(action).self);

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
    check("D002 async leaves the updatee forceable",
        thunk.stateAcquire() == Thunk.INDIRECTION || thunk.stateAcquire() == Thunk.UNEVALUATED,
        "state=" + thunk.stateAcquire());
    check("D002 async abort restores the outer transaction",
        interrupted.currentTxn == null,
        "currentTxn=" + interrupted.currentTxn);

    Fiber resumed = fiber();
    resumed.next = new ForceThunk(thunk).self;
    int resumedStatus = Dispatcher.run(resumed);
    check("D002 re-force runs the saved TVar action under a fresh transaction",
        resumedStatus == Abi.DONE && action.runs == 2 && action.transactionEntries == 2
            && !action.sawNullTransaction && "stable-value".equals(action.result),
        "status=" + resumedStatus + " runs=" + action.runs
            + " transactional=" + action.transactionEntries
            + " nullTxn=" + action.sawNullTransaction
            + " failure=" + action.nullTransactionFailure
            + " result=" + action.result + " state=" + thunk.stateAcquire());
    check("D002 re-force publishes the completed action result",
        thunk.stateAcquire() == Thunk.INDIRECTION && "stable-value".equals(thunk.payload()),
        "state=" + thunk.stateAcquire() + " payload=" + thunk.payload());
  }

  private static void ordinaryTransactionalThunkStillUpdates() {
    TVar tv = Stm.newTVar("positive-control");
    TransactionAction action = new TransactionAction(tv, false, new Object());
    Thunk thunk = new Thunk(new AtomicallyBody(action).self);
    Fiber f = fiber();
    f.next = new ForceThunk(thunk).self;
    int status = Dispatcher.run(f);
    check("positive: ordinary atomically thunk commits once",
        status == Abi.DONE && action.runs == 1 && action.transactionEntries == 1
            && !action.sawNullTransaction,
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
