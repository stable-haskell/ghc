// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

/**
 * D002 OPEN-remainder characterization: {@code orElse} branch forcing a lazy
 * thunk under an enclosing {@code atomically#} + outer UPDATE.
 *
 * <p>Full-D002-OPEN prose: the nested-UPDATE (inner thunk forced inside the
 * action), mask-below, underflow-spanning, and reserve-failure boundaries are
 * covered by {@link AtomicallyRestartBoundaryCheck}, and the plain
 * single-action straddle by {@link AsyncStmThunkRecoveryCheck}. This file
 * covers the one remainder those suites do not: the action pushes a
 * {@code CATCH_RETRY}/{@code orElse} frame whose LEFT branch forces a lazy
 * inner thunk (via {@code ENTER}, hence a nested UPDATE frame straddling the
 * child transaction), while the RIGHT branch is never entered. An async
 * {@code USER} exception raised by the inner body has this stack, bottom-to-top: outer UPDATE, ATOMICALLY, CATCH_RETRY,
 * inner UPDATE. The asynchronous walk visits those frames in reverse order.
 *
 * <p>Pinned oracle: {@code rts/RaiseAsync.c} UPDATE arm (lines 850-902) and
 * ATOMICALLY + CATCH arms (lines 999-1065). Expected arm behavior on current
 * source ({@link AsyncUnwind}): inner UPDATE publishes its chunk as the
 * inner thunk's {@link ApStack}; CATCH_RETRY aborts the child via
 * {@link StmCatchOps#abortChild} (child reads retained, writes discarded),
 * cancels, and restores the outer transaction; ATOMICALLY cancels, restores
 * the parent, discards only the residual suffix, and seeds an action-only
 * {@link AtomicallyRestartFrame}; outer UPDATE publishes the outer chunk.
 * Neither the orElse handler nor the right alternative runs on this path.
 *
 * <p>Compiled-Haskell qualification is explicitly out of scope: this check
 * uses hand-built {@link Code}/{@link Info} closures on the real
 * {@link Thunk#enter}, {@link ThunkUpdate}, {@link CatchRetryFrame#push},
 * {@link AtomicallyFrame#push}, {@link ApStack}, and {@link Dispatcher#run}
 * paths only. No fabricated {@link ApStack}, no fake null-transaction calls.
 *
 * <p>Characterization: predicts PASS on current source from the arm analysis
 * above, but every assertion is written to FAIL LOUDLY on divergence (lost
 * AP_STACK, replayed prefix, stale transaction reuse, swallowed payload) so
 * a failure is a demonstrated defect.
 *
 * <p>Qualification: Root strict javac and all 12 assertions PASS against the
 * unchanged, hash-bound RTS. Retained 14/47/40 checks carry forward;
 * compiled-Haskell qualification remains separate.
 */
public final class StmOrElseUpdateBoundaryCheck {
  private static int passed;
  private static int failed;

  private StmOrElseUpdateBoundaryCheck() {}

  private static void check(String label, boolean ok, Object detail) {
    System.out.println((ok ? "ok " : "FAIL ") + label + (ok ? "" : ": " + detail));
    if (ok) {
      passed++;
    } else {
      failed++;
    }
  }

  private static Fiber fiber() {
    Fiber f = new Fiber(Abi.DEFAULT_FUEL, 256, false);
    f.pushInfo(Stop.frame(0, 0));
    return f;
  }

  private static final class ForceThunk extends Code {
    private final Thunk thunk;
    private final Info self = Info.block(this, 0, Abi.FUNCTION, "orelse-force", 0, 0, 0, 0);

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

  private static final class CatchSink extends Code {
    private final Info self = Info.block(this, 0, Abi.FUNCTION, "orelse-catch", 0, 0, 0, 0);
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

  private static final class OuterSuffix extends Code {
    private final Info self =
        Info.block(this, 0, Abi.RETURN_POINT, "orelse-suffix", 0, 0, 0, 0);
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

  /** Inner lazy-thunk body: writes, then raises async USER on run 1. */
  private static final class InnerBody extends Code {
    private final TVar tv;
    private final Object payload;
    private final Info self;
    int runs;
    StmTxn interruptedChild;
    StmTxn committedChild;
    boolean sawNullTransaction;

    InnerBody(TVar tv, Object payload) {
      this.tv = tv;
      this.payload = payload;
      self = Info.thunk(this, 0, "orelse-inner-thunk");
    }

    @Override
    public int run(int label, Fiber f) {
      runs++;
      if (f.currentTxn == null) {
        sawNullTransaction = true;
        return f.fault("orelse witness: inner body without transaction");
      }
      if (runs == 1) {
        interruptedChild = f.currentTxn;
        Stm.writeTVar(f, tv, "orelse-uncommitted");
        f.raised = new HsException(HsException.USER, payload);
        f.deliveringAsync = true;
        return Abi.RAISE;
      }
      committedChild = f.currentTxn;
      Stm.writeTVar(f, tv, "orelse-committed");
      f.r[0] = Stm.readTVar(f, tv);
      return Abi.RETURN;
    }

    @Override
    public Info info(int label) {
      return self;
    }
  }

  /** orElse LEFT branch: forces the inner thunk via ENTER under the child txn. */
  private static final class LeftBranch extends Code {
    private final Thunk inner;
    private final Info self =
        Info.blockWithFormal(this, 0, Abi.FUNCTION, "orelse-left", 0, 0, 1, 0, 0);
    int runs;
    boolean sawNullTransaction;

    LeftBranch(Thunk inner) {
      this.inner = inner;
    }

    @Override
    public int run(int label, Fiber f) {
      runs++;
      if (f.currentTxn == null) {
        sawNullTransaction = true;
        return f.fault("orelse witness: left branch without transaction");
      }
      f.r[0] = inner;
      return Abi.ENTER;
    }

    @Override
    public Info info(int label) {
      return self;
    }
  }

  /** orElse RIGHT branch: must never run on the async path. */
  private static final class RightBranch extends Code {
    private final Info self =
        Info.blockWithFormal(this, 0, Abi.FUNCTION, "orelse-right", 0, 0, 1, 0, 0);
    int runs;

    @Override
    public int run(int label, Fiber f) {
      runs++;
      return f.fault("orelse witness: right alternative must not run");
    }

    @Override
    public Info info(int label) {
      return self;
    }
  }

  /** The atomically action: pushes orElse(left, right), then enters left. */
  private static final class OrElseAction extends Code {
    private final LeftBranch left;
    private final RightBranch right;
    private final Info self =
        Info.blockWithFormal(this, 0, Abi.FUNCTION, "orelse-action", 0, 0, 1, 0, 0);
    int runs;
    int transactionEntries;
    StmTxn interruptedOuter;
    StmTxn successfulOuter;
    boolean sawNullTransaction;

    OrElseAction(LeftBranch left, RightBranch right) {
      this.left = left;
      this.right = right;
    }

    @Override
    public int run(int label, Fiber f) {
      runs++;
      if (f.currentTxn == null) {
        sawNullTransaction = true;
        return f.fault("orelse witness: action without transaction");
      }
      transactionEntries++;
      if (runs == 1) {
        interruptedOuter = f.currentTxn;
      } else {
        successfulOuter = f.currentTxn;
      }
      if (!CatchRetryFrame.push(f, left.self, right.self)) {
        return f.reserveFailed();
      }
      return Stm.enterNullaryAction(f, left.self);
    }

    @Override
    public Info info(int label) {
      return self;
    }
  }

  /** Outer thunk body: pushes the suffix, then atomically(orElseAction). */
  private static final class OuterBody extends Code {
    private final Info action;
    private final OuterSuffix suffix;
    private final Info self;
    int runs;

    OuterBody(Info action, OuterSuffix suffix) {
      this.action = action;
      this.suffix = suffix;
      self = Info.thunk(this, 0, "orelse-outer-thunk");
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
      if (!AtomicallyFrame.push(f, action)) {
        return f.reserveFailed();
      }
      return Stm.enterNullaryAction(f, action);
    }

    @Override
    public Info info(int label) {
      return self;
    }
  }

  public static void main(String[] args) {
    Object payload = new Object();
    TVar tv = Stm.newTVar("orelse-initial");
    InnerBody innerBody = new InnerBody(tv, payload);
    Thunk inner = new Thunk(innerBody.self);
    LeftBranch left = new LeftBranch(inner);
    RightBranch right = new RightBranch();
    OrElseAction action = new OrElseAction(left, right);
    OuterSuffix suffix = new OuterSuffix();
    OuterBody body = new OuterBody(action.self, suffix);
    Thunk outer = new Thunk(body.self);

    // S0 straddling abort.
    Fiber f = fiber();
    CatchSink rec = new CatchSink();
    check("S0 setup: outer catch installed",
        CatchFrame.push(f, rec.self, Abi.UNMASKED), f.faultMessage());
    f.r[0] = outer;
    int claimed = outer.enter(f);
    check("S0 setup: real outer claim pushes UPDATE",
        claimed == Abi.CONTINUE && outer.stateAcquire() == Thunk.BLACKHOLE
            && f.topInfo() == ThunkUpdate.frame(),
        "status=" + claimed + " state=" + outer.stateAcquire());
    int st = Dispatcher.run(f);
    check("S0 handler delivery with identity",
        st == Abi.DONE && rec.calls == 1 && rec.observed == payload,
        "status=" + st + " calls=" + rec.calls);
    check("S0 inner thunk INDIRECTION over ApStack",
        inner.stateAcquire() == Thunk.INDIRECTION && inner.payload() instanceof ApStack,
        "state=" + inner.stateAcquire());
    check("S0 outer thunk INDIRECTION over ApStack",
        outer.stateAcquire() == Thunk.INDIRECTION && outer.payload() instanceof ApStack,
        "state=" + outer.stateAcquire());
    check("S0 aborted writes unpublished",
        "orelse-initial".equals(Stm.readTVarIO(tv)) && f.currentTxn == null,
        "value=" + Stm.readTVarIO(tv) + " txn=" + f.currentTxn);
    check("S0 right alternative never ran",
        right.runs == 0, "rightRuns=" + right.runs);
    check("S0 body prefix ran once and suffix frozen",
        body.runs == 1 && suffix.calls == 0 && innerBody.runs == 1 && action.runs == 1
            && left.runs == 1,
        "body=" + body.runs + " suffix=" + suffix.calls + " inner=" + innerBody.runs
            + " action=" + action.runs + " left=" + left.runs);

    // S1 straddling resume.
    Fiber g = fiber();
    g.next = new ForceThunk(outer).self;
    int resumed = Dispatcher.run(g);
    check("S1 re-force commits under a fresh transaction distinct from the interrupted one",
        resumed == Abi.DONE && action.runs == 2 && action.transactionEntries == 2
            && action.interruptedOuter != null && action.successfulOuter != null
            && action.interruptedOuter != action.successfulOuter
            && innerBody.interruptedChild != null && innerBody.committedChild != null
            && innerBody.interruptedChild != innerBody.committedChild
            && !action.sawNullTransaction && !left.sawNullTransaction
            && !innerBody.sawNullTransaction && "orelse-committed".equals(Stm.readTVarIO(tv)),
        "status=" + resumed + " stored=" + Stm.readTVarIO(tv));
    check("S1 inner body completed, suffix ran exactly once with the committed value",
        innerBody.runs == 2 && body.runs == 1 && suffix.calls == 1
            && "orelse-committed".equals(suffix.observed) && right.runs == 0,
        "inner=" + innerBody.runs + " body=" + body.runs + " suffix=" + suffix.calls);
    check("S1 outer publishes the committed value",
        outer.stateAcquire() == Thunk.INDIRECTION
            && "orelse-committed".equals(outer.payload())
            && inner.stateAcquire() == Thunk.INDIRECTION
            && "orelse-committed".equals(inner.payload()),
        "outer=" + outer.payload() + " inner=" + inner.payload());

    // S2 sharing.
    Fiber h = fiber();
    h.next = new ForceThunk(outer).self;
    int shared = Dispatcher.run(h);
    check("S2 third force shares without replay",
        shared == Abi.DONE && "orelse-committed".equals(h.r[0]) && action.runs == 2
            && body.runs == 1 && suffix.calls == 1 && innerBody.runs == 2 && left.runs == 2
            && right.runs == 0,
        "status=" + shared + " action=" + action.runs + " body=" + body.runs
            + " suffix=" + suffix.calls + " inner=" + innerBody.runs + " left=" + left.runs);

    System.out.println("stm-orelse-update-boundary " + passed + "/" + (passed + failed));
    if (failed != 0) {
      System.exit(1);
    }
  }
}
