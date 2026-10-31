// SPDX-License-Identifier: Apache-2.0
// Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
package ghcjvm.rts;

import java.util.ArrayList;

/**
 * Boundary regression cover for the integrated ATOMICALLY async-unwind
 * restart (commit 43c7ce61b; Goal 0010 D-002 first-slice contract).
 *
 * <p>Extends {@link AsyncStmThunkRecoveryCheck} without duplicating its exact
 * cases: that check covers a single thunk whose action is interrupted. This
 * suite covers the boundaries it misses, using only the real {@link
 * Thunk#enter}, {@link ThunkUpdate}, {@link AtomicallyFrame#push}, {@link
 * ApStack}, {@link Dispatcher#run}, and {@link AsyncUnwind} paths, plus one
 * focused frame-level branch test for the restart seed itself:
 *
 * <ul>
 *   <li>I (inner-UPDATE): a nested thunk forced INSIDE the atomically action
 *       via {@code ENTER}; both thunks must suspend as {@code INDIRECTION}
 *       over an {@link ApStack}, and the re-force must commit under a fresh
 *       transaction with the outer prefix run once and the suffix run once.
 *   <li>M (outer mask): a {@link MaskFrame} BELOW the ATOMICALLY boundary;
 *       the exceptional continuation must observe the applied mask, the
 *       suspended {@link ApStack} must carry the mask snap plus the
 *       action-only restart seed, and resume must restore the mask.
 *   <li>U (underflow): a real reserve spill ({@code INITIAL_STACK} fill per
 *       {@link R5CorrUnderflowMaskCheck}) with the ATOMICALLY/UPDATE boundary
 *       spanning segments; restart must still commit with no strand.
 *   <li>R (reserve-failure, pre-claim): a tight-limit resumer whose ApStack
 *       entry reserve fails before the Thunk re-claim ({@code enterIndirectee}
 *       R3F-7); the resumer parent {@code currentTxn} must stay intact, the
 *       raised object must be the canonical {@code STACK_OVERFLOW}, the old
 *       transaction must stay aborted, and the published suspension must be
 *       unmutated.
 *   <li>R2 (reserve-failure, in-run): the restart seed is already on the
 *       resumer stack while the 1W3R {@code AtomicallyFrame.push} reserve
 *       fails inside {@code AtomicallyRestartFrame.run}; the parent {@code
 *       currentTxn} must stay identical, the failure must surface the
 *       canonical {@code STACK_OVERFLOW} payload with the reserve-failed
 *       status, and the action must never be entered. No suspension
 *       preservation is asserted here: the seed was already popped, so this
 *       is the synchronous post-pop failure path, distinct from R.
 *   <li>C (positive control): an ordinary atomically thunk commits once.
 * </ul>
 *
 */
public final class AtomicallyRestartBoundaryCheck {
  private static int passed;
  private static int failed;

  private AtomicallyRestartBoundaryCheck() {}

  private static void check(String label, boolean ok, Object detail) {
    System.out.println((ok ? "ok " : "FAIL ") + label + (ok ? "" : ": " + detail));
    if (ok) {
      passed++;
    } else {
      failed++;
    }
  }

  private static Fiber fiber(int limit) {
    Fiber f = new Fiber(Abi.DEFAULT_FUEL, limit, false);
    f.pushInfo(Stop.frame(0, 0));
    return f;
  }

  private static final class ForceThunk extends Code {
    private final Thunk thunk;
    private final Info self = Info.block(this, 0, Abi.FUNCTION, "arb-force", 0, 0, 0, 0);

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

  private static final class Recorder extends Code {
    private final Info self = Info.block(this, 0, Abi.FUNCTION, "arb-catch", 0, 0, 0, 0);
    Object observed;
    int calls;
    int seenMask = -1;

    @Override
    public int run(int label, Fiber f) {
      calls++;
      seenMask = f.mask;
      observed = f.r[0];
      return Abi.DONE;
    }

    @Override
    public Info info(int label) {
      return self;
    }
  }

  private static final class Suffix extends Code {
    private final Info self;
    int calls;
    Object observed;

    Suffix(String name) {
      self = Info.block(this, 0, Abi.RETURN_POINT, name, 0, 0, 0, 0);
    }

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

  /** TVar action interrupted on its first entry; commits on re-entry. */
  private static final class RaiseAction extends Code {
    private final TVar tv;
    private final Object payload;
    private final String committed;
    private final String uncommitted;
    private final Info self;
    int runs;
    int transactionEntries;
    StmTxn interruptedTransaction;
    StmTxn successfulTransaction;
    boolean sawNullTransaction;
    Object result;

    RaiseAction(TVar tv, Object payload, String committed, String uncommitted, String name) {
      this.tv = tv;
      this.payload = payload;
      this.committed = committed;
      this.uncommitted = uncommitted;
      self = Info.blockWithFormal(this, 0, Abi.FUNCTION, name, 0, 0, 1, 0, 0);
    }

    @Override
    public int run(int label, Fiber f) {
      runs++;
      if (runs == 1) {
        if (f.currentTxn != null) {
          transactionEntries++;
          interruptedTransaction = f.currentTxn;
          Stm.writeTVar(f, tv, uncommitted);
        }
        f.raised = new HsException(HsException.USER, payload);
        f.deliveringAsync = true;
        return Abi.RAISE;
      }
      if (f.currentTxn == null) {
        sawNullTransaction = true;
        return f.fault("arb witness: resumed TVar action without transaction");
      }
      transactionEntries++;
      successfulTransaction = f.currentTxn;
      Stm.writeTVar(f, tv, committed);
      result = Stm.readTVar(f, tv);
      f.r[0] = result;
      return Abi.RETURN;
    }

    @Override
    public Info info(int label) {
      return self;
    }
  }

  /** Action that forces the nested inner thunk via ENTER under the live txn. */
  private static final class ForwardInnerAction extends Code {
    private final Thunk inner;
    private final Info self =
        Info.blockWithFormal(this, 0, Abi.FUNCTION, "arb-inner-forward-action", 0, 0, 1, 0, 0);
    int runs;
    int transactionEntries;
    StmTxn interruptedTransaction;
    StmTxn successfulTransaction;
    boolean sawNullTransaction;

    ForwardInnerAction(Thunk inner) {
      this.inner = inner;
    }

    @Override
    public int run(int label, Fiber f) {
      runs++;
      if (f.currentTxn == null) {
        sawNullTransaction = true;
        return f.fault("arb witness: inner-forward action without transaction");
      }
      transactionEntries++;
      if (runs == 1) {
        interruptedTransaction = f.currentTxn;
      } else {
        successfulTransaction = f.currentTxn;
      }
      f.r[0] = inner;
      return Abi.ENTER;
    }

    @Override
    public Info info(int label) {
      return self;
    }
  }

  /** Nested thunk body: async interrupt on run 1, transactional value on 2. */
  private static final class InnerBody extends Code {
    private final TVar tv;
    private final Object payload;
    private final Info self;
    int runs;

    InnerBody(TVar tv, Object payload) {
      this.tv = tv;
      this.payload = payload;
      self = Info.thunk(this, 0, "arb-inner-thunk");
    }

    @Override
    public int run(int label, Fiber f) {
      runs++;
      if (runs == 1) {
        Stm.writeTVar(f, tv, "inner-uncommitted");
        f.raised = new HsException(HsException.USER, payload);
        f.deliveringAsync = true;
        return Abi.RAISE;
      }
      Stm.writeTVar(f, tv, "inner-value");
      f.r[0] = Stm.readTVar(f, tv);
      return Abi.RETURN;
    }

    @Override
    public Info info(int label) {
      return self;
    }
  }

  /** Outer thunk body: optional suffix, optional mask below, then atomically. */
  private static final class OuterBody extends Code {
    private final Info action;
    private final Suffix suffix;
    private final boolean maskBelow;
    private final Info self;
    int runs;

    OuterBody(Info action, Suffix suffix, boolean maskBelow, String name) {
      this.action = action;
      this.suffix = suffix;
      this.maskBelow = maskBelow;
      self = Info.thunk(this, 0, name);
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
      if (maskBelow) {
        if (!MaskFrame.push(f, Abi.MASKED_INTERRUPTIBLE)) {
          return f.reserveFailed();
        }
        f.mask = Abi.MASKED_INTERRUPTIBLE;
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

  /** Ordinary non-interrupted TVar read used by the positive control. */
  private static final class PlainAction extends Code {
    private final TVar tv;
    private final Info self =
        Info.blockWithFormal(this, 0, Abi.FUNCTION, "arb-plain-action", 0, 0, 1, 0, 0);
    int runs;
    int transactionEntries;
    boolean sawNullTransaction;

    PlainAction(TVar tv) {
      this.tv = tv;
    }

    @Override
    public int run(int label, Fiber f) {
      runs++;
      if (f.currentTxn == null) {
        sawNullTransaction = true;
        return f.fault("arb witness: plain action without transaction");
      }
      transactionEntries++;
      f.r[0] = Stm.readTVar(f, tv);
      return Abi.RETURN;
    }

    @Override
    public Info info(int label) {
      return self;
    }
  }

  /** Segment-fill pad copied from the R5Corr underflow spill pattern. */
  private static final class FillFw extends Code {
    final Info entry = Info.block(this, 0, Abi.RETURN_POINT, "arb-fill-forward", 0, 1, 0, 0);

    @Override
    public int run(int label, Fiber f) {
      f.popR();
      return Abi.RETURN;
    }

    @Override
    public Info info(int label) {
      return entry;
    }
  }

  private static void innerUpdateNestedForce() {
    Object payload = new Object();
    TVar tv = Stm.newTVar("i-initial");
    InnerBody innerBody = new InnerBody(tv, payload);
    Thunk inner = new Thunk(innerBody.self);
    ForwardInnerAction action = new ForwardInnerAction(inner);
    Suffix suffix = new Suffix("arb-i-suffix");
    OuterBody body = new OuterBody(action.self, suffix, false, "arb-i-outer");
    Thunk outer = new Thunk(body.self);

    Fiber f = fiber(64);
    Recorder rec = new Recorder();
    check("I setup: outer catch installed",
        CatchFrame.push(f, rec.self, Abi.UNMASKED), f.faultMessage());
    f.r[0] = outer;
    int claimed = outer.enter(f);
    check("I setup: real thunk claim pushes UPDATE",
        claimed == Abi.CONTINUE && outer.stateAcquire() == Thunk.BLACKHOLE
            && f.topInfo() == ThunkUpdate.frame(),
        "status=" + claimed + " state=" + outer.stateAcquire());
    int st = Dispatcher.run(f);
    check("I interrupt reaches the outer handler with identity",
        st == Abi.DONE && rec.calls == 1 && rec.observed == payload,
        "status=" + st + " calls=" + rec.calls);
    check("I inner thunk suspends as INDIRECTION over ApStack",
        inner.stateAcquire() == Thunk.INDIRECTION && inner.payload() instanceof ApStack,
        "state=" + inner.stateAcquire());
    check("I outer thunk suspends as INDIRECTION over ApStack",
        outer.stateAcquire() == Thunk.INDIRECTION && outer.payload() instanceof ApStack,
        "state=" + outer.stateAcquire());
    check("I async abort restores the outer transaction",
        f.currentTxn == null, "currentTxn=" + f.currentTxn);
    check("I aborted inner write never published",
        "i-initial".equals(Stm.readTVarIO(tv)), "value=" + Stm.readTVarIO(tv));
    check("I prefix and suffix frozen until the re-force",
        body.runs == 1 && suffix.calls == 0 && innerBody.runs == 1 && action.runs == 1
            && action.transactionEntries == 1,
        "body=" + body.runs + " suffix=" + suffix.calls + " inner=" + innerBody.runs
            + " action=" + action.runs);

    Fiber g = fiber(256);
    g.next = new ForceThunk(outer).self;
    int resumed = Dispatcher.run(g);
    check("I re-force commits under a fresh transaction",
        resumed == Abi.DONE && action.runs == 2 && action.transactionEntries == 2
            && action.interruptedTransaction != null && action.successfulTransaction != null
            && action.interruptedTransaction != action.successfulTransaction
            && !action.sawNullTransaction && "inner-value".equals(Stm.readTVarIO(tv)),
        "status=" + resumed + " runs=" + action.runs + " stored=" + Stm.readTVarIO(tv));
    check("I inner body completed once and published the value",
        innerBody.runs == 2 && inner.stateAcquire() == Thunk.INDIRECTION
            && "inner-value".equals(inner.payload()),
        "runs=" + innerBody.runs + " state=" + inner.stateAcquire());
    check("I prefix ran exactly once, suffix ran exactly once",
        body.runs == 1 && suffix.calls == 1 && "inner-value".equals(suffix.observed),
        "body=" + body.runs + " suffix=" + suffix.calls);
    check("I re-force publishes the completed outer result",
        outer.stateAcquire() == Thunk.INDIRECTION && "inner-value".equals(outer.payload()),
        "state=" + outer.stateAcquire() + " payload=" + outer.payload());

    Fiber h = fiber(256);
    h.next = new ForceThunk(outer).self;
    int shared = Dispatcher.run(h);
    check("I third force shares without replay",
        shared == Abi.DONE && "inner-value".equals(h.r[0]) && action.runs == 2
            && body.runs == 1 && suffix.calls == 1 && innerBody.runs == 2,
        "status=" + shared + " action=" + action.runs + " inner=" + innerBody.runs);
  }

  private static void outerMaskBelowBoundary() {
    Object payload = new Object();
    TVar tv = Stm.newTVar("m-initial");
    RaiseAction action =
        new RaiseAction(tv, payload, "m-committed", "m-uncommitted", "arb-m-action");
    Suffix suffix = new Suffix("arb-m-suffix");
    OuterBody body = new OuterBody(action.self, suffix, true, "arb-m-outer");
    Thunk outer = new Thunk(body.self);

    Fiber f = fiber(128);
    Recorder rec = new Recorder();
    check("M setup: outer catch installed",
        CatchFrame.push(f, rec.self, Abi.UNMASKED), f.faultMessage());
    f.r[0] = outer;
    check("M setup: real thunk claim pushes UPDATE",
        outer.enter(f) == Abi.CONTINUE && outer.stateAcquire() == Thunk.BLACKHOLE,
        "state=" + outer.stateAcquire());
    int st = Dispatcher.run(f);
    check("M exceptional continuation observes the applied mask",
        st == Abi.DONE && rec.calls == 1 && rec.observed == payload
            && rec.seenMask == Abi.MASKED_INTERRUPTIBLE,
        "status=" + st + " mask=" + rec.seenMask);
    Object p = outer.payload();
    boolean hasMask = false;
    boolean hasSeed = false;
    long maskWord = -1;
    if (p instanceof ApStack ap) {
      for (ApStack.FrameSnap snap : ap.frames()) {
        String n = snap.info == null ? null : snap.info.name;
        if ("<mask>".equals(n)) {
          hasMask = true;
          if (snap.words.length > 0) {
            maskWord = snap.words[0];
          }
        }
        if ("<atomically-restart>".equals(n)) {
          hasSeed = true;
        }
      }
    }
    check("M suspended ApStack carries the mask snap plus the restart seed",
        outer.stateAcquire() == Thunk.INDIRECTION && hasMask && hasSeed
            && maskWord == Abi.MASKED_INTERRUPTIBLE,
        "state=" + outer.stateAcquire() + " mask=" + hasMask + " seed=" + hasSeed);
    check("M async abort restores the outer transaction",
        f.currentTxn == null, "currentTxn=" + f.currentTxn);
    check("M aborted write never published",
        "m-initial".equals(Stm.readTVarIO(tv)), "value=" + Stm.readTVarIO(tv));

    Fiber g = fiber(256);
    g.next = new ForceThunk(outer).self;
    int resumed = Dispatcher.run(g);
    check("M resume commits under a fresh transaction",
        resumed == Abi.DONE && action.runs == 2 && action.transactionEntries == 2
            && !action.sawNullTransaction && "m-committed".equals(Stm.readTVarIO(tv)),
        "status=" + resumed + " stored=" + Stm.readTVarIO(tv));
    check("M resume restores the mask and runs the suffix once",
        body.runs == 1 && suffix.calls == 1 && g.mask == Abi.MASKED_INTERRUPTIBLE,
        "body=" + body.runs + " suffix=" + suffix.calls + " mask=" + g.mask);

    Fiber h = fiber(256);
    h.next = new ForceThunk(outer).self;
    int shared = Dispatcher.run(h);
    check("M third force shares without replay",
        shared == Abi.DONE && "m-committed".equals(h.r[0]) && action.runs == 2
            && suffix.calls == 1,
        "status=" + shared + " action=" + action.runs);
  }

  private static void underflowSpanningResume() {
    Fiber f = new Fiber(Abi.DEFAULT_FUEL, 4096, false);
    if (!f.reserve(0, 1)) {
      check("U setup: stop reserve admitted", false, f.faultMessage());
      return;
    }
    f.pushInfo(Stop.frame(0, 1));
    Recorder rec = new Recorder();
    if (!CatchFrame.push(f, rec.self, Abi.UNMASKED)) {
      check("U setup: outer catch installed", false, f.faultMessage());
      return;
    }
    FillFw fw = new FillFw();
    boolean fillOk = true;
    String fillFault = null;
    for (int i = 0; i < Abi.INITIAL_STACK; i++) {
      if (!f.reserve(0, 1)) {
        fillOk = false;
        fillFault = f.faultMessage();
        break;
      }
      f.pushInfo(fw.entry);
    }
    check("U setup: deep fill admitted", fillOk, fillFault);
    boolean spilled = f.topInfo() == UnderflowFrame.frame() || f.segmentCount() >= 2;
    check("U setup: real reserve spill spans segments",
        spilled, "segs=" + f.segmentCount());

    Object payload = new Object();
    TVar tv = Stm.newTVar("u-initial");
    RaiseAction action =
        new RaiseAction(tv, payload, "u-committed", "u-uncommitted", "arb-u-action");
    Suffix suffix = new Suffix("arb-u-suffix");
    OuterBody body = new OuterBody(action.self, suffix, false, "arb-u-outer");
    Thunk outer = new Thunk(body.self);
    f.next = new ForceThunk(outer).self;
    int st = Dispatcher.run(f);
    check("U interrupt unwinds across segments to the handler",
        st == Abi.DONE && rec.calls == 1 && rec.observed == payload,
        "status=" + st + " fault=" + f.faultMessage());
    check("U outer thunk suspends as INDIRECTION over ApStack",
        outer.stateAcquire() == Thunk.INDIRECTION && outer.payload() instanceof ApStack,
        "state=" + outer.stateAcquire());
    check("U aborted write never published",
        "u-initial".equals(Stm.readTVarIO(tv)) && f.currentTxn == null,
        "value=" + Stm.readTVarIO(tv));

    Fiber g = fiber(256);
    g.next = new ForceThunk(outer).self;
    int resumed = Dispatcher.run(g);
    check("U restart still commits with segments restored",
        resumed == Abi.DONE && action.runs == 2 && action.transactionEntries == 2
            && !action.sawNullTransaction && "u-committed".equals(Stm.readTVarIO(tv))
            && g.stackDepthRefs() == 0 && g.stackDepthWords() == 0,
        "status=" + resumed + " stored=" + Stm.readTVarIO(tv));
    check("U prefix ran once, suffix ran once, no strand",
        body.runs == 1 && suffix.calls == 1 && outer.stateAcquire() == Thunk.INDIRECTION
            && "u-committed".equals(outer.payload()),
        "body=" + body.runs + " suffix=" + suffix.calls);
  }

  private static void restartReserveFailure() {
    Object payload = new Object();
    TVar tv = Stm.newTVar("r-initial");
    RaiseAction action =
        new RaiseAction(tv, payload, "r-committed", "r-uncommitted", "arb-r-action");
    Suffix suffix = new Suffix("arb-r-suffix");
    OuterBody body = new OuterBody(action.self, suffix, false, "arb-r-outer");
    Thunk outer = new Thunk(body.self);

    Fiber f = fiber(256);
    Recorder rec = new Recorder();
    check("R setup: outer catch installed",
        CatchFrame.push(f, rec.self, Abi.UNMASKED), f.faultMessage());
    f.r[0] = outer;
    check("R setup: real thunk claim pushes UPDATE",
        outer.enter(f) == Abi.CONTINUE && outer.stateAcquire() == Thunk.BLACKHOLE,
        "state=" + outer.stateAcquire());
    check("R setup: interrupt reaches the handler",
        Dispatcher.run(f) == Abi.DONE && rec.calls == 1 && rec.observed == payload,
        "calls=" + rec.calls);
    Object suspended = outer.payload();
    check("R setup: outer suspends as INDIRECTION over ApStack",
        outer.stateAcquire() == Thunk.INDIRECTION && suspended instanceof ApStack,
        "state=" + outer.stateAcquire());

    StmTxn parent = new StmTxn(new ArrayList<>());
    Fiber tight = new Fiber(Abi.DEFAULT_FUEL, 4, false);
    tight.pushInfo(Stop.frame(0, 0));
    Recorder tightRec = new Recorder();
    check("R setup: tight resumer catch installed",
        CatchFrame.push(tight, tightRec.self, Abi.UNMASKED), tight.faultMessage());
    tight.currentTxn = parent;
    tight.next = new ForceThunk(outer).self;
    int st = Dispatcher.run(tight);
    check("R failed resume raises to the resumer handler",
        st == Abi.DONE && tightRec.calls == 1,
        "status=" + st + " fault=" + tight.faultMessage());
    check("R raised is STACK_OVERFLOW with identity",
        tightRec.observed == RtsExceptions.stackOverflow(),
        "got=" + tightRec.observed);
    check("R resumer parent currentTxn intact",
        tight.currentTxn == parent, "currentTxn=" + tight.currentTxn);
    check("R old transaction aborted, write never published",
        "r-initial".equals(Stm.readTVarIO(tv)), "value=" + Stm.readTVarIO(tv));
    check("R no partial mutation: suspension intact",
        outer.stateAcquire() == Thunk.INDIRECTION && outer.payload() == suspended,
        "state=" + outer.stateAcquire());
    check("R action never ran on the resumer",
        action.runs == 1 && body.runs == 1 && suffix.calls == 0,
        "action=" + action.runs + " body=" + body.runs + " suffix=" + suffix.calls);
  }

  private static void positiveControl() {
    TVar tv = Stm.newTVar("c-seed");
    PlainAction action = new PlainAction(tv);
    OuterBody body = new OuterBody(action.self, null, false, "arb-c-outer");
    Thunk thunk = new Thunk(body.self);
    Fiber f = fiber(64);
    f.next = new ForceThunk(thunk).self;
    int st = Dispatcher.run(f);
    check("C ordinary atomically thunk commits once",
        st == Abi.DONE && action.runs == 1 && action.transactionEntries == 1
            && !action.sawNullTransaction && body.runs == 1,
        "status=" + st + " runs=" + action.runs);
    check("C UPDATE publishes the TVar result",
        thunk.stateAcquire() == Thunk.INDIRECTION && "c-seed".equals(thunk.payload()),
        "state=" + thunk.stateAcquire() + " payload=" + thunk.payload());
  }

  /** Recording action tape for the in-run reserve-failure discriminator. */
  private static final class ActionTape extends Code {
    private final Info self =
        Info.blockWithFormal(this, 0, Abi.FUNCTION, "arb-r2-action", 0, 0, 1, 0, 0);
    int runs;

    @Override
    public int run(int label, Fiber f) {
      runs++;
      return f.fault("arb witness: restart action entered despite failed push reserve");
    }

    @Override
    public Info info(int label) {
      return self;
    }
  }

  private static void restartPushReserveFailureInRun() {
    // R2: the restart seed is already on the resumer stack while the 1W3R
    // AtomicallyFrame.push reserve fails INSIDE AtomicallyRestartFrame.run
    // (post-pop). Distinct from R (pre-claim ApStack entry reserve): no
    // thunk/suspension preservation is asserted here, only parent identity,
    // exact status/payload, and no action entry or transaction mutation.
    ActionTape action = new ActionTape();
    StmTxn parent = new StmTxn(new ArrayList<>());
    // Stop(1R) + direct Catch(1W2R) + seed action+Info(2R) = 5R/1W live.
    // After the run pops the seed, 3R remain and the push needs 3R more:
    // 6R > 5 refuses while the setup fits.
    Fiber tight = new Fiber(Abi.DEFAULT_FUEL, 5, false);
    tight.pushInfo(Stop.frame(0, 0));
    Recorder rec = new Recorder();
    check("R2 setup: tight resumer catch installed",
        CatchFrame.push(tight, rec.self, Abi.UNMASKED), tight.faultMessage());
    tight.pushR(action.self);
    tight.pushInfo(AtomicallyRestartFrame.frame());
    tight.currentTxn = parent;
    tight.next = AtomicallyRestartFrame.frame();
    int st = Dispatcher.run(tight);
    check("R2 failed push raises to the resumer handler",
        st == Abi.DONE && rec.calls == 1,
        "status=" + st + " fault=" + tight.faultMessage());
    check("R2 raised is STACK_OVERFLOW with identity",
        rec.observed == RtsExceptions.stackOverflow(),
        "got=" + rec.observed);
    check("R2 resumer parent currentTxn unchanged",
        tight.currentTxn == parent, "currentTxn=" + tight.currentTxn);
    check("R2 restart action never entered, transaction unmutated",
        action.runs == 0, "runs=" + action.runs);
  }

  public static void main(String[] args) {
    innerUpdateNestedForce();
    outerMaskBelowBoundary();
    underflowSpanningResume();
    restartReserveFailure();
    restartPushReserveFailureInRun();
    positiveControl();
    System.out.println("atomically-restart-boundary " + passed + "/" + (passed + failed));
    if (failed != 0) {
      System.exit(1);
    }
  }
}
