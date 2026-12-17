// SPDX-License-Identifier: Apache-2.0
// Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
package ghcjvm.rts;

import java.util.ArrayList;

/**
 * W304 INV-QUAL-007 triad: async unwind through UPDATE_FRAME and the
 * CatchRetryFrame alternative transaction unwind.
 *
 * <p>Regression legs (fail pre-fix): the capturing async walk silently
 * absorbed a non-Thunk (or truncated) UPDATE frame's suspension into the
 * next outer thunk instead of faulting closed like {@link ThunkUpdate#run}
 * and {@code Dispatcher.unwindThunkUpdates}; {@link CatchRetryFrame#unwind}
 * dereferenced a null outer transaction (NPE on the retry leg, silent
 * {@code currentTxn} corruption on the non-retry leg) and treated any
 * corrupt phase word as phase-1, where sibling {@link CatchStmFrame#unwind}
 * faults with no parent. {@link HaskellRuntimeException} accepted an empty
 * unstructured message while its tagged constructor rejects an empty tag.
 */
public final class ExceptionUnwindW304Check {
  private static int passed;
  private static int failed;

  private ExceptionUnwindW304Check() {}

  private static void check(String label, boolean ok, Object detail) {
    System.out.println((ok ? "ok " : "FAIL ") + label + (ok ? "" : ": " + detail));
    if (ok) {
      passed++;
    } else {
      failed++;
    }
  }

  /** Minimal entry code for resume snaps / thunk bodies. */
  private static final class Nop extends Code {
    final Info self = Info.block(this, 0, Abi.FUNCTION, "w304-nop", 0, 0, 0, 0);

    @Override
    public int run(int label, Fiber f) {
      return Abi.RETURN;
    }

    @Override
    public Info info(int label) {
      return self;
    }
  }

  private static Fiber fiber() {
    Fiber f = new Fiber(Abi.DEFAULT_FUEL, 1 << 20, false);
    f.pushInfo(Stop.frame(0, 0));
    f.next = new Nop().self;
    return f;
  }

  private static HsException armed(Fiber f) {
    HsException ex = new HsException(HsException.USER, "w304-async");
    f.raised = ex;
    f.deliveringAsync = true;
    return ex;
  }

  /** Regression: non-Thunk updatee on the capturing async walk faults closed. */
  private static void asyncNonThunkUpdatee() {
    Fiber f = fiber();
    armed(f);
    f.pushR(new Object()); // corrupt updatee: not a Thunk
    f.pushInfo(ThunkUpdate.frame());
    int st = -999;
    Throwable thrown = null;
    try {
      st = AsyncUnwind.run(f);
    } catch (Throwable t) {
      thrown = t;
    }
    check("reg-async-non-thunk-updatee-faults",
        thrown == null && st == Abi.FAULT
            && String.valueOf(f.faultMessage()).contains("UPDATE frame without a Thunk"),
        "st=" + st + " thrown=" + thrown + " fault=" + f.faultMessage());
  }

  /** Regression: truncated UPDATE frame (INFO only) faults, never throws. */
  private static void asyncTruncatedUpdate() {
    Fiber f = new Fiber(Abi.DEFAULT_FUEL, 1 << 20, false);
    f.next = new Nop().self;
    armed(f);
    f.pushInfo(ThunkUpdate.frame());
    int st = -999;
    Throwable thrown = null;
    try {
      st = AsyncUnwind.run(f);
    } catch (Throwable t) {
      thrown = t;
    }
    check("reg-async-truncated-update-faults",
        thrown == null && st == Abi.FAULT
            && String.valueOf(f.faultMessage()).contains("update frame is truncated"),
        "st=" + st + " thrown=" + thrown + " fault=" + f.faultMessage());
  }

  /** Positive: async delivery suspends a claimed thunk as an ApStack (never a freeze). */
  private static void asyncSuspendsThunk() {
    Fiber f = fiber();
    armed(f);
    Thunk t = new Thunk(Info.thunk(new Nop(), 0, "w304-updatee"));
    check("pos-async-claim", t.tryClaimForTest(), "claim refused");
    t.installUpdateFrameForTest(f);
    int st = AsyncUnwind.run(f);
    check("pos-async-suspends-apstack",
        t.stateAcquire() == Thunk.INDIRECTION && t.payload() instanceof ApStack
            && !String.valueOf(f.faultMessage()).contains("UPDATE frame without"),
        "st=" + st + " fault=" + f.faultMessage() + " payload=" + t.payload());
  }

  private static void pushCatchRetry(Fiber f, Object leftTxn, Object outer, long phase) {
    if (!f.reserve(1, 4)) {
      throw new AssertionError("catchRetry reserve: " + f.faultMessage());
    }
    f.pushR(leftTxn);
    f.pushR(new Object()); // right
    f.pushR(outer);
    f.pushW(phase);
    f.pushInfo(CatchRetryFrame.frame());
  }

  private static int unwindCatchRetry(Fiber f, Throwable[] thrown) {
    try {
      return CatchRetryFrame.frame().code.unwind(f);
    } catch (Throwable t) {
      thrown[0] = t;
      return -999;
    }
  }

  /** Regression: null outer on the retry leg faults instead of NPE in mergeReads. */
  private static void catchRetryNullOuterRetry() {
    Fiber f = fiber();
    StmTxn left = new StmTxn(new ArrayList<>());
    f.currentTxn = left;
    pushCatchRetry(f, left, null, 0);
    f.raised = HsException.STM_RETRY_SHARED;
    Throwable[] thrown = new Throwable[1];
    int st = unwindCatchRetry(f, thrown);
    check("reg-catchretry-null-outer-faults",
        thrown[0] == null && st == Abi.FAULT
            && String.valueOf(f.faultMessage()).contains("catchRetry unwind without outer txn"),
        "st=" + st + " thrown=" + thrown[0] + " fault=" + f.faultMessage());
  }

  /** Regression: corrupt phase word faults instead of parking as phase-1. */
  private static void catchRetryBadPhase() {
    Fiber f = fiber();
    StmTxn outer = new StmTxn(new ArrayList<>());
    StmTxn left = outer.beginOrElse();
    f.currentTxn = left;
    pushCatchRetry(f, left, outer, 7);
    f.raised = HsException.STM_RETRY_SHARED;
    Throwable[] thrown = new Throwable[1];
    int st = unwindCatchRetry(f, thrown);
    check("reg-catchretry-bad-phase-faults",
        thrown[0] == null && st == Abi.FAULT
            && String.valueOf(f.faultMessage()).contains("catchRetry unwind with bad phase"),
        "st=" + st + " thrown=" + thrown[0] + " fault=" + f.faultMessage());
  }

  /** Positive: non-retry sync exception aborts the child and restores outer (D-050). */
  private static void catchRetryNonRetryAbort() {
    Fiber f = fiber();
    StmTxn outer = new StmTxn(new ArrayList<>());
    StmTxn child = outer.beginOrElse();
    f.currentTxn = child;
    pushCatchRetry(f, child, outer, 0);
    f.raised = new HsException(HsException.USER, "w304-sync");
    Throwable[] thrown = new Throwable[1];
    int st = unwindCatchRetry(f, thrown);
    check("pos-catchretry-nonretry-restores-outer",
        thrown[0] == null && st == Abi.RAISE && f.currentTxn == outer,
        "st=" + st + " thrown=" + thrown[0] + " current=" + f.currentTxn);
  }

  /** Classification: RTS placeholder singletons are distinct and stable. */
  private static void exceptionClassification() {
    Object mvar = RtsExceptions.blockedIndefinitelyOnMVar();
    Object stm = RtsExceptions.blockedIndefinitelyOnSTM();
    Object loop = RtsExceptions.nonTermination();
    Object nested = RtsExceptions.nestedAtomically();
    Object overflow = RtsExceptions.stackOverflow();
    boolean distinct = mvar != stm && mvar != loop && mvar != nested && mvar != overflow
        && stm != loop && stm != nested && stm != overflow
        && loop != nested && loop != overflow && nested != overflow;
    check("pos-rts-placeholders-distinct-singletons",
        distinct && mvar == RtsExceptions.blockedIndefinitelyOnMVar()
            && stm == RtsExceptions.blockedIndefinitelyOnSTM()
            && loop == RtsExceptions.nonTermination()
            && nested == RtsExceptions.nestedAtomically(),
        "placeholders alias or are not singletons");
    check("pos-stm-retry-shared-carrier",
        HsException.STM_RETRY_SHARED.tag() == HsException.STM_RETRY
            && HsException.STM_RETRY_SHARED.payload() == null,
        "tag=" + HsException.STM_RETRY_SHARED.tag());
  }

  /** Regression: empty unstructured HaskellRuntimeException message is refused. */
  private static void runtimeExceptionEmptyMessage() {
    boolean refused = false;
    try {
      new HaskellRuntimeException("");
    } catch (IllegalArgumentException expected) {
      refused = true;
    }
    check("reg-runtime-exn-empty-message-refused", refused, "empty message accepted");
    HaskellRuntimeException unstructured = new HaskellRuntimeException("fault x");
    HaskellRuntimeException tagged = new HaskellRuntimeException("user", "payload");
    check("pos-runtime-exn-carriers",
        unstructured.hsTag().equals("HaskellRuntimeException")
            && "fault x".equals(unstructured.hsPayload())
            && tagged.hsTag().equals("user") && "payload".equals(tagged.hsPayload()),
        "tag=" + tagged.hsTag() + " payload=" + tagged.hsPayload());
  }

  /** Negative: ExceptionFamily decline is zero-mutation. */
  private static void exceptionFamilyDeclineNoMutation() {
    Fiber f = fiber();
    int maskBefore = f.mask;
    boolean pushed = MaskFrame.push(f, 0x5a5a);
    int rsp = f.rsp;
    int wsp = f.stackDepthWords();
    boolean accepted = ExceptionFamily.finishMaskNoExc(f, 999_999);
    check("neg-exceptionfamily-decline-zero-mutation",
        pushed && !accepted && f.rsp == rsp && f.stackDepthWords() == wsp
            && f.mask == maskBefore,
        "accepted=" + accepted + " rsp=" + f.rsp + "/" + rsp);
  }

  public static void main(String[] args) {
    asyncNonThunkUpdatee();
    asyncTruncatedUpdate();
    asyncSuspendsThunk();
    catchRetryNullOuterRetry();
    catchRetryBadPhase();
    catchRetryNonRetryAbort();
    exceptionClassification();
    runtimeExceptionEmptyMessage();
    exceptionFamilyDeclineNoMutation();
    System.out.println("exception-unwind-w304 " + passed + "/" + (passed + failed));
    if (failed != 0) {
      System.exit(1);
    }
  }
}
