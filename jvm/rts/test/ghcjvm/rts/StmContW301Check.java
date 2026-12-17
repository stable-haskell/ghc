// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.util.ArrayList;
import java.util.Arrays;
import java.util.List;

/**
 * Wave 301 slot 08 triad check: STM retry cancel of watch-less (empty-read-set)
 * parks, {@code getApStackVal#} over captured STM-frame slots, and stack-decode
 * walking over atomically/catchSTM/prompt frames. Upstream shapes:
 * {@code qsem001}/{@code qsemn001} (killThread on STM/MVar waiters),
 * {@code stack_stm_frames} (decoded stack inside atomically+catchSTM),
 * {@code cont_missing_prompt_err} (prompt frame above STM work).
 */
public final class StmContW301Check {
  private StmContW301Check() {}

  private static int fails;

  private static void ck(String name, boolean ok, Object detail) {
    System.out.println((ok ? "ok " : "FAIL ") + name + (ok ? "" : " :: " + detail));
    if (!ok) {
      fails++;
    }
  }

  private static final class Stub extends Code {
    static final Stub INSTANCE = new Stub();

    @Override
    public int run(int label, Fiber f) {
      return Abi.RETURN;
    }

    @Override
    public Info info(int label) {
      throw new UnsupportedOperationException();
    }
  }

  private static void push(Fiber f, Info info, long[] words, Object[] refs) {
    if (!f.reserve(words.length, refs.length + 1)) {
      throw new AssertionError("reserve " + info.name);
    }
    for (long w : words) {
      f.pushW(w);
    }
    for (Object r : refs) {
      f.pushR(r);
    }
    f.pushInfo(info);
  }

  /** Regression: a watch-less empty-read retry park (blockedOn = its group). */
  private static void groupCancelRegresses() {
    Fiber f = new Fiber(Abi.DEFAULT_FUEL, 128, true);
    WaitEdge edge = new WaitEdge(
        WaitEdge.Kind.STM_RETRY, WaitEdge.EdgeClass.RESOURCE_TO_WAITER, null, f, 7001L);
    StmRetryGroup group = new StmRetryGroup(f, edge);
    edge.resource = group;
    f.stmWatchTokens = new ArrayList<>();
    synchronized (RtsLock.LOCK) {
      f.blockedOn = group;
      f.waitToken = edge;
    }
    f.state = FiberState.BLOCKED;
    StmTxn.cancelWatches(f);
    ck("reg-group-cancelled", group.isCancelled(), group);
    ck("reg-group-unblocked", f.blockedOn == null && f.waitToken == null
        && f.state == FiberState.READY, f.blockedOn + "/" + f.waitToken + "/" + f.state);
    // Claim after cancel must lose (no late wake of a cancelled retry).
    ck("reg-group-claim-loses", !group.tryClaimWake(), "claimed");
  }

  /** Positive: ordinary TVar retry park still cancels through the same funnel. */
  private static void tvarCancelPositive() {
    Fiber f = new Fiber(Abi.DEFAULT_FUEL, 128, true);
    TVar tv = Stm.newTVar("init");
    Stm.Result<String> r = Stm.atomicallyValue(f, new ArrayList<>(), t -> {
      if ("init".equals(t.read(tv))) {
        Stm.retry();
      }
      return "go";
    });
    ck("pos-tvar-parked", r.outcome == StmTxn.Outcome.RETRY
        && f.blockedOn instanceof TVar && f.state == FiberState.BLOCKED, r.outcome);
    Stm.cancel(f);
    ck("pos-tvar-cancelled", f.blockedOn == null && f.waitToken == null
        && f.state == FiberState.READY, f.blockedOn + "/" + f.state);
  }

  /** Positive: decode walk over atomically/catchSTM/prompt/mask frames + spill. */
  private static void stackWalkPositive() throws Exception {
    Fiber fiber = new Fiber(Abi.DEFAULT_FUEL, 1 << 16, true);
    fiber.pushInfo(Stop.frame(0, 1));
    StmTxn txn = new StmTxn(new ArrayList<>());
    Object action = new Object();
    Object handler = new Object();
    PromptTag tag = PromptTag.fresh();
    push(fiber, AtomicallyFrame.frame(), new long[0], new Object[] {txn, action});
    push(fiber, CatchStmFrame.frame(), new long[0], new Object[] {txn, action, handler});
    push(fiber, PromptFrame.frame(), new long[0], new Object[] {tag});
    if (!MaskFrame.push(fiber, Abi.MASKED_INTERRUPTIBLE)) {
      throw new AssertionError("mask push");
    }
    Object[] many = new Object[600];
    Arrays.fill(many, action);
    push(fiber, Info.block(Stub.INSTANCE, 0, Abi.RETURN_POINT, "w301-spill-a", 0, 0, 0, many.length),
        new long[0], many);
    push(fiber, Info.block(Stub.INSTANCE, 0, Abi.RETURN_POINT, "w301-spill-b", 0, 0, 0, many.length),
        new long[0], many);
    StackClone.Snapshot snap = StackClone.snapshot(fiber);
    boolean catchStm = false;
    boolean atomically = false;
    boolean prompt = false;
    boolean underflow = false;
    boolean refsOk = true;
    Object carrier = snap;
    for (int guard = 0; guard < 100 && carrier != null; guard++) {
      StackDecodeCursor cur = StackDecodeCursor.resolve(carrier);
      long chunk = StackDecodeWalk.getStackFields(carrier);
      long off = 0;
      while (off < chunk) {
        StackClone.Frame fr = StackDecodeLayout.frameAt(cur, off);
        String nm = fr.info().name;
        if (nm.equals("<catchStm>")) {
          catchStm = true;
          // StackDecodeLayout maps native fixed offsets 1/2 -> action/handler.
          refsOk &= StackDecodeWalk.getStackClosure(cur, off + 1) == action;
          refsOk &= StackDecodeWalk.getStackClosure(cur, off + 2) == handler;
        } else if (nm.equals("<atomically>")) {
          atomically = true;
          refsOk &= StackDecodeWalk.getStackClosure(cur, off + 1) == action;
        } else if (nm.equals("<prompt>")) {
          prompt = true;
          refsOk &= StackDecodeWalk.getStackClosure(cur, off + 1) == tag;
        } else if (nm.equals("<underflow>")) {
          underflow = true;
        }
        Fiber res = new Fiber(Abi.DEFAULT_FUEL, 32, true);
        StackDecodeWalk.advanceStackFrameLocation(res, carrier, off);
        if (res.r[0] == carrier) {
          off = res.w[0];
        } else {
          carrier = res.r[0];
          break;
        }
      }
    }
    ck("pos-walk-frames", catchStm && atomically && prompt && underflow,
        catchStm + "/" + atomically + "/" + prompt + "/" + underflow);
    ck("pos-walk-refslots", refsOk, "ref slot identity");
  }

  private static ApStack singlePayload(Object payload) {
    return new ApStack(List.of(new ApStack.FrameSnap(
        ApplyFrame.ref(), new long[0], new Object[] {payload})));
  }

  /** Regression: captured catchSTM parent slot names the STM transaction carrier. */
  private static void apStackStmTxnRegresses() {
    Fiber f = new Fiber(Abi.DEFAULT_FUEL, 128, true);
    int st = ApStackValOps.get(f, singlePayload(new StmTxn(new ArrayList<>())), 1);
    String msg = f.faultMessage();
    ck("reg-apstack-stmtxn-faults", st == Abi.FAULT, st);
    ck("reg-apstack-stmtxn-named", msg != null && msg.contains("STM transaction#"), msg);
  }

  /** Negative: header/negative refusals preserved; cancel of unblocked fiber is a no-op. */
  private static void negatives() {
    Fiber f = new Fiber(Abi.DEFAULT_FUEL, 128, true);
    ApStack ap = singlePayload(new Object());
    ck("neg-header-fault", ApStackValOps.get(f, ap, 0) == Abi.FAULT, f.faultMessage());
    ck("neg-negative-fault", ApStackValOps.get(f, ap, -1) == Abi.FAULT, f.faultMessage());
    ck("neg-oob-fault", ApStackValOps.get(f, ap, 99) == Abi.FAULT, f.faultMessage());
    Fiber idle = new Fiber(Abi.DEFAULT_FUEL, 128, true);
    FiberState before = idle.state;
    StmTxn.cancelWatches(idle);
    ck("neg-cancel-idle-noop", idle.blockedOn == null && idle.state == before,
        idle.blockedOn + "/" + idle.state);
    // Foreign payload still refuses as unclassified (fail closed, no silent accept).
    Fiber f2 = new Fiber(Abi.DEFAULT_FUEL, 128, true);
    ApStackValOps.get(f2, singlePayload(new Object()), 1);
    String msg = f2.faultMessage();
    ck("neg-foreign-unclassified", msg != null && msg.contains("unclassified"), msg);
  }

  public static void main(String[] args) throws Exception {
    groupCancelRegresses();
    tvarCancelPositive();
    stackWalkPositive();
    apStackStmTxnRegresses();
    negatives();
    System.out.println(fails == 0 ? "ALL-OK" : "FAILURES=" + fails);
    if (fails != 0) {
      System.exit(1);
    }
  }
}
