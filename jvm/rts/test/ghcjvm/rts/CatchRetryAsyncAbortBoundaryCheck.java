// SPDX-License-Identifier: Apache-2.0
// Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
package ghcjvm.rts;

import java.util.ArrayList;
import java.util.List;
import java.util.Map;

/**
 * D002 orElse async-abort read-retention boundary.
 *
 * <p>Pinned oracle: native {@code rts/RaiseAsync.c} aborts the nested
 * transaction for both {@code CATCH_STM} and {@code CATCH_RETRY}, and
 * native {@code rts/STM.c} nested-abort merges the child read set into the
 * enclosing transaction while discarding child writes. The production fix
 * under test adds the missing {@link StmCatchOps#abortChild}{@code (outer,
 * f.currentTxn)} call to the {@code CatchRetry} arm of {@link AsyncUnwind},
 * mirroring the existing {@code CATCH_STM} arm. Every case below is
 * discriminating: without that call the retained-read assertions fail
 * (the outer log keeps only its pre-existing entries).
 *
 * <p>Cases drive observable boundary consequences through the real
 * {@link Dispatcher#run}, {@link AsyncUnwind} and {@link CatchRetryFrame#push};
 * the phase-1 case also enters {@link CatchRetryFrame#unwind} — never
 * helper isolation ({@code Stm.orElse}, direct {@code mergeReads} driving)
 * and never source-text inspection. Critical observability point: a later
 * {@code ATOMICALLY} frame would abort and discard the outer log, hiding a
 * missing retention — so every case observes the OUTER transaction object
 * at/after the CatchRetry step with NO {@code AtomicallyFrame} between the
 * {@code orElse} frame and the stopping catch ({@code f.currentTxn} is set
 * manually and the walk stops at a {@link CatchFrame} directly below).
 *
 * <p>Full-D002-OPEN scope note: child-boundary-straddling UPDATE /
 * continuation reconstruction (suspending a partially-evaluated orElse
 * branch across an enclosing thunk-update boundary and resuming it) and
 * compiled-Haskell end-to-end qualification are explicitly out of scope for
 * this fixture; only the runtime-log retention boundary is pinned here.
 *
 * <p>The old abort arm loses the four retained-read discriminators; the
 * corrected arm preserves the parent log and its validation consequences.
 */
public final class CatchRetryAsyncAbortBoundaryCheck {
  private static int passed;
  private static int failed;

  private CatchRetryAsyncAbortBoundaryCheck() {}

  private static void check(String label, boolean ok, Object detail) {
    System.out.println((ok ? "ok " : "FAIL ") + label + (ok ? "" : ": " + detail));
    if (ok) {
      passed++;
    } else {
      failed++;
    }
  }

  private static Fiber fiber() {
    Fiber f = new Fiber(Abi.DEFAULT_FUEL, 1 << 20, false);
    f.pushInfo(Stop.frame(0, 0));
    return f;
  }

  /** Bare catch# handler: records the delivered payload and the live txn. */
  private static final class CatchHandler extends Code {
    final Info self = Info.block(this, 0, Abi.FUNCTION, "orelse-async-catch", 0, 1, 0, 0);
    int runs;
    Object saw;
    StmTxn sawTxn;

    @Override
    public int run(int label, Fiber f) {
      runs++;
      saw = f.r[0];
      sawTxn = f.currentTxn;
      f.r[0] = "handled";
      return Abi.RETURN;
    }

    @Override
    public Info info(int label) {
      return self;
    }
  }

  /** Left branch for P0/U: logs a read plus a write, then takes async. */
  private static final class AsyncLeft extends Code {
    final Info self =
        Info.blockWithFormal(this, 0, Abi.FUNCTION, "orelse-async-left", 0, 0, 1, 0, 0);
    final TVar tvR;
    final TVar tvW;
    final Object payload;
    int runs;
    int depthAtEntry = -1;

    AsyncLeft(TVar tvR, TVar tvW, Object payload) {
      this.tvR = tvR;
      this.tvW = tvW;
      this.payload = payload;
    }

    @Override
    public int run(int label, Fiber f) {
      runs++;
      depthAtEntry = f.stackDepthRefs();
      Stm.readTVar(f, tvR);
      Stm.writeTVar(f, tvW, "left-write");
      f.raised = new HsException(HsException.USER, payload);
      f.deliveringAsync = true;
      return Abi.RAISE;
    }

    @Override
    public Info info(int label) {
      return self;
    }
  }

  /** Right branch that must never run (P0/U): entering it faults the fiber. */
  private static final class RightNever extends Code {
    final Info self =
        Info.blockWithFormal(this, 0, Abi.FUNCTION, "orelse-never-right", 0, 0, 1, 0, 0);
    int runs;

    @Override
    public int run(int label, Fiber f) {
      runs++;
      return f.fault("orElse right entered during phase-0 async abort");
    }

    @Override
    public Info info(int label) {
      return self;
    }
  }

  /** Left branch for P1: reads once, then takes the synchronous retry. */
  private static final class RetryLeft extends Code {
    final Info self =
        Info.blockWithFormal(this, 0, Abi.FUNCTION, "orelse-retry-left", 0, 0, 1, 0, 0);
    final TVar tvR;
    int runs;

    RetryLeft(TVar tvR) {
      this.tvR = tvR;
    }

    @Override
    public int run(int label, Fiber f) {
      runs++;
      Stm.readTVar(f, tvR);
      return Stm.retry(f);
    }

    @Override
    public Info info(int label) {
      return self;
    }
  }

  /** Right branch for P1: logs a read plus a write, then takes async. */
  private static final class AsyncRight extends Code {
    final Info self =
        Info.blockWithFormal(this, 0, Abi.FUNCTION, "orelse-async-right", 0, 0, 1, 0, 0);
    final TVar tvR;
    final TVar tvW;
    final Object payload;
    int runs;

    AsyncRight(TVar tvR, TVar tvW, Object payload) {
      this.tvR = tvR;
      this.tvW = tvW;
      this.payload = payload;
    }

    @Override
    public int run(int label, Fiber f) {
      runs++;
      Stm.readTVar(f, tvR);
      Stm.writeTVar(f, tvW, "right-write");
      f.raised = new HsException(HsException.USER, payload);
      f.deliveringAsync = true;
      return Abi.RAISE;
    }

    @Override
    public Info info(int label) {
      return self;
    }
  }

  /** Inert filler return point used to drive the U-case spill (0W/NR). */
  private static final class Fill extends Code {
    final Info self;
    final int refs;

    Fill(String name, int refs) {
      this.refs = refs;
      this.self = Info.block(this, 0, Abi.RETURN_POINT, name, 0, 0, 0, refs);
    }

    @Override
    public int run(int label, Fiber f) {
      f.popR(); // this Info
      for (int i = 0; i < refs; i++) {
        f.popR();
      }
      return Abi.RETURN;
    }

    @Override
    public Info info(int label) {
      return self;
    }
  }

  private static final Object PAD = new Object();

  private static void pushFill(Fiber f, String name, int refs) {
    Fill c = new Fill(name, refs);
    if (!f.reserve(0, refs + 1)) {
      throw new AssertionError("fill reserve: " + f.faultMessage());
    }
    for (int i = 0; i < refs; i++) {
      f.pushR(PAD);
    }
    f.pushInfo(c.self);
  }

  private static boolean readsContain(StmTxn txn, TVar tv) {
    Map<TVar, TVar.Snapshot> reads = txn.readsSnapshot();
    return reads.containsKey(tv);
  }

  private static boolean writesContain(StmTxn txn, TVar tv) {
    Map<TVar, Object> writes = txn.writesSnapshot();
    return writes.containsKey(tv);
  }

  /** P0: async during left. Outer identity, left-read retention, handler delivery. */
  private static void phase0Abort() {
    List<String> trace = new ArrayList<>();
    TVar tvLeftR = Stm.newTVar("l0", trace);
    TVar tvLeftW = Stm.newTVar("lw0", trace);
    TVar tvParR = Stm.newTVar("p0", trace);
    TVar tvParW = Stm.newTVar("pw0", trace);
    TVar tvOther = Stm.newTVar("q0", trace);
    Object payload = new Object();
    Fiber f = fiber();
    CatchHandler h = new CatchHandler();
    check("p0: catch installed",
        CatchFrame.push(f, h.self, Abi.UNMASKED), f.faultMessage());
    StmTxn outer = new StmTxn(trace);
    outer.read(tvParR);
    outer.write(tvParW, "parent-write");
    f.currentTxn = outer;
    AsyncLeft left = new AsyncLeft(tvLeftR, tvLeftW, payload);
    RightNever right = new RightNever();
    check("p0: orElse pushed", CatchRetryFrame.push(f, left.self, right.self),
        f.faultMessage());
    f.next = left.self;
    int st = Dispatcher.run(f);
    check("p0: run DONE", st == Abi.DONE, "st=" + st + " fault=" + f.faultMessage());
    check("p0: handler ran once", h.runs == 1, "runs=" + h.runs);
    check("p0: exact payload", h.saw == payload, "saw=" + h.saw);
    check("p0: outer identity restored", f.currentTxn == outer && h.sawTxn == outer,
        "current=" + f.currentTxn + " saw=" + h.sawTxn);
    check("p0: left read retained", readsContain(outer, tvLeftR), "reads lost");
    check("p0: left write discarded", !writesContain(outer, tvLeftW), "write leaked");
    check("p0: parent read intact", readsContain(outer, tvParR), "parent read lost");
    check("p0: parent write intact",
        writesContain(outer, tvParW) && readsContain(outer, tvParW), "parent write lost");
    check("p0: untouched tvar absent",
        !readsContain(outer, tvOther) && !writesContain(outer, tvOther), "stray entry");
    check("p0: left ran once", left.runs == 1, "runs=" + left.runs);
    check("p0: right never entered", right.runs == 0, "runs=" + right.runs);
  }

  /** P1: left retried synchronously, then async during right. Both reads kept. */
  private static void phase1Abort() {
    List<String> trace = new ArrayList<>();
    TVar tvLeftR = Stm.newTVar("l0", trace);
    TVar tvRightR = Stm.newTVar("r0", trace);
    TVar tvRightW = Stm.newTVar("rw0", trace);
    TVar tvParW = Stm.newTVar("pw0", trace);
    Object payload = new Object();
    Fiber f = fiber();
    CatchHandler h = new CatchHandler();
    check("p1: catch installed",
        CatchFrame.push(f, h.self, Abi.UNMASKED), f.faultMessage());
    StmTxn outer = new StmTxn(trace);
    outer.write(tvParW, "parent-write");
    f.currentTxn = outer;
    RetryLeft left = new RetryLeft(tvLeftR);
    AsyncRight right = new AsyncRight(tvRightR, tvRightW, payload);
    check("p1: orElse pushed", CatchRetryFrame.push(f, left.self, right.self),
        f.faultMessage());
    f.next = left.self;
    int st = Dispatcher.run(f);
    check("p1: run DONE", st == Abi.DONE, "st=" + st + " fault=" + f.faultMessage());
    check("p1: handler ran once with payload", h.runs == 1 && h.saw == payload,
        "runs=" + h.runs);
    check("p1: outer identity restored", f.currentTxn == outer && h.sawTxn == outer,
        "current=" + f.currentTxn);
    check("p1: left read retained", readsContain(outer, tvLeftR), "left read lost");
    check("p1: right read retained", readsContain(outer, tvRightR), "right read lost");
    check("p1: right write discarded", !writesContain(outer, tvRightW), "write leaked");
    check("p1: parent write intact", writesContain(outer, tvParW), "parent write lost");
    check("p1: left ran exactly once", left.runs == 1, "runs=" + left.runs);
    check("p1: right ran exactly once", right.runs == 1, "runs=" + right.runs);
  }

  /** ST: after a P0-style abort, an interfering top-level write condemns the outer. */
  private static void staleCondemns() {
    List<String> trace = new ArrayList<>();
    TVar tvLeftR = Stm.newTVar("l0", trace);
    TVar tvLeftW = Stm.newTVar("lw0", trace);
    Object payload = new Object();
    Fiber f = fiber();
    CatchHandler h = new CatchHandler();
    check("st: catch installed",
        CatchFrame.push(f, h.self, Abi.UNMASKED), f.faultMessage());
    StmTxn outer = new StmTxn(trace);
    f.currentTxn = outer;
    AsyncLeft left = new AsyncLeft(tvLeftR, tvLeftW, payload);
    RightNever right = new RightNever();
    check("st: orElse pushed", CatchRetryFrame.push(f, left.self, right.self),
        f.faultMessage());
    f.next = left.self;
    int st = Dispatcher.run(f);
    check("st: run DONE", st == Abi.DONE, "st=" + st + " fault=" + f.faultMessage());
    check("st: abort valid before interference", outer.validate(), "already stale");
    TVar.Snapshot before = tvLeftR.snapshot();
    List<TVar.Watch> deferred = new ArrayList<>();
    tvLeftR.commitLock.lock();
    boolean applied;
    try {
      applied = tvLeftR.applyWriteLocked(before.version, "interfered", deferred);
    } finally {
      tvLeftR.commitLock.unlock();
    }
    TVar.wakeDeferred(deferred, trace);
    check("st: interfering write applied", applied, "version=" + before.version);
    check("st: retained read condemns outer", !outer.validate(), "still valid");
  }

  /** U: real reserve spill across the orElse frame; retention and delivery hold. */
  private static void underflowSpill() {
    List<String> trace = new ArrayList<>();
    TVar tvLeftR = Stm.newTVar("l0", trace);
    TVar tvLeftW = Stm.newTVar("lw0", trace);
    TVar tvParR = Stm.newTVar("p0", trace);
    Object payload = new Object();
    Fiber f = fiber();
    CatchHandler h = new CatchHandler();
    check("u: catch installed",
        CatchFrame.push(f, h.self, Abi.UNMASKED), f.faultMessage());
    // Fill the initial segment so CatchRetryFrame.push spills: base rsp is 3
    // (Stop + catch handler + Info); 16x61 + 42 refs lands at 1021, and the
    // push reserve (2W/4R) crosses INITIAL_STACK into a fresh segment.
    for (int i = 0; i < 16; i++) {
      pushFill(f, "u-fill-" + i, 60);
    }
    pushFill(f, "u-fill-tail", 41);
    StmTxn outer = new StmTxn(trace);
    outer.read(tvParR);
    f.currentTxn = outer;
    AsyncLeft left = new AsyncLeft(tvLeftR, tvLeftW, payload);
    RightNever right = new RightNever();
    check("u: orElse pushed", CatchRetryFrame.push(f, left.self, right.self),
        f.faultMessage());
    f.next = left.self;
    int st = Dispatcher.run(f);
    check("u: run DONE", st == Abi.DONE, "st=" + st + " fault=" + f.faultMessage());
    check("u: spill crossed the orElse frame",
        left.depthAtEntry > Abi.INITIAL_STACK, "depth=" + left.depthAtEntry);
    check("u: handler ran once with payload", h.runs == 1 && h.saw == payload,
        "runs=" + h.runs);
    check("u: outer identity restored", f.currentTxn == outer && h.sawTxn == outer,
        "current=" + f.currentTxn);
    check("u: left read retained", readsContain(outer, tvLeftR), "reads lost");
    check("u: left write discarded", !writesContain(outer, tvLeftW), "write leaked");
    check("u: parent read intact", readsContain(outer, tvParR), "parent read lost");
    check("u: right never entered", right.runs == 0, "runs=" + right.runs);
  }

  public static void main(String[] args) {
    phase0Abort();
    phase1Abort();
    staleCondemns();
    underflowSpill();
    System.out.println("catch-retry-async-abort " + passed + "/" + (passed + failed));
    if (failed != 0) {
      System.exit(1);
    }
  }
}
