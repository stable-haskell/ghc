// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.util.ArrayList;
import java.util.List;

/**
 * Wave 6 worktree-3 RTS checks: {@code ThreadId} observe/compare fast paths
 * (PERF-WAVE W6-3 {@code ThreadObserveOps}), STM/TVar/MVar commit/retry/
 * armed-resume behavior with the production no-trace guards, and
 * pinned-behavior regression coverage.
 *
 * <p>RTS-only: this class must compile against {@code jvm/rts/src} plus
 * {@code bcprov} alone (no {@code ghcjvm.compiler} references). The
 * compiler/JSTG/{@code ConcSyncIntrinsic} emission legs live in {@code
 * ghcjvm.compiler.Wave6ConcSyncIntrinsicCheck}.
 *
 * <p>Run: {@code java -Xmx1g -Xverify:all -cp <classes>
 * ghcjvm.rts.Wave6RtsCatchStmPerfCheck}.
 */
public final class Wave6RtsCatchStmPerfCheck {
  private Wave6RtsCatchStmPerfCheck() {}

  private static final List<String> FAILURES = new ArrayList<>();
  private static int checks;

  private static void check(String name, boolean ok, String detail) {
    System.out.println((ok ? "ok " : "FAIL ") + name + (ok ? "" : ": " + detail));
    if (ok) {
      checks++;
    } else {
      FAILURES.add(name);
    }
  }

  private static void check(String name, boolean ok) {
    check(name, ok, "");
  }

  // ------------------------------------------------------- canonical fixtures

  private static final String CONC_UNIT = "ghc-internal";
  private static final String CONC_MODULE = "GHC.Internal.Conc.Sync";
  private static final String TYPES_MODULE = "GHC.Internal.Types";

  private static Info conInfo(String module, String name, int tag, byte[] reps, String[] sem) {
    return Info.constructor(module + "." + name, tag, reps, sem);
  }

  private static Info threadIdInfo() {
    return conInfo(
        CONC_MODULE, "ThreadId", 1, new byte[] {Abi.REP_REF}, new String[] {"unlifted"});
  }

  private static Info consInfo() {
    return conInfo(
        TYPES_MODULE,
        ":",
        2,
        new byte[] {Abi.REP_REF, Abi.REP_REF},
        new String[] {"lifted", "lifted"});
  }

  private static Info nullaryInfo(String name, int tag) {
    return conInfo(TYPES_MODULE, name, tag, new byte[0], new String[0]);
  }

  private static final class ConstBody extends Code {
    final Info self;

    ConstBody(String name) {
      this.self = Info.thunk(this, 0, name);
    }

    @Override
    public int run(int label, Fiber f) {
      return f.fault("const-thunk entered");
    }

    @Override
    public Info info(int label) {
      return self;
    }
  }

  private static Thunk freshThunk() {
    return new Thunk(new ConstBody("w6-thunk").self);
  }

  private static Con.R1 boxedTid(ThreadId tid, Info infoThreadId) {
    return new Con.R1(infoThreadId, tid);
  }

  private static Scheduler scheduler() {
    return new Scheduler(1);
  }

  // ------------------------------------------------------------- + unwrap

  private static void positiveUnwrap() {
    Info ti = threadIdInfo();
    Scheduler s = scheduler();
    Fiber f = s.newFiber(0);
    ThreadId tid = ThreadId.forFiber(f);
    check("unwrap-direct", ThreadObserveOps.unwrapEvaluatedThreadId(boxedTid(tid, ti)) == tid);
    // One and two indirections still resolve.
    Thunk inner = freshThunk();
    inner.publish(boxedTid(tid, ti));
    check("unwrap-indirect-1", ThreadObserveOps.unwrapEvaluatedThreadId(inner) == tid);
    Thunk outer = freshThunk();
    outer.publish(inner);
    check("unwrap-indirect-2", ThreadObserveOps.unwrapEvaluatedThreadId(outer) == tid);
  }

  private static void negativeUnwrap() {
    Info ti = threadIdInfo();
    Scheduler s = scheduler();
    Fiber f = s.newFiber(0);
    ThreadId tid = ThreadId.forFiber(f);
    // Unevaluated and blackholed thunks are never forced.
    Thunk unevaluated = freshThunk();
    check(
        "unwrap-unevaluated-null",
        ThreadObserveOps.unwrapEvaluatedThreadId(unevaluated) == null);
    check(
        "unwrap-unevaluated-unforced",
        unevaluated.stateAcquire() == Thunk.UNEVALUATED);
    Thunk blackhole = freshThunk();
    if (!blackhole.tryClaimForTest()) {
      check("unwrap-blackhole-claim", false, "claim refused");
      return;
    }
    check("unwrap-blackhole-state", blackhole.stateAcquire() == Thunk.BLACKHOLE);
    check(
        "unwrap-blackhole-null", ThreadObserveOps.unwrapEvaluatedThreadId(blackhole) == null);
    check(
        "unwrap-blackhole-unforced", blackhole.stateAcquire() == Thunk.BLACKHOLE);
    // Wrong shapes fail closed.
    check("unwrap-null", ThreadObserveOps.unwrapEvaluatedThreadId(null) == null);
    check("unwrap-plain", ThreadObserveOps.unwrapEvaluatedThreadId("x") == null);
    Info wrongTag = conInfo(CONC_MODULE, "ThreadId", 7, new byte[] {Abi.REP_REF},
        new String[] {"unlifted"});
    check(
        "unwrap-wrong-tag",
        ThreadObserveOps.unwrapEvaluatedThreadId(new Con.R1(wrongTag, tid)) == null);
    Info okTag = conInfo(CONC_MODULE, "ThreadId", 1, new byte[] {Abi.REP_REF},
        new String[] {"unlifted"});
    check(
        "unwrap-wrong-payload",
        ThreadObserveOps.unwrapEvaluatedThreadId(new Con.R1(okTag, "nope")) == null);
    check(
        "unwrap-r2-shape",
        ThreadObserveOps.unwrapEvaluatedThreadId(new Con.R2(ti, tid, tid)) == null);
    // A 65-deep indirection chain exceeds the hop bound. Each link is
    // published while its inner link is still unevaluated: Thunk.publish
    // collapses an already-evaluated (INDIRECTION) payload to WHNF, so
    // publishing outside-in would fold the whole chain to one hop and
    // never exercise the 64-hop bound.
    Thunk[] links = new Thunk[65];
    for (int i = 0; i < links.length; i++) {
      links[i] = freshThunk();
    }
    for (int i = 0; i < links.length - 1; i++) {
      links[i].publish(links[i + 1]);
    }
    links[links.length - 1].publish(boxedTid(tid, ti));
    Object deep = links[0];
    check("unwrap-deep-null", ThreadObserveOps.unwrapEvaluatedThreadId(deep) == null);
  }

  // ---------------------------------------------------- + listThreadsBoxed

  private static void positiveListThreadsBoxed() {
    // Semantic (conWithSemantics-style) descriptors: charged without any
    // linker heap info attached.
    Info infoThreadId = threadIdInfo();
    Info infoCons = consInfo();
    check("boxed-no-heapinfo-cons", infoCons.heapInfo() == null);
    check("boxed-no-heapinfo-tid", infoThreadId.heapInfo() == null);
    Object nilCon = new Con.C0(nullaryInfo("[]", 1));
    Scheduler s = scheduler();
    Fiber a = s.newFiber(0);
    Fiber b = s.newFiber(0);
    Fiber c = s.newFiber(0);
    long before = a.allocCounter.get();
    boolean ok = ThreadObserveOps.listThreadsBoxed(a, infoCons, infoThreadId, nilCon);
    check("boxed-true", ok);
    long wordsPerElem =
        (long) HeapClosureOps.constructorSizeWords(infoCons)
            + (long) HeapClosureOps.constructorSizeWords(infoThreadId);
    check(
        "boxed-charge",
        before - a.allocCounter.get() == 8L * wordsPerElem * 3,
        "delta=" + (before - a.allocCounter.get()));
    Object acc = a.r[0];
    List<ThreadId> ids = new ArrayList<>();
    Object cur = acc;
    while (cur instanceof Con.R2 n) {
      check("boxed-spine-info", n.info == infoCons);
      if (!(n.r0 instanceof Con.R1 h) || h.info != infoThreadId) {
        check("boxed-head-info", false, "head=" + n.r0);
        return;
      }
      if (!(h.r0 instanceof ThreadId tid)) {
        check("boxed-head-tid", false, "payload=" + h.r0);
        return;
      }
      ids.add(tid);
      cur = n.r1;
    }
    check("boxed-tail-nil", cur == nilCon);
    check(
        "boxed-order",
        ids.size() == 3
            && ids.get(0) == ThreadId.forFiber(a)
            && ids.get(1) == ThreadId.forFiber(b)
            && ids.get(2) == ThreadId.forFiber(c));
  }

  private static void listThreadsBoxedSingletonCharged() {
    // A fresh single-fiber scheduler still lists that fiber, charged for the
    // one element even though no heap info is attached.
    Info infoThreadId = threadIdInfo();
    Info infoCons = consInfo();
    Object nilCon = new Con.C0(nullaryInfo("[]", 1));
    Scheduler s = scheduler();
    Fiber lone = s.newFiber(0);
    long before = lone.allocCounter.get();
    check("boxed-single", ThreadObserveOps.listThreadsBoxed(lone, infoCons, infoThreadId, nilCon));
    long wordsPerElem =
        (long) HeapClosureOps.constructorSizeWords(infoCons)
            + (long) HeapClosureOps.constructorSizeWords(infoThreadId);
    check(
        "boxed-single-charge",
        before - lone.allocCounter.get() == 8L * wordsPerElem,
        "delta=" + (before - lone.allocCounter.get()));
    Object only = lone.r[0];
    check(
        "boxed-single-shape",
        only instanceof Con.R2 n
            && n.info == infoCons
            && n.r1 == nilCon
            && n.r0 instanceof Con.R1 h
            && h.r0 == ThreadId.forFiber(lone));
  }

  private static void negativeListThreadsBoxed() {
    Info infoThreadId = threadIdInfo();
    Info infoCons = consInfo();
    Object nilCon = new Con.C0(nullaryInfo("[]", 1));
    Scheduler s = scheduler();
    Fiber f = s.newFiber(0);
    f.r[0] = "sentinel";
    check("boxed-null-fiber", !ThreadObserveOps.listThreadsBoxed(null, infoCons, infoThreadId, nilCon));
    Fiber detached = new Fiber(Abi.DEFAULT_FUEL, 64, false);
    check(
        "boxed-detached",
        !ThreadObserveOps.listThreadsBoxed(detached, infoCons, infoThreadId, nilCon));
    check(
        "boxed-null-cons",
        !ThreadObserveOps.listThreadsBoxed(f, null, infoThreadId, nilCon));
    check(
        "boxed-null-tid",
        !ThreadObserveOps.listThreadsBoxed(f, infoCons, null, nilCon));
    check(
        "boxed-null-nil", !ThreadObserveOps.listThreadsBoxed(f, infoCons, infoThreadId, null));
    check("boxed-untouched", "sentinel".equals(f.r[0]));
    // Descriptors without semantic tags cannot be measured: fail closed with
    // no list write and no charge, even over a non-empty census.
    Info legacyCons =
        Info.constructor(TYPES_MODULE + ".(:)", 2, new byte[] {Abi.REP_REF, Abi.REP_REF});
    Info legacyTid = Info.constructor(CONC_MODULE + ".ThreadId", 1, new byte[] {Abi.REP_REF});
    f.r[0] = "sentinel";
    long before = f.allocCounter.get();
    check(
        "boxed-legacy-false",
        !ThreadObserveOps.listThreadsBoxed(f, legacyCons, legacyTid, nilCon));
    check("boxed-legacy-untouched", "sentinel".equals(f.r[0]));
    check("boxed-legacy-uncharge", f.allocCounter.get() == before);
    // Mixed: one measurable descriptor does not rescue the other.
    f.r[0] = "sentinel";
    before = f.allocCounter.get();
    check(
        "boxed-mixed-false",
        !ThreadObserveOps.listThreadsBoxed(f, infoCons, legacyTid, nilCon));
    check("boxed-mixed-untouched", "sentinel".equals(f.r[0]));
    check("boxed-mixed-uncharge", f.allocCounter.get() == before);
  }

  // ------------------------------------------------------- + comparisons

  private static final class Cmp {
    final Info infoThreadId = threadIdInfo();
    final Object falseCon = new Con.C0(nullaryInfo("False", 1));
    final Object trueCon = new Con.C0(nullaryInfo("True", 2));
    final Object ltCon = new Con.C0(nullaryInfo("LT", 1));
    final Object eqCon = new Con.C0(nullaryInfo("EQ", 2));
    final Object gtCon = new Con.C0(nullaryInfo("GT", 3));
    final Scheduler s = scheduler();
    final Fiber fa = s.newFiber(0);
    final Fiber fb = s.newFiber(0);
    final Fiber runner = s.newFiber(0);
    final Object a = new Con.R1(infoThreadId, ThreadId.forFiber(fa));
    final Object b = new Con.R1(infoThreadId, ThreadId.forFiber(fb));
  }

  private static Object indirect(Object v) {
    Thunk t = freshThunk();
    t.publish(v);
    return t;
  }

  private static void positiveComparisons() {
    Cmp c = new Cmp();
    check("eq-self", ThreadObserveOps.threadIdEq(c.runner, c.a, c.a, c.falseCon, c.trueCon)
        && c.runner.r[0] == c.trueCon);
    check("eq-diff", ThreadObserveOps.threadIdEq(c.runner, c.a, c.b, c.falseCon, c.trueCon)
        && c.runner.r[0] == c.falseCon);
    check("ne-diff", ThreadObserveOps.threadIdNe(c.runner, c.a, c.b, c.falseCon, c.trueCon)
        && c.runner.r[0] == c.trueCon);
    check("ne-self", ThreadObserveOps.threadIdNe(c.runner, c.a, c.a, c.falseCon, c.trueCon)
        && c.runner.r[0] == c.falseCon);
    check("cmp-lt", ThreadObserveOps.threadIdCompare(c.runner, c.a, c.b, c.ltCon, c.eqCon, c.gtCon)
        && c.runner.r[0] == c.ltCon);
    check("cmp-eq", ThreadObserveOps.threadIdCompare(c.runner, c.b, c.b, c.ltCon, c.eqCon, c.gtCon)
        && c.runner.r[0] == c.eqCon);
    check("cmp-gt", ThreadObserveOps.threadIdCompare(c.runner, c.b, c.a, c.ltCon, c.eqCon, c.gtCon)
        && c.runner.r[0] == c.gtCon);
    check("lt", ThreadObserveOps.threadIdLt(c.runner, c.a, c.b, c.falseCon, c.trueCon)
        && c.runner.r[0] == c.trueCon);
    check("le-eq", ThreadObserveOps.threadIdLe(c.runner, c.b, c.b, c.falseCon, c.trueCon)
        && c.runner.r[0] == c.trueCon);
    check("le-lt", ThreadObserveOps.threadIdLe(c.runner, c.a, c.b, c.falseCon, c.trueCon)
        && c.runner.r[0] == c.trueCon);
    check("gt", ThreadObserveOps.threadIdGt(c.runner, c.b, c.a, c.falseCon, c.trueCon)
        && c.runner.r[0] == c.trueCon);
    check("ge-eq", ThreadObserveOps.threadIdGe(c.runner, c.b, c.b, c.falseCon, c.trueCon)
        && c.runner.r[0] == c.trueCon);
    check("gt-false", ThreadObserveOps.threadIdGt(c.runner, c.a, c.b, c.falseCon, c.trueCon)
        && c.runner.r[0] == c.falseCon);
    check("lt-false", ThreadObserveOps.threadIdLt(c.runner, c.b, c.a, c.falseCon, c.trueCon)
        && c.runner.r[0] == c.falseCon);
    // Through one indirection on each side.
    check("eq-indirect", ThreadObserveOps.threadIdEq(c.runner, indirect(c.a), indirect(c.b),
            c.falseCon, c.trueCon)
        && c.runner.r[0] == c.falseCon);
    check("cmp-indirect", ThreadObserveOps.threadIdCompare(c.runner, indirect(c.a),
            indirect(c.b), c.ltCon, c.eqCon, c.gtCon)
        && c.runner.r[0] == c.ltCon);
    check("ge-indirect", ThreadObserveOps.threadIdGe(c.runner, indirect(c.b), indirect(c.a),
            c.falseCon, c.trueCon)
        && c.runner.r[0] == c.trueCon);
  }

  private static void negativeComparisons() {
    Cmp c = new Cmp();
    Thunk unevaluated = freshThunk();
    c.runner.r[0] = "sentinel";
    check("eq-unevaluated", !ThreadObserveOps.threadIdEq(c.runner, unevaluated, c.b,
        c.falseCon, c.trueCon));
    check("eq-unevaluated-untouched", "sentinel".equals(c.runner.r[0]));
    check("eq-unevaluated-unforced", unevaluated.stateAcquire() == Thunk.UNEVALUATED);
    check("cmp-unevaluated", !ThreadObserveOps.threadIdCompare(c.runner, c.a, unevaluated,
        c.ltCon, c.eqCon, c.gtCon));
    check("lt-unevaluated", !ThreadObserveOps.threadIdLt(c.runner, unevaluated, unevaluated,
        c.falseCon, c.trueCon));
    check("le-unevaluated", !ThreadObserveOps.threadIdLe(c.runner, c.a, unevaluated,
        c.falseCon, c.trueCon));
    check("gt-unevaluated", !ThreadObserveOps.threadIdGt(c.runner, unevaluated, c.a,
        c.falseCon, c.trueCon));
    check("ge-unevaluated", !ThreadObserveOps.threadIdGe(c.runner, unevaluated, c.b,
        c.falseCon, c.trueCon));
    check("ne-unevaluated", !ThreadObserveOps.threadIdNe(c.runner, c.a, unevaluated,
        c.falseCon, c.trueCon));
    check("cmp-unevaluated-untouched", "sentinel".equals(c.runner.r[0]));
    Info wrongTag = conInfo(CONC_MODULE, "ThreadId", 7, new byte[] {Abi.REP_REF},
        new String[] {"lifted"});
    Object wrong = new Con.R1(wrongTag, ThreadId.forFiber(c.fa));
    check("eq-wrong-tag", !ThreadObserveOps.threadIdEq(c.runner, wrong, c.a,
        c.falseCon, c.trueCon));
    check("cmp-wrong-tag", !ThreadObserveOps.threadIdCompare(c.runner, wrong, c.b,
        c.ltCon, c.eqCon, c.gtCon));
    check("eq-plain", !ThreadObserveOps.threadIdEq(c.runner, "x", c.a,
        c.falseCon, c.trueCon));
    check("cmp-null", !ThreadObserveOps.threadIdCompare(c.runner, null, c.b,
        c.ltCon, c.eqCon, c.gtCon));
  }

  // ------------------------------------------------- + stm/tvar/mvar

  private static void stmCommit() {
    List<String> t = new ArrayList<>();
    Scheduler s = scheduler();
    Fiber f = s.newFiber(0);
    TVar tv = Stm.newTVar(0, t);
    StmTxn.Outcome out =
        Stm.atomically(
            f,
            t,
            txn -> {
              int v = (Integer) txn.read(tv);
              txn.write(tv, v + 1);
            });
    check("stm-committed", out == StmTxn.Outcome.COMMITTED, "" + out);
    check("stm-value", Integer.valueOf(1).equals(tv.readRaw()), "" + tv.readRaw());
    check("stm-trace-new", t.contains("stm-new"), t.toString());
    check("stm-trace-commit", t.contains("stm-commit"), t.toString());
    check("stm-trace-write", t.contains("stm-write"), t.toString());
    check("stm-disarmed", f.stmResumeBody == null && f.stmResumeTrace == null);
    check("stm-unarmed-resume-null", Stm.resumeIfPending(s.newFiber(0)) == null);
  }

  private static void stmRetryArmedResume() {
    List<String> t = new ArrayList<>();
    Scheduler s = scheduler();
    Fiber f = s.newFiber(0);
    TVar tv = Stm.newTVar(0, t);
    Stm.atomically(
        f,
        t,
        txn -> {
          int v = (Integer) txn.read(tv);
          if (v == 0) {
            Stm.retry();
          }
          txn.write(tv, v + 1);
        });
    // Armed: the body is retained and the trace reference is paired by identity.
    check("stm-armed", f.stmResumeBody != null && f.stmResumeTrace == t, t.toString());
    check("stm-armed-trace", t.contains("stm-resume-armed"), t.toString());
    Fiber w = s.newFiber(0);
    Stm.atomically(w, t, txn -> txn.write(tv, 1));
    check("stm-woke", t.contains("stm-wake"), t.toString());
    boolean resumed = false;
    for (int i = 0; i < 8 && !resumed; i++) {
      s.caps.get(0).drainInbox();
      s.step();
      resumed = t.contains("stm-resume") && Integer.valueOf(2).equals(tv.readRaw());
    }
    check("stm-resumed", resumed, t.toString());
  }

  private static void stmNoTraceProduction() {
    // Production paths log over the shared discarding singleton: identical
    // outcomes, no retained events.
    Scheduler s = scheduler();
    Fiber f = s.newFiber(0);
    TVar pv = Stm.newTVar("p0");
    StmTxn.Outcome out =
        Stm.atomically(f, StmTxn.NO_TRACE, txn -> txn.write(pv, "p1"));
    check("stm-notrace-commit", out == StmTxn.Outcome.COMMITTED, "" + out);
    check("stm-notrace-value", "p1".equals(pv.readRaw()), "" + pv.readRaw());
    check("stm-notrace-empty", StmTxn.NO_TRACE.size() == 0);
    // Retry arms against the same singleton: still non-null (armed), still empty.
    Fiber g = s.newFiber(0);
    TVar gate = Stm.newTVar(0, StmTxn.NO_TRACE);
    TVar result = Stm.newTVar("unresumed", StmTxn.NO_TRACE);
    int[] runs = {0};
    Stm.atomically(
        g,
        StmTxn.NO_TRACE,
        txn -> {
          runs[0]++;
          int v = (Integer) txn.read(gate);
          if (v == 0) {
            Stm.retry();
          }
          txn.write(result, "resumed");
        });
    check(
        "stm-notrace-armed",
        g.stmResumeBody != null && g.stmResumeTrace == StmTxn.NO_TRACE);
    check("stm-notrace-armed-empty", StmTxn.NO_TRACE.size() == 0);
    check("stm-notrace-parked", g.blockedOn != null);
    // While parked, resume refuses without executing the retained callback:
    // a null no-op is not proof of execution, so the run count must hold.
    check("stm-notrace-parked-resume-null", Stm.resumeIfPending(g) == null);
    check("stm-notrace-parked-runs-1", runs[0] == 1, "runs=" + runs[0]);
    check("stm-notrace-parked-armed", g.stmResumeTrace == StmTxn.NO_TRACE);
    // Commit a write on another fiber; the deferred wake requeues g and the
    // scheduler resume re-runs the retained callback to commit.
    Fiber w = s.newFiber(0);
    Stm.atomically(w, StmTxn.NO_TRACE, txn -> txn.write(gate, 1));
    boolean resumed = false;
    for (int i = 0; i < 8 && !resumed; i++) {
      s.caps.get(0).drainInbox();
      s.step();
      resumed = runs[0] == 2;
    }
    check("stm-notrace-resumed", resumed, "runs=" + runs[0]);
    check("stm-notrace-resumed-value", "resumed".equals(result.readRaw()), "" + result.readRaw());
    check("stm-notrace-still-empty", StmTxn.NO_TRACE.size() == 0);
    // The second run committed, so the resume is disarmed: no body, no trace,
    // and a subsequent resume is a null no-op.
    check("stm-notrace-disarmed", g.stmResumeBody == null && g.stmResumeTrace == null);
    check("stm-notrace-resume-null", Stm.resumeIfPending(g) == null);
    // Direct transaction over NO_TRACE commits reads and writes.
    Fiber h = s.newFiber(0);
    StmTxn txn = new StmTxn(StmTxn.NO_TRACE);
    txn.write(pv, "p2");
    check("stm-notrace-direct", txn.finish(h, false) == StmTxn.Outcome.COMMITTED);
    check("stm-notrace-direct-value", "p2".equals(pv.readRaw()));
  }

  private static void mvarNoTraceProduction() {
    Scheduler s = scheduler();
    Fiber f = s.newFiber(0);
    MVar m = new MVar();
    f.r[1] = "payload";
    check("mvar-put-continue", m.put(f) == Abi.CONTINUE);
    Fiber g = s.newFiber(0);
    check("mvar-take-continue", m.take(g) == Abi.CONTINUE);
    check("mvar-take-value", "payload".equals(g.r[0]));
    f.r[1] = "again";
    check("mvar-try-put", m.tryPut(f) == Abi.CONTINUE && f.w[0] == 1L);
    check("mvar-try-take", m.tryTake(g) == Abi.CONTINUE && g.w[0] == 1L);
    check("mvar-try-value", "again".equals(g.r[0]));
    // The observed path still records every event.
    List<String> t = new ArrayList<>();
    MVar traced = new MVar(t);
    Fiber p = s.newFiber(0);
    p.r[1] = "v";
    traced.put(p);
    check("mvar-traced-put", t.contains("mvar-put"), t.toString());
  }

  // ------------------------------------------------------------------ main

  public static void main(String[] args) {
    positiveUnwrap();
    negativeUnwrap();
    positiveListThreadsBoxed();
    listThreadsBoxedSingletonCharged();
    negativeListThreadsBoxed();
    positiveComparisons();
    negativeComparisons();
    stmCommit();
    stmRetryArmedResume();
    stmNoTraceProduction();
    mvarNoTraceProduction();
    System.out.println("wave6rtscatchstmperf-checks " + checks);
    if (!FAILURES.isEmpty()) {
      System.out.println("failed: " + FAILURES);
      System.exit(1);
    }
  }
}
