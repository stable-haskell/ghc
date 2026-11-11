// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import ghcjvm.compiler.Admission;
import ghcjvm.compiler.Jstg.Binder;
import ghcjvm.compiler.Jstg.Closure;
import ghcjvm.compiler.Jstg.Doc;
import ghcjvm.compiler.Jstg.Ident;
import ghcjvm.compiler.Jstg.Interface;
import ghcjvm.compiler.Jstg.Lit;
import ghcjvm.compiler.Jstg.LitE;
import ghcjvm.compiler.Jstg.Rep;
import java.lang.classfile.ClassFile;
import java.lang.classfile.ClassModel;
import java.lang.classfile.CodeBuilder;
import java.lang.classfile.CodeElement;
import java.lang.classfile.MethodModel;
import java.lang.classfile.Opcode;
import java.lang.classfile.instruction.InvokeInstruction;
import java.lang.constant.ClassDesc;
import java.lang.constant.ConstantDescs;
import java.lang.constant.MethodTypeDesc;
import java.lang.reflect.Constructor;
import java.lang.reflect.Field;
import java.lang.reflect.Method;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.ArrayList;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;

/**
 * Wave 6 worktree-3 checks: {@code ThreadId} observe/compare fast paths
 * (PERF-WAVE W6-3 {@code ConcSyncIntrinsic} + {@code ThreadObserveOps}),
 * STM/TVar/MVar commit/retry/armed-resume behavior with the production
 * no-trace guards, and pinned-behavior regression coverage.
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

  /** Attach a linker-style heap descriptor so the charge gate observes heap info. */
  private static void attachHeap(Info info, int ptrs) {
    Addr a = Addr.staticBytes(new byte[8]);
    Addr b = Addr.staticBytes(new byte[8]);
    int[] offs = new int[ptrs];
    for (int i = 0; i < ptrs; i++) {
      offs[i] = 8 * i;
    }
    info.attachHeapInfo(
        new Info.HeapInfo(a, b, Info.constrNativeType(ptrs, 0), info.tag - 1, ptrs, 0, offs));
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
    // A 65-deep indirection chain exceeds the hop bound.
    Object deep = boxedTid(tid, ti);
    for (int i = 0; i < 65; i++) {
      Thunk t = freshThunk();
      t.publish(deep);
      deep = t;
    }
    check("unwrap-deep-null", ThreadObserveOps.unwrapEvaluatedThreadId(deep) == null);
  }

  // ---------------------------------------------------- + listThreadsBoxed

  private static void positiveListThreadsBoxed() {
    Info infoThreadId = threadIdInfo();
    Info infoCons = consInfo();
    attachHeap(infoThreadId, 1);
    attachHeap(infoCons, 2);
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

  private static void listThreadsBoxedUncharged() {
    // Descriptors without heap info still build the exact list, uncharged.
    Info infoThreadId = threadIdInfo();
    Info infoCons = consInfo();
    Object nilCon = new Con.C0(nullaryInfo("[]", 1));
    Scheduler s = scheduler();
    Fiber a = s.newFiber(0);
    s.newFiber(0);
    long before = a.allocCounter.get();
    check("boxed-noheap-true", ThreadObserveOps.listThreadsBoxed(a, infoCons, infoThreadId, nilCon));
    check("boxed-noheap-uncharge", a.allocCounter.get() == before);
    check("boxed-noheap-tail", ((Con.R2) ((Con.R2) a.r[0]).r1).r1 == nilCon);
    // Empty census reuses nilCon itself.
    Scheduler empty = scheduler();
    Fiber lone = empty.newFiber(0);
    // A fresh single-fiber scheduler still lists that fiber; use a detached
    // run with no census by clearing through a fresh scheduler is impossible,
    // so empty means one fiber: assert the singleton shape instead.
    check("boxed-single", ThreadObserveOps.listThreadsBoxed(lone, infoCons, infoThreadId, nilCon));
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
    // A descriptor without semantic tags cannot be measured: fail closed.
    Info legacyCons =
        Info.constructor(TYPES_MODULE + ".(:)", 2, new byte[] {Abi.REP_REF, Abi.REP_REF});
    Info legacyTid = Info.constructor(CONC_MODULE + ".ThreadId", 1, new byte[] {Abi.REP_REF});
    attachHeap(legacyCons, 2);
    attachHeap(legacyTid, 1);
    f.r[0] = "sentinel";
    check(
        "boxed-legacy-false",
        !ThreadObserveOps.listThreadsBoxed(f, legacyCons, legacyTid, nilCon));
    check("boxed-legacy-untouched", "sentinel".equals(f.r[0]));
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
    Stm.atomically(
        g,
        StmTxn.NO_TRACE,
        txn -> {
          int v = (Integer) txn.read(gate);
          if (v == 0) {
            Stm.retry();
          }
        });
    check(
        "stm-notrace-armed",
        g.stmResumeBody != null && g.stmResumeTrace == StmTxn.NO_TRACE);
    Fiber w = s.newFiber(0);
    Stm.atomically(w, StmTxn.NO_TRACE, txn -> txn.write(gate, 1));
    boolean resumed = false;
    for (int i = 0; i < 8 && !resumed; i++) {
      s.caps.get(0).drainInbox();
      s.step();
      resumed = g.blockedOn == null;
    }
    check("stm-notrace-resumed", resumed);
    check("stm-notrace-still-empty", StmTxn.NO_TRACE.size() == 0);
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

  // --------------------------------------------- + concsync emission

  private static final ClassDesc CD_FIBER = ClassDesc.of("ghcjvm.rts.Fiber");
  private static final ClassDesc CD_INFO = ClassDesc.of("ghcjvm.rts.Info");
  private static final ClassDesc CD_INFO_ARR = CD_INFO.arrayType();
  private static final ClassDesc CD_OBJECT_ARR = ConstantDescs.CD_Object.arrayType();
  private static final int FALLBACK_RET = 12345;

  private static final Class<?> CODEGEN_C;
  private static final Class<?> METHOD_C;
  private static final Class<?> LOCALFUNCTIONS_C;
  private static final Constructor<?> CODEGEN_CTOR;
  private static final Constructor<?> METHOD_CTOR;
  private static final Method BIND_M;
  private static final Method EMIT_M;
  private static final Object LOCALFUNCTIONS_NONE;
  private static final Field CONS_F;
  private static final Field STATICS_F;
  private static final Field CLASSNAME_F;

  static {
    try {
      CODEGEN_C = Class.forName("ghcjvm.compiler.Codegen");
      METHOD_C = Class.forName("ghcjvm.compiler.Codegen$Method");
      LOCALFUNCTIONS_C = Class.forName("ghcjvm.compiler.LocalFunctions");
      CODEGEN_CTOR =
          CODEGEN_C.getDeclaredConstructor(Admission.class, Doc.class, Map.class);
      CODEGEN_CTOR.setAccessible(true);
      METHOD_CTOR =
          METHOD_C.getDeclaredConstructor(
              CODEGEN_C, CodeBuilder.class, Map.class, Map.class, LOCALFUNCTIONS_C);
      METHOD_CTOR.setAccessible(true);
      BIND_M = METHOD_C.getDeclaredMethod("bind", Binder.class);
      BIND_M.setAccessible(true);
      Field noneF = LOCALFUNCTIONS_C.getDeclaredField("NONE");
      noneF.setAccessible(true);
      LOCALFUNCTIONS_NONE = noneF.get(null);
      CONS_F = CODEGEN_C.getDeclaredField("cons");
      CONS_F.setAccessible(true);
      STATICS_F = CODEGEN_C.getDeclaredField("statics");
      STATICS_F.setAccessible(true);
      CLASSNAME_F = CODEGEN_C.getDeclaredField("className");
      CLASSNAME_F.setAccessible(true);
      EMIT_M =
          Class.forName("ghcjvm.compiler.ConcSyncIntrinsic")
              .getMethod(
                  "emitFastPathIfApplicable",
                  CODEGEN_C,
                  Ident.class,
                  Closure.class,
                  METHOD_C);
    } catch (ReflectiveOperationException e) {
      throw new ExceptionInInitializerError(e);
    }
  }

  private static String ctorKey(String module, String name) {
    Map<String, Object> id = new LinkedHashMap<>();
    id.put("entity", "constructor");
    id.put("module", module);
    id.put("name", name);
    id.put("ns", "d");
    id.put("unit", CONC_UNIT);
    return Json.render(id);
  }

  private static Ident ctorIdent(String module, String name) {
    return new Ident(ctorKey(module, name), "constructor", CONC_UNIT, module, "d", name, null, -1);
  }

  private static Ident bindKey(String name) {
    Map<String, Object> id = new LinkedHashMap<>();
    id.put("entity", "binding");
    id.put("module", CONC_MODULE);
    id.put("name", name);
    id.put("ns", "v");
    id.put("unit", CONC_UNIT);
    return new Ident(
        Json.render(id), "binding", CONC_UNIT, CONC_MODULE, "v", name, null, -1);
  }

  private static Ident localIdent(String name, int ord) {
    return new Ident("w6-" + name, "value", null, null, "v", name, null, ord);
  }

  private static void putCtor(
      Map<String, ghcjvm.compiler.Jstg.Constructor> ctors,
      String module,
      String name,
      int tag,
      int repArity,
      List<Rep> fieldReps) {
    ctors.put(
        ctorKey(module, name),
        new ghcjvm.compiler.Jstg.Constructor(
            ctorIdent(module, name), ctorIdent(module, name + "#ty"), tag, repArity, fieldReps,
            null));
  }

  /** Synthetic document with exactly the 8 pinned constructors (unit/module-parametric). */
  private static Doc concSyncDoc(String unit, String module, boolean withoutCons) {
    Map<String, ghcjvm.compiler.Jstg.Constructor> ctors = new LinkedHashMap<>();
    putCtor(ctors, CONC_MODULE, "ThreadId", 1, 1, List.of(Rep.UNLIFTED));
    if (!withoutCons) {
      putCtor(ctors, TYPES_MODULE, ":", 2, 2, List.of(Rep.LIFTED, Rep.LIFTED));
    }
    putCtor(ctors, TYPES_MODULE, "[]", 1, 0, List.of());
    putCtor(ctors, TYPES_MODULE, "LT", 1, 0, List.of());
    putCtor(ctors, TYPES_MODULE, "EQ", 2, 0, List.of());
    putCtor(ctors, TYPES_MODULE, "GT", 3, 0, List.of());
    putCtor(ctors, TYPES_MODULE, "False", 1, 0, List.of());
    putCtor(ctors, TYPES_MODULE, "True", 2, 0, List.of());
    return new Doc(
        unit,
        module,
        List.of(),
        List.of(),
        ctors,
        Map.of(),
        Map.of(),
        new Interface("0", Map.of()));
  }

  private static Closure workerClosure(String jstgName, List<List<Rep>> argRepLists) {
    return workerClosureFree(jstgName, argRepLists, List.of());
  }

  private static Closure workerClosureFree(String jstgName, List<List<Rep>> argRepLists,
      List<Ident> free) {
    List<Binder> formals = new ArrayList<>();
    for (int i = 0; i < argRepLists.size(); i++) {
      formals.add(new Binder(localIdent("a" + i, i), argRepLists.get(i), false));
    }
    Lit lit = new Lit("number", "word", "0", null, null, null, null, null);
    return new Closure("reentrant", "none", free, formals, new LitE(lit),
        List.of(Rep.LIFTED), false);
  }

  private static Object newCodegen(Doc doc) {
    try {
      return CODEGEN_CTOR.newInstance(new Admission(Map.of(doc.module(), doc)), doc, Map.of());
    } catch (ReflectiveOperationException e) {
      throw new AssertionError("newCodegen", e);
    }
  }

  private static Object newMethod(Object cg, CodeBuilder cb) {
    try {
      return METHOD_CTOR.newInstance(cg, cb, Map.of(), Map.of(), LOCALFUNCTIONS_NONE);
    } catch (ReflectiveOperationException e) {
      throw new AssertionError("newMethod", e);
    }
  }

  private static void bindFormal(Object m, Binder b) {
    try {
      BIND_M.invoke(m, b);
    } catch (ReflectiveOperationException e) {
      throw new AssertionError("bind " + b.id(), e);
    }
  }

  private static boolean emit(Object cg, Ident fn, Closure cl, Object m) {
    try {
      return (Boolean) EMIT_M.invoke(null, cg, fn, cl, m);
    } catch (ReflectiveOperationException e) {
      throw new AssertionError("emit " + fn.name(), e);
    }
  }

  private static final class Probe {
    final String method;
    final String jstg;
    final Closure closure;
    final boolean expect;

    Probe(String method, String jstg, Closure closure, boolean expect) {
      this.method = method;
      this.jstg = jstg;
      this.closure = closure;
      this.expect = expect;
    }

    Ident fn() {
      return bindKey(jstg);
    }
  }

  private static List<Probe> probes() {
    List<List<Rep>> lifted2 = List.of(List.of(Rep.LIFTED), List.of(Rep.LIFTED));
    List<Probe> out = new ArrayList<>();
    out.add(new Probe("probeListThreads", "listThreads1",
        workerClosure("listThreads1", List.of(List.of())), true));
    out.add(new Probe("probeEq", "$fEqThreadId_$c==",
        workerClosure("$fEqThreadId_$c==", lifted2), true));
    out.add(new Probe("probeNe", "$fEqThreadId_$c/=",
        workerClosure("$fEqThreadId_$c/=", lifted2), true));
    out.add(new Probe("probeCompare", "$fOrdThreadId_$ccompare",
        workerClosure("$fOrdThreadId_$ccompare", lifted2), true));
    out.add(new Probe("probeLt", "$fOrdThreadId_$c<",
        workerClosure("$fOrdThreadId_$c<", lifted2), true));
    out.add(new Probe("probeLe", "$fOrdThreadId_$c<=",
        workerClosure("$fOrdThreadId_$c<=", lifted2), true));
    out.add(new Probe("probeGt", "$fOrdThreadId_$c>",
        workerClosure("$fOrdThreadId_$c>", lifted2), true));
    out.add(new Probe("probeGe", "$fOrdThreadId_$c>=",
        workerClosure("$fOrdThreadId_$c>=", lifted2), true));
    // Negatives: each must refuse without emitting.
    out.add(new Probe("negUnknown", "listThreads2",
        workerClosure("listThreads2", List.of(List.of())), false));
    out.add(new Probe("negFree", "$fEqThreadId_$c==",
        workerClosureFree("$fEqThreadId_$c==", lifted2,
            List.of(localIdent("cap", 9))), false));
    out.add(new Probe("negArity", "$fEqThreadId_$c==",
        workerClosure("$fEqThreadId_$c==", List.of(List.of(Rep.LIFTED))), false));
    out.add(new Probe("negLane", "$fEqThreadId_$c==",
        workerClosure("$fEqThreadId_$c==",
            List.of(List.of(Rep.WORD), List.of(Rep.LIFTED))), false));
    out.add(new Probe("negResult", "$fEqThreadId_$ccompare",
        new Closure("reentrant", "none", List.of(),
            List.of(new Binder(localIdent("a0", 0), List.of(Rep.LIFTED), false),
                new Binder(localIdent("a1", 1), List.of(Rep.LIFTED), false)),
            new LitE(new Lit("number", "word", "0", null, null, null, null, null)),
            List.of(Rep.INT), false), false));
    out.add(new Probe("negVoids", "$fEqThreadId_$c==",
        workerClosure("$fEqThreadId_$c==",
            List.of(List.of(Rep.VOID), List.of(Rep.VOID))), false));
    out.add(new Probe("negListArg", "listThreads1",
        workerClosure("listThreads1", List.of(List.of(Rep.LIFTED))), false));
    return out;
  }

  private static final class Built {
    final Object cg;
    final String internalName;
    final byte[] bytes;
    final Map<String, Boolean> outcomes;

    Built(Object cg, String internalName, byte[] bytes, Map<String, Boolean> outcomes) {
      this.cg = cg;
      this.internalName = internalName;
      this.bytes = bytes;
      this.outcomes = outcomes;
    }
  }

  private static Built buildProbes(Doc doc, List<Probe> probes) {
    Object cg = newCodegen(doc);
    String internalName;
    try {
      internalName = (String) CLASSNAME_F.get(cg);
    } catch (ReflectiveOperationException e) {
      throw new AssertionError("className", e);
    }
    ClassDesc thisClass = ClassDesc.ofInternalName(internalName);
    Map<String, Boolean> outcomes = new LinkedHashMap<>();
    byte[] bytes =
        ClassFile.of()
            .build(
                thisClass,
                clb -> {
                  clb.withFlags(
                      ClassFile.ACC_PUBLIC | ClassFile.ACC_FINAL | ClassFile.ACC_SUPER);
                  clb.withField(
                      "cons", CD_INFO_ARR, ClassFile.ACC_PRIVATE | ClassFile.ACC_FINAL);
                  clb.withField(
                      "statics", CD_OBJECT_ARR, ClassFile.ACC_PRIVATE | ClassFile.ACC_FINAL);
                  clb.withMethodBody(
                      "<init>",
                      MethodTypeDesc.of(
                          ConstantDescs.CD_void, CD_INFO_ARR, CD_OBJECT_ARR),
                      ClassFile.ACC_PUBLIC,
                      cb -> {
                        cb.aload(0);
                        cb.invokespecial(
                            ConstantDescs.CD_Object,
                            "<init>",
                            MethodTypeDesc.of(ConstantDescs.CD_void));
                        cb.aload(0);
                        cb.aload(1);
                        cb.putfield(thisClass, "cons", CD_INFO_ARR);
                        cb.aload(0);
                        cb.aload(2);
                        cb.putfield(thisClass, "statics", CD_OBJECT_ARR);
                        cb.return_();
                      });
                  for (Probe p : probes) {
                    boolean list = p.jstg.equals("listThreads1");
                    MethodTypeDesc desc =
                        list
                            ? MethodTypeDesc.of(ConstantDescs.CD_int, CD_FIBER)
                            : MethodTypeDesc.of(
                                ConstantDescs.CD_int,
                                CD_FIBER,
                                ConstantDescs.CD_Object,
                                ConstantDescs.CD_Object);
                    clb.withMethodBody(p.method, desc, ClassFile.ACC_PUBLIC, cb -> {
                      Object m = newMethod(cg, cb);
                      for (Binder formal : p.closure.args()) {
                        bindFormal(m, formal);
                      }
                      boolean ok = emit(cg, p.fn(), p.closure, m);
                      outcomes.put(p.method, ok);
                      cb.ldc(FALLBACK_RET);
                      cb.ireturn();
                    });
                  }
                });
    return new Built(cg, internalName, bytes, outcomes);
  }

  private static long countInvokes(ClassModel cm, String methodName, String rtsMethod) {
    long n = 0;
    for (MethodModel m : cm.methods()) {
      if (!m.methodName().stringValue().equals(methodName)) {
        continue;
      }
      if (m.code().isEmpty()) {
        continue;
      }
      for (CodeElement el : m.code().get().elementList()) {
        if (el instanceof InvokeInstruction inv
            && inv.opcode() == Opcode.INVOKESTATIC
            && inv.method().owner().asInternalName().equals("ghcjvm/rts/ThreadObserveOps")
            && inv.method().name().stringValue().equals(rtsMethod)) {
          n++;
        }
      }
    }
    return n;
  }

  private static String rtsMethodFor(String probe) {
    return switch (probe) {
      case "probeListThreads" -> "listThreadsBoxed";
      case "probeEq" -> "threadIdEq";
      case "probeNe" -> "threadIdNe";
      case "probeCompare" -> "threadIdCompare";
      case "probeLt" -> "threadIdLt";
      case "probeLe" -> "threadIdLe";
      case "probeGt" -> "threadIdGt";
      case "probeGe" -> "threadIdGe";
      default -> null;
    };
  }

  private static void emissionOutcomes(Built full, List<Probe> probes) {
    for (Probe p : probes) {
      Boolean got = full.outcomes.get(p.method);
      check(
          "emit-" + p.method,
          got != null && got == p.expect,
          "got=" + got + " want=" + p.expect);
    }
  }

  private static void emissionBytecode(Built full, List<Probe> probes) {
    ClassModel cm = ClassFile.of().parse(full.bytes);
    for (Probe p : probes) {
      String rts = rtsMethodFor(p.method);
      if (rts != null) {
        check(
            "bytecode-" + p.method,
            countInvokes(cm, p.method, rts) == 1,
            "expected one invokestatic ThreadObserveOps." + rts);
      } else {
        long total = 0;
        for (MethodModel m : cm.methods()) {
          if (!m.methodName().stringValue().equals(p.method) || m.code().isEmpty()) {
            continue;
          }
          for (CodeElement el : m.code().get().elementList()) {
            if (el instanceof InvokeInstruction inv
                && inv.opcode() == Opcode.INVOKESTATIC
                && inv.method().owner().asInternalName().equals("ghcjvm/rts/ThreadObserveOps")) {
              total++;
            }
          }
        }
        check("bytecode-" + p.method + "-silent", total == 0, "emitted=" + total);
      }
    }
  }

  private static final class DefLoader extends ClassLoader {
    DefLoader() {
      super(Wave6RtsCatchStmPerfCheck.class.getClassLoader());
    }

    Class<?> define(String binaryName, byte[] bytes) {
      return super.defineClass(binaryName, bytes, 0, bytes.length);
    }
  }

  @SuppressWarnings("unchecked")
  private static void executeProbes(Built full) {
    Map<String, Integer> cons;
    Map<String, Integer> statics;
    try {
      cons = (Map<String, Integer>) CONS_F.get(full.cg);
      statics = (Map<String, Integer>) STATICS_F.get(full.cg);
    } catch (ReflectiveOperationException e) {
      throw new AssertionError("tables", e);
    }
    check("emit-cons-registered", cons.size() == 8, "cons=" + cons.keySet());
    check("emit-statics-registered", statics.size() == 6, "statics=" + statics.keySet());
    // Canonical runtime values for every registered slot.
    Info infoTid = threadIdInfo();
    attachHeap(infoTid, 1);
    Info infoCons = consInfo();
    attachHeap(infoCons, 2);
    Info infoNil = nullaryInfo("[]", 1);
    Info infoLt = nullaryInfo("LT", 1);
    Info infoEq = nullaryInfo("EQ", 2);
    Info infoGt = nullaryInfo("GT", 3);
    Info infoFalse = nullaryInfo("False", 1);
    Info infoTrue = nullaryInfo("True", 2);
    Object nilCon = new Con.C0(infoNil);
    Object ltCon = new Con.C0(infoLt);
    Object eqCon = new Con.C0(infoEq);
    Object gtCon = new Con.C0(infoGt);
    Object falseCon = new Con.C0(infoFalse);
    Object trueCon = new Con.C0(infoTrue);
    Map<String, Info> consByKey = Map.of(
        ctorKey(CONC_MODULE, "ThreadId"), infoTid,
        ctorKey(TYPES_MODULE, ":"), infoCons,
        ctorKey(TYPES_MODULE, "[]"), infoNil,
        ctorKey(TYPES_MODULE, "LT"), infoLt,
        ctorKey(TYPES_MODULE, "EQ"), infoEq,
        ctorKey(TYPES_MODULE, "GT"), infoGt,
        ctorKey(TYPES_MODULE, "False"), infoFalse,
        ctorKey(TYPES_MODULE, "True"), infoTrue);
    Map<String, Object> staticsByKey = Map.of(
        ctorKey(TYPES_MODULE, "[]"), nilCon,
        ctorKey(TYPES_MODULE, "LT"), ltCon,
        ctorKey(TYPES_MODULE, "EQ"), eqCon,
        ctorKey(TYPES_MODULE, "GT"), gtCon,
        ctorKey(TYPES_MODULE, "False"), falseCon,
        ctorKey(TYPES_MODULE, "True"), trueCon);
    Info[] consArr = new Info[cons.size()];
    for (Map.Entry<String, Integer> e : cons.entrySet()) {
      consArr[e.getValue()] = consByKey.get(e.getKey());
      check("emit-cons-known-" + e.getKey(), consArr[e.getValue()] != null);
    }
    Object[] staticsArr = new Object[statics.size()];
    for (Map.Entry<String, Integer> e : statics.entrySet()) {
      staticsArr[e.getValue()] = staticsByKey.get(e.getKey());
      check("emit-statics-known-" + e.getKey(), staticsArr[e.getValue()] != null);
    }
    Object inst;
    try {
      Class<?> cls =
          new DefLoader().define(full.internalName.replace('/', '.'), full.bytes);
      java.lang.reflect.Constructor<?> ctor =
          cls.getDeclaredConstructor(Info[].class, Object[].class);
      inst = ctor.newInstance((Object) consArr, (Object) staticsArr);
      // listThreads: spawn-ordered boxed list plus the guest charge.
      Scheduler s = scheduler();
      Fiber f0 = s.newFiber(0);
      Fiber f1 = s.newFiber(0);
      Fiber f2 = s.newFiber(0);
      long before = f0.allocCounter.get();
      Object ret = cls.getMethod("probeListThreads", Fiber.class).invoke(inst, f0);
      check("exec-list-return", Integer.valueOf(Abi.RETURN).equals(ret), "" + ret);
      long wordsPerElem =
          (long) HeapClosureOps.constructorSizeWords(infoCons)
              + (long) HeapClosureOps.constructorSizeWords(infoTid);
      check(
          "exec-list-charge",
          before - f0.allocCounter.get() == 8L * wordsPerElem * 3,
          "delta=" + (before - f0.allocCounter.get()));
      Object cur = f0.r[0];
      Fiber[] want = {f0, f1, f2};
      int i = 0;
      boolean shape = true;
      while (cur instanceof Con.R2 n) {
        shape &= n.info == infoCons;
        if (n.r0 instanceof Con.R1 h
            && h.info == infoTid
            && h.r0 == ThreadId.forFiber(want[i])) {
          i++;
          cur = n.r1;
        } else {
          shape = false;
          break;
        }
      }
      check("exec-list-shape", shape && i == 3 && cur == nilCon);
      // Comparisons through the emitted bytecode.
      Object a = new Con.R1(infoTid, ThreadId.forFiber(f0));
      Object b = new Con.R1(infoTid, ThreadId.forFiber(f1));
      checkBin(cls, inst, f0, "probeEq", a, a, trueCon);
      checkBin(cls, inst, f0, "probeEq", a, b, falseCon);
      checkBin(cls, inst, f0, "probeNe", a, b, trueCon);
      checkBin(cls, inst, f0, "probeCompare", a, b, ltCon);
      checkBin(cls, inst, f0, "probeCompare", b, b, eqCon);
      checkBin(cls, inst, f0, "probeCompare", b, a, gtCon);
      checkBin(cls, inst, f0, "probeLt", a, b, trueCon);
      checkBin(cls, inst, f0, "probeLe", b, b, trueCon);
      checkBin(cls, inst, f0, "probeGt", b, a, trueCon);
      checkBin(cls, inst, f0, "probeGe", b, b, trueCon);
      // Fallback execution: unevaluated arguments refuse into the marker.
      Thunk stuck = freshThunk();
      f0.r[0] = "sentinel";
      Object fb = cls.getMethod("probeEq", Fiber.class, Object.class, Object.class)
          .invoke(inst, f0, stuck, b);
      check("exec-fallback-return", Integer.valueOf(FALLBACK_RET).equals(fb), "" + fb);
      check("exec-fallback-untouched", "sentinel".equals(f0.r[0]));
      check("exec-fallback-unforced", stuck.stateAcquire() == Thunk.UNEVALUATED);
      Fiber detached = new Fiber(Abi.DEFAULT_FUEL, 64, false);
      Object fb2 = cls.getMethod("probeListThreads", Fiber.class).invoke(inst, detached);
      check("exec-fallback-detached", Integer.valueOf(FALLBACK_RET).equals(fb2), "" + fb2);
    } catch (ReflectiveOperationException e) {
      throw new AssertionError("execute", e);
    }
  }

  private static void checkBin(Class<?> cls, Object inst, Fiber f, String probe,
      Object a, Object b, Object want) {
    try {
      f.r[0] = null;
      Object ret = cls.getMethod(probe, Fiber.class, Object.class, Object.class)
          .invoke(inst, f, a, b);
      check("exec-" + probe, Integer.valueOf(Abi.RETURN).equals(ret) && f.r[0] == want,
          "ret=" + ret + " r0=" + f.r[0]);
    } catch (ReflectiveOperationException e) {
      throw new AssertionError("checkBin " + probe, e);
    }
  }

  private static void docVariantRefusals() {
    // A document without the (:) entry must refuse listThreads1 cleanly.
    List<Probe> noCons =
        List.of(new Probe("negNoCons", "listThreads1",
            workerClosure("listThreads1", List.of(List.of())), false));
    Built reduced = buildProbes(concSyncDoc(CONC_UNIT, CONC_MODULE, true), noCons);
    emissionOutcomes(reduced, noCons);
    emissionBytecode(reduced, noCons);
    // A wrong unit or module refuses before touching constructors.
    List<List<Rep>> lifted2 = List.of(List.of(Rep.LIFTED), List.of(Rep.LIFTED));
    List<Probe> baseUnit =
        List.of(new Probe("negUnit", "$fEqThreadId_$c==",
            workerClosure("$fEqThreadId_$c==", lifted2), false));
    Built base = buildProbes(concSyncDoc("base", CONC_MODULE, false), baseUnit);
    emissionOutcomes(base, baseUnit);
    emissionBytecode(base, baseUnit);
    List<Probe> ioModule =
        List.of(new Probe("negModule", "$fEqThreadId_$c==",
            workerClosure("$fEqThreadId_$c==", lifted2), false));
    Built io = buildProbes(concSyncDoc(CONC_UNIT, "GHC.Internal.Conc.IO", false), ioModule);
    emissionOutcomes(io, ioModule);
    emissionBytecode(io, ioModule);
  }

  @SuppressWarnings("unchecked")
  private static void pinnedJstgCrossCheck() {
    Path p = Path.of(".build/boot-archive/docs/GHC.Internal.Conc.Sync.jstg.json");
    if (!Files.isRegularFile(p)) {
      System.out.println("note pinned-jstg-skip: no .build docs; synthetic pins stand");
      return;
    }
    try {
      Object root = Json.parse(Files.readAllBytes(p));
      Map<String, Object> doc = (Map<String, Object>) root;
      Map<String, Object> module = (Map<String, Object>) doc.get("module");
      check("jstg-unit", "ghc-internal".equals(module.get("unit")), "" + module);
      check("jstg-module", CONC_MODULE.equals(module.get("name")), "" + module);
      java.util.Set<String> workers = java.util.Set.of("listThreads1", "$fEqThreadId_$c==",
          "$fEqThreadId_$c/=", "$fOrdThreadId_$ccompare", "$fOrdThreadId_$c<",
          "$fOrdThreadId_$c<=", "$fOrdThreadId_$c>", "$fOrdThreadId_$c>=");
      java.util.Set<String> seen = new java.util.HashSet<>();
      for (Object grp : (List<Object>) doc.get("bindings")) {
        Map<String, Object> g = (Map<String, Object>) grp;
        if (!"bind".equals(g.get("kind"))) {
          continue;
        }
        for (Object b : (List<Object>) g.get("binds")) {
          Map<String, Object> bind = (Map<String, Object>) b;
          Map<String, Object> binder = (Map<String, Object>) bind.get("binder");
          Map<String, Object> id = (Map<String, Object>) binder.get("id");
          String name = (String) id.get("name");
          if (!workers.contains(name)) {
            continue;
          }
          Map<String, Object> rhs = (Map<String, Object>) bind.get("rhs");
          if (rhs == null || !"closure".equals(rhs.get("kind"))) {
            check("jstg-closure-" + name, false, "not a closure");
            continue;
          }
          List<Object> args = (List<Object>) rhs.get("args");
          List<Object> free = (List<Object>) rhs.get("free");
          List<Object> typeReps = (List<Object>) rhs.get("type_reps");
          List<String> argReps = new ArrayList<>();
          for (Object a : args) {
            List<Object> reps = (List<Object>) ((Map<String, Object>) a).get("reps");
            argReps.add(reps.isEmpty() ? "void" : (String) reps.get(0));
          }
          String res = typeReps == null || typeReps.isEmpty()
              ? "none" : (String) typeReps.get(0);
          seen.add(name);
          check("jstg-free-" + name, free.isEmpty(), "free=" + free);
          if (name.equals("listThreads1")) {
            check("jstg-args-listThreads1", argReps.equals(List.of("void")), "" + argReps);
            check("jstg-res-listThreads1", "lifted".equals(res), "" + res);
          } else if (name.equals("$fEqThreadId_$c==")
              || name.equals("$fEqThreadId_$c/=")
              || name.equals("$fOrdThreadId_$ccompare")
              || name.equals("$fOrdThreadId_$c<")
              || name.equals("$fOrdThreadId_$c<=")
              || name.equals("$fOrdThreadId_$c>")
              || name.equals("$fOrdThreadId_$c>=")) {
            check("jstg-args-" + name,
                argReps.equals(List.of("lifted", "lifted")), "" + argReps);
            check("jstg-res-" + name, "lifted".equals(res), "" + res);
          }
        }
      }
      for (String w : workers) {
        check("jstg-present-" + w, seen.contains(w));
      }
    } catch (Exception e) {
      check("pinned-jstg-parse", false, String.valueOf(e));
    }
  }

  // ------------------------------------------------------------------ main

  public static void main(String[] args) {
    positiveUnwrap();
    negativeUnwrap();
    positiveListThreadsBoxed();
    listThreadsBoxedUncharged();
    negativeListThreadsBoxed();
    positiveComparisons();
    negativeComparisons();
    stmCommit();
    stmRetryArmedResume();
    stmNoTraceProduction();
    mvarNoTraceProduction();
    List<Probe> probes = probes();
    Built full = buildProbes(concSyncDoc(CONC_UNIT, CONC_MODULE, false), probes);
    emissionOutcomes(full, probes);
    emissionBytecode(full, probes);
    executeProbes(full);
    docVariantRefusals();
    pinnedJstgCrossCheck();
    System.out.println("wave6rtscatchstmperf-checks " + checks);
    if (!FAILURES.isEmpty()) {
      System.out.println("failed: " + FAILURES);
      System.exit(1);
    }
  }
}
