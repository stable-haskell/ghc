// SPDX-License-Identifier: Apache-2.0
package ghcjvm.compiler;

import ghcjvm.compiler.Jstg.Alt;
import ghcjvm.compiler.Jstg.AltType;
import ghcjvm.compiler.Jstg.Bind;
import ghcjvm.compiler.Jstg.BindGroup;
import ghcjvm.compiler.Jstg.Binder;
import ghcjvm.compiler.Jstg.CaseE;
import ghcjvm.compiler.Jstg.Closure;
import ghcjvm.compiler.Jstg.ConE;
import ghcjvm.compiler.Jstg.Constructor;
import ghcjvm.compiler.Jstg.Doc;
import ghcjvm.compiler.Jstg.Expr;
import ghcjvm.compiler.Jstg.External;
import ghcjvm.compiler.Jstg.Ident;
import ghcjvm.compiler.Jstg.Interface;
import ghcjvm.compiler.Jstg.Item;
import ghcjvm.compiler.Jstg.LetE;
import ghcjvm.compiler.Jstg.Lit;
import ghcjvm.compiler.Jstg.LitArg;
import ghcjvm.compiler.Jstg.Op;
import ghcjvm.compiler.Jstg.OpE;
import ghcjvm.compiler.Jstg.Rep;
import ghcjvm.compiler.Jstg.TyConEntry;
import ghcjvm.compiler.Jstg.VarArg;
import ghcjvm.rts.Abi;
import ghcjvm.rts.Capability;
import ghcjvm.rts.Con;
import ghcjvm.rts.Dispatcher;
import ghcjvm.rts.Fiber;
import ghcjvm.rts.Info;
import ghcjvm.rts.Json;
import ghcjvm.rts.Linker;
import ghcjvm.rts.Loader;
import ghcjvm.rts.RtsSwitchPoints;
import ghcjvm.rts.Scheduler;
import ghcjvm.rts.Stm;
import ghcjvm.rts.StmTxn;
import ghcjvm.rts.Stop;
import ghcjvm.rts.TVar;
import java.lang.classfile.ClassFile;
import java.lang.classfile.CodeElement;
import java.lang.classfile.MethodModel;
import java.lang.classfile.instruction.InvokeInstruction;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.ArrayList;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;

/**
 * Wave 33I Gate-1 check: direct {@code b<N>$direct} action invocation in
 * {@code StmFamily} ({@code atomically#} / {@code catchRetry#}) plus lock-free
 * single-capability {@code StmTxn} inline snapshots and commits with safe
 * {@code SP_SINGLE_CAPABILITY} invalidation fallback.
 */
public final class Wave33IStmDirectAndSingleCapCommitCheck {
  private Wave33IStmDirectAndSingleCapCommitCheck() {}

  private static final List<String> FAILURES = new ArrayList<>();
  private static final String UNIT = "u";
  private static final String MOD = "W33IStm";
  private static final List<Rep> INT = List.of(Rep.INT);
  private static final List<Rep> LIFTED = List.of(Rep.LIFTED);
  private static final List<Rep> UNLIFTED = List.of(Rep.UNLIFTED);

  public static int run() {
    FAILURES.clear();
    directAtomicallyAndCatchRetryEmissionAndExec();
    singleCapTransferConflictAndWake();
    midTxnSingleCapInvalidationFallback();
    return FAILURES.size();
  }

  public static void main(String[] args) {
    int n = run();
    if (n != 0) {
      System.out.println("failed: " + FAILURES);
      System.exit(1);
    }
    System.out.println("wave33i-stm-direct-and-single-cap-commit-cases ok");
  }

  private static void check(String name, boolean ok, String detail) {
    System.out.println((ok ? "ok " : "FAIL ") + name + (ok ? "" : ": " + detail));
    if (!ok) {
      FAILURES.add(name);
    }
  }

  // ------------------------------------------------------------ JSTG builders

  private static Ident gid(String unit, String module, String name) {
    Map<String, Object> m = new LinkedHashMap<>();
    m.put("entity", "binding");
    m.put("module", module);
    m.put("name", name);
    m.put("ns", "v");
    m.put("unit", unit);
    return new Ident(Json.render(m), "binding", unit, module, "v", name, null, -1);
  }

  private static Ident gId(String name) {
    return gid(UNIT, MOD, name);
  }

  private static Ident lid(String name) {
    Map<String, Object> m = new LinkedHashMap<>();
    m.put("entity", "binding");
    m.put("name", name);
    m.put("ns", "v");
    return new Ident(Json.render(m), "binding", null, null, "v", name, null, 0);
  }

  private static Ident conIdent(String unit, String module, String name) {
    Map<String, Object> m = new LinkedHashMap<>();
    m.put("entity", "constructor");
    m.put("module", module);
    m.put("name", name);
    m.put("ns", "d");
    m.put("unit", unit);
    return new Ident(Json.render(m), "constructor", unit, module, "d", name, null, -1);
  }

  private static Ident tyconId(String unit, String module, String name) {
    Map<String, Object> m = new LinkedHashMap<>();
    m.put("entity", "tycon");
    m.put("module", module);
    m.put("name", name);
    m.put("ns", "t");
    m.put("unit", unit);
    return new Ident(Json.render(m), "tycon", unit, module, "t", name, null, -1);
  }

  private static Ident voidTok() {
    return gid("ghc-internal", "GHC.Internal.Prim", "void#");
  }

  private static Ident boxCon() {
    return conIdent(UNIT, MOD, "LBox");
  }

  private static Ident boxTy() {
    return tyconId(UNIT, MOD, "LBoxT");
  }

  private static Ident mkSoloCon() {
    return conIdent("ghc-internal", "GHC.Internal.Types", "MkSolo#");
  }

  private static Ident unitTupleCon() {
    return conIdent("ghc-internal", "GHC.Internal.Prim", "(##)");
  }

  private static Binder topBinder(Ident id, List<Rep> reps) {
    return new Binder(id, reps, true);
  }

  private static Binder localBinder(Ident id, List<Rep> reps) {
    return new Binder(id, reps, false);
  }

  private static Binder voidBinder(Ident id) {
    return new Binder(id, List.of(), false);
  }

  private static Lit intLit(long value) {
    return new Lit("number", "int", Long.toString(value), null, null, null, null, null);
  }

  private static Op primop(String name) {
    return new Op("primop", name, null, null, null, null, null);
  }

  private static ConE boxExpr(long v) {
    return new ConE(boxCon(), List.of(new LitArg(intLit(v))), List.of());
  }

  private static Con boxVal(long v) {
    return new Con.W1(Info.constructor("LBox", 1, new byte[] {Abi.REP_INT}), v);
  }

  private static Map<String, Constructor> ctors() {
    Map<String, Constructor> out = new LinkedHashMap<>();
    Constructor box = new Constructor(boxCon(), boxTy(), 1, 1, List.of(Rep.INT), null);
    out.put(box.id().key(), box);
    Constructor solo = new Constructor(mkSoloCon(), boxTy(), 1, 1, List.of(Rep.LIFTED), "tuple");
    out.put(solo.id().key(), solo);
    Constructor unit = new Constructor(unitTupleCon(), boxTy(), 1, 0, List.of(), "tuple");
    out.put(unit.id().key(), unit);
    return out;
  }

  private static Map<String, TyConEntry> tycons() {
    Map<String, TyConEntry> out = new LinkedHashMap<>();
    out.put(boxTy().key(), new TyConEntry(boxTy(), List.of(boxCon()), List.of(1)));
    return out;
  }

  private static Bind fun(Ident id, List<Binder> formals, List<Rep> typeReps, Expr body) {
    return new Bind(topBinder(id, typeReps),
        new Closure("reentrant", "none", List.of(), formals, body, typeReps, false));
  }

  private record Prog(Map<String, byte[]> files, byte[] classBytes) {}

  private static Prog compile(String tag, List<Bind> binds) throws Exception {
    Ident vt = voidTok();
    Map<String, External> externals = Map.of(vt.key(),
        new External(vt, 0, "other", "other", List.of(), false));
    Doc doc = new Doc(UNIT, MOD, List.of(),
        new ArrayList<Item>(List.of(new BindGroup(false, binds))),
        ctors(), tycons(), externals,
        new Interface("eeeeeeeeeeeeeeeeeeeeeeeeeeeeeeee", Map.of()));
    Path dir = Files.createTempDirectory("w33i-" + tag);
    Path path = dir.resolve(MOD + ".jstg.json");
    Files.writeString(path, Writer.write(doc));
    Map<String, byte[]> files = Main.compile(List.of(path));
    byte[] bytes = null;
    String name = null;
    for (Map.Entry<String, byte[]> e : files.entrySet()) {
      if (e.getKey().endsWith(".class") && e.getKey().contains(MOD)) {
        if (bytes == null || e.getValue().length > bytes.length) {
          bytes = e.getValue();
          name = e.getKey();
        }
      }
    }
    String clsName = name.substring(0, name.length() - ".class".length());
    try {
      Loader.check(clsName, clsName, bytes);
      check("w33i[" + tag + "]: Loader.check passes", true, "");
    } catch (Loader.Rejected r) {
      check("w33i[" + tag + "]: Loader.check passes", false, String.valueOf(r));
    }
    return new Prog(files, bytes);
  }

  private static int countDirectInvokes(byte[] bytes) throws Exception {
    int n = 0;
    for (MethodModel m : ClassFile.of().parse(bytes).methods()) {
      if (m.code().isEmpty() || !m.methodName().stringValue().endsWith("$direct")) {
        continue;
      }
      for (CodeElement el : new ArrayList<>(m.code().get().elementList())) {
        if (el instanceof InvokeInstruction inv
            && inv.method().name().stringValue().endsWith("$direct")) {
          n++;
        }
      }
    }
    return n;
  }

  @SuppressWarnings("unchecked")
  private static List<String> noTrace() throws Exception {
    java.lang.reflect.Field f = StmTxn.class.getDeclaredField("NO_TRACE");
    f.setAccessible(true);
    return (List<String>) f.get(null);
  }

  private static int pump(Fiber f) {
    int st = Dispatcher.run(f);
    while (st == Abi.YIELD) {
      st = Dispatcher.run(f);
    }
    return st;
  }

  // ------------------------------------------------------------ Test 1: direct STM emission + exec

  private static void directAtomicallyAndCatchRetryEmissionAndExec() {
    try {
      Ident vt = voidTok();
      Ident tv1 = lid("tv1");
      Ident tv2 = lid("tv2");
      Ident s = lid("s");
      Ident sa = lid("sa");
      Ident sl = lid("sl");
      Ident sr = lid("sr");
      Ident act = lid("act");
      Ident left = lid("left");
      Ident right = lid("right");
      Ident v1 = lid("v1");
      Ident v2 = lid("v2");
      Ident n1 = lid("n1");
      Ident n2 = lid("n2");
      Ident sum = lid("sum");

      // act = \sa -> readTVar# tv1 >>= writeTVar# tv2 (v1+1) >> readTVar# tv2
      Expr writeAndRet = new CaseE(
          new OpE(primop("+#"), List.of(new VarArg(n1), new LitArg(intLit(1))), INT, null),
          localBinder(n2, INT), new AltType("prim", 0, null, Rep.INT),
          List.of(new Alt("default", null, null, List.of(),
              new LetE(false, false,
                  List.of(new Bind(localBinder(sum, LIFTED),
                      new ghcjvm.compiler.Jstg.ConRhs("none", boxCon(),
                          List.of(new VarArg(n2)), List.of()))),
                  new CaseE(
                      new OpE(primop("writeTVar#"),
                          List.of(new VarArg(tv2), new VarArg(sum), new VarArg(vt)),
                          List.of(), null),
                      localBinder(lid("wd"), List.of()), new AltType("multi", 0, null, null),
                      List.of(new Alt("data", unitTupleCon(), null, List.of(),
                          new CaseE(
                              new OpE(primop("readTVar#"),
                                  List.of(new VarArg(tv2), new VarArg(vt)), LIFTED, null),
                              localBinder(lid("rd2"), LIFTED), new AltType("multi", 1, null, null),
                              List.of(new Alt("data", mkSoloCon(), null,
                                  List.of(localBinder(v2, LIFTED)),
                                  new ghcjvm.compiler.Jstg.App(v2, List.of())))))))))));
      Expr unboxV1 = new CaseE(new ghcjvm.compiler.Jstg.App(v1, List.of()),
          localBinder(lid("ub"), LIFTED), new AltType("alg", 0, boxTy(), null),
          List.of(new Alt("data", boxCon(), null, List.of(localBinder(n1, INT)), writeAndRet)));
      Expr actBody = new CaseE(
          new OpE(primop("readTVar#"), List.of(new VarArg(tv1), new VarArg(vt)), LIFTED, null),
          localBinder(lid("rd1"), LIFTED), new AltType("multi", 1, null, null),
          List.of(new Alt("data", mkSoloCon(), null, List.of(localBinder(v1, LIFTED)), unboxV1)));
      Closure actCl = new Closure("reentrant", "none", List.of(tv1, tv2),
          List.of(voidBinder(sa)), actBody, LIFTED, false);
      Expr runAtomBody = new LetE(false, false,
          List.of(new Bind(localBinder(act, LIFTED), actCl)),
          new OpE(primop("atomically#"), List.of(new VarArg(act), new VarArg(vt)), LIFTED, null));

      // catchRetry test: left retries, right returns LBox 99
      Closure leftCl = new Closure("reentrant", "none", List.of(),
          List.of(voidBinder(sl)),
          new OpE(primop("retry#"), List.of(new VarArg(vt)), LIFTED, null), LIFTED, false);
      Closure rightCl = new Closure("reentrant", "none", List.of(),
          List.of(voidBinder(sr)), boxExpr(99), LIFTED, false);
      Closure outerCl = new Closure("reentrant", "none", List.of(),
          List.of(voidBinder(lid("so"))),
          new LetE(false, false, List.of(new Bind(localBinder(left, LIFTED), leftCl)),
              new LetE(false, false, List.of(new Bind(localBinder(right, LIFTED), rightCl)),
                  new OpE(primop("catchRetry#"),
                      List.of(new VarArg(left), new VarArg(right), new VarArg(vt)),
                      LIFTED, null))),
          LIFTED, false);
      Ident outerAct = lid("outerAct");
      Expr runOrElseBody = new LetE(false, false,
          List.of(new Bind(localBinder(outerAct, LIFTED), outerCl)),
          new OpE(primop("atomically#"),
              List.of(new VarArg(outerAct), new VarArg(vt)), LIFTED, null));

      List<Bind> binds = List.of(
          fun(gId("runAtom"),
              List.of(localBinder(tv1, UNLIFTED), localBinder(tv2, UNLIFTED), voidBinder(s)),
              LIFTED, runAtomBody),
          fun(gId("runOrElse"), List.of(voidBinder(lid("s2"))), LIFTED, runOrElseBody));
      Prog prog = compile("directStm", binds);
      check("w33i: atomically#/catchRetry# emit direct worker invokes (>=3)",
          countDirectInvokes(prog.classBytes()) >= 3,
          "direct=" + countDirectInvokes(prog.classBytes()));

      RtsSwitchPoints.resetForTests();
      Linker linker = new Linker(prog.files());
      Info entryAtom = linker.link(MOD, "runAtom", 3,
          List.of("unlifted", "unlifted"), List.of("lifted"));
      Info entryOrElse = linker.link(MOD, "runOrElse", 1, List.of(), List.of("lifted"));

      Scheduler sched = new Scheduler(1);
      Capability cap = sched.caps.get(0);
      TVar t1 = Stm.newTVar(boxVal(41));
      TVar t2 = Stm.newTVar(boxVal(0));
      Fiber f = new Fiber(50_000, 1 << 18, false);
      f.scheduler = sched;
      f.capId = 0;
      f.mountedCap = cap;
      f.pushInfo(Stop.frame(0, 1));
      f.r[0] = t1;
      f.r[1] = t2;
      f.next = entryAtom;
      int st = pump(f);
      check("w33i: direct atomically# commits 42",
          st == Abi.DONE && f.r[0] instanceof Con.W1 w && w.w0 == 42L
              && Stm.readTVarIO(t2) instanceof Con.W1 w2 && w2.w0 == 42L,
          "st=" + st + " r0=" + f.r[0] + " t2=" + Stm.readTVarIO(t2));

      Fiber f2 = new Fiber(50_000, 1 << 18, false);
      f2.scheduler = sched;
      f2.capId = 0;
      f2.mountedCap = cap;
      f2.pushInfo(Stop.frame(0, 1));
      f2.next = entryOrElse;
      int st2 = pump(f2);
      check("w33i: direct catchRetry# falls back to right on retry# and returns 99",
          st2 == Abi.DONE && f2.r[0] instanceof Con.W1 w99 && w99.w0 == 99L,
          "st=" + st2 + " r0=" + f2.r[0]);
    } catch (Throwable t) {
      check("w33i: directAtomicallyAndCatchRetryEmissionAndExec", false, String.valueOf(t));
    }
  }

  // ------------------------------------------------------------ Test 2: single-cap transfer/conflict/wake

  private static void singleCapTransferConflictAndWake() {
    try {
      RtsSwitchPoints.resetForTests();
      Scheduler sched = new Scheduler(1);
      Capability cap = sched.caps.get(0);
      TVar a = Stm.newTVar(100);
      TVar b = Stm.newTVar(200);
      TVar c = Stm.newTVar(300);
      TVar d = Stm.newTVar(400);

      Fiber f1 = new Fiber(50_000, 1 << 16, false);
      f1.scheduler = sched;
      f1.capId = 0;
      f1.mountedCap = cap;

      List<String> nt = noTrace();
      // 1,000 4-TVar commits under single-cap fast path.
      for (int i = 0; i < 1_000; i++) {
        StmTxn txn = StmTxn.acquire(f1, nt);
        int va = (Integer) txn.read(a);
        int vb = (Integer) txn.read(b);
        int vc = (Integer) txn.read(c);
        int vd = (Integer) txn.read(d);
        txn.write(a, va - 1);
        txn.write(b, vb + 1);
        txn.write(c, vc - 1);
        txn.write(d, vd + 1);
        StmTxn.Outcome out = txn.finish(f1, false);
        if (out != StmTxn.Outcome.COMMITTED) {
          throw new AssertionError("expected COMMITTED at i=" + i + ", got " + out);
        }
      }
      check("w33i: 1000 single-cap 4-TVar commits conserve exact balances",
          ((Integer) Stm.readTVarIO(a)) == -900 && ((Integer) Stm.readTVarIO(b)) == 1200
              && ((Integer) Stm.readTVarIO(c)) == -700 && ((Integer) Stm.readTVarIO(d)) == 1400,
          "a=" + Stm.readTVarIO(a) + " b=" + Stm.readTVarIO(b));

      // Interleaved conflict on single capability (cooperative fiber preemption):
      // f1 reads a, f2 commits a, f1 tries to commit -> MUST ABORT!
      Fiber f2 = new Fiber(50_000, 1 << 16, false);
      f2.scheduler = sched;
      f2.capId = 0;
      f2.mountedCap = cap;
      StmTxn t1 = StmTxn.acquire(f1, nt);
      int seen = (Integer) t1.read(a);
      StmTxn t2 = StmTxn.acquire(f2, nt);
      t2.write(a, seen + 77);
      StmTxn.Outcome out2 = t2.finish(f2, false);
      t1.write(b, 999999);
      StmTxn.Outcome out1 = t1.finish(f1, false);
      check("w33i: interleaved cooperative single-cap conflict aborts cleanly without writing b",
          out2 == StmTxn.Outcome.COMMITTED && out1 == StmTxn.Outcome.ABORTED
              && ((Integer) Stm.readTVarIO(a)) == seen + 77
              && ((Integer) Stm.readTVarIO(b)) == 1200,
          "out1=" + out1 + " out2=" + out2 + " b=" + Stm.readTVarIO(b));
    } catch (Throwable t) {
      check("w33i: singleCapTransferConflictAndWake", false, String.valueOf(t));
    }
  }

  // ------------------------------------------------------------ Test 3: mid-txn invalidation

  private static void midTxnSingleCapInvalidationFallback() {
    try {
      RtsSwitchPoints.resetForTests();
      Scheduler sched = new Scheduler(1);
      Capability cap = sched.caps.get(0);
      TVar a = Stm.newTVar(10);
      TVar b = Stm.newTVar(20);
      Fiber f = new Fiber(50_000, 1 << 16, false);
      f.scheduler = sched;
      f.capId = 0;
      f.mountedCap = cap;

      StmTxn txn = StmTxn.acquire(f, noTrace());
      int va = (Integer) txn.read(a);
      // Invalidate SP_SINGLE_CAPABILITY mid-transaction (as if a 2nd cap or bound thread started).
      RtsSwitchPoints.invalidateSingleCapability();
      int vb = (Integer) txn.read(b);
      txn.write(a, va + 5);
      txn.write(b, vb - 5);
      StmTxn.Outcome out = txn.finish(f, false);
      check("w33i: mid-txn SP_SINGLE_CAPABILITY invalidation falls back cleanly and commits",
          out == StmTxn.Outcome.COMMITTED
              && ((Integer) Stm.readTVarIO(a)) == 15
              && ((Integer) Stm.readTVarIO(b)) == 15,
          "out=" + out + " a=" + Stm.readTVarIO(a) + " b=" + Stm.readTVarIO(b));
    } catch (Throwable t) {
      check("w33i: midTxnSingleCapInvalidationFallback", false, String.valueOf(t));
    } finally {
      RtsSwitchPoints.resetForTests();
    }
  }
}
