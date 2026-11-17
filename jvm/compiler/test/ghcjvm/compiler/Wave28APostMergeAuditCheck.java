// SPDX-License-Identifier: Apache-2.0
package ghcjvm.compiler;

import ghcjvm.compiler.Jstg.Alt;
import ghcjvm.compiler.Jstg.AltType;
import ghcjvm.compiler.Jstg.App;
import ghcjvm.compiler.Jstg.Bind;
import ghcjvm.compiler.Jstg.BindGroup;
import ghcjvm.compiler.Jstg.Binder;
import ghcjvm.compiler.Jstg.CaseE;
import ghcjvm.compiler.Jstg.Closure;
import ghcjvm.compiler.Jstg.Constructor;
import ghcjvm.compiler.Jstg.Doc;
import ghcjvm.compiler.Jstg.Expr;
import ghcjvm.compiler.Jstg.Ident;
import ghcjvm.compiler.Jstg.Interface;
import ghcjvm.compiler.Jstg.Item;
import ghcjvm.compiler.Jstg.Lit;
import ghcjvm.compiler.Jstg.LitArg;
import ghcjvm.compiler.Jstg.LitE;
import ghcjvm.compiler.Jstg.Op;
import ghcjvm.compiler.Jstg.OpE;
import ghcjvm.compiler.Jstg.Rep;
import ghcjvm.compiler.Jstg.TyConEntry;
import ghcjvm.compiler.Jstg.VarArg;
import ghcjvm.rts.Abi;
import ghcjvm.rts.Code;
import ghcjvm.rts.Fiber;
import ghcjvm.rts.FiberState;
import ghcjvm.rts.Info;
import ghcjvm.rts.Json;
import ghcjvm.rts.Loader;
import ghcjvm.rts.RtsSwitchPoints;
import ghcjvm.rts.Scheduler;
import ghcjvm.rts.Thunk;
import java.lang.classfile.ClassFile;
import java.lang.classfile.CodeElement;
import java.lang.classfile.MethodModel;
import java.lang.classfile.attribute.CodeAttribute;
import java.lang.classfile.instruction.FieldInstruction;
import java.lang.classfile.instruction.InvokeInstruction;
import java.util.ArrayList;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;
import java.util.concurrent.CountDownLatch;
import java.util.concurrent.TimeUnit;
import java.util.concurrent.atomic.AtomicInteger;

/**
 * Wave 28A post-merge audit reconciliation (TODO.md Wave 28A).
 *
 * <ul>
 *   <li>(a) {@code Scheduler.newRoot} {@code checking} invalidation:
 *       {@code checking=true} invalidates
 *       {@code RtsSwitchPoints.isSingleFiberUnbounded()}, while
 *       {@code checking=false} with one fiber keeps it valid.</li>
 *   <li>(b) Concurrent negative-plant {@code Thunk} race litmus: a
 *       simulated non-CAS plain-store plant double-evaluates, while
 *       production {@code Thunk} LSE {@code compareAndSet} evaluates
 *       100% of thunks at most once under contender threads plus a
 *       concurrent {@code invalidateSingleCapability()} widening.</li>
 *   <li>(c) Monomorphic {@code Con.info}/{@code Info.tag} in
 *       {@code $jvmDirect}: a representative 3-shape ADT function
 *       ({@code C0}/{@code R1}/{@code R2}) emits zero
 *       {@code invokevirtual Con.tag} in {@code $jvmDirect} methods,
 *       with the {@code Con.info}+{@code Info.tag} field loads present
 *       and the hot caller bridge under 200 bytes.</li>
 * </ul>
 */
public final class Wave28APostMergeAuditCheck {
  private Wave28APostMergeAuditCheck() {}

  private static int checks;

  private static void check(String name, boolean ok) {
    checks++;
    if (!ok) {
      throw new AssertionError(name);
    }
  }

  private static void check(String name, boolean ok, String detail) {
    checks++;
    if (!ok) {
      throw new AssertionError(name + ": " + detail);
    }
  }

  public static void main(String[] args) throws Throwable {
    checkingInvalidates();
    checkingPreservesSingleFiber();
    negativePlantDoubleEvaluates();
    productionCasSingleEvaluates();
    jvmDirectMonomorphicTag();
    System.out.println("WAVE28A-OK checks=" + checks);
  }

  // ---------------------------------------------------------- (a) checking

  private static final class NeverCode extends Code {
    @Override
    public int run(int label, Fiber f) {
      return f.fault("entered during wave28a check");
    }

    @Override
    public Info info(int label) {
      return null;
    }
  }

  private static Info rootEntry(String name) {
    return Info.blockWithFormal(new NeverCode(), 0, Abi.FUNCTION, name, 0, 0, 0, 0, 0);
  }

  private static void checkingInvalidates() {
    RtsSwitchPoints.resetForTests();
    Scheduler s = new Scheduler(1);
    Fiber root = s.newRoot(0, 1000, 64, true, rootEntry("w28a-checking-root"), false);
    check("w28a: checking root runnable", root.state == FiberState.RUNNING);
    check("w28a: checking=true invalidates single-fiber-unbounded",
        !RtsSwitchPoints.isSingleFiberUnbounded());
  }

  private static void checkingPreservesSingleFiber() {
    RtsSwitchPoints.resetForTests();
    Scheduler s = new Scheduler(1);
    s.newRoot(0, 1000, 64, false, rootEntry("w28a-nonchecking-root"), false);
    check("w28a: checking=false keeps single-fiber-unbounded",
        RtsSwitchPoints.isSingleFiberUnbounded());
  }

  // ------------------------------------------------- (b) thunk race litmus

  /**
   * Simulated non-CAS plain-store plant: check-then-act without atomics.
   * Contenders race through a gate; a spin between the check and the store
   * widens the lost-update window so the double evaluation is observable.
   */
  private static void negativePlantDoubleEvaluates() throws Throwable {
    int rounds = 300;
    int contenders = 8;
    boolean sawDouble = false;
    for (int round = 0; round < rounds && !sawDouble; round++) {
      boolean[] claimed = {false};
      int[] evals = {0};
      CountDownLatch gate = new CountDownLatch(1);
      CountDownLatch done = new CountDownLatch(contenders);
      for (int i = 0; i < contenders; i++) {
        new Thread(() -> {
          try {
            gate.await(10, TimeUnit.SECONDS);
            // Plain (non-volatile, non-CAS) check ...
            if (!claimed[0]) {
              // ... widened window, then plain store + "evaluate".
              for (int k = 0; k < 200; k++) {
                Thread.onSpinWait();
              }
              claimed[0] = true;
              evals[0]++;
            }
          } catch (Throwable ignored) {
          } finally {
            done.countDown();
          }
        }).start();
      }
      gate.countDown();
      check("w28a: plant round completes", done.await(30, TimeUnit.SECONDS));
      if (evals[0] > 1) {
        sawDouble = true;
      }
    }
    check("w28a: non-CAS plain-store plant double-evaluates (>1 evals observed)", sawDouble);
  }

  private static Info thunkInfo() {
    return Info.thunk(
        new Code() {
          @Override
          public int run(int label, Fiber f) {
            f.r[0] = null;
            return Abi.RETURN;
          }

          @Override
          public Info info(int label) {
            return null;
          }
        },
        0,
        "w28a-thunk");
  }

  /**
   * Production leg: every thunk is raced by several contender threads plus
   * a concurrent {@code invalidateSingleCapability()} widening. Each
   * contender claims via the real LSE {@code compareAndSet} path
   * ({@link Thunk#enter}); exactly one contender wins each thunk and no
   * thunk is ever evaluated twice.
   */
  private static void productionCasSingleEvaluates() throws Throwable {
    RtsSwitchPoints.resetForTests();
    Scheduler sched = new Scheduler(1);
    int thunks = 120;
    int contenders = 4;
    List<Thunk> cells = new ArrayList<>();
    for (int i = 0; i < thunks; i++) {
      cells.add(new Thunk(thunkInfo()));
    }
    AtomicInteger totalWins = new AtomicInteger();
    AtomicInteger faults = new AtomicInteger();
    // Concurrent widener: hammers the single-capability invalidation while
    // contenders race. One-way/idempotent, so repeated calls are free.
    Thread widener = new Thread(() -> {
      for (int i = 0; i < 400; i++) {
        RtsSwitchPoints.invalidateSingleCapability();
        Thread.yield();
      }
    });
    widener.start();
    for (Thunk t : cells) {
      CountDownLatch gate = new CountDownLatch(1);
      CountDownLatch done = new CountDownLatch(contenders);
      AtomicInteger wins = new AtomicInteger();
      for (int i = 0; i < contenders; i++) {
        Fiber ff = new Fiber(Abi.DEFAULT_FUEL, 64, false);
        ff.scheduler = sched;
        new Thread(() -> {
          try {
            gate.await(10, TimeUnit.SECONDS);
            if (!ff.reserve(0, 1)) {
              faults.incrementAndGet();
              return;
            }
            ff.r[0] = t;
            if (t.enter(ff) == Abi.CONTINUE) {
              wins.incrementAndGet();
            }
          } catch (Throwable e) {
            faults.incrementAndGet();
          } finally {
            done.countDown();
          }
        }).start();
      }
      gate.countDown();
      check("w28a: cas race completes", done.await(30, TimeUnit.SECONDS));
      check("w28a: thunk evaluated at most once (wins=" + wins.get() + ")", wins.get() <= 1,
          "thunk double-claimed");
      totalWins.addAndGet(wins.get());
    }
    widener.join(30000);
    check("w28a: no contender faults", faults.get() == 0, "faults=" + faults.get());
    check("w28a: 100% of thunks claimed exactly once", totalWins.get() == thunks,
        "wins=" + totalWins.get() + " thunks=" + thunks);
  }

  // --------------------------------------- (c) monomorphic $jvmDirect tag

  private static final String M = "W28ATri";

  private static Ident gid(String name) {
    Map<String, Object> m = new LinkedHashMap<>();
    m.put("entity", "binding");
    m.put("module", M);
    m.put("name", name);
    m.put("ns", "v");
    m.put("unit", "u");
    return new Ident(Json.render(m), "binding", "u", M, "v", name, null, -1);
  }

  private static Ident lid(String name) {
    Map<String, Object> m = new LinkedHashMap<>();
    m.put("entity", "binding");
    m.put("name", name);
    m.put("ns", "v");
    m.put("ord", 0);
    return new Ident(Json.render(m), "binding", null, null, "v", name, null, 0);
  }

  private static Ident conIdent(String name) {
    Map<String, Object> m = new LinkedHashMap<>();
    m.put("entity", "constructor");
    m.put("module", M);
    m.put("name", name);
    m.put("ns", "d");
    m.put("unit", "u");
    return new Ident(Json.render(m), "constructor", "u", M, "d", name, null, -1);
  }

  private static Ident tyconIdent(String name) {
    Map<String, Object> m = new LinkedHashMap<>();
    m.put("entity", "tycon");
    m.put("module", M);
    m.put("name", name);
    m.put("ns", "t");
    m.put("unit", "u");
    return new Ident(Json.render(m), "tycon", "u", M, "t", name, null, -1);
  }

  private static Binder topBinder(Ident id, List<Rep> reps) {
    return new Binder(id, reps, true);
  }

  private static Binder localBinder(Ident id, List<Rep> reps) {
    return new Binder(id, reps, false);
  }

  private static Lit intLit(String value) {
    return new Lit("number", "int", value, null, null, null, null, null);
  }

  private static Op primop(String name) {
    return new Op("primop", name, null, null, null, null, null);
  }

  private static final List<Rep> INT = List.of(Rep.INT);
  private static final List<Rep> LIFTED = List.of(Rep.LIFTED);

  private static AltType algTycon(Ident tycon) {
    return new AltType("alg", 0, tycon, null);
  }

  private static AltType primInt() {
    return new AltType("prim", 0, null, Rep.INT);
  }

  private static Bind fun(Ident id, List<Binder> formals, List<Rep> typeReps, Expr body) {
    return new Bind(topBinder(id, typeReps),
        new Closure("reentrant", "none", List.of(), formals, body, typeReps, false));
  }

  /**
   * Three-shape ADT: {@code C0} (tag 1, no fields), {@code R1} (tag 2, one
   * lifted field), {@code R2} (tag 3, int + lifted). {@code triSize} cases
   * over all three and recurses through the lifted spine on both
   * non-empty shapes, so the multi-arm {@code CaseE} dispatch in the
   * {@code $jvmDirect} worker probes three distinct {@code Con}
   * subclasses.
   */
  private static Doc triDoc() {
    Ident c0 = conIdent("C0");
    Ident r1 = conIdent("R1");
    Ident r2 = conIdent("R2");
    Ident tri = tyconIdent("Tri");
    Map<String, Constructor> ctors = new LinkedHashMap<>();
    ctors.put(c0.key(), new Constructor(c0, tri, 1, 0, List.of(), null));
    ctors.put(r1.key(), new Constructor(r1, tri, 2, 1, List.of(Rep.LIFTED), null));
    ctors.put(r2.key(),
        new Constructor(r2, tri, 3, 2, List.of(Rep.INT, Rep.LIFTED), null));
    Map<String, TyConEntry> tycons = new LinkedHashMap<>();
    tycons.put(tri.key(), new TyConEntry(tri, List.of(c0, r1, r2), List.of(1, 2, 3)));

    Ident sz = gid("triSize");
    Ident t = lid("t");
    Ident x = lid("x");
    Ident n = lid("n");
    Ident x1 = lid("x1");
    Ident sv = lid("s");
    Ident wild = lid("wild");

    // R2 arm: n +# triSize x1.
    Expr recR2 = new CaseE(new App(sz, List.of(new VarArg(x1))),
        localBinder(sv, INT), primInt(),
        List.of(new Alt("default", null, null, List.of(),
            new OpE(primop("+#"), List.of(new VarArg(n), new VarArg(sv)), INT, null))));
    // R1 arm: triSize x (tail).
    Expr recR1 = new App(sz, List.of(new VarArg(x)));
    Expr body = new CaseE(new App(t, List.of()), localBinder(wild, LIFTED), algTycon(tri),
        List.of(
            new Alt("data", c0, null, List.of(), new LitE(intLit("0"))),
            new Alt("data", r1, null, List.of(localBinder(x, LIFTED)), recR1),
            new Alt("data", r2, null,
                List.of(localBinder(n, INT), localBinder(x1, LIFTED)), recR2)));
    Bind triSize = fun(sz, List.of(localBinder(t, LIFTED)), INT, body);
    // External caller (W24 rule): a purely internal cycle stays unadmitted,
    // so the driver entry below keeps triSize live through the worker.
    Ident run = gid("runTri");
    Ident rt = lid("rt");
    Bind runTri = fun(run, List.of(localBinder(rt, LIFTED)), INT,
        new App(sz, List.of(new VarArg(rt))));
    return new Doc("u", M, List.of(), List.of(new BindGroup(true, List.of(triSize, runTri))),
        ctors, tycons, Map.of(), new Interface("aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa", Map.of()));
  }

  private record Compiled(Codegen cg, byte[] bytes, List<Admission.Verdict> order) {}

  private static Compiled compileDoc(Doc doc) throws Exception {
    Admission admission = new Admission(Map.of(doc.module(), doc));
    Map<String, Admission.Verdict> verdicts = new LinkedHashMap<>();
    for (Item item : doc.bindings()) {
      if (item instanceof BindGroup g) {
        for (Bind b : g.binds()) {
          Admission.Verdict v = admission.admitBind(doc, b);
          if (v.refusal() != null) {
            throw new IllegalStateException(
                "refused " + b.binder().id() + ": " + v.refusal());
          }
          verdicts.put(v.id().key(), v);
        }
      }
    }
    Codegen cg = new Codegen(admission, doc, verdicts);
    return new Compiled(cg, cg.compile(), new ArrayList<>(verdicts.values()));
  }

  private static List<CodeElement> codeOf(MethodModel m) {
    if (m.code().isEmpty()) {
      return List.of();
    }
    return new ArrayList<>(m.code().get().elementList());
  }

  private static void jvmDirectMonomorphicTag() throws Exception {
    Doc doc = triDoc();
    Compiled c = compileDoc(doc);
    try {
      String internal = ClassFile.of().parse(c.bytes()).thisClass().asInternalName();
      Loader.check(internal, internal, c.bytes());
      check("w28a: tri Loader.check", true);
    } catch (Loader.Rejected rej) {
      check("w28a: tri Loader.check", false, String.valueOf(rej));
    }
    List<MethodModel> jvmDirects = new ArrayList<>();
    List<MethodModel> all = new ArrayList<>(ClassFile.of().parse(c.bytes()).methods());
    for (MethodModel m : all) {
      if (m.methodName().stringValue().contains("$jvmDirect")) {
        jvmDirects.add(m);
      }
    }
    check("w28a: $jvmDirect emitted for triSize", !jvmDirects.isEmpty());
    int invokeTag = 0;
    int getInfo = 0;
    int getTag = 0;
    for (MethodModel m : jvmDirects) {
      for (CodeElement el : codeOf(m)) {
        if (el instanceof InvokeInstruction inv
            && inv.method().owner().asInternalName().equals("ghcjvm/rts/Con")
            && inv.method().name().stringValue().equals("tag")) {
          invokeTag++;
        }
        if (el instanceof FieldInstruction fi
            && fi.field().owner().asInternalName().equals("ghcjvm/rts/Con")
            && fi.field().name().stringValue().equals("info")) {
          getInfo++;
        }
        if (el instanceof FieldInstruction fi
            && fi.field().owner().asInternalName().equals("ghcjvm/rts/Info")
            && fi.field().name().stringValue().equals("tag")) {
          getTag++;
        }
      }
    }
    check("w28a: 0 invokevirtual Con.tag in $jvmDirect", invokeTag == 0,
        "found " + invokeTag);
    check("w28a: Con.info field load present", getInfo >= 1, "found " + getInfo);
    check("w28a: Info.tag field load present", getTag >= 1, "found " + getTag);
    // Hot caller bridge: the caller's bridge into the worker's entry. The
    // worker's $direct entry method both speculates into $jvmDirect and
    // carries the full eager fallback, so it is inherently large; the
    // hot path that matters is the CALLER's bridge method routing into
    // that entry (a hot caller must reach the worker through a small
    // bridge, never a re-emitted dispatch). Measure the smallest
    // non-$jvmDirect method invoking a $direct entry that itself enters
    // $jvmDirect, and pin it under 200 bytes.
    java.util.Set<String> jdEntries = new java.util.HashSet<>();
    for (MethodModel m : all) {
      String name = m.methodName().stringValue();
      if (name.contains("$jvmDirect")) {
        continue;
      }
      for (CodeElement el : codeOf(m)) {
        if (el instanceof InvokeInstruction inv
            && inv.method().name().stringValue().contains("$jvmDirect")) {
          jdEntries.add(name);
          break;
        }
      }
    }
    check("w28a: worker $direct entry enters $jvmDirect", !jdEntries.isEmpty());
    int best = Integer.MAX_VALUE;
    String bestName = null;
    for (MethodModel m : all) {
      String name = m.methodName().stringValue();
      if (name.contains("$jvmDirect") || jdEntries.contains(name)) {
        continue;
      }
      boolean callsEntry = false;
      for (CodeElement el : codeOf(m)) {
        if (el instanceof InvokeInstruction inv
            && jdEntries.contains(inv.method().name().stringValue())) {
          callsEntry = true;
          break;
        }
      }
      if (callsEntry && m.code().isPresent() && m.code().get() instanceof CodeAttribute attr) {
        int len = attr.codeLength();
        if (len < best) {
          best = len;
          bestName = name;
        }
      }
    }
    check("w28a: hot caller bridge reaches worker entry", best != Integer.MAX_VALUE);
    check("w28a: hot caller bridge < 200 bytes", best < 200,
        "bridge=" + bestName + "=" + best);
  }
}
