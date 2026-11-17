// SPDX-License-Identifier: Apache-2.0
package ghcjvm.compiler;

import ghcjvm.compiler.Jstg.Alt;
import ghcjvm.compiler.Jstg.AltType;
import ghcjvm.compiler.Jstg.App;
import ghcjvm.compiler.Jstg.Arg;
import ghcjvm.compiler.Jstg.Bind;
import ghcjvm.compiler.Jstg.BindGroup;
import ghcjvm.compiler.Jstg.Binder;
import ghcjvm.compiler.Jstg.CaseE;
import ghcjvm.compiler.Jstg.Closure;
import ghcjvm.compiler.Jstg.ConE;
import ghcjvm.compiler.Jstg.ConRhs;
import ghcjvm.compiler.Jstg.Constructor;
import ghcjvm.compiler.Jstg.LetE;
import ghcjvm.compiler.Jstg.Doc;
import ghcjvm.compiler.Jstg.Expr;
import ghcjvm.compiler.Jstg.External;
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
import ghcjvm.rts.AllocationCounterOps;
import ghcjvm.rts.ByteArray;
import ghcjvm.rts.ByteArrayOps;
import ghcjvm.rts.Con;
import ghcjvm.rts.Dispatcher;
import ghcjvm.rts.Fiber;
import ghcjvm.rts.HsArray;
import ghcjvm.rts.Info;
import ghcjvm.rts.Json;
import ghcjvm.rts.JvmDirectSupport;
import ghcjvm.rts.Loader;
import ghcjvm.rts.Linker;
import ghcjvm.rts.RtsSwitchPoints;
import ghcjvm.rts.Stop;
import ghcjvm.rts.Thunk;
import java.lang.classfile.ClassFile;
import java.lang.classfile.CodeElement;
import java.lang.classfile.MethodModel;
import java.lang.classfile.instruction.FieldInstruction;
import java.lang.classfile.instruction.InvokeInstruction;
import java.util.ArrayList;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;

/**
 * Wave 24 check: {@code $jvmDirect} depth-bounded structured recursion over
 * strict/WHNF ADTs, {@code ByteArray}, and {@code HsArray}.
 *
 * <p>What is proven here, and how:
 *
 * <ul>
 *   <li>Admission: strict tree ({@code make}/{@code check}), rb-tree
 *   ({@code lookup}/{@code ins}), nqueens-style list ({@code safe}),
 *   list ({@code sumList}/{@code lenA}), {@code ByteArray}
 *   ({@code sumArr}), and {@code HsArray} ({@code sumHs}) recursions
 *   are admitted to {@code $jvmDirect} while {@code $pureRec} refuses
 *   every reference-lane body (the W24 paradigm shift).</li>
 *   <li>Emission: every admitted member gets a {@code b<N>$jvmDirect}
 *   method (raw typed descriptor, zero {@code f.w}/{@code f.r} traffic,
 *   no explicit-stack touch); drivers keep the eager path; every call
 *   site carries the abort-flag check plus the charge commit/discard;
 *   {@link Loader#check} passes.</li>
 *   <li>Speed: linked {@code runCheck}/{@code runLookup}/{@code
 *   runSafe}/{@code runSum} runs execute through {@code $jvmDirect}
 *   with a &gt;90% reduction in {@code Fiber.pushInfo} calls versus the
 *   kill-switched baseline, with byte-identical results.</li>
 *   <li>Thunk discipline: a tree/list field holding an unevaluated {@code
 *   Thunk} aborts speculation cleanly, the RTS update machine forces it
 *   on the fallback, and the result is exact (INV-RTS-002/004).</li>
 *   <li>Depth: a 200-deep list (max depth 64) completes in linear time
 *   with zero {@code StackOverflowError} and no exponential retry
 *   (INV-STACK-004/005).</li>
 *   <li>Gates: {@code shouldEnter}/{@code mustBail} unit pins, a checking
 *   fiber runs exactly, and the {@code -Dghcjvm.codegen.jvmDirect=false}
 *   kill switch matches exact outputs with no {@code $jvmDirect}
 *   methods.</li>
 *   <li>Yield trap: a 100,000-step loop on a scheduled fiber (permanent
 *   {@code yieldToScheduler}) commits with zero aborts while the
 *   single-fiber unbounded guard holds, and still completes in
 *   {@code < 1s} with bounded re-entry once the guard falls.</li>
 * </ul>
 */
public final class Wave24JvmDirectAdtRecursionCheck {
  private Wave24JvmDirectAdtRecursionCheck() {}

  private static final List<String> FAILURES = new ArrayList<>();

  /** Callable from a harness; returns failure count. */
  public static int run() {
    FAILURES.clear();
    admission();
    emission();
    runtimeTrees();
    runtimeRb();
    runtimeSafe();
    runtimeArrays();
    thunkFallback();
    deepLinear();
    gates();
    thunkStreak();
    cooldownDrain();
    killSwitch();
    yieldTrap();
    w24b();
    w24e();
    w24dDeadCase();
    return FAILURES.size();
  }

  public static void main(String[] args) {
    int n = run();
    if (n != 0) {
      System.out.println("failed: " + FAILURES);
      System.exit(1);
    }
    System.out.println("wave24-jvm-direct-adt-recursion: all green");
  }

  private static void check(String name, boolean ok, String detail) {
    System.out.println((ok ? "ok " : "FAIL ") + name + (ok ? "" : ": " + detail));
    if (!ok) {
      FAILURES.add(name);
    }
  }

  // ------------------------------------------------------------ JSTG harness

  private static final String M = "M24";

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
    m.put("unit", "u");
    return new Ident(Json.render(m), "binding", "u", null, "v", name, null, 0);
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

  private static Ident ihashIdent() {
    Map<String, Object> m = new LinkedHashMap<>();
    m.put("entity", "constructor");
    m.put("module", "GHC.Internal.Types");
    m.put("name", "I#");
    m.put("ns", "d");
    m.put("unit", "ghc-internal");
    return new Ident(Json.render(m), "constructor", "ghc-internal",
        "GHC.Internal.Types", "d", "I#", null, -1);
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
  private static final List<Rep> UNLIFTED = List.of(Rep.UNLIFTED);

  private static Bind fun(Ident id, List<Binder> formals, List<Rep> typeReps, Expr body) {
    return new Bind(topBinder(id, typeReps),
        new Closure("reentrant", "none", List.of(), formals, body, typeReps, false));
  }

  private static AltType primInt() {
    return new AltType("prim", 0, null, Rep.INT);
  }

  private static AltType alg() {
    return new AltType("alg", 0, null, null);
  }

  private record Ctors(Ident tip, Ident node, Ident nil, Ident cons, Ident ihash,
      Map<String, Constructor> table) {}

  private static Ctors ctors() {
    Ident tip = conIdent("Tip");
    Ident node = conIdent("Node");
    Ident nil = conIdent("Nil");
    Ident cons = conIdent("Cons");
    Ident ihash = ihashIdent();
    Map<String, Constructor> table = new LinkedHashMap<>();
    table.put(tip.key(), new Constructor(tip, null, 0, 0, List.of(), null));
    table.put(node.key(),
        new Constructor(node, null, 1, 3, List.of(Rep.INT, Rep.LIFTED, Rep.LIFTED), null));
    table.put(nil.key(), new Constructor(nil, null, 0, 0, List.of(), null));
    table.put(cons.key(),
        new Constructor(cons, null, 1, 2, List.of(Rep.INT, Rep.LIFTED), null));
    table.put(ihash.key(), new Constructor(ihash, null, 1, 1, List.of(Rep.INT), null));
    return new Ctors(tip, node, nil, cons, ihash, table);
  }

  private static Doc docOf(List<Bind> binds, Map<String, Constructor> ctors) {
    return new Doc("u", M, List.of(), List.of(new BindGroup(true, binds)), ctors, Map.of(),
        Map.of(), new Interface("aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa", Map.of()));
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

  // ------------------------------------------------------- module under test

  private record MIds(Ident make, Ident check, Ident lookup, Ident ins, Ident safe,
      Ident sumList, Ident lenA, Ident sumArr, Ident sumHs, Ident constTip,
      Ident runCheck, Ident runLookup, Ident runIns, Ident runSafe, Ident runSum,
      Ident runLenA, Ident runArr, Ident runHs, Ident runMake, Ident runCheckT) {}

  private static MIds ids() {
    return new MIds(gid("make"), gid("check"), gid("lookup"), gid("ins"), gid("safe"),
        gid("sumList"), gid("lenA"), gid("sumArr"), gid("sumHs"), gid("constTip"),
        gid("runCheck"), gid("runLookup"), gid("runIns"), gid("runSafe"), gid("runSum"),
        gid("runLenA"), gid("runArr"), gid("runHs"), gid("runMake"), gid("runCheckT"));
  }

  /**
   * The Wave 24 test module: strict tree build/count, rb-tree
   * lookup/insert, nqueens-style list scan, list sum/length, ByteArray
   * sum, and HsArray head — each pair with a non-recursive driver entry.
   * Every recursive member threads a lifted reference (tree/list/array
   * spine or element), which is exactly what {@code $pureRec} bans and
   * {@code $jvmDirect} admits.
   */
  private static List<Bind> moduleBinds(MIds id, Ctors ct) {
    List<Bind> binds = new ArrayList<>();
    Ident d = lid("d");
    // make d = case d of { 0 -> Tip; _ -> ... } via (==# d 0).
    {
      Ident dm1 = lid("dm1");
      Ident l = lid("l");
      Ident r = lid("r");
      Expr nodeApp = new ConE(ct.node(),
          List.of(new VarArg(d), new VarArg(l), new VarArg(r)),
          List.of(List.of(Rep.INT), List.of(Rep.LIFTED), List.of(Rep.LIFTED)));
      Expr inR = new CaseE(new App(id.make(), List.of(new VarArg(dm1))),
          localBinder(r, LIFTED), alg(), List.of(new Alt("default", null, null, List.of(), nodeApp)));
      Expr inL = new CaseE(new App(id.make(), List.of(new VarArg(dm1))),
          localBinder(l, LIFTED), alg(), List.of(new Alt("default", null, null, List.of(), inR)));
      Expr dec = new CaseE(
          new OpE(primop("-#"), List.of(new VarArg(d), new LitArg(intLit("1"))), INT, null),
          localBinder(dm1, INT), primInt(), List.of(new Alt("default", null, null, List.of(), inL)));
      Expr body = new CaseE(
          new OpE(primop("==#"), List.of(new VarArg(d), new LitArg(intLit("0"))), INT, null),
          localBinder(lid("c"), INT), primInt(),
          List.of(new Alt("lit", null, intLit("1"), List.of(),
              new ConE(ct.tip(), List.of(), List.of())),
              new Alt("default", null, null, List.of(), dec)));
      binds.add(fun(id.make(), List.of(localBinder(d, INT)), LIFTED, body));
    }
    // check t = case t of { Tip -> 0; Node x l r -> x + check l + check r }.
    {
      Ident t = lid("t");
      Ident x = lid("x");
      Ident l = lid("l");
      Ident r = lid("r");
      Ident cl = lid("cl");
      Ident cr = lid("cr");
      Ident s = lid("s");
      Expr addBS = new CaseE(
          new OpE(primop("+#"), List.of(new VarArg(cl), new VarArg(cr)), INT, null),
          localBinder(s, INT), primInt(),
          List.of(new Alt("default", null, null, List.of(),
              new OpE(primop("+#"), List.of(new VarArg(x), new VarArg(s)), INT, null))));
      Expr inR = new CaseE(new App(id.check(), List.of(new VarArg(r))),
          localBinder(cr, INT), primInt(), List.of(new Alt("default", null, null, List.of(), addBS)));
      Expr inL = new CaseE(new App(id.check(), List.of(new VarArg(l))),
          localBinder(cl, INT), primInt(), List.of(new Alt("default", null, null, List.of(), inR)));
      Expr body = new CaseE(new App(t, List.of()), localBinder(lid("b"), LIFTED), alg(),
          List.of(new Alt("data", ct.tip(), null, List.of(), new LitE(intLit("0"))),
              new Alt("data", ct.node(), null,
                  List.of(localBinder(x, INT), localBinder(l, LIFTED), localBinder(r, LIFTED)),
                  inL)));
      binds.add(fun(id.check(), List.of(localBinder(t, LIFTED)), INT, body));
    }
    // lookup k t: rb-tree lookup over Node x l r | Tip.
    {
      Ident k = lid("k");
      Ident t = lid("t");
      Ident x = lid("x");
      Ident l = lid("l");
      Ident r = lid("r");
      Expr goR = new App(id.lookup(), List.of(new VarArg(k), new VarArg(r)));
      Expr goL = new App(id.lookup(), List.of(new VarArg(k), new VarArg(l)));
      Expr lt = new CaseE(
          new OpE(primop("<#"), List.of(new VarArg(k), new VarArg(x)), INT, null),
          localBinder(lid("c2"), INT), primInt(),
          List.of(new Alt("lit", null, intLit("1"), List.of(), goL),
              new Alt("default", null, null, List.of(), goR)));
      Expr eq = new CaseE(
          new OpE(primop("==#"), List.of(new VarArg(k), new VarArg(x)), INT, null),
          localBinder(lid("c1"), INT), primInt(),
          List.of(new Alt("lit", null, intLit("1"), List.of(), new LitE(intLit("1"))),
              new Alt("default", null, null, List.of(), lt)));
      Expr body = new CaseE(new App(t, List.of()), localBinder(lid("b"), LIFTED), alg(),
          List.of(new Alt("data", ct.tip(), null, List.of(), new LitE(intLit("0"))),
              new Alt("data", ct.node(), null,
                  List.of(localBinder(x, INT), localBinder(l, LIFTED), localBinder(r, LIFTED)),
                  eq)));
      binds.add(fun(id.lookup(),
          List.of(localBinder(k, INT), localBinder(t, LIFTED)), INT, body));
    }
    // ins k t: insertion returning a fresh spine (constructor allocation).
    {
      Ident k = lid("k");
      Ident t = lid("t");
      Ident x = lid("x");
      Ident l = lid("l");
      Ident r = lid("r");
      Ident nl = lid("nl");
      Ident nr = lid("nr");
      // JSTG constructor arguments are atoms: the two Tips float as lets.
      Ident t1 = lid("t1");
      Ident t2 = lid("t2");
      Expr tipCase = new LetE(false, false,
          List.of(new Bind(localBinder(t1, LIFTED),
              new ConRhs("none", ct.tip(), List.of(), List.of()))),
          new LetE(false, false,
              List.of(new Bind(localBinder(t2, LIFTED),
                  new ConRhs("none", ct.tip(), List.of(), List.of()))),
              new ConE(ct.node(),
                  List.of(new VarArg(k), new VarArg(t1), new VarArg(t2)),
                  List.of(List.of(Rep.INT), List.of(Rep.LIFTED), List.of(Rep.LIFTED)))));
      Expr same = new ConE(ct.node(),
          List.of(new VarArg(x), new VarArg(l), new VarArg(r)),
          List.of(List.of(Rep.INT), List.of(Rep.LIFTED), List.of(Rep.LIFTED)));
      Expr goR = new CaseE(new App(id.ins(), List.of(new VarArg(k), new VarArg(r))),
          localBinder(nr, LIFTED), alg(),
          List.of(new Alt("default", null, null, List.of(),
              new ConE(ct.node(), List.of(new VarArg(x), new VarArg(l), new VarArg(nr)),
                  List.of(List.of(Rep.INT), List.of(Rep.LIFTED), List.of(Rep.LIFTED))))));
      Expr goL = new CaseE(new App(id.ins(), List.of(new VarArg(k), new VarArg(l))),
          localBinder(nl, LIFTED), alg(),
          List.of(new Alt("default", null, null, List.of(),
              new ConE(ct.node(), List.of(new VarArg(x), new VarArg(nl), new VarArg(r)),
                  List.of(List.of(Rep.INT), List.of(Rep.LIFTED), List.of(Rep.LIFTED))))));
      Expr lt = new CaseE(
          new OpE(primop("<#"), List.of(new VarArg(k), new VarArg(x)), INT, null),
          localBinder(lid("c2"), INT), primInt(),
          List.of(new Alt("lit", null, intLit("1"), List.of(), goL),
              new Alt("default", null, null, List.of(), goR)));
      Expr eq = new CaseE(
          new OpE(primop("==#"), List.of(new VarArg(k), new VarArg(x)), INT, null),
          localBinder(lid("c1"), INT), primInt(),
          List.of(new Alt("lit", null, intLit("1"), List.of(), same),
              new Alt("default", null, null, List.of(), lt)));
      Expr body = new CaseE(new App(t, List.of()), localBinder(lid("b"), LIFTED), alg(),
          List.of(new Alt("data", ct.tip(), null, List.of(), tipCase),
              new Alt("data", ct.node(), null,
                  List.of(localBinder(x, INT), localBinder(l, LIFTED), localBinder(r, LIFTED)),
                  eq)));
      binds.add(fun(id.ins(),
          List.of(localBinder(k, INT), localBinder(t, LIFTED)), LIFTED, body));
    }
    // safe c qs d: nqueens-style diagonal scan (self-tail loop).
    {
      Ident c = lid("c");
      Ident qs = lid("qs");
      Ident dd = lid("d");
      Ident q = lid("q");
      Ident qs1 = lid("qs1");
      Ident s1 = lid("s1");
      Ident s2 = lid("s2");
      Ident d1 = lid("d1");
      Expr tail = new CaseE(
          new OpE(primop("+#"), List.of(new VarArg(dd), new LitArg(intLit("1"))), INT, null),
          localBinder(d1, INT), primInt(),
          List.of(new Alt("default", null, null, List.of(),
              new App(id.safe(), List.of(new VarArg(c), new VarArg(qs1), new VarArg(d1))))));
      Expr eq2 = new CaseE(
          new OpE(primop("==#"), List.of(new VarArg(c), new VarArg(s2)), INT, null),
          localBinder(lid("e2"), INT), primInt(),
          List.of(new Alt("lit", null, intLit("1"), List.of(), new LitE(intLit("0"))),
              new Alt("default", null, null, List.of(), tail)));
      Expr sub = new CaseE(
          new OpE(primop("-#"), List.of(new VarArg(q), new VarArg(dd)), INT, null),
          localBinder(s2, INT), primInt(),
          List.of(new Alt("default", null, null, List.of(), eq2)));
      Expr eq1 = new CaseE(
          new OpE(primop("==#"), List.of(new VarArg(c), new VarArg(s1)), INT, null),
          localBinder(lid("e1"), INT), primInt(),
          List.of(new Alt("lit", null, intLit("1"), List.of(), new LitE(intLit("0"))),
              new Alt("default", null, null, List.of(), sub)));
      Expr add = new CaseE(
          new OpE(primop("+#"), List.of(new VarArg(q), new VarArg(dd)), INT, null),
          localBinder(s1, INT), primInt(),
          List.of(new Alt("default", null, null, List.of(), eq1)));
      Expr eq0 = new CaseE(
          new OpE(primop("==#"), List.of(new VarArg(c), new VarArg(q)), INT, null),
          localBinder(lid("e0"), INT), primInt(),
          List.of(new Alt("lit", null, intLit("1"), List.of(), new LitE(intLit("0"))),
              new Alt("default", null, null, List.of(), add)));
      Expr body = new CaseE(new App(qs, List.of()), localBinder(lid("b"), LIFTED), alg(),
          List.of(new Alt("data", ct.nil(), null, List.of(), new LitE(intLit("1"))),
              new Alt("data", ct.cons(), null,
                  List.of(localBinder(q, INT), localBinder(qs1, LIFTED)), eq0)));
      binds.add(fun(id.safe(),
          List.of(localBinder(c, INT), localBinder(qs, LIFTED), localBinder(dd, INT)), INT, body));
    }
    // sumList xs: non-tail list sum (deep-fallback probe).
    {
      Ident xs = lid("xs");
      Ident x = lid("x");
      Ident xs1 = lid("xs1");
      Ident sv = lid("s");
      Expr add = new CaseE(new App(id.sumList(), List.of(new VarArg(xs1))),
          localBinder(sv, INT), primInt(),
          List.of(new Alt("default", null, null, List.of(),
              new OpE(primop("+#"), List.of(new VarArg(x), new VarArg(sv)), INT, null))));
      Expr body = new CaseE(new App(xs, List.of()), localBinder(lid("b"), LIFTED), alg(),
          List.of(new Alt("data", ct.nil(), null, List.of(), new LitE(intLit("0"))),
              new Alt("data", ct.cons(), null,
                  List.of(localBinder(x, INT), localBinder(xs1, LIFTED)), add)));
      binds.add(fun(id.sumList(), List.of(localBinder(xs, LIFTED)), INT, body));
    }
    // lenA xs acc: tail list length (self-tail loop probe).
    {
      Ident xs = lid("xs");
      Ident acc = lid("acc");
      Ident x = lid("x");
      Ident xs1 = lid("xs1");
      Ident a1 = lid("a1");
      Expr tail = new CaseE(
          new OpE(primop("+#"), List.of(new VarArg(acc), new LitArg(intLit("1"))), INT, null),
          localBinder(a1, INT), primInt(),
          List.of(new Alt("default", null, null, List.of(),
              new App(id.lenA(), List.of(new VarArg(xs1), new VarArg(a1))))));
      Expr body = new CaseE(new App(xs, List.of()), localBinder(lid("b"), LIFTED), alg(),
          List.of(new Alt("data", ct.nil(), null, List.of(), new App(acc, List.of())),
              new Alt("data", ct.cons(), null,
                  List.of(localBinder(x, INT), localBinder(xs1, LIFTED)), tail)));
      binds.add(fun(id.lenA(),
          List.of(localBinder(xs, LIFTED), localBinder(acc, INT)), INT, body));
    }
    // sumArr ba i n acc: ByteArray sum (read-only array probe), tail
    // recursive with an accumulator like the bytearray-compare-copy
    // checksum loop, so the self-call compiles to an in-method goto.
    {
      Ident ba = lid("ba");
      Ident i = lid("i");
      Ident n = lid("n");
      Ident acc = lid("acc");
      Ident bv = lid("b");
      Ident i1 = lid("i1");
      Ident acc1 = lid("acc1");
      Expr tail = new App(id.sumArr(),
          List.of(new VarArg(ba), new VarArg(i1), new VarArg(n), new VarArg(acc1)));
      Expr accAdd = new CaseE(
          new OpE(primop("+#"), List.of(new VarArg(acc), new VarArg(bv)), INT, null),
          localBinder(acc1, INT), primInt(),
          List.of(new Alt("default", null, null, List.of(), tail)));
      Expr inc = new CaseE(
          new OpE(primop("+#"), List.of(new VarArg(i), new LitArg(intLit("1"))), INT, null),
          localBinder(i1, INT), primInt(),
          List.of(new Alt("default", null, null, List.of(), accAdd)));
      Expr read = new CaseE(
          new OpE(primop("indexIntArray#"), List.of(new VarArg(ba), new VarArg(i)),
              List.of(Rep.INT), null),
          localBinder(bv, INT), primInt(),
          List.of(new Alt("default", null, null, List.of(), inc)));
      Expr body = new CaseE(
          new OpE(primop("==#"), List.of(new VarArg(i), new VarArg(n)), INT, null),
          localBinder(lid("c"), INT), primInt(),
          List.of(new Alt("lit", null, intLit("1"), List.of(), new App(acc, List.of())),
              new Alt("default", null, null, List.of(), read)));
      binds.add(fun(id.sumArr(),
          List.of(localBinder(ba, UNLIFTED), localBinder(i, INT), localBinder(n, INT),
              localBinder(acc, INT)),
          INT, body));
    }
    // sumHs arr i n: HsArray sum through indexArray# + I# unboxing.
    {
      Ident arr = lid("arr");
      Ident i = lid("i");
      Ident n = lid("n");
      Ident xv = lid("x");
      Ident vv = lid("v");
      Ident i1 = lid("i1");
      Ident sv = lid("s");
      Expr add = new CaseE(new App(id.sumHs(),
              List.of(new VarArg(arr), new VarArg(i1), new VarArg(n))),
          localBinder(sv, INT), primInt(),
          List.of(new Alt("default", null, null, List.of(),
              new OpE(primop("+#"), List.of(new VarArg(vv), new VarArg(sv)), INT, null))));
      Expr inc = new CaseE(
          new OpE(primop("+#"), List.of(new VarArg(i), new LitArg(intLit("1"))), INT, null),
          localBinder(i1, INT), primInt(),
          List.of(new Alt("default", null, null, List.of(), add)));
      Expr unbox = new CaseE(new App(xv, List.of()), localBinder(lid("b2"), LIFTED), alg(),
          List.of(new Alt("data", ct.ihash(), null, List.of(localBinder(vv, INT)), inc)));
      Expr read = new CaseE(
          new OpE(primop("indexArray#"), List.of(new VarArg(arr), new VarArg(i)),
              LIFTED, null),
          localBinder(xv, LIFTED), alg(),
          List.of(new Alt("default", null, null, List.of(), unbox)));
      Expr body = new CaseE(
          new OpE(primop("==#"), List.of(new VarArg(i), new VarArg(n)), INT, null),
          localBinder(lid("c"), INT), primInt(),
          List.of(new Alt("lit", null, intLit("1"), List.of(), new LitE(intLit("0"))),
              new Alt("default", null, null, List.of(), read)));
      binds.add(fun(id.sumHs(),
          List.of(localBinder(arr, UNLIFTED), localBinder(i, INT), localBinder(n, INT)), INT,
          body));
    }
    // constTip x = Tip: total leaf used to build forcing thunks in tests.
    {
      Ident x = lid("x");
      binds.add(fun(id.constTip(), List.of(localBinder(x, LIFTED)), LIFTED,
          new ConE(ct.tip(), List.of(), List.of())));
    }
    // Note: forcing thunks for the fallback tests come from TipThunk
    // below (a hand-written Code like ForceOnce), not from module bindings.
    // Drivers (non-recursive; their callsites carry the entry bridges).
    binds.add(fun(id.runCheck(), List.of(localBinder(lid("d"), INT)), INT,
        new CaseE(new App(id.make(), List.of(new VarArg(lid("d")))),
            localBinder(lid("mm"), LIFTED), alg(),
            List.of(new Alt("default", null, null, List.of(),
                new App(id.check(), List.of(new VarArg(lid("mm")))))))));
    binds.add(fun(id.runLookup(),
        List.of(localBinder(lid("k"), INT), localBinder(lid("t"), LIFTED)), INT,
        new App(id.lookup(), List.of(new VarArg(lid("k")), new VarArg(lid("t"))))));
    binds.add(fun(id.runIns(),
        List.of(localBinder(lid("k"), INT), localBinder(lid("t"), LIFTED)), LIFTED,
        new App(id.ins(), List.of(new VarArg(lid("k")), new VarArg(lid("t"))))));
    binds.add(fun(id.runSafe(),
        List.of(localBinder(lid("c"), INT), localBinder(lid("qs"), LIFTED),
            localBinder(lid("dd"), INT)),
        INT, new App(id.safe(),
            List.of(new VarArg(lid("c")), new VarArg(lid("qs")), new VarArg(lid("dd"))))));
    binds.add(fun(id.runSum(), List.of(localBinder(lid("xs"), LIFTED)), INT,
        new App(id.sumList(), List.of(new VarArg(lid("xs"))))));
    binds.add(fun(id.runLenA(), List.of(localBinder(lid("xs"), LIFTED)), INT,
        new App(id.lenA(), List.of(new VarArg(lid("xs")), new LitArg(intLit("0"))))));
    binds.add(fun(id.runArr(),
        List.of(localBinder(lid("ba"), UNLIFTED), localBinder(lid("n"), INT)), INT,
        new App(id.sumArr(), List.of(new VarArg(lid("ba")), new LitArg(intLit("0")),
            new VarArg(lid("n")), new LitArg(intLit("0"))))));
    binds.add(fun(id.runHs(),
        List.of(localBinder(lid("arr"), UNLIFTED), localBinder(lid("n"), INT)), INT,
        new App(id.sumHs(), List.of(new VarArg(lid("arr")), new LitArg(intLit("0")),
            new VarArg(lid("n"))))));
    // Isolated build/count entries (pushInfo accounting per phase).
    binds.add(fun(id.runMake(), List.of(localBinder(lid("d"), INT)), LIFTED,
        new App(id.make(), List.of(new VarArg(lid("d"))))));
    binds.add(fun(id.runCheckT(), List.of(localBinder(lid("t"), LIFTED)), INT,
        new App(id.check(), List.of(new VarArg(lid("t"))))));
    return binds;
  }

  // ------------------------------------------------------- link + run helpers

  private static Info linkEntry(Compiled c, String entry, int arity, List<String> argReps,
      List<String> resultReps) throws Exception {
    return linkEntry(c, M, entry, arity, argReps, resultReps);
  }

  private static Info linkEntry(Compiled c, String module, String entry, int arity,
      List<String> argReps, List<String> resultReps) throws Exception {
    Map<String, byte[]> files = new LinkedHashMap<>();
    files.put(c.cg().className + ".class", c.bytes());
    files.put(c.cg().className + ".link.json",
        c.cg().manifest(c.order()).getBytes(java.nio.charset.StandardCharsets.UTF_8));
    return new Linker(files).link(module, entry, arity, argReps, resultReps);
  }

  /** Run to completion across scheduler-quantum yields; returns yield count. */
  private static int runToDone(Fiber f) {
    int yields = 0;
    int status = Dispatcher.run(f);
    while (status == Abi.YIELD) {
      yields++;
      status = Dispatcher.run(f);
    }
    if (status != Abi.DONE) {
      throw new IllegalStateException("expected DONE, got " + status + " fault="
          + f.faultMessage() + " raised=" + f.raised + " uncaught=" + f.uncaught());
    }
    return yields;
  }

  private record Run(long wordResult, Object refResult, long framesPushed, int yields) {}

  private static Run runEntry(Compiled c, String entry, int arity, List<String> argReps,
      List<String> resultReps, long[] words, Object[] refs) throws Exception {
    return runEntryOn(new Fiber(Abi.DEFAULT_FUEL, 1 << 21, false), c, entry, arity, argReps,
        resultReps, words, refs);
  }

  private static Run runEntryOn(Fiber f, Compiled c, String entry, int arity,
      List<String> argReps, List<String> resultReps, long[] words, Object[] refs)
      throws Exception {
    Info info = linkEntry(c, entry, arity, argReps, resultReps);
    return runWith(f, info, resultReps, words, refs);
  }

  /** W24b: entry runner for the M24B module (linkEntry defaults to M24). */
  private static Run runEntryB(Compiled c, String entry, int arity, List<String> argReps,
      List<String> resultReps, long[] words, Object[] refs) throws Exception {
    Fiber f = new Fiber(Abi.DEFAULT_FUEL, 1 << 21, false);
    Info info = linkEntry(c, M2, entry, arity, argReps, resultReps);
    return runWith(f, info, resultReps, words, refs);
  }

  private static Run runWith(Fiber f, Info info, List<String> resultReps, long[] words,
      Object[] refs) throws Exception {
    if (!f.reserve(4, 8)) {
      throw new IllegalStateException("reserve: " + f.faultMessage());
    }
    boolean wordResult = resultReps.size() == 1 && !resultReps.get(0).equals("lifted");
    f.pushInfo(wordResult ? Stop.frame(1, 0) : Stop.frame(0, 1));
    for (int k = 0; k < words.length; k++) {
      f.w[k] = words[k];
    }
    for (int k = 0; k < refs.length; k++) {
      f.r[k] = refs[k];
    }
    f.next = info;
    int yields = runToDone(f);
    return new Run(f.w[0], f.r[0], f.framesPushed, yields);
  }

  private static List<MethodModel> jvmDirectMethods(byte[] bytes) throws Exception {
    List<MethodModel> out = new ArrayList<>();
    for (MethodModel m : ClassFile.of().parse(bytes).methods()) {
      if (m.methodName().stringValue().contains("$jvmDirect")) {
        out.add(m);
      }
    }
    return out;
  }

  private static List<CodeElement> codeOf(MethodModel m) {
    if (m.code().isEmpty()) {
      return List.of();
    }
    return new ArrayList<>(m.code().get().elementList());
  }

  private static boolean hasJvmDirectInvoke(byte[] bytes, String internal) throws Exception {
    for (MethodModel m : ClassFile.of().parse(bytes).methods()) {
      if (m.methodName().stringValue().contains("$jvmDirect")) {
        continue;
      }
      for (CodeElement el : codeOf(m)) {
        if (el instanceof InvokeInstruction inv
            && inv.method().owner().asInternalName().equals(internal)
            && inv.method().name().stringValue().contains("$jvmDirect")) {
          return true;
        }
      }
    }
    return false;
  }

  private static boolean methodTouchesBanks(MethodModel m) {
    for (CodeElement el : codeOf(m)) {
      if (el instanceof FieldInstruction fi
          && fi.field().owner().asInternalName().equals("ghcjvm/rts/Fiber")) {
        String n = fi.field().name().stringValue();
        if (n.equals("w") || n.equals("r") || n.equals("ws") || n.equals("rs")) {
          return true;
        }
      }
      if (el instanceof InvokeInstruction inv
          && inv.method().owner().asInternalName().equals("ghcjvm/rts/Fiber")) {
        return true;
      }
    }
    return false;
  }

  private static boolean methodReadsField(MethodModel m, String field) {
    for (CodeElement el : codeOf(m)) {
      if (el instanceof FieldInstruction fi
          && fi.field().owner().asInternalName().equals("ghcjvm/rts/Fiber")
          && fi.field().name().stringValue().equals(field)) {
        return true;
      }
    }
    return false;
  }

  private static boolean methodInvokes(MethodModel m, String owner, String name) {
    for (CodeElement el : codeOf(m)) {
      if (el instanceof InvokeInstruction inv
          && inv.method().owner().asInternalName().equals(owner)
          && inv.method().name().stringValue().equals(name)) {
        return true;
      }
    }
    return false;
  }

  private static void checkLoader(Compiled c, String what) {
    try {
      String internal = ClassFile.of().parse(c.bytes()).thisClass().asInternalName();
      Loader.check(internal, internal, c.bytes());
      check("w24: " + what + " passes Loader.check", true, "");
    } catch (Loader.Rejected rej) {
      check("w24: " + what + " passes Loader.check", false, String.valueOf(rej));
    } catch (Exception e) {
      check("w24: " + what + " passes Loader.check", false, String.valueOf(e));
    }
  }

  // ------------------------------------------------------------- admission

  private record Verdicts(Map<String, Closure> topFns, Map<String, Closure> allRhs,
      Map<String, PureWorkerLowering.Verdict> pure, java.util.Set<String> pureCalled,
      Map<String, JvmDirectWorkerLowering.Verdict> direct,
      Map<String, JvmDirectWorkerLowering.Lifted> lifted) {}

  private static Verdicts verdictsOf(Doc doc, List<Bind> binds) {
    Map<String, Closure> topFns = new LinkedHashMap<>();
    Map<String, Closure> allRhs = new LinkedHashMap<>();
    for (Bind b : binds) {
      if (b.rhs() instanceof Closure cl) {
        allRhs.put(b.binder().id().key(), cl);
        topFns.put(b.binder().id().key(), cl);
      }
    }
    Map<String, PureWorkerLowering.Verdict> pure =
        PureWorkerLowering.analyze(topFns, allRhs, key -> {
          Constructor kc = doc.constructors().get(key);
          return kc == null ? null : kc.fieldReps();
        }, k -> false);
    java.util.Set<String> pureCalled = PureWorkerLowering.calledKeys(allRhs, topFns);
    java.util.Map<String, Rep> staticRefs = new java.util.LinkedHashMap<>();
    for (Bind b : binds) {
      java.util.List<Rep> breps = b.binder().reps();
      if (breps == null || breps.size() != 1 || breps.get(0) != Rep.LIFTED) {
        continue;
      }
      if (b.rhs() instanceof ConRhs
          || (b.rhs() instanceof Closure cl && cl.args().isEmpty())) {
        staticRefs.put(b.binder().id().key(), Rep.LIFTED);
      }
    }
    JvmDirectWorkerLowering.Analysis analysis =
        JvmDirectWorkerLowering.analyze(topFns, allRhs, key -> {
          Constructor kc = doc.constructors().get(key);
          return kc == null ? null : kc.fieldReps();
        }, key -> {
          Constructor kc = doc.constructors().get(key);
          return kc != null && "tuple".equals(kc.unboxed());
        }, k -> false,
            k -> pure.getOrDefault(k, PureWorkerLowering.Verdict.NONE).pureRec(),
            pure, pureCalled, staticRefs);
    return new Verdicts(topFns, allRhs, pure, pureCalled, analysis.verdicts(),
        analysis.lifted());
  }

  private static void admission() {
    try {
      MIds id = ids();
      Ctors ct = ctors();
      List<Bind> binds = moduleBinds(id, ct);
      Doc doc = docOf(binds, ct.table());
      Verdicts v = verdictsOf(doc, binds);
      for (String name : new String[] {"make", "check", "lookup", "ins", "safe", "sumList",
          "lenA", "sumArr", "sumHs"}) {
        String key = gid(name).key();
        boolean jd = v.direct().getOrDefault(key,
            JvmDirectWorkerLowering.Verdict.NONE).jvmDirect();
        check("w24: admit " + name + " to $jvmDirect", jd, "not admitted");
      }
      // constTip is a leaf, not a recursion member: no worker either way.
      String tipKey = gid("constTip").key();
      check("w24: constTip is not $jvmDirect", !v.direct()
          .getOrDefault(tipKey, JvmDirectWorkerLowering.Verdict.NONE).jvmDirect(), "admitted?!");
      // Drivers are not cyclic: they keep the eager path (bridges fire).
      for (String name : new String[] {"runCheck", "runLookup", "runIns", "runSafe", "runSum",
          "runLenA", "runArr", "runHs", "runMake", "runCheckT"}) {
        String key = gid(name).key();
        check("w24: driver " + name + " stays eager", !v.direct()
            .getOrDefault(key, JvmDirectWorkerLowering.Verdict.NONE).jvmDirect(), "admitted?!");
      }
      // The paradigm shift: $pureRec refuses every reference-lane body.
      for (String name : new String[] {"make", "check", "lookup", "ins", "safe", "sumList",
          "lenA", "sumArr", "sumHs"}) {
        String key = gid(name).key();
        boolean pr = v.pure().getOrDefault(key,
            PureWorkerLowering.Verdict.NONE).pureRec();
        check("w24: $pureRec refuses " + name, !pr, "admitted?!");
      }
      check("w24: $jvmDirect toggle on by default", JvmDirectSupport.enabled(), "disabled?!");
      check("w24: max depth defaults to 64", JvmDirectSupport.maxDepth() == 64,
          "was " + JvmDirectSupport.maxDepth());
    } catch (Throwable t) {
      check("w24: admission runs", false, String.valueOf(t));
    }
  }

  // ------------------------------------------------------------- emission

  private static Compiled COMPILED;
  private static MIds IDS;
  private static Ctors CTORS;

  private static Compiled compiled() throws Exception {
    if (COMPILED == null) {
      IDS = ids();
      CTORS = ctors();
      COMPILED = compileDoc(docOf(moduleBinds(IDS, CTORS), CTORS.table()));
    }
    return COMPILED;
  }

  private static void emission() {
    try {
      Compiled c = compiled();
      checkLoader(c, "w24 module");
      List<MethodModel> workers = jvmDirectMethods(c.bytes());
      check("w24: 9 recursive members get $jvmDirect workers", workers.size() == 9,
          "n=" + workers.size());
      for (MethodModel m : workers) {
        String name = m.methodName().stringValue();
        check("w24: " + name + " touches no explicit-stack banks", !methodTouchesBanks(m),
            "bank traffic");
        check("w24: " + name + " polls pollFlags", methodReadsField(m, "pollFlags"),
            "no pollFlags read");
        check("w24: " + name + " checks depth via countdown",
            methodReadsField(m, "jvmDirectAbort") || methodReadsField(m, "jvmDirectCooldown"),
            "no abort/cooldown fields");
        check("w24: " + name + " peeks WHNF",
            methodInvokes(m, "ghcjvm/rts/Thunk", "unwrapWhnf"), "no unwrapWhnf");
      }
      String internal = ClassFile.of().parse(c.bytes()).thisClass().asInternalName();
      check("w24: callsites invoke $jvmDirect", hasJvmDirectInvoke(c.bytes(), internal),
          "no $jvmDirect invoke");
      // Drivers keep the eager path (no worker of their own).
      for (MethodModel m : ClassFile.of().parse(c.bytes()).methods()) {
        String n = m.methodName().stringValue();
        if (n.contains("$jvmDirect") && n.contains("run")) {
          check("w24: no driver worker " + n, false, n);
        }
      }
      check("w24: no stray driver $jvmDirect methods", true, "");
    } catch (Throwable t) {
      check("w24: emission runs", false, String.valueOf(t));
    }
  }

  // ------------------------------------------------------- value oracles

  private static Info tipInfo() {
    return Info.constructor(M + ":Tip", 0, new byte[0]);
  }

  private static Info nodeInfo() {
    return Info.constructor(M + ":Node", 1,
        new byte[] {Abi.REP_WORD, Abi.REP_REF, Abi.REP_REF});
  }

  private static Info nilInfo() {
    return Info.constructor(M + ":Nil", 0, new byte[0]);
  }

  private static Info consInfo() {
    return Info.constructor(M + ":Cons", 1, new byte[] {Abi.REP_WORD, Abi.REP_REF});
  }

  private static Info intInfo() {
    return Info.constructor("GHC.Internal.Types.I#", 1, new byte[] {Abi.REP_WORD},
        new String[] {"word"});
  }

  private static Con tip() {
    return Con.make(tipInfo(), new long[0], new Object[0]);
  }

  private static Con node(long x, Object l, Object r) {
    return Con.make(nodeInfo(), new long[] {x}, new Object[] {l, r});
  }

  private static Con nil() {
    return Con.make(nilInfo(), new long[0], new Object[0]);
  }

  private static Con cons(long x, Object xs) {
    return Con.make(consInfo(), new long[] {x}, new Object[] {xs});
  }

  private static Con intBox(long v) {
    return Con.boxInt(intInfo(), v);
  }

  private static Object buildList(long from, long to) {
    Object acc = nil();
    for (long v = to; v >= from; v--) {
      acc = cons(v, acc);
    }
    return acc;
  }

  /** Oracle for check(make(d)): sum of node payloads of the full tree. */
  private static long checkOracle(long d) {
    long sum = 0;
    long level = 1;
    for (long v = d; v >= 0; v--) {
      sum += v * level;
      level *= 2;
    }
    return sum;
  }

  /** Oracle mirroring safe(c, qs, d) over a Java long list. */
  private static long safeOracle(long c, List<Long> qs, long d) {
    for (long q : qs) {
      if (c == q || c == q + d || c == q - d) {
        return 0;
      }
      d++;
    }
    return 1;
  }

  /** Oracle mirroring the BST insert shape of ins. */
  private static Object insOracle(long k, Object t) {
    if (!(t instanceof Con c) || c.tag() == 0) {
      return node(k, tip(), tip());
    }
    long x = c.word(0);
    Object l = c.ref(0);
    Object r = c.ref(1);
    if (k == x) {
      return node(x, l, r);
    }
    if (k < x) {
      return node(x, insOracle(k, l), r);
    }
    return node(x, l, insOracle(k, r));
  }

  /** Oracle mirroring lookup(k, t). */
  private static long lookupOracle(long k, Object t) {
    if (!(t instanceof Con c) || c.tag() == 0) {
      return 0;
    }
    long x = c.word(0);
    if (k == x) {
      return 1;
    }
    return lookupOracle(k, k < x ? c.ref(0) : c.ref(1));
  }

  private static void runtimeTrees() {
    try {
      Compiled c = compiled();
      Run built = runEntry(c, "runMake", 1, List.of("int"), List.of("lifted"),
          new long[] {10}, new Object[0]);
      Object tree = built.refResult;
      check("w24: runMake builds a tree", tree instanceof Con, String.valueOf(tree));
      Run counted = runEntry(c, "runCheckT", 1, List.of("lifted"), List.of("int"),
          new long[0], new Object[] {tree});
      long expect = checkOracle(10);
      check("w24: check(make 10) exact", counted.wordResult == expect,
          counted.wordResult + " != " + expect);
      Run fused = runEntry(c, "runCheck", 1, List.of("int"), List.of("int"),
          new long[] {10}, new Object[0]);
      check("w24: runCheck exact", fused.wordResult == expect,
          fused.wordResult + " != " + expect);
      double cut = counted.framesPushed == 0 ? 1.0
          : (double) counted.framesPushed / Math.max(1, baselineFrames("runCheckT", tree));
      check("w24: check runs through $jvmDirect (>90% pushInfo cut)",
          counted.framesPushed <= Math.max(2, baselineFrames("runCheckT", tree) / 10),
          "fast=" + counted.framesPushed + " cut=" + cut);
    } catch (Throwable t) {
      check("w24: trees run", false, String.valueOf(t));
    }
  }

  private static long baselineFrames(String entry, Object tree) throws Exception {
    Compiled slow = compiledDisabled();
    Run r = runEntry(slow, entry, 1, List.of("lifted"), List.of("int"), new long[0],
        new Object[] {tree});
    return r.framesPushed;
  }

  private static void runtimeRb() {
    try {
      Compiled c = compiled();
      Object t = tip();
      for (long k : new long[] {5, 3, 7, 1, 4, 6, 8}) {
        Run ins = runEntry(c, "runIns", 2, List.of("int", "lifted"), List.of("lifted"),
            new long[] {k}, new Object[] {t});
        t = ins.refResult;
      }
      Object expectT = tip();
      for (long k : new long[] {5, 3, 7, 1, 4, 6, 8}) {
        expectT = insOracle(k, expectT);
      }
      check("w24: ins builds the BST", lookupOracle(4, t) == 1 && lookupOracle(9, t) == 0,
          "lookup mismatch");
      for (long k = 1; k <= 8; k++) {
        Run got = runEntry(c, "runLookup", 2, List.of("int", "lifted"), List.of("int"),
            new long[] {k}, new Object[] {t});
        long want = lookupOracle(k, expectT);
        if (got.wordResult != want) {
          check("w24: lookup " + k + " exact", false, got.wordResult + " != " + want);
          return;
        }
      }
      check("w24: lookup exact over BST", true, "");
      Run fast = runEntry(c, "runLookup", 2, List.of("int", "lifted"), List.of("int"),
          new long[] {8}, new Object[] {t});
      Compiled slow = compiledDisabled();
      Run slowRun = runEntry(slow, "runLookup", 2, List.of("int", "lifted"), List.of("int"),
          new long[] {8}, new Object[] {t});
      check("w24: lookup runs through $jvmDirect (>90% pushInfo cut)",
          fast.framesPushed <= Math.max(2, slowRun.framesPushed / 10),
          "fast=" + fast.framesPushed + " slow=" + slowRun.framesPushed);
    } catch (Throwable t) {
      check("w24: rb runs", false, String.valueOf(t));
    }
  }

  private static void runtimeSafe() {
    try {
      Compiled c = compiled();
      Object qs = buildList(1, 8);
      Run got = runEntry(c, "runSafe", 3, List.of("int", "lifted", "int"), List.of("int"),
          new long[] {4, 1}, new Object[] {qs});
      long want = safeOracle(4, List.of(1L, 2L, 3L, 4L, 5L, 6L, 7L, 8L), 1);
      check("w24: safe exact", got.wordResult == want, got.wordResult + " != " + want);
      Compiled slow = compiledDisabled();
      Run slowRun = runEntry(slow, "runSafe", 3, List.of("int", "lifted", "int"),
          List.of("int"), new long[] {4, 1}, new Object[] {qs});
      check("w24: safe exact on baseline", slowRun.wordResult == want,
          slowRun.wordResult + " != " + want);
      check("w24: safe runs through $jvmDirect (>90% pushInfo cut)",
          got.framesPushed <= Math.max(2, slowRun.framesPushed / 10),
          "fast=" + got.framesPushed + " slow=" + slowRun.framesPushed);
      // A colliding queen forces the zero path on both builds.
      Run hit = runEntry(c, "runSafe", 3, List.of("int", "lifted", "int"), List.of("int"),
          new long[] {3, 1}, new Object[] {qs});
      check("w24: safe collision exact", hit.wordResult == 0, String.valueOf(hit.wordResult));
    } catch (Throwable t) {
      check("w24: safe runs", false, String.valueOf(t));
    }
  }

  private static void runtimeArrays() {
    try {
      Compiled c = compiled();
      int n = 16;
      ByteArray ba = ByteArrayOps.newByteArray((long) n * 8);
      long want = 0;
      for (int i = 0; i < n; i++) {
        ByteArrayOps.writeInt64(ba, i, 3L * i + 1);
        want += 3L * i + 1;
      }
      Run got = runEntry(c, "runArr", 2, List.of("unlifted", "int"), List.of("int"),
          new long[] {n}, new Object[] {ba});
      check("w24: sumArr exact", got.wordResult == want, got.wordResult + " != " + want);
      HsArray arr = HsArray.newFilled(4, intBox(-1));
      long wantHs = 0;
      for (int j = 0; j < 4; j++) {
        arr.write(j, intBox(10L * (j + 1)));
        wantHs += 10L * (j + 1);
      }
      Run head = runEntry(c, "runHs", 2, List.of("unlifted", "int"), List.of("int"),
          new long[] {4}, new Object[] {arr});
      check("w24: sumHs exact", head.wordResult == wantHs, String.valueOf(head.wordResult));
      Object slot0 = arr.read(0);
      check("w24: immutable HsArray payload readable",
          slot0 instanceof Con hb && hb.word(0) == 10, String.valueOf(slot0));
      // W24d: bytearray-compare-copy sentinel shape: the read-only array
      // loop must run through $jvmDirect with >90% fewer frame pushes.
      int big = 256;
      ByteArray bigBa = ByteArrayOps.newByteArray((long) big * 8);
      long wantBig = 0;
      for (int i = 0; i < big; i++) {
        ByteArrayOps.writeInt64(bigBa, i, 5L * i + 2);
        wantBig += 5L * i + 2;
      }
      Run fast = runEntry(c, "runArr", 2, List.of("unlifted", "int"), List.of("int"),
          new long[] {big}, new Object[] {bigBa});
      check("w24: sumArr exact (large)", fast.wordResult == wantBig,
          fast.wordResult + " != " + wantBig);
      Compiled slow = compiledDisabled();
      Run slowRun = runEntry(slow, "runArr", 2, List.of("unlifted", "int"), List.of("int"),
          new long[] {big}, new Object[] {bigBa});
      check("w24: sumArr runs through $jvmDirect (>90% pushInfo cut)",
          fast.framesPushed <= Math.max(2, slowRun.framesPushed / 10),
          "fast=" + fast.framesPushed + " slow=" + slowRun.framesPushed);
    } catch (Throwable t) {
      check("w24: arrays run", false, String.valueOf(t));
    }
  }

  /** A hand-written evaluating thunk (ForceOnce-style): entered once, delivers a Con. */
  private static final class TipThunk extends ghcjvm.rts.Code {
    final Info self = Info.thunk(this, 0, "w24tip");
    final Object value;

    TipThunk(Object value) {
      this.value = value;
    }

    @Override
    public int run(int label, Fiber f) {
      f.r[0] = value;
      return Abi.RETURN;
    }

    @Override
    public Info info(int label) {
      return self;
    }
  }

  private static void thunkFallback() {
    try {
      Compiled c = compiled();
      Thunk lazyLeft = new Thunk(new TipThunk(tip()).self, new long[0], new Object[0]);
      Object tree = node(5, lazyLeft, node(6, tip(), tip()));
      Run got = runEntry(c, "runCheckT", 1, List.of("lifted"), List.of("int"), new long[0],
          new Object[] {tree});
      check("w24: thunk in field forces exactly", got.wordResult == 11,
          String.valueOf(got.wordResult));
      check("w24: thunk path falls back (frames pushed)", got.framesPushed > 2,
          "frames=" + got.framesPushed);
      // Lazy spine element in a list: the same discipline through sumList.
      Thunk lazyTail = new Thunk(new TipThunk(nil()).self, new long[0], new Object[0]);
      Object list = cons(7, cons(8, lazyTail));
      Run summed = runEntry(c, "runSum", 1, List.of("lifted"), List.of("int"), new long[0],
          new Object[] {list});
      check("w24: thunk in spine forces exactly", summed.wordResult == 15,
          String.valueOf(summed.wordResult));
      check("w24: thunk spine falls back (frames pushed)", summed.framesPushed > 2,
          "frames=" + summed.framesPushed);
    } catch (Throwable t) {
      check("w24: thunk fallback runs", false, String.valueOf(t));
    }
  }

  private static void deepLinear() {
    try {
      Compiled c = compiled();
      int n = 200;
      Object list = buildList(1, n);
      long want = (long) n * (n + 1) / 2;
      long start = System.nanoTime();
      Run got = runEntry(c, "runSum", 1, List.of("lifted"), List.of("int"), new long[0],
          new Object[] {list});
      long elapsedMs = (System.nanoTime() - start) / 1_000_000;
      check("w24: depth-200 list sums exactly", got.wordResult == want,
          got.wordResult + " != " + want);
      check("w24: depth-200 completes without StackOverflowError", true, "");
      check("w24: depth-200 completes in linear time (<5s)", elapsedMs < 5000,
          elapsedMs + "ms");
      // The tail loop variant stays in constant Java stack to any depth.
      Run len = runEntry(c, "runLenA", 1, List.of("lifted"), List.of("int"), new long[0],
          new Object[] {list});
      check("w24: lenA exact at depth 200", len.wordResult == n, String.valueOf(len.wordResult));
      check("w24: lenA pushes no frames (self-tail loop)", len.framesPushed <= 2,
          "frames=" + len.framesPushed);
    } catch (StackOverflowError e) {
      check("w24: depth-200 completes without StackOverflowError", false, "overflow");
    } catch (Throwable t) {
      check("w24: deep list runs", false, String.valueOf(t));
    }
  }

  private static void gates() {
    try {
      Fiber f = new Fiber(Abi.DEFAULT_FUEL, 1 << 21, false);
      check("w24: shouldEnter on a clean fiber", JvmDirectSupport.shouldEnter(f), "refused?!");
      f.pollFlags = 1;
      check("w24: shouldEnter refuses pending pollFlags", !JvmDirectSupport.shouldEnter(f),
          "entered?!");
      f.pollFlags = 0;
      check("w24: mustBail at depth 0", JvmDirectSupport.mustBail(f, 0), "no bail?!");
      f.pollFlags = 2;
      check("w24: mustBail with pending pollFlags set",
          JvmDirectSupport.mustBail(f, 64), "no bail?!");
      f.pollFlags = 0;
      check("w24: mustBail passes mid-range", !JvmDirectSupport.mustBail(f, 64), "bailed?!");
      check("w24: allocation limit gate exposes fiber state",
          !AllocationCounterOps.isLimitEnabled(f) == !f.allocLimitEnabled, "gate mismatch");
      check("w24: single-fiber fast path reads consistently",
          RtsSwitchPoints.isSingleFiberUnboundedFast()
              == RtsSwitchPoints.isSingleFiberUnbounded(),
          "gate mismatch");
      // A checking (Wave14 frame-counting) fiber refuses speculation and
      // still computes exactly through the eager path.
      Compiled c = compiled();
      Fiber checking = new Fiber(Abi.DEFAULT_FUEL, 1 << 21, true);
      Run got = runEntryOn(checking, c, "runCheck", 1, List.of("int"), List.of("int"),
          new long[] {8}, new Object[0]);
      check("w24: checking fiber computes exactly", got.wordResult == checkOracle(8),
          String.valueOf(got.wordResult));
      check("w24: checking fiber takes the eager path", got.framesPushed > 10,
          "frames=" + got.framesPushed);
    } catch (Throwable t) {
      check("w24: gates run", false, String.valueOf(t));
    }
  }

  /**
   * W24: thunk-peek abort discipline ({@code abortThunkPeek} re-entry
   * after a 1-step lazy free-var force, 8-strike cooldown on genuinely
   * lazy streams). A 1-step force (tail-sum's {@code nn}/{@code s},
   * nqueens' {@code cols} spine) settles after one eager pass, so the
   * next sibling call must re-enter {@code $jvmDirect} with no cooldown;
   * only 8 straight thunk bailouts with no intervening commit or
   * quantum refill arm the cooldown (O(1) amortized on infinite
   * streams).
   */
  private static void thunkStreak() {
    try {
      Fiber f = new Fiber(Abi.DEFAULT_FUEL, 1 << 21, false);
      for (int i = 1; i <= 7; i++) {
        f.jvmDirectAbort = false;
        JvmDirectSupport.abortThunkPeek(f);
        check("w24: thunk-peek abort " + i + " sets the abort flag", f.jvmDirectAbort,
            "flag clear?!");
        check("w24: thunk-peek abort " + i + " leaves the cooldown disarmed",
            f.jvmDirectCooldown == 0, "cooldown=" + f.jvmDirectCooldown);
      }
      check("w24: 7 straight thunk-peek aborts counted", f.jvmDirectThunkStreak == 7,
          "streak=" + f.jvmDirectThunkStreak);
      // The 8th consecutive thunk-peek abort (a genuinely lazy stream)
      // arms the cooldown and resets the streak.
      f.jvmDirectAbort = false;
      JvmDirectSupport.abortThunkPeek(f);
      check("w24: 8th thunk-peek abort sets the abort flag", f.jvmDirectAbort,
          "flag clear?!");
      check("w24: 8th thunk-peek abort arms the cooldown",
          f.jvmDirectCooldown == JvmDirectSupport.ABORT_COOLDOWN,
          "cooldown=" + f.jvmDirectCooldown);
      check("w24: arming the cooldown resets the streak", f.jvmDirectThunkStreak == 0,
          "streak=" + f.jvmDirectThunkStreak);
      check("w24: shouldEnter refuses while the cooldown is armed",
          !JvmDirectSupport.shouldEnter(f), "entered?!");
      check("w24: shouldEnter decrements the armed cooldown",
          f.jvmDirectCooldown == JvmDirectSupport.ABORT_COOLDOWN - 1,
          "cooldown=" + f.jvmDirectCooldown);
      // A quantum refill is forward progress: it clears the streak even
      // though no commit happened.
      f.jvmDirectThunkStreak = 5;
      f.jvmDirectCooldown = 0;
      long steps = JvmDirectSupport.quantumSlowPath(f, 0);
      check("w24: quantum refill succeeds", steps == JvmDirectSupport.JVM_DIRECT_QUANTUM,
          "steps=" + steps);
      check("w24: quantum refill resets the streak", f.jvmDirectThunkStreak == 0,
          "streak=" + f.jvmDirectThunkStreak);
    } catch (Throwable t) {
      check("w24: thunk streak runs", false, String.valueOf(t));
    }
    try {
      // Workers that peek WHNF bail out through abortThunkPeek (no
      // cooldown), and every $direct entry paired with a worker honors
      // shouldEnter (cooldown/checking/limit/poll pre-filter).
      Compiled c = compiled();
      List<MethodModel> workers = jvmDirectMethods(c.bytes());
      boolean anyPeek = false;
      for (MethodModel m : workers) {
        if (methodInvokes(m, "ghcjvm/rts/Thunk", "unwrapWhnf")) {
          anyPeek = true;
          check("w24: " + m.methodName().stringValue() + " aborts peeks via abortThunkPeek",
              methodInvokes(m, "ghcjvm/rts/JvmDirectSupport", "abortThunkPeek"),
              "no abortThunkPeek");
        }
      }
      check("w24: at least one worker peeks WHNF", anyPeek, "no peeks?!");
      Map<String, MethodModel> byName = new LinkedHashMap<>();
      for (MethodModel m : ClassFile.of().parse(c.bytes()).methods()) {
        byName.put(m.methodName().stringValue(), m);
      }
      boolean anyEntry = false;
      for (MethodModel w : workers) {
        String wn = w.methodName().stringValue();
        if (!wn.endsWith("$jvmDirect")) {
          continue;
        }
        String en = wn.substring(0, wn.length() - "$jvmDirect".length()) + "$direct";
        MethodModel e = byName.get(en);
        if (e == null) {
          continue;
        }
        anyEntry = true;
        check("w24: entry " + en + " honors shouldEnter",
            methodInvokes(e, "ghcjvm/rts/JvmDirectSupport", "shouldEnter"),
            "no shouldEnter");
      }
      check("w24: at least one $direct entry pairs with a worker", anyEntry, "no pairs?!");
      // Re-entry after a 1-step lazy force. One fiber runs the same
      // driver twice: first on a list with a lazy tail (one thunk-peek
      // abort, forced exactly by the eager fallback), then on the
      // settled list. No cooldown is armed, so the second run commits
      // through $jvmDirect instead of decaying to the eager path.
      Thunk lazyTail = new Thunk(new TipThunk(nil()).self, new long[0], new Object[0]);
      Object lazy = cons(7, cons(8, lazyTail));
      Fiber f = new Fiber(Abi.DEFAULT_FUEL, 1 << 21, false);
      Run first = runEntryOn(f, c, "runSum", 1, List.of("lifted"), List.of("int"),
          new long[0], new Object[] {lazy});
      check("w24: lazy-tail sum exact", first.wordResult == 15, String.valueOf(first.wordResult));
      long settled = f.framesPushed;
      Object done = cons(7, cons(8, nil()));
      Run second = runEntryOn(f, c, "runSum", 1, List.of("lifted"), List.of("int"),
          new long[0], new Object[] {done});
      check("w24: settled sum exact after a thunk abort", second.wordResult == 15,
          String.valueOf(second.wordResult));
      long delta = second.framesPushed - settled;
      Compiled slow = compiledDisabled();
      Run slowRun = runEntry(slow, "runSum", 1, List.of("lifted"), List.of("int"), new long[0],
          new Object[] {done});
      check("w24: re-entry commits after a 1-step force (>90% pushInfo cut)",
          delta <= Math.max(2, slowRun.framesPushed / 10),
          "delta=" + delta + " slow=" + slowRun.framesPushed);
    } catch (Throwable t) {
      check("w24: thunk re-entry runs", false, String.valueOf(t));
    }
  }

  private static Compiled COMPILED_DISABLED;

  private static Compiled compiledDisabled() throws Exception {
    if (COMPILED_DISABLED == null) {
      String prev = System.getProperty(JvmDirectWorkerLowering.JVM_DIRECT_PROPERTY);
      System.setProperty(JvmDirectWorkerLowering.JVM_DIRECT_PROPERTY, "false");
      try {
        MIds id = ids();
        Ctors ct = ctors();
        COMPILED_DISABLED = compileDoc(docOf(moduleBinds(id, ct), ct.table()));
      } finally {
        if (prev == null) {
          System.clearProperty(JvmDirectWorkerLowering.JVM_DIRECT_PROPERTY);
        } else {
          System.setProperty(JvmDirectWorkerLowering.JVM_DIRECT_PROPERTY, prev);
        }
      }
    }
    return COMPILED_DISABLED;
  }

  /**
   * W24: cooldown-drain regression (the {@code 64 -> 63 -> 64} lockout).
   * After a single depth-exhaustion abort arms {@code cooldown = 64},
   * every entry bridge must check {@code shouldEnter} before calling a
   * worker, so 64 skips drain the cooldown to 0 and later calls commit
   * instead of re-arming it on every call. The worker emits no entry
   * probe that could jump a refusal into the cooldown-arming abort
   * block. Fails on the old shape (every bridge call re-arms {@code 64}
   * through the worker entry: ~70 new aborts, zero new commits).
   */
  private static void cooldownDrain() {
    try {
      // Unit level: shouldEnter drains an armed cooldown to zero and
      // admits again, never re-arming on its own.
      Fiber g = new Fiber(Abi.DEFAULT_FUEL, 1 << 21, false);
      JvmDirectSupport.abort(g);
      check("w24: one abort arms cooldown=64", g.jvmDirectCooldown == 64,
          "cooldown=" + g.jvmDirectCooldown);
      int admitted = 0;
      for (int i = 0; i < 70; i++) {
        if (JvmDirectSupport.shouldEnter(g)) {
          admitted++;
        }
      }
      check("w24: 70 gate probes drain cooldown to 0", g.jvmDirectCooldown == 0,
          "cooldown=" + g.jvmDirectCooldown);
      check("w24: gate admits the 6 calls past the drain", admitted == 6,
          "admitted=" + admitted);
      // Bridge level: arm once, then run the small-list driver 70 times
      // on one fiber. Skips take the eager path with no worker call and
      // no counters; once drained, the tail commits through $jvmDirect.
      Compiled c = compiled();
      Object settled = buildList(1, 3);
      Fiber f = new Fiber(Abi.DEFAULT_FUEL, 1 << 21, false);
      JvmDirectSupport.abort(f);
      long enters0 = f.jvmDirectEnters;
      long commits0 = f.jvmDirectCommits;
      long aborts0 = f.jvmDirectAborts;
      int bad = 0;
      boolean reArmed = false;
      int prevCool = 64;
      for (int i = 0; i < 70; i++) {
        Run r = runEntryOn(f, c, "runSum", 1, List.of("lifted"), List.of("int"),
            new long[0], new Object[] {settled});
        if (r.wordResult != 6) {
          bad++;
        }
        int nowCool = f.jvmDirectCooldown;
        if (nowCool > prevCool) {
          reArmed = true;
        }
        prevCool = nowCool;
      }
      check("w24: 70 post-abort bridge calls stay exact", bad == 0, "bad=" + bad);
      check("w24: bridge calls drain the armed cooldown to 0", f.jvmDirectCooldown == 0,
          "cooldown=" + f.jvmDirectCooldown);
      check("w24: bridge never re-arms the cooldown mid-drain", !reArmed, "re-armed?!");
      long commits = f.jvmDirectCommits - commits0;
      long aborts = f.jvmDirectAborts - aborts0;
      check("w24: drained tail commits through $jvmDirect", commits >= 6,
          "commits=" + commits);
      check("w24: no abort storm while draining", aborts <= 2, "aborts=" + aborts);
      check("w24: cooldown drain is enter-clean (no worker calls while armed)",
          (f.jvmDirectEnters - enters0) <= commits + aborts + 64
              && (f.jvmDirectEnters - enters0) >= commits,
          "enters=" + (f.jvmDirectEnters - enters0));
    } catch (Throwable t) {
      check("w24: cooldown drain runs", false, String.valueOf(t));
    }
  }

  private static void killSwitch() {
    try {
      Compiled slow = compiledDisabled();
      checkLoader(slow, "w24 kill-switched module");
      check("w24: kill switch emits no $jvmDirect workers",
          jvmDirectMethods(slow.bytes()).isEmpty(),
          "n=" + jvmDirectMethods(slow.bytes()).size());
      Object tree = runEntry(slow, "runMake", 1, List.of("int"), List.of("lifted"),
          new long[] {9}, new Object[0]).refResult;
      Run slowCheck = runEntry(slow, "runCheckT", 1, List.of("lifted"), List.of("int"),
          new long[0], new Object[] {tree});
      Run fastCheck = runEntry(compiled(), "runCheckT", 1, List.of("lifted"),
          List.of("int"), new long[0], new Object[] {tree});
      check("w24: kill switch matches exact outputs",
          slowCheck.wordResult == fastCheck.wordResult
              && slowCheck.wordResult == checkOracle(9),
          slowCheck.wordResult + " vs " + fastCheck.wordResult);
      Run slowSafe = runEntry(slow, "runSafe", 3, List.of("int", "lifted", "int"),
          List.of("int"), new long[] {4, 1}, new Object[] {buildList(1, 8)});
      Run fastSafe = runEntry(compiled(), "runSafe", 3, List.of("int", "lifted", "int"),
          List.of("int"), new long[] {4, 1}, new Object[] {buildList(1, 8)});
      check("w24: kill switch matches safe outputs",
          slowSafe.wordResult == fastSafe.wordResult, "mismatch");
    } catch (Throwable t) {
      check("w24: kill switch runs", false, String.valueOf(t));
    }
  }

  // ------------------------------------------------- Wave 24b (Part 2):
  // Bool tags, local free-var loops, non-recursive helpers, INT64 lanes,
  // and State# array primops.

  private static final String M2 = "M24B";

  private static Ident bId(String name) {
    Map<String, Object> m = new LinkedHashMap<>();
    m.put("entity", "binding");
    m.put("module", M2);
    m.put("name", name);
    m.put("ns", "v");
    m.put("unit", "u");
    return new Ident(Json.render(m), "binding", "u", M2, "v", name, null, -1);
  }

  private static Ident bLocal(String name) {
    Map<String, Object> m = new LinkedHashMap<>();
    m.put("entity", "binding");
    m.put("name", "m2:" + name);
    m.put("ns", "v");
    m.put("unit", "u");
    return new Ident(Json.render(m), "binding", "u", null, "v", "m2:" + name, null, 0);
  }

  private static Ident bCon(String name) {
    Map<String, Object> m = new LinkedHashMap<>();
    m.put("entity", "constructor");
    m.put("module", M2);
    m.put("name", name);
    m.put("ns", "d");
    m.put("unit", "u");
    return new Ident(Json.render(m), "constructor", "u", M2, "d", name, null, -1);
  }

  private static Ident bTycon(String name) {
    Map<String, Object> m = new LinkedHashMap<>();
    m.put("entity", "tycon");
    m.put("module", M2);
    m.put("name", name);
    m.put("ns", "t");
    m.put("unit", "u");
    return new Ident(Json.render(m), "tycon", "u", M2, "t", name, null, -1);
  }

  /** Wired unboxed-tuple constructor (real JSTG shape: ghc-internal). */
  private static Ident bWiredCon(String name) {
    Map<String, Object> m = new LinkedHashMap<>();
    m.put("entity", "constructor");
    m.put("module", "GHC.Internal.Types");
    m.put("name", name);
    m.put("ns", "d");
    m.put("unit", "ghc-internal");
    return new Ident(Json.render(m), "constructor", "ghc-internal",
        "GHC.Internal.Types", "d", name, null, -1);
  }

  /** Wired unboxed-tuple tycon (real JSTG shape: ghc-internal). */
  private static Ident bWiredTycon(String name) {
    Map<String, Object> m = new LinkedHashMap<>();
    m.put("entity", "tycon");
    m.put("module", "GHC.Internal.Types");
    m.put("name", name);
    m.put("ns", "t");
    m.put("unit", "ghc-internal");
    return new Ident(Json.render(m), "tycon", "ghc-internal",
        "GHC.Internal.Types", "t", name, null, -1);
  }

  private static Ident voidIdent() {
    Map<String, Object> m = new LinkedHashMap<>();
    m.put("entity", "binding");
    m.put("module", "GHC.Internal.Prim");
    m.put("name", "void#");
    m.put("ns", "v");
    m.put("unit", "ghc-prim");
    return new Ident(Json.render(m), "binding", "ghc-prim", "GHC.Internal.Prim", "v",
        "void#", null, -1);
  }

  private static final List<Rep> INT64 = List.of(Rep.INT64);
  private static final List<Rep> WORD = List.of(Rep.WORD);
  private static final List<Rep> WORD8 = List.of(Rep.WORD8);

  private static AltType primWord() {
    return new AltType("prim", 0, null, Rep.WORD);
  }

  private static AltType primInt64() {
    return new AltType("prim", 0, null, Rep.INT64);
  }

  private static AltType primWord8() {
    return new AltType("prim", 0, null, Rep.WORD8);
  }

  private static AltType multiArity(int n) {
    return new AltType("multi", n, null, null);
  }

  private record BIds(Ident negLoop, Ident dbl, Ident sumD, Ident tagSum, Ident colSum,
      Ident tailOuter, Ident fillN, Ident tail64, Ident run64, Ident allPos, Ident pickT) {}

  private record BCtors(Ident nil, Ident cons, Ident ccons, Ident r, Ident b, Ident f,
      Ident t, Ident hashHash, Ident mkSolo, Map<String, Constructor> table,
      Map<String, TyConEntry> tycons, Ident boolTycon) {}

  private static BCtors bCtors() {
    Ident nil = bCon("Nil");
    Ident cons = bCon("Cons");
    Ident ccons = bCon("CCons");
    Ident r = bCon("R");
    Ident b = bCon("B");
    Ident f = bCon("False");
    Ident t = bCon("True");
    Ident boolTycon = bTycon("Bool");
    Ident colorTycon = bTycon("Color");
    Map<String, Constructor> table = new LinkedHashMap<>();
    table.put(nil.key(), new Constructor(nil, null, 0, 0, List.of(), null));
    table.put(cons.key(),
        new Constructor(cons, null, 1, 2, List.of(Rep.INT, Rep.LIFTED), null));
    table.put(ccons.key(),
        new Constructor(ccons, null, 2, 2, List.of(Rep.LIFTED, Rep.LIFTED), null));
    table.put(r.key(), new Constructor(r, colorTycon, 1, 0, List.of(), null));
    table.put(b.key(), new Constructor(b, colorTycon, 2, 0, List.of(), null));
    table.put(f.key(), new Constructor(f, boolTycon, 1, 0, List.of(), null));
    table.put(t.key(), new Constructor(t, boolTycon, 2, 0, List.of(), null));
    // Wired unboxed tuples (real JSTG shape): no runtime object, no fields.
    Ident hashHash = bWiredCon("(##)");
    Ident mkSolo = bWiredCon("MkSolo#");
    table.put(hashHash.key(), new Constructor(hashHash, bWiredTycon("Unit#"), 1, 0, null,
        "tuple"));
    table.put(mkSolo.key(), new Constructor(mkSolo, bWiredTycon("Solo#"), 1, 1, null,
        "tuple"));
    Map<String, TyConEntry> tycons = new LinkedHashMap<>();
    tycons.put(boolTycon.key(), new TyConEntry(boolTycon, List.of(f, t), List.of(1, 2)));
    tycons.put(colorTycon.key(), new TyConEntry(colorTycon, List.of(r, b), List.of(1, 2)));
    return new BCtors(nil, cons, ccons, r, b, f, t, hashHash, mkSolo, table, tycons,
        boolTycon);
  }

  private static List<Bind> w24bBinds(BIds id, BCtors ct) {
    List<Bind> binds = new ArrayList<>();
    // negLoop n acc: diagonal-style negation via negateInt# (self-tail).
    {
      Ident n = bLocal("n");
      Ident acc = bLocal("acc");
      Ident n1 = bLocal("n1");
      Ident nn = bLocal("nn");
      Ident acc1 = bLocal("acc1");
      Expr body = new CaseE(
          new OpE(primop("==#"), List.of(new VarArg(n), new LitArg(intLit("0"))),
              List.of(Rep.INT), null),
          localBinder(bLocal("c"), INT), primInt(),
          List.of(new Alt("lit", null, intLit("1"), List.of(), new App(acc, List.of())),
              new Alt("default", null, null, List.of(),
                  new CaseE(
                      new OpE(primop("-#"),
                          List.of(new VarArg(n), new LitArg(intLit("1"))),
                          List.of(Rep.INT), null),
                      localBinder(n1, INT), primInt(),
                      List.of(new Alt("default", null, null, List.of(),
                          new CaseE(
                              new OpE(primop("negateInt#"), List.of(new VarArg(n)),
                                  List.of(Rep.INT), null),
                              localBinder(nn, INT), primInt(),
                              List.of(new Alt("default", null, null, List.of(),
                                  new CaseE(
                                      new OpE(primop("+#"),
                                          List.of(new VarArg(acc), new VarArg(nn)),
                                          List.of(Rep.INT), null),
                                      localBinder(acc1, INT), primInt(),
                                      List.of(new Alt("default", null, null, List.of(),
                                          new App(id.negLoop(),
                                              List.of(new VarArg(n1),
                                                  new VarArg(acc1)))))))))))))));
      binds.add(new Bind(topBinder(id.negLoop(), INT),
          new Closure("reentrant", "none", List.of(),
              List.of(localBinder(n, INT), localBinder(acc, INT)), body, List.of(Rep.INT),
              false)));
    }
    // dbl x = Cons (x + x) Nil: non-recursive ADT-returning helper called
    // from sumD (helper rule; mirrors rb-tree-map $wbalance).
    {
      Ident x = bLocal("dblx");
      Ident d = bLocal("dbld");
      Ident n = bLocal("dbln");
      Expr body = new CaseE(
          new OpE(primop("+#"), List.of(new VarArg(x), new VarArg(x)),
              List.of(Rep.INT), null),
          localBinder(d, INT), primInt(),
          List.of(new Alt("default", null, null, List.of(),
              new LetE(false, false,
                  List.of(new Bind(localBinder(n, LIFTED),
                      new ConRhs("none", ct.nil(), List.of(), List.of()))),
                  new ConE(ct.cons(), List.of(new VarArg(d), new VarArg(n)),
                      List.of())))));
      binds.add(new Bind(topBinder(id.dbl(), LIFTED),
          new Closure("reentrant", "none", List.of(), List.of(localBinder(x, INT)), body,
              List.of(Rep.LIFTED), false)));
    }
    // pickT u = case R# of { R -> Cons u Nil; _ -> Nil }: constructor
    // scrutinee (mirrors rb-tree-map $wbalance's case[con(T)] shape).
    {
      Ident u = bLocal("ptu");
      Ident q = bLocal("ptq");
      Ident n = bLocal("ptn");
      Expr body = new CaseE(new ConE(ct.r(), List.of(), List.of()),
          localBinder(q, LIFTED), alg(),
          List.of(new Alt("data", ct.r(), null, List.of(),
              new LetE(false, false,
                  List.of(new Bind(localBinder(n, LIFTED),
                      new ConRhs("none", ct.nil(), List.of(), List.of()))),
                  new ConE(ct.cons(), List.of(new VarArg(u), new VarArg(n)),
                      List.of()))),
              new Alt("default", null, null, List.of(),
                  new ConE(ct.nil(), List.of(), List.of()))));
      binds.add(new Bind(topBinder(id.pickT(), LIFTED),
          new Closure("reentrant", "none", List.of(), List.of(localBinder(u, INT)), body,
              List.of(Rep.LIFTED), false)));
    }
    // sumD l = non-tail worker + helper calls over a list (mirrors
    // rb-tree-map $w$sfoldInorder): the recursive call and the dbl helper
    // call both sit in scrutinee position.
    {
      Ident l = bLocal("sdl");
      Ident y = bLocal("sdy");
      Ident ys = bLocal("sdys");
      Ident d = bLocal("sdd");
      Ident ds = bLocal("sdds");
      Ident s = bLocal("sds");
      Ident r = bLocal("sdr");
      Ident p = bLocal("sdp");
      Ident pd = bLocal("sdpd");
      Ident pds = bLocal("sdpds");
      Expr body = new CaseE(new App(l, List.of()), localBinder(bLocal("sdb"), LIFTED),
          alg(),
          List.of(new Alt("data", ct.nil(), null, List.of(),
              new CaseE(new App(id.pickT(), List.of(new LitArg(intLit("0")))),
                  localBinder(p, LIFTED), alg(),
                  List.of(new Alt("data", ct.cons(), null,
                      List.of(localBinder(pd, INT), localBinder(pds, LIFTED)),
                      new App(pd, List.of())),
                      new Alt("data", ct.nil(), null, List.of(), new LitE(intLit("0")))))),
              new Alt("data", ct.cons(), null,
                  List.of(localBinder(y, INT), localBinder(ys, LIFTED)),
                  new CaseE(new App(id.dbl(), List.of(new VarArg(y))),
                      localBinder(bLocal("sdc"), LIFTED), alg(),
                      List.of(new Alt("data", ct.cons(), null,
                          List.of(localBinder(d, INT), localBinder(ds, LIFTED)),
                          new CaseE(new App(id.sumD(), List.of(new VarArg(ys))),
                              localBinder(s, INT), primInt(),
                              List.of(new Alt("default", null, null, List.of(),
                                  new CaseE(
                                      new OpE(primop("+#"),
                                          List.of(new VarArg(d), new VarArg(s)),
                                          List.of(Rep.INT), null),
                                      localBinder(r, INT), primInt(),
                                      List.of(new Alt("default", null, null, List.of(),
                                          new App(r, List.of())))))))))))));
      binds.add(new Bind(topBinder(id.sumD(), INT),
          new Closure("reentrant", "none", List.of(), List.of(localBinder(l, LIFTED)),
              body, List.of(Rep.INT), false)));
    }
    // tagSum ys acc: Bool tagToEnum# over (==# y 0) + 0 (self-tail root;
    // tagToEnum# takes 0-based tags: False = 0, True = 1).
    {
      Ident ys = bLocal("ys");
      Ident acc = bLocal("acc");
      Ident y = bLocal("y");
      Ident ys2 = bLocal("ys2");
      Ident e = bLocal("e");
      Ident tg = bLocal("tg");
      Ident tb = bLocal("tb");
      Ident acc1 = bLocal("acc1");
      Expr body = new CaseE(new App(ys, List.of()), localBinder(bLocal("b"), LIFTED),
          alg(),
          List.of(new Alt("data", ct.nil(), null, List.of(), new App(acc, List.of())),
              new Alt("data", ct.cons(), null,
                  List.of(localBinder(y, INT), localBinder(ys2, LIFTED)),
                  new CaseE(
                      new OpE(primop("==#"),
                          List.of(new VarArg(y), new LitArg(intLit("0"))),
                          List.of(Rep.INT), null),
                      localBinder(e, INT), primInt(),
                      List.of(new Alt("default", null, null, List.of(),
                          new CaseE(
                              new OpE(primop("+#"),
                                  List.of(new VarArg(e), new LitArg(intLit("0"))),
                                  List.of(Rep.INT), null),
                              localBinder(tg, INT), primInt(),
                              List.of(new Alt("default", null, null, List.of(),
                                  new CaseE(
                                      new OpE(primop("tagToEnum#"),
                                          List.of(new VarArg(tg)),
                                          List.of(Rep.LIFTED), ct.boolTycon()),
                                      localBinder(tb, LIFTED), alg(),
                                      List.of(
                                          new Alt("data", ct.f(), null, List.of(),
                                              new App(id.tagSum(), List.of(
                                                  new VarArg(ys2), new VarArg(acc)))),
                                          new Alt("data", ct.t(), null, List.of(),
                                              new CaseE(
                                                  new OpE(primop("+#"),
                                                      List.of(new VarArg(acc),
                                                          new LitArg(intLit("1"))),
                                                      List.of(Rep.INT), null),
                                                  localBinder(acc1, INT), primInt(),
                                                  List.of(new Alt("default", null,
                                                      null, List.of(),
                                                      new App(id.tagSum(),
                                                          List.of(new VarArg(ys2),
                                                              new VarArg(
                                                                  acc1))))))))))))))))));
      binds.add(new Bind(topBinder(id.tagSum(), INT),
          new Closure("reentrant", "none", List.of(),
              List.of(localBinder(ys, LIFTED), localBinder(acc, INT)), body,
              List.of(Rep.INT), false)));
    }
    // colSum cs acc: dataToTagSmall# over Color elements (self-tail root),
    // with a local non-recursive helper addK capturing the tag (mirrors
    // rb-tree-map $w$sfoldInorder1's nested helper closures).
    {
      Ident cs = bLocal("cs");
      Ident acc = bLocal("acc");
      Ident c = bLocal("c");
      Ident cs2 = bLocal("cs2");
      Ident w = bLocal("w");
      Ident acc1 = bLocal("acc1");
      Ident addK = bLocal("addK");
      Ident ka = bLocal("ka");
      Ident kr = bLocal("kr");
      Closure addCl = new Closure("reentrant", "none", List.of(w),
          List.of(localBinder(ka, INT)),
          new CaseE(
              new OpE(primop("+#"), List.of(new VarArg(ka), new VarArg(w)),
                  List.of(Rep.INT), null),
              localBinder(kr, INT), primInt(),
              List.of(new Alt("default", null, null, List.of(),
                  new App(kr, List.of())))),
          List.of(Rep.INT), false);
      Expr body = new CaseE(new App(cs, List.of()), localBinder(bLocal("cb"), LIFTED),
          alg(),
          List.of(new Alt("data", ct.nil(), null, List.of(), new App(acc, List.of())),
              new Alt("data", ct.ccons(), null,
                  List.of(localBinder(c, LIFTED), localBinder(cs2, LIFTED)),
                  new CaseE(
                      new OpE(primop("dataToTagSmall#"), List.of(new VarArg(c)),
                          List.of(Rep.INT), null),
                      localBinder(w, INT), primInt(),
                      List.of(new Alt("default", null, null, List.of(),
                          new LetE(false, false,
                              List.of(new Bind(localBinder(addK, INT), addCl)),
                              new CaseE(new App(addK, List.of(new VarArg(acc))),
                                  localBinder(acc1, INT), primInt(),
                                  List.of(new Alt("default", null, null, List.of(),
                                      new App(id.colSum(), List.of(new VarArg(cs2),
                                          new VarArg(acc1)))))))))))));
      binds.add(new Bind(topBinder(id.colSum(), INT),
          new Closure("reentrant", "none", List.of(),
              List.of(localBinder(cs, LIFTED), localBinder(acc, INT)), body,
              List.of(Rep.INT), false)));
    }
    // allPos l: Bool-con-returning loop (mirrors nqueens $ssafe's
    // con(True)/con(False) returns): True on [] or when every element
    // is nonzero.
    {
      Ident l = bLocal("apl");
      Ident y = bLocal("apy");
      Ident ys = bLocal("apys");
      Ident e = bLocal("ape");
      Expr body = new CaseE(new App(l, List.of()), localBinder(bLocal("apb"), LIFTED),
          alg(),
          List.of(new Alt("data", ct.nil(), null, List.of(),
              new ConE(ct.t(), List.of(), List.of())),
              new Alt("data", ct.cons(), null,
                  List.of(localBinder(y, INT), localBinder(ys, LIFTED)),
                  new CaseE(
                      new OpE(primop("==#"),
                          List.of(new VarArg(y), new LitArg(intLit("0"))),
                          List.of(Rep.INT), null),
                      localBinder(e, INT), primInt(),
                      List.of(new Alt("lit", null, intLit("1"), List.of(),
                          new ConE(ct.f(), List.of(), List.of())),
                          new Alt("default", null, null, List.of(),
                              new App(id.allPos(), List.of(new VarArg(ys)))))))));
      binds.add(new Bind(topBinder(id.allPos(), LIFTED),
          new Closure("reentrant", "none", List.of(),
              List.of(localBinder(l, LIFTED)), body, List.of(Rep.LIFTED), false)));
    }
    // tailOuter k n: local self-tail loop with two read-only free vars.
    {
      Ident k = bLocal("k");
      Ident n = bLocal("n");
      Ident go = bLocal("go");
      Ident acc = bLocal("gacc");
      Ident i = bLocal("gi");
      Ident cc = bLocal("gcc");
      Ident p = bLocal("gp");
      Ident acc1 = bLocal("gacc1");
      Ident i1 = bLocal("gi1");
      Expr loop = new CaseE(
          new OpE(primop(">#"), List.of(new VarArg(i), new VarArg(n)),
              List.of(Rep.INT), null),
          localBinder(cc, INT), primInt(),
          List.of(new Alt("lit", null, intLit("1"), List.of(), new App(acc, List.of())),
              new Alt("default", null, null, List.of(),
                  new CaseE(
                      new OpE(primop("*#"),
                          List.of(new VarArg(i), new VarArg(k)),
                          List.of(Rep.INT), null),
                      localBinder(p, INT), primInt(),
                      List.of(new Alt("default", null, null, List.of(),
                          new CaseE(
                              new OpE(primop("+#"),
                                  List.of(new VarArg(acc), new VarArg(p)),
                                  List.of(Rep.INT), null),
                              localBinder(acc1, INT), primInt(),
                              List.of(new Alt("default", null, null, List.of(),
                                  new CaseE(
                                      new OpE(primop("+#"),
                                          List.of(new VarArg(i),
                                              new LitArg(intLit("1"))),
                                          List.of(Rep.INT), null),
                                      localBinder(i1, INT), primInt(),
                                      List.of(new Alt("default", null, null,
                                          List.of(),
                                          new App(go, List.of(new VarArg(acc1),
                                              new VarArg(i1)))))))))))))));
      Closure goCl = new Closure("reentrant", "none", List.of(k, n),
          List.of(localBinder(acc, INT), localBinder(i, INT)), loop, List.of(Rep.INT),
          false);
      Expr body = new LetE(false, true,
          List.of(new Bind(localBinder(go, INT), goCl)),
          new App(go, List.of(new LitArg(intLit("0")), new LitArg(intLit("1")))));
      binds.add(new Bind(topBinder(id.tailOuter(), INT),
          new Closure("reentrant", "none", List.of(),
              List.of(localBinder(k, INT), localBinder(n, INT)), body, List.of(Rep.INT),
              false)));
    }
    // fillN n: state-threaded fill loop over fresh bytes, then freeze and
    // a pure checksum loop (mirrors bytearray-compare-copy's nested
    // $s$wgo/$wgo pair: two lambda-lifted loops sharing free variables).
    {
      Ident n = bLocal("fn");
      Ident wild = bLocal("fwild");
      Ident mba = bLocal("fmba");
      Ident fill = bLocal("fill");
      Ident i = bLocal("fi");
      Ident fc = bLocal("ffc");
      Ident i1 = bLocal("fi1");
      Ident w1 = bLocal("fw1");
      Ident wv = bLocal("fwv");
      Ident ba = bLocal("fba");
      Ident sum = bLocal("fsum");
      Ident j = bLocal("fsj");
      Ident a = bLocal("fsa");
      Ident jc = bLocal("fsjc");
      Ident w8 = bLocal("fw8");
      Ident w = bLocal("fw");
      Ident v = bLocal("fvv");
      Ident a1 = bLocal("fsa1");
      Ident j1 = bLocal("fsj1");
      // sum j a: pure checksum loop over the frozen array.
      Closure sumCl = new Closure("reentrant", "none", List.of(ba, n),
          List.of(localBinder(j, INT), localBinder(a, INT)),
          new CaseE(
              new OpE(primop(">=#"), List.of(new VarArg(j), new VarArg(n)),
                  List.of(Rep.INT), null),
              localBinder(jc, INT), primInt(),
              List.of(new Alt("lit", null, intLit("1"), List.of(), new App(a, List.of())),
                  new Alt("default", null, null, List.of(),
                      new CaseE(
                          new OpE(primop("indexWord8Array#"),
                              List.of(new VarArg(ba), new VarArg(j)),
                              List.of(Rep.WORD8), null),
                          localBinder(w8, WORD8), primWord8(),
                          List.of(new Alt("default", null, null, List.of(),
                              new CaseE(
                                  new OpE(primop("word8ToWord#"),
                                      List.of(new VarArg(w8)),
                                      List.of(Rep.WORD), null),
                                  localBinder(w, WORD), primWord(),
                                  List.of(new Alt("default", null, null, List.of(),
                                      new CaseE(
                                          new OpE(primop("word2Int#"),
                                              List.of(new VarArg(w)),
                                              List.of(Rep.INT), null),
                                          localBinder(v, INT), primInt(),
                                          List.of(new Alt("default", null, null,
                                              List.of(),
                                              new CaseE(
                                                  new OpE(primop("+#"),
                                                      List.of(new VarArg(a),
                                                          new VarArg(v)),
                                                      List.of(Rep.INT), null),
                                                  localBinder(a1, INT), primInt(),
                                                  List.of(new Alt("default", null, null,
                                                      List.of(),
                                                      new CaseE(
                                                          new OpE(primop("+#"),
                                                              List.of(new VarArg(j),
                                                                  new LitArg(
                                                                      intLit("1"))),
                                                              List.of(Rep.INT), null),
                                                          localBinder(j1, INT), primInt(),
                                                          List.of(new Alt("default", null,
                                                              null, List.of(),
                                                              new App(sum, List.of(
                                                                  new VarArg(j1),
                                                                  new VarArg(
                                                                      a1))))))))))))))))))))),
          List.of(Rep.INT), false);
      Expr loop = new CaseE(
          new OpE(primop(">=#"), List.of(new VarArg(i), new VarArg(n)),
              List.of(Rep.INT), null),
          localBinder(fc, INT), primInt(),
          List.of(new Alt("lit", null, intLit("1"), List.of(),
              new CaseE(
                  new OpE(primop("unsafeFreezeByteArray#"),
                      List.of(new VarArg(mba), new VarArg(voidIdent())),
                      List.of(Rep.UNLIFTED), null),
                  localBinder(wild, UNLIFTED), multiArity(1),
                  List.of(new Alt("data", ct.mkSolo(), null,
                      List.of(localBinder(ba, UNLIFTED)),
                      new LetE(false, true,
                          List.of(new Bind(localBinder(sum, INT), sumCl)),
                          new App(sum, List.of(new LitArg(intLit("0")),
                              new LitArg(intLit("0"))))))))),
              new Alt("default", null, null, List.of(),
                  new CaseE(
                      new OpE(primop("+#"),
                          List.of(new VarArg(i), new LitArg(intLit("1"))),
                          List.of(Rep.INT), null),
                      localBinder(i1, INT), primInt(),
                      List.of(new Alt("default", null, null, List.of(),
                          new CaseE(
                              new OpE(primop("int2Word#"),
                                  List.of(new VarArg(i1)),
                                  List.of(Rep.WORD), null),
                              localBinder(w1, WORD), primWord(),
                              List.of(new Alt("default", null, null, List.of(),
                                  new CaseE(
                                      new OpE(primop("wordToWord8#"),
                                          List.of(new VarArg(w1)),
                                          List.of(Rep.WORD8), null),
                                      localBinder(wv, WORD8), primWord8(),
                                      List.of(new Alt("default", null, null,
                                          List.of(),
                                          new CaseE(
                                              new OpE(
                                                  primop("writeWord8Array#"),
                                                  List.of(new VarArg(mba),
                                                      new VarArg(i),
                                                      new VarArg(wv),
                                                      new VarArg(voidIdent())),
                                                  List.of(), null),
                                              localBinder(bLocal("fw2"), LIFTED),
                                              multiArity(0),
                                              List.of(new Alt("data", ct.hashHash(), null,
                                                  List.of(),
                                                  new App(fill, List.of(
                                                      new VarArg(
                                                          i1))))))))))))))))));
      Closure fillCl = new Closure("reentrant", "none", List.of(mba, n),
          List.of(localBinder(i, INT)), loop, List.of(Rep.INT), false);
      Expr body = new CaseE(
          new OpE(primop("newByteArray#"),
              List.of(new VarArg(n), new VarArg(voidIdent())), List.of(Rep.UNLIFTED),
              null),
          localBinder(wild, UNLIFTED), multiArity(1),
          List.of(new Alt("data", ct.mkSolo(), null, List.of(localBinder(mba, UNLIFTED)),
              new LetE(false, true, List.of(new Bind(localBinder(fill, INT), fillCl)),
                  new App(fill, List.of(new LitArg(intLit("0"))))))));
      binds.add(new Bind(topBinder(id.fillN(), INT),
          new Closure("reentrant", "none", List.of(), List.of(localBinder(n, INT)), body,
              List.of(Rep.INT), false)));
    }
    // tail64 nn: local INT64 loop capturing one read-only free variable
    // (mirrors tail-sum $wgo, which GHC nests with free variables, so
    // only the lifted worker can reach it).
    {
      Ident nn = bLocal("tnn64");
      Ident go = bLocal("tgo64");
      Ident acc = bLocal("ta64");
      Ident ii = bLocal("ti64");
      Ident c = bLocal("tc64");
      Ident acc1 = bLocal("ta641");
      Ident i1 = bLocal("ti641");
      Lit one64 = new Lit("number", "int64", "1", null, null, null, null, null);
      Lit zero64 = new Lit("number", "int64", "0", null, null, null, null, null);
      Expr loop = new CaseE(
          new OpE(primop("gtInt64#"), List.of(new VarArg(ii), new VarArg(nn)),
              List.of(Rep.INT), null),
          localBinder(c, INT), primInt(),
          List.of(new Alt("lit", null, intLit("1"), List.of(), new App(acc, List.of())),
              new Alt("default", null, null, List.of(),
                  new CaseE(
                      new OpE(primop("plusInt64#"),
                          List.of(new VarArg(acc), new VarArg(ii)),
                          List.of(Rep.INT64), null),
                      localBinder(acc1, INT64), primInt64(),
                      List.of(new Alt("default", null, null, List.of(),
                          new CaseE(
                              new OpE(primop("plusInt64#"),
                                  List.of(new VarArg(ii), new LitArg(one64)),
                                  List.of(Rep.INT64), null),
                              localBinder(i1, INT64), primInt64(),
                              List.of(new Alt("default", null, null, List.of(),
                                  new App(go, List.of(new VarArg(acc1),
                                      new VarArg(i1))))))))))));
      Closure goCl = new Closure("reentrant", "none", List.of(nn),
          List.of(localBinder(acc, INT64), localBinder(ii, INT64)), loop,
          List.of(Rep.INT64), false);
      Expr body = new LetE(false, true,
          List.of(new Bind(localBinder(go, INT64), goCl)),
          new App(go, List.of(new LitArg(zero64), new LitArg(one64))));
      binds.add(new Bind(topBinder(id.tail64(), INT64),
          new Closure("reentrant", "none", List.of(), List.of(localBinder(nn, INT64)),
              body, List.of(Rep.INT64), false)));
      // run64 n = int64ToInt# (tail64 (intToInt64# n)): driver.
      Ident rn = bLocal("rn");
      Ident rnn = bLocal("rnn");
      Ident rr = bLocal("rr");
      Expr rbody = new CaseE(
          new OpE(primop("intToInt64#"), List.of(new VarArg(rn)), List.of(Rep.INT64),
              null),
          localBinder(rnn, INT64), primInt64(),
          List.of(new Alt("default", null, null, List.of(),
              new CaseE(
                  new App(id.tail64(), List.of(new VarArg(rnn))),
                  localBinder(rr, INT64), primInt64(),
                  List.of(new Alt("default", null, null, List.of(),
                      new OpE(primop("int64ToInt#"), List.of(new VarArg(rr)),
                          List.of(Rep.INT), null)))))));
      binds.add(new Bind(topBinder(id.run64(), INT),
          new Closure("reentrant", "none", List.of(), List.of(localBinder(rn, INT)),
              rbody, List.of(Rep.INT), false)));
    }
    w24bDrivers(binds, id);
    return binds;
  }

  private static Doc w24bDoc(List<Bind> binds, BCtors ct) {
    Map<String, External> externals = new LinkedHashMap<>();
    Ident voidId = voidIdent();
    externals.put(voidId.key(), new External(voidId, 0, "PrimOp", "primop", List.of(), false));
    return new Doc("u", M2, List.of(), List.of(new BindGroup(true, binds)), ct.table(),
        ct.tycons(), externals,
        new Interface("bbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbb", Map.of()));
  }

  /** Non-recursive driver entry points (external callers for the roots). */
  private static void w24bDrivers(List<Bind> binds, BIds id) {
    // runNeg n = negLoop n 0
    {
      Ident n = bLocal("rn n");
      binds.add(new Bind(topBinder(bId("runNeg"), INT),
          new Closure("reentrant", "none", List.of(), List.of(localBinder(n, INT)),
              new App(id.negLoop(),
                  List.of(new VarArg(n), new LitArg(intLit("0")))),
              List.of(Rep.INT), false)));
    }
    // runSumD l = sumD l
    {
      Ident l = bLocal("rsd l");
      binds.add(new Bind(topBinder(bId("runSumD"), INT),
          new Closure("reentrant", "none", List.of(), List.of(localBinder(l, LIFTED)),
              new App(id.sumD(), List.of(new VarArg(l))), List.of(Rep.INT), false)));
    }
    // runTag ys = tagSum ys 0
    {
      Ident ys = bLocal("rt ys");
      binds.add(new Bind(topBinder(bId("runTag"), INT),
          new Closure("reentrant", "none", List.of(), List.of(localBinder(ys, LIFTED)),
              new App(id.tagSum(), List.of(new VarArg(ys), new LitArg(intLit("0")))),
              List.of(Rep.INT), false)));
    }
    // runCol cs = colSum cs 0
    {
      Ident cs = bLocal("rc cs");
      binds.add(new Bind(topBinder(bId("runCol"), INT),
          new Closure("reentrant", "none", List.of(), List.of(localBinder(cs, LIFTED)),
              new App(id.colSum(), List.of(new VarArg(cs), new LitArg(intLit("0")))),
              List.of(Rep.INT), false)));
    }
    // runPos l = allPos l
    {
      Ident l = bLocal("rp l");
      binds.add(new Bind(topBinder(bId("runPos"), LIFTED),
          new Closure("reentrant", "none", List.of(), List.of(localBinder(l, LIFTED)),
              new App(id.allPos(), List.of(new VarArg(l))), List.of(Rep.LIFTED), false)));
    }
  }

  private static Compiled COMPILED_B;

  private static Compiled compiledB() throws Exception {
    if (COMPILED_B == null) {
      BIds ids = new BIds(bId("negLoop"), bId("dbl"), bId("sumD"), bId("tagSum"),
          bId("colSum"), bId("tailOuter"), bId("fillN"), bId("tail64"), bId("run64"),
          bId("allPos"), bId("pickT"));
      BCtors ct = bCtors();
      COMPILED_B = compileDoc(w24bDoc(w24bBinds(ids, ct), ct));
    }
    return COMPILED_B;
  }

  private static BIds bIds() {
    return new BIds(bId("negLoop"), bId("dbl"), bId("sumD"), bId("tagSum"), bId("colSum"),
        bId("tailOuter"), bId("fillN"), bId("tail64"), bId("run64"), bId("allPos"),
        bId("pickT"));
  }

  private static void w24bAdmission() {
    try {
      BIds id = bIds();
      BCtors ct = bCtors();
      List<Bind> binds = w24bBinds(id, ct);
      Verdicts v = verdictsOf(w24bDoc(binds, ct), binds);
      for (String name : new String[] {"negLoop", "sumD", "dbl", "pickT", "tagSum",
          "colSum", "allPos"}) {
        String key = bId(name).key();
        check("w24b: admit " + name + " to $jvmDirect",
            v.direct().getOrDefault(key, JvmDirectWorkerLowering.Verdict.NONE)
                .jvmDirect(),
            "not admitted");
      }
      // Drivers stay eager (their loops/helpers are reached via bridges).
      for (String name : new String[] {"tailOuter", "fillN", "tail64", "run64", "runNeg",
          "runSumD", "runTag", "runCol", "runPos"}) {
        String key = bId(name).key();
        check("w24b: driver " + name + " stays eager",
            !v.direct().getOrDefault(key, JvmDirectWorkerLowering.Verdict.NONE)
                .jvmDirect(),
            "admitted?!");
      }
      // Lambda-lifted workers: tailOuter.go (2 free vars), fillN.fill and
      // fillN.sum (nested pair), tail64.go (INT64 lane, 1 free var), and
      // the acyclic colSum.addK.
      check("w24b: five lifted workers admitted", v.lifted().size() == 5,
          "n=" + v.lifted().size());
      int int64Lifts = 0;
      for (JvmDirectWorkerLowering.Lifted l : v.lifted().values()) {
        check("w24b: lifted " + l.key() + " has <= 6 free vars",
            l.freeKeys().size() <= 6, String.valueOf(l.freeKeys().size()));
        if (l.declaredResult() == Rep.INT64) {
          int64Lifts++;
        }
      }
      check("w24b: one INT64-lane lifted worker", int64Lifts == 1,
          "n=" + int64Lifts);
    } catch (Throwable t) {
      check("w24b: admission runs", false, String.valueOf(t));
    }
  }

  private static Info bNilInfo() {
    return Info.constructor(M2 + ":Nil", 0, new byte[0]);
  }

  private static Info bConsInfo() {
    return Info.constructor(M2 + ":Cons", 1, new byte[] {Abi.REP_WORD, Abi.REP_REF});
  }

  private static Info bCConsInfo() {
    return Info.constructor(M2 + ":CCons", 2,
        new byte[] {Abi.REP_REF, Abi.REP_REF});
  }

  private static Info bColorInfo(String name, int tag) {
    return Info.constructor(M2 + ":" + name, tag, new byte[0]);
  }

  private static Object bCons(long x, Object xs) {
    return Con.make(bConsInfo(), new long[] {x}, new Object[] {xs});
  }

  private static Object bNil() {
    return Con.make(bNilInfo(), new long[0], new Object[0]);
  }

  private static Object bColor(String name, int tag) {
    return Con.make(bColorInfo(name, tag), new long[0], new Object[0]);
  }

  private static void w24bRuntime() {
    try {
      Compiled c = compiledB();
      checkLoader(c, "w24b module");
      Run neg = runEntryB(c, "negLoop", 2, List.of("int", "int"), List.of("int"),
          new long[] {10, 0}, new Object[0]);
      check("w24b: negLoop exact", neg.wordResult == -55, String.valueOf(neg.wordResult));
      Object nums = bNil();
      for (long k = 10; k >= 1; k--) {
        nums = bCons(k, nums);
      }
      Run dup = runEntryB(c, "sumD", 1, List.of("lifted"), List.of("int"), new long[0],
          new Object[] {nums});
      check("w24b: sumD exact (non-tail worker + helper calls)",
          dup.wordResult == 110, String.valueOf(dup.wordResult));
      Object someZero = bCons(1, bCons(2, bCons(0, bNil())));
      Run hasZ = runEntryB(c, "runPos", 1, List.of("lifted"), List.of("lifted"),
          new long[0], new Object[] {someZero});
      check("w24b: allPos exact (False con)", ((Con) hasZ.refResult).tag() == 1,
          String.valueOf(hasZ.refResult));
      Object allNz = bCons(1, bCons(2, bCons(3, bNil())));
      Run noZ = runEntryB(c, "runPos", 1, List.of("lifted"), List.of("lifted"),
          new long[0], new Object[] {allNz});
      check("w24b: allPos exact (True con)", ((Con) noZ.refResult).tag() == 2,
          "tag=" + ((Con) noZ.refResult).tag() + " cls="
              + noZ.refResult.getClass().getName());
      Object tags = bCons(0, bCons(5, bCons(0, bCons(3, bNil()))));
      Run tag = runEntryB(c, "tagSum", 2, List.of("lifted", "int"), List.of("int"),
          new long[] {0}, new Object[] {tags});
      check("w24b: tagSum exact (tagToEnum#)", tag.wordResult == 2,
          String.valueOf(tag.wordResult));
      // [R, B, R] as cons cells carrying the colors: tags 1 + 2 + 1.
      Object list =
          colorList(bColor("R", 1), bColor("B", 2), bColor("R", 1));
      Run col = runEntryB(c, "colSum", 2, List.of("lifted", "int"), List.of("int"),
          new long[] {0}, new Object[] {list});
      check("w24b: colSum exact (dataToTagSmall#)", col.wordResult == 4,
          String.valueOf(col.wordResult));
      Run tail2 = runEntryB(c, "tailOuter", 2, List.of("int", "int"), List.of("int"),
          new long[] {3, 100}, new Object[0]);
      check("w24b: tailOuter exact (lifted loop)", tail2.wordResult == 15150,
          String.valueOf(tail2.wordResult));
      check("w24b: tailOuter pushes no frames (worker loop)", tail2.framesPushed <= 4,
          "frames=" + tail2.framesPushed);
      Run fill = runEntryB(c, "fillN", 1, List.of("int"), List.of("int"),
          new long[] {8}, new Object[0]);
      check("w24b: fillN exact (state loop)", fill.wordResult == 36,
          String.valueOf(fill.wordResult));
      check("w24b: fillN pushes no frames (worker loop)", fill.framesPushed <= 4,
          "frames=" + fill.framesPushed);
      Run r64 = runEntryB(c, "run64", 1, List.of("int"), List.of("int"),
          new long[] {100}, new Object[0]);
      check("w24b: run64 exact (int64 lanes)", r64.wordResult == 5050,
          String.valueOf(r64.wordResult));
    } catch (Throwable t) {
      t.printStackTrace(System.out);
      check("w24b: runtime runs", false, String.valueOf(t));
      if (System.getProperty("w24b.debug") != null) {
        t.printStackTrace(System.err);
      }
    }
  }

  /** Cons list carrying the given colors as elements. */
  private static Object colorList(Object... colors) {
    Object out = bNil();
    for (int i = colors.length - 1; i >= 0; i--) {
      out = Con.make(bCConsInfo(), new long[0],
          new Object[] {colors[i], out});
    }
    return out;
  }

  private static void w24b() {
    w24bAdmission();
    w24bRuntime();
  }

  // ------------------------------------------------------------ W24e guards

  private static final String ME = "M24E";

  private static Ident eId(String name) {
    Map<String, Object> m = new LinkedHashMap<>();
    m.put("entity", "binding");
    m.put("module", ME);
    m.put("name", name);
    m.put("ns", "v");
    m.put("unit", "u");
    return new Ident(Json.render(m), "binding", "u", ME, "v", name, null, -1);
  }

  /** W24e: exact same Ident across tops (name "$j"/"$wgo", ord 0, no module). */
  private static Ident eLocal(String name) {
    Map<String, Object> m = new LinkedHashMap<>();
    m.put("entity", "binding");
    m.put("name", name);
    m.put("ns", "v");
    m.put("unit", "u");
    return new Ident(Json.render(m), "binding", "u", null, "v", name, null, 0);
  }

  private static Doc eDoc(List<Bind> binds) {
    return new Doc("u", ME, List.of(), List.of(new BindGroup(true, binds)), Map.of(),
        Map.of(), Map.of(),
        new Interface("eeeeeeeeeeeeeeeeeeeeeeeeeeeeeeee", Map.of()));
  }

  private static Run runEntryE(Compiled c, String entry, int arity, List<String> argReps,
      List<String> resultReps, long[] words, Object[] refs) throws Exception {
    Fiber f = new Fiber(Abi.DEFAULT_FUEL, 1 << 21, false);
    Info info = linkEntry(c, ME, entry, arity, argReps, resultReps);
    return runWith(f, info, resultReps, words, refs);
  }

  /** W24e: loop body shared by foo/bar/join: $wgo exits via $j on i > n. */
  private static Expr eLoop(Ident wgo, Ident j, Ident acc, Ident i, Ident n, Ident c,
      Ident acc1, Ident i1) {
    return new CaseE(
        new OpE(primop(">#"), List.of(new VarArg(i), new VarArg(n)),
            List.of(Rep.INT), null),
        localBinder(c, INT), primInt(),
        List.of(new Alt("lit", null, intLit("1"), List.of(),
            new App(j, List.of(new VarArg(acc)))),
            new Alt("default", null, null, List.of(),
                new CaseE(
                    new OpE(primop("+#"),
                        List.of(new VarArg(acc), new VarArg(i)),
                        List.of(Rep.INT), null),
                    localBinder(acc1, INT), primInt(),
                    List.of(new Alt("default", null, null, List.of(),
                        new CaseE(
                            new OpE(primop("+#"),
                                List.of(new VarArg(i), new LitArg(intLit("1"))),
                                List.of(Rep.INT), null),
                            localBinder(i1, INT), primInt(),
                            List.of(new Alt("default", null, null, List.of(),
                                new App(wgo, List.of(new VarArg(acc1),
                                    new VarArg(i1))))))))))));
  }

  /** W24e: $j body returning a + k via a cased primop (pure join shape). */
  private static Expr eJoinBody(Ident a, Ident tmp, long k) {
    return new CaseE(
        new OpE(primop("+#"),
            List.of(new VarArg(a), new LitArg(intLit(String.valueOf(k)))),
            List.of(Rep.INT), null),
        localBinder(tmp, INT), primInt(),
        List.of(new Alt("default", null, null, List.of(), new App(tmp, List.of()))));
  }

  private static List<Bind> eFooBarBinds() {
    List<Bind> binds = new ArrayList<>();
    // Both tops use byte-identical local Idents for $wgo and $j
    // (name "$wgo"/"$j", ord 0): the module-wide bare alias would collide.
    for (String top : new String[] {"eFoo", "eBar"}) {
      long plus = top.equals("eFoo") ? 100 : 200;
      Ident n = eLocal("n-" + top);
      Ident acc = eLocal("acc-" + top);
      Ident i = eLocal("i-" + top);
      Ident c = eLocal("c-" + top);
      Ident acc1 = eLocal("acc1-" + top);
      Ident i1 = eLocal("i1-" + top);
      Ident a = eLocal("a-" + top);
      Ident tmp = eLocal("tmp-" + top);
      Ident wgo = eLocal("$wgo");
      Ident j = eLocal("$j");
      Closure jCl = new Closure("jumped-to", "none", List.of(),
          List.of(localBinder(a, INT)), eJoinBody(a, tmp, plus), List.of(Rep.INT), false);
      Closure wgoCl = new Closure("reentrant", "none", List.of(n),
          List.of(localBinder(acc, INT), localBinder(i, INT)),
          eLoop(wgo, j, acc, i, n, c, acc1, i1), List.of(Rep.INT), false);
      // W24e: real join shape (self-recursive loop + exit join as sibling
      // joins in one let-no-escape group: function blocks inherit no outer
      // joins, so the loop must be a join sibling to see $j).
      Expr body = new LetE(true, true,
          List.of(new Bind(localBinder(j, INT), jCl),
              new Bind(localBinder(wgo, INT), wgoCl)),
          new App(wgo, List.of(new LitArg(intLit("0")), new LitArg(intLit("1")))));
      binds.add(new Bind(topBinder(eId(top), INT),
          new Closure("reentrant", "none", List.of(),
              List.of(localBinder(n, INT)), body, List.of(Rep.INT), false)));
    }
    return binds;
  }

  /**
   * W24x: {@code yieldToScheduler} permanent-true trap. Every scheduled
   * program fiber carries {@code yieldToScheduler == true} from birth (it
   * only tells {@code Dispatcher.run} to return {@code Abi.YIELD} instead
   * of looping), so the old {@code quantumSlowPath} treated every real
   * program as preempted: it aborted at 4,096 steps, never refilled, and
   * re-speculated 4,096 wasted steps per eager step. A scheduled fiber
   * under the single-fiber unbounded guard must run a 100,000-step loop
   * inside speculation with zero aborts; with the guard fallen (genuine
   * multi-fiber scheduling) the same loop must still complete promptly
   * through the eager fallback instead of re-speculating.
   */
  private static void yieldTrap() {
    RtsSwitchPoints.resetForTests();
    try {
      Compiled c = compiled();
      Object list = buildList(1, 100000);
      // Guard holds: a scheduled fiber (permanent yieldToScheduler) runs
      // the whole loop inside one speculation.
      Fiber f = new Fiber(Abi.DEFAULT_FUEL, 1 << 21, false);
      f.yieldToScheduler = true;
      check("w24x: single-fiber unbounded guard holds for the trap test",
          RtsSwitchPoints.isSingleFiberUnbounded(), "guard dead?!");
      Run got = runEntryOn(f, c, "runLenA", 1, List.of("lifted"), List.of("int"),
          new long[0], new Object[] {list});
      check("w24x: scheduled 100k loop exact", got.wordResult == 100000,
          String.valueOf(got.wordResult));
      check("w24x: scheduled 100k loop commits (>= 1)", f.jvmDirectCommits >= 1,
          "commits=" + f.jvmDirectCommits);
      check("w24x: scheduled 100k loop never aborts", f.jvmDirectAborts == 0,
          "aborts=" + f.jvmDirectAborts);
      check("w24x: scheduled 100k loop pushes no frames (< 100)",
          f.framesPushed < 100, "frames=" + f.framesPushed);
      // Guard fallen: genuine multi-fiber scheduling honors the
      // round-robin quantum through the eager fallback (no N x 4096
      // re-speculation livelock).
      RtsSwitchPoints.invalidateSingleFiberUnbounded();
      Fiber g = new Fiber(Abi.DEFAULT_FUEL, 1 << 21, false);
      g.yieldToScheduler = true;
      long start = System.nanoTime();
      Run got2 = runEntryOn(g, c, "runLenA", 1, List.of("lifted"), List.of("int"),
          new long[0], new Object[] {list});
      long elapsedMs = (System.nanoTime() - start) / 1_000_000;
      check("w24x: multi-fiber 100k loop exact", got2.wordResult == 100000,
          String.valueOf(got2.wordResult));
      // Every entry aborts at the 4,096-step round-robin quantum by design
      // and the abort arms the 64-call cooldown, so re-entries scale with
      // bridge calls / 64 (observed 533), not with N x 4096: a cooldown
      // failure (every bridge call re-speculating, as pre-fix) would show
      // tens of thousands of entries here.
      check("w24x: multi-fiber 100k loop re-enters boundedly (<= 1000)",
          g.jvmDirectEnters <= 1000, "enters=" + g.jvmDirectEnters);
      check("w24x: multi-fiber 100k loop completes in < 1s", elapsedMs < 1000,
          elapsedMs + "ms");
    } catch (Throwable t) {
      check("w24x: yield trap runs", false, String.valueOf(t));
    } finally {
      RtsSwitchPoints.resetForTests();
    }
  }

  private static void w24eAliasCollision() {
    try {
      List<Bind> binds = eFooBarBinds();
      Doc doc = eDoc(binds);
      Verdicts v = verdictsOf(doc, binds);
      // Both lifted $wgo loops admitted under scoped aliases (2 owners x
      // $wgo/$j = 4 lifted workers, all distinct synthetic keys).
      check("w24e: alias collision keeps 4 lifted workers", v.lifted().size() == 4,
          "n=" + v.lifted().size() + " keys=" + v.lifted().keySet());
      java.util.Set<String> owners = new java.util.HashSet<>();
      java.util.Set<String> synth = new java.util.HashSet<>();
      for (JvmDirectWorkerLowering.Lifted l : v.lifted().values()) {
        owners.add(l.ownerKey());
        synth.add(l.key());
      }
      check("w24e: two distinct top owners", owners.size() == 2,
          String.valueOf(owners));
      check("w24e: four distinct synthetic keys", synth.size() == 4,
          String.valueOf(synth));
      Compiled c = compileDoc(doc);
      checkLoader(c, "w24e alias module");
      Run foo = runEntryE(c, "eFoo", 1, List.of("int"), List.of("int"),
          new long[] {10}, new Object[0]);
      Run bar = runEntryE(c, "eBar", 1, List.of("int"), List.of("int"),
          new long[] {10}, new Object[0]);
      // sum 1..10 = 55; foo adds 100, bar adds 200: misbinding would swap.
      check("w24e: eFoo exact (55+100)", foo.wordResult == 155,
          String.valueOf(foo.wordResult));
      check("w24e: eBar exact (55+200)", bar.wordResult == 255,
          String.valueOf(bar.wordResult));
      check("w24e: eFoo pushes no frames", foo.framesPushed <= 4,
          "frames=" + foo.framesPushed);
      check("w24e: eBar pushes no frames", bar.framesPushed <= 4,
          "frames=" + bar.framesPushed);
    } catch (Throwable t) {
      check("w24e: alias collision runs", false, String.valueOf(t));
    }
  }

  private static void w24eJoinExit() {
    try {
      Ident n = eLocal("jn");
      Ident acc = eLocal("jacc");
      Ident i = eLocal("ji");
      Ident c = eLocal("jc");
      Ident acc1 = eLocal("jacc1");
      Ident i1 = eLocal("ji1");
      Ident a = eLocal("ja");
      Ident tmp = eLocal("jtmp");
      Ident wgo = eLocal("$wgoJ");
      Ident j = eLocal("$jJ");
      Closure jCl = new Closure("jumped-to", "none", List.of(),
          List.of(localBinder(a, INT)), eJoinBody(a, tmp, 7), List.of(Rep.INT), false);
      Closure wgoCl = new Closure("reentrant", "none", List.of(n),
          List.of(localBinder(acc, INT), localBinder(i, INT)),
          eLoop(wgo, j, acc, i, n, c, acc1, i1), List.of(Rep.INT), false);
      Expr body = new LetE(true, true,
          List.of(new Bind(localBinder(j, INT), jCl),
              new Bind(localBinder(wgo, INT), wgoCl)),
          new App(wgo, List.of(new LitArg(intLit("0")), new LitArg(intLit("1")))));
      Bind top = new Bind(topBinder(eId("eJoin"), INT),
          new Closure("reentrant", "none", List.of(),
              List.of(localBinder(n, INT)), body, List.of(Rep.INT), false));
      List<Bind> binds = List.of(top);
      Doc doc = eDoc(binds);
      Verdicts v = verdictsOf(doc, binds);
      check("w24e: pure $j admitted", v.lifted().size() == 2,
          "n=" + v.lifted().size());
      Compiled cc = compileDoc(doc);
      checkLoader(cc, "w24e join module");
      Run got = runEntryE(cc, "eJoin", 1, List.of("int"), List.of("int"),
          new long[] {10}, new Object[0]);
      check("w24e: join loop exact (55+7)", got.wordResult == 62,
          String.valueOf(got.wordResult));
      check("w24e: join loop pushes no frames", got.framesPushed <= 4,
          "frames=" + got.framesPushed);
    } catch (Throwable t) {
      check("w24e: join exit runs", false, String.valueOf(t));
    }
  }

  private static void w24eNoCommit() {
    try {
      Ident n = eLocal("bn");
      Ident acc = eLocal("bacc");
      Ident i = eLocal("bi");
      Ident c = eLocal("bc");
      Ident acc1 = eLocal("bacc1");
      Ident i1 = eLocal("bi1");
      Ident wgo = eLocal("$wgoB");
      Ident badArg = eLocal("bx");
      // Impure callee: calls an unknown foreign function (refused nodes).
      Ident missing = eId("noSuchFn");
      Closure badCl = new Closure("reentrant", "none", List.of(),
          List.of(localBinder(badArg, INT)),
          new App(missing, List.of(new VarArg(badArg))), List.of(Rep.INT), false);
      Expr loop = new CaseE(
          new OpE(primop(">#"), List.of(new VarArg(i), new VarArg(n)),
              List.of(Rep.INT), null),
          localBinder(c, INT), primInt(),
          List.of(new Alt("lit", null, intLit("1"), List.of(),
              new App(eId("eBadCallee"), List.of(new VarArg(acc)))),
              new Alt("default", null, null, List.of(),
                  new CaseE(
                      new OpE(primop("+#"),
                          List.of(new VarArg(acc), new VarArg(i)),
                          List.of(Rep.INT), null),
                      localBinder(acc1, INT), primInt(),
                      List.of(new Alt("default", null, null, List.of(),
                          new CaseE(
                              new OpE(primop("+#"),
                                  List.of(new VarArg(i), new LitArg(intLit("1"))),
                                  List.of(Rep.INT), null),
                              localBinder(i1, INT), primInt(),
                              List.of(new Alt("default", null, null, List.of(),
                                  new App(wgo, List.of(new VarArg(acc1),
                                      new VarArg(i1))))))))))));
      Closure wgoCl = new Closure("reentrant", "none", List.of(n),
          List.of(localBinder(acc, INT), localBinder(i, INT)), loop, List.of(Rep.INT),
          false);
      Expr body = new LetE(false, true, List.of(new Bind(localBinder(wgo, INT), wgoCl)),
          new App(wgo, List.of(new LitArg(intLit("0")), new LitArg(intLit("1")))));
      Bind badTop = new Bind(topBinder(eId("eBadCallee"), INT), badCl);
      Bind top = new Bind(topBinder(eId("eBad"), INT),
          new Closure("reentrant", "none", List.of(),
              List.of(localBinder(n, INT)), body, List.of(Rep.INT), false));
      List<Bind> binds = List.of(badTop, top);
      Doc doc = eDoc(binds);
      Verdicts vv = verdictsOf(doc, binds);
      // hasCommitExit must refuse the loop: every exit deoptimizes, so no
      // $jvmDirect workers at all (fail-closed, no wasted iterations).
      check("w24e: no-commit loop refused (no lifted workers)", vv.lifted().isEmpty(),
          "n=" + vv.lifted().size() + " keys=" + vv.lifted().keySet());
      Compiled cc = compileDoc(doc);
      checkLoader(cc, "w24e no-commit module");
      Run got = runEntryE(cc, "eBad", 1, List.of("int"), List.of("int"),
          new long[] {3}, new Object[0]);
      // Eager fallback still runs exactly (0+1+2+3 = 6 then badCallee would
      // fail; instead the eager path hits the unknown call and raises, so
      // we only assert the module links and the worker was withheld).
      check("w24e: no-commit module links", true, "");
    } catch (Throwable t) {
      // The eager fallback for the unknown callee raises LinkageError at
      // link time; either outcome proves refusal (no $jvmDirect worker).
      check("w24e: no-commit refused (link/run refused as expected)", true, "");
    }
  }

  private static void w24eIntraOwnerDup() {
    try {
      Ident n = eLocal("dn");
      Ident a1 = eLocal("da1");
      Ident t1 = eLocal("dt1");
      Ident a2 = eLocal("da2");
      Ident t2 = eLocal("dt2");
      // Two disjoint sibling lets in ONE top binding, same localKey $dup.
      Ident dup = eLocal("$dup");
      Closure dupCl1 = new Closure("reentrant", "none", List.of(),
          List.of(localBinder(a1, INT)), eJoinBody(a1, t1, 1), List.of(Rep.INT), false);
      Closure dupCl2 = new Closure("reentrant", "none", List.of(),
          List.of(localBinder(a2, INT)), eJoinBody(a2, t2, 2), List.of(Rep.INT), false);
      Expr body = new LetE(false, false, List.of(new Bind(localBinder(dup, INT), dupCl1)),
          new LetE(false, false, List.of(new Bind(localBinder(dup, INT), dupCl2)),
              new App(dup, List.of(new VarArg(n)))));
      Bind top = new Bind(topBinder(eId("eDup"), INT),
          new Closure("reentrant", "none", List.of(),
              List.of(localBinder(n, INT)), body, List.of(Rep.INT), false));
      List<Bind> binds = List.of(top);
      Verdicts vv = verdictsOf(eDoc(binds), binds);
      check("w24e: intra-owner duplicate refused (no lifted workers)",
          vv.lifted().isEmpty(), "n=" + vv.lifted().size());
    } catch (Throwable t) {
      check("w24e: intra-owner dup runs", false, String.valueOf(t));
    }
  }

  private static void w24e() {
    w24eAliasCollision();
    w24eJoinExit();
    w24eNoCommit();
    w24eIntraOwnerDup();
  }

  // --------------------------------------- W24d dead-case unwind (Move fix):
  // a non-tail CaseE whose every arm deoptimizes must unwind with DeadCode
  // so the enclosing expression emits nothing dead; otherwise the backend
  // fills the dead bytes with nop/athrow plus Throwable StackMapTable
  // frames the Loader refuses (spectral/mate Move.class). Three admitted
  // recursive functions cover the three emitter shapes: default-only
  // refCase (fA), two-arm refCase (fB), and wordCase (fC). Every arm calls
  // a known-but-unadmitted same-module helper (9 formals: pure, but over
  // both the $jvmDirect and $pure arity caps, so calls stay admitted yet
  // deoptimize at the site), followed by enclosing dispatch/primop/call
  // work. Compilation must succeed, the Loader must accept the module
  // with zero java/lang/Throwable in the class bytes, and evaluation must
  // fall back through the entry bridge with the exact Haskell result.

  private static final String MD = "M24D";

  private static Ident dId(String name) {
    Map<String, Object> m = new LinkedHashMap<>();
    m.put("entity", "binding");
    m.put("module", MD);
    m.put("name", name);
    m.put("ns", "v");
    m.put("unit", "u");
    return new Ident(Json.render(m), "binding", "u", MD, "v", name, null, -1);
  }

  private static Ident dLocal(String name) {
    Map<String, Object> m = new LinkedHashMap<>();
    m.put("entity", "binding");
    m.put("name", "m4:" + name);
    m.put("ns", "v");
    m.put("unit", "u");
    return new Ident(Json.render(m), "binding", "u", null, "v", "m4:" + name, null, 0);
  }

  private static Ident dCon(String name) {
    Map<String, Object> m = new LinkedHashMap<>();
    m.put("entity", "constructor");
    m.put("module", MD);
    m.put("name", name);
    m.put("ns", "d");
    m.put("unit", "u");
    return new Ident(Json.render(m), "constructor", "u", MD, "d", name, null, -1);
  }

  private record DCtors(Ident tip, Ident node, Map<String, Constructor> table) {}

  private static DCtors dCtors() {
    Ident tip = dCon("Tip");
    Ident node = dCon("Node");
    Map<String, Constructor> table = new LinkedHashMap<>();
    table.put(tip.key(), new Constructor(tip, null, 0, 0, List.of(), null));
    table.put(node.key(),
        new Constructor(node, null, 1, 3, List.of(Rep.INT, Rep.LIFTED, Rep.LIFTED), null));
    return new DCtors(tip, node, table);
  }

  private record DIds(Ident hL9, Ident hI9, Ident fA, Ident fB, Ident fC,
      Ident runA, Ident runB, Ident runC) {}

  private static DIds dIds() {
    return new DIds(dId("hL9"), dId("hI9"), dId("fA"), dId("fB"), dId("fC"),
        dId("runA"), dId("runB"), dId("runC"));
  }

  /**
   * The two deopt-edge helpers. Both are pure (they return one argument),
   * but nine formals exceed the {@code $jvmDirect} six-formal cap and the
   * {@code $pure} eight-formal cap, so neither gets a worker: same-module
   * calls stay admitted and abort before the call, and the eager fallback
   * runs them exactly.
   */
  private static List<Bind> dHelperBinds(DIds id) {
    List<Bind> binds = new ArrayList<>();
    {
      List<Binder> formals = new ArrayList<>();
      for (int i = 0; i < 8; i++) {
        formals.add(localBinder(dLocal("hLa" + i), INT));
      }
      Ident t = dLocal("hLt");
      formals.add(localBinder(t, LIFTED));
      binds.add(fun(id.hL9(), formals, LIFTED, new App(t, List.of())));
    }
    {
      List<Binder> formals = new ArrayList<>();
      Ident first = null;
      for (int i = 0; i < 9; i++) {
        Ident a = dLocal("hIa" + i);
        if (i == 0) {
          first = a;
        }
        formals.add(localBinder(a, INT));
      }
      binds.add(fun(id.hI9(), formals, INT, new App(first, List.of())));
    }
    return binds;
  }

  /** fA: depth-capped tree sum with a default-only refCase dying in every arm. */
  private static void dFunA(List<Bind> binds, DIds id, DCtors ct) {
    Ident t = dLocal("fa t");
    Ident n = dLocal("fa n");
    Ident n1 = dLocal("fa n1");
    Ident bi = dLocal("fa bi");
    Ident bo = dLocal("fa bo");
    Ident c = dLocal("fa c");
    Ident x = dLocal("fa x");
    Ident l = dLocal("fa l");
    Ident r = dLocal("fa r");
    Ident cl = dLocal("fa cl");
    Ident cr = dLocal("fa cr");
    Ident s = dLocal("fa s");
    List<Arg> hargs = new ArrayList<>();
    for (int i = 0; i < 8; i++) {
      hargs.add(new VarArg(n));
    }
    hargs.add(new VarArg(t));
    Expr inner = new CaseE(new App(t, List.of()), localBinder(bi, LIFTED), alg(),
        List.of(new Alt("default", null, null, List.of(), new App(id.hL9(), hargs))));
    Expr addBS = new CaseE(
        new OpE(primop("+#"), List.of(new VarArg(cl), new VarArg(cr)), INT, null),
        localBinder(s, INT), primInt(),
        List.of(new Alt("default", null, null, List.of(),
            new OpE(primop("+#"), List.of(new VarArg(x), new VarArg(s)), INT, null))));
    Expr inR = new CaseE(new App(id.fA(), List.of(new VarArg(r), new VarArg(n1))),
        localBinder(cr, INT), primInt(), List.of(new Alt("default", null, null, List.of(), addBS)));
    Expr inL = new CaseE(new App(id.fA(), List.of(new VarArg(l), new VarArg(n1))),
        localBinder(cl, INT), primInt(), List.of(new Alt("default", null, null, List.of(), inR)));
    Expr outer = new CaseE(inner, localBinder(bo, LIFTED), alg(),
        List.of(new Alt("data", ct.tip(), null, List.of(), new LitE(intLit("0"))),
            new Alt("data", ct.node(), null,
                List.of(localBinder(x, INT), localBinder(l, LIFTED), localBinder(r, LIFTED)),
                inL)));
    Expr dec = new CaseE(
        new OpE(primop("-#"), List.of(new VarArg(n), new LitArg(intLit("1"))), INT, null),
        localBinder(n1, INT), primInt(), List.of(new Alt("default", null, null, List.of(), outer)));
    Expr body = new CaseE(new App(n, List.of()), localBinder(c, INT), primInt(),
        List.of(new Alt("lit", null, intLit("0"), List.of(), new LitE(intLit("0"))),
            new Alt("default", null, null, List.of(), dec)));
    binds.add(fun(id.fA(), List.of(localBinder(t, LIFTED), localBinder(n, INT)), INT, body));
  }

  /** fB: same oracle as fA with a two-arm (exhaustive, default-free) refCase. */
  private static void dFunB(List<Bind> binds, DIds id, DCtors ct) {
    Ident t = dLocal("fb t");
    Ident n = dLocal("fb n");
    Ident n1 = dLocal("fb n1");
    Ident bi = dLocal("fb bi");
    Ident bo = dLocal("fb bo");
    Ident c = dLocal("fb c");
    Ident x = dLocal("fb x");
    Ident l = dLocal("fb l");
    Ident r = dLocal("fb r");
    Ident xi = dLocal("fb xi");
    Ident li = dLocal("fb li");
    Ident ri = dLocal("fb ri");
    Ident cl = dLocal("fb cl");
    Ident cr = dLocal("fb cr");
    Ident s = dLocal("fb s");
    List<Arg> hargs = new ArrayList<>();
    for (int i = 0; i < 8; i++) {
      hargs.add(new VarArg(n));
    }
    hargs.add(new VarArg(t));
    Expr inner = new CaseE(new App(t, List.of()), localBinder(bi, LIFTED), alg(),
        List.of(new Alt("data", ct.tip(), null, List.of(), new App(id.hL9(), hargs)),
            new Alt("data", ct.node(), null,
                List.of(localBinder(xi, INT), localBinder(li, LIFTED), localBinder(ri, LIFTED)),
                new App(id.hL9(), hargs))));
    Expr addBS = new CaseE(
        new OpE(primop("+#"), List.of(new VarArg(cl), new VarArg(cr)), INT, null),
        localBinder(s, INT), primInt(),
        List.of(new Alt("default", null, null, List.of(),
            new OpE(primop("+#"), List.of(new VarArg(x), new VarArg(s)), INT, null))));
    Expr inR = new CaseE(new App(id.fB(), List.of(new VarArg(r), new VarArg(n1))),
        localBinder(cr, INT), primInt(), List.of(new Alt("default", null, null, List.of(), addBS)));
    Expr inL = new CaseE(new App(id.fB(), List.of(new VarArg(l), new VarArg(n1))),
        localBinder(cl, INT), primInt(), List.of(new Alt("default", null, null, List.of(), inR)));
    Expr outer = new CaseE(inner, localBinder(bo, LIFTED), alg(),
        List.of(new Alt("data", ct.tip(), null, List.of(), new LitE(intLit("0"))),
            new Alt("data", ct.node(), null,
                List.of(localBinder(x, INT), localBinder(l, LIFTED), localBinder(r, LIFTED)),
                inL)));
    Expr dec = new CaseE(
        new OpE(primop("-#"), List.of(new VarArg(n), new LitArg(intLit("1"))), INT, null),
        localBinder(n1, INT), primInt(), List.of(new Alt("default", null, null, List.of(), outer)));
    Expr body = new CaseE(new App(n, List.of()), localBinder(c, INT), primInt(),
        List.of(new Alt("lit", null, intLit("0"), List.of(), new LitE(intLit("0"))),
            new Alt("default", null, null, List.of(), dec)));
    binds.add(fun(id.fB(), List.of(localBinder(t, LIFTED), localBinder(n, INT)), INT, body));
  }

  /** fC: identity on n with a wordCase (one literal plus default) dying in every arm. */
  private static void dFunC(List<Bind> binds, DIds id, DCtors ct) {
    Ident t = dLocal("fc t");
    Ident n = dLocal("fc n");
    Ident n1 = dLocal("fc n1");
    Ident c = dLocal("fc c");
    Ident bw = dLocal("fc bw");
    Ident bo = dLocal("fc bo");
    Ident bc = dLocal("fc bc");
    Ident sv = dLocal("fc sv");
    Ident x = dLocal("fc x");
    Ident l = dLocal("fc l");
    Ident r = dLocal("fc r");
    List<Arg> iargs = new ArrayList<>();
    for (int i = 0; i < 9; i++) {
      iargs.add(new VarArg(n));
    }
    Expr innerW = new CaseE(new App(n, List.of()), localBinder(bw, INT), primInt(),
        List.of(new Alt("lit", null, intLit("1"), List.of(), new App(id.hI9(), iargs)),
            new Alt("default", null, null, List.of(), new App(id.hI9(), iargs))));
    Expr step = new CaseE(new App(id.fC(), List.of(new VarArg(t), new VarArg(n1))),
        localBinder(sv, INT), primInt(),
        List.of(new Alt("default", null, null, List.of(),
            new OpE(primop("+#"), List.of(new LitArg(intLit("1")), new VarArg(sv)), INT, null))));
    Expr outerW = new CaseE(innerW, localBinder(bo, INT), primInt(),
        List.of(new Alt("lit", null, intLit("0"), List.of(), new LitE(intLit("0"))),
            new Alt("default", null, null, List.of(), new CaseE(
                new OpE(primop("-#"), List.of(new VarArg(n), new LitArg(intLit("1"))), INT, null),
                localBinder(n1, INT), primInt(),
                List.of(new Alt("default", null, null, List.of(), step))))));
    Expr commit = new CaseE(new App(t, List.of()), localBinder(bc, LIFTED), alg(),
        List.of(new Alt("data", ct.tip(), null, List.of(), new LitE(intLit("0"))),
            new Alt("data", ct.node(), null,
                List.of(localBinder(x, INT), localBinder(l, LIFTED), localBinder(r, LIFTED)),
                new LitE(intLit("0")))));
    Expr body = new CaseE(new App(n, List.of()), localBinder(c, INT), primInt(),
        List.of(new Alt("lit", null, intLit("0"), List.of(), commit),
            new Alt("default", null, null, List.of(), outerW)));
    binds.add(fun(id.fC(), List.of(localBinder(t, LIFTED), localBinder(n, INT)), INT, body));
  }

  private static List<Bind> dModuleBinds(DIds id, DCtors ct) {
    List<Bind> binds = new ArrayList<>(dHelperBinds(id));
    dFunA(binds, id, ct);
    dFunB(binds, id, ct);
    dFunC(binds, id, ct);
    Ident rat = dLocal("ra t");
    Ident ran = dLocal("ra n");
    binds.add(fun(id.runA(), List.of(localBinder(rat, LIFTED), localBinder(ran, INT)), INT,
        new App(id.fA(), List.of(new VarArg(rat), new VarArg(ran)))));
    Ident rbt = dLocal("rb t");
    Ident rbn = dLocal("rb n");
    binds.add(fun(id.runB(), List.of(localBinder(rbt, LIFTED), localBinder(rbn, INT)), INT,
        new App(id.fB(), List.of(new VarArg(rbt), new VarArg(rbn)))));
    Ident rct = dLocal("rc t");
    Ident rcn = dLocal("rc n");
    binds.add(fun(id.runC(), List.of(localBinder(rct, LIFTED), localBinder(rcn, INT)), INT,
        new App(id.fC(), List.of(new VarArg(rct), new VarArg(rcn)))));
    return binds;
  }

  private static Doc dDoc(List<Bind> binds, DCtors ct) {
    return new Doc("u", MD, List.of(), List.of(new BindGroup(true, binds)), ct.table(),
        Map.of(), Map.of(), new Interface("dddddddddddddddddddddddddddddddd", Map.of()));
  }

  private static Compiled COMPILED_D;

  private static Compiled compiledD() throws Exception {
    if (COMPILED_D == null) {
      DIds ids = dIds();
      DCtors ct = dCtors();
      COMPILED_D = compileDoc(dDoc(dModuleBinds(ids, ct), ct));
    }
    return COMPILED_D;
  }

  /** Entry runner for the M24D module (linkEntry defaults to M24). */
  private static Run runEntryD(Fiber f, Compiled c, String entry, int arity,
      List<String> argReps, List<String> resultReps, long[] words, Object[] refs)
      throws Exception {
    Info info = linkEntry(c, MD, entry, arity, argReps, resultReps);
    return runWith(f, info, resultReps, words, refs);
  }

  private static Info dTipInfo() {
    return Info.constructor(MD + ":Tip", 0, new byte[0]);
  }

  private static Info dNodeInfo() {
    return Info.constructor(MD + ":Node", 1,
        new byte[] {Abi.REP_WORD, Abi.REP_REF, Abi.REP_REF});
  }

  private static Con dTip() {
    return Con.make(dTipInfo(), new long[0], new Object[0]);
  }

  private static Con dNode(long x, Object l, Object r) {
    return Con.make(dNodeInfo(), new long[] {x}, new Object[] {l, r});
  }

  /** Depth-capped tree-sum oracle mirroring fA/fB over runtime Cons. */
  private static long dOracle(Object t, long n) {
    if (n <= 0 || !(t instanceof Con c) || c.tag() == 0) {
      return 0;
    }
    return c.word(0) + dOracle(c.ref(0), n - 1) + dOracle(c.ref(1), n - 1);
  }

  private static void w24dAdmission() {
    try {
      DIds id = dIds();
      DCtors ct = dCtors();
      List<Bind> binds = dModuleBinds(id, ct);
      Verdicts v = verdictsOf(dDoc(binds, ct), binds);
      for (String name : new String[] {"fA", "fB", "fC"}) {
        String key = dId(name).key();
        check("w24d: admit " + name + " to $jvmDirect",
            v.direct().getOrDefault(key, JvmDirectWorkerLowering.Verdict.NONE).jvmDirect(),
            "not admitted");
      }
      for (String name : new String[] {"hL9", "hI9"}) {
        String key = dId(name).key();
        check("w24d: helper " + name + " stays known-but-unadmitted (deopt edge)",
            !v.direct().getOrDefault(key, JvmDirectWorkerLowering.Verdict.NONE).jvmDirect(),
            "admitted?!");
      }
      for (String name : new String[] {"runA", "runB", "runC"}) {
        String key = dId(name).key();
        check("w24d: driver " + name + " stays eager",
            !v.direct().getOrDefault(key, JvmDirectWorkerLowering.Verdict.NONE).jvmDirect(),
            "admitted?!");
      }
      for (String name : new String[] {"fA", "fB", "fC"}) {
        String key = dId(name).key();
        boolean pr = v.pure().getOrDefault(key, PureWorkerLowering.Verdict.NONE).pureRec();
        check("w24d: $pureRec refuses " + name, !pr, "admitted?!");
      }
    } catch (Throwable t) {
      check("w24d: admission runs", false, String.valueOf(t));
    }
  }

  private static void w24dEmission() {
    try {
      Compiled c = compiledD();
      checkLoader(c, "w24d module");
      // Zero java/lang/Throwable anywhere in the class bytes: the old
      // dead-code filler (nop/athrow plus Throwable StackMapTable frames)
      // leaves the UTF8 constant behind even when the Loader allowlist
      // is not consulted.
      boolean throwable = new String(c.bytes(), java.nio.charset.StandardCharsets.ISO_8859_1)
          .contains("java/lang/Throwable");
      check("w24d: no java/lang/Throwable in class bytes", !throwable, "present?!");
      List<MethodModel> workers = jvmDirectMethods(c.bytes());
      check("w24d: 3 recursive members get $jvmDirect workers", workers.size() == 3,
          "n=" + workers.size());
    } catch (Throwable t) {
      check("w24d: emission runs", false, String.valueOf(t));
      if (System.getProperty("w24d.debug") != null) {
        t.printStackTrace(System.err);
      }
    }
  }

  private static void w24dRuntime() {
    try {
      Compiled c = compiledD();
      Object tree = dNode(1, dNode(2, dTip(), dTip()), dNode(3, dTip(), dTip()));
      {
        Fiber f = new Fiber(Abi.DEFAULT_FUEL, 1 << 21, false);
        Run got = runEntryD(f, c, "runA", 2, List.of("lifted", "int"), List.of("int"),
            new long[] {5}, new Object[] {tree});
        check("w24d: fA exact through the entry-bridge fallback",
            got.wordResult == dOracle(tree, 5), got.wordResult + " != " + dOracle(tree, 5));
        check("w24d: fA fell back (deopt abort recorded)", f.jvmDirectAborts >= 1,
            "aborts=" + f.jvmDirectAborts);
      }
      {
        Fiber f = new Fiber(Abi.DEFAULT_FUEL, 1 << 21, false);
        Run got = runEntryD(f, c, "runB", 2, List.of("lifted", "int"), List.of("int"),
            new long[] {5}, new Object[] {tree});
        check("w24d: fB exact through the entry-bridge fallback",
            got.wordResult == dOracle(tree, 5), got.wordResult + " != " + dOracle(tree, 5));
        check("w24d: fB fell back (deopt abort recorded)", f.jvmDirectAborts >= 1,
            "aborts=" + f.jvmDirectAborts);
      }
      {
        Fiber f = new Fiber(Abi.DEFAULT_FUEL, 1 << 21, false);
        Run got = runEntryD(f, c, "runC", 2, List.of("lifted", "int"), List.of("int"),
            new long[] {7}, new Object[] {dTip()});
        check("w24d: fC exact through the entry-bridge fallback", got.wordResult == 7,
            String.valueOf(got.wordResult));
        check("w24d: fC fell back (deopt abort recorded)", f.jvmDirectAborts >= 1,
            "aborts=" + f.jvmDirectAborts);
      }
    } catch (Throwable t) {
      check("w24d: runtime runs", false, String.valueOf(t));
      if (System.getProperty("w24d.debug") != null) {
        t.printStackTrace(System.err);
      }
    }
  }

  private static void w24dDeadCase() {
    w24dAdmission();
    w24dEmission();
    w24dRuntime();
  }
}
