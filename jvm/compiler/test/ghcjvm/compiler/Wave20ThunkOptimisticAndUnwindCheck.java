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
import ghcjvm.compiler.Jstg.Constructor;
import ghcjvm.compiler.Jstg.Doc;
import ghcjvm.compiler.Jstg.Expr;
import ghcjvm.compiler.Jstg.Ident;
import ghcjvm.compiler.Jstg.Interface;
import ghcjvm.compiler.Jstg.Item;
import ghcjvm.compiler.Jstg.LetE;
import ghcjvm.compiler.Jstg.Lit;
import ghcjvm.compiler.Jstg.LitArg;
import ghcjvm.compiler.Jstg.LitE;
import ghcjvm.compiler.Jstg.Op;
import ghcjvm.compiler.Jstg.OpE;
import ghcjvm.compiler.Jstg.Rep;
import ghcjvm.compiler.Jstg.VarArg;
import ghcjvm.rts.Abi;
import ghcjvm.rts.Dispatcher;
import ghcjvm.rts.Fiber;
import ghcjvm.rts.Info;
import ghcjvm.rts.Json;
import ghcjvm.rts.Linker;
import ghcjvm.rts.Loader;
import java.lang.classfile.ClassFile;
import java.lang.classfile.CodeElement;
import java.lang.classfile.MethodModel;
import java.lang.classfile.instruction.InvokeInstruction;
import java.util.ArrayList;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;

/**
 * Wave 20-3 compiler check (TODO line 106): guarded {@code quot}/{@code rem}
 * in {@link OptimisticEval} Tier-1 bounded speculation.
 *
 * <ul>
 *   <li>Bottom preservation: {@code let x = quotInt# 1 0 in 42} stays lazy
 *   (a literal-zero divisor never speculates) and evaluates to {@code 42}
 *   without throwing; forcing the thunk fires the partial op.</li>
 *   <li>Non-zero literal divisors ({@code quotInt#}, {@code remInt#}) are
 *   Tier-1 eager with zero {@code Thunk} allocation and exact results.</li>
 *   <li>Variable divisors emit an inline {@code divisor != 0} branch: the
 *   non-zero path evaluates eagerly, the zero path allocates the lazy
 *   {@code Thunk} (an unused zero-divisor bind still yields its tail, and
 *   forcing it raises) — for both {@code quotInt#} and {@code remInt#}.</li>
 *   <li>Tier-2 inlining of a helper with a non-zero-literal divisor
 *   speculates eagerly; the primop admission sets stay consistent.</li>
 * </ul>
 */
public final class Wave20ThunkOptimisticAndUnwindCheck {
  private Wave20ThunkOptimisticAndUnwindCheck() {}

  private static final List<String> FAILURES = new ArrayList<>();

  public static int run() {
    FAILURES.clear();
    primopSets();
    lazyQuotZero();
    lazyQuotZeroForced();
    eagerQuotNonZeroLiteral();
    guardedQuotVariable();
    guardedRemVariable();
    tier2GuardedDivInline();
    return FAILURES.size();
  }

  public static void main(String[] args) {
    int n = run();
    if (n != 0) {
      System.out.println("failed: " + FAILURES);
      System.exit(1);
    }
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

  private static Ident lid(String name) {
    Map<String, Object> m = new LinkedHashMap<>();
    m.put("entity", "binding");
    m.put("name", name);
    m.put("ns", "v");
    m.put("unit", "u");
    return new Ident(Json.render(m), "binding", "u", null, "v", name, null, 0);
  }

  private static Ident intBoxId() {
    return conIdent("ghc-internal", "GHC.Internal.Types", "I#");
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

  private static Constructor intBoxCtor() {
    return new Constructor(intBoxId(), null, 1, 1, INT, null);
  }

  private static Bind fun(Ident id, List<Binder> formals, List<Rep> typeReps, Expr body) {
    return new Bind(topBinder(id, typeReps),
        new Closure("reentrant", "none", List.of(), formals, body, typeReps, false));
  }

  private static Bind thunk(Binder binder, Expr body) {
    return new Bind(binder,
        new Closure("updatable", "none", List.of(), List.of(), body, LIFTED, false));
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

  private static Doc docOf(String module, List<BindGroup> groups, Map<String, Constructor> ctors) {
    return new Doc("u", module, List.of(), new ArrayList<Item>(groups), ctors,
        Map.of(), Map.of(),
        new Interface("aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa", Map.of()));
  }

  private static Doc singleGroup(String module, List<Bind> binds, boolean rec,
      Map<String, Constructor> ctors) {
    return docOf(module, List.of(new BindGroup(rec, binds)), ctors);
  }

  /** True when the class allocates any {@code Thunk} (flat factory or constructor). */
  private static boolean allocatesThunk(byte[] bytes) throws Exception {
    for (MethodModel m : ClassFile.of().parse(bytes).methods()) {
      if (m.code().isEmpty()) {
        continue;
      }
      for (CodeElement el : new ArrayList<>(m.code().get().elementList())) {
        if (el instanceof InvokeInstruction inv
            && inv.method().owner().asInternalName().equals("ghcjvm/rts/Thunk")) {
          String n = inv.method().name().stringValue();
          if (n.equals("<init>") || n.startsWith("of")) {
            return true;
          }
        }
      }
    }
    return false;
  }

  private static void checkLoader(Compiled c, String what) {
    try {
      Loader.check(c.cg().className, c.cg().className, c.bytes());
      check("w20: " + what + " passes Loader.check", true, "");
    } catch (Loader.Rejected rej) {
      check("w20: " + what + " passes Loader.check", false, String.valueOf(rej));
    }
  }

  private static Info linkEntry(Compiled c, String module, String entry, int arity,
      List<String> argReps, List<String> resultReps) throws Exception {
    Map<String, byte[]> files = new LinkedHashMap<>();
    files.put(c.cg().className + ".class", c.bytes());
    files.put(c.cg().className + ".link.json",
        c.cg().manifest(c.order()).getBytes(java.nio.charset.StandardCharsets.UTF_8));
    return new Linker(files).link(module, entry, arity, argReps, resultReps);
  }

  private static int runToDone(Fiber f) {
    int yields = 0;
    int status = Dispatcher.run(f);
    while (status == Abi.YIELD) {
      yields++;
      status = Dispatcher.run(f);
    }
    if (status != Abi.DONE) {
      throw new IllegalStateException(
          "expected DONE, got " + status + " fault=" + f.faultMessage());
    }
    return yields;
  }

  private static Fiber runEntry(Compiled c, String module, String entry, int arity,
      List<String> argReps, List<String> resultReps, long[] words, Object[] refs,
      long fuel, int stackLimit) throws Exception {
    Info info = linkEntry(c, module, entry, arity, argReps, resultReps);
    Fiber f = new Fiber(fuel, stackLimit, false);
    if (!f.reserve(4, 8)) {
      throw new IllegalStateException("reserve: " + f.faultMessage());
    }
    boolean wordResult = resultReps.size() == 1 && resultReps.get(0).equals("int");
    f.pushInfo(wordResult ? ghcjvm.rts.Stop.frame(1, 0) : ghcjvm.rts.Stop.frame(0, 1));
    for (int i = 0; i < words.length; i++) {
      f.w[i] = words[i];
    }
    for (int i = 0; i < refs.length; i++) {
      f.r[i] = refs[i];
    }
    f.next = info;
    runToDone(f);
    return f;
  }

  private static String siteReason(Compiled c, String module, String localName) {
    String needle = "\"name\":\"" + localName + "\"";
    for (Map.Entry<String, String> e : c.cg().optimisticSiteOutcomes().entrySet()) {
      if (e.getKey().startsWith(module + "::") && e.getKey().contains(needle)) {
        return e.getValue();
      }
    }
    return "<missing>";
  }

  // ------------------------------------------------------- admission sets

  private static void primopSets() {
    for (String op : List.of(
        "quotInt#", "remInt#", "quotInt64#", "remInt64#", "quotWord#", "remWord#")) {
      check("w20: " + op + " is guarded-division",
          OptimisticEval.isGuardedDivPrimop(op), "not admitted");
      check("w20: " + op + " is not total (divisor proof required)",
          !OptimisticEval.isTotalPrimop(op), "treated total");
    }
    check("w20: +# stays total", OptimisticEval.isTotalPrimop("+#"), "lost");
    check("w20: +# is not guarded-division",
        !OptimisticEval.isGuardedDivPrimop("+#"), "misclassified");
    check("w20: nonzero int literal proves divisor",
        OptimisticEval.isNonZeroDivisorLit(intLit("2")), "rejected");
    check("w20: zero int literal proves nothing",
        !OptimisticEval.isNonZeroDivisorLit(intLit("0")), "accepted");
    check("w20: unparseable literal proves nothing",
        !OptimisticEval.isNonZeroDivisorLit(intLit("1x")), "accepted");
    check("w20: null literal proves nothing",
        !OptimisticEval.isNonZeroDivisorLit(null), "accepted");
    check("w20: nonzero word literal proves divisor",
        OptimisticEval.isNonZeroDivisorLit(
            new Lit("number", "word", "10", null, null, null, null, null)),
        "rejected");
    check("w20: zero word literal proves nothing",
        !OptimisticEval.isNonZeroDivisorLit(
            new Lit("number", "word", "0", null, null, null, null, null)),
        "accepted");
  }

  // ------------------------------------------------------- bottom: quot 1 0

  /** {@code let x = case quotInt# 1 0 of r -> I# r in 42}: lazy, 42, no throw. */
  private static void lazyQuotZero() {
    try {
      Map<String, Constructor> ctors = Map.of(intBoxId().key(), intBoxCtor());
      Ident go = gid("u", "W20D", "goDiv");
      Ident dum = lid("ddiv");
      Ident bad = lid("w20bad");
      Ident r = lid("w20divr");
      Expr quot = new OpE(primop("quotInt#"),
          List.of(new LitArg(intLit("1")), new LitArg(intLit("0"))), INT, null);
      Expr badBody = new CaseE(quot, localBinder(r, INT), new AltType("prim", 0, null, Rep.INT),
          List.of(new Alt("default", null, null, List.of(),
              new ConE(intBoxId(), List.of(new VarArg(r)), List.of(INT)))));
      Expr body = new LetE(false, false, List.of(thunk(localBinder(bad, LIFTED), badBody)),
          new LitE(intLit("42")));
      Compiled c = compileDoc(singleGroup("W20D",
          List.of(fun(go, List.of(localBinder(dum, INT)), INT, body)), false, ctors));
      checkLoader(c, "div-zero module");
      check("w20: quot-by-zero site stays lazy",
          siteReason(c, "W20D", "w20bad").startsWith("lazy:"),
          siteReason(c, "W20D", "w20bad"));
      check("w20: quot-by-zero site keeps a lazy Thunk", allocatesThunk(c.bytes()), "no thunk");
      Fiber f = runEntry(c, "W20D", "goDiv", 1, List.of("int"), List.of("int"),
          new long[] {0L}, new Object[0], Abi.DEFAULT_FUEL, 1 << 20);
      check("w20: let x = quotInt# 1 0 in 42 is 42", f.w[0] == 42L, "w0=" + f.w[0]);
    } catch (Throwable t) {
      check("w20: quot zero bottom", false, String.valueOf(t));
    }
  }

  /** Forcing the zero-divisor thunk fires the partial op (laziness, not a neutered op). */
  private static void lazyQuotZeroForced() {
    try {
      Map<String, Constructor> ctors = Map.of(intBoxId().key(), intBoxCtor());
      Ident go = gid("u", "W20DF", "goDivF");
      Ident dum = lid("ddivf");
      Ident d = lid("w20divf");
      Ident r = lid("w20divfr");
      Ident c = lid("w20divfc");
      Ident v = lid("w20divfv");
      Expr quot = new OpE(primop("quotInt#"),
          List.of(new LitArg(intLit("7")), new LitArg(intLit("0"))), INT, null);
      Expr dBody = new CaseE(quot, localBinder(r, INT), new AltType("prim", 0, null, Rep.INT),
          List.of(new Alt("default", null, null, List.of(),
              new ConE(intBoxId(), List.of(new VarArg(r)), List.of(INT)))));
      Expr body = new LetE(false, false, List.of(thunk(localBinder(d, LIFTED), dBody)),
          new CaseE(new App(d, List.of()), localBinder(c, LIFTED),
              new AltType("alg", 0, null, null),
              List.of(new Alt("data", intBoxId(), null, List.of(localBinder(v, INT)),
                  new App(v, List.of())))));
      Compiled cc = compileDoc(singleGroup("W20DF",
          List.of(fun(go, List.of(localBinder(dum, INT)), INT, body)), false, ctors));
      checkLoader(cc, "div-zero-forced module");
      Info info = linkEntry(cc, "W20DF", "goDivF", 1, List.of("int"), List.of("int"));
      Fiber f = new Fiber(Abi.DEFAULT_FUEL, 1 << 20, false);
      if (!f.reserve(4, 8)) {
        throw new IllegalStateException("reserve: " + f.faultMessage());
      }
      f.pushInfo(ghcjvm.rts.Stop.frame(1, 0));
      f.w[0] = 0L;
      f.next = info;
      boolean fired = false;
      String how;
      try {
        int status = Dispatcher.run(f);
        while (status == Abi.YIELD) {
          status = Dispatcher.run(f);
        }
        fired = status == Abi.FAULT;
        how = "status=" + status + " fault=" + f.faultMessage()
            + " raised=" + (f.raised == null ? "null" : f.raised.tag());
      } catch (ArithmeticException ae) {
        fired = true;
        how = "ArithmeticException: " + ae.getMessage();
      }
      check("w20: forcing the quot-by-zero thunk fires the partial op", fired, how);
    } catch (Throwable t) {
      check("w20: quot zero forced", false, String.valueOf(t));
    }
  }

  // ------------------------------------------------------- eager literal

  /**
   * {@code let q = case quotInt# x 2 of r -> I# r in case q ...}: a
   * non-zero literal divisor is Tier-1 eager with zero thunks and exact
   * results.
   */
  private static void eagerQuotNonZeroLiteral() {
    try {
      Map<String, Constructor> ctors = Map.of(intBoxId().key(), intBoxCtor());
      Ident go = gid("u", "W20E", "goQuot");
      Ident x = lid("w20ex");
      Ident q = lid("w20eq");
      Ident r = lid("w20er");
      Ident cb = lid("w20ecb");
      Ident vv = lid("w20ev");
      Expr qBody = new CaseE(
          new OpE(primop("quotInt#"), List.of(new VarArg(x), new LitArg(intLit("2"))), INT,
              null),
          localBinder(r, INT), new AltType("prim", 0, null, Rep.INT),
          List.of(new Alt("default", null, null, List.of(),
              new ConE(intBoxId(), List.of(new VarArg(r)), List.of(INT)))));
      Expr body = new LetE(false, false, List.of(thunk(localBinder(q, LIFTED), qBody)),
          new CaseE(new App(q, List.of()), localBinder(cb, LIFTED),
              new AltType("alg", 0, null, null),
              List.of(new Alt("data", intBoxId(), null, List.of(localBinder(vv, INT)),
                  new App(vv, List.of())))));
      Compiled c = compileDoc(singleGroup("W20E",
          List.of(fun(go, List.of(localBinder(x, INT)), INT, body)), false, ctors));
      checkLoader(c, "quot-eager module");
      String reason = siteReason(c, "W20E", "w20eq");
      check("w20: quot-by-nonzero-literal is tier-1 eager",
          reason.startsWith("tier1:") && !reason.contains("guarded-div"), reason);
      check("w20: quot-by-nonzero-literal allocates no Thunk", !allocatesThunk(c.bytes()),
          "thunk found");
      Fiber f = runEntry(c, "W20E", "goQuot", 1, List.of("int"), List.of("int"),
          new long[] {41L}, new Object[0], Abi.DEFAULT_FUEL, 1 << 20);
      check("w20: quot 41 2 unboxes to 20", f.w[0] == 20L, "w0=" + f.w[0]);
    } catch (Throwable t) {
      check("w20: quot nonzero literal", false, String.valueOf(t));
    }
  }

  // ------------------------------------------------------- guarded variable

  /**
   * Run one guarded-quotient program: {@code go x y = let q = case op x y of
   * r -> I# r in tail}, where the tail either uses {@code q} (forcing) or
   * ignores it.
   */
  private static Compiled guardedDoc(String module, String op, boolean force) throws Exception {
    Map<String, Constructor> ctors = Map.of(intBoxId().key(), intBoxCtor());
    Ident go = gid("u", module, "goG");
    Ident x = lid("w20gx");
    Ident y = lid("w20gy");
    Ident q = lid("w20gq");
    Ident r = lid("w20gr");
    Expr qBody = new CaseE(
        new OpE(primop(op), List.of(new VarArg(x), new VarArg(y)), INT, null),
        localBinder(r, INT), new AltType("prim", 0, null, Rep.INT),
        List.of(new Alt("default", null, null, List.of(),
            new ConE(intBoxId(), List.of(new VarArg(r)), List.of(INT)))));
    Expr tail;
    if (force) {
      Ident cb = lid("w20gcb");
      Ident vv = lid("w20gv");
      tail = new CaseE(new App(q, List.of()), localBinder(cb, LIFTED),
          new AltType("alg", 0, null, null),
          List.of(new Alt("data", intBoxId(), null, List.of(localBinder(vv, INT)),
              new App(vv, List.of()))));
    } else {
      tail = new LitE(intLit("42"));
    }
    Expr body = new LetE(false, false, List.of(thunk(localBinder(q, LIFTED), qBody)), tail);
    return compileDoc(singleGroup(module,
        List.of(fun(go, List.of(localBinder(x, INT), localBinder(y, INT)), INT, body)),
        false, ctors));
  }

  private static void guardedQuotVariable() {
    try {
      Compiled c = guardedDoc("W20G", "quotInt#", true);
      checkLoader(c, "guarded-quot module");
      String reason = siteReason(c, "W20G", "w20gq");
      check("w20: variable-divisor quot is guarded tier-1",
          reason.startsWith("tier1:") && reason.contains("guarded-div"), reason);
      Fiber hot = runEntry(c, "W20G", "goG", 2, List.of("int", "int"), List.of("int"),
          new long[] {42L, 6L}, new Object[0], Abi.DEFAULT_FUEL, 1 << 20);
      check("w20: guarded quot 42 6 unboxes to 7", hot.w[0] == 7L, "w0=" + hot.w[0]);

      // Zero divisor, unused: the fallback allocates the lazy thunk and the
      // tail still yields 42 without throwing.
      Compiled lazy = guardedDoc("W20GZ", "quotInt#", false);
      checkLoader(lazy, "guarded-quot-zero module");
      check("w20: zero-divisor site keeps a lazy fallback",
          allocatesThunk(lazy.bytes()), "no thunk in fallback");
      Fiber cold = runEntry(lazy, "W20GZ", "goG", 2, List.of("int", "int"), List.of("int"),
          new long[] {42L, 0L}, new Object[0], Abi.DEFAULT_FUEL, 1 << 20);
      check("w20: unused zero-divisor quot still yields 42", cold.w[0] == 42L,
          "w0=" + cold.w[0]);

      // Zero divisor, forced: the fallback thunk runs the partial op.
      Info info = linkEntry(c, "W20G", "goG", 2, List.of("int", "int"), List.of("int"));
      Fiber f = new Fiber(Abi.DEFAULT_FUEL, 1 << 20, false);
      if (!f.reserve(4, 8)) {
        throw new IllegalStateException("reserve: " + f.faultMessage());
      }
      f.pushInfo(ghcjvm.rts.Stop.frame(1, 0));
      f.w[0] = 42L;
      f.w[1] = 0L;
      f.next = info;
      boolean fired = false;
      String how;
      try {
        int status = Dispatcher.run(f);
        while (status == Abi.YIELD) {
          status = Dispatcher.run(f);
        }
        fired = status == Abi.FAULT;
        how = "status=" + status + " fault=" + f.faultMessage()
            + " raised=" + (f.raised == null ? "null" : f.raised.tag());
        if (fired) {
          check("w20: forcing zero-divisor guarded quot raises", f.raised != null,
              "raised=null");
        }
      } catch (ArithmeticException ae) {
        fired = true;
        how = "ArithmeticException: " + ae.getMessage();
      }
      check("w20: forcing zero-divisor guarded quot fires the partial op", fired, how);
    } catch (Throwable t) {
      check("w20: guarded quot variable", false, String.valueOf(t));
    }
  }

  private static void guardedRemVariable() {
    try {
      Compiled c = guardedDoc("W20R", "remInt#", true);
      checkLoader(c, "guarded-rem module");
      String reason = siteReason(c, "W20R", "w20gq");
      check("w20: variable-divisor rem is guarded tier-1",
          reason.startsWith("tier1:") && reason.contains("guarded-div"), reason);
      Fiber hot = runEntry(c, "W20R", "goG", 2, List.of("int", "int"), List.of("int"),
          new long[] {42L, 5L}, new Object[0], Abi.DEFAULT_FUEL, 1 << 20);
      check("w20: guarded rem 42 5 unboxes to 2", hot.w[0] == 2L, "w0=" + hot.w[0]);
      Compiled lazy = guardedDoc("W20RZ", "remInt#", false);
      Fiber cold = runEntry(lazy, "W20RZ", "goG", 2, List.of("int", "int"), List.of("int"),
          new long[] {42L, 0L}, new Object[0], Abi.DEFAULT_FUEL, 1 << 20);
      check("w20: unused zero-divisor rem still yields 42", cold.w[0] == 42L,
          "w0=" + cold.w[0]);
    } catch (Throwable t) {
      check("w20: guarded rem variable", false, String.valueOf(t));
    }
  }

  // ------------------------------------------------------- tier-2 inline

  /**
   * A same-module helper dividing by a non-zero literal inlines and
   * speculates eagerly; the partial-op abort is still covered by the
   * (literal-zero) Wave 15 leg.
   */
  private static void tier2GuardedDivInline() {
    try {
      Map<String, Constructor> ctors = Map.of(intBoxId().key(), intBoxCtor());
      Ident divBox = gid("u", "W20T", "divBox");
      Ident v = lid("w20tdivv");
      Ident r = lid("w20tdivr");
      Bind helper = fun(divBox, List.of(localBinder(v, INT)), LIFTED,
          new CaseE(
              new OpE(primop("quotInt#"), List.of(new VarArg(v), new LitArg(intLit("2"))),
                  INT, null),
              localBinder(r, INT), new AltType("prim", 0, null, Rep.INT),
              List.of(new Alt("default", null, null, List.of(),
                  new ConE(intBoxId(), List.of(new VarArg(r)), List.of(INT))))));
      Ident go = gid("u", "W20T", "goInline");
      Ident x = lid("w20tdx");
      Ident d = lid("w20tdd");
      Expr body = new LetE(false, false,
          List.of(thunk(localBinder(d, LIFTED),
              new App(divBox, List.of(new VarArg(x))))),
          new LitE(intLit("42")));
      Compiled c = compileDoc(singleGroup("W20T",
          List.of(helper, fun(go, List.of(localBinder(x, INT)), INT, body)), false, ctors));
      checkLoader(c, "tier2-guarded module");
      check("w20: non-zero-divisor helper site speculates tier-2",
          siteReason(c, "W20T", "w20tdd").startsWith("tier2:"),
          siteReason(c, "W20T", "w20tdd"));
      Fiber f = runEntry(c, "W20T", "goInline", 1, List.of("int"), List.of("int"),
          new long[] {41L}, new Object[0], Abi.DEFAULT_FUEL, 1 << 20);
      check("w20: inlined speculation still yields 42", f.w[0] == 42L, "w0=" + f.w[0]);
    } catch (Throwable t) {
      check("w20: tier2 guarded inline", false, String.valueOf(t));
    }
  }
}
