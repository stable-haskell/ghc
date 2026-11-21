// SPDX-License-Identifier: Apache-2.0
package ghcjvm.compiler;

import ghcjvm.compiler.Jstg.Alt;
import ghcjvm.compiler.Jstg.AltType;
import ghcjvm.compiler.Jstg.App;
import ghcjvm.compiler.Jstg.Arg;
import ghcjvm.compiler.Jstg.Bind;
import ghcjvm.compiler.Jstg.Binder;
import ghcjvm.compiler.Jstg.BindGroup;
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
import ghcjvm.compiler.opt.CharBuilderSinkPass;
import ghcjvm.compiler.opt.JstgVerify;
import ghcjvm.compiler.opt.OptCtx;
import java.util.ArrayList;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;

/**
 * Wave 34M checks: the zero-allocation {@code eq-take-prefix} fusion in
 * {@link CharBuilderSinkPass}.
 *
 * <p>Step 4a finding (verified against the real frontend JSTG for
 * {@code benchmarks/suite/tier4/json-parse-render/Main.hs}, flags
 * {@code -O1 -fdicts-strict -fspec-constr -flate-dmd-anal
 * -funbox-small-strict-fields}): GHC emits {@code case ($wunsafeTake ww s)
 * of t -> case (eqString t needle) of {False -> ...; True -> ...}} with a
 * variable {@code ww} and a variable needle — no {@code let}-bound take, no
 * boxed-{@code take} wrapper, no {@code <=#} guard. The case shape is
 * covered by the existing dynamic {@code take-eq-prefix} path; this check
 * covers the new single-use {@code let t = $wunsafeTake ww xs in ...}
 * shapes (both {@code eqString} argument orders) plus the kill switch.
 *
 * <ul>
 *   <li>The instantiate (case) shape fires the worker path, mints the
 *       closed reentrant {@code cbs_eqTakePrefix} worker in a recursive
 *       top-level group, and the worker is admitted by
 *       {@code JvmDirectWorkerLowering}.</li>
 *   <li>The {@code let} shapes fire {@code eq-take-prefix}, drop the thunk,
 *       and mint {@code cbs_eqTakePrefix} / {@code cbs_eqTakePrefixR} for
 *       the unflipped / flipped orders; multi-use, closure-boundary,
 *       shadowing, and non-{@code eqString} sites refuse, and
 *       {@code -Dghcjvm.opt.eqTakePrefix=false} disables the family.</li>
 *   <li>Worker forcing order is asserted structurally (taken spine before
 *       needle before characters before {@code ww}; the {@code ww ==# 1#}
 *       arm never references the taken tail) and behaviorally by evaluating
 *       the generated worker bodies over bottom-bearing lists against the
 *       native-GHC oracle table (including the {@code ww ==# 1#}
 *       no-tail-force cases and the {@code xs = error} divergences, which
 *       match native GHC on both argument orders).</li>
 * </ul>
 *
 * <p>Note: the task text claims {@code eqString "" (take 1 (error "xs"))}
 * returns {@code False}; the pinned native oracle diverges there (like the
 * unflipped order), and the flipped worker diverges identically. The check
 * pins the oracle behavior.
 *
 * <p>Run: {@code java -cp <rts>:<compiler>:<compiler-test>
 * ghcjvm.compiler.Wave34MEqTakePrefixAndListScratchCheck}.
 */
public final class Wave34MEqTakePrefixAndListScratchCheck {
  private Wave34MEqTakePrefixAndListScratchCheck() {}

  private static int checks;
  private static final List<String> FAILURES = new ArrayList<>();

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

  // ---------------------------------------------------------- JSTG fixtures

  private static final String UNIT = "w34m-test";
  private static final String MODULE = "W34mProbe";
  private static final String GHC_UNIT = "ghc-internal";
  private static final String LIST_MODULE = "GHC.Internal.List";
  private static final String BASE_MODULE = "GHC.Internal.Base";
  private static final String TYPES_MODULE = "GHC.Internal.Types";

  private static int seq = 0;

  private static Ident local(String name, List<Rep> reps) {
    int ord = 5000 + seq++;
    Map<String, Object> m = new LinkedHashMap<>();
    m.put("entity", "binding");
    m.put("name", name + "_" + ord);
    m.put("ns", "v");
    m.put("ord", ord);
    return new Ident(
        ghcjvm.rts.Json.render(m), "binding", null, null, "v", name + "_" + ord, null, ord);
  }

  private static Binder binder(String name, List<Rep> reps) {
    return new Binder(local(name, reps), reps, false);
  }

  private static String extKey(String unit, String module, String name) {
    Map<String, Object> id = new LinkedHashMap<>();
    id.put("entity", "binding");
    id.put("module", module);
    id.put("name", name);
    id.put("ns", "v");
    id.put("unit", unit);
    return ghcjvm.rts.Json.render(id);
  }

  private static Ident extIdent(String unit, String module, String name) {
    return new Ident(extKey(unit, module, name), "binding", unit, module, "v", name,
        null, -1);
  }

  private static String ctorKey(String unit, String module, String name) {
    Map<String, Object> id = new LinkedHashMap<>();
    id.put("entity", "constructor");
    id.put("module", module);
    id.put("name", name);
    id.put("ns", "d");
    id.put("unit", unit);
    return ghcjvm.rts.Json.render(id);
  }

  private static Ident ctorIdent(String unit, String module, String name) {
    return new Ident(ctorKey(unit, module, name), "constructor", unit, module, "d", name,
        null, -1);
  }

  private static Ident tyconIdent(String unit, String module, String name) {
    Map<String, Object> id = new LinkedHashMap<>();
    id.put("entity", "tycon");
    id.put("module", module);
    id.put("name", name);
    id.put("ns", "t");
    id.put("unit", unit);
    return new Ident(
        ghcjvm.rts.Json.render(id), "tycon", unit, module, "t", name, null, -1);
  }

  private static final List<Rep> LIFTED = List.of(Rep.LIFTED);
  private static final List<Rep> INTS = List.of(Rep.INT);

  private static final class Tables {
    final Map<String, Constructor> ctors = new LinkedHashMap<>();
    final Map<String, TyConEntry> tycons = new LinkedHashMap<>();
    final Map<String, External> exts = new LinkedHashMap<>();
    Ident consColon;
    Ident consNil;
    Ident conChar;
    Ident conTrue;
    Ident conFalse;
    Ident tyList;
    Ident tyChar;
    Ident tyBool;
    Ident takeFun;
    Ident eqFun;
  }

  private static Tables tables() {
    Tables t = new Tables();
    putCtor(t, ":", 2, List.of(Rep.LIFTED, Rep.LIFTED));
    putCtor(t, "[]", 0, List.of());
    putCtor(t, "C#", 1, List.of(Rep.WORD));
    putCtor(t, "True", 0, List.of());
    putCtor(t, "False", 0, List.of());
    putTycon(t, "List");
    putTycon(t, "Char");
    putTycon(t, "Bool");
    t.consColon = t.ctors.get(ctorKey(GHC_UNIT, TYPES_MODULE, ":")).id();
    t.consNil = t.ctors.get(ctorKey(GHC_UNIT, TYPES_MODULE, "[]")).id();
    t.conChar = t.ctors.get(ctorKey(GHC_UNIT, TYPES_MODULE, "C#")).id();
    t.conTrue = t.ctors.get(ctorKey(GHC_UNIT, TYPES_MODULE, "True")).id();
    t.conFalse = t.ctors.get(ctorKey(GHC_UNIT, TYPES_MODULE, "False")).id();
    t.tyList = t.tycons.get("List").id();
    t.tyChar = t.tycons.get("Char").id();
    t.tyBool = t.tycons.get("Bool").id();
    t.takeFun = extIdent(GHC_UNIT, LIST_MODULE, "$wunsafeTake");
    t.eqFun = extIdent(GHC_UNIT, BASE_MODULE, "eqString");
    t.exts.put(extKey(GHC_UNIT, LIST_MODULE, "$wunsafeTake"),
        new External(t.takeFun, 2, "function", "other", LIFTED, false));
    t.exts.put(extKey(GHC_UNIT, BASE_MODULE, "eqString"),
        new External(t.eqFun, 2, "function", "other", LIFTED, false));
    return t;
  }

  private static void putCtor(Tables t, String name, int repArity, List<Rep> fieldReps) {
    Ident id = ctorIdent(GHC_UNIT, TYPES_MODULE, name);
    t.ctors.put(ctorKey(GHC_UNIT, TYPES_MODULE, name),
        new Constructor(id, tyconIdent(GHC_UNIT, TYPES_MODULE, name + "#ty"),
            name.equals(":") ? 2 : 1, repArity, fieldReps, null));
  }

  private static void putTycon(Tables t, String name) {
    Ident id = tyconIdent(GHC_UNIT, TYPES_MODULE, name);
    t.tycons.put(name, new TyConEntry(id, List.of(), List.of()));
  }

  private static AltType algAlt(Ident tycon) {
    return new AltType("alg", 0, tycon, null);
  }

  private static ConE conTrue(Tables t) {
    return new ConE(t.conTrue, List.of(), List.of());
  }

  private static ConE conFalse(Tables t) {
    return new ConE(t.conFalse, List.of(), List.of());
  }

  /** Top-level function binder for a probe entry. */
  private static Bind topFun(String name, Closure cl) {
    Map<String, Object> id = new LinkedHashMap<>();
    id.put("entity", "binding");
    id.put("module", MODULE);
    id.put("name", name);
    id.put("ns", "v");
    id.put("unit", UNIT);
    Ident fun = new Ident(
        ghcjvm.rts.Json.render(id), "binding", UNIT, MODULE, "v", name, null, -1);
    return new Bind(new Binder(fun, LIFTED, false), cl);
  }

  private static Doc docOf(Tables t, List<Bind> topBinds) {
    List<Item> items = List.of(new BindGroup(false, List.copyOf(topBinds)));
    return new Doc(UNIT, MODULE, List.of(), items, t.ctors, t.tycons, t.exts,
        new Interface("0", Map.of()));
  }

  /**
   * The instantiate shape from Step 4a: {@code case ($wunsafeTake ww s) of t
   * -> case (eqString t needle) of {True -> ...; False -> ...}} with
   * variable length and variable needle (dynamic path).
   */
  private static Doc caseShapeDoc(Tables t) {
    Binder ww = binder("ww", INTS);
    Binder s = binder("s", LIFTED);
    Binder needle = binder("needle", LIFTED);
    Binder p = binder("p", LIFTED);
    Binder w = binder("w", LIFTED);
    Expr inner = new CaseE(new App(t.eqFun,
        List.of(new VarArg(p.id()), new VarArg(needle.id()))),
        w, algAlt(t.tyBool),
        List.of(
            new Alt("data", t.conTrue, null, List.of(), conTrue(t)),
            new Alt("data", t.conFalse, null, List.of(), conFalse(t))));
    Expr body = new CaseE(
        new App(t.takeFun, List.of(new VarArg(ww.id()), new VarArg(s.id()))),
        p, algAlt(t.tyList),
        List.of(new Alt("default", null, null, List.of(), inner)));
    Closure go = new Closure("reentrant", "current", List.of(),
        List.of(ww, s, needle), body, LIFTED, false);
    return docOf(t, List.of(topFun("goCase", go)));
  }

  /**
   * {@code let t = $wunsafeTake ww xs in case (eqString t ys) of ...} (or
   * the flipped {@code eqString ys t} when {@code flipped}).
   */
  private static Doc letShapeDoc(Tables t, boolean flipped) {
    Binder ww = binder("ww", INTS);
    Binder xs = binder("xs", LIFTED);
    Binder ys = binder("ys", LIFTED);
    Binder tb = binder("t", LIFTED);
    Binder w = binder("w", LIFTED);
    Closure takeThunk = new Closure("updatable", "current",
        List.of(ww.id(), xs.id()), List.of(),
        new App(t.takeFun, List.of(new VarArg(ww.id()), new VarArg(xs.id()))),
        LIFTED, false);
    Arg first = flipped ? new VarArg(ys.id()) : new VarArg(tb.id());
    Arg second = flipped ? new VarArg(tb.id()) : new VarArg(ys.id());
    Expr inner = new CaseE(new App(t.eqFun, List.of(first, second)),
        w, algAlt(t.tyBool),
        List.of(
            new Alt("data", t.conTrue, null, List.of(), conTrue(t)),
            new Alt("data", t.conFalse, null, List.of(), conFalse(t))));
    Expr body = new LetE(false, false, List.of(new Bind(tb, takeThunk)), inner);
    Closure go = new Closure("reentrant", "current", List.of(),
        List.of(ww, xs, ys), body, LIFTED, false);
    return docOf(t, List.of(topFun(flipped ? "goLetR" : "goLet", go)));
  }

  private static long rewrote(OptCtx ctx, String rule) {
    return ctx.statsFor(CharBuilderSinkPass.NAME).counters()
        .getOrDefault("rewrote/" + rule, 0L);
  }

  private static Doc runPass(OptCtx ctx, Doc doc) {
    return new CharBuilderSinkPass().apply(ctx, doc);
  }

  /** All top-level binds in every group, by binder name. */
  private static Map<String, Bind> allTopBinds(Doc doc) {
    Map<String, Bind> out = new LinkedHashMap<>();
    for (Item item : doc.bindings()) {
      if (item instanceof BindGroup g) {
        for (Bind b : g.binds()) {
          out.put(b.binder().id().name(), b);
        }
      }
    }
    return out;
  }

  /** The minted worker closure whose top-level name starts with {@code prefix}. */
  private static Bind findWorker(Doc doc, String prefix) {
    for (Item item : doc.bindings()) {
      if (item instanceof BindGroup g) {
        for (Bind b : g.binds()) {
          if (b.binder().id().name().startsWith(prefix)
              && b.rhs() instanceof Closure) {
            return b;
          }
        }
      }
    }
    return null;
  }

  private static boolean inRecursiveGroup(Doc doc, String workerName) {
    for (Item item : doc.bindings()) {
      if (item instanceof BindGroup g && g.rec()) {
        for (Bind b : g.binds()) {
          if (b.binder().id().name().equals(workerName)) {
            return true;
          }
        }
      }
    }
    return false;
  }

  // ------------------------------------------------------- $jvmDirect verdicts

  /** Mirror of the Wave 34B admission probe: is {@code workerKey} $jvmDirect? */
  private static boolean isJvmDirect(Doc doc, String workerKey) {
    Map<String, Closure> topFns = new LinkedHashMap<>();
    Map<String, Closure> allRhs = new LinkedHashMap<>();
    for (Item item : doc.bindings()) {
      if (item instanceof BindGroup g) {
        for (Bind b : g.binds()) {
          if (b.rhs() instanceof Closure cl) {
            allRhs.put(b.binder().id().key(), cl);
            topFns.put(b.binder().id().key(), cl);
          }
        }
      }
    }
    Map<String, PureWorkerLowering.Verdict> pure = PureWorkerLowering.analyze(
        topFns, allRhs,
        key -> {
          Constructor kc = doc.constructors().get(key);
          return kc == null ? null : kc.fieldReps();
        },
        k -> false);
    java.util.Set<String> pureCalled = PureWorkerLowering.calledKeys(allRhs, topFns);
    JvmDirectWorkerLowering.Analysis analysis = JvmDirectWorkerLowering.analyze(
        topFns, allRhs,
        key -> {
          Constructor kc = doc.constructors().get(key);
          return kc == null ? null : kc.fieldReps();
        },
        key -> {
          Constructor kc = doc.constructors().get(key);
          return kc != null && "tuple".equals(kc.unboxed());
        },
        k -> false,
        k -> pure.getOrDefault(k, PureWorkerLowering.Verdict.NONE).pureRec(),
        pure, pureCalled, Map.of());
    JvmDirectWorkerLowering.Verdict v = analysis.verdicts().get(workerKey);
    return v != null && v.jvmDirect();
  }

  // ------------------------------------------------- worker order assertions

  /** Outermost case scrutinee variable key of a worker body. */
  private static String outerScrutineeKey(Closure worker) {
    if (worker.body() instanceof CaseE c
        && c.scrut() instanceof App a
        && a.args().isEmpty()
        && a.fun() != null) {
      return a.fun().key();
    }
    return null;
  }

  private record FoundWwCase(CaseE wwCase, List<Alt> ancestors) {}

  private static FoundWwCase findWwCase(Expr e, String wwKey, List<Alt> ancestors) {
    if (e instanceof CaseE c) {
      if (c.scrut() instanceof App a
          && a.args().isEmpty()
          && a.fun() != null
          && a.fun().key().equals(wwKey)
          && "prim".equals(c.altType().t())) {
        return new FoundWwCase(c, List.copyOf(ancestors));
      }
      FoundWwCase inScrut = findWwCaseScrut(c.scrut(), wwKey, ancestors);
      if (inScrut != null) {
        return inScrut;
      }
      for (Alt a2 : c.alts()) {
        List<Alt> next = new ArrayList<>(ancestors);
        next.add(a2);
        FoundWwCase inAlt = findWwCase(a2.rhs(), wwKey, next);
        if (inAlt != null) {
          return inAlt;
        }
      }
      return null;
    }
    if (e instanceof LetE l) {
      for (Bind b : l.binds()) {
        if (b.rhs() instanceof Closure cl) {
          FoundWwCase inBind = findWwCase(cl.body(), wwKey, ancestors);
          if (inBind != null) {
            return inBind;
          }
        }
      }
      return findWwCase(l.body(), wwKey, ancestors);
    }
    return null;
  }

  private static FoundWwCase findWwCaseScrut(Expr scrut, String wwKey, List<Alt> ancestors) {
    if (scrut instanceof App || scrut instanceof ConE || scrut instanceof OpE) {
      return null;
    }
    if (scrut instanceof CaseE || scrut instanceof LetE) {
      return findWwCase(scrut, wwKey, ancestors);
    }
    return null;
  }

  private static void collectVarKeys(Expr e, java.util.Set<String> out) {
    if (e instanceof App a) {
      out.add(a.fun().key());
      for (Arg arg : a.args()) {
        if (arg instanceof VarArg v) {
          out.add(v.id().key());
        }
      }
      return;
    }
    if (e instanceof ConE) {
      return;
    }
    if (e instanceof OpE o) {
      for (Arg arg : o.args()) {
        if (arg instanceof VarArg v) {
          out.add(v.id().key());
        }
      }
      return;
    }
    if (e instanceof CaseE c) {
      collectVarKeys(c.scrut(), out);
      for (Alt a : c.alts()) {
        collectVarKeys(a.rhs(), out);
      }
      return;
    }
    if (e instanceof LetE l) {
      for (Bind b : l.binds()) {
        if (b.rhs() instanceof Closure cl) {
          collectVarKeys(cl.body(), out);
        }
      }
      collectVarKeys(l.body(), out);
    }
  }

  /** The self-recursive call of a worker body (fun key == worker key). */
  private static App findRecCall(Expr e, String workerKey) {
    if (e instanceof App a) {
      if (a.fun().key().equals(workerKey)) {
        return a;
      }
      return null;
    }
    if (e instanceof CaseE c) {
      App inScrut = c.scrut() instanceof App a && a.fun().key().equals(workerKey) ? a : null;
      if (inScrut != null) {
        return inScrut;
      }
      for (Alt a : c.alts()) {
        App inAlt = findRecCall(a.rhs(), workerKey);
        if (inAlt != null) {
          return inAlt;
        }
      }
      return null;
    }
    if (e instanceof LetE l) {
      for (Bind b : l.binds()) {
        if (b.rhs() instanceof Closure cl) {
          App inBind = findRecCall(cl.body(), workerKey);
          if (inBind != null) {
            return inBind;
          }
        }
      }
      return findRecCall(l.body(), workerKey);
    }
    return null;
  }

  private static void checkWorkerOrder(
      String tag, Tables t, Bind workerBind, boolean flipped, Closure worker) {
    String wwKey = worker.args().get(0).id().key();
    String firstListKey = worker.args().get(flipped ? 2 : 1).id().key();
    check(tag + "-outer-forces-first-arg",
        firstListKey.equals(outerScrutineeKey(worker)),
        "outer=" + outerScrutineeKey(worker));
    FoundWwCase found = findWwCase(worker.body(), wwKey, List.of());
    check(tag + "-ww-case-present", found != null, "no prim case on ww");
    if (found == null) {
      return;
    }
    boolean underCharCase = false;
    boolean underCharEq = false;
    for (Alt a : found.ancestors()) {
      if ("data".equals(a.c()) && a.con() != null
          && a.con().key().equals(t.conChar.key())) {
        underCharCase = true;
      }
      if ("lit".equals(a.c()) && a.lit() != null && "1".equals(a.lit().value())) {
        underCharEq = true;
      }
    }
    check(tag + "-ww-under-char-case", underCharCase, "ww not under C# case");
    check(tag + "-ww-under-char-eq", underCharEq, "ww not under eqChar# success");
    // The ww ==# 1# base case: the needle tail is forced, the taken tail is not.
    Expr baseRhs = null;
    for (Alt a : found.wwCase().alts()) {
      if ("lit".equals(a.c()) && a.lit() != null && "1".equals(a.lit().value())) {
        baseRhs = a.rhs();
      }
    }
    check(tag + "-base-present", baseRhs != null, "no ww ==# 1# arm");
    App recCall = findRecCall(worker.body(), workerBind.binder().id().key());
    check(tag + "-rec-present", recCall != null && recCall.args().size() == 3,
        "no 3-arg self call");
    if (baseRhs == null || recCall == null) {
      return;
    }
    String takenTail = ((VarArg) recCall.args().get(1)).id().key();
    String needleTail = ((VarArg) recCall.args().get(2)).id().key();
    java.util.Set<String> baseKeys = new java.util.LinkedHashSet<>();
    collectVarKeys(baseRhs, baseKeys);
    check(tag + "-base-forces-needle-tail", baseKeys.contains(needleTail),
        "base does not force the live tail");
    check(tag + "-base-skips-taken-tail", !baseKeys.contains(takenTail),
        "base forces the taken tail");
  }

  // ------------------------------------------------------- worker interpreter

  /**
   * Minimal evaluator for the generated worker bodies (CaseE/App/ConE/OpE
   * over list/char/bool/int values with an explicit bottom). It executes
   * the actual generated JSTG, so the forcing order it exhibits is the
   * worker's own — any order deviation in the body shows up as a
   * value/divergence mismatch against the native oracle table below.
   */
  private sealed interface Val permits Val.VNil, Val.VCons, Val.VInt, Val.VWord,
      Val.VBool, Val.VBottom {
    record VNil() implements Val {}
    record VCons(Val head, Val tail) implements Val {}
    record VInt(long v) implements Val {}
    record VWord(long v) implements Val {}
    record VBool(boolean v) implements Val {}
    record VBottom() implements Val {}
  }

  private static final class ForceBottom extends RuntimeException {
    private static final long serialVersionUID = 1L;

    ForceBottom() {
      super("forced bottom");
    }
  }

  private static Val force(Val v) {
    if (v instanceof Val.VBottom) {
      throw new ForceBottom();
    }
    return v;
  }

  private static Val str(String s) {
    Val out = new Val.VNil();
    for (int i = s.length() - 1; i >= 0; i--) {
      out = new Val.VCons(new Val.VWord(s.charAt(i)), out);
    }
    return out;
  }

  private static Val strTailErr(String prefix) {
    Val out = new Val.VBottom();
    for (int i = prefix.length() - 1; i >= 0; i--) {
      out = new Val.VCons(new Val.VWord(prefix.charAt(i)), out);
    }
    return out;
  }

  private static Val evalArg(Arg arg, Map<String, Val> env) {
    if (arg instanceof VarArg v) {
      Val got = env.get(v.id().key());
      if (got == null) {
        throw new AssertionError("unbound var " + v.id().key());
      }
      return force(got);
    }
    if (arg instanceof LitArg l && "number".equals(l.lit().kind())) {
      return new Val.VInt(Long.parseLong(l.lit().value()));
    }
    throw new AssertionError("unsupported arg " + arg);
  }

  private static Val eval(Expr e, Map<String, Val> env, Tables t, Closure self, String selfKey) {
    if (e instanceof App a) {
      if (a.fun().key().equals(selfKey)) {
        List<Val> vs = new ArrayList<>();
        for (Arg arg : a.args()) {
          // Call arguments are passed lazy: a bottom argument is only
          // forced when the body scrutinizes it.
          if (arg instanceof VarArg v) {
            Val got = env.get(v.id().key());
            if (got == null) {
              throw new AssertionError("unbound var " + v.id().key());
            }
            vs.add(got);
          } else if (arg instanceof LitArg l && "number".equals(l.lit().kind())) {
            vs.add(new Val.VInt(Long.parseLong(l.lit().value())));
          } else {
            throw new AssertionError("unsupported call arg " + arg);
          }
        }
        Map<String, Val> inner = new LinkedHashMap<>();
        List<Binder> formals = self.args();
        for (int i = 0; i < formals.size(); i++) {
          inner.put(formals.get(i).id().key(), vs.get(i));
        }
        return eval(self.body(), inner, t, self, selfKey);
      }
      Val got = env.get(a.fun().key());
      if (got == null) {
        throw new AssertionError("unbound scrutinee " + a.fun().key());
      }
      return force(got);
    }
    if (e instanceof ConE c) {
      if (c.con().key().equals(t.conTrue.key())) {
        return new Val.VBool(true);
      }
      if (c.con().key().equals(t.conFalse.key())) {
        return new Val.VBool(false);
      }
      throw new AssertionError("unsupported con " + c.con().key());
    }
    if (e instanceof OpE o) {
      if ("eqChar#".equals(o.op().name())) {
        Val x = evalArg(o.args().get(0), env);
        Val y = evalArg(o.args().get(1), env);
        if (x instanceof Val.VWord xw && y instanceof Val.VWord yw) {
          return new Val.VInt(xw.v() == yw.v() ? 1L : 0L);
        }
        throw new AssertionError("eqChar# on non-words");
      }
      if ("-#".equals(o.op().name())) {
        long x = asInt(evalArg(o.args().get(0), env));
        long y = asInt(evalArg(o.args().get(1), env));
        return new Val.VInt(x - y);
      }
      throw new AssertionError("unsupported op " + o.op().name());
    }
    if (e instanceof CaseE c) {
      Val v = eval(c.scrut(), env, t, self, selfKey);
      Map<String, Val> inner = new LinkedHashMap<>(env);
      inner.put(c.binder().id().key(), v);
      for (Alt a : c.alts()) {
        if ("default".equals(a.c())) {
          return eval(a.rhs(), inner, t, self, selfKey);
        }
        if ("data".equals(a.c()) && a.con() != null) {
          if (a.con().key().equals(t.consNil.key()) && v instanceof Val.VNil) {
            return eval(a.rhs(), inner, t, self, selfKey);
          }
          if (a.con().key().equals(t.consColon.key()) && v instanceof Val.VCons cons) {
            if (a.binders().size() == 2) {
              inner.put(a.binders().get(0).id().key(), cons.head());
              inner.put(a.binders().get(1).id().key(), cons.tail());
            }
            return eval(a.rhs(), inner, t, self, selfKey);
          }
          if (a.con().key().equals(t.conChar.key()) && v instanceof Val.VWord w) {
            if (a.binders().size() == 1) {
              inner.put(a.binders().get(0).id().key(), new Val.VWord(w.v()));
            }
            return eval(a.rhs(), inner, t, self, selfKey);
          }
          continue;
        }
        if ("lit".equals(a.c()) && a.lit() != null && v instanceof Val.VInt n) {
          if (Long.toString(n.v()).equals(a.lit().value())) {
            return eval(a.rhs(), inner, t, self, selfKey);
          }
          continue;
        }
      }
      throw new AssertionError("no alt matched for " + v);
    }
    throw new AssertionError("unsupported expr " + e.getClass());
  }

  private static long asInt(Val v) {
    if (v instanceof Val.VInt n) {
      return n.v();
    }
    throw new AssertionError("expected int, got " + v);
  }

  private static String runWorker(
      Tables t, Closure worker, String workerKey, long ww, Val xs, Val ys) {
    Map<String, Val> env = new LinkedHashMap<>();
    List<Binder> formals = worker.args();
    env.put(formals.get(0).id().key(), new Val.VInt(ww));
    env.put(formals.get(1).id().key(), xs);
    env.put(formals.get(2).id().key(), ys);
    try {
      Val out = eval(worker.body(), env, t, worker, workerKey);
      if (out instanceof Val.VBool b) {
        return b.v() ? "True" : "False";
      }
      return "NONBOOL:" + out;
    } catch (ForceBottom fb) {
      return "BOTTOM";
    }
  }

  private static void checkWorkerBehavior(
      String tag, Tables t, Bind workerBind, long[] wws, Val[] xss, Val[] yss,
      String[] want) {
    Closure worker = (Closure) workerBind.rhs();
    String workerKey = workerBind.binder().id().key();
    for (int i = 0; i < want.length; i++) {
      String got = runWorker(t, worker, workerKey, wws[i], xss[i], yss[i]);
      check(tag + "-case-" + i, want[i].equals(got),
          "ww=" + wws[i] + " want=" + want[i] + " got=" + got);
    }
  }

  // ------------------------------------------------------- behavior tables

  private static void checkUnflippedBehavior(Tables t, Bind worker) {
    Val tailErrA = strTailErr("a");
    Val bottom = new Val.VBottom();
    long[] wws = {1, 1, 1, 1, 0, 3, 3, 3, 3, 5, 5, 1};
    Val[] xss = {tailErrA, tailErrA, tailErrA, bottom, str("ab"), str("abc"),
        str("xbc"), str("axc"), str("abx"), str("ab"), str("abc"), str("ab")};
    Val[] yss = {str("a"), str("ab"), str(""), str(""), str(""), str("abc"),
        str("abc"), str("abc"), str("abc"), str("abc"), str("abcd"), str("a")};
    String[] want = {"True", "False", "False", "BOTTOM", "False", "True",
        "False", "False", "False", "False", "False", "True"};
    checkWorkerBehavior("w34m-unflipped", t, worker, wws, xss, yss, want);
  }

  private static void checkFlippedBehavior(Tables t, Bind worker) {
    Val tailErrA = strTailErr("a");
    Val bottom = new Val.VBottom();
    long[] wws = {1, 1, 1, 1, 0, 3, 3, 3};
    Val[] xss = {tailErrA, tailErrA, tailErrA, bottom, str("ab"), str("abc"),
        str("abc"), str("xbc")};
    Val[] yss = {str("a"), str("ab"), str(""), str(""), str(""), str("abc"),
        str("axc"), str("abc")};
    // The error case diverges exactly like native GHC (both argument orders
    // raise); the task text's flipped-False claim contradicts the oracle.
    String[] want = {"True", "False", "False", "BOTTOM", "False", "True",
        "False", "False"};
    checkWorkerBehavior("w34m-flipped", t, worker, wws, xss, yss, want);
  }

  // ------------------------------------------------------- refusal fixtures

  /** Same as {@link #letShapeDoc} but the body uses {@code t} twice. */
  private static Doc letTwoUseDoc(Tables t) {
    Binder ww = binder("ww", INTS);
    Binder xs = binder("xs", LIFTED);
    Binder ys = binder("ys", LIFTED);
    Binder ys2 = binder("ys2", LIFTED);
    Binder tb = binder("t", LIFTED);
    Binder w = binder("w", LIFTED);
    Closure takeThunk = new Closure("updatable", "current",
        List.of(ww.id(), xs.id()), List.of(),
        new App(t.takeFun, List.of(new VarArg(ww.id()), new VarArg(xs.id()))),
        LIFTED, false);
    Expr inner = new CaseE(new App(t.eqFun,
        List.of(new VarArg(tb.id()), new VarArg(ys.id()))),
        w, algAlt(t.tyBool),
        List.of(
            new Alt("data", t.conTrue, null, List.of(),
                new App(t.eqFun, List.of(new VarArg(tb.id()), new VarArg(ys2.id())))),
            new Alt("data", t.conFalse, null, List.of(), conFalse(t))));
    Expr body = new LetE(false, false, List.of(new Bind(tb, takeThunk)), inner);
    Closure go = new Closure("reentrant", "current", List.of(),
        List.of(ww, xs, ys, ys2), body, LIFTED, false);
    return docOf(t, List.of(topFun("goTwoUse", go)));
  }

  /** The single use hides behind a nested thunk (closure boundary). */
  private static Doc letNestedThunkDoc(Tables t) {
    Binder ww = binder("ww", INTS);
    Binder xs = binder("xs", LIFTED);
    Binder ys = binder("ys", LIFTED);
    Binder tb = binder("t", LIFTED);
    Binder u = binder("u", LIFTED);
    Closure takeThunk = new Closure("updatable", "current",
        List.of(ww.id(), xs.id()), List.of(),
        new App(t.takeFun, List.of(new VarArg(ww.id()), new VarArg(xs.id()))),
        LIFTED, false);
    Closure useThunk = new Closure("updatable", "current",
        List.of(tb.id(), ys.id()), List.of(),
        new App(t.eqFun, List.of(new VarArg(tb.id()), new VarArg(ys.id()))),
        LIFTED, false);
    Expr body = new LetE(false, false, List.of(new Bind(tb, takeThunk)),
        new LetE(false, false, List.of(new Bind(u, useThunk)),
            new App(u.id(), List.of())));
    Closure go = new Closure("reentrant", "current", List.of(),
        List.of(ww, xs, ys), body, LIFTED, false);
    return docOf(t, List.of(topFun("goNested", go)));
  }

  /** A case binder on the path shadows {@code ww}. */
  private static Doc letShadowedDoc(Tables t) {
    Binder ww = binder("ww", INTS);
    Binder xs = binder("xs", LIFTED);
    Binder ys = binder("ys", LIFTED);
    Binder tb = binder("t", LIFTED);
    Binder w = binder("w", LIFTED);
    Binder b = binder("b", LIFTED);
    Binder hd = binder("hd", LIFTED);
    Binder tl = binder("tl", LIFTED);
    Closure takeThunk = new Closure("updatable", "current",
        List.of(ww.id(), xs.id()), List.of(),
        new App(t.takeFun, List.of(new VarArg(ww.id()), new VarArg(xs.id()))),
        LIFTED, false);
    Expr use = new App(t.eqFun, List.of(new VarArg(tb.id()), new VarArg(ys.id())));
    Expr body = new LetE(false, false, List.of(new Bind(tb, takeThunk)),
        new CaseE(new App(xs.id(), List.of()), b, algAlt(t.tyList),
            List.of(
                new Alt("data", t.consColon, null,
                    // Shadow ww with the identical key on the path.
                    List.of(new Binder(ww.id(), LIFTED, false), tl), use),
                new Alt("default", null, null, List.of(), conFalse(t)))));
    Closure go = new Closure("reentrant", "current", List.of(),
        List.of(ww, xs, ys), body, LIFTED, false);
    return docOf(t, List.of(topFun("goShadow", go)));
  }

  /** The single use is not an {@code eqString} application. */
  private static Doc letNonEqDoc(Tables t) {
    Binder ww = binder("ww", INTS);
    Binder xs = binder("xs", LIFTED);
    Binder tb = binder("t", LIFTED);
    Closure takeThunk = new Closure("updatable", "current",
        List.of(ww.id(), xs.id()), List.of(),
        new App(t.takeFun, List.of(new VarArg(ww.id()), new VarArg(xs.id()))),
        LIFTED, false);
    Expr body = new LetE(false, false, List.of(new Bind(tb, takeThunk)),
        new ConE(t.consColon, List.of(new VarArg(tb.id())),
            List.of(LIFTED, LIFTED)));
    Closure go = new Closure("reentrant", "current", List.of(),
        List.of(ww, xs), body, LIFTED, false);
    return docOf(t, List.of(topFun("goNonEq", go)));
  }

  /** Tables without {@code C#}: the worker must be refused cleanly. */
  private static Tables tablesNoChar() {
    Tables full = tables();
    Tables t = new Tables();
    t.ctors.putAll(full.ctors);
    t.ctors.remove(ctorKey(GHC_UNIT, TYPES_MODULE, "C#"));
    t.tycons.putAll(full.tycons);
    t.exts.putAll(full.exts);
    t.consColon = full.consColon;
    t.consNil = full.consNil;
    t.conChar = null;
    t.conTrue = full.conTrue;
    t.conFalse = full.conFalse;
    t.tyList = full.tyList;
    t.tyChar = full.tyChar;
    t.tyBool = full.tyBool;
    t.takeFun = full.takeFun;
    t.eqFun = full.eqFun;
    return t;
  }

  // ------------------------------------------------------- firing checks

  private static void collectBindNames(Expr e, java.util.Set<String> out) {
    if (e instanceof LetE l) {
      for (Bind b : l.binds()) {
        out.add(b.binder().id().name());
        if (b.rhs() instanceof Closure cl) {
          collectBindNames(cl.body(), out);
        }
      }
      collectBindNames(l.body(), out);
    } else if (e instanceof CaseE c) {
      for (Alt a : c.alts()) {
        collectBindNames(a.rhs(), out);
      }
    }
  }

  private static void checkCaseShape() {
    Tables t = tables();
    OptCtx ctx = new OptCtx(true, 4);
    Doc out = runPass(ctx, caseShapeDoc(t));
    check("w34m-case-take-eq-prefix", rewrote(ctx, "take-eq-prefix") >= 1,
        "take-eq-prefix=" + rewrote(ctx, "take-eq-prefix"));
    check("w34m-case-eq-take-prefix", rewrote(ctx, "eq-take-prefix") >= 1,
        "eq-take-prefix=" + rewrote(ctx, "eq-take-prefix"));
    Bind worker = findWorker(out, "cbs_eqTakePrefix");
    check("w34m-case-worker-minted", worker != null, "no worker");
    if (worker == null) {
      return;
    }
    Closure cl = (Closure) worker.rhs();
    check("w34m-case-worker-closed", cl.free().isEmpty()
        && "reentrant".equals(cl.update()), "free=" + cl.free());
    check("w34m-case-worker-arity", cl.args().size() == 3
        && cl.args().get(0).reps().equals(INTS)
        && cl.args().get(1).reps().equals(LIFTED)
        && cl.args().get(2).reps().equals(LIFTED), "args=" + cl.args());
    check("w34m-case-worker-rec-group",
        inRecursiveGroup(out, worker.binder().id().name()), "not in rec group");
    check("w34m-case-worker-direct",
        isJvmDirect(out, worker.binder().id().key()), "not $jvmDirect");
    checkWorkerOrder("w34m-case", t, worker, false, cl);
    try {
      JstgVerify.verify(out);
      check("w34m-case-verify", true);
    } catch (RuntimeException e) {
      check("w34m-case-verify", false, e.toString());
    }
    checkUnflippedBehavior(t, worker);
  }

  private static void checkLetShape(boolean flipped) {
    String tag = flipped ? "w34m-letR" : "w34m-let";
    Tables t = tables();
    OptCtx ctx = new OptCtx(true, 4);
    Doc out = runPass(ctx, letShapeDoc(t, flipped));
    check(tag + "-fired", rewrote(ctx, "eq-take-prefix") >= 1,
        "eq-take-prefix=" + rewrote(ctx, "eq-take-prefix"));
    Bind worker = findWorker(out,
        flipped ? "cbs_eqTakePrefixR" : "cbs_eqTakePrefix");
    check(tag + "-worker-minted", worker != null, "no worker");
    if (worker == null) {
      return;
    }
    // The sibling worker must not be minted for a single-site module.
    Bind other = findWorker(out,
        flipped ? "cbs_eqTakePrefix" : "cbs_eqTakePrefixR");
    boolean otherIsSelf = other != null
        && other.binder().id().key().equals(worker.binder().id().key());
    check(tag + "-sibling-absent", other == null || otherIsSelf,
        "unexpected sibling worker");
    Closure cl = (Closure) worker.rhs();
    check(tag + "-worker-closed", cl.free().isEmpty()
        && "reentrant".equals(cl.update()), "free=" + cl.free());
    check(tag + "-worker-rec-group",
        inRecursiveGroup(out, worker.binder().id().name()), "not in rec group");
    check(tag + "-worker-direct",
        isJvmDirect(out, worker.binder().id().key()), "not $jvmDirect");
    checkWorkerOrder(tag, t, worker, flipped, cl);
    // The thunk is gone and the eqString call targets the worker.
    java.util.Set<String> bindNames = new java.util.LinkedHashSet<>();
    for (Item item : out.bindings()) {
      if (item instanceof BindGroup g) {
        for (Bind b : g.binds()) {
          if (b.rhs() instanceof Closure c
              && (c.body() instanceof LetE || c.body() instanceof CaseE)) {
            collectBindNames(c.body(), bindNames);
          }
        }
      }
    }
    check(tag + "-thunk-dropped", bindNames.stream().noneMatch(n -> n.startsWith("t_")),
        "thunk retained: " + bindNames);
    try {
      JstgVerify.verify(out);
      check(tag + "-verify", true);
    } catch (RuntimeException e) {
      check(tag + "-verify", false, e.toString());
    }
    if (flipped) {
      checkFlippedBehavior(t, worker);
    } else {
      checkUnflippedBehavior(t, worker);
    }
  }

  private static void checkRefusals() {
    Tables t = tables();
    OptCtx ctxTwo = new OptCtx(true, 4);
    runPass(ctxTwo, letTwoUseDoc(t));
    check("w34m-refuse-two-use", rewrote(ctxTwo, "eq-take-prefix") == 0,
        "fired on multi-use");
    OptCtx ctxNested = new OptCtx(true, 4);
    runPass(ctxNested, letNestedThunkDoc(t));
    check("w34m-refuse-nested", rewrote(ctxNested, "eq-take-prefix") == 0,
        "fired across closure boundary");
    OptCtx ctxShadow = new OptCtx(true, 4);
    runPass(ctxShadow, letShadowedDoc(t));
    check("w34m-refuse-shadow", rewrote(ctxShadow, "eq-take-prefix") == 0,
        "fired under shadowing");
    OptCtx ctxNonEq = new OptCtx(true, 4);
    runPass(ctxNonEq, letNonEqDoc(t));
    check("w34m-refuse-non-eq", rewrote(ctxNonEq, "eq-take-prefix") == 0,
        "fired on non-eqString use");
    Tables noChar = tablesNoChar();
    OptCtx ctxNoChar = new OptCtx(true, 4);
    Doc outNoChar = runPass(ctxNoChar, letShapeDoc(noChar, false));
    check("w34m-refuse-no-char", rewrote(ctxNoChar, "eq-take-prefix") == 0
        && findWorker(outNoChar, "cbs_eqTakePrefix") == null,
        "fired without C#");
  }

  private static void checkKillSwitch() {
    String key = "ghcjvm.opt.eqTakePrefix";
    String prev = System.getProperty(key);
    System.setProperty(key, "false");
    try {
      Tables t = tables();
      OptCtx ctxLet = new OptCtx(true, 4);
      runPass(ctxLet, letShapeDoc(t, false));
      check("w34m-kill-let", rewrote(ctxLet, "eq-take-prefix") == 0,
          "let shape fired while disabled");
      OptCtx ctxCase = new OptCtx(true, 4);
      runPass(ctxCase, caseShapeDoc(tables()));
      check("w34m-kill-case", rewrote(ctxCase, "eq-take-prefix") == 0
          && rewrote(ctxCase, "take-eq-prefix") == 0,
          "case shape fired while disabled");
    } finally {
      if (prev == null) {
        System.clearProperty(key);
      } else {
        System.setProperty(key, prev);
      }
    }
    Tables t = tables();
    OptCtx ctx = new OptCtx(true, 4);
    runPass(ctx, letShapeDoc(t, false));
    check("w34m-kill-restored", rewrote(ctx, "eq-take-prefix") >= 1,
        "switch restore failed");
  }

  // ------------------------------------------------------------------ main

  public static void main(String[] args) {
    checkCaseShape();
    checkLetShape(false);
    checkLetShape(true);
    checkRefusals();
    checkKillSwitch();
    System.out.println("w34m-checks " + checks + " failures=" + FAILURES.size());
    if (!FAILURES.isEmpty()) {
      throw new AssertionError("Wave34M failures: " + FAILURES);
    }
  }
}
