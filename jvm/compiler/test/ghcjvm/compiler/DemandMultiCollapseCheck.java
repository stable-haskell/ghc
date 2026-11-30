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
import ghcjvm.compiler.Jstg.Rep;
import ghcjvm.compiler.Jstg.TickE;
import ghcjvm.compiler.Jstg.VarArg;
import ghcjvm.compiler.opt.DemandThunkElisionPass;
import ghcjvm.compiler.opt.JstgOpt;
import ghcjvm.compiler.opt.OptCtx;
import ghcjvm.rts.Abi;
import ghcjvm.rts.Con;
import ghcjvm.rts.Dispatcher;
import ghcjvm.rts.Fiber;
import ghcjvm.rts.Info;
import ghcjvm.rts.Json;
import ghcjvm.rts.Linker;
import ghcjvm.rts.Loader;
import ghcjvm.rts.Stop;
import java.util.ArrayList;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;

/**
 * INV-QUAL-007 triad for the general multi-bind {@code enclosing-case-collapse}
 * leg of {@code demand-thunk-elision} (rem-p2-perf-sub2x follow-up, INV-QUAL-006).
 *
 * <p>The legacy rule only collapsed {@code let t = RHS in case t of alts} for
 * single-bind lets. The generalized leg also collapses one demanded thunk out
 * of a multi-bind non-recursive group, keeping the sibling binds outside the
 * forced scrutinee: {@code let t = RHS, s.. in case t of alts} becomes {@code
 * let s.. in case RHS of b { alts[t := b] }}. The scrutinee is already
 * demanded, so strictness is unchanged, and the dropped thunk's allocation,
 * update frame, and indirection disappear. Keyed only on binder keys and
 * expression shapes: no benchmark, module, symbol, literal, or constant
 * recognition anywhere.
 *
 * <p>Regression pins the exact pre-fix failure (zero rewrites, thunk kept);
 * positives prove the rewrite fires exactly once, the target bind drops
 * while live siblings survive as updatable thunks, {@link Loader} still
 * accepts both modules, and linked evaluation is identical; negatives
 * prove sibling-capture, scope-capture, join-point, recursive-group, and
 * substitution-capture shapes fail closed with zero rewrites and the
 * target bind retained (or the document returned identically for true
 * no-ops).
 *
 * <p>No allocation delta is claimed: the backend already compiles these
 * small shapes to cell-free direct code (no {@code Thunk} factory invoke
 * in either variant), so the win pinned here is the IR simplification
 * (one fewer binding, no update frame or indirection for the dropped
 * thunk), not a measured byte drop.
 */
public final class DemandMultiCollapseCheck {
  private DemandMultiCollapseCheck() {}

  private static final List<String> FAILURES = new ArrayList<>();

  /** Callable from a harness; returns failure count. */
  public static int run() {
    FAILURES.clear();
    regressionMultiBindCollapse();
    positiveTwoSiblingsKept();
    negativeSiblingMentionsTarget();
    negativeRhsMentionsSibling();
    negativeNoEscapeMulti();
    negativeRecursiveGroup();
    negativeSubstitutionCapture();
    return FAILURES.size();
  }

  public static void main(String[] args) {
    int n = run();
    if (n != 0) {
      System.out.println("failed: " + FAILURES);
      System.exit(1);
    }
    System.out.println("demand-multi-collapse-cases ok");
  }

  private static void check(String name, boolean ok, String detail) {
    System.out.println((ok ? "ok " : "FAIL ") + name + (ok ? "" : ": " + detail));
    if (!ok) {
      FAILURES.add(name);
    }
  }

  private static long rewrites(OptCtx ctx) {
    return ctx.statsFor(DemandThunkElisionPass.NAME).counters()
        .getOrDefault("rewrote/" + DemandThunkElisionPass.ENCLOSING_CASE_COLLAPSE, 0L);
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

  private static final List<Rep> INT = List.of(Rep.INT);
  private static final List<Rep> LIFTED = List.of(Rep.LIFTED);

  private static Ident intBoxId() {
    return conIdent("ghc-internal", "GHC.Internal.Types", "I#");
  }

  private static Constructor intBoxCtor() {
    return new Constructor(intBoxId(), null, 1, 1, INT, null);
  }

  private static Bind fun(Ident id, List<Binder> formals, List<Rep> typeReps, Expr body) {
    return new Bind(topBinder(id, typeReps),
        new Closure("reentrant", "none", List.of(), formals, body, typeReps, false));
  }

  private static Bind topThunk(Ident id, Expr body) {
    return new Bind(topBinder(id, LIFTED),
        new Closure("updatable", "none", List.of(), List.of(), body, LIFTED, false));
  }

  private static Bind localThunk(Binder binder, List<Ident> free, Expr body) {
    return new Bind(binder,
        new Closure("updatable", "none", List.copyOf(free), List.of(), body, LIFTED, false));
  }

  /** Closed local thunk: no outer locals referenced. */
  private static Bind localThunk(Binder binder, Expr body) {
    return localThunk(binder, List.of(), body);
  }

  private static Doc singleGroup(String module, List<Bind> binds, boolean rec,
      Map<String, Constructor> ctors) {
    return new Doc("u", module, List.of(), new ArrayList<Item>(List.of(new BindGroup(rec, binds))),
        ctors, Map.of(), Map.of(),
        new Interface("aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa", Map.of()));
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

  private static void putFiles(Map<String, byte[]> files, Compiled c) throws Exception {
    files.put(c.cg().className + ".class", c.bytes());
    files.put(c.cg().className + ".link.json",
        c.cg().manifest(c.order()).getBytes(java.nio.charset.StandardCharsets.UTF_8));
  }

  private static void checkLoader(Compiled c, String what) {
    try {
      Loader.check(c.cg().className, c.cg().className, c.bytes());
      check("dmc: " + what + " passes Loader.check", true, "");
    } catch (Loader.Rejected rej) {
      check("dmc: " + what + " passes Loader.check", false, String.valueOf(rej));
    }
  }

  private static Info linkEntry(Compiled c, String module, String entry, int arity,
      List<String> argReps, List<String> resultReps) throws Exception {
    Map<String, byte[]> files = new LinkedHashMap<>();
    putFiles(files, c);
    return new Linker(files).link(module, entry, arity, argReps, resultReps);
  }

  private static Fiber freshFiber() {
    return new Fiber(Abi.DEFAULT_FUEL, 1 << 20, false);
  }

  private static int runToDone(Fiber f) {
    int status = Dispatcher.run(f);
    while (status == Abi.YIELD) {
      status = Dispatcher.run(f);
    }
    return status;
  }

  private static long conWord(Object o) {
    if (!(o instanceof Con c)) {
      throw new IllegalStateException("expected Con, got " + o);
    }
    return c.word(0);
  }

  private static Info intBoxInfo() {
    return Info.constructor("I#", 1, new byte[] {Abi.REP_INT});
  }

  private static Con intCon(long v) {
    return Con.make(intBoxInfo(), new long[] {v}, new Object[0]);
  }

  /** Every {@code LetE} bind under {@code e}, including nested closures. */
  private static void collectBinds(Expr e, List<Bind> out) {
    if (e == null) {
      return;
    }
    if (e instanceof LetE l) {
      for (Bind b : l.binds()) {
        out.add(b);
        if (b.rhs() instanceof Closure c) {
          collectBinds(c.body(), out);
        }
      }
      collectBinds(l.body(), out);
    } else if (e instanceof CaseE c) {
      collectBinds(c.scrut(), out);
      for (Alt a : c.alts()) {
        collectBinds(a.rhs(), out);
      }
    } else if (e instanceof TickE t) {
      collectBinds(t.body(), out);
    }
  }

  private static Bind topBind(Doc doc, String key) {
    for (Item item : doc.bindings()) {
      if (item instanceof BindGroup g) {
        for (Bind b : g.binds()) {
          if (b.binder().id().key().equals(key)) {
            return b;
          }
        }
      }
    }
    return null;
  }

  private static boolean hasUpdatableBind(Expr e, String key) {
    List<Bind> binds = new ArrayList<>();
    collectBinds(e, binds);
    for (Bind b : binds) {
      if (b.binder().id().key().equals(key) && b.rhs() instanceof Closure c
          && "updatable".equals(c.update())) {
        return true;
      }
    }
    return false;
  }

  /** True when any {@code LetE} bind under {@code e} carries {@code key}. */
  private static boolean hasAnyBind(Expr e, String key) {
    List<Bind> binds = new ArrayList<>();
    collectBinds(e, binds);
    for (Bind b : binds) {
      if (b.binder().id().key().equals(key)) {
        return true;
      }
    }
    return false;
  }

  private static long runEntry(Info entry, Object arg0) throws Exception {
    Fiber f = freshFiber();
    if (!f.reserve(4, 8)) {
      throw new IllegalStateException("reserve: " + f.faultMessage());
    }
    f.pushInfo(Stop.frame(0, 1));
    f.r[0] = arg0;
    f.next = entry;
    int status = runToDone(f);
    if (status != Abi.DONE) {
      throw new IllegalStateException("status=" + status + " fault=" + f.faultMessage());
    }
    return conWord(f.r[0]);
  }

  // ------------------------------------------------- regression + positives

  /**
   * Regression: {@code let t = f z; u = I# 5 in case t of cb { default ->
   * k cb u }} with {@code k = \a b -> a} lazy in its second argument.
   * The call right-hand side is neither a value nor an indirection, so no
   * pre-existing rule eliminates {@code t} (it is at most demoted); the
   * sibling {@code u} is used only in a captured call-argument position, so
   * no pre-existing rule touches it either. Post-fix the group collapses
   * once, drops {@code t}, keeps {@code u}, and evaluates identically (7).
   */
  private static void regressionMultiBindCollapse() {
    try {
      Map<String, Constructor> ctors = Map.of(intBoxId().key(), intBoxCtor());
      Ident f = gid("u", "DMC", "mkSeven");
      Ident k = gid("u", "DMC", "lazyConst");
      Ident run = gid("u", "DMC", "run");
      Ident x = lid("dmc-x");
      Ident a = lid("dmc-a");
      Ident b2 = lid("dmc-b");
      Ident t = lid("dmc-t");
      Ident u = lid("dmc-u");
      Ident z = lid("dmc-z");
      Ident cb = lid("dmc-cb");
      Bind fBind = fun(f, List.of(localBinder(x, LIFTED)), LIFTED,
          new ConE(intBoxId(), List.of(new LitArg(intLit("7"))), List.of(INT)));
      Bind kBind = fun(k, List.of(localBinder(a, LIFTED), localBinder(b2, LIFTED)), LIFTED,
          new App(a, List.of()));
      Expr altBody = new App(k, List.of(new VarArg(cb), new VarArg(u)));
      Bind runBind = fun(run, List.of(localBinder(z, LIFTED)), LIFTED,
          new LetE(false, false,
              List.of(localThunk(localBinder(t, LIFTED), List.of(z),
                      new App(f, List.of(new VarArg(z)))),
                  localThunk(localBinder(u, LIFTED),
                      new ConE(intBoxId(), List.of(new LitArg(intLit("5"))), List.of(INT)))),
              new CaseE(new App(t, List.of()), localBinder(cb, LIFTED),
                  new AltType("alg", 0, null, null),
                  List.of(new Alt("default", null, null, List.of(), altBody)))));
      Doc pre = singleGroup("DMC", List.of(fBind, kBind, runBind), false, ctors);
      OptCtx ctx = new OptCtx(true, 4);
      Doc post = JstgOpt.run(pre, "demand-thunk-elision", ctx);
      check("dmc: regression multi-bind collapse rewrites once", rewrites(ctx) == 1L,
          "rewrites=" + rewrites(ctx));
      Bind postRun = topBind(post, run.key());
      Expr postBody = postRun != null && postRun.rhs() instanceof Closure c ? c.body() : null;
      check("dmc: regression drops the t bind", postBody != null && !hasAnyBind(postBody, t.key()),
          "t bind retained");
      check("dmc: regression keeps the sibling u thunk",
          postBody != null && hasUpdatableBind(postBody, u.key()),
          "u lost");
      Compiled preC = compileDoc(pre);
      Compiled postC = compileDoc(post);
      checkLoader(preC, "regression pre");
      checkLoader(postC, "regression post");
      Info preInfo = linkEntry(preC, "DMC", "run", 1, List.of("lifted"), List.of("lifted"));
      Info postInfo = linkEntry(postC, "DMC", "run", 1, List.of("lifted"), List.of("lifted"));
      long preV = runEntry(preInfo, intCon(0));
      long postV = runEntry(postInfo, intCon(0));
      check("dmc: regression pre evaluates", preV == 7L, "got=" + preV);
      check("dmc: regression parity", postV == preV, "pre=" + preV + " post=" + postV);
    } catch (Throwable e) {
      check("dmc: regression multi-bind collapse", false, String.valueOf(e));
    }
  }

  /**
   * Positive: two live siblings in captured call-argument positions survive
   * while the call-shaped scrutinee thunk is eliminated; evaluation is
   * identical (7).
   */
  private static void positiveTwoSiblingsKept() {
    try {
      Map<String, Constructor> ctors = Map.of(intBoxId().key(), intBoxCtor());
      Ident f = gid("u", "DMC2", "mkSeven");
      Ident k = gid("u", "DMC2", "const3");
      Ident run = gid("u", "DMC2", "run");
      Ident x = lid("dmc2-x");
      Ident a = lid("dmc2-a");
      Ident b2 = lid("dmc2-b");
      Ident d = lid("dmc2-d");
      Ident t = lid("dmc2-t");
      Ident u = lid("dmc2-u");
      Ident w = lid("dmc2-w");
      Ident z = lid("dmc2-z");
      Ident cb = lid("dmc2-cb");
      Bind fBind = fun(f, List.of(localBinder(x, LIFTED)), LIFTED,
          new ConE(intBoxId(), List.of(new LitArg(intLit("7"))), List.of(INT)));
      Bind kBind = fun(k,
          List.of(localBinder(a, LIFTED), localBinder(b2, LIFTED), localBinder(d, LIFTED)), LIFTED,
          new App(a, List.of()));
      Expr altBody = new App(k, List.of(new VarArg(cb), new VarArg(u), new VarArg(w)));
      Bind runBind = fun(run, List.of(localBinder(z, LIFTED)), LIFTED,
          new LetE(false, false,
              List.of(localThunk(localBinder(t, LIFTED), List.of(z),
                      new App(f, List.of(new VarArg(z)))),
                  localThunk(localBinder(u, LIFTED),
                      new ConE(intBoxId(), List.of(new LitArg(intLit("3"))), List.of(INT))),
                  localThunk(localBinder(w, LIFTED),
                      new ConE(intBoxId(), List.of(new LitArg(intLit("4"))), List.of(INT)))),
              new CaseE(new App(t, List.of()), localBinder(cb, LIFTED),
                  new AltType("alg", 0, null, null),
                  List.of(new Alt("default", null, null, List.of(), altBody)))));
      Doc pre = singleGroup("DMC2", List.of(fBind, kBind, runBind), false, ctors);
      OptCtx ctx = new OptCtx(true, 4);
      Doc post = JstgOpt.run(pre, "demand-thunk-elision", ctx);
      check("dmc: positive two siblings rewrites once", rewrites(ctx) == 1L,
          "rewrites=" + rewrites(ctx));
      Bind postRun = topBind(post, run.key());
      Expr postBody = postRun != null && postRun.rhs() instanceof Closure c ? c.body() : null;
      boolean shape = postBody != null
          && !hasAnyBind(postBody, t.key())
          && hasUpdatableBind(postBody, u.key())
          && hasUpdatableBind(postBody, w.key());
      check("dmc: positive two siblings shape (drop t, keep u+w)", shape, "bad shape");
      Compiled preC = compileDoc(pre);
      Compiled postC = compileDoc(post);
      checkLoader(preC, "two-siblings pre");
      checkLoader(postC, "two-siblings post");
      Info preInfo = linkEntry(preC, "DMC2", "run", 1, List.of("lifted"), List.of("lifted"));
      Info postInfo = linkEntry(postC, "DMC2", "run", 1, List.of("lifted"), List.of("lifted"));
      long preV = runEntry(preInfo, intCon(0));
      long postV = runEntry(postInfo, intCon(0));
      check("dmc: positive two siblings parity", preV == 7L && postV == 7L,
          "pre=" + preV + " post=" + postV);
    } catch (Throwable e) {
      check("dmc: positive two siblings", false, String.valueOf(e));
    }
  }

  // ------------------------------------------------- negatives (fail closed)

  /**
   * True no-op negative: no rule fires anywhere, so the pass must return the
   * document identically (Note [Identity-stable no-op passes]).
   */
  private static void checkNoFireIdentical(String name, Doc pre) {
    try {
      OptCtx ctx = new OptCtx(true, 4);
      Doc post = JstgOpt.run(pre, "demand-thunk-elision", ctx);
      check("dmc: negative " + name + " never rewrites", rewrites(ctx) == 0L,
          "rewrites=" + rewrites(ctx));
      check("dmc: negative " + name + " returns the document identically", post == pre,
          "rebuilt without rewriting");
    } catch (Throwable e) {
      check("dmc: negative " + name, false, String.valueOf(e));
    }
  }

  /**
   * Fail-closed negative: the collapse must not fire, but weaker rules (for
   * example {@code single-entry-demote}) may still mark the bind, so the
   * assertion pins that the target bind survives instead of identity.
   */
  private static void checkNoCollapse(String name, Doc pre, Ident runId, Ident targetId) {
    try {
      OptCtx ctx = new OptCtx(true, 4);
      Doc post = JstgOpt.run(pre, "demand-thunk-elision", ctx);
      check("dmc: negative " + name + " never rewrites", rewrites(ctx) == 0L,
          "rewrites=" + rewrites(ctx));
      Bind postRun = topBind(post, runId.key());
      boolean retained = postRun != null && postRun.rhs() instanceof Closure c
          && hasAnyBind(c.body(), targetId.key());
      check("dmc: negative " + name + " retains the target bind", retained,
          "target bind dropped");
    } catch (Throwable e) {
      check("dmc: negative " + name, false, String.valueOf(e));
    }
  }

  /**
   * Sibling {@code s} mentions the target key, but resolves to the shadowed
   * outer formal of the same key: a valid document where the key-based
   * unambiguity veto must conservatively refuse (and every other rule sees
   * two uses, so the pass returns the document identically).
   */
  private static void negativeSiblingMentionsTarget() {
    Map<String, Constructor> ctors = Map.of(intBoxId().key(), intBoxCtor());
    Ident h = gid("u", "DMCN1", "h");
    Ident run = gid("u", "DMCN1", "run");
    Ident outerT = lid("dmcn1-t");
    Ident t = lid("dmcn1-t");
    Ident s = lid("dmcn1-s");
    Ident cb = lid("dmcn1-cb");
    Bind hBind = topThunk(h,
        new ConE(intBoxId(), List.of(new LitArg(intLit("7"))), List.of(INT)));
    Bind runBind = fun(run, List.of(localBinder(outerT, LIFTED)), LIFTED,
        new LetE(false, false,
            List.of(localThunk(localBinder(t, LIFTED), new App(h, List.of())),
                localThunk(localBinder(s, LIFTED), List.of(outerT), new App(outerT, List.of()))),
            new CaseE(new App(t, List.of()), localBinder(cb, LIFTED),
                new AltType("alg", 0, null, null),
                List.of(new Alt("default", null, null, List.of(), new App(cb, List.of()))))));
    checkNoFireIdentical("sibling-mentions-target",
        singleGroup("DMCN1", List.of(hBind, runBind), false, ctors));
  }

  /**
   * Right-hand side {@code t = f s} mentions the sibling: floating {@code s}
   * outside the forced scrutinee would capture the outer {@code s}.
   */
  private static void negativeRhsMentionsSibling() {
    Map<String, Constructor> ctors = Map.of(intBoxId().key(), intBoxCtor());
    Ident f = gid("u", "DMCN2", "mkNine");
    Ident run = gid("u", "DMCN2", "run");
    Ident x = lid("dmcn2-x");
    Ident sFormal = lid("dmcn2-s");
    Ident sSib = lid("dmcn2-s");
    Ident t = lid("dmcn2-t");
    Ident cb = lid("dmcn2-cb");
    Bind fBind = fun(f, List.of(localBinder(x, LIFTED)), LIFTED,
        new ConE(intBoxId(), List.of(new LitArg(intLit("9"))), List.of(INT)));
    Bind runBind = fun(run, List.of(localBinder(sFormal, LIFTED)), LIFTED,
        new LetE(false, false,
            List.of(localThunk(localBinder(sSib, LIFTED),
                    new ConE(intBoxId(), List.of(new LitArg(intLit("1"))), List.of(INT))),
                localThunk(localBinder(t, LIFTED), List.of(sFormal),
                    new App(f, List.of(new VarArg(sFormal))))),
            new CaseE(new App(t, List.of()), localBinder(cb, LIFTED),
                new AltType("alg", 0, null, null),
                List.of(new Alt("default", null, null, List.of(), new App(cb, List.of()))))));
    checkNoCollapse("rhs-mentions-sibling",
        singleGroup("DMCN2", List.of(fBind, runBind), false, ctors), run, t);
  }

  /** Join points keep their shape even when the scrutinee is demanded. */
  private static void negativeNoEscapeMulti() {
    Map<String, Constructor> ctors = Map.of(intBoxId().key(), intBoxCtor());
    Ident f = gid("u", "DMCN3", "mkSeven");
    Ident k = gid("u", "DMCN3", "lazyConst");
    Ident run = gid("u", "DMCN3", "run");
    Ident x = lid("dmcn3-x");
    Ident a = lid("dmcn3-a");
    Ident b2 = lid("dmcn3-b");
    Ident t = lid("dmcn3-t");
    Ident u = lid("dmcn3-u");
    Ident z = lid("dmcn3-z");
    Ident cb = lid("dmcn3-cb");
    Bind fBind = fun(f, List.of(localBinder(x, LIFTED)), LIFTED,
        new ConE(intBoxId(), List.of(new LitArg(intLit("7"))), List.of(INT)));
    Bind kBind = fun(k, List.of(localBinder(a, LIFTED), localBinder(b2, LIFTED)), LIFTED,
        new App(a, List.of()));
    Bind runBind = fun(run, List.of(localBinder(z, LIFTED)), LIFTED,
        new LetE(true, false,
            List.of(localThunk(localBinder(t, LIFTED), List.of(z),
                    new App(f, List.of(new VarArg(z)))),
                localThunk(localBinder(u, LIFTED),
                    new ConE(intBoxId(), List.of(new LitArg(intLit("5"))), List.of(INT)))),
            new CaseE(new App(t, List.of()), localBinder(cb, LIFTED),
                new AltType("alg", 0, null, null),
                List.of(new Alt("default", null, null, List.of(),
                    new App(k, List.of(new VarArg(cb), new VarArg(u))))))));
    checkNoCollapse("no-escape-multi",
        singleGroup("DMCN3", List.of(fBind, kBind, runBind), false, ctors), run, t);
  }

  /** Recursive groups are never collapsed. */
  private static void negativeRecursiveGroup() {
    Map<String, Constructor> ctors = Map.of(intBoxId().key(), intBoxCtor());
    Ident h = gid("u", "DMCN4", "h");
    Ident run = gid("u", "DMCN4", "run");
    Ident t = lid("dmcn4-t");
    Ident u = lid("dmcn4-u");
    Ident z = lid("dmcn4-z");
    Ident cb = lid("dmcn4-cb");
    Bind hBind = topThunk(h,
        new ConE(intBoxId(), List.of(new LitArg(intLit("7"))), List.of(INT)));
    Bind runBind = fun(run, List.of(localBinder(z, LIFTED)), LIFTED,
        new LetE(false, true,
            List.of(localThunk(localBinder(t, LIFTED), new App(h, List.of())),
                localThunk(localBinder(u, LIFTED),
                    new ConE(intBoxId(), List.of(new LitArg(intLit("5"))), List.of(INT)))),
            new CaseE(new App(t, List.of()), localBinder(cb, LIFTED),
                new AltType("alg", 0, null, null),
                List.of(new Alt("default", null, null, List.of(), new App(cb, List.of()))))));
    checkNoFireIdentical("recursive-group",
        singleGroup("DMCN4", List.of(hBind, runBind), true, ctors));
  }

  /**
   * Capture-avoiding refusal: the alternative both uses the target and
   * rebinds the case-binder key, so substituting the target with the case
   * binder would capture the inserted reference (see Note
   * [Alternative-binder capture] in the pass). The collapse must fail
   * closed with the target bind retained.
   */
  private static void negativeSubstitutionCapture() {
    Map<String, Constructor> ctors = Map.of(intBoxId().key(), intBoxCtor());
    Ident f = gid("u", "DMCN5", "mkSeven");
    Ident run = gid("u", "DMCN5", "run");
    Ident x = lid("dmcn5-x");
    Ident t = lid("dmcn5-t");
    Ident u = lid("dmcn5-u");
    Ident z = lid("dmcn5-z");
    Ident cb = lid("dmcn5-cb");
    Bind fBind = fun(f, List.of(localBinder(x, LIFTED)), LIFTED,
        new ConE(intBoxId(), List.of(new LitArg(intLit("7"))), List.of(INT)));
    Expr altBody = new App(t, List.of());
    Bind runBind = fun(run, List.of(localBinder(z, LIFTED)), LIFTED,
        new LetE(false, false,
            List.of(localThunk(localBinder(t, LIFTED), List.of(z),
                    new App(f, List.of(new VarArg(z)))),
                localThunk(localBinder(u, LIFTED),
                    new ConE(intBoxId(), List.of(new LitArg(intLit("5"))), List.of(INT)))),
            new CaseE(new App(t, List.of()), localBinder(cb, LIFTED),
                new AltType("alg", 0, null, null),
                List.of(new Alt("default", null, null,
                    List.of(localBinder(lid("dmcn5-cb"), LIFTED)), altBody)))));
    checkNoCollapse("substitution-capture",
        singleGroup("DMCN5", List.of(fBind, runBind), false, ctors), run, t);
  }

  // ------------------------------------------------- end of legs
}
