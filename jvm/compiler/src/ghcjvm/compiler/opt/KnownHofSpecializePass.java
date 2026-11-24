// SPDX-License-Identifier: Apache-2.0
package ghcjvm.compiler.opt;

import ghcjvm.compiler.Jstg.Alt;
import ghcjvm.compiler.Jstg.App;
import ghcjvm.compiler.Jstg.Arg;
import ghcjvm.compiler.Jstg.Bind;
import ghcjvm.compiler.Jstg.BindGroup;
import ghcjvm.compiler.Jstg.Binder;
import ghcjvm.compiler.Jstg.CaseE;
import ghcjvm.compiler.Jstg.Closure;
import ghcjvm.compiler.Jstg.ConE;
import ghcjvm.compiler.Jstg.ConRhs;
import ghcjvm.compiler.Jstg.Doc;
import ghcjvm.compiler.Jstg.Expr;
import ghcjvm.compiler.Jstg.Ident;
import ghcjvm.compiler.Jstg.Item;
import ghcjvm.compiler.Jstg.LetE;
import ghcjvm.compiler.Jstg.LitE;
import ghcjvm.compiler.Jstg.OpE;
import ghcjvm.compiler.Jstg.Rhs;
import ghcjvm.compiler.Jstg.TickE;
import ghcjvm.compiler.Jstg.VarArg;
import ghcjvm.rts.Json;
import java.util.ArrayList;
import java.util.HashMap;
import java.util.HashSet;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;
import java.util.Set;
import java.util.TreeMap;

/**
 * Wave 29W pass ({@code "known-hof-specialize"}): specialize higher-order
 * top-level functions at known top-level function arguments.
 *
 * <p>A higher-order function ({@code HOF}) is a top-level single-binding
 * {@code reentrant} closure with a non-empty argument list. A call site
 * {@code App(h, args)} is specializable when it is saturated and at least
 * one argument position carries a {@code VarArg} naming another top-level
 * single-binding {@code reentrant} closure with a non-empty argument list
 * (a known function value; externals never qualify because applied
 * foreign imports lower through {@code OpE}, not {@code App}).
 *
 * <p>Rewrite (all fail-closed): for each distinct {@code (hof, pos->fun)}
 * mapping in document order, up to {@link #MAX_CLONES_PER_HOF} clones per
 * HOF and {@link #MAX_TOTAL_CLONES} clones per document, a fresh
 * top-level non-recursive binding {@code h$hofspecN} is synthesized whose
 * body is the HOF body with the known functions substituted for the
 * specialized formals ({@link Substitution}, which repairs nested
 * {@code free} lists and refuses on capture). Specialized formals are
 * dropped from the clone's argument list, so the clone keeps at least one
 * argument (a fully-applied clone would be a thunk, which top-level
 * admission refuses). Call sites carrying that exact mapping are rewritten
 * to saturated calls of the clone. Sites beyond the clone budget keep the
 * generic call. The generic HOF is never modified or removed.
 *
 * <p>Small wrappers are beta-reduced inside each fresh clone body: an
 * {@code App(g, actuals)} where {@code g} is a top-level single-binding
 * non-recursive {@code reentrant} closure with at most
 * {@link #MAX_WRAPPER_NODES} body nodes, no self-reference, and only
 * non-local free variables inlines {@code g}'s body with formals bound to
 * the actuals (again via {@link Substitution}, fail-closed). Actuals are
 * always {@code Arg}s (variables or literals), so no work duplicates.
 * Before substitution every bound local {@code Binder} inside the wrapper
 * body (including its formals) is alpha-renamed to a fresh
 * {@code hof_inl_} identity: frontend local names reset per top-level
 * function, so inlining without renaming would let wrapper binders
 * clobber same-keyed clone locals that share one JVM local slot in
 * {@code Codegen}. This exposes the wrapped operation (for example a
 * foreign-import worker closure applied by a looping combinator such as
 * the {@code ffi-downcall-upcall} {@code downcalls} loop) directly to the
 * downstream pipeline and {@code lambda-lift}.
 *
 * <p>Clone recursion is tracked exactly: after every rewrite round each
 * single-binding group whose body references its own binder is repaired to
 * {@code rec = true} (with its {@code TopFun} marked non-single), so a
 * self-recursive clone is never mistaken for a non-recursive wrapper or
 * lifted as one.
 *
 * <p>Never matches benchmark-specific names, labels, or modules: matching
 * is purely structural over binding shape, saturation, and node budgets,
 * and every constructed binder reuses the HOF's own binder objects with
 * a fresh top-level identity under the enclosing unit/module.
 */
public final class KnownHofSpecializePass implements JstgPass {
  /** Stable pass name for specs, stats, and lint attribution. */
  public static final String NAME = "known-hof-specialize";

  /** Maximum distinct clones synthesized for one HOF (task contract). */
  static final int MAX_CLONES_PER_HOF = 4;

  /** Maximum clones synthesized per document (code-size guard). */
  static final int MAX_TOTAL_CLONES = 64;

  /** Maximum HOF body size (AST nodes) eligible for cloning. */
  static final int MAX_HOF_BODY_NODES = 500;

  /** Maximum wrapper body size (AST nodes) eligible for beta-reduction. */
  static final int MAX_WRAPPER_NODES = 16;

  /** Beta-reduction steps per clone body (termination guard). */
  static final int MAX_BETA_STEPS = 50;

  /** Fixpoint rounds over the document (termination guard). */
  static final int MAX_ROUNDS = 3;

  /** One eligible top-level function binding. */
  private record TopFun(Bind bind, Closure closure, boolean singleNonRec) {}

  private int cloneSeq;
  private int inlSeq;
  private String unit;
  private String module;
  private Set<String> taken;
  private final Map<String, TopFun> tops = new LinkedHashMap<>();
  private final Map<String, Integer> clonesPerHof = new HashMap<>();
  private final Map<String, String> cloneForMapping = new LinkedHashMap<>();
  private int totalClones;

  @Override
  public String name() {
    return NAME;
  }

  @Override
  public Doc apply(OptCtx ctx, Doc doc) {
    cloneSeq = 0;
    inlSeq = 0;
    totalClones = 0;
    tops.clear();
    clonesPerHof.clear();
    cloneForMapping.clear();
    unit = doc.unit();
    module = doc.module();
    indexTops(doc);
    List<Item> items = new ArrayList<>(doc.bindings());
    boolean changed = false;
    for (int round = 0; round < MAX_ROUNDS; round++) {
      List<BindGroup> pending = new ArrayList<>();
      List<Item> next = rewriteItems(ctx, items, pending);
      List<Item> fixed = fixSelfRecursion(next);
      if (fixed != next) {
        next = fixed;
        changed = true;
      }
      if (pending.isEmpty()) {
        if (next != items) {
          items = next;
          changed = true;
        }
        break;
      }
      items = next;
      for (BindGroup g : pending) {
        items.add(g);
        for (Bind b : g.binds()) {
          if (b.rhs() instanceof Closure c) {
            tops.put(b.binder().id().key(), new TopFun(b, c, true));
          }
          taken.add(b.binder().id().key());
        }
      }
      changed = true;
    }
    unit = null;
    module = null;
    taken = null;
    tops.clear();
    if (!changed) {
      return doc;
    }
    return new Doc(doc.unit(), doc.module(), doc.requires(), List.copyOf(items),
        doc.constructors(), doc.tycons(), doc.externals(), doc.iface());
  }

  /** Index top-level single-binding closure bindings plus reserved keys. */
  private void indexTops(Doc doc) {
    taken = new HashSet<>();
    if (doc.externals() != null) {
      taken.addAll(doc.externals().keySet());
    }
    for (Item item : doc.bindings()) {
      if (item instanceof BindGroup g) {
        for (Bind b : g.binds()) {
          taken.add(b.binder().id().key());
        }
        if (g.binds().size() == 1) {
          Bind b = g.binds().get(0);
          if (b.rhs() instanceof Closure c && isFunction(c)) {
            tops.put(b.binder().id().key(), new TopFun(b, c, !g.rec()));
          }
        }
      }
    }
  }

  /** A function value: reentrant closure with at least one argument. */
  private static boolean isFunction(Closure c) {
    return "reentrant".equals(c.update()) && !c.args().isEmpty();
  }

  private List<Item> rewriteItems(OptCtx ctx, List<Item> items, List<BindGroup> pending) {
    boolean any = false;
    List<Item> out = new ArrayList<>(items.size());
    for (Item item : items) {
      if (item instanceof BindGroup g) {
        boolean groupChanged = false;
        List<Bind> binds = new ArrayList<>(g.binds().size());
        for (Bind b : g.binds()) {
          Bind nb = rewriteBind(ctx, b, pending);
          if (nb != b) {
            groupChanged = true;
          }
          binds.add(nb);
        }
        if (groupChanged) {
          any = true;
          out.add(new BindGroup(g.rec(), List.copyOf(binds)));
        } else {
          out.add(item);
        }
      } else {
        out.add(item);
      }
    }
    return any ? out : items;
  }

  /**
   * Repair self-recursion flags after a rewrite round. A clone whose body
   * was rewritten to call the clone itself (the recursive HOF's own call
   * sites carry the same known-function mapping) is genuinely recursive:
   * keep it {@code rec = true} and mark its {@code TopFun} non-single so
   * {@link #tryInlineWrapper} never inlines it as a wrapper. Returns the
   * input list unchanged when nothing is self-recursive.
   */
  private List<Item> fixSelfRecursion(List<Item> items) {
    boolean any = false;
    List<Item> out = new ArrayList<>(items.size());
    for (Item item : items) {
      if (item instanceof BindGroup g && g.binds().size() == 1 && !g.rec()) {
        Bind b = g.binds().get(0);
        if (b.rhs() instanceof Closure c
            && PeepholeLicmPass.occursFree(c.body(), b.binder().id().key(), new HashSet<>())) {
          out.add(new BindGroup(true, g.binds()));
          tops.put(b.binder().id().key(), new TopFun(b, c, false));
          any = true;
          continue;
        }
      }
      out.add(item);
    }
    return any ? out : items;
  }

  private Bind rewriteBind(OptCtx ctx, Bind b, List<BindGroup> pending) {
    if (!(b.rhs() instanceof Closure c)) {
      return b;
    }
    Expr body = rewriteExpr(ctx, c.body(), pending);
    if (body != c.body()) {
      return new Bind(b.binder(), new Closure(c.update(), c.ccs(), c.free(),
          c.args(), body, c.typeReps(), c.deadEnd()));
    }
    return b;
  }

  private Expr rewriteExpr(OptCtx ctx, Expr e, List<BindGroup> pending) {
    if (e instanceof App a) {
      Expr specialized = trySpecializeCall(ctx, a, pending);
      if (specialized != null) {
        return specialized;
      }
      return e;
    }
    if (e instanceof CaseE c) {
      Expr scrut = rewriteExpr(ctx, c.scrut(), pending);
      List<Alt> alts = new ArrayList<>(c.alts().size());
      boolean changed = scrut != c.scrut();
      for (Alt a : c.alts()) {
        Expr rhs = rewriteExpr(ctx, a.rhs(), pending);
        if (rhs != a.rhs()) {
          changed = true;
        }
        alts.add(rhs == a.rhs() ? a : new Alt(a.c(), a.con(), a.lit(), a.binders(), rhs));
      }
      if (!changed) {
        return c;
      }
      return new CaseE(scrut, c.binder(), c.altType(), List.copyOf(alts));
    }
    if (e instanceof LetE l) {
      List<Bind> binds = new ArrayList<>(l.binds().size());
      boolean changed = false;
      for (Bind b : l.binds()) {
        Bind nb = rewriteBind(ctx, b, pending);
        if (nb != b) {
          changed = true;
        }
        binds.add(nb);
      }
      Expr body = rewriteExpr(ctx, l.body(), pending);
      if (body != l.body()) {
        changed = true;
      }
      if (!changed) {
        return l;
      }
      return new LetE(l.noEscape(), l.rec(), List.copyOf(binds), body);
    }
    if (e instanceof TickE t) {
      Expr body = rewriteExpr(ctx, t.body(), pending);
      return body == t.body() ? t : new TickE(t.tick(), body);
    }
    return e;
  }

  /**
   * Rewrite one saturated HOF call with a known-function argument to its
   * clone, creating the clone (bounded) on first sight. Returns null when
   * the site is not specializable or no clone budget remains.
   */
  private Expr trySpecializeCall(OptCtx ctx, App a, List<BindGroup> pending) {
    TopFun hof = tops.get(a.fun().key());
    if (hof == null || a.args().size() != hof.closure().args().size()) {
      return null;
    }
    Map<Integer, String> mapping = new TreeMap<>();
    for (int i = 0; i < a.args().size(); i++) {
      Arg arg = a.args().get(i);
      if (arg instanceof VarArg v) {
        TopFun fun = tops.get(v.id().key());
        if (fun != null) {
          mapping.put(i, v.id().key());
        }
      }
    }
    if (mapping.isEmpty() || mapping.size() >= hof.closure().args().size()) {
      return null;
    }
    ctx.recordMatch(NAME, "hof-call");
    String mapKey = hof.bind().binder().id().key() + "|" + mapping;
    String cloneKey = cloneForMapping.get(mapKey);
    if (cloneKey == null) {
      if (clonesPerHof.getOrDefault(hof.bind().binder().id().key(), 0) >= MAX_CLONES_PER_HOF
          || totalClones >= MAX_TOTAL_CLONES) {
        return null;
      }
      cloneKey = makeClone(ctx, hof, mapping, pending);
      if (cloneKey == null) {
        return null;
      }
    }
    List<Arg> kept = new ArrayList<>();
    for (int i = 0; i < a.args().size(); i++) {
      if (!mapping.containsKey(i)) {
        kept.add(a.args().get(i));
      }
    }
    TopFun clone = tops.get(cloneKey);
    if (clone == null) {
      return null;
    }
    ctx.recordRewrite(NAME, "apply-clone");
    return new App(clone.bind().binder().id(), List.copyOf(kept));
  }

  /**
   * Synthesize one clone for {@code (hof, mapping)} and queue it in
   * {@code pending}. Returns the clone's top-level key, or null when the
   * rewrite cannot be performed soundly (substitution refused, oversized
   * body, or no fresh identity).
   */
  private String makeClone(
      OptCtx ctx, TopFun hof, Map<Integer, String> mapping, List<BindGroup> pending) {
    Closure hc = hof.closure();
    if (countNodes(hc.body()) > MAX_HOF_BODY_NODES) {
      return null;
    }
    Map<String, Arg> sub = new LinkedHashMap<>();
    List<Binder> keptArgs = new ArrayList<>();
    for (int i = 0; i < hc.args().size(); i++) {
      String pos = mapping.get(i);
      if (pos != null) {
        TopFun fun = tops.get(pos);
        if (fun == null) {
          return null;
        }
        sub.put(hc.args().get(i).id().key(), new VarArg(fun.bind().binder().id()));
      } else {
        keptArgs.add(hc.args().get(i));
      }
    }
    if (keptArgs.isEmpty() || sub.isEmpty()) {
      return null;
    }
    Expr body = Substitution.apply(sub, hc.body());
    if (body == null) {
      return null;
    }
    Set<String> avoid = new HashSet<>(taken);
    collectLocalKeys(body, avoid);
    for (Binder k : keptArgs) {
      avoid.add(k.id().key());
    }
    body = betaReduceWrappers(body, avoid);
    if (body == null) {
      return null;
    }
    Ident cloneId = freshCloneIdent(hof.bind().binder().id().name());
    if (cloneId == null) {
      return null;
    }
    Closure clone = new Closure(hc.update(), hc.ccs(), List.copyOf(hc.free()),
        List.copyOf(keptArgs), body, hc.typeReps(), hc.deadEnd());
    Bind cloneBind = new Bind(
        new Binder(cloneId, hof.bind().binder().reps(), false), clone);
    pending.add(new BindGroup(false, List.of(cloneBind)));
    tops.put(cloneId.key(), new TopFun(cloneBind, clone, true));
    taken.add(cloneId.key());
    totalClones++;
    clonesPerHof.merge(hof.bind().binder().id().key(), 1, Integer::sum);
    String mapKey = hof.bind().binder().id().key() + "|" + mapping;
    cloneForMapping.put(mapKey, cloneId.key());
    ctx.recordRewrite(NAME, "specialize-clone");
    return cloneId.key();
  }

  /**
   * Beta-reduce small known wrappers in {@code body} to a fixpoint
   * (bounded by {@link #MAX_BETA_STEPS}). Each step inlines the first
   * eligible saturated call in pre-order; any failed substitution simply
   * ends the loop, leaving earlier steps in place.
   */
  private Expr betaReduceWrappers(Expr body, Set<String> avoid) {
    Expr cur = body;
    for (int i = 0; i < MAX_BETA_STEPS; i++) {
      Expr next = betaOnce(cur, avoid);
      if (next == null) {
        return cur;
      }
      cur = next;
    }
    return cur;
  }

  /** One beta-reduction step, or null when no eligible wrapper call exists. */
  private Expr betaOnce(Expr e, Set<String> avoid) {
    if (e instanceof App a) {
      Expr inlined = tryInlineWrapper(a, avoid);
      if (inlined != null) {
        return inlined;
      }
      return null;
    }
    if (e instanceof CaseE c) {
      // SDA-5 (Admission.emptyAltsDeadEnd): an empty-alternatives CaseE must
      // scrutinize a saturated top-level dead_end FUNCTION App directly.
      // Never inline a wrapper into an empty-alts scrutinee (replacing App
      // with LetE/CaseE/OpE would make Admission refuse the clone).
      if (!c.alts().isEmpty()) {
        Expr scrut = betaOnce(c.scrut(), avoid);
        if (scrut != null) {
          return new CaseE(scrut, c.binder(), c.altType(), List.copyOf(c.alts()));
        }
      }
      for (int i = 0; i < c.alts().size(); i++) {
        Alt alt = c.alts().get(i);
        Expr rhs = betaOnce(alt.rhs(), avoid);
        if (rhs != null) {
          List<Alt> alts = new ArrayList<>(c.alts());
          alts.set(i, new Alt(alt.c(), alt.con(), alt.lit(), alt.binders(), rhs));
          return new CaseE(c.scrut(), c.binder(), c.altType(), List.copyOf(alts));
        }
      }
      return null;
    }
    if (e instanceof LetE l) {
      for (Bind b : l.binds()) {
        if (b.rhs() instanceof Closure c) {
          Expr rhs = betaOnce(c.body(), avoid);
          if (rhs != null) {
            List<Bind> binds = new ArrayList<>();
            for (Bind x : l.binds()) {
              binds.add(x == b ? new Bind(x.binder(), new Closure(c.update(), c.ccs(),
                  c.free(), c.args(), rhs, c.typeReps(), c.deadEnd())) : x);
            }
            return new LetE(l.noEscape(), l.rec(), List.copyOf(binds), l.body());
          }
        }
      }
      Expr body = betaOnce(l.body(), avoid);
      if (body != null) {
        return new LetE(l.noEscape(), l.rec(), List.copyOf(l.binds()), body);
      }
      return null;
    }
    if (e instanceof TickE t) {
      Expr body = betaOnce(t.body(), avoid);
      return body == null ? null : new TickE(t.tick(), body);
    }
    return null;
  }

  /**
   * Inline one saturated call to a small known wrapper. Returns the
   * inlined body, or null when the callee is not an eligible wrapper.
   */
  private Expr tryInlineWrapper(App a, Set<String> avoid) {
    TopFun g = tops.get(a.fun().key());
    if (g == null || !g.singleNonRec() || !isFunction(g.closure())) {
      return null;
    }
    if (a.args().size() != g.closure().args().size()) {
      return null;
    }
    Closure gc = g.closure();
    if (gc.deadEnd()) {
      return null;
    }
    if (countNodes(gc.body()) > MAX_WRAPPER_NODES) {
      return null;
    }
    if (PeepholeLicmPass.occursFree(gc.body(), g.bind().binder().id().key(), new HashSet<>())) {
      return null;
    }
    for (Ident f : gc.free()) {
      if (f.isLocal()) {
        return null;
      }
    }
    // Alpha-rename every bound local in the wrapper body (formals included)
    // to fresh hof_inl_ identities before substituting the actuals. Local
    // names reset per top-level function, so without this the inlined
    // binders would alias same-keyed clone locals sharing one Codegen slot.
    RenamedBody ren = alphaRenameLocals(gc, avoid);
    Map<String, Arg> sub = new LinkedHashMap<>();
    for (int i = 0; i < ren.args().size(); i++) {
      sub.put(ren.args().get(i).id().key(), a.args().get(i));
    }
    return Substitution.apply(sub, ren.body());
  }

  /** Wrapper body with all bound locals freshened, plus its renamed formals. */
  private record RenamedBody(List<Binder> args, Expr body) {}

  /**
   * Rename every bound local {@code Binder} in a wrapper closure (formals,
   * case binders, alt binders, let binders, nested closure formals) to a
   * fresh {@code hof_inl_} identity, rewriting all bound references and
   * nested {@code free} lists consistently. Shadowing is preserved exactly:
   * each binding occurrence mints its own fresh identity with scope-aware
   * reference resolution. Minted keys avoid {@code avoid} (clone body keys
   * plus previously minted names), so repeated inlinings stay pairwise
   * disjoint. Non-local binders are kept verbatim.
   */
  private RenamedBody alphaRenameLocals(Closure gc, Set<String> avoid) {
    Map<String, Ident> env = new LinkedHashMap<>();
    List<Binder> newArgs = new ArrayList<>(gc.args().size());
    for (Binder a : gc.args()) {
      if (a.id().isLocal()) {
        Ident fresh = freshInlIdent(avoid);
        env.put(a.id().key(), fresh);
        newArgs.add(new Binder(fresh, a.reps(), a.exported()));
      } else {
        newArgs.add(a);
      }
    }
    return new RenamedBody(List.copyOf(newArgs), renameExpr(gc.body(), env, avoid));
  }

  /** Fresh local identity disjoint from {@code avoid} (mutates the set). */
  private Ident freshInlIdent(Set<String> avoid) {
    for (int i = 0; ; i++) {
      String name = "hof_inl_" + (inlSeq + i);
      int ord = 3_000_000 + inlSeq + i;
      Map<String, Object> m = new LinkedHashMap<>();
      m.put("entity", "binding");
      m.put("name", name);
      m.put("ns", "v");
      m.put("ord", ord);
      Ident id = new Ident(Json.render(m), "binding", null, null, "v", name, null, ord);
      if (avoid.add(id.key())) {
        inlSeq += i + 1;
        return id;
      }
    }
  }

  private static Ident renameIdent(Ident id, Map<String, Ident> env) {
    if (!id.isLocal()) {
      return id;
    }
    Ident fresh = env.get(id.key());
    return fresh != null ? fresh : id;
  }

  private static List<Arg> renameArgs(List<Arg> args, Map<String, Ident> env) {
    List<Arg> out = new ArrayList<>(args.size());
    for (Arg arg : args) {
      if (arg instanceof VarArg v) {
        out.add(new VarArg(renameIdent(v.id(), env)));
      } else {
        out.add(arg);
      }
    }
    return List.copyOf(out);
  }

  private Expr renameExpr(Expr e, Map<String, Ident> env, Set<String> avoid) {
    if (e instanceof App a) {
      return new App(renameIdent(a.fun(), env), renameArgs(a.args(), env));
    }
    if (e instanceof ConE c) {
      return new ConE(c.con(), renameArgs(c.args(), env), c.argReps());
    }
    if (e instanceof OpE o) {
      return new OpE(o.op(), renameArgs(o.args(), env), o.resultReps(), o.resultTycon());
    }
    if (e instanceof LitE) {
      return e;
    }
    if (e instanceof CaseE c) {
      Expr scrut = renameExpr(c.scrut(), env, avoid);
      Map<String, Ident> inner = new LinkedHashMap<>(env);
      Binder binder = c.binder();
      if (binder.id().isLocal()) {
        Ident fresh = freshInlIdent(avoid);
        inner.put(binder.id().key(), fresh);
        binder = new Binder(fresh, binder.reps(), binder.exported());
      }
      List<Alt> alts = new ArrayList<>(c.alts().size());
      for (Alt a : c.alts()) {
        Map<String, Ident> altEnv = new LinkedHashMap<>(inner);
        List<Binder> binders = new ArrayList<>(a.binders().size());
        for (Binder b : a.binders()) {
          if (b.id().isLocal()) {
            Ident fresh = freshInlIdent(avoid);
            altEnv.put(b.id().key(), fresh);
            binders.add(new Binder(fresh, b.reps(), b.exported()));
          } else {
            binders.add(b);
          }
        }
        alts.add(new Alt(a.c(), a.con(), a.lit(), List.copyOf(binders),
            renameExpr(a.rhs(), altEnv, avoid)));
      }
      return new CaseE(scrut, binder, c.altType(), List.copyOf(alts));
    }
    if (e instanceof LetE l) {
      Map<String, Ident> cur = new LinkedHashMap<>(env);
      if (l.rec()) {
        for (Bind b : l.binds()) {
          if (b.binder().id().isLocal() && !cur.containsKey(b.binder().id().key())) {
            cur.put(b.binder().id().key(), freshInlIdent(avoid));
          }
        }
      }
      List<Bind> binds = new ArrayList<>(l.binds().size());
      for (Bind b : l.binds()) {
        Rhs renamedRhs = renameRhs(b.rhs(), cur, avoid);
        Binder binder = b.binder();
        if (binder.id().isLocal()) {
          Ident fresh;
          if (l.rec()) {
            fresh = cur.get(binder.id().key());
          } else {
            fresh = freshInlIdent(avoid);
            cur.put(binder.id().key(), fresh);
          }
          binder = new Binder(fresh, binder.reps(), binder.exported());
        }
        binds.add(new Bind(binder, renamedRhs));
      }
      return new LetE(l.noEscape(), l.rec(), List.copyOf(binds),
          renameExpr(l.body(), cur, avoid));
    }
    if (e instanceof TickE t) {
      return new TickE(t.tick(), renameExpr(t.body(), env, avoid));
    }
    return e;
  }

  private Rhs renameRhs(Rhs rhs, Map<String, Ident> env, Set<String> avoid) {
    if (rhs instanceof Closure c) {
      Map<String, Ident> inner = new LinkedHashMap<>(env);
      List<Binder> args = new ArrayList<>(c.args().size());
      for (Binder a : c.args()) {
        if (a.id().isLocal()) {
          Ident fresh = freshInlIdent(avoid);
          inner.put(a.id().key(), fresh);
          args.add(new Binder(fresh, a.reps(), a.exported()));
        } else {
          args.add(a);
        }
      }
      List<Ident> free = new ArrayList<>(c.free().size());
      for (Ident f : c.free()) {
        free.add(renameIdent(f, env));
      }
      return new Closure(c.update(), c.ccs(), List.copyOf(free), List.copyOf(args),
          renameExpr(c.body(), inner, avoid), c.typeReps(), c.deadEnd());
    }
    if (rhs instanceof ConRhs c) {
      return new ConRhs(c.ccs(), c.con(), renameArgs(c.args(), env), c.ticks());
    }
    return rhs;
  }

  /** Every local {@code Ident} key occurring in {@code e} (binders and references). */
  private static void collectLocalKeys(Expr e, Set<String> out) {
    if (e instanceof App a) {
      if (a.fun().isLocal()) {
        out.add(a.fun().key());
      }
      collectLocalArgs(a.args(), out);
      return;
    }
    if (e instanceof ConE c) {
      collectLocalArgs(c.args(), out);
      return;
    }
    if (e instanceof OpE o) {
      collectLocalArgs(o.args(), out);
      return;
    }
    if (e instanceof CaseE c) {
      if (c.binder().id().isLocal()) {
        out.add(c.binder().id().key());
      }
      collectLocalKeys(c.scrut(), out);
      for (Alt a : c.alts()) {
        for (Binder b : a.binders()) {
          if (b.id().isLocal()) {
            out.add(b.id().key());
          }
        }
        collectLocalKeys(a.rhs(), out);
      }
      return;
    }
    if (e instanceof LetE l) {
      for (Bind b : l.binds()) {
        if (b.binder().id().isLocal()) {
          out.add(b.binder().id().key());
        }
        if (b.rhs() instanceof Closure c) {
          for (Binder a : c.args()) {
            if (a.id().isLocal()) {
              out.add(a.id().key());
            }
          }
          for (Ident f : c.free()) {
            if (f.isLocal()) {
              out.add(f.key());
            }
          }
          collectLocalKeys(c.body(), out);
        } else if (b.rhs() instanceof ConRhs cr) {
          collectLocalArgs(cr.args(), out);
        }
      }
      collectLocalKeys(l.body(), out);
      return;
    }
    if (e instanceof TickE t) {
      collectLocalKeys(t.body(), out);
    }
  }

  private static void collectLocalArgs(List<Arg> args, Set<String> out) {
    for (Arg arg : args) {
      if (arg instanceof VarArg v && v.id().isLocal()) {
        out.add(v.id().key());
      }
    }
  }

  /** Fresh top-level identity for a clone, or null when exhausted. */
  private Ident freshCloneIdent(String base) {
    if (unit == null || module == null) {
      return null;
    }
    for (int i = 0; i < 1000; i++) {
      String name = base + "$hofspec" + (cloneSeq + i);
      Map<String, Object> m = new LinkedHashMap<>();
      m.put("entity", "binding");
      m.put("module", module);
      m.put("name", name);
      m.put("ns", "v");
      m.put("unit", unit);
      Ident id = new Ident(Json.render(m), "binding", unit, module, "v", name, null, -1);
      if (!taken.contains(id.key())) {
        cloneSeq++;
        return id;
      }
    }
    return null;
  }

  /** Count AST nodes in an expression (bounds clone and wrapper size). */
  static int countNodes(Expr e) {
    if (e instanceof App) {
      return 1;
    }
    if (e instanceof ConE c) {
      return 1;
    }
    if (e instanceof OpE) {
      return 1;
    }
    if (e instanceof LitE) {
      return 1;
    }
    if (e instanceof CaseE c) {
      int n = 1 + countNodes(c.scrut());
      for (Alt a : c.alts()) {
        n += 1 + countNodes(a.rhs());
      }
      return n;
    }
    if (e instanceof LetE l) {
      int n = 1 + countNodes(l.body());
      for (Bind b : l.binds()) {
        n += 1 + countRhs(b.rhs());
      }
      return n;
    }
    if (e instanceof TickE t) {
      return 1 + countNodes(t.body());
    }
    return 1;
  }

  private static int countRhs(Rhs rhs) {
    if (rhs instanceof Closure c) {
      return 1 + countNodes(c.body());
    }
    if (rhs instanceof ConRhs) {
      return 1;
    }
    return 1;
  }
}
