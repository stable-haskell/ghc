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
import ghcjvm.compiler.Jstg.OpE;
import ghcjvm.compiler.Jstg.TickE;
import ghcjvm.compiler.Jstg.VarArg;
import ghcjvm.rts.Abi;
import ghcjvm.rts.Json;
import java.util.ArrayList;
import java.util.HashMap;
import java.util.HashSet;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;
import java.util.Set;

/**
 * Wave 28B seed pass ({@code "lambda-lift"}): eliminate the local-loop
 * closure bottleneck (Wave 24) by turning captured free variables into
 * explicit parameters and floating the loop to top level, which unlocks
 * {@code $pureRec} admission for the floated worker.
 *
 * <p>A local {@code LetE}-bound re-entrant function ({@code update ==
 * "reentrant"}, non-empty args, {@code 0 <= free.size() <=
 * maxLambdaLiftFree}) is eligible when every reference to it — in its own
 * single-binding {@code rec} group and in the {@code LetE} body — occurs
 * strictly in {@code App.fun()} position with exact arity saturation, so
 * the function value never escapes. Single-binding {@code nonrec} and
 * single-binding {@code rec} groups are handled; larger mutual groups are
 * left alone.
 *
 * <p>Rewrite: fresh parameters {@code p_1..p_k} carry the exact
 * {@code Binder.reps()} of the captured outer binders; {@code free_i ->
 * p_i} is substituted through the closure body (including nested
 * {@code free} lists); {@code closure.args} grows by {@code p_1..p_k};
 * {@code closure.free} becomes empty; every call (recursive self-calls
 * and entry calls) gains the extra arguments; the closed loop floats to a
 * new single top-level binding (rec exactly when self-called) and the
 * emptied {@code LetE} collapses to its rewritten body.
 *
 * <p>Capture repair: the extra call arguments are planted at call sites
 * that may sit under nested thunks/PAPs, so every inserted ident occurring
 * free in a nested closure body is added to that closure's {@code free}
 * (capture is transitive, hence every enclosing closure too; shadowing is
 * respected).
 */
public final class LambdaLiftPass implements JstgPass {
  /** Stable pass name for specs, stats, and lint attribution. */
  public static final String NAME = "lambda-lift";

  private int freshSeq;

  /** Top-level groups floated while rewriting the current top-level group. */
  private List<BindGroup> floated;

  /** Top-level binding/external binder table (read-only during traversal). */
  private Map<String, Binder> topScope;

  /** Top-level binding/string/external keys plus already-floated keys. */
  private Set<String> takenTop;

  /** Enclosing document unit/module for floated top-level identities. */
  private String unit;

  /** Enclosing document module for floated top-level identities. */
  private String module;

  @Override
  public String name() {
    return NAME;
  }

  @Override
  public Doc apply(OptCtx ctx, Doc doc) {
    freshSeq = 0;
    Map<String, Binder> scope = new HashMap<>();
    for (Item item : doc.bindings()) {
      if (item instanceof BindGroup g) {
        for (Bind b : g.binds()) {
          scope.put(b.binder().id().key(), b.binder());
        }
      }
    }
    if (doc.externals() != null) {
      for (Map.Entry<String, ghcjvm.compiler.Jstg.External> e : doc.externals().entrySet()) {
        List<ghcjvm.compiler.Jstg.Rep> reps =
            e.getValue().reps() == null ? List.of(ghcjvm.compiler.Jstg.Rep.LIFTED)
                : e.getValue().reps();
        scope.putIfAbsent(e.getKey(), new Binder(e.getValue().id(), reps, false));
      }
    }
    topScope = scope;
    takenTop = new HashSet<>(scope.keySet());
    unit = doc.unit();
    module = doc.module();
    // See Note [Identity-stable no-op passes] in JstgOpt: keep the input
    // group (and the document) identically when nothing fired, so the
    // pipeline skips the carry/verify bookkeeping walks. liftBind returns
    // the input bind identically unless a nested closure really lifted
    // (floated is appended only by a successful tryLift), so reference
    // comparison is exact here.
    List<Item> items = new ArrayList<>();
    boolean changed = false;
    for (Item item : doc.bindings()) {
      if (item instanceof BindGroup g) {
        floated = new ArrayList<>();
        List<Bind> binds = new ArrayList<>();
        boolean groupChanged = false;
        for (Bind b : g.binds()) {
          Bind nb = liftBind(ctx, b);
          binds.add(nb);
          groupChanged |= nb != b;
        }
        items.addAll(floated);
        groupChanged |= !floated.isEmpty();
        floated = null;
        items.add(groupChanged ? new BindGroup(g.rec(), List.copyOf(binds)) : item);
        changed |= groupChanged;
      } else {
        items.add(item);
      }
    }
    topScope = null;
    takenTop = null;
    unit = null;
    module = null;
    // See Note [Identity-stable no-op passes] in JstgOpt.
    if (!changed) {
      return doc;
    }
    return new Doc(doc.unit(), doc.module(), doc.requires(), List.copyOf(items),
        doc.constructors(), doc.tycons(), doc.externals(), doc.iface());
  }

  private Bind liftBind(OptCtx ctx, Bind b) {
    if (!(b.rhs() instanceof Closure c)) {
      return b;
    }
    Map<String, Binder> inner = new HashMap<>();
    for (Ident f : c.free()) {
      if (topScope == null || !topScope.containsKey(f.key())) {
        inner.putIfAbsent(f.key(), null);
      }
    }
    for (Binder a : c.args()) {
      inner.put(a.id().key(), a);
    }
    Expr body = liftExpr(ctx, c.body(), inner, Set.of());
    if (body != c.body()) {
      return new Bind(b.binder(), new Closure(c.update(), c.ccs(), c.free(),
          c.args(), body, c.typeReps(), c.deadEnd()));
    }
    return b;
  }

  private Expr liftExpr(
      OptCtx ctx, Expr e, Map<String, Binder> scope, Set<String> localFns) {
    if (e instanceof CaseE c) {
      Expr scrut = liftExpr(ctx, c.scrut(), scope, localFns);
      Map<String, Binder> inner = new HashMap<>(scope);
      inner.put(c.binder().id().key(), c.binder());
      Set<String> innerFns = new HashSet<>(localFns);
      innerFns.remove(c.binder().id().key());
      List<Alt> alts = new ArrayList<>();
      boolean changed = scrut != c.scrut();
      for (Alt a : c.alts()) {
        Map<String, Binder> alt = new HashMap<>(inner);
        Set<String> altFns = new HashSet<>(innerFns);
        for (Binder b : a.binders()) {
          alt.put(b.id().key(), b);
          altFns.remove(b.id().key());
        }
        Expr rhs = liftExpr(ctx, a.rhs(), alt, altFns);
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
      Map<String, Binder> rhsScope = new HashMap<>(scope);
      Map<String, Binder> bodyScope = new HashMap<>(scope);
      Set<String> bodyFns = new HashSet<>(localFns);
      for (Bind b : l.binds()) {
        bodyScope.put(b.binder().id().key(), b.binder());
        if (b.rhs() instanceof Closure bc && !bc.args().isEmpty()) {
          bodyFns.add(b.binder().id().key());
        } else {
          bodyFns.remove(b.binder().id().key());
        }
      }
      Set<String> rhsFns = l.rec() ? bodyFns : localFns;
      if (l.rec()) {
        rhsScope.putAll(bodyScope);
      }
      List<Bind> binds = new ArrayList<>();
      // See Note [Identity-stable no-op passes] in JstgOpt: return the
      // input node identically when no nested closure lifted, so
      // enclosing binds (and the document) keep their fast path.
      boolean bindsChanged = false;
      for (Bind b : l.binds()) {
        Bind nb = liftRhs(ctx, b, rhsScope, rhsFns);
        binds.add(nb);
        bindsChanged |= nb != b;
      }
      Expr body = liftExpr(ctx, l.body(), bodyScope, bodyFns);
      boolean changed = bindsChanged || body != l.body();
      LetE cur = changed ? new LetE(l.noEscape(), l.rec(), List.copyOf(binds), body) : l;
      if (l.binds().size() == 1 && !l.noEscape()) {
        Expr entry = tryLift(ctx, cur, bodyScope, localFns);
        if (entry != null) {
          return entry;
        }
      } else if (l.binds().size() == 1 && l.noEscape()) {
        // Join points lower to direct frame transfers; they already
        // access the enclosing frame, so lifting is unnecessary.
      }
      return cur;
    }
    if (e instanceof TickE t) {
      Expr body = liftExpr(ctx, t.body(), scope, localFns);
      return body == t.body() ? t : new TickE(t.tick(), body);
    }
    return e;
  }

  private Bind liftRhs(
      OptCtx ctx, Bind b, Map<String, Binder> scope, Set<String> localFns) {
    if (!(b.rhs() instanceof Closure c)) {
      return b;
    }
    Map<String, Binder> inner = new HashMap<>(scope);
    Set<String> innerFns = new HashSet<>(localFns);
    for (Ident f : c.free()) {
      inner.putIfAbsent(f.key(), null);
    }
    for (Binder a : c.args()) {
      inner.put(a.id().key(), a);
      innerFns.remove(a.id().key());
    }
    Expr body = liftExpr(ctx, c.body(), inner, innerFns);
    if (body != c.body()) {
      return new Bind(b.binder(), new Closure(c.update(), c.ccs(), c.free(),
          c.args(), body, c.typeReps(), c.deadEnd()));
    }
    return b;
  }

  /**
   * Attempt to lift the single binding of {@code l}: float the closed loop
   * to a new single top-level binding and return the {@code LetE} body with
   * entry calls rewritten (the emptied {@code LetE} collapses). Returns
   * null when the site is ineligible.
   *
   * <p>Wave 30A: single-binding {@code rec} loops keep the
   * {@code "reentrant-loop"} rule; small non-recursive {@code reentrant}
   * locals used only in known saturated calls lift under
   * {@code "reentrant-local-fn"} (free passed as extra args).
   */
  private Expr tryLift(
      OptCtx ctx, LetE l, Map<String, Binder> scope, Set<String> localFns) {
    Bind b = l.binds().get(0);
    if (!(b.rhs() instanceof Closure cl)) {
      return null;
    }
    if (cl.args().isEmpty() || !"reentrant".equals(cl.update())) {
      return null;
    }
    if (cl.free().size() > ctx.maxLambdaLiftFree()) {
      return null;
    }
    boolean isRec = l.rec();
    String rule = isRec ? "reentrant-loop" : "reentrant-local-fn";
    String fKey = b.binder().id().key();
    Set<String> groupKeys = Set.of(fKey);
    // Captured variables already bound inside the group itself (for a
    // single-binding rec group this is just f) stay put: they are in
    // scope as the rec binder and need no extra parameter.
    List<Ident> liftFree = new ArrayList<>();
    for (Ident f : cl.free()) {
      if (!groupKeys.contains(f.key())) {
        if (localFns.contains(f.key())) {
          return null;
        }
        liftFree.add(f);
      }
    }
    // Wave 30A non-recursive guard: lift only genuinely capturing locals
    // (1 <= free <= max); closed nonrec functions gain nothing from a float.
    if (!isRec && liftFree.isEmpty()) {
      return null;
    }
    // Non-recursive RHS must not reference its own binder key (that would be
    // an outer same-key binding, which the float rename must not capture).
    if (!isRec) {
      Set<String> argKeys = new HashSet<>();
      for (Binder a : cl.args()) {
        argKeys.add(a.id().key());
      }
      if (PeepholeLicmPass.occursFree(cl.body(), fKey, new HashSet<>(argKeys))) {
        return null;
      }
      for (Ident f : cl.free()) {
        if (f.key().equals(fKey)) {
          return null;
        }
      }
    }
    // Empty liftFree is allowed for rec loops: a closed local loop floats
    // with zero added parameters (pure worker shape, $pureRec-admissible).
    ctx.recordMatch(NAME, rule);
    int oldNargs = cl.args().size();
    if (!allCallsSaturated(cl.body(), fKey, oldNargs, l.rec())
        || !allCallsSaturated(l.body(), fKey, oldNargs, false)) {
      return null;
    }
    // Non-recursive locals must be used at least once in the LetE body (all
    // uses saturated per the check above); otherwise the float would strand
    // a dead top-level binding.
    if (!isRec && !PeepholeLicmPass.occursFree(l.body(), fKey, new HashSet<>())) {
      return null;
    }
    // Binder info for every lifted variable, for exact reps.
    Map<String, Binder> info = scope;
    List<Binder> params = new ArrayList<>();
    Map<String, Arg> sub = new LinkedHashMap<>();
    Set<String> taken = allKeys(cl.body());
    taken.addAll(allKeys(l.body()));
    for (Binder a : cl.args()) {
      taken.add(a.id().key());
    }
    taken.add(fKey);
    for (Ident f : liftFree) {
      Binder outer = info.containsKey(f.key())
          ? info.get(f.key())
          : (topScope == null ? null : topScope.get(f.key()));
      List<ghcjvm.compiler.Jstg.Rep> reps =
          outer == null || outer.reps() == null ? List.of(ghcjvm.compiler.Jstg.Rep.LIFTED)
              : outer.reps();
      Ident p = freshLocal(f.name() + "__lifted", taken, scope);
      taken.add(p.key());
      params.add(new Binder(p, reps, false));
      sub.put(f.key(), new VarArg(p));
    }
    Expr newBody = Substitution.apply(sub, cl.body());
    if (newBody == null) {
      return null;
    }
    // Self-calls inside the lifted body pass the new parameters;
    // entry calls in the LetE body pass the captured outer variables.
    List<Arg> selfExtra = new ArrayList<>();
    for (Binder p : params) {
      selfExtra.add(new VarArg(p.id()));
    }
    newBody = rewriteCalls(newBody, fKey, oldNargs, selfExtra, new HashSet<>());
    if (newBody == null) {
      return null;
    }
    List<Ident> paramIds = new ArrayList<>();
    for (Binder p : params) {
      paramIds.add(p.id());
    }
    newBody = closeInsertedCaptures(newBody, paramIds);
    List<Arg> entryExtra = new ArrayList<>();
    for (Ident f : liftFree) {
      entryExtra.add(new VarArg(f));
    }
    Expr newLetBody = rewriteCalls(l.body(), fKey, oldNargs, entryExtra, new HashSet<>());
    if (newLetBody == null) {
      return null;
    }
    newLetBody = closeInsertedCaptures(newLetBody, liftFree);
    List<Binder> newArgs = new ArrayList<>(cl.args());
    newArgs.addAll(params);
    // Register budget: lifted formals ride the register banks (per-lane
    // `Abi.REGISTER_CAPACITY`, mirroring Admission's local-function gate).
    if (!fitsRegisterCapacity(newArgs)) {
      return null;
    }
    // A floated top-level binding resolves its own calls through module
    // scope, so free is exactly empty (top-level self reference needs no
    // capture entry).
    Closure lifted = new Closure(cl.update(), cl.ccs(), List.of(),
        List.copyOf(newArgs), newBody, cl.typeReps(), cl.deadEnd());
    if (floated == null) {
      return null;
    }
    // The floated loop joins top-level scope under a top-level identity
    // (Admission dispatches on Ident.isLocal, so a local-keyed top-level
    // binding would refuse). The name is preserved when free, suffixed
    // otherwise; every reference is renamed to the floated identity.
    Ident floatId = floatIdent(b.binder().id().name());
    if (floatId == null) {
      return null;
    }
    Map<String, Arg> rename = Map.of(fKey, new VarArg(floatId));
    Expr renamedBody = Substitution.apply(rename, newBody);
    Expr renamedEntry = Substitution.apply(rename, newLetBody);
    if (renamedBody == null || renamedEntry == null) {
      return null;
    }
    takenTop.add(floatId.key());
    ctx.recordRewrite(NAME, rule);
    boolean selfRec = PeepholeLicmPass.occursFree(renamedBody, floatId.key(), new HashSet<>());
    Binder floatBinder = new Binder(floatId, b.binder().reps(), b.binder().exported());
    Closure floatedCl = new Closure(lifted.update(), lifted.ccs(), lifted.free(),
        lifted.args(), renamedBody, lifted.typeReps(), lifted.deadEnd());
    floated.add(new BindGroup(selfRec, List.of(new Bind(floatBinder, floatedCl))));
    return renamedEntry;
  }

  /**
   * True when the lifted formal list fits the register banks (per-lane
   * {@link Abi#REGISTER_CAPACITY}), mirroring {@code Admission} capacity
   * gates. Void positions ride no lane.
   */
  private static boolean fitsRegisterCapacity(List<Binder> args) {
    long refs = 0;
    long words = 0;
    for (Binder a : args) {
      if (a.reps() == null) {
        refs++;
        continue;
      }
      for (ghcjvm.compiler.Jstg.Rep r : a.reps()) {
        if (r.isVoid()) {
          continue;
        }
        if (r.isRef()) {
          refs++;
        } else {
          words++;
        }
      }
    }
    return refs <= Abi.REGISTER_CAPACITY && words <= Abi.REGISTER_CAPACITY;
  }

  /**
   * Top-level identity for a floated loop: same name under the enclosing
   * unit/module when that key is free, else a suffixed variant. Null when
   * no usable identity exists (the lift is skipped).
   */
  private Ident floatIdent(String base) {
    if (unit == null || module == null) {
      return null;
    }
    for (int i = 0; i < 1000; i++) {
      String name = i == 0 ? base : base + "$lifted" + i;
      Map<String, Object> m = new LinkedHashMap<>();
      m.put("entity", "binding");
      m.put("module", module);
      m.put("name", name);
      m.put("ns", "v");
      m.put("unit", unit);
      Ident id = new Ident(Json.render(m), "binding", unit, module, "v", name, null, -1);
      if (!takenTop.contains(id.key())) {
        return id;
      }
    }
    return null;
  }

  /**
   * True when every occurrence of {@code fKey} in {@code e} is a saturated
   * {@code App.fun} call (never escaping as data). Shadowed subtrees that
   * rebind the key refer to an inner binder and are skipped.
   */
  private boolean allCallsSaturated(Expr e, String fKey, int nargs, boolean groupRec) {
    return checkCalls(e, fKey, nargs, new HashSet<>(), groupRec);
  }

  private boolean checkCalls(
      Expr e, String fKey, int nargs, Set<String> shadowed, boolean groupRec) {
    if (e instanceof App a) {
      if (!shadowed.contains(a.fun().key()) && a.fun().key().equals(fKey)) {
        if (a.args().size() != nargs) {
          return false;
        }
        // The callee position itself is fine; arguments are values.
        for (Arg arg : a.args()) {
          if (arg instanceof VarArg v && !shadowed.contains(v.id().key())
              && v.id().key().equals(fKey)) {
            return false;
          }
        }
        return true;
      }
      for (Arg arg : a.args()) {
        if (arg instanceof VarArg v && !shadowed.contains(v.id().key())
            && v.id().key().equals(fKey)) {
          return false;
        }
      }
      return true;
    }
    if (e instanceof ConE c) {
      return checkArgsNoEscape(c.args(), fKey, shadowed);
    }
    if (e instanceof OpE o) {
      return checkArgsNoEscape(o.args(), fKey, shadowed);
    }
    if (e instanceof CaseE c) {
      if (!checkCalls(c.scrut(), fKey, nargs, shadowed, groupRec)) {
        return false;
      }
      Set<String> inner = new HashSet<>(shadowed);
      inner.add(c.binder().id().key());
      for (Alt a : c.alts()) {
        Set<String> alt = new HashSet<>(inner);
        for (Binder b : a.binders()) {
          alt.add(b.id().key());
        }
        if (!checkCalls(a.rhs(), fKey, nargs, alt, groupRec)) {
          return false;
        }
      }
      return true;
    }
    if (e instanceof LetE l) {
      Set<String> rhsScope = new HashSet<>(shadowed);
      if (l.rec()) {
        for (Bind b : l.binds()) {
          rhsScope.add(b.binder().id().key());
        }
      }
      for (Bind b : l.binds()) {
        if (b.rhs() instanceof Closure c) {
          // A nested closure may capture fKey (e.g. a join continuation
          // that tail-calls the loop): every use is verified saturated
          // below and the float renames the capture uniformly, so no
          // veto is needed here.
          Set<String> inner = new HashSet<>(rhsScope);
          for (Binder a : c.args()) {
            inner.add(a.id().key());
          }
          if (!checkCalls(c.body(), fKey, nargs, inner, groupRec)) {
            return false;
          }
        } else if (b.rhs() instanceof ConRhs cr) {
          if (!checkArgsNoEscape(cr.args(), fKey, rhsScope)) {
            return false;
          }
        }
      }
      Set<String> body = new HashSet<>(shadowed);
      for (Bind bb : l.binds()) {
        body.add(bb.binder().id().key());
      }
      return checkCalls(l.body(), fKey, nargs, body, groupRec);
    }
    if (e instanceof TickE t) {
      return checkCalls(t.body(), fKey, nargs, shadowed, groupRec);
    }
    return true;
  }

  private boolean checkArgsNoEscape(List<Arg> args, String fKey, Set<String> shadowed) {
    for (Arg arg : args) {
      if (arg instanceof VarArg v && !shadowed.contains(v.id().key())
          && v.id().key().equals(fKey)) {
        return false;
      }
    }
    return true;
  }

  /**
   * Rewrite saturated {@code App(f, args)} to {@code App(f, args +
   * extra)}. Shadowed subtrees are skipped. Returns null on internal
   * inconsistency (never on valid verified input).
   */
  private Expr rewriteCalls(
      Expr e, String fKey, int nargs, List<Arg> extra, Set<String> shadowed) {
    // B3: an empty extra list carries no new arguments (closed-loop floats
    // add zero parameters), so the rewrite is the identity: return the
    // input untouched instead of copying every saturated call node.
    if (extra == null || extra.isEmpty()) {
      return e;
    }
    if (e instanceof App a) {
      if (!shadowed.contains(a.fun().key()) && a.fun().key().equals(fKey)) {
        if (a.args().size() != nargs) {
          return null;
        }
        for (Arg ex : extra) {
          if (ex instanceof VarArg v && shadowed.contains(v.id().key())) {
            return null;
          }
        }
        List<Arg> args = new ArrayList<>(a.args());
        args.addAll(extra);
        return new App(a.fun(), List.copyOf(args));
      }
      return e;
    }
    if (e instanceof CaseE c) {
      Expr scrut = rewriteCalls(c.scrut(), fKey, nargs, extra, shadowed);
      if (scrut == null) {
        return null;
      }
      Set<String> inner = new HashSet<>(shadowed);
      inner.add(c.binder().id().key());
      List<Alt> alts = new ArrayList<>();
      for (Alt a : c.alts()) {
        Set<String> alt = new HashSet<>(inner);
        for (Binder b : a.binders()) {
          alt.add(b.id().key());
        }
        Expr rhs = rewriteCalls(a.rhs(), fKey, nargs, extra, alt);
        if (rhs == null) {
          return null;
        }
        alts.add(rhs == a.rhs() ? a : new Alt(a.c(), a.con(), a.lit(), a.binders(), rhs));
      }
      return new CaseE(scrut, c.binder(), c.altType(), List.copyOf(alts));
    }
    if (e instanceof LetE l) {
      Set<String> rhsScope = new HashSet<>(shadowed);
      if (l.rec()) {
        for (Bind b : l.binds()) {
          rhsScope.add(b.binder().id().key());
        }
      }
      List<Bind> binds = new ArrayList<>();
      for (Bind b : l.binds()) {
        if (b.rhs() instanceof Closure c) {
          Set<String> inner = new HashSet<>(rhsScope);
          for (Binder a : c.args()) {
            inner.add(a.id().key());
          }
          Expr body = rewriteCalls(c.body(), fKey, nargs, extra, inner);
          if (body == null) {
            return null;
          }
          binds.add(body == c.body() ? b
              : new Bind(b.binder(), new Closure(c.update(), c.ccs(), c.free(),
                  c.args(), body, c.typeReps(), c.deadEnd())));
        } else {
          binds.add(b);
        }
      }
      Set<String> body = new HashSet<>(shadowed);
      for (Bind b : l.binds()) {
        body.add(b.binder().id().key());
      }
      Expr be = rewriteCalls(l.body(), fKey, nargs, extra, body);
      if (be == null) {
        return null;
      }
      return new LetE(l.noEscape(), l.rec(), List.copyOf(binds), be);
    }
    if (e instanceof TickE t) {
      Expr body = rewriteCalls(t.body(), fKey, nargs, extra, shadowed);
      return body == null ? null : new TickE(t.tick(), body);
    }
    return e;
  }

  /**
   * Extend nested {@code free} lists with freshly inserted captures (see
   * the class note). Occurrence is transitive: an ident occurring anywhere
   * in a closure's body subtree (modulo shadowing) must be listed by that
   * closure and every closure enclosing it. Idents rebound inside the
   * subtree keep their local meaning and are left alone.
   */
  private static Expr closeInsertedCaptures(Expr e, List<Ident> inserted) {
    if (e == null || inserted == null || inserted.isEmpty()) {
      return e;
    }
    Map<String, Ident> need = new LinkedHashMap<>();
    for (Ident id : inserted) {
      if (id != null && id.isLocal()) {
        need.putIfAbsent(id.key(), id);
      }
    }
    if (need.isEmpty()) {
      return e;
    }
    return closeCaptures(e, need, new HashSet<>());
  }

  private static Expr closeCaptures(Expr e, Map<String, Ident> need, Set<String> bound) {
    if (e instanceof CaseE c) {
      Expr scrut = closeCaptures(c.scrut(), need, bound);
      Set<String> inner = new HashSet<>(bound);
      inner.add(c.binder().id().key());
      List<Alt> alts = new ArrayList<>();
      boolean changed = scrut != c.scrut();
      for (Alt a : c.alts()) {
        Set<String> alt = new HashSet<>(inner);
        for (Binder b : a.binders()) {
          alt.add(b.id().key());
        }
        Expr rhs = closeCaptures(a.rhs(), need, alt);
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
      Set<String> rhsScope = new HashSet<>(bound);
      if (l.rec()) {
        for (Bind b : l.binds()) {
          rhsScope.add(b.binder().id().key());
        }
      }
      List<Bind> binds = new ArrayList<>();
      boolean changed = false;
      for (Bind b : l.binds()) {
        if (b.rhs() instanceof Closure c) {
          Set<String> inner = new HashSet<>(rhsScope);
          for (Binder a : c.args()) {
            inner.add(a.id().key());
          }
          Expr body = closeCaptures(c.body(), need, inner);
          List<Ident> free = new ArrayList<>(c.free());
          Set<String> has = new HashSet<>();
          for (Ident f : free) {
            has.add(f.key());
          }
          // B3: one free-key sweep per closure body replaces one occursFree
          // scan (plus a bound-set copy) per inserted capture; the
          // membership tests below match occursFree exactly.
          // See Note [Single-pass free keys] in PeepholeLicmPass.
          Set<String> occurring = sweepFreeKeys(body, inner);
          for (Map.Entry<String, Ident> ne : need.entrySet()) {
            if (!inner.contains(ne.getKey()) && !has.contains(ne.getKey())
                && occurring.contains(ne.getKey())) {
              free.add(ne.getValue());
              has.add(ne.getKey());
            }
          }
          if (body == c.body() && free.size() == c.free().size()) {
            binds.add(b);
          } else {
            changed = true;
            binds.add(new Bind(b.binder(), new Closure(c.update(), c.ccs(), List.copyOf(free),
                c.args(), body, c.typeReps(), c.deadEnd())));
          }
        } else {
          binds.add(b);
        }
      }
      Set<String> bodyScope = new HashSet<>(bound);
      for (Bind b : l.binds()) {
        bodyScope.add(b.binder().id().key());
      }
      Expr be = closeCaptures(l.body(), need, bodyScope);
      if (!changed && be == l.body()) {
        return l;
      }
      return new LetE(l.noEscape(), l.rec(), List.copyOf(binds), be);
    }
    if (e instanceof TickE t) {
      Expr body = closeCaptures(t.body(), need, bound);
      return body == t.body() ? t : new TickE(t.tick(), body);
    }
    return e;
  }

  /**
   * Keys occurring free in {@code e} under {@code bound}, collected in one
   * pass. Mirrors {@link PeepholeLicmPass#occursFree} branch for branch —
   * including the nested-closure {@code free} lists — so {@code key ∈
   * sweepFreeKeys(e, bound)} ⟺ {@code occursFree(e, key, bound)}.
   * See Note [Single-pass free keys] in {@code PeepholeLicmPass}.
   */
  private static Set<String> sweepFreeKeys(Expr e, Set<String> bound) {
    Set<String> out = new HashSet<>();
    sweepFreeKeysInto(e, bound, out);
    return out;
  }

  private static void sweepFreeKeysInto(Expr e, Set<String> bound, Set<String> out) {
    if (e instanceof App a) {
      if (!bound.contains(a.fun().key())) {
        out.add(a.fun().key());
      }
      for (Arg arg : a.args()) {
        if (arg instanceof VarArg v && !bound.contains(v.id().key())) {
          out.add(v.id().key());
        }
      }
      return;
    }
    if (e instanceof ConE c) {
      sweepFreeArgs(c.args(), bound, out);
      return;
    }
    if (e instanceof OpE o) {
      sweepFreeArgs(o.args(), bound, out);
      return;
    }
    if (e instanceof CaseE c) {
      sweepFreeKeysInto(c.scrut(), bound, out);
      Set<String> inner = new HashSet<>(bound);
      inner.add(c.binder().id().key());
      for (Alt a : c.alts()) {
        Set<String> alt = new HashSet<>(inner);
        for (Binder b : a.binders()) {
          alt.add(b.id().key());
        }
        sweepFreeKeysInto(a.rhs(), alt, out);
      }
      return;
    }
    if (e instanceof LetE l) {
      Set<String> rhsScope = new HashSet<>(bound);
      if (l.rec()) {
        for (Bind b : l.binds()) {
          rhsScope.add(b.binder().id().key());
        }
      }
      for (Bind b : l.binds()) {
        if (b.rhs() instanceof Closure c) {
          Set<String> inner = new HashSet<>(rhsScope);
          for (Binder a : c.args()) {
            inner.add(a.id().key());
          }
          for (Ident f : c.free()) {
            if (!inner.contains(f.key())) {
              out.add(f.key());
            }
          }
          sweepFreeKeysInto(c.body(), inner, out);
        } else if (b.rhs() instanceof ConRhs cr) {
          sweepFreeArgs(cr.args(), rhsScope, out);
        }
      }
      Set<String> body = new HashSet<>(bound);
      for (Bind b : l.binds()) {
        body.add(b.binder().id().key());
      }
      sweepFreeKeysInto(l.body(), body, out);
      return;
    }
    if (e instanceof TickE t) {
      sweepFreeKeysInto(t.body(), bound, out);
    }
  }

  private static void sweepFreeArgs(List<Arg> args, Set<String> bound, Set<String> out) {
    for (Arg arg : args) {
      if (arg instanceof VarArg v && !bound.contains(v.id().key())) {
        out.add(v.id().key());
      }
    }
  }

  /** Every binder key declared anywhere inside {@code e}. */
  private Set<String> allKeys(Expr e) {
    Set<String> out = new HashSet<>();
    collectKeys(e, out);
    return out;
  }

  private void collectKeys(Expr e, Set<String> out) {
    if (e instanceof CaseE c) {
      out.add(c.binder().id().key());
      collectKeys(c.scrut(), out);
      for (Alt a : c.alts()) {
        for (Binder b : a.binders()) {
          out.add(b.id().key());
        }
        collectKeys(a.rhs(), out);
      }
    } else if (e instanceof LetE l) {
      for (Bind b : l.binds()) {
        out.add(b.binder().id().key());
        if (b.rhs() instanceof Closure c) {
          for (Binder a : c.args()) {
            out.add(a.id().key());
          }
          collectKeys(c.body(), out);
        }
      }
      collectKeys(l.body(), out);
    } else if (e instanceof TickE t) {
      collectKeys(t.body(), out);
    }
  }

  /**
   * Fresh local ident whose key collides with neither {@code taken} nor
   * any binder visible in {@code scope}. The key is the canonical render
   * of the emitted identity object, so {@code Writer} round-trips it.
   */
  private Ident freshLocal(String base, Set<String> taken, Map<String, Binder> scope) {
    for (int i = 0; ; i++) {
      String name = base + "_" + (freshSeq + i);
      int ord = 1000000 + freshSeq + i;
      Map<String, Object> m = new LinkedHashMap<>();
      m.put("entity", "binding");
      m.put("name", name);
      m.put("ns", "v");
      m.put("ord", ord);
      Ident id = new Ident(Json.render(m), "binding", null, null, "v", name, null, ord);
      if (!taken.contains(id.key()) && !scope.containsKey(id.key())
          && (takenTop == null || !takenTop.contains(id.key()))) {
        freshSeq += i + 1;
        return id;
      }
    }
  }
}
