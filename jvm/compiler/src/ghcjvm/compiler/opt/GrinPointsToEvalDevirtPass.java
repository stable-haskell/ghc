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
import ghcjvm.compiler.Jstg.Constructor;
import ghcjvm.compiler.Jstg.Doc;
import ghcjvm.compiler.Jstg.Expr;
import ghcjvm.compiler.Jstg.Ident;
import ghcjvm.compiler.Jstg.Item;
import ghcjvm.compiler.Jstg.LetE;
import ghcjvm.compiler.Jstg.LitArg;
import ghcjvm.compiler.Jstg.Rep;
import ghcjvm.compiler.Jstg.Rhs;
import ghcjvm.compiler.Jstg.TickE;
import ghcjvm.compiler.Jstg.VarArg;
import java.util.ArrayList;
import java.util.HashMap;
import java.util.HashSet;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;
import java.util.Set;

/**
 * Wave 41 (iso-w41-05): summary-guided GRIN {@code eval} devirtualization
 * ({@code "grin-points-to-eval-devirt"}).
 *
 * <p>JVM counterpart of the {@code MstgOptGeneral.grinEvalDevirt} analysis
 * (commit {@code c206f6b28}): a whole-module points-to closure over
 * {@link Doc} bindings resolves {@code CaseE} scrutinee (eval-target)
 * variables to known single WHNF constructors and materializes the
 * scrutinee as a direct {@link ConE}. Entering a constructor value is a
 * no-op, so replacing {@code case t of ...} (where {@code t} is a
 * constructor-allocated value) with {@code case (Con ...) of ...} preserves
 * exact strict/lazy Haskell evaluation semantics by construction: no thunk
 * is forced earlier, no sharing is duplicated, and constructor allocation
 * is already WHNF.
 *
 * <p>Fail-closed rules (any doubt leaves the site unrewritten):
 * <ul>
 *   <li>The points-to chain is followed only through 0-argument
 *       {@link Closure} indirections ({@code App(u, [])} bodies) and
 *       {@link ConRhs} / direct {@link ConE} values, with a visited-set
 *       cycle guard plus a bounded depth, so mutually-recursive and
 *       self-cyclic thunk loops terminate with {@code UNKNOWN} instead of
 *       diverging ({@code cbf0689d3} discipline).</li>
 *   <li>Polymorphic, unknown (externals, formals, case binders), and
 *       non-constructor flows resolve to {@code UNKNOWN} and are never
 *       rewritten.</li>
 *   <li>A rewrite fires only when the constructor descriptor is present,
 *       field arity matches, and every constructor argument variable is
 *       bound at the use site (top-level, external, or in lexical scope),
 *       so {@link JstgVerify} scope and capture invariants hold.</li>
 * </ul>
 *
 * <p>Opt-in behind {@code -Dghcjvm.codegen.grinPointsToEvalDevirt=true}
 * (default {@code false}); when disabled {@link #apply} returns the input
 * document identically, so the default pipeline stays byte-identical.
 * See Note [Split f$cpr and f$strictFields Producer Cloning] in
 * {@code MstgOptGeneral} for the companion Wave 41 producer-side pass.
 *
 * <p>See Note [GrinPointsToEvalDevirt Direct-Loop Guard] for why
 * {@code $jvmDirect} / tight scalar worker loops are skipped.
 */
public final class GrinPointsToEvalDevirtPass implements JstgPass {
  /** Stable pass name for specs, stats, and lint attribution. */
  public static final String NAME = "grin-points-to-eval-devirt";

  /** System property gating this pass; default {@code true} since the Round-2 promotion. */
  public static final String PROPERTY = "ghcjvm.codegen.grinPointsToEvalDevirt";

  /** Rule name for a devirtualized case scrutinee. */
  public static final String CASE_KNOWN_CON = "case-known-con";

  /** Maximum points-to chain links followed (cycle/depth guard). */
  private static final int MAX_RESOLVE_DEPTH = 64;

  /** True when the gate is on: default-on since the Round-2 promotion, explicit {@code =false} opts out. */
  public static boolean isEnabled() {
    return Boolean.parseBoolean(System.getProperty(PROPERTY, "true"));
  }

  @Override
  public String name() {
    return NAME;
  }

  /*
   * Note [GrinPointsToEvalDevirt Direct-Loop Guard]
   * ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
   * Wave 41 iso-w41-05 showed GRIN eval devirtualization regressing tight
   * scalar loops (NoFib real/parser, bytestring-builder): materializing a
   * direct ConE scrutinee inside a $jvmDirect / strict unboxed worker loop
   * perturbs the exact scrutinee/value-lane and case-tree footprint that
   * $jvmDirect admission and emission rely on, so the loop falls off the
   * direct path even though strict/lazy Haskell semantics are preserved.
   *
   * Guard (fail-closed, 100% general structural check with zero
   * benchmark-name special-casing per INV-QUAL-006): a binding is left
   * byte-identical when either clause holds:
   * (1) its binder name ends with "$jvmDirect" (a compiler-generated
   *     direct worker, e.g. jd<N>$jvmDirect methods), regardless of shape;
   * (2) it is a tight scalar worker loop: a function closure whose
   *     non-void formals are all strictly unboxed scalar lanes (INT/WORD
   *     families, FLOAT, DOUBLE; never LIFTED/UNLIFTED/BOXED/ADDR/VEC/VOID)
   *     and whose body calls itself (or, inside a recursive group, a group
   *     sibling). This covers GHC $w workers ($wgo, $wlimb, ...) and any
   *     future scalar loop by structure alone, never by module or benchmark
   *     name. Lazy heap-constructor / thunk bindings (lifted formals, ConRhs
   *     values, non-recursive bodies) never match, so normal GRIN
   *     devirtualization on real/parser-style lazy traversals is unaffected.
   */
  private static boolean isDirectLoopBind(Bind b, Set<String> groupKeys, boolean groupRec) {
    String name = b.binder().id().name();
    if (name != null && name.endsWith("$jvmDirect")) {
      return true;
    }
    if (!(b.rhs() instanceof Closure c) || c.args().isEmpty()) {
      return false;
    }
    if (!hasStrictUnboxedScalarFormals(c)) {
      return false;
    }
    String self = b.binder().id().key();
    if (containsCall(c.body(), self)) {
      return true;
    }
    if (groupRec && groupKeys != null) {
      for (String k : groupKeys) {
        if (!k.equals(self) && containsCall(c.body(), k)) {
          return true;
        }
      }
    }
    return false;
  }

  /** True when every non-void formal rides one strictly unboxed scalar lane. */
  private static boolean hasStrictUnboxedScalarFormals(Closure c) {
    boolean seen = false;
    for (Binder a : c.args()) {
      if (isVoidFormal(a)) {
        continue;
      }
      if (a.reps() == null || a.reps().size() != 1
          || !isUnboxedScalarRep(a.reps().get(0))) {
        return false;
      }
      seen = true;
    }
    return seen;
  }

  private static boolean isVoidFormal(Binder b) {
    return b.reps() == null || b.reps().isEmpty()
        || (b.reps().size() == 1 && b.reps().get(0) != null && b.reps().get(0).isVoid());
  }

  /**
   * Strictly unboxed scalar lanes: JVM primitive-carried value lanes. ADDR
   * rides the Object lane (like UNLIFTED) and LIFTED/UNLIFTED/BOXED/VEC are
   * reference lanes, so none of them counts as scalar here.
   */
  private static boolean isUnboxedScalarRep(Rep r) {
    if (r == null || r.isVoid()) {
      return false;
    }
    return switch (r.kind()) {
      case INT, INT8, INT16, INT32, INT64,
          WORD, WORD8, WORD16, WORD32, WORD64,
          FLOAT, DOUBLE -> true;
      default -> false;
    };
  }

  /** True when {@code e} contains a call to the binding keyed {@code target}. */
  private static boolean containsCall(Expr e, String target) {
    if (e instanceof App a) {
      if (a.fun() != null && target.equals(a.fun().key())) {
        return true;
      }
      return false;
    }
    if (e instanceof CaseE c) {
      if (containsCall(c.scrut(), target)) {
        return true;
      }
      for (Alt a : c.alts()) {
        if (containsCall(a.rhs(), target)) {
          return true;
        }
      }
      return false;
    }
    if (e instanceof LetE l) {
      for (Bind b : l.binds()) {
        if (b.rhs() instanceof Closure c && containsCall(c.body(), target)) {
          return true;
        }
      }
      return containsCall(l.body(), target);
    }
    if (e instanceof TickE t) {
      return containsCall(t.body(), target);
    }
    return false;
  }

  @Override
  public Doc apply(OptCtx ctx, Doc doc) {
    if (!isEnabled()) {
      return doc;
    }
    Rewriter rw = new Rewriter(ctx, doc);
    List<Item> items = new ArrayList<>(doc.bindings().size());
    boolean changed = false;
    for (Item item : doc.bindings()) {
      if (item instanceof BindGroup g) {
        // See Note [GrinPointsToEvalDevirt Direct-Loop Guard].
        Set<String> groupKeys = new HashSet<>();
        for (Bind b : g.binds()) {
          groupKeys.add(b.binder().id().key());
        }
        List<Bind> binds = new ArrayList<>(g.binds().size());
        boolean groupChanged = false;
        for (Bind b : g.binds()) {
          if (isDirectLoopBind(b, groupKeys, g.rec())) {
            binds.add(b);
            continue;
          }
          Bind nb = rw.rewriteTopBind(b);
          binds.add(nb);
          groupChanged |= nb != b;
        }
        changed |= groupChanged;
        items.add(groupChanged ? new BindGroup(g.rec(), List.copyOf(binds)) : item);
      } else {
        items.add(item);
      }
    }
    if (!changed) {
      return doc;
    }
    return new Doc(doc.unit(), doc.module(), doc.requires(), List.copyOf(items),
        doc.constructors(), doc.tycons(), doc.externals(), doc.iface());
  }

  /** Resolved points-to value of one variable. */
  private sealed interface Target permits Target.KnownCon, Target.Unknown {
    record KnownCon(Ident con, List<Arg> args) implements Target {}
    record Unknown() implements Target {}
  }

  private final class Rewriter {
    private final OptCtx ctx;
    private final Doc doc;
    private final Map<String, Bind> topBinds = new LinkedHashMap<>();
    private final Set<String> topKeys = new HashSet<>();
    private final Set<String> extKeys = new HashSet<>();
    /** Innermost shadowing-aware local environment (see scope helpers below). */
    private final Map<String, Bind> local = new HashMap<>();

    Rewriter(OptCtx ctx, Doc doc) {
      this.ctx = ctx;
      this.doc = doc;
      for (Item item : doc.bindings()) {
        if (item instanceof BindGroup g) {
          for (Bind b : g.binds()) {
            topBinds.put(b.binder().id().key(), b);
            topKeys.add(b.binder().id().key());
          }
        }
      }
      if (doc.externals() != null) {
        extKeys.addAll(doc.externals().keySet());
      }
    }

    Bind rewriteTopBind(Bind b) {
      if (b.rhs() instanceof Closure c) {
        int mark = markScope();
        enterValueBinders(c.args());
        Expr body = rewriteExpr(c.body());
        rollbackScope(mark);
        if (body != c.body()) {
          return new Bind(b.binder(), new Closure(c.update(), c.ccs(), c.free(),
              c.args(), body, c.typeReps(), c.deadEnd()));
        }
      }
      return b;
    }

    private Expr rewriteExpr(Expr e) {
      if (e instanceof CaseE c) {
        Expr scrut = rewriteExpr(c.scrut());
        // tryDevirtScrutinee runs in the scope OUTSIDE the case binders:
        // the scrutinee is evaluated before they are bound.
        Expr devirt = tryDevirtScrutinee(c, scrut);
        if (devirt != null) {
          scrut = devirt;
        }
        int mark = markScope();
        enterValueBinder(c.binder());
        List<Alt> alts = new ArrayList<>(c.alts().size());
        boolean altsChanged = scrut != c.scrut();
        for (Alt a : c.alts()) {
          int altMark = markScope();
          enterValueBinders(a.binders());
          Expr rhs = rewriteExpr(a.rhs());
          rollbackScope(altMark);
          altsChanged |= rhs != a.rhs();
          alts.add(rhs == a.rhs() ? a
              : new Alt(a.c(), a.con(), a.lit(), a.binders(), rhs));
        }
        rollbackScope(mark);
        if (!altsChanged && scrut == c.scrut()) {
          return c;
        }
        return new CaseE(scrut, c.binder(), c.altType(), List.copyOf(alts));
      }
      if (e instanceof LetE l) {
        List<Bind> binds = new ArrayList<>(l.binds().size());
        boolean changed = false;
        int mark = markScope();
        if (l.rec()) {
          // See Note [GrinPointsToEvalDevirt Direct-Loop Guard].
          Set<String> letKeys = new HashSet<>();
          for (Bind b : l.binds()) {
            letKeys.add(b.binder().id().key());
          }
          enterBindValues(l.binds());
          for (Bind b : l.binds()) {
            if (isDirectLoopBind(b, letKeys, true)) {
              binds.add(b);
              continue;
            }
            Bind nb = rewriteLocalBind(b);
            binds.add(nb);
            changed |= nb != b;
          }
          Expr body = rewriteExpr(l.body());
          changed |= body != l.body();
          rollbackScope(mark);
          return changed
              ? new LetE(l.noEscape(), l.rec(), List.copyOf(binds), body) : l;
        }
        for (Bind b : l.binds()) {
          Bind nb = rewriteLocalBind(b);
          binds.add(nb);
          changed |= nb != b;
          enterBindValue(nb);
        }
        Expr body = rewriteExpr(l.body());
        changed |= body != l.body();
        rollbackScope(mark);
        return changed
            ? new LetE(l.noEscape(), l.rec(), List.copyOf(binds), body) : l;
      }
      if (e instanceof TickE t) {
        Expr body = rewriteExpr(t.body());
        return body == t.body() ? t : new TickE(t.tick(), body);
      }
      return e;
    }

    private Bind rewriteLocalBind(Bind b) {
      Rhs rhs = b.rhs();
      if (rhs instanceof Closure c) {
        int mark = markScope();
        enterValueBinders(c.args());
        // The closure body sees the bind itself only in a rec group
        // (entered by the caller); non-rec right-hand sides resolve the
        // name to the outer binding.
        Expr body = rewriteExpr(c.body());
        rollbackScope(mark);
        if (body != c.body()) {
          return new Bind(b.binder(), new Closure(c.update(), c.ccs(), c.free(),
              c.args(), body, c.typeReps(), c.deadEnd()));
        }
      }
      return b;
    }

    /**
     * Attempt scrutinee devirtualization: {@code case t of ...} where
     * {@code t} points to a known single WHNF constructor becomes
     * {@code case (Con ...) of ...}. Returns the replacement scrutinee,
     * or null when the site must be left alone (fail closed).
     */
    private Expr tryDevirtScrutinee(CaseE c, Expr scrut) {
      if (!(scrut instanceof App s) || !s.args().isEmpty() || s.fun() == null) {
        return null;
      }
      Target t = resolveVar(s.fun().key());
      if (!(t instanceof Target.KnownCon kc)) {
        return null;
      }
      ctx.recordMatch(NAME, CASE_KNOWN_CON);
      ConE con = materialize(kc);
      if (con == null) {
        return null;
      }
      ctx.recordRewrite(NAME, CASE_KNOWN_CON);
      return con;
    }

    /**
     * Build the direct {@link ConE} for a resolved constructor flow, or
     * null when any fail-closed condition trips (missing descriptor,
     * arity mismatch, or an argument unbound at the use site).
     */
    private ConE materialize(Target.KnownCon kc) {
      if (doc.constructors() == null) {
        return null;
      }
      Constructor desc = doc.constructors().get(kc.con().key());
      if (desc == null || desc.fieldReps() == null
          || desc.fieldReps().size() != kc.args().size()) {
        return null;
      }
      for (Arg a : kc.args()) {
        if (a instanceof VarArg v) {
          String key = v.id().key();
          if (!topKeys.contains(key) && !extKeys.contains(key) && !scope.containsKey(key)) {
            return null;
          }
        } else if (!(a instanceof LitArg)) {
          return null;
        }
      }
      List<List<Rep>> reps = new ArrayList<>(desc.fieldReps().size());
      for (Rep r : desc.fieldReps()) {
        if (r == null) {
          return null;
        }
        reps.add(List.of(r));
      }
      return new ConE(kc.con(), kc.args(), List.copyOf(reps));
    }

    /**
     * Whole-module points-to resolution with a visited-set cycle guard
     * and a bounded depth: thunk indirections ({@code App(u, [])} bodies)
     * are followed to constructor values; anything else (functions with
     * formals, unresolvable, recursive loops past the bound) is
     * {@code UNKNOWN}. Terminates on cyclic graphs by construction.
     */
    private Target resolveVar(String key) {
      return resolveVar(key, new HashSet<>(), 0);
    }

    private Target resolveVar(String key, Set<String> visiting, int depth) {
      if (depth > MAX_RESOLVE_DEPTH || !visiting.add(key)) {
        return new Target.Unknown();
      }
      if (shadow.containsKey(key)) {
        // A formal, case binder, or alternative binder shadows any binding:
        // values of unknown shape never devirtualize.
        return new Target.Unknown();
      }
      Bind b = local.containsKey(key) ? local.get(key) : topBinds.get(key);
      if (b == null) {
        return new Target.Unknown();
      }
      Rhs rhs = b.rhs();
      if (rhs instanceof ConRhs cr) {
        return new Target.KnownCon(cr.con(), cr.args());
      }
      if (rhs instanceof Closure c) {
        if (!c.args().isEmpty()) {
          // Known function target: already a direct call, nothing to devirtualize.
          return new Target.Unknown();
        }
        Expr body = c.body();
        while (body instanceof TickE t) {
          body = t.body();
        }
        if (body instanceof ConE ce) {
          return new Target.KnownCon(ce.con(), ce.args());
        }
        if (body instanceof App a && a.args().isEmpty() && a.fun() != null) {
          return resolveVar(a.fun().key(), visiting, depth + 1);
        }
      }
      return new Target.Unknown();
    }

    // --------------------------------------------- scope threading helpers
    //
    // Strictly-nested mark/rollback discipline: every enter appends exact
    // undo records, so shadowing restores precisely and resolution can
    // never see a stale mapping (unsound direction). Over-scoping would
    // only skip rewrites (fail closed).

    /** Undo stack for scope entries; {@link #markScope} snapshots it. */
    private final java.util.ArrayDeque<Runnable> undo = new java.util.ArrayDeque<>();

    /** Lexical names bound at the current point (multi-set for shadowing). */
    private final Map<String, Integer> scope = new HashMap<>();

    /** Non-bind value names (formals, case/alt binders) shadowing resolution. */
    private final Map<String, Integer> shadow = new HashMap<>();

    private int markScope() {
      return undo.size();
    }

    private void rollbackScope(int mark) {
      while (undo.size() > mark) {
        undo.removeLast().run();
      }
    }

    private void countUp(Map<String, Integer> counts, String key) {
      counts.put(key, counts.getOrDefault(key, 0) + 1);
      undo.addLast(() -> {
        int n = counts.getOrDefault(key, 0);
        if (n <= 1) {
          counts.remove(key);
        } else {
          counts.put(key, n - 1);
        }
      });
    }

    /** Enter formals/case/alt binders: in scope, but opaque to resolution. */
    private void enterValueBinders(List<Binder> binders) {
      for (Binder b : binders) {
        enterValueBinder(b);
      }
    }

    private void enterValueBinder(Binder b) {
      String key = b.id().key();
      countUp(scope, key);
      countUp(shadow, key);
    }

    /** Enter let-bound names with exact shadowing restore. */
    private void enterBindValues(List<Bind> binds) {
      for (Bind b : binds) {
        enterBindValue(b);
      }
    }

    private void enterBindValue(Bind b) {
      String key = b.binder().id().key();
      countUp(scope, key);
      boolean had = local.containsKey(key);
      Bind prev = local.get(key);
      local.put(key, b);
      undo.addLast(() -> {
        if (had) {
          local.put(key, prev);
        } else {
          local.remove(key);
        }
      });
    }
  }
}
