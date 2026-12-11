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
 * "reentrant"}, non-empty args, heap-captures {@code <= maxLambdaLiftFree}
 * with scalar captures sunk to register lanes per Note [Scalar capture
 * sink]) is eligible when every reference to it — in its own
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
 *
 * <p>Note [B3 Opt Pass Throughput]
 * ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
 * Throughput-only shapes: the sweep, case, and let rebuild lists are
 * lazy prefix-copies (unchanged nodes share the input lists), and every
 * scratch list/map/set is pre-sized from its known bound (binding, arm,
 * binder, formal, free, or inserted count). Every rewrite decision is
 * unchanged.
 *
 * <p>Note [Identity-stable call rewrites (w293)]
 * ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
 * The saturation-rewrite walks ({@code rewriteCalls},
 * {@code rewriteForwarderCalls}) and the capture-closing walk
 * ({@code closeCaptures}) previously rebuilt every {@code CaseE}/
 * {@code LetE} node and bind/alt list on their path, even when no
 * call site fired below them. They now use the same lazy
 * prefix-copy discipline as {@code liftExpr}: a subtree with no
 * rewritten call returns its input node identically, unchanged
 * alternatives and binds keep their input objects, and a closure
 * whose body and {@code free} list both survive keeps its input
 * lists. {@code tryLift} additionally skips the two whole-body
 * taken-key censuses for a closed loop ({@code liftFree} empty),
 * which mints no fresh parameter. Every eligibility, saturation,
 * and capture decision is unchanged; only allocation on the hot
 * descent drops.
 */
public final class LambdaLiftPass implements JstgPass {
  /** Stable pass name for specs, stats, and lint attribution. */
  public static final String NAME = "lambda-lift";

  /**
   * Note [Depth-counted lift scopes]
   * ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
   * The lift, saturation, and call-rewrite walks thread one shared
   * scope map plus one shared local-function set down the descent and
   * add/remove each binder around its subtree (restoring shadowed
   * entries key for key), instead of copying the whole scope per
   * {@code CaseE}, per alternative, per {@code LetE}, and per closure
   * right-hand side. Binder lists are usually short while scopes grow
   * with nesting depth, so per-node full copies dominated the
   * traversal cost on deeply nested loop bodies. Push/pop restores
   * exactly (duplicate keys unwind in reverse), so every eligibility,
   * saturation, and rewrite decision agrees with the old copying walk
   * on every input while the hot descent allocates only small
   * push-restore records instead of one map plus one set per node.
   * The helpers below are the only scope primitives the four walks
   * use; {@code closeCaptures}/{@code sweepFreeKeysInto} keep their
   * existing single-sweep discipline and are out of scope.
   */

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

  /**
   * Push one binder onto the shared lift scope; returns the shadowed
   * entry (null when the key was absent — re-check with
   * {@code containsKey} at pop). See Note [Depth-counted lift scopes].
   */
  static Binder scopePush(Map<String, Binder> scope, String key, Binder value) {
    Binder prev = scope.get(key);
    scope.put(key, value);
    return prev;
  }

  /**
   * Pop one binder pushed by {@link #scopePush}; {@code had} is whether
   * the key was already present before the push.
   */
  static void scopePop(Map<String, Binder> scope, String key, Binder prev, boolean had) {
    if (had) {
      scope.put(key, prev);
    } else {
      scope.remove(key);
    }
  }

  /**
   * Hide one local-function key; returns true when the key was present
   * (the caller must restore it with {@link #fnsRestore}).
   */
  static boolean fnsHide(Set<String> fns, String key) {
    return fns.remove(key);
  }

  /**
   * Restore one local-function key to its pre-descent presence
   * ({@code had} from {@link #fnsHide}, or from {@code containsKey}
   * before a plain {@code add}). Covers both hide (shadowing) and show
   * (closure-bind) pushes.
   */
  static void fnsRestore(Set<String> fns, String key, boolean had) {
    if (had) {
      fns.add(key);
    } else {
      fns.remove(key);
    }
  }

  /** Add one shadowing key; returns true when newly added (must be dropped). */
  static boolean scopeAdd(Set<String> scope, String key) {
    return scope.add(key);
  }

  /** Drop one key added by {@link #scopeAdd} (no-op when it pre-existed). */
  static void scopeDrop(Set<String> scope, String key, boolean added) {
    if (added) {
      scope.remove(key);
    }
  }

  /** Push every bind key of {@code binds}; returns per-key added flags. */
  static boolean[] scopePushBinds(Set<String> scope, List<Bind> binds) {
    boolean[] added = new boolean[binds.size()];
    for (int i = 0; i < binds.size(); i++) {
      added[i] = scopeAdd(scope, binds.get(i).binder().id().key());
    }
    return added;
  }

  /** Pop keys pushed by {@link #scopePushBinds}, in reverse. */
  static void scopePopBinds(Set<String> scope, List<Bind> binds, boolean[] added) {
    for (int i = binds.size() - 1; i >= 0; i--) {
      scopeDrop(scope, binds.get(i).binder().id().key(), added[i]);
    }
  }

  @Override
  public Doc apply(OptCtx ctx, Doc doc) {
    freshSeq = 0;
    // Pre-sized from the top-level binding count (see Note [B3 Opt Pass
    // Throughput]).
    Map<String, Binder> scope = new HashMap<>((doc.bindings().size() * 2) + 1);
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
    // Pre-sized sweep list (see Note [B3 Opt Pass Throughput]); per-group
    // bind lists are lazy prefix-copies so lift-free groups share the
    // input list.
    List<Item> items = new ArrayList<>(doc.bindings().size());
    boolean changed = false;
    for (Item item : doc.bindings()) {
      if (item instanceof BindGroup g) {
        floated = new ArrayList<>(2);
        List<Bind> binds = null;
        List<Bind> src = g.binds();
        boolean groupChanged = false;
        for (int i = 0, n = src.size(); i < n; i++) {
          Bind b = src.get(i);
          Bind nb = liftBind(ctx, b);
          groupChanged |= nb != b;
          if (binds != null) {
            binds.add(nb);
          } else if (nb != b) {
            binds = new ArrayList<>(src.subList(0, i));
            binds.add(nb);
          }
        }
        items.addAll(floated);
        groupChanged |= !floated.isEmpty();
        floated = null;
        items.add(groupChanged
            ? new BindGroup(g.rec(), binds == null ? src : List.copyOf(binds)) : item);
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
    // Pre-sized from the free/formal counts (see Note [B3 Opt Pass
    // Throughput]).
    Map<String, Binder> inner = new HashMap<>((c.free().size() + c.args().size()) * 2 + 1);
    for (Ident f : c.free()) {
      if (topScope == null || !topScope.containsKey(f.key())) {
        inner.putIfAbsent(f.key(), null);
      }
    }
    for (Binder a : c.args()) {
      inner.put(a.id().key(), a);
    }
    // Mutable working fn-set: liftExpr hides shadowed keys in place
    // (see Note [Depth-counted lift scopes]) and restores on exit.
    Expr body = liftExpr(ctx, c.body(), inner, new HashSet<>());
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
      // See Note [Depth-counted lift scopes]: one shared scope and
      // fn-set for the whole case; the binder hides for the
      // alternatives and restores after.
      String cbKey = c.binder().id().key();
      boolean hadCb = scope.containsKey(cbKey);
      Binder prevCb = scopePush(scope, cbKey, c.binder());
      boolean hidCb = fnsHide(localFns, cbKey);
      // Lazy alt list: unchanged cases share the input list (see Note [B3
      // Opt Pass Throughput]).
      List<Alt> caseAlts = c.alts();
      List<Alt> alts = null;
      boolean changed = scrut != c.scrut();
      try {
        for (int ai = 0, an = caseAlts.size(); ai < an; ai++) {
          Alt a = caseAlts.get(ai);
          List<Binder> bs = a.binders();
          Binder[] prev = new Binder[bs.size()];
          boolean[] had = new boolean[bs.size()];
          boolean[] hid = new boolean[bs.size()];
          for (int i = 0; i < bs.size(); i++) {
            String k = bs.get(i).id().key();
            had[i] = scope.containsKey(k);
            prev[i] = scopePush(scope, k, bs.get(i));
            hid[i] = fnsHide(localFns, k);
          }
          Expr rhs;
          try {
            rhs = liftExpr(ctx, a.rhs(), scope, localFns);
          } finally {
            for (int i = bs.size() - 1; i >= 0; i--) {
              String k = bs.get(i).id().key();
              fnsRestore(localFns, k, hid[i]);
              scopePop(scope, k, prev[i], had[i]);
            }
          }
          boolean rhsChanged = rhs != a.rhs();
          changed |= rhsChanged;
          if (alts != null) {
            alts.add(rhsChanged
                ? new Alt(a.c(), a.con(), a.lit(), a.binders(), rhs) : a);
          } else if (rhsChanged) {
            alts = new ArrayList<>(caseAlts.subList(0, ai));
            alts.add(new Alt(a.c(), a.con(), a.lit(), a.binders(), rhs));
          }
        }
      } finally {
        fnsRestore(localFns, cbKey, hidCb);
        scopePop(scope, cbKey, prevCb, hadCb);
      }
      if (!changed) {
        return c;
      }
      return new CaseE(scrut, c.binder(), c.altType(),
          alts == null ? c.alts() : List.copyOf(alts));
    }
    if (e instanceof LetE l) {
      // Lazy bind list: unchanged lets share the input list (see Note [B3
      // Opt Pass Throughput]).
      List<Bind> binds = null;
      List<Bind> src = l.binds();
      // See Note [Identity-stable no-op passes] in JstgOpt: return the
      // input node identically when no nested closure lifted, so
      // enclosing binds (and the document) keep their fast path.
      boolean bindsChanged = false;
      if (!l.rec()) {
        // Non-recursive right-hand sides see the incoming scope, exactly
        // as before.
        for (int i = 0, n = src.size(); i < n; i++) {
          Bind b = src.get(i);
          Bind nb = liftRhs(ctx, b, scope, localFns);
          bindsChanged |= nb != b;
          if (binds != null) {
            binds.add(nb);
          } else if (nb != b) {
            binds = new ArrayList<>(src.subList(0, i));
            binds.add(nb);
          }
        }
      }
      // See Note [Depth-counted lift scopes]: the group keys (and their
      // local-function presence) push onto the shared scope and fn-set
      // for the recursive right-hand sides and the body, then restore.
      int n = l.binds().size();
      Binder[] prevs = new Binder[n];
      boolean[] had = new boolean[n];
      boolean[] fnHad = new boolean[n];
      for (int i = 0; i < n; i++) {
        Bind b = l.binds().get(i);
        String k = b.binder().id().key();
        had[i] = scope.containsKey(k);
        prevs[i] = scopePush(scope, k, b.binder());
        fnHad[i] = localFns.contains(k);
        if (b.rhs() instanceof Closure bc && !bc.args().isEmpty()) {
          localFns.add(k);
        } else {
          localFns.remove(k);
        }
      }
      // tryLift below must see the same group-augmented scope and
      // fn-set the body just rewrote under, so it runs inside the push
      // window; the pop in finally restores the caller's view either way.
      Expr entry = null;
      LetE cur;
      try {
        if (l.rec()) {
          for (int i = 0, m = src.size(); i < m; i++) {
            Bind b = src.get(i);
            Bind nb = liftRhs(ctx, b, scope, localFns);
            bindsChanged |= nb != b;
            if (binds != null) {
              binds.add(nb);
            } else if (nb != b) {
              binds = new ArrayList<>(src.subList(0, i));
              binds.add(nb);
            }
          }
        }
        Expr body = liftExpr(ctx, l.body(), scope, localFns);
        boolean changed = bindsChanged || body != l.body();
        cur = changed
            ? new LetE(l.noEscape(), l.rec(),
                binds == null ? l.binds() : List.copyOf(binds), body)
            : l;
        if (l.binds().size() == 1 && !l.noEscape()) {
          entry = tryLift(ctx, cur, scope, localFns);
          if (entry == null) {
            // w288-e11: a short-lived frame tryLift refuses (typically
            // because it captures another local function) may still be
            // a pure forwarder: flatten it onto its callee instead.
            entry = tryFlattenForwarder(ctx, cur);
          }
        }
      } finally {
        for (int i = n - 1; i >= 0; i--) {
          String k = l.binds().get(i).binder().id().key();
          fnsRestore(localFns, k, fnHad[i]);
          scopePop(scope, k, prevs[i], had[i]);
        }
      }
      if (entry != null) {
        return entry;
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
    // See Note [Depth-counted lift scopes]: free entries push only when
    // absent (putIfAbsent contents, exactly as before), formals push
    // unconditionally, and everything restores in reverse.
    List<Ident> free = c.free();
    List<Binder> args = c.args();
    Binder[] prev = new Binder[free.size() + args.size()];
    boolean[] had = new boolean[free.size() + args.size()];
    boolean[] fnHad = new boolean[args.size()];
    int m = 0;
    for (Ident f : free) {
      String k = f.key();
      had[m] = scope.containsKey(k);
      prev[m] = had[m] ? scope.get(k) : null;
      if (!had[m]) {
        scope.put(k, null);
      }
      m++;
    }
    for (int j = 0; j < args.size(); j++) {
      String k = args.get(j).id().key();
      had[m] = scope.containsKey(k);
      prev[m] = scopePush(scope, k, args.get(j));
      fnHad[j] = fnsHide(localFns, k);
      m++;
    }
    Expr body;
    try {
      body = liftExpr(ctx, c.body(), scope, localFns);
    } finally {
      for (int j = args.size() - 1; j >= 0; j--) {
        fnsRestore(localFns, args.get(j).id().key(), fnHad[j]);
      }
      for (int j = m - 1; j >= 0; j--) {
        String k = j < free.size() ? free.get(j).key() : args.get(j - free.size()).id().key();
        scopePop(scope, k, prev[j], had[j]);
      }
    }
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
    boolean isRec = l.rec();
    String rule = isRec ? "reentrant-loop" : "reentrant-local-fn";
    String fKey = b.binder().id().key();
    Set<String> groupKeys = Set.of(fKey);
    // Captured variables already bound inside the group itself (for a
    // single-binding rec group this is just f) stay put: they are in
    // scope as the rec binder and need no extra parameter.
    // Pre-sized: at most every free variable lifts (see Note [B3 Opt Pass
    // Throughput]).
    List<Ident> liftFree = new ArrayList<>(cl.free().size());
    for (Ident f : cl.free()) {
      if (!groupKeys.contains(f.key())) {
        if (localFns.contains(f.key())) {
          return null;
        }
        liftFree.add(f);
      }
    }
    // Note [Scalar capture sink]: read-only captured primitives (one
    // non-ref, non-void rep lane) ride word/float registers as lifted
    // formals, so they do not consume the heap-capture budget; only
    // reference/unknown/multi-lane captures count against it. The
    // register-capacity gate below still vetoes lane overflow. Unknown
    // reps fail closed (counted), never scalarized.
    int heapCaptures = 0;
    for (Ident f : liftFree) {
      if (!isScalarCapture(f.key(), scope)) {
        heapCaptures++;
      }
    }
    if (heapCaptures > ctx.maxLambdaLiftFree()) {
      return null;
    }
    // Wave 30A non-recursive guard: lift only genuinely capturing locals
    // (1 <= free <= max); closed nonrec functions gain nothing from a float.
    if (!isRec && liftFree.isEmpty()) {
      return null;
    }
    // Non-recursive RHS must not reference its own binder key (that would be
    // an outer same-key binding, which the float rename must not capture).
    if (!isRec) {
      Set<String> argKeys = new HashSet<>((cl.args().size() * 2) + 1);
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
    // Pre-sized from the free count (see Note [B3 Opt Pass Throughput]).
    Map<String, Binder> info = scope;
    List<Binder> params = new ArrayList<>(liftFree.size());
    Map<String, Arg> sub = new LinkedHashMap<>((liftFree.size() * 2) + 1);
    // Closed loops (the common $pureRec shape) mint no fresh parameter,
    // so the two whole-body key censuses are skipped entirely (see Note
    // [Identity-stable call rewrites (w293)]).
    Set<String> taken = new HashSet<>();
    if (!liftFree.isEmpty()) {
      taken.addAll(allKeys(cl.body()));
      taken.addAll(allKeys(l.body()));
      for (Binder a : cl.args()) {
        taken.add(a.id().key());
      }
      taken.add(fKey);
    }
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
    // Pre-sized: one entry per parameter/free variable (see Note [B3 Opt
    // Pass Throughput]).
    List<Arg> selfExtra = new ArrayList<>(params.size());
    for (Binder p : params) {
      selfExtra.add(new VarArg(p.id()));
    }
    newBody = rewriteCalls(newBody, fKey, oldNargs, selfExtra, new HashSet<>());
    if (newBody == null) {
      return null;
    }
    List<Ident> paramIds = new ArrayList<>(params.size());
    for (Binder p : params) {
      paramIds.add(p.id());
    }
    newBody = closeInsertedCaptures(newBody, paramIds);
    List<Arg> entryExtra = new ArrayList<>(liftFree.size());
    for (Ident f : liftFree) {
      entryExtra.add(new VarArg(f));
    }
    Expr newLetBody = rewriteCalls(l.body(), fKey, oldNargs, entryExtra, new HashSet<>());
    if (newLetBody == null) {
      return null;
    }
    newLetBody = closeInsertedCaptures(newLetBody, liftFree);
    List<Binder> newArgs = new ArrayList<>(cl.args().size() + params.size());
    newArgs.addAll(cl.args());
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
   * Note [Forwarder frame flattening]
   * ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
   * A single-binding non-recursive {@code reentrant} local whose body
   * is exactly {@code App(fun, formals-in-order)} is a short-lived
   * forwarding frame: every saturated call {@code App(g, actuals)} in
   * the let body is rewritten to {@code App(fun, actuals)} and the
   * frame bind drops, collapsing the let. This reaches the shapes
   * {@link #tryLift} must refuse -- in particular forwarders capturing
   * another local function, which can never float while that capture
   * stays a local. Fail-closed on every deviation: recursive or
   * join-point frames, a self-forwarder, permuted/duplicated/dropped
   * forwarding arguments, a formal shadowing the callee, any binder
   * inside the body shadowing the callee, any non-saturated or
   * data-position use of the frame (via {@link #allCallsSaturated}),
   * a dead frame, and any call site nested inside a closure (whose
   * {@code free} list the rewrite would have to repair).
   */
  private Expr tryFlattenForwarder(OptCtx ctx, LetE l) {
    if (l.rec() || l.noEscape() || l.binds().size() != 1) {
      return null;
    }
    Bind b = l.binds().get(0);
    if (!(b.rhs() instanceof Closure cl) || cl.args().isEmpty()
        || !"reentrant".equals(cl.update())
        || !(cl.body() instanceof App fwd) || fwd.fun() == null) {
      return null;
    }
    String fKey = b.binder().id().key();
    String funKey = fwd.fun().key();
    if (funKey.equals(fKey) || fwd.args() == null || fwd.args().size() != cl.args().size()) {
      return null;
    }
    Set<String> formalKeys = new HashSet<>((cl.args().size() * 2) + 1);
    for (int i = 0; i < cl.args().size(); i++) {
      String formalKey = cl.args().get(i).id().key();
      if (!formalKeys.add(formalKey)
          || !(fwd.args().get(i) instanceof VarArg forwarded)
          || !forwarded.id().key().equals(formalKey)) {
        return null;
      }
    }
    if (formalKeys.contains(funKey) || allKeys(l.body()).contains(funKey)) {
      return null;
    }
    int nargs = cl.args().size();
    if (!allCallsSaturated(l.body(), fKey, nargs, false)
        || !PeepholeLicmPass.occursFree(l.body(), fKey, new HashSet<>())) {
      return null;
    }
    Expr rewritten = rewriteForwarderCalls(l.body(), fKey, fwd.fun(), nargs,
        new HashSet<>(), false);
    if (rewritten == null) {
      return null;
    }
    ctx.recordRewrite(NAME, "flatten-forwarder");
    return rewritten;
  }

  /**
   * Rewrite saturated {@code App(g, actuals)} to {@code App(fun,
   * actuals)} under the same shadowing discipline as
   * {@link #rewriteCalls}. Returns null on any inconsistency; a call
   * site inside a nested closure ({@code inNested}) refuses, since
   * the inserted callee ident would escape that closure's capture
   * list.
   */
  private Expr rewriteForwarderCalls(Expr e, String fKey, Ident fun, int nargs,
      Set<String> shadowed, boolean inNested) {
    if (e instanceof App a) {
      if (!shadowed.contains(a.fun().key()) && a.fun().key().equals(fKey)) {
        if (inNested || a.args().size() != nargs) {
          return null;
        }
        return new App(fun, a.args());
      }
      return e;
    }
    if (e instanceof CaseE c) {
      Expr scrut = rewriteForwarderCalls(c.scrut(), fKey, fun, nargs, shadowed, inNested);
      if (scrut == null) {
        return null;
      }
      boolean addedCb = scopeAdd(shadowed, c.binder().id().key());
      // Lazy alt list (see Note [Identity-stable call rewrites (w293)]):
      // unchanged cases share the input list and node.
      List<Alt> caseAlts = c.alts();
      List<Alt> alts = null;
      boolean changed = scrut != c.scrut();
      try {
        for (int ai = 0, an = caseAlts.size(); ai < an; ai++) {
          Alt a = caseAlts.get(ai);
          boolean[] addedBinders = new boolean[a.binders().size()];
          for (int i = 0; i < a.binders().size(); i++) {
            addedBinders[i] = scopeAdd(shadowed, a.binders().get(i).id().key());
          }
          Expr rhs;
          try {
            rhs = rewriteForwarderCalls(a.rhs(), fKey, fun, nargs, shadowed, inNested);
          } finally {
            for (int i = a.binders().size() - 1; i >= 0; i--) {
              scopeDrop(shadowed, a.binders().get(i).id().key(), addedBinders[i]);
            }
          }
          if (rhs == null) {
            return null;
          }
          boolean rhsChanged = rhs != a.rhs();
          changed |= rhsChanged;
          if (alts != null) {
            alts.add(rhsChanged ? new Alt(a.c(), a.con(), a.lit(), a.binders(), rhs) : a);
          } else if (rhsChanged) {
            alts = new ArrayList<>(caseAlts.subList(0, ai));
            alts.add(new Alt(a.c(), a.con(), a.lit(), a.binders(), rhs));
          }
        }
      } finally {
        scopeDrop(shadowed, c.binder().id().key(), addedCb);
      }
      if (!changed) {
        return c;
      }
      return new CaseE(scrut, c.binder(), c.altType(),
          alts == null ? c.alts() : List.copyOf(alts));
    }
    if (e instanceof LetE l) {
      boolean[] rhsAdded = l.rec() ? scopePushBinds(shadowed, l.binds()) : null;
      // Lazy bind list (see Note [Identity-stable call rewrites (w293)]).
      List<Bind> srcBinds = l.binds();
      List<Bind> binds = null;
      try {
        for (int bi = 0, bn = srcBinds.size(); bi < bn; bi++) {
          Bind b = srcBinds.get(bi);
          Bind nb = b;
          if (b.rhs() instanceof Closure c) {
            List<Binder> as = c.args();
            boolean[] argAdded = new boolean[as.size()];
            for (int i = 0; i < as.size(); i++) {
              argAdded[i] = scopeAdd(shadowed, as.get(i).id().key());
            }
            Expr body;
            try {
              body = rewriteForwarderCalls(c.body(), fKey, fun, nargs, shadowed, true);
            } finally {
              for (int i = as.size() - 1; i >= 0; i--) {
                scopeDrop(shadowed, as.get(i).id().key(), argAdded[i]);
              }
            }
            if (body == null) {
              return null;
            }
            nb = body == c.body() ? b
                : new Bind(b.binder(), new Closure(c.update(), c.ccs(), c.free(),
                    c.args(), body, c.typeReps(), c.deadEnd()));
          }
          if (binds != null) {
            binds.add(nb);
          } else if (nb != b) {
            binds = new ArrayList<>(srcBinds.subList(0, bi));
            binds.add(nb);
          }
        }
      } finally {
        if (rhsAdded != null) {
          scopePopBinds(shadowed, l.binds(), rhsAdded);
        }
      }
      boolean[] bodyAdded = scopePushBinds(shadowed, l.binds());
      Expr be;
      try {
        be = rewriteForwarderCalls(l.body(), fKey, fun, nargs, shadowed, inNested);
      } finally {
        scopePopBinds(shadowed, l.binds(), bodyAdded);
      }
      if (be == null) {
        return null;
      }
      if (binds == null && be == l.body()) {
        return l;
      }
      return new LetE(l.noEscape(), l.rec(),
          binds == null ? l.binds() : List.copyOf(binds), be);
    }
    if (e instanceof TickE t) {
      Expr body = rewriteForwarderCalls(t.body(), fKey, fun, nargs, shadowed, inNested);
      return body == null ? null : new TickE(t.tick(), body);
    }
    return e;
  }

  /** True for exactly one primitive (non-ref, non-void) rep lane. */
  static boolean isScalarReps(List<ghcjvm.compiler.Jstg.Rep> reps) {
    return reps != null && reps.size() == 1 && !reps.get(0).isRef() && !reps.get(0).isVoid();
  }

  /** True when {@code key}'s visible binder is a scalar capture (see Note [Scalar capture sink]). */
  private boolean isScalarCapture(String key, Map<String, Binder> scope) {
    Binder outer = scope != null && scope.containsKey(key) ? scope.get(key)
        : (topScope == null ? null : topScope.get(key));
    return outer != null && isScalarReps(outer.reps());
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
      // See Note [Depth-counted lift scopes]: one shared shadow set;
      // each level drops exactly the keys it added.
      boolean addedCb = scopeAdd(shadowed, c.binder().id().key());
      try {
        for (Alt a : c.alts()) {
          boolean[] addedBinders = new boolean[a.binders().size()];
          for (int i = 0; i < a.binders().size(); i++) {
            addedBinders[i] = scopeAdd(shadowed, a.binders().get(i).id().key());
          }
          boolean ok = checkCalls(a.rhs(), fKey, nargs, shadowed, groupRec);
          for (int i = a.binders().size() - 1; i >= 0; i--) {
            scopeDrop(shadowed, a.binders().get(i).id().key(), addedBinders[i]);
          }
          if (!ok) {
            return false;
          }
        }
        return true;
      } finally {
        scopeDrop(shadowed, c.binder().id().key(), addedCb);
      }
    }
    if (e instanceof LetE l) {
      // Recursive right-hand sides see the group keys; non-recursive
      // ones see the incoming set — the same split the old copies
      // described, without copying.
      boolean[] rhsAdded = l.rec() ? scopePushBinds(shadowed, l.binds()) : null;
      try {
        for (Bind b : l.binds()) {
          if (b.rhs() instanceof Closure c) {
            // A nested closure may capture fKey (e.g. a join continuation
            // that tail-calls the loop): every use is verified saturated
            // below and the float renames the capture uniformly, so no
            // veto is needed here.
            List<Binder> as = c.args();
            boolean[] argAdded = new boolean[as.size()];
            for (int i = 0; i < as.size(); i++) {
              argAdded[i] = scopeAdd(shadowed, as.get(i).id().key());
            }
            boolean ok;
            try {
              ok = checkCalls(c.body(), fKey, nargs, shadowed, groupRec);
            } finally {
              for (int i = as.size() - 1; i >= 0; i--) {
                scopeDrop(shadowed, as.get(i).id().key(), argAdded[i]);
              }
            }
            if (!ok) {
              return false;
            }
          } else if (b.rhs() instanceof ConRhs cr) {
            if (!checkArgsNoEscape(cr.args(), fKey, shadowed)) {
              return false;
            }
          }
        }
      } finally {
        if (rhsAdded != null) {
          scopePopBinds(shadowed, l.binds(), rhsAdded);
        }
      }
      boolean[] bodyAdded = scopePushBinds(shadowed, l.binds());
      try {
        return checkCalls(l.body(), fKey, nargs, shadowed, groupRec);
      } finally {
        scopePopBinds(shadowed, l.binds(), bodyAdded);
      }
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
      // See Note [Depth-counted lift scopes]: single shared shadow set.
      boolean addedCb = scopeAdd(shadowed, c.binder().id().key());
      // Lazy alt list (see Note [Identity-stable call rewrites (w293)]).
      List<Alt> caseAlts = c.alts();
      List<Alt> alts = null;
      boolean changed = scrut != c.scrut();
      try {
        for (int ai = 0, an = caseAlts.size(); ai < an; ai++) {
          Alt a = caseAlts.get(ai);
          boolean[] addedBinders = new boolean[a.binders().size()];
          for (int i = 0; i < a.binders().size(); i++) {
            addedBinders[i] = scopeAdd(shadowed, a.binders().get(i).id().key());
          }
          Expr rhs;
          try {
            rhs = rewriteCalls(a.rhs(), fKey, nargs, extra, shadowed);
          } finally {
            for (int i = a.binders().size() - 1; i >= 0; i--) {
              scopeDrop(shadowed, a.binders().get(i).id().key(), addedBinders[i]);
            }
          }
          if (rhs == null) {
            return null;
          }
          boolean rhsChanged = rhs != a.rhs();
          changed |= rhsChanged;
          if (alts != null) {
            alts.add(rhsChanged ? new Alt(a.c(), a.con(), a.lit(), a.binders(), rhs) : a);
          } else if (rhsChanged) {
            alts = new ArrayList<>(caseAlts.subList(0, ai));
            alts.add(new Alt(a.c(), a.con(), a.lit(), a.binders(), rhs));
          }
        }
      } finally {
        scopeDrop(shadowed, c.binder().id().key(), addedCb);
      }
      if (!changed) {
        return c;
      }
      return new CaseE(scrut, c.binder(), c.altType(),
          alts == null ? c.alts() : List.copyOf(alts));
    }
    if (e instanceof LetE l) {
      boolean[] rhsAdded = l.rec() ? scopePushBinds(shadowed, l.binds()) : null;
      // Lazy bind list (see Note [Identity-stable call rewrites (w293)]).
      List<Bind> srcBinds = l.binds();
      List<Bind> binds = null;
      try {
        for (int bi = 0, bn = srcBinds.size(); bi < bn; bi++) {
          Bind b = srcBinds.get(bi);
          Bind nb = b;
          if (b.rhs() instanceof Closure c) {
            List<Binder> as = c.args();
            boolean[] argAdded = new boolean[as.size()];
            for (int i = 0; i < as.size(); i++) {
              argAdded[i] = scopeAdd(shadowed, as.get(i).id().key());
            }
            Expr body;
            try {
              body = rewriteCalls(c.body(), fKey, nargs, extra, shadowed);
            } finally {
              for (int i = as.size() - 1; i >= 0; i--) {
                scopeDrop(shadowed, as.get(i).id().key(), argAdded[i]);
              }
            }
            if (body == null) {
              return null;
            }
            nb = body == c.body() ? b
                : new Bind(b.binder(), new Closure(c.update(), c.ccs(), c.free(),
                    c.args(), body, c.typeReps(), c.deadEnd()));
          }
          if (binds != null) {
            binds.add(nb);
          } else if (nb != b) {
            binds = new ArrayList<>(srcBinds.subList(0, bi));
            binds.add(nb);
          }
        }
      } finally {
        if (rhsAdded != null) {
          scopePopBinds(shadowed, l.binds(), rhsAdded);
        }
      }
      boolean[] bodyAdded = scopePushBinds(shadowed, l.binds());
      Expr be;
      try {
        be = rewriteCalls(l.body(), fKey, nargs, extra, shadowed);
      } finally {
        scopePopBinds(shadowed, l.binds(), bodyAdded);
      }
      if (be == null) {
        return null;
      }
      if (binds == null && be == l.body()) {
        return l;
      }
      return new LetE(l.noEscape(), l.rec(),
          binds == null ? l.binds() : List.copyOf(binds), be);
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
    // Pre-sized from the inserted count (see Note [B3 Opt Pass
    // Throughput]).
    Map<String, Ident> need = new LinkedHashMap<>((inserted.size() * 2) + 1);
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
      // Lazy alt list: unchanged cases share the input list (see Note [B3
      // Opt Pass Throughput]).
      List<Alt> caseAlts = c.alts();
      List<Alt> alts = null;
      boolean changed = scrut != c.scrut();
      for (int i = 0, n = caseAlts.size(); i < n; i++) {
        Alt a = caseAlts.get(i);
        Set<String> alt = new HashSet<>(inner);
        for (Binder b : a.binders()) {
          alt.add(b.id().key());
        }
        Expr rhs = closeCaptures(a.rhs(), need, alt);
        boolean rhsChanged = rhs != a.rhs();
        changed |= rhsChanged;
        if (alts != null) {
          alts.add(rhsChanged ? new Alt(a.c(), a.con(), a.lit(), a.binders(), rhs) : a);
        } else if (rhsChanged) {
          alts = new ArrayList<>(caseAlts.subList(0, i));
          alts.add(new Alt(a.c(), a.con(), a.lit(), a.binders(), rhs));
        }
      }
      if (!changed) {
        return c;
      }
      return new CaseE(scrut, c.binder(), c.altType(),
          alts == null ? c.alts() : List.copyOf(alts));
    }
    if (e instanceof LetE l) {
      Set<String> rhsScope = new HashSet<>(bound);
      if (l.rec()) {
        for (Bind b : l.binds()) {
          rhsScope.add(b.binder().id().key());
        }
      }
      // Lazy bind/free lists (see Note [Identity-stable call rewrites
      // (w293)]): a closure whose body and free list both keep their
      // contents shares the input bind (and list) instead of a copy.
      List<Bind> srcBinds = l.binds();
      List<Bind> binds = null;
      boolean changed = false;
      for (int bi = 0, bn = srcBinds.size(); bi < bn; bi++) {
        Bind b = srcBinds.get(bi);
        Bind nb = b;
        if (b.rhs() instanceof Closure c) {
          Set<String> inner = new HashSet<>(rhsScope);
          for (Binder a : c.args()) {
            inner.add(a.id().key());
          }
          Expr body = closeCaptures(c.body(), need, inner);
          Set<String> has = new HashSet<>((c.free().size() * 2) + 1);
          for (Ident f : c.free()) {
            has.add(f.key());
          }
          // B3: one free-key sweep per closure body replaces one occursFree
          // scan (plus a bound-set copy) per inserted capture; the
          // membership tests below match occursFree exactly.
          // See Note [Single-pass free keys] in PeepholeLicmPass.
          Set<String> occurring = sweepFreeKeys(body, inner);
          List<Ident> free = null;
          for (Map.Entry<String, Ident> ne : need.entrySet()) {
            if (!inner.contains(ne.getKey()) && !has.contains(ne.getKey())
                && occurring.contains(ne.getKey())) {
              if (free == null) {
                free = new ArrayList<>(c.free());
              }
              free.add(ne.getValue());
              has.add(ne.getKey());
            }
          }
          if (body != c.body() || free != null) {
            changed = true;
            nb = new Bind(b.binder(), new Closure(c.update(), c.ccs(),
                free == null ? c.free() : List.copyOf(free),
                c.args(), body, c.typeReps(), c.deadEnd()));
          }
        }
        if (binds != null) {
          binds.add(nb);
        } else if (nb != b) {
          binds = new ArrayList<>(srcBinds.subList(0, bi));
          binds.add(nb);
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
      return new LetE(l.noEscape(), l.rec(),
          binds == null ? l.binds() : List.copyOf(binds), be);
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
