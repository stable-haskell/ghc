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
import ghcjvm.compiler.Jstg.OpE;
import ghcjvm.compiler.Jstg.TickE;
import ghcjvm.compiler.Jstg.TyConEntry;
import ghcjvm.compiler.Jstg.VarArg;
import ghcjvm.rts.Json;
import java.util.ArrayList;
import java.util.HashMap;
import java.util.HashSet;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;
import java.util.Set;

/**
 * Wave 41 (iso-w41-06): demand-driven producer cloning
 * ({@code "demand-producer-clone"}).
 *
 * <p>JVM counterpart of the {@code MstgOptGeneral.demandProducerClone}
 * analysis (commit {@code c206f6b28}): for top-level functions whose
 * callers immediately scrutinize the returned single-constructor value
 * ({@code case f(args) of Con ... -> ...}), the pass emits bounded
 * per-producer clone siblings and retargets the demanding call sites:
 *
 * <ul>
 *   <li>{@code f$cpr}: outer-box-unboxing sibling (body-identical to
 *       {@code f}), used at demanding sites whose single data alternative
 *       binds no fields.</li>
 *   <li>{@code f$strictFields}: field-strict sibling (body-identical to
 *       {@code f}), used at demanding sites whose single data alternative
 *       binds at least one field.</li>
 * </ul>
 *
 * <p>Siblings are body-identical copies, so evaluation semantics are
 * preserved exactly by construction; the distinct identities give the
 * backend stable clone targets for unboxing/strictness lowering without
 * perturbing the original entry points (other callers keep calling
 * {@code f}). Clone kinds are selected purely by caller demand shape —
 * zero benchmark-name or symbol special-casing.
 *
 * <p>Bounds and fail-closed rules:
 * <ul>
 *   <li>At most {@value #MAX_CLONES_PER_FUNCTION} clones per function
 *       (one {@code $cpr}, one {@code $strictFields}); a module-wide cap
 *       keeps pathological inputs bounded. Re-running the pass is a
 *       no-op: clones are recognized by their own suffixes and demanding
 *       sites already target them.</li>
 *   <li>Only top-level, non-recursive, saturated-call producers whose body
 *       is a constructor application over a known single-constructor
 *       tycon are eligible. Polymorphic bodies (returning a formal or an
 *       unknown call), unknown/external callees, recursive or mutually
 *       recursive groups, and cyclic flows are never rewritten.</li>
 *   <li>Clones are inserted into the producer's own top-level group, so
 *       {@link JstgVerify} free-variable and scope invariants hold without
 *       touching any binder lists.</li>
 * </ul>
 *
 * <p>Opt-in behind {@code -Dghcjvm.codegen.demandProducerCloning=true}
 * (default {@code false}); when disabled {@link #apply} returns the input
 * document identically, so the default pipeline stays byte-identical.
 *
 * <p>Note [Tick-wrapped demanding scrutinees]
 * A demanding scrutinee may carry cost-centre or profiling ticks:
 * {@code case tick[h] (f args) of Con ... -> ...}. Ticks are strictness-
 * and evaluation-neutral annotations, so demand collection unwraps them
 * to find the underlying saturated producer call, and retargeting
 * rebuilds the identical tick spine around the clone call. Matching or
 * rewriting the tick itself would perturb tick scopes; dropping it
 * would lose profiling attribution. Both phases therefore treat only
 * the wrapped {@code App} as the demand/retarget subject.
 *
 * <p>Note [Wrapper producers]
 * A producer may be a small wrapper over another eligible producer:
 * {@code f x1..xn = h y1..ym} with the call to {@code h} saturated.
 * The wrapper's result is {@code h}'s single-constructor result, so a
 * caller scrutinizing {@code f}'s result demands exactly what it would
 * demand of {@code h}; a body-identical wrapper clone preserves
 * semantics exactly like any other clone. Eligibility requires the
 * wrappee to be independently eligible at the wrapped arity (a
 * single-constructor constructor body, saturated, non-recursive,
 * non-dead-end, non-jumped-to), the wrapper to be non-self-recursive
 * and free of same-group siblings other than the wrappee, and the
 * wrappee's body to never name the wrapper. Any longer cycle back into
 * the wrapper must start with a wrappee-body sibling mention, which the
 * wrappee's own group check already vetoes (its body is a constructor
 * application over atomic arguments); residual cross-group cycles can
 * only ever cost a bounded useless clone, never soundness, exactly like
 * the constructor path's own group checks. Clone identities stay
 * per-producer, so wrapper and wrappee clones never collide.
 *
 * <p>Note [Default-arm demand]
 * A case with one data alternative beside a {@code default} alternative
 * scrutinizes the same single-constructor value as the lone-data
 * alternative shape: the default arm is dead on a single-constructor
 * tycon and binds nothing the clone decision could observe. Demand
 * classification (outer-box vs field-strict) follows the data
 * alternative's binders exactly as before.
 */
public final class DemandProducerCloningPass implements JstgPass {
  /** Stable pass name for specs, stats, and lint attribution. */
  public static final String NAME = "demand-producer-clone";

  /** System property gating this pass; default {@code false}. */
  public static final String PROPERTY = "ghcjvm.codegen.demandProducerCloning";

  /** Rule name for one emitted clone sibling. */
  public static final String PRODUCER_CLONED = "producer-cloned";

  /** Rule name for one call site retargeted at a clone. */
  public static final String CALLSITE_RETARGETED = "callsite-retargeted";

  /** Suffix of the outer-box-unboxing sibling. */
  static final String CPR_SUFFIX = "$cpr";

  /** Suffix of the field-strict sibling. */
  static final String STRICT_FIELDS_SUFFIX = "$strictFields";

  /** Maximum clone siblings emitted per producer function. */
  static final int MAX_CLONES_PER_FUNCTION = 2;

  /** Module-wide clone cap (fail closed past this many new binds). */
  private static final int MAX_CLONES_PER_MODULE = 4096;

  /** True when the opt-in system property is set. */
  public static boolean isEnabled() {
    return Boolean.parseBoolean(System.getProperty(PROPERTY, "false"));
  }

  @Override
  public String name() {
    return NAME;
  }

  @Override
  public Doc apply(OptCtx ctx, Doc doc) {
    if (!isEnabled()) {
      return doc;
    }
    Planner planner = new Planner(doc);
    Map<String, Demand> demands = planner.collectDemands();
    if (demands.isEmpty()) {
      return doc;
    }
    // Phase 1: emit every clone sibling (deterministic document order)
    // and record the producer -> clone identities.
    Map<String, Ident> cloneIdents = new HashMap<>();
    Map<String, String> retarget = new HashMap<>();
    List<Item> items = new ArrayList<>(doc.bindings().size());
    boolean changed = false;
    int clonesEmitted = 0;
    for (Item item : doc.bindings()) {
      if (!(item instanceof BindGroup g)) {
        items.add(item);
        continue;
      }
      List<Bind> binds = new ArrayList<>(g.binds());
      for (int i = 0; i < binds.size() && clonesEmitted < MAX_CLONES_PER_MODULE; i++) {
        Bind b = binds.get(i);
        Demand d = demands.get(b.binder().id().key());
        if (d == null) {
          continue;
        }
        List<Bind> clones = new ArrayList<>(MAX_CLONES_PER_FUNCTION);
        if (d.needsCpr()) {
          Bind clone = cloneOf(b, CPR_SUFFIX);
          clones.add(clone);
          cloneIdents.put(clone.binder().id().key(), clone.binder().id());
          retarget.put(b.binder().id().key() + "\0false", clone.binder().id().key());
          clonesEmitted++;
          ctx.recordMatch(NAME, PRODUCER_CLONED);
          ctx.recordRewrite(NAME, PRODUCER_CLONED);
        }
        if (d.needsStrictFields() && clonesEmitted < MAX_CLONES_PER_MODULE) {
          Bind clone = cloneOf(b, STRICT_FIELDS_SUFFIX);
          clones.add(clone);
          cloneIdents.put(clone.binder().id().key(), clone.binder().id());
          retarget.put(b.binder().id().key() + "\0true", clone.binder().id().key());
          clonesEmitted++;
          ctx.recordMatch(NAME, PRODUCER_CLONED);
          ctx.recordRewrite(NAME, PRODUCER_CLONED);
        }
        if (!clones.isEmpty()) {
          binds.addAll(i + 1, clones);
          i += clones.size();
          changed = true;
        }
      }
      items.add(binds.size() != g.binds().size()
          ? new BindGroup(g.rec(), List.copyOf(binds)) : item);
    }
    if (!changed) {
      return doc;
    }
    // Phase 2: retarget demanding scrutinee calls at the emitted clones.
    // The complete clone map is known, so group order cannot matter.
    Retargeter rt = new Retargeter(ctx, cloneIdents, retarget, planner.producerArity());
    List<Item> out = new ArrayList<>(items.size());
    for (Item item : items) {
      if (!(item instanceof BindGroup g)) {
        out.add(item);
        continue;
      }
      List<Bind> binds = new ArrayList<>(g.binds().size());
      boolean groupChanged = false;
      for (Bind b : g.binds()) {
        Bind nb = rt.rewriteBind(b);
        binds.add(nb);
        groupChanged |= nb != b;
      }
      out.add(groupChanged ? new BindGroup(g.rec(), List.copyOf(binds)) : item);
    }
    return new Doc(doc.unit(), doc.module(), doc.requires(), List.copyOf(out),
        doc.constructors(), doc.tycons(), doc.externals(), doc.iface());
  }

  /**
   * Demand record for one eligible producer: which clone kinds its
   * immediate scrutinizers require.
   */
  private static final class Demand {
    private boolean cpr;
    private boolean strictFields;

    boolean needsCpr() {
      return cpr;
    }

    boolean needsStrictFields() {
      return strictFields;
    }
  }

  /** Eligibility analysis plus demand collection over the whole module. */
  private static final class Planner {
    private final Doc doc;
    private final Map<String, Bind> topBinds = new LinkedHashMap<>();
    private final Map<String, Set<String>> groupKeys = new HashMap<>();
    private final Map<String, Integer> producerArity = new HashMap<>();

    Planner(Doc doc) {
      this.doc = doc;
      for (Item item : doc.bindings()) {
        if (item instanceof BindGroup g) {
          Set<String> keys = new HashSet<>();
          for (Bind b : g.binds()) {
            topBinds.put(b.binder().id().key(), b);
            keys.add(b.binder().id().key());
          }
          for (String k : keys) {
            groupKeys.put(k, keys);
          }
        }
      }
    }

    Map<String, Integer> producerArity() {
      return producerArity;
    }

    /**
     * Map eligible-producer key to its demand, in deterministic document
     * order. Producers without an eligible shape are dropped.
     */
    Map<String, Demand> collectDemands() {
      Map<String, Demand> demands = new LinkedHashMap<>();
      Scope scope = new Scope();
      for (Item item : doc.bindings()) {
        if (item instanceof BindGroup g) {
          for (Bind b : g.binds()) {
            if (b.rhs() instanceof Closure c) {
              // See Note [Clone retarget shadowing]: a top-level formal
              // reusing a producer key shadows it for the whole body.
              int mark = scope.mark();
              for (Binder a : c.args()) {
                if (a != null && a.id() != null) {
                  scope.push(a.id().key());
                }
              }
              collectFromExpr(c.body(), demands, scope);
              scope.restore(mark);
            }
          }
        }
      }
      demands.keySet().retainAll(producerArity.keySet());
      return demands;
    }

    private void collectFromExpr(Expr e, Map<String, Demand> demands, Scope scope) {
      if (e instanceof CaseE c) {
        collectFromExpr(c.scrut(), demands, scope);
        // See Note [Tick-wrapped demanding scrutinees].
        App s = demandingApp(c.scrut());
        // See Note [Clone retarget shadowing]: a shadowed reference names
        // the shadowing local, never the top-level producer.
        if (s != null && s.fun() != null && !scope.contains(s.fun().key())) {
          noteDemand(s, c, demands);
        }
        int mark = scope.mark();
        if (c.binder() != null && c.binder().id() != null) {
          scope.push(c.binder().id().key());
        }
        for (Alt a : c.alts()) {
          int alt = scope.mark();
          if (a.binders() != null) {
            for (Binder bd : a.binders()) {
              if (bd != null && bd.id() != null) {
                scope.push(bd.id().key());
              }
            }
          }
          collectFromExpr(a.rhs(), demands, scope);
          scope.restore(alt);
        }
        scope.restore(mark);
        return;
      }
      if (e instanceof LetE l) {
        // See Note [Clone retarget shadowing]: group keys shadow up front.
        int mark = scope.mark();
        for (Bind b : l.binds()) {
          if (b.binder() != null && b.binder().id() != null) {
            scope.push(b.binder().id().key());
          }
        }
        for (Bind b : l.binds()) {
          if (b.rhs() instanceof Closure c) {
            int body = scope.mark();
            for (Binder a : c.args()) {
              if (a != null && a.id() != null) {
                scope.push(a.id().key());
              }
            }
            collectFromExpr(c.body(), demands, scope);
            scope.restore(body);
          }
        }
        collectFromExpr(l.body(), demands, scope);
        scope.restore(mark);
        return;
      }
      if (e instanceof TickE t) {
        collectFromExpr(t.body(), demands, scope);
      }
    }

    /**
     * Record demand when a saturated call to an eligible producer is the
     * immediate scrutinee of a single-data-alternative case (the caller
     * immediately unboxes the returned single-constructor result).
     */
    private void noteDemand(App s, CaseE c, Map<String, Demand> demands) {
      String key = s.fun().key();
      int arity = s.args() == null ? 0 : s.args().size();
      if (!isEligibleProducer(key, arity)) {
        return;
      }
      // See Note [Default-arm demand].
      Alt alt = demandingDataAlt(c);
      if (alt == null) {
        return;
      }
      Demand d = demands.computeIfAbsent(key, k -> new Demand());
      if (alt.binders() == null || alt.binders().isEmpty()) {
        d.cpr = true;
      } else {
        d.strictFields = true;
      }
    }

    /**
     * The scrutinized data alternative of a demanding case: either the
     * lone alternative, or the single data alternative beside a dead
     * {@code default} arm. See Note [Default-arm demand]. Returns null
     * for any other alternative shape. Shared by demand collection and
     * call-site retargeting (qualified as {@code Planner.demandingDataAlt}).
     */
    private static Alt demandingDataAlt(CaseE c) {
      if (c.alts() == null) {
        return null;
      }
      if (c.alts().size() == 1) {
        Alt only = c.alts().get(0);
        return ("data".equals(only.c()) && only.con() != null) ? only : null;
      }
      if (c.alts().size() == 2) {
        Alt data = null;
        boolean sawDefault = false;
        for (Alt a : c.alts()) {
          if ("data".equals(a.c()) && a.con() != null) {
            if (data != null) {
              return null;
            }
            data = a;
          } else if ("default".equals(a.c())) {
            if (sawDefault) {
              return null;
            }
            sawDefault = true;
          } else {
            return null;
          }
        }
        return (data != null && sawDefault) ? data : null;
      }
      return null;
    }

    private boolean isEligibleProducer(String key, int callArity) {
      Integer known = producerArity.get(key);
      if (known != null) {
        // Demand is per saturated call; partial applications stay put.
        return known == callArity;
      }
      Bind b = topBinds.get(key);
      if (b == null || !(b.rhs() instanceof Closure c)) {
        return false;
      }
      if (isCloneKey(b.binder().id())) {
        return false;
      }
      if (c.args().isEmpty() || c.deadEnd() || "jumped-to".equals(c.update())) {
        return false;
      }
      if (c.args().size() != callArity) {
        return false;
      }
      Expr body = c.body();
      while (body instanceof TickE t) {
        body = t.body();
      }
      if (body instanceof ConE ce && ce.con() != null) {
        if (!isSingleConstructor(ce.con())) {
          return false;
        }
        if (mentionsKey(body, key) || mentionsGroup(body, key)) {
          // Recursive or mutually-recursive producer: never clone.
          return false;
        }
        producerArity.put(key, c.args().size());
        return true;
      }
      // See Note [Wrapper producers].
      if (body instanceof App wa && wa.fun() != null) {
        return isWrapperProducer(key, c, wa);
      }
      return false;
    }

    /**
     * Wrapper-producer eligibility for {@code f x1..xn = h y1..ym} with a
     * saturated call to the wrappee. See Note [Wrapper producers]. The
     * wrappee must independently satisfy the constructor-body discipline
     * at the wrapped arity (single level only: deeper chains re-enter
     * through their own demand sites), and neither side may call back
     * into the other.
     */
    private boolean isWrapperProducer(String key, Closure c, App wa) {
      String hKey = wa.fun().key();
      if (hKey.equals(key) || isCloneKey(wa.fun())) {
        return false;
      }
      Bind hb = topBinds.get(hKey);
      if (hb == null || !(hb.rhs() instanceof Closure hc)) {
        return false;
      }
      if (isCloneKey(hb.binder().id())) {
        return false;
      }
      if (hc.args().isEmpty() || hc.deadEnd() || "jumped-to".equals(hc.update())) {
        return false;
      }
      int wrapped = wa.args() == null ? 0 : wa.args().size();
      if (wrapped != hc.args().size()) {
        return false;
      }
      Expr hBody = hc.body();
      while (hBody instanceof TickE t) {
        hBody = t.body();
      }
      if (!(hBody instanceof ConE hce) || hce.con() == null) {
        return false;
      }
      if (!isSingleConstructor(hce.con())) {
        return false;
      }
      if (mentionsKey(hBody, hKey) || mentionsGroup(hBody, hKey)) {
        return false;
      }
      // Acyclic: the wrappee must never call back into the wrapper, and
      // the wrapper itself must not be (mutually) recursive. The wrappee
      // is exempt from the wrapper's sibling check: any cycle back into
      // the wrapper must start with a wrappee-body sibling mention, which
      // the wrappee's own group check above already vetoes (its body is
      // a constructor application over atomic arguments).
      if (mentionsAny(hBody, Set.of(key), new HashSet<>())) {
        return false;
      }
      if (mentionsKey(c.body(), key) || mentionsGroupExcept(c.body(), key, hKey)) {
        return false;
      }
      producerArity.put(key, c.args().size());
      return true;
    }

    /**
     * True when the body references any same-group sibling of {@code key}
     * other than {@code except} (the proven-acyclic wrappee). See Note
     * [Wrapper producers].
     */
    private boolean mentionsGroupExcept(Expr body, String key, String except) {
      Set<String> group = groupKeys.getOrDefault(key, Set.of());
      if (group.size() <= 1) {
        return false;
      }
      Set<String> siblings = new HashSet<>(group);
      siblings.remove(key);
      siblings.remove(except);
      return mentionsAny(body, siblings, new HashSet<>());
    }

    private boolean isSingleConstructor(Ident con) {
      if (doc.constructors() == null || doc.tycons() == null) {
        return false;
      }
      Constructor desc = doc.constructors().get(con.key());
      if (desc == null || desc.tycon() == null) {
        return false;
      }
      TyConEntry tycon = doc.tycons().get(desc.tycon().key());
      return tycon != null && tycon.constructors() != null
          && tycon.constructors().size() == 1;
    }

    /** True when the body references the producer itself (direct recursion). */
    private boolean mentionsKey(Expr body, String key) {
      return mentionsAny(body, Set.of(key), new HashSet<>());
    }

    /** True when the body references any same-group sibling (mutual recursion). */
    private boolean mentionsGroup(Expr body, String key) {
      Set<String> group = groupKeys.getOrDefault(key, Set.of());
      if (group.size() <= 1) {
        return false;
      }
      Set<String> siblings = new HashSet<>(group);
      siblings.remove(key);
      return mentionsAny(body, siblings, new HashSet<>());
    }

    private boolean mentionsAny(Expr e, Set<String> keys, Set<String> seen) {
      if (e instanceof App a) {
        if (a.fun() != null && keys.contains(a.fun().key())) {
          return true;
        }
        if (a.args() != null) {
          for (Arg arg : a.args()) {
            if (arg instanceof VarArg v && keys.contains(v.id().key())) {
              return true;
            }
          }
        }
        return false;
      }
      if (e instanceof ConE ce) {
        return argsMention(ce.args(), keys);
      }
      if (e instanceof OpE op) {
        return argsMention(op.args(), keys);
      }
      if (e instanceof CaseE c) {
        if (mentionsAny(c.scrut(), keys, seen)) {
          return true;
        }
        for (Alt a : c.alts()) {
          if (mentionsAny(a.rhs(), keys, seen)) {
            return true;
          }
        }
        return false;
      }
      if (e instanceof LetE l) {
        for (Bind b : l.binds()) {
          if (b.rhs() instanceof Closure c) {
            if (mentionsAny(c.body(), keys, seen)) {
              return true;
            }
          } else if (b.rhs() instanceof ConRhs cr) {
            if (argsMention(cr.args(), keys)) {
              return true;
            }
          }
        }
        return mentionsAny(l.body(), keys, seen);
      }
      if (e instanceof TickE t) {
        return mentionsAny(t.body(), keys, seen);
      }
      return false;
    }

    private boolean argsMention(List<Arg> args, Set<String> keys) {
      if (args == null) {
        return false;
      }
      for (Arg arg : args) {
        if (arg instanceof VarArg v && keys.contains(v.id().key())) {
          return true;
        }
      }
      return false;
    }
  }

  /**
   * Unwrap tick annotations to the demanding producer call, if any.
   * See Note [Tick-wrapped demanding scrutinees]: returns the
   * underlying {@code App} when the scrutinee is a saturated call with
   * only {@code TickE} wrappers between the {@code case} and the call,
   * and {@code null} otherwise.
   */
  private static App demandingApp(Expr scrut) {
    Expr cur = scrut;
    while (cur instanceof TickE t) {
      cur = t.body();
    }
    return cur instanceof App s ? s : null;
  }

  /**
   * Rebuild a scrutinee with its demanding call retargeted at a clone.
   * See Note [Tick-wrapped demanding scrutinees]: the tick spine is
   * rebuilt identically around the clone call; ticks are never matched
   * or dropped. Returns the original scrutinee when it does not wrap
   * {@code oldApp}.
   */
  private static Expr retargetScrutinee(Expr scrut, App oldApp, Ident cloneId) {
    if (scrut == oldApp) {
      return new App(cloneId, oldApp.args());
    }
    if (scrut instanceof TickE t) {
      Expr inner = retargetScrutinee(t.body(), oldApp, cloneId);
      return inner == t.body() ? t : new TickE(t.tick(), inner);
    }
    return scrut;
  }

  /**
   * True for our own clone sibling identities (never re-clone, keeps
   * idempotence). The check is on the binder name: clone keys are fresh
   * canonical JSON renders (see {@link #cloneIdent}), so a key-suffix
   * test would never match.
   */
  private static boolean isCloneKey(Ident id) {
    return id != null && id.name() != null
        && (id.name().endsWith(CPR_SUFFIX) || id.name().endsWith(STRICT_FIELDS_SUFFIX));
  }

  /**
   * Build the clone identity: the producer name with the clone suffix,
   * re-rendered as a canonical identity key. Appending to the rendered
   * key would break its JSON shape (which {@code Codegen} parses for the
   * link manifest), so the key is rendered fresh from the same fields.
   */
  private static Ident cloneIdent(Ident id, String suffix) {
    Map<String, Object> m = new LinkedHashMap<>();
    m.put("entity", id.entity());
    if (id.module() != null) {
      m.put("module", id.module());
    }
    m.put("name", id.name() + suffix);
    m.put("ns", id.ns());
    m.put("unit", id.unit());
    return new Ident(Json.render(m), id.entity(), id.unit(), id.module(),
        id.ns(), id.name() + suffix, id.parent(), id.ord());
  }

  /**
   * Build one clone sibling: a body-identical copy under a fresh
   * {@code $cpr} / {@code $strictFields} identity. The copy keeps the
   * original representations and closure metadata, so semantics and
   * {@link JstgVerify} facts carry over unchanged.
   */
  private static Bind cloneOf(Bind orig, String suffix) {
    Closure c = (Closure) orig.rhs();
    Ident cloneId = cloneIdent(orig.binder().id(), suffix);
    Binder cloneBinder = new Binder(cloneId, orig.binder().reps(), false);
    Closure cloneClosure = new Closure(c.update(), c.ccs(), c.free(), c.args(),
        c.body(), c.typeReps(), c.deadEnd());
    return new Bind(cloneBinder, cloneClosure);
  }

  /*
   * Note [Clone retarget shadowing]
   * ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
   * Demand collection ({@link Planner}) and call-site retargeting
   * ({@link Retargeter}) resolve producer references by bare binder key,
   * but binder keys are reused by nested scopes: a case binder, an
   * alternative binder, a {@code let} binding, or a closure formal
   * (including the enclosing top-level closure's own formals) may reuse a
   * producer's top-level key, and such shadowing is verifier-legal. A
   * demanding scrutinee under a shadowing binder calls the shadowing
   * local, never the top-level producer: recording demand for it would
   * emit a clone for the wrong call shape, and retargeting it would point
   * a local call at a top-level clone (a miscompile). Both phases
   * therefore thread one lexical {@link Scope}: case binders scope their
   * alternatives only (the scrutinee is rewritten under the outer scope),
   * alternative binders scope their arm, {@code let} group keys shadow up
   * front (conservative for non-recursive right-hand sides, which cannot
   * see later siblings, so a same-keyed reference there names the outer
   * binding and a legitimate demand is merely missed), closure formals
   * scope their bodies, and ticks are transparent. Suppression is
   * suppression-only -- it can skip an optimization, never misfire -- so
   * documents without shadowing take exactly the same decisions as
   * before. Keyed only on binder keys and expression shapes: no benchmark,
   * module, symbol, literal, or constant is recognized anywhere.
   */
  /**
   * Lexical shadowing scope threaded through demand collection and
   * retargeting. See Note [Clone retarget shadowing]. Counts (not a set)
   * so nested shadows of one key restore exactly.
   */
  private static final class Scope {
    private final Map<String, Integer> counts = new HashMap<>();
    private final List<String> pushed = new ArrayList<>();

    int mark() {
      return pushed.size();
    }

    void push(String key) {
      pushed.add(key);
      counts.merge(key, 1, Integer::sum);
    }

    void restore(int mark) {
      while (pushed.size() > mark) {
        String key = pushed.remove(pushed.size() - 1);
        int left = counts.get(key) - 1;
        if (left <= 0) {
          counts.remove(key);
        } else {
          counts.put(key, left);
        }
      }
    }

    boolean contains(String key) {
      return counts.getOrDefault(key, 0) > 0;
    }
  }

  /** Retarget demanding scrutinee calls at the already-emitted clones. */
  private static final class Retargeter {
    private final OptCtx ctx;
    private final Map<String, Ident> cloneIdents;
    private final Map<String, String> retarget;
    private final Map<String, Integer> producerArity;

    Retargeter(OptCtx ctx, Map<String, Ident> cloneIdents,
        Map<String, String> retarget, Map<String, Integer> producerArity) {
      this.ctx = ctx;
      this.cloneIdents = cloneIdents;
      this.retarget = retarget;
      this.producerArity = producerArity;
    }

    Bind rewriteBind(Bind b) {
      if (b.rhs() instanceof Closure c) {
        // See Note [Clone retarget shadowing]: closure formals shadow
        // producer keys for the whole body. The bind's own key stays
        // visible: eligible producers never self-mention, and clones share
        // those bodies, so the own key can never shadow a retarget here.
        Scope scope = new Scope();
        for (Binder a : c.args()) {
          if (a != null && a.id() != null) {
            scope.push(a.id().key());
          }
        }
        Expr body = rewriteExpr(c.body(), scope);
        if (body != c.body()) {
          return new Bind(b.binder(), new Closure(c.update(), c.ccs(), c.free(),
              c.args(), body, c.typeReps(), c.deadEnd()));
        }
      }
      return b;
    }

    /**
     * Rewrite a nested binding with the group's names already shadowed.
     * See Note [Clone retarget shadowing].
     */
    private Bind rewriteNestedBind(Bind b, Scope scope) {
      if (b.rhs() instanceof Closure c) {
        int mark = scope.mark();
        for (Binder a : c.args()) {
          if (a != null && a.id() != null) {
            scope.push(a.id().key());
          }
        }
        Expr body = rewriteExpr(c.body(), scope);
        scope.restore(mark);
        if (body != c.body()) {
          return new Bind(b.binder(), new Closure(c.update(), c.ccs(), c.free(),
              c.args(), body, c.typeReps(), c.deadEnd()));
        }
      }
      return b;
    }

    private Expr rewriteExpr(Expr e, Scope scope) {
      if (e instanceof CaseE c) {
        Expr scrut = rewriteExpr(c.scrut(), scope);
        // See Note [Clone retarget shadowing]: the shadow state for the
        // scrutinee is the outer scope -- the case binder scopes the
        // alternatives only, never the scrutinee it binds over.
        App outer = demandingApp(scrut);
        boolean scrutineeShadowed = outer == null || outer.fun() == null
            || scope.contains(outer.fun().key());
        int mark = scope.mark();
        if (c.binder() != null && c.binder().id() != null) {
          scope.push(c.binder().id().key());
        }
        List<Alt> alts = new ArrayList<>(c.alts().size());
        boolean changed = scrut != c.scrut();
        for (Alt a : c.alts()) {
          int alt = scope.mark();
          if (a.binders() != null) {
            for (Binder bd : a.binders()) {
              if (bd != null && bd.id() != null) {
                scope.push(bd.id().key());
              }
            }
          }
          Expr rhs = rewriteExpr(a.rhs(), scope);
          scope.restore(alt);
          changed |= rhs != a.rhs();
          alts.add(rhs == a.rhs() ? a
              : new Alt(a.c(), a.con(), a.lit(), a.binders(), rhs));
        }
        // See Note [Tick-wrapped demanding scrutinees].
        App s = demandingApp(scrut);
        // See Note [Clone retarget shadowing]: a shadowed scrutinee calls
        // the shadowing local, never the top-level producer. The shadow
        // state was captured above under the outer scope.
        // See Notes [Clone retarget shadowing], [Tick-wrapped demanding
        // scrutinees], and [Default-arm demand].
        if (!scrutineeShadowed && s != null && s.fun() != null
            && producerArity.containsKey(s.fun().key())) {
          Alt alt = Planner.demandingDataAlt(c);
          if (alt != null
              && s.args() != null && s.args().size() == producerArity.get(s.fun().key())) {
            boolean fieldDemand = alt.binders() != null && !alt.binders().isEmpty();
            String cloneKey = retarget.get(s.fun().key() + "\0" + fieldDemand);
            Ident cloneId = cloneKey == null ? null : cloneIdents.get(cloneKey);
            if (cloneId != null) {
              ctx.recordMatch(NAME, CALLSITE_RETARGETED);
              ctx.recordRewrite(NAME, CALLSITE_RETARGETED);
              scrut = retargetScrutinee(scrut, s, cloneId);
              changed = true;
            }
          }
        }
        scope.restore(mark);
        return changed ? new CaseE(scrut, c.binder(), c.altType(), List.copyOf(alts)) : c;
      }
      if (e instanceof LetE l) {
        // See Note [Clone retarget shadowing]: group keys shadow up front
        // (conservative for non-recursive right-hand sides, which can only
        // suppress a retarget, never misfire).
        int mark = scope.mark();
        for (Bind b : l.binds()) {
          if (b.binder() != null && b.binder().id() != null) {
            scope.push(b.binder().id().key());
          }
        }
        List<Bind> binds = new ArrayList<>(l.binds().size());
        boolean changed = false;
        for (Bind b : l.binds()) {
          Bind nb = rewriteNestedBind(b, scope);
          binds.add(nb);
          changed |= nb != b;
        }
        Expr body = rewriteExpr(l.body(), scope);
        changed |= body != l.body();
        scope.restore(mark);
        return changed ? new LetE(l.noEscape(), l.rec(), List.copyOf(binds), body) : l;
      }
      if (e instanceof TickE t) {
        Expr body = rewriteExpr(t.body(), scope);
        return body == t.body() ? t : new TickE(t.tick(), body);
      }
      return e;
    }
  }
}
