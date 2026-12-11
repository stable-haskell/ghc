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
import java.util.IdentityHashMap;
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
 *       is a constructor application over a known tycon are eligible;
 *       single-constructor results take the 1-level demand shapes, and
 *       multi-constructor results only the two-level field-scrutiny shape
 *       (See Note [Two-level strict field scrutiny]). Polymorphic bodies
 *       (returning a formal or an unknown call), unknown/external callees,
 *       recursive or mutually recursive groups, and cyclic flows are
 *       never rewritten.</li>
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
 *
 * <p>Note [Single-use let-variable scrutinee look-through]
 * A demanding case frequently scrutinizes a single-use let variable
 * whose thunk body is the producer call itself:
 * {@code let r = f x in case r of Con ... -> ...}. The direct
 * scrutinee shape sees only the variable entry {@code App(r, [])} and
 * recorded no demand. Look-through recognizes exactly that shape,
 * fail-closed: the let is non-recursive, the variable is bound once
 * in its group, its right-hand side is a 0-argument closure whose
 * body past ticks is a call node, the variable has exactly one
 * shadow-aware use in the group (counted over the let body and the
 * sibling right-hand sides), the producer key is neither a group key
 * nor shadowed at the let, and no intervening binder rebinds the
 * variable key (See Note [Clone retarget shadowing]). Demand kind is
 * classified by the very same {@code demandingDataAlt} /
 * two-level rules as a direct call. Retargeting swaps only the callee
 * identity inside the thunk body -- the precise {@code App} node the
 * planner recorded, rebuild under its tick spine -- so the call is
 * still entered exactly when the single scrutinee use demands it:
 * no evaluation moves, exception order is unchanged, and no binder is
 * added, dropped, or substituted, so {@link JstgVerify} scoping is
 * untouched. A multi-use, recursive, capturing, or shadowed variable
 * records nothing, exactly like an ineligible direct call.
 *
 * <p>Note [B3 Opt Pass Throughput]
 * ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
 * Throughput-only shapes: the clone/retarget maps are pre-sized from
 * the demand count, the phase-2 sweep and retarget walker lists are lazy
 * prefix-copies (unchanged groups and nodes share the input lists), and
 * each call site probes the producer-arity map once. Every rewrite
 * decision is unchanged.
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
    // and record the producer -> clone identities. The two demand kinds
    // get their own maps (see Note [Join-key retarget maps without
    // string concat]): one lookup per retargeted site, no per-case
    // key join allocation.
    // Pre-sized from the demand count (See Note [B3 Opt Pass Throughput]).
    Map<String, Ident> cloneIdents = new HashMap<>((demands.size() * 2) + 1);
    Map<String, String> retargetCpr = new HashMap<>((demands.size() * 2) + 1);
    Map<String, String> retargetStrict = new HashMap<>((demands.size() * 2) + 1);
    List<Item> topItems = doc.bindings();
    List<Item> items = new ArrayList<>(topItems.size());
    boolean changed = false;
    int clonesEmitted = 0;
    for (int ti = 0, tn = topItems.size(); ti < tn; ti++) {
      Item item = topItems.get(ti);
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
          retargetCpr.put(b.binder().id().key(), clone.binder().id().key());
          clonesEmitted++;
          ctx.recordMatch(NAME, PRODUCER_CLONED);
          ctx.recordRewrite(NAME, PRODUCER_CLONED);
        }
        if (d.needsStrictFields() && clonesEmitted < MAX_CLONES_PER_MODULE) {
          Bind clone = cloneOf(b, STRICT_FIELDS_SUFFIX);
          clones.add(clone);
          cloneIdents.put(clone.binder().id().key(), clone.binder().id());
          retargetStrict.put(b.binder().id().key(), clone.binder().id().key());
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
    Retargeter rt = new Retargeter(ctx, cloneIdents, retargetCpr, retargetStrict,
        planner.producerArity(), planner.producerSingle(), planner.letVarTargets(), doc);
    List<Item> out = new ArrayList<>(items.size());
    for (int ti = 0, tn = items.size(); ti < tn; ti++) {
      Item item = items.get(ti);
      if (!(item instanceof BindGroup g)) {
        out.add(item);
        continue;
      }
      List<Bind> groupBinds = g.binds();
      // Lazy bind list: unchanged groups share the input list (see Note
      // [B3 Opt Pass Throughput]).
      List<Bind> binds = null;
      boolean groupChanged = false;
      for (int i = 0, n = groupBinds.size(); i < n; i++) {
        Bind nb = rt.rewriteBind(groupBinds.get(i));
        groupChanged |= nb != groupBinds.get(i);
        if (binds != null) {
          binds.add(nb);
        } else if (nb != groupBinds.get(i)) {
          binds = new ArrayList<>(groupBinds.subList(0, i));
          binds.add(nb);
        }
      }
      out.add(groupChanged
          ? new BindGroup(g.rec(), binds == null ? groupBinds : List.copyOf(binds)) : item);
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
    /** One look-through candidate: the producer call node in a thunk body. */
    private record LetThunkInfo(App app) {}

    private final Doc doc;
    private final Map<String, Bind> topBinds = new LinkedHashMap<>();
    private final Map<String, Set<String>> groupKeys = new HashMap<>();
    private final Map<String, Integer> producerArity = new HashMap<>();
    private final Map<String, Boolean> producerSingle = new HashMap<>();
    // See Note [Single-use let-variable scrutinee look-through]: stack of
    // innermost let entries (null value = shadow marker) plus the identity
    // map from recorded thunk-body call nodes to their demand kind
    // (TRUE = field-strict, FALSE = outer-box).
    private final List<Map.Entry<String, LetThunkInfo>> letEnv = new ArrayList<>();
    private final Map<App, Boolean> letVarTargets = new IdentityHashMap<>();

    /** Recorded let-thunk call nodes to demand kind, by node identity. */
    Map<App, Boolean> letVarTargets() {
      return letVarTargets;
    }

    private int letEnvMark() {
      return letEnv.size();
    }

    private void letEnvPush(String key, LetThunkInfo info) {
      // SimpleEntry (not Map.entry): null values are shadow markers.
      letEnv.add(new java.util.AbstractMap.SimpleEntry<>(key, info));
    }

    private void letEnvRestore(int mark) {
      while (letEnv.size() > mark) {
        letEnv.remove(letEnv.size() - 1);
      }
    }

    /** Innermost let entry for {@code key}, or null when shadowed/absent. */
    private LetThunkInfo letEnvGet(String key) {
      for (int i = letEnv.size() - 1; i >= 0; i--) {
        Map.Entry<String, LetThunkInfo> e = letEnv.get(i);
        if (e.getKey().equals(key)) {
          return e.getValue();
        }
      }
      return null;
    }

    private void letEnvShadow(String key) {
      letEnv.add(new java.util.AbstractMap.SimpleEntry<>(key, null));
    }

    Planner(Doc doc) {
      this.doc = doc;
      List<Item> topItems = doc.bindings();
      for (int ti = 0, tn = topItems.size(); ti < tn; ti++) {
        Item item = topItems.get(ti);
        if (item instanceof BindGroup g) {
          List<Bind> binds = g.binds();
          Set<String> keys = new HashSet<>(binds.size() * 2 + 1);
          for (int i = 0, n = binds.size(); i < n; i++) {
            Bind b = binds.get(i);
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

    /** Producer key to whether its result tycon has exactly one constructor. */
    Map<String, Boolean> producerSingle() {
      return producerSingle;
    }

    /**
     * Map eligible-producer key to its demand, in deterministic document
     * order. Producers without an eligible shape are dropped.
     */
    Map<String, Demand> collectDemands() {
      Map<String, Demand> demands = new LinkedHashMap<>();
      Scope scope = new Scope();
      List<Item> topItems = doc.bindings();
      for (int ti = 0, tn = topItems.size(); ti < tn; ti++) {
        Item item = topItems.get(ti);
        if (item instanceof BindGroup g) {
          List<Bind> binds = g.binds();
          for (int i = 0, n = binds.size(); i < n; i++) {
            Bind b = binds.get(i);
            if (b.rhs() instanceof Closure c) {
              // See Note [Clone retarget shadowing]: a top-level formal
              // reusing a producer key shadows it for the whole body.
              int mark = scope.mark();
              int envMark = letEnvMark();
              List<Binder> formals = c.args();
              for (int j = 0, m = formals.size(); j < m; j++) {
                Binder a = formals.get(j);
                if (a != null && a.id() != null) {
                  scope.push(a.id().key());
                  letEnvShadow(a.id().key());
                }
              }
              collectFromExpr(c.body(), demands, scope);
              scope.restore(mark);
              letEnvRestore(envMark);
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
        } else if (s != null && s.fun() != null && s.args() != null
            && s.args().isEmpty()) {
          // See Note [Single-use let-variable scrutinee look-through].
          LetThunkInfo info = letEnvGet(s.fun().key());
          if (info != null) {
            Boolean kind = demandKind(info.app(), c);
            if (kind != null) {
              Demand d = demands.computeIfAbsent(info.app().fun().key(),
                  k -> new Demand());
              if (kind) {
                d.strictFields = true;
              } else {
                d.cpr = true;
              }
              letVarTargets.put(info.app(), kind);
            }
          }
        }
        int mark = scope.mark();
        int envMark = letEnvMark();
        if (c.binder() != null && c.binder().id() != null) {
          scope.push(c.binder().id().key());
          letEnvShadow(c.binder().id().key());
        }
        List<Alt> caseAlts = c.alts();
        for (int i = 0, n = caseAlts.size(); i < n; i++) {
          Alt a = caseAlts.get(i);
          int alt = scope.mark();
          int altEnv = letEnvMark();
          if (a.binders() != null) {
            List<Binder> altBinders = a.binders();
            for (int j = 0, m = altBinders.size(); j < m; j++) {
              Binder bd = altBinders.get(j);
              if (bd != null && bd.id() != null) {
                scope.push(bd.id().key());
                letEnvShadow(bd.id().key());
              }
            }
          }
          collectFromExpr(a.rhs(), demands, scope);
          scope.restore(alt);
          letEnvRestore(altEnv);
        }
        scope.restore(mark);
        letEnvRestore(envMark);
        return;
      }
      if (e instanceof LetE l) {
        // See Note [Clone retarget shadowing]: group keys shadow up front.
        // See Note [Single-use let-variable scrutinee look-through]:
        // candidates are computed against the outer scope, before any
        // group key is pushed.
        int mark = scope.mark();
        int envMark = letEnvMark();
        List<Bind> letBinds = l.binds();
        Set<String> groupKeySet = new HashSet<>();
        Map<String, Integer> keyCounts = new HashMap<>();
        for (int i = 0, n = letBinds.size(); i < n; i++) {
          Bind b = letBinds.get(i);
          if (b.binder() != null && b.binder().id() != null) {
            groupKeySet.add(b.binder().id().key());
            keyCounts.merge(b.binder().id().key(), 1, Integer::sum);
          }
        }
        Map<String, Integer> uses = l.rec() ? Map.of() : countGroupUses(l, groupKeySet);
        for (int i = 0, n = letBinds.size(); i < n; i++) {
          Bind b = letBinds.get(i);
          if (b.binder() != null && b.binder().id() != null) {
            String bk = b.binder().id().key();
            letEnvPush(bk, letVarCandidate(b, l, groupKeySet, keyCounts, uses, scope));
            scope.push(bk);
          }
        }
        for (int i = 0, n = letBinds.size(); i < n; i++) {
          Bind b = letBinds.get(i);
          if (b.rhs() instanceof Closure c) {
            int body = scope.mark();
            int bodyEnv = letEnvMark();
            List<Binder> formals = c.args();
            for (int j = 0, m = formals.size(); j < m; j++) {
              Binder a = formals.get(j);
              if (a != null && a.id() != null) {
                scope.push(a.id().key());
                letEnvShadow(a.id().key());
              }
            }
            collectFromExpr(c.body(), demands, scope);
            scope.restore(body);
            letEnvRestore(bodyEnv);
          }
        }
        collectFromExpr(l.body(), demands, scope);
        scope.restore(mark);
        letEnvRestore(envMark);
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
      Boolean kind = demandKind(s, c);
      if (kind == null) {
        return;
      }
      Demand d = demands.computeIfAbsent(s.fun().key(), k -> new Demand());
      if (kind) {
        d.strictFields = true;
      } else {
        d.cpr = true;
      }
    }

    /**
     * Demand kind a saturated call to an eligible producer records at
     * case {@code c}: {@code TRUE} = field-strict clone, {@code FALSE} =
     * outer-box clone, null = no demand. Shared by direct scrutinee
     * calls and single-use let-variable look-through, so both classify
     * by exactly the same rules. See Notes [Default-arm demand] and
     * [Two-level strict field scrutiny].
     */
    private Boolean demandKind(App s, CaseE c) {
      String key = s.fun().key();
      int arity = s.args() == null ? 0 : s.args().size();
      if (!isEligibleProducer(key, arity)) {
        return null;
      }
      Alt alt = demandingDataAlt(c);
      if (alt != null) {
        if (!isSingleCtorProducer(key)) {
          return null;
        }
        return alt.binders() == null || alt.binders().isEmpty()
            ? Boolean.FALSE : Boolean.TRUE;
      }
      if (strictTwoLevelAlts(doc, c)) {
        return Boolean.TRUE;
      }
      return null;
    }

    /**
     * Look-through candidate for one let bind, or null (fail closed).
     * See Note [Single-use let-variable scrutinee look-through]. The
     * outer {@code scope} is read before any group key is pushed, so a
     * producer key shadowed at the let (or bound in the group itself)
     * never qualifies.
     */
    private LetThunkInfo letVarCandidate(Bind b, LetE l, Set<String> groupKeySet,
        Map<String, Integer> keyCounts, Map<String, Integer> uses, Scope scope) {
      if (l.rec() || b.binder() == null || b.binder().id() == null
          || !(b.rhs() instanceof Closure c) || !c.args().isEmpty()) {
        return null;
      }
      String key = b.binder().id().key();
      if (keyCounts.getOrDefault(key, 0) != 1 || uses.getOrDefault(key, 0) != 1) {
        return null;
      }
      Expr body = c.body();
      while (body instanceof TickE t) {
        body = t.body();
      }
      if (!(body instanceof App s) || s.fun() == null || s.args() == null
          || s.args().isEmpty()) {
        return null;
      }
      String producerKey = s.fun().key();
      if (groupKeySet.contains(producerKey) || scope.contains(producerKey)) {
        return null;
      }
      return new LetThunkInfo(s);
    }

    /**
     * Shadow-aware use counts of every group key over the let body and
     * all sibling right-hand sides. A non-recursive sibling mention of
     * a group key names an outer binding; counting it can only
     * overcount (fail closed), never undercount this group's variable.
     */
    private static Map<String, Integer> countGroupUses(LetE l, Set<String> targets) {
      Map<String, Integer> counts = new HashMap<>();
      countUsesInto(l.body(), targets, new Scope(), counts);
      for (Bind b : l.binds()) {
        countBindUses(b, targets, counts);
      }
      return counts;
    }

    private static void countBindUses(Bind b, Set<String> targets,
        Map<String, Integer> counts) {
      Scope scope = new Scope();
      if (b.rhs() instanceof Closure c) {
        for (Ident f : c.free()) {
          if (f != null) {
            countKey(f.key(), targets, scope, counts);
          }
        }
        for (Binder a : c.args()) {
          if (a != null && a.id() != null) {
            scope.push(a.id().key());
          }
        }
        countUsesInto(c.body(), targets, scope, counts);
      } else if (b.rhs() instanceof ConRhs cr) {
        countArgs(cr.args(), targets, scope, counts);
      }
    }

    private static void countKey(String key, Set<String> targets, Scope scope,
        Map<String, Integer> counts) {
      if (key != null && targets.contains(key) && !scope.contains(key)) {
        counts.merge(key, 1, Integer::sum);
      }
    }

    private static void countArgs(List<Arg> args, Set<String> targets, Scope scope,
        Map<String, Integer> counts) {
      if (args == null) {
        return;
      }
      for (Arg a : args) {
        if (a instanceof VarArg v && v.id() != null) {
          countKey(v.id().key(), targets, scope, counts);
        }
      }
    }

    private static void countUsesInto(Expr e, Set<String> targets, Scope scope,
        Map<String, Integer> counts) {
      if (e instanceof App a) {
        if (a.fun() != null) {
          countKey(a.fun().key(), targets, scope, counts);
        }
        countArgs(a.args(), targets, scope, counts);
      } else if (e instanceof ConE ce) {
        countArgs(ce.args(), targets, scope, counts);
      } else if (e instanceof OpE op) {
        countArgs(op.args(), targets, scope, counts);
      } else if (e instanceof CaseE c) {
        countUsesInto(c.scrut(), targets, scope, counts);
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
          countUsesInto(a.rhs(), targets, scope, counts);
          scope.restore(alt);
        }
        scope.restore(mark);
      } else if (e instanceof LetE l) {
        int mark = scope.mark();
        Set<String> group = new HashSet<>();
        for (Bind b : l.binds()) {
          if (b.binder() != null && b.binder().id() != null) {
            group.add(b.binder().id().key());
          }
        }
        if (l.rec()) {
          for (String k : group) {
            scope.push(k);
          }
        }
        for (Bind b : l.binds()) {
          countBindUses(b, targets, counts);
        }
        if (!l.rec()) {
          for (String k : group) {
            scope.push(k);
          }
        }
        countUsesInto(l.body(), targets, scope, counts);
        scope.restore(mark);
      } else if (e instanceof TickE t) {
        countUsesInto(t.body(), targets, scope, counts);
      }
    }

    /*
     * Note [Two-level strict field scrutiny]
     * ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
     * A demanding case over a multi-constructor result (the Either
     * shape: {@code case f a of Left l -> ...; Right r -> ...}) carries
     * no single data alternative, so the 1-level demand shapes refuse
     * it and a multi-constructor producer was ineligible outright. The
     * widened shape requires, fail-closed: at least two data
     * alternatives (plus at most one dead default), one per constructor
     * of a single known tycon (distinct constructors whose count covers
     * the tycon), every data alternative binding at least one field,
     * and every data alternative's right-hand side -- past evaluation-
     * neutral ticks only -- immediately scrutinizing one of those field
     * binders ({@code case field of ...} with non-empty alternatives).
     * That second-level scrutiny is what makes the field-strict clone
     * classification honest: the field is demanded on every taken path
     * before anything else in the arm runs.
     *
     * <p>Soundness is exactly the 1-level argument and no stronger claim
     * is made: clones are body-identical siblings, retargeting swaps only
     * the callee identity at an already-demanded scrutinee call, and no
     * expression is evaluated earlier, later, or additionally. A bottom
     * field diverges in the arm's inner case just as it did through the
     * original entry; a bottom producer result diverges at the outer
     * case before any arm runs. The 1-level $cpr path stays
     * single-constructor only ({@link #isSingleCtorProducer}), so a lone
     * alternative over a multi-constructor result -- which cannot be
     * exhaustive -- still refuses. INV-STACK is untouched: no new
     * expression shapes, frames, or Java-stack reliance are introduced;
     * the emitted program differs only in which identical body a demanded
     * call enters. Keyed only on constructor/tycon registry facts and
     * expression shapes: no benchmark, module, or symbol recognition.
     */
    /**
     * True when {@code c} is an exhaustive multi-constructor case whose
     * every data arm immediately scrutinizes a bound field. See Note
     * [Two-level strict field scrutiny].
     */
    private static boolean strictTwoLevelAlts(Doc doc, CaseE c) {
      if (doc == null || c.alts() == null || c.alts().size() < 2) {
        return false;
      }
      String tyconKey = null;
      TyConEntry tycon = null;
      Set<String> seenCons = new HashSet<>();
      int dataAlts = 0;
      boolean sawDefault = false;
      for (Alt a : c.alts()) {
        if ("default".equals(a.c())) {
          if (sawDefault) {
            return false;
          }
          sawDefault = true;
          continue;
        }
        if (!"data".equals(a.c()) || a.con() == null
            || a.binders() == null || a.binders().isEmpty()
            || !seenCons.add(a.con().key())) {
          return false;
        }
        TyConEntry t = tyconOf(doc, a.con());
        if (t == null || t.id() == null) {
          return false;
        }
        if (tyconKey == null) {
          tyconKey = t.id().key();
          tycon = t;
        } else if (!tyconKey.equals(t.id().key())) {
          return false;
        }
        if (!altScrutinizesField(a)) {
          return false;
        }
        dataAlts++;
      }
      return dataAlts >= 2 && tycon != null && tycon.constructors() != null
          && tycon.constructors().size() == dataAlts;
    }

    /** True when the arm RHS past ticks immediately cases a bound field. */
    private static boolean altScrutinizesField(Alt a) {
      Expr e = a.rhs();
      while (e instanceof TickE t) {
        e = t.body();
      }
      if (!(e instanceof CaseE ic) || ic.alts() == null || ic.alts().isEmpty()) {
        return false;
      }
      Expr scrut = ic.scrut();
      while (scrut instanceof TickE t) {
        scrut = t.body();
      }
      if (!(scrut instanceof App s) || s.args() == null || !s.args().isEmpty()
          || s.fun() == null) {
        return false;
      }
      for (Binder bd : a.binders()) {
        if (bd != null && bd.id() != null && s.fun().key().equals(bd.id().key())) {
          return true;
        }
      }
      return false;
    }

    /** Registry tycon entry for a constructor, or null when unknown. */
    private static TyConEntry tyconOf(Doc doc, Ident con) {
      if (doc.constructors() == null || doc.tycons() == null || con == null) {
        return null;
      }
      Constructor desc = doc.constructors().get(con.key());
      if (desc == null || desc.tycon() == null) {
        return null;
      }
      return doc.tycons().get(desc.tycon().key());
    }

    /** True when the producer's result tycon has exactly one constructor. */
    private boolean isSingleCtorProducer(String key) {
      return Boolean.TRUE.equals(producerSingle.get(key));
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
        List<Alt> dataAlts = c.alts();
        for (int i = 0; i < 2; i++) {
          Alt a = dataAlts.get(i);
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

    /*
     * Note [Arithmetic/array producers]
     * ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
     * Arithmetic and array producers rarely return a bare constructor:
     * the boxed result is built by casing a primop
     * ({@code case indexIntArray# a i of r -> MkBox r},
     * {@code case (+# x y) of r -> MkBox r}), or the primop itself names
     * its result tycon ({@code tagToEnum#}). Both shapes are eligible
     * producers when every alternative constructs the same known tycon
     * (or the primop names a known result tycon), keyed only on the
     * constructor/tycon registry and expression shapes. A case over any
     * other scrutinee shape, a mixed-tycon alternative set, an empty
     * alternative list, or an unknown tycon stays ineligible, so an
     * App-scrutinized dispatch producer is still refused. Clones remain
     * body-identical siblings retargeted only at already-demanding
     * scrutinee calls: no evaluation moves, and a bottom primop operand
     * diverges exactly where it did through the original entry.
     */
    /*
     * Note [Let-prefixed producer bodies]
     * ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
     * Producer bodies routinely factor through lazy lets before the
     * constructor: {@code f x = let y = box x in MkBox y}, or through a
     * let before the primop case ({@code let r = idx a i in MkBox r}).
     * Result-tycon recognition now unwraps {@code LetE} prefixes (in any
     * interleaving with ticks) before classifying, exactly as the
     * tick-unwrap already did. This is classification-only widening:
     * clones remain body-identical siblings in the producer's own group,
     * retargeting still swaps only the callee identity at an
     * already-demanding scrutinee, and the recursion / sibling-mention
     * vetoes walk the unwrapped let binds and bodies unchanged, so a
     * self- or mutually-recursive let-prefixed producer still fails
     * closed. No binder is substituted, floated, or dropped, so free-
     * variable safety is identical to the bare shape; a let binding the
     * scrutinee tick/let test cannot change which constructor a taken
     * path returns. Symmetrically, the primop-case shape now unwraps
     * ticks around its primop scrutinee ({@code case tick[(+# x y)] of
     * r -> MkBox r}), the same evaluation-neutral spine the demanding
     * call sites already unwrap.
     */
    /** Known result tycon of a producer body shape, or null (fail closed). */
    private TyConEntry producerResultTycon(Expr body) {
      Expr e = body;
      // See Note [Let-prefixed producer bodies].
      while (true) {
        if (e instanceof TickE t) {
          e = t.body();
        } else if (e instanceof LetE l && l.body() != null) {
          e = l.body();
        } else {
          break;
        }
        if (e == null) {
          break;
        }
      }
      if (e instanceof ConE ce && ce.con() != null) {
        TyConEntry t = tyconOf(doc, ce.con());
        return t != null && t.constructors() != null && !t.constructors().isEmpty() ? t : null;
      }
      if (e instanceof OpE oe && oe.resultTycon() != null && doc.tycons() != null) {
        TyConEntry t = doc.tycons().get(oe.resultTycon().key());
        return t != null && t.constructors() != null && !t.constructors().isEmpty() ? t : null;
      }
      // See Note [Let-prefixed producer bodies]: ticks around the primop
      // scrutinee are evaluation-neutral and unwrap identically.
      Expr primScrut = e instanceof CaseE cs0 ? cs0.scrut() : null;
      while (primScrut instanceof TickE t) {
        primScrut = t.body();
      }
      if (e instanceof CaseE cs && primScrut instanceof OpE
          && cs.alts() != null && !cs.alts().isEmpty()) {
        TyConEntry t = null;
        String tKey = null;
        for (Alt a : cs.alts()) {
          Expr rhs = a.rhs();
          while (rhs instanceof TickE tk) {
            rhs = tk.body();
          }
          if (!(rhs instanceof ConE ce) || ce.con() == null) {
            return null;
          }
          TyConEntry at = tyconOf(doc, ce.con());
          if (at == null || at.id() == null || at.constructors() == null
              || at.constructors().isEmpty()) {
            return null;
          }
          if (tKey == null) {
            tKey = at.id().key();
            t = at;
          } else if (!tKey.equals(at.id().key())) {
            return null;
          }
        }
        return t;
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
      // See Note [Arithmetic/array producers]: known-tycon shapes only.
      TyConEntry resultTycon = producerResultTycon(body);
      if (resultTycon != null) {
        producerSingle.put(key, resultTycon.constructors().size() == 1);
        if (mentionsKeyDirect(body, key) || mentionsGroup(body, key)) {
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
      // See Note [Arithmetic/array producers].
      TyConEntry hTycon = producerResultTycon(hBody);
      if (hTycon == null) {
        return false;
      }
      producerSingle.put(key, hTycon.constructors().size() == 1);
      if (mentionsKeyDirect(hBody, hKey) || mentionsGroup(hBody, hKey)) {
        return false;
      }
      // Acyclic: the wrappee must never call back into the wrapper, and
      // the wrapper itself must not be (mutually) recursive. The wrappee
      // is exempt from the wrapper's sibling check: any cycle back into
      // the wrapper must start with a wrappee-body sibling mention, which
      // the wrappee's own group check above already vetoes (its body is
      // a constructor application over atomic arguments).
      if (mentionsKeyDirect(hBody, key)) {
        return false;
      }
      if (mentionsKeyDirect(c.body(), key) || mentionsGroupExcept(c.body(), key, hKey)) {
        return false;
      }
      producerArity.put(key, c.args().size());
      return true;
    }

    /*
     * Note [Set-free sibling mention walks]
     * ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
     * Eligibility used to wrap every reference test in freshly allocated
     * sets (one singleton plus one visited set per query, plus one group
     * copy per sibling test): several walks per producer, each paying
     * set allocations on the hot path. The walks below test keys
     * directly -- one key by equality, siblings by membership in the
     * shared group-key set with up to two exclusions -- so a producer
     * eligibility check pays walks with zero set allocations. Decisions
     * are unchanged: the same positions are visited with the same
     * accept/reject outcomes (the old visited set was never populated,
     * expressions form a tree).
     */
    /**
     * True when the body references any same-group sibling of {@code key}
     * other than {@code except} (the proven-acyclic wrappee, or null for
     * none). See Note [Wrapper producers].
     */
    private boolean mentionsGroupExcept(Expr body, String key, String except) {
      Set<String> group = groupKeys.getOrDefault(key, Set.of());
      if (group.size() <= 1) {
        return false;
      }
      return mentionsAnyExcept(body, group, key, except);
    }

    /** True when the body references the producer itself (direct recursion). */
    private static boolean mentionsKeyDirect(Expr e, String key) {
      if (e instanceof App a) {
        if (a.fun() != null && key.equals(a.fun().key())) {
          return true;
        }
        return argsMentionKey(a.args(), key);
      }
      if (e instanceof ConE ce) {
        return argsMentionKey(ce.args(), key);
      }
      if (e instanceof OpE op) {
        return argsMentionKey(op.args(), key);
      }
      if (e instanceof CaseE c) {
        if (mentionsKeyDirect(c.scrut(), key)) {
          return true;
        }
        List<Alt> alts = c.alts();
        for (int i = 0, n = alts.size(); i < n; i++) {
          if (mentionsKeyDirect(alts.get(i).rhs(), key)) {
            return true;
          }
        }
        return false;
      }
      if (e instanceof LetE l) {
        List<Bind> binds = l.binds();
        for (int i = 0, n = binds.size(); i < n; i++) {
          Bind b = binds.get(i);
          if (b.rhs() instanceof Closure c) {
            if (mentionsKeyDirect(c.body(), key)) {
              return true;
            }
          } else if (b.rhs() instanceof ConRhs cr) {
            if (argsMentionKey(cr.args(), key)) {
              return true;
            }
          }
        }
        return mentionsKeyDirect(l.body(), key);
      }
      if (e instanceof TickE t) {
        return mentionsKeyDirect(t.body(), key);
      }
      return false;
    }

    /** True when the body references any same-group sibling (mutual recursion). */
    private boolean mentionsGroup(Expr body, String key) {
      return mentionsGroupExcept(body, key, null);
    }

    private static boolean mentionsAnyExcept(
        Expr e, Set<String> group, String skip, String skip2) {
      if (e instanceof App a) {
        if (a.fun() != null && isSibling(a.fun().key(), group, skip, skip2)) {
          return true;
        }
        return argsMentionExcept(a.args(), group, skip, skip2);
      }
      if (e instanceof ConE ce) {
        return argsMentionExcept(ce.args(), group, skip, skip2);
      }
      if (e instanceof OpE op) {
        return argsMentionExcept(op.args(), group, skip, skip2);
      }
      if (e instanceof CaseE c) {
        if (mentionsAnyExcept(c.scrut(), group, skip, skip2)) {
          return true;
        }
        List<Alt> alts = c.alts();
        for (int i = 0, n = alts.size(); i < n; i++) {
          if (mentionsAnyExcept(alts.get(i).rhs(), group, skip, skip2)) {
            return true;
          }
        }
        return false;
      }
      if (e instanceof LetE l) {
        List<Bind> binds = l.binds();
        for (int i = 0, n = binds.size(); i < n; i++) {
          Bind b = binds.get(i);
          if (b.rhs() instanceof Closure c) {
            if (mentionsAnyExcept(c.body(), group, skip, skip2)) {
              return true;
            }
          } else if (b.rhs() instanceof ConRhs cr) {
            if (argsMentionExcept(cr.args(), group, skip, skip2)) {
              return true;
            }
          }
        }
        return mentionsAnyExcept(l.body(), group, skip, skip2);
      }
      if (e instanceof TickE t) {
        return mentionsAnyExcept(t.body(), group, skip, skip2);
      }
      return false;
    }

    /** True when {@code key} names a sibling other than the exclusions. */
    private static boolean isSibling(
        String key, Set<String> group, String skip, String skip2) {
      if (key.equals(skip)) {
        return false;
      }
      if (skip2 != null && key.equals(skip2)) {
        return false;
      }
      return group.contains(key);
    }

    private static boolean argsMentionKey(List<Arg> args, String key) {
      if (args == null) {
        return false;
      }
      for (int i = 0, n = args.size(); i < n; i++) {
        Arg arg = args.get(i);
        if (arg instanceof VarArg v && key.equals(v.id().key())) {
          return true;
        }
      }
      return false;
    }

    private static boolean argsMentionExcept(
        List<Arg> args, Set<String> group, String skip, String skip2) {
      if (args == null) {
        return false;
      }
      for (int i = 0, n = args.size(); i < n; i++) {
        Arg arg = args.get(i);
        if (arg instanceof VarArg v && isSibling(v.id().key(), group, skip, skip2)) {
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
      counts.put(key, counts.getOrDefault(key, 0) + 1);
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

  /*
   * Note [Join-key retarget maps without string concat]
   * ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
   * Retargeting used to join the producer key with the demand bit into
   * one map key ({@code key + "\0" + fieldDemand}): one string
   * concatenation per emitted clone plus one per demanding case
   * scrutinee. The two demand kinds now get their own maps keyed by the
   * producer key alone, so both emission and retargeting pay one plain
   * map operation with no join allocation. Decisions are unchanged: the
   * demand bit selects the map instead of the key suffix.
   */
  /** Retarget demanding scrutinee calls at the already-emitted clones. */
  private static final class Retargeter {
    private final OptCtx ctx;
    private final Map<String, Ident> cloneIdents;
    private final Map<String, String> retargetCpr;
    private final Map<String, String> retargetStrict;
    private final Map<String, Integer> producerArity;
    private final Map<String, Boolean> producerSingle;
    private final Map<App, Boolean> letVarTargets;
    private final Doc doc;

    Retargeter(OptCtx ctx, Map<String, Ident> cloneIdents,
        Map<String, String> retargetCpr, Map<String, String> retargetStrict,
        Map<String, Integer> producerArity, Map<String, Boolean> producerSingle,
        Map<App, Boolean> letVarTargets, Doc doc) {
      this.ctx = ctx;
      this.cloneIdents = cloneIdents;
      this.retargetCpr = retargetCpr;
      this.retargetStrict = retargetStrict;
      this.producerArity = producerArity;
      this.producerSingle = producerSingle;
      this.letVarTargets = letVarTargets;
      this.doc = doc;
    }

    Bind rewriteBind(Bind b) {
      if (b.rhs() instanceof Closure c) {
        // See Note [Clone retarget shadowing]: closure formals shadow
        // producer keys for the whole body. The bind's own key stays
        // visible: eligible producers never self-mention, and clones share
        // those bodies, so the own key can never shadow a retarget here.
        Scope scope = new Scope();
        List<Binder> formals = c.args();
        for (int i = 0, n = formals.size(); i < n; i++) {
          Binder a = formals.get(i);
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
        // See Note [Single-use let-variable scrutinee look-through]: the
        // planner recorded this precise thunk-body call node (identity
        // keyed, so no shadow recheck can misfire); swap only its callee
        // identity under the original tick spine.
        App target = demandingApp(c.body());
        Boolean fieldDemand = target == null ? null : letVarTargets.get(target);
        if (fieldDemand != null && target.fun() != null) {
          String cloneKey = fieldDemand
              ? retargetStrict.get(target.fun().key())
              : retargetCpr.get(target.fun().key());
          Ident cloneId = cloneKey == null ? null : cloneIdents.get(cloneKey);
          if (cloneId != null) {
            ctx.recordMatch(NAME, CALLSITE_RETARGETED);
            ctx.recordRewrite(NAME, CALLSITE_RETARGETED);
            Expr rebuilt = retargetScrutinee(c.body(), target, cloneId);
            return new Bind(b.binder(), new Closure(c.update(), c.ccs(), c.free(),
                c.args(), rebuilt, c.typeReps(), c.deadEnd()));
          }
        }
        int mark = scope.mark();
        List<Binder> formals = c.args();
        for (int i = 0, n = formals.size(); i < n; i++) {
          Binder a = formals.get(i);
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
        List<Alt> caseAlts = c.alts();
        // Lazy alt list: unchanged cases share the input list (see Note
        // [B3 Opt Pass Throughput]).
        List<Alt> alts = null;
        boolean changed = scrut != c.scrut();
        for (int i = 0, n = caseAlts.size(); i < n; i++) {
          Alt a = caseAlts.get(i);
          int alt = scope.mark();
          if (a.binders() != null) {
            List<Binder> altBinders = a.binders();
            for (int j = 0, m = altBinders.size(); j < m; j++) {
              Binder bd = altBinders.get(j);
              if (bd != null && bd.id() != null) {
                scope.push(bd.id().key());
              }
            }
          }
          Expr rhs = rewriteExpr(a.rhs(), scope);
          scope.restore(alt);
          boolean rhsChanged = rhs != a.rhs();
          changed |= rhsChanged;
          if (alts != null) {
            alts.add(rhsChanged
                ? new Alt(a.c(), a.con(), a.lit(), a.binders(), rhs) : a);
          } else if (rhsChanged) {
            alts = new ArrayList<>(caseAlts.subList(0, i));
            alts.add(new Alt(a.c(), a.con(), a.lit(), a.binders(), rhs));
          }
        }
        // See Note [Tick-wrapped demanding scrutinees].
        App s = demandingApp(scrut);
        // See Note [Clone retarget shadowing]: a shadowed scrutinee calls
        // the shadowing local, never the top-level producer. The shadow
        // state was captured above under the outer scope.
        // See Notes [Clone retarget shadowing], [Tick-wrapped demanding
        // scrutinees], and [Default-arm demand]. One arity probe per site
        // (See Note [B3 Opt Pass Throughput]); the unboxing below matches
        // the old `containsKey` + `get` pair exactly.
        Integer arity = (s == null || s.fun() == null)
            ? null : producerArity.get(s.fun().key());
        if (!scrutineeShadowed && arity != null) {
          Alt alt = Planner.demandingDataAlt(c);
          // See Note [Two-level strict field scrutiny]: 1-level demand
          // retargets single-constructor producers only; an exhaustive
          // multi-constructor case whose arms scrutinize their fields
          // retargets at the field-strict clone.
          boolean twoLevel = alt == null && Planner.strictTwoLevelAlts(doc, c);
          boolean singleOk = alt != null
              && Boolean.TRUE.equals(producerSingle.get(s.fun().key()));
          if ((singleOk || twoLevel) && s.args() != null && s.args().size() == arity) {
            boolean fieldDemand = twoLevel
                || (alt.binders() != null && !alt.binders().isEmpty());
            // See Note [Join-key retarget maps without string concat].
            String cloneKey = fieldDemand
                ? retargetStrict.get(s.fun().key()) : retargetCpr.get(s.fun().key());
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
        return changed
            ? new CaseE(scrut, c.binder(), c.altType(),
                alts == null ? c.alts() : List.copyOf(alts))
            : c;
      }
      if (e instanceof LetE l) {
        // See Note [Clone retarget shadowing]: group keys shadow up front
        // (conservative for non-recursive right-hand sides, which can only
        // suppress a retarget, never misfire).
        int mark = scope.mark();
        List<Bind> letBinds = l.binds();
        for (int i = 0, n = letBinds.size(); i < n; i++) {
          Bind b = letBinds.get(i);
          if (b.binder() != null && b.binder().id() != null) {
            scope.push(b.binder().id().key());
          }
        }
        // Lazy bind list: unchanged lets share the input list (see Note
        // [B3 Opt Pass Throughput]).
        List<Bind> binds = null;
        boolean changed = false;
        for (int i = 0, n = letBinds.size(); i < n; i++) {
          Bind b = letBinds.get(i);
          Bind nb = rewriteNestedBind(b, scope);
          changed |= nb != b;
          if (binds != null) {
            binds.add(nb);
          } else if (nb != b) {
            binds = new ArrayList<>(letBinds.subList(0, i));
            binds.add(nb);
          }
        }
        Expr body = rewriteExpr(l.body(), scope);
        changed |= body != l.body();
        scope.restore(mark);
        return changed
            ? new LetE(l.noEscape(), l.rec(),
                binds == null ? letBinds : List.copyOf(binds), body)
            : l;
      }
      if (e instanceof TickE t) {
        Expr body = rewriteExpr(t.body(), scope);
        return body == t.body() ? t : new TickE(t.tick(), body);
      }
      return e;
    }
  }
}
