// SPDX-License-Identifier: Apache-2.0
package ghcjvm.compiler.opt;

import ghcjvm.compiler.Jstg.Alt;
import ghcjvm.compiler.Jstg.AltType;
import ghcjvm.compiler.Jstg.App;
import ghcjvm.compiler.Jstg.Arg;
import ghcjvm.compiler.Jstg.Bind;
import ghcjvm.compiler.Jstg.BindGroup;
import ghcjvm.compiler.Jstg.Binder;
import ghcjvm.compiler.Jstg.CaseE;
import ghcjvm.compiler.Jstg.Closure;
import ghcjvm.compiler.Jstg.ConRhs;
import ghcjvm.compiler.Jstg.Doc;
import ghcjvm.compiler.Jstg.Expr;
import ghcjvm.compiler.Jstg.Ident;
import ghcjvm.compiler.Jstg.Item;
import ghcjvm.compiler.Jstg.LetE;
import ghcjvm.compiler.Jstg.LitE;
import ghcjvm.compiler.Jstg.LitArg;
import ghcjvm.compiler.Jstg.Rhs;
import ghcjvm.compiler.Jstg.TickE;
import ghcjvm.compiler.Jstg.VarArg;
import java.util.ArrayList;
import java.util.HashMap;
import java.util.HashSet;
import java.util.List;
import java.util.Map;
import java.util.Set;

/**
 * General saturated tail-call retargeting ({@code "saturated-tail-call"}).
 *
 * <p>A saturated call to a module-local closed {@code reentrant} closure
 * whose body is exactly one application of its own formals (passed as
 * plain variables, in any order and multiplicity, or as literals) to a
 * target that resolves transitively to an external function collapses to
 * a direct call to that terminus with the actuals substituted. Entering
 * the wrapper binds the formals and evaluates the body, which is already
 * the target call, so every retargeted site computes exactly the same
 * value with one fewer closure entry, argument shuffle, and return jump
 * per site. A transparent forcing frame around the redirection is
 * admitted the same way: profiling ticks peel off and re-wrap each
 * retargeted site in order (every tick still evaluates exactly once),
 * and one single-arm forcing case on a formal scrutinee (a binder-free
 * {@code default} arm, or one {@code data} arm unboxing a constructor)
 * rebuilds around the retargeted call with the actual scrutinee, so the
 * same value is forced and computed with the same dispatch. No
 * workload, module, symbol, literal, or constant is recognized anywhere:
 * the rule is keyed only on binder keys, formal counts, update markers,
 * cost centres, and expression shapes. See Note [Saturated tail call].
 *
 * <p>Note [Saturated tail call]
 * ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
 * <p>Note [Shared shadow set in saturated-tail-call rewrite]
 * ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
 * The site rewrite threads one shared shadow set down the descent and
 * drops exactly the keys each {@code LetE} level added (group keys for
 * recursive right-hand sides, group keys again for the body, formals
 * per nested closure), instead of copying the set per let group and
 * per nested binding. Shadowing restores key for key, so retargeting
 * and capture-guard decisions agree with the old copying walk on
 * every input while the hot descent allocates only small per-level
 * add/remove records. Registration and framed-site rebuilds are cold
 * (once per document, respectively once per matched site) and keep
 * their existing shape.
 *
 * A tail-call wrapper is a top-level {@link Closure} with at least one
 * formal, an empty capture list, a profiling-agnostic cost centre
 * ({@code "none"} or {@code "dont-care"}), and a body that is exactly
 * {@code App(g, pats)} where every pattern is either a formal passed as a
 * plain variable or a literal, the callee is neither the wrapper itself
 * nor one of the wrapper's own formals, and
 * no formal shares the wrapper's own key. A formal callee would leak
 * out of scope: retargeting {@code w a} to the bare formal names a
 * binder no call site can see (the {@code unIO} defect). Thunks (zero formals) never
 * qualify: collapsing {@code f = g ...} would duplicate the evaluation
 * the thunk memoizes. Updatable or single-entry closures never qualify
 * for the same sharing reason; only {@code reentrant} functions inline.
 * Dead-end closures never qualify (fail closed). Resolution runs once at
 * registration with a visited set: a wrapper whose target is another
 * registered wrapper inherits that wrapper's terminus with composed
 * patterns, while a cycle, a self-loop, or a chain ending at a local
 * non-wrapper registers nowhere, so retargeting can neither loop nor
 * strand a call at a local that the document still enters indirectly
 * (imports are never rewritten). The wrapper bindings themselves are
 * kept, so exported entry points and interface references stay intact;
 * only saturated call sites (exactly the formal count) are retargeted,
 * and actuals are always {@link Arg}s, so no work duplicates. Shadowing
 * is scope-tracked: a nested binder reusing the wrapper key means the
 * site names the nested binding and keeps its call, and a nested binder
 * reusing the terminus key deactivates the site, so no retargeted call
 * can capture. Substitution only swaps one {@link Arg} for another at
 * the same site, so nested-closure capture lists (which name locals, and
 * both wrapper and terminus are top-level) need no repair, and no binder
 * is minted. A key bound twice at top level registers nowhere, however
 * the sibling is shaped. A transparent forcing frame around the
 * redirection is admitted as the same wrapper: profiling ticks peel off
 * outside-in and re-wrap every retargeted site in order, and one
 * single-arm forcing case on a formal scrutinee (a binder-free {@code
 * default} arm, or one {@code data} arm) rebuilds around the retargeted
 * call with the actual scrutinee. The frame's arm binders must be
 * pairwise distinct and disjoint from the formals and the case binder;
 * a target naming an arm binder refuses exactly like a formal callee
 * (the same out-of-scope leak). Framed wrappers resolve to an
 * external terminus, directly or by forwarding through other local
 * wrappers (see Note [Framed forwarding through plain wrappers] and
 * Note [Composed forcing frames]): a chain may pass through framed
 * links, whose forcing frames compose (outer frames outermost) under
 * binder-collision, hop, and pattern bounds, failing closed otherwise.
 * Plain-{@code let}-stepped redirections peel and rebuild as in
 * Note [Let-stepped strict accumulators]; recursive or join-point
 * lets still fail closed here.
 *
 * <p>Note [Ticked forcing frames]
 * ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
 * Profiling ticks between forcing frames, or between the innermost
 * frame and the redirection, are transparent the same way the ticks
 * outside the wrapper body already are: they peel off in evaluation
 * order into the wrapper tick list and re-wrap every retargeted site
 * in order (see {@link #registerFramedChain}). Each tick still
 * evaluates exactly once per site; only its position relative to a
 * forcing dispatch moves, exactly as the pre-existing outer-tick peel
 * already moves ticks outside the frames. A tick-wrapped shape that
 * peels to anything other than a further frame or the final
 * redirection still fails closed.
 *
 * <p>Note [Framed forwarding through plain wrappers]
 * ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
 * A framed wrapper whose redirection targets a plain (unframed)
 * local wrapper forwards through it to the resolved external
 * terminus: the plain wrapper's resolved patterns compose over the
 * framed wrapper's patterns (formal patterns map to formal or
 * arm-binder patterns, literals pass through), its ticks append
 * after the framed wrapper's, and the composed hop distance stays
 * bounded by {@link #MAX_CHAIN_HOPS}. The frames rebuild around the
 * direct terminus call exactly as for an external target, so the
 * forcing evaluation is unchanged and one fewer closure entry is
 * taken at the site. Forwarding into a framed wrapper composes its
 * frames after this wrapper's (see Note [Composed forcing frames]);
 * cycles and chains ending at a local non-wrapper still fail closed.
 *
 * <p>Note [Composed forcing frames]
 * ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
 * A strict worker often forwards into another strict worker
 * ({@code \\s acc -> case s of MkW a -> w0 a acc} where {@code w0}
 * itself unboxes before its tail call). Resolution therefore composes
 * frames across links, framed or plain, in both directions: the
 * forwarded-to wrapper's resolved patterns map over this wrapper's
 * patterns (formal patterns substitute, literal patterns pass through,
 * arm patterns name the appended frames), and its frames append after
 * this wrapper's own, outermost first, with each appended scrutinee
 * remapped through this wrapper's patterns (a formal pattern becomes
 * the new scrutinee formal, an arm pattern becomes an arm-sourced
 * scrutinee; a literal pattern feeding a scrutinee formal fails
 * closed). Case/arm binder keys must stay pairwise distinct across
 * the composed chain (see also Note [Let-stepped strict accumulators])
 * or resolution fails closed, as it does on cycles,
 * hop overflow ({@link #MAX_CHAIN_HOPS}), and chains ending at a local
 * non-wrapper. At a saturated site {@link #rebuildSite} rebuilds the
 * composed frames nested around the direct terminus call, so every
 * forcing case still forces exactly the value the entered wrappers
 * would have forced, with one closure entry taken instead of one per
 * link.
 *
 * <p>Note [Chained forcing frames]
 * ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
 * A strict worker often unboxes two nested constructors before its tail
 * call ({@code \\s acc -> case s of MkW a -> case a of MkV b -> term b acc}).
 * Registration therefore peels a chain of single-arm forcing cases
 * (see {@code registerFramedChain}): each scrutinee is a nullary force of
 * a formal or of an earlier frame's arm binder, all case/arm binders are
 * pairwise distinct and disjoint from the formals, and any other shape
 * fails closed. Chained forcing frames forward through plain wrappers
 * exactly like the single frame they generalize, and through framed
 * wrappers by composition (see Note [Composed forcing frames]). At a
 * saturated site
 * the frames rebuild nested, inside-out, around the direct terminus
 * call: an arm-sourced scrutinee forces its (now enclosing) arm binder,
 * while a formal-sourced scrutinee actual must not be captured by any
 * enclosing rebuilt binder. Evaluation count is unchanged: every forcing
 * case still forces exactly the value the wrapper would have forced.
 *
 * <p>Note [Bounded saturated chains]
 * ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
 * Chain resolution is bounded by {@link #MAX_CHAIN_HOPS} two ways: the
 * visiting set caps {@code resolveOne} recursion depth (stack safety on
 * adversarial documents, however long the chain), and each resolved wrapper
 * records its composed hop distance so a chain longer than the bound fails
 * closed however its links were visited first. Pattern indices are
 * bounds-checked before substitution. Only saturated sites retarget, so an
 * under-saturated (PAP-allocating) site keeps its partial application.
 *
 * <p>Note [B3 Opt Pass Throughput]
 * ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
 * Throughput-only shapes: the census/resolution maps and the sweep,
 * pattern, drop, composed, tick, and actual lists are pre-sized from
 * their known bounds, and the sweep and let bind lists are lazy
 * prefix-copies. Every rewrite decision is unchanged.
 *
 * <p>Note [Let-stepped strict accumulators]
 * ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
 * A strict worker often steps its accumulator in a plain let between
 * the forcing frame and the tail call
 * ({@code \\s acc -> case s of MkW a -> let acc1 = acc +# a in
 * term acc1}), or before a direct redirection. Registration peels
 * plain (non-recursive, non-join-point) let layers whose binds are
 * nullary thunks or constructor values, with binder keys pairwise
 * distinct and disjoint from the formals, frame binders, and the
 * wrapper key, and records them on the wrapper; final-call patterns
 * naming a let binder become {@code LetAt} patterns. At a saturated
 * site the peeled lets rebuild around the terminus call (inside any
 * forcing frames) with formals and arm binders substituted by the
 * site actuals through {@link Substitution}; a substitution refusal,
 * a let-binder capture of a site actual, or a target naming a let
 * binder fails closed exactly like the formal-callee leak. Chaining
 * through a let-stepped link fails closed (a {@code LetAt} in the
 * forwarded-to wrapper's resolved patterns refuses composition);
 * a let-stepped wrapper forwarding to a plain/framed terminus keeps
 * its own lets. Recursive or join-point lets and function-valued
 * let binds never peel.
 *
 * <p>Note [Local-only capture lists in rebuilt lets]
 * ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
 * A closure free list may name locals only: JSTG verify refuses a
 * non-local (top-level or external, {@code module != null}) ident in
 * any closure's capture list. A peeled let thunk therefore peels
 * only when every ident on its stored free list is already local
 * (see {@link #peelPlainLetBinds}); a layer naming a non-local free
 * never peels, so its wrapper never registers. At a saturated site
 * the rebuilt thunk's free list is remapped key-for-key through
 * {@link #rebuildFreeList}: a formal substituted by a local site
 * actual stays captured, a formal substituted by a literal drops
 * out, and a formal substituted by a top-level or external actual
 * also drops out — the substituted body references that binding
 * directly, and top-level/external references need no capture slot
 * (the same exemption the verifier's capture check applies). Two
 * formals substituted by the same actual collapse to one entry, so
 * the rebuilt list never carries a duplicate key either. A null
 * ident, a null key, or a variable actual with a null ident fails
 * the rebuild closed and the site keeps its original call.
 */
public final class SaturatedTailCallPass implements JstgPass {
  /** Stable pass name for specs, stats, and lint attribution. */
  public static final String NAME = "saturated-tail-call";

  /** Rule name for match/rewrite statistics. */
  public static final String SAT_TAIL_CALL = "sat-tail-call";

  /**
   * Maximum wrapper-chain length resolved to a terminus. Real worker chains
   * are a few hops; anything longer fails closed (calls kept). See Note
   * [Bounded saturated chains].
   */
  static final int MAX_CHAIN_HOPS = 32;

  @Override
  public String name() {
    return NAME;
  }

  /** Add one shadowing key; returns true when newly added (caller must drop it). */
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

  /** Push every binder key of {@code binders}; returns per-key added flags. */
  static boolean[] scopePushBinderKeys(Set<String> scope, List<Binder> binders) {
    boolean[] added = new boolean[binders.size()];
    for (int i = 0; i < binders.size(); i++) {
      added[i] = scopeAdd(scope, binders.get(i).id().key());
    }
    return added;
  }

  /** Pop keys pushed by {@link #scopePushBinderKeys}, in reverse. */
  static void scopePopBinderKeys(Set<String> scope, List<Binder> binders, boolean[] added) {
    for (int i = binders.size() - 1; i >= 0; i--) {
      scopeDrop(scope, binders.get(i).id().key(), added[i]);
    }
  }

  @Override
  public Doc apply(OptCtx ctx, Doc doc) {
    if (doc == null) {
      throw new IllegalArgumentException("doc is null");
    }
    OptCtx c = ctx == null ? new OptCtx() : ctx;
    // Pre-sized from the top-level binding count (see Note [B3 Opt Pass
    // Throughput]).
    Map<String, Integer> topCounts = new HashMap<>((doc.bindings().size() * 2) + 1);
    Map<String, Bind> tops = new HashMap<>((doc.bindings().size() * 2) + 1);
    for (Item item : doc.bindings()) {
      if (item instanceof BindGroup g) {
        for (Bind b : g.binds()) {
          String key = b.binder().id().key();
          topCounts.merge(key, 1, Integer::sum);
          tops.putIfAbsent(key, b);
        }
      }
    }
    Map<String, Wrapper> wrappers = new HashMap<>((tops.size() * 2) + 1);
    Set<String> ambiguous = new HashSet<>();
    for (Item item : doc.bindings()) {
      if (item instanceof BindGroup g) {
        for (Bind b : g.binds()) {
          register(b, topCounts, wrappers, ambiguous, c);
        }
      }
    }
    if (wrappers.isEmpty()) {
      // See Note [Identity-stable no-op passes] in JstgOpt.
      return doc;
    }
    resolveAll(tops, wrappers);
    if (wrappers.isEmpty()) {
      // See Note [Identity-stable no-op passes] in JstgOpt.
      return doc;
    }
    // Pre-sized sweep list; per-group bind lists are lazy prefix-copies
    // (see Note [B3 Opt Pass Throughput]).
    List<Item> items = new ArrayList<>(doc.bindings().size());
    boolean changed = false;
    for (Item item : doc.bindings()) {
      if (item instanceof BindGroup g) {
        List<Bind> src = g.binds();
        List<Bind> binds = null;
        boolean groupChanged = false;
        for (int i = 0, n = src.size(); i < n; i++) {
          Bind b = src.get(i);
          Bind nb = rewriteTop(c, b, wrappers);
          groupChanged |= nb != b;
          if (binds != null) {
            binds.add(nb);
          } else if (nb != b) {
            binds = new ArrayList<>(src.subList(0, i));
            binds.add(nb);
          }
        }
        items.add(groupChanged
            ? new BindGroup(g.rec(), binds == null ? src : List.copyOf(binds)) : item);
        changed |= groupChanged;
      } else {
        items.add(item);
      }
    }
    // See Note [Identity-stable no-op passes] in JstgOpt.
    if (!changed) {
      return doc;
    }
    return new Doc(doc.unit(), doc.module(), doc.requires(), List.copyOf(items),
        doc.constructors(), doc.tycons(), doc.externals(), doc.iface());
  }

  /** One registered wrapper: formal keys plus the body patterns over them. */
  private static final class Wrapper {
    final List<String> formals;
    final List<Pattern> patterns;
    final String directTarget;
    final Ident directFun;
    final List<String> ticks;
    // Non-final: resolution may append the forwarded-to wrapper's frames
    // (see Note [Composed forcing frames]).
    List<Frame> frames;
    // Peeled plain-let layers, outermost first (see Note
    // [Let-stepped strict accumulators]); never composed across links.
    final List<List<Bind>> lets;
    String terminusKey;
    Ident terminusFun;
    int chainHops;
    List<Pattern> resolved;
    List<String> resolvedTicks;

    Wrapper(List<String> formals, List<Pattern> patterns, String directTarget, Ident directFun,
        List<String> ticks, List<Frame> frames, List<List<Bind>> lets) {
      this.formals = formals;
      this.patterns = patterns;
      this.directTarget = directTarget;
      this.directFun = directFun;
      this.ticks = ticks;
      this.frames = frames;
      this.lets = lets;
    }
  }

  /**
   * One transparent forcing case around the redirection: the scrutinee
   * is the formal at {@code scrutFormal}, and the single arm (a
   * binder-free {@code default}, or one {@code data} arm) rebuilds
   * around every retargeted call with the actual scrutinee.
   */
  private static final class Frame {
    final int scrutFormal;
    final String scrutArmKey;
    final Binder caseBinder;
    final AltType caseAltType;
    final String armKind;
    final Ident armCon;
    final List<Binder> armBinders;

    Frame(int scrutFormal, String scrutArmKey, Binder caseBinder, AltType caseAltType,
        String armKind, Ident armCon, List<Binder> armBinders) {
      this.scrutFormal = scrutFormal;
      this.scrutArmKey = scrutArmKey;
      this.caseBinder = caseBinder;
      this.caseAltType = caseAltType;
      this.armKind = armKind;
      this.armCon = armCon;
      this.armBinders = armBinders;
    }
  }

  /**
   * A body pattern: formal {@code index}, arm-binder {@code key}, or a
   * literal argument.
   */
  private sealed interface Pattern permits FormalAt, ArmAt, LitAt, LetAt {
  }

  private record FormalAt(int index) implements Pattern {
  }

  private record ArmAt(String key) implements Pattern {
  }

  /** A peeled plain-let binder (see Note [Let-stepped strict accumulators]). */
  private record LetAt(String key) implements Pattern {
  }

  private record LitAt(LitArg lit) implements Pattern {
  }

  /**
   * Register one top-level binding as a tail-call wrapper when its shape
   * proves the Note [Saturated tail call] contract: a direct application
   * body, or the same redirection behind transparent profiling ticks and
   * at most one single-arm forcing case on a formal scrutinee.
   */
  private static void register(Bind b, Map<String, Integer> topCounts,
      Map<String, Wrapper> wrappers, Set<String> ambiguous, OptCtx ctx) {
    if (!(b.rhs() instanceof Closure cl) || cl.body() == null) {
      return;
    }
    String key = b.binder().id().key();
    // See Note [Saturated tail call]: a key bound twice at top level
    // registers nowhere, however the sibling is shaped.
    if (topCounts.getOrDefault(key, 0) != 1) {
      ambiguous.add(key);
      wrappers.remove(key);
      return;
    }
    if (ambiguous.contains(key) || wrappers.containsKey(key)) {
      return;
    }
    if (cl.args().isEmpty() || !"reentrant".equals(cl.update()) || cl.deadEnd()) {
      return;
    }
    if (!"none".equals(cl.ccs()) && !"dont-care".equals(cl.ccs())) {
      return;
    }
    if (!cl.free().isEmpty()) {
      return;
    }
    // Pre-sized from the formal count (see Note [B3 Opt Pass Throughput]).
    List<String> formals = new ArrayList<>(cl.args().size());
    for (Binder a : cl.args()) {
      if (a == null || a.id() == null || a.id().key() == null) {
        return;
      }
      if (a.id().key().equals(key)) {
        return;
      }
      formals.add(a.id().key());
    }
    Map<String, Integer> formalIndex = new HashMap<>((formals.size() * 2) + 1);
    for (int i = 0; i < formals.size(); i++) {
      formalIndex.putIfAbsent(formals.get(i), i);
    }
    if (formalIndex.size() != formals.size()) {
      return;
    }
    // See Note [Saturated tail call]: profiling ticks are transparent,
    // so they peel off outside-in and re-wrap every retargeted site.
    // See Note [Let-stepped strict accumulators]: plain lets peel the
    // same way for a direct redirection (a let before a forcing case
    // still fails closed, as before).
    List<String> ticks = new ArrayList<>();
    List<List<Bind>> lets = new ArrayList<>();
    Set<String> letKeys = new HashSet<>(formals);
    letKeys.add(key);
    Expr body = cl.body();
    while (true) {
      if (body instanceof TickE t) {
        ticks.add(t.tick());
        body = t.body();
        continue;
      }
      List<Bind> layer = peelPlainLetBinds(body);
      if (layer == null) {
        break;
      }
      if (!addLetKeys(layer, letKeys)) {
        return;
      }
      lets.add(layer);
      body = ((LetE) body).body();
    }
    if (body instanceof App app) {
      registerDirect(key, formals, formalIndex, ticks, lets, letKeys, app, wrappers, ctx);
    } else if (body instanceof CaseE c && lets.isEmpty()) {
      registerFramedChain(key, formals, formalIndex, ticks, c, wrappers, ctx);
    }
  }

  /**
   * The binds of a plain (non-recursive, non-join-point) {@code let}
   * whose binds are all nullary thunks or constructor values — the
   * only layers a retargeted site can rebuild after substitution
   * (see Note [Let-stepped strict accumulators]). Null otherwise.
   */
  private static List<Bind> peelPlainLetBinds(Expr e) {
    if (!(e instanceof LetE l) || l.rec() || l.noEscape()) {
      return null;
    }
    for (Bind b : l.binds()) {
      if (b == null || b.binder() == null || b.binder().id() == null
          || b.binder().id().key() == null) {
        return null;
      }
      if (b.rhs() instanceof Closure cl) {
        if (cl.body() == null || cl.args() == null || !cl.args().isEmpty()) {
          return null;
        }
        // See Note [Local-only capture lists in rebuilt lets]: a
        // peeled thunk may capture locals only, so a stored free
        // list naming a top-level/external (or null) ident keeps
        // the layer from peeling at all.
        if (cl.free() == null) {
          return null;
        }
        for (Ident f : cl.free()) {
          if (f == null || f.key() == null || !f.isLocal()) {
            return null;
          }
        }
      } else if (!(b.rhs() instanceof ConRhs)) {
        return null;
      }
    }
    return l.binds();
  }

  /** Add every bind key of {@code binds} to {@code taken}; false on any repeat. */
  private static boolean addLetKeys(List<Bind> binds, Set<String> taken) {
    for (Bind b : binds) {
      if (!taken.add(b.binder().id().key())) {
        return false;
      }
    }
    return true;
  }

  /**
   * Register a direct redirection body. See Note [Saturated tail call]:
   * the callee must be neither the wrapper itself nor one of the
   * wrapper's own formals.
   */
  private static void registerDirect(String key, List<String> formals,
      Map<String, Integer> formalIndex, List<String> ticks, List<List<Bind>> lets,
      Set<String> letKeys, App app, Map<String, Wrapper> wrappers, OptCtx ctx) {
    if (app.fun() == null || app.fun().key() == null) {
      return;
    }
    String target = app.fun().key();
    if (target.equals(key)) {
      return;
    }
    // See Note [Saturated tail call]: the callee must not be one of the
    // wrapper's own formals. Retargeting {@code w a} to the bare formal
    // would name a binder no call site can see (the {@code unIO}
    // defect: {@code unIO1 = \ds -> ds} is not a redirection).
    if (formalIndex.containsKey(target) || letKeys.contains(target)) {
      return;
    }
    // Pre-sized: one pattern per call argument (see Note [B3 Opt Pass
    // Throughput]).
    List<Pattern> patterns = new ArrayList<>(app.args().size());
    for (Arg arg : app.args()) {
      if (arg instanceof VarArg v) {
        Integer idx = formalIndex.get(v.id().key());
        if (idx != null) {
          patterns.add(new FormalAt(idx));
        } else if (letKeys.contains(v.id().key())) {
          patterns.add(new LetAt(v.id().key()));
        } else {
          return;
        }
      } else if (arg instanceof LitArg l) {
        patterns.add(new LitAt(l));
      } else {
        return;
      }
    }
    ctx.recordMatch(NAME, SAT_TAIL_CALL);
    wrappers.put(key, new Wrapper(List.copyOf(formals), List.copyOf(patterns), target, app.fun(),
        List.copyOf(ticks), List.of(), List.copyOf(lets)));
  }

  /**
   * Register a redirection behind chained transparent forcing cases:
   * each frame is a single binder-free {@code default} arm, or one
   * {@code data} arm, whose scrutinee is a nullary force of a formal or
   * of an earlier frame's arm binder (a strict worker unboxing nested
   * constructors before the tail call). All case binders and arm binders
   * across the chain must be pairwise distinct and disjoint from the
   * formals; the target must name neither a formal nor any arm binder
   * (the same out-of-scope leak as the {@code unIO} defect). Fails closed
   * on any other scrutinee shape. See Note [Saturated tail call] and
   * Note [Chained forcing frames]. Profiling ticks between frames, or
   * before the final redirection, peel into the wrapper ticks in
   * evaluation order (see Note [Ticked forcing frames]).
   */
  private static void registerFramedChain(String key, List<String> formals,
      Map<String, Integer> formalIndex, List<String> ticks, CaseE first,
      Map<String, Wrapper> wrappers, OptCtx ctx) {
    List<Frame> frames = new ArrayList<>();
    Set<String> armKeys = new HashSet<>();
    Set<String> caseKeys = new HashSet<>();
    // See Note [Ticked forcing frames]: outer ticks first, then the
    // ticks peeled between each frame and before the redirection.
    List<String> allTicks = new ArrayList<>(ticks);
    Expr body = first;
    while (true) {
      while (body instanceof TickE t) {
        allTicks.add(t.tick());
        body = t.body();
      }
      if (!(body instanceof CaseE c)) {
        break;
      }
      if (c.alts().size() != 1) {
        return;
      }
      Alt arm = c.alts().get(0);
      boolean isDefault = "default".equals(arm.c()) && arm.binders().isEmpty();
      boolean isUnbox = "data".equals(arm.c()) && arm.con() != null;
      if (!isDefault && !isUnbox) {
        return;
      }
      if (!(c.scrut() instanceof App s) || !s.args().isEmpty() || s.fun() == null) {
        return;
      }
      Integer scrutIdx = formalIndex.get(s.fun().key());
      String scrutArmKey = null;
      if (scrutIdx == null) {
        if (!armKeys.contains(s.fun().key())) {
          return;
        }
        scrutArmKey = s.fun().key();
        scrutIdx = -1;
      }
      String caseKey = c.binder().id().key();
      if (formalIndex.containsKey(caseKey) || armKeys.contains(caseKey)
          || !caseKeys.add(caseKey)) {
        return;
      }
      for (Binder ab : arm.binders()) {
        if (ab == null || ab.id() == null || ab.id().key() == null) {
          return;
        }
        if (!armKeys.add(ab.id().key()) || formalIndex.containsKey(ab.id().key())
            || ab.id().key().equals(caseKey) || caseKeys.contains(ab.id().key())) {
          return;
        }
      }
      frames.add(new Frame(scrutIdx, scrutArmKey, c.binder(), c.altType(), arm.c(), arm.con(),
          List.copyOf(arm.binders())));
      body = arm.rhs();
    }
    // See Note [Let-stepped strict accumulators]: plain lets (and
    // ticks) between the last frame and the redirection peel the
    // same way, with binder keys disjoint from formals, frame
    // binders, and the wrapper key.
    List<List<Bind>> lets = new ArrayList<>();
    Set<String> letKeys = new HashSet<>(formalIndex.keySet());
    letKeys.add(key);
    letKeys.addAll(armKeys);
    letKeys.addAll(caseKeys);
    while (true) {
      if (body instanceof TickE t) {
        allTicks.add(t.tick());
        body = t.body();
        continue;
      }
      List<Bind> layer = peelPlainLetBinds(body);
      if (layer == null) {
        break;
      }
      if (!addLetKeys(layer, letKeys)) {
        return;
      }
      lets.add(layer);
      body = ((LetE) body).body();
    }
    if (frames.isEmpty() || !(body instanceof App app) || app.fun() == null) {
      return;
    }
    String target = app.fun().key();
    if (target.equals(key) || formalIndex.containsKey(target) || armKeys.contains(target)
        || letKeys.contains(target)) {
      return;
    }
    List<Pattern> patterns = new ArrayList<>(app.args().size());
    for (Arg arg : app.args()) {
      if (arg instanceof VarArg v) {
        Integer idx = formalIndex.get(v.id().key());
        if (idx != null) {
          patterns.add(new FormalAt(idx));
        } else if (armKeys.contains(v.id().key())) {
          patterns.add(new ArmAt(v.id().key()));
        } else if (letKeys.contains(v.id().key())) {
          patterns.add(new LetAt(v.id().key()));
        } else {
          return;
        }
      } else if (arg instanceof LitArg l) {
        patterns.add(new LitAt(l));
      } else {
        return;
      }
    }
    ctx.recordMatch(NAME, SAT_TAIL_CALL);
    wrappers.put(key, new Wrapper(List.copyOf(formals), List.copyOf(patterns), target, app.fun(),
        List.copyOf(allTicks), List.copyOf(frames), List.copyOf(lets)));
  }

  /**
   * Resolve every registered wrapper to its external terminus with
   * composed patterns. Wrappers whose chain cycles or ends at a local
   * non-wrapper register nowhere. See Note [Saturated tail call].
   */
  private static void resolveAll(Map<String, Bind> tops, Map<String, Wrapper> wrappers) {
    // Pre-sized: at most every wrapper drops (see Note [B3 Opt Pass
    // Throughput]).
    List<String> drop = new ArrayList<>(wrappers.size());
    for (Map.Entry<String, Wrapper> e : wrappers.entrySet()) {
      if (resolveOne(e.getKey(), tops, wrappers, new HashSet<>()) == null) {
        drop.add(e.getKey());
      }
    }
    for (String key : drop) {
      wrappers.remove(key);
    }
  }

  /**
   * Compose {@code next}'s resolved terminus patterns over {@code w}'s
   * patterns (see Note [Composed forcing frames]). Formal patterns
   * substitute through {@code w}'s pattern at the same index (bounds
   * checked), literal patterns pass through, and arm patterns name
   * {@code next}'s appended frames verbatim. Returns null (fail closed)
   * on any out-of-range formal index or unknown pattern shape.
   */
  private static List<Pattern> composeResolvedPatterns(Wrapper w, Wrapper next) {
    // Pre-sized: one composed pattern per resolved terminus pattern
    // (see Note [B3 Opt Pass Throughput]).
    List<Pattern> composed = new ArrayList<>(next.resolved.size());
    for (Pattern p : next.resolved) {
      if (p instanceof FormalAt f) {
        if (f.index() < 0 || f.index() >= w.patterns.size()) {
          return null;
        }
        composed.add(w.patterns.get(f.index()));
      } else if (p instanceof LitAt l) {
        composed.add(l);
      } else if (p instanceof ArmAt a) {
        composed.add(a);
      } else if (p instanceof LetAt) {
        // See Note [Let-stepped strict accumulators]: chaining
        // through a let-stepped link never composes; fail closed.
        // (A FormalAt above may still resolve to this wrapper's own
        // LetAt pattern, rebuilt by this wrapper's lets.)
        return null;
      } else {
        return null;
      }
    }
    return List.copyOf(composed);
  }

  /**
   * Compose {@code w}'s frames with {@code next}'s appended frames,
   * outermost first (see Note [Composed forcing frames]). Each appended
   * frame's formal scrutinee remaps through {@code w}'s patterns; an
   * arm-sourced scrutinee stays arm-sourced. Returns null (fail closed)
   * when a case/arm binder key repeats across the composed chain, a
   * remapped scrutinee index is out of range, or a literal pattern
   * feeds a scrutinee formal.
   */
  private static List<Frame> composeFrames(Wrapper w, Wrapper next) {
    List<Frame> frames = new ArrayList<>(w.frames.size() + next.frames.size());
    frames.addAll(w.frames);
    Set<String> bound = new HashSet<>();
    for (Frame f : w.frames) {
      bound.add(f.caseBinder.id().key());
      for (Binder ab : f.armBinders) {
        bound.add(ab.id().key());
      }
    }
    // See Note [Let-stepped strict accumulators]: an appended frame
    // binder must not shadow this wrapper's rebuilt let binders.
    for (List<Bind> layer : w.lets) {
      for (Bind b : layer) {
        bound.add(b.binder().id().key());
      }
    }
    for (Frame nf : next.frames) {
      if (!bound.add(nf.caseBinder.id().key())) {
        return null;
      }
      for (Binder ab : nf.armBinders) {
        if (!bound.add(ab.id().key())) {
          return null;
        }
      }
      int scrutFormal = nf.scrutFormal;
      String scrutArmKey = nf.scrutArmKey;
      if (scrutArmKey == null) {
        if (scrutFormal < 0 || scrutFormal >= w.patterns.size()) {
          return null;
        }
        Pattern sp = w.patterns.get(scrutFormal);
        if (sp instanceof FormalAt fa) {
          scrutFormal = fa.index();
        } else if (sp instanceof ArmAt aa) {
          scrutArmKey = aa.key();
          scrutFormal = -1;
        } else {
          // A literal scrutinee has no frame shape to rebuild; fail closed.
          return null;
        }
      }
      frames.add(new Frame(scrutFormal, scrutArmKey, nf.caseBinder, nf.caseAltType,
          nf.armKind, nf.armCon, nf.armBinders));
    }
    return List.copyOf(frames);
  }

  private static Wrapper resolveOne(String key, Map<String, Bind> tops,
      Map<String, Wrapper> wrappers, Set<String> visiting) {
    Wrapper w = wrappers.get(key);
    if (w == null) {
      return null;
    }
    if (w.resolved != null) {
      return w;
    }
    // See Note [Bounded saturated chains]: cap recursion depth so an
    // over-long chain fails closed instead of overflowing the stack.
    if (visiting.size() >= MAX_CHAIN_HOPS) {
      return null;
    }
    if (!visiting.add(key)) {
      return null;
    }
    try {
      // See Note [Framed forwarding through plain wrappers]: a framed
      // wrapper resolves to an external terminus directly, or by
      // forwarding through another local wrapper, plain or framed; a
      // framed link's frames compose after this wrapper's own (see
      // Note [Composed forcing frames]). A chain ending at a local
      // non-wrapper still fails closed.
      if (!w.frames.isEmpty()) {
        if (!tops.containsKey(w.directTarget)) {
          w.terminusKey = w.directTarget;
          w.terminusFun = w.directFun;
          w.chainHops = 1;
          w.resolved = w.patterns;
          w.resolvedTicks = w.ticks;
          return w;
        }
        Wrapper next = resolveOne(w.directTarget, tops, wrappers, visiting);
        if (next == null || next.resolved == null || next.terminusFun == null
            || next.resolvedTicks == null) {
          return null;
        }
        if (w.patterns.size() != next.formals.size()) {
          return null;
        }
        int hops = 1 + next.chainHops;
        if (hops > MAX_CHAIN_HOPS) {
          return null;
        }
        // Compose the next link's resolved patterns and frames over
        // this wrapper (see Note [Composed forcing frames]).
        List<Pattern> composed = composeResolvedPatterns(w, next);
        List<Frame> frames = composed == null ? null : composeFrames(w, next);
        if (composed == null || frames == null) {
          return null;
        }
        List<String> ticks = new ArrayList<>(w.ticks.size() + next.resolvedTicks.size());
        ticks.addAll(w.ticks);
        ticks.addAll(next.resolvedTicks);
        w.terminusKey = next.terminusKey;
        w.terminusFun = next.terminusFun;
        w.chainHops = hops;
        w.resolved = composed;
        w.resolvedTicks = List.copyOf(ticks);
        w.frames = frames;
        return w;
      }
      if (!tops.containsKey(w.directTarget)) {
        w.terminusKey = w.directTarget;
        w.terminusFun = w.directFun;
        w.chainHops = 1;
        w.resolved = w.patterns;
        w.resolvedTicks = w.ticks;
        return w;
      }
      Wrapper next = resolveOne(w.directTarget, tops, wrappers, visiting);
      if (next == null || next.resolved == null || next.terminusFun == null
          || next.resolvedTicks == null) {
        return null;
      }
      if (w.patterns.size() != next.formals.size()) {
        return null;
      }
      // See Note [Bounded saturated chains]: composed hop distance bound
      // (order-independent, unlike the recursion-depth cap alone).
      int hops = 1 + next.chainHops;
      if (hops > MAX_CHAIN_HOPS) {
        return null;
      }
      // Compose over the next link's RESOLVED (terminus) patterns, not
      // its one-hop patterns, so multi-hop plain chains land on the
      // terminus arity; a framed link's frames append (see Note
      // [Composed forcing frames]).
      List<Pattern> composed = composeResolvedPatterns(w, next);
      List<Frame> frames = composed == null ? null : composeFrames(w, next);
      if (composed == null || frames == null) {
        return null;
      }
      // Pre-sized for the concatenation (see Note [B3 Opt Pass Throughput]).
      List<String> ticks = new ArrayList<>(w.ticks.size() + next.resolvedTicks.size());
      ticks.addAll(w.ticks);
      ticks.addAll(next.resolvedTicks);
      w.terminusKey = next.terminusKey;
      w.terminusFun = next.terminusFun;
      w.chainHops = hops;
      w.resolved = composed;
      w.resolvedTicks = List.copyOf(ticks);
      w.frames = frames;
      return w;
    } finally {
      visiting.remove(key);
    }
  }

  private static Bind rewriteTop(OptCtx ctx, Bind b, Map<String, Wrapper> wrappers) {
    if (!(b.rhs() instanceof Closure cl) || cl.body() == null) {
      return b;
    }
    Set<String> shadowed = new HashSet<>();
    for (Binder a : cl.args()) {
      shadowed.add(a.id().key());
    }
    Expr body = rewriteExpr(ctx, cl.body(), wrappers, shadowed);
    if (body == cl.body()) {
      return b;
    }
    return new Bind(b.binder(), new Closure(cl.update(), cl.ccs(), cl.free(), cl.args(), body,
        cl.typeReps(), cl.deadEnd()));
  }

  private static Expr rewriteExpr(
      OptCtx ctx, Expr e, Map<String, Wrapper> wrappers, Set<String> shadowed) {
    if (e instanceof App a) {
      Wrapper w = wrappers.get(a.fun().key());
      if (w != null && w.resolved != null && w.resolvedTicks != null && w.terminusFun != null
          && a.args().size() == w.formals.size()
          && !shadowed.contains(a.fun().key()) && !shadowed.contains(w.terminusKey)) {
        ctx.recordMatch(NAME, SAT_TAIL_CALL);
        // Pre-sized: one actual per resolved pattern (see Note [B3 Opt Pass
        // Throughput]).
        List<Arg> actuals = new ArrayList<>(w.resolved.size());
        boolean ok = true;
        for (Pattern p : w.resolved) {
          if (p instanceof FormalAt f) {
            if (f.index() < 0 || f.index() >= a.args().size()) {
              ok = false;
              break;
            }
            actuals.add(a.args().get(f.index()));
          } else if (p instanceof ArmAt at) {
            Ident id = armIdent(w, at.key());
            if (id == null) {
              ok = false;
              break;
            }
            actuals.add(new VarArg(id));
          } else if (p instanceof LetAt lt) {
            Ident id = letIdent(w, lt.key());
            if (id == null) {
              ok = false;
              break;
            }
            actuals.add(new VarArg(id));
          } else if (p instanceof LitAt l) {
            actuals.add(l.lit());
          } else {
            ok = false;
            break;
          }
        }
        Expr rebuilt = ok ? rebuildSite(w, a.args(), actuals) : null;
        if (rebuilt != null) {
          ctx.recordRewrite(NAME, SAT_TAIL_CALL);
          return rebuilt;
        }
      }
      return e;
    } else if (e instanceof CaseE c) {
      Expr scrut = rewriteExpr(ctx, c.scrut(), wrappers, shadowed);
      // At most the case binder is added (see Note [B3 Opt Pass
      // Throughput]).
      List<String> added = new ArrayList<>(1);
      if (shadowed.add(c.binder().id().key())) {
        added.add(c.binder().id().key());
      }
      // Lazy alt list: unchanged case nodes share the input list instead
      // of paying one ArrayList plus one copy per visited case.
      List<Alt> alts = null;
      boolean altChanged = scrut != c.scrut();
      for (int i = 0; i < c.alts().size(); i++) {
        Alt a = c.alts().get(i);
        // Pre-sized from the alternative binder count (see Note [B3 Opt
        // Pass Throughput]).
        List<String> altAdded = new ArrayList<>(a.binders().size());
        for (Binder b : a.binders()) {
          if (shadowed.add(b.id().key())) {
            altAdded.add(b.id().key());
          }
        }
        Expr rhs = rewriteExpr(ctx, a.rhs(), wrappers, shadowed);
        shadowed.removeAll(altAdded);
        if (rhs != a.rhs()) {
          if (alts == null) {
            alts = new ArrayList<>(c.alts());
          }
          alts.set(i, new Alt(a.c(), a.con(), a.lit(), a.binders(), rhs));
          altChanged = true;
        }
      }
      shadowed.removeAll(added);
      if (!altChanged) {
        return e;
      }
      return new CaseE(scrut, c.binder(), c.altType(),
          alts == null ? c.alts() : List.copyOf(alts));
    } else if (e instanceof LetE l) {
      // See Note [Shared shadow set in saturated-tail-call rewrite]:
      // recursive right-hand sides see the group keys, the body always
      // does — the same split the old copies described, without copying.
      // Lazy bind list: unchanged lets share the input list (see Note [B3
      // Opt Pass Throughput]).
      List<Bind> src = l.binds();
      List<Bind> binds = null;
      boolean bindChanged = false;
      boolean[] rhsAdded = l.rec() ? scopePushBinds(shadowed, l.binds()) : null;
      try {
        for (int i = 0, n = src.size(); i < n; i++) {
          Bind b = src.get(i);
          Bind nb = rewriteBindNested(ctx, b, wrappers, shadowed);
          bindChanged |= nb != b;
          if (binds != null) {
            binds.add(nb);
          } else if (nb != b) {
            binds = new ArrayList<>(src.subList(0, i));
            binds.add(nb);
          }
        }
      } finally {
        if (rhsAdded != null) {
          scopePopBinds(shadowed, l.binds(), rhsAdded);
        }
      }
      boolean[] bodyAdded = scopePushBinds(shadowed, l.binds());
      Expr body;
      try {
        body = rewriteExpr(ctx, l.body(), wrappers, shadowed);
      } finally {
        scopePopBinds(shadowed, l.binds(), bodyAdded);
      }
      if (!bindChanged && body == l.body()) {
        return e;
      }
      return new LetE(l.noEscape(), l.rec(),
          binds == null ? l.binds() : List.copyOf(binds), body);
    } else if (e instanceof TickE t) {
      Expr body = rewriteExpr(ctx, t.body(), wrappers, shadowed);
      if (body == t.body()) {
        return e;
      }
      return new TickE(t.tick(), body);
    }
    return e;
  }

  /**
   * Look up one forcing-frame arm binder by key. Returns null (fail
   * closed) when the key is not an arm binder of the wrapper.
   */
  private static Ident armIdent(Wrapper w, String key) {
    for (Frame f : w.frames) {
      for (Binder ab : f.armBinders) {
        if (ab.id().key().equals(key)) {
          return ab.id();
        }
      }
    }
    return null;
  }

  /**
   * Rebuild one retargeted site: the direct terminus call, wrapped in
   * the forcing case with the actual scrutinee and in the peeled ticks
   * in order. The scrutinee actual comes from the saturated site
   * arguments at the scrutinee formal position (the rebuilt call
   * arguments follow the redirection's own argument order, which is a
   * different index space). Returns null (fail closed) when a
   * substituted actual would be captured by the rebuilt binders or the
   * scrutinee actual is not a plain argument. The scrutinee itself sits
   * outside the rebuilt binders, so it needs no capture guard. See Note
   * [Saturated tail call].
   */
  private static Expr rebuildSite(Wrapper w, List<Arg> siteArgs, List<Arg> actuals) {
    App call = new App(w.terminusFun, List.copyOf(actuals));
    // See Note [Let-stepped strict accumulators]: a site actual naming
    // a rebuilt let binder would be captured by the rebuilt lets.
    Set<String> letKeys = new HashSet<>();
    for (List<Bind> layer : w.lets) {
      for (Bind b : layer) {
        letKeys.add(b.binder().id().key());
      }
    }
    for (Arg a : siteArgs) {
      if (a instanceof VarArg v && letKeys.contains(v.id().key())) {
        return null;
      }
    }
    Expr withLets = wrapLets(w, siteArgs, call);
    if (withLets == null) {
      return null;
    }
    if (w.frames.isEmpty()) {
      return rewrapTicks(w, withLets);
    }
    Set<String> bound = new HashSet<>();
    for (Frame f : w.frames) {
      bound.add(f.caseBinder.id().key());
      for (Binder ab : f.armBinders) {
        bound.add(ab.id().key());
      }
    }
    // Only actuals substituted for wrapper formals can capture: actuals
    // rebuilt from the frames' own arm binders already name them.
    for (int i = 0; i < actuals.size(); i++) {
      if (w.resolved.get(i) instanceof FormalAt && actuals.get(i) instanceof VarArg v
          && bound.contains(v.id().key())) {
        return null;
      }
    }
    // See Note [Chained forcing frames]: rebuild inside-out. A frame
    // whose scrutinee is an earlier arm binder forces that binder (in
    // scope under the enclosing rebuilt arm); a formal-sourced frame's
    // scrutinee sits under every enclosing frame, so its actual must
    // not be captured by any enclosing rebuilt binder.
    Expr out = withLets;
    for (int i = w.frames.size() - 1; i >= 0; i--) {
      Frame f = w.frames.get(i);
      Expr scrut;
      if (f.scrutArmKey != null) {
        Ident aid = armIdent(w, f.scrutArmKey);
        if (aid == null) {
          return null;
        }
        scrut = new App(aid, List.of());
      } else {
        if (f.scrutFormal < 0 || f.scrutFormal >= siteArgs.size()) {
          return null;
        }
        Arg scrutArg = siteArgs.get(f.scrutFormal);
        if (scrutArg instanceof LitArg l) {
          scrut = new LitE(l.lit());
        } else if (scrutArg instanceof VarArg v) {
          for (int j = 0; j < i; j++) {
            Frame enc = w.frames.get(j);
            if (enc.caseBinder.id().key().equals(v.id().key())) {
              return null;
            }
            for (Binder ab : enc.armBinders) {
              if (ab.id().key().equals(v.id().key())) {
                return null;
              }
            }
          }
          scrut = new App(v.id(), List.of());
        } else {
          return null;
        }
      }
      Alt arm = new Alt(f.armKind, f.armCon, null, f.armBinders, out);
      out = new CaseE(scrut, f.caseBinder, f.caseAltType, List.of(arm));
    }
    return rewrapTicks(w, out);
  }

  /**
   * Look up one peeled let binder by key. Returns null (fail closed)
   * when the key is not a let binder of the wrapper (see Note
   * [Let-stepped strict accumulators]).
   */
  private static Ident letIdent(Wrapper w, String key) {
    for (List<Bind> layer : w.lets) {
      for (Bind b : layer) {
        if (b.binder().id().key().equals(key)) {
          return b.binder().id();
        }
      }
    }
    return null;
  }

  /**
   * Rebuild the peeled plain lets around {@code out}, innermost layer
   * first, substituting formals and arm binders by the site actuals
   * in every thunk body / constructor field (see Note
   * [Let-stepped strict accumulators]). Returns null (fail closed)
   * on any substitution refusal or unpeelable right-hand side.
   */
  private static Expr wrapLets(Wrapper w, List<Arg> siteArgs, Expr out) {
    if (w.lets.isEmpty()) {
      return out;
    }
    Map<String, Arg> sub = new HashMap<>((w.formals.size() * 2) + 1);
    for (int i = 0; i < w.formals.size(); i++) {
      sub.put(w.formals.get(i), siteArgs.get(i));
    }
    for (Frame f : w.frames) {
      for (Binder ab : f.armBinders) {
        Ident id = armIdent(w, ab.id().key());
        if (id == null) {
          return null;
        }
        sub.put(ab.id().key(), new VarArg(id));
      }
    }
    Expr result = out;
    for (int li = w.lets.size() - 1; li >= 0; li--) {
      List<Bind> binds = new ArrayList<>(w.lets.get(li).size());
      for (Bind b : w.lets.get(li)) {
        Rhs rhs = substRhs(b.rhs(), sub);
        if (rhs == null) {
          return null;
        }
        binds.add(new Bind(b.binder(), rhs));
      }
      result = new LetE(false, false, List.copyOf(binds), result);
    }
    return result;
  }

  /**
   * Substitute {@code sub} in one peeled let right-hand side: a
   * nullary thunk body through {@link Substitution} (its stored free
   * list remaps through {@link #rebuildFreeList}, dropping
   * literal-substituted and non-local keys), or
   * constructor fields argument-for-argument. Null (fail closed) on
   * any other shape or a substitution refusal.
   */
  private static Rhs substRhs(Rhs rhs, Map<String, Arg> sub) {
    if (rhs instanceof Closure cl) {
      if (cl.body() == null || cl.args() == null || !cl.args().isEmpty()) {
        return null;
      }
      Expr body = Substitution.apply(sub, cl.body());
      if (body == null) {
        return null;
      }
      // See Note [Local-only capture lists in rebuilt lets]: the
      // rebuilt capture list names locals only, deduplicated.
      List<Ident> free = rebuildFreeList(cl.free(), sub);
      if (free == null) {
        return null;
      }
      return new Closure(cl.update(), cl.ccs(), free, cl.args(), body,
          cl.typeReps(), cl.deadEnd());
    }
    if (rhs instanceof ConRhs cr) {
      List<Arg> args = new ArrayList<>(cr.args().size());
      for (Arg a : cr.args()) {
        Arg r = a instanceof VarArg v ? sub.getOrDefault(v.id().key(), a) : a;
        args.add(r);
      }
      return new ConRhs(cr.ccs(), cr.con(), List.copyOf(args), cr.ticks());
    }
    return null;
  }

  /**
   * Remap one peeled thunk's stored free list through the site
   * substitution for the rebuilt closure at a retargeted site. See
   * Note [Local-only capture lists in rebuilt lets]: an unsubstituted
   * entry passes through, a literal-substituted entry drops out, a
   * variable-substituted entry follows its actual, and any resulting
   * non-local (top-level/external) ident drops out as well — the
   * substituted body references that binding directly and needs no
   * capture slot for it. Duplicate keys (two formals substituted by
   * the same actual) collapse to their first occurrence. Returns
   * null (fail closed) on a null ident, a null key, or a variable
   * actual carrying a null ident, so the caller keeps the site's
   * original call instead of rebuilding a malformed capture list.
   */
  private static List<Ident> rebuildFreeList(List<Ident> stored, Map<String, Arg> sub) {
    if (stored == null) {
      return List.of();
    }
    List<Ident> free = new ArrayList<>(stored.size());
    Set<String> seen = new HashSet<>(stored.size() * 2 + 1);
    for (Ident id : stored) {
      if (id == null || id.key() == null) {
        return null;
      }
      Arg a = sub.get(id.key());
      Ident cand;
      if (a == null) {
        cand = id;
      } else if (a instanceof VarArg v) {
        if (v.id() == null || v.id().key() == null) {
          return null;
        }
        cand = v.id();
      } else {
        // A literal substitution consumes the capture entirely.
        continue;
      }
      if (!cand.isLocal()) {
        continue;
      }
      if (seen.add(cand.key())) {
        free.add(cand);
      }
    }
    return List.copyOf(free);
  }

  /** Re-wrap the peeled profiling ticks outside a retargeted site. */
  private static Expr rewrapTicks(Wrapper w, Expr out) {
    for (int i = w.resolvedTicks.size() - 1; i >= 0; i--) {
      out = new TickE(w.resolvedTicks.get(i), out);
    }
    return out;
  }

  private static Bind rewriteBindNested(
      OptCtx ctx, Bind b, Map<String, Wrapper> wrappers, Set<String> shadowed) {
    if (!(b.rhs() instanceof Closure cl) || cl.body() == null) {
      return b;
    }
    // Formals push onto the shared shadow set for the body, then
    // restore (see Note [Shared shadow set in saturated-tail-call
    // rewrite]).
    boolean[] added = scopePushBinderKeys(shadowed, cl.args());
    Expr body;
    try {
      body = rewriteExpr(ctx, cl.body(), wrappers, shadowed);
    } finally {
      scopePopBinderKeys(shadowed, cl.args(), added);
    }
    if (body == cl.body()) {
      return b;
    }
    return new Bind(b.binder(), new Closure(cl.update(), cl.ccs(), cl.free(), cl.args(), body,
        cl.typeReps(), cl.deadEnd()));
  }

}
