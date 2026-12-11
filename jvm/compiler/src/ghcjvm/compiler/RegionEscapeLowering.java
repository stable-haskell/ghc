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
import ghcjvm.compiler.Jstg.ConRhs;
import ghcjvm.compiler.Jstg.Constructor;
import ghcjvm.compiler.Jstg.Doc;
import ghcjvm.compiler.Jstg.Expr;
import ghcjvm.compiler.Jstg.Ident;
import ghcjvm.compiler.Jstg.Item;
import ghcjvm.compiler.Jstg.LetE;
import ghcjvm.compiler.Jstg.Lit;
import ghcjvm.compiler.Jstg.LitArg;
import ghcjvm.compiler.Jstg.LitE;
import ghcjvm.compiler.Jstg.OpE;
import ghcjvm.compiler.Jstg.Rep;
import ghcjvm.compiler.Jstg.TickE;
import ghcjvm.compiler.Jstg.VarArg;
import java.util.ArrayList;
import java.util.Collections;
import java.util.IdentityHashMap;
import java.util.LinkedHashMap;
import java.util.LinkedHashSet;
import java.util.List;
import java.util.Map;
import java.util.Set;
import java.util.function.Predicate;

/**
 * Wave 17-2: JSTG region escape analysis and constructor/closure
 * virtualization (TODO line 67).
 *
 * <p>Scalar-replaces non-escaping {@code Con} values and join-carried
 * constructor state into typed JVM locals at the JSTG level, before
 * {@link Codegen} emission. All analysis and rewriting here is pure JSTG;
 * {@code Codegen} runs the document-level rewrite once per compilation
 * ({@link #rewriteDoc}, before its admission/purity/SCC/budget pre-passes)
 * when {@link #isEnabled}.
 *
 * <p><b>What is virtualized.</b> Three cooperating rewrites, applied in
 * order at every {@code let}:
 *
 * <ol>
 *   <li>{@code inlineLocalClosures}: a non-recursive escaping-let function
 *   that is only ever called saturated locally (never as a value, never
 *   under a nested closure, within a node budget) is beta-reduced at each
 *   call site and its bind dropped. This removes the closure value and
 *   exposes constructor shapes to the passes below.</li>
 *   <li>{@code scalarizeJoins}: a {@code noEscape} join formal of lifted
 *   type whose every jump passes a known word-only constructor (resolved
 *   through dominating {@code let x = Con} wrappers, mixed constructors of
 *   one family allowed — the phi-merge) and whose every use is a
 *   cooperating algebraic case or a self-forward is split into
 *   {@code (tag#, w0#, ...)} formals. Jumps splice field arguments;
 *   scrutinies become primitive tag dispatches with pattern variables bound
 *   straight from the field formals.</li>
 *   <li>{@code foldLetCons} / {@code foldConCases}: {@code let x = Con} (or
 *   a literal {@code ConE} scrutinee) of statically known constructor with
 *   every use a matching case scrutiny folds the constructor away
 *   ({@code VIRTUAL}: zero heap bytes); a single remaining whole-value use
 *   is sunk to a fresh {@code ConE} materialization with the exact
 *   constructor charge at that site ({@code SINKABLE}). Shared nullary
 *   constructors never heap-allocate, so only dead (zero-use) nullary
 *   lets fold; live nullary uses keep the legacy static load.</li>
 * </ol>
 *
 * <p><b>Scope bounds (V1, fail-closed).</b> Join scalarization supports
 * word-lane fields only ({@code <= 8} words), nullary jumps included; a
 * jumping constructor with a reference field refuses that formal.
 * Let-bound folding supports words and references ({@code <= 8} each) by
 * substitution for heap-allocating constructors carrying a live value
 * (a variable field), plus all-literal constructors whose every use is a
 * foldable scrutiny (w279-s2c, {@code case-only-constant}): live nullary
 * and whole-value-escaping constant uses keep the legacy static load and
 * W12-5 charge coalescing, which own exactly those shapes. A formal or
 * binding with
 * any escaping use (returned as a {@code Closure}, stored into a heap field
 * via a call argument, captured by a nested closure, called as a function,
 * mentioned under a nested closure) refuses and keeps the legacy
 * allocation. Recursion, shadowing hazards, arity mismatches, and binder
 * capture all refuse. When disabled ({@code -Dghcjvm.regionEscape=false}),
 * or on any internal inconsistency, the input is returned unchanged.
 *
 * <p><b>Why INV-STACK-001/002/003 hold.</b> The rewrites produce ordinary
 * JSTG in which no virtual state exists: join-carried state becomes
 * ordinary scalar formals (spilled to the explicit Haskell stack by the
 * existing frame machinery at every safe point exactly like any other
 * local), folded constructors vanish, and sunk materializations are
 * ordinary {@code ConE} allocations lowered with full frame support. A
 * virtualized value therefore never exists solely in Java locals across a
 * suspending call ({@code status != Abi.RETURN}): at every safe point the
 * live Haskell state is either an ordinary spilled local or a heap
 * {@code Closure}. Fuel-yield suspension with live scalarized state is
 * covered by {@code Wave17RegionEscapeCheck} test 3.
 *
 * <p>Note [B3 region-escape fold gates]
 * ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
 * Two compile-time gates keep constructor-free scopes off the fold paths
 * without changing any verdict. First, {@link #rewriteLet} skips
 * {@link #foldLetCons} when the group binds no {@code ConRhs} (that pass
 * can only fire on {@code ConRhs} binds: with none it returns its input
 * unchanged and records no stats) and skips {@link #foldConCases} when no
 * {@code ConE} node is reachable without crossing a nested {@code
 * Closure} boundary (the only rewrite that pass performs folds a {@code
 * case ConE} scrutinee, and it never descends into nested closures, so an
 * absent {@code ConE} means zero folds and unchanged output). Second,
 * {@link #foldLetCons} counts the whole group once up front: while no
 * fold or sink has fired, each per-binding {@code scopeOverBudget} scope
 * is a structural sub-scope of the original group (later binds plus the
 * still-unrewritten body share the very same nodes), so a group already
 * within budget passes every per-binding check without recounting. The
 * first rewrite that fires resumes exact per-binding accounting, so the
 * emitted documents and all {@link Stats} are identical with or without
 * the gates.
 */
public final class RegionEscapeLowering {
  private RegionEscapeLowering() {}

  /**
   * Master switch, on by default: {@code -Dghcjvm.regionEscape=false} keeps
   * every constructor boxed (legacy allocation). Read dynamically on every
   * hook so harnesses can A/B both modes in one JVM.
   */
  public static boolean isEnabled() {
    return Boolean.parseBoolean(System.getProperty("ghcjvm.regionEscape", "true"));
  }

  /** Classification of one constructor binding or join formal. */
  public enum Outcome {
    /** Every use cooperates: the constructor never materializes. */
    VIRTUAL,
    /** One cold whole-value escape: materialize exactly there. */
    SINKABLE,
    /** Any other shape: keep the legacy boxed allocation. */
    ESCAPING
  }

  /** Outcome plus a short machine-readable reason, for tests. */
  public record Decision(Outcome outcome, String reason) {}

  /** Per-hook rewrite counters (drained by tests via {@link #drainStats}). */
  public record Stats(long foldedLets, long sunkLets, long foldedConCases, long scalarizedJoins,
      long scalarizedParams, long inlinedClosures) {
    static Stats zero() {
      return new Stats(0, 0, 0, 0, 0, 0);
    }
  }

  private static final Object STATS_LOCK = new Object();
  private static Stats accumulated = Stats.zero();

  /** Atomically take and reset the accumulated rewrite counters. */
  public static Stats drainStats() {
    synchronized (STATS_LOCK) {
      Stats out = accumulated;
      accumulated = Stats.zero();
      return out;
    }
  }

  private static void addStats(long foldedLets, long sunkLets, long foldedConCases,
      long scalarizedJoins, long scalarizedParams, long inlinedClosures) {
    synchronized (STATS_LOCK) {
      accumulated = new Stats(accumulated.foldedLets() + foldedLets,
          accumulated.sunkLets() + sunkLets, accumulated.foldedConCases() + foldedConCases,
          accumulated.scalarizedJoins() + scalarizedJoins,
          accumulated.scalarizedParams() + scalarizedParams,
          accumulated.inlinedClosures() + inlinedClosures);
    }
  }

  /**
   * Field bounds (w279-s2c: widened {@code 4 -> 8} so Tuple5-8 and wide
   * word constructors scalarize; folding substitutes fields directly and
   * join scalarization expands at most 8 lanes, well within the register
   * banks). Shapes beyond 8 per lane keep the legacy allocation.
   */
  static final int MAX_WORD_FIELDS = 8;
  /** Field bounds for let-bound folding (references substitute cleanly). */
  static final int MAX_REF_FIELDS = 8;
  /**
   * Total-field PEA bound (w280-s2c: single source of truth, shared with
   * {@code HotMethodOutliner}): a scalarizable shape carries at most 8
   * words and 8 refs and at most 16 fields in total, so every shape a
   * helper is minted for is one this pass can actually virtualize.
   */
  static final int MAX_PEA_TOTAL_FIELDS = MAX_WORD_FIELDS + MAX_REF_FIELDS;
  /** Closure-inlining budgets: body nodes and saturated call sites. */
  static final int MAX_INLINE_NODES = 24;
  static final int MAX_INLINE_SITES = 4;
  /**
   * V1 rewrite scope budget (JSTG nodes). Codegen's method-size and
   * block-splitting accounting runs on the rewritten shape; huge scopes
   * (wide switches with their own size management) keep legacy lowering so
   * a fold can never defeat a required split. Small hot-region scopes
   * rewrite freely; anything larger stays correct but unoptimized.
   */
  static final int SCOPE_NODE_BUDGET = 1000;

  /** Fail-closed bailout: any inconsistency returns the input unchanged. */
  private static final class Bail extends RuntimeException {
    private static final long serialVersionUID = 1L;

    Bail(String message) {
      super(message);
    }

    /**
     * B3: cold bailout builders, out of the rewrite hot paths. Each holds
     * the byte-identical message the inline shape built.
     */
    static Bail callOfSubstitutedVar(String key) {
      return new Bail("call of substituted var " + key);
    }

    /** B3: cold bailout builder (see {@link #callOfSubstitutedVar}). */
    static Bail literalForCapturedIdent(String key) {
      return new Bail("literal for captured ident " + key);
    }

    /** B3: cold bailout builder (see {@link #callOfSubstitutedVar}). */
    static Bail freshNameExhaustion(String name) {
      return new Bail("fresh-name exhaustion for " + name);
    }
  }

  /**
   * Method-scope keys the hook must keep fresh generated binders clear of.
   * Called from {@code Codegen.letInline} with its in-scope method.
   */
  static Set<String> scopeKeys(Codegen.Method m) {
    Set<String> out = new LinkedHashSet<>();
    out.addAll(m.locals.keySet());
    out.addAll(m.zeroWidth);
    out.addAll(m.joins.keySet());
    out.addAll(m.fns.keySet());
    out.addAll(m.inlineJoins.keySet());
    return out;
  }

  /**
   * Note [Union freshness scope]
   * ~~~~~~~~~~~~~~~~~~~~~~~~~~~~
   * Fresh names minted while rewriting one {@code let} group must avoid the
   * document-level taken set plus the group's own keys plus names minted
   * earlier in the same stage. The old code copied the document-level set
   * (tens of thousands of keys on real modules) once per group in
   * {@code rewriteLet}, {@code inlineLocalClosures}, and
   * {@code scalarizeJoins}: O(groups x docKeys) total, which dominates
   * {@code Codegen} wall time on binder-heavy modules. {@link FreshScope}
   * answers the same union membership over the shared read-only sets plus a
   * small per-stage minted set, so one group costs O(its own keys). Each
   * stage still mints into its own set (as the old per-stage copies did),
   * and mint order is unchanged (first fit over {@code name},
   * {@code name$v0}, ...), so minted names -- and hence every rewritten
   * document -- are identical. The document-level taken set only ever
   * gains freshly minted keys: every other key of a rewritten group was
   * already taken (it came from the input document, whose keys were all
   * collected up front, or was minted by an earlier group and propagated
   * then), so the post-rewrite re-walk plus re-add of the whole group is
   * replaced by draining just the minted keys. The same holds for
   * {@code rewriteDoc}'s top-level loop: {@code rewriteClosureBody} drains
   * every minted key into {@code taken} as it goes, so re-adding the whole
   * rewritten closure afterwards is a set-wise no-op and is skipped.
   */
  private static final class FreshScope {
    private final Set<String> outer;
    private final Set<String> local;
    private final Set<String> minted = new LinkedHashSet<>();

    FreshScope(Set<String> outer, Set<String> local) {
      this.outer = outer;
      this.local = local;
    }

    boolean contains(String key) {
      return minted.contains(key) || local.contains(key) || outer.contains(key);
    }

    void add(String key) {
      minted.add(key);
    }

    void drainMintedInto(Set<String> out) {
      out.addAll(minted);
    }
  }

  /**
   * The single {@code Codegen} hook: total JSTG-to-JSTG rewrite of one
   * {@code let} group. Returns the input unchanged when disabled, on any
   * refusal, or on any internal inconsistency (never throws).
   *
   * <p>See Note [Union freshness scope].
   */
  public static LetE rewriteLet(
      LetE let, Map<String, Constructor> ctors, Set<String> avoid) {
    return rewriteLet(let, ctors, avoid, null);
  }

  private static LetE rewriteLet(
      LetE let, Map<String, Constructor> ctors, Set<String> avoid, Set<String> mintedOut) {
    if (!isEnabled()) {
      return let;
    }
    try {
      // One scope per stage: each stage mints into its own set (as the old
      // per-stage set copies did), so mint sequences -- and hence output
      // bytes -- are unchanged. See Note [Union freshness scope].
      Set<String> letKeys = keysOfLet(let);
      FreshScope inlineScope = new FreshScope(avoid, letKeys);
      LetE out = inlineLocalClosures(let, inlineScope);
      FreshScope scalarScope = new FreshScope(avoid, letKeys);
      out = scalarizeJoins(out, ctors, scalarScope);
      // See Note [B3 region-escape fold gates] and Note [W282-s3c Fused
      // Fold Gates]: constructor-free groups skip the fold passes
      // outright (identical output and stats). When no ConRhs bind
      // fires foldLetCons, the packed ConE bit from the fused scan is
      // still exact for `out`, so the second tree walk is skipped;
      // when foldLetCons fires, hasFoldableCon re-scans the rewritten
      // group exactly as before.
      int gates = foldGates(out);
      boolean foldableCon;
      if ((gates & 1) != 0) {
        out = foldLetCons(out, ctors);
        foldableCon = hasFoldableCon(out);
      } else {
        foldableCon = (gates & 2) != 0;
      }
      if (foldableCon) {
        out = foldConCases(out, ctors);
      }
      if (mintedOut != null) {
        // Propagate only freshly minted keys to the document-level taken
        // set: every other key of the rewritten group was already taken
        // (see Note [Union freshness scope]), so the old full-group
        // re-walk plus re-add is pure overhead.
        inlineScope.drainMintedInto(mintedOut);
        scalarScope.drainMintedInto(mintedOut);
      }
      return out;
    } catch (Bail b) {
      return let;
    } catch (RuntimeException e) {
      return let;
    }
  }

  // --------------------------------------- W17-HF2 document-level rewrite

  /**
   * W17-HF2: V1 inline growth budget. One inlining may add at most this many
   * fresh JVM slots (two per fresh binder per duplicated call site). The
   * fragment of a saturated local closure is small ({@code <= 24} body
   * nodes), but duplicating a binder-heavy body at several sites can still
   * push an enclosing method past the direct-call frame budget; capping the
   * growth keeps {@code $direct} admission stable.
   */
  static final int MAX_INLINE_ADDED_SLOTS = 64;

  /**
   * W17-HF2: rewrite every admitted top-level closure body once, before
   * {@code Codegen} runs its entry-label, purity, SCC, and budget
   * pre-passes, so every verdict sees the exact JSTG that will be emitted.
   * Bindings selected by {@code keepExact} (worker/plan/frame/collection
   * sidecar lanes) keep their exact admitted AST. Top-level binders, rec
   * flags, and {@code ConRhs} statics are never touched, so admission
   * verdict keys stay valid. Fail-closed: any inconsistency returns the
   * input document unchanged (never throws).
   */
  public static Doc rewriteDoc(Doc doc, Predicate<Ident> keepExact) {
    if (!isEnabled()) {
      return doc;
    }
    try {
      Set<String> taken = collectDocKeys(doc);
      Map<String, Constructor> ctors = doc.constructors();
      List<Item> items = new ArrayList<>(doc.bindings().size());
      boolean changed = false;
      for (Item item : doc.bindings()) {
        if (item instanceof BindGroup g) {
          List<Bind> binds = new ArrayList<>(g.binds().size());
          boolean gchanged = false;
          for (Bind b : g.binds()) {
            if (b.rhs() instanceof Closure cl && !keepExact.test(b.binder().id())) {
              Closure nc = rewriteClosureBody(cl, ctors, taken);
              gchanged |= nc != cl;
              binds.add(nc == cl ? b : new Bind(b.binder(), nc));
              // No full re-walk here: every key of the rewritten closure is
              // already taken (input keys via collectDocKeys above, minted
              // keys drained per let group inside rewriteClosureBody), so
              // re-adding the whole closure is pure overhead. See Note
              // [Union freshness scope].
            } else {
              binds.add(b);
            }
          }
          items.add(gchanged ? new BindGroup(g.rec(), List.copyOf(binds)) : item);
          changed |= gchanged;
        } else {
          items.add(item);
        }
      }
      if (!changed) {
        return doc;
      }
      return new Doc(doc.unit(), doc.module(), doc.requires(), List.copyOf(items),
          doc.constructors(), doc.tycons(), doc.externals(), doc.iface());
    } catch (Bail b) {
      return doc;
    } catch (RuntimeException e) {
      return doc;
    }
  }

  /** Every binder, free-variable, and constructor key in the document. */
  private static Set<String> collectDocKeys(Doc doc) {
    Set<String> out = new LinkedHashSet<>();
    for (Item item : doc.bindings()) {
      if (item instanceof BindGroup g) {
        for (Bind b : g.binds()) {
          out.add(b.binder().id().key());
          if (b.rhs() instanceof Closure cl) {
            for (Ident v : cl.free()) {
              out.add(v.key());
            }
            for (Binder a : cl.args()) {
              out.add(a.id().key());
            }
            collectKeys(cl.body(), out);
          } else if (b.rhs() instanceof ConRhs con) {
            out.add(con.con().key());
            collectArgKeys(con.args(), out);
          }
        }
      }
    }
    return out;
  }

  /** Rewrite one closure body: every {@code let} group first, then recurse. */
  private static Closure rewriteClosureBody(
      Closure cl, Map<String, Constructor> ctors, Set<String> taken) {
    Expr nb = rewriteExprDeep(cl.body(), ctors, taken);
    if (nb == cl.body()) {
      return cl;
    }
    return new Closure(cl.update(), cl.ccs(), cl.free(), cl.args(), nb, cl.typeReps(),
        cl.deadEnd());
  }

  /**
   * Deep rewrite of one expression. A {@code let} group runs the standard
   * per-group pipeline first (the same order on-the-fly emission used: the
   * outer group before any nested one), the fresh names it minted are
   * absorbed into {@code taken} (mirroring how emission scope grows), and
   * then nested closure bodies and the group body are rewritten in turn.
   */
  private static Expr rewriteExprDeep(Expr e, Map<String, Constructor> ctors, Set<String> taken) {
    switch (e) {
      case LitE ignored -> {
        return e;
      }
      case App ignored -> {
        return e;
      }
      case ConE ignored -> {
        return e;
      }
      case OpE ignored -> {
        return e;
      }
      case TickE t -> {
        Expr b = rewriteExprDeep(t.body(), ctors, taken);
        return b == t.body() ? e : new TickE(t.tick(), b);
      }
      case CaseE c -> {
        Expr s = rewriteExprDeep(c.scrut(), ctors, taken);
        List<Alt> alts = new ArrayList<>(c.alts().size());
        boolean ch = s != c.scrut();
        for (Alt a : c.alts()) {
          Expr r = rewriteExprDeep(a.rhs(), ctors, taken);
          ch |= r != a.rhs();
          alts.add(r == a.rhs() ? a : new Alt(a.c(), a.con(), a.lit(), a.binders(), r));
        }
        return ch ? new CaseE(s, c.binder(), c.altType(), List.copyOf(alts)) : e;
      }
      case LetE l -> {
        Set<String> minted = new LinkedHashSet<>();
        LetE rw = rewriteLet(l, ctors, taken, minted);
        taken.addAll(minted);
        List<Bind> binds = new ArrayList<>(rw.binds().size());
        boolean ch = rw != l;
        for (Bind b : rw.binds()) {
          if (b.rhs() instanceof Closure cl) {
            Closure nc = rewriteClosureBody(cl, ctors, taken);
            ch |= nc != cl;
            binds.add(nc == cl ? b : new Bind(b.binder(), nc));
          } else {
            binds.add(b);
          }
        }
        Expr nb = rewriteExprDeep(rw.body(), ctors, taken);
        ch |= nb != rw.body();
        if (!ch) {
          return e;
        }
        return new LetE(rw.noEscape(), rw.rec(), List.copyOf(binds), nb);
      }
    }
  }

  // ---------------------------------------------------------- key utilities

  /** Render a fresh local identity key in the canonical binding shape. */
  static Ident freshIdent(String name) {
    // B3: sized for the five fixed manifest entries.
    Map<String, Object> m = new LinkedHashMap<>(8);
    m.put("entity", "binding");
    m.put("name", name);
    m.put("ns", "v");
    m.put("unit", "u");
    return new Ident(ghcjvm.rts.Json.render(m), "binding", "u", null, "v", name, null, 0);
  }

  /** Every binder and identifier key in a {@code let} subtree. */
  private static Set<String> keysOfLet(LetE let) {
    Set<String> out = new LinkedHashSet<>();
    for (Bind b : let.binds()) {
      out.add(b.binder().id().key());
      if (b.rhs() instanceof Closure cl) {
        for (Ident v : cl.free()) {
          out.add(v.key());
        }
        for (Binder a : cl.args()) {
          out.add(a.id().key());
        }
        collectKeys(cl.body(), out);
      } else if (b.rhs() instanceof ConRhs con) {
        collectArgKeys(con.args(), out);
      }
    }
    collectKeys(let.body(), out);
    return out;
  }

  private static void collectKeys(Expr e, Set<String> out) {
    switch (e) {
      case LitE ignored -> {}
      case App a -> {
        out.add(a.fun().key());
        collectArgKeys(a.args(), out);
      }
      case ConE c -> {
        out.add(c.con().key());
        collectArgKeys(c.args(), out);
      }
      case OpE op -> collectArgKeys(op.args(), out);
      case TickE t -> collectKeys(t.body(), out);
      case CaseE c -> {
        collectKeys(c.scrut(), out);
        out.add(c.binder().id().key());
        for (Alt a : c.alts()) {
          if (a.con() != null) {
            out.add(a.con().key());
          }
          for (Binder b : a.binders()) {
            out.add(b.id().key());
          }
          collectKeys(a.rhs(), out);
        }
      }
      case LetE l -> {
        for (Bind b : l.binds()) {
          out.add(b.binder().id().key());
          if (b.rhs() instanceof Closure cl) {
            for (Ident v : cl.free()) {
              out.add(v.key());
            }
            for (Binder a : cl.args()) {
              out.add(a.id().key());
            }
            collectKeys(cl.body(), out);
          } else if (b.rhs() instanceof ConRhs con) {
            out.add(con.con().key());
            collectArgKeys(con.args(), out);
          }
        }
        collectKeys(l.body(), out);
      }
    }
  }

  private static void collectArgKeys(List<Arg> args, Set<String> out) {
    for (Arg a : args) {
      if (a instanceof VarArg va) {
        out.add(va.id().key());
      }
    }
  }

  /** Free variable keys of constructor arguments. */
  private static Set<String> argVarKeys(List<Arg> args) {
    Set<String> out = new LinkedHashSet<>();
    for (Arg a : args) {
      if (a instanceof VarArg va) {
        out.add(va.id().key());
      }
    }
    return out;
  }

  private static Lit intLit(String value) {
    return new Lit("number", "int", value, null, null, null, null, null);
  }

  private static boolean isVoidBinder(Binder b) {
    return Codegen.isVoidFormal(b);
  }

  private static boolean isWordRep(Rep r) {
    return !r.isRef() && !r.isVoid();
  }

  /** Whether a constructor descriptor is eligible for virtualization. */
  private static boolean eligibleCtor(Constructor desc, int argCount, boolean wordsOnly) {
    if (desc == null || desc.unboxed() != null || desc.fieldReps() == null) {
      return false;
    }
    List<Rep> fields = desc.fieldReps();
    if (fields.size() != argCount) {
      return false;
    }
    int words = 0;
    int refs = 0;
    for (Rep f : fields) {
      if (f == null || f.isVoid()) {
        return false;
      }
      if (f.isRef()) {
        refs++;
      } else {
        words++;
      }
    }
    if (words > MAX_WORD_FIELDS || refs > MAX_REF_FIELDS
        || words + refs > MAX_PEA_TOTAL_FIELDS) {
      return false;
    }
    return !wordsOnly || refs == 0;
  }

  /**
   * w279-s2c Graal PEA gate: a heap-allocating constructor shape this
   * pass can virtualize (non-nullary, within the field bounds). Hot
   * non-escaping instances fold to scalar field uses, so neither HotSpot
   * C2 nor Graal partial escape analysis ever sees the allocation.
   * Fail-closed: null/void/unboxed/over-bound shapes return false.
   */
  public static boolean isPeaScalarizable(Constructor desc, List<Arg> args) {
    return desc != null && args != null && eligibleCtor(desc, args.size(), false)
        && !isSharedNullary(desc, args);
  }

  /** Shared nullary constructors are already static: nothing to gain. */
  private static boolean isSharedNullary(Constructor desc, List<Arg> args) {
    return desc != null && args.isEmpty() && desc.repArity() == 0 && desc.fieldReps() != null
        && desc.fieldReps().isEmpty() && desc.unboxed() == null;
  }

  /**
   * W17-HF2: true for the canonical boxed-word seams ({@code I#}/{@code C#}
   * from {@code GHC.Internal.Types}) that {@code Codegen} lowers to a
   * concrete {@code new Con.W1} (dynamic payload) or the shared
   * {@code boxIntW1}/{@code boxCharW1} cache (in-range literal). Mirrors
   * the {@code Codegen} box-seam gate exactly.
   */
  static boolean isBoxSeamCtor(Constructor desc, Ident con) {
    if (!"ghc-internal".equals(con.unit()) || !"GHC.Internal.Types".equals(con.module())
        || !"d".equals(con.ns())) {
      return false;
    }
    List<Rep> want = switch (con.name()) {
      case "I#" -> List.of(Rep.INT);
      case "C#" -> List.of(Rep.WORD);
      default -> null;
    };
    if (want == null || desc == null || desc.unboxed() != null || desc.fieldReps() == null) {
      return false;
    }
    return desc.fieldReps().equals(want);
  }

  /** Tick-transparent scrutinee unwrap. */
  private static Expr unwrapTicks(Expr e) {
    while (e instanceof TickE t) {
      e = t.body();
    }
    return e;
  }

  /** Whether {@code key} is bound anywhere inside {@code e} (any depth). */
  private static boolean bindsAny(Expr e, Set<String> keys) {
    return switch (e) {
      case LitE ignored -> false;
      case App ignored -> false;
      case ConE ignored -> false;
      case OpE ignored -> false;
      case TickE t -> bindsAny(t.body(), keys);
      case CaseE c -> {
        if (keys.contains(c.binder().id().key())) {
          yield true;
        }
        for (Alt a : c.alts()) {
          for (Binder b : a.binders()) {
            if (keys.contains(b.id().key())) {
              yield true;
            }
          }
          if (bindsAny(a.rhs(), keys)) {
            yield true;
          }
        }
        yield bindsAny(c.scrut(), keys);
      }
      case LetE l -> {
        for (Bind b : l.binds()) {
          if (keys.contains(b.binder().id().key())) {
            yield true;
          }
          if (b.rhs() instanceof Closure cl) {
            for (Binder a : cl.args()) {
              if (keys.contains(a.id().key())) {
                yield true;
              }
            }
            if (bindsAny(cl.body(), keys)) {
              yield true;
            }
          }
        }
        yield bindsAny(l.body(), keys);
      }
    };
  }

  /** Whether {@code key} is mentioned anywhere in {@code e} (shadowing-blind). */
  private static boolean mentionsBlind(Expr e, String key) {
    return Wave9Region.mentions(e, key);
  }

  /*
   * Note [W281-s3d Manifest Buffer Reuse]
   * ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
   * `manifestConstructorKeys` copied the emitted set into a
   * LinkedHashSet and then copied that into the returned list on
   * every rewrite; `argRepsFor` allocated a fresh `List.of(f)` per
   * constructor field. The manifest now fills one presized ArrayList
   * (dedup against that small list) and wraps it unmodifiable in
   * place; scalar field reps reuse interned singleton lists
   * (identity-compared, never aliasing vector reps). Order, dedup,
   * and fail-closed descriptor gating are unchanged. See Note
   * [W281-s3d Manifest Buffer Reuse] at both reuse sites.
   */

  /**
   * Constructor keys for the link manifest: every constructor Codegen
   * emitted plus every constructor the (pre-rewrite) admission verdicts
   * still reference that has a descriptor. Virtualization can eliminate all
   * emissions of a constructor while admission refs (computed on the
   * original JSTG) still name it; the union keeps the manifest internally
   * consistent (refs subset of constructors), which the Linker requires.
   * When nothing was virtualized the union equals the emitted set, so
   * output is unchanged.
   */
  public static List<String> manifestConstructorKeys(
      Map<String, Constructor> descriptors, Set<String> emitted, List<List<String>> allRefs) {
    // See Note [W281-s3d Manifest Buffer Reuse]: one presized list is
    // the buffer (was a LinkedHashSet copy plus a List.copyOf copy);
    // ref dedup probes the small manifest list itself, and the local
    // list is wrapped unmodifiable in place instead of copied again.
    // Emission order (emitted, then refs) and dedup are unchanged.
    List<String> out = new ArrayList<>(emitted.size() + 4);
    out.addAll(emitted);
    for (List<String> refs : allRefs) {
      for (String r : refs) {
        if (descriptors.containsKey(r) && !out.contains(r)) {
          out.add(r);
        }
      }
    }
    return Collections.unmodifiableList(out);
  }

  /** Convert an argument into a value expression. */
  private static Expr argToExpr(Arg a) {
    if (a instanceof VarArg va) {
      return new App(va.id(), List.of());
    }
    if (a instanceof LitArg la) {
      return new LitE(la.lit());
    }
    throw new Bail("unknown arg shape");
  }

  // --------------------------------------------- capture-avoiding substitution

  /**
   * Replace free occurrences of {@code key} with {@code replacement}.
   * Whole-expression {@code App(key, [])} becomes the argument as an
   * expression; {@code VarArg(key)} in argument position becomes the
   * argument itself. Shadowing binders stop the descent; a call of the key
   * or a literal-for-identifier mismatch in free position bails (such
   * shapes never occur for constructor-field variables in valid JSTG).
   */
  private static Expr substVar(Expr e, String key, Arg replacement, Set<String> shadowed) {
    return switch (e) {
      case LitE ignored -> e;
      case App a -> {
        if (!shadowed.contains(a.fun().key()) && a.fun().key().equals(key)) {
          if (!a.args().isEmpty()) {
            throw Bail.callOfSubstitutedVar(key);
          }
          yield argToExpr(replacement);
        }
        List<Arg> nargs = substArgs(a.args(), key, replacement, shadowed);
        yield nargs == a.args() ? e : new App(a.fun(), nargs);
      }
      case ConE c -> {
        List<Arg> nargs = substArgs(c.args(), key, replacement, shadowed);
        yield nargs == c.args() ? e : new ConE(c.con(), nargs, c.argReps());
      }
      case OpE op -> {
        List<Arg> nargs = substArgs(op.args(), key, replacement, shadowed);
        yield nargs == op.args() ? e
            : new OpE(op.op(), nargs, op.resultReps(), op.resultTycon());
      }
      case TickE t -> {
        Expr b = substVar(t.body(), key, replacement, shadowed);
        yield b == t.body() ? e : new TickE(t.tick(), b);
      }
      case CaseE c -> {
        Expr s = substVar(c.scrut(), key, replacement, shadowed);
        // B3: save-restore instead of one set copy plus one per alternative
        // (see Note [B3 save-restore scope threading]).
        List<String> added = scopeAddOne(null, shadowed, c.binder().id().key());
        List<Alt> alts = new ArrayList<>(c.alts().size());
        boolean changed = s != c.scrut();
        for (Alt a : c.alts()) {
          List<String> armAdded = scopeAdded(shadowed, a.binders());
          Expr r = substVar(a.rhs(), key, replacement, shadowed);
          scopeRestore(shadowed, armAdded);
          changed |= r != a.rhs();
          alts.add(r == a.rhs() ? a : new Alt(a.c(), a.con(), a.lit(), a.binders(), r));
        }
        scopeRestore(shadowed, added);
        yield changed ? new CaseE(s, c.binder(), c.altType(), List.copyOf(alts)) : e;
      }
      case LetE l -> {
        // B3: save-restore instead of one set copy per group (see Note [B3
        // save-restore scope threading]).
        List<String> added = null;
        boolean recScope = l.rec() || l.noEscape();
        if (recScope) {
          for (Bind b : l.binds()) {
            added = scopeAddOne(added, shadowed, b.binder().id().key());
          }
        }
        List<Bind> binds = new ArrayList<>(l.binds().size());
        boolean changed = false;
        for (Bind b : l.binds()) {
          RhsSub rhs = substRhs(b, key, replacement, shadowed);
          changed |= rhs.changed();
          binds.add(rhs.bind());
          if (!recScope) {
            added = scopeAddOne(added, shadowed, b.binder().id().key());
          }
        }
        Expr b = substVar(l.body(), key, replacement, shadowed);
        scopeRestore(shadowed, added);
        changed |= b != l.body();
        yield changed ? new LetE(l.noEscape(), l.rec(), List.copyOf(binds), b) : e;
      }
    };
  }

  /**
   * Note [B3 save-restore scope threading]
   * ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
   * The scope-sensitive walks below ({@link #substVar}, {@link
   * #collectConUses}, {@link #foldExprForCon}, {@link #countUses}) used to
   * copy the whole shadowed set once per {@code CaseE} (plus once per
   * alternative with binders) and once per {@code LetE}. Binder lists are
   * tiny while scopes grow with the method, so the copies dominate these
   * walks. The new shape threads one mutable set and restores it: keys the
   * set did not already contain are recorded by {@link #scopeAdded} and
   * removed again by {@link #scopeRestore} (already-present keys need no
   * restore: shadowing leaves their membership unchanged, and re-adding a
   * duplicate binder key is a no-op both ways). Top-level callers pass one
   * fresh mutable set per call instead of the old immutable {@code
   * Set.of()}; every intermediate copy is gone, and every membership test
   * decides identically, so all rewrites and verdicts are unchanged. A
   * {@code Bail} mid-walk skips the restore, which is exact: a bail
   * discards the whole {@code let} rewrite (the caller returns its input),
   * and every threaded set is a per-call temporary.
   *
   * <p>Job-1469 regression lesson: {@link #checkPosition} passed immutable
   * {@code Set.of()} as the {@link #collectFormalUses} scratch scope. The
   * first save-restore mutation threw {@code UnsupportedOperationException},
   * which {@link #rewriteLet}'s fail-closed {@code catch (RuntimeException)}
   * turned into a silent whole-group no-op, so no join ever scalarized
   * ({@code scalarizedJoins == 0}) and no constructor folded downstream.
   * Every top-level call site must pass a fresh mutable set; the
   * {@code +} / {@code -} / regression triad in
   * {@code tests/foundation/test_rca_job1469_region_escape_triad.py} pins
   * the call sites (see the failing-first replay there).
   */
  private static List<String> scopeAdded(Set<String> scope, List<Binder> binders) {
    List<String> added = null;
    for (Binder b : binders) {
      String k = b.id().key();
      if (scope.add(k)) {
        if (added == null) {
          added = new ArrayList<>(binders.size());
        }
        added.add(k);
      }
    }
    return added;
  }

  /** B3: record one freshly added scope key (see Note [B3 save-restore scope threading]). */
  private static List<String> scopeAddOne(List<String> added, Set<String> scope, String key) {
    if (scope.add(key)) {
      if (added == null) {
        added = new ArrayList<>(4);
      }
      added.add(key);
    }
    return added;
  }

  /** B3: undo a save-restore scope extension (see Note [B3 save-restore scope threading]). */
  private static void scopeRestore(Set<String> scope, List<String> added) {
    if (added != null) {
      for (String k : added) {
        scope.remove(k);
      }
    }
  }

  private record RhsSub(Bind bind, boolean changed) {}

  private static RhsSub substRhs(Bind b, String key, Arg replacement, Set<String> scope) {
    if (b.rhs() instanceof ConRhs con) {
      List<Arg> nargs = substArgs(con.args(), key, replacement, scope);
      if (nargs == con.args()) {
        return new RhsSub(b, false);
      }
      return new RhsSub(
          new Bind(b.binder(), new ConRhs(con.ccs(), con.con(), nargs, con.ticks())), true);
    }
    if (b.rhs() instanceof Closure cl) {
      List<Ident> free = cl.free();
      List<Ident> nfree = free;
      if (!scope.contains(key)) {
        List<Ident> out = new ArrayList<>(free.size());
        boolean ch = false;
        for (Ident v : free) {
          if (v.key().equals(key)) {
            if (!(replacement instanceof VarArg va)) {
              throw Bail.literalForCapturedIdent(key);
            }
            out.add(va.id());
            ch = true;
          } else {
            out.add(v);
          }
        }
        if (ch) {
          nfree = List.copyOf(out);
        }
      }
      // B3: save-restore instead of one set copy per nested closure
      // (see Note [B3 save-restore scope threading]).
      List<String> added = scopeAdded(scope, cl.args());
      Expr nb = substVar(cl.body(), key, replacement, scope);
      scopeRestore(scope, added);
      if (nb == cl.body() && nfree == free) {
        return new RhsSub(b, false);
      }
      return new RhsSub(new Bind(b.binder(),
          new Closure(cl.update(), cl.ccs(), nfree, cl.args(), nb, cl.typeReps(), cl.deadEnd())),
          true);
    }
    throw new Bail("unknown rhs");
  }

  private static List<Arg> substArgs(
      List<Arg> args, String key, Arg replacement, Set<String> shadowed) {
    // B3: the common unchanged case allocates nothing (the old shape built
    // and discarded one argument list per call).
    boolean hit = false;
    for (Arg a : args) {
      if (a instanceof VarArg va && !shadowed.contains(va.id().key())
          && va.id().key().equals(key)) {
        hit = true;
        break;
      }
    }
    if (!hit) {
      return args;
    }
    List<Arg> out = new ArrayList<>(args.size());
    for (Arg a : args) {
      if (a instanceof VarArg va && !shadowed.contains(va.id().key())
          && va.id().key().equals(key)) {
        out.add(replacement);
      } else {
        out.add(a);
      }
    }
    return List.copyOf(out);
  }

  /** Whether the case binder is void or unused in {@code rhs}. */
  private static boolean binderClear(CaseE c, Expr rhs) {
    if (isVoidBinder(c.binder())) {
      return true;
    }
    return !mentionsBlind(rhs, c.binder().id().key());
  }

  /**
   * Fold {@code case KnownCon(args) of ...}: the statically-known dispatch.
   * Returns the replacement right-hand side, or null when the shape refuses
   * (fail-closed: the caller keeps the legacy case).
   */
  private static Expr foldKnownConCase(
      CaseE c, Ident con, List<Arg> cargs, List<Rep> fields) {
    String t = c.altType().t();
    if (t.equals("poly")) {
      if (c.alts().size() != 1 || !c.alts().get(0).c().equals("default")) {
        return null;
      }
      Alt d = c.alts().get(0);
      if (!d.binders().isEmpty() || !binderClear(c, d.rhs())) {
        return null;
      }
      return d.rhs();
    }
    if (!t.equals("alg")) {
      return null;
    }
    Alt match = null;
    Alt deflt = null;
    for (Alt a : c.alts()) {
      if (a.c().equals("data")) {
        if (a.con() != null && a.con().key().equals(con.key())) {
          if (match != null) {
            return null;
          }
          match = a;
        }
      } else if (a.c().equals("default")) {
        if (deflt != null) {
          return null;
        }
        deflt = a;
      } else {
        return null;
      }
    }
    if (match == null) {
      if (deflt == null || !deflt.binders().isEmpty() || !binderClear(c, deflt.rhs())) {
        return null;
      }
      return deflt.rhs();
    }
    if (match.binders().size() != fields.size()) {
      return null;
    }
    for (int i = 0; i < fields.size(); i++) {
      Binder pb = match.binders().get(i);
      if (pb.reps().size() != 1 || !pb.reps().get(0).equals(fields.get(i))) {
        return null;
      }
    }
    if (!binderClear(c, match.rhs())) {
      return null;
    }
    // Capture: constructor argument variables must stay free in the branch.
    if (bindsAny(match.rhs(), argVarKeys(cargs))) {
      return null;
    }
    Expr out = match.rhs();
    for (int i = 0; i < fields.size(); i++) {
      out = substVar(out, match.binders().get(i).id().key(), cargs.get(i), new LinkedHashSet<>());
    }
    return out;
  }

  // -------------------------------------------- let-bound constructor folding

  /** Per-binding use census for one {@code let x = Con} candidate. */
  private static final class ConUses {
    final List<CaseE> scrutCases = new ArrayList<>();
    final List<Expr> valueExprs = new ArrayList<>();
    boolean bad;
  }

  /**
   * Census of {@code key} over group scope: scrutinee cases, whole-value
   * occurrences, and escaping uses. Never descends into {@code Closure}
   * right-hand sides (any mention there escapes); shadowing binders stop
   * the descent for the shadowed key.
   */
  private static void collectConUses(Expr e, String key, Set<String> shadowed, ConUses out) {
    switch (e) {
      case LitE ignored -> {}
      case App a -> {
        if (!shadowed.contains(a.fun().key()) && a.fun().key().equals(key)) {
          if (a.args().isEmpty()) {
            out.valueExprs.add(e);
          } else {
            out.bad = true;
          }
        }
        for (Arg arg : a.args()) {
          if (arg instanceof VarArg va && !shadowed.contains(va.id().key())
              && va.id().key().equals(key)) {
            out.bad = true;
          }
        }
      }
      case ConE c -> {
        for (Arg arg : c.args()) {
          if (arg instanceof VarArg va && !shadowed.contains(va.id().key())
              && va.id().key().equals(key)) {
            out.bad = true;
          }
        }
      }
      case OpE op -> {
        for (Arg arg : op.args()) {
          if (arg instanceof VarArg va && !shadowed.contains(va.id().key())
              && va.id().key().equals(key)) {
            out.bad = true;
          }
        }
      }
      case TickE t -> collectConUses(t.body(), key, shadowed, out);
      case CaseE c -> {
        Expr scrut = unwrapTicks(c.scrut());
        if (scrut instanceof App sa && sa.args().isEmpty()
            && !shadowed.contains(sa.fun().key()) && sa.fun().key().equals(key)) {
          out.scrutCases.add(c);
        } else {
          collectConUses(c.scrut(), key, shadowed, out);
        }
        // B3: save-restore instead of one set copy plus one per alternative
        // (see Note [B3 save-restore scope threading]).
        List<String> added = scopeAddOne(null, shadowed, c.binder().id().key());
        for (Alt a : c.alts()) {
          List<String> armAdded = scopeAdded(shadowed, a.binders());
          collectConUses(a.rhs(), key, shadowed, out);
          scopeRestore(shadowed, armAdded);
        }
        scopeRestore(shadowed, added);
      }
      case LetE l -> {
        // B3: save-restore instead of one set copy per group (see Note [B3
        // save-restore scope threading]).
        List<String> added = null;
        boolean recScope = l.rec() || l.noEscape();
        if (recScope) {
          for (Bind b : l.binds()) {
            added = scopeAddOne(added, shadowed, b.binder().id().key());
          }
        }
        for (Bind b : l.binds()) {
          if (b.rhs() instanceof ConRhs con) {
            for (Arg arg : con.args()) {
              if (arg instanceof VarArg va && !shadowed.contains(va.id().key())
                  && va.id().key().equals(key)) {
                out.bad = true;
              }
            }
          } else if (b.rhs() instanceof Closure cl) {
            if (!shadowed.contains(key)
                && (mentionsBlind(cl.body(), key) || mentionsFree(cl, key))) {
              out.bad = true;
            }
          }
          if (!recScope) {
            added = scopeAddOne(added, shadowed, b.binder().id().key());
          }
        }
        collectConUses(l.body(), key, shadowed, out);
        scopeRestore(shadowed, added);
      }
    }
  }

  private static boolean mentionsFree(Closure cl, String key) {
    for (Ident v : cl.free()) {
      if (v.key().equals(key)) {
        return true;
      }
    }
    return false;
  }

  /**
   * Classify one {@code let x = Con} binding against its scope (later
   * sibling right-hand sides plus the group body). Exposed for tests.
   */
  public static Decision classifyLetCon(
      Bind bind, List<Bind> later, Expr body, Map<String, Constructor> ctors) {
    if (!(bind.rhs() instanceof ConRhs con)) {
      return new Decision(Outcome.ESCAPING, "not-con-rhs");
    }
    Constructor desc = ctors.get(con.con().key());
    if (desc == null || !eligibleCtor(desc, con.args().size(), false)) {
      return new Decision(Outcome.ESCAPING, "ineligible-ctor");
    }
    ConUses uses = new ConUses();
    Set<String> shadowed = new LinkedHashSet<>();
    for (Bind b : later) {
      if (b.rhs() instanceof ConRhs c2) {
        for (Arg arg : c2.args()) {
          if (arg instanceof VarArg va && va.id().key().equals(bind.binder().id().key())) {
            uses.bad = true;
          }
        }
      } else if (b.rhs() instanceof Closure cl) {
        if (mentionsBlind(cl.body(), bind.binder().id().key())
            || mentionsFree(cl, bind.binder().id().key())) {
          uses.bad = true;
        }
      }
      shadowed.add(b.binder().id().key());
    }
    collectConUses(body, bind.binder().id().key(), shadowed, uses);
    if (uses.bad) {
      return new Decision(Outcome.ESCAPING, "escaping-use");
    }
    // V1 scope: shared nullaries never heap-allocate (canonical statics),
    // so folding or sinking a live use buys zero bytes while disturbing the
    // method-size and block-splitting accounting calibrated on the legacy
    // dispatch shape. Only a dead (zero-use) nullary folds away. Join-state
    // scalarization still resolves nullary jumps (a Maybe phi-merge needs
    // its tag) because it preserves the dispatch structure one-for-one.
    if (isSharedNullary(desc, con.args())) {
      boolean unused =
          uses.scrutCases.isEmpty() && uses.valueExprs.isEmpty();
      return unused
          ? new Decision(Outcome.VIRTUAL, "dead-nullary")
          : new Decision(Outcome.ESCAPING, "shared-nullary");
    }
    // V1 folds only constructors carrying live values (a variable field).
    // Constant (all-literal) constructor lets keep legacy allocation and
    // W12-5 charge coalescing, which owns exactly that shape; dead ones
    // still drop.
    boolean hasLiveField = false;
    for (Arg a : con.args()) {
      if (a instanceof VarArg) {
        hasLiveField = true;
        break;
      }
    }
    if (!hasLiveField) {
      boolean unused =
          uses.scrutCases.isEmpty() && uses.valueExprs.isEmpty();
      if (unused) {
        return new Decision(Outcome.VIRTUAL, "dead-constant");
      }
      // w279-s2c: an all-literal constructor scrutinized only by foldable
      // cases never materializes either (the fields are literals, so the
      // fold substitutes constants): scalarize it for Graal PEA instead
      // of keeping the legacy box. Whole-value escapes keep the legacy
      // W12-5 charge-coalescing shape below.
      if (uses.valueExprs.isEmpty()) {
        for (CaseE c : uses.scrutCases) {
          if (foldKnownConCase(c, con.con(), con.args(), desc.fieldReps()) == null) {
            return new Decision(Outcome.ESCAPING, "constant-legacy");
          }
        }
        return new Decision(Outcome.VIRTUAL, "case-only-constant");
      }
      return new Decision(Outcome.ESCAPING, "constant-legacy");
    }
    for (CaseE c : uses.scrutCases) {
      if (foldKnownConCase(c, con.con(), con.args(), desc.fieldReps()) == null) {
        return new Decision(Outcome.ESCAPING, "unfoldable-scrutinee");
      }
    }
    if (uses.valueExprs.isEmpty()) {
      return new Decision(Outcome.VIRTUAL, "case-only");
    }
    if (uses.valueExprs.size() == 1) {
      // W17-HF2: keep the legacy let-bound box for a single-escape I#/C#.
      // The legacy ConRhs path emits the Wave 16 measured shape (a direct
      // un-aliased new Con.W1 for dynamic payloads, the shared boxIntW1 seam
      // for in-range literals), which HotSpot C2 scalar-replaces. Sinking
      // would re-materialize the box at the escape site through an extra REF
      // local instead, adding local pressure for zero gain. Case-only
      // VIRTUAL folds above stay enabled: they delete the box entirely.
      if (isBoxSeamCtor(desc, con.con())) {
        return new Decision(Outcome.ESCAPING, "box-seam-legacy");
      }
      return new Decision(Outcome.SINKABLE, "single-cold-escape");
    }
    // w284-s4b: a short-lived pair (exactly 2 fields, live values, every
    // scrutiny foldable above) escaping at most twice as a whole value
    // sinks like the single-escape case: whole-value occurrences are
    // tail positions, so at most one executes per dynamic path and each
    // sunk ConE materializes at most once -- no shared box is observable
    // across occurrences. Call-argument/constructor-field uses stay
    // ESCAPING (uses.bad above), as do non-pair multi-escapes.
    if (uses.valueExprs.size() == 2 && desc.fieldReps() != null
        && desc.fieldReps().size() == 2 && !isBoxSeamCtor(desc, con.con())) {
      return new Decision(Outcome.SINKABLE, "short-lived-pair-sink");
    }
    // w288-e11: the same short-lived region shape at three fields
    // (Tuple3-style frames): exactly 3 fields, live values, every
    // scrutiny foldable above, at most two whole-value tail escapes.
    // Each sunk ConE substitutes the three fields at its own arm, so
    // the region frame never materializes as a shared box. One-field
    // and four-plus-field multi-escapes, triple escapes, constant
    // constructors (handled above), and box-seam constructors stay
    // ESCAPING exactly as before.
    if (uses.valueExprs.size() == 2 && desc.fieldReps() != null
        && desc.fieldReps().size() == 3 && !isBoxSeamCtor(desc, con.con())) {
      return new Decision(Outcome.SINKABLE, "short-lived-region-sink");
    }
    return new Decision(Outcome.ESCAPING, "multi-escape");
  }

  /** Whether a rewrite scope exceeds the V1 node budget (fail-closed). */
  private static boolean scopeOverBudget(List<Bind> later, Expr body) {
    LetE scope =
        later.isEmpty() ? null : new LetE(false, false, List.copyOf(later), body);
    Expr root = scope == null ? body : scope;
    return Wave9Region.countNodesFull(root, SCOPE_NODE_BUDGET) > SCOPE_NODE_BUDGET;
  }

  /*
   * Note [W282-s3c Fused Fold Gates]
   * ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
   * `rewriteLet` gated the two fold passes with two separate scans
   * (a binds loop for ConRhs, then a tree walk for a reachable ConE),
   * and when the ConRhs bit was clear it walked the tree a second
   * time for the ConE bit alone. `foldGates` packs both answers into
   * one int from one binds loop plus the same body/closure ConE
   * walks (bit 1 = any ConRhs bind, bit 2 = any ConE reachable
   * without crossing a nested closure, exactly `hasConRhs` and
   * `hasFoldableCon` verdicts). The caller still re-scans with
   * `hasFoldableCon` after `foldLetCons` actually rewrites, because
   * that rewrite can add or remove ConE nodes; when it never fires
   * the packed bit is exact and the escape-free slice writes of the
   * json/builder kernels skip the redundant walk. See Note
   * [W282-s3c Fused Fold Gates] at the `rewriteLet` call site.
   */
  static int foldGates(LetE let) {
    int gates = 0;
    if (hasConOutsideClosures(let.body())) {
      gates |= 2;
    }
    for (Bind b : let.binds()) {
      if (b.rhs() instanceof ConRhs) {
        gates |= 1;
      } else if (b.rhs() instanceof Closure cl && hasConOutsideClosures(cl.body())) {
        gates |= 2;
      }
    }
    return gates;
  }

  /**
   * Whether the group binds any {@code ConRhs}: the only shape
   * {@link #foldLetCons} can fire on. See Note [B3 region-escape fold
   * gates].
   */
  static boolean hasConRhs(LetE let) {
    for (Bind b : let.binds()) {
      if (b.rhs() instanceof ConRhs) {
        return true;
      }
    }
    return false;
  }

  /**
   * Whether any {@code ConE} node is reachable from the group without
   * crossing a nested {@code Closure} boundary: the group body plus each
   * immediate closure body. This mirrors {@link #foldConCasesIn}'s exact
   * traversal domain (which never descends into nested closures), so a
   * {@code false} here means that pass would find zero folds. See Note
   * [B3 region-escape fold gates].
   */
  static boolean hasFoldableCon(LetE let) {
    if (hasConOutsideClosures(let.body())) {
      return true;
    }
    for (Bind b : let.binds()) {
      if (b.rhs() instanceof Closure cl && hasConOutsideClosures(cl.body())) {
        return true;
      }
    }
    return false;
  }

  /** Any {@code ConE} under {@code e} without crossing a closure boundary. */
  private static boolean hasConOutsideClosures(Expr e) {
    return switch (e) {
      case LitE ignored -> false;
      case App ignored -> false;
      case ConE ignored -> true;
      case OpE ignored -> false;
      case TickE t -> hasConOutsideClosures(t.body());
      case CaseE c -> hasConOutsideClosures(c.scrut()) || altsHaveCon(c);
      case LetE l -> hasConOutsideClosures(l.body());
    };
  }

  /**
   * B3: loop twins of the per-alternative stream scans above: identical
   * short-circuit semantics with no per-node stream or lambda allocation.
   */
  private static boolean altsHaveCon(CaseE c) {
    for (Alt a : c.alts()) {
      if (hasConOutsideClosures(a.rhs())) {
        return true;
      }
    }
    return false;
  }

  /** B3: loop twin of the per-alternative jump scan (see {@link #altsHaveCon}). */
  private static boolean altsFoundJump(CaseE c, App jump) {
    for (Alt a : c.alts()) {
      if (foundJump(a.rhs(), jump)) {
        return true;
      }
    }
    return false;
  }

  /** B3: loop twin of the per-alternative join-ref scan (see {@link #altsHaveCon}). */
  private static boolean altsHaveJoinRef(CaseE c, Set<String> joinKeys) {
    for (Alt a : c.alts()) {
      if (hasNestedJoinRef(a.rhs(), joinKeys)) {
        return true;
      }
    }
    return false;
  }

  /** Per-group {@code let x = Con} folding and single-escape sinking. */
  static LetE foldLetCons(LetE let, Map<String, Constructor> ctors) {
    if (let.noEscape() || let.rec()) {
      return let;
    }
    List<Bind> binds = let.binds();
    long folded = 0;
    long sunk = 0;
    // Right-to-left: the scope of bind i is the finalized later binds plus
    // the finalized body. Each decision is independent given that scope.
    // See Note [B3 region-escape fold gates]: one whole-group count covers
    // every per-binding budget check until the first rewrite fires (every
    // earlier scope shares the original group's very nodes).
    int wholeNodes = -1;
    boolean rewritten = false;
    // B3: sized for the whole group (add(0, ..) only shrinks the spare tail).
    List<Bind> laterFinal = new ArrayList<>(binds.size());
    Expr bodyFinal = let.body();
    for (int i = binds.size() - 1; i >= 0; i--) {
      Bind b = binds.get(i);
      if (!(b.rhs() instanceof ConRhs con)) {
        laterFinal.add(0, b);
        continue;
      }
      Constructor desc = ctors.get(con.con().key());
      if (desc == null || !eligibleCtor(desc, con.args().size(), false)) {
        laterFinal.add(0, b);
        continue;
      }
      if (rewritten) {
        if (scopeOverBudget(laterFinal, bodyFinal)) {
          laterFinal.add(0, b);
          continue;
        }
      } else {
        if (wholeNodes < 0) {
          wholeNodes = Wave9Region.countNodesFull(let, SCOPE_NODE_BUDGET);
        }
        if (wholeNodes > SCOPE_NODE_BUDGET && scopeOverBudget(laterFinal, bodyFinal)) {
          laterFinal.add(0, b);
          continue;
        }
      }
      Decision d = classifyLetCon(b, laterFinal, bodyFinal, ctors);
      if (d.outcome() == Outcome.ESCAPING) {
        laterFinal.add(0, b);
        continue;
      }
      // Rewrite the finalized scope: fold every scrutinizing case, and for
      // SINKABLE replace the single whole-value occurrence with a fresh
      // ConE materialization (exact constructor charge at that site).
      ScopeFold fold = foldScopeForCon(
          laterFinal, bodyFinal, b.binder().id().key(), con, desc.fieldReps(),
          d.outcome() == Outcome.SINKABLE);
      laterFinal = fold.later();
      bodyFinal = fold.body();
      // See Note [B3 region-escape fold gates]: later scopes are no longer
      // sub-scopes of the counted group, so budget checks resume per bind.
      rewritten = true;
      if (d.outcome() == Outcome.VIRTUAL) {
        folded++;
      } else {
        sunk++;
      }
    }
    if (folded == 0 && sunk == 0) {
      return let;
    }
    addStats(folded, sunk, 0, 0, 0, 0);
    return new LetE(let.noEscape(), let.rec(), List.copyOf(laterFinal), bodyFinal);
  }

  private record ScopeFold(List<Bind> later, Expr body) {}

  private static ScopeFold foldScopeForCon(List<Bind> later, Expr body, String key, ConRhs con,
      List<Rep> fields, boolean sink) {
    // Later Closure right-hand sides never mention the key (classification
    // refused on any such mention), so they pass through untouched: folding
    // never crosses a closure boundary here.
    return new ScopeFold(List.copyOf(later),
        foldExprForCon(body, key, con, fields, sink, new LinkedHashSet<>()));
  }

  /** Fold scrutinies of {@code key} and optionally sink its single escape. */
  private static Expr foldExprForCon(Expr e, String key, ConRhs con, List<Rep> fields,
      boolean sink, Set<String> shadowed) {
    return switch (e) {
      case LitE ignored -> e;
      case App a -> {
        if (!shadowed.contains(a.fun().key()) && a.fun().key().equals(key) && a.args().isEmpty()
            && sink) {
          yield new ConE(con.con(), con.args(), argRepsFor(fields));
        }
        yield e;
      }
      case ConE ignored -> e;
      case OpE ignored -> e;
      case TickE t -> {
        Expr b = foldExprForCon(t.body(), key, con, fields, sink, shadowed);
        yield b == t.body() ? e : new TickE(t.tick(), b);
      }
      case CaseE c -> {
        Expr scrut = unwrapTicks(c.scrut());
        if (scrut instanceof App sa && sa.args().isEmpty()
            && !shadowed.contains(sa.fun().key()) && sa.fun().key().equals(key)) {
          Expr folded = foldKnownConCase(c, con.con(), con.args(), fields);
          if (folded == null) {
            throw new Bail("scrutinee refused after classification");
          }
          // The replacement can itself scrutinize the key again (nested
          // cases over one binding); keep folding the replacement.
          yield foldExprForCon(folded, key, con, fields, sink, shadowed);
        }
        Expr s = foldExprForCon(c.scrut(), key, con, fields, sink, shadowed);
        // B3: save-restore instead of one set copy plus one per alternative
        // (see Note [B3 save-restore scope threading]).
        List<String> added = scopeAddOne(null, shadowed, c.binder().id().key());
        List<Alt> alts = new ArrayList<>(c.alts().size());
        boolean ch = s != c.scrut();
        for (Alt a : c.alts()) {
          List<String> armAdded = scopeAdded(shadowed, a.binders());
          Expr r = foldExprForCon(a.rhs(), key, con, fields, sink, shadowed);
          scopeRestore(shadowed, armAdded);
          ch |= r != a.rhs();
          alts.add(r == a.rhs() ? a : new Alt(a.c(), a.con(), a.lit(), a.binders(), r));
        }
        scopeRestore(shadowed, added);
        yield ch ? new CaseE(s, c.binder(), c.altType(), List.copyOf(alts)) : e;
      }
      case LetE l -> {
        // B3: save-restore instead of one set copy per group (see Note [B3
        // save-restore scope threading]). Binds scope only the body here
        // (right-hand sides are never rewritten), so one extension covers
        // both scope flags.
        List<String> added = null;
        for (Bind b : l.binds()) {
          added = scopeAddOne(added, shadowed, b.binder().id().key());
        }
        Expr b = foldExprForCon(l.body(), key, con, fields, sink, shadowed);
        scopeRestore(shadowed, added);
        boolean ch = b != l.body();
        yield ch ? new LetE(l.noEscape(), l.rec(), l.binds(), b) : e;
      }
    };
  }

  // See Note [W281-s3d Manifest Buffer Reuse]: interned singleton rep
  // lists for the scalar reps (identity-compared, so vector reps with
  // equal scalar kinds never alias); other reps allocate as before.
  private static final List<Rep> SINGLE_INT = List.of(Rep.INT);
  private static final List<Rep> SINGLE_LIFTED = List.of(Rep.LIFTED);
  private static final List<Rep> SINGLE_WORD = List.of(Rep.WORD);
  private static final List<Rep> SINGLE_WORD8 = List.of(Rep.WORD8);
  private static final List<Rep> SINGLE_ADDR = List.of(Rep.ADDR);

  private static List<Rep> singleRep(Rep f) {
    if (f == Rep.INT) {
      return SINGLE_INT;
    }
    if (f == Rep.LIFTED) {
      return SINGLE_LIFTED;
    }
    if (f == Rep.WORD) {
      return SINGLE_WORD;
    }
    if (f == Rep.WORD8) {
      return SINGLE_WORD8;
    }
    if (f == Rep.ADDR) {
      return SINGLE_ADDR;
    }
    return List.of(f);
  }

  private static List<List<Rep>> argRepsFor(List<Rep> fields) {
    List<List<Rep>> out = new ArrayList<>(fields.size());
    for (Rep f : fields) {
      out.add(singleRep(f));
    }
    return List.copyOf(out);
  }

  /**
   * Per-group {@code case ConE of} folding: a literal constructor scrutinee
   * dispatches statically (no allocation, no case). Group-level only (never
   * crossing a {@code Closure} boundary); nested lets get their own hook.
   */
  static LetE foldConCases(LetE let, Map<String, Constructor> ctors) {
    FoldCount count = new FoldCount();
    Expr body = foldConCasesIn(let.body(), ctors, count);
    List<Bind> binds = new ArrayList<>(let.binds().size());
    boolean ch = body != let.body();
    for (Bind b : let.binds()) {
      if (b.rhs() instanceof ConRhs) {
        binds.add(b);
      } else if (b.rhs() instanceof Closure cl) {
        Expr nb = foldConCasesIn(cl.body(), ctors, count);
        ch |= nb != cl.body();
        binds.add(nb == cl.body() ? b
            : new Bind(b.binder(), new Closure(cl.update(), cl.ccs(), cl.free(), cl.args(), nb,
                cl.typeReps(), cl.deadEnd())));
      } else {
        binds.add(b);
      }
    }
    if (count.n == 0) {
      return let;
    }
    addStats(0, 0, count.n, 0, 0, 0);
    return new LetE(let.noEscape(), let.rec(), List.copyOf(binds), body);
  }

  private static final class FoldCount {
    int n;
  }

  // ------------------------------------------- join-carried state scalarization

  /** One collected jump to a group join (node identity matters). */
  private static final class JumpAcc {
    final List<App> jumps = new ArrayList<>();
    boolean refused;
  }

  /**
   * Collect jumps to {@code joinKey} under {@code e} without descending into
   * nested {@code Closure} bodies. A nested closure mentioning the join key
   * refuses (the join value would escape with stale arity).
   */
  private static void collectJumps(Expr e, String joinKey, JumpAcc acc) {
    switch (e) {
      case LitE ignored -> {}
      case ConE ignored -> {}
      case OpE ignored -> {}
      case App a -> {
        if (a.fun().key().equals(joinKey)) {
          acc.jumps.add(a);
        }
      }
      case TickE t -> collectJumps(t.body(), joinKey, acc);
      case CaseE c -> {
        collectJumps(c.scrut(), joinKey, acc);
        for (Alt a : c.alts()) {
          collectJumps(a.rhs(), joinKey, acc);
        }
      }
      case LetE l -> {
        for (Bind b : l.binds()) {
          if (b.rhs() instanceof Closure cl) {
            if (mentionsBlind(cl.body(), joinKey) || mentionsFree(cl, joinKey)) {
              acc.refused = true;
            }
          }
        }
        collectJumps(l.body(), joinKey, acc);
      }
    }
  }

  /** Dominating constructor environment at one jump site. */
  private static DomCon findDomCon(Expr root, App jump, String varKey) {
    return findDomConIn(root, jump, varKey, new LinkedHashMap<>());
  }

  private static DomCon findDomConIn(
      Expr e, App jump, String varKey, Map<String, DomCon> env) {
    if (e == (Expr) jump) {
      return env.get(varKey);
    }
    return switch (e) {
      case LitE ignored -> null;
      case ConE ignored -> null;
      case OpE ignored -> null;
      case App ignored -> null;
      case TickE t -> findDomConIn(t.body(), jump, varKey, env);
      case CaseE c -> {
        DomCon r = findDomConIn(c.scrut(), jump, varKey, env);
        if (r != null || foundJump(c.scrut(), jump)) {
          yield r;
        }
        for (Alt a : c.alts()) {
          r = findDomConIn(a.rhs(), jump, varKey, env);
          if (r != null || foundJump(a.rhs(), jump)) {
            yield r;
          }
        }
        yield null;
      }
      case LetE l -> {
        if (l.rec() || l.noEscape()) {
          // Nested join groups bind closures, not constructor temporaries;
          // the jump may still sit in the group body.
          DomCon r = findDomConIn(l.body(), jump, varKey, env);
          yield (r != null || foundJump(l.body(), jump)) ? r : null;
        }
        Map<String, DomCon> inner = new LinkedHashMap<>(env);
        List<Bind> binds = l.binds();
        for (int bi = 0; bi < binds.size(); bi++) {
          Bind b = binds.get(bi);
          if (b.rhs() instanceof ConRhs con) {
            inner.put(b.binder().id().key(), new DomCon(con, l, bi));
          }
        }
        yield findDomConIn(l.body(), jump, varKey, inner);
      }
    };
  }

  /**
   * Uses of {@code key} within its own binding scope (later siblings plus
   * the home body). Mentions under a nested closure refuse with INF: the
   * group's own join bodies are walked as transparent roots by the caller,
   * never as closures here, because the constructor temporaries live and
   * die inside the same method.
   */
  private static int countScopeUses(LetE home, int idx, String key) {
    int n = 0;
    Set<String> shadowed = new LinkedHashSet<>();
    List<Bind> binds = home.binds();
    for (int k = idx + 1; k < binds.size(); k++) {
      Bind b = binds.get(k);
      if (b.rhs() instanceof ConRhs con) {
        n = addInf(n, countArgUses(con.args(), key, shadowed));
      } else if (b.rhs() instanceof Closure cl) {
        if (!shadowed.contains(key) && (mentionsBlind(cl.body(), key) || mentionsFree(cl, key))) {
          return INF;
        }
      }
      shadowed.add(b.binder().id().key());
    }
    return addInf(n, countUses(home.body(), key, shadowed));
  }

  /** Whether {@code jump} occurs anywhere under {@code e} (no closure descent). */
  private static boolean foundJump(Expr e, App jump) {
    if (e == (Expr) jump) {
      return true;
    }
    return switch (e) {
      case LitE ignored -> false;
      case ConE ignored -> false;
      case OpE ignored -> false;
      case App ignored -> false;
      case TickE t -> foundJump(t.body(), jump);
      case CaseE c -> foundJump(c.scrut(), jump) || altsFoundJump(c, jump);
      case LetE l -> {
        for (Bind b : l.binds()) {
          if (b.rhs() instanceof Closure) {
            continue;
          }
        }
        yield foundJump(l.body(), jump);
      }
    };
  }

  /** Count uses of {@code key} without descending into closures (INF = refuse). */
  private static final int INF = Integer.MAX_VALUE / 2;

  private static int countUses(Expr e, String key, Set<String> shadowed) {
    return switch (e) {
      case LitE ignored -> 0;
      case App a -> {
        int n = (!shadowed.contains(a.fun().key()) && a.fun().key().equals(key)) ? 1 : 0;
        for (Arg arg : a.args()) {
          if (arg instanceof VarArg va && !shadowed.contains(va.id().key())
              && va.id().key().equals(key)) {
            n += 1;
          }
        }
        yield n;
      }
      case ConE c -> countArgUses(c.args(), key, shadowed);
      case OpE op -> countArgUses(op.args(), key, shadowed);
      case TickE t -> countUses(t.body(), key, shadowed);
      case CaseE c -> {
        int n = countUses(c.scrut(), key, shadowed);
        // B3: save-restore instead of one set copy plus one per alternative
        // (see Note [B3 save-restore scope threading]).
        List<String> added = scopeAddOne(null, shadowed, c.binder().id().key());
        for (Alt a : c.alts()) {
          List<String> armAdded = scopeAdded(shadowed, a.binders());
          n = addInf(n, countUses(a.rhs(), key, shadowed));
          scopeRestore(shadowed, armAdded);
        }
        scopeRestore(shadowed, added);
        yield n;
      }
      case LetE l -> {
        // B3: save-restore instead of one set copy per group (see Note [B3
        // save-restore scope threading]).
        List<String> added = null;
        boolean recScope = l.rec() || l.noEscape();
        if (recScope) {
          for (Bind b : l.binds()) {
            added = scopeAddOne(added, shadowed, b.binder().id().key());
          }
        }
        int n = 0;
        for (Bind b : l.binds()) {
          if (b.rhs() instanceof ConRhs con) {
            n = addInf(n, countArgUses(con.args(), key, shadowed));
          } else if (b.rhs() instanceof Closure cl) {
            if (!shadowed.contains(key) && (mentionsBlind(cl.body(), key) || mentionsFree(cl, key))) {
              n = INF;
            }
          }
          if (!recScope) {
            added = scopeAddOne(added, shadowed, b.binder().id().key());
          }
        }
        n = addInf(n, countUses(l.body(), key, shadowed));
        scopeRestore(shadowed, added);
        yield n;
      }
    };
  }

  private static int addInf(int a, int b) {
    long s = (long) a + b;
    return s >= INF ? INF : (int) s;
  }

  private static int countArgUses(List<Arg> args, String key, Set<String> shadowed) {
    int n = 0;
    for (Arg arg : args) {
      if (arg instanceof VarArg va && !shadowed.contains(va.id().key())
          && va.id().key().equals(key)) {
        n++;
      }
    }
    return n;
  }

  /** Formal-use census inside one join body. */
  private static final class FormalUses {
    final List<CaseE> cases = new ArrayList<>();
    int selfForwards;
    boolean bad;
  }

  private static void collectFormalUses(Expr e, String formalKey, String joinKey, int pos,
      Set<String> shadowed, FormalUses out) {
    switch (e) {
      case LitE ignored -> {}
      case ConE c -> {
        for (Arg arg : c.args()) {
          if (arg instanceof VarArg va && !shadowed.contains(va.id().key())
              && va.id().key().equals(formalKey)) {
            out.bad = true;
          }
        }
      }
      case OpE op -> {
        for (Arg arg : op.args()) {
          if (arg instanceof VarArg va && !shadowed.contains(va.id().key())
              && va.id().key().equals(formalKey)) {
            out.bad = true;
          }
        }
      }
      case App a -> {
        boolean isSelfJump = !shadowed.contains(a.fun().key()) && a.fun().key().equals(joinKey);
        if (!shadowed.contains(a.fun().key()) && a.fun().key().equals(formalKey)) {
          out.bad = true;
          return;
        }
        for (int i = 0; i < a.args().size(); i++) {
          Arg arg = a.args().get(i);
          if (arg instanceof VarArg va && !shadowed.contains(va.id().key())
              && va.id().key().equals(formalKey)) {
            if (isSelfJump && i == pos) {
              out.selfForwards++;
            } else {
              out.bad = true;
            }
          }
        }
      }
      case TickE t -> collectFormalUses(t.body(), formalKey, joinKey, pos, shadowed, out);
      case CaseE c -> {
        Expr scrut = unwrapTicks(c.scrut());
        if (scrut instanceof App sa && sa.args().isEmpty()
            && !shadowed.contains(sa.fun().key()) && sa.fun().key().equals(formalKey)) {
          out.cases.add(c);
        } else {
          collectFormalUses(c.scrut(), formalKey, joinKey, pos, shadowed, out);
        }
        // B3: save-restore instead of one set copy plus one per alternative
        // (see Note [B3 save-restore scope threading]).
        List<String> added = scopeAddOne(null, shadowed, c.binder().id().key());
        for (Alt a : c.alts()) {
          List<String> armAdded = scopeAdded(shadowed, a.binders());
          collectFormalUses(a.rhs(), formalKey, joinKey, pos, shadowed, out);
          scopeRestore(shadowed, armAdded);
        }
        scopeRestore(shadowed, added);
      }
      case LetE l -> {
        // B3: save-restore instead of one set copy per group (see Note [B3
        // save-restore scope threading]).
        List<String> added = null;
        boolean recScope = l.rec() || l.noEscape();
        if (recScope) {
          for (Bind b : l.binds()) {
            added = scopeAddOne(added, shadowed, b.binder().id().key());
          }
        }
        for (Bind b : l.binds()) {
          if (b.rhs() instanceof ConRhs con) {
            for (Arg arg : con.args()) {
              if (arg instanceof VarArg va && !shadowed.contains(va.id().key())
                  && va.id().key().equals(formalKey)) {
                out.bad = true;
              }
            }
          } else if (b.rhs() instanceof Closure cl) {
            if (!shadowed.contains(formalKey)
                && (mentionsBlind(cl.body(), formalKey) || mentionsFree(cl, formalKey))) {
              out.bad = true;
            }
          }
          if (!recScope) {
            added = scopeAddOne(added, shadowed, b.binder().id().key());
          }
        }
        collectFormalUses(l.body(), formalKey, joinKey, pos, shadowed, out);
        scopeRestore(shadowed, added);
      }
    }
  }

  private static Expr foldConCasesIn(Expr e, Map<String, Constructor> ctors, FoldCount count) {
    return switch (e) {
      case LitE ignored -> e;
      case App ignored -> e;
      case ConE ignored -> e;
      case OpE ignored -> e;
      case TickE t -> {
        Expr b = foldConCasesIn(t.body(), ctors, count);
        yield b == t.body() ? e : new TickE(t.tick(), b);
      }
      case CaseE c -> {
        Expr scrut = unwrapTicks(c.scrut());
        if (scrut instanceof ConE ce) {
          Constructor desc = ctors.get(ce.con().key());
          // w279-s2c: all-literal ConE scrutinees fold too (fields are
          // constants): the non-escaping box never materializes, leaving
          // Graal PEA nothing to eliminate. Shared nullaries still refuse.
          if (desc != null && eligibleCtor(desc, ce.args().size(), false)
              && !isSharedNullary(desc, ce.args())) {
            Expr folded = foldKnownConCase(c, ce.con(), ce.args(), desc.fieldReps());
            if (folded != null) {
              count.n++;
              yield foldConCasesIn(folded, ctors, count);
            }
          }
        }
        Expr s = foldConCasesIn(c.scrut(), ctors, count);
        List<Alt> alts = new ArrayList<>(c.alts().size());
        boolean ch = s != c.scrut();
        for (Alt a : c.alts()) {
          Expr r = foldConCasesIn(a.rhs(), ctors, count);
          ch |= r != a.rhs();
          alts.add(r == a.rhs() ? a : new Alt(a.c(), a.con(), a.lit(), a.binders(), r));
        }
        yield ch ? new CaseE(s, c.binder(), c.altType(), List.copyOf(alts)) : e;
      }
      case LetE l -> {
        List<Bind> binds = new ArrayList<>(l.binds().size());
        boolean ch = false;
        for (Bind b : l.binds()) {
          if (b.rhs() instanceof Closure cl) {
            // Nested closures get their own hook at emission; never fold
            // across the boundary here.
            binds.add(b);
          } else {
            binds.add(b);
          }
        }
        Expr b = foldConCasesIn(l.body(), ctors, count);
        ch |= b != l.body();
        yield ch ? new LetE(l.noEscape(), l.rec(), List.copyOf(binds), b) : e;
      }
    };
  }

  // --------------------------------------- scalarization planning & rewriting

  private sealed interface ResArg permits ResArg.Forward, ResArg.HasCon {
    record Forward() implements ResArg {}

    record HasCon(DomCon dom, Constructor desc, String var) implements ResArg {}
  }

  /** Per-position jump resolution, before the single-use gate. */
  private record ResPos(Map<App, ResArg> resolved, Map<String, Constructor> cons) {}

  private record CandParam(int index, Binder oldFormal, List<Rep> fieldReps,
      Map<String, Constructor> cons, Map<App, ResArg> resolved, List<CaseE> cases) {}

  private static Expr rootOf(App jump, List<Expr> roots) {
    for (Expr r : roots) {
      if (foundJump(r, jump)) {
        return r;
      }
    }
    return null;
  }

  /** A dominating constructor binding plus where it was bound. */
  private record DomCon(ConRhs con, LetE home, int homeIdx) {}

  /**
   * Resolve one position: every jump passes the same formal (forward) or a
   * dominating word-only constructor. Null when any jump passes anything
   * else.
   */
  private static ResPos resolvePosition(
      String formalKey, int pos, List<App> jumps, List<Expr> roots,
      Map<String, Constructor> ctors) {
    Map<App, ResArg> resolved = new IdentityHashMap<>();
    Map<String, Constructor> jumpCons = new LinkedHashMap<>();
    for (App jump : jumps) {
      Arg a = jump.args().get(pos);
      if (a instanceof VarArg va && va.id().key().equals(formalKey)) {
        resolved.put(jump, new ResArg.Forward());
        continue;
      }
      if (!(a instanceof VarArg va2)) {
        return null;
      }
      Expr root = rootOf(jump, roots);
      if (root == null) {
        return null;
      }
      DomCon dom = findDomCon(root, jump, va2.id().key());
      if (dom == null) {
        return null;
      }
      Constructor desc = ctors.get(dom.con().con().key());
      if (desc == null || !eligibleCtor(desc, dom.con().args().size(), true)) {
        return null;
      }
      resolved.put(jump, new ResArg.HasCon(dom, desc, va2.id().key()));
      jumpCons.put(dom.con().con().key(), desc);
    }
    return new ResPos(resolved, jumpCons);
  }

  /**
   * Check one resolved position: every formal use cooperates (scrutinee of
   * a covering case, or a self-forward) and every case covers the family.
   */
  private static CandParam checkPosition(Expr ownBody, String joinKey, int pos, Binder formal,
      List<App> jumps, List<Expr> roots, ResPos res) {
    String p = formal.id().key();
    FormalUses fu = new FormalUses();
    // See Note [B3 save-restore scope threading]: the scratch scope is
    // mutated in place, so it must be a fresh mutable set (job-1469: an
    // immutable Set.of() threw here and silently disabled scalarization).
    collectFormalUses(ownBody, p, joinKey, pos, new LinkedHashSet<>(), fu);
    if (fu.bad) {
      return null;
    }
    for (Expr r : roots) {
      if (r == ownBody) {
        continue;
      }
      if (countUses(r, p, new LinkedHashSet<>()) != 0) {
        return null;
      }
    }
    if (fu.cases.isEmpty()) {
      return null;
    }
    int words = 0;
    for (Constructor d : res.cons().values()) {
      words = Math.max(words, d.fieldReps().size());
    }
    if (words > MAX_WORD_FIELDS) {
      return null;
    }
    List<Rep> fieldReps = new ArrayList<>(words);
    for (int k = 0; k < words; k++) {
      Rep rep = null;
      for (App jump : jumps) {
        ResArg ra = res.resolved().get(jump);
        if (ra instanceof ResArg.HasCon hc && k < hc.desc().fieldReps().size()) {
          rep = hc.desc().fieldReps().get(k);
          break;
        }
      }
      fieldReps.add(rep == null ? Rep.INT : rep);
    }
    for (CaseE c : fu.cases) {
      if (!checkParamCase(c, res.cons())) {
        return null;
      }
    }
    return new CandParam(pos, formal, List.copyOf(fieldReps), res.cons(), res.resolved(),
        fu.cases);
  }

  /** Whether a nested closure under {@code e} mentions any of {@code joinKeys}. */
  private static boolean hasNestedJoinRef(Expr e, Set<String> joinKeys) {
    return switch (e) {
      case LitE ignored -> false;
      case App ignored -> false;
      case ConE ignored -> false;
      case OpE ignored -> false;
      case TickE t -> hasNestedJoinRef(t.body(), joinKeys);
      case CaseE c -> hasNestedJoinRef(c.scrut(), joinKeys) || altsHaveJoinRef(c, joinKeys);
      case LetE l -> {
        for (Bind b : l.binds()) {
          if (b.rhs() instanceof Closure cl) {
            for (String k : joinKeys) {
              if (mentionsBlind(cl.body(), k) || mentionsFree(cl, k)) {
                yield true;
              }
            }
          }
        }
        yield hasNestedJoinRef(l.body(), joinKeys);
      }
    };
  }

  private static boolean argKeysDisjoint(List<Arg> args, Set<String> keys) {
    for (Arg a : args) {
      if (a instanceof VarArg va && keys.contains(va.id().key())) {
        return false;
      }
    }
    return true;
  }

  private static Ident takeFresh(String name, FreshScope scope) {
    Ident id = freshIdent(name);
    if (!scope.contains(id.key())) {
      scope.add(id.key());
      return id;
    }
    for (int i = 0; i < 1000; i++) {
      Ident alt = freshIdent(name + "$v" + i);
      if (!scope.contains(alt.key())) {
        scope.add(alt.key());
        return alt;
      }
    }
    throw Bail.freshNameExhaustion(name);
  }

  /** Whether an algebraic case cooperates with the scalarized family. */
  private static boolean checkParamCase(CaseE c, Map<String, Constructor> jumpCons) {
    if (!c.altType().t().equals("alg")) {
      return false;
    }
    Map<String, Alt> byCon = new LinkedHashMap<>();
    Alt deflt = null;
    for (Alt a : c.alts()) {
      if (a.c().equals("data")) {
        if (a.con() == null || !jumpCons.containsKey(a.con().key())
            || byCon.containsKey(a.con().key())) {
          return false;
        }
        byCon.put(a.con().key(), a);
      } else if (a.c().equals("default")) {
        if (deflt != null) {
          return false;
        }
        deflt = a;
      } else {
        return false;
      }
    }
    for (String jc : jumpCons.keySet()) {
      if (!byCon.containsKey(jc) && deflt == null) {
        return false;
      }
    }
    for (Map.Entry<String, Alt> e : byCon.entrySet()) {
      Alt a = e.getValue();
      List<Rep> fields = jumpCons.get(e.getKey()).fieldReps();
      if (a.binders().size() != fields.size()) {
        return false;
      }
      for (int i = 0; i < fields.size(); i++) {
        Binder pb = a.binders().get(i);
        if (pb.reps().size() != 1 || !pb.reps().get(0).equals(fields.get(i))) {
          return false;
        }
      }
      if (!binderClear(c, a.rhs())) {
        return false;
      }
    }
    if (deflt != null) {
      if (!deflt.binders().isEmpty() || !binderClear(c, deflt.rhs())) {
        return false;
      }
    }
    return true;
  }

  /**
   * Join state scalarization (phi-merging): split word-only constructor
   * formals into tag+field formals across all same-group jumps.
   */
  static LetE scalarizeJoins(LetE let, Map<String, Constructor> ctors, Set<String> avoid) {
    return scalarizeJoins(let, ctors, new FreshScope(avoid, Set.of()));
  }

  // See Note [Union freshness scope].
  private static LetE scalarizeJoins(LetE let, Map<String, Constructor> ctors, FreshScope scope) {
    if (!let.noEscape() || let.binds().isEmpty()) {
      return let;
    }
    if (Wave9Region.countNodesFull(let, SCOPE_NODE_BUDGET) > SCOPE_NODE_BUDGET) {
      return let;
    }
    List<Bind> binds = let.binds();
    List<Closure> closures = new ArrayList<>(binds.size());
    for (Bind b : binds) {
      if (!(b.rhs() instanceof Closure cl)) {
        return let;
      }
      closures.add(cl);
    }
    Set<String> joinKeys = new LinkedHashSet<>();
    for (Bind b : binds) {
      joinKeys.add(b.binder().id().key());
    }
    for (Closure cl : closures) {
      if (hasNestedJoinRef(cl.body(), joinKeys)) {
        return let;
      }
    }
    if (hasNestedJoinRef(let.body(), joinKeys)) {
      return let;
    }
    List<Expr> roots = new ArrayList<>(closures.size() + 1);
    for (Closure cl : closures) {
      roots.add(cl.body());
    }
    roots.add(let.body());
    Map<String, JoinRewrite> rewrites = new LinkedHashMap<>();
    for (int ji = 0; ji < binds.size(); ji++) {
      Bind b = binds.get(ji);
      Closure cl = closures.get(ji);
      String joinKey = b.binder().id().key();
      JumpAcc acc = new JumpAcc();
      for (Expr r : roots) {
        collectJumps(r, joinKey, acc);
      }
      if (acc.refused || acc.jumps.isEmpty()) {
        continue;
      }
      int arity = cl.args().size();
      boolean saturated = true;
      for (App j : acc.jumps) {
        if (j.args().size() != arity) {
          saturated = false;
          break;
        }
      }
      if (!saturated) {
        continue;
      }
      // Phase 1: resolve every reference-lane position over all jumps.
      Map<Integer, ResPos> resByPos = new LinkedHashMap<>();
      for (int i = 0; i < arity; i++) {
        Binder f = cl.args().get(i);
        if (f.reps().size() != 1 || !f.reps().get(0).isRef() || f.reps().get(0).isVoid()) {
          continue;
        }
        ResPos rp = resolvePosition(f.id().key(), i, acc.jumps, roots, ctors);
        if (rp != null) {
          resByPos.put(i, rp);
        }
      }
      if (resByPos.isEmpty()) {
        continue;
      }
      // Phase 2: every constructor temporary is used exactly at its
      // resolved jumps (scope-local count; anything else refuses the join).
      Map<String, DomCon> domByVar = new LinkedHashMap<>();
      Map<String, Integer> occByVar = new LinkedHashMap<>();
      for (ResPos rp : resByPos.values()) {
        for (ResArg ra : rp.resolved().values()) {
          if (ra instanceof ResArg.HasCon hc) {
            domByVar.putIfAbsent(hc.var(), hc.dom());
            occByVar.merge(hc.var(), 1, Integer::sum);
          }
        }
      }
      boolean useOk = true;
      for (Map.Entry<String, DomCon> e : domByVar.entrySet()) {
        int total = countScopeUses(e.getValue().home(), e.getValue().homeIdx(), e.getKey());
        if (total != occByVar.getOrDefault(e.getKey(), 0)) {
          useOk = false;
          break;
        }
      }
      if (!useOk) {
        continue;
      }
      // Phase 3: per-position cooperation checks.
      Map<Integer, CandParam> cands = new LinkedHashMap<>();
      Set<String> candidateKeys = new LinkedHashSet<>();
      for (Map.Entry<Integer, ResPos> e : resByPos.entrySet()) {
        CandParam cp = checkPosition(cl.body(), joinKey, e.getKey(), cl.args().get(e.getKey()),
            acc.jumps, roots, e.getValue());
        if (cp != null) {
          cands.put(e.getKey(), cp);
          candidateKeys.add(cl.args().get(e.getKey()).id().key());
        }
      }
      if (cands.isEmpty()) {
        continue;
      }
      Map<Integer, CandParam> kept = new LinkedHashMap<>();
      for (Map.Entry<Integer, CandParam> e : cands.entrySet()) {
        boolean ok = true;
        for (ResArg ra : e.getValue().resolved().values()) {
          if (ra instanceof ResArg.HasCon hc
              && !argKeysDisjoint(hc.dom().con().args(), candidateKeys)) {
            ok = false;
            break;
          }
        }
        if (ok) {
          kept.put(e.getKey(), e.getValue());
        }
      }
      if (kept.isEmpty()) {
        continue;
      }
      JoinRewrite rw = buildJoinRewrite(cl, joinIdxOf(binds, joinKey), kept, scope);
      if (!rw.params().isEmpty()) {
        rewrites.put(joinKey, rw);
      }
    }
    if (rewrites.isEmpty()) {
      return let;
    }
    // W17-HF2: never partially scalarize a multi-join candidate group. When
    // the group could otherwise lower through the shared state-machine path
    // (uniform formal lane shapes across members), scalarizing only some
    // members (or widening them to divergent shapes) would break that
    // uniformity gate and force one block per join. Either every member
    // rewrites to the same lane shape, or the whole group keeps its legacy
    // form. (Multi-join machines set smallFrame=false, so the $direct slot
    // budget never binds here; width stays tiny because scalarization only
    // widens kept reference formals into a tag plus at most four word
    // fields.)
    if (isMultiJoinCandidate(let) && !uniformScalarization(binds, rewrites)) {
      return let;
    }
    GroupRewrite gr = new GroupRewrite(rewrites);
    List<Bind> nbinds = new ArrayList<>(binds.size());
    for (int ji = 0; ji < binds.size(); ji++) {
      Bind b = binds.get(ji);
      Closure cl = closures.get(ji);
      JoinRewrite rw = rewrites.get(b.binder().id().key());
      List<Binder> formals = rw == null ? cl.args() : rw.newFormals();
      nbinds.add(new Bind(b.binder(), new Closure(cl.update(), cl.ccs(), cl.free(), formals,
          rewriteScalars(cl.body(), gr), cl.typeReps(), cl.deadEnd())));
    }
    Expr nbody = rewriteScalars(let.body(), gr);
    long params = 0;
    for (JoinRewrite rw : rewrites.values()) {
      params += rw.params().size();
    }
    addStats(0, 0, 0, rewrites.size(), params, 0);
    return new LetE(let.noEscape(), let.rec(), List.copyOf(nbinds), nbody);
  }

  private static int joinIdxOf(List<Bind> binds, String joinKey) {
    for (int i = 0; i < binds.size(); i++) {
      if (binds.get(i).binder().id().key().equals(joinKey)) {
        return i;
      }
    }
    return 0;
  }

  /**
   * W17-HF2: true when {@code let} is shaped like an admissible multi-join
   * state-machine group: a recursive no-escape group of two to six closures
   * with identical formal lane shapes where every member applies at least
   * one group member. Mirrors the structural gates of the shared
   * state-machine lowering (which additionally checks register capacity,
   * node budgets, and tail position at emission and fails closed there).
   */
  private static boolean isMultiJoinCandidate(LetE let) {
    if (!let.noEscape() || !let.rec()) {
      return false;
    }
    int n = let.binds().size();
    if (n < 2 || n > 6) {
      return false;
    }
    Set<String> group = new LinkedHashSet<>();
    for (Bind b : let.binds()) {
      if (!(b.rhs() instanceof Closure)) {
        return false;
      }
      group.add(b.binder().id().key());
    }
    List<Byte> shape0 = null;
    for (Bind b : let.binds()) {
      List<Byte> s = joinLaneShape(((Closure) b.rhs()).args());
      if (s == null) {
        return false;
      }
      if (shape0 == null) {
        shape0 = s;
      } else if (!shape0.equals(s)) {
        return false;
      }
    }
    for (Bind b : let.binds()) {
      Expr body = ((Closure) b.rhs()).body();
      boolean callsGroup = false;
      for (String g : group) {
        if (mentionsBlind(body, g)) {
          callsGroup = true;
          break;
        }
      }
      if (!callsGroup) {
        return false;
      }
    }
    return true;
  }

  /** Per-formal lane kind: 0 void, 1 word, 2 reference; null when mixed. */
  private static List<Byte> joinLaneShape(List<Binder> formals) {
    List<Byte> out = new ArrayList<>(formals.size());
    for (Binder a : formals) {
      if (isVoidBinder(a)) {
        out.add((byte) 0);
      } else if (a.reps().size() != 1) {
        return null;
      } else if (a.reps().get(0).isRef()) {
        out.add((byte) 2);
      } else {
        out.add((byte) 1);
      }
    }
    return out;
  }

  /**
   * W17-HF2: true when every group member rewrote to the same widened lane
   * shape, so the shared state-machine uniformity gate still sees the group
   * it would have seen without scalarization.
   */
  private static boolean uniformScalarization(List<Bind> binds, Map<String, JoinRewrite> rewrites) {
    if (rewrites.size() != binds.size()) {
      return false;
    }
    List<Byte> shape0 = null;
    for (Bind b : binds) {
      JoinRewrite rw = rewrites.get(b.binder().id().key());
      if (rw == null) {
        return false;
      }
      List<Byte> s = joinLaneShape(rw.newFormals());
      if (s == null) {
        return false;
      }
      if (shape0 == null) {
        shape0 = s;
      } else if (!shape0.equals(s)) {
        return false;
      }
    }
    return true;
  }

  private record JoinRewrite(String joinKey, List<Binder> newFormals,
      Map<Integer, CandParam> params, Map<App, List<Arg>> jumpArgs,
      Map<CaseE, CaseE> caseRewrites) {}

  private record GroupRewrite(Map<String, JoinRewrite> joins) {}

  private static JoinRewrite buildJoinRewrite(Closure cl, int joinIdx,
      Map<Integer, CandParam> kept, FreshScope taken) {
    List<Binder> newFormals = new ArrayList<>();
    Map<CandParam, List<Ident>> fieldIdents = new IdentityHashMap<>();
    Map<CandParam, Ident> tagIdents = new IdentityHashMap<>();
    for (int i = 0; i < cl.args().size(); i++) {
      CandParam cp = kept.get(i);
      if (cp == null) {
        newFormals.add(cl.args().get(i));
        continue;
      }
      String base = cp.oldFormal().id().name();
      Ident tagId = takeFresh(base + "$t" + joinIdx + "_" + i, taken);
      List<Ident> fids = new ArrayList<>(cp.fieldReps().size());
      for (int k = 0; k < cp.fieldReps().size(); k++) {
        fids.add(takeFresh(base + "$w" + joinIdx + "_" + i + "_" + k, taken));
      }
      tagIdents.put(cp, tagId);
      fieldIdents.put(cp, List.copyOf(fids));
      List<Binder> expanded = new ArrayList<>(1 + fids.size());
      expanded.add(new Binder(tagId, List.of(Rep.INT), false));
      for (int k = 0; k < fids.size(); k++) {
        expanded.add(new Binder(fids.get(k), List.of(cp.fieldReps().get(k)), false));
      }
      newFormals.addAll(expanded);
    }
    Map<App, List<Arg>> jumpArgs = new IdentityHashMap<>();
    for (Map.Entry<Integer, CandParam> e : kept.entrySet()) {
      int pos = e.getKey();
      CandParam cp = e.getValue();
      List<Ident> fids = fieldIdents.get(cp);
      for (Map.Entry<App, ResArg> re : cp.resolved().entrySet()) {
        App jump = re.getKey();
        jumpArgs.computeIfAbsent(jump, x -> new ArrayList<>(jump.args()));
        List<Arg> splice = new ArrayList<>();
        ResArg ra = re.getValue();
        if (ra instanceof ResArg.Forward) {
          splice.add(new VarArg(tagIdents.get(cp)));
          for (Ident fid : fids) {
            splice.add(new VarArg(fid));
          }
        } else if (ra instanceof ResArg.HasCon hc) {
          splice.add(new LitArg(intLit(String.valueOf(hc.desc().tag()))));
          splice.addAll(hc.dom().con().args());
          for (int p = hc.dom().con().args().size(); p < cp.fieldReps().size(); p++) {
            splice.add(new LitArg(intLit("0")));
          }
        } else {
          throw new Bail("unresolved jump arg");
        }
        jumpArgs.put(jump, spliceJumpArgs(jumpArgs.get(jump), kept, pos, splice));
      }
    }
    Map<CaseE, CaseE> caseRewrites = new IdentityHashMap<>();
    for (Map.Entry<Integer, CandParam> e : kept.entrySet()) {
      CandParam cp = e.getValue();
      Ident tagId = tagIdents.get(cp);
      List<Ident> fids = fieldIdents.get(cp);
      Ident caseBinder =
          takeFresh(cp.oldFormal().id().name() + "$c" + joinIdx + "_" + e.getKey(), taken);
      for (CaseE c : cp.cases()) {
        caseRewrites.put(c, rewriteParamCase(c, cp, tagId, fids, caseBinder));
      }
    }
    return new JoinRewrite("", List.copyOf(newFormals), kept, jumpArgs, caseRewrites);
  }

  /**
   * Splice one position's scalar arguments into a jump argument list.
   * Positions are processed in ascending order, so every position before
   * {@code pos} is already widened and every position after it still holds
   * its single original argument.
   */
  private static List<Arg> spliceJumpArgs(
      List<Arg> cur, Map<Integer, CandParam> kept, int pos, List<Arg> splice) {
    int offset = 0;
    for (int a = 0; a < pos; a++) {
      CandParam other = kept.get(a);
      offset += other == null ? 1 : 1 + other.fieldReps().size();
    }
    if (offset >= cur.size()) {
      throw new Bail("jump splice underflow");
    }
    List<Arg> out = new ArrayList<>(cur.size() + splice.size());
    out.addAll(cur.subList(0, offset));
    out.addAll(splice);
    out.addAll(cur.subList(offset + 1, cur.size()));
    return List.copyOf(out);
  }

  /** Rewrite one scrutinizing case into a primitive tag dispatch. */
  private static CaseE rewriteParamCase(CaseE c, CandParam cp, Ident tagId, List<Ident> fieldIds,
      Ident caseBinder) {
    Map<String, Alt> byCon = new LinkedHashMap<>();
    Alt deflt = null;
    for (Alt a : c.alts()) {
      if (a.c().equals("data") && a.con() != null) {
        byCon.put(a.con().key(), a);
      } else if (a.c().equals("default")) {
        deflt = a;
      }
    }
    List<Map.Entry<String, Constructor>> sorted = new ArrayList<>(cp.cons().entrySet());
    sorted.sort((d1, d2) -> Integer.compare(d1.getValue().tag(), d2.getValue().tag()));
    List<Alt> nalts = new ArrayList<>(sorted.size() + 1);
    for (Map.Entry<String, Constructor> en : sorted) {
      Alt a = byCon.get(en.getKey());
      Expr rhs;
      if (a != null) {
        rhs = a.rhs();
        for (int i = 0; i < a.binders().size(); i++) {
          rhs =
              substVar(rhs, a.binders().get(i).id().key(), new VarArg(fieldIds.get(i)), new LinkedHashSet<>());
        }
      } else {
        rhs = deflt.rhs();
      }
      nalts.add(
          new Alt("lit", null, intLit(String.valueOf(en.getValue().tag())), List.of(), rhs));
    }
    if (deflt != null) {
      nalts.add(new Alt("default", null, null, List.of(), deflt.rhs()));
    }
    return new CaseE(new App(tagId, List.of()), new Binder(caseBinder, List.of(Rep.INT), false),
        new AltType("prim", 0, null, Rep.INT), List.copyOf(nalts));
  }

  // ---------------------------------------------- local closure virtualization

  /** Saturated local call sites of one closure candidate. */
  private static final class CallAcc {
    final List<App> sites = new ArrayList<>();
    boolean refused;
  }

  private static void collectCalls(Expr e, String funKey, int arity, Set<String> shadowed,
      CallAcc acc) {
    switch (e) {
      case LitE ignored -> {}
      case ConE c -> {
        for (Arg arg : c.args()) {
          if (arg instanceof VarArg va && !shadowed.contains(va.id().key())
              && va.id().key().equals(funKey)) {
            acc.refused = true;
          }
        }
      }
      case OpE op -> {
        for (Arg arg : op.args()) {
          if (arg instanceof VarArg va && !shadowed.contains(va.id().key())
              && va.id().key().equals(funKey)) {
            acc.refused = true;
          }
        }
      }
      case App a -> {
        if (!shadowed.contains(a.fun().key()) && a.fun().key().equals(funKey)) {
          if (a.args().size() == arity) {
            acc.sites.add(a);
          } else {
            acc.refused = true;
          }
        }
        for (Arg arg : a.args()) {
          if (arg instanceof VarArg va && !shadowed.contains(va.id().key())
              && va.id().key().equals(funKey)) {
            acc.refused = true;
          }
        }
      }
      case TickE t -> collectCalls(t.body(), funKey, arity, shadowed, acc);
      case CaseE c -> {
        collectCalls(c.scrut(), funKey, arity, shadowed, acc);
        // B3: save-restore instead of one set copy plus one per alternative
        // (see Note [B3 save-restore scope threading]).
        List<String> added = scopeAddOne(null, shadowed, c.binder().id().key());
        for (Alt a : c.alts()) {
          List<String> armAdded = scopeAdded(shadowed, a.binders());
          collectCalls(a.rhs(), funKey, arity, shadowed, acc);
          scopeRestore(shadowed, armAdded);
        }
        scopeRestore(shadowed, added);
      }
      case LetE l -> {
        // B3: save-restore instead of one set copy per group (see Note [B3
        // save-restore scope threading]).
        List<String> added = null;
        boolean recScope = l.rec() || l.noEscape();
        if (recScope) {
          for (Bind b : l.binds()) {
            added = scopeAddOne(added, shadowed, b.binder().id().key());
          }
        }
        for (Bind b : l.binds()) {
          if (b.rhs() instanceof ConRhs con) {
            for (Arg arg : con.args()) {
              if (arg instanceof VarArg va && !shadowed.contains(va.id().key())
                  && va.id().key().equals(funKey)) {
                acc.refused = true;
              }
            }
          } else if (b.rhs() instanceof Closure cl) {
            if (!shadowed.contains(funKey)
                && (mentionsBlind(cl.body(), funKey) || mentionsFree(cl, funKey))) {
              acc.refused = true;
            }
          }
          if (!recScope) {
            added = scopeAddOne(added, shadowed, b.binder().id().key());
          }
        }
        collectCalls(l.body(), funKey, arity, shadowed, acc);
        scopeRestore(shadowed, added);
      }
    }
  }

  /** Every binder ident introduced inside a closure body (first occurrence wins). */
  private static void collectBinderIdents(Expr e, Map<String, Ident> out) {
    switch (e) {
      case LitE ignored -> {}
      case App ignored -> {}
      case ConE ignored -> {}
      case OpE ignored -> {}
      case TickE t -> collectBinderIdents(t.body(), out);
      case CaseE c -> {
        out.putIfAbsent(c.binder().id().key(), c.binder().id());
        collectBinderIdents(c.scrut(), out);
        for (Alt a : c.alts()) {
          for (Binder b : a.binders()) {
            out.putIfAbsent(b.id().key(), b.id());
          }
          collectBinderIdents(a.rhs(), out);
        }
      }
      case LetE l -> {
        for (Bind b : l.binds()) {
          out.putIfAbsent(b.binder().id().key(), b.binder().id());
          if (b.rhs() instanceof Closure cl) {
            for (Binder a : cl.args()) {
              out.putIfAbsent(a.id().key(), a.id());
            }
            collectBinderIdents(cl.body(), out);
          }
        }
        collectBinderIdents(l.body(), out);
      }
    }
  }

  /** Rename every occurrence and binder named by {@code renames} (keys unique). */
  private static Expr renameKeys(Expr e, Map<String, Ident> renames) {
    if (renames.isEmpty()) {
      return e;
    }
    return switch (e) {
      case LitE ignored -> e;
      case App a -> {
        Ident fun = renames.getOrDefault(a.fun().key(), a.fun());
        List<Arg> nargs = new ArrayList<>(a.args().size());
        boolean ch = fun != a.fun();
        for (Arg arg : a.args()) {
          // B3: one map probe (the old shape probed twice per renamed variable).
          Ident renamed = arg instanceof VarArg va ? renames.get(va.id().key()) : null;
          if (renamed != null) {
            nargs.add(new VarArg(renamed));
            ch = true;
          } else {
            nargs.add(arg);
          }
        }
        yield ch ? new App(fun, List.copyOf(nargs)) : e;
      }
      case ConE c -> {
        List<Arg> nargs = new ArrayList<>(c.args().size());
        boolean ch = false;
        for (Arg arg : c.args()) {
          // B3: one map probe (the old shape probed twice per renamed variable).
          Ident renamed = arg instanceof VarArg va ? renames.get(va.id().key()) : null;
          if (renamed != null) {
            nargs.add(new VarArg(renamed));
            ch = true;
          } else {
            nargs.add(arg);
          }
        }
        yield ch ? new ConE(c.con(), List.copyOf(nargs), c.argReps()) : e;
      }
      case OpE op -> {
        List<Arg> nargs = new ArrayList<>(op.args().size());
        boolean ch = false;
        for (Arg arg : op.args()) {
          // B3: one map probe (the old shape probed twice per renamed variable).
          Ident renamed = arg instanceof VarArg va ? renames.get(va.id().key()) : null;
          if (renamed != null) {
            nargs.add(new VarArg(renamed));
            ch = true;
          } else {
            nargs.add(arg);
          }
        }
        yield ch
            ? new OpE(op.op(), List.copyOf(nargs), op.resultReps(), op.resultTycon())
            : e;
      }
      case TickE t -> {
        Expr b = renameKeys(t.body(), renames);
        yield b == t.body() ? e : new TickE(t.tick(), b);
      }
      case CaseE c -> {
        Expr s = renameKeys(c.scrut(), renames);
        Binder nb = renameBinder(c.binder(), renames);
        List<Alt> alts = new ArrayList<>(c.alts().size());
        boolean ch = s != c.scrut() || nb != c.binder();
        for (Alt a : c.alts()) {
          List<Binder> nbs = new ArrayList<>(a.binders().size());
          for (Binder b : a.binders()) {
            Binder rb = renameBinder(b, renames);
            ch |= rb != b;
            nbs.add(rb);
          }
          Expr r = renameKeys(a.rhs(), renames);
          ch |= r != a.rhs();
          alts.add(!ch && r == a.rhs() ? a : new Alt(a.c(), a.con(), a.lit(), List.copyOf(nbs), r));
        }
        yield ch ? new CaseE(s, nb, c.altType(), List.copyOf(alts)) : e;
      }
      case LetE l -> {
        List<Bind> binds = new ArrayList<>(l.binds().size());
        boolean ch = false;
        for (Bind b : l.binds()) {
          Binder nb = renameBinder(b.binder(), renames);
          ch |= nb != b.binder();
          if (b.rhs() instanceof ConRhs con) {
            List<Arg> nargs = new ArrayList<>(con.args().size());
            for (Arg arg : con.args()) {
              // B3: one map probe (the old shape probed twice per renamed variable).
              Ident renamed = arg instanceof VarArg va ? renames.get(va.id().key()) : null;
              if (renamed != null) {
                nargs.add(new VarArg(renamed));
                ch = true;
              } else {
                nargs.add(arg);
              }
            }
            binds.add(ch ? new Bind(nb, new ConRhs(con.ccs(), con.con(), List.copyOf(nargs),
                con.ticks())) : b);
          } else if (b.rhs() instanceof Closure cl) {
            List<Binder> nargs = new ArrayList<>(cl.args().size());
            boolean ac = false;
            for (Binder a : cl.args()) {
              Binder ra = renameBinder(a, renames);
              ac |= ra != a;
              nargs.add(ra);
            }
            List<Ident> nfree = new ArrayList<>(cl.free().size());
            for (Ident v : cl.free()) {
              nfree.add(renames.getOrDefault(v.key(), v));
              ac |= nfree.get(nfree.size() - 1) != v;
            }
            Expr nb2 = renameKeys(cl.body(), renames);
            ch |= ac || nb2 != cl.body() || nb != b.binder();
            binds.add(!ac && nb2 == cl.body() && nb == b.binder() ? b
                : new Bind(nb, new Closure(cl.update(), cl.ccs(), List.copyOf(nfree),
                    List.copyOf(nargs), nb2, cl.typeReps(), cl.deadEnd())));
          } else {
            binds.add(b);
          }
        }
        Expr b = renameKeys(l.body(), renames);
        ch |= b != l.body();
        yield ch ? new LetE(l.noEscape(), l.rec(), List.copyOf(binds), b) : e;
      }
    };
  }

  private static Binder renameBinder(Binder b, Map<String, Ident> renames) {
    Ident n = renames.get(b.id().key());
    return n == null ? b : new Binder(n, b.reps(), b.exported());
  }

  /**
   * W17-HF2: distinct binders inlining would newly introduce: every binder
   * bound in the closure body except its formals (which the beta-reduction
   * substitutes away). Each surviving binder mints one fresh JVM local per
   * duplicated call site.
   */
  private static int addedBinders(Closure cl) {
    Set<String> formals = new LinkedHashSet<>();
    for (Binder a : cl.args()) {
      formals.add(a.id().key());
    }
    Set<String> bound = new LinkedHashSet<>();
    collectBoundKeys(cl.body(), bound);
    bound.removeAll(formals);
    return bound.size();
  }

  /** Every binder key bound anywhere in {@code e}. */
  private static void collectBoundKeys(Expr e, Set<String> out) {
    switch (e) {
      case LitE ignored -> {}
      case App ignored -> {}
      case ConE ignored -> {}
      case OpE ignored -> {}
      case TickE t -> collectBoundKeys(t.body(), out);
      case CaseE c -> {
        out.add(c.binder().id().key());
        collectBoundKeys(c.scrut(), out);
        for (Alt a : c.alts()) {
          for (Binder b : a.binders()) {
            out.add(b.id().key());
          }
          collectBoundKeys(a.rhs(), out);
        }
      }
      case LetE l -> {
        for (Bind b : l.binds()) {
          out.add(b.binder().id().key());
          if (b.rhs() instanceof Closure cl) {
            for (Binder a : cl.args()) {
              out.add(a.id().key());
            }
            collectBoundKeys(cl.body(), out);
          }
        }
        collectBoundKeys(l.body(), out);
      }
    }
  }

  /**
   * W17-HF2: true when {@code e} evaluates a call outside tail position
   * (inside a case scrutinee, transitively), without descending into nested
   * closure bodies (call sites never live there). Such a call keeps a live
   * continuation across the call; duplicating binders into this scope would
   * bloat that continuation's live set.
   */
  private static boolean hasNonTailCall(Expr e) {
    return switch (e) {
      case LitE ignored -> false;
      case App ignored -> false;
      case ConE ignored -> false;
      case OpE ignored -> false;
      case TickE t -> hasNonTailCall(t.body());
      case CaseE c -> {
        if (hasCallUnder(c.scrut())) {
          yield true;
        }
        boolean found = false;
        for (Alt a : c.alts()) {
          found |= hasNonTailCall(a.rhs());
        }
        yield found;
      }
      case LetE l -> hasNonTailCall(l.body());
    };
  }

  /** True when {@code e} contains any application, never crossing a closure. */
  private static boolean hasCallUnder(Expr e) {
    return switch (e) {
      case LitE ignored -> false;
      case App ignored -> true;
      case ConE ignored -> false;
      case OpE ignored -> false;
      case TickE t -> hasCallUnder(t.body());
      case CaseE c -> {
        if (hasCallUnder(c.scrut())) {
          yield true;
        }
        boolean found = false;
        for (Alt a : c.alts()) {
          found |= hasCallUnder(a.rhs());
        }
        yield found;
      }
      case LetE l -> hasCallUnder(l.body());
    };
  }

  /**
   * Virtualize non-recursive local closures that are only ever
   * saturated-called locally: beta-reduce at each call site (bounded by
   * {@link #MAX_INLINE_NODES} body nodes and {@link #MAX_INLINE_SITES} call
   * sites) and drop the bind. Dead (never-called) closures drop outright.
   */
  static LetE inlineLocalClosures(LetE let, Set<String> avoid) {
    return inlineLocalClosures(let, new FreshScope(avoid, keysOfLet(let)));
  }

  // See Note [Union freshness scope].
  private static LetE inlineLocalClosures(LetE let, FreshScope scope) {
    if (let.noEscape() || let.rec()) {
      return let;
    }
    if (Wave9Region.countNodesFull(let, SCOPE_NODE_BUDGET) > SCOPE_NODE_BUDGET) {
      return let;
    }
    List<Bind> binds = let.binds();
    // B3: sized for the whole group (add(0, ..) only shrinks the spare tail).
    List<Bind> laterFinal = new ArrayList<>(binds.size());
    Expr bodyFinal = let.body();
    long inlined = 0;
    for (int i = binds.size() - 1; i >= 0; i--) {
      Bind b = binds.get(i);
      if (!(b.rhs() instanceof Closure cl) || cl.args().isEmpty() || cl.deadEnd()) {
        laterFinal.add(0, b);
        continue;
      }
      boolean simpleFormals = true;
      for (Binder f : cl.args()) {
        if (f.reps().size() != 1 || f.reps().get(0).isVoid()) {
          simpleFormals = false;
          break;
        }
      }
      if (!simpleFormals) {
        laterFinal.add(0, b);
        continue;
      }
      if (Wave9Region.countNodesFull(cl.body(), MAX_INLINE_NODES) > MAX_INLINE_NODES) {
        laterFinal.add(0, b);
        continue;
      }
      String fkey = b.binder().id().key();
      if (mentionsBlind(cl.body(), fkey)) {
        laterFinal.add(0, b);
        continue;
      }
      CallAcc acc = new CallAcc();
      Set<String> shadowed = new LinkedHashSet<>();
      for (Bind lb : laterFinal) {
        if (lb.rhs() instanceof ConRhs) {
          // Constructor args cannot name the closure without refusing below.
        } else if (lb.rhs() instanceof Closure lc) {
          if (mentionsBlind(lc.body(), fkey) || mentionsFree(lc, fkey)) {
            acc.refused = true;
          }
        }
        shadowed.add(lb.binder().id().key());
      }
      if (!acc.refused) {
        for (Bind lb : laterFinal) {
          // Calls inside later right-hand sides: only constructors (no
          // expressions) besides closures, already checked above.
        }
        collectCalls(bodyFinal, fkey, cl.args().size(), shadowed, acc);
      }
      if (acc.refused || acc.sites.size() > MAX_INLINE_SITES) {
        laterFinal.add(0, b);
        continue;
      }
      // W17-HF2: slot/frame guard. Beta-reducing the closure duplicates its
      // binder-heavy body at every call site, which can push the enclosing
      // method past the direct-call frame budget and disqualify the
      // enclosing function and its call sites from $direct. A binder-free
      // body (straight-line primop/con code, like a bump helper) adds no
      // locals and always inlines. Otherwise cap the fresh-slot growth and
      // refuse when the target body already evaluates calls outside tail
      // position, where the duplicated binders would bloat the live
      // continuation state at those call sites.
      int added = addedBinders(cl);
      if (added > 0) {
        if ((long) acc.sites.size() * added * 2 > MAX_INLINE_ADDED_SLOTS
            || hasNonTailCall(bodyFinal)) {
          laterFinal.add(0, b);
          continue;
        }
      }
      Map<String, Ident> cbodyIdents = new LinkedHashMap<>();
      for (Binder f : cl.args()) {
        cbodyIdents.putIfAbsent(f.id().key(), f.id());
      }
      collectBinderIdents(cl.body(), cbodyIdents);
      int siteIdx = 0;
      for (App site : acc.sites) {
        Set<String> callArgs = argVarKeys(site.args());
        // Always freshen: copies share binder keys with each other, and the
        // fresh keys avoid the call arguments, so no capture is possible.
        Map<String, Ident> renames = new LinkedHashMap<>();
        for (Map.Entry<String, Ident> en : cbodyIdents.entrySet()) {
          if (callArgs.contains(en.getKey())) {
            throw new Bail("call argument captures closure binder");
          }
          Ident fresh = takeFresh(en.getValue().name() + "$inl" + siteIdx, scope);
          renames.put(en.getKey(), fresh);
        }
        Expr inlinedBody = renameKeys(cl.body(), renames);
        for (int f = 0; f < cl.args().size(); f++) {
          String fk = cl.args().get(f).id().key();
          Ident rfk = renames.get(fk);
          inlinedBody = substVar(inlinedBody, rfk.key(), site.args().get(f), new LinkedHashSet<>());
        }
        bodyFinal = replaceNode(bodyFinal, site, inlinedBody);
        siteIdx++;
      }
      inlined++;
    }
    if (inlined == 0) {
      return let;
    }
    addStats(0, 0, 0, 0, 0, inlined);
    return new LetE(let.noEscape(), let.rec(), List.copyOf(laterFinal), bodyFinal);
  }

  /** Replace the exact node {@code target} with {@code replacement}. */
  private static Expr replaceNode(Expr e, App target, Expr replacement) {
    if (e == (Expr) target) {
      return replacement;
    }
    return switch (e) {
      case LitE ignored -> e;
      case App a -> e;
      case ConE ignored -> e;
      case OpE ignored -> e;
      case TickE t -> {
        Expr b = replaceNode(t.body(), target, replacement);
        yield b == t.body() ? e : new TickE(t.tick(), b);
      }
      case CaseE c -> {
        Expr s = replaceNode(c.scrut(), target, replacement);
        List<Alt> alts = new ArrayList<>(c.alts().size());
        boolean ch = s != c.scrut();
        for (Alt a : c.alts()) {
          Expr r = replaceNode(a.rhs(), target, replacement);
          ch |= r != a.rhs();
          alts.add(r == a.rhs() ? a : new Alt(a.c(), a.con(), a.lit(), a.binders(), r));
        }
        yield ch ? new CaseE(s, c.binder(), c.altType(), List.copyOf(alts)) : e;
      }
      case LetE l -> {
        List<Bind> binds = new ArrayList<>(l.binds().size());
        boolean ch = false;
        for (Bind b : l.binds()) {
          if (b.rhs() instanceof Closure cl) {
            Expr nb = replaceNode(cl.body(), target, replacement);
            ch |= nb != cl.body();
            binds.add(nb == cl.body() ? b
                : new Bind(b.binder(), new Closure(cl.update(), cl.ccs(), cl.free(), cl.args(),
                    nb, cl.typeReps(), cl.deadEnd())));
          } else {
            binds.add(b);
          }
        }
        Expr b = replaceNode(l.body(), target, replacement);
        ch |= b != l.body();
        yield ch ? new LetE(l.noEscape(), l.rec(), List.copyOf(binds), b) : e;
      }
    };
  }

  /** Rewrite jumps and recorded cases for every scalarized join. */
  private static Expr rewriteScalars(Expr e, GroupRewrite gr) {
    return switch (e) {
      case LitE ignored -> e;
      case ConE ignored -> e;
      case OpE ignored -> e;
      case TickE t -> {
        Expr b = rewriteScalars(t.body(), gr);
        yield b == t.body() ? e : new TickE(t.tick(), b);
      }
      case App a -> {
        JoinRewrite rw = gr.joins().get(a.fun().key());
        if (rw == null) {
          yield e;
        }
        List<Arg> nargs = rw.jumpArgs().get(a);
        if (nargs == null) {
          throw new Bail("jump without scalar plan");
        }
        yield new App(a.fun(), nargs);
      }
      case CaseE c -> {
        for (JoinRewrite rw : gr.joins().values()) {
          CaseE rep = rw.caseRewrites().get(c);
          if (rep != null) {
            yield rewriteScalars(rep, gr);
          }
        }
        Expr s = rewriteScalars(c.scrut(), gr);
        List<Alt> alts = new ArrayList<>(c.alts().size());
        boolean ch = s != c.scrut();
        for (Alt a : c.alts()) {
          Expr r = rewriteScalars(a.rhs(), gr);
          ch |= r != a.rhs();
          alts.add(r == a.rhs() ? a : new Alt(a.c(), a.con(), a.lit(), a.binders(), r));
        }
        yield ch ? new CaseE(s, c.binder(), c.altType(), List.copyOf(alts)) : e;
      }
      case LetE l -> {
        Expr b = rewriteScalars(l.body(), gr);
        yield b != l.body() ? new LetE(l.noEscape(), l.rec(), l.binds(), b) : e;
      }
    };
  }
}
