// SPDX-License-Identifier: Apache-2.0
package ghcjvm.compiler;

import ghcjvm.compiler.Jstg.Alt;
import ghcjvm.compiler.Jstg.AltType;
import ghcjvm.compiler.Jstg.App;
import ghcjvm.compiler.Jstg.Arg;
import ghcjvm.compiler.Jstg.Bind;
import ghcjvm.compiler.Jstg.Binder;
import ghcjvm.compiler.Jstg.CaseE;
import ghcjvm.compiler.Jstg.Closure;
import ghcjvm.compiler.Jstg.ConE;
import ghcjvm.compiler.Jstg.ConRhs;
import ghcjvm.compiler.Jstg.Constructor;
import ghcjvm.compiler.Jstg.Expr;
import ghcjvm.compiler.Jstg.Ident;
import ghcjvm.compiler.Jstg.LetE;
import ghcjvm.compiler.Jstg.Lit;
import ghcjvm.compiler.Jstg.LitArg;
import ghcjvm.compiler.Jstg.LitE;
import ghcjvm.compiler.Jstg.Op;
import ghcjvm.compiler.Jstg.OpE;
import ghcjvm.compiler.Jstg.Rep;
import ghcjvm.compiler.Jstg.Rhs;
import ghcjvm.compiler.Jstg.TickE;
import ghcjvm.compiler.Jstg.VarArg;
import java.util.ArrayList;
import java.util.function.Function;
import java.util.LinkedHashMap;
import java.util.LinkedHashSet;
import java.util.List;
import java.util.Map;
import java.util.Set;

/**
 * W21-5: strict {@code foldl'}-over-{@code show} consumer fusion (pure
 * JSTG-to-JSTG rewrite, fail-closed).
 *
 * <p>A call {@code foldl' f z list} where {@code list} resolves to a
 * recognized show producer ({@code $fShowInteger_integerToString'} or
 * {@code $w$cshowsPrec2} with a provably nil tail, the exact gate in
 * {@link BigNatIntrinsic#showProducerArg}) rewrites to a recursive
 * byte-index loop over {@code integerToStringBytes# n}:
 *
 * <pre>
 *   case n of n' { default ->
 *     let bytes = integerToStringBytes# n' in
 *     case sizeofByteArray# bytes of len { default ->
 *       case len ==# 0# of {
 *         1# -> foldl' f z list;               -- slow: invalid (thunk) input
 *         default -> letrec go = \b i acc leng f ->
 *           case i <# leng of {
 *             1# -> case indexWord8Array# b i of w8 { default ->
 *                   case chr# w8 of cw { default ->
 *                   case C# cw of ch {
 *                     C# ch -> case f acc ch of r { default ->
 *                                case i +# 1# of i2 { default -> go b i2 r leng f } };
 *                     default -> foldl' f z list }}};
 *             default -> acc }
 *           in go bytes 0# len z f } } }
 * </pre>
 *
 * <p>Soundness notes. The outer {@code case n} forces the {@code Integer}
 * exactly where the slow leg would (showsPrec scrutinizes first), so
 * strictness, exceptions and async timing match; the primop itself never
 * forces (snapshot peek, empty-on-invalid). The slow leg reuses the original
 * application node verbatim, so any refusal shape (unevaluated {@code n},
 * non-canonical backing) evaluates exactly the legacy expression. The
 * consumer closure {@code f} is referenced once per leg and applied once per
 * byte through the ordinary application protocol: never duplicated, never
 * forced eagerly, and forced per step exactly like {@code foldl'} (the
 * {@code case f acc ch} replays its strictness). No {@code Con.R2} spine
 * cell is allocated on the fast path; per-byte work is one {@code C#} box
 * plus the ordinary application, matching the list version minus consing.
 * The loop is an ordinary recursive local, so fuel polling, backedges and
 * escape analysis apply unchanged.
 *
 * <p>Note [Boxed-Char consumer inline]
 * <p>The canonical consumer of a {@code foldl'}-over-{@code show} loop takes
 * a boxed {@code Char}: list elements are {@code Char}, so a source-level
 * {@code \acc c -> ...} lambda carries a {@code LIFTED} second formal unless
 * GHC's worker-wrapper pass already unboxed it (which a lambda passed
 * directly to {@code foldl'} typically avoids). The W34V inline gate used to
 * demand the unboxed {@code C#} field rep and therefore refused exactly this
 * canonical shape, leaving a higher-order application per byte on every
 * fused loop. The gate now also admits a {@code LIFTED} character formal;
 * the fused loop binds one {@code C#} box per byte in a non-recursive
 * {@code let} (the same single box the slow leg scrutinizes per element,
 * still zero spine cells) and inlines the consumer body over it. Value,
 * strictness, and effect behavior are unchanged: the box wraps the same
 * byte the legacy path unboxes, the inlined body is the consumer verbatim
 * (alpha-renamed), and the surrounding case replays {@code foldl'} forcing.
 * See Note [Boxed-Char consumer inline] at the gate and the loop synthesis.
 */
public final class FoldShowLowering {
  private FoldShowLowering() {}

  /** Per-hook rewrite counters (drained by tests via {@link #drainStats}). */
  public record Stats(long fusedLoops) {
    static Stats zero() {
      return new Stats(0);
    }
  }

  private static final Object STATS_LOCK = new Object();
  private static Stats accumulated = Stats.zero();
  private static String lastRefusal = "";

  /** Atomically take and reset the accumulated rewrite counters. */
  public static Stats drainStats() {
    synchronized (STATS_LOCK) {
      Stats out = accumulated;
      accumulated = Stats.zero();
      return out;
    }
  }

  /**
   * Atomically take and clear the most recent refusal reason (empty when
   * the last hook call fused). Lets tests pin exact fail-closed reasons.
   */
  public static String drainRefusal() {
    synchronized (STATS_LOCK) {
      String out = lastRefusal;
      lastRefusal = "";
      return out;
    }
  }

  private static void addStats(long fusedLoops) {
    synchronized (STATS_LOCK) {
      accumulated = new Stats(accumulated.fusedLoops() + fusedLoops);
    }
  }

  private static void noteRefusal(String why) {
    synchronized (STATS_LOCK) {
      lastRefusal = why;
    }
  }

  /** Fail-closed bailout: any refusal returns the input unchanged. */
  private static final class Bail extends RuntimeException {
    private static final long serialVersionUID = 1L;

    Bail(String message) {
      super(message);
    }
  }

  private static Bail refuse(String why) {
    return new Bail(why);
  }

  /*
   * Note [W194-02 FoldShow Null Guards]
   * ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
   * This hook walks caller-owned JSTG directly (let binds, closure
   * bodies, application arguments, binder reps, constructor tables),
   * so a null let, bind list, candidate set, application, callee, or
   * binder id used to surface as the JVM's own NullPointerException
   * (recorded only as an unattributed {@code internal:} refusal) or,
   * for a null entry name, as the switch's own NullPointerException.
   * Every entry therefore refuses fail-closed (returns the input
   * unchanged with a precise refusal reason; boolean gates answer the
   * refuse value) on any null let/bind/avoid/candidate input, on a
   * null callee or binder id, and on a constructor table that cannot
   * supply the single-field {@code C#} box; the show-producer and
   * accumulator gates behind keep their exact refusal reasons. The
   * show/fold lowering invariants stay pinned: the outer case forces
   * the Integer exactly where the slow leg would, the fused loop binds
   * one {@code C#} box per byte over the same consumer protocol, and
   * the slow application node is reused verbatim on every refusal
   * shape. Valid shapes fuse byte-identical output.
   */

  /**
   * The single {@code Codegen} hook: total JSTG-to-JSTG fusion of one
   * {@code foldl'}-over-{@code show} site per {@code let} group. Returns
   * the input unchanged on any refusal or on any internal
   * inconsistency (never throws).
   *
   * <p>See Note [W194-02 FoldShow Null Guards]: a null let, bind list,
   * or candidate set keeps the input unchanged with a precise refusal.
   */
  public static LetE rewriteLet(
      LetE let, Map<String, Constructor> ctors, Set<String> avoid) {
    if (let == null) {
      noteRefusal("let must not be null");
      return null;
    }
    if (let.binds() == null) {
      noteRefusal("let binds must not be null");
      return let;
    }
    if (avoid == null) {
      noteRefusal("avoid set must not be null");
      return let;
    }
    try {
      LetE out = fuse(let, ctors, avoid);
      if (out != null) {
        addStats(1);
        return out;
      }
      return let;
    } catch (Bail b) {
      noteRefusal(b.getMessage());
      return let;
    } catch (RuntimeException e) {
      noteRefusal("internal: " + e);
      return let;
    }
  }

  /**
   * Modules whose {@code foldl'} is the list version (defining or re-export).
   * W34S: real GHC output qualifies the `showKernel` consumer as
   * `GHC.Internal.Data.Foldable.foldl'`; the list instance behind a
   * show-produced `[Char]` is the list fold, exactly like `LENGTH_MODULES`
   * already accepts for `length`.
   */
  private static final Set<String> FOLDL_MODULES =
      Set.of("GHC.Internal.List", "GHC.List", "Data.List",
          "GHC.Internal.Data.Foldable", "Data.Foldable");

  /** One validated fusion site. */
  private record Site(
      App foldApp, Ident fId, Arg zArg, Rep zRep, VarArg nArg, boolean nEvaluated) {}

  /*
   * Note [W282-s3c Fused Candidate-Key Scan]
   * ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
   * `fuse` used to walk the let twice before deciding anything: a
   * candidate pre-scan and then a key-collection walk
   * over the same roots (body plus each closure body) to seed the
   * fresh-name taken set. One fused walk now does both jobs: it
   * collects exactly the binder keys the key walk collected
   * (same roots, same null guards) and answers the candidate question
   * with the pre-scan's exact depth horizon (depth > 8 answers true
   * while key collection still runs to full depth below it). A
   * negative answer refuses "no candidate" before the env/binder
   * maps are built, exactly as the pre-scan did; a positive answer
   * reuses the already-collected taken set (seeded with the let's
   * binder keys in the same loop that builds env, preserving the
   * precise null-binder refusal). Set contents are identical, so
   * fresh-name minting and every refusal reason are unchanged; the
   * show kernel saves one full tree walk per candidate let. See
   * Note [W282-s3c Fused Candidate-Key Scan] at `scanCandidateKeys`.
   */
  private static LetE fuse(LetE let, Map<String, Constructor> ctors, Set<String> avoid) {
    // See Note [W282-s3c Fused Candidate-Key Scan]: one walk collects
    // the taken keys and detects the candidate; no candidate refuses
    // before the env/binder maps exist, as the old pre-scan did.
    Set<String> taken = new LinkedHashSet<>(avoid);
    boolean candidate = scanCandidateKeys(let.body(), taken, 0);
    for (Bind b : let.binds()) {
      if (b.rhs() instanceof Closure cl) {
        candidate |= scanCandidateKeys(cl.body(), taken, 0);
      }
    }
    if (!candidate) {
      throw refuse("no foldl'-over-show candidate");
    }
    Map<String, Rhs> env = new LinkedHashMap<>();
    Map<String, Binder> binders = new LinkedHashMap<>();
    for (Bind b : let.binds()) {
      // See Note [W194-02 FoldShow Null Guards]: a null binder refuses
      // with a precise reason instead of tripping the map build.
      if (b.binder() == null || b.binder().id() == null) {
        throw refuse("let binder must not be null");
      }
      env.put(b.binder().id().key(), b.rhs());
      binders.put(b.binder().id().key(), b.binder());
      taken.add(b.binder().id().key());
    }
    // Nullable here: the C# gate fires only once a candidate site exists,
    // so lets without any foldl' report "no candidate", not "no C#".
    Constructor charCon = findCharConstructor(ctors);
    // The let's own body first, then each closure right-hand side. The
    // first name-matching candidate decides the let: it either validates
    // (fuse) or refuses with a precise reason, so later sites in the same
    // group never silently change the verdict.
    Expr body = rewriteSite(let.body(), env, binders, charCon, null, taken, 0);
    if (body != null) {
      return new LetE(let.noEscape(), let.rec(), List.copyOf(let.binds()), body);
    }
    for (Bind b : let.binds()) {
      if (!(b.rhs() instanceof Closure cl)) {
        continue;
      }
      // See Note [W278-s3d accumulator binder scopes]: the container's own
      // formals are in scope inside its body, so a formal accumulator
      // (`\z -> foldl' f z (show n)`) resolves through its binder reps.
      Map<String, Binder> scopedBinders = binders;
      if (cl.args() != null && !cl.args().isEmpty()) {
        scopedBinders = new LinkedHashMap<>(binders);
        for (Binder formal : cl.args()) {
          if (formal != null && formal.id() != null) {
            scopedBinders.put(formal.id().key(), formal);
          }
        }
      }
      Expr inner = rewriteSite(stripTick(cl.body()), env, scopedBinders, charCon, cl, taken, 0);
      if (inner != null) {
        Closure replacement = new Closure(cl.update(), cl.ccs(), cl.free(), cl.args(),
            inner, cl.typeReps(), cl.deadEnd());
        List<Bind> binds = new ArrayList<>(let.binds().size());
        for (Bind other : let.binds()) {
          binds.add(other == b ? new Bind(other.binder(), replacement) : other);
        }
        return new LetE(let.noEscape(), let.rec(), List.copyOf(binds), let.body());
      }
    }
    throw refuse("no foldl'-over-show candidate");
  }

  /**
   * See Note [W282-s3c Fused Candidate-Key Scan]: one walk collecting
   * every binder key (the old key-collection walk, same roots and null
   * guards, full depth) while answering the candidate question (the
   * old presence scan: ticks transparent, depth counting mirroring
   * {@code rewriteSite}, depth past 8 answers true). Returns true
   * when the subtree holds a candidate at or below the horizon.
   */
  private static boolean scanCandidateKeys(Expr e, Set<String> taken, int depth) {
    if (taken == null) {
      return depth > 8;
    }
    boolean found = depth > 8;
    Expr cur = stripTick(e);
    if (cur instanceof App app) {
      return found || isFoldlCall(app);
    }
    if (cur instanceof LetE l) {
      if (l.binds() != null) {
        for (Bind b : l.binds()) {
          if (b.binder() != null && b.binder().id() != null) {
            taken.add(b.binder().id().key());
          }
          if (b.rhs() instanceof Closure cl) {
            if (cl.args() != null) {
              for (Binder a : cl.args()) {
                if (a != null && a.id() != null) {
                  taken.add(a.id().key());
                }
              }
            }
            found |= scanCandidateKeys(cl.body(), taken, depth + 1);
          }
        }
      }
      return found | scanCandidateKeys(l.body(), taken, depth + 1);
    }
    if (cur instanceof CaseE c) {
      if (c.binder() != null && c.binder().id() != null) {
        taken.add(c.binder().id().key());
      }
      found |= scanCandidateKeys(c.scrut(), taken, depth + 1);
      // See Note [W194-02 FoldShow Null Guards]: a null alt table
      // contributes no candidate and no keys (the precise refusal
      // fires in rewriteSite behind, which precedes synthesis).
      if (c.alts() != null) {
        for (Alt alt : c.alts()) {
          if (alt.binders() != null) {
            for (Binder ab : alt.binders()) {
              if (ab != null && ab.id() != null) {
                taken.add(ab.id().key());
              }
            }
          }
          found |= scanCandidateKeys(alt.rhs(), taken, depth + 1);
        }
      }
      return found;
    }
    // LitE/ConE/OpE carry no subexpressions; TickE is stripped above.
    return found;
  }

  /**
   * First {@code foldl'} candidate in the subtree, rewritten; null when
   * the subtree holds none. Non-candidates keep searching; the first
   * candidate either validates (fuse) or refuses the let with a precise
   * reason.
   */
  private static Expr rewriteSite(Expr e, Map<String, Rhs> env, Map<String, Binder> binders,
      Constructor charCon, Closure container, Set<String> taken, int depth) {
    if (depth > 8) {
      return null;
    }
    Expr cur = stripTick(e);
    if (cur instanceof App app && isFoldlCall(app)) {
      return buildFused(validateSite(app, env, binders), env, app, charCon, container, taken);
    }
    if (cur instanceof LetE l) {
      // See Note [W194-02 FoldShow Null Guards]: a null bind list
      // refuses the let instead of tripping the walk.
      if (l.binds() == null) {
        throw refuse("let binds must not be null");
      }
      // See Note [W281-s3d Scope Copy Elision]: an empty let group adds
      // no scope, so the parent maps are reused untouched (the walk only
      // reads them) instead of two fresh LinkedHashMap copies per group
      // on the show/builder path.
      Map<String, Rhs> innerEnv = l.binds().isEmpty() ? env : new LinkedHashMap<>(env);
      Map<String, Binder> innerBinders =
          l.binds().isEmpty() ? binders : new LinkedHashMap<>(binders);
      for (Bind b : l.binds()) {
        if (b.binder() == null || b.binder().id() == null) {
          throw refuse("let binder must not be null");
        }
        innerEnv.put(b.binder().id().key(), b.rhs());
        innerBinders.put(b.binder().id().key(), b.binder());
      }
      List<Bind> newBinds = null;
      for (int i = 0; i < l.binds().size(); i++) {
        Bind b = l.binds().get(i);
        Expr rhs = b.rhs() instanceof Closure cl
            ? rewriteSite(stripTick(cl.body()), innerEnv, innerBinders, charCon, cl, taken,
                depth + 1)
            : null;
        if (rhs != null) {
          if (newBinds == null) {
            newBinds = new ArrayList<>(l.binds());
          }
          Closure cl = (Closure) b.rhs();
          newBinds.set(i, new Bind(b.binder(), new Closure(cl.update(), cl.ccs(), cl.free(),
              cl.args(), rhs, cl.typeReps(), cl.deadEnd())));
          return new LetE(l.noEscape(), l.rec(), List.copyOf(newBinds), l.body());
        }
      }
      Expr newBody =
          rewriteSite(l.body(), innerEnv, innerBinders, charCon, container, taken, depth + 1);
      if (newBody != null) {
        List<Bind> same = List.copyOf(l.binds());
        return new LetE(l.noEscape(), l.rec(), same, newBody);
      }
      return null;
    }
    if (cur instanceof CaseE c) {
      // See Note [W194-02 FoldShow Null Guards]: a null alt table or
      // binder refuses the case instead of tripping the walk.
      if (c.alts() == null) {
        throw refuse("case alts must not be null");
      }
      Expr scrut = rewriteSite(c.scrut(), env, binders, charCon, container, taken, depth + 1);
      if (scrut != null) {
        return new CaseE(scrut, c.binder(), c.altType(), c.alts());
      }
      for (int i = 0; i < c.alts().size(); i++) {
        Alt alt = c.alts().get(i);
        if (alt.binders() == null) {
          throw refuse("case binder list must not be null");
        }
        // See Note [W281-s3d Scope Copy Elision]: a binder-free alt under
        // a binder-free case adds no scope, so reuse the parent maps
        // read-only instead of copying both per alternative (json/builder
        // cases are mostly binder-free defaults). Any alt/scrutinee
        // binder still gets fresh copies below, so shadowing (W278-s3d)
        // is unchanged.
        boolean scopeless = alt.binders().isEmpty()
            && !(c.binder() != null && c.binder().id() != null);
        Map<String, Rhs> altEnv = scopeless ? env : new LinkedHashMap<>(env);
        Map<String, Binder> altBinders = scopeless ? binders : new LinkedHashMap<>(binders);
        for (Binder ab : alt.binders()) {
          if (ab == null || ab.id() == null) {
            throw refuse("case binder must not be null");
          }
          // See Note [W278-s3d accumulator binder scopes]: the alt binder's
          // RHS is unknown here (drop the shadowed env entry) but its reps
          // are known, so an alt-bound accumulator (`case e of I# z ->
          // foldl' f z ...`) resolves through its own binder, never the
          // shadowed outer one.
          altEnv.remove(ab.id().key());
          altBinders.put(ab.id().key(), ab);
        }
        if (c.binder() != null && c.binder().id() != null) {
          altBinders.put(c.binder().id().key(), c.binder());
        }
        Expr rhs =
            rewriteSite(alt.rhs(), altEnv, altBinders, charCon, container, taken, depth + 1);
        if (rhs != null) {
          List<Alt> newAlts = new ArrayList<>(c.alts());
          newAlts.set(i, new Alt(alt.c(), alt.con(), alt.lit(), alt.binders(), rhs));
          return new CaseE(c.scrut(), c.binder(), c.altType(), List.copyOf(newAlts));
        }
      }
      return null;
    }
    return null;
  }

  /** Name-and-module gate: a list {@code foldl'} application of any shape. */
  private static boolean isFoldlCall(App app) {
    // See Note [W194-02 FoldShow Null Guards]: a null application or
    // callee is never a foldl' call.
    return app != null && app.fun() != null && "foldl'".equals(app.fun().name())
        && app.fun().module() != null
        && FOLDL_MODULES.contains(app.fun().module());
  }

  /*
   * Note [W281-s3d Scope Copy Elision]
   * ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
   * `rewriteSite` copied both scope maps per let group and per case
   * alternative even when nothing was bound (the common shape in
   * show/builder/json kernels: binder-free default cases and empty
   * lets). A scopeless group/alt now reuses the parent maps, which the
   * walk only reads; any binder (alt, scrutinee, or let bind) still
   * forces fresh copies, so W278-s3d shadowing and every refusal
   * reason are unchanged. See Note [W281-s3d Scope Copy Elision] at
   * the reuse sites in `rewriteSite`.
   */

  /*
   * Note [W278-s3d accumulator binder scopes]
   * ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
   * The accumulator gate resolves a VarArg seed through the binder table,
   * but that table only carried let binders: a seed bound by a case
   * alternative (`case e of I# z -> foldl' f z (show n)`), by the case
   * scrutinee binder, or as the containing closure's formal
   * (`\z -> foldl' f z (show n)`) was absent and the whole site refused,
   * keeping the Con.R2 spine. Those binders are now registered with their
   * own reps (alt/scrutinee binders replace any shadowed outer entry;
   * their RHS stays unknown, so producer resolution through env is
   * unchanged). A binder with no single non-void rep still refuses
   * fail-closed at the gate. See Note [W278-s3d accumulator binder scopes]
   * at the registration sites in `fuse` and `rewriteSite`.
   */

  /**
   * Full validation of one candidate: arity and atomicity, a recognized
   * show producer with provably nil tail behind the list, and an
   * accumulator that is either locally let-bound with a single non-void
   * rep (formals carry no reps at this level, so they fail closed) or a
   * numeric literal seed carrying its own lane (See Note
   * [Atomic-literal accumulator]). Any doubt throws with a precise
   * reason.
   */
  private static Site validateSite(App app, Map<String, Rhs> env, Map<String, Binder> binders) {
    // See Note [W194-02 FoldShow Null Guards]: a null application,
    // callee, or binder id refuses with a precise reason instead of
    // tripping the field dereference.
    if (app == null || app.fun() == null) {
      throw refuse("foldl' application must not be null");
    }
    if (app.args() == null || app.args().size() != 3
        || !(app.args().get(0) instanceof VarArg f) || f.id() == null
        || !(app.args().get(2) instanceof VarArg list) || list.id() == null) {
      throw refuse("foldl' application is not saturated atomic f z list");
    }
    VarArg n;
    try {
      n = BigNatIntrinsic.showProducerArg(env, list.id().key());
    } catch (NullPointerException | IndexOutOfBoundsException e) {
      throw refuse("foldl' list binding is malformed");
    }
    if (n == null || n.id() == null) {
      throw refuse("foldl' list is not a recognized show producer");
    }
    // See Note [Atomic-literal accumulator]: the seed is either a bound
    // single-lane variable or a numeric literal carrying its own lane.
    Arg zA = app.args().get(1);
    Arg zArg;
    Rep zRep;
    if (zA instanceof VarArg z) {
      if (z.id() == null) {
        throw refuse("foldl' accumulator is not locally bound with one value lane");
      }
      Binder zBinder = binders.get(z.id().key());
      if (zBinder == null || zBinder.reps() == null || zBinder.reps().size() != 1
          || zBinder.reps().get(0) == null || zBinder.reps().get(0).isVoid()) {
        throw refuse("foldl' accumulator is not locally bound with one value lane");
      }
      zArg = z;
      zRep = zBinder.reps().get(0);
    } else if (zA instanceof LitArg l && literalRep(l) != null) {
      zArg = zA;
      zRep = literalRep(l);
    } else {
      throw refuse("foldl' accumulator is not a bound single-lane value or a numeric literal seed");
    }
    Rhs nRhs = env.get(n.id().key());
    boolean nEvaluated = nRhs instanceof ConRhs;
    return new Site(app, f.id(), zArg, zRep, n, nEvaluated);
  }

  /**
   * The value lane a numeric literal seed carries.
   *
   * <p>Note [Atomic-literal accumulator]
   *
   * <p>A {@code foldl'}-over-{@code show} seed is very often a source-level
   * literal (digit sums from {@code 0}, lengths, products from {@code 1}):
   * GHC passes the literal atomically, so the accumulator argument arrives
   * as a {@code LitArg} rather than a let-bound {@code VarArg}, and the
   * legacy gate refused the whole site. The gate now also admits numeric
   * literal seeds ({@code number} literals with a scalar lane, plus
   * {@code float}/{@code double} literals), threading the literal itself
   * as the loop's initial accumulator and its lane as the accumulator
   * rep. Value, strictness, and effect behavior are unchanged: the slow
   * leg is reused verbatim on the invalid-input arm, the empty-rendering
   * arm answers the slow application exactly like {@code foldl'}, and a
   * literal is a value (nothing to force, no effects to duplicate).
   * Non-numeric literals ({@code char}, {@code string}, {@code label},
   * {@code rubbish}) carry no value lane to thread and keep the
   * fail-closed refusal, as do unbound or void-rep variables. See the
   * gate above and the {@code initArgs} threading in {@link #buildFused}.
   *
   * <p>{@code number} literals map through their scalar type name,
   * {@code float}/{@code double} literals carry their lane directly;
   * anything else (char, string, label, rubbish, void, or an unknown
   * scalar name) has no lane to thread and answers {@code null} so the
   * caller refuses fail-closed. See Note [Atomic-literal accumulator].
   */
  private static Rep literalRep(LitArg l) {
    Lit lit = l.lit();
    if (lit == null || lit.kind() == null) {
      return null;
    }
    if ("float".equals(lit.kind())) {
      return Rep.FLOAT;
    }
    if ("double".equals(lit.kind())) {
      return Rep.DOUBLE;
    }
    if (!"number".equals(lit.kind()) || lit.type() == null) {
      return null;
    }
    // B3: exception-free lane lookup. Bit-identical to the old
    // try/catch around Rep.scalarNamed (void and unknown names refuse
    // with null), but the miss path allocates no exception and the hit
    // path is a flat switch instead of a throwing call.
    return scalarLaneOrNull(lit.type());
  }

  /**
   * B3: the value lane a {@code number} literal type name carries, or null
   * when it carries none. Mirrors {@link Rep#scalarNamed} case-for-case
   * (void and unknown names answer null so the caller refuses
   * fail-closed); kept local so the miss path never throws.
   */
  private static Rep scalarLaneOrNull(String type) {
    return switch (type) {
      case "lifted" -> Rep.LIFTED;
      case "unlifted" -> Rep.UNLIFTED;
      case "boxed" -> Rep.BOXED;
      case "int" -> Rep.INT;
      case "int8" -> Rep.INT8;
      case "int16" -> Rep.INT16;
      case "int32" -> Rep.INT32;
      case "int64" -> Rep.INT64;
      case "word" -> Rep.WORD;
      case "word8" -> Rep.WORD8;
      case "word16" -> Rep.WORD16;
      case "word32" -> Rep.WORD32;
      case "word64" -> Rep.WORD64;
      case "addr" -> Rep.ADDR;
      case "float" -> Rep.FLOAT;
      case "double" -> Rep.DOUBLE;
      default -> null;
    };
  }

  /**
   * The {@code C#} constructor by semantic identity (never by key format).
   *
   * <p>B3: the module gate is two exact equality probes on the real
   * spellings ({@code GHC.Types}, {@code GHC.Internal.Types}) plus one
   * anchored {@code Types} suffix for any other {@code *Types}-suffixed
   * home, instead of an unanchored
   * {@code contains("Types")} scan per constructor. Admission is unchanged
   * on every real tree (both spellings keep fusing, and every
   * {@code *Types}-suffixed home still fuses); only a hypothetical
   * interior match such as {@code X.Types.Y} moves from admit to
   * fail-closed refuse, which is the safe direction.
   */
  private static Constructor findCharConstructor(Map<String, Constructor> ctors) {
    if (ctors == null) {
      return null;
    }
    for (Constructor c : ctors.values()) {
      if (c.id() != null && "C#".equals(c.id().name())
          && isTypesModule(c.id().module())
          && c.fieldReps() != null && c.fieldReps().size() == 1) {
        return c;
      }
    }
    return null;
  }

  /** B3: anchored module probe for the {@code C#} home (see above). */
  private static boolean isTypesModule(String module) {
    return "GHC.Types".equals(module)
        || "GHC.Internal.Types".equals(module)
        || (module != null && module.endsWith("Types"));
  }

  // ---------------------------------------------------------- synthesis

  private static Expr stripTick(Expr e) {
    while (e instanceof TickE t) {
      e = t.body();
    }
    return e;
  }

  private static Op primop(String name) {
    return new Op("primop", name, null, null, null, null, null);
  }

  private static Lit intLit(long v) {
    return new Lit("number", "int", Long.toString(v), null, null, null, null, null);
  }

  private static String freshName(String base, Set<String> taken) {
    if (!taken.contains(base)) {
      return base;
    }
    for (int i = 0; i < 1000; i++) {
      String cand = base + "$fv" + i;
      if (!taken.contains(cand)) {
        return cand;
      }
    }
    throw refuse("fresh-name exhaustion for " + base);
  }

  private static Ident freshIdent(String name, Set<String> taken) {
    taken.add(name);
    return new Ident(name, "id", null, null, "value", name, null, 0);
  }

  /** Fresh single-lane binder. */
  private static Binder tmpBinder(Set<String> taken, String base, Rep rep) {
    return new Binder(freshIdent(freshName(base, taken), taken), List.of(rep), false);
  }

  /** Primitive case with a single default arm (binds an evaluated value). */
  private static CaseE primCase(OpE scrut, Binder binder, Expr rhs) {
    return new CaseE(scrut, binder, new AltType("prim", 0, null, Rep.INT),
        List.of(new Alt("default", null, null, List.of(), rhs)));
  }

  /**
   * W34V: an inlinable consumer: the let's own 2-argument reentrant closure
   * whose body can replace the per-byte higher-order call. {@code boxedChar}
   * is true when the character formal is a boxed {@code Char} (the canonical
   * source shape); false when it already carries the unboxed {@code C#}
   * field rep. See Note [Boxed-Char consumer inline].
   */
  private record InlineUse(Closure consumer, Ident accFormal, Ident chFormal,
      boolean boxedChar, boolean word8Char, boolean charDirect, List<Ident> directFields,
      Expr directBody) {}

  /*
   * Note [Direct-field sink lane]
   * ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
   * A boxed-Char builder sink usually only destructures its char
   * (`case c of C# w -> sink acc w`) or discards it (counting sink). The
   * boxed inline paid a per-byte `let chL = C# cw` ConRhs thunk plus box
   * (and the applied-formal gate refused the case shape entirely, keeping
   * the legacy ConE case). When every char use is a single-field C# case
   * scrutinee, each such case peels to its alt body and its field binder
   * binds straight to the loop's `chr#` lane: no Con, no thunk. w288-e12
   * generalizes the peel from the unique destructure to every destructure
   * on sibling branches (a sink matching the char in two arms previously
   * marked the match a duplicate and fell back to the per-byte box); the
   * gate still demands every peeled case binder dead and no remaining
   * char reference. When the char is never referenced, chr#+C# vanish
   * altogether. Any other use (escape, multi-use as a value, wrong field
   * rep, case-binder capture) declines fail-closed to the boxed/legacy
   * path. See {@link #stripCharCase} and the gate in
   * {@link #resolveInlineConsumer}.
   */
  private record CharCase(List<Ident> fields, List<Ident> caseBinders, Expr body) {}

  /** Mutable peel state for {@link #stripCharCase} (every match). */
  private static final class CharStrip {
    final List<CharCase> hits = new ArrayList<>();
  }

  /**
   * W34V: resolve the consumer {@code f} to an inlinable 2-argument closure.
   * Returns non-null only when {@code f} is bound in the current {@code LetE}
   * (top-level names are not visible from this hook, so they keep the legacy
   * call) to a non-recursive {@code reentrant} closure of exactly two formals
   * whose accumulator/character reps match the loop lanes and whose result rep
   * matches, and whose body calls no let-bound closure (including itself) and
   * never applies either formal as a function. The character formal matches
   * either the unboxed {@code C#} field rep or a boxed {@code Char}
   * (the canonical source shape, inlined over a per-byte box). Anything else
   * keeps the legacy higher-order call: inlining is purely a fast path,
   * never a semantic change. See Note [Boxed-Char consumer inline].
   */
  private static InlineUse resolveInlineConsumer(
      Map<String, Rhs> env, Site site, Rep charField) {
    // See Note [W194-02 FoldShow Null Guards]: a null environment,
    // site, or character lane keeps the legacy higher-order call.
    if (env == null || site == null || site.fId() == null || charField == null) {
      return null;
    }
    Rhs fRhs = env.get(site.fId().key());
    if (!(fRhs instanceof Closure fc) || fc.body() == null) {
      return null;
    }
    if (fc.args() == null || fc.args().size() != 2 || fc.args().get(0) == null
        || fc.args().get(0).id() == null || fc.args().get(1) == null
        || fc.args().get(1).id() == null) {
      return null;
    }
    if (!"reentrant".equals(fc.update())) {
      return null;
    }
    if (fc.typeReps() == null || fc.typeReps().size() != 1
        || !fc.typeReps().get(0).equals(site.zRep())) {
      return null;
    }
    List<Rep> accReps = fc.args().get(0).reps();
    List<Rep> chReps = fc.args().get(1).reps();
    if (accReps == null || accReps.size() != 1 || !accReps.get(0).equals(site.zRep())
        || chReps == null || chReps.size() != 1) {
      return null;
    }
    // See Note [Boxed-Char consumer inline]: the unboxed C# field rep keeps
    // the legacy direct substitution; the canonical boxed Char formal is
    // admitted and inlined over a per-byte C# box bound by the fused loop.
    // Note [Unboxed-Word8 consumer lane]: a WORD8 formal (a bytestring /
    // builder worker consumer) is admitted too. integerToStringBytes only
    // ever emits ASCII '-' and '0'..'9', where the byte value, the Char#
    // code point and the Word8# value coincide, so the loop feeds the
    // indexWord8Array# result straight to the inlined body and skips both
    // chr# and the C# box. Wider/other lanes (WORD64, DOUBLE, ...) refuse
    // fail-closed to the legacy call.
    boolean boxedChar;
    boolean word8Char;
    if (chReps.get(0).equals(Rep.WORD8)) {
      boxedChar = false;
      word8Char = true;
    } else if (chReps.get(0).equals(charField)) {
      boxedChar = false;
      word8Char = false;
    } else if (chReps.get(0).equals(Rep.LIFTED)) {
      boxedChar = true;
      word8Char = false;
    } else {
      return null;
    }
    Set<String> closureKeys = new LinkedHashSet<>();
    for (Map.Entry<String, Rhs> e : env.entrySet()) {
      if (e.getValue() instanceof Closure) {
        closureKeys.add(e.getKey());
      }
    }
    Set<String> freeVars = new LinkedHashSet<>();
    Set<String> freeFuns = new LinkedHashSet<>();
    // See Note [W194-02 FoldShow Null Guards]: the consumer body is an
    // unvalidated subtree; any internal surprise keeps the legacy
    // higher-order call instead of tripping the walk.
    try {
      collectFreeRefs(fc.body(), new LinkedHashSet<>(), freeVars, freeFuns);
    } catch (NullPointerException | IndexOutOfBoundsException ex) {
      return null;
    }
    for (String k : freeVars) {
      if (closureKeys.contains(k)) {
        return null;
      }
    }
    String accKey = fc.args().get(0).id().key();
    String chKey = fc.args().get(1).id().key();
    // See Note [Direct-field sink lane]: a boxed char whose only use is
    // the peeled C# case scrutinee (or no use at all) is admitted here;
    // the applied-formal refusal below still guards every other shape.
    boolean charDirect = false;
    List<Ident> directFields = List.of();
    Expr directBody = fc.body();
    if (boxedChar) {
      try {
        CharCase cc = stripCharCase(fc.body(), chKey, charField);
        if (cc != null && countRefs(cc.body(), chKey, Set.of()) == 0
            && cc.caseBinders().stream()
                .allMatch(cb -> countRefs(cc.body(), cb.key(), Set.of()) == 0)) {
          charDirect = true;
          directFields = cc.fields();
          directBody = cc.body();
        } else if (cc == null && countRefs(fc.body(), chKey, Set.of()) == 0) {
          charDirect = true;
          directBody = fc.body();
        }
      } catch (NullPointerException | IndexOutOfBoundsException ex) {
        charDirect = false;
        directFields = List.of();
        directBody = fc.body();
      }
    }
    for (String k : freeFuns) {
      if (closureKeys.contains(k) || k.equals(accKey)
          || (k.equals(chKey) && !charDirect)) {
        return null;
      }
    }
    return new InlineUse(fc, fc.args().get(0).id(), fc.args().get(1).id(), boxedChar,
        word8Char, charDirect, directFields, directBody);
  }

  /**
   * See Note [Direct-field sink lane]: peel every
   * {@code case <ch> of C# w -> body} scrutinee-use to {@code body} (each
   * field binder left as a dangling key the caller substitutes with the
   * loop's chr# lane binder). Null when no such single-field alg case
   * exists. Throws on malformed subtrees so the caller declines fail-closed.
   */
  private static CharCase stripCharCase(Expr body, String chKey, Rep charField) {
    CharStrip st = new CharStrip();
    Expr out = xformCharCase(body, chKey, charField, Set.of(), st);
    if (st.hits.isEmpty()) {
      return null;
    }
    List<Ident> fields = new ArrayList<>();
    List<Ident> caseBinders = new ArrayList<>();
    for (CharCase hit : st.hits) {
      fields.addAll(hit.fields());
      caseBinders.addAll(hit.caseBinders());
    }
    return new CharCase(List.copyOf(fields), List.copyOf(caseBinders), out);
  }

  private static Expr xformCharCase(
      Expr e, String chKey, Rep charField, Set<String> bound, CharStrip st) {
    Expr cur = stripTick(e);
    if (cur instanceof CaseE c) {
      Expr scrut = stripTick(c.scrut());
      Alt alt = c.alts() != null && c.alts().size() == 1 ? c.alts().get(0) : null;
      Binder fb = alt == null || alt.binders() == null || alt.binders().size() != 1
          ? null : alt.binders().get(0);
      boolean peel = !bound.contains(chKey)
          && scrut instanceof App a && a.fun() != null && chKey.equals(a.fun().key())
          && a.args() != null && a.args().isEmpty()
          && c.altType() != null && "alg".equals(c.altType().t())
          && alt != null && alt.con() != null && fb != null && fb.id() != null
          && fb.reps() != null && fb.reps().size() == 1
          && charField.equals(fb.reps().get(0));
      if (peel) {
        Ident cbId = c.binder() == null ? null : c.binder().id();
        st.hits.add(new CharCase(List.of(fb.id()),
            cbId == null ? List.of() : List.of(cbId), alt.rhs()));
        Set<String> inner = new LinkedHashSet<>(bound);
        if (cbId != null) {
          inner.add(cbId.key());
        }
        inner.add(fb.id().key());
        return xformCharCase(alt.rhs(), chKey, charField, inner, st);
      }
      Expr newScrut = xformCharCase(c.scrut(), chKey, charField, bound, st);
      Set<String> inner = new LinkedHashSet<>(bound);
      if (c.binder() != null && c.binder().id() != null) {
        inner.add(c.binder().id().key());
      }
      List<Alt> alts = new ArrayList<>(c.alts().size());
      for (Alt a2 : c.alts()) {
        Set<String> altScope = new LinkedHashSet<>(inner);
        for (Binder ab : a2.binders()) {
          altScope.add(ab.id().key());
        }
        alts.add(new Alt(a2.c(), a2.con(), a2.lit(), a2.binders(),
            xformCharCase(a2.rhs(), chKey, charField, altScope, st)));
      }
      return new CaseE(newScrut, c.binder(), c.altType(), List.copyOf(alts));
    }
    if (cur instanceof LetE l) {
      Set<String> rhsScope = new LinkedHashSet<>(bound);
      if (l.rec()) {
        for (Bind b : l.binds()) {
          rhsScope.add(b.binder().id().key());
        }
      }
      Set<String> bodyScope = new LinkedHashSet<>(rhsScope);
      List<Bind> binds = new ArrayList<>(l.binds().size());
      for (Bind b : l.binds()) {
        if (b.rhs() instanceof Closure cl) {
          Set<String> clScope = new LinkedHashSet<>(rhsScope);
          for (Binder a2 : cl.args()) {
            clScope.add(a2.id().key());
          }
          binds.add(new Bind(b.binder(), new Closure(cl.update(), cl.ccs(), cl.free(),
              cl.args(), xformCharCase(cl.body(), chKey, charField, clScope, st),
              cl.typeReps(), cl.deadEnd())));
        } else {
          binds.add(b);
        }
        if (!l.rec()) {
          bodyScope.add(b.binder().id().key());
          rhsScope.add(b.binder().id().key());
        }
      }
      return new LetE(l.noEscape(), l.rec(), List.copyOf(binds),
          xformCharCase(l.body(), chKey, charField, bodyScope, st));
    }
    return cur;
  }

  /** Scope-correct count of references to {@code key} (VarArg, App-fun, free). */
  private static int countRefs(Expr e, String key, Set<String> bound) {
    Expr cur = stripTick(e);
    if (cur instanceof App app) {
      int n = app.fun() != null && key.equals(app.fun().key()) && !bound.contains(key) ? 1 : 0;
      if (app.args() != null) {
        for (Arg a : app.args()) {
          if (a instanceof VarArg v && key.equals(v.id().key()) && !bound.contains(key)) {
            n++;
          }
        }
      }
      return n;
    }
    if (cur instanceof ConE c) {
      int n = 0;
      for (Arg a : c.args()) {
        if (a instanceof VarArg v && key.equals(v.id().key()) && !bound.contains(key)) {
          n++;
        }
      }
      return n;
    }
    if (cur instanceof OpE o) {
      int n = 0;
      for (Arg a : o.args()) {
        if (a instanceof VarArg v && key.equals(v.id().key()) && !bound.contains(key)) {
          n++;
        }
      }
      return n;
    }
    if (cur instanceof CaseE c) {
      int n = countRefs(c.scrut(), key, bound);
      Set<String> inner = new LinkedHashSet<>(bound);
      inner.add(c.binder().id().key());
      for (Alt alt : c.alts()) {
        Set<String> altScope = new LinkedHashSet<>(inner);
        for (Binder ab : alt.binders()) {
          altScope.add(ab.id().key());
        }
        n += countRefs(alt.rhs(), key, altScope);
      }
      return n;
    }
    if (cur instanceof LetE l) {
      int n = 0;
      Set<String> rhsScope = new LinkedHashSet<>(bound);
      if (l.rec()) {
        for (Bind b : l.binds()) {
          rhsScope.add(b.binder().id().key());
        }
      }
      Set<String> bodyScope = new LinkedHashSet<>(rhsScope);
      for (Bind b : l.binds()) {
        if (b.rhs() instanceof Closure cl) {
          if (cl.free() != null) {
            for (Ident f : cl.free()) {
              if (key.equals(f.key()) && !rhsScope.contains(key)) {
                n++;
              }
            }
          }
          Set<String> clScope = new LinkedHashSet<>(rhsScope);
          for (Binder a2 : cl.args()) {
            clScope.add(a2.id().key());
          }
          n += countRefs(cl.body(), key, clScope);
        } else if (b.rhs() instanceof ConRhs cr) {
          for (Arg a : cr.args()) {
            if (a instanceof VarArg v && key.equals(v.id().key()) && !rhsScope.contains(key)) {
              n++;
            }
          }
        }
        if (!l.rec()) {
          bodyScope.add(b.binder().id().key());
          rhsScope.add(b.binder().id().key());
        }
      }
      return n + countRefs(l.body(), key, bodyScope);
    }
    return 0;
  }

  /**
   * W34V: scope-correct free-reference collection. Reports variable keys
   * ({@code VarArg} positions) and applied-function keys ({@code App} fun
   * positions) that are not bound by an enclosing binder in {@code e} itself
   * (closure args, let binders, case/alt binders shadow correctly).
   */
  private static void collectFreeRefs(
      Expr e, Set<String> bound, Set<String> freeVars, Set<String> freeFuns) {
    Expr cur = stripTick(e);
    if (cur instanceof App app) {
      if (app.fun() != null && !bound.contains(app.fun().key())) {
        freeFuns.add(app.fun().key());
      }
      if (app.args() != null) {
        for (Arg a : app.args()) {
          if (a instanceof VarArg v && !bound.contains(v.id().key())) {
            freeVars.add(v.id().key());
          }
        }
      }
      return;
    }
    if (cur instanceof ConE c) {
      for (Arg a : c.args()) {
        if (a instanceof VarArg v && !bound.contains(v.id().key())) {
          freeVars.add(v.id().key());
        }
      }
      return;
    }
    if (cur instanceof OpE o) {
      for (Arg a : o.args()) {
        if (a instanceof VarArg v && !bound.contains(v.id().key())) {
          freeVars.add(v.id().key());
        }
      }
      return;
    }
    if (cur instanceof LitE) {
      return;
    }
    if (cur instanceof CaseE c) {
      collectFreeRefs(c.scrut(), bound, freeVars, freeFuns);
      Set<String> inner = new LinkedHashSet<>(bound);
      inner.add(c.binder().id().key());
      for (Alt alt : c.alts()) {
        Set<String> altScope = new LinkedHashSet<>(inner);
        for (Binder ab : alt.binders()) {
          altScope.add(ab.id().key());
        }
        collectFreeRefs(alt.rhs(), altScope, freeVars, freeFuns);
      }
      return;
    }
    if (cur instanceof LetE l) {
      Set<String> rhsScope = new LinkedHashSet<>(bound);
      if (l.rec()) {
        for (Bind b : l.binds()) {
          rhsScope.add(b.binder().id().key());
        }
      }
      Set<String> bodyScope = new LinkedHashSet<>(rhsScope);
      for (Bind b : l.binds()) {
        if (b.rhs() instanceof Closure cl) {
          Set<String> clScope = new LinkedHashSet<>(rhsScope);
          for (Binder a : cl.args()) {
            clScope.add(a.id().key());
          }
          collectFreeRefs(cl.body(), clScope, freeVars, freeFuns);
        } else if (b.rhs() instanceof ConRhs cr) {
          for (Arg a : cr.args()) {
            if (a instanceof VarArg v && !rhsScope.contains(v.id().key())) {
              freeVars.add(v.id().key());
            }
          }
        }
        if (!l.rec()) {
          bodyScope.add(b.binder().id().key());
          rhsScope.add(b.binder().id().key());
        }
      }
      collectFreeRefs(l.body(), bodyScope, freeVars, freeFuns);
    }
  }

  /**
   * W34V: substitute the consumer formals with the loop lanes while
   * freshening every binder inside the consumer body (never throws: the
   * caller already validated the shape, and any internal mismatch throws a
   * refusal that keeps the legacy call).
   */
  private static Expr inlineSubst(Expr body, Map<String, Ident> sub, Set<String> taken) {
    return new Inliner(sub, taken).go(body, Map.of());
  }

  /** W34V: alpha-renaming substituter (one instance per inlined consumer). */
  private static final class Inliner {
    private final Map<String, Ident> sub;
    private final Set<String> taken;

    Inliner(Map<String, Ident> sub, Set<String> taken) {
      this.sub = sub;
      this.taken = taken;
    }

    private Ident lookup(Ident id, Map<String, Ident> ren) {
      Ident r = ren.get(id.key());
      if (r != null) {
        return r;
      }
      Ident s = sub.get(id.key());
      return s != null ? s : id;
    }

    private Binder freshBinder(Binder b, Map<String, Ident> ren) {
      String base = b.id().name();
      if (base == null || base.isEmpty()) {
        base = "fsI";
      }
      String name = base;
      if (taken.contains(name)) {
        name = null;
        for (int i = 0; i < 1000; i++) {
          String cand = base + "$fv" + i;
          if (!taken.contains(cand)) {
            name = cand;
            break;
          }
        }
        if (name == null) {
          throw refuse("fresh-name exhaustion for " + base);
        }
      }
      taken.add(name);
      Ident id = new Ident(name, "id", null, null, "value", name, null, 0);
      // B3: record the rename in place. The old copy-clear-repopulate
      // allocated a full map per freshened binder with identical contents.
      ren.put(b.id().key(), id);
      return new Binder(id, b.reps(), false);
    }

    private Arg goArg(Arg a, Map<String, Ident> ren) {
      if (a instanceof VarArg v) {
        Ident r = lookup(v.id(), ren);
        return r == v.id() ? a : new VarArg(r);
      }
      return a;
    }

    private List<Arg> goArgs(List<Arg> args, Map<String, Ident> ren) {
      if (args == null) {
        return List.of();
      }
      List<Arg> out = new ArrayList<>(args.size());
      for (Arg a : args) {
        out.add(goArg(a, ren));
      }
      return List.copyOf(out);
    }

    Expr go(Expr e, Map<String, Ident> ren) {
      Expr cur = stripTick(e);
      if (cur instanceof App app) {
        return new App(app.fun(), goArgs(app.args(), ren));
      }
      if (cur instanceof ConE c) {
        return new ConE(c.con(), goArgs(c.args(), ren), c.argReps());
      }
      if (cur instanceof OpE o) {
        return new OpE(o.op(), goArgs(o.args(), ren), o.resultReps(), o.resultTycon());
      }
      if (cur instanceof LitE) {
        return cur;
      }
      if (cur instanceof TickE t) {
        return go(t.body(), ren);
      }
      if (cur instanceof CaseE c) {
        Expr scrut = go(c.scrut(), ren);
        Map<String, Ident> inner = new LinkedHashMap<>(ren);
        Binder binder = freshBinder(c.binder(), inner);
        List<Alt> alts = new ArrayList<>(c.alts().size());
        for (Alt alt : c.alts()) {
          Map<String, Ident> altScope = new LinkedHashMap<>(inner);
          List<Binder> binders = new ArrayList<>(alt.binders().size());
          for (Binder ab : alt.binders()) {
            binders.add(freshBinder(ab, altScope));
          }
          alts.add(new Alt(alt.c(), alt.con(), alt.lit(), List.copyOf(binders),
              go(alt.rhs(), altScope)));
        }
        return new CaseE(scrut, binder, c.altType(), List.copyOf(alts));
      }
      if (cur instanceof LetE l) {
        List<Bind> binds = new ArrayList<>(l.binds().size());
        Map<String, Ident> scope = new LinkedHashMap<>(ren);
        if (l.rec()) {
          for (Bind b : l.binds()) {
            freshBinder(b.binder(), scope);
          }
          for (Bind b : l.binds()) {
            binds.add(new Bind(lookupBind(b.binder(), scope), goRhs(b.rhs(), scope)));
          }
        } else {
          for (Bind b : l.binds()) {
            Rhs rhs = goRhs(b.rhs(), new LinkedHashMap<>(scope));
            Binder fb = freshBinder(b.binder(), scope);
            binds.add(new Bind(fb, rhs));
          }
        }
        Expr body = go(l.body(), scope);
        return new LetE(l.noEscape(), l.rec(), List.copyOf(binds), body);
      }
      throw refuse("inline: unsupported expression " + cur.getClass().getSimpleName());
    }

    private Binder lookupBind(Binder b, Map<String, Ident> ren) {
      Ident r = ren.get(b.id().key());
      return r != null ? new Binder(r, b.reps(), false) : b;
    }

    private Rhs goRhs(Rhs r, Map<String, Ident> ren) {
      if (r instanceof ConRhs c) {
        return new ConRhs(c.ccs(), c.con(), goArgs(c.args(), ren), c.ticks());
      }
      if (r instanceof Closure cl) {
        Map<String, Ident> inner = new LinkedHashMap<>(ren);
        List<Ident> free = new ArrayList<>(cl.free().size());
        for (Ident f : cl.free()) {
          free.add(lookup(f, ren));
        }
        List<Binder> args = new ArrayList<>(cl.args().size());
        for (Binder a : cl.args()) {
          args.add(freshBinder(a, inner));
        }
        return new Closure(cl.update(), cl.ccs(), List.copyOf(free), List.copyOf(args),
            go(cl.body(), inner), cl.typeReps(), cl.deadEnd());
      }
      throw refuse("inline: unsupported rhs " + r.getClass().getSimpleName());
    }
  }

  /**
   * Build the fused consumer loop for one site. {@code slow} is the
   * original application node, reused verbatim on the invalid-input leg.
   */
  private static Expr buildFused(
      Site site, Map<String, Rhs> env, App slow, Constructor charCon, Closure container,
      Set<String> taken) {
    // See Note [W194-02 FoldShow Null Guards]: a null site or a
    // misshapen C# box refuses (the finder already gates the
    // single-field shape; this re-check keeps the synthesis total).
    if (site == null || site.fId() == null || site.zArg() == null || site.zRep() == null
        || site.nArg() == null || slow == null || taken == null) {
      throw refuse("foldl' fusion site is incomplete");
    }
    if (charCon == null || charCon.id() == null || charCon.fieldReps() == null
        || charCon.fieldReps().size() != 1 || charCon.fieldReps().get(0) == null) {
      throw refuse("no C# constructor in scope");
    }
    Ident goId = freshIdent(freshName("fsGo", taken), taken);
    Binder bF = tmpBinder(taken, "fsB", Rep.UNLIFTED);
    Binder iF = tmpBinder(taken, "fsI", Rep.INT);
    Binder accF = tmpBinder(taken, "fsA", site.zRep());
    Binder lenF = tmpBinder(taken, "fsN", Rep.INT);
    Binder fF = tmpBinder(taken, "fsF", Rep.LIFTED);
    Binder w8B = tmpBinder(taken, "fsW", Rep.WORD8);
    Binder cwB = tmpBinder(taken, "fsC", Rep.INT);
    Rep charField = charCon.fieldReps().get(0);
    Binder chB = tmpBinder(taken, "fsH", charField);
    Binder rB = tmpBinder(taken, "fsR", site.zRep());
    Binder i2B = tmpBinder(taken, "fsJ", Rep.INT);
    Binder bytesB = tmpBinder(taken, "fsY", Rep.UNLIFTED);
    Binder lenB = tmpBinder(taken, "fsL", Rep.INT);
    Binder nB = tmpBinder(taken, "fsV", Rep.LIFTED);

    // W34V: when the consumer resolves to a known non-recursive 2-argument
    // reentrant closure, go drops the f parameter and inlines the consumer
    // body with the accumulator formal bound to the loop accumulator and the
    // character formal bound to the unboxed C# field (or, for the canonical
    // boxed Char formal, to a per-byte C# box let): zero spine allocation
    // and zero trampoline bounces per byte. Otherwise go keeps the legacy
    // higher-order f parameter. See Note [Boxed-Char consumer inline].
    InlineUse inline = null;
    try {
      inline = resolveInlineConsumer(env, site, charField);
    } catch (Bail b) {
      inline = null;
    }
    List<Binder> goFormals;
    List<Arg> recArgs;
    List<Arg> initArgs;
    if (inline != null) {
      goFormals = List.of(bF, iF, accF, lenF);
      recArgs = List.of(new VarArg(bF.id()), new VarArg(i2B.id()), new VarArg(rB.id()),
          new VarArg(lenF.id()));
      // See Note [Atomic-literal accumulator]: the seed threads through
      // as-is (bound variable or numeric literal).
      initArgs = List.of(new VarArg(bytesB.id()), new LitArg(intLit(0)), site.zArg(),
          new VarArg(lenB.id()));
    } else {
      goFormals = List.of(bF, iF, accF, lenF, fF);
      recArgs = List.of(new VarArg(bF.id()), new VarArg(i2B.id()), new VarArg(rB.id()),
          new VarArg(lenF.id()), new VarArg(fF.id()));
      initArgs = List.of(new VarArg(bytesB.id()), new LitArg(intLit(0)), site.zArg(),
          new VarArg(lenB.id()), new VarArg(site.fId()));
    }

    // go b i acc leng [f] =
    //   case i <# leng of {
    //     1# -> case indexWord8Array# b i of w8 { default ->
    //           case chr# w8 of cw { default ->
    //           case C# cw of { C# ch ->
    //             case <f acc ch | inlined body> of r { default ->
    //               case i +# 1# of i2 { default -> go b i2 r leng [f] } } } } };
    //     default -> acc }.
    // The boxed-Char inline (See Note [Boxed-Char consumer inline]) replaces
    // the inner C# case with `let chL = C# cw in <inlined body>`; every other
    // per-byte step is an ordinary node shape: primop cases bind inline (no
    // thunk allocation), the C# box is a case of a known constructor (or a
    // single non-recursive let), and the consumer application forces exactly
    // like foldl' (the surrounding case replays its seq).
    OpE bump = new OpE(primop("+#"),
        List.of(new VarArg(iF.id()), new LitArg(intLit(1))), List.of(Rep.INT), null);
    App recCall = new App(goId, recArgs);
    Expr bumpStep = primCase(bump, i2B, recCall);
    Expr perByte;
    if (inline != null && inline.charDirect()) {
      // See Note [Direct-field sink lane]: the peeled alt body runs over
      // the chr# lane binder directly (or the char is dead and chr# is
      // skipped below); no per-byte Con box or let thunk at all.
      Map<String, Ident> sub = new LinkedHashMap<>();
      sub.put(inline.accFormal().key(), accF.id());
      sub.put(inline.chFormal().key(), cwB.id());
      for (Ident df : inline.directFields()) {
        sub.put(df.key(), cwB.id());
      }
      Expr inlinedBody = inlineSubst(inline.directBody(), sub, taken);
      perByte = new CaseE(inlinedBody, rB,
          new AltType("poly", 0, null, null),
          List.of(new Alt("default", null, null, List.of(), bumpStep)));
    } else if (inline != null && inline.boxedChar()) {
      Binder chL = tmpBinder(taken, "fsK", Rep.LIFTED);
      Map<String, Ident> sub = new LinkedHashMap<>();
      sub.put(inline.accFormal().key(), accF.id());
      sub.put(inline.chFormal().key(), chL.id());
      Expr inlinedBody = inlineSubst(inline.consumer().body(), sub, taken);
      Expr forced = new CaseE(inlinedBody, rB,
          new AltType("poly", 0, null, null),
          List.of(new Alt("default", null, null, List.of(), bumpStep)));
      perByte = new LetE(false, false,
          List.of(new Bind(chL,
              new ConRhs("none", charCon.id(), List.of(new VarArg(cwB.id())), List.of()))),
          forced);
    } else {
      Expr forceStep;
      if (inline != null) {
        Map<String, Ident> sub = new LinkedHashMap<>();
        sub.put(inline.accFormal().key(), accF.id());
        // See Note [Unboxed-Word8 consumer lane]: the byte binder itself
        // feeds a WORD8 formal; otherwise the C# field binder does.
        sub.put(inline.chFormal().key(), inline.word8Char() ? w8B.id() : chB.id());
        Expr inlinedBody = inlineSubst(inline.consumer().body(), sub, taken);
        forceStep = new CaseE(inlinedBody, rB,
            new AltType("poly", 0, null, null),
            List.of(new Alt("default", null, null, List.of(), bumpStep)));
      } else {
        forceStep = new CaseE(
            new App(site.fId(), List.of(new VarArg(accF.id()), new VarArg(chB.id()))), rB,
            new AltType("poly", 0, null, null),
            List.of(new Alt("default", null, null, List.of(), bumpStep)));
      }
      // See Note [Unboxed-Word8 consumer lane]: no C# case at all when the
      // inlined consumer takes the byte directly.
      perByte = inline != null && inline.word8Char() ? forceStep : new CaseE(
          new ConE(charCon.id(), List.of(new VarArg(cwB.id())),
              List.of(List.of(charField))),
          tmpBinder(taken, "fsD", Rep.LIFTED),
          new AltType("alg", 0, charCon.tycon(), null),
          List.of(new Alt("data", charCon.id(), null, List.of(chB), forceStep)));
    }
    // See Note [Unboxed-Word8 consumer lane]: chr# is identity-to-bytes
    // here (ASCII digits), so the WORD8 lane feeds w8B straight through.
    Expr chrStep = inline != null && (inline.word8Char()
        || (inline.charDirect() && inline.directFields().isEmpty())) ? perByte
        : primCase(new OpE(primop("chr#"), List.of(new VarArg(w8B.id())),
            List.of(Rep.INT), null), cwB, perByte);
    Expr idxStep = primCase(new OpE(primop("indexWord8Array#"),
        List.of(new VarArg(bF.id()), new VarArg(iF.id())), List.of(Rep.WORD8), null),
        w8B, chrStep);
    OpE ltTest = new OpE(primop("<#"),
        List.of(new VarArg(iF.id()), new VarArg(lenF.id())), List.of(Rep.INT), null);
    Expr goBody = new CaseE(ltTest, tmpBinder(taken, "fsT", Rep.INT),
        new AltType("prim", 0, null, Rep.INT),
        List.of(new Alt("lit", null, intLit(1), List.of(), idxStep),
            new Alt("default", null, null, List.of(), new App(accF.id(), List.of()))));
    String update = container == null ? "reentrant" : container.update();
    String ccs = container == null ? "none" : container.ccs();
    boolean deadEnd = container != null && container.deadEnd();
    Closure go = new Closure(update, ccs, List.of(), goFormals, goBody,
        List.of(site.zRep()), deadEnd);
    Expr loop = new LetE(true, true,
        List.of(new Bind(new Binder(goId, List.of(site.zRep()), false), go)),
        new App(goId, initArgs));

    // case len ==# 0# of { 1# -> slow; default -> loop }.
    Expr emptyTest = new CaseE(
        new OpE(primop("==#"),
            List.of(new VarArg(lenB.id()), new LitArg(intLit(0))), List.of(Rep.INT), null),
        tmpBinder(taken, "fsQ", Rep.INT), new AltType("prim", 0, null, Rep.INT),
        List.of(new Alt("lit", null, intLit(1), List.of(), slow),
            new Alt("default", null, null, List.of(), loop)));
    // case sizeofByteArray# bytes of len { default -> ... }.
    Expr lenStep = primCase(new OpE(primop("sizeofByteArray#"),
        List.of(new VarArg(bytesB.id())), List.of(Rep.INT), null), lenB, emptyTest);
    // let bytes = integerToStringBytes# <n> in ... (thunk: call args atomic).
    Function<VarArg, Expr> tail = nUse -> new LetE(false, false,
        List.of(new Bind(bytesB,
            new Closure("reentrant", "none", List.of(), List.of(),
                new OpE(primop("integerToStringBytes#"), List.of(nUse),
                    List.of(Rep.UNLIFTED), null),
                List.of(Rep.UNLIFTED), false))),
        lenStep);
    if (site.nEvaluated()) {
      return tail.apply(site.nArg());
    }
    // case n of n' { default -> ... }: forces the Integer exactly where the
    // slow leg would, so the primop always peeks an evaluated constructor.
    return new CaseE(new App(site.nArg().id(), List.of()), nB,
        new AltType("poly", 0, null, null),
        List.of(new Alt("default", null, null, List.of(), tail.apply(new VarArg(nB.id())))));
  }
}
