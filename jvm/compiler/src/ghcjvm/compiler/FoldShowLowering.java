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
 */
public final class FoldShowLowering {
  private FoldShowLowering() {}

  /**
   * Master switch, on by default: {@code -Dghcjvm.foldShowFusion=false}
   * keeps the legacy {@code [Char]} spine. Read dynamically on every hook
   * so harnesses can A/B both modes in one JVM.
   */
  public static boolean isEnabled() {
    return Boolean.parseBoolean(System.getProperty("ghcjvm.foldShowFusion", "true"));
  }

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

  /**
   * The single {@code Codegen} hook: total JSTG-to-JSTG fusion of one
   * {@code foldl'}-over-{@code show} site per {@code let} group. Returns
   * the input unchanged when disabled, on any refusal, or on any internal
   * inconsistency (never throws).
   */
  public static LetE rewriteLet(
      LetE let, Map<String, Constructor> ctors, Set<String> avoid) {
    if (!isEnabled()) {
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
      App foldApp, Ident fId, Ident zId, Rep zRep, VarArg nArg, boolean nEvaluated) {}

  private static LetE fuse(LetE let, Map<String, Constructor> ctors, Set<String> avoid) {
    Map<String, Rhs> env = new LinkedHashMap<>();
    Map<String, Binder> binders = new LinkedHashMap<>();
    for (Bind b : let.binds()) {
      env.put(b.binder().id().key(), b.rhs());
      binders.put(b.binder().id().key(), b.binder());
    }
    // Nullable here: the C# gate fires only once a candidate site exists,
    // so lets without any foldl' report "no candidate", not "no C#".
    Constructor charCon = findCharConstructor(ctors);
    Set<String> taken = new LinkedHashSet<>(avoid);
    for (Bind b : let.binds()) {
      taken.add(b.binder().id().key());
    }
    collectAllKeys(let.body(), taken);
    for (Bind b : let.binds()) {
      if (b.rhs() instanceof Closure cl) {
        collectAllKeys(cl.body(), taken);
      }
    }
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
      Expr inner = rewriteSite(stripTick(cl.body()), env, binders, charCon, cl, taken, 0);
      if (inner != null) {
        Closure replacement = new Closure(cl.update(), cl.ccs(), cl.free(), cl.args(),
            inner, cl.typeReps(), cl.deadEnd());
        List<Bind> binds = new ArrayList<>();
        for (Bind other : let.binds()) {
          binds.add(other == b ? new Bind(other.binder(), replacement) : other);
        }
        return new LetE(let.noEscape(), let.rec(), List.copyOf(binds), let.body());
      }
    }
    throw refuse("no foldl'-over-show candidate");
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
      return buildFused(validateSite(app, env, binders), app, charCon, container, taken);
    }
    if (cur instanceof LetE l) {
      Map<String, Rhs> innerEnv = new LinkedHashMap<>(env);
      Map<String, Binder> innerBinders = new LinkedHashMap<>(binders);
      for (Bind b : l.binds()) {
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
      Expr scrut = rewriteSite(c.scrut(), env, binders, charCon, container, taken, depth + 1);
      if (scrut != null) {
        return new CaseE(scrut, c.binder(), c.altType(), c.alts());
      }
      for (int i = 0; i < c.alts().size(); i++) {
        Alt alt = c.alts().get(i);
        Map<String, Rhs> altEnv = new LinkedHashMap<>(env);
        Map<String, Binder> altBinders = new LinkedHashMap<>(binders);
        for (Binder ab : alt.binders()) {
          altEnv.remove(ab.id().key());
          altBinders.remove(ab.id().key());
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
    return "foldl'".equals(app.fun().name()) && app.fun().module() != null
        && FOLDL_MODULES.contains(app.fun().module());
  }

  /**
   * Full validation of one candidate: arity and atomicity, a recognized
   * show producer with provably nil tail behind the list, and a locally
   * let-bound accumulator with a single non-void rep (formals carry no
   * reps at this level, so they fail closed). Any doubt throws with a
   * precise reason.
   */
  private static Site validateSite(App app, Map<String, Rhs> env, Map<String, Binder> binders) {
    if (app.args() == null || app.args().size() != 3
        || !(app.args().get(0) instanceof VarArg f)
        || !(app.args().get(1) instanceof VarArg z)
        || !(app.args().get(2) instanceof VarArg list)) {
      throw refuse("foldl' application is not saturated atomic f z list");
    }
    VarArg n = BigNatIntrinsic.showProducerArg(env, list.id().key());
    if (n == null) {
      throw refuse("foldl' list is not a recognized show producer");
    }
    Binder zBinder = binders.get(z.id().key());
    if (zBinder == null || zBinder.reps() == null || zBinder.reps().size() != 1
        || zBinder.reps().get(0).isVoid()) {
      throw refuse("foldl' accumulator is not locally bound with one value lane");
    }
    Rhs nRhs = env.get(n.id().key());
    boolean nEvaluated = nRhs instanceof ConRhs;
    return new Site(app, f.id(), z.id(), zBinder.reps().get(0), n, nEvaluated);
  }

  /** The {@code C#} constructor by semantic identity (never by key format). */
  private static Constructor findCharConstructor(Map<String, Constructor> ctors) {
    if (ctors == null) {
      return null;
    }
    for (Constructor c : ctors.values()) {
      if (c.id() != null && "C#".equals(c.id().name())
          && c.id().module() != null && c.id().module().contains("Types")
          && c.fieldReps() != null && c.fieldReps().size() == 1) {
        return c;
      }
    }
    return null;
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

  /** Every binder key in the subtree, so fresh names can never shadow. */
  private static void collectAllKeys(Expr e, Set<String> taken) {
    Expr cur = stripTick(e);
    if (cur instanceof LetE l) {
      for (Bind b : l.binds()) {
        taken.add(b.binder().id().key());
        if (b.rhs() instanceof Closure cl) {
          for (Binder a : cl.args()) {
            taken.add(a.id().key());
          }
          collectAllKeys(cl.body(), taken);
        }
      }
      collectAllKeys(l.body(), taken);
      return;
    }
    if (cur instanceof CaseE c) {
      taken.add(c.binder().id().key());
      collectAllKeys(c.scrut(), taken);
      for (Alt alt : c.alts()) {
        for (Binder ab : alt.binders()) {
          taken.add(ab.id().key());
        }
        collectAllKeys(alt.rhs(), taken);
      }
    }
  }

  /** Primitive case with a single default arm (binds an evaluated value). */
  private static CaseE primCase(OpE scrut, Binder binder, Expr rhs) {
    return new CaseE(scrut, binder, new AltType("prim", 0, null, Rep.INT),
        List.of(new Alt("default", null, null, List.of(), rhs)));
  }

  /**
   * Build the fused consumer loop for one site. {@code slow} is the
   * original application node, reused verbatim on the invalid-input leg.
   */
  private static Expr buildFused(
      Site site, App slow, Constructor charCon, Closure container, Set<String> taken) {
    if (charCon == null) {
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

    // go b i acc leng f =
    //   case i <# leng of {
    //     1# -> case indexWord8Array# b i of w8 { default ->
    //           case chr# w8 of cw { default ->
    //           case C# cw of { C# ch ->
    //             case f acc ch of r { default ->
    //               case i +# 1# of i2 { default -> go b i2 r leng f } } } } };
    //     default -> acc }.
    // Every per-byte step is an ordinary node shape: primop cases bind
    // inline (no thunk allocation), the C# box is a case of a known
    // constructor, and the consumer application forces exactly like
    // foldl' (the surrounding case replays its seq).
    OpE bump = new OpE(primop("+#"),
        List.of(new VarArg(iF.id()), new LitArg(intLit(1))), List.of(Rep.INT), null);
    App recCall = new App(goId, List.of(new VarArg(bF.id()), new VarArg(i2B.id()),
        new VarArg(rB.id()), new VarArg(lenF.id()), new VarArg(fF.id())));
    Expr bumpStep = primCase(bump, i2B, recCall);
    Expr forceStep = new CaseE(
        new App(site.fId(), List.of(new VarArg(accF.id()), new VarArg(chB.id()))), rB,
        new AltType("poly", 0, null, null),
        List.of(new Alt("default", null, null, List.of(), bumpStep)));
    Expr boxStep = new CaseE(
        new ConE(charCon.id(), List.of(new VarArg(cwB.id())),
            List.of(List.of(charField))),
        tmpBinder(taken, "fsD", Rep.LIFTED),
        new AltType("alg", 0, charCon.tycon(), null),
        List.of(new Alt("data", charCon.id(), null, List.of(chB), forceStep)));
    Expr chrStep = primCase(new OpE(primop("chr#"), List.of(new VarArg(w8B.id())),
        List.of(Rep.INT), null), cwB, boxStep);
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
    Closure go = new Closure(update, ccs, List.of(), List.of(bF, iF, accF, lenF, fF), goBody,
        List.of(site.zRep()), deadEnd);
    Expr loop = new LetE(true, true,
        List.of(new Bind(new Binder(goId, List.of(site.zRep()), false), go)),
        new App(goId, List.of(new VarArg(bytesB.id()), new LitArg(intLit(0)),
            new VarArg(site.zId()), new VarArg(lenB.id()), new VarArg(site.fId()))));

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
