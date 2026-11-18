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
import ghcjvm.compiler.Jstg.ConE;
import ghcjvm.compiler.Jstg.ConRhs;
import ghcjvm.compiler.Jstg.Doc;
import ghcjvm.compiler.Jstg.Expr;
import ghcjvm.compiler.Jstg.Ident;
import ghcjvm.compiler.Jstg.Item;
import ghcjvm.compiler.Jstg.LetE;
import ghcjvm.compiler.Jstg.LitArg;
import ghcjvm.compiler.Jstg.LitE;
import ghcjvm.compiler.Jstg.Op;
import ghcjvm.compiler.Jstg.OpE;
import ghcjvm.compiler.Jstg.TickE;
import ghcjvm.compiler.Jstg.VarArg;
import ghcjvm.rts.Abi;
import ghcjvm.rts.Json;
import java.util.ArrayList;
import java.util.HashMap;
import java.util.HashSet;
import java.util.LinkedHashMap;
import java.util.LinkedHashSet;
import java.util.List;
import java.util.Map;
import java.util.Set;

/**
 * Wave 28B + 29C pass ({@code "peephole-licm"}): sound post-STG
 * {@code Doc -> Doc} simplifications and loop-invariant {@code CaseE}
 * hoisting/unswitching.
 *
 * <ol>
 *   <li><b>Known-constructor &amp; evaluated-scrutinee {@code CaseE} folding.</b>
 *       Folds {@code case} over manifest {@code ConRhs}/{@code ConE} bindings AND
 *       over variables already scrutinized in an enclosing {@code alg} {@code data}
 *       alternative (standard STG evaluated-variable CSE).</li>
 *   <li><b>Dead unused local {@code LetE} pruning.</b> Drops unreferenced pure
 *       {@code ConRhs} / {@code Closure} bindings.</li>
 *   <li><b>Unconditional loop-header {@code CaseE} hoisting
 *       ({@code licm-header-case}).</b> Hoists a single-constructor {@code alg}
 *       {@code CaseE} on a loop-invariant variable out of the root of an
 *       immediately-entered {@code LetE} {@code rec} loop, preserving exact
 *       call-by-need strictness while keeping unboxed fields in registers across
 *       iterations.</li>
 *   <li><b>1-iteration guarded loop unswitching ({@code licm-branch-case}).</b>
 *       When a small recursive loop's continuation arm forces a loop-invariant
 *       single-constructor variable (e.g. {@code case seed of I# s -> ... go ...}
 *       guarded by {@code i < calls}), specializes a hot inner loop clone inside
 *       that arm where the variable's constructor fields are already unboxed,
 *       keeping 0-iteration laziness intact while running iterations {@code 1..N-1}
 *       with zero boxed forces or {@code Dispatcher} bounces.</li>
 * </ol>
 */
public final class PeepholeLicmPass implements JstgPass {
  /** Stable pass name for specs, stats, and lint attribution. */
  public static final String NAME = "peephole-licm";

  private static final int MAX_HEADER_HOISTS = 4;
  private static final int MAX_UNSWITCH_DEPTH = 2;
  private static final int MAX_UNSWITCH_SPINE_DEPTH = 4;
  private static final int MAX_UNSWITCH_NODES = 160;

  private int freshSeq;
  private Set<String> takenKeys;
  private Map<String, ConInfo> topEnv;

  @Override
  public String name() {
    return NAME;
  }

  @Override
  public Doc apply(OptCtx ctx, Doc doc) {
    freshSeq = 0;
    takenKeys = collectDocKeys(doc);
    Map<String, ConInfo> top = new HashMap<>();
    for (Item item : doc.bindings()) {
      if (item instanceof BindGroup g) {
        for (Bind b : g.binds()) {
          if (b.rhs() instanceof ConRhs c) {
            top.put(b.binder().id().key(), new ConInfo(c.con(), c.args()));
          }
        }
      }
    }
    topEnv = top;
    List<Item> items = new ArrayList<>();
    for (Item item : doc.bindings()) {
      if (item instanceof BindGroup g) {
        List<Bind> binds = new ArrayList<>();
        for (Bind b : g.binds()) {
          binds.add(rewriteTopBind(ctx, b));
        }
        items.add(new BindGroup(g.rec(), List.copyOf(binds)));
      } else {
        items.add(item);
      }
    }
    takenKeys = null;
    topEnv = null;
    return new Doc(doc.unit(), doc.module(), doc.requires(), List.copyOf(items),
        doc.constructors(), doc.tycons(), doc.externals(), doc.iface());
  }

  private record ConInfo(Ident con, List<Arg> args) {}

  private record BoxPrimThunk(
      Ident srcVar, Ident con, OpE op, String xKey, AltType primAltType) {}

  private Bind rewriteTopBind(OptCtx ctx, Bind b) {
    if (b.rhs() instanceof Closure c) {
      Expr body = rewriteExpr(ctx, c.body(), Map.of(), 0);
      if (body != c.body()) {
        Map<String, Ident> scope = new LinkedHashMap<>();
        for (Binder a : c.args()) {
          if (a.id().isLocal()) {
            scope.put(a.id().key(), a.id());
          }
        }
        body = syncLocalClosureFrees(body, scope);
        Closure nc = new Closure(c.update(), c.ccs(), List.of(), c.args(), body,
            c.typeReps(), c.deadEnd());
        return new Bind(b.binder(), nc);
      }
    }
    return b;
  }

  private Expr rewriteExpr(OptCtx ctx, Expr e, Map<String, ConInfo> env, int unswitchDepth) {
    return rewriteExpr(ctx, e, env, Map.of(), unswitchDepth);
  }

  private Expr rewriteExpr(OptCtx ctx, Expr e, Map<String, ConInfo> env,
      Map<String, BoxPrimThunk> boxThunks, int unswitchDepth) {
    if (e instanceof CaseE c) {
      Expr scrut = rewriteExpr(ctx, c.scrut(), env, boxThunks, unswitchDepth);
      List<Alt> alts = new ArrayList<>();
      boolean changed = scrut != c.scrut();
      for (Alt a : c.alts()) {
        Expr rhs = rewriteExpr(ctx, a.rhs(), envForAlt(env, c, scrut, a),
            boxThunksForAlt(boxThunks, c, a), unswitchDepth);
        if (rhs != a.rhs()) {
          changed = true;
        }
        alts.add(rhs == a.rhs() ? a
            : new Alt(a.c(), a.con(), a.lit(), a.binders(), rhs));
      }
      CaseE rebuilt = changed ? new CaseE(scrut, c.binder(), c.altType(), List.copyOf(alts)) : c;
      Expr folded = tryFoldCase(ctx, rebuilt, env, boxThunks);
      if (folded == null) {
        return rebuilt;
      }
      for (int i = 0; i < 8 && folded instanceof CaseE fc; i++) {
        Expr again = tryFoldCase(ctx, fc, env, boxThunks);
        if (again == null) {
          break;
        }
        folded = again;
      }
      return folded;
    }
    if (e instanceof LetE l) {
      // 1. First hoist any unconditional loop-header single-arm CaseE out of an
      //    immediately-entered LetRec loop so its unboxed fields become visible in env!
      if (l.rec() && l.binds().size() == 1) {
        Expr hoisted = tryHoistLoopHeaderCase(ctx, l);
        if (hoisted != null) {
          return rewriteExpr(ctx, hoisted, env, boxThunks, unswitchDepth);
        }
      }

      Map<String, ConInfo> inner = new HashMap<>(env);
      Map<String, BoxPrimThunk> innerBox = new HashMap<>(boxThunks);
      Set<String> letBoundKeys = new HashSet<>();
      for (Bind b : l.binds()) {
        String bk = b.binder().id().key();
        letBoundKeys.add(bk);
        killShadowed(inner, bk);
        killShadowedBox(innerBox, bk);
      }
      for (Bind b : l.binds()) {
        if (b.rhs() instanceof ConRhs c) {
          if (!argsMentionAny(c.args(), letBoundKeys)) {
            inner.put(b.binder().id().key(), new ConInfo(c.con(), c.args()));
          }
        } else if (!l.rec() && !l.noEscape()) {
          BoxPrimThunk bt = matchBoxPrimThunk(b, letBoundKeys);
          if (bt != null) {
            innerBox.put(b.binder().id().key(), bt);
          }
        }
      }
      Map<String, ConInfo> rhsEnv = l.rec() ? inner : env;
      Map<String, BoxPrimThunk> rhsBox = l.rec() ? innerBox : boxThunks;
      List<Bind> binds = new ArrayList<>();
      for (Bind b : l.binds()) {
        binds.add(rewriteBind(ctx, b, rhsEnv, rhsBox, unswitchDepth));
      }
      Expr body = rewriteExpr(ctx, l.body(), inner, innerBox, unswitchDepth);
      List<Bind> pruned = pruneDead(ctx, binds, body, l.rec());
      if (pruned.isEmpty()) {
        return body;
      }
      LetE rebuilt =
          (pruned.size() != l.binds().size() || body != l.body() || bindsChanged(pruned, l.binds()))
              ? new LetE(l.noEscape(), l.rec(), List.copyOf(pruned), body)
              : l;

      // 1b. W28F full-laziness float-out: hoist pure lambda-invariant lets
      // out of immediately-nested non-recursive closures (e.g. `modulus`
      // over outer-bound `bits` bound inside `\seed -> ...`). Thunk
      // allocation is pure, so sharing it across applications is sound;
      // only provably total RHSs float (potentially-throwing bindings such
      // as `2 ^ bits` on a negative `bits` stay put and ride the O(1)
      // `pow2` intrinsic + cache instead, keeping laziness exception-exact).
      if (!rebuilt.rec() && !rebuilt.noEscape()) {
        LetE floated = tryFloatLambdaInvariants(ctx, rebuilt);
        if (floated != null) {
          return floated;
        }
      }

      // 2. Guarded 1-iteration loop unswitching on small recursive loops whose
      //    continuation arm forces a loop-invariant single-constructor variable.
      if (rebuilt.rec() && rebuilt.binds().size() == 1 && unswitchDepth < MAX_UNSWITCH_DEPTH) {
        LetE unswitched = tryUnswitchBranchCase(ctx, rebuilt, inner, unswitchDepth);
        if (unswitched != null) {
          return unswitched;
        }
      }
      return rebuilt;
    }
    if (e instanceof TickE t) {
      Expr body = rewriteExpr(ctx, t.body(), env, boxThunks, unswitchDepth);
      return body == t.body() ? t : new TickE(t.tick(), body);
    }
    return e;
  }

  private static boolean argsMentionBinder(List<Arg> args, String key) {
    for (Arg a : args) {
      if (a instanceof VarArg v && v.id().key().equals(key)) {
        return true;
      }
    }
    return false;
  }

  private static boolean argsMentionAny(List<Arg> args, Set<String> keys) {
    if (keys.isEmpty()) {
      return false;
    }
    for (Arg a : args) {
      if (a instanceof VarArg v && keys.contains(v.id().key())) {
        return true;
      }
    }
    return false;
  }

  /**
   * Remove {@code key} both as a mapped scrutinee and from any {@link ConInfo}
   * whose field arguments reference {@code key}, preventing capture when an
   * inner binder shadows an outer constructor field.
   */
  private static void killShadowed(Map<String, ConInfo> env, String key) {
    if (env.isEmpty()) {
      return;
    }
    env.remove(key);
    if (!env.isEmpty()) {
      env.entrySet().removeIf(e -> argsMentionBinder(e.getValue().args(), key));
    }
  }

  private static void killShadowedBox(Map<String, BoxPrimThunk> boxThunks, String key) {
    if (boxThunks.isEmpty()) {
      return;
    }
    boxThunks.remove(key);
    if (!boxThunks.isEmpty()) {
      boxThunks.entrySet().removeIf(e ->
          e.getValue().srcVar().key().equals(key)
              || argsMentionBinder(e.getValue().op().args(), key));
    }
  }

  private static Map<String, BoxPrimThunk> boxThunksForAlt(
      Map<String, BoxPrimThunk> boxThunks, CaseE c, Alt a) {
    if (boxThunks.isEmpty()) {
      return boxThunks;
    }
    Map<String, BoxPrimThunk> inner = new HashMap<>(boxThunks);
    killShadowedBox(inner, c.binder().id().key());
    for (Binder b : a.binders()) {
      killShadowedBox(inner, b.id().key());
    }
    return inner;
  }

  private static boolean isTotalScalarBoxPrimop(String name) {
    return switch (name) {
      case "+#", "-#", "*#", "negateInt#", "xorI#", "andI#", "orI#",
          "plusWord#", "minusWord#", "timesWord#", "xor#", "and#", "or#" -> true;
      default -> false;
    };
  }

  private static BoxPrimThunk matchBoxPrimThunk(Bind b, Set<String> letBoundKeys) {
    if (!(b.rhs() instanceof Closure cl) || !cl.args().isEmpty()) {
      return null;
    }
    if (!"updatable".equals(cl.update()) && !"single-entry".equals(cl.update())) {
      return null;
    }
    if (!(cl.body() instanceof CaseE oc) || !"alg".equals(oc.altType().t())
        || !(oc.scrut() instanceof App sv) || !sv.args().isEmpty()
        || letBoundKeys.contains(sv.fun().key()) || oc.alts().size() != 1) {
      return null;
    }
    Alt da = oc.alts().get(0);
    if (!"data".equals(da.c()) || da.con() == null || da.binders().size() != 1) {
      return null;
    }
    Binder xB = da.binders().get(0);
    if (xB.reps() == null || xB.reps().size() != 1
        || xB.reps().get(0).isRef() || xB.reps().get(0).isVoid()) {
      return null;
    }
    String xKey = xB.id().key();
    String ocBinderKey = oc.binder().id().key();
    if (!(da.rhs() instanceof CaseE pc) || !"prim".equals(pc.altType().t())
        || pc.alts().size() != 1 || !"default".equals(pc.alts().get(0).c())
        || !pc.alts().get(0).binders().isEmpty()
        || !(pc.scrut() instanceof OpE op) || !"primop".equals(op.op().k())
        || !isTotalScalarBoxPrimop(op.op().name())) {
      return null;
    }
    for (Arg oa : op.args()) {
      if (oa instanceof LitArg) {
        continue;
      }
      if (oa instanceof VarArg va) {
        String vk = va.id().key();
        if (vk.equals(xKey)) {
          continue;
        }
        if (vk.equals(ocBinderKey) || letBoundKeys.contains(vk)) {
          return null;
        }
        continue;
      }
      return null;
    }
    if (!(pc.alts().get(0).rhs() instanceof ConE ce)
        || !ce.con().key().equals(da.con().key())
        || ce.args().size() != 1
        || !(ce.args().get(0) instanceof VarArg outV)
        || !outV.id().key().equals(pc.binder().id().key())) {
      return null;
    }
    return new BoxPrimThunk(sv.fun(), da.con(), op, xKey, pc.altType());
  }

  /**
   * Build the known-constructor environment inside alternative {@code a} of
   * {@code c}: removes shadowed binders, binds {@code c.binder}, and — for a
   * {@code data} alternative over a bare variable scrutinee {@code App(v, [])} —
   * records {@code v -> Con(altBinders)} so redundant inner cases over {@code v}
   * fold away.
   */
  private Map<String, ConInfo> envForAlt(
      Map<String, ConInfo> env, CaseE c, Expr scrut, Alt a) {
    Map<String, ConInfo> inner = new HashMap<>(env);
    String cbKey = c.binder().id().key();
    killShadowed(inner, cbKey);
    Set<String> altBinderKeys = new HashSet<>();
    for (Binder b : a.binders()) {
      killShadowed(inner, b.id().key());
      altBinderKeys.add(b.id().key());
    }
    if (!"alg".equals(c.altType().t())) {
      return inner;
    }
    if ("data".equals(a.c()) && a.con() != null) {
      List<Arg> fieldArgs = new ArrayList<>(a.binders().size());
      for (Binder b : a.binders()) {
        fieldArgs.add(new VarArg(b.id()));
      }
      ConInfo altCon = new ConInfo(a.con(), List.copyOf(fieldArgs));
      if (!altBinderKeys.contains(cbKey)) {
        inner.put(cbKey, altCon);
      }
      if (scrut instanceof App s && s.args().isEmpty()) {
        String sKey = s.fun().key();
        if (!sKey.equals(cbKey) && !altBinderKeys.contains(sKey)) {
          inner.put(sKey, altCon);
        }
      }
      return inner;
    }
    ConInfo known = resolveCon(scrut, env);
    if (known != null
        && !altBinderKeys.contains(cbKey)
        && !argsMentionBinder(known.args(), cbKey)
        && !argsMentionAny(known.args(), altBinderKeys)) {
      inner.put(cbKey, known);
    }
    return inner;
  }

  private Bind rewriteBind(OptCtx ctx, Bind b, Map<String, ConInfo> env,
      Map<String, BoxPrimThunk> boxThunks, int unswitchDepth) {
    if (b.rhs() instanceof Closure c) {
      Map<String, BoxPrimThunk> innerBox = boxThunks;
      if (!boxThunks.isEmpty() && !c.args().isEmpty()) {
        innerBox = new HashMap<>(boxThunks);
        for (Binder a : c.args()) {
          killShadowedBox(innerBox, a.id().key());
        }
      }
      Expr body = rewriteExpr(ctx, c.body(), envWithoutArgs(env, c.args()),
          innerBox, unswitchDepth);
      if (body != c.body()) {
        Set<String> argKeys = argKeySet(c.args());
        List<Ident> prunedFree = new ArrayList<>(c.free().size());
        for (Ident f : c.free()) {
          if (occursFree(body, f.key(), argKeys)) {
            prunedFree.add(f);
          }
        }
        return new Bind(b.binder(), new Closure(c.update(), c.ccs(), List.copyOf(prunedFree),
            c.args(), body, c.typeReps(), c.deadEnd()));
      }
    }
    return b;
  }

  private Map<String, ConInfo> envWithoutArgs(Map<String, ConInfo> env, List<Binder> args) {
    if (args.isEmpty()) {
      return env;
    }
    Map<String, ConInfo> inner = new HashMap<>(env);
    for (Binder a : args) {
      killShadowed(inner, a.id().key());
    }
    return inner;
  }

  private boolean bindsChanged(List<Bind> a, List<Bind> b) {
    if (a.size() != b.size()) {
      return true;
    }
    for (int i = 0; i < a.size(); i++) {
      if (a.get(i) != b.get(i)) {
        return true;
      }
    }
    return false;
  }

  /**
   * Rule 3 ({@code licm-header-case}): hoist an unconditional loop-header
   * single-constructor {@code CaseE} on a loop-invariant variable out of an
   * immediately-entered {@code LetE} {@code rec} loop (up to
   * {@link #MAX_HEADER_HOISTS} chained headers).
   */
  private Expr tryHoistLoopHeaderCase(OptCtx ctx, LetE initialLet) {
    LetE curLet = initialLet;
    List<CaseHeader> hoistedHeaders = new ArrayList<>();
    for (int h = 0; h < MAX_HEADER_HOISTS; h++) {
      if (!curLet.rec() || curLet.binds().size() != 1) {
        break;
      }
      Bind lb = curLet.binds().get(0);
      if (!(lb.rhs() instanceof Closure cl) || !isLoopFunctionClosure(cl)) {
        break;
      }
      String gKey = lb.binder().id().key();
      App entryApp = null;
      if (curLet.body() instanceof App directApp) {
        entryApp = directApp;
      } else if (!curLet.noEscape()
          && curLet.body() instanceof CaseE bodyCase
          && bodyCase.scrut() instanceof App scrutApp) {
        // Non-tail immediately-entered recursive loop: `case g(initArgs) of ...`
        // still evaluates `g(initArgs)` first when entering the `LetE`, so the
        // header `case v of ...` inside `g` is unconditional. The `!noEscape`
        // guard keeps join-point bodies conservative even though STG
        // `let-no-escape` binders never appear as a `CaseE` scrutinee.
        entryApp = scrutApp;
      } else {
        break;
      }
      if (!entryApp.fun().key().equals(gKey)
          || entryApp.args().size() != cl.args().size()) {
        break;
      }
      if (!(cl.body() instanceof CaseE hc)
          || !"alg".equals(hc.altType().t())
          || hc.alts().size() != 1) {
        break;
      }
      Alt alt = hc.alts().get(0);
      if (!"data".equals(alt.c()) || alt.con() == null) {
        break;
      }
      if (!(hc.scrut() instanceof App scrutApp) || !scrutApp.args().isEmpty()) {
        break;
      }
      Ident v = scrutApp.fun();
      if (v.key().equals(gKey) || isArgKey(cl.args(), v.key())) {
        break;
      }
      ctx.recordMatch(NAME, "licm-header-case");
      Map<String, Arg> rename = new LinkedHashMap<>();
      Binder freshCb = freshBinder(hc.binder());
      rename.put(hc.binder().id().key(), new VarArg(freshCb.id()));
      List<Binder> freshAbs = new ArrayList<>(alt.binders().size());
      for (Binder ab : alt.binders()) {
        Binder fab = freshBinder(ab);
        freshAbs.add(fab);
        rename.put(ab.id().key(), new VarArg(fab.id()));
      }
      Expr newLoopBody = Substitution.apply(rename, alt.rhs());
      if (newLoopBody == null) {
        break;
      }
      ctx.recordRewrite(NAME, "licm-header-case");
      hoistedHeaders.add(new CaseHeader(hc.scrut(), freshCb, hc.altType(), alt.con(), freshAbs));
      boolean stillSelfRec = occursFree(newLoopBody, gKey, argKeySet(cl.args()));
      Closure nextCl = new Closure(cl.update(), cl.ccs(), cl.free(), cl.args(),
          newLoopBody, cl.typeReps(), cl.deadEnd());
      curLet = new LetE(curLet.noEscape(), stillSelfRec,
          List.of(new Bind(lb.binder(), nextCl)), curLet.body());
    }
    if (hoistedHeaders.isEmpty()) {
      return null;
    }
    Expr acc = curLet;
    for (int i = hoistedHeaders.size() - 1; i >= 0; i--) {
      CaseHeader ch = hoistedHeaders.get(i);
      acc = new CaseE(ch.scrut(), ch.caseBinder(), ch.altType(),
          List.of(new Alt("data", ch.con(), null, ch.altBinders(), acc)));
    }
    return acc;
  }

  private record CaseHeader(
      Expr scrut,
      Binder caseBinder,
      ghcjvm.compiler.Jstg.AltType altType,
      Ident con,
      List<Binder> altBinders) {}

  /**
   * Rule 4 ({@code licm-branch-case}): 1-iteration guarded loop unswitching.
   * When {@code l} is a small single-binding recursive loop whose body begins
   * with a {@code CaseE} guard/unpack spine (up to
   * {@link #MAX_UNSWITCH_SPINE_DEPTH} deep, e.g. {@code case >=# i y} or
   * {@code case xs of : y ys -> case y of I# ipv -> ...}) and a recursive arm
   * forces a single-constructor {@code alg} {@code CaseE} over a loop-invariant
   * variable {@code v}, specialize a fresh inner loop {@code g_hot} inside that
   * arm where {@code v}'s fields are already bound in registers.
   */
  private LetE tryUnswitchBranchCase(
      OptCtx ctx, LetE l, Map<String, ConInfo> env, int unswitchDepth) {
    Bind lb = l.binds().get(0);
    if (!(lb.rhs() instanceof Closure cl) || !isLoopFunctionClosure(cl)) {
      return null;
    }
    String gKey = lb.binder().id().key();
    if (countNodes(cl.body(), MAX_UNSWITCH_NODES + 1) > MAX_UNSWITCH_NODES) {
      return null;
    }
    if (!(cl.body() instanceof CaseE)) {
      return null;
    }
    if (!allCallsSaturated(cl.body(), gKey, cl.args().size(), new HashSet<>())) {
      return null;
    }
    Set<String> baseBound = argKeySet(cl.args());
    baseBound.add(gKey);
    Map<String, ConInfo> baseEnv = new HashMap<>(envWithoutArgs(env, cl.args()));
    killShadowed(baseEnv, gKey);

    Expr newOuterBody = tryUnswitchCaseSpine(
        ctx, l.noEscape(), lb.binder(), cl, cl.body(), 0, baseBound, baseEnv, unswitchDepth);
    if (newOuterBody == null) {
      return null;
    }
    boolean stillSelfRec = occursFree(newOuterBody, gKey, argKeySet(cl.args()));
    Closure newOuterCl = new Closure(cl.update(), cl.ccs(), cl.free(), cl.args(),
        newOuterBody, cl.typeReps(), cl.deadEnd());
    return new LetE(l.noEscape(), stillSelfRec, List.of(new Bind(lb.binder(), newOuterCl)), l.body());
  }

  private Expr tryUnswitchCaseSpine(
      OptCtx ctx,
      boolean noEscape,
      Binder gBinder,
      Closure cl,
      Expr cur,
      int spineDepth,
      Set<String> boundInsideLoop,
      Map<String, ConInfo> envAtSite,
      int unswitchDepth) {
    if (cur instanceof LetE spineLet) {
      // Wave 30A: step through `LetE` bindings interleaved in the guard/unpack
      // spine (e.g. `case xs of : y ys -> let thunk = ... in case seed ...`).
      // Every locally bound key becomes loop-internal (an invariant scrutinee
      // `v` bound here can never be loop-invariant), and its shadowing is
      // evicted from the constructor environment.
      if (spineDepth < 1 || spineDepth >= MAX_UNSWITCH_SPINE_DEPTH) {
        return null;
      }
      if (spineLet.noEscape()) {
        for (Bind b : spineLet.binds()) {
          if (b.rhs() instanceof Closure bc) {
            Set<String> bShadow = argKeySet(bc.args());
            if (spineLet.rec()) {
              for (Bind sb : spineLet.binds()) {
                bShadow.add(sb.binder().id().key());
              }
            }
            if (occursFree(bc.body(), gBinder.id().key(), bShadow)) {
              return null;
            }
          }
        }
      }
      Set<String> innerBound = new HashSet<>(boundInsideLoop);
      Map<String, ConInfo> bodyEnv = new HashMap<>(envAtSite);
      for (Bind b : spineLet.binds()) {
        innerBound.add(b.binder().id().key());
        killShadowed(bodyEnv, b.binder().id().key());
      }
      Expr rewrittenBody = tryUnswitchCaseSpine(
          ctx, noEscape, gBinder, cl, spineLet.body(),
          spineDepth + 1, innerBound, bodyEnv, unswitchDepth);
      if (rewrittenBody == null) {
        return null;
      }
      return new LetE(spineLet.noEscape(), spineLet.rec(), spineLet.binds(), rewrittenBody);
    }
    if (!(cur instanceof CaseE c)) {
      return null;
    }
    // At spineDepth >= 1 (strictly under at least one loop guard / spine unpack),
    // check whether c itself is a loop-invariant single-constructor CaseE.
    if (spineDepth >= 1) {
      CaseE unswitchedHere = tryUnswitchInvariantCase(
          ctx, noEscape, gBinder, cl, c, boundInsideLoop, envAtSite, unswitchDepth);
      if (unswitchedHere != null) {
        return unswitchedHere;
      }
    }
    if (spineDepth >= MAX_UNSWITCH_SPINE_DEPTH) {
      return null;
    }
    String cbKey = c.binder().id().key();
    List<Alt> newAlts = new ArrayList<>(c.alts().size());
    boolean didUnswitch = false;
    for (Alt alt : c.alts()) {
      if (didUnswitch) {
        newAlts.add(alt);
        continue;
      }
      Set<String> armBound = new HashSet<>(boundInsideLoop);
      armBound.add(cbKey);
      Map<String, ConInfo> armEnv = new HashMap<>(envAtSite);
      killShadowed(armEnv, cbKey);
      for (Binder b : alt.binders()) {
        armBound.add(b.id().key());
        killShadowed(armEnv, b.id().key());
      }
      Expr rewrittenRhs = tryUnswitchCaseSpine(
          ctx, noEscape, gBinder, cl, alt.rhs(), spineDepth + 1, armBound, armEnv, unswitchDepth);
      if (rewrittenRhs != null) {
        didUnswitch = true;
        newAlts.add(new Alt(alt.c(), alt.con(), alt.lit(), alt.binders(), rewrittenRhs));
      } else {
        newAlts.add(alt);
      }
    }
    if (!didUnswitch) {
      return null;
    }
    return new CaseE(c.scrut(), c.binder(), c.altType(), List.copyOf(newAlts));
  }

  private CaseE tryUnswitchInvariantCase(
      OptCtx ctx,
      boolean noEscape,
      Binder gBinder,
      Closure cl,
      CaseE innerCase,
      Set<String> boundInsideLoop,
      Map<String, ConInfo> envAtSite,
      int unswitchDepth) {
    if (!"alg".equals(innerCase.altType().t()) || innerCase.alts().size() != 1) {
      return null;
    }
    Alt dataAlt = innerCase.alts().get(0);
    if (!"data".equals(dataAlt.c()) || dataAlt.con() == null) {
      return null;
    }
    if (!(innerCase.scrut() instanceof App scrutApp) || !scrutApp.args().isEmpty()) {
      return null;
    }
    Ident v = scrutApp.fun();
    if (boundInsideLoop.contains(v.key())) {
      return null;
    }
    if (!noEscape && worstCaseLanes(cl, dataAlt.binders()) > Abi.REGISTER_CAPACITY) {
      return null;
    }
    String gKey = gBinder.id().key();
    Set<String> innerShadow = new HashSet<>();
    innerShadow.add(innerCase.binder().id().key());
    Set<String> altBinderKeys = new HashSet<>();
    List<Arg> fieldArgs = new ArrayList<>(dataAlt.binders().size());
    for (Binder b : dataAlt.binders()) {
      innerShadow.add(b.id().key());
      altBinderKeys.add(b.id().key());
      fieldArgs.add(new VarArg(b.id()));
    }
    if (altBinderKeys.contains(v.key())
        || innerShadow.contains(gKey)
        || !occursFree(dataAlt.rhs(), gKey, innerShadow)) {
      return null;
    }

    ctx.recordMatch(NAME, "licm-branch-case");
    Binder gHotBinder = new Binder(
        freshLocal(gBinder.id().name() + "_hot"), gBinder.reps(), false);
    Closure clHotRaw = alphaCloneClosure(cl, Map.of(gKey, gHotBinder.id()));
    if (clHotRaw == null) {
      return null;
    }
    Map<String, ConInfo> hotEnv = new HashMap<>(envAtSite);
    killShadowed(hotEnv, innerCase.binder().id().key());
    for (String k : altBinderKeys) {
      killShadowed(hotEnv, k);
    }
    hotEnv.put(v.key(), new ConInfo(dataAlt.con(), List.copyOf(fieldArgs)));

    long foldsBefore = ctx.statsFor(NAME).counters().getOrDefault("rewrote/case-con-fold", 0L);
    Expr hotBody = rewriteExpr(
        ctx, clHotRaw.body(), envWithoutArgs(hotEnv, clHotRaw.args()), unswitchDepth + 1);
    long foldsAfter = ctx.statsFor(NAME).counters().getOrDefault("rewrote/case-con-fold", 0L);
    if (foldsAfter <= foldsBefore) {
      return null;
    }
    Expr redirectedFirstIter =
        Substitution.apply(Map.of(gKey, new VarArg(gHotBinder.id())), dataAlt.rhs());
    if (redirectedFirstIter == null) {
      return null;
    }
    ctx.recordRewrite(NAME, "licm-branch-case");
    boolean hotSelfRec = occursFree(hotBody, gHotBinder.id().key(), argKeySet(clHotRaw.args()));
    Closure clHot = new Closure(clHotRaw.update(), clHotRaw.ccs(), List.of(),
        clHotRaw.args(), hotBody, clHotRaw.typeReps(), clHotRaw.deadEnd());
    LetE hotLet = new LetE(noEscape, hotSelfRec, List.of(new Bind(gHotBinder, clHot)), redirectedFirstIter);
    Alt newDataAlt = new Alt(dataAlt.c(), dataAlt.con(), dataAlt.lit(), dataAlt.binders(), hotLet);
    return new CaseE(innerCase.scrut(), innerCase.binder(), innerCase.altType(), List.of(newDataAlt));
  }

  private static int worstCaseLanes(Closure cl, List<Binder> extraBinders) {
    int n = cl.free().size();
    for (Binder a : cl.args()) {
      n += Math.max(1, a.reps().size());
    }
    for (Binder b : extraBinders) {
      n += Math.max(1, b.reps().size());
    }
    return n;
  }

  private static boolean isLoopFunctionClosure(Closure cl) {
    return !cl.args().isEmpty()
        && ("reentrant".equals(cl.update()) || "jumped-to".equals(cl.update()));
  }

  private static boolean isArgKey(List<Binder> args, String key) {
    for (Binder a : args) {
      if (a.id().key().equals(key)) {
        return true;
      }
    }
    return false;
  }

  private static Set<String> argKeySet(List<Binder> args) {
    Set<String> out = new HashSet<>();
    for (Binder a : args) {
      out.add(a.id().key());
    }
    return out;
  }

  private boolean allCallsSaturated(Expr e, String fKey, int nargs, Set<String> shadowed) {
    if (e instanceof App a) {
      if (!shadowed.contains(a.fun().key()) && a.fun().key().equals(fKey)) {
        if (a.args().size() != nargs) {
          return false;
        }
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
      return !argsEscape(c.args(), fKey, shadowed);
    }
    if (e instanceof OpE o) {
      return !argsEscape(o.args(), fKey, shadowed);
    }
    if (e instanceof CaseE c) {
      if (!allCallsSaturated(c.scrut(), fKey, nargs, shadowed)) {
        return false;
      }
      Set<String> inner = new HashSet<>(shadowed);
      inner.add(c.binder().id().key());
      for (Alt a : c.alts()) {
        Set<String> alt = new HashSet<>(inner);
        for (Binder b : a.binders()) {
          alt.add(b.id().key());
        }
        if (!allCallsSaturated(a.rhs(), fKey, nargs, alt)) {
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
          Set<String> inner = new HashSet<>(rhsScope);
          for (Binder a : c.args()) {
            inner.add(a.id().key());
          }
          if (!allCallsSaturated(c.body(), fKey, nargs, inner)) {
            return false;
          }
        } else if (b.rhs() instanceof ConRhs cr) {
          if (argsEscape(cr.args(), fKey, rhsScope)) {
            return false;
          }
        }
      }
      Set<String> bodyScope = new HashSet<>(shadowed);
      for (Bind b : l.binds()) {
        bodyScope.add(b.binder().id().key());
      }
      return allCallsSaturated(l.body(), fKey, nargs, bodyScope);
    }
    if (e instanceof TickE t) {
      return allCallsSaturated(t.body(), fKey, nargs, shadowed);
    }
    return true;
  }

  private static boolean argsEscape(List<Arg> args, String fKey, Set<String> shadowed) {
    for (Arg a : args) {
      if (a instanceof VarArg v && !shadowed.contains(v.id().key())
          && v.id().key().equals(fKey)) {
        return true;
      }
    }
    return false;
  }

  private static int countNodes(Expr e, int cap) {
    if (cap <= 0) {
      return 1;
    }
    int n = 1;
    if (e instanceof CaseE c) {
      n += countNodes(c.scrut(), cap - n);
      for (Alt a : c.alts()) {
        if (n >= cap) {
          return n;
        }
        n += countNodes(a.rhs(), cap - n);
      }
    } else if (e instanceof LetE l) {
      for (Bind b : l.binds()) {
        if (n >= cap) {
          return n;
        }
        if (b.rhs() instanceof Closure c) {
          n += 1 + countNodes(c.body(), cap - n - 1);
        } else {
          n += 1;
        }
      }
      if (n < cap) {
        n += countNodes(l.body(), cap - n);
      }
    } else if (e instanceof TickE t) {
      n += countNodes(t.body(), cap - n);
    }
    return n;
  }

  /** Alpha-clone {@code cl} with brand-new local binders throughout its subtree. */
  private Closure alphaCloneClosure(Closure cl, Map<String, Ident> env) {
    Map<String, Ident> sub = new HashMap<>(env);
    List<Binder> newArgs = new ArrayList<>(cl.args().size());
    for (Binder a : cl.args()) {
      Binder fa = freshBinder(a);
      newArgs.add(fa);
      sub.put(a.id().key(), fa.id());
    }
    Expr body = alphaCloneExpr(cl.body(), sub);
    if (body == null) {
      return null;
    }
    return new Closure(cl.update(), cl.ccs(), List.of(),
        List.copyOf(newArgs), body, cl.typeReps(), cl.deadEnd());
  }

  private Expr alphaCloneExpr(Expr e, Map<String, Ident> sub) {
    if (e instanceof App a) {
      Ident fun = sub.getOrDefault(a.fun().key(), a.fun());
      List<Arg> args = new ArrayList<>(a.args().size());
      for (Arg arg : a.args()) {
        args.add(alphaCloneArg(arg, sub));
      }
      return new App(fun, List.copyOf(args));
    }
    if (e instanceof ConE c) {
      List<Arg> args = new ArrayList<>(c.args().size());
      for (Arg arg : c.args()) {
        args.add(alphaCloneArg(arg, sub));
      }
      return new ConE(c.con(), List.copyOf(args), c.argReps());
    }
    if (e instanceof OpE o) {
      List<Arg> args = new ArrayList<>(o.args().size());
      for (Arg arg : o.args()) {
        args.add(alphaCloneArg(arg, sub));
      }
      return new OpE(o.op(), List.copyOf(args), o.resultReps(), o.resultTycon());
    }
    if (e instanceof CaseE c) {
      Expr scrut = alphaCloneExpr(c.scrut(), sub);
      if (scrut == null) {
        return null;
      }
      Map<String, Ident> inner = new HashMap<>(sub);
      Binder cb = freshBinder(c.binder());
      inner.put(c.binder().id().key(), cb.id());
      List<Alt> alts = new ArrayList<>(c.alts().size());
      for (Alt a : c.alts()) {
        Map<String, Ident> altSub = new HashMap<>(inner);
        List<Binder> bs = new ArrayList<>(a.binders().size());
        for (Binder b : a.binders()) {
          Binder fb = freshBinder(b);
          bs.add(fb);
          altSub.put(b.id().key(), fb.id());
        }
        Expr rhs = alphaCloneExpr(a.rhs(), altSub);
        if (rhs == null) {
          return null;
        }
        alts.add(new Alt(a.c(), a.con(), a.lit(), List.copyOf(bs), rhs));
      }
      return new CaseE(scrut, cb, c.altType(), List.copyOf(alts));
    }
    if (e instanceof LetE l) {
      Map<String, Ident> bodySub = new HashMap<>(sub);
      List<Binder> newBinders = new ArrayList<>(l.binds().size());
      for (Bind b : l.binds()) {
        Binder fb = freshBinder(b.binder());
        newBinders.add(fb);
        bodySub.put(b.binder().id().key(), fb.id());
      }
      Map<String, Ident> rhsSub = l.rec() ? bodySub : sub;
      List<Bind> binds = new ArrayList<>(l.binds().size());
      for (int i = 0; i < l.binds().size(); i++) {
        Bind b = l.binds().get(i);
        Binder fb = newBinders.get(i);
        if (b.rhs() instanceof Closure c) {
          Closure cc = alphaCloneClosure(c, rhsSub);
          if (cc == null) {
            return null;
          }
          binds.add(new Bind(fb, cc));
        } else if (b.rhs() instanceof ConRhs cr) {
          List<Arg> args = new ArrayList<>(cr.args().size());
          for (Arg arg : cr.args()) {
            args.add(alphaCloneArg(arg, rhsSub));
          }
          binds.add(new Bind(fb, new ConRhs(cr.ccs(), cr.con(), List.copyOf(args), cr.ticks())));
        } else {
          return null;
        }
      }
      Expr body = alphaCloneExpr(l.body(), bodySub);
      if (body == null) {
        return null;
      }
      return new LetE(l.noEscape(), l.rec(), List.copyOf(binds), body);
    }
    if (e instanceof TickE t) {
      Expr body = alphaCloneExpr(t.body(), sub);
      return body == null ? null : new TickE(t.tick(), body);
    }
    return e;
  }

  private static Arg alphaCloneArg(Arg a, Map<String, Ident> sub) {
    if (a instanceof VarArg v) {
      Ident mapped = sub.get(v.id().key());
      return mapped == null ? v : new VarArg(mapped);
    }
    return a;
  }

  /**
   * Recompute exact, minimal, deduplicated {@code Closure.free()} lists across all
   * nested {@code LetE}-bound closures inside {@code e} (bottom-up), preserving
   * {@link JstgVerify} Rules 2–3 after CSE/hoisting/unswitching rewrites.
   */
  private Expr syncLocalClosureFrees(Expr e, Map<String, Ident> inScope) {
    if (e instanceof CaseE c) {
      Expr scrut = syncLocalClosureFrees(c.scrut(), inScope);
      Map<String, Ident> inner = new LinkedHashMap<>(inScope);
      if (c.binder().id().isLocal()) {
        inner.put(c.binder().id().key(), c.binder().id());
      }
      List<Alt> alts = new ArrayList<>(c.alts().size());
      boolean changed = scrut != c.scrut();
      for (Alt a : c.alts()) {
        Map<String, Ident> altScope = new LinkedHashMap<>(inner);
        for (Binder b : a.binders()) {
          if (b.id().isLocal()) {
            altScope.put(b.id().key(), b.id());
          }
        }
        Expr rhs = syncLocalClosureFrees(a.rhs(), altScope);
        if (rhs != a.rhs()) {
          changed = true;
        }
        alts.add(rhs == a.rhs() ? a : new Alt(a.c(), a.con(), a.lit(), a.binders(), rhs));
      }
      return changed ? new CaseE(scrut, c.binder(), c.altType(), List.copyOf(alts)) : c;
    }
    if (e instanceof LetE l) {
      Map<String, Ident> bodyScope = new LinkedHashMap<>(inScope);
      for (Bind b : l.binds()) {
        if (b.binder().id().isLocal()) {
          bodyScope.put(b.binder().id().key(), b.binder().id());
        }
      }
      Map<String, Ident> rhsScope = l.rec() ? bodyScope : inScope;
      List<Bind> newBinds = new ArrayList<>(l.binds().size());
      boolean changed = false;
      for (Bind b : l.binds()) {
        if (b.rhs() instanceof Closure c) {
          Map<String, Ident> clInner = new LinkedHashMap<>(rhsScope);
          Set<String> argKeys = new HashSet<>();
          for (Binder a : c.args()) {
            if (a.id().isLocal()) {
              clInner.put(a.id().key(), a.id());
            }
            argKeys.add(a.id().key());
          }
          Expr syncedBody = syncLocalClosureFrees(c.body(), clInner);
          Set<String> needed = new LinkedHashSet<>();
          collectUnboundLocalKeys(syncedBody, argKeys, needed);
          List<Ident> newFree = new ArrayList<>();
          Set<String> added = new HashSet<>();
          for (Ident oldF : c.free()) {
            if (oldF.isLocal() && rhsScope.containsKey(oldF.key()) && needed.contains(oldF.key())
                && added.add(oldF.key())) {
              newFree.add(rhsScope.get(oldF.key()));
            }
          }
          for (String req : needed) {
            Ident resolved = rhsScope.get(req);
            if (resolved != null && resolved.isLocal() && added.add(req)) {
              newFree.add(resolved);
            }
          }
          if (syncedBody != c.body() || !newFree.equals(c.free())) {
            changed = true;
            newBinds.add(new Bind(b.binder(), new Closure(
                c.update(), c.ccs(), List.copyOf(newFree),
                c.args(), syncedBody, c.typeReps(), c.deadEnd())));
          } else {
            newBinds.add(b);
          }
        } else {
          newBinds.add(b);
        }
      }
      Expr syncedLetBody = syncLocalClosureFrees(l.body(), bodyScope);
      if (changed || syncedLetBody != l.body()) {
        return new LetE(l.noEscape(), l.rec(), List.copyOf(newBinds), syncedLetBody);
      }
      return l;
    }
    if (e instanceof TickE t) {
      Expr body = syncLocalClosureFrees(t.body(), inScope);
      return body == t.body() ? t : new TickE(t.tick(), body);
    }
    return e;
  }

  /**
   * Collect local identifier keys referenced inside {@code e} (or already
   * synced inner {@code Closure.free()} lists) that are not bound in {@code bound}.
   */
  private static void collectUnboundLocalKeys(Expr e, Set<String> bound, Set<String> out) {
    if (e instanceof App a) {
      if (a.fun().isLocal() && !bound.contains(a.fun().key())) {
        out.add(a.fun().key());
      }
      collectUnboundArgKeys(a.args(), bound, out);
    } else if (e instanceof ConE c) {
      collectUnboundArgKeys(c.args(), bound, out);
    } else if (e instanceof OpE o) {
      collectUnboundArgKeys(o.args(), bound, out);
    } else if (e instanceof CaseE c) {
      collectUnboundLocalKeys(c.scrut(), bound, out);
      Set<String> inner = new HashSet<>(bound);
      inner.add(c.binder().id().key());
      for (Alt a : c.alts()) {
        Set<String> altBound = new HashSet<>(inner);
        for (Binder b : a.binders()) {
          altBound.add(b.id().key());
        }
        collectUnboundLocalKeys(a.rhs(), altBound, out);
      }
    } else if (e instanceof LetE l) {
      Set<String> rhsBound = new HashSet<>(bound);
      if (l.rec()) {
        for (Bind b : l.binds()) {
          rhsBound.add(b.binder().id().key());
        }
      }
      for (Bind b : l.binds()) {
        if (b.rhs() instanceof Closure c) {
          for (Ident f : c.free()) {
            if (f.isLocal() && !rhsBound.contains(f.key())) {
              out.add(f.key());
            }
          }
        } else if (b.rhs() instanceof ConRhs cr) {
          collectUnboundArgKeys(cr.args(), rhsBound, out);
        }
      }
      Set<String> bodyBound = new HashSet<>(bound);
      for (Bind b : l.binds()) {
        bodyBound.add(b.binder().id().key());
      }
      collectUnboundLocalKeys(l.body(), bodyBound, out);
    } else if (e instanceof TickE t) {
      collectUnboundLocalKeys(t.body(), bound, out);
    }
  }

  private static void collectUnboundArgKeys(List<Arg> args, Set<String> bound, Set<String> out) {
    for (Arg arg : args) {
      if (arg instanceof VarArg v && v.id().isLocal() && !bound.contains(v.id().key())) {
        out.add(v.id().key());
      }
    }
  }

  private Binder freshBinder(Binder proto) {
    return new Binder(freshLocal(proto.id().name()), proto.reps(), false);
  }

  private Ident freshLocal(String base) {
    for (int i = 0; ; i++) {
      String name = base + "_licm" + (freshSeq + i);
      int ord = 2_000_000 + freshSeq + i;
      Map<String, Object> m = new LinkedHashMap<>();
      m.put("entity", "binding");
      m.put("name", name);
      m.put("ns", "v");
      m.put("ord", ord);
      Ident id = new Ident(Json.render(m), "binding", null, null, "v", name, null, ord);
      if (takenKeys == null || takenKeys.add(id.key())) {
        freshSeq += i + 1;
        return id;
      }
    }
  }

  private static Set<String> collectDocKeys(Doc doc) {
    Set<String> out = new HashSet<>();
    for (Item item : doc.bindings()) {
      if (item instanceof BindGroup g) {
        for (Bind b : g.binds()) {
          out.add(b.binder().id().key());
          if (b.rhs() instanceof Closure c) {
            for (Binder a : c.args()) {
              out.add(a.id().key());
            }
            collectDeclaredKeys(c.body(), out);
          }
        }
      }
    }
    if (doc.externals() != null) {
      out.addAll(doc.externals().keySet());
    }
    return out;
  }

  private static void collectDeclaredKeys(Expr e, Set<String> out) {
    if (e instanceof CaseE c) {
      out.add(c.binder().id().key());
      collectDeclaredKeys(c.scrut(), out);
      for (Alt a : c.alts()) {
        for (Binder b : a.binders()) {
          out.add(b.id().key());
        }
        collectDeclaredKeys(a.rhs(), out);
      }
    } else if (e instanceof LetE l) {
      for (Bind b : l.binds()) {
        out.add(b.binder().id().key());
        if (b.rhs() instanceof Closure c) {
          for (Binder a : c.args()) {
            out.add(a.id().key());
          }
          collectDeclaredKeys(c.body(), out);
        }
      }
      collectDeclaredKeys(l.body(), out);
    } else if (e instanceof TickE t) {
      collectDeclaredKeys(t.body(), out);
    }
  }

  /** Resolve a scrutinee to a manifest constructor value, if possible. */
  private ConInfo resolveCon(Expr scrut, Map<String, ConInfo> env) {
    if (scrut instanceof ConE c) {
      return new ConInfo(c.con(), c.args());
    }
    if (scrut instanceof App a && a.args().isEmpty()) {
      ConInfo local = env.get(a.fun().key());
      if (local != null) {
        return local;
      }
      return topEnv != null ? topEnv.get(a.fun().key()) : null;
    }
    return null;
  }

  /**
   * Fold a case over a known constructor. Returns the replacement
   * expression, or null when no fold applies.
   */
  private Expr tryFoldCase(OptCtx ctx, CaseE c, Map<String, ConInfo> env,
      Map<String, BoxPrimThunk> boxThunks) {
    if (!"alg".equals(c.altType().t())) {
      return null;
    }
    ConInfo known = resolveCon(c.scrut(), env);
    if (known == null) {
      if (!boxThunks.isEmpty() && c.scrut() instanceof App sa && sa.args().isEmpty()) {
        BoxPrimThunk bt = boxThunks.get(sa.fun().key());
        if (bt != null) {
          ConInfo srcKnown = resolveCon(new App(bt.srcVar(), List.of()), env);
          if (srcKnown != null
              && srcKnown.con().key().equals(bt.con().key())
              && srcKnown.args().size() == 1) {
            Alt hitAlt = null;
            for (Alt a : c.alts()) {
              if ("data".equals(a.c()) && a.con() != null
                  && a.con().key().equals(bt.con().key())
                  && a.binders().size() == 1) {
                hitAlt = a;
                break;
              }
            }
            if (hitAlt != null
                && !occursFree(hitAlt.rhs(), c.binder().id().key(), new HashSet<>())) {
              List<Arg> newOpArgs = new ArrayList<>(bt.op().args().size());
              for (Arg oa : bt.op().args()) {
                if (oa instanceof VarArg va && va.id().key().equals(bt.xKey())) {
                  newOpArgs.add(srcKnown.args().get(0));
                } else {
                  newOpArgs.add(oa);
                }
              }
              ctx.recordMatch(NAME, "box-thunk-fold");
              ctx.recordRewrite(NAME, "box-thunk-fold");
              OpE newOp = new OpE(bt.op().op(), List.copyOf(newOpArgs),
                  bt.op().resultReps(), bt.op().resultTycon());
              return new CaseE(newOp, hitAlt.binders().get(0), bt.primAltType(),
                  List.of(new Alt("default", null, null, List.of(), hitAlt.rhs())));
            }
          }
        }
      }
      return null;
    }
    ctx.recordMatch(NAME, "case-con-fold");
    Alt hit = null;
    Alt dflt = null;
    for (Alt a : c.alts()) {
      if ("data".equals(a.c()) && a.con() != null && a.con().key().equals(known.con().key())) {
        if (a.binders().size() == known.args().size()) {
          hit = a;
          break;
        }
      } else if ("default".equals(a.c()) && dflt == null) {
        dflt = a;
      }
    }
    Alt chosen = hit != null ? hit : dflt;
    if (chosen == null) {
      return null;
    }
    Map<String, Arg> sub = new HashMap<>();
    if (hit != null) {
      for (int i = 0; i < chosen.binders().size(); i++) {
        sub.put(chosen.binders().get(i).id().key(), known.args().get(i));
      }
    }
    Expr rhs = Substitution.apply(sub, chosen.rhs());
    if (rhs == null) {
      return null;
    }
    String binderKey = c.binder().id().key();
    if (occursFree(rhs, binderKey, new HashSet<>())) {
      if (c.scrut() instanceof App s && s.args().isEmpty()) {
        Expr again = Substitution.apply(Map.of(binderKey, new VarArg(s.fun())), rhs);
        if (again == null) {
          return null;
        }
        rhs = again;
      } else if (c.scrut() instanceof ConE) {
        rhs = new LetE(false, false,
            List.of(new Bind(c.binder(), new ConRhs("none", known.con(), known.args(), List.of()))),
            rhs);
      } else {
        return null;
      }
    }
    ctx.recordRewrite(NAME, "case-con-fold");
    return rhs;
  }

  /** Drop unused local bindings; returns the surviving binds. */
  private List<Bind> pruneDead(OptCtx ctx, List<Bind> binds, Expr body, boolean rec) {
    Set<String> refs = new HashSet<>();
    collectRefs(body, refs);
    if (rec) {
      for (Bind b : binds) {
        if (b.rhs() instanceof Closure c) {
          collectRefs(c.body(), refs);
        } else if (b.rhs() instanceof ConRhs cr) {
          collectArgRefs(cr.args(), refs);
        }
      }
    }
    List<Bind> kept = new ArrayList<>();
    for (Bind b : binds) {
      if (refs.contains(b.binder().id().key())) {
        kept.add(b);
      } else {
        ctx.recordMatch(NAME, "dead-let");
        ctx.recordRewrite(NAME, "dead-let");
      }
    }
    return kept;
  }

  private void collectRefs(Expr e, Set<String> refs) {
    if (e instanceof App a) {
      refs.add(a.fun().key());
      for (Arg arg : a.args()) {
        if (arg instanceof VarArg v) {
          refs.add(v.id().key());
        }
      }
    } else if (e instanceof ConE c) {
      collectArgRefs(c.args(), refs);
    } else if (e instanceof OpE o) {
      collectArgRefs(o.args(), refs);
    } else if (e instanceof CaseE c) {
      collectRefs(c.scrut(), refs);
      for (Alt a : c.alts()) {
        collectRefs(a.rhs(), refs);
      }
    } else if (e instanceof LetE l) {
      for (Bind b : l.binds()) {
        if (b.rhs() instanceof Closure c) {
          for (Ident f : c.free()) {
            refs.add(f.key());
          }
          collectRefs(c.body(), refs);
        } else if (b.rhs() instanceof ConRhs cr) {
          collectArgRefs(cr.args(), refs);
        }
      }
      collectRefs(l.body(), refs);
    } else if (e instanceof TickE t) {
      collectRefs(t.body(), refs);
    }
  }

  private void collectArgRefs(List<Arg> args, Set<String> refs) {
    for (Arg arg : args) {
      if (arg instanceof VarArg v) {
        refs.add(v.id().key());
      }
    }
  }

  /**
   * W28F full-laziness float-out: hoist pure lambda-invariant binds out of
   * immediately-nested non-recursive closures into this (non-recursive)
   * {@code LetE}'s bind list. A bind floats when its right-hand side is
   * provably total (constructor allocation or an application of a total
   * Integer worker over already-bound variables, including
   * {@code $w$spowImpl1} with a literal non-negative exponent) and none of
   * its local free variables mentions the inner closure's formals or a
   * sibling bind that stays inside. Thunk allocation is pure, so sharing
   * the floated binding across applications preserves semantics; the
   * totality gate keeps laziness exception-exact (a binding that could
   * throw, such as {@code 2 ^ bits} for a negative {@code bits} that the
   * taken branch never forces, stays inside and rides the O(1)
   * {@code pow2} intrinsic instead).
   *
   * <p>Free-list maintenance is verifier-safe by construction: floated binds
   * keep their own (still outer-bound) free lists, and the shrunk closure
   * takes a superset of its exact free set (every old entry plus the
   * floated binder keys, all bound at or above this {@code LetE}), which
   * {@code JstgVerify} accepts while remaining codegen-exact.
   */
  private LetE tryFloatLambdaInvariants(OptCtx ctx, LetE l) {
    List<Bind> binds = l.binds();
    Set<String> outerKeys = new HashSet<>();
    for (Bind b : binds) {
      outerKeys.add(b.binder().id().key());
    }
    List<Bind> allFloated = new ArrayList<>();
    List<Bind> out = new ArrayList<>(binds.size());
    boolean fired = false;
    for (Bind b : binds) {
      if (!(b.rhs() instanceof Closure c)
          || "jumped-to".equals(c.update())
          || c.args().isEmpty()
          || !(c.body() instanceof LetE inner)
          || inner.rec()
          || inner.noEscape()) {
        out.add(b);
        continue;
      }
      String selfKey = b.binder().id().key();
      Set<String> argKeys = argKeySet(c.args());
      if (occursFree(c.body(), selfKey, argKeys)) {
        out.add(b);
        continue;
      }
      Set<String> allInnerKeys = new HashSet<>();
      for (Bind ib : inner.binds()) {
        allInnerKeys.add(ib.binder().id().key());
      }
      Set<String> floatedKeys = new HashSet<>();
      List<Bind> floated = new ArrayList<>();
      List<Bind> kept = new ArrayList<>();
      for (Bind ib : inner.binds()) {
        String ibKey = ib.binder().id().key();
        Set<String> blocked = new HashSet<>(argKeys);
        for (String k : allInnerKeys) {
          if (!floatedKeys.contains(k)) {
            blocked.add(k);
          }
        }
        blocked.remove(ibKey);
        if (isFloatableRhs(ib)
            && !floatFreeKeys(ib).stream().anyMatch(blocked::contains)
            && !outerKeys.contains(ibKey)
            && !selfKey.equals(ibKey)
            && !occursFree(l, ibKey, Set.of())) {
          floated.add(ib);
          floatedKeys.add(ibKey);
          outerKeys.add(ibKey);
        } else {
          kept.add(ib);
        }
      }
      if (floated.isEmpty()) {
        out.add(b);
        continue;
      }
      Expr newInnerBody = kept.isEmpty()
          ? inner.body()
          : new LetE(inner.noEscape(), false, List.copyOf(kept), inner.body());
      List<Ident> newFree = new ArrayList<>();
      Set<String> added = new HashSet<>();
      for (Ident f : c.free()) {
        if (added.add(f.key())) {
          newFree.add(f);
        }
      }
      for (Bind fb : floated) {
        if (added.add(fb.binder().id().key())) {
          newFree.add(fb.binder().id());
        }
      }
      Closure shrunk = new Closure(c.update(), c.ccs(), List.copyOf(newFree),
          c.args(), newInnerBody, c.typeReps(), c.deadEnd());
      allFloated.addAll(floated);
      out.add(new Bind(b.binder(), shrunk));
      ctx.recordMatch(NAME, "licm-lambda-float");
      ctx.recordRewrite(NAME, "licm-lambda-float");
      fired = true;
    }
    if (!fired) {
      return null;
    }
    LetE res = new LetE(l.noEscape(), false, List.copyOf(out), l.body());
    for (int i = allFloated.size() - 1; i >= 0; i--) {
      res = new LetE(false, false, List.of(allFloated.get(i)), res);
    }
    return res;
  }

  /** W28F: local free-variable keys of a float candidate bind RHS. */
  private static Set<String> floatFreeKeys(Bind b) {
    Set<String> out = new HashSet<>();
    if (b.rhs() instanceof ConRhs cr) {
      collectUnboundArgKeys(cr.args(), new HashSet<>(), out);
    } else if (b.rhs() instanceof Closure c) {
      collectUnboundLocalKeys(c.body(), argKeySet(c.args()), out);
    }
    return out;
  }

  /** W28F: true when a bind RHS is provably total (float-safe). */
  private static boolean isFloatableRhs(Bind b) {
    if (b.rhs() instanceof ConRhs) {
      return true;
    }
    if (b.rhs() instanceof Closure c) {
      if ("jumped-to".equals(c.update()) || "single-entry".equals(c.update())
          || !c.args().isEmpty()) {
        return false;
      }
      Expr body = c.body();
      while (body instanceof TickE t) {
        body = t.body();
      }
      if (body instanceof ConE) {
        return true;
      }
      if (body instanceof App app) {
        return isTotalFloatableApp(app);
      }
    }
    return false;
  }

  /** W28F: total Integer workers safe to share across applications. */
  private static boolean isTotalFloatableApp(App app) {
    Ident f = app.fun();
    String m = f.module();
    String n = f.name();
    if ("GHC.Internal.Bignum.Integer".equals(m)
        && ("integerAdd".equals(n) || "integerSub".equals(n)
            || "integerMul".equals(n) || "integerNegate".equals(n))) {
      return true;
    }
    if ("GHC.Internal.Real".equals(m)
        && ("$w$spowImpl1".equals(n) || "$w$spowImpl".equals(n))) {
      if (app.args() == null || app.args().size() != 2) {
        return false;
      }
      Arg exp = app.args().get(1);
      if (exp instanceof LitArg lit && lit.lit() != null
          && "number".equals(lit.lit().kind())) {
        try {
          return Long.parseLong(lit.lit().value()) >= 0L;
        } catch (NumberFormatException e) {
          return false;
        }
      }
    }
    return false;
  }

  /** True when {@code key} occurs free in {@code e} (scope-aware). */
  static boolean occursFree(Expr e, String key, Set<String> bound) {
    if (e instanceof App a) {
      if (!bound.contains(a.fun().key()) && a.fun().key().equals(key)) {
        return true;
      }
      for (Arg arg : a.args()) {
        if (arg instanceof VarArg v && !bound.contains(v.id().key())
            && v.id().key().equals(key)) {
          return true;
        }
      }
      return false;
    }
    if (e instanceof ConE c) {
      return argsFree(c.args(), key, bound);
    }
    if (e instanceof OpE o) {
      return argsFree(o.args(), key, bound);
    }
    if (e instanceof CaseE c) {
      if (occursFree(c.scrut(), key, bound)) {
        return true;
      }
      Set<String> inner = new HashSet<>(bound);
      inner.add(c.binder().id().key());
      for (Alt a : c.alts()) {
        Set<String> alt = new HashSet<>(inner);
        for (Binder b : a.binders()) {
          alt.add(b.id().key());
        }
        if (occursFree(a.rhs(), key, alt)) {
          return true;
        }
      }
      return false;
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
            if (!inner.contains(f.key()) && f.key().equals(key)) {
              return true;
            }
          }
          if (occursFree(c.body(), key, inner)) {
            return true;
          }
        } else if (b.rhs() instanceof ConRhs cr) {
          if (argsFree(cr.args(), key, rhsScope)) {
            return true;
          }
        }
      }
      Set<String> body = new HashSet<>(bound);
      for (Bind b : l.binds()) {
        body.add(b.binder().id().key());
      }
      return occursFree(l.body(), key, body);
    }
    if (e instanceof TickE t) {
      return occursFree(t.body(), key, bound);
    }
    return false;
  }

  private static boolean argsFree(List<Arg> args, String key, Set<String> bound) {
    for (Arg arg : args) {
      if (arg instanceof VarArg v && !bound.contains(v.id().key())
          && v.id().key().equals(key)) {
        return true;
      }
    }
    return false;
  }
}
