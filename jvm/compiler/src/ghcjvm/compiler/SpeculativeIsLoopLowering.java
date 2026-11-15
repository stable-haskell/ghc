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
import java.util.ArrayDeque;
import java.util.ArrayList;
import java.util.Deque;
import java.util.LinkedHashSet;
import java.util.List;
import java.util.Map;
import java.util.Set;

/**
 * W21-5: speculative unboxed {@code IS} loop lowering (wires
 * {@link Codegen#isSpeculativeIsLoopOp}).
 *
 * <p>Strict {@code IS}-closed {@code Integer} tail loops of the
 * {@code tail-sum:integer-tail} shape:
 *
 * <pre>
 *   go !acc i | i > n = acc
 *             | otherwise = go (acc + (fromIntegral i `xor` s)) (i + 1)
 * </pre>
 *
 * <p>lower to an unboxed {@code long} register loop. The accumulator, index,
 * and xor-mask provably stay in machine registers across the backedge; each
 * checked update ({@code add}/{@code sub}/{@code mul}) carries an exact
 * overflow test with deopt to the kept boxed loop, and bitwise updates
 * ({@code xor}/{@code and}/{@code or}) never overflow. The boxed original is
 * kept verbatim as the slow loop, so overflow, non-{@code IS} masks, and
 * non-{@code IS} accumulators observe bit-identical behavior with zero fast
 * path effect on them.
 *
 * <p>Soundness gates (every one fail-closed):
 *
 * <ul>
 *   <li>The loop is a single self-recursive no-escape {@code let} closure
 *       with exactly two formals: a {@code LIFTED Integer} accumulator and
 *       an unboxed ({@code INT}/{@code WORD}) index. No other recursion.
 *   <li>The body forces the accumulator first through an explicit
 *       {@code seq}-style {@code case} (the {@code !acc} bang), so entry
 *       unboxing never changes strictness: the legacy loop forces the
 *       accumulator at the same point.
 *   <li>The exit test is preserved verbatim (same primop, same bound); only
 *       the index variable is renamed to the unboxed loop's binder.
 *   <li>Every update operator validates through
 *       {@link Codegen#isSpeculativeIsLoopOp} <em>and</em> belongs to the
 *       total no-fail set ({@code integerAdd}, {@code integerSub},
 *       {@code integerMul}, {@code integerXor}, {@code integerAnd},
 *       {@code integerOr}) in the {@code GHC.Internal.Bignum.Integer}
 *       module. Partial operators ({@code integerMod}, {@code integerRem},
 *       {@code integerDiv}, ...) refuse: their zero-divisor error must raise
 *       through the legacy path.
 *   <li>The inner operand is exactly {@code OP(fromInt#(i), s)} with an
 *       unboxed index use (proving the worker accepts {@code Int#}, which is
 *       also the worker reused for exit boxing) and never mentions the
 *       accumulator.
 *   <li>The xor-mask {@code s} is forced lazily: the peeled entry test runs
 *       first, so an immediately-exiting loop never forces {@code s}, exactly
 *       like the legacy loop. Forcing order on the continuing path is
 *       {@code acc}, index (via the test), then {@code s}, matching the
 *       legacy first-iteration order.
 *   <li>The unboxed region contains only total machine primops
 *       ({@code +#}, {@code -#}, {@code *#}, {@code xorInt#}, ...,
 *       {@code <#}); no allocation, no forcing, no calls. Yields, fuel
 *       polls, and register spills on the backedge are emitted by the
 *       backend exactly as for any unboxed loop (same protocol as the
 *       {@code ComprehensionSumLowering} fused loop).
 * </ul>
 *
 * <p>Total and never throws: any refusal or internal inconsistency returns
 * the input unchanged.
 */
public final class SpeculativeIsLoopLowering {
  private SpeculativeIsLoopLowering() {}

  /**
   * Master switch, on by default:
   * {@code -Dghcjvm.speculativeIsLoop=false} keeps the boxed loop. Read
   * dynamically on every hook so harnesses can A/B both modes in one JVM.
   */
  public static boolean isEnabled() {
    return Boolean.parseBoolean(
        System.getProperty("ghcjvm.speculativeIsLoop", "true"));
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
   * Atomically take and clear the most recent refusal reason (empty when the
   * last hook call fused). Lets tests pin exact fail-closed reasons.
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

  // ---------------------------------------------------------- entry point

  private static final String INTEGER_MODULE = "GHC.Internal.Bignum.Integer";

  /** Total no-fail outer update workers (overflow-checked or bitwise). */
  private static final Set<String> OUTER_OPS =
      Set.of("integerAdd", "integerSub", "integerMul",
          "integerXor", "integerAnd", "integerOr");

  /** Total no-fail inner mask workers. */
  private static final Set<String> INNER_OPS =
      Set.of("integerXor", "integerAnd", "integerOr");

  /** Unboxed primop implementing an outer update worker. */
  private static String outerPrim(String worker) {
    return switch (worker) {
      case "integerAdd" -> "+#";
      case "integerSub" -> "-#";
      case "integerMul" -> "*#";
      case "integerXor" -> "xorInt#";
      case "integerAnd" -> "andInt#";
      case "integerOr" -> "orInt#";
      default -> null;
    };
  }

  /** Unboxed primop implementing an inner mask worker. */
  private static String innerPrim(String worker) {
    return switch (worker) {
      case "integerXor" -> "xorInt#";
      case "integerAnd" -> "andInt#";
      case "integerOr" -> "orInt#";
      default -> null;
    };
  }

  private static boolean isIntegerWorker(Ident fun) {
    return fun != null
        && INTEGER_MODULE.equals(fun.module())
        && Codegen.isSpeculativeIsLoopOp(fun.name());
  }

  private static LetE fuse(LetE let, Map<String, Constructor> ctors, Set<String> avoid) {
    if (!let.noEscape() || !let.rec() || let.binds().size() != 1) {
      throw refuse("not a single-binding no-escape recursive group");
    }
    Bind b = let.binds().get(0);
    if (!(b.rhs() instanceof Closure go)) {
      throw refuse("loop member is not a closure");
    }
    if (go.args().size() != 2) {
      throw refuse("loop does not take exactly two arguments");
    }
    Binder accB = go.args().get(0);
    Binder idxB = go.args().get(1);
    if (!isSingleLifted(accB)) {
      throw refuse("accumulator is not a single lifted argument");
    }
    if (!isSingleUnboxedInt(idxB)) {
      throw refuse("index is not a single unboxed int argument");
    }
    String goKey = b.binder().id().key();
    // The call site applies the loop directly (e.g. `go 0 1`).
    Expr callSite = stripTick(let.body());
    if (!(callSite instanceof App call) || !call.fun().key().equals(goKey)
        || call.args().size() != 2) {
      throw refuse("let body is not a direct two-argument loop call");
    }
    Match m = matchBody(goKey, go, stripTick(go.body()));
    Constructor isCon = findIsConstructor(ctors);
    Set<String> taken = new LinkedHashSet<>(avoid);
    collectKeys(let, taken);
    return rebuild(let, b, go, m, isCon, taken);
  }

  private static boolean isSingleLifted(Binder binder) {
    return binder.reps() != null
        && binder.reps().size() == 1
        && Rep.LIFTED.equals(binder.reps().get(0));
  }

  private static boolean isSingleUnboxedInt(Binder binder) {
    if (binder.reps() == null || binder.reps().size() != 1) {
      return false;
    }
    Rep r = binder.reps().get(0);
    return !r.isRef() && !r.isVoid()
        && (r.kind() == Rep.Kind.INT || r.kind() == Rep.Kind.WORD);
  }

  // ------------------------------------------------------ shape matching

  private record Match(
      CaseE seqCase, Alt seqAlt, Expr loop,
      CaseE exitCase, Alt recAlt, Alt exitAlt, boolean recFirst,
      App recCall, App accUpdate, OpE idxUpdate,
      String updName, Ident updFun,
      String innerName, Ident innerFun, Ident fromFun, String maskKey, Ident maskId,
      String boxUpdate, String boxCcs) {}

  private static Match matchBody(String goKey, Closure go, Expr body) {
    // The bang on the accumulator surfaces as an explicit seq-style case
    // forcing it before the exit test: `case acc of _ -> ...`.
    if (!(body instanceof CaseE seq)) {
      throw refuse("loop body is not a forcing case on the accumulator");
    }
    if (!(seq.scrut() instanceof App force)
        || !force.fun().key().equals(go.args().get(0).id().key())
        || !force.args().isEmpty()) {
      throw refuse("loop body does not scrutinize the accumulator");
    }
    if (seq.alts() == null || seq.alts().size() != 1
        || !"default".equals(seq.alts().get(0).c())) {
      throw refuse("accumulator forcing case needs exactly a default arm");
    }
    Alt seqAlt = seq.alts().get(0);
    deadBinder(seq.binder(), body);
    Expr loop = stripTick(seqAlt.rhs());
    if (!(loop instanceof CaseE exit)) {
      throw refuse("loop core is not an exit-test case");
    }
    if (exit.alts() == null || exit.alts().size() != 2) {
      throw refuse("exit test needs exactly two alternatives");
    }
    Alt recAlt = null;
    Alt exitAlt = null;
    boolean recFirst = false;
    for (int i = 0; i < 2; i++) {
      Alt a = exit.alts().get(i);
      if (mentionsFun(a.rhs(), goKey)) {
        if (recAlt != null) {
          throw refuse("two recursive exit-test arms");
        }
        recAlt = a;
        recFirst = i == 0;
      } else {
        if (exitAlt != null) {
          throw refuse("two non-recursive exit-test arms");
        }
        exitAlt = a;
      }
    }
    if (recAlt == null || exitAlt == null) {
      throw refuse("exit test needs one recursive and one exit arm");
    }
    // The exit arm returns the accumulator untouched.
    Expr exitRhs = stripTick(exitAlt.rhs());
    if (!(exitRhs instanceof App ret)
        || !ret.fun().key().equals(go.args().get(0).id().key())
        || !ret.args().isEmpty()) {
      throw refuse("exit arm does not return the accumulator");
    }
    // Call arguments are atomic (ANF): the updates sit in single-use
    // lets above the terminal tail call. Resolve them through the spine.
    ResolvedTail tail = resolveTail(recAlt.rhs(), goKey);
    String accKey = go.args().get(0).id().key();
    String idxKey = go.args().get(1).id().key();
    if (!(tail.arg0() instanceof VarArg accTmp) || !(tail.arg1() instanceof VarArg idxTmp)) {
      throw refuse("recursive call arguments are not variables");
    }
    Expr accExpr = closureBody(tail.binds().get(accTmp.id().key()));
    Expr idxExpr = closureBody(tail.binds().get(idxTmp.id().key()));
    if (!(accExpr instanceof App accUpdate) || !(idxExpr instanceof OpE idxUpdate)) {
      throw refuse("recursive call updates have unexpected shapes");
    }
    return matchUpdate(goKey, accKey, idxKey, seq, seqAlt, loop, exit,
        recAlt, exitAlt, recFirst, tail.call(), tail.binds(), accUpdate, idxUpdate);
  }

  /** One let-spine unwrapped to its terminal call plus bound right-hand sides. */
  private record ResolvedTail(App call, Arg arg0, Arg arg1, Map<String, Rhs> binds) {}

  private static ResolvedTail resolveTail(Expr arm, String goKey) {
    java.util.LinkedHashMap<String, Rhs> binds = new java.util.LinkedHashMap<>();
    Expr cur = stripTick(arm);
    for (int depth = 0; depth < 64; depth++) {
      if (cur instanceof LetE l) {
        for (Bind lb : l.binds()) {
          binds.put(lb.binder().id().key(), lb.rhs());
        }
        cur = stripTick(l.body());
        continue;
      }
      if (cur instanceof App rec && rec.fun().key().equals(goKey)
          && rec.args().size() == 2) {
        return new ResolvedTail(rec, rec.args().get(0), rec.args().get(1), binds);
      }
      throw refuse("recursive arm is not a two-argument tail call");
    }
    throw refuse("recursive arm let-spine too deep");
  }

  private static Match matchUpdate(String goKey, String accKey, String idxKey,
      CaseE seqCase, Alt seqAlt, Expr loop, CaseE exitCase,
      Alt recAlt, Alt exitAlt, boolean recFirst,
      App rec, Map<String, Rhs> binds, App accUpdateRaw, OpE idxUpdateRaw) {
    App accUpdate = accUpdateRaw;
    // The box thunk inherits the update strategy of the matched update
    // thunk (single-entry vs reentrant), preserving blackholing behavior.
    String boxUpdate = "reentrant";
    String boxCcs = "none";
    Rhs updRhs = binds.get(((VarArg) rec.args().get(0)).id().key());
    if (updRhs instanceof Closure updCl) {
      boxUpdate = updCl.update();
      boxCcs = updCl.ccs();
    }
    if (accUpdate.args() == null || accUpdate.args().size() != 2
        || !(accUpdate.args().get(0) instanceof VarArg accUse)
        || !accUse.id().key().equals(accKey)) {
      throw refuse("accumulator update does not thread the accumulator");
    }
    Ident updFun = accUpdate.fun();
    if (!isIntegerWorker(updFun) || !OUTER_OPS.contains(updFun.name())) {
      throw refuse("accumulator update is not a total IS operator: "
          + (updFun == null ? "null" : updFun.name()));
    }
    OpE idxUpdate = idxUpdateRaw;
    if (!"primop".equals(idxUpdate.op().k()) || !"+#".equals(idxUpdate.op().name())
        || idxUpdate.args() == null || idxUpdate.args().size() != 2
        || !isIdxStep(idxUpdate.args().get(0), idxUpdate.args().get(1), idxKey)) {
      throw refuse("index update is not an unboxed successor step");
    }
    // The inner operand and the index conversion are let-bound atoms.
    if (!(accUpdate.args().get(1) instanceof VarArg xTmp)) {
      throw refuse("accumulator update has no inner operand");
    }
    Expr xExpr = closureBody(binds.get(xTmp.id().key()));
    if (!(xExpr instanceof App inner)) {
      throw refuse("inner operand has an unexpected shape");
    }
    if (inner.args() == null || inner.args().size() != 2
        || !(inner.args().get(1) instanceof VarArg mask)) {
      throw refuse("inner operand has an unexpected shape");
    }
    Ident innerFun = inner.fun();
    if (!isIntegerWorker(innerFun) || !INNER_OPS.contains(innerFun.name())) {
      throw refuse("inner operand is not a total IS mask operator: "
          + (innerFun == null ? "null" : innerFun.name()));
    }
    if (!(inner.args().get(0) instanceof VarArg fTmp)) {
      throw refuse("inner operand does not convert the index");
    }
    Expr fExpr = closureBody(binds.get(fTmp.id().key()));
    if (!(fExpr instanceof App from)) {
      throw refuse("index conversion has an unexpected shape");
    }
    if (!("integerFromInt".equals(from.fun().name())
            || "integerFromInt#".equals(from.fun().name()))
        || !INTEGER_MODULE.equals(from.fun().module())
        || from.args() == null || from.args().size() != 1
        || !(from.args().get(0) instanceof VarArg idxUse)
        || !idxUse.id().key().equals(idxKey)) {
      throw refuse("index conversion does not wrap the loop index");
    }
    String maskKey = mask.id().key();
    if (maskKey.equals(accKey) || maskKey.equals(idxKey)) {
      throw refuse("mask aliases a loop variable");
    }
    if (mentionsFun(inner, goKey)) {
      throw refuse("inner operand mentions the loop");
    }
    return new Match(seqCase, seqAlt, loop, exitCase, recAlt, exitAlt, recFirst,
        rec, accUpdate, idxUpdate, updFun.name(), updFun,
        innerFun.name(), innerFun, from.fun(), maskKey, mask.id(), boxUpdate, boxCcs);
  }

  private static boolean isIdxStep(Arg a, Arg b, String idxKey) {
    return (a instanceof VarArg va && va.id().key().equals(idxKey) && b instanceof LitArg)
        || (b instanceof VarArg vb && vb.id().key().equals(idxKey) && a instanceof LitArg);
  }

  // ------------------------------------------------------------ rebuild

  private static LetE rebuild(LetE let, Bind b, Closure go, Match m,
      Constructor isCon, Set<String> taken) {
    String goKey = b.binder().id().key();
    String accKey = go.args().get(0).id().key();
    String idxKey = go.args().get(1).id().key();
    Rep idxRep = go.args().get(1).reps().get(0);
    Rep isRep = isCon.fieldReps().get(0);

    Ident goSlowId = freshIdent(freshName("goSlow", taken), taken);
    Ident goWId = freshIdent(freshName("goW", taken), taken);
    Binder accH = new Binder(freshIdent(freshName("accW", taken), taken),
        List.of(isRep), false);
    Binder idxH = new Binder(freshIdent(freshName("iW", taken), taken),
        List.of(idxRep), false);
    Binder mskH = new Binder(freshIdent(freshName("sW", taken), taken),
        List.of(isRep), false);

    // The slow loop: the original closure verbatim, self-references renamed.
    Closure goSlow = new Closure(go.update(), go.ccs(), go.free(), go.args(),
        substFun(go.body(), goKey, goSlowId), go.typeReps(), go.deadEnd());

    // Slow call: box the unboxed accumulator through the same fromInt
    // worker the fast path consumed (proven Int#-accepting by the match),
    // threading the unboxed index straight through. The box is let-bound:
    // call arguments are atomic, and right-hand sides are closures.
    Binder boxB = new Binder(freshIdent(freshName("boxW", taken), taken),
        List.of(go.args().get(0).reps().get(0)), false);
    Expr slowCall = new LetE(false, false,
        List.of(new Bind(boxB,
            new Closure(m.boxUpdate(), m.boxCcs(), List.of(), List.of(),
                new App(m.fromFun(), List.of(new VarArg(accH.id()))),
                List.of(go.args().get(0).reps().get(0)), false))),
        new App(goSlowId, List.of(new VarArg(boxB.id()), new VarArg(idxH.id()))));

    // Unboxed loop body.
    Expr testW = substVar(m.exitCase().scrut(), idxKey, idxH.id());
    Expr exitBox = new App(m.fromFun(), List.of(new VarArg(accH.id())));
    Expr fastStep = buildStep(m, goWId, accH, idxH, mskH, slowCall, taken);
    Alt recAltW = new Alt(m.recAlt().c(), m.recAlt().con(), m.recAlt().lit(),
        m.recAlt().binders(), fastStep);
    Alt exitAltW = new Alt(m.exitAlt().c(), m.exitAlt().con(), m.exitAlt().lit(),
        m.exitAlt().binders(), exitBox);
    List<Alt> wAlts = m.recFirst() ? List.of(recAltW, exitAltW) : List.of(exitAltW, recAltW);
    Expr goWBody = new CaseE(testW, m.exitCase().binder(), m.exitCase().altType(), wAlts);

    List<Ident> goWFree = new ArrayList<>();
    for (Ident v : go.free()) {
      if (!v.key().equals(m.maskKey())) {
        goWFree.add(v);
      }
    }
    Closure goW = new Closure(go.update(), go.ccs(), List.copyOf(goWFree),
        List.of(accH, idxH, mskH), goWBody, go.typeReps(), go.deadEnd());

    // Entry dispatch on the original loop: force the accumulator (the
    // explicit seq the match proved), replay the exit test, and only then
    // force the mask and unbox into the register loop. An immediately
    // exiting loop never touches the mask, exactly like the legacy loop.
    // Fresh case binders flow into goW by position (distinct binding sites).
    Binder accUb = new Binder(freshIdent(freshName("accU", taken), taken),
        List.of(isRep), false);
    Binder mskUb = new Binder(freshIdent(freshName("sU", taken), taken),
        List.of(isRep), false);
    Expr callW = new App(goWId,
        List.of(new VarArg(accUb.id()), new VarArg(go.args().get(1).id()), new VarArg(mskUb.id())));
    Expr entry = buildEntry(m, go, goSlowId, accUb, mskUb, isCon, callW, taken);
    Closure goNew = new Closure(go.update(), go.ccs(), go.free(), go.args(),
        new CaseE(m.seqCase().scrut(), m.seqCase().binder(), m.seqCase().altType(),
            List.of(new Alt(m.seqAlt().c(), m.seqAlt().con(), m.seqAlt().lit(),
                m.seqAlt().binders(), entry))),
        go.typeReps(), go.deadEnd());

    Bind slowBind = new Bind(new Binder(goSlowId, b.binder().reps(), false), goSlow);
    Bind wBind = new Bind(new Binder(goWId, b.binder().reps(), false), goW);
    Bind goBind = new Bind(b.binder(), goNew);
    return new LetE(let.noEscape(), true, List.of(slowBind, wBind, goBind), let.body());
  }

  /**
   * Entry dispatch: replay the exit test first (an immediately exiting loop
   * never touches the mask), then force the mask and unbox the accumulator.
   * The exit arm is verbatim; the continuing arm unboxes into the register
   * loop, deopting to the slow loop on non-{@code IS} values.
   */
  private static Expr buildEntry(Match m, Closure go, Ident goSlowId,
      Binder accUb, Binder mskUb, Constructor isCon, Expr callW, Set<String> taken) {
    Expr slowDirect = new App(goSlowId,
        List.of(new VarArg(go.args().get(0).id()), new VarArg(go.args().get(1).id())));
    AltType isType = new AltType("alg", 0, isCon.tycon(), null);
    Binder accDead = new Binder(freshIdent(freshName("accE", taken), taken),
        List.of(go.args().get(0).reps().get(0)), false);
    Binder mskDead = new Binder(freshIdent(freshName("sE", taken), taken),
        List.of(go.args().get(0).reps().get(0)), false);
    CaseE unboxAcc = new CaseE(new App(go.args().get(0).id(), List.of()),
        accDead, m.seqCase().altType(),
        List.of(
            new Alt("data", isCon.id(), null, List.of(accUb), callW),
            new Alt("default", null, null, List.of(), slowDirect)));
    CaseE forceMask = new CaseE(new App(m.maskId(), List.of()),
        mskDead, isType,
        List.of(
            new Alt("data", isCon.id(), null, List.of(mskUb), unboxAcc),
            new Alt("default", null, null, List.of(), slowDirect)));
    Alt recArmW = new Alt(m.recAlt().c(), m.recAlt().con(), m.recAlt().lit(),
        m.recAlt().binders(), forceMask);
    Alt exitArmW = new Alt(m.exitAlt().c(), m.exitAlt().con(), m.exitAlt().lit(),
        m.exitAlt().binders(), stripTick(m.exitAlt().rhs()));
    List<Alt> alts = m.recFirst() ? List.of(recArmW, exitArmW) : List.of(exitArmW, recArmW);
    return new CaseE(m.exitCase().scrut(), m.exitCase().binder(),
        m.exitCase().altType(), alts);
  }

  // ------------------------------------------------------------ fast step

  private static Op primop(String name) {
    return new Op("primop", name, null, null, null, null, null);
  }

  private static Lit intLit(long v) {
    return new Lit("number", "int", Long.toString(v), null, null, null, null, null);
  }

  /** Fresh unboxed-int binder for an intermediate primop result. */
  private static Binder tmpBinder(Set<String> taken, String base, Rep rep) {
    return new Binder(freshIdent(freshName(base, taken), taken), List.of(rep), false);
  }

  private static CaseE primCase(OpE scrut, Binder binder, Expr rhs) {
    return new CaseE(scrut, binder, new AltType("prim", 0, null, Rep.INT),
        List.of(new Alt("default", null, null, List.of(), rhs)));
  }

  /**
   * The checked register update. Bitwise updates never overflow; {@code add}
   * and {@code sub} carry the exact sign-bit test
   * ({@code ((a^r)&(b^r)) < 0} and {@code ((a^b)&(a^r)) < 0}, mirroring the
   * per-op IS speculation predicates); {@code mul} carries {@code
   * mulIntMayOflo#} (zero ⟺ certain no-overflow). Overflow deopts to the
   * slow loop with the current state boxed.
   */
  private static Expr buildStep(Match m, Ident goWId, Binder accH, Binder idxH,
      Binder mskH, Expr slowCall, Set<String> taken) {
    String inner = innerPrim(m.innerName());
    // Intermediate binders draw from the enclosing rewrite's taken set, so
    // they can never shadow a free variable in scope.
    Binder xH = tmpBinder(taken, "xW", accH.reps().get(0));
    Binder rH = tmpBinder(taken, "rW", accH.reps().get(0));
    OpE innerOp = new OpE(primop(inner),
        List.of(new VarArg(idxH.id()), new VarArg(mskH.id())),
        List.of(Rep.INT), null);
    Expr innerCase = primCase(innerOp, xH, buildChecked(m, goWId, accH, idxH, mskH,
        xH, rH, slowCall, taken));
    return innerCase;
  }

  private static Expr buildChecked(Match m, Ident goWId, Binder accH, Binder idxH,
      Binder mskH, Binder xH, Binder rH, Expr slowCall, Set<String> taken) {
    String outer = m.updName();
    Rep rep = accH.reps().get(0);
    String outerOp = outerPrim(outer);
    OpE update = new OpE(primop(outerOp),
        List.of(new VarArg(accH.id()), new VarArg(xH.id())),
        List.of(Rep.INT), null);
    // The stepped index is itself a primop application: let-bind it, since
    // call arguments are atomic.
    Binder idx2 = tmpBinder(taken, "i2W", idxH.reps().get(0));
    Expr recCall = new LetE(false, false,
        List.of(new Bind(idx2,
            new Closure("reentrant", "none", List.of(), List.of(),
                substVar(m.idxUpdate(), idxKeyOf(idxH, m), idxH.id()),
                List.of(idxH.reps().get(0)), false))),
        new App(goWId, List.of(new VarArg(rH.id()),
            new VarArg(idx2.id()), new VarArg(mskH.id()))));
    return switch (outer) {
      case "integerXor", "integerAnd", "integerOr" ->
        primCase(update, rH, recCall);
      case "integerAdd", "integerSub" -> {
        boolean isAdd = outer.equals("integerAdd");
        Binder t1 = tmpBinder(taken, "t1W", rep);
        Binder t2 = tmpBinder(taken, "t2W", rep);
        Binder t = tmpBinder(taken, "tW", rep);
        // t1 = acc ^ r; t2 = (add ? x : acc) ^ r; t = t1 & t2.
        // ADD overflows iff ((a^r)&(x^r)) < 0; SUB iff ((a^x)&(a^r)) < 0.
        OpE xor1 = new OpE(primop("xorInt#"),
            List.of(new VarArg(accH.id()),
                new VarArg(isAdd ? rH.id() : xH.id())),
            List.of(Rep.INT), null);
        OpE xor2 = new OpE(primop("xorInt#"),
            List.of(new VarArg(isAdd ? xH.id() : accH.id()), new VarArg(rH.id())),
            List.of(Rep.INT), null);
        OpE and = new OpE(primop("andInt#"),
            List.of(new VarArg(t1.id()), new VarArg(t2.id())),
            List.of(Rep.INT), null);
        OpE isNeg = new OpE(primop("<#"),
            List.of(new VarArg(t.id()), new LitArg(intLit(0))),
            List.of(Rep.INT), null);
        CaseE overflow = new CaseE(isNeg, tmpBinder(taken, "cW", rep),
            new AltType("prim", 0, null, Rep.INT),
            List.of(
                new Alt("lit", null, intLit(1), List.of(), slowCall),
                new Alt("default", null, null, List.of(), recCall)));
        yield primCase(update, rH,
            primCase(xor1, t1, primCase(xor2, t2, primCase(and, t, overflow))));
      }
      case "integerMul" -> {
        OpE mayOvf = new OpE(primop("mulIntMayOflo#"),
            List.of(new VarArg(accH.id()), new VarArg(xH.id())),
            List.of(Rep.INT), null);
        CaseE check = new CaseE(mayOvf, tmpBinder(taken, "cW", rep),
            new AltType("prim", 0, null, Rep.INT),
            List.of(
                new Alt("lit", null, intLit(0), List.of(), recCall),
                new Alt("default", null, null, List.of(), slowCall)));
        yield primCase(update, rH, check);
      }
      default -> throw refuse("unsupported outer operator " + outer);
    };
  }

  private static String idxKeyOf(Binder idxH, Match m) {
    // The original index key is recovered from the matched update: the
    // VarArg operand of the successor step.
    for (Arg a : m.idxUpdate().args()) {
      if (a instanceof VarArg v) {
        return v.id().key();
      }
    }
    throw refuse("index update has no variable operand");
  }

  // ------------------------------------------------------------ walkers

  private static Expr stripTick(Expr e) {
    while (e instanceof TickE t) {
      e = t.body();
    }
    return e;
  }

  /** The tick-stripped body of a closure right-hand side, else null. */
  private static Expr closureBody(Rhs r) {
    if (r instanceof Closure c) {
      return stripTick(c.body());
    }
    return null;
  }

  private static String freshName(String base, Set<String> taken) {
    if (!taken.contains(base)) {
      return base;
    }
    for (int i = 0; i < 1000; i++) {
      String cand = base + "$v" + i;
      if (!taken.contains(cand)) {
        return cand;
      }
    }
    throw refuse("fresh-name exhaustion for " + base);
  }

  private static Ident freshIdent(String name, Set<String> taken) {
    taken.add(name);
    return new Ident(name, "", null, null, "", name, "", -1);
  }

  /** Every binder key in a let group (binders, formals, free vars). */
  private static void collectKeys(LetE let, Set<String> out) {
    for (Bind b : let.binds()) {
      out.add(b.binder().id().key());
    }
    for (Bind b : let.binds()) {
      if (b.rhs() instanceof Closure cl) {
        for (Ident v : cl.free()) {
          out.add(v.key());
        }
        for (Binder a : cl.args()) {
          out.add(a.id().key());
        }
        collectKeys(cl.body(), out);
      }
    }
    collectKeys(let.body(), out);
  }

  private static void collectKeys(Expr e, Set<String> out) {
    Deque<Expr> work = new ArrayDeque<>();
    work.push(e);
    while (!work.isEmpty()) {
      Expr x = work.pop();
      if (x instanceof App a) {
        for (Arg arg : a.args()) {
          if (arg instanceof VarArg v) {
            out.add(v.id().key());
          }
        }
      } else if (x instanceof ConE c) {
        for (Arg arg : c.args()) {
          if (arg instanceof VarArg v) {
            out.add(v.id().key());
          }
        }
      } else if (x instanceof OpE o) {
        for (Arg arg : o.args()) {
          if (arg instanceof VarArg v) {
            out.add(v.id().key());
          }
        }
      } else if (x instanceof CaseE c) {
        if (c.scrut() instanceof App s) {
          for (Arg arg : s.args()) {
            if (arg instanceof VarArg v) {
              out.add(v.id().key());
            }
          }
        } else if (c.scrut() != null) {
          work.push(c.scrut());
        }
        if (c.binder() != null) {
          out.add(c.binder().id().key());
        }
        for (Alt a : c.alts()) {
          if (a.binders() != null) {
            for (Binder bd : a.binders()) {
              out.add(bd.id().key());
            }
          }
          work.push(a.rhs());
        }
      } else if (x instanceof LetE l) {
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
          }
        }
        work.push(l.body());
      } else if (x instanceof TickE t) {
        work.push(t.body());
      }
    }
  }

  /** True when a subtree applies the named function. */
  private static boolean mentionsFun(Expr e, String key) {
    Deque<Expr> work = new ArrayDeque<>();
    if (e != null) {
      work.push(e);
    }
    while (!work.isEmpty()) {
      Expr x = work.pop();
      if (x instanceof App a) {
        if (a.fun().key().equals(key)) {
          return true;
        }
        for (Arg arg : a.args()) {
          if (arg instanceof VarArg v && v.id().key().equals(key)) {
            return true;
          }
        }
      } else if (x instanceof CaseE c) {
        work.push(c.scrut());
        for (Alt a : c.alts()) {
          work.push(a.rhs());
        }
      } else if (x instanceof LetE l) {
        for (Bind b : l.binds()) {
          if (b.rhs() instanceof Closure cl) {
            work.push(cl.body());
          }
        }
        work.push(l.body());
      } else if (x instanceof TickE t) {
        work.push(t.body());
      }
    }
    return false;
  }

  /** True when a case binder is never referenced (dead seq binder). */
  private static void deadBinder(Binder binder, Expr body) {
    if (binder == null) {
      return;
    }
    if (countVarUses(body, binder.id().key()) != 0
        || countFunUses(body, binder.id().key()) != 0) {
      throw refuse("live case binder");
    }
  }

  private static int countVarUses(Expr e, String key) {
    int n = 0;
    Deque<Expr> work = new ArrayDeque<>();
    if (e != null) {
      work.push(e);
    }
    while (!work.isEmpty()) {
      Expr x = work.pop();
      if (x instanceof App a) {
        for (Arg arg : a.args()) {
          if (arg instanceof VarArg v && v.id().key().equals(key)) {
            n++;
          }
        }
      } else if (x instanceof ConE c) {
        for (Arg arg : c.args()) {
          if (arg instanceof VarArg v && v.id().key().equals(key)) {
            n++;
          }
        }
      } else if (x instanceof OpE o) {
        for (Arg arg : o.args()) {
          if (arg instanceof VarArg v && v.id().key().equals(key)) {
            n++;
          }
        }
      } else if (x instanceof CaseE c) {
        work.push(c.scrut());
        for (Alt a : c.alts()) {
          work.push(a.rhs());
        }
      } else if (x instanceof LetE l) {
        for (Bind b : l.binds()) {
          if (b.rhs() instanceof Closure cl) {
            work.push(cl.body());
          }
        }
        work.push(l.body());
      } else if (x instanceof TickE t) {
        work.push(t.body());
      }
    }
    return n;
  }

  private static int countFunUses(Expr e, String key) {
    int n = 0;
    Deque<Expr> work = new ArrayDeque<>();
    if (e != null) {
      work.push(e);
    }
    while (!work.isEmpty()) {
      Expr x = work.pop();
      if (x instanceof App a) {
        if (a.fun().key().equals(key)) {
          n++;
        }
      } else if (x instanceof CaseE c) {
        work.push(c.scrut());
        for (Alt a : c.alts()) {
          work.push(a.rhs());
        }
      } else if (x instanceof LetE l) {
        for (Bind b : l.binds()) {
          if (b.rhs() instanceof Closure cl) {
            work.push(cl.body());
          }
        }
        work.push(l.body());
      } else if (x instanceof TickE t) {
        work.push(t.body());
      }
    }
    return n;
  }

  // -------------------------------------------------------- substitution

  /** Rename variable uses (stops at shadowing binders). */
  private static Expr substVar(Expr e, String fromKey, Ident to) {
    return subst(e, fromKey, to, null, Set.of());
  }

  /** Rename self-recursive applications (stops at shadowing binders). */
  private static Expr substFun(Expr e, String fromKey, Ident to) {
    return subst(e, fromKey, null, to, Set.of());
  }

  private static Expr subst(Expr e, String fromKey, Ident toVar, Ident toFun,
      Set<String> shadowed) {
    if (e == null) {
      return null;
    }
    if (e instanceof App a) {
      Ident fun = a.fun();
      if (toFun != null && fun.key().equals(fromKey) && !shadowed.contains(fun.key())) {
        fun = toFun;
      }
      List<Arg> args = new ArrayList<>(a.args().size());
      for (Arg arg : a.args()) {
        if (arg instanceof VarArg v && toVar != null && v.id().key().equals(fromKey)
            && !shadowed.contains(fromKey)) {
          args.add(new VarArg(toVar));
        } else {
          args.add(arg);
        }
      }
      return new App(fun, List.copyOf(args));
    }
    if (e instanceof ConE c) {
      List<Arg> args = new ArrayList<>(c.args().size());
      for (Arg arg : c.args()) {
        if (arg instanceof VarArg v && toVar != null && v.id().key().equals(fromKey)
            && !shadowed.contains(fromKey)) {
          args.add(new VarArg(toVar));
        } else {
          args.add(arg);
        }
      }
      return new ConE(c.con(), List.copyOf(args), c.argReps());
    }
    if (e instanceof OpE o) {
      List<Arg> args = new ArrayList<>(o.args().size());
      for (Arg arg : o.args()) {
        if (arg instanceof VarArg v && toVar != null && v.id().key().equals(fromKey)
            && !shadowed.contains(fromKey)) {
          args.add(new VarArg(toVar));
        } else {
          args.add(arg);
        }
      }
      return new OpE(o.op(), List.copyOf(args), o.resultReps(), o.resultTycon());
    }
    if (e instanceof CaseE c) {
      Set<String> under = new LinkedHashSet<>(shadowed);
      if (c.binder() != null) {
        under.add(c.binder().id().key());
      }
      List<Alt> alts = new ArrayList<>(c.alts().size());
      for (Alt a : c.alts()) {
        Set<String> arm = new LinkedHashSet<>(under);
        if (a.binders() != null) {
          for (Binder bd : a.binders()) {
            arm.add(bd.id().key());
          }
        }
        alts.add(new Alt(a.c(), a.con(), a.lit(), a.binders(),
            subst(a.rhs(), fromKey, toVar, toFun, arm)));
      }
      return new CaseE(subst(c.scrut(), fromKey, toVar, toFun, shadowed),
          c.binder(), c.altType(), List.copyOf(alts));
    }
    if (e instanceof LetE l) {
      Set<String> under = new LinkedHashSet<>(shadowed);
      List<Bind> binds = new ArrayList<>(l.binds().size());
      for (Bind b : l.binds()) {
        under.add(b.binder().id().key());
      }
      for (Bind b : l.binds()) {
        Rhs rhs = b.rhs();
        if (rhs instanceof Closure cl) {
          Set<String> inner = new LinkedHashSet<>(under);
          for (Binder a : cl.args()) {
            inner.add(a.id().key());
          }
          rhs = new Closure(cl.update(), cl.ccs(), cl.free(), cl.args(),
              subst(cl.body(), fromKey, toVar, toFun, inner),
              cl.typeReps(), cl.deadEnd());
        }
        binds.add(new Bind(b.binder(), rhs));
      }
      return new LetE(l.noEscape(), l.rec(), List.copyOf(binds),
          subst(l.body(), fromKey, toVar, toFun, under));
    }
    if (e instanceof TickE t) {
      return new TickE(t.tick(), subst(t.body(), fromKey, toVar, toFun, shadowed));
    }
    return e;
  }

  /** The {@code IS} constructor: one unboxed payload under type {@code Integer}. */
  private static Constructor findIsConstructor(Map<String, Constructor> ctors) {
    Constructor found = null;
    for (Constructor c : ctors.values()) {
      if (c.tycon() == null || !"Integer".equals(c.tycon().name())) {
        continue;
      }
      if (c.fieldReps() == null || c.fieldReps().size() != 1) {
        continue;
      }
      Rep f = c.fieldReps().get(0);
      if (f == null || f.isRef() || f.isVoid()) {
        continue;
      }
      if (found != null) {
        throw refuse("ambiguous IS constructor");
      }
      found = c;
    }
    if (found == null) {
      throw refuse("no IS constructor in scope");
    }
    return found;
  }

  /**
   * The single {@code Codegen} hook: total JSTG-to-JSTG speculative
   * unboxing of one strict {@code IS}-closed {@code Integer} tail loop.
   * Returns the input unchanged when disabled, on any refusal, or on any
   * internal inconsistency (never throws).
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
}
