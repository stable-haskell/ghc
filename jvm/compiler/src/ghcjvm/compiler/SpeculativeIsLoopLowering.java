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
import java.util.ArrayDeque;
import java.util.ArrayList;
import java.util.Deque;
import java.util.HashMap;
import java.util.HashSet;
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
 * <p>Two frontend shapes are accepted. Under {@code -O1} the update chain
 * is {@code LetE}-bound thunks returning {@code App(acc, [])} on exit with
 * the index boxed by {@code integerFromInt#}. Under {@code -O2} GHC inlines
 * the loop (so the exit arm jumps to an enclosing join with the
 * accumulator), StgCSE swaps the accumulator for the forcing-case binder
 * ({@code Case (App acc []) as acc1}), the update chain threads through
 * single-{@code default}-arm scrutinizing {@code CaseE}s, and the index is
 * boxed by an already-evaluated {@code ConRhs(IS, [idx])} allocation.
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
 *   <li>The inner operand is exactly {@code OP(box(i), s)} with an
 *       unboxed index use (proving the worker accepts {@code Int#}, which is
 *       also the worker reused for exit boxing, or the {@code IS}
 *       constructor reused for exit boxing) and never mentions the
 *       accumulator, where {@code box(i)} is {@code fromInt#(i)} or the
 *       already-evaluated {@code IS} allocation.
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
 *       {@code ComprehensionSumLowering} fused loop); since w278 the
 *       direct-lane backedge poll is one outlined {@code fuelPoll} call,
 *       so this fused loop's worker stays a single small method.
 * </ul>
 *
 * <p>Total and never throws: any refusal or internal inconsistency returns
 * the input unchanged.
 */
public final class SpeculativeIsLoopLowering {
  private SpeculativeIsLoopLowering() {}

  /**
   * Committed on (Wave 28F graduate; no kill switch): speculative unboxed
   * IS loops always rewrite, with exact overflow deopt.
   */
  public static boolean isEnabled() {
    return true;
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
      case "integerXor" -> "xorI#";
      case "integerAnd" -> "andI#";
      case "integerOr" -> "orI#";
      default -> null;
    };
  }

  /** Unboxed primop implementing an inner mask worker. */
  private static String innerPrim(String worker) {
    return switch (worker) {
      case "integerXor" -> "xorI#";
      case "integerAnd" -> "andI#";
      case "integerOr" -> "orI#";
      default -> null;
    };
  }

  private static boolean isIntegerWorker(Ident fun) {
    return fun != null
        && INTEGER_MODULE.equals(fun.module())
        && Codegen.isSpeculativeIsLoopOp(fun.name());
  }

  private static LetE fuse(LetE let, Map<String, Constructor> ctors, Set<String> avoid) {
    // Fail closed on malformed groups: every frame below assumes a
    // well-formed single-binding group (previously raw NullPointerExceptions
    // out of the group/binding reads, attributed only as "internal: ...").
    if (let == null) {
      throw refuse("null loop group");
    }
    if (ctors == null) {
      throw refuse("no constructor scope");
    }
    if (avoid == null) {
      throw refuse("null avoid set");
    }
    if (let.binds() == null) {
      throw refuse("loop group has no bindings");
    }
    if (!let.noEscape() || !let.rec() || let.binds().size() != 1) {
      throw refuse("not a single-binding no-escape recursive group");
    }
    Bind b = let.binds().get(0);
    if (b == null || b.binder() == null || b.binder().id() == null
        || b.binder().id().key() == null) {
      throw refuse("loop member is not a closure");
    }
    if (!(b.rhs() instanceof Closure go)) {
      throw refuse("loop member is not a closure");
    }
    if (go.args() == null || go.args().size() != 2) {
      throw refuse("loop does not take exactly two arguments");
    }
    if (go.free() == null || go.body() == null) {
      throw refuse("loop member is not a closure");
    }
    Binder accB = go.args().get(0);
    Binder idxB = go.args().get(1);
    if (accB == null || accB.id() == null || idxB == null || idxB.id() == null) {
      throw refuse("loop does not take exactly two arguments");
    }
    if (!isSingleLifted(accB)) {
      throw refuse("accumulator is not a single lifted argument");
    }
    if (!isSingleUnboxedInt(idxB)) {
      throw refuse("index is not a single unboxed int argument");
    }
    String goKey = b.binder().id().key();
    // Every entry occurrence of goKey in let.body() (including peeled LICM
    // CaseE/LetE wrappers such as $wgo_hot_licm) must be a 2-arg tail call.
    int[] entryCalls = new int[1];
    if (!validEntryBody(let.body(), goKey, entryCalls) || entryCalls[0] < 1) {
      throw refuse("let body is not a direct two-argument loop call");
    }
    Match m = matchBody(goKey, go, stripTick(go.body()), ctors);
    Constructor isCon = findIsConstructor(ctors);
    Set<String> taken = new LinkedHashSet<>(avoid);
    collectKeys(let, taken);
    return rebuild(let, b, go, m, isCon, taken);
  }

  private static boolean isSingleLifted(Binder binder) {
    return binder != null
        && binder.reps() != null
        && binder.reps().size() == 1
        && Rep.LIFTED.equals(binder.reps().get(0));
  }

  private static boolean isSingleUnboxedInt(Binder binder) {
    if (binder == null || binder.reps() == null || binder.reps().size() != 1) {
      return false;
    }
    Rep r = binder.reps().get(0);
    // A null lane element is malformed: never an unboxed int.
    if (r == null) {
      return false;
    }
    return !r.isRef() && !r.isVoid()
        && (r.kind() == Rep.Kind.INT || r.kind() == Rep.Kind.WORD);
  }

  /**
   * Entry-body gate: every occurrence of the loop stays a direct two-argument
   * tail call. Null or malformed frames fail closed with false (previously
   * raw NullPointerExceptions out of the frame reads).
   */
  private static boolean validEntryBody(Expr e, String goKey, int[] calls) {
    if (e == null) {
      return true;
    }
    if (goKey == null || calls == null) {
      return false;
    }
    if (e instanceof TickE t) {
      return validEntryBody(t.body(), goKey, calls);
    }
    if (e instanceof App a) {
      if (a.fun() == null || a.args() == null) {
        return false;
      }
      for (Arg arg : a.args()) {
        if (arg instanceof VarArg va && va.id() != null && goKey.equals(va.id().key())) {
          return false;
        }
      }
      if (goKey.equals(a.fun().key())) {
        if (a.args().size() != 2) {
          return false;
        }
        calls[0]++;
      }
      return true;
    }
    if (e instanceof CaseE c) {
      if (c.alts() == null) {
        return false;
      }
      if (mentionsKey(c.scrut(), goKey)) {
        return false;
      }
      for (Alt alt : c.alts()) {
        if (alt == null) {
          return false;
        }
        if (alt.binders() != null) {
          for (Binder b : alt.binders()) {
            if (b != null && b.id() != null && goKey.equals(b.id().key())) {
              return false;
            }
          }
        }
        if (!validEntryBody(alt.rhs(), goKey, calls)) {
          return false;
        }
      }
      return true;
    }
    if (e instanceof LetE l) {
      if (l.binds() == null) {
        return false;
      }
      for (Bind b : l.binds()) {
        if (b == null || b.binder() == null || b.binder().id() == null) {
          return false;
        }
        if (goKey.equals(b.binder().id().key())) {
          return false;
        }
        if (b.rhs() instanceof Closure cl) {
          if (cl.body() == null) {
            return false;
          }
          if (l.noEscape() && "jumped-to".equals(cl.update())) {
            if (!validEntryBody(cl.body(), goKey, calls)) {
              return false;
            }
          } else if (mentionsKey(cl.body(), goKey)) {
            return false;
          }
        } else if (b.rhs() instanceof ConRhs cr) {
          if (cr.args() == null) {
            return false;
          }
          for (Arg arg : cr.args()) {
            if (arg instanceof VarArg va && va.id() != null && goKey.equals(va.id().key())) {
              return false;
            }
          }
        } else if (b.rhs() == null) {
          return false;
        }
      }
      return validEntryBody(l.body(), goKey, calls);
    }
    return !mentionsKey(e, goKey);
  }

  /**
   * Best-effort mention scan. Null identities, argument lists, and frames
   * are skipped, never dereferenced (previously raw NullPointerExceptions);
   * the strict shape matchers downstream still refuse anything malformed.
   */
  private static boolean mentionsKey(Expr e, String key) {
    if (e == null || key == null) {
      return false;
    }
    if (e instanceof TickE t) {
      return mentionsKey(t.body(), key);
    }
    if (e instanceof App a) {
      if (a.fun() != null && key.equals(a.fun().key())) {
        return true;
      }
      return mentionsKeyArgs(a.args(), key);
    }
    if (e instanceof ConE c) {
      return mentionsKeyArgs(c.args(), key);
    }
    if (e instanceof OpE o) {
      return mentionsKeyArgs(o.args(), key);
    }
    if (e instanceof CaseE c) {
      if (mentionsKey(c.scrut(), key)) {
        return true;
      }
      if (c.alts() == null) {
        return false;
      }
      for (Alt alt : c.alts()) {
        if (alt != null && mentionsKey(alt.rhs(), key)) {
          return true;
        }
      }
      return false;
    }
    if (e instanceof LetE l) {
      if (l.binds() == null) {
        return mentionsKey(l.body(), key);
      }
      for (Bind b : l.binds()) {
        if (b == null || b.rhs() == null) {
          continue;
        }
        if (b.rhs() instanceof Closure cl && mentionsKey(cl.body(), key)) {
          return true;
        }
        if (b.rhs() instanceof ConRhs cr && mentionsKeyArgs(cr.args(), key)) {
          return true;
        }
      }
      return mentionsKey(l.body(), key);
    }
    return false;
  }

  /** Null-safe argument mention scan (see {@link #mentionsKey}). */
  private static boolean mentionsKeyArgs(List<Arg> args, String key) {
    if (args == null) {
      return false;
    }
    for (Arg arg : args) {
      if (arg instanceof VarArg va && va.id() != null && key.equals(va.id().key())) {
        return true;
      }
    }
    return false;
  }

  // ------------------------------------------------------ shape matching

  private record Match(
      CaseE seqCase, Alt seqAlt, Expr loop,
      CaseE exitCase, Alt recAlt, Alt exitAlt, boolean recFirst,
      App recCall, App accUpdate, OpE idxUpdate,
      String updName, Ident updFun,
      String innerName, Ident innerFun, Ident fromFun, String maskKey, Ident maskId,
      String boxUpdate, String boxCcs,
      Ident exitJoin, String seqBinderKey) {}

  /**
   * Accumulator reference: the head formal ({@code accKey}) or, under
   * {@code -O2} StgCSE binder-swap, the forcing {@code case} binder
   * ({@code seqBinderKey}, e.g. {@code acc1} in
   * {@code Case (App acc []) as acc1}).
   */
  private static boolean isAccRef(Ident id, String accKey, String seqBinderKey) {
    if (id == null) {
      return false;
    }
    if (id.key().equals(accKey)) {
      return true;
    }
    return seqBinderKey != null && id.key().equals(seqBinderKey);
  }

  private static Match matchBody(
      String goKey, Closure go, Expr body, Map<String, Constructor> ctors) {
    if (goKey == null || go == null) {
      throw refuse("loop body is not a forcing case on the accumulator");
    }
    // Fail closed on malformed formal frames (previously raw
    // NullPointerExceptions out of the formal reads).
    String accKey0 = go.args().get(0).id().key();
    String idxKey0 = go.args().get(1).id().key();
    if (accKey0 == null || idxKey0 == null) {
      throw refuse("loop does not take exactly two arguments");
    }
    // The bang on the accumulator surfaces as an explicit seq-style case
    // forcing it before the exit test: `case acc of _ -> ...`.
    if (!(body instanceof CaseE seq)) {
      throw refuse("loop body is not a forcing case on the accumulator");
    }
    if (!(seq.scrut() instanceof App force)
        || force.fun() == null
        || !accKey0.equals(force.fun().key())
        || force.args() == null
        || !force.args().isEmpty()) {
      throw refuse("loop body does not scrutinize the accumulator");
    }
    if (seq.alts() == null || seq.alts().size() != 1
        || seq.alts().get(0) == null
        || !"default".equals(seq.alts().get(0).c())) {
      throw refuse("accumulator forcing case needs exactly a default arm");
    }
    Alt seqAlt = seq.alts().get(0);
    if (seqAlt.rhs() == null) {
      throw refuse("loop core is not an exit-test case");
    }
    // The forcing-case binder is dead under -O1, but under -O2 StgCSE
    // swaps the accumulator for the case binder (`Case (App acc []) as
    // acc1`, using `acc1` in the update and the exit jump). A live
    // binder is kept as an accumulator alias; confinement (never the
    // mask, never inside the index step, never the index itself) is
    // enforced in matchUpdate.
    String seqBinderKey = null;
    // B3: one fused mention sweep replaces the countVarUses/countFunUses
    // pair (two full walks plus two deque allocations) with a single
    // early-exit walk; the verdict is identical (either counter nonzero).
    if (seq.binder() != null
        && seq.binder().id() != null
        && seq.binder().id().key() != null
        && mentionsVarOrFun(body, seq.binder().id().key())) {
      seqBinderKey = seq.binder().id().key();
    }
    Expr loop = stripTick(seqAlt.rhs());
    if (!(loop instanceof CaseE exit)) {
      throw refuse("loop core is not an exit-test case");
    }
    if (exit.alts() == null || exit.alts().size() != 2) {
      throw refuse("exit test needs exactly two alternatives");
    }
    if (exit.scrut() == null) {
      throw refuse("loop core is not an exit-test case");
    }
    Alt recAlt = null;
    Alt exitAlt = null;
    boolean recFirst = false;
    for (int i = 0; i < 2; i++) {
      Alt a = exit.alts().get(i);
      if (a == null) {
        throw refuse("exit test needs exactly two alternatives");
      }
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
    if (recAlt == null || exitAlt == null || recAlt.rhs() == null || exitAlt.rhs() == null) {
      throw refuse("exit test needs one recursive and one exit arm");
    }
    // The exit arm returns the accumulator untouched: either directly
    // (`App(acc, [])`, -O1) or by jumping to an enclosing join with it
    // (`App(exitJ, [acc])`, -O2 where GHC inlines the loop into a
    // `main2_sat` carrying an exit join `$j`). The join must differ from
    // the loop and from every loop variable (checked below and in
    // matchUpdate once the mask is known).
    String accKey = go.args().get(0).id().key();
    String idxKey = go.args().get(1).id().key();
    Expr exitRhs = stripTick(exitAlt.rhs());
    Ident exitJoin = null;
    // Fail closed on malformed exit frames: null callees, argument lists,
    // and identities refuse (previously raw NullPointerExceptions).
    if (exitRhs instanceof App ret
        && ret.args() != null
        && ret.args().isEmpty()
        && isAccRef(ret.fun(), accKey, seqBinderKey)) {
      // Case A: direct accumulator return; exitJoin stays null.
    } else if (exitRhs instanceof App jump
        && jump.fun() != null
        && jump.fun().key() != null
        && jump.args() != null && jump.args().size() == 1
        && jump.args().get(0) instanceof VarArg retArg
        && retArg.id() != null
        && !goKey.equals(jump.fun().key())
        && isAccRef(retArg.id(), accKey, seqBinderKey)
        && !accKey.equals(jump.fun().key())
        && (seqBinderKey == null || !seqBinderKey.equals(jump.fun().key()))
        && !idxKey.equals(jump.fun().key())) {
      exitJoin = jump.fun();
    } else {
      throw refuse("exit arm does not return the accumulator");
    }
    // Call arguments are atomic (ANF): the updates sit in single-use
    // lets/cases above the terminal tail call. Resolve them through the spine.
    ResolvedTail tail = resolveTail(recAlt.rhs(), goKey);
    return matchUpdate(goKey, accKey, idxKey, seq, seqAlt, loop, exit,
        recAlt, exitAlt, recFirst, tail.call(), tail.binds(), tail.caseExprs(),
        seqBinderKey, exitJoin, ctors);
  }

  /** One spine unwrapped to its terminal call plus bound right-hand sides. */
  private record ResolvedTail(
      App call, Arg arg0, Arg arg1,
      Map<String, Rhs> binds, Map<String, Expr> caseExprs) {}

  private static ResolvedTail resolveTail(Expr arm, String goKey) {
    if (goKey == null) {
      throw refuse("recursive arm is not a two-argument tail call");
    }
    java.util.LinkedHashMap<String, Rhs> binds = new java.util.LinkedHashMap<>();
    java.util.LinkedHashMap<String, Expr> caseExprs = new java.util.LinkedHashMap<>();
    Expr cur = stripTick(arm);
    for (int depth = 0; depth < 64; depth++) {
      if (cur instanceof LetE l) {
        // A null binding group is an invalid frame: refuse (previously a
        // raw NullPointerException out of the binds read).
        if (l.binds() == null) {
          throw refuse("recursive arm spine binds a malformed binding");
        }
        for (Bind lb : l.binds()) {
          if (lb == null
              || lb.binder() == null
              || lb.binder().id() == null
              || lb.binder().id().key() == null) {
            throw refuse("recursive arm spine binds a malformed binding");
          }
          binds.put(lb.binder().id().key(), lb.rhs());
        }
        cur = stripTick(l.body());
        continue;
      }
      // Under -O2 the update chain threads through single-`default`-arm
      // scrutinizing cases (e.g. `Case (+# ww 1) as nextI` for the index
      // step, `Case (App integerAdd ..) as nextAcc` for the accumulator):
      // record each case binder's scrutinee alongside the let bindings.
      if (cur instanceof CaseE c) {
        if (c.alts() == null || c.alts().size() != 1
            || c.alts().get(0) == null
            || !"default".equals(c.alts().get(0).c())
            || (c.alts().get(0).binders() != null
                && !c.alts().get(0).binders().isEmpty())) {
          throw refuse("recursive arm spine has a scrutinizing case");
        }
        if (c.binder() == null || c.binder().id() == null || c.binder().id().key() == null) {
          throw refuse("recursive arm spine case has no binder");
        }
        caseExprs.put(c.binder().id().key(), stripTick(c.scrut()));
        cur = stripTick(c.alts().get(0).rhs());
        continue;
      }
      // A self-loop frame with a null callee or argument list is invalid:
      // refuse (previously a raw NullPointerException out of the call read).
      if (cur instanceof App rec
          && rec.fun() != null
          && goKey.equals(rec.fun().key())
          && rec.args() != null
          && rec.args().size() == 2
          && rec.args().get(0) != null
          && rec.args().get(1) != null) {
        return new ResolvedTail(
            rec, rec.args().get(0), rec.args().get(1), binds, caseExprs);
      }
      throw refuse("recursive arm is not a two-argument tail call");
    }
    throw refuse("recursive arm let-spine too deep");
  }

  /**
   * The tick-stripped scrutinee/expression behind one update-chain
   * temporary: either a case binder's scrutinee (under {@code -O2} the
   * index step and the boxed updates are {@code CaseE}-bound) or the body
   * of a {@code let}-bound closure thunk (under {@code -O1}).
   */
  private static Expr chainExpr(
      String key, Map<String, Rhs> binds, Map<String, Expr> caseExprs) {
    if (caseExprs.containsKey(key)) {
      return caseExprs.get(key);
    }
    return closureBody(binds.get(key));
  }

  private static Match matchUpdate(String goKey, String accKey, String idxKey,
      CaseE seqCase, Alt seqAlt, Expr loop, CaseE exitCase,
      Alt recAlt, Alt exitAlt, boolean recFirst,
      App rec, Map<String, Rhs> binds, Map<String, Expr> caseExprs,
      String seqBinderKey, Ident exitJoin, Map<String, Constructor> ctors) {
    // Fail closed on malformed call frames (previously raw
    // NullPointerExceptions or IndexOutOfBounds out of the call reads).
    if (rec == null || rec.args() == null || rec.args().size() != 2
        || !(rec.args().get(0) instanceof VarArg accTmp)
        || !(rec.args().get(1) instanceof VarArg idxTmp)
        || accTmp.id() == null
        || accTmp.id().key() == null
        || idxTmp.id() == null
        || idxTmp.id().key() == null
        || binds == null
        || caseExprs == null) {
      throw refuse("recursive call arguments are not variables");
    }
    // A null spine entry is an invalid frame: refuse before the rewrite
    // can drop a temporary it never accounted for.
    for (Map.Entry<String, Rhs> e : binds.entrySet()) {
      if (e.getKey() == null || e.getValue() == null) {
        throw refuse("update-chain binder is malformed");
      }
    }
    for (Map.Entry<String, Expr> e : caseExprs.entrySet()) {
      if (e.getKey() == null || e.getValue() == null) {
        throw refuse("update-chain binder is malformed");
      }
    }
    Expr accExpr = chainExpr(accTmp.id().key(), binds, caseExprs);
    Expr idxExpr = chainExpr(idxTmp.id().key(), binds, caseExprs);
    if (!(accExpr instanceof App accUpdate) || !(idxExpr instanceof OpE idxUpdate)) {
      throw refuse("recursive call updates have unexpected shapes");
    }
    // The box thunk inherits the update strategy of the matched update
    // thunk (single-entry vs reentrant), preserving blackholing behavior.
    String boxUpdate = "reentrant";
    String boxCcs = "none";
    Rhs updRhs = binds.get(accTmp.id().key());
    if (updRhs instanceof Closure updCl) {
      boxUpdate = updCl.update();
      boxCcs = updCl.ccs();
    }
    if (accUpdate.args() == null || accUpdate.args().size() != 2
        || !(accUpdate.args().get(0) instanceof VarArg accUse)
        || !isAccRef(accUse.id(), accKey, seqBinderKey)) {
      throw refuse("accumulator update does not thread the accumulator");
    }
    Ident updFun = accUpdate.fun();
    if (!isIntegerWorker(updFun) || !OUTER_OPS.contains(updFun.name())) {
      throw refuse("accumulator update is not a total IS operator: "
          + (updFun == null ? "null" : updFun.name()));
    }
    // A null operator frame is invalid (previously a raw
    // NullPointerException out of the op read).
    if (idxUpdate.op() == null
        || !"primop".equals(idxUpdate.op().k())
        || !"+#".equals(idxUpdate.op().name())
        || idxUpdate.args() == null || idxUpdate.args().size() != 2
        || !isIdxStep(idxUpdate.args().get(0), idxUpdate.args().get(1), idxKey)) {
      throw refuse("index update is not an unboxed successor step");
    }
    if (seqBinderKey != null) {
      // The StgCSE alias must stay confined to the accumulator lane:
      // never the index, never the mask, never inside the index step.
      if (seqBinderKey.equals(idxKey)) {
        throw refuse("accumulator alias collides with the index");
      }
      for (Arg a : idxUpdate.args()) {
        if (a instanceof VarArg v && v.id() != null && seqBinderKey.equals(v.id().key())) {
          throw refuse("index update mentions the accumulator alias");
        }
      }
    }
    // The inner operand and the index conversion are spine-bound atoms.
    if (!(accUpdate.args().get(1) instanceof VarArg xTmp)
        || xTmp.id() == null
        || xTmp.id().key() == null) {
      throw refuse("accumulator update has no inner operand");
    }
    Expr xExpr = chainExpr(xTmp.id().key(), binds, caseExprs);
    if (!(xExpr instanceof App inner)) {
      throw refuse("inner operand has an unexpected shape");
    }
    if (inner.args() == null || inner.args().size() != 2
        || !(inner.args().get(1) instanceof VarArg mask)
        || mask.id() == null
        || mask.id().key() == null) {
      throw refuse("inner operand has an unexpected shape");
    }
    Ident innerFun = inner.fun();
    if (!isIntegerWorker(innerFun) || !INNER_OPS.contains(innerFun.name())) {
      throw refuse("inner operand is not a total IS mask operator: "
          + (innerFun == null ? "null" : innerFun.name()));
    }
    // A null conversion identity is malformed (previously a raw
    // NullPointerException out of the conversion read).
    if (!(inner.args().get(0) instanceof VarArg fTmp)
        || fTmp.id() == null
        || fTmp.id().key() == null) {
      throw refuse("inner operand does not convert the index");
    }
    // The boxed index fed to the inner mask is either the -O1 call to
    // `integerFromInt`/`integerFromInt#` on the unboxed index, or the -O2
    // already-evaluated `IS` constructor allocation (`ConRhs(IS, [idx])`
    // let-bound, or its `ConE` scrutinee form when case-bound).
    Ident fromFun = null;
    Rhs fRhs = binds.get(fTmp.id().key());
    Expr fCase = caseExprs.get(fTmp.id().key());
    Expr fClosureBody = closureBody(fRhs);
    if (fClosureBody instanceof App from
        && from.fun() != null
        && ("integerFromInt".equals(from.fun().name())
            || "integerFromInt#".equals(from.fun().name()))
        && INTEGER_MODULE.equals(from.fun().module())
        && from.args() != null && from.args().size() == 1
        && from.args().get(0) instanceof VarArg idxUse
        && idxUse.id() != null
        && idxKey.equals(idxUse.id().key())) {
      fromFun = from.fun();
    } else if (fCase instanceof App fromCase
        && fromCase.fun() != null
        && ("integerFromInt".equals(fromCase.fun().name())
            || "integerFromInt#".equals(fromCase.fun().name()))
        && INTEGER_MODULE.equals(fromCase.fun().module())
        && fromCase.args() != null && fromCase.args().size() == 1
        && fromCase.args().get(0) instanceof VarArg idxUseCase
        && idxUseCase.id() != null
        && idxKey.equals(idxUseCase.id().key())) {
      fromFun = fromCase.fun();
    } else {
      Constructor isCon = findIsConstructor(ctors);
      if (isCon.id() == null
          || isCon.id().key() == null
          || isCon.fieldReps() == null) {
        throw refuse("index conversion does not wrap the loop index");
      }
      if (fRhs instanceof ConRhs box
          && box.con() != null
          && isCon.id().key().equals(box.con().key())
          && box.args() != null && box.args().size() == 1
          && box.args().get(0) instanceof VarArg idxBoxed
          && idxBoxed.id() != null
          && idxKey.equals(idxBoxed.id().key())) {
        // fromFun stays null: rebuild boxes via the IS constructor.
      } else if (fCase instanceof ConE boxE
          && boxE.con() != null
          && isCon.id().key().equals(boxE.con().key())
          && boxE.args() != null && boxE.args().size() == 1
          && boxE.args().get(0) instanceof VarArg idxBoxedE
          && idxBoxedE.id() != null
          && idxKey.equals(idxBoxedE.id().key())) {
        // fromFun stays null: rebuild boxes via the IS constructor.
      } else {
        throw refuse("index conversion does not wrap the loop index");
      }
    }
    String maskKey = mask.id().key();
    if (maskKey.equals(accKey) || maskKey.equals(idxKey)
        || (seqBinderKey != null && maskKey.equals(seqBinderKey))) {
      throw refuse("mask aliases a loop variable");
    }
    if (exitJoin != null
        && (exitJoin.key().equals(maskKey) || maskKey.equals(exitJoin.key()))) {
      throw refuse("exit join aliases the mask");
    }
    if (mentionsFun(inner, goKey)) {
      throw refuse("inner operand mentions the loop");
    }
    // Every spine-bound temporary is single-use along the update chain
    // and never escapes as a function: the rewrite drops the spine and
    // reuses each right-hand side once. Anything shared, re-entered, or
    // dead-on-arrival as a function refuses fail-closed.
    Expr recArm = recAlt.rhs();
    // B3: one use-count sweep over the recursive arm replaces one
    // countFunUses/countVarUses scan pair per spine binder; each map entry
    // below equals the corresponding counter exactly.
    UseCounts uses = countUses(recArm);
    for (Map.Entry<String, Rhs> e : binds.entrySet()) {
      if (uses.fun().getOrDefault(e.getKey(), 0) != 0) {
        throw refuse("update-chain binder escapes as a function");
      }
      if (uses.var().getOrDefault(e.getKey(), 0) > 1) {
        throw refuse("update-chain binder is shared");
      }
    }
    for (Map.Entry<String, Expr> e : caseExprs.entrySet()) {
      if (uses.fun().getOrDefault(e.getKey(), 0) != 0) {
        throw refuse("update-chain binder escapes as a function");
      }
      if (uses.var().getOrDefault(e.getKey(), 0) > 1) {
        throw refuse("update-chain binder is shared");
      }
    }
    return new Match(seqCase, seqAlt, loop, exitCase, recAlt, exitAlt, recFirst,
        rec, accUpdate, idxUpdate, updFun.name(), updFun,
        innerFun.name(), innerFun, fromFun, maskKey, mask.id(), boxUpdate, boxCcs,
        exitJoin, seqBinderKey);
  }

  private static boolean isIdxStep(Arg a, Arg b, String idxKey) {
    // A null identity is never the loop index (previously a raw
    // NullPointerException out of the id read).
    return (isIdxVar(a, idxKey) && b instanceof LitArg)
        || (isIdxVar(b, idxKey) && a instanceof LitArg);
  }

  private static boolean isIdxVar(Arg a, String idxKey) {
    return a instanceof VarArg va
        && va.id() != null
        && idxKey != null
        && idxKey.equals(va.id().key());
  }

  // ------------------------------------------------------------ rebuild

  private static LetE rebuild(LetE let, Bind b, Closure go, Match m,
      Constructor isCon, Set<String> taken) {
    // Rebuild garbles nothing: a malformed frame refuses before any
    // fresh binder is minted (previously raw NullPointerExceptions out of
    // the frame reads, attributed only as "internal: ...").
    if (b == null
        || b.binder() == null
        || b.binder().id() == null
        || b.binder().id().key() == null
        || go == null
        || go.args() == null
        || go.args().size() != 2
        || go.free() == null
        || m == null
        || isCon == null
        || isCon.id() == null
        || isCon.fieldReps() == null
        || isCon.fieldReps().size() != 1
        || isCon.fieldReps().get(0) == null
        || taken == null) {
      throw refuse("loop frame is malformed");
    }
    String goKey = b.binder().id().key();
    String accKey = go.args().get(0).id().key();
    String idxKey = go.args().get(1).id().key();
    if (go.args().get(0) == null
        || go.args().get(0).id() == null
        || accKey == null
        || go.args().get(1) == null
        || go.args().get(1).id() == null
        || idxKey == null
        || go.args().get(1).reps() == null
        || go.args().get(1).reps().isEmpty()
        || go.args().get(1).reps().get(0) == null) {
      throw refuse("loop frame is malformed");
    }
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

    // Slow call: box the unboxed accumulator, threading the unboxed index
    // straight through. The box is let-bound: call arguments are atomic.
    // Through the same fromInt worker the fast path consumed when the
    // match proved it Int#-accepting (fromFun != null); otherwise through
    // a direct IS constructor allocation (fromFun == null, the -O2
    // `ConRhs(IS, [idx])` shape with no conversion worker at all).
    Binder boxB = new Binder(freshIdent(freshName("boxW", taken), taken),
        List.of(go.args().get(0).reps().get(0)), false);
    Rhs boxRhs = m.fromFun() != null
        ? new Closure(m.boxUpdate(), m.boxCcs(), List.of(), List.of(),
            new App(m.fromFun(), List.of(new VarArg(accH.id()))),
            List.of(go.args().get(0).reps().get(0)), false)
        : new ConRhs("dont-care", isCon.id(),
            List.of(new VarArg(accH.id())), List.of());
    Expr slowCall = new LetE(false, false,
        List.of(new Bind(boxB, boxRhs)),
        new App(goSlowId, List.of(new VarArg(boxB.id()), new VarArg(idxH.id()))));

    // Unboxed loop body.
    Expr testW = substVar(m.exitCase().scrut(), idxKey, idxH.id());
    Expr exitBox;
    if (m.exitJoin() == null) {
      exitBox = m.fromFun() != null
          ? new App(m.fromFun(), List.of(new VarArg(accH.id())))
          : new ConE(isCon.id(), List.of(new VarArg(accH.id())),
              List.of(List.of(isRep)));
    } else {
      // Under -O2 the legacy loop exits by jumping to an enclosing join
      // with the boxed accumulator, so the register loop boxes into a
      // fresh local first (call arguments are atomic) and jumps with it,
      // mirroring the matched exit arm. JstgVerify rule 3: the box binder
      // is inner to the synthesized let, and the join resolves through
      // goW.free exactly as in the matched loop.
      Binder exitBoxB = new Binder(freshIdent(freshName("exitBoxW", taken), taken),
          List.of(go.args().get(0).reps().get(0)), false);
      Rhs exitBindRhs = m.fromFun() != null
          ? new Closure(m.boxUpdate(), m.boxCcs(), List.of(), List.of(),
              new App(m.fromFun(), List.of(new VarArg(accH.id()))),
              List.of(go.args().get(0).reps().get(0)), false)
          : new ConRhs("dont-care", isCon.id(),
              List.of(new VarArg(accH.id())), List.of());
      exitBox = new LetE(false, false, List.of(new Bind(exitBoxB, exitBindRhs)),
          new App(m.exitJoin(), List.of(new VarArg(exitBoxB.id()))));
    }
    Expr fastStep = buildStep(m, goWId, accH, idxH, mskH, slowCall, taken);
    Alt recAltW = new Alt(m.recAlt().c(), m.recAlt().con(), m.recAlt().lit(),
        m.recAlt().binders(), fastStep);
    Alt exitAltW = new Alt(m.exitAlt().c(), m.exitAlt().con(), m.exitAlt().lit(),
        m.exitAlt().binders(), exitBox);
    List<Alt> wAlts = m.recFirst() ? List.of(recAltW, exitAltW) : List.of(exitAltW, recAltW);
    Expr goWBody = new CaseE(testW, m.exitCase().binder(), m.exitCase().altType(), wAlts);

    // See Note [B3 Compiler Lowering Perf] in {@link ColdArmOutlining}:
    // presized to the proven free-variable count (no regrow on the
    // register-loop path).
    List<Ident> goWFree = new ArrayList<>(go.free().size());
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
        accDead, isType,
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
    // Bind the stepped unboxed index via a primitive CaseE (never a heap
    // LetE closure over an unboxed lane) so i2W stays in a JVM local slot.
    Rep idxRep = idxH.reps().get(0);
    Binder idx2 = tmpBinder(taken, "i2W", idxRep);
    OpE stepOp = (OpE) substVar(m.idxUpdate(), idxKeyOf(idxH, m), idxH.id());
    Expr recCall = new CaseE(stepOp, idx2,
        new AltType("prim", 0, null, idxRep),
        List.of(new Alt("default", null, null, List.of(),
            new App(goWId, List.of(new VarArg(rH.id()),
                new VarArg(idx2.id()), new VarArg(mskH.id()))))));
    return switch (outer) {
      case "integerXor", "integerAnd", "integerOr" ->
        primCase(update, rH, recCall);
      case "integerAdd", "integerSub" -> {
        boolean isAdd = outer.equals("integerAdd");
        Binder t1 = tmpBinder(taken, "t1W", rep);
        // w281: the and-result and the overflow case reuse the dead t1
        // binder (its value was consumed computing the and/isNeg; neither
        // arm reads it), and xor2 reuses the dead x binder (consumed by
        // the update and, for add, by xor2's own scrutinee, which is
        // evaluated before the rebound store), instead of two fresh
        // locals per checked hot step.
        Binder t = t1;
        // t1 = acc ^ r; x-slot = (add ? x : acc) ^ r; t = t1 & x-slot.
        // ADD overflows iff ((a^r)&(x^r)) < 0; SUB iff ((a^x)&(a^r)) < 0.
        OpE xor1 = new OpE(primop("xorI#"),
            List.of(new VarArg(accH.id()),
                new VarArg(isAdd ? rH.id() : xH.id())),
            List.of(Rep.INT), null);
        OpE xor2 = new OpE(primop("xorI#"),
            List.of(new VarArg(isAdd ? xH.id() : accH.id()), new VarArg(rH.id())),
            List.of(Rep.INT), null);
        OpE and = new OpE(primop("andI#"),
            List.of(new VarArg(t1.id()), new VarArg(xH.id())),
            List.of(Rep.INT), null);
        OpE isNeg = new OpE(primop("<#"),
            List.of(new VarArg(t.id()), new LitArg(intLit(0))),
            List.of(Rep.INT), null);
        // w280: the overflow case reuses the dead t binder (its value was
        // consumed computing isNeg; neither arm reads it) instead of a
        // fresh cW local, saving one frame slot per checked hot step.
        CaseE overflow = new CaseE(isNeg, t,
            new AltType("prim", 0, null, Rep.INT),
            List.of(
                new Alt("lit", null, intLit(1), List.of(), slowCall),
                new Alt("default", null, null, List.of(), recCall)));
        yield primCase(update, rH,
            primCase(xor1, t1, primCase(xor2, xH, primCase(and, t, overflow))));
      }
      case "integerMul" -> {
        OpE mayOvf = new OpE(primop("mulIntMayOflo#"),
            List.of(new VarArg(accH.id()), new VarArg(xH.id())),
            List.of(Rep.INT), null);
        // w279: hot recCall rides the default arm (as in add/sub above);
        // the cold slowCall is the lit-1 arm. Exact: mulIntMayOflo#'s
        // emitter (IntFamily via CompareFamily.selectNonzero,
        // x | -x >>> 31) has codomain {0,1}, so lit-1/default partition
        // the nonzero/zero outcomes with no third case.
        // w280: reuse the dead x binder (consumed by mayOvf; the slow arm
        // reads acc/idx and the rec arm reads r/idx2/msk) instead of a
        // fresh cW local, saving one frame slot per checked hot step.
        CaseE check = new CaseE(mayOvf, xH,
            new AltType("prim", 0, null, Rep.INT),
            List.of(
                new Alt("lit", null, intLit(1), List.of(), slowCall),
                new Alt("default", null, null, List.of(), recCall)));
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

  /**
   * Every binder key in a let group (binders, formals, free vars). Null
   * groups, frames, and identities contribute nothing (previously raw
   * NullPointerExceptions out of the binder reads); the strict shape
   * matchers still refuse anything malformed.
   */
  private static void collectKeys(LetE let, Set<String> out) {
    if (let == null || out == null || let.binds() == null) {
      return;
    }
    for (Bind b : let.binds()) {
      if (b == null || b.binder() == null) {
        continue;
      }
      addKey(out, b.binder().id());
    }
    for (Bind b : let.binds()) {
      if (b == null || !(b.rhs() instanceof Closure cl)) {
        continue;
      }
      if (cl.free() != null) {
        for (Ident v : cl.free()) {
          if (v != null) {
            addKey(out, v);
          }
        }
      }
      if (cl.args() != null) {
        for (Binder a : cl.args()) {
          if (a != null) {
            addKey(out, a.id());
          }
        }
      }
      if (cl.body() != null) {
        collectKeys(cl.body(), out);
      }
    }
    if (let.body() != null) {
      collectKeys(let.body(), out);
    }
  }

  /** Null-safe identity-key harvest (see {@link #collectKeys}). */
  private static void addKey(Set<String> out, Ident id) {
    if (id != null && id.key() != null) {
      out.add(id.key());
    }
  }

  /** Null-safe argument-key harvest (see {@link #collectKeys}). */
  private static void collectKeysArgs(List<Arg> args, Set<String> out) {
    if (args == null) {
      return;
    }
    for (Arg arg : args) {
      if (arg instanceof VarArg v) {
        addKey(out, v.id());
      }
    }
  }

  private static void collectKeys(Expr e, Set<String> out) {
    Deque<Expr> work = new ArrayDeque<>();
    if (e == null || out == null) {
      return;
    }
    work.push(e);
    while (!work.isEmpty()) {
      Expr x = work.pop();
      if (x instanceof App a) {
        collectKeysArgs(a.args(), out);
      } else if (x instanceof ConE c) {
        collectKeysArgs(c.args(), out);
      } else if (x instanceof OpE o) {
        collectKeysArgs(o.args(), out);
      } else if (x instanceof CaseE c) {
        if (c.scrut() instanceof App s) {
          collectKeysArgs(s.args(), out);
        } else if (c.scrut() != null) {
          work.push(c.scrut());
        }
        if (c.binder() != null) {
          addKey(out, c.binder().id());
        }
        if (c.alts() != null) {
          for (Alt a : c.alts()) {
            if (a == null) {
              continue;
            }
            if (a.binders() != null) {
              for (Binder bd : a.binders()) {
                if (bd != null) {
                  addKey(out, bd.id());
                }
              }
            }
            if (a.rhs() != null) {
              work.push(a.rhs());
            }
          }
        }
      } else if (x instanceof LetE l) {
        if (l.binds() == null) {
          continue;
        }
        for (Bind b : l.binds()) {
          if (b == null || b.binder() == null) {
            continue;
          }
          addKey(out, b.binder().id());
          if (b.rhs() instanceof Closure cl) {
            if (cl.free() != null) {
              for (Ident v : cl.free()) {
                if (v != null) {
                  addKey(out, v);
                }
              }
            }
            if (cl.args() != null) {
              for (Binder a : cl.args()) {
                if (a != null) {
                  addKey(out, a.id());
                }
              }
            }
            if (cl.body() != null) {
              collectKeys(cl.body(), out);
            }
          }
        }
        if (l.body() != null) {
          work.push(l.body());
        }
      } else if (x instanceof TickE t) {
        if (t.body() != null) {
          work.push(t.body());
        }
      }
    }
  }

  /**
   * True when a subtree applies the named function. Null callees, argument
   * lists, and frames are skipped, never dereferenced (previously raw
   * NullPointerExceptions out of the fun/args reads); the strict shape
   * matchers downstream still refuse anything malformed.
   */
  private static boolean mentionsFun(Expr e, String key) {
    Deque<Expr> work = new ArrayDeque<>();
    if (e != null && key != null) {
      work.push(e);
    }
    while (!work.isEmpty()) {
      Expr x = work.pop();
      if (x instanceof App a) {
        if (a.fun() != null && key.equals(a.fun().key())) {
          return true;
        }
        if (mentionsFunArgs(a.args(), key)) {
          return true;
        }
      } else if (x instanceof CaseE c) {
        if (c.scrut() != null) {
          work.push(c.scrut());
        }
        if (c.alts() != null) {
          for (Alt a : c.alts()) {
            if (a != null && a.rhs() != null) {
              work.push(a.rhs());
            }
          }
        }
      } else if (x instanceof LetE l) {
        if (l.binds() != null) {
          for (Bind b : l.binds()) {
            if (b != null
                && b.rhs() instanceof Closure cl
                && cl.body() != null) {
              work.push(cl.body());
            }
          }
        }
        if (l.body() != null) {
          work.push(l.body());
        }
      } else if (x instanceof TickE t) {
        if (t.body() != null) {
          work.push(t.body());
        }
      }
    }
    return false;
  }

  /** Null-safe argument mention scan (see {@link #mentionsFun}). */
  private static boolean mentionsFunArgs(List<Arg> args, String key) {
    if (args == null) {
      return false;
    }
    for (Arg arg : args) {
      if (arg instanceof VarArg v && v.id() != null && key.equals(v.id().key())) {
        return true;
      }
    }
    return false;
  }

  /**
   * Function-position and value-position use counts from one arm sweep.
   * {@code fun} counts every {@code App} callee occurrence; {@code var}
   * counts every {@code VarArg} in {@code App}/{@code ConE}/{@code OpE}
   * argument position.
   */
  private record UseCounts(Map<String, Integer> fun, Map<String, Integer> var) {}

  /**
   * B3: single-pass use counts over one recursive arm. The walk mirrors
   * {@link #countFunUses} plus {@link #countVarUses} branch for branch
   * (through {@code CaseE} scrutinees/arms, {@code LetE} closure bodies and
   * tails, and {@code TickE}; {@code ConRhs} binds contribute nothing to
   * either counter), so each map entry equals the corresponding counter
   * exactly.
   */
  private static UseCounts countUses(Expr e) {
    Map<String, Integer> fun = new HashMap<>();
    Map<String, Integer> var = new HashMap<>();
    Deque<Expr> work = new ArrayDeque<>();
    if (e != null) {
      work.push(e);
    }
    while (!work.isEmpty()) {
      Expr x = work.pop();
      // This sweep gates the update-chain sharing check, so malformed
      // frames refuse instead of undercounting (an undercount could fuse
      // a shared temporary; previously raw NullPointerExceptions).
      if (x instanceof App a) {
        if (a.fun() == null || a.fun().key() == null || a.args() == null) {
          throw refuse("update-chain binder is malformed");
        }
        fun.merge(a.fun().key(), 1, Integer::sum);
        for (Arg arg : a.args()) {
          if (arg instanceof VarArg v) {
            if (v.id() == null || v.id().key() == null) {
              throw refuse("update-chain binder is malformed");
            }
            var.merge(v.id().key(), 1, Integer::sum);
          }
        }
      } else if (x instanceof ConE c) {
        if (c.args() == null) {
          throw refuse("update-chain binder is malformed");
        }
        for (Arg arg : c.args()) {
          if (arg instanceof VarArg v) {
            if (v.id() == null || v.id().key() == null) {
              throw refuse("update-chain binder is malformed");
            }
            var.merge(v.id().key(), 1, Integer::sum);
          }
        }
      } else if (x instanceof OpE o) {
        if (o.args() == null) {
          throw refuse("update-chain binder is malformed");
        }
        for (Arg arg : o.args()) {
          if (arg instanceof VarArg v) {
            if (v.id() == null || v.id().key() == null) {
              throw refuse("update-chain binder is malformed");
            }
            var.merge(v.id().key(), 1, Integer::sum);
          }
        }
      } else if (x instanceof CaseE c) {
        if (c.scrut() == null || c.alts() == null) {
          throw refuse("update-chain binder is malformed");
        }
        work.push(c.scrut());
        for (Alt a : c.alts()) {
          if (a == null || a.rhs() == null) {
            throw refuse("update-chain binder is malformed");
          }
          work.push(a.rhs());
        }
      } else if (x instanceof LetE l) {
        if (l.binds() == null || l.body() == null) {
          throw refuse("update-chain binder is malformed");
        }
        for (Bind b : l.binds()) {
          if (b == null) {
            throw refuse("update-chain binder is malformed");
          }
          if (b.rhs() instanceof Closure cl) {
            if (cl.body() == null) {
              throw refuse("update-chain binder is malformed");
            }
            work.push(cl.body());
          }
        }
        work.push(l.body());
      } else if (x instanceof TickE t) {
        if (t.body() == null) {
          throw refuse("update-chain binder is malformed");
        }
        work.push(t.body());
      }
    }
    return new UseCounts(Map.copyOf(fun), Map.copyOf(var));
  }

  /**
   * B3: fused single-pass replacement for the old {@code countVarUses != 0
   * || countFunUses != 0} pair at the forcing-case binder probe. One walk
   * over the union of both traversals (function position plus {@code
   * App}/{@code ConE}/{@code OpE} argument positions, through {@code CaseE},
   * {@code LetE} closure bodies and tails, and {@code TickE}) with
   * early exit on the first mention in either position. The verdict equals
   * "either counter is nonzero" exactly; only the second full walk and its
   * deque allocation are gone.
   */
  private static boolean mentionsVarOrFun(Expr e, String key) {
    Deque<Expr> work = new ArrayDeque<>();
    if (e != null && key != null) {
      work.push(e);
    }
    while (!work.isEmpty()) {
      Expr x = work.pop();
      if (x instanceof App a) {
        if (a.fun() != null && key.equals(a.fun().key())) {
          return true;
        }
        if (mentionsFunArgs(a.args(), key)) {
          return true;
        }
      } else if (x instanceof ConE c) {
        if (mentionsFunArgs(c.args(), key)) {
          return true;
        }
      } else if (x instanceof OpE o) {
        if (mentionsFunArgs(o.args(), key)) {
          return true;
        }
      } else if (x instanceof CaseE c) {
        if (c.scrut() != null) {
          work.push(c.scrut());
        }
        if (c.alts() != null) {
          for (Alt a : c.alts()) {
            if (a != null && a.rhs() != null) {
              work.push(a.rhs());
            }
          }
        }
      } else if (x instanceof LetE l) {
        if (l.binds() != null) {
          for (Bind b : l.binds()) {
            if (b != null
                && b.rhs() instanceof Closure cl
                && cl.body() != null) {
              work.push(cl.body());
            }
          }
        }
        if (l.body() != null) {
          work.push(l.body());
        }
      } else if (x instanceof TickE t) {
        if (t.body() != null) {
          work.push(t.body());
        }
      }
    }
    return false;
  }

  private static int countVarUses(Expr e, String key) {
    int n = 0;
    Deque<Expr> work = new ArrayDeque<>();
    if (e != null && key != null) {
      work.push(e);
    }
    while (!work.isEmpty()) {
      Expr x = work.pop();
      if (x instanceof App a) {
        n += countVarUsesArgs(a.args(), key);
      } else if (x instanceof ConE c) {
        n += countVarUsesArgs(c.args(), key);
      } else if (x instanceof OpE o) {
        n += countVarUsesArgs(o.args(), key);
      } else if (x instanceof CaseE c) {
        if (c.scrut() != null) {
          work.push(c.scrut());
        }
        if (c.alts() != null) {
          for (Alt a : c.alts()) {
            if (a != null && a.rhs() != null) {
              work.push(a.rhs());
            }
          }
        }
      } else if (x instanceof LetE l) {
        if (l.binds() != null) {
          for (Bind b : l.binds()) {
            if (b != null
                && b.rhs() instanceof Closure cl
                && cl.body() != null) {
              work.push(cl.body());
            }
          }
        }
        if (l.body() != null) {
          work.push(l.body());
        }
      } else if (x instanceof TickE t) {
        if (t.body() != null) {
          work.push(t.body());
        }
      }
    }
    return n;
  }

  /** Null-safe argument use count (see {@link #countVarUses}). */
  private static int countVarUsesArgs(List<Arg> args, String key) {
    if (args == null) {
      return 0;
    }
    int n = 0;
    for (Arg arg : args) {
      if (arg instanceof VarArg v && v.id() != null && key.equals(v.id().key())) {
        n++;
      }
    }
    return n;
  }

  private static int countFunUses(Expr e, String key) {
    int n = 0;
    Deque<Expr> work = new ArrayDeque<>();
    if (e != null && key != null) {
      work.push(e);
    }
    while (!work.isEmpty()) {
      Expr x = work.pop();
      if (x instanceof App a) {
        if (a.fun() != null && key.equals(a.fun().key())) {
          n++;
        }
      } else if (x instanceof CaseE c) {
        if (c.scrut() != null) {
          work.push(c.scrut());
        }
        if (c.alts() != null) {
          for (Alt a : c.alts()) {
            if (a != null && a.rhs() != null) {
              work.push(a.rhs());
            }
          }
        }
      } else if (x instanceof LetE l) {
        if (l.binds() != null) {
          for (Bind b : l.binds()) {
            if (b != null
                && b.rhs() instanceof Closure cl
                && cl.body() != null) {
              work.push(cl.body());
            }
          }
        }
        if (l.body() != null) {
          work.push(l.body());
        }
      } else if (x instanceof TickE t) {
        if (t.body() != null) {
          work.push(t.body());
        }
      }
    }
    return n;
  }

  // -------------------------------------------------------- substitution

  /** Rename variable uses (stops at shadowing binders). */
  private static Expr substVar(Expr e, String fromKey, Ident to) {
    // B3: one fresh mutable scope per top-level call (the walk below
    // threads it by save/restore; see Note [B3 subst save-restore]).
    // See Note [B3 Compiler Lowering Perf] in {@link ColdArmOutlining}:
    // the scope is only probed (add/remove/contains, never iterated),
    // so the link-maintaining set is a plain hash set.
    return subst(e, fromKey, to, null, new HashSet<>());
  }

  /** Rename self-recursive applications (stops at shadowing binders). */
  private static Expr substFun(Expr e, String fromKey, Ident to) {
    // B3: one fresh mutable scope per top-level call (see substVar).
    // See Note [B3 Compiler Lowering Perf]: plain hash set, as above.
    return subst(e, fromKey, null, to, new HashSet<>());
  }

  /**
   * Note [B3 subst save-restore]
   * ~~~~~~~~~~~~~~~~~~~~~~~~~~~~
   * The old shape rebuilt every visited node (one argument list plus one
   * {@code App}/{@code ConE}/{@code OpE}/{@code CaseE}/{@code LetE} node
   * per descent, even along paths where the renamed key never occurs) and
   * copied the shadowed set once per {@code CaseE} (plus once per
   * alternative), once per {@code LetE}, and once per nested closure. The
   * new shape threads one mutable shadowed set by save/restore (keys the
   * set did not contain are removed again; already-present keys need no
   * restore) and rebuilds only nodes on a changed path, returning the
   * input otherwise. Callers consume the result structurally (fresh
   * closures, unboxed test bodies, index steps), so sharing unchanged
   * subtrees is unobservable; every renamed tree is equal to the old
   * output node for node.
   */
  private static List<String> substAdded(Set<String> scope, List<Binder> binders) {
    List<String> added = null;
    if (binders != null) {
      for (Binder b : binders) {
        String k = b.id().key();
        if (scope.add(k)) {
          if (added == null) {
            added = new ArrayList<>(binders.size());
          }
          added.add(k);
        }
      }
    }
    return added;
  }

  /** B3: undo a save-restore scope extension (see Note [B3 subst save-restore]). */
  private static void substRestore(Set<String> scope, List<String> added) {
    if (added != null) {
      for (String k : added) {
        scope.remove(k);
      }
    }
  }

  /** B3: substitute one renamed variable, or return the argument untouched. */
  private static Arg substOneArg(Arg arg, String fromKey, Ident toVar, Set<String> shadowed) {
    if (arg instanceof VarArg v && toVar != null && v.id().key().equals(fromKey)
        && !shadowed.contains(fromKey)) {
      return new VarArg(toVar);
    }
    return arg;
  }

  private static Expr subst(Expr e, String fromKey, Ident toVar, Ident toFun,
      Set<String> shadowed) {
    if (e == null) {
      return null;
    }
    if (e instanceof App a) {
      Ident fun = a.fun();
      boolean changed = false;
      if (toFun != null && fun.key().equals(fromKey) && !shadowed.contains(fun.key())) {
        fun = toFun;
        changed = true;
      }
      // B3: allocation-free unchanged path (the old shape rebuilt the
      // argument list and the node on every visit).
      List<Arg> args = null;
      for (int i = 0; i < a.args().size(); i++) {
        Arg r = substOneArg(a.args().get(i), fromKey, toVar, shadowed);
        if (r != a.args().get(i) && args == null) {
          args = new ArrayList<>(a.args());
        }
        if (args != null) {
          args.set(i, r);
        }
      }
      if (!changed && args == null) {
        return e;
      }
      return new App(fun, List.copyOf(args == null ? a.args() : args));
    }
    if (e instanceof ConE c) {
      // B3: allocation-free unchanged path (see the App arm).
      List<Arg> args = null;
      for (int i = 0; i < c.args().size(); i++) {
        Arg r = substOneArg(c.args().get(i), fromKey, toVar, shadowed);
        if (r != c.args().get(i) && args == null) {
          args = new ArrayList<>(c.args());
        }
        if (args != null) {
          args.set(i, r);
        }
      }
      if (args == null) {
        return e;
      }
      return new ConE(c.con(), List.copyOf(args), c.argReps());
    }
    if (e instanceof OpE o) {
      // B3: allocation-free unchanged path (see the App arm).
      List<Arg> args = null;
      for (int i = 0; i < o.args().size(); i++) {
        Arg r = substOneArg(o.args().get(i), fromKey, toVar, shadowed);
        if (r != o.args().get(i) && args == null) {
          args = new ArrayList<>(o.args());
        }
        if (args != null) {
          args.set(i, r);
        }
      }
      if (args == null) {
        return e;
      }
      return new OpE(o.op(), List.copyOf(args), o.resultReps(), o.resultTycon());
    }
    if (e instanceof CaseE c) {
      Expr s = subst(c.scrut(), fromKey, toVar, toFun, shadowed);
      // B3: save-restore instead of one set copy plus one per alternative
      // (see Note [B3 subst save-restore]).
      List<String> added = null;
      if (c.binder() != null) {
        String k = c.binder().id().key();
        if (shadowed.add(k)) {
          added = new ArrayList<>(4);
          added.add(k);
        }
      }
      List<Alt> alts = null;
      for (int i = 0; i < c.alts().size(); i++) {
        Alt a = c.alts().get(i);
        List<String> armAdded = substAdded(shadowed, a.binders());
        Expr r = subst(a.rhs(), fromKey, toVar, toFun, shadowed);
        substRestore(shadowed, armAdded);
        if (r != a.rhs() && alts == null) {
          alts = new ArrayList<>(c.alts());
        }
        if (alts != null) {
          alts.set(i, new Alt(a.c(), a.con(), a.lit(), a.binders(), r));
        }
      }
      substRestore(shadowed, added);
      if (s == c.scrut() && alts == null) {
        return e;
      }
      return new CaseE(s, c.binder(), c.altType(),
          List.copyOf(alts == null ? c.alts() : alts));
    }
    if (e instanceof LetE l) {
      // B3: save-restore instead of one set copy per group plus one per
      // nested closure (see Note [B3 subst save-restore]).
      List<String> added = null;
      for (Bind b : l.binds()) {
        String k = b.binder().id().key();
        if (shadowed.add(k)) {
          if (added == null) {
            added = new ArrayList<>(l.binds().size());
          }
          added.add(k);
        }
      }
      List<Bind> binds = null;
      for (int i = 0; i < l.binds().size(); i++) {
        Bind b = l.binds().get(i);
        Rhs rhs = b.rhs();
        if (rhs instanceof Closure cl) {
          List<String> inner = substAdded(shadowed, cl.args());
          Expr nb = subst(cl.body(), fromKey, toVar, toFun, shadowed);
          substRestore(shadowed, inner);
          if (nb != cl.body()) {
            rhs = new Closure(cl.update(), cl.ccs(), cl.free(), cl.args(),
                nb, cl.typeReps(), cl.deadEnd());
          }
        }
        if (rhs != b.rhs() && binds == null) {
          binds = new ArrayList<>(l.binds());
        }
        if (binds != null) {
          binds.set(i, rhs == b.rhs() ? b : new Bind(b.binder(), rhs));
        }
      }
      Expr nb = subst(l.body(), fromKey, toVar, toFun, shadowed);
      substRestore(shadowed, added);
      if (nb == l.body() && binds == null) {
        return e;
      }
      return new LetE(l.noEscape(), l.rec(), List.copyOf(binds == null ? l.binds() : binds), nb);
    }
    if (e instanceof TickE t) {
      Expr b = subst(t.body(), fromKey, toVar, toFun, shadowed);
      return b == t.body() ? e : new TickE(t.tick(), b);
    }
    return e;
  }

  /** The {@code IS} constructor: one unboxed payload under type {@code Integer}. */
  private static Constructor findIsConstructor(Map<String, Constructor> ctors) {
    // A missing constructor scope is an invalid frame: refuse (previously a
    // raw NullPointerException out of the scope read).
    if (ctors == null) {
      throw refuse("no IS constructor in scope");
    }
    Constructor found = null;
    for (Constructor c : ctors.values()) {
      // A null scope entry is malformed: refuse rather than skip past an
      // unknown shape.
      if (c == null) {
        throw refuse("no IS constructor in scope");
      }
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
    // Fail closed on null inputs with attribution (previously a raw
    // NullPointerException surfaced as an "internal: ..." refusal, or the
    // null escaped back to the caller).
    if (let == null) {
      noteRefusal("null loop group");
      return null;
    }
    if (ctors == null) {
      noteRefusal("no constructor scope");
      return let;
    }
    if (avoid == null) {
      noteRefusal("null avoid set");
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
