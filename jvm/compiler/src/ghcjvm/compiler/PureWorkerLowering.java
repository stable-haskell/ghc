// SPDX-License-Identifier: Apache-2.0
package ghcjvm.compiler;

import static java.lang.constant.ConstantDescs.CD_int;
import static java.lang.constant.ConstantDescs.CD_Object;
import static java.lang.constant.ConstantDescs.CD_long;
import static java.lang.constant.ConstantDescs.CD_void;

import ghcjvm.compiler.Jstg.Alt;
import ghcjvm.compiler.Jstg.App;
import ghcjvm.compiler.Jstg.Arg;
import ghcjvm.compiler.Jstg.Binder;
import ghcjvm.compiler.Jstg.CaseE;
import ghcjvm.compiler.Jstg.Closure;
import ghcjvm.compiler.Jstg.ConE;
import ghcjvm.compiler.Jstg.ConRhs;
import ghcjvm.compiler.Jstg.Expr;
import ghcjvm.compiler.Jstg.Lit;
import ghcjvm.compiler.Jstg.LitArg;
import ghcjvm.compiler.Jstg.LitE;
import ghcjvm.compiler.Jstg.OpE;
import ghcjvm.compiler.Jstg.Rep;
import ghcjvm.compiler.Jstg.TickE;
import ghcjvm.compiler.Jstg.LetE;
import ghcjvm.compiler.Jstg.VarArg;
import ghcjvm.rts.Con;
import java.lang.classfile.Label;
import java.lang.constant.ClassDesc;
import java.util.ArrayList;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;
import java.util.Set;
import java.util.HashSet;
import java.util.function.Function;

/**
 * W14-3: shadow-slot lazy frames + {@code $pure} unboxed workers.
 *
 * <p>Two analyses over same-module top-level {@code FUNCTION} closures:
 *
 * <ul>
 *   <li>{@code pureStack}: the body can never park ({@code Abi.BLOCK}),
 *   capture the stack ({@code control0#}, prompt, {@code StackClone}), or
 *   trigger a heap trace ({@code performGC}/{@code Weak}). Only synchronous,
 *   non-suspending operations: word arithmetic/comparison, {@code case} on
 *   words or provably-evaluated constructors, constructor allocation, local
 *   lets, and calls to pure-stack peers. A call to anything else (imports,
 *   thunks, unknown functions, PAP construction, denylisted primops, division
 *   that could raise {@code divZero}, forcing a possibly-unevaluated lifted
 *   scrutinee) clears the bit. Computed as a monotone fixpoint so mutual
 *   recursion is handled (a cycle is pure exactly when every member's
 *   non-call operations are pure).</li>
 *   <li>{@code leaf}: {@code pureStack} plus zero {@code App} calls
 *   (variable references do not count). A leaf pushes no explicit frame on
 *   any path: it makes no calls, so it never reserves, never yields through
 *   a nested frame, and never raises through one either. Therefore a caller
 *   may keep its frame lazy (shadow slots) across a leaf call: at most one
 *   frame — the caller's own — can materialize per
 *   dispatcher-to-dispatcher cascade, so the bottom-to-top {@code
 *   INV-STACK-001..005} layout is order-correct by construction. Recursive
 *   callees keep the eager {@code $direct} path (a multi-level lazy unwind
 *   would invert frame order without pointer-advance access to {@code
 *   Fiber.wsp}/{@code Fiber.rsp}, which live in W14-2-owned {@code Fiber};
 *   see the shadow-call-site emission notes in {@code Codegen}).</li>
 * </ul>
 *
 * <p>{@code $pure} unboxed workers are emitted for leaves whose signature
 * fits the raw convention: at most 6 single-rep formals of kind {@code INT,
 * WORD, INT64, WORD64, CHAR, LIFTED, UNLIFTED} and exactly one single-rep
 * result of a word kind (returned as {@code long}) or {@code LIFTED}/{@code
 * UNLIFTED} (returned as {@code Object}). The worker takes unboxed JVM
 * arguments, performs no {@code f.w}/{@code f.r} traffic, touches no
 * explicit stack, and consumes no fuel itself (bounded straight-line code
 * needs no safe point; the caller's {@code tryEnterDirect} grant accounts
 * the call). Self/mutually recursive pure functions are deliberately
 * <em>not</em> {@code $pure} (a raw {@code long}/{@code Object} return has
 * no status channel for the fuel/depth-bailout unwind, and {@code Fiber}
 * bailout state is W14-2-owned): they run through {@code $direct}.
 */
final class PureWorkerLowering {
  private PureWorkerLowering() {}

  /** Verdict for one same-module top-level {@code FUNCTION} closure. */
  record Verdict(boolean pureStack, boolean leaf, boolean pureSig, boolean wordResult) {
    static final Verdict NONE = new Verdict(false, false, false, false);
  }

  /**
   * Machine-word kinds admitted as {@code $pure} lanes and {@code OpE}
   * operands. Only these two carry inline arithmetic/comparison; the opaque
   * 64-bit kinds below pass through (identity, case dispatch, constructor
   * fields) but never appear in a primop.
   */
  private static boolean isWordKind(Rep.Kind k) {
    return k == Rep.Kind.INT || k == Rep.Kind.WORD;
  }

  /** Opaque word kinds admitted as {@code $pure} formals/results (no operations). */
  private static boolean isOpaqueWordKind(Rep.Kind k) {
    return k == Rep.Kind.INT64 || k == Rep.Kind.WORD64;
  }

  private static boolean isRefKind(Rep.Kind k) {
    return k == Rep.Kind.LIFTED || k == Rep.Kind.UNLIFTED;
  }

  /** Integer arithmetic lowered inline (wrapping two's complement). */
  private static final Set<String> ARITH_OPS = Set.of("+#", "-#", "*#");

  /** Integer comparison lowered inline (result 1/0 as a word). */
  private static final Set<String> CMP_OPS = Set.of("==#", "/=#", "<#", "<=#", ">#", ">=#");

  /**
   * Analyze every closure. {@code conFields} maps a constructor identity key
   * to its admitted physical field reps (null when unknown).
   */
  static Map<String, Verdict> analyze(
      Map<String, Closure> fns, Function<String, List<Rep>> conFields) {
    Map<String, Boolean> pure = new LinkedHashMap<>();
    Map<String, Boolean> leaf = new LinkedHashMap<>();
    Map<String, Boolean> sig = new LinkedHashMap<>();
    Map<String, Boolean> wordRes = new LinkedHashMap<>();
    for (Map.Entry<String, Closure> e : fns.entrySet()) {
      pure.put(e.getKey(), true);
      leaf.put(e.getKey(), true);
      boolean s = pureSig(e.getValue());
      sig.put(e.getKey(), s);
      // The $pure worker returns a raw long for every non-reference result
      // (word and opaque 64-bit kinds alike, matching pureMt/Emitter, which
      // split lanes on isRef, not on isWordKind). Gating on isWordKind here
      // would type the INT64/WORD64 worker as returning Object while the
      // emitter leaves a long on the stack.
      Rep single = singleResult(e.getValue());
      wordRes.put(e.getKey(), s && single != null && !single.isRef());
    }
    boolean changed = true;
    while (changed) {
      changed = false;
      for (Map.Entry<String, Closure> e : fns.entrySet()) {
        Scan scan = new Scan(fns, pure, conFields);
        boolean ok = scan.expr(e.getValue().body(), scan.scopeFor(e.getValue()), new HashSet<>());
        boolean noCalls = ok && !scan.calls;
        if (pure.get(e.getKey()) && !ok) {
          pure.put(e.getKey(), false);
          changed = true;
        }
        if (leaf.get(e.getKey()) && !noCalls) {
          leaf.put(e.getKey(), false);
          changed = true;
        }
      }
    }
    // The $pure emitter lowers the body to a single stack value of the
    // declared result lane. A body whose value lane disagrees with the
    // declared result (degenerate by design, e.g. negative signature
    // tests) must not reach the emitter: drop the leaf bit so the call
    // sites keep the register-based paths.
    for (Map.Entry<String, Closure> e : fns.entrySet()) {
      if (!leaf.get(e.getKey())) {
        continue;
      }
      Rep declared = singleResult(e.getValue());
      Scan probe = new Scan(fns, pure, conFields);
      Rep bodyLane = probe.laneOf(e.getValue().body(), probe.scopeFor(e.getValue()));
      if (bodyLane == null || declared == null || bodyLane.isRef() != declared.isRef()) {
        leaf.put(e.getKey(), false);
      }
    }
    Map<String, Verdict> out = new LinkedHashMap<>();
    for (String k : fns.keySet()) {
      out.put(k, new Verdict(pure.get(k), leaf.get(k), sig.get(k), wordRes.get(k)));
    }
    return out;
  }

  /** Single non-void result rep of a closure, or null. */
  private static Rep singleResult(Closure cl) {
    if (cl.typeReps() == null) {
      return null;
    }
    List<Rep> rs = new ArrayList<>();
    for (Rep r : cl.typeReps()) {
      if (!r.isVoid()) {
        rs.add(r);
      }
    }
    return rs.size() == 1 ? rs.get(0) : null;
  }

  /** Whether the closure's signature fits the raw {@code $pure} convention. */
  private static boolean pureSig(Closure cl) {
    if (cl.args().size() > 6) {
      return false;
    }
    for (Binder a : cl.args()) {
      if (a.reps() == null || a.reps().size() != 1 || a.reps().get(0).isVoid()) {
        return false;
      }
      Rep.Kind k = a.reps().get(0).kind();
      if (!isWordKind(k) && !isOpaqueWordKind(k) && !isRefKind(k)) {
        return false;
      }
    }
    Rep r = singleResult(cl);
    if (r == null) {
      return false;
    }
    Rep.Kind k = r.kind();
    return isWordKind(k) || isOpaqueWordKind(k) || isRefKind(k);
  }

  /**
   * Whether an expression is constructor-rooted (evaluates to a value, so
   * casing on it forces nothing). Only used for reference results.
   */
  private static boolean rootConE(Expr e) {
    if (e instanceof ConE) {
      return true;
    }
    if (e instanceof TickE t) {
      return rootConE(t.body());
    }
    if (e instanceof LetE l) {
      return !l.rec() && rootConE(l.body());
    }
    return false;
  }

  /**
   * Same-module call targets: every {@code App} fun whose identity key names
   * a collected {@code FUNCTION} closure. Top-level and local identity keys
   * occupy different key spaces, so no scope tracking is needed; the set
   * over-approximates (an eager call site counts too), which is safe: it
   * only admits {@code $pure} emission, never call-site selection. Gating
   * emission on this set keeps uncalled leaves (e.g. charge-counted fixtures)
   * byte-identical: no dead {@code $pure} method is ever added for them.
   */
  static Set<String> calledKeys(Map<String, Closure> fns) {
    return calledKeys(fns, fns);
  }

  /**
   * Same-module call targets over an explicit caller set: every {@code App}
   * fun whose identity key names a collected {@code FUNCTION} closure. The
   * caller set covers every admitted top-level {@code Closure} RHS (FUNCTION
   * and THUNK/CAF bodies alike), so a leaf referenced only from a CAF still
   * counts as called; the target set stays FUNCTION-only.
   */
  static Set<String> calledKeys(Map<String, Closure> callers, Map<String, Closure> fns) {
    Set<String> out = new HashSet<>();
    for (Closure cl : callers.values()) {
      collectCalls(cl.body(), fns, out);
    }
    return out;
  }

  private static void collectCalls(Expr e, Map<String, Closure> fns, Set<String> out) {
    if (e instanceof App app) {
      if (fns.containsKey(app.fun().key())) {
        out.add(app.fun().key());
      }
    } else if (e instanceof LetE l) {
      for (var b : l.binds()) {
        if (b.rhs() instanceof Closure c) {
          collectCalls(c.body(), fns, out);
        }
      }
      collectCalls(l.body(), fns, out);
    } else if (e instanceof CaseE c) {
      collectCalls(c.scrut(), fns, out);
      for (Alt a : c.alts()) {
        collectCalls(a.rhs(), fns, out);
      }
    } else if (e instanceof OpE op) {
      return;
    } else if (e instanceof ConE c) {
      return;
    } else if (e instanceof TickE t) {
      collectCalls(t.body(), fns, out);
    }
  }

  /** One body scan: purity plus whether any call was seen. */
  private static final class Scan {
    final Map<String, Closure> fns;
    final Map<String, Boolean> pureNow;
    final Function<String, List<Rep>> conFields;
    boolean calls;

    Scan(Map<String, Closure> fns, Map<String, Boolean> pureNow,
        Function<String, List<Rep>> conFields) {
      this.fns = fns;
      this.pureNow = pureNow;
      this.conFields = conFields;
    }

    /** Scope seed: formals with their single reps. */
    Map<String, Rep> scopeFor(Closure cl) {
      Map<String, Rep> scope = new LinkedHashMap<>();
      for (Binder a : cl.args()) {
        if (a.reps() != null && a.reps().size() == 1 && !a.reps().get(0).isVoid()) {
          scope.put(a.id().key(), a.reps().get(0));
        }
      }
      return scope;
    }

    /** Word value of a numeric literal, or null. */
    Long litWord(Lit l) {
      if (!"number".equals(l.kind())) {
        return null;
      }
      try {
        if ("int".equals(l.type()) || "int64".equals(l.type())) {
          return Long.parseLong(l.value());
        }
        if ("word".equals(l.type()) || "word64".equals(l.type())) {
          return Long.parseUnsignedLong(l.value());
        }
      } catch (NumberFormatException e) {
        return null;
      }
      return null;
    }

    /** Lane of an argument, or null when not a plain value. */
    Rep argRep(Arg a, Map<String, Rep> scope) {
      if (a instanceof VarArg va) {
        return scope.get(va.id().key());
      }
      if (a instanceof LitArg la) {
        Long w = litWord(la.lit());
        if (w == null) {
          return null;
        }
        // Opaque 64-bit literals keep their exact lane so constructor and
        // call-shape checks compare INT64 against INT64 (both still words).
        return switch (la.lit().type()) {
          case "word" -> Rep.WORD;
          case "int64" -> Rep.INT64;
          case "word64" -> Rep.WORD64;
          default -> Rep.INT;
        };
      }
      return null;
    }

    /** Whether an expression is definitely evaluated (forcing it runs no code). */
    boolean evalOf(Expr e, Map<String, Rep> scope, Set<String> eval) {
      if (e instanceof LitE || e instanceof OpE || e instanceof ConE) {
        return true;
      }
      if (e instanceof TickE t) {
        return evalOf(t.body(), scope, eval);
      }
      if (e instanceof LetE l) {
        return !l.rec() && evalOf(l.body(), scope, eval);
      }
      if (e instanceof App app && app.args().isEmpty()) {
        String k = app.fun().key();
        if (!scope.containsKey(k)) {
          return false;
        }
        Rep r = scope.get(k);
        return r == null || !r.isRef() || eval.contains(k);
      }
      if (e instanceof App app && fns.containsKey(app.fun().key())) {
        Rep r = singleResult(fns.get(app.fun().key()));
        if (r == null) {
          return false;
        }
        if (!r.isRef()) {
          return true;
        }
        Closure tc = fns.get(app.fun().key());
        return Boolean.TRUE.equals(pureNow.get(app.fun().key())) && rootConE(tc.body());
      }
      return false;
    }

    /** Lane produced by an expression, or null when not a plain value. */
    Rep laneOf(Expr e, Map<String, Rep> scope) {
      if (e instanceof LitE le) {
        // Opaque 64-bit literals keep their exact lane; the final
        // body/declared gate compares ref-ness, and emission is lane-agnostic
        // (every word lane is a JVM long), so this only sharpens alt agreement.
        if ("int64".equals(le.lit().type())) {
          return Rep.INT64;
        }
        if ("word64".equals(le.lit().type())) {
          return Rep.WORD64;
        }
        return Rep.INT;
      }
      if (e instanceof OpE op) {
        if (op.resultReps() == null || op.resultReps().size() != 1) {
          return null;
        }
        return op.resultReps().get(0);
      }
      if (e instanceof ConE) {
        return Rep.LIFTED;
      }
      if (e instanceof TickE t) {
        return laneOf(t.body(), scope);
      }
      if (e instanceof LetE l) {
        return l.rec() ? null : laneOf(l.body(), scope);
      }
      if (e instanceof App app && app.args().isEmpty() && scope.containsKey(app.fun().key())) {
        return scope.get(app.fun().key());
      }
      if (e instanceof App app && fns.containsKey(app.fun().key())) {
        return singleResult(fns.get(app.fun().key()));
      }
      if (e instanceof CaseE c) {
        Rep lane = null;
        for (Alt a : c.alts()) {
          Rep r = laneOf(a.rhs(), scope);
          if (r == null) {
            return null;
          }
          if (lane == null) {
            lane = r;
          } else if (!lane.equals(r)) {
            return null;
          }
        }
        return lane;
      }
      return null;
    }

    boolean expr(Expr e, Map<String, Rep> scope, Set<String> eval) {
      if (e instanceof LitE l) {
        return litWord(l.lit()) != null;
      }
      if (e instanceof TickE t) {
        return expr(t.body(), scope, eval);
      }
      if (e instanceof ConE c) {
        return conApp(c.con().key(), c.args(), scope);
      }
      if (e instanceof OpE op) {
        return primOp(op, scope);
      }
      if (e instanceof App app) {
        return appRef(app, scope, eval);
      }
      if (e instanceof LetE l) {
        return let(l, scope, eval);
      }
      if (e instanceof CaseE c) {
        return kase(c, scope, eval);
      }
      return false;
    }

    /** Constructor application shape check (both {@code ConE} and {@code ConRhs}). */
    boolean conApp(String key, List<Arg> args, Map<String, Rep> scope) {
      List<Rep> fields = conFields.apply(key);
      if (fields == null || args.size() != fields.size()) {
        return false;
      }
      int words = 0;
      int refs = 0;
      for (int i = 0; i < fields.size(); i++) {
        Rep f = fields.get(i);
        if (f == null || f.isVoid()) {
          return false;
        }
        Rep a = argRep(args.get(i), scope);
        if (a == null || a.isRef() != f.isRef()) {
          return false;
        }
        if (f.isRef()) {
          refs++;
        } else {
          words++;
        }
      }
      return fixedShape(words, refs);
    }

    /** Fixed (non-{@code N}) {@code Con} shapes the {@code $pure} emitter builds. */
    static boolean fixedShape(int words, int refs) {
      if (words == 0 && refs == 0) {
        return true;
      }
      if (words == 1 && refs == 0) {
        return true;
      }
      if (words == 2 && refs == 0) {
        return true;
      }
      if (words == 0 && refs >= 1 && refs <= 4) {
        return true;
      }
      if (words == 1 && refs >= 1 && refs <= 2) {
        return true;
      }
      if (words == 2 && refs >= 1 && refs <= 3) {
        return true;
      }
      return false;
    }

    boolean primOp(OpE op, Map<String, Rep> scope) {
      if (!"primop".equals(op.op().k())) {
        return false;
      }
      boolean arith = ARITH_OPS.contains(op.op().name());
      boolean cmp = CMP_OPS.contains(op.op().name());
      if (!arith && !cmp) {
        return false;
      }
      if (op.resultReps() == null || op.resultReps().size() != 1) {
        return false;
      }
      Rep res = op.resultReps().get(0);
      if (res == null || res.isVoid() || !isWordKind(res.kind())) {
        return false;
      }
      if (op.args() == null || op.args().size() != 2) {
        return false;
      }
      for (Arg a : op.args()) {
        Rep r = argRep(a, scope);
        if (r == null || r.isVoid() || !isWordKind(r.kind()) || r.kind() != res.kind()) {
          return false;
        }
      }
      return true;
    }

    boolean appRef(App app, Map<String, Rep> scope, Set<String> eval) {
      String key = app.fun().key();
      if (scope.containsKey(key)) {
        return app.args().isEmpty();
      }
      Closure tc = fns.get(key);
      if (tc == null) {
        return false;
      }
      calls = true;
      List<Binder> formals = tc.args();
      int need = 0;
      for (Binder b : formals) {
        if (b.reps() == null || b.reps().size() != 1 || b.reps().get(0).isVoid()) {
          return false;
        }
        need++;
      }
      if (app.args().size() != need) {
        return false;
      }
      for (int i = 0; i < need; i++) {
        Rep want = formals.get(i).reps().get(0);
        Rep got = argRep(app.args().get(i), scope);
        if (got == null || !got.equals(want)) {
          return false;
        }
      }
      return Boolean.TRUE.equals(pureNow.get(key));
    }

    boolean let(LetE l, Map<String, Rep> scope, Set<String> eval) {
      if (l.rec()) {
        return false;
      }
      for (var b : l.binds()) {
        if (!(b.rhs() instanceof ConRhs cr)) {
          return false;
        }
        if (!conApp(cr.con().key(), cr.args(), scope)) {
          return false;
        }
        if (b.binder().reps() == null || b.binder().reps().size() != 1
            || b.binder().reps().get(0).isVoid() || !b.binder().reps().get(0).isRef()) {
          return false;
        }
        scope.put(b.binder().id().key(), b.binder().reps().get(0));
        eval.add(b.binder().id().key());
      }
      return expr(l.body(), scope, eval);
    }

    boolean kase(CaseE c, Map<String, Rep> scope, Set<String> eval) {
      if (c.alts() == null || c.alts().isEmpty()) {
        return false;
      }
      if (!expr(c.scrut(), scope, eval)) {
        return false;
      }
      Rep scrutRep = c.altType() == null ? null : c.altType().rep();
      if (scrutRep == null || scrutRep.isVoid()) {
        return false;
      }
      Rep scrutLane = laneOf(c.scrut(), scope);
      if (scrutLane == null || scrutLane.isRef() != scrutRep.isRef()) {
        return false;
      }
      boolean scrutEval = evalOf(c.scrut(), scope, eval);
      if (scrutRep.isRef() && !scrutEval) {
        return false;
      }
      boolean hasDefault = false;
      int dataAlts = 0;
      for (Alt a : c.alts()) {
        if ("default".equals(a.c())) {
          hasDefault = true;
        } else if ("data".equals(a.c())) {
          dataAlts++;
        } else if ("lit".equals(a.c())) {
          if (scrutRep.isRef()) {
            return false;
          }
          if (a.lit() == null || litWord(a.lit()) == null) {
            return false;
          }
        } else {
          return false;
        }
      }
      if (!scrutRep.isRef() && !hasDefault) {
        return false;
      }
      if (scrutRep.isRef()) {
        for (Alt a : c.alts()) {
          if ("default".equals(a.c())) {
            continue;
          }
          if (!"data".equals(a.c())) {
            return false;
          }
          List<Rep> fields = conFields.apply(a.con().key());
          if (fields == null || a.binders() == null || a.binders().size() != fields.size()) {
            return false;
          }
          for (int i = 0; i < fields.size(); i++) {
            Rep f = fields.get(i);
            List<Rep> breps = a.binders().get(i).reps();
            if (f == null || f.isVoid() || breps == null || breps.size() != 1
                || breps.get(0).isVoid() || breps.get(0).isRef() != f.isRef()) {
              return false;
            }
          }
        }
        if (dataAlts >= 2 && !hasDefault) {
          return false;
        }
      }
      Rep lane = null;
      for (Alt a : c.alts()) {
        Map<String, Rep> inner = new LinkedHashMap<>(scope);
        Set<String> innerEval = new HashSet<>(eval);
        if (c.binder() != null && c.binder().reps() != null && c.binder().reps().size() == 1
            && !c.binder().reps().get(0).isVoid() && scrutEval) {
          inner.put(c.binder().id().key(), c.binder().reps().get(0));
          innerEval.add(c.binder().id().key());
        }
        if ("data".equals(a.c()) && c.scrut() instanceof ConE sc
            && a.con() != null && a.con().key().equals(sc.con().key())) {
          for (int i = 0; i < a.binders().size() && i < sc.args().size(); i++) {
            Arg carg = sc.args().get(i);
            Rep cargRep = argRep(carg, inner);
            if (cargRep == null) {
              continue;
            }
            boolean cargEval = !cargRep.isRef();
            if (carg instanceof VarArg va) {
              cargEval = cargEval || innerEval.contains(va.id().key());
            } else {
              cargEval = true;
            }
            if (cargEval) {
              inner.put(a.binders().get(i).id().key(), cargRep);
              innerEval.add(a.binders().get(i).id().key());
            }
          }
        }
        if (!expr(a.rhs(), inner, innerEval)) {
          return false;
        }
        Rep r = laneOf(a.rhs(), inner);
        if (r == null) {
          return false;
        }
        if (lane == null) {
          lane = r;
        } else if (!lane.equals(r)) {
          return false;
        }
      }
      return true;
    }
  }

  // ---------------------------------------------------------- $pure emission

  /**
   * Codegen-provided construction context: constructor metadata plus index
   * allocation in the module's {@code cons} table.
   */
  interface Ctx {
    ClassDesc thisClass();

    int consIndex(String key);

    int conTag(String key) throws Codegen.Failure;

    List<Rep> conFields(String key) throws Codegen.Failure;
  }

  /**
   * Emit the body of a {@code b<N>$pure} worker: the formals are already
   * bound in the method locals; evaluate the closure body to one stack
   * value and return it. Only verdict-pure leaves reach here; anything else
   * fails loudly instead of emitting an unsound worker.
   */
  static void emitPure(Codegen.Method m, Closure cl, Ctx ctx, boolean wordResult)
      throws Codegen.Failure {
    Map<String, Codegen.Local> env = new LinkedHashMap<>(m.locals);
    Emitter emitter = new Emitter(m, ctx, env);
    emitter.value(cl.body());
    if (wordResult) {
      m.cb.lreturn();
    } else {
      m.cb.areturn();
    }
  }

  /** Value evaluator: leaves exactly one word/ref value on the stack. */
  private static final class Emitter {
    final Codegen.Method m;
    final Ctx ctx;
    final Map<String, Codegen.Local> env;

    Emitter(Codegen.Method m, Ctx ctx, Map<String, Codegen.Local> env) {
      this.m = m;
      this.ctx = ctx;
      this.env = env;
    }

    void loadLocal(Codegen.Local l) {
      if (l.ref()) {
        m.cb.aload(l.slot());
      } else {
        m.cb.lload(l.slot());
      }
    }

    void storeLocal(Codegen.Local l) {
      if (l.ref()) {
        m.cb.astore(l.slot());
      } else {
        m.cb.lstore(l.slot());
      }
    }

    void loadArg(Arg a) throws Codegen.Failure {
      if (a instanceof VarArg va) {
        Codegen.Local l = env.get(va.id().key());
        if (l == null) {
          throw new Codegen.Failure("pure worker: local " + va.id() + " is not in scope");
        }
        loadLocal(l);
      } else if (a instanceof LitArg la) {
        m.cb.ldc(litWord(la.lit()));
      } else {
        throw new Codegen.Failure("pure worker: bad argument");
      }
    }

    static long litWord(Lit l) throws Codegen.Failure {
      if (!"number".equals(l.kind())) {
        throw new Codegen.Failure("pure worker: literal kind " + l.kind());
      }
      try {
        if ("int".equals(l.type()) || "int64".equals(l.type())) {
          return Long.parseLong(l.value());
        }
        if ("word".equals(l.type()) || "word64".equals(l.type())) {
          return Long.parseUnsignedLong(l.value());
        }
      } catch (NumberFormatException e) {
        throw new Codegen.Failure("pure worker: bad literal " + l.value());
      }
      throw new Codegen.Failure("pure worker: literal type " + l.type());
    }

    /** Evaluate {@code e} to one stack value of the lane the gate proved. */
    void value(Expr e) throws Codegen.Failure {
      if (e instanceof LitE l) {
        m.cb.ldc(litWord(l.lit()));
        return;
      }
      if (e instanceof TickE t) {
        value(t.body());
        return;
      }
      if (e instanceof App app && app.args().isEmpty()) {
        Codegen.Local l = env.get(app.fun().key());
        if (l == null) {
          throw new Codegen.Failure("pure worker: local " + app.fun() + " is not in scope");
        }
        loadLocal(l);
        return;
      }
      if (e instanceof ConE c) {
        con(c.con().key(), c.args());
        return;
      }
      if (e instanceof OpE op) {
        primOp(op);
        return;
      }
      if (e instanceof LetE l) {
        let(l);
        return;
      }
      if (e instanceof CaseE c) {
        kase(c);
        return;
      }
      throw new Codegen.Failure("pure worker: unsupported expression");
    }

    void con(String key, List<Arg> args) throws Codegen.Failure {
      List<Rep> fields = ctx.conFields(key);
      if (fields == null || args.size() != fields.size()) {
        throw new Codegen.Failure("pure worker: bad constructor application");
      }
      List<Codegen.Local> words = new ArrayList<>();
      List<Codegen.Local> refs = new ArrayList<>();
      for (int i = 0; i < args.size(); i++) {
        if (fields.get(i).isRef()) {
          Codegen.Local t = m.alloc(true);
          loadArg(args.get(i));
          storeLocal(t);
          refs.add(t);
        } else {
          Codegen.Local t = m.alloc(false);
          loadArg(args.get(i));
          storeLocal(t);
          words.add(t);
        }
      }
      int ci = ctx.consIndex(key);
      int nw = words.size();
      int nr = refs.size();
      Con.Shape shape = Con.shape(nw, nr);
      ClassDesc cls = Codegen.shapeClass(shape);
      m.cb.new_(cls);
      m.cb.dup();
      m.cb.aload(0);
      m.cb.getfield(ctx.thisClass(), "cons", Codegen.CD_INFO_ARR);
      m.cb.ldc(ci);
      m.cb.aaload();
      List<ClassDesc> params = new ArrayList<>();
      params.add(Codegen.CD_INFO);
      for (Codegen.Local w : words) {
        loadLocal(w);
        params.add(CD_long);
      }
      for (Codegen.Local r : refs) {
        loadLocal(r);
        params.add(CD_Object);
      }
      m.cb.invokespecial(cls, "<init>",
          java.lang.constant.MethodTypeDesc.of(CD_void, params.toArray(new ClassDesc[0])));
      charge(fields);
    }

    void charge(List<Rep> fields) throws Codegen.Failure {
      long bytes = Codegen.constructorChargeBytes(fields);
      m.cb.aload(1);
      m.cb.ldc(bytes);
      m.cb.invokestatic(Codegen.CD_CHARGE, "chargeAfterSuccess", Codegen.MT_CHARGE_AFTER_SUCCESS);
    }

    void primOp(OpE op) throws Codegen.Failure {
      String name = op.op().name();
      Rep.Kind kind = op.resultReps().get(0).kind();
      boolean unsigned = kind == Rep.Kind.WORD;
      boolean cmp = CMP_OPS.contains(name);
      if (cmp && unsigned) {
        Codegen.Local a = m.alloc(false);
        Codegen.Local b = m.alloc(false);
        loadArg(op.args().get(0));
        storeLocal(a);
        loadArg(op.args().get(1));
        storeLocal(b);
        loadLocal(a);
        m.cb.ldc(Long.MIN_VALUE);
        m.cb.lxor();
        loadLocal(b);
        m.cb.ldc(Long.MIN_VALUE);
        m.cb.lxor();
        m.cb.lcmp();
        cmpBranch(name);
        return;
      }
      loadArg(op.args().get(0));
      loadArg(op.args().get(1));
      switch (name) {
        case "+#" -> m.cb.ladd();
        case "-#" -> m.cb.lsub();
        case "*#" -> m.cb.lmul();
        case "==#", "/=#", "<#", "<=#", ">#", ">=#" -> {
          m.cb.lcmp();
          cmpBranch(name);
        }
        default -> throw new Codegen.Failure("pure worker: bad primop " + name);
      }
    }

    void cmpBranch(String name) throws Codegen.Failure {
      Label isTrue = m.cb.newLabel();
      Label end = m.cb.newLabel();
      switch (name) {
        case "==#" -> m.cb.ifeq(isTrue);
        case "/=#" -> m.cb.ifne(isTrue);
        case "<#" -> m.cb.iflt(isTrue);
        case "<=#" -> m.cb.ifle(isTrue);
        case ">#" -> m.cb.ifgt(isTrue);
        case ">=#" -> m.cb.ifge(isTrue);
        default -> throw new Codegen.Failure("pure worker: bad comparison " + name);
      }
      m.cb.ldc(0L);
      m.cb.goto_(end);
      m.cb.labelBinding(isTrue);
      m.cb.ldc(1L);
      m.cb.labelBinding(end);
    }

    /** Bind {@code key}, run the body, and restore any shadowed binding. */
    void scoped(String key, Codegen.Local l, Body body) throws Codegen.Failure {
      Codegen.Local prev = env.put(key, l);
      try {
        body.run();
      } finally {
        if (prev == null) {
          env.remove(key);
        } else {
          env.put(key, prev);
        }
      }
    }

    interface Body {
      void run() throws Codegen.Failure;
    }

    void let(LetE l) throws Codegen.Failure {
      if (l.rec()) {
        throw new Codegen.Failure("pure worker: recursive let");
      }
      List<String> keys = new ArrayList<>();
      List<Codegen.Local> prevs = new ArrayList<>();
      for (var b : l.binds()) {
        if (!(b.rhs() instanceof ConRhs cr)) {
          throw new Codegen.Failure("pure worker: non-constructor let");
        }
        con(cr.con().key(), cr.args());
        if (b.binder().reps() == null || b.binder().reps().size() != 1
            || b.binder().reps().get(0).isVoid()) {
          throw new Codegen.Failure("pure worker: bad let binder");
        }
        Codegen.Local t = m.alloc(b.binder().reps().get(0).isRef());
        storeLocal(t);
        keys.add(b.binder().id().key());
        prevs.add(env.put(b.binder().id().key(), t));
      }
      try {
        value(l.body());
      } finally {
        for (int i = 0; i < keys.size(); i++) {
          if (prevs.get(i) == null) {
            env.remove(keys.get(i));
          } else {
            env.put(keys.get(i), prevs.get(i));
          }
        }
      }
    }

    void kase(CaseE c) throws Codegen.Failure {
      Rep scrutRep = c.altType() == null ? null : c.altType().rep();
      if (scrutRep == null || scrutRep.isVoid()) {
        throw new Codegen.Failure("pure worker: bad case scrutinee type");
      }
      if (!scrutRep.isRef()) {
        wordCase(c);
        return;
      }
      dataCase(c);
    }

    void wordCase(CaseE c) throws Codegen.Failure {
      value(c.scrut());
      Codegen.Local t = m.alloc(false);
      storeLocal(t);
      Label end = m.cb.newLabel();
      Label dflt = null;
      List<Label> arms = new ArrayList<>();
      List<Alt> lits = new ArrayList<>();
      for (Alt a : c.alts()) {
        if ("default".equals(a.c())) {
          dflt = m.cb.newLabel();
        } else if ("lit".equals(a.c())) {
          lits.add(a);
          arms.add(m.cb.newLabel());
        } else {
          throw new Codegen.Failure("pure worker: bad prim alternative");
        }
      }
      if (dflt == null) {
        throw new Codegen.Failure("pure worker: prim case needs a default");
      }
      for (int i = 0; i < lits.size(); i++) {
        loadLocal(t);
        m.cb.ldc(litWord(lits.get(i).lit()));
        m.cb.lcmp();
        m.cb.ifeq(arms.get(i));
      }
      m.cb.goto_(dflt);
      for (int i = 0; i < lits.size(); i++) {
        m.cb.labelBinding(arms.get(i));
        altBody(c, lits.get(i), t);
        m.cb.goto_(end);
      }
      m.cb.labelBinding(dflt);
      for (Alt a : c.alts()) {
        if ("default".equals(a.c())) {
          altBody(c, a, t);
          break;
        }
      }
      m.cb.labelBinding(end);
    }

    void altBody(CaseE c, Alt a, Codegen.Local scrut) throws Codegen.Failure {
      if (c.binder() != null && c.binder().reps() != null && c.binder().reps().size() == 1
          && !c.binder().reps().get(0).isVoid()) {
        Codegen.Local t = m.alloc(c.binder().reps().get(0).isRef());
        loadLocal(scrut);
        storeLocal(t);
        scoped(c.binder().id().key(), t, () -> value(a.rhs()));
        return;
      }
      value(a.rhs());
    }

    void dataCase(CaseE c) throws Codegen.Failure {
      value(c.scrut());
      Codegen.Local t = m.alloc(true);
      storeLocal(t);
      Label end = m.cb.newLabel();
      List<Alt> datas = new ArrayList<>();
      Alt dflt = null;
      for (Alt a : c.alts()) {
        if ("data".equals(a.c())) {
          datas.add(a);
        } else if ("default".equals(a.c())) {
          dflt = a;
        } else {
          throw new Codegen.Failure("pure worker: bad data alternative");
        }
      }
      if (datas.isEmpty()) {
        throw new Codegen.Failure("pure worker: data case needs an alternative");
      }
      if (datas.size() >= 2 && dflt == null) {
        throw new Codegen.Failure("pure worker: multi-constructor case needs a default");
      }
      if (datas.size() == 1 && dflt == null) {
        dataArm(c, t, datas.get(0));
        m.cb.labelBinding(end);
        return;
      }
      List<Label> arms = new ArrayList<>();
      for (int i = 0; i < datas.size(); i++) {
        arms.add(m.cb.newLabel());
      }
      Label dfltLabel = m.cb.newLabel();
      for (int i = 0; i < datas.size(); i++) {
        Alt a = datas.get(i);
        loadLocal(t);
        m.cb.getfield(Codegen.CD_CON, "info", Codegen.CD_INFO);
        m.cb.getfield(Codegen.CD_INFO, "tag", CD_int);
        m.cb.ldc(ctx.conTag(a.con().key()));
        Label next = i + 1 < datas.size() ? m.cb.newLabel() : dfltLabel;
        m.cb.if_icmpne(next);
        m.cb.goto_(arms.get(i));
        m.cb.labelBinding(next);
      }
      for (int i = 0; i < datas.size(); i++) {
        m.cb.labelBinding(arms.get(i));
        dataArm(c, t, datas.get(i));
        m.cb.goto_(end);
      }
      m.cb.labelBinding(dfltLabel);
      if (dflt != null) {
        altBody(c, dflt, t);
      }
      m.cb.labelBinding(end);
    }

    void dataArm(CaseE c, Codegen.Local scrut, Alt a) throws Codegen.Failure {
      List<Rep> fields = ctx.conFields(a.con().key());
      if (fields == null || a.binders() == null || a.binders().size() != fields.size()) {
        throw new Codegen.Failure("pure worker: bad data alternative");
      }
      int nw = 0;
      int nr = 0;
      for (Rep f : fields) {
        if (f.isRef()) {
          nr++;
        } else {
          nw++;
        }
      }
      Con.Shape shape = Con.shape(nw, nr);
      ClassDesc cls = Codegen.shapeClass(shape);
      int wi = 0;
      int ri = 0;
      List<String> added = new ArrayList<>();
      List<Codegen.Local> prevs = new ArrayList<>();
      for (int i = 0; i < fields.size(); i++) {
        boolean ref = fields.get(i).isRef();
        int index = ref ? ri++ : wi++;
        m.cb.aload(scrut.slot());
        m.cb.checkcast(cls);
        m.cb.getfield(cls, (ref ? "r" : "w") + index, ref ? CD_Object : CD_long);
        List<Rep> breps = a.binders().get(i).reps();
        if (breps == null || breps.size() != 1 || breps.get(0).isVoid()
            || breps.get(0).isRef() != ref) {
          throw new Codegen.Failure("pure worker: bad field binder");
        }
        Codegen.Local l = m.alloc(ref);
        storeLocal(l);
        added.add(a.binders().get(i).id().key());
        prevs.add(env.put(a.binders().get(i).id().key(), l));
      }
      if (c.binder() != null && c.binder().reps() != null && c.binder().reps().size() == 1
          && !c.binder().reps().get(0).isVoid()) {
        Codegen.Local t = m.alloc(c.binder().reps().get(0).isRef());
        loadLocal(scrut);
        storeLocal(t);
        added.add(c.binder().id().key());
        prevs.add(env.put(c.binder().id().key(), t));
      }
      try {
        value(a.rhs());
      } finally {
        for (int i = 0; i < added.size(); i++) {
          if (prevs.get(i) == null) {
            env.remove(added.get(i));
          } else {
            env.put(added.get(i), prevs.get(i));
          }
        }
      }
    }
  }
}
