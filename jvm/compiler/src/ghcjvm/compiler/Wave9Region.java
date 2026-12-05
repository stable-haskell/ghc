// SPDX-License-Identifier: Apache-2.0
package ghcjvm.compiler;

import ghcjvm.compiler.Jstg.Alt;
import ghcjvm.compiler.Jstg.App;
import ghcjvm.compiler.Jstg.Arg;
import ghcjvm.compiler.Jstg.Binder;
import ghcjvm.compiler.Jstg.CaseE;
import ghcjvm.compiler.Jstg.Closure;
import ghcjvm.compiler.Jstg.ConE;
import ghcjvm.compiler.Jstg.ConRhs;
import ghcjvm.compiler.Jstg.Expr;
import ghcjvm.compiler.Jstg.LetE;
import ghcjvm.compiler.Jstg.LitArg;
import ghcjvm.compiler.Jstg.LitE;
import ghcjvm.compiler.Jstg.OpE;
import ghcjvm.compiler.Jstg.TickE;
import ghcjvm.compiler.Jstg.VarArg;
import java.util.ArrayList;
import java.util.List;

/**
 * Wave 9-3 bounded intra-method join/loop regions.
 *
 * <p>Pure static analysis over JSTG for the {@link Codegen} local-join
 * lowering: a bounded, non-recursive {@code let-no-escape} join group whose
 * jumps all stay in the current JVM method is emitted with ClassFile
 * {@code Label}s and dedicated JVM locals instead of a block method. This
 * class owns the shape/node/jump analysis; {@link Codegen} owns budgets that
 * need per-method state plus all bytecode emission.
 *
 * <p>Soundness contract (see {@code Codegen#tryInlineRegion}): the region
 * commits atomically. Every jump to the join key must sit in a same-method
 * tail position: the walk below descends through case alternatives only when
 * the case provably dispatches in the current method (primitive, multi, or
 * no-enter dispatches), through {@code let} bodies, and never through closure
 * bodies or outlining scrutinee/call positions. A mentioning case with any
 * other dispatch shape rejects the region outright, so no child block method
 * can ever reference the region's method-local label. Any binder shadowing
 * the join key rejects the region, so a same-named inner reference can never
 * be mistaken for a region jump.
 */
final class Wave9Region {
  private Wave9Region() {}

  /** Per-region AST node budget: keeps the inlined copy far under C2/method limits. */
  static final int MAX_REGION_NODES = 120;
  /**
   * Wave 9-3 tier-2 duplication budget: an algebraic case whose alternatives
   * need blocks may still take the evaluated-scrutinee fast path when its
   * whole subtree is this small. Both copies stay inline in their own
   * methods, so no block is ever shared or duplicated across methods.
   */
  static final int MAX_SHARED_NODES = 48;

  /**
   * Whether {@code let} has the structural shape of one inline region: a
   * single non-recursive no-escape join with single-representation formals.
   */
  static boolean isInlineCandidate(LetE let) {
    if (!let.noEscape() || let.rec() || let.binds().size() != 1) {
      return false;
    }
    if (!(let.binds().get(0).rhs() instanceof Closure cl)) {
      return false;
    }
    // B3 Compiler Support Perf: indexed scan, no per-call iterator.
    List<Binder> formals = cl.args();
    for (int i = 0, n = formals.size(); i < n; i++) {
      Binder a = formals.get(i);
      if (!Codegen.isVoidFormal(a) && a.reps().size() != 1) {
        return false;
      }
    }
    return true;
  }

  /**
   * Conservative transitive node count of {@code e}. Returns {@code budget +
   * 1} as soon as the count exceeds {@code budget} or the walk exceeds 32
   * levels (fail-closed). Counts every node including closure bodies, so the
   * result upper-bounds the bytecode any inline copy can add.
   */
  static int countNodesFull(Expr e, int budget) {
    return countNodesFull(e, budget, 0);
  }

  private static int countNodesFull(Expr e, int budget, int depth) {
    if (depth > 32) {
      return budget + 1;
    }
    int n = 1;
    if (n > budget) {
      return budget + 1;
    }
    switch (e) {
      case LitE ignored -> {}
      case App a -> n += a.args().size();
      case ConE c -> n += c.args().size();
      case OpE op -> n += op.args().size();
      case TickE t -> n += countNodesFull(t.body(), budget - n, depth + 1);
      case LetE l -> {
        n += l.binds().size();
        // B3 Compiler Support Perf: indexed scan, no per-node iterator.
        List<Jstg.Bind> binds = l.binds();
        for (int i = 0, m = binds.size(); i < m; i++) {
          var b = binds.get(i);
          if (b.rhs() instanceof ConRhs con) {
            n += 1 + con.args().size();
          } else if (b.rhs() instanceof Closure cl) {
            n += 1 + cl.free().size() + cl.args().size();
            n += countNodesFull(cl.body(), budget - n, depth + 1);
          }
          if (n > budget) {
            return budget + 1;
          }
        }
        n += countNodesFull(l.body(), budget - n, depth + 1);
      }
      case CaseE c -> {
        n += 1 + c.alts().size();
        n += countNodesFull(c.scrut(), budget - n, depth + 1);
        List<Alt> alts = c.alts();
        for (int i = 0, m = alts.size(); i < m; i++) {
          Alt a = alts.get(i);
          n += a.binders().size();
          n += countNodesFull(a.rhs(), budget - n, depth + 1);
          if (n > budget) {
            return budget + 1;
          }
        }
      }
    }
    return n;
  }

  /*
   * Note [B3 bridge admission allocation]
   * ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
   * The mention scans below walk binders, alternatives, and free sets
   * with indexed loops instead of streams, so region analysis allocates
   * no lambdas, optionals, or spliterators per call. Accepted and refused
   * shapes are unchanged.
   */

  /*
   * Note [B3 Compiler Support Perf]
   * ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
   * Hot-path allocation discipline for the compiler support lane
   * (FrameBridge / PlanBridge / PlanCollectionBridge / Primops /
   * LocalFunctions / Wave9Region / Main driver helpers /
   * SourceDriver / SelfHostedBootstrapDriver / RefusalHistogram):
   * every scan in this file uses indexed loops (no streams,
   * lambdas, or per-node iterators). Accepted and refused shapes
   * are unchanged.
   */
  /** Whether any subterm of {@code e} names {@code key} (jump target or value use). */
  static boolean mentions(Expr e, String key) {
    return switch (e) {
      case LitE ignored -> false;
      case App a -> a.fun().key().equals(key) || argsMention(a.args(), key);
      case ConE c -> argsMention(c.args(), key);
      case OpE op -> argsMention(op.args(), key);
      case TickE t -> mentions(t.body(), key);
      case CaseE c -> mentions(c.scrut(), key) || altsMention(c, key);
      case LetE l -> bindsMention(l, key) || mentions(l.body(), key);
    };
  }

  private static boolean altsMention(CaseE c, String key) {
    var alts = c.alts();
    for (int i = 0, n = alts.size(); i < n; i++) {
      if (mentions(alts.get(i).rhs(), key)) {
        return true;
      }
    }
    return false;
  }

  private static boolean bindsMention(LetE l, String key) {
    var binds = l.binds();
    for (int i = 0, n = binds.size(); i < n; i++) {
      if (switch (binds.get(i).rhs()) {
        case ConRhs con -> argsMention(con.args(), key);
        case Closure cl -> freeMention(cl, key)
            || formalsMention(cl, key)
            || mentions(cl.body(), key);
      }) {
        return true;
      }
    }
    return false;
  }

  private static boolean freeMention(Closure cl, String key) {
    var free = cl.free();
    for (int i = 0, n = free.size(); i < n; i++) {
      if (free.get(i).key().equals(key)) {
        return true;
      }
    }
    return false;
  }

  private static boolean formalsMention(Closure cl, String key) {
    var args = cl.args();
    for (int i = 0, n = args.size(); i < n; i++) {
      if (args.get(i).id().key().equals(key)) {
        return true;
      }
    }
    return false;
  }

  private static boolean argsMention(List<Arg> args, String key) {
    for (int i = 0, n = args.size(); i < n; i++) {
      if (args.get(i) instanceof VarArg va && va.id().key().equals(key)) {
        return true;
      }
    }
    return false;
  }

  /**
   * Structural plan for one inline-region candidate, or {@code null} when the
   * shape, the node budget, a mentioning non-inline case, a mentioning
   * outlining scrutinee, or the let-spill budget refuses it.
   *
   * <p>Every mentioning case dispatches inline unconditionally ({@code prim},
   * {@code multi}, or no-enter); any other mentioning case refuses the region
   * outright. {@link #tCount} counts every algebraic/polymorphic case needing
   * a dispatch decision in the region, which bounds the shared inline-split
   * budget the commit checks. {@link #maxChildLetDepth} bounds the nested
   * {@code LetE} depth inside the region for the spill-budget gate in
   * {@code Codegen#tryInlineRegion}.
   */
  record RegionPlan(
      LetE let, String key, Closure closure, int tCount, int nodeTotal, int maxChildLetDepth) {}

  /** Structural analysis; the caller adds the method-state budgets. */
  static RegionPlan analyze(LetE let) {
    if (!isInlineCandidate(let)) {
      return null;
    }
    Closure cl = (Closure) let.binds().get(0).rhs();
    String key = let.binds().get(0).binder().id().key();
    int bodyNodes = countNodesFull(let.body(), MAX_REGION_NODES);
    if (bodyNodes > MAX_REGION_NODES) {
      return null;
    }
    int rhsNodes = countNodesFull(cl.body(), MAX_REGION_NODES - bodyNodes);
    if (rhsNodes > MAX_REGION_NODES - bodyNodes) {
      return null;
    }
    List<CaseE> all = new ArrayList<>();
    collectAll(let.body(), all);
    collectAll(cl.body(), all);
    int tCount = 0;
    // B3 Compiler Support Perf: indexed scan, no per-call iterator.
    for (int i = 0, n = all.size(); i < n; i++) {
      CaseE c = all.get(i);
      String t = c.altType().t();
      if ((t.equals("alg") || t.equals("poly")) && !Codegen.noEnterCaseForRegion(c)) {
        tCount++;
      }
      if (mentionsCase(c, key)) {
        // P1: an algebraic/polymorphic case that would outline (the
        // evaluated-scrutinee fast path plus an enterThenCase slow copy in
        // a block method) must never mention the join, and every mentioning
        // scrutinee — primitive, multi, algebraic, or polymorphic — must
        // itself emit block-free.
        boolean autoInline =
            t.equals("prim") || t.equals("multi") || Codegen.noEnterCaseForRegion(c);
        if (!autoInline || !trivialScrutinee(c, key)) {
          return null;
        }
      }
    }
    int maxChild = Math.max(maxLetDepth(let.body(), 0), maxLetDepth(cl.body(), 0));
    return new RegionPlan(let, key, cl, tCount, bodyNodes + rhsNodes, maxChild);
  }

  /** Every case mentioning {@code key} in its alternatives (any alternative type). */
  static List<CaseE> mentioningCases(RegionPlan plan) {
    List<CaseE> out = new ArrayList<>();
    collectMentioning(plan.let().body(), plan.key(), out);
    collectMentioning(plan.closure().body(), plan.key(), out);
    return out;
  }

  private static void collectMentioning(Expr e, String key, List<CaseE> out) {
    switch (e) {
      case LitE ignored -> {}
      case App ignored -> {}
      case ConE ignored -> {}
      case OpE ignored -> {}
      case TickE t -> collectMentioning(t.body(), key, out);
      case CaseE c -> {
        if (mentionsCase(c, key)) {
          out.add(c);
        }
        collectMentioning(c.scrut(), key, out);
        List<Alt> alts = c.alts();
        for (int i = 0, n = alts.size(); i < n; i++) {
          collectMentioning(alts.get(i).rhs(), key, out);
        }
      }
      case LetE l -> {
        List<Jstg.Bind> binds = l.binds();
        for (int i = 0, n = binds.size(); i < n; i++) {
          var b = binds.get(i);
          if (b.rhs() instanceof Closure cl) {
            collectMentioning(cl.body(), key, out);
          }
        }
        collectMentioning(l.body(), key, out);
      }
    }
  }

  /**
   * Conservative bound on nested {@code LetE} depth under {@code e}. Counts
   * every {@code let}, including ones inside nested closure bodies (those
   * outline into fresh block methods, so this only ever over-refuses). Past
   * 32 levels it fails closed with a depth no spill budget can admit.
   */
  private static int maxLetDepth(Expr e, int depth) {
    if (depth > 32) {
      return 1_000;
    }
    return switch (e) {
      case LitE ignored -> 0;
      case App ignored -> 0;
      case ConE ignored -> 0;
      case OpE ignored -> 0;
      case TickE t -> maxLetDepth(t.body(), depth + 1);
      case CaseE c -> {
        int m = maxLetDepth(c.scrut(), depth + 1);
        List<Alt> alts = c.alts();
        for (int i = 0, n = alts.size(); i < n; i++) {
          m = Math.max(m, maxLetDepth(alts.get(i).rhs(), depth + 1));
        }
        yield m;
      }
      case LetE l -> {
        int m = maxLetDepth(l.body(), depth + 1);
        List<Jstg.Bind> binds = l.binds();
        for (int i = 0, n = binds.size(); i < n; i++) {
          var b = binds.get(i);
          if (b.rhs() instanceof Closure cl) {
            m = Math.max(m, maxLetDepth(cl.body(), depth + 1));
          }
        }
        yield 1 + m;
      }
    };
  }

  private static boolean mentionsCase(CaseE c, String key) {
    // B3 Compiler Support Perf: indexed scan, no per-call iterator.
    List<Alt> alts = c.alts();
    for (int i = 0, n = alts.size(); i < n; i++) {
      if (mentions(alts.get(i).rhs(), key)) {
        return true;
      }
    }
    return false;
  }

  /**
   * Whether the scrutinee of a mentioning case provably emits without a
   * resume block that would re-emit the mentioning alternatives from another
   * method: a nullary application (local deliver or static load), a
   * constructor or literal, an inline primop over flat arguments, or a tick
   * around one of those. Anything else (calls, lets, cases, block primops,
   * foreign calls) refuses. The scrutinee must also never name the join key,
   * even as a value.
   */
  static boolean trivialScrutinee(CaseE c, String key) {
    return trivialScrutinee(c.scrut(), key, 0);
  }

  private static boolean trivialScrutinee(Expr e, String key, int depth) {
    if (depth > 32) {
      return false;
    }
    return switch (e) {
      case LitE ignored -> true;
      case ConE c -> !argsMention(c.args(), key);
      case App a -> a.args().isEmpty() && !a.fun().key().equals(key);
      case OpE op -> Codegen.inlineOpForRegion(op) && !argsMention(op.args(), key);
      case TickE t -> trivialScrutinee(t.body(), key, depth + 1);
      default -> false;
    };
  }

  /** Jump positions: count of region jumps, or refusal. */
  record JumpCheck(int jumps, boolean ok) {}

  /**
   * Verify every jump to the region key sits in a same-method tail position.
   * Alternatives of a mentioning case keep the current method only when the
   * case dispatches inline unconditionally (primitive, multi, or no-enter);
   * any other mentioning alternative is checked as cross-method, which fails
   * on the join reference ({@link #analyze} already refuses such plans, so
   * this is fail-closed defence in depth). A mentioning case whose scrutinee
   * can outline also refuses. Closure bodies and scrutinee positions are
   * always cross-method. Any binder shadowing the join key refuses, so an
   * inner same-named reference can never alias a region jump.
   */
  static JumpCheck checkJumps(RegionPlan plan) {
    int[] jumps = new int[1];
    if (!walk(plan.let().body(), plan.key(), true, true, true, jumps)) {
      return new JumpCheck(0, false);
    }
    if (!walk(plan.closure().body(), plan.key(), true, true, false, jumps)) {
      return new JumpCheck(0, false);
    }
    return new JumpCheck(jumps[0], true);
  }

  private static boolean walk(
      Expr e, String key, boolean tail, boolean same, boolean count, int[] jumps) {
    return switch (e) {
      case LitE ignored -> true;
      case App a -> {
        if (a.fun().key().equals(key)) {
          if (!tail || !same || !count) {
            yield false;
          }
          jumps[0]++;
        }
        yield !argsMention(a.args(), key);
      }
      case ConE c -> !argsMention(c.args(), key);
      case OpE op -> !argsMention(op.args(), key);
      case TickE t -> walk(t.body(), key, tail, same, count, jumps);
      case CaseE c -> {
        if (bindsKey(c.binder(), key)) {
          yield false;
        }
        List<Alt> walkAlts = c.alts();
        for (int i = 0, n = walkAlts.size(); i < n; i++) {
          if (bindsKey(walkAlts.get(i).binders(), key)) {
            yield false;
          }
        }
        if (!walk(c.scrut(), key, false, same, false, jumps)) {
          yield false;
        }
        boolean sameAlts = same;
        if (mentionsCase(c, key)) {
          String t = c.altType().t();
          boolean autoInline =
              t.equals("prim") || t.equals("multi") || Codegen.noEnterCaseForRegion(c);
          if (!autoInline) {
            sameAlts = false;
          }
          if (!trivialScrutinee(c, key)) {
            yield false;
          }
        }
        for (int i = 0, n = walkAlts.size(); i < n; i++) {
          if (!walk(walkAlts.get(i).rhs(), key, tail, sameAlts, count, jumps)) {
            yield false;
          }
        }
        yield true;
      }
      case LetE l -> {
        List<Jstg.Bind> walkBinds = l.binds();
        for (int i = 0, n = walkBinds.size(); i < n; i++) {
          var b = walkBinds.get(i);
          if (bindsKey(List.of(b.binder()), key)) {
            yield false;
          }
          if (b.rhs() instanceof ConRhs con) {
            if (argsMention(con.args(), key)) {
              yield false;
            }
          } else if (b.rhs() instanceof Closure cl) {
            if (formalsMention(cl, key) || freeMention(cl, key)) {
              yield false;
            }
            if (!walk(cl.body(), key, false, false, false, jumps)) {
              yield false;
            }
          }
        }
        yield walk(l.body(), key, tail, same, count, jumps);
      }
    };
  }

  private static boolean bindsKey(Binder b, String key) {
    return b.id().key().equals(key);
  }

  private static boolean bindsKey(List<Binder> binders, String key) {
    for (int i = 0, n = binders.size(); i < n; i++) {
      if (bindsKey(binders.get(i), key)) {
        return true;
      }
    }
    return false;
  }

  /** Case shapes with call-bearing alternatives that fit the tier-2 duplication budget. */
  static boolean smallDuplicate(CaseE c) {
    return countNodesFull(c, MAX_SHARED_NODES) <= MAX_SHARED_NODES;
  }

  /** Every case in {@code e} (any alternative type, any position, any nesting). */
  private static void collectAll(Expr e, List<CaseE> out) {
    switch (e) {
      case LitE ignored -> {}
      case App ignored -> {}
      case ConE ignored -> {}
      case OpE ignored -> {}
      case TickE t -> collectAll(t.body(), out);
      case CaseE c -> {
        out.add(c);
        collectAll(c.scrut(), out);
        List<Alt> allAlts = c.alts();
        for (int i = 0, n = allAlts.size(); i < n; i++) {
          collectAll(allAlts.get(i).rhs(), out);
        }
      }
      case LetE l -> {
        List<Jstg.Bind> allBinds = l.binds();
        for (int i = 0, n = allBinds.size(); i < n; i++) {
          var b = allBinds.get(i);
          if (b.rhs() instanceof Closure cl) {
            collectAll(cl.body(), out);
          }
        }
        collectAll(l.body(), out);
      }
    }
  }
}
