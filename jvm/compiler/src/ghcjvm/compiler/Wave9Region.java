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
import java.util.HashSet;
import java.util.List;
import java.util.Set;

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
 * no-enter dispatches, or a caller-approved covered case), through {@code let}
 * bodies, and never through closure bodies or outlining scrutinee/call
 * positions. A covered case that would outline rejects the region, so no child
 * block method can ever reference the region's method-local label. Any binder
 * shadowing the join key rejects the region, so a same-named inner reference
 * can never be mistaken for a region jump.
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
    for (Binder a : cl.args()) {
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
        for (var b : l.binds()) {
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
        for (Alt a : c.alts()) {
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

  /** Whether any subterm of {@code e} names {@code key} (jump target or value use). */
  static boolean mentions(Expr e, String key) {
    return switch (e) {
      case LitE ignored -> false;
      case App a -> a.fun().key().equals(key) || argsMention(a.args(), key);
      case ConE c -> argsMention(c.args(), key);
      case OpE op -> argsMention(op.args(), key);
      case TickE t -> mentions(t.body(), key);
      case CaseE c -> mentions(c.scrut(), key)
          || c.alts().stream().anyMatch(a -> mentions(a.rhs(), key));
      case LetE l -> l.binds().stream().anyMatch(b -> switch (b.rhs()) {
        case ConRhs con -> argsMention(con.args(), key);
        case Closure cl -> cl.free().stream().anyMatch(v -> v.key().equals(key))
            || cl.args().stream().anyMatch(a -> a.id().key().equals(key))
            || mentions(cl.body(), key);
      }) || mentions(l.body(), key);
    };
  }

  private static boolean argsMention(List<Arg> args, String key) {
    for (Arg a : args) {
      if (a instanceof VarArg va && va.id().key().equals(key)) {
        return true;
      }
    }
    return false;
  }

  /** Every algebraic/polymorphic case in {@code e} (any position, any nesting). */
  static List<CaseE> algPolyCases(Expr e) {
    List<CaseE> out = new ArrayList<>();
    collectAlgPoly(e, out);
    return out;
  }

  /**
   * Structural plan for one inline-region candidate, or {@code null} when the
   * shape, the node budget, or a mentioning scrutinee refuses it.
   *
   * <p>{@link #gated} holds the mentioning algebraic/polymorphic cases that
   * need a caller-approved same-method dispatch (the dynamic cover); every
   * other mentioning case dispatches inline unconditionally. {@link #tCount}
   * counts every algebraic/polymorphic case needing a dispatch decision in the
   * region, which bounds the shared inline-split budget the commit checks.
   */
  record RegionPlan(
      LetE let, String key, Closure closure, List<CaseE> gated, int tCount, int nodeTotal) {}

  /** Structural analysis; the caller adds the dynamic cover and budgets. */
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
    List<CaseE> gated = new ArrayList<>();
    int tCount = 0;
    for (Expr root : List.of(let.body(), cl.body())) {
      for (CaseE c : algPolyCases(root)) {
        if (Codegen.noEnterCaseForRegion(c)) {
          continue;
        }
        tCount++;
        if (mentionsCase(c, key) && !trivialScrutinee(c, key)) {
          return null;
        }
        if (mentionsCase(c, key)) {
          gated.add(c);
        }
      }
    }
    return new RegionPlan(let, key, cl, List.copyOf(gated), tCount, bodyNodes + rhsNodes);
  }

  private static boolean mentionsCase(CaseE c, String key) {
    for (Alt a : c.alts()) {
      if (mentions(a.rhs(), key)) {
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
   * case dispatches inline unconditionally (primitive, multi, or no-enter) or
   * belongs to {@code covered}; any other mentioning alternative is checked
   * as cross-method, which fails on the join reference. Closure bodies and
   * scrutinee positions are always cross-method. Any binder shadowing the
   * join key refuses, so an inner same-named reference can never alias a
   * region jump.
   */
  static JumpCheck checkJumps(RegionPlan plan, Set<CaseE> covered) {
    Set<CaseE> cover = covered == null ? Set.of() : covered;
    int[] jumps = new int[1];
    if (!walk(plan.let().body(), plan.key(), true, true, true, cover, jumps)) {
      return new JumpCheck(0, false);
    }
    if (!walk(plan.closure().body(), plan.key(), true, true, false, cover, jumps)) {
      return new JumpCheck(0, false);
    }
    return new JumpCheck(jumps[0], true);
  }

  private static boolean walk(
      Expr e, String key, boolean tail, boolean same, boolean count,
      Set<CaseE> covered, int[] jumps) {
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
      case TickE t -> walk(t.body(), key, tail, same, count, covered, jumps);
      case CaseE c -> {
        if (bindsKey(c.binder(), key)) {
          yield false;
        }
        for (Alt a : c.alts()) {
          if (bindsKey(a.binders(), key)) {
            yield false;
          }
        }
        if (!walk(c.scrut(), key, false, same, false, covered, jumps)) {
          yield false;
        }
        boolean sameAlts = same;
        if (mentionsCase(c, key)) {
          String t = c.altType().t();
          boolean autoInline =
              t.equals("prim") || t.equals("multi") || Codegen.noEnterCaseForRegion(c);
          if (!autoInline && !covered.contains(c)) {
            sameAlts = false;
          }
        }
        for (Alt a : c.alts()) {
          if (!walk(a.rhs(), key, tail, sameAlts, count, covered, jumps)) {
            yield false;
          }
        }
        yield true;
      }
      case LetE l -> {
        for (var b : l.binds()) {
          if (bindsKey(List.of(b.binder()), key)) {
            yield false;
          }
          if (b.rhs() instanceof ConRhs con) {
            if (argsMention(con.args(), key)) {
              yield false;
            }
          } else if (b.rhs() instanceof Closure cl) {
            for (Binder f : cl.args()) {
              if (f.id().key().equals(key)) {
                yield false;
              }
            }
            if (cl.free().stream().anyMatch(v -> v.key().equals(key))) {
              yield false;
            }
            if (!walk(cl.body(), key, false, false, false, covered, jumps)) {
              yield false;
            }
          }
        }
        yield walk(l.body(), key, tail, same, count, covered, jumps);
      }
    };
  }

  private static boolean bindsKey(Binder b, String key) {
    return b.id().key().equals(key);
  }

  private static boolean bindsKey(List<Binder> binders, String key) {
    for (Binder b : binders) {
      if (bindsKey(b, key)) {
        return true;
      }
    }
    return false;
  }

  /** Case shapes with call-bearing alternatives that fit the tier-2 duplication budget. */
  static boolean smallDuplicate(CaseE c) {
    return countNodesFull(c, MAX_SHARED_NODES) <= MAX_SHARED_NODES;
  }

  /** The dynamic cover for a plan: exactly its gated cases. */
  static Set<CaseE> coverFor(RegionPlan plan) {
    return new HashSet<>(plan.gated());
  }

  private static void collectAlgPoly(Expr e, List<CaseE> out) {
    switch (e) {
      case LitE ignored -> {}
      case App ignored -> {}
      case ConE ignored -> {}
      case OpE ignored -> {}
      case TickE t -> collectAlgPoly(t.body(), out);
      case CaseE c -> {
        String t = c.altType().t();
        if (t.equals("alg") || t.equals("poly")) {
          out.add(c);
        }
        collectAlgPoly(c.scrut(), out);
        for (Alt a : c.alts()) {
          collectAlgPoly(a.rhs(), out);
        }
      }
      case LetE l -> {
        for (var b : l.binds()) {
          if (b.rhs() instanceof Closure cl) {
            collectAlgPoly(cl.body(), out);
          }
        }
        collectAlgPoly(l.body(), out);
      }
    }
  }
}
