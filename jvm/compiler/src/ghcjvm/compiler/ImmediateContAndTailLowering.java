// SPDX-License-Identifier: Apache-2.0
package ghcjvm.compiler;

import ghcjvm.compiler.Jstg.Alt;
import ghcjvm.compiler.Jstg.App;
import ghcjvm.compiler.Jstg.Bind;
import ghcjvm.compiler.Jstg.CaseE;
import ghcjvm.compiler.Jstg.Closure;
import ghcjvm.compiler.Jstg.ConE;
import ghcjvm.compiler.Jstg.Expr;
import ghcjvm.compiler.Jstg.LetE;
import ghcjvm.compiler.Jstg.LitE;
import ghcjvm.compiler.Jstg.OpE;
import ghcjvm.compiler.Jstg.Rep;
import ghcjvm.compiler.Jstg.TickE;
import java.util.List;
import java.util.Set;

/**
 * Wave 22A promotion of the proven ISO-02a winner (ADR 0012 sections 3-4).
 *
 * <p>Depth-bounded direct cross-function tail calls: a known
 * {@code $direct}-capable cross-function tail call {@code f -> g} invokes
 * the callee's {@code $direct} entry directly on the Java stack while
 * {@link ghcjvm.rts.Fiber#tryEnterBoundedTail} grants budget and fuel,
 * falling back to the exact {@code Abi.CONTINUE} bounce otherwise. The
 * budget number itself is RTS-owned ({@link
 * ghcjvm.rts.Capability#TAIL_BUDGET}, resolved from the same property
 * name and clamped to {@value #TAIL_BUDGET_MIN}..{@value
 * #TAIL_BUDGET_MAX}); this class exposes a clamped reader so checks can
 * assert compiler/runtime agreement.
 *
 * <p>Enabled by default; kill switch {@code
 * -Dghcjvm.codegen.boundedDirectTail=false}. The tail budget rides
 * {@code -Dghcjvm.codegen.tailBudget} (default 24).
 *
 * <p>ISO-02b ({@code immediateReturnCont}) rejoins in Wave 22C behind a
 * strict size gate: the isolated A/B showed ~1.7x slower {@code tak} from
 * continuation-duplication code bloat vs C2 inlining, so only tiny
 * single-alternative scalar/unbox continuations inline (see {@link
 * #immediateReturnEligible}).
 */
public final class ImmediateContAndTailLowering {
  private ImmediateContAndTailLowering() {}

  /**
   * Immediate-return continuation bypass (Wave 22C default true). On an
   * immediate {@code Abi.RETURN} from a bounded {@code $direct} non-tail
   * call, pop the pushed continuation frame and continue straight-line
   * into a tiny inlined continuation instead of dispatching through
   * {@code bReturn}. Gated by {@link #immediateReturnEligible} so
   * recursive multi-call functions see zero bytecode blowup.
   */
  public static final String IMMEDIATE_RETURN_CONT_PROPERTY = "ghcjvm.codegen.immediateReturnCont";

  /** Depth-bounded direct cross-function tail calls (default true). */
  public static final String BOUNDED_DIRECT_TAIL_PROPERTY = "ghcjvm.codegen.boundedDirectTail";

  /** Shared budget property (RTS-resolved; compiler clamps identically). */
  public static final String TAIL_BUDGET_PROPERTY = "ghcjvm.codegen.tailBudget";

  /** Default budget: at most this many nested direct tail frames per dispatch excursion. */
  public static final int TAIL_BUDGET_DEFAULT = 24;

  /** Minimum budget (matches {@code Fiber.MAX_DIRECT_DEPTH} headroom practice). */
  public static final int TAIL_BUDGET_MIN = 16;

  /** Maximum budget (keeps {@code 32 * <frame>} inside small Java stacks). */
  public static final int TAIL_BUDGET_MAX = 32;

  /** Whether known tail calls may invoke {@code $direct} entries directly. */
  public static boolean boundedDirectTail() {
    return Boolean.parseBoolean(
        System.getProperty(BOUNDED_DIRECT_TAIL_PROPERTY, "true"));
  }

  /** Whether tiny immediate-return continuations may inline (default true). */
  public static boolean immediateReturnCont() {
    return Boolean.parseBoolean(
        System.getProperty(IMMEDIATE_RETURN_CONT_PROPERTY, "true"));
  }

  /**
   * Wave 32D: loop-body return inlining (default true). In a self-tail-recursive
   * loop (or a multi-function SCC loop), a non-tail call whose continuation is
   * a short chain of single-alternative cases ending in the loop backedge may
   * inline straight-line, so sequential sibling calls in a loop body all reach
   * the backedge with zero {@code bReturn} exits. Kill switch {@code
   * -Dghcjvm.codegen.loopReturnInline=false}.
   */
  public static final String LOOP_RETURN_INLINE_PROPERTY = "ghcjvm.codegen.loopReturnInline";

  /** Maximum single-alternative case layers in a loop-inline continuation. */
  static final int LOOP_RETURN_MAX_LAYERS = 4;

  /** Maximum AST nodes in a loop-inline continuation (no double counting). */
  static final int LOOP_RETURN_MAX_NODES = 56;

  /** Maximum sibling loop inlines per method (bounds nested duplication). */
  static final int LOOP_RETURN_MAX_INLINE = 6;

  /** Whether loop-body return continuations may inline (default true). */
  public static boolean loopReturnInline() {
    return Boolean.parseBoolean(
        System.getProperty(LOOP_RETURN_INLINE_PROPERTY, "true"));
  }

  /**
   * Wave 32D {@code tak} guard: true when {@code e} contains a non-tail call
   * to a loop member. An {@link App} targeting {@code loopKeys} is allowed
   * only in tail position (the terminal backedge); the same call as a
   * scrutinee, an argument, or inside a let-bound closure body (non-tail)
   * refuses, so 3-way recursive functions like {@code tak} never loop-inline.
   * Arguments are {@link ghcjvm.compiler.Jstg.VarArg}/{@link
   * ghcjvm.compiler.Jstg.LitArg} leaves; operators, constructors, and literals
   * carry no calls.
   */
  static boolean hasSelfNonTailApp(Expr e, boolean inTail, Set<String> loopKeys) {
    if (e == null || loopKeys == null || loopKeys.isEmpty()) {
      return false;
    }
    if (e instanceof App a) {
      return !inTail && a.fun() != null && loopKeys.contains(a.fun().key());
    }
    if (e instanceof CaseE c) {
      if (hasSelfNonTailApp(c.scrut(), false, loopKeys)) {
        return true;
      }
      for (Alt alt : c.alts()) {
        if (hasSelfNonTailApp(alt.rhs(), inTail, loopKeys)) {
          return true;
        }
      }
      return false;
    }
    if (e instanceof LetE l) {
      for (Bind b : l.binds()) {
        if (b.rhs() instanceof Closure cl) {
          if (hasSelfNonTailApp(cl.body(), false, loopKeys)) {
            return true;
          }
        }
      }
      return hasSelfNonTailApp(l.body(), inTail, loopKeys);
    }
    if (e instanceof TickE t) {
      return hasSelfNonTailApp(t.body(), inTail, loopKeys);
    }
    return false;
  }

  /**
   * Wave 22C (ISO-02b) strict size gate: at most {@value
   * #IMMEDIATE_RETURN_MAX_NODES} AST nodes. Counts every node in the case
   * tree transitively (closure bodies included, so the walk can never
   * under-count what an inliner keeps inline); returns {@code budget + 1}
   * as soon as the count exceeds {@code budget} or the walk nests past 32
   * levels (fail-closed, no overflow: children charge the remaining
   * budget, so the sentinel propagates unchanged).
   */
  static final int IMMEDIATE_RETURN_MAX_NODES = 8;

  /**
   * True when a non-tail call's continuation may bypass {@code bReturn}
   * and inline straight-line after an immediate {@code Abi.RETURN}. All
   * must hold (fail closed): the continuation resumes a single
   * {@code Scrut} layer over a tail, the case has exactly one
   * alternative, every delivered result rides a scalar (unboxed word)
   * lane, and the whole case tree is at most {@value
   * #IMMEDIATE_RETURN_MAX_NODES} AST nodes. Multi-alternative dispatches
   * and recursive multi-call shapes (such as {@code tak}'s nested
   * continuations) refuse, so they keep the exact legacy path with zero
   * bytecode blowup.
   */
  static boolean immediateReturnEligible(CaseE c, boolean outerIsTail, List<Rep> results) {
    if (c == null || !outerIsTail) {
      return false;
    }
    if (c.alts().size() != 1) {
      return false;
    }
    for (Rep r : results) {
      if (r.isRef()) {
        return false;
      }
    }
    return astNodes(c, IMMEDIATE_RETURN_MAX_NODES) <= IMMEDIATE_RETURN_MAX_NODES;
  }

  /**
   * Wave 32B slice 3a: size gate for an unknown-callee immediate-return
   * continuation. Admits exactly the {@link #immediateReturnEligible} shape
   * (single alternative, at most 12 AST nodes) for scalar (unboxed word)
   * results, plus the single-reference constructor-unboxing shape (exactly
   * one {@link Rep#isRef} result). Multi-alternative dispatches and larger
   * trees refuse, so they keep the exact legacy path.
   */
  static boolean unknownReturnInlineEligible(CaseE c, boolean outerIsTail, List<Rep> results) {
    if (c == null || !outerIsTail) {
      return false;
    }
    if (c.alts().size() != 1) {
      return false;
    }
    boolean allScalar = true;
    for (Rep r : results) {
      if (r.isRef()) {
        allScalar = false;
        break;
      }
    }
    boolean singleRef = results.size() == 1 && results.get(0).isRef();
    if (!allScalar && !singleRef) {
      return false;
    }
    return astNodes(c, 12) <= 12;
  }

  /** Bounded AST node count for {@link #immediateReturnEligible}. */
  static int astNodes(Expr e, int budget) {
    return astNodes(e, budget, 0);
  }

  private static int astNodes(Expr e, int budget, int depth) {
    if (e == null || depth > 32) {
      return budget + 1;
    }
    int n = 1;
    if (n > budget) {
      return budget + 1;
    }
    if (e instanceof App a) {
      n += a.args().size();
    } else if (e instanceof ConE c) {
      n += c.args().size();
    } else if (e instanceof OpE op) {
      n += op.args().size();
    } else if (e instanceof TickE t) {
      n += astNodes(t.body(), budget - n, depth + 1);
    } else if (e instanceof LetE l) {
      n += l.binds().size();
      if (n > budget) {
        return budget + 1;
      }
      for (Bind b : l.binds()) {
        if (b.rhs() instanceof Closure cl) {
          n += 1 + cl.args().size();
          if (n > budget) {
            return budget + 1;
          }
          n += astNodes(cl.body(), budget - n, depth + 1);
        } else {
          n += 1;
        }
        if (n > budget) {
          return budget + 1;
        }
      }
      n += astNodes(l.body(), budget - n, depth + 1);
    } else if (e instanceof CaseE c) {
      n += astNodes(c.scrut(), budget - n, depth + 1);
      if (n > budget) {
        return budget + 1;
      }
      for (Alt a : c.alts()) {
        n += 1 + a.binders().size();
        if (n > budget) {
          return budget + 1;
        }
        n += astNodes(a.rhs(), budget - n, depth + 1);
        if (n > budget) {
          return budget + 1;
        }
      }
    } else if (!(e instanceof LitE)) {
      // Unknown future shape: fail closed.
      return budget + 1;
    }
    return n > budget ? budget + 1 : n;
  }

  /**
   * Effective tail budget: the {@code ghcjvm.codegen.tailBudget} property
   * (default 24), clamped to [{@value #TAIL_BUDGET_MIN}, {@value
   * #TAIL_BUDGET_MAX}]. Unparsable values fall back to the default rather
   * than refusing the build; out-of-range values clamp. The runtime budget
   * ({@link ghcjvm.rts.Capability#TAIL_BUDGET}) resolves identically.
   */
  public static int tailBudget() {
    int v = TAIL_BUDGET_DEFAULT;
    try {
      v = Integer.parseInt(System.getProperty(TAIL_BUDGET_PROPERTY, "24").trim());
    } catch (NumberFormatException | NullPointerException ignored) {
      v = TAIL_BUDGET_DEFAULT;
    }
    return Math.min(TAIL_BUDGET_MAX, Math.max(TAIL_BUDGET_MIN, v));
  }
}
