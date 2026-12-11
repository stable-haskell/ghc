// SPDX-License-Identifier: Apache-2.0
package ghcjvm.compiler;

import ghcjvm.compiler.Jstg.Alt;
import ghcjvm.compiler.Jstg.App;
import ghcjvm.compiler.Jstg.Bind;
import ghcjvm.compiler.Jstg.CaseE;
import ghcjvm.compiler.Jstg.Closure;
import ghcjvm.compiler.Jstg.ConE;
import ghcjvm.compiler.Jstg.ConRhs;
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
 * <p>Committed on (Wave 22A graduate; no kill switch). The tail budget rides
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

  /*
   * Immediate-return continuation bypass (Wave 22C graduate, committed on).
   * On an immediate {@code Abi.RETURN} from a bounded {@code $direct}
   * non-tail call, pop the pushed continuation frame and continue
   * straight-line into a tiny inlined continuation instead of dispatching
   * through {@code bReturn}. Gated by {@link #immediateReturnEligible} so
   * recursive multi-call functions see zero bytecode blowup.
   */
  /* Depth-bounded direct cross-function tail calls (Wave 22A graduate, committed on). */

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
    return true;
  }

  /** Whether tiny immediate-return continuations may inline (committed on). */
  public static boolean immediateReturnCont() {
    return true;
  }

  /*
   * Wave 32D: loop-body return inlining (graduate, committed on). In a
   * self-tail-recursive loop (or a multi-function SCC loop), a non-tail call
   * whose continuation is a short chain of single-alternative cases ending
   * in the loop backedge may inline straight-line, so sequential sibling
   * calls in a loop body all reach the backedge with zero {@code bReturn}
   * exits.
   */

  /**
   * Maximum single-alternative case layers in a loop-inline continuation.
   * w280: tightened 4 -&gt; 3; each extra layer duplicates another case
   * dispatch into the hot worker, and four-deep chains pushed counted
   * loops past Graal's Tier-2 inlining budget. Deeper continuations keep
   * the exact legacy bounce path.
   */
  static final int LOOP_RETURN_MAX_LAYERS = 3;

  /**
   * Maximum AST nodes in a loop-inline continuation (no double counting).
   * w278: tightened 56 -&gt; 40 so duplicated continuations stay inside the
   * Graal inlining budget of the enclosing {@code $direct} worker.
   */
  static final int LOOP_RETURN_MAX_NODES = 40;

  /**
   * Maximum sibling loop inlines per method (bounds nested duplication).
   * w278: tightened 6 -&gt; 3; each inline duplicates its continuation into
   * the hot worker, and six copies pushed workers past Graal's budget.
   */
  static final int LOOP_RETURN_MAX_INLINE = 3;

  /**
   * w279: tighter node budget for a loop-return inline nested inside an
   * already-inlined continuation ({@code inlinedLoopReturns > 0}). The
   * nested copy duplicates into a body that already duplicated once, so
   * it inflates the Graal Tier-2 frame/branch profile quadratically;
   * the first sibling keeps the w278 {@link #LOOP_RETURN_MAX_NODES}.
   */
  static final int LOOP_RETURN_NESTED_MAX_NODES = 24;

  /** AST-node budget for the next loop-return inline at the given nesting. */
  static int loopReturnBudget(int inlinedLoopReturns) {
    return inlinedLoopReturns > 0 ? LOOP_RETURN_NESTED_MAX_NODES : LOOP_RETURN_MAX_NODES;
  }

  /** Whether loop-body return continuations may inline (committed on). */
  public static boolean loopReturnInline() {
    return true;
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
    // Flattened tail spine: tick wrappers and let bodies descend in this
    // loop (a let body inherits the let's tailness; its closure binds are
    // scanned non-tail at each layer) instead of one recursive frame per
    // wrapper. Case alternatives and closure bodies still recurse.
    Expr cur = e;
    while (true) {
      if (cur instanceof TickE t) {
        cur = t.body();
        continue;
      }
      if (cur instanceof LetE l) {
        for (Bind b : l.binds()) {
          if (b.rhs() instanceof Closure cl
              && hasSelfNonTailApp(cl.body(), false, loopKeys)) {
            return true;
          }
        }
        cur = l.body();
        continue;
      }
      break;
    }
    if (cur instanceof App a) {
      return !inTail && a.fun() != null && loopKeys.contains(a.fun().key());
    }
    if (cur instanceof CaseE c) {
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
   *
   * <p>Note [Zero-cost tick continuation accounting]
   *
   * <p>Two honest-counting refinements keep tiny continuations inline
   * without pushing lowered callers over the C2 {@code 325}B {@code
   * FreqInlineSize} budget:
   *
   * <ul>
   *   <li>{@link TickE} wrappers cost zero nodes. Ticks lower
   *   transparently (a {@code prof} tick under profiling attribution;
   *   every other tick is refused by {@code Admission} before
   *   {@code Codegen} runs), so a tick-attributed tiny continuation
   *   emits exactly the bytes its bare tree emits. Charging the wrapper
   *   refused inlines that cost nothing and kept the extra {@code
   *   bReturn} indirection; the inline path is unchanged
   *   (pop-then-deliver), so the {@code finishInlineReturnFrame} join
   *   concern is unaffected. Unlike the selector path (which drops the
   *   body and must refuse {@code prof} ticks), the continuation path
   *   preserves every tick through delivery, so no tick kind refuses
   *   here.
   *   <li>A {@link ConRhs} cell in a {@link LetE} binding counts the
   *   cell plus one node per stored field (previously one node flat).
   *   Each field materializes a stored local/frame slot in the inlined
   *   body, so the flat count under-measured constructor-allocating
   *   continuations and admitted inlines bigger than the budget names.
   *   Counting the fields keeps such callers on the exact legacy bounce
   *   path with zero bytecode growth.
   * </ul>
   */
  static final int IMMEDIATE_RETURN_MAX_NODES = 8;

  /**
   * Size gate for an unknown-callee immediate-return continuation: at
   * most this many AST nodes (the single-reference constructor-unboxing
   * shape shares the immediate inline path; see
   * {@link #unknownReturnInlineEligible}).
   */
  static final int UNKNOWN_RETURN_MAX_NODES = 12;

  /**
   * True when a non-tail call's continuation may bypass {@code bReturn}
   * and inline straight-line after an immediate {@code Abi.RETURN}. All
   * must hold (fail closed): the continuation resumes a single
   * {@code Scrut} layer over a tail, the case has exactly one
   * alternative, every delivered result rides a scalar (unboxed word)
   * lane, and the whole case tree is at most {@value
   * #IMMEDIATE_RETURN_MAX_NODES} AST nodes. See Note [Zero-cost tick
   * continuation accounting]. Multi-alternative dispatches
   * and recursive multi-call shapes (such as {@code tak}'s nested
   * continuations) refuse, so they keep the exact legacy path with zero
   * bytecode blowup.
   */
  static boolean immediateReturnEligible(CaseE c, boolean outerIsTail, List<Rep> results) {
    if (c == null || !outerIsTail || results == null) {
      return false;
    }
    if (c.alts().size() != 1) {
      return false;
    }
    for (Rep r : results) {
      if (r == null || r.isRef()) {
        return false;
      }
    }
    int budget = continuationBudget(IMMEDIATE_RETURN_MAX_NODES, results);
    return astNodes(c, budget) <= budget;
  }

  /**
   * Note [Multi-Result Continuation Charge]
   * ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
   * (w287-e03) Every non-void delivered result materializes one
   * {@code loadParam} local in {@code deliver} at every inline site, so a
   * continuation returning {@code k} results costs {@code k - 1} nodes
   * beyond the tree {@link #astNodes} counts. The flat budgets admitted a
   * 3-result continuation at the same 8/12-node cap as a 1-result one,
   * under-measuring exactly the multi-return shapes hot worker loops
   * deliver per iteration. {@link #continuationBudget} charges one node
   * per extra non-void result (void results deliver nothing and stay
   * free); single-result budgets are unchanged, so every pinned
   * single-result verdict stands. {@link #unknownReturnInlineEligible}
   * additionally admits the pure two-reference pair (the tuple-return
   * shape) and one-reference mixed multi-results under the charged
   * budget: their epilogue sites already load each result generically
   * and gate on local headroom, so the pop-then-inline path needs no
   * frame allocation for them either. Three or more references refuse.
   */
  static int continuationBudget(int maxNodes, List<Rep> results) {
    return chargedBudget(maxNodes, resultShape(results));
  }

  /** Charged budget for an already-counted shape (see Note [Multi-Result Continuation Charge]). */
  private static int chargedBudget(int maxNodes, ResultShape shape) {
    return maxNodes - Math.max(0, shape.nonVoid() - 1);
  }

  /**
   * Note [One-pass result shape]
   * ~~~~~~~~~~~~~~~~~~~~~~~~~~~~
   * The eligibility gates need both result counts (reference lanes and
   * non-void lanes) and the charged budget derives from the non-void
   * count. The old shape rescanned the result list separately in
   * {@code continuationBudget}, {@code refResultCount}, and
   * {@code nonVoidResultCount} — up to three walks per call site on the
   * Codegen hot path. {@link #resultShape} counts both in one flattened
   * pass (null list and null elements count as neither kind, exactly as
   * the separate walks did), and every gate below shares that one shape.
   */
  record ResultShape(int refs, int nonVoid) {}

  /** One-pass {@link ResultShape} of {@code results} (null-safe: all-zero). */
  static ResultShape resultShape(List<Rep> results) {
    int refs = 0;
    int nonVoid = 0;
    if (results != null) {
      for (Rep r : results) {
        if (r != null) {
          if (r.isRef()) {
            refs++;
          }
          if (!r.isVoid()) {
            nonVoid++;
          }
        }
      }
    }
    return new ResultShape(refs, nonVoid);
  }

  /** w287-e03: count of reference-lane results (nulls count as neither). */
  private static int refResultCount(List<Rep> results) {
    return resultShape(results).refs();
  }

  /** w287-e03: count of non-void results (nulls count as neither). */
  private static int nonVoidResultCount(List<Rep> results) {
    return resultShape(results).nonVoid();
  }

  /**
   * Wave 32B slice 3a: size gate for an unknown-callee immediate-return
   * continuation. Admits exactly the {@link #immediateReturnEligible} shape
   * (single alternative, at most {@value #UNKNOWN_RETURN_MAX_NODES} AST
   * nodes. See Note [Zero-cost tick continuation accounting]) for
   * scalar (unboxed word) results, plus the single-reference
   * constructor-unboxing shape (exactly one {@link Rep#isRef} result).
   * w287-e03: one-reference mixed multi-results and the pure two-reference
   * pair admit under the charged budget of Note [Multi-Result Continuation
   * Charge]; three or more references refuse. Multi-alternative dispatches
   * and larger trees refuse, so they keep the exact legacy path.
   */
  static boolean unknownReturnInlineEligible(CaseE c, boolean outerIsTail, List<Rep> results) {
    if (c == null || !outerIsTail || results == null) {
      return false;
    }
    if (c.alts().size() != 1) {
      return false;
    }
    for (Rep r : results) {
      if (r == null) {
        return false;
      }
    }
    ResultShape shape = resultShape(results);
    int refs = shape.refs();
    int nonVoid = shape.nonVoid();
    // See Note [Multi-Result Continuation Charge]: all-scalar (any arity),
    // one-reference mixed multi-results, and the pure two-reference pair
    // admit under the charged budget; three or more references refuse.
    boolean pairRef = refs == 2 && nonVoid == 2;
    if (refs > 1 && !pairRef) {
      return false;
    }
    int budget = chargedBudget(UNKNOWN_RETURN_MAX_NODES, shape);
    return astNodes(c, budget) <= budget;
  }

  /**
   * w283-s4b: true when a stack-frame push/pop pair around a direct call
   * is redundant and may be omitted entirely. The push is redundant only
   * when every piece of state it would carry is already accounted for:
   * the continuation is an immediate-return shape ({@link
   * #immediateReturnEligible} or {@link #unknownReturnInlineEligible},
   * so on synchronous return the callee's epilogue pops and inlines it
   * straight-line to a tail), the caller has established that the callee
   * returns synchronously through its {@code $direct} epilogue ({@code
   * directReturnGuaranteed} — the epilogue that owns its join, never a
   * generic-apply bounce, where the dispatcher still needs the pushed
   * frame), and the continuation's tail contains no non-tail call to a
   * loop member (which would need a real frame, per {@link
   * #hasSelfNonTailApp}). Failing any clause keeps the exact legacy
   * push/pop path. Nulls fail closed.
   *
   * <p>w287-e03: the pure two-reference pair keeps its frame push even
   * though {@link #unknownReturnInlineEligible} inlines it pop-then-deliver
   * at the epilogue: omitting the push entirely is the strongest elision
   * (no frame survives a bounce), and a two-reference result pair is the
   * shape whose asynchronous resume most needs the canonical pushed frame.
   * Scalar and one-reference mixed multi-results still elide the push.
   */
  static boolean redundantFramePushEligible(CaseE c, boolean outerIsTail,
      List<Rep> results, boolean directReturnGuaranteed, Set<String> loopKeys) {
    if (c == null || !outerIsTail || results == null || !directReturnGuaranteed) {
      return false;
    }
    ResultShape shape = resultShape(results);
    if (shape.refs() == 2 && shape.nonVoid() == 2) {
      return false;
    }
    if (!immediateReturnEligible(c, true, results)
        && !unknownReturnInlineEligible(c, true, results)) {
      return false;
    }
    if (c.alts() == null || c.alts().size() != 1 || c.alts().get(0) == null) {
      return false;
    }
    return !hasSelfNonTailApp(c.alts().get(0).rhs(), true, loopKeys);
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
      // See Note [Zero-cost tick continuation accounting]: ticks emit no
      // bytecode on any path that can carry them, so only the body counts.
      return astNodes(t.body(), budget, depth + 1);
    } else if (e instanceof LetE l) {
      // w281: one budget check per child below (not after every partial
      // addition): a child called with a non-positive remaining budget
      // short-circuits to remaining+1, pinning the running total at
      // budget+1, so the removed intermediate checks were exact no-ops.
      n += l.binds().size();
      for (Bind b : l.binds()) {
        if (b.rhs() instanceof Closure cl) {
          n += 1 + cl.args().size();
          n += astNodes(cl.body(), budget - n, depth + 1);
        } else if (b.rhs() instanceof ConRhs cr) {
          // See Note [Zero-cost tick continuation accounting]: a
          // constructor cell materializes every field, so the cell plus
          // one node per stored field counts (never the old flat one).
          n += 1 + cr.args().size();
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
   * B3 V2: last resolved tail budget behind the live property read. {@link
   * System#getProperty(String)} hands back the same {@code String} reference
   * while the property is untouched, so a reference-equal raw value reuses
   * the cached verdict with no trim/parse; any changed (or newly set)
   * property re-parses and re-caches, preserving the exact dynamic
   * clamping contract below. General: keyed by the live property value,
   * never by benchmark or symbol.
   */
  private static volatile String cachedTailRaw;

  /** B3 V2: verdict cached alongside {@link #cachedTailRaw}. */
  private static volatile int cachedTailVal = TAIL_BUDGET_DEFAULT;

  /**
   * Effective tail budget: the {@code ghcjvm.codegen.tailBudget} property
   * (default 24), clamped to [{@value #TAIL_BUDGET_MIN}, {@value
   * #TAIL_BUDGET_MAX}]. Unparsable values fall back to the default rather
   * than refusing the build; out-of-range values clamp. The runtime budget
   * ({@link ghcjvm.rts.Capability#TAIL_BUDGET}) resolves identically.
   */
  public static int tailBudget() {
    String raw = System.getProperty(TAIL_BUDGET_PROPERTY);
    if (raw == null) {
      return TAIL_BUDGET_DEFAULT;
    }
    String cached = cachedTailRaw;
    if (cached != null && raw.equals(cached)) {
      return cachedTailVal;
    }
    int v = TAIL_BUDGET_DEFAULT;
    try {
      v = Integer.parseInt(raw.trim());
    } catch (NumberFormatException | NullPointerException ignored) {
      v = TAIL_BUDGET_DEFAULT;
    }
    v = Math.min(TAIL_BUDGET_MAX, Math.max(TAIL_BUDGET_MIN, v));
    cachedTailRaw = raw;
    cachedTailVal = v;
    return v;
  }
}
