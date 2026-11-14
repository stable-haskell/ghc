// SPDX-License-Identifier: Apache-2.0
package ghcjvm.compiler;

import ghcjvm.compiler.Jstg.Alt;
import ghcjvm.compiler.Jstg.App;
import ghcjvm.compiler.Jstg.Arg;
import ghcjvm.compiler.Jstg.Bind;
import ghcjvm.compiler.Jstg.Binder;
import ghcjvm.compiler.Jstg.CaseE;
import ghcjvm.compiler.Jstg.Closure;
import ghcjvm.compiler.Jstg.ConE;
import ghcjvm.compiler.Jstg.Expr;
import ghcjvm.compiler.Jstg.Ident;
import ghcjvm.compiler.Jstg.LetE;
import ghcjvm.compiler.Jstg.LitE;
import ghcjvm.compiler.Jstg.OpE;
import ghcjvm.compiler.Jstg.TickE;
import ghcjvm.compiler.Jstg.VarArg;
import java.util.ArrayList;
import java.util.HashSet;
import java.util.List;
import java.util.Set;

/**
 * Iso-03 sub-toggle 1: non-updating {@code "single-entry"} thunk lowering.
 *
 * <p>Safety contract (ADR 0013 §§2–4): GHC's demand/cardinality analyser marks
 * some bindings {@code "single-entry"}, but that marker alone authorizes
 * nothing. Dropping the update frame, the {@code BLACKHOLE} claim CAS, and
 * the completion indirection is sound only for <em>local non-recursive</em>
 * {@code let} bindings whose binder is referenced <em>at most once along any
 * single control-flow path</em> and never escapes into heap {@link ConE
 * constructors} or multi-shot continuations ({@code control0#} capture would
 * let a resumed continuation re-enter the frame, duplicating work and
 * observing an unmemoized re-execution).
 *
 * <p>Eligibility (all must hold; fail closed):
 *
 * <ul>
 *   <li>the toggle {@code -Dghcjvm.codegen.singleEntryThunk} holds
 *   (Wave 22A: default true; {@code -D...=false} kills the feature);
 *   <li>the {@code let} is non-recursive and the right-hand side is a
 *   0-argument {@code "single-entry"} closure;
 *   <li>the binder's own body never names itself;
 *   <li>no sibling binding's body names the binder (otherwise the reference
 *   is captured into another heap closure that may be forced repeatedly);
 *   <li>the {@code let} body names the binder at most once in total (which
 *   implies at most once along any control-flow path), and that single use
 *   is a forcing scrutinee ({@code case <binder> of ...}, i.e. {@code
 *   App(binder, [])} as a {@link CaseE} scrutinee), never inside a {@link
 *   ConE} argument, a call argument, or a nested closure body;
 *   <li>neither the thunk body nor the {@code let} scope captures or
 *   resumes a multi-shot continuation ({@code control0#} and stack-capture
 *   family primops).
 * </ul>
 *
 * <p>A dead binding (zero uses) is eligible: it never forces, so skipping
 * the update machinery is unobservable.
 */
final class SingleEntryThunkLowering {
  private SingleEntryThunkLowering() {}

  /** Compiler toggle (Wave 22A: default true; kill switch sets false). */
  static final String PROP = "ghcjvm.codegen.singleEntryThunk";

  static boolean enabled() {
    return Boolean.parseBoolean(System.getProperty(PROP, "true"));
  }

  /**
   * True when {@code bind} inside {@code let} may lower to a non-updating
   * {@code Thunk.SingleEntry}. Fail-closed: any unrecognized shape returns
   * false and the caller keeps the legacy updatable path.
   */
  static boolean isEligible(LetE let, Bind bind) {
    if (!enabled()) {
      return false;
    }
    if (let.rec()) {
      return false;
    }
    if (!(bind.rhs() instanceof Closure cl) || !cl.isSingleEntryThunk()) {
      return false;
    }
    String key = bind.binder().id().key();
    // The thunk body must not name itself (non-recursive groups have no
    // knot, but refuse a forward self-reference loudly by staying lazy).
    if (countUses(cl.body(), key, false) != 0) {
      return false;
    }
    // Multi-shot continuations anywhere in scope veto the lowering: a
    // resumed capture could re-enter the frame.
    if (containsSuspiciousOp(cl.body())) {
      return false;
    }
    // Sibling bodies must not capture the binder into another heap closure.
    for (Bind sib : let.binds()) {
      if (sib == bind) {
        continue;
      }
      if (containsSuspiciousOp(rhsExpr(sib))) {
        return false;
      }
      if (countUses(rhsExpr(sib), key, false) != 0) {
        return false;
      }
    }
    if (containsSuspiciousOp(let.body())) {
      return false;
    }
    // Body uses: at most one in total, in a forcing scrutinee position,
    // outside constructors and nested closures.
    List<UseSite> uses = new ArrayList<>();
    collectUses(let.body(), key, false, false, uses);
    if (uses.size() > 1) {
      return false;
    }
    if (uses.isEmpty()) {
      return true;
    }
    UseSite sole = uses.get(0);
    return sole.forcingScrutinee() && !sole.insideCon() && !sole.insideClosure();
  }

  private static Expr rhsExpr(Bind b) {
    if (b.rhs() instanceof Closure cl) {
      return cl.body();
    }
    return null;
  }

  /** One syntactic mention of the binder with its enclosing context. */
  private record UseSite(boolean forcingScrutinee, boolean insideCon, boolean insideClosure) {}

  private static int countUses(Expr e, String key, boolean insideClosure) {
    if (e == null) {
      return 0;
    }
    List<UseSite> out = new ArrayList<>();
    collectUses(e, key, false, insideClosure, out);
    return out.size();
  }

  private static void collectUses(
      Expr e, String key, boolean insideCon, boolean insideClosure, List<UseSite> out) {
    if (e == null) {
      return;
    }
    switch (e) {
      case App app -> {
        if (app.fun().key().equals(key)) {
          out.add(new UseSite(app.args().isEmpty(), insideCon, insideClosure));
        }
        for (Arg a : app.args()) {
          collectArgUses(a, key, insideCon, insideClosure, out);
        }
      }
      case LitE ignored -> {}
      case ConE con -> {
        if (con.con().key().equals(key)) {
          out.add(new UseSite(false, true, insideClosure));
        }
        for (Arg a : con.args()) {
          collectArgUses(a, key, true, insideClosure, out);
        }
      }
      case OpE op -> {
        for (Arg a : op.args()) {
          collectArgUses(a, key, insideCon, insideClosure, out);
        }
      }
      case CaseE c -> {
        // A scrutinee App(key, []) is the canonical forcing use.
        if (c.scrut() instanceof App sa && sa.fun().key().equals(key) && sa.args().isEmpty()) {
          out.add(new UseSite(true, insideCon, insideClosure));
          for (Arg a : sa.args()) {
            collectArgUses(a, key, insideCon, insideClosure, out);
          }
        } else {
          collectUses(c.scrut(), key, insideCon, insideClosure, out);
        }
        for (Alt alt : c.alts()) {
          Set<String> bound = new HashSet<>();
          for (Binder b : alt.binders()) {
            bound.add(b.id().key());
          }
          if (c.binder() != null) {
            bound.add(c.binder().id().key());
          }
          if (!bound.contains(key)) {
            collectUses(alt.rhs(), key, insideCon, insideClosure, out);
          }
        }
      }
      case LetE l -> {
        for (Bind b : l.binds()) {
          Expr rhs = rhsExpr(b);
          if (rhs != null) {
            // Nested binding bodies are heap closures: capture counts as
            // inside-closure even for the forcing-position test.
            collectUses(rhs, key, insideCon, true, out);
          }
        }
        collectUses(l.body(), key, insideCon, insideClosure, out);
      }
      case TickE t -> collectUses(t.body(), key, insideCon, insideClosure, out);
    }
  }

  private static void collectArgUses(
      Arg a, String key, boolean insideCon, boolean insideClosure, List<UseSite> out) {
    if (a instanceof VarArg va && va.id().key().equals(key)) {
      out.add(new UseSite(false, insideCon, insideClosure));
    }
  }

  /**
   * True when the tree captures or resumes a multi-shot continuation (or a
   * stack-clone family op that could duplicate the evaluation). Fail-closed:
   * unknown foreign/primcall shapes are not suspicious by themselves; only
   * the capture family vetoes.
   */
  static boolean containsSuspiciousOp(Expr e) {
    if (e == null) {
      return false;
    }
    return switch (e) {
      case App ignored -> false;
      case LitE ignored -> false;
      case ConE con -> con.args().stream().anyMatch(a -> false);
      case OpE op -> isSuspiciousOpName(op.op().name());
      case CaseE c -> containsSuspiciousOp(c.scrut())
          || c.alts().stream().anyMatch(a -> containsSuspiciousOp(a.rhs()));
      case LetE l -> l.binds().stream()
              .anyMatch(b -> containsSuspiciousOp(rhsExpr(b)))
          || containsSuspiciousOp(l.body());
      case TickE t -> containsSuspiciousOp(t.body());
    };
  }

  private static boolean isSuspiciousOpName(String name) {
    if (name == null) {
      return false;
    }
    String n = name.toLowerCase(java.util.Locale.ROOT);
    return n.contains("control0")
        || n.contains("clone")
        || n.contains("capture")
        || n.contains("prompt");
  }
}
