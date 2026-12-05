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
import ghcjvm.compiler.Jstg.ConRhs;
import ghcjvm.compiler.Jstg.Constructor;
import ghcjvm.compiler.Jstg.Expr;
import ghcjvm.compiler.Jstg.Ident;
import ghcjvm.compiler.Jstg.LetE;
import ghcjvm.compiler.Jstg.LitE;
import ghcjvm.compiler.Jstg.OpE;
import ghcjvm.compiler.Jstg.TickE;
import ghcjvm.compiler.Jstg.VarArg;
import java.util.HashSet;
import java.util.List;
import java.util.Map;
import java.util.Optional;
import java.util.Set;

/**
 * Iso-03 sub-toggle 2: standard STG selector-thunk detection.
 *
 * <p>A selector is an updatable 0-argument {@code let} thunk whose body is
 * simply {@code case target of { Con x_0..x_{n-1} -> x_k }}: it projects one
 * lifted {@code Closure} reference field {@code r_k} out of a constructor
 * (e.g. {@code fst}, {@code snd}, dictionary-method and record-field
 * selectors) where {@code target} is the sole free reference variable.
 *
 * <p>Detection (all must hold; fail closed):
 *
 * <ul>
 *   <li>both toggles hold (Wave 22A: {@code -Dghcjvm.codegen.selectorThunk}
 *   and {@code -Dghcjvm.rts.selectorThunk}, each default true; either
 *   {@code -D...=false} kills the feature);
 *   <li>0-argument {@code "updatable"} closure (single-entry thunks belong
 *   to {@link SingleEntryThunkLowering}, never here);
 *   <li>body is a {@link CaseE} whose scrutinee is {@code App(target, [])};
 *   <li>exactly one {@code data} alternative whose right-hand side is {@code
 *   App(fieldBinder, [])} for one of its binders, where that binder rides a
 *   reference lane;
 *   <li>the body's free variables are exactly {@code {target}};
 *   <li>when a constructor descriptor is available for the alternative, its
 *   arity matches the binder count (fail closed otherwise).
 * </ul>
 *
 * <p>Note [Tick-transparent selector admission]
 *
 * <p>The {@link CaseE}, its scrutinee, and the projected right-hand side
 * each admit leading {@link TickE} wrappers (cost-centre {@code scc} ticks,
 * frontend cast markers, and the like): ticks carry attribution, never
 * values, so projecting through them is the same projection, and the
 * backend erases them downstream (cf. the {@code stripTick} peels in
 * {@code FoldShowLowering} and {@code SpeculativeIsLoopLowering}, and
 * {@code Admission}, which refuses every non-{@code prof} tick before
 * {@code Codegen} runs). One exception keeps the feature fail closed: a
 * leading {@code prof} tick refuses. Under profiling attribution the
 * legacy path lowers that scope transparently, while the selector path
 * drops the body entirely (a bodyless {@code Selector} allocation), so
 * admitting it would silently drop attribution. Non-{@code prof} ticks
 * are attribution-neutral and admit.
 *
 * <p>The projected reference-lane index {@link Spec#fieldRefIndex} counts
 * only reference binders before the projected binder (word and reference
 * fields are numbered separately, each in declaration order), matching
 * {@link ghcjvm.rts.Con#ref(int)}.
 */
final class SelectorThunkLowering {
  private SelectorThunkLowering() {}

  /** Compiler emission gate (Wave 22A: default true; kill switch sets false). */
  static final String PROP_CODEGEN = "ghcjvm.codegen.selectorThunk";

  /** Runtime shortening gate (Wave 22A: default true; kill switch sets false). */
  static final String PROP_RTS = "ghcjvm.rts.selectorThunk";

  /**
   * Wave 22A: both gates default true, so either {@code -D...=false} kills
   * the feature (emission and shortening stop together). (The ISO-03
   * experiment used OR-of-defaults-false for opt-in; the promotion flips
   * to AND-of-defaults-true so each kill switch works alone.)
   */
  static boolean enabled() {
    return Boolean.parseBoolean(System.getProperty(PROP_CODEGEN, "true"))
        && Boolean.parseBoolean(System.getProperty(PROP_RTS, "true"));
  }

  /** A matched selector: the target variable and the projected ref index. */
  record Spec(String targetKey, int fieldRefIndex, String conKey) {}

  /**
   * Note [B3 fused tick peel]
   * ~~~~~~~~~~~~~~~~~~~~~~~~~
   * The old shape walked every tick spine twice (one peel plus one
   * separate profiling query) at the case, the scrutinee, and the
   * projection. The fused {@link #peel} below answers both in one pass —
   * the peeled expression plus whether a {@code prof} tick was seen — so
   * each spine is walked once with identical admission verdicts.
   */
  private record Peeled(Expr expr, boolean prof) {}

  /**
   * Peel leading {@link TickE} wrappers, reporting backend profiling
   * attribution in the same pass (see Note [B3 fused tick peel]). Ticks
   * carry attribution, never values; the JSTG tree cannot cycle, so the
   * loop always terminates. See Note [Tick-transparent selector admission].
   */
  private static Peeled peel(Expr e) {
    boolean prof = false;
    while (e instanceof TickE t) {
      if ("prof".equals(t.tick())) {
        prof = true;
      }
      e = t.body();
    }
    return new Peeled(e, prof);
  }

  /**
   * Match {@code bind} against the selector shape. The caller additionally
   * requires a local non-recursive {@code let} (top-level CAFs stay shared
   * and updatable). Returns empty on any unrecognized shape.
   *
   * <p>See Note [Tick-transparent selector admission]: the case, its
   * scrutinee, and the projection each admit leading {@link TickE}
   * wrappers, except a leading {@code prof} tick, which refuses so
   * profiling attribution survives on the legacy path.
   */
  static Optional<Spec> match(Bind bind, Map<String, Constructor> ctors) {
    if (!enabled()) {
      return Optional.empty();
    }
    if (!(bind.rhs() instanceof Closure cl)) {
      return Optional.empty();
    }
    if (!cl.args().isEmpty() || !"updatable".equals(cl.update())) {
      return Optional.empty();
    }
    // B3: one fused peel per spine (see Note [B3 fused tick peel]).
    Peeled bodyPeeled = peel(cl.body());
    if (!(bodyPeeled.expr() instanceof CaseE c)) {
      return Optional.empty();
    }
    Peeled scrutPeeled = peel(c.scrut());
    if (bodyPeeled.prof() || scrutPeeled.prof()) {
      return Optional.empty();
    }
    if (!(scrutPeeled.expr() instanceof App scrut) || !scrut.args().isEmpty()) {
      return Optional.empty();
    }
    Ident target = scrut.fun();
    if (c.alts().size() != 1) {
      return Optional.empty();
    }
    Alt alt = c.alts().get(0);
    if (!"data".equals(alt.c())) {
      return Optional.empty();
    }
    // B3: one fused peel for the projection spine (see Note [B3 fused tick peel]).
    Peeled rhsPeeled = peel(alt.rhs());
    if (rhsPeeled.prof()) {
      return Optional.empty();
    }
    if (!(rhsPeeled.expr() instanceof App proj) || !proj.args().isEmpty()) {
      return Optional.empty();
    }
    List<Binder> binders = alt.binders();
    if (binders.isEmpty()) {
      return Optional.empty();
    }
    // B3: one fused scan replaces the separate binder-position and
    // reference-lane loops: the running reference count at the first
    // key match is exactly the old second loop's count (reference lanes
    // before the match, zero-width lanes skipped, word lanes uncounted),
    // and binders after the match are never visited by either old loop.
    int binderPos = -1;
    int refIndex = 0;
    for (int i = 0; i < binders.size(); i++) {
      Binder b = binders.get(i);
      if (b.id().key().equals(proj.fun().key())) {
        binderPos = i;
        break;
      }
      if (b.reps().size() == 1 && b.reps().get(0).isRef()) {
        refIndex++;
      } else if (b.reps().size() != 1 || b.reps().get(0).isVoid()) {
        // Zero-width lanes carry no value; skip without failing.
      } else {
        // A word lane: not counted in the reference numbering.
      }
    }
    if (binderPos < 0) {
      return Optional.empty();
    }
    // The projected field must ride a reference lane.
    Binder projected = binders.get(binderPos);
    if (projected.reps().size() != 1 || !projected.reps().get(0).isRef()) {
      return Optional.empty();
    }
    // Fail closed against the constructor descriptor when available.
    // B3: one map probe (the old shape probed twice per candidate).
    String conKey = alt.con() == null ? null : alt.con().key();
    Constructor desc = conKey != null && ctors != null ? ctors.get(conKey) : null;
    if (desc != null && desc.fieldReps() != null && desc.fieldReps().size() != binders.size()) {
      return Optional.empty();
    }
    // The body's free variables must be exactly {target}: a pure
    // projection with no other captures.
    Set<String> free = new HashSet<>();
    collectFree(cl.body(), free);
    // Remove case-bound names (scrutinee binder + alternative binders).
    if (c.binder() != null) {
      free.remove(c.binder().id().key());
    }
    for (Binder b : binders) {
      free.remove(b.id().key());
    }
    // The projected binder use inside rhs is bound; what remains must be
    // exactly the target. B3: no singleton-set allocation on this path.
    if (free.size() != 1 || !free.contains(target.key())) {
      return Optional.empty();
    }
    return Optional.of(new Spec(target.key(), refIndex, conKey));
  }

  private static void collectFree(Expr e, Set<String> out) {
    if (e == null) {
      return;
    }
    switch (e) {
      case App app -> {
        out.add(app.fun().key());
        for (Arg a : app.args()) {
          if (a instanceof VarArg va) {
            out.add(va.id().key());
          }
        }
      }
      case LitE ignored -> {}
      case ConE con -> {
        out.add(con.con().key());
        for (Arg a : con.args()) {
          if (a instanceof VarArg va) {
            out.add(va.id().key());
          }
        }
      }
      case OpE op -> {
        for (Arg a : op.args()) {
          if (a instanceof VarArg va) {
            out.add(va.id().key());
          }
        }
      }
      case CaseE c -> {
        collectFree(c.scrut(), out);
        for (Alt alt : c.alts()) {
          collectFree(alt.rhs(), out);
        }
      }
      case LetE l -> {
        for (Bind b : l.binds()) {
          if (b.rhs() instanceof Closure cl) {
            collectFree(cl.body(), out);
          } else if (b.rhs() instanceof ConRhs cr) {
            // Constructor cells bind their fields: a variable smuggled
            // into a nested cell is a free variable of the body (fail
            // closed; the selector path drops the body, so every capture
            // must be accounted for).
            for (Arg a : cr.args()) {
              if (a instanceof VarArg va) {
                out.add(va.id().key());
              }
            }
          }
        }
        collectFree(l.body(), out);
      }
      case TickE t -> collectFree(t.body(), out);
    }
  }
}
