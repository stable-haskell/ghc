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
   * Match {@code bind} against the selector shape. The caller additionally
   * requires a local non-recursive {@code let} (top-level CAFs stay shared
   * and updatable). Returns empty on any unrecognized shape.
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
    if (!(cl.body() instanceof CaseE c)) {
      return Optional.empty();
    }
    if (!(c.scrut() instanceof App scrut) || !scrut.args().isEmpty()) {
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
    if (!(alt.rhs() instanceof App proj) || !proj.args().isEmpty()) {
      return Optional.empty();
    }
    List<Binder> binders = alt.binders();
    if (binders.isEmpty()) {
      return Optional.empty();
    }
    int binderPos = -1;
    for (int i = 0; i < binders.size(); i++) {
      if (binders.get(i).id().key().equals(proj.fun().key())) {
        binderPos = i;
        break;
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
    // Reference-lane index among the binders (words/refs numbered
    // separately, each in declaration order).
    int refIndex = 0;
    for (int i = 0; i < binderPos; i++) {
      Binder b = binders.get(i);
      if (b.reps().size() == 1 && b.reps().get(0).isRef()) {
        refIndex++;
      } else if (b.reps().size() != 1 || b.reps().get(0).isVoid()) {
        // Zero-width lanes carry no value; skip without failing.
      } else {
        // A word lane: not counted in the reference numbering.
      }
    }
    // Fail closed against the constructor descriptor when available.
    String conKey = alt.con() == null ? null : alt.con().key();
    if (conKey != null && ctors != null && ctors.containsKey(conKey)) {
      Constructor desc = ctors.get(conKey);
      if (desc.fieldReps() != null && desc.fieldReps().size() != binders.size()) {
        return Optional.empty();
      }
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
    // exactly the target.
    if (!free.equals(Set.of(target.key()))) {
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
          }
        }
        collectFree(l.body(), out);
      }
      case TickE t -> collectFree(t.body(), out);
    }
  }
}
