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
import ghcjvm.compiler.Jstg.Rep;
import ghcjvm.compiler.Jstg.TickE;
import ghcjvm.compiler.Jstg.VarArg;
import java.lang.classfile.CodeBuilder;
import java.lang.constant.ClassDesc;
import java.lang.constant.ConstantDescs;
import java.util.ArrayList;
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
 *   <li>one {@code data} alternative (w278-s3c: or several, see below) whose
 *   right-hand side is {@code App(fieldBinder, [])} for one of its binders,
 *   where that binder rides a reference lane (w280-s3c: or a single
 *   unboxed word lane, recorded as {@link Spec#fieldWordIndex});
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

  /**
   * Note [W291 Graal-compact projection budget]
   * ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
   * GraalVM's default {@code MaxInlineSize} is 35 bytecode bytes: a
   * generated {@code $direct}/{@code $pure} worker above it (primes sieve
   * loops, red-black tree map insert/lookup) is not inlined into its hot
   * caller even when HotSpot C2's {@code FreqInlineSize=325} would accept
   * it (cf. {@code HotMethodOutliner}). Selector projections are the
   * hottest field traffic in those workloads, so every inline projection
   * shape admitted here is charged its emitted bytecode and refused once
   * past the Graal budget: a direct field is {@code checkcast+getfield}
   * plus the return (7B), one nested link adds one such pair (6B), and
   * the stingy peek call sites charge their inline sequences (single
   * constructor 18B, multi-constructor 41B with its inline lazy
   * fallback). Refusal is fail-closed: the caller keeps the legacy
   * thunk/case path, which is sound at any size.
   */
  static final int GRAAL_MAX_INLINE_BYTES = 35;

  /** Emitted bytes of one direct field projection (checkcast, getfield, return). */
  static final int DIRECT_FIELD_BYTES = 7;

  /** Emitted bytes per composed nested link (checkcast plus getfield). */
  static final int NESTED_LINK_BYTES = 6;

  /** Deepest nested chain whose composed projection fits the Graal budget. */
  static final int MAX_GRAAL_NESTED_DEPTH =
      (GRAAL_MAX_INLINE_BYTES - 1) / NESTED_LINK_BYTES;

  /** Inline bytes of the single-constructor stingy peek site (one outlined call). */
  static final int PEEK_SINGLE_INLINE_BYTES = 18;

  /** Inline bytes of the multi-constructor stingy peek site (peek plus lazy fallback). */
  static final int PEEK_MULTI_INLINE_BYTES = 41;

  /** True when {@code bytes} fits the Graal inline budget (negative refuses). */
  static boolean fitsGraalInline(int bytes) {
    return bytes >= 0 && bytes <= GRAAL_MAX_INLINE_BYTES;
  }

  /**
   * True when a stingy peek site may be emitted inline in this caller:
   * the single-constructor site fits everywhere; the multi-constructor
   * site (41B) fits only outside hot {@code $direct} callers, which keep
   * the legacy selector allocation instead (see the budget note above).
   */
  static boolean graalPeekFitsCaller(boolean singleCon, boolean hotDirectCaller) {
    return singleCon || !hotDirectCaller;
  }

  /**
   * A matched selector: the target variable and the projected lane.
   * w280-s3c: exactly one lane kind is projected — a reference lane
   * ({@code fieldRefIndex >= 0}, {@code fieldWordIndex == -1}) or an
   * unboxed word lane of a sum/tuple ({@code fieldWordIndex >= 0},
   * {@code fieldRefIndex == -1}, {@code wordProjection}). The 3-argument
   * shape keeps the historical reference-only contract, including the
   * negative-index refusal.
   */
  record Spec(String targetKey, int fieldRefIndex, String conKey, int fieldWordIndex,
      boolean wordProjection) {
    Spec {
      boolean lanesOk = wordProjection
          ? fieldRefIndex == -1 && fieldWordIndex >= 0
          : fieldRefIndex >= 0 && fieldWordIndex == -1;
      if (!wordProjection && (targetKey == null || fieldRefIndex < 0 || fieldWordIndex != -1)) {
        throw new IllegalArgumentException(
            "selector Spec needs a target and a non-negative field index");
      }
      if (targetKey == null || !lanesOk) {
        throw new IllegalArgumentException(
            "selector Spec needs a target and exactly one projected lane");
      }
    }

    Spec(String targetKey, int fieldRefIndex, String conKey) {
      this(targetKey, fieldRefIndex, conKey, -1, false);
    }
  }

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
    // A null spine peels to null (the caller refuses a non-CaseE shape).
    if (e == null) {
      return new Peeled(null, false);
    }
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
    // Fail closed on null inputs: a missing binding, binder, or closure
    // is never a selector (previously a raw NullPointerException).
    if (bind == null || bind.binder() == null || bind.rhs() == null) {
      return Optional.empty();
    }
    if (!(bind.rhs() instanceof Closure cl)) {
      return Optional.empty();
    }
    if (cl.args() == null
        || cl.body() == null
        || !cl.args().isEmpty()
        || !"updatable".equals(cl.update())) {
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
    // A null argument list is malformed (previously a raw
    // NullPointerException out of the scrutinee read).
    if (!(scrutPeeled.expr() instanceof App scrut)
        || scrut.args() == null
        || !scrut.args().isEmpty()) {
      return Optional.empty();
    }
    Ident target = scrut.fun();
    // Fail closed on malformed frames: a null target, a missing
    // alternative list, or a missing alternative is never a selector
    // (previously raw NullPointerExceptions out of the frame reads).
    if (target == null || target.key() == null) {
      return Optional.empty();
    }
    // The absent-sum synthetic bottom as scrutinee keeps the legacy case
    // (its fault leg is Codegen's, not a selector projection to forward).
    if (Admission.isAbsentSumBottom(target)) {
      return Optional.empty();
    }
    if (c.alts() == null || c.alts().isEmpty()) {
      return Optional.empty();
    }
    // w278-s3c: a multi-constructor record/tuple selector
    // (case t of {A .. -> x_k; B .. -> x_k}) may also match, but only
    // under the exhaustive same-lane discipline checked per alternative
    // below and after the loop: every alternative projects a reference
    // field at the same ref index with the same rep signature, every
    // constructor descriptor is present, all descriptors share one tycon
    // with identical field reps, and the alternatives exhaust that tycon
    // (so a Selector projection can never observe a constructor the
    // legacy case would have faulted on). The single-alternative shape
    // keeps its historical descriptor-optional admission.
    boolean multi = c.alts().size() > 1;
    int refIndex = -1;
    int wordIndex = -1;
    boolean wordProj = false;
    String conKey = null;
    // W293: first-alternative spines kept by reference for lazy lane-kind
    // comparison (see sameBinderKinds); no signature strings allocated.
    List<Binder> sigBinders0 = null;
    String tyconKey0 = null;
    List<Rep> descReps0 = null;
    // w279-s3c: the distinct-constructor set is only consulted on the
    // multi-alternative path; the common single-alternative selector
    // allocates no set at all.
    Set<String> seenCons = multi ? new HashSet<>() : null;
    for (Alt alt : c.alts()) {
    if (alt == null || !"data".equals(alt.c())) {
      return Optional.empty();
    }
    // B3: one fused peel for the projection spine (see Note [B3 fused tick peel]).
    Peeled rhsPeeled = peel(alt.rhs());
    if (rhsPeeled.prof()) {
      return Optional.empty();
    }
    // w279-s3c: the projection may ride an identity-case chain
    // (`case b of _ -> b`, the strict-field forcing shape STG emits for
    // demanded tuple/record fields, and its binder-returning variant
    // `case b of b' -> b'`): the projected key is the innermost
    // scrutinee variable, and every other name in the chain is bound
    // inside the alternative, so the free-variable accounting below is
    // unchanged. Any other chain shape refuses.
    String projKey;
    if (rhsPeeled.expr() instanceof App proj
        && proj.args() != null
        && proj.args().isEmpty()
        && proj.fun() != null
        && proj.fun().key() != null) {
      projKey = proj.fun().key();
    } else if (rhsPeeled.expr() instanceof CaseE ic) {
      projKey = identityCaseProjection(ic);
      if (projKey == null) {
        return Optional.empty();
      }
    } else {
      return Optional.empty();
    }
    List<Binder> binders = alt.binders();
    if (binders == null || binders.isEmpty()) {
      return Optional.empty();
    }
    // B3: one fused scan replaces the separate binder-position and
    // reference-lane loops: the running reference count at the first
    // key match is exactly the old second loop's count (reference lanes
    // before the match, zero-width lanes skipped, word lanes uncounted),
    // and binders after the match are never visited by either old loop.
    int binderPos = -1;
    int altRefIndex = 0;
    int altWordIndex = 0;
    for (int i = 0; i < binders.size(); i++) {
      Binder b = binders.get(i);
      // A malformed binder frame is never a selector (previously a raw
      // NullPointerException out of the id/reps reads).
      if (b == null || b.id() == null || b.id().key() == null) {
        return Optional.empty();
      }
      if (b.id().key().equals(projKey)) {
        binderPos = i;
        break;
      }
      // A null or empty reps list rides no lane (skipped like a
      // zero-width lane); a null lane element never counts as a ref.
      List<Rep> reps = b.reps();
      if (reps != null
          && reps.size() == 1
          && reps.get(0) != null
          && reps.get(0).isRef()) {
        altRefIndex++;
      } else if (reps == null
          || reps.isEmpty()
          || reps.size() != 1
          || reps.get(0) == null
          || reps.get(0).isVoid()) {
        // Zero-width lanes carry no value; skip without failing.
      } else {
        // A word lane: not counted in the reference numbering, but
        // counted in the w280-s3c word numbering (see Spec).
        altWordIndex++;
      }
    }
    if (binderPos < 0) {
      return Optional.empty();
    }
    // The projected field rides a reference lane, or (w280-s3c) a
    // single unboxed word lane of a sum/tuple; void/zero-width and
    // multi-lane projections refuse.
    Binder projected = binders.get(binderPos);
    List<Rep> projectedReps = projected == null ? null : projected.reps();
    boolean altWordProj;
    if (projectedReps == null
        || projectedReps.size() != 1
        || projectedReps.get(0) == null
        || projectedReps.get(0).isVoid()) {
      return Optional.empty();
    } else if (projectedReps.get(0).isRef()) {
      altWordProj = false;
    } else {
      altWordProj = true;
      altRefIndex = -1;
    }
    // Fail closed against the constructor descriptor when available.
    // B3: one map probe (the old shape probed twice per candidate).
    String altConKey = alt.con() == null ? null : alt.con().key();
    Constructor desc = altConKey != null && ctors != null ? ctors.get(altConKey) : null;
    if (desc != null && desc.fieldReps() != null) {
      // w276-s2c: the binder spine must exactly saturate the descriptor
      // arity; a partial/oversaturated spine would project a lane the
      // constructor does not carry, so keep the legacy case.
      if (!PapSpecializer.saturated(binders.size(), desc.fieldReps().size())) {
        return Optional.empty();
      }
      // Arity alone cannot vouch for the lane numbering: when the
      // descriptor reps disagree with a single-lane binder rep (ref vs
      // word/void), refIndex may address the wrong lane, so refuse.
      for (int i = 0; i < binders.size(); i++) {
        Rep dr = desc.fieldReps().get(i);
        List<Rep> br = binders.get(i) == null ? null : binders.get(i).reps();
        if (dr == null) {
          return Optional.empty();
        }
        if (br != null && br.size() == 1 && br.get(0) != null
            && (dr.isRef() != br.get(0).isRef() || dr.isVoid() != br.get(0).isVoid())) {
          return Optional.empty();
        }
      }
    }
    // w278-s3c per-alternative consistency (see the loop prologue): the
    // same rep signature and the same projected ref lane on every
    // alternative; multi-alternative shapes additionally require a
    // present, distinct descriptor per constructor over one tycon with
    // identical field-rep kinds. A malformed binder frame yields no
    // signature and refuses.
    // w279-s3c: lane kinds are only ever compared across alternatives, so
    // the overwhelmingly common single-alternative selector builds no
    // signature at all (its binder frames are still validated by the
    // free-variable shadow check after the loop). W293: comparisons are
    // lazy lane-kind walks (see sameBinderKinds) instead of allocating a
    // signature string per alternative plus a descriptor string.
    if (multi && sigBinders0 != null
        && (altRefIndex != refIndex || altWordProj != wordProj
            || (altWordProj && altWordIndex != wordIndex)
            || !sameBinderKinds(sigBinders0, binders))) {
      return Optional.empty();
    }
    if (!multi || sigBinders0 == null) {
      if (multi && !binderFramesOk(binders)) {
        return Optional.empty();
      }
      sigBinders0 = binders;
      refIndex = altRefIndex;
      wordIndex = altWordProj ? altWordIndex : -1;
      wordProj = altWordProj;
      conKey = altConKey;
    }
    if (multi) {
      if (ctors == null || altConKey == null || desc == null || desc.fieldReps() == null
          || desc.tycon() == null || desc.tycon().key() == null || !seenCons.add(altConKey)) {
        return Optional.empty();
      }
      if (descReps0 == null) {
        if (!repFramesOk(desc.fieldReps())) {
          return Optional.empty();
        }
        tyconKey0 = desc.tycon().key();
        descReps0 = desc.fieldReps();
      } else if (!tyconKey0.equals(desc.tycon().key())
          || !sameRepKinds(descReps0, desc.fieldReps())) {
        return Optional.empty();
      }
    }
    }
    // w278-s3c: multi-alternative admission is exhaustive-only: the
    // descriptor map must carry exactly one constructor per alternative
    // for the shared tycon, never a further constructor the legacy case
    // would fault on but a Selector projection would misread.
    if (multi) {
      // W293: stop as soon as the count passes the alternative count;
      // the refusal verdict is already decided and the rest of the map
      // need not be walked.
      int tyconCons = 0;
      for (Constructor dc : ctors.values()) {
        if (dc != null && dc.tycon() != null && tyconKey0 != null
            && tyconKey0.equals(dc.tycon().key())) {
          tyconCons++;
          if (tyconCons > c.alts().size()) {
            break;
          }
        }
      }
      if (tyconCons != c.alts().size()) {
        return Optional.empty();
      }
    }
    // The body's free variables must be exactly {target}: a pure
    // projection with no other captures. w279-s3c: the validated shapes
    // above (scrutinee `App(target, [])`, every alternative projecting
    // one of its binders through ticks or an identity-case chain whose
    // remaining names are chain-bound) leave {target} plus the bound
    // names as the only possible occurrences, so the old whole-body
    // free-variable walk with its HashSet is replaced by the exact
    // shadow check: the verdict differs only when the case binder or
    // an alternative binder reuses the target key (the walk removed
    // the target name and refused), which is precisely what is checked
    // here. Malformed binder frames refuse as before.
    if (c.binder() != null && c.binder().id() != null
        && target.key().equals(c.binder().id().key())) {
      return Optional.empty();
    }
    for (Alt a : c.alts()) {
      if (a == null || a.binders() == null) {
        return Optional.empty();
      }
      for (Binder b : a.binders()) {
        if (b == null || b.id() == null || b.id().key() == null) {
          return Optional.empty();
        }
        if (target.key().equals(b.id().key())) {
          return Optional.empty();
        }
      }
    }
    // Pin the Spec invariant at the construction site: a reference
    // projection needs a non-negative ref lane, a word projection a
    // non-negative word lane (see Spec).
    if (wordProj ? wordIndex < 0 : refIndex < 0) {
      return Optional.empty();
    }
    return Optional.of(new Spec(target.key(), wordProj ? -1 : refIndex, conKey,
        wordProj ? wordIndex : -1, wordProj));
  }

  /*
   * Note [W293 lazy lane-kind comparison]
   * ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
   * Multi-alternative admission compared per-alternative signature
   * strings ({@code r} ref, {@code v} void, {@code w} word, {@code z}
   * zero-width or multi-lane): one {@code StringBuilder} plus one
   * {@code String} per alternative, plus one per descriptor spine. The
   * strings were only ever compared for equality against the first
   * alternative, so the comparisons below walk the two spines in lockstep
   * and answer the same equality verdicts with no allocation: identical
   * lengths and identical {@link #laneKind} at every position, malformed
   * frames (null binder, identity, key, or rep) refusing exactly where
   * the old signatures came back null. The first spine is kept by
   * reference in {@link #match}; JSTG spines are immutable records, so
   * the verdict cannot drift between alternatives.
   */
  /** True when every binder frame is well-formed (non-null binder/identity/key). */
  private static boolean binderFramesOk(List<Binder> binders) {
    if (binders == null) {
      return false;
    }
    for (Binder b : binders) {
      if (b == null || b.id() == null || b.id().key() == null) {
        return false;
      }
    }
    return true;
  }

  /** True when every descriptor rep is present. */
  private static boolean repFramesOk(List<Rep> reps) {
    if (reps == null) {
      return false;
    }
    for (Rep r : reps) {
      if (r == null) {
        return false;
      }
    }
    return true;
  }

  /** True when both binder spines carry identical lane kinds throughout. */
  private static boolean sameBinderKinds(List<Binder> first, List<Binder> other) {
    if (first == null || other == null || first.size() != other.size()) {
      return false;
    }
    for (int i = 0; i < first.size(); i++) {
      Binder a = first.get(i);
      Binder b = other.get(i);
      if (a == null || a.id() == null || a.id().key() == null
          || b == null || b.id() == null || b.id().key() == null) {
        return false;
      }
      if (laneKind(a.reps()) != laneKind(b.reps())) {
        return false;
      }
    }
    return true;
  }

  /** True when both descriptor spines carry identical lane kinds throughout. */
  private static boolean sameRepKinds(List<Rep> first, List<Rep> other) {
    if (first == null || other == null || first.size() != other.size()) {
      return false;
    }
    for (int i = 0; i < first.size(); i++) {
      Rep a = first.get(i);
      Rep b = other.get(i);
      if (a == null || b == null) {
        return false;
      }
      char ka = a.isRef() ? 'r' : a.isVoid() ? 'v' : 'w';
      char kb = b.isRef() ? 'r' : b.isVoid() ? 'v' : 'w';
      if (ka != kb) {
        return false;
      }
    }
    return true;
  }

  /**
   * True when a binder spine and a descriptor spine carry identical lane
   * kinds throughout (the {@link #matchDirectWhnf} agreement check).
   * Malformed frames refuse: the old signature compare dereferenced the
   * binder signature without a null check and could only reach this
   * point after {@code validBinders}, so verdicts on admitted shapes are
   * unchanged and malformed shapes now refuse cleanly instead.
   */
  private static boolean binderKindsMatchReps(List<Binder> binders, List<Rep> reps) {
    if (binders == null || reps == null || binders.size() != reps.size()) {
      return false;
    }
    for (int i = 0; i < binders.size(); i++) {
      Binder b = binders.get(i);
      Rep r = reps.get(i);
      if (b == null || b.id() == null || b.id().key() == null || r == null) {
        return false;
      }
      char rk = r.isRef() ? 'r' : r.isVoid() ? 'v' : 'w';
      if (laneKind(b.reps()) != rk) {
        return false;
      }
    }
    return true;
  }

  private static char laneKind(List<Rep> reps) {
    if (reps == null || reps.size() != 1 || reps.get(0) == null) {
      return 'z';
    }
    Rep r = reps.get(0);
    return r.isRef() ? 'r' : r.isVoid() ? 'v' : 'w';
  }


  /**
   * w279-s3c: projected key of an identity-case chain
   * ({@code case b of _ -> b} / {@code case b of b' -> b'}), or null on
   * any other shape. Leading ticks on the scrutinee and the result are
   * peeled with the same fused {@code prof} reporting as the outer
   * projection (see Note [Tick-transparent selector admission]); the
   * single default alternative must return the scrutinee variable or
   * the case binder, both bound inside the alternative.
   */
  private static String identityCaseProjection(CaseE ic) {
    Peeled scrut = peel(ic.scrut());
    String scrutKey = scrut.prof() ? null : projectionKey(scrut.expr());
    if (scrutKey == null) {
      return null;
    }
    if (ic.alts() == null || ic.alts().size() != 1) {
      return null;
    }
    Alt a = ic.alts().get(0);
    if (a == null
        || !"default".equals(a.c())
        || (a.binders() != null && !a.binders().isEmpty())) {
      return null;
    }
    Peeled rhs = peel(a.rhs());
    String by = rhs.prof() ? null : projectionKey(rhs.expr());
    if (by == null) {
      return null;
    }
    if (by.equals(scrutKey)) {
      return by;
    }
    if (ic.binder() != null
        && ic.binder().id() != null
        && by.equals(ic.binder().id().key())) {
      return scrutKey;
    }
    return null;
  }

  /**
   * w280-s3c: key projected by a nullary variable or a nested
   * identity-case chain ({@code case (case b of _ -> b) of _ -> b} and
   * {@code case b of _ -> case b of _ -> b}, the shapes strict
   * tuple/record forcing emits around demanded fields), or null on any
   * other shape. Every intermediate name is bound inside its chain link,
   * so the free-variable accounting in {@link #match} is unchanged; a
   * foreign inner variable fails the equality check in
   * {@link #identityCaseProjection} and refuses.
   */
  private static String projectionKey(Expr e) {
    if (e instanceof App a
        && a.args() != null
        && a.args().isEmpty()
        && a.fun() != null
        && a.fun().key() != null) {
      return a.fun().key();
    }
    if (e instanceof CaseE ic) {
      return identityCaseProjection(ic);
    }
    return null;
  }

  /**
   * Note [W281 nested selector elision]
   * ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
   * A chained selector (`case t of {P .. a .. -> case a of {Q .. b .. -> b}}`,
   * and deeper nestings of the same shape) pays one updatable thunk plus
   * one case frame per link when lowered link-by-link. The composed ref
   * path in {@link NestedSpec} addresses the innermost field directly
   * from the outer target, so every intermediate link elides: the value
   * is the same field reference the innermost case would return, forced
   * by the same single demand on the target. Fail closed exactly like
   * {@link #match}: ticks peel (a {@code prof} tick refuses), every link
   * scrutinizes a binder of the enclosing alternative and projects a
   * single-lane reference binder through one data alternative, no
   * binder reuses the target key, and a present constructor descriptor
   * must saturate the binder spine and agree on lane kinds. Word-lane
   * links refuse here (the single-link word shape stays {@link #match}'s
   * job); a plain (depth-one) selector is not nested and refuses.
   */
  record NestedSpec(String targetKey, List<String> conKeys, List<Integer> refPath) {
    NestedSpec {
      // W293: plain loops (short-circuit order preserved from the old
      // stream shape): streams allocated a spliterator plus lambda per
      // construction on the nested-match success path.
      boolean bad = targetKey == null || conKeys == null || refPath == null
          || conKeys.size() != refPath.size() || refPath.size() < 2;
      if (!bad) {
        for (String conKey : conKeys) {
          if (conKey == null) {
            bad = true;
            break;
          }
        }
      }
      if (!bad) {
        for (Integer link : refPath) {
          if (link == null || link < 0) {
            bad = true;
            break;
          }
        }
      }
      if (bad) {
        throw new IllegalArgumentException(
            "nested selector needs a target and a >=2 ref path with constructors");
      }
      conKeys = List.copyOf(conKeys);
      refPath = List.copyOf(refPath);
    }

    /** Number of selector links in the chain (outer link first). */
    int depth() {
      return refPath.size();
    }

    /** Intermediate selector links elided by composing the whole path. */
    int elidedIntermediates() {
      return depth() - 1;
    }

    boolean elidesIntermediate() {
      return depth() >= 2;
    }

    /** Emitted bytes of the composed projection (one link pair each, plus return). */
    int emittedBytes() {
      return depth() * NESTED_LINK_BYTES + 1;
    }

    /** True when the composed projection fits the Graal budget (see the budget note). */
    boolean fitsGraalInline() {
      return SelectorThunkLowering.fitsGraalInline(emittedBytes());
    }
  }

  /** Match a chained (nested) selector; see Note [W281 nested selector elision]. */
  static Optional<NestedSpec> matchNested(Bind bind, Map<String, Constructor> ctors) {
    if (!enabled() || bind == null || bind.binder() == null || bind.rhs() == null) {
      return Optional.empty();
    }
    if (!(bind.rhs() instanceof Closure cl) || cl.args() == null || cl.body() == null
        || !cl.args().isEmpty() || !"updatable".equals(cl.update())) {
      return Optional.empty();
    }
    Peeled body = peel(cl.body());
    if (body.prof() || !(body.expr() instanceof CaseE c)) {
      return Optional.empty();
    }
    Peeled scrut = peel(c.scrut());
    if (scrut.prof() || !(scrut.expr() instanceof App s) || s.args() == null
        || !s.args().isEmpty() || s.fun() == null || s.fun().key() == null
        || Admission.isAbsentSumBottom(s.fun())) {
      return Optional.empty();
    }
    String target = s.fun().key();
    if (c.alts() == null || c.alts().size() != 1) {
      return Optional.empty();
    }
    Alt alt = c.alts().get(0);
    if (alt == null || !"data".equals(alt.c()) || !validBinders(alt.binders(), target)
        || (c.binder() != null && c.binder().id() != null
            && target.equals(c.binder().id().key()))) {
      return Optional.empty();
    }
    List<Binder> binders = alt.binders();
    String conKey = alt.con() == null ? null : alt.con().key();
    List<String> conKeys = new ArrayList<>();
    List<Integer> refPath = new ArrayList<>();
    Expr e = alt.rhs();
    while (true) {
      Peeled p = peel(e);
      if (p.prof() || p.expr() == null) {
        return Optional.empty();
      }
      if (p.expr() instanceof App proj) {
        if (proj.args() == null || !proj.args().isEmpty() || proj.fun() == null
            || proj.fun().key() == null) {
          return Optional.empty();
        }
        int ref = refIndexOfKey(binders, proj.fun().key());
        if (ref < 0 || !descMatches(ctors, conKey, binders)) {
          return Optional.empty();
        }
        conKeys.add(conKey);
        refPath.add(ref);
        break;
      }
      if (!(p.expr() instanceof CaseE ic)) {
        return Optional.empty();
      }
      Peeled is = peel(ic.scrut());
      if (is.prof() || !(is.expr() instanceof App sa) || sa.args() == null
          || !sa.args().isEmpty() || sa.fun() == null || sa.fun().key() == null) {
        return Optional.empty();
      }
      int ref = refIndexOfKey(binders, sa.fun().key());
      if (ref < 0 || !descMatches(ctors, conKey, binders)
          || ic.alts() == null || ic.alts().size() != 1) {
        return Optional.empty();
      }
      Alt ia = ic.alts().get(0);
      if (ia == null || !"data".equals(ia.c()) || !validBinders(ia.binders(), target)
          || (ic.binder() != null && ic.binder().id() != null
              && target.equals(ic.binder().id().key()))) {
        return Optional.empty();
      }
      conKeys.add(conKey);
      refPath.add(ref);
      binders = ia.binders();
      conKey = ia.con() == null ? null : ia.con().key();
      e = ia.rhs();
    }
    boolean nullCon = false;
    for (String ck : conKeys) {
      if (ck == null) {
        nullCon = true;
        break;
      }
    }
    if (conKeys.size() < 2 || nullCon) {
      return Optional.empty();
    }
    // W291: refuse chains past the Graal budget (see the budget note);
    // deeper chains keep the legacy link-by-link thunk path.
    if (conKeys.size() > MAX_GRAAL_NESTED_DEPTH) {
      return Optional.empty();
    }
    return Optional.of(new NestedSpec(target, conKeys, refPath));
  }

  /** Non-empty, well-framed, duplicate-free binder spine not shadowing {@code target}. */
  private static boolean validBinders(List<Binder> binders, String target) {
    if (binders == null || binders.isEmpty()) {
      return false;
    }
    for (int i = 0; i < binders.size(); i++) {
      Binder b = binders.get(i);
      if (b == null || b.id() == null || b.id().key() == null || target.equals(b.id().key())) {
        return false;
      }
      for (int j = 0; j < i; j++) {
        if (b.id().key().equals(binders.get(j).id().key())) {
          return false;
        }
      }
    }
    return true;
  }

  /**
   * Note [W293 fused nested ref scan]
   * ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
   * {@link #matchNested} used to scan the spine twice per link:
   * {@code binderPos} to locate the projected binder, then
   * {@code refIndexAt} (which re-read the projected lane and re-walked
   * the prefix through {@code laneIndicesAt}) to count its reference
   * lane. One pass now locates and counts together: single-lane
   * reference binders before the match increment the count exactly as
   * the lane walks did (zero-width and word lanes count in neither
   * numbering here), and the projected binder must ride a single
   * reference lane. A malformed frame before the match refuses (-1);
   * {@code matchNested} has already run {@code validBinders} on each
   * spine, so this is unreachable on its admitted shapes and verdicts
   * are unchanged.
   */
  private static int refIndexOfKey(List<Binder> binders, String key) {
    if (binders == null || key == null) {
      return -1;
    }
    int refs = 0;
    for (int i = 0; i < binders.size(); i++) {
      Binder b = binders.get(i);
      if (b == null || b.id() == null || b.id().key() == null) {
        return -1;
      }
      Rep lane = singleLane(b);
      if (key.equals(b.id().key())) {
        return lane != null && lane.isRef() ? refs : -1;
      }
      if (lane != null && !lane.isVoid() && lane.isRef()) {
        refs++;
      }
    }
    return -1;
  }

  private static int binderPos(List<Binder> binders, String key) {
    for (int i = 0; i < binders.size(); i++) {
      if (key.equals(binders.get(i).id().key())) {
        return i;
      }
    }
    return -1;
  }

  /**
   * Note [Single-scan lane indices]
   * ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
   * A mixed word/ref constructor spine used to be walked twice per
   * projected field: {@code refIndexAt} counted reference lanes before
   * the binder, {@code wordIndexAt} counted word lanes before it, each
   * re-reading every earlier binder's reps. {@link #laneIndicesAt} counts
   * both lane kinds in one flattened pass over the spine prefix (the
   * projected binder's own reps are read once to validate its single
   * non-void lane), so {@link #matchDirectWhnf} pays one spine walk per
   * projection. W293: nested-selector matching uses the fused
   * {@code refIndexOfKey} scan instead (see Note [W293 fused nested ref
   * scan] above).
   */
  record LaneIndices(int refIndex, int wordIndex) {}

  /**
   * Both lane counts before {@code pos} in one pass, or {@code (-1, -1)}
   * when the spine/position is malformed or the projected binder does
   * not ride exactly one non-void lane. Zero-width and non-singleton
   * lanes before {@code pos} count in neither numbering, matching the
   * old per-kind walks.
   */
  static LaneIndices laneIndicesAt(List<Binder> binders, int pos) {
    if (binders == null || pos < 0 || pos >= binders.size()) {
      return new LaneIndices(-1, -1);
    }
    Rep projected = singleLane(binders.get(pos));
    if (projected == null || projected.isVoid()) {
      return new LaneIndices(-1, -1);
    }
    int refs = 0;
    int words = 0;
    for (int i = 0; i < pos; i++) {
      Rep lane = binders.get(i) == null ? null : singleLane(binders.get(i));
      if (lane != null && !lane.isVoid()) {
        if (lane.isRef()) {
          refs++;
        } else {
          words++;
        }
      }
    }
    return new LaneIndices(refs, words);
  }

  /** The binder's sole lane, or null when it rides zero or several reps. */
  private static Rep singleLane(Binder b) {
    if (b == null || b.reps() == null || b.reps().size() != 1) {
      return null;
    }
    return b.reps().get(0);
  }

  /**
   * Note [W283 direct WHNF field selection]
   * ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
   * A field selection whose scrutinee is already in WHNF needs no
   * updatable selector thunk and no case frame: the field lane can be
   * addressed directly. "Already WHNF" is proven only two ways, both
   * fail closed: the scrutinee is a {@link ConE} (the constructor is
   * literally present, so the matching alternative's lane is known —
   * even on a multi-constructor type), or the scrutinee is a nullary
   * variable the caller proves WHNF ({@code whnfVars}, e.g. a binder of
   * an enclosing case) <em>and</em> its type has exactly one constructor
   * in the descriptor map (so WHNF determines which constructor, and
   * the single data alternative is exhaustive — the same discipline as
   * {@link #match}'s multi-alternative check, strengthened to
   * singleton). A present descriptor must saturate the binder spine
   * and agree on every lane kind; ticks peel except {@code prof}, which
   * refuses so profiling attribution survives on the legacy path (see
   * Note [Tick-transparent selector admission]).
   */
  record DirectWhnfSpec(String conKey, int binderPos, int fieldRefIndex,
      int fieldWordIndex, boolean wordProjection, boolean scrutIsConstructor) {
    DirectWhnfSpec {
      boolean lanesOk = wordProjection
          ? fieldRefIndex == -1 && fieldWordIndex >= 0
          : fieldRefIndex >= 0 && fieldWordIndex == -1;
      if (conKey == null || binderPos < 0 || !lanesOk) {
        throw new IllegalArgumentException(
            "direct WHNF field needs a constructor, a binder position, and one lane");
      }
    }

    /**
     * Note [W287 direct field emission]: a matched spec is proven WHNF
     * (see the admission note above), so the projection needs no
     * updatable selector thunk at all — no BLACKHOLE claim on a fresh
     * thunk header, no {@code SelectorFrame}/{@code ThunkUpdate} frame,
     * and no enter/indirection dispatch. The field lane is read
     * directly off the already-WHNF constructor by
     * {@link SelectorThunkLowering#emitDirectField}.
     */
    boolean skipsBlackholeUpdate() {
      return true;
    }

    /** See {@link #skipsBlackholeUpdate}: no update frame is ever pushed. */
    boolean skipsUpdateFrame() {
      return true;
    }

    /** Emitted bytes of the direct projection (checkcast, getfield, return). */
    int emittedBytes() {
      return DIRECT_FIELD_BYTES;
    }

    /** True when the direct projection fits the Graal budget (see the budget note). */
    boolean fitsGraalInline() {
      return SelectorThunkLowering.fitsGraalInline(emittedBytes());
    }
  }

  /**
   * Emit a direct field projection for {@code spec} (see Note [W287
   * direct field emission] on {@link DirectWhnfSpec}). The
   * operand stack must hold the already-WHNF constructor reference (a
   * {@code ConE} value or a caller-proven WHNF variable — see
   * {@link #matchDirectWhnf}); on return the stack holds the projected
   * field: a plain {@code checkcast} plus {@code getfield r<k>} for a
   * reference lane, {@code getfield w<k>} (long) for a word lane. No
   * allocation, no {@code Thunk.selector}, no enter, no blackhole CAS,
   * no update frame. {@code conClass} is the shape class for the
   * constructor's lane counts (the caller's
   * {@code Con.shape(words, refs)} class); a {@code ConE} scrutinee
   * additionally guarantees the constructor identity at match time, so
   * the cast cannot fail on the matched shape. Fail closed: a null
   * builder or spec raises {@link NullPointerException}, a null shape
   * class raises {@link IllegalArgumentException}, before any emission.
   */
  static void emitDirectField(CodeBuilder cb, DirectWhnfSpec spec, ClassDesc conClass) {
    if (cb == null) {
      throw new NullPointerException("builder");
    }
    if (spec == null) {
      throw new NullPointerException("spec");
    }
    if (conClass == null) {
      throw new IllegalArgumentException("conClass (direct field shape) required");
    }
    cb.checkcast(conClass);
    if (spec.wordProjection()) {
      cb.getfield(conClass, fieldName(true, spec.fieldWordIndex()), ConstantDescs.CD_long);
    } else {
      cb.getfield(conClass, fieldName(false, spec.fieldRefIndex()), ConstantDescs.CD_Object);
    }
  }

  /**
   * Note [Cached selector field names]
   * ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
   * Direct field emission ran a fresh string concat ({@code "r" + k} /
   * {@code "w" + k}) on every projection site. Constructor lanes are
   * small (the Con shapes cap at a handful of fields), so the first
   * eight names per lane kind are interned constants shared by every
   * emission; wider indices keep the one-off concat. A negative index
   * is a malformed spec and refuses fail-closed here as well as in the
   * {@link DirectWhnfSpec} constructor.
   */
  private static final String[] FIELD_NAMES_REF = {"r0", "r1", "r2", "r3", "r4", "r5", "r6", "r7"};
  private static final String[] FIELD_NAMES_WORD = {"w0", "w1", "w2", "w3", "w4", "w5", "w6", "w7"};

  /** Field name for lane {@code index} ({@code r<k>} refs, {@code w<k>} words). */
  static String fieldName(boolean word, int index) {
    if (index < 0) {
      throw new IllegalArgumentException("selector field index must be non-negative: " + index);
    }
    if (index < FIELD_NAMES_REF.length) {
      return word ? FIELD_NAMES_WORD[index] : FIELD_NAMES_REF[index];
    }
    return (word ? "w" : "r") + index;
  }

  /**
   * Match {@code caseE} over {@code scrutinee} (see
   * {@link #matchDirectWhnf}) and, on a match, emit the direct field
   * projection (see {@link #emitDirectField}); returns whether the
   * projection was emitted. Fail closed: any non-match, malformed, or
   * profiling-ticked shape emits nothing and returns false (the caller
   * keeps the legacy thunk/case path, with its blackhole and update
   * overhead intact but sound). A null builder raises
   * {@link NullPointerException} before matching.
   */
  static boolean tryEmitDirectField(CodeBuilder cb, Expr scrutinee, CaseE caseE,
      Set<String> whnfVars, Map<String, Constructor> ctors, ClassDesc conClass) {
    if (cb == null) {
      throw new NullPointerException("builder");
    }
    Optional<DirectWhnfSpec> spec = matchDirectWhnf(scrutinee, caseE, whnfVars, ctors);
    if (spec.isEmpty()) {
      return false;
    }
    emitDirectField(cb, spec.get(), conClass);
    return true;
  }

  /**
   * Emit the composed projection for a nested spec (see Note [W281 nested
   * selector elision] and the W291 budget note above): the operand stack
   * holds the already-WHNF outer constructor; each link emits one
   * {@code checkcast} plus {@code getfield r<k>}, so {@code depth} links
   * stay within {@link #GRAAL_MAX_INLINE_BYTES} exactly when the spec
   * fits. Intermediate fields must already be WHNF constructors (the
   * caller proves it, as for {@link #emitDirectField}); a lazy
   * intermediate keeps the legacy thunk path. Fail closed before any
   * emission: a null builder/spec/list or element raises
   * {@link NullPointerException}, a size mismatch or an over-budget
   * depth raises {@link IllegalArgumentException}.
   */
  static void emitNestedField(CodeBuilder cb, NestedSpec spec, List<ClassDesc> conClasses) {
    if (cb == null) {
      throw new NullPointerException("builder");
    }
    if (spec == null) {
      throw new NullPointerException("spec");
    }
    if (conClasses == null) {
      throw new NullPointerException("conClasses");
    }
    if (conClasses.size() != spec.depth()) {
      throw new IllegalArgumentException(
          "nested selector needs one shape class per link: " + conClasses.size()
              + " classes for depth " + spec.depth());
    }
    if (!spec.fitsGraalInline()) {
      throw new IllegalArgumentException(
          "nested selector depth " + spec.depth() + " exceeds the Graal budget");
    }
    for (ClassDesc conClass : conClasses) {
      if (conClass == null) {
        throw new NullPointerException("conClasses element");
      }
    }
    for (int i = 0; i < spec.depth(); i++) {
      ClassDesc conClass = conClasses.get(i);
      cb.checkcast(conClass);
      cb.getfield(conClass, fieldName(false, spec.refPath().get(i)), ConstantDescs.CD_Object);
    }
  }

  /** Match an already-WHNF single-constructor field selection; see the note above. */
  static Optional<DirectWhnfSpec> matchDirectWhnf(Expr scrutinee, CaseE caseE,
      Set<String> whnfVars, Map<String, Constructor> ctors) {
    if (!enabled() || scrutinee == null || caseE == null || caseE.alts() == null
        || caseE.alts().size() != 1) {
      return Optional.empty();
    }
    Alt alt = caseE.alts().get(0);
    if (alt == null || !"data".equals(alt.c()) || alt.con() == null
        || alt.con().key() == null) {
      return Optional.empty();
    }
    String conKey = alt.con().key();
    Peeled caseScrut = peel(caseE.scrut());
    Peeled scrut = peel(scrutinee);
    if (caseScrut.prof() || scrut.prof() || caseScrut.expr() == null) {
      return Optional.empty();
    }
    String targetKey = null;
    boolean scrutIsCon = false;
    ConE conE = null;
    if (scrut.expr() instanceof ConE ce) {
      if (ce.con() == null || ce.con().key() == null || ce.args() == null
          || !conKey.equals(ce.con().key())
          || !(caseScrut.expr() instanceof ConE cse) || cse.con() == null
          || !conKey.equals(cse.con().key())) {
        return Optional.empty();
      }
      scrutIsCon = true;
      conE = ce;
    } else if (scrut.expr() instanceof App a && a.args() != null && a.args().isEmpty()
        && a.fun() != null && a.fun().key() != null && whnfVars != null
        && whnfVars.contains(a.fun().key()) && !Admission.isAbsentSumBottom(a.fun())
        && caseScrut.expr() instanceof App ca && ca.args() != null
        && ca.args().isEmpty() && ca.fun() != null
        && a.fun().key().equals(ca.fun().key())) {
      targetKey = a.fun().key();
    } else {
      return Optional.empty();
    }
    if (!validBinders(alt.binders(), targetKey == null ? "" : targetKey)
        || (targetKey != null && caseE.binder() != null && caseE.binder().id() != null
            && targetKey.equals(caseE.binder().id().key()))) {
      return Optional.empty();
    }
    Peeled rhs = peel(alt.rhs());
    String projKey = rhs.prof() ? null : projectionKey(rhs.expr());
    int pos = projKey == null ? -1 : binderPos(alt.binders(), projKey);
    if (pos < 0) {
      return Optional.empty();
    }
    List<Rep> projectedReps = alt.binders().get(pos).reps();
    if (projectedReps == null || projectedReps.size() != 1 || projectedReps.get(0) == null
        || projectedReps.get(0).isVoid()) {
      return Optional.empty();
    }
    boolean wordProj = !projectedReps.get(0).isRef();
    // One flattened spine pass for both lane numberings (see Note
    // [Single-scan lane indices]); the projected lane kind above picks
    // which count addresses the field.
    LaneIndices lanes = laneIndicesAt(alt.binders(), pos);
    int refIndex = wordProj ? -1 : lanes.refIndex();
    int wordIndex = wordProj ? lanes.wordIndex() : -1;
    if (wordProj ? wordIndex < 0 : refIndex < 0) {
      return Optional.empty();
    }
    Constructor desc = ctors == null ? null : ctors.get(conKey);
    if (scrutIsCon) {
      if (pos >= conE.args().size() || conE.args().get(pos) == null) {
        return Optional.empty();
      }
      if (desc != null && desc.fieldReps() != null
          && (!descMatches(ctors, conKey, alt.binders())
              || !binderKindsMatchReps(alt.binders(), desc.fieldReps()))) {
        return Optional.empty();
      }
    } else {
      // WHNF alone does not name the constructor: the descriptor must
      // prove this type's sole constructor, saturated and lane-agreeing.
      if (desc == null || desc.fieldReps() == null || desc.tycon() == null
          || desc.tycon().key() == null || !descMatches(ctors, conKey, alt.binders())
          || !binderKindsMatchReps(alt.binders(), desc.fieldReps())) {
        return Optional.empty();
      }
      // W293: stop at the second constructor for this tycon; the refusal
      // verdict (!= 1) is already decided.
      int tyconCons = 0;
      for (Constructor dc : ctors.values()) {
        if (dc != null && dc.tycon() != null && desc.tycon().key().equals(dc.tycon().key())) {
          tyconCons++;
          if (tyconCons > 1) {
            break;
          }
        }
      }
      if (tyconCons != 1) {
        return Optional.empty();
      }
    }
    return Optional.of(new DirectWhnfSpec(conKey, pos, refIndex, wordIndex, wordProj, scrutIsCon));
  }

  /**
   * Present descriptors must saturate the spine and agree on lane kinds.
   * W293: the old {@code pos} parameter was never read in the body (the
   * saturation and lane-agreement scans cover the whole spine), so it is
   * gone; callers no longer keep a binder position alive purely to pass
   * it here, which is what lets {@link #matchNested} fuse its scans.
   */
  private static boolean descMatches(Map<String, Constructor> ctors, String conKey,
      List<Binder> binders) {
    if (conKey == null || ctors == null) {
      return true;
    }
    Constructor d = ctors.get(conKey);
    if (d == null || d.fieldReps() == null) {
      return true;
    }
    if (!PapSpecializer.saturated(binders.size(), d.fieldReps().size())) {
      return false;
    }
    for (int i = 0; i < binders.size(); i++) {
      Rep dr = d.fieldReps().get(i);
      List<Rep> br = binders.get(i).reps();
      if (dr == null) {
        return false;
      }
      if (br != null && br.size() == 1 && br.get(0) != null
          && (dr.isRef() != br.get(0).isRef() || dr.isVoid() != br.get(0).isVoid())) {
        return false;
      }
    }
    return true;
  }

}
