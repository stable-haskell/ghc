// SPDX-License-Identifier: Apache-2.0
package ghcjvm.compiler;

import java.lang.constant.MethodTypeDesc;
import java.util.List;

/**
 * w276-s2c: partial-application arity specialization for closure imports.
 *
 * <p>Cross-module {@code $direct} sites minted by {@link ImportDirectLowering}
 * carry the supplied argument count as a static bootstrap argument and the
 * lane signature as the site type. For {@code containers-0.8} / {@code
 * bytestring} closure imports the callee module's {@code $direct} worker is
 * emitted for exactly its saturated lane shape, so a site whose supplied
 * arity disagrees with its non-{@code Fiber} lane count names a worker shape
 * that does not exist (a partial or oversaturated application seen through a
 * truncated descriptor): a broken direct descriptor. The same applies to a
 * saturated site whose lane kinds (word vs boxed, w277-s2c) or return lane
 * (boxed vs {@code UnboxedRet} carrier) disagree with the worker clone.
 * Such sites must fail closed to the legacy register/{@code Pap} path,
 * which materializes the partial application correctly.
 *
 * <p>The tightening is scoped to those closure-import units. Every other
 * unit keeps {@link ImportDirectLowering}'s established leniency (arity is
 * not tied to the lane count; probe shapes pin wider arities), so shipped
 * bytecode for existing callers is unchanged.
 */
public final class PapSpecializer {
  private PapSpecializer() {}

  /** Supplied-versus-expected arity relation for one application. */
  public enum Relation { SATURATED, PARTIAL, OVERSATURATED, UNKNOWN }

  /** Classify {@code supplied} arguments against an expected arity ({@code <0} = unknown). */
  public static Relation classify(int supplied, int expected) {
    if (expected < 0 || supplied < 0) {
      return Relation.UNKNOWN;
    }
    if (supplied < expected) {
      return Relation.PARTIAL;
    }
    if (supplied > expected) {
      return Relation.OVERSATURATED;
    }
    return Relation.SATURATED;
  }

  /** True when {@code supplied} exactly saturates {@code expected}. */
  public static boolean saturated(int supplied, int expected) {
    return classify(supplied, expected) == Relation.SATURATED;
  }

  /**
   * Note [W278 known-fun Pap elimination]
   * ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
   * A saturated application of a statically known function can be
   * inlined directly at the call site: no heap {@code Pap} closure is
   * allocated to carry the supplied arguments. Every other shape must
   * allocate (or go through the indirect apply path): an unknown
   * function is applied through its heap object, a partial application
   * materializes a {@code Pap} holding the supplied prefix, an
   * oversaturated application applies the saturated result through the
   * apply chain, and an unknown/negative arity fails closed. The
   * verdict is purely arity-plus-knownness; lane/descriptor soundness
   * for a concrete site is {@link #canInlineSaturatedSite}'s job.
   * {@code remainingArity} is {@code expected - supplied} for a known
   * partial application, {@code 0} when saturated, and {@code -1}
   * (unknown) otherwise: no caller may consume a guessed remainder.
   */
  public record InlineDecision(
      Relation relation, boolean inlineSaturated, boolean allocatesHeapPap,
      int remainingArity, String reason) {}

  /** Inline-vs-heap-{@code Pap} verdict for one application (see Note above). */
  public static InlineDecision decideInline(int supplied, int expected, boolean knownFun) {
    Relation rel = classify(supplied, expected);
    int remaining = rel == Relation.SATURATED ? 0
        : rel == Relation.PARTIAL ? expected - supplied : -1;
    if (!knownFun) {
      return new InlineDecision(rel, false, true, remaining, "known-fun-missing");
    }
    return switch (rel) {
      case SATURATED -> new InlineDecision(rel, true, false, 0, "known-fun-saturated");
      case PARTIAL -> new InlineDecision(rel, false, true, remaining, "partial-pap");
      case OVERSATURATED -> new InlineDecision(rel, false, true, -1, "oversaturated-apply-chain");
      case UNKNOWN -> new InlineDecision(rel, false, true, -1, "unknown-arity");
    };
  }

  /**
   * w284-s6a low-arity specialization bound: unary/binary (and nullary)
   * applications dominate PAP sites, so their verdicts are precomputed
   * once at class init instead of allocating a fresh {@link InlineDecision}
   * (or a {@code MethodTypeDesc} site type) per call site. Wider arities
   * fall back to the general descriptor path -- never silently guessed.
   */
  public static final int MAX_LOW_ARITY_SPECIALIZATION = 2;

  private static final InlineDecision LOW_ARITY_FALLBACK = new InlineDecision(
      Relation.UNKNOWN, false, true, -1, "low-arity-fallback-general-path");

  /** Cached {@code [supplied][expected][knownFun?1:0]} for arities 0..2. */
  private static final InlineDecision[][][] LOW_ARITY_CACHE = buildLowArityCache();

  private static InlineDecision[][][] buildLowArityCache() {
    InlineDecision[][][] cache = new InlineDecision[3][3][2];
    for (int s = 0; s <= MAX_LOW_ARITY_SPECIALIZATION; s++) {
      for (int e = 0; e <= MAX_LOW_ARITY_SPECIALIZATION; e++) {
        cache[s][e][0] = decideInline(s, e, false);
        cache[s][e][1] = decideInline(s, e, true);
      }
    }
    return cache;
  }

  /**
   * Low-arity verdict for 0..2 supplied/expected args: the identical
   * cached instance on every call (zero per-site allocation, no new
   * constant-pool descriptors). Out-of-range or negative coordinates
   * return the shared fail-closed fallback (allocating, remainder
   * unknown); callers needing a verdict there use the general path.
   */
  public static InlineDecision decideLowArityPap(int supplied, int expected, boolean knownFun) {
    if (supplied < 0 || expected < 0 || supplied > MAX_LOW_ARITY_SPECIALIZATION
        || expected > MAX_LOW_ARITY_SPECIALIZATION) {
      return LOW_ARITY_FALLBACK;
    }
    return LOW_ARITY_CACHE[supplied][expected][knownFun ? 1 : 0];
  }

  /** Int-only low-arity saturation test: no descriptor or list allocation. */
  public static boolean isLowAritySaturated(int supplied, int expected, boolean knownFun) {
    return knownFun && supplied >= 0 && supplied == expected
        && expected <= MAX_LOW_ARITY_SPECIALIZATION;
  }

  /**
   * Note [W289 exact-arity Pap specialization]
   * ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
   * Higher-order combinators (folds, zipWith, strict-container inserts)
   * saturate at arities 3..5 -- above the w284 low-arity (0..2) cache --
   * so every HOF site re-derived a fresh {@link InlineDecision} and
   * re-scanned its descriptor. Exact-arity verdicts for 0..5 supplied /
   * expected counts are precomputed once and shared (identical instance
   * per coordinate triple, zero per-site allocation); wider or negative
   * coordinates return the shared fail-closed fallback and callers use
   * the general {@link #decideInline} path -- never a guessed verdict.
   */
  public static final int MAX_EXACT_ARITY_SPECIALIZATION = 5;

  private static final InlineDecision EXACT_FALLBACK = new InlineDecision(
      Relation.UNKNOWN, false, true, -1, "exact-arity-fallback-general-path");

  /** Cached {@code [supplied][expected][knownFun?1:0]} for arities 0..5. */
  private static final InlineDecision[][][] EXACT_ARITY_CACHE = buildExactArityCache();

  private static InlineDecision[][][] buildExactArityCache() {
    int n = MAX_EXACT_ARITY_SPECIALIZATION + 1;
    InlineDecision[][][] cache = new InlineDecision[n][n][2];
    for (int s = 0; s < n; s++) {
      for (int e = 0; e < n; e++) {
        cache[s][e][0] = decideInline(s, e, false);
        cache[s][e][1] = decideInline(s, e, true);
      }
    }
    return cache;
  }

  /**
   * Exact-arity verdict for 0..5 supplied/expected args: the identical
   * cached instance on every call. Out-of-range or negative coordinates
   * return the shared fail-closed fallback (allocating, remainder
   * unknown); callers needing a verdict there use the general path.
   */
  public static InlineDecision decideExactArityPap(
      int supplied, int expected, boolean knownFun) {
    if (supplied < 0 || expected < 0 || supplied > MAX_EXACT_ARITY_SPECIALIZATION
        || expected > MAX_EXACT_ARITY_SPECIALIZATION) {
      return EXACT_FALLBACK;
    }
    return EXACT_ARITY_CACHE[supplied][expected][knownFun ? 1 : 0];
  }

  /** Int-only exact-arity saturation test (0..5): no record allocation. */
  public static boolean isExactAritySaturated(int supplied, int expected, boolean knownFun) {
    return knownFun && supplied >= 0 && supplied == expected
        && expected <= MAX_EXACT_ARITY_SPECIALIZATION;
  }

  /**
   * Note [W290 wide exact-arity Pap specialization]
   * ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
   * Saturated shapes above the w289 exact tier (0..5) -- strict-container
   * keyed operations with a leading dictionary ({@code insertWithKey},
   * {@code findWithDefault}, {@code mapAccumWithKey} at arities 6..8 in
   * their JSTG spelling) and wide HOF sites -- re-derived a fresh
   * {@link InlineDecision} and re-scanned the descriptor per site.
   * Exact-arity verdicts for 0..8 supplied/expected counts are
   * precomputed once and shared (identical instance per coordinate
   * triple, zero per-site allocation), widening the w289 tier without
   * changing it: {@link #decideExactArityPap} keeps its 0..5 bound and
   * {@code exact-arity-fallback} verdicts. Wider or negative
   * coordinates return the shared fail-closed fallback; callers use
   * the general {@link #decideInline} path -- never a guessed verdict.
   */
  public static final int MAX_WIDE_ARITY_SPECIALIZATION = 8;

  private static final InlineDecision WIDE_FALLBACK = new InlineDecision(
      Relation.UNKNOWN, false, true, -1, "wide-arity-fallback-general-path");

  /** Cached {@code [supplied][expected][knownFun?1:0]} for arities 0..8. */
  private static final InlineDecision[][][] WIDE_ARITY_CACHE = buildWideArityCache();

  private static InlineDecision[][][] buildWideArityCache() {
    int n = MAX_WIDE_ARITY_SPECIALIZATION + 1;
    InlineDecision[][][] cache = new InlineDecision[n][n][2];
    for (int s = 0; s < n; s++) {
      for (int e = 0; e < n; e++) {
        cache[s][e][0] = decideInline(s, e, false);
        cache[s][e][1] = decideInline(s, e, true);
      }
    }
    return cache;
  }

  /**
   * Wide exact-arity verdict for 0..8 supplied/expected args: the
   * identical cached instance on every call. Out-of-range or negative
   * coordinates return the shared fail-closed fallback (see Note).
   */
  public static InlineDecision decideWideArityPap(
      int supplied, int expected, boolean knownFun) {
    if (supplied < 0 || expected < 0 || supplied > MAX_WIDE_ARITY_SPECIALIZATION
        || expected > MAX_WIDE_ARITY_SPECIALIZATION) {
      return WIDE_FALLBACK;
    }
    return WIDE_ARITY_CACHE[supplied][expected][knownFun ? 1 : 0];
  }

  /** Int-only wide-arity saturation test (0..8): no record allocation. */
  public static boolean isWideAritySaturated(int supplied, int expected, boolean knownFun) {
    return knownFun && supplied >= 0 && supplied == expected
        && expected <= MAX_WIDE_ARITY_SPECIALIZATION;
  }

  /**
   * w290-e03: opaque-Pap verdicts widened to exact coordinates 0..8
   * (every count in range), precomputed once and shared per coordinate
   * triple -- the wide-arity {@link #decideOpaquePapExact} tier.
   * Out-of-range or negative coordinates delegate to
   * {@link #decideOpaquePap} unchanged; no coordinate ever guesses.
   */
  private static final InlineDecision[][][] OPAQUE_WIDE_CACHE = buildOpaqueWideCache();

  private static InlineDecision[][][] buildOpaqueWideCache() {
    int n = MAX_WIDE_ARITY_SPECIALIZATION + 1;
    InlineDecision[][][] cache = new InlineDecision[n][n][n];
    for (int a = 0; a < n; a++) {
      for (int e = 0; e < n; e++) {
        for (int s = 0; s < n; s++) {
          cache[a][e][s] = decideOpaquePap(a, e, s);
        }
      }
    }
    return cache;
  }

  /** Cached wide exact-coordinate opaque-Pap verdict (see field note). */
  public static InlineDecision decideOpaquePapWide(
      int alreadySupplied, int expectedArity, int nowSupplied) {
    if (alreadySupplied < 0 || expectedArity < 0 || nowSupplied < 0
        || alreadySupplied > MAX_WIDE_ARITY_SPECIALIZATION
        || expectedArity > MAX_WIDE_ARITY_SPECIALIZATION
        || nowSupplied > MAX_WIDE_ARITY_SPECIALIZATION) {
      return decideOpaquePap(alreadySupplied, expectedArity, nowSupplied);
    }
    return OPAQUE_WIDE_CACHE[alreadySupplied][expectedArity][nowSupplied];
  }

  /**
   * True when a known function saturated by {@code supplied} args inlines,
   * Pap-free. w289-e03: pure int arithmetic -- the saturated verdict of
   * {@link #decideInline} without allocating its record per site.
   */
  public static boolean canInlineSaturated(int supplied, int expected, boolean knownFun) {
    return knownFun && supplied >= 0 && supplied == expected;
  }

  /**
   * True when this application shape must allocate a heap {@code Pap} (or
   * apply indirectly): exactly the negation of {@link #canInlineSaturated}
   * (every non-saturated {@link #decideInline} verdict allocates).
   */
  public static boolean allocatesHeapPap(int supplied, int expected, boolean knownFun) {
    return !canInlineSaturated(supplied, expected, knownFun);
  }

  /**
   * Note [W279 opaque-Pap fast saturation]
   * ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
   * A higher-order argument seen only as an opaque heap {@code Pap}
   * (the {@code map}/{@code foldr} function argument) fails {@link
   * #decideInline}'s known-fun gate and always allocates. When the
   * underlying arity is known, the verdict needs only counts: a Pap
   * already carrying {@code alreadySupplied} arguments plus the
   * {@code nowSupplied} arguments the enclosing applicative site
   * supplies saturates inline -- no fresh {@code Pap} is materialized
   * -- exactly when the total equals the expected arity (the
   * {@code fusion} shape: the HOF body applies its argument once per
   * element, so each application is Pap-free). A still-partial total
   * keeps its exact remainder; oversaturated, negative, unknown-arity,
   * and overflowing counts fail closed to the allocating path.
   */
  public static InlineDecision decideOpaquePap(
      int alreadySupplied, int expectedArity, int nowSupplied) {
    if (expectedArity < 0 || alreadySupplied < 0 || nowSupplied < 0) {
      return new InlineDecision(Relation.UNKNOWN, false, true, -1, "opaque-pap-unknown-arity");
    }
    if (nowSupplied > Integer.MAX_VALUE - alreadySupplied) {
      return new InlineDecision(Relation.UNKNOWN, false, true, -1, "opaque-pap-overflow");
    }
    int total = alreadySupplied + nowSupplied;
    Relation rel = classify(total, expectedArity);
    return switch (rel) {
      case SATURATED -> new InlineDecision(rel, true, false, 0, "opaque-pap-saturated");
      case PARTIAL -> new InlineDecision(rel, false, true, expectedArity - total,
          "opaque-pap-partial");
      case OVERSATURATED -> new InlineDecision(rel, false, true, -1, "opaque-pap-oversaturated");
      case UNKNOWN -> new InlineDecision(rel, false, true, -1, "opaque-pap-unknown-arity");
    };
  }

  /**
   * w289-e03: opaque-Pap verdicts for exact coordinates (every count
   * 0..5 -- the per-element HOF application shape, where each site
   * supplies one argument to a prefix-carrying Pap) precomputed once
   * and shared per coordinate triple. Out-of-range or negative
   * coordinates delegate to {@link #decideOpaquePap} unchanged (same
   * verdict, fresh instance); no coordinate ever guesses.
   */
  private static final InlineDecision[][][] OPAQUE_EXACT_CACHE = buildOpaqueExactCache();

  private static InlineDecision[][][] buildOpaqueExactCache() {
    int n = MAX_EXACT_ARITY_SPECIALIZATION + 1;
    InlineDecision[][][] cache = new InlineDecision[n][n][n];
    for (int a = 0; a < n; a++) {
      for (int e = 0; e < n; e++) {
        for (int s = 0; s < n; s++) {
          cache[a][e][s] = decideOpaquePap(a, e, s);
        }
      }
    }
    return cache;
  }

  /** Cached exact-coordinate opaque-Pap verdict (see field note above). */
  public static InlineDecision decideOpaquePapExact(
      int alreadySupplied, int expectedArity, int nowSupplied) {
    if (alreadySupplied < 0 || expectedArity < 0 || nowSupplied < 0
        || alreadySupplied > MAX_EXACT_ARITY_SPECIALIZATION
        || expectedArity > MAX_EXACT_ARITY_SPECIALIZATION
        || nowSupplied > MAX_EXACT_ARITY_SPECIALIZATION) {
      return decideOpaquePap(alreadySupplied, expectedArity, nowSupplied);
    }
    return OPAQUE_EXACT_CACHE[alreadySupplied][expectedArity][nowSupplied];
  }

  /**
   * True when an opaque Pap saturated by prefix + site arguments inlines
   * Pap-free. w289-e03: pure int arithmetic (the {@code now == expected -
   * already} form cannot overflow: both operands are non-negative, so
   * their difference is exact) with the identical saturated verdict as
   * {@link #decideOpaquePap}, no record allocation per element site.
   */
  public static boolean canInlineSaturatedOpaquePap(
      int alreadySupplied, int expectedArity, int nowSupplied) {
    return alreadySupplied >= 0 && expectedArity >= 0 && nowSupplied >= 0
        && nowSupplied == expectedArity - alreadySupplied;
  }

  /**
   * Note [W280 chained opaque-Pap saturation]
   * ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
   * Fusion shapes apply a higher-order argument through intermediate
   * partial applications ({@code ((f x) y) z}), so one opaque Pap may
   * be further supplied by several successive stages, not one site.
   * The verdict sums {@code alreadySupplied} plus every stage count
   * with overflow checking: only a final total exactly saturating
   * {@code expectedArity} inlines Pap-free. A stage that saturates or
   * overshoots before the last stage goes through the apply chain
   * (oversaturated verdict, allocating); a still-partial total keeps
   * its exact remainder; negative, unknown-arity, null-stage, and
   * overflowing counts fail closed to the allocating path. Zero-width
   * stages make no progress and cannot saturate early.
   */
  public static InlineDecision decideChainedOpaquePap(
      int alreadySupplied, int expectedArity, int... stageSupplied) {
    if (expectedArity < 0 || alreadySupplied < 0 || stageSupplied == null) {
      return new InlineDecision(Relation.UNKNOWN, false, true, -1,
          "chained-opaque-pap-unknown-arity");
    }
    int total = alreadySupplied;
    for (int i = 0; i < stageSupplied.length; i++) {
      int stage = stageSupplied[i];
      if (stage < 0) {
        return new InlineDecision(Relation.UNKNOWN, false, true, -1,
            "chained-opaque-pap-unknown-arity");
      }
      if (stage > Integer.MAX_VALUE - total) {
        return new InlineDecision(Relation.UNKNOWN, false, true, -1,
            "chained-opaque-pap-overflow");
      }
      total += stage;
      if (i < stageSupplied.length - 1 && stage > 0 && total >= expectedArity) {
        return new InlineDecision(Relation.OVERSATURATED, false, true, -1,
            "chained-opaque-pap-oversaturated");
      }
    }
    Relation rel = classify(total, expectedArity);
    return switch (rel) {
      case SATURATED -> new InlineDecision(rel, true, false, 0,
          "chained-opaque-pap-saturated");
      case PARTIAL -> new InlineDecision(rel, false, true, expectedArity - total,
          "chained-opaque-pap-partial");
      case OVERSATURATED -> new InlineDecision(rel, false, true, -1,
          "chained-opaque-pap-oversaturated");
      case UNKNOWN -> new InlineDecision(rel, false, true, -1,
          "chained-opaque-pap-unknown-arity");
    };
  }

  /** True when chained opaque-Pap stages exactly saturate in Pap-free inline form. */
  public static boolean canInlineSaturatedChainedOpaquePap(
      int alreadySupplied, int expectedArity, int... stageSupplied) {
    return decideChainedOpaquePap(alreadySupplied, expectedArity, stageSupplied)
        .inlineSaturated();
  }

  /**
   * Note [W281 multi-stage Pap unrolling]
   * ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
   * A multi-stage partial application {@code (((f a) b) c)} materializes
   * one heap {@code Pap} per intermediate stage on the legacy path.
   * Unrolling flattens every stage (plus any prefix the incoming Pap
   * already carries) into one argument vector: when the flattened
   * total saturates, the call inlines with <em>zero</em> intermediate
   * Paps; when it is still partial, exactly one final {@code Pap}
   * carries the total prefix and every intermediate stage is
   * collapsed ({@code stagesCollapsed} counts the eliminated stages:
   * productive -- non-zero -- stages plus a carried prefix, minus the
   * one surviving node). Zero-width stages make no progress and
   * collapse for free without counting. A stage that saturates or
   * overshoots before the last productive stage cannot unroll (the
   * saturated result must go through the apply chain first), and
   * negative, unknown-arity, null-stage, and overflowing counts fail
   * closed: no stages claimed collapsed, the legacy path allocates.
   */
  public record UnrolledDecision(
      Relation relation, boolean inlineSaturated, boolean allocatesHeapPap,
      int remainingArity, int flattenedArity, int stagesCollapsed, String reason) {}

  /** Unroll-verdict for {@code alreadySupplied} plus successive stage counts. */
  public static UnrolledDecision decideUnrolledPap(
      int alreadySupplied, int expectedArity, int... stageSupplied) {
    if (expectedArity < 0 || alreadySupplied < 0 || stageSupplied == null) {
      return new UnrolledDecision(Relation.UNKNOWN, false, true, -1, -1, 0,
          "unrolled-pap-unknown-arity");
    }
    int lastProductive = -1;
    for (int i = 0; i < stageSupplied.length; i++) {
      if (stageSupplied[i] > 0) {
        lastProductive = i;
      }
    }
    int total = alreadySupplied;
    int productive = alreadySupplied > 0 ? 1 : 0;
    for (int i = 0; i < stageSupplied.length; i++) {
      int stage = stageSupplied[i];
      if (stage < 0) {
        return new UnrolledDecision(Relation.UNKNOWN, false, true, -1, -1, 0,
            "unrolled-pap-unknown-arity");
      }
      if (stage > Integer.MAX_VALUE - total) {
        return new UnrolledDecision(Relation.UNKNOWN, false, true, -1, -1, 0,
            "unrolled-pap-overflow");
      }
      total += stage;
      if (stage > 0) {
        productive++;
      }
      if (i < lastProductive && stage > 0 && total >= expectedArity) {
        return new UnrolledDecision(Relation.OVERSATURATED, false, true, -1, total, 0,
            "unrolled-pap-oversaturated");
      }
    }
    int collapsed = Math.max(0, productive - 1);
    Relation rel = classify(total, expectedArity);
    return switch (rel) {
      case SATURATED -> new UnrolledDecision(rel, true, false, 0, total, collapsed,
          "unrolled-pap-saturated");
      case PARTIAL -> new UnrolledDecision(rel, false, true, expectedArity - total, total,
          collapsed, "unrolled-pap-partial");
      case OVERSATURATED -> new UnrolledDecision(rel, false, true, -1, total, 0,
          "unrolled-pap-oversaturated");
      case UNKNOWN -> new UnrolledDecision(Relation.UNKNOWN, false, true, -1, -1, 0,
          "unrolled-pap-unknown-arity");
    };
  }

  /** True when multi-stage unrolling saturates inline with no intermediate Pap. */
  public static boolean canInlineSaturatedUnrolledPap(
      int alreadySupplied, int expectedArity, int... stageSupplied) {
    return decideUnrolledPap(alreadySupplied, expectedArity, stageSupplied).inlineSaturated();
  }

  /**
   * Note [W290 allocation-free chained Pap dispatch]
   * ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
   * {@link #canInlineSaturatedChainedOpaquePap} and
   * {@link #canInlineSaturatedUnrolledPap} route through their record
   * deciders, allocating one verdict record per application site.
   * These int-only forms reproduce the exact saturated verdicts (and,
   * for {@link #remainingChainedPapExact}, the exact remainder verdict)
   * of {@link #decideChainedOpaquePap}/{@link #decideUnrolledPap} with
   * pure bounded arithmetic: same early-saturation, negative,
   * null-stage, and overflow refusals, no record allocation. Total on
   * every coordinate including a null stage array (fail closed).
   */
  public static boolean canInlineSaturatedChainedPapExact(
      int alreadySupplied, int expectedArity, int... stageSupplied) {
    if (expectedArity < 0 || alreadySupplied < 0 || stageSupplied == null) {
      return false;
    }
    int total = alreadySupplied;
    for (int i = 0; i < stageSupplied.length; i++) {
      int stage = stageSupplied[i];
      if (stage < 0 || stage > Integer.MAX_VALUE - total) {
        return false;
      }
      total += stage;
      if (i < stageSupplied.length - 1 && stage > 0 && total >= expectedArity) {
        return false;
      }
    }
    return total == expectedArity;
  }

  /**
   * Remainder of {@link #decideChainedOpaquePap} without the record:
   * {@code 0} when exactly saturated, the exact number still needed
   * when still partial, {@code -1} for every oversaturated, early-
   * saturating, negative, null-stage, or overflowing shape.
   */
  public static int remainingChainedPapExact(
      int alreadySupplied, int expectedArity, int... stageSupplied) {
    if (expectedArity < 0 || alreadySupplied < 0 || stageSupplied == null) {
      return -1;
    }
    int total = alreadySupplied;
    for (int i = 0; i < stageSupplied.length; i++) {
      int stage = stageSupplied[i];
      if (stage < 0 || stage > Integer.MAX_VALUE - total) {
        return -1;
      }
      total += stage;
      if (i < stageSupplied.length - 1 && stage > 0 && total >= expectedArity) {
        return -1;
      }
    }
    if (total == expectedArity) {
      return 0;
    }
    return total < expectedArity ? expectedArity - total : -1;
  }

  /** Allocation-free saturated verdict of {@link #decideUnrolledPap} (see Note). */
  public static boolean canInlineSaturatedUnrolledPapExact(
      int alreadySupplied, int expectedArity, int... stageSupplied) {
    if (expectedArity < 0 || alreadySupplied < 0 || stageSupplied == null) {
      return false;
    }
    int lastProductive = -1;
    for (int i = 0; i < stageSupplied.length; i++) {
      if (stageSupplied[i] > 0) {
        lastProductive = i;
      }
    }
    int total = alreadySupplied;
    for (int i = 0; i < stageSupplied.length; i++) {
      int stage = stageSupplied[i];
      if (stage < 0 || stage > Integer.MAX_VALUE - total) {
        return false;
      }
      total += stage;
      if (i < lastProductive && stage > 0 && total >= expectedArity) {
        return false;
      }
    }
    return total == expectedArity;
  }

  /**
   * Note [W282 lane-typed Pap chains]
   * ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
   * {@link #decideUnrolledPap} flattens a multi-stage call by arity
   * counts alone, but a direct entry consumes a concrete lane image:
   * a chain whose flattened lanes place a word where a reference
   * belongs cannot enter it. This verdict therefore carries each
   * wrapper's {@link Jstg.Rep} list (innermost first) and flattens
   * them against {@code expectedReps}: saturated-and-lane-exact
   * inlines with every productive wrapper elided, a lane-exact proper
   * prefix collapses to exactly one final {@code Pap} carrying the
   * flattened prefix, and a lane mismatch, early saturation (a wrapper
   * reaching the expected arity before the last productive wrapper),
   * oversaturation, or any null coordinate allocates with zero
   * wrappers claimed elided. Void reps consume arity but no lane.
   * Zero-width wrappers collapse for free without counting.
   */
  public record LaneChainDecision(
      Relation relation, boolean inlineSaturated, boolean allocatesHeapPap,
      int remainingArity, int flattenedArity, int wrappersElided, String reason) {}

  /** Lane-chain verdict for {@code wrappers} (innermost first) vs {@code expectedReps}. */
  public static LaneChainDecision decideLanePapChain(
      List<Jstg.Rep> expectedReps, List<List<Jstg.Rep>> wrappers) {
    LaneChainDecision unknown = new LaneChainDecision(Relation.UNKNOWN, false, true, -1, -1, 0,
        "lane-pap-chain-unknown-arity");
    // w289-e03: indexed null scans (a stream per list per site allocated
    // a pipeline and boxed predicates on this hot chain verdict).
    if (expectedReps == null || wrappers == null || anyNullRep(expectedReps)) {
      return unknown;
    }
    int expected = expectedReps.size();
    int lastProductive = -1;
    for (int i = 0; i < wrappers.size(); i++) {
      List<Jstg.Rep> w = wrappers.get(i);
      if (w == null || anyNullRep(w)) {
        return unknown;
      }
      if (!w.isEmpty()) {
        lastProductive = i;
      }
    }
    int total = 0;
    int productive = 0;
    int lanePos = 0;
    for (int i = 0; i < wrappers.size(); i++) {
      List<Jstg.Rep> w = wrappers.get(i);
      if (!w.isEmpty()) {
        productive++;
      }
      for (Jstg.Rep r : w) {
        total++;
        if (!r.isVoid()) {
          while (lanePos < expected && expectedReps.get(lanePos).isVoid()) {
            lanePos++;
          }
          if (lanePos < expected && !sameLane(r, expectedReps.get(lanePos))) {
            return new LaneChainDecision(Relation.UNKNOWN, false, true, -1, total, 0,
                "lane-pap-chain-lane-mismatch");
          }
          lanePos++;
        }
      }
      if (i < lastProductive && total >= expected) {
        return new LaneChainDecision(Relation.OVERSATURATED, false, true, -1, total, 0,
            "lane-pap-chain-oversaturated");
      }
    }
    Relation rel = classify(total, expected);
    return switch (rel) {
      case SATURATED -> new LaneChainDecision(rel, true, false, 0, total, productive,
          "lane-pap-chain-saturated");
      case PARTIAL -> new LaneChainDecision(rel, false, true, expected - total, total,
          Math.max(0, productive - 1), "lane-pap-chain-partial");
      case OVERSATURATED -> new LaneChainDecision(rel, false, true, -1, total, 0,
          "lane-pap-chain-oversaturated");
      case UNKNOWN -> unknown;
    };
  }

  /** True when {@code reps} holds a null element (indexed scan, no stream). */
  private static boolean anyNullRep(List<Jstg.Rep> reps) {
    for (int i = 0, n = reps.size(); i < n; i++) {
      if (reps.get(i) == null) {
        return true;
      }
    }
    return false;
  }

  private static boolean sameLane(Jstg.Rep a, Jstg.Rep b) {
    return a.isRef() == b.isRef() && a.isVoid() == b.isVoid();
  }

  /** True when lane-typed chain flattening saturates inline, Pap-free. */
  public static boolean canInlineSaturatedLanePapChain(
      List<Jstg.Rep> expectedReps, List<List<Jstg.Rep>> wrappers) {
    return decideLanePapChain(expectedReps, wrappers).inlineSaturated();
  }

  /**
   * Note [W291 allocation-free lane-chain dispatch]
   * ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
   * {@link #canInlineSaturatedLanePapChain} routes through
   * {@link #decideLanePapChain}, allocating one verdict record (plus
   * its null pre-scans) per application site. The fusion hot loop
   * probes this verdict once per element application, so the record
   * churn measurably taxed the Graal-warm higher-order-pap ratio.
   * These exact forms reproduce the decider's saturated and
   * remaining-arity verdicts with pure bounded arithmetic over the
   * same coordinates: {@code 0} when exactly saturated, the exact
   * number still needed when still partial, and {@code -1} for every
   * lane mismatch, early-saturating, oversaturated, null-coordinate,
   * or null-rep shape. Void reps consume arity but no lane, exactly
   * as the decider walks them; a wrapper reaching the expected arity
   * before the last productive wrapper is oversaturated, never
   * saturated. Total on every coordinate; no record, no list, and no
   * stream is allocated per probe.
   */
  public static boolean canInlineSaturatedLanePapChainExact(
      List<Jstg.Rep> expectedReps, List<List<Jstg.Rep>> wrappers) {
    return laneChainRemainingExact(expectedReps, wrappers) == 0;
  }

  /** Remainder of {@link #decideLanePapChain} without the record (see Note). */
  public static int remainingLanePapChainExact(
      List<Jstg.Rep> expectedReps, List<List<Jstg.Rep>> wrappers) {
    return laneChainRemainingExact(expectedReps, wrappers);
  }

  /** Shared exact walk: 0 saturated, positive remainder, -1 broken. */
  private static int laneChainRemainingExact(
      List<Jstg.Rep> expectedReps, List<List<Jstg.Rep>> wrappers) {
    if (expectedReps == null || wrappers == null) {
      return -1;
    }
    int expected = expectedReps.size();
    for (int i = 0; i < expected; i++) {
      if (expectedReps.get(i) == null) {
        return -1;
      }
    }
    int lastProductive = -1;
    for (int i = 0, n = wrappers.size(); i < n; i++) {
      List<Jstg.Rep> w = wrappers.get(i);
      if (w == null) {
        return -1;
      }
      for (int j = 0, m = w.size(); j < m; j++) {
        if (w.get(j) == null) {
          return -1;
        }
      }
      if (!w.isEmpty()) {
        lastProductive = i;
      }
    }
    int total = 0;
    int lanePos = 0;
    for (int i = 0, n = wrappers.size(); i < n; i++) {
      for (Jstg.Rep r : wrappers.get(i)) {
        total++;
        if (!r.isVoid()) {
          while (lanePos < expected && expectedReps.get(lanePos).isVoid()) {
            lanePos++;
          }
          if (lanePos < expected && !sameLane(r, expectedReps.get(lanePos))) {
            return -1;
          }
          lanePos++;
        }
      }
      if (i < lastProductive && total >= expected) {
        return -1;
      }
    }
    if (total == expected) {
      return 0;
    }
    return total < expected ? expected - total : -1;
  }

  /** Args still needed to saturate, or {@code -1} when not a known partial/saturated shape. */
  public static int remainingArity(int supplied, int expected) {
    Relation rel = classify(supplied, expected);
    if (rel == Relation.SATURATED) {
      return 0;
    }
    return rel == Relation.PARTIAL ? expected - supplied : -1;
  }

  /**
   * True when a concrete site may inline a saturated known-fun call
   * without allocating a {@code Pap}: known callee, supplied arity
   * saturating the site's non-{@code Fiber} lane count, and a sound
   * direct descriptor (see {@link #directDescriptorBroken}). Fail
   * closed on every malformed coordinate.
   */
  public static boolean canInlineSaturatedSite(
      Jstg.Ident callee, boolean knownFun, int suppliedArity, MethodTypeDesc invokeType) {
    if (!knownFun || invokeType == null || suppliedArity < 0
        || invokeType.parameterList().isEmpty()) {
      return false;
    }
    // w284-s6a, extended w289-e03, widened w290-e03: wide exact-arity
    // (<=8) non-closure-import sites saturate on int counts alone
    // (directDescriptorBroken is arity-only there -- always false for
    // non-closure imports once the coordinates above are sound -- so
    // the shortcut verdict is identical), avoiding its descriptor
    // re-scan. Closure imports keep the full audit below.
    if (suppliedArity <= MAX_WIDE_ARITY_SPECIALIZATION && !isClosureImport(callee)
        && saturated(suppliedArity, invokeType.parameterList().size() - 1)) {
      return true;
    }
    return saturated(suppliedArity, invokeType.parameterList().size() - 1)
        && !directDescriptorBroken(callee, suppliedArity, invokeType);
  }

  /** {@link #canInlineSaturatedSite} plus the expected-lane check (null reps = broken). */
  public static boolean canInlineSaturatedSite(
      Jstg.Ident callee, boolean knownFun, int suppliedArity, MethodTypeDesc invokeType,
      List<Jstg.Rep> expectedReps) {
    return canInlineSaturatedSite(callee, knownFun, suppliedArity, invokeType)
        && expectedReps != null
        && !CombinatorSpecializer.lanesBroken(expectedReps, invokeType);
  }

  /**
   * True for the closure-import units whose {@code $direct} workers exist
   * only at their saturated lane shape ({@code containers-0.8}, the
   * {@code bytestring} family, and {@code binary} -- whose HOF
   * get/put combinators clone at boxed and word lane shapes alike;
   * bare or versioned spellings). Fail closed: tightening an
   * unrelated unit only redirects that call to the legacy path,
   * never vice versa.
   */
  public static boolean isClosureImportUnit(String unit) {
    return unit != null
        && (unit.equals("containers") || unit.startsWith("containers-")
            || unit.equals("bytestring") || unit.startsWith("bytestring-")
            || unit.equals("binary") || unit.startsWith("binary-"));
  }

  /** True when {@code callee} is a closure-import binding (see Note above). */
  public static boolean isClosureImport(Jstg.Ident callee) {
    return callee != null && isClosureImportUnit(callee.unit());
  }

  /**
   * True when a direct site for {@code callee} with {@code suppliedArity}
   * and site type {@code invokeType} would be a broken descriptor: a
   * closure-import callee whose supplied arity differs from the site's
   * non-{@code Fiber} lane count (partial or oversaturated application),
   * or a malformed coordinate (negative arity, missing type, no lanes).
   * Non-closure imports are never broken by this check.
   */
  public static boolean directDescriptorBroken(
      Jstg.Ident callee, int suppliedArity, MethodTypeDesc invokeType) {
    if (suppliedArity < 0 || invokeType == null) {
      return true;
    }
    if (!isClosureImport(callee)) {
      return false;
    }
    List<java.lang.constant.ClassDesc> params = invokeType.parameterList();
    if (params.isEmpty()) {
      return true;
    }
    return !saturated(suppliedArity, params.size() - 1);
  }

  /**
   * w277-s2c: {@link #directDescriptorBroken} plus the lane-kind
   * check against the expected binder reps (see
   * {@link CombinatorSpecializer#lanesBroken}): a saturated site
   * whose word lane sits where the worker's boxed lane belongs (or
   * vice versa), or whose lane count names a partial clone, is
   * broken even though its arity saturates the site type. A null
   * {@code expectedReps} carries no lane evidence and keeps the
   * arity-only verdict.
   */
  public static boolean directDescriptorBroken(
      Jstg.Ident callee, int suppliedArity, MethodTypeDesc invokeType,
      List<Jstg.Rep> expectedReps) {
    if (directDescriptorBroken(callee, suppliedArity, invokeType)) {
      return true;
    }
    return expectedReps != null
        && isClosureImport(callee)
        && CombinatorSpecializer.lanesBroken(expectedReps, invokeType);
  }

  /**
   * w277-s2c: true when the site's return lane disagrees with its
   * bootstrap kind for a closure-import callee: an {@code UnboxedRet}
   * carrier return through the boxed {@code $direct} bootstrap, or a
   * plain return through the unboxed bootstrap. Non-closure imports
   * keep {@link ImportDirectLowering}'s established leniency.
   */
  public static boolean returnLaneBroken(
      Jstg.Ident callee, MethodTypeDesc invokeType, boolean unboxed) {
    if (invokeType == null || !isClosureImport(callee)) {
      return false;
    }
    boolean carrier = ImportDirectLowering.isUnboxedCarrierDesc(invokeType.returnType());
    return unboxed ? !carrier : carrier;
  }
}
