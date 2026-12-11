// SPDX-License-Identifier: Apache-2.0
package ghcjvm.compiler;

import java.lang.constant.ClassDesc;
import java.lang.constant.ConstantDescs;
import java.lang.constant.MethodTypeDesc;
import java.util.ArrayList;
import java.util.List;

/**
 * w277-s2c: boxed/unboxed lane-kind algebra for direct worker clones.
 *
 * <p>A saturated (or partial-clone) {@code $direct}/{@code $unboxed}
 * worker exists at exactly one lane shape: each non-{@code Fiber}
 * parameter lane is either a word lane ({@code long}) or a boxed lane
 * ({@code Object}), decided by the corresponding binder {@link Jstg.Rep}.
 * HOF clones in units such as {@code binary}/{@code containers}
 * specialize the same combinator at both shapes (e.g. a word-getter
 * clone beside the generic boxed clone), so a site whose lane kinds
 * or lane count disagree with the expected reps names a worker shape
 * that was never emitted. {@link #lanesBroken} refuses those sites
 * fail closed; callers keep the legacy path, which is always correct.
 *
 * <p>Zero-width {@code VOID} reps occupy no lane and are skipped.
 * Float/double/address/vector reps have no direct lane at all, so any
 * site expecting one is broken by construction.
 */
public final class CombinatorSpecializer {
  private CombinatorSpecializer() {}

  /** The lane kind one direct-site parameter occupies. */
  public enum Lane { BOXED, WORD, UNSUPPORTED }

  /** The lane kind of one site parameter descriptor (null fails closed). */
  public static Lane laneOf(ClassDesc desc) {
    if (ConstantDescs.CD_long.equals(desc)) {
      return Lane.WORD;
    }
    if (ConstantDescs.CD_Object.equals(desc)) {
      return Lane.BOXED;
    }
    return Lane.UNSUPPORTED;
  }

  /**
   * The lane kind expected for one binder rep, or null for a
   * zero-width {@code VOID} rep (no lane). Sub-word and full-word
   * integer reps all ride the single {@code long} word lane; lifted
   * reps ride the boxed lane; everything else is unsupported.
   */
  public static Lane expectedLane(Jstg.Rep rep) {
    if (rep == null) {
      return Lane.UNSUPPORTED;
    }
    return switch (rep.kind()) {
      case LIFTED, UNLIFTED, BOXED -> Lane.BOXED;
      case INT, INT8, INT16, INT32, INT64, WORD, WORD8, WORD16, WORD32, WORD64 -> Lane.WORD;
      case VOID -> null;
      default -> Lane.UNSUPPORTED;
    };
  }

  /**
   * True when the site's non-{@code Fiber} lanes do not exactly match
   * the expected reps: different lane count (partial/oversaturated
   * clone), a word lane where a boxed lane belongs or vice versa, an
   * unsupported expected rep, or a malformed coordinate (null reps,
   * null type, no parameters, a null rep element).
   */
  public static boolean lanesBroken(List<Jstg.Rep> expectedReps, MethodTypeDesc invokeType) {
    if (expectedReps == null || invokeType == null) {
      return true;
    }
    List<ClassDesc> params = invokeType.parameterList();
    if (params.isEmpty()) {
      return true;
    }
    List<Lane> expected = new ArrayList<>(expectedReps.size());
    for (Jstg.Rep rep : expectedReps) {
      Lane lane = expectedLane(rep);
      if (lane == Lane.UNSUPPORTED) {
        return true;
      }
      if (lane != null) {
        expected.add(lane);
      }
    }
    if (expected.size() != params.size() - 1) {
      return true;
    }
    for (int i = 0; i < expected.size(); i++) {
      if (laneOf(params.get(i + 1)) != expected.get(i)) {
        return true;
      }
    }
    return false;
  }

  /**
   * w278-s3a: true when {@code strictness} (the per-argument {@code S}/
   * {@code L}/{@code A} tokens filed for a compiled callee, boot-archive
   * or {@code --ref-doc}) is malformed evidence for {@code arity}
   * arguments: wrong length, an unknown or null token. Null
   * strictness carries no evidence and is not broken.
   */
  public static boolean strictnessBroken(List<String> strictness, int arity) {
    if (strictness == null) {
      return false;
    }
    if (arity < 0 || strictness.size() != arity) {
      return true;
    }
    for (String tok : strictness) {
      if (!"S".equals(tok) && !"L".equals(tok) && !"A".equals(tok)) {
        return true;
      }
    }
    return false;
  }

  /**
   * w278-s3a: the cross-module known-callee site gate. True when a
   * direct site supplying {@code suppliedArity} arguments to a callee
   * whose compiled arity, binder reps, and strictness are known must
   * fail closed to the legacy register/{@code Pap} path: the supplied
   * arity does not exactly saturate the known arity (partial or
   * oversaturated application -- the generic {@code Closure.enter}
   * lane owns those), the filed strictness is malformed, or the site
   * lanes disagree with the known binder reps
   * ({@link #lanesBroken}). A null {@code expectedReps} carries
   * arity/strictness evidence only. {@code knownArity < 0} is the
   * conflict sentinel (two compiled documents disagreed about the
   * callee) and always refuses.
   */
  public static boolean knownSiteBroken(
      int suppliedArity, int knownArity, List<Jstg.Rep> expectedReps,
      List<String> strictness, MethodTypeDesc invokeType) {
    if (knownArity < 0 || strictnessBroken(strictness, knownArity)) {
      return true;
    }
    return !PapSpecializer.saturated(suppliedArity, knownArity)
        || (expectedReps != null && lanesBroken(expectedReps, invokeType));
  }

  // ------------------------------------------ w279-s3a library boundaries

  /** True for a bare or versioned ({@code -<digit>...}) spelling of {@code family}. */
  private static boolean familyUnit(String unit, String family) {
    if (unit == null) {
      return false;
    }
    if (unit.equals(family)) {
      return true;
    }
    return unit.startsWith(family + "-")
        && unit.length() > family.length() + 1
        && Character.isDigit(unit.charAt(family.length() + 1));
  }

  /**
   * w279-s3a: the canonical library family for {@code unit}, or the unit
   * verbatim outside the boot libraries. {@code ghc-internal} is the
   * split-out internal half of {@code base} in the pinned frontend:
   * the same export is filed from a boot-archive document under
   * {@code ghc-internal} and named from a caller under {@code base}
   * (Codegen's integer/bits fast paths already treat the pair as one
   * unit), and the {@code bytestring}/{@code containers} families ride
   * versioned unit spellings ({@code bytestring-0.12...},
   * {@code containers-0.6...}) against bare caller units. Null in,
   * null out; lookalikes such as {@code baseball-1} stay verbatim.
   */
  public static String canonicalLibraryUnit(String unit) {
    if (unit == null) {
      return null;
    }
    if (familyUnit(unit, "base") || familyUnit(unit, "ghc-internal")) {
      return "base";
    }
    if (familyUnit(unit, "bytestring")) {
      return "bytestring";
    }
    if (familyUnit(unit, "containers")) {
      return "containers";
    }
    return unit;
  }

  /** True when {@code unit} names one of the boot library families above. */
  public static boolean isLibraryBoundaryUnit(String unit) {
    String canonical = canonicalLibraryUnit(unit);
    return "base".equals(canonical) || "bytestring".equals(canonical)
        || "containers".equals(canonical);
  }

  /**
   * w279-s3a: the canonical module coordinate for the known-callee
   * key. Only the base family strips the {@code GHC.Internal.}
   * segment ({@code GHC.Internal.List} is the defining module of the
   * caller-visible {@code GHC.List}); every other module -- notably
   * {@code Data.ByteString.Internal}, a real distinct module -- is
   * verbatim. Null in, null out.
   */
  public static String canonicalModule(String unit, String module) {
    if (module == null) {
      return null;
    }
    if ("base".equals(canonicalLibraryUnit(unit)) && module.startsWith("GHC.Internal.")) {
      return "GHC." + module.substring("GHC.Internal.".length());
    }
    return module;
  }

  /**
   * w279-s3a: {@link #knownSiteBroken} plus the library-boundary
   * descriptor rule. Boot-library strict/worker exports (the
   * {@code $w*} clones and {@code S}-strict wrappers filed from
   * boot-archive / {@code --ref-doc} documents) exist at exactly
   * their saturated lane shape, so when multi-rep binders leave
   * arity-only evidence ({@code expectedReps == null}) a library
   * site whose non-{@code Fiber} lane count differs from the
   * supplied arity -- or whose site type is missing -- names a
   * worker shape never emitted and must fail closed. Non-library
   * callees and unknown callees keep the established leniency; a
   * null callee delegates to the arity-only gate unchanged.
   */
  public static boolean knownSiteBroken(
      Jstg.Ident callee, int suppliedArity, int knownArity, List<Jstg.Rep> expectedReps,
      List<String> strictness, MethodTypeDesc invokeType) {
    if (knownSiteBroken(suppliedArity, knownArity, expectedReps, strictness, invokeType)) {
      return true;
    }
    if (callee == null || expectedReps != null || !isLibraryBoundaryUnit(callee.unit())) {
      return false;
    }
    return invokeType == null || invokeType.parameterList().isEmpty()
        || invokeType.parameterList().size() - 1 != suppliedArity;
  }

  // --------------------------------------- w280-s3a Pap-wrapper remainders

  /**
   * w280-s3a: true when filed {@code strictness} is complete evidence
   * that every one of {@code arity} arguments is strict: non-null,
   * well-formed ({@link #strictnessBroken}), positive arity, and every
   * token {@code S}. Only such known-strict workers may be seen
   * through an intermediate {@code Pap} wrapper (see
   * {@link #papWrapperBroken}); a lazy/absent token leaves the
   * remaining shape a guess.
   */
  public static boolean knownStrict(List<String> strictness, int arity) {
    if (arity <= 0 || strictness == null || strictnessBroken(strictness, arity)) {
      return false;
    }
    for (String tok : strictness) {
      if (!"S".equals(tok)) {
        return false;
      }
    }
    return true;
  }

  /**
   * w280-s3a: true when a {@code Pap} wrapper that already captured
   * {@code prefixArity} arguments of an {@code workerArity}-ary worker
   * must not derive a remaining direct shape: unknown/conflict worker
   * arity, a prefix that saturates or oversaturates the worker (the
   * wrapper is then a value, not a callable), or a worker whose filed
   * strictness is not known-all-strict ({@link #knownStrict}).
   */
  public static boolean papWrapperBroken(
      int workerArity, List<String> workerStrictness, int prefixArity) {
    return workerArity <= 0 || prefixArity < 0 || prefixArity >= workerArity
        || !knownStrict(workerStrictness, workerArity);
  }

  /**
   * w280-s3a: the reps remaining after a {@code Pap} prefix of {@code
   * prefixArity} arguments (null reps stay null: arity-only evidence).
   * Null when the prefix cannot be a prefix of {@code reps} at all --
   * callers must gate on {@link #papWrapperBroken} first and file
   * nothing on a broken shape, never a guessed suffix.
   */
  public static List<Jstg.Rep> remainingReps(List<Jstg.Rep> reps, int prefixArity) {
    if (reps == null) {
      return null;
    }
    if (prefixArity < 0 || prefixArity > reps.size()) {
      return null;
    }
    return List.copyOf(reps.subList(prefixArity, reps.size()));
  }

  /**
   * w280-s3a: the strictness tokens remaining after a {@code Pap}
   * prefix (null stays null). Null when the prefix cannot be a prefix
   * of {@code strictness}; see {@link #remainingReps}.
   */
  public static List<String> remainingStrictness(
      List<String> strictness, int prefixArity) {
    if (strictness == null) {
      return null;
    }
    if (prefixArity < 0 || prefixArity > strictness.size()) {
      return null;
    }
    return List.copyOf(strictness.subList(prefixArity, strictness.size()));
  }

  // -------------------------------------- w281-s3a known higher-order combinators

  /** Canonical evidence for one known higher-order combinator. */
  public record KnownCombinator(
      String name, int arity, List<Jstg.Rep> reps, List<String> strictness) {}

  /**
   * w281-s3a, extended w282-s3a: the canonical combinator named by
   * {@code callee}, or null when it is not exactly one. Three families
   * qualify, each by exact unit family and module (a same-named export
   * in any other unit/module never inherits this evidence):
   *
   * <ul>
   *   <li>{@code base} list ({@code GHC.List} and its defining
   *       {@code GHC.Internal.List} spelling, plus the
   *       {@code Data.List} re-export) and {@code base} maybe
   *       ({@code GHC.Maybe}/{@code GHC.Internal.Maybe},
   *       {@code Data.Maybe}): every argument rides the boxed lane
   *       ({@code LIFTED}); specialized unboxed workers are different
   *       exports and stay governed by filed evidence. {@code foldl'}
   *       is lazy in its combining function and strict in seed and
   *       spine ({@code L,S,S}, mirroring {@code FoldShowLowering});
   *       the remaining list folds/scans are lazy in every argument.
   *   <li>Strict {@code containers} only: {@code Data.Map.Strict},
   *       {@code Data.IntMap.Strict}, and {@code Data.Set}. The lazy
   *       {@code Data.Map}/{@code Data.IntMap} modules are deliberately
   *       excluded, so their same-named exports keep the legacy path.
   *       {@code Ord}-constrained exports ({@code Map.insert},
   *       {@code lookup}, {@code delete}, {@code member},
   *       {@code fromList}; {@code Set.insert}/{@code delete}/
   *       {@code member}/{@code map}/{@code fromList}) carry their
   *       dictionary as a first boxed argument in the JSTG arity;
   *       unconstrained exports ({@code map}, {@code filter},
   *       {@code foldl'}, ...) carry none. {@code IntMap} keys are
   *       concrete {@code Int}s and ride the word lane ({@code INT});
   *       every other containers argument is a boxed closure.
   *       Strict-module inserts force key and value ({@code S}).
   * </ul>
   */
  public static KnownCombinator knownCombinator(Jstg.Ident callee) {
    if (callee == null || callee.isLocal() || callee.name() == null) {
      return null;
    }
    String family = canonicalLibraryUnit(callee.unit());
    String module = canonicalModule(callee.unit(), callee.module());
    if ("base".equals(family)) {
      if ("GHC.List".equals(module) || "Data.List".equals(module)) {
        return listCombinator(callee.name());
      }
      if ("GHC.Maybe".equals(module) || "Data.Maybe".equals(module)) {
        return maybeCombinator(callee.name());
      }
      return null;
    }
    if ("containers".equals(family)) {
      if ("Data.Map.Strict".equals(module)) {
        return strictMapCombinator(callee.name(), false);
      }
      if ("Data.IntMap.Strict".equals(module)) {
        return strictMapCombinator(callee.name(), true);
      }
      if ("Data.Set".equals(module)) {
        return setCombinator(callee.name());
      }
    }
    return null;
  }

  /** An all-boxed-lane combinator (arity and tokens from {@code strict}). */
  private static KnownCombinator lifted(String name, String... strict) {
    List<Jstg.Rep> reps = new ArrayList<>(strict.length);
    for (int i = 0; i < strict.length; i++) {
      reps.add(Jstg.Rep.LIFTED);
    }
    return new KnownCombinator(name, strict.length, List.copyOf(reps), List.of(strict));
  }

  /** An {@code IntMap} combinator: word-lane key first, boxed lanes after. */
  private static KnownCombinator intKey(String name, String... strict) {
    List<Jstg.Rep> reps = new ArrayList<>(strict.length);
    reps.add(Jstg.Rep.INT);
    for (int i = 1; i < strict.length; i++) {
      reps.add(Jstg.Rep.LIFTED);
    }
    return new KnownCombinator(name, strict.length, List.copyOf(reps), List.of(strict));
  }

  /** w282-s3a: canonical {@code base} list combinators (w281 four plus folds/zips). */
  private static KnownCombinator listCombinator(String name) {
    return switch (name) {
      case "map", "filter", "concatMap" -> lifted(name, "L", "L");
      case "zip" -> lifted(name, "L", "L");
      case "foldl'", "foldr'" -> lifted(name, "L", "S", "S");
      case "zipWith", "foldr", "foldl", "scanl", "scanr" -> lifted(name, "L", "L", "L");
      case "unzip", "concat", "length", "reverse" -> lifted(name, "L");
      default -> null;
    };
  }

  /** w282-s3a: canonical {@code base} maybe combinators (all boxed lanes). */
  private static KnownCombinator maybeCombinator(String name) {
    return switch (name) {
      case "maybe" -> lifted(name, "L", "L", "L");
      case "fromMaybe", "mapMaybe" -> lifted(name, "L", "S");
      case "isJust", "isNothing", "fromJust" -> lifted(name, "S");
      case "catMaybes", "maybeToList" -> lifted(name, "L");
      default -> null;
    };
  }

  /**
   * w282-s3a: canonical strict-map combinators, shared by
   * {@code Data.Map.Strict} (boxed key, leading {@code Ord} dictionary
   * on the keyed exports) and {@code Data.IntMap.Strict} (word-lane
   * key, no dictionary).
   */
  private static KnownCombinator strictMapCombinator(String name, boolean intMap) {
    return switch (name) {
      case "map" -> lifted(name, "L", "L");
      case "mapWithKey" -> lifted(name, "L", "L", "L");
      case "filter" -> lifted(name, "L", "S");
      case "filterWithKey" -> lifted(name, "L", "S");
      case "foldl'" -> lifted(name, "L", "S", "S");
      case "toList", "size", "null" -> lifted(name, "L");
      case "insert" -> intMap ? intKey(name, "S", "S", "L") : lifted(name, "L", "S", "S", "L");
      case "lookup", "delete", "member", "notMember" ->
          intMap ? intKey(name, "S", "L") : lifted(name, "L", "S", "L");
      case "fromList" -> intMap ? lifted(name, "S") : lifted(name, "L", "S");
      case "union" -> intMap ? lifted(name, "L", "L") : lifted(name, "L", "L", "L");
      case "unionWith" -> intMap ? lifted(name, "L", "L", "L") : lifted(name, "L", "L", "L", "L");
      case "intersection" -> intMap ? lifted(name, "L", "L") : lifted(name, "L", "L", "L");
      case "intersectionWith" ->
          intMap ? lifted(name, "L", "L", "L") : lifted(name, "L", "L", "L", "L");
      case "difference" -> intMap ? lifted(name, "L", "L") : lifted(name, "L", "L", "L");
      default -> null;
    };
  }

  /** w282-s3a: canonical {@code Data.Set} combinators (boxed lanes; dict first where {@code Ord}). */
  private static KnownCombinator setCombinator(String name) {
    return switch (name) {
      case "insert", "member", "notMember" -> lifted(name, "L", "S", "L");
      case "map" -> lifted(name, "L", "L", "L");
      case "delete" -> lifted(name, "L", "S");
      case "filter" -> lifted(name, "L", "S");
      case "foldl'" -> lifted(name, "L", "S", "S");
      case "fromList" -> lifted(name, "L", "S");
      case "toList", "size", "null" -> lifted(name, "L");
      case "union", "intersection", "difference" -> lifted(name, "L", "L", "L");
      default -> null;
    };
  }

  /**
   * w281-s3a: true when a direct site to a canonical combinator must
   * fail closed to the legacy {@code Closure.enter}/{@code Pap} path:
   * no canonical evidence (null combinator), an arity that does not
   * exactly saturate the canonical arity (partial applications build
   * a {@code Pap} through the generic lane; oversaturated ones push
   * apply frames), malformed canonical strictness, or site lanes that
   * disagree with the boxed canonical reps ({@link #knownSiteBroken}).
   */
  public static boolean combinatorSiteBroken(
      KnownCombinator combinator, int suppliedArity, MethodTypeDesc invokeType) {
    if (combinator == null) {
      return true;
    }
    return knownSiteBroken(suppliedArity, combinator.arity(), combinator.reps(),
        combinator.strictness(), invokeType);
  }
}
