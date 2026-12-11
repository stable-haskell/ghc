// SPDX-License-Identifier: Apache-2.0
package ghcjvm.compiler;

import java.lang.constant.ClassDesc;
import java.lang.constant.ConstantDescs;
import java.lang.constant.MethodTypeDesc;
import java.util.ArrayList;
import java.util.HashMap;
import java.util.List;
import java.util.Map;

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
    // w289-e03: allocation-free two-pass scan (no lane list per site).
    // Pass 1 validates every rep and counts non-void lanes; pass 2
    // compares lane kinds in order. Same verdict as the old list form.
    int lanes = 0;
    for (int i = 0, n = expectedReps.size(); i < n; i++) {
      Lane lane = expectedLane(expectedReps.get(i));
      if (lane == Lane.UNSUPPORTED) {
        return true;
      }
      if (lane != null) {
        lanes++;
      }
    }
    if (lanes != params.size() - 1) {
      return true;
    }
    int at = 1;
    for (int i = 0, n = expectedReps.size(); i < n; i++) {
      Lane lane = expectedLane(expectedReps.get(i));
      if (lane != null && laneOf(params.get(at++)) != lane) {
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
        return LIST_COMBINATORS.get(callee.name());
      }
      if ("GHC.Maybe".equals(module) || "Data.Maybe".equals(module)) {
        return MAYBE_COMBINATORS.get(callee.name());
      }
      if ("GHC.Either".equals(module) || "Data.Either".equals(module)) {
        return EITHER_COMBINATORS.get(callee.name());
      }
      return null;
    }
    if ("containers".equals(family)) {
      if ("Data.Map.Strict".equals(module)) {
        return STRICT_MAP_COMBINATORS.get(callee.name());
      }
      if ("Data.IntMap.Strict".equals(module)) {
        return INT_MAP_COMBINATORS.get(callee.name());
      }
      if ("Data.Set".equals(module)) {
        return SET_COMBINATORS.get(callee.name());
      }
      // w290-e03: Data.Sequence (containers) -- finger-tree sequences;
      // indices ride the word lane, elements/sequences boxed.
      if ("Data.Sequence".equals(module)) {
        return SEQUENCE_COMBINATORS.get(callee.name());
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

  /**
   * w290-e03: a combinator whose first argument rides the word lane
   * ({@code take}/{@code drop}/{@code splitAt} counts, {@code Data.Sequence}
   * indices), boxed lanes after -- {@link #intKey}'s shape under a
   * family-neutral name for the non-{@code IntMap} tables.
   */
  private static KnownCombinator intFirst(String name, String... strict) {
    return strict.length == 0 ? lifted(name) : intKey(name, strict);
  }

  /**
   * w290-e03: a combinator whose second argument rides the word lane
   * (a leading function or default-value argument first, then the key
   * or index: {@code Data.IntMap.Strict.adjust}/{@code findWithDefault}/
   * {@code insertWith}, {@code Data.Sequence.adjust}), boxed elsewhere.
   * Lane 1 stays boxed on a sub-binary shape (no word lane exists).
   */
  private static KnownCombinator intSecond(String name, String... strict) {
    List<Jstg.Rep> reps = new ArrayList<>(strict.length);
    for (int i = 0; i < strict.length; i++) {
      reps.add(i == 1 ? Jstg.Rep.INT : Jstg.Rep.LIFTED);
    }
    return new KnownCombinator(name, strict.length, List.copyOf(reps), List.of(strict));
  }

  // w289-e03: canonical tables are built once at class init and shared
  // by every site (the old per-call switches re-allocated the record,
  // its rep list, and its strictness list on every lookup). Entries
  // keep the exact w281/w282 shapes; additions are the predicate/list
  // splitters and producers whose boxed shapes mirror them.
  private static void put(Map<String, KnownCombinator> table, KnownCombinator c) {
    table.put(c.name(), c);
  }

  /** w282-s3a table, extended w289-e03 (splitters, zip3, producers). */
  private static final Map<String, KnownCombinator> LIST_COMBINATORS = listTable();

  private static Map<String, KnownCombinator> listTable() {
    Map<String, KnownCombinator> t = new HashMap<>();
    put(t, lifted("map", "L", "L"));
    put(t, lifted("filter", "L", "L"));
    put(t, lifted("concatMap", "L", "L"));
    put(t, lifted("zip", "L", "L"));
    put(t, lifted("foldl'", "L", "S", "S"));
    put(t, lifted("foldr'", "L", "S", "S"));
    put(t, lifted("zipWith", "L", "L", "L"));
    put(t, lifted("foldr", "L", "L", "L"));
    put(t, lifted("foldl", "L", "L", "L"));
    put(t, lifted("scanl", "L", "L", "L"));
    put(t, lifted("scanr", "L", "L", "L"));
    // w291-e09: strict-spine scan variant, arity-2 folds/scans, the
    // four-list zip, and the build producer behind list fusion
    // (unfoldr/build) -- all boxed lanes, conservative lazy tokens.
    put(t, lifted("scanl'", "L", "L", "L"));
    put(t, lifted("foldl1", "L", "L"));
    put(t, lifted("foldr1", "L", "L"));
    put(t, lifted("scanl1", "L", "L"));
    put(t, lifted("scanr1", "L", "L"));
    put(t, lifted("zipWith3", "L", "L", "L", "L"));
    put(t, lifted("unfoldr", "L", "L"));
    put(t, lifted("unzip", "L"));
    put(t, lifted("concat", "L"));
    put(t, lifted("length", "L"));
    put(t, lifted("reverse", "L"));
    // w289-e03: predicate splitters/tests and list producers (all boxed).
    put(t, lifted("takeWhile", "L", "L"));
    put(t, lifted("dropWhile", "L", "L"));
    put(t, lifted("span", "L", "L"));
    put(t, lifted("break", "L", "L"));
    put(t, lifted("partition", "L", "L"));
    put(t, lifted("any", "L", "L"));
    put(t, lifted("all", "L", "L"));
    put(t, lifted("zip3", "L", "L", "L"));
    put(t, lifted("unzip3", "L"));
    put(t, lifted("and", "L"));
    put(t, lifted("or", "L"));
    put(t, lifted("sum", "L"));
    put(t, lifted("product", "L"));
    put(t, lifted("iterate", "L", "L"));
    put(t, lifted("repeat", "L"));
    put(t, lifted("cycle", "L"));
    put(t, lifted("until", "L", "L", "L"));
    // w290-e03: word-lane count splitters (take/drop/splitAt/replicate
    // force their Int count, hence S on lane 0).
    put(t, intFirst("take", "S", "L"));
    put(t, intFirst("drop", "S", "L"));
    put(t, intFirst("splitAt", "S", "L"));
    put(t, intFirst("replicate", "S", "L"));
    // w290-e03: Eq/Ord-dictionary membership, sorting, grouping, and
    // extrema (dictionary first where the export is constrained), all
    // boxed lanes; comparator variants carry the function boxed.
    put(t, lifted("elem", "L", "L", "L"));
    put(t, lifted("notElem", "L", "L", "L"));
    put(t, lifted("nub", "L", "L"));
    put(t, lifted("nubBy", "L", "L"));
    put(t, lifted("delete", "L", "L", "L"));
    put(t, lifted("insert", "L", "L", "L"));
    put(t, lifted("union", "L", "L", "L"));
    put(t, lifted("intersect", "L", "L", "L"));
    put(t, lifted("\\", "L", "L", "L"));
    put(t, lifted("sort", "L", "L"));
    put(t, lifted("sortBy", "L", "L"));
    put(t, lifted("sortOn", "L", "L"));
    put(t, lifted("insertBy", "L", "L", "L"));
    put(t, lifted("deleteBy", "L", "L", "L"));
    put(t, lifted("group", "L", "L"));
    put(t, lifted("groupBy", "L", "L"));
    put(t, lifted("maximum", "L", "L"));
    put(t, lifted("minimum", "L", "L"));
    put(t, lifted("maximumBy", "L", "L"));
    put(t, lifted("minimumBy", "L", "L"));
    // w290-e03: prefix/suffix enumeration and word producers (boxed).
    put(t, lifted("inits", "L"));
    put(t, lifted("tails", "L"));
    put(t, lifted("permutations", "L"));
    put(t, lifted("transpose", "L"));
    put(t, lifted("subsequences", "L"));
    put(t, lifted("intercalate", "L", "L"));
    put(t, lifted("lines", "L"));
    put(t, lifted("unlines", "L"));
    put(t, lifted("words", "L"));
    put(t, lifted("unwords", "L"));
    return Map.copyOf(t);
  }

  /** w282-s3a table, extended w289-e03 ({@code listToMaybe}). */
  private static final Map<String, KnownCombinator> MAYBE_COMBINATORS = maybeTable();

  private static Map<String, KnownCombinator> maybeTable() {
    Map<String, KnownCombinator> t = new HashMap<>();
    put(t, lifted("maybe", "L", "L", "L"));
    put(t, lifted("fromMaybe", "L", "S"));
    put(t, lifted("mapMaybe", "L", "S"));
    put(t, lifted("isJust", "S"));
    put(t, lifted("isNothing", "S"));
    put(t, lifted("fromJust", "S"));
    put(t, lifted("catMaybes", "L"));
    put(t, lifted("maybeToList", "L"));
    put(t, lifted("listToMaybe", "L"));
    return Map.copyOf(t);
  }

  /** w289-e03: canonical {@code base} either combinators (all boxed lanes). */
  private static final Map<String, KnownCombinator> EITHER_COMBINATORS = eitherTable();

  private static Map<String, KnownCombinator> eitherTable() {
    Map<String, KnownCombinator> t = new HashMap<>();
    put(t, lifted("either", "L", "L", "L"));
    put(t, lifted("left", "L", "L"));
    put(t, lifted("right", "L", "L"));
    put(t, lifted("isLeft", "S"));
    put(t, lifted("isRight", "S"));
    put(t, lifted("fromLeft", "L", "S"));
    put(t, lifted("fromRight", "L", "S"));
    // w290-e03: either-list producers (all boxed lanes).
    put(t, lifted("rights", "L"));
    put(t, lifted("lefts", "L"));
    put(t, lifted("partitionEithers", "L"));
    return Map.copyOf(t);
  }

  /**
   * w282-s3a: canonical strict-map combinators, shared by
   * {@code Data.Map.Strict} (boxed key, leading {@code Ord} dictionary
   * on the keyed exports) and {@code Data.IntMap.Strict} (word-lane
   * key, no dictionary).
   */
  private static final Map<String, KnownCombinator> STRICT_MAP_COMBINATORS =
      strictMapTable(false);

  private static final Map<String, KnownCombinator> INT_MAP_COMBINATORS =
      strictMapTable(true);

  private static Map<String, KnownCombinator> strictMapTable(boolean intMap) {
    Map<String, KnownCombinator> t = new HashMap<>();
    put(t, lifted("map", "L", "L"));
    put(t, lifted("mapWithKey", "L", "L", "L"));
    put(t, lifted("filter", "L", "S"));
    put(t, lifted("filterWithKey", "L", "S"));
    put(t, lifted("foldl'", "L", "S", "S"));
    put(t, lifted("toList", "L"));
    put(t, lifted("size", "L"));
    put(t, lifted("null", "L"));
    put(t, intMap ? intKey("insert", "S", "S", "L") : lifted("insert", "L", "S", "S", "L"));
    put(t, intMap ? intKey("lookup", "S", "L") : lifted("lookup", "L", "S", "L"));
    put(t, intMap ? intKey("delete", "S", "L") : lifted("delete", "L", "S", "L"));
    put(t, intMap ? intKey("member", "S", "L") : lifted("member", "L", "S", "L"));
    put(t, intMap ? intKey("notMember", "S", "L") : lifted("notMember", "L", "S", "L"));
    put(t, intMap ? lifted("fromList", "S") : lifted("fromList", "L", "S"));
    put(t, intMap ? lifted("union", "L", "L") : lifted("union", "L", "L", "L"));
    put(t, intMap ? lifted("unionWith", "L", "L", "L") : lifted("unionWith", "L", "L", "L", "L"));
    put(t, intMap ? lifted("intersection", "L", "L") : lifted("intersection", "L", "L", "L"));
    put(t, intMap ? lifted("intersectionWith", "L", "L", "L")
        : lifted("intersectionWith", "L", "L", "L", "L"));
    put(t, intMap ? lifted("difference", "L", "L") : lifted("difference", "L", "L", "L"));
    // w289-e03: ascending build, key remap, split, and extrema views.
    put(t, intMap ? lifted("fromAscList", "S") : lifted("fromAscList", "L", "S"));
    put(t, intMap ? lifted("mapKeys", "L", "L") : lifted("mapKeys", "L", "L", "L"));
    put(t, intMap ? intKey("split", "S", "L") : lifted("split", "L", "S", "L"));
    put(t, intMap ? lifted("findMin", "L") : lifted("findMin", "L", "L"));
    put(t, intMap ? lifted("findMax", "L") : lifted("findMax", "L", "L"));
    // w290-e03: nullary/projection family and keyed folds (mirrors the
    // toList convention: projections carry the map lane only).
    put(t, lifted("empty"));
    put(t, lifted("keys", "L"));
    put(t, lifted("elems", "L"));
    put(t, lifted("assocs", "L"));
    put(t, lifted("toAscList", "L"));
    put(t, lifted("toDescList", "L"));
    put(t, intMap ? intKey("singleton", "S", "S") : lifted("singleton", "L", "S", "S"));
    put(t, lifted("foldrWithKey", "L", "L", "L"));
    put(t, lifted("foldlWithKey", "L", "S", "S"));
    // w290-e03: combining builds and keyed binary operations (Map
    // carries the leading Ord dictionary; IntMap does not).
    put(t, intMap ? lifted("fromListWith", "L", "S") : lifted("fromListWith", "L", "L", "S"));
    put(t, intMap ? lifted("fromAscListWith", "L", "S")
        : lifted("fromAscListWith", "L", "L", "S"));
    put(t, intMap ? lifted("fromAscListWithKey", "L", "S")
        : lifted("fromAscListWithKey", "L", "L", "S"));
    put(t, intMap ? lifted("unionWithKey", "L", "L", "L")
        : lifted("unionWithKey", "L", "L", "L", "L"));
    put(t, intMap ? lifted("intersectionWithKey", "L", "L", "L")
        : lifted("intersectionWithKey", "L", "L", "L", "L"));
    put(t, intMap ? lifted("differenceWithKey", "L", "L", "L")
        : lifted("differenceWithKey", "L", "L", "L", "L"));
    put(t, intMap ? lifted("partitionWithKey", "L", "L")
        : lifted("partitionWithKey", "L", "L", "L"));
    put(t, intMap ? lifted("mapKeysWith", "L", "L") : lifted("mapKeysWith", "L", "L", "L"));
    put(t, intMap ? lifted("maxView", "L") : lifted("maxView", "L", "L"));
    put(t, intMap ? lifted("minView", "L") : lifted("minView", "L", "L"));
    put(t, intMap ? lifted("mapAccum", "L", "L", "L") : lifted("mapAccum", "L", "L", "L", "L"));
    put(t, intMap ? lifted("mapAccumWithKey", "L", "L", "L")
        : lifted("mapAccumWithKey", "L", "L", "L", "L"));
    // w290-e03: keyed point operations. IntMap keys sit second behind
    // a leading function/default (intSecond) or first where the key
    // leads (splitLookup); strict modules force key and value (S).
    put(t, intMap ? intKey("splitLookup", "S", "L") : lifted("splitLookup", "L", "S", "L"));
    put(t, intMap ? intSecond("findWithDefault", "L", "S", "L")
        : lifted("findWithDefault", "L", "L", "S", "L"));
    put(t, intMap ? intSecond("insertWith", "L", "S", "S", "L")
        : lifted("insertWith", "L", "L", "S", "S", "L"));
    put(t, intMap ? intSecond("insertWithKey", "L", "S", "S", "L")
        : lifted("insertWithKey", "L", "L", "S", "S", "L"));
    put(t, intMap ? intSecond("insertLookupWithKey", "L", "S", "S", "L")
        : lifted("insertLookupWithKey", "L", "L", "S", "S", "L"));
    put(t, intMap ? intSecond("insertLookup", "S", "S", "L")
        : lifted("insertLookup", "L", "S", "S", "L"));
    put(t, intMap ? intSecond("adjust", "L", "S", "L") : lifted("adjust", "L", "L", "S", "L"));
    put(t, intMap ? intSecond("adjustWithKey", "L", "S", "L")
        : lifted("adjustWithKey", "L", "L", "S", "L"));
    put(t, intMap ? intSecond("update", "L", "S", "L") : lifted("update", "L", "L", "S", "L"));
    put(t, intMap ? intSecond("updateWithKey", "L", "S", "L")
        : lifted("updateWithKey", "L", "L", "S", "L"));
    put(t, intMap ? intSecond("alter", "L", "S", "L") : lifted("alter", "L", "L", "S", "L"));
    if (!intMap) {
      put(t, lifted("fromSet", "L", "L", "S"));
    }
    return Map.copyOf(t);
  }

  /** w282-s3a table, extended w289-e03 ({@code split}/{@code findMin}/{@code findMax}). */
  private static final Map<String, KnownCombinator> SET_COMBINATORS = setTable();

  private static Map<String, KnownCombinator> setTable() {
    Map<String, KnownCombinator> t = new HashMap<>();
    put(t, lifted("insert", "L", "S", "L"));
    put(t, lifted("member", "L", "S", "L"));
    put(t, lifted("notMember", "L", "S", "L"));
    put(t, lifted("map", "L", "L", "L"));
    put(t, lifted("delete", "L", "S"));
    put(t, lifted("filter", "L", "S"));
    put(t, lifted("foldl'", "L", "S", "S"));
    put(t, lifted("fromList", "L", "S"));
    put(t, lifted("toList", "L"));
    put(t, lifted("size", "L"));
    put(t, lifted("null", "L"));
    put(t, lifted("union", "L", "L", "L"));
    put(t, lifted("intersection", "L", "L", "L"));
    put(t, lifted("difference", "L", "L", "L"));
    put(t, lifted("split", "L", "S", "L"));
    put(t, lifted("findMin", "L", "L"));
    put(t, lifted("findMax", "L", "L"));
    // w290-e03: singleton/folds/partition, ordered lookups, relations,
    // and ascending producers (dictionary-first where constrained,
    // mirroring the shapes ImportDirectLowering.strictHelper filed).
    put(t, lifted("singleton", "S"));
    put(t, lifted("foldr", "L", "L", "L"));
    put(t, lifted("foldr'", "L", "S", "S"));
    put(t, lifted("partition", "L", "L", "L"));
    put(t, lifted("splitMember", "L", "S", "L"));
    put(t, lifted("lookupLT", "L", "S", "L"));
    put(t, lifted("lookupLE", "L", "S", "L"));
    put(t, lifted("lookupGT", "L", "S", "L"));
    put(t, lifted("lookupGE", "L", "S", "L"));
    put(t, lifted("subsetOf", "L", "L", "L"));
    put(t, lifted("isSubsetOf", "L", "L", "L"));
    put(t, lifted("isProperSubsetOf", "L", "L", "L"));
    put(t, lifted("disjoint", "L", "L", "L"));
    put(t, lifted("toAscList", "L"));
    put(t, lifted("fromAscList", "L", "S"));
    put(t, lifted("mapMonotonic", "L", "L"));
    put(t, lifted("powerSet", "L"));
    put(t, lifted("cartesianProduct", "L", "L"));
    return Map.copyOf(t);
  }

  /**
   * w290-e03: canonical {@code containers} {@code Data.Sequence}
   * combinators. Index/count arguments ride the word lane first
   * ({@code index}/{@code take}/{@code update}/{@code insertAt});
   * {@code adjust} takes its index second behind the function;
   * sequences and elements are boxed lanes.
   */
  private static final Map<String, KnownCombinator> SEQUENCE_COMBINATORS = sequenceTable();

  private static Map<String, KnownCombinator> sequenceTable() {
    Map<String, KnownCombinator> t = new HashMap<>();
    put(t, lifted("fromList", "L"));
    put(t, lifted("toList", "L"));
    put(t, lifted("reverse", "L"));
    put(t, lifted("length", "L"));
    put(t, lifted("null", "L"));
    put(t, lifted("map", "L", "L"));
    put(t, lifted("mapWithIndex", "L", "L"));
    put(t, lifted("zipWith", "L", "L", "L"));
    put(t, lifted("foldr", "L", "L", "L"));
    put(t, lifted("foldl'", "L", "S", "S"));
    put(t, intFirst("index", "S", "L"));
    put(t, intFirst("take", "S", "L"));
    put(t, intFirst("drop", "S", "L"));
    put(t, intFirst("splitAt", "S", "L"));
    put(t, intFirst("deleteAt", "S", "L"));
    put(t, intFirst("replicate", "S", "L"));
    put(t, intFirst("update", "S", "L", "L"));
    put(t, intFirst("insertAt", "S", "L", "L"));
    put(t, intSecond("adjust", "L", "S", "L"));
    return Map.copyOf(t);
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
