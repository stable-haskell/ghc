// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.lang.invoke.CallSite;
import java.lang.invoke.MethodHandle;
import java.lang.invoke.MethodHandles;
import java.lang.invoke.MethodType;
import java.lang.invoke.MutableCallSite;
import java.util.ArrayList;
import java.util.Arrays;
import java.util.Collections;
import java.util.List;
import java.util.Map;
import java.util.Set;
import java.util.WeakHashMap;

/**
 * Bootstrap for unknown generic application {@code invokedynamic} sites (ADR 0012 §1a).
 *
 * <p>Each bootstrap matches one {@link Apply} entrypoint stack signature and returns a
 * {@link MutableCallSite} implementing a bounded depth-4 polymorphic inline cache (PIC).
 * Guards test {@code target instanceof Pap p && p.fun == cachedFun &&
 * p.wordCount() == cw && p.refCount() == cr}. Exact saturation installs the captured
 * plus new lanes and returns {@link Abi#CONTINUE} through the register path (no
 * {@code Thunk}/{@code Con}/shape dispatch); undersaturation delegates to the matching
 * {@link Apply} entrypoint (drain, extension and fault semantics identical). Misses with
 * depth below 4 prepend a {@link MethodHandles#guardWithTest} entry via plain
 * {@link MutableCallSite#setTarget} (JMM-safe: a stale target falls back to {@link Apply}
 * with identical semantics); the fifth distinct shape transitions permanently to the
 * megamorphic {@link Apply} handle. Unevaluated {@link Thunk}, over-saturated {@link Pap}
 * and blackhole targets always fall through to {@link Apply}.
 */
public final class ApplyBootstrap {
  /** Bootstrap method names the loader allowlists (ADR 0012 §1a). */
  public static final Set<String> ALLOWED_BOOTSTRAPS = Set.of(
      "bootstrapVoid",
      "bootstrapRef",
      "bootstrapWord",
      "bootstrapRR",
      "bootstrapRW",
      "bootstrapWR",
      "bootstrapWW",
      "bootstrapRV",
      "bootstrapWV");

  /**
   * W28: cap inline PIC guard chains at 2 shapes (matching HotSpot C2's
   * {@code TypeProfileWidth = 2} bimorphic receiver inline cache); sites seeing
   * {@code >= 3} distinct shapes transition to the typed {@code Apply.apply1*}/
   * {@code apply2*} dispatcher backed by {@code Pap.shapeTag} {@code tableswitch}.
   */
  static final int MAX_DEPTH = 2;

  // Wave 30D: hoisted fallback descriptor constants (zero allocation on
  // non-Pap targets: the guarded noteShape call below reuses these instead
  // of building 4 varargs MethodType arrays per fallback miss).
  private static final MethodType MT_FALLBACK_VOID_TEST = MethodType.methodType(
      boolean.class, Fiber.class, Object.class, Info.class, int.class, int.class);
  private static final MethodType MT_FALLBACK_VOID_FAST =
      MethodType.methodType(int.class, Fiber.class, Object.class, Info.class);
  private static final MethodType MT_FALLBACK_VOID_DIRECT = MethodType.methodType(int.class,
      Fiber.class, Object.class, Info.class, int.class, int.class, MethodHandle.class);
  private static final MethodType MT_FALLBACK_VOID_APPLY =
      MethodType.methodType(int.class, Fiber.class, Object.class);
  private static final MethodType MT_FALLBACK_REF_TEST = MethodType.methodType(boolean.class,
      Fiber.class, Object.class, Object.class, Info.class, int.class, int.class);
  private static final MethodType MT_FALLBACK_REF_FAST = MethodType.methodType(int.class,
      Fiber.class, Object.class, Object.class, Info.class);
  private static final MethodType MT_FALLBACK_REF_DIRECT = MethodType.methodType(int.class,
      Fiber.class, Object.class, Object.class, Info.class, int.class, int.class,
      MethodHandle.class);
  private static final MethodType MT_FALLBACK_REF_APPLY = MethodType.methodType(int.class,
      Fiber.class, Object.class, Object.class);
  private static final MethodType MT_FALLBACK_WORD_TEST = MethodType.methodType(boolean.class,
      Fiber.class, Object.class, long.class, Info.class, int.class, int.class);
  private static final MethodType MT_FALLBACK_WORD_FAST = MethodType.methodType(int.class,
      Fiber.class, Object.class, long.class, Info.class);
  private static final MethodType MT_FALLBACK_WORD_DIRECT = MethodType.methodType(int.class,
      Fiber.class, Object.class, long.class, Info.class, int.class, int.class,
      MethodHandle.class);
  private static final MethodType MT_FALLBACK_WORD_APPLY = MethodType.methodType(int.class,
      Fiber.class, Object.class, long.class);
  private static final MethodType MT_FALLBACK_RR_TEST = MethodType.methodType(boolean.class,
      Fiber.class, Object.class, Object.class, Object.class, Info.class, int.class, int.class);
  private static final MethodType MT_FALLBACK_RR_FAST = MethodType.methodType(int.class,
      Fiber.class, Object.class, Object.class, Object.class, Info.class);
  private static final MethodType MT_FALLBACK_RR_DIRECT = MethodType.methodType(int.class,
      Fiber.class, Object.class, Object.class, Object.class, Info.class, int.class, int.class,
      MethodHandle.class);
  private static final MethodType MT_FALLBACK_RR_APPLY = MethodType.methodType(int.class,
      Fiber.class, Object.class, Object.class, Object.class);
  private static final MethodType MT_FALLBACK_RW_TEST = MethodType.methodType(boolean.class,
      Fiber.class, Object.class, Object.class, long.class, Info.class, int.class, int.class);
  private static final MethodType MT_FALLBACK_RW_FAST = MethodType.methodType(int.class,
      Fiber.class, Object.class, Object.class, long.class, Info.class);
  private static final MethodType MT_FALLBACK_RW_DIRECT = MethodType.methodType(int.class,
      Fiber.class, Object.class, Object.class, long.class, Info.class, int.class, int.class,
      MethodHandle.class);
  private static final MethodType MT_FALLBACK_RW_APPLY = MethodType.methodType(int.class,
      Fiber.class, Object.class, Object.class, long.class);
  private static final MethodType MT_FALLBACK_WR_TEST = MethodType.methodType(boolean.class,
      Fiber.class, Object.class, long.class, Object.class, Info.class, int.class, int.class);
  private static final MethodType MT_FALLBACK_WR_FAST = MethodType.methodType(int.class,
      Fiber.class, Object.class, long.class, Object.class, Info.class);
  private static final MethodType MT_FALLBACK_WR_DIRECT = MethodType.methodType(int.class,
      Fiber.class, Object.class, long.class, Object.class, Info.class, int.class, int.class,
      MethodHandle.class);
  private static final MethodType MT_FALLBACK_WR_APPLY = MethodType.methodType(int.class,
      Fiber.class, Object.class, long.class, Object.class);
  private static final MethodType MT_FALLBACK_WW_TEST = MethodType.methodType(boolean.class,
      Fiber.class, Object.class, long.class, long.class, Info.class, int.class, int.class);
  private static final MethodType MT_FALLBACK_WW_FAST = MethodType.methodType(int.class,
      Fiber.class, Object.class, long.class, long.class, Info.class);
  private static final MethodType MT_FALLBACK_WW_DIRECT = MethodType.methodType(int.class,
      Fiber.class, Object.class, long.class, long.class, Info.class, int.class, int.class,
      MethodHandle.class);
  private static final MethodType MT_FALLBACK_WW_APPLY = MethodType.methodType(int.class,
      Fiber.class, Object.class, long.class, long.class);
  private static final MethodType MT_FALLBACK_RV_TEST = MethodType.methodType(boolean.class,
      Fiber.class, Object.class, Object.class, Info.class, int.class, int.class);
  private static final MethodType MT_FALLBACK_RV_FAST = MethodType.methodType(int.class,
      Fiber.class, Object.class, Object.class, Info.class);
  private static final MethodType MT_FALLBACK_RV_DIRECT = MethodType.methodType(int.class,
      Fiber.class, Object.class, Object.class, Info.class, int.class, int.class,
      MethodHandle.class);
  private static final MethodType MT_FALLBACK_RV_APPLY = MethodType.methodType(int.class,
      Fiber.class, Object.class, Object.class);
  private static final MethodType MT_FALLBACK_WV_TEST = MethodType.methodType(boolean.class,
      Fiber.class, Object.class, long.class, Info.class, int.class, int.class);
  private static final MethodType MT_FALLBACK_WV_FAST = MethodType.methodType(int.class,
      Fiber.class, Object.class, long.class, Info.class);
  private static final MethodType MT_FALLBACK_WV_DIRECT = MethodType.methodType(int.class,
      Fiber.class, Object.class, long.class, Info.class, int.class, int.class,
      MethodHandle.class);
  private static final MethodType MT_FALLBACK_WV_APPLY = MethodType.methodType(int.class,
      Fiber.class, Object.class, long.class);

  /**
   * Wave 33D: link-time method types of the unevaluated-thunk guards and
   * targets. The guard proves {@code target instanceof Thunk} with the
   * cached {@code Info}; the target re-forces (or reuses) the evaluation
   * and enters the saturated direct entry, exactly like the sibling {@code
   * direct*} methods.
   */
  private static final MethodType MT_THUNK_TEST_REF = MethodType.methodType(boolean.class,
      Fiber.class, Object.class, Object.class, Info.class);
  private static final MethodType MT_THUNK_TARGET_REF = MethodType.methodType(int.class,
      Fiber.class, Object.class, Object.class, Info.class, MethodHandle.class, Info.class,
      int.class, int.class, MethodHandle.class);
  private static final MethodType MT_THUNK_TEST_WORD = MethodType.methodType(boolean.class,
      Fiber.class, Object.class, long.class, Info.class);
  private static final MethodType MT_THUNK_TARGET_WORD = MethodType.methodType(int.class,
      Fiber.class, Object.class, long.class, Info.class, MethodHandle.class, Info.class,
      int.class, int.class, MethodHandle.class);
  private static final MethodType MT_THUNK_TEST_VOID = MethodType.methodType(boolean.class,
      Fiber.class, Object.class, Info.class);
  private static final MethodType MT_THUNK_TARGET_VOID = MethodType.methodType(int.class,
      Fiber.class, Object.class, Info.class, MethodHandle.class, Info.class,
      int.class, int.class, MethodHandle.class);

  /**
   * Lane rts-dispatcher-info-apply-opt: hoisted link-time site types for the
   * nine bootstraps. Each bootstrap links once per {@code invokedynamic}
   * site and previously allocated a fresh {@code MethodType} for the shape
   * check; the constants are type-identical ({@code MethodType.equals})
   * with zero per-link allocation. {@code RV} shares the ref shape and
   * {@code WV} shares the word shape. Link time only — never consulted on
   * the steady-state guard chain (steady state allocates nothing already).
   */
  private static final MethodType MT_LINK_VOID = MethodType.methodType(int.class,
      Fiber.class, Object.class);
  private static final MethodType MT_LINK_REF = MethodType.methodType(int.class,
      Fiber.class, Object.class, Object.class);
  private static final MethodType MT_LINK_WORD = MethodType.methodType(int.class,
      Fiber.class, Object.class, long.class);
  private static final MethodType MT_LINK_RR = MethodType.methodType(int.class,
      Fiber.class, Object.class, Object.class, Object.class);
  private static final MethodType MT_LINK_RW = MethodType.methodType(int.class,
      Fiber.class, Object.class, Object.class, long.class);
  private static final MethodType MT_LINK_WR = MethodType.methodType(int.class,
      Fiber.class, Object.class, long.class, Object.class);
  private static final MethodType MT_LINK_WW = MethodType.methodType(int.class,
      Fiber.class, Object.class, long.class, long.class);

  /**
   * W16-2: per-PIC-site state registry for test seams. Weak keys so a
   * collected call site never survives through this map; values are the
   * site's own state (alive exactly while the site is reachable).
   */
  private static final Map<CallSite, Pic> SITES =
      Collections.synchronizedMap(new WeakHashMap<>());

  /**
   * W16-2: whether the PIC site has flipped to megamorphic (test seam).
   * Unknown (already collected) sites report false. Public so compiler-tree
   * checks can assert PIC settlement across packages.
   */
  public static boolean isMegamorphicForTests(CallSite site) {
    Pic st = SITES.get(site);
    if (st == null) {
      return false;
    }
    synchronized (st) {
      return st.megamorphic;
    }
  }

  /**
   * W35G: post-link retarget count (test seam). Counts only steady-state
   * {@code setTarget} transitions from {@link #addLocked} and {@link
   * #installThunkEntry} (generalize, new entry, thunk specialization,
   * megamorphic flip); initial per-site fallback linkage in the {@code
   * new*Site} constructors is link-time and never counted.
   */
  private static final java.util.concurrent.atomic.AtomicLong RETARGETS =
      new java.util.concurrent.atomic.AtomicLong();

  /**
   * W35G: post-link retarget count since the last {@link #resetRetargetsForTests}.
   * Public so compiler-tree checks can assert zero steady-state retargets.
   */
  public static long retargetCountForTests() {
    return RETARGETS.get();
  }

  /** W35G: zero the post-link retarget count (test-only). */
  public static void resetRetargetsForTests() {
    RETARGETS.set(0L);
  }

  /** W35G: record one post-link guard-chain transition. */
  private static void noteRetarget() {
    RETARGETS.incrementAndGet();
  }

  /**
   * Note [W282 lane-chain direct saturation]
   * ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
   * A curried multi-stage call reaches one {@code invokedynamic} site
   * per stage, and every non-saturating stage materialized a heap
   * {@code Pap} on the register path. The PIC builders pre-classify a
   * stage sequence by lane totals instead: when the summed stage
   * words/refs exactly saturate the remaining arity at the final
   * stage, the shape is direct-saturable Pap-free (the compiler-side
   * lane-exact verdict in {@code PapSpecializer} decides the same
   * flattening with {@code Rep} lists); a still-partial total keeps
   * its exact remainder, and a stage that saturates or overshoots
   * before the last productive stage, mismatched/null/negative
   * stage coordinates, or overflowing totals fail closed to the
   * allocating path. Zero-width stages make no progress.
   */
  public record LaneChainDecision(
      boolean directSaturate, boolean allocatesPap, int remainingArity,
      int totalWords, int totalRefs, String reason) {}

  /** Lane-total saturation verdict for successive per-stage lane counts. */
  public static LaneChainDecision decideLaneChain(
      int expectedArity, int[] stageWords, int[] stageRefs) {
    LaneChainDecision unknown = new LaneChainDecision(false, true, -1, -1, -1,
        "lane-chain-unknown-arity");
    if (expectedArity < 0 || stageWords == null || stageRefs == null
        || stageWords.length != stageRefs.length) {
      return unknown;
    }
    int lastProductive = -1;
    int checkWords = 0;
    int checkRefs = 0;
    for (int i = 0; i < stageWords.length; i++) {
      if (stageWords[i] < 0 || stageRefs[i] < 0) {
        return unknown;
      }
      if (stageWords[i] > Integer.MAX_VALUE - checkWords
          || stageRefs[i] > Integer.MAX_VALUE - checkRefs) {
        return new LaneChainDecision(false, true, -1, -1, -1, "lane-chain-overflow");
      }
      checkWords += stageWords[i];
      checkRefs += stageRefs[i];
      if (stageWords[i] + stageRefs[i] > 0) {
        lastProductive = i;
      }
    }
    int totalWords = 0;
    int totalRefs = 0;
    for (int i = 0; i < stageWords.length; i++) {
      if (stageWords[i] > Integer.MAX_VALUE - totalWords
          || stageRefs[i] > Integer.MAX_VALUE - totalRefs) {
        return new LaneChainDecision(false, true, -1, -1, -1, "lane-chain-overflow");
      }
      totalWords += stageWords[i];
      totalRefs += stageRefs[i];
      int total = totalWords + totalRefs;
      if (i < lastProductive && total >= expectedArity) {
        return new LaneChainDecision(false, true, -1, totalWords, totalRefs,
            "lane-chain-oversaturated");
      }
    }
    int total = totalWords + totalRefs;
    if (total == expectedArity) {
      return new LaneChainDecision(true, false, 0, totalWords, totalRefs,
          "lane-chain-saturated");
    }
    if (total < expectedArity) {
      return new LaneChainDecision(false, true, expectedArity - total, totalWords, totalRefs,
          "lane-chain-partial");
    }
    return new LaneChainDecision(false, true, -1, totalWords, totalRefs,
        "lane-chain-oversaturated");
  }

  private ApplyBootstrap() {}

  // ------------------------------------------------------------ bootstraps

  public static CallSite bootstrapVoid(MethodHandles.Lookup lookup, String name, MethodType type)
      throws Exception {
    expect(type, MT_LINK_VOID);
    return newVoidSite(type);
  }

  public static CallSite bootstrapRef(MethodHandles.Lookup lookup, String name, MethodType type)
      throws Exception {
    expect(type, MT_LINK_REF);
    return newRefSite(type);
  }

  public static CallSite bootstrapWord(MethodHandles.Lookup lookup, String name, MethodType type)
      throws Exception {
    expect(type, MT_LINK_WORD);
    return newWordSite(type);
  }

  public static CallSite bootstrapRR(MethodHandles.Lookup lookup, String name, MethodType type)
      throws Exception {
    expect(type, MT_LINK_RR);
    return newRRSite(type);
  }

  public static CallSite bootstrapRW(MethodHandles.Lookup lookup, String name, MethodType type)
      throws Exception {
    expect(type, MT_LINK_RW);
    return newRWSite(type);
  }

  public static CallSite bootstrapWR(MethodHandles.Lookup lookup, String name, MethodType type)
      throws Exception {
    expect(type, MT_LINK_WR);
    return newWRSite(type);
  }

  public static CallSite bootstrapWW(MethodHandles.Lookup lookup, String name, MethodType type)
      throws Exception {
    expect(type, MT_LINK_WW);
    return newWWSite(type);
  }

  public static CallSite bootstrapRV(MethodHandles.Lookup lookup, String name, MethodType type)
      throws Exception {
    expect(type, MT_LINK_REF);
    return newRVSite(type);
  }

  public static CallSite bootstrapWV(MethodHandles.Lookup lookup, String name, MethodType type)
      throws Exception {
    expect(type, MT_LINK_WORD);
    return newWVSite(type);
  }

  /*
   * Note [B3 Caf Closure Inline Budget]
   * ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
   * Every link-time bootstrap entry above must stay a type check plus a
   * site construction with zero `invokedynamic` string concatenation, so
   * the call-site linkage path stays compact (see Note [B3 Caf Closure
   * Inline Budget] in {@link Pap}). The link-type refusal text lives in
   * the cold builder below; the message is byte-identical to the inline
   * throw it replaces.
   */

  /** Cold link-type refusal (See Note [B3 Caf Closure Inline Budget]). */
  private static IllegalArgumentException rejectLinkType(MethodType got, MethodType want) {
    return new IllegalArgumentException("bad indy type " + got + ", want " + want);
  }

  private static void expect(MethodType got, MethodType want) {
    if (!got.equals(want)) {
      throw rejectLinkType(got, want);
    }
  }

  // ---------------------------------------------------------------- states

  /**
   * Wave 33B: opt-in flat exact-class PIC guard ({@code
   * -Dghcjvm.rts.flatExactPic=true}, default {@code false} so the shared
   * AOT-warmed {@code test*}/{@code direct*} helpers stay unified across
   * shapes without per-subclass Tier-3 warmup overhead); read only at
   * link/miss time ({@link #addLocked}/{@link #rebuildChain}).
   */
  static boolean flatExactPicEnabled() {
    return Boolean.getBoolean("ghcjvm.rts.flatExactPic");
  }

  /**
   * One cached Pap shape: function entry plus captured lane counts plus the
   * target's remaining arity. Two PAPs can share {@code (fun, cw, cr)} with
   * different {@code arityLeft} (a consumed trailing {@code void} costs
   * arity but no lanes), so the key keeps the arity to route each shape to
   * the right target.
   *
   * <p>W15-1: {@code dict} is the optional captured constant {@code Con}/{@code
   * Pap} dictionary identity (see {@link PapSpecializer#dictionaryOf}),
   * compared by reference. Two PAPs can share {@code (fun, cw, cr,
   * arityLeft)} across dictionaries, so the key keeps the dictionary to let
   * each hot dictionary fold its own guarded specialization target.
   *
   * <p>P2: the cached dictionary is held weakly (identity hash stored
   * alongside) so PIC entries never strongly root the captured guest heap.
   * Cleared entries miss and are evicted; guards compare via {@code get()}.
   *
   * <p>Wave 33B: {@code exactPapClass} is the flat {@code Pap} subclass for
   * shapes cached from {@code Pap} targets ({@code null} for {@code N} and
   * bare-{@code Info} images); {@code generalTest} is the class-agnostic
   * bound guard the entry falls back to when a second exact class arrives.
   */
  private record Entry(Info fun, int cw, int cr, int arityLeft,
      java.lang.ref.WeakReference<Object> dictRef, int dictHash, Class<?> exactPapClass,
      MethodHandle test, MethodHandle generalTest) {
    Entry(Info fun, int cw, int cr, int arityLeft, Object dict, MethodHandle test) {
      this(fun, cw, cr, arityLeft,
          dict == null ? null : new java.lang.ref.WeakReference<>(dict),
          dict == null ? 0 : System.identityHashCode(dict), null, test, test);
    }

    Entry(Info fun, int cw, int cr, int arityLeft, Object dict, Class<?> exactPapClass,
        MethodHandle test, MethodHandle generalTest) {
      this(fun, cw, cr, arityLeft,
          dict == null ? null : new java.lang.ref.WeakReference<>(dict),
          dict == null ? 0 : System.identityHashCode(dict), exactPapClass, test,
          generalTest);
    }

    /** Live dictionary referent, or null when absent/cleared. */
    Object dict() {
      return dictRef == null ? null : dictRef.get();
    }

    /** True when this entry names a collected dictionary. */
    boolean dictCleared() {
      return dictRef != null && dictRef.get() == null;
    }

    /** Weak-aware shape equality (cleared entries never match). */
    boolean sameShape(Shape s) {
      if (fun != s.fun() || cw != s.cw() || cr != s.cr() || arityLeft != s.arityLeft()) {
        return false;
      }
      Object sd = s.dict();
      if (dictRef == null) {
        return sd == null;
      }
      Object live = dictRef.get();
      if (live == null || sd == null) {
        return false;
      }
      return live == sd && dictHash == System.identityHashCode(sd);
    }
  }

  /**
   * Wave 33D: one cached unevaluated-thunk shape: the thunk's own {@link
   * Info} plus the guard/target pair that forces it once and enters the
   * settled Pap's bound direct entry. Held separately from {@link
   * Pic#entries} so unevaluated-thunk specialization never pollutes the
   * settled-Pap PIC the Wave 30E legs assert stays empty.
   */
  private record ThunkEntry(Info thunkInfo, MethodHandle test, MethodHandle target) {}

  /** Per-site PIC state; mutated only under its own monitor. */
  private abstract static sealed class Pic
      permits VoidPic, RefPic, WordPic, RRPic, RWPic, WRPic, WWPic, RVPic, WVPic {
    final MutableCallSite site;
    final List<Entry> entries = new ArrayList<>();
    /** Wave 33D: the linked unevaluated-thunk specialization, if any. */
    ThunkEntry thunkEntry;
    boolean megamorphic;
    /** The state-bound fallback; the guard chain tail until megamorphic. */
    MethodHandle fallback;

    Pic(MethodType type) {
      this.site = new MutableCallSite(type);
    }
  }

  private static final class VoidPic extends Pic {
    VoidPic(MethodType type) {
      super(type);
    }
  }

  private static final class RefPic extends Pic {
    RefPic(MethodType type) {
      super(type);
    }
  }

  private static final class WordPic extends Pic {
    WordPic(MethodType type) {
      super(type);
    }
  }

  private static final class RRPic extends Pic {
    RRPic(MethodType type) {
      super(type);
    }
  }

  private static final class RWPic extends Pic {
    RWPic(MethodType type) {
      super(type);
    }
  }

  private static final class WRPic extends Pic {
    WRPic(MethodType type) {
      super(type);
    }
  }

  private static final class WWPic extends Pic {
    WWPic(MethodType type) {
      super(type);
    }
  }

  private static final class RVPic extends Pic {
    RVPic(MethodType type) {
      super(type);
    }
  }

  private static final class WVPic extends Pic {
    WVPic(MethodType type) {
      super(type);
    }
  }

  /**
   * Lane rts-dispatcher-info-apply-opt: hoisted link-time fallback types for
   * the nine site constructors. Each {@code new*Site} links once per {@code
   * invokedynamic} site and previously allocated a fresh {@code MethodType}
   * for the {@code findStatic} below; the constants are type-identical with
   * zero per-link allocation.
   */
  private static final MethodType MT_SITE_VOID = MethodType.methodType(int.class,
      VoidPic.class, Fiber.class, Object.class);
  private static final MethodType MT_SITE_REF = MethodType.methodType(int.class,
      RefPic.class, Fiber.class, Object.class, Object.class);
  private static final MethodType MT_SITE_WORD = MethodType.methodType(int.class,
      WordPic.class, Fiber.class, Object.class, long.class);
  private static final MethodType MT_SITE_RR = MethodType.methodType(int.class,
      RRPic.class, Fiber.class, Object.class, Object.class, Object.class);
  private static final MethodType MT_SITE_RW = MethodType.methodType(int.class,
      RWPic.class, Fiber.class, Object.class, Object.class, long.class);
  private static final MethodType MT_SITE_WR = MethodType.methodType(int.class,
      WRPic.class, Fiber.class, Object.class, long.class, Object.class);
  private static final MethodType MT_SITE_WW = MethodType.methodType(int.class,
      WWPic.class, Fiber.class, Object.class, long.class, long.class);
  private static final MethodType MT_SITE_RV = MethodType.methodType(int.class,
      RVPic.class, Fiber.class, Object.class, Object.class);
  private static final MethodType MT_SITE_WV = MethodType.methodType(int.class,
      WVPic.class, Fiber.class, Object.class, long.class);

  // ------------------------------------------------------------- site setup

  private static CallSite newVoidSite(MethodType type) throws Exception {
    VoidPic st = new VoidPic(type);
    MethodHandle fb = MethodHandles.lookup()
        .findStatic(
            ApplyBootstrap.class,
            "fallbackVoid",
            MT_SITE_VOID);
    MethodHandle bound = MethodHandles.insertArguments(fb, 0, st);
    st.fallback = bound;
    st.site.setTarget(bound);
    SITES.put(st.site, st);
    return st.site;
  }

  private static CallSite newRefSite(MethodType type) throws Exception {
    RefPic st = new RefPic(type);
    MethodHandle fb = MethodHandles.lookup()
        .findStatic(
            ApplyBootstrap.class,
            "fallbackRef",
            MT_SITE_REF);
    MethodHandle bound = MethodHandles.insertArguments(fb, 0, st);
    st.fallback = bound;
    st.site.setTarget(bound);
    SITES.put(st.site, st);
    return st.site;
  }

  private static CallSite newWordSite(MethodType type) throws Exception {
    WordPic st = new WordPic(type);
    MethodHandle fb = MethodHandles.lookup()
        .findStatic(
            ApplyBootstrap.class,
            "fallbackWord",
            MT_SITE_WORD);
    MethodHandle bound = MethodHandles.insertArguments(fb, 0, st);
    st.fallback = bound;
    st.site.setTarget(bound);
    SITES.put(st.site, st);
    return st.site;
  }

  private static CallSite newRRSite(MethodType type) throws Exception {
    RRPic st = new RRPic(type);
    SITES.put(st.site, st);
    MethodHandle fb = MethodHandles.lookup()
        .findStatic(
            ApplyBootstrap.class,
            "fallbackRR",
            MT_SITE_RR);
    MethodHandle bound = MethodHandles.insertArguments(fb, 0, st);
    st.fallback = bound;
    st.site.setTarget(bound);
    return st.site;
  }

  private static CallSite newRWSite(MethodType type) throws Exception {
    RWPic st = new RWPic(type);
    SITES.put(st.site, st);
    MethodHandle fb = MethodHandles.lookup()
        .findStatic(
            ApplyBootstrap.class,
            "fallbackRW",
            MT_SITE_RW);
    MethodHandle bound = MethodHandles.insertArguments(fb, 0, st);
    st.fallback = bound;
    st.site.setTarget(bound);
    return st.site;
  }

  private static CallSite newWRSite(MethodType type) throws Exception {
    WRPic st = new WRPic(type);
    SITES.put(st.site, st);
    MethodHandle fb = MethodHandles.lookup()
        .findStatic(
            ApplyBootstrap.class,
            "fallbackWR",
            MT_SITE_WR);
    MethodHandle bound = MethodHandles.insertArguments(fb, 0, st);
    st.fallback = bound;
    st.site.setTarget(bound);
    return st.site;
  }

  private static CallSite newWWSite(MethodType type) throws Exception {
    WWPic st = new WWPic(type);
    SITES.put(st.site, st);
    MethodHandle fb = MethodHandles.lookup()
        .findStatic(
            ApplyBootstrap.class,
            "fallbackWW",
            MT_SITE_WW);
    MethodHandle bound = MethodHandles.insertArguments(fb, 0, st);
    st.fallback = bound;
    st.site.setTarget(bound);
    return st.site;
  }

  private static CallSite newRVSite(MethodType type) throws Exception {
    RVPic st = new RVPic(type);
    MethodHandle fb = MethodHandles.lookup()
        .findStatic(
            ApplyBootstrap.class,
            "fallbackRV",
            MT_SITE_RV);
    MethodHandle bound = MethodHandles.insertArguments(fb, 0, st);
    st.fallback = bound;
    st.site.setTarget(bound);
    SITES.put(st.site, st);
    return st.site;
  }

  private static CallSite newWVSite(MethodType type) throws Exception {
    WVPic st = new WVPic(type);
    MethodHandle fb = MethodHandles.lookup()
        .findStatic(
            ApplyBootstrap.class,
            "fallbackWV",
            MT_SITE_WV);
    MethodHandle bound = MethodHandles.insertArguments(fb, 0, st);
    st.fallback = bound;
    st.site.setTarget(bound);
    SITES.put(st.site, st);
    return st.site;
  }

  // ---------------------------------------------------------------- guards
  //
  // Wave 30E: settled-Thunk indirection PIC unwrap. When the target is an
  // already-evaluated Thunk (INDIRECTION -> Pap), the guard resolves it
  // through Apply.peekIndirectionPap (never mutating f.fuel, so guard
  // misses stay side-effect-free) instead of missing the PIC. The
  // per-site (wNeed, rNeed) peak headroom constants match Apply's own
  // resolveIndirectionPap call sites.

  /*
   * Note [W285 Flattened PIC Guards]
   * ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
   * The invokedynamic PIC chain is capped at two shapes (see
   * {@link #MAX_DEPTH}), so steady-state sites are monomorphic or
   * bimorphic and C2's {@code TypeProfileWidth = 2} budget applies.
   * The nine general guards used to duplicate the guardPap +
   * fun/counts tail verbatim; they now delegate to the single
   * {@code testShape} tail below (one canonical copy per lane, each
   * delegator under HotSpot's 35-byte inline budget), and the exact
   * guards delegate to the one {@code testExactPap} cast. The
   * bare-Info arm of {@code guardPap} rides the cold
   * {@code guardInfoPap} twin (identical verdicts; arity-0 keeps the
   * fault path). Settled-Pap targets never touch the Thunk peek, and
   * the peek itself never mutates fuel (guard misses stay
   * side-effect-free) — INV-RTS-004 acquire/release pairing over the
   * single multiplexed slot word is unchanged.
   */
  private static Pap guardPap(Fiber f, Object target, int wNeed, int rNeed) {
    if (target instanceof Pap p) {
      return p;
    }
    if (target instanceof Thunk t) {
      return Apply.peekIndirectionPap(f, t, wNeed, rNeed);
    }
    return guardInfoPap(target);
  }

  /** Cold bare-FUNCTION-Info arm of {@link #guardPap} (See Note [W285]). */
  private static Pap guardInfoPap(Object target) {
    // Wave 32C: bare FUNCTION Info targets (zero-capture fully-unsaturated
    // function values) resolve to a cached zero-capture Pap so PIC sites
    // stabilize instead of spinning on fallback forever. Arity-0 keeps the
    // fault path (entered, never a value).
    if (target instanceof Info info && info.kind == Abi.FUNCTION && info.formalArity >= 1) {
      return Pap.ofFunction(info);
    }
    return null;
  }

  /**
   * Wave 33L: packed 4-bit nibble table mapping {@code (cw << 2) | cr} (for
   * {@code cw in 0..2, cr in 0..2}) to its flat {@link Pap} {@code shapeTag}
   * ({@code 0..8}), with {@code 0xF} sentinel for invalid {@code cr == 3}.
   * Keeps {@link #matchesCounts} under HotSpot C2 {@code MaxInlineSize} (35B)
   * with zero array loads or nested branches so C2 folds link-time constant
   * {@code (cw, cr)} to one byte compare ({@code p.shapeTag == CONST}).
   */
  private static final long FLAT_TAG_NIBBLES =
      ((long) Pap.TAG_C0)
          | ((long) Pap.TAG_R1 << 4)
          | ((long) Pap.TAG_R2 << 8)
          | (0xFL << 12)
          | ((long) Pap.TAG_W1 << 16)
          | ((long) Pap.TAG_W1R1 << 20)
          | ((long) Pap.TAG_W1R2 << 24)
          | (0xFL << 28)
          | ((long) Pap.TAG_W2 << 32)
          | ((long) Pap.TAG_W2R1 << 36)
          | ((long) Pap.TAG_W2R2 << 40)
          | (0xFL << 44);

  /**
   * Wave 33L: O(1) replacement for {@code wordCountOf(p) == cw && refCountOf(p) == cr}
   * on hot PIC guards and {@code direct*}/{@code directThunk*} targets.
   */
  private static boolean matchesCounts(Pap p, int cw, int cr) {
    int tag = p.shapeTag;
    if (tag != Pap.TAG_N) {
      return ((cw | cr) & ~3) == 0
          && cw <= 2
          && tag == (int) ((FLAT_TAG_NIBBLES >>> (((cw << 2) | cr) << 2)) & 0xFL);
    }
    return matchesCountsN((Pap.N) p, cw, cr);
  }

  private static boolean matchesCountsN(Pap.N n, int cw, int cr) {
    return n.words.length == cw && n.refs.length == cr;
  }

  // See Note [W285 Flattened PIC Guards]: one canonical guard tail.
  private static boolean testShape(
      Fiber f, Object target, Info fun, int cw, int cr, int wNeed, int rNeed) {
    Pap p = guardPap(f, target, wNeed, rNeed);
    return p != null && p.fun == fun && matchesCounts(p, cw, cr);
  }

  static boolean testVoid(Fiber f, Object target, Info fun, int cw, int cr) {
    return testShape(f, target, fun, cw, cr, 0, 1);
  }

  static boolean testRef(Fiber f, Object target, Object arg, Info fun, int cw, int cr) {
    return testShape(f, target, fun, cw, cr, 0, 3);
  }

  static boolean testWord(Fiber f, Object target, long arg, Info fun, int cw, int cr) {
    return testShape(f, target, fun, cw, cr, 1, 2);
  }

  static boolean testRR(
      Fiber f, Object target, Object a0, Object a1, Info fun, int cw, int cr) {
    return testShape(f, target, fun, cw, cr, 0, 5);
  }

  static boolean testRW(Fiber f, Object target, Object a0, long a1, Info fun, int cw, int cr) {
    return testShape(f, target, fun, cw, cr, 1, 4);
  }

  static boolean testWR(Fiber f, Object target, long a0, Object a1, Info fun, int cw, int cr) {
    return testShape(f, target, fun, cw, cr, 1, 4);
  }

  static boolean testWW(Fiber f, Object target, long a0, long a1, Info fun, int cw, int cr) {
    return testShape(f, target, fun, cw, cr, 2, 3);
  }

  static boolean testRV(Fiber f, Object target, Object arg, Info fun, int cw, int cr) {
    return testShape(f, target, fun, cw, cr, 0, 4);
  }

  static boolean testWV(Fiber f, Object target, long arg, Info fun, int cw, int cr) {
    return testShape(f, target, fun, cw, cr, 1, 3);
  }

  /**
   * Wave 33B: tiny exact-class PIC guards (~28 bytes of bytecode, zero {@code
   * tableswitch}, zero {@code dropArguments} combinators). For every flat
   * {@code Pap} subclass the runtime class uniquely pins {@code (cw, cr)};
   * there are no {@code Thunk} indirections (a {@code Thunk} target fails the
   * class check and falls through to the {@link Apply} fallback) and
   * {@code fun}/{@code arityLeft} are checked directly on final fields. Each
   * site signature has its own exact-prefix guard so {@link #exactTestHandle}
   * uses a single {@link MethodHandles#insertArguments} with no extra
   * {@code BoundMethodHandle} reinvoker frames.
   */
  // See Note [W285 Flattened PIC Guards]: one canonical exact cast.
  static boolean testExactPap(Object target, Class<?> cls, Info fun, int arityLeft) {
    if (target == null || target.getClass() != cls) {
      return false;
    }
    Pap p = (Pap) target;
    return p.fun == fun && p.arityLeft == arityLeft;
  }

  static boolean testExactVoid(Fiber f, Object target, Class<?> cls, Info fun, int arityLeft) {
    return testExactPap(target, cls, fun, arityLeft);
  }

  static boolean testExactRef(
      Fiber f, Object target, Object arg, Class<?> cls, Info fun, int arityLeft) {
    return testExactPap(target, cls, fun, arityLeft);
  }

  static boolean testExactWord(
      Fiber f, Object target, long arg, Class<?> cls, Info fun, int arityLeft) {
    return testExactPap(target, cls, fun, arityLeft);
  }

  /** Link-time method types of the exact-prefix guards (0 {@code dropArguments}). */
  private static final MethodType MT_EXACT_VOID_TEST = MethodType.methodType(boolean.class,
      Fiber.class, Object.class, Class.class, Info.class, int.class);

  private static final MethodType MT_EXACT_REF_TEST = MethodType.methodType(boolean.class,
      Fiber.class, Object.class, Object.class, Class.class, Info.class, int.class);

  private static final MethodType MT_EXACT_WORD_TEST = MethodType.methodType(boolean.class,
      Fiber.class, Object.class, long.class, Class.class, Info.class, int.class);

  /**
   * Wave 33B: synthesize the per-entry exact-class guard handle matching the
   * caller's site type via a single trailing {@link MethodHandles#insertArguments}
   * (zero {@code dropArguments} {@code LambdaForm} frames). Link time only
   * (called from {@link #rebuildChain}).
   */
  private static MethodHandle exactTestHandle(MethodType siteType, Class<?> cls, Info fun,
      int arityLeft) throws ReflectiveOperationException {
    int n = siteType.parameterCount();
    String guardName;
    MethodType guardType;
    if (n == 2) {
      guardName = "testExactVoid";
      guardType = MT_EXACT_VOID_TEST;
    } else if (n == 3 && siteType.parameterType(2) == Object.class) {
      guardName = "testExactRef";
      guardType = MT_EXACT_REF_TEST;
    } else if (n == 3 && siteType.parameterType(2) == long.class) {
      guardName = "testExactWord";
      guardType = MT_EXACT_WORD_TEST;
    } else {
      throw rejectExactSiteType(siteType);
    }
    MethodHandle mh = MethodHandles.lookup().findStatic(ApplyBootstrap.class, guardName, guardType);
    return MethodHandles.insertArguments(mh, n, cls, fun, arityLeft);
  }

  /**
   * B3 cold refusal builder for {@link #exactTestHandle}: keeps the
   * link-time guard synthesizer free of string concatenation.
   */
  private static NoSuchMethodException rejectExactSiteType(MethodType siteType) {
    return new NoSuchMethodException("unsupported exact PIC site type: " + siteType);
  }

  /**
   * B3 cold refusal builder for {@link #siteArity}: keeps the lane-arity
   * switch free of string concatenation.
   */
  private static IllegalArgumentException rejectUnknownFastSite(String fastName) {
    return new IllegalArgumentException("unknown fast site: " + fastName);
  }

  // ---------------------------------------------------------------- fast paths
  //
  // W13-4: each fast path takes the PIC shape's constant {@code Info fun} as a
  // trailing argument, bound once per entry in {@link #addLocked} via
  // {@code MethodHandles.insertArguments}. The guard already proved
  // {@code target instanceof Pap p && p.fun == fun && counts match}, and the
  // body re-checks defensively so a stale target still delegates to the
  // matching {@link Apply} entrypoint with identical semantics. On exact
  // saturation the flat captures are unpacked with accessor reads
  // ({@code word(i)}/{@code ref(i)}, zero {@code long[]}/{@code Object[]}/
  // {@code Pap.Saturated} allocation) and, when the direct grant is
  // available, {@code fun.invokeDirect*} runs the callee straight across the
  // {@code invokedynamic} site so C2/GraalVM inlines a constant callee.
  // Undersaturation, oversaturation, Thunk/Con targets and lane mismatches
  // delegate to {@link Apply} (drain, extension and fault parity). The
  // register fallback installs directly into {@code f.w}/{@code f.r} with
  // {@code Pap}-identical clearing/fuel discipline and returns
  // {@code Abi.CONTINUE} (or {@code YIELD} on fuel exhaustion).

  /** Same fast-runtime gate as {@link Apply}/{@link Pap} for clearing/fuel parity. */
  private static final boolean FAST_RUNTIME =
      Boolean.getBoolean("ghcjvm.allowUserFfi") || Boolean.getBoolean("ghcjvm.fastRuntime");

  /** Whether a lane image has a scalar {@code Info.invokeDirect*} trampoline. */
  private static boolean isDirectShape(int words, int refs) {
    if (words == 0 && refs == 0) {
      return true;
    }
    if (refs == 0 && words >= 1 && words <= 3) {
      return true;
    }
    if (words == 0 && refs >= 1 && refs <= 3) {
      return true;
    }
    return (words == 1 && refs == 1) || (words == 2 && refs == 1) || (words == 1 && refs == 2);
  }

  // W43: lane reads go through Apply's single canonical sealed tables
  // (Apply.wordCountOf/refCountOf/wordAt/refAt/copyWordsInto/copyRefsInto)
  // instead of a second inline copy here: one jump table per lane for C2 to
  // inline and profile, ~6 tableswitches less classfile in this class. Same
  // values, same virtual fallbacks, zero dispatch. Call sites below name the
  // Apply readers directly.

  static int fastVoid(Fiber f, Object target, Info fun) {
    // B3Sat: single-pass guard-hit line. The old shape routed every call
    // through guardPap (a call plus the settled-thunk peek for non-Pap
    // targets) and re-probed the Thunk indirection after the counts, so
    // the guard-hit line carried two extra calls C1
    // (TieredStopAtLevel=1) would not inline; the direct probe, the
    // hidden-class specialization, and the Known register tail below are
    // exactly the historical calls in the historical order (the probe
    // stays drainGateOpen-gated, so default-mode slowDirectEligible
    // behavior is unchanged — see the dio-pic-fastvoid leg). The shared
    // (cw, cr) read is lent to the probe below, never re-read. Thunk/
    // Info/Con targets and arity mismatches ride the Apply fallback with
    // identical fuel and semantics.
    if (target instanceof Pap p && p.fun == fun && p.arityLeft == 1) {
      int cw = Apply.wordCountOf(p);
      int cr = Apply.refCountOf(p);
      if (cw == fun.wordArgs && cr == fun.refArgs) {
        int direct = tryDirectVoid(f, p, fun, cw, cr);
        if (direct != Integer.MIN_VALUE) {
          return direct;
        }
        int specialized = PapSpecializer.tryEnterVoidKnown(f, p, cw, cr);
        if (specialized != PapSpecializer.MISS) {
          return specialized;
        }
        return Pap.enterWithVoidKnown(f, p, cw, cr, p.resolvedFun());
      }
    }
    return Apply.applyVoid(f, target);
  }

  static int fastRef(Fiber f, Object target, Object arg, Info fun) {
    // B3Sat: single-pass guard-hit line (see fastVoid): the direct probe
    // stays drainGateOpen-gated, preserving the dio-pic-fastref default-
    // mode contract; the shared (cw, cr) read is lent to the probe below.
    if (target instanceof Pap p && p.fun == fun && p.arityLeft == 1) {
      int cw = Apply.wordCountOf(p);
      int cr = Apply.refCountOf(p);
      if (cw == fun.wordArgs && cr + 1 == fun.refArgs) {
        int direct = tryDirectRef(f, p, fun, cw, cr, arg);
        if (direct != Integer.MIN_VALUE) {
          return direct;
        }
        int specialized = PapSpecializer.tryEnterRefKnown(f, p, arg, cw, cr);
        if (specialized != PapSpecializer.MISS) {
          return specialized;
        }
        return Pap.enterWithRefKnown(f, p, arg, cw, cr, p.resolvedFun());
      }
    }
    return Apply.applyRef(f, target, arg);
  }

  static int fastWord(Fiber f, Object target, long arg, Info fun) {
    // B3Sat: single-pass guard-hit line (see fastVoid): the direct probe
    // stays drainGateOpen-gated; the shared (cw, cr) read is lent to the
    // probe below, never re-read.
    if (target instanceof Pap p && p.fun == fun && p.arityLeft == 1) {
      int cw = Apply.wordCountOf(p);
      int cr = Apply.refCountOf(p);
      if (cw + 1 == fun.wordArgs && cr == fun.refArgs) {
        int direct = tryDirectWord(f, p, fun, cw, cr, arg);
        if (direct != Integer.MIN_VALUE) {
          return direct;
        }
        int specialized = PapSpecializer.tryEnterWordKnown(f, p, arg, cw, cr);
        if (specialized != PapSpecializer.MISS) {
          return specialized;
        }
        return Pap.enterWithWordKnown(f, p, arg, cw, cr, p.resolvedFun());
      }
    }
    return Apply.applyWord(f, target, arg);
  }

  static int fastRR(Fiber f, Object target, Object a0, Object a1, Info fun) {
    Pap p = guardPap(f, target, 0, 5);
    if (p == null || p.fun != fun || p.arityLeft != 2) {
      return Apply.applyRR(f, target, a0, a1);
    }
    int cw = Apply.wordCountOf(p);
    int cr = Apply.refCountOf(p);
    if (cw != fun.wordArgs || cr + 2 != fun.refArgs) {
      return Apply.applyRR(f, target, a0, a1);
    }
    if (target instanceof Thunk t) {
      if (Apply.resolveIndirectionPap(f, t, 0, 5) != p) {
        return Apply.applyRR(f, target, a0, a1);
      }
    }
    int direct = tryDirectRR(f, p, fun, cw, cr, a0, a1);
    if (direct != Integer.MIN_VALUE) {
      return direct;
    }
    // W16-2: hot hidden-class specialization on the stabilized guard-hit
    // path (see fastVoid); MISS falls through to the register path.
    int specialized = PapSpecializer.tryEnterRR(f, p, a0, a1);
    if (specialized != PapSpecializer.MISS) {
      return specialized;
    }
    return enterRRRegisters(f, p, fun, a0, a1);
  }

  static int fastRW(Fiber f, Object target, Object a0, long a1, Info fun) {
    Pap p = guardPap(f, target, 1, 4);
    if (p == null || p.fun != fun || p.arityLeft != 2) {
      return Apply.applyRW(f, target, a0, a1);
    }
    int cw = Apply.wordCountOf(p);
    int cr = Apply.refCountOf(p);
    if (cw + 1 != fun.wordArgs || cr + 1 != fun.refArgs) {
      return Apply.applyRW(f, target, a0, a1);
    }
    if (target instanceof Thunk t) {
      if (Apply.resolveIndirectionPap(f, t, 1, 4) != p) {
        return Apply.applyRW(f, target, a0, a1);
      }
    }
    int direct = tryDirectRW(f, p, fun, cw, cr, a0, a1);
    if (direct != Integer.MIN_VALUE) {
      return direct;
    }
    // W16-2: hot hidden-class specialization on the stabilized guard-hit
    // path (see fastVoid); MISS falls through to the register path.
    int specialized = PapSpecializer.tryEnterRW(f, p, a0, a1);
    if (specialized != PapSpecializer.MISS) {
      return specialized;
    }
    return enterRWRegisters(f, p, fun, a0, a1);
  }

  static int fastWR(Fiber f, Object target, long a0, Object a1, Info fun) {
    Pap p = guardPap(f, target, 1, 4);
    if (p == null || p.fun != fun || p.arityLeft != 2) {
      return Apply.applyWR(f, target, a0, a1);
    }
    int cw = Apply.wordCountOf(p);
    int cr = Apply.refCountOf(p);
    if (cw + 1 != fun.wordArgs || cr + 1 != fun.refArgs) {
      return Apply.applyWR(f, target, a0, a1);
    }
    if (target instanceof Thunk t) {
      if (Apply.resolveIndirectionPap(f, t, 1, 4) != p) {
        return Apply.applyWR(f, target, a0, a1);
      }
    }
    int direct = tryDirectWR(f, p, fun, cw, cr, a0, a1);
    if (direct != Integer.MIN_VALUE) {
      return direct;
    }
    // W16-2: hot hidden-class specialization on the stabilized guard-hit
    // path (see fastVoid); MISS falls through to the register path.
    int specialized = PapSpecializer.tryEnterWR(f, p, a0, a1);
    if (specialized != PapSpecializer.MISS) {
      return specialized;
    }
    return enterWRRegisters(f, p, fun, a0, a1);
  }

  static int fastWW(Fiber f, Object target, long a0, long a1, Info fun) {
    Pap p = guardPap(f, target, 2, 3);
    if (p == null || p.fun != fun || p.arityLeft != 2) {
      return Apply.applyWW(f, target, a0, a1);
    }
    int cw = Apply.wordCountOf(p);
    int cr = Apply.refCountOf(p);
    if (cw + 2 != fun.wordArgs || cr != fun.refArgs) {
      return Apply.applyWW(f, target, a0, a1);
    }
    if (target instanceof Thunk t) {
      if (Apply.resolveIndirectionPap(f, t, 2, 3) != p) {
        return Apply.applyWW(f, target, a0, a1);
      }
    }
    int direct = tryDirectWW(f, p, fun, cw, cr, a0, a1);
    if (direct != Integer.MIN_VALUE) {
      return direct;
    }
    // W16-2: hot hidden-class specialization on the stabilized guard-hit
    // path (see fastVoid); MISS falls through to the register path.
    int specialized = PapSpecializer.tryEnterWW(f, p, a0, a1);
    if (specialized != PapSpecializer.MISS) {
      return specialized;
    }
    return enterWWRegisters(f, p, fun, a0, a1);
  }

  static int fastRV(Fiber f, Object target, Object arg, Info fun) {
    Pap p = guardPap(f, target, 0, 4);
    if (p == null || p.fun != fun || p.arityLeft != 2) {
      return Apply.applyRefVoid(f, target, arg);
    }
    int cw = Apply.wordCountOf(p);
    int cr = Apply.refCountOf(p);
    if (cw != fun.wordArgs || cr + 1 != fun.refArgs) {
      return Apply.applyRefVoid(f, target, arg);
    }
    if (target instanceof Thunk t) {
      if (Apply.resolveIndirectionPap(f, t, 0, 4) != p) {
        return Apply.applyRefVoid(f, target, arg);
      }
    }
    int direct = tryDirectRef(f, p, fun, cw, cr, arg);
    if (direct != Integer.MIN_VALUE) {
      return direct;
    }
    // W16-2: hot hidden-class specialization on the stabilized guard-hit
    // path (see fastVoid); MISS falls through to the register path.
    // See Note [B2 Single-Pass Saturation] in Pap: the (cw, cr) image read
    // above is lent to every probe below, never re-read.
    int specialized = PapSpecializer.tryEnterRefKnown(f, p, arg, cw, cr);
    if (specialized != PapSpecializer.MISS) {
      return specialized;
    }
    return Pap.enterWithRefKnown(f, p, arg, cw, cr, p.resolvedFun());
  }

  static int fastWV(Fiber f, Object target, long arg, Info fun) {
    Pap p = guardPap(f, target, 1, 3);
    if (p == null || p.fun != fun || p.arityLeft != 2) {
      return Apply.applyWordVoid(f, target, arg);
    }
    int cw = Apply.wordCountOf(p);
    int cr = Apply.refCountOf(p);
    if (cw + 1 != fun.wordArgs || cr != fun.refArgs) {
      return Apply.applyWordVoid(f, target, arg);
    }
    if (target instanceof Thunk t) {
      if (Apply.resolveIndirectionPap(f, t, 1, 3) != p) {
        return Apply.applyWordVoid(f, target, arg);
      }
    }
    int direct = tryDirectWord(f, p, fun, cw, cr, arg);
    if (direct != Integer.MIN_VALUE) {
      return direct;
    }
    // W16-2: hot hidden-class specialization on the stabilized guard-hit
    // path (see fastVoid); MISS falls through to the register path.
    // See Note [B2 Single-Pass Saturation] in Pap: the (cw, cr) image read
    // above is lent to every probe below, never re-read.
    int specialized = PapSpecializer.tryEnterWordKnown(f, p, arg, cw, cr);
    if (specialized != PapSpecializer.MISS) {
      return specialized;
    }
    return Pap.enterWithWordKnown(f, p, arg, cw, cr, p.resolvedFun());
  }

  // ------------------------------------------------------- direct attempts
  //
  // B3: the direct-entry targets below keep only the guard-hit line inline;
  // the torn-read thunk recheck rides the shared cold helper and the
  // multi-shape captured cascades ride per-site kind-split helpers
  // (see Note [B3 Cold-Path Outlining for C2/Graal] in {@link Apply}). Same
  // guards, same dispatches, same BLOCK/leaveDirect discipline (each
  // grant-unwind stays an inline leaveDirect-then-rethrow pair, which
  // precise-rethrow typing requires), smaller hot bodies.
  //
  // Each packs the full lane image from flat/accessor reads (no allocation)
  // and, on a granted direct entry, invokes the constant {@code fun} so the
  // callee inlines across the site. Returns {@code Integer.MIN_VALUE} when
  // direct is unavailable (async/checking gate, no $direct entry, grant
  // refused, or shape beyond the scalar trampolines) so the caller takes the
  // allocation-free register path. Mirrors {@code Apply.tryDirectVoid} and
  // siblings: a {@code BLOCK} status returns immediately WITHOUT touching
  // the fiber (park already zeroed the direct depth AND released the fiber
  // to another capability, so even the guarded {@link Fiber#leaveDirect}
  // no-op is an illegal cross-capability touch after BLOCK); every other
  // status leaves the grant before returning, and a {@code Throwable}
  // unwinds the grant before propagating.

  /**
   * B3 shared cold arm for every bound-entry {@code direct*} torn-read
   * recheck: a {@code Thunk} target must resolve (through {@link
   * Apply#resolveIndirectionPap}, without consuming fuel on a miss) to the
   * very {@link Pap} the guard proved, else the caller falls back to its
   * own {@link Apply} entry with identical semantics. Non-thunk targets
   * pass trivially. One call per site instead of an inline
   * instanceof/call/compare/fallback sequence on the guard-hit line.
   */
  private static boolean recheckDirectThunk(
      Fiber f, Object target, Pap p, int wNeed, int rNeed) {
    return !(target instanceof Thunk t)
        || Apply.resolveIndirectionPap(f, t, wNeed, rNeed) == p;
  }

  // See Note [Saturated Direct-Entry Single-Pass Counts] in Apply: the
  // captured image (tw, tr) arrives precomputed from the fast* caller, so
  // no second sealed-shapeTag tableswitch pair runs per probe.
  //
  // P0 perf(pap-apply-b3sat-void-fix): the null-entry decline leads. A fun
  // without a compiled $direct entry (hand-built test callees, default-mode
  // production without $direct) declines here on the two volatile entry
  // reads, skipping the shape tableswitch pair and the fiber-gate loads
  // below; an entry-bearing fun pays the same checks in a new order. All
  // three decline predicates are pure (no fiber, fuel, or explicit-stack
  // effects before the grant), so every input takes exactly the historical
  // direct-vs-MIN_VALUE branch with identical dispatch, and the
  // direct/specialized/register order is unchanged (the grant stays last).
  // See Note [B3 Cold-Path Outlining for C2/Graal] in Apply.
  private static int tryDirectVoid(Fiber f, Pap p, Info fun, int tw, int tr) {
    if (fun.directEntry() == null) {
      return Integer.MIN_VALUE;
    }
    if (!isDirectShape(tw, tr) || !Apply.drainGateOpen(f)) {
      return Integer.MIN_VALUE;
    }
    if (!f.tryEnterDirect()) {
      return Integer.MIN_VALUE;
    }
    // W13-fix: a BLOCK status returns without touching f (park already
    // zeroed the depth and released the fiber to another capability, which
    // may resume it concurrently); every other status leaves the grant.
    int st;
    try {
      if (tw == 0 && tr == 0) {
        st = fun.invokeDirect0(f);
      } else if (tr == 0 && tw >= 1 && tw <= 3) {
        // See Note [B3 Cold-Path Outlining for C2/Graal] in Apply.
        st = tryDirectVoidWords(f, fun, p, tw);
      } else if (tw == 0 && tr >= 1 && tr <= 3) {
        st = tryDirectVoidRefs(f, fun, p, tr);
      } else {
        // See Note [B3 Cold-Path Outlining for C2/Graal] in Apply.
        st = tryDirectVoidMixed(f, fun, p, tw, tr);
      }
    } catch (Throwable t) {
      f.leaveDirect();
      throw t;
    }
    if (st == Abi.BLOCK) {
      return Abi.BLOCK;
    }
    f.leaveDirect();
    return st;
  }

  /**
   * B3 kind-split arm of {@link #tryDirectVoid}: the word-only captured
   * cascade ({@code tw in 1..3}, {@code tr == 0}; the caller proves the
   * shape). Same dispatch order and lanes as the inline sequence it
   * replaces; small enough to inline at the single call site.
   */
  private static int tryDirectVoidWords(Fiber f, Info fun, Pap p, int tw) {
    if (tw == 1) {
      return fun.invokeDirectW1(f, Apply.wordAt(p, 0));
    } else if (tw == 2) {
      return fun.invokeDirectW2(f, Apply.wordAt(p, 0), Apply.wordAt(p, 1));
    } else {
      return fun.invokeDirectW3(f, Apply.wordAt(p, 0), Apply.wordAt(p, 1), Apply.wordAt(p, 2));
    }
  }

  /**
   * B3 kind-split arm of {@link #tryDirectVoid}: the reference-only
   * captured cascade ({@code tr in 1..3}, {@code tw == 0}; the caller proves
   * the shape). Same dispatch order and lanes as the inline sequence it
   * replaces; small enough to inline at the single call site.
   */
  private static int tryDirectVoidRefs(Fiber f, Info fun, Pap p, int tr) {
    if (tr == 1) {
      return fun.invokeDirectR1(f, Apply.refAt(p, 0));
    } else if (tr == 2) {
      return fun.invokeDirectR2(f, Apply.refAt(p, 0), Apply.refAt(p, 1));
    } else {
      return fun.invokeDirectR3(f, Apply.refAt(p, 0), Apply.refAt(p, 1), Apply.refAt(p, 2));
    }
  }

  /**
   * P0 kind-split arm of {@link #tryDirectVoid}: the mixed captured cascade
   * ({@code (1,1), (2,1), (1,2)}}) plus the non-direct-shape decline. Same
   * order, lanes, and grant discipline as the inline sequence it replaces
   * (the caller epilogue leaves the grant and returns {@code MIN_VALUE} for
   * the decline, exactly as the inline {@code leaveDirect}-then-return did);
   * small enough to inline at the single call site so the probe stays under
   * C2 {@code FreqInlineSize} (325 B).
   * See Note [B3 Cold-Path Outlining for C2/Graal] in Apply.
   */
  private static int tryDirectVoidMixed(Fiber f, Info fun, Pap p, int tw, int tr) {
    if (tw == 1 && tr == 1) {
      return fun.invokeDirectW1R1(f, Apply.wordAt(p, 0), Apply.refAt(p, 0));
    } else if (tw == 2 && tr == 1) {
      return fun.invokeDirectW2R1(f, Apply.wordAt(p, 0), Apply.wordAt(p, 1), Apply.refAt(p, 0));
    } else if (tw == 1 && tr == 2) {
      return fun.invokeDirectW1R2(f, Apply.wordAt(p, 0), Apply.refAt(p, 0), Apply.refAt(p, 1));
    } else {
      return Integer.MIN_VALUE;
    }
  }

  private static int tryDirectRef(Fiber f, Pap p, Info fun, int cw, int cr, Object arg) {
    int tw = cw;
    int tr = cr + 1;
    if (tw != fun.wordArgs || tr != fun.refArgs
        || !isDirectShape(tw, tr) || !Apply.drainGateOpen(f) || fun.directEntry() == null) {
      return Integer.MIN_VALUE;
    }
    if (!f.tryEnterDirect()) {
      return Integer.MIN_VALUE;
    }
    // W13-fix: BLOCK never touches f (see tryDirectVoid); other statuses
    // leave the grant, exceptions unwind it.
    int st;
    try {
      if (tw == 0 && tr == 1) {
        st = fun.invokeDirectR1(f, arg);
      } else if (tw == 0 && tr == 2) {
        st = fun.invokeDirectR2(f, Apply.refAt(p, 0), arg);
      } else if (tw == 0 && tr == 3) {
        st = fun.invokeDirectR3(f, Apply.refAt(p, 0), Apply.refAt(p, 1), arg);
      } else if (tw == 1 && tr == 1) {
        st = fun.invokeDirectW1R1(f, Apply.wordAt(p, 0), arg);
      } else if (tw == 1 && tr == 2) {
        // Saturation (tr == cr + 1) pins cr == 1 here.
        st = fun.invokeDirectW1R2(f, Apply.wordAt(p, 0), Apply.refAt(p, 0), arg);
      } else if (tw == 2 && tr == 1) {
        st = fun.invokeDirectW2R1(f, Apply.wordAt(p, 0), Apply.wordAt(p, 1), arg);
      } else {
        f.leaveDirect();
        return Integer.MIN_VALUE;
      }
    } catch (Throwable t) {
      f.leaveDirect();
      throw t;
    }
    if (st == Abi.BLOCK) {
      return Abi.BLOCK;
    }
    f.leaveDirect();
    return st;
  }

  private static int tryDirectWord(Fiber f, Pap p, Info fun, int cw, int cr, long arg) {
    int tw = cw + 1;
    int tr = cr;
    if (tw != fun.wordArgs || tr != fun.refArgs
        || !isDirectShape(tw, tr) || !Apply.drainGateOpen(f) || fun.directEntry() == null) {
      return Integer.MIN_VALUE;
    }
    if (!f.tryEnterDirect()) {
      return Integer.MIN_VALUE;
    }
    // W13-fix: BLOCK never touches f (see tryDirectVoid); other statuses
    // leave the grant, exceptions unwind it.
    int st;
    try {
      if (tr == 0 && tw == 1) {
        st = fun.invokeDirectW1(f, arg);
      } else if (tr == 0 && tw == 2) {
        st = fun.invokeDirectW2(f, Apply.wordAt(p, 0), arg);
      } else if (tr == 0 && tw == 3) {
        st = fun.invokeDirectW3(f, Apply.wordAt(p, 0), Apply.wordAt(p, 1), arg);
      } else if (tw == 1 && tr == 1) {
        st = fun.invokeDirectW1R1(f, arg, Apply.refAt(p, 0));
      } else if (tw == 2 && tr == 1) {
        // Saturation (tw == cw + 1) pins cw == 1 here.
        st = fun.invokeDirectW2R1(f, Apply.wordAt(p, 0), arg, Apply.refAt(p, 0));
      } else if (tw == 1 && tr == 2) {
        st = fun.invokeDirectW1R2(f, arg, Apply.refAt(p, 0), Apply.refAt(p, 1));
      } else {
        f.leaveDirect();
        return Integer.MIN_VALUE;
      }
    } catch (Throwable t) {
      f.leaveDirect();
      throw t;
    }
    if (st == Abi.BLOCK) {
      return Abi.BLOCK;
    }
    f.leaveDirect();
    return st;
  }

  private static int tryDirectRR(Fiber f, Pap p, Info fun, int cw, int cr, Object a0, Object a1) {
    int tw = cw;
    int tr = cr + 2;
    if (tw != fun.wordArgs || tr != fun.refArgs
        || !isDirectShape(tw, tr) || !Apply.drainGateOpen(f) || fun.directEntry() == null) {
      return Integer.MIN_VALUE;
    }
    if (!f.tryEnterDirect()) {
      return Integer.MIN_VALUE;
    }
    // W13-fix: BLOCK never touches f (see tryDirectVoid); other statuses
    // leave the grant, exceptions unwind it.
    int st;
    try {
      // Saturation (tr == cr + 2) pins the captured ref count per branch:
      // tr == 2 -> cr == 0, tr == 3 -> cr == 1; tw == cw likewise.
      if (tw == 0 && tr == 2) {
        st = fun.invokeDirectR2(f, a0, a1);
      } else if (tw == 0 && tr == 3) {
        st = fun.invokeDirectR3(f, Apply.refAt(p, 0), a0, a1);
      } else if (tw == 1 && tr == 2) {
        st = fun.invokeDirectW1R2(f, Apply.wordAt(p, 0), a0, a1);
      } else {
        f.leaveDirect();
        return Integer.MIN_VALUE;
      }
    } catch (Throwable t) {
      f.leaveDirect();
      throw t;
    }
    if (st == Abi.BLOCK) {
      return Abi.BLOCK;
    }
    f.leaveDirect();
    return st;
  }

  private static int tryDirectRW(Fiber f, Pap p, Info fun, int cw, int cr, Object a0, long a1) {
    int tw = cw + 1;
    int tr = cr + 1;
    if (tw != fun.wordArgs || tr != fun.refArgs
        || !isDirectShape(tw, tr) || !Apply.drainGateOpen(f) || fun.directEntry() == null) {
      return Integer.MIN_VALUE;
    }
    if (!f.tryEnterDirect()) {
      return Integer.MIN_VALUE;
    }
    // W13-fix: BLOCK never touches f (see tryDirectVoid); other statuses
    // leave the grant, exceptions unwind it.
    int st;
    try {
      if (tw == 1 && tr == 1) {
        st = fun.invokeDirectW1R1(f, a1, a0);
      } else if (tw == 2 && tr == 1) {
        st = fun.invokeDirectW2R1(f, Apply.wordAt(p, 0), a1, a0);
      } else if (tw == 1 && tr == 2) {
        // Saturation pins cw == 0, cr == 1: one new word, one captured ref, one new ref.
        st = fun.invokeDirectW1R2(f, a1, Apply.refAt(p, 0), a0);
      } else {
        f.leaveDirect();
        return Integer.MIN_VALUE;
      }
    } catch (Throwable t) {
      f.leaveDirect();
      throw t;
    }
    if (st == Abi.BLOCK) {
      return Abi.BLOCK;
    }
    f.leaveDirect();
    return st;
  }

  private static int tryDirectWR(Fiber f, Pap p, Info fun, int cw, int cr, long a0, Object a1) {
    int tw = cw + 1;
    int tr = cr + 1;
    if (tw != fun.wordArgs || tr != fun.refArgs
        || !isDirectShape(tw, tr) || !Apply.drainGateOpen(f) || fun.directEntry() == null) {
      return Integer.MIN_VALUE;
    }
    if (!f.tryEnterDirect()) {
      return Integer.MIN_VALUE;
    }
    // W13-fix: BLOCK never touches f (see tryDirectVoid); other statuses
    // leave the grant, exceptions unwind it.
    int st;
    try {
      if (tw == 1 && tr == 1) {
        st = fun.invokeDirectW1R1(f, a0, a1);
      } else if (tw == 2 && tr == 1) {
        st = fun.invokeDirectW2R1(f, Apply.wordAt(p, 0), a0, a1);
      } else if (tw == 1 && tr == 2) {
        st = fun.invokeDirectW1R2(f, a0, Apply.refAt(p, 0), a1);
      } else {
        f.leaveDirect();
        return Integer.MIN_VALUE;
      }
    } catch (Throwable t) {
      f.leaveDirect();
      throw t;
    }
    if (st == Abi.BLOCK) {
      return Abi.BLOCK;
    }
    f.leaveDirect();
    return st;
  }

  private static int tryDirectWW(Fiber f, Pap p, Info fun, int cw, int cr, long a0, long a1) {
    int tw = cw + 2;
    int tr = cr;
    if (tw != fun.wordArgs || tr != fun.refArgs
        || !isDirectShape(tw, tr) || !Apply.drainGateOpen(f) || fun.directEntry() == null) {
      return Integer.MIN_VALUE;
    }
    if (!f.tryEnterDirect()) {
      return Integer.MIN_VALUE;
    }
    // W13-fix: BLOCK never touches f (see tryDirectVoid); other statuses
    // leave the grant, exceptions unwind it.
    int st;
    try {
      // Saturation (tw == cw + 2) pins the captured word count per branch:
      // tw == 2 -> cw == 0, tw == 3 -> cw == 1. The (1,1)/(1,2) scalar
      // shapes need fewer than two new words and are unreachable here.
      if (tr == 0 && tw == 2) {
        st = fun.invokeDirectW2(f, a0, a1);
      } else if (tr == 0 && tw == 3) {
        st = fun.invokeDirectW3(f, Apply.wordAt(p, 0), a0, a1);
      } else if (tw == 2 && tr == 1) {
        st = fun.invokeDirectW2R1(f, a0, a1, Apply.refAt(p, 0));
      } else {
        f.leaveDirect();
        return Integer.MIN_VALUE;
      }
    } catch (Throwable t) {
      f.leaveDirect();
      throw t;
    }
    if (st == Abi.BLOCK) {
      return Abi.BLOCK;
    }
    f.leaveDirect();
    return st;
  }

  // --------------------------------------------- bound-entry direct targets
  //
  // W13-fix: when the PIC entry builder sees a saturating scalar shape whose
  // {@code Info} already exposes a bound {@code b<label>$direct} entry
  // ({@code fun.directEntry() != null}, a {@code MethodHandle} of exact type
  // {@code (Fiber, long * words, Object * refs)int} bound to the concrete
  // {@code Code} receiver), the guard's target handle invokes that entry
  // directly instead of routing through {@code fun.invokeDirect*} into the
  // megamorphic {@code Code.runDirect*} dispatch, so C2/GraalVM inlines the
  // constant callee across the {@code invokedynamic} site. The per-site
  // {@code direct*} methods below are the guard targets: the {@code entry}
  // handle arrives bound as a trailing constant (exactly like {@code fun}),
  // captured lanes unpack with zero-alloc accessor reads, and the
  // direct-depth bracket skips {@code leaveDirect()} on {@code Abi.BLOCK}
  // (never touches the fiber after park) while unwinding the grant on any
  // {@code Throwable}. Non-saturating shapes and grant/gate refusals take
  // the same fallbacks as the sibling {@code fast*} methods with identical
  // semantics. Eligibility (saturation, scalar shape, exact entry type) is
  // decided once per shape in {@link #addLocked}; the hot path re-checks
  // only the PIC guard.

  /** Exact-type invocation of a bound {@code $direct} entry: no lanes. */
  private static int callDirect(Fiber f, MethodHandle entry) throws Throwable {
    return (int) entry.invokeExact(f);
  }

  /** Exact-type invocation of a bound {@code $direct} entry: one word lane. */
  private static int callDirect(Fiber f, long w0, MethodHandle entry) throws Throwable {
    return (int) entry.invokeExact(f, w0);
  }

  /** Exact-type invocation of a bound {@code $direct} entry: two word lanes. */
  private static int callDirect(Fiber f, long w0, long w1, MethodHandle entry) throws Throwable {
    return (int) entry.invokeExact(f, w0, w1);
  }

  /** Exact-type invocation of a bound {@code $direct} entry: three word lanes. */
  private static int callDirect(Fiber f, long w0, long w1, long w2, MethodHandle entry)
      throws Throwable {
    return (int) entry.invokeExact(f, w0, w1, w2);
  }

  /** Exact-type invocation of a bound {@code $direct} entry: one reference lane. */
  private static int callDirect(Fiber f, Object r0, MethodHandle entry) throws Throwable {
    return (int) entry.invokeExact(f, r0);
  }

  /** Exact-type invocation of a bound {@code $direct} entry: two reference lanes. */
  private static int callDirect(Fiber f, Object r0, Object r1, MethodHandle entry)
      throws Throwable {
    return (int) entry.invokeExact(f, r0, r1);
  }

  /** Exact-type invocation of a bound {@code $direct} entry: three reference lanes. */
  private static int callDirect(Fiber f, Object r0, Object r1, Object r2, MethodHandle entry)
      throws Throwable {
    return (int) entry.invokeExact(f, r0, r1, r2);
  }

  /** Exact-type invocation of a bound {@code $direct} entry: word + reference. */
  private static int callDirect(Fiber f, long w0, Object r0, MethodHandle entry) throws Throwable {
    return (int) entry.invokeExact(f, w0, r0);
  }

  /** Exact-type invocation of a bound {@code $direct} entry: two words + reference. */
  private static int callDirect(Fiber f, long w0, long w1, Object r0, MethodHandle entry)
      throws Throwable {
    return (int) entry.invokeExact(f, w0, w1, r0);
  }

  /** Exact-type invocation of a bound {@code $direct} entry: word + two references. */
  private static int callDirect(Fiber f, long w0, Object r0, Object r1, MethodHandle entry)
      throws Throwable {
    return (int) entry.invokeExact(f, w0, r0, r1);
  }

  /**
   * Bound-entry saturation for the void site: the guard proved the shape, so
   * {@code (cw, cr)} is the full lane image. Falls back to {@link Apply} on
   * any mismatch and to the register-free enter path when the grant or the
   * async/checking gate refuses, exactly like {@link #fastVoid}.
   */
  static int directVoid(Fiber f, Object target, Info fun, int cw, int cr, MethodHandle entry)
      throws Throwable {
    Pap p = guardPap(f, target, 0, 1);
    if (p == null
        || p.fun != fun
        || !matchesCounts(p, cw, cr)
        || p.arityLeft != 1) {
      return Apply.applyVoid(f, target);
    }
    if (cw != fun.wordArgs || cr != fun.refArgs) {
      return Apply.applyVoid(f, target);
    }
    // See Note [B3 Cold-Path Outlining for C2/Graal] in Apply.
    if (!recheckDirectThunk(f, target, p, 0, 1)) {
      return Apply.applyVoid(f, target);
    }
    if (!isDirectShape(cw, cr) || !Apply.drainGateOpen(f) || !f.tryEnterDirect()) {
      return Pap.enterWithVoid(f, p);
    }
    int st;
    try {
      if (cw == 0 && cr == 0) {
        st = callDirect(f, entry);
      } else if (cr == 0) {
        st = directVoidWords(f, p, entry, cw);
      } else if (cw == 0) {
        st = directVoidRefs(f, p, entry, cr);
      } else {
        st = directVoidMixed(f, p, entry, cw, cr);
      }
    } catch (Throwable t) {
      f.leaveDirect();
      throw t;
    }
    if (st == Abi.BLOCK) {
      return Abi.BLOCK;
    }
    f.leaveDirect();
    return st;
  }

  /**
   * B3 kind-split arm of {@link #directVoid}: the word-only captured
   * cascade ({@code cr == 0}, {@code cw in 1..3}; the caller proves the
   * grant and the scalar shape). Same dispatch order and lanes as the
   * inline sequence it replaces; small enough to inline at the single call
   * site.
   */
  private static int directVoidWords(Fiber f, Pap p, MethodHandle entry, int cw)
      throws Throwable {
    if (cw == 1) {
      return callDirect(f, Apply.wordAt(p, 0), entry);
    } else if (cw == 2) {
      return callDirect(f, Apply.wordAt(p, 0), Apply.wordAt(p, 1), entry);
    } else {
      return callDirect(f, Apply.wordAt(p, 0), Apply.wordAt(p, 1), Apply.wordAt(p, 2), entry);
    }
  }

  /**
   * B3 kind-split arm of {@link #directVoid}: the reference-only captured
   * cascade ({@code cw == 0}, {@code cr in 1..3}; the caller proves the
   * grant and the scalar shape). Same dispatch order and lanes as the
   * inline sequence it replaces; small enough to inline at the single call
   * site.
   */
  private static int directVoidRefs(Fiber f, Pap p, MethodHandle entry, int cr)
      throws Throwable {
    if (cr == 1) {
      return callDirect(f, Apply.refAt(p, 0), entry);
    } else if (cr == 2) {
      return callDirect(f, Apply.refAt(p, 0), Apply.refAt(p, 1), entry);
    } else {
      return callDirect(f, Apply.refAt(p, 0), Apply.refAt(p, 1), Apply.refAt(p, 2), entry);
    }
  }

  /**
   * B3 kind-split arm of {@link #directVoid}: the mixed captured cascade
   * ({@code (1,1)}, {@code (2,1)}, {@code (1,2)}; the caller proves the
   * grant and the scalar shape, and any other image declines to the
   * register path exactly as the inline sequence did). Same dispatch order
   * and lanes; small enough to inline at the single call site.
   */
  private static int directVoidMixed(Fiber f, Pap p, MethodHandle entry, int cw, int cr)
      throws Throwable {
    if (cw == 1 && cr == 1) {
      return callDirect(f, Apply.wordAt(p, 0), Apply.refAt(p, 0), entry);
    } else if (cw == 2 && cr == 1) {
      return callDirect(f, Apply.wordAt(p, 0), Apply.wordAt(p, 1), Apply.refAt(p, 0), entry);
    } else if (cw == 1 && cr == 2) {
      return callDirect(f, Apply.wordAt(p, 0), Apply.refAt(p, 0), Apply.refAt(p, 1), entry);
    } else {
      f.leaveDirect();
      return Pap.enterWithVoid(f, p);
    }
  }

  /** Bound-entry saturation for the reference site (one new reference lane). */
  static int directRef(
      Fiber f, Object target, Object arg, Info fun, int cw, int cr, MethodHandle entry)
      throws Throwable {
    Pap p = guardPap(f, target, 0, 3);
    if (p == null
        || p.fun != fun
        || !matchesCounts(p, cw, cr)
        || p.arityLeft != 1) {
      return Apply.applyRef(f, target, arg);
    }
    int tw = cw;
    int tr = cr + 1;
    if (tw != fun.wordArgs || tr != fun.refArgs) {
      return Apply.applyRef(f, target, arg);
    }
    // See Note [B3 Cold-Path Outlining for C2/Graal] in Apply.
    if (!recheckDirectThunk(f, target, p, 0, 3)) {
      return Apply.applyRef(f, target, arg);
    }
    if (!isDirectShape(tw, tr) || !Apply.drainGateOpen(f) || !f.tryEnterDirect()) {
      return Pap.enterWithRef(f, p, arg);
    }
    int st;
    try {
      if (tw == 0 && tr == 1) {
        st = callDirect(f, arg, entry);
      } else {
        st = directRefCaptured(f, p, arg, entry, tw, tr);
      }
    } catch (Throwable t) {
      f.leaveDirect();
      throw t;
    }
    if (st == Abi.BLOCK) {
      return Abi.BLOCK;
    }
    f.leaveDirect();
    return st;
  }

  /**
   * B3 captured arm of {@link #directRef}: every saturated shape that reads
   * captured lanes ({@code (0,2)}, {@code (0,3)}, {@code (1,1)}, {@code
   * (1,2)}, {@code (2,1)}; the caller proves the grant and the scalar
   * shape, and any other image declines to the register path exactly as
   * the inline sequence did). Same dispatch order and lanes; small enough
   * to inline at the single call site.
   */
  private static int directRefCaptured(
      Fiber f, Pap p, Object arg, MethodHandle entry, int tw, int tr)
      throws Throwable {
    if (tw == 0 && tr == 2) {
      return callDirect(f, Apply.refAt(p, 0), arg, entry);
    } else if (tw == 0 && tr == 3) {
      return callDirect(f, Apply.refAt(p, 0), Apply.refAt(p, 1), arg, entry);
    } else if (tw == 1 && tr == 1) {
      return callDirect(f, Apply.wordAt(p, 0), arg, entry);
    } else if (tw == 1 && tr == 2) {
      return callDirect(f, Apply.wordAt(p, 0), Apply.refAt(p, 0), arg, entry);
    } else if (tw == 2 && tr == 1) {
      return callDirect(f, Apply.wordAt(p, 0), Apply.wordAt(p, 1), arg, entry);
    } else {
      f.leaveDirect();
      return Pap.enterWithRef(f, p, arg);
    }
  }

  /** Bound-entry saturation for the word site (one new word lane). */
  static int directWord(
      Fiber f, Object target, long arg, Info fun, int cw, int cr, MethodHandle entry)
      throws Throwable {
    Pap p = guardPap(f, target, 1, 2);
    if (p == null
        || p.fun != fun
        || !matchesCounts(p, cw, cr)
        || p.arityLeft != 1) {
      return Apply.applyWord(f, target, arg);
    }
    int tw = cw + 1;
    int tr = cr;
    if (tw != fun.wordArgs || tr != fun.refArgs) {
      return Apply.applyWord(f, target, arg);
    }
    // See Note [B3 Cold-Path Outlining for C2/Graal] in Apply.
    if (!recheckDirectThunk(f, target, p, 1, 2)) {
      return Apply.applyWord(f, target, arg);
    }
    if (!isDirectShape(tw, tr) || !Apply.drainGateOpen(f) || !f.tryEnterDirect()) {
      return Pap.enterWithWord(f, p, arg);
    }
    int st;
    try {
      if (tr == 0 && tw == 1) {
        st = callDirect(f, arg, entry);
      } else {
        st = directWordCaptured(f, p, arg, entry, tw, tr);
      }
    } catch (Throwable t) {
      f.leaveDirect();
      throw t;
    }
    if (st == Abi.BLOCK) {
      return Abi.BLOCK;
    }
    f.leaveDirect();
    return st;
  }

  /**
   * B3 captured arm of {@link #directWord}: every saturated shape that reads
   * captured lanes ({@code (2,0)}, {@code (3,0)}, {@code (1,1)}, {@code
   * (2,1)}, {@code (1,2)}; the caller proves the grant and the scalar
   * shape, and any other image declines to the register path exactly as
   * the inline sequence did). Same dispatch order and lanes; small enough
   * to inline at the single call site.
   */
  private static int directWordCaptured(
      Fiber f, Pap p, long arg, MethodHandle entry, int tw, int tr)
      throws Throwable {
    if (tr == 0 && tw == 2) {
      return callDirect(f, Apply.wordAt(p, 0), arg, entry);
    } else if (tr == 0 && tw == 3) {
      return callDirect(f, Apply.wordAt(p, 0), Apply.wordAt(p, 1), arg, entry);
    } else if (tw == 1 && tr == 1) {
      return callDirect(f, arg, Apply.refAt(p, 0), entry);
    } else if (tw == 2 && tr == 1) {
      return callDirect(f, Apply.wordAt(p, 0), arg, Apply.refAt(p, 0), entry);
    } else if (tw == 1 && tr == 2) {
      return callDirect(f, arg, Apply.refAt(p, 0), Apply.refAt(p, 1), entry);
    } else {
      f.leaveDirect();
      return Pap.enterWithWord(f, p, arg);
    }
  }

  /** Bound-entry saturation for the RR site (two new reference lanes). */
  static int directRR(
      Fiber f, Object target, Object a0, Object a1, Info fun, int cw, int cr, MethodHandle entry)
      throws Throwable {
    Pap p = guardPap(f, target, 0, 5);
    if (p == null
        || p.fun != fun
        || !matchesCounts(p, cw, cr)
        || p.arityLeft != 2) {
      return Apply.applyRR(f, target, a0, a1);
    }
    int tw = cw;
    int tr = cr + 2;
    if (tw != fun.wordArgs || tr != fun.refArgs) {
      return Apply.applyRR(f, target, a0, a1);
    }
    if (target instanceof Thunk t) {
      if (Apply.resolveIndirectionPap(f, t, 0, 5) != p) {
        return Apply.applyRR(f, target, a0, a1);
      }
    }
    if (!isDirectShape(tw, tr) || !Apply.drainGateOpen(f) || !f.tryEnterDirect()) {
      return enterRRRegisters(f, p, fun, a0, a1);
    }
    int st;
    try {
      if (tw == 0 && tr == 2) {
        st = callDirect(f, a0, a1, entry);
      } else if (tw == 0 && tr == 3) {
        st = callDirect(f, Apply.refAt(p, 0), a0, a1, entry);
      } else if (tw == 1 && tr == 2) {
        st = callDirect(f, Apply.wordAt(p, 0), a0, a1, entry);
      } else {
        f.leaveDirect();
        return enterRRRegisters(f, p, fun, a0, a1);
      }
    } catch (Throwable t) {
      f.leaveDirect();
      throw t;
    }
    if (st == Abi.BLOCK) {
      return Abi.BLOCK;
    }
    f.leaveDirect();
    return st;
  }

  /** Bound-entry saturation for the RW site (one new reference, one new word). */
  static int directRW(
      Fiber f, Object target, Object a0, long a1, Info fun, int cw, int cr, MethodHandle entry)
      throws Throwable {
    Pap p = guardPap(f, target, 1, 4);
    if (p == null
        || p.fun != fun
        || !matchesCounts(p, cw, cr)
        || p.arityLeft != 2) {
      return Apply.applyRW(f, target, a0, a1);
    }
    int tw = cw + 1;
    int tr = cr + 1;
    if (tw != fun.wordArgs || tr != fun.refArgs) {
      return Apply.applyRW(f, target, a0, a1);
    }
    if (target instanceof Thunk t) {
      if (Apply.resolveIndirectionPap(f, t, 1, 4) != p) {
        return Apply.applyRW(f, target, a0, a1);
      }
    }
    if (!isDirectShape(tw, tr) || !Apply.drainGateOpen(f) || !f.tryEnterDirect()) {
      return enterRWRegisters(f, p, fun, a0, a1);
    }
    int st;
    try {
      if (tw == 1 && tr == 1) {
        st = callDirect(f, a1, a0, entry);
      } else if (tw == 2 && tr == 1) {
        st = callDirect(f, Apply.wordAt(p, 0), a1, a0, entry);
      } else if (tw == 1 && tr == 2) {
        st = callDirect(f, a1, Apply.refAt(p, 0), a0, entry);
      } else {
        f.leaveDirect();
        return enterRWRegisters(f, p, fun, a0, a1);
      }
    } catch (Throwable t) {
      f.leaveDirect();
      throw t;
    }
    if (st == Abi.BLOCK) {
      return Abi.BLOCK;
    }
    f.leaveDirect();
    return st;
  }

  /** Bound-entry saturation for the WR site (one new word, one new reference). */
  static int directWR(
      Fiber f, Object target, long a0, Object a1, Info fun, int cw, int cr, MethodHandle entry)
      throws Throwable {
    Pap p = guardPap(f, target, 1, 4);
    if (p == null
        || p.fun != fun
        || !matchesCounts(p, cw, cr)
        || p.arityLeft != 2) {
      return Apply.applyWR(f, target, a0, a1);
    }
    int tw = cw + 1;
    int tr = cr + 1;
    if (tw != fun.wordArgs || tr != fun.refArgs) {
      return Apply.applyWR(f, target, a0, a1);
    }
    if (target instanceof Thunk t) {
      if (Apply.resolveIndirectionPap(f, t, 1, 4) != p) {
        return Apply.applyWR(f, target, a0, a1);
      }
    }
    if (!isDirectShape(tw, tr) || !Apply.drainGateOpen(f) || !f.tryEnterDirect()) {
      return enterWRRegisters(f, p, fun, a0, a1);
    }
    int st;
    try {
      if (tw == 1 && tr == 1) {
        st = callDirect(f, a0, a1, entry);
      } else if (tw == 2 && tr == 1) {
        st = callDirect(f, Apply.wordAt(p, 0), a0, a1, entry);
      } else if (tw == 1 && tr == 2) {
        st = callDirect(f, a0, Apply.refAt(p, 0), a1, entry);
      } else {
        f.leaveDirect();
        return enterWRRegisters(f, p, fun, a0, a1);
      }
    } catch (Throwable t) {
      f.leaveDirect();
      throw t;
    }
    if (st == Abi.BLOCK) {
      return Abi.BLOCK;
    }
    f.leaveDirect();
    return st;
  }

  /** Bound-entry saturation for the RV site (one new reference lane plus void). */
  static int directRV(
      Fiber f, Object target, Object arg, Info fun, int cw, int cr, MethodHandle entry)
      throws Throwable {
    Pap p = guardPap(f, target, 0, 4);
    if (p == null
        || p.fun != fun
        || !matchesCounts(p, cw, cr)
        || p.arityLeft != 2) {
      return Apply.applyRefVoid(f, target, arg);
    }
    int tw = cw;
    int tr = cr + 1;
    if (tw != fun.wordArgs || tr != fun.refArgs) {
      return Apply.applyRefVoid(f, target, arg);
    }
    // See Note [B3 Cold-Path Outlining for C2/Graal] in Apply.
    if (!recheckDirectThunk(f, target, p, 0, 4)) {
      return Apply.applyRefVoid(f, target, arg);
    }
    if (!isDirectShape(tw, tr) || !Apply.drainGateOpen(f) || !f.tryEnterDirect()) {
      return Pap.enterWithRef(f, p, arg);
    }
    int st;
    try {
      if (tw == 0 && tr == 1) {
        st = callDirect(f, arg, entry);
      } else {
        st = directRVCaptured(f, p, arg, entry, tw, tr);
      }
    } catch (Throwable t) {
      f.leaveDirect();
      throw t;
    }
    if (st == Abi.BLOCK) {
      return Abi.BLOCK;
    }
    f.leaveDirect();
    return st;
  }

  /**
   * B3 captured arm of {@link #directRV}: every saturated shape that reads
   * captured lanes ({@code (0,2)}, {@code (0,3)}, {@code (1,1)}, {@code
   * (1,2)}, {@code (2,1)}; the caller proves the grant and the scalar
   * shape, and any other image declines to the register path exactly as
   * the inline sequence did). Same dispatch order and lanes; small enough
   * to inline at the single call site.
   */
  private static int directRVCaptured(
      Fiber f, Pap p, Object arg, MethodHandle entry, int tw, int tr)
      throws Throwable {
    if (tw == 0 && tr == 2) {
      return callDirect(f, Apply.refAt(p, 0), arg, entry);
    } else if (tw == 0 && tr == 3) {
      return callDirect(f, Apply.refAt(p, 0), Apply.refAt(p, 1), arg, entry);
    } else if (tw == 1 && tr == 1) {
      return callDirect(f, Apply.wordAt(p, 0), arg, entry);
    } else if (tw == 1 && tr == 2) {
      return callDirect(f, Apply.wordAt(p, 0), Apply.refAt(p, 0), arg, entry);
    } else if (tw == 2 && tr == 1) {
      return callDirect(f, Apply.wordAt(p, 0), Apply.wordAt(p, 1), arg, entry);
    } else {
      f.leaveDirect();
      return Pap.enterWithRef(f, p, arg);
    }
  }

  /** Bound-entry saturation for the WV site (one new word lane plus void). */
  static int directWV(
      Fiber f, Object target, long arg, Info fun, int cw, int cr, MethodHandle entry)
      throws Throwable {
    Pap p = guardPap(f, target, 1, 3);
    if (p == null
        || p.fun != fun
        || !matchesCounts(p, cw, cr)
        || p.arityLeft != 2) {
      return Apply.applyWordVoid(f, target, arg);
    }
    int tw = cw + 1;
    int tr = cr;
    if (tw != fun.wordArgs || tr != fun.refArgs) {
      return Apply.applyWordVoid(f, target, arg);
    }
    // See Note [B3 Cold-Path Outlining for C2/Graal] in Apply.
    if (!recheckDirectThunk(f, target, p, 1, 3)) {
      return Apply.applyWordVoid(f, target, arg);
    }
    if (!isDirectShape(tw, tr) || !Apply.drainGateOpen(f) || !f.tryEnterDirect()) {
      return Pap.enterWithWord(f, p, arg);
    }
    int st;
    try {
      if (tr == 0 && tw == 1) {
        st = callDirect(f, arg, entry);
      } else {
        st = directWVCaptured(f, p, arg, entry, tw, tr);
      }
    } catch (Throwable t) {
      f.leaveDirect();
      throw t;
    }
    if (st == Abi.BLOCK) {
      return Abi.BLOCK;
    }
    f.leaveDirect();
    return st;
  }

  /**
   * B3 captured arm of {@link #directWV}: every saturated shape that reads
   * captured lanes ({@code (2,0)}, {@code (3,0)}, {@code (1,1)}, {@code
   * (2,1)}, {@code (1,2)}; the caller proves the grant and the scalar
   * shape, and any other image declines to the register path exactly as
   * the inline sequence did). Same dispatch order and lanes; small enough
   * to inline at the single call site.
   */
  private static int directWVCaptured(
      Fiber f, Pap p, long arg, MethodHandle entry, int tw, int tr)
      throws Throwable {
    if (tr == 0 && tw == 2) {
      return callDirect(f, Apply.wordAt(p, 0), arg, entry);
    } else if (tr == 0 && tw == 3) {
      return callDirect(f, Apply.wordAt(p, 0), Apply.wordAt(p, 1), arg, entry);
    } else if (tw == 1 && tr == 1) {
      return callDirect(f, arg, Apply.refAt(p, 0), entry);
    } else if (tw == 2 && tr == 1) {
      return callDirect(f, Apply.wordAt(p, 0), arg, Apply.refAt(p, 0), entry);
    } else if (tw == 1 && tr == 2) {
      return callDirect(f, arg, Apply.refAt(p, 0), Apply.refAt(p, 1), entry);
    } else {
      f.leaveDirect();
      return Pap.enterWithWord(f, p, arg);
    }
  }

  /** Bound-entry saturation for the WW site (two new word lanes). */
  static int directWW(
      Fiber f, Object target, long a0, long a1, Info fun, int cw, int cr, MethodHandle entry)
      throws Throwable {
    Pap p = guardPap(f, target, 2, 3);
    if (p == null
        || p.fun != fun
        || !matchesCounts(p, cw, cr)
        || p.arityLeft != 2) {
      return Apply.applyWW(f, target, a0, a1);
    }
    int tw = cw + 2;
    int tr = cr;
    if (tw != fun.wordArgs || tr != fun.refArgs) {
      return Apply.applyWW(f, target, a0, a1);
    }
    if (target instanceof Thunk t) {
      if (Apply.resolveIndirectionPap(f, t, 2, 3) != p) {
        return Apply.applyWW(f, target, a0, a1);
      }
    }
    if (!isDirectShape(tw, tr) || !Apply.drainGateOpen(f) || !f.tryEnterDirect()) {
      return enterWWRegisters(f, p, fun, a0, a1);
    }
    int st;
    try {
      if (tr == 0 && tw == 2) {
        st = callDirect(f, a0, a1, entry);
      } else if (tr == 0 && tw == 3) {
        st = callDirect(f, Apply.wordAt(p, 0), a0, a1, entry);
      } else if (tw == 2 && tr == 1) {
        st = callDirect(f, a0, a1, Apply.refAt(p, 0), entry);
      } else {
        f.leaveDirect();
        return enterWWRegisters(f, p, fun, a0, a1);
      }
    } catch (Throwable t) {
      f.leaveDirect();
      throw t;
    }
    if (st == Abi.BLOCK) {
      return Abi.BLOCK;
    }
    f.leaveDirect();
    return st;
  }

  // --------------------------------------- Wave 33D unevaluated-thunk targets
  //
  // When every call allocates a FRESH unevaluated updating Thunk (never the
  // same Pap twice), the Pap PIC can never hit and the site spins on
  // fallback forever. The specialization below caches the thunk's own Info:
  // the guard proves the target is still that unevaluated shape, the target
  // forces it once (or reuses the settled value) and enters the settled
  // Pap's bound direct entry, exactly like the sibling direct* methods
  // (same BLOCK/grant discipline, same register clearing and fuel).
  //
  // The guard's Info comparison is exact: a thunk that already settled to
  // a Pap misses here (the guardPap-based Pap guards serve it) and an
  // evaluated thunk takes the normal path, so memoization and
  // single-evaluation stay with the thunk protocol, never the PIC.

  /**
   * Resolve the bound block handle for a compiled thunk body: the public
   * final {@code b<label>(Fiber)} method Codegen emits for THUNK blocks.
   * Returns null for hand-written RTS Code subclasses (synthetic tests have
   * no such method), which keeps those paths on the exact legacy fallback.
   */
  private static MethodHandle resolveThunkBlockHandle(Info thunkInfo) {
    if (thunkInfo == null || thunkInfo.kind != Abi.THUNK || thunkInfo.code == null) {
      return null;
    }
    try {
      return MethodHandles.publicLookup()
          .findVirtual(thunkInfo.code.getClass(), "b" + thunkInfo.label,
              MethodType.methodType(int.class, Fiber.class))
          .bindTo(thunkInfo.code);
    } catch (NoSuchMethodException | IllegalAccessException ex) {
      return null;
    }
  }

  /**
   * The bound {@code $direct} entry for a saturated lane image, or null
   * when the callee exposes no exact-typed entry (same eligibility the
   * sibling {@code direct*} guard targets use: identity plus the exact
   * {@code (Fiber, lanes...)int} type).
   */
  private static MethodHandle adaptedDirectEntry(Info fun, int words, int refs) {
    if (fun == null) {
      return null;
    }
    MethodHandle e = fun.directEntry();
    if (e != null && e.type().equals(expectedEntryType(words, refs))) {
      return e;
    }
    return null;
  }

  static boolean testThunkRef(Fiber f, Object target, Object arg, Info thunkInfo) {
    return target instanceof Thunk t && t.info == thunkInfo;
  }

  static boolean testThunkWord(Fiber f, Object target, long arg, Info thunkInfo) {
    return target instanceof Thunk t && t.info == thunkInfo;
  }

  static boolean testThunkVoid(Fiber f, Object target, Info thunkInfo) {
    return target instanceof Thunk t && t.info == thunkInfo;
  }

  /**
   * Bound-entry saturation for the reference site over an unevaluated thunk
   * target. The guard proved the exact thunk Info; a settled value reuses
   * the sibling {@code directRef} path (fresh grant), otherwise the body
   * runs under this grant with the surplus argument and the UPDATE frame
   * already pushed (INV-STACK-002/003) and the settled Pap's direct entry
   * invoked with the exact 6-shape dispatch of {@link #directRef}.
   */
  static int directThunkRef(Fiber f, Object target, Object arg, Info thunkInfo,
      MethodHandle thunkMh, Info fun, int cw, int cr, MethodHandle funMh) throws Throwable {
    Thunk t = (Thunk) target;
    if (CausalJfrTelemetry.isEnabledFast() || !Apply.drainGateOpen(f) || f.fuel <= 3
        || !f.reserve(0, 5) || !f.tryEnterDirect()) {
      return Apply.apply1R(f, target, arg);
    }
    Object settled = t.unwrapWhnfOrNull();
    if (settled != null) {
      f.leaveDirect();
      if (settled instanceof Pap p && p.fun == fun && matchesCounts(p, cw, cr)
          && p.arityLeft == 1) {
        return directRef(f, p, arg, fun, cw, cr, funMh);
      }
      return Apply.apply1R(f, target, arg);
    }
    // See Note [B3 Cold-Path Outlining for C2/Graal] in Apply.
    return forceDirectThunkRef(f, t, arg, thunkMh, fun, cw, cr, funMh);
  }

  /**
   * B3 cold force arm of {@link #directThunkRef}: claims and evaluates the
   * unevaluated thunk (update frame, bounded {@code runMhBoundedContinue},
   * publish), then saturates the value through the same lane dispatch the
   * inline sequence used, or falls back to {@link Apply#apply1R}. Runs only
   * when the target is genuinely unevaluated, so C2 keeps it out of the
   * settled guard-hit line; order, fuel, update-frame protocol, and
   * BLOCK/leaveDirect discipline are unchanged.
   */
  private static int forceDirectThunkRef(Fiber f, Thunk t, Object arg, MethodHandle thunkMh,
      Info fun, int cw, int cr, MethodHandle funMh) throws Throwable {
    if (t instanceof Thunk.SingleEntry || t instanceof Thunk.Selector) {
      f.leaveDirect();
      return Apply.apply1R(f, t, arg);
    }
    f.pushR(arg);
    f.pushContinuation(ApplyFrame.ref());
    if (!t.tryClaimUnevaluated(f)) {
      f.leaveDirect();
      f.r[0] = t;
      return Abi.ENTER;
    }
    f.pushR(t);
    f.pushInfo(ThunkUpdate.frame());
    int updateDepth = f.stackDepthRefs();
    t.loadEnv(f);
    --f.fuel;
    int st;
    try {
      st = Thunk.runMhBoundedContinue(f, thunkMh, updateDepth);
    } catch (Throwable ex) {
      f.leaveDirect();
      throw ex;
    }
    if (st == Abi.BLOCK) {
      return Abi.BLOCK;
    }
    if (st != Abi.RETURN || f.stackDepthRefs() != updateDepth || f.topInfo() != ThunkUpdate.frame()) {
      f.leaveDirect();
      return st;
    }
    if (f.r[0] instanceof Thunk) {
      f.leaveDirect();
      return Abi.ENTER;
    }
    Object popped = f.popThunkUpdatee();
    f.dropTopSpecialIf(ThunkUpdate.frame());
    if (popped != t) {
      f.leaveDirect();
      return f.fault("directThunkRef popped foreign update");
    }
    Object val = f.r[0];
    t.publish(val);
    f.r[0] = val;
    if (val instanceof Pap p && p.fun == fun && matchesCounts(p, cw, cr)
        && p.arityLeft == 1 && Apply.drainGateOpen(f) && f.fuel > 1) {
      f.popR();
      f.popR();
      int tw = cw;
      int tr = cr + 1;
      int st2;
      try {
        if (tw == 0 && tr == 1) {
          st2 = callDirect(f, arg, funMh);
        } else if (tw == 0 && tr == 2) {
          st2 = callDirect(f, Apply.refAt(p, 0), arg, funMh);
        } else if (tw == 0 && tr == 3) {
          st2 = callDirect(f, Apply.refAt(p, 0), Apply.refAt(p, 1), arg, funMh);
        } else if (tw == 1 && tr == 1) {
          st2 = callDirect(f, Apply.wordAt(p, 0), arg, funMh);
        } else if (tw == 1 && tr == 2) {
          st2 = callDirect(f, Apply.wordAt(p, 0), Apply.refAt(p, 0), arg, funMh);
        } else if (tw == 2 && tr == 1) {
          st2 = callDirect(f, Apply.wordAt(p, 0), Apply.wordAt(p, 1), arg, funMh);
        } else {
          f.leaveDirect();
          return Pap.enterWithRef(f, p, arg);
        }
      } catch (Throwable th) {
        f.leaveDirect();
        throw th;
      }
      if (st2 != Abi.BLOCK) {
        f.leaveDirect();
      }
      return st2;
    }
    f.popR();
    Object a = f.popR();
    f.leaveDirect();
    return Apply.apply1R(f, val, a);
  }

  /**
   * Bound-entry saturation for the word site over an unevaluated thunk
   * target (word-lane mirror of {@link #directThunkRef}, with the {@link
   * #directWord} 6-shape dispatch and word-slot stack geometry).
   */
  static int directThunkWord(Fiber f, Object target, long arg, Info thunkInfo,
      MethodHandle thunkMh, Info fun, int cw, int cr, MethodHandle funMh) throws Throwable {
    Thunk t = (Thunk) target;
    if (CausalJfrTelemetry.isEnabledFast() || !Apply.drainGateOpen(f) || f.fuel <= 3
        || !f.reserve(1, 4) || !f.tryEnterDirect()) {
      return Apply.apply1W(f, target, arg);
    }
    Object settled = t.unwrapWhnfOrNull();
    if (settled != null) {
      f.leaveDirect();
      if (settled instanceof Pap p && p.fun == fun && matchesCounts(p, cw, cr)
          && p.arityLeft == 1) {
        return directWord(f, p, arg, fun, cw, cr, funMh);
      }
      return Apply.apply1W(f, target, arg);
    }
    // See Note [B3 Cold-Path Outlining for C2/Graal] in Apply.
    return forceDirectThunkWord(f, t, arg, thunkMh, fun, cw, cr, funMh);
  }

  /**
   * B3 cold force arm of {@link #directThunkWord}: claims and evaluates the
   * unevaluated thunk (update frame, bounded {@code runMhBoundedContinue},
   * publish), then saturates the value through the same lane dispatch the
   * inline sequence used, or falls back to {@link Apply#apply1W}. Runs only
   * when the target is genuinely unevaluated, so C2 keeps it out of the
   * settled guard-hit line; order, fuel, update-frame protocol, and
   * BLOCK/leaveDirect discipline are unchanged.
   */
  private static int forceDirectThunkWord(Fiber f, Thunk t, long arg, MethodHandle thunkMh,
      Info fun, int cw, int cr, MethodHandle funMh) throws Throwable {
    if (t instanceof Thunk.SingleEntry || t instanceof Thunk.Selector) {
      f.leaveDirect();
      return Apply.apply1W(f, t, arg);
    }
    f.pushW(arg);
    f.pushContinuation(ApplyFrame.word());
    if (!t.tryClaimUnevaluated(f)) {
      f.leaveDirect();
      f.r[0] = t;
      return Abi.ENTER;
    }
    f.pushR(t);
    f.pushInfo(ThunkUpdate.frame());
    int updateDepth = f.stackDepthRefs();
    t.loadEnv(f);
    --f.fuel;
    int st;
    try {
      st = Thunk.runMhBoundedContinue(f, thunkMh, updateDepth);
    } catch (Throwable ex) {
      f.leaveDirect();
      throw ex;
    }
    if (st == Abi.BLOCK) {
      return Abi.BLOCK;
    }
    if (st != Abi.RETURN || f.stackDepthRefs() != updateDepth || f.topInfo() != ThunkUpdate.frame()) {
      f.leaveDirect();
      return st;
    }
    if (f.r[0] instanceof Thunk) {
      f.leaveDirect();
      return Abi.ENTER;
    }
    Object popped = f.popThunkUpdatee();
    f.dropTopSpecialIf(ThunkUpdate.frame());
    if (popped != t) {
      f.leaveDirect();
      return f.fault("directThunkWord popped foreign update");
    }
    Object val = f.r[0];
    t.publish(val);
    f.r[0] = val;
    if (val instanceof Pap p && p.fun == fun && matchesCounts(p, cw, cr)
        && p.arityLeft == 1 && Apply.drainGateOpen(f) && f.fuel > 1) {
      f.popR();
      f.popW();
      int tw = cw + 1;
      int tr = cr;
      int st2;
      try {
        if (tr == 0 && tw == 1) {
          st2 = callDirect(f, arg, funMh);
        } else if (tr == 0 && tw == 2) {
          st2 = callDirect(f, Apply.wordAt(p, 0), arg, funMh);
        } else if (tr == 0 && tw == 3) {
          st2 = callDirect(f, Apply.wordAt(p, 0), Apply.wordAt(p, 1), arg, funMh);
        } else if (tw == 1 && tr == 1) {
          st2 = callDirect(f, arg, Apply.refAt(p, 0), funMh);
        } else if (tw == 2 && tr == 1) {
          st2 = callDirect(f, Apply.wordAt(p, 0), arg, Apply.refAt(p, 0), funMh);
        } else if (tw == 1 && tr == 2) {
          st2 = callDirect(f, arg, Apply.refAt(p, 0), Apply.refAt(p, 1), funMh);
        } else {
          f.leaveDirect();
          return Pap.enterWithWord(f, p, arg);
        }
      } catch (Throwable th) {
        f.leaveDirect();
        throw th;
      }
      if (st2 != Abi.BLOCK) {
        f.leaveDirect();
      }
      return st2;
    }
    f.popR();
    long a = f.popW();
    f.leaveDirect();
    return Apply.apply1W(f, val, a);
  }

  /**
   * Bound-entry saturation for the void site over an unevaluated thunk
   * target (marker-frame mirror of {@link #directThunkRef}, with the {@link
   * #directVoid} dispatch and no argument slot).
   */
  static int directThunkVoid(Fiber f, Object target, Info thunkInfo,
      MethodHandle thunkMh, Info fun, int cw, int cr, MethodHandle funMh) throws Throwable {
    Thunk t = (Thunk) target;
    if (CausalJfrTelemetry.isEnabledFast() || !Apply.drainGateOpen(f) || f.fuel <= 3
        || !f.reserve(0, 4) || !f.tryEnterDirect()) {
      return Apply.applyVoid(f, target);
    }
    Object settled = t.unwrapWhnfOrNull();
    if (settled != null) {
      f.leaveDirect();
      if (settled instanceof Pap p && p.fun == fun && matchesCounts(p, cw, cr)
          && p.arityLeft == 1) {
        return directVoid(f, p, fun, cw, cr, funMh);
      }
      return Apply.applyVoid(f, target);
    }
    // See Note [B3 Cold-Path Outlining for C2/Graal] in Apply.
    return forceDirectThunkVoid(f, t, thunkMh, fun, cw, cr, funMh);
  }

  /**
   * B3 cold force arm of {@link #directThunkVoid}: claims and evaluates the
   * unevaluated thunk (update frame, bounded {@code runMhBoundedContinue},
   * publish), then saturates the value through the same lane dispatch the
   * inline sequence used, or falls back to {@link Apply#applyVoid}. Runs only
   * when the target is genuinely unevaluated, so C2 keeps it out of the
   * settled guard-hit line; order, fuel, update-frame protocol, and
   * BLOCK/leaveDirect discipline are unchanged.
   */
  private static int forceDirectThunkVoid(Fiber f, Thunk t, MethodHandle thunkMh,
      Info fun, int cw, int cr, MethodHandle funMh) throws Throwable {
    if (t instanceof Thunk.SingleEntry || t instanceof Thunk.Selector) {
      f.leaveDirect();
      return Apply.applyVoid(f, t);
    }
    f.pushContinuation(ApplyFrame.voidFrame());
    if (!t.tryClaimUnevaluated(f)) {
      f.leaveDirect();
      f.r[0] = t;
      return Abi.ENTER;
    }
    f.pushR(t);
    f.pushInfo(ThunkUpdate.frame());
    int updateDepth = f.stackDepthRefs();
    t.loadEnv(f);
    --f.fuel;
    int st;
    try {
      st = Thunk.runMhBoundedContinue(f, thunkMh, updateDepth);
    } catch (Throwable ex) {
      f.leaveDirect();
      throw ex;
    }
    if (st == Abi.BLOCK) {
      return Abi.BLOCK;
    }
    if (st != Abi.RETURN || f.stackDepthRefs() != updateDepth || f.topInfo() != ThunkUpdate.frame()) {
      f.leaveDirect();
      return st;
    }
    if (f.r[0] instanceof Thunk) {
      f.leaveDirect();
      return Abi.ENTER;
    }
    Object popped = f.popThunkUpdatee();
    f.dropTopSpecialIf(ThunkUpdate.frame());
    if (popped != t) {
      f.leaveDirect();
      return f.fault("directThunkVoid popped foreign update");
    }
    Object val = f.r[0];
    t.publish(val);
    f.r[0] = val;
    if (val instanceof Pap p && p.fun == fun && matchesCounts(p, cw, cr)
        && p.arityLeft == 1 && Apply.drainGateOpen(f) && f.fuel > 1) {
      f.popR();
      int st2;
      try {
        if (cw == 0 && cr == 0) {
          st2 = callDirect(f, funMh);
        } else if (cr == 0 && cw >= 1 && cw <= 3) {
          if (cw == 1) {
            st2 = callDirect(f, Apply.wordAt(p, 0), funMh);
          } else if (cw == 2) {
            st2 = callDirect(f, Apply.wordAt(p, 0), Apply.wordAt(p, 1), funMh);
          } else {
            st2 = callDirect(f, Apply.wordAt(p, 0), Apply.wordAt(p, 1), Apply.wordAt(p, 2), funMh);
          }
        } else if (cw == 0 && cr >= 1 && cr <= 3) {
          if (cr == 1) {
            st2 = callDirect(f, Apply.refAt(p, 0), funMh);
          } else if (cr == 2) {
            st2 = callDirect(f, Apply.refAt(p, 0), Apply.refAt(p, 1), funMh);
          } else {
            st2 = callDirect(f, Apply.refAt(p, 0), Apply.refAt(p, 1), Apply.refAt(p, 2), funMh);
          }
        } else if (cw == 1 && cr == 1) {
          st2 = callDirect(f, Apply.wordAt(p, 0), Apply.refAt(p, 0), funMh);
        } else if (cw == 2 && cr == 1) {
          st2 = callDirect(f, Apply.wordAt(p, 0), Apply.wordAt(p, 1), Apply.refAt(p, 0), funMh);
        } else if (cw == 1 && cr == 2) {
          st2 = callDirect(f, Apply.wordAt(p, 0), Apply.refAt(p, 0), Apply.refAt(p, 1), funMh);
        } else {
          f.leaveDirect();
          return Pap.enterWithVoid(f, p);
        }
      } catch (Throwable th) {
        f.leaveDirect();
        throw th;
      }
      if (st2 != Abi.BLOCK) {
        f.leaveDirect();
      }
      return st2;
    }
    f.popR();
    f.leaveDirect();
    return Apply.applyVoid(f, val);
  }

  /**
   * Link one unevaluated-thunk specialization onto the site (RefPic,
   * WordPic, or VoidPic only; the other sites never call this). The new
   * guard rides outermost in {@link #rebuildChain}, alongside the Pap
   * entries. No-op when a specialization is already linked or the site went
   * megamorphic. Lookup failures keep the fallback chain with identical
   * semantics. Must hold the site monitor (callers synchronize on the
   * site); re-checks the link state under it.
   */
  private static void installThunkEntry(Pic st, ThunkEntry te, String fastName,
      MethodType fastType, String directName, MethodType directType) {
    synchronized (st) {
      if (st.thunkEntry != null || st.megamorphic) {
        return;
      }
      try {
        MethodHandles.Lookup lookup = MethodHandles.lookup();
        MethodHandle fast = lookup.findStatic(ApplyBootstrap.class, fastName, fastType);
        MethodHandle direct = lookup.findStatic(ApplyBootstrap.class, directName, directType);
        st.thunkEntry = te;
        st.site.setTarget(rebuildChain(st, fastName, fast, fastType.parameterCount() - 1, direct,
            directType));
        noteRetarget();
      } catch (ReflectiveOperationException ex) {
        // Keep the fallback chain: identical semantics without the specialization.
      }
    }
  }

  private static void noteThunkRef(RefPic st, Thunk unforced) {
    Object settled = unforced.unwrapWhnfOrNull();
    if (!(settled instanceof Pap p) || p.fun == null || p.arityLeft != 1
        || Apply.wordCountOf(p) != p.fun.wordArgs || Apply.refCountOf(p) + 1 != p.fun.refArgs
        || !isDirectShape(p.fun.wordArgs, p.fun.refArgs)) {
      return;
    }
    MethodHandle thunkMh = resolveThunkBlockHandle(unforced.info);
    if (thunkMh == null) {
      return;
    }
    MethodHandle funMh = adaptedDirectEntry(p.fun, p.fun.wordArgs, p.fun.refArgs);
    if (funMh == null) {
      return;
    }
    int cw = Apply.wordCountOf(p);
    int cr = Apply.refCountOf(p);
    try {
      MethodHandles.Lookup lookup = MethodHandles.lookup();
      MethodHandle test =
          lookup.findStatic(ApplyBootstrap.class, "testThunkRef", MT_THUNK_TEST_REF);
      test = MethodHandles.insertArguments(test, 3, unforced.info);
      MethodHandle tgt =
          lookup.findStatic(ApplyBootstrap.class, "directThunkRef", MT_THUNK_TARGET_REF);
      tgt = MethodHandles.insertArguments(tgt, 3, unforced.info, thunkMh, p.fun, cw, cr, funMh);
      installThunkEntry(st, new ThunkEntry(unforced.info, test, tgt), "fastRef",
          MT_FALLBACK_REF_FAST, "directRef", MT_FALLBACK_REF_DIRECT);
    } catch (ReflectiveOperationException ex) {
      // Keep the fallback chain: identical semantics without the specialization.
    }
  }

  private static void noteThunkWord(WordPic st, Thunk unforced) {
    Object settled = unforced.unwrapWhnfOrNull();
    if (!(settled instanceof Pap p) || p.fun == null || p.arityLeft != 1
        || Apply.wordCountOf(p) + 1 != p.fun.wordArgs || Apply.refCountOf(p) != p.fun.refArgs
        || !isDirectShape(p.fun.wordArgs, p.fun.refArgs)) {
      return;
    }
    MethodHandle thunkMh = resolveThunkBlockHandle(unforced.info);
    if (thunkMh == null) {
      return;
    }
    MethodHandle funMh = adaptedDirectEntry(p.fun, p.fun.wordArgs, p.fun.refArgs);
    if (funMh == null) {
      return;
    }
    int cw = Apply.wordCountOf(p);
    int cr = Apply.refCountOf(p);
    try {
      MethodHandles.Lookup lookup = MethodHandles.lookup();
      MethodHandle test =
          lookup.findStatic(ApplyBootstrap.class, "testThunkWord", MT_THUNK_TEST_WORD);
      test = MethodHandles.insertArguments(test, 3, unforced.info);
      MethodHandle tgt =
          lookup.findStatic(ApplyBootstrap.class, "directThunkWord", MT_THUNK_TARGET_WORD);
      tgt = MethodHandles.insertArguments(tgt, 3, unforced.info, thunkMh, p.fun, cw, cr, funMh);
      installThunkEntry(st, new ThunkEntry(unforced.info, test, tgt), "fastWord",
          MT_FALLBACK_WORD_FAST, "directWord", MT_FALLBACK_WORD_DIRECT);
    } catch (ReflectiveOperationException ex) {
      // Keep the fallback chain: identical semantics without the specialization.
    }
  }

  private static void noteThunkVoid(VoidPic st, Thunk unforced) {
    Object settled = unforced.unwrapWhnfOrNull();
    if (!(settled instanceof Pap p) || p.fun == null || p.arityLeft != 1
        || Apply.wordCountOf(p) != p.fun.wordArgs || Apply.refCountOf(p) != p.fun.refArgs
        || !isDirectShape(p.fun.wordArgs, p.fun.refArgs)) {
      return;
    }
    MethodHandle thunkMh = resolveThunkBlockHandle(unforced.info);
    if (thunkMh == null) {
      return;
    }
    MethodHandle funMh = adaptedDirectEntry(p.fun, p.fun.wordArgs, p.fun.refArgs);
    if (funMh == null) {
      return;
    }
    int cw = Apply.wordCountOf(p);
    int cr = Apply.refCountOf(p);
    try {
      MethodHandles.Lookup lookup = MethodHandles.lookup();
      MethodHandle test =
          lookup.findStatic(ApplyBootstrap.class, "testThunkVoid", MT_THUNK_TEST_VOID);
      test = MethodHandles.insertArguments(test, 2, unforced.info);
      MethodHandle tgt =
          lookup.findStatic(ApplyBootstrap.class, "directThunkVoid", MT_THUNK_TARGET_VOID);
      tgt = MethodHandles.insertArguments(tgt, 2, unforced.info, thunkMh, p.fun, cw, cr, funMh);
      installThunkEntry(st, new ThunkEntry(unforced.info, test, tgt), "fastVoid",
          MT_FALLBACK_VOID_FAST, "directVoid", MT_FALLBACK_VOID_DIRECT);
    } catch (ReflectiveOperationException ex) {
      // Keep the fallback chain: identical semantics without the specialization.
    }
  }

  // --------------------------------------- Wave 33B exact-class direct targets
  //
  // One tiny specialization per (site, flat Pap subclass): the exact-class
  // guard ({@link #testExactPap}) already proved {@code target.getClass() ==
  // Pap.<Sub>.class} plus {@code fun}/{@code arityLeft}, so the cast below
  // cannot fail and {@code (cw, cr)} is pinned by the class (no
  // {@code tableswitch}, no {@code guardPap} re-check, no lane re-checks).
  // The {@code $direct} ABI is words-first: every invocation below passes
  // captured words, then the new word lane (word sites only), then captured
  // refs, then the new ref lane (ref sites only) — mirroring the sibling
  // {@code direct*} methods exactly. Fallbacks mirror the sibling {@code
  // direct*} register path ({@code Pap.enterWith*} with identical clearing
  // and fuel discipline); {@code Abi.BLOCK} preserves post-park isolation by
  // never touching the fiber after a park. The trailing {@code entry}
  // handle is bound per entry in {@link #specializedDirectTarget}. Every
  // helper stays well under ~65 bytes of bytecode.

  static int directVoidC0(Fiber f, Object target, MethodHandle entry) throws Throwable {
    Pap.C0 p = (Pap.C0) target;
    if (!Apply.drainGateOpen(f) || !f.tryEnterDirect()) {
      return Pap.enterWithVoid(f, p);
    }
    int st;
    try {
      st = (int) entry.invokeExact(f);
    } catch (Throwable t) {
      f.leaveDirect();
      throw t;
    }
    if (st != Abi.BLOCK) {
      f.leaveDirect();
    }
    return st;
  }

  static int directVoidW1(Fiber f, Object target, MethodHandle entry) throws Throwable {
    Pap.W1 p = (Pap.W1) target;
    if (!Apply.drainGateOpen(f) || !f.tryEnterDirect()) {
      return Pap.enterWithVoid(f, p);
    }
    int st;
    try {
      st = (int) entry.invokeExact(f, p.w0);
    } catch (Throwable t) {
      f.leaveDirect();
      throw t;
    }
    if (st != Abi.BLOCK) {
      f.leaveDirect();
    }
    return st;
  }

  static int directVoidW2(Fiber f, Object target, MethodHandle entry) throws Throwable {
    Pap.W2 p = (Pap.W2) target;
    if (!Apply.drainGateOpen(f) || !f.tryEnterDirect()) {
      return Pap.enterWithVoid(f, p);
    }
    int st;
    try {
      st = (int) entry.invokeExact(f, p.w0, p.w1);
    } catch (Throwable t) {
      f.leaveDirect();
      throw t;
    }
    if (st != Abi.BLOCK) {
      f.leaveDirect();
    }
    return st;
  }

  static int directVoidR1(Fiber f, Object target, MethodHandle entry) throws Throwable {
    Pap.R1 p = (Pap.R1) target;
    if (!Apply.drainGateOpen(f) || !f.tryEnterDirect()) {
      return Pap.enterWithVoid(f, p);
    }
    int st;
    try {
      st = (int) entry.invokeExact(f, p.r0);
    } catch (Throwable t) {
      f.leaveDirect();
      throw t;
    }
    if (st != Abi.BLOCK) {
      f.leaveDirect();
    }
    return st;
  }

  static int directVoidR2(Fiber f, Object target, MethodHandle entry) throws Throwable {
    Pap.R2 p = (Pap.R2) target;
    if (!Apply.drainGateOpen(f) || !f.tryEnterDirect()) {
      return Pap.enterWithVoid(f, p);
    }
    int st;
    try {
      st = (int) entry.invokeExact(f, p.r0, p.r1);
    } catch (Throwable t) {
      f.leaveDirect();
      throw t;
    }
    if (st != Abi.BLOCK) {
      f.leaveDirect();
    }
    return st;
  }

  static int directVoidW1R1(Fiber f, Object target, MethodHandle entry) throws Throwable {
    Pap.W1R1 p = (Pap.W1R1) target;
    if (!Apply.drainGateOpen(f) || !f.tryEnterDirect()) {
      return Pap.enterWithVoid(f, p);
    }
    int st;
    try {
      st = (int) entry.invokeExact(f, p.w0, p.r0);
    } catch (Throwable t) {
      f.leaveDirect();
      throw t;
    }
    if (st != Abi.BLOCK) {
      f.leaveDirect();
    }
    return st;
  }

  static int directVoidW2R1(Fiber f, Object target, MethodHandle entry) throws Throwable {
    Pap.W2R1 p = (Pap.W2R1) target;
    if (!Apply.drainGateOpen(f) || !f.tryEnterDirect()) {
      return Pap.enterWithVoid(f, p);
    }
    int st;
    try {
      st = (int) entry.invokeExact(f, p.w0, p.w1, p.r0);
    } catch (Throwable t) {
      f.leaveDirect();
      throw t;
    }
    if (st != Abi.BLOCK) {
      f.leaveDirect();
    }
    return st;
  }

  static int directVoidW1R2(Fiber f, Object target, MethodHandle entry) throws Throwable {
    Pap.W1R2 p = (Pap.W1R2) target;
    if (!Apply.drainGateOpen(f) || !f.tryEnterDirect()) {
      return Pap.enterWithVoid(f, p);
    }
    int st;
    try {
      st = (int) entry.invokeExact(f, p.w0, p.r0, p.r1);
    } catch (Throwable t) {
      f.leaveDirect();
      throw t;
    }
    if (st != Abi.BLOCK) {
      f.leaveDirect();
    }
    return st;
  }

  static int directRefC0(Fiber f, Object target, Object arg, MethodHandle entry)
      throws Throwable {
    Pap.C0 p = (Pap.C0) target;
    if (!Apply.drainGateOpen(f) || !f.tryEnterDirect()) {
      return Pap.enterWithRef(f, p, arg);
    }
    int st;
    try {
      st = (int) entry.invokeExact(f, arg);
    } catch (Throwable t) {
      f.leaveDirect();
      throw t;
    }
    if (st != Abi.BLOCK) {
      f.leaveDirect();
    }
    return st;
  }

  static int directRefW1(Fiber f, Object target, Object arg, MethodHandle entry)
      throws Throwable {
    Pap.W1 p = (Pap.W1) target;
    if (!Apply.drainGateOpen(f) || !f.tryEnterDirect()) {
      return Pap.enterWithRef(f, p, arg);
    }
    int st;
    try {
      st = (int) entry.invokeExact(f, p.w0, arg);
    } catch (Throwable t) {
      f.leaveDirect();
      throw t;
    }
    if (st != Abi.BLOCK) {
      f.leaveDirect();
    }
    return st;
  }

  static int directRefW2(Fiber f, Object target, Object arg, MethodHandle entry)
      throws Throwable {
    Pap.W2 p = (Pap.W2) target;
    if (!Apply.drainGateOpen(f) || !f.tryEnterDirect()) {
      return Pap.enterWithRef(f, p, arg);
    }
    int st;
    try {
      st = (int) entry.invokeExact(f, p.w0, p.w1, arg);
    } catch (Throwable t) {
      f.leaveDirect();
      throw t;
    }
    if (st != Abi.BLOCK) {
      f.leaveDirect();
    }
    return st;
  }

  static int directRefR1(Fiber f, Object target, Object arg, MethodHandle entry)
      throws Throwable {
    Pap.R1 p = (Pap.R1) target;
    if (!Apply.drainGateOpen(f) || !f.tryEnterDirect()) {
      return Pap.enterWithRef(f, p, arg);
    }
    int st;
    try {
      st = (int) entry.invokeExact(f, p.r0, arg);
    } catch (Throwable t) {
      f.leaveDirect();
      throw t;
    }
    if (st != Abi.BLOCK) {
      f.leaveDirect();
    }
    return st;
  }

  static int directRefR2(Fiber f, Object target, Object arg, MethodHandle entry)
      throws Throwable {
    Pap.R2 p = (Pap.R2) target;
    if (!Apply.drainGateOpen(f) || !f.tryEnterDirect()) {
      return Pap.enterWithRef(f, p, arg);
    }
    int st;
    try {
      st = (int) entry.invokeExact(f, p.r0, p.r1, arg);
    } catch (Throwable t) {
      f.leaveDirect();
      throw t;
    }
    if (st != Abi.BLOCK) {
      f.leaveDirect();
    }
    return st;
  }

  static int directRefW1R1(Fiber f, Object target, Object arg, MethodHandle entry)
      throws Throwable {
    Pap.W1R1 p = (Pap.W1R1) target;
    if (!Apply.drainGateOpen(f) || !f.tryEnterDirect()) {
      return Pap.enterWithRef(f, p, arg);
    }
    int st;
    try {
      st = (int) entry.invokeExact(f, p.w0, p.r0, arg);
    } catch (Throwable t) {
      f.leaveDirect();
      throw t;
    }
    if (st != Abi.BLOCK) {
      f.leaveDirect();
    }
    return st;
  }

  static int directWordC0(Fiber f, Object target, long arg, MethodHandle entry)
      throws Throwable {
    Pap.C0 p = (Pap.C0) target;
    if (!Apply.drainGateOpen(f) || !f.tryEnterDirect()) {
      return Pap.enterWithWord(f, p, arg);
    }
    int st;
    try {
      st = (int) entry.invokeExact(f, arg);
    } catch (Throwable t) {
      f.leaveDirect();
      throw t;
    }
    if (st != Abi.BLOCK) {
      f.leaveDirect();
    }
    return st;
  }

  static int directWordW1(Fiber f, Object target, long arg, MethodHandle entry)
      throws Throwable {
    Pap.W1 p = (Pap.W1) target;
    if (!Apply.drainGateOpen(f) || !f.tryEnterDirect()) {
      return Pap.enterWithWord(f, p, arg);
    }
    int st;
    try {
      st = (int) entry.invokeExact(f, p.w0, arg);
    } catch (Throwable t) {
      f.leaveDirect();
      throw t;
    }
    if (st != Abi.BLOCK) {
      f.leaveDirect();
    }
    return st;
  }

  static int directWordW2(Fiber f, Object target, long arg, MethodHandle entry)
      throws Throwable {
    Pap.W2 p = (Pap.W2) target;
    if (!Apply.drainGateOpen(f) || !f.tryEnterDirect()) {
      return Pap.enterWithWord(f, p, arg);
    }
    int st;
    try {
      st = (int) entry.invokeExact(f, p.w0, p.w1, arg);
    } catch (Throwable t) {
      f.leaveDirect();
      throw t;
    }
    if (st != Abi.BLOCK) {
      f.leaveDirect();
    }
    return st;
  }

  static int directWordR1(Fiber f, Object target, long arg, MethodHandle entry)
      throws Throwable {
    Pap.R1 p = (Pap.R1) target;
    if (!Apply.drainGateOpen(f) || !f.tryEnterDirect()) {
      return Pap.enterWithWord(f, p, arg);
    }
    int st;
    try {
      st = (int) entry.invokeExact(f, arg, p.r0);
    } catch (Throwable t) {
      f.leaveDirect();
      throw t;
    }
    if (st != Abi.BLOCK) {
      f.leaveDirect();
    }
    return st;
  }

  static int directWordR2(Fiber f, Object target, long arg, MethodHandle entry)
      throws Throwable {
    Pap.R2 p = (Pap.R2) target;
    if (!Apply.drainGateOpen(f) || !f.tryEnterDirect()) {
      return Pap.enterWithWord(f, p, arg);
    }
    int st;
    try {
      st = (int) entry.invokeExact(f, arg, p.r0, p.r1);
    } catch (Throwable t) {
      f.leaveDirect();
      throw t;
    }
    if (st != Abi.BLOCK) {
      f.leaveDirect();
    }
    return st;
  }

  static int directWordW1R1(Fiber f, Object target, long arg, MethodHandle entry)
      throws Throwable {
    Pap.W1R1 p = (Pap.W1R1) target;
    if (!Apply.drainGateOpen(f) || !f.tryEnterDirect()) {
      return Pap.enterWithWord(f, p, arg);
    }
    int st;
    try {
      st = (int) entry.invokeExact(f, p.w0, arg, p.r0);
    } catch (Throwable t) {
      f.leaveDirect();
      throw t;
    }
    if (st != Abi.BLOCK) {
      f.leaveDirect();
    }
    return st;
  }

  static int directRVC0(Fiber f, Object target, Object arg, MethodHandle entry)
      throws Throwable {
    Pap.C0 p = (Pap.C0) target;
    if (!Apply.drainGateOpen(f) || !f.tryEnterDirect()) {
      return Pap.enterWithRef(f, p, arg);
    }
    int st;
    try {
      st = (int) entry.invokeExact(f, arg);
    } catch (Throwable t) {
      f.leaveDirect();
      throw t;
    }
    if (st != Abi.BLOCK) {
      f.leaveDirect();
    }
    return st;
  }

  static int directRVW1(Fiber f, Object target, Object arg, MethodHandle entry)
      throws Throwable {
    Pap.W1 p = (Pap.W1) target;
    if (!Apply.drainGateOpen(f) || !f.tryEnterDirect()) {
      return Pap.enterWithRef(f, p, arg);
    }
    int st;
    try {
      st = (int) entry.invokeExact(f, p.w0, arg);
    } catch (Throwable t) {
      f.leaveDirect();
      throw t;
    }
    if (st != Abi.BLOCK) {
      f.leaveDirect();
    }
    return st;
  }

  static int directRVW2(Fiber f, Object target, Object arg, MethodHandle entry)
      throws Throwable {
    Pap.W2 p = (Pap.W2) target;
    if (!Apply.drainGateOpen(f) || !f.tryEnterDirect()) {
      return Pap.enterWithRef(f, p, arg);
    }
    int st;
    try {
      st = (int) entry.invokeExact(f, p.w0, p.w1, arg);
    } catch (Throwable t) {
      f.leaveDirect();
      throw t;
    }
    if (st != Abi.BLOCK) {
      f.leaveDirect();
    }
    return st;
  }

  static int directRVR1(Fiber f, Object target, Object arg, MethodHandle entry)
      throws Throwable {
    Pap.R1 p = (Pap.R1) target;
    if (!Apply.drainGateOpen(f) || !f.tryEnterDirect()) {
      return Pap.enterWithRef(f, p, arg);
    }
    int st;
    try {
      st = (int) entry.invokeExact(f, p.r0, arg);
    } catch (Throwable t) {
      f.leaveDirect();
      throw t;
    }
    if (st != Abi.BLOCK) {
      f.leaveDirect();
    }
    return st;
  }

  static int directRVR2(Fiber f, Object target, Object arg, MethodHandle entry)
      throws Throwable {
    Pap.R2 p = (Pap.R2) target;
    if (!Apply.drainGateOpen(f) || !f.tryEnterDirect()) {
      return Pap.enterWithRef(f, p, arg);
    }
    int st;
    try {
      st = (int) entry.invokeExact(f, p.r0, p.r1, arg);
    } catch (Throwable t) {
      f.leaveDirect();
      throw t;
    }
    if (st != Abi.BLOCK) {
      f.leaveDirect();
    }
    return st;
  }

  static int directRVW1R1(Fiber f, Object target, Object arg, MethodHandle entry)
      throws Throwable {
    Pap.W1R1 p = (Pap.W1R1) target;
    if (!Apply.drainGateOpen(f) || !f.tryEnterDirect()) {
      return Pap.enterWithRef(f, p, arg);
    }
    int st;
    try {
      st = (int) entry.invokeExact(f, p.w0, p.r0, arg);
    } catch (Throwable t) {
      f.leaveDirect();
      throw t;
    }
    if (st != Abi.BLOCK) {
      f.leaveDirect();
    }
    return st;
  }

  static int directWVC0(Fiber f, Object target, long arg, MethodHandle entry)
      throws Throwable {
    Pap.C0 p = (Pap.C0) target;
    if (!Apply.drainGateOpen(f) || !f.tryEnterDirect()) {
      return Pap.enterWithWord(f, p, arg);
    }
    int st;
    try {
      st = (int) entry.invokeExact(f, arg);
    } catch (Throwable t) {
      f.leaveDirect();
      throw t;
    }
    if (st != Abi.BLOCK) {
      f.leaveDirect();
    }
    return st;
  }

  static int directWVW1(Fiber f, Object target, long arg, MethodHandle entry)
      throws Throwable {
    Pap.W1 p = (Pap.W1) target;
    if (!Apply.drainGateOpen(f) || !f.tryEnterDirect()) {
      return Pap.enterWithWord(f, p, arg);
    }
    int st;
    try {
      st = (int) entry.invokeExact(f, p.w0, arg);
    } catch (Throwable t) {
      f.leaveDirect();
      throw t;
    }
    if (st != Abi.BLOCK) {
      f.leaveDirect();
    }
    return st;
  }

  static int directWVW2(Fiber f, Object target, long arg, MethodHandle entry)
      throws Throwable {
    Pap.W2 p = (Pap.W2) target;
    if (!Apply.drainGateOpen(f) || !f.tryEnterDirect()) {
      return Pap.enterWithWord(f, p, arg);
    }
    int st;
    try {
      st = (int) entry.invokeExact(f, p.w0, p.w1, arg);
    } catch (Throwable t) {
      f.leaveDirect();
      throw t;
    }
    if (st != Abi.BLOCK) {
      f.leaveDirect();
    }
    return st;
  }

  static int directWVR1(Fiber f, Object target, long arg, MethodHandle entry)
      throws Throwable {
    Pap.R1 p = (Pap.R1) target;
    if (!Apply.drainGateOpen(f) || !f.tryEnterDirect()) {
      return Pap.enterWithWord(f, p, arg);
    }
    int st;
    try {
      st = (int) entry.invokeExact(f, arg, p.r0);
    } catch (Throwable t) {
      f.leaveDirect();
      throw t;
    }
    if (st != Abi.BLOCK) {
      f.leaveDirect();
    }
    return st;
  }

  static int directWVR2(Fiber f, Object target, long arg, MethodHandle entry)
      throws Throwable {
    Pap.R2 p = (Pap.R2) target;
    if (!Apply.drainGateOpen(f) || !f.tryEnterDirect()) {
      return Pap.enterWithWord(f, p, arg);
    }
    int st;
    try {
      st = (int) entry.invokeExact(f, arg, p.r0, p.r1);
    } catch (Throwable t) {
      f.leaveDirect();
      throw t;
    }
    if (st != Abi.BLOCK) {
      f.leaveDirect();
    }
    return st;
  }

  static int directWVW1R1(Fiber f, Object target, long arg, MethodHandle entry)
      throws Throwable {
    Pap.W1R1 p = (Pap.W1R1) target;
    if (!Apply.drainGateOpen(f) || !f.tryEnterDirect()) {
      return Pap.enterWithWord(f, p, arg);
    }
    int st;
    try {
      st = (int) entry.invokeExact(f, p.w0, arg, p.r0);
    } catch (Throwable t) {
      f.leaveDirect();
      throw t;
    }
    if (st != Abi.BLOCK) {
      f.leaveDirect();
    }
    return st;
  }

  // ------------------------------------------------- register fallbacks
  //
  // Allocation-free saturation without a direct grant: copy the flat captures
  // straight into the register file (accessor reads, no lane arrays), stage
  // the new arguments, clear the tail with Pap-identical discipline, set
  // {@code f.next} to the constant fun and return {@code CONTINUE}/{@code
  // YIELD} on fuel. Never allocates {@code long[]}, {@code Object[]} or
  // {@code Pap.Saturated}.

  /**
   * B3 cold arm of the four {@code enter*Registers} tails below: the
   * over-register-capacity fault. One shared copy keeps the constant out
   * of each hot tail so all four stay under C2 {@code FreqInlineSize}
   * (325 B); the message is byte-identical to the inline fault it
   * replaces.
   */
  private static int faultSaturationCapacity(Fiber f) {
    return f.fault("PAP saturation exceeds register capacity");
  }

  private static int enterRRRegisters(Fiber f, Pap pap, Info fun, Object a0, Object a1) {
    int wLen = Apply.wordCountOf(pap);
    int nr = Apply.refCountOf(pap);
    int rLen = nr + 2;
    if (wLen > Abi.REGISTER_CAPACITY || rLen > Abi.REGISTER_CAPACITY) {
      return faultSaturationCapacity(f);
    }
    // See Note [B2 Single-Pass Saturation] in Pap: shared jump-table
    // install, no megamorphic virtual dispatch.
    Pap.installCapturesInto(pap, f);
    f.r[nr] = a0;
    f.r[nr + 1] = a1;
    if (!FAST_RUNTIME || f.checking) {
      Arrays.fill(f.w, wLen, Abi.REGISTER_CAPACITY, 0L);
      Arrays.fill(f.r, rLen, Abi.REGISTER_CAPACITY, null);
    }
    f.next = fun;
    return FAST_RUNTIME && --f.fuel <= 0 ? Abi.YIELD : Abi.CONTINUE;
  }

  private static int enterRWRegisters(Fiber f, Pap pap, Info fun, Object a0, long a1) {
    int nw = Apply.wordCountOf(pap);
    int nr = Apply.refCountOf(pap);
    int wLen = nw + 1;
    int rLen = nr + 1;
    if (wLen > Abi.REGISTER_CAPACITY || rLen > Abi.REGISTER_CAPACITY) {
      return faultSaturationCapacity(f);
    }
    // See Note [B2 Single-Pass Saturation] in Pap: shared jump-table
    // install, no megamorphic virtual dispatch.
    Pap.installCapturesInto(pap, f);
    f.w[nw] = a1;
    f.r[nr] = a0;
    if (!FAST_RUNTIME || f.checking) {
      Arrays.fill(f.w, wLen, Abi.REGISTER_CAPACITY, 0L);
      Arrays.fill(f.r, rLen, Abi.REGISTER_CAPACITY, null);
    }
    f.next = fun;
    return FAST_RUNTIME && --f.fuel <= 0 ? Abi.YIELD : Abi.CONTINUE;
  }

  private static int enterWRRegisters(Fiber f, Pap pap, Info fun, long a0, Object a1) {
    int nw = Apply.wordCountOf(pap);
    int nr = Apply.refCountOf(pap);
    int wLen = nw + 1;
    int rLen = nr + 1;
    if (wLen > Abi.REGISTER_CAPACITY || rLen > Abi.REGISTER_CAPACITY) {
      return faultSaturationCapacity(f);
    }
    // See Note [B2 Single-Pass Saturation] in Pap: shared jump-table
    // install, no megamorphic virtual dispatch.
    Pap.installCapturesInto(pap, f);
    f.w[nw] = a0;
    f.r[nr] = a1;
    if (!FAST_RUNTIME || f.checking) {
      Arrays.fill(f.w, wLen, Abi.REGISTER_CAPACITY, 0L);
      Arrays.fill(f.r, rLen, Abi.REGISTER_CAPACITY, null);
    }
    f.next = fun;
    return FAST_RUNTIME && --f.fuel <= 0 ? Abi.YIELD : Abi.CONTINUE;
  }

  private static int enterWWRegisters(Fiber f, Pap pap, Info fun, long a0, long a1) {
    int nw = Apply.wordCountOf(pap);
    int rLen = Apply.refCountOf(pap);
    int wLen = nw + 2;
    if (wLen > Abi.REGISTER_CAPACITY || rLen > Abi.REGISTER_CAPACITY) {
      return faultSaturationCapacity(f);
    }
    // See Note [B2 Single-Pass Saturation] in Pap: shared jump-table
    // install, no megamorphic virtual dispatch.
    Pap.installCapturesInto(pap, f);
    f.w[nw] = a0;
    f.w[nw + 1] = a1;
    if (!FAST_RUNTIME || f.checking) {
      Arrays.fill(f.w, wLen, Abi.REGISTER_CAPACITY, 0L);
      Arrays.fill(f.r, rLen, Abi.REGISTER_CAPACITY, null);
    }
    f.next = fun;
    return FAST_RUNTIME && --f.fuel <= 0 ? Abi.YIELD : Abi.CONTINUE;
  }

  // ---------------------------------------------------------------- fallbacks

  // Wave 30E: peek the settled-Thunk indirection BEFORE the Apply call so
  // the PIC records the settled Pap shape (subsequent calls dispatch
  // straight to the bound direct entry); unevaluated thunks keep the Thunk
  // target so the PIC stays unpolluted.
  private static Object shapeTargetFor(Fiber f, Object target, int wNeed, int rNeed) {
    if (target instanceof Thunk t) {
      Pap settled = Apply.peekIndirectionPap(f, t, wNeed, rNeed);
      if (settled != null) {
        return settled;
      }
    }
    return target;
  }

  static int fallbackVoid(VoidPic st, Fiber f, Object target) throws Throwable {
    Object shapeTarget = shapeTargetFor(f, target, 0, 1);
    // Wave 33D: capture a fresh unevaluated updating thunk BEFORE the apply
    // evaluates it, so the post-apply settlement below can link the
    // unevaluated-thunk specialization into its own slot (entries stay
    // untouched for unevaluated thunks).
    Thunk unforced = (FAST_RUNTIME && !f.checking && !st.megamorphic && st.thunkEntry == null
        && target instanceof Thunk t && !(t instanceof Thunk.SingleEntry)
        && !(t instanceof Thunk.Selector) && t.unwrapWhnfOrNull() == null) ? t : null;
    int result = Apply.applyVoid(f, target);
    if (unforced != null) {
      noteThunkVoid(st, unforced);
    }
    // W305: never cache a shape whose apply faulted (e.g. a malformed Pap
    // refused by Apply): a cached direct-entry guard would bypass that
    // refusal on every later hit (See Note [W305 Malformed Pap Saturation
    // Guard] in Apply).
    if (result != Abi.FAULT && (shapeTarget instanceof Pap
        || (shapeTarget instanceof Info info && info.kind == Abi.FUNCTION))) {
      noteShape(st, shapeTarget, target instanceof Thunk, "testVoid", MT_FALLBACK_VOID_TEST,
          "fastVoid", MT_FALLBACK_VOID_FAST, "directVoid", MT_FALLBACK_VOID_DIRECT, "applyVoid",
          MT_FALLBACK_VOID_APPLY);
    }
    return result;
  }

  static int fallbackRef(RefPic st, Fiber f, Object target, Object arg) throws Throwable {
    Object shapeTarget = shapeTargetFor(f, target, 0, 3);
    // Wave 33D: capture a fresh unevaluated updating thunk BEFORE the apply
    // evaluates it (see fallbackVoid).
    Thunk unforced = (FAST_RUNTIME && !f.checking && !st.megamorphic && st.thunkEntry == null
        && target instanceof Thunk t && !(t instanceof Thunk.SingleEntry)
        && !(t instanceof Thunk.Selector) && t.unwrapWhnfOrNull() == null) ? t : null;
    int result = Apply.apply1R(f, target, arg);
    if (unforced != null) {
      noteThunkRef(st, unforced);
    }
    // W305: never cache a shape whose apply faulted (e.g. a malformed Pap
    // refused by Apply): a cached direct-entry guard would bypass that
    // refusal on every later hit (See Note [W305 Malformed Pap Saturation
    // Guard] in Apply).
    if (result != Abi.FAULT && (shapeTarget instanceof Pap
        || (shapeTarget instanceof Info info && info.kind == Abi.FUNCTION))) {
      noteShape(st, shapeTarget, target instanceof Thunk, "testRef", MT_FALLBACK_REF_TEST,
          "fastRef", MT_FALLBACK_REF_FAST, "directRef", MT_FALLBACK_REF_DIRECT, "apply1R",
          MT_FALLBACK_REF_APPLY);
    }
    return result;
  }

  static int fallbackWord(WordPic st, Fiber f, Object target, long arg) throws Throwable {
    Object shapeTarget = shapeTargetFor(f, target, 1, 2);
    // Wave 33D: capture a fresh unevaluated updating thunk BEFORE the apply
    // evaluates it (see fallbackVoid).
    Thunk unforced = (FAST_RUNTIME && !f.checking && !st.megamorphic && st.thunkEntry == null
        && target instanceof Thunk t && !(t instanceof Thunk.SingleEntry)
        && !(t instanceof Thunk.Selector) && t.unwrapWhnfOrNull() == null) ? t : null;
    int result = Apply.apply1W(f, target, arg);
    if (unforced != null) {
      noteThunkWord(st, unforced);
    }
    // W305: never cache a shape whose apply faulted (e.g. a malformed Pap
    // refused by Apply): a cached direct-entry guard would bypass that
    // refusal on every later hit (See Note [W305 Malformed Pap Saturation
    // Guard] in Apply).
    if (result != Abi.FAULT && (shapeTarget instanceof Pap
        || (shapeTarget instanceof Info info && info.kind == Abi.FUNCTION))) {
      noteShape(st, shapeTarget, target instanceof Thunk, "testWord", MT_FALLBACK_WORD_TEST,
          "fastWord", MT_FALLBACK_WORD_FAST, "directWord", MT_FALLBACK_WORD_DIRECT, "apply1W",
          MT_FALLBACK_WORD_APPLY);
    }
    return result;
  }

  static int fallbackRR(RRPic st, Fiber f, Object target, Object a0, Object a1)
      throws Throwable {
    Object shapeTarget = shapeTargetFor(f, target, 0, 5);
    int result = Apply.apply2RR(f, target, a0, a1);
    // W305: never cache a shape whose apply faulted (e.g. a malformed Pap
    // refused by Apply): a cached direct-entry guard would bypass that
    // refusal on every later hit (See Note [W305 Malformed Pap Saturation
    // Guard] in Apply).
    if (result != Abi.FAULT && (shapeTarget instanceof Pap
        || (shapeTarget instanceof Info info && info.kind == Abi.FUNCTION))) {
      noteShape(st, shapeTarget, target instanceof Thunk, "testRR", MT_FALLBACK_RR_TEST, "fastRR",
          MT_FALLBACK_RR_FAST, "directRR", MT_FALLBACK_RR_DIRECT, "apply2RR",
          MT_FALLBACK_RR_APPLY);
    }
    return result;
  }

  static int fallbackRW(RWPic st, Fiber f, Object target, Object a0, long a1)
      throws Throwable {
    Object shapeTarget = shapeTargetFor(f, target, 1, 4);
    int result = Apply.apply2RW(f, target, a0, a1);
    // W305: never cache a shape whose apply faulted (e.g. a malformed Pap
    // refused by Apply): a cached direct-entry guard would bypass that
    // refusal on every later hit (See Note [W305 Malformed Pap Saturation
    // Guard] in Apply).
    if (result != Abi.FAULT && (shapeTarget instanceof Pap
        || (shapeTarget instanceof Info info && info.kind == Abi.FUNCTION))) {
      noteShape(st, shapeTarget, target instanceof Thunk, "testRW", MT_FALLBACK_RW_TEST, "fastRW",
          MT_FALLBACK_RW_FAST, "directRW", MT_FALLBACK_RW_DIRECT, "apply2RW",
          MT_FALLBACK_RW_APPLY);
    }
    return result;
  }

  static int fallbackWR(WRPic st, Fiber f, Object target, long a0, Object a1)
      throws Throwable {
    Object shapeTarget = shapeTargetFor(f, target, 1, 4);
    int result = Apply.apply2WR(f, target, a0, a1);
    // W305: never cache a shape whose apply faulted (e.g. a malformed Pap
    // refused by Apply): a cached direct-entry guard would bypass that
    // refusal on every later hit (See Note [W305 Malformed Pap Saturation
    // Guard] in Apply).
    if (result != Abi.FAULT && (shapeTarget instanceof Pap
        || (shapeTarget instanceof Info info && info.kind == Abi.FUNCTION))) {
      noteShape(st, shapeTarget, target instanceof Thunk, "testWR", MT_FALLBACK_WR_TEST, "fastWR",
          MT_FALLBACK_WR_FAST, "directWR", MT_FALLBACK_WR_DIRECT, "apply2WR",
          MT_FALLBACK_WR_APPLY);
    }
    return result;
  }

  static int fallbackWW(WWPic st, Fiber f, Object target, long a0, long a1)
      throws Throwable {
    Object shapeTarget = shapeTargetFor(f, target, 2, 3);
    int result = Apply.apply2WW(f, target, a0, a1);
    // W305: never cache a shape whose apply faulted (e.g. a malformed Pap
    // refused by Apply): a cached direct-entry guard would bypass that
    // refusal on every later hit (See Note [W305 Malformed Pap Saturation
    // Guard] in Apply).
    if (result != Abi.FAULT && (shapeTarget instanceof Pap
        || (shapeTarget instanceof Info info && info.kind == Abi.FUNCTION))) {
      noteShape(st, shapeTarget, target instanceof Thunk, "testWW", MT_FALLBACK_WW_TEST, "fastWW",
          MT_FALLBACK_WW_FAST, "directWW", MT_FALLBACK_WW_DIRECT, "apply2WW",
          MT_FALLBACK_WW_APPLY);
    }
    return result;
  }

  static int fallbackRV(RVPic st, Fiber f, Object target, Object arg)
      throws Throwable {
    Object shapeTarget = shapeTargetFor(f, target, 0, 4);
    int result = Apply.applyRefVoid(f, target, arg);
    // W305: never cache a shape whose apply faulted (e.g. a malformed Pap
    // refused by Apply): a cached direct-entry guard would bypass that
    // refusal on every later hit (See Note [W305 Malformed Pap Saturation
    // Guard] in Apply).
    if (result != Abi.FAULT && (shapeTarget instanceof Pap
        || (shapeTarget instanceof Info info && info.kind == Abi.FUNCTION))) {
      noteShape(st, shapeTarget, target instanceof Thunk, "testRV", MT_FALLBACK_RV_TEST, "fastRV",
          MT_FALLBACK_RV_FAST, "directRV", MT_FALLBACK_RV_DIRECT, "applyRefVoid",
          MT_FALLBACK_RV_APPLY);
    }
    return result;
  }

  static int fallbackWV(WVPic st, Fiber f, Object target, long arg)
      throws Throwable {
    Object shapeTarget = shapeTargetFor(f, target, 1, 3);
    int result = Apply.applyWordVoid(f, target, arg);
    // W305: never cache a shape whose apply faulted (e.g. a malformed Pap
    // refused by Apply): a cached direct-entry guard would bypass that
    // refusal on every later hit (See Note [W305 Malformed Pap Saturation
    // Guard] in Apply).
    if (result != Abi.FAULT && (shapeTarget instanceof Pap
        || (shapeTarget instanceof Info info && info.kind == Abi.FUNCTION))) {
      noteShape(st, shapeTarget, target instanceof Thunk, "testWV", MT_FALLBACK_WV_TEST, "fastWV",
          MT_FALLBACK_WV_FAST, "directWV", MT_FALLBACK_WV_DIRECT, "applyWordVoid",
          MT_FALLBACK_WV_APPLY);
    }
    return result;
  }

  /** Cacheable Pap shape, or null for Thunk/Con/other targets (fallback only). */
  private record Shape(Info fun, int cw, int cr, int arityLeft, Object dict,
      Class<?> exactPapClass) {}

  private static Shape shapeOf(Object target, boolean wasThunk) {
    if (target instanceof Pap p && p.fun != null) {
      // Wave 33B: flat subclasses pin (cw, cr) by class ONLY when the raw
      // receiver at the call site is itself a direct Pap (never a settled
      // Thunk indirection or bare Info, which need the unwrapping guardPap
      // test instead of target.getClass() == Pap.<Sub>.class).
      Class<?> exact = (!wasThunk && p.shapeTag != Pap.TAG_N) ? p.getClass() : null;
      return new Shape(p.fun, Apply.wordCountOf(p), Apply.refCountOf(p), p.arityLeft,
          PapSpecializer.dictionaryOf(p), exact);
    }
    // Wave 32C: bare FUNCTION Info targets cache like their zero-capture
    // Pap.ofFunction image so fallback sites transition instead of missing
    // forever. Arity-0 keeps the fault path.
    if (target instanceof Info info && info.kind == Abi.FUNCTION && info.formalArity >= 1) {
      Pap p = Pap.ofFunction(info);
      if (p.fun != null) {
        return new Shape(p.fun, Apply.wordCountOf(p), Apply.refCountOf(p), p.arityLeft,
            PapSpecializer.dictionaryOf(p), null);
      }
    }
    return null;
  }

  private static void noteShape(
      Pic st, Object target, boolean wasThunk, String testName, MethodType testType,
      String fastName, MethodType fastType, String directName, MethodType directType,
      String applyName, MethodType applyType)
      throws Throwable {
    // W15-1: every fallback miss feeds the hot-shape profiler (threshold
    // synthesis happens here; guard hits are counted in the fast* paths).
    PapSpecializer.observeTarget(target);
    Shape shape = shapeOf(target, wasThunk);
    if (shape == null) {
      return;
    }
    synchronized (st) {
      addLocked(
          st, shape, testName, testType, fastName, fastType, directName, directType, applyName,
          applyType);
    }
  }

  /**
   * Record one shape and rebuild the guard chain from the fallback tail.
   * Must hold the site monitor.
   */
  private static void addLocked(
      Pic st, Shape shape, String testName, MethodType testType, String fastName,
      MethodType fastType, String directName, MethodType directType, String applyName,
      MethodType applyType)
      throws Throwable {
    if (st.megamorphic) {
      return;
    }
    // P2: evict entries whose weakly-held dictionary was collected; they can
    // never match a live shape again.
    st.entries.removeIf(Entry::dictCleared);
    for (Entry e : st.entries) {
      // Wave 33B: an exact-class mismatch is not a hit even when the
      // (fun, cw, cr, arityLeft, dict) key matches, so the second loop below
      // can generalize the entry to the class-agnostic guard.
      if (e.sameShape(shape) && e.exactPapClass() == shape.exactPapClass()) {
        return;
      }
    }
    MethodHandles.Lookup lookup = MethodHandles.lookup();
    // W13-4: bind the constant Info fun into the trailing parameter of the
    // fast handle, whatever the site arity is, so the callee is a
    // compile-time constant inside the guarded fast branch (C2/GraalVM can
    // inline the Haskell function straight across invokedynamic). Each entry
    // binds its own fun: the shared unbound handle is specialized per entry
    // when the chain is rebuilt below.
    // W13-fix: when the cached shape saturates the callee with a scalar lane
    // image and the callee already exposes a bound $direct entry of the
    // exact lane type, the guard target binds that entry handle (a constant
    // bound to the concrete Code receiver's b<label>$direct) into the
    // sibling direct* method instead of routing through fun.invokeDirect*
    // into the megamorphic Code.runDirect* dispatch. The direct-depth
    // bracket there skips leaveDirect() on Abi.BLOCK. Anything else keeps
    // the W13-4 fast handle with identical semantics.
    MethodHandle fast = lookup.findStatic(ApplyBootstrap.class, fastName, fastType);
    int fastBindPos = fastType.parameterCount() - 1;
    MethodHandle direct = lookup.findStatic(ApplyBootstrap.class, directName, directType);
    // W15-fix: ephemeral dictionary variations must not consume PIC slots.
    // A second distinct dictionary on an already-cached
    // (fun, cw, cr, arityLeft) generalizes that entry in place to dict=null,
    // so the single (fun, cw, cr) guard serves every instance
    // monomorphically instead of overflowing to megamorphic.
    for (int i = 0; i < st.entries.size(); i++) {
      Entry e = st.entries.get(i);
      if (e.fun() == shape.fun()
          && e.cw() == shape.cw()
          && e.cr() == shape.cr()
          && e.arityLeft() == shape.arityLeft()) {
        if (e.dict() == null && e.exactPapClass() == shape.exactPapClass()) {
          // Already general: serves every dictionary instance and class.
          return;
        }
        // Wave 33B: generalize each dimension independently toward null.
        // A second distinct dictionary generalizes the dictionary (W15
        // behavior, unchanged); a second distinct exact class (e.g. an N
        // shape or bare Info image arriving at a flat-class entry)
        // generalizes the exact class to null and swaps the entry back to
        // the general bound test.
        Object newDict = e.dict();
        if (newDict != null && newDict != shape.dict()) {
          newDict = null;
        }
        Class<?> newExact = e.exactPapClass();
        if (newExact != shape.exactPapClass()) {
          newExact = null;
        }
        if (newDict == e.dict() && newExact == e.exactPapClass()) {
          return;
        }
        st.entries.set(i, new Entry(e.fun(), e.cw(), e.cr(), e.arityLeft(), newDict, newExact,
            e.generalTest(), e.generalTest()));
        st.site.setTarget(rebuildChain(st, fastName, fast, fastBindPos, direct, directType));
        noteRetarget();
        return;
      }
    }
    if (st.entries.size() >= MAX_DEPTH) {
      st.megamorphic = true;
      MethodHandle mega =
          MethodHandles.lookup().findStatic(Apply.class, applyName, applyType);
      st.site.setTarget(mega);
      noteRetarget();
      return;
    }
    MethodHandle test = lookup.findStatic(ApplyBootstrap.class, testName, testType);
    // Bind the trailing (Info, int, int) shape key, whatever the site arity is.
    int bindPos = testType.parameterCount() - 3;
    MethodHandle boundTest =
        MethodHandles.insertArguments(test, bindPos, shape.fun(), shape.cw(), shape.cr());
    st.entries.add(new Entry(shape.fun(), shape.cw(), shape.cr(), shape.arityLeft(),
        shape.dict(), shape.exactPapClass(), boundTest, boundTest));
    st.site.setTarget(rebuildChain(st, fastName, fast, fastBindPos, direct, directType));
    noteRetarget();
  }

  /**
   * Rebuild the guard chain from the fallback tail. Must hold the site monitor.
   */
  private static MethodHandle rebuildChain(
      Pic st, String fastName, MethodHandle fast, int fastBindPos, MethodHandle direct,
      MethodType directType) {
    MethodHandle chain = st.fallback;
    for (int i = st.entries.size() - 1; i >= 0; i--) {
      Entry e = st.entries.get(i);
      MethodHandle boundTarget = directTargetFor(
          fastName, fast, fastBindPos, direct, directType, e);
      // Wave 33B: a flat exact-class entry with a bound $direct target takes
      // the tiny exact guard plus the specialized direct target (link time
      // only; the hot path stays guard-plus-entry with no tableswitch).
      // Otherwise the general guard serves, exactly as before.
      MethodHandle test = e.generalTest();
      boolean exact = false;
      if (flatExactPicEnabled()) {
        MethodHandle exactTarget = specializedDirectTarget(fastName, e);
        if (exactTarget != null) {
          try {
            test = exactTestHandle(
                st.site.type(), e.exactPapClass(), e.fun(), e.arityLeft());
            boundTarget = exactTarget;
            exact = true;
          } catch (ReflectiveOperationException ex) {
            // Keep the general guard and target: identical semantics.
          }
        }
      }
      if (!exact) {
        // W15-1: a hot hidden-class specialization replaces the fast
        // guard target (its own guard re-checks arity and dictionary identity
        // and falls back to Apply with identical semantics on mismatch, so C2
        // constant-folds the hidden MethodHandle in the PIC guard chain).
        // W15-fix: a bound $direct scalar handle is already the fastest guard
        // target, so hidden-class specialization must not overwrite it with a
        // register-array + dispatcher bounce.
        if (!hasDirectTarget(fastName, e)) {
          MethodHandle specialized = PapSpecializer.siteTargetFor(
              fastName, e.fun(), e.cw(), e.cr(), e.dict(), e.arityLeft(), st.site.type());
          if (specialized != null) {
            boundTarget = specialized;
          }
        }
      }
      chain = MethodHandles.guardWithTest(test, boundTarget, chain);
    }
    // Wave 33D: the unevaluated-thunk specialization (RefPic/WordPic/VoidPic
    // only) rides outermost, alongside the Pap entries: both direct Paps and
    // unevaluated thunks of the cached Info hit in O(1).
    if (st.thunkEntry != null) {
      ThunkEntry te = st.thunkEntry;
      chain = MethodHandles.guardWithTest(te.test(), te.target(), chain);
    }
    return chain;
  }

  /** Link-time method type of the void exact specializations. */
  private static final MethodType MT_SPEC_VOID = MethodType.methodType(int.class,
      Fiber.class, Object.class, MethodHandle.class);

  /** Link-time method type of the ref/RV exact specializations. */
  private static final MethodType MT_SPEC_REF = MethodType.methodType(int.class,
      Fiber.class, Object.class, Object.class, MethodHandle.class);

  /** Link-time method type of the word/WV exact specializations. */
  private static final MethodType MT_SPEC_WORD = MethodType.methodType(int.class,
      Fiber.class, Object.class, long.class, MethodHandle.class);

  /**
   * Wave 33B: the bound exact-class specialization for one cached entry, or
   * null when the entry is not eligible (null or {@code N} class, no bound
   * {@code $direct} target, or an uncovered flat shape). Callers additionally
   * gate on {@link #flatExactPicEnabled()}. The returned handle already has
   * the entry's {@code $direct}
   * handle bound as the trailing constant and matches the caller's site
   * type. Decided once per shape at link time; the hot path only re-checks
   * the exact-class guard. A lookup failure returns null (the general path
   * below preserves identical semantics).
   */
  private static MethodHandle specializedDirectTarget(String fastName, Entry e) {
    Class<?> exact = e.exactPapClass();
    if (exact == null || !hasDirectTarget(fastName, e)) {
      return null;
    }
    String simple = exact.getSimpleName();
    String helper;
    MethodType mt;
    switch (fastName) {
      case "fastVoid" -> {
        mt = MT_SPEC_VOID;
        helper = switch (simple) {
          case "C0" -> "directVoidC0";
          case "W1" -> "directVoidW1";
          case "W2" -> "directVoidW2";
          case "R1" -> "directVoidR1";
          case "R2" -> "directVoidR2";
          case "W1R1" -> "directVoidW1R1";
          case "W2R1" -> "directVoidW2R1";
          case "W1R2" -> "directVoidW1R2";
          default -> null;
        };
      }
      case "fastRef" -> {
        mt = MT_SPEC_REF;
        helper = switch (simple) {
          case "C0" -> "directRefC0";
          case "W1" -> "directRefW1";
          case "W2" -> "directRefW2";
          case "R1" -> "directRefR1";
          case "R2" -> "directRefR2";
          case "W1R1" -> "directRefW1R1";
          default -> null;
        };
      }
      case "fastWord" -> {
        mt = MT_SPEC_WORD;
        helper = switch (simple) {
          case "C0" -> "directWordC0";
          case "W1" -> "directWordW1";
          case "W2" -> "directWordW2";
          case "R1" -> "directWordR1";
          case "R2" -> "directWordR2";
          case "W1R1" -> "directWordW1R1";
          default -> null;
        };
      }
      case "fastRV" -> {
        mt = MT_SPEC_REF;
        helper = switch (simple) {
          case "C0" -> "directRVC0";
          case "W1" -> "directRVW1";
          case "W2" -> "directRVW2";
          case "R1" -> "directRVR1";
          case "R2" -> "directRVR2";
          case "W1R1" -> "directRVW1R1";
          default -> null;
        };
      }
      case "fastWV" -> {
        mt = MT_SPEC_WORD;
        helper = switch (simple) {
          case "C0" -> "directWVC0";
          case "W1" -> "directWVW1";
          case "W2" -> "directWVW2";
          case "R1" -> "directWVR1";
          case "R2" -> "directWVR2";
          case "W1R1" -> "directWVW1R1";
          default -> null;
        };
      }
      default -> {
        return null;
      }
    }
    if (helper == null) {
      return null;
    }
    try {
      MethodHandle mh =
          MethodHandles.lookup().findStatic(ApplyBootstrap.class, helper, mt);
      return MethodHandles.insertArguments(
          mh, mh.type().parameterCount() - 1, e.fun().directEntry());
    } catch (ReflectiveOperationException ex) {
      return null;
    }
  }

  /**
   * W13-fix: the guard target for one cached entry: the bound-entry
   * {@code direct*} handle when the entry saturates a scalar direct shape
   * with an exact-typed {@code $direct} handle available, else the bound
   * {@code fast*} handle. Decided once per shape at cache time; the hot path
   * only re-checks the PIC guard.
   */
  private static MethodHandle directTargetFor(
      String fastName, MethodHandle fast, int fastBindPos, MethodHandle direct,
      MethodType directType, Entry e) {
    if (hasDirectTarget(fastName, e)) {
      return MethodHandles.insertArguments(
          direct, directType.parameterCount() - 4, e.fun(), e.cw(), e.cr(), e.fun().directEntry());
    }
    return MethodHandles.insertArguments(fast, fastBindPos, e.fun());
  }

  /**
   * W15-fix: whether {@link #directTargetFor} binds the constant-entry
   * {@code direct*} handle for this entry (rather than the bound
   * {@code fast*} handle). A bound {@code $direct} scalar handle is already
   * the fastest guard target, so hidden-class specialization must not
   * overwrite it.
   */
  private static boolean hasDirectTarget(String fastName, Entry e) {
    MethodHandle entry = e.fun().directEntry();
    int[] lanes = saturatedLanes(fastName, e.cw(), e.cr());
    return entry != null
        && lanes != null
        && lanes[0] == e.fun().wordArgs
        && lanes[1] == e.fun().refArgs
        && e.arityLeft() == siteArity(fastName)
        && isDirectShape(lanes[0], lanes[1])
        && entry.type().equals(expectedEntryType(lanes[0], lanes[1]));
  }

  /**
   * W13-FIX2: the number of arguments the named fast site supplies: the
   * single-lane sites (fastVoid/fastRef/fastWord) supply one, the two-lane
   * sites (fastRR/fastRW/fastWR/fastWW/fastRV/fastWV) supply two. A cached
   * shape binds the bound-entry {@code direct*} target only when its {@code
   * arityLeft} equals the site arity, so undersaturated shapes with trailing
   * {@code void} formals keep the {@code fast*} target instead.
   */
  private static int siteArity(String fastName) {
    return switch (fastName) {
      case "fastVoid", "fastRef", "fastWord" -> 1;
      case "fastRR", "fastRW", "fastWR", "fastWW", "fastRV", "fastWV" -> 2;
      default -> throw rejectUnknownFastSite(fastName);
    };
  }

  /**
   * W13-fix: the full saturated lane image for a cached shape on the named
   * fast site, or null for an unknown site. Void adds no lanes; ref/word add
   * one; RR/RW/WR/WW/RV/WV add two (RV supplies one lane plus void, WV
   * supplies one lane plus void).
   */
  private static int[] saturatedLanes(String fastName, int cw, int cr) {
    return switch (fastName) {
      case "fastVoid" -> new int[] {cw, cr};
      case "fastRef" -> new int[] {cw, cr + 1};
      case "fastWord" -> new int[] {cw + 1, cr};
      case "fastRR" -> new int[] {cw, cr + 2};
      case "fastRW", "fastWR" -> new int[] {cw + 1, cr + 1};
      case "fastWW" -> new int[] {cw + 2, cr};
      case "fastRV" -> new int[] {cw, cr + 1};
      case "fastWV" -> new int[] {cw + 1, cr};
      default -> null;
    };
  }

  /**
   * W13-fix: the exact {@code (Fiber, long * words, Object * refs)int} type
   * of a bound {@code b<label>$direct} entry for a saturated lane image
   * (words-first, matching {@code Info.directEntry()} resolution).
   */
  private static MethodType expectedEntryType(int words, int refs) {
    Class<?>[] ptypes = new Class<?>[1 + words + refs];
    ptypes[0] = Fiber.class;
    for (int i = 0; i < words; i++) {
      ptypes[1 + i] = long.class;
    }
    for (int i = 0; i < refs; i++) {
      ptypes[1 + words + i] = Object.class;
    }
    return MethodType.methodType(int.class, ptypes);
  }
}
