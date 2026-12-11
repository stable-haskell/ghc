// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.lang.invoke.MethodHandle;
import java.lang.invoke.MethodType;

/**
 * Lane 5E zero-overhead {@code ccall unsafe} downcall fast path (Track #7
 * {@code jvm-performance}, INV-FFI-001/002, INV-QUAL-007).
 *
 * <p>Pre-bound, capture-free JDK 25 FFM {@code Linker.Option.critical(false)}
 * downcalls for the non-blocking {@code ccall unsafe} scalar leaves every
 * hot FFI loop actually calls ({@code abs}, {@code labs}, {@code llabs},
 * {@code fabs}). Each handle is a {@code static final} constant resolved once
 * at class init from the unshadowed system {@code defaultLookup()}: a call
 * site (or a {@code CONSTANT_Dynamic} bootstrap such as {@link
 * FfiDowncallBootstrap}) constant-folds the target, so HotSpot C2 inlines the
 * downcall into machine registers with no per-call lookup, no carrier state,
 * and no errno publish/capture.
 *
 * <p>Note [Unsafe FFI fast path]: the fast path is reachable only through
 * {@link #isUnsafeFastEligible}, which fails closed:
 *
 * <ul>
 *   <li>INV-FFI-002 safety classification: only {@code "unsafe"} is eligible;
 *       {@code "safe"} and {@code "interruptible"} stay on the {@link
 *       MallocOps} plan path with identical semantics (a safe call lowered as
 *       unsafe would skip the scheduler coordination its masking contract
 *       requires).</li>
 *   <li>Only static symbols: dynamic function pointers, upcall stubs, raw
 *       addresses ({@code <dynamic>}, {@code <wrapper>}, {@code &}-labels)
 *       and any wrapper label stay on the plan path.</li>
 *   <li>Only the exact allowlisted {@code (symbol, sig)} shapes below: any
 *       other symbol (blocking, allocating, callback-taking, fd-ordering, or
 *       merely unresolvable) and any pointer/float lane outside the four
 *       rows refuses, so lifetimes, bound-thread requirements, and errno
 *       behavior are exactly the plan path's. The eligible lanes are pure
 *       unboxed scalars, so no root registration or lifetime extension is
 *       needed; callers with {@code Addr}/segment arguments keep using
 *       {@code MallocOps}.</li>
 *   <li>Masking is untouched (the leaves never block, so no async-delivery
 *       point exists inside the call) and every caller still runs {@link
 *       MallocOps#checkPostCall} after the downcall, exactly like the
 *       {@code invokedynamic} sites the compiler emits for {@code ccall
 *       unsafe} scalars, so pending {@code throwTo} and
 *       scheduler exit requests deliver immediately post-call.</li>
 * </ul>
 *
 * <p>A {@code null} handle (symbol missing from this host's libc, or the JDK
 * refusing the {@code critical} linkage) latches permanently: the typed entry
 * throws {@code REFUSED} and the caller falls back to the plan path. Nothing
 * here ever synthesizes a result for an unlinked symbol.
 */
@SuppressWarnings("restricted")
public final class UnsafeFfiFastPath {
  private UnsafeFfiFastPath() {}

  /** Exact eligible shapes: {@code (symbol, sig)} pairs with pre-bound handles. */
  private static final String SIG_INT32_TO_INT32 = "int32->int32";
  private static final String SIG_INT64_TO_INT64 = "int64->int64";
  private static final String SIG_DOUBLE_TO_DOUBLE = "double->double";

  /**
   * P2 remediation: one shared linker for every pre-bound leaf row (the
   * three per-signature copies below were byte-identical apart from the
   * descriptor). The single {@link java.lang.foreign.Linker} instance is
   * resolved once; linkage stays fail-closed (missing symbol or refused
   * {@code critical} linkage latches {@code null} permanently, exactly
   * like the three methods it replaces).
   */
  private static final java.lang.foreign.Linker FFM_LINKER =
      java.lang.foreign.Linker.nativeLinker();

  private static MethodHandle linkLeaf(
      String symbol, java.lang.foreign.FunctionDescriptor desc) {
    try {
      java.util.Optional<java.lang.foreign.MemorySegment> sym =
          FFM_LINKER.defaultLookup().find(symbol);
      if (sym.isEmpty()) {
        return null;
      }
      return FFM_LINKER.downcallHandle(
          sym.get(), desc, java.lang.foreign.Linker.Option.critical(false));
    } catch (Throwable ignored) {
      return null;
    }
  }

  private static MethodHandle linkIntToInt(String symbol) {
    return linkLeaf(
        symbol,
        java.lang.foreign.FunctionDescriptor.of(
            java.lang.foreign.ValueLayout.JAVA_INT, java.lang.foreign.ValueLayout.JAVA_INT));
  }

  private static MethodHandle linkLongToLong(String symbol) {
    return linkLeaf(
        symbol,
        java.lang.foreign.FunctionDescriptor.of(
            java.lang.foreign.ValueLayout.JAVA_LONG, java.lang.foreign.ValueLayout.JAVA_LONG));
  }

  private static MethodHandle linkDoubleToDouble(String symbol) {
    return linkLeaf(
        symbol,
        java.lang.foreign.FunctionDescriptor.of(
            java.lang.foreign.ValueLayout.JAVA_DOUBLE,
            java.lang.foreign.ValueLayout.JAVA_DOUBLE));
  }

  /** Pre-bound {@code abs} handle, or {@code null} when unlinkable (fail closed). */
  private static final MethodHandle ABS_HANDLE = linkIntToInt("abs");

  /** Pre-bound {@code labs} handle, or {@code null} when unlinkable (fail closed). */
  private static final MethodHandle LABS_HANDLE = linkLongToLong("labs");

  /** Pre-bound {@code llabs} handle, or {@code null} when unlinkable (fail closed). */
  private static final MethodHandle LLABS_HANDLE = linkLongToLong("llabs");

  /** Pre-bound {@code fabs} handle, or {@code null} when unlinkable (fail closed). */
  private static final MethodHandle FABS_HANDLE = linkDoubleToDouble("fabs");

  private static final java.util.concurrent.atomic.LongAdder FFI_HITS =
      new java.util.concurrent.atomic.LongAdder();

  /**
   * The {@code CONSTANT_Dynamic}-cacheable target for {@code symbol}: the
   * pre-bound {@code critical(false)} handle, or {@code null} when the symbol
   * has no pre-bound row (a condy bootstrap must link the generic plan path
   * instead). Never throws.
   */
  public static MethodHandle preboundHandle(String symbol) {
    // W283-s5b: one hash dispatch replaces up to four sequential equals()
    // probes (fabs paid all four). The null guard preserves the old
    // verdict (null in, null out) that switch-on-String would otherwise
    // fault with an NPE.
    if (symbol == null) {
      return null;
    }
    return switch (symbol) {
      case "abs" -> ABS_HANDLE;
      case "labs" -> LABS_HANDLE;
      case "llabs" -> LLABS_HANDLE;
      case "fabs" -> FABS_HANDLE;
      default -> null;
    };
  }

  // Note [Pinned critical handles] (W279): the four handles above are
  // resolved once at class init with Linker.Option.critical(false)
  // against the unshadowed defaultLookup() and never re-linked, copied,
  // or adapted. pinnedHandle hands out the identical static-final
  // instance (never a wrapper), so a CONSTANT_Dynamic / invokedynamic
  // site bound to it constant-folds the downcall target for C2 with
  // zero per-call lookup. The exact MethodType rows below are the pin
  // test: a handle whose type drifted from its row (or a call site
  // whose type/sig/symbol row disagrees) refuses instead of adapting.
  private static final MethodType TYPE_INT_TO_INT = MethodType.methodType(int.class, int.class);
  private static final MethodType TYPE_LONG_TO_LONG = MethodType.methodType(long.class, long.class);
  private static final MethodType TYPE_DOUBLE_TO_DOUBLE =
      MethodType.methodType(double.class, double.class);

  /** True when {@code type} is the exact pinned type row for {@code symbol}. */
  private static boolean isPinnedType(String symbol, MethodType type) {
    if (symbol == null || type == null) {
      return false;
    }
    return switch (symbol) {
      case "abs" -> TYPE_INT_TO_INT.equals(type);
      case "labs", "llabs" -> TYPE_LONG_TO_LONG.equals(type);
      case "fabs" -> TYPE_DOUBLE_TO_DOUBLE.equals(type);
      default -> false;
    };
  }

  /** True when {@code symbol} has a linked handle of exactly its pinned type. */
  public static boolean isPinned(String symbol) {
    MethodHandle mh = preboundHandle(symbol);
    return mh != null && isPinnedType(symbol, mh.type());
  }

  /**
   * The pinned critical handle for an exact {@code (symbol, sig, type)}
   * unsafe row, or {@code null} when any row disagrees (wrong sig,
   * mismatched call-site type, unlinked or unknown symbol). Never
   * throws and never adapts: the returned instance is the pre-bound
   * static-final handle itself.
   */
  public static MethodHandle pinnedHandle(String symbol, String sig, MethodType type) {
    if (symbol == null || type == null) {
      return null;
    }
    // Note [W288 FFI Condy Fast Binding]: one switch dispatch folds the
    // eligibility row (exact sig + linked handle), the handle lookup, and
    // the exact-type pin that used to cost two symbol switches (the
    // isUnsafeFastEligible gate, then preboundHandle) plus two mh.type()
    // reads. Identity against the row's canonical MethodType constant
    // first (condy/bootstrap sites carry that very instance), equals as
    // the fallback; verdict-identical to the composed gates above,
    // including null sig (constant.equals(null) is false, never throws).
    return switch (symbol) {
      case "abs" -> pinnedRow(ABS_HANDLE, SIG_INT32_TO_INT32, sig, type);
      case "labs" -> pinnedRow(LABS_HANDLE, SIG_INT64_TO_INT64, sig, type);
      case "llabs" -> pinnedRow(LLABS_HANDLE, SIG_INT64_TO_INT64, sig, type);
      case "fabs" -> pinnedRow(FABS_HANDLE, SIG_DOUBLE_TO_DOUBLE, sig, type);
      default -> null;
    };
  }

  /** One pinned row: linked handle + exact sig + exact type, else null. */
  private static MethodHandle pinnedRow(
      MethodHandle mh, String rowSig, String sig, MethodType type) {
    if (mh == null || !rowSig.equals(sig)) {
      return null;
    }
    MethodType mhType = mh.type();
    return (mhType == type || mhType.equals(type)) ? mh : null;
  }

  /**
   * Fail-closed eligibility gate for the pre-bound unsafe fast path.
   * See Note [Unsafe FFI fast path]. Only the four exact {@code (symbol, sig)}
   * rows with a linked handle, reached as {@code ccall unsafe static}
   * non-wrapper calls, are eligible; everything else answers {@code false}
   * so the caller keeps the {@link MallocOps} plan path bit-for-bit. Never
   * throws.
   */
  public static boolean isUnsafeFastEligible(
      String symbol, String sig, String safety, boolean dynamic, boolean wrapper) {
    if (dynamic || wrapper) {
      return false;
    }
    if (!"unsafe".equals(safety)) {
      return false;
    }
    if (symbol == null || sig == null) {
      return false;
    }
    // W279: switch-first replaces the isCriticalLeafSymbol set scan
    // (which allocates a toLowerCase copy per gate). Verdict-identical:
    // the four case labels below are exact CRITICAL_LEAF_SYMBOLS members
    // containing no deny substring and neither fd-ordering nor
    // heap-allocator shapes, and every other symbol refused there too.
    return switch (symbol) {
      case "abs" -> SIG_INT32_TO_INT32.equals(sig) && ABS_HANDLE != null;
      case "labs" -> SIG_INT64_TO_INT64.equals(sig) && LABS_HANDLE != null;
      case "llabs" -> SIG_INT64_TO_INT64.equals(sig) && LLABS_HANDLE != null;
      case "fabs" -> SIG_DOUBLE_TO_DOUBLE.equals(sig) && FABS_HANDLE != null;
      default -> false;
    };
  }

  /** Completed pre-bound unsafe fast calls (test observability). */
  public static long fastHits() {
    return FFI_HITS.sum();
  }

  private static IllegalStateException refused(String symbol) {
    return new IllegalStateException("REFUSED: unsafe fast path has no linked handle for " + symbol);
  }

  // ---------------------------------------------------------- P0 perf-parity
  // B3: cold diagnostic builders for the unsafe/verified-leaf fast path.
  // The hot leaves (abs/labs/llabs/fabs, invokeVerifiedLeaf0/1/2L,
  // resolveVerifiedLeaf) delegate their failure/key formatting here, so
  // the hot bodies carry zero invokedynamic string concatenation and stay
  // under the C2 325-byte inline budget (See Note [B3 Vec Spec Inline Budget]).
  // Messages are byte-identical to
  // the pre-B3 inline throws; no memory-ordering change.
  private static IllegalStateException coldFastFailed(String op, Throwable t) {
    return new IllegalStateException("FFI unsafe fast " + op + " failed: " + t, t);
  }

  private static IllegalStateException coldVerifiedLeafFailed(String symbol, Throwable t) {
    return new IllegalStateException("FFI verified leaf " + symbol + " failed: " + t, t);
  }

  private static String leafKey(String symbol, String sig) {
    return symbol + "\0" + sig;
  }

  /**
   * Zero-overhead {@code abs}: exact {@code (int)int critical(false)}
   * downcall, no boxing, no carrier. Throws {@code REFUSED} when unlinked.
   */
  public static int absFast(int x) {
    MethodHandle mh = ABS_HANDLE;
    if (mh == null) {
      throw refused("abs");
    }
    try {
      int r = (int) mh.invokeExact(x);
      FFI_HITS.increment();
      return r;
    } catch (Throwable t) {
      throw coldFastFailed("abs", t);
    }
  }

  /**
   * Zero-overhead {@code labs}: exact {@code (long)long critical(false)}
   * downcall. Throws {@code REFUSED} when unlinked.
   */
  public static long labsFast(long x) {
    MethodHandle mh = LABS_HANDLE;
    if (mh == null) {
      throw refused("labs");
    }
    try {
      long r = (long) mh.invokeExact(x);
      FFI_HITS.increment();
      return r;
    } catch (Throwable t) {
      throw coldFastFailed("labs", t);
    }
  }

  /**
   * Zero-overhead {@code llabs}: exact {@code (long)long critical(false)}
   * downcall. Throws {@code REFUSED} when unlinked.
   */
  public static long llabsFast(long x) {
    MethodHandle mh = LLABS_HANDLE;
    if (mh == null) {
      throw refused("llabs");
    }
    try {
      long r = (long) mh.invokeExact(x);
      FFI_HITS.increment();
      return r;
    } catch (Throwable t) {
      throw coldFastFailed("llabs", t);
    }
  }

  /**
   * Zero-overhead {@code fabs}: exact {@code (double)double critical(false)}
   * downcall. Throws {@code REFUSED} when unlinked.
   */
  public static double fabsFast(double x) {
    MethodHandle mh = FABS_HANDLE;
    if (mh == null) {
      throw refused("fabs");
    }
    try {
      double r = (double) mh.invokeExact(x);
      FFI_HITS.increment();
      return r;
    } catch (Throwable t) {
      throw coldFastFailed("fabs", t);
    }
  }

  /**
   * The exact pre-bound handle's type for {@code symbol} (condy-shape
   * introspection), or {@code null} when the symbol has no pre-bound row.
   */
  public static MethodType preboundType(String symbol) {
    MethodHandle mh = preboundHandle(symbol);
    return mh == null ? null : mh.type();
  }

  // -------------------------------------------- Verified user-leaf direct downcall

  /**
   * Note [Verified user-leaf direct downcall]: the pre-bound rows above
   * cover four libc leaves by name. Every other hot {@code ccall unsafe}
   * scalar leaf a program actually calls (including user-library helpers
   * compiled beside the benchmark) takes the same shape through the
   * general facility here, with zero name special-casing: eligibility is
   * the conjunction of a general lane rule (pure unboxed integer/word
   * lanes, arity {@code 0..6}, {@code void} or integer/word result) and
   * the plan's mechanically verified errno-free leaf bit (the same binary
   * proof {@link MallocOps#planIsVerifiedLeaf} reports: bounded
   * straight-line code, no calls, no syscalls, no globals, no {@code
   * errno}). The cached target is the plan's capture-free unboxed handle
   * ({@code (long x arity) -> long}), so the call runs with no carrier
   * segment, no errno publish/capture, and no per-call boxing — exactly
   * what the plan path's own verified-leaf branch ({@code
   * MallocOps#invokeForeignPlan1L} and siblings) invokes, minus the
   * per-call plan-shape checks.
   *
   * <p>Fail-closed contract (INV-FFI-001/002/003, INV-RTS-004):
   *
   * <ul>
   *   <li>Only {@code "unsafe"}: {@code "safe"} and {@code
   *       "interruptible"} stay on the {@link MallocOps} plan path with
   *       identical semantics (a safe call lowered as unsafe would skip
   *       the scheduler coordination its masking contract requires).</li>
   *   <li>Only static symbols: dynamic function pointers, upcall stubs,
   *       raw addresses ({@code <dynamic>}, {@code <wrapper>}, {@code
   *       &}-labels) and any wrapper label stay on the plan path.</li>
   *   <li>Only verified leaves: an unverified or unresolvable {@code
   *       (symbol, sig)} pair (including every disallowed/allowlisted-off
   *       state, which resolves to {@code null} inside {@link
   *       MallocOps#resolveDowncallPlan}) answers {@code null} here and
   *       the caller keeps the plan path bit-for-bit. The verifier never
   *       grants system-default or wrapper-fallback resolutions, so those
   *       lanes cannot take this path either.</li>
   *   <li>Lifetimes and roots are vacuous: every eligible lane is a pure
   *       unboxed scalar, so no {@code Addr}/segment crosses the call and
   *       no root registration or lifetime extension is needed. Masking
   *       is untouched (verified leaves never block, so no async-delivery
   *       point exists inside the call) and every caller still runs {@link
   *       MallocOps#checkPostCall} after the downcall, exactly like the
   *       {@code invokedynamic} sites the compiler emits.</li>
   *   <li>No new flags, no benchmark/symbol special-casing: the cache key
   *       is the full {@code (symbol, sig)} pair and the lane rule names
   *       no symbol at all.</li>
   * </ul>
   *
   * <p>Resolution ({@link #resolveVerifiedLeaf}) links once per {@code
   * (symbol, sig)} pair and caches the winner; the typed {@code
   * invokeVerifiedLeafNL} entries take the resolved handle, so a hot loop
   * holds one constant and pays zero map lookups per call. The gate
   * ({@link #isVerifiedLeafFast}) is for link-time decisions only: it
   * resolves through the same cached path.
   */
  private static final java.util.concurrent.ConcurrentHashMap<String, MethodHandle>
      VERIFIED_LEAF_CACHE = new java.util.concurrent.ConcurrentHashMap<>();

  /**
   * W283-s5b: single-entry memo in front of {@link #VERIFIED_LEAF_CACHE} --
   * an immutable {@code {symbol, sig, handle}} triple published through one
   * volatile reference. The hot link-time gate re-resolves the same pair on
   * every check, which used to allocate a fresh {@code leafKey} string and
   * probe the CHM per call; the memo hit costs one volatile read plus two
   * equals() (pointer-fast for the interned/pinned String instances call
   * sites carry). Pure hint: a miss or stale triple falls through to the
   * authoritative CHM, negatives are never memoized (a later library
   * registration must still link), and {@link #clearVerifiedLeafCache}
   * drops the memo with the cache so a shadowing library can never keep
   * serving the shadowed handle through it.
   */
  private static volatile Object[] lastVerifiedLeaf;

  private static final java.util.concurrent.atomic.LongAdder VERIFIED_HITS =
      new java.util.concurrent.atomic.LongAdder();
  private static final java.util.concurrent.atomic.LongAdder VERIFIED_MISSES =
      new java.util.concurrent.atomic.LongAdder();

  /**
   * Whether a rep is a pure integer/word lane eligible for the verified-leaf
   * direct path (the same closure {@link MallocOps} uses for its unboxed
   * fast path: all fixed-width and machine-word integer reps, signed and
   * unsigned). Pointer ({@code addr}, {@code unlifted}) and floating ({@code
   * float}, {@code double}) reps are never eligible.
   */
  private static boolean isIntegralWordRep(String rep) {
    return isNarrowIntWordRep(rep) || isWideIntWordRep(rep);
  }

  /** B3 cold split: fixed-width integer reps (first half of isIntegralWordRep). */
  private static boolean isNarrowIntWordRep(String rep) {
    return switch (rep) {
      case "int8", "word8", "int16", "word16", "int32", "word32", "int64", "word64" -> true;
      default -> false;
    };
  }

  /** B3 cold split: machine-word integer reps (second half of isIntegralWordRep). */
  private static boolean isWideIntWordRep(String rep) {
    return switch (rep) {
      case "int", "word", "long", "ulong", "size", "ssize" -> true;
      default -> false;
    };
  }

  /** Arity of a {@code "arg1,arg2->res"} signature, or {@code -1} when malformed. */
  private static int verifiedLeafArity(String sig) {
    int arrow = sig.indexOf("->");
    if (arrow < 0) {
      return -1;
    }
    String args = sig.substring(0, arrow).trim();
    if (args.isEmpty()) {
      return 0;
    }
    int n = 1;
    for (int i = 0; i < args.length(); i++) {
      if (args.charAt(i) == ',') {
        n++;
      }
    }
    return n;
  }

  /** Result rep of a {@code "args->res"} signature, or {@code null} when malformed. */
  private static String verifiedLeafResult(String sig) {
    int arrow = sig.indexOf("->");
    if (arrow < 0) {
      return null;
    }
    String res = sig.substring(arrow + 2).trim();
    return res.isEmpty() ? null : res;
  }

  /** Argument reps of a {@code "args->res"} signature, or {@code null} when malformed. */
  private static String[] verifiedLeafArgs(String sig, int arity) {
    int arrow = sig.indexOf("->");
    if (arrow < 0) {
      return null;
    }
    String args = sig.substring(0, arrow).trim();
    if (arity == 0) {
      return args.isEmpty() ? new String[0] : null;
    }
    if (args.isEmpty()) {
      return null;
    }
    String[] reps = args.split(",", -1);
    if (reps.length != arity) {
      return null;
    }
    for (int i = 0; i < reps.length; i++) {
      reps[i] = reps[i].trim();
      if (reps[i].isEmpty()) {
        return null;
      }
    }
    return reps;
  }

  /**
   * Fail-closed link-time gate for the verified user-leaf direct path. See
   * Note [Verified user-leaf direct downcall]. Never throws.
   */
  public static boolean isVerifiedLeafFast(
      String symbol, String sig, String safety, boolean dynamic, boolean wrapper) {
    if (dynamic || wrapper) {
      return false;
    }
    if (!"unsafe".equals(safety)) {
      return false;
    }
    if (symbol == null || symbol.isEmpty() || sig == null) {
      return false;
    }
    return resolveVerifiedLeaf(symbol, sig) != null;
  }

  /**
   * The cached capture-free unboxed handle ({@code (long x arity) -> long})
   * for a general verified user leaf, or {@code null} when the {@code
   * (symbol, sig)} pair is not eligible (malformed signature, non-integral
   * lane, unverified or unresolvable symbol). Links once per pair through
   * {@link MallocOps#resolveDowncallPlan} and caches the winner; later
   * resolutions of the same pair cost one map lookup. Never throws: any
   * refusal surfaces as {@code null} so the caller keeps the plan path.
   */
  public static MethodHandle resolveVerifiedLeaf(String symbol, String sig) {
    if (symbol == null || symbol.isEmpty() || sig == null) {
      VERIFIED_MISSES.increment();
      return null;
    }
    // W283-s5b memo hit: no leafKey allocation, no CHM probe.
    Object[] memo = lastVerifiedLeaf;
    if (memo != null && symbol.equals(memo[0]) && sig.equals(memo[1])) {
      VERIFIED_HITS.increment();
      return (MethodHandle) memo[2];
    }
    String key = leafKey(symbol, sig);
    MethodHandle hit = VERIFIED_LEAF_CACHE.get(key);
    if (hit != null) {
      lastVerifiedLeaf = new Object[] {symbol, sig, hit};
      VERIFIED_HITS.increment();
      return hit;
    }
    // See Note [Verified user-leaf direct downcall].
    MethodHandle linked = linkVerifiedLeaf(symbol, sig);
    if (linked != null) {
      MethodHandle raced = VERIFIED_LEAF_CACHE.putIfAbsent(key, linked);
      MethodHandle winner = raced != null ? raced : linked;
      lastVerifiedLeaf = new Object[] {symbol, sig, winner};
      VERIFIED_HITS.increment();
      return winner;
    }
    VERIFIED_MISSES.increment();
    return null;
  }

  /** Uncached link behind {@link #resolveVerifiedLeaf}. Never throws. */
  private static MethodHandle linkVerifiedLeaf(String symbol, String sig) {
    int arity;
    String res;
    String[] args;
    try {
      arity = verifiedLeafArity(sig);
      if (arity < 0 || arity > 6) {
        return null;
      }
      res = verifiedLeafResult(sig);
      if (res == null || (!"void".equals(res) && !isIntegralWordRep(res))) {
        return null;
      }
      args = verifiedLeafArgs(sig, arity);
      if (args == null) {
        return null;
      }
      for (String a : args) {
        if (!isIntegralWordRep(a)) {
          return null;
        }
      }
    } catch (RuntimeException ignored) {
      return null;
    }
    Object plan;
    try {
      plan = MallocOps.resolveDowncallPlan(symbol, sig);
    } catch (RuntimeException ignored) {
      return null;
    }
    if (plan == null || !MallocOps.planIsVerifiedLeaf(plan)) {
      return null;
    }
    try {
      return MallocOps.planLeafHandle(plan, arity);
    } catch (RuntimeException ignored) {
      return null;
    }
  }

  /**
   * B3: drop every cached verified-leaf handle. The cache derives from {@link
   * MallocOps#resolveDowncallPlan}, so every library-set change that flushes
   * the plan cache flushes this one too (the {@code DOWNCALL_PLANS.clear()}
   * sites in {@code registerEmbeddedLibrary}/{@code addTestLookupForCheck}/
   * {@code removeTestLookupForCheck}): a shadowing library must never keep
   * serving the shadowed binary's handle. Export-table-only flushes (which
   * leave the library set unchanged) need not call. Never throws.
   */
  static void clearVerifiedLeafCache() {
    VERIFIED_LEAF_CACHE.clear();
    // W283-s5b: the memo is a window into the cache; it must not outlive it.
    lastVerifiedLeaf = null;
    // Note [W288 FFI Condy Fast Binding]: the FfiDowncallBootstrap site
    // memo derives from the same resolved plans; drop it with the flush.
    FfiDowncallBootstrap.clearPlanSiteMemo();
  }

  /** Test seam (B3): cached verified-leaf entries (invalidation observable). */
  static int verifiedLeafCacheSizeForTest() {
    return VERIFIED_LEAF_CACHE.size();
  }

  /** Resolved verified-leaf direct calls (test observability). */
  public static long verifiedLeafHits() {
    return VERIFIED_HITS.sum();
  }

  /** Declined verified-leaf resolutions (test observability). */
  public static long verifiedLeafMisses() {
    return VERIFIED_MISSES.sum();
  }

  /** Reset verified-leaf counters (tests only). */
  public static void resetVerifiedLeafCountersForTest() {
    VERIFIED_HITS.reset();
    VERIFIED_MISSES.reset();
  }

  private static IllegalStateException noVerifiedLeaf(String symbol, String sig) {
    return new IllegalStateException("REFUSED: no verified-leaf handle for " + symbol + " :: " + sig);
  }

  /**
   * Zero-overhead verified-leaf call over a resolved handle: exact {@code
   * ()long} downcall, no boxing, no carrier. Throws {@code REFUSED} when
   * the handle is {@code null}.
   */
  public static long invokeVerifiedLeaf0L(MethodHandle h, String symbol, String sig) {
    if (h == null) {
      throw noVerifiedLeaf(symbol, sig);
    }
    try {
      long r = (long) h.invokeExact();
      VERIFIED_HITS.increment();
      return r;
    } catch (Throwable t) {
      throw coldVerifiedLeafFailed(symbol, t);
    }
  }

  /**
   * Zero-overhead verified-leaf call over a resolved handle: exact {@code
   * (long)long} downcall. Throws {@code REFUSED} when {@code null}.
   */
  public static long invokeVerifiedLeaf1L(MethodHandle h, String symbol, String sig, long a0) {
    if (h == null) {
      throw noVerifiedLeaf(symbol, sig);
    }
    try {
      long r = (long) h.invokeExact(a0);
      VERIFIED_HITS.increment();
      return r;
    } catch (Throwable t) {
      throw coldVerifiedLeafFailed(symbol, t);
    }
  }

  /**
   * Zero-overhead verified-leaf call over a resolved handle: exact {@code
   * (long,long)long} downcall. Throws {@code REFUSED} when {@code null}.
   */
  public static long invokeVerifiedLeaf2L(
      MethodHandle h, String symbol, String sig, long a0, long a1) {
    if (h == null) {
      throw noVerifiedLeaf(symbol, sig);
    }
    try {
      long r = (long) h.invokeExact(a0, a1);
      VERIFIED_HITS.increment();
      return r;
    } catch (Throwable t) {
      throw coldVerifiedLeafFailed(symbol, t);
    }
  }

  // ---------------------------------------------------------- ForeignPtr fast path

  private static final java.util.concurrent.atomic.LongAdder FPTR_HITS =
      new java.util.concurrent.atomic.LongAdder();
  private static final java.util.concurrent.atomic.LongAdder FPTR_MISSES =
      new java.util.concurrent.atomic.LongAdder();

  /**
   * Fast-path {@code $waddForeignPtrConcFinalizer}: the {@link
   * ForeignPtrOps#addConcFinalizer} single-CAS install with hit/miss
   * accounting. {@link Abi#RETURN} counts a fast hit; {@link
   * ForeignPtrOps#FALLBACK} (or any other status) counts a miss so the caller
   * falls through to the worker body with identical semantics. Registers
   * match the wrapped call exactly.
   */
  public static int addConcFinalizerFast(
      Fiber f,
      Object contentsOrFp,
      Object fin,
      Info fpInfo,
      Info plainInfo,
      Info mallocInfo,
      Info haskInfo,
      Info noFinInfo,
      Info cFinInfo,
      Info consInfo,
      Object nilStatic,
      Object unitStatic,
      Object noFinStatic) {
    int st =
        ForeignPtrOps.addConcFinalizer(
            f,
            contentsOrFp,
            fin,
            fpInfo,
            plainInfo,
            mallocInfo,
            haskInfo,
            noFinInfo,
            cFinInfo,
            consInfo,
            nilStatic,
            unitStatic,
            noFinStatic);
    if (st == Abi.RETURN) {
      FPTR_HITS.increment();
    } else {
      FPTR_MISSES.increment();
    }
    return st;
  }

  /** Completed ForeignPtr fast installs (test observability). */
  public static long foreignPtrFastHits() {
    return FPTR_HITS.sum();
  }

  /** ForeignPtr installs declined to the worker body (test observability). */
  public static long foreignPtrFastMisses() {
    return FPTR_MISSES.sum();
  }

  /** Reset ForeignPtr counters (tests only). */
  public static void resetForeignPtrCountersForTest() {
    FPTR_HITS.reset();
    FPTR_MISSES.reset();
  }
}
