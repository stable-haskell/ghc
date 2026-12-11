// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

/**
 * JVM-native fast path for {@code ghc-internal:GHC.Internal.ForeignPtr} Haskell-finalizer
 * plumbing (WO-W34AX): the {@code $waddForeignPtrConcFinalizer} worker installs the finalizer
 * list through a lazy {@code atomicModifyMutVar2#} (selector thunk plus result pair per call)
 * even though the update function is total on the shapes that reach it. This lane performs the
 * same update with one raw CAS — no selector, no pair — and the same {@code mkWeak#} claim,
 * preserving the exact {@code ForeignPtrContents} representation, LIFO order, mixing refusal,
 * and drain-once idempotence. Any shape doubt falls back to the unmodified worker body.
 *
 * <p>Shape contract (mirrors the pinned {@code $waddForeignPtrConcFinalizer} case tree):
 * contents must be a {@code PlainForeignPtr} (keyed on its own {@link MutVar}) or a {@code
 * MallocPtr} (keyed on its non-cell field) constructor; the cell must already hold a {@code
 * NoFinalizers} or {@code HaskellFinalizers} constructor (never a thunk, never {@code
 * CFinalizers}, which the worker reports through {@code noMixingError}). The new list is
 * fully built before the single CAS; a lost race falls back so the normal body runs its own
 * retry loop (no duplicated spinning here).
 */
public final class ForeignPtrOps {
  private ForeignPtrOps() {}

  /** The worker body must run instead: caller falls through to the unmodified body. */
  public static final int FALLBACK = -1;

  private static final byte[] REPS_RR = new byte[] {Abi.REP_REF, Abi.REP_REF};

  static final Info DRAIN_FUN =
      Info.blockWithFormal(DrainCode.CODE, 0, Abi.FUNCTION, "<foreignptr-drain>", 0, 2, 3, 0, 0);
  static final Info DRAIN_PAP_DESC = Pap.descriptor("<foreignptr-drain-pap>");

  /**
   * Note [ForeignPtr shared drain environment]
   *
   * <p>The death-time {@link DrainEnv} is a pure function of six link-time
   * constants (three constructor identities plus three canonical statics):
   * every install from one call site passes the identical tuple, so every
   * install would allocate an identical immutable carrier. This one-entry
   * identity-keyed cache shares the winner across installs with any program
   * shape (no benchmark, symbol, or constant special-casing: the key is the
   * full six-tuple, compared by reference).
   *
   * <p>Sharing is sound because {@link DrainEnv} is deeply immutable (all
   * fields final; only the drain reads them) and the holder is published
   * through a volatile: a hit returns an environment whose six fields are
   * reference-identical to the caller's, so the drain observes exactly the
   * constants it would have captured in a fresh carrier. A miss allocates
   * exactly as before. Concurrent misses each build their own carrier and
   * the last publication wins; every caller uses its own freshly built (or
   * freshly hit) value, so no caller can observe another program's
   * constants. A stale entry across unit tests simply misses (synthetic
   * descriptors are distinct objects) and can be dropped with {@link
   * #resetCacheForTest}.
   */
  private static final class EnvCache {
    final Info haskInfo;
    final Info noFinInfo;
    final Info cFinInfo;
    final Object nilStatic;
    final Object unitStatic;
    final Object noFinStatic;
    final DrainEnv env;

    EnvCache(
        Info haskInfo,
        Info noFinInfo,
        Info cFinInfo,
        Object nilStatic,
        Object unitStatic,
        Object noFinStatic,
        DrainEnv env) {
      this.haskInfo = haskInfo;
      this.noFinInfo = noFinInfo;
      this.cFinInfo = cFinInfo;
      this.nilStatic = nilStatic;
      this.unitStatic = unitStatic;
      this.noFinStatic = noFinStatic;
      this.env = env;
    }

    boolean matches(
        Info haskInfo,
        Info noFinInfo,
        Info cFinInfo,
        Object nilStatic,
        Object unitStatic,
        Object noFinStatic) {
      return haskInfo == this.haskInfo
          && noFinInfo == this.noFinInfo
          && cFinInfo == this.cFinInfo
          && nilStatic == this.nilStatic
          && unitStatic == this.unitStatic
          && noFinStatic == this.noFinStatic;
    }
  }

  /** Last shared environment (See Note [ForeignPtr shared drain environment]). */
  private static volatile EnvCache envCache;

  /**
   * Answer the shared drain environment for this six-tuple, allocating and
   * publishing on a miss. Call only with non-null constants (the caller
   * null-checks up front and declines to the worker body otherwise).
   */
  private static DrainEnv sharedEnv(
      Info haskInfo,
      Info noFinInfo,
      Info cFinInfo,
      Object nilStatic,
      Object unitStatic,
      Object noFinStatic) {
    EnvCache c = envCache;
    if (c != null
        && c.matches(haskInfo, noFinInfo, cFinInfo, nilStatic, unitStatic, noFinStatic)) {
      return c.env;
    }
    DrainEnv env = new DrainEnv(haskInfo, noFinInfo, cFinInfo, nilStatic, unitStatic, noFinStatic);
    envCache = new EnvCache(haskInfo, noFinInfo, cFinInfo, nilStatic, unitStatic, noFinStatic, env);
    return env;
  }

  /** Test isolation: drop the shared environment so synthetic descriptors never linger. */
  static void resetCacheForTest() {
    envCache = null;
  }

  /**
   * Best-effort synchronous-elision telemetry for the single-finalizer drain
   * (See Note [ForeignPtr single-finalizer synchronous elision]): incremented
   * exactly on the elided path, never read by production logic. Exact under
   * single-threaded tests; concurrent drains may lose increments (a plain
   * volatile long with no CAS, so the telemetry never slows the elided path
   * it measures). Never a correctness input.
   */
  private static volatile long syncElisions;

  /** Synchronous single-drain elisions so far (test observable). */
  static long syncElisionsForTest() {
    return syncElisions;
  }

  /** Reset the elision telemetry (test isolation). */
  static void resetSyncElisionsForTest() {
    syncElisions = 0;
  }

  /**
   * Note [ForeignPtr constant drain Pap]
   *
   * <p>The drain action captures exactly two references under the constant
   * descriptor ({@link #DRAIN_PAP_DESC}, {@link #DRAIN_FUN}, {@link #REPS_RR}):
   * a flat {@code R2} by construction. The validating {@link Pap#ofR2}
   * entry re-proves those constants on every install (descriptor/kind
   * checks plus the flat-pap toggle read); the proof below runs once and
   * the hot path constructs the flat carrier directly, keeping the
   * validating entry only for the toggle-off state (which takes the boxed
   * {@code ofN} lane there, exactly as before). The flat carrier is
   * self-describing ({@code R2.info()} derives from the entry and
   * {@code argReps()} is the canonical two-reference mask), so the passed
   * descriptor and reps are validated-but-discarded on both paths: the two
   * constructions are the same Pap. Any future descriptor or entry change
   * trips the equivalence leg in the B2 check, which compares both
   * constructions field for field.
   */
  private static Pap drainPap(DrainEnv env, MutVar mv) {
    if (Pap.isFlatPapEnabled()) {
      return new Pap.R2(DRAIN_FUN, env, mv, 1);
    }
    return Pap.ofR2(DRAIN_PAP_DESC, DRAIN_FUN, env, mv, REPS_RR, 1);
  }

  /** Test seam: the constant drain-Pap construction (See Note [ForeignPtr constant drain Pap]). */
  static Pap drainPapForTest(DrainEnv env, MutVar mv) {
    return drainPap(env, mv);
  }

  /** Whether the shared environment is currently cached (test observable). */
  static boolean hasCachedEnvForTest(
      Info haskInfo,
      Info noFinInfo,
      Info cFinInfo,
      Object nilStatic,
      Object unitStatic,
      Object noFinStatic) {
    EnvCache c = envCache;
    return c != null && c.matches(haskInfo, noFinInfo, cFinInfo, nilStatic, unitStatic, noFinStatic);
  }

  /**
   * B3: shared cold-arg refusal prologue for the single and chained installs.
   * The thirteen null checks ride one branch-only outline so both entries
   * stay under the C2 inline budget. Every arm is a side-effect-free null
   * test answering {@link #FALLBACK} with registers untouched, so the
   * relative order against the callers' remaining checks is unobservable;
   * C2 re-inlines this predicate at each caller.
   */
  private static boolean installArgsValid(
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
    return f != null
        && contentsOrFp != null
        && fin != null
        && fpInfo != null
        && plainInfo != null
        && mallocInfo != null
        && haskInfo != null
        && noFinInfo != null
        && cFinInfo != null
        && consInfo != null
        && nilStatic != null
        && unitStatic != null
        && noFinStatic != null;
  }

  /**
   * Fast {@code $waddForeignPtrConcFinalizer}: prepend {@code fin} to the finalizer list with
   * one CAS and claim the drain weak. Returns the {@code mkWeak#} dispatcher status on
   * success (registers match the normal path: {@code r[0]} holds the new weak); {@link
   * #FALLBACK} with registers untouched on any shape doubt or lost race.
   */
  public static int addConcFinalizer(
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
    if (!installArgsValid(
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
        noFinStatic)) {
      return FALLBACK;
    }
    // Cold shape work lives out of line (Wave 29Y cold-outline precedent) so this entry
    // stays under C2's FreqInlineSize at its single call site. The resolution
    // answers the contents constructor with zero allocation (P2 remediation:
    // the old two-slot scratch array is gone); the cell/key split below is
    // branch-only over the existing shape helpers.
    Con contents = resolveContents(contentsOrFp, fpInfo, plainInfo, mallocInfo);
    if (contents == null) {
      return FALLBACK;
    }
    MutVar mv = singleMutVarCell(contents);
    if (mv == null) {
      return FALLBACK;
    }
    // PlainForeignPtr keys on its own cell (a MutVar: a heap value by
    // construction, no re-validation needed below); MallocPtr keys on its
    // non-cell field — exactly the old resolveCell contract, minus the array.
    // A non-heap exotic in the MallocPtr branch declines to the worker body,
    // which raises the same refusal the validating entry would (the worker
    // re-walks to its own mkWeak# claim); well-formed contents only carry
    // heap references there.
    final boolean isPlain = contents.info == plainInfo;
    Object key = isPlain ? (Object) mv : nonCellField(contents, mv);
    if (key == null || (!isPlain && !Weak.isHeapValue(key))) {
      return FALLBACK;
    }
    // The drain value rides the same validating entry the worker body would
    // claim: a non-heap canonical unit declines there too (same end-to-end
    // refusal once the worker re-runs the claim).
    if (!Weak.isHeapValue(unitStatic)) {
      return FALLBACK;
    }
    Object cur = mv.read();
    Con oldList = resolveOldList(cur, noFinInfo, haskInfo, nilStatic);
    if (oldList == null) {
      return FALLBACK;
    }
    // Fully built before the single CAS: after it commits, nothing below may fail.
    Con newList = new Con.R2(consInfo, fin, oldList);
    Con newVal = new Con.R1(haskInfo, newList);
    // The drain action is a freshly built Pap (callable by construction), and
    // the key/value shapes above are proven heap values, so the claim below
    // skips the validating entry's re-checks without changing any refusal.
    DrainEnv env = sharedEnv(haskInfo, noFinInfo, cFinInfo, nilStatic, unitStatic, noFinStatic);
    // See Note [ForeignPtr constant drain Pap].
    Pap drain;
    try {
      drain = drainPap(env, mv);
    } catch (RuntimeException refused) {
      return FALLBACK;
    }
    if (!mv.cas(cur, newVal)) {
      return FALLBACK;
    }
    int st = Weak.mkProven(f, key, unitStatic, drain);
    if (st == Abi.RETURN) {
      chargeInstall(f, haskInfo, consInfo);
    }
    return st;
  }

  /**
   * Cold contents resolution (Wave 34AX, P2 remediation): wrapper/contents shape walk.
   * Answers the contents constructor itself with zero allocation (the old two-slot
   * scratch array is gone; the caller splits cell/key branch-only), or null when the
   * worker body must run instead. Out of line so {@link #addConcFinalizer} keeps its
   * inline budget; the wide-constructor scan rides its own outline below.
   */
  private static Con resolveContents(
      Object contentsOrFp, Info fpInfo, Info plainInfo, Info mallocInfo) {
    if (!(contentsOrFp instanceof Con fpCon)) {
      // Unevaluated value: the worker body forces it first. Stay out of the way.
      return null;
    }
    Con cc = fpCon;
    if (cc.info == fpInfo) {
      // Wrapper entry (the full ForeignPtr): find the contents constructor field.
      Con found = null;
      if (cc instanceof Con.R1 r1 && isContents(r1.r0, plainInfo, mallocInfo)) {
        found = (Con) r1.r0;
      } else if (cc instanceof Con.R2 r2) {
        if (isContents(r2.r0, plainInfo, mallocInfo) && !isContents(r2.r1, plainInfo, mallocInfo)) {
          found = (Con) r2.r0;
        } else if (isContents(r2.r1, plainInfo, mallocInfo)
            && !isContents(r2.r0, plainInfo, mallocInfo)) {
          found = (Con) r2.r1;
        }
      } else if (cc instanceof Con.ConN cn) {
        // Null covers both "no contents field" and "two contents fields"
        // (ambiguous): the old inline walk declined both to the worker body.
        found = findContentsInN(cn, plainInfo, mallocInfo);
      }
      if (found == null) {
        return null;
      }
      cc = found;
    }
    if (cc.info == plainInfo || cc.info == mallocInfo) {
      return cc;
    }
    return null;
  }

  /**
   * Wide-constructor scan outline for {@link #resolveContents}: the single contents
   * field of a {@code ConN} wrapper, or null when there is none or two (ambiguous).
   * The old inline walk declined both shapes to the worker body; this keeps the
   * same contract while the hot entry stays under the inline budget.
   */
  private static Con findContentsInN(Con.ConN cn, Info plainInfo, Info mallocInfo) {
    Con found = null;
    for (int i = 0, n = cn.refCount(); i < n; i++) {
      if (isContents(cn.r(i), plainInfo, mallocInfo)) {
        if (found != null) {
          return null;
        }
        found = (Con) cn.r(i);
      }
    }
    return found;
  }

  /**
   * Cold list resolution (Wave 34AX): maps the cell contents to the finalizer list to extend.
   * Answers the list or null when the worker body must run instead (unevaluated cell, lazy
   * spine, or {@code CFinalizers}, where the worker raises {@code noMixingError}).
   */
  private static Con resolveOldList(Object cur, Info noFinInfo, Info haskInfo, Object nilStatic) {
    if (!(cur instanceof Con curCon)) {
      // Unevaluated or foreign cell contents: the worker body evaluates first.
      return null;
    }
    if (curCon.info == noFinInfo) {
      return nilStatic instanceof Con nil ? nil : null;
    }
    if (curCon.info == haskInfo) {
      Object oldList = singleRefField(curCon);
      // A lazy spine from an older lazy install must be forced by the worker body.
      return oldList instanceof Con list ? list : null;
    }
    // CFinalizers (the worker raises noMixingError) or anything else: decline.
    return null;
  }

  /**
   * Note [ForeignPtr chained install]
   *
   * <p>Programs that attach several Haskell finalizers to one {@code
   * ForeignPtr} pay one CAS, one weak claim, and one nursery charge per
   * install through {@link #addConcFinalizer}. The chained entry below
   * installs a whole array at once with a single CAS, a single weak claim,
   * and a single summed charge: the list is built head-first in order, so
   * the committed cell is identical to running the single installs in
   * sequence (last-installed runs first, LIFO drain, drain-once
   * idempotence, mixing refusal, and the canonical-unit publish are all
   * unchanged). Any shape doubt (null fiber, null or empty array, count
   * mismatch, non-heap unit, unproven contents, lazy or mixed cell, lost
   * race) declines with {@link #FALLBACK} and registers untouched, so the
   * caller falls through to the sequential worker loop with identical
   * semantics. It is 100% general-purpose: the key is the caller's own
   * array, never a symbol or constant.
   *
   * <p>Best-effort chained-install telemetry ({@link
   * #chainedInstallsForTest}): incremented exactly on the committed path,
   * never read by production logic. Exact under single-threaded tests;
   * concurrent installs may lose increments (a plain volatile long with no
   * CAS, so the telemetry never slows the path it measures). Never a
   * correctness input.
   */
  private static volatile long chainedInstalls;

  /** Committed chained installs so far (test observable). */
  static long chainedInstallsForTest() {
    return chainedInstalls;
  }

  /** Reset the chained-install telemetry (test isolation). */
  static void resetChainedInstallsForTest() {
    chainedInstalls = 0;
  }

  /**
   * B3: chained-install array/count refusal outline (companion to {@link
   * #installArgsValid}: the shared prologue already null-checked the array,
   * so the length dereference here is safe). Pure bounds and element tests
   * answering {@code false} (the caller maps to {@link #FALLBACK} with
   * registers untouched), so the relative order against the remaining checks
   * is unobservable; C2 re-inlines this predicate at its one caller, keeping
   * the chained entry under the inline budget.
   */
  private static boolean chainedArgsValid(Object[] fins, int count) {
    if (count <= 0 || count > fins.length) {
      return false;
    }
    for (int i = 0; i < count; i++) {
      if (fins[i] == null) {
        return false;
      }
    }
    return true;
  }

  /**
   * Fast chained {@code $waddForeignPtrConcFinalizer}: prepend every entry
   * of {@code fins[0..count)} to the finalizer list with one CAS and one
   * weak claim (See Note [ForeignPtr chained install]). Returns the {@code
   * mkWeak#} dispatcher status on success (registers match the single path:
   * {@code r[0]} holds the new weak); {@link #FALLBACK} with registers
   * untouched on any shape doubt or lost race.
   */
  public static int addConcFinalizersChained(
      Fiber f,
      Object contentsOrFp,
      Object[] fins,
      int count,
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
    // B3: the shared prologue null-checks the array itself in the fin slot
    // (pure null checks: order against the count bounds below is
    // unobservable, every arm answers FALLBACK with registers untouched).
    if (!installArgsValid(
        f,
        contentsOrFp,
        fins,
        fpInfo,
        plainInfo,
        mallocInfo,
        haskInfo,
        noFinInfo,
        cFinInfo,
        consInfo,
        nilStatic,
        unitStatic,
        noFinStatic)) {
      return FALLBACK;
    }
    if (!chainedArgsValid(fins, count)) {
      return FALLBACK;
    }
    Con contents = resolveContents(contentsOrFp, fpInfo, plainInfo, mallocInfo);
    if (contents == null) {
      return FALLBACK;
    }
    MutVar mv = singleMutVarCell(contents);
    if (mv == null) {
      return FALLBACK;
    }
    final boolean isPlain = contents.info == plainInfo;
    Object key = isPlain ? (Object) mv : nonCellField(contents, mv);
    if (key == null || (!isPlain && !Weak.isHeapValue(key))) {
      return FALLBACK;
    }
    if (!Weak.isHeapValue(unitStatic)) {
      return FALLBACK;
    }
    Object cur = mv.read();
    Con oldList = resolveOldList(cur, noFinInfo, haskInfo, nilStatic);
    if (oldList == null) {
      return FALLBACK;
    }
    // Fully built before the single CAS: after it commits, nothing below may fail.
    // See Note [ForeignPtr chained install].
    Con newList = oldList;
    for (int i = 0; i < count; i++) {
      newList = new Con.R2(consInfo, fins[i], newList);
    }
    Con newVal = new Con.R1(haskInfo, newList);
    DrainEnv env = sharedEnv(haskInfo, noFinInfo, cFinInfo, nilStatic, unitStatic, noFinStatic);
    // See Note [ForeignPtr constant drain Pap].
    Pap drain;
    try {
      drain = drainPap(env, mv);
    } catch (RuntimeException refused) {
      return FALLBACK;
    }
    if (!mv.cas(cur, newVal)) {
      return FALLBACK;
    }
    int st = Weak.mkProven(f, key, unitStatic, drain);
    if (st == Abi.RETURN) {
      chargeInstall(f, haskInfo, consInfo, count);
      chainedInstalls++;
    }
    return st;
  }

  /**
   * Best-effort nursery charge mirroring the worker body (TimeoutOps precedent): two
   * constructor words for the list cell plus the finalizer wrapper. Never fails the install.
   */
  private static void chargeInstall(Fiber f, Info haskInfo, Info consInfo) {
    chargeInstall(f, haskInfo, consInfo, 1);
  }

  /**
   * Best-effort nursery charge for {@code count} chained installs (See Note
   * [ForeignPtr chained install] for the single-CAS discipline): one wrapper
   * plus one list cell per finalizer, charged once. Never fails the install.
   */
  private static void chargeInstall(Fiber f, Info haskInfo, Info consInfo, int count) {
    try {
      long words =
          (long) HeapClosureOps.constructorSizeWords(haskInfo)
              + (long) count * (long) HeapClosureOps.constructorSizeWords(consInfo);
      AllocationCharge.chargeAfterSuccess(f, 8L * words);
    } catch (RuntimeException ignored) {
      // Best-effort only (synthetic test descriptors may refuse the size query).
    }
  }

  /** Whether the value is a finalizer-contents constructor of either shape. */
  private static boolean isContents(Object v, Info plainInfo, Info mallocInfo) {
    return v instanceof Con cc && (cc.info == plainInfo || cc.info == mallocInfo);
  }

  /** The single {@link MutVar} reference field of a contents constructor, or null. */
  private static MutVar singleMutVarCell(Con cc) {
    if (cc instanceof Con.R1 r1) {
      return r1.r0 instanceof MutVar mv ? mv : null;
    }
    if (cc instanceof Con.W1R1 w) {
      return w.r0 instanceof MutVar mv ? mv : null;
    }
    if (cc instanceof Con.R2 r2) {
      MutVar a = r2.r0 instanceof MutVar mv ? mv : null;
      MutVar b = r2.r1 instanceof MutVar mv ? mv : null;
      if (a != null && b == null) {
        return a;
      }
      if (a == null && b != null) {
        return b;
      }
      return null;
    }
    if (cc instanceof Con.ConN cn) {
      MutVar found = null;
      for (int i = 0, n = cn.refCount(); i < n; i++) {
        if (cn.r(i) instanceof MutVar mv) {
          if (found != null) {
            return null;
          }
          found = mv;
        }
      }
      return found;
    }
    return null;
  }

  /** The single reference field of a one-field constructor, or null. */
  private static Object singleRefField(Con cc) {
    if (cc instanceof Con.R1 r1) {
      return r1.r0;
    }
    if (cc instanceof Con.ConN cn && cn.refCount() == 1) {
      return cn.r(0);
    }
    return null;
  }

  /** The first reference field that is not the cell, or null when there is none. */
  private static Object nonCellField(Con cc, MutVar cell) {
    if (cc instanceof Con.R1 r1) {
      return r1.r0 != cell ? r1.r0 : null;
    }
    if (cc instanceof Con.W1R1 w) {
      return w.r0 != cell ? w.r0 : null;
    }
    if (cc instanceof Con.R2 r2) {
      if (r2.r0 != cell) {
        return r2.r0;
      }
      if (r2.r1 != cell) {
        return r2.r1;
      }
      return null;
    }
    if (cc instanceof Con.ConN cn) {
      for (int i = 0, n = cn.refCount(); i < n; i++) {
        if (cn.r(i) != cell) {
          return cn.r(i);
        }
      }
    }
    return null;
  }

  /**
   * Death-time environment captured by every fast-path drain action: the constructor
   * identities plus the shared nullary values the drain case tree needs. A plain heap
   * carrier, never exposed to Haskell code (only the drain reads it), so it is an
   * administrative (non-semantic) root under INV-HEAP-002.
   */
  static final class DrainEnv {
    final Info haskInfo;
    final Info noFinInfo;
    final Info cFinInfo;
    final Object nilStatic;
    final Object unitStatic;
    final Object noFinStatic;

    DrainEnv(
        Info haskInfo,
        Info noFinInfo,
        Info cFinInfo,
        Object nilStatic,
        Object unitStatic,
        Object noFinStatic) {
      this.haskInfo = haskInfo;
      this.noFinInfo = noFinInfo;
      this.cFinInfo = cFinInfo;
      this.nilStatic = nilStatic;
      this.unitStatic = unitStatic;
      this.noFinStatic = noFinStatic;
    }
  }

  /**
   * The fast-path weak-finalizer action (Wave 34AX): bit-for-bit the pinned {@code sat5} drain
   * — atomically swap the cell back to {@code NoFinalizers} (whoever wins runs the list once;
   * every loser is a clean no-op), then sequence {@code HaskellFinalizers} through the shared
   * sequence loop, claim a {@code CFinalizers} weak exactly once, or stop on an empty cell.
   * A single-cons list whose tail is the canonical nil skips the loop setup and enters the
   * head directly under a minimal resume that publishes the canonical unit. Entered once
   * per weak death with {@code (env, mutvar)} captured; never entered, never
   * resolved at install time.
   *
   * <p>Note [ForeignPtr already-drained read]: a repeat drain of an already-drained cell
   * (the GC-death shape after an explicit finalize, or any second drain) answers the
   * canonical unit from one acquire read, without the volatile read-modify-write. The
   * skipped write is a value no-op (the cell already holds {@code NoFinalizers}), so the
   * outcome, registers, and stack effects are identical to the {@code NoFinalizers} arm
   * of {@link #drainCase}: drain-once, idempotence, LIFO order, and every fault are
   * unchanged. The read runs after the environment/cell checks, so a lost environment
   * or a non-{@code MutVar} cell still faults exactly as before, and any other cell
   * shape (thunk, {@code HaskellFinalizers}, {@code CFinalizers}, unknown) keeps the
   * atomic-claim path below.
   *
   * <p>Note [ForeignPtr single-finalizer synchronous elision]
   *
   * <p>The single-head arm pushes the resume before entering the head: the
   * resume must already be in place when the head suspends (ENTER/CONTINUE).
   * When the head completes synchronously ({@link Apply#applyVoid} answers
   * RETURN), the pushed frame is still the intact top at the exact post-push
   * depth, the async/alloc-limit/fuel gates are open (the same {@link
   * Apply#drainGateOpen} plus fuel discipline {@link KeepAlive}'s Wave 30G
   * inline path relies on), and the head's net stack effect is zero, the
   * drain pops its own two slots inline, publishes the canonical unit,
   * accounts one fuel step, and answers RETURN — exactly what {@code
   * DRAIN_SINGLE_RESUME} would do on the next dispatcher step (pop the
   * resume, pop the environment pushed here, publish the unit). The
   * environment needs no re-validation on this path: it is the {@code
   * DrainEnv} local validated at method entry, and the depth/top checks
   * prove no intervening push replaced the slots (the same stack-discipline
   * trust the {@code KeepAlive} elision places). A suspended head, a changed
   * stack, or an armed gate keeps the pushed resume and the status verbatim,
   * so suspension, throwTo unwind, fuel exhaustion, and async delivery behave
   * exactly as before. A thunk head that forces synchronously (bounded inline
   * force) completes through the same elided publish with the same outcome;
   * one that suspends keeps the resume. Partial applications and refusal
   * shapes behave exactly as through the loop, and multi-head lists keep the
   * sequence path untouched.
   *
   * <p>Note [ForeignPtr drain bad-label refusal]: {@link #run} dispatches
   * exactly labels 0 (entry), 1, and 2; any other label faults
   * deterministically (the {@link SeqCode} sibling shape) instead of falling
   * through into the entry drain, which would claim the cell and run its
   * finalizers under a corrupted continuation. Finalizer order itself is
   * fixed by the install list structure (head-first LIFO; see Note
   * [ForeignPtr chained install]): the drain claims the cell once and
   * sequences head-to-tail, so a given install sequence always drains in
   * the same order.
   */
  static final class DrainCode extends Code {
    static final DrainCode CODE = new DrainCode();

    static final Info DRAIN =
        Info.blockWithFormal(CODE, 0, Abi.FUNCTION, "<foreignptr-drain-run>", 0, 2, 3, 0, 0);
    static final Info DRAIN_RESUME =
        Info.block(CODE, 1, Abi.RETURN_POINT, "<foreignptr-drain-forced>", 0, 1, 0, 0);
    static final Info DRAIN_SINGLE_RESUME =
        Info.block(CODE, 2, Abi.RETURN_POINT, "<foreignptr-drain-single>", 0, 1, 0, 0);

    private DrainCode() {}

    @Override
    public int run(int label, Fiber f) {
      if (label == 1) {
        f.popR(); // DRAIN_RESUME (continuations pop their own frame first)
        Object forced = f.takeR(0);
        Object envObj = f.popR();
        if (!(envObj instanceof DrainEnv env)) {
          return f.fault("foreignptr-drain: lost environment");
        }
        return drainCase(f, env, forced);
      }
      if (label == 2) {
        f.popR(); // DRAIN_SINGLE_RESUME (continuations pop their own frame first)
        Object envObj = f.popR();
        if (!(envObj instanceof DrainEnv env)) {
          return f.fault("foreignptr-drain: lost environment");
        }
        f.r[0] = env.unitStatic;
        return Abi.RETURN;
      }
      if (label != 0) {
        // Bad resume label (SeqCode precedent): never fall through into the
        // entry drain, which would claim and run finalizers under a corrupted
        // continuation instead of faulting deterministically.
        return f.fault(coldBadDrainLabel(label));
      }
      Object envObj = f.takeR(0);
      Object bx = f.takeR(1);
      if (!(envObj instanceof DrainEnv env)) {
        return f.fault("foreignptr-drain: lost environment");
      }
      if (!(bx instanceof MutVar mv)) {
        return f.fault("foreignptr-drain: cell is not a MutVar");
      }
      // See Note [ForeignPtr already-drained read]: the acquire read below answers the
      // already-drained cell without the volatile read-modify-write; every other shape
      // keeps the atomic-claim path with identical effects.
      if (mv.read() == env.noFinStatic) {
        f.r[0] = env.unitStatic;
        return Abi.RETURN;
      }
      Object old = mv.getAndSet(env.noFinStatic);
      Object u;
      if (old instanceof Thunk t) {
        u = t.unwrapWhnfOrNull();
        if (u == null) {
          // Unevaluated previous install (a lazy selector from the worker body or an
          // application thunk): force it under the resume, exactly like the case tree.
          if (!f.reserve(0, 2)) {
            return f.reserveFailed();
          }
          f.pushR(env);
          f.pushContinuation(DRAIN_RESUME);
          f.r[0] = old;
          return Abi.ENTER;
        }
      } else {
        u = old;
      }
      return drainCase(f, env, u);
    }

    // ---------------------------------------------------------- P0 perf-parity
    // B3: cold arm split for the drain dispatch. drainCase stays under the
    // C2 325-byte inline budget; the C-finalizer arm runs verbatim in the
    // cold helper below with the exact pre-B3 order, faults, and semantics.
    /** B3 cold refusal: bad drain-resume label (exact SeqCode sibling shape). */
    private static String coldBadDrainLabel(int label) {
      return "foreignptr-drain: bad resume label " + label;
    }

    private static int drainCFin(Fiber f, DrainEnv env, Con oc) {
      Object w = singleWeakCell(oc);
      if (w == null) {
        return f.fault("foreignptr-drain: C finalizer has no weak");
      }
      int st = Weak.finalizeExplicit(f, w);
      if (st != Abi.RETURN) {
        return st;
      }
      if (f.w[0] == 1L) {
        Object action = f.r[0];
        return Apply.applyVoid(f, action);
      }
      f.r[0] = env.unitStatic;
      return Abi.RETURN;
    }

    private static int drainCase(Fiber f, DrainEnv env, Object old) {
      // See Note [ForeignPtr lazy spine chase] below.
      java.util.IdentityHashMap<Thunk, Boolean> seen = null;
      while (old instanceof Thunk t) {
        Object u = t.unwrapWhnfOrNull();
        if (u == null) {
          return f.fault("foreignptr-drain: finalizers are not a constructor");
        }
        if (seen == null) {
          seen = new java.util.IdentityHashMap<>();
        }
        if (seen.put(t, Boolean.TRUE) != null) {
          return f.fault("foreignptr-drain: finalizers are not a constructor");
        }
        old = u;
      }
      if (!(old instanceof Con oc)) {
        return f.fault("foreignptr-drain: finalizers are not a constructor");
      }
      if (oc.info == env.noFinInfo) {
        f.r[0] = env.unitStatic;
        return Abi.RETURN;
      }
      if (oc.info == env.cFinInfo) {
        return drainCFin(f, env, oc);
      }
      if (oc.info == env.haskInfo) {
        Object list = singleRefField(oc);
        if (list == null) {
          return f.fault("foreignptr-drain: Haskell finalizers have no list");
        }
        if (!f.reserve(0, 2)) {
          return f.reserveFailed();
        }
        // Single-finalizer fast path: the overwhelmingly common drain shape (one
        // install, one explicit finalize) enters the head action directly under a
        // minimal resume that publishes the canonical unit, skipping the sequence
        // loop setup (shared [unit, nil] spills, enter, tail spill, end-test pops).
        // Reference identity against the canonical nil is the same end test the
        // loop uses; the head rides the same Apply entry, so thunks, partial
        // applications, and refusal shapes behave exactly as through the loop.
        // Anything else (empty, multi-element, wide-constructor, lazy spine)
        // keeps the exact sequence path below.
        // See Note [ForeignPtr single-finalizer synchronous elision].
        if (list instanceof Con.R2 single && single.r1 == env.nilStatic) {
          int depth = f.stackDepthRefs();
          f.pushR(env);
          f.pushContinuation(DRAIN_SINGLE_RESUME);
          f.r[0] = single.r0;
          int st = Apply.applyVoid(f, single.r0);
          if (st == Abi.RETURN
              && f.stackDepthRefs() == depth + 2
              && f.topInfo() == DRAIN_SINGLE_RESUME
              && Apply.drainGateOpen(f)
              && f.fuel > 1) {
            f.popR(); // DRAIN_SINGLE_RESUME
            f.popR(); // env: the DrainEnv validated at method entry, which the
            // resume would republish from; the depth/top checks prove these
            // are the two slots pushed above.
            f.r[0] = env.unitStatic;
            --f.fuel;
            syncElisions++;
            return Abi.RETURN;
          }
          return st;
        }
        // The shared values ride the explicit fiber stack below the sequence frames,
        // so action entries cannot clobber them: [unit, nil].
        f.pushR(env.unitStatic);
        f.pushR(env.nilStatic);
        f.r[0] = list;
        return SeqCode.runEnter(f);
      }
      return f.fault("foreignptr-drain: unknown finalizer shape");
    }

    private static Object singleWeakCell(Con oc) {
      if (oc instanceof Con.R1 r1) {
        return r1.r0 instanceof Weak ? r1.r0 : null;
      }
      if (oc instanceof Con.ConN cn && cn.refCount() == 1) {
        Object v = cn.r(0);
        return v instanceof Weak ? v : null;
      }
      return null;
    }

    @Override
    public Info info(int label) {
      return label == 1 ? DRAIN_RESUME : label == 2 ? DRAIN_SINGLE_RESUME : DRAIN;
    }
  }

  /**
   * Shared Haskell-finalizer sequence loop (Wave 34AX): the compiled {@code
   * addForeignPtrConcFinalizer2} recursion as explicit stack states. Label 0 enters with the
   * list in {@code r[0]}; label 1 resumes with the tail on the fiber stack (pushed below the
   * continuation, so the entered action cannot clobber it). Head-first LIFO order, one action
   * per enter, no Java-stack growth; unwind drops the spilled values exactly like compiled
   * spills. The shared {@code [unit, nil]} pair rides below every tail: the end test is
   * reference identity against the linker's canonical empty list.
   *
   * <p>Note [ForeignPtr lazy spine chase]: a lazy finalizer spine (the
   * worker body's selector-thunk install) reaches {@code step} as a
   * {@link Thunk}, and a settled thunk stays a {@code Thunk} object whose
   * payload is the list cell. Testing {@code instanceof Thunk} alone
   * re-entered that same thunk on every resume: forcing settles its slot
   * in place, the stack still holds the thunk object, and the next step
   * pushed a fresh ENTER for it — an unbounded ENTER loop ending in fuel
   * exhaustion (the pixel rc=3 shape). {@code step} now chases settled
   * indirections first ({@code unwrapWhnfOrNull}, one acquire per hop,
   * exactly the entry drain's peek in {@link DrainCode#run}) and only an
   * unsettled thunk takes the ENTER arm; the resume then unwraps the
   * settled payload. {@link DrainCode#drainCase} carries the same chase
   * for a chained cell value, faulting the pre-existing not-a-constructor
   * diagnostic on an unsettled or repeated thunk. The chase records
   * visited thunks in an identity set allocated only on the lazy-spine
   * path (no Java-stack growth): revisiting one faults deterministically
   * instead of chasing an indirection cycle forever, and every hop
   * strictly follows a published payload, so acyclic spines terminate.
   * LIFO order, drain
   * once, and the shared {@code [unit, nil]} stack shape are unchanged.
   */
  static final class SeqCode extends Code {
    static final SeqCode CODE = new SeqCode();

    static final Info SEQ_ENTER =
        Info.block(CODE, 0, Abi.RETURN_POINT, "<foreignptr-seq>", 0, 1, 0, 0);
    static final Info SEQ_RESUME =
        Info.block(CODE, 1, Abi.RETURN_POINT, "<foreignptr-seq-next>", 0, 1, 0, 0);

    private SeqCode() {}

    static int runEnter(Fiber f) {
      return CODE.run(0, f);
    }

    @Override
    public int run(int label, Fiber f) {
      Object list;
      if (label == 1) {
        f.popR(); // SEQ_RESUME (continuations pop their own frame first)
        list = f.popR();
      } else if (label == 0) {
        list = f.takeR(0);
      } else {
        return f.fault(coldBadResumeLabel(label));
      }
      return step(f, list);
    }

    /** B3 cold refusal: bad sequence-resume label (exact pre-B3 diagnostic). */
    private static String coldBadResumeLabel(int label) {
      return "foreignptr-seq: bad resume label " + label;
    }

    /** Cold refusal: cyclic settled-thunk spine (See Note [ForeignPtr lazy spine chase]). */
    private static String coldCyclicSpine() {
      return "foreignptr-seq: cyclic finalizer spine";
    }

    private static int step(Fiber f, Object list) {
      // See Note [ForeignPtr lazy spine chase] below.
      java.util.IdentityHashMap<Thunk, Boolean> seen = null;
      while (list instanceof Thunk t) {
        Object u = t.unwrapWhnfOrNull();
        if (u == null) {
          // Unsettled lazy spine: force it under the resume, exactly like
          // the compiled case. The resume re-enters step, where the now
          // settled thunk unwraps to its payload instead of re-entering.
          if (!f.reserve(0, 2)) {
            return f.reserveFailed();
          }
          f.pushR(list);
          f.pushContinuation(SEQ_RESUME);
          f.r[0] = list;
          return Abi.ENTER;
        }
        if (seen == null) {
          seen = new java.util.IdentityHashMap<>();
        }
        if (seen.put(t, Boolean.TRUE) != null) {
          return f.fault(coldCyclicSpine());
        }
        list = u;
      }
      if (!(list instanceof Con)) {
        return f.fault("foreignptr-seq: finalizer spine is not a list");
      }
      // The canonical empty list sits below the pushed tails: pop it for the identity test.
      Object nil = f.popR();
      if (list == nil) {
        Object unit = f.popR();
        f.r[0] = unit;
        return Abi.RETURN;
      }
      Object head;
      Object tail;
      if (list instanceof Con.R2 r2) {
        head = r2.r0;
        tail = r2.r1;
      } else if (list instanceof Con.ConN cn && cn.refCount() == 2) {
        head = cn.r(0);
        tail = cn.r(1);
      } else {
        return f.fault("foreignptr-seq: finalizer spine cell is not a cons");
      }
      if (!f.reserve(0, 3)) {
        return f.reserveFailed();
      }
      f.pushR(nil);
      f.pushR(tail);
      f.pushContinuation(SEQ_RESUME);
      f.r[0] = head;
      return Apply.applyVoid(f, head);
    }

    @Override
    public Info info(int label) {
      return label == 1 ? SEQ_RESUME : SEQ_ENTER;
    }
  }
}
