// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

/**
 * Managed port of the private GHC RTS main-thread root ({@code rts_setMainThread} /
 * {@code getTopHandlerThread} / {@code exitTopHandler}). This is NOT ordinary FFM: the call
 * passes a raw {@code Weak# ThreadId} whose key the RTS dereferences behind the type, so the
 * helper roots the {@code Weak} wrapper itself via a {@link StableTable} stable pointer and
 * resolves the live key TSO on read, exactly like the native pair.
 *
 * <p>Pinned contract (ghc-src {@code 2c2ebfa8}, per {@code sources/manifest.json}):
 * <ul>
 *   <li>{@code libraries/ghc-internal/src/GHC/Internal/TopHandler.hs:63-84}: the two Notes
 *       plus {@code foreign import ccall unsafe "rts_setMainThread"}. The import takes
 *       {@code Weak# ThreadId} but grabs the <em>key</em>, which the type does not track;
 *       sound only because {@code mkWeakThreadId} keys the weak with a {@code ThreadId#}
 *       (the TSO pointer). The call is {@code unsafe} so it cannot race a collection while
 *       it dereferences the weak.
 *   <li>{@code rts/TopHandler.c:11-25} ({@code rts_setMainThread}): under the mutex, free
 *       the previous root when present, then root the new weak with {@code getStablePtr};
 *       ASSERT the referent is a {@code WEAK} and its key is a {@code TSO}. Re-installation
 *       therefore <em>replaces</em>: it frees the old root before rooting the new one.
 *   <li>{@code rts/TopHandler.c:27-51} ({@code getTopHandlerThread}): snapshot the root
 *       under the mutex, then inspect outside it. Never initialised reads {@code NULL}; a
 *       live {@code WEAK} yields its key TSO (ASSERT key-is-TSO); a {@code DEAD_WEAK} reads
 *       {@code NULL} (dead is a normal outcome, not an error); anything else barfs.
 *   <li>{@code rts/TopHandler.c:53-66} ({@code initTopHandler} / {@code exitTopHandler}):
 *       the slot starts {@code NULL}; teardown frees the root and re-nulls the slot.
 *   <li>{@code TopHandler.hs:92-99} ({@code runMainIO}): {@code myThreadId} then {@code
 *       mkWeakThreadId} then {@code case weak_tid of (Weak w) -> setMainThread w} — the
 *       installed weak always keys the main thread's {@code ThreadId}.
 * </ul>
 *
 * <p>Lifecycle (this helper owns the slot; Admission/Codegen/Loader wiring stays with the
 * integrator):
 * <ul>
 *   <li>{@link #installMainThread} is the native set: validate the shape, then under the
 *       lock free any previous root and root the new weak. Double-install replaces, per
 *       the pinned free-then-root branch — never a duplicate root, never a leaked one.
 *   <li>{@link #replaceMainThread} is the strict re-root: identical except it refuses when
 *       the slot is empty, so a re-point can never resurrect the root before install or
 *       after teardown.
 *   <li>{@link #readMainThread} is the native get: snapshot under the lock, then resolve
 *       outside it. Absent or dead reads {@code null}, as does a live weak whose key
 *       holder is authentic-retired (its dead generation must never resolve to the
 *       recycled shell's replacement fiber); a live weak yields its key
 *       {@link ThreadId}'s {@link Fiber} (the TSO — no Java {@code Thread} mapping exists
 *       anywhere on this path, per INV-RTS-001); a corrupt shape fails closed.
 *   <li>{@link #releaseMainThread} is teardown: free the root and re-null the slot.
 *       Idempotent and empty-safe (the native exit runs once with a rooted pointer; the
 *       managed port must also tolerate empty and repeated teardown calls).
 * </ul>
 *
 * <p>Managed adaptations of the pinned shape, each deliberate and minimal:
 * <ul>
 *   <li>The native ASSERTs (referent-is-WEAK, key-is-TSO) are fail-closed {@code REFUSED}
 *       throws, matching the {@link StablePtrOps}/{@link Weak} gate style. The install gate
 *       runs <em>before</em> any table or slot mutation (native asserts after rooting, then
 *       aborts), so a refused install/replace allocates nothing and disturbs nothing.
 *   <li>Liveness is a read-time property only, as in native (death is handled by the get,
 *       never by the set): installing an already-dead weak roots the wrapper and reads
 *       {@code null}; the shape gate applies to the observable key of a live weak.
 *   <li>The native "must not race a collection" requirement is met structurally: the slot
 *       moves only under {@code LOCK}, the weak state-plus-key read holds the weak's
 *       monitor across both (the {@link Weak} live-reader discipline), and the stable
 *       table is the runtime's concurrent map. Recommended caller discipline stays
 *       unchanged: install once from the launcher path, read from query paths, release
 *       exactly on the teardown path (extra releases are safe no-ops).
 * </ul>
 *
 * <p>Lock order: {@code LOCK} is the native {@code m} mutex; the only nesting is {@code
 * LOCK} (slot snapshot) followed by a {@code Weak} instance monitor (state-plus-key read),
 * a leaf order nothing inverts — no path takes a weak monitor and then {@code LOCK}.
 * Reachability: the rooted wrapper is an ordinary stable-pointer referent, hence a typed
 * semantic root of the pass ({@link WeakTrace} enumerates {@link StableTable#livePtrs});
 * wrapper death still follows key retention (D3: a {@code ThreadId} key is live exactly
 * when its captured fiber is semantically retained) and is observed here only through the
 * liveness bit, never through Java reference strength (INV-HEAP-003).
 */
public final class TopHandlerOps {
  private TopHandlerOps() {}

  /** The native {@code m} mutex: guards the slot only, never held across a weak read. */
  private static final Object LOCK = new Object();
  /** The native {@code topHandlerPtr}: the rooted {@code Weak#} wrapper, or null. */
  private static StableTable.StablePtr root;

  /**
   * Native {@code rts_setMainThread}: root {@code weak} (freeing any previous root first).
   * The argument must be a {@code Weak} whose live key is a {@link ThreadId} (the pinned
   * WEAK / key-is-TSO ASSERTs, fail-closed); a dead weak roots as-is and reads {@code
   * null}. Returns the opaque root carrier (an identical-carrier root like every other
   * stable-pointer carrier; it must stay opaque — teardown goes through {@link
   * #releaseMainThread}, never through a direct table free).
   */
  public static Object installMainThread(Object weak) {
    Weak w = requireMainWeak(weak, "rts_setMainThread");
    synchronized (LOCK) {
      // W306: root the replacement before freeing the old root and
      // publishing it before the free, so a failure mid-swap can never
      // leave the slot holding a freed (stale) carrier.
      StableTable.StablePtr fresh = StableTable.RUNTIME.mkPtr(w);
      StableTable.StablePtr old = root;
      root = fresh;
      if (old != null) {
        StableTable.RUNTIME.free(old.id);
      }
      return fresh;
    }
  }

  /**
   * Strict re-root: like {@link #installMainThread} but refuses when the slot is empty, so
   * a re-point can neither install before the launcher's install nor resurrect the root
   * after {@link #releaseMainThread}. Returns the opaque replacement carrier.
   */
  public static Object replaceMainThread(Object weak) {
    Weak w = requireMainWeak(weak, "replaceMainThread");
    synchronized (LOCK) {
      if (root == null) {
        throw new IllegalStateException(
            "REFUSED: replaceMainThread with no main-thread root installed");
      }
      // W306: same create-first/swap-then-free order as installMainThread.
      StableTable.StablePtr fresh = StableTable.RUNTIME.mkPtr(w);
      StableTable.StablePtr old = root;
      root = fresh;
      StableTable.RUNTIME.free(old.id);
      return fresh;
    }
  }

  /**
   * Native {@code getTopHandlerThread}: the live key TSO as its {@link Fiber}, or {@code
   * null} when no root is installed or the rooted weak is dead. A stale root, a
   * non-{@code Weak} referent, or a live weak without a {@code ThreadId} key fails closed
   * (the native barf / key-is-TSO ASSERT branch). Never returns a Java thread object.
   */
  public static Fiber readMainThread() {
    // W306: the snapshot resolves outside LOCK (the native shape), so a
    // concurrent install/release can supersede it mid-resolve. A
    // superseded snapshot retries against the current root instead of
    // surfacing a stale-root REFUSED for a root that was merely
    // replaced; a snapshot that is still current but unreadable keeps
    // the fail-closed refusal (genuine corruption barf).
    for (;;) {
      StableTable.StablePtr snap;
      synchronized (LOCK) {
        snap = root;
      }
      if (snap == null) {
        return null;
      }
      try {
        return resolveRoot(snap);
      } catch (Superseded superseded) {
        // Root changed under the snapshot: re-snapshot and resolve that.
      }
    }
  }

  /** Cold snapshot resolution for {@link #readMainThread} (W306). */
  private static Fiber resolveRoot(StableTable.StablePtr snap) {
    Object payload;
    try {
      if (!StableTable.RUNTIME.contains(snap)) {
        throw staleFor(snap);
      }
      payload = StableTable.RUNTIME.deRef(snap.id);
    } catch (IllegalStateException stale) {
      throw staleFor(snap);
    }
    if (payload != snap.referent) {
      throw staleFor(snap);
    }
    if (!(payload instanceof Weak w)) {
      throw new IllegalStateException(
          "REFUSED: getTopHandlerThread: neither a WEAK nor a DEAD_WEAK");
    }
    synchronized (w) {
      if (w.stateAcquire() == Weak.DEAD) {
        return null;
      }
      Object key = w.key();
      if (key instanceof ThreadId t) {
        // Stale generation (See Note [ThreadId Lifetime Retirement] in
        // ThreadId): the weak may outlive its key's retirement until the
        // next trace clears it. The retired main generation is dead —
        // read null like DEAD_WEAK, never the recycled shell's
        // replacement fiber. The witness-before-retired publication
        // makes this lock-free read sound; no RtsLock is taken here (the
        // weak monitor is held, and LOCK-before-weak is the leaf order).
        if (t.isAuthenticRetiredFor(t.fiber)) {
          return null;
        }
        return t.fiber;
      }
      throw new IllegalStateException(
          "REFUSED: getTopHandlerThread: main-thread key is not a TSO");
    }
  }

  /**
   * Stale verdict for a snapshot: {@link Superseded} when the slot has
   * moved on (the caller retries the fresh root), else the fail-closed
   * stale-root refusal for a still-current but unreadable carrier.
   */
  private static RuntimeException staleFor(StableTable.StablePtr snap) {
    synchronized (LOCK) {
      if (root != snap) {
        return new Superseded();
      }
    }
    return staleRoot(snap.id);
  }

  /** Control signal: the read snapshot was superseded; never escapes externally. */
  private static final class Superseded extends RuntimeException {
    private static final long serialVersionUID = 1L;
    @Override public synchronized Throwable fillInStackTrace() {
      return this;
    }
  }

  /**
   * Native {@code exitTopHandler}: free the root and re-null the slot. Idempotent and
   * empty-safe: teardown may call this any number of times, with or without a prior
   * install, and a later {@link #installMainThread} re-roots normally (the native slot has
   * no one-way door either — exit just re-nulls it).
   */
  public static void releaseMainThread() {
    synchronized (LOCK) {
      // W306: clear the slot before freeing, so a throwing free can
      // never leave a freed carrier installed as the current root.
      StableTable.StablePtr old = root;
      root = null;
      if (old != null) {
        StableTable.RUNTIME.free(old.id);
      }
    }
  }

  /**
   * Install gate: the pinned WEAK / key-is-TSO ASSERTs, checked before any mutation so a
   * refused call allocates nothing and disturbs nothing. A dead weak passes unchecked —
   * liveness is read-time (the native set roots unconditionally; the native get maps
   * {@code DEAD_WEAK} to {@code NULL}).
   */
  private static Weak requireMainWeak(Object weak, String op) {
    if (!(weak instanceof Weak w)) {
      throw nonWeak(op, weak);
    }
    synchronized (w) {
      if (w.stateAcquire() == Weak.DEAD) {
        return w;
      }
      if (!(w.key() instanceof ThreadId)) {
        throw nonTsoKey(op);
      }
      return w;
    }
  }

  /**
   * B3 cold refusal builders: the carrier diagnostics (including the
   * class-name lookup) live here so the hot entries carry zero
   * invokedynamic string concats. Messages are byte-identical to pre-B3.
   */
  private static IllegalStateException staleRoot(long id) {
    return new IllegalStateException(
        "REFUSED: getTopHandlerThread on a stale main-thread root " + id);
  }

  private static IllegalStateException carrierMismatch(long id) {
    return new IllegalStateException(
        "REFUSED: main-thread root carrier/id mismatch " + id);
  }

  private static IllegalStateException nonWeak(String op, Object weak) {
    return new IllegalStateException("REFUSED: " + op + " on a non-Weak value "
        + (weak == null ? "null" : weak.getClass().getName()));
  }

  private static IllegalStateException nonTsoKey(String op) {
    return new IllegalStateException(
        "REFUSED: " + op + " needs a Weak# ThreadId key (rts_setMainThread unsound-type"
            + " note: the key must be the TSO)");
  }

  /** Whether the slot currently holds a root (test observable; says nothing about death). */
  static boolean hasMainThreadRoot() {
    synchronized (LOCK) {
      return root != null;
    }
  }

  /** Test isolation: release any installed root. Table ids stay monotonic (no reset). */
  static void resetForTest() {
    releaseMainThread();
  }
}
