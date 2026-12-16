// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.util.ArrayList;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;
import java.util.concurrent.ConcurrentHashMap;

/**
 * RTS-owned CAF cells (Goal 0006; INV-RTS-003; ADR 0013).
 *
 * <p>Module loading may register descriptors; evaluation and failure/retry
 * live here, never in {@code <clinit>}. Each CAF is a named {@link Thunk}
 * (or evaluated value) looked up by a stable string key. Generated modules
 * register through {@link #RUNTIME} when filling CAF statics.
 */
public final class CafRegistry {
  /** Process-wide registry used by generated module constructors. */
  public static final CafRegistry RUNTIME = new CafRegistry();

  /*
   * Note [Caf Registry Has No Class Initialization]
   * ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
   * This class deliberately owns no `static {}` block, no
   * `VarHandle`/`MethodHandles` linkage, and no throwing field
   * initializer: `RUNTIME` construction and the `ThreadLocal` below
   * cannot fail, so merely loading `CafRegistry` can never poison
   * it with a sticky `ExceptionInInitializerError` (INV-RTS-003). The
   * cells map itself is a plain `volatile` field: test resets publish
   * with a volatile store and every reader observes them with a volatile
   * load, the same ordering the old `VarHandle` set/get pair provided,
   * minus the class-init-time `findVarHandle` that could poison the
   * class before any CAF was ever registered.
   *
   * <p>Note [W278 Lazy Caf Cells]
   * <p>~~~~~~~~~~~~~~~~~~~~~~~~~~~
   * <p>The map starts {@code null} and is allocated only by the first
   * write ({@link #cellsForWrite}); reads of an untouched registry cost
   * one volatile load and allocate nothing, and a test reset merely
   * nulls the field instead of allocating a fresh map. Cold CLI forks
   * that load this class without registering a CAF (and the per-reset
   * training turns) therefore pay no map allocation. Creation failure
   * leaves the field {@code null} and is retryable, never a class-init
   * poison (INV-RTS-003), and once allocated the hot paths are
   * unchanged: one volatile load plus one map probe, with either the
   * same map instance or a never-allocated one (INV-RTS-004).
   * See Note [Caf Registry Has No Class Initialization].
   */
  private volatile ConcurrentHashMap<String, Object> cells;

  /**
   * Lazily create and publish the cells map (See Note [W278 Lazy Caf
   * Cells]). Double-checked under this instance's monitor; the steady
   * state is a single volatile load.
   */
  private ConcurrentHashMap<String, Object> cellsForWrite() {
    ConcurrentHashMap<String, Object> c = cells;
    if (c != null) {
      return c;
    }
    synchronized (this) {
      c = cells;
      if (c == null) {
        c = new ConcurrentHashMap<>();
        cells = c;
      }
      return c;
    }
  }

  /**
   * Link-stage staging area (D-047; INV-RTS-003). While a link stage is
   * active on the calling thread, registrations are held here instead of
   * being published to {@link #cells}, so a CAF thunk is not enterable
   * before the static slots its body loads are written by {@code
   * fillCafs}. Other threads keep observing only committed cells.
   *
   * <p>Note [Staged-Link Fast Path]
   * <p>~~~~~~~~~~~~~~~~~~~~~~~~~~~~
   * <p>Every steady-state CAF read used to probe this {@link ThreadLocal}
   * (thread lookup plus map probe) even though no link stage is ever
   * active outside linking. {@link #stageCount} tracks active stages
   * process-wide, so reads skip the thread-local probe entirely when the
   * count is zero. Sound: a thread observes its own begin (program order
   * plus the volatile count) before any of its staged reads, and another
   * thread's stage is thread-local to it and invisible here either way;
   * end paths remove the map before decrementing, so a zero count always
   * means this thread has no staged map. Staging visibility, commit
   * conflict refusal, and the volatile/JMM publication of {@link
   * #cells} are unchanged (INV-RTS-003, INV-RTS-004).
   * See Note [Caf Registry Has No Class Initialization].
   */
  // Note [W282 Lazy Staged ThreadLocal]: the holder initializes only on
  // first staged access (begin/commit/abort, or a read while a stage is
  // active somewhere), so cold forks that merely load this class pay no
  // ThreadLocal allocation. See Note [Caf Registry Has No Class Initialization].
  private static final class StagedHolder {
    static final ThreadLocal<Map<String, Object>> STAGED = new ThreadLocal<>();

    private StagedHolder() {}
  }

  private static ThreadLocal<Map<String, Object>> staged() {
    return StagedHolder.STAGED;
  }

  /**
   * Process-wide count of active link stages (See Note [Staged-Link Fast
   * Path]). Nonzero forces the thread-local staged-map probe on the
   * process-wide registry; zero skips it.
   */
  // W281-s4d: plain volatile int instead of AtomicInteger — reads on the
  // hot get/putIfAbsent lanes are one volatile load with no atomic-object
  // indirection, and updates are cold-only (link begin/end), done under
  // the class monitor in incStageCount/decStageCount below. Ordering
  // contract unchanged: set-then-count on begin, remove-then-count on end.
  private static volatile int stageCount;

  /** Cold stage-count increment (link-thread only; class-monitor guarded). */
  private static void incStageCount() {
    synchronized (CafRegistry.class) {
      stageCount++;
    }
  }

  /** Cold stage-count decrement (link-thread only; class-monitor guarded). */
  private static void decStageCount() {
    synchronized (CafRegistry.class) {
      stageCount--;
    }
  }

  /**
   * Begin a link stage on the calling thread. Registrations via {@link
   * #putIfAbsent} and {@link #register} are staged until {@link
   * #commitLinkStage} publishes them, or discarded by {@link
   * #abortLinkStage}. Stages do not nest: beginning a stage while one is
   * active refuses.
   */
  public static void beginLinkStage() {
    if (staged().get() != null) {
      throw refuseStageActive();
    }
    staged().set(new LinkedHashMap<>());
    // Set-then-count: this thread's later reads observe the stage.
    // See Note [Staged-Link Fast Path].
    incStageCount();
  }

  /**
   * Publish every staged registration into the process-wide cells and end
   * the calling thread's stage. A staged key already published to {@link
   * #cells} by an earlier commit resolves to that resident (registration
   * before publication); a staged key racing a different committed object
   * refuses instead of silently aliasing. On the conflict error path a
   * concurrent reader could briefly observe an earlier key before rollback
   * removes it, though any such thunk is already fully initialized by
   * {@code fillCafs}.
   */
  public static void commitLinkStage() {
    Map<String, Object> pending = staged().get();
    if (pending == null) {
      throw refuseNoStage();
    }
    // Remove-then-count: a zero count never coexists with this thread's
    // staged map (See Note [Staged-Link Fast Path]). The decrement runs
    // even on the conflict refusal below.
    staged().remove();
    decStageCount();
    // B3 (See Note [B3 Thunk CAF Cold-Format Outlining] in Thunk): the
    // rollback list is allocated lazily on the first staged insert, so a
    // conflict-free commit allocates nothing, and the conflict diagnostic
    // lives in the outlined cold builder below.
    List<Map.Entry<String, Object>> inserted = null;
    // An empty stage never allocates the lazy map (See Note [W278 Lazy
    // Caf Cells]); the local pins one instance for insert + rollback.
    ConcurrentHashMap<String, Object> committed = null;
    for (Map.Entry<String, Object> e : pending.entrySet()) {
      if (committed == null) {
        committed = RUNTIME.cellsForWrite();
      }
      Object prev = committed.putIfAbsent(e.getKey(), e.getValue());
      if (prev == null) {
        if (inserted == null) {
          inserted = new ArrayList<>();
        }
        inserted.add(e);
      } else if (prev != e.getValue()) {
        if (inserted != null) {
          for (Map.Entry<String, Object> ins : inserted) {
            committed.remove(ins.getKey(), ins.getValue());
          }
        }
        throw linkConflict(e.getKey());
      }
    }
  }

  /**
   * Cold link-commit conflict refusal, outlined (See Note [B3 Thunk CAF
   * Cold-Format Outlining] in {@link Thunk}): keeps the string assembly
   * off the commit path. Never returns normally.
   */
  private static IllegalStateException linkConflict(String key) {
    return new IllegalStateException("CAF link commit conflicts on " + key);
  }

  /*
   * Note [B3 Caf Closure Inline Budget]
   * ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
   * The hot lookups here ({@link #get}, {@link #putIfAbsent}, {@link
   * #lookup}) must stay a straight-line staged-probe skip plus one
   * `ConcurrentHashMap` probe with zero `invokedynamic` string
   * concatenation, so C2 keeps them inlined at every CAF load (see Note
   * [B3 Caf Closure Inline Budget] in {@link Pap}). Every refusal below
   * (null carrier, redundant or missing link stage) lives in a cold
   * builder with a byte-identical message; the staged-link fast path,
   * commit conflict refusal, and the volatile/JMM publication order
   * of {@link #cells} are untouched (INV-RTS-003, INV-RTS-004).
   */

  /** Cold null-cell refusal (See Note [B3 Caf Closure Inline Budget]). */
  private static IllegalArgumentException refuseNullCell() {
    return new IllegalArgumentException("CAF cell");
  }

  /** Cold null-key refusal (See Note [B3 Caf Closure Inline Budget]). */
  private static IllegalArgumentException refuseNullKey() {
    return new IllegalArgumentException("CAF key");
  }

  /** Cold redundant-stage refusal (See Note [B3 Caf Closure Inline Budget]). */
  private static IllegalStateException refuseStageActive() {
    return new IllegalStateException("CAF link stage already active on this thread");
  }

  /** Cold missing-stage refusal (See Note [B3 Caf Closure Inline Budget]). */
  private static IllegalStateException refuseNoStage() {
    return new IllegalStateException("no CAF link stage active on this thread");
  }

  /** Discard the calling thread's staged registrations without publishing. */
  public static void abortLinkStage() {
    if (staged().get() == null) {
      throw refuseNoStage();
    }
    // Remove-then-count (See Note [Staged-Link Fast Path]).
    staged().remove();
    decStageCount();
  }

  /**
   * Discard the calling thread's staged registrations without publishing,
   * doing nothing when no stage is active. Linker failure paths use this
   * so a commit conflict is never masked by an abort refusal: the stage
   * is already ended when {@link #commitLinkStage} throws.
   */
  public static void abortLinkStageIfActive() {
    if (staged().get() != null) {
      staged().remove();
      decStageCount();
    }
  }

  /**
   * Register {@code cell} under {@code key} if absent; return the resident.
   * Thread-local staging applies only to the process-wide {@link #RUNTIME}
   * instance: any other instance publishes directly into its own cells.
   */
  public Object putIfAbsent(String key, Object cell) {
    if (key == null) {
      throw refuseNullKey();
    }
    if (cell == null) {
      throw refuseNullCell();
    }
    // The staged probe runs only while some thread holds a stage.
    // See Note [Staged-Link Fast Path].
    Map<String, Object> pending =
        (this == RUNTIME && stageCount > 0) ? staged().get() : null;
    if (pending == null) {
      // W281-s4d: steady state is one volatile load + probe inline here;
      // cellsForWrite (double-checked creation) runs only pre-first-write.
      ConcurrentHashMap<String, Object> cur = cells;
      Object prev = (cur == null ? cellsForWrite() : cur).putIfAbsent(key, cell);
      return prev == null ? cell : prev;
    }
    Object already = pending.get(key);
    if (already != null) {
      // First staged cell wins, mirroring putIfAbsent's resident
      // semantics: the module constructor registers its thunk, then
      // fillCafs registers a fresh thunk for the same key and takes the
      // resident. Refusing here would break that legitimate sequence.
      return already;
    }
    ConcurrentHashMap<String, Object> cur = cells;
    Object published = cur == null ? null : cur.get(key);
    if (published != null) {
      return published;
    }
    pending.put(key, cell);
    return cell;
  }

  /**
   * Register {@code caf} under {@code key} on the process-wide registry,
   * staging while a link stage is active; return the resident cell.
   * Nulls refuse with the same {@link IllegalArgumentException} as {@link
   * #putIfAbsent}, never a {@link NullPointerException}.
   */
  public static Object register(String key, Object caf) {
    return RUNTIME.putIfAbsent(key, caf);
  }

  /**
   * Acquire the cell for {@code key}, or null. Thread-local staging is
   * visible only through the process-wide {@link #RUNTIME} instance.
   */
  public Object get(String key) {
    // See Note [Fail-Closed Carrier Guards]: refuse a null key like the
    // write path instead of leaking a host ConcurrentHashMap refusal.
    if (key == null) {
      throw refuseNullKey();
    }
    // Skip the thread-local probe while no stage is active anywhere.
    // See Note [Staged-Link Fast Path].
    Map<String, Object> pending =
        (this == RUNTIME && stageCount > 0) ? staged().get() : null;
    if (pending != null) {
      Object s = pending.get(key);
      if (s != null) {
        return s;
      }
    }
    ConcurrentHashMap<String, Object> cur = cells;
    return cur == null ? null : cur.get(key);
  }

  /** Acquire the cell for {@code key} on the process-wide registry, or null. */
  public static Object lookup(String key) {
    return RUNTIME.get(key);
  }

  /** Test seam: process-wide count of active link stages (See Note [Staged-Link Fast Path]). */
  static int stageCountForTest() {
    return stageCount;
  }

  /** Test observable: number of registered keys. */
  public int size() {
    ConcurrentHashMap<String, Object> cur = cells;
    return cur == null ? 0 : cur.size();
  }

  /**
   * GC-trace accessor (Goal 0024 weak family, U-CAF-ENUM). Copy of
   * the registered CAF cells (thunks or evaluated values). Weakly
   * consistent; safe at a GC safe point.
   */
  public List<Object> cellsSnapshot() {
    ConcurrentHashMap<String, Object> cur = cells;
    return cur == null ? new ArrayList<>() : new ArrayList<>(cur.values());
  }

  /**
   * Drop the map (test plant for isolation; the next write reallocates
   * lazily, See Note [W278 Lazy Caf Cells]). A plain volatile store:
   * same release ordering the old {@code VarHandle} set provided, with
   * no class-init-time linkage (See Note [Caf Registry Has No Class
   * Initialization]).
   */
  public static void resetForTests() {
    // W305: a reset must not leave the calling thread's link stage live:
    // staged registrations stayed visible through get() after the cells
    // map was dropped, so a "reset" registry still handed out staged
    // cells and a later commit published them into the fresh map.
    // Abort the calling thread's stage (remove-then-count, See Note
    // [Staged-Link Fast Path]) before dropping the map.
    abortLinkStageIfActive();
    RUNTIME.cells = null;
  }

  /** Replace the map (test plant for isolation; volatile store, see above). */
  void resetForTest() {
    if (this == RUNTIME) {
      abortLinkStageIfActive();
    }
    cells = null;
  }
}
