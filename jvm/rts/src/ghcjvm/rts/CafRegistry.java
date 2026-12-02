// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.lang.invoke.MethodHandles;
import java.lang.invoke.VarHandle;
import java.util.ArrayList;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;
import java.util.Objects;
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

  private static final VarHandle CELLS_VH;

  static {
    try {
      CELLS_VH = MethodHandles.lookup().findVarHandle(CafRegistry.class, "cells", ConcurrentHashMap.class);
    } catch (ReflectiveOperationException e) {
      throw new ExceptionInInitializerError(e);
    }
  }

  private ConcurrentHashMap<String, Object> cells = new ConcurrentHashMap<>();

  /**
   * Link-stage staging area (D-047; INV-RTS-003). While a link stage is
   * active on the calling thread, registrations are held here instead of
   * being published to {@link #cells}, so a CAF thunk is not enterable
   * before the static slots its body loads are written by {@code
   * fillCafs}. Other threads keep observing only committed cells.
   */
  private static final ThreadLocal<Map<String, Object>> staged = new ThreadLocal<>();

  /**
   * Begin a link stage on the calling thread. Registrations via {@link
   * #putIfAbsent} and {@link #register} are staged until {@link
   * #commitLinkStage} publishes them, or discarded by {@link
   * #abortLinkStage}. Stages do not nest: beginning a stage while one is
   * active refuses.
   */
  public static void beginLinkStage() {
    if (staged.get() != null) {
      throw new IllegalStateException("CAF link stage already active on this thread");
    }
    staged.set(new LinkedHashMap<>());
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
    Map<String, Object> pending = staged.get();
    if (pending == null) {
      throw new IllegalStateException("no CAF link stage active on this thread");
    }
    staged.remove();
    List<Map.Entry<String, Object>> inserted = new ArrayList<>();
    for (Map.Entry<String, Object> e : pending.entrySet()) {
      Object prev = RUNTIME.cells.putIfAbsent(e.getKey(), e.getValue());
      if (prev == null) {
        inserted.add(e);
      } else if (prev != e.getValue()) {
        for (Map.Entry<String, Object> ins : inserted) {
          RUNTIME.cells.remove(ins.getKey(), ins.getValue());
        }
        throw new IllegalStateException(
            "CAF link commit conflicts on " + e.getKey());
      }
    }
  }

  /** Discard the calling thread's staged registrations without publishing. */
  public static void abortLinkStage() {
    if (staged.get() == null) {
      throw new IllegalStateException("no CAF link stage active on this thread");
    }
    staged.remove();
  }

  /**
   * Discard the calling thread's staged registrations without publishing,
   * doing nothing when no stage is active. Linker failure paths use this
   * so a commit conflict is never masked by an abort refusal: the stage
   * is already ended when {@link #commitLinkStage} throws.
   */
  public static void abortLinkStageIfActive() {
    staged.remove();
  }

  /**
   * Register {@code cell} under {@code key} if absent; return the resident.
   * Thread-local staging applies only to the process-wide {@link #RUNTIME}
   * instance: any other instance publishes directly into its own cells.
   */
  public Object putIfAbsent(String key, Object cell) {
    if (key == null || cell == null) {
      throw new IllegalArgumentException("CAF key and cell");
    }
    Map<String, Object> pending = (this == RUNTIME) ? staged.get() : null;
    if (pending == null) {
      Object prev = cells.putIfAbsent(key, cell);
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
    Object published = cells.get(key);
    if (published != null) {
      return published;
    }
    pending.put(key, Objects.requireNonNull(cell, "caf"));
    return cell;
  }

  /**
   * Register {@code caf} under {@code key} on the process-wide registry,
   * staging while a link stage is active; return the resident cell.
   */
  public static Object register(String key, Object caf) {
    return RUNTIME.putIfAbsent(key, Objects.requireNonNull(caf, "caf"));
  }

  /**
   * Acquire the cell for {@code key}, or null. Thread-local staging is
   * visible only through the process-wide {@link #RUNTIME} instance.
   */
  public Object get(String key) {
    // See Note [Fail-Closed Carrier Guards]: refuse a null key like the
    // write path instead of leaking a host ConcurrentHashMap refusal.
    if (key == null) {
      throw new IllegalArgumentException("CAF key");
    }
    Map<String, Object> pending = (this == RUNTIME) ? staged.get() : null;
    if (pending != null) {
      Object s = pending.get(key);
      if (s != null) {
        return s;
      }
    }
    return cells.get(key);
  }

  /** Acquire the cell for {@code key} on the process-wide registry, or null. */
  public static Object lookup(String key) {
    return RUNTIME.get(key);
  }

  /** Test observable: number of registered keys. */
  public int size() {
    return cells.size();
  }

  /**
   * GC-trace accessor (Goal 0024 weak family, U-CAF-ENUM). Copy of
   * the registered CAF cells (thunks or evaluated values). Weakly
   * consistent; safe at a GC safe point.
   */
  public List<Object> cellsSnapshot() {
    return new ArrayList<>(cells.values());
  }

  /** Replace the map (test plant for isolation). */
  public static void resetForTests() {
    CELLS_VH.set(RUNTIME, new ConcurrentHashMap<String, Object>());
  }

  /** Replace the map (test plant for isolation). */
  void resetForTest() {
    CELLS_VH.set(this, new ConcurrentHashMap<String, Object>());
  }
}
