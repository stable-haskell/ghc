// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.lang.invoke.MethodHandles;
import java.lang.invoke.VarHandle;
import java.util.ArrayList;
import java.util.List;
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

  /** Register {@code cell} under {@code key} if absent; return the resident. */
  public Object putIfAbsent(String key, Object cell) {
    if (key == null || cell == null) {
      throw new IllegalArgumentException("CAF key and cell");
    }
    Object prev = cells.putIfAbsent(key, cell);
    return prev == null ? cell : prev;
  }

  /** Acquire the cell for {@code key}, or null. */
  public Object get(String key) {
    return cells.get(key);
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
  void resetForTest() {
    CELLS_VH.set(this, new ConcurrentHashMap<String, Object>());
  }
}
