// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.lang.invoke.MethodHandle;
import java.util.Map;
import java.util.Objects;
import java.util.TreeMap;

/**
 * Verified per-SCC linkage table carried as hidden-class {@code classData}
 * (Slice 2, ADR 0031).
 *
 * <p>A {@code CasClassData} instance is built by {@link CasHiddenLoader} from
 * the SCC's verified dependency manifest {@code (H_dep, projIdx)} and handed
 * to {@code lookup.defineHiddenClassWithClassData(bytes, casClassData,
 * false)}. {@link CasLinkBootstrap} reads it back through
 * {@code MethodHandles.classData(lookup, "_", CasClassData.class)} and
 * resolves cross-SCC {@code Info} / settled values / {@code $direct} handles
 * exclusively from these tables. Guest bytecode never supplies the table: it
 * only names an integer {@code depSlot}, so no guest-supplied
 * {@code MethodHandle} constant can ever reach a bootstrap
 * ({@code INV-COMP-005}, {@code INV-HEAP-005}).
 *
 * <p>Ephemeral candidate data only: the loader holds no strong static table
 * of candidate {@code Class} / {@code Info} / {@code Closure} roots, so a
 * collected episode unloads its hidden classes (no {@code ClassOption.STRONG}).
 */
public final class CasClassData {
  /** Slot {@code ->} cross-SCC {@code Info} descriptor (may be sparse). */
  private final Map<Integer, Info> infos;
  /** Slot {@code ->} cross-SCC settled value ({@code Con} / manifest static). */
  private final Map<Integer, Object> values;
  /** Slot {@code ->} cross-SCC {@code $direct} handle (exact-typed). */
  private final Map<Integer, MethodHandle> directs;

  /**
   * Build one episode's linkage table. All three maps are copied defensively
   * and sorted, so iteration order is deterministic across JVM restarts.
   */
  public CasClassData(
      Map<Integer, Info> infos, Map<Integer, Object> values, Map<Integer, MethodHandle> directs) {
    this.infos = Map.copyOf(infos == null ? Map.of() : new TreeMap<>(infos));
    Map<Integer, Object> v = new TreeMap<>();
    if (values != null) {
      v.putAll(values);
    }
    this.values = Map.copyOf(v);
    this.directs = Map.copyOf(directs == null ? Map.of() : new TreeMap<>(directs));
  }

  /** The {@code Info} linked at {@code depSlot}, or null when absent. */
  public Info info(int depSlot) {
    return infos.get(depSlot);
  }

  /** The settled value linked at {@code depSlot}, or null when absent. */
  public Object value(int depSlot) {
    return values.get(depSlot);
  }

  /** The {@code $direct} handle linked at {@code depSlot}, or null when absent. */
  public MethodHandle direct(int depSlot) {
    return directs.get(depSlot);
  }

  /** Number of linked slots (infos plus values plus directs). */
  public int size() {
    return infos.size() + values.size() + directs.size();
  }

  @Override
  public boolean equals(Object o) {
    if (!(o instanceof CasClassData c)) {
      return false;
    }
    return infos.equals(c.infos) && values.equals(c.values) && directs.equals(c.directs);
  }

  @Override
  public int hashCode() {
    return Objects.hash(infos, values, directs);
  }
}
