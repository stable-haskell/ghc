// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.util.Objects;
import jdk.jfr.Category;
import jdk.jfr.Event;
import jdk.jfr.Label;
import jdk.jfr.Name;
import jdk.jfr.Period;
import jdk.jfr.StackTrace;

/**
 * Cost-center symbol dictionary entry (Slice 3).
 *
 * <p>Emitted once per registered cost center at the start of every JFR
 * chunk via the {@link CausalJfrTelemetry} periodic hook, so a dump
 * carrying {@code ghcjvm.ThunkForce} / {@code ghcjvm.SpaceLeakDetected}
 * raw IDs also carries their human {@code Module.binder (file:line)} and
 * {@code H_mstg} semantic hash mappings.
 */
@Name("ghcjvm.SymbolDictionary")
@Label("GHC-JVM Cost-Center Symbol")
@Category({"GHC-JVM", "Symbols"})
@StackTrace(false)
@Period("beginChunk")
public final class SymbolDictionaryEvent extends Event {
  /** Lexical cost-center ID this entry describes. */
  @Label("Cost-Center ID")
  public long costCenterId;

  /** Package/unit name, e.g. {@code base}. */
  @Label("Unit")
  public String unit;

  /** Module name, e.g. {@code Data.List}. */
  @Label("Module")
  public String module;

  /** Binder name, e.g. {@code foldl}. */
  @Label("Binder")
  public String binder;

  /** Source span, e.g. {@code Data/List.hs:142:1}. */
  @Label("Source Span")
  public String srcSpan;

  /** Content hash of the SCC, e.g. {@code H_mstg:9f2c}. */
  @Label("Semantic Hash")
  public String semanticHash;

  /*
   * Note [Symbol dictionary entry shape]
   * ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
   * Every committed entry carries a nonzero cost-center ID and non-null
   * strings. Synthetic {@code 0L} never enters the dictionary (it resolves
   * to {@code "<synthetic>"} without registration), so committing it would
   * forge provenance; null strings would render ambiguously in the JFR
   * stream. Both refuse at construction, while empty strings stay legal as
   * the explicit unknown marker (matching the register/emptyToNull
   * convention). A disabled recording commits nothing.
   */

  /**
   * Fail-closed construction for one dictionary entry.
   * (See Note [Symbol dictionary entry shape]).
   *
   * @throws IllegalArgumentException if {@code costCenterId} is {@code 0L}
   * @throws NullPointerException if any string field is null (empty stays
   *     legal as the explicit unknown marker)
   */
  public static SymbolDictionaryEvent create(
      long costCenterId,
      String unit,
      String module,
      String binder,
      String srcSpan,
      String semanticHash) {
    if (costCenterId == 0L) {
      throw new IllegalArgumentException(
          "REFUSED: SymbolDictionary entry needs a nonzero cost-center ID");
    }
    Objects.requireNonNull(unit, "null SymbolDictionary unit");
    Objects.requireNonNull(module, "null SymbolDictionary module");
    Objects.requireNonNull(binder, "null SymbolDictionary binder");
    Objects.requireNonNull(srcSpan, "null SymbolDictionary srcSpan");
    Objects.requireNonNull(semanticHash, "null SymbolDictionary semanticHash");
    SymbolDictionaryEvent ev = new SymbolDictionaryEvent();
    ev.costCenterId = costCenterId;
    ev.unit = unit;
    ev.module = module;
    ev.binder = binder;
    ev.srcSpan = srcSpan;
    ev.semanticHash = semanticHash;
    return ev;
  }

  /**
   * Deterministic emission for one dictionary entry
   * (See Note [Symbol dictionary entry shape]): validates exactly like
   * {@link #create}, then commits only when a recording arms the event.
   *
   * @return {@code true} after a commit, {@code false} when no recording
   *     arms the event (nothing committed, nothing retained)
   * @throws IllegalArgumentException if {@code costCenterId} is {@code 0L}
   * @throws NullPointerException if any string field is null
   */
  public static boolean emitIfEnabled(
      long costCenterId,
      String unit,
      String module,
      String binder,
      String srcSpan,
      String semanticHash) {
    SymbolDictionaryEvent ev =
        create(costCenterId, unit, module, binder, srcSpan, semanticHash);
    if (!ev.isEnabled()) {
      return false;
    }
    ev.commit();
    return true;
  }
}
