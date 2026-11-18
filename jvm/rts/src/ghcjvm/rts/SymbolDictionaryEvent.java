// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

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
}
