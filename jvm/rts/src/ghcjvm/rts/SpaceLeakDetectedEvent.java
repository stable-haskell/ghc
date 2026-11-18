// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import jdk.jfr.Category;
import jdk.jfr.Event;
import jdk.jfr.Label;
import jdk.jfr.Name;
import jdk.jfr.StackTrace;

/**
 * Deterministic space-leak abort report (Slice 3 oracle).
 *
 * <p>Emitted by {@link CausalJfrTelemetry} when a fiber's live {@code
 * ThunkUpdate} nesting exceeds the configured limit. Carries both raw IDs
 * and the resolved human symbols ({@code Module.binder (file:line)}) so a
 * JFR dump alone names the offending lazy producer and its forcing
 * consumer.
 */
@Name("ghcjvm.SpaceLeakDetected")
@Label("GHC-JVM Space Leak Detected")
@Category({"GHC-JVM", "Laziness"})
@StackTrace(false)
public final class SpaceLeakDetectedEvent extends Event {
  /** Lexical cost-center ID of the over-limit (producer) thunk. */
  @Label("Producer Cost-Center ID")
  public long producerCostCenterId;

  /** Lexical cost-center ID of the forcing (consumer) context. */
  @Label("Consumer Cost-Center ID")
  public long consumerCostCenterId;

  /** Live ThunkUpdate nesting when the limit fired. */
  @Label("Depth")
  public int depth;

  /** Configured limit that fired. */
  @Label("Max Allowed Depth")
  public int maxAllowedDepth;

  /** Resolved human symbol of the producer. */
  @Label("Producer Symbol")
  public String producerSymbol;

  /** Resolved human symbol of the consumer. */
  @Label("Consumer Symbol")
  public String consumerSymbol;
}
