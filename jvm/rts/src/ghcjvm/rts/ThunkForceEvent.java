// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import jdk.jfr.Category;
import jdk.jfr.Event;
import jdk.jfr.Label;
import jdk.jfr.Name;
import jdk.jfr.StackTrace;

/**
 * One thunk force attribution (Slice 3 causal laziness telemetry).
 *
 * <p>Emitted from {@link ThunkUpdate#run} when causal tracking is enabled
 * and a JFR recording enables this event. {@code producerCostCenterId} is
 * the forced thunk's lexical cost center ({@link Info#lexicalCostCenterId}),
 * {@code consumerCostCenterId} is the forcing context's ID, and {@code
 * depth} is the live {@code ThunkUpdate} nesting at force time ({@code
 * depthAfterPop + 1}).
 */
@Name("ghcjvm.ThunkForce")
@Label("GHC-JVM Thunk Force")
@Category({"GHC-JVM", "Laziness"})
@StackTrace(false)
public final class ThunkForceEvent extends Event {
  /** Lexical cost-center ID of the forced (producer) thunk. */
  @Label("Producer Cost-Center ID")
  public long producerCostCenterId;

  /** Lexical cost-center ID of the forcing (consumer) context. */
  @Label("Consumer Cost-Center ID")
  public long consumerCostCenterId;

  /** Live ThunkUpdate nesting at force time. */
  @Label("Depth")
  public int depth;
}
