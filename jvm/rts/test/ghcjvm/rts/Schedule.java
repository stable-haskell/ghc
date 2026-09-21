// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.util.Collections;
import java.util.List;

/**
 * Seed holder for owner-step sessions.
 *
 * <p>Exploration decision points ({@code WHEN_*}/{@code WHICH_FIBER}) and the
 * exploration self-check are deferred to W1.1-explore; this class no longer
 * records harness-only alternatives. Signature stays empty on the gate path.
 */
public final class Schedule {
  private final long seed;

  /** Seeded schedule (seed recorded for evidence; no decision-point log). */
  public Schedule(long seed) {
    this.seed = seed;
  }

  /**
   * Fixed alternative sequence retained for API compatibility with scenario
   * {@code run(id, seed, script)} callers; alternatives are ignored until
   * W1.1-explore lands real RTS-choice points.
   */
  public Schedule(List<Integer> alternatives) {
    this.seed = alternatives == null ? 0L : alternatives.size();
  }

  public long seed() {
    return seed;
  }

  /** Always empty on this tip (exploration deferred). */
  public String signature() {
    return "";
  }

  public List<String> decisions() {
    return Collections.emptyList();
  }

  public void resetLog() {
    // no-op
  }
}
