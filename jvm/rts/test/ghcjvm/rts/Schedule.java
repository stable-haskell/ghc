// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.util.ArrayList;
import java.util.Collections;
import java.util.List;
import java.util.Random;

/**
 * A′ schedule: harness-owned alternatives only at reachable decision points
 * (design-r2 §4). Production phases never consult this object.
 *
 * <p>Schedule signature = ordered {@code (decision_point_id, alternative_index)}
 * log — also the replay key.
 */
public final class Schedule {
  /** Reachable decision-point kinds (design-r2 §4). */
  public enum Point {
    WHICH_FIBER,
    WHEN_DRAIN,
    WHEN_POST,
    POST_ORDER
  }

  public record Decision(Point point, int alternative) {}

  private final List<Decision> log = new ArrayList<>();
  private final List<Integer> script;
  private int cursor;
  private final Random rng;
  private final boolean exhaustiveScript;

  /** Seeded random schedule (S_scenario seeds). */
  public Schedule(long seed) {
    this.script = null;
    this.exhaustiveScript = false;
    this.rng = new Random(seed);
    this.cursor = 0;
  }

  /** Fixed alternative sequence for exhaustive / replay. */
  public Schedule(List<Integer> alternatives) {
    this.script = List.copyOf(alternatives);
    this.exhaustiveScript = true;
    this.rng = null;
    this.cursor = 0;
  }

  /** Choose among {@code nAlts} (≥1) alternatives at {@code point}. */
  public int choose(Point point, int nAlts) {
    if (nAlts < 1) {
      throw new IllegalArgumentException("nAlts");
    }
    int alt;
    if (exhaustiveScript) {
      if (cursor >= script.size()) {
        alt = 0;
      } else {
        alt = Math.floorMod(script.get(cursor), nAlts);
        cursor++;
      }
    } else {
      alt = rng.nextInt(nAlts);
    }
    log.add(new Decision(point, alt));
    return alt;
  }

  public List<Decision> decisions() {
    return Collections.unmodifiableList(log);
  }

  /** Compact signature string for digests / evidence. */
  public String signature() {
    StringBuilder sb = new StringBuilder();
    for (int i = 0; i < log.size(); i++) {
      if (i > 0) {
        sb.append(';');
      }
      Decision d = log.get(i);
      sb.append(d.point().name()).append(':').append(d.alternative());
    }
    return sb.toString();
  }

  public void resetLog() {
    log.clear();
    cursor = 0;
  }
}
