// SPDX-License-Identifier: Apache-2.0
package ghcjvm.compiler.driver;

import java.io.PrintStream;
import java.util.ArrayList;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;

/**
 * Driver diagnostics and per-phase wall timings.
 *
 * <p>Two separate records, never mixed: {@link #note} appends to an
 * unordered event log (diagnostic text only, no timing claim), while
 * {@link #mark}/{@link #done} measures one phase's wall time between
 * its two calls. {@link #timings} reports the measured per-phase
 * elapsed nanos — actual phase durations, not cumulative
 * since-start timestamps mislabeled as per-phase.
 *
 * <p>Emission mirrors the reference driver: one {@code timing:
 * <phase> <secs>s} line per measured phase, stderr only, and only
 * when the request asked for timings.
 */
public final class Diagnostics {
  /** One diagnostic log entry (text only; never a timing claim). */
  public record Event(String phase, String detail) {}

  private final List<Event> events = new ArrayList<>();
  private final Map<String, Long> marks = new LinkedHashMap<>();
  private final Map<String, Long> elapsed = new LinkedHashMap<>();

  /** Records a diagnostic log entry in the calling phase. */
  public synchronized void note(String phase, String detail) {
    events.add(new Event(phase, detail == null ? "" : detail));
  }

  /** Starts the wall clock for {@code phase}. */
  public synchronized void mark(String phase) {
    marks.put(phase, System.nanoTime());
  }

  /**
   * Stops the wall clock for {@code phase} and records its elapsed
   * nanos. A {@code done} without a {@code mark} is a no-op, exactly
   * like the reference timing helper.
   */
  public synchronized void done(String phase, String detail) {
    Long start = marks.remove(phase);
    if (start == null) {
      return;
    }
    elapsed.put(phase, System.nanoTime() - start);
    events.add(new Event(phase, detail == null ? "" : detail));
  }

  /** A copy of the log entries in order. */
  public synchronized List<Event> events() {
    return List.copyOf(events);
  }

  /** Measured per-phase elapsed nanos, in first-measured order. */
  public synchronized Map<String, Long> timings() {
    return Map.copyOf(new LinkedHashMap<>(elapsed));
  }

  /** Emits per-phase timing lines; a no-op when {@code enabled} is false. */
  public synchronized void emit(boolean enabled, PrintStream out) {
    if (!enabled) {
      return;
    }
    // AB3: single-pass driver scans render the whole report into one
    // pre-sized buffer with a single write. Bytes are identical to one
    // println per phase: StringBuilder.append(double) spells
    // Double.toString exactly like string concatenation, and print of
    // the joined lines spells println's separator per line.
    StringBuilder report = new StringBuilder(elapsed.size() * 64);
    String separator = System.lineSeparator();
    for (Map.Entry<String, Long> timing : elapsed.entrySet()) {
      report.append("timing: ").append(timing.getKey()).append(' ')
          .append(timing.getValue() / 1_000_000_000.0).append('s').append(separator);
    }
    out.print(report.toString());
  }
}
