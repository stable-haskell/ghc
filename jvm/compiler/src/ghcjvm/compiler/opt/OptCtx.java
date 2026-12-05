// SPDX-License-Identifier: Apache-2.0
package ghcjvm.compiler.opt;

import java.util.LinkedHashMap;
import java.util.Map;
import java.util.TreeMap;

/**
 * Wave 28B: configuration and deterministic per-pass statistics receipt
 * for the {@code JstgOpt} pipeline (Gate 1 {@code --stats-json} precursor).
 */
public final class OptCtx {
  /** Per-pass counters. */
  public record PassStats(long matchedSites, long rewrittenSites, Map<String, Long> counters) {}

  /**
   * Note [Single-row pass counters]
   * ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
   * One row per pass holds the match count, the rewrite count, and the
   * per-rule counters together. The old shape kept three parallel maps
   * (two {@code long[1]} maps plus a counters map), so every record call
   * probed two top-level maps and every stats snapshot merged three
   * key sets; the single row probes once and snapshots once, with the
   * same first-seen pass order and the same rendered bytes. The
   * {@code "matched/"}/{@code "rewrote/"} rule-counter prefixes are
   * hoisted constants so the per-call concatenation shares one
   * {@code String} each; failure/stats rendering ({@code toStatsJson})
   * walks one sorted row map instead of two.
   */
  private static final String MATCHED_PREFIX = "matched/";
  private static final String REWROTE_PREFIX = "rewrote/";

  /** One pass's counters: single row instead of three parallel maps. */
  private static final class Row {
    long matched;
    long rewritten;
    final Map<String, Long> counters = new LinkedHashMap<>();
  }

  private final boolean lintEnabled;
  private final int maxLambdaLiftFree;
  private final Map<String, Row> rows = new LinkedHashMap<>();

  /** Default configuration: lint on, at most 4 lifted free variables. */
  public OptCtx() {
    this(true, 4);
  }

  /** Full configuration: lint flag plus lambda-lift free-variable budget. */
  public OptCtx(boolean lintEnabled, int maxLambdaLiftFree) {
    this.lintEnabled = lintEnabled;
    this.maxLambdaLiftFree = maxLambdaLiftFree;
  }

  /** True when pre/post-pass {@link JstgVerify} linting is enforced. */
  public boolean lintEnabled() {
    return lintEnabled;
  }

  /** Maximum {@code Closure.free()} size {@code LambdaLiftPass} will lift. */
  public int maxLambdaLiftFree() {
    return maxLambdaLiftFree;
  }

  /** Record one candidate site for {@code pass}/{@code rule}. */
  public synchronized void recordMatch(String pass, String rule) {
    Row row = rows.computeIfAbsent(pass, k -> new Row());
    row.matched++;
    row.counters.merge(MATCHED_PREFIX + rule, 1L, Long::sum);
  }

  /** Record one successful rewrite for {@code pass}/{@code rule}. */
  public synchronized void recordRewrite(String pass, String rule) {
    Row row = rows.computeIfAbsent(pass, k -> new Row());
    row.rewritten++;
    row.counters.merge(REWROTE_PREFIX + rule, 1L, Long::sum);
  }

  /** Snapshot of the stats collected for {@code pass} so far. */
  public synchronized PassStats statsFor(String pass) {
    Row row = rows.get(pass);
    if (row == null) {
      return new PassStats(0L, 0L, Map.of());
    }
    return new PassStats(row.matched, row.rewritten, Map.copyOf(row.counters));
  }

  /** Total rewritten sites across every pass. */
  public synchronized long totalRewrites() {
    long total = 0;
    for (Row row : rows.values()) {
      total += row.rewritten;
    }
    return total;
  }

  /**
   * Wave 28B Gate-1: every pass with any recorded match, rewrite, or
   * counter, in first-seen order (callers sort for determinism).
   */
  public synchronized java.util.Set<String> passNames() {
    return new java.util.LinkedHashSet<>(rows.keySet());
  }

  /**
   * Deterministic stats JSON with sorted keys, ready for Gate 1
   * {@code --stats-json} / {@code META-INF/ghcjvm/lowering-stats.json}.
   */
  public synchronized String toStatsJson(String unit, String module) {
    StringBuilder sb = new StringBuilder();
    sb.append("{\"module\":");
    appendJsonString(sb, module);
    sb.append(",\"passes\":{");
    // One sorted walk over the single row map (see Note [Single-row
    // pass counters]); rows without counters render "counters":{}
    // exactly as the old two-loop shape did.
    boolean first = true;
    for (Map.Entry<String, Row> re : new TreeMap<>(rows).entrySet()) {
      if (!first) {
        sb.append(',');
      }
      first = false;
      Row row = re.getValue();
      sb.append('"').append(re.getKey()).append('"');
      sb.append("{\"counters\":{");
      boolean f2 = true;
      for (Map.Entry<String, Long> e : new TreeMap<>(row.counters).entrySet()) {
        if (!f2) {
          sb.append(',');
        }
        f2 = false;
        sb.append('"').append(e.getKey()).append('"').append(':').append(e.getValue());
      }
      sb.append("},\"matched\":").append(row.matched);
      sb.append(",\"rewrote\":").append(row.rewritten).append('}');
    }
    sb.append("},\"unit\":");
    appendJsonString(sb, unit);
    sb.append('}');
    return sb.toString();
  }

  /** Lowercase hex digits for the cold control-char escape below. */
  private static final char[] HEX = "0123456789abcdef".toCharArray();

  private static void appendJsonString(StringBuilder sb, String s) {
    sb.append('"');
    for (int i = 0; i < s.length(); i++) {
      char c = s.charAt(i);
      if (c == '"') {
        sb.append("\\\"");
      } else if (c == '\\') {
        sb.append("\\\\");
      } else if (c < 0x20) {
        // Manual 4-digit escape: identical bytes to %04x with no
        // Formatter allocation on this cold path.
        sb.append("\\u");
        sb.append(HEX[(c >> 12) & 0xF]);
        sb.append(HEX[(c >> 8) & 0xF]);
        sb.append(HEX[(c >> 4) & 0xF]);
        sb.append(HEX[c & 0xF]);
      } else {
        sb.append(c);
      }
    }
    sb.append('"');
  }
}
