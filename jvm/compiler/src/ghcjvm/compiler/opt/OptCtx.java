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

  private final boolean lintEnabled;
  private final int maxLambdaLiftFree;
  private final Map<String, long[]> matched = new LinkedHashMap<>();
  private final Map<String, long[]> rewritten = new LinkedHashMap<>();
  private final Map<String, Map<String, Long>> counters = new LinkedHashMap<>();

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
    matched.computeIfAbsent(pass, k -> new long[1])[0]++;
    counters.computeIfAbsent(pass, k -> new LinkedHashMap<>())
        .merge("matched/" + rule, 1L, Long::sum);
  }

  /** Record one successful rewrite for {@code pass}/{@code rule}. */
  public synchronized void recordRewrite(String pass, String rule) {
    rewritten.computeIfAbsent(pass, k -> new long[1])[0]++;
    counters.computeIfAbsent(pass, k -> new LinkedHashMap<>())
        .merge("rewrote/" + rule, 1L, Long::sum);
  }

  /** Snapshot of the stats collected for {@code pass} so far. */
  public synchronized PassStats statsFor(String pass) {
    long m = matched.containsKey(pass) ? matched.get(pass)[0] : 0L;
    long r = rewritten.containsKey(pass) ? rewritten.get(pass)[0] : 0L;
    Map<String, Long> c = counters.containsKey(pass)
        ? Map.copyOf(counters.get(pass))
        : Map.of();
    return new PassStats(m, r, c);
  }

  /** Total rewritten sites across every pass. */
  public synchronized long totalRewrites() {
    long total = 0;
    for (long[] r : rewritten.values()) {
      total += r[0];
    }
    return total;
  }

  /**
   * Wave 28B Gate-1: every pass with any recorded match, rewrite, or
   * counter, in first-seen order (callers sort for determinism).
   */
  public synchronized java.util.Set<String> passNames() {
    java.util.LinkedHashSet<String> out = new java.util.LinkedHashSet<>();
    out.addAll(matched.keySet());
    out.addAll(rewritten.keySet());
    out.addAll(counters.keySet());
    return out;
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
    boolean first = true;
    for (String pass : new TreeMap<>(counters).keySet()) {
      if (!first) {
        sb.append(',');
      }
      first = false;
      PassStats s = statsFor(pass);
      sb.append('"').append(pass).append('"');
      sb.append("{\"counters\":{");
      boolean f2 = true;
      for (Map.Entry<String, Long> e : new TreeMap<>(s.counters()).entrySet()) {
        if (!f2) {
          sb.append(',');
        }
        f2 = false;
        sb.append('"').append(e.getKey()).append('"').append(':').append(e.getValue());
      }
      sb.append("},\"matched\":").append(s.matchedSites());
      sb.append(",\"rewrote\":").append(s.rewrittenSites()).append('}');
    }
    for (String pass : new TreeMap<>(matched).keySet()) {
      if (counters.containsKey(pass)) {
        continue;
      }
      if (!first) {
        sb.append(',');
      }
      first = false;
      PassStats s = statsFor(pass);
      sb.append('"').append(pass).append('"');
      sb.append("{\"counters\":{},\"matched\":").append(s.matchedSites());
      sb.append(",\"rewrote\":").append(s.rewrittenSites()).append('}');
    }
    sb.append("},\"unit\":");
    appendJsonString(sb, unit);
    sb.append('}');
    return sb.toString();
  }

  private static void appendJsonString(StringBuilder sb, String s) {
    sb.append('"');
    for (int i = 0; i < s.length(); i++) {
      char c = s.charAt(i);
      if (c == '"') {
        sb.append("\\\"");
      } else if (c == '\\') {
        sb.append("\\\\");
      } else if (c < 0x20) {
        sb.append(String.format("\\u%04x", (int) c));
      } else {
        sb.append(c);
      }
    }
    sb.append('"');
  }
}
