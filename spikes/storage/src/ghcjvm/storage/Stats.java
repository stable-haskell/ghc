// SPDX-License-Identifier: Apache-2.0
package ghcjvm.storage;

import java.util.Arrays;

/**
 * A distribution, never a single number. Percentiles use nearest-rank on the
 * sorted sample, so every reported value is an observed measurement rather
 * than an interpolation.
 */
public record Stats(int n, double min, double p25, double median, double p75, double p95,
                    double max, double mean, double stddev) {

  public static Stats of(long[] nanos, int iterations) {
    double[] perOp = new double[nanos.length];
    for (int i = 0; i < nanos.length; i++) {
      perOp[i] = (double) nanos[i] / iterations;
    }
    double[] s = perOp.clone();
    Arrays.sort(s);
    double sum = 0;
    for (double v : s) {
      sum += v;
    }
    double mean = sum / s.length;
    double var = 0;
    for (double v : s) {
      var += (v - mean) * (v - mean);
    }
    // Sample standard deviation.
    double sd = s.length > 1 ? Math.sqrt(var / (s.length - 1)) : 0.0;
    return new Stats(s.length, s[0], q(s, 25), q(s, 50), q(s, 75), q(s, 95),
        s[s.length - 1], mean, sd);
  }

  private static double q(double[] sorted, int pct) {
    int rank = (int) Math.ceil(pct / 100.0 * sorted.length);
    if (rank < 1) {
      rank = 1;
    }
    if (rank > sorted.length) {
      rank = sorted.length;
    }
    return sorted[rank - 1];
  }

  public String row(String id) {
    return String.format(
        "%-24s  N=%-4d  min=%9.3f  p25=%9.3f  med=%9.3f  p75=%9.3f  p95=%9.3f  max=%9.3f"
            + "  mean=%9.3f  sd=%8.3f",
        id, n, min, p25, median, p75, p95, max, mean, stddev);
  }
}
