// SPDX-License-Identifier: Apache-2.0
package ghcjvm.storage;

import java.util.Random;

/**
 * Seeded input data shared by both representations, so host-object and
 * handle/slab runs traverse the same logical graph with the same payloads.
 *
 * <p>{@link java.util.Random} is used deliberately: its sequence is specified
 * exactly by the JDK, so the frozen seed reproduces byte-identical payloads and
 * permutations on any conforming JVM. The values are computed at run time and
 * stored in an array, so they are not compile-time constants the JIT could fold
 * into the benchmark body.
 *
 * @param payload   per-node int payload
 * @param perm      a permutation of 0..n-1 used as the shuffled link order
 * @param sum       sum of all payloads, computed here and used as the
 *                  independent expected checksum for every workload
 */
public record Fixture(int[] payload, int[] perm, long sum) {

  public static Fixture of(int n, long seed) {
    Random rng = new Random(seed);
    int[] payload = new int[n];
    long sum = 0;
    for (int i = 0; i < n; i++) {
      // Bounded so the long accumulator cannot overflow for any n we run.
      payload[i] = rng.nextInt(1 << 20);
      sum += payload[i];
    }
    int[] perm = new int[n];
    for (int i = 0; i < n; i++) {
      perm[i] = i;
    }
    // Fisher-Yates with the same seeded generator.
    for (int i = n - 1; i > 0; i--) {
      int j = rng.nextInt(i + 1);
      int t = perm[i];
      perm[i] = perm[j];
      perm[j] = t;
    }
    return new Fixture(payload, perm, sum);
  }

  public int size() {
    return payload.length;
  }

  /**
   * Order-sensitive fold along a visit order. Not invariant under permutation,
   * so a flat {@code payload[]} scan cannot match a shuffled chase.
   */
  public long foldVisit(boolean shuffled) {
    long acc = 0;
    final int[] p = payload;
    if (shuffled) {
      final int[] order = perm;
      for (int i = 0; i < p.length; i++) {
        acc = acc * 31 + p[order[i]];
      }
    } else {
      for (int i = 0; i < p.length; i++) {
        acc = acc * 31 + p[i];
      }
    }
    return acc;
  }
}
