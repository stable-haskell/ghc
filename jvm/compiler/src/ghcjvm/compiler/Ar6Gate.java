// SPDX-License-Identifier: Apache-2.0
package ghcjvm.compiler;

import java.util.ArrayList;
import java.util.Collection;
import java.util.LinkedHashSet;
import java.util.List;
import java.util.Map;
import java.util.TreeSet;

/**
 * Exact AR-6 comparison. A name on only one side, a missing specs row, or a
 * count mismatch is a failure. {@code __test_*} primop names are not production
 * rows. No other name is dropped.
 */
public final class Ar6Gate {
  private Ar6Gate() {}

  /**
   * @param specArity arity/results for each production primop, {@code [arity, results]}
   */
  public static List<String> failures(
      Collection<String> fileNames,
      Collection<String> primopNames,
      Map<String, int[]> specs,
      Map<String, int[]> specArity) {
    LinkedHashSet<String> fromFile = new LinkedHashSet<>();
    for (String n : fileNames) {
      if (n != null && !n.isBlank()) {
        fromFile.add(n.trim());
      }
    }
    LinkedHashSet<String> fromPrimops = new LinkedHashSet<>();
    for (String n : primopNames) {
      if (n != null && !n.startsWith("__test_")) {
        fromPrimops.add(n);
      }
    }
    List<String> failures = new ArrayList<>();
    if (fromFile.size() != fromPrimops.size() || specs.size() != fromFile.size()) {
      failures.add(
          "count file=" + fromFile.size()
              + " primops=" + fromPrimops.size()
              + " specs=" + specs.size());
    }
    // B3: the sorted diffs are failure detail only; skip both TreeSet builds
    // (plus two removeAll passes) when the name sets already agree.
    if (!fromFile.equals(fromPrimops)) {
      TreeSet<String> onlyFile = new TreeSet<>(fromFile);
      onlyFile.removeAll(fromPrimops);
      TreeSet<String> onlyPrimops = new TreeSet<>(fromPrimops);
      onlyPrimops.removeAll(fromFile);
      if (!onlyFile.isEmpty() || !onlyPrimops.isEmpty()) {
        failures.add("names only-file=" + onlyFile + " only-primops=" + onlyPrimops);
      }
    }
    // B3: Set.equals is order-insensitive, so no TreeSet copy of the key set.
    if (!fromFile.equals(specs.keySet())) {
      failures.add("specs-keys");
    }
    for (String n : fromPrimops) {
      int[] want = specs.get(n);
      if (want == null) {
        failures.add(n + ": missing from implemented-specs.tsv");
        continue;
      }
      int[] live = specArity.get(n);
      if (live == null || live.length < 2 || live[0] != want[0] || live[1] != want[1]) {
        failures.add(n + ": arity/results mismatch");
      }
    }
    return failures;
  }
}
