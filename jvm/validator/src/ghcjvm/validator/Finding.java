// SPDX-License-Identifier: Apache-2.0
package ghcjvm.validator;

import java.util.ArrayList;
import java.util.Comparator;
import java.util.List;

/**
 * A validator finding: the rule broken, where, and why.
 *
 * <p>Ports {@code jstg2/finding.py}: {@code rule} is a {@code "V<section>.<number>"}
 * identifier, {@code path} a JSON pointer as a URI fragment ({@code "#"} is the
 * document), and {@code message} the human-readable cause.
 */
public record Finding(String rule, String path, String message) {

  // Note [V-opt rule order]
  // The V-opt rule (2.3-draft optimization facts) is not section-numbered;
  // like the oracle's rule_key it sorts after the numbered V1-V9 sections,
  // as (10, 0). Any other non-numeric rule sorts there too, so ordering a
  // refusal never throws on rule text: findings always come back ordered
  // instead of escaping the validator as an uncaught exception.
  /**
   * Orders rules by section, then number, so {@code V2.5} sorts before
   * {@code V10.1}. Mirrors {@code rule_key}: a rule without a numeric
   * section and number (such as {@code V-opt}) sorts after every numbered
   * section. See Note [V-opt rule order].
   *
   * <p>See Note [B3 Validator Perf]: the key is parsed in place (no
   * substring allocation, no throwing parse), and {@link #sorted} decorates
   * once per finding instead of re-parsing on every comparison.
   */
  static int[] ruleKey(String rule) {
    // A numbered rule is exactly V<section>.<number> with ASCII digits on
    // both sides; anything else (V-opt, malformed text, overflow past int
    // range) sorts after every numbered section, as (10, 0).
    int dot = rule.indexOf('.', 1);
    if (dot < 0) {
      return new int[] {10, 0};
    }
    long section = parseDigits(rule, 1, dot);
    long number = parseDigits(rule, dot + 1, rule.length());
    if (section < 0 || number < 0 || section > Integer.MAX_VALUE || number > Integer.MAX_VALUE) {
      return new int[] {10, 0};
    }
    return new int[] {(int) section, (int) number};
  }

  /**
   * Parses {@code rule[from, to)} as ASCII digits, or returns -1 when empty,
   * non-digit, or past long range (callers bound it to int range).
   */
  private static long parseDigits(String rule, int from, int to) {
    if (from >= to) {
      return -1;
    }
    long value = 0;
    for (int k = from; k < to; k++) {
      char c = rule.charAt(k);
      if (c < '0' || c > '9') {
        return -1;
      }
      value = value * 10 + (c - '0');
      if (value > Integer.MAX_VALUE) {
        return -1;
      }
    }
    return value;
  }

  /**
   * Returns the findings ordered by rule. The sort is stable, so findings
   * sharing a rule keep their discovery order, exactly as in
   * {@code validate._sorted}.
   *
   * <p>See Note [B3 Validator Perf]: decorate-sort-undecorate computes each
   * rule key once (O(N) parses, O(N log N) integer comparisons) instead of
   * re-parsing both rules on every comparison.
   */
  static List<Finding> sorted(List<Finding> findings) {
    int n = findings.size();
    ArrayList<Finding> out = new ArrayList<>(findings);
    if (n < 2) {
      return out;
    }
    int[] sections = new int[n];
    int[] numbers = new int[n];
    for (int k = 0; k < n; k++) {
      int[] key = ruleKey(out.get(k).rule());
      sections[k] = key[0];
      numbers[k] = key[1];
    }
    Integer[] order = new Integer[n];
    for (int k = 0; k < n; k++) {
      order[k] = k;
    }
    // Arrays.sort on objects is stable: equal keys keep discovery order.
    java.util.Arrays.sort(
        order,
        Comparator.comparingInt((Integer k) -> sections[k]).thenComparingInt(k -> numbers[k]));
    ArrayList<Finding> ordered = new ArrayList<>(n);
    for (int k = 0; k < n; k++) {
      ordered.add(out.get(order[k]));
    }
    return ordered;
  }

  @Override
  public String toString() {
    return rule.concat(": ").concat(path).concat(": ").concat(message);
  }
}
