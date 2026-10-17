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

  /**
   * Orders rules by section, then number, so {@code V2.5} sorts before
   * {@code V10.1}. Mirrors {@code rule_key}.
   */
  static int[] ruleKey(String rule) {
    int dot = rule.indexOf('.', 1);
    return new int[] {
      Integer.parseInt(rule.substring(1, dot)), Integer.parseInt(rule.substring(dot + 1))
    };
  }

  private static final Comparator<Finding> RULE_ORDER =
      Comparator.comparingInt((Finding f) -> ruleKey(f.rule())[0])
          .thenComparingInt(f -> ruleKey(f.rule())[1]);

  /**
   * Returns the findings ordered by rule. The sort is stable, so findings
   * sharing a rule keep their discovery order, exactly as in
   * {@code validate._sorted}.
   */
  static List<Finding> sorted(List<Finding> findings) {
    ArrayList<Finding> out = new ArrayList<>(findings);
    out.sort(RULE_ORDER);
    return out;
  }

  @Override
  public String toString() {
    return rule + ": " + path + ": " + message;
  }
}
