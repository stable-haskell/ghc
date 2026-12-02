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
   */
  static int[] ruleKey(String rule) {
    int dot = rule.indexOf('.', 1);
    if (dot >= 0 && isDigits(rule.substring(1, dot)) && isDigits(rule.substring(dot + 1))) {
      try {
        return new int[] {
          Integer.parseInt(rule.substring(1, dot)), Integer.parseInt(rule.substring(dot + 1))
        };
      } catch (NumberFormatException e) {
        // A numeric section past int range is not a real engine rule.
      }
    }
    return new int[] {10, 0};
  }

  private static boolean isDigits(String text) {
    if (text.isEmpty()) {
      return false;
    }
    for (int k = 0; k < text.length(); k++) {
      if (!Character.isDigit(text.charAt(k))) {
        return false;
      }
    }
    return true;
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
