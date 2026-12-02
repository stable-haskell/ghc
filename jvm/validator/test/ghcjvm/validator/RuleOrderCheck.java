// SPDX-License-Identifier: Apache-2.0
package ghcjvm.validator;

import java.util.ArrayList;
import java.util.List;

/**
 * Rule-ordering checks for {@link Finding#sorted} (INV-QUAL-007 regression
 * leg for the V-opt ordering crash: sorting a refusal containing the
 * non-section-numbered {@code V-opt} rule used to escape
 * {@link Validator#validate} as an uncaught
 * {@link StringIndexOutOfBoundsException} instead of returning ordered
 * findings).
 *
 * <p>Positive legs pin the oracle {@code rule_key} contract (numeric
 * sections order by section then number, {@code V-opt} sorts after every
 * numbered section); negative legs feed malformed rule text and assert the
 * ordering never throws.
 */
public final class RuleOrderCheck {
  private static int checks;

  private RuleOrderCheck() {}

  private static void check(String name, boolean condition) {
    if (!condition) {
      throw new AssertionError(name);
    }
    checks++;
    System.out.println("ok " + name);
  }

  private static List<String> rules(List<Finding> findings) {
    ArrayList<String> out = new ArrayList<>();
    for (Finding finding : findings) {
      out.add(finding.rule());
    }
    return out;
  }

  public static void main(String[] args) {
    // Regression: the exact pre-fix failure sorted a two-finding refusal
    // carrying V-opt and threw StringIndexOutOfBoundsException.
    List<Finding> refusal =
        List.of(
            new Finding("V-opt", "#/bindings/0/binds/0", "optimization facts need 2.3-draft"),
            new Finding("V2.5", "#/requires/0", "unused feature"));
    List<Finding> ordered = Finding.sorted(new ArrayList<>(refusal));
    check("vopt-refusal-sorts-without-throwing", ordered.size() == 2);
    check("vopt-sorts-after-numbered-sections", rules(ordered).equals(List.of("V2.5", "V-opt")));

    // Positive: numeric sections order by section, then number.
    List<Finding> numeric =
        Finding.sorted(
            new ArrayList<>(
                List.of(
                    new Finding("V9.4", "#/externals/0", "c"),
                    new Finding("V10.1", "#/x", "b"),
                    new Finding("V2.5", "#/requires/0", "a"))));
    check(
        "numeric-sections-order-by-section-then-number",
        rules(numeric).equals(List.of("V2.5", "V9.4", "V10.1")));

    // Positive: equal rules keep discovery order (stable sort).
    Finding first = new Finding("V2.5", "#/a", "first");
    Finding second = new Finding("V2.5", "#/b", "second");
    List<Finding> stable = Finding.sorted(new ArrayList<>(List.of(second, first)));
    check("equal-rules-keep-discovery-order", stable.get(0).path().equals("#/b"));

    // Negative: malformed rule text never throws and sorts last.
    for (String bad :
        new String[] {"V-opt", "", "V", "V.", ".1", "Vx", "banana", "V99999999999999999999.1"}) {
      List<Finding> mixed =
          Finding.sorted(
              new ArrayList<>(
                  List.of(new Finding(bad, "#/x", "m"), new Finding("V1.1", "#", "n"))));
      check(
          "malformed-rule-" + (bad.isEmpty() ? "empty" : bad) + "-sorts-last-without-throwing",
          rules(mixed).equals(List.of("V1.1", bad)));
    }

    // Negative: the null-document precondition still fails loudly, never silently.
    boolean npe = false;
    try {
      Validator.validate(null);
    } catch (NullPointerException e) {
      npe = true;
    }
    check("null-document-throws-nullpointerexception", npe);

    System.out.println("RuleOrderCheck: " + checks + " checks passed");
  }
}
