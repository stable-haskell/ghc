// SPDX-License-Identifier: Apache-2.0
package ghcjvm.validator;

import java.nio.charset.StandardCharsets;
import java.util.ArrayList;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;

/**
 * Single-pass/allocation check for the B3 validator slice (INV-QUAL-007).
 *
 * <p>Covers the B3 rewrites: the in-place {@link Finding#ruleKey} parse, the
 * decorate-sort-undecorate {@link Finding#sorted}, the {@code concat}-only
 * hot paths with {@code cold*} refusal builders (including the shared
 * {@link Semantics#show} renderer), the pre-sized collections, and the
 * single-pass O(N) index builders.
 *
 * <p>Regression legs pin the exact pre-change verdicts and messages recorded
 * before the optimization (identical refusal text and rule order on the same
 * bytes). Positive legs accept valid general, boundary, and generated
 * inputs. Negative legs refuse malformed, out-of-contract, and over-deep
 * inputs deterministically.
 */
public final class PerfValidatorB3Check {
  private static int checks;

  private PerfValidatorB3Check() {}

  private static void check(String name, boolean condition) {
    if (!condition) {
      throw new AssertionError(name);
    }
    checks++;
    System.out.println("ok " + name);
  }

  private static void checkKey(String name, int[] got, int section, int number) {
    check(name, got.length == 2 && got[0] == section && got[1] == number);
  }

  private static Value.Str s(String text) {
    return new Value.Str(text);
  }

  private static Value.Num n(int value) {
    return new Value.Num(value);
  }

  private static Value.Bool b(boolean flag) {
    return new Value.Bool(flag);
  }

  private static Value.Obj o(Object... kv) {
    LinkedHashMap<String, Value> fields = new LinkedHashMap<>();
    for (int k = 0; k < kv.length; k += 2) {
      fields.put((String) kv[k], (Value) kv[k + 1]);
    }
    return new Value.Obj(fields);
  }

  private static Value.Arr a(Value... items) {
    ArrayList<Value> list = new ArrayList<>(items.length);
    for (Value item : items) {
      list.add(item);
    }
    return new Value.Arr(list);
  }

  private static Value.Arr arr(List<Value> items) {
    return new Value.Arr(new ArrayList<>(items));
  }

  /** A global binding identity in the generated module. */
  private static Value global(String module, String name) {
    return o(
        "entity", s("binding"),
        "module", s(module),
        "name", s(name),
        "ns", s("v"),
        "unit", s("u"));
  }

  /** The minimal valid document: every section present, no constructs. */
  private static Value.Obj minimalDoc(String module, List<Value> bindings) {
    return o(
        "bindings", arr(bindings),
        "constructors", a(),
        "externals", a(),
        "format", s("jstg"),
        "interface", o("hash", s("0123456789abcdef0123456789abcdef"), "imports", a()),
        "module", o("name", s(module), "unit", s("u")),
        "opt", s(""),
        "opt_flags", a(),
        "producer", o("frontend", s("f"), "ghc", s("g")),
        "profile", o("jstg_abi", s("jstg-2.2-draft"), "machine_model", s("jvm64"),
            "profile_id", s("p"), "source_profile", s("s"), "word_bits", n(64)),
        "requires", a(),
        "tycons", a(),
        "version", s("2.2-draft"));
  }

  private static byte[] bytes(Value value) {
    return Canonical.render(value);
  }

  /** One closure item calling {@code fun} with no arguments. */
  private static Value bindItem(Value id, Value fun) {
    Value body = o("args", a(), "e", s("app"), "fun", fun);
    Value rhs =
        o("args", a(), "body", body, "ccs", s("current"), "free", a(),
            "kind", s("closure"), "update", s("single-entry"));
    Value bind =
        o("binder", o("exported", b(true), "id", id, "reps", a()), "rhs", rhs);
    return o("binds", arr(List.of(bind)), "kind", s("bind"), "rec", b(false));
  }

  /** One string item with an empty-reps binder and canonical hex bytes. */
  private static Value stringItem(String module, String name, String hex) {
    Value binder =
        o("exported", b(false), "id", global(module, name), "reps", a());
    return o("binder", binder, "bytes", s(hex), "kind", s("string"));
  }

  public static void main(String[] args) {
    // ---- Regression: in-place ruleKey parses exactly like the old pair ----
    checkKey("rulekey-numbered", Finding.ruleKey("V2.5"), 2, 5);
    checkKey("rulekey-double-digit", Finding.ruleKey("V10.1"), 10, 1);
    checkKey("rulekey-max-int", Finding.ruleKey("V2147483647.2147483647"), 2147483647, 2147483647);
    checkKey("rulekey-vopt-sorts-last", Finding.ruleKey("V-opt"), 10, 0);
    checkKey("rulekey-bare-v", Finding.ruleKey("V"), 10, 0);
    checkKey("rulekey-empty-number", Finding.ruleKey("V1."), 10, 0);
    checkKey("rulekey-non-digit", Finding.ruleKey("Vx.1"), 10, 0);
    checkKey("rulekey-no-dot", Finding.ruleKey("V12"), 10, 0);
    checkKey("rulekey-int-overflow", Finding.ruleKey("V9999999999.1"), 10, 0);
    checkKey("rulekey-long-overflow", Finding.ruleKey("V99999999999999999999.1"), 10, 0);
    checkKey("rulekey-empty", Finding.ruleKey(""), 10, 0);

    // Regression: decorate-sort-undecorate keeps oracle order + stability.
    List<Finding> refusal =
        new ArrayList<>(
            List.of(
                new Finding("V-opt", "#/bindings/0/binds/0", "optimization facts need 2.3-draft"),
                new Finding("V2.5", "#/requires/0", "unused feature"),
                new Finding("V9.4", "#/externals/0", "c"),
                new Finding("V2.5", "#/requires/1", "second")));
    List<Finding> ordered = Finding.sorted(refusal);
    List<String> rules = new ArrayList<>(ordered.size());
    for (Finding finding : ordered) {
      rules.add(finding.rule());
    }
    check("sorted-vopt-last", rules.get(3).equals("V-opt"));
    check("sorted-full-order", rules.equals(List.of("V2.5", "V2.5", "V9.4", "V-opt")));
    check(
        "sorted-stable-equal-rules",
        ordered.get(0).path().equals("#/requires/0")
            && ordered.get(1).path().equals("#/requires/1"));
    // The input list is never mutated by the sort.
    check(
        "sorted-input-untouched",
        refusal.get(0).rule().equals("V-opt") && refusal.get(1).rule().equals("V2.5"));

    // ---- Regression: shared show() renderer is byte-identical ----
    check("show-global", Semantics.show(global("M", "f")).equals("u:M.f"));
    check(
        "show-internal",
        Semantics.show(
                o("entity", s("binding"), "module", s("M"), "name", s("f"),
                    "ns", s("v"), "ord", n(3), "unit", s("u")))
            .equals("u:M.f#3"));
    check(
        "show-local",
        Semantics.show(o("entity", s("binding"), "name", s("x0"), "ns", s("v"), "ord", n(7)))
            .equals("x0#7"));
    check(
        "show-local-qualified",
        Semantics.show(
                o("entity", s("binding"), "name", s("x0"), "ns", s("f"),
                    "ord", n(0), "parent", s("p")))
            .equals("x0#0 (ns f, parent p)"));
    check(
        "show-constructor",
        Semantics.show(
                o("entity", s("constructor"), "module", s("GHC.Types"), "name", s("True"),
                    "ns", s("d"), "unit", s("ghc-prim")))
            .equals("ghc-prim:GHC.Types.True (ns d)"));
    check(
        "show-tycon",
        Semantics.show(
                o("entity", s("tycon"), "module", s("GHC.Types"), "name", s("Bool"),
                    "ns", s("t"), "unit", s("ghc-prim")))
            .equals("ghc-prim:GHC.Types.Bool (ns t)"));
    // A module-carrying ident without a unit renders the absent text exactly
    // as string concatenation did (no concat NPE on the refusal path).
    check(
        "show-missing-unit",
        Semantics.show(o("entity", s("binding"), "module", s("M"), "name", s("f"), "ns", s("v")))
            .equals("null:M.f"));
    check("show-non-object", Semantics.show(s("x")).equals("'x'"));

    // ---- Regression: exact recorded verdicts on fixed byte inputs ----
    byte[] minimal = bytes(minimalDoc("MainB3", List.of()));
    Validation accepted = Validator.validate(minimal);
    check("minimal-doc-valid", accepted.isValid());
    check("minimal-evidence-present", accepted.evidence().isPresent());
    String evidence = accepted.evidence().orElse("");
    check(
        "minimal-evidence-binds-engine",
        evidence.startsWith("ghcjvm.validator/1.0.0 accept schema=jstg-v2.schema.json@"));
    check(
        "minimal-evidence-mint-identical",
        evidence.equals(Evidence.mint(Validator.sha256Hex(minimal))));
    check(
        "empty-refused-v13",
        Validator.validate(new byte[0]).findings().toString()
            .equals("[V1.3: #: the input is not a JSON object]"));
    check(
        "array-refused-v13",
        Validator.validate("[1,2]".getBytes(StandardCharsets.UTF_8)).findings().toString()
            .equals("[V1.3: #: the input is a JSON array, not an object]"));
    Validation braces = Validator.validate("{}".getBytes(StandardCharsets.UTF_8));
    check("braces-refused", !braces.isValid() && braces.evidence().isEmpty());
    check(
        "braces-missing-keys-v12",
        braces.findings().get(0).toString()
            .equals("V1.2: #/bindings: missing top-level key 'bindings'"));
    byte[] flipped = minimal.clone();
    flipped[10] = (byte) 'X';
    String flipFirst = Validator.validate(flipped).findings().toString();
    check(
        "byte-flip-refused-v13",
        flipFirst.equals("[V1.3: #: the input is not a JSON object]"));
    check(
        "byte-flip-deterministic",
        Validator.validate(flipped).findings().toString().equals(flipFirst));

    // ---- Positive: valid general, boundary, and generated inputs ----
    List<Value> chain = new ArrayList<>();
    Value first = global("M3", "f0");
    for (int k = 0; k < 64; k++) {
      Value id = global("M3", "f" + k);
      chain.add(bindItem(id, k == 0 ? first : global("M3", "f" + (k - 1))));
    }
    check("module-graph-64-valid", Validator.validate(bytes(minimalDoc("M3", chain))).isValid());
    // A string item validates alongside bind items in one document.
    Value sfirst = global("M3s", "f0");
    List<Value> mixed = new ArrayList<>();
    for (int k = 0; k < 2; k++) {
      Value id = global("M3s", "f" + k);
      mixed.add(bindItem(id, k == 0 ? sfirst : global("M3s", "f" + (k - 1))));
    }
    mixed.add(stringItem("M3s", "str0", "00ff"));
    check("string-item-valid", Validator.validate(bytes(minimalDoc("M3s", mixed))).isValid());
    // Untouched files keep their contract: schema defs, lenient probe.
    Map<String, Object> defs = JstgSchema.definitions();
    check("schema-defs-present", defs.containsKey("bindingIdentity") && defs.containsKey("lit"));
    check(
        "lenient-object-true",
        Lenient.isJsonObject("{\"a\":1}".getBytes(StandardCharsets.UTF_8)));
    check("lenient-array-false", !Lenient.isJsonObject("[1]".getBytes(StandardCharsets.UTF_8)));
    check("lenient-blank-false", !Lenient.isJsonObject(" ".getBytes(StandardCharsets.UTF_8)));
    // Shallow probe parity: isValid agrees with errors() on both outcomes.
    Value.Obj good = minimalDoc("M3p", List.of());
    check(
        "probe-parity-valid",
        Schema.isValid(defs, JstgSchema.root(), good, new Depth(), "#")
            && Schema.errors(defs, JstgSchema.root(), good, new Depth(), "#").isEmpty());
    Value bad = o("bindings", a(), "version", s("2.2-draft"));
    check(
        "probe-parity-refused",
        !Schema.isValid(defs, JstgSchema.root(), bad, new Depth(), "#")
            && !Schema.errors(defs, JstgSchema.root(), bad, new Depth(), "#").isEmpty());

    // ---- Negative: malformed, out-of-contract, and over-deep inputs ----
    boolean npe = false;
    try {
      Validator.validate(null);
    } catch (NullPointerException e) {
      npe = true;
    }
    check("null-throws-nullpointerexception", npe);
    // A duplicated top-level binder refuses under V3.2 naming both sites.
    Value dupId = global("M3d", "dup");
    Value dupDoc =
        minimalDoc("M3d", List.of(
            o("binds", arr(List.of(
                    o("binder", o("exported", b(true), "id", dupId, "reps", a()),
                        "rhs", o("args", a(),
                            "body", o("args", a(), "e", s("app"), "fun", dupId),
                            "ccs", s("current"), "free", a(),
                            "kind", s("closure"), "update", s("single-entry"))))),
                "kind", s("bind"), "rec", b(true)),
            o("binds", arr(List.of(
                    o("binder", o("exported", b(true), "id", dupId, "reps", a()),
                        "rhs", o("args", a(),
                            "body", o("args", a(), "e", s("app"), "fun", dupId),
                            "ccs", s("current"), "free", a(),
                            "kind", s("closure"), "update", s("single-entry"))))),
                "kind", s("bind"), "rec", b(true))));
    Validation dup = Validator.validate(bytes(dupDoc));
    boolean dupV32 = false;
    for (Finding finding : dup.findings()) {
      if (finding.rule().equals("V3.2") && finding.message().contains("equals the binder at")) {
        dupV32 = true;
      }
    }
    check("dup-top-binder-v32", !dup.isValid() && dupV32);
    // A 110k-deep tick chain refuses at the depth limit, deterministically.
    Value inner = o("args", a(), "e", s("app"), "fun", global("M3deep", "f"));
    Value deep = inner;
    for (int k = 0; k < 110000; k++) {
      deep = o("body", deep, "e", s("tick"), "tick", s("prof"));
    }
    Value deepRhs =
        o("args", a(), "body", deep, "ccs", s("current"), "free", a(),
            "kind", s("closure"), "update", s("single-entry"));
    Value deepBind =
        o("binder", o("exported", b(true), "id", global("M3deep", "f"), "reps", a()),
            "rhs", deepRhs);
    Value deepItem =
        o("binds", arr(List.of(deepBind)), "kind", s("bind"), "rec", b(false));
    byte[] deepBytes = bytes(minimalDoc("M3deep", List.of(deepItem)));
    Validation deepFirst = Validator.validate(deepBytes);
    Validation deepSecond = Validator.validate(deepBytes);
    check("deep-refused", !deepFirst.isValid() && deepFirst.evidence().isEmpty());
    check("deep-single-finding", deepFirst.findings().size() == 1);
    Finding only = deepFirst.findings().get(0);
    check("deep-rule-v11", only.rule().equals("V1.1"));
    check(
        "deep-message-depth-limit",
        only.message().equals("nesting exceeds the validator depth limit (100000)"));
    check(
        "deep-deterministic",
        deepFirst.findings().equals(deepSecond.findings()));

    // ---- B3 structure: decorate-sort scales and stays ordered ----
    ArrayList<Finding> many = new ArrayList<>(20000);
    for (int k = 0; k < 20000; k++) {
      many.add(new Finding(k % 2 == 0 ? "V2.5" : "V-opt", "#/x/" + k, "m" + k));
    }
    List<Finding> sortedMany = Finding.sorted(many);
    boolean orderedOk = sortedMany.size() == 20000;
    int[] prev = new int[] {-1, -1};
    for (int k = 0; orderedOk && k < sortedMany.size(); k++) {
      int[] key = Finding.ruleKey(sortedMany.get(k).rule());
      if (key[0] < prev[0] || (key[0] == prev[0] && key[1] < prev[1])) {
        orderedOk = false;
      }
      prev = key;
    }
    check("sorted-many-ordered", orderedOk);
    // Stability at scale: equal rules keep discovery order (path index order).
    boolean stableOk = true;
    int lastV25 = -1;
    for (Finding finding : sortedMany) {
      if (finding.rule().equals("V2.5")) {
        int idx = Integer.parseInt(finding.path().substring("#/x/".length()));
        if (idx < lastV25 || idx % 2 != 0) {
          stableOk = false;
          break;
        }
        lastV25 = idx;
      }
    }
    check("sorted-many-stable", stableOk);

    System.out.println("PerfValidatorB3Check: " + checks + " checks passed");
  }
}
