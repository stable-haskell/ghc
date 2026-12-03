// SPDX-License-Identifier: Apache-2.0
package ghcjvm.validator;

import java.nio.charset.StandardCharsets;
import java.util.ArrayList;
import java.util.LinkedHashMap;
import java.util.List;

/**
 * Compile-speed triad for the validator fast paths (INV-QUAL-007).
 *
 * <p>Covers the {@code Validator ident rendering} and {@code Validator
 * shallow validity probe} fast paths (see Canonical and Structure): the
 * optimizations must be behavior-preserving on every structural, semantic,
 * depth-limit, and corrupt-input refusal.
 *
 * <p>Regression legs pin the exact pre-change verdicts (recorded identical
 * before and after the optimization on the same bytes) plus the byte-identity
 * of the fast ident renderer against the generic traversal. Positive legs
 * accept valid general, boundary, and generated module-graph inputs.
 * Negative legs refuse malformed, out-of-contract, and over-deep inputs
 * deterministically.
 */
public final class ValidatorCompileSpeedCheck {
  private static int checks;

  private ValidatorCompileSpeedCheck() {}

  private static void check(String name, boolean condition) {
    if (!condition) {
      throw new AssertionError(name);
    }
    checks++;
    System.out.println("ok " + name);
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
    ArrayList<Value> list = new ArrayList<>();
    for (Value item : items) {
      list.add(item);
    }
    return new Value.Arr(list);
  }

  private static Value.Arr arr(List<Value> items) {
    return new Value.Arr(new ArrayList<>(items));
  }

  private static String render(Value value) {
    return new String(Canonical.render(value), StandardCharsets.UTF_8);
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

  public static void main(String[] args) {
    // ---- Regression: fast ident rendering is byte-identical to generic ----
    List<Value> idents =
        List.of(
            global("M", "f"),
            o("entity", s("binding"), "module", s("M"), "name", s("f"),
                "ns", s("v"), "ord", n(3), "unit", s("u")),
            o("entity", s("binding"), "name", s("x0"), "ns", s("v"), "ord", n(7)),
            o("entity", s("binding"), "name", s("x0"), "ns", s("f"),
                "ord", n(0), "parent", s("p")),
            o("entity", s("constructor"), "module", s("GHC.Types"), "name", s("True"),
                "ns", s("d"), "unit", s("ghc-prim")),
            o("entity", s("tycon"), "module", s("GHC.Types"), "name", s("Bool"),
                "ns", s("t"), "unit", s("ghc-prim")),
            // Boundary names: empty, escapes, unicode, supplementary planes.
            global("M", ""),
            global("M", "a\"b\\c"),
            global("M", "λ→テスト"),
            global("M", "𝄞clef"),
            global("M", "tab\there"),
            o("entity", s("binding"), "module", s("M"), "name", s("n"),
                "ns", s("v"), "ord", n(2147483647), "unit", s("u")));
    for (Value ident : idents) {
      check(
          "ident-renders-identically",
          Canonical.rendering(ident).equals(render(ident)));
    }
    // Non-identities fall through to the generic traversal, unchanged.
    List<Value> nonIdents =
        List.of(
            o(),
            o("a", n(1)),
            a(),
            s("x"),
            n(3),
            b(true),
            o("entity", s("binding"), "module", s("M"), "name", s("f"),
                "ns", s("v"), "unit", s("u"), "extra", n(1)),
            o("entity", s("binding"), "module", s("M"), "name", s("f"),
                "ns", s("v"), "ord", s("seven"), "unit", s("u")));
    for (Value other : nonIdents) {
      check(
          "non-ident-renders-identically",
          Canonical.rendering(other).equals(render(other)));
    }

    byte[] minimal = bytes(minimalDoc("Main", List.of()));
    // ---- Regression: exact recorded verdicts on fixed byte inputs ----
    check("minimal-doc-valid", Validator.validate(minimal).isValid());
    check(
        "empty-refused-v13",
        Validator.validate(new byte[0]).findings().toString()
            .equals("[V1.3: #: the input is not a JSON object]"));
    check(
        "array-refused-v13",
        Validator.validate("[1,2]".getBytes(StandardCharsets.UTF_8)).findings().toString()
            .equals("[V1.3: #: the input is a JSON array, not an object]"));
    byte[] spaced = (" " + new String(minimal, StandardCharsets.UTF_8))
        .getBytes(StandardCharsets.UTF_8);
    check(
        "space-refused-v11",
        Validator.validate(spaced).findings().toString()
            .equals("[V1.1: #: not canonical JSON: byte 0: whitespace outside a string]"));
    byte[] truncated = new byte[minimal.length / 2];
    System.arraycopy(minimal, 0, truncated, 0, truncated.length);
    String truncFirst = Validator.validate(truncated).findings().toString();
    String truncSecond = Validator.validate(truncated).findings().toString();
    check(
        "truncated-refused-v13",
        truncFirst.equals("[V1.3: #: the input is not a JSON object]"));
    check("truncated-deterministic", truncFirst.equals(truncSecond));

    // ---- Positive: valid general, boundary, and generated inputs ----
    Validation accepted = Validator.validate(minimal);
    check("minimal-evidence-present", accepted.evidence().isPresent());
    check(
        "minimal-evidence-binds-engine",
        accepted.evidence().orElse("").startsWith("ghcjvm.validator/1.0.0 accept"));
    List<Value> chain = new ArrayList<>();
    Value first = global("M", "f0");
    for (int k = 0; k < 512; k++) {
      Value id = global("M", "f" + k);
      chain.add(bindItem(id, k == 0 ? first : global("M", "f" + (k - 1))));
    }
    byte[] big = bytes(minimalDoc("M", chain));
    check("module-graph-512-valid", Validator.validate(big).isValid());
    // A 16-module family, mirroring the compile-module-graph shape.
    boolean familyValid = true;
    for (int m = 0; m < 16; m++) {
      List<Value> items = new ArrayList<>();
      Value head = global("Mod" + m, "f0_0");
      for (int f = 0; f < 32; f++) {
        Value id = global("Mod" + m, "f0_" + f);
        items.add(bindItem(id, f == 0 ? head : global("Mod" + m, "f0_" + (f - 1))));
      }
      if (!Validator.validate(bytes(minimalDoc("Mod" + m, items))).isValid()) {
        familyValid = false;
      }
    }
    check("module-graph-family-16x32-valid", familyValid);

    // ---- Negative: malformed, out-of-contract, and over-deep inputs ----
    boolean npe = false;
    try {
      Validator.validate(null);
    } catch (NullPointerException e) {
      npe = true;
    }
    check("null-throws-nullpointerexception", npe);
    Validation braces = Validator.validate("{}".getBytes(StandardCharsets.UTF_8));
    check("braces-refused", !braces.isValid() && braces.evidence().isEmpty());
    check(
        "braces-missing-keys-v12",
        braces.findings().get(0).toString()
            .equals("V1.2: #/bindings: missing top-level key 'bindings'"));
    byte[] flipped = minimal.clone();
    flipped[10] = (byte) 'X';
    check(
        "byte-flip-refused-v13",
        Validator.validate(flipped).findings().toString()
            .equals("[V1.3: #: the input is not a JSON object]"));
    // A 150k-deep tick chain refuses at the depth limit, deterministically.
    Value inner = o("args", a(), "e", s("app"), "fun", global("M", "f"));
    Value deep = inner;
    for (int k = 0; k < 150000; k++) {
      deep = o("body", deep, "e", s("tick"), "tick", s("prof"));
    }
    // Wrap the deep body in a closure item.
    Value deepRhs =
        o("args", a(), "body", deep, "ccs", s("current"), "free", a(),
            "kind", s("closure"), "update", s("single-entry"));
    Value deepBind =
        o("binder", o("exported", b(true), "id", global("M", "f"), "reps", a()),
            "rhs", deepRhs);
    Value deepItem =
        o("binds", arr(List.of(deepBind)), "kind", s("bind"), "rec", b(false));
    byte[] deepBytes = bytes(minimalDoc("M", List.of(deepItem)));
    Validation deepFirst = Validator.validate(deepBytes);
    Validation deepSecond = Validator.validate(deepBytes);
    check("deep-refused", !deepFirst.isValid() && deepFirst.evidence().isEmpty());
    check("deep-single-finding", deepFirst.findings().size() == 1);
    Finding only = deepFirst.findings().get(0);
    check("deep-rule-v11", only.rule().equals("V1.1"));
    check(
        "deep-path-under-body",
        only.path().startsWith("#/bindings/0/binds/0/rhs/body"));
    check("deep-message-depth-limit", only.message().contains("depth limit (100000)"));
    check(
        "deep-deterministic",
        deepFirst.findings().equals(deepSecond.findings()));

    // ---- Throughput smoke: a fresh 512-closure module must validate fast ----
    // (A fresh module name keeps the content memo cold, so this times real
    // work rather than the memo lookup.)
    List<Value> chain2 = new ArrayList<>();
    for (int k = 0; k < 512; k++) {
      Value id = global("M2", "g" + k);
      chain2.add(bindItem(id, k == 0 ? id : global("M2", "g" + (k - 1))));
    }
    byte[] big2 = bytes(minimalDoc("M2", chain2));
    long t0 = System.nanoTime();
    check("throughput-smoke-valid", Validator.validate(big2).isValid());
    double ms = (System.nanoTime() - t0) / 1e6;
    System.out.println("note throughput-smoke-ms=" + ms);
    check("throughput-smoke-ceiling-ms", ms < 60000.0);

    System.out.println("ValidatorCompileSpeedCheck: " + checks + " checks passed");
  }
}
