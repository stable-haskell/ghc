// SPDX-License-Identifier: Apache-2.0
package ghcjvm.validator;

import java.util.ArrayList;
import java.util.List;
import java.util.Map;

/**
 * Phase 2: structure against the bound contract.
 *
 * <p>Ports {@code validate._Structure}. Every node is validated against its
 * own shallow definition ({@link JstgSchema}) with nested nodes removed, and
 * the walk descends into the nested nodes itself, so a failure is reported
 * under the rule of the node that owns it.
 */
final class Structure {
  private final Map<String, Object> defs;
  private final List<Finding> findings;
  private final Depth depth;

  Structure(Map<String, Object> defs, List<Finding> findings, Depth depth) {
    this.defs = defs;
    this.findings = findings;
    this.depth = depth;
  }

  private void add(String rule, String path, String message) {
    findings.add(new Finding(rule, path, message));
  }

  // Note [Validator shallow validity probe]: Schema.errors() builds
  // per-level path lists, Error records, and diagnostic strings for every
  // visited node even when the verdict is clean (the audit measured 211,512
  // such traversals on one 7 MB module, all discarded). Schema.isValid runs
  // the identical keyword predicates message-free, so a passing probe proves
  // errors() would return empty; check() and document() return early on a
  // pass and run the full errors() walk only for refusals, leaving every
  // finding bit-for-bit identical. See Note [Validator shallow validity
  // probe].
  /**
   * Validates a node against its shallow definition. {@code keyRules} maps a
   * key of the node to the rule owning an error on that key's value itself.
   * Returns whether the node was clean.
   */
  private boolean check(String name, Value node, String path, String rule, Map<String, String> keyRules) {
    // See Note [Validator shallow validity probe].
    if (Schema.isValid(defs, defs.get(name), node, depth, path)) {
      return true;
    }
    List<Schema.Error> errors = Schema.errors(defs, defs.get(name), node, depth, path);
    errors.sort(Schema::compareErrorPaths);
    for (Schema.Error error : errors) {
      String owner = rule;
      if (keyRules != null && error.path().size() == 1) {
        owner = keyRules.getOrDefault(error.path().get(0).toString(), rule);
      }
      add(owner, path + Canonical.suffix(error.path()), Schema.describe(error));
    }
    return errors.isEmpty();
  }

  private boolean check(String name, Value node, String path, String rule) {
    return check(name, node, path, rule, null);
  }

  private static final List<String> IDENTITY_KINDS =
      List.of("globalBinding", "internalBinding", "localBinding", "constructorIdentity", "tyconIdentity");

  private static String kindLabel(String kind) {
    return switch (kind) {
      case "globalBinding" -> "a global binding";
      case "internalBinding" -> "an internal top-level binding";
      case "localBinding" -> "a local binding";
      case "constructorIdentity" -> "a constructor";
      case "tyconIdentity" -> "a type constructor";
      default -> throw new IllegalArgumentException(kind);
    };
  }

  private void identity(Value node, String path, List<String> allowed, String wrongRule) {
    // Fast path: when the discriminated kind (see closestIdentity) validates
    // and is allowed, the scan below would find it allowed and return with
    // no findings, so return early. Anything else falls through to the
    // identical full scan, preserving every refusal bit-for-bit. The check
    // itself is pure (balanced depth accounting, benign pattern cache), so
    // the extra probe on the fall-through path changes no verdict.
    String guess = closestIdentity(node);
    if (allowed.contains(guess) && Schema.isValid(defs, defs.get(guess), node, depth, path)) {
      return;
    }
    ArrayList<String> kinds = new ArrayList<>();
    for (String kind : IDENTITY_KINDS) {
      if (Schema.isValid(defs, defs.get(kind), node, depth, path)) {
        kinds.add(kind);
      }
    }
    for (String kind : kinds) {
      if (allowed.contains(kind)) {
        return;
      }
    }
    if (!kinds.isEmpty()) {
      StringBuilder wanted = new StringBuilder();
      for (int k = 0; k < allowed.size(); k++) {
        if (k > 0) {
          wanted.append(" or ");
        }
        wanted.append(kindLabel(allowed.get(k)));
      }
      add(wrongRule, path, kindLabel(kinds.get(0)) + " identity where " + wanted + " identity is required");
      return;
    }
    check(closestIdentity(node), node, path, "V3.1");
  }

  private static String closestIdentity(Value node) {
    if (!(node instanceof Value.Obj o)) {
      return "localBinding";
    }
    String entity = Value.text(o, "entity");
    if ("constructor".equals(entity)) {
      return "constructorIdentity";
    }
    if ("tycon".equals(entity)) {
      return "tyconIdentity";
    }
    if (Value.has(o, "unit") || Value.has(o, "module")) {
      return Value.has(o, "ord") ? "internalBinding" : "globalBinding";
    }
    return "localBinding";
  }

  private static final List<String> BINDING = List.of("globalBinding", "internalBinding", "localBinding");
  private static final List<String> TOP_BINDING = List.of("globalBinding", "internalBinding");
  private static final List<String> LOCAL = List.of("localBinding");
  private static final List<String> GLOBAL = List.of("globalBinding");
  private static final List<String> CONSTRUCTOR = List.of("constructorIdentity");
  private static final List<String> TYCON = List.of("tyconIdentity");

  private static final Map<String, String> EXPR_DEFS =
      Map.of(
          "app", "appExpr",
          "lit", "litExpr",
          "con", "conExpr",
          "op", "opExpr",
          "case", "caseExpr",
          "let", "letExpr",
          "let-no-escape", "letExpr",
          "tick", "tickExpr");

  private static final Map<String, Map<String, String>> EXPR_KEY_RULES =
      Map.of(
          "case", Map.of("alts", "V6.4"),
          "let", Map.of("binds", "V6.5"),
          "let-no-escape", Map.of("binds", "V6.5"),
          "con", Map.of("arg_reps", "V6.2"));

  private static final Object ROOT = JstgSchema.root();

  void document(Value.Obj doc) {
    // See Note [Validator shallow validity probe].
    if (!Schema.isValid(defs, ROOT, doc, depth, "#")) {
      List<Schema.Error> errors = Schema.errors(defs, ROOT, doc, depth, "#");
      errors.sort(Schema::compareErrorPaths);
      for (Schema.Error error : errors) {
        Object top = error.path().isEmpty() ? null : error.path().get(0);
        add(Header.sectionRule(top), "#" + Canonical.suffix(error.path()), Schema.describe(error));
      }
    }
    List<Value> bindings = Value.items(doc, "bindings");
    for (int k = 0; k < bindings.size(); k++) {
      item(bindings.get(k), "#/bindings/" + k);
    }
    List<Value> constructors = Value.items(doc, "constructors");
    for (int k = 0; k < constructors.size(); k++) {
      constructorEntry(constructors.get(k), "#/constructors/" + k);
    }
    List<Value> tycons = Value.items(doc, "tycons");
    for (int k = 0; k < tycons.size(); k++) {
      tyconEntry(tycons.get(k), "#/tycons/" + k);
    }
    List<Value> externals = Value.items(doc, "externals");
    for (int k = 0; k < externals.size(); k++) {
      externalEntry(externals.get(k), "#/externals/" + k);
    }
  }

  private void item(Value item, String path) {
    String kind = item instanceof Value.Obj o ? Value.text(o, "kind") : null;
    if ("bind".equals(kind)) {
      check("bindItem", item, path, "V5.1");
      List<Value> binds = Value.items(item, "binds");
      for (int j = 0; j < binds.size(); j++) {
        Value bind = binds.get(j);
        if (bind instanceof Value.Obj) {
          if (Value.has(bind, "binder")) {
            topBinder(Value.field(bind, "binder"), path + "/binds/" + j + "/binder");
          }
          if (Value.has(bind, "rhs")) {
            rhs(Value.field(bind, "rhs"), path + "/binds/" + j + "/rhs");
          }
        }
      }
    } else if ("string".equals(kind)) {
      check("stringItem", item, path, "V5.1");
      if (Value.has(item, "binder")) {
        topBinder(Value.field(item, "binder"), path + "/binder");
      }
    } else {
      add("V5.1", path, "a bindings element is a bind item or a string item");
    }
  }

  private void topBinder(Value node, String path) {
    check("topBinder", node, path, "V5.2");
    if (node instanceof Value.Obj) {
      if (Value.has(node, "id")) {
        identity(Value.field(node, "id"), path + "/id", TOP_BINDING, "V3.2");
      }
      if (Value.has(node, "reps")) {
        reps(Value.field(node, "reps"), path + "/reps");
      }
    }
  }

  private void binder(Value node, String path) {
    check("binder", node, path, "V5.2");
    if (node instanceof Value.Obj) {
      if (Value.has(node, "id")) {
        identity(Value.field(node, "id"), path + "/id", LOCAL, "V3.4");
      }
      if (Value.has(node, "reps")) {
        reps(Value.field(node, "reps"), path + "/reps");
      }
    }
  }

  private void reps(Value node, String path) {
    check("reps", node, path, "V8.1");
    for (int k = 0; k < Value.arrayOf(node).size(); k++) {
      check("rep", Value.arrayOf(node).get(k), path + "/" + k, "V8.1");
    }
  }

  private void rhs(Value node, String path) {
    depth.enter(path);
    try {
      String kind = node instanceof Value.Obj o ? Value.text(o, "kind") : null;
      if ("closure".equals(kind)) {
        check("closure", node, path, "V5.3");
        List<Value> args = Value.items(node, "args");
        for (int k = 0; k < args.size(); k++) {
          binder(args.get(k), path + "/args/" + k);
        }
        if (Value.has(node, "body")) {
          expr(Value.field(node, "body"), path + "/body");
        }
        List<Value> free = Value.items(node, "free");
        for (int k = 0; k < free.size(); k++) {
          identity(free.get(k), path + "/free/" + k, BINDING, "V4.2");
        }
        if (Value.has(node, "type_reps")) {
          reps(Value.field(node, "type_reps"), path + "/type_reps");
        }
      } else if ("con".equals(kind)) {
        check("conRhs", node, path, "V5.4");
        if (Value.has(node, "con")) {
          identity(Value.field(node, "con"), path + "/con", CONSTRUCTOR, "V5.4");
        }
        args(Value.field(node, "args"), path + "/args");
      } else {
        add("V5.3", path, "a right-hand side is a closure (kind closure) or a constructor (kind con)");
      }
    } finally {
      depth.leave();
    }
  }

  private void args(Value node, String path) {
    for (int k = 0; k < Value.arrayOf(node).size(); k++) {
      Value arg = Value.arrayOf(node).get(k);
      String here = path + "/" + k;
      if (check("arg", arg, here, "V7.1")) {
        if (Value.has(arg, "var")) {
          identity(Value.field(arg, "var"), here + "/var", BINDING, "V4.1");
        } else {
          lit(Value.field(arg, "lit"), here + "/lit");
        }
      }
    }
  }

  private void lit(Value node, String path) {
    check("lit", node, path, "V7.2");
    if (node instanceof Value.Obj o
        && "rubbish".equals(Value.text(o, "l"))
        && Value.has(node, "reps")) {
      reps(Value.field(node, "reps"), path + "/reps");
    }
  }

  private void expr(Value node, String path) {
    depth.enter(path);
    try {
      String e = node instanceof Value.Obj o ? Value.text(o, "e") : null;
      if (e == null || !EXPR_DEFS.containsKey(e)) {
        add("V6.1", path, "not an expression: e is " + exprHead(node));
        return;
      }
      check(EXPR_DEFS.get(e), node, path, "V6.1", EXPR_KEY_RULES.get(e));
      switch (e) {
        case "app" -> {
          if (Value.has(node, "fun")) {
            identity(Value.field(node, "fun"), path + "/fun", BINDING, "V4.1");
          }
          args(Value.field(node, "args"), path + "/args");
        }
        case "lit" -> {
          if (Value.has(node, "lit")) {
            lit(Value.field(node, "lit"), path + "/lit");
          }
        }
        case "con" -> {
          if (Value.has(node, "con")) {
            identity(Value.field(node, "con"), path + "/con", CONSTRUCTOR, "V6.1");
          }
          args(Value.field(node, "args"), path + "/args");
          List<Value> reps = Value.items(node, "arg_reps");
          for (int k = 0; k < reps.size(); k++) {
            reps(reps.get(k), path + "/arg_reps/" + k);
          }
        }
        case "op" -> {
          if (Value.has(node, "op")) {
            check("op", Value.field(node, "op"), path + "/op", "V6.3");
          }
          args(Value.field(node, "args"), path + "/args");
          if (Value.has(node, "result_reps")) {
            reps(Value.field(node, "result_reps"), path + "/result_reps");
          }
          if (Value.has(node, "result_tycon")) {
            identity(Value.field(node, "result_tycon"), path + "/result_tycon", TYCON, "V6.6");
          }
        }
        case "case" -> {
          if (Value.has(node, "scrut")) {
            expr(Value.field(node, "scrut"), path + "/scrut");
          }
          if (Value.has(node, "binder")) {
            binder(Value.field(node, "binder"), path + "/binder");
          }
          if (Value.has(node, "alt_type")) {
            altType(Value.field(node, "alt_type"), path + "/alt_type");
          }
          List<Value> alts = Value.items(node, "alts");
          for (int k = 0; k < alts.size(); k++) {
            alt(alts.get(k), path + "/alts/" + k);
          }
        }
        case "let", "let-no-escape" -> {
          List<Value> binds = Value.items(node, "binds");
          for (int k = 0; k < binds.size(); k++) {
            Value bind = binds.get(k);
            if (bind instanceof Value.Obj) {
              if (Value.has(bind, "binder")) {
                binder(Value.field(bind, "binder"), path + "/binds/" + k + "/binder");
              }
              if (Value.has(bind, "rhs")) {
                rhs(Value.field(bind, "rhs"), path + "/binds/" + k + "/rhs");
              }
            }
          }
          if (Value.has(node, "body")) {
            expr(Value.field(node, "body"), path + "/body");
          }
        }
        case "tick" -> {
          if (Value.has(node, "body")) {
            expr(Value.field(node, "body"), path + "/body");
          }
        }
        default -> throw new IllegalStateException(e);
      }
    } finally {
      depth.leave();
    }
  }

  /** Python {@code repr} of the expression head for the V6.1 message. */
  private static String exprHead(Value node) {
    Value e = Value.field(node, "e");
    if (e == null) {
      return "None";
    }
    if (e instanceof Value.Str s) {
      return Canonical.pyRepr(s.text());
    }
    return Canonical.pyReprValue(e);
  }

  private void altType(Value node, String path) {
    check("altType", node, path, "V6.4");
    if (node instanceof Value.Obj o) {
      if ("alg".equals(Value.text(o, "t")) && Value.has(node, "tycon")) {
        identity(Value.field(node, "tycon"), path + "/tycon", TYCON, "V6.4");
      }
      if ("prim".equals(Value.text(o, "t")) && Value.has(node, "rep")) {
        check("rep", Value.field(node, "rep"), path + "/rep", "V8.1");
      }
    }
  }

  private void alt(Value node, String path) {
    check("alt", node, path, "V6.4");
    if (!(node instanceof Value.Obj)) {
      return;
    }
    List<Value> binders = Value.items(node, "binders");
    for (int k = 0; k < binders.size(); k++) {
      binder(binders.get(k), path + "/binders/" + k);
    }
    Value con = Value.field(node, "con");
    if (con != null && check("altCon", con, path + "/con", "V6.4")) {
      String c = con instanceof Value.Obj o ? Value.text(o, "c") : null;
      if ("data".equals(c)) {
        identity(Value.field(con, "con"), path + "/con/con", CONSTRUCTOR, "V6.4");
      } else if ("lit".equals(c)) {
        lit(Value.field(con, "lit"), path + "/con/lit");
      }
    }
    if (Value.has(node, "rhs")) {
      expr(Value.field(node, "rhs"), path + "/rhs");
    }
  }

  private void constructorEntry(Value node, String path) {
    check("constructorEntry", node, path, "V9.1");
    if (node instanceof Value.Obj) {
      if (Value.has(node, "id")) {
        identity(Value.field(node, "id"), path + "/id", CONSTRUCTOR, "V9.1");
      }
      if (Value.has(node, "tycon")) {
        identity(Value.field(node, "tycon"), path + "/tycon", TYCON, "V9.1");
      }
      if (Value.has(node, "field_reps")) {
        reps(Value.field(node, "field_reps"), path + "/field_reps");
      }
    }
  }

  private void tyconEntry(Value node, String path) {
    check("tyconEntry", node, path, "V9.2");
    if (node instanceof Value.Obj) {
      if (Value.has(node, "id")) {
        identity(Value.field(node, "id"), path + "/id", TYCON, "V9.2");
      }
      List<Value> constructors = Value.items(node, "constructors");
      for (int k = 0; k < constructors.size(); k++) {
        Value con = constructors.get(k);
        if (con instanceof Value.Obj && Value.has(con, "id")) {
          identity(Value.field(con, "id"), path + "/constructors/" + k + "/id", CONSTRUCTOR, "V9.1");
        }
      }
    }
  }

  private void externalEntry(Value node, String path) {
    check("externalEntry", node, path, "V9.4");
    if (node instanceof Value.Obj) {
      if (Value.has(node, "id")) {
        identity(Value.field(node, "id"), path + "/id", GLOBAL, "V4.3");
      }
      if (Value.has(node, "reps")) {
        reps(Value.field(node, "reps"), path + "/reps");
      }
    }
  }
}
