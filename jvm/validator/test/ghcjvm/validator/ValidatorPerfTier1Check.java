// SPDX-License-Identifier: Apache-2.0
package ghcjvm.validator;

import java.lang.reflect.Field;
import java.lang.reflect.Method;
import java.util.ArrayList;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;

/**
 * Tier-1 validator regression gate (D-115, D-118, static reuse, isValid, buffers).
 */
public final class ValidatorPerfTier1Check {
  private ValidatorPerfTier1Check() {}

  private static final List<String> FAILURES = new ArrayList<>();

  private static void check(String name, boolean ok, String detail) {
    System.out.println((ok ? "ok " : "FAIL ") + name + (ok ? "" : ": " + detail));
    if (!ok) {
      FAILURES.add(name);
    }
  }

  public static int run() {
    FAILURES.clear();
    staticReuse();
    patternCache();
    isValidFastPath();
    canonicalBuffers();
    tagToEnumMissingFieldReps();
    duplicateConTagsAnyMatch();
    return FAILURES.size();
  }

  public static void main(String[] args) {
    int n = run();
    if (n != 0) {
      System.out.println("failed: " + FAILURES);
      System.exit(1);
    }
  }

  private static void staticReuse() {
    check("tier1: JstgSchema.definitions cached",
        JstgSchema.definitions() == JstgSchema.definitions(), "new instance per call");
    check("tier1: JstgSchema.root cached", JstgSchema.root() == JstgSchema.root(),
        "new instance per call");
  }

  private static void patternCache() {
    boolean hasCache = false;
    try {
      Field f = Schema.class.getDeclaredField("PATTERN_CACHE");
      f.setAccessible(true);
      Object v = f.get(null);
      hasCache = v instanceof java.util.concurrent.ConcurrentHashMap;
      if (hasCache) {
        @SuppressWarnings("unchecked")
        java.util.concurrent.ConcurrentHashMap<String, java.util.regex.Pattern> cache =
            (java.util.concurrent.ConcurrentHashMap<String, java.util.regex.Pattern>) v;
        int before = cache.size();
        Depth depth = new Depth();
        Map<String, Object> defs = JstgSchema.definitions();
        Value instance = new Value.Str("ab12");
        Map<String, Object> schema = Map.of("type", "string", "pattern", "^[a-z0-9]*$");
        boolean ok = Schema.isValid(defs, schema, instance, depth, "#");
        check("tier1: D-115 regex validates", ok, "false");
        check("tier1: D-115 pattern cached", cache.size() > before || cache.containsKey("^[a-z0-9]*$"),
            "size=" + cache.size());
        return;
      }
    } catch (Exception e) {
      check("tier1: D-115 PATTERN_CACHE present", false, e.toString());
      return;
    }
    check("tier1: D-115 PATTERN_CACHE present", hasCache, "missing or wrong type");
  }

  private static void isValidFastPath() {
    boolean hasMethod = false;
    try {
      Method m = Schema.class.getDeclaredMethod("isValid", Map.class, Object.class, Value.class,
          Depth.class, String.class);
      hasMethod = true;
    } catch (NoSuchMethodException e) {
      hasMethod = false;
    }
    check("tier1: Schema.isValid present", hasMethod, "missing");
    if (!hasMethod) {
      return;
    }
    Depth depth = new Depth();
    Map<String, Object> defs = JstgSchema.definitions();
    Value str = new Value.Str("hello");
    Map<String, Object> schema = Map.of("type", "string", "minLength", 1L);
    check("tier1: isValid agrees on valid", Schema.isValid(defs, schema, str, depth, "#"), "false");
    Value num = new Value.Num(3);
    check("tier1: isValid rejects wrong type", !Schema.isValid(defs, schema, num, depth, "#"),
        "true");
    Map<String, Object> oneOf = Map.of("oneOf", List.of(
        Map.of("const", "a"),
        Map.of("const", "b"),
        Map.of("const", "c"),
        Map.of("const", "d"),
        Map.of("type", "string")));
    check("tier1: isValid oneOf valid Ident-like",
        Schema.isValid(defs, oneOf, new Value.Str("x"), depth, "#"), "false");
  }

  private static void canonicalBuffers() {
    try {
      String text = "\"h\u00e9llo\"";
      byte[] data = text.getBytes(java.nio.charset.StandardCharsets.UTF_8);
      Value v = Canonical.parse(data);
      check("tier1: Canonical parses UTF-8", v instanceof Value.Str s && s.text().equals("h\u00e9llo"),
          String.valueOf(v));
    } catch (Exception e) {
      check("tier1: Canonical parses UTF-8", false, e.toString());
    }
  }

  private static Value.Obj obj(Map<String, Value> fields) {
    return new Value.Obj(new LinkedHashMap<>(fields));
  }

  private static Value.Obj dupTagDoc(int entryTag) {
    LinkedHashMap<String, Value> conId = new LinkedHashMap<>();
    conId.put("entity", new Value.Str("constructor"));
    conId.put("module", new Value.Str("M"));
    conId.put("name", new Value.Str("C"));
    conId.put("ns", new Value.Str("d"));
    conId.put("unit", new Value.Str("u"));
    LinkedHashMap<String, Value> tyconId = new LinkedHashMap<>();
    tyconId.put("entity", new Value.Str("tycon"));
    tyconId.put("module", new Value.Str("M"));
    tyconId.put("name", new Value.Str("T"));
    tyconId.put("ns", new Value.Str("t"));
    tyconId.put("unit", new Value.Str("u"));
    // Pathological tycon: constructor C listed twice, tags 1 then 2 in
    // order (so the V9.2 sequential check stays quiet).
    LinkedHashMap<String, Value> listed1 = new LinkedHashMap<>();
    listed1.put("id", obj(conId));
    listed1.put("tag", new Value.Num(1));
    LinkedHashMap<String, Value> listed2 = new LinkedHashMap<>();
    listed2.put("id", obj(conId));
    listed2.put("tag", new Value.Num(2));
    LinkedHashMap<String, Value> tyconEntry = new LinkedHashMap<>();
    tyconEntry.put("id", obj(tyconId));
    tyconEntry.put("constructors", new Value.Arr(List.of(obj(listed1), obj(listed2))));
    LinkedHashMap<String, Value> conEntry = new LinkedHashMap<>();
    conEntry.put("id", obj(conId));
    conEntry.put("tycon", obj(tyconId));
    conEntry.put("tag", new Value.Num(entryTag));
    LinkedHashMap<String, Value> module = new LinkedHashMap<>();
    module.put("unit", new Value.Str("u"));
    module.put("name", new Value.Str("M"));
    LinkedHashMap<String, Value> docFields = new LinkedHashMap<>();
    docFields.put("module", obj(module));
    docFields.put("bindings", new Value.Arr(List.of()));
    docFields.put("externals", new Value.Arr(List.of()));
    docFields.put("tycons", new Value.Arr(List.of(obj(tyconEntry))));
    docFields.put("constructors", new Value.Arr(List.of(obj(conEntry))));
    docFields.put("requires", new Value.Arr(List.of()));
    return obj(docFields);
  }

  /**
   * Duplicate-listing tag agreement keeps the original any-match semantics:
   * an entry tag matching ANY listed tag is quiet; a tag matching none
   * fires V9.3 with the first-listed tag in the diagnostic.
   */
  private static void duplicateConTagsAnyMatch() {
    try {
      Method tables = Semantics.class.getDeclaredMethod("tables");
      tables.setAccessible(true);
      List<Finding> findings = new ArrayList<>();
      tables.invoke(new Semantics(dupTagDoc(2), findings, new Depth()));
      boolean hasV93 = false;
      for (Finding f : findings) {
        if (f.rule().equals("V9.3")) {
          hasV93 = true;
        }
      }
      check("tier1: duplicate tycon tags any-match (entry tag 2)", !hasV93,
          "findings=" + findings);
      List<Finding> findings3 = new ArrayList<>();
      tables.invoke(new Semantics(dupTagDoc(3), findings3, new Depth()));
      boolean fires = false;
      boolean namesFirst = false;
      for (Finding f : findings3) {
        if (f.rule().equals("V9.3")) {
          fires = true;
          if (f.message().contains("lists it with tag 1")) {
            namesFirst = true;
          }
        }
      }
      check("tier1: duplicate tycon tags mismatch fires V9.3", fires,
          "findings=" + findings3);
      check("tier1: duplicate tycon tags diagnostic names first tag", namesFirst,
          "findings=" + findings3);
    } catch (Exception e) {
      check("tier1: duplicate tycon tags any-match", false, e.toString());
    }
  }

  private static void tagToEnumMissingFieldReps() {
    try {
      // Constructor entry WITHOUT field_reps (unboxed shape): D-118 must trigger V6.6.
      LinkedHashMap<String, Value> conId = new LinkedHashMap<>();
      conId.put("entity", new Value.Str("constructor"));
      conId.put("module", new Value.Str("M"));
      conId.put("name", new Value.Str("C"));
      conId.put("ns", new Value.Str("d"));
      conId.put("unit", new Value.Str("u"));
      LinkedHashMap<String, Value> tyconId = new LinkedHashMap<>();
      tyconId.put("entity", new Value.Str("tycon"));
      tyconId.put("module", new Value.Str("M"));
      tyconId.put("name", new Value.Str("T"));
      tyconId.put("ns", new Value.Str("t"));
      tyconId.put("unit", new Value.Str("u"));
      // constructors table entry: rep_arity 0, NO field_reps key.
      LinkedHashMap<String, Value> conEntry = new LinkedHashMap<>();
      conEntry.put("id", obj(conId));
      conEntry.put("tycon", obj(tyconId));
      conEntry.put("tag", new Value.Num(1));
      conEntry.put("rep_arity", new Value.Num(0));
      // tycon table entry listing the constructor.
      LinkedHashMap<String, Value> listedCon = new LinkedHashMap<>();
      listedCon.put("id", obj(conId));
      listedCon.put("tag", new Value.Num(1));
      LinkedHashMap<String, Value> tyconEntry = new LinkedHashMap<>();
      tyconEntry.put("id", obj(tyconId));
      tyconEntry.put("constructors", new Value.Arr(List.of(obj(listedCon))));
      // Minimal doc for Semantics construction.
      LinkedHashMap<String, Value> module = new LinkedHashMap<>();
      module.put("unit", new Value.Str("u"));
      module.put("name", new Value.Str("M"));
      LinkedHashMap<String, Value> docFields = new LinkedHashMap<>();
      docFields.put("module", obj(module));
      docFields.put("bindings", new Value.Arr(List.of()));
      docFields.put("externals", new Value.Arr(List.of()));
      docFields.put("tycons", new Value.Arr(List.of(obj(tyconEntry))));
      docFields.put("constructors", new Value.Arr(List.of(obj(conEntry))));
      docFields.put("requires", new Value.Arr(List.of()));
      Value.Obj doc = obj(docFields);
      List<Finding> findings = new ArrayList<>();
      Depth depth = new Depth();
      Semantics sem = new Semantics(doc, findings, depth);
      // Build a tagToEnum# expr with result_tycon = T.
      LinkedHashMap<String, Value> op = new LinkedHashMap<>();
      op.put("k", new Value.Str("primop"));
      op.put("name", new Value.Str("tagToEnum#"));
      LinkedHashMap<String, Value> exprFields = new LinkedHashMap<>();
      exprFields.put("e", new Value.Str("op"));
      exprFields.put("op", obj(op));
      exprFields.put("args", new Value.Arr(List.of(new Value.Num(0))));
      exprFields.put("result_reps", new Value.Arr(List.of(new Value.Str("lifted"))));
      exprFields.put("result_tycon", obj(tyconId));
      Value.Obj expr = obj(exprFields);
      Method m = Semantics.class.getDeclaredMethod("opResultTycon", Value.Obj.class, String.class);
      m.setAccessible(true);
      m.invoke(sem, expr, "#/rhs");
      boolean hasV66 = false;
      for (Finding f : findings) {
        if (f.rule().equals("V6.6")) {
          hasV66 = true;
        }
      }
      check("tier1: D-118 missing field_reps triggers V6.6", hasV66,
          "findings=" + findings);
    } catch (Exception e) {
      check("tier1: D-118 missing field_reps triggers V6.6", false, e.toString());
    }
  }
}
