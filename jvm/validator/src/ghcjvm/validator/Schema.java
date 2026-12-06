// SPDX-License-Identifier: Apache-2.0
package ghcjvm.validator;

import java.util.ArrayList;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;
import java.util.regex.Pattern;

/**
 * The JSON-Schema subset engine behind the structure phase.
 *
 * <p>The Python oracle validates each node against its own schema definition
 * with nested nodes removed ("shallow" definitions) using
 * {@code jsonschema.Draft202012Validator}, and descends into nested nodes
 * itself. This engine implements exactly the schema keywords the bound
 * contract ({@link JstgSchema}) uses — {@code type, const, enum, required,
 * properties, additionalProperties, items, pattern, minLength, minimum,
 * maximum, minItems, uniqueItems, allOf, oneOf, if/then/else, not, $ref} —
 * with the message wording of the pinned {@code jsonschema} 4.26.0, and the
 * branch-picking of {@code validate._describe} for {@code oneOf}.
 *
 * <p>Schema documents are plain data: {@link Map} (insertion-ordered),
 * {@link List}, {@link String}, {@link Long}, and {@link Boolean}.
 */
final class Schema {
  private Schema() {}

  /** D-115: cached compiled patterns for regexSearch. */
  private static final java.util.concurrent.ConcurrentHashMap<String, Pattern> PATTERN_CACHE =
      new java.util.concurrent.ConcurrentHashMap<>();

  /** One schema failure: the keyword, the instance path, and the message. */
  record Error(
      String validator, List<Object> path, List<Object> schemaPath, String message, List<Error> context) {
    Error(String validator, List<Object> path, List<Object> schemaPath, String message) {
      this(validator, path, schemaPath, message, List.of());
    }
  }

  /** All failures of {@code instance} against {@code schema}. */
  static List<Error> errors(
      Map<String, Object> defs, Object schema, Value instance, Depth depth, String refusePath) {
    List<Error> out = new ArrayList<>();
    validate(defs, schema, instance, List.of(), List.of(), out, depth, refusePath);
    return out;
  }

  /** Whether {@code instance} satisfies {@code schema} (message-free). */
  static boolean valid(
      Map<String, Object> defs, Object schema, Value instance, Depth depth, String refusePath) {
    return isValid(defs, schema, instance, depth, refusePath);
  }

  /**
   * Message-free validity check without allocating path strings or error
   * lists (including oneOf match counting). Used by {@link #valid} and by
   * Structure's per-Ident oneOf fast path so valid Idents don't allocate
   * diagnostics on the failing alternatives.
   */
  static boolean isValid(
      Map<String, Object> defs, Object schema, Value instance, Depth depth, String refusePath) {
    depth.enter(refusePath);
    try {
      return isValidBody(defs, schema, instance, depth, refusePath);
    } finally {
      depth.leave();
    }
  }

  // See Note [B3 Validator Perf]: one small predicate per schema keyword,
  // each inlined by C2 at its hot call site; the dispatch below stays a
  // straight call sequence with no diagnostic allocation.
  private static boolean isRefValid(
      Map<String, Object> defs, Map<String, Object> sch, Value instance, Depth depth, String refusePath) {
    String ref = (String) sch.get("$ref");
    Object target = JstgSchema.resolve(defs, ref);
    return isValidNested(defs, target, instance, depth, refusePath);
  }

  private static boolean isTypeValid(Map<String, Object> sch, Value instance) {
    return isType(instance, (String) sch.get("type"));
  }

  private static boolean isConstValid(Map<String, Object> sch, Value instance) {
    return domEquals(sch.get("const"), instance);
  }

  private static boolean isEnumValid(Map<String, Object> sch, Value instance) {
    for (Object option : asList(sch.get("enum"))) {
      if (domEquals(option, instance)) {
        return true;
      }
    }
    return false;
  }

  private static boolean isRequiredValid(Map<String, Object> sch, Value.Obj o) {
    for (Object prop : asList(sch.get("required"))) {
      if (!o.fields().containsKey(prop)) {
        return false;
      }
    }
    return true;
  }

  private static boolean isPropertiesValid(
      Map<String, Object> defs, Map<String, Object> sch, Value.Obj o, Depth depth, String refusePath) {
    Map<String, Object> props = asMap(sch.get("properties"));
    for (var entry : props.entrySet()) {
      if (o.fields().containsKey(entry.getKey())) {
        if (!isValidNested(defs, entry.getValue(), o.fields().get(entry.getKey()), depth, refusePath)) {
          return false;
        }
      }
    }
    return true;
  }

  private static boolean isAdditionalValid(Map<String, Object> sch, Value.Obj o) {
    Object extra = sch.get("additionalProperties");
    if (!(extra instanceof Boolean b) || b) {
      return true;
    }
    Map<String, Object> props =
        sch.containsKey("properties") ? asMap(sch.get("properties")) : Map.of();
    for (String key : o.fields().keySet()) {
      if (!props.containsKey(key)) {
        return false;
      }
    }
    return true;
  }

  private static boolean isItemsValid(
      Map<String, Object> defs, Map<String, Object> sch, Value.Arr a, Depth depth, String refusePath) {
    Object items = sch.get("items");
    for (Value element : a.items()) {
      if (!isValidNested(defs, items, element, depth, refusePath)) {
        return false;
      }
    }
    return true;
  }

  private static boolean isPatternValid(Map<String, Object> sch, Value.Str s) {
    return regexSearch((String) sch.get("pattern"), s.text());
  }

  private static boolean isMinLengthValid(Map<String, Object> sch, Value.Str s) {
    return (long) s.text().length() >= ((Number) sch.get("minLength")).longValue();
  }

  private static boolean isMinimumValid(Map<String, Object> sch, Value instance) {
    return numValue(instance) >= ((Number) sch.get("minimum")).longValue();
  }

  private static boolean isMaximumValid(Map<String, Object> sch, Value instance) {
    return numValue(instance) <= ((Number) sch.get("maximum")).longValue();
  }

  private static boolean isMinItemsValid(Map<String, Object> sch, Value.Arr a) {
    return (long) a.items().size() >= ((Number) sch.get("minItems")).longValue();
  }

  private static boolean isUniqueValid(Map<String, Object> sch, Value.Arr a) {
    Object unique = sch.get("uniqueItems");
    return !(unique instanceof Boolean b) || !b || uniqueElements(a.items());
  }

  private static boolean isAllOfValid(
      Map<String, Object> defs, Map<String, Object> sch, Value instance, Depth depth, String refusePath) {
    for (Object branch : asList(sch.get("allOf"))) {
      if (!isValidNested(defs, branch, instance, depth, refusePath)) {
        return false;
      }
    }
    return true;
  }

  private static boolean isOneOfValid(
      Map<String, Object> defs, Map<String, Object> sch, Value instance, Depth depth, String refusePath) {
    int matches = 0;
    for (Object branch : asList(sch.get("oneOf"))) {
      if (isValidNested(defs, branch, instance, depth, refusePath)) {
        matches++;
        if (matches > 1) {
          return false;
        }
      }
    }
    return matches == 1;
  }

  private static boolean isIfValid(
      Map<String, Object> defs, Map<String, Object> sch, Value instance, Depth depth, String refusePath) {
    boolean holds = isValidNested(defs, sch.get("if"), instance, depth, refusePath);
    if (holds && sch.containsKey("then")) {
      return isValidNested(defs, sch.get("then"), instance, depth, refusePath);
    }
    if (!holds && sch.containsKey("else")) {
      return isValidNested(defs, sch.get("else"), instance, depth, refusePath);
    }
    return true;
  }

  private static boolean isNotValid(
      Map<String, Object> defs, Map<String, Object> sch, Value instance, Depth depth, String refusePath) {
    return !isValidNested(defs, sch.get("not"), instance, depth, refusePath);
  }

  private static boolean isValidBody(
      Map<String, Object> defs, Object schema, Value instance, Depth depth, String refusePath) {
    if (schema instanceof Boolean b) {
      return b;
    }
    Map<String, Object> sch = asMap(schema);
    if (sch.containsKey("$ref")
        && !isRefValid(defs, sch, instance, depth, refusePath)) {
      return false;
    }
    if (sch.containsKey("type") && !isTypeValid(sch, instance)) {
      return false;
    }
    if (sch.containsKey("const") && !isConstValid(sch, instance)) {
      return false;
    }
    if (sch.containsKey("enum") && !isEnumValid(sch, instance)) {
      return false;
    }
    if (sch.containsKey("required")
        && instance instanceof Value.Obj o
        && !isRequiredValid(sch, o)) {
      return false;
    }
    if (sch.containsKey("properties")
        && instance instanceof Value.Obj o
        && !isPropertiesValid(defs, sch, o, depth, refusePath)) {
      return false;
    }
    if (sch.containsKey("additionalProperties")
        && instance instanceof Value.Obj o
        && !isAdditionalValid(sch, o)) {
      return false;
    }
    if (sch.containsKey("items")
        && instance instanceof Value.Arr a
        && !isItemsValid(defs, sch, a, depth, refusePath)) {
      return false;
    }
    if (sch.containsKey("pattern")
        && instance instanceof Value.Str s
        && !isPatternValid(sch, s)) {
      return false;
    }
    if (sch.containsKey("minLength")
        && instance instanceof Value.Str s
        && !isMinLengthValid(sch, s)) {
      return false;
    }
    if (sch.containsKey("minimum")
        && instance instanceof Value.Num
        && !isMinimumValid(sch, instance)) {
      return false;
    }
    if (sch.containsKey("maximum")
        && instance instanceof Value.Num
        && !isMaximumValid(sch, instance)) {
      return false;
    }
    if (sch.containsKey("minItems")
        && instance instanceof Value.Arr a
        && !isMinItemsValid(sch, a)) {
      return false;
    }
    if (sch.containsKey("uniqueItems")
        && instance instanceof Value.Arr a
        && !isUniqueValid(sch, a)) {
      return false;
    }
    if (sch.containsKey("allOf")
        && !isAllOfValid(defs, sch, instance, depth, refusePath)) {
      return false;
    }
    if (sch.containsKey("oneOf")
        && !isOneOfValid(defs, sch, instance, depth, refusePath)) {
      return false;
    }
    if (sch.containsKey("if")
        && !isIfValid(defs, sch, instance, depth, refusePath)) {
      return false;
    }
    if (sch.containsKey("not")
        && !isNotValid(defs, sch, instance, depth, refusePath)) {
      return false;
    }
    return true;
  }

  private static boolean isValidNested(
      Map<String, Object> defs, Object schema, Value instance, Depth depth, String refusePath) {
    depth.enter(refusePath);
    try {
      return isValidBody(defs, schema, instance, depth, refusePath);
    } finally {
      depth.leave();
    }
  }

  @SuppressWarnings("unchecked")
  private static Map<String, Object> asMap(Object schema) {
    return (Map<String, Object>) schema;
  }

  @SuppressWarnings("unchecked")
  private static List<Object> asList(Object schema) {
    return (List<Object>) schema;
  }

  private static boolean isType(Value instance, String type) {
    return switch (type) {
      case "object" -> instance instanceof Value.Obj;
      case "array" -> instance instanceof Value.Arr;
      case "string" -> instance instanceof Value.Str;
      case "boolean" -> instance instanceof Value.Bool;
      // Bool is not an integer or a number, as in jsonschema's type checker.
      case "integer", "number" -> instance instanceof Value.Num;
      default -> false;
    };
  }

  private static long numValue(Value instance) {
    return ((Value.Num) instance).number();
  }

  private static void validate(
      Map<String, Object> defs,
      Object schema,
      Value instance,
      List<Object> path,
      List<Object> schemaPath,
      List<Error> out,
      Depth depth,
      String refusePath) {
    depth.enter(refusePath);
    try {
      validateBody(defs, schema, instance, path, schemaPath, out, depth, refusePath);
    } finally {
      depth.leave();
    }
  }

  private static List<Object> extended(List<Object> base, Object segment) {
    ArrayList<Object> out = new ArrayList<>(base.size() + 1);
    out.addAll(base);
    out.add(segment);
    return out;
  }

  private static void err(
      List<Error> out, String validator, List<Object> path, List<Object> schemaPath, String message) {
    out.add(new Error(validator, List.copyOf(path), List.copyOf(schemaPath), message));
  }

  private static void validateBody(
      Map<String, Object> defs,
      Object schema,
      Value instance,
      List<Object> path,
      List<Object> schemaPath,
      List<Error> out,
      Depth depth,
      String refusePath) {
    if (schema instanceof Boolean b) {
      if (!b) {
        err(out, "false", path, schemaPath, "False schema does not allow " + Canonical.pyReprValue(instance));
      }
      return;
    }
    Map<String, Object> sch = asMap(schema);

    if (sch.containsKey("$ref")) {
      String ref = (String) sch.get("$ref");
      Object target = JstgSchema.resolve(defs, ref);
      validate(defs, target, instance, path, schemaPath, out, depth, refusePath);
    }

    if (sch.containsKey("type")) {
      String type = (String) sch.get("type");
      if (!isType(instance, type)) {
        err(
            out,
            "type",
            path,
            extended(schemaPath, "type"),
            Canonical.pyReprValue(instance) + " is not of type " + Canonical.pyRepr(type));
      }
    }

    if (sch.containsKey("const")) {
      Object want = sch.get("const");
      if (!domEquals(want, instance)) {
        err(
            out,
            "const",
            path,
            extended(schemaPath, "const"),
            Canonical.pyReprDom(want) + " was expected");
      }
    }

    if (sch.containsKey("enum")) {
      List<Object> options = asList(sch.get("enum"));
      boolean found = false;
      for (Object option : options) {
        if (domEquals(option, instance)) {
          found = true;
          break;
        }
      }
      if (!found) {
        err(
            out,
            "enum",
            path,
            extended(schemaPath, "enum"),
            Canonical.pyReprValue(instance) + " is not one of " + Canonical.pyReprDom(options));
      }
    }

    if (sch.containsKey("required") && instance instanceof Value.Obj o) {
      for (Object prop : asList(sch.get("required"))) {
        if (!o.fields().containsKey(prop)) {
          err(
              out,
              "required",
              path,
              extended(schemaPath, "required"),
              Canonical.pyRepr((String) prop) + " is a required property");
        }
      }
    }

    if (sch.containsKey("properties") && instance instanceof Value.Obj o) {
      Map<String, Object> props = asMap(sch.get("properties"));
      for (var entry : props.entrySet()) {
        if (o.fields().containsKey(entry.getKey())) {
          validate(
              defs,
              entry.getValue(),
              o.fields().get(entry.getKey()),
              extended(path, entry.getKey()),
              extended(extended(schemaPath, "properties"), entry.getKey()),
              out,
              depth,
              refusePath);
        }
      }
    }

    if (sch.containsKey("additionalProperties") && instance instanceof Value.Obj o) {
      Object extra = sch.get("additionalProperties");
      Map<String, Object> props = sch.containsKey("properties") ? asMap(sch.get("properties")) : Map.of();
      if (extra instanceof Boolean b && !b) {
        ArrayList<String> unknown = new ArrayList<>();
        for (String key : o.fields().keySet()) {
          if (!props.containsKey(key)) {
            unknown.add(key);
          }
        }
        unknown.sort(Canonical::compareKeys);
        if (!unknown.isEmpty()) {
          StringBuilder joined = new StringBuilder();
          for (int k = 0; k < unknown.size(); k++) {
            if (k > 0) {
              joined.append(", ");
            }
            joined.append(Canonical.pyRepr(unknown.get(k)));
          }
          String verb = unknown.size() == 1 ? "was" : "were";
          err(
              out,
              "additionalProperties",
              path,
              extended(schemaPath, "additionalProperties"),
              "Additional properties are not allowed (" + joined + " " + verb + " unexpected)");
        }
      }
    }

    if (sch.containsKey("items") && instance instanceof Value.Arr a) {
      Object items = sch.get("items");
      List<Value> elements = a.items();
      for (int k = 0; k < elements.size(); k++) {
        validate(
            defs,
            items,
            elements.get(k),
            extended(path, k),
            extended(schemaPath, "items"),
            out,
            depth,
            refusePath);
      }
    }

    if (sch.containsKey("pattern") && instance instanceof Value.Str s) {
      String pattern = (String) sch.get("pattern");
      if (!regexSearch(pattern, s.text())) {
        err(
            out,
            "pattern",
            path,
            extended(schemaPath, "pattern"),
            Canonical.pyReprValue(instance) + " does not match " + Canonical.pyRepr(pattern));
      }
    }

    if (sch.containsKey("minLength") && instance instanceof Value.Str s) {
      long min = ((Number) sch.get("minLength")).longValue();
      if (s.text().length() < min) {
        String tail = min == 1 ? "should be non-empty" : "is too short";
        err(out, "minLength", path, extended(schemaPath, "minLength"), Canonical.pyReprValue(instance) + " " + tail);
      }
    }

    if (sch.containsKey("minimum") && instance instanceof Value.Num) {
      long min = ((Number) sch.get("minimum")).longValue();
      if (numValue(instance) < min) {
        err(
            out,
            "minimum",
            path,
            extended(schemaPath, "minimum"),
            Canonical.pyReprValue(instance) + " is less than the minimum of " + min);
      }
    }

    if (sch.containsKey("maximum") && instance instanceof Value.Num) {
      long max = ((Number) sch.get("maximum")).longValue();
      if (numValue(instance) > max) {
        err(
            out,
            "maximum",
            path,
            extended(schemaPath, "maximum"),
            Canonical.pyReprValue(instance) + " is greater than the maximum of " + max);
      }
    }

    if (sch.containsKey("minItems") && instance instanceof Value.Arr a) {
      long min = ((Number) sch.get("minItems")).longValue();
      if (a.items().size() < min) {
        String tail = min == 1 ? "should be non-empty" : "is too short";
        err(out, "minItems", path, extended(schemaPath, "minItems"), Canonical.pyReprValue(instance) + " " + tail);
      }
    }

    if (sch.containsKey("uniqueItems") && instance instanceof Value.Arr a) {
      Object unique = sch.get("uniqueItems");
      if (unique instanceof Boolean b && b && !uniqueElements(a.items())) {
        err(
            out,
            "uniqueItems",
            path,
            extended(schemaPath, "uniqueItems"),
            Canonical.pyReprValue(instance) + " has non-unique elements");
      }
    }

    if (sch.containsKey("allOf")) {
      List<Object> branches = asList(sch.get("allOf"));
      for (int k = 0; k < branches.size(); k++) {
        validate(
            defs, branches.get(k), instance, path, extended(extended(schemaPath, "allOf"), k), out, depth, refusePath);
      }
    }

    if (sch.containsKey("oneOf")) {
      List<Object> branches = asList(sch.get("oneOf"));
      List<Error> context = new ArrayList<>();
      Object firstValid = null;
      int k = 0;
      for (; k < branches.size(); k++) {
        List<Error> branchErrors = new ArrayList<>();
        validate(
            defs,
            branches.get(k),
            instance,
            path,
            extended(extended(schemaPath, "oneOf"), k),
            branchErrors,
            depth,
            refusePath);
        if (branchErrors.isEmpty()) {
          firstValid = branches.get(k);
          k++;
          break;
        }
        context.addAll(branchErrors);
      }
      if (firstValid == null) {
        out.add(
            new Error(
                "oneOf",
                List.copyOf(path),
                List.copyOf(extended(schemaPath, "oneOf")),
                Canonical.pyReprValue(instance) + " is not valid under any of the given schemas",
                List.copyOf(context)));
      }
      // Any remaining branch that also validates is reported, as in oneOf's
      // "valid under each of" follow-up. The scan resumes past the break, so
      // branches at or before the first valid one are not re-counted.
      List<Object> more = new ArrayList<>();
      for (; k < branches.size(); k++) {
        if (valid(defs, branches.get(k), instance, depth, refusePath)) {
          more.add(branches.get(k));
        }
      }
      if (firstValid != null && !more.isEmpty()) {
        more.add(firstValid);
        StringBuilder reprs = new StringBuilder();
        for (int m = 0; m < more.size(); m++) {
          if (m > 0) {
            reprs.append(", ");
          }
          reprs.append(Canonical.pyReprDom(more.get(m)));
        }
        err(
            out,
            "oneOf",
            path,
            extended(schemaPath, "oneOf"),
            Canonical.pyReprValue(instance) + " is valid under each of " + reprs);
      }
    }

    if (sch.containsKey("if")) {
      boolean holds = valid(defs, sch.get("if"), instance, depth, refusePath);
      if (holds && sch.containsKey("then")) {
        validate(
            defs, sch.get("then"), instance, path, extended(schemaPath, "then"), out, depth, refusePath);
      } else if (!holds && sch.containsKey("else")) {
        validate(
            defs, sch.get("else"), instance, path, extended(schemaPath, "else"), out, depth, refusePath);
      }
    }

    if (sch.containsKey("not")) {
      Object sub = sch.get("not");
      if (valid(defs, sub, instance, depth, refusePath)) {
        err(
            out,
            "not",
            path,
            extended(schemaPath, "not"),
            Canonical.pyReprValue(instance) + " should not be valid under " + Canonical.pyReprDom(sub));
      }
    }
  }

  private static boolean uniqueElements(List<Value> items) {
    // See Note [B3 Validator Perf]: single-pass O(N) duplicate probe. The
    // canonical rendering is injective on canonical values (sorted keys, no
    // duplicate keys, scalar formatting fixed), so rendering equality is
    // exactly deep equality; the message names no elements, so the verdict
    // is unchanged.
    java.util.HashSet<String> seen = java.util.HashSet.newHashSet(items.size());
    for (Value item : items) {
      String rendering =
          new String(Canonical.render(item), java.nio.charset.StandardCharsets.UTF_8);
      if (!seen.add(rendering)) {
        return false;
      }
    }
    return true;
  }

  /**
   * Python {@code re.search} for the contract's fully-anchored patterns: a
   * full match, or a match of the text without one trailing newline (which
   * Python's {@code $} also accepts).
   */
  private static boolean regexSearch(String pattern, String text) {
    Pattern compiled = PATTERN_CACHE.computeIfAbsent(pattern, Pattern::compile);
    if (compiled.matcher(text).matches()) {
      return true;
    }
    return text.endsWith("\n") && compiled.matcher(text.substring(0, text.length() - 1)).matches();
  }

  /** Schema-dom list equality against an array value (const/enum). */
  private static boolean domListEquals(List<Object> dom, Value.Arr a) {
    if (dom.size() != a.items().size()) {
      return false;
    }
    for (int k = 0; k < a.items().size(); k++) {
      if (!domEquals(dom.get(k), a.items().get(k))) {
        return false;
      }
    }
    return true;
  }

  /** Schema-dom map equality against an object value (const/enum). */
  private static boolean domMapEquals(Map<String, Object> m, Value.Obj o) {
    if (!o.fields().keySet().equals(m.keySet())) {
      return false;
    }
    for (var entry : m.entrySet()) {
      if (!domEquals(entry.getValue(), o.fields().get(entry.getKey()))) {
        return false;
      }
    }
    return true;
  }

  /** Schema-dom equality against a document value (const/enum). */
  static boolean domEquals(Object dom, Value instance) {
    if (dom instanceof String s) {
      return instance instanceof Value.Str t && s.equals(t.text());
    }
    if (dom instanceof Boolean b) {
      return instance instanceof Value.Bool t && b == t.flag();
    }
    if (dom instanceof Number) {
      return instance instanceof Value.Num t && ((Number) dom).longValue() == t.number();
    }
    if (dom instanceof List) {
      return instance instanceof Value.Arr a && domListEquals(asList(dom), a);
    }
    if (dom instanceof Map) {
      return instance instanceof Value.Obj o && domMapEquals(asMap(dom), o);
    }
    return false;
  }

  /** Orders schema errors by their instance path, as {@code check} sorts them. */
  static int compareErrorPaths(Error a, Error b) {
    List<Object> x = a.path();
    List<Object> y = b.path();
    for (int k = 0; k < Math.min(x.size(), y.size()); k++) {
      int c = x.get(k).toString().compareTo(y.get(k).toString());
      if (c != 0) {
        return c;
      }
    }
    return Integer.compare(x.size(), y.size());
  }

  /**
   * Picks the message for a schema error, unwrapping a {@code oneOf} to the
   * single branch it meant (the one without a {@code const} failure),
   * exactly as {@code validate._describe}.
   */
  static String describe(Error error) {
    if (error.validator().equals("oneOf") && !error.context().isEmpty()) {
      // Group by the branch index relative to this oneOf error, as
      // validate._describe groups by relative_schema_path[0]: context paths
      // are absolute, so the branch sits just past this error's own path.
      int base = error.schemaPath().size();
      LinkedHashMap<Object, List<Error>> branches = new LinkedHashMap<>();
      for (Error sub : error.context()) {
        Object key = sub.schemaPath().size() > base ? sub.schemaPath().get(base) : null;
        branches.computeIfAbsent(key, ignored -> new ArrayList<>()).add(sub);
      }
      ArrayList<List<Error>> meant = new ArrayList<>();
      for (List<Error> group : branches.values()) {
        boolean hasConst = false;
        for (Error sub : group) {
          if (sub.validator().equals("const")) {
            hasConst = true;
            break;
          }
        }
        if (!hasConst) {
          meant.add(group);
        }
      }
      if (meant.size() == 1) {
        Error sub = meant.get(0).get(0);
        for (Error candidate : meant.get(0)) {
          if (candidate.path().size() < sub.path().size()) {
            sub = candidate;
          }
        }
        String where = Canonical.suffix(sub.path());
        return (where.isEmpty() ? "" : "at " + where + ": ") + describe(sub);
      }
    }
    String message = error.message().replace('\n', ' ');
    return message.length() <= 240 ? message : message.substring(0, 237) + "...";
  }
}
