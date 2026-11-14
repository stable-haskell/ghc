// SPDX-License-Identifier: Apache-2.0
package ghcjvm.validator;

import java.math.BigInteger;
import java.util.ArrayList;
import java.util.LinkedHashMap;
import java.util.LinkedHashSet;
import java.util.List;
import java.util.Map;
import java.util.Set;
import java.util.TreeMap;

/**
 * Phase 3: the semantic rules of sections 2-9, on a structurally valid document.
 *
 * <p>Ports {@code validate._Semantics}. Runs only when the earlier phases are
 * clean, so field access is direct: the structure walk has established every
 * shape this phase assumes.
 */
final class Semantics {
  private final Value.Obj doc;
  private final List<Finding> findings;
  private final Depth depth;

  private final String homeUnit;
  private final String homeName;

  /** Feature to the path of the first construct needing it. */
  private final LinkedHashMap<String, String> features = new LinkedHashMap<>();

  private record IdentAt(Value ident, String path) {}

  /** Canonical rendering to the first use site. */
  private final LinkedHashMap<String, IdentAt> usedConstructors = new LinkedHashMap<>();

  private final LinkedHashMap<String, IdentAt> usedTycons = new LinkedHashMap<>();

  /** Canonical rendering to the path of the top-level binder. */
  private final LinkedHashMap<String, String> top = new LinkedHashMap<>();

  private final Map<String, Value> topClosures = new LinkedHashMap<>();
  private final Map<String, String> topKinds = new LinkedHashMap<>();
  private final Map<String, Value> externalEntries = new LinkedHashMap<>();
  private final java.util.HashSet<String> externalIds = new java.util.HashSet<>();
  private final java.util.HashSet<String> resolved = new java.util.HashSet<>();
  private final Map<String, Integer> scope = new java.util.HashMap<>();
  private final Map<String, Value> tyconTable = new LinkedHashMap<>();
  private final Map<String, Value> constructorTable = new LinkedHashMap<>();
  private final LinkedHashMap<String, IdentAt> resultTycons = new LinkedHashMap<>();
  /** Pre-indexed constructor membership per tycon: tycon rendering to member constructor renderings. */
  private final Map<String, Set<String>> tyconMembers = new LinkedHashMap<>();
  /**
   * Pre-indexed constructor tags per tycon: tycon rendering to (constructor
   * rendering to every listed tag). The set preserves the original any-match
   * V9.3 semantics when a tycon pathologically lists one constructor twice
   * with different tags, while key lookup stays O(1).
   */
  private final Map<String, Map<String, Set<Integer>>> tyconConTags = new LinkedHashMap<>();
  /** First-listed tag per (tycon, constructor), for the V9.3 diagnostic (old listed.get(0)). */
  private final Map<String, Map<String, Integer>> tyconConFirstTag = new LinkedHashMap<>();

  Semantics(Value.Obj doc, List<Finding> findings, Depth depth) {
    this.doc = doc;
    this.findings = findings;
    this.depth = depth;
    Value.Obj module = (Value.Obj) Value.field(doc, "module");
    this.homeUnit = Value.text(module, "unit");
    this.homeName = Value.text(module, "name");
    for (Value item : Value.items(doc, "bindings")) {
      Value.Obj entry = (Value.Obj) item;
      if ("string".equals(Value.text(entry, "kind"))) {
        Value.Obj binder = (Value.Obj) Value.field(entry, "binder");
        topKinds.putIfAbsent(Canonical.rendering(Value.field(binder, "id")), "string");
        continue;
      }
      for (Value bind : Value.items(entry, "binds")) {
        Value.Obj pair = (Value.Obj) bind;
        Value.Obj binder = (Value.Obj) Value.field(pair, "binder");
        String rendering = Canonical.rendering(Value.field(binder, "id"));
        Value rhs = Value.field(pair, "rhs");
        if ("closure".equals(Value.text((Value.Obj) rhs, "kind"))) {
          topClosures.putIfAbsent(rendering, rhs);
          topKinds.putIfAbsent(rendering, "closure");
        } else {
          topKinds.putIfAbsent(rendering, Value.text((Value.Obj) rhs, "kind"));
        }
      }
    }
    for (Value entry : Value.items(doc, "externals")) {
      externalEntries.putIfAbsent(
          Canonical.rendering(Value.field(entry, "id")), entry);
    }
    externalIds.addAll(externalEntries.keySet());
    for (Value entry : Value.items(doc, "tycons")) {
      tyconTable.putIfAbsent(Canonical.rendering(Value.field(entry, "id")), entry);
    }
    for (Value entry : Value.items(doc, "constructors")) {
      constructorTable.putIfAbsent(Canonical.rendering(Value.field(entry, "id")), entry);
    }
    for (Map.Entry<String, Value> e : tyconTable.entrySet()) {
      LinkedHashMap<String, LinkedHashSet<Integer>> tags = new LinkedHashMap<>();
      LinkedHashMap<String, Integer> first = new LinkedHashMap<>();
      for (Value con : Value.items((Value.Obj) e.getValue(), "constructors")) {
        String ck = Canonical.rendering(Value.field((Value.Obj) con, "id"));
        int tag = ((Value.Num) Value.field((Value.Obj) con, "tag")).number();
        tags.computeIfAbsent(ck, k -> new LinkedHashSet<>()).add(tag);
        first.putIfAbsent(ck, tag);
      }
      LinkedHashMap<String, Set<Integer>> frozen = new LinkedHashMap<>();
      for (Map.Entry<String, LinkedHashSet<Integer>> t : tags.entrySet()) {
        frozen.put(t.getKey(), Set.copyOf(t.getValue()));
      }
      tyconMembers.put(e.getKey(), Set.copyOf(tags.keySet()));
      tyconConTags.put(e.getKey(), Map.copyOf(frozen));
      tyconConFirstTag.put(e.getKey(), Map.copyOf(first));
    }
  }

  private void add(String rule, String path, String message) {
    findings.add(new Finding(rule, path, message));
  }

  private void feature(String name, String path) {
    features.putIfAbsent(name, path);
  }

  /** A short human-readable form of an identity, for messages. */
  static String show(Value ident) {
    if (!(ident instanceof Value.Obj o)) {
      return Canonical.pyReprValue(ident);
    }
    String text = String.valueOf(Value.text(o, "name"));
    if (Value.has(o, "module")) {
      text = Value.text(o, "unit") + ":" + Value.text(o, "module") + "." + text;
    }
    if (Value.has(o, "ord")) {
      text += "#" + ((Value.Num) Value.field(o, "ord")).number();
    }
    // Mirrors: ns not in ("v", None) or "parent" in ident. A missing ns
    // renders as None, as in Python's f-string.
    String ns = Value.text(o, "ns");
    boolean qualified = (ns != null && !"v".equals(ns)) || Value.has(o, "parent");
    if (qualified) {
      text += " (ns " + (ns == null ? "None" : ns);
      if (Value.has(o, "parent")) {
        text += ", parent " + Value.text(o, "parent");
      }
      text += ")";
    }
    return text;
  }

  /**
   * GHC's root-main binder, inserted into the main module (spec V3.2):
   * {@code :Main.main} is a global binding in unit {@code main}.
   */
  private static boolean isRootMain(Value ident) {
    return ident instanceof Value.Obj o
        && "binding".equals(Value.text(o, "entity"))
        && "main".equals(Value.text(o, "unit"))
        && ":Main".equals(Value.text(o, "module"))
        && "main".equals(Value.text(o, "name"))
        && "v".equals(Value.text(o, "ns"))
        && !Value.has(o, "ord")
        && !Value.has(o, "parent");
  }

  void run() {
    Header.header(doc, findings);
    topBinders();
    List<Value> bindings = Value.items(doc, "bindings");
    for (int i = 0; i < bindings.size(); i++) {
      Value.Obj item = (Value.Obj) bindings.get(i);
      if ("string".equals(Value.text(item, "kind"))) {
        reps(
            Value.field((Value.Obj) Value.field(item, "binder"), "reps"),
            "#/bindings/" + i + "/binder/reps");
        continue;
      }
      List<Value> binds = Value.items(item, "binds");
      if (!isTrue(Value.field(item, "rec")) && binds.size() != 1) {
        add(
            "V5.1",
            "#/bindings/" + i + "/binds",
            "a non-recursive group has exactly one BIND, not " + binds.size());
      }
      for (int j = 0; j < binds.size(); j++) {
        Value.Obj bind = (Value.Obj) binds.get(j);
        String path = "#/bindings/" + i + "/binds/" + j;
        reps(
            Value.field((Value.Obj) Value.field(bind, "binder"), "reps"),
            path + "/binder/reps");
        localOrdinals(Value.field(bind, "rhs"), path + "/rhs");
        rhs(Value.field(bind, "rhs"), path + "/rhs", true);
        optFacts(bind, path);
      }
    }
    tables();
    externals();
    exactFeatures();
  }

  private static boolean isTrue(Value v) {
    return v instanceof Value.Bool b && b.flag();
  }

  // -- section 2 --------------------------------------------------------

  private void exactFeatures() {
    List<Value> declared = Value.items(doc, "requires");
    TreeMap<String, String> ordered = new TreeMap<>(Canonical::compareKeys);
    ordered.putAll(features);
    for (var entry : ordered.entrySet()) {
      if (!containsString(declared, entry.getKey())) {
        add(
            "V2.5",
            entry.getValue(),
            "this construct needs feature "
                + Canonical.pyRepr(entry.getKey())
                + ", which requires does not list");
      }
    }
    for (int k = 0; k < declared.size(); k++) {
      String name = ((Value.Str) declared.get(k)).text();
      if (!features.containsKey(name)) {
        add(
            "V2.5",
            "#/requires/" + k,
            "feature " + Canonical.pyRepr(name) + " is listed, but no construct in the document needs it");
      }
    }
  }

  private static boolean containsString(List<Value> items, String want) {
    for (Value item : items) {
      if (item instanceof Value.Str s && s.text().equals(want)) {
        return true;
      }
    }
    return false;
  }

  // -- section 3 --------------------------------------------------------

  /** Ordinal scope key: the (ns, parent, name) triple, as Python's tuple key. */
  private record OrdKey(String ns, String parent, String name) {}

  private void topBinders() {
    ArrayList<Value> binders = new ArrayList<>();
    ArrayList<String> paths = new ArrayList<>();
    List<Value> bindings = Value.items(doc, "bindings");
    for (int i = 0; i < bindings.size(); i++) {
      Value.Obj item = (Value.Obj) bindings.get(i);
      if ("string".equals(Value.text(item, "kind"))) {
        binders.add(Value.field((Value.Obj) Value.field(item, "binder"), "id"));
        paths.add("#/bindings/" + i + "/binder/id");
      } else {
        List<Value> binds = Value.items(item, "binds");
        for (int j = 0; j < binds.size(); j++) {
          Value.Obj bind = (Value.Obj) binds.get(j);
          binders.add(Value.field((Value.Obj) Value.field(bind, "binder"), "id"));
          paths.add("#/bindings/" + i + "/binds/" + j + "/binder/id");
        }
      }
    }
    Map<OrdKey, Integer> nextOrdinal = new java.util.HashMap<>();
    for (int k = 0; k < binders.size(); k++) {
      Value.Obj ident = (Value.Obj) binders.get(k);
      String path = paths.get(k);
      String rendering = Canonical.rendering(ident);
      if (!homeUnit.equals(Value.text(ident, "unit"))
          || !homeName.equals(Value.text(ident, "module"))) {
        if (!(isRootMain(ident) && "main".equals(homeUnit))) {
          add(
              "V3.2",
              path,
              "top-level binder " + show(ident) + " is not in this document's module " + homeUnit + ":" + homeName);
        }
      }
      if (top.containsKey(rendering)) {
        add("V3.2", path, "top-level binder " + show(ident) + " equals the binder at " + top.get(rendering));
      } else {
        top.put(rendering, path);
      }
      if (Value.has(ident, "ord")) {
        OrdKey key =
            new OrdKey(Value.text(ident, "ns"), Value.text(ident, "parent"), Value.text(ident, "name"));
        int expected = nextOrdinal.getOrDefault(key, 0);
        nextOrdinal.put(key, expected + 1);
        int ord = ((Value.Num) Value.field(ident, "ord")).number();
        if (ord != expected) {
          add(
              "V3.3",
              path + "/ord",
              "internal top-level binder " + show(ident) + " has ordinal " + ord + "; document order gives " + expected);
        }
      }
    }
  }

  private record BinderAt(Value binder, String path) {}

  private void localOrdinals(Value rhs, String path) {
    ArrayList<BinderAt> binders = new ArrayList<>();
    collectLocalBinders((Value.Obj) rhs, path, binders);
    Map<OrdKey, Integer> nextOrdinal = new java.util.HashMap<>();
    Map<String, String> bound = new java.util.HashMap<>();
    for (BinderAt entry : binders) {
      Value.Obj ident = (Value.Obj) Value.field((Value.Obj) entry.binder(), "id");
      OrdKey key =
          new OrdKey(Value.text(ident, "ns"), Value.text(ident, "parent"), Value.text(ident, "name"));
      int expected = nextOrdinal.getOrDefault(key, 0);
      nextOrdinal.put(key, expected + 1);
      String rendering = Canonical.rendering(ident);
      if (bound.containsKey(rendering)) {
        add(
            "V3.4",
            entry.path() + "/id",
            "local identity " + show(ident) + " is bound again; first bound at " + bound.get(rendering));
      } else {
        bound.put(rendering, entry.path());
      }
      int ord = ((Value.Num) Value.field(ident, "ord")).number();
      if (ord != expected) {
        add(
            "V3.4",
            entry.path() + "/id/ord",
            "local binder " + show(ident) + " has ordinal " + ord + "; pre-order gives " + expected);
      }
    }
  }

  /** Appends (binder, path) for a right-hand side, in the pre-order of section 4. */
  private static void collectLocalBinders(Value.Obj rhs, String path, List<BinderAt> out) {
    if ("closure".equals(Value.text(rhs, "kind"))) {
      List<Value> args = Value.items(rhs, "args");
      for (int k = 0; k < args.size(); k++) {
        out.add(new BinderAt(args.get(k), path + "/args/" + k));
      }
      collectExprBinders((Value.Obj) Value.field(rhs, "body"), path + "/body", out);
    }
  }

  private static void collectExprBinders(Value.Obj expr, String path, List<BinderAt> out) {
    String e = Value.text(expr, "e");
    if ("case".equals(e)) {
      collectExprBinders((Value.Obj) Value.field(expr, "scrut"), path + "/scrut", out);
      out.add(new BinderAt(Value.field(expr, "binder"), path + "/binder"));
      List<Value> alts = Value.items(expr, "alts");
      for (int a = 0; a < alts.size(); a++) {
        Value.Obj alt = (Value.Obj) alts.get(a);
        List<Value> binders = Value.items(alt, "binders");
        for (int k = 0; k < binders.size(); k++) {
          out.add(new BinderAt(binders.get(k), path + "/alts/" + a + "/binders/" + k));
        }
        collectExprBinders((Value.Obj) Value.field(alt, "rhs"), path + "/alts/" + a + "/rhs", out);
      }
    } else if ("let".equals(e) || "let-no-escape".equals(e)) {
      List<Value> binds = Value.items(expr, "binds");
      for (int k = 0; k < binds.size(); k++) {
        out.add(new BinderAt(Value.field((Value.Obj) binds.get(k), "binder"), path + "/binds/" + k + "/binder"));
      }
      for (int k = 0; k < binds.size(); k++) {
        collectLocalBinders((Value.Obj) Value.field((Value.Obj) binds.get(k), "rhs"), path + "/binds/" + k + "/rhs", out);
      }
      collectExprBinders((Value.Obj) Value.field(expr, "body"), path + "/body", out);
    } else if ("tick".equals(e)) {
      collectExprBinders((Value.Obj) Value.field(expr, "body"), path + "/body", out);
    }
  }

  // -- section 4 and the walk -------------------------------------------

  private void enter(List<Value> binders) {
    for (Value binder : binders) {
      String key = Canonical.rendering(Value.field((Value.Obj) binder, "id"));
      scope.put(key, scope.getOrDefault(key, 0) + 1);
    }
  }

  private void leave(List<Value> binders) {
    for (Value binder : binders) {
      String key = Canonical.rendering(Value.field((Value.Obj) binder, "id"));
      int left = scope.get(key) - 1;
      if (left == 0) {
        scope.remove(key);
      } else {
        scope.put(key, left);
      }
    }
  }

  private void use(Value ident, String path) {
    String rendering = Canonical.rendering(ident);
    if (!Value.has(ident, "unit")) {
      if (!scope.containsKey(rendering)) {
        add("V4.1", path, "local identity " + show(ident) + " is not in scope here");
      }
    } else if (top.containsKey(rendering)) {
      return;
    } else if (externalIds.contains(rendering)) {
      Value.Obj entry = (Value.Obj) ident;
      if (homeUnit.equals(Value.text(entry, "unit")) && homeName.equals(Value.text(entry, "module"))) {
        add(
            "V4.1",
            path,
            show(ident) + " is listed in externals but is in this document's module and is not a top-level binder");
      } else {
        resolved.add(rendering);
      }
    } else {
      add(
          "V4.1",
          path,
          show(ident) + " is neither a top-level binder of this document nor listed in externals");
    }
  }

  private void reps(Value node, String path) {
    List<Value> items = Value.arrayOf(node);
    for (int k = 0; k < items.size(); k++) {
      String text = items.get(k) instanceof Value.Str s ? s.text() : null;
      rep(text, path + "/" + k);
    }
  }

  private void rep(String text, String path) {
    if (text != null && text.startsWith("vec:")) {
      feature("vec", path);
    }
  }

  private void args(List<Value> args, String path) {
    for (int k = 0; k < args.size(); k++) {
      Value.Obj arg = (Value.Obj) args.get(k);
      if (Value.has(arg, "var")) {
        use(Value.field(arg, "var"), path + "/" + k + "/var");
      } else {
        lit((Value.Obj) Value.field(arg, "lit"), path + "/" + k + "/lit");
      }
    }
  }

  private static final BigInteger I64_MIN = BigInteger.ONE.shiftLeft(63).negate();
  private static final BigInteger I64_MAX = BigInteger.ONE.shiftLeft(63).subtract(BigInteger.ONE);
  private static final BigInteger I8_MIN = BigInteger.valueOf(-(1L << 7));
  private static final BigInteger I8_MAX = BigInteger.valueOf((1L << 7) - 1);
  private static final BigInteger I16_MIN = BigInteger.valueOf(-(1L << 15));
  private static final BigInteger I16_MAX = BigInteger.valueOf((1L << 15) - 1);
  private static final BigInteger I32_MIN = BigInteger.valueOf(-(1L << 31));
  private static final BigInteger I32_MAX = BigInteger.valueOf((1L << 31) - 1);
  private static final BigInteger U64_MAX = BigInteger.ONE.shiftLeft(64).subtract(BigInteger.ONE);
  private static final BigInteger U8_MAX = BigInteger.valueOf((1L << 8) - 1);
  private static final BigInteger U16_MAX = BigInteger.valueOf((1L << 16) - 1);
  private static final BigInteger U32_MAX = BigInteger.valueOf((1L << 32) - 1);
  private static final BigInteger MAX_CODE_POINT = BigInteger.valueOf(0x10FFFF);

  private static BigInteger[] rangeOf(String type) {
    return switch (type) {
      case "int", "int64" -> new BigInteger[] {I64_MIN, I64_MAX};
      case "int8" -> new BigInteger[] {I8_MIN, I8_MAX};
      case "int16" -> new BigInteger[] {I16_MIN, I16_MAX};
      case "int32" -> new BigInteger[] {I32_MIN, I32_MAX};
      case "word", "word64" -> new BigInteger[] {BigInteger.ZERO, U64_MAX};
      case "word8" -> new BigInteger[] {BigInteger.ZERO, U8_MAX};
      case "word16" -> new BigInteger[] {BigInteger.ZERO, U16_MAX};
      case "word32" -> new BigInteger[] {BigInteger.ZERO, U32_MAX};
      default -> null;
    };
  }

  /**
   * Parses a schema-admitted integer literal, accepting the single trailing
   * newline Python's {@code $}-anchored patterns admit, exactly as Python's
   * {@code int} does ({@code int("1\n") == 1}). Returns {@code null} when the
   * text is not an integer.
   */
  private static BigInteger parseInt(String value) {
    try {
      return new BigInteger(value);
    } catch (NumberFormatException first) {
      if (value.endsWith("\n")) {
        try {
          return new BigInteger(value.substring(0, value.length() - 1));
        } catch (NumberFormatException second) {
          return null;
        }
      }
      return null;
    }
  }

  private void lit(Value.Obj lit, String path) {
    String kind = Value.text(lit, "l");
    if ("number".equals(kind)) {
      if ("bignat".equals(Value.text(lit, "type"))) {
        feature("bignat", path);
        return;
      }
      BigInteger[] range = rangeOf(Value.text(lit, "type"));
      String value = Value.text(lit, "value");
      String digits = value.startsWith("-") ? value.substring(1) : value;
      BigInteger parsed = null;
      if (digits.length() <= 20) {
        parsed = parseInt(value);
      }
      if (digits.length() > 20
          || parsed == null
          || parsed.compareTo(range[0]) < 0
          || parsed.compareTo(range[1]) > 0) {
        add("V7.2", path + "/value", "value " + value + " does not fit type " + Value.text(lit, "type"));
      }
    } else if ("char".equals(kind)) {
      String value = Value.text(lit, "value");
      BigInteger parsed = null;
      if (value.length() <= 7) {
        parsed = parseInt(value);
      }
      if (value.length() > 7 || parsed == null || parsed.compareTo(MAX_CODE_POINT) > 0) {
        add("V7.2", path + "/value", "char value " + value + " is not a code point");
      }
    } else if ("rubbish".equals(kind)) {
      feature("rubbish", path);
      reps(Value.field(lit, "reps"), path + "/reps");
    } else if ("label".equals(kind)) {
      feature("ffi", path);
    }
  }

  private void ccs(Value.Obj rhs, String path) {
    if ("singleton".equals(Value.text(rhs, "ccs"))) {
      feature("profiling", path + "/ccs");
    }
  }

  private void rhs(Value node, String path, boolean top) {
    depth.enter(path);
    try {
      Value.Obj rhs = (Value.Obj) node;
      ccs(rhs, path);
      if ("con".equals(Value.text(rhs, "kind"))) {
        useConstructor(Value.field(rhs, "con"), path + "/con");
        if (Value.has(rhs, "ticks")) {
          feature("ticks", path + "/ticks");
        }
        args(Value.arrayOf(Value.field(rhs, "args")), path + "/args");
        return;
      }
      if (Value.has(rhs, "dead_end")) {
        Value version = Value.field(doc, "version");
        if (version instanceof Value.Str s
            && ("2.0-draft".equals(s.text()) || "2.1-draft".equals(s.text()))) {
          add(
              "V6.4",
              path + "/dead_end",
              "dead_end is present on version " + s.text() + "; the key needs 2.2-draft");
        }
        List<Value> closureArgs = Value.items(rhs, "args");
        if (!(top && "reentrant".equals(Value.text(rhs, "update")) && !closureArgs.isEmpty())) {
          add(
              "V6.4",
              path + "/dead_end",
              "dead_end is carried only by a top-level reentrant closure with arguments");
        }
      }
      Map<String, String> seen = new java.util.HashMap<>();
      List<Value> free = Value.items(rhs, "free");
      for (int k = 0; k < free.size(); k++) {
        Value ident = free.get(k);
        String where = path + "/free/" + k;
        use(ident, where);
        String rendering = Canonical.rendering(ident);
        if (top) {
          add("V4.2", where, "a top-level closure's free is empty; it holds " + show(ident));
        } else if (Value.has(ident, "unit")) {
          add("V4.2", where, "free holds only local identities; " + show(ident) + " is not local");
        } else if (!scope.containsKey(rendering)) {
          add("V4.2", where, "free variable " + show(ident) + " is not in scope where the closure is defined");
        }
        if (seen.containsKey(rendering)) {
          add("V4.2", where, "free holds " + show(ident) + " twice (also at " + seen.get(rendering) + ")");
        } else {
          seen.put(rendering, where);
        }
      }
      if (Value.has(rhs, "type_reps")) {
        reps(Value.field(rhs, "type_reps"), path + "/type_reps");
      }
      List<Value> closureArgs = Value.items(rhs, "args");
      for (int k = 0; k < closureArgs.size(); k++) {
        reps(
            Value.field((Value.Obj) closureArgs.get(k), "reps"),
            path + "/args/" + k + "/reps");
      }
      enter(closureArgs);
      expr((Value.Obj) Value.field(rhs, "body"), path + "/body");
      leave(closureArgs);
    } finally {
      depth.leave();
    }
  }

  private void useConstructor(Value ident, String path) {
    usedConstructors.putIfAbsent(Canonical.rendering(ident), new IdentAt(ident, path));
  }

  private void expr(Value node, String path) {
    depth.enter(path);
    try {
      Value.Obj expr = (Value.Obj) node;
      String e = Value.text(expr, "e");
      switch (e) {
        case "app" -> {
          use(Value.field(expr, "fun"), path + "/fun");
          args(Value.arrayOf(Value.field(expr, "args")), path + "/args");
        }
        case "lit" -> lit((Value.Obj) Value.field(expr, "lit"), path + "/lit");
        case "con" -> {
          useConstructor(Value.field(expr, "con"), path + "/con");
          args(Value.arrayOf(Value.field(expr, "args")), path + "/args");
          List<Value> argReps = Value.items(expr, "arg_reps");
          if (!argReps.isEmpty()) {
            add(
                "V6.2",
                path + "/arg_reps",
                "arg_reps is always empty; it has " + argReps.size() + " elements");
          }
          for (int k = 0; k < argReps.size(); k++) {
            reps(argReps.get(k), path + "/arg_reps/" + k);
          }
        }
        case "op" -> {
          Value.Obj op = (Value.Obj) Value.field(expr, "op");
          String kind = Value.text(op, "k");
          if ("primcall".equals(kind)) {
            feature("prim-call", path + "/op");
          } else if ("foreign".equals(kind)) {
            feature("ffi", path + "/op");
          }
          args(Value.arrayOf(Value.field(expr, "args")), path + "/args");
          reps(Value.field(expr, "result_reps"), path + "/result_reps");
          opResultTycon(expr, path);
        }
        case "case" -> caseExpr(expr, path);
        case "let", "let-no-escape" -> letExpr(expr, path);
        case "tick" -> {
          feature("ticks", path);
          expr((Value.Obj) Value.field(expr, "body"), path + "/body");
        }
        default -> throw new IllegalStateException("structurally impossible expression " + e);
      }
    } finally {
      depth.leave();
    }
  }

  // V6.6 (Revision 2): the closed primop list whose sites carry result_tycon.
  private static final Set<String> RESULT_TYCON_PRIMOPS = Set.of("tagToEnum#");

  private void opResultTycon(Value.Obj expr, String path) {
    Value.Obj op = (Value.Obj) Value.field(expr, "op");
    boolean isTagToEnum =
        "primop".equals(Value.text(op, "k")) && RESULT_TYCON_PRIMOPS.contains(Value.text(op, "name"));
    if (!Value.has(expr, "result_tycon")) {
      if (isTagToEnum) {
        add(
            "V6.6",
            path,
            "a tagToEnum# op expression carries result_tycon; a missing field is never defaulted");
      }
      return;
    }
    Value ident = Value.field(expr, "result_tycon");
    String where = path + "/result_tycon";
    usedTycons.putIfAbsent(Canonical.rendering(ident), new IdentAt(ident, where));
    resultTycons.putIfAbsent(Canonical.rendering(ident), new IdentAt(ident, where));
    if (!isTagToEnum) {
      add("V6.6", where, "result_tycon is present exactly on tagToEnum# op expressions");
      return;
    }
    List<Value> opArgs = Value.items(expr, "args");
    if (opArgs.size() != 1) {
      add(
          "V6.6",
          path + "/args",
          "a tagToEnum# op expression has exactly one argument, not " + opArgs.size());
    }
    List<Value> resultReps = Value.items(expr, "result_reps");
    if (!(resultReps.size() == 1
        && resultReps.get(0) instanceof Value.Str s
        && "lifted".equals(s.text()))) {
      add(
          "V6.6",
          path + "/result_reps",
          "a tagToEnum# op expression returns [\"lifted\"], not " + Canonical.pyReprValue(Value.field(expr, "result_reps")));
    }
    Value entry = tyconTable.get(Canonical.rendering(ident));
    if (entry == null) {
      return; // Refused under V9.2 as a used tycon without an entry.
    }
    List<Value> listed = Value.items(entry, "constructors");
    if (listed.isEmpty()) {
      add(
          "V6.6",
          where,
          "type constructor " + show(ident) + " lists no constructors; an enumeration has n >= 1");
      return;
    }
    for (Value con : listed) {
      Value found = constructorTable.get(Canonical.rendering(Value.field((Value.Obj) con, "id")));
      if (found == null) {
        continue; // Refused under V9.1: every constructor of a named tycon has an entry.
      }
      Value.Obj foundEntry = (Value.Obj) found;
      int arity = ((Value.Num) Value.field(foundEntry, "rep_arity")).number();
      // D-118: an unboxed constructor entry that omits field_reps triggers V6.6
      // just like the Python oracle (jstg2/validate.py:847).
      if (arity != 0
          || !Value.has(foundEntry, "field_reps")
          || !Value.items(foundEntry, "field_reps").isEmpty()) {
        add(
            "V6.6",
            where,
            "type constructor "
                + show(ident)
                + " is not an enumeration: constructor "
                + show(Value.field((Value.Obj) con, "id"))
                + " takes fields");
      }
    }
  }

  private void caseExpr(Value.Obj expr, String path) {
    expr((Value.Obj) Value.field(expr, "scrut"), path + "/scrut");
    Value.Obj binder = (Value.Obj) Value.field(expr, "binder");
    reps(Value.field(binder, "reps"), path + "/binder/reps");
    Value.Obj altType = (Value.Obj) Value.field(expr, "alt_type");
    List<Value> alts = Value.items(expr, "alts");
    if (alts.isEmpty()) {
      emptyAlts(expr, path);
    }
    Set<String> tyconConstructors = null;
    if ("alg".equals(Value.text(altType, "t"))) {
      Value tycon = Value.field(altType, "tycon");
      String key = Canonical.rendering(tycon);
      usedTycons.putIfAbsent(key, new IdentAt(tycon, path + "/alt_type/tycon"));
      if (tyconTable.containsKey(key)) {
        tyconConstructors = tyconMembers.getOrDefault(key, Set.of());
      }
    } else if ("prim".equals(Value.text(altType, "t"))) {
      rep(Value.text(altType, "rep"), path + "/alt_type/rep");
    }
    ArrayList<Integer> defaults = new ArrayList<>();
    for (int k = 0; k < alts.size(); k++) {
      Value.Obj alt = (Value.Obj) alts.get(k);
      if ("default".equals(Value.text((Value.Obj) Value.field(alt, "con"), "c"))) {
        defaults.add(k);
      }
    }
    for (int d = 1; d < defaults.size(); d++) {
      add("V6.4", path + "/alts/" + defaults.get(d) + "/con", "at most one alternative is default");
    }
    if (!defaults.isEmpty() && defaults.get(0) != 0) {
      add("V6.4", path + "/alts/" + defaults.get(0) + "/con", "the default alternative is the first");
    }
    enter(List.of(binder));
    for (int k = 0; k < alts.size(); k++) {
      Value.Obj alt = (Value.Obj) alts.get(k);
      String here = path + "/alts/" + k;
      Value.Obj con = (Value.Obj) Value.field(alt, "con");
      String c = Value.text(con, "c");
      if (!"data".equals(c) && !Value.items(alt, "binders").isEmpty()) {
        add("V6.4", here + "/binders", "only a data alternative has binders; this one is " + c);
      }
      if ("data".equals(c)) {
        useConstructor(Value.field(con, "con"), here + "/con/con");
        if ("prim".equals(Value.text(altType, "t"))) {
          add("V6.4", here + "/con", "under prim, alternatives are default or lit");
        }
        if (tyconConstructors != null
            && !tyconConstructors.contains(Canonical.rendering(Value.field(con, "con")))) {
          add(
              "V6.4",
              here + "/con/con",
              "constructor "
                  + show(Value.field(con, "con"))
                  + " is not a constructor of "
                  + show(Value.field(altType, "tycon")));
        }
      } else if ("lit".equals(c)) {
        lit((Value.Obj) Value.field(con, "lit"), here + "/con/lit");
      }
      List<Value> altBinders = Value.items(alt, "binders");
      for (int b = 0; b < altBinders.size(); b++) {
        reps(Value.field((Value.Obj) altBinders.get(b), "reps"), here + "/binders/" + b + "/reps");
      }
      enter(altBinders);
      expr((Value.Obj) Value.field(alt, "rhs"), here + "/rhs");
      leave(altBinders);
    }
    leave(List.of(binder));
  }

  // V6.4' (Revision 3): the empty-alts shape. Every finding reports rule id
  // exactly V6.4. Binder-vs-callee rep equality and saturation are Admission
  // V6.4'b, not validator rules: the validator accepts a well-formed claim it
  // cannot disprove, and the compiler re-checks it per binding.
  private void emptyAlts(Value.Obj expr, String path) {
    Value version = Value.field(doc, "version");
    if (version instanceof Value.Str s
        && ("2.0-draft".equals(s.text()) || "2.1-draft".equals(s.text()))) {
      add(
          "V6.4",
          path + "/alts",
          "alts is empty on version " + s.text() + "; the empty-alts shape needs 2.2-draft");
    }
    Value.Obj scrut = (Value.Obj) Value.field(expr, "scrut");
    if (!"app".equals(Value.text(scrut, "e"))) {
      add("V6.4", path + "/scrut", "the scrutinee of a case with no alternatives is an application");
      return;
    }
    Value fun = Value.field(scrut, "fun");
    if (!Value.has(fun, "unit")) {
      add(
          "V6.4",
          path + "/scrut/fun",
          "the callee of a case with no alternatives must not be a local identity");
      return;
    }
    List<Value> binderReps = Value.items((Value.Obj) Value.field(expr, "binder"), "reps");
    boolean boxed = false;
    for (Value rep : binderReps) {
      if (rep instanceof Value.Str s && "boxed".equals(s.text())) {
        boxed = true;
      }
    }
    if (binderReps.isEmpty() || boxed) {
      add(
          "V6.4",
          path + "/binder/reps",
          "the binder of a case with no alternatives has a non-empty, boxed-free rep list");
    } else {
      emptyAltsAltType((Value.Obj) Value.field(expr, "alt_type"), binderReps, path + "/alt_type");
    }
    emptyAltsCallee((Value.Obj) fun, path + "/scrut/fun");
  }

  /** V6.4'a alt_type check: the length rule, mechanically. */
  private void emptyAltsAltType(Value.Obj altType, List<Value> binderReps, String path) {
    int lanes = binderReps.size();
    String got = Value.text(altType, "t");
    if (lanes >= 2) {
      Value arity = Value.field(altType, "arity");
      if (!"multi".equals(got)
          || !(arity instanceof Value.Num n)
          || n.number() != lanes) {
        add("V6.4", path, "a " + lanes + "-lane empty case has alt_type multi with arity " + lanes);
      }
    } else if (binderReps.get(0) instanceof Value.Str s && "lifted".equals(s.text())) {
      if (!"poly".equals(got)) {
        add("V6.4", path, "a 1-lane empty case has alt_type poly");
      }
    } else {
      String rep = binderReps.get(0) instanceof Value.Str s ? s.text() : null;
      Value altRep = Value.field(altType, "rep");
      String gotRep = altRep instanceof Value.Str s ? s.text() : null;
      if (!"prim".equals(got) || !rep.equals(gotRep)) {
        add("V6.4", path, "a 1-lane empty case has alt_type prim with rep " + rep);
      }
    }
  }

  /** V6.4'd (ii)/(iii): the callee carries dead_end in this document. */
  private void emptyAltsCallee(Value.Obj fun, String path) {
    String key = Canonical.rendering(fun);
    if (topKinds.containsKey(key)) {
      Value callee = topClosures.get(key);
      if (!(callee instanceof Value.Obj c) || !Value.has(c, "dead_end")) {
        add(
            "V6.4",
            path,
            "the callee " + show(fun) + " of a case with no alternatives carries no dead_end claim in this document's bindings");
      }
    } else if (externalEntries.containsKey(key)) {
      Value entry = externalEntries.get(key);
      if (!Value.has(entry, "dead_end")) {
        add(
            "V6.4",
            path,
            "the callee " + show(fun) + " of a case with no alternatives carries no dead_end claim in this document's externals");
      }
    }
    // Else V4.1 owns the unresolvable fun (use() already reported it).
  }

  /**
   * W17-1 (V-opt, Revision 4): normalized 2.3-draft optimization facts on
   * one binds[] entry. The keys are 2.3-only; every present value is
   * validated strictly ({@code tag_sig}/{@code cpr} enums, {@code one_shot}
   * booleans, {@code strictness} tokens, and both arrays matching the
   * closure argument count on closure RHS only).
   */
  private void optFacts(Value.Obj bind, String path) {
    boolean hasOpt =
        Value.has(bind, "tag_sig")
            || Value.has(bind, "one_shot")
            || Value.has(bind, "strictness")
            || Value.has(bind, "cpr");
    if (!hasOpt) {
      return;
    }
    Value version = Value.field(doc, "version");
    String v = version instanceof Value.Str s ? s.text() : "";
    if (!"2.3-draft".equals(v)) {
      add(
          "V-opt",
          path,
          "optimization facts (tag_sig/one_shot/strictness/cpr) are present on version "
              + v
              + "; the keys need 2.3-draft");
    }
    Value.Obj rhs = (Value.Obj) Value.field(bind, "rhs");
    boolean closure = "closure".equals(Value.text(rhs, "kind"));
    int args = closure ? Value.items(rhs, "args").size() : -1;
    if (Value.has(bind, "tag_sig")) {
      Value t = Value.field(bind, "tag_sig");
      if (!(t instanceof Value.Str s && TAG_SIGS.contains(s.text()))) {
        add("V-opt", path + "/tag_sig", "tag_sig is one of " + TAG_SIGS);
      }
    }
    if (Value.has(bind, "cpr")) {
      Value t = Value.field(bind, "cpr");
      if (!(t instanceof Value.Str s && ("none".equals(s.text()) || "flat_con".equals(s.text())))) {
        add("V-opt", path + "/cpr", "cpr is none or flat_con");
      }
    }
    if (Value.has(bind, "one_shot")) {
      if (!closure) {
        add("V-opt", path + "/one_shot", "one_shot is carried only by a closure RHS");
      } else {
        List<Value> flags = Value.items(bind, "one_shot");
        boolean bools = true;
        for (Value f : flags) {
          if (!(f instanceof Value.Bool)) {
            bools = false;
            break;
          }
        }
        if (!bools) {
          add("V-opt", path + "/one_shot", "one_shot holds only booleans");
        }
        if (flags.size() != args) {
          add(
              "V-opt",
              path + "/one_shot",
              "one_shot has length " + flags.size() + " but the closure has " + args + " arguments");
        }
      }
    }
    if (Value.has(bind, "strictness")) {
      if (!closure) {
        add("V-opt", path + "/strictness", "strictness is carried only by a closure RHS");
      } else {
        List<Value> toks = Value.items(bind, "strictness");
        boolean known = true;
        for (Value t : toks) {
          if (!(t instanceof Value.Str s
              && ("S".equals(s.text()) || "L".equals(s.text()) || "A".equals(s.text())))) {
            known = false;
            break;
          }
        }
        if (!known) {
          add("V-opt", path + "/strictness", "strictness holds only S, L or A");
        }
        if (toks.size() != args) {
          add(
              "V-opt",
              path + "/strictness",
              "strictness has length " + toks.size() + " but the closure has " + args + " arguments");
        }
      }
    }
  }

  private static final java.util.Set<String> TAG_SIGS =
      java.util.Set.of(
          "unknown",
          "whnf",
          "con_tag_1",
          "con_tag_2",
          "con_tag_3",
          "con_tag_4",
          "con_tag_5",
          "con_tag_6",
          "con_tag_7",
          "con_tag_8");

  private void letExpr(Value.Obj expr, String path) {
    List<Value> binds = Value.items(expr, "binds");
    String e = Value.text(expr, "e");
    if (!isTrue(Value.field(expr, "rec")) && binds.size() != 1) {
      add(
          "V6.5",
          path + "/binds",
          "a non-recursive " + e + " has exactly one element in binds, not " + binds.size());
    }
    ArrayList<Value> binders = new ArrayList<>();
    for (Value bind : binds) {
      binders.add(Value.field((Value.Obj) bind, "binder"));
    }
    for (int k = 0; k < binders.size(); k++) {
      reps(Value.field((Value.Obj) binders.get(k), "reps"), path + "/binds/" + k + "/binder/reps");
    }
    boolean rec = isTrue(Value.field(expr, "rec"));
    if (rec) {
      enter(binders);
    }
    for (int k = 0; k < binds.size(); k++) {
      rhs(Value.field((Value.Obj) binds.get(k), "rhs"), path + "/binds/" + k + "/rhs", false);
      optFacts((Value.Obj) binds.get(k), path + "/binds/" + k);
    }
    if (!rec) {
      enter(binders);
    }
    expr((Value.Obj) Value.field(expr, "body"), path + "/body");
    leave(binders);
  }

  // -- section 9 and V4.3 -----------------------------------------------

  private Map<String, Integer> sortedIds(List<Value> entries, String path, String rule, String what) {
    Map<String, Integer> seen = new java.util.HashMap<>();
    String previous = null;
    for (int k = 0; k < entries.size(); k++) {
      Value.Obj entry = (Value.Obj) entries.get(k);
      Value id = Value.field(entry, "id");
      String rendering = Canonical.rendering(id);
      if (seen.containsKey(rendering)) {
        add(
            rule,
            path + "/" + k + "/id",
            what + " " + show(id) + " occurs twice (also at " + path + "/" + seen.get(rendering) + ")");
      } else {
        seen.put(rendering, k);
        if (previous != null && Canonical.compareKeys(rendering, previous) < 0) {
          add(rule, path + "/" + k + "/id", what + " entries are not sorted by the canonical rendering of id");
        }
      }
      previous = rendering;
    }
    return seen;
  }

  private void tables() {
    List<Value> constructors = Value.items(doc, "constructors");
    Map<String, Integer> table = sortedIds(constructors, "#/constructors", "V9.1", "constructor");
    for (var use : usedConstructors.entrySet()) {
      if (!table.containsKey(use.getKey())) {
        add(
            "V9.1",
            use.getValue().path(),
            "constructor " + show(use.getValue().ident()) + " is used but has no entry in constructors");
      }
    }
    // V6.6/V9.1 (Revision 2): every constructor listed by a tycon named by
    // result_tycon has an entry; the tycons-listing exemption does not cover them.
    for (var use : resultTycons.entrySet()) {
      Value entry = tyconTable.get(use.getKey());
      if (entry == null) {
        continue; // V9.2 owns the missing tycon entry.
      }
      for (Value con : Value.items(entry, "constructors")) {
        String conKey = Canonical.rendering(Value.field((Value.Obj) con, "id"));
        if (!table.containsKey(conKey)) {
          add(
              "V9.1",
              use.getValue().path(),
              "constructor "
                  + show(Value.field((Value.Obj) con, "id"))
                  + " of "
                  + show(use.getValue().ident())
                  + " is named by result_tycon but has no entry in constructors");
        }
      }
    }
    sortedIds(Value.items(doc, "tycons"), "#/tycons", "V9.2", "type constructor");
    List<Value> tycons = Value.items(doc, "tycons");
    for (int k = 0; k < tycons.size(); k++) {
      List<Value> listed = Value.items((Value.Obj) tycons.get(k), "constructors");
      for (int m = 0; m < listed.size(); m++) {
        int tag = ((Value.Num) Value.field((Value.Obj) listed.get(m), "tag")).number();
        if (tag != m + 1) {
          add(
              "V9.2",
              "#/tycons/" + k + "/constructors/" + m + "/tag",
              "tag " + tag + " where the tags run 1..n in order (" + (m + 1) + ")");
        }
      }
    }
    LinkedHashMap<String, IdentAt> usedTyconsAndTables = new LinkedHashMap<>(usedTycons);
    for (int k = 0; k < constructors.size(); k++) {
      Value.Obj entry = (Value.Obj) constructors.get(k);
      usedTyconsAndTables.putIfAbsent(
          Canonical.rendering(Value.field(entry, "tycon")),
          new IdentAt(Value.field(entry, "tycon"), "#/constructors/" + k + "/tycon"));
      if (Value.has(entry, "field_reps")) {
        reps(Value.field(entry, "field_reps"), "#/constructors/" + k + "/field_reps");
      }
    }
    for (var use : usedTyconsAndTables.entrySet()) {
      if (!tyconTable.containsKey(use.getKey())) {
        add(
            "V9.2",
            use.getValue().path(),
            "type constructor " + show(use.getValue().ident()) + " is used but has no entry in tycons");
      }
    }
    for (int k = 0; k < constructors.size(); k++) {
      Value.Obj entry = (Value.Obj) constructors.get(k);
      String tyconKey = Canonical.rendering(Value.field(entry, "tycon"));
      if (!tyconTable.containsKey(tyconKey)) {
        continue;
      }
      String want = Canonical.rendering(Value.field(entry, "id"));
      Map<String, Set<Integer>> tags = tyconConTags.getOrDefault(tyconKey, Map.of());
      if (!tags.containsKey(want)) {
        add(
            "V9.3",
            "#/constructors/" + k + "/tycon",
            show(Value.field(entry, "tycon"))
                + " does not list constructor "
                + show(Value.field(entry, "id")));
      } else {
        int tag = ((Value.Num) Value.field(entry, "tag")).number();
        // Any-match: a duplicate listing agrees when ANY listed tag matches.
        if (!tags.get(want).contains(tag)) {
          int listedTag =
              tyconConFirstTag.getOrDefault(tyconKey, Map.of()).getOrDefault(want, tag);
          add(
              "V9.3",
              "#/constructors/" + k + "/tag",
              "constructor "
                  + show(Value.field(entry, "id"))
                  + " has tag "
                  + tag
                  + "; "
                  + show(Value.field(entry, "tycon"))
                  + " lists it with tag "
                  + listedTag);
        }
      }
    }
  }

  private void externals() {
    List<Value> entries = Value.items(doc, "externals");
    sortedIds(entries, "#/externals", "V4.3", "external");
    for (int k = 0; k < entries.size(); k++) {
      Value.Obj entry = (Value.Obj) entries.get(k);
      Value.Obj ident = (Value.Obj) Value.field(entry, "id");
      if (Value.has(entry, "reps")) {
        reps(Value.field(entry, "reps"), "#/externals/" + k + "/reps");
      }
      if (Value.has(entry, "dead_end")) {
        Value version = Value.field(doc, "version");
        if (version instanceof Value.Str s
            && ("2.0-draft".equals(s.text()) || "2.1-draft".equals(s.text()))) {
          add(
              "V6.4",
              "#/externals/" + k + "/dead_end",
              "dead_end is present on version " + s.text() + "; the key needs 2.2-draft");
        }
        if (!"function".equals(Value.text(entry, "lf"))) {
          add(
              "V6.4",
              "#/externals/" + k + "/dead_end",
              "dead_end on an externals entry needs lf function");
        }
      }
      if (homeUnit.equals(Value.text(ident, "unit")) && homeName.equals(Value.text(ident, "module"))) {
        add("V4.3", "#/externals/" + k + "/id", "external " + show(ident) + " is in this document's module");
      } else if (!resolved.contains(Canonical.rendering(ident))) {
        add("V4.3", "#/externals/" + k + "/id", "external " + show(ident) + " is not used by this document");
      }
    }
  }
}
