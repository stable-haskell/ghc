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
 *
 * <p>See Note [B3 Validator Perf]: every traversal below runs on the valid
 * path, so hot path strings use {@code String.concat} (never {@code +},
 * which would emit an {@code invokedynamic} string-concat in the hot
 * method), hot accumulators are pre-sized, repeated scans are single-pass
 * map lookups ({@code exactFeatures} probes a hash set, the section-9
 * tables reuse the constructor-time indexes), and every refusal
 * {@code Finding} is built in a {@code cold*} helper called only on the
 * refusal branch. The helpers keep {@code +} for readability; they are cold
 * and excluded from the inline-budget audit by name. The one shared
 * renderer ({@link #show}) uses {@code concat} so the name-based audit
 * stays airtight.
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
    indexTop();
    indexExternals();
    indexTycons();
    indexTyconMembers();
  }

  // See Note [B3 Validator Perf]: single-pass O(N) index builders, kept out
  // of the constructor so each stays small enough to inline.
  private void indexTop() {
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
  }

  private void indexExternals() {
    for (Value entry : Value.items(doc, "externals")) {
      externalEntries.putIfAbsent(
          Canonical.rendering(Value.field(entry, "id")), entry);
    }
    externalIds.addAll(externalEntries.keySet());
  }

  private void indexTycons() {
    for (Value entry : Value.items(doc, "tycons")) {
      tyconTable.putIfAbsent(Canonical.rendering(Value.field(entry, "id")), entry);
    }
    for (Value entry : Value.items(doc, "constructors")) {
      constructorTable.putIfAbsent(Canonical.rendering(Value.field(entry, "id")), entry);
    }
  }

  private void indexTyconMembers() {
    for (Map.Entry<String, Value> e : tyconTable.entrySet()) {
      LinkedHashMap<String, LinkedHashSet<Integer>> tags = new LinkedHashMap<>();
      LinkedHashMap<String, Integer> first = new LinkedHashMap<>();
      for (Value con : Value.items((Value.Obj) e.getValue(), "constructors")) {
        String ck = Canonical.rendering(Value.field((Value.Obj) con, "id"));
        int tag = ((Value.Num) Value.field((Value.Obj) con, "tag")).number();
        tags.computeIfAbsent(ck, k -> new LinkedHashSet<>()).add(tag);
        first.putIfAbsent(ck, tag);
      }
      LinkedHashMap<String, Set<Integer>> frozen = new LinkedHashMap<>(tags.size());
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

  /**
   * A short human-readable form of an identity, for messages.
   *
   * <p>See Note [B3 Validator Perf]: shared by every {@code cold*} refusal
   * builder, so it uses {@code String.concat} (never {@code +}) to keep the
   * name-based concat audit airtight. {@code String.valueOf} guards the
   * possibly-absent texts, preserving the exact {@code +} rendering
   * ({@code null} becomes {@code "null"}) without a concat NPE.
   */
  static String show(Value ident) {
    if (!(ident instanceof Value.Obj o)) {
      return Canonical.pyReprValue(ident);
    }
    String text = String.valueOf(Value.text(o, "name"));
    if (Value.has(o, "module")) {
      text =
          String.valueOf(Value.text(o, "unit"))
              .concat(":")
              .concat(String.valueOf(Value.text(o, "module")))
              .concat(".")
              .concat(text);
    }
    if (Value.has(o, "ord")) {
      text = text.concat("#").concat(Integer.toString(((Value.Num) Value.field(o, "ord")).number()));
    }
    // Mirrors: ns not in ("v", None) or "parent" in ident. A missing ns
    // renders as None, as in Python's f-string.
    String ns = Value.text(o, "ns");
    boolean qualified = (ns != null && !"v".equals(ns)) || Value.has(o, "parent");
    if (qualified) {
      text = text.concat(" (ns ").concat(ns == null ? "None" : ns);
      if (Value.has(o, "parent")) {
        text = text.concat(", parent ").concat(String.valueOf(Value.text(o, "parent")));
      }
      text = text.concat(")");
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

  // See Note [B3 Validator Perf].
  private void coldRecArity(String path, int size) {
    add(
        "V5.1",
        path,
        "a non-recursive group has exactly one BIND, not " + size);
  }

  void run() {
    Header.header(doc, findings);
    topBinders();
    List<Value> bindings = Value.items(doc, "bindings");
    for (int i = 0; i < bindings.size(); i++) {
      Value.Obj item = (Value.Obj) bindings.get(i);
      String itemPath = "#/bindings/".concat(Integer.toString(i));
      if ("string".equals(Value.text(item, "kind"))) {
        reps(
            Value.field((Value.Obj) Value.field(item, "binder"), "reps"),
            itemPath.concat("/binder/reps"));
        continue;
      }
      List<Value> binds = Value.items(item, "binds");
      if (!isTrue(Value.field(item, "rec")) && binds.size() != 1) {
        coldRecArity(itemPath.concat("/binds"), binds.size());
      }
      for (int j = 0; j < binds.size(); j++) {
        Value.Obj bind = (Value.Obj) binds.get(j);
        String path = itemPath.concat("/binds/").concat(Integer.toString(j));
        reps(
            Value.field((Value.Obj) Value.field(bind, "binder"), "reps"),
            path.concat("/binder/reps"));
        localOrdinals(Value.field(bind, "rhs"), path.concat("/rhs"));
        rhs(Value.field(bind, "rhs"), path.concat("/rhs"), true);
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

  // See Note [B3 Validator Perf].
  private void coldMissingFeature(String path, String name) {
    add(
        "V2.5",
        path,
        "this construct needs feature "
            + Canonical.pyRepr(name)
            + ", which requires does not list");
  }

  private void coldUnusedFeature(String path, String name) {
    add(
        "V2.5",
        path,
        "feature " + Canonical.pyRepr(name) + " is listed, but no construct in the document needs it");
  }

  private void exactFeatures() {
    List<Value> declared = Value.items(doc, "requires");
    // See Note [B3 Validator Perf]: single-pass O(N) set build replaces the
    // per-feature linear scan; the ordered walk stays a TreeMap so refusal
    // order is unchanged.
    java.util.HashSet<String> have = java.util.HashSet.newHashSet(declared.size());
    for (Value item : declared) {
      if (item instanceof Value.Str s) {
        have.add(s.text());
      }
    }
    TreeMap<String, String> ordered = new TreeMap<>(Canonical::compareKeys);
    ordered.putAll(features);
    for (var entry : ordered.entrySet()) {
      if (!have.contains(entry.getKey())) {
        coldMissingFeature(entry.getValue(), entry.getKey());
      }
    }
    for (int k = 0; k < declared.size(); k++) {
      String name = ((Value.Str) declared.get(k)).text();
      if (!features.containsKey(name)) {
        coldUnusedFeature("#/requires/".concat(Integer.toString(k)), name);
      }
    }
  }

  // -- section 3 --------------------------------------------------------

  /** Ordinal scope key: the (ns, parent, name) triple, as Python's tuple key. */
  private record OrdKey(String ns, String parent, String name) {}

  // See Note [B3 Validator Perf].
  private void coldForeignBinder(String path, Value ident) {
    add(
        "V3.2",
        path,
        "top-level binder " + show(ident) + " is not in this document's module " + homeUnit + ":" + homeName);
  }

  private void coldDupBinder(String path, Value ident, String first) {
    add("V3.2", path, "top-level binder " + show(ident) + " equals the binder at " + first);
  }

  private void coldTopOrdinal(String path, Value ident, int ord, int expected) {
    add(
        "V3.3",
        path,
        "internal top-level binder " + show(ident) + " has ordinal " + ord + "; document order gives " + expected);
  }

  private void topBinders() {
    List<Value> bindings = Value.items(doc, "bindings");
    // See Note [B3 Validator Perf]: pre-sized to the binding count (every
    // binding contributes at least one binder).
    ArrayList<Value> binders = new ArrayList<>(bindings.size());
    ArrayList<String> paths = new ArrayList<>(bindings.size());
    for (int i = 0; i < bindings.size(); i++) {
      Value.Obj item = (Value.Obj) bindings.get(i);
      String itemPath = "#/bindings/".concat(Integer.toString(i));
      if ("string".equals(Value.text(item, "kind"))) {
        binders.add(Value.field((Value.Obj) Value.field(item, "binder"), "id"));
        paths.add(itemPath.concat("/binder/id"));
      } else {
        List<Value> binds = Value.items(item, "binds");
        for (int j = 0; j < binds.size(); j++) {
          Value.Obj bind = (Value.Obj) binds.get(j);
          binders.add(Value.field((Value.Obj) Value.field(bind, "binder"), "id"));
          paths.add(itemPath.concat("/binds/").concat(Integer.toString(j)).concat("/binder/id"));
        }
      }
    }
    checkTopBinders(binders, paths);
  }

  /** Ordinal and home-module checks over the collected top binders. */
  private void checkTopBinders(ArrayList<Value> binders, ArrayList<String> paths) {
    Map<OrdKey, Integer> nextOrdinal = new java.util.HashMap<>();
    for (int k = 0; k < binders.size(); k++) {
      Value.Obj ident = (Value.Obj) binders.get(k);
      String path = paths.get(k);
      String rendering = Canonical.rendering(ident);
      if (!homeUnit.equals(Value.text(ident, "unit"))
          || !homeName.equals(Value.text(ident, "module"))) {
        if (!(isRootMain(ident) && "main".equals(homeUnit))) {
          coldForeignBinder(path, ident);
        }
      }
      if (top.containsKey(rendering)) {
        coldDupBinder(path, ident, top.get(rendering));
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
          coldTopOrdinal(path.concat("/ord"), ident, ord, expected);
        }
      }
    }
  }

  private record BinderAt(Value binder, String path) {}

  // See Note [B3 Validator Perf].
  private void coldLocalDup(String path, Value ident, String first) {
    add(
        "V3.4",
        path,
        "local identity " + show(ident) + " is bound again; first bound at " + first);
  }

  private void coldLocalOrdinal(String path, Value ident, int ord, int expected) {
    add(
        "V3.4",
        path,
        "local binder " + show(ident) + " has ordinal " + ord + "; pre-order gives " + expected);
  }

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
        coldLocalDup(entry.path().concat("/id"), ident, bound.get(rendering));
      } else {
        bound.put(rendering, entry.path());
      }
      int ord = ((Value.Num) Value.field(ident, "ord")).number();
      if (ord != expected) {
        coldLocalOrdinal(entry.path().concat("/id/ord"), ident, ord, expected);
      }
    }
  }

  /** Appends (binder, path) for a right-hand side, in the pre-order of section 4. */
  private static void collectLocalBinders(Value.Obj rhs, String path, List<BinderAt> out) {
    if ("closure".equals(Value.text(rhs, "kind"))) {
      List<Value> args = Value.items(rhs, "args");
      for (int k = 0; k < args.size(); k++) {
        out.add(new BinderAt(args.get(k), path.concat("/args/").concat(Integer.toString(k))));
      }
      collectExprBinders((Value.Obj) Value.field(rhs, "body"), path.concat("/body"), out);
    }
  }

  private static void collectExprBinders(Value.Obj expr, String path, List<BinderAt> out) {
    String e = Value.text(expr, "e");
    if ("case".equals(e)) {
      collectExprBinders((Value.Obj) Value.field(expr, "scrut"), path.concat("/scrut"), out);
      out.add(new BinderAt(Value.field(expr, "binder"), path.concat("/binder")));
      List<Value> alts = Value.items(expr, "alts");
      for (int a = 0; a < alts.size(); a++) {
        Value.Obj alt = (Value.Obj) alts.get(a);
        String altPath = path.concat("/alts/").concat(Integer.toString(a));
        List<Value> binders = Value.items(alt, "binders");
        for (int k = 0; k < binders.size(); k++) {
          out.add(new BinderAt(binders.get(k), altPath.concat("/binders/").concat(Integer.toString(k))));
        }
        collectExprBinders((Value.Obj) Value.field(alt, "rhs"), altPath.concat("/rhs"), out);
      }
    } else if ("let".equals(e) || "let-no-escape".equals(e)) {
      List<Value> binds = Value.items(expr, "binds");
      for (int k = 0; k < binds.size(); k++) {
        out.add(
            new BinderAt(
                Value.field((Value.Obj) binds.get(k), "binder"),
                path.concat("/binds/").concat(Integer.toString(k)).concat("/binder")));
      }
      for (int k = 0; k < binds.size(); k++) {
        collectLocalBinders(
            (Value.Obj) Value.field((Value.Obj) binds.get(k), "rhs"),
            path.concat("/binds/").concat(Integer.toString(k)).concat("/rhs"),
            out);
      }
      collectExprBinders((Value.Obj) Value.field(expr, "body"), path.concat("/body"), out);
    } else if ("tick".equals(e)) {
      collectExprBinders((Value.Obj) Value.field(expr, "body"), path.concat("/body"), out);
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

  // See Note [B3 Validator Perf].
  private void coldUnscoped(String path, Value ident) {
    add("V4.1", path, "local identity " + show(ident) + " is not in scope here");
  }

  private void coldListedHome(String path, Value ident) {
    add(
        "V4.1",
        path,
        show(ident) + " is listed in externals but is in this document's module and is not a top-level binder");
  }

  private void coldUnresolved(String path, Value ident) {
    add(
        "V4.1",
        path,
        show(ident) + " is neither a top-level binder of this document nor listed in externals");
  }

  private void use(Value ident, String path) {
    String rendering = Canonical.rendering(ident);
    if (!Value.has(ident, "unit")) {
      if (!scope.containsKey(rendering)) {
        coldUnscoped(path, ident);
      }
    } else if (top.containsKey(rendering)) {
      return;
    } else if (externalIds.contains(rendering)) {
      Value.Obj entry = (Value.Obj) ident;
      if (homeUnit.equals(Value.text(entry, "unit")) && homeName.equals(Value.text(entry, "module"))) {
        coldListedHome(path, ident);
      } else {
        resolved.add(rendering);
      }
    } else {
      coldUnresolved(path, ident);
    }
  }

  private void reps(Value node, String path) {
    List<Value> items = Value.arrayOf(node);
    for (int k = 0; k < items.size(); k++) {
      String text = items.get(k) instanceof Value.Str s ? s.text() : null;
      rep(text, path.concat("/").concat(Integer.toString(k)));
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
      String here = path.concat("/").concat(Integer.toString(k));
      if (Value.has(arg, "var")) {
        use(Value.field(arg, "var"), here.concat("/var"));
      } else {
        lit((Value.Obj) Value.field(arg, "lit"), here.concat("/lit"));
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

  // See Note [B3 Validator Perf]: O(1) table lookup replaces the per-literal
  // type switch. A null type still throws NullPointerException, exactly as
  // the switch on null did; an unknown type still yields null.
  private static final Map<String, BigInteger[]> RANGES = buildRanges();

  private static Map<String, BigInteger[]> buildRanges() {
    Map<String, BigInteger[]> out = new java.util.HashMap<>();
    BigInteger[] i64 = {I64_MIN, I64_MAX};
    out.put("int", i64);
    out.put("int64", i64);
    out.put("int8", new BigInteger[] {I8_MIN, I8_MAX});
    out.put("int16", new BigInteger[] {I16_MIN, I16_MAX});
    out.put("int32", new BigInteger[] {I32_MIN, I32_MAX});
    BigInteger[] u64 = {BigInteger.ZERO, U64_MAX};
    out.put("word", u64);
    out.put("word64", u64);
    out.put("word8", new BigInteger[] {BigInteger.ZERO, U8_MAX});
    out.put("word16", new BigInteger[] {BigInteger.ZERO, U16_MAX});
    out.put("word32", new BigInteger[] {BigInteger.ZERO, U32_MAX});
    return out;
  }

  private static BigInteger[] rangeOf(String type) {
    java.util.Objects.requireNonNull(type);
    return RANGES.get(type);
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

  // See Note [B3 Validator Perf].
  private void coldBadNumber(String path, String value, String type) {
    add("V7.2", path, "value " + value + " does not fit type " + type);
  }

  private void coldBadChar(String path, String value) {
    add("V7.2", path, "char value " + value + " is not a code point");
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
        coldBadNumber(path.concat("/value"), value, Value.text(lit, "type"));
      }
    } else if ("char".equals(kind)) {
      String value = Value.text(lit, "value");
      BigInteger parsed = null;
      if (value.length() <= 7) {
        parsed = parseInt(value);
      }
      if (value.length() > 7 || parsed == null || parsed.compareTo(MAX_CODE_POINT) > 0) {
        coldBadChar(path.concat("/value"), value);
      }
    } else if ("rubbish".equals(kind)) {
      feature("rubbish", path);
      reps(Value.field(lit, "reps"), path.concat("/reps"));
    } else if ("label".equals(kind)) {
      feature("ffi", path);
    }
  }

  private void ccs(Value.Obj rhs, String path) {
    if ("singleton".equals(Value.text(rhs, "ccs"))) {
      feature("profiling", path.concat("/ccs"));
    }
  }

  // See Note [B3 Validator Perf].
  private void coldDeadEndVersion(String path, String version) {
    add(
        "V6.4",
        path,
        "dead_end is present on version " + version + "; the key needs 2.2-draft");
  }

  private void coldDeadEndShape(String path) {
    add(
        "V6.4",
        path,
        "dead_end is carried only by a top-level reentrant closure with arguments");
  }

  private void coldFreeTop(String path, Value ident) {
    add("V4.2", path, "a top-level closure's free is empty; it holds " + show(ident));
  }

  private void coldFreeGlobal(String path, Value ident) {
    add("V4.2", path, "free holds only local identities; " + show(ident) + " is not local");
  }

  private void coldFreeUnscoped(String path, Value ident) {
    add("V4.2", path, "free variable " + show(ident) + " is not in scope where the closure is defined");
  }

  private void coldFreeDup(String path, Value ident, String first) {
    add("V4.2", path, "free holds " + show(ident) + " twice (also at " + first + ")");
  }

  /** The dead_end gate of section 6.4. */
  private void deadEnd(Value.Obj rhs, String path, boolean top) {
    if (!Value.has(rhs, "dead_end")) {
      return;
    }
    Value version = Value.field(doc, "version");
    if (version instanceof Value.Str s
        && ("2.0-draft".equals(s.text()) || "2.1-draft".equals(s.text()))) {
      coldDeadEndVersion(path.concat("/dead_end"), s.text());
    }
    List<Value> closureArgs = Value.items(rhs, "args");
    if (!(top && "reentrant".equals(Value.text(rhs, "update")) && !closureArgs.isEmpty())) {
      coldDeadEndShape(path.concat("/dead_end"));
    }
  }

  /** The free-variable scan of section 4.2. */
  private void freeVars(Value.Obj rhs, String path, boolean top) {
    // See Note [B3 Validator Perf]: pre-sized to the free list; the render
    // set below is a single pass with O(1) duplicate probes.
    List<Value> free = Value.items(rhs, "free");
    Map<String, String> seen = java.util.HashMap.newHashMap(free.size());
    for (int k = 0; k < free.size(); k++) {
      Value ident = free.get(k);
      String where = path.concat("/free/").concat(Integer.toString(k));
      use(ident, where);
      String rendering = Canonical.rendering(ident);
      if (top) {
        coldFreeTop(where, ident);
      } else if (Value.has(ident, "unit")) {
        coldFreeGlobal(where, ident);
      } else if (!scope.containsKey(rendering)) {
        coldFreeUnscoped(where, ident);
      }
      if (seen.containsKey(rendering)) {
        coldFreeDup(where, ident, seen.get(rendering));
      } else {
        seen.put(rendering, where);
      }
    }
  }

  private void rhs(Value node, String path, boolean top) {
    depth.enter(path);
    try {
      Value.Obj rhs = (Value.Obj) node;
      ccs(rhs, path);
      if ("con".equals(Value.text(rhs, "kind"))) {
        useConstructor(Value.field(rhs, "con"), path.concat("/con"));
        if (Value.has(rhs, "ticks")) {
          feature("ticks", path.concat("/ticks"));
        }
        args(Value.arrayOf(Value.field(rhs, "args")), path.concat("/args"));
        return;
      }
      deadEnd(rhs, path, top);
      freeVars(rhs, path, top);
      if (Value.has(rhs, "type_reps")) {
        reps(Value.field(rhs, "type_reps"), path.concat("/type_reps"));
      }
      List<Value> closureArgs = Value.items(rhs, "args");
      for (int k = 0; k < closureArgs.size(); k++) {
        reps(
            Value.field((Value.Obj) closureArgs.get(k), "reps"),
            path.concat("/args/").concat(Integer.toString(k)).concat("/reps"));
      }
      enter(closureArgs);
      expr((Value.Obj) Value.field(rhs, "body"), path.concat("/body"));
      leave(closureArgs);
    } finally {
      depth.leave();
    }
  }

  private void useConstructor(Value ident, String path) {
    usedConstructors.putIfAbsent(Canonical.rendering(ident), new IdentAt(ident, path));
  }

  // See Note [B3 Validator Perf].
  private void coldArgReps(String path, int size) {
    add(
        "V6.2",
        path,
        "arg_reps is always empty; it has " + size + " elements");
  }

  /** The per-expression arms, kept out of the dispatch for inline size. */
  private void exprApp(Value.Obj expr, String path) {
    use(Value.field(expr, "fun"), path.concat("/fun"));
    args(Value.arrayOf(Value.field(expr, "args")), path.concat("/args"));
  }

  private void exprCon(Value.Obj expr, String path) {
    useConstructor(Value.field(expr, "con"), path.concat("/con"));
    args(Value.arrayOf(Value.field(expr, "args")), path.concat("/args"));
    List<Value> argReps = Value.items(expr, "arg_reps");
    if (!argReps.isEmpty()) {
      coldArgReps(path.concat("/arg_reps"), argReps.size());
    }
    for (int k = 0; k < argReps.size(); k++) {
      reps(argReps.get(k), path.concat("/arg_reps/").concat(Integer.toString(k)));
    }
  }

  private void exprOp(Value.Obj expr, String path) {
    Value.Obj op = (Value.Obj) Value.field(expr, "op");
    String kind = Value.text(op, "k");
    if ("primcall".equals(kind)) {
      feature("prim-call", path.concat("/op"));
    } else if ("foreign".equals(kind)) {
      feature("ffi", path.concat("/op"));
    }
    args(Value.arrayOf(Value.field(expr, "args")), path.concat("/args"));
    reps(Value.field(expr, "result_reps"), path.concat("/result_reps"));
    opResultTycon(expr, path);
  }

  private void exprTick(Value.Obj expr, String path) {
    feature("ticks", path);
    expr((Value.Obj) Value.field(expr, "body"), path.concat("/body"));
  }

  private void expr(Value node, String path) {
    depth.enter(path);
    try {
      Value.Obj expr = (Value.Obj) node;
      String e = Value.text(expr, "e");
      switch (e) {
        case "app" -> exprApp(expr, path);
        case "lit" -> lit((Value.Obj) Value.field(expr, "lit"), path.concat("/lit"));
        case "con" -> exprCon(expr, path);
        case "op" -> exprOp(expr, path);
        case "case" -> caseExpr(expr, path);
        case "let", "let-no-escape" -> letExpr(expr, path);
        case "tick" -> exprTick(expr, path);
        default -> coldImpossible(e);
      }
    } finally {
      depth.leave();
    }
  }

  // See Note [B3 Validator Perf]: the impossible-expression throw lives out
  // of line; structure already proved the dispatch total.
  private static void coldImpossible(String e) {
    throw new IllegalStateException("structurally impossible expression ".concat(String.valueOf(e)));
  }

  // V6.6 (Revision 2): the closed primop list whose sites carry result_tycon.
  private static final Set<String> RESULT_TYCON_PRIMOPS = Set.of("tagToEnum#");

  // See Note [B3 Validator Perf].
  private void coldMissingTycon(String path) {
    add(
        "V6.6",
        path,
        "a tagToEnum# op expression carries result_tycon; a missing field is never defaulted");
  }

  private void coldStrayTycon(String path) {
    add("V6.6", path, "result_tycon is present exactly on tagToEnum# op expressions");
  }

  private void coldTagArity(String path, int size) {
    add(
        "V6.6",
        path,
        "a tagToEnum# op expression has exactly one argument, not " + size);
  }

  private void coldTagReps(String path, Value reps) {
    add(
        "V6.6",
        path,
        "a tagToEnum# op expression returns [\"lifted\"], not " + Canonical.pyReprValue(reps));
  }

  private void coldEmptyEnum(String path, Value ident) {
    add(
        "V6.6",
        path,
        "type constructor " + show(ident) + " lists no constructors; an enumeration has n >= 1");
  }

  private void coldNonEnum(String path, Value ident, Value con) {
    add(
        "V6.6",
        path,
        "type constructor "
            + show(ident)
            + " is not an enumeration: constructor "
            + show(con)
            + " takes fields");
  }

  private void opResultTycon(Value.Obj expr, String path) {
    Value.Obj op = (Value.Obj) Value.field(expr, "op");
    boolean isTagToEnum =
        "primop".equals(Value.text(op, "k")) && RESULT_TYCON_PRIMOPS.contains(Value.text(op, "name"));
    if (!Value.has(expr, "result_tycon")) {
      if (isTagToEnum) {
        coldMissingTycon(path);
      }
      return;
    }
    Value ident = Value.field(expr, "result_tycon");
    String where = path.concat("/result_tycon");
    usedTycons.putIfAbsent(Canonical.rendering(ident), new IdentAt(ident, where));
    resultTycons.putIfAbsent(Canonical.rendering(ident), new IdentAt(ident, where));
    if (!isTagToEnum) {
      coldStrayTycon(where);
      return;
    }
    checkTagToEnum(expr, path, where, ident);
  }

  /** The tagToEnum# enumeration checks of V6.6. */
  private void checkTagToEnum(Value.Obj expr, String path, String where, Value ident) {
    List<Value> opArgs = Value.items(expr, "args");
    if (opArgs.size() != 1) {
      coldTagArity(path.concat("/args"), opArgs.size());
    }
    List<Value> resultReps = Value.items(expr, "result_reps");
    if (!(resultReps.size() == 1
        && resultReps.get(0) instanceof Value.Str s
        && "lifted".equals(s.text()))) {
      coldTagReps(path.concat("/result_reps"), Value.field(expr, "result_reps"));
    }
    checkEnumMembers(where, ident);
  }

  private void checkEnumMembers(String where, Value ident) {
    Value entry = tyconTable.get(Canonical.rendering(ident));
    if (entry == null) {
      return; // Refused under V9.2 as a used tycon without an entry.
    }
    List<Value> listed = Value.items(entry, "constructors");
    if (listed.isEmpty()) {
      coldEmptyEnum(where, ident);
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
        coldNonEnum(where, ident, Value.field((Value.Obj) con, "id"));
      }
    }
  }

  // See Note [B3 Validator Perf].
  private void coldMultiDefault(String path) {
    add("V6.4", path, "at most one alternative is default");
  }

  private void coldDefaultFirst(String path) {
    add("V6.4", path, "the default alternative is the first");
  }

  private void coldAltBinders(String path, String c) {
    add("V6.4", path, "only a data alternative has binders; this one is " + c);
  }

  private void coldPrimData(String path) {
    add("V6.4", path, "under prim, alternatives are default or lit");
  }

  private void coldForeignCon(String path, Value con, Value tycon) {
    add(
        "V6.4",
        path,
        "constructor "
            + show(con)
            + " is not a constructor of "
            + show(tycon));
  }

  /** The default-alternative gates of V6.4. */
  private void caseDefaults(Value.Obj expr, String path, List<Value> alts) {
    // See Note [B3 Validator Perf]: pre-sized to the alternative count.
    ArrayList<Integer> defaults = new ArrayList<>(alts.size());
    for (int k = 0; k < alts.size(); k++) {
      Value.Obj alt = (Value.Obj) alts.get(k);
      if ("default".equals(Value.text((Value.Obj) Value.field(alt, "con"), "c"))) {
        defaults.add(k);
      }
    }
    for (int d = 1; d < defaults.size(); d++) {
      coldMultiDefault(path.concat("/alts/").concat(Integer.toString(defaults.get(d))).concat("/con"));
    }
    if (!defaults.isEmpty() && defaults.get(0) != 0) {
      coldDefaultFirst(path.concat("/alts/").concat(Integer.toString(defaults.get(0))).concat("/con"));
    }
  }

  /** One case alternative of V6.4. */
  private void caseAlt(
      Value.Obj expr, Value.Obj altType, Set<String> tyconConstructors, Value.Obj alt, String here) {
    Value.Obj con = (Value.Obj) Value.field(alt, "con");
    String c = Value.text(con, "c");
    if (!"data".equals(c) && !Value.items(alt, "binders").isEmpty()) {
      coldAltBinders(here.concat("/binders"), String.valueOf(c));
    }
    if ("data".equals(c)) {
      useConstructor(Value.field(con, "con"), here.concat("/con/con"));
      if ("prim".equals(Value.text(altType, "t"))) {
        coldPrimData(here.concat("/con"));
      }
      if (tyconConstructors != null
          && !tyconConstructors.contains(Canonical.rendering(Value.field(con, "con")))) {
        coldForeignCon(here.concat("/con/con"), Value.field(con, "con"), Value.field(altType, "tycon"));
      }
    } else if ("lit".equals(c)) {
      lit((Value.Obj) Value.field(con, "lit"), here.concat("/con/lit"));
    }
    List<Value> altBinders = Value.items(alt, "binders");
    for (int b = 0; b < altBinders.size(); b++) {
      reps(
          Value.field((Value.Obj) altBinders.get(b), "reps"),
          here.concat("/binders/").concat(Integer.toString(b)).concat("/reps"));
    }
    enter(altBinders);
    expr((Value.Obj) Value.field(alt, "rhs"), here.concat("/rhs"));
    leave(altBinders);
  }

  private void caseExpr(Value.Obj expr, String path) {
    expr((Value.Obj) Value.field(expr, "scrut"), path.concat("/scrut"));
    Value.Obj binder = (Value.Obj) Value.field(expr, "binder");
    reps(Value.field(binder, "reps"), path.concat("/binder/reps"));
    Value.Obj altType = (Value.Obj) Value.field(expr, "alt_type");
    List<Value> alts = Value.items(expr, "alts");
    if (alts.isEmpty()) {
      emptyAlts(expr, path);
    }
    Set<String> tyconConstructors = caseTycon(expr, path, altType);
    caseDefaults(expr, path, alts);
    enter(List.of(binder));
    for (int k = 0; k < alts.size(); k++) {
      caseAlt(
          expr, altType, tyconConstructors, (Value.Obj) alts.get(k), path.concat("/alts/").concat(Integer.toString(k)));
    }
    leave(List.of(binder));
  }

  /**
   * Records the used tycon of an {@code alg} alternative type and returns its
   * indexed member set, exactly as before.
   */
  private Set<String> caseTycon(Value.Obj expr, String path, Value.Obj altType) {
    if ("alg".equals(Value.text(altType, "t"))) {
      Value tycon = Value.field(altType, "tycon");
      String key = Canonical.rendering(tycon);
      usedTycons.putIfAbsent(key, new IdentAt(tycon, path.concat("/alt_type/tycon")));
      if (tyconTable.containsKey(key)) {
        return tyconMembers.getOrDefault(key, Set.of());
      }
      return null;
    }
    if ("prim".equals(Value.text(altType, "t"))) {
      rep(Value.text(altType, "rep"), path.concat("/alt_type/rep"));
    }
    return null;
  }

  // V6.4' (Revision 3): the empty-alts shape. Every finding reports rule id
  // exactly V6.4. Binder-vs-callee rep equality and saturation are Admission
  // V6.4'b, not validator rules: the validator accepts a well-formed claim it
  // cannot disprove, and the compiler re-checks it per binding.
  // See Note [B3 Validator Perf].
  private void coldEmptyVersion(String path, String version) {
    add(
        "V6.4",
        path,
        "alts is empty on version " + version + "; the empty-alts shape needs 2.2-draft");
  }

  private void coldEmptyScrut(String path) {
    add("V6.4", path, "the scrutinee of a case with no alternatives is an application");
  }

  private void coldEmptyLocal(String path) {
    add(
        "V6.4",
        path,
        "the callee of a case with no alternatives must not be a local identity");
  }

  private void coldEmptyReps(String path) {
    add(
        "V6.4",
        path,
        "the binder of a case with no alternatives has a non-empty, boxed-free rep list");
  }

  private void coldEmptyMulti(String path, int lanes) {
    add("V6.4", path, "a " + lanes + "-lane empty case has alt_type multi with arity " + lanes);
  }

  private void coldEmptyPoly(String path) {
    add("V6.4", path, "a 1-lane empty case has alt_type poly");
  }

  private void coldEmptyPrim(String path, String rep) {
    add("V6.4", path, "a 1-lane empty case has alt_type prim with rep " + rep);
  }

  private void coldEmptyCalleeBindings(String path, Value fun) {
    add(
        "V6.4",
        path,
        "the callee " + show(fun) + " of a case with no alternatives carries no dead_end claim in this document's bindings");
  }

  private void coldEmptyCalleeExternals(String path, Value fun) {
    add(
        "V6.4",
        path,
        "the callee " + show(fun) + " of a case with no alternatives carries no dead_end claim in this document's externals");
  }

  private void emptyAlts(Value.Obj expr, String path) {
    Value version = Value.field(doc, "version");
    if (version instanceof Value.Str s
        && ("2.0-draft".equals(s.text()) || "2.1-draft".equals(s.text()))) {
      coldEmptyVersion(path.concat("/alts"), s.text());
    }
    Value.Obj scrut = (Value.Obj) Value.field(expr, "scrut");
    if (!"app".equals(Value.text(scrut, "e"))) {
      coldEmptyScrut(path.concat("/scrut"));
      return;
    }
    Value fun = Value.field(scrut, "fun");
    if (!Value.has(fun, "unit")) {
      coldEmptyLocal(path.concat("/scrut/fun"));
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
      coldEmptyReps(path.concat("/binder/reps"));
    } else {
      emptyAltsAltType((Value.Obj) Value.field(expr, "alt_type"), binderReps, path.concat("/alt_type"));
    }
    emptyAltsCallee((Value.Obj) fun, path.concat("/scrut/fun"));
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
        coldEmptyMulti(path, lanes);
      }
    } else if (binderReps.get(0) instanceof Value.Str s && "lifted".equals(s.text())) {
      if (!"poly".equals(got)) {
        coldEmptyPoly(path);
      }
    } else {
      String rep = binderReps.get(0) instanceof Value.Str s ? s.text() : null;
      Value altRep = Value.field(altType, "rep");
      String gotRep = altRep instanceof Value.Str s ? s.text() : null;
      if (!"prim".equals(got) || !rep.equals(gotRep)) {
        coldEmptyPrim(path, String.valueOf(rep));
      }
    }
  }

  /** V6.4'd (ii)/(iii): the callee carries dead_end in this document. */
  private void emptyAltsCallee(Value.Obj fun, String path) {
    String key = Canonical.rendering(fun);
    if (topKinds.containsKey(key)) {
      Value callee = topClosures.get(key);
      if (!(callee instanceof Value.Obj c) || !Value.has(c, "dead_end")) {
        coldEmptyCalleeBindings(path, fun);
      }
    } else if (externalEntries.containsKey(key)) {
      Value entry = externalEntries.get(key);
      if (!Value.has(entry, "dead_end")) {
        coldEmptyCalleeExternals(path, fun);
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
  // See Note [B3 Validator Perf].
  private void coldOptVersion(String path, String key, String version) {
    add("V-opt", path, key + " is present on version " + version + "; the key needs 2.3-draft");
  }

  private void coldTagSig(String path) {
    add("V-opt", path, "tag_sig is one of " + TAG_SIGS);
  }

  private void coldCpr(String path) {
    add("V-opt", path, "cpr is none or flat_con");
  }

  private void coldOneShotShape(String path) {
    add("V-opt", path, "one_shot is carried only by a closure RHS");
  }

  private void coldOneShotBools(String path) {
    add("V-opt", path, "one_shot holds only booleans");
  }

  private void coldOneShotArity(String path, int flags, int args) {
    add(
        "V-opt",
        path,
        "one_shot has length " + flags + " but the closure has " + args + " arguments");
  }

  private void coldStrictnessShape(String path) {
    add("V-opt", path, "strictness is carried only by a closure RHS");
  }

  private void coldStrictnessToks(String path) {
    add("V-opt", path, "strictness holds only S, L or A");
  }

  private void coldStrictnessArity(String path, int toks, int args) {
    add(
        "V-opt",
        path,
        "strictness has length " + toks + " but the closure has " + args + " arguments");
  }

  private void optTagSig(Value.Obj bind, String path) {
    if (!Value.has(bind, "tag_sig")) {
      return;
    }
    Value t = Value.field(bind, "tag_sig");
    if (!(t instanceof Value.Str s && TAG_SIGS.contains(s.text()))) {
      coldTagSig(path.concat("/tag_sig"));
    }
  }

  private void optCpr(Value.Obj bind, String path) {
    if (!Value.has(bind, "cpr")) {
      return;
    }
    Value t = Value.field(bind, "cpr");
    if (!(t instanceof Value.Str s && ("none".equals(s.text()) || "flat_con".equals(s.text())))) {
      coldCpr(path.concat("/cpr"));
    }
  }

  private void optOneShot(Value.Obj bind, String path, boolean closure, int args) {
    if (!Value.has(bind, "one_shot")) {
      return;
    }
    if (!closure) {
      coldOneShotShape(path.concat("/one_shot"));
      return;
    }
    // See Note [Stripped opt-fact values] in JstgSchema: the structure walk
    // no longer proves an array here, so a non-array refuses with the type
    // finding instead of crashing or slipping through (the oracle reports
    // the same finding for strings and cannot even iterate numbers, so
    // fail closed and never throw).
    if (!(Value.field(bind, "one_shot") instanceof Value.Arr a)) {
      coldOneShotBools(path.concat("/one_shot"));
      return;
    }
    List<Value> flags = a.items();
    boolean bools = true;
    for (Value f : flags) {
      if (!(f instanceof Value.Bool)) {
        bools = false;
        break;
      }
    }
    if (!bools) {
      coldOneShotBools(path.concat("/one_shot"));
      return;
    }
    if (flags.size() != args) {
      coldOneShotArity(path.concat("/one_shot"), flags.size(), args);
    }
  }

  private void optStrictness(Value.Obj bind, String path, boolean closure, int args) {
    if (!Value.has(bind, "strictness")) {
      return;
    }
    if (!closure) {
      coldStrictnessShape(path.concat("/strictness"));
      return;
    }
    // See Note [Stripped opt-fact values] in JstgSchema: as for one_shot,
    // a non-array refuses with the token finding. The spec fixes arrays
    // of S/L/A, so a bare string is refused even though the oracle would
    // duck-type its characters.
    if (!(Value.field(bind, "strictness") instanceof Value.Arr a)) {
      coldStrictnessToks(path.concat("/strictness"));
      return;
    }
    List<Value> toks = a.items();
    boolean known = true;
    for (Value t : toks) {
      if (!(t instanceof Value.Str s
          && ("S".equals(s.text()) || "L".equals(s.text()) || "A".equals(s.text())))) {
        known = false;
        break;
      }
    }
    if (!known) {
      coldStrictnessToks(path.concat("/strictness"));
      return;
    }
    if (toks.size() != args) {
      coldStrictnessArity(path.concat("/strictness"), toks.size(), args);
    }
  }

  /** The fact keys in oracle order (validate.OPT_FACT_KEYS). */
  private static final List<String> OPT_FACT_KEYS = List.of("tag_sig", "one_shot", "strictness", "cpr");

  private void optFacts(Value.Obj bind, String path) {
    // See Note [Stripped opt-fact values] in JstgSchema: the structure walk
    // leaves every present fact unchecked, so each shape below refuses
    // fail-closed under V-opt, exactly one finding per violated check.
    ArrayList<String> present = new ArrayList<>(OPT_FACT_KEYS.size());
    for (String key : OPT_FACT_KEYS) {
      if (Value.has(bind, key)) {
        present.add(key);
      }
    }
    if (present.isEmpty()) {
      return;
    }
    Value version = Value.field(doc, "version");
    String v = version instanceof Value.Str s ? s.text() : "";
    if (!"2.3-draft".equals(v)) {
      for (String key : present) {
        coldOptVersion(path.concat("/").concat(key), key, v);
      }
      return;
    }
    Value.Obj rhs = (Value.Obj) Value.field(bind, "rhs");
    boolean closure = "closure".equals(Value.text(rhs, "kind"));
    int args = closure ? Value.items(rhs, "args").size() : -1;
    optTagSig(bind, path);
    optCpr(bind, path);
    optOneShot(bind, path, closure, args);
    optStrictness(bind, path, closure, args);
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

  // See Note [B3 Validator Perf].
  private void coldLetArity(String path, String e, int size) {
    add(
        "V6.5",
        path,
        "a non-recursive " + e + " has exactly one element in binds, not " + size);
  }

  private void letExpr(Value.Obj expr, String path) {
    List<Value> binds = Value.items(expr, "binds");
    String e = Value.text(expr, "e");
    if (!isTrue(Value.field(expr, "rec")) && binds.size() != 1) {
      coldLetArity(path.concat("/binds"), String.valueOf(e), binds.size());
    }
    // See Note [B3 Validator Perf]: pre-sized to the binding count.
    ArrayList<Value> binders = new ArrayList<>(binds.size());
    for (Value bind : binds) {
      binders.add(Value.field((Value.Obj) bind, "binder"));
    }
    for (int k = 0; k < binders.size(); k++) {
      reps(
          Value.field((Value.Obj) binders.get(k), "reps"),
          path.concat("/binds/").concat(Integer.toString(k)).concat("/binder/reps"));
    }
    boolean rec = isTrue(Value.field(expr, "rec"));
    if (rec) {
      enter(binders);
    }
    for (int k = 0; k < binds.size(); k++) {
      String bindPath = path.concat("/binds/").concat(Integer.toString(k));
      rhs(Value.field((Value.Obj) binds.get(k), "rhs"), bindPath.concat("/rhs"), false);
      optFacts((Value.Obj) binds.get(k), bindPath);
    }
    if (!rec) {
      enter(binders);
    }
    expr((Value.Obj) Value.field(expr, "body"), path.concat("/body"));
    leave(binders);
  }

  // -- section 9 and V4.3 -----------------------------------------------

  // See Note [B3 Validator Perf].
  private void coldDupId(String rule, String path, String what, Value id, String first) {
    add(
        rule,
        path,
        what + " " + show(id) + " occurs twice (also at " + first + ")");
  }

  private void coldUnsortedIds(String rule, String path, String what) {
    add(rule, path, what + " entries are not sorted by the canonical rendering of id");
  }

  private Map<String, Integer> sortedIds(List<Value> entries, String path, String rule, String what) {
    // See Note [B3 Validator Perf]: single pass with O(1) duplicate probes,
    // pre-sized to the entry count.
    Map<String, Integer> seen = java.util.HashMap.newHashMap(entries.size());
    String previous = null;
    for (int k = 0; k < entries.size(); k++) {
      Value.Obj entry = (Value.Obj) entries.get(k);
      Value id = Value.field(entry, "id");
      String rendering = Canonical.rendering(id);
      String here = path.concat("/").concat(Integer.toString(k)).concat("/id");
      if (seen.containsKey(rendering)) {
        coldDupId(
            rule,
            here,
            what,
            id,
            path.concat("/").concat(Integer.toString(seen.get(rendering))));
      } else {
        seen.put(rendering, k);
        if (previous != null && Canonical.compareKeys(rendering, previous) < 0) {
          coldUnsortedIds(rule, here, what);
        }
      }
      previous = rendering;
    }
    return seen;
  }

  // See Note [B3 Validator Perf].
  private void coldUsedCon(String path, Value ident) {
    add(
        "V9.1",
        path,
        "constructor " + show(ident) + " is used but has no entry in constructors");
  }

  private void coldNamedCon(String path, Value con, Value tycon) {
    add(
        "V9.1",
        path,
        "constructor "
            + show(con)
            + " of "
            + show(tycon)
            + " is named by result_tycon but has no entry in constructors");
  }

  private void coldBadTag(String path, int tag, int want) {
    add(
        "V9.2",
        path,
        "tag " + tag + " where the tags run 1..n in order (" + want + ")");
  }

  private void coldUsedTycon(String path, Value ident) {
    add(
        "V9.2",
        path,
        "type constructor " + show(ident) + " is used but has no entry in tycons");
  }

  private void coldUnlistedCon(String path, Value tycon, Value id) {
    add(
        "V9.3",
        path,
        show(tycon)
            + " does not list constructor "
            + show(id));
  }

  private void coldTagMismatch(String path, Value id, int tag, Value tycon, int listedTag) {
    add(
        "V9.3",
        path,
        "constructor "
            + show(id)
            + " has tag "
            + tag
            + "; "
            + show(tycon)
            + " lists it with tag "
            + listedTag);
  }

  /** The used-constructor checks of V9.1. */
  private Map<String, Integer> tablesConstructors(List<Value> constructors) {
    Map<String, Integer> table = sortedIds(constructors, "#/constructors", "V9.1", "constructor");
    for (var use : usedConstructors.entrySet()) {
      if (!table.containsKey(use.getKey())) {
        coldUsedCon(use.getValue().path(), use.getValue().ident());
      }
    }
    return table;
  }

  /** The result_tycon listing checks of V6.6/V9.1 (Revision 2). */
  private void tablesResultTycons(Map<String, Integer> table) {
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
          coldNamedCon(use.getValue().path(), Value.field((Value.Obj) con, "id"), use.getValue().ident());
        }
      }
    }
  }

  /** The per-tycon tag-order checks of V9.2. */
  private void tablesTyconTags() {
    sortedIds(Value.items(doc, "tycons"), "#/tycons", "V9.2", "type constructor");
    List<Value> tycons = Value.items(doc, "tycons");
    for (int k = 0; k < tycons.size(); k++) {
      List<Value> listed = Value.items((Value.Obj) tycons.get(k), "constructors");
      String base = "#/tycons/".concat(Integer.toString(k)).concat("/constructors/");
      for (int m = 0; m < listed.size(); m++) {
        int tag = ((Value.Num) Value.field((Value.Obj) listed.get(m), "tag")).number();
        if (tag != m + 1) {
          coldBadTag(base.concat(Integer.toString(m)).concat("/tag"), tag, m + 1);
        }
      }
    }
  }

  /** The constructor-entry tycon use and membership checks of V9.2/V9.3. */
  private void tablesConEntries(List<Value> constructors) {
    // See Note [B3 Validator Perf]: pre-sized to the known use plus entry
    // counts (with load-factor headroom, so no rehash); every probe below
    // is an O(1) map lookup.
    int cap = usedTycons.size() + constructors.size();
    LinkedHashMap<String, IdentAt> usedTyconsAndTables =
        new LinkedHashMap<>((int) (cap / 0.75f) + 1);
    usedTyconsAndTables.putAll(usedTycons);
    for (int k = 0; k < constructors.size(); k++) {
      Value.Obj entry = (Value.Obj) constructors.get(k);
      String entryPath = "#/constructors/".concat(Integer.toString(k));
      usedTyconsAndTables.putIfAbsent(
          Canonical.rendering(Value.field(entry, "tycon")),
          new IdentAt(Value.field(entry, "tycon"), entryPath.concat("/tycon")));
      if (Value.has(entry, "field_reps")) {
        reps(Value.field(entry, "field_reps"), entryPath.concat("/field_reps"));
      }
    }
    for (var use : usedTyconsAndTables.entrySet()) {
      if (!tyconTable.containsKey(use.getKey())) {
        coldUsedTycon(use.getValue().path(), use.getValue().ident());
      }
    }
    for (int k = 0; k < constructors.size(); k++) {
      Value.Obj entry = (Value.Obj) constructors.get(k);
      String entryPath = "#/constructors/".concat(Integer.toString(k));
      String tyconKey = Canonical.rendering(Value.field(entry, "tycon"));
      if (!tyconTable.containsKey(tyconKey)) {
        continue;
      }
      String want = Canonical.rendering(Value.field(entry, "id"));
      Map<String, Set<Integer>> tags = tyconConTags.getOrDefault(tyconKey, Map.of());
      if (!tags.containsKey(want)) {
        coldUnlistedCon(entryPath.concat("/tycon"), Value.field(entry, "tycon"), Value.field(entry, "id"));
      } else {
        int tag = ((Value.Num) Value.field(entry, "tag")).number();
        // Any-match: a duplicate listing agrees when ANY listed tag matches.
        if (!tags.get(want).contains(tag)) {
          int listedTag =
              tyconConFirstTag.getOrDefault(tyconKey, Map.of()).getOrDefault(want, tag);
          coldTagMismatch(entryPath.concat("/tag"), Value.field(entry, "id"), tag,
              Value.field(entry, "tycon"), listedTag);
        }
      }
    }
  }

  private void tables() {
    List<Value> constructors = Value.items(doc, "constructors");
    Map<String, Integer> table = tablesConstructors(constructors);
    tablesResultTycons(table);
    tablesTyconTags();
    tablesConEntries(constructors);
  }

  // See Note [B3 Validator Perf].
  private void coldExternalVersion(String path, String version) {
    add(
        "V6.4",
        path,
        "dead_end is present on version " + version + "; the key needs 2.2-draft");
  }

  private void coldExternalLf(String path) {
    add(
        "V6.4",
        path,
        "dead_end on an externals entry needs lf function");
  }

  private void coldExternalHome(String path, Value ident) {
    add("V4.3", path, "external " + show(ident) + " is in this document's module");
  }

  private void coldExternalUnused(String path, Value ident) {
    add("V4.3", path, "external " + show(ident) + " is not used by this document");
  }

  /** The dead_end gate of one externals entry. */
  private void externalDeadEnd(Value.Obj entry, String path) {
    if (!Value.has(entry, "dead_end")) {
      return;
    }
    Value version = Value.field(doc, "version");
    if (version instanceof Value.Str s
        && ("2.0-draft".equals(s.text()) || "2.1-draft".equals(s.text()))) {
      coldExternalVersion(path.concat("/dead_end"), s.text());
    }
    if (!"function".equals(Value.text(entry, "lf"))) {
      coldExternalLf(path.concat("/dead_end"));
    }
  }

  private void externals() {
    List<Value> entries = Value.items(doc, "externals");
    sortedIds(entries, "#/externals", "V4.3", "external");
    for (int k = 0; k < entries.size(); k++) {
      Value.Obj entry = (Value.Obj) entries.get(k);
      String entryPath = "#/externals/".concat(Integer.toString(k));
      Value.Obj ident = (Value.Obj) Value.field(entry, "id");
      if (Value.has(entry, "reps")) {
        reps(Value.field(entry, "reps"), entryPath.concat("/reps"));
      }
      externalDeadEnd(entry, entryPath);
      if (homeUnit.equals(Value.text(ident, "unit")) && homeName.equals(Value.text(ident, "module"))) {
        coldExternalHome(entryPath.concat("/id"), ident);
      } else if (!resolved.contains(Canonical.rendering(ident))) {
        coldExternalUnused(entryPath.concat("/id"), ident);
      }
    }
  }
}
