// SPDX-License-Identifier: Apache-2.0
package ghcjvm.validator;

import java.util.ArrayList;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;

/**
 * The header rules of {@code docs/spec/JSTG-V2.md}, porting
 * {@code jstg2/header.py}: V1.2 (top-level keys, format, version), V2.3
 * (opt_flags), V2.4 (requires), V2.6 (profile), and V2.7 (interface).
 *
 * <p>See Note [B3 Validator Perf]: the hot key/profile/interface scans below
 * run once per document on the valid path, so they use O(1) set membership
 * (never linear {@code List.contains}), pre-sized accumulators, and
 * allocation-free exact-shape checks. Path building on the hot path uses
 * {@code String.concat} (never {@code +}, which would emit an
 * {@code invokedynamic} string-concat in the hot method), while every
 * refusal {@code Finding} (paths and messages alike) is built in a
 * {@code cold*} helper that the hot scan calls only on the refusal branch.
 * Refusal accumulators stay lazily grown: pre-sizing them by the input size
 * would waste on the valid path, where they are always empty.
 */
final class Header {
  private Header() {}

  static final String FORMAT = "jstg";
  static final String VERSION = "2.2-draft";

  /**
   * Versions readers accept: the written 2.2-draft plus its predecessors,
   * and 2.3-draft (W17-1 Revision 4). The writer constant stays 2.2-draft:
   * this engine writes nothing, and written-version bumps belong to the
   * producer slice.
   */
  static final List<String> ACCEPTED_VERSIONS =
      List.of("2.0-draft", "2.1-draft", "2.2-draft", "2.3-draft");

  /** O(1) membership for the hot scans (see Note [B3 Validator Perf]). */
  private static final java.util.Set<String> ACCEPTED_VERSION_SET = java.util.Set.copyOf(ACCEPTED_VERSIONS);

  private static final List<String> PROFILE_KEYS =
      List.of("jstg_abi", "machine_model", "profile_id", "source_profile", "word_bits");

  private static final java.util.Set<String> PROFILE_KEY_SET = java.util.Set.copyOf(PROFILE_KEYS);

  static final List<String> TOP_KEYS =
      List.of(
          "bindings", "constructors", "externals", "format", "interface", "module", "opt",
          "opt_flags", "producer", "profile", "requires", "tycons", "version");

  /** O(1) membership for the hot unknown-key scan (see Note [B3 Validator Perf]). */
  private static final java.util.Set<String> TOP_KEY_SET = java.util.Set.copyOf(TOP_KEYS);

  static final String MACHINE_MODEL = "jvm64";
  static final int WORD_BITS = 64;

  /** Header keys whose own rule a missing key also breaks. */
  static final Map<String, String> HEADER_RULES =
      Map.of(
          "producer", "V2.1",
          "module", "V2.2",
          "opt", "V2.3",
          "opt_flags", "V2.3",
          "requires", "V2.4",
          "profile", "V2.6",
          "interface", "V2.7");

  private static final Map<String, String> SECTION_RULES = sectionRules();

  private static Map<String, String> sectionRules() {
    LinkedHashMap<String, String> out = new LinkedHashMap<>(HEADER_RULES);
    out.put("bindings", "V5.1");
    out.put("constructors", "V9.1");
    out.put("tycons", "V9.2");
    out.put("externals", "V9.4");
    return out;
  }

  /** The rule owning a schema failure under a top-level key. */
  static String sectionRule(Object key) {
    return SECTION_RULES.getOrDefault(key == null ? null : key.toString(), "V1.2");
  }

  // See Note [B3 Validator Perf]: refusal builders. Each cold* helper owns
  // the Finding (path and message) for one refusal shape, so the hot scan
  // above stays small and free of string-concat bytecode.
  private static void coldMissingKey(List<Finding> findings, String key) {
    findings.add(new Finding("V1.2", "#/".concat(key), "missing top-level key " + Canonical.pyRepr(key)));
  }

  private static void coldMissingHeader(List<Finding> findings, String rule, String key) {
    findings.add(new Finding(rule, "#/".concat(key), key + " is missing"));
  }

  private static void coldUnknownKey(List<Finding> findings, String key) {
    findings.add(
        new Finding(
            "V1.2", "#/".concat(Canonical.escapePointer(key)), "unknown top-level key " + Canonical.pyRepr(key)));
  }

  private static void coldBadFormat(List<Finding> findings, Value format) {
    findings.add(
        new Finding(
            "V1.2",
            "#/format",
            "format is " + Canonical.pyReprValue(format) + ", not " + Canonical.pyRepr(FORMAT)));
  }

  private static void coldBadVersion(List<Finding> findings, Value version) {
    findings.add(
        new Finding(
            "V1.2",
            "#/version",
            "version " + Canonical.pyReprValue(version) + " is not one of " + String.join(", ", ACCEPTED_VERSIONS)));
  }

  /**
   * V1.2 on a JSON object: exactly the top-level keys, format jstg, and an
   * accepted version. A missing header key is also reported under its rule.
   */
  static void topLevel(Value.Obj doc, List<Finding> findings) {
    // See Note [B3 Validator Perf]: bounded pre-size (13 keys); the unknown
    // scan probes the O(1) set, not the list.
    ArrayList<String> missing = new ArrayList<>(TOP_KEYS.size());
    for (String key : TOP_KEYS) {
      if (!doc.fields().containsKey(key)) {
        missing.add(key);
      }
    }
    missing.sort(Canonical::compareKeys);
    for (String key : missing) {
      coldMissingKey(findings, key);
      if (HEADER_RULES.containsKey(key)) {
        coldMissingHeader(findings, HEADER_RULES.get(key), key);
      }
    }
    ArrayList<String> unknown = new ArrayList<>(doc.fields().size());
    for (String key : doc.fields().keySet()) {
      if (!TOP_KEY_SET.contains(key)) {
        unknown.add(key);
      }
    }
    unknown.sort(Canonical::compareKeys);
    for (String key : unknown) {
      coldUnknownKey(findings, key);
    }
    // The oracle reports every unequal value under V1.2, whatever its type:
    // doc["format"] != FORMAT fires for numbers, booleans, arrays, and
    // objects too, with the value's own repr in the message.
    Value format = doc.fields().get("format");
    if (format != null && !(format instanceof Value.Str s && s.text().equals(FORMAT))) {
      coldBadFormat(findings, format);
    }
    Value version = doc.fields().get("version");
    if (version != null && !(version instanceof Value.Str s && ACCEPTED_VERSION_SET.contains(s.text()))) {
      coldBadVersion(findings, version);
    }
  }

  // See Note [B3 Validator Perf]: refusal builders for the profile scan.
  private static void coldProfileShape(List<Finding> findings) {
    findings.add(new Finding("V2.6", "#/profile", "profile is an object"));
  }

  private static void coldProfileMissing(List<Finding> findings, String key) {
    findings.add(new Finding("V2.6", "#/profile", "profile is missing " + Canonical.pyRepr(key)));
  }

  private static void coldProfileUnknown(List<Finding> findings, String key) {
    findings.add(
        new Finding(
            "V2.6",
            "#/profile/".concat(Canonical.escapePointer(key)),
            "unknown profile key " + Canonical.pyRepr(key)));
  }

  private static void coldProfileType(List<Finding> findings, String key, boolean wantString) {
    findings.add(
        new Finding("V2.6", "#/profile/".concat(key), key + " is a " + (wantString ? "string" : "number")));
  }

  private static void coldProfileValue(List<Finding> findings, String key, String got, String want) {
    findings.add(
        new Finding(
            "V2.6",
            "#/profile/".concat(key),
            key + " is " + Canonical.pyRepr(got) + "; this reader is built for " + Canonical.pyRepr(want)));
  }

  private static void coldProfileInt(List<Finding> findings, String key, int got, int want) {
    findings.add(
        new Finding(
            "V2.6",
            "#/profile/".concat(key),
            key + " is " + got + "; this reader is built for " + want));
  }

  /** V2.6 on a document that passed V1.2. */
  static void profile(Value.Obj doc, List<Finding> findings) {
    Value value = doc.fields().get("profile");
    if (!(value instanceof Value.Obj p)) {
      coldProfileShape(findings);
      return;
    }
    // See Note [B3 Validator Perf]: bounded pre-size; O(1) set membership.
    ArrayList<String> missing = new ArrayList<>(PROFILE_KEYS.size());
    for (String key : PROFILE_KEYS) {
      if (!p.fields().containsKey(key)) {
        missing.add(key);
      }
    }
    missing.sort(Canonical::compareKeys);
    for (String key : missing) {
      coldProfileMissing(findings, key);
    }
    ArrayList<String> unknown = new ArrayList<>(p.fields().size());
    for (String key : p.fields().keySet()) {
      if (!PROFILE_KEY_SET.contains(key)) {
        unknown.add(key);
      }
    }
    unknown.sort(Canonical::compareKeys);
    for (String key : unknown) {
      coldProfileUnknown(findings, key);
    }
    checkProfileType(p, findings, "jstg_abi", true);
    checkProfileType(p, findings, "machine_model", true);
    checkProfileType(p, findings, "profile_id", true);
    checkProfileType(p, findings, "source_profile", true);
    checkProfileType(p, findings, "word_bits", false);
    Value version = doc.fields().get("version");
    // The parser never builds a null identity text, so the concat below
    // cannot meet a null operand; the shape is still refusal-cold.
    String wantAbi = version instanceof Value.Str s ? "jstg-".concat(s.text()) : null;
    checkProfileValue(p, findings, "jstg_abi", wantAbi);
    checkProfileValue(p, findings, "machine_model", MACHINE_MODEL);
    checkProfileInt(p, findings, "word_bits", WORD_BITS);
  }

  private static void checkProfileType(Value.Obj p, List<Finding> findings, String key, boolean wantString) {
    Value v = p.fields().get(key);
    if (v == null) {
      return;
    }
    boolean ok = wantString ? v instanceof Value.Str : v instanceof Value.Num;
    if (!ok) {
      coldProfileType(findings, key, wantString);
    }
  }

  private static void checkProfileValue(Value.Obj p, List<Finding> findings, String key, String want) {
    Value v = p.fields().get(key);
    if (v instanceof Value.Str s && want != null && !s.text().equals(want)) {
      coldProfileValue(findings, key, s.text(), want);
    }
  }

  private static void checkProfileInt(Value.Obj p, List<Finding> findings, String key, int want) {
    Value v = p.fields().get(key);
    if (v instanceof Value.Num n && n.number() != want) {
      coldProfileInt(findings, key, n.number(), want);
    }
  }

  private static final String HEX_DIGITS = "0123456789abcdef";

  private static boolean isHexChar(char c) {
    return HEX_DIGITS.indexOf(c) >= 0;
  }

  private static boolean isHash(String value) {
    if (value.length() != 32) {
      return false;
    }
    for (int k = 0; k < value.length(); k++) {
      if (!isHexChar(value.charAt(k))) {
        return false;
      }
    }
    return true;
  }

  // See Note [B3 Validator Perf]: refusal builders for the interface scan.
  private static void coldInterfaceShape(List<Finding> findings) {
    findings.add(new Finding("V2.7", "#/interface", "interface is an object with exactly hash and imports"));
  }

  private static void coldHash(List<Finding> findings, String path) {
    findings.add(new Finding("V2.7", path, "a hash is 32 lowercase hexadecimal digits"));
  }

  private static void coldImportsShape(List<Finding> findings) {
    findings.add(new Finding("V2.7", "#/interface/imports", "imports is an array"));
  }

  private static void coldImportShape(List<Finding> findings, String path) {
    findings.add(new Finding("V2.7", path, "an import is an object with exactly hash and module"));
  }

  private static void coldImportModule(List<Finding> findings, String path) {
    findings.add(new Finding("V2.7", path, "module is a non-empty string"));
  }

  private static void coldDup(List<Finding> out, String rule, String path, String what, String value) {
    out.add(new Finding(rule, path, what + " holds " + Canonical.pyRepr(value) + " twice"));
  }

  private static void coldUnsorted(
      List<Finding> out, String rule, String path, String what, String value, String previous) {
    out.add(
        new Finding(
            rule,
            path,
            what + " is not sorted: " + Canonical.pyRepr(value) + " follows " + Canonical.pyRepr(previous)));
  }

  /** V2.7 on a document that passed V1.2. */
  static void interfaceSection(Value.Obj doc, List<Finding> findings) {
    Value value = doc.fields().get("interface");
    // See Note [B3 Validator Perf]: allocation-free exact-shape check: the
    // key set is exactly {hash, imports} iff the size is 2 and both keys are
    // present (no LinkedHashSet copy per document).
    if (!(value instanceof Value.Obj iface)
        || iface.fields().size() != 2
        || !iface.fields().containsKey("hash")
        || !iface.fields().containsKey("imports")) {
      coldInterfaceShape(findings);
      return;
    }
    Value hash = iface.fields().get("hash");
    if (!(hash instanceof Value.Str s) || !isHash(s.text())) {
      coldHash(findings, "#/interface/hash");
    }
    Value imports = iface.fields().get("imports");
    if (!(imports instanceof Value.Arr a)) {
      coldImportsShape(findings);
      return;
    }
    // See Note [B3 Validator Perf]: pre-sized to the entry count; the hot
    // per-entry path uses concat, never string-concat bytecode.
    ArrayList<String> names = new ArrayList<>(a.items().size());
    List<Value> entries = a.items();
    for (int k = 0; k < entries.size(); k++) {
      Value entry = entries.get(k);
      String path = "#/interface/imports/".concat(Integer.toString(k));
      if (!(entry instanceof Value.Obj e)
          || e.fields().size() != 2
          || !e.fields().containsKey("hash")
          || !e.fields().containsKey("module")) {
        coldImportShape(findings, path);
        continue;
      }
      Value eh = e.fields().get("hash");
      if (!(eh instanceof Value.Str hs) || !isHash(hs.text())) {
        coldHash(findings, path.concat("/hash"));
      }
      Value module = e.fields().get("module");
      if (!(module instanceof Value.Str ms) || ms.text().isEmpty()) {
        coldImportModule(findings, path.concat("/module"));
        continue;
      }
      names.add(ms.text());
    }
    if (names.size() == entries.size()) {
      findings.addAll(sortedUnique(names, "#/interface/imports", "V2.7", "imports"));
    }
  }

  /** Adjacent sortedness/uniqueness, exactly as {@code header._sorted_unique}. */
  static List<Finding> sortedUnique(List<String> values, String path, String rule, String what) {
    // Refusal-only list: stays lazily grown (see Note [B3 Validator Perf]).
    ArrayList<Finding> out = new ArrayList<>();
    for (int k = 1; k < values.size(); k++) {
      if (values.get(k).equals(values.get(k - 1))) {
        coldDup(out, rule, path.concat("/").concat(Integer.toString(k)), what, values.get(k));
      } else if (Canonical.compareKeys(values.get(k), values.get(k - 1)) < 0) {
        coldUnsorted(
            out, rule, path.concat("/").concat(Integer.toString(k)), what, values.get(k), values.get(k - 1));
      }
    }
    return out;
  }

  /** V2.3 and V2.4 beyond the schema, on a structurally valid document. */
  static void header(Value.Obj doc, List<Finding> findings) {
    findings.addAll(sortedUnique(stringsOf(doc, "opt_flags"), "#/opt_flags", "V2.3", "opt_flags"));
    findings.addAll(sortedUnique(stringsOf(doc, "requires"), "#/requires", "V2.4", "requires"));
  }

  private static List<String> stringsOf(Value.Obj doc, String key) {
    Value v = doc.fields().get(key);
    if (!(v instanceof Value.Arr a)) {
      return List.of();
    }
    // See Note [B3 Validator Perf]: single pass, pre-sized to the array.
    ArrayList<String> out = new ArrayList<>(a.items().size());
    for (Value item : a.items()) {
      if (item instanceof Value.Str s) {
        out.add(s.text());
      }
    }
    return out;
  }
}
