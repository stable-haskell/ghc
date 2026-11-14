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

  static final List<String> TOP_KEYS =
      List.of(
          "bindings", "constructors", "externals", "format", "interface", "module", "opt",
          "opt_flags", "producer", "profile", "requires", "tycons", "version");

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

  /**
   * V1.2 on a JSON object: exactly the top-level keys, format jstg, and an
   * accepted version. A missing header key is also reported under its rule.
   */
  static void topLevel(Value.Obj doc, List<Finding> findings) {
    ArrayList<String> missing = new ArrayList<>();
    for (String key : TOP_KEYS) {
      if (!doc.fields().containsKey(key)) {
        missing.add(key);
      }
    }
    missing.sort(Canonical::compareKeys);
    for (String key : missing) {
      findings.add(new Finding("V1.2", "#/" + key, "missing top-level key " + Canonical.pyRepr(key)));
      if (HEADER_RULES.containsKey(key)) {
        findings.add(new Finding(HEADER_RULES.get(key), "#/" + key, key + " is missing"));
      }
    }
    ArrayList<String> unknown = new ArrayList<>();
    for (String key : doc.fields().keySet()) {
      if (!TOP_KEYS.contains(key)) {
        unknown.add(key);
      }
    }
    unknown.sort(Canonical::compareKeys);
    for (String key : unknown) {
      findings.add(
          new Finding("V1.2", "#/" + Canonical.escapePointer(key), "unknown top-level key " + Canonical.pyRepr(key)));
    }
    // The oracle reports every unequal value under V1.2, whatever its type:
    // doc["format"] != FORMAT fires for numbers, booleans, arrays, and
    // objects too, with the value's own repr in the message.
    Value format = doc.fields().get("format");
    if (format != null && !(format instanceof Value.Str s && s.text().equals(FORMAT))) {
      findings.add(
          new Finding(
              "V1.2",
              "#/format",
              "format is " + Canonical.pyReprValue(format) + ", not " + Canonical.pyRepr(FORMAT)));
    }
    Value version = doc.fields().get("version");
    if (version != null && !(version instanceof Value.Str s && ACCEPTED_VERSIONS.contains(s.text()))) {
      findings.add(
          new Finding(
              "V1.2",
              "#/version",
              "version " + Canonical.pyReprValue(version) + " is not one of " + String.join(", ", ACCEPTED_VERSIONS)));
    }
  }

  /** V2.6 on a document that passed V1.2. */
  static void profile(Value.Obj doc, List<Finding> findings) {
    Value value = doc.fields().get("profile");
    if (!(value instanceof Value.Obj p)) {
      findings.add(new Finding("V2.6", "#/profile", "profile is an object"));
      return;
    }
    List<String> types = List.of("jstg_abi", "machine_model", "profile_id", "source_profile", "word_bits");
    ArrayList<String> missing = new ArrayList<>();
    for (String key : types) {
      if (!p.fields().containsKey(key)) {
        missing.add(key);
      }
    }
    missing.sort(Canonical::compareKeys);
    for (String key : missing) {
      findings.add(new Finding("V2.6", "#/profile", "profile is missing " + Canonical.pyRepr(key)));
    }
    ArrayList<String> unknown = new ArrayList<>();
    for (String key : p.fields().keySet()) {
      if (!types.contains(key)) {
        unknown.add(key);
      }
    }
    unknown.sort(Canonical::compareKeys);
    for (String key : unknown) {
      findings.add(
          new Finding("V2.6", "#/profile/" + Canonical.escapePointer(key), "unknown profile key " + Canonical.pyRepr(key)));
    }
    checkProfileType(p, findings, "jstg_abi", true);
    checkProfileType(p, findings, "machine_model", true);
    checkProfileType(p, findings, "profile_id", true);
    checkProfileType(p, findings, "source_profile", true);
    checkProfileType(p, findings, "word_bits", false);
    Value version = doc.fields().get("version");
    String wantAbi = version instanceof Value.Str s ? "jstg-" + s.text() : null;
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
      findings.add(
          new Finding("V2.6", "#/profile/" + key, key + " is a " + (wantString ? "string" : "number")));
    }
  }

  private static void checkProfileValue(Value.Obj p, List<Finding> findings, String key, String want) {
    Value v = p.fields().get(key);
    if (v instanceof Value.Str s && want != null && !s.text().equals(want)) {
      findings.add(
          new Finding(
              "V2.6", "#/profile/" + key, key + " is " + Canonical.pyRepr(s.text()) + "; this reader is built for " + Canonical.pyRepr(want)));
    }
  }

  private static void checkProfileInt(Value.Obj p, List<Finding> findings, String key, int want) {
    Value v = p.fields().get(key);
    if (v instanceof Value.Num n && n.number() != want) {
      findings.add(
          new Finding(
              "V2.6",
              "#/profile/" + key,
              key + " is " + n.number() + "; this reader is built for " + want));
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

  /** V2.7 on a document that passed V1.2. */
  static void interfaceSection(Value.Obj doc, List<Finding> findings) {
    Value value = doc.fields().get("interface");
    if (!(value instanceof Value.Obj iface)
        || !iface.fields().keySet().equals(new java.util.LinkedHashSet<>(List.of("hash", "imports")))) {
      findings.add(new Finding("V2.7", "#/interface", "interface is an object with exactly hash and imports"));
      return;
    }
    Value hash = iface.fields().get("hash");
    if (!(hash instanceof Value.Str s) || !isHash(s.text())) {
      findings.add(new Finding("V2.7", "#/interface/hash", "a hash is 32 lowercase hexadecimal digits"));
    }
    Value imports = iface.fields().get("imports");
    if (!(imports instanceof Value.Arr a)) {
      findings.add(new Finding("V2.7", "#/interface/imports", "imports is an array"));
      return;
    }
    ArrayList<String> names = new ArrayList<>();
    List<Value> entries = a.items();
    for (int k = 0; k < entries.size(); k++) {
      Value entry = entries.get(k);
      String path = "#/interface/imports/" + k;
      if (!(entry instanceof Value.Obj e)
          || !e.fields().keySet().equals(new java.util.LinkedHashSet<>(List.of("hash", "module")))) {
        findings.add(new Finding("V2.7", path, "an import is an object with exactly hash and module"));
        continue;
      }
      Value eh = e.fields().get("hash");
      if (!(eh instanceof Value.Str hs) || !isHash(hs.text())) {
        findings.add(new Finding("V2.7", path + "/hash", "a hash is 32 lowercase hexadecimal digits"));
      }
      Value module = e.fields().get("module");
      if (!(module instanceof Value.Str ms) || ms.text().isEmpty()) {
        findings.add(new Finding("V2.7", path + "/module", "module is a non-empty string"));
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
    ArrayList<Finding> out = new ArrayList<>();
    for (int k = 1; k < values.size(); k++) {
      if (values.get(k).equals(values.get(k - 1))) {
        out.add(new Finding(rule, path + "/" + k, what + " holds " + Canonical.pyRepr(values.get(k)) + " twice"));
      } else if (Canonical.compareKeys(values.get(k), values.get(k - 1)) < 0) {
        out.add(
            new Finding(
                rule,
                path + "/" + k,
                what
                    + " is not sorted: "
                    + Canonical.pyRepr(values.get(k))
                    + " follows "
                    + Canonical.pyRepr(values.get(k - 1))));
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
    ArrayList<String> out = new ArrayList<>();
    Value v = doc.fields().get(key);
    if (v instanceof Value.Arr a) {
      for (Value item : a.items()) {
        if (item instanceof Value.Str s) {
          out.add(s.text());
        }
      }
    }
    return out;
  }
}
