// SPDX-License-Identifier: Apache-2.0
package ghcjvm.compiler.plan;

import java.util.ArrayList;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;

/**
 * Minimal strict JSON reader for method-plan v1.
 *
 * <p>Covers exactly the subset the plan contract uses: objects, arrays,
 * strings with the standard escapes, integers, {@code true},
 * {@code false}, and {@code null}. Duplicate object keys are refused, as
 * is any trailing content after the top-level value. Object insertion
 * order is preserved ({@link LinkedHashMap}) so the decoder can enforce
 * canonical (sorted-keys) order. Integers that fit in a {@code long}
 * come back as {@link Long}; any other number comes back as
 * {@link Double} and is refused by the decoder. Nesting deeper than 64
 * levels is refused.
 *
 * <p>Package-private: only {@link PlanDecode} consumes it. This keeps the
 * plan slice dependency-free (no new JSON library).
 */
final class PlanJson {
  private static final int MAX_DEPTH = 64;

  private final String text;
  private int pos;

  private PlanJson(String text) {
    this.text = text;
  }

  /** Parses one complete JSON value; refuses trailing content. */
  static Object parse(String text) {
    PlanJson reader = new PlanJson(text);
    Object value = reader.value(0);
    reader.ws();
    if (reader.pos != text.length()) {
      throw new PlanRefused(
          "plan JSON has trailing content at offset " + reader.pos);
    }
    return value;
  }

  private Object value(int depth) {
    if (depth > MAX_DEPTH) {
      throw new PlanRefused("plan JSON nests deeper than " + MAX_DEPTH);
    }
    ws();
    if (pos >= text.length()) {
      throw new PlanRefused("unexpected end of plan JSON input");
    }
    char c = text.charAt(pos);
    return switch (c) {
      case '{' -> object(depth);
      case '[' -> array(depth);
      case '"' -> string();
      case 't' -> literal("true", Boolean.TRUE);
      case 'f' -> literal("false", Boolean.FALSE);
      case 'n' -> literal("null", null);
      default -> number();
    };
  }

  private Map<String, Object> object(int depth) {
    // pos at '{'.
    pos++;
    Map<String, Object> out = new LinkedHashMap<>();
    ws();
    if (pos < text.length() && text.charAt(pos) == '}') {
      pos++;
      return out;
    }
    while (true) {
      ws();
      if (pos >= text.length() || text.charAt(pos) != '"') {
        throw new PlanRefused("plan JSON object key must be a string");
      }
      String key = string();
      if (out.containsKey(key)) {
        throw new PlanRefused("plan JSON duplicate object key `" + key + "`");
      }
      ws();
      if (pos >= text.length() || text.charAt(pos) != ':') {
        throw new PlanRefused("plan JSON object key `" + key + "` lacks `:`");
      }
      pos++;
      out.put(key, value(depth + 1));
      ws();
      if (pos >= text.length()) {
        throw new PlanRefused("plan JSON object ends mid-entry");
      }
      char c = text.charAt(pos++);
      if (c == ',') {
        continue;
      }
      if (c == '}') {
        return out;
      }
      throw new PlanRefused("plan JSON object wants `,` or `}`, got `" + c + "`");
    }
  }

  private List<Object> array(int depth) {
    // pos at '['.
    pos++;
    List<Object> out = new ArrayList<>();
    ws();
    if (pos < text.length() && text.charAt(pos) == ']') {
      pos++;
      return out;
    }
    while (true) {
      out.add(value(depth + 1));
      ws();
      if (pos >= text.length()) {
        throw new PlanRefused("plan JSON array ends mid-entry");
      }
      char c = text.charAt(pos++);
      if (c == ',') {
        continue;
      }
      if (c == ']') {
        return out;
      }
      throw new PlanRefused("plan JSON array wants `,` or `]`, got `" + c + "`");
    }
  }

  private String string() {
    // pos at opening '"'.
    StringBuilder sb = new StringBuilder();
    pos++;
    while (true) {
      if (pos >= text.length()) {
        throw new PlanRefused("plan JSON string is unterminated");
      }
      char c = text.charAt(pos++);
      if (c == '"') {
        return sb.toString();
      }
      if (c == '\\') {
        if (pos >= text.length()) {
          throw new PlanRefused("plan JSON string ends mid-escape");
        }
        char e = text.charAt(pos++);
        switch (e) {
          case '"', '\\', '/' -> sb.append(e);
          case 'b' -> sb.append('\b');
          case 'f' -> sb.append('\f');
          case 'n' -> sb.append('\n');
          case 'r' -> sb.append('\r');
          case 't' -> sb.append('\t');
          case 'u' -> {
            if (pos + 4 > text.length()) {
              throw new PlanRefused("plan JSON short \\u escape");
            }
            int cp = 0;
            for (int i = 0; i < 4; i++) {
              int d = Character.digit(text.charAt(pos++), 16);
              if (d < 0) {
                throw new PlanRefused("plan JSON bad \\u escape");
              }
              cp = cp * 16 + d;
            }
            sb.append((char) cp);
          }
          default -> throw new PlanRefused("plan JSON bad escape `\\" + e + "`");
        }
        continue;
      }
      if (c < 0x20) {
        throw new PlanRefused("plan JSON raw control char in string");
      }
      sb.append(c);
    }
  }

  private Object literal(String word, Object value) {
    if (text.startsWith(word, pos)) {
      pos += word.length();
      return value;
    }
    throw new PlanRefused("plan JSON bad literal near offset " + pos);
  }

  private Object number() {
    int start = pos;
    // D-105: reject leading '+' (canonicalInt64 / Haskell parseIntPart precedent).
    if (pos < text.length() && text.charAt(pos) == '+') {
      throw new PlanRefused("plan JSON bad number near offset " + start);
    }
    if (pos < text.length() && text.charAt(pos) == '-') {
      pos++;
    }
    while (pos < text.length() && Character.isDigit(text.charAt(pos))) {
      pos++;
    }
    boolean integral = true;
    if (pos < text.length() && text.charAt(pos) == '.') {
      integral = false;
      pos++;
      while (pos < text.length() && Character.isDigit(text.charAt(pos))) {
        pos++;
      }
    }
    if (pos < text.length()
        && (text.charAt(pos) == 'e' || text.charAt(pos) == 'E')) {
      integral = false;
      pos++;
      if (pos < text.length()
          && (text.charAt(pos) == '-' || text.charAt(pos) == '+')) {
        pos++;
      }
      while (pos < text.length() && Character.isDigit(text.charAt(pos))) {
        pos++;
      }
    }
    String raw = text.substring(start, pos);
    if (raw.isEmpty() || raw.equals("-") || raw.equals("+")) {
      throw new PlanRefused("plan JSON bad number near offset " + start);
    }
    // D-105: reject leading zeros (01, -01) while allowing 0, -0, 0.x.
    String unsigned = raw.startsWith("-") ? raw.substring(1) : raw;
    int dot = unsigned.indexOf('.');
    int exp = unsigned.indexOf('e');
    if (exp < 0) {
      exp = unsigned.indexOf('E');
    }
    int intEnd = unsigned.length();
    if (dot >= 0) {
      intEnd = Math.min(intEnd, dot);
    }
    if (exp >= 0) {
      intEnd = Math.min(intEnd, exp);
    }
    String intPart = unsigned.substring(0, intEnd);
    if (intPart.length() > 1 && intPart.charAt(0) == '0') {
      throw new PlanRefused("plan JSON bad number near offset " + start);
    }
    if (integral) {
      try {
        return Long.valueOf(raw);
      } catch (NumberFormatException e) {
        return Double.valueOf(raw);
      }
    }
    try {
      return Double.valueOf(raw);
    } catch (NumberFormatException e) {
      throw new PlanRefused("plan JSON bad number `" + raw + "`");
    }
  }

  private void ws() {
    while (pos < text.length()) {
      char c = text.charAt(pos);
      if (c == ' ' || c == '\t' || c == '\n' || c == '\r') {
        pos++;
        continue;
      }
      return;
    }
  }
}
