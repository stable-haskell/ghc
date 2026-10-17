// SPDX-License-Identifier: Apache-2.0
package ghcjvm.compiler.driver;

import java.io.IOException;
import java.util.ArrayList;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;

/**
 * Minimal strict JSON reader for driver-owned install records.
 *
 * <p>Covers exactly the subset the driver consumes (the install
 * {@code bootlib.index.json} and {@code PrePruneValidate} attestation
 * lines): objects, arrays, strings with the standard escapes, integers,
 * {@code true}, {@code false}, and {@code null}. Duplicate object keys
 * are refused, as is any trailing content after the top-level value.
 * Numbers that fit in a {@code long} come back as {@link Long},
 * others as {@link Double}. Nesting deeper than 64 levels is refused.
 *
 * <p>This is deliberately not a general JSON library: it exists so the
 * driver never reaches for an undeclared dependency to read two
 * fixed-schema records.
 */
final class Json {
  private static final int MAX_DEPTH = 64;

  private final String text;
  private int pos;

  private Json(String text) {
    this.text = text;
  }

  /** Parses one complete JSON value; refuses trailing content. */
  static Object parse(String text) throws IOException {
    Json reader = new Json(text);
    Object value = reader.value(0);
    reader.ws();
    if (reader.pos != text.length()) {
      throw new IOException("JSON has trailing content at offset " + reader.pos);
    }
    return value;
  }

  /** Casts to object or fails with a named refusal. */
  static Map<String, Object> obj(Object value, String what) throws IOException {
    if (value instanceof Map<?, ?> map) {
      @SuppressWarnings("unchecked")
      Map<String, Object> typed = (Map<String, Object>) map;
      return typed;
    }
    throw new IOException(what + " must be a JSON object");
  }

  /** Casts to array or fails with a named refusal. */
  static List<Object> arr(Object value, String what) throws IOException {
    if (value instanceof List<?> list) {
      @SuppressWarnings("unchecked")
      List<Object> typed = (List<Object>) list;
      return typed;
    }
    throw new IOException(what + " must be a JSON array");
  }

  /** Casts to string or fails with a named refusal. */
  static String str(Object value, String what) throws IOException {
    if (value instanceof String text) {
      return text;
    }
    throw new IOException(what + " must be a JSON string");
  }

  /** Casts to number or fails with a named refusal. */
  static Number num(Object value, String what) throws IOException {
    if (value instanceof Number number) {
      return number;
    }
    throw new IOException(what + " must be a JSON number");
  }

  private Object value(int depth) throws IOException {
    if (depth > MAX_DEPTH) {
      throw new IOException("JSON nests deeper than " + MAX_DEPTH + " levels");
    }
    ws();
    if (pos >= text.length()) {
      throw new IOException("unexpected end of JSON input");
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

  private Map<String, Object> object(int depth) throws IOException {
    pos++; // {
    Map<String, Object> fields = new LinkedHashMap<>();
    ws();
    if (peek('}')) {
      pos++;
      return fields;
    }
    while (true) {
      ws();
      if (pos >= text.length() || text.charAt(pos) != '"') {
        throw new IOException("JSON object key must be a string at offset " + pos);
      }
      String key = string();
      if (fields.containsKey(key)) {
        throw new IOException("JSON object has a duplicate key: " + key);
      }
      ws();
      expect(':');
      fields.put(key, value(depth + 1));
      ws();
      if (peek(',')) {
        pos++;
        continue;
      }
      expect('}');
      return fields;
    }
  }

  private List<Object> array(int depth) throws IOException {
    pos++; // [
    List<Object> items = new ArrayList<>();
    ws();
    if (peek(']')) {
      pos++;
      return items;
    }
    while (true) {
      items.add(value(depth + 1));
      ws();
      if (peek(',')) {
        pos++;
        continue;
      }
      expect(']');
      return items;
    }
  }

  private String string() throws IOException {
    pos++; // opening quote
    StringBuilder out = new StringBuilder();
    while (true) {
      if (pos >= text.length()) {
        throw new IOException("unterminated JSON string");
      }
      char c = text.charAt(pos++);
      if (c == '"') {
        return out.toString();
      }
      if (c != '\\') {
        out.append(c);
        continue;
      }
      if (pos >= text.length()) {
        throw new IOException("unterminated JSON escape");
      }
      char e = text.charAt(pos++);
      switch (e) {
        case '"' -> out.append('"');
        case '\\' -> out.append('\\');
        case '/' -> out.append('/');
        case 'b' -> out.append('\b');
        case 'f' -> out.append('\f');
        case 'n' -> out.append('\n');
        case 'r' -> out.append('\r');
        case 't' -> out.append('\t');
        case 'u' -> out.append(escape());
        default -> throw new IOException("bad JSON escape: \\" + e);
      }
    }
  }

  private char escape() throws IOException {
    if (pos + 4 > text.length()) {
      throw new IOException("truncated \\u escape");
    }
    int code = 0;
    for (int i = 0; i < 4; i++) {
      int digit = Character.digit(text.charAt(pos++), 16);
      if (digit < 0) {
        throw new IOException("bad \\u escape");
      }
      code = (code << 4) | digit;
    }
    return (char) code;
  }

  private Object literal(String word, Object value) throws IOException {
    if (text.startsWith(word, pos)) {
      pos += word.length();
      return value;
    }
    throw new IOException("bad JSON literal at offset " + pos);
  }

  private Object number() throws IOException {
    int start = pos;
    if (peek('-')) {
      pos++;
    }
    if (pos >= text.length()) {
      throw new IOException("bad JSON number at offset " + start);
    }
    boolean floating = false;
    while (pos < text.length()) {
      char c = text.charAt(pos);
      if (c >= '0' && c <= '9') {
        pos++;
      } else if (c == '.' || c == 'e' || c == 'E' || c == '+' || c == '-') {
        floating = true;
        pos++;
      } else {
        break;
      }
    }
    String raw = text.substring(start, pos);
    try {
      if (!floating) {
        return Long.parseLong(raw);
      }
      return Double.parseDouble(raw);
    } catch (NumberFormatException e) {
      throw new IOException("bad JSON number: " + raw, e);
    }
  }

  private void ws() {
    while (pos < text.length()) {
      char c = text.charAt(pos);
      if (c == ' ' || c == '\t' || c == '\n' || c == '\r') {
        pos++;
      } else {
        return;
      }
    }
  }

  private boolean peek(char c) {
    return pos < text.length() && text.charAt(pos) == c;
  }

  private void expect(char c) throws IOException {
    if (!peek(c)) {
      throw new IOException("expected '" + c + "' at offset " + pos);
    }
    pos++;
  }
}
