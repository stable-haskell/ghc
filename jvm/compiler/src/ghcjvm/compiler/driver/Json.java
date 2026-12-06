// SPDX-License-Identifier: Apache-2.0
package ghcjvm.compiler.driver;

import java.io.IOException;
import java.util.ArrayList;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;

/**
 * Minimal strict JSON reader for driver-owned install records and
 * compiler JSTG documents.
 *
 * <p>Covers exactly the subset the driver consumes (the install
 * {@code bootlib.index.json} and {@code PrePruneValidate} attestation
 * lines, plus full JSTG v2 documents for the pkg-cas driver cache):
 * objects, arrays, strings with the standard escapes, integers,
 * {@code true}, {@code false}, and {@code null}. Duplicate object keys
 * are refused, as is any trailing content after the top-level value.
 * Numbers that fit in a {@code long} come back as {@link Long},
 * others as {@link Double}. Nesting deeper than 64 levels is refused
 * for install records; compiler documents parse under the deeper
 * {@link #MAX_DOCUMENT_DEPTH} bound (see Note [JSTG document depth]).
 *
 * <p>This is deliberately not a general JSON library: it exists so the
 * driver never reaches for an undeclared dependency to read two
 * fixed-schema records plus the frontend's own documents.
 *
 * <p>Note [JSTG document depth]
 * ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
 * The pkg-cas driver cache ({@code PkgCasDriverCache.parseDoc}) reads
 * whole JSTG documents but only needs their shallow header fields
 * ({@code module.name}, {@code interface.imports}). Real frontend
 * output nests far deeper than the 64-level install-record bound:
 * {@code simplCore/should_compile:T18013}'s {@code T18013a} document
 * nests 75 deep at every opt level, and the 207-document prebuilt
 * boot closure peaks at 302 deep, so a 64-deep document parse turns
 * healthy optimized programs into {@code FAIL:COMPILE} refusals.
 * {@code MAX_DOCUMENT_DEPTH} (2048) clears the measured peaks with
 * margin while still failing closed: every deeper document is
 * refused, never silently truncated, and every other strictness
 * property (duplicate keys, trailing content, malformed shapes) is
 * unchanged. Recursion stays safe: each JSON level costs a few
 * small frames, and the bound sits at 4x the depth the RTS JSON
 * manifest parser was measured to take cleanly (see {@code
 * ghcjvm.rts.Json.MAX_MANIFEST_DEPTH}). See Note [Sequential
 * statement chains and container depth] in CanonicalValidate: one
 * sequential IO statement lowers to a nested STG case (~3
 * containers), so the flat 172-statement numrun014 program nests
 * ~520 deep and the committed VecStructLaneEntry corpus peaks at
 * 596 -- both valid pinned-frontend output above the old 512 bound.
 */
final class Json {
  // AB3: single-pass driver scans share these capacities so hot parses
  // never grow from empty; outputs are byte-identical (capacity only).
  private static final int ARRAY_HINT = 8;
  private static final int OBJECT_HINT = 16;
  private static final int STRING_HINT = 64;

  private static final int MAX_DEPTH = 64;

  /**
   * Deepest nesting a compiler JSTG document may have. See Note
   * [JSTG document depth].
   */
  static final int MAX_DOCUMENT_DEPTH = 2048;

  private final String text;
  private final int maxDepth;
  private int pos;

  private Json(String text, int maxDepth) {
    this.text = text;
    this.maxDepth = maxDepth;
  }

  /** Parses one complete JSON value; refuses trailing content. */
  static Object parse(String text) throws IOException {
    return parse(text, MAX_DEPTH);
  }

  /**
   * Parses one complete JSON value with a caller-chosen depth bound;
   * refuses trailing content. Compiler documents pass {@link
   * #MAX_DOCUMENT_DEPTH} (see Note [JSTG document depth]).
   */
  static Object parse(String text, int maxDepth) throws IOException {
    Json reader = new Json(text, maxDepth);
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
    if (depth > maxDepth) {
      throw new IOException("JSON nests deeper than " + maxDepth + " levels");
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
    Map<String, Object> fields = new LinkedHashMap<>(OBJECT_HINT);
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
    List<Object> items = new ArrayList<>(ARRAY_HINT);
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
    // Pre-sized from the remaining input (capped): the common short
    // string never regrows, and a giant one never over-allocates.
    StringBuilder out = new StringBuilder(Math.min(STRING_HINT, text.length() - pos));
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
