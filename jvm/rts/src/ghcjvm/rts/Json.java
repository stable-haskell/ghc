// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.nio.ByteBuffer;
import java.nio.charset.CharacterCodingException;
import java.nio.charset.CodingErrorAction;
import java.nio.charset.StandardCharsets;
import java.util.ArrayList;
import java.util.Collections;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;

/**
 * Canonical JSON (docs/spec/JSTG-V2.md V1.1), for JSTG v2 documents and link
 * manifests.
 *
 * <p>The parser accepts only canonical input, so it needs no separate
 * re-rendering check: whitespace outside strings, an unsorted or duplicate
 * key, a number that is negative, fractional, has a leading zero or reaches
 * 2^31, any escape other than backslash-quote, backslash-backslash and the
 * six-character hex escape of a control character, a raw control character,
 * {@code null}, invalid UTF-8, and trailing bytes are all refused.
 *
 * <p>Values are {@link String}, {@link Integer}, {@link Boolean},
 * {@code List<Object>} and {@code Map<String, Object>} in key order.
 *
 * <p>Note [Json cold refusals]
 * ~~~~~~~~~~~~~~~~~~~~~~~~~~~~
 * Every refusal message is built in a small cold {@code cold*} helper, so
 * the hot entries ({@code renderTo}, {@code renderString}, {@code
 * renderMap}, the {@code Parser} value/number/string/array/object lanes,
 * and the typed accessors) carry zero {@code invokedynamic} string
 * concatenations and stay under the C2 inline budget. The messages are
 * byte-identical to the historical inline forms; only the construction
 * site moves. (See Note [Json cold refusals].)
 */
public final class Json {
  private Json() {}

  /**
   * Lowercase hex digits for the U+00xx control escapes in {@link
   * #renderString}. Hoisted so the render hot path indexes a table instead
   * of calling {@code Character.forDigit} twice per escaped char.
   */
  private static final char[] HEX = "0123456789abcdef".toCharArray();

  /** Refusal of a document that is not canonical JSON. */
  public static final class Refused extends Exception {
    @java.io.Serial private static final long serialVersionUID = 1L;

    public Refused(String message) {
      super(message);
    }
  }

  /**
   * The deepest nesting a link manifest may have.
   *
   * <p>Measured: real manifests nest 7 deep; the parser refuses cleanly to 500
   * under {@code -Xss256k}, the smallest stack any instrument uses, and
   * overflows the host stack at 1,000. Without this bound a tampered manifest
   * (§7.3 N09) ended the launcher with an uncaught {@code StackOverflowError}
   * and exit 1, which USAGE does not document.
   */
  public static final int MAX_MANIFEST_DEPTH = 128;

  /**
   * Parse canonical JSON with no depth bound: the compiler's document reads,
   * whose depth is bounded by its own Java stack and declared (freeze §11),
   * and which must keep refusing a too-deep document with the phrase
   * {@code Main} prints from {@code StackOverflowError}.
   */
  public static Object parse(byte[] bytes) throws Refused {
    return parse(bytes, Integer.MAX_VALUE);
  }

  /** Parse canonical JSON, refusing nesting deeper than {@code maxDepth}. */
  public static Object parse(byte[] bytes, int maxDepth) throws Refused {
    return parse(bytes, bytes.length, maxDepth);
  }

  /**
   * Parse the first {@code length} bytes of {@code bytes} as canonical JSON.
   * Cold-startup fast path for {@code entry.json}: the caller strips trailing
   * ASCII whitespace by length instead of copying the array.
   */
  public static Object parsePrefix(byte[] bytes, int length) throws Refused {
    return parse(bytes, length, Integer.MAX_VALUE);
  }

  /** Parse the first {@code length} bytes, refusing nesting deeper than {@code maxDepth}. */
  public static Object parse(byte[] bytes, int length, int maxDepth) throws Refused {
    if (length < 0 || length > bytes.length) {
      throw new Refused("V1.1: not valid UTF-8");
    }
    String text = decodePrefix(bytes, length);
    if (!text.isEmpty() && text.charAt(0) == '﻿') {
      throw new Refused("V1.1: byte-order mark");
    }
    Parser p = new Parser(text, maxDepth);
    Object v = p.value();
    if (p.pos != text.length()) {
      throw coldTrailing(p.pos);
    }
    return v;
  }

  /** Cold trailing-input refusal (See Note [Json cold refusals]). */
  private static Refused coldTrailing(int pos) {
    return new Refused("V1.1: trailing input at offset " + pos);
  }

  /**
   * Decode the first {@code length} bytes as UTF-8. Pure-ASCII prefixes (the
   * common manifest case) decode without a {@code CharsetDecoder} allocation;
   * any high byte falls back to the strict validating decoder.
   */
  private static String decodePrefix(byte[] bytes, int length) throws Refused {
    boolean ascii = true;
    for (int i = 0; i < length; i++) {
      if ((bytes[i] & 0x80) != 0) {
        ascii = false;
        break;
      }
    }
    if (ascii) {
      return new String(bytes, 0, length, StandardCharsets.US_ASCII);
    }
    try {
      return StandardCharsets.UTF_8
          .newDecoder()
          .onMalformedInput(CodingErrorAction.REPORT)
          .onUnmappableCharacter(CodingErrorAction.REPORT)
          .decode(ByteBuffer.wrap(bytes, 0, length))
          .toString();
    } catch (CharacterCodingException e) {
      throw new Refused("V1.1: not valid UTF-8");
    }
  }

  /** Canonical rendering of a value built from the types above. */
  public static String render(Object v) {
    StringBuilder sb = new StringBuilder();
    renderTo(sb, v);
    return sb.toString();
  }

  private static void renderTo(StringBuilder sb, Object v) {
    if (v instanceof String s) {
      renderString(sb, s);
    } else if (v instanceof Integer n) {
      if (n < 0) {
        throw coldBadNumber(n);
      }
      sb.append(n.intValue());
    } else if (v instanceof Boolean b) {
      sb.append(b ? "true" : "false");
    } else if (v instanceof List<?> xs) {
      sb.append('[');
      for (int i = 0; i < xs.size(); i++) {
        if (i > 0) {
          sb.append(',');
        }
        renderTo(sb, xs.get(i));
      }
      sb.append(']');
    } else if (v instanceof Map<?, ?> m) {
      renderMap(sb, m);
    } else {
      throw coldBadValue(v);
    }
  }

  /** Hot string lane: quoting, backslash, and table-driven control escapes. */
  private static void renderString(StringBuilder sb, String s) {
    sb.append('"');
    for (int i = 0; i < s.length(); i++) {
      char c = s.charAt(i);
      if (c == '"') {
        sb.append("\\\"");
      } else if (c == '\\') {
        sb.append("\\\\");
      } else if (c < 0x20) {
        sb.append("\\u00").append(HEX[c >> 4]).append(HEX[c & 0xF]);
      } else {
        sb.append(c);
      }
    }
    sb.append('"');
  }

  /** Hot map lane: presorted maps render inline; unsorted maps sort a copy. */
  private static void renderMap(StringBuilder sb, Map<?, ?> m) {
    String prev = null;
    boolean sorted = true;
    for (Object k : m.keySet()) {
      String s = (String) k;
      if (prev != null && compareCodePoints(prev, s) > 0) {
        sorted = false;
        break;
      }
      prev = s;
    }
    if (sorted) {
      sb.append('{');
      boolean first = true;
      for (Map.Entry<?, ?> e : m.entrySet()) {
        if (!first) {
          sb.append(',');
        }
        first = false;
        renderTo(sb, e.getKey());
        sb.append(':');
        renderTo(sb, e.getValue());
      }
      sb.append('}');
    } else {
      List<String> keys = sortedKeys(m);
      sb.append('{');
      for (int i = 0; i < keys.size(); i++) {
        if (i > 0) {
          sb.append(',');
        }
        renderTo(sb, keys.get(i));
        sb.append(':');
        renderTo(sb, m.get(keys.get(i)));
      }
      sb.append('}');
    }
  }

  /** Cold copy-sort lane for maps that arrive out of code-point order. */
  private static List<String> sortedKeys(Map<?, ?> m) {
    List<String> keys = new ArrayList<>(m.size());
    for (Object k : m.keySet()) {
      keys.add((String) k);
    }
    keys.sort(Json::compareCodePoints);
    return keys;
  }

  /** Cold negative-number refusal (See Note [Json cold refusals]). */
  private static IllegalArgumentException coldBadNumber(Integer n) {
    return new IllegalArgumentException("canonical JSON numbers are non-negative: " + n);
  }

  /** Cold non-value refusal (See Note [Json cold refusals]). */
  private static IllegalArgumentException coldBadValue(Object v) {
    return new IllegalArgumentException("not a canonical JSON value: " + v);
  }

  /** Order strings by Unicode code point, not by UTF-16 unit. */
  public static int compareCodePoints(String a, String b) {
    int i = 0;
    int j = 0;
    while (i < a.length() && j < b.length()) {
      int ca = a.codePointAt(i);
      int cb = b.codePointAt(j);
      if (ca != cb) {
        return Integer.compare(ca, cb);
      }
      i += Character.charCount(ca);
      j += Character.charCount(cb);
    }
    return Integer.compare(a.length() - i, b.length() - j);
  }

  // ------------------------------------------------------------- accessors

  @SuppressWarnings("unchecked")
  public static Map<String, Object> obj(Object v, String what) throws Refused {
    if (v instanceof Map<?, ?> m) {
      return (Map<String, Object>) m;
    }
    throw coldExpected(what, "an object");
  }

  @SuppressWarnings("unchecked")
  public static List<Object> arr(Object v, String what) throws Refused {
    if (v instanceof List<?> xs) {
      return (List<Object>) xs;
    }
    throw coldExpected(what, "an array");
  }

  public static String str(Object v, String what) throws Refused {
    if (v instanceof String s) {
      return s;
    }
    throw coldExpected(what, "a string");
  }

  public static int num(Object v, String what) throws Refused {
    if (v instanceof Integer n) {
      return n;
    }
    throw coldExpected(what, "a number");
  }

  public static boolean bool(Object v, String what) throws Refused {
    if (v instanceof Boolean b) {
      return b;
    }
    throw coldExpected(what, "a boolean");
  }

  /** The value of a required key. */
  public static Object get(Map<String, Object> m, String key, String what) throws Refused {
    if (!m.containsKey(key)) {
      throw coldMissingKey(what, key);
    }
    return m.get(key);
  }

  /** Cold mistyped-value refusal (See Note [Json cold refusals]). */
  private static Refused coldExpected(String what, String kind) {
    return new Refused(what + ": expected " + kind);
  }

  /** Cold missing-key refusal (See Note [Json cold refusals]). */
  private static Refused coldMissingKey(String what, String key) {
    return new Refused(what + ": missing key \"" + key + "\"");
  }

  // ---------------------------------------------------------------- parser

  private static final class Parser {
    private final String s;
    private final int limit;
    int pos;
    private int depth;

    Parser(String s, int limit) {
      this.s = s;
      this.limit = limit;
    }

    private Refused refuse(String what) {
      return new Refused("V1.1: " + what + " at offset " + pos);
    }

    Object value() throws Refused {
      if (pos >= s.length()) {
        throw refuse("unexpected end of input");
      }
      char c = s.charAt(pos);
      return switch (c) {
        case '{' -> object();
        case '[' -> array();
        case '"' -> string();
        case 't' -> literal("true", Boolean.TRUE);
        case 'f' -> literal("false", Boolean.FALSE);
        default -> {
          if (c >= '0' && c <= '9') {
            yield number();
          }
          throw coldUnexpectedChar(c);
        }
      };
    }

    /** Cold unexpected-character refusal (See Note [Json cold refusals]). */
    private Refused coldUnexpectedChar(char c) {
      return refuse("unexpected character '" + c + "'");
    }

    private Object literal(String word, Object v) throws Refused {
      if (!s.startsWith(word, pos)) {
        throw refuse("bad literal");
      }
      pos += word.length();
      return v;
    }

    private Integer number() throws Refused {
      int start = pos;
      while (pos < s.length() && s.charAt(pos) >= '0' && s.charAt(pos) <= '9') {
        pos++;
      }
      int digits = pos - start;
      if (digits > 1 && s.charAt(start) == '0') {
        throw refuse("leading zero");
      }
      if (pos < s.length() && (s.charAt(pos) == '.' || s.charAt(pos) == 'e' || s.charAt(pos) == 'E')) {
        throw refuse("fraction or exponent");
      }
      if (digits == 0 || digits > 10) {
        throw refuse("number out of range");
      }
      long n = 0;
      for (int i = start; i < pos; i++) {
        n = n * 10 + (s.charAt(i) - '0');
      }
      if (n >= (1L << 31)) {
        throw refuse("number out of range");
      }
      return (int) n;
    }

    private String string() throws Refused {
      pos++; // opening quote
      int start = pos;
      int end = start;
      // Fast path: plain ASCII run with no escapes or controls ends at the
      // next quote; substring once instead of per-char StringBuilder churn.
      while (end < s.length()) {
        char c = s.charAt(end);
        if (c == '"') {
          String out = s.substring(start, end);
          pos = end + 1;
          return out;
        }
        if (c == '\\' || c < 0x20) {
          break;
        }
        end++;
      }
      StringBuilder sb = new StringBuilder(Math.max(16, end - start + 16));
      sb.append(s, start, end);
      pos = end;
      return finishString(sb);
    }

    /**
     * Cold escape/control tail of {@link #string()} (See Note [Json cold
     * refusals]): entered only when the fast scan meets a backslash or a
     * control, so the hot scan stays small and allocation-free.
     */
    private String finishString(StringBuilder sb) throws Refused {
      while (true) {
        if (pos >= s.length()) {
          throw refuse("unterminated string");
        }
        char c = s.charAt(pos++);
        if (c == '"') {
          return sb.toString();
        }
        if (c < 0x20) {
          throw refuse("raw control character in string");
        }
        if (c != '\\') {
          sb.append(c);
          continue;
        }
        if (pos >= s.length()) {
          throw refuse("unterminated escape");
        }
        char e = s.charAt(pos++);
        if (e == '"' || e == '\\') {
          sb.append(e);
        } else if (e == 'u') {
          if (pos + 4 > s.length() || !s.startsWith("00", pos)) {
            throw refuse("only \\u00xx escapes of control characters are canonical");
          }
          char h1 = s.charAt(pos + 2);
          char h2 = s.charAt(pos + 3);
          if (!isLowerHex(h1) || !isLowerHex(h2)) {
            throw refuse("escape hex must be lowercase");
          }
          int code = (hexVal(h1) << 4) | hexVal(h2);
          if (code >= 0x20) {
            throw refuse("escaped a character that is not a control character");
          }
          sb.append((char) code);
          pos += 4;
        } else {
          throw coldBadEscape(e);
        }
      }
    }

    /** Cold non-canonical-escape refusal (See Note [Json cold refusals]). */
    private Refused coldBadEscape(char e) {
      return refuse("non-canonical escape \\" + e);
    }

    private static boolean isLowerHex(char c) {
      return (c >= '0' && c <= '9') || (c >= 'a' && c <= 'f');
    }

    private static int hexVal(char c) {
      return c <= '9' ? c - '0' : 10 + (c - 'a');
    }

    private List<Object> array() throws Refused {
      enter();
      pos++;
      if (peek(']')) {
        pos++;
        depth--;
        return List.of();
      }
      List<Object> xs = new ArrayList<>(8);
      while (true) {
        xs.add(value());
        if (peek(',')) {
          pos++;
        } else if (peek(']')) {
          pos++;
          depth--;
          return Collections.unmodifiableList(xs);
        } else {
          throw refuse("expected ',' or ']'");
        }
      }
    }

    private Map<String, Object> object() throws Refused {
      enter();
      pos++;
      Map<String, Object> m = new LinkedHashMap<>(16);
      if (peek('}')) {
        pos++;
        depth--;
        return Collections.unmodifiableMap(m);
      }
      String previous = null;
      while (true) {
        if (!peek('"')) {
          throw refuse("expected a key");
        }
        String key = string();
        if (previous != null && compareCodePoints(previous, key) >= 0) {
          if (previous.equals(key)) {
            throw coldDuplicateKey(key);
          }
          throw coldUnsortedKey(key);
        }
        previous = key;
        if (!peek(':')) {
          throw refuse("expected ':'");
        }
        pos++;
        m.put(key, value());
        if (peek(',')) {
          pos++;
        } else if (peek('}')) {
          pos++;
          depth--;
          return Collections.unmodifiableMap(m);
        } else {
          throw refuse("expected ',' or '}'");
        }
      }
    }

    /** Count one nesting level, refusing past this parse's limit. */
    private void enter() throws Refused {
      if (++depth > limit) {
        throw coldDepthExceeded();
      }
    }

    /** Cold duplicate-key refusal (See Note [Json cold refusals]). */
    private Refused coldDuplicateKey(String key) {
      return refuse("duplicate key \"" + key + "\"");
    }

    /** Cold unsorted-key refusal (See Note [Json cold refusals]). */
    private Refused coldUnsortedKey(String key) {
      return refuse("keys not sorted at \"" + key + "\"");
    }

    /** Cold depth-limit refusal (See Note [Json cold refusals]). */
    private Refused coldDepthExceeded() {
      return refuse("nesting deeper than " + limit);
    }

    private boolean peek(char c) {
      return pos < s.length() && s.charAt(pos) == c;
    }
  }
}
