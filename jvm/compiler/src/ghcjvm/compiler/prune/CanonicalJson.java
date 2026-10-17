// SPDX-License-Identifier: Apache-2.0
package ghcjvm.compiler.prune;

import java.math.BigInteger;
import java.nio.ByteBuffer;
import java.nio.charset.CharacterCodingException;
import java.nio.charset.CharsetDecoder;
import java.nio.charset.CodingErrorAction;
import java.nio.charset.StandardCharsets;
import java.util.ArrayList;
import java.util.Arrays;
import java.util.Comparator;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;

/**
 * Minimal canonical-JSON reader/writer for the link/entry document subset.
 *
 * <p>Mirrors {@code _canonical} / {@code _parse_canonical} in
 * {@code scripts/prune_executable_metadata.py} (JSTG-V2 section 1 subset):
 * objects with string keys, arrays, strings, integers in {@code [0, 2^31)},
 * {@code true}, {@code false}. No {@code null}, no fractions, no NaN/Infinity.
 * Keys render sorted by Unicode code point with no whitespace outside strings;
 * only double-quote, backslash, and backslash-u00XX control escapes are canonical.
 *
 * <p>Parsing accepts general JSON whitespace and escape forms and then requires
 * the re-rendered bytes to equal the raw input exactly, so any non-canonical
 * spelling (unsorted keys, duplicate keys, whitespace, {@code \/}, upper-case
 * hex, non-minimal numbers) is refused — exactly like the Python oracle.
 * Values decode to {@link Map} (insertion-ordered), {@link List}, {@link String},
 * {@link BigInteger}, and {@link Boolean}.
 */
public final class CanonicalJson {
  private CanonicalJson() {}

  /** Exclusive upper bound of the canonical integer range. */
  static final BigInteger MAX_INT = BigInteger.ONE.shiftLeft(31);

  /** Code-point ordering, matching Python {@code sorted} on {@code str}. */
  static final Comparator<String> CODE_POINT_ORDER =
      CanonicalJson::compareCodePoints;

  static int compareCodePoints(String a, String b) {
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

  /** Render the canonical bytes of a parsed value. */
  public static String render(Object value) {
    if (value instanceof Boolean b) {
      return b ? "true" : "false";
    }
    if (value instanceof BigInteger n) {
      if (n.signum() < 0 || n.compareTo(MAX_INT) >= 0) {
        throw new PruneError("JSON integer outside canonical range: " + n);
      }
      return n.toString();
    }
    if (value instanceof String s) {
      StringBuilder sb = new StringBuilder(s.length() + 2);
      sb.append('"');
      // Unit-by-unit so a lone surrogate (only reachable via backslash-u escapes) is
      // emitted raw and dies in the UTF-8 re-render comparison, exactly like
      // the Python oracle, instead of throwing elsewhere.
      for (int i = 0; i < s.length(); i++) {
        char c = s.charAt(i);
        if (c == '"') {
          sb.append("\\\"");
        } else if (c == '\\') {
          sb.append("\\\\");
        } else if (c < 0x20) {
          sb.append("\\u00");
          sb.append(Character.forDigit((c >> 4) & 0xF, 16));
          sb.append(Character.forDigit(c & 0xF, 16));
        } else {
          sb.append(c);
        }
      }
      sb.append('"');
      return sb.toString();
    }
    if (value instanceof List<?> list) {
      StringBuilder sb = new StringBuilder("[");
      for (int i = 0; i < list.size(); i++) {
        if (i > 0) {
          sb.append(',');
        }
        sb.append(render(list.get(i)));
      }
      return sb.append(']').toString();
    }
    if (value instanceof Map<?, ?> map) {
      List<String> keys = new ArrayList<>(map.size());
      for (Object key : map.keySet()) {
        if (!(key instanceof String s)) {
          throw new PruneError("JSON object key is not a string");
        }
        keys.add(s);
      }
      keys.sort(CODE_POINT_ORDER);
      StringBuilder sb = new StringBuilder("{");
      for (int i = 0; i < keys.size(); i++) {
        if (i > 0) {
          sb.append(',');
        }
        sb.append(render(keys.get(i)));
        sb.append(':');
        sb.append(render(map.get(keys.get(i))));
      }
      return sb.append('}').toString();
    }
    String type = value == null ? "null" : value.getClass().getSimpleName();
    throw new PruneError("unsupported canonical JSON value: " + type);
  }

  /**
   * Parse {@code raw} and require it to already be canonical: the re-rendered
   * UTF-8 bytes must equal the input exactly.
   */
  public static Object parseCanonical(byte[] raw, String what) {
    String text;
    try {
      CharsetDecoder decoder = StandardCharsets.UTF_8.newDecoder()
          .onMalformedInput(CodingErrorAction.REPORT)
          .onUnmappableCharacter(CodingErrorAction.REPORT);
      text = decoder.decode(ByteBuffer.wrap(raw)).toString();
    } catch (CharacterCodingException e) {
      throw new PruneError(what + ": invalid canonical JSON: " + e.getMessage());
    }
    Parser parser = new Parser(text, what);
    Object value = parser.parseValue();
    parser.skipWs();
    if (!parser.atEnd()) {
      throw new PruneError(what + ": invalid canonical JSON: trailing characters");
    }
    String rendered;
    try {
      rendered = render(value);
    } catch (PruneError e) {
      throw new PruneError(what + ": invalid canonical JSON: " + e.getMessage());
    }
    if (!Arrays.equals(rendered.getBytes(StandardCharsets.UTF_8), raw)) {
      throw new PruneError(what + ": JSON is not canonical");
    }
    return value;
  }

  /** Canonical rendering of a non-empty identity object (binding/constructor). */
  public static String identityKey(Object value, String what) {
    if (!(value instanceof Map<?, ?> map) || map.isEmpty()) {
      throw new PruneError(what + ": identity must be a non-empty object");
    }
    return render(value);
  }

  /** Recursive-descent reader for the general (non-canonical) JSON surface. */
  private static final class Parser {
    private final String text;
    private final String what;
    private int pos;

    Parser(String text, String what) {
      this.text = text;
      this.what = what;
    }

    boolean atEnd() {
      return pos >= text.length();
    }

    void skipWs() {
      while (!atEnd()) {
        char c = text.charAt(pos);
        if (c == ' ' || c == '\t' || c == '\n' || c == '\r') {
          pos++;
        } else {
          return;
        }
      }
    }

    Object parseValue() {
      skipWs();
      if (atEnd()) {
        throw new PruneError(what + ": invalid canonical JSON: empty document");
      }
      char c = text.charAt(pos);
      switch (c) {
        case '{':
          return parseObject();
        case '[':
          return parseArray();
        case '"':
          return parseString();
        case 't':
          expect("true");
          return Boolean.TRUE;
        case 'f':
          expect("false");
          return Boolean.FALSE;
        case 'n':
          throw new PruneError(what + ": invalid canonical JSON: unsupported null");
        case 'N':
        case 'I':
          throw new PruneError(what + ": invalid canonical JSON: invalid number");
        default:
          return parseNumber();
      }
    }

    void expect(String literal) {
      if (text.startsWith(literal, pos)) {
        pos += literal.length();
        return;
      }
      throw new PruneError(what + ": invalid canonical JSON: bad literal");
    }

    Object parseNumber() {
      int start = pos;
      if (!atEnd() && text.charAt(pos) == '-') {
        pos++;
      }
      int digits = pos;
      while (!atEnd() && text.charAt(pos) >= '0' && text.charAt(pos) <= '9') {
        pos++;
      }
      if (pos == digits) {
        throw new PruneError(what + ": invalid canonical JSON: bad number");
      }
      if (!atEnd()) {
        char c = text.charAt(pos);
        if (c == '.' || c == 'e' || c == 'E') {
          int end = pos + 1;
          while (end < text.length() && "0123456789eE+-.".indexOf(text.charAt(end)) >= 0) {
            end++;
          }
          throw new PruneError(
              what + ": invalid canonical JSON: fractional number " + text.substring(start, end));
        }
      }
      // Range is enforced at render time; leading-zero and "-0" spellings die
      // in the canonical re-render comparison, as in the Python oracle.
      return new BigInteger(text.substring(start, pos));
    }

    Map<String, Object> parseObject() {
      pos++; // '{'
      Map<String, Object> result = new LinkedHashMap<>();
      skipWs();
      if (!atEnd() && text.charAt(pos) == '}') {
        pos++;
        return result;
      }
      while (true) {
        skipWs();
        if (atEnd() || text.charAt(pos) != '"') {
          throw new PruneError(what + ": invalid canonical JSON: bad object key");
        }
        String key = parseString();
        skipWs();
        if (atEnd() || text.charAt(pos) != ':') {
          throw new PruneError(what + ": invalid canonical JSON: missing colon");
        }
        pos++;
        Object value = parseValue();
        if (result.containsKey(key)) {
          throw new PruneError(what + ": invalid canonical JSON: duplicate JSON key '" + key + "'");
        }
        result.put(key, value);
        skipWs();
        if (atEnd()) {
          throw new PruneError(what + ": invalid canonical JSON: unterminated object");
        }
        char c = text.charAt(pos++);
        if (c == '}') {
          return result;
        }
        if (c != ',') {
          throw new PruneError(what + ": invalid canonical JSON: bad object separator");
        }
      }
    }

    List<Object> parseArray() {
      pos++; // '['
      List<Object> result = new ArrayList<>();
      skipWs();
      if (!atEnd() && text.charAt(pos) == ']') {
        pos++;
        return result;
      }
      while (true) {
        result.add(parseValue());
        skipWs();
        if (atEnd()) {
          throw new PruneError(what + ": invalid canonical JSON: unterminated array");
        }
        char c = text.charAt(pos++);
        if (c == ']') {
          return result;
        }
        if (c != ',') {
          throw new PruneError(what + ": invalid canonical JSON: bad array separator");
        }
      }
    }

    String parseString() {
      pos++; // '"'
      StringBuilder sb = new StringBuilder();
      while (true) {
        if (atEnd()) {
          throw new PruneError(what + ": invalid canonical JSON: unterminated string");
        }
        char c = text.charAt(pos++);
        if (c == '"') {
          return sb.toString();
        }
        if (c == '\\') {
          if (atEnd()) {
            throw new PruneError(what + ": invalid canonical JSON: bad escape");
          }
          char e = text.charAt(pos++);
          switch (e) {
            case '"':
              sb.append('"');
              break;
            case '\\':
              sb.append('\\');
              break;
            case '/':
              sb.append('/');
              break;
            case 'b':
              sb.append('\b');
              break;
            case 'f':
              sb.append('\f');
              break;
            case 'n':
              sb.append('\n');
              break;
            case 'r':
              sb.append('\r');
              break;
            case 't':
              sb.append('\t');
              break;
            case 'u': {
              int cp = parseHex4();
              // Lone surrogates stay raw (as chars, without validation) so the
              // UTF-8 re-render comparison refuses them, like the oracle.
              if (cp < 0x10000) {
                sb.append((char) cp);
              } else {
                sb.appendCodePoint(cp);
              }
              break;
            }
            default:
              throw new PruneError(what + ": invalid canonical JSON: bad escape");
          }
          continue;
        }
        if (c < 0x20) {
          throw new PruneError(what + ": invalid canonical JSON: control character");
        }
        sb.append(c);
      }
    }

    int parseHex4() {
      if (pos + 4 > text.length()) {
        throw new PruneError(what + ": invalid canonical JSON: bad unicode escape");
      }
      int code = 0;
      for (int i = 0; i < 4; i++) {
        int d = Character.digit(text.charAt(pos + i), 16);
        if (d < 0) {
          throw new PruneError(what + ": invalid canonical JSON: bad unicode escape");
        }
        code = (code << 4) | d;
      }
      pos += 4;
      if (Character.isHighSurrogate((char) code)
          && pos + 6 <= text.length()
          && text.charAt(pos) == '\\'
          && text.charAt(pos + 1) == 'u') {
        int low = 0;
        boolean valid = true;
        for (int i = 0; i < 4; i++) {
          int d = Character.digit(text.charAt(pos + 2 + i), 16);
          if (d < 0) {
            valid = false;
            break;
          }
          low = (low << 4) | d;
        }
        if (valid && Character.isLowSurrogate((char) low)) {
          pos += 6;
          return Character.toCodePoint((char) code, (char) low);
        }
      }
      return code;
    }
  }
}
