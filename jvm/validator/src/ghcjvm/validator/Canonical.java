// SPDX-License-Identifier: Apache-2.0
package ghcjvm.validator;

import java.util.ArrayDeque;
import java.util.ArrayList;
import java.util.Deque;
import java.util.LinkedHashMap;
import java.util.List;

/**
 * Exact reader and renderer for the canonical JSON of {@code docs/spec/JSTG-V2.md} V1.1.
 *
 * <p>Ports {@code jstg2/canonical.py}. The reader accepts only bytes that are
 * already the canonical rendering of the value they denote. Every departure
 * raises {@link CanonicalError} carrying the byte offset of the first
 * offending byte. No general JSON library is used for reading: such libraries
 * accept whitespace, duplicate keys, arbitrary escapes, fractions, exponents,
 * and null.
 *
 * <p>Key order is Unicode code-point order (as Python compares {@code str}),
 * not UTF-16 order: supplementary characters compare by their scalar value.
 * The parser itself is iterative, so nesting depth is bounded only by the
 * heap; the recursive structure/semantic walks carry the documented depth
 * bound instead.
 */
public final class Canonical {
  private Canonical() {}

  static final byte[] BOM = {(byte) 0xEF, (byte) 0xBB, (byte) 0xBF};

  /** Numbers are non-negative integers below 2<sup>31</sup>. */
  static final long LIMIT = 1L << 31;

  /** The error of a non-canonical input: byte offset plus cause. */
  public static final class CanonicalError extends IllegalArgumentException {
    private static final long serialVersionUID = 1L;

    /** Byte offset of the first offending byte. */
    public final int offset;

    /** The cause, without the offset prefix. */
    public final String reason;

    CanonicalError(int offset, String reason) {
      super("byte " + offset + ": " + reason);
      this.offset = offset;
      this.reason = reason;
    }
  }

  /**
   * Compares two strings in Unicode code-point order, as Python compares
   * {@code str}. Java's {@link String#compareTo} orders by UTF-16 code unit
   * and disagrees for supplementary characters.
   */
  public static int compareKeys(String a, String b) {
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

  /** Decoded input: scalar values plus the byte offset of each one. */
  private record Decoded(int[] points, int[] bytes) {}

  private static boolean isContinuation(int b) {
    return b >= 0x80 && b <= 0xBF;
  }

  /**
   * Decodes strict UTF-8, recording the starting byte offset of every scalar
   * value. Overlongs, surrogates, values past U+10FFFF, stray continuations,
   * and truncated sequences raise {@link CanonicalError} at the sequence
   * start, matching the offsets Python's decoder reports.
   */
  private static Decoded decode(byte[] data) {
    // Primitive buffers to avoid boxing every UTF-8 byte offset and code point.
    // Sized to the input: one byte carries at most one scalar value, so ASCII
    // (the common JSTG shape) never regrows, and the trim below is skipped
    // when the buffer proves exact.
    int cap = Math.max(16, data.length);
    int[] points = new int[cap];
    int[] bytes = new int[cap];
    int n = 0;
    int i = 0;
    while (i < data.length) {
      int b0 = data[i] & 0xFF;
      int cp;
      int len;
      if (b0 <= 0x7F) {
        cp = b0;
        len = 1;
      } else if (b0 >= 0xC2 && b0 <= 0xDF) {
        if (i + 1 >= data.length || !isContinuation(data[i + 1] & 0xFF)) {
          throw new CanonicalError(i, "invalid UTF-8");
        }
        cp = ((b0 & 0x1F) << 6) | (data[i + 1] & 0x3F);
        len = 2;
      } else if (b0 >= 0xE0 && b0 <= 0xEF) {
        if (i + 2 >= data.length) {
          throw new CanonicalError(i, "invalid UTF-8");
        }
        int b1 = data[i + 1] & 0xFF;
        int b2 = data[i + 2] & 0xFF;
        if (!isContinuation(b1) || !isContinuation(b2)) {
          throw new CanonicalError(i, "invalid UTF-8");
        }
        if ((b0 == 0xE0 && b1 < 0xA0) || (b0 == 0xED && b1 > 0x9F)) {
          throw new CanonicalError(i, "invalid UTF-8");
        }
        cp = ((b0 & 0x0F) << 12) | ((b1 & 0x3F) << 6) | (b2 & 0x3F);
        len = 3;
      } else if (b0 >= 0xF0 && b0 <= 0xF4) {
        if (i + 3 >= data.length) {
          throw new CanonicalError(i, "invalid UTF-8");
        }
        int b1 = data[i + 1] & 0xFF;
        int b2 = data[i + 2] & 0xFF;
        int b3 = data[i + 3] & 0xFF;
        if (!isContinuation(b1) || !isContinuation(b2) || !isContinuation(b3)) {
          throw new CanonicalError(i, "invalid UTF-8");
        }
        if ((b0 == 0xF0 && b1 < 0x90) || (b0 == 0xF4 && b1 > 0x8F)) {
          throw new CanonicalError(i, "invalid UTF-8");
        }
        cp = ((b0 & 0x07) << 18) | ((b1 & 0x3F) << 12) | ((b2 & 0x3F) << 6) | (b3 & 0x3F);
        len = 4;
      } else {
        throw new CanonicalError(i, "invalid UTF-8");
      }
      if (n == points.length) {
        int next = Math.min(points.length * 2, data.length + 1);
        if (next <= n) {
          next = n + 1;
        }
        points = java.util.Arrays.copyOf(points, next);
        bytes = java.util.Arrays.copyOf(bytes, next);
      }
      points[n] = cp;
      bytes[n] = i;
      n++;
      i += len;
    }
    int[] cp = n == points.length ? points : java.util.Arrays.copyOf(points, n);
    int[] bo = new int[n + 1];
    System.arraycopy(bytes, 0, bo, 0, n);
    bo[n] = data.length;
    return new Decoded(cp, bo);
  }

  private static boolean isWhitespace(int cp) {
    return cp == ' ' || cp == '\t' || cp == '\n' || cp == '\r';
  }

  /** An open container on the parse stack. */
  private abstract static class Frame {
    abstract Value finish();
  }

  private static final class ObjFrame extends Frame {
    final LinkedHashMap<String, Value> fields = Value.newFields();
    String prevKey;

    @Override
    Value finish() {
      return new Value.Obj(fields);
    }
  }

  private static final class ArrFrame extends Frame {
    final ArrayList<Value> items = Value.newItems();

    @Override
    Value finish() {
      return new Value.Arr(items);
    }
  }

  /** The iterative reader state. */
  private static final class Reader {
    final int[] cp;
    final int[] bytes;

    Reader(Decoded decoded) {
      this.cp = decoded.points();
      this.bytes = decoded.bytes();
    }

    CanonicalError fail(int index, String message) {
      return new CanonicalError(bytes[index], message);
    }

    CanonicalError failExpecting(int index, String expected) {
      if (index >= cp.length) {
        return fail(index, "unexpected end of input, expected " + expected);
      }
      if (isWhitespace(cp[index])) {
        return fail(index, "whitespace outside a string");
      }
      return fail(index, "expected " + expected + ", found " + pyReprChar(cp[index]));
    }

    /** Reads the string starting at {@code i}; returns the text and end index. */
    Object[] string(int i) {
      StringBuilder out = new StringBuilder();
      int j = i + 1;
      while (j < cp.length) {
        int c = cp[j];
        if (c == '"') {
          return new Object[] {out.toString(), j + 1};
        }
        if (c == '\\') {
          if (j + 1 >= cp.length) {
            throw fail(j, "non-canonical escape \\");
          }
          int e = cp[j + 1];
          if (e == '"' || e == '\\') {
            out.appendCodePoint(e);
            j += 2;
            continue;
          }
          if (e != 'u') {
            throw fail(j, "non-canonical escape \\" + new String(Character.toChars(e)));
          }
          if (j + 5 >= cp.length) {
            throw fail(j, "malformed \\u escape");
          }
          String hex = new String(cp, j + 2, 4);
          if (!isHex4(hex)) {
            throw fail(j, "malformed \\u escape");
          }
          if (!hex.equals(hex.toLowerCase(java.util.Locale.ROOT))) {
            throw fail(j, "uppercase hex digits in \\u" + hex);
          }
          int v = Integer.parseInt(hex, 16);
          if (v >= 0x20) {
            throw fail(j, "escape \\u" + hex + " of a character that is written as itself");
          }
          out.appendCodePoint(v);
          j += 6;
          continue;
        }
        if (c < 0x20) {
          throw fail(j, String.format("raw control character U+%04X in a string", c));
        }
        out.appendCodePoint(c);
        j++;
      }
      // No closing quote on this scan: pinpoint like string_error.
      throw stringError(i);
    }

    /** Locates the first non-canonical character of the string at {@code i}. */
    CanonicalError stringError(int i) {
      int j = i + 1;
      while (j < cp.length) {
        int c = cp[j];
        if (c == '"') {
          break;
        }
        if (c < 0x20) {
          return fail(j, String.format("raw control character U+%04X in a string", c));
        }
        if (c == '\\') {
          String e = j + 1 < cp.length ? new String(Character.toChars(cp[j + 1])) : "";
          if (e.equals("\"") || e.equals("\\")) {
            j += 2;
            continue;
          }
          if (!e.equals("u")) {
            return fail(j, "non-canonical escape \\" + e);
          }
          String hex = j + 6 <= cp.length ? new String(cp, j + 2, 4) : "";
          if (hex.length() != 4 || !isHex4(hex)) {
            return fail(j, "malformed \\u escape");
          }
          if (!hex.equals(hex.toLowerCase(java.util.Locale.ROOT))) {
            return fail(j, "uppercase hex digits in \\u" + hex);
          }
          if (Integer.parseInt(hex, 16) >= 0x20) {
            return fail(j, "escape \\u" + hex + " of a character that is written as itself");
          }
          j += 6;
          continue;
        }
        j++;
      }
      if (j >= cp.length) {
        return fail(j, "unterminated string");
      }
      return fail(i, "non-canonical string");
    }

    private static boolean isHex4(String hex) {
      for (int k = 0; k < hex.length(); k++) {
        char ch = hex.charAt(k);
        if (!((ch >= '0' && ch <= '9') || (ch >= 'a' && ch <= 'f') || (ch >= 'A' && ch <= 'F'))) {
          return false;
        }
      }
      return hex.length() == 4;
    }

    /** Reads the object key (a string) starting at {@code i}. */
    Object[] key(int i) {
      if (i < cp.length && cp[i] == '"') {
        return string(i);
      }
      throw failExpecting(i, "an object key");
    }

    /** Reads the {@code ':'} at {@code i}. */
    int colon(int i) {
      if (i < cp.length && cp[i] == ':') {
        return i + 1;
      }
      throw failExpecting(i, "':'");
    }

    /** Reads the number starting at {@code i}. */
    Object[] number(int i) {
      int j = i;
      while (j < cp.length && cp[j] >= '0' && cp[j] <= '9') {
        j++;
      }
      String digits = new String(cp, i, j - i);
      if (digits.length() > 1 && digits.charAt(0) == '0') {
        throw fail(i, "number with a leading zero");
      }
      if (j < cp.length && cp[j] == '.') {
        throw fail(j, "number with a fraction");
      }
      if (j < cp.length && (cp[j] == 'e' || cp[j] == 'E')) {
        throw fail(j, "number with an exponent");
      }
      if (digits.length() > 10 || Long.parseLong(digits) >= LIMIT) {
        throw fail(i, "number not below 2^31");
      }
      return new Object[] {Integer.parseInt(digits), j};
    }
  }

  /**
   * Parses one canonical document. Mirrors {@code _Reader.value}: iterative
   * over an explicit stack, so nesting is heap-bound.
   */
  private static Value readValue(Reader r) {
    int[] cp = r.cp;
    int n = cp.length;
    int i = 0;
    Deque<Frame> stack = new ArrayDeque<>();
    while (true) {
      if (i >= n) {
        throw r.fail(i, "unexpected end of input, expected a value");
      }
      int c = cp[i];
      Value value;
      if (c == '{') {
        if (i + 1 < n && cp[i + 1] == '}') {
          value = new Value.Obj(Value.newFields());
          i += 2;
        } else {
          Object[] kv = r.key(i + 1);
          ObjFrame frame = new ObjFrame();
          frame.prevKey = (String) kv[0];
          stack.push(frame);
          i = r.colon((Integer) kv[1]);
          continue;
        }
      } else if (c == '[') {
        if (i + 1 < n && cp[i + 1] == ']') {
          value = new Value.Arr(Value.newItems());
          i += 2;
        } else {
          stack.push(new ArrFrame());
          i++;
          continue;
        }
      } else if (c == '"') {
        Object[] sv = r.string(i);
        value = new Value.Str((String) sv[0]);
        i = (Integer) sv[1];
      } else if (c >= '0' && c <= '9') {
        Object[] nv = r.number(i);
        value = new Value.Num((Integer) nv[0]);
        i = (Integer) nv[1];
      } else if (startsWith(cp, i, "true")) {
        value = new Value.Bool(true);
        i += 4;
      } else if (startsWith(cp, i, "false")) {
        value = new Value.Bool(false);
        i += 5;
      } else if (startsWith(cp, i, "null")) {
        throw r.fail(i, "null");
      } else if (c == '-') {
        throw r.fail(i, "negative number");
      } else if (isWhitespace(c)) {
        throw r.fail(i, "whitespace outside a string");
      } else {
        throw r.fail(i, "expected a value, found " + pyReprChar(c));
      }

      // A value is complete: attach it to the enclosing containers.
      boolean attached = false;
      while (!stack.isEmpty()) {
        Frame frame = stack.peek();
        if (frame instanceof ObjFrame of) {
          of.fields.put(of.prevKey, value);
          if (i < n && cp[i] == ',') {
            Object[] kv = r.key(i + 1);
            String key = (String) kv[0];
            if (key.equals(of.prevKey)) {
              throw r.fail(i + 1, "duplicate key " + pyRepr(key));
            }
            if (compareKeys(key, of.prevKey) < 0) {
              throw r.fail(i + 1, "key " + pyRepr(key) + " not sorted after " + pyRepr(of.prevKey));
            }
            of.prevKey = key;
            i = r.colon((Integer) kv[1]);
            attached = true;
            break;
          }
          if (i < n && cp[i] == '}') {
            value = of.finish();
            stack.pop();
            i++;
            continue;
          }
          throw r.failExpecting(i, "',' or '}'");
        } else {
          ArrFrame af = (ArrFrame) frame;
          af.items.add(value);
          if (i < n && cp[i] == ',') {
            i++;
            attached = true;
            break;
          }
          if (i < n && cp[i] == ']') {
            value = af.finish();
            stack.pop();
            i++;
            continue;
          }
          throw r.failExpecting(i, "',' or ']'");
        }
      }
      if (stack.isEmpty() && !attached) {
        if (i < n) {
          boolean onlyNewline = i + 1 == n && cp[i] == '\n';
          if (onlyNewline) {
            throw r.fail(i, "trailing newline");
          }
          if (isWhitespace(cp[i])) {
            throw r.fail(i, "whitespace outside a string");
          }
          throw r.fail(i, "bytes after the value");
        }
        return value;
      }
    }
  }

  private static boolean startsWith(int[] cp, int i, String word) {
    if (i + word.length() > cp.length) {
      return false;
    }
    for (int k = 0; k < word.length(); k++) {
      if (cp[i + k] != word.charAt(k)) {
        return false;
      }
    }
    return true;
  }

  /**
   * Parses canonical JSON bytes, raising {@link CanonicalError} on any
   * departure. The round trip against {@link #render} is a second,
   * independent statement of "bytes equal the canonical rendering".
   */
  public static Value parse(byte[] data) {
    if (data == null) {
      throw new NullPointerException("canonical.parse reads bytes");
    }
    if (data.length >= 3 && data[0] == BOM[0] && data[1] == BOM[1] && data[2] == BOM[2]) {
      throw new CanonicalError(0, "byte-order mark");
    }
    Decoded decoded = decode(data);
    Value value = readValue(new Reader(decoded));
    byte[] rendered = render(value, data.length);
    if (!java.util.Arrays.equals(rendered, data)) {
      int at = Math.min(rendered.length, data.length);
      for (int k = 0; k < Math.min(rendered.length, data.length); k++) {
        if (rendered[k] != data[k]) {
          at = k;
          break;
        }
      }
      throw new CanonicalError(at, "bytes differ from the canonical rendering");
    }
    return value;
  }

  /** Lowercase hex digits for manual escapes (no per-node String.format). */
  private static final char[] HEX_DIGITS = "0123456789abcdef".toCharArray();

  private static void renderString(String text, StringBuilder out) {
    out.append('"');
    for (int k = 0; k < text.length(); ) {
      int c = text.codePointAt(k);
      if (c == '"') {
        out.append("\\\"");
      } else if (c == '\\') {
        out.append("\\\\");
      } else if (c < 0x20) {
        out.append("\\u")
            .append(HEX_DIGITS[(c >>> 12) & 0xF])
            .append(HEX_DIGITS[(c >>> 8) & 0xF])
            .append(HEX_DIGITS[(c >>> 4) & 0xF])
            .append(HEX_DIGITS[c & 0xF]);
      } else {
        out.appendCodePoint(c);
      }
      k += Character.charCount(c);
    }
    out.append('"');
  }

  /**
   * Renders a value as canonical JSON bytes. Iterative, so rendering depth
   * is not bounded by the call stack. Object keys sort in code-point order.
   */
  public static byte[] render(Value value) {
    return render(value, 32);
  }

  /** Renders with a pre-sized buffer; the hint is allocation-only, never semantic. */
  private static byte[] render(Value value, int capacityHint) {
    StringBuilder out = new StringBuilder(Math.max(32, capacityHint));
    Deque<Object> work = new ArrayDeque<>();
    work.push(value);
    while (!work.isEmpty()) {
      Object item = work.pop();
      if (item instanceof String text) {
        out.append(text);
      } else if (item instanceof Value.Bool b) {
        out.append(b.flag() ? "true" : "false");
      } else if (item instanceof Value.Num num) {
        out.append(Integer.toString(num.number()));
      } else if (item instanceof Value.Str s) {
        StringBuilder key = new StringBuilder(s.text().length() + 2);
        renderString(s.text(), key);
        out.append(key);
      } else if (item instanceof Value.Arr a) {
        out.append('[');
        List<Value> items = a.items();
        work.push("]");
        for (int k = items.size() - 1; k >= 0; k--) {
          if (k < items.size() - 1) {
            work.push(",");
          }
          work.push(items.get(k));
        }
      } else if (item instanceof Value.Obj o) {
        out.append('{');
        ArrayList<String> keys = new ArrayList<>(o.fields().keySet());
        keys.sort(Canonical::compareKeys);
        work.push("}");
        for (int k = keys.size() - 1; k >= 0; k--) {
          if (k < keys.size() - 1) {
            work.push(",");
          }
          String key = keys.get(k);
          work.push(o.fields().get(key));
          StringBuilder kt = new StringBuilder(key.length() + 3);
          renderString(key, kt);
          kt.append(':');
          work.push(kt.toString());
        }
      } else {
        throw new IllegalArgumentException("no canonical form for " + item);
      }
    }
    return out.toString().getBytes(java.nio.charset.StandardCharsets.UTF_8);
  }

  /** The canonical rendering as a string, used to compare and sort identities. */
  public static String rendering(Value value) {
    // See Note [Validator ident rendering].
    String ident = tryRenderIdent(value);
    if (ident != null) {
      return ident;
    }
    return new String(render(value), java.nio.charset.StandardCharsets.UTF_8);
  }

  // Note [Validator ident rendering]: every rendering() call site passes
  // an identity object (binder, variable, constructor, and type-constructor
  // ids; see Semantics), whose keys are ASCII and therefore sort in Unicode
  // code-point order exactly as [entity, module, name, ns, ord, parent,
  // unit]. The fast path below emits that fixed order directly with the same
  // string escaping (renderString) and number formatting (Integer.toString)
  // as the generic render() traversal, so its output is byte-identical;
  // any value that is not an all-scalar identity falls through to render(),
  // preserving the verdict on every other shape. See Note [Validator ident
  // rendering].
  /** Identity keys in canonical (code-point) order. */
  private static final List<String> IDENT_KEYS =
      List.of("entity", "module", "name", "ns", "ord", "parent", "unit");

  /** Identity keys as an O(1) membership set for the shape check. */
  private static final java.util.Set<String> IDENT_KEY_SET = java.util.Set.copyOf(IDENT_KEYS);

  /**
   * Renders an identity object without the generic traversal, or returns
   * {@code null} when the value is not an all-scalar identity (fall through
   * to {@link #render}).
   */
  private static String tryRenderIdent(Value value) {
    if (!(value instanceof Value.Obj o)) {
      return null;
    }
    java.util.LinkedHashMap<String, Value> fields = o.fields();
    for (String key : fields.keySet()) {
      if (!IDENT_KEY_SET.contains(key)) {
        return null;
      }
    }
    StringBuilder out = new StringBuilder(128);
    out.append('{');
    boolean first = true;
    for (String key : IDENT_KEYS) {
      Value field = fields.get(key);
      if (field == null) {
        continue;
      }
      if ("ord".equals(key)) {
        if (!(field instanceof Value.Num n)) {
          return null;
        }
        if (!first) {
          out.append(',');
        }
        first = false;
        renderString(key, out);
        out.append(':').append(Integer.toString(n.number()));
      } else {
        if (!(field instanceof Value.Str s)) {
          return null;
        }
        if (!first) {
          out.append(',');
        }
        first = false;
        renderString(key, out);
        out.append(':');
        renderString(s.text(), out);
      }
    }
    out.append('}');
    return out.toString();
  }

  /** Escapes a JSON pointer segment ({@code ~} to {@code ~0}, {@code /} to {@code ~1}). */
  public static String escapePointer(Object segment) {
    return segment.toString().replace("~", "~0").replace("/", "~1");
  }

  /** Joins pointer segments onto a base, as {@code _suffix} does. */
  public static String suffix(List<?> parts) {
    StringBuilder out = new StringBuilder();
    for (Object part : parts) {
      out.append('/').append(escapePointer(part));
    }
    return out.toString();
  }

  /** Python {@code repr} of a single character, used in reader errors. */
  static String pyReprChar(int c) {
    return pyRepr(new String(Character.toChars(c)));
  }

  /**
   * Python {@code repr} of a string: single quotes unless the text holds a
   * single quote but no double quote; short escapes for tab/newline/return;
   * backslash-xhh / backslash-uxxxx / backslash-Uxxxxxxxx for the rest of the
   * non-printables. Mirrors CPython's {@code unicode_repr}.
   */
  public static String pyRepr(String s) {
    boolean hasSingle = s.indexOf('\'') >= 0;
    boolean hasDouble = s.indexOf('"') >= 0;
    char quote = (hasSingle && !hasDouble) ? '"' : '\'';
    StringBuilder out = new StringBuilder(s.length() + 2);
    out.append(quote);
    for (int k = 0; k < s.length(); ) {
      int c = s.codePointAt(k);
      if (c == '\\') {
        out.append("\\\\");
      } else if (c == '\t') {
        out.append("\\t");
      } else if (c == '\n') {
        out.append("\\n");
      } else if (c == '\r') {
        out.append("\\r");
      } else if (c == quote) {
        out.append('\\').append(quote);
      } else if (isPrintable(c)) {
        out.appendCodePoint(c);
      } else if (c < 0x100) {
        out.append(String.format("\\x%02x", c));
      } else if (c < 0x10000) {
        out.append(String.format("\\u%04x", c));
      } else {
        out.append(String.format("\\U%08x", c));
      }
      k += Character.charCount(c);
    }
    out.append(quote);
    return out.toString();
  }

  /**
   * Approximates Python's printability table: letters, marks, numbers,
   * punctuation, symbols, and the plain space print; controls, formats,
   * surrogates, private-use, unassigned, line/paragraph separators, and any
   * other space do not.
   */
  private static boolean isPrintable(int c) {
    if (c == ' ') {
      return true;
    }
    switch (Character.getType(c)) {
      case Character.UPPERCASE_LETTER:
      case Character.LOWERCASE_LETTER:
      case Character.TITLECASE_LETTER:
      case Character.MODIFIER_LETTER:
      case Character.OTHER_LETTER:
      case Character.NON_SPACING_MARK:
      case Character.ENCLOSING_MARK:
      case Character.COMBINING_SPACING_MARK:
      case Character.DECIMAL_DIGIT_NUMBER:
      case Character.LETTER_NUMBER:
      case Character.OTHER_NUMBER:
      case Character.CONNECTOR_PUNCTUATION:
      case Character.DASH_PUNCTUATION:
      case Character.START_PUNCTUATION:
      case Character.END_PUNCTUATION:
      case Character.INITIAL_QUOTE_PUNCTUATION:
      case Character.FINAL_QUOTE_PUNCTUATION:
      case Character.OTHER_PUNCTUATION:
      case Character.MATH_SYMBOL:
      case Character.CURRENCY_SYMBOL:
      case Character.MODIFIER_SYMBOL:
      case Character.OTHER_SYMBOL:
        return true;
      default:
        return false;
    }
  }

  /**
   * Python {@code repr} of a schema-definition value: maps in insertion
   * order, lists, strings single-quoted, booleans capitalized. Used for
   * {@code const}, {@code enum}, and {@code not} messages.
   */
  public static String pyReprDom(Object dom) {
    if (dom instanceof String s) {
      return pyRepr(s);
    } else if (dom instanceof Boolean b) {
      return b ? "True" : "False";
    } else if (dom instanceof Number n) {
      return Long.toString(n.longValue());
    } else if (dom instanceof java.util.List<?> list) {
      StringBuilder out = new StringBuilder("[");
      boolean first = true;
      for (Object item : list) {
        if (!first) {
          out.append(", ");
        }
        first = false;
        out.append(pyReprDom(item));
      }
      return out.append(']').toString();
    } else if (dom instanceof java.util.Map<?, ?> map) {
      StringBuilder out = new StringBuilder("{");
      boolean first = true;
      for (var entry : map.entrySet()) {
        if (!first) {
          out.append(", ");
        }
        first = false;
        out.append(pyRepr((String) entry.getKey())).append(": ").append(pyReprDom(entry.getValue()));
      }
      return out.append('}').toString();
    }
    throw new IllegalArgumentException("no repr for schema value " + dom);
  }

  /**
   * Python {@code repr} of a document value: objects show in document order,
   * strings single-quoted, booleans capitalized. Used only in diagnostic
   * messages, mirroring {@code jsonschema}'s {@code {instance!r}}.
   */
  public static String pyReprValue(Value v) {
    if (v instanceof Value.Str s) {
      return pyRepr(s.text());
    } else if (v instanceof Value.Num n) {
      return Integer.toString(n.number());
    } else if (v instanceof Value.Bool b) {
      return b.flag() ? "True" : "False";
    } else if (v instanceof Value.Arr a) {
      StringBuilder out = new StringBuilder("[");
      boolean first = true;
      for (Value item : a.items()) {
        if (!first) {
          out.append(", ");
        }
        first = false;
        out.append(pyReprValue(item));
      }
      return out.append(']').toString();
    } else if (v instanceof Value.Obj o) {
      StringBuilder out = new StringBuilder("{");
      boolean first = true;
      for (var entry : o.fields().entrySet()) {
        if (!first) {
          out.append(", ");
        }
        first = false;
        out.append(pyRepr(entry.getKey())).append(": ").append(pyReprValue(entry.getValue()));
      }
      return out.append('}').toString();
    }
    throw new IllegalArgumentException("no repr for " + v);
  }
}
