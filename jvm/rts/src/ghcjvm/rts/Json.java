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
    if (bytes == null) {
      throw new Refused("V1.1: null input");
    }
    return parse(bytes, bytes.length, maxDepth);
  }

  /**
   * Parse the first {@code length} bytes of {@code bytes} as canonical JSON.
   * Cold-startup fast path for {@code entry.json}: the caller strips trailing
   * ASCII whitespace by length instead of copying the array.
   */
  public static Object parsePrefix(byte[] bytes, int length) throws Refused {
    if (bytes == null) {
      throw new Refused("V1.1: null input");
    }
    return parse(bytes, length, Integer.MAX_VALUE);
  }

  /** Parse the first {@code length} bytes, refusing nesting deeper than {@code maxDepth}. */
  public static Object parse(byte[] bytes, int length, int maxDepth) throws Refused {
    return parse(bytes, length, maxDepth, null);
  }

  /** Only the linker retains the whole graph. See Note [Resident manifests]. */
  static Object parseManifest(byte[] bytes) throws Refused {
    if (bytes == null) {
      throw new Refused("V1.1: null input");
    }
    return parse(bytes, bytes.length, MAX_MANIFEST_DEPTH, new ManifestStorage(bytes.length));
  }

  private static Object parse(byte[] bytes, int length, int maxDepth, ManifestStorage storage)
      throws Refused {
    if (bytes == null) {
      throw new Refused("V1.1: null input");
    }
    if (maxDepth < 0) {
      throw new Refused("V1.1: negative depth bound");
    }
    if (length < 0 || length > bytes.length) {
      throw new Refused("V1.1: not valid UTF-8");
    }
    // See Note [Manifest byte lane]: one Parser, two sources. Only a
    // fully consumed ASCII document is accepted on the byte lane; any
    // high byte, refusal, or trailing byte replays on the untouched
    // String lane below with a fresh storage, so whole-input UTF-8
    // validation there keeps its exact precedence over every parse verdict.
    if (storage != null) {
      try {
        Parser p = new Parser(bytes, length, maxDepth, storage);
        Object v = p.value();
        if (p.pos == p.n) {
          return v;
        }
      } catch (ByteFallback | Refused ignored) {
        // The String lane below decides the exact verdict.
      }
      storage = new ManifestStorage(length);
    }
    String text = decodePrefix(bytes, length);
    if (!text.isEmpty() && text.charAt(0) == '﻿') {
      throw new Refused("V1.1: byte-order mark");
    }
    Parser p = new Parser(text, maxDepth, storage);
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
      // W293: the scan above already proved every byte < 0x80, so the
      // Latin-1 fast decoder (no validation rescan, compact-string copy)
      // yields the identical text as US_ASCII would.
      return new String(bytes, 0, length, StandardCharsets.ISO_8859_1);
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

  /**
   * Deepest nesting {@link #render} accepts (W305): caller-built cyclic or
   * runaway structures refuse here instead of overflowing the host stack.
   * Parsed manifests nest at most {@link #MAX_MANIFEST_DEPTH}; real
   * documents stay far below this bound.
   */
  static final int MAX_RENDER_DEPTH = 512;

  /** Canonical rendering of a value built from the types above. */
  public static String render(Object v) {
    StringBuilder sb = new StringBuilder();
    renderTo(sb, v, 0);
    return sb.toString();
  }

  private static void renderTo(StringBuilder sb, Object v, int depth) {
    if (depth > MAX_RENDER_DEPTH) {
      throw coldTooDeep(depth);
    }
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
      int count = xs.size();
      for (int i = 0; i < count; i++) {
        if (i > 0) {
          sb.append(',');
        }
        renderTo(sb, xs.get(i), depth + 1);
      }
      sb.append(']');
    } else if (v instanceof Map<?, ?> m) {
      renderMap(sb, m, depth);
    } else {
      throw coldBadValue(v);
    }
  }

  /**
   * Hot string lane: quoting, backslash, and table-driven control escapes.
   *
   * <p>W293: plain runs between special characters are copied with one
   * bulk {@code append(CharSequence, start, end)} instead of one
   * {@code append(char)} per character, so long string values (the
   * json-parse-render workload) pay one copy per run. Escaped output is
   * byte-identical: specials still emit exactly {@code \"}, {@code \\},
   * or the table-driven {@code \\u00xx} form.
   */
  private static void renderString(StringBuilder sb, String s) {
    sb.append('"');
    int len = s.length();
    int run = 0;
    for (int i = 0; i < len; i++) {
      char c = s.charAt(i);
      if (c == '"' || c == '\\' || c < 0x20) {
        if (i > run) {
          sb.append(s, run, i);
        }
        if (c == '"') {
          sb.append("\\\"");
        } else if (c == '\\') {
          sb.append("\\\\");
        } else {
          sb.append("\\u00").append(HEX[c >> 4]).append(HEX[c & 0xF]);
        }
        run = i + 1;
      }
    }
    if (len > run) {
      sb.append(s, run, len);
    }
    sb.append('"');
  }

  /**
   * Hot map lane: presorted maps render inline in a single entry pass;
   * unsorted maps rewind to the mark and sort a copy (cold).
   *
   * <p>W293: the old lane walked {@code keySet} to prove sortedness, then
   * walked {@code entrySet} again to render — two traversals and two
   * iterators for every (overwhelmingly canonical, presorted) map. The
   * fused lane renders tentatively while checking order against the
   * previous key; on the first out-of-order key it truncates the builder
   * back to {@code mark} and takes the sorted-copy lane, discarding only
   * the wasted tentative prefix. Output is byte-identical either way: a
   * presorted map emits the same bytes in the same single pass, and an
   * unsorted map still emits sorted keys from {@link #sortedKeys}.
   */
  private static void renderMap(StringBuilder sb, Map<?, ?> m, int depth) {
    int mark = sb.length();
    sb.append('{');
    boolean first = true;
    String prev = null;
    for (Map.Entry<?, ?> e : m.entrySet()) {
      String key = (String) e.getKey();
      if (prev != null && compareCodePoints(prev, key) > 0) {
        sb.setLength(mark);
        renderSortedMap(sb, m, depth);
        return;
      }
      prev = key;
      if (!first) {
        sb.append(',');
      }
      first = false;
      renderString(sb, key);
      sb.append(':');
      renderTo(sb, e.getValue(), depth + 1);
    }
    sb.append('}');
  }

  /** Cold unsorted lane for maps that arrive out of code-point order. */
  private static void renderSortedMap(StringBuilder sb, Map<?, ?> m, int depth) {
    List<String> keys = sortedKeys(m);
    sb.append('{');
    for (int i = 0; i < keys.size(); i++) {
      if (i > 0) {
        sb.append(',');
      }
      renderTo(sb, keys.get(i), depth + 1);
      sb.append(':');
      renderTo(sb, m.get(keys.get(i)), depth + 1);
    }
    sb.append('}');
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

  /** Cold nesting-too-deep refusal (See Note [Json cold refusals]). */
  private static IllegalArgumentException coldTooDeep(int depth) {
    return new IllegalArgumentException(
        "canonical JSON nesting too deep: " + depth + " over bound " + MAX_RENDER_DEPTH);
  }

  /** Cold negative-number refusal (See Note [Json cold refusals]). */
  private static IllegalArgumentException coldBadNumber(Integer n) {
    return new IllegalArgumentException("canonical JSON numbers are non-negative: " + n);
  }

  /** Cold non-value refusal (See Note [Json cold refusals]). */
  private static IllegalArgumentException coldBadValue(Object v) {
    return new IllegalArgumentException("not a canonical JSON value: " + v);
  }

  /**
   * Order strings by Unicode code point, not by UTF-16 unit.
   *
   * <p>W293 fast lane: while both current units sit outside the surrogate
   * range, UTF-16 unit order and code-point order coincide, so the common
   * manifest-key shape (short ASCII keys) compares with two plain
   * {@code charAt} reads per step instead of {@code codePointAt} plus
   * {@code charCount}. The first surrogate unit on either side (or a
   * mismatch involving one) falls through to the exact code-point walk
   * starting at that offset — the prefix before it is char-identical on
   * both sides, hence code-point identical, so verdicts are unchanged on
   * every input, supplementary planes included.
   */
  public static int compareCodePoints(String a, String b) {
    int na = a.length();
    int nb = b.length();
    int lim = Math.min(na, nb);
    int i = 0;
    while (i < lim) {
      char ca = a.charAt(i);
      char cb = b.charAt(i);
      if (ca != cb) {
        if (!isSurrogateUnit(ca) && !isSurrogateUnit(cb)) {
          return ca < cb ? -1 : 1;
        }
        break;
      }
      if (isSurrogateUnit(ca)) {
        break;
      }
      i++;
    }
    if (i == lim) {
      return Integer.compare(na, nb);
    }
    int j = i;
    while (i < na && j < nb) {
      int ca = a.codePointAt(i);
      int cb = b.codePointAt(j);
      if (ca != cb) {
        return Integer.compare(ca, cb);
      }
      i += Character.charCount(ca);
      j += Character.charCount(cb);
    }
    return Integer.compare(na - i, nb - j);
  }

  /** True for any UTF-16 surrogate unit (high or low); W293 compare lane. */
  private static boolean isSurrogateUnit(char c) {
    return c >= 0xD800 && c <= 0xDFFF;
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

  /**
   * The value of a required key.
   *
   * <p>W293: one lookup on the common path. A present {@code null} value
   * (only reachable from a caller-built map; the parser never stores one)
   * still resolves through the {@code containsKey} fallback, so the
   * missing-key refusal and a stored-{@code null} return keep their exact
   * historical meaning.
   */
  public static Object get(Map<String, Object> m, String key, String what) throws Refused {
    Object v = m.get(key);
    if (v != null || m.containsKey(key)) {
      return v;
    }
    throw coldMissingKey(what, key);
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

  /** Stackless control transfer from the byte lane to the String lane (See Note [Manifest byte lane]). */
  private static final class ByteFallback extends RuntimeException {
    @java.io.Serial private static final long serialVersionUID = 1L;

    @Override
    public Throwable fillInStackTrace() {
      return this;
    }
  }

  private static final ByteFallback FALLBACK = new ByteFallback();

  /**
   * Note [Manifest byte lane]
   * ~~~~~~~~~~~~~~~~~~~~~~~~~
   * Real link manifests are pure ASCII, so the String lane first copies the
   * whole document ({@link #decodePrefix}) only to slice the same bytes back
   * out per string. This lane is the original {@link Parser} itself over
   * {@code byte[] + length} — one grammar, no mirror — with a single
   * conditional dispatch in {@code at}: the String lane reads
   * {@code s.charAt(i)} exactly as before, the byte lane reads
   * {@code b[i] & 0xFF} and abandons the lane on any byte at or above 0x80.
   * It is accepted only when it consumes the entire input, in which case
   * every byte was read below 0x80, each byte equals the char the String
   * lane would decode, and offsets coincide. Any high byte, any refusal,
   * or any trailing byte discards both the parse and its {@link
   * ManifestStorage} and replays on the untouched String lane with a fresh
   * storage, so invalid UTF-8 anywhere in the input (validated over the
   * whole prefix there, including an invalid tail after an early parse
   * error), the BOM refusal, trailing-input refusal, and every error
   * message and offset are preserved exactly, and no sharing state from
   * the abandoned attempt can leak into the replay. A successful lane
   * parse therefore needs no separate UTF-8 validation: consumption plus
   * the per-byte read prove ASCII-ness of the whole prefix. (See Note
   * [Manifest byte lane].)
   *
   * <p>Plain strings on the byte lane never materialize before sharing:
   * the scan computes the {@code String.hashCode} hash as it goes (it is
   * {@code shareSlice}'s hash, no second pass) and calls {@code
   * ManifestStorage.shareAsciiSlice(b, start, end, hash)} with the
   * already-ASCII-checked slice {@code b[start:end]} (end exclusive), so
   * a hit costs no copy and only a sharing miss materializes — the
   * sibling storage owns the cap, probe-budget, and length rules exactly
   * as for {@code shareSlice} (See Note [Manifest plain slices]). There
   * is intentionally no sharing table in this class.
   */
  private static final class Parser {
    /** Decoded text, or {@code null} on the byte lane. */
    private final String s;
    /** Raw bytes, or {@code null} on the String lane. */
    private final byte[] b;
    /** Cached length (W293): hot lanes compare against this field. */
    private final int n;
    private final int limit;
    int pos;
    private int depth;

    private final ManifestStorage storage;

    Parser(String s, int limit, ManifestStorage storage) {
      this.storage = storage;
      this.s = s;
      this.b = null;
      this.n = s.length();
      this.limit = limit;
    }

    /** Byte lane (See Note [Manifest byte lane]): {@code length} bytes at offset 0. */
    Parser(byte[] b, int length, int limit, ManifestStorage storage) {
      this.storage = storage;
      this.s = null;
      this.b = b;
      this.n = length;
      this.limit = limit;
    }

    /**
     * The one conditional dispatch (See Note [Manifest byte lane]): the
     * char at {@code i}, widened to {@code int}. On the byte lane a byte
     * at or above 0x80 abandons the lane; offsets are identical on both
     * lanes for every input the byte lane accepts.
     */
    private int at(int i) {
      if (b != null) {
        int v = b[i] & 0xFF;
        if (v >= 0x80) {
          throw FALLBACK;
        }
        return v;
      }
      return s.charAt(i);
    }

    private Refused refuse(String what) {
      return new Refused("V1.1: " + what + " at offset " + pos);
    }

    Object value() throws Refused {
      if (pos >= n) {
        throw refuse("unexpected end of input");
      }
      char c = (char) at(pos);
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
      for (int i = 0; i < word.length(); i++) {
        if (pos + i >= n || at(pos + i) != word.charAt(i)) {
          throw refuse("bad literal");
        }
      }
      pos += word.length();
      return v;
    }

    /**
     * W293 single pass: digits are accumulated while scanning instead of
     * by a second re-read loop. Accumulation saturates past ten digits
     * (already refused below, and ten digits always fit a {@code long}),
     * and the refusal checks keep their historical order — leading zero,
     * then fraction/exponent, then digit count, then the 2^31 bound — so
     * every verdict and offset is unchanged.
     */
    private Integer number() throws Refused {
      int start = pos;
      long acc = 0;
      int digits = 0;
      while (pos < n) {
        char c = (char) at(pos);
        if (c < '0' || c > '9') {
          break;
        }
        if (digits <= 10) {
          acc = acc * 10 + (c - '0');
        }
        digits++;
        pos++;
      }
      if (digits > 1 && at(start) == '0') {
        throw refuse("leading zero");
      }
      if (pos < n) {
        int c = at(pos);
        if (c == '.' || c == 'e' || c == 'E') {
          throw refuse("fraction or exponent");
        }
      }
      if (digits == 0 || digits > 10) {
        throw refuse("number out of range");
      }
      if (acc >= (1L << 31)) {
        throw refuse("number out of range");
      }
      return (int) acc;
    }

    private String string() throws Refused {
      pos++; // opening quote
      int start = pos;
      int end = start;
      int hash = 0;
      // Fast path: plain ASCII run with no escapes or controls ends at the
      // next quote; substring once instead of per-char StringBuilder churn.
      // On the byte lane every byte read here is already known < 0x80, and
      // the String.hashCode hash accumulates in the same pass (byte lane
      // only; the String lane keeps its historical scan unchanged).
      while (end < n) {
        char c = (char) at(end);
        if (c == '"') {
          pos = end + 1;
          // See Note [Manifest plain slices] and Note [Manifest byte lane].
          // Generic parsing copies as before; the byte lane hands the
          // storage the raw slice plus the scan hash, so a sharing hit
          // materializes nothing.
          if (b != null) {
            return storage.shareAsciiSlice(b, start, end, hash);
          }
          return storage == null ? s.substring(start, end) : storage.shareSlice(s, start, end);
        }
        if (c == '\\' || c < 0x20) {
          break;
        }
        if (b != null) {
          hash = 31 * hash + c;
        }
        end++;
      }
      StringBuilder sb = new StringBuilder(Math.max(16, end - start + 16));
      if (b != null) {
        for (int i = start; i < end; i++) {
          sb.append((char) b[i]);
        }
      } else {
        sb.append(s, start, end);
      }
      pos = end;
      String out = finishString(sb);
      return storage == null ? out : storage.share(out);
    }

    /**
     * Cold escape/control tail of {@link #string()} (See Note [Json cold
     * refusals]): entered only when the fast scan meets a backslash or a
     * control, so the hot scan stays small and allocation-free.
     */
    private String finishString(StringBuilder sb) throws Refused {
      while (true) {
        if (pos >= n) {
          throw refuse("unterminated string");
        }
        char c = (char) at(pos++);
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
        if (pos >= n) {
          throw refuse("unterminated escape");
        }
        char e = (char) at(pos++);
        if (e == '"' || e == '\\') {
          sb.append(e);
        } else if (e == 'u') {
          if (pos + 4 > n || at(pos) != '0' || at(pos + 1) != '0') {
            throw refuse("only \\u00xx escapes of control characters are canonical");
          }
          char h1 = (char) at(pos + 2);
          char h2 = (char) at(pos + 3);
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
        // W293: one read serves both separator arms (the old lane peeked
        // ',' then ']'). pos advances only on a matched separator, so the
        // refusal offset stays on the offending character as before.
        if (pos >= n) {
          throw refuse("expected ',' or ']'");
        }
        char sep = (char) at(pos);
        if (sep == ',') {
          pos++;
        } else if (sep == ']') {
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
      if (peek('}')) {
        pos++;
        depth--;
        return storage == null ? Collections.unmodifiableMap(new LinkedHashMap<>()) : Map.of();
      }
      // See Note [Manifest row scratch]. Only the manifest parser has
      // bounded depth. Keep the ordinary parser on its original map path.
      Object[] row = storage == null ? null : storage.rowAt(depth);
      Map<String, Object> m = row == null ? new LinkedHashMap<>(16) : null;
      int used = 0;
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
        Object member = value();
        if (m == null && used < row.length) {
          row[used++] = key;
          row[used++] = member;
        } else {
          if (m == null) {
            // Promote once. This map is private until the final wrapper.
            m = new LinkedHashMap<>(32);
            for (int i = 0; i < used; i += 2) {
              m.put((String) row[i], row[i + 1]);
            }
          }
          m.put(key, member);
        }
        // W293: one read serves both separator arms (see array()); pos
        // advances only on a match, keeping the refusal offset exact.
        if (pos >= n) {
          throw refuse("expected ',' or '}'");
        }
        char sep = (char) at(pos);
        if (sep == ',') {
          pos++;
        } else if (sep == '}') {
          pos++;
          depth--;
          return m == null ? storage.freezeRow(row, used) : Collections.unmodifiableMap(m);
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
      return pos < n && at(pos) == c;
    }
  }
}
