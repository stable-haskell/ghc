// SPDX-License-Identifier: Apache-2.0
package ghcjvm.compiler.ir;

import java.nio.charset.StandardCharsets;
import java.util.Objects;

/**
 * Frozen T1 text transport for IR v0 (ADR 0025, Amendment T1).
 *
 * <p>The ONE concrete transport producers and consumers depend on: a
 * single-line ASCII S-expression, total length at most 4096 bytes, no tabs
 * or newlines:
 *
 * <pre>
 * transport := "(irv0 0 " name " " node {" " node} ")"
 * node      := "(param " uint ")"
 *            | "(const " int64 ")"
 *            | "(add " uint " " uint ")"
 * name      := [A-Za-z_$][A-Za-z0-9_$]*   (1 to 64 chars)
 * uint      := 0 | [1-9][0-9]*            (value at most 63)
 * int64     := -?(0 | [1-9][0-9]*)        (value in [-2^63, 2^63-1])
 * </pre>
 *
 * <p>Exactly one space between tokens. Nodes define indices 0..n-1 in
 * order; at most 64 nodes. Decoding goes through the {@link IrV0}
 * builder, so every builder refusal (R3/R5/R6/R7/R8/R9/R11/R13/R14)
 * applies after a successful parse. This parser is refusal-first and
 * fail-closed: every T1 refusal class and every builder refusal surfaces
 * as {@link IrV0.Refused}, including internal inconsistencies (never a
 * raw index, format, or null exception).
 *
 * <p>T1 refusal classes (one per malformed shape): over-4096 bytes,
 * non-ASCII bytes, wrong head or version token (head is literally
 * {@code (irv0 0 }), bad name, unknown node head, bad {@code uint} /
 * {@code int64} syntax or range, wrong spacing, empty node list,
 * trailing bytes, more than 64 nodes. No byte serialization is frozen;
 * this text form is the only frozen transport, so this class offers no
 * byte codec.
 */
public final class IrTransport {
  private IrTransport() {}

  /** Literal head: {@code (irv0 0 } including the trailing space. */
  public static final String HEAD = "(irv0 0 ";

  /** Maximum transport length in bytes. */
  public static final int MAX_BYTES = 4096;

  /** Maximum nodes per transport; matches {@link IrV0#MAX_NODES}. */
  public static final int MAX_NODES = 64;

  /** Maximum name length in chars. */
  public static final int MAX_NAME = 64;

  /** The frozen example: {@code plusOne} as raw-{@code Int#} worker. */
  public static final String EXAMPLE = "(irv0 0 plusOne (param 0) (const 1) (add 0 1))";

  /**
   * Parses one T1 transport string into a finished {@link IrV0.IrFunc}.
   * The root is the last node. Every refusal throws
   * {@link IrV0.Refused}.
   */
  public static IrV0.IrFunc parse(String text) {
    try {
      return parseInner(text);
    } catch (IrV0.Refused r) {
      throw r;
    } catch (RuntimeException e) {
      throw new IrV0.Refused("T1 internal refusal: " + e);
    }
  }

  private static IrV0.IrFunc parseInner(String text) {
    if (text == null) {
      throw new IrV0.Refused("T1 null transport");
    }
    if (text.getBytes(StandardCharsets.UTF_8).length > MAX_BYTES) {
      throw new IrV0.Refused("T1 over-4096 bytes");
    }
    for (int i = 0; i < text.length(); i++) {
      char c = text.charAt(i);
      if (c > 127) {
        throw new IrV0.Refused("T1 non-ASCII byte at char " + i);
      }
      if (c <= 31 || c == 127) {
        throw new IrV0.Refused("T1 control byte (tabs/newlines forbidden) at char " + i);
      }
    }
    if (!text.startsWith(HEAD)) {
      if (text.startsWith("(irv0 ") && text.length() > 6 && Character.isDigit(text.charAt(6))) {
        throw new IrV0.Refused("T1 wrong version token (want `(irv0 0 `)");
      }
      if (text.startsWith("(irv0 ") && text.length() > 6 && text.charAt(6) == ' ') {
        throw new IrV0.Refused("T1 wrong spacing in head");
      }
      throw new IrV0.Refused("T1 wrong head (want literally `(irv0 0 `)");
    }
    int pos = HEAD.length();
    int nameStart = pos;
    if (pos < text.length() && !isNameStart(text.charAt(pos))) {
      throw new IrV0.Refused("T1 bad name");
    }
    while (pos < text.length() && isNamePart(text.charAt(pos))) {
      pos++;
    }
    String name = text.substring(nameStart, pos);
    if (name.isEmpty() || name.length() > MAX_NAME) {
      throw new IrV0.Refused("T1 bad name (1..64 chars)");
    }
    if (pos >= text.length()) {
      throw new IrV0.Refused("T1 truncated after name");
    }
    char afterName = text.charAt(pos);
    if (afterName == ')') {
      throw new IrV0.Refused("T1 empty node list");
    }
    if (afterName != ' ') {
      if (afterName == '(') {
        throw new IrV0.Refused("T1 wrong spacing (one space between name and first node)");
      }
      throw new IrV0.Refused("T1 bad name terminator");
    }
    pos++;
    IrV0.Builder b = new IrV0.Builder();
    int nodes = 0;
    if (pos < text.length() && text.charAt(pos) == ')') {
      throw new IrV0.Refused("T1 empty node list");
    }
    while (true) {
      if (nodes >= MAX_NODES) {
        throw new IrV0.Refused("T1 more than 64 nodes");
      }
      pos = parseNode(text, pos, b);
      nodes++;
      if (pos >= text.length()) {
        throw new IrV0.Refused("T1 truncated after node " + (nodes - 1));
      }
      char sep = text.charAt(pos);
      if (sep == ' ') {
        pos++;
        if (pos >= text.length()) {
          throw new IrV0.Refused("T1 trailing space");
        }
        if (text.charAt(pos) == ' ' || text.charAt(pos) == ')') {
          throw new IrV0.Refused("T1 wrong spacing between nodes");
        }
      } else if (sep == ')') {
        pos++;
        if (pos != text.length()) {
          throw new IrV0.Refused("T1 trailing bytes after `)`");
        }
        break;
      } else {
        throw new IrV0.Refused("T1 wrong spacing after node " + (nodes - 1));
      }
    }
    // Builder re-enforces R3/R5/R6/R7/R8/R9/R11/R13 on finish; the root
    // is the last node (typed I64 result local by construction).
    return b.finish(name, nodes - 1);
  }

  /**
   * Parses one node at {@code pos} (which must be {@code '('}), feeds it
   * to the builder in index order (so forward references hit R5), and
   * returns the position just past the node's closing {@code ')'}.
   */
  private static int parseNode(String text, int pos, IrV0.Builder b) {
    if (pos >= text.length() || text.charAt(pos) != '(') {
      throw new IrV0.Refused("T1 wrong spacing (expected `(` for node)");
    }
    if (text.startsWith("(param ", pos)) {
      int p = pos + "(param ".length();
      int[] r = scanUint(text, p);
      expectByte(text, r[0], ')', "T1 bad param arity");
      b.param(r[1]);
      return r[0] + 1;
    }
    if (text.startsWith("(const ", pos)) {
      int p = pos + "(const ".length();
      int[] r = new int[1];
      long v = scanInt64(text, p, r);
      expectByte(text, r[0], ')', "T1 bad const arity");
      b.constI64(v);
      return r[0] + 1;
    }
    if (text.startsWith("(add ", pos)) {
      int p = pos + "(add ".length();
      int[] r1 = scanUint(text, p);
      expectByte(text, r1[0], ' ', "T1 bad add arity");
      int[] r2 = scanUint(text, r1[0] + 1);
      expectByte(text, r2[0], ')', "T1 bad add arity");
      b.primAddInt(r1[1], r2[1]);
      return r2[0] + 1;
    }
    if (text.startsWith("(", pos)) {
      throw new IrV0.Refused("T1 unknown node head at node char " + pos);
    }
    throw new IrV0.Refused("T1 wrong spacing (expected node at char " + pos + ")");
  }

  /**
   * Scans a {@code uint} at {@code pos}. Returns
   * {@code [endPos, value]}. Every malformed shape throws
   * {@link IrV0.Refused} (syntax or range).
   */
  private static int[] scanUint(String text, int pos) {
    int p = pos;
    while (p < text.length() && isDigit(text.charAt(p))) {
      p++;
    }
    String tok = p > pos ? text.substring(pos, p) : "";
    if (tok.isEmpty()) {
      throw new IrV0.Refused("T1 bad uint syntax at char " + pos);
    }
    if (tok.length() > 1 && tok.charAt(0) == '0') {
      throw new IrV0.Refused("T1 bad uint syntax (leading zero) `" + tok + "`");
    }
    if (tok.length() > 2) {
      throw new IrV0.Refused("T1 uint out of range (at most 63) `" + tok + "`");
    }
    int v = 0;
    for (int i = 0; i < tok.length(); i++) {
      v = v * 10 + (tok.charAt(i) - '0');
    }
    if (v > 63) {
      throw new IrV0.Refused("T1 uint out of range (at most 63) `" + tok + "`");
    }
    return new int[] {p, v};
  }

  /**
   * Scans an {@code int64} at {@code pos}, storing the end position in
   * {@code end[0]} and returning the value. Every malformed shape throws
   * {@link IrV0.Refused} (syntax or range).
   */
  private static long scanInt64(String text, int pos, int[] end) {
    Objects.requireNonNull(end, "end");
    int p = pos;
    boolean neg = false;
    if (p < text.length() && text.charAt(p) == '-') {
      neg = true;
      p++;
    } else if (p < text.length() && text.charAt(p) == '+') {
      throw new IrV0.Refused("T1 bad int64 syntax (no `+`) at char " + pos);
    }
    int digits = p;
    while (p < text.length() && isDigit(text.charAt(p))) {
      p++;
    }
    String tok = p > digits ? text.substring(digits, p) : "";
    if (tok.isEmpty()) {
      throw new IrV0.Refused("T1 bad int64 syntax at char " + pos);
    }
    if (tok.length() > 1 && tok.charAt(0) == '0') {
      throw new IrV0.Refused("T1 bad int64 syntax (leading zero) `" + tok + "`");
    }
    String full = neg ? "-" + tok : tok;
    try {
      long v = Long.parseLong(full);
      end[0] = p;
      return v;
    } catch (NumberFormatException e) {
      throw new IrV0.Refused("T1 int64 out of range `" + full + "`");
    }
  }

  private static void expectByte(String text, int pos, char want, String what) {
    if (pos >= text.length() || text.charAt(pos) != want) {
      throw new IrV0.Refused(what + " at char " + pos);
    }
  }

  private static boolean isDigit(char c) {
    return c >= '0' && c <= '9';
  }

  private static boolean isNameStart(char c) {
    return c >= 'A' && c <= 'Z'
        || c >= 'a' && c <= 'z'
        || c == '_' || c == '$';
  }

  private static boolean isNamePart(char c) {
    return isNameStart(c) || isDigit(c);
  }
}
