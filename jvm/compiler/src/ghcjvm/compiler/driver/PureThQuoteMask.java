// SPDX-License-Identifier: Apache-2.0
package ghcjvm.compiler.driver;

import java.util.List;
import java.util.Objects;

/**
 * Masks quotation bodies and type/class declaration binders that can
 * never execute at compile time, so the {@link PureThPhaseHook}
 * banned-table scan only sees regions the oracle actually evaluates
 * while expanding splices.
 *
 * <p>Quotation payloads ({@code [| |]}, {@code [e| |]}, {@code [d|
 * |]}, {@code [t| |]}, {@code [p| |]}, {@code [|| ||]}) are data:
 * elaborating a quotation never runs the quoted code, so a banned
 * token inside the payload (a {@code sizeOf} call the generated
 * program runs, a locally declared {@code Storable} class named in a
 * declaration quote) cannot perform a compile-time effect. Nested
 * executable positions stay verbatim -- balanced {@code $(...)} /
 * {@code $$(...)} payloads, single-dollar {@code $name} splices, and
 * nested quasi-quote openers -- so a spliced {@code runIO} hidden
 * inside a quotation still fails closed, and an unknown quoter nested
 * in a quotation still reports by name.
 *
 * <p>Likewise a bound name in {@code class} / {@code data} / {@code
 * newtype} / {@code type} (or {@code data family} / {@code type
 * family}) position is a binding occurrence, never an effect, so the
 * binder itself is blanked while every use stays visible. {@code data
 * instance} / {@code type instance} bind nothing and are skipped.
 *
 * <p>Delimiters stay visible and newlines are preserved, so the
 * empty-splice and unclosed-quasiquote checks keep their exact
 * verdicts and line structure never shifts. An unclosed quotation or
 * splice bails visible instead of masked (fail closed, never admit).
 * Runs on the already lexeme-masked gate text -- comments, strings,
 * character literals, and named quasi-quote bodies are already blank
 * there -- never on the raw source, so sibling discovery and unit
 * cache keys are untouched. See Note [PureTH Slice 3 splice shapes]
 * and Note [PureTH Slice 11 comment-aware CPP, token pasting, and
 * expansion budgets] in {@code GhcJvm.Frontend.PureThSplice}.
 */
final class PureThQuoteMask {
  private PureThQuoteMask() {}

  /**
   * Blanks inert quotation bodies and declaration binders in {@code
   * gate}. The same input always yields the same output; inputs
   * without quotations or binders pass through byte-identical.
   */
  static String maskInertQuoteRegions(String gate) {
    Objects.requireNonNull(gate, "gate");
    return maskDeclarationBinders(maskQuoteBodies(gate));
  }

  /**
   * Blanks quotation-body regions, keeping nested executable splices
   * verbatim. Top-level text copies through; only bracket-kind bodies
   * are blanked (named quasi-quote bodies are already blank in the
   * gate text and their openers stay untouched here).
   */
  static String maskQuoteBodies(String gate) {
    Objects.requireNonNull(gate, "gate");
    StringBuilder out = new StringBuilder(gate.length());
    blankQuotesInto(gate, 0, gate.length(), out);
    return out.toString();
  }

  /** Copies a region with top-level quotation bodies blanked. */
  private static void blankQuotesInto(String gate, int at, int end, StringBuilder out) {
    int i = at;
    while (i < end) {
      String open = quoteKindOpenAt(gate, i, end);
      if (open == null) {
        out.append(gate.charAt(i));
        i++;
        continue;
      }
      String closer = open.equals("[||") ? "||]" : "|]";
      StringBuilder body = new StringBuilder();
      int after = blankQuoteBodyInto(gate, i + open.length(), end, closer, body);
      if (after < 0) {
        // Unclosed: leave the opener and everything after visible so
        // the unclosed-quasiquote check still fires (fail closed).
        out.append(gate, i, end);
        return;
      }
      out.append(open).append(body).append(closer);
      i = after;
    }
  }

  /**
   * Blanks one quotation body up to (and past) {@code closer} into
   * {@code body}; returns the index just past {@code closer}, or
   * {@code -1} when no closer follows. Nested {@code $(...)}, {@code
   * $$(...)}, and {@code $name} splices execute at compile time and
   * are copied verbatim; nested quotation brackets recurse; a nested
   * named quasi-quote opener stays visible (its refusal reports by
   * name) while its body keeps blanking as data; everything else is
   * quoted code and is blanked with newlines preserved.
   */
  private static int blankQuoteBodyInto(
      String gate, int at, int end, String closer, StringBuilder body) {
    int i = at;
    while (i < end) {
      if (gate.startsWith(closer, i)) {
        body.append(closer);
        return i + closer.length();
      }
      char c = gate.charAt(i);
      if (c == '$' && i + 1 < end && gate.charAt(i + 1) == '(') {
        int after = copyBalancedSplice(gate, i, end, body);
        if (after < 0) {
          return -1;
        }
        i = after;
        continue;
      }
      if (c == '$' && i + 2 < end && gate.charAt(i + 1) == '$'
          && gate.charAt(i + 2) == '(') {
        int after = copyBalancedSplice(gate, i, end, body);
        if (after < 0) {
          return -1;
        }
        i = after;
        continue;
      }
      if (c == '$' && i + 1 < end && isSpliceNameStart(gate.charAt(i + 1))) {
        int j = i + 1;
        body.append('$');
        while (j < end && isSpliceNameChar(gate.charAt(j))) {
          body.append(gate.charAt(j));
          j++;
        }
        i = j;
        continue;
      }
      String open = quoteKindOpenAt(gate, i, end);
      if (open != null) {
        String nestedCloser = open.equals("[||") ? "||]" : "|]";
        StringBuilder nested = new StringBuilder();
        int after = blankQuoteBodyInto(gate, i + open.length(), end, nestedCloser, nested);
        if (after < 0) {
          return -1;
        }
        body.append(open).append(nested);
        i = after;
        continue;
      }
      String named = namedQuoterOpenAt(gate, i, end);
      if (named != null) {
        // The quoter still reports by name; its body is data.
        body.append(named);
        i += named.length();
        continue;
      }
      body.append(c == '\n' ? '\n' : ' ');
      i++;
    }
    return -1;
  }

  /**
   * Copies a balanced {@code $(...)} / {@code $$(...)} splice opening
   * at {@code at} verbatim into {@code out}; returns the index just
   * past the balancing close paren, or {@code -1} when unbalanced
   * (the caller leaves the region visible: fail closed). Runs on
   * lexeme-masked text, so parentheses in strings, comments, and
   * character literals are already blank and never unbalance the
   * scan.
   */
  private static int copyBalancedSplice(String gate, int at, int end, StringBuilder out) {
    int depth = 0;
    int i = at;
    while (i < end) {
      char c = gate.charAt(i);
      out.append(c);
      i++;
      if (c == '(') {
        depth++;
      } else if (c == ')') {
        depth--;
        if (depth == 0) {
          return i;
        }
      }
    }
    return -1;
  }

  /**
   * The bracket-kind quotation opener at {@code at} ({@code [|},
   * {@code [e|}, {@code [d|}, {@code [t|}, {@code [p|}, {@code [||}),
   * or null. Named quasi-quoters are not bracket kinds: their bodies
   * are already blank in the gate text.
   */
  private static String quoteKindOpenAt(String gate, int at, int end) {
    if (at + 1 >= end || gate.charAt(at) != '[') {
      return null;
    }
    if (gate.charAt(at + 1) == '|') {
      if (at + 2 < end && gate.charAt(at + 2) == '|') {
        return "[||";
      }
      return "[|";
    }
    if (at + 2 < end && gate.charAt(at + 2) == '|'
        && (gate.charAt(at + 1) == 'e'
            || gate.charAt(at + 1) == 'd'
            || gate.charAt(at + 1) == 't'
            || gate.charAt(at + 1) == 'p')) {
      return gate.substring(at, at + 3);
    }
    return null;
  }

  /**
   * The named quasi-quote opener at {@code at} ({@code [name|},
   * quote kinds excluded), or null.
   */
  private static String namedQuoterOpenAt(String gate, int at, int end) {
    int j = at + 1;
    if (at >= end || gate.charAt(at) != '[' || j >= end
        || !isQuoterHead(gate.charAt(j))) {
      return null;
    }
    int k = j + 1;
    while (k < end && isQuoterTail(gate.charAt(k))) {
      k++;
    }
    if (k >= end || gate.charAt(k) != '|') {
      return null;
    }
    String name = gate.substring(j, k);
    if (name.equals("e") || name.equals("d") || name.equals("t") || name.equals("p")) {
      return null;
    }
    return gate.substring(at, k + 1);
  }

  /** Quasi-quoter name head characters (mirrors the phase hook). */
  private static boolean isQuoterHead(char c) {
    return (c >= 'a' && c <= 'z') || (c >= 'A' && c <= 'Z');
  }

  /** Quasi-quoter name tail characters (mirrors the phase hook). */
  private static boolean isQuoterTail(char c) {
    return isQuoterHead(c) || (c >= '0' && c <= '9') || c == '_' || c == '\'';
  }

  /** First character of a single-dollar splice name. */
  private static boolean isSpliceNameStart(char c) {
    return (c >= 'a' && c <= 'z') || (c >= 'A' && c <= 'Z') || c == '_';
  }

  /** Continuation character of a single-dollar splice name. */
  private static boolean isSpliceNameChar(char c) {
    return isSpliceNameStart(c) || (c >= '0' && c <= '9') || c == '\'';
  }

  /** Horizontal blank characters (newlines delimit binder lines). */
  private static boolean isGateBlank(char c) {
    return c == ' ' || c == '\t' || c == '\r';
  }

  /**
   * Blanks type/class declaration binders: a name bound by {@code
   * class}, {@code data}, {@code newtype}, {@code type}, {@code data
   * family}, or {@code type family} is a binding occurrence, never an
   * effect. Only the binder on the declaration line is blanked; every
   * use stays visible.
   */
  static String maskDeclarationBinders(String gate) {
    Objects.requireNonNull(gate, "gate");
    StringBuilder out = new StringBuilder(gate.length());
    int i = 0;
    int n = gate.length();
    while (i < n) {
      int lineEnd = gate.indexOf('\n', i);
      int stop = lineEnd < 0 ? n : lineEnd;
      maskBinderOnLine(gate, i, stop, out);
      if (lineEnd >= 0) {
        out.append('\n');
        i = lineEnd + 1;
      } else {
        i = n;
      }
    }
    return out.toString();
  }

  /** Blanks the declaration binder on one line, if any. */
  private static void maskBinderOnLine(String gate, int at, int stop, StringBuilder out) {
    int i = at;
    while (i < stop && isGateBlank(gate.charAt(i))) {
      i++;
    }
    String keyword = binderKeywordAt(gate, i, stop);
    if (keyword == null) {
      out.append(gate, at, stop);
      return;
    }
    int j = skipBlanksTo(gate, i + keyword.length(), stop);
    if (keyword.equals("data") || keyword.equals("type")) {
      // data family / type family bind; data instance / type
      // instance do not. The word comparison runs in place (no
      // per-line substring copy); see the B-B3 marker above.
      if (wordEqualsAt(gate, j, stop, "instance")) {
        out.append(gate, at, stop);
        return;
      }
      if (wordEqualsAt(gate, j, stop, "family")) {
        j = skipWordAndBlanks(gate, j, stop, "family");
      }
    }
    int nameAt = skipBlanksTo(gate, j, stop);
    if (nameAt >= stop || !isSpliceNameStart(gate.charAt(nameAt))) {
      out.append(gate, at, stop);
      return;
    }
    int nameEnd = nameAt;
    while (nameEnd < stop && isSpliceNameChar(gate.charAt(nameEnd))) {
      nameEnd++;
    }
    out.append(gate, at, nameAt);
    for (int k = nameAt; k < nameEnd; k++) {
      out.append(' ');
    }
    out.append(gate, nameEnd, stop);
  }

  /**
   * B-B3 single-pass binder keywords: one shared keyword list instead
   * of a fresh four-element list per source line. The matched keyword
   * is unchanged.
   */
  private static final List<String> BINDER_KEYWORDS =
      List.of("class", "data", "newtype", "type");

  /** Declaration-binder keywords handled here. */
  private static String binderKeywordAt(String gate, int at, int stop) {
    for (String keyword : BINDER_KEYWORDS) {
      if (gate.startsWith(keyword, at) && at + keyword.length() <= stop
          && (at + keyword.length() == stop
              || !isSpliceNameChar(gate.charAt(at + keyword.length())))) {
        return keyword;
      }
    }
    return null;
  }

  /**
   * Whether the identifier word opening at or after {@code at}
   * (blanks skipped) spells {@code want}. Compares in place: no
   * substring copy per line. See the B-B3 marker above.
   */
  private static boolean wordEqualsAt(String gate, int at, int stop, String want) {
    int j = skipBlanksTo(gate, at, stop);
    if (j + want.length() > stop) {
      return false;
    }
    for (int k = 0; k < want.length(); k++) {
      if (gate.charAt(j + k) != want.charAt(k)) {
        return false;
      }
    }
    int end = j + want.length();
    return end == stop || !isSpliceNameChar(gate.charAt(end));
  }

  /** Index after blanks starting at {@code at}. */
  private static int skipBlanksTo(String gate, int at, int stop) {
    int j = at;
    while (j < stop && isGateBlank(gate.charAt(j))) {
      j++;
    }
    return j;
  }

  /** Index just past {@code word} (opening after blanks at {@code at}) and blanks. */
  private static int skipWordAndBlanks(String gate, int at, int stop, String word) {
    int j = skipBlanksTo(gate, at, stop);
    j += word.length();
    return skipBlanksTo(gate, j, stop);
  }
}
