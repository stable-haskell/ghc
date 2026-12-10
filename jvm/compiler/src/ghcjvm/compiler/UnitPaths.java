// SPDX-License-Identifier: Apache-2.0
package ghcjvm.compiler;

/**
 * Package/unit path flag classification for the standalone driver
 * (w276-s4c): the joined-{@code Prefix} package spellings stock GHC
 * 9.14 accepts (verified against stock {@code ghc -c}) and the
 * longest-match split of a joined token into its flag/value pair.
 * {@code -unit-id}/{@code -this-component-id} are deliberately absent
 * from the Prefix list: stock refuses their joined forms
 * ({@code -this-unit-id} joined/{@code =} forms are resolved by
 * {@link #resolveThisUnitId} instead, verified against stock
 * {@code ghc --print-libdir}).
 *
 * <p>w277-s4c adds nested {@code @response} file expansion (stock GHC
 * expands {@code @file} tokens before flag parsing, recursively, with
 * whitespace/quote/backslash tokenisation) and last-wins
 * {@code -this-unit-id} resolution across separate, joined, and
 * {@code =} spellings. Where stock panics on a missing/cyclic/bare
 * {@code @} token, expansion here fails closed deterministically.
 */
public final class UnitPaths {
  private UnitPaths() {}

  /** Longest flags first, so {@code -package-idfoo} splits at {@code -package-id}, never at {@code -package}. */
  public static final java.util.List<String> PREFIX_PACKAGE_FLAGS =
      java.util.List.of(
          "-package-id", "-package-db", "-package-env", "-package-conf",
          "-plugin-package-id", "-this-package-name", "-this-unit-id",
          "-base-unit-id", "-plugin-package", "-package-name",
          "-hide-package", "-ignore-package", "-distrust", "-package",
          "-trust");

  /** The joined Prefix package flag heading {@code arg}, or {@code null} when none matches. */
  public static String prefixFlag(String arg) {
    for (String flag : PREFIX_PACKAGE_FLAGS) {
      if (arg.startsWith(flag) && arg.length() > flag.length()) {
        return flag;
      }
    }
    return null;
  }

  /** Maximum nested @response expansion depth; cycles fail before this. */
  public static final int MAX_RESPONSE_DEPTH = 32;

  /**
   * Expand every {@code @file} token in {@code argv} (relative to
   * {@code cwd}; nested tokens relative to the containing file's
   * directory), recursively. {@code @@x} yields the literal token
   * {@code @x}. Missing files raise {@link java.io.IOException};
   * bare {@code @}, cycles, excess depth, and unterminated quotes
   * raise {@link IllegalArgumentException} — never a hang or panic.
   */
  public static java.util.List<String> expandResponseFiles(
      java.util.List<String> argv, java.nio.file.Path cwd) throws java.io.IOException {
    java.util.List<String> out = new java.util.ArrayList<>();
    expand(argv, cwd, new java.util.ArrayDeque<>(), out);
    return out;
  }

  private static void expand(
      java.util.List<String> tokens,
      java.nio.file.Path base,
      java.util.ArrayDeque<java.nio.file.Path> stack,
      java.util.List<String> out)
      throws java.io.IOException {
    for (String token : tokens) {
      if (token.startsWith("@@")) {
        out.add(token.substring(1));
        continue;
      }
      if (!token.startsWith("@")) {
        out.add(token);
        continue;
      }
      if (token.length() == 1) {
        throw new IllegalArgumentException("bad response file @: empty file name");
      }
      String name = token.substring(1);
      java.nio.file.Path real;
      try {
        real = base.resolve(name).toRealPath();
      } catch (java.io.IOException e) {
        throw new java.io.IOException("response file not found: " + name, e);
      }
      if (stack.contains(real)) {
        throw new IllegalArgumentException("response file cycle: " + name);
      }
      if (stack.size() >= MAX_RESPONSE_DEPTH) {
        throw new IllegalArgumentException("response file nesting too deep: " + name);
      }
      java.util.List<String> inner =
          tokenize(java.nio.file.Files.readString(real, java.nio.charset.StandardCharsets.UTF_8), name);
      stack.push(real);
      try {
        expand(inner, real.getParent(), stack, out);
      } finally {
        stack.pop();
      }
    }
  }

  // Response-file tokenisation: whitespace (incl. CR/LF) separates;
  // single/double quotes group literally (backslash escapes the next
  // char outside single quotes); adjacent quoted/unquoted text joins.
  private static java.util.List<String> tokenize(String text, String name) {
    java.util.List<String> tokens = new java.util.ArrayList<>();
    StringBuilder cur = new StringBuilder();
    boolean inToken = false;
    char quote = 0;
    for (int i = 0; i < text.length(); i++) {
      char c = text.charAt(i);
      if (quote != 0) {
        if (c == quote) {
          quote = 0;
        } else if (c == '\\' && quote == '"' && i + 1 < text.length()) {
          cur.append(text.charAt(++i));
        } else {
          cur.append(c);
        }
        continue;
      }
      if (c == '\'' || c == '"') {
        quote = c;
        inToken = true;
      } else if (c == '\\' && i + 1 < text.length()) {
        cur.append(text.charAt(++i));
        inToken = true;
      } else if (Character.isWhitespace(c)) {
        if (inToken) {
          tokens.add(cur.toString());
          cur.setLength(0);
          inToken = false;
        }
      } else {
        cur.append(c);
        inToken = true;
      }
    }
    if (quote != 0) {
      throw new IllegalArgumentException("unterminated quote in response file: " + name);
    }
    if (inToken) {
      tokens.add(cur.toString());
    }
    return tokens;
  }

  /**
   * Last-wins {@code -this-unit-id} value across separate
   * ({@code -this-unit-id foo}), joined ({@code -this-unit-idfoo}),
   * and {@code =} ({@code -this-unit-id=foo}) spellings, or
   * {@code null} when no spelling carries a value (a trailing bare
   * separate spelling carries none, matching stock
   * {@code --print-libdir} still printing after it).
   */
  public static String resolveThisUnitId(java.util.List<String> argv) {
    String result = null;
    for (int i = 0; i < argv.size(); i++) {
      String arg = argv.get(i);
      if (arg.equals("-this-unit-id")) {
        if (i + 1 < argv.size()) {
          result = argv.get(++i);
        }
      } else if (arg.startsWith("-this-unit-id=")) {
        result = arg.substring("-this-unit-id=".length());
      } else if ("-this-unit-id".equals(prefixFlag(arg))) {
        String value = arg.substring("-this-unit-id".length());
        result = value.startsWith("=") ? value.substring(1) : value;
      }
    }
    return result;
  }
}
