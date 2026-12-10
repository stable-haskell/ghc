// SPDX-License-Identifier: Apache-2.0
package ghcjvm.compiler;

/**
 * Native-asset flag classification for the standalone driver
 * (w276-s4c): C-preprocessor/compiler include shapes ({@code -I}/
 * {@code -L} Prefix flags, {@code -optc}/{@code -optP}/... bare
 * prefixes) as stock GHC 9.14 parses them. A bare {@code -I} is a
 * missing-argument error and never consumes the next token; an
 * empty-{@code =} opt spelling ({@code -optc=}) consumes the next
 * token exactly like stock GHC's empty-eq lane.
 */
public final class NativeAssets {
  private NativeAssets() {}

  /** Bare {@code -opt*} prefixes (the {@code ghc --show-options} table): only these exact tokens consume a separate value token. */
  public static final java.util.Set<String> BARE_OPT_PREFIXES =
      java.util.Set.of(
          "-optc", "-optP", "-optlc", "-optl", "-optF", "-opta", "-opti",
          "-optCmmP", "-optlm", "-optlo", "-optlas", "-optL", "-optJSP",
          "-optcxx", "-optwindres");

  /** True when {@code token} is an exact bare {@code -opt*} prefix consuming a separate value. */
  public static boolean isBareOptPrefix(String token) {
    return BARE_OPT_PREFIXES.contains(token);
  }

  /** The bare opt prefix of an empty-eq spelling ({@code -optc=}), or {@code null} for every other shape. */
  public static String emptyEqOptPrefix(String token) {
    if (token.length() > 1 && token.endsWith("=")
        && BARE_OPT_PREFIXES.contains(token.substring(0, token.length() - 1))) {
      return token.substring(0, token.length() - 1);
    }
    return null;
  }

  /** True for a bare {@code -I}/{@code -L} Prefix include flag (missing argument in stock GHC). */
  public static boolean isBarePrefixInclude(String token) {
    return token.equals("-I") || token.equals("-L");
  }

  /** True for an empty-eq include spelling ({@code -I=}/{@code -L=}), which stock GHC refuses as missing argument. */
  public static boolean isEmptyEqPrefixInclude(String token) {
    return token.equals("-I=") || token.equals("-L=");
  }

  /**
   * The directory of a joined Prefix include spelling ({@code -I<dir>}
   * or {@code -I=<dir>}, both accepted by stock GHC 9.14), or
   * {@code null} for every other shape. A bare {@code -I} and the
   * empty-eq {@code -I=} are missing-argument shapes and name no
   * directory, so they never discover an asset.
   */
  public static String includeDirOf(String token) {
    if (token == null || !token.startsWith("-I") || token.length() <= 2) {
      return null;
    }
    String rest = token.substring(2);
    if (rest.startsWith("=")) {
      rest = rest.substring(1);
    }
    return rest.isEmpty() ? null : rest;
  }

  /**
   * True for a native companion spelling (a {@code .c} helper source or
   * a {@code .h} header copied beside the test {@code .hs}): the only
   * non-Haskell operands the driver stages through {@code -I} roots.
   * Every other suffix fails closed exactly like an unresolved operand.
   */
  public static boolean isNativeAssetSpelling(String spelling) {
    return spelling != null
        && (spelling.endsWith(".c") || spelling.endsWith(".h"));
  }
}
