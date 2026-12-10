// SPDX-License-Identifier: Apache-2.0
package ghcjvm.compiler;

/**
 * Package/unit path flag classification for the standalone driver
 * (w276-s4c): the joined-{@code Prefix} package spellings stock GHC
 * 9.14 accepts (verified against stock {@code ghc -c}) and the
 * longest-match split of a joined token into its flag/value pair.
 * {@code -unit}/{@code -unit-id}/{@code -this-component-id} are
 * deliberately absent: stock refuses their joined forms.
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
}
