// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

/**
 * Class-safe encoding for Haskell unit identifiers (Goal 0026 packaging).
 *
 * <p>Versioned GHC unit identifiers contain dots (for example
 * {@code pkg-core-0.1.0.0}), which are illegal in single JVM internal
 * class-path segments because {@code ClassDesc.ofInternalName} and
 * {@code AssembleExecutable} reject {@code .} in internal names. Hyphens
 * ({@code -}) are legal in JVMS §4.2.1 internal class names and are already
 * used by boot units ({@code ghc-internal}, {@code ghc-prim},
 * {@code ghc-bignum}). Every site that derives a class path from a unit
 * (compiler emission, the linker namespace check, executable assembly, and
 * plan owner checks) routes through {@link #encodeUnit} so versioned units
 * stay loadable while preserving existing hyphenated boot unit paths.
 *
 * <p>The encoding applies to printable ASCII unit identifiers
 * ({@code 0x20..0x7E}) only: {@code z} escapes to {@code zz}, {@code .} to
 * {@code zi}, {@code [A-Za-z0-9_-]} pass through unchanged, and any other
 * printable ASCII byte encodes as {@code zx} plus two lowercase hex digits
 * ({@code %02x}). Empty, control ({@code < 0x20}), and non-ASCII
 * ({@code > 0x7E}) unit identifiers are refused with
 * {@code IllegalArgumentException}. The encoding is injective on all
 * printable ASCII unit identifiers and is the identity on dot-free units
 * without {@code z}, preserving the hyphenated boot unit IDs {@code main},
 * {@code base}, {@code ghc-prim}, {@code ghc-bignum}, and
 * {@code ghc-internal}. The native-hs plan-model lowering operates on
 * simple dot-free unit identifiers where {@code encodeUnit} is the identity.
 */
public final class UnitPaths {
  private UnitPaths() {}

  /**
   * Encode a unit identifier to a string safe as a single class-path
   * segment (no dots or slashes).
   */
  public static String encodeUnit(String unit) {
    if (unit == null || unit.isEmpty()) {
      throw new IllegalArgumentException("invalid unit identifier: " + unit);
    }
    StringBuilder sb = new StringBuilder(unit.length() + 8);
    for (int i = 0; i < unit.length(); i++) {
      char c = unit.charAt(i);
      if (c < 0x20 || c > 0x7E) {
        throw new IllegalArgumentException("invalid unit identifier: " + unit);
      }
      if (c == 'z') {
        sb.append("zz");
      } else if (c == '.') {
        sb.append("zi");
      } else if ((c >= 'A' && c <= 'Z') || (c >= 'a' && c <= 'z')
          || (c >= '0' && c <= '9') || c == '_' || c == '-') {
        sb.append(c);
      } else {
        sb.append('z');
        sb.append('x');
        sb.append(Character.forDigit((c >> 4) & 0xF, 16));
        sb.append(Character.forDigit(c & 0xF, 16));
      }
    }
    return sb.toString();
  }

  /** Internal class prefix for unit/module, matching the compiler's emission. */
  public static String modulePrefix(String unit, String module) {
    return "hs/" + encodeUnit(unit) + "/" + module.replace('.', '/');
  }
}
