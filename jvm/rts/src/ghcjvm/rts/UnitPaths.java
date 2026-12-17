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
   * B3: shared lowercase hex digits for the {@code zx} escape (see {@link
   * #encodeUnit}). Hoisted out of the per-character encode so the hot
   * path avoids the {@code Character.forDigit} call pair per escaped
   * byte; the table is exact lowercase {@code %02x}.
   * See Note [B3 RTS Stack-Ops Inline Budget] in StackOverflowReportOps.
   */
  private static final char[] HEX = {
    '0', '1', '2', '3', '4', '5', '6', '7',
    '8', '9', 'a', 'b', 'c', 'd', 'e', 'f',
  };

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
        sb.append(HEX[(c >> 4) & 0xF]);
        sb.append(HEX[c & 0xF]);
      }
    }
    return sb.toString();
  }

  /** Internal class prefix for unit/module, matching the compiler's emission. */
  public static String modulePrefix(String unit, String module) {
    // W304: refuse malformed module names loudly instead of minting
    // trailing-slash / empty-segment internal names (or NPE on null).
    if (module == null || module.isEmpty()) {
      throw new IllegalArgumentException("invalid module identifier: " + module);
    }
    boolean segmentEmpty = true;
    for (int i = 0; i < module.length(); i++) {
      char c = module.charAt(i);
      if (c == '.') {
        if (segmentEmpty) {
          throw new IllegalArgumentException("invalid module identifier: " + module);
        }
        segmentEmpty = true;
        continue;
      }
      if (c < 0x20 || c > 0x7E || c == '/' || c == '\\' || c == ';' || c == '[' || c == ']') {
        throw new IllegalArgumentException("invalid module identifier: " + module);
      }
      segmentEmpty = false;
    }
    if (segmentEmpty) {
      throw new IllegalArgumentException("invalid module identifier: " + module);
    }
    // B3: one single-pass builder instead of the intermediate
    // dot-replaced copy plus two concat temporaries (byte-identical:
    // every '.' becomes '/', all other chars pass through).
    // See Note [B3 RTS Stack-Ops Inline Budget] in StackOverflowReportOps.
    String encoded = encodeUnit(unit);
    StringBuilder sb = new StringBuilder(3 + encoded.length() + 1 + module.length());
    sb.append("hs/");
    sb.append(encoded);
    sb.append('/');
    for (int i = 0; i < module.length(); i++) {
      char c = module.charAt(i);
      sb.append(c == '.' ? '/' : c);
    }
    return sb.toString();
  }
}
