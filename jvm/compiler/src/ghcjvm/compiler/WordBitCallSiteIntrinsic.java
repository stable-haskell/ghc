// SPDX-License-Identifier: Apache-2.0
package ghcjvm.compiler;

/**
 * Wave 32D Pillar 2: call-site classification for total unary
 * bit-manipulation functions in {@code ghc-internal:GHC.Internal.Word}.
 *
 * <p>This class owns the operator tables only (names, opcodes, lanes);
 * bytecode emission lives in {@link Codegen}, which alone can reach its
 * private frame and register helpers.
 *
 * <p>Two families, both saturated unary with a single lifted argument:
 * same-box ({@code Con.W1} in, {@code Con.W1} out, reusing the input box's
 * info so no constructor descriptor is needed) and int-returning ({@code
 * Con.W1} in, {@code I#} {@code Con.W1} out, requiring the {@code I#}
 * descriptor). Every {@code Word64}/{@code Word}/{@code Word32}/{@code
 * Word16} value is a single-constructor box, so the payload is always a
 * plain {@code long} and the Java reference formulas below are bit-for-bit
 * identical to native GHC on all 64-bit edge values.
 */
final class WordBitCallSiteIntrinsic {
  private WordBitCallSiteIntrinsic() {}

  static final String UNIT = "ghc-internal";
  static final String MODULE = "GHC.Internal.Word";

  /** Kill switch: {@code -Dghcjvm.codegen.wordBitIntrinsics=false}. */
  static final String WORD_BIT_INTRINSICS_PROPERTY = "ghcjvm.codegen.wordBitIntrinsics";

  /** Same-box {@code Con.W1 -> Con.W1} unary operators. */
  static final int BSWAP64 = 0;
  static final int BREV64 = 1;
  static final int BSWAP = 2;
  static final int BREV = 3;
  static final int BSWAP32 = 4;
  static final int BSWAP16 = 5;

  /** Int-returning {@code Con.W1 -> I#} unary operators. */
  static final int POPCOUNT64 = 10;
  static final int CLZ64 = 11;
  static final int CTZ64 = 12;
  static final int POPCOUNT = 13;
  static final int CLZ = 14;
  static final int CTZ = 15;

  /** Whether the word-bit call-site fast paths may emit (default true). */
  static boolean enabled() {
    return Boolean.parseBoolean(
        System.getProperty(WORD_BIT_INTRINSICS_PROPERTY, "true"));
  }

  /** True for a call into the known Word bit-manipulation module. */
  static boolean isKnownWordFun(Jstg.Ident f) {
    return f != null && UNIT.equals(f.unit()) && MODULE.equals(f.module());
  }

  /** Same-box opcode for {@code name}, or -1. */
  static int sameBoxOp(String name) {
    if (name == null) {
      return -1;
    }
    return switch (name) {
      case "byteSwap64" -> BSWAP64;
      case "bitReverse64" -> BREV64;
      case "byteSwap" -> BSWAP;
      case "bitReverse" -> BREV;
      case "byteSwap32" -> BSWAP32;
      case "byteSwap16" -> BSWAP16;
      default -> -1;
    };
  }

  /** Int-returning opcode for {@code name}, or -1. */
  static int intOp(String name) {
    if (name == null) {
      return -1;
    }
    return switch (name) {
      case "$fBitsWord64_$cpopCount" -> POPCOUNT64;
      case "$fFiniteBitsWord64_$ccountLeadingZeros" -> CLZ64;
      case "$fFiniteBitsWord64_$ccountTrailingZeros" -> CTZ64;
      case "$fBitsWord_$cpopCount" -> POPCOUNT;
      case "$fFiniteBitsWord_$ccountLeadingZeros" -> CLZ;
      case "$fFiniteBitsWord_$ccountTrailingZeros" -> CTZ;
      default -> -1;
    };
  }

  /** True when {@code name} is either word-bit family. */
  static boolean isWordBitOp(String name) {
    return sameBoxOp(name) >= 0 || intOp(name) >= 0;
  }
}
