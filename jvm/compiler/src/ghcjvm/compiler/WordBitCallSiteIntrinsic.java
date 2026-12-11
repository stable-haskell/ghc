// SPDX-License-Identifier: Apache-2.0
package ghcjvm.compiler;

/**
 * Wave 32D Pillar 2: call-site classification for total unary
 * bit-manipulation functions in {@code ghc-internal:GHC.Internal.Word}.
 *
 * <p>This class owns the operator tables only (names, opcodes, lanes);
 * bytecode emission lives in {@link Codegen}, which alone can reach its
 * private frame and register helpers. Wave 34AE adds the {@code $pure}
 * shared site predicates plus the {@code I#} box key below ({@link
 * PureWorkerLowering} inlines the same formulas into frameless workers;
 * {@link Codegen} is untouched).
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

  /** True for a call into the known Word bit-manipulation module. */
  static boolean isKnownWordFun(Jstg.Ident f) {
    return f != null && UNIT.equals(f.unit()) && MODULE.equals(f.module());
  }

  /**
   * Same-box opcode for {@code name}, or -1. Length-stratified dispatch
   * (the {@code IntegerCallSiteIntrinsic} B3-2 discipline): length 8 is
   * {@code byteSwap} alone, length 12 is {@code bitReverse64} alone, and
   * the four length-10 names share one small dispatcher, so every probe
   * at a word-bit call site stays under C2's {@code FreqInlineSize}.
   * Classification is identical to the flat switch (exact name match).
   */
  static int sameBoxOp(String name) {
    if (name == null) {
      return -1;
    }
    return switch (name.length()) {
      case 8 -> "byteSwap".equals(name) ? BSWAP : -1;
      case 10 -> sameBoxOp10(name);
      case 12 -> "bitReverse64".equals(name) ? BREV64 : -1;
      default -> -1;
    };
  }

  /** Same-box opcodes of length 10. */
  private static int sameBoxOp10(String name) {
    return switch (name) {
      case "byteSwap64" -> BSWAP64;
      case "bitReverse" -> BREV;
      case "byteSwap32" -> BSWAP32;
      case "byteSwap16" -> BSWAP16;
      default -> -1;
    };
  }

  /**
   * Int-returning opcode for {@code name}, or -1. Length-stratified:
   * the dictionary-entry names are 21/23/36/37/38/39 long, one per
   * (width, operation) pair, so each length arm is a single exact
   * equals test and near-miss lengths decline without any string work.
   */
  static int intOp(String name) {
    if (name == null) {
      return -1;
    }
    return switch (name.length()) {
      case 21 -> "$fBitsWord_$cpopCount".equals(name) ? POPCOUNT : -1;
      case 23 -> "$fBitsWord64_$cpopCount".equals(name) ? POPCOUNT64 : -1;
      case 36 -> "$fFiniteBitsWord_$ccountLeadingZeros".equals(name) ? CLZ : -1;
      case 37 -> "$fFiniteBitsWord_$ccountTrailingZeros".equals(name) ? CTZ : -1;
      case 38 ->
          "$fFiniteBitsWord64_$ccountLeadingZeros".equals(name) ? CLZ64 : -1;
      case 39 ->
          "$fFiniteBitsWord64_$ccountTrailingZeros".equals(name) ? CTZ64 : -1;
      default -> -1;
    };
  }

  /**
   * True when {@code name} is either word-bit family. One
   * length-stratified dispatch instead of two full opcode probes:
   * same-box lengths route to {@link #sameBoxOp}, int-returning lengths
   * (21 and up) route to {@link #intOp}, and every other length
   * declines immediately. Same classification as the disjunction.
   */
  static boolean isWordBitOp(String name) {
    if (name == null) {
      return false;
    }
    return switch (name.length()) {
      case 8, 10, 12 -> isWordBitOp3(name);
      case 21, 23, 36, 37, 38, 39 -> intOp(name) >= 0;
      default -> false;
    };
  }

  /** Same-box admission for the length-8/10/12 word-bit names. */
  private static boolean isWordBitOp3(String name) {
    return sameBoxOp(name) >= 0;
  }

  /**
   * Wave 34AE: the constructor identity triple all int-returning word-bit
   * results box with. The {@code I#} box lives in {@code
   * ghc-internal:GHC.Internal.Types} (data namespace, value name {@code
   * I#}).
   */
  static final String INT_BOX_UNIT = "ghc-internal";
  static final String INT_BOX_MODULE = "GHC.Internal.Types";
  static final String INT_BOX_NAME = "I#";

  /**
   * Wave 34AE: canonical constructor-identity key of the {@code I#} box.
   * JSTG identities render canonically (spec V3.1: a constructor identity
   * is exactly {@code entity/unit/module/ns/name}, sorted by code point
   * with no whitespace), so rendering that exact map reproduces the
   * document's own {@code I#} key bit-for-bit whenever the frontend filed
   * a spec-shaped identity. A frontend that files extra identity keys
   * simply misses (the lookup below returns null) and admission declines
   * fail-closed instead of linking the wrong constructor.
   *
   * <p>B3: interned as a literal (exactly what {@code Json.render} produces
   * for the five-field map, keys sorted by code point), so class-load no
   * longer builds a map plus a render to learn a constant.
   */
  static final String INT_BOX_KEY =
      "{\"entity\":\"constructor\",\"module\":\"GHC.Internal.Types\","
          + "\"name\":\"I#\",\"ns\":\"d\",\"unit\":\"ghc-internal\"}";

  /**
   * Wave 34AE: true for a saturated single-lifted-argument call site to a
   * known word-bit function. Shared by {@link PureWorkerLowering}
   * admission and emission so both sides agree on the shape (which mirrors
   * {@link Codegen}'s wrapper index: one formal, one saturated lifted
   * actual).
   */
  static boolean isWordBitSite(Jstg.Ident fun, java.util.List<Jstg.Arg> args) {
    return isKnownWordFun(fun)
        && fun.name() != null
        && isWordBitOp(fun.name())
        && ghcjvm.rts.Info.isNoPrompts()
        && args != null
        && args.size() == 1;
  }
}
