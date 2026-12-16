// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

/**
 * Wave 19-2: 256-entry branchless {@code byte[]} lookup tables for Latin-1
 * ({@code 0..255}) {@code Data.Char} predicates, plus exact total slow paths for
 * codepoints above 255 matching pinned GHC 9.14 {@code GHC.Internal.Unicode}.
 *
 * <p>Table bytes were generated from the pinned native-GHC oracle dump
 * ({@code GHC.Internal.Unicode} predicates over {@code chr 0..chr 255}): every
 * {@code 1} bit below is an oracle-observed {@code True}. The
 * {@code Wave19CStringCharMutVarIoCheck} gate re-verifies all five tables
 * entry-by-entry against the embedded oracle goldens.
 *
 * <p>B3 fp-vec: the ASCII-family predicates ({@code isAscii}, {@code
 * isDigit}, {@code isOctDigit}, {@code isHexDigit}) answer from branchless
 * unsigned range checks (see below), so they keep no tables: the four
 * removed tables were never read on any path (verified: no reader in the
 * tree), and dropping them shrinks {@code <clinit>} from 12691 B to
 * 7051 B of per-element stores (class file 14495 B to 8717 B) with
 * bit-identical public behavior.
 *
 * <p>Above 255 the methods stay exact without tables:
 * {@code isAscii}/{@code isDigit}/{@code isOctDigit}/{@code isHexDigit} are
 * ASCII-defined (total by range check); {@code isSpace} follows the GHC
 * {@code uc <= 0x377} rule then the Unicode Space-Separator category; the
 * case predicates follow the Unicode general category (Lu/Ll/Lt/Lm/Lo for
 * {@code isAlpha}, plus Nd/Nl/No for {@code isAlphaNum}). Negative inputs,
 * surrogate code units ({@code 0xD800..0xDFFF}, not scalar values), and
 * codepoints above {@code 0x10FFFF} answer {@code false} (no such
 * character).
 *
 * <p>Note [W193-04 CharPred Scalar Guards]: every category consult below
 * short-circuits the three non-scalar inputs with explicit guards ahead
 * of the {@code Character.getType} call: negatives via the unsigned
 * above-maximum comparison (a negative {@code int} is huge unsigned, so
 * one comparison covers both directions), values above {@code 0x10FFFF}
 * the same way, and surrogates with the explicit range test (the JDK
 * reports {@code SURROGATE}, which no predicate below accepts, but the
 * contract must not depend on the JDK's undefined-plane handling). The
 * guards sit behind the Latin-1 fast path, so the hot byte loop keeps
 * one branch; all three answer {@code false} on every affected input,
 * bit-identical to the pre-guard behavior on every scalar value.
 */
public final class CharPredTables {
  private CharPredTables() {}

  /** Oracle-generated Latin-1 membership bits for {@code isSpace}. */
  private static final byte[] IS_SPACE = {
      0, 0, 0, 0, 0, 0, 0, 0, 0, 1, 1, 1, 1, 1, 0, 0,
      0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0,
      1, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0,
      0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0,
      0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0,
      0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0,
      0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0,
      0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0,
      0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0,
      0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0,
      1, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0,
      0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0,
      0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0,
      0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0,
      0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0,
      0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0
  };

  // B3 fp-vec: no tables for the ASCII family (isAscii/isDigit/isOctDigit/
  // isHexDigit answer from the unsigned range checks below).

  /** Oracle-generated Latin-1 membership bits for {@code isAlpha}. */
  private static final byte[] IS_ALPHA = {
      0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0,
      0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0,
      0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0,
      0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0,
      0, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1,
      1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 0, 0, 0, 0, 0,
      0, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1,
      1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 0, 0, 0, 0, 0,
      0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0,
      0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0,
      0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 1, 0, 0, 0, 0, 0,
      0, 0, 0, 0, 0, 1, 0, 0, 0, 0, 1, 0, 0, 0, 0, 0,
      1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1,
      1, 1, 1, 1, 1, 1, 1, 0, 1, 1, 1, 1, 1, 1, 1, 1,
      1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1,
      1, 1, 1, 1, 1, 1, 1, 0, 1, 1, 1, 1, 1, 1, 1, 1
  };

  /** Oracle-generated Latin-1 membership bits for {@code isAlphaNum}. */
  private static final byte[] IS_ALPHANUM = {
      0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0,
      0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0,
      0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0,
      1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 0, 0, 0, 0, 0, 0,
      0, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1,
      1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 0, 0, 0, 0, 0,
      0, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1,
      1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 0, 0, 0, 0, 0,
      0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0,
      0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0,
      0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 1, 0, 0, 0, 0, 0,
      0, 0, 1, 1, 0, 1, 0, 0, 0, 1, 1, 0, 1, 1, 1, 0,
      1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1,
      1, 1, 1, 1, 1, 1, 1, 0, 1, 1, 1, 1, 1, 1, 1, 1,
      1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1,
      1, 1, 1, 1, 1, 1, 1, 0, 1, 1, 1, 1, 1, 1, 1, 1
  };

  /** Oracle-generated Latin-1 membership bits for {@code isUpper}. */
  private static final byte[] IS_UPPER = {
      0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0,
      0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0,
      0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0,
      0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0,
      0, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1,
      1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 0, 0, 0, 0, 0,
      0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0,
      0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0,
      0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0,
      0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0,
      0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0,
      0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0,
      1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1,
      1, 1, 1, 1, 1, 1, 1, 0, 1, 1, 1, 1, 1, 1, 1, 0,
      0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0,
      0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0
  };

  /** Oracle-generated Latin-1 membership bits for {@code isLower}. */
  private static final byte[] IS_LOWER = {
      0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0,
      0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0,
      0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0,
      0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0,
      0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0,
      0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0,
      0, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1,
      1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 0, 0, 0, 0, 0,
      0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0,
      0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0,
      0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0,
      0, 0, 0, 0, 0, 1, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0,
      0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0,
      0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 1,
      1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1,
      1, 1, 1, 1, 1, 1, 1, 0, 1, 1, 1, 1, 1, 1, 1, 1
  };

  // Note [W302 Unicode 17.0 corrections]: GHC 9.14 pins Unicode 17.0.0,
  // while Temurin 25 Character data stops at an earlier UCD: 4,804 scalar
  // values assigned or recategorised in 17.0 still read NotAssigned (or,
  // for U+0295, LowercaseLetter) from Character.getType. The ranges below
  // were derived by diffing every scalar value against the pinned native
  // GHC oracle (generalCategory + DerivedCoreProperties): each range
  // carries its Unicode-17 general category (GHC enum order) and its
  // Uppercase/Lowercase derived bits. Codepoints outside the ranges keep
  // the JDK answer verbatim.
  private static final int[] U17_LO = {
      0x295, 0x88F, 0xC5C, 0xCDC, 0x1ACF, 0x1AE0,
      0x20C1, 0x2B96, 0xA7CE, 0xA7CF, 0xA7D2, 0xA7D4,
      0xA7F1, 0xFBC3, 0xFD90, 0xFDC8, 0x10940, 0x10EC5,
      0x10EC6, 0x10ED0, 0x10ED1, 0x10EFA, 0x11B60, 0x11B61,
      0x11B62, 0x11B65, 0x11B66, 0x11B67, 0x11DB0, 0x11DD9,
      0x11DDA, 0x11DE0, 0x16EA0, 0x16EBB, 0x16FF2, 0x16FF4,
      0x187F8, 0x18D09, 0x18D80, 0x1CCFA, 0x1CEBA, 0x1CEE0,
      0x1CEF0, 0x1E6C0, 0x1E6E0, 0x1E6E3, 0x1E6E4, 0x1E6E6,
      0x1E6E7, 0x1E6EE, 0x1E6F0, 0x1E6F5, 0x1E6FE, 0x1E6FF,
      0x1F6D8, 0x1F777, 0x1F8D0, 0x1FA54, 0x1FA8A, 0x1FA8E,
      0x1FAC8, 0x1FACD, 0x1FAEA, 0x1FAEF, 0x1FBFA, 0x2B73A,
      0x2CEA2, 0x323B0
  };
  private static final int[] U17_HI = {
      0x295, 0x88F, 0xC5C, 0xCDC, 0x1ADD, 0x1AEB,
      0x20C1, 0x2B96, 0xA7CE, 0xA7CF, 0xA7D2, 0xA7D4,
      0xA7F1, 0xFBD2, 0xFD91, 0xFDCE, 0x10959, 0x10EC5,
      0x10EC7, 0x10ED0, 0x10ED8, 0x10EFB, 0x11B60, 0x11B61,
      0x11B64, 0x11B65, 0x11B66, 0x11B67, 0x11DD8, 0x11DD9,
      0x11DDB, 0x11DE9, 0x16EB8, 0x16ED3, 0x16FF3, 0x16FF6,
      0x187FF, 0x18D1E, 0x18DF2, 0x1CCFC, 0x1CED0, 0x1CEEF,
      0x1CEF0, 0x1E6DE, 0x1E6E2, 0x1E6E3, 0x1E6E5, 0x1E6E6,
      0x1E6ED, 0x1E6EF, 0x1E6F4, 0x1E6F5, 0x1E6FE, 0x1E6FF,
      0x1F6D8, 0x1F77A, 0x1F8D8, 0x1FA57, 0x1FA8A, 0x1FA8E,
      0x1FAC8, 0x1FACD, 0x1FAEA, 0x1FAEF, 0x1FBFA, 0x2B73F,
      0x2CEAD, 0x33479
  };
  /** GHC 9.14 (Unicode 17.0) general category per correction range. */
  private static final byte[] U17_GC = {
      4, 4, 4, 4, 5, 5,
      19, 21, 0, 1, 0, 0,
      3, 21, 21, 21, 4, 3,
      4, 17, 21, 5, 5, 6,
      5, 6, 5, 6, 4, 3,
      4, 8, 0, 1, 3, 9,
      4, 4, 4, 21, 21, 21,
      18, 4, 4, 5, 4, 5,
      4, 5, 4, 5, 4, 3,
      21, 21, 18, 21, 21, 21,
      21, 21, 21, 21, 21, 4,
      4, 4
  };
  /** DerivedCoreProperties bits per range: bit0=Uppercase, bit1=Lowercase. */
  private static final byte[] U17_DCP = {
      0, 0, 0, 0, 0, 0,
      0, 0, 1, 2, 1, 1,
      2, 0, 0, 0, 0, 0,
      0, 0, 0, 0, 0, 0,
      0, 0, 0, 0, 0, 0,
      0, 0, 1, 2, 0, 0,
      0, 0, 0, 0, 0, 0,
      0, 0, 0, 0, 0, 0,
      0, 0, 0, 0, 0, 0,
      0, 0, 0, 0, 0, 0,
      0, 0, 0, 0, 0, 0,
      0, 0
  };

  // Range-check shape: every two-sided ASCII/Latin-1 test below is one
  // unsigned comparison (a single branch C2 folds branch-free on the hot
  // byte loop) instead of two signed comparisons. Each unsigned form is
  // exact on all ints: negative inputs wrap to huge unsigned magnitudes and
  // answer false, matching the old lower-bound leg bit-for-bit.
  /** {@code Data.Char.isAscii}: {@code cp < 0x80}. Total and exact on all inputs. */
  public static boolean isAscii(int cp) {
    return Integer.compareUnsigned(cp, 0x80) < 0;
  }

  /** {@code Data.Char.isDigit}: ASCII {@code 0..9}. Total and exact on all inputs. */
  public static boolean isDigit(int cp) {
    return Integer.compareUnsigned(cp - '0', 10) < 0;
  }

  /** {@code Data.Char.isOctDigit}: ASCII {@code 0..7}. Total and exact on all inputs. */
  public static boolean isOctDigit(int cp) {
    return Integer.compareUnsigned(cp - '0', 8) < 0;
  }

  /**
   * {@code Data.Char.isHexDigit}: ASCII hex digits. Total and exact on all
   * inputs. The letter legs fold case with {@code cp | 32} (mapping {@code
   * A..F} onto {@code a..f}) into one unsigned range test: for {@code cp} in
   * {@code [0, 128)} the folded value lands in {@code [a, f]} exactly for
   * upper- or lower-case hex letters (every other sub-128 input either keeps
   * a high bit that misses the range or folds outside it), and larger or
   * negative inputs keep widths that miss the range. Bit-identical to the
   * three-leg range form on every int.
   */
  public static boolean isHexDigit(int cp) {
    return Integer.compareUnsigned(cp - '0', 10) < 0
        || Integer.compareUnsigned((cp | 32) - 'a', 6) < 0;
  }

  /**
   * {@code Data.Char.isSpace}: Latin-1 by table; above 255 the GHC
   * {@code uc <= 0x377} rule, then Space-Separator category. Exact: U+2028/U+2029
   * (line/paragraph separators) and U+200B (zero-width space) answer false,
   * matching GHC (they are not {@code Space} category).
   *
   * <p>B3: the {@code uc <= 0x377} arm is a bare {@code false}. Its old
   * three legs ({@code cp == 32}, {@code 9..13}, {@code 0xA0}) all lie
   * below 256, so on this path (already provably {@code cp >= 256}) every
   * leg was dead: the arm answered {@code false} on every input it can
   * observe. The bare form is bit-identical on all ints with two fewer
   * branches on the miss path. The leading range guard short-circuits
   * negative and above-maximum inputs to {@code false} (no such
   * character) with one branch instead of a {@code CharacterData} call,
   * keeping the totality contract above explicit and independent of the
   * JDK's undefined-plane handling.
   */
  public static boolean isSpace(int cp) {
    if (Integer.compareUnsigned(cp, 256) < 0) {
      return IS_SPACE[cp] != 0;
    }
    if (Integer.compareUnsigned(cp, 0x10FFFF) > 0) {
      return false;
    }
    if (cp >= 0xD800 && cp <= 0xDFFF) {
      return false;
    }
    if (cp <= 0x377) {
      return false;
    }
    return generalCategory(cp) == 22;
  }

  /** Index of the Unicode-17 correction range holding {@code cp}, or -1. */
  private static int u17Range(int cp) {
    int lo = 0;
    int hi = U17_LO.length - 1;
    while (lo <= hi) {
      int mid = (lo + hi) >>> 1;
      if (cp < U17_LO[mid]) {
        hi = mid - 1;
      } else if (cp > U17_HI[mid]) {
        lo = mid + 1;
      } else {
        return mid;
      }
    }
    return -1;
  }

  /** True for a Unicode scalar value (not a surrogate, not out of range). */
  private static boolean isScalar(int cp) {
    return Integer.compareUnsigned(cp, 0x10FFFF) <= 0 && !(cp >= 0xD800 && cp <= 0xDFFF);
  }

  /**
   * {@code GHC.Internal.Unicode.generalCategory} as its enum ordinal
   * (0=UppercaseLetter .. 29=NotAssigned, Unicode order). Surrogate code
   * units answer 27 (Surrogate), matching the native oracle for those
   * {@code Char} values; negative or above-maximum inputs answer 29.
   * Above Latin-1 this consults the W302 Unicode-17 correction ranges
   * ahead of {@code Character.getType}.
   */
  public static int generalCategory(int cp) {
    if (cp >= 0xD800 && cp <= 0xDFFF) {
      return 27;
    }
    if (Integer.compareUnsigned(cp, 0x10FFFF) > 0) {
      return 29;
    }
    int r = u17Range(cp);
    if (r >= 0) {
      return U17_GC[r];
    }
    return switch (Character.getType(cp)) {
      case Character.UPPERCASE_LETTER -> 0;
      case Character.LOWERCASE_LETTER -> 1;
      case Character.TITLECASE_LETTER -> 2;
      case Character.MODIFIER_LETTER -> 3;
      case Character.OTHER_LETTER -> 4;
      case Character.NON_SPACING_MARK -> 5;
      case Character.COMBINING_SPACING_MARK -> 6;
      case Character.ENCLOSING_MARK -> 7;
      case Character.DECIMAL_DIGIT_NUMBER -> 8;
      case Character.LETTER_NUMBER -> 9;
      case Character.OTHER_NUMBER -> 10;
      case Character.CONNECTOR_PUNCTUATION -> 11;
      case Character.DASH_PUNCTUATION -> 12;
      case Character.START_PUNCTUATION -> 13;
      case Character.END_PUNCTUATION -> 14;
      case Character.INITIAL_QUOTE_PUNCTUATION -> 15;
      case Character.FINAL_QUOTE_PUNCTUATION -> 16;
      case Character.OTHER_PUNCTUATION -> 17;
      case Character.MATH_SYMBOL -> 18;
      case Character.CURRENCY_SYMBOL -> 19;
      case Character.MODIFIER_SYMBOL -> 20;
      case Character.OTHER_SYMBOL -> 21;
      case Character.SPACE_SEPARATOR -> 22;
      case Character.LINE_SEPARATOR -> 23;
      case Character.PARAGRAPH_SEPARATOR -> 24;
      case Character.CONTROL -> 25;
      case Character.FORMAT -> 26;
      case Character.PRIVATE_USE -> 28;
      default -> 29;
    };
  }

  /**
   * {@code Data.Char.isLatin1}: {@code cp <= 0xFF} as an unsigned test
   * (negatives answer false, matching a {@code Char} domain reading).
   */
  public static boolean isLatin1(int cp) {
    return Integer.compareUnsigned(cp, 0x100) < 0;
  }

  /**
   * {@code Data.Char.isUpperCase}: the Unicode DerivedCoreProperties
   * {@code Uppercase} property (includes letter-like So/Nl such as
   * U+24B6/U+2160; excludes Lt such as U+01C8). W302 correction ranges
   * carry their Unicode-17 bits; all other scalars use
   * {@code Character.isUpperCase}. Non-scalars answer false.
   */
  public static boolean isUpperCase(int cp) {
    if (!isScalar(cp)) {
      return false;
    }
    int r = u17Range(cp);
    if (r >= 0) {
      return (U17_DCP[r] & 1) != 0;
    }
    return Character.isUpperCase(cp);
  }

  /** {@code Data.Char.isLowerCase}: DerivedCoreProperties {@code Lowercase}; see {@link #isUpperCase}. */
  public static boolean isLowerCase(int cp) {
    if (!isScalar(cp)) {
      return false;
    }
    int r = u17Range(cp);
    if (r >= 0) {
      return (U17_DCP[r] & 2) != 0;
    }
    return Character.isLowerCase(cp);
  }

  /**
   * {@code Data.Char.isPrint}: false exactly for Line/Paragraph
   * Separators, Control, Format, Surrogate, PrivateUse and NotAssigned.
   * Non-scalar out-of-range inputs answer false (29); surrogates
   * answer false (27).
   */
  public static boolean isPrint(int cp) {
    int gc = generalCategory(cp);
    return gc <= 22;
  }

  /** {@code Data.Char.isControl}: general category Control (Cc). */
  public static boolean isControl(int cp) {
    return generalCategory(cp) == 25;
  }

  /** {@code Data.Char.isSymbol}: categories Sm/Sc/Sk/So (18..21). */
  public static boolean isSymbol(int cp) {
    int gc = generalCategory(cp);
    return gc >= 18 && gc <= 21;
  }

  /** {@code Data.Char.isPunctuation}: categories Pc..Po (11..17). */
  public static boolean isPunctuation(int cp) {
    int gc = generalCategory(cp);
    return gc >= 11 && gc <= 17;
  }

  /**
   * {@code Data.Char.isUpper}: Lu or Lt (titlecase counts, e.g. U+01C5).
   *
   * <p>B3: out-of-range inputs (negative or above {@code 0x10FFFF})
   * short-circuit to {@code false} with one unsigned comparison covering
   * both directions, instead of consulting {@code CharacterData} for a
   * plane that holds no character. The guard sits behind the Latin-1 fast
   * path, so the hot byte loop keeps one branch.
   */
  public static boolean isUpper(int cp) {
    if (Integer.compareUnsigned(cp, 256) < 0) {
      return IS_UPPER[cp] != 0;
    }
    if (Integer.compareUnsigned(cp, 0x10FFFF) > 0) {
      return false;
    }
    if (cp >= 0xD800 && cp <= 0xDFFF) {
      return false;
    }
    int t = generalCategory(cp);
    return t == 0 || t == 2;
  }

  /**
   * {@code Data.Char.isLower}: Ll only (e.g. U+2173 small roman numerals are Nl, not Ll).
   *
   * <p>B3: out-of-range totality guard as in {@link #isUpper}.
   */
  public static boolean isLower(int cp) {
    if (Integer.compareUnsigned(cp, 256) < 0) {
      return IS_LOWER[cp] != 0;
    }
    if (Integer.compareUnsigned(cp, 0x10FFFF) > 0) {
      return false;
    }
    if (cp >= 0xD800 && cp <= 0xDFFF) {
      return false;
    }
    return generalCategory(cp) == 1;
  }

  /**
   * {@code Data.Char.isAlpha}: Lu/Ll/Lt/Lm/Lo (letter-like So such as U+24B6 excluded).
   *
   * <p>B3: the category test is a flat {@code ||} chain instead of a
   * {@code switch} (no jump table; smaller {@code Code} under the C2
   * {@code FreqInlineSize} budget) plus the out-of-range totality guard.
   * Bit-identical to the switch on every input.
   */
  public static boolean isAlpha(int cp) {
    if (Integer.compareUnsigned(cp, 256) < 0) {
      return IS_ALPHA[cp] != 0;
    }
    if (Integer.compareUnsigned(cp, 0x10FFFF) > 0) {
      return false;
    }
    if (cp >= 0xD800 && cp <= 0xDFFF) {
      return false;
    }
    return generalCategory(cp) <= 4;
  }

  /**
   * {@code Data.Char.isAlphaNum}: letters plus Nd/Nl/No (full-width digits count, ASCII-only digit does not expand).
   *
   * <p>B3: flat {@code ||} chain plus the out-of-range totality guard, as
   * in {@link #isAlpha}. Bit-identical to the switch on every input.
   */
  public static boolean isAlphaNum(int cp) {
    if (Integer.compareUnsigned(cp, 256) < 0) {
      return IS_ALPHANUM[cp] != 0;
    }
    if (Integer.compareUnsigned(cp, 0x10FFFF) > 0) {
      return false;
    }
    if (cp >= 0xD800 && cp <= 0xDFFF) {
      return false;
    }
    int gc = generalCategory(cp);
    return gc <= 4 || (gc >= 8 && gc <= 10);
  }
}
