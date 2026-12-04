// SPDX-License-Identifier: Apache-2.0
package ghcjvm.compiler;

import ghcjvm.compiler.Jstg.Alt;
import ghcjvm.compiler.Jstg.AltType;
import ghcjvm.compiler.Jstg.App;
import ghcjvm.compiler.Jstg.Arg;
import ghcjvm.compiler.Jstg.Bind;
import ghcjvm.compiler.Jstg.Binder;
import ghcjvm.compiler.Jstg.CaseE;
import ghcjvm.compiler.Jstg.Closure;
import ghcjvm.compiler.Jstg.ConE;
import ghcjvm.compiler.Jstg.ConRhs;
import ghcjvm.compiler.Jstg.Constructor;
import ghcjvm.compiler.Jstg.Expr;
import ghcjvm.compiler.Jstg.Ident;
import ghcjvm.compiler.Jstg.LetE;
import ghcjvm.compiler.Jstg.Lit;
import ghcjvm.compiler.Jstg.LitArg;
import ghcjvm.compiler.Jstg.LitE;
import ghcjvm.compiler.Jstg.Op;
import ghcjvm.compiler.Jstg.OpE;
import ghcjvm.compiler.Jstg.Rep;
import ghcjvm.compiler.Jstg.TickE;
import ghcjvm.compiler.Jstg.VarArg;
import ghcjvm.rts.Abi;
import ghcjvm.rts.BigNatOps;
import ghcjvm.rts.CharPredTables;
import ghcjvm.rts.Con;
import ghcjvm.rts.Info;
import ghcjvm.rts.RtsSwitchPoints;
import java.math.BigInteger;
import java.util.ArrayList;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;
import java.util.Set;

/**
 * P0 perf-parity B3 check: {@code FoldShow} / {@code ShowBytes} /
 * {@code Char} formatting and character-predicate parity for
 * {@code bernoulli}, {@code json-parse-render} and {@code digits-of-e}.
 *
 * <p>Covers the B3 slice (INV-QUAL-007 triad at the JSTG + RTS level):
 * <ul>
 *   <li>Regression: the tightened {@code C#} module gate refuses an
 *   interior {@code *Types*} module that the old unanchored
 *   {@code contains("Types")} scan admitted (fail-closed direction);
 *   and the totality contract (out-of-range codepoints answer
 *   {@code false}, never throw) holds on every path.</li>
 *   <li>Positive: fusion parity for boxed/unboxed/literal seeds and both
 *   real {@code C#} spellings; Latin-1 anchors, range-oracle sweeps and a
 *   stable Unicode slow-path corpus for all nine predicates; show-byte
 *   fold value parity over zero/edges/multi-limb magnitudes (the digit
 *   loops behind the three target workloads); family primop ownership;
 *   and every hot {@code CharPredTables} helper under the 325-byte C2
 *   {@code FreqInlineSize} budget, measured from the real class bytes.</li>
 *   <li>Negative: every refusal shape stays fail-closed with a pinned
 *   reason; Unicode traps ({@code U+2028/U+2029}, {@code U+200B},
 *   surrogates, noncharacters, {@code So}/{@code Nl}/{@code No} lookalikes)
 *   answer exactly.</li>
 * </ul>
 *
 * <p>Retained neighbors ({@code FoldShowLiteralAccumCheck},
 * {@code FoldShowBoxedCharInlineCheck},
 * {@code Wave28ECharBuilderSinkCheck},
 * {@code Wave34QJsonAndByteStringSub2xCheck}) run in the Python triad and
 * must stay green; this check pins the B3 deltas only.
 */
public final class PerfFoldShowCharB3Check {
  private PerfFoldShowCharB3Check() {}

  private static int failures = 0;

  private static void check(String name, boolean cond) {
    if (!cond) {
      failures++;
      System.out.println("FAIL " + name);
    } else {
      System.out.println("ok " + name);
    }
  }

  public static void main(String[] args) throws Exception {
    RtsSwitchPoints.resetForTests();
    interiorTypesModuleRefuses();
    totalityNeverThrows();
    fusionParity();
    shadowingConsumerFusesCleanly();
    latin1Anchors();
    rangeOracleSweep();
    slowPathCorpus();
    unicodeTraps();
    showByteFoldParity();
    familyOwnership();
    codeSizeBudget();
    foldShowRefusals();
    RtsSwitchPoints.resetForTests();
    if (failures != 0) {
      System.out.println("PerfFoldShowCharB3Check FAILURES=" + failures);
      System.exit(1);
    }
    System.out.println("PerfFoldShowCharB3Check ok");
  }

  // ------------------------------------------------------------ regression

  /**
   * The tightened {@code C#} gate (B3 {@code isTypesModule}) refuses a
   * constructor home that merely contains {@code Types} interiorly. The
   * pre-fix {@code contains("Types")} scan admitted it and fused; the
   * fixed gate refuses fail-closed with a pinned reason.
   */
  private static void interiorTypesModuleRefuses() {
    FoldShowLowering.drainStats();
    FoldShowLowering.drainRefusal();
    Ident tycon = id("Char", "ghc-internal", "GHC.Internal.TypesExtra", "Char");
    Ident ch = id("C#", "ghc-internal", "GHC.Internal.TypesExtra", "C#");
    Map<String, Constructor> ctors =
        Map.of("char", new Constructor(ch, tycon, 1, 1, List.of(Rep.INT), "boxed"));
    LetE group = foldShowGroupLit(intLit("0"), boxedCharConsumer());
    LetE out = FoldShowLowering.rewriteLet(group, ctors, Set.of());
    check("regression: interior-Types module refuses", out == group);
    check("regression: interior-Types records no fuse",
        FoldShowLowering.drainStats().fusedLoops() == 0);
    check("regression: interior-Types pins reason",
        FoldShowLowering.drainRefusal().contains("no C# constructor"));
  }

  /** Out-of-range codepoints answer {@code false} on every path, never throw. */
  private static void totalityNeverThrows() {
    int[] oor = {-1, -256, Integer.MIN_VALUE, 0x110000, 0x1FFFFF, Integer.MAX_VALUE};
    for (int cp : oor) {
      boolean ok = true;
      try {
        ok = !CharPredTables.isAscii(cp)
            && !CharPredTables.isDigit(cp)
            && !CharPredTables.isOctDigit(cp)
            && !CharPredTables.isHexDigit(cp)
            && !CharPredTables.isSpace(cp)
            && !CharPredTables.isUpper(cp)
            && !CharPredTables.isLower(cp)
            && !CharPredTables.isAlpha(cp)
            && !CharPredTables.isAlphaNum(cp);
      } catch (Throwable t) {
        ok = false;
      }
      check("regression: totality-no-throw " + Integer.toHexString(cp), ok);
    }
  }

  // ------------------------------------------------------------ positive

  /** Fusion parity across consumer shapes, seed lanes and C# spellings. */
  private static void fusionParity() {
    // Boxed-Char canonical consumer over the Internal spelling.
    {
      FoldShowLowering.drainStats();
      FoldShowLowering.drainRefusal();
      LetE out = FoldShowLowering.rewriteLet(
          foldShowGroupLit(intLit("0"), boxedCharConsumer()), charCtors(), Set.of());
      check("parity: boxed-char fuses", isFused(out));
      check("parity: boxed-char drops f", goArity(out) == 4);
      check("parity: boxed-char per-byte C# box is a let", mentionsConRhs(out, "C#"));
    }
    // Unboxed-field consumer keeps the C# case.
    {
      FoldShowLowering.drainStats();
      FoldShowLowering.drainRefusal();
      LetE out = FoldShowLowering.rewriteLet(
          foldShowGroupVar(unboxedFieldConsumer()), charCtors(), Set.of());
      check("parity: unboxed-field fuses", isFused(out));
      check("parity: unboxed-field C# case kept", mentionsCon(out, "C#"));
    }
    // The public GHC.Types spelling fuses exactly like the Internal one.
    {
      FoldShowLowering.drainStats();
      FoldShowLowering.drainRefusal();
      LetE out = FoldShowLowering.rewriteLet(
          foldShowGroupLit(intLit("0"), boxedCharConsumer()), charCtors("GHC.Types"),
          Set.of());
      check("parity: GHC.Types spelling fuses", isFused(out));
      check("parity: GHC.Types spelling drops f", goArity(out) == 4);
    }
    // Any other qualified *.Types home still fuses.
    {
      FoldShowLowering.drainStats();
      FoldShowLowering.drainRefusal();
      LetE out = FoldShowLowering.rewriteLet(
          foldShowGroupLit(intLit("0"), boxedCharConsumer()),
          charCtors("GHC.Dist.Types"), Set.of());
      check("parity: qualified *.Types home fuses", isFused(out));
    }
    // Double literal seed threads its lane.
    {
      FoldShowLowering.drainStats();
      FoldShowLowering.drainRefusal();
      Lit dbl = new Lit("double", null, null, "0x0p0", null, null, null, null);
      LetE out = FoldShowLowering.rewriteLet(
          foldShowGroupLit(dbl, doubleConsumer()), charCtors(), Set.of());
      check("parity: double seed fuses", isFused(out));
      check("parity: double seed drops f", goArity(out) == 4);
    }
    // Every scalar lane threads through the exception-free lookup. The
    // INT lane matches the INT consumer and inlines (4 formals); every
    // other lane fuses but keeps the legacy higher-order call (5
    // formals), because the consumer's accumulator rep no longer matches
    // the loop lane. Both shapes must fuse with no refusal.
    {
      String[] lanes = {"int8", "int16", "int32", "int64",
          "word", "word8", "word16", "word32", "word64",
          "addr", "boxed", "lifted", "unlifted"};
      for (String lane : lanes) {
        FoldShowLowering.drainStats();
        FoldShowLowering.drainRefusal();
        Lit seed = new Lit("number", lane, "1", null, null, null, null, null);
        LetE out = FoldShowLowering.rewriteLet(
            foldShowGroupLit(seed, boxedCharConsumer()), charCtors(), Set.of());
        check("parity: lane fuses " + lane, isLegacyFused(out));
        check("parity: lane keeps legacy call " + lane, goArity(out) == 5);
        check("parity: lane no refusal " + lane,
            FoldShowLowering.drainRefusal().isEmpty()
                && FoldShowLowering.drainStats().fusedLoops() == 1);
      }
    }
  }

  /**
   * A consumer whose body shadows the accumulator name inside a nested
   * case/let still fuses, and the fused output keeps every binder key
   * unique (the in-place rename path never captures).
   */
  private static void shadowingConsumerFusesCleanly() {
    FoldShowLowering.drainStats();
    FoldShowLowering.drainRefusal();
    LetE group = foldShowGroupLit(intLit("0"), shadowingConsumer());
    LetE out = FoldShowLowering.rewriteLet(group, charCtors(), Set.of());
    check("parity: shadowing consumer fuses", isFused(out));
    check("parity: shadowing consumer drops f", goArity(out) == 4);
    check("parity: fused binders stay unique", inlineRenamesFresh(group, out));
  }

  /** Latin-1 anchors for all nine predicates (table path). */
  private static void latin1Anchors() {
    // ASCII-defined predicates: exact range membership.
    check("anchor: isAscii NUL", CharPredTables.isAscii(0));
    check("anchor: isAscii DEL", CharPredTables.isAscii(0x7F));
    check("anchor: isAscii 0x80 false", !CharPredTables.isAscii(0x80));
    check("anchor: isDigit 0/9", CharPredTables.isDigit('0') && CharPredTables.isDigit('9'));
    check("anchor: isDigit slash/colon false",
        !CharPredTables.isDigit('/') && !CharPredTables.isDigit(':'));
    check("anchor: isOctDigit 0/7",
        CharPredTables.isOctDigit('0') && CharPredTables.isOctDigit('7'));
    check("anchor: isOctDigit 8 false", !CharPredTables.isOctDigit('8'));
    check("anchor: isHexDigit legs",
        CharPredTables.isHexDigit('0') && CharPredTables.isHexDigit('9')
            && CharPredTables.isHexDigit('a') && CharPredTables.isHexDigit('f')
            && CharPredTables.isHexDigit('A') && CharPredTables.isHexDigit('F'));
    check("anchor: isHexDigit g/G/colon false",
        !CharPredTables.isHexDigit('g') && !CharPredTables.isHexDigit('G')
            && !CharPredTables.isHexDigit(':'));
    // Space table: \t\n\v\f\r, space, NBSP.
    for (int cp : new int[] {9, 10, 11, 12, 13, 32, 160}) {
      check("anchor: isSpace " + cp, CharPredTables.isSpace(cp));
    }
    for (int cp : new int[] {0, 1, 8, 14, 31, 33, 127, 133, 159, 161}) {
      check("anchor: not-space " + cp, !CharPredTables.isSpace(cp));
    }
    // Upper/Lower Latin-1 with the x7 exclusions.
    check("anchor: isUpper A/Z", CharPredTables.isUpper('A') && CharPredTables.isUpper('Z'));
    check("anchor: isUpper [@/[/] false",
        !CharPredTables.isUpper('@') && !CharPredTables.isUpper('['));
    check("anchor: isUpper Thorn", CharPredTables.isUpper(0xDE));
    check("anchor: isUpper cross false", !CharPredTables.isUpper(0xD7));
    check("anchor: isLower a/z", CharPredTables.isLower('a') && CharPredTables.isLower('z'));
    check("anchor: isLower micro", CharPredTables.isLower(0xB5));
    check("anchor: isLower sharp-s", CharPredTables.isLower(0xDF));
    check("anchor: isLower eth", CharPredTables.isLower(0xF0));
    check("anchor: isLower division false", !CharPredTables.isLower(0xF7));
    check("anchor: isLower y-diaeresis", CharPredTables.isLower(0xFF));
    // Alpha/AlphaNum Latin-1 lookalikes.
    check("anchor: isAlpha A/a/A-grave", CharPredTables.isAlpha('A')
        && CharPredTables.isAlpha('a') && CharPredTables.isAlpha(0xC0));
    check("anchor: isAlpha digit false", !CharPredTables.isAlpha('5'));
    check("anchor: isAlpha fem-ord", CharPredTables.isAlpha(0xAA));
    check("anchor: isAlphaNum digit", CharPredTables.isAlphaNum('5'));
    check("anchor: isAlphaNum masc-ord", CharPredTables.isAlphaNum(0xBA));
    check("anchor: isAlphaNum sup2", CharPredTables.isAlphaNum(0xB2));
    check("anchor: isAlpha sup2 false", !CharPredTables.isAlpha(0xB2));
    check("anchor: isAlphaNum cross false", !CharPredTables.isAlphaNum(0xD7));
  }

  /**
   * Range-oracle sweep: the ASCII-defined predicates must equal their
   * mathematical definitions on every input in range (an oracle
   * independent of the implementation's folded forms), and no predicate
   * may throw anywhere in the sweep.
   */
  private static void rangeOracleSweep() {
    int bad = 0;
    for (int cp = -8; cp < 1088; cp++) {
      boolean wantAscii = cp >= 0 && cp < 0x80;
      boolean wantDigit = cp >= '0' && cp <= '9';
      boolean wantOct = cp >= '0' && cp <= '7';
      boolean wantHex = wantDigit
          || (cp >= 'a' && cp <= 'f') || (cp >= 'A' && cp <= 'F');
      try {
        if (CharPredTables.isAscii(cp) != wantAscii) {
          bad++;
        }
        if (CharPredTables.isDigit(cp) != wantDigit) {
          bad++;
        }
        if (CharPredTables.isOctDigit(cp) != wantOct) {
          bad++;
        }
        if (CharPredTables.isHexDigit(cp) != wantHex) {
          bad++;
        }
        // Totality smoke for the category predicates (values pinned below).
        CharPredTables.isSpace(cp);
        CharPredTables.isUpper(cp);
        CharPredTables.isLower(cp);
        CharPredTables.isAlpha(cp);
        CharPredTables.isAlphaNum(cp);
      } catch (Throwable t) {
        bad++;
      }
    }
    // Strided reach into the astral planes (no-throw + range-oracle parity).
    for (int cp = 1088; cp < 0x120000; cp += 7919) {
      try {
        if (CharPredTables.isAscii(cp) || CharPredTables.isDigit(cp)
            || CharPredTables.isOctDigit(cp) || CharPredTables.isHexDigit(cp)) {
          bad++;
        }
        CharPredTables.isSpace(cp);
        CharPredTables.isUpper(cp);
        CharPredTables.isLower(cp);
        CharPredTables.isAlpha(cp);
        CharPredTables.isAlphaNum(cp);
      } catch (Throwable t) {
        bad++;
      }
    }
    check("parity: range-oracle sweep clean", bad == 0);
  }

  /**
   * Stable Unicode slow-path corpus: hard-coded GHC-parity expectations
   * for scripts, letter modifiers, full-width forms and Roman numerals.
   * Each row is {cp, space, upper, lower, alpha, alphanum}.
   */
  private static void slowPathCorpus() {
    int[][] rows = {
        {0x0100, 0, 1, 0, 1, 1}, // A-macron (Lu)
        {0x0101, 0, 0, 1, 1, 1}, // a-macron (Ll)
        {0x01C5, 0, 1, 0, 1, 1}, // DZ caron (Lt counts as upper)
        {0x02B0, 0, 0, 0, 1, 1}, // modifier h (Lm)
        {0x0391, 0, 1, 0, 1, 1}, // Alpha (Lu)
        {0x03B1, 0, 0, 1, 1, 1}, // alpha (Ll)
        {0x03C2, 0, 0, 1, 1, 1}, // final sigma (Ll)
        {0x0416, 0, 1, 0, 1, 1}, // Zhe (Lu)
        {0x0436, 0, 0, 1, 1, 1}, // zhe (Ll)
        {0x05D0, 0, 0, 0, 1, 1}, // alef (Lo)
        {0x0627, 0, 0, 0, 1, 1}, // arabic alef (Lo)
        {0x0905, 0, 0, 0, 1, 1}, // devanagari a (Lo)
        {0x3042, 0, 0, 0, 1, 1}, // hiragana a (Lo)
        {0x30A2, 0, 0, 0, 1, 1}, // katakana a (Lo)
        {0x4E2D, 0, 0, 0, 1, 1}, // CJK (Lo)
        {0xFF21, 0, 1, 0, 1, 1}, // full-width A (Lu)
        {0xFF41, 0, 0, 1, 1, 1}, // full-width a (Ll)
        {0xFF11, 0, 0, 0, 0, 1}, // full-width 1 (Nd: alnum only)
        {0x2167, 0, 0, 0, 0, 1}, // roman VIII (Nl: alnum only)
        {0x2173, 0, 0, 0, 0, 1}, // roman iv (Nl: alnum only)
        {0x00B2, 0, 0, 0, 0, 1}, // superscript 2 (No: alnum only)
        {0x00BD, 0, 0, 0, 0, 1}, // vulgar half (No: alnum only)
        {0x0300, 0, 0, 0, 0, 0}, // combining grave (Mn; pins <=0x377 arm)
        {0x0378, 0, 0, 0, 0, 0}, // unassigned (pins 0x378 getType path)
        {0x1680, 1, 0, 0, 0, 0}, // ogham space mark (Zs)
        {0x2000, 1, 0, 0, 0, 0}, // en quad (Zs)
        {0x200A, 1, 0, 0, 0, 0}, // hair space (Zs)
        {0x202F, 1, 0, 0, 0, 0}, // narrow nbsp (Zs)
        {0x205F, 1, 0, 0, 0, 0}, // medium math space (Zs)
        {0x3000, 1, 0, 0, 0, 0}, // ideographic space (Zs)
        {0xD800, 0, 0, 0, 0, 0}, // lone surrogate
        {0xDFFF, 0, 0, 0, 0, 0}, // lone surrogate
        {0xE000, 0, 0, 0, 0, 0}, // private use (Co)
        {0xFFFE, 0, 0, 0, 0, 0}, // noncharacter
        {0xFFFF, 0, 0, 0, 0, 0}, // noncharacter
        {0x10FFFF, 0, 0, 0, 0, 0}, // max, unassigned
    };
    int bad = 0;
    for (int[] r : rows) {
      int cp = r[0];
      boolean[] got = {
          CharPredTables.isSpace(cp), CharPredTables.isUpper(cp),
          CharPredTables.isLower(cp), CharPredTables.isAlpha(cp),
          CharPredTables.isAlphaNum(cp)};
      for (int i = 0; i < 5; i++) {
        if (got[i] != (r[i + 1] == 1)) {
          System.out.println("MISMATCH U+" + Integer.toHexString(cp) + " leg " + i);
          bad++;
        }
      }
    }
    check("parity: slow-path corpus exact", bad == 0);
  }

  /** Unicode traps that must answer exactly (GHC parity). */
  private static void unicodeTraps() {
    // Line/paragraph separators are Zl/Zp, not Zs: not spaces.
    check("trap: U+2028 not space", !CharPredTables.isSpace(0x2028));
    check("trap: U+2029 not space", !CharPredTables.isSpace(0x2029));
    // Zero-width space is Cf: not a space.
    check("trap: U+200B not space", !CharPredTables.isSpace(0x200B));
    check("trap: U+FEFF not space", !CharPredTables.isSpace(0xFEFF));
    // NEL is Cc: not a space.
    check("trap: U+0085 not space", !CharPredTables.isSpace(0x0085));
    // Letter-like So is not alpha.
    check("trap: U+24B6 not alpha", !CharPredTables.isAlpha(0x24B6));
    check("trap: U+24B6 not alphanum", !CharPredTables.isAlphaNum(0x24B6));
    // Titlecase counts as upper but not lower.
    check("trap: U+01C5 upper", CharPredTables.isUpper(0x01C5));
    check("trap: U+01C5 not lower", !CharPredTables.isLower(0x01C5));
    // Roman-numeral Nl is alnum but neither alpha nor lower.
    check("trap: U+2173 alphanum", CharPredTables.isAlphaNum(0x2173));
    check("trap: U+2173 not alpha", !CharPredTables.isAlpha(0x2173));
    check("trap: U+2173 not lower", !CharPredTables.isLower(0x2173));
    // Full-width digit is alnum but not a digit.
    check("trap: U+FF11 not digit", !CharPredTables.isDigit(0xFF11));
    check("trap: U+FF11 alphanum", CharPredTables.isAlphaNum(0xFF11));
  }

  /**
   * Show-byte fold value parity: the digit loops behind
   * {@code bernoulli} / {@code digits-of-e} / {@code json-parse-render}
   * must render every byte exactly (sums, lengths, per-byte
   * {@code isDigit} over the show bytes, sign-byte accounting).
   */
  private static void showByteFoldParity() {
    BigInteger[] vec = {
        BigInteger.ZERO,
        BigInteger.ONE,
        BigInteger.valueOf(-1),
        BigInteger.valueOf(42),
        BigInteger.valueOf(-42000),
        BigInteger.valueOf(Long.MAX_VALUE),
        BigInteger.valueOf(Long.MIN_VALUE),
        BigInteger.TWO.pow(256).add(BigInteger.valueOf(12345)),
        BigInteger.TWO.pow(256).negate().subtract(BigInteger.valueOf(7)),
        BigInteger.TEN.pow(40).add(BigInteger.ONE),
        BigInteger.TEN.pow(100).subtract(BigInteger.ONE),
        new BigInteger("2718281828459045235360287471352662497757247093699959574966967627"),
    };
    int bad = 0;
    for (BigInteger v : vec) {
      Object con = conInteger(v);
      String rendered = v.toString();
      long wantSum = 0;
      for (byte x : rendered.getBytes()) {
        wantSum += x & 0xFFL;
      }
      long foldedSum = BigNatOps.foldShowBytes(con, 0L, (acc, b) -> acc + b);
      long foldedLen = BigNatOps.foldShowBytes(con, 0L, (acc, b) -> acc + 1);
      long foldedDigits = BigNatOps.foldShowBytes(
          con, 0L, (acc, b) -> acc + (CharPredTables.isDigit((int) (b & 0xFF)) ? 1 : 0));
      long wantDigits = rendered.startsWith("-") ? rendered.length() - 1 : rendered.length();
      boolean bytesAscii =
          BigNatOps.foldShowBytes(con, 1L, (acc, b) -> acc & (b < 0 ? 0L : 1L)) == 1L;
      if (foldedSum != wantSum || foldedLen != rendered.length()
          || foldedDigits != wantDigits || !bytesAscii) {
        System.out.println("SHOW-MISMATCH " + v);
        bad++;
      }
    }
    check("parity: show-byte folds exact", bad == 0);
  }

  /** The three families own exactly their primops (no drift, no extras). */
  private static void familyOwnership() {
    check("parity: char family owns 7 primops",
        new CharFamily().emitters().keySet().equals(Set.of(
            "ord#", "eqChar#", "neChar#", "ltChar#", "leChar#", "gtChar#", "geChar#")));
    check("parity: indexchar family owns 1 primop",
        new IndexCharFamily().emitters().keySet().equals(Set.of("indexCharOffAddr#")));
    check("parity: showbytes family owns 2 primops",
        new ShowBytesFamily().emitters().keySet().equals(Set.of(
            "integerToStringBytes#", "foldByteArrayLinear#")));
  }

  /**
   * Every hot predicate helper stays under the 325-byte C2
   * {@code FreqInlineSize} budget, measured from this JVM's real class
   * bytes for {@code CharPredTables} (exact Unicode boundaries above are
   * unaffected: this only measures).
   */
  private static void codeSizeBudget() throws Exception {
    Map<String, Integer> sizes = codeSizes("ghcjvm/rts/CharPredTables.class");
    String[] hot = {"isAscii", "isDigit", "isOctDigit", "isHexDigit", "isSpace",
        "isUpper", "isLower", "isAlpha", "isAlphaNum"};
    int bad = 0;
    for (String m : hot) {
      Integer n = sizes.get(m);
      System.out.println("codesize " + m + "=" + n);
      if (n == null || n > 325) {
        bad++;
      }
    }
    check("parity: hot helpers fit FreqInlineSize", bad == 0);
  }

  /** Minimal class-file reader: method name to Code code_length. */
  private static Map<String, Integer> codeSizes(String resource) throws Exception {
    byte[] bytes;
    try (var in = CharPredTables.class.getClassLoader().getResourceAsStream(resource)) {
      if (in == null) {
        throw new IllegalStateException("missing resource " + resource);
      }
      bytes = in.readAllBytes();
    }
    int[] pos = {0};
    java.util.function.IntSupplier u1 = () -> bytes[pos[0]++] & 0xFF;
    java.util.function.IntSupplier u2 = () -> (u1.getAsInt() << 8) | u1.getAsInt();
    java.util.function.LongSupplier u4 = () ->
        ((long) u1.getAsInt() << 24) | ((long) u1.getAsInt() << 16)
            | ((long) u1.getAsInt() << 8) | (long) u1.getAsInt();
    if (u4.getAsLong() != 0xCAFEBABEL) {
      throw new IllegalStateException("bad class magic");
    }
    u2.getAsInt();
    u2.getAsInt();
    int cpCount = u2.getAsInt();
    String[] utf8 = new String[cpCount];
    for (int i = 1; i < cpCount; i++) {
      int tag = u1.getAsInt();
      switch (tag) {
        case 1 -> {
          int n = u2.getAsInt();
          utf8[i] = new String(bytes, pos[0], n, java.nio.charset.StandardCharsets.UTF_8);
          pos[0] += n;
        }
        case 3, 4 -> pos[0] += 4;
        case 5, 6 -> {
          pos[0] += 8;
          i++;
        }
        case 7, 8, 16, 19, 20 -> pos[0] += 2;
        case 9, 10, 11, 12, 17, 18 -> pos[0] += 4;
        case 15 -> pos[0] += 3;
        default -> throw new IllegalStateException("bad cp tag " + tag);
      }
    }
    pos[0] += 6; // access, this, super
    int ifaces = u2.getAsInt();
    pos[0] += 2 * ifaces;
    int fields = u2.getAsInt();
    for (int f = 0; f < fields; f++) {
      pos[0] += 6; // access, name, descriptor; the count follows
      int attrs = u2.getAsInt();
      for (int a = 0; a < attrs; a++) {
        pos[0] += 2;
        pos[0] += (int) u4.getAsLong();
      }
    }
    Map<String, Integer> out = new LinkedHashMap<>();
    int methods = u2.getAsInt();
    for (int m = 0; m < methods; m++) {
      pos[0] += 2; // access
      String name = utf8[u2.getAsInt()];
      pos[0] += 2; // descriptor
      int attrs = u2.getAsInt();
      for (int a = 0; a < attrs; a++) {
        String aname = utf8[u2.getAsInt()];
        int len = (int) u4.getAsLong();
        if ("Code".equals(aname)) {
          pos[0] += 4; // max_stack, max_locals
          out.put(name, (int) u4.getAsLong());
          pos[0] += len - 8;
        } else {
          pos[0] += len;
        }
      }
    }
    return out;
  }

  // ------------------------------------------------------------ negative

  /** Every refusal shape stays fail-closed with a pinned reason. */
  private static void foldShowRefusals() {
    // Char literal seed (non-numeric).
    {
      FoldShowLowering.drainStats();
      FoldShowLowering.drainRefusal();
      Lit ch = new Lit("char", null, "x", null, null, null, null, null);
      LetE group = foldShowGroupLit(ch, boxedCharConsumer());
      LetE out = FoldShowLowering.rewriteLet(group, charCtors(), Set.of());
      check("refusal: char seed refuses", out == group);
      check("refusal: char seed pins reason",
          FoldShowLowering.drainRefusal().contains("numeric literal seed"));
    }
    // Unknown number-lane name (the exception-free lookup answers null).
    {
      FoldShowLowering.drainStats();
      FoldShowLowering.drainRefusal();
      Lit weird = new Lit("number", "frobnicate", "1", null, null, null, null, null);
      LetE group = foldShowGroupLit(weird, boxedCharConsumer());
      LetE out = FoldShowLowering.rewriteLet(group, charCtors(), Set.of());
      check("refusal: unknown lane refuses", out == group);
      check("refusal: unknown lane records no fuse",
          FoldShowLowering.drainStats().fusedLoops() == 0);
      check("refusal: unknown lane pins reason",
          FoldShowLowering.drainRefusal().contains("numeric literal seed"));
    }
    // Void-lane number name refuses (void carries no lane).
    {
      FoldShowLowering.drainStats();
      FoldShowLowering.drainRefusal();
      Lit vd = new Lit("number", "void", "1", null, null, null, null, null);
      LetE group = foldShowGroupLit(vd, boxedCharConsumer());
      LetE out = FoldShowLowering.rewriteLet(group, charCtors(), Set.of());
      check("refusal: void lane refuses", out == group);
      check("refusal: void lane pins reason",
          FoldShowLowering.drainRefusal().contains("numeric literal seed"));
    }
    // Unbound variable seed.
    {
      FoldShowLowering.drainStats();
      FoldShowLowering.drainRefusal();
      LetE group = foldShowGroupUnboundVar();
      LetE out = FoldShowLowering.rewriteLet(group, charCtors(), Set.of());
      check("refusal: unbound seed refuses", out == group);
      check("refusal: unbound seed pins reason",
          FoldShowLowering.drainRefusal().contains("locally bound"));
    }
    // Non-show producer.
    {
      FoldShowLowering.drainStats();
      FoldShowLowering.drainRefusal();
      LetE group = foldNonShowGroup();
      LetE out = FoldShowLowering.rewriteLet(group, charCtors(), Set.of());
      check("refusal: non-show refuses", out == group);
      check("refusal: non-show pins reason",
          FoldShowLowering.drainRefusal().contains("recognized show producer"));
    }
    // Missing C# constructor.
    {
      FoldShowLowering.drainStats();
      FoldShowLowering.drainRefusal();
      LetE group = foldShowGroupLit(intLit("0"), boxedCharConsumer());
      LetE out = FoldShowLowering.rewriteLet(group, Map.of(), Set.of());
      check("refusal: missing C# refuses", out == group);
      check("refusal: missing C# pins reason",
          !FoldShowLowering.drainRefusal().isEmpty());
    }
  }

  // ------------------------------------------------------------ builders

  private static boolean isFused(LetE out) {
    return out != null && goArity(out) == 4
        && mentionsPrimop(out, "integerToStringBytes#")
        && mentionsPrimop(out, "indexWord8Array#")
        && mentionsApp(out, "foldl'");
  }

  /**
   * Fused with the legacy higher-order consumer call (5-formal
   * {@code go}): the byte walk and slow leg are present, but the
   * consumer did not inline (here: its accumulator rep differs from the
   * seed lane, so the gate conservatively keeps the call).
   */
  private static boolean isLegacyFused(LetE out) {
    return out != null && goArity(out) == 5
        && mentionsPrimop(out, "integerToStringBytes#")
        && mentionsPrimop(out, "indexWord8Array#")
        && mentionsApp(out, "foldl'")
        && mentionsApp(out, "f");
  }

  /**
   * Arity of the fused recursive loop: the single-closure recursive
   * {@code let} the rewrite nests inside the kept outer binds. -1 when the
   * shape is absent, -2 when several recursive loops appear.
   */
  private static int goArity(Expr out) {
    ArrayList<Expr> work = new ArrayList<>();
    if (out != null) {
      work.add(out);
    }
    int arity = -1;
    while (!work.isEmpty()) {
      Expr x = work.remove(work.size() - 1);
      if (x instanceof LetE l) {
        if (l.rec() && l.binds().size() == 1
            && l.binds().get(0).rhs() instanceof Closure cl) {
          if (arity != -1) {
            return -2;
          }
          arity = cl.args().size();
        }
      }
      pushChildren(work, x);
    }
    return arity;
  }

  private static void pushChildren(ArrayList<Expr> work, Expr x) {
    if (x instanceof OpE || x instanceof App || x instanceof ConE || x instanceof LitE) {
      // Call/constructor arguments and literals: no child expressions.
    } else if (x instanceof CaseE c) {
      work.add(c.scrut());
      for (Alt a : c.alts()) {
        work.add(a.rhs());
      }
    } else if (x instanceof LetE l) {
      for (Bind b : l.binds()) {
        if (b.rhs() instanceof Closure cl) {
          work.add(cl.body());
        }
      }
      work.add(l.body());
    } else if (x instanceof TickE t) {
      work.add(t.body());
    }
  }

  private static boolean mentionsApp(Expr e, String name) {
    ArrayList<Expr> work = new ArrayList<>();
    if (e != null) {
      work.add(e);
    }
    while (!work.isEmpty()) {
      Expr x = work.remove(work.size() - 1);
      if (x instanceof App a && name.equals(a.fun().name())) {
        return true;
      }
      pushChildren(work, x);
    }
    return false;
  }

  private static boolean mentionsPrimop(Expr e, String name) {
    ArrayList<Expr> work = new ArrayList<>();
    if (e != null) {
      work.add(e);
    }
    while (!work.isEmpty()) {
      Expr x = work.remove(work.size() - 1);
      if (x instanceof OpE o && name.equals(o.op().name())) {
        return true;
      }
      pushChildren(work, x);
    }
    return false;
  }

  private static boolean mentionsCon(Expr e, String name) {
    ArrayList<Expr> work = new ArrayList<>();
    if (e != null) {
      work.add(e);
    }
    while (!work.isEmpty()) {
      Expr x = work.remove(work.size() - 1);
      if (x instanceof ConE c && name.equals(c.con().name())) {
        return true;
      }
      pushChildren(work, x);
    }
    return false;
  }

  private static boolean mentionsConRhs(Expr e, String name) {
    ArrayList<Expr> work = new ArrayList<>();
    if (e != null) {
      work.add(e);
    }
    while (!work.isEmpty()) {
      Expr x = work.remove(work.size() - 1);
      if (x instanceof LetE l) {
        for (Bind b : l.binds()) {
          if (b.rhs() instanceof ConRhs c && name.equals(c.con().name())) {
            return true;
          }
        }
      }
      pushChildren(work, x);
    }
    return false;
  }

  /**
   * The inline renames freshly (no capture): every binder key the rewrite
   * introduces (absent from the input group) occurs exactly once in the
   * output, and every pre-existing key keeps its input multiplicity (the
   * original consumer closure is retained verbatim, shadowing included).
   */
  private static boolean inlineRenamesFresh(LetE pre, LetE post) {
    Map<String, Integer> before = binderCounts(pre);
    Map<String, Integer> after = binderCounts(post);
    for (Map.Entry<String, Integer> e : after.entrySet()) {
      Integer was = before.get(e.getKey());
      if (was == null) {
        if (e.getValue() != 1) {
          System.out.println("DUPKEY fresh " + e.getKey());
          return false;
        }
      } else if (!was.equals(e.getValue())) {
        System.out.println("DUPKEY moved " + e.getKey()
            + " was=" + was + " now=" + e.getValue());
        return false;
      }
    }
    return true;
  }

  /** Multiset of binder keys in the tree (lets, cases, alts, closure args). */
  private static Map<String, Integer> binderCounts(Expr e) {
    ArrayList<Expr> work = new ArrayList<>();
    if (e != null) {
      work.add(e);
    }
    Map<String, Integer> out = new LinkedHashMap<>();
    while (!work.isEmpty()) {
      Expr x = work.remove(work.size() - 1);
      if (x instanceof LetE l) {
        for (Bind b : l.binds()) {
          out.merge(b.binder().id().key(), 1, Integer::sum);
          if (b.rhs() instanceof Closure cl) {
            for (Binder a : cl.args()) {
              out.merge(a.id().key(), 1, Integer::sum);
            }
            work.add(cl.body());
          }
        }
        work.add(l.body());
      } else if (x instanceof CaseE c) {
        out.merge(c.binder().id().key(), 1, Integer::sum);
        work.add(c.scrut());
        for (Alt a : c.alts()) {
          for (Binder ab : a.binders()) {
            out.merge(ab.id().key(), 1, Integer::sum);
          }
          work.add(a.rhs());
        }
      } else {
        pushChildren(work, x);
      }
    }
    return out;
  }

  // ------------------------------------------------------------ RTS values

  private static Info linkedInfo(String name, int tag, byte[] reps, String[] sems) {
    return Info.constructor(name, tag, reps, sems);
  }

  private static final Info T_IS =
      linkedInfo("IS", 1, new byte[] {Abi.REP_INT}, new String[] {"int"});
  private static final Info T_IP =
      linkedInfo("IP", 2, new byte[] {Abi.REP_REF}, new String[] {"unlifted"});
  private static final Info T_IN =
      linkedInfo("IN", 3, new byte[] {Abi.REP_REF}, new String[] {"unlifted"});

  private static Object conInteger(BigInteger v) {
    if (v.bitLength() <= 63) {
      return new Con.W1(T_IS, v.longValue());
    }
    if (v.signum() > 0) {
      return new Con.R1(T_IP, BigNatOps.fromBigInteger(v));
    }
    return new Con.R1(T_IN, BigNatOps.fromBigInteger(v.negate()));
  }

  // ------------------------------------------------------------ JSTG builders

  private static Ident id(String key, String unit, String module, String name) {
    return new Ident(key, "id", unit, module, "value", name, null, 0);
  }

  private static Ident localId(String name) {
    return new Ident(name, "id", null, null, "value", name, null, 0);
  }

  private static Lit intLit(String value) {
    return new Lit("number", "int", value, null, null, null, null, null);
  }

  private static Closure thunk(Expr body) {
    return new Closure("reentrant", "none", List.of(), List.of(), body, null, false);
  }

  private static Map<String, Constructor> charCtors() {
    return charCtors("GHC.Internal.Types");
  }

  private static Map<String, Constructor> charCtors(String module) {
    Ident tycon = id("Char", "ghc-internal", module, "Char");
    Ident ch = id("C#", "ghc-internal", module, "C#");
    return Map.of("char", new Constructor(ch, tycon, 1, 1, List.of(Rep.INT), "boxed"));
  }

  private static Ident foldlFun() {
    return id("foldl'", "base", "GHC.Internal.List", "foldl'");
  }

  private static Op primop(String name) {
    return new Op("primop", name, null, null, null, null, null);
  }

  private static LetE foldShowGroupLit(Lit seed, Closure consumer) {
    Ident fId = localId("f");
    Ident listId = localId("list");
    Ident nId = localId("n");
    Ident nilId = id("nil", "base", "GHC.Types", "[]");
    List<Bind> binds = new ArrayList<>();
    binds.add(new Bind(new Binder(fId, List.of(Rep.LIFTED), false), consumer));
    Ident showFun = id("$fShowInteger_integerToString'", "base", "GHC.Internal.Show",
        "$fShowInteger_integerToString'");
    binds.add(new Bind(new Binder(listId, List.of(Rep.LIFTED), false),
        thunk(new App(showFun, List.of(new VarArg(nId), new VarArg(nilId))))));
    binds.add(new Bind(new Binder(nId, List.of(Rep.LIFTED), false),
        thunk(new App(nId, List.of()))));
    App fold = new App(foldlFun(),
        List.of(new VarArg(fId), new LitArg(seed), new VarArg(listId)));
    return new LetE(false, false, binds, fold);
  }

  private static LetE foldShowGroupVar(Closure consumer) {
    Ident fId = localId("f");
    Ident zId = localId("z");
    Ident listId = localId("list");
    Ident nId = localId("n");
    Ident nilId = id("nil", "base", "GHC.Types", "[]");
    List<Bind> binds = new ArrayList<>();
    binds.add(new Bind(new Binder(fId, List.of(Rep.LIFTED), false), consumer));
    binds.add(new Bind(new Binder(zId, List.of(Rep.INT), false),
        thunk(new LitE(intLit("0")))));
    Ident showFun = id("$fShowInteger_integerToString'", "base", "GHC.Internal.Show",
        "$fShowInteger_integerToString'");
    binds.add(new Bind(new Binder(listId, List.of(Rep.LIFTED), false),
        thunk(new App(showFun, List.of(new VarArg(nId), new VarArg(nilId))))));
    binds.add(new Bind(new Binder(nId, List.of(Rep.LIFTED), false),
        thunk(new App(nId, List.of()))));
    App fold = new App(foldlFun(),
        List.of(new VarArg(fId), new VarArg(zId), new VarArg(listId)));
    return new LetE(false, false, binds, fold);
  }

  private static LetE foldShowGroupUnboundVar() {
    Ident fId = localId("f");
    Ident zId = localId("zz-missing");
    Ident listId = localId("list");
    Ident nId = localId("n");
    Ident nilId = id("nil", "base", "GHC.Types", "[]");
    List<Bind> binds = new ArrayList<>();
    binds.add(new Bind(new Binder(fId, List.of(Rep.LIFTED), false), boxedCharConsumer()));
    Ident showFun = id("$fShowInteger_integerToString'", "base", "GHC.Internal.Show",
        "$fShowInteger_integerToString'");
    binds.add(new Bind(new Binder(listId, List.of(Rep.LIFTED), false),
        thunk(new App(showFun, List.of(new VarArg(nId), new VarArg(nilId))))));
    binds.add(new Bind(new Binder(nId, List.of(Rep.LIFTED), false),
        thunk(new App(nId, List.of()))));
    App fold = new App(foldlFun(),
        List.of(new VarArg(fId), new VarArg(zId), new VarArg(listId)));
    return new LetE(false, false, binds, fold);
  }

  private static LetE foldNonShowGroup() {
    Ident fId = localId("f");
    Ident zId = localId("z");
    Ident listId = localId("list");
    List<Bind> binds = new ArrayList<>();
    binds.add(new Bind(new Binder(fId, List.of(Rep.LIFTED), false), boxedCharConsumer()));
    binds.add(new Bind(new Binder(zId, List.of(Rep.INT), false),
        thunk(new LitE(intLit("0")))));
    binds.add(new Bind(new Binder(listId, List.of(Rep.LIFTED), false),
        thunk(new App(plainFun(), List.of()))));
    App fold = new App(foldlFun(),
        List.of(new VarArg(fId), new VarArg(zId), new VarArg(listId)));
    return new LetE(false, false, binds, fold);
  }

  private static Ident plainFun() {
    return id("plainList", "base", "GHC.Internal.List", "plainList");
  }

  /**
   * Canonical source consumer {@code \acc c -> acc + ord c - ord '0'}:
   * boxed-{@code Char} second formal, {@code ord} applied as a top-level
   * function (never a let-bound closure, so the inline gate admits it).
   */
  private static Closure boxedCharConsumer() {
    Ident accId = localId("sa");
    Ident chId = localId("sc");
    Ident ordFun = id("ord", "base", "GHC.Unicode", "ord");
    Ident caseId = localId("oc");
    Ident rId = localId("orr");
    Expr step = new CaseE(
        new OpE(primop("+#"),
            List.of(new VarArg(accId), new VarArg(caseId)), List.of(Rep.INT), null),
        new Binder(rId, List.of(Rep.INT), false),
        new AltType("prim", 0, null, Rep.INT),
        List.of(new Alt("default", null, null, List.of(),
            new App(rId, List.of()))));
    Expr body = new CaseE(new App(ordFun, List.of(new VarArg(chId))),
        new Binder(caseId, List.of(Rep.INT), false),
        new AltType("prim", 0, null, Rep.INT),
        List.of(new Alt("default", null, null, List.of(), step)));
    return new Closure("reentrant", "none", List.of(),
        List.of(new Binder(accId, List.of(Rep.INT), false),
            new Binder(chId, List.of(Rep.LIFTED), false)),
        body, List.of(Rep.INT), false);
  }

  /** Legacy shape: the character formal already carries the C# field. */
  private static Closure unboxedFieldConsumer() {
    Ident accId = localId("sa");
    Ident chId = localId("sh");
    Ident rId = localId("or");
    Expr body = new CaseE(
        new OpE(primop("+#"),
            List.of(new VarArg(accId), new VarArg(chId)), List.of(Rep.INT), null),
        new Binder(rId, List.of(Rep.INT), false),
        new AltType("prim", 0, null, Rep.INT),
        List.of(new Alt("default", null, null, List.of(),
            new App(rId, List.of()))));
    return new Closure("reentrant", "none", List.of(),
        List.of(new Binder(accId, List.of(Rep.INT), false),
            new Binder(chId, List.of(Rep.INT), false)),
        body, List.of(Rep.INT), false);
  }

  /** Double-lane consumer for the double literal seed. */
  private static Closure doubleConsumer() {
    Ident accId = localId("da");
    Ident chId = localId("dc");
    Ident ordFun = id("ord", "base", "GHC.Unicode", "ord");
    Ident caseId = localId("doc");
    Ident rId = localId("dor");
    Expr step = new CaseE(
        new OpE(primop("+##"),
            List.of(new VarArg(accId), new VarArg(caseId)), List.of(Rep.DOUBLE), null),
        new Binder(rId, List.of(Rep.DOUBLE), false),
        new AltType("prim", 0, null, Rep.DOUBLE),
        List.of(new Alt("default", null, null, List.of(),
            new App(rId, List.of()))));
    Expr body = new CaseE(new App(ordFun, List.of(new VarArg(chId))),
        new Binder(caseId, List.of(Rep.DOUBLE), false),
        new AltType("prim", 0, null, Rep.DOUBLE),
        List.of(new Alt("default", null, null, List.of(), step)));
    return new Closure("reentrant", "none", List.of(),
        List.of(new Binder(accId, List.of(Rep.DOUBLE), false),
            new Binder(chId, List.of(Rep.LIFTED), false)),
        body, List.of(Rep.DOUBLE), false);
  }

  /**
   * Shadowing consumer: the body reuses the accumulator name inside a
   * nested case and let, forcing the inliner down its renaming path.
   * The fused output must still fuse and keep every binder key unique.
   */
  private static Closure shadowingConsumer() {
    Ident accId = localId("sa");
    Ident chId = localId("sc");
    Ident ordFun = id("ord", "base", "GHC.Unicode", "ord");
    Ident innerAcc = localId("sa");
    Ident caseId = localId("oc");
    Ident rId = localId("orr");
    Expr step = new CaseE(
        new OpE(primop("+#"),
            List.of(new VarArg(innerAcc), new VarArg(caseId)), List.of(Rep.INT), null),
        new Binder(rId, List.of(Rep.INT), false),
        new AltType("prim", 0, null, Rep.INT),
        List.of(new Alt("default", null, null, List.of(),
            new App(rId, List.of()))));
    // The shadow binding is a constant thunk: it never applies a formal,
    // so the inline gate admits the consumer while the shadowing binder
    // still forces the inliner down its renaming path.
    Expr shadowLet = new LetE(false, false,
        List.of(new Bind(new Binder(innerAcc, List.of(Rep.INT), false),
            thunk(new LitE(intLit("1"))))),
        new CaseE(new App(ordFun, List.of(new VarArg(chId))),
            new Binder(caseId, List.of(Rep.INT), false),
            new AltType("prim", 0, null, Rep.INT),
            List.of(new Alt("default", null, null, List.of(), step))));
    return new Closure("reentrant", "none", List.of(),
        List.of(new Binder(accId, List.of(Rep.INT), false),
            new Binder(chId, List.of(Rep.LIFTED), false)),
        shadowLet, List.of(Rep.INT), false);
  }
}
