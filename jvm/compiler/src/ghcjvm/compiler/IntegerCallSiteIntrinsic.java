// SPDX-License-Identifier: Apache-2.0
package ghcjvm.compiler;

/**
 * Wave 32C Pillar 3: call-site classification for {@code
 * ghc-internal:GHC.Internal.Bignum.Integer} fast paths.
 *
 * <p>This class owns the operator tables only (names, opcodes, arities,
 * lanes, totality); bytecode emission lives in {@link Codegen}, which alone
 * can reach its private frame and register helpers. The same tables back
 * the {@link OptimisticEval} Tier-3 admission (eager-emittable workers only)
 * and the saturated-known-external call-site intrinsic in {@code Codegen}.
 */
final class IntegerCallSiteIntrinsic {
  private IntegerCallSiteIntrinsic() {}

  static final String UNIT = "ghc-internal";
  static final String MODULE = "GHC.Internal.Bignum.Integer";
  static final String REAL_MODULE = "GHC.Internal.Real";

  /** Exact-arithmetic {@code Ratio} worker operators (pair result). */
  static final int REAL_REDUCE = 0;
  static final int REAL_PERCENT = 1;
  static final int REAL_PLUS = 2;

  /**
   * Ratio worker opcode for a known-external call, or -1. Matches {@code
   * $w$sreduce} / {@code $w$s%} (2 lifted {@code Integer} args) and {@code
   * $w$s$c+} (4 lifted args), all returning {@code (# Integer, Integer #)}.
   * The unit/module gate keeps user-land same-named functions out.
   */
  static int realOp(Jstg.Ident f) {
    if (f == null || f.name() == null || !UNIT.equals(f.unit())
        || !REAL_MODULE.equals(f.module())) {
      return -1;
    }
    // Length-stratified (B3-2 discipline): lengths 5/7/10 are one name
    // each, so admission is a length switch plus one exact equals test.
    // The null-name guard above keeps the classifier total: a nameless
    // identity used to escape here as a raw NullPointerException from
    // the switch instead of declining fail-closed like sibling probes.
    return switch (f.name().length()) {
      case 5 -> "$w$s%".equals(f.name()) ? REAL_PERCENT : -1;
      case 7 -> "$w$s$c+".equals(f.name()) ? REAL_PLUS : -1;
      case 10 -> "$w$sreduce".equals(f.name()) ? REAL_REDUCE : -1;
      default -> -1;
    };
  }

  /** Arity of a {@code realOp} opcode (2 for reduce/percent, 4 for plus). */
  static int realArity(int op) {
    return op == REAL_PLUS ? 4 : 2;
  }

  /** Binary {@code IS -> IS -> IS} total operators. */
  static final int ADD = 0;
  static final int SUB = 1;
  static final int MUL = 2;
  static final int XOR = 3;
  static final int AND = 4;
  static final int OR = 5;
  /** Binary {@code IS -> IS -> IS} partial operators (divisor/overflow guards). */
  static final int QUOT = 6;
  static final int REM = 7;
  static final int DIV = 8;
  static final int MOD = 9;
  /**
   * Total {@code Integer -> Integer -> Integer} operator: {@code
   * integerGcd} is always non-negative, needs no divisor or overflow
   * guard, and declines (normal imported call) on any unevaluated
   * argument so lazy forcing order is preserved exactly.
   */
  static final int GCD = 13;
  /** Unary construction from an unboxed or boxed value. */
  static final int FROM_INT_SHARP = 10;
  static final int FROM_INT = 11;
  static final int FROM_WORD = 12;
  /** Unboxed comparisons ({@code Int#} result). */
  static final int CMP_EQ = 20;
  static final int CMP_NE = 21;
  static final int CMP_LT = 22;
  static final int CMP_LE = 23;
  static final int CMP_GT = 24;
  static final int CMP_GE = 25;
  /** Unboxed conversions ({@code Int#}/{@code Word#} result). */
  static final int TO_INT = 30;
  static final int TO_WORD = 31;
  /** {@code Integer -> Double#} / {@code Float#} conversions (mirror {@code IntegerFastOps}). */
  static final int TO_DOUBLE = 32;
  static final int TO_FLOAT = 33;
  /** {@code Integer} shifts by an unboxed count (mirror {@code IntegerFastOps}). */
  static final int SHIFT_L = 40;
  static final int SHIFT_R = 41;
  /** Pair results (mirror {@code IntegerFastOps}): truncating / flooring. */
  static final int QUOT_REM = 0;
  static final int DIV_MOD = 1;
  /** Three-way {@code compareInteger} (mirror {@code IntegerFastOps}). */
  static final int COMPARE3 = 26;

  /** True for a call into the known Bignum Integer module. */
  static boolean isKnownIntegerFun(Jstg.Ident f) {
    return f != null && UNIT.equals(f.unit()) && MODULE.equals(f.module());
  }

  /**
   * Binary opcode for {@code name}, or -1 (includes the partial family).
   *
   * <p>B3-2: length-stratified dispatch. Every name shares the {@code
   * integer} prefix: length 9 is {@code Or} alone, length 10 carries the
   * eight 3-letter suffixes, and length 11 is {@code Quot} alone. Each
   * dispatcher stays under C2's {@code FreqInlineSize} and inlines at its
   * call site, with the same fail-closed classification as the single
   * flat switch.
   */
  static int binaryOp(String name) {
    if (name == null) {
      return -1;
    }
    return switch (name.length()) {
      case 9 -> ("integerOr".equals(name) || "orInteger".equals(name)) ? OR : -1;
      case 10 -> binaryOp3(name);
      case 11 -> "integerQuot".equals(name) ? QUOT : -1;
      default -> -1;
    };
  }

  /**
   * Binary opcodes spelled {@code integer} plus three letters (length
   * 10, so index 7 is the suffix's first letter). The two colliding
   * first letters ({@code A} for Add/And, {@code M} for Mul/Mod) fall
   * to exact equals leaves; the reversed-spelling aliases
   * ({@code andInteger} / {@code xorInteger}) keep their own small
   * switch. Every leaf is an exact match, so classification is
   * identical to the flat switch over the same eleven names.
   */
  private static int binaryOp3(String name) {
    if (name.charAt(0) != 'i') {
      return switch (name) {
        case "andInteger" -> AND;
        case "xorInteger" -> XOR;
        default -> -1;
      };
    }
    return switch (name.charAt(7)) {
      case 'A' ->
          "integerAdd".equals(name) ? ADD : ("integerAnd".equals(name) ? AND : -1);
      case 'S' -> "integerSub".equals(name) ? SUB : -1;
      case 'M' ->
          "integerMul".equals(name) ? MUL : ("integerMod".equals(name) ? MOD : -1);
      case 'X' -> "integerXor".equals(name) ? XOR : -1;
      case 'R' -> "integerRem".equals(name) ? REM : -1;
      case 'D' -> "integerDiv".equals(name) ? DIV : -1;
      case 'G' -> "integerGcd".equals(name) ? GCD : -1;
      default -> -1;
    };
  }

  /** True for the infallible total binary operators (never raise, never diverge). */
  static boolean isBinaryTotal(int op) {
    return op == ADD || op == SUB || op == MUL || op == XOR || op == AND || op == OR;
  }

  /** True for binary operators whose fixnum leg must refuse a zero divisor. */
  static boolean needsDivisorGuard(int op) {
    return op == QUOT || op == REM || op == DIV || op == MOD;
  }

  /** True for binary operators whose fixnum leg must refuse on overflow. */
  static boolean needsOverflowGuard(int op) {
    return op == ADD || op == SUB || op == MUL;
  }

  /** Unary {@code IS -> IS} fixnum operators (mirror the eager unary leg). */
  static final int NEGATE = 50;
  static final int ABS = 51;
  static final int SIGNUM = 52;

  /**
   * Unary fixnum opcode for {@code name}, or -1. Length-stratified
   * over the three eager unary workers ({@code integerAbs} length 10;
   * {@code integerNegate} / {@code integerSignum} length 13). Kept as
   * its own table, like {@link #toFloatOp}, so the unary fixnum legs
   * can never be misclassified into a binary lane; the eager emitter
   * joins this probe when it routes its unary leg through the table
   * instead of restating the three name tests.
   */
  static int unaryOp(String name) {
    if (name == null) {
      return -1;
    }
    return switch (name.length()) {
      case 10 -> "integerAbs".equals(name) ? ABS : -1;
      case 13 ->
          "integerNegate".equals(name) ? NEGATE
              : ("integerSignum".equals(name) ? SIGNUM : -1);
      default -> -1;
    };
  }

  /** Construction opcode for {@code name}, or -1. */
  static int fromOp(String name) {
    if (name == null) {
      return -1;
    }
    return switch (name) {
      case "integerFromInt#" -> FROM_INT_SHARP;
      case "integerFromInt" -> FROM_INT;
      case "integerFromWord#" -> FROM_WORD;
      case "word2Integer" -> FROM_WORD;
      default -> -1;
    };
  }

  /**
   * Pair opcode for {@code name}, or -1 (w279-s1c direct entries):
   * {@code integerQuotRem#} / {@code quotRemInteger} truncating,
   * {@code integerDivMod#} / {@code divModInteger} flooring. Mirrors
   * {@code IntegerFastOps.quotRemInteger} / {@code divModInteger}, which
   * answer on raw payloads or evaluated boxes with no temporary
   * {@code Integer} closures.
   */
  static int pairOp(String name) {
    if (name == null) {
      return -1;
    }
    return switch (name) {
      case "integerQuotRem#", "quotRemInteger" -> QUOT_REM;
      case "integerDivMod#", "divModInteger" -> DIV_MOD;
      default -> -1;
    };
  }

  /** Three-way compare opcode for {@code name}, or -1 ({@code compareInteger}). */
  static int compare3Op(String name) {
    return "compareInteger".equals(name) ? COMPARE3 : -1;
  }

  /** Comparison opcode for {@code name}, or -1. */
  static int cmpOp(String name) {
    if (name == null) {
      return -1;
    }
    return switch (name) {
      case "integerEq#" -> CMP_EQ;
      case "integerNe#" -> CMP_NE;
      case "integerLt#" -> CMP_LT;
      case "integerLe#" -> CMP_LE;
      case "integerGt#" -> CMP_GT;
      case "integerGe#" -> CMP_GE;
      default -> -1;
    };
  }

  /** Conversion opcode for {@code name}, or -1. */
  static int toWordOp(String name) {
    if (name == null) {
      return -1;
    }
    return switch (name) {
      case "integerToInt#" -> TO_INT;
      case "integerToWord#", "integer2Word" -> TO_WORD;
      default -> -1;
    };
  }

  /**
   * Float-conversion opcode for {@code name}, or -1. Kept apart from
   * {@link #toWordOp} (whose {@code Int#}/{@code Word#} result lanes the
   * call-site emitter probes today) so a {@code Double#}/{@code Float#}
   * result can never be misclassified into a word lane; the emitter joins
   * this probe when it grows the float lanes. Mirror of {@code
   * IntegerFastOps.evalToFloat}.
   */
  static int toFloatOp(String name) {
    if (name == null) {
      return -1;
    }
    return switch (name) {
      case "integerToDouble#" -> TO_DOUBLE;
      case "integerToFloat#" -> TO_FLOAT;
      default -> -1;
    };
  }

  /**
   * Shift opcode for {@code name}, or -1 (mirror of {@code
   * IntegerFastOps.evalShiftOrNull}; the count operand is unboxed {@code
   * Int#}, unlike the lifted binary family above).
   */
  static int shiftOp(String name) {
    if (name == null) {
      return -1;
    }
    return switch (name) {
      case "integerShiftL#" -> SHIFT_L;
      case "integerShiftR#" -> SHIFT_R;
      default -> -1;
    };
  }

  /**
   * Workers admittable to eager evaluation (Tier-3): total, and emittable in
   * straight-line code with a lazy-bind fallback. Binary partial operators
   * ({@code Quot}/{@code Rem}/{@code Div}/{@code Mod}, which can raise
   * {@code DivideByZero}), comparisons and unboxed conversions (unlifted
   * results cannot fill a lifted slot) stay lazy here; the call-site
   * intrinsic still fast-paths the total binary operators, the partial
   * family with guards, comparisons, conversions, and all three
   * constructions through its normal-call slow path.
   *
   * <p>B3: eager-emittable total worker names as a switch instead of a static
   * {@code Set} probe. The classification is identical (exact name match over
   * the same twelve workers), but every call site avoids the immutable-set
   * hash probe, bucket walk, and string-equals chain; the switch compiles to
   * the same shape as the sibling opcode classifiers above.
   */
  static boolean isEagerWorker(String name) {
    if (name == null) {
      return false;
    }
    // B3-2: length-stratified dispatch over the same twelve workers, so
    // every dispatcher stays under C2's FreqInlineSize and inlines.
    // Lengths: 9 for Or alone, 10 for the other 3-letter suffixes, 13 for
    // Negate/Signum, 14 for FromInt, 15 for FromInt#, 16 for FromWord#.
    // (FromWord# at 16: it sat in the length-15 arm, unreachable, so the
    // eager admission silently declined that constructor; fixed here.)
    return switch (name.length()) {
      case 9 -> "integerOr".equals(name);
      case 10 -> isEagerSuffix3(name);
      case 13 ->
          "integerNegate".equals(name) || "integerSignum".equals(name);
      case 14 -> "integerFromInt".equals(name);
      case 15 -> "integerFromInt#".equals(name);
      case 16 -> "integerFromWord#".equals(name);
      default -> false;
    };
  }

  /**
   * Eager workers spelled {@code integer} plus three letters (length 10;
   * {@code Or} is length 9 and handled inline by the caller).
   */
  private static boolean isEagerSuffix3(String name) {
    // Index 7 is the suffix's first letter (length 10 is checked by the
    // caller): 'A' carries Add/And/Abs (exact equals leaves), the rest
    // are single-name arms. Identical classification to the flat set.
    return switch (name.charAt(7)) {
      case 'A' ->
          "integerAdd".equals(name) || "integerAnd".equals(name)
              || "integerAbs".equals(name);
      case 'S' -> "integerSub".equals(name);
      case 'M' -> "integerMul".equals(name);
      case 'X' -> "integerXor".equals(name);
      default -> false;
    };
  }

  /** Saturated arity of an eager worker (binary 2, constructions 1). */
  static int eagerArity(String name) {
    if (name == null) {
      return -1;
    }
    // B3-2: length-stratified dispatch over the same twelve workers (see
    // isEagerWorker); each dispatcher stays under FreqInlineSize.
    return switch (name.length()) {
      case 9 -> "integerOr".equals(name) ? 2 : -1;
      case 10 -> eagerArity3(name);
      case 13 -> ("integerNegate".equals(name)
          || "integerSignum".equals(name)) ? 1 : -1;
      case 14 -> "integerFromInt".equals(name) ? 1 : -1;
      case 15 -> "integerFromInt#".equals(name) ? 1 : -1;
      case 16 -> "integerFromWord#".equals(name) ? 1 : -1;
      default -> -1;
    };
  }

  /**
   * Arities for {@code integer} plus three letters (length 10): binary 2,
   * Abs 1.
   */
  private static int eagerArity3(String name) {
    return switch (name) {
      case "integerAdd", "integerSub", "integerMul", "integerXor",
          "integerAnd" -> 2;
      case "integerAbs" -> 1;
      default -> -1;
    };
  }

  /**
   * True for an eager worker reference lane: every eager worker takes
   * lifted {@code Integer} boxes except {@code integerFromInt#} and {@code
   * integerFromWord#}, which take unboxed {@code Int#}/{@code Word#}.
   */
  static boolean eagerArgIsRef(String name, int index) {
    if ("integerFromInt#".equals(name) || "integerFromWord#".equals(name)) {
      return false;
    }
    return true;
  }
}
