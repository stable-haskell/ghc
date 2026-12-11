// SPDX-License-Identifier: Apache-2.0
package ghcjvm.compiler;

import static java.lang.constant.ConstantDescs.CD_Long;

import java.lang.classfile.CodeBuilder;
import java.util.LinkedHashMap;
import java.util.Map;
import java.util.Objects;
import java.util.Set;

/**
 * The {@code wordarithmetic} family (Goal 0024 BASE continuation): unsigned
 * {@code Word#} addition/subtraction with carry out, plus the two-word sum
 * and the unsigned wide multiply.
 *
 * <p>Pinned semantics ({@code primops/vendor/primops.txt.pp}): {@code addWordC#}
 * and {@code subWordC#} return the truncated result first and the carry flag
 * second; {@code plusWord2#} returns the high part (carry) first and the low
 * part second; {@code timesWord2#} returns the high word first and the low
 * word second ("Returns (# high, low #)"). The carry is UNSIGNED: 1 iff
 * the addition wrapped
 * ({@code low < a} unsigned), and the borrow is 1 iff {@code a < b} unsigned.
 * A signed-overflow test gives different answers (e.g. {@code (maxBound, 1)}
 * carries without signed overflow; {@code (2^63 - 1, 1)} overflows signed
 * without carry) and must not be substituted.
 *
 * <p>Claims: {@code primops/families/wordarithmetic.json}. Result slots must
 * be distinct from argument slots, as with the sibling multi-result emitters
 * ({@link IntFamily}).
 */
public final class WordArithmeticFamily implements PrimopFamilySpi {
  @Override
  public String id() {
    return "wordarithmetic";
  }

  // B3 allocation hoist: see ArrayFamily.NO_HANDLERS (one static per empty
  // registry; the dispatch fill and S3 gates query these per instantiation).
  private static final Map<String, Handler> NO_HANDLERS = Map.of();
  private static final Set<String> NO_CODEGEN_OWNED = Set.of();
  private static final Set<String> NO_CONTROL_EFFECTS = Set.of();

  @Override
  public Map<String, Handler> handlers() {
    return NO_HANDLERS;
  }

  /**
   * B3 cold arity-refusal builder (see Note [B3 Arithmetic Families Inline &
   * Alloc] in {@code WordFamily}): the message concat and the {@code
   * IllegalArgumentException} construction live here so the hot entries carry
   * only the length tests plus the throw. Previously a short slot array
   * surfaced as the JVM's own bounds refusal; valid arities emit
   * byte-identical code.
   */
  private static IllegalArgumentException refuseArity(
      String op, int args, int results, int wantArgs, int wantResults) {
    return new IllegalArgumentException(
        "wordarithmetic " + op + " emitter physical slot arity: saw ("
            + args + "," + results + "), want (" + wantArgs + "," + wantResults + ")");
  }

  /** Cold null-slot refusal: fail closed before any emission, with the op named. */
  private static IllegalArgumentException refuseNull(String op) {
    return new IllegalArgumentException(
        "wordarithmetic " + op + " emitter null slot: refusing null builder or slot array");
  }

  /** Slot count with a null-hostile sentinel: a null array saws -1, never 0. */
  private static int slotCount(int[] slots) {
    return slots == null ? -1 : slots.length;
  }

  /** Largest admittable method-local index (JVMS max_locals is u2). */
  private static final int MAX_LOCAL = 0xFFFF;

  /**
   * B3 cold slot-refusal builder: a negative or past-limit slot value
   * names no allocated method local, so it refuses with the op, the lane,
   * and the saw value instead of emitting a corrupt classfile far from
   * the offending primop site. Outlined so hot entries carry no
   * error-string materialization.
   */
  private static IllegalArgumentException refuseSlot(
      String op, String lane, int position, int slot) {
    return new IllegalArgumentException(
        "wordarithmetic " + op + " emitter slot index out of bounds: "
            + lane + " " + position + " saw " + slot + ", want [0, 65535]");
  }

  /**
   * Slot-index bounds gate: every physical slot must name a plausible
   * method local. Runs after the arity gate, so refused shapes keep their
   * arity diagnostic and only exact-arity calls reach the value scan.
   */
  private static void checkSlots(String op, int[] a, int[] r) {
    for (int i = 0; i < a.length; i++) {
      if (a[i] < 0 || a[i] > MAX_LOCAL) {
        throw refuseSlot(op, "arg", i, a[i]);
      }
    }
    for (int i = 0; i < r.length; i++) {
      if (r[i] < 0 || r[i] > MAX_LOCAL) {
        throw refuseSlot(op, "result", i, r[i]);
      }
    }
  }

  /** Null/arity/slot-index guard: fail closed on malformed slots, delegate unchanged otherwise. */
  private static Primops.Emitter checked(String op, int wantArgs, int wantResults,
      Primops.Emitter body) {
    Objects.requireNonNull(op, "wordarithmetic emitter op must not be null");
    Objects.requireNonNull(body,
        "wordarithmetic " + op + " emitter body must not be null");
    return (cb, a, r) -> {
      int sawArgs = slotCount(a);
      int sawResults = slotCount(r);
      if (cb == null || sawArgs < 0 || sawResults < 0) {
        throw refuseNull(op);
      }
      if (sawArgs != wantArgs || sawResults != wantResults) {
        throw refuseArity(op, sawArgs, sawResults, wantArgs, wantResults);
      }
      checkSlots(op, a, r);
      body.emit(cb, a, r);
    };
  }

  private static final Map<String, Primops.Emitter> EMITTERS = buildEmitters();

  private static Map<String, Primops.Emitter> buildEmitters() {
    Map<String, Primops.Emitter> out = new LinkedHashMap<>();
    // addWordC#: (# low sum, carry #).
    out.put("addWordC#", checked("addWordC#", 2, 2, carryOp(false, 0, 1)));
    // subWordC#: (# low difference, borrow #).
    out.put("subWordC#", checked("subWordC#", 2, 2, carryOp(true, 0, 1)));
    // plusWord2#: (# high carry, low sum #); the wide add reverses result order.
    out.put("plusWord2#", checked("plusWord2#", 2, 2, carryOp(false, 1, 0)));
    // timesWord2#: (# high, low #); unsigned 64x64->128 multiply. The low
    // word is the truncated product (identical for signed/unsigned); only
    // the high word needs the unsigned intrinsic. Order matches plusWord2#.
    out.put("timesWord2#", checked("timesWord2#", 2, 2, (cb, a, r) -> {
      cb.lload(a[0]);
      cb.lload(a[1]);
      cb.invokestatic(EmitterSupport.CD_MATH, "unsignedMultiplyHigh", EmitterSupport.JJ_J);
      cb.lstore(r[0]);
      cb.lload(a[0]);
      cb.lload(a[1]);
      cb.lmul();
      cb.lstore(r[1]);
    }));
    return Map.copyOf(out);
  }

  /**
   * Unsigned add/sub with carry out. {@code low} and {@code carry} are indices
   * into the emitter's result slots, so the wide add reuses this shape with
   * the high carry stored first. The flag is exactly 0 or 1.
   *
   * <p>Branch-free carry: {@code compareUnsigned} yields exactly -1, 0 or 1,
   * so {@code >>> 31} maps -1 to 1 and 0/1 to 0 with no branch or merge
   * label. The straight-line shape is smaller and stays C2-friendly; the
   * unsigned comparison itself is unchanged, so carry (sum wrapped below
   * its addend) and borrow (a below b) keep their exact unsigned meaning.
   */
  private static Primops.Emitter carryOp(boolean subtract, int low, int carry) {
    return (cb, a, r) -> {
      cb.lload(a[0]);
      cb.lload(a[1]);
      if (subtract) {
        cb.lsub();
      } else {
        // W279: dup2 duplicates the single sum value, so the carry
        // comparison reuses the stack copy instead of reloading the
        // stored low word (one lload saved per wide add).
        cb.ladd();
        cb.dup2();
      }
      cb.lstore(r[low]);
      if (subtract) {
        // Borrow iff a < b unsigned.
        cb.lload(a[0]);
        cb.lload(a[1]);
      } else {
        // Carry iff the truncated sum wrapped below its addend.
        cb.lload(a[0]);
      }
      // Subtract: the original a,b pair remains under the stored result.
      // Borrow iff a < b unsigned; carry iff sum < a unsigned.
      cb.invokestatic(CD_Long, "compareUnsigned", EmitterSupport.JJ_I);
      cb.bipush(31);
      cb.iushr();
      cb.i2l();
      cb.lstore(r[carry]);
    };
  }

  /**
   * W288 fused word carry-select: the unsigned carry/borrow flag as an
   * {@code int} 0/1 on the stack ({@code compareUnsigned} then {@code
   * >>>31}, no {@code i2l} widening and no flag store) for a following
   * {@code case} scrutinee. Slots and builder are validated before any
   * emission, as in {@link #emitWordCarryBranch}.
   */
  public static void emitWordCarrySelect(CodeBuilder cb, boolean subtract,
      int argA, int argB) {
    checkWordCmpSlots("emitWordCarrySelect", argA, argB);
    Objects.requireNonNull(cb,
        "wordarithmetic emitWordCarrySelect builder must not be null");
    emitWordUnsignedCmp(cb, subtract, argA, argB);
    cb.bipush(31);
    cb.iushr();
  }

  /**
   * W288 fused unsigned word shift-select: shift the word in {@code
   * valSlot} by the {@code Int#} count in {@code shiftSlot} (narrowed with
   * {@code l2i}, the {@code EmitterSupport.shift} shape) and leave the
   * shifted {@code Word#} on the stack -- no result store/reload round
   * trip when a {@code case} scrutinee consumes it directly. Slots and
   * builder are validated before any emission.
   */
  public static void emitWordShiftSelect(CodeBuilder cb, boolean logicalRight,
      int valSlot, int shiftSlot) {
    checkWordCmpSlots("emitWordShiftSelect", valSlot, shiftSlot);
    Objects.requireNonNull(cb,
        "wordarithmetic emitWordShiftSelect builder must not be null");
    cb.lload(valSlot);
    cb.lload(shiftSlot);
    cb.l2i();
    if (logicalRight) {
      cb.lushr();
    } else {
      cb.lshl();
    }
  }

  /**
   * W288 fused {@code timesWord2#} word-select: leave the high (unsigned
   * multiply-high) or low (truncated product) word of {@code aSlot} times
   * {@code bSlot} on the stack, skipping the other result store when a
   * {@code case} scrutinee consumes only one half. Slots and builder are
   * validated before any emission.
   */
  public static void emitTimesWord2Select(CodeBuilder cb, boolean high,
      int argA, int argB) {
    checkWordCmpSlots("emitTimesWord2Select", argA, argB);
    Objects.requireNonNull(cb,
        "wordarithmetic emitTimesWord2Select builder must not be null");
    cb.lload(argA);
    cb.lload(argB);
    if (high) {
      cb.invokestatic(EmitterSupport.CD_MATH, "unsignedMultiplyHigh", EmitterSupport.JJ_J);
    } else {
      cb.lmul();
    }
  }

  /**
   * W279 fused carry-branch: branch to {@code isCarry} iff the unsigned
   * carry ({@code subtract == false}: truncated sum wrapped below its
   * first addend) or borrow ({@code subtract == true}: {@code a < b}
   * unsigned) is 1, straight from {@code Long.compareUnsigned}. No flag
   * is materialized ({@code >>>31}/{@code i2l} skipped) and nothing is
   * boxed; callers whose carry feeds only a conditional jump should use
   * this instead of {@link #carryOp}. Slots are bounds-checked before
   * any emission, so bad shapes refuse fail-closed.
   */
  public static void emitWordCarryBranch(CodeBuilder cb, boolean subtract,
      int argA, int argB, java.lang.classfile.Label isCarry) {
    if (argA < 0 || argA > MAX_LOCAL) {
      throw refuseSlot("emitWordCarryBranch", "arg", 0, argA);
    }
    if (argB < 0 || argB > MAX_LOCAL) {
      throw refuseSlot("emitWordCarryBranch", "arg", 1, argB);
    }
    Objects.requireNonNull(cb, "wordarithmetic emitWordCarryBranch builder must not be null");
    Objects.requireNonNull(isCarry, "wordarithmetic emitWordCarryBranch label must not be null");
    emitWordUnsignedCmp(cb, subtract, argA, argB);
    cb.iflt(isCarry);
  }

  /** Unsigned compare int on the stack: borrow {@code a<b} or carry {@code a+b<a}. */
  private static void emitWordUnsignedCmp(CodeBuilder cb, boolean subtract, int argA, int argB) {
    cb.lload(argA);
    cb.lload(argB);
    if (subtract) {
      // Borrow iff a < b unsigned.
      cb.invokestatic(CD_Long, "compareUnsigned", EmitterSupport.JJ_I);
    } else {
      // Carry iff the truncated sum wrapped below its first addend.
      cb.ladd();
      cb.lload(argA);
      cb.invokestatic(CD_Long, "compareUnsigned", EmitterSupport.JJ_I);
    }
  }

  /**
   * W281-s2d dual-target carry-branch: jump to {@code isCarry} iff the
   * unsigned carry/borrow is 1, else to {@code isNoCarry}, straight from
   * {@code Long.compareUnsigned}. Like {@link #emitWordCarryBranch} no
   * flag word is materialized, and unlike it no 0/1 then {@code
   * tagToEnum#} Bool allocation is needed by a following {@code case}
   * scrutinee. Slots and labels are validated before any emission, so
   * bad shapes refuse fail-closed exactly as the single-target form.
   */
  public static void emitWordCarryBranches(CodeBuilder cb, boolean subtract,
      int argA, int argB, java.lang.classfile.Label isCarry,
      java.lang.classfile.Label isNoCarry) {
    if (argA < 0 || argA > MAX_LOCAL) {
      throw refuseSlot("emitWordCarryBranches", "arg", 0, argA);
    }
    if (argB < 0 || argB > MAX_LOCAL) {
      throw refuseSlot("emitWordCarryBranches", "arg", 1, argB);
    }
    Objects.requireNonNull(cb, "wordarithmetic emitWordCarryBranches builder must not be null");
    Objects.requireNonNull(isCarry,
        "wordarithmetic emitWordCarryBranches isCarry label must not be null");
    Objects.requireNonNull(isNoCarry,
        "wordarithmetic emitWordCarryBranches isNoCarry label must not be null");
    emitWordUnsignedCmp(cb, subtract, argA, argB);
    cb.iflt(isCarry);
    cb.goto_(isNoCarry);
  }

  /** Cold refusal for a bogus unsigned word relation name. */
  private static IllegalArgumentException refuseWordCmp(String op) {
    return new IllegalArgumentException(
        "wordarithmetic not an unsigned word comparison op: " + op);
  }

  /** Cold name gate so fused word sequences refuse before any emission. */
  private static void checkWordCmpName(String name) {
    switch (name) {
      case "eqWord#", "neWord#", "ltWord#", "leWord#", "gtWord#", "geWord#" -> { }
      default -> throw refuseWordCmp(name);
    }
  }

  /** Slot gate shared by the fused unsigned word compare forms. */
  private static void checkWordCmpSlots(String op, int argA, int argB) {
    if (argA < 0 || argA > MAX_LOCAL) {
      throw refuseSlot(op, "arg", 0, argA);
    }
    if (argB < 0 || argB > MAX_LOCAL) {
      throw refuseSlot(op, "arg", 1, argB);
    }
  }

  /** Load two word slots and {@code Long.compareUnsigned}: -1/0/1 unsigned order. */
  private static void unsignedCmp(CodeBuilder cb, int argA, int argB) {
    cb.lload(argA);
    cb.lload(argB);
    cb.invokestatic(CD_Long, "compareUnsigned", EmitterSupport.JJ_I);
  }

  /** Branchless nonzero of the stack-top cmp int (as in {@code CompareFamily}). */
  private static void selectNonzeroCmp(CodeBuilder cb) {
    cb.dup();
    cb.ineg();
    cb.ior();
    cb.bipush(31);
    cb.iushr();
  }

  /**
   * W282-s2b fused unsigned {@code Word#} compare-branch (dual target):
   * {@code compareUnsigned} plus the matching jump straight to
   * {@code isTrue}/{@code isFalse}. Generalizes {@link
   * #emitWordCarryBranches} (carry/borrow are the {@code ltWord#} shape on
   * sum/a) to every unsigned relation, so a {@code case} scrutinee needs
   * no materialized 0/1 flag word and no {@code tagToEnum#} Bool
   * allocation. Name, slots, builder and labels are validated before any
   * emission, so bogus shapes refuse fail-closed.
   */
  public static void emitWordUnsignedCmpBranches(CodeBuilder cb, String name,
      int argA, int argB, java.lang.classfile.Label isTrue,
      java.lang.classfile.Label isFalse) {
    checkWordCmpName(name);
    checkWordCmpSlots("emitWordUnsignedCmpBranches", argA, argB);
    Objects.requireNonNull(cb,
        "wordarithmetic emitWordUnsignedCmpBranches builder must not be null");
    Objects.requireNonNull(isTrue,
        "wordarithmetic emitWordUnsignedCmpBranches isTrue label must not be null");
    Objects.requireNonNull(isFalse,
        "wordarithmetic emitWordUnsignedCmpBranches isFalse label must not be null");
    switch (name) {
      case "eqWord#" -> { unsignedCmp(cb, argA, argB); cb.ifeq(isTrue); }
      case "neWord#" -> { unsignedCmp(cb, argA, argB); cb.ifne(isTrue); }
      case "ltWord#" -> { unsignedCmp(cb, argA, argB); cb.iflt(isTrue); }
      case "leWord#" -> { unsignedCmp(cb, argA, argB); cb.ifle(isTrue); }
      case "gtWord#" -> { unsignedCmp(cb, argA, argB); cb.ifgt(isTrue); }
      case "geWord#" -> { unsignedCmp(cb, argA, argB); cb.ifge(isTrue); }
      default -> throw refuseWordCmp(name);
    }
    cb.goto_(isFalse);
  }

  /**
   * W282-s2b branchless unsigned {@code Word#} compare-select: load the
   * two word slots, {@code compareUnsigned} (-1/0/1), folded to the
   * {@code Int#} 0/1 with ALU only -- no branch over pushed constants,
   * no stored flag word, no boxed Bool. Formulas mirror
   * {@code CompareFamily.selectCmp}; unsigned meaning comes solely from
   * the probe, so {@code Long.MIN_VALUE} edges order after every positive
   * word exactly as {@code ltWord#} spells. Name, slots and builder are
   * validated before any emission.
   */
  public static void emitWordUnsignedCmpSelect(CodeBuilder cb, String name,
      int argA, int argB) {
    checkWordCmpName(name);
    checkWordCmpSlots("emitWordUnsignedCmpSelect", argA, argB);
    Objects.requireNonNull(cb,
        "wordarithmetic emitWordUnsignedCmpSelect builder must not be null");
    switch (name) {
      case "eqWord#" -> { unsignedCmp(cb, argA, argB); selectNonzeroCmp(cb); cb.iconst_1(); cb.ixor(); }
      case "neWord#" -> { unsignedCmp(cb, argA, argB); selectNonzeroCmp(cb); }
      case "ltWord#" -> { unsignedCmp(cb, argA, argB); cb.bipush(31); cb.iushr(); }
      case "leWord#" -> { unsignedCmp(cb, argA, argB); cb.iconst_1(); cb.isub(); selectNonzeroCmp(cb); }
      case "gtWord#" -> { unsignedCmp(cb, argA, argB); cb.iconst_1(); cb.isub(); selectNonzeroCmp(cb); cb.iconst_1(); cb.ixor(); }
      case "geWord#" -> { unsignedCmp(cb, argA, argB); cb.bipush(31); cb.iushr(); cb.iconst_1(); cb.ixor(); }
      default -> throw refuseWordCmp(name);
    }
  }

  @Override
  public Map<String, Primops.Emitter> emitters() {
    return EMITTERS;
  }

  @Override
  public Set<String> codegenOwned() {
    return NO_CODEGEN_OWNED;
  }

  @Override
  public Set<String> controlEffects() {
    return NO_CONTROL_EFFECTS;
  }
}
