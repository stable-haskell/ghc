// SPDX-License-Identifier: Apache-2.0
package ghcjvm.compiler;

import static java.lang.constant.ConstantDescs.CD_Long;
import static java.lang.constant.ConstantDescs.CD_String;
import static java.lang.constant.ConstantDescs.CD_void;

import java.lang.classfile.CodeBuilder;
import java.lang.constant.ClassDesc;
import java.lang.constant.MethodTypeDesc;
import java.util.LinkedHashMap;
import java.util.Map;
import java.util.Objects;
import java.util.Set;

/**
 * The {@code wordquotrem2} family (Goal 0024 wide-Word slice): the double-word
 * unsigned divide {@code quotRemWord2#}.
 *
 * <p>Pinned semantics ({@code primops/vendor/primops.txt.pp},
 * {@code WordQuotRem2Op}): {@code Word# -> Word# -> Word# -> (# Word#, Word# #)}
 * takes the high word of the dividend, then the low word, then the divisor,
 * and requires that the high word be below the divisor. Effect
 * {@code CanFail}, {@code div_like}. Result order is (# quot, rem #).
 *
 * <p>Domain (explicit, never silently defined): valid iff the divisor is
 * nonzero and {@code high < divisor} unsigned. A zero divisor throws
 * {@link ArithmeticException} {@code "/ by zero"}, exactly like
 * {@link Long#divideUnsigned} behind {@code quotWord#}; {@code high >= divisor}
 * (quotient overflow, the x86 {@code div} #DE analogue) throws
 * {@link ArithmeticException} rather than defining a result.
 *
 * <p>Lowering: restoring division over the low word's 64 bits, fully unrolled
 * (the frozen {@link Primops.Emitter} contract supplies only argument/result
 * slots, so the result slots double as accumulators: {@code r[0]} quot,
 * {@code r[1]} rem; no helper class, no allocation). Processing the high word
 * first would emit quotient bits all zero while {@code high < divisor}, so
 * {@code rem} starts at {@code high} and each step shifts in the next low bit,
 * subtracting the divisor (and setting the quotient bit) iff the shifted
 * remainder reaches it. Per step {@code rem < d} is restored and the
 * subtracted value is exact, so the final pair equals the 128-by-64 unsigned
 * quotient and remainder, with the quotient fitting 64 bits. The
 * high-word guard's unsigned order test is inlined as a sign-flip
 * compare (see {@code emitUnsignedGeCmp}); the restoring loop keeps
 * its signed shortcut plus library compare per step.
 *
 * <p>B3 intword slice: both divide descriptors are the shared
 * {@link EmitterSupport#JJ_J}/{@link EmitterSupport#JJ_I} statics (no
 * per-emit {@code MethodTypeDesc} allocation); the registries are static
 * instances (no per-call {@code Map.of}/{@code Set.of}); the physical-slot
 * arity refusal is a shared cold builder; and the two divide refusals are
 * outlined cold blocks after {@code done} so the hot path stays linear and
 * well under the C2 {@code FreqInlineSize} (325 B) budget.
 *
 * <p>Claims: {@code primops/families/wordquotrem2.json}. Result slots must be
 * distinct from argument slots, as with the sibling multi-result emitters.
 */
public final class WordQuotRem2Family implements PrimopFamilySpi {
  @Override
  public String id() {
    return "wordquotrem2";
  }

  // B3 intword static registries: the dispatch fill and S3 gates query these
  // per instantiation, so fresh per-call maps/sets would allocate with zero
  // information.
  private static final Map<String, Handler> NO_HANDLERS = Map.of();
  private static final Set<String> NO_CODEGEN_OWNED = Set.of();
  private static final Set<String> NO_CONTROL_EFFECTS = Set.of();

  @Override
  public Map<String, Handler> handlers() {
    return NO_HANDLERS;
  }

  private static final ClassDesc CD_ARITHMETIC_EXCEPTION =
      ClassDesc.of("java.lang.ArithmeticException");
  private static final MethodTypeDesc MT_STRING_VOID =
      MethodTypeDesc.of(CD_void, CD_String);

  /*
   * Note [Wave 205 WordQuotRem2 Emitter Slot Guards]
   * ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
   * The divider below indexes the physical slot arrays directly (a[0..2],
   * r[0..1]), so a short array used to surface as the JVM's own bounds
   * refusal with no op attribution, a null carrier or slot array as a raw
   * NullPointerException, and a negative or past-limit (> 0xFFFF, JVMS
   * max_locals is u2) slot value was silently emitted into the classfile
   * far from the offending primop site. The row is therefore wrapped in
   * checked(op, wantArgs, wantResults) (the ArrayFamily precedent) with
   * precedence null, arity, slot values, emit: a null builder refuses with
   * the attributed null-builder diagnostic, a null slot array saws -1
   * (never 0, so it cannot alias a valid zero-width shape) and lands in
   * the attributed arity diagnostic, and a negative or past-limit slot
   * value refuses with the op-attributed slot diagnostic; an exact-arity,
   * in-bounds call delegates unchanged. Valid arities emit byte-identical
   * bodies. The divide-by-zero and high-word overflow refusals stay inside
   * the emitted code (the cold ArithmeticException arms).
   *
   * B3 cold builders: the {@code checked} guard keeps only the tests plus
   * the throws on the hot path; the message concat and the {@code
   * IllegalArgumentException} construction live here so every hot entry
   * stays well under the 325 B C2 inline budget.
   */
  private static IllegalArgumentException refuseArity(
      String op, int args, int results, int wantArgs, int wantResults) {
    return new IllegalArgumentException(
        "wordquotrem2 ".concat(op).concat(" emitter physical slot arity: saw (")
            .concat(Integer.toString(args)).concat(",")
            .concat(Integer.toString(results)).concat("), want (")
            .concat(Integer.toString(wantArgs)).concat(",")
            .concat(Integer.toString(wantResults)).concat(")"));
  }

  /** Slot count with a null-hostile sentinel: a null array saws -1, never 0. */
  private static int slotCount(int[] slots) {
    return slots == null ? -1 : slots.length;
  }

  /**
   * B3 cold null-builder refusal builder (ArrayFamily parity): a null
   * {@code CodeBuilder} refuses with an attributed {@code
   * IllegalArgumentException} naming the op instead of escaping as a raw
   * {@code NullPointerException} inside the classfile API. Outlined so hot
   * entries carry no error-string materialization.
   */
  private static IllegalArgumentException refuseBuilder(String op) {
    return new IllegalArgumentException(
        "wordquotrem2 ".concat(op).concat(" emitter null CodeBuilder"));
  }

  /** Largest admittable method-local index (JVMS max_locals is u2). */
  private static final int MAX_LOCAL = 0xFFFF;

  /**
   * B3 cold slot-refusal builder: a negative or past-limit slot value
   * names no allocated method local, so it refuses with the op, the lane,
   * and the saw value instead of emitting a corrupt classfile far from
   * the offending primop site. Previously a negative slot was silently
   * emitted. The upper method-frame bound stays the verifier's domain
   * (plain emitters carry no frame).
   */
  private static IllegalArgumentException refuseSlot(
      String op, String lane, int position, int slot) {
    return new IllegalArgumentException(
        "wordquotrem2 ".concat(op).concat(" emitter slot index out of bounds: ")
            .concat(lane).concat(" ").concat(Integer.toString(position))
            .concat(" saw ").concat(Integer.toString(slot))
            .concat(", want [0, 65535]"));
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

  /**
   * Null/arity/slot-index guard: fail closed on malformed slots, delegate
   * unchanged otherwise. The (null, [], []) audit probe refuses closed
   * here (fail-closed parity with the ArrayFamily null-builder gate).
   */
  private static Primops.Emitter checked(String op, int wantArgs, int wantResults,
      Primops.Emitter body) {
    Objects.requireNonNull(body,
        "wordquotrem2 ".concat(op).concat(" emitter body must not be null"));
    return (cb, a, r) -> {
      if (cb == null) {
        throw refuseBuilder(op);
      }
      int sawArgs = slotCount(a);
      int sawResults = slotCount(r);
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
    out.put("quotRemWord2#", checked("quotRemWord2#", 3, 2, (cb, a, r) -> {
      var preOk = cb.newLabel();
      var preOk2 = cb.newLabel();
      var fullLoop = cb.newLabel();
      var done = cb.newLabel();
      var coldDivZero = cb.newLabel();
      var coldHigh = cb.newLabel();
      // B3 outlined cold divide refusals: both guards fall through to the
      // hot path; the throwing blocks live after done so the hot linear
      // span carries only loads, compares, and forward branches.
      cb.lload(a[2]);
      cb.lconst_0();
      cb.lcmp();
      cb.ifne(preOk);
      cb.goto_(coldDivZero);
      cb.labelBinding(preOk);
      // High-word guard with the unsigned order test inlined (no call):
      // cmp < 0 iff the high word is unsigned-below the divisor.
      emitUnsignedGeCmp(cb, a[0], a[2]);
      cb.iflt(preOk2);
      cb.goto_(coldHigh);
      cb.labelBinding(preOk2);
      // W3-3: the single-limb fast path. Integer/BigNat division almost
      // always divides with a zero high word; a full 128-bit restoring
      // divide is wasted work there. Both JVM intrinsics implement the
      // exact unsigned semantics quotRemWord2# requires on this path.
      cb.lload(a[0]);
      cb.lconst_0();
      cb.lcmp();
      cb.ifne(fullLoop);
      // Single-division fast path (same discipline as WordFamily.quotRemWord#):
      // q = divideUnsigned(low, d), then r = low - q*d. The zero-divisor and
      // high-word guards above already fired, so both divisions of the old
      // shape would succeed; one division plus a multiply-subtract is exact
      // and halves the division work on the Integer/BigNat 1-limb path.
      cb.lload(a[1]);
      cb.lload(a[2]);
      cb.invokestatic(CD_Long, "divideUnsigned", EmitterSupport.JJ_J);
      cb.lstore(r[0]);
      cb.lload(a[1]);
      cb.lload(r[0]);
      cb.lload(a[2]);
      cb.lmul();
      cb.lsub();
      cb.lstore(r[1]);
      cb.goto_(done);
      cb.labelBinding(fullLoop);
      cb.lload(a[0]);
      cb.lstore(r[1]);
      cb.lconst_0();
      cb.lstore(r[0]);
      for (int i = 63; i >= 0; i--) {
        var sub = cb.newLabel();
        var next = cb.newLabel();
        cb.lload(r[1]);
        cb.dup2();
        cb.iconst_1();
        cb.lshl();
        cb.lload(a[1]);
        cb.bipush(i);
        cb.lushr();
        cb.lconst_1();
        cb.land();
        cb.lor();
        cb.lstore(r[1]);
        cb.lconst_0();
        cb.lcmp();
        cb.iflt(sub);
        cb.lload(r[1]);
        cb.lload(a[2]);
        cb.invokestatic(CD_Long, "compareUnsigned", EmitterSupport.JJ_I);
        cb.ifge(sub);
        cb.goto_(next);
        cb.labelBinding(sub);
        cb.lload(r[1]);
        cb.lload(a[2]);
        cb.lsub();
        cb.lstore(r[1]);
        cb.lload(r[0]);
        pushBit(cb, i);
        cb.lor();
        cb.lstore(r[0]);
        cb.labelBinding(next);
      }
      cb.goto_(done);
      // Outlined cold arms (never on the valid hot path).
      cb.labelBinding(coldDivZero);
      throwArithmetic(cb, "/ by zero");
      cb.labelBinding(coldHigh);
      throwArithmetic(cb, "quotRemWord2#: high word >= divisor");
      cb.labelBinding(done);
    }));
    return Map.copyOf(out);
  }

  /**
   * Leaves the signed compare result of the sign-bit-flipped operands
   * on the stack: {@code >= 0} iff the long in {@code remSlot} is
   * unsigned-greater-or-equal to the long in {@code divisorSlot}. The
   * unsigned order test is inlined as two xors and an {@code lcmp}
   * (no call); flipping both sign bits maps the unsigned order onto
   * the signed order exactly, for every divisor width. Used by the
   * high-word guard; the restoring loop keeps its signed shortcut
   * plus library compare, whose two-jump label shape the classfile
   * stack-map generator accepts (an inlined loop compare desyncs it).
   */
  private static void emitUnsignedGeCmp(CodeBuilder cb, int remSlot, int divisorSlot) {
    cb.lload(remSlot);
    cb.ldc(Long.MIN_VALUE);
    cb.lxor();
    cb.lload(divisorSlot);
    cb.ldc(Long.MIN_VALUE);
    cb.lxor();
    cb.lcmp();
  }

  /**
   * Pushes the single-bit long {@code 1L << i} with the shortest
   * constant-pool-free form for the small iconst range: {@code lconst_1}
   * for bit 0, {@code iconst_n}/{@code i2l} for bits 1-2 (values 2 and 4).
   * Wider bits keep the single {@code ldc2_w}; every form pushes exactly
   * one long, so the unrolled restoring-division loop keeps its stack shape.
   */
  private static void pushBit(CodeBuilder cb, int i) {
    if (i == 0) {
      cb.lconst_1();
    } else if (i == 1) {
      cb.iconst_2();
      cb.i2l();
    } else if (i == 2) {
      cb.iconst_4();
      cb.i2l();
    } else {
      cb.ldc(1L << i);
    }
  }

  private static void throwArithmetic(CodeBuilder cb, String message) {
    cb.new_(CD_ARITHMETIC_EXCEPTION);
    cb.dup();
    cb.ldc(message);
    cb.invokespecial(CD_ARITHMETIC_EXCEPTION, "<init>", MT_STRING_VOID);
    cb.athrow();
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
