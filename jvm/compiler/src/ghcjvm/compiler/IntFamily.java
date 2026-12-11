// SPDX-License-Identifier: Apache-2.0
package ghcjvm.compiler;

import static java.lang.constant.ConstantDescs.CD_Double;
import static java.lang.constant.ConstantDescs.CD_String;
import static java.lang.constant.ConstantDescs.CD_void;

import java.lang.classfile.CodeBuilder;
import java.lang.constant.ClassDesc;
import java.lang.constant.MethodTypeDesc;
import java.util.LinkedHashMap;
import java.util.Map;
import java.util.Set;

/**
 * The {@code int} family (SPEC-GEN S2b, R2): {@code Int#} arithmetic, shifts
 * and comparisons plus the conversions the family JSON claims
 * ({@code chr#}/{@code int2Word#} and the int/word to float/double rows,
 * textually in the double/float sections of the old static block).
 * Emitters moved from {@code Primops}; {@code Primops} keeps the
 * {@code Spec} shapes. Claims: {@code primops/families/int.json}.
 */
public final class IntFamily implements PrimopFamilySpi {
  @Override
  public String id() {
    return "int";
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

  // B3 intword slice: the quotient-overflow refusal shares the cold
  // ArithmeticException shape of WordQuotRem2Family (no per-emit
  // descriptor allocation); the hot linear span keeps only loads,
  // compares, and forward branches.
  private static final ClassDesc CD_ARITHMETIC_EXCEPTION =
      ClassDesc.of("java.lang.ArithmeticException");
  private static final MethodTypeDesc MT_STRING_VOID =
      MethodTypeDesc.of(CD_void, CD_String);

  /**
   * Cold arity-refusal builder: the message concat and the {@code
   * IllegalArgumentException} construction live here so the hot entries carry
   * only the length tests plus the throw. Previously a short slot array
   * surfaced as the JVM's own bounds refusal; valid arities emit
   * byte-identical code.
   */
  private static IllegalArgumentException refuseArity(
      String op, int args, int results, int wantArgs, int wantResults) {
    return new IllegalArgumentException(
        "int " + op + " emitter physical slot arity: saw ("
            + args + "," + results + "), want (" + wantArgs + "," + wantResults + ")");
  }

  /** Cold null-slot refusal: fail closed before any emission, with the op named. */
  private static IllegalArgumentException refuseNull(String op) {
    return new IllegalArgumentException(
        "int " + op + " emitter null slot: refusing null builder or slot array");
  }

  /** Largest admittable method-local index (JVMS max_locals is u2). */
  private static final int MAX_LOCAL = 0xFFFF;

  /**
   * B3 cold slot-refusal builder: a negative or past-limit slot value
   * names no allocated method local, so it refuses with the op, the lane,
   * and the saw value instead of emitting a corrupt classfile far from
   * the offending primop site. The upper method-frame bound stays the
   * verifier's domain (plain emitters carry no frame).
   */
  private static IllegalArgumentException refuseSlot(
      String op, String lane, int position, int slot) {
    return new IllegalArgumentException(
        "int " + op + " emitter slot index out of bounds: "
            + lane + " " + position
            + " saw " + slot + ", want [0, 65535]");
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

  /** Arity and null guard: fail closed on malformed slots, delegate unchanged otherwise. */
  private static Primops.Emitter checked(String op, int wantArgs, int wantResults,
      Primops.Emitter body) {
    if (body == null) {
      throw new IllegalArgumentException(
          "int " + op + " emitter body must not be null");
    }
    return (cb, a, r) -> {
      if (cb == null || a == null || r == null) {
        throw refuseNull(op);
      }
      if (a.length != wantArgs || r.length != wantResults) {
        throw refuseArity(op, a.length, r.length, wantArgs, wantResults);
      }
      checkSlots(op, a, r);
      body.emit(cb, a, r);
    };
  }

  /** Register one lane with its physical slot arity behind the shared guard. */
  private static void put(Map<String, Primops.Emitter> out, String name,
      int wantArgs, int wantResults, Primops.Emitter body) {
    out.put(name, checked(name, wantArgs, wantResults, body));
  }

  private static final Map<String, Primops.Emitter> EMITTERS = buildEmitters();

  private static Map<String, Primops.Emitter> buildEmitters() {
    // B3: pre-sized to the 30 registered rows (24 own + 6 compare
    // re-exports); the default capacity would rehash mid-build.
    Map<String, Primops.Emitter> out = new LinkedHashMap<>(64);
    // Int#
    put(out, "+#", 2, 1, EmitterSupport.binary(CodeBuilder::ladd));
    put(out, "-#", 2, 1, EmitterSupport.binary(CodeBuilder::lsub));
    put(out, "*#", 2, 1, EmitterSupport.binary(CodeBuilder::lmul));
    put(out, "addIntC#", 2, 2, signedOverflow(false));
    put(out, "subIntC#", 2, 2, signedOverflow(true));
    put(out, "timesInt2#", 2, 3, (cb, a, r) -> {
      cb.lload(a[0]);
      cb.lload(a[1]);
      cb.invokestatic(EmitterSupport.CD_MATH, "multiplyHigh", EmitterSupport.JJ_J);
      cb.lstore(r[1]);
      cb.lload(a[0]);
      cb.lload(a[1]);
      cb.lmul();
      cb.lstore(r[2]);
      // GHC returns (isHighNeeded, high, low), with signed high and low.
      // The high word is redundant exactly when it sign-extends the low
      // word; the select is branch-free (see CompareFamily.selectNonzero)
      // so this small worker carries no branch at all.
      cb.lload(r[1]);
      cb.lload(r[2]);
      cb.bipush(63);
      cb.lshr();
      cb.lcmp();
      CompareFamily.selectNonzero(cb);
      cb.lstore(r[0]);
    });
    // mulIntMayOflo#: nonzero iff the signed multiply may overflow. The
    // exact sign-extension test (high == low >> 63, as in timesInt2# above)
    // satisfies the vendor conservative contract: zero only on certain
    // no-overflow, with the correct answer for small args.
    put(out, "mulIntMayOflo#", 2, 1, (cb, a, r) -> {
      cb.lload(a[0]);
      cb.lload(a[1]);
      cb.lmul();
      cb.lstore(r[0]);
      cb.lload(a[0]);
      cb.lload(a[1]);
      cb.invokestatic(EmitterSupport.CD_MATH, "multiplyHigh", EmitterSupport.JJ_J);
      cb.lload(r[0]);
      cb.bipush(63);
      cb.lshr();
      cb.lcmp();
      // Branch-free nonzero select (see CompareFamily.selectNonzero).
      CompareFamily.selectNonzero(cb);
      cb.lstore(r[0]);
    });
    // Truncated (JLS 15.17.2/15.17.3) division, matching the pinned native
    // compiler: a zero divisor raises (the raw ldiv/lrem ArithmeticException
    // "/ by zero", before any result store). The one extra unrepresentable
    // row, Long.MIN_VALUE `quot` -1 (the x86 idiv #DE analogue; the JVM's
    // ldiv would wrap it silently), raises via the explicit cold guard in
    // truncQuot/truncQuotRem below: the native oracle raises arithmetic
    // overflow there. remInt# needs no guard: the native oracle stays 0
    // on (MIN_VALUE, -1) and the raw lrem already yields exactly that, so
    // guarding rem would over-refuse a defined result.
    put(out, "quotInt#", 2, 1, IntFamily::truncQuot);
    put(out, "remInt#", 2, 1, EmitterSupport.binary(CodeBuilder::lrem));
    put(out, "andI#", 2, 1, EmitterSupport.binary(CodeBuilder::land));
    put(out, "orI#", 2, 1, EmitterSupport.binary(CodeBuilder::lor));
    put(out, "xorI#", 2, 1, EmitterSupport.binary(CodeBuilder::lxor));
    put(out, "negateInt#", 1, 1, EmitterSupport.unary(CodeBuilder::lneg));
    // B3 pool-free bitwise-not: iconst_m1/i2l carries no ldc2_w entry,
    // bit-exact with the old ldc(-1L) (see Note [B3 Arith Descriptor and
    // Constant Sharing] in EmitterSupport).
    put(out, "notI#", 1, 1, EmitterSupport.unary(EmitterSupport::bitwiseNot));
    put(out, "uncheckedIShiftL#", 2, 1, EmitterSupport.shift(CodeBuilder::lshl));
    put(out, "uncheckedIShiftRA#", 2, 1, EmitterSupport.shift(CodeBuilder::lshr));
    put(out, "uncheckedIShiftRL#", 2, 1, EmitterSupport.shift(CodeBuilder::lushr));
    // Int# comparisons live in CompareFamily (single owning map, same lcmp shape).
    // B3: shared instance (see Note [B3 Indexed Compare Rows]); no
    // throwaway family allocation per IntFamily class-init. Each re-export is
    // registered behind this family's guard so the whole int lane refuses
    // malformed slots with the op-attributed message; valid arities emit the
    // shared shape unchanged.
    for (Map.Entry<String, Primops.Emitter> cmp : CompareFamily.compareEmitters().entrySet()) {
      put(out, cmp.getKey(), 2, 1, cmp.getValue());
    }
    // B3 single-division quotRemInt#: the MIN/-1 guard in truncQuotRem
    // raises before any result store (exactly like the zero divisor, which
    // raises in the leading ldiv), then q = n `quot` d and r = n - q*d via
    // lmul/lsub. Java longs wrap mod 2^64 and q*d + r == n holds over the
    // integers with the sign of n on r, so the multiply-subtract remainder
    // is exact for every definable dividend/divisor pair (truncation
    // identity: n == (n `quot` d)*d + (n `rem` d)). Same discipline as
    // WordFamily.quotRemWord#: callers needing both halves halve the
    // division work, while the single-need quotInt#/remInt# legs keep
    // their lone division.
    put(out, "quotRemInt#", 2, 2, IntFamily::truncQuotRem);
    // Conversions claimed by this family (old conversions section).
    put(out, "int2Word#", 1, 1, EmitterSupport.unary(cb -> {}));
    put(out, "chr#", 1, 1, EmitterSupport.unary(cb -> {}));
    // Conversions claimed by this family (old double section).
    put(out, "int2Double#", 1, 1, (cb, a, r) -> {
      cb.lload(a[0]);
      cb.l2d();
      cb.invokestatic(CD_Double, "doubleToRawLongBits", EmitterSupport.D_J);
      cb.lstore(r[0]);
    });
    put(out, "word2Double#", 1, 1, (cb, a, r) -> {
      EmitterSupport.unsignedToFloating(cb, a[0], true);
      cb.invokestatic(CD_Double, "doubleToRawLongBits", EmitterSupport.D_J);
      cb.lstore(r[0]);
    });
    // Conversions claimed by this family (old float section).
    put(out, "int2Float#", 1, 1, (cb, a, r) -> {
      cb.lload(a[0]);
      cb.l2f();
      EmitterSupport.storeFloat(cb, r[0]);
    });
    put(out, "word2Float#", 1, 1, (cb, a, r) -> {
      EmitterSupport.unsignedToFloating(cb, a[0], false);
      EmitterSupport.storeFloat(cb, r[0]);
    });
    return Map.copyOf(out);
  }

  /**
   * Truncated 64-bit quotient with the native overflow contract: every row
   * keeps the single raw {@code ldiv} except {@code Long.MIN_VALUE / -1},
   * whose 65-bit quotient is unrepresentable. The pinned native compiler
   * raises arithmetic overflow there (the x86 {@code idiv} #DE analogue),
   * while the JVM's {@code ldiv} would wrap silently, so the two forward
   * guard jumps refuse exactly that row through an outlined cold
   * {@link ArithmeticException} (same carrier as divide-by-zero, same
   * cold-block discipline as {@code WordQuotRem2Family}), before any
   * result store. A zero divisor still raises in the {@code ldiv} itself.
   */
  private static void truncQuot(CodeBuilder cb, int[] a, int[] r) {
    var noOverflow = cb.newLabel();
    var done = cb.newLabel();
    var coldOverflow = cb.newLabel();
    cb.lload(a[1]);
    cb.iconst_m1();
    cb.i2l();
    cb.lcmp();
    cb.ifne(noOverflow);
    cb.lload(a[0]);
    cb.ldc(Long.MIN_VALUE);
    cb.lcmp();
    cb.ifne(noOverflow);
    cb.goto_(coldOverflow);
    cb.labelBinding(noOverflow);
    cb.lload(a[0]);
    cb.lload(a[1]);
    cb.ldiv();
    cb.lstore(r[0]);
    cb.goto_(done);
    cb.labelBinding(coldOverflow);
    throwArithmetic(cb, "quotInt#: signed quotient overflow");
    cb.labelBinding(done);
  }

  /**
   * Simultaneous truncated quotient and remainder with the same native
   * overflow contract as {@link #truncQuot}: the MIN/-1 guard raises before
   * either result slot is stored (the remainder would be the exact
   * {@code 0}, but the pair as a whole is undefined natively), then the
   * single-division {@code q = n / d}, {@code r = n - q*d} shape.
   */
  private static void truncQuotRem(CodeBuilder cb, int[] a, int[] r) {
    var noOverflow = cb.newLabel();
    var done = cb.newLabel();
    var coldOverflow = cb.newLabel();
    cb.lload(a[1]);
    cb.iconst_m1();
    cb.i2l();
    cb.lcmp();
    cb.ifne(noOverflow);
    cb.lload(a[0]);
    cb.ldc(Long.MIN_VALUE);
    cb.lcmp();
    cb.ifne(noOverflow);
    cb.goto_(coldOverflow);
    cb.labelBinding(noOverflow);
    cb.lload(a[0]);
    cb.lload(a[1]);
    cb.ldiv();
    cb.lstore(r[0]);
    cb.lload(a[0]);
    cb.lload(r[0]);
    cb.lload(a[1]);
    cb.lmul();
    cb.lsub();
    cb.lstore(r[1]);
    cb.goto_(done);
    cb.labelBinding(coldOverflow);
    throwArithmetic(cb, "quotRemInt#: signed quotient overflow");
    cb.labelBinding(done);
  }

  /** Cold {@link ArithmeticException} construction, never on the hot path. */
  private static void throwArithmetic(CodeBuilder cb, String message) {
    cb.new_(CD_ARITHMETIC_EXCEPTION);
    cb.dup();
    cb.ldc(message);
    cb.invokespecial(CD_ARITHMETIC_EXCEPTION, "<init>", MT_STRING_VOID);
    cb.athrow();
  }

  /**
   * GHC's Int{Add,Sub}COp returns the truncated result then signed overflow.
   * This is the generic pinned-GHC formula, with an unsigned shift producing
   * exactly 0 or 1; an unsigned carry/borrow test would give different answers.
   */
  private static Primops.Emitter signedOverflow(boolean subtract) {
    return (cb, a, r) -> {
      cb.lload(a[0]);
      cb.lload(a[1]);
      if (subtract) {
        cb.lsub();
      } else {
        cb.ladd();
      }
      cb.lstore(r[0]);
      overflowFlag(cb, a[0], a[1], r[0], subtract);
      cb.lstore(r[1]);
    };
  }

  /**
   * Signed-overflow flag as a {@code long} 0/1 on the stack (the extracted
   * tail of {@link #signedOverflow}, byte-identical sequence): both operands
   * and the already-stored truncated result are
   * reloaded, the sign-agreement xor chain is ANDed, and {@code >>>63}
   * folds it to exactly 0 or 1.
   */
  private static void overflowFlag(CodeBuilder cb, int argA, int argB,
      int resultSlot, boolean subtract) {
    cb.lload(argA);
    cb.lload(argB);
    cb.lxor();
    if (!subtract) {
      EmitterSupport.bitwiseNot(cb);
    }
    cb.lload(argA);
    cb.lload(resultSlot);
    cb.lxor();
    cb.land();
    cb.bipush(63);
    cb.lushr();
  }

  private static void checkIntSlot(String op, int position, int slot) {
    if (slot < 0 || slot > MAX_LOCAL) {
      throw refuseSlot(op, "arg", position, slot);
    }
  }

  /**
   * W288 fused add/sub-with-overflow scrutinee: store the truncated result
   * to {@code resultSlot} and leave the overflow flag as an {@code int} 0/1
   * on the stack ({@code l2i} of the {@link #overflowFlag} long), so a
   * following {@code case} branches on the stacked flag instead of a
   * flag store/reload round trip through a second result slot. Slots and
   * builder are validated before any emission.
   */
  public static void emitAddSubIntCSelect(CodeBuilder cb, boolean subtract,
      int argA, int argB, int resultSlot) {
    checkIntSlot("emitAddSubIntCSelect", 0, argA);
    checkIntSlot("emitAddSubIntCSelect", 1, argB);
    checkIntSlot("emitAddSubIntCSelect", 2, resultSlot);
    if (cb == null) {
      throw refuseNull("emitAddSubIntCSelect");
    }
    cb.lload(argA);
    cb.lload(argB);
    if (subtract) {
      cb.lsub();
    } else {
      cb.ladd();
    }
    cb.lstore(resultSlot);
    overflowFlag(cb, argA, argB, resultSlot, subtract);
    cb.l2i();
  }

  /**
   * W288 fused {@code mulIntMayOflo#} dual branch: store the truncated low
   * product to {@code lowSlot}, then jump straight to {@code isTrue} iff
   * the exact sign-extension test fails (high differs from
   * {@code low >> 63}), else to {@code isFalse}. No 0/1 flag word is
   * materialized for a following {@code case} scrutinee. Slots, labels
   * and builder are validated before any emission.
   */
  public static void emitMulIntMayOfloBranches(CodeBuilder cb, int argA, int argB,
      int lowSlot, java.lang.classfile.Label isTrue,
      java.lang.classfile.Label isFalse) {
    checkIntSlot("emitMulIntMayOfloBranches", 0, argA);
    checkIntSlot("emitMulIntMayOfloBranches", 1, argB);
    checkIntSlot("emitMulIntMayOfloBranches", 2, lowSlot);
    if (cb == null || isTrue == null || isFalse == null) {
      throw refuseNull("emitMulIntMayOfloBranches");
    }
    cb.lload(argA);
    cb.lload(argB);
    cb.lmul();
    cb.lstore(lowSlot);
    cb.lload(argA);
    cb.lload(argB);
    cb.invokestatic(EmitterSupport.CD_MATH, "multiplyHigh", EmitterSupport.JJ_J);
    cb.lload(lowSlot);
    cb.bipush(63);
    cb.lshr();
    cb.lcmp();
    cb.ifne(isTrue);
    cb.goto_(isFalse);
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
