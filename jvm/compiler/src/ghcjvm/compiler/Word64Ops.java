// SPDX-License-Identifier: Apache-2.0
package ghcjvm.compiler;

import static java.lang.constant.ConstantDescs.CD_Long;

import java.util.LinkedHashMap;
import java.util.Map;
import java.util.Set;

/**
 * The {@code Word64#}-lane Word bit operations (Goal 0024 bounded numeric
 * scope): {@code popCnt64#}, {@code pdep64#}, {@code pext64#},
 * {@code clz64#}, {@code ctz64#}, {@code byteSwap64#} and
 * {@code bitReverse64#}.
 *
 * <p>The pinned machine model gives {@code Word64#} exactly 64 bits, so every
 * lane here is the same word-lane {@code long} local the {@code Word#} rows
 * use ({@code Primops} documents {@code Word64#} as {@code Word#}); no
 * narrowing is needed and none is applied. Unary results keep their table
 * representations: counts are {@code Word#}, shuffles are {@code Word64#}.
 *
 * <p>A {@code word}-family emitter shard, not a standalone family: the
 * governor merges {@link #emitters()} into {@code WordFamily} (one
 * {@code putAll} hookup line), registers the seven {@code Spec} shapes in
 * {@code Primops}, and claims the rows in {@code primops/families/word.json}.
 *
 * <p>B3 sharing (see Note [B3 Arithmetic Families Inline & Alloc] in
 * {@code WordFamily}): the parallel deposit/extract rows reuse the
 * governor's width-64 loop instances
 * ({@code WordFamily.emitPdepNarrow}/{@code emitPextNarrow}) instead of
 * carrying duplicate 64-step bit-loops; emission is byte-identical.
 */
public final class Word64Ops implements PrimopFamilySpi {
  @Override
  public String id() {
    return "word";
  }

  // B3 allocation hoist (see Note [B3 Arithmetic Families Inline &
  // Alloc]): the dispatch fill and S3 gates query these on every family
  // instantiation, so fresh per-call maps/sets would allocate with zero
  // information.
  private static final Map<String, Handler> NO_HANDLERS = Map.of();
  private static final Set<String> NO_CODEGEN_OWNED = Set.of();
  private static final Set<String> NO_CONTROL_EFFECTS = Set.of();

  @Override
  public Map<String, Handler> handlers() {
    return NO_HANDLERS;
  }

  // Fail-closed slot discipline (w285-s1a, sibling families): malformed
  // shapes refuse with an op-attributed IllegalArgumentException before
  // any emission instead of surfacing raw JVM bounds/null refusals.
  // Valid arities delegate unchanged (byte-identical emission).
  private static IllegalArgumentException refuseArity(
      String op, int args, int results, int wantArgs, int wantResults) {
    return new IllegalArgumentException(
        "word64 " + op + " emitter physical slot arity: saw ("
            + args + "," + results + "), want (" + wantArgs + "," + wantResults + ")");
  }

  private static IllegalArgumentException refuseNull(String op) {
    return new IllegalArgumentException(
        "word64 " + op + " emitter null slot: refusing null builder or slot array");
  }

  private static IllegalArgumentException refuseSlot(
      String op, String lane, int position, int slot) {
    return new IllegalArgumentException(
        "word64 " + op + " emitter slot index out of bounds: "
            + lane + " " + position + " saw " + slot + ", want [0, 65535]");
  }

  private static void checkSlots(String op, int[] a, int[] r) {
    for (int i = 0; i < a.length; i++) {
      if (a[i] < 0 || a[i] > 0xFFFF) {
        throw refuseSlot(op, "arg", i, a[i]);
      }
    }
    for (int i = 0; i < r.length; i++) {
      if (r[i] < 0 || r[i] > 0xFFFF) {
        throw refuseSlot(op, "result", i, r[i]);
      }
    }
  }

  private static Primops.Emitter checked(String op, int wantArgs, int wantResults,
      Primops.Emitter body) {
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

  private static final Map<String, Primops.Emitter> EMITTERS = buildEmitters();
  // B3 word-lane descriptor sharing: the private J_I/J_J duplicates now
  // live in EmitterSupport (see Note [B3 Arith Descriptor and Constant
  // Sharing]). Every use below names EmitterSupport.J_I/J_J; emission is
  // unchanged.

  private static Map<String, Primops.Emitter> buildEmitters() {
    Map<String, Primops.Emitter> out = new LinkedHashMap<>();
    out.put("popCnt64#", checked("popCnt64#", 1, 1, EmitterSupport.unary(
        cb -> {
          cb.invokestatic(CD_Long, "bitCount", EmitterSupport.J_I);
          cb.i2l();
        })));
    out.put("clz64#", checked("clz64#", 1, 1, EmitterSupport.unary(
        cb -> {
          cb.invokestatic(CD_Long, "numberOfLeadingZeros", EmitterSupport.J_I);
          cb.i2l();
        })));
    out.put("ctz64#", checked("ctz64#", 1, 1, EmitterSupport.unary(
        cb -> {
          cb.invokestatic(CD_Long, "numberOfTrailingZeros", EmitterSupport.J_I);
          cb.i2l();
        })));
    out.put("byteSwap64#", checked("byteSwap64#", 1, 1, EmitterSupport.unary(
        cb -> cb.invokestatic(CD_Long, "reverseBytes", EmitterSupport.J_J))));
    out.put("bitReverse64#", checked("bitReverse64#", 1, 1, EmitterSupport.unary(
        cb -> cb.invokestatic(CD_Long, "reverse", EmitterSupport.J_J))));
    // B3 sharing (see Note [B3 Arithmetic Families Inline & Alloc] in
    // WordFamily): the 64-bit rows are the width-64 instances of the
    // governor's narrow loops (identical stack discipline: operand stack
    // plus the result slot, no scratch locals, so production Codegen slot
    // allocation is unaffected). One shared loop body, byte-identical
    // emission.
    out.put("pdep64#", checked("pdep64#", 2, 1,
        (cb, a, r) -> WordFamily.emitPdepNarrow(cb, a, r, 64)));
    out.put("pext64#", checked("pext64#", 2, 1,
        (cb, a, r) -> WordFamily.emitPextNarrow(cb, a, r, 64)));
    return Map.copyOf(out);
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
