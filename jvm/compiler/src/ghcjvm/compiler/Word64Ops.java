// SPDX-License-Identifier: Apache-2.0
package ghcjvm.compiler;

import static java.lang.constant.ConstantDescs.CD_Long;
import static java.lang.constant.ConstantDescs.CD_int;
import static java.lang.constant.ConstantDescs.CD_long;

import java.lang.classfile.CodeBuilder;
import java.lang.constant.MethodTypeDesc;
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
 * The parallel deposit/extract loops mirror {@code WordFamily}'s
 * {@code pdep#}/{@code pext#} emitters exactly (same unrolled 64-step
 * bit-loops, same stack discipline); the governor may unify them into a
 * shared helper, but this slice duplicates rather than edits shared code.
 */
public final class Word64Ops implements PrimopFamilySpi {
  @Override
  public String id() {
    return "word";
  }

  @Override
  public Map<String, Handler> handlers() {
    return Map.of();
  }

  private static final Map<String, Primops.Emitter> EMITTERS = buildEmitters();
  private static final MethodTypeDesc J_I = MethodTypeDesc.of(CD_int, CD_long);
  private static final MethodTypeDesc J_J = MethodTypeDesc.of(CD_long, CD_long);

  private static Map<String, Primops.Emitter> buildEmitters() {
    Map<String, Primops.Emitter> out = new LinkedHashMap<>();
    out.put("popCnt64#", EmitterSupport.unary(
        cb -> {
          cb.invokestatic(CD_Long, "bitCount", J_I);
          cb.i2l();
        }));
    out.put("clz64#", EmitterSupport.unary(
        cb -> {
          cb.invokestatic(CD_Long, "numberOfLeadingZeros", J_I);
          cb.i2l();
        }));
    out.put("ctz64#", EmitterSupport.unary(
        cb -> {
          cb.invokestatic(CD_Long, "numberOfTrailingZeros", J_I);
          cb.i2l();
        }));
    out.put("byteSwap64#", EmitterSupport.unary(
        cb -> cb.invokestatic(CD_Long, "reverseBytes", J_J)));
    out.put("bitReverse64#", EmitterSupport.unary(
        cb -> cb.invokestatic(CD_Long, "reverse", J_J)));
    // Parallel deposit/extract: exact unrolled 64-step bit-loops, mirroring
    // WordFamily's pdep#/pext# emitters. They use only the operand stack plus
    // the result slot: no scratch locals, so production Codegen slot
    // allocation is unaffected.
    out.put("pdep64#", Word64Ops::emitPdep);
    out.put("pext64#", Word64Ops::emitPext);
    return Map.copyOf(out);
  }

  /**
   * {@code pdep64# src mask}: LSB-first deposit. The loop state {@code (s, m)}
   * stays on the stack and the accumulator in {@code r[0]}; both args are
   * read once before the first store, so a result slot aliasing either arg
   * slot is sound. Step {@code i} deposits {@code s & 1} at bit {@code i}
   * when {@code m & 1} is set, then shifts {@code s} (on deposit) and
   * {@code m}. Only the top two stack values are ever reordered (swap), so
   * no buried value is disturbed.
   */
  private static void emitPdep(CodeBuilder cb, int[] a, int[] r) {
    cb.lload(a[0]);
    cb.lload(a[1]);
    cb.lconst_0();
    cb.lstore(r[0]);
    for (int i = 0; i < 64; i++) {
      var skip = cb.newLabel();
      var noOr = cb.newLabel();
      var cont = cb.newLabel();
      var shift = cb.newLabel();
      // m0 = m & 1 over [s, m].
      cb.dup2();
      cb.lconst_1();
      cb.land();
      cb.dup2();
      cb.lconst_0();
      cb.lcmp();
      cb.ifeq(skip);
      // Deposit over [s, m, m0]: drop m0, swap s to the top.
      cb.pop2();
      swapTop(cb);
      // s0 = s & 1 over [m, s].
      cb.dup2();
      cb.lconst_1();
      cb.land();
      cb.dup2();
      cb.lconst_0();
      cb.lcmp();
      cb.ifeq(noOr);
      cb.pop2();
      cb.lload(r[0]);
      cb.ldc(1L << i);
      cb.lor();
      cb.lstore(r[0]);
      cb.goto_(cont);
      cb.labelBinding(noOr);
      cb.pop2();
      cb.labelBinding(cont);
      // s >>= 1, then swap back: [m, s'] -> [s', m].
      cb.iconst_1();
      cb.lushr();
      swapTop(cb);
      cb.goto_(shift);
      cb.labelBinding(skip);
      cb.pop2();
      cb.labelBinding(shift);
      // m >>= 1.
      cb.iconst_1();
      cb.lushr();
    }
    cb.pop2();
    cb.pop2();
  }

  /**
   * {@code pext64# src mask}: MSB-first extract. Processing result bits from
   * 63 down to 0 visits set mask bits in descending order, so the result
   * accumulates as {@code res = (res << 1) | s[i]} with no live bit counter.
   * Source and mask never change, so each step reloads them from the arg
   * slots — except an arg slot aliased by the result slot, which is carried
   * on the stack instead (at most one arg can alias the single result, and
   * identical arg slots share one carried value).
   */
  private static void emitPext(CodeBuilder cb, int[] a, int[] r) {
    boolean carryS = a[0] == r[0] || a[0] == a[1];
    boolean carryM = !carryS && a[1] == r[0];
    boolean dupS = carryS;
    boolean dupM = carryM || (carryS && a[0] == a[1]);
    if (carryS) {
      cb.lload(a[0]);
    }
    if (carryM) {
      cb.lload(a[1]);
    }
    cb.lconst_0();
    cb.lstore(r[0]);
    for (int i = 63; i >= 0; i--) {
      var skip = cb.newLabel();
      // m0 = (m >> i) & 1.
      if (dupM) {
        cb.dup2();
      } else {
        cb.lload(a[1]);
      }
      cb.bipush(i);
      cb.lushr();
      cb.lconst_1();
      cb.land();
      cb.lconst_0();
      cb.lcmp();
      cb.ifeq(skip);
      // s0 = (s >> i) & 1; res = (res << 1) | s0.
      if (dupS) {
        cb.dup2();
      } else {
        cb.lload(a[0]);
      }
      cb.bipush(i);
      cb.lushr();
      cb.lconst_1();
      cb.land();
      cb.lload(r[0]);
      cb.iconst_1();
      cb.lshl();
      cb.lor();
      cb.lstore(r[0]);
      cb.labelBinding(skip);
    }
    if (carryS || carryM) {
      cb.pop2();
    }
  }

  /** Swaps the two top longs: {@code [.., a, b]} to {@code [.., b, a]}. */
  private static void swapTop(CodeBuilder cb) {
    cb.dup2_x2();
    cb.pop2();
  }

  @Override
  public Map<String, Primops.Emitter> emitters() {
    return EMITTERS;
  }

  @Override
  public Set<String> codegenOwned() {
    return Set.of();
  }

  @Override
  public Set<String> controlEffects() {
    return Set.of();
  }
}
