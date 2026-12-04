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
 * The {@code word} family (SPEC-GEN S2b, R2): {@code Word#} arithmetic, shifts
 * and comparisons, bit counts/reversal, plus {@code word2Int#}. Emitters moved from
 * {@code Primops}; {@code Primops} keeps the {@code Spec} shapes. Claims:
 * {@code primops/families/word.json}.
 */
public final class WordFamily implements PrimopFamilySpi {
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
    // Word#
    out.put("plusWord#", EmitterSupport.binary(CodeBuilder::ladd));
    out.put("minusWord#", EmitterSupport.binary(CodeBuilder::lsub));
    out.put("timesWord#", EmitterSupport.binary(CodeBuilder::lmul));
    out.put("quotWord#", EmitterSupport.binary(
        cb -> cb.invokestatic(CD_Long, "divideUnsigned", EmitterSupport.JJ_J)));
    out.put("remWord#", EmitterSupport.binary(
        cb -> cb.invokestatic(CD_Long, "remainderUnsigned", EmitterSupport.JJ_J)));
    out.put("and#", EmitterSupport.binary(CodeBuilder::land));
    out.put("or#", EmitterSupport.binary(CodeBuilder::lor));
    out.put("xor#", EmitterSupport.binary(CodeBuilder::lxor));
    out.put("not#", EmitterSupport.unary(cb -> {
      // ~x == x ^ -1 with a constant-pool-free -1 (iconst_m1/i2l):
      // 3 bytes and no ldc2_w entry, exact over all 64 bits.
      cb.iconst_m1();
      cb.i2l();
      cb.lxor();
    }));
    out.put("uncheckedShiftL#", EmitterSupport.shift(CodeBuilder::lshl));
    out.put("uncheckedShiftRL#", EmitterSupport.shift(CodeBuilder::lushr));
    out.put("eqWord#", EmitterSupport.signedCompare(CodeBuilder::ifeq));
    out.put("neWord#", EmitterSupport.signedCompare(CodeBuilder::ifne));
    out.put("ltWord#", EmitterSupport.unsignedCompare(CodeBuilder::iflt));
    out.put("leWord#", EmitterSupport.unsignedCompare(CodeBuilder::ifle));
    out.put("gtWord#", EmitterSupport.unsignedCompare(CodeBuilder::ifgt));
    out.put("geWord#", EmitterSupport.unsignedCompare(CodeBuilder::ifge));
    // Simultaneous unsigned divmod in one division: q = divideUnsigned(n, d)
    // first (a zero divisor raises here, before any result store, exactly
    // like the two-division shape), then r = n - q*d via lmul/lsub. Java
    // longs wrap mod 2^64 and q*d + r == n holds over the integers with
    // 0 <= r < d, so the multiply-subtract remainder is exact for every
    // dividend/divisor pair. Same discipline as
    // EmitterSupport.emitQuotRemIntConst and BigNatOps.quotRemMagSmall:
    // callers needing both halves halve the division work, while the
    // single-need quotWord#/remWord# legs keep their lone call.
    out.put("quotRemWord#", (cb, a, r) -> {
      cb.lload(a[0]);
      cb.lload(a[1]);
      cb.invokestatic(CD_Long, "divideUnsigned", EmitterSupport.JJ_J);
      cb.lstore(r[0]);
      cb.lload(a[0]);
      cb.lload(r[0]);
      cb.lload(a[1]);
      cb.lmul();
      cb.lsub();
      cb.lstore(r[1]);
    });
    // The pinned machine model gives Word# exactly 64 bits. GHC's narrow
    // population counts ignore higher input bits but still return Word#.
    out.put("popCnt8#", bitCount("bitCount", 8));
    out.put("popCnt16#", bitCount("bitCount", 16));
    out.put("popCnt32#", bitCount("bitCount", 32));
    out.put("popCnt#", bitCount("bitCount", 64));
    out.put("clz#", bitCount("numberOfLeadingZeros", 64));
    out.put("ctz#", bitCount("numberOfTrailingZeros", 64));
    out.put("byteSwap16#", byteSwap(16));
    out.put("byteSwap32#", byteSwap(32));
    out.put("byteSwap#", byteSwap(64));
    out.put("bitReverse#", EmitterSupport.unary(
        cb -> cb.invokestatic(CD_Long, "reverse", J_J)));
    out.put("bitReverse8#", bitReverse(8));
    out.put("bitReverse16#", bitReverse(16));
    out.put("bitReverse32#", bitReverse(32));
    out.put("clz8#", narrowZeroCount(true, 8));
    out.put("clz16#", narrowZeroCount(true, 16));
    out.put("clz32#", narrowZeroCount(true, 32));
    out.put("ctz8#", narrowZeroCount(false, 8));
    out.put("ctz16#", narrowZeroCount(false, 16));
    out.put("ctz32#", narrowZeroCount(false, 32));
    // Conversions claimed by this family (old conversions section).
    out.put("word2Int#", EmitterSupport.unary(cb -> {}));
    // Parallel deposit/extract (Goal 0024): JDK 25 java.lang.Long.expand and
    // Long.compress exist (both @IntrinsicCandidate). These emitters are exact
    // unrolled 64-step bit-loops. They use only the operand stack plus the
    // result slot: no scratch locals, so production Codegen slot allocation is
    // unaffected.
    out.put("pdep#", WordFamily::emitPdep);
    out.put("pext#", WordFamily::emitPext);
    // Narrow parallel deposit/extract (Goal 0024): the pinned GHC contract
    // deposits to (or extracts from) the low 8/16/32 bits only. These are
    // exact unrolled width-step bit-loops with the same stack discipline
    // as the 64-bit forms: operand stack plus the result slot, no scratch
    // locals, so production Codegen slot allocation is unaffected. Mask and
    // source bits at or above the width are never visited, and the upper
    // result bits stay zero.
    out.put("pdep8#", narrowPdep(8));
    out.put("pdep16#", narrowPdep(16));
    out.put("pdep32#", narrowPdep(32));
    out.put("pext8#", narrowPext(8));
    out.put("pext16#", narrowPext(16));
    out.put("pext32#", narrowPext(32));
    // Goal 0024 Word64 lanes: merge the Word64Ops emitter shard (7 rows).
    out.putAll(new Word64Ops().emitters());
    return Map.copyOf(out);
  }

  /**
   * {@code pdep# src mask}: LSB-first deposit. The loop state {@code (s, m)}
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
      pushBit(cb, i);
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
   * {@code pext# src mask}: MSB-first extract. Processing result bits from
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

  private static Primops.Emitter narrowPdep(int width) {
    return (cb, a, r) -> emitPdepNarrow(cb, a, r, width);
  }

  private static Primops.Emitter narrowPext(int width) {
    return (cb, a, r) -> emitPextNarrow(cb, a, r, width);
  }

  /**
   * Narrow {@code pdep8#/16#/32# src mask}: LSB-first deposit over the low
   * {@code width} bits. Same stack discipline as {@link #emitPdep}: the loop
   * state {@code (s, m)} stays on the stack, the accumulator in {@code r[0]},
   * both args read once before the first store. Only steps below the width
   * run, so high mask bits never deposit and high result bits stay zero.
   */
  private static void emitPdepNarrow(CodeBuilder cb, int[] a, int[] r, int width) {
    cb.lload(a[0]);
    cb.lload(a[1]);
    cb.lconst_0();
    cb.lstore(r[0]);
    for (int i = 0; i < width; i++) {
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
      pushBit(cb, i);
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
   * Narrow {@code pext8#/16#/32# src mask}: result bits accumulate MSB-first
   * over the low {@code width} bits as {@code res = (res << 1) | s[i]}, with
   * the same arg-slot aliasing discipline as {@link #emitPext}. Bits at or
   * above the width are never visited, so high mask/src bits are ignored
   * and high result bits stay zero.
   */
  private static void emitPextNarrow(CodeBuilder cb, int[] a, int[] r, int width) {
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
    for (int i = width - 1; i >= 0; i--) {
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

  /**
   * Pushes the single-bit long {@code 1L << i} with the shortest
   * constant-pool-free form for the small iconst range: {@code lconst_1}
   * for bit 0, {@code iconst_n}/{@code i2l} for bits 1-2 (values 2 and 4).
   * Wider bits keep the single {@code ldc2_w}; every form pushes exactly
   * one long, so the unrolled pdep/quotient loops keep their stack shape.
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

  private static Primops.Emitter bitCount(String method, int bits) {
    return EmitterSupport.unary(cb -> {
      EmitterSupport.narrow(cb, bits, false);
      cb.invokestatic(CD_Long, method, J_I);
      cb.i2l();
    });
  }

  private static Primops.Emitter byteSwap(int bits) {
    return EmitterSupport.unary(cb -> {
      cb.invokestatic(CD_Long, "reverseBytes", J_J);
      if (bits < 64) {
        // GHC defines only the low result bits. Logical shifting discards
        // reversed high input bytes and chooses zero for undefined upper bits.
        cb.bipush(64 - bits);
        cb.lushr();
      }
    });
  }

  private static Primops.Emitter bitReverse(int bits) {
    return EmitterSupport.unary(cb -> {
      cb.invokestatic(CD_Long, "reverse", J_J);
      // GHC defines only the low result bits. The logical shift discards the
      // reversed high input bits and chooses zero for undefined upper bits.
      cb.bipush(64 - bits);
      cb.lushr();
    });
  }

  private static Primops.Emitter narrowZeroCount(boolean leading, int bits) {
    return EmitterSupport.unary(cb -> {
      EmitterSupport.narrow(cb, bits, false);
      if (!leading) {
        // The sentinel makes a zero low-width input count exactly its width.
        cb.ldc(1L << bits);
        cb.lor();
      }
      cb.invokestatic(CD_Long,
          leading ? "numberOfLeadingZeros" : "numberOfTrailingZeros", J_I);
      if (leading) {
        // Discard the leading zeros introduced above the input width by masking.
        cb.bipush(64 - bits);
        cb.isub();
      }
      cb.i2l();
    });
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
