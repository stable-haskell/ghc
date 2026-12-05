// SPDX-License-Identifier: Apache-2.0
package ghcjvm.compiler;

import static java.lang.constant.ConstantDescs.CD_Long;

import java.lang.classfile.CodeBuilder;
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

  /*
   * Note [B3 Arithmetic Families Inline & Alloc]
   *
   * <p>Arithmetic/word/float/array/tag lowering stays allocation-free on
   * the hot path and small enough to inline under C2 {@code FreqInlineSize}
   * (325 B): every constant descriptor ({@code ClassDesc},
   * {@code MethodTypeDesc}), lookup table, and empty registry set is a
   * {@code static final} built once at class-load, never rebuilt per
   * emitted instruction; duplicated emit/branch/refusal shapes live in
   * exactly one shared helper ({@link EmitterSupport},
   * {@link CompareFamily}, or the owning family below); and every
   * refusal's string formatting plus exception construction sits in an
   * outlined cold builder off the hot path, so hot entries carry only
   * the length tests plus the throw. Valid arities emit byte-identical
   * code to the pre-slice shapes; no flag, no benchmark, symbol, or
   * constant recognition participates.
   */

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

  private static final Map<String, Primops.Emitter> EMITTERS = buildEmitters();
  // B3 shared Long descriptors: the private J_I/J_J duplicates now live in
  // EmitterSupport (see Note [B3 Arith Descriptor and Constant Sharing]).
  // Every use below names EmitterSupport.J_I/J_J; emission is unchanged.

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
    // B3 pool-free bitwise-not shared with IntFamily.notI# (byte-identical;
    // see Note [B3 Arith Descriptor and Constant Sharing] in EmitterSupport).
    out.put("not#", EmitterSupport.unary(EmitterSupport::bitwiseNot));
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
        cb -> cb.invokestatic(CD_Long, "reverse", EmitterSupport.J_J)));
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
    // Long.compress exist (both @IntrinsicCandidate). B3: the 64-bit forms
    // are the width-64 instances of the narrow loops below (identical
    // stack discipline: operand stack plus the result slot, no scratch
    // locals, so production Codegen slot allocation is unaffected).
    // Unifying them removes two ~60-line duplicate methods with
    // byte-identical emission.
    out.put("pdep#", narrowPdep(64));
    out.put("pext#", narrowPext(64));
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

  private static Primops.Emitter narrowPdep(int width) {
    return (cb, a, r) -> emitPdepNarrow(cb, a, r, width);
  }

  private static Primops.Emitter narrowPext(int width) {
    return (cb, a, r) -> emitPextNarrow(cb, a, r, width);
  }

  /**
   * Narrow {@code pdep8#/16#/32# src mask}: LSB-first deposit over the low
   * {@code width} bits (the 64-bit {@code pdep#} row is the width-64 instance).
   * Same stack discipline as the 64-bit loop used to carry inline: the loop
   * state {@code (s, m)} stays on the stack, the accumulator in {@code r[0]},
   * both args read once before the first store. Only steps below the width
   * run, so high mask bits never deposit and high result bits stay zero.
   *
   * <p>B3 shared helper (see Note [B3 Arithmetic Families Inline &
   * Alloc]): package-visible so the {@code Word64Ops} shard reuses the
   * width-64 instance instead of carrying a duplicate 64-step loop;
   * emission is byte-identical either way.
   */
  static void emitPdepNarrow(CodeBuilder cb, int[] a, int[] r, int width) {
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
      EmitterSupport.swapTopLongs(cb);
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
      EmitterSupport.pushBitLong(cb, i);
      cb.lor();
      cb.lstore(r[0]);
      cb.goto_(cont);
      cb.labelBinding(noOr);
      cb.pop2();
      cb.labelBinding(cont);
      // s >>= 1, then swap back: [m, s'] -> [s', m].
      cb.iconst_1();
      cb.lushr();
      EmitterSupport.swapTopLongs(cb);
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
   * the same arg-slot aliasing discipline as the former 64-bit {@code pext#}
   * loop (now the width-64 instance below). Bits at or
   * above the width are never visited, so high mask/src bits are ignored
   * and high result bits stay zero.
   *
   * <p>B3 shared helper (see Note [B3 Arithmetic Families Inline &
   * Alloc]): package-visible so the {@code Word64Ops} shard reuses the
   * width-64 instance instead of carrying a duplicate 64-step loop;
   * emission is byte-identical either way.
   */
  static void emitPextNarrow(CodeBuilder cb, int[] a, int[] r, int width) {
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

  private static Primops.Emitter bitCount(String method, int bits) {
    return EmitterSupport.unary(cb -> {
      EmitterSupport.narrow(cb, bits, false);
      cb.invokestatic(CD_Long, method, EmitterSupport.J_I);
      cb.i2l();
    });
  }

  private static Primops.Emitter byteSwap(int bits) {
    return EmitterSupport.unary(cb -> {
      cb.invokestatic(CD_Long, "reverseBytes", EmitterSupport.J_J);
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
      cb.invokestatic(CD_Long, "reverse", EmitterSupport.J_J);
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
          leading ? "numberOfLeadingZeros" : "numberOfTrailingZeros", EmitterSupport.J_I);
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
    return NO_CODEGEN_OWNED;
  }

  @Override
  public Set<String> controlEffects() {
    return NO_CONTROL_EFFECTS;
  }
}
