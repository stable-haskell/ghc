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
      cb.ldc(-1L);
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
    out.put("quotRemWord#", (cb, a, r) -> {
      cb.lload(a[0]);
      cb.lload(a[1]);
      cb.invokestatic(CD_Long, "divideUnsigned", EmitterSupport.JJ_J);
      cb.lstore(r[0]);
      cb.lload(a[0]);
      cb.lload(a[1]);
      cb.invokestatic(CD_Long, "remainderUnsigned", EmitterSupport.JJ_J);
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
    return Map.copyOf(out);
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
