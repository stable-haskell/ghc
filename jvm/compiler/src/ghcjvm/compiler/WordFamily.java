// SPDX-License-Identifier: Apache-2.0
package ghcjvm.compiler;

import static java.lang.constant.ConstantDescs.CD_Long;

import java.lang.classfile.CodeBuilder;
import java.util.LinkedHashMap;
import java.util.Map;
import java.util.Set;

/**
 * The {@code word} family (SPEC-GEN S2b, R2): {@code Word#} arithmetic, shifts
 * and comparisons plus {@code word2Int#}. Emitters moved from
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
    // Conversions claimed by this family (old conversions section).
    out.put("word2Int#", EmitterSupport.unary(cb -> {}));
    return Map.copyOf(out);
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
