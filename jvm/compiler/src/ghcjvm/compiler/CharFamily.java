// SPDX-License-Identifier: Apache-2.0
package ghcjvm.compiler;

import java.lang.classfile.CodeBuilder;
import java.util.LinkedHashMap;
import java.util.Map;
import java.util.Set;

/**
 * The {@code char} family (SPEC-GEN S2b, R2): {@code Char#} comparisons
 * (unsigned order per StgToCmm/Prim.hs) plus {@code ord#}. Emitters moved
 * from {@code Primops}; {@code Primops} keeps the {@code Spec} shapes.
 * Claims: {@code primops/families/char.json}.
 */
public final class CharFamily implements PrimopFamilySpi {
  @Override
  public String id() {
    return "char";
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

  private static final Map<String, Primops.Emitter> EMITTERS = buildEmitters();

  private static Map<String, Primops.Emitter> buildEmitters() {
    Map<String, Primops.Emitter> out = new LinkedHashMap<>();
    out.put("ord#", EmitterSupport.unary(cb -> {}));
    out.put("eqChar#", EmitterSupport.signedCompare(CodeBuilder::ifeq));
    out.put("neChar#", EmitterSupport.signedCompare(CodeBuilder::ifne));
    out.put("ltChar#", EmitterSupport.unsignedCompare(CodeBuilder::iflt));
    out.put("leChar#", EmitterSupport.unsignedCompare(CodeBuilder::ifle));
    out.put("gtChar#", EmitterSupport.unsignedCompare(CodeBuilder::ifgt));
    out.put("geChar#", EmitterSupport.unsignedCompare(CodeBuilder::ifge));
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
