// SPDX-License-Identifier: Apache-2.0
package ghcjvm.compiler;

import static java.lang.constant.ConstantDescs.CD_boolean;

import java.lang.constant.ClassDesc;
import java.lang.constant.MethodTypeDesc;
import java.util.LinkedHashMap;
import java.util.Map;
import java.util.Set;

/**
 * The {@code touch} family (PRIMOP-FAM-TOUCH, post-S2b): {@code touch#}
 * ({@code a_levpoly -> State# s -> State# s}, saturated shape (2, 1)) keeps
 * the object alive across the state token. The representative Spec argument
 * is {@link Jstg.Rep#LIFTED} and the position is rep-polymorphic
 * ({@link Primops#argRepPoly}), so admission accepts any non-void document
 * lane; Codegen fails closed on a word lane in this reference position
 * (never silently miscompiled). The lowering is a keep-alive call edge:
 * the object reference is passed to the pure, side-effect-free {@code
 * Thunk.isLinkHolder} predicate and the boolean is discarded, so the object
 * is strongly reachable on the operand stack and in the callee parameter at
 * that program point, in order — the JVM counterpart of native {@code
 * touch#} (which emits no code but is {@code ReadWriteEffect} so the call
 * is kept and ordered and the object stays alive across the token). The
 * predicate never runs user code and never throws; a dedicated {@code
 * Reference.reachabilityFence} helper would need an RTS production change
 * outside this slice's allowlist and stays a follow-up. {@code Primops}
 * keeps the {@code Spec} shape. Claims:
 * {@code primops/families/touch.json}.
 */
public final class TouchFamily implements PrimopFamilySpi {
  @Override
  public String id() {
    return "touch";
  }

  @Override
  public Map<String, Handler> handlers() {
    return Map.of();
  }

  private static final ClassDesc CD_THUNK = ClassDesc.of("ghcjvm.rts.Thunk");
  private static final MethodTypeDesc MT_IS_LINK_HOLDER =
      MethodTypeDesc.of(CD_boolean, java.lang.constant.ConstantDescs.CD_Object);

  private static final Map<String, Primops.Emitter> EMITTERS = buildEmitters();

  private static Map<String, Primops.Emitter> buildEmitters() {
    Map<String, Primops.Emitter> out = new LinkedHashMap<>();
    // touch#: a -> State# -> State# — the State# positions are zero-width,
    // so the slot arrays carry only the object reference. The static call
    // is the keep-alive sequence point; its result is discarded and there
    // is no value to deliver.
    out.put("touch#", (cb, a, r) -> {
      cb.aload(a[0]);
      cb.invokestatic(CD_THUNK, "isLinkHolder", MT_IS_LINK_HOLDER);
      cb.pop();
    });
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
