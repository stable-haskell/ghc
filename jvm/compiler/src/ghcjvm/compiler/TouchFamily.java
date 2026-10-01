// SPDX-License-Identifier: Apache-2.0
package ghcjvm.compiler;

import static java.lang.constant.ConstantDescs.CD_Object;
import static java.lang.constant.ConstantDescs.CD_void;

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
 * (never silently miscompiled). The lowering is the RTS fence helper
 * {@link ghcjvm.rts.Thunk#touch(Object)}: the object reference is passed
 * to the helper, which runs {@link java.lang.ref.Reference#reachabilityFence(Object)}
 * inside the RTS package (generated code cannot name {@code
 * java.lang.ref.Reference} directly under the Loader allowlist), so the
 * object stays strongly reachable at least until the call executes, in
 * program order — the specified JVM counterpart of native {@code touch#}
 * (which emits no code but is {@code ReadWriteEffect} so the call is kept
 * and ordered). The helper never runs user code and never throws.
 * {@code Primops} keeps the {@code Spec} shape. Claims:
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
  private static final MethodTypeDesc MT_TOUCH =
      MethodTypeDesc.of(CD_void, CD_Object);

  private static final Map<String, Primops.Emitter> EMITTERS = buildEmitters();

  private static Map<String, Primops.Emitter> buildEmitters() {
    Map<String, Primops.Emitter> out = new LinkedHashMap<>();
    // touch#: a -> State# -> State# — the State# positions are zero-width,
    // so the slot arrays carry only the object reference. The fence-helper
    // call is the keep-alive sequence point; it returns void, so there is
    // no value to deliver.
    out.put("touch#", (cb, a, r) -> {
      cb.aload(a[0]);
      cb.invokestatic(CD_THUNK, "touch", MT_TOUCH);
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
