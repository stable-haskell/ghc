// SPDX-License-Identifier: Apache-2.0
package ghcjvm.compiler;

import static java.lang.constant.ConstantDescs.CD_Object;
import static java.lang.constant.ConstantDescs.CD_long;
import java.lang.constant.ClassDesc;
import java.lang.constant.MethodTypeDesc;
import java.util.LinkedHashMap;
import java.util.Map;
import java.util.Set;

/**
 * The {@code stablename} family (HELLO-STABLENAME, Goal 0025 AC8):
 * {@code makeStableName#} names a heap object (IND-chasing in
 * {@link ghcjvm.rts.StableTable#mkName}) and {@code stableNameToInt#}
 * projects the unique live-entry id. Neither parks nor needs Codegen-owned
 * dispatch; both fit the ordinary Spec-lane ABI. {@code Primops} keeps the
 * {@code Spec} shapes. Claims: {@code primops/families/stablename.json}.
 *
 * <p>See Note [B3 Compiler Tail Fams Perf] (on {@link ArrayFamily}):
 * hoisted descriptors, one shared emitter per shape, cold builders via
 * {@code .concat(...)}.
 */
public final class StableNameFamily implements PrimopFamilySpi {
  @Override
  public String id() {
    return "stablename";
  }

  /**
   * B3 shared registries: the empty handler/ownership/effect queries each
   * built a fresh immutable per call; one static each serves every call.
   */
  private static final Map<String, Handler> EMPTY_HANDLERS = Map.of();
  private static final Set<String> NO_OWNED = Set.of();
  private static final Set<String> NO_FX = Set.of();

  @Override
  public Map<String, Handler> handlers() {
    return EMPTY_HANDLERS;
  }

  private static final ClassDesc CD_STABLE_TABLE = ClassDesc.of("ghcjvm.rts.StableTable");
  private static final MethodTypeDesc MT_MAKE =
      MethodTypeDesc.of(CD_Object, CD_Object);
  private static final MethodTypeDesc MT_TO_INT =
      MethodTypeDesc.of(CD_long, CD_Object);

  private static final Map<String, Primops.Emitter> EMITTERS = buildEmitters();

  private static Map<String, Primops.Emitter> buildEmitters() {
    Map<String, Primops.Emitter> out = new LinkedHashMap<>();
    // makeStableName#: a -> State# -> (# State#, StableName# #)
    out.put("makeStableName#", (cb, a, r) -> {
      cb.aload(a[0]);
      cb.invokestatic(CD_STABLE_TABLE, "makeStableName", MT_MAKE);
      cb.astore(r[0]);
    });

    // stableNameToInt#: StableName# -> Int#
    out.put("stableNameToInt#", (cb, a, r) -> {
      cb.aload(a[0]);
      cb.invokestatic(CD_STABLE_TABLE, "stableNameToInt", MT_TO_INT);
      cb.lstore(r[0]);
    });
    return Map.copyOf(out);
  }

  @Override
  public Map<String, Primops.Emitter> emitters() {
    return EMITTERS;
  }

  @Override
  public Set<String> codegenOwned() {
    return NO_OWNED;
  }

  @Override
  public Set<String> controlEffects() {
    return NO_FX;
  }
}
