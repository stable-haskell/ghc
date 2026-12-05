// SPDX-License-Identifier: Apache-2.0
package ghcjvm.compiler;

import java.lang.constant.ClassDesc;
import java.lang.constant.MethodTypeDesc;
import java.util.LinkedHashMap;
import java.util.Map;
import java.util.Set;

/**
 * The {@code threadobserve} family: {@code listThreads#} over {@link
 * ghcjvm.rts.ThreadObserveOps}. {@code Primops} keeps the {@code Spec} shape
 * once the coordinator registers it. Claims: {@code
 * primops/families/threadobserve.json}.
 */
public final class ThreadObserveFamily implements PrimopFamilySpi {
  @Override
  public String id() {
    return "threadobserve";
  }

  /**
   * B3 shared registries: the empty handler/ownership/effect queries each
   * built a fresh immutable per call; one static each serves every call.
   */
  private static final Map<String, Handler> EMPTY_HANDLERS = Map.of();
  private static final Set<String> NO_OWNED = Set.of();
  private static final Set<String> NO_FX = Set.of();

  private static final ClassDesc CD_OBSERVE_OPS = ClassDesc.of("ghcjvm.rts.ThreadObserveOps");
  private static final MethodTypeDesc MT_LIST_THREADS = MethodTypeDesc.ofDescriptor(
      "(Lghcjvm/rts/Fiber;)Lghcjvm/rts/HsArray;");

  private static final Map<String, Primops.Emitter> EMITTERS = buildEmitters();

  private static Map<String, Primops.Emitter> buildEmitters() {
    Map<String, Primops.Emitter> out = new LinkedHashMap<>();
    // listThreads#: State# RealWorld -> (# State# RealWorld, Array# ThreadId# #)
    // (1, 2, [VOID], [VOID, UNLIFTED]). The state arg is zero-width (no
    // lane read); the running fiber is local slot 1 (myThreadId#
    // precedent); the RTS entry resolves the fiber's scheduler and returns
    // a fresh frozen HsArray of canonical ThreadId holders. Never parks,
    // never a control effect.
    out.put("listThreads#", (cb, a, r) -> {
      cb.aload(1);
      cb.invokestatic(CD_OBSERVE_OPS, "listThreads", MT_LIST_THREADS);
      cb.astore(r[0]);
    });
    return Map.copyOf(out);
  }

  @Override
  public Map<String, Primops.Emitter> emitters() {
    return EMITTERS;
  }

  @Override
  public Map<String, Handler> handlers() {
    return EMPTY_HANDLERS;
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
